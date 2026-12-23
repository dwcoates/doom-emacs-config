package workspace

import (
	"context"
	"errors"
	"fmt"
	"slices"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/shimclient"
	shimv1 "zettel/proto/shim/v1"
)

func TestSetAutoCompaction(t *testing.T) {
	cases := []struct {
		name string
		// startsOff is the workspace's recorded setting before the call.
		startsOff bool
		off       bool
		// wantSwitched is whether the live session is switched.
		wantSwitched bool
	}{
		{name: "turning it off records it and switches the session", off: true, wantSwitched: true},
		{name: "turning it back on records it and switches the session", startsOff: true, off: false, wantSwitched: true},
		{name: "a setting already recorded switches nothing", startsOff: true, off: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			ws := f.workspace("w1", t.TempDir())
			ws.AutoCompactionOff = tc.startsOff
			f.db.workspaces[ws.ID] = ws

			// Act
			err := f.verbs.(*verbs).SetAutoCompaction(context.Background(), ws.ID, tc.off)

			// Assert
			want := []autoCompactionCall(nil)
			if tc.wantSwitched {
				want = []autoCompactionCall{{WS: ws.ID, Off: tc.off}}
			}
			if err != nil || f.db.workspaces[ws.ID].AutoCompactionOff != tc.off || !slices.Equal(f.fleet.autoCompactionSwitches, want) {
				t.Fatalf("SetAutoCompaction = %v, recorded off %v, switches %+v; want off %v and switches %+v",
					err, f.db.workspaces[ws.ID].AutoCompactionOff, f.fleet.autoCompactionSwitches, tc.off, want)
			}
		})
	}
}

func TestSetAutoCompactionThatCannotBeRecordedSwitchesNothing(t *testing.T) {
	// Arrange
	f := newFixture(t)
	ws := f.workspace("w1", t.TempDir())
	cause := errors.New("disk I/O error")
	f.db.autoCompactionErr = cause

	// Act
	err := f.verbs.(*verbs).SetAutoCompaction(context.Background(), ws.ID, true)

	// Assert
	if !errors.Is(err, cause) || len(f.fleet.autoCompactionSwitches) != 0 {
		t.Fatalf("SetAutoCompaction = %v, switches %+v; want the cause and nothing switched", err, f.fleet.autoCompactionSwitches)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opAutoCompaction,
		Message: "could not record the workspace's auto-compaction; its session is not switched"}); !ok {
		t.Fatalf("records = %+v, want the failure at ERROR", f.log.logger.Records())
	}
}

// awaitAutoCompactionSwitch waits for the fleet's detached switch to record
// MESSAGE at LEVEL and leave.
func awaitAutoCompactionSwitch(t *testing.T, f *fleetFixture, level, message string) {
	t.Helper()
	// THE BOUND IS THE EFFORT SWITCH'S (awaitSwitch): the same detached path,
	// against a fake shim that answers at once.
	ctx, cancel := context.WithTimeout(context.Background(), time.Minute)
	defer cancel()
	if _, err := f.log.logger.Await(ctx, dlog.RecordQuery{Level: level, Operation: opAutoCompaction, Message: message}); err != nil {
		t.Fatalf("records = %+v, want %q at %s: %v", f.log.logger.Records(), message, level, err)
	}
	if !f.fleet.DrainStarts(time.Minute) {
		t.Fatal("the auto-compaction switch did not leave")
	}
}

func TestSwitchAutoCompactionSettlesEachOutcomeOffTheCallersGoroutine(t *testing.T) {
	cases := []struct {
		name       string
		arrange    func(f *fleetFixture)
		level      string
		message    string
		wantErrors int
	}{
		{name: "a switch the shim applied", level: "info", message: "switched the session's auto-compaction"},
		{name: "a shim with no session leaves it to the next session", level: "info",
			message: "the workspace's shim holds no session; its next session starts with the recorded auto-compaction",
			arrange: func(f *fleetFixture) {
				f.client.autoCompactionResponse = &shimv1.SetSessionAutoCompactionResponse{Result: &shimv1.SetSessionAutoCompactionResponse_Failure{
					Failure: &shimv1.SetSessionAutoCompactionFailure{Cause: &shimv1.SetSessionAutoCompactionFailure_NoSession{NoSession: &shimv1.SetSessionAutoCompactionNoSession{}}}}}
			}},
		{name: "a shim the rollout stood down leaves it to the next session", level: "info",
			message: "the auto-compaction switch found no shim to take it; the next session starts with the recorded setting",
			arrange: func(f *fleetFixture) {
				f.client.autoCompactionErr = fmt.Errorf("%w: %w", shimclient.ErrStandDownOrdered, goneShimCause)
			}},
		{name: "a vendor refusal is an error", level: "error", message: "the shim refused to switch the session's auto-compaction", wantErrors: 1,
			arrange: func(f *fleetFixture) {
				f.client.autoCompactionResponse = &shimv1.SetSessionAutoCompactionResponse{Result: &shimv1.SetSessionAutoCompactionResponse_Failure{
					Failure: &shimv1.SetSessionAutoCompactionFailure{Detail: "the vendor said no",
						Cause: &shimv1.SetSessionAutoCompactionFailure_VendorRefused{VendorRefused: &shimv1.SetSessionAutoCompactionVendorRefused{}}}}}
			}},
		{name: "a shim that cannot be asked is an error", level: "error", message: "the shim could not be asked to switch the session's auto-compaction", wantErrors: 1,
			arrange: func(f *fleetFixture) { f.client.autoCompactionErr = errors.New("connection reset") }},
		{name: "an answer with no outcome is an error", level: "error", message: "the shim answered the auto-compaction switch with no outcome", wantErrors: 1,
			arrange: func(f *fleetFixture) { f.client.autoCompactionResponse = &shimv1.SetSessionAutoCompactionResponse{} }},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}
			if tc.arrange != nil {
				tc.arrange(f)
			}

			// Act
			f.fleet.SwitchAutoCompaction(f.log.logger, ws.ID, true)
			awaitAutoCompactionSwitch(t, f, tc.level, tc.message)

			// Assert
			if len(f.client.autoCompactions) != 1 || f.client.autoCompactions[0].GetAutoCompaction().GetOff() == nil {
				t.Errorf("asked %+v, want the session asked once to turn it off", f.client.autoCompactions)
			}
			if records := recordsAt(f.log, opAutoCompaction, "error"); len(records) != tc.wantErrors {
				t.Errorf("error records = %v, want %d", records, tc.wantErrors)
			}
		})
	}
}

func TestSwitchAutoCompactionWithNoSessionAsksNoShim(t *testing.T) {
	// Arrange: a workspace whose session never started.
	f := newFleetFixture(t)
	ws := f.workspace("w1")

	// Act
	f.fleet.SwitchAutoCompaction(f.log.logger, ws.ID, true)
	awaitAutoCompactionSwitch(t, f, "info", "the workspace has no live session; its next session starts with the recorded auto-compaction")

	// Assert
	if len(f.client.autoCompactions) != 0 {
		t.Fatalf("asked %+v, want no shim asked", f.client.autoCompactions)
	}
}

func TestAutoCompactionOf(t *testing.T) {
	if got := AutoCompactionOf(true); got.GetOff() == nil {
		t.Errorf("AutoCompactionOf(true) = %v, want off", got)
	}
	if got := AutoCompactionOf(false); got.GetOn() == nil {
		t.Errorf("AutoCompactionOf(false) = %v, want on", got)
	}
}
