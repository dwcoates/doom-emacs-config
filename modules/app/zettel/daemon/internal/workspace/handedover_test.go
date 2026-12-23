package workspace

import (
	"context"
	"errors"
	"fmt"
	"testing"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/bringup"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/shimclient"
)

// A START IN FLIGHT WHEN ITS WORKSPACE IS HANDED OVER serves nothing: the
// handover lands while the bring-up probes the socket (the start's own first
// step), exactly as a deploy's transfer lands under a selection-triggered
// start (e2e TestEmacsHandoverTransfersAtFreeness, 2026-10-03).
func TestAStartAHandoverLandsUnderLeavesItsShimToTheSuccessor(t *testing.T) {
	tests := []struct {
		name  string
		check func(t *testing.T, f *fleetFixture, err error)
	}{
		{"the start answers that it was handed over", func(t *testing.T, _ *fleetFixture, err error) {
			if !errors.Is(err, ErrShimTaken) || !errors.Is(err, bringup.ErrNotServed) {
				t.Fatalf("Start = %v, want ErrShimTaken (and so bringup.ErrNotServed)", err)
			}
		}},
		{"its shim is detached, never stopped", func(t *testing.T, f *fleetFixture, _ error) {
			if f.client.detached != 1 || len(f.client.kills) != 0 {
				t.Fatalf("detached = %d, killed = %t; want the shim detached once and left running", f.client.detached, len(f.client.kills) != 0)
			}
		}},
		{"the serving row is not claimed back", func(t *testing.T, f *fleetFixture, _ error) {
			if len(f.db.claims) != 0 {
				t.Fatalf("serving claims = %v, want none after the handover", f.db.claims)
			}
		}},
		{"no session is held", func(t *testing.T, f *fleetFixture, _ error) {
			if f.fleet.Live("w1") {
				t.Fatal("the fleet holds a session for a workspace it handed over")
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.onSocketProbe = func(string) {
				if _, err := f.fleet.HandOver(ws.ID); err != nil {
					t.Fatalf("HandOver: %v", err)
				}
			}

			// Act.
			err := f.fleet.Start(context.Background(), ws.ID)

			// Assert.
			tt.check(t, f, err)
		})
	}
}

// A HANDOVER THAT LANDS WHILE StartSession RUNS takes the held shim: it is
// detached for the successor, and the start serves nothing.
func TestAHandoverLandingWhileTheStartRunsTakesItsHeldShim(t *testing.T) {
	tests := []struct {
		name  string
		check func(t *testing.T, f *fleetFixture, err error)
	}{
		{"the start answers that its shim was taken", func(t *testing.T, _ *fleetFixture, err error) {
			if !errors.Is(err, ErrShimTaken) || !errors.Is(err, bringup.ErrNotServed) {
				t.Fatalf("Start = %v, want ErrShimTaken (and so bringup.ErrNotServed)", err)
			}
		}},
		{"its shim is detached once, never stopped", func(t *testing.T, f *fleetFixture, _ error) {
			if f.client.detached != 1 || len(f.client.kills) != 0 {
				t.Fatalf("detached = %d, stops = %d; want one detach and no stop", f.client.detached, len(f.client.kills))
			}
		}},
		{"the serving row is claimed only at the spawn", func(t *testing.T, f *fleetFixture, _ error) {
			if len(f.db.claims) != 1 {
				t.Fatalf("serving claims = %v, want the spawn's alone", f.db.claims)
			}
		}},
		{"nothing is held", func(t *testing.T, f *fleetFixture, _ error) {
			if f.fleet.Held("w1") {
				t.Fatal("the fleet holds a shim for a workspace it handed over")
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			f.client.onStart = func() {
				if _, err := f.fleet.HandOver(ws.ID); err != nil {
					t.Fatalf("HandOver: %v", err)
				}
			}

			// Act.
			err := f.fleet.Start(context.Background(), ws.ID)

			// Assert.
			tt.check(t, f, err)
		})
	}
}

// A RECLAIMED WORKSPACE IS SERVED AGAIN: a transfer that failed after its
// HandOver gives the workspace back, and a start then serves it here.
func TestAReclaimedWorkspaceIsServedByItsNextStart(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	ws := f.workspace("w1")
	if _, err := f.fleet.HandOver(ws.ID); err != nil {
		t.Fatalf("HandOver: %v", err)
	}
	f.fleet.Reclaimed(ws.ID)

	// Act.
	err := f.fleet.Start(context.Background(), ws.ID)

	// Assert.
	if err != nil || !f.fleet.Live(ws.ID) || len(f.db.claims) != 1 {
		t.Fatalf("Start = %v, live = %t, claims = %v; want the reclaimed workspace served", err, f.fleet.Live(ws.ID), f.db.claims)
	}
}

// A HANDOVER OF ONE WORKSPACE LEAVES EVERY OTHER WORKSPACE'S START ALONE.
func TestAHandoverOfOneWorkspaceLeavesAnothersStartServing(t *testing.T) {
	// Arrange.
	f := newFleetFixture(t)
	f.workspace("w1")
	other := f.workspace("w2")
	if _, err := f.fleet.HandOver("w1"); err != nil {
		t.Fatalf("HandOver: %v", err)
	}

	// Act.
	err := f.fleet.Start(context.Background(), other.ID)

	// Assert.
	if err != nil || !f.fleet.Live(other.ID) {
		t.Fatalf("Start(w2) = %v, live = %t; want it served", err, f.fleet.Live(other.ID))
	}
}

// TestShimTakenFromLabelsEveryStartPathTheSameWay pins the one function both
// start paths (the cold start's bring-up and the cold gate's re-open) label
// their failure through: a start whose shim the fleet no longer holds, and a
// call the handover's Detach cut (shimclient.ErrDetached), are each its shim
// taken; a failure on a shim still held is the start's own.
func TestShimTakenFromLabelsEveryStartPathTheSameWay(t *testing.T) {
	tests := []struct {
		name      string
		held      bool
		err       error
		wantTaken bool
	}{
		{name: "no failure is never taken", held: true, err: nil, wantTaken: false},
		{name: "a failure on a held shim is the start's own", held: true, err: errFake, wantTaken: false},
		{name: "a failure once the fleet let the shim go is taken", held: false, err: errFake, wantTaken: true},
		{name: "a call the handover's detach cut is taken while the shim is still held", held: true,
			err: fmt.Errorf("%w: unavailable: unexpected EOF", shimclient.ErrDetached), wantTaken: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: w1 is brought up, so the fleet holds its client; a
			// handover lets it go.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			if err := f.fleet.Start(context.Background(), ws.ID); err != nil {
				t.Fatalf("Start: %v", err)
			}
			if !tt.held {
				if _, err := f.fleet.HandOver(ws.ID); err != nil {
					t.Fatalf("HandOver: %v", err)
				}
			}

			// Act.
			got := f.fleet.shimTakenFrom(ws.ID, f.client, tt.err)

			// Assert.
			if (got != nil) != tt.wantTaken {
				t.Fatalf("shimTakenFrom = %v, want taken %v", got, tt.wantTaken)
			}
			if tt.wantTaken && (!errors.Is(got, ErrShimTaken) || !errors.Is(got, tt.err)) {
				t.Fatalf("shimTakenFrom = %v, want ErrShimTaken wrapping the failure", got)
			}
		})
	}
}

// A COLD GATE'S RE-OPEN WHOSE SUMMARY THE HANDOVER CUT is the handover's
// doing: the compaction ran on the shim the handover detached, so the re-open
// answers that its shim was taken, which the gate's answer reads as abandoned
// (no fault, no gate stood again) and the gate pass as a pass to run again at
// the successor. MEASURED, deploy 2026-12-06T01:58:56Z: sidebar-space-wire's
// 47s compaction was cut by the handover and recorded as a failed re-open.
func TestAReopenWhoseSummaryTheHandoverCutAnswersItsShimTaken(t *testing.T) {
	tests := []struct {
		name  string
		check func(t *testing.T, f *fleetFixture, err error)
	}{
		{"the re-open answers that its shim was taken", func(t *testing.T, _ *fleetFixture, err error) {
			if !errors.Is(err, ErrShimTaken) || !errors.Is(err, shimclient.ErrDetached) {
				t.Fatalf("ResumeCold = %v, want ErrShimTaken wrapping the detached call", err)
			}
		}},
		{"the summary's cut is recorded at info, never as a failed call", func(t *testing.T, f *fleetFixture, _ error) {
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "info",
				Message: "the SummarizeConversation call ended in the handover of its shim to a successor"}); !ok {
				t.Fatalf("records = %+v, want the cut at info", f.log.logger.Records())
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: opSummarize}); ok {
				t.Fatalf("records = %+v, want no summarize error", f.log.logger.Records())
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a parked gate whose compaction the handover's detach
			// cuts, as the shim client reports it.
			f := newFleetFixture(t)
			ws := f.workspace("w1")
			parkedGate(t, f, ws)
			f.client.summarizeErr = fmt.Errorf("%w: unavailable: unexpected EOF", shimclient.ErrDetached)

			// Act.
			err := f.fleet.ResumeCold(context.Background(), ws.ID, ColdResume{VendorSessionID: "vendor-1",
				Remediation: &conversationv1.SessionColdRemediation{Remediation: &conversationv1.SessionColdRemediation_Compact{Compact: wantSummarizer}}})

			// Assert.
			tt.check(t, f, err)
		})
	}
}
