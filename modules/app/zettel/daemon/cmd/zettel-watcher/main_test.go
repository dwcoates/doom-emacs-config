package main

import (
	"context"
	"encoding/hex"
	"errors"
	"testing"
	"time"

	"zettel/logging/buildreport"

	"zettel/daemon/internal/clock/clocktest"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/features"
	"zettel/daemon/internal/hotspotpace"
	"zettel/daemon/internal/slackwatch"
)

func TestNewNonceIsSixteenHexDigitsAndFresh(t *testing.T) {
	// Act
	first, err1 := newNonce()
	second, err2 := newNonce()

	// Assert
	if err1 != nil || err2 != nil || len(first) != 16 || first == second {
		t.Fatalf("newNonce = %q, %q (%v, %v)", first, second, err1, err2)
	}
	if _, err := hex.DecodeString(first); err != nil {
		t.Fatalf("%q is not hex: %v", first, err)
	}
}

func TestTheServiceIsTheWatchersOwn(t *testing.T) {
	// Assert: the shared steps (servicemain) name this service.
	if service.Program != "zettel-watcher" || service.Op != "watcher.service" || service.HolderSocket != holderSocketName || service.Build != buildreport.ServiceWatcher {
		t.Fatalf("service = %+v", service)
	}
}

// hotspotRig runs followHotspot over a scripted watch: each call of the watch
// is handed to calls, and answers what the test sends on its end channel.
type hotspotRig struct {
	pace   *hotspotpace.Pace
	log    *dlog.TestLogger
	clk    *clocktest.Scripted
	opened chan func(on bool)
	end    chan error
	done   chan error
	cancel context.CancelFunc
}

func newHotspotRig(t *testing.T) *hotspotRig {
	t.Helper()
	r := &hotspotRig{log: dlog.NewTestLogger(), clk: clocktest.New(time.Unix(0, 0)), opened: make(chan func(bool)), end: make(chan error), done: make(chan error, 1)}
	r.pace = hotspotpace.New(r.log)
	ctx, cancel := context.WithCancel(context.Background())
	r.cancel = cancel
	t.Cleanup(cancel)
	watch := func(ctx context.Context, take func(bool)) error {
		r.opened <- take
		select {
		case err := <-r.end:
			return err
		case <-ctx.Done():
			return ctx.Err()
		}
	}
	go func() { r.done <- followHotspot(watch, r.pace, r.clk, r.log)(ctx) }()
	return r
}

func TestFollowHotspotMovesThePaceWithEachReading(t *testing.T) {
	// Arrange
	r := newHotspotRig(t)
	take := <-r.opened

	// Act and Assert
	for _, on := range []bool{true, false, true} {
		take(on)
		if r.pace.On() != on {
			t.Fatalf("pace on the hotspot = %v after the reading %v", r.pace.On(), on)
		}
	}
}

func TestFollowHotspotAWatchThatServedEndsAtInfoAndIsReopenedAtTheNormalPace(t *testing.T) {
	// Arrange
	r := newHotspotRig(t)
	take := <-r.opened
	take(true)

	// Act
	r.end <- errors.New("the daemon restarted")
	redial := <-r.clk.Asked
	r.clk.Fire <- time.Time{}
	<-r.opened

	// Assert
	if r.pace.On() {
		t.Fatal("the pace stayed on the hotspot with no watch open")
	}
	if redial != hotspotRedial {
		t.Fatalf("redial wait = %v, want %v", redial, hotspotRedial)
	}
	infos := dlog.FilterRecords(r.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: op})
	errs := dlog.FilterRecords(r.log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: op})
	if len(infos) != 1 || infos[0].Context["cause"] != "the daemon restarted" || len(errs) != 0 {
		t.Fatalf("records = %v, want one INFO naming the cause and no ERROR", r.log.Records())
	}
}

func TestFollowHotspotAWatchThatNeverServedIsRecordedAtError(t *testing.T) {
	// Arrange
	r := newHotspotRig(t)
	<-r.opened

	// Act
	r.end <- errors.New("no daemon")
	<-r.clk.Asked
	r.clk.Fire <- time.Time{}
	<-r.opened

	// Assert
	errs := dlog.FilterRecords(r.log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: op})
	if len(errs) != 1 || errs[0].Context["cause"] != "no daemon" {
		t.Fatalf("records = %v, want one ERROR naming the cause", r.log.Records())
	}
	if r.pace.On() {
		t.Fatal("the pace is on the hotspot though no reading was served")
	}
}

func TestFollowHotspotEndsWithItsContextAndRecordsNothing(t *testing.T) {
	// Arrange
	r := newHotspotRig(t)
	take := <-r.opened
	take(true)

	// Act
	r.cancel()

	// Assert
	if err := <-r.done; err != nil {
		t.Fatalf("the loop = %v, want nil", err)
	}
	if r.pace.On() {
		t.Fatal("the pace stayed on the hotspot after the watch ended")
	}
	if recs := dlog.FilterRecords(r.log.Records(), dlog.RecordQuery{Operation: op}); len(recs) != 0 {
		t.Fatalf("records = %v, want none", recs)
	}
}

func TestFollowHotspotEndsWhileWaitingToReopen(t *testing.T) {
	// Arrange
	r := newHotspotRig(t)
	<-r.opened
	r.end <- errors.New("no daemon")
	<-r.clk.Asked

	// Act
	r.cancel()

	// Assert
	if err := <-r.done; err != nil {
		t.Fatalf("the loop = %v, want nil", err)
	}
}

func TestTheSlackFeaturesOffBuildNoSlackWatcher(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()

	// Act
	slack, err := buildSlack(features.Set{Chesscom: true}, slackwatch.Deps{Log: log})

	// Assert
	if err != nil {
		t.Fatalf("buildSlack = %v", err)
	}
	if _, off := slack.(slackwatch.Off); !off {
		t.Fatalf("slack = %T, want slackwatch.Off", slack)
	}
	logged := false
	for _, r := range log.Records() {
		logged = logged || (r.Operation == opSlack && r.Context["branch"] == "off")
	}
	if !logged {
		t.Fatalf("records = %v, want the off branch logged", log.Records())
	}
}
