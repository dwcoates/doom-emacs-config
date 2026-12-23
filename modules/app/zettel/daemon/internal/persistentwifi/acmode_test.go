package persistentwifi

import (
	"context"
	"errors"
	"testing"

	"zettel/daemon/internal/dlog"
)

const (
	msgForcedOn      = "AC power forced persistent wifi mode on over the stored choice"
	msgStoredBack    = "the machine left AC power; the stored persistent wifi mode choice applies again"
	msgHoldFailed    = "the persistent wifi mode could not be held to its effective state; it is tried again on the next change"
	msgHoldAbandoned = "the persistent wifi mode write was abandoned by its caller; nothing is recorded"
)

func modeInfos(h *harness, msg string) []dlog.Record {
	return dlog.FilterRecords(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opMode, Message: msg})
}

func TestEffectiveMode(t *testing.T) {
	cases := []struct {
		name     string
		source   powerSourceKind
		storedOn bool
		lid      lidKind
		want     bool
	}{
		{"stored on, ac, lid open", powerSourceAC, true, lidOpen, true},
		{"stored on, ac, lid closed", powerSourceAC, true, lidClosed, true},
		{"stored off, ac, lid open", powerSourceAC, false, lidOpen, true},
		{"stored off, ac, lid closed", powerSourceAC, false, lidClosed, true},
		{"stored on, battery, lid open", powerSourceBattery, true, lidOpen, true},
		{"stored on, battery, lid closed", powerSourceBattery, true, lidClosed, true},
		{"stored off, battery, lid open", powerSourceBattery, false, lidOpen, false},
		{"stored off, battery, lid closed", powerSourceBattery, false, lidClosed, false},
		{"stored off, source unheard", powerSourceUnheard, false, lidOpen, false},
		{"stored off, source unwatched", powerSourceUnwatched, false, lidClosed, false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := effectiveMode(tc.source, tc.storedOn)

			// Assert
			if got != tc.want {
				t.Fatalf("effectiveMode(%v, %v) = %v, want %v (lid %v does not enter it)", tc.source, tc.storedOn, got, tc.want, tc.lid)
			}
		})
	}
}

// acHarness is a controller whose first read found the mode as pmset says and
// whose stored choice is storedOn.
func acHarness(t *testing.T, pmsetOn, storedOn bool) *harness {
	t.Helper()
	h := closedHarness(t, "0").standing(pmsetIn(pmsetOn, "0"), summary(true, "Home"))
	h.stored.rec = &StoredMode{On: storedOn}
	h.c.Refresh(context.Background())
	h.r.on(argPower("disablesleep", "1"), answer{})
	h.r.on(argPower("disablesleep", "0"), answer{})
	h.r.on(argPower("networkoversleep", "1"), answer{})
	h.r.on(argPower("networkoversleep", "0"), answer{})
	h.r.on(argPower("womp", "1"), answer{})
	h.r.on(argPower("womp", "0"), answer{})
	return h
}

func TestHearingACForcesTheModeOnWithoutOverwritingTheChoice(t *testing.T) {
	// Arrange: the user's choice is off and the host runs off.
	h := acHarness(t, false, false)
	h.r.on(argPmsetRead, answer{out: pmsetIn(false, "0")}, answer{out: pmsetIn(true, "0")})

	// Act
	h.hearSource(PowerAC)

	// Assert
	if h.r.count(argPower("disablesleep", "1")) != 1 {
		t.Fatalf("calls = %v, want one disablesleep 1", h.r.ran())
	}
	if h.stored.rec.On || h.c.storedOn {
		t.Fatal("AC power overwrote the stored choice")
	}
	forced := modeInfos(h, msgForcedOn)
	if len(forced) != 1 || forced[0].Context["trigger"] != "power_source_ac" || forced[0].Context["stored_on"] != false {
		t.Fatalf("INFO records = %+v, want one forced-edge record", h.records(dlog.LevelInfo, opMode))
	}
	if hold := h.c.last.GetAcHold(); hold == nil || hold.GetStoredOn() {
		t.Fatalf("standing ac_hold = %v, want set with stored_on false", hold)
	}
}

func TestLeavingACAppliesTheStoredChoice(t *testing.T) {
	// Arrange: AC held the mode on over a stored off.
	h := acHarness(t, true, false)
	h.hearSource(PowerAC)
	h.r.on(argPmsetRead, answer{out: pmsetIn(true, "0")}, answer{out: pmsetIn(false, "0")})

	// Act
	h.hearSource(PowerBattery)

	// Assert
	if h.r.count(argPower("disablesleep", "0")) != 1 {
		t.Fatalf("calls = %v, want one disablesleep 0", h.r.ran())
	}
	back := modeInfos(h, msgStoredBack)
	if len(back) != 1 || back[0].Context["trigger"] != "power_source_battery" {
		t.Fatalf("INFO records = %+v, want one stored-choice record", h.records(dlog.LevelInfo, opMode))
	}
	if h.c.last.GetAcHold() != nil {
		t.Fatal("ac_hold still set on battery")
	}
}

func TestLeavingACWithStoredOnWritesNothing(t *testing.T) {
	// Arrange
	h := acHarness(t, true, true)
	h.hearSource(PowerAC)

	// Act
	h.hearSource(PowerBattery)

	// Assert
	if n := h.r.count(argPower("disablesleep", "0")) + h.r.count(argPower("disablesleep", "1")); n != 0 {
		t.Fatalf("calls = %v, want no disablesleep write", h.r.ran())
	}
}

func TestServiceStartOnACForcesTheMode(t *testing.T) {
	// Arrange: a restart; the host runs off, the stored choice is off.
	h := acHarness(t, false, false)
	h.r.on(argPmsetRead, answer{out: pmsetIn(false, "0")}, answer{out: pmsetIn(true, "0")})

	// Act: the power-source watch's first heard state.
	h.hearSource(PowerAC)

	// Assert
	if h.r.count(argPower("disablesleep", "1")) != 1 || len(modeInfos(h, msgForcedOn)) != 1 {
		t.Fatalf("calls = %v, want the mode forced on once at start", h.r.ran())
	}
}

func TestFirstBootKeepsTheHostsModeAsTheChoice(t *testing.T) {
	// Arrange: no stored choice; the host runs on.
	h := newHarness(t).standing(pmsetIn(true, "0"), summary(true, "Home"))

	// Act
	h.c.Refresh(context.Background())

	// Assert
	if h.stored.rec == nil || !h.stored.rec.On {
		t.Fatalf("stored = %v, want on kept from the host's mode", h.stored.rec)
	}
}

func TestAnUnreadableStoredChoiceIsRecordedAtError(t *testing.T) {
	// Arrange
	h := newHarness(t).standing(pmsetIn(false, "0"), summary(true, "Home"))
	h.stored.loadErr = errors.New("disk gone")

	// Act
	h.c.Refresh(context.Background())

	// Assert
	errs := dlog.FilterRecords(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opMode})
	if len(errs) != 1 || errs[0].Context["cause"] != "disk gone" {
		t.Fatalf("ERROR records = %+v, want one naming the cause", errs)
	}
}

func TestTogglingOnACChangesOnlyTheStoredChoice(t *testing.T) {
	// Arrange: on AC with stored on, host on.
	h := acHarness(t, true, true)
	h.hearSource(PowerAC)

	// Act
	resp := h.c.Update(context.Background(), update("toggle"))

	// Assert
	if resp.GetSuccess() == nil {
		t.Fatalf("Update() = %v, want success", resp)
	}
	if h.stored.rec.On {
		t.Fatal("the toggle did not store off")
	}
	if h.r.count(argPower("disablesleep", "0")) != 0 || h.r.count(argPower("disablesleep", "1")) != 1 {
		t.Fatalf("calls = %v, want the host held on", h.r.ran())
	}
	if hold := resp.GetSuccess().GetState().GetAcHold(); hold == nil || hold.GetStoredOn() {
		t.Fatalf("success standing ac_hold = %v, want set with stored_on false", hold)
	}
}

func TestAnUpdateWhoseChoiceCannotBeKeptChangesNothing(t *testing.T) {
	// Arrange
	h := acHarness(t, true, true)
	h.stored.saveErr = errors.New("read-only")

	// Act
	resp := h.c.Update(context.Background(), update("off"))

	// Assert
	if unkept := resp.GetError().GetChoiceUnkept(); unkept == nil || unkept.GetDetail() != "read-only" || h.r.count(argPower("disablesleep", "0")) != 0 {
		t.Fatalf("Update() = %v with calls %v, want the choice unkept and no write", resp, h.r.ran())
	}
	errs := dlog.FilterRecords(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opUpdate})
	if len(errs) != 1 || errs[0].Context["cause"] != "read-only" {
		t.Fatalf("ERROR records = %+v, want one naming the cause", errs)
	}
}

// hearACWhileTheHoldIsAbandoned hears AC power over a stored off on a host
// running off, with the caller's context ending while the forcing write runs:
// the daemon standing down mid-write.
func hearACWhileTheHoldIsAbandoned(t *testing.T) *harness {
	t.Helper()
	h := acHarness(t, false, false)
	ctx, cancel := context.WithCancel(context.Background())
	t.Cleanup(cancel)
	h.r.whileRunning(argPower("disablesleep", "1"), func(context.Context) { cancel() })
	h.r.on(argPower("disablesleep", "1"), answer{err: context.Canceled})
	h.c.powerSourceHeard(ctx, heardPowerSource(PowerAC))
	return h
}

func TestAnAbandonedModeHoldRecordsNoError(t *testing.T) {
	// Arrange and act
	h := hearACWhileTheHoldIsAbandoned(t)

	// Assert
	if errs := h.records(dlog.LevelError, opMode); len(errs) != 0 {
		t.Fatalf("ERROR records = %+v, want none for a write its caller abandoned", errs)
	}
}

func TestAnAbandonedModeHoldIsRecordedAsAbandoned(t *testing.T) {
	// Arrange and act
	h := hearACWhileTheHoldIsAbandoned(t)

	// Assert
	abandoned := modeInfos(h, msgHoldAbandoned)
	if len(abandoned) != 1 || abandoned[0].Context["cause"] != context.Canceled.Error() || abandoned[0].Context["trigger"] != "power_source_ac" {
		t.Fatalf("INFO records = %+v, want one abandonment naming the context's end", h.records(dlog.LevelInfo, opMode))
	}
}

func TestAFailedModeHoldUnderALiveContextIsRecordedAtError(t *testing.T) {
	// Arrange: the forcing write is refused while the daemon runs on.
	h := acHarness(t, false, false)
	h.r.on(argPower("disablesleep", "1"), answer{out: "sudo: a password is required", code: 1})

	// Act
	h.hearSource(PowerAC)

	// Assert
	errs := dlog.FilterRecords(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opMode, Message: msgHoldFailed})
	if len(errs) != 1 || errs[0].Context["trigger"] != "power_source_ac" || errs[0].Context["cause"] == "" {
		t.Fatalf("ERROR records = %+v, want one failed hold naming its cause", h.records(dlog.LevelError, opMode))
	}
	if abandoned := modeInfos(h, msgHoldAbandoned); len(abandoned) != 0 {
		t.Fatalf("INFO records = %+v, want no abandonment under a live context", abandoned)
	}
}
