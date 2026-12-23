package persistentwifi

import (
	"context"
	"errors"
	"slices"
	"testing"

	"zettel/daemon/internal/dlog"
)

func TestQuietWanted(t *testing.T) {
	tests := []struct {
		name     string
		lid      lidKind
		mode     modeKnown
		standing bool
		want     bool
	}{
		{name: "closed and on enters", lid: lidClosed, mode: modeIsOn, want: true},
		{name: "closed and off stays out", lid: lidClosed, mode: modeIsOff},
		{name: "closed and off leaves", lid: lidClosed, mode: modeIsOff, standing: true},
		{name: "closed with an unknown mode keeps a standing state", lid: lidClosed, mode: modeUnknown, standing: true, want: true},
		{name: "closed with an unknown mode enters nothing", lid: lidClosed, mode: modeUnknown},
		{name: "open and on leaves", lid: lidOpen, mode: modeIsOn, standing: true},
		{name: "no lid never enters", lid: lidNone, mode: modeIsOn},
		{name: "an unwatched lid leaves", lid: lidUnwatched, mode: modeIsOn, standing: true},
		{name: "an unheard lid leaves even with an unknown mode", lid: lidUnheard, mode: modeUnknown, standing: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := quietWanted(tt.lid, tt.mode, tt.standing)

			// Assert
			if got != tt.want {
				t.Fatalf("quietWanted(%v, %v, %v) = %v, want %v", tt.lid, tt.mode, tt.standing, got, tt.want)
			}
		})
	}
}

func TestFormatLevelIsTheShortestDecimal(t *testing.T) {
	tests := []struct {
		level float64
		want  string
	}{
		{level: 0, want: "0"},
		{level: 0.81, want: "0.81"},
		{level: 1, want: "1"},
	}
	for _, tt := range tests {
		t.Run(tt.want, func(t *testing.T) {
			// Act and assert
			if got := formatLevel(tt.level); got != tt.want {
				t.Fatalf("formatLevel(%v) = %q, want %q", tt.level, got, tt.want)
			}
		})
	}
}

func TestUpdateMovesTheQuietStateByTheLid(t *testing.T) {
	tests := []struct {
		name        string
		lid         lidKind
		action      string
		quietBefore bool
		script      func(*harness)
		wantArm     string
		wantFreezer []string
		wantQuiet   bool
	}{
		{name: "on with the lid closed sleeps the display and freezes", lid: lidClosed, action: "on",
			script:  func(h *harness) { h.r.on(argDisplaySleep, answer{}) },
			wantArm: "slept", wantFreezer: []string{"freeze:update"}, wantQuiet: true},
		{name: "on with the lid open moves nothing", lid: lidOpen, action: "on",
			wantArm: "unchanged", wantFreezer: []string{"thaw:update"}},
		{name: "off with the quiet state standing wakes and thaws", lid: lidClosed, action: "off", quietBefore: true,
			script:  func(h *harness) { h.r.on(argDisplayWake, answer{}) },
			wantArm: "woke", wantFreezer: []string{"thaw:update"}},
		{name: "on with the display sleep failing answers failed and stays quiet", lid: lidClosed, action: "on",
			script:  func(h *harness) { h.r.on(argDisplaySleep, answer{out: "refused", code: 1}) },
			wantArm: "failed", wantFreezer: []string{"freeze:update"}, wantQuiet: true},
		{name: "off with the wake failing answers failed and leaves anyway", lid: lidClosed, action: "off", quietBefore: true,
			script:  func(h *harness) { h.r.on(argDisplayWake, answer{out: "refused", code: 1}) },
			wantArm: "failed", wantFreezer: []string{"thaw:update"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			before, after := pmsetOff, pmsetOn
			if tt.action == "off" {
				before, after = pmsetOn, pmsetOff
			}
			h := newHarness(t).withLid(tt.lid)
			h.r.on(argPmsetRead, answer{out: before}, answer{out: after})
			h.r.on(argPorts, answer{out: ports})
			if tt.action == "on" {
				h.r.on(argSummary, answer{out: summary(true, hotspot)})
			} else {
				h.r.on(argSummary, answer{out: summary(true, "Home")})
			}
			scriptPower(h.r, map[string]string{"on": "1", "off": "0"}[tt.action])
			if tt.quietBefore {
				h.c.quiet, h.c.displayAsleep = true, true
			}
			if tt.script != nil {
				tt.script(h)
			}

			// Act
			resp := h.c.Update(context.Background(), update(tt.action))

			// Assert
			display := resp.GetSuccess().GetDisplay()
			if display == nil || displayArm(display) != tt.wantArm {
				t.Fatalf("display = %v (calls %v), want %s", display, h.r.ran(), tt.wantArm)
			}
			if !slices.Equal(h.freezer.calls, tt.wantFreezer) {
				t.Fatalf("freezer calls %v, want %v", h.freezer.calls, tt.wantFreezer)
			}
			if got := resp.GetSuccess().GetState().GetQuiet() != nil; got != tt.wantQuiet {
				t.Fatalf("standing quiet = %v, want %v", got, tt.wantQuiet)
			}
			if tt.wantArm == "failed" && len(h.records(dlog.LevelError, opDisplay)) != 1 {
				t.Fatalf("ERROR records = %+v, want the one failed display step", h.records(dlog.LevelError, opDisplay))
			}
		})
	}
}

func TestRefreshUndoesAnEarlierBuildsLidDim(t *testing.T) {
	tests := []struct {
		name       string
		level      *float64
		getErr     error
		clearErr   error
		toolExists bool
		setFails   bool
		wantSet    bool
		wantKept   bool
		wantErrors int
		wantInfos  int
	}{
		{name: "no dim kept touches nothing", toolExists: true},
		{name: "a kept dim is set back and cleared", level: ptr(0.6), toolExists: true, wantSet: true, wantInfos: 1},
		{name: "an unreadable dim is recorded", getErr: errors.New("disk"), toolExists: true, wantErrors: 1},
		{name: "a missing tool keeps the dim", level: ptr(0.6), wantKept: true, wantErrors: 1},
		{name: "a failed set keeps the dim", level: ptr(0.6), toolExists: true, setFails: true, wantSet: true, wantKept: true, wantErrors: 1},
		{name: "a failed clear is recorded", level: ptr(0.6), toolExists: true, clearErr: errors.New("locked"), wantSet: true, wantKept: true, wantErrors: 1},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t).standing(pmsetOff, summary(true, "Home"))
			h.dims.level, h.dims.getErr, h.dims.clearErr = tt.level, tt.getErr, tt.clearErr
			h.exists[tools.Brightness] = tt.toolExists
			if tt.setFails {
				h.r.on(argBrightness("0.6"), answer{out: "IOKit", code: 1})
			} else {
				h.r.on(argBrightness("0.6"), answer{})
			}

			// Act
			h.c.Refresh(context.Background())

			// Assert
			if got := h.r.count(argBrightness("0.6")) == 1; got != tt.wantSet {
				t.Fatalf("set the level = %v (calls %v), want %v", got, h.r.ran(), tt.wantSet)
			}
			if got := h.dims.kept() != nil; got != tt.wantKept {
				t.Fatalf("dim kept = %v, want %v", got, tt.wantKept)
			}
			if got := len(h.records(dlog.LevelError, opDisplay)); got != tt.wantErrors {
				t.Fatalf("ERROR records = %d, want %d", got, tt.wantErrors)
			}
			if got := len(h.records(dlog.LevelInfo, opDisplay)); got != tt.wantInfos {
				t.Fatalf("INFO records = %d, want %d", got, tt.wantInfos)
			}
		})
	}
}

func TestUndoingAnEarlierBuildsLidDimAbandonedByItsCaller(t *testing.T) {
	const msgAbandoned = "undoing an earlier build's lid dim was abandoned by its caller at its {step}; nothing is recorded"
	steps := []struct {
		step   string
		script func(h *harness)
	}{
		{step: "read", script: func(h *harness) { h.dims.getErr = context.Canceled }},
		{step: "set", script: func(h *harness) { h.r.on(argBrightness("0.6"), answer{err: context.Canceled}) }},
		{step: "clear", script: func(h *harness) {
			h.r.on(argBrightness("0.6"), answer{})
			h.dims.clearErr = context.Canceled
		}},
	}
	asserts := []struct {
		name   string
		assert func(t *testing.T, h *harness, step string)
	}{
		{name: "records no ERROR", assert: func(t *testing.T, h *harness, _ string) {
			if errs := h.records(dlog.LevelError, opDisplay); len(errs) != 0 {
				t.Fatalf("ERROR records = %+v, want none", errs)
			}
		}},
		{name: "records one abandonment naming its step and the context's end", assert: func(t *testing.T, h *harness, step string) {
			var got []dlog.Record
			for _, r := range h.records(dlog.LevelInfo, opDisplay) {
				if r.Template == msgAbandoned {
					got = append(got, r)
				}
			}
			if len(got) != 1 || got[0].Context["step"] != step || got[0].Context["cause"] != context.Canceled.Error() {
				t.Fatalf("INFO records = %+v, want one abandonment at its %s", h.records(dlog.LevelInfo, opDisplay), step)
			}
		}},
	}
	for _, st := range steps {
		for _, a := range asserts {
			t.Run(st.step+" "+a.name, func(t *testing.T) {
				// Arrange: the boot's context has ended, the daemon standing
				// down while it undoes the dim.
				h := newHarness(t).standing(pmsetOff, summary(true, "Home"))
				h.dims.level = ptr(0.6)
				h.exists[tools.Brightness] = true
				st.script(h)
				ctx, cancel := context.WithCancel(context.Background())
				cancel()

				// Act
				h.c.Refresh(ctx)

				// Assert
				a.assert(t, h, st.step)
			})
		}
	}
}

func ptr(f float64) *float64 { return &f }

func TestADisplayStepItsCallerAbandonedIsRecordedAsAbandoned(t *testing.T) {
	const (
		msgSleepAbandoned = "the display sleep was abandoned by its caller; nothing is recorded"
		msgWakeAbandoned  = "the display wake was abandoned by its caller; nothing is recorded"
	)
	tests := []struct {
		name   string
		step   string
		assert func(t *testing.T, h *harness)
	}{
		{name: "an abandoned sleep records no ERROR", step: argDisplaySleep, assert: func(t *testing.T, h *harness) {
			if errs := h.records(dlog.LevelError, opDisplay); len(errs) != 0 {
				t.Fatalf("ERROR records = %+v, want none", errs)
			}
		}},
		{name: "an abandoned sleep records one abandonment naming the context's end", step: argDisplaySleep, assert: func(t *testing.T, h *harness) {
			got := dlog.FilterRecords(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opDisplay, Message: msgSleepAbandoned})
			if len(got) != 1 || got[0].Context["cause"] != context.Canceled.Error() || got[0].Context["trigger"] != "lid_closed" {
				t.Fatalf("INFO records = %+v, want one abandonment", h.records(dlog.LevelInfo, opDisplay))
			}
		}},
		{name: "an abandoned sleep keeps no cause", step: argDisplaySleep, assert: func(t *testing.T, h *harness) {
			if h.c.displayCause != "" {
				t.Fatalf("display cause = %q, want none kept", h.c.displayCause)
			}
		}},
		{name: "an abandoned wake records no ERROR", step: argDisplayWake, assert: func(t *testing.T, h *harness) {
			if errs := h.records(dlog.LevelError, opDisplay); len(errs) != 0 {
				t.Fatalf("ERROR records = %+v, want none", errs)
			}
		}},
		{name: "an abandoned wake records one abandonment naming the context's end", step: argDisplayWake, assert: func(t *testing.T, h *harness) {
			got := dlog.FilterRecords(h.log.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opDisplay, Message: msgWakeAbandoned})
			if len(got) != 1 || got[0].Context["cause"] != context.Canceled.Error() || got[0].Context["trigger"] != "lid_open" {
				t.Fatalf("INFO records = %+v, want one abandonment", h.records(dlog.LevelInfo, opDisplay))
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the step's call ends its caller's context while it
			// runs, the daemon standing down mid-step.
			h := newHarness(t).standing(pmsetOn, summary(true, "Home"))
			h.r.on(argDisplaySleep, answer{})
			ctx, cancel := context.WithCancel(context.Background())
			t.Cleanup(cancel)
			h.r.whileRunning(tt.step, func(context.Context) { cancel() })
			h.r.on(tt.step, answer{err: context.Canceled})
			lid := LidClosed
			if tt.step == argDisplayWake {
				h.hear(LidClosed)
				lid = LidOpen
			}

			// Act
			h.c.lidHeard(ctx, heardLid(lid))

			// Assert
			tt.assert(t, h)
		})
	}
}
