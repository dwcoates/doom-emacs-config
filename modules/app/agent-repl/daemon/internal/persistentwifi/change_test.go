package persistentwifi

import (
	"context"
	"errors"
	"fmt"
	"strings"
	"testing"
	"time"

	"agent-repld/internal/dlog"
	"agent-repld/internal/usersetup"
)

func TestPmsetWriteRunsTheGrantedInvocation(t *testing.T) {
	cases := []struct {
		name    string
		answer  answer
		wantErr string
	}{
		{name: "a granted write succeeds", answer: answer{}},
		{name: "a refused write names the invocation", answer: answer{out: "sudo: a password is required", code: 1},
			wantErr: "pmset -a womp 1: "},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.r.on(argPower("womp", "1"), tc.answer)

			// Act.
			err := pmsetWrite(context.Background(), h.r, tools, "womp", "1")

			// Assert.
			if got := h.r.ran(); len(got) != 1 || got[0] != argPower("womp", "1") {
				t.Fatalf("calls = %v, want exactly %q", got, argPower("womp", "1"))
			}
			switch {
			case tc.wantErr == "" && err != nil:
				t.Fatalf("pmsetWrite() error = %v, want nil", err)
			case tc.wantErr != "" && (err == nil || !strings.HasPrefix(err.Error(), tc.wantErr)):
				t.Fatalf("pmsetWrite() error = %v, want one starting %q", err, tc.wantErr)
			}
		})
	}
}

// TestDarwinSleepDisabledWritesEverySettingThroughPmsetWrite pins that the
// power step's writes are each the one granted shape, so a hand-rolled write
// that drifts from the sudoers grant fails here.
func TestDarwinSleepDisabledWritesEverySettingThroughPmsetWrite(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	scriptPower(h.r, "1")

	// Act.
	err := h.c.host.SetSleepDisabled(context.Background(), true)

	// Assert.
	if err != nil {
		t.Fatalf("SetSleepDisabled() error = %v", err)
	}
	var want []string
	for _, s := range powerSettings {
		want = append(want, argPower(s, "1"))
	}
	if got := h.r.ran(); strings.Join(got, "\n") != strings.Join(want, "\n") {
		t.Fatalf("calls = %v, want %v", got, want)
	}
}

func TestErrNoHotspotIsAUserSetupErrorNamingTheVariable(t *testing.T) {
	// Act.
	err := errNoHotspot()

	// Assert.
	if !strings.Contains(err.Error(), EnvHotspot) || !strings.Contains(err.Error(), usersetup.Doc) {
		t.Fatalf("errNoHotspot() = %v, want a user-setup error naming %s", err, EnvHotspot)
	}
}

func TestLastLines(t *testing.T) {
	cases := []struct {
		name string
		out  string
		n    int
		max  int
		want string
	}{
		{name: "fewer lines than kept are all kept", out: "a\nb\n", n: 3, max: 10, want: "a\nb"},
		{name: "only the last lines are kept", out: "a\nb\nc\nd", n: 2, max: 10, want: "c\nd"},
		{name: "blank lines are dropped", out: "a\n\n\nb", n: 5, max: 10, want: "a\nb"},
		{name: "a long line is cut", out: "abcdef", n: 5, max: 3, want: "abc"},
		{name: "nothing is nothing", out: "", n: 5, max: 3, want: ""},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := lastLines(tc.out, tc.n, tc.max)

			// Assert.
			if got != tc.want {
				t.Fatalf("lastLines() = %q, want %q", got, tc.want)
			}
		})
	}
}

// TestJoinOutcome pins the one reading of a helper join's answer that the
// hotspot join and the known join share.
func TestJoinOutcome(t *testing.T) {
	cases := []struct {
		name       string
		err        error
		cut        bool
		wantArm    hotspotOutcomeArm
		wantDetail string
	}{
		{name: "a join its bound cut fails naming the bound and its measurement", err: errors.New("abandoned"), cut: true,
			wantArm: hotspotFailedArm, wantDetail: "the join of Home did not answer within 42s (measured 14.1s): abandoned"},
		{name: "a refusal for another network is its own arm", err: fmt.Errorf("%w: the interface was on Cafe", errOnOtherNetwork),
			wantArm: hotspotOnOtherNetworkArm, wantDetail: "persistentwifi: the interface was on another network, so nothing was joined: the interface was on Cafe"},
		{name: "any other error fails with it", err: errors.New("the join failed"), wantArm: hotspotFailedArm, wantDetail: "the join failed"},
		{name: "a join with an address is joined", wantArm: hotspotJoinedArm},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: an active link with an address.
			h := newHarness(t).standing(pmsetOn, summary(true, ""))

			// Act.
			step := h.c.joinOutcome(context.Background(), hotspotJoin{network: home, steps: dlog.Context{}}, tc.err, tc.cut,
				"the join of Home", knownJoinBound, knownJoinMeasured)

			// Assert.
			if step.outcome.arm != tc.wantArm || step.outcome.detail != tc.wantDetail || step.outcome.network != home || step.cut != tc.cut {
				t.Fatalf("joinOutcome = %+v, want arm %s with detail %q", step, tc.wantArm, tc.wantDetail)
			}
		})
	}
}

// TestEveryHelperJoinRecordSharesOneShape pins joinStepRecord as the record
// both joins keep: the hotspot's adds only the hotspot it named.
func TestEveryHelperJoinRecordSharesOneShape(t *testing.T) {
	// Arrange.
	step := hotspotStep{outcome: hotspotFailed(home, "no address"), steps: dlog.Context{"scan_ms": int64(4100)}}

	// Act.
	known := joinStepRecord("en0", 3, step, 2*time.Second)
	hot := hotspotJoinRecord("en0", 3, hotspot, step, 2*time.Second)

	// Assert.
	if len(hot) != len(known)+1 || hot["hotspot"] != hotspot {
		t.Fatalf("hotspot record %+v, want the known record %+v and the hotspot", hot, known)
	}
	for k, v := range known {
		if hot[k] != v {
			t.Fatalf("hotspot record[%s] = %v, want %v", k, hot[k], v)
		}
	}
	if known["joined"] != false || known["error"] != "no address" || known["took_ms"] != int64(2000) || known["scan_ms"] != int64(4100) {
		t.Fatalf("known record = %+v, want the failure, its time and its steps", known)
	}
}

func TestSavedNetworksIsTheOneBoundedReadOfTheSavedList(t *testing.T) {
	cases := []struct {
		name      string
		said      answer
		hang      bool
		wantNames []string
		wantErr   string
	}{
		{name: "the saved list is read", said: answer{out: savedList(home, hotspot)}, wantNames: []string{home, hotspot}},
		{name: "a list networksetup refuses is its error", said: answer{out: "denied", code: 1},
			wantErr: "/t/networksetup exited 1: denied"},
		{name: "a read past its bound names the bound and its expected time", hang: true,
			wantErr: "the saved networks did not answer within 10ms (expected 60ms)"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.c.savedNetworksBound = 10 * time.Millisecond
			if tc.hang {
				h.r.hangPrefix(argSaved)
			} else {
				h.r.on(argSaved, tc.said)
			}

			// Act.
			names, err := h.c.savedNetworks(context.Background(), "en0")

			// Assert.
			if strings.Join(names, ",") != strings.Join(tc.wantNames, ",") {
				t.Fatalf("savedNetworks = %v, want %v", names, tc.wantNames)
			}
			if (tc.wantErr == "") != (err == nil) || (err != nil && !strings.Contains(err.Error(), tc.wantErr)) {
				t.Fatalf("savedNetworks error = %v, want %q", err, tc.wantErr)
			}
		})
	}
}
