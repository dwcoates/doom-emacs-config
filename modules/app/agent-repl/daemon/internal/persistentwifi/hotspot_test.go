package persistentwifi

import (
	"context"
	"strings"
	"testing"
	"time"

	"agent-repld/internal/dlog"
)

func TestHotspotJoinFailed(t *testing.T) {
	cases := []struct {
		name   string
		answer hotspotAnswer
		want   string
	}{
		{name: "sharingd could not be asked", answer: hotspotAnswer{Authorization: "authorized",
			Hotspot: &helperHotspotJoin{Stage: "browse_failed", Error: "Sharing.framework has no SFRemoteHotspotSession"}},
			want: "the hotspot join stopped at browse_failed: sharingd could not be asked which phones it hears: Sharing.framework has no SFRemoteHotspotSession"},
		{name: "no phone of the name, naming the phones heard", answer: hotspotAnswer{Authorization: "authorized",
			Hotspot: &helperHotspotJoin{Stage: "no_phone", PhonesHeard: []string{"An iPad", "A Watch"}}},
			want: "the hotspot join stopped at no_phone: sharingd heard no phone named Test Hotspot over Bluetooth (heard: An iPad, A Watch)"},
		{name: "no phone at all", answer: hotspotAnswer{Authorization: "authorized", Hotspot: &helperHotspotJoin{Stage: "no_phone"}},
			want: "the hotspot join stopped at no_phone: sharingd heard no phone named Test Hotspot over Bluetooth (heard: none)"},
		{name: "the phone did not start its hotspot", answer: hotspotAnswer{Authorization: "authorized",
			Hotspot: &helperHotspotJoin{Stage: "enable_failed", Error: "the phone did not start its hotspot: kNetworkErr"}},
			want: "the hotspot join stopped at enable_failed: the phone did not start its hotspot: kNetworkErr"},
		{name: "macOS did not join the hotspot the phone started", answer: hotspotAnswer{Authorization: "authorized",
			Hotspot: &helperHotspotJoin{Stage: "not_joined", Network: "Test’s Phone", Error: "macOS did not join Test’s Phone within 5.0s of the phone starting its hotspot"}},
			want: "the hotspot join stopped at not_joined: the phone started its hotspot, but macOS did not join Test’s Phone: macOS did not join Test’s Phone within 5.0s of the phone starting its hotspot"},
		{name: "a stage this daemon does not know is named", answer: hotspotAnswer{Authorization: "authorized",
			Hotspot: &helperHotspotJoin{Stage: "paused", Error: "why"}},
			want: `the hotspot join stopped at paused: the Wi-Fi helper named a stage this daemon does not know ("paused"): why`},
		{name: "a helper without Location Services says so", answer: hotspotAnswer{Authorization: "denied",
			Hotspot: &helperHotspotJoin{Stage: "not_joined", Network: "P", Error: "macOS did not join P within 5.0s of the phone starting its hotspot"}},
			want: "the hotspot join stopped at not_joined: the phone started its hotspot, but macOS did not join P: macOS did not join P within 5.0s of the phone starting its hotspot; the Wi-Fi helper is not allowed Location Services (denied), so it names no network"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := hotspotJoinFailed(hotspot, tc.answer)

			// Assert.
			if got.Error() != tc.want {
				t.Fatalf("hotspotJoinFailed = %q, want %q", got, tc.want)
			}
		})
	}
}

func TestDarwinJoinHotspot(t *testing.T) {
	cases := []struct {
		name        string
		said        answer
		wantNetwork string
		wantSteps   dlog.Context
		wantErr     string
	}{
		{name: "a join macOS made names the network, that macOS joined, and each step's time",
			said:        answer{file: `{"authorization":"authorized","hotspot":{"stage":"joined","network":"Test’s Phone","browse_ms":3,"enable_ms":1300,"join_wait_ms":2000}}`},
			wantNetwork: "Test’s Phone",
			wantSteps:   dlog.Context{"stage": "joined", "macos_joined": true, "browse_ms": int64(3), "enable_ms": int64(1300), "join_wait_ms": int64(2000)}},
		{name: "a join macOS did not make says so with its error",
			said:        answer{file: `{"authorization":"authorized","hotspot":{"stage":"not_joined","network":"P","error":"macOS did not join P within 5.0s of the phone starting its hotspot","enable_ms":1900,"join_wait_ms":5000}}`},
			wantNetwork: "P", wantSteps: dlog.Context{"stage": "not_joined", "macos_joined": false, "enable_ms": int64(1900), "join_wait_ms": int64(5000)},
			wantErr: "the hotspot join stopped at not_joined: the phone started its hotspot, but macOS did not join P"},
		{name: "a join that stopped is its stage's error, with the steps it took",
			said:        answer{file: `{"authorization":"authorized","hotspot":{"stage":"no_phone","browse_ms":6000}}`},
			wantNetwork: hotspot, wantSteps: dlog.Context{"stage": "no_phone", "browse_ms": int64(6000)},
			wantErr: "the hotspot join stopped at no_phone: sharingd heard no phone named Test Hotspot over Bluetooth (heard: none)"},
		{name: "a helper that could not try is its error",
			said:        answer{file: `{"authorization":"authorized","error":"no Wi-Fi interface"}`},
			wantNetwork: hotspot, wantSteps: dlog.Context{}, wantErr: "the Wi-Fi helper's no Wi-Fi interface"},
		{name: "an answer naming no join is an error",
			said:        answer{file: `{"authorization":"authorized"}`},
			wantNetwork: hotspot, wantSteps: dlog.Context{}, wantErr: "the Wi-Fi helper's hotspot answer named no join"},
		{name: "a helper that could not be run is the launch's error",
			said:        answer{out: "LSOpenURLsWithRole() failed", code: 1},
			wantNetwork: hotspot, wantErr: "the Wi-Fi helper could not be run"},
		{name: "a helper that answered before open waited keeps the lost wait",
			said:        answer{out: openWaitLostSaid, code: 1, file: `{"authorization":"authorized","hotspot":{"stage":"joined","network":"P"}}`},
			wantNetwork: "P", wantSteps: dlog.Context{"stage": "joined", "macos_joined": true, "launch_wait_lost": "/t/open exited 1: " + openWaitLostSaid}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.r.on(argJoin, tc.said)

			// Act.
			join, err := h.c.host.JoinHotspot(context.Background(), "en0", hotspot)

			// Assert.
			if join.network != tc.wantNetwork || len(join.steps) != len(tc.wantSteps) {
				t.Fatalf("JoinHotspot = %+v, want network %q and steps %+v", join, tc.wantNetwork, tc.wantSteps)
			}
			for k, v := range tc.wantSteps {
				if join.steps[k] != v {
					t.Fatalf("JoinHotspot steps[%s] = %v, want %v", k, join.steps[k], v)
				}
			}
			if (tc.wantErr == "") != (err == nil) || (err != nil && !strings.Contains(err.Error(), tc.wantErr)) {
				t.Fatalf("JoinHotspot error = %v, want %q", err, tc.wantErr)
			}
		})
	}
}

func TestAHotspotJoinPastItsBoundIsAFailedOutcomeNamingTheBound(t *testing.T) {
	// Arrange: the helper never answers.
	h := newHarness(t).standing(pmsetOff, summary(true, "Home"))
	h.c.hotspotJoinBound = 10 * time.Millisecond
	h.r.hangPrefix(argJoin)
	before := h.c.host.Read(context.Background())

	// Act.
	step := h.c.joinHotspot(context.Background(), before)

	// Assert.
	if !step.cut || step.outcome.arm != hotspotFailedArm || !strings.Contains(step.outcome.detail, "the hotspot join did not answer within 10ms (measured 6.6s)") {
		t.Fatalf("joinHotspot = %+v, want a failed outcome cut by its bound", step)
	}
}
