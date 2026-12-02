package persistentwifi

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"slices"
	"testing"
	"time"

	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"

	"google.golang.org/protobuf/proto"

	"agent-repld/internal/dlog"
)

// Argv keys of every warp-cli call.
const (
	argWarpStatus     = "/t/warp-cli --accept-tos status"
	argWarpDisconnect = "/t/warp-cli --accept-tos disconnect"
	argWarpConnect    = "/t/warp-cli --accept-tos connect"
	warpConnected     = "Status update: Connected\nNetwork: healthy\n"
	warpDisconnected  = "Status update: Disconnected\nReason: Manual Disconnection\n"
)

// warpHarness is a harness with the WARP pause turned on, standing on LINK.
func warpHarness(t *testing.T, link string) *warpTest {
	t.Helper()
	h := newHarness(t)
	h.c.cfg.PauseWarp = true
	h.standing(pmsetOff, link)
	return &warpTest{h}
}

type warpTest struct{ *harness }

// warpRuns answers the warp-cli calls made, in order.
func (h *warpTest) warpRuns() []string {
	var out []string
	for _, c := range h.r.ran() {
		if c == argWarpStatus || c == argWarpDisconnect || c == argWarpConnect {
			out = append(out, c)
		}
	}
	return out
}

// onlyRecord answers the one record at level for the WARP operation.
func (h *warpTest) onlyRecord(t *testing.T, level string) dlog.Record {
	t.Helper()
	recs := h.records(level, opWarp)
	if len(recs) != 1 {
		t.Fatalf("%s %s records = %d (%v), want 1", level, opWarp, len(recs), recs)
	}
	return recs[0]
}

func TestPauseWarpFromEnv(t *testing.T) {
	cases := []struct {
		name    string
		value   string
		want    bool
		wantErr bool
	}{
		{name: "unset never touches WARP", value: "", want: false},
		{name: "off never touches WARP", value: "off", want: false},
		{name: "on pauses WARP", value: "on", want: true},
		{name: "any other value is refused", value: "yes", wantErr: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			getenv := func(k string) string {
				switch k {
				case EnvPauseWarp:
					return tc.value
				case "HOME":
					return "/home/u"
				}
				return ""
			}

			// Act.
			cfg, err := configFromEnv("darwin", getenv)

			// Assert.
			if (err != nil) != tc.wantErr {
				t.Fatalf("configFromEnv() error = %v, wantErr %v", err, tc.wantErr)
			}
			if cfg.PauseWarp != tc.want {
				t.Fatalf("PauseWarp = %v, want %v", cfg.PauseWarp, tc.want)
			}
		})
	}
}

func TestConfigResolvesWarpCli(t *testing.T) {
	cases := []struct {
		name, goos, dir, want string
	}{
		{name: "macOS's installed link", goos: "darwin", want: "/usr/local/bin/warp-cli"},
		{name: "Linux's package path", goos: "linux", want: "/usr/bin/warp-cli"},
		{name: "the tools dir's fake", goos: "darwin", dir: "/fake", want: "/fake/warp-cli"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			getenv := func(k string) string {
				switch k {
				case EnvToolsDir:
					return tc.dir
				case EnvLid:
					if tc.dir != "" {
						return "open"
					}
				case EnvPowerSource:
					if tc.dir != "" {
						return "ac"
					}
				case "HOME":
					return "/home/u"
				}
				return ""
			}

			// Act.
			cfg, err := configFromEnv(tc.goos, getenv)

			// Assert.
			if err != nil {
				t.Fatalf("configFromEnv() error = %v", err)
			}
			if cfg.WarpCli != tc.want {
				t.Fatalf("WarpCli = %q, want %q", cfg.WarpCli, tc.want)
			}
		})
	}
}

func TestParseWarpStatus(t *testing.T) {
	cases := []struct {
		name          string
		out           string
		connected, ok bool
	}{
		{name: "connected", out: warpConnected, connected: true, ok: true},
		{name: "connecting is wanted up", out: "Status update: Connecting\n", connected: true, ok: true},
		{name: "disconnected", out: warpDisconnected, connected: false, ok: true},
		{name: "no status line", out: "Error: the daemon is not running\n", ok: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			connected, ok := parseWarpStatus(tc.out)

			// Assert.
			if connected != tc.connected || ok != tc.ok {
				t.Fatalf("parseWarpStatus() = (%v, %v), want (%v, %v)", connected, ok, tc.connected, tc.ok)
			}
		})
	}
}

func TestOnHotspot(t *testing.T) {
	joined := func(name *string) *persistentwifiv1.PersistentWifiState {
		return &persistentwifiv1.PersistentWifiState{Wifi: &persistentwifiv1.PersistentWifiState_Joined{Joined: &persistentwifiv1.PersistentWifiJoined{NetworkName: name}}}
	}
	cases := []struct {
		name      string
		state     *persistentwifiv1.PersistentWifiState
		on, known bool
	}{
		{name: "not joined is off it", state: &persistentwifiv1.PersistentWifiState{Wifi: &persistentwifiv1.PersistentWifiState_NotJoined{NotJoined: &persistentwifiv1.PersistentWifiNotJoined{}}}, on: false, known: true},
		{name: "another network is off it", state: joined(proto.String("Home")), on: false, known: true},
		{name: "the hotspot is on it", state: joined(proto.String("Dodge's iPhone")), on: true, known: true},
		{name: "the other apostrophe is on it", state: joined(proto.String("Dodge’s iPhone")), on: true, known: true},
		{name: "a withheld name is not known", state: joined(nil), known: false},
		{name: "an unread link is not known", state: &persistentwifiv1.PersistentWifiState{}, known: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			on, known := OnHotspot(tc.state, "Dodge's iPhone")

			// Assert.
			if on != tc.on || known != tc.known {
				t.Fatalf("OnHotspot() = (%v, %v), want (%v, %v)", on, known, tc.on, tc.known)
			}
		})
	}
}

func TestWarpPauseWanted(t *testing.T) {
	cases := []struct {
		name         string
		setting      bool
		where        hotspotKind
		paused, want bool
	}{
		{name: "on the hotspot with the setting on", setting: true, where: hotspotOn, want: true},
		{name: "on the hotspot with the setting off", setting: false, where: hotspotOn, paused: true, want: false},
		{name: "off the hotspot", setting: true, where: hotspotOff, paused: true, want: false},
		{name: "an unknown network keeps a pause", setting: true, where: hotspotUnknown, paused: true, want: true},
		{name: "an unknown network makes no pause", setting: true, where: hotspotUnknown, paused: false, want: false},
		{name: "an unknown network with the setting off ends a pause", setting: false, where: hotspotUnknown, paused: true, want: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := warpPauseWanted(tc.setting, tc.where, tc.paused)

			// Assert.
			if got != tc.want {
				t.Fatalf("warpPauseWanted() = %v, want %v", got, tc.want)
			}
		})
	}
}

func TestAReadOnTheHotspotPausesAConnectedWarpRecordingItFirst(t *testing.T) {
	// Arrange.
	h := warpHarness(t, summary(true, hotspot))
	h.r.on(argWarpStatus, answer{out: warpConnected})
	h.r.on(argWarpDisconnect, answer{})

	// Act.
	h.c.Refresh(context.Background())

	// Assert.
	if got, want := h.warpRuns(), []string{argWarpStatus, argWarpDisconnect}; !slices.Equal(got, want) {
		t.Fatalf("warp-cli calls = %v, want %v", got, want)
	}
	if !h.warp.kept() {
		t.Fatal("no pause was recorded")
	}
	if ran := h.r.ran(); h.warp.savedAfter[0] != slices.Index(ran, argWarpDisconnect) {
		t.Fatalf("the pause was recorded after %d runs, want before the disconnect (run %d)", h.warp.savedAfter[0], slices.Index(ran, argWarpDisconnect))
	}
	rec := h.onlyRecord(t, dlog.LevelInfo)
	if rec.Message != "WARP was paused while the Mac is on the hotspot" || rec.Context["network"] != hotspot {
		t.Fatalf("record = %v, want the pause on %q", rec, hotspot)
	}
}

func TestTheSettingOffNeverTouchesWarp(t *testing.T) {
	// Arrange.
	h := warpHarness(t, summary(true, hotspot))
	h.c.cfg.PauseWarp = false

	// Act.
	h.c.Refresh(context.Background())

	// Assert.
	if got := h.warpRuns(); len(got) != 0 {
		t.Fatalf("warp-cli calls = %v, want none", got)
	}
}

func TestAWarpNotConnectedOnTheHotspotIsLeftAloneAndReadOnce(t *testing.T) {
	// Arrange.
	h := warpHarness(t, summary(true, hotspot))
	h.r.on(argWarpStatus, answer{out: warpDisconnected})

	// Act.
	h.c.Refresh(context.Background())
	h.c.Refresh(context.Background())

	// Assert.
	if got, want := h.warpRuns(), []string{argWarpStatus}; !slices.Equal(got, want) {
		t.Fatalf("warp-cli calls = %v, want %v", got, want)
	}
	if h.warp.kept() {
		t.Fatal("a pause was recorded for a WARP this service did not disconnect")
	}
	if rec := h.onlyRecord(t, dlog.LevelInfo); rec.Message != "WARP was not connected on the hotspot; nothing was paused" {
		t.Fatalf("record = %v", rec)
	}
}

func TestAReadOffTheHotspotConnectsAPausedWarp(t *testing.T) {
	// Arrange.
	h := warpHarness(t, summary(true, "Home"))
	h.warp.rec = &WarpPause{Network: hotspot}
	h.r.on(argWarpConnect, answer{})

	// Act.
	h.c.Refresh(context.Background())

	// Assert.
	if got, want := h.warpRuns(), []string{argWarpConnect}; !slices.Equal(got, want) {
		t.Fatalf("warp-cli calls = %v, want %v", got, want)
	}
	if h.warp.kept() {
		t.Fatal("the pause record was kept after WARP was connected")
	}
	rec := h.onlyRecord(t, dlog.LevelInfo)
	if rec.Message != "WARP was connected again" || rec.Context["paused_on"] != hotspot {
		t.Fatalf("record = %v", rec)
	}
}

func TestAPauseKeptOnTheHotspotRunsNothing(t *testing.T) {
	cases := []struct {
		name string
		link string
	}{
		{name: "still on the hotspot", link: summary(true, hotspot)},
		{name: "a withheld network name", link: summary(true, redactedName)},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := warpHarness(t, tc.link)
			h.warp.rec = &WarpPause{Network: hotspot}

			// Act.
			h.c.Refresh(context.Background())

			// Assert.
			if got := h.warpRuns(); len(got) != 0 {
				t.Fatalf("warp-cli calls = %v, want none", got)
			}
			if !h.warp.kept() {
				t.Fatal("the pause record was cleared")
			}
		})
	}
}

func TestTheSettingTurnedOffConnectsAPausedWarp(t *testing.T) {
	// Arrange.
	h := warpHarness(t, summary(true, hotspot))
	h.c.cfg.PauseWarp = false
	h.warp.rec = &WarpPause{Network: hotspot}
	h.r.on(argWarpConnect, answer{})

	// Act.
	h.c.Refresh(context.Background())

	// Assert.
	if got, want := h.warpRuns(), []string{argWarpConnect}; !slices.Equal(got, want) {
		t.Fatalf("warp-cli calls = %v, want %v", got, want)
	}
	if h.warp.kept() {
		t.Fatal("the pause record was kept")
	}
}

func TestAWarpStepThatFailsIsRecordedAtError(t *testing.T) {
	cases := []struct {
		name     string
		link     string
		arrange  func(h *warpTest)
		wantMsg  string
		wantRuns []string
		wantKept bool
	}{
		{
			name: "an unreadable record", link: summary(true, hotspot),
			arrange: func(h *warpTest) { h.warp.loadErr = errors.New("disk gone") },
			wantMsg: "the WARP pause record could not be read; WARP is left as it is",
		},
		{
			name: "a status that fails", link: summary(true, hotspot),
			arrange:  func(h *warpTest) { h.r.on(argWarpStatus, answer{code: 1, out: "daemon down"}) },
			wantMsg:  "WARP's status could not be read on the hotspot; it is not paused",
			wantRuns: []string{argWarpStatus},
		},
		{
			name: "a status that names none", link: summary(true, hotspot),
			arrange:  func(h *warpTest) { h.r.on(argWarpStatus, answer{out: "?\n"}) },
			wantMsg:  "WARP's status could not be read on the hotspot; it is not paused",
			wantRuns: []string{argWarpStatus},
		},
		{
			name: "a pause that cannot be recorded", link: summary(true, hotspot),
			arrange: func(h *warpTest) {
				h.r.on(argWarpStatus, answer{out: warpConnected})
				h.warp.saveErr = errors.New("read-only")
			},
			wantMsg:  "the WARP pause could not be recorded; WARP is not paused",
			wantRuns: []string{argWarpStatus},
		},
		{
			name: "a disconnect that fails", link: summary(true, hotspot),
			arrange: func(h *warpTest) {
				h.r.on(argWarpStatus, answer{out: warpConnected})
				h.r.on(argWarpDisconnect, answer{code: 1, out: "refused"})
			},
			wantMsg:  "WARP could not be disconnected on the hotspot; it is not paused",
			wantRuns: []string{argWarpStatus, argWarpDisconnect},
		},
		{
			name: "a connect that fails", link: summary(true, "Home"),
			arrange: func(h *warpTest) {
				h.warp.rec = &WarpPause{Network: hotspot}
				h.r.on(argWarpConnect, answer{code: 1, out: "refused"})
			},
			wantMsg:  "WARP could not be connected again; the pause is kept and tried again",
			wantRuns: []string{argWarpConnect},
			wantKept: true,
		},
		{
			name: "a record that cannot be cleared", link: summary(true, "Home"),
			arrange: func(h *warpTest) {
				h.warp.rec = &WarpPause{Network: hotspot}
				h.warp.clrErr = errors.New("read-only")
				h.r.on(argWarpConnect, answer{})
			},
			wantMsg:  "WARP was connected again but its pause record could not be cleared",
			wantRuns: []string{argWarpConnect},
			wantKept: true,
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := warpHarness(t, tc.link)
			tc.arrange(h)

			// Act.
			h.c.Refresh(context.Background())

			// Assert.
			if got := h.warpRuns(); !slices.Equal(got, tc.wantRuns) {
				t.Fatalf("warp-cli calls = %v, want %v", got, tc.wantRuns)
			}
			rec := h.onlyRecord(t, dlog.LevelError)
			if rec.Message != tc.wantMsg || rec.Context["cause"] == "" || rec.Context["trigger"] != "read" {
				t.Fatalf("record = %v, want %q with its cause and trigger", rec, tc.wantMsg)
			}
			if h.warp.kept() != tc.wantKept {
				t.Fatalf("kept = %v, want %v", h.warp.kept(), tc.wantKept)
			}
		})
	}
}

func TestAWarpFailureThatPersistsIsRecordedOnceAndTriedAgain(t *testing.T) {
	// Arrange.
	h := warpHarness(t, summary(true, "Home"))
	h.warp.rec = &WarpPause{Network: hotspot}
	h.r.on(argWarpConnect, answer{code: 1, out: "refused"}, answer{code: 1, out: "refused"}, answer{})

	// Act.
	h.c.Refresh(context.Background())
	h.c.Refresh(context.Background())
	h.c.Refresh(context.Background())

	// Assert.
	if n := h.r.count(argWarpConnect); n != 3 {
		t.Fatalf("connects = %d, want 3", n)
	}
	if n := len(h.records(dlog.LevelError, opWarp)); n != 1 {
		t.Fatalf("ERROR records = %d, want 1", n)
	}
	if h.warp.kept() {
		t.Fatal("the pause record was kept after the connect took")
	}
}

func TestAWarpCallPastItsBoundNamesTheBound(t *testing.T) {
	// Arrange.
	r := newFakeRunner(t).hangPrefix("/t/warp-cli")
	w := Warp{runner: r, path: "/t/warp-cli", bound: time.Millisecond}

	// Act.
	_, err := w.Connect(context.Background())

	// Assert.
	if err == nil || !errors.Is(err, context.DeadlineExceeded) {
		t.Fatalf("Connect() error = %v, want the bound's deadline", err)
	}
}

func TestAWarpStepItsCallerAbandonedIsRecordedAtInfo(t *testing.T) {
	// Arrange.
	h := warpHarness(t, summary(true, hotspot))
	ctx, cancel := context.WithCancel(context.Background())
	h.r.on(argWarpStatus, answer{code: 1, out: "interrupted"})
	h.r.whileRunning(argWarpStatus, func(context.Context) { cancel() })

	// Act.
	h.c.mu.Lock()
	h.c.pauseWarpLocked(ctx, hotspot, "read")
	h.c.mu.Unlock()

	// Assert.
	if n := len(h.records(dlog.LevelError, opWarp)); n != 0 {
		t.Fatalf("ERROR records = %d, want 0", n)
	}
	var abandoned bool
	for _, rec := range h.records(dlog.LevelInfo, opWarp) {
		abandoned = abandoned || rec.Message == "a WARP step was abandoned by its caller; nothing is recorded"
	}
	if !abandoned {
		t.Fatalf("no abandoned record among %v", h.records(dlog.LevelInfo, opWarp))
	}
}

func TestResumeWarpOnTheServicesStop(t *testing.T) {
	cases := []struct {
		name     string
		rec      *WarpPause
		loadErr  error
		wantRuns []string
		wantMsg  string
		level    string
	}{
		{name: "a kept pause is connected", rec: &WarpPause{Network: hotspot}, wantRuns: []string{argWarpConnect}, wantMsg: "WARP was connected again", level: dlog.LevelInfo},
		{name: "no pause runs nothing", wantRuns: nil},
		{name: "an unreadable record is recorded", loadErr: errors.New("disk gone"), wantRuns: nil,
			wantMsg: "the WARP pause record could not be read as the service stops; the thaw guard settles it", level: dlog.LevelError},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := warpHarness(t, summary(true, hotspot))
			h.warp.rec, h.warp.loadErr = tc.rec, tc.loadErr
			h.r.on(argWarpConnect, answer{})

			// Act.
			h.c.ResumeWarp(context.Background())

			// Assert.
			if got := h.warpRuns(); !slices.Equal(got, tc.wantRuns) {
				t.Fatalf("warp-cli calls = %v, want %v", got, tc.wantRuns)
			}
			if tc.wantMsg == "" {
				if n := len(h.records("", opWarp)); n != 0 {
					t.Fatalf("records = %d, want none", n)
				}
				return
			}
			rec := h.onlyRecord(t, tc.level)
			if rec.Message != tc.wantMsg || rec.Context["trigger"] != "service_stop" {
				t.Fatalf("record = %v, want %q on service_stop", rec, tc.wantMsg)
			}
		})
	}
}

func TestGuardResumeWarp(t *testing.T) {
	cases := []struct {
		name     string
		store    *fakeWarpStore
		connect  answer
		wantErr  bool
		wantKept bool
		wantRuns int
		wantMsg  string
		level    string
	}{
		{name: "no pause runs nothing", store: &fakeWarpStore{}},
		{name: "a kept pause is connected and cleared", store: &fakeWarpStore{rec: &WarpPause{Network: hotspot}}, wantRuns: 1,
			wantMsg: "the persistent-wifi service is gone; the thaw guard connected WARP again", level: dlog.LevelInfo},
		{name: "a failed connect keeps the pause", store: &fakeWarpStore{rec: &WarpPause{Network: hotspot}}, connect: answer{code: 1}, wantRuns: 1,
			wantErr: true, wantKept: true, wantMsg: "the thaw guard could not connect WARP again; the pause is kept for the next service", level: dlog.LevelError},
		{name: "a record that cannot be cleared", store: &fakeWarpStore{rec: &WarpPause{Network: hotspot}, clrErr: errors.New("read-only")}, wantRuns: 1,
			wantErr: true, wantKept: true, wantMsg: "the thaw guard connected WARP again but could not clear its pause record", level: dlog.LevelError},
		{name: "an unreadable record", store: &fakeWarpStore{loadErr: errors.New("disk gone")},
			wantErr: true, wantMsg: "the thaw guard could not read the WARP pause record; WARP is left as it is", level: dlog.LevelError},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			r := newFakeRunner(t).on(argWarpConnect, tc.connect)
			log := dlog.NewTestLogger()

			// Act.
			err := GuardResumeWarp(context.Background(), NewWarp(r, "/t/warp-cli"), tc.store, log)

			// Assert.
			if (err != nil) != tc.wantErr {
				t.Fatalf("GuardResumeWarp() error = %v, wantErr %v", err, tc.wantErr)
			}
			if n := r.count(argWarpConnect); n != tc.wantRuns {
				t.Fatalf("connects = %d, want %d", n, tc.wantRuns)
			}
			if tc.store.kept() != tc.wantKept {
				t.Fatalf("kept = %v, want %v", tc.store.kept(), tc.wantKept)
			}
			recs := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: opWarp})
			if tc.wantMsg == "" {
				if len(recs) != 0 {
					t.Fatalf("records = %v, want none", recs)
				}
				return
			}
			if len(recs) != 1 || recs[0].Message != tc.wantMsg || recs[0].Level != tc.level || recs[0].Context["trigger"] != "thaw_guard" {
				t.Fatalf("records = %v, want one %s %q", recs, tc.level, tc.wantMsg)
			}
		})
	}
}

func TestWarpPauseFileStore(t *testing.T) {
	t.Run("a missing record is none", func(t *testing.T) {
		s := WarpPauseFileStore{Path: filepath.Join(t.TempDir(), WarpPauseFile)}
		if _, ok, err := s.Load(); ok || err != nil {
			t.Fatalf("Load() = (%v, %v), want none", ok, err)
		}
	})
	t.Run("a saved record loads and clears", func(t *testing.T) {
		s := WarpPauseFileStore{Path: filepath.Join(t.TempDir(), "nested", WarpPauseFile)}
		if err := s.Save(WarpPause{Network: hotspot}); err != nil {
			t.Fatalf("Save() error = %v", err)
		}
		p, ok, err := s.Load()
		if !ok || err != nil || p.Network != hotspot {
			t.Fatalf("Load() = (%v, %v, %v), want %q", p, ok, err, hotspot)
		}
		if err := s.Clear(); err != nil {
			t.Fatalf("Clear() error = %v", err)
		}
		if err := s.Clear(); err != nil {
			t.Fatalf("a second Clear() error = %v, want none", err)
		}
	})
	t.Run("a corrupt record is an error", func(t *testing.T) {
		path := filepath.Join(t.TempDir(), WarpPauseFile)
		if err := os.WriteFile(path, []byte("{"), 0o600); err != nil {
			t.Fatal(err)
		}
		if _, _, err := (WarpPauseFileStore{Path: path}).Load(); err == nil {
			t.Fatal("Load() = nil error, want a refusal")
		}
	})
}

func TestTheStandingSaysWhetherTheMacIsOnTheHotspot(t *testing.T) {
	cases := []struct {
		name string
		link string
		want bool
	}{
		{name: "on the hotspot", link: summary(true, hotspot), want: true},
		{name: "on another network", link: summary(true, "Home"), want: false},
		{name: "a withheld name", link: summary(true, redactedName), want: false},
		{name: "no network", link: summary(false, ""), want: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t).standing(pmsetOff, tc.link)

			// Act.
			h.c.Refresh(context.Background())

			// Assert.
			got, _ := h.c.Topic().Latest()
			if (got.OnHotspot != nil) != tc.want {
				t.Fatalf("on_hotspot set = %v, want %v", got.OnHotspot != nil, tc.want)
			}
			recs := h.records(dlog.LevelInfo, opProbe)
			if len(recs) == 0 || recs[len(recs)-1].Context["on_hotspot"] != tc.want {
				t.Fatalf("the standing's record = %v, want on_hotspot %v", recs, tc.want)
			}
		})
	}
}

func TestResumeKeptConnectsBeforeItClears(t *testing.T) {
	cases := []struct {
		name     string
		connect  answer
		clrErr   error
		want     resumeStep
		wantKept bool
	}{
		{name: "both steps", connect: answer{}, want: resumeDone},
		{name: "a failed connect keeps the record", connect: answer{code: 1}, want: resumeConnect, wantKept: true},
		{name: "a failed clear after the connect", connect: answer{}, clrErr: errors.New("read-only"), want: resumeClear, wantKept: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			r := newFakeRunner(t).on(argWarpConnect, tc.connect)
			store := &fakeWarpStore{rec: &WarpPause{Network: hotspot}, clrErr: tc.clrErr}
			fields := dlog.Context{}

			// Act.
			step, err := resumeKept(context.Background(), NewWarp(r, "/t/warp-cli"), store, fields)

			// Assert.
			if step != tc.want || (err != nil) != (tc.want != resumeDone) {
				t.Fatalf("resumeKept() = (%v, %v), want step %v", step, err, tc.want)
			}
			if store.kept() != tc.wantKept {
				t.Fatalf("kept = %v, want %v", store.kept(), tc.wantKept)
			}
			if _, ok := fields["connect_ms"]; !ok {
				t.Fatal("the connect's time is not in the record's fields")
			}
		})
	}
}
