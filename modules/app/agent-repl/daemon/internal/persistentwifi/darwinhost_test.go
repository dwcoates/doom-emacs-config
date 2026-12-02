package persistentwifi

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"regexp"
	"slices"
	"strconv"
	"strings"
	"testing"
)

func TestParseBluetoothPower(t *testing.T) {
	cases := []struct {
		name    string
		out     string
		want    string
		wantErr string
	}{
		{name: "a powered controller is on", out: bluetoothOn, want: "on"},
		{name: "a controller powered down is off", out: bluetoothOff, want: "off"},
		{name: "an answer that is not JSON is an error", out: "nope", wantErr: "system_profiler's Bluetooth answer could not be read"},
		{name: "an answer naming no controller is an error", out: `{"SPBluetoothDataType":[]}`,
			wantErr: "system_profiler named no Bluetooth controller"},
		{name: "a state naming neither is an error carrying it",
			out:     `{"SPBluetoothDataType":[{"controller_properties":{"controller_state":""}}]}`,
			wantErr: `system_profiler named no Bluetooth power state: controller_state ""`},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got, err := parseBluetoothPower(tc.out)

			// Assert.
			if tc.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tc.wantErr) {
					t.Fatalf("parseBluetoothPower error = %v, want one saying %q", err, tc.wantErr)
				}
				return
			}
			if err != nil || got != tc.want {
				t.Fatalf("parseBluetoothPower = (%q, %v), want %q", got, err, tc.want)
			}
		})
	}
}

// openWaitLostSaid is what `open -W` printed on 2026-11-20 19:06:03.
const openWaitLostSaid = "Unable to block on applications (initial call to kevent() failed: No such process)"

func TestAScanWhoseWaitWasLostAfterTheHelperAnsweredIsTheAnswer(t *testing.T) {
	// Arrange: the helper answered and exited before `open -W` waited.
	h := newHarness(t)
	h.r.onPrefix(argScan, func(argv []string) answer {
		writing(`{"authorization":"authorized","visible":[{"ssid":"Home","rssi":-40,"channel":6}]}`)(argv)
		return answer{out: openWaitLostSaid, code: 1}
	})

	// Act.
	scan, err := h.c.scanWifi(context.Background())

	// Assert.
	if err != nil || len(scan.Visible) != 1 || *scan.Visible[0].Channel != 6 {
		t.Fatalf("scanWifi = (%+v, %v), want the helper's answer", scan, err)
	}
	scans := h.failoverRecords("info", "scanned the visible Wi-Fi networks")
	if len(scans) != 1 || !strings.Contains(scans[0]["launch_wait_lost"].(string), openWaitLostSaid) {
		t.Fatalf("scan records = %+v, want the lost wait kept", scans)
	}
}

func TestAScanWhoseWaitWasLostWithNoAnswerIsAnError(t *testing.T) {
	// Arrange: the helper exited before `open -W` waited, writing nothing.
	h := newHarness(t)
	h.r.onPrefix(argScan, func([]string) answer { return answer{out: openWaitLostSaid, code: 1} })

	// Act.
	_, err := h.c.scanWifi(context.Background())

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "exited before `open -W` could wait on it and wrote no answer") ||
		!strings.Contains(err.Error(), openWaitLostSaid) {
		t.Fatalf("scanWifi error = %v, want the lost wait and the missing answer named", err)
	}
}

func TestAScanThatOpenCouldNotLaunchIgnoresAnyAnswerFile(t *testing.T) {
	// Arrange: open failed some other way, though a file is there.
	h := newHarness(t)
	h.r.onPrefix(argScan, func(argv []string) answer {
		writing(`{"authorization":"authorized","visible":[]}`)(argv)
		return answer{out: "LSOpenURLsWithRole() failed", code: 1}
	})

	// Act.
	_, err := h.c.scanWifi(context.Background())

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "the Wi-Fi helper could not be run") {
		t.Fatalf("scanWifi error = %v, want the launch failure", err)
	}
}

func TestAScanNeverReadsAnAnswerLeftFromBefore(t *testing.T) {
	// Arrange: an answer is already at the path; the helper writes none.
	h := newHarness(t)
	h.r.onPrefix(argScan, func([]string) answer { return answer{} })
	host := h.c.host.(*darwinHost)
	stale := host.scanDir + "/agent-repl-wifi-scan-" + strconv.Itoa(os.Getpid()) + "-1.json"
	if err := os.WriteFile(stale, []byte(`{"authorization":"authorized","visible":[]}`), 0o600); err != nil {
		t.Fatal(err)
	}

	// Act.
	_, err := h.c.scanWifi(context.Background())

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "wrote no answer") {
		t.Fatalf("scanWifi error = %v, want the stale answer ignored", err)
	}
}

func TestRunHelperDecodesAnyVerbsAnswer(t *testing.T) {
	cases := []struct {
		name         string
		said         answer
		wantWaitLost string
	}{
		{name: "a helper that answered", said: answer{}},
		{name: "a helper that answered before open waited", said: answer{out: openWaitLostSaid, code: 1},
			wantWaitLost: "/t/open exited 1: " + openWaitLostSaid},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: a verb with a flag, answering in its file.
			h := newHarness(t)
			h.r.onPrefix("/t/open -W -n -g -a /t/AgentReplWifi.app --args probe --name A --out ", func(argv []string) answer {
				writing(`{"value":3}`)(argv)
				return tc.said
			})
			var got struct {
				Value int `json:"value"`
			}

			// Act.
			waitLost, err := h.c.host.(*darwinHost).runHelper(context.Background(), "probe", []string{"--name", "A"}, &got)

			// Assert.
			if err != nil || got.Value != 3 || waitLost != tc.wantWaitLost {
				t.Fatalf("runHelper = (%+v, %q, %v), want the answer decoded and the wait %q", got, waitLost, err, tc.wantWaitLost)
			}
		})
	}
}

// abandonedLaunch runs a hotspot join on a darwin host whose `open -W` wait
// ends at once, its context already cancelled, with STOP as the pkill's
// answer: the join's error and the pkill pattern it ran.
func abandonedLaunch(t *testing.T, stop answer) (error, string) {
	t.Helper()
	dir := t.TempDir()
	var pattern string
	r := newFakeRunner(t).hangPrefix("/t/open -W").onPrefix(argStopHelper, func(argv []string) answer {
		pattern = argv[len(argv)-1]
		return stop
	})
	h := &darwinHost{runner: r, tools: tools, exists: func(string) bool { return true }, scanDir: dir}
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	_, err := h.JoinHotspot(ctx, "en0", hotspot, "")
	want := `^/t/AgentReplWifi\.app/Contents/MacOS/agent-repl-wifi hotspot .*--out ` +
		regexp.QuoteMeta(filepath.Join(dir, "agent-repl-wifi-hotspot-"+strconv.Itoa(os.Getpid())+"-1.json")) + "$"
	if pattern != want {
		t.Fatalf("pkill pattern = %q, want the one launch's %q", pattern, want)
	}
	return err, pattern
}

func TestAnAbandonedHelperLaunchStopsItsHelper(t *testing.T) {
	cases := []struct {
		name        string
		stop        answer
		wantStopErr bool
	}{
		{name: "a helper still running is stopped", stop: answer{code: 0}},
		{name: "a helper that already exited needs no stop", stop: answer{code: 1}},
		{name: "a helper that could not be stopped says so", stop: answer{out: "pkill: denied\n", code: 2}, wantStopErr: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			err, _ := abandonedLaunch(t, tc.stop)

			// Assert.
			if err == nil || !errors.Is(err, context.Canceled) || !strings.Contains(err.Error(), "the Wi-Fi helper's hotspot was abandoned before it answered") {
				t.Fatalf("JoinHotspot error = %v, want the abandoned launch named", err)
			}
			if errors.Is(err, errHelperNotStopped) != tc.wantStopErr {
				t.Fatalf("JoinHotspot error = %v, want errHelperNotStopped %v", err, tc.wantStopErr)
			}
		})
	}
}

func TestParsePreferredNetworks(t *testing.T) {
	cases := []struct {
		name string
		out  string
		want []string
	}{
		{name: "each tab-indented line is a network", out: savedList("Home", "Dodge\u2019s iPhone"), want: []string{"Home", "Dodge\u2019s iPhone"}},
		{name: "a list naming none is empty", out: savedList(), want: nil},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := parsePreferredNetworks(tc.out)

			// Assert.
			if !slices.Equal(got, tc.want) {
				t.Fatalf("parsePreferredNetworks() = %q, want %q", got, tc.want)
			}
		})
	}
}
