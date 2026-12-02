package appfreeze

import (
	"context"
	"errors"
	"reflect"
	"strings"
	"testing"
)

const topSample = `Processes: 500 total
Load Avg: 1.0, 1.0, 1.0

PID    POWER
1      9.0
2      9.0

Processes: 500 total

PID    POWER
10     20.5
11     5.5
12     3.0
13     1.0
`

func TestParseTopPower(t *testing.T) {
	tests := []struct {
		name    string
		out     string
		want    map[int]float64
		wantErr string
	}{
		{name: "the last sample is the interval's", out: topSample, want: map[int]float64{10: 20.5, 11: 5.5, 12: 3.0, 13: 1.0}},
		{name: "no header is refused", out: "nothing", wantErr: "no PID POWER header"},
		{name: "a line of three fields is refused", out: "PID POWER\n1 2 3\n", wantErr: "not a pid and a power"},
		{name: "a non-numeric pid is refused", out: "PID POWER\nx 2\n", wantErr: "pid is not a number"},
		{name: "a non-numeric power is refused", out: "PID POWER\n1 x\n", wantErr: "power is not a number"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			got, err := ParseTopPower(tt.out)
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want %q", err, tt.wantErr)
				}
				return
			}
			if err != nil || !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("got %v, %v; want %v", got, err, tt.want)
			}
		})
	}
}

func TestBundleName(t *testing.T) {
	tests := []struct{ path, want string }{
		{"/Applications/Slack.app/Contents/MacOS/Slack", "Slack"},
		{"/Applications/Google Chrome.app/Contents/Frameworks/Google Chrome Framework.framework/Helpers/Google Chrome Helper.app/Contents/MacOS/Google Chrome Helper", "Google Chrome"},
		{"/System/Library/CoreServices/Finder.app/Contents/MacOS/Finder", ""},
		{"/usr/libexec/logd", ""},
		{"/sbin/launchd", ""},
	}
	for _, tt := range tests {
		t.Run(tt.path, func(t *testing.T) {
			if got := BundleName(tt.path); got != tt.want {
				t.Fatalf("BundleName() = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestRankDarwinSumsHelpersIntoTheirBundleAndSkipsTheRest(t *testing.T) {
	// Arrange
	procs := []Process{
		{PID: 10, Path: "/Applications/Zoom.app/Contents/MacOS/zoom.us"},
		{PID: 11, Path: "/Applications/Zoom.app/Contents/Frameworks/Helper.app/Contents/MacOS/Helper"},
		{PID: 12, Path: "/usr/libexec/logd"},
		{PID: 13, Path: "/Applications/Slack.app/Contents/MacOS/Slack"},
		{PID: 99, Path: "/Applications/Gone.app/Contents/MacOS/Gone"},
	}
	power := map[int]float64{10: 20.5, 11: 5.5, 12: 3, 13: 1}

	// Act
	got := RankDarwin(power, procs)

	// Assert
	want := []Candidate{{"Zoom", 26}, {"Slack", 1}}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("RankDarwin() = %v, want %v", got, want)
	}
}

func TestParsePSTimes(t *testing.T) {
	tests := []struct {
		name    string
		out     string
		want    CPUTimes
		wantErr bool
	}{
		{name: "minutes seconds hours and days", out: "1 00:05 /bin/a\n2 1:02:03 /opt/x/b\n3 2-00:00:01 c\n", want: CPUTimes{1: {5, "a"}, 2: {3723, "b"}, 3: {172801, "c"}}},
		{name: "a name with a space is kept whole", out: "4 00:01 /opt/My App/my app\n", want: CPUTimes{4: {1, "my app"}}},
		{name: "a short line is refused", out: "1 00:05\n", wantErr: true},
		{name: "a bad time is refused", out: "1 xx /bin/a\n", wantErr: true},
		{name: "a bad pid is refused", out: "x 00:05 /bin/a\n", wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			got, err := ParsePSTimes(tt.out)
			if tt.wantErr {
				if err == nil {
					t.Fatalf("got %v, want a refusal", got)
				}
				return
			}
			if err != nil || !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("got %v, %v; want %v", got, err, tt.want)
			}
		})
	}
}

func TestRankLinuxUsesTheDeltaAndSkipsProcessesInOneSample(t *testing.T) {
	// Arrange
	before := CPUTimes{1: {10, "chrome"}, 2: {10, "chrome"}, 3: {100, "idle"}, 4: {5, "gone"}}
	after := CPUTimes{1: {12, "chrome"}, 2: {13, "chrome"}, 3: {100, "idle"}, 5: {50, "new"}}

	// Act
	got := RankLinux(before, after)

	// Assert
	want := []Candidate{{"chrome", 5}}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("RankLinux() = %v, want %v", got, want)
	}
}

func TestProposeDropsNeverFrozenAndConfigured(t *testing.T) {
	tests := []struct {
		name       string
		ranked     []Candidate
		configured []string
		want       []Candidate
	}{
		{name: "neverFrozen is dropped whatever its case", ranked: []Candidate{{"Emacs", 9}, {"iterm2", 8}, {"Docker", 7}, {"Zoom", 6}}, want: []Candidate{{"Zoom", 6}}},
		{name: "configured is dropped whatever its case", ranked: []Candidate{{"Slack", 9}, {"Zoom", 6}}, configured: []string{"slack"}, want: []Candidate{{"Zoom", 6}}},
		{name: "the ranking order is kept", ranked: []Candidate{{"B", 9}, {"A", 6}}, want: []Candidate{{"B", 9}, {"A", 6}}},
		{name: "nothing left is nil", ranked: []Candidate{{"Terminal", 1}}, want: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if got := Propose(tt.ranked, tt.configured); !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("Propose() = %v, want %v", got, tt.want)
			}
		})
	}
}

func noSleep(context.Context, int) error { return nil }

func TestSurveyDarwinRunsTopThenPsAndRanks(t *testing.T) {
	// Arrange
	var calls []string
	run := func(_ context.Context, argv []string) (string, error) {
		calls = append(calls, argv[0])
		if argv[0] == "top" {
			return topSample, nil
		}
		return "10 1 /Applications/Zoom.app/Contents/MacOS/zoom.us\n", nil
	}

	// Act
	got, err := Survey(context.Background(), "darwin", run, noSleep)

	// Assert
	if err != nil || !reflect.DeepEqual(got, []Candidate{{"Zoom", 20.5}}) || !reflect.DeepEqual(calls, []string{"top", "ps"}) {
		t.Fatalf("got %v, %v, calls %v", got, err, calls)
	}
}

func TestSurveyLinuxSamplesPsTwice(t *testing.T) {
	// Arrange
	n := 0
	run := func(context.Context, []string) (string, error) {
		n++
		if n == 1 {
			return "1 00:01 /usr/bin/chrome\n", nil
		}
		return "1 00:04 /usr/bin/chrome\n", nil
	}

	// Act
	got, err := Survey(context.Background(), "linux", run, noSleep)

	// Assert
	if err != nil || !reflect.DeepEqual(got, []Candidate{{"chrome", 3}}) {
		t.Fatalf("got %v, %v", got, err)
	}
}

func TestSurveyErrorsSurface(t *testing.T) {
	boom := errors.New("boom")
	failing := func(context.Context, []string) (string, error) { return "", boom }
	garbage := func(context.Context, []string) (string, error) { return "garbage", nil }
	tests := []struct {
		name string
		goos string
		run  Exec
		slp  func(context.Context, int) error
	}{
		{"darwin top fails", "darwin", failing, noSleep},
		{"darwin top unparsable", "darwin", garbage, noSleep},
		{"linux ps fails", "linux", failing, noSleep},
		{"linux ps unparsable", "linux", garbage, noSleep},
		{"linux sleep cancelled", "linux", func(context.Context, []string) (string, error) { return "", nil }, func(context.Context, int) error { return boom }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if got, err := Survey(context.Background(), tt.goos, tt.run, tt.slp); err == nil {
				t.Fatalf("got %v, want an error", got)
			}
		})
	}
}

func TestSurveyTimeoutIsThreeTimesTheMeasuredSample(t *testing.T) {
	// top 3.8s plus nettop 3.0s measured (2026-12-02); 2-3x of 6.8s is 13.6s to 20.4s.
	if s := SurveyTimeout.Seconds(); s < 13.6 || s > 20.4 {
		t.Fatalf("SurveyTimeout = %v", SurveyTimeout)
	}
}
