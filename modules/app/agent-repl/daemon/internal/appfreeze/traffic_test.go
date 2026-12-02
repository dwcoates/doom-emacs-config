package appfreeze

import (
	"context"
	"errors"
	"reflect"
	"strings"
	"testing"
)

const nettopSample = `,bytes_in,bytes_out,
Slack.10,900,100,
,bytes_in,bytes_out,
zoom.us.10,1000,500,
Google Chrome H.11,2000000,100,
Slack Helper.12,300,200,
Slack.13,0,0,
CloudflareWARP.14,8000000,0,
mDNSResponder.15,5000000,0,
`

func TestParseNettop(t *testing.T) {
	tests := []struct {
		name    string
		out     string
		want    map[int]int64
		wantErr string
	}{
		{name: "the last sample is the interval's", out: nettopSample, want: map[int]int64{10: 1500, 11: 2000100, 12: 500, 13: 0, 14: 8000000, 15: 5000000}},
		{name: "columns are read from the header", out: ",bytes_out,bytes_in,\na.1,5,7,\n", want: map[int]int64{1: 12}},
		{name: "no header is refused", out: "nothing", wantErr: "no bytes_in bytes_out header"},
		{name: "a short row is refused", out: ",bytes_in,bytes_out,\na.1,5,\n", wantErr: "columns"},
		{name: "a row with no pid is refused", out: ",bytes_in,bytes_out,\nnopid,5,6,\n", wantErr: ".pid suffix"},
		{name: "a bad pid is refused", out: ",bytes_in,bytes_out,\na.x,5,6,\n", wantErr: "pid is not a number"},
		{name: "a bad bytes_in is refused", out: ",bytes_in,bytes_out,\na.1,x,6,\n", wantErr: "bytes_in is not a number"},
		{name: "a bad bytes_out is refused", out: ",bytes_in,bytes_out,\na.1,5,x,\n", wantErr: "bytes_out is not a number"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			got, err := ParseNettop(tt.out)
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

func TestRankTrafficDarwinSumsHelpersIntoTheirBundleAndSkipsTheRest(t *testing.T) {
	// Arrange
	procs := []Process{
		{PID: 10, Path: "/Applications/zoom.us.app/Contents/MacOS/zoom.us"},
		{PID: 11, Path: "/Applications/Google Chrome.app/Contents/Frameworks/Helper.app/Contents/MacOS/Helper"},
		{PID: 12, Path: "/Applications/Slack.app/Contents/Frameworks/Slack Helper.app/Contents/MacOS/Slack Helper"},
		{PID: 13, Path: "/Applications/Slack.app/Contents/MacOS/Slack"},
		{PID: 15, Path: "/usr/sbin/mDNSResponder"},
		{PID: 99, Path: "/Applications/Gone.app/Contents/MacOS/Gone"},
	}
	bytes := map[int]int64{10: 1500, 11: 2000100, 12: 500, 13: 0, 15: 5000000}

	// Act
	got := RankTrafficDarwin(bytes, procs)

	// Assert
	want := []TrafficCandidate{{"Google Chrome", 2000100}, {"zoom.us", 1500}, {"Slack", 500}}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("RankTrafficDarwin() = %v, want %v", got, want)
	}
}

const ssBefore = `ESTAB 0 0 10.0.0.2:5000 1.1.1.1:443 users:(("firefox",pid=10,fd=5))
	 cubic bytes_sent:100 bytes_received:200 rtt:1
ESTAB 0 0 10.0.0.2:5001 1.1.1.1:443 users:(("firefox",pid=10,fd=6))
	 cubic bytes_sent:10 bytes_received:10
ESTAB 0 0 127.0.0.1:5002 127.0.0.1:80 users:(("curl",pid=11,fd=3))
	 cubic bytes_sent:1 bytes_received:1
ESTAB 0 0 10.0.0.2:5003 2.2.2.2:443
	 cubic bytes_sent:1 bytes_received:1
ESTAB 0 0 10.0.0.2:5004 3.3.3.3:443 users:(("claude",pid=12,fd=7))
	 cubic bytes_sent:5 bytes_received:5
ESTAB 0 0 10.0.0.2:5005 4.4.4.4:443 users:(("gone",pid=13,fd=8))
	 cubic bytes_sent:5 bytes_received:5
`

const ssAfter = `ESTAB 0 0 10.0.0.2:5000 1.1.1.1:443 users:(("firefox",pid=10,fd=5))
	 cubic bytes_sent:150 bytes_received:1200 rtt:1
ESTAB 0 0 10.0.0.2:5001 1.1.1.1:443 users:(("firefox",pid=10,fd=6))
	 cubic bytes_sent:10 bytes_received:60
ESTAB 0 0 127.0.0.1:5002 127.0.0.1:80 users:(("curl",pid=11,fd=3))
	 cubic bytes_sent:9999 bytes_received:9999
ESTAB 0 0 10.0.0.2:5004 3.3.3.3:443 users:(("claude",pid=12,fd=7))
	 cubic bytes_sent:500 bytes_received:500
ESTAB 0 0 10.0.0.2:5006 5.5.5.5:443 users:(("new",pid=14,fd=9))
	 cubic bytes_sent:777 bytes_received:777
`

func TestParseSS(t *testing.T) {
	tests := []struct {
		name    string
		out     string
		want    Sockets
		wantErr bool
	}{
		{name: "owned non-loopback sockets with their counters", out: ssBefore, want: Sockets{
			"10.0.0.2:5000|1.1.1.1:443|10|5": {"firefox", 300},
			"10.0.0.2:5001|1.1.1.1:443|10|6": {"firefox", 20},
			"10.0.0.2:5004|3.3.3.3:443|12|7": {"claude", 10},
			"10.0.0.2:5005|4.4.4.4:443|13|8": {"gone", 10},
		}},
		{name: "a short line is refused", out: "ESTAB 0 0\n", wantErr: true},
		{name: "empty output is no sockets", out: "", want: Sockets{}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			got, err := ParseSS(tt.out)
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

func TestRankTrafficLinuxUsesTheDeltaAndSkipsSocketsInOneSample(t *testing.T) {
	// Arrange
	before, _ := ParseSS(ssBefore)
	after, _ := ParseSS(ssAfter)

	// Act
	got := RankTrafficLinux(before, after)

	// Assert: firefox (1050+50), claude (990); the closed and the new sockets are skipped.
	want := []TrafficCandidate{{"firefox", 1100}, {"claude", 990}}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("RankTrafficLinux() = %v, want %v", got, want)
	}
}

func TestRankTrafficLinuxSkipsACounterThatWentDown(t *testing.T) {
	before := Sockets{"k": {"a", 100}}
	after := Sockets{"k": {"a", 50}}
	if got := RankTrafficLinux(before, after); got != nil {
		t.Fatalf("got %v, want none", got)
	}
}

func TestProposeTrafficExclusionsAndVPNNote(t *testing.T) {
	// Arrange
	ranked := []TrafficCandidate{
		{"Cloudflare WARP", 8_000_000}, {"claude", 7_000_000}, {"agent-repld", 6_000_000}, {"agent-repl-wifi", 6_000_000},
		{"shim-store", 5_000_000}, {"Emacs", 4_000_000}, {"Slack", 3_000_000}, {"Zoom", 2_000_000}, {"Acme VPN", 1_000_000},
	}

	// Act
	kept, notes := ProposeTraffic(ranked, []string{"slack"})

	// Assert
	if want := []TrafficCandidate{{"Zoom", 2_000_000}}; !reflect.DeepEqual(kept, want) {
		t.Fatalf("kept = %v, want %v", kept, want)
	}
	if len(notes) != 2 || !strings.Contains(notes[0], "Cloudflare WARP is a VPN that moved 8.0 MB") || !strings.Contains(notes[0], "cannot be pinned on one application") || !strings.Contains(notes[1], "Acme VPN") {
		t.Fatalf("notes = %q", notes)
	}
}

func TestProposeNeverProposesOwnProcessesClaudeOrAVPN(t *testing.T) {
	ranked := []Candidate{{"claude", 9}, {"Claude", 8}, {"agent-repld", 7}, {"shim-claude-sid", 6}, {"warp-svc", 5}, {"Zoom", 1}}
	if got := Propose(ranked, nil); !reflect.DeepEqual(got, []Candidate{{"Zoom", 1}}) {
		t.Fatalf("Propose() = %v", got)
	}
}

func TestMergeRanksByTrafficThenEnergyThenName(t *testing.T) {
	// Arrange
	energy := []Candidate{{"Slack", 9}, {"zoom", 2}, {"B", 1}, {"A", 1}}
	traffic := []TrafficCandidate{{"Zoom", 500}, {"Chrome", 900}}

	// Act
	got := Merge(energy, traffic)

	// Assert
	want := []Proposal{{"Chrome", 0, 900}, {"zoom", 2, 500}, {"Slack", 9, 0}, {"A", 1, 0}, {"B", 1, 0}}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("Merge() = %v, want %v", got, want)
	}
}

func TestSurveyTrafficDarwinRunsNettopThenPs(t *testing.T) {
	// Arrange
	var calls []string
	run := func(_ context.Context, argv []string) (string, error) {
		calls = append(calls, strings.Join(argv, " "))
		if argv[0] == "nettop" {
			return ",bytes_in,bytes_out,\nzoom.us.10,1000,500,\n", nil
		}
		return "10 1 /Applications/Zoom.app/Contents/MacOS/zoom.us\n", nil
	}

	// Act
	got, err := SurveyTraffic(context.Background(), "darwin", run, noSleep)

	// Assert
	wantCalls := []string{"nettop -P -L 2 -s 3 -d -x -t wifi -J bytes_in,bytes_out", "ps -axo pid=,ppid=,comm="}
	if err != nil || !reflect.DeepEqual(got, []TrafficCandidate{{"Zoom", 1500}}) || !reflect.DeepEqual(calls, wantCalls) {
		t.Fatalf("got %v, %v, calls %v", got, err, calls)
	}
}

func TestSurveyTrafficLinuxSamplesSsTwice(t *testing.T) {
	// Arrange
	n := 0
	run := func(_ context.Context, argv []string) (string, error) {
		if argv[0] != "ss" {
			t.Fatalf("ran %v", argv)
		}
		n++
		if n == 1 {
			return ssBefore, nil
		}
		return ssAfter, nil
	}

	// Act
	got, err := SurveyTraffic(context.Background(), "linux", run, noSleep)

	// Assert
	if err != nil || len(got) != 2 || got[0].Name != "firefox" {
		t.Fatalf("got %v, %v", got, err)
	}
}

func TestSurveyTrafficErrorsSurface(t *testing.T) {
	boom := errors.New("boom")
	failing := func(context.Context, []string) (string, error) { return "", boom }
	garbage := func(context.Context, []string) (string, error) { return "garbage", nil }
	nettopOKThenFail := func(_ context.Context, argv []string) (string, error) {
		if argv[0] == "nettop" {
			return ",bytes_in,bytes_out,\n", nil
		}
		return "", boom
	}
	nettopOKThenGarbage := func(_ context.Context, argv []string) (string, error) {
		if argv[0] == "nettop" {
			return ",bytes_in,bytes_out,\n", nil
		}
		return "garbage", nil
	}
	tests := []struct {
		name string
		goos string
		run  Exec
		slp  func(context.Context, int) error
	}{
		{"darwin nettop fails", "darwin", failing, noSleep},
		{"darwin nettop unparsable", "darwin", garbage, noSleep},
		{"darwin ps fails", "darwin", nettopOKThenFail, noSleep},
		{"darwin ps unparsable", "darwin", nettopOKThenGarbage, noSleep},
		{"linux ss fails", "linux", failing, noSleep},
		{"linux ss unparsable", "linux", garbage, noSleep},
		{"linux sleep cancelled", "linux", func(context.Context, []string) (string, error) { return "", nil }, func(context.Context, int) error { return boom }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if got, err := SurveyTraffic(context.Background(), tt.goos, tt.run, tt.slp); err == nil {
				t.Fatalf("got %v, want an error", got)
			}
		})
	}
}
