package main

import (
	"bytes"
	"context"
	"strings"
	"testing"
)

func TestRunFreezeConfigExitCodes(t *testing.T) {
	tests := []struct {
		name, goos, value string
		wantCode          int
		wantOut, wantErr  string
	}{
		{"a list freezes apps", "darwin", "Slack", 0, "freezes: Slack", ""},
		{"none freezes nothing", "darwin", "none", exitFreezesNothing, "=none", ""},
		{"a refused value", "darwin", "Emacs", exitRefused, "", "never frozen"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			var out, errOut bytes.Buffer
			code := runFreezeConfig(tt.goos, func(string) string { return tt.value }, &out, &errOut)
			if code != tt.wantCode || !strings.Contains(out.String(), tt.wantOut) || !strings.Contains(errOut.String(), tt.wantErr) {
				t.Fatalf("code %d out %q err %q", code, out.String(), errOut.String())
			}
		})
	}
}

func TestRunFreezeSurveyPrintsOnlyProposals(t *testing.T) {
	// Arrange: Slack is configured, Emacs is never frozen, Zoom is proposed.
	run := func(_ context.Context, argv []string) (string, error) {
		switch argv[0] {
		case "top":
			return "PID POWER\n1 5\n2 4\n3 3\n", nil
		case "nettop":
			return ",bytes_in,bytes_out,\nSlack.1,9,9,\nzoom.3,1000000,500000,\nCloudflareWARP.4,8000000,0,\n", nil
		}
		return "1 0 /Applications/Slack.app/Contents/MacOS/Slack\n4 0 /Applications/Cloudflare WARP.app/Contents/Resources/CloudflareWARP\n2 0 /Applications/Emacs.app/Contents/MacOS/Emacs\n3 0 /Applications/Zoom.app/Contents/MacOS/zoom\n", nil
	}
	sleep := func(context.Context, int) error { return nil }
	var out, errOut bytes.Buffer

	// Act
	code := runFreezeSurvey(context.Background(), "darwin", func(string) string { return "Slack" }, run, sleep, &out, &errOut)

	// Assert
	if code != 0 || !strings.HasPrefix(out.String(), "# Cloudflare WARP is a VPN that moved 8.0 MB") || !strings.HasSuffix(out.String(), "\nZoom\t3.0\t1.5\n") || errOut.Len() != 0 {
		t.Fatalf("code %d out %q err %q", code, out.String(), errOut.String())
	}
}

func TestRunFreezeSurveyFailsLoudly(t *testing.T) {
	tests := []struct {
		name  string
		value string
		run   func(context.Context, []string) (string, error)
		want  string
	}{
		{"a refused configuration", "Emacs", nil, "never frozen"},
		{"a failed energy sample", "", func(context.Context, []string) (string, error) { return "garbage", nil }, "the energy sample failed"},
		{"a failed traffic sample", "", func(_ context.Context, argv []string) (string, error) {
			if argv[0] == "nettop" {
				return "garbage", nil
			}
			if argv[0] == "top" {
				return "PID POWER\n", nil
			}
			return "", nil
		}, "the network traffic sample failed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			var out, errOut bytes.Buffer
			code := runFreezeSurvey(context.Background(), "darwin", func(string) string { return tt.value }, tt.run, func(context.Context, int) error { return nil }, &out, &errOut)
			if code != 1 || out.Len() != 0 || !strings.Contains(errOut.String(), tt.want) {
				t.Fatalf("code %d out %q err %q", code, out.String(), errOut.String())
			}
		})
	}
}
