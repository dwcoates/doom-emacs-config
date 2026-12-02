package main

import (
	"bytes"
	"context"
	"errors"
	"os"
	"path/filepath"
	"strings"
	"testing"
)

func TestRunHotspotData(t *testing.T) {
	boom := errors.New("boom")
	nmcli := func(out string, err error) func(context.Context, []string) (string, error) {
		return func(context.Context, []string) (string, error) { return out, err }
	}
	tests := []struct {
		name             string
		goos, sub        string
		hotspot          string
		run              func(context.Context, []string) (string, error)
		wantCode         int
		wantOut, wantErr string
	}{
		{"linux check marked", "linux", "check", "Phone", nmcli("yes\n", nil), 0, "marked metered", ""},
		{"linux check unmarked can be set", "linux", "check", "Phone", nmcli("no\n", nil), exitHotspotUnset, "not an explicit yes", ""},
		{"macos check unconfirmed needs the owner", "darwin", "check", "Phone", nil, exitHotspotNeedsUser, "System Settings", ""},
		{"no hotspot needs the owner", "linux", "check", "", nil, exitHotspotNeedsUser, "is not set", ""},
		{"check failure is loud", "linux", "check", "Phone", nmcli("", boom), 1, "", "boom"},
		{"linux set", "linux", "set", "Phone", nmcli("", nil), 0, "marked \"Phone\" low-data", ""},
		{"set failure is loud", "linux", "set", "Phone", nmcli("", boom), 1, "", "boom"},
		{"macos set is refused", "darwin", "set", "Phone", nil, 1, "", "without the owner"},
		{"unknown subcommand", "linux", "bogus", "Phone", nil, 1, "", "unknown subcommand"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			var out, errOut bytes.Buffer
			code := runHotspotData(context.Background(), tt.goos, []string{tt.sub}, func(string) string { return tt.hotspot }, t.TempDir(), tt.run, &out, &errOut)
			if code != tt.wantCode || !strings.Contains(out.String(), tt.wantOut) || !strings.Contains(errOut.String(), tt.wantErr) {
				t.Fatalf("code %d out %q err %q", code, out.String(), errOut.String())
			}
		})
	}
}

func TestRunHotspotDataConfirmThenCheckIsOK(t *testing.T) {
	// Arrange
	dir := t.TempDir()
	env := func(string) string { return "Phone" }
	var out, errOut bytes.Buffer

	// Act
	confirm := runHotspotData(context.Background(), "darwin", []string{"confirm"}, env, dir, nil, &out, &errOut)
	check := runHotspotData(context.Background(), "darwin", []string{"check"}, env, dir, nil, &out, &errOut)

	// Assert
	if confirm != 0 || check != 0 || !strings.Contains(out.String(), "confirmed Low Data Mode of \"Phone\"") {
		t.Fatalf("confirm %d check %d out %q err %q", confirm, check, out.String(), errOut.String())
	}
}

func TestRunHotspotDataConfirmFailsLoudly(t *testing.T) {
	// Arrange: the state dir path is a file, so it cannot be created.
	file := filepath.Join(t.TempDir(), "f")
	if err := os.WriteFile(file, nil, 0o600); err != nil {
		t.Fatal(err)
	}
	var out, errOut bytes.Buffer

	// Act
	code := runHotspotData(context.Background(), "darwin", []string{"confirm"}, func(string) string { return "Phone" }, filepath.Join(file, "sub"), nil, &out, &errOut)

	// Assert
	if code != 1 || !strings.Contains(errOut.String(), "create") {
		t.Fatalf("code %d err %q", code, errOut.String())
	}
}

func TestRunHotspotDataWantsOneSubcommand(t *testing.T) {
	var out, errOut bytes.Buffer
	if code := runHotspotData(context.Background(), "linux", nil, func(string) string { return "" }, t.TempDir(), nil, &out, &errOut); code != 1 || !strings.Contains(errOut.String(), "want one of") {
		t.Fatalf("code %d err %q", code, errOut.String())
	}
}
