package appfreeze

import (
	"reflect"
	"strings"
	"testing"
)

func TestAppsFromEnv(t *testing.T) {
	tests := []struct {
		name    string
		value   string
		want    []string
		wantErr bool
	}{
		{name: "unset is the default list", value: "", want: DefaultApps},
		{name: "none freezes nothing", value: " none ", want: nil},
		{name: "a list is trimmed in order", value: "Slack, Google Chrome ,Discord", want: []string{"Slack", "Google Chrome", "Discord"}},
		{name: "an empty entry is refused", value: "Slack,,Discord", wantErr: true},
		{name: "a duplicate is refused", value: "Slack,slack", wantErr: true},
		{name: "a path is refused", value: "/Applications/Slack.app", wantErr: true},
		{name: "the editor is refused", value: "Emacs", wantErr: true},
		{name: "a terminal is refused", value: "Slack,iTerm2", wantErr: true},
		{name: "a container runtime is refused", value: "Slack,Docker", wantErr: true},
		{name: "a container runtime is refused whatever its case", value: "orbstack", wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			getenv := func(k string) string {
				if k == EnvApps {
					return tt.value
				}
				return ""
			}

			// Act
			got, err := AppsFromEnv("darwin", getenv)

			// Assert
			if tt.wantErr {
				if err == nil {
					t.Fatalf("AppsFromEnv() = %v, want a refusal", got)
				}
				return
			}
			if err != nil {
				t.Fatalf("AppsFromEnv() error = %v", err)
			}
			if !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("AppsFromEnv() = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestTheDefaultListLeavesDockerAlone(t *testing.T) {
	// Act and assert: Docker is left alone (owner ruling, 2026-11-12; see DefaultApps).
	for _, app := range DefaultApps {
		if app == "Docker" {
			t.Fatal("DefaultApps names Docker")
		}
	}
}

func TestAppsFromEnvOnLinuxFreezesNothingUnlessNamed(t *testing.T) {
	// Act
	unset, unsetErr := AppsFromEnv("linux", func(string) string { return "" })
	named, namedErr := AppsFromEnv("linux", func(string) string { return "slack,chrome" })
	_, editorErr := AppsFromEnv("linux", func(string) string { return "emacs" })

	// Assert
	if unsetErr != nil || unset != nil || namedErr != nil || !reflect.DeepEqual(named, []string{"slack", "chrome"}) || editorErr == nil {
		t.Fatalf("unset %v (%v), named %v (%v), editor %v", unset, unsetErr, named, namedErr, editorErr)
	}
}

func TestDescribe(t *testing.T) {
	tests := []struct {
		name      string
		goos      string
		value     string
		wantApps  int
		wantLine  string
		wantError bool
	}{
		{name: "none says it freezes nothing", goos: "darwin", value: "none", wantLine: "=none: no application is frozen"},
		{name: "linux unset says it has no default", goos: "linux", wantLine: "no default list"},
		{name: "darwin unset reports the defaults", goos: "darwin", wantApps: len(DefaultApps), wantLine: "the default list is frozen: Slack"},
		{name: "a list reports its entries", goos: "darwin", value: "Slack,Zoom", wantApps: 2, wantLine: "freezes: Slack, Zoom"},
		{name: "a refused value is an error", goos: "darwin", value: "Emacs", wantError: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			getenv := func(string) string { return tt.value }
			apps, line, err := Describe(tt.goos, getenv)
			if tt.wantError {
				if err == nil {
					t.Fatalf("Describe() = %q, want a refusal", line)
				}
				return
			}
			if err != nil || len(apps) != tt.wantApps || !strings.Contains(line, tt.wantLine) {
				t.Fatalf("Describe() = %v, %q, %v", apps, line, err)
			}
		})
	}
}
