package features

import (
	"os"
	"path/filepath"
	"regexp"
	"strings"
	"testing"

	"agent-repld/internal/usersetup"
)

func TestFromEnv(t *testing.T) {
	tests := []struct {
		name    string
		env     map[string]string
		want    Set
		wantErr string
	}{
		{name: "unset variables leave every feature off", env: map[string]string{}, want: Set{}},
		{name: "on turns the Chess.com features on", env: map[string]string{EnvChesscom: "on"}, want: Set{Chesscom: true}},
		{name: "on turns the Slack features on", env: map[string]string{EnvSlack: "on"}, want: Set{Slack: true}},
		{name: "both turned on are both on", env: map[string]string{EnvChesscom: "on", EnvSlack: "on"}, want: Set{Chesscom: true, Slack: true}},
		{name: "off leaves a feature off", env: map[string]string{EnvChesscom: "off", EnvSlack: "off"}, want: Set{}},
		{name: "a Chess.com value that is neither is refused", env: map[string]string{EnvChesscom: "yes"}, wantErr: EnvChesscom + ` is "yes"`},
		{name: "a Slack value that is neither is refused", env: map[string]string{EnvSlack: "ON"}, wantErr: EnvSlack + ` is "ON"`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			getenv := func(name string) string { return tt.env[name] }

			// Act
			got, err := FromEnv(getenv)

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) || !strings.Contains(err.Error(), usersetup.Doc) {
					t.Fatalf("FromEnv error = %v, want one naming %q and pointing at %s", err, tt.wantErr, usersetup.Doc)
				}
				return
			}
			if err != nil || got != tt.want {
				t.Fatalf("FromEnv = (%+v, %v), want %+v", got, err, tt.want)
			}
		})
	}
}

func TestSetEnables(t *testing.T) {
	tests := []struct {
		name      string
		set       Set
		enabledBy []string
		want      bool
		wantErr   bool
	}{
		{name: "a requirement of no feature is always needed", set: Set{}, want: true},
		{name: "a requirement of a feature that is off is not needed", set: Set{Slack: true}, enabledBy: []string{Chesscom}, want: false},
		{name: "a requirement of a feature that is on is needed", set: Set{Chesscom: true}, enabledBy: []string{Chesscom}, want: true},
		{name: "a requirement of two features is needed when either is on", set: Set{Slack: true}, enabledBy: []string{Chesscom, Slack}, want: true},
		{name: "a name that is no feature is an error", set: Set{Chesscom: true}, enabledBy: []string{Chesscom, "chess"}, wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := tt.set.Enables(tt.enabledBy)

			// Assert
			if (err != nil) != tt.wantErr || (!tt.wantErr && got != tt.want) {
				t.Fatalf("Enables(%v) = (%v, %v), want %v (error %v)", tt.enabledBy, got, err, tt.want, tt.wantErr)
			}
		})
	}
}

// TestNamesAreTheInstallersFeatures pins the one list of features the daemon
// and bin/requirements.sh share, so a feature added to one is added to both.
func TestNamesAreTheInstallersFeatures(t *testing.T) {
	// Arrange
	script, err := os.ReadFile(filepath.Join("..", "..", "..", "bin", "requirements.sh"))
	if err != nil {
		t.Fatal(err)
	}
	m := regexp.MustCompile(`(?m)^FEATURES="([^"]*)"$`).FindSubmatch(script)
	if m == nil {
		t.Fatal("bin/requirements.sh declares no FEATURES")
	}

	// Act
	got := strings.Fields(string(m[1]))

	// Assert
	if strings.Join(got, " ") != strings.Join(Names, " ") {
		t.Fatalf("bin/requirements.sh's FEATURES = %v, want Names %v", got, Names)
	}
	for _, name := range Names {
		if want := "AGENT_REPL_" + strings.ToUpper(name); Var(name) != want {
			t.Fatalf("Var(%q) = %q, want %q, as feature_var answers", name, Var(name), want)
		}
	}
}

func TestAllTurnsEveryFeatureOn(t *testing.T) {
	// Act
	all := All()

	// Assert
	for _, name := range Names {
		if on, err := all.Enables([]string{name}); err != nil || !on {
			t.Fatalf("All().Enables(%q) = (%v, %v), want on", name, on, err)
		}
	}
}
