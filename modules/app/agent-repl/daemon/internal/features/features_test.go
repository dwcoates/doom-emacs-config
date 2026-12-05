package features

import (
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
