package deploy

import (
	"context"
	"strings"
	"testing"
)

// recordingRunner answers every command with success and keeps its argv.
type recordingRunner struct{ ran []string }

func (r *recordingRunner) Run(_ context.Context, _ string, argv []string) (string, int, error) {
	r.ran = append(r.ran, strings.Join(argv, " "))
	return "", 0, nil
}

func TestInstallLabelsReachTheManagerWithTheInstallsSuffix(t *testing.T) {
	ctx := context.Background()
	tests := []struct {
		name string
		call func(ServiceManager) error
		want string
	}{
		{name: "status", call: func(m ServiceManager) error { _, _, err := m.Status(ctx, "svc"); return err }, want: "launchctl print gui/7/svc.ab"},
		{name: "restart", call: func(m ServiceManager) error { return m.Restart(ctx, "svc") }, want: "launchctl kickstart -k gui/7/svc.ab"},
		{name: "stop", call: func(m ServiceManager) error { return m.Stop(ctx, "svc") }, want: "launchctl bootout gui/7/svc.ab"},
		{name: "start", call: func(m ServiceManager) error { return m.Start(ctx, "svc") }, want: "launchctl bootstrap gui/7 /agents/svc.ab.plist"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			runner := &recordingRunner{}
			labels := InstallLabels{Manager: &Launchctl{Binary: "launchctl", UID: 7, PlistDir: "/agents", Runner: runner}, Suffix: ".ab"}

			// Act
			err := tt.call(labels)

			// Assert
			if err != nil || len(runner.ran) != 1 || runner.ran[0] != tt.want {
				t.Fatalf("ran %q (error %v), want %q", runner.ran, err, tt.want)
			}
		})
	}
}
