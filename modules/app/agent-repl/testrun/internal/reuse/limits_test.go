package reuse

import (
	"os"
	"path/filepath"
	"testing"

	"agentrepl/testrun/internal/command"
	"agentrepl/testrun/internal/command/commandtest"
)

// hanging is a directory holding a program NAME that never answers.
func hanging(t *testing.T, name string) string {
	t.Helper()
	dir := t.TempDir()
	if err := os.WriteFile(filepath.Join(dir, name), []byte(commandtest.Hang), 0o755); err != nil {
		t.Fatal(err)
	}
	return dir
}

func TestEveryHangingPlanningCommandFailsAtItsBound(t *testing.T) {
	tests := []struct {
		name  string
		limit *command.Limit
		run   func(t *testing.T) (answered bool, err error)
		want  string
	}{
		{name: "go list", limit: &goListLimit, want: "list the dependencies of ./...", run: func(t *testing.T) (bool, error) {
			t.Setenv("PATH", hanging(t, "go"))
			pkgs, err := ExecGoList(t.TempDir(), "", true, "./...")
			return pkgs != nil, err
		}},
		{name: "protoc", limit: &protocLimit, want: "compile the descriptor set of", run: func(t *testing.T) (bool, error) {
			t.Setenv("PATH", hanging(t, "protoc"))
			module := t.TempDir()
			src := filepath.Join(module, "proto", "src")
			if err := os.MkdirAll(src, 0o755); err != nil {
				t.Fatal(err)
			}
			if err := os.WriteFile(filepath.Join(src, "a.proto"), nil, 0o644); err != nil {
				t.Fatal(err)
			}
			bindings, err := ExecBindings(module, module)
			return bindings != nil, err
		}},
		{name: "the sandbox probe", limit: &sandboxProbeLimit, want: "probe the sandbox", run: func(t *testing.T) (bool, error) {
			return false, execProbe(filepath.Join(hanging(t, "sandbox-exec"), "sandbox-exec"))
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			commandtest.Expire(t, tt.limit)

			// Act
			answered, err := tt.run(t)

			// Assert
			commandtest.AssertTimedOut(t, err, tt.want)
			if answered {
				t.Fatal("answered a result beside the timeout")
			}
		})
	}
}

func TestExecProbeAnswersTheCommandsOutcome(t *testing.T) {
	tests := []struct {
		name    string
		program string
		fails   bool
	}{
		{name: "a command that succeeds", program: "/usr/bin/true"},
		{name: "a command that fails", program: "/usr/bin/false", fails: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			err := execProbe(tt.program)

			// Assert
			if (err != nil) != tt.fails {
				t.Fatalf("execProbe = %v, want failure %v", err, tt.fails)
			}
		})
	}
}
