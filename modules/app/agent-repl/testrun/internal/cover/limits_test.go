package cover

import (
	"os"
	"path/filepath"
	"testing"

	"agentrepl/testrun/internal/command"
	"agentrepl/testrun/internal/command/commandtest"
)

func TestEveryHangingReportCommandFailsAtItsBound(t *testing.T) {
	tests := []struct {
		name  string
		limit *command.Limit
		run   func(dir, hanging string) ([]byte, error)
		want  string
	}{
		{name: "a go tool command", limit: &goToolLimit, want: "go tool covdata", run: func(dir, _ string) ([]byte, error) {
			return GoTool(dir, "tool", "covdata", "textfmt")
		}},
		{name: "c8", limit: &c8Limit, want: "render the shim's e2e reach with c8", run: func(dir, hanging string) ([]byte, error) {
			return Command(dir, hanging, "report")
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a program that never answers, as go on PATH.
			commandtest.Expire(t, tt.limit)
			bin := t.TempDir()
			hanging := filepath.Join(bin, "go")
			if err := os.WriteFile(hanging, []byte(commandtest.Hang), 0o755); err != nil {
				t.Fatal(err)
			}
			t.Setenv("PATH", bin+string(os.PathListSeparator)+os.Getenv("PATH"))

			// Act
			out, err := tt.run(t.TempDir(), hanging)

			// Assert
			if out != nil {
				t.Fatalf("output = %q, want none", out)
			}
			commandtest.AssertTimedOut(t, err, tt.want)
		})
	}
}
