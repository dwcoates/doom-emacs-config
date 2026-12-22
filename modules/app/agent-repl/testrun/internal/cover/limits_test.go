package cover

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"

	"agentrepl/testrun/internal/command"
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
			old := *tt.limit
			t.Cleanup(func() { *tt.limit = old })
			*tt.limit = command.Limit{Expected: 40 * time.Millisecond, Bound: 100 * time.Millisecond}
			bin := t.TempDir()
			hanging := filepath.Join(bin, "go")
			if err := os.WriteFile(hanging, []byte("#!/bin/sh\nexec /bin/sleep 300\n"), 0o755); err != nil {
				t.Fatal(err)
			}
			t.Setenv("PATH", bin+string(os.PathListSeparator)+os.Getenv("PATH"))

			// Act
			out, err := tt.run(t.TempDir(), hanging)

			// Assert
			if err == nil || out != nil {
				t.Fatalf("= %q, %v; want an error and no output", out, err)
			}
			for _, w := range []string{tt.want, "did not answer within 100ms", "it is expected within 40ms"} {
				if !strings.Contains(err.Error(), w) {
					t.Errorf("err = %v, want it to mention %q", err, w)
				}
			}
		})
	}
}
