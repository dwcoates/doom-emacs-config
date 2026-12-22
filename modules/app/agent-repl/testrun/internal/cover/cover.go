// Package cover is `testrun cover-report`: merge the coverage counters every
// package unit of one Go module wrote, and print the module's function report
// and total.
package cover

import (
	"fmt"
	"io"
	"os"
	"path/filepath"
	"sort"
	"strings"
	"time"

	"agentrepl/testrun/internal/command"
)

// Runner runs one go tool command in dir and returns its stdout.
type Runner func(dir string, args ...string) ([]byte, error)

// goToolLimit bounds one `go tool` report command. MEASURED (2026-12-22,
// background priority, load 10-13): `covdata textfmt` over 3000 counter
// directories of the daemon took 0.21s, `cover -func` of its profile 0.36s.
var goToolLimit = command.Limit{Expected: 400 * time.Millisecond, Bound: 1200 * time.Millisecond}

// GoTool is the real Runner.
func GoTool(dir string, args ...string) ([]byte, error) {
	return command.Output(command.Call{
		What: "go " + strings.Join(args[:min(2, len(args))], " "), Limit: goToolLimit,
		Dir: dir, Name: "go", Args: args,
	})
}

// Report merges every coverage directory under covRoot and writes the
// function report plus a summary line to out.
func Report(goTool Runner, out io.Writer, name, module, covRoot string) error {
	entries, err := os.ReadDir(covRoot)
	if err != nil {
		return fmt.Errorf("cover: read %s: %w", covRoot, err)
	}
	var dirs []string
	for _, e := range entries {
		if e.IsDir() {
			dirs = append(dirs, filepath.Join(covRoot, e.Name()))
		}
	}
	sort.Strings(dirs)
	if len(dirs) == 0 {
		return fmt.Errorf("cover: %s holds no package coverage directories", covRoot)
	}
	profile := filepath.Join(covRoot, name+".coverprofile")
	if _, err := goTool(module, "tool", "covdata", "textfmt", "-i="+strings.Join(dirs, ","), "-o="+profile); err != nil {
		return fmt.Errorf("cover: merge %s's coverage: %w", name, err)
	}
	report, err := goTool(module, "tool", "cover", "-func="+profile)
	if err != nil {
		return fmt.Errorf("cover: %s's function report: %w", name, err)
	}
	lines := strings.Split(strings.TrimRight(string(report), "\n"), "\n")
	summary := lines[len(lines)-1]
	if !strings.Contains(summary, "(statements)") {
		return fmt.Errorf("cover: %s's coverage summary is malformed: %s", name, summary)
	}
	if _, err := out.Write(report); err != nil {
		return fmt.Errorf("cover: write the report: %w", err)
	}
	_, err = fmt.Fprintf(out, "[agent-repl-coverage] %s: %s\n", name, summary)
	return err
}
