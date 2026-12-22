// Package commandtest is what a test of a bounded command's timeout shares:
// a program that never answers, a Limit it meets at once, and the check of
// the failure it must answer.
package commandtest

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"

	"agentrepl/testrun/internal/command"
)

// Hang is a script that never answers.
const Hang = "#!/bin/sh\nexec /bin/sleep 300\n"

// Short is a Limit a hanging command meets at once.
var Short = command.Limit{Expected: 40 * time.Millisecond, Bound: 100 * time.Millisecond}

// OnPath writes script as the program name in a directory of the test's own,
// puts that directory first on PATH for the length of the test, and returns
// the program's path.
func OnPath(t testing.TB, name, script string) string {
	t.Helper()
	dir := t.TempDir()
	path := filepath.Join(dir, name)
	if err := os.WriteFile(path, []byte(script), 0o755); err != nil {
		t.Fatal(err)
	}
	t.Setenv("PATH", dir+string(os.PathListSeparator)+os.Getenv("PATH"))
	return path
}

// Expire sets *l to Short for the length of the test.
func Expire(t testing.TB, l *command.Limit) {
	t.Helper()
	old := *l
	t.Cleanup(func() { *l = old })
	*l = Short
}

// AssertTimedOut fails unless err says what did not answer within Short's
// bound, naming the expected time.
func AssertTimedOut(t testing.TB, err error, what string) {
	t.Helper()
	if err == nil {
		t.Fatalf("err = nil, want %q cut off at its bound", what)
		return
	}
	for _, w := range []string{what, "did not answer within " + Short.Bound.String(), "it is expected within " + Short.Expected.String()} {
		if !strings.Contains(err.Error(), w) {
			t.Errorf("err = %v, want it to mention %q", err, w)
		}
	}
}
