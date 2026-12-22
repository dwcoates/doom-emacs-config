package suites

import (
	"os"
	"path/filepath"
	"testing"

	"agentrepl/testrun/internal/command"
	"agentrepl/testrun/internal/command/commandtest"
	"agentrepl/testrun/roster"
)

// onPath puts a program named name, running script, first on PATH.
func onPath(t *testing.T, name, script string) {
	t.Helper()
	dir := t.TempDir()
	write(t, filepath.Join(dir, name), script, 0o755)
	t.Setenv("PATH", dir+string(os.PathListSeparator)+os.Getenv("PATH"))
}

// vitestTree is a module whose ensure script runs ensure, and a package in it
// with a vitest installed.
func vitestTree(t *testing.T, ensure string) (module, dir string) {
	t.Helper()
	module = t.TempDir()
	dir = filepath.Join(module, "pkg")
	write(t, filepath.Join(module, "bin", "ensure-deps.sh"), ensure, 0o755)
	write(t, filepath.Join(dir, "node_modules", "vitest", "package.json"), `{"version":"5.1.1"}`, 0o644)
	return module, dir
}

func TestEveryHangingListingFailsAtItsBound(t *testing.T) {
	const passing = "#!/bin/sh\nexit 0\n"
	tests := []struct {
		name  string
		limit *command.Limit
		run   func(t *testing.T) error
		want  string
	}{
		{name: "an ensure script", limit: &ensureLimit, want: "make it ready", run: func(t *testing.T) error {
			path := filepath.Join(t.TempDir(), "ensure.sh")
			write(t, path, commandtest.Hang, 0o755)
			return runEnsure("make it ready", path)
		}},
		{name: "vitest list's ensure step", limit: &ensureLimit, want: "ensure the npm deps of", run: func(t *testing.T) error {
			module, dir := vitestTree(t, commandtest.Hang)
			_, err := Lister{}.VitestNames(module, dir, "", []string{"a.test.ts"})
			return err
		}},
		{name: "vitest list", limit: &vitestNamesLimit, want: "list the vitest tests of a.test.ts", run: func(t *testing.T) error {
			module, dir := vitestTree(t, passing)
			onPath(t, "npx", commandtest.Hang)
			_, err := Lister{}.VitestNames(module, dir, "", []string{"a.test.ts"})
			return err
		}},
		{name: "vitest list --filesOnly", limit: &vitestFilesLimit, want: "list the vitest files of", run: func(t *testing.T) error {
			module, dir := vitestTree(t, passing)
			onPath(t, "npx", commandtest.Hang)
			_, err := vitestFilesUnder(module, dir, "")
			return err
		}},
		{name: "the ERT listing", limit: &ertNamesLimit, want: "list the ERT tests of test-a.el", run: func(t *testing.T) error {
			onPath(t, "emacs", commandtest.Hang)
			_, err := Lister{}.ERTNames(t.TempDir(), t.TempDir(), []string{"test-a.el"})
			return err
		}},
		{name: "a harness's --list", limit: &harnessListLimit, want: "list h's harness items", run: func(t *testing.T) error {
			module := t.TempDir()
			write(t, filepath.Join(module, "h.sh"), commandtest.Hang, 0o755)
			_, err := Lister{}.HarnessGroups(Layout{Repo: module, Module: module}, roster.Suite{Name: "h", Kind: roster.SplitScript, Path: "h.sh"})
			return err
		}},
		{name: "go list", limit: &goListLimit, want: "list the packages of ./...", run: func(t *testing.T) error {
			onPath(t, "go", commandtest.Hang)
			_, err := goTestedPackages(t.TempDir())
			return err
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			commandtest.Expire(t, tt.limit)

			// Act
			err := tt.run(t)

			// Assert
			commandtest.AssertTimedOut(t, err, tt.want)
		})
	}
}
