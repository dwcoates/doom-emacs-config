// Package gitinfo is the runner's one way to ask git about the checkout it
// runs in: its branch and commit, whether its files differ from that commit,
// and anything else a caller names. Every question goes through Output, so a
// failure always says which git command failed and what git printed.
package gitinfo

import (
	"bytes"
	"strings"
	"time"

	"agentrepl/testrun/internal/command"
)

// gitBinary is the git the runner runs; tests point it at a fake.
var gitBinary = "git"

// THE BOUNDS OF THE RUNNER'S GIT COMMANDS. Each is two to three times its
// command's healthy worst case, MEASURED 2026-12-22 on this repository on a
// 16-core host under a load average of 11-22. They are variables only so a
// test can make one expire.
var (
	// gitLimit bounds a command that reads git's records: ls-files 96ms at
	// worst over 100 runs, worktree list, rev-parse and branch under 30ms; a
	// full run slows a wait-bound step about 7x.
	gitLimit = command.Limit{Expected: 700 * time.Millisecond, Bound: 2 * time.Second}
	// gitStatusLimit bounds `git status`, which re-reads every file whose
	// stat git's index does not hold: 1.18s at worst, for an index holding
	// none, as a fresh checkout's may.
	gitStatusLimit = command.Limit{Expected: 1200 * time.Millisecond, Bound: 3600 * time.Millisecond}
)

// Output runs `git -C repo args...` and answers its standard output, killing
// a git that has not answered within its bound.
func Output(repo string, args ...string) ([]byte, error) {
	limit := gitLimit
	if len(args) > 0 && args[0] == "status" {
		limit = gitStatusLimit
	}
	return command.Output(command.Call{
		What: "git " + strings.Join(args, " "), Limit: limit,
		Name: gitBinary, Args: append([]string{"-C", repo}, args...),
	})
}

// Head answers the checkout's branch ("" when detached) and HEAD commit.
func Head(repo string) (branch, commit string, err error) {
	b, err := Output(repo, "branch", "--show-current")
	if err != nil {
		return "", "", err
	}
	c, err := Output(repo, "rev-parse", "HEAD")
	if err != nil {
		return "", "", err
	}
	return strings.TrimSpace(string(b)), strings.TrimSpace(string(c)), nil
}

// Dirty reports whether any file of the checkout differs from HEAD: a tracked
// change, or an untracked file git does not ignore.
func Dirty(repo string) (bool, error) {
	out, err := Output(repo, "status", "--porcelain", "--untracked-files=normal")
	if err != nil {
		return false, err
	}
	return len(bytes.TrimSpace(out)) > 0, nil
}
