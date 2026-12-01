// Package worktreedir is where a repository's linked worktrees are made: the
// one placement rule that the daemon's workspace creation
// (workspace.WorktreeDir) and the Resource Manager's landed-worktree reaper,
// which finds the leftovers lying beside them, both read. It reads only the
// filesystem, so it sits in both programs' closures.
package worktreedir

import (
	"fmt"
	"os"
	"path/filepath"
)

// Suffix is appended to a repository's own directory name to form the
// SIBLING worktrees directory new worktrees are created in. It is the
// spelling `agent-repl-worktree-dir-suffix' has carried all along.
const Suffix = "-worktrees"

// Parent answers the directory repoDir's new worktrees are made in: the
// SIBLING "<repo basename>-worktrees" of a main worktree, or a linked
// worktree's own parent.
func Parent(repoDir string) (string, error) {
	repoDir = Main(repoDir)
	gitPath := filepath.Join(repoDir, ".git")
	info, err := os.Stat(gitPath)
	if err != nil {
		return "", fmt.Errorf("stat %s: %w", gitPath, err)
	}
	parent := filepath.Dir(repoDir)
	if !info.Mode().IsRegular() {
		parent = filepath.Join(parent, filepath.Base(repoDir)+Suffix)
	}
	return parent, nil
}

// Main answers the worktree a repository directory names: a common dir
// ("<repo>/.git", the spelling the registry keys repositories by) reads back
// to "<repo>"; anything else is already a worktree and is answered as it
// stands.
func Main(repoDir string) string {
	if filepath.Base(repoDir) == ".git" {
		return filepath.Dir(repoDir)
	}
	return repoDir
}
