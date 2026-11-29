package dlog

import (
	"errors"
	"io/fs"
	"path/filepath"
	"strings"
)

// OnlyLogLinks answers how many log links DIR holds when it holds NOTHING BUT
// LOG LINKS, and 0 when it holds anything else or nothing at all. A log link is
// a symlink named `*.log` directly in the canonical log directory
// (`.claude/emacs`, linkDirRel); the directories leading to the links are the
// only other entries allowed.
//
// It is the one judgment of whether a directory is only what a runtime's log
// sink re-made in it: a runtime that re-made its log link inside a worktree
// while `git worktree remove` emptied it leaves exactly this shape behind, and
// the removal fails with "Directory not empty". Both the worktree removal's
// postcondition (gitclient) and the reaper's leftover sweep (worktreereap) ask
// it, so the two can never disagree on what may be deleted.
//
// THE SHAPE IS THE WHOLE TEST, and it is strict. A directory holding anything
// else -- a file, a `.git`, a link named otherwise, a link elsewhere -- answers
// 0; so does an empty one, which a worktree being made this instant could be.
// Deleting a directory it answered for deletes the links, never what they name
// (the targets live under the state root). A directory it cannot walk is an
// error, never an answer.
func OnlyLogLinks(dir string) (int, error) {
	links := 0
	other := errors.New("not only log links")
	err := filepath.WalkDir(dir, func(path string, d fs.DirEntry, err error) error {
		if err != nil {
			return err
		}
		if d.IsDir() {
			return nil
		}
		rel, err := filepath.Rel(dir, path)
		if err != nil {
			return err
		}
		if d.Type()&fs.ModeSymlink == 0 || filepath.Dir(rel) != linkDirRel || !strings.HasSuffix(d.Name(), ".log") {
			return other
		}
		links++
		return nil
	})
	if errors.Is(err, other) {
		return 0, nil
	}
	if err != nil {
		return 0, err
	}
	return links, nil
}
