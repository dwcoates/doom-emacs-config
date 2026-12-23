package worktreereap

import (
	"context"
	"errors"
	"io/fs"
	"os"
	"path/filepath"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/gitclient"
	"zettel/logging/logsite"
)

// A LEFTOVER is a directory in a repository's worktrees directory that git no
// longer lists as a worktree and that holds NOTHING BUT LOG LINKS, the shape
// dlog.OnlyLogLinks judges (symlinks named `*.log` directly in a
// `.claude/emacs` directory, and the directories leading to them). A runtime
// that re-made its log link inside a worktree while `git worktree remove`
// emptied it left exactly this behind, and the removal failed with "Directory
// not empty" (2026-10-25: eight of them under ~/.config/doom-worktrees, two
// links each). gitclient's removal now finishes such a tree itself; the sweep
// still removes one an older daemon, or a removal that ended before its
// postcondition, left behind.
//
// THE SHAPE IS THE WHOLE TEST, and it is strict; it is dlog.OnlyLogLinks's,
// shared with gitclient's removal so the two can never disagree. A directory
// holding anything else, or nothing, is no leftover and is kept; so is one an
// OPEN workspace names.

// sweepLeftovers removes the repository's leftovers. WORKTREES is git's
// listing, read once for the sweep: a listed directory is a worktree, never a
// leftover.
func (s *repoSweep) sweepLeftovers(ctx context.Context, worktrees []gitclient.Worktree) {
	fields := dlog.Context{"repo": string(s.repo.ID), "repo_dir": s.repo.Dir}
	parent, err := s.r.deps.WorktreeParent(s.repo.Dir)
	if err != nil {
		s.fail(ctx, opLeftover, logsite.Msg("the repository's worktrees directory could not be resolved; no leftover is swept"), fields, err)
		return
	}
	fields["worktrees_dir"] = parent
	entries, err := os.ReadDir(parent)
	if errors.Is(err, fs.ErrNotExist) {
		return
	}
	if err != nil {
		s.fail(ctx, opLeftover, logsite.Msg("the repository's worktrees directory could not be read; no leftover is swept"), fields, err)
		return
	}
	listed := map[string]bool{}
	for _, wt := range worktrees {
		listed[canonical(wt.Dir)] = true
	}
	for _, entry := range entries {
		if ctx.Err() != nil {
			return
		}
		if !entry.IsDir() {
			continue
		}
		dir := filepath.Join(parent, entry.Name())
		if listed[canonical(dir)] {
			continue
		}
		s.judgeLeftover(ctx, dir)
	}
}

// judgeLeftover removes DIR when it is a leftover.
func (s *repoSweep) judgeLeftover(ctx context.Context, dir string) {
	fields := dlog.Context{"repo": string(s.repo.ID), "repo_dir": s.repo.Dir, "dir": dir}
	if ws, ok := s.known.byDir[canonical(dir)]; ok && !ws.Closed {
		fields["workspace"] = string(ws.ID)
		s.keepLeftover(keepOpenWorkspace, fields)
		return
	}
	links, err := dlog.OnlyLogLinks(dir)
	if err != nil {
		s.fail(ctx, opLeftover, logsite.Msg("a directory beside the worktrees could not be read; it is kept"), fields, err)
		return
	}
	if links == 0 {
		s.keepLeftover(keepNotLeftover, fields)
		return
	}
	fields["log_links"] = links
	if s.opts.DryRun {
		s.report.Leftovers = append(s.report.Leftovers, dir)
		s.r.deps.Log.Info(opLeftover, "would remove a leftover directory that holds nothing but log links", fields)
		return
	}
	if err := os.RemoveAll(dir); err != nil {
		s.report.Kept[reasonRemoveFailed]++
		s.fail(ctx, opLeftover, logsite.Msg("a leftover directory could not be removed; it is kept"), fields, err)
		return
	}
	s.report.Leftovers = append(s.report.Leftovers, dir)
	s.r.deps.Log.Info(opLeftover, "removed a leftover directory that held nothing but log links", fields)
}

// keepLeftover counts and records a directory beside the worktrees left alone.
func (s *repoSweep) keepLeftover(reason string, fields dlog.Context) {
	s.report.Kept[reason]++
	fields["reason"] = reason
	s.r.deps.Log.Debug(opLeftover, "kept a directory beside the worktrees", fields)
}
