package workspace

import (
	"context"
	"fmt"

	"agentrepl/logging/logsite"

	"agent-repld/internal/dlog"
	"agent-repld/internal/wsm"
)

// linkedTree is a repository workspace's linked worktree on disk, with the
// repository it is removed from.
type linkedTree struct{ repo, dir, branch string }

// linkedTreeOf answers the linked worktree RECORD has on disk: nil when it has
// none (its tree is already gone, or it is a zettel chat thread, which never
// had one). A repository's lead never finishes, so no main worktree reaches
// here.
//
// A failure is recorded here, once, under OP: as UNREADABLE when the directory
// could not be read, as UNRESOLVED when the repository could not be resolved.
// The caller wraps it.
func (v *verbs) linkedTreeOf(ctx context.Context, log dlog.Logger, op string, record wsm.Workspace, unreadable, unresolved logsite.Message) (*linkedTree, error) {
	if record.Kind != wsm.WorkspaceKindRepository {
		return nil, nil
	}
	present, err := dirPresent(record.Dir)
	if err != nil {
		log.Log(dlog.LevelError, op, unreadable, dlog.Context{"dir": record.Dir, "cause": err.Error()})
		return nil, fmt.Errorf("stat the worktree: %w", err)
	}
	if !present {
		return nil, nil
	}
	repo, err := v.repoDirOf(ctx, record)
	if err != nil {
		log.Log(dlog.LevelError, op, unresolved, dlog.Context{"cause": err.Error()})
		return nil, err
	}
	return &linkedTree{repo: repo, dir: record.Dir, branch: record.Branch}, nil
}

// removeLinkedTree removes TREE with REMOVE, the git client's forced or clean
// removal. Every removal a finish, a purge or a retire makes goes through here.
//
// ONE REMOVAL PER REPOSITORY AT A TIME: a removal ends with `git worktree
// prune`, which drops the record of any tree it finds off its path, and a
// removal beside it moves its own tree off its path. The caller records a
// failure, since only it knows what the failure leaves.
func (v *verbs) removeLinkedTree(ctx context.Context, tree linkedTree, remove func(ctx context.Context, repoDir, worktreeDir string) error) error {
	defer v.repoTreeRemovals.Lock(tree.repo)()
	return remove(ctx, tree.repo, tree.dir)
}
