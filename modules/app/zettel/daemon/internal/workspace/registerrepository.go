package workspace

import (
	"context"
	"fmt"
	"os"
	"path/filepath"

	"zettel/daemon/internal/dirpath"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
)

// opRegisterRepository is the operation every record this verb writes is filed
// under. It is its own operation rather than opRegister's: a repository
// registered on its own has no workspace, so its records cannot be read out of
// a workspace's sink, and a reader asking "what repositories were registered"
// wants exactly these lines.
const opRegisterRepository = "daemon.repository.register"

// RegisteredRepository is what RegisterRepository answers: the repository, and
// the MAIN-WORKTREE WORKSPACE registered under it.
//
// The two already-known bools are INDEPENDENT and neither implies the other. A
// repository minted by an earlier registration is already known while its
// workspace is too; a repository a registry written before the main-worktree
// guarantee holds is already known while its workspace is freshly minted.
type RegisteredRepository struct {
	// Repository is the repository's record, keyed by its main-worktree dir.
	Repository wsm.Repository
	// RepositoryAlreadyKnown reports that the registry already held the
	// repository, so nothing was minted for it.
	RepositoryAlreadyKnown bool
	// Workspace is the main worktree, registered as an open workspace through
	// the SAME registration RegisterWorkspace runs. Always set on success.
	Workspace wsm.Workspace
	// WorkspaceAlreadyKnown reports that the registry already held a workspace
	// for the main-worktree dir, so this call adopted it.
	WorkspaceAlreadyKnown bool
}

// RegisterRepository records a repository resolved from ANY path inside it,
// AND registers that repository's main worktree as an open workspace.
//
// THE PATH IS ANY PATH, a file as readily as a directory, because that is what
// the caller has: the editor's gesture is "pick a file". A file's directory is
// what git is asked about; a directory is asked about as it stands.
//
// THE REPOSITORY IS ITS MAIN WORKTREE, exactly as registration derives it for
// a workspace: workspace.v1's RepositoryRef.dir is "the repository's normalized
// main-worktree directory", and the two must agree or one repository would
// have two rows. So the resolution goes through the git client and the answer
// is normalized the same way.
//
// AND THE MAIN WORKTREE IS REGISTERED AS A WORKSPACE (owner ruling,
// 2026-09-14). The first landing stopped at the repository row, and a
// repository with NO WORKSPACE is not selectable: `SPC p p' completes over
// live workspaces, so the owner who registered the repository they were
// standing in still could not switch to it -- "I expect the main repo to be
// added as an actual workspace as well". The main worktree is a git worktree
// like any other, so it goes through `register', the SAME body
// RegisterWorkspace runs: same mint, same derived naming, same roster row,
// same session revival, same refusals. Nothing about this directory depends on
// which rpc announced it.
//
// IDEMPOTENT ON BOTH HALVES, and the bools say which each was: a repository or
// a workspace the registry already holds is answered with its own record and
// `true`, which is an answer and not a refusal.
func (v *verbs) RegisterRepository(ctx context.Context, path string) (RegisteredRepository, error) {
	global := v.deps.Log.Global().With(dlog.Context{"path": path})

	normalized, err := v.resolveRepositoryDir(ctx, global, "RegisterRepository", opRegisterRepository, path)
	if err != nil {
		return RegisteredRepository{}, err
	}
	// The default branch is READ OFF GIT the way registration reads it, because
	// a repository row with no default branch is a merge target nobody can
	// resolve later, and the announcing caller is the only party that can look
	// it up.
	defaultBranch, err := v.deps.Git.DefaultBranch(ctx, normalized)
	if err != nil {
		global.Error(opRegisterRepository, "could not resolve the repository default branch", dlog.Context{
			"dir": normalized, "cause": err.Error(),
		})
		return RegisteredRepository{}, fmt.Errorf("register repository %q: default branch: %w", path, err)
	}

	// WHETHER THE REPOSITORY WAS ALREADY KNOWN is read before the
	// registration, because the registration mints the repository as part of
	// registering its main worktree and says nothing about which it did --
	// and that bool is half of what the user is told. The repository is never
	// written on its own: it is known exactly as long as its main worktree is
	// a registered workspace, so that registration is its one mint.
	known, err := v.repositoryRegisteredAt(ctx, normalized)
	if err != nil {
		global.Error(opRegisterRepository, "could not read whether the repository is already registered", dlog.Context{
			"dir": normalized, "cause": err.Error(),
		})
		return RegisteredRepository{}, fmt.Errorf("register repository %q: %w", path, err)
	}

	workspace, workspaceCreated, err := v.register(ctx, normalized, wsm.RegisterFacts{
		RepoDir: normalized, DefaultBranch: defaultBranch,
	})
	if err != nil {
		// `register' recorded the failure itself (a fault at ERROR, a refusal
		// at INFO), so it is surfaced and not recorded again.
		return RegisteredRepository{}, namedRefusal(err, "RegisterRepository")
	}
	repositories, err := v.deps.DB.ListRepositories(ctx)
	if err != nil {
		global.Error(opRegisterRepository, "could not read the registered repository back", dlog.Context{
			"dir": normalized, "cause": err.Error(),
		})
		return RegisteredRepository{}, fmt.Errorf("register repository %q: read it back: %w", path, err)
	}
	record, found := wsm.RepositoryWithID(repositories, workspace.Repo)
	if !found {
		global.Error(opRegisterRepository, "the main worktree's registration names a repository the registry does not hold", dlog.Context{
			"dir": normalized, "workspace": string(workspace.ID), "repository": string(workspace.Repo),
		})
		return RegisteredRepository{}, fmt.Errorf("register repository %q: repository %q of workspace %q is not registered", path, workspace.Repo, workspace.ID)
	}
	global.Info(opRegisterRepository, "registered a repository", dlog.Context{
		"path": path, "dir": record.Dir, "repository": string(record.ID),
		"already_known": known, "default_branch": record.DefaultBranch,
	})
	global.Info(opRegisterRepository, "registered the repository's main worktree as a workspace", dlog.Context{
		"dir": workspace.Dir, "repository": string(record.ID), "workspace": string(workspace.ID),
		"workspace_already_known": !workspaceCreated,
	})
	// THE ROSTER IS ALREADY REPUBLISHED. `register' publishes it as the last
	// thing it does, and the repository row -- minted before that call -- is in
	// what it published. A second publish here would push the same roster
	// twice for one gesture.
	return RegisteredRepository{
		Repository:             record,
		RepositoryAlreadyKnown: known,
		Workspace:              workspace,
		WorkspaceAlreadyKnown:  !workspaceCreated,
	}, nil
}

// resolveRepositoryDir answers the normalized main-worktree directory of the
// repository PATH lies in, which is what a repository's record is keyed by.
// A path that cannot be read, or that lies in no repository with a main
// worktree, is RPC's typed refusal; a git or normalization failure is
// recorded under OP at ERROR and returned wrapped.
func (v *verbs) resolveRepositoryDir(ctx context.Context, log dlog.Logger, rpc, op, path string) (string, error) {
	dir, err := repositoryProbeDir(path)
	if err != nil {
		return "", refuse(log, rpc, ArmUnreadablePath,
			fmt.Sprintf("%q cannot be read: %v", path, err), false)
	}
	// THE PROBE, NOT THE RESOLUTION. A path outside every repository is the
	// answer this question was asked to get -- somebody picked the wrong file
	// -- so it must not be a fault in the log. gitclient.RepositoryOf answers
	// it as an ordinary false; MainWorktree, which records a refusal at error,
	// is for a directory already established as a worktree.
	main, inRepository, err := v.deps.Git.RepositoryOf(ctx, dir)
	if err != nil {
		log.Error(op, "git could not be asked what repository the path is in", dlog.Context{
			"probe_dir": dir, "cause": err.Error(),
		})
		return "", fmt.Errorf("resolve the repository of %q: %w", path, err)
	}
	if !inRepository {
		return "", refuse(log, rpc, ArmNotInARepository,
			fmt.Sprintf("%q is not inside a git repository with a main worktree", path), false)
	}
	normalized, err := normalizeDir(main)
	if err != nil {
		log.Error(op, "the resolved main worktree cannot be normalized", dlog.Context{
			"main_worktree": main, "cause": err.Error(),
		})
		return "", fmt.Errorf("resolve the repository of %q: %w", path, err)
	}
	return normalized, nil
}

// repositoryProbeDir answers the directory git is asked about for PATH: the
// path itself when it is a directory, its parent when it is a file. A path
// that cannot be stat'ed at all has no probe directory, which is the
// unreadable_path refusal, and so is an empty or relative one: it is never
// resolved against the daemon's working directory (dirpath.Absolute).
func repositoryProbeDir(path string) (string, error) {
	abs, err := dirpath.Absolute(path, "")
	if err != nil {
		return "", err
	}
	info, err := os.Stat(abs)
	if err != nil {
		return "", err
	}
	if info.IsDir() {
		return abs, nil
	}
	return filepath.Dir(abs), nil
}
