package workspace

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"strings"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

// opForgetRepository is the operation every record of a repository forget is
// filed under, whether it names one repository or a directory of them.
const opForgetRepository = "daemon.repository.forget"

// rpcForgetRepository names the rpc every refusal of a repository forget
// answers under.
const rpcForgetRepository = "ForgetRepository"

// ForgottenRepository is one repository a ForgetRepository deleted: its
// record, and the records of every workspace that went with it.
type ForgottenRepository struct {
	// Repository is the repository's record as the registry held it.
	Repository wsm.Repository
	// Workspaces are the workspace records deleted with it, in id order.
	Workspaces []wsm.Workspace
}

// ForgetRepository makes agent-repl stop knowing the repository PATH lies in:
// the undo for RegisterRepository (agentrepl.v1 ForgetRepository). PATH is
// resolved exactly as RegisterRepository resolves it, and a repository the
// registry does not hold is the unknown_repository refusal.
func (v *verbs) ForgetRepository(ctx context.Context, path string) (ForgottenRepository, error) {
	log := v.deps.Log.Global().With(dlog.Context{"path": path})
	dir, err := v.resolveRepositoryDir(ctx, log, rpcForgetRepository, opForgetRepository, path)
	if err != nil {
		return ForgottenRepository{}, err
	}
	repositories, err := v.deps.DB.ListRepositories(ctx)
	if err != nil {
		log.Error(opForgetRepository, "could not read the registered repositories; nothing was forgotten", dlog.Context{
			"dir": dir, "cause": err.Error(),
		})
		return ForgottenRepository{}, fmt.Errorf("forget the repository of %q: %w", path, err)
	}
	if repository, found := wsm.RepositoryAt(repositories, dir); found {
		forgotten, err := v.forgetRepositories(ctx, log, []wsm.Repository{repository})
		if err != nil {
			return ForgottenRepository{}, err
		}
		return forgotten[0], nil
	}
	return ForgottenRepository{}, refuseWith(log, rpcForgetRepository, ArmUnknownRepository,
		fmt.Sprintf("%q lies in the repository %q, which agent-repl does not know", path, dir), false,
		map[string]any{"dir": dir})
}

// ForgetRepositoriesUnder forgets every registered repository whose
// main-worktree directory is DIR or lies beneath it. DIR is searched in the
// registry rather than resolved through git, so a directory holding no
// registered repository answers an empty list, which is not a refusal.
func (v *verbs) ForgetRepositoriesUnder(ctx context.Context, dir string) ([]ForgottenRepository, error) {
	log := v.deps.Log.Global().With(dlog.Context{"under": dir})
	root, err := normalizeDir(dir)
	if err != nil {
		return nil, refuse(log, rpcForgetRepository, ArmUnreadablePath,
			fmt.Sprintf("%q cannot be read: %v", dir, err), false)
	}
	repositories, err := v.deps.DB.ListRepositories(ctx)
	if err != nil {
		log.Error(opForgetRepository, "could not read the registered repositories; nothing was forgotten", dlog.Context{
			"root": root, "cause": err.Error(),
		})
		return nil, fmt.Errorf("forget the repositories under %q: %w", dir, err)
	}
	var under []wsm.Repository
	for _, repository := range repositories {
		if dirIsUnder(repository.Dir, root) {
			under = append(under, repository)
		}
	}
	if len(under) == 0 {
		log.Info(opForgetRepository, "no registered repository lies under the directory; nothing was forgotten", dlog.Context{"root": root})
		return nil, nil
	}
	return v.forgetRepositories(ctx, log, under)
}

// dirIsUnder reports whether DIR is ROOT or lies beneath it. Both are
// normalized absolute directories.
func dirIsUnder(dir, root string) bool {
	return dir == root || strings.HasPrefix(dir, strings.TrimSuffix(root, string(filepath.Separator))+string(filepath.Separator))
}

// forgetRepositories forgets REPOSITORIES in order.
//
// EVERY REFUSAL IS JUDGED BEFORE ANY SESSION IS STOOD DOWN: each workspace
// of each repository must be this daemon's to stand down (owned) and must
// have no merge pending, so a refused request changes nothing at all. Then
// each repository goes on its own, its sessions first and its records in one
// transaction (forgetRepository), so a failure part way leaves every
// repository not yet deleted registered with all of its records.
func (v *verbs) forgetRepositories(ctx context.Context, log dlog.Logger, repositories []wsm.Repository) ([]ForgottenRepository, error) {
	workspaces, err := v.deps.DB.ListWorkspaces(ctx)
	if err != nil {
		log.Error(opForgetRepository, "could not read the registered workspaces; nothing was forgotten", dlog.Context{"cause": err.Error()})
		return nil, fmt.Errorf("forget repositories: list the workspaces: %w", err)
	}
	under := map[ids.RepoID][]wsm.Workspace{}
	for _, ws := range workspaces {
		under[ws.Repo] = append(under[ws.Repo], ws)
	}
	for _, repository := range repositories {
		for _, ws := range under[repository.ID] {
			if err := v.judgeForgettable(ctx, ws); err != nil {
				return nil, err
			}
		}
	}
	forgotten := make([]ForgottenRepository, 0, len(repositories))
	for _, repository := range repositories {
		one, err := v.forgetRepository(ctx, log, repository, under[repository.ID])
		if err != nil {
			return nil, err
		}
		forgotten = append(forgotten, one)
	}
	return forgotten, nil
}

// judgeForgettable answers the refusal that keeps WS's repository from being
// forgotten, nil when there is none: WS is served by another daemon, or a
// merge of WS is running or waiting.
func (v *verbs) judgeForgettable(ctx context.Context, ws wsm.Workspace) error {
	_, wsLog, err := v.owned(ctx, rpcForgetRepository, ws.ID)
	if err != nil {
		return err
	}
	state, pending, err := v.pendingMergeOf(ctx, ws.ID)
	if err != nil {
		wsLog.Error(opForgetRepository, "could not read whether the workspace has a merge pending; nothing was forgotten", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("forget the repository of %q: %w", ws.ID, err)
	}
	if pending {
		return refuseWith(wsLog, rpcForgetRepository, ArmMergePending,
			fmt.Sprintf("workspace %q has a merge %s; evict it from the queue first", ws.Name, state), false,
			map[string]any{"workspace": ws.Ref(), "merge_state": state})
	}
	return nil
}

// forgetRepository forgets one repository: every live session of its
// WORKSPACES is stood down, then the repository and every workspace record
// under it are deleted in one transaction (wsm.ForgetRepository). No file is
// touched.
func (v *verbs) forgetRepository(ctx context.Context, log dlog.Logger, repository wsm.Repository, workspaces []wsm.Workspace) (ForgottenRepository, error) {
	log = log.With(dlog.Context{"repository": string(repository.ID), "dir": repository.Dir})

	// NO START RUNS ACROSS THE FORGET (startfence.go): each workspace's start
	// under way is ended and no new one begins until the records are gone,
	// so nothing revives a session this forget stood down.
	var releases []func()
	defer func() {
		for _, release := range releases {
			release()
		}
	}()
	for _, ws := range workspaces {
		release, err := v.deps.Sessions.FenceStarts(ctx, ws.ID)
		if err != nil {
			log.Error(opForgetRepository, "a workspace's start under way did not end; the repository was not forgotten", dlog.Context{
				"workspace": string(ws.ID), "cause": err.Error(),
			})
			return ForgottenRepository{}, fmt.Errorf("forget repository %q: fence %q: %w", repository.Dir, ws.ID, err)
		}
		releases = append(releases, release)
	}

	// THE SESSIONS GO BEFORE THE ROWS, as in a workspace's forget: once the
	// rows are gone no verb can name these shims again.
	for _, ws := range workspaces {
		wsLog := log.With(dlog.Context{dlog.KeyWorkspaceID: string(ws.ID), "workspace_dir": ws.Dir})
		if !v.deps.Sessions.Held(ws.ID) {
			wsLog.Debug(opForgetRepository, "no live session to stand down before the forget", nil)
			continue
		}
		wsLog.Info(opForgetRepository, "standing the workspace's live session down before its repository is forgotten", nil)
		if _, err := v.endSession(ctx, wsLog, ws.ID, "ForgetRepository"); err != nil {
			wsLog.Error(opForgetRepository, "the workspace's session could not be stood down; the repository was not forgotten", dlog.Context{
				"cause": err.Error(),
			})
			return ForgottenRepository{}, fmt.Errorf("forget repository %q: %w", repository.Dir, err)
		}
	}

	log.Info(opForgetRepository, "forgetting the repository and every workspace record under it", dlog.Context{
		"workspaces": len(workspaces),
	})
	report, err := v.deps.DB.ForgetRepository(ctx, repository.ID)
	if errors.Is(err, wsm.ErrRepositoryInUse) {
		// A merge queued after the judgment, which the deletion's own
		// transaction refused: nothing was deleted.
		return ForgottenRepository{}, refuse(log, rpcForgetRepository, ArmMergePending,
			fmt.Sprintf("a merge reached the queue of %q while it was being forgotten: %v", repository.Dir, err), false)
	}
	if err != nil {
		log.Error(opForgetRepository, "could not delete the repository's records; it is still registered", dlog.Context{"cause": err.Error()})
		return ForgottenRepository{}, fmt.Errorf("forget repository %q: %w", repository.Dir, err)
	}

	deleted := map[ids.WorkspaceID]bool{}
	for _, ws := range report.Workspaces {
		deleted[ws] = true
	}
	listed := map[ids.WorkspaceID]bool{}
	for _, ws := range workspaces {
		listed[ws.ID] = true
	}
	// A SPACE'S LEAD IS NEVER LISTED (wsm.ListWorkspaces carries no
	// subsection or one-shots lead) and never runs a session, so its deletion
	// is no late arrival.
	for _, ws := range report.SpaceLeads {
		listed[ws] = true
	}
	// A WORKSPACE REGISTERED UNDER THE REPOSITORY AFTER IT WAS LISTED went
	// with it too, its session never stood down above; it is stood down now,
	// by its id, which still names its shim.
	for _, ws := range report.Workspaces {
		if listed[ws] {
			continue
		}
		wsLog := log.With(dlog.Context{dlog.KeyWorkspaceID: string(ws)})
		wsLog.Warn(opForgetRepository, "a workspace registered while its repository was being forgotten went with it; standing its session down", nil)
		if _, err := v.endSession(ctx, wsLog, ws, "ForgetRepository"); err != nil {
			wsLog.Error(opForgetRepository, "the late workspace's session could not be stood down after its records were deleted", dlog.Context{"cause": err.Error()})
			return ForgottenRepository{}, fmt.Errorf("forget repository %q: stand %q down: %w", repository.Dir, ws, err)
		}
	}
	forgotten := ForgottenRepository{Repository: repository}
	for _, ws := range workspaces {
		if !deleted[ws.ID] {
			continue
		}
		forgotten.Workspaces = append(forgotten.Workspaces, ws)
		// THE RECORDS' DELETION ENDED ANY REQUEST THE WORKSPACE HELD OFF
		// ITS QUEUE, so the roster stops drawing it, as a finish's does.
		v.deps.Merge.OnWorkspaceFinished(ctx, ws.ID)
		// A failed eviction is a leak rather than a correctness failure, as
		// in a workspace's forget: the records are already gone.
		if err := v.deps.Log.Evict(ws.Dir); err != nil {
			log.Warn(opForgetRepository, "could not evict a forgotten workspace's log sinks", dlog.Context{
				"workspace": string(ws.ID), "workspace_dir": ws.Dir, "cause": err.Error(),
			})
		}
	}
	log.Info(opForgetRepository, "forgot the repository; no file was touched", dlog.Context{
		"workspaces_forgotten": ids.Strings(report.Workspaces),
	})
	v.republishRegistry(ctx, log, opForgetRepository)
	return forgotten, nil
}
