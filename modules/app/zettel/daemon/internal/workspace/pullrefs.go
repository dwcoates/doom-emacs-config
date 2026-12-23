package workspace

import (
	"context"
	"fmt"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ghrefs"
	"zettel/daemon/internal/wsm"
)

// opPullTarget is the operation a workspace's pull request target is bound
// under.
const opPullTarget = "daemon.workspace.pull_target"

// bindPullTarget installs on the feed the GitHub repository RECORD's
// `#<number>` references link into: the owner of the account its directory is
// routed to (Deps.PullOwners), and the repository's name as its `origin`
// remote gives it. A thread, or a repository whose origin is unreadable or off
// github.com, links nowhere; so does a repository on github.com whose account
// has no owner, which the feed records as a configuration gap. A git workspace whose repository the
// registry does not hold is an error.
func (v *verbs) bindPullTarget(ctx context.Context, log dlog.Logger, record wsm.Workspace) error {
	if record.IsThread() {
		v.deps.Feed.SetPullTarget(record.ID, nil)
		return nil
	}
	repos, err := v.deps.DB.ListRepositories(ctx)
	if err != nil {
		log.Error(opPullTarget, "could not list the repositories to bind the workspace's pull request target", dlog.Context{
			"workspace": string(record.ID), "cause": err.Error(),
		})
		return fmt.Errorf("bind the pull request target of %q: list the repositories: %w", record.ID, err)
	}
	repo, found := wsm.RepositoryWithID(repos, record.Repo)
	if !found {
		log.Error(opPullTarget, "the workspace's repository is not in the registry", dlog.Context{
			"workspace": string(record.ID), "repository": string(record.Repo),
		})
		return fmt.Errorf("bind the pull request target of %q: repository %q is not in the registry", record.ID, record.Repo)
	}
	// THE GITHUB NAME IS THE ORIGIN'S, never the checkout directory's: the
	// two differ (the `doom` checkout's origin is `doom-emacs-config`), and a
	// name read off the directory linked every `#n` to the wrong repository.
	_, name, remote, onGithub, err := ghrefs.OriginRepository(ctx, v.deps.Git, repo.Dir)
	if err != nil {
		// THE READ FAILED (the git leaf recorded why at ERROR): the
		// references link nowhere, and the registration goes on, since a
		// link target is no part of a workspace's being registered.
		log.Info(opPullTarget, "could not read the repository's origin remote; its references link nowhere", dlog.Context{
			"workspace": string(record.ID), "repository_dir": repo.Dir, "cause": err.Error(),
		})
		v.deps.Feed.SetPullTarget(record.ID, nil)
		return nil
	}
	if !onGithub && remote == "" {
		log.Debug(opPullTarget, "the repository has no origin remote; its references link nowhere", dlog.Context{
			"workspace": string(record.ID), "repository_dir": repo.Dir,
		})
		v.deps.Feed.SetPullTarget(record.ID, nil)
		return nil
	}
	if !onGithub {
		log.Debug(opPullTarget, "the repository's origin is not on github.com; its references link nowhere", dlog.Context{
			"workspace": string(record.ID), "repository_dir": repo.Dir, "origin": remote,
		})
		v.deps.Feed.SetPullTarget(record.ID, nil)
		return nil
	}
	// AN ACCOUNT WITH NO OWNER IS A CONFIGURATION GAP only once the
	// repository is known to be on GitHub: an owner is what its references
	// would then lack.
	configDir := v.deps.Accounts.ConfigDirFor(record.Dir)
	target, owned := v.deps.PullOwners.TargetFor(configDir, name)
	if !owned {
		log.Debug(opPullTarget, "the workspace's account has no GitHub owner; its references link nowhere", dlog.Context{
			"workspace": string(record.ID), "config_dir": configDir, "repository_dir": repo.Dir,
		})
		v.deps.Feed.SetPullTargetUnowned(record.ID, configDir)
		return nil
	}
	v.deps.Feed.SetPullTarget(record.ID, &target)
	return nil
}
