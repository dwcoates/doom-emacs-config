package workspace

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"

	"zettel/daemon/internal/account"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/resolve/nameprefix"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/resolve/topbar"
	"zettel/daemon/internal/wsm"
	"zettel/logging/logsite"
)

// Register records a workspace Emacs announced. It is IDEMPOTENT by normalized
// directory: announcing the same tree twice yields the same workspace, with the
// same id, and mints nothing the second time.
//
// The facts the announcement omits are DERIVED FROM GIT rather than guessed:
// the repository is the tree's canonicalized common dir, the branch is what is
// checked out, and the parent branch is the repository's default branch. A
// directory that is not a git worktree at all is REFUSED — registering it would
// put a row in the roster that no git verb could ever act on.
func (v *verbs) Register(ctx context.Context, dir string, facts wsm.RegisterFacts) (wsm.Workspace, error) {
	record, _, err := v.register(ctx, dir, facts)
	return record, namedRefusal(err, "RegisterWorkspace")
}

// RegisterAll records every workspace Emacs re-announced in one call, each
// exactly as Register records it, and answers one Registered per dir, in the
// order given. One dir's refusal or fault never costs another its answer.
//
// THE DIRS ARE REGISTERED ONE AFTER ANOTHER AND THE ROSTER IS REPUBLISHED
// ONCE. Emacs re-announces every workspace it holds at a link edge, and as one
// RegisterWorkspace each that was dozens of concurrent registrations, each
// republishing the roster: every republication re-reads the whole arrangement
// on the state database's one connection, so the registrations queued behind
// each other's republications until Emacs's budget ran out (2026-11-03,
// `daemon.wsm.conn_pressure` led by `daemon.wsm.read_arrangement`). Here no
// two registrations contend, and the roster is read once, after the last.
func (v *verbs) RegisterAll(ctx context.Context, dirs []string) []Registered {
	answers := make([]Registered, 0, len(dirs))
	registered := 0
	for _, dir := range dirs {
		record, _, err := v.registerRow(ctx, dir, wsm.RegisterFacts{})
		if err == nil {
			registered++
		}
		answers = append(answers, Registered{Dir: dir, Record: record, Err: namedRefusal(err, "RegisterWorkspaces")})
	}
	global := v.deps.Log.Global().With(dlog.Context{"dirs": len(dirs), "registered": registered})
	v.republishRegistry(ctx, global, opRegister)
	global.Info(opRegister, "registered the re-announced workspaces one after another and republished the roster once", nil)
	return answers
}

// register is THE registration, and it is the only one. Both RegisterWorkspace
// and RegisterRepository run it -- the second for the repository's own main
// worktree (owner ruling, 2026-09-14) -- because one directory must not have
// two registration behaviors depending on which rpc announced it. A near-copy
// in the repository verb would have had to re-derive the naming, re-bind the
// resolvers, re-claim the serving ownership and re-decide the revival, and the
// two would have drifted the first time either changed.
//
// It answers `created` in addition to the record, which is what tells the
// repository verb whether it MINTED the workspace or adopted one the registry
// already held. Register itself has no field to put that in
// (RegisterWorkspaceSuccess carries the ref and nothing else) and drops it.
func (v *verbs) register(ctx context.Context, dir string, facts wsm.RegisterFacts) (wsm.Workspace, bool, error) {
	record, created, err := v.registerRow(ctx, dir, facts)
	if err != nil {
		return wsm.Workspace{}, false, err
	}
	v.republishRegistry(ctx, v.deps.Log.Global().With(dlog.Context{"dir": dir}), opRegister)
	return record, created, nil
}

// registerRow is the whole of a registration but the roster's republication,
// which is register's. ensureMainWorktree runs it for a linked worktree's main
// worktree INSIDE that worktree's own registration, whose republication then
// carries both rows: one gesture, one roster.
//
// EVERY FAILURE IS RECORDED HERE, once: a fault at ERROR, a refusal at INFO
// through its typed refusal. A caller wraps it and records nothing more.
func (v *verbs) registerRow(ctx context.Context, dir string, facts wsm.RegisterFacts) (wsm.Workspace, bool, error) {
	noDefaultBranch := logsite.Msg("could not resolve the repository default branch")
	global := v.deps.Log.Global().With(dlog.Context{"dir": dir})

	normalized, err := normalizeDir(dir)
	if err != nil {
		global.Error(opRegister, "the announced directory cannot be normalized", dlog.Context{"cause": err.Error()})
		return wsm.Workspace{}, false, fmt.Errorf("register %q: %w", dir, err)
	}
	// A DIRECTORY THE REGISTRY HOLDS AS ANOTHER KIND IS ANSWERED AS ITSELF.
	// Registration is idempotent by dir, and Emacs re-announces every
	// workspace it holds when its daemon changes (a handover, an outage),
	// chat threads included. A thread's directory is no git worktree and
	// never was: what it is was settled when it was made (CreateThread), so
	// its re-announcement re-opens and re-admits the row it already is, and
	// git is asked about nothing. Only a repository workspace's facts are
	// git's to say.
	held, err := v.deps.DB.WorkspaceByDir(ctx, normalized)
	// A WORKSPACE THIS DAEMON HANDED TO ITS SUCCESSOR REGISTERS THERE, and is
	// refused here before anything is written: no re-open, no serving claim,
	// no resolver binding. During the 13:55 handover on 2026-10-31 Emacs,
	// pointed at this daemon by the successor's not_yet_adopted, kept
	// re-registering workspaces the successor had already adopted; each
	// registration wrote this daemon back into the serving row and both
	// daemons served the same workspaces. Answering success without the claim
	// still left Emacs attached here, so the refusal names the successor
	// (transferring_away{address}) and Emacs walks on to it. Taking a
	// workspace back is the take-back's own arbitrated claim (rollout
	// reclaim), never a registration.
	if err == nil {
		if err := v.refuseHandedAway(ctx, global, held); err != nil {
			return wsm.Workspace{}, false, err
		}
	}
	switch {
	case err == nil && held.Kind != wsm.WorkspaceKindRepository:
		global.Debug(opRegister, "the announced directory is a workspace of a kind git does not describe", dlog.Context{
			"workspace": string(held.ID), "kind": string(held.Kind),
		})
		record, err := v.settleRegistered(ctx, global, normalized, held, false, facts)
		return record, false, err
	case err != nil && !errors.Is(err, wsm.ErrNotFound):
		global.Error(opRegister, "could not look up the announced directory's workspace", dlog.Context{"cause": err.Error()})
		return wsm.Workspace{}, false, fmt.Errorf("register %q: look up the held workspace: %w", normalized, err)
	}
	if !IsWorktree(normalized) {
		// THE RPC IS THE CALLER'S TO NAME. This body serves two of them, so
		// it raises the refusal unnamed and each verb stamps its own through
		// namedRefusal.
		return wsm.Workspace{}, false, refuse(global, "", ArmNotAWorktree,
			fmt.Sprintf("%q is not a git worktree", normalized), false)
	}

	// THE WORKSPACE SINK IS RESOLVED ONLY ONCE THE ROW EXISTS. A record's
	// `workspace_id` is the daemon-minted id, and until RegisterWorkspace
	// mints it there is no id to attribute these derivations to: they belong
	// to the announcement, so they go to the run log with the directory on
	// them, and every record from the mint onwards goes to the workspace's
	// own sink.
	// THE REPOSITORY IS ITS MAIN WORKTREE, not its common dir.
	// workspace.v1's RepositoryRef.dir is "the repository's normalized
	// main-worktree directory", and the merge geometry a top-level workspace
	// targets is that same directory: keyed by the common dir, every merge ran
	// `git -C <repo>/.git` and the self-repo comparison the rollout trigger
	// keys on could never match.
	//
	// AND IT IS ALWAYS GIT'S TO SAY. The row's repository is the roster's
	// grouping, so a workspace listed under a repository is a worktree OF that
	// repository only if the repository is read off the directory itself. A
	// caller that already knows the repository it means (creation, the main
	// worktree's own registration) still names it, and the name is checked
	// against git: a disagreement is a daemon bug, never an answer, so it
	// fails the registration with nothing written.
	main, err := v.repositoryOfWorktree(ctx, global, normalized, facts.RepoDir)
	if err != nil {
		return wsm.Workspace{}, false, err
	}
	facts.RepoDir = main
	if facts.Branch == "" {
		branch, err := v.deps.Git.CurrentBranch(ctx, normalized)
		if err != nil {
			global.Error(opRegister, "could not resolve the checked-out branch", dlog.Context{"cause": err.Error()})
			return wsm.Workspace{}, false, fmt.Errorf("register %q: current branch: %w", normalized, err)
		}
		facts.Branch = branch
		global.Debug(opRegister, "derived the branch from git", dlog.Context{"branch": branch})
	}
	if facts.ParentBranch == "" {
		parent, err := v.deps.Git.DefaultBranch(ctx, facts.RepoDir)
		if err != nil {
			global.Log(dlog.LevelError, opRegister, noDefaultBranch, dlog.Context{"cause": err.Error()})
			return wsm.Workspace{}, false, fmt.Errorf("register %q: default branch: %w", normalized, err)
		}
		facts.ParentBranch = parent
		global.Debug(opRegister, "derived the parent branch from git", dlog.Context{"parent_branch": parent})
	}
	if facts.DefaultBranch == "" {
		branch, err := v.deps.Git.DefaultBranch(ctx, facts.RepoDir)
		if err != nil {
			global.Log(dlog.LevelError, opRegister, noDefaultBranch, dlog.Context{"cause": err.Error()})
			return wsm.Workspace{}, false, fmt.Errorf("register %q: default branch: %w", normalized, err)
		}
		facts.DefaultBranch = branch
		global.Debug(opRegister, "derived the repository default branch from git", dlog.Context{
			"default_branch": branch,
		})
	}
	if facts.Name == "" {
		facts.Name = filepath.Base(normalized)
		if wsm.IsMainWorktree(normalized, facts.RepoDir) {
			facts.Name = wsm.MainWorkspaceName(filepath.Base(facts.RepoDir))
		}
		global.Debug(opRegister, "derived the display name from the directory", dlog.Context{"name": facts.Name})
	}
	// THE MAIN WORKTREE IS REGISTERED FIRST. A repository is known exactly as
	// long as its main worktree is a registered workspace, and the registry
	// mints a repository only from that registration (wsm.ensureRepo), so a
	// linked worktree's announcement registers the main worktree before
	// itself, as the repository's open lead.
	if !wsm.IsMainWorktree(normalized, facts.RepoDir) {
		if _, err := v.ensureMainWorktree(ctx, global, facts.RepoDir, facts.DefaultBranch); err != nil {
			return wsm.Workspace{}, false, err
		}
	}

	record, created, err := v.deps.DB.RegisterWorkspace(ctx, normalized, facts)
	if refused := temporaryRefusal(global, "", err); refused != nil {
		// THE RPC IS THE CALLER'S TO NAME, as for not_a_worktree above.
		return wsm.Workspace{}, false, refused
	}
	// A NEW CHILD OF A PARENT THAT IS NOT OPEN IS REFUSED (wsm/family.go).
	if refusedByFamily(global, opRegister, err) {
		return wsm.Workspace{}, false, err
	}
	if err != nil {
		global.Error(opRegister, "could not record the workspace", dlog.Context{"cause": err.Error()})
		return wsm.Workspace{}, false, fmt.Errorf("register %q: %w", normalized, err)
	}
	record, err = v.settleRegistered(ctx, global, normalized, record, created, facts)
	if err != nil {
		return wsm.Workspace{}, false, err
	}
	return record, created, nil
}

// settleRegistered is a registered row's whole settling, whichever path
// found it: recorded on the workspace's own sink, re-opened if the
// announcement means to hold it, and admitted. CREATED says the
// registration minted the row. Every failure is recorded here, once.
func (v *verbs) settleRegistered(ctx context.Context, global dlog.Logger, normalized string, record wsm.Workspace, created bool, facts wsm.RegisterFacts) (wsm.Workspace, error) {
	log, err := v.deps.Log.Workspace(normalized)
	if err != nil {
		global.Error(opRegister, "could not resolve the workspace log sink", dlog.Context{
			"workspace": string(record.ID), "cause": err.Error(),
		})
		return wsm.Workspace{}, fmt.Errorf("register %q: resolve log sink: %w", normalized, err)
	}
	if created {
		// A WORKSPACE IS OWNED BY THE DAEMON THAT CREATED IT, from this
		// moment: it is in no predecessor's manifest, so no rollout standing
		// may answer it not_yet_adopted here.
		v.deps.Ownership.Created(record.ID)
		log.Info(opRegister, "registered a new workspace", dlog.Context{
			"workspace": string(record.ID), "branch": record.Branch, "repo": string(record.Repo),
		})
	} else {
		log.Debug(opRegister, "the workspace was already registered", dlog.Context{
			"workspace": string(record.ID),
		})
	}
	// A REGISTERED WORKSPACE IS AN OPEN WORKSPACE. Registration is idempotent
	// by dir, and the row it answers with is the row that is already there --
	// including a row a previous CLOSE marked closed. Handing that row back
	// untouched is how announcing a directory produced a workspace with NO
	// TAB: `closed = true` is the roster's whole tab-membership rule
	// (lisp/roster.el's `zettel-workspace-roster-desired-tabs'), so the editor drew
	// nothing, the minted ref's landing waited on a tab that was never coming,
	// and the workspace could not even be resolved by name to close it again.
	//
	// So the announcement RE-OPENS it. Emacs announces a directory because it
	// means to hold that workspace -- `SPC TAB C-n' onboarding one, and the
	// link-up walk re-announcing the ones it already holds tabs for, which are
	// open by construction -- and the standing rule is that a workspace's
	// panels default to open whenever it comes into the editor's hands.
	//
	// It is the FLAG that is cleared here and nothing else: OpenWorkspace's
	// session bring-up stays OpenWorkspace's, because registration has never
	// spawned anything and the mount is what spawns.
	//
	// A BORN-CLOSED REGISTRATION RE-OPENS NOTHING (facts.Closure): it is the
	// daemon's own guarantee that the main worktree exists, never Emacs
	// meaning to hold it.
	if !created && record.Finished && facts.Finish == nil {
		// A FINISH STILL REMOVING THE WORKTREE IS WAITED FOR (dirGates), so
		// the row is never re-opened over a tree on its way out; one the
		// removal took is restored from its branch when the roster publishes
		// (SettleMissingDirectory).
		v.dirGates.Lock(record.ID)()
		if err := v.deps.DB.Reopen(ctx, record.ID, v.deps.Instance); err != nil {
			// A CLOSED CHILD OF A PARENT THAT IS NOT OPEN STAYS CLOSED
			// (wsm/family.go): the announcement is refused parent_not_open.
			if refusedByFamily(log, opRegister, err) {
				return wsm.Workspace{}, err
			}
			log.Error(opRegister, "could not re-open the announced workspace", dlog.Context{
				"workspace": string(record.ID), "cause": err.Error(),
			})
			return wsm.Workspace{}, fmt.Errorf("register %q: re-open the closed workspace: %w", normalized, err)
		}
		record.Finished = false
		log.Info(opRegister, "the announcement re-opened a closed workspace", dlog.Context{
			"workspace": string(record.ID), "dir": record.Dir,
		})
	}
	if err := v.admit(ctx, log, record, created); err != nil {
		return wsm.Workspace{}, fmt.Errorf("register %q: %w", normalized, err)
	}
	return record, nil
}

// admit makes a registered workspace one this daemon serves: its directory
// bound on every resolver, its awaited correspondence restored, its footer
// primed, its naming published, its serving claimed and its recorded
// conversation revived. EVERY WORKSPACE IS ADMITTED HERE, whatever registered
// its row (a worktree's announcement, a chat thread's creation), so no kind of
// workspace can be served with a step missing. CREATED says the row was
// minted by this registration.
//
// Every failure is recorded here, once; the caller wraps it.
func (v *verbs) admit(ctx context.Context, log dlog.Logger, record wsm.Workspace, created bool) error {
	// THE RESOLVERS ARE BOUND HERE. The footer, the topbar and the hold tray
	// each write their records to the workspace's own log sink and resolve
	// nothing themselves, so a frame for a workspace they were never told the
	// directory of is an invariant violation they report and cannot serve.
	// Registration is the one moment every workspace passes through.
	if err := v.bindResolvers(ctx, log, record); err != nil {
		return err
	}
	// THE FOOTER IS PRIMED HERE, as the topbar's naming is below. The footer
	// topic is PER-WORKSPACE and empty after a daemon restart rebuilds the
	// resolver, unlike the editor-global roster that a reconnecting subscriber
	// always replays; an idle session produces no fresh live edge to publish
	// a first view, so without this prime serveTopic and the adoption
	// Republish have nothing to hand a reconnecting client and the footer
	// stays blank. Registration is the reconnect edge every workspace passes
	// through (Emacs re-announces every workspace it holds), so priming here
	// keeps the topic current. Bind first: Prime writes to the workspace's own
	// log sink, which bindResolvers just resolved.
	if err := v.restoreAwaiting(ctx, log, record); err != nil {
		return err
	}
	v.deps.Footer.Prime(record.ID)
	standings, err := v.readProductionStandings(ctx)
	if err != nil {
		log.Error(opRegister, "could not read the repositories' production standings for the workspace's topbar", dlog.WithCause(dlog.Context{"workspace": string(record.ID)}, err))
		return err
	}
	if err := v.publishNaming(ctx, log, record, standings); err != nil {
		return err
	}
	// THIS DAEMON SERVES IT from here. The claim is what a handover hands
	// over, and what tells a joining successor which workspaces are still the
	// incumbent's; a workspace nobody claimed is transferred by nobody. A
	// closed workspace is served by nobody (MarkFinished releases the claim), so
	// one born closed claims nothing. A workspace handed to the successor
	// never reaches here: registerRow refused it (refuseHandedAway).
	if !record.Finished {
		if err := v.deps.DB.ClaimServing(ctx, record.ID, v.deps.Instance); err != nil {
			log.Error(opRegister, "could not claim the workspace's serving ownership", dlog.Context{
				"workspace": string(record.ID), "instance": string(v.deps.Instance), "cause": err.Error(),
			})
			return fmt.Errorf("claim serving: %w", err)
		}
	}

	return nil
}

// refuseHandedAway refuses the registration of HELD, the row the announced
// directory already is, when this daemon has handed it to its successor. A
// standing that cannot be read fails the registration, recorded at ERROR: a
// registration that went ahead on it could claim back a workspace the
// successor serves.
func (v *verbs) refuseHandedAway(ctx context.Context, log dlog.Logger, held wsm.Workspace) error {
	standing, err := v.deps.Ownership.Standing(ctx, held.ID)
	if err != nil {
		log.Error(opRegister, "could not read whether the workspace was handed to a successor; nothing is registered", dlog.Context{
			"workspace": string(held.ID), "cause": err.Error(),
		})
		return fmt.Errorf("register %q: serving standing: %w", held.Dir, err)
	}
	if standing != StandingTransferringAway {
		return nil
	}
	// THE RPC IS THE CALLER'S TO NAME, as for not_a_worktree.
	return refuse(log, "", ArmTransferringAway,
		fmt.Sprintf("workspace %q has been handed to a successor daemon, where it registers", held.ID), false)
}

// repositoryOfWorktree answers the main worktree of the repository the
// normalized worktree dir belongs to, read off git. CLAIMED is the repository
// the caller believes it is registering into, or "" when it does not say; a
// claim git disagrees with is an invariant violation, recorded at ERROR and
// answered as ErrRepositoryMismatch.
//
// Every failure is recorded here, once, as registerRow's are.
func (v *verbs) repositoryOfWorktree(ctx context.Context, log dlog.Logger, normalized, claimed string) (string, error) {
	main, err := v.deps.Git.MainWorktree(ctx, normalized)
	if err != nil {
		log.Error(opRegister, "could not resolve the repository's main worktree", dlog.Context{"cause": err.Error()})
		return "", fmt.Errorf("register %q: repository main worktree: %w", normalized, err)
	}
	if main, err = normalizeDir(main); err != nil {
		log.Error(opRegister, "git's main worktree cannot be normalized", dlog.Context{"cause": err.Error()})
		return "", fmt.Errorf("register %q: repository main worktree: %w", normalized, err)
	}
	if claimed == "" {
		log.Debug(opRegister, "derived the repository from git", dlog.Context{"repo_dir": main})
		return main, nil
	}
	want, err := normalizeDir(claimed)
	if err != nil {
		log.Error(opRegister, "the repository directory cannot be normalized", dlog.Context{"repo_dir": claimed, "cause": err.Error()})
		return "", fmt.Errorf("register %q: repository %q: %w", normalized, claimed, err)
	}
	if want != main {
		log.Error(opRegister, "the worktree belongs to a different repository than the one it was registered into", dlog.Context{
			"claimed_repo_dir":    want,
			"git_repo_dir":        main,
			"invariant_violation": "a workspace's repository is the repository its worktree belongs to",
		})
		return "", fmt.Errorf("register %q into %q: git says it belongs to %q: %w", normalized, want, main, ErrRepositoryMismatch)
	}
	log.Debug(opRegister, "git confirmed the repository the worktree is registered into", dlog.Context{"repo_dir": main})
	return main, nil
}

// ErrRepositoryMismatch is a registration naming a repository its worktree
// does not belong to (repositoryOfWorktree).
var ErrRepositoryMismatch = errors.New("the worktree does not belong to the named repository")

// ensureMainWorktree registers the repository's main worktree at repoDir as
// its OPEN lead, never closed (owner ruling, 2026-12-05: a repository's lead
// is never backlogged or closed), unless the registry already holds a workspace there
// (open or closed, which is left exactly as it stands). It answers whether it
// registered one, and publishes no roster: its caller does.
//
// It is how a repository is never known without its main worktree's
// workspace: every registration of a linked worktree runs it first, and so
// does the boot for every repository it inherits (EnsureMainWorktrees). The
// lookup and the registration are two steps, and the race between them is
// harmless: registration is idempotent by directory, and a registration of a
// row that appeared meanwhile answers that row untouched.
func (v *verbs) ensureMainWorktree(ctx context.Context, log dlog.Logger, repoDir, defaultBranch string) (bool, error) {
	_, err := v.deps.DB.WorkspaceByDir(ctx, repoDir)
	switch {
	case err == nil:
		log.Debug(opRegister, "the repository's main worktree is already a registered workspace", dlog.Context{"repo_dir": repoDir})
		return false, nil
	case !errors.Is(err, wsm.ErrNotFound):
		log.Error(opRegister, "could not look up the repository's main-worktree workspace", dlog.Context{"repo_dir": repoDir, "cause": err.Error()})
		return false, fmt.Errorf("ensure the main worktree %q: %w", repoDir, err)
	}
	// registerRow recorded any failure itself (at ERROR, or a refusal at
	// INFO), so it is wrapped and not recorded again.
	main, _, err := v.registerRow(ctx, repoDir, wsm.RegisterFacts{
		RepoDir:       repoDir,
		DefaultBranch: defaultBranch,
	})
	if err != nil {
		return true, fmt.Errorf("ensure the main worktree %q: %w", repoDir, err)
	}
	log.Info(opRegister, "registered the repository's main worktree as its open lead", dlog.Context{
		"repo_dir": repoDir, "workspace": string(main.ID),
	})
	return true, nil
}

// EnsureMainWorktrees registers, as its open lead, the main worktree of every
// repository the registry holds without one. It is the boot's half of the
// main-worktree guarantee: a registry written before the guarantee existed
// holds repositories whose main worktree was never registered, and this is
// the one place they are brought under it.
//
// A REPOSITORY WHOSE DIRECTORY IS GONE is passed over: it is no place to
// register anything, and retiring it is the boot's own step. A stat that does
// not say "not exist" is never read as gone.
func (v *verbs) EnsureMainWorktrees(ctx context.Context) error {
	global := v.deps.Log.Global()
	repositories, err := v.deps.DB.ListRepositories(ctx)
	if err != nil {
		global.Error(opRegister, "could not list the repositories to ensure their main worktrees", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("ensure the main worktrees: list the repositories: %w", err)
	}
	ensured := 0
	for _, repo := range repositories {
		if _, err := os.Stat(repo.Dir); err != nil {
			if errors.Is(err, fs.ErrNotExist) {
				global.Debug(opRegister, "the repository's directory is gone; its main worktree is not ensured", dlog.Context{
					"repository": string(repo.ID), "dir": repo.Dir,
				})
				continue
			}
			global.Error(opRegister, "could not stat the repository's directory to ensure its main worktree", dlog.Context{
				"repository": string(repo.ID), "dir": repo.Dir, "cause": err.Error(),
			})
			return fmt.Errorf("ensure the main worktrees: stat %q: %w", repo.Dir, err)
		}
		registered, err := v.ensureMainWorktree(ctx, global, repo.Dir, repo.DefaultBranch)
		if err != nil {
			return fmt.Errorf("ensure the main worktrees: %w", err)
		}
		if registered {
			ensured++
		}
		renamed, err := v.nameMainWorktree(ctx, global, repo)
		if err != nil {
			return fmt.Errorf("ensure the main worktrees: %w", err)
		}
		if renamed {
			ensured++
		}
	}
	// ONE ROSTER for every main worktree the walk registered, and none when it
	// registered nothing.
	if ensured > 0 {
		v.republishRegistry(ctx, global, opRegister)
	}
	global.Debug(opRegister, "every repository's main worktree is a registered workspace", dlog.Context{
		"repositories": len(repositories), "registered": ensured,
	})
	return nil
}

// nameMainWorktree gives REPO's main worktree workspace its rule name
// (wsm.MainWorkspaceName) when it holds another, and answers whether it
// renamed it. It is how a main workspace registered before the rule is brought
// under it. The name is written directly: the rule's name is not one a user
// may supply, so the supplied-name check (SetName) would refuse it. A name
// another workspace already holds is a defect and fails the boot.
func (v *verbs) nameMainWorktree(ctx context.Context, log dlog.Logger, repo wsm.Repository) (bool, error) {
	main, err := v.deps.DB.WorkspaceByDir(ctx, repo.Dir)
	if err != nil {
		log.Error(opRegister, "could not read the repository's main-worktree workspace to name it", dlog.Context{
			"repository": string(repo.ID), "dir": repo.Dir, "cause": err.Error(),
		})
		return false, fmt.Errorf("name the main worktree %q: %w", repo.Dir, err)
	}
	name := wsm.MainWorkspaceName(repo.Name)
	if main.Name == name {
		return false, nil
	}
	fields := dlog.Context{"workspace": string(main.ID), "name": name, "previous": main.Name, "repo_dir": repo.Dir}
	v.names.mu.Lock()
	defer v.names.mu.Unlock()
	held, err := v.holdersLocked(ctx)
	if err != nil {
		log.Error(opRegister, "could not read the names already taken; the main workspace is not renamed", dlog.WithCause(fields, err))
		return false, fmt.Errorf("name the main worktree %q: %w", repo.Dir, err)
	}
	if holder, taken := held[name]; taken && holder.Workspace != main.ID {
		err := fmt.Errorf("the name %q is already held by workspace %s", name, holder.Workspace)
		log.Error(opRegister, "the main workspace's rule name is already taken", dlog.WithCause(fields, err))
		return false, fmt.Errorf("name the main worktree %q: %w", repo.Dir, err)
	}
	if err := v.deps.DB.SetName(ctx, main.ID, name); err != nil {
		log.Error(opRegister, "could not record the main workspace's rule name", dlog.WithCause(fields, err))
		return false, fmt.Errorf("name the main worktree %q: %w", repo.Dir, err)
	}
	log.Info(opRegister, "renamed the repository's main workspace to its rule name", fields)
	v.deps.Feed.SetWorkspaceName(main.ID, name)
	return true, nil
}

// The session terminal registration reads beside a park. `deleted` refuses
// resurrection outright; a park (wsm.Session.Parked) is a stand-down the
// daemon performed ON PURPOSE and a look, a prompt or a keep-alive is what
// revives it, so neither is revived by an announcement.
const terminalDeleted = "deleted"

// reviveRecordedConversation brings a KNOWN workspace's recorded conversation
// back up when Emacs announces it again.
//
// bindResolvers binds one workspace's directory on every resolver that needs
// telling, and its pull request target on the feed (bindPullTarget), before
// anything is drawn for it. A failure is the caller's, never absorbed: a
// resolver that does not know where a workspace is cannot serve its views at
// all.
func (v *verbs) bindResolvers(ctx context.Context, log dlog.Logger, record wsm.Workspace) error {
	id, dir := record.ID, record.Dir
	binds := []struct {
		name string
		bind func(wsm.WorkspaceID, string) error
	}{
		{"footer", v.deps.Footer.SetWorkspaceDir},
		{"topbar", v.deps.Topbar.SetWorkspaceDir},
	}
	for _, b := range binds {
		if err := b.bind(id, dir); err != nil {
			log.Error(opRegister, "a resolver could not be bound to the workspace's directory", dlog.Context{
				"resolver": b.name, "workspace": string(id), "cause": err.Error(),
			})
			return fmt.Errorf("bind the %s resolver to %q: %w", b.name, dir, err)
		}
	}
	if err := v.bindPullTarget(ctx, log, record); err != nil {
		return err
	}
	log.Debug(opRegister, "bound the workspace's directory on every resolver that needs it", dlog.Context{
		"workspace": string(id),
	})
	return nil
}

// bringUpViews binds RECORD's directory on every resolver (bindResolvers) and
// then publishes its topbar naming (publishNaming): the two every workspace
// needs before anything is drawn for it, in the order the naming needs, since
// it writes to the sinks the binding resolves. Both record their own failures,
// so the caller only propagates one.
//
// STANDINGS are every repository's production standings, read once by the
// caller for its whole pass.
func (v *verbs) bringUpViews(ctx context.Context, log dlog.Logger, record wsm.Workspace, standings productionStandings) error {
	if err := v.bindResolvers(ctx, log, record); err != nil {
		return err
	}
	if err := v.publishNaming(ctx, log, record, standings); err != nil {
		return fmt.Errorf("publish the naming of %q: %w", record.ID, err)
	}
	return nil
}

// bringUpViewsAlone is bringUpViews for a pass that brings up ONE
// workspace, reading the production standings it names it with. A thread
// names no production checks (publishNaming), so none are read for it.
func (v *verbs) bringUpViewsAlone(ctx context.Context, log dlog.Logger, record wsm.Workspace) error {
	var standings productionStandings
	if !record.IsThread() {
		read, err := v.readProductionStandings(ctx)
		if err != nil {
			log.Error(opRegister, "could not read the repositories' production standings for the workspace's topbar", dlog.WithCause(dlog.Context{"workspace": string(record.ID)}, err))
			return err
		}
		standings = read
	}
	return v.bringUpViews(ctx, log, record, standings)
}

// topbarName is the name the topbar draws for RECORD: a repository's lead and
// its merge queue's lead, and a subsection's or the one-shots space's lead are
// shown under wsm.LeadDisplayName, every other workspace under its own name. The failure is recorded here, at ERROR.
func (v *verbs) topbarName(ctx context.Context, log dlog.Logger, record wsm.Workspace) (string, error) {
	if record.Leads == wsm.LeadsNothing {
		return record.Name, nil
	}
	repos, err := v.deps.DB.ListRepositories(ctx)
	if err != nil {
		log.Error(opRegister, "could not read the repositories for the lead's topbar name", dlog.WithCause(dlog.Context{"workspace": string(record.ID)}, err))
		return "", fmt.Errorf("read the repositories for %q's topbar name: %w", record.ID, err)
	}
	repo, found := wsm.RepositoryWithID(repos, record.Repo)
	if !found {
		log.Error(opRegister, "the lead's repository is not registered, so its topbar name has no repository name", dlog.Context{"workspace": string(record.ID), "repo": string(record.Repo)})
		return "", fmt.Errorf("workspace %q's repository %q is not registered", record.ID, record.Repo)
	}
	return wsm.LeadDisplayName(record, repo.Name), nil
}

// publishNaming installs the topbar's naming and account lines: both are
// DAEMON facts (the registry's name and branch, the repo-under-root account
// rule) and no vendor frame carries either, so nothing else can state them.
// It then restores the workspace's persisted links and summary, which
// outranks the name in the title.
// Until they are installed the topbar is not complete and publishes NO view at
// all, so this is part of registration rather than of a session's bring-up.
//
// EVERY FAILURE IS RECORDED HERE, at ERROR, before it is returned, so its
// callers propagate it and never record it again.
func (v *verbs) publishNaming(ctx context.Context, log dlog.Logger, record wsm.Workspace, standings productionStandings) error {
	configDir, err := v.accountRoot(ctx, record)
	if err != nil {
		log.Error(opRegister, "could not read the workspace's account root for its topbar", dlog.WithCause(dlog.Context{"workspace": string(record.ID)}, err))
		return err
	}
	if err := v.publishAccount(ctx, log, record, configDir); err != nil {
		return err
	}
	v.publishEffortSettings(log, record, configDir)
	// THE REMOTE-CONTROL MODE RIDES THE NAMING, so the strip that the naming
	// completes already draws its chip (topbar remotecontrol.go).
	remote, err := v.deps.DB.RemoteControl(ctx, record.ID)
	if err != nil {
		log.Error(opRegister, "could not read the workspace's remote-control mode for its topbar", dlog.WithCause(dlog.Context{"workspace": string(record.ID)}, err))
		return fmt.Errorf("read the remote-control mode of %q: %w", record.ID, err)
	}
	// THE QUEUE-BYPASS CHIP RIDES THE NAMING TOO, for the same reason.
	bypass, err := v.queueBypassChip(ctx, record)
	if err != nil {
		log.Error(opRegister, "could not read the workspace's queue bypass standing for its topbar", dlog.WithCause(dlog.Context{"workspace": string(record.ID)}, err))
		return err
	}
	// THE PRODUCTION-CHECKS CHIP RIDES THE NAMING TOO, for the same reason. A
	// thread lives in the zettel home, which is no git repository and checks
	// no production, so it draws no chip.
	var production topbar.ProductionChecks
	if !record.IsThread() {
		production, err = v.productionChecksOf(ctx, standings, record.Repo)
		if err != nil {
			log.Error(opRegister, "could not read the workspace's repository's production-check standing for its topbar", dlog.WithCause(dlog.Context{"workspace": string(record.ID)}, err))
			return err
		}
	}
	title, err := v.topbarName(ctx, log, record)
	if err != nil {
		return err
	}
	v.deps.Topbar.SetNaming(record.ID, topbar.Naming{
		Name:             title,
		NamePrefix:       nameprefix.Of(record),
		ConfigDir:        configDir,
		RemoteControl:    remote.On,
		QueueBypass:      bypass,
		ProductionChecks: production,
	})
	// THE LINKS ARE DURABLE, so a restarted daemon's title opens the same
	// links the workspace had.
	links, err := v.deps.DB.WorkspaceLinks(ctx, record.ID)
	if err != nil {
		log.Error(opRegister, "could not read the workspace's links for its title", dlog.WithCause(dlog.Context{"workspace": string(record.ID)}, err))
		return fmt.Errorf("read the links of %q: %w", record.ID, err)
	}
	v.publishLinks(record.ID, links)
	log.Debug(opRegister, "installed the topbar's naming and account lines", dlog.Context{
		"workspace": string(record.ID), "config_dir": configDir,
	})
	if err := v.deps.Summaries.Restore(ctx, record.ID); err != nil {
		return fmt.Errorf("restore the summary of %q: %w", record.ID, err)
	}
	return nil
}

// accountRoot answers the root this workspace's session spends as right now:
// the reader's choice, then the root the session is filed under, then the path
// routing. It is what the topbar's account cell reports and what the session
// line names.
func (v *verbs) accountRoot(ctx context.Context, record wsm.Workspace) (string, error) {
	session, _, err := v.deps.DB.Session(ctx, record.ID)
	if err != nil {
		return "", fmt.Errorf("read the session record of %q: %w", record.ID, err)
	}
	return spawnRootFor(v.deps.Accounts, record.Dir, session), nil
}

// publishAccount installs the topbar's account cell: the root in force, and
// EVERY root the daemon knows as an option beside it, with that one marked.
//
// THE WHOLE ROSTER, ALWAYS. The cell's click is a dropdown of the login
// options (owner ruling, 2026-09-13), so the options are what makes the click
// mean anything — a cell published without them is the empty reveal the ruling
// was about.
func (v *verbs) publishAccount(ctx context.Context, log dlog.Logger, record wsm.Workspace, configDir string) error {
	roster, err := v.deps.Accounts.Roster(ctx)
	if err != nil {
		log.Error(opRegister, "the account roster could not be read", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("read the account roster: %w", err)
	}
	current, known := findAccount(roster, configDir)
	if !known {
		// A root the roster does not hold is still the root this session
		// spends from, so it is READ on its own rather than dropped: the cell
		// must never draw an account the workspace is not actually running as.
		current, err = v.deps.Accounts.Read(ctx, configDir)
		if err != nil {
			log.Error(opRegister, "the account root could not be read", dlog.Context{
				"config_dir": configDir, "cause": err.Error(),
			})
			return fmt.Errorf("read the account root %q: %w", configDir, err)
		}
	}
	options := make([]topbar.AccountOption, 0, len(roster))
	for _, acct := range roster {
		options = append(options, topbar.AccountOption{
			ConfigDir: acct.ConfigDir, Email: acct.Email, Current: acct.ConfigDir == configDir,
		})
	}
	// An EMPTY email is the logged-out arm, which the topbar draws as a
	// warning rather than a blank label: it is an answer, never a gap.
	defaultModel, err := loginDefaultModel(ctx, v.deps.DB, v.deps.Accounts, configDir)
	if err != nil {
		log.Error(opRegister, "the login's default model could not be read", dlog.Context{
			"config_dir": configDir, "cause": err.Error(),
		})
		return err
	}
	v.deps.Topbar.SetAccount(record.ID, topbar.Account{
		Email: current.Email, Options: options, ConfigDir: configDir, DefaultModel: defaultModel,
	})
	// THE SAME ACCOUNT, for the feed's failed-turn markers to name.
	v.deps.Feed.SetAccount(record.ID, current.Email)
	// THE SAME ROOT, for the footer's usage line: the usage is the ACCOUNT'S,
	// so every workspace on one root draws the figures any of them learns.
	v.deps.Footer.SetAccount(record.ID, configDir)
	log.Debug(opRegister, "installed the topbar's account cell", dlog.Context{
		"workspace": string(record.ID), "config_dir": configDir,
		"logged_in": current.LoggedIn, "options": len(options),
	})
	return nil
}

// findAccount picks one root out of the roster.
func findAccount(roster []account.Account, configDir string) (account.Account, bool) {
	for _, acct := range roster {
		if acct.ConfigDir == configDir {
			return acct, true
		}
	}
	return account.Account{}, false
}

// BindViews binds every registered workspace whose directory exists, before
// the boot reconciliation publishes anything for it.
//
// IT WRITES NOTHING, so a joining successor's read-only handle can run it: a
// workspace whose directory is gone is passed over here, and closing its row is
// left to the boot's own missing-directory step (or PublishRegistry, for a
// successor). A stat that does not say "not exist" is never read as gone.
func (v *verbs) BindViews(ctx context.Context) error {
	global := v.deps.Log.Global()
	workspaces, err := v.deps.DB.ListWorkspaces(ctx)
	if err != nil {
		global.Error(opRegister, "could not list the workspaces to bind their views", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("bind the views: list the workspaces: %w", err)
	}
	bound := 0
	for _, ws := range workspaces {
		if _, err := os.Stat(ws.Dir); errors.Is(err, fs.ErrNotExist) {
			global.Debug(opRegister, "the workspace's directory is gone; its views are not bound", dlog.Context{
				"workspace": string(ws.ID), "dir": ws.Dir,
			})
			// ITS ROW IS STILL DRAWN (a finished workspace, its worktree
			// removed), and the row's detail states its summary.
			if err := v.deps.Summaries.Restore(ctx, ws.ID); err != nil {
				return fmt.Errorf("bind the views: restore the summary of %q: %w", ws.ID, err)
			}
			continue
		}
		if err := v.bindResolvers(ctx, global, ws); err != nil {
			return fmt.Errorf("bind the views: %w", err)
		}
		bound++
	}
	global.Debug(opRegister, "bound every registered workspace's views before the boot reconciliation", dlog.Context{
		"workspaces": len(workspaces), "bound": bound,
	})
	return nil
}

// PublishRegistry publishes the roster's durable half once, from what the
// registry holds right now.
//
// It exists because the roster is EDITOR-GLOBAL and is otherwise published
// only as a side effect of a verb: a daemon that has just booted and has been
// asked for nothing yet would leave `WatchWorkspaceRoster` with no value to
// deliver, and the first client would wait for a workspace to change before it
// saw the roster at all — including the EMPTY roster, which is a roster.
//
// ITS WALK HOLDS NO LOCK, AND ITS INSTALL IS EVERY OTHER'S (installRegistry).
// The walk can restore a missing worktree (SettleMissingDirectory, a git
// `worktree add`), and a select made meanwhile used to wait for the restore
// behind the selection lock. The roster it installs is read after the walk,
// so it carries every row the walk settled, and installRegistry never
// installs a read a select overtook.
func (v *verbs) PublishRegistry(ctx context.Context) error {
	log := v.deps.Log.Global()
	arrangement, err := v.deps.DB.ReadArrangement(ctx)
	if err != nil {
		log.Error(opRegister, "could not read the workspaces, repositories and subsections for the opening roster", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("publish the opening roster: read the arrangement: %w", err)
	}
	workspaces := arrangement.Workspaces
	// THE PRODUCTION STANDINGS ARE READ ONCE FOR THE WHOLE WALK: each
	// repository's is the same for every workspace of it.
	standings, err := v.readProductionStandings(ctx)
	if err != nil {
		log.Error(opRegister, "could not read the repositories' production standings for the opening roster", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("publish the opening roster: %w", err)
	}
	// Every workspace the registry already holds is bound too: a daemon that
	// has just restarted did not run Register for the rows it inherited, and
	// an unbound resolver cannot serve their views.
	global := v.deps.Log.Global()
	for i := range workspaces {
		ws := &workspaces[i]
		// A gone directory is settled, and binds nothing (settleGoneDirectory).
		present, err := v.settleGoneDirectory(ctx, *ws)
		if err != nil {
			return fmt.Errorf("publish the opening roster: %w", err)
		}
		if !present {
			continue
		}
		if err := v.bringUpViews(ctx, global, *ws, standings); err != nil {
			return fmt.Errorf("publish the opening roster: %w", err)
		}
	}
	// A SPACE'S LEAD WHOSE DIRECTORY IS GONE IS SETTLED TOO. The leads of the
	// subsections and the one-shots are not among the arrangement's members
	// (wsm.Arrangement.SpaceLeads reads them apart), so the walk above never
	// met them, and a lead whose worktree went stayed open with no directory.
	// Only the settle is theirs here: their views are bound where a lead's
	// are, never by this walk.
	for _, lead := range arrangement.SpaceLeads {
		if _, err := v.settleGoneDirectory(ctx, lead); err != nil {
			return fmt.Errorf("publish the opening roster: %w", err)
		}
	}
	err = v.installRegistry(ctx, log, opRegister, func(reg sidebar.Registry) {
		v.deps.Sidebar.SetRegistry(reg)
		log.Debug(opRegister, "published the opening roster", dlog.Context{
			"workspaces": len(reg.Workspaces), "repositories": len(reg.Repositories), "tasks": len(reg.Tasks),
			"sessions": len(reg.Sessions),
		})
	})
	if err != nil {
		return fmt.Errorf("publish the opening roster: %w", err)
	}
	return nil
}

// settleGoneDirectory settles WS's directory for the roster's publish walk,
// answering whether the directory stands, so its views may be bound.
//
// A WORKSPACE WHOSE WORKTREE IS GONE binds nothing: a merged or nuked
// workspace keeps its registry row (the roster draws it under
// recently_merged) while its directory has been removed, and its log sink
// lives inside that directory. It is an ordinary state, not a reason to
// refuse the whole roster -- and refusing it failed the BOOT of every daemon
// that inherited one, a handover's successor included.
//
// AND AN OPEN ONE IS SETTLED HERE, recreated or closed as
// SettleMissingDirectory rules. The boot reconciliation settles these rows
// (internal/boot/sequence.go closeMissingDirs), but a JOINING SUCCESSOR
// RECONCILES NOTHING -- it takes ownership workspace by workspace and never
// runs that step -- and a running daemon reaches no boot at all, so this
// walk, which publishes the roster, is what keeps either from handing Emacs
// a live row for a directory that is not there. An already-closed row is
// left alone, which is every merged and nuked one.
//
// A WORKSPACE THAT OWES ITS WORKTREE HAS NO DIRECTORY YET, and none is gone:
// its views are bound once the owed-worktree service has made it (the
// session start's binding).
func (v *verbs) settleGoneDirectory(ctx context.Context, ws wsm.Workspace) (bool, error) {
	if ws.WorktreeOwed() {
		return false, nil
	}
	_, statErr := os.Stat(ws.Dir)
	if !errors.Is(statErr, fs.ErrNotExist) {
		return true, nil
	}
	if !ws.Finished {
		restored, err := v.SettleMissingDirectory(ctx, opRegister, ws, statErr)
		if err != nil {
			return false, err
		}
		// A RECREATED WORKSPACE IS PUBLISHED OPEN: the restore bound its
		// views and published its naming. An unrestored one was closed in
		// WSM, which the roster installed after the walk reads.
		if restored {
			return false, nil
		}
	}
	v.deps.Log.Global().Debug(opRegister, "the workspace's directory is gone; its views are not bound", dlog.Context{
		"workspace": string(ws.ID), "dir": ws.Dir,
	})
	return false, nil
}
