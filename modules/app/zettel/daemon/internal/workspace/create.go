package workspace

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"strings"
	"time"

	conversationv1 "zettel/proto/conversation/v1"
	workspacev1 "zettel/proto/workspace/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/gitclient"
	"zettel/daemon/internal/headless"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/lifecycleconfig"
	"zettel/daemon/internal/namingdigest"
	"zettel/daemon/internal/prompts"
	"zettel/daemon/internal/replyquote"
	"zettel/daemon/internal/resolve/feed"
	"zettel/daemon/internal/shimlife"
	"zettel/daemon/internal/wsm"
)

// UngatedPermissionModes are the permission modes that DISABLE the consent
// gate: the agent acts with no permission card reaching any decider at all. A
// creation asking for one of them without the consent flag is REFUSED — the
// gate is the user's, and it is never dropped by inference.
//
// `auto` is deliberately NOT one of them (ruled): it KEEPS a gate, with a
// classifier deciding each ask instead of the user, so it needs no creation
// consent.
//
// The spellings are the vendor's own, in both the camel-case form the CLI uses
// and the snake-case form the mode oneof's arm names spell, because a mode
// reaches the daemon as a bare string.
// DefaultPermissionMode is the mode a session is MINTED under when the
// creation names none (owner ruling 2026-09-14: "the default permission mode
// should be auto for the SDK/shim"). It is the mode the topbar's picker leads
// with, and the vendor's `default` is offered nowhere.
const DefaultPermissionMode = "auto"

var UngatedPermissionModes = map[string]bool{
	"bypassPermissions": true,
	"bypass":            true,
	"dontAsk":           true,
	"dont_ask":          true,
}

// The merge-layout origins, which name the verb that recorded the geometry.
const (
	// OriginCreateStandard is the ordinary creation form.
	OriginCreateStandard = "workspace.create.standard"
	// OriginCreateOneShot is the one-shot creation form.
	OriginCreateOneShot = "workspace.create.one_shot"
)

// Create materializes a new workspace and brings its session up.
//
// The order is the ruled one and is not negotiable:
//
//  1. validate the form, including the ungated-mode consent check;
//     1a. resolve and REQUIRE a one-shot's repository policy — before step 2,
//     because step 2 may SPEND A MODEL CALL. A repository that states no
//     one-shot policy is refused with no naming call made;
//  2. derive the slug (supplied name, else the initial prompt by the naming
//     rule), the branch, the worktree directory and the resolved base ref;
//  3. record the CREATION JOB — merge geometry, configured actions and
//     consent — BEFORE anything is materialized, so a crash leaves
//     evidence of what was being built rather than an unexplained worktree;
//  4. materialize the worktree through git;
//  5. REGISTER only once the worktree exists, under the creation job's own
//     id, marking the job materialized in the same transaction, so no
//     failure afterwards can leave the workspace without its geometry;
//  6. bring the session up — for a fork, recording first the fork it owes, which
//     the bring-up makes through the vendor before the session resumes;
//  7. submit the initial prompt through the QUEUE, with origin
//     WORKSPACE_CREATED, only after the session is up.
//
// reportCreateStage relays one stage to the spec's progress reporter, if it
// set one. A create with no reporter (the synchronous form) emits nothing.
func reportCreateStage(spec CreateSpec, stage CreateStage) {
	if spec.Progress != nil {
		spec.Progress.Stage(stage)
	}
}

func (v *verbs) create(ctx context.Context, spec CreateSpec) (_ wsm.Workspace, err error) {
	// A PANIC IN THE CREATE IS TRAPPED AT EVERY UNDO (trapCreatePanic): each
	// undo below is deferred with a trap after it, so the panic becomes the
	// create's error before the undo reads it, and the undo runs as it does
	// for any failure. RunCreate records it, answers the create failed, and
	// panics again. This first trap covers what panics before any undo.
	defer trapCreatePanic(&err)
	global := v.deps.Log.Global().With(dlog.Context{"repo_dir": spec.RepoDir, "one_shot": spec.OneShot})

	if err := v.validateCreate(global, spec); err != nil {
		return wsm.Workspace{}, err
	}
	global = global.With(dlog.Context{"owner": ids.Optional(spec.Parent), "fork_from": ids.Optional(spec.ForkFrom),
		"requester": ids.Optional(spec.Requester)})

	repoDir, err := normalizeDir(spec.RepoDir)
	if err != nil {
		global.Error(opCreate, "the repository directory cannot be normalized", dlog.Context{"cause": err.Error()})
		return wsm.Workspace{}, fmt.Errorf("create: repository %q: %w", spec.RepoDir, err)
	}

	// A REPOSITORY THAT IS NOT ON DISK IS REFUSED, NOT FAILED. The registry may
	// still hold the row -- a worktree removed underneath it, a scratch
	// repository a run cleaned up -- and the roster already stops offering such
	// a repository, so reaching here means the client's roster was stale. That
	// is a refusal the client renders, on the arm the server already answers a
	// repository ref that matches nothing with.
	//
	// WITHOUT IT the create ran on to `WorktreeDir`, whose stat of
	// "<repo>/.git" failed with a bare filesystem error: an ERROR from the
	// verb and a second `the rpc failed` ERROR from the boundary, for a
	// refusal the contract has an arm for.
	if _, statErr := os.Stat(repoDir); statErr != nil {
		return wsm.Workspace{}, refuse(global, "CreateWorkspace", ArmUnknownRepository,
			fmt.Sprintf("the repository directory %q is not on disk: %v", repoDir, statErr), true)
	}

	// A REPOSITORY THE REGISTRY DOES NOT HOLD IS REFUSED HERE, at the verb, and
	// not only at the rpc boundary. A workspace whose repository is
	// unregistered is an invariant violation (owner ruling, 2026-09-13): it
	// must be impossible, and the write path is where that is decided.
	//
	// The CreateWorkspace endpoint has always resolved its RepositoryRef
	// against the registry and refused a miss on this same arm, but it is not
	// the only way into this verb. The intake, support-workspace and
	// merge-workspace verbs each derive their dir from a spec or a record and
	// never pass through that lookup, so without this check a create naming
	// any directory on disk would mint a brand-new repository row for it.
	// Putting the check on the verb makes the endpoint's lookup a redundancy
	// rather than the only guard.
	//
	// It is a REFUSAL and not a mint because the roster's repository sections
	// are the create targets: a repository nothing has registered is not one
	// the user chose, and registering the directory is what puts it there.
	// A TEMPORARY REPOSITORY IS REFUSED BY NAME, ahead of the registry miss
	// it would otherwise be: the registry refuses every temporary directory
	// (owner ruling, 2026-10-06), so no such repository is registered, and a
	// create naming a scratch folder is told WHY rather than that nothing is
	// registered there. The check is the registry's own.
	if err := v.deps.DB.RefuseTemporary(repoDir); err != nil {
		if refused := temporaryRefusal(global, "CreateWorkspace", err); refused != nil {
			return wsm.Workspace{}, refused
		}
		global.Error(opCreate, "could not judge whether the repository directory is temporary", dlog.Context{"cause": err.Error()})
		return wsm.Workspace{}, fmt.Errorf("create: repository %q: %w", repoDir, err)
	}

	registered, err := v.repositoryRegisteredAt(ctx, repoDir)
	if err != nil {
		global.Error(opCreate, "could not read the repository registry", dlog.Context{"cause": err.Error()})
		return wsm.Workspace{}, fmt.Errorf("create: repository %q: %w", repoDir, err)
	}
	if !registered {
		return wsm.Workspace{}, refuse(global, "CreateWorkspace", ArmUnknownRepository,
			fmt.Sprintf("no repository is registered at %q", repoDir), true)
	}

	// THE DERIVATION IS CHECKED BEFORE ANYTHING IS SPENT: an owner, a fork
	// source or a requester this repository does not hold is refused before
	// the naming call and before git is touched.
	if err := v.checkDerivation(ctx, global, spec, repoDir); err != nil {
		return wsm.Workspace{}, err
	}

	// A TRANSCRIPT IS READ BEFORE ANYTHING IS SPENT TOO: a path that is no
	// transcript is refused before the naming call and before git is
	// touched, and what was read names the fork and records it.
	if spec.ForkTranscript != "" {
		source, err := readForkTranscript(global, spec.ForkTranscript)
		if err != nil {
			return wsm.Workspace{}, err
		}
		spec.transcript = &source
	}

	// THE PLACEMENT IS CHECKED BEFORE ANYTHING IS SPENT TOO: a subsection or a
	// gathered workspace the registry refuses is answered before git is
	// touched (createplacement.go).
	if err := v.checkPlacement(ctx, global, spec, repoDir); err != nil {
		return wsm.Workspace{}, err
	}

	// THE MODEL IS CHECKED BEFORE ANYTHING IS SPENT TOO: a model the creating
	// login does not know is refused before the naming call and before git
	// is touched (creationmodels.go).
	if err := v.checkCreateModel(ctx, global, spec, repoDir); err != nil {
		return wsm.Workspace{}, err
	}

	// A ONE-SHOT RUNS THE REPOSITORY'S OWN POLICY, so the policy is resolved
	// and required HERE — before the id is minted, before the NAMING CALL is
	// made, before the creation job is recorded, before git is touched. A
	// repository that states none is refused with nothing built and nothing
	// minted.
	//
	// THE POLICY CHECK PRECEDES `branchFor` DELIBERATELY. `branchFor` is where
	// an unnamed create spends a headless model call to mint its name, and a
	// create that is going to be refused for a missing policy must not pay for
	// one. TestCreateRefusesAOneShotWithNoPolicyBeforeSpendingANamingCall pins
	// the ordering.
	var policy prompts.Source
	if spec.OneShot {
		policy, err = v.requireOneShotPolicy(global, repoDir)
		if err != nil {
			return wsm.Workspace{}, err
		}
	}

	// THE LIFECYCLE CONFIG IS READ BEFORE ANYTHING IS SPENT as well: an
	// unusable one refuses the create before the naming call, so its creation
	// stage is never half-run (lifecycle.go).
	lifecycle, err := v.readLifecycle(global, repoDir)
	if err != nil {
		return wsm.Workspace{}, err
	}

	// The workspace id is minted HERE, before anything is named: it is the
	// creation job's key, and it is also what an unnamed, promptless create is
	// named after — there is nothing else to derive a name from, and the
	// naming rule never invents free text.
	workspaceID := wsm.NewWorkspaceID()

	branch, release, err := v.branchFor(ctx, global, spec, repoDir, workspaceID)
	if err != nil {
		return wsm.Workspace{}, err
	}
	// THE NAME IS CLAIMED UNTIL THE CREATE IS OVER: registered (the registry
	// holds it from then on) or failed (it is free again). See mergenames.go.
	defer release()
	worktreeDir, err := WorktreeDir(repoDir, branch)
	if err != nil {
		global.Error(opCreate, "could not derive the worktree directory", dlog.Context{
			"branch": branch, "cause": err.Error(),
		})
		return wsm.Workspace{}, fmt.Errorf("create %q: worktree directory: %w", branch, err)
	}

	defaultBranch, err := v.deps.Git.DefaultBranch(ctx, repoDir)
	if err != nil {
		global.Error(opCreate, "could not resolve the repository default branch", dlog.Context{"cause": err.Error()})
		return wsm.Workspace{}, fmt.Errorf("create %q: default branch: %w", branch, err)
	}
	// A CHILD DOES NOT INHERIT ITS PARENT'S PRIORITY: it has the priority the
	// spec gives it, or none. A WORKSPACE IS CUT FROM WHAT IT
	// MERGES INTO -- the tip of the workspace it lands into, or of the primary
	// branch -- unless a source branch names another cut point.
	parent := spec.Parent
	priority := spec.Priority
	baseRef := ""
	if parent != nil {
		// A CHILD IS MADE ONLY UNDER AN OPEN PARENT (wsm/family.go). Asked
		// before the worktree is materialized, so a refused create leaves
		// nothing behind; registration checks again in its own transaction,
		// which is the guarantee.
		if err := v.requireOpenParent(ctx, global, opCreate, *parent); err != nil {
			return wsm.Workspace{}, fmt.Errorf("create %q: %w", branch, err)
		}
	}
	landsInto, err := v.landingWorkspace(ctx, global, spec, repoDir)
	if err != nil {
		return wsm.Workspace{}, fmt.Errorf("create %q: %w", branch, err)
	}
	if landsInto != nil {
		// A WORKSPACE IS NEVER LANDED INTO WHILE IT IS NOT OPEN (wsm/family.go):
		// its branch is where the work goes. The parent was asked above.
		if parent == nil || *parent != landsInto.ID {
			if err := v.requireOpenParent(ctx, global, opCreate, landsInto.ID); err != nil {
				return wsm.Workspace{}, fmt.Errorf("create %q: %w", branch, err)
			}
		}
		if baseRef == "" {
			baseRef = landsInto.Branch
		}
	}
	if baseRef == "" {
		baseRef = defaultBranch
	}
	// A WORKSPACE CUT FROM ORIGIN starts at origin's primary branch, fetched
	// now, and lands onto the local primary branch like any workspace landing
	// there. ONLY THE PRIMARY BRANCH IS FETCHED, into the daemon's private ref
	// for it (gitclient.FetchBranch), and the workspace is cut from that ref:
	// no other fetch in the repository writes it, so none racing this one on
	// any branch can refuse the create. refs/remotes/origin/* is the user's,
	// and is never the cut point.
	if spec.FromOrigin {
		if landsInto != nil {
			panic(fmt.Sprintf("workspace: create %q lands into %q and is cut from origin; only a workspace landing on the primary branch is cut from it", branch, landsInto.ID))
		}
		// A repository with no such remote is refused as that, before any
		// fetch: git's "does not appear to be a git repository" on a fetch
		// says nothing of WHICH of the two it is.
		if _, set, err := v.deps.Git.RemoteURL(ctx, repoDir, originRemote); err != nil {
			return wsm.Workspace{}, err
		} else if !set {
			return wsm.Workspace{}, refuseWith(global, "CreateWorkspace", ArmOriginRemoteMissing,
				fmt.Sprintf("%s has no remote %q to cut the workspace from", repoDir, originRemote), false,
				map[string]any{"repo_dir": repoDir, "remote": originRemote})
		}
		fetched, err := v.deps.Git.FetchBranch(ctx, repoDir, originRemote, defaultBranch)
		if err != nil {
			return wsm.Workspace{}, refuseWith(global, "CreateWorkspace", ArmOriginFetchFailed,
				fmt.Sprintf("origin's primary branch could not be fetched in %s: %s", repoDir, err), false,
				map[string]any{"detail": err.Error(), "repo_dir": repoDir, "remote": originRemote, "branch": defaultBranch,
					"ref": gitclient.PrivateRemoteRef(originRemote, defaultBranch)})
		}
		baseRef = fetched
	}
	// A base ref that does not resolve is REFUSED before anything is recorded
	// or materialized: git would otherwise fail halfway through `worktree add`
	// and leave the creation job standing for a workspace that cannot exist.
	if _, err := v.resolveBase(ctx, global, repoDir, baseRef); err != nil {
		return wsm.Workspace{}, err
	}
	// THE WORKSPACE LANDS ON WHAT IT WOULD HAVE BEEN CUT FROM; A SOURCE BRANCH
	// MOVES ONLY THE CUT. Its tip is read ONCE, here, and the worktree is cut
	// at that commit, so commits the source gains afterwards are not this
	// workspace's: what it lands is fixed now (WorkspaceSourceBranch).
	parentBranch, materializeAt := baseRef, baseRef
	effects := spec.Effects
	if spec.SourceBranch != "" {
		head, err := v.resolveSourceBranch(ctx, global, repoDir, spec.SourceBranch)
		if err != nil {
			return wsm.Workspace{}, err
		}
		baseRef, materializeAt = spec.SourceBranch, head
		if spec.CleanupSourceWorktree {
			dir, err := v.sourceWorktreeToCleanUp(ctx, global, repoDir, spec)
			if err != nil {
				return wsm.Workspace{}, err
			}
			withDir := wsm.LandingEffects{CleanupDir: dir}
			if effects != nil {
				withDir = *effects
				withDir.CleanupDir = dir
			}
			if !withDir.Zero() {
				effects = &withDir
			}
		}
	}

	targetDir, actions := repoDir, spec.DeployHooks
	if landsInto != nil {
		targetDir = landsInto.Dir
	}

	jobOrigin := OriginCreateStandard
	if spec.OneShot {
		jobOrigin = OriginCreateOneShot
	}
	creation := v.creationStageOf(lifecycle, spec, repoDir, targetDir)

	job := wsm.CreationJob{
		// The pre-minted workspace id lets the geometry be recorded BEFORE
		// materialization; registration takes the same id and marks the job
		// materialized in its own transaction (RegisterFacts.CreationJob).
		Workspace: workspaceID,
		Layout: wsm.MergeLayout{
			SourceBranch: branch,
			SourceDir:    worktreeDir,
			TargetDir:    targetDir,
			Origin:       jobOrigin,
		},
		Hooks:                actions,
		BaseRef:              baseRef,
		Materialized:         false,
		OneShot:              spec.OneShot,
		FinishPlacement:      spec.FinishPlacement,
		InitialPrompt:        spec.InitialPrompt,
		ConsentedUngatedMode: spec.ConsentedUngatedMode,
		CreatedAt:            v.now(),
	}
	if err := v.deps.DB.PutCreationJob(ctx, job); err != nil {
		global.Error(opCreate, "could not record the creation job", dlog.Context{"cause": err.Error()})
		return wsm.Workspace{}, fmt.Errorf("create %q: record the creation job: %w", branch, err)
	}
	global.Debug(opCreate, "recorded the creation job before materialization", dlog.Context{
		"branch": branch, "worktree_dir": worktreeDir, "target_dir": targetDir,
		"base_ref": baseRef,
		"parent":   ids.Optional(parent),
	})
	// A CREATE THAT FAILS BEFORE IT REGISTERS LEAVES NO JOB BEHIND: the job
	// names a workspace that will never exist. Once registered, the job is
	// the workspace's and goes only with it (unmaterialize's nuke).
	var made *wsm.Workspace
	defer func() {
		if err != nil && made == nil {
			err = v.dropCreationJob(context.WithoutCancel(ctx), global, err, workspaceID, branch)
		}
	}()
	defer trapCreatePanic(&err)

	reportCreateStage(spec, CreateStageCreatingWorktree)
	// THE WORKTREE STEP IS RECORDED AT BOTH EDGES. It is git, and git runs the
	// repository's hooks: a create once stood here for good behind a hook
	// that never returned, and the log said nothing between the name and the
	// silence (2026-10-23). A start with no end now names the stuck step, and
	// each end's duration is what a bound on the step would be measured from.
	global.Info(opCreate, "materializing the worktree", dlog.Context{
		"branch": branch, "worktree_dir": worktreeDir, "base_ref": materializeAt,
	})
	materializing := v.now()
	worktreeCtx, cancelWorktree := context.WithTimeout(ctx, v.worktreeBound)
	err = v.deps.Git.CreateWorktree(worktreeCtx, repoDir, branch, materializeAt, worktreeDir)
	overran := errors.Is(worktreeCtx.Err(), context.DeadlineExceeded)
	cancelWorktree()
	if err != nil {
		fields := dlog.Context{
			"branch": branch, "worktree_dir": worktreeDir, "cause": err.Error(),
			"duration_ms": v.now().Sub(materializing).Milliseconds(),
		}
		if overran {
			fields["bound_ms"] = v.worktreeBound.Milliseconds()
			global.Error(opCreate, "the worktree step overran its bound; git was stopped and the create fails", fields)
			return wsm.Workspace{}, fmt.Errorf("create %q: materialize %q: git ran past %s: %w", branch, worktreeDir, v.worktreeBound, err)
		}
		global.Error(opCreate, "could not materialize the worktree", fields)
		return wsm.Workspace{}, fmt.Errorf("create %q: materialize %q: %w", branch, worktreeDir, err)
	}
	global.Info(opCreate, "materialized the worktree", dlog.Context{
		"branch": branch, "worktree_dir": worktreeDir,
		"duration_ms": v.now().Sub(materializing).Milliseconds(),
	})

	// A CREATE THAT FAILS FROM HERE ON LEAVES NOTHING BEHIND: no worktree, no
	// branch and, once registered, no registration (unmaterialize). A failed
	// create is reported as failed, so a worktree it left would be a
	// workspace nobody asked for and nothing would ever finish.
	defer func() {
		if err == nil {
			return
		}
		// A PANIC CAN CUT A REGISTRATION AFTER ITS ROW IS WRITTEN (the roster's
		// republish inside Register), before `made` is set: the registry,
		// not `made`, then says whether the workspace was registered, so the
		// undo nukes the row rather than leaving it naming a worktree it
		// destroyed.
		if made == nil && errors.As(err, new(*CreatePanicError)) {
			registered, lookupErr := v.registeredByPanickedCreate(context.WithoutCancel(ctx), global, workspaceID, branch)
			if lookupErr != nil {
				err = errors.Join(err, lookupErr)
				return
			}
			made = registered
		}
		err = v.unmaterialize(context.WithoutCancel(ctx), global, err, repoDir, worktreeDir, branch, made)
	}()
	defer trapCreatePanic(&err)

	// THE WORKTREE EXISTS; everything from here to the terminal outcome —
	// registration, a fork's record, the session bring-up and the
	// initial prompt's submission (steps 5-7) — is the session stage. Reported
	// before registration so a watching client stops showing the worktree line
	// the moment git is done.
	reportCreateStage(spec, CreateStageStartingSession)
	record, err := v.Register(ctx, worktreeDir, wsm.RegisterFacts{
		Name:          branch,
		Branch:        branch,
		ParentBranch:  parentBranch,
		Parent:        (*wsm.WorkspaceID)(parent),
		RepoDir:       repoDir,
		DefaultBranch: defaultBranch,
		Effects:       effects,
		OneShot:       spec.OneShot,
		LandsInto:     landsIntoID(landsInto),
		ContextFrom:   (*wsm.WorkspaceID)(spec.ForkFrom),
		RequestedBy:   (*wsm.WorkspaceID)(spec.Requester),
		// The priority rides the insert, because it decides the place the
		// workspace lands on.
		Priority: priority,
		// THE ROW TAKES THE JOB'S ID and marks the job materialized in its
		// own transaction, so no failure after this line -- an error, a
		// panic, the daemon killed -- can leave the workspace registered
		// without its merge geometry (2026-11-03: a panic in the roster's
		// republish cut a create between its registration and a separate
		// re-keying write, and the workspace could never be landed).
		CreationJob: workspaceID,
		// BORN BACKLOGGED, BORN AN INTAKE, BORN PLACED: the insert's own
		// transaction writes all three, so no roster publication between the
		// registration and this create's return ever draws the row visible,
		// unmarked or unsectioned.
		Backlogged: spec.Backlogged || spec.Intake, Intake: spec.Intake, IntakeCard: spec.IntakeCard, Request: spec.Request, Placement: spec.registerPlacement(),
		Originator: spec.originator.String(),
	})
	if err != nil {
		if refusal, ok := placementRefusal(global, err); ok {
			return wsm.Workspace{}, refusal
		}
		return wsm.Workspace{}, fmt.Errorf("create %q: register: %w", branch, err)
	}
	made = &record
	if record.ID != workspaceID {
		panic(fmt.Sprintf("workspace: create %q registered as %s, not the creation job's id %s", branch, record.ID, workspaceID))
	}

	log, err := v.deps.Log.Workspace(record.Dir)
	if err != nil {
		global.Error(opCreate, "could not resolve the workspace log sink", dlog.Context{"cause": err.Error()})
		return wsm.Workspace{}, fmt.Errorf("create %q: resolve log sink: %w", branch, err)
	}
	log = log.With(dlog.Context{"workspace": string(record.ID), "originator": spec.originator.String()})

	// WHO CREATED IT, AND FOR WHICH SLACK MESSAGE, are recorded before any
	// hook runs: every later stage's hooks read them (lifecycle.go).
	if err := v.recordOrigin(ctx, log, record, spec); err != nil {
		return wsm.Workspace{}, err
	}
	// THE CREATION STAGE'S SCRIPTS RUN NOW, before any session comes up, so
	// a failed one undoes a create that started nothing.
	if err := v.runCreationScripts(ctx, log, record, spec, creation); err != nil {
		return wsm.Workspace{}, err
	}

	// The spawn facts the fleet reads at bring-up. The model and permission
	// mode are recorded HERE, before any session exists, because
	// StartSession(fresh) carries them and nothing else knows what the user
	// asked for.
	//
	// THE HOST IDENTITY IS MINTED WITH THE ROW, not later at bring-up. This is
	// where the session record is CREATED, and the host view is composed from
	// the record the instant it exists — so a row filed without an identity
	// withholds the view and, if the bring-up below never succeeds, keeps
	// withholding it for the life of the workspace. Bring-up rotates the
	// identity when it starts a fresh conversation, exactly as it does for any
	// other record; what it must never have to do is invent the first one.
	session := wsm.Session{
		Workspace:      record.ID,
		HostSessionID:  wsm.NewHostSessionID(),
		ConfigDir:      v.deps.Accounts.ConfigDirFor(record.Dir),
		Model:          spec.Model,
		PermissionMode: mintedPermissionMode(spec.PermissionMode),
		StartedAt:      v.now(),
	}
	if spec.ForkFrom != nil {
		// A FORK IS REFUSED HERE, before anything else is written for it, when
		// its parent holds no conversation.
		if _, err := v.forkableParentSession(ctx, log, *spec.ForkFrom, spec.Requester, spec.forkRefusalArm()); err != nil {
			return wsm.Workspace{}, err
		}
	}
	if err := v.deps.DB.PutSession(ctx, session); err != nil {
		log.Error(opCreate, "could not record the spawn facts", dlog.Context{"cause": err.Error()})
		return wsm.Workspace{}, fmt.Errorf("create %q: record the spawn facts: %w", branch, err)
	}
	if fork, owed := spec.pendingFork(record.ID); owed {
		// THE FORK IS OWED, NOT MADE: the bring-up makes it through the
		// vendor, while the parent starts no turn, and resumes it (forking.go).
		if err := v.deps.DB.PutPendingFork(ctx, fork); err != nil {
			log.Error(opCreate, "could not record the fork the workspace owes", dlog.Context{
				"parent": string(fork.Parent), "parent_vendor_session_id": fork.ParentVendorSessionID,
				"parent_dir": fork.Transcript.Dir, "parent_account_root": fork.Transcript.AccountRoot, "cause": err.Error(),
			})
			return wsm.Workspace{}, fmt.Errorf("create %q: record the fork: %w", branch, err)
		}
	}

	// A MERGE WORKSPACE'S SESSION COMES UP ONLY WHEN A TURN FIRST NEEDS IT
	// (its pick at the head of the queue, or a repair): the bring-up is what
	// makes the fork it owes, so its context is its maker's as it stands when
	// the merge has started, never as it stood when the merge was asked for.
	// A merge that needs no turn never forks at all.
	//
	// A WORKSPACE CREATED WITH NO INITIAL PROMPT STARTS NO SHIM (owner ruling,
	// 2026-10-28): its first prompt brings it up. A fork starts at once, its
	// fork made while the parent's context is the one it was asked of, and an
	// initial prompt needs its session.
	switch {
	case spec.forks() || strings.TrimSpace(spec.InitialPrompt) != "":
		cause := shimlife.StartCreate
		if spec.forks() {
			cause = shimlife.StartFork
		}
		if err := v.deps.Sessions.Start(shimlife.WithStart(ctx, cause), record.ID); err != nil {
			log.Error(opCreate, "the session did not come up", dlog.Context{"cause": err.Error()})
			return wsm.Workspace{}, fmt.Errorf("create %q: start the session: %w", branch, err)
		}
	default:
		log.Info(opCreate, "created a workspace with no initial prompt; its first prompt starts its session", nil)
	}

	if err := v.submitInitialPrompt(ctx, log, record, spec, policy, creation); err != nil {
		return wsm.Workspace{}, err
	}

	log.Info(opCreate, "created the workspace", dlog.Context{
		"branch": branch, "dir": record.Dir, "one_shot": spec.OneShot,
	})
	v.republishRegistry(ctx, log, opCreate)
	v.deps.Derived.ReportCreated(record)
	return record, nil
}

// unmaterialize undoes a create that failed with CAUSE after its worktree was
// made: a REGISTERED workspace is nuked (its session killed, its worktree and
// branch destroyed, its record forgotten), and one that never registered has
// its worktree and branch destroyed. It answers CAUSE when the undo succeeded,
// and CAUSE joined with the undo's failure when it did not.
func (v *verbs) unmaterialize(ctx context.Context, log dlog.Logger, cause error, repoDir, worktreeDir, branch string, registered *wsm.Workspace) error {
	fields := dlog.Context{
		"branch": branch, "worktree_dir": worktreeDir, "registered": registered != nil, "cause": cause.Error(),
	}
	var undo error
	if registered != nil {
		fields["workspace"] = string(registered.ID)
		undo = v.undoCreation(ctx, log, *registered)
	} else {
		undo = v.deps.Git.Nuke(ctx, repoDir, worktreeDir, branch)
	}
	if undo != nil {
		fields["undo_cause"] = undo.Error()
		log.Error(opCreate, "the failed create could not be undone; its worktree or branch remains", fields)
		return errors.Join(cause, fmt.Errorf("create %q: undo the failed create: %w", branch, undo))
	}
	log.Info(opCreate, "undid the failed create: its worktree, branch and registration are gone", fields)
	return cause
}

// registeredByPanickedCreate answers the workspace a create that PANICKED
// after materializing its worktree registered under ID, read from the
// registry; nil when the panic came before the row was written. A read that
// fails is recorded and answered, and the caller undoes nothing, since it
// cannot tell what was built.
func (v *verbs) registeredByPanickedCreate(ctx context.Context, log dlog.Logger, id wsm.WorkspaceID, branch string) (*wsm.Workspace, error) {
	record, err := v.deps.DB.Workspace(ctx, id)
	if errors.Is(err, wsm.ErrNotFound) {
		return nil, nil
	}
	if err != nil {
		log.Error(opCreate, "could not read whether the panicked create registered its workspace; nothing it built is undone", dlog.Context{
			"workspace": string(id), "branch": branch, "cause": err.Error(),
		})
		return nil, fmt.Errorf("create %q: read the panicked create's registration: %w", branch, err)
	}
	log.Info(opCreate, "the panicked create had registered its workspace; the undo nukes it", dlog.Context{
		"workspace": string(id), "branch": branch,
	})
	return &record, nil
}

// dropCreationJob removes the creation job of a create that failed with CAUSE
// before registering a workspace under ID. It answers CAUSE when the job is
// gone, and CAUSE joined with the delete's failure when it is not.
func (v *verbs) dropCreationJob(ctx context.Context, log dlog.Logger, cause error, id wsm.WorkspaceID, branch string) error {
	fields := dlog.Context{"workspace": string(id), "branch": branch, "cause": cause.Error()}
	if err := v.deps.DB.DeleteCreationJob(ctx, id); err != nil {
		fields["undo_cause"] = err.Error()
		log.Error(opCreate, "the failed create's creation job could not be removed; it names a workspace that never registered", fields)
		return errors.Join(cause, fmt.Errorf("create %q: remove the creation job: %w", branch, err))
	}
	log.Debug(opCreate, "removed the failed create's creation job", fields)
	return cause
}

// mintedPermissionMode is the mode the new session's row carries: what the
// creation asked for, or DefaultPermissionMode when it asked for nothing. The
// row is written rather than left empty so the stored fact and the mode the
// session actually runs under are the same string, and the topbar reads the
// mode in force off that row without inferring anything.
func mintedPermissionMode(requested string) string {
	if requested == "" {
		return DefaultPermissionMode
	}
	return requested
}

// validateCreate refuses the forms that cannot be built, before anything is
// minted or written.
func (v *verbs) validateCreate(log dlog.Logger, spec CreateSpec) error {
	// EVERY CREATOR STATES WHO IT IS (lifecycleconfig.Originator): the zero
	// value is no kind, so a spec that left it unset is its builder's defect.
	if spec.originator == 0 {
		log.Error(opCreate, "a create spec names no originator", nil)
		return errors.New("create: the spec names no originator; every creator states whether it is the emoji-ack system or the user or a workspace")
	}
	if spec.originator == lifecycleconfig.OriginatorEmojiAck && spec.SlackThread == "" {
		log.Error(opCreate, "an emoji-ack create names no Slack message", nil)
		return errors.New("create: an emoji-ack create names the Slack message it was dispatched for")
	}
	// A SUBSCRIPTION AT CREATION IS TO THE THREAD THE WORKSPACE IS CREATED
	// FOR, so a spec subscribing to none is its builder's defect.
	if spec.SlackSubscribe != "" && (spec.SlackThread == "" || !spec.SlackSubscribe.Valid()) {
		log.Error(opCreate, "a create spec subscribes to a Slack thread it names no thread or no mode for", dlog.Context{"mode": string(spec.SlackSubscribe), "thread_url": spec.SlackThread})
		return fmt.Errorf("create: a subscription at creation names the Slack thread and a mode, not %q in mode %q", spec.SlackThread, spec.SlackSubscribe)
	}
	// A SOURCE BRANCH'S WORKTREE IS CLEANED UP ONLY FOR A ONE-SHOT CUT FROM
	// ONE, and only a one-shot carries landing effects: the rpc carries both
	// inside the one-shot arm, so a spec breaking either is its builder's
	// defect.
	if spec.CleanupSourceWorktree && (spec.SourceBranch == "" || !spec.OneShot) {
		log.Error(opCreate, "a create spec cleans up a source worktree it names no source branch or no one-shot for", dlog.Context{"source_branch": spec.SourceBranch, "one_shot": spec.OneShot})
		return fmt.Errorf("create: only a one-shot cut from a source branch cleans up that branch's worktree (source %q, one-shot %v)", spec.SourceBranch, spec.OneShot)
	}
	if (spec.Effects != nil || spec.CleanupSourceWorktree) && !spec.OneShot {
		log.Error(opCreate, "a create spec carries landing effects outside a one-shot", nil)
		return errors.New("create: only a one-shot carries landing effects")
	}
	if spec.Effects != nil && spec.Effects.CleanupDir != "" {
		log.Error(opCreate, "a create spec supplies the cleanup directory the create resolves itself", dlog.Context{"cleanup_dir": spec.Effects.CleanupDir})
		return fmt.Errorf("create: the cleanup directory is resolved from the source branch, never supplied (%q)", spec.Effects.CleanupDir)
	}
	// A SUBAGENT FORK FORKS ITS SPAWNING WORKSPACE'S SESSION, which the
	// server resolved: a spec naming a subagent with no spawner is its
	// builder's defect.
	if spec.ForkSubagent != "" && spec.ForkFrom == nil {
		log.Error(opCreate, "a create spec forks a subagent with no spawning workspace", dlog.Context{"agent_id": spec.ForkSubagent})
		return fmt.Errorf("create: the subagent fork of %q names no spawning workspace", spec.ForkSubagent)
	}
	// A CREATE FORKS ONE CONVERSATION: the rpc's context origin is one arm,
	// so a spec naming both a workspace and a transcript is its builder's
	// defect.
	if spec.ForkTranscript != "" && (spec.ForkFrom != nil || spec.ForkSubagent != "") {
		log.Error(opCreate, "a create spec forks both a transcript and a workspace", dlog.Context{
			"fork_transcript": spec.ForkTranscript, "fork_from": ids.Optional(spec.ForkFrom), "agent_id": spec.ForkSubagent,
		})
		return fmt.Errorf("create: the fork of the transcript %q also names a workspace or a subagent to fork", spec.ForkTranscript)
	}
	// THE SUBAGENT FORK WAITS ON THE SHIM: the vendor forks a session by its
	// id, and whether it can fork a subagent's side transcript is unverified
	// (docs/protobuf-design/2026-11-26-children-replace-async-merges.vetting.md,
	// item 1). Until the shim forks one, the create fails here rather than
	// fork the spawner's own conversation in its place.
	if spec.ForkSubagent != "" {
		err := fmt.Errorf("create: forking the subagent %q's own conversation is not built yet: the shim forks only whole sessions", spec.ForkSubagent)
		log.Error(opCreate, "a subagent fork was asked for, which the shim cannot make yet", dlog.WithCause(dlog.Context{"agent_id": spec.ForkSubagent}, err))
		return err
	}
	// AN INTAKE WORKSPACE IS ONLY EVER ASKED FOR BY CreateIntake, so a spec that
	// contradicts itself is a defect in that caller: it is a named, prompted
	// peer with a fresh context, and nothing lands from it.
	if (spec.Intake && (strings.TrimSpace(spec.Name) == "" || strings.TrimSpace(spec.InitialPrompt) == "" || spec.Parent != nil ||
		spec.ForkFrom != nil || spec.ForkTranscript != "" || spec.OneShot)) || (spec.IntakeCard != nil && !spec.Intake) {
		log.Error(opCreate, "an intake workspace's create spec contradicts itself", dlog.Context{
			"name": spec.Name, "has_prompt": strings.TrimSpace(spec.InitialPrompt) != "", "parent": ids.Optional(spec.Parent),
			"fork_from": ids.Optional(spec.ForkFrom), "fork_transcript": spec.ForkTranscript, "one_shot": spec.OneShot,
			"intake": spec.Intake, "intake_card": spec.IntakeCard != nil,
		})
		return fmt.Errorf("create: an intake workspace %q is a named, prompted peer with a fresh context, never a one-shot or a fork, and only an intake workspace records an intake card", spec.Name)
	}
	// ONLY A ONE-SHOT NAMES A CONTEXT WORKSPACE: the rpc carries it inside the
	// one-shot arm, so a spec with one on any other form is a defect in its
	// caller, not a request to refuse.
	if spec.ContextWorkspace != nil && !spec.OneShot {
		log.Error(opCreate, "a create spec names a context workspace outside a one-shot", dlog.Context{
			"context_workspace": string(*spec.ContextWorkspace),
		})
		return fmt.Errorf("create: only a one-shot names a context workspace, and this create is not one (context %s)", *spec.ContextWorkspace)
	}
	// A CONTEXT SELECTION IS THE CONTEXT WORKSPACE'S: the server reads it from
	// the workspace it names, so one without that workspace is a defect too.
	if spec.ContextSelection != nil && spec.ContextWorkspace == nil {
		log.Error(opCreate, "a create spec carries a context selection without a context workspace", dlog.Context{
			"kind": string(spec.ContextSelection.Kind), "row": spec.ContextSelection.Row,
		})
		return fmt.Errorf("create: a context selection belongs to a context workspace, and this create names none (row %s)", spec.ContextSelection.Row)
	}
	// AN IMAGE RIDES A PROMPT'S WORDS: the server refuses a creation prompt
	// of images alone, so a spec carrying images without words is a defect
	// in its caller, and the images would otherwise be dropped unsent.
	if len(spec.InitialImages) > 0 && strings.TrimSpace(spec.InitialPrompt) == "" {
		log.Error(opCreate, "a create spec carries images without a prompt", dlog.Context{
			"images": len(spec.InitialImages),
		})
		return fmt.Errorf("create: %d image(s) ride no initial prompt", len(spec.InitialImages))
	}
	if err := validatePlacement(log, spec); err != nil {
		return err
	}
	if spec.OneShot && strings.TrimSpace(spec.InitialPrompt) == "" {
		log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: spec.OneShot && strings.TrimSpace(spec.InitialPrompt) == \"\"", dlog.Context{"function": "workspace", "condition": "spec.OneShot && strings.TrimSpace(spec.InitialPrompt) == \"\""})
		return refuse(log, "CreateWorkspace", ArmNoSlug,
			"a one-shot creation must carry the prompt it runs", false)
	}
	if UngatedPermissionModes[spec.PermissionMode] && spec.ConsentedUngatedMode != spec.PermissionMode {
		log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: UngatedPermissionModes[spec.PermissionMode] && spec.ConsentedUngatedMode != spec.PermissionMode", dlog.Context{"function": "workspace", "condition": "UngatedPermissionModes[spec.PermissionMode] && spec.ConsentedUngatedMode != spec.PermissionMode"})
		return refuse(log, "CreateWorkspace", ArmUngatedWithoutConsent,
			fmt.Sprintf("permission mode %q disables the consent gate and no consent was recorded", spec.PermissionMode), false)
	}
	return nil
}

// branchFor derives the workspace's branch, which is also its name and its
// worktree directory component: the supplied name when there is one, else the
// name the MODEL mints for the initial prompt.
//
// A supplied name that already carries a prefix component is taken as it
// stands; the prefix is applied only to a name this daemon derived. A name the
// daemon derived is also DISAMBIGUATED against existing branches and
// workspaces, which a supplied name is not — the user typed that one and is
// owed git's own refusal if it is taken.
func (v *verbs) branchFor(ctx context.Context, log dlog.Logger, spec CreateSpec, repoDir string, minted wsm.WorkspaceID) (string, func(), error) {
	// A STANDING WORKSPACE IS THE DAEMON'S OWN, named its role's name
	// (IsStandingName), which the naming rule refuses every other create: so
	// it skips that rule, and is still refused, typed, when a workspace or a
	// branch already holds its name.
	if spec.standing {
		if !standingNames[spec.Name] {
			panic(fmt.Sprintf("workspace: standing create %q is no standing workspace's name", spec.Name))
		}
		return v.claimSupplied(ctx, log, repoDir, spec.Name)
	}
	if supplied := strings.TrimSpace(spec.Name); supplied != "" {
		log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: supplied := strings.TrimSpace(spec.Name); supplied != \"\"", dlog.Context{"function": "workspace", "condition": "supplied := strings.TrimSpace(spec.Name); supplied != \"\""})
		// A SUPPLIED NAME IS CHECKED BEFORE IT IS CLAIMED. It becomes the
		// branch, the worktree directory and the tab label as it stands, so a
		// name that breaks the naming rule is refused here, naming the part
		// that broke it, rather than handed to `git` to fail on.
		if err := refuseSuppliedName(log, "CreateWorkspace", supplied); err != nil {
			return "", nil, err
		}
		// A FORK IS DECIDED BEFORE ITS NAME IS CLAIMED, as the naming call's
		// path decides it below: a parent with nothing to fork is refused, and
		// a requester forking itself in its first turn holds the create, before
		// anything is built.
		if spec.ForkFrom != nil {
			if _, err := v.forkableParentSession(ctx, log, *spec.ForkFrom, spec.Requester, spec.forkRefusalArm()); err != nil {
				return "", nil, err
			}
		}
		return v.claimSupplied(ctx, log, repoDir, supplied)
	}
	// A FORK IS NAMED FROM ITS PROMPT PLUS THE CONVERSATION IT CONTINUES (owner
	// ruling, 2026-09-27), through the same naming call, so a fork whose prompt
	// is blank still gets a name that says what it carries on with.
	conversation, err := v.forkNamingConversation(ctx, log, spec)
	if err != nil {
		return "", nil, err
	}
	// An initial prompt is OPTIONAL on the standard form: an unset one is an
	// empty workspace, which is a legal create. With no prompt and no
	// conversation there is nothing to name the workspace AFTER, and the
	// naming call is not asked to invent one, so the branch is named after the
	// workspace's own minted id.
	if strings.TrimSpace(spec.InitialPrompt) == "" && conversation == "" {
		branch := Name(Prefix(), UnnamedSlugPrefix+string(minted))
		log.Debug(opCreate, "named the branch after the minted workspace id", dlog.Context{"branch": branch})
		return branch, func() {}, nil
	}
	// A NAMING CALL IS ABOUT TO RUN — the slow, model-backed step. Reported
	// before it starts so a watching client shows "deriving name" while it
	// waits, not after. Reached only on this branch: a supplied name, or a
	// create with neither a prompt nor a conversation, never derives one, so
	// neither reports the stage.
	reportCreateStage(spec, CreateStageDerivingName)
	slug, err := v.mintName(ctx, log, repoDir, spec.InitialPrompt, conversation)
	if err != nil {
		var failure *namingFailure
		if errors.As(err, &failure) {
			// THE REFUSAL AND THE ERROR RECORD ARE ONE. mintName already wrote
			// the ERROR line; this states the same failure as the contract's
			// own arm, with the fields a client renders.
			return "", nil, refuseWith(log, "CreateWorkspace", ArmNamingFailed,
				fmt.Sprintf("no name was supplied and the naming call could not mint one: %s", failure.Detail), false,
				map[string]any{
					"model":    headless.ModelHaiku,
					"cause":    failure.Cause,
					"attempts": failure.Attempts,
					"answer":   failure.Answer,
				})
		}
		return "", nil, err
	}
	branch, release, err := v.freeName(ctx, log, repoDir, Name(Prefix(), slug))
	if err != nil {
		log.Error(opCreate, "could not find a free name for the minted workspace name", dlog.Context{
			"slug": slug, "cause": err.Error(),
		})
		return "", nil, fmt.Errorf("create: name %q: %w", slug, err)
	}
	log.Debug(opCreate, "the model named the workspace", dlog.Context{
		"branch": branch, "fork": spec.ForkFrom != nil,
	})
	return branch, release, nil
}

// claimSupplied resolves a SUPPLIED name to its branch and claims it. A name
// another allocation claims is refused (ArmNameReserved), a name an unlanded
// workspace holds as ArmNameHeld, and one whose branch already exists with no
// such workspace holding it as ArmNameBranchExists. A supplied name is
// otherwise not disambiguated: the user typed it.
func (v *verbs) claimSupplied(ctx context.Context, log dlog.Logger, repoDir, name string) (string, func(), error) {
	branch := suppliedBranch(strings.TrimSpace(name))
	v.names.mu.Lock()
	defer v.names.mu.Unlock()
	if v.names.claimed[branch] {
		return "", nil, refuseWith(log, "CreateWorkspace", ArmNameReserved,
			fmt.Sprintf("the name %q is being claimed by another create", branch), false, map[string]any{"branch": branch})
	}
	// A NAME AN UNLANDED WORKSPACE HOLDS IS REFUSED HERE, under the lock that
	// claims names, so "is it already there" and "take it" are one step: two
	// creates of one name can never both pass it. A landed workspace's name
	// is free again once its branch is deleted (landedbranch.Retire), and a
	// branch that outlived its landing, or one cut by hand, is refused here
	// too, typed, rather than by `git worktree add -b` (2026-11-03,
	// `ramdisk-leak-investigation`).
	landed, err := v.refuseHeldLocked(ctx, log, branch)
	if err != nil {
		return "", nil, err
	}
	if err := v.refuseBranchExistsLocked(ctx, log, repoDir, branch, landed); err != nil {
		return "", nil, err
	}
	return branch, v.claimLocked(branch), nil
}

// opReleaseName is releaseMergedHolder's operation.
const opReleaseName = "daemon.workspace.release_merged_name"

// releaseMergedHolder retires RECORD, a CLOSED workspace that holds BRANCH,
// a supplied name's branch, as its name or its branch without ever having
// landed, when everything it holds is already inside its parent branch
// (parentHoldsAll) and no open workspace was cut from it (owner ruling,
// 2026-11-17). Such a workspace holds nothing a landing would keep, yet
// held its name forever (the merge queue lead's name, after the deploy checks
// started over). It is retired as a landed merge leaves its workspace
// (retireTree), answering true, so the name is free; any other holder is
// left as it is, answering false, and keeps the name. The caller holds
// v.names.mu.
func (v *verbs) releaseMergedHolder(ctx context.Context, log dlog.Logger, branch string, record wsm.Workspace) (bool, error) {
	fields := dlog.Context{"branch": branch, "workspace": string(record.ID), "dir": record.Dir, "parent_branch": record.ParentBranch}
	if _, err := os.Stat(record.Dir); errors.Is(err, fs.ErrNotExist) {
		log.Debug(opReleaseName, "the closed holder of the supplied name has no worktree to judge; it keeps the name", fields)
		return false, nil
	} else if err != nil {
		log.Error(opReleaseName, "could not read the closed holder's worktree; it keeps the name", dlog.WithCause(fields, err))
		return false, fmt.Errorf("create %q: stat %s: %w", branch, record.Dir, err)
	}
	kept, failed, err := v.parentHoldsAll(ctx, record)
	if err != nil {
		log.With(dlog.WithCause(fields, err)).Error(opReleaseName, "could not judge whether the closed holder of the supplied name holds only merged work: {failed}; it keeps the name", dlog.Context{"failed": failed})
		return false, fmt.Errorf("create %q: judge the closed holder %s: %s: %w", branch, record.ID, failed, err)
	}
	if kept != "" {
		fields["kept"] = kept
		log.Debug(opReleaseName, "the closed holder of the supplied name holds work its parent branch lacks; it keeps the name", fields)
		return false, nil
	}
	child, err := v.parentOfOpen(ctx, record)
	if err != nil {
		log.Error(opReleaseName, "could not read whether an open workspace was cut from the closed holder; it keeps the name", dlog.WithCause(fields, err))
		return false, fmt.Errorf("create %q: %w", branch, err)
	}
	if child != "" {
		fields["child"] = string(child)
		log.Debug(opReleaseName, "an open workspace was cut from the closed holder of the supplied name; it keeps the name", fields)
		return false, nil
	}
	repoDir, err := v.repoDirOf(ctx, record)
	if err != nil {
		log.Error(opReleaseName, "could not resolve the closed holder's repository; it keeps the name", dlog.WithCause(fields, err))
		return false, fmt.Errorf("create %q: %w", branch, err)
	}
	if err := v.retireTree(ctx, log, opReleaseName, record, repoDir, v.now(), fields); err != nil {
		return false, fmt.Errorf("create %q: %w", branch, err)
	}
	log.Info(opReleaseName, "retired the closed workspace holding the supplied name: everything it held was already merged", fields)
	return true, nil
}

// refuseHeldLocked refuses BRANCH, a supplied name's branch, when a registered
// workspace that has not landed holds it as its name or its branch
// (ArmNameHeld, naming that workspace and whether it is open). A closed
// holder holding only merged work is retired instead, freeing the name
// (releaseMergedHolder). Otherwise it answers the LANDED workspace that last
// held it, nil when none did, which tells refuseBranchExistsLocked whose an
// existing branch is. The caller holds v.names.mu.
func (v *verbs) refuseHeldLocked(ctx context.Context, log dlog.Logger, branch string) (*wsm.Workspace, error) {
	records, err := v.deps.DB.ListWorkspaces(ctx)
	if err != nil {
		log.Error(opCreate, "could not read the registered workspaces to check the supplied name", dlog.Context{"branch": branch, "cause": err.Error()})
		return nil, fmt.Errorf("create %q: list the registered workspaces: %w", branch, err)
	}
	var landed *wsm.Workspace
	for _, record := range records {
		if name, named := record.OwnName(); (!named || name != branch) && record.Branch != branch {
			continue
		}
		if record.MergedAt != nil {
			if landed == nil || record.MergedAt.After(*landed.MergedAt) {
				landed = &record
			}
			continue
		}
		if record.Finished && !record.Current {
			released, err := v.releaseMergedHolder(ctx, log, branch, record)
			if err != nil {
				return nil, err
			}
			if released {
				continue
			}
		}
		return nil, refuseWith(log, "CreateWorkspace", ArmNameHeld,
			fmt.Sprintf("the name %q is already workspace %s's name or branch, and it has not landed", branch, record.ID), false,
			map[string]any{
				"branch":    branch,
				"workspace": record.Ref(),
				"open":      !record.Finished,
			})
	}
	return landed, nil
}

// refuseBranchExistsLocked refuses BRANCH, a supplied name's branch no
// registered unlanded workspace holds (refuseHeldLocked ran first), when the
// repository at REPODIR already has it: `git worktree add -b` would refuse it
// with an untyped failure. The refusal (ArmNameBranchExists) names the branch,
// the commit it points at and LANDED, the landed workspace that last held the
// name, when one did: a branch it left is one the landed-branch sweep kept (a
// fault the main worktree investigates), and a branch with none was cut by
// hand (the caller's own input; nameBranchCutByHand). The caller holds
// v.names.mu.
func (v *verbs) refuseBranchExistsLocked(ctx context.Context, log dlog.Logger, repoDir, branch string, landed *wsm.Workspace) error {
	fields := dlog.Context{"branch": branch, "repo_dir": repoDir}
	exists, err := v.deps.Git.BranchExists(ctx, repoDir, branch)
	if err != nil {
		log.Error(opCreate, "could not ask whether the supplied name's branch already exists", dlog.WithCause(fields, err))
		return fmt.Errorf("create %q: probe the branch: %w", branch, err)
	}
	if !exists {
		return nil
	}
	head, err := v.deps.Git.ResolveRef(ctx, repoDir, "refs/heads/"+branch)
	if err != nil {
		log.Error(opCreate, "could not resolve the existing branch of the supplied name", dlog.WithCause(fields, err))
		return fmt.Errorf("create %q: resolve the existing branch: %w", branch, err)
	}
	armFields := map[string]any{"branch": branch, "head": head}
	if landed == nil {
		return refuseWith(log, "CreateWorkspace", ArmNameBranchExists,
			fmt.Sprintf("the name %q is already a branch of the repository, at %s, which no registered workspace ever held: it was cut by hand", branch, head), false,
			armFields)
	}
	armFields[nameBranchLandedField] = landed.Ref()
	return refuseWith(log, "CreateWorkspace", ArmNameBranchExists,
		fmt.Sprintf("the name %q is already a branch of the repository, at %s, left by workspace %s, which landed; the landed-branch sweep kept it", branch, head, landed.ID), false,
		armFields)
}

// nameBranchLandedField is the ArmNameBranchExists field naming the landed
// workspace that left the branch (CreateWorkspaceNameBranchExists
// .landed_workspace).
const nameBranchLandedField = "landed_workspace"

// nameBranchCutByHand reports whether a name_branch_exists REFUSAL names a
// branch no registered workspace ever held, so it was cut by hand: naming it
// is the caller's own input, not a fault.
func nameBranchCutByHand(refusal *Refusal) bool {
	_, landed := refusal.Fields[nameBranchLandedField]
	return !landed
}

// forkNamingConversation answers the summary of the conversation a FORK
// continues, for the naming call; empty for a create that forks nothing.
//
// THE SOURCE IS THE DAEMON'S OWN RECORD OF THE PARENT CONVERSATION: the
// parent's own turns and, through its fork lineage, the turns it inherited
// (wsm.RecentConversationPrompts). It needs no live parent shim, so a
// hibernated parent is named from as readily as a running one. It is composed
// by namingdigest.Compose (the most recent requests, each bounded). The
// digest never quotes more than namingdigest.MaxPrompts requests, so only that
// bounded tail is read, however deep the lineage.
//
// A parent with no conversation is REFUSED HERE, before the naming call is
// paid for, on the same arm the create refuses it with.
func (v *verbs) forkNamingConversation(ctx context.Context, log dlog.Logger, spec CreateSpec) (string, error) {
	if spec.transcript != nil {
		return transcriptNamingConversation(log, *spec.transcript), nil
	}
	if spec.ForkFrom == nil {
		return "", nil
	}
	parent := *spec.ForkFrom
	if _, err := v.forkableParentSession(ctx, log, parent, spec.Requester, spec.forkRefusalArm()); err != nil {
		return "", err
	}
	rows, err := v.deps.DB.RecentConversationPrompts(ctx, parent, namingdigest.MaxPrompts)
	if err != nil {
		log.Error(opCreate, "could not read the parent conversation to name the fork", dlog.Context{
			"parent": string(parent), "cause": err.Error(),
		})
		return "", fmt.Errorf("fork from %q: read the conversation to name it: %w", parent, err)
	}
	var said []string
	for _, row := range rows {
		if strings.TrimSpace(row.Text) != "" {
			said = append(said, row.Text)
		}
	}
	if len(said) == 0 {
		log.Info(opCreate, "the fork's parent holds no recorded request to name the fork from", dlog.Context{
			"parent": string(parent), "rows": len(rows),
		})
		return "", nil
	}
	return namingdigest.Compose(said), nil
}

// forkableParentSession answers the parent's session when it holds a
// conversation to fork (recordedSession.hasConversation), and the refusal ARM
// names (forkRefusalArm) when it does not. Read by the naming step (before a
// model call is paid for) and by the create itself. A parent that is the
// create's REQUESTER, still in its conversation's first turn, answers
// *requesterTurnInFlight: the create waits for that turn rather than being
// refused.
func (v *verbs) forkableParentSession(ctx context.Context, log dlog.Logger, parent ids.WorkspaceID, requester *ids.WorkspaceID, arm string) (wsm.Session, error) {
	parentConv, err := readRecordedSession(ctx, v.deps.DB, parent)
	if err != nil {
		log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: err != nil", dlog.Context{"function": "workspace", "condition": "err != nil"})
		return wsm.Session{}, fmt.Errorf("fork from %q: read the parent session: %w", parent, err)
	}
	if !parentConv.hasConversation() {
		log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: !parentConv.hasConversation()", dlog.Context{"function": "workspace", "condition": "!parentConv.hasConversation()"})
		return wsm.Session{}, refuseNamingWorkspace(log, "CreateWorkspace", arm,
			fmt.Sprintf("workspace %q has no conversation to fork", parent), false, parent)
	}
	// A FORK CARRIES ONLY FINISHED TURNS, so a parent still in its
	// conversation's first turn has nothing to give: refused here, by the
	// parent's shim's own account, before a worktree exists for a fork the
	// child's shim would refuse at its bring-up.
	if err := v.deps.Sessions.ProbeForkPoint(ctx, log, parent); err != nil {
		if errors.Is(err, ErrForkNothingFinished) && requester != nil && *requester == parent {
			// A WORKSPACE FORKING ITSELF IN ITS FIRST TURN WAITS FOR THAT
			// TURN: the fork is made once it ends, and carries it.
			log.Info(opCreate, "the requester forks itself from inside its conversation's first turn; the create waits for that turn to end", dlog.Context{
				"parent": string(parent),
			})
			return wsm.Session{}, &requesterTurnInFlight{requester: parent}
		}
		if errors.Is(err, ErrForkNothingFinished) {
			return wsm.Session{}, refuseNamingWorkspace(log, "CreateWorkspace", ArmForkSourceHasNoFinishedTurn,
				fmt.Sprintf("workspace %q is still in its conversation's first turn, and a fork carries only finished turns, so this fork would carry nothing: "+
					"create the workspace with a fresh context and put what it must know in the initial prompt, or fork once that turn has ended", parent), false, parent)
		}
		// forkPoint recorded why at ERROR, where the parent's shim answered.
		return wsm.Session{}, fmt.Errorf("fork from %q: %w", parent, err)
	}
	return parentConv.session, nil
}

// landingWorkspace answers the workspace SPEC lands into, nil for the primary
// branch: its explicit Landing, else its relationship's default -- the parent
// when the parent is of the create's repository (REPODIR), since no branch
// crosses repositories. A named workspace the registry does not hold in the
// create's repository is refused (ArmUnknownLandingTarget); a registry that
// cannot say is recorded at ERROR and returned.
func (v *verbs) landingWorkspace(ctx context.Context, log dlog.Logger, spec CreateSpec, repoDir string) (*wsm.Workspace, error) {
	if spec.Landing != nil {
		if spec.Landing.Into == nil {
			return nil, nil
		}
		into, err := v.registered(ctx, log, *spec.Landing.Into, repoDir, "landing target")
		if err != nil {
			return nil, err
		}
		if into == nil {
			return nil, unknownLandingTarget(log, *spec.Landing.Into, "is not registered")
		}
		own, err := v.sharesRepository(ctx, log, *into, repoDir)
		if err != nil {
			return nil, err
		}
		if !own {
			return nil, unknownLandingTarget(log, into.ID, "is of another repository, and no branch crosses repositories")
		}
		return into, nil
	}
	if spec.Parent == nil {
		return nil, nil
	}
	parent, err := v.deps.DB.Workspace(ctx, *spec.Parent)
	if err != nil {
		log.Error(opCreate, "could not read the parent a child lands into by default", dlog.WithCause(dlog.Context{"parent": string(*spec.Parent)}, err))
		return nil, fmt.Errorf("parent workspace %q: %w", *spec.Parent, err)
	}
	// A SPACE'S LEAD HAS NO BRANCH OF ITS OWN TO LAND INTO: a member of a
	// space lands on the primary branch by default.
	if parent.Leads != wsm.LeadsNothing {
		return nil, nil
	}
	own, err := v.sharesRepository(ctx, log, parent, repoDir)
	if err != nil {
		return nil, err
	}
	if !own {
		return nil, nil
	}
	return &parent, nil
}

// unknownLandingTarget refuses a create whose landing target is no workspace
// of its repository, saying WHY.
func unknownLandingTarget(log dlog.Logger, id ids.WorkspaceID, why string) error {
	return refuseNamingWorkspace(log, "CreateWorkspace", ArmUnknownLandingTarget,
		fmt.Sprintf("the workspace %q to land into %s", id, why), true, id)
}

// landsIntoID is the id of the workspace a create lands into, nil for the
// primary branch.
func landsIntoID(ws *wsm.Workspace) *wsm.WorkspaceID {
	if ws == nil {
		return nil
	}
	id := ws.ID
	return &id
}

// sharesRepository reports whether OWNER is a workspace of the repository at
// REPODIR, whose branch a child of it is cut from and lands into. An owner of
// another repository owns and nests its child but lends it no branch. A
// registry that cannot say is recorded at ERROR and returned.
func (v *verbs) sharesRepository(ctx context.Context, log dlog.Logger, owner wsm.Workspace, repoDir string) (bool, error) {
	dir, err := v.repoDirOf(ctx, owner)
	if err != nil {
		log.Error(opCreate, "could not resolve the repository of the child's owner", dlog.WithCause(dlog.Context{"owner": string(owner.ID), "repo_dir": repoDir}, err))
		return false, fmt.Errorf("the owner %q's repository: %w", owner.ID, err)
	}
	return samePath(dir, repoDir), nil
}

// forkRefusalArm is the arm a fork whose source has no conversation is refused
// on, whichever workspace the fork names.
func (s CreateSpec) forkRefusalArm() string {
	return ArmForkSourceHasNoConversation
}

// forkedElsewhere reports whether the conversation is forked from a workspace
// other than the branch source, which the first message's note names.
func (s CreateSpec) forkedElsewhere() bool {
	return s.ForkFrom != nil && (s.Parent == nil || *s.ForkFrom != *s.Parent)
}

// forks reports whether the workspace starts with a forked conversation, of
// a workspace or of a transcript file.
func (s CreateSpec) forks() bool {
	return s.ForkFrom != nil || s.ForkTranscript != ""
}

// pendingFork is the fork a workspace ID created from SPEC owes, and whether
// it owes one: a fork of the workspace ForkFrom names, or an own fork of the
// transcript the create read, which no workspace holds.
func (s CreateSpec) pendingFork(id ids.WorkspaceID) (wsm.PendingFork, bool) {
	switch {
	case s.ForkFrom != nil:
		return wsm.PendingFork{Workspace: id, Parent: *s.ForkFrom}, true
	case s.ForkTranscript != "":
		if s.transcript == nil {
			panic(fmt.Sprintf("workspace: the create of %s forks the transcript %q it never read", id, s.ForkTranscript))
		}
		return wsm.PendingFork{Workspace: id, Parent: id, ParentVendorSessionID: s.transcript.VendorSessionID,
			Transcript: wsm.ForkTranscript{Dir: s.transcript.Dir, AccountRoot: s.transcript.AccountRoot}}, true
	}
	return wsm.PendingFork{}, false
}

// filesItself reports whether the created workspace is told to file itself
// into one of its repository's subsections (BriefSubsectionPlacement). Only a
// ROOT is: a family never splits across subsections, so a child sits wherever
// its root does, and placing it would move its whole family. A root the
// create already files
// (registerPlacement), by its creator or into the one-shots subsection, is
// not asked either.
func (s CreateSpec) filesItself() bool {
	return s.registerPlacement() == nil && filesItself(s.Parent)
}

// filesItself is the one rule of which workspace is asked to file itself
// into a subsection: a ROOT (PARENT nil). A create and a workspace leaving
// its one-shot state both ask it.
func filesItself(parent *ids.WorkspaceID) bool {
	return parent == nil
}

// submitInitialPrompt sends the workspace's first message down the ONE delivery
// path, with origin WORKSPACE_CREATED. A root's prompt is followed by the
// subsection placement note when its repository has subsections. A one-shot
// prompt is DECORATED last: the autonomous preamble, the composed message,
// and the repository's completion directive.
func (v *verbs) submitInitialPrompt(ctx context.Context, log dlog.Logger, record wsm.Workspace, spec CreateSpec, policy prompts.Source, creation creationStage) error {
	if strings.TrimSpace(spec.InitialPrompt) == "" {
		if creation.hasCreationPrompts() {
			log.Info(opCreate, "created without an initial prompt; the creation stage's prompt hooks have no prompt to join, and are not run", nil)
		} else {
			log.Debug(opCreate, "created without an initial prompt", nil)
		}
		// THE PLACEMENT NOTE IS OWED TO THE FIRST PROMPT INSTEAD: with no
		// first message to carry it, a root would never be asked to file
		// itself (TakeOwedPlacementNote answers it to that prompt).
		if spec.filesItself() {
			if err := v.deps.DB.OwePlacementNote(ctx, record.ID, v.now()); err != nil {
				log.Error(opSubsectionPlacement, "could not record the placement note a prompt-less workspace's first prompt owes", dlog.Context{"cause": err.Error()})
				return fmt.Errorf("create %q: owe the placement note: %w", record.Name, err)
			}
			log.Debug(opSubsectionPlacement, "created without a first message; the placement note is owed to the workspace's first prompt", nil)
		}
		return nil
	}
	text := spec.InitialPrompt
	if spec.forkedElsewhere() {
		decorated, err := v.decorateForkedElsewhere(ctx, log, text, *spec.ForkFrom, spec.Parent, spec.RepoDir)
		if err != nil {
			return refuse(log, "CreateWorkspace", ArmBriefMissing, err.Error(), false)
		}
		text = decorated
	}
	if spec.ContextWorkspace != nil {
		decorated, err := v.decorateOneShotContext(ctx, log, text, *spec.ContextWorkspace, spec.ContextSelection)
		if err != nil {
			return refuse(log, "CreateWorkspace", ArmBriefMissing, err.Error(), false)
		}
		text = decorated
	}
	if spec.filesItself() {
		owed, err := v.placementOwed(ctx, log, record)
		if err != nil {
			return fmt.Errorf("create %q: %w", record.Name, err)
		}
		if owed {
			decorated, err := v.decorateSubsectionPlacement(log, text, record)
			if err != nil {
				return refuse(log, "CreateWorkspace", ArmBriefMissing, err.Error(), false)
			}
			text = decorated
		}
	}
	// A NEW WORKSPACE OWES ITS SUMMARY, so its first message asks its agent
	// for one (wssummary).
	note, owed, err := v.deps.Summaries.OwedNote(ctx, record.ID)
	if err != nil {
		return fmt.Errorf("create %q: %w", record.Name, err)
	}
	if owed {
		text += note
	}
	// THE CREATION STAGE'S PROMPTS JOIN THE INITIAL PROMPT, after the
	// commission and its notes and before a one-shot's completion directive,
	// so they cost no turn of their own (lifecycle.go).
	prompts, err := creationPrompts(log, spec, creation)
	if err != nil {
		return err
	}
	if prompts != "" {
		text = text + "\n\n" + prompts
	}
	if spec.OneShot {
		decorated, err := v.decorateOneShot(text, policy)
		if err != nil {
			log.Error(opCreate, "could not compose the one-shot prompt", dlog.Context{"cause": err.Error()})
			return refuse(log, "CreateWorkspace", ArmBriefMissing, err.Error(), false)
		}
		text = decorated
	}

	turn := wsm.NewTurnID()
	said := feed.SaidTextWithImages(text, spec.InitialImages)
	if err := v.deps.DB.PutTurn(ctx, wsm.Turn{
		ID:        turn,
		Workspace: record.ID,
		Text:      text,
		Origin:    conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_CREATED.String(),
		StartedAt: v.now(),
	}); err != nil {
		log.Error(opCreate, "could not record the initial turn", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("create %q: record the initial turn: %w", record.Name, err)
	}
	disposition, err := v.deps.Queue.Submit(ctx, promptSubmission(record.ID, turn, said))
	if err != nil {
		log.Error(opCreate, "the initial prompt was not accepted", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("create %q: submit the initial prompt: %w", record.Name, err)
	}
	log.Debug(opCreate, "submitted the initial prompt", dlog.Context{
		"turn": string(turn), "delivered": disposition.Delivered, "refused_arm": disposition.RefusedArm,
		"images": len(spec.InitialImages),
	})
	return nil
}

// SaidText composes the one canonical prompt form from plain text, for the
// verbs that prompt a workspace with a text of their own, so two spellings of
// "the user said this" cannot drift.
//
// THE COMPOSITION ITSELF LIVES IN THE FEED PACKAGE, which draws a fork's
// ported prompt rows from the same shape and cannot import this one. This is
// the name the daemon's ingress paths already code against.
func SaidText(text string) *conversationv1.UserSaid { return feed.SaidText(text) }

// BriefForkIntoPrimary is the note a fork into the primary branch opens with:
// the conversation came from another workspace, the worktree did not.
const BriefForkIntoPrimary = "workspace-fork-into-primary-preamble"

// BriefForkedElsewhere is the note a workspace whose conversation was forked
// from a workspace other than its branch source opens with: the conversation
// came from that workspace, the worktree did not.
const BriefForkedElsewhere = "workspace-forked-elsewhere-preamble"

// decorateForkedElsewhere opens the first message with the BriefForkedElsewhere
// note naming the workspace the conversation came from and what the worktree
// was cut from instead (the primary branch, or the owner's branch), and the
// repository at REPODIR that branch is of when the conversation came from a
// workspace of another repository, meta-wrapped so the drawn bubble is the
// user's words alone. A brief that will not load or splice fails the create
// loudly rather than sending the prompt undecorated.
func (v *verbs) decorateForkedElsewhere(ctx context.Context, log dlog.Logger, raw string, from ids.WorkspaceID, owner *ids.WorkspaceID, repoDir string) (string, error) {
	source := "the primary branch"
	if owner != nil {
		record, err := v.deps.DB.Workspace(ctx, *owner)
		if err != nil {
			log.Error(opCreate, "could not read the owner a forked child's note names", dlog.WithCause(dlog.Context{"owner": string(*owner)}, err))
			return "", fmt.Errorf("read the owner %q the forked-elsewhere note names: %w", *owner, err)
		}
		source = "the branch of the workspace `" + record.Name + "`"
	}
	origin, err := v.deps.DB.Workspace(ctx, from)
	if err != nil {
		log.Error(opCreate, "could not read the workspace a forked note names", dlog.WithCause(dlog.Context{"fork_from": string(from)}, err))
		return "", fmt.Errorf("read the fork source %q the forked-elsewhere note names: %w", from, err)
	}
	originDir, err := v.repoDirOf(ctx, origin)
	if err != nil {
		log.Error(opCreate, "could not resolve the repository of the workspace a forked note names", dlog.WithCause(dlog.Context{"fork_from": string(from)}, err))
		return "", fmt.Errorf("resolve the repository of the fork source %q: %w", from, err)
	}
	if !samePath(originDir, repoDir) {
		source += " of the repository at `" + repoDir + "`, not the repository at `" + originDir + "` that `" + origin.Name + "` is of"
	}
	return v.decorateWithWorkspaceNote(ctx, log, raw, BriefForkedElsewhere, from,
		func(origin wsm.Workspace) map[string]string {
			return map[string]string{"origin": origin.Name, "source": source}
		})
}

// BriefSubsectionPlacement is the note a root workspace's first message closes
// with when its repository has subsections: read them, and file this
// workspace into the one it most belongs in, if any
// (`zettel workspace subsections` and `workspace place`).
const BriefSubsectionPlacement = "workspace-subsection-placement"

// opSubsectionPlacement is the operation the create records its placement
// note's decision under: whether the note was owed, and why not.
const opSubsectionPlacement = "daemon.workspace.subsection_placement"

// placementOwed reports whether RECORD's first message owes the
// BriefSubsectionPlacement note: its repository has a subsection to file it
// into, or at least placementGatherMin other open top-level workspaces in no
// subsection that it could be gathered with into a new one
// (ArrangeCreateAgentSubsection). Otherwise the agent is not asked. The
// registry is read as ONE snapshot (wsm.Arrangement), and a read that fails
// fails the create rather than guessing either way.
func (v *verbs) placementOwed(ctx context.Context, log dlog.Logger, record wsm.Workspace) (bool, error) {
	fields := dlog.Context{"repo_id": string(record.Repo)}
	arrangement, err := v.deps.DB.ReadArrangement(ctx)
	if err != nil {
		log.Error(opSubsectionPlacement, "could not read the arrangement a new workspace could file itself into", dlog.WithCause(fields, err))
		return false, fmt.Errorf("read the arrangement of repository %q: %w", record.Repo, err)
	}
	subsections, unsectioned := 0, 0
	for _, sub := range arrangement.Subsections {
		if sub.Repo == record.Repo {
			subsections++
		}
	}
	for _, ws := range arrangement.Workspaces {
		// A LEAD IS NEVER GATHERED: the repository's own lead is open always
		// and top-level, as the structure of its space, never one of the
		// workspaces a new subsection gathers.
		if ws.Repo == record.Repo && ws.ID != record.ID && ws.Parent == nil && ws.Subsection == nil && !ws.Finished && ws.Leads == wsm.LeadsNothing {
			unsectioned++
		}
	}
	fields["subsections"], fields["unsectioned"] = subsections, unsectioned
	if subsections == 0 && unsectioned < placementGatherMin {
		log.Debug(opSubsectionPlacement, "the repository has no subsection and too few unsectioned workspaces, so the new workspace is not asked to file itself", fields)
		return false, nil
	}
	return true, nil
}

// TakeOwedPlacementNote answers the placement note workspace WS's prompt
// owes because it was created with no first message to carry it
// (OwePlacementNote), and RESTORE, which owes it again when the queue refuses
// the prompt. The owed mark is taken whether or not a note is answered: a
// workspace that has since been filed, been given a parent, or whose
// repository no longer offers anywhere to file it is not asked. A read, a
// brief or a take that fails is recorded and returned, with the mark owed
// again, so the prompt is never sent without the note it owes.
func (v *verbs) TakeOwedPlacementNote(ctx context.Context, ws ids.WorkspaceID) (string, bool, func(), error) {
	log := v.deps.Log.Global().With(dlog.Context{dlog.KeyWorkspaceID: string(ws)})
	none := func() {}
	owed, err := v.deps.DB.TakeOwedPlacementNote(ctx, ws)
	if err != nil {
		log.Error(opSubsectionPlacement, "could not take the placement note the workspace's prompt owes; the prompt was not forwarded", dlog.Context{"cause": err.Error()})
		return "", false, none, fmt.Errorf("take the placement note of %q: %w", ws, err)
	}
	if !owed {
		return "", false, none, nil
	}
	restore := func() {
		if err := v.deps.DB.OwePlacementNote(context.WithoutCancel(ctx), ws, v.now()); err != nil {
			log.Error(opSubsectionPlacement, "could not owe again the placement note of a prompt the queue refused; it is lost", dlog.Context{"cause": err.Error()})
		}
	}
	record, err := v.deps.DB.Workspace(ctx, ws)
	if err != nil {
		restore()
		log.Error(opSubsectionPlacement, "could not read the workspace whose prompt owes the placement note", dlog.Context{"cause": err.Error()})
		return "", false, none, fmt.Errorf("read the workspace %q owing the placement note: %w", ws, err)
	}
	if !filesItself(record.Parent) || record.Subsection != nil {
		log.Debug(opSubsectionPlacement, "the workspace was filed or given a parent before its first prompt; the owed placement note is retired unsent", dlog.Context{
			"has_parent": record.Parent != nil, "in_subsection": record.Subsection != nil,
		})
		return "", false, none, nil
	}
	wanted, err := v.placementOwed(ctx, log, record)
	if err != nil {
		restore()
		return "", false, none, fmt.Errorf("decide the placement note of %q: %w", ws, err)
	}
	if !wanted {
		return "", false, none, nil
	}
	note, err := v.decorateSubsectionPlacement(log, "", record)
	if err != nil {
		restore()
		return "", false, none, err
	}
	return note, true, restore, nil
}

// placementGatherMin is how many other open top-level workspaces in no
// subsection make a new workspace worth asking to gather them into a
// subsection of its own (owner request, 2026-10-26: "2 or more related
// workspaces without subsections").
const placementGatherMin = 2

// decorateSubsectionPlacement closes the first message with the meta-wrapped
// BriefSubsectionPlacement note. The brief is the daemon's own, the same for
// every repository, since the verbs it names are the agent API's. A brief
// that will not load or splice fails the create loudly rather than sending
// the prompt without the note it owes.
func (v *verbs) decorateSubsectionPlacement(log dlog.Logger, raw string, record wsm.Workspace) (string, error) {
	fields := dlog.Context{"brief": BriefSubsectionPlacement, "repo_id": string(record.Repo)}
	note, err := v.corpusNote(log, opSubsectionPlacement, fields, BriefSubsectionPlacement, nil)
	if err != nil {
		return "", err
	}
	log.Debug(opSubsectionPlacement, "asked the new workspace to file itself into a subsection", fields)
	return raw + prompts.Wrap("\n\n"+note), nil
}

// BriefOneShotContext is the note a one-shot asked for from inside another
// workspace opens its commission with: the cited issue is that workspace's.
const BriefOneShotContext = "workspace-oneshot-context-preamble"

// decorateOneShotContext opens a one-shot's commission with the
// BriefOneShotContext note naming the workspace the commission concerns, by
// name, worktree and branch. It runs before the one-shot decoration, so the
// note sits between the autonomous preamble and the user's words.
func (v *verbs) decorateOneShotContext(ctx context.Context, log dlog.Logger, raw string, about ids.WorkspaceID, selected *ContextSelection) (string, error) {
	if selected != nil {
		// The quote sits between the workspace note and the commission, so
		// the agent reads which workspace, then what in it, then what to do.
		quoted, err := v.contextSelectionNote(log, about, *selected)
		if err != nil {
			return "", err
		}
		raw = quoted + raw
	}
	return v.decorateWithWorkspaceNote(ctx, log, raw, BriefOneShotContext, about,
		func(concerned wsm.Workspace) map[string]string {
			return map[string]string{"context": concerned.Name, "context_dir": concerned.Dir, "context_branch": concerned.Branch}
		})
}

// BriefOneShotContextSelection is the note that follows BriefOneShotContext
// when the context workspace's feed had a bubble selected: the selected
// bubble is quoted as the part of that workspace's view the commission most
// likely cites.
const BriefOneShotContextSelection = "workspace-oneshot-context-selection"

// ContextSelectionKind is which kind of bubble the context workspace's feed
// had selected (zettel.v1.HostWorkspaceSelection's arms). Its value is
// what a held create's row stores.
type ContextSelectionKind string

const (
	// ContextSelectionResponse is a final response of the agent's.
	ContextSelectionResponse ContextSelectionKind = "response"
	// ContextSelectionPrompt is a prompt a rollback can reach.
	ContextSelectionPrompt ContextSelectionKind = "prompt"
	// ContextSelectionBubble is any other bubble: an interim or thinking
	// response, an agent prompt, or a user prompt a rollback cannot reach.
	ContextSelectionBubble ContextSelectionKind = "bubble"
)

// phrase is how the selection note names the kind to the agent.
func (k ContextSelectionKind) phrase() string {
	switch k {
	case ContextSelectionResponse:
		return "a final response of its agent's"
	case ContextSelectionPrompt:
		return "a prompt sent to its agent"
	case ContextSelectionBubble:
		return "an interim or thinking response, an agent prompt, or an older prompt"
	}
	panic(fmt.Sprintf("workspace: unknown context selection kind %q", string(k)))
}

// ContextSelection is the bubble a context workspace's feed had selected when
// a one-shot about it was asked for, as the daemon held it then.
type ContextSelection struct {
	// Kind is which kind of bubble it is.
	Kind ContextSelectionKind
	// Row is its feed row id (frontend.v1.FeedId.value).
	Row string
	// Markdown is its text as the feed draws it.
	Markdown string
}

// contextSelectionNote is the BriefOneShotContextSelection note naming the
// bubble the context workspace ABOUT had selected, followed by the bubble's
// text inside its own code fence (replyquote.Fenced). The text is appended
// after the splice, never spliced: it is the feed's text, not the daemon's,
// and may carry anything a brief's placeholders would be read from.
func (v *verbs) contextSelectionNote(log dlog.Logger, about ids.WorkspaceID, selected ContextSelection) (string, error) {
	fields := dlog.Context{"brief": BriefOneShotContextSelection, "workspace": string(about),
		"kind": string(selected.Kind), "row": selected.Row, "text_len": len(selected.Markdown)}
	note, err := v.corpusNote(log, opCreate, fields, BriefOneShotContextSelection, map[string]string{
		"selection_kind": selected.Kind.phrase(), "selection_row": selected.Row,
	})
	if err != nil {
		return "", err
	}
	log.Debug(opCreate, "quoted the context workspace's selected bubble in the one-shot's commission", fields)
	return prompts.Wrap("\n\n" + note + "\n\n" + replyquote.Fenced(selected.Markdown) + "\n\n"), nil
}

// decorateWithWorkspaceNote opens raw with the meta-wrapped note BRIEF, spliced
// from the registered workspace SUBJECT the note names. It is the one
// composition every create note about another workspace shares: the record is
// read, the brief is loaded from the daemon's own corpus, the values are
// spliced, and any failure is logged once here and returned, so a create never
// sends its prompt without the note it owes.
func (v *verbs) decorateWithWorkspaceNote(
	ctx context.Context,
	log dlog.Logger,
	raw, brief string,
	subject ids.WorkspaceID,
	values func(wsm.Workspace) map[string]string,
) (string, error) {
	fields := dlog.Context{"brief": brief, "workspace": string(subject)}
	record, err := v.deps.DB.Workspace(ctx, subject)
	if err != nil {
		log.Error(opCreate, "could not read the workspace a create's note names", dlog.WithCause(fields, err))
		return "", fmt.Errorf("read the workspace %q the %s brief names: %w", subject, brief, err)
	}
	note, err := v.corpusNote(log, opCreate, fields, brief, values(record))
	if err != nil {
		return "", err
	}
	return prompts.Wrap(note) + raw, nil
}

// corpusNote reads BRIEF from the daemon's own corpus and splices VALUES into
// it: the one composition of every note a create adds to a first message, and
// of the placement brief a workspace leaving its one-shot state is sent. A
// brief that will not load or splice is logged once here, at ERROR under OP
// with FIELDS, and returned, so a create never sends its prompt without the
// note it owes.
func (v *verbs) corpusNote(log dlog.Logger, op string, fields dlog.Context, brief string, values map[string]string) (string, error) {
	loaded, err := v.load(v.deps.PromptsDir, brief)
	if err != nil {
		log.Error(op, "could not read a create note's brief", dlog.WithCause(fields, err))
		return "", fmt.Errorf("read the %s brief: %w", brief, err)
	}
	note, err := v.splice(loaded, values)
	if err != nil {
		log.Error(op, "could not splice a create note's brief", dlog.WithCause(fields, err))
		return "", fmt.Errorf("splice the %s brief: %w", brief, err)
	}
	return note, nil
}

// checkDerivation refuses a create whose parent, forked workspace or requester
// the registry does not hold, or whose workspace to land into it does not hold
// in this repository, before anything is minted,
// and REOPENS a closed owner that is to arbitrate the child, so the work it
// must land has a session to land it.
func (v *verbs) checkDerivation(ctx context.Context, log dlog.Logger, spec CreateSpec, repoDir string) error {
	if spec.Requester != nil {
		if _, err := v.deps.DB.Workspace(ctx, *spec.Requester); err != nil {
			if errors.Is(err, wsm.ErrNotFound) {
				return refuseNamingWorkspace(log, "CreateWorkspace", ArmUnknownRequester,
					fmt.Sprintf("no workspace %q is registered to have asked", *spec.Requester), true, *spec.Requester)
			}
			log.Error(opCreate, "could not read the create's requester", dlog.WithCause(dlog.Context{"requester": string(*spec.Requester)}, err))
			return fmt.Errorf("create: requester %q: %w", *spec.Requester, err)
		}
	}
	// AN OWNER MAY BE OF ANY REPOSITORY: one of another repository nests and
	// owns the child, which is cut from and lands on its own repository's
	// primary branch, since no branch crosses repositories.
	if spec.Parent != nil {
		owner, err := v.registered(ctx, log, *spec.Parent, repoDir, "owner")
		if err != nil {
			return err
		}
		if owner == nil {
			return refuseWith(log, "CreateWorkspace", ArmUnknownOwner,
				fmt.Sprintf("no workspace %q is registered to own the child", *spec.Parent), true,
				map[string]any{"owner": &workspacev1.WorkspaceRef{Id: string(*spec.Parent)}})
		}
		// THE MERGE QUEUE'S SPACE IS JOINED ONLY BY A MERGE, never by a
		// create (zettel.v1.CreateWorkspaceError.merge_queue_space).
		if owner.LeadsMergeQueue() {
			return refuse(log, "CreateWorkspace", ArmMergeQueueSpace,
				fmt.Sprintf("workspace %q leads the merge queue, whose space a workspace joins only by joining the queue", *spec.Parent), false)
		}
	}
	// A WORKSPACE TO LAND INTO IS OF THIS REPOSITORY (landingWorkspace), checked
	// before anything is minted. The FromOrigin rule rides the landing it
	// qualifies, so a create cut from origin never lands into a workspace.
	if spec.FromOrigin && (spec.Landing == nil || spec.Landing.Into != nil) {
		panic("workspace: a create cut from origin names its landing on the primary branch")
	}
	if spec.Parent == nil || spec.Landing != nil {
		if _, err := v.landingWorkspace(ctx, log, spec, repoDir); err != nil {
			return err
		}
	}
	// A FORK SOURCE MAY BE OF ANY REPOSITORY: the fork copies a conversation,
	// never a branch, and every fork already lands in a worktree other than
	// its source's, so a workspace of another repository forks the same way.
	if spec.ForkFrom != nil {
		source, err := v.registered(ctx, log, *spec.ForkFrom, repoDir, "fork source")
		if err != nil {
			return err
		}
		if source == nil {
			return refuseNamingWorkspace(log, "CreateWorkspace", ArmUnknownForkSource,
				fmt.Sprintf("no workspace %q is registered to hold a conversation to fork", *spec.ForkFrom), true, *spec.ForkFrom)
		}
	}
	return nil
}

// registered answers the registered workspace ID of any repository, nil when
// it is unregistered, and an error recorded at ERROR when the registry cannot
// say. REPODIR is the create's repository, carried for the log alone.
func (v *verbs) registered(ctx context.Context, log dlog.Logger, id ids.WorkspaceID, repoDir, role string) (*wsm.Workspace, error) {
	record, err := v.deps.DB.Workspace(ctx, id)
	if errors.Is(err, wsm.ErrNotFound) {
		return nil, nil
	}
	if err != nil {
		log.Error(opCreate, "could not read a workspace the create names", dlog.WithCause(dlog.Context{"role": role, "workspace": string(id), "repo_dir": repoDir}, err))
		return nil, fmt.Errorf("create: %s %q: %w", role, id, err)
	}
	return &record, nil
}

// originRemote is the remote a workspace cut from origin is fetched from.
const originRemote = "origin"

// resolveBase answers the commit baseRef names. Every base is the owner's
// branch, the default branch, or a merge workspace's branch its hand-off just
// read, so one that does not resolve is a failure recorded at ERROR before
// anything is recorded or materialized: git would otherwise fail halfway
// through `worktree add` and leave the creation job standing for a workspace
// that cannot exist.
func (v *verbs) resolveBase(ctx context.Context, log dlog.Logger, repoDir, baseRef string) (string, error) {
	commit, err := v.deps.Git.ResolveRef(ctx, repoDir, baseRef)
	if err != nil {
		log.Error(opCreate, "the base a workspace is cut from does not resolve", dlog.WithCause(dlog.Context{"base_ref": baseRef, "repo_dir": repoDir}, err))
		return "", fmt.Errorf("create: the base %q does not resolve in %q: %w", baseRef, repoDir, err)
	}
	return commit, nil
}

// resolveSourceBranch answers the commit SOURCE's tip stands at, in the
// repository at REPODIR: the commit a create cut from it is cut at
// (CreateSpec.SourceBranch). A branch that does not exist is refused
// (ArmUnknownSourceBranch) before anything is recorded or materialized; a
// branch git cannot read is the create's failure.
func (v *verbs) resolveSourceBranch(ctx context.Context, log dlog.Logger, repoDir, source string) (string, error) {
	fields := dlog.Context{"source_branch": source, "repo_dir": repoDir}
	exists, err := v.deps.Git.BranchExists(ctx, repoDir, source)
	if err != nil {
		log.Error(opCreate, "could not read whether the source branch exists", dlog.WithCause(fields, err))
		return "", fmt.Errorf("create: source branch %q: %w", source, err)
	}
	if !exists {
		return "", refuseWith(log, "CreateWorkspace", ArmUnknownSourceBranch,
			fmt.Sprintf("no branch %q exists in %s", source, repoDir), true, map[string]any{"branch": source})
	}
	head, err := v.deps.Git.ResolveRef(ctx, repoDir, "refs/heads/"+source)
	if err != nil {
		log.Error(opCreate, "could not resolve the source branch's tip", dlog.WithCause(fields, err))
		return "", fmt.Errorf("create: resolve source branch %q: %w", source, err)
	}
	log.Info(opCreate, "the workspace is cut from the source branch's tip as it stands now", dlog.Context{"source_branch": source, "head": head})
	return head, nil
}

// sourceWorktreeToCleanUp answers the worktree that has SPEC's source branch
// checked out as the create runs, for its one-shot's landing to remove
// (wsm.LandingEffects.CleanupDir): empty when none does, or the one that does
// is never a cleanup's to remove -- the repository's main worktree, the
// requester's, or any registered workspace's. A read that fails fails the
// create.
func (v *verbs) sourceWorktreeToCleanUp(ctx context.Context, log dlog.Logger, repoDir string, spec CreateSpec) (string, error) {
	fields := dlog.Context{"source_branch": spec.SourceBranch, "repo_dir": repoDir}
	dir, main, held, err := gitclient.WorktreeHolding(ctx, v.deps.Git, repoDir, spec.SourceBranch)
	if err != nil {
		log.Error(opCreate, "could not find the worktree holding the source branch", dlog.WithCause(fields, err))
		return "", fmt.Errorf("create: the worktree of source branch %q: %w", spec.SourceBranch, err)
	}
	if !held || filepath.Clean(dir) == filepath.Clean(main) {
		log.Info(opCreate, "the source branch's worktree is no cleanup's to remove: none holds it, or the main worktree does", dlog.Context{"source_branch": spec.SourceBranch, "held": held})
		return "", nil
	}
	if _, err := v.deps.DB.WorkspaceByDir(ctx, dir); err == nil {
		log.Info(opCreate, "the source branch's worktree is a registered workspace's, so the one-shot's landing never removes it", dlog.Context{"source_branch": spec.SourceBranch, "worktree": dir})
		return "", nil
	} else if !errors.Is(err, wsm.ErrNotFound) {
		log.Error(opCreate, "could not read whether the source branch's worktree is a workspace's", dlog.WithCause(dlog.Context{"source_branch": spec.SourceBranch, "worktree": dir}, err))
		return "", fmt.Errorf("create: is %s a workspace's worktree: %w", dir, err)
	}
	log.Info(opCreate, "the one-shot's landing removes the source branch's worktree", dlog.Context{"source_branch": spec.SourceBranch, "worktree": dir})
	return dir, nil
}

// DefaultWorktreeBound bounds a create's worktree step: the one `git worktree
// add` that cuts the branch and checks it out.
//
// THE STEP RUNS THE REPOSITORY'S HOOKS, which are arbitrary commands, and a
// hook that never returned once held four creates for good with nothing to end
// them (2026-10-23). MEASURED from the editor's stage records over 102 creates,
// 2026-10-20 to 2026-10-23: median 1.4s, p90 6.8s, p95 10.7s, and the two
// slowest, 48.5s and 51.4s, were healthy checkouts of the explanation-engine
// repository. Two minutes is just over twice the slowest healthy step. An
// overrun stops git, is ERROR naming the bound, and fails the create.
const DefaultWorktreeBound = 2 * time.Minute
