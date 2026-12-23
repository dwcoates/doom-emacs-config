// Package workspace is the daemon's workspace verbs.
//
// Each verb delegates to wsm, gitclient, shimclient, the prompt queue and the
// resolvers; the policy lives here and nowhere else. Every verb keys its
// WorkspaceRef on `id` and REFUSES a ref whose `dir` disagrees with the
// registry. See ARCHITECTURE.md "workspace".
package workspace

import (
	"context"
	"fmt"
	"path/filepath"
	"time"
	repoconfigv1 "zettel/proto/repoconfig/v1"

	conversationv1 "zettel/proto/conversation/v1"
	shimv1 "zettel/proto/shim/v1"
	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/account"
	"zettel/daemon/internal/claudesettings"
	"zettel/daemon/internal/creategate"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/drain"
	"zettel/daemon/internal/externalbrowser"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/gitclient"
	"zettel/daemon/internal/headless"
	"zettel/daemon/internal/health"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/lifecycleconfig"
	"zettel/daemon/internal/merge"
	"zettel/daemon/internal/netstate"
	"zettel/daemon/internal/promptqueue"
	"zettel/daemon/internal/prompts"
	"zettel/daemon/internal/pullrefs"
	"zettel/daemon/internal/resolve/feed"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/resolve/topbar"
	"zettel/daemon/internal/rollout"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/unconfigured"
	"zettel/daemon/internal/wsm"
)

// CreateSpec is a creation request, both forms. Every builder starts from
// NewCreateSpec, the one way to state who the creator is (originator), and
// sets the request's other fields on what it answers.
type CreateSpec struct {
	// RepoDir is the repository the workspace is cut from.
	RepoDir string
	// InitialPrompt is the prompt the workspace starts with; the slug is
	// derived from it by the naming rule. Empty for a workspace created
	// without one.
	InitialPrompt string
	// InitialImages are the images the initial prompt carries, in the order
	// they were composed; they follow the prompt's (decorated) words in the
	// first message. Nil for a prompt of words alone, and never set without
	// an InitialPrompt: an image rides words.
	InitialImages []*conversationv1.ImageBlock
	// OneShot marks the one-shot form: created, prompted, merged, closed.
	OneShot bool
	// FinishPlacement, set only on a one-shot, fixes where its finish joins
	// the merge queue (zettel.v1.CreateWorkspaceOneShot.finish_placement);
	// the zero value lets its finish name its own.
	FinishPlacement wsm.FinishPlacement
	// FromOrigin cuts a workspace landing on the primary branch from origin's
	// primary branch, fetched as the create runs, rather than from the local
	// primary branch (zettel.v1.WorkspaceLandingTargetPrimary.from_origin).
	// Set only beside an explicit Landing on the primary branch.
	FromOrigin bool
	// Landing is where the workspace is cut from and lands
	// (zettel.v1.WorkspaceLandingTarget), nil for its relationship's
	// default: into Parent when Parent is of the create's repository, the
	// primary branch otherwise.
	Landing *wsm.LandingChoice
	// ContextWorkspace, set only on a one-shot, is the registered workspace
	// the commission is about: the one-shot's first message opens with the
	// one-shot context note naming it as the workspace the cited issue
	// corresponds to. It is no parent and no fork source; nothing of it is
	// carried into the one-shot but its identity.
	ContextWorkspace *ids.WorkspaceID
	// ContextSelection, set only beside ContextWorkspace, is the bubble the
	// context workspace's feed had selected when the create was asked for:
	// the one-shot's first message quotes it after the context note, as the
	// part of that workspace's view the commission most likely cites. Nil when
	// nothing was selected.
	ContextSelection *ContextSelection
	// SourceBranch is an existing branch the workspace is cut from, in place
	// of its landing target's tip (zettel.v1.WorkspaceSourceBranch): its
	// own branch is cut at the source's tip as the create runs, a snapshot,
	// and it lands into its landing target like any workspace. Empty cuts it
	// from its landing target's tip.
	SourceBranch string
	// Effects are what a one-shot does once it lands beyond landing
	// (wsm.LandingEffects), as its creator asked: nil for none, and set only
	// on a one-shot. Its CleanupDir is resolved here, from SourceBranch, when
	// CleanupSourceWorktree asks for one, and never supplied.
	Effects *wsm.LandingEffects
	// CleanupSourceWorktree asks that the worktree that has SourceBranch
	// checked out as the create runs be removed once the one-shot lands
	// (zettel.v1.CreateWorkspaceOneShot.cleanup_source_worktree). Set only
	// beside SourceBranch on a one-shot.
	CleanupSourceWorktree bool
	// ForkSubagent, when set, is the subagent whose OWN conversation is forked
	// into this workspace (zettel.v1.WorkspaceContextOriginSubagent), and
	// ForkFrom is the workspace whose session spawned it, which the server
	// resolved from disk.
	ForkSubagent string
	// Parent, when set, makes the workspace a CHILD of it
	// (zettel.v1.WorkspaceRelationshipChild): the parent is its OWNER,
	// coordinates it, follows its edges, and the roster nests it there. Nil
	// makes it a PEER. Where it lands is Landing, which defaults by it.
	Parent *ids.WorkspaceID
	// ForkFrom, when set, is the workspace whose conversation is forked into
	// this one (zettel.v1.WorkspaceContextOrigin.fork). It is INDEPENDENT
	// of Parent: a child may fork its owner, another workspace, or nothing,
	// and a top-level workspace may fork any workspace. When it is not the
	// branch source (forkedElsewhere), the first message opens with the note
	// naming it.
	ForkFrom *ids.WorkspaceID
	// ForkTranscript, when set, is the absolute path of a vendor transcript
	// FILE whose conversation is forked into this workspace
	// (zettel.v1.WorkspaceContextOriginTranscript). Exclusive of ForkFrom.
	// The create reads it (account.ReadTranscriptSource) before anything is
	// named, refusing a path that is no transcript, and keeps what it read in
	// transcript.
	ForkTranscript string
	// transcript is ForkTranscript as the create read it, nil until then.
	transcript *account.TranscriptSource
	// Requester is the workspace whose agent asked for the create, nil when
	// the user asked (zettel.v1.WorkspaceRequester). Recorded on the
	// workspace; it is never told about its own act.
	Requester *ids.WorkspaceID
	// ConsentedUngatedMode is the permission mode the user consented to at
	// creation. An ungated mode with no consent recorded is REFUSED.
	ConsentedUngatedMode string
	// DeployHooks are the deploy hooks the creation supplies, run by every deploy
	// of the workspace in place of its repository's for the same stage.
	DeployHooks wsm.DeployHooks
	// Name is the user-supplied workspace name. Empty derives the slug from
	// the initial prompt by the naming rule.
	Name string
	// SlackThread is the link of the Slack message the workspace was created
	// to act on (zettel.v1.CreateWorkspaceSlackOrigin), empty for a create
	// no Slack message started. The request's validation parsed it.
	SlackThread string
	// SlackSubscribe subscribes the workspace to SlackThread in this mode at
	// creation (zettel.v1.CreateWorkspaceSlackOrigin.subscribe), empty for
	// none. It is set only beside SlackThread.
	SlackSubscribe wsm.SlackThreadMode
	// originator is who created the workspace (zettel.v1.WorkspaceOriginator),
	// which decides which kind's hooks its stages run. REQUIRED, and settable
	// only by NewCreateSpec: a builder cannot leave it unstated, and the zero
	// value a bare CreateSpec{} carries is no kind, which validateCreate
	// refuses.
	originator lifecycleconfig.Originator
	// standing is whether the create is one of the daemon's own standing
	// workspaces (leadSpec), whose Name is a standing name
	// (IsStandingName). Settable only inside this package, so no request off
	// the wire can make one: the naming rule refuses every other create that
	// name (NameRuleReserved).
	standing bool
	// Model is the model the session starts under, empty for the vendor's
	// default.
	Model string
	// PermissionMode is the permission mode the session starts under, empty
	// for the vendor's default.
	PermissionMode string
	// Priority is the roster priority recorded at creation, nil when unset.
	// A child with none inherits its parent's.
	Priority *wsm.Priority
	// Progress receives the create's stage transitions as they happen, for a
	// caller relaying them to a client. Nil for the legacy synchronous create,
	// which emits nothing; the verb never assumes it is set.
	Progress CreateProgress
	// Intake makes this create an EPHEMERAL INTAKE WORKSPACE (intake.go): it
	// is recorded as one and backlogged before its session starts, it runs no
	// creation stage, and the daemon retires it when a turn of it ends. Only
	// CreateIntake sets it, beside a name and an initial prompt, on a peer
	// with a fresh context.
	Intake bool
	// IntakeCard is the feed card an intake workspace is made for, recorded
	// in the insert's own transaction (wsm.RegisterFacts.IntakeCard). Only
	// AskAboutCard sets it, beside Intake.
	IntakeCard *wsm.IntakeCard
	// Request is the service request an intake workspace is created for,
	// recorded in the insert's own transaction (wsm.RegisterFacts.Request).
	// Only an intake has one.
	Request *wsm.ServiceRequest
	// Backlogged makes the workspace BORN BACKLOGGED: its row is inserted backlogged, in
	// the insert's own transaction (zettel.v1.CreateWorkspaceRequest.backlogged).
	// Intake implies it.
	Backlogged bool
	// Placement files the workspace into a subsection in the insert's own
	// transaction (zettel.v1.CreateWorkspaceRequest.placement), nil for
	// none. It needs a Requester, the creator of a new subsection, and is
	// refused beside Parent. A create with one adds no filing note
	// to the first message: the creator already filed the workspace.
	Placement *CreatePlacement
}

// NewCreateSpec starts a creation request made by ORIGINATOR: the only way a
// spec states who its creator is, so no builder can omit it.
func NewCreateSpec(originator lifecycleconfig.Originator) CreateSpec {
	return CreateSpec{originator: originator}
}

// Originator answers who the spec's creator is (NewCreateSpec).
func (s CreateSpec) Originator() lifecycleconfig.Originator {
	return s.originator
}

// CreateStage is one stage a Create passes through between acceptance and its
// terminal outcome. It is the verb's own vocabulary, proto-free: the caller
// maps it onto whatever channel carries progress.
type CreateStage int

const (
	// CreateStageDerivingName: the daemon is minting the workspace's name with
	// a headless naming call. Reported only when the create supplied no name.
	CreateStageDerivingName CreateStage = iota
	// CreateStageCreatingWorktree: the daemon is materializing the git
	// worktree (`git worktree add`), the step a cancelled request context used
	// to kill mid-run.
	CreateStageCreatingWorktree
	// CreateStageStartingSession: the daemon is starting the workspace's
	// session — registering the workspace, copying a fork's transcript,
	// spawning the shim and bringing the vendor session up, then submitting
	// the initial prompt when there is one. Reported by EVERY create that gets
	// past the worktree, and ended by the create's terminal outcome.
	CreateStageStartingSession
)

// CreateProgress receives a Create's stage transitions in order, for one
// caller's op. A create with no reporter leaves this nil.
//
// THE TERMINAL OUTCOME OF AN ATTEMPT IS THE VERB'S OWN RETURN VALUE, which the
// caller maps. Created and Failed are told only to a caller whose create was
// HELD for the network: that caller was already answered that it waits, so
// the outcome reaches it here, possibly from a successor daemon.
type CreateProgress interface {
	// Stage is a stage the create has just entered.
	Stage(CreateStage)
	// WaitingForNetwork says the create is held until the network is
	// restored (NetworkWaitError).
	WaitingForNetwork(PendingCreateID)
	// WaitingForRequesterTurn says the create is held until its requesting
	// workspace's turn ends (RequesterTurnWaitError).
	WaitingForRequesterTurn(PendingCreateID)
	// Created is a held create's workspace.
	Created(wsm.Workspace)
	// Failed is a held create's failure.
	Failed(error)
	// OpID is the op the reporter answers, which a held create records so a
	// successor daemon answers the same op (Deps.CreateProgressFor).
	OpID() string
}

// OpenStage is one stage an Open passes through while its rpc is in flight.
// Like CreateStage it is the verb's own vocabulary, proto-free: the caller maps
// it onto whatever channel carries progress.
//
// THE TERMINAL OUTCOME IS NOT A STAGE. An open is answered synchronously by its
// own rpc, so success and every refusal already reach the caller there; what
// the answer cannot carry is the wait inside it, which is what these are.
type OpenStage int

const (
	// OpenStageCheckingWorktree: the daemon is confirming the workspace's
	// directory is still on disk. An open whose directory is gone goes on to
	// OpenStageRestoringWorktree when its branch survives, and is refused at
	// this stage when there is nothing to restore it from.
	OpenStageCheckingWorktree OpenStage = iota
	// OpenStageClearingClosed: the daemon is clearing the closed flag, which
	// is what puts the row back among the open ones. Reported only for a
	// workspace that was actually closed.
	OpenStageClearingClosed
	// OpenStageCheckingBuild: the daemon is checking the shim against the
	// deployed build and bouncing it when stale.
	OpenStageCheckingBuild
	// OpenStageRestoringWorktree: the workspace's directory was gone and its
	// branch still exists, so the daemon is checking the branch out at the
	// recorded directory again. Reported only by such an open, right after
	// OpenStageCheckingWorktree.
	OpenStageRestoringWorktree
)

// OpenProgress receives an Open's stage transitions in order. The terminal
// outcome is NOT reported here: it is the verb's own return value, which the
// caller maps. An open with no reporter leaves this nil.
type OpenProgress interface {
	Stage(OpenStage)
}

// BindStage is one stage a BindSession passes through while its rpc is in
// flight. Like OpenStage it is the verb's own vocabulary, proto-free: the
// caller maps it onto whatever channel carries progress.
//
// THE TERMINAL OUTCOME IS NOT A STAGE. A bind is answered synchronously by its
// own rpc, so success and every refusal already reach the caller there; what
// the answer cannot carry is the wait inside it, which is what these are.
type BindStage int

const (
	// BindStageReadingTranscripts: the daemon is asking the workspace's shim
	// for a fresh listing, which is what the choice is validated against.
	BindStageReadingTranscripts BindStage = iota
	// BindStageStoppingSession: the daemon is ending the current session. A
	// bind is a session swap, and this is its first half.
	BindStageStoppingSession
	// BindStageRecordingBinding: the daemon is writing the chosen conversation
	// onto the workspace's session record, which is what makes the choice
	// survive a restart.
	BindStageRecordingBinding
	// BindStageStartingSession: the daemon is bringing the session up on the
	// bound conversation through the ordinary resume. THE SLOW STAGE.
	BindStageStartingSession
)

// BindProgress receives a BindSession's stage transitions in order. The
// terminal outcome is NOT reported here: it is the verb's own return value,
// which the caller maps. A bind with no reporter leaves this nil.
type BindProgress interface {
	Stage(BindStage)
}

// InterruptTarget names what an Interrupt aims at. Exactly one is set.
type InterruptTarget struct {
	// Turn interrupts the running turn: KillTurn{force: confirm}, with the
	// confirm_required challenge raised first when detached agents are live.
	Turn bool
	// Detached interrupts one detached bubble, addressed by its FeedId, which
	// decodes to either UpdateAgent.stop or StopBash.
	Detached *feedid.Ref
	// AllAgents interrupts fan-wide.
	AllAgents bool
	// Only, on a Turn stop, names the one turn the stop may end: a running
	// turn that is any other is left running and the stop answers nothing
	// running, and the stop withdraws no turn waiting on a bring-up (a held
	// turn is retired by its own turn, promptqueue.Queue.Supersede). The kill
	// it sends names that turn too, so a turn begun after the read is never
	// ended by it. nil: the stop ends whichever turn runs.
	Only *ids.TurnID
	// RollBack, on a Turn stop, rolls the running turn's prompt back instead
	// of killing the turn, when no detached agent is live: the rollback's own
	// interrupt stops the turn and no interrupted ending is drawn. The caller
	// sets it only for a prompt nothing has answered yet. A refused rollback
	// stops the turn by the ordinary kill. nil: the turn is only stopped.
	RollBack *RollbackRequest
}

// Registered is one dir's answer from RegisterAll: the record it registered
// as, or the error (a typed refusal, or a fault) that ended its registration.
type Registered struct {
	// Dir is the dir exactly as the caller named it.
	Dir string
	// Record is the registered workspace; zero when Err is set.
	Record wsm.Workspace
	// Err is why the dir was not registered; nil when it was.
	Err error
}

// Verbs is the whole verb surface. Each method is one rpc's body.
type Verbs interface {
	// Register records a workspace Emacs announced. Idempotent by normalized
	// dir.
	Register(ctx context.Context, dir string, facts wsm.RegisterFacts) (wsm.Workspace, error)
	// RegisterAll records every dir as Register would, one after another, and
	// republishes the roster once after the last. It answers one Registered per
	// dir, in order; each carries its own record or its own error.
	RegisterAll(ctx context.Context, dirs []string) []Registered
	// RegisterRepository records a repository resolved from ANY path inside it
	// (a file or a directory) through git's main worktree, AND registers that
	// main worktree as an open workspace through the same registration
	// RegisterWorkspace runs (owner ruling, 2026-09-14): a repository with no
	// workspace is not selectable, because `SPC p p' completes over live
	// workspaces. Idempotent on both halves; the answer's two bools report
	// which of them the registry already held, each an ANSWER rather than a
	// refusal.
	RegisterRepository(ctx context.Context, path string) (RegisteredRepository, error)
	// ForgetRepository makes Zettel stop knowing the repository PATH lies
	// in, resolved as RegisterRepository resolves it: every live session of
	// its workspaces is stood down, then the repository and every workspace
	// record under it are deleted in one transaction. No file is touched. A
	// repository the registry does not hold is unknown_repository; a merge
	// running or waiting is merge_pending, refused before anything changes.
	ForgetRepository(ctx context.Context, path string) (ForgottenRepository, error)
	// ForgetRepositoriesUnder forgets, as ForgetRepository does, every
	// registered repository whose main worktree is DIR or lies beneath it,
	// judging every refusal before any session is stood down. A directory
	// holding no registered repository answers an empty list.
	ForgetRepositoriesUnder(ctx context.Context, dir string) ([]ForgottenRepository, error)
	// CreateProject makes a NEW project from nothing: the directory NAME under
	// the tree KIND names, `git init` with an empty first commit, and then the
	// repository registered exactly as RegisterRepository registers one, its
	// main worktree opened as a workspace. A refusal or failure after the
	// directory was made removes it, so nothing is left half made.
	CreateProject(ctx context.Context, name string, kind ProjectKind) (RegisteredRepository, error)
	// PublishRegistry publishes the roster's durable half once, from what the
	// registry holds right now. The boot spine calls it before anything is
	// served: the roster is otherwise published only as a side effect of a
	// verb, and a daemon nobody has asked anything of yet would leave the one
	// editor-global stream with nothing to deliver — including the EMPTY
	// roster, which is a roster.
	PublishRegistry(ctx context.Context) error
	// RepublishRoster re-reads the registry and installs the roster from it,
	// and does nothing else: no workspace's resolvers are bound again, no
	// naming or account is published again, and no missing directory is
	// settled. It is the republish for a component that changed one durable
	// fact (a branch's commit count, a park, a cache lapse), whose cost must
	// not grow with every workspace the registry holds, as PublishRegistry's
	// walk does. CAUSE names what changed, as `changed` on the install's records.
	RepublishRoster(ctx context.Context, cause string) error
	// BindViews binds every registered workspace whose directory exists on
	// every resolver that logs per workspace, and writes NOTHING. The boot
	// calls it FIRST, before any reconciliation step can raise or close a
	// fault: those reach the footer, and a footer record for an unbound
	// workspace is an invariant violation. PublishRegistry binds again, later,
	// once it has closed the rows whose directory is gone.
	BindViews(ctx context.Context) error
	// EnsureMainWorktrees registers, as its open lead, the main worktree of every
	// repository the registry holds without one, whose directory is on disk.
	// The boot calls it once its gone repositories are retired: a repository
	// is known exactly as long as its main worktree is a registered workspace.
	EnsureMainWorktrees(ctx context.Context) error
	// EnsureHomeRepository registers Zettel's own repository, the one the
	// checkout DIR lives in, with its main worktree open, when the registry
	// does not hold it: Zettel is always a known project. An empty DIR
	// registers nothing. The boot calls it before EnsureMainWorktrees.
	EnsureHomeRepository(ctx context.Context, dir string) error
	// FinishOwedPurges finishes every purge that stopped part way, leaving
	// one that fails again owed. The boot calls it before it reads the registry.
	FinishOwedPurges(ctx context.Context) error
	// TakeOwedPlacementNote answers the subsection placement note a
	// prompt-less root's first prompt owes, and the restore that owes it
	// again when the queue refuses the prompt (prompthandler.OwedPlacements).
	TakeOwedPlacementNote(ctx context.Context, ws ids.WorkspaceID) (string, bool, func(), error)
	// OpenThreads has the chat service open every chat thread, naming each
	// after its first question and abbreviating its questions; the threads
	// open on their own goroutine.
	OpenThreads(ctx context.Context) error
	// NameThread names a chat thread after its first question (the chat
	// service's Deps.Name).
	NameThread(ctx context.Context, ws ids.WorkspaceID, name string) error
	// SettleMissingDirectory settles an OPEN workspace whose directory a stat
	// found gone (statErr): recreated from its recorded branch, as an open of
	// it does, or closed by the daemon when there is nothing to restore from.
	// It answers whether the tree was recreated, and an error only when the
	// close could not be written. Every outcome is recorded under op, the
	// step that asked.
	SettleMissingDirectory(ctx context.Context, op string, ws wsm.Workspace, statErr error) (bool, error)
	// Create materializes a new workspace: slug from the initial prompt by the
	// naming rule, branch, worktree, layout facts recorded, and REGISTRATION
	// ONLY AFTER MATERIALIZATION. It is EnterCreate then RunCreate. A create
	// whose naming call the network blocked answers *NetworkWaitError: it is
	// held and completes once the network is restored.
	Create(ctx context.Context, spec CreateSpec) (wsm.Workspace, error)
	// EnterCreate puts a create's request in the pending-create set, making
	// the create or joining the identical one already pending
	// (pendingcreates.go). The ticket says which.
	EnterCreate(spec CreateSpec) *CreateTicket
	// CreationCatalog answers the login a create in a repository spends as and
	// the model catalog that login last served (creationmodels.go): the models
	// a create may name.
	CreationCatalog(ctx context.Context, repoDir string) (CreationCatalog, error)
	// RunCreate runs the create a ticket names to its answer.
	RunCreate(ctx context.Context, ticket *CreateTicket) (wsm.Workspace, error)
	// RecoverQueuedCreates takes up every create a previous daemon held for
	// the network. The daemon that writes the state calls it before it
	// admits a create: an incumbent at boot, a successor at its takeover.
	RecoverQueuedCreates(ctx context.Context) error
	// CreateThread makes a new learn chat thread named after its first
	// question and brings its session up (thread.go); the caller submits the
	// question.
	CreateThread(ctx context.Context, question string) (wsm.Workspace, error)
	// CreateLead makes the standing lead of ROLE of the repository at
	// REPODIR's merge queue lead, named wsm.MergeQueueLeadName, on AGENT's model, unprompted and in remote control
	// (deploychecks.go).
	CreateLead(ctx context.Context, repoDir string, agent *repoconfigv1.LeadAgent) (wsm.Workspace, error)
	// SetAutoCompaction records whether WS's session compacts itself and
	// switches a live session to it (autocompaction.go).
	SetAutoCompaction(ctx context.Context, ws wsm.WorkspaceID, off bool) error
	// SetLeadAgent puts a standing lead on AGENT's model and effort
	// before a brief (deploychecks.go).
	SetLeadAgent(ctx context.Context, ws ids.WorkspaceID, agent *repoconfigv1.LeadAgent) error
	// CreateProductionChild makes a child of repository lead MEDIATOR:
	// a one-shot landing on the main branch at the front of the queue, on
	// opus, named NAME and commissioned with PROMPT (productionchildren.go).
	CreateProductionChild(ctx context.Context, repoDir string, lead ids.WorkspaceID, name, prompt string) (wsm.Workspace, error)
	// RequestCommandSupport composes the add-support brief from
	// prompts/add-support-slash-command.md — LOUD when the brief is absent —
	// and creates a support workspace through the ordinary standard form with
	// that brief as its initial prompt.
	RequestCommandSupport(ctx context.Context, ws ids.WorkspaceID, command string) (wsm.Workspace, error)
	// Open spawns a registered-but-closed workspace's session (spawn on mount
	// semantics). progress receives the open's stages as it reaches them, for
	// a caller relaying them to a client; nil reports nothing.
	Open(ctx context.Context, ws ids.WorkspaceID, progress OpenProgress) error
	// OpenToRevertMerge reopens a MERGED workspace as Open does and queues the
	// merge-revert brief into its session (OpenWorkspaceRequest.revert_merge).
	// A workspace whose merge has not landed is refused ArmNotMerged, and a
	// brief that cannot be composed ArmBriefMissing, both before anything is
	// opened.
	OpenToRevertMerge(ctx context.Context, ws ids.WorkspaceID, progress OpenProgress) error
	// Finish ends a workspace whose work was delivered or abandoned
	// (finish.go): its session ends, the finish is recorded with BY and
	// OUTCOME, and its worktree is removed in the background after the
	// answer. It REQUIRES QUIET: no turn in flight,
	// no live work, no queued merge. The refusal manifests in
	// the footer, not only in the answer. CHILDREN is the family rule it
	// applies: wsm.ChildrenHold refuses it over open children, and
	// wsm.ChildrenDeparent de-parents them in the finish's own write.
	Finish(ctx context.Context, ws ids.WorkspaceID, by wsm.FinishCause, outcome wsm.FinishOutcome, children wsm.ChildrenPolicy) error
	// FinishForced is Finish by the user over unfinished work
	// (finish.go): the running turn is interrupted, live work ends with the
	// session, the merges in the way leave their queues and the worktree goes
	// with whatever it holds. A held lease, and under wsm.ChildrenHold the
	// family rule, still refuse it.
	FinishForced(ctx context.Context, ws ids.WorkspaceID, outcome wsm.FinishOutcome, children wsm.ChildrenPolicy) error
	// UndoCreation takes back a workspace the daemon created and must not
	// keep: it is finished as abandoned, its worktree and branch destroyed,
	// and it is purged at once (purge.go).
	UndoCreation(ctx context.Context, ws ids.WorkspaceID) error
	// PurgeDue purges every finished workspace due at NOW (purge.go), oldest
	// first, leaving out the ones SKIP names, and answers what it purged,
	// when the next one is due, and the purges that failed.
	PurgeDue(ctx context.Context, now time.Time, skip func(ids.WorkspaceID) bool) (PurgePass, []PurgeFailure, error)
	// SetOneShot marks a workspace a one-shot, or unmarks it, as the asker
	// (nil for the user) asks, answering the completion directive a marked
	// workspace follows (standings.go).
	SetOneShot(ctx context.Context, ws ids.WorkspaceID, asker *ids.WorkspaceID, oneShot bool) (string, error)
	// TakeBackOneShot clears a marked workspace's one-shot mark because the
	// user took it back, as BY says (standings.go).
	TakeBackOneShot(ctx context.Context, ws ids.WorkspaceID, by OneShotTakeBack) error
	// SetCorrespondence marks a workspace awaiting another, or clears the mark
	// with nil, as the asker (nil for the user) asks (standings.go).
	SetCorrespondence(ctx context.Context, ws ids.WorkspaceID, asker *ids.WorkspaceID, awaited *ids.WorkspaceID) error
	// AnswerDeployCheckColdGate answers a cold gate standing on a standing
	// deploy check by a compaction at once.
	AnswerDeployCheckColdGate(ctx context.Context, ws ids.WorkspaceID) error
	// CompactRequeuedMergeColdGate answers the cold gate standing on a
	// workspace whose merge was requeued, by a compaction
	// (deploychecks.go, answerColdGateByCompaction),
	// answering only once the answer's re-open has settled: whether the
	// session came up, or the failure.
	CompactRequeuedMergeColdGate(ctx context.Context, ws ids.WorkspaceID) (bool, error)
	// CompactDeployCheck compacts a standing deploy check's conversation by
	// Haiku now, answering whether it had one to compact.
	CompactDeployCheck(ctx context.Context, ws ids.WorkspaceID) (bool, error)
	// OweDeployCheckCompaction owes a standing deploy check's compaction to
	// its session's next start and ends the live session, starting none,
	// answering whether it had a conversation to compact and ran no turn.
	OweDeployCheckCompaction(ctx context.Context, ws ids.WorkspaceID) (bool, error)
	// DeployCheckContextTokens answers the tokens of context a deploy check's
	// conversation holds now (topbar.Resolver.ContextTokens).
	DeployCheckContextTokens(ws ids.WorkspaceID) int64
	// RefreshDeployCheck brings a standing fixer's worktree to its parent's
	// tip before a new brief.
	RefreshDeployCheck(ctx context.Context, ws ids.WorkspaceID) error
	// ResumeDeployCheck shows a backlogged deploy check workspace again.
	ResumeDeployCheck(ctx context.Context, ws ids.WorkspaceID) error
	// FinishDue reports whether WS has a standing finish request nothing
	// blocks (standingfinish.go).
	FinishDue(ctx context.Context, ws ids.WorkspaceID) (bool, error)
	// FinishSelf is the workspace's own agent finishing it as OUTCOME, which
	// always stands (finish.go): it finishes now when nothing blocks it and no
	// turn runs, and otherwise registers the standing finish request,
	// answering true when the asking turn is all it waits on, and what else it
	// waits on otherwise.
	FinishSelf(ctx context.Context, ws ids.WorkspaceID, outcome wsm.FinishOutcome, children wsm.ChildrenPolicy) (bool, *FinishWaits, error)
	// FinishStanding is a finish by BY as OUTCOME that stands when something
	// that clears on its own blocks it (standingfinish.go), answering nil when
	// it finished now and what the standing request waits on otherwise.
	FinishStanding(ctx context.Context, ws ids.WorkspaceID, by wsm.FinishCause, outcome wsm.FinishOutcome, children wsm.ChildrenPolicy) (*FinishWaits, error)
	// ReconsiderFinishRequest judges WS's standing finish request again and
	// finishes the workspace once nothing blocks it (StandingFinishes calls
	// it).
	ReconsiderFinishRequest(ctx context.Context, ws ids.WorkspaceID) error
	// ReconsiderFinishRequests judges every standing finish request again.
	ReconsiderFinishRequests(ctx context.Context) error
	// WithdrawFinishRequest withdraws WS's standing finish request, as BY
	// says, answering whether one stood.
	WithdrawFinishRequest(ctx context.Context, ws ids.WorkspaceID, by FinishWithdrawal) (bool, error)
	// RetireIntakeAtTurnEnd retires an intake workspace at each of its turns'
	// ends (IntakeRetirements calls it); any other workspace is left alone.
	RetireIntakeAtTurnEnd(ctx context.Context, ws ids.WorkspaceID) error
	// TellOwnedPullRequestsMerged tells WS, once, that every pull request it
	// owns has merged (wsm.OwnedPullRequestsMerged), and that finishing it is
	// its own to do; nothing finishes it for its merged pull requests.
	// PullRequestEnded calls it on each followed pull request's merge.
	TellOwnedPullRequestsMerged(ctx context.Context, ws ids.WorkspaceID) error
	// RepublishLinks reads WS's links again and hands the topbar and the
	// sidebar what each draws of them, for a change to their pull requests'
	// subscriptions no links verb made (workspacelinks.go).
	RepublishLinks(ctx context.Context, ws ids.WorkspaceID) error
	// LinkFollowsOf asks the Watcher for the subscriptions WS's owned links
	// draw their follow with (LinksView).
	LinkFollowsOf(ctx context.Context, ws ids.WorkspaceID, links []wsm.WorkspaceLink) LinkFollows
	// AddResponseLinks stores each of URLS, web links WS's settled RESPONSE
	// named, as a reference link of WS unless WS already holds it, titled by
	// the link titling call, which may retitle WS's other links in the same
	// write, and republishes the links when any changed (linktitles.go).
	AddResponseLinks(ctx context.Context, ws ids.WorkspaceID, urls []string, response string) error
	// PullRequestEnded takes the end of a pull request WS follows, merged or
	// closed: its links are republished, and a merge may tell it its owned
	// pull requests all merged (TellOwnedPullRequestsMerged). The pull request
	// watcher calls it on
	// every end.
	PullRequestEnded(ctx context.Context, ws ids.WorkspaceID, merged bool) error
	// LetQueueThroughAfterBypassTurn resumes the merge queue of the
	// repository whose queue bypass mode WS holds, when the pause standing on
	// it is WS's own, at the end of each of WS's turns (BypassTurnEnds calls
	// it).
	LetQueueThroughAfterBypassTurn(ctx context.Context, ws ids.WorkspaceID) error
	// Kill is the big red button for a session: forced session death, never
	// blocks; the workspace stays open and its data survives. It is BeginKill
	// and its Teardown, run in one call.
	Kill(ctx context.Context, ws ids.WorkspaceID) error
	// BeginKill is a kill's fast half: every refusal. Its Teardown kills the
	// session, and a caller that answered its client in between runs it
	// detached.
	BeginKill(ctx context.Context, ws ids.WorkspaceID) (Teardown, error)
	// Restart bounces the workspace's shim IMMEDIATELY, always: it ends any
	// vendor-start retry run, force-ends the running turn with a bounded call,
	// asks the rollout for a FORCED bounce, and pushes the reload_webapp once
	// the bounce is done. A workspace with no session is restarted by the
	// bounce bringing one up.
	Restart(ctx context.Context, ws ids.WorkspaceID) error
	// OnSignedIn takes a completed sign-in for the workspace's account root
	// (internal/signin): a start the vendor rejected for the credential is
	// retried through Restart, off the caller's goroutine.
	OnSignedIn(ws ids.WorkspaceID)
	// RestartWhenIdle restarts the workspace once it is idle, interrupting
	// nothing: at once (answering the outcome) when nothing is in flight,
	// otherwise SCHEDULED with the bounce registry, which runs it when the
	// running turn and the detached work end.
	RestartWhenIdle(ctx context.Context, ws ids.WorkspaceID) (IdleRestart, error)
	// Status answers the workspace's status as an agent reads it, open or
	// closed (zettel.v1.WorkspaceStatus). An unregistered workspace is
	// refused as unknown_workspace.
	Status(ctx context.Context, ws ids.WorkspaceID) (*zettelv1.WorkspaceStatus, error)
	// Select records the user's switch to this workspace and clears its
	// attention marker. Idempotent. SW says whether the switch stamps the
	// selection instant or, as a step of a recency walk, leaves it, and when
	// the user's switch began.
	Select(ctx context.Context, ws ids.WorkspaceID, sw Switch) error
	// FollowStoredSelection brings the roster's selection in line with the one
	// WSM stores, when ANOTHER daemon sharing the state file stamped it (a
	// handover's predecessor and successor each serve a roster, and a select
	// lands on whichever owns the workspace). It pushes one roster when the
	// two disagree and nothing when they agree, under the same lock Select
	// takes, so it can never interleave with a select's stamp and push.
	FollowStoredSelection(ctx context.Context) error
	// RecordInteraction records that the user interacted with this workspace
	// (KIND names how): its interaction instant is stamped durably and the
	// roster draws its row viewed until its next status change, on any status
	// (sidebar.Resolver.SetInteracted). A left_with_draft kind lowers it instead
	// (sidebar.Resolver.SetUnviewed). Idempotent, and it revives nothing:
	// interacting with a workspace's page is not prompting it.
	RecordInteraction(ctx context.Context, ws ids.WorkspaceID, kind Interaction) error
	// SetPriority sets or clears the roster priority badge.
	SetPriority(ctx context.Context, ws ids.WorkspaceID, p *wsm.Priority) error
	// SetLink stores a link under its label and ownership, or relabels a
	// stored one (zettel.v1.ChangeWorkspaceLinksSet), subscribing the
	// workspace to an owned pull request, answering every link the workspace
	// then holds and republishing the name's link menu.
	SetLink(ctx context.Context, ws ids.WorkspaceID, url, label string, owned bool, announces string) ([]wsm.WorkspaceLink, error)
	// RemoveLink removes one stored link, answering the rest.
	RemoveLink(ctx context.Context, ws ids.WorkspaceID, url string) ([]wsm.WorkspaceLink, error)
	// ShowLinks names exactly the links the name's link menu shows, answering
	// every link.
	ShowLinks(ctx context.Context, ws ids.WorkspaceID, urls []string) ([]wsm.WorkspaceLink, error)
	// RelabelLinks gives several stored links new labels in one write,
	// keeping their ownership, placement and recency.
	RelabelLinks(ctx context.Context, ws ids.WorkspaceID, labels []wsm.LinkLabel) ([]wsm.WorkspaceLink, error)
	// ClearLinks removes every stored link.
	ClearLinks(ctx context.Context, ws ids.WorkspaceID) ([]wsm.WorkspaceLink, error)
	// SetName renames the workspace (zettel.v1.SetWorkspaceName), totally:
	// its branch and its worktree directory move with its name, at once when
	// nothing serves its session and at its next freeness otherwise. It
	// answers the name the workspace now has, with the workspace-name prefix
	// applied, and where the move stands, and republishes every surface that
	// draws the name.
	SetName(ctx context.Context, ws ids.WorkspaceID, name string) (Renamed, error)
	// ApplyOwedMove runs the move a rename owes WS, once nothing serves its
	// session: the worktree, the branch and the vendor's project folder, then
	// the records. Each step checks the disk first, so a move a crash
	// interrupted is finished by running it again. No owed move is nothing to
	// do.
	ApplyOwedMove(ctx context.Context, ws ids.WorkspaceID) error
	// MoveOwed reports whether a rename owes WS a move not yet under way.
	MoveOwed(ctx context.Context, ws ids.WorkspaceID) (bool, error)
	// FinishMovingMoves finishes, at boot and before the registry is read,
	// every owed move that had stood its workspace's shim down.
	FinishMovingMoves(ctx context.Context) error
	// SetSummary records the workspace's long and short summary of its task
	// and draws it in the topbar (zettel.v1.SetWorkspaceSummary),
	// answering the summary the workspace now has.
	SetSummary(ctx context.Context, ws ids.WorkspaceID, summary wsm.WorkspaceSummary) (wsm.WorkspaceSummary, error)
	// SetActivity records the one sentence saying what the workspace's last
	// turn did, which its status reads answer
	// (zettel.v1.SetWorkspaceActivity), answering the activity the
	// workspace now has.
	SetActivity(ctx context.Context, ws ids.WorkspaceID, activity string) (string, error)
	// SetBacklogged moves the workspace into the roster's backlog, or back
	// out of it, and republishes the roster.
	SetBacklogged(ctx context.Context, ws ids.WorkspaceID, backlogged bool) error
	// SetParent retargets the workspace's merge to parent's checkout (nil:
	// the repository's main checkout), records parent as its roster parent,
	// and republishes the roster. It tells the workspace's session NOTHING:
	// internal/retarget, its only caller, pairs it with the notice.
	SetParent(ctx context.Context, ws ids.WorkspaceID, retarget wsm.Retarget) (wsm.ParentChange, error)
	// FileIntoSpace files a workspace into a space, or into a new subsection
	// made with it, telling nobody (filing.go).
	FileIntoSpace(ctx context.Context, ws ids.WorkspaceID, filing wsm.Filing) error
	// RestoreParent undoes change unless a later retarget superseded it.
	RestoreParent(ctx context.Context, change wsm.ParentChange) error
	// Swap exchanges the places of workspaces ws and target in the registry
	// order, every other workspace keeping its own.
	Swap(ctx context.Context, ws, target ids.WorkspaceID) error
	// Move puts workspace ws onto target's tab in the arrangement's walk,
	// the tabs between shifting over; the two must be siblings there.
	Move(ctx context.Context, ws, target ids.WorkspaceID) error
	// FoldSpace records whether the space workspace lead leads (a
	// repository's, a subsection's, the one-shots', the merge queue's, or a
	// parent's children) is collapsed, republishes the roster, and on a
	// collapse hides the space's open workspaces, standing down those it does
	// not spare. A collapse over the current workspace selects the lead; an
	// unknown workspace is refused unknown_workspace.
	FoldSpace(ctx context.Context, lead ids.WorkspaceID, folded bool, requester FoldRequester) error
	// FoldMergedSection records whether the Recently Merged section is
	// collapsed and republishes the roster.
	FoldMergedSection(ctx context.Context, folded bool) error
	// FoldBacklog records whether the backlog is
	// collapsed and republishes the roster.
	FoldBacklog(ctx context.Context, folded bool) error
	// FoldOpenSection records whether the open-workspaces section is
	// collapsed and republishes the roster.
	FoldOpenSection(ctx context.Context, folded bool) error
	// ShowSection records which of Open, Recently Merged and Backlog the
	// section heading shows, and republishes the roster.
	ShowSection(ctx context.Context, section wsm.ShownSection) error
	// SizeSections records the heights of the band sections a drag of the
	// rules between them changed, in one write, and republishes the roster.
	SizeSections(ctx context.Context, changes []wsm.SectionHeightChange) error
	// CreateSubsection adds a named subsection at the bottom of a
	// repository's section and republishes the roster (arrange.go).
	CreateSubsection(ctx context.Context, repo ids.RepoID, name string) (wsm.Subsection, error)
	// CreateAgentSubsection adds a subsection a workspace's agent creates,
	// with the workspaces it gathers, and republishes the roster; it is
	// deleted once it holds no open workspace.
	CreateAgentSubsection(ctx context.Context, creator ids.WorkspaceID, name string, members []ids.WorkspaceID) (wsm.Subsection, error)
	// RenameSubsection relabels one subsection and republishes the roster.
	RenameSubsection(ctx context.Context, id ids.SubsectionID, name string) error
	// DeleteSubsection removes one subsection, its workspaces returning to
	// none, and republishes the roster.
	DeleteSubsection(ctx context.Context, id ids.SubsectionID) error
	// MoveSubsection moves one subsection among its repository's entries
	// (before a subsection, before a root in no subsection, or last) and
	// republishes the roster.
	MoveSubsection(ctx context.Context, id ids.SubsectionID, to wsm.Anchor) error
	// MoveRepository moves one repository before another (nil: last) and
	// republishes the roster.
	MoveRepository(ctx context.Context, id ids.RepoID, before *ids.RepoID) error
	// MoveRepositoryBlock moves a parent's block of one other repository
	// before another of its blocks (nil: last) and republishes the roster.
	MoveRepositoryBlock(ctx context.Context, parent ids.WorkspaceID, repo ids.RepoID, before *ids.RepoID) error
	// MoveChild reorders a child among its parent's children, before a
	// sibling (nil: last), and republishes the roster.
	MoveChild(ctx context.Context, ws ids.WorkspaceID, before *ids.WorkspaceID) error
	// PlaceWorkspaces puts root workspaces, with their families, into a
	// subsection of their repository (nil: none) as one block at an anchor
	// (before a root there, before a subsection when into none, or last), and
	// republishes the roster.
	PlaceWorkspaces(ctx context.Context, ws []ids.WorkspaceID, into *ids.SubsectionID, at wsm.Anchor) error
	// PlaceWorkspacesByAgent is PlaceWorkspaces for an agent's request, which
	// never moves a main workspace's family (wsm.ErrMainWorkspaceNotSortable).
	PlaceWorkspacesByAgent(ctx context.Context, ws []ids.WorkspaceID, into *ids.SubsectionID, at wsm.Anchor) error
	// SidebarArrangement reads the repository grouping's arrangement, for an
	// agent organizing it (GetSidebarArrangement).
	SidebarArrangement(ctx context.Context) ([]sidebar.ArrangedRepository, error)
	// CreateTask records a new task.
	CreateTask(ctx context.Context, title string) (wsm.Task, error)
	// UpdateTask retitles, completes or reopens a task.
	UpdateTask(ctx context.Context, id ids.TaskID, change wsm.TaskChange) error
	// AssignTask assigns a workspace to a task, or unassigns it.
	AssignTask(ctx context.Context, ws ids.WorkspaceID, task *ids.TaskID) error
	// AnswerColdGate resolves a standing cold gate with the request's choice:
	// pay, clear or compact{model, scope}.
	// The choice also decides the prompts held at the gate (gatefate.go in the
	// prompt queue), settled before the session is brought back.
	AnswerColdGate(ctx context.Context, ws ids.WorkspaceID, answer *zettelv1.AnswerColdGateRequest) error
	// PassColdGate is another workspace's agent passing WS's standing cold
	// gate: answered compact by the default summarizer (Haiku, all the
	// context), the one answer an agent may give (answers.go).
	PassColdGate(ctx context.Context, ws ids.WorkspaceID) error
	// PassColdGateForPrompts is PassColdGate made by the prompt queue for the
	// agents' prompts waiting at WS's gate, answering once the re-open has
	// settled: whether the session came up, or the failure (answers.go).
	PassColdGateForPrompts(ctx context.Context, ws ids.WorkspaceID) (bool, error)
	// TellColdGatePassFailed tells SENDER's agent the pass of WS's cold gate
	// its prompt started failed with CAUSE (answers.go).
	TellColdGatePassFailed(ctx context.Context, sender, ws ids.WorkspaceID, cause error)
	// SetModel switches the session's model through the QUEUE's session-act
	// path, so it cannot overtake a queued prompt.
	SetModel(ctx context.Context, ws ids.WorkspaceID, model string) error
	// ApplyModel is SetModel answering only once the session runs on MODEL:
	// a switch held behind work ahead of it is waited out.
	ApplyModel(ctx context.Context, ws ids.WorkspaceID, model string) error
	// RestoreModel is SetModel switching back to the model the session's
	// record named before something else switched it, unchecked against the
	// selector's catalog: nobody picks it now (session_acts.go).
	RestoreModel(ctx context.Context, ws ids.WorkspaceID, model string) error
	// RequireCatalogModel refuses MODEL as not_in_catalog unless the catalog
	// the session's login last served offers it: the check a model a session
	// will START under passes, which needs no live selector (a backlogged
	// workspace serves none).
	RequireCatalogModel(ctx context.Context, ws ids.WorkspaceID, model string) error
	// SetEffort switches the session's reasoning effort to a level the
	// topbar's selector served. It does NOT ride the queue's session-act path:
	// an effort change never puts a row in front of the reader, and the shim
	// itself waits for the running turn to end.
	SetEffort(ctx context.Context, ws ids.WorkspaceID, level conversationv1.AgentEffortLevel) error
	// UpdateRemoteControlMode records the remote-control mode a change leaves
	// on the workspace (a toggle resolved from the mode read at that moment)
	// and answers it, putting it in force on the live shim, or starting a shim
	// for an on with none. A vendor refusal still leaves the mode recorded.
	UpdateRemoteControlMode(ctx context.Context, ws ids.WorkspaceID, change wsm.RemoteControlChange) (bool, error)
	// UpdateTreeWrapColumns records the width the workspace's response trees
	// wrap to (nil clears it) and states it to the topbar. A width outside
	// the accepted range is a *wsm.TreeWrapRangeError and changes nothing.
	UpdateTreeWrapColumns(ctx context.Context, ws ids.WorkspaceID, columns *uint32) error
	// UpdateQueueBypassMode takes or releases the workspace's queue bypass
	// mode and answers whether it holds the mode afterwards: the repository's
	// merge queue hard-stopped in its name when it takes the mode
	// (LetQueueThroughAfterBypassTurn lets it through), and the workspace switched to
	// the conversation that lands the way the mode says (queuebypass.go).
	UpdateQueueBypassMode(ctx context.Context, ws ids.WorkspaceID, change QueueBypassChange, bypassContext QueueBypassContext) (bool, error)
	// RestateProductionChecks states the production-check standing of the
	// repository SCOPE names on the topbar chip of each of its open
	// workspaces, after a pause or a resume changed it (productionchecks.go).
	RestateProductionChecks(ctx context.Context, scope merge.RepositoryScope) error
	// SetDefaultModel makes a model the topbar's selector served the default
	// of the LOGIN the workspace's session spends as: every new session on
	// that account root starts under it. No running session changes.
	SetDefaultModel(ctx context.Context, ws ids.WorkspaceID, model string) error
	// RetryVendorError asks the workspace's shim for its scheduled
	// vendor-error retry now (RET in an empty composer) and answers the
	// shim's judgment whole.
	RetryVendorError(ctx context.Context, ws ids.WorkspaceID) (*shimv1.RetryVendorErrorNowResponse, error)
	// SelectAccount makes the workspace's session spend as the named account
	// root: the choice is recorded on the session row and the session is then
	// bounced through the restart verb's own engine, which is what carries the
	// vendor transcript into the new root. It answers whether that root holds
	// a login, so the caller can open its login flow; a logged-out root is
	// honored, never refused.
	SelectAccount(ctx context.Context, ws ids.WorkspaceID, configDir string) (bool, error)
	// SetPermissionMode switches the permission mode through the same path,
	// validating the mode against exactly what the topbar's picker served. An
	// ungated mode needs the consent recorded at creation.
	SetPermissionMode(ctx context.Context, ws ids.WorkspaceID, mode string) error
	// Interrupt stops what the target names and ANSWERS with what it stopped:
	// the interrupted turn, the number of detached items stopped, or "nothing
	// was running", which is a success and not a failure.
	Interrupt(ctx context.Context, ws ids.WorkspaceID, target InterruptTarget, confirm bool) (InterruptOutcome, error)
	// RollBack performs a confirmed rollback (rollback.go): the vendor
	// conversation, the held prompts and the feed return to just before a
	// prompt, as one operation the prompt queue owns.
	RollBack(ctx context.Context, ws ids.WorkspaceID, req RollbackRequest) (RollbackResult, error)
	// AnswerPermission delivers the permission card's verdict.
	AnswerPermission(ctx context.Context, ws ids.WorkspaceID, answer *conversationv1.AgentAnswer) error
	// AnswerQuestion delivers the question card's answer, echoing the served
	// values.
	AnswerQuestion(ctx context.Context, ws ids.WorkspaceID, answer *conversationv1.AgentAnswer) error
	// UpdateQuestionDraft applies one click to a standing question card's
	// daemon-owned draft and, when the click answered the batch's last
	// question, delivers the batch (askdraft.go).
	UpdateQuestionDraft(ctx context.Context, ws ids.WorkspaceID, ask string, edit feed.QuestionEdit) error
	// AnswerStandingAsk takes a user's typed send as the answer to the oldest
	// ask standing on the addressed feed (target nil = the root): the active
	// question of a batch takes it as its typed answer, a permission ask is
	// denied with it as the reason. It answers false, having done nothing,
	// when no ask stands there.
	AnswerStandingAsk(ctx context.Context, ws ids.WorkspaceID, target *feedid.Ref, text string) (bool, error)
	// OpenExternal opens a clicked link in the pinned external browser.
	OpenExternal(ctx context.Context, ws ids.WorkspaceID, url string) error
	// OpenInEditor RELAYS a web link click onto the workspace's host stream
	// verbatim. The daemon validates the workspace and opens nothing itself;
	// there is no ack and no command loop.
	OpenInEditor(ctx context.Context, ws ids.WorkspaceID, path string, line *uint32) error
	// OpenDaemonFileInEditor relays an open of a file the DAEMON holds for the
	// workspace -- outside its worktree, a merge's test log -- onto the host
	// stream. The caller has already resolved the path from a token the
	// daemon served, which is what stands in for the worktree containment
	// check.
	OpenDaemonFileInEditor(ctx context.Context, ws ids.WorkspaceID, path string) error
	// OpenCommitLogInEditor relays a click on a landed merge's commit onto the
	// host stream verbatim: Emacs opens the branch's log in the repository
	// with point on the commit. The workspace is checked as every verb checks
	// it, and the repository dir must be absolute.
	OpenCommitLogInEditor(ctx context.Context, ws ids.WorkspaceID, target *zettelv1.OpenInEditorCommitLog) error
	// RunInTerminal relays a click on a shell code block's run control onto
	// the host stream verbatim: Emacs runs the command in its terminal popup.
	// The workspace is checked as every verb checks it.
	RunInTerminal(ctx context.Context, ws ids.WorkspaceID, target *zettelv1.OpenInEditorTerminalCommand) error
	// OpenFeedLink resolves a non-web link clicked in a prompt or response
	// bubble (OpenInEditorFeedLink's order) and relays the file it names
	// exactly as OpenInEditor relays a workspace file. A link that names no
	// existing file is answered with the `link_unresolved` refusal; when
	// REPORT is set (OpenInEditorFeedLink.on_unresolved's `report` arm) it
	// also raises the transient `unknown_file` footer line and answers the
	// composed follow-up question, for the caller to submit. Unset is the
	// `web_fallback` arm: the refusal alone, silently.
	OpenFeedLink(ctx context.Context, ws ids.WorkspaceID, href string, report bool) (*UnresolvedLink, error)
	// CreateIntake creates an ephemeral intake workspace: backlogged, with a
	// fresh context, handed one brief, and retired by the daemon when a turn
	// of it ends (intake.go).
	CreateIntake(ctx context.Context, spec IntakeSpec) (wsm.Workspace, error)
	// AskAboutCard hands QUESTION, a `?` question about CARD from its asker,
	// to the workspace already addressing the card's questions, through SEND,
	// or to an intake workspace created for it in the repository Zettel's
	// own checkout is in, and answers the recipient (intake.go).
	AskAboutCard(ctx context.Context, card wsm.IntakeCard, question string, send CardQuestionSend) (CardQuestionAnswer, error)
	// Notify raises one host notification: it raises the workspace's desktop
	// banner (the daemon's own, decided on Emacs's focus) and sets the roster's
	// attention marker, which SelectWorkspace and AsksSettled clear. It is the
	// session watcher's LifecycleSink notification hook, wired by the server.
	Notify(ctx context.Context, ws ids.WorkspaceID, note sessionwatcher.HostNotification) error
	// AsksSettled clears the roster's attention marker when the last ask that
	// raised it settles. It is the session watcher's LifecycleSink
	// asks-settled hook, and Notify's counterpart: an answered ask is a SEEN
	// notification, whether or not the workspace was ever selected.
	AsksSettled(ctx context.Context, ws ids.WorkspaceID) error
	// ListTranscripts answers every vendor conversation filed under the
	// workspace's own directory, so a person can choose which one it runs.
	// The shim reads them; the daemon adds the one fact it alone holds —
	// which OTHER workspace already holds a conversation.
	ListTranscripts(ctx context.Context, ws ids.WorkspaceID) ([]*zettelv1.WorkspaceTranscript, error)
	// BindSession points the workspace at a different conversation in its own
	// directory: validated against a fresh listing, refused while a turn is in
	// flight, then the session is stopped, the binding recorded, and a new
	// session started through the ORDINARY resume path so a cold conversation
	// parks at its cold gate. progress receives the bind's stages; nil reports
	// nothing.
	BindSession(ctx context.Context, ws ids.WorkspaceID, vendorSessionID string, progress BindProgress) error
	// Resolve turns a client's echoed WorkspaceRef into a workspace, keying on
	// `id` and REFUSING a ref whose `dir` disagrees with the registry.
	Resolve(ctx context.Context, ref *workspacev1.WorkspaceRef) (wsm.Workspace, error)
}

// HostRelay is the slice of the server the verbs use to push onto a
// workspace's host stream. It is an interface so workspace does not import
// server (which sits above it).
type HostRelay interface {
	// OpenInEditor pushes the open_in_editor arm to the workspace's host
	// stream.
	OpenInEditor(ws ids.WorkspaceID, path string, line *uint32)
	// OpenCommitLog pushes the open_commit_log arm to the workspace's host
	// stream.
	OpenCommitLog(ws ids.WorkspaceID, target *zettelv1.OpenInEditorCommitLog)
	// RunInTerminal pushes the run_in_terminal arm to the workspace's host
	// stream.
	RunInTerminal(ws ids.WorkspaceID, target *zettelv1.OpenInEditorTerminalCommand)
	// ReloadWebapp pushes the reload_webapp arm.
	ReloadWebapp(ws ids.WorkspaceID)
	// PublishHostWorkspace recomposes and republishes the workspace's host
	// STATE. Every edge that can move it calls this: the edges the server
	// cannot see for itself -- a shim attaching or dying, a lease taken,
	// parked or released, a restart -- happen in the fleet and the merge
	// orchestrator. The topic dedupes, so a caller never has to decide
	// whether its edge actually changed the view.
	PublishHostWorkspace(ws ids.WorkspaceID)
	// ReturnFeedToTail ends the workspace's feed reply selection with
	// `return_to_tail`, because the user just switched to the workspace: a
	// switch lands on the newest row with the follow re-armed (owner ruling,
	// 2026-10-02), and a standing selection holds the follow off. Nothing
	// selected is nothing to end.
	ReturnFeedToTail(ws ids.WorkspaceID)
}

// Banners raises a workspace's desktop banner (desktopnotify.Notifier.Raise):
// titled by the workspace's name, TEXT below it, posted only while Emacs is
// not focused.
type Banners interface {
	Raise(ws ids.WorkspaceID, kind, text string)
}

// DerivedReporter tells the workspaces a new workspace was derived from -- its
// owner and its context source -- that it was created
// (internal/workspacenotice); its landing and its close reach them as
// lifecycle edges (internal/wsedges). It never blocks.
type DerivedReporter interface {
	ReportCreated(ws wsm.Workspace)
}

// Deps are the verbs' collaborators.
type Deps struct {
	// Instance is THIS DAEMON's identity. Registration and every re-open
	// claim serving ownership of the workspace under it, which is what a
	// handover hands over: without a claim the outgoing daemon serves nothing
	// as far as the durable record is concerned, and transfers nothing.
	Instance ids.InstanceID
	DB       wsm.DB
	Git      gitclient.Git
	Accounts account.Resolver
	// PullOwners is the GitHub owner of each account root: a workspace's
	// `#<number>` references link into its repository under the owner of the
	// account its directory is routed to (bindPullTarget).
	PullOwners pullrefs.Owners
	Queue      promptqueue.Queue
	// TurnStops is the queue's part in a turn stop (the interrupt verb): it
	// withdraws the accepted turn a stop lands on while the session is still
	// coming up, and orders a kill behind its turn's start.
	TurnStops promptqueue.TurnStops
	Merge     merge.Orchestrator
	Rollout   rollout.Controller
	Drain     drain.Controller
	Health    health.Reporter
	// Derived tells a created, landed or closed workspace's sources about it.
	Derived DerivedReporter
	Feed    feed.Resolver
	Footer  footer.Resolver
	// StandingFinishes is told each workspace whose standing finish request was
	// just registered, so it judges the request again on its own loop
	// (StandingFinishes.Reconsider).
	StandingFinishes FinishRequestReporter
	Topbar           topbar.Resolver
	Sidebar          sidebar.Resolver
	Host             HostRelay
	// Watcher is the Watcher service's passthrough: the follows an owned
	// link derives, a create's Slack subscription, and a link's
	// subscriptions for the links view (watcherpass.Client).
	Watcher WatcherFollows
	// Banners raises the desktop banner an agent notification earns.
	Banners Banners
	// Sessions brings sessions up and down; injected so the verbs do not own
	// the shim fleet.
	Sessions Sessions
	// Threads holds the learn chat threads' graphs, which a nuke deletes as
	// it deletes a git workspace's worktree and branch.
	Threads ThreadGraphs
	// ColdGateAnswers counts every cold gate answered, by the choice and how
	// the answer ended (runtimemetrics.Surface). Required.
	ColdGateAnswers ColdGateAnswerTelemetry
	// Browser opens a clicked link in the pinned external browser.
	Browser externalbrowser.Opener
	// Configuration is the Configuration Monitor: a verb serving a workspace
	// reports every unconfigured feature it meets through the workspace's
	// Gaps (configmonitor.Monitor.For). Required.
	Configuration unconfigured.Monitor
	// Lifecycle reads a repository's `.zettel/lifecycle.yaml` at every
	// create, for its creation stage. nil means the real filesystem
	// (lifecycleconfig.OnDisk).
	Lifecycle lifecycleconfig.Files
	// HookRunner runs a creation stage's script hooks. Required.
	HookRunner merge.HookScriptRunner
	// StateDir is the state root, among whose merge queue logs a creation
	// script hook keeps its output (merge.LifecycleLogPath). Required.
	StateDir string
	// Headless is the daemon's own one-shot vendor run. A create that supplies
	// no name asks it for one, and the links a response names are titled by
	// it (linktitles.go). nil is a build with no such calls at all, which
	// REFUSES an unnamed create rather than inventing a name, and stores no
	// response link rather than labeling it with its host.
	Headless headless.Runner
	// PromptsDir is where RequestCommandSupport reads its brief at use time.
	// It is also the daemon's own prompt CORPUS, which is the one-shot policy
	// of exactly one repository: the one the daemon's checkout lives in.
	PromptsDir string
	// CheckoutRoot is the Zettel module checkout the daemon was deployed
	// from. It is what decides whether a repository's one-shot policy is the
	// corpus or the repository's own `.zettel/prompts`.
	CheckoutRoot string
	// HomeDir is the user's home directory, absolute: a feed link's leading
	// `~` expands to it (resolveFeedLink).
	HomeDir string
	// LibraryDir is the directory of the user's own documents, absolute, which
	// holds the chat threads (ThreadsDir).
	LibraryDir string
	// MultiRepoRoot is the tree a WORK project is made under: the daemon's
	// $MULTI_REPO_ROOT, the same value the account resolver routes a
	// workspace to the work account by, so a project made under it runs under
	// the work account. Empty when the daemon was launched without one, which
	// CreateProject refuses for a work project (multi_repo_root_unset).
	MultiRepoRoot string
	// Policy probes a repository's policy directory. nil means the real
	// filesystem (prompts.OnDisk).
	Policy prompts.Files
	Log    dlog.Surfaces

	// Shim resolves the narrow slice of a workspace's shim client the verbs
	// drive directly: the interrupt verbs, the permission and question
	// answers, and the forced session kill. Injected so the verbs do not own
	// the shim fleet.
	Shim ShimFunc
	// Freeness answers what is running in a workspace, which is what the close
	// verb's quiet requirement and the interrupt verb's confirm challenge are
	// judged from.
	Freeness FreenessFunc
	// Ownership answers whether this daemon still serves a workspace, so a
	// verb refuses an unowned workspace mid-handover rather than acting on it.
	Ownership Ownership
	// StandDowns stands down the session of a workspace whose repository
	// section or subsection the user collapsed (drain.Controller.StandDownFolded).
	StandDowns StandDowns
	// CacheLapses holds a backlogged workspace's keep-alives and stands its
	// session down once its cache lapses (cachelapse.Keeper).
	CacheLapses CacheLapses
	// Summaries keeps every workspace's summary (wssummary.Keeper): it draws
	// a workspace's stored summary at its registration, records the one its
	// agent sets, and asks a workspace that has none for one.
	Summaries Summaries
	// Cards answers what the daemon SERVED for a permission ask, a question
	// batch or a cold gate. Every answer verb echoes against it: an answer
	// that does not match what was served is refused, never forwarded.
	Cards Cards
	// ReadEffortSettings reads a config root's persisted effort level. It is a
	// function so the read is faked in tests; nil means
	// claudesettings.ReadEffort.
	ReadEffortSettings func(configDir string) (claudesettings.Effort, error)
	// LoadPrompt reads one brief from the prompts directory at use time. It is
	// a function so the read is faked in tests; nil means prompts.Load.
	LoadPrompt PromptLoader
	// SplicePrompt substitutes a brief's placeholders. It is a function for the
	// same reason LoadPrompt is; nil means the brief's own Splice.
	SplicePrompt PromptSplicer
	// Now supplies the instants the verbs stamp. nil means time.Now.
	Now func() time.Time
	// RestartStopBound bounds the restart's forced end of the running turn.
	// Zero means DefaultRestartStopBound, where the sizing is stated; it is a
	// field so the overrun is exercised without waiting the real bound out.
	RestartStopBound time.Duration
	// Creates is the create gate every create holds a ticket from for its
	// whole run (creategate). Required.
	Creates *creategate.Gate
	// OwedWorktrees is woken after every roster publish, which follows any
	// write: one that made a space made its lead, which owes its worktree
	// (internal/owedworktrees). REQUIRED.
	OwedWorktrees OwedWorktreeWaker
	// WorktreeBound bounds a create's worktree step. Zero means
	// DefaultWorktreeBound, where the sizing is stated; it is a field so the
	// overrun is exercised without waiting the real bound out.
	WorktreeBound time.Duration
	// Network decides whether a naming call failed because the network is
	// down, and answers the latch a held create resumes on (netstate).
	// Required.
	Network Network
	// TurnEnds answers the latch a create held for its requester's turn
	// resumes on (turnlatch). Required.
	TurnEnds TurnEnds
	// CreateProgressFor answers the reporter of a held create's op, for a
	// create a previous daemon held. Required.
	CreateProgressFor func(opID string) CreateProgress
	// Lifetime is the daemon's: a held create's wait for the network, and its
	// resumed attempt, end with it. Required.
	Lifetime context.Context
}

// Network is the daemon's network state (netstate.Monitor), as a create asks
// it.
type Network interface {
	// Classify decides whether a failure whose own account is WORDS was the
	// network's.
	Classify(ctx context.Context, words string) netstate.Verdict
	// Standing answers whether an outage is already standing, without asking
	// the network anything (netstate.Monitor.Standing).
	Standing() (netstate.Verdict, bool)
	// Restored answers the latch closed when the network is next restored.
	Restored() <-chan struct{}
}

// TurnEnds answers latches on workspaces' turn ends (turnlatch.Latches).
type TurnEnds interface {
	// Next answers a latch closed when a turn of WS next ends, or when WS
	// closes.
	Next(ws ids.WorkspaceID) <-chan struct{}
}

// CacheLapses is the backlogged workspaces' cache keeper (cachelapse.Keeper),
// told of every hide and show once it is recorded, and of every cold gate
// answered before its re-open starts, so the session the answer brings up
// owes no keep-alive until its next turn ends.
type CacheLapses interface {
	VisibilityChanged(ws ids.WorkspaceID)
	ColdGateAnswered(ctx context.Context, ws ids.WorkspaceID) error
	// ConversationSwitched is a queue-bypass switch of WS's conversations,
	// its clocks already swapped on the record (wsm.SwapParkedConversation):
	// both conversations' beats are timed afresh from their own clocks.
	ConversationSwitched(ws ids.WorkspaceID)
	// RemoteControlChanged is WS's remote-control mode changed, already
	// recorded: a session the mode kept up is given its stand-down owner
	// again, and one it now keeps up is left up.
	RemoteControlChanged(ws ids.WorkspaceID)
}

// Summaries keeps every workspace's summary (wssummary.Keeper).
type Summaries interface {
	// Restore draws the workspace's stored summary. Registration is the one
	// edge every workspace passes, so a restarted daemon draws it at once.
	Restore(ctx context.Context, ws ids.WorkspaceID) error
	// Set records the summary the workspace's agent set and draws it.
	Set(ctx context.Context, ws ids.WorkspaceID, summary wsm.WorkspaceSummary) error
	// SetActivity records the activity the workspace's agent set.
	SetActivity(ctx context.Context, ws ids.WorkspaceID, activity string) error
	// OwedNote answers the note a prompt closes with while the workspace has
	// no summary, and false while one stands.
	OwedNote(ctx context.Context, ws ids.WorkspaceID) (string, bool, error)
}

// StandDowns stands a withheld workspace's session down as the idle sweep
// does, never under a turn. drain.Controller is the production one.
type StandDowns interface {
	// StandDownFolded stands down a workspace a collapse folded, once the
	// fold's delay after the latest such collapse is over.
	StandDownFolded(ws ids.WorkspaceID)
}

// PromptLoader reads one brief by name from a prompts directory at use time.
type PromptLoader func(dir, name string) (prompts.Prompt, error)

// PromptSplicer substitutes values into a loaded brief's placeholders. A value
// for an unknown placeholder, or a placeholder with no value, is an error: a
// brief is never sent with a hole in it.
type PromptSplicer func(prompt prompts.Prompt, values map[string]string) (string, error)

// ShimFunc resolves a workspace's live shim surface, reporting false when the
// workspace has no live session.
type ShimFunc func(ws ids.WorkspaceID) (Shim, bool)

// Shim is the slice of the shim client the verbs drive directly. Keeping it
// narrow is what lets every verb be tested against a fake instead of a whole
// shim process.
type Shim interface {
	// KillTurn interrupts the open turn, forced when the confirm challenge was
	// answered. commandedBy is HOW the person commanded the stop, relayed as
	// KillTurnRequest.commanded_by; nil states none.
	KillTurn(ctx context.Context, turn ids.TurnID, force bool, commandedBy *conversationv1.AgentInterruptedByUser) error
	// RollBackSession rewinds the vendor conversation to just before the first
	// of TURNS, answering the paths a files restore changed back; a refusal is
	// a *ShimRefusal naming its arm, the vendor's words as its detail.
	RollBackSession(ctx context.Context, turns []ids.TurnID, restoreFiles bool) ([]string, error)
	// StopAgent sends UpdateAgent.stop to one detached subagent.
	StopAgent(ctx context.Context, agent *conversationv1.AgentId) error
	// StopBash stops one detached shell.
	StopBash(ctx context.Context, work *conversationv1.DetachedWorkId) error
	// Answer delivers a permission verdict or a question answer to one agent
	// through UpdateAgent.answer.
	Answer(ctx context.Context, agent *conversationv1.AgentId, answer *conversationv1.AgentAnswer) error
	// KillSession ends the session, forced when the caller says so.
	KillSession(ctx context.Context, force bool) error
	// ReadTranscripts answers every vendor conversation filed under the
	// workspace's own directory, as the shim read them. The WHOLE response
	// travels, because its failure arms carry evidence no arm name holds.
	ReadTranscripts(ctx context.Context) (*shimv1.ReadTranscriptsResponse, error)
	// StandDown arms the shim client's stand-down latch for a teardown THIS
	// DAEMON is ordering, answering whether it was armed.
	//
	// Every verb here that ends a session asks the shim first and stops the
	// process afterwards whatever the answer, so the escalation — the stop
	// after a kill that did not answer — is itself part of the ordered
	// teardown. The one exception is an unforced KillSession the shim refused
	// over live work, which stops nothing (Fleet.KillSession) and so arms
	// nothing before its ask. The
	// latch has to be armed BEFORE it, or the exit and the redial that follow
	// read a departure this daemon ordered as one that happened to it.
	StandDown() bool
}

// ColdResume is the resume a cold-gate answer re-opens with: the conversation
// to resume and the remediation the user chose. It is what Sessions.ResumeCold
// takes, because the re-open is a SESSION BRING-UP and not a bare shim call:
// the same watcher, facts and host view a cold start installs are owed here.
type ColdResume struct {
	// VendorSessionID is the conversation being resumed.
	VendorSessionID string
	// Remediation is the answered gate's choice.
	Remediation *conversationv1.SessionColdRemediation
	// OnPhase is called for every compaction phase the SHIM relays while the
	// remediated re-open runs, in order, on the caller's behalf.
	//
	// WHY A CALLBACK AND NOT A SINK. The compaction the gate's `compact`
	// remediation spends happens INSIDE StartSession, before any session
	// watcher exists to carry its frames, so the fleet opens a watch of its
	// own for the duration and hands the phases back to the verb that is
	// drawing them. The verb owns the surface; the fleet owns the stream.
	// Nil is legal and means nobody is watching.
	OnPhase func(*conversationv1.SessionCompactionProgress)
}

// FreenessFunc answers what is running in one workspace. The bool is false
// when the workspace has no live session, in which case nothing is running.
type FreenessFunc func(ws ids.WorkspaceID) (Running, bool)

// Running is what a workspace currently has in flight, as the session watcher
// answers it.
type Running struct {
	// Turn is the open turn, nil when none is.
	Turn *ids.TurnID
	// LiveWork is the detached work still live.
	LiveWork sessionwatcher.LiveWorkSet
}

// Standing is whether this daemon still serves a workspace.
type Standing int

// The standings. Anything but StandingOwned refuses every per-workspace verb:
// acting on a workspace this daemon does not serve would race the daemon that
// does.
const (
	// StandingOwned is a workspace this daemon serves.
	StandingOwned Standing = iota
	// StandingTransferringAway is a workspace handed to a successor.
	StandingTransferringAway
	// StandingNotYetAdopted is a workspace a joining daemon has not adopted.
	StandingNotYetAdopted
)

// Ownership answers a workspace's serving standing. It is an interface so the
// rollout controller owns the truth and the verbs only consult it.
type Ownership interface {
	// Standing reports whether this daemon serves the workspace.
	Standing(ctx context.Context, ws ids.WorkspaceID) (Standing, error)
	// AwaitAdopted waits, within the rollout's adoption bound, until the
	// workspace's standing is no longer StandingNotYetAdopted, and answers
	// the standing it reached. A bound that fires is the rollout's ERROR,
	// and the error is returned with the standing.
	AwaitAdopted(ctx context.Context, ws ids.WorkspaceID) (Standing, error)
	// Created records that this daemon minted the workspace, which makes it
	// owned here from its creation, whatever rollout is in flight.
	Created(ws ids.WorkspaceID)
}

// Cards is what the daemon SERVED for the asks the answer verbs echo against.
// The feed resolver is its owner; the verbs only read it.
type Cards interface {
	// Permission answers the served permission ask, false when nothing with
	// that id is standing.
	Permission(ws ids.WorkspaceID, id *conversationv1.AgentPermissionId) (ServedPermission, bool)
	// Question answers the served question batch, false when nothing with that
	// id is standing.
	Question(ws ids.WorkspaceID, id *conversationv1.AgentQuestionId) (ServedQuestion, bool)
	// EditQuestionDraft applies one edit to a standing question batch's
	// draft, where the feed resolver holds it (feed.Resolver.EditQuestionDraft).
	EditQuestionDraft(ws ids.WorkspaceID, ask string, edit feed.QuestionEdit) (feed.QuestionDraftOutcome, error)
	// ReleaseQuestionDelivery frees a claimed batch whose delivery failed.
	ReleaseQuestionDelivery(ws ids.WorkspaceID, ask string)
	// StandingAsk answers the oldest ask standing on the addressed feed.
	StandingAsk(ws ids.WorkspaceID, target *feedid.Ref) (feed.StandingAsk, bool)
	// AbandonRefusedAsk settles, as abandoned, a card the shim refused an
	// answer to `no_open_ask`, when the views still stand it: the session
	// that posed it is gone. It reports whether a standing card was settled.
	AbandonRefusedAsk(ws ids.WorkspaceID, kind sessionwatcher.AskKind, id string) bool
	// ColdGate answers the standing cold gate's served menu, false when no
	// gate stands.
	ColdGate(ws ids.WorkspaceID) (ServedColdGate, bool)
	// TakeColdGate spends the gate standing for the conversation
	// VENDORSESSIONID, answering whether this caller took it. The check and
	// the removal are one step, so of two answers racing for one gate exactly
	// one spends it; a gate left behind would re-open the session again on
	// every replayed click.
	TakeColdGate(ws ids.WorkspaceID, vendorSessionID string) bool
	// EndColdGate retires a TAKEN gate once its remediation brought the
	// session back, so a prompt is no longer refused by the gate's name.
	EndColdGate(ws ids.WorkspaceID, vendorSessionID string)
	// ReraiseColdGate stands the gate for VENDORSESSIONID again from the cold
	// facts it was first raised with, answering false when those are gone.
	ReraiseColdGate(ws ids.WorkspaceID, vendorSessionID string) bool
	// PermissionModes answers EXACTLY the switchable set the topbar's picker
	// served, false when the workspace has served no picker. SetPermissionMode
	// validates against it, because the daemon accepts only what it offered.
	PermissionModes(ws ids.WorkspaceID) ([]string, bool)
	// EffortLevels answers exactly the levels the topbar's effort selector
	// served for the selected model, false when it served none. SetEffort
	// validates against it.
	EffortLevels(ws ids.WorkspaceID) ([]conversationv1.AgentEffortLevel, bool)
	// Models answers exactly the model catalog the topbar's selector served,
	// reporting false when none has been served. SetModel validates against
	// it: the daemon accepts only the tokens it offered.
	Models(ws ids.WorkspaceID) ([]string, bool)
}

// ServedPermission is one served permission ask: who asked, and whether a
// standing grant was OFFERED. allow_standing without an offer is refused.
type ServedPermission struct {
	// Agent is the agent that asked, which is where the answer is delivered.
	Agent *conversationv1.AgentId
	// StandingFor is the standing grant the ask offered, nil when none was.
	StandingFor *conversationv1.AgentPermissionStanding
}

// ServedQuestion is one served question batch: who asked, and exactly what was
// offered, which is what an answer is validated against.
type ServedQuestion struct {
	// Agent is the agent that asked.
	Agent *conversationv1.AgentId
	// Batch is the batch exactly as served.
	Batch *conversationv1.AgentQuestionBatch
}

// ServedColdGate is the standing gate's served menu. A remediation naming a
// model or scope outside it is refused.
type ServedColdGate struct {
	// VendorSessionID is the conversation the gate parked.
	VendorSessionID string
	// Detail is the gate's own account of what was refused cold — the SAME
	// sentence the footer's cold-gate line carries, composed once at the raise
	// so the strip, the gate card and a prompt's `cold_gate` refusal cannot
	// give three accounts of one gate.
	Detail string
	// Compact is the compact menu the gate served, nil when the session's
	// account is not offered compaction; a compact answer to such a gate is
	// refused.
	Compact *ServedColdGateCompact
}

// ServedColdGateCompact is the compact menu a standing gate served.
type ServedColdGateCompact struct {
	// Models are the models the compact menu served.
	Models []*conversationv1.AgentModel
	// Scopes are the compaction scopes the menu served.
	Scopes []conversationv1.SessionCompactScope
}

// Sessions is the slice of the session fleet the verbs drive.
type Sessions interface {
	// Start brings a workspace's session up, spawning and starting it.
	Start(ctx context.Context, ws ids.WorkspaceID) error
	// StartRebound brings a workspace's session up after a
	// BindWorkspaceSession has pointed it at a DIFFERENT conversation, and
	// says so on the resume. It is the ONE start that does: the shim's book
	// for the workspace is the conversation's identity, and only a bind may
	// move it. BindSession is its only caller; everything else calls Start and
	// stays a plain resume.
	StartRebound(ctx context.Context, ws ids.WorkspaceID) error
	// Stop ends a workspace's session, forced or graceful.
	Stop(ctx context.Context, ws ids.WorkspaceID, force bool) error
	// ProbeForkPoint answers whether a fork of PARENT taken now could be
	// made (Fleet.ProbeForkPoint): nil, or why not, ErrForkNothingFinished
	// for a parent still in its conversation's first turn.
	ProbeForkPoint(ctx context.Context, log dlog.Logger, parent ids.WorkspaceID) error
	// StandingDown reports whether this daemon has begun standing down, when
	// it starts no session (shimclient.ErrStandingDown). A caller that answers
	// before its start runs reads it to refuse up front.
	StandingDown() bool
	// Live reports whether the workspace has nothing for a start to do: a
	// session runs on its shim, or a cold gate parks it.
	Live(ws ids.WorkspaceID) bool
	// ReconcileLiveTerminal retires the workspace's terminal session record
	// when a session is live for it, the check and the write one step, and
	// answers whether it was live.
	ReconcileLiveTerminal(ctx context.Context, log dlog.Logger, operation string, ws ids.WorkspaceID) (bool, error)
	// Held reports whether a shim is held for the workspace, a session on it
	// or not: what a teardown has to stand down.
	Held(ws ids.WorkspaceID) bool
	// FenceStarts fences the workspace's starts for a forget: none begins,
	// the one under way is ended, and it returns once that one has returned,
	// answering the fence's release (Fleet.FenceStarts).
	FenceStarts(ctx context.Context, ws ids.WorkspaceID) (release func(), err error)
	// SetEffort asks the workspace's shim for an effort level and, once it
	// confirms, states the level in effect to the topbar.
	SetEffort(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, level conversationv1.AgentEffortLevel) error
	// SwitchEffort switches the workspace's live session to an effort level
	// off the caller's goroutine and answers at once: the shim holds a switch
	// asked mid-turn until the turn ends (Fleet.SwitchEffort).
	SwitchEffort(log dlog.Logger, ws ids.WorkspaceID, level conversationv1.AgentEffortLevel)
	// SwitchAutoCompaction switches the workspace's live session's own
	// compaction off or on, off the caller's goroutine
	// (Fleet.SwitchAutoCompaction).
	SwitchAutoCompaction(log dlog.Logger, ws ids.WorkspaceID, off bool)
	// SetRemoteControl records the remote-control mode a change leaves on the
	// workspace, states it to the topbar, and puts it in force on the live
	// shim; no shim holding a session is the no_session refusal.
	SetRemoteControl(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, change wsm.RemoteControlChange) (bool, error)
	// RestateRemoteControl states the remote-control mode the store reads
	// after a queue bypass TRANSITION to the topbar and puts it in force on
	// the live shim, logging and answering a failure.
	RestateRemoteControl(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, transition string) error
	// RetryVendorError asks the workspace's shim for its scheduled
	// vendor-error retry now.
	RetryVendorError(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID) (*shimv1.RetryVendorErrorNowResponse, error)
	// ResumeCold re-opens a session parked behind a standing cold gate,
	// carrying the chosen remediation, and completes the SAME bring-up a cold
	// start does: the session facts recorded, the session watcher installed,
	// and the host view republished as live. An answered gate that stopped at
	// the shim call left the workspace with no watcher at all, so the very
	// next prompt was refused `no_session`.
	ResumeCold(ctx context.Context, ws ids.WorkspaceID, resume ColdResume) error
	// ResumeColdDetached is ResumeCold OFF the caller's goroutine, reporting
	// the outcome to `done` with the context it ran under. It is what an
	// answered cold gate uses: the answer is acknowledged at once and the
	// remediation it starts runs after (see Fleet.ResumeColdDetached).
	ResumeColdDetached(ws ids.WorkspaceID, resume ColdResume, done func(context.Context, error))
	// CancelVendorStart ends the vendor-start retry run in flight for the
	// workspace, if one is, and returns once the start it ran in has left. It
	// reports whether a run was ended. A restart calls it first so its own
	// bring-up begins a fresh run with the whole window.
	CancelVendorStart(ctx context.Context, ws ids.WorkspaceID) bool
	// SignedIn takes a completed sign-in for the workspace's account root and
	// answers whether a start the vendor rejected for the credential must now
	// be retried (Fleet.SignedIn). A standing cold gate is never re-spent: its
	// notice leaves and it answers false.
	SignedIn(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID) bool
}

// New builds the verbs. Every collaborator a verb reaches is required: a verb
// that silently skipped a missing collaborator would answer success for work
// it never did.
func New(deps Deps) (Verbs, error) {
	missing := func(what string) error { return fmt.Errorf("workspace: %s is required", what) }
	switch {
	case deps.Instance == "":
		return nil, missing("this daemon's instance id")
	case deps.DB == nil:
		return nil, missing("a state client")
	case deps.ColdGateAnswers == nil:
		return nil, missing("the cold gate answers' telemetry")
	case deps.Configuration == nil:
		return nil, missing("the Configuration Monitor")
	case deps.Derived == nil:
		return nil, missing("a derived-workspace reporter")
	case deps.Git == nil:
		return nil, missing("a git client")
	case deps.Watcher == nil:
		return nil, missing("the Watcher's passthrough")
	case deps.Creates == nil:
		return nil, missing("the create gate")
	case deps.Network == nil:
		return nil, missing("the network state")
	case deps.TurnEnds == nil:
		return nil, missing("the turn-end latches")
	case deps.CreateProgressFor == nil:
		return nil, missing("a held create's progress reporters")
	case deps.Lifetime == nil:
		return nil, missing("the daemon's lifetime")
	case deps.Accounts == nil:
		return nil, missing("an account resolver")
	case deps.PullOwners == nil:
		return nil, missing("the GitHub owner of each account root")
	case deps.Queue == nil:
		return nil, missing("a prompt queue")
	case deps.TurnStops == nil:
		return nil, missing("a turn-stop queue")
	case deps.Merge == nil:
		return nil, missing("a merge orchestrator")
	case deps.Rollout == nil:
		return nil, missing("a rollout controller")
	case deps.Health == nil:
		return nil, missing("a health reporter")
	case deps.Feed == nil:
		return nil, missing("a feed resolver")
	case deps.Footer == nil:
		return nil, missing("a footer resolver")
	case deps.StandingFinishes == nil:
		return nil, missing("the standing finishes")
	case deps.Topbar == nil:
		return nil, missing("a topbar resolver")
	case deps.Sidebar == nil:
		return nil, missing("a sidebar resolver")
	case deps.Host == nil:
		return nil, missing("a host relay")
	case deps.Banners == nil:
		return nil, missing("a desktop notifier")
	case deps.Sessions == nil:
		return nil, missing("a session fleet")
	case deps.Threads == nil:
		return nil, missing("the threads' graphs")
	case deps.Shim == nil:
		return nil, missing("a shim resolver")
	case deps.Freeness == nil:
		return nil, missing("a freeness probe")
	case deps.Ownership == nil:
		return nil, missing("an ownership probe")
	case deps.StandDowns == nil:
		return nil, missing("a withheld workspace's stand-down")
	case deps.CacheLapses == nil:
		return nil, missing("the backlogged workspaces' cache keeper")
	case deps.Summaries == nil:
		return nil, missing("a summary restorer")
	case deps.HookRunner == nil:
		return nil, missing("a hook script runner")
	case deps.StateDir == "":
		return nil, missing("a state directory")
	case deps.Cards == nil:
		return nil, missing("a served-card store")
	case deps.PromptsDir == "":
		return nil, missing("a prompts directory")
	case deps.CheckoutRoot == "":
		return nil, missing("a checkout root")
	case !filepath.IsAbs(deps.HomeDir):
		return nil, missing("an absolute home directory")
	case !filepath.IsAbs(deps.LibraryDir):
		return nil, missing("an absolute library directory")
	case deps.Log == nil:
		return nil, missing("log surfaces")
	case deps.OwedWorktrees == nil:
		return nil, missing("the owed worktrees' maker")
	}
	load := deps.LoadPrompt
	if load == nil {
		load = prompts.Load
	}
	splice := deps.SplicePrompt
	if splice == nil {
		splice = func(prompt prompts.Prompt, values map[string]string) (string, error) {
			return prompt.Splice(values)
		}
	}
	now := deps.Now
	if now == nil {
		now = time.Now
	}
	if deps.Policy == nil {
		deps.Policy = prompts.OnDisk{}
	}
	if deps.Lifecycle == nil {
		deps.Lifecycle = lifecycleconfig.OnDisk{}
	}
	if deps.ReadEffortSettings == nil {
		deps.ReadEffortSettings = claudesettings.ReadEffort
	}
	stopBound := deps.RestartStopBound
	if stopBound <= 0 {
		stopBound = DefaultRestartStopBound
	}
	worktreeBound := deps.WorktreeBound
	if worktreeBound <= 0 {
		worktreeBound = DefaultWorktreeBound
	}
	return &verbs{deps: deps, load: load, splice: splice, now: now, mintSelection: wsm.NewSelectionID, restartStopBound: stopBound, worktreeBound: worktreeBound}, nil
}

// ThreadGraphs is where the learn chat threads' graphs live (the chat
// service, over learn).
type ThreadGraphs interface {
	// Delete destroys one thread's graph and forgets what is held of it,
	// recording its own failure.
	Delete(ctx context.Context, thread ids.WorkspaceID) error
	// Open loads one thread and keeps it current, so it is named and its
	// questions abbreviated whether or not anything watches it, recording
	// its own failure.
	Open(ctx context.Context, thread ids.WorkspaceID) error
}

// SelectionHistory says what a select does to the durable selection history
// (wsm.Workspace.LastSelectedAt, the roster row's last-selected instant).
type SelectionHistory int

const (
	// RecordSelection stamps the selection instant: the user chose the
	// workspace.
	RecordSelection SelectionHistory = iota
	// KeepSelectionHistory leaves the instant standing: the switch is a step
	// of Emacs's walk through the selection history (zettel.v1
	// SelectWorkspaceRequest.keep_selection_history), which must not reorder
	// the history it walks.
	KeepSelectionHistory
)

// write is the store write the history asks for.
func (h SelectionHistory) write() wsm.SelectionWrite {
	switch h {
	case RecordSelection:
		return wsm.SelectRecording
	case KeepSelectionHistory:
		return wsm.SelectKeepingHistory
	}
	panic(fmt.Sprintf("workspace: unknown selection history %d", int(h)))
}

// Switch is what the user's switch states about one select.
type Switch struct {
	// History says what the select does to the selection history.
	History SelectionHistory
	// StartedAt is when the user's switch began (zettel.v1
	// SelectWorkspaceRequest.switch_started_at_ms), nil when the request
	// carried none.
	StartedAt *time.Time
	// NarrowKeys is a shift-click's ask to narrow the number keys to the
	// selected space whatever they are narrowed to now (zettel.v1
	// SelectWorkspaceRequest.narrow_keys); unset, the select narrows by the
	// selection's one rule (sidebar.Resolver.KeysNarrowedAfter).
	NarrowKeys bool
	// Rollback, when set, makes the select the editor's taking back of a
	// selection it could not show (zettel.v1 SelectWorkspaceRequest.rollback):
	// it applies only while Rollback.Unshown is still current.
	Rollback *Rollback
}

// Rollback is the editor's report that it could not show the selected
// workspace Unshown, for Cause; the select it rides on puts the selection back
// on the workspace the editor shows.
type Rollback struct {
	// Unshown is the workspace the roster selected and the editor could not show.
	Unshown ids.WorkspaceID
	// Cause says why, for the record ("no_perspective", or the switch's error).
	Cause string
}

// String names the history for the log.
func (h SelectionHistory) String() string {
	switch h {
	case RecordSelection:
		return "record"
	case KeepSelectionHistory:
		return "keep"
	}
	panic(fmt.Sprintf("workspace: unknown SelectionHistory %d", int(h)))
}

// FinishRequestReporter is told a workspace whose standing finish request
// must be judged again (StandingFinishes implements it). It only appends.
type FinishRequestReporter interface {
	Reconsider(ws ids.WorkspaceID)
}
