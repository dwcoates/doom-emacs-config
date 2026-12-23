package workspace

import (
	"context"
	"fmt"
	"sync"
	"time"

	"zettel/logging/logsite"
	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"

	"zettel/daemon/internal/ctxend"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/keyedmutex"
	"zettel/daemon/internal/promptqueue"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/wsm"
)

// The operation names this package's records carry, one per verb.
const (
	opResolve          = "daemon.workspace.resolve"
	opRoster           = "daemon.workspace.roster"
	opRegister         = "daemon.workspace.register"
	opCreate           = "daemon.workspace.create"
	opCommandSupport   = "daemon.workspace.request_command_support"
	opOpen             = "daemon.workspace.open"
	opFinish           = "daemon.workspace.finish"
	opKill             = "daemon.workspace.kill"
	opRestart          = "daemon.workspace.restart"
	opSelect           = "daemon.workspace.select"
	opFollowSelected   = "daemon.workspace.follow_selection"
	opInteraction      = "daemon.workspace.interaction"
	opSetPriority      = "daemon.workspace.set_priority"
	opChangeLinks      = "daemon.workspace.change_links"
	opRepublishLinks   = "daemon.workspace.republish_links"
	opAddResponseLinks = "daemon.workspace.add_response_links"
	opSetName          = "daemon.workspace.set_name"
	opSetBacklogged    = "daemon.workspace.set_backlogged"
	opSwap             = "daemon.workspace.swap"
	opMove             = "daemon.workspace.move"
	opCreateTask       = "daemon.workspace.create_task"
	opUpdateTask       = "daemon.workspace.update_task"
	opAssignTask       = "daemon.workspace.assign_task"
	opColdGate         = "daemon.workspace.answer_cold_gate"
	opSetModel         = "daemon.workspace.set_model"
	opSetMode          = "daemon.workspace.set_permission_mode"
	opInterrupt        = "daemon.workspace.interrupt"
	opAnswerPerm       = "daemon.workspace.answer_permission"
	opAnswerQuestion   = "daemon.workspace.answer_question"
	opOpenExternal     = "daemon.workspace.open_external"
	opOpenInEditor     = "daemon.workspace.open_in_editor"
	opBringUp          = "daemon.workspace.bring_up"
	opSelectAccount    = "daemon.workspace.select_account"
)

// verbs is the whole verb surface. It holds no FACTS: every fact it reads is
// WSM's or a resolver's, so two verbs racing cannot disagree about a workspace.
// What it does hold is coordination: the selection lock and the revival
// flights, which order concurrent verbs without remembering anything.
type verbs struct {
	deps   Deps
	load   PromptLoader
	splice PromptSplicer
	now    func() time.Time
	// restartStopBound bounds the restart's forced end of the running turn;
	// see DefaultRestartStopBound.
	restartStopBound time.Duration
	// worktreeBound bounds a create's worktree step; see DefaultWorktreeBound.
	worktreeBound time.Duration

	// selection serializes Select's selection section — the store's write
	// through the roster push — and EVERY WHOLE REGISTRY INSTALL
	// (installRegistry), so two concurrent selects land whole, one after the
	// other, a registry read before a select's write is never installed after
	// that select's push, and WSM's current and the roster's selection can
	// never be left naming different workspaces. The registry READ is not
	// made under it: selectEpoch tells an install whether a select landed
	// while it read.
	selection sync.Mutex
	// selectEpoch counts every selection this daemon has written or followed;
	// guarded by selection.
	selectEpoch uint64
	// mintSelection mints each select's id (wsm.NewSelectionID).
	mintSelection func() string
	// names are the workspace names claimed in this process (mergenames.go).
	names nameClaims
	// pending is the pending-create set: every create running or held for
	// the network, keyed by its normalized request (pendingcreates.go).
	pending pendingCreates
	// createFailureReports counts the failed-create reports still being
	// delivered (createfailed.go), so whoever must know they are done waits
	// for them rather than for a record to appear.
	createFailureReports sync.WaitGroup
	// signInRestarts counts the restarts a completed sign-in started
	// (OnSignedIn) that have not yet finished.
	signInRestarts sync.WaitGroup
	// threadOpens counts the boot's thread opens still running
	// (OpenThreads).
	threadOpens sync.WaitGroup
	// stopped holds the workspaces whose turn the user stopped and whom no
	// user prompt has followed yet (standings.go TakeBackOneShot).
	stopped sync.Map
	// dirGates serialize, per workspace, every step that finds its directory
	// gone and brings it back: an Open, and the missing-directory settle
	// (SettleMissingDirectory). Each is held across the whole step, so a
	// second step never finds a directory the first is still restoring, and
	// never answers before the first has bound the restored workspace's
	// views (open.go). A finish holds it from just before its record until
	// its worktree is gone (finish.go leaveTreeBehind), so no step acts on a
	// tree that is being removed.
	dirGates keyedmutex.Set[ids.WorkspaceID]
	// repoTreeRemovals serialize, per repository directory, the removals of
	// finished workspaces' worktrees (linkedtree.go removeLinkedTree).
	repoTreeRemovals keyedmutex.Set[string]
	// treeRemovals counts the finished workspaces whose worktree is still
	// being removed (finish.go leaveTreeBehind), so whoever must know a
	// removal is done waits for it.
	treeRemovals sync.WaitGroup
	// intakeHandoffs makes a card's question handed to its open intake
	// workspace and that intake's retirement one after the other (intake.go
	// AskAboutCard, retireIntake).
	intakeHandoffs sync.Mutex
}

// load resolves one workspace's durable record and its own logger. A REGISTERED
// WORKSPACE ALWAYS RESOLVES TO A SINK: when its directory cannot host one — a
// scratch path, a worktree that has been deleted — the records go centrally
// with the workspace named on them, and the verb still runs. Failing the verb
// on its own logging turned every per-workspace rpc on such a workspace into an
// internal error in place of the verb's own answer.
func (v *verbs) record(ctx context.Context, rpc string, ws ids.WorkspaceID) (wsm.Workspace, dlog.Logger, error) {
	global := v.deps.Log.Global().With(dlog.Context{"workspace": string(ws)})
	record, err := v.deps.DB.Workspace(ctx, ws)
	if err != nil {
		return wsm.Workspace{}, nil, refuse(global, rpc, ArmUnknownWorkspace,
			fmt.Sprintf("no workspace %q is registered", ws), true)
	}
	log := v.deps.Log.WorkspaceOrCentral(record.Dir)
	return record, log.With(dlog.Context{"workspace": string(ws)}), nil
}

// owned resolves a workspace AND refuses it when this daemon does not serve it.
// Every per-workspace verb goes through here: acting on a workspace mid-handover
// would race the daemon that owns it.
func (v *verbs) owned(ctx context.Context, rpc string, ws ids.WorkspaceID) (wsm.Workspace, dlog.Logger, error) {
	record, log, err := v.record(ctx, rpc, ws)
	if err != nil {
		return wsm.Workspace{}, nil, err
	}
	standing, err := v.deps.Ownership.Standing(ctx, ws)
	if err != nil {
		log.Error(rpc, "could not determine the serving standing", dlog.Context{"cause": err.Error()})
		return wsm.Workspace{}, nil, fmt.Errorf("workspace %q: serving standing: %w", ws, err)
	}
	switch standing {
	case StandingOwned:
		log.Debug(rpc, "this daemon serves the workspace", dlog.Context{"standing": "owned"})
		return record, log, nil
	case StandingTransferringAway:
		return wsm.Workspace{}, nil, refuse(log, rpc, ArmTransferringAway,
			fmt.Sprintf("workspace %q has been handed to a successor daemon", ws), false)
	case StandingNotYetAdopted:
		return wsm.Workspace{}, nil, refuse(log, rpc, ArmNotYetAdopted,
			fmt.Sprintf("workspace %q has not been adopted by this daemon yet", ws), false)
	default:
		return wsm.Workspace{}, nil, fmt.Errorf("workspace %q: unknown serving standing %d", ws, standing)
	}
}

// republishRegistry re-renders the roster from WSM. Every verb that changes a
// durable registry fact calls it, which is what keeps the roster from needing
// its own copy of the registry. A read that fails was recorded by
// readRegistry and installs nothing.
func (v *verbs) republishRegistry(ctx context.Context, log dlog.Logger, operation string) {
	_ = v.installRegistry(ctx, log, operation, func(reg sidebar.Registry) {
		v.deps.Sidebar.SetRegistry(reg)
		logRepublished(log, operation, reg)
	})
}

// RepublishRoster implements Verbs: republishRegistry, answering the read's
// failure, which readRegistry recorded.
func (v *verbs) RepublishRoster(ctx context.Context, cause string) error {
	log := v.deps.Log.Global().With(dlog.Context{"changed": cause})
	return v.installRegistry(ctx, log, opRepublishRoster, func(reg sidebar.Registry) {
		v.deps.Sidebar.SetRegistry(reg)
		logRepublished(log, opRepublishRoster, reg)
	})
}

// opRepublishRoster is RepublishRoster's operation.
const opRepublishRoster = "daemon.workspace.republish_roster"

// installRegistry reads the roster's registry from WSM and hands it to
// INSTALL. Every whole registry install goes through here. A read that fails
// is recorded by readRegistry, installs nothing, and is returned.
//
// THE READ HOLDS NO LOCK; THE INSTALL HOLDS THE SELECTION LOCK. The read
// walks every workspace row and its sessions (15-230ms with 86 tabs, on the
// store's one connection, 2026-11-09), and a select made meanwhile used to
// wait behind it. A select's store write and roster push (selectCurrent)
// take the selection lock and count the selection (selectEpoch), so an
// install finds, under that lock, whether a select landed after its read
// began. A read that did is never installed, since it may predate that
// select's write and would put the selection it left back on the roster: it
// is taken again, and only a read no select overtook is installed.
func (v *verbs) installRegistry(ctx context.Context, log dlog.Logger, operation string, install func(sidebar.Registry)) error {
	for {
		v.selection.Lock()
		epoch := v.selectEpoch
		v.selection.Unlock()
		reg, err := v.readRegistry(ctx, log, operation)
		if err != nil {
			return err
		}
		installed, overtaken := v.installUnlessOvertaken(epoch, reg, install)
		if installed {
			// A WRITE THAT MADE A SPACE MADE ITS LEAD, which owes its
			// worktree: every publish wakes the service that makes it.
			v.deps.OwedWorktrees.Wake()
			return nil
		}
		log.Debug(operation, "a select landed while the registry was read, so the read may predate its selection; it is taken again", dlog.Context{
			"read_from_epoch": epoch, "select_epoch": overtaken,
		})
	}
}

// installUnlessOvertaken installs REG under the selection lock unless a
// select landed since EPOCH, answering whether it installed and the epoch it
// found. THE LOCK IS RELEASED BY DEFER, so an install that panics (a roster
// invariant) leaves it free: a create's undo republishes the registry on its
// way out of that panic, and a lock the panic held made the undo wait forever.
func (v *verbs) installUnlessOvertaken(epoch uint64, reg sidebar.Registry, install func(sidebar.Registry)) (bool, uint64) {
	v.selection.Lock()
	defer v.selection.Unlock()
	if v.selectEpoch != epoch {
		return false, v.selectEpoch
	}
	install(reg)
	return true, epoch
}

// selected counts a selection this daemon wrote or followed (selectEpoch).
// Caller holds the selection lock.
func (v *verbs) selected() {
	v.selectEpoch++
}

// readRegistry reads the roster's registry from WSM. A read that fails is
// recorded here and returned; a cancelled context is this daemon going away
// and is recorded at info.
func (v *verbs) readRegistry(ctx context.Context, log dlog.Logger, operation string) (sidebar.Registry, error) {
	arrangement, err := v.deps.DB.ReadArrangement(ctx)
	if err != nil {
		// A CANCELLED CONTEXT IS THIS DAEMON GOING AWAY, not a read that
		// broke: the exit cancels the serving context under whatever was in
		// flight, and a roster nobody is left to receive is no loss. Every
		// other refusal keeps its ERROR. The precedent is the state client's
		// own read, which has always answered a cancellation at info.
		ctxend.Log(err, log, dlog.LevelInfo, operation, logsite.Msg("the roster read ended when its context was cancelled"),
			logsite.Msg("could not read the workspaces, repositories and subsections for the roster"), dlog.Context{"cause": err.Error()})
		return sidebar.Registry{}, fmt.Errorf("read the arrangement: %w", err)
	}
	tasks, err := v.deps.DB.Tasks(ctx)
	if err != nil {
		log.Error(operation, "could not list the tasks for the roster", dlog.Context{"cause": err.Error()})
		return sidebar.Registry{}, fmt.Errorf("list the tasks: %w", err)
	}
	current, err := v.deps.DB.Current(ctx)
	if err != nil {
		log.Error(operation, "could not read the current workspace for the roster", dlog.Context{"cause": err.Error()})
		return sidebar.Registry{}, fmt.Errorf("read the current workspace: %w", err)
	}
	view, err := v.deps.DB.SidebarView(ctx)
	if err != nil {
		log.Error(operation, "could not read the sidebar's view state for the roster", dlog.Context{"cause": err.Error()})
		return sidebar.Registry{}, fmt.Errorf("read the sidebar's view state: %w", err)
	}
	sessions, err := sessionRecords(ctx, v.deps.DB, arrangement.RosterWorkspaces())
	if err != nil {
		log.Error(operation, "could not read the session records for the roster", dlog.Context{"cause": err.Error()})
		return sidebar.Registry{}, fmt.Errorf("read the session records: %w", err)
	}
	return sidebarRegistry(log, arrangement, tasks, sessions, current, view), nil
}

// logRepublished records a registry republish.
//
// THE ROSTER REPUBLISH STANDS AT INFO. Every verb that reaches here has just
// changed the roster clients read — a select above all, whose switch otherwise
// left no trace in an info-level log. It is one concise line per discrete
// roster mutation, never a per-frame push, so it informs without spamming.
func logRepublished(log dlog.Logger, operation string, reg sidebar.Registry) {
	log.Info(operation, "republished the roster registry", dlog.Context{
		"workspaces": len(reg.Workspaces), "repositories": len(reg.Repositories), "subsections": len(reg.Subsections),
		"tasks": len(reg.Tasks), "sessions": len(reg.Sessions),
	})
}

// promptSubmission composes the queue submission for a daemon-born prompt: the
// workspace-creation origin, no bubble target. It exists so the create verb and
// the command-file ingress cannot spell the same submission differently.
func promptSubmission(ws ids.WorkspaceID, turn ids.TurnID, said *conversationv1.UserSaid) promptqueue.Submission {
	return daemonSubmission(ws, turn, said, conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_CREATED)
}

// daemonSubmission composes a daemon-born submission under a named origin.
// Every daemon-born prompt goes through here, so none of them can reach the
// queue without the required origin.
func daemonSubmission(ws ids.WorkspaceID, turn ids.TurnID, said *conversationv1.UserSaid, origin conversationv1.PromptOrigin) promptqueue.Submission {
	return promptqueue.Submission{WS: ws, Turn: turn, Said: said, Origin: origin}
}

// deferredBrief composes a daemon brief as a DEFERRED submission of ORIGIN,
// under a fresh turn: it never interjects a turn the session is running, it
// runs as the next turn, and it wakes an idle agent. Every brief the workspace
// verbs queue into a session they have just opened is composed here, so none
// of them can interrupt the work it lands beside.
func deferredBrief(ws ids.WorkspaceID, text string, origin conversationv1.PromptOrigin) promptqueue.Submission {
	submission := daemonSubmission(ws, wsm.NewTurnID(), SaidText(text), origin)
	submission.Delivery = wsm.DeliveryDeferred
	return submission
}

// queueDeferredBrief queues TEXT, a daemon brief of ORIGIN, as a deferred
// prompt to WS (deferredBrief) through queueBrief, answering the submission's
// turn and the queue's disposition. It is the one way these verbs tell a
// workspace something, so a brief can neither interrupt a running turn nor be
// taken for delivered when the queue refused it.
func (v *verbs) queueDeferredBrief(ctx context.Context, log dlog.Logger, op string, ws ids.WorkspaceID, text string, origin conversationv1.PromptOrigin, whose, what string) (ids.TurnID, promptqueue.Disposition, error) {
	submission := deferredBrief(ws, text, origin)
	disposition, err := v.queueBrief(ctx, log, op, whose, what, submission)
	return submission.Turn, disposition, err
}

// queueBrief hands SUBMISSION, a daemon brief, to the prompt queue, and
// fails a submission the queue did not accept or refused: each is recorded at
// ERROR under OP, worded from WHOSE (the queue's workspace, possessive) and
// WHAT (the brief), with the brief's turn and the cause, and returned. It is
// the one submission every daemon brief these verbs queue goes through, so
// none of them can take a refused brief for a delivered one.
func (v *verbs) queueBrief(ctx context.Context, log dlog.Logger, op, whose, what string, submission promptqueue.Submission) (promptqueue.Disposition, error) {
	fields := dlog.Context{"turn": string(submission.Turn)}
	disposition, err := v.deps.Queue.Submit(ctx, submission)
	if err != nil {
		log.With(dlog.WithCause(fields, err)).Error(op, "{whose} queue did not accept {what}", dlog.Context{"whose": whose, "what": what})
		return promptqueue.Disposition{}, fmt.Errorf("submit %s: %w", what, err)
	}
	if disposition.RefusedArm != "" {
		fields["refused_arm"] = disposition.RefusedArm
		log.With(fields).Error(op, "{whose} queue refused {what}", dlog.Context{"whose": whose, "what": what})
		return promptqueue.Disposition{}, fmt.Errorf("submit %s: the queue refused it: %s", what, disposition.RefusedArm)
	}
	return disposition, nil
}

// rootFeed is the workspace's top-level feed, which is where every
// daemon-synthesized row this package produces lands.
func rootFeed() feedid.Feed { return feedid.Feed{Root: true} }

// coldGateRowID is the cold gate row's identity: the gate's own address, one
// per parked conversation. The raise upserts under it and the answer retires
// it, so the two can never name different rows.
func coldGateRowID(ws ids.WorkspaceID, vendorSessionID string) *frontendv1.FeedId {
	return feedid.Encode(feedid.Ref{
		WS:   ws,
		Feed: rootFeed(),
		Row:  feedid.RowKey{Kind: feedid.KindColdGate, ID: vendorSessionID},
	})
}

// OwedWorktreeWaker wakes the service that makes the worktrees the spaces'
// leads owe (internal/owedworktrees).
type OwedWorktreeWaker interface {
	Wake()
}
