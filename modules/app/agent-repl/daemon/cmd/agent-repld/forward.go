package main

import (
	"agent-repld/internal/cachelapse"
	"agent-repld/internal/children"
	repoconfigv1 "agentrepl/proto/repoconfig/v1"
	"context"
	"errors"
	"fmt"
	"sync"
	"time"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/deploy"
	"agent-repld/internal/dlog"
	"agent-repld/internal/drain"
	"agent-repld/internal/health"
	"agent-repld/internal/ids"
	"agent-repld/internal/landingreports"
	"agent-repld/internal/merge"
	"agent-repld/internal/promptqueue"
	"agent-repld/internal/resolve/feed"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/resolve/topbar"
	"agent-repld/internal/rollout"
	"agent-repld/internal/server"
	"agent-repld/internal/workspace"
	"agent-repld/internal/wsm"
)

// LATE BINDING, AND WHY THERE IS ANY.
//
// Two edges of the component graph point backwards. The rollout controller
// pushes onto the server's per-workspace and daemon-level streams, and the
// workspace verbs push onto the same relay — but `server.New` takes the
// rollout controller and the verbs as dependencies, so the server cannot exist
// before them.
//
// The cycle is broken with FORWARDERS rather than by inventing behavior: each
// one implements the consumer's interface, holds the real target once it
// exists, and does exactly nothing else. A forwarder with no target yet is a
// programming error in the boot order, so it records the drop rather than
// pretending the push happened — but nothing reaches these before `server.New`
// returns, because nothing serves until then.

// lateBound is the one collaborator a forwarder carries to a part of the
// graph built after it: bound once that part exists, and read by every call
// through the forwarder. What a call does while it is still unbound is each
// forwarder's own (drop, answer none, refuse, record, or panic).
type lateBound[T any] struct {
	mu     sync.RWMutex
	target T
	set    bool
}

// bind installs the collaborator. The composition root calls it once, as soon
// as the collaborator is built.
func (b *lateBound[T]) bind(target T) {
	b.mu.Lock()
	defer b.mu.Unlock()
	b.target, b.set = target, true
}

// load answers the collaborator, and false while it is unbound.
func (b *lateBound[T]) load() (T, bool) {
	b.mu.RLock()
	defer b.mu.RUnlock()
	return b.target, b.set
}

// serverForwarder carries the rollout's and the drain's pushes to the server,
// which is built after both of them.
type serverForwarder struct {
	lateBound[serverPushTarget]
	// droppedMu guards dropped.
	droppedMu sync.Mutex
	// dropped counts pushes that arrived before the server existed. It is a
	// boot-order defect, and the count is what makes it visible.
	dropped int
}

// serverPushTarget is exactly the slice of the server the two controllers
// push through.
type serverPushTarget interface {
	rollout.WorkspacePusher
	rollout.ParticipantSource
	ShutdownAnnounced(push *agentreplv1.DaemonShutdownAnnounced)
	DrainScheduled(push *agentreplv1.DaemonDrainScheduled)
	DrainCancelled(push *agentreplv1.DaemonDrainCancelled)
	SeedFeedTextScale(scale float64)
	SeedSidebarTextScale(scale float64)
}

// bound answers the target, false while the server does not exist yet.
func (f *serverForwarder) bound() (serverPushTarget, bool) {
	target, ok := f.load()
	if !ok {
		f.droppedMu.Lock()
		f.dropped++
		f.droppedMu.Unlock()
		return nil, false
	}
	return target, true
}

// Dropped is how many pushes arrived before the server existed.
func (f *serverForwarder) Dropped() int {
	f.droppedMu.Lock()
	defer f.droppedMu.Unlock()
	return f.dropped
}

func (f *serverForwarder) PushTransferred(ws ids.WorkspaceID, successorAddress string) {
	if target, ok := f.bound(); ok {
		target.PushTransferred(ws, successorAddress)
	}
}

func (f *serverForwarder) RetractTransferred(ws ids.WorkspaceID) {
	if target, ok := f.bound(); ok {
		target.RetractTransferred(ws)
	}
}

func (f *serverForwarder) EndPageStreams() {
	if target, ok := f.bound(); ok {
		target.EndPageStreams()
	}
}

func (f *serverForwarder) PushReloadWebapp(ws ids.WorkspaceID) {
	if target, ok := f.bound(); ok {
		target.PushReloadWebapp(ws)
	}
}

// Participants answers an EMPTY snapshot while the server does not exist: no
// stream can be held before anything is served, so "nobody holds one" is the
// truth rather than a stand-in for it.
func (f *serverForwarder) Participants(ws ids.WorkspaceID) rollout.Participants {
	if target, ok := f.bound(); ok {
		return target.Participants(ws)
	}
	return rollout.Participants{}
}

func (f *serverForwarder) ShutdownAnnounced(push *agentreplv1.DaemonShutdownAnnounced) {
	if target, ok := f.bound(); ok {
		target.ShutdownAnnounced(push)
	}
}

func (f *serverForwarder) DrainScheduled(push *agentreplv1.DaemonDrainScheduled) {
	if target, ok := f.bound(); ok {
		target.DrainScheduled(push)
	}
}

func (f *serverForwarder) DrainCancelled(push *agentreplv1.DaemonDrainCancelled) {
	if target, ok := f.bound(); ok {
		target.DrainCancelled(push)
	}
}

func (f *serverForwarder) SeedFeedTextScale(scale float64) {
	if target, ok := f.bound(); ok {
		target.SeedFeedTextScale(scale)
	}
}

func (f *serverForwarder) SeedSidebarTextScale(scale float64) {
	if target, ok := f.bound(); ok {
		target.SeedSidebarTextScale(scale)
	}
}

// relayForwarder carries the workspace verbs' host pushes to the server's
// relay, which is built after the verbs.
type relayForwarder struct {
	lateBound[workspace.HostRelay]
}

func (f *relayForwarder) relay() (workspace.HostRelay, bool) {
	return f.load()
}

func (f *relayForwarder) OpenInEditor(ws ids.WorkspaceID, path string, line *uint32) {
	if target, ok := f.relay(); ok {
		target.OpenInEditor(ws, path, line)
	}
}

func (f *relayForwarder) OpenCommitLog(ws ids.WorkspaceID, log *agentreplv1.OpenInEditorCommitLog) {
	if target, ok := f.relay(); ok {
		target.OpenCommitLog(ws, log)
	}
}

func (f *relayForwarder) RunInTerminal(ws ids.WorkspaceID, command *agentreplv1.OpenInEditorTerminalCommand) {
	if target, ok := f.relay(); ok {
		target.RunInTerminal(ws, command)
	}
}

func (f *relayForwarder) ReloadWebapp(ws ids.WorkspaceID) {
	if target, ok := f.relay(); ok {
		target.ReloadWebapp(ws)
	}
}

func (f *relayForwarder) PublishHostWorkspace(ws ids.WorkspaceID) {
	if target, ok := f.relay(); ok {
		target.PublishHostWorkspace(ws)
	}
}

func (f *relayForwarder) ReturnFeedToTail(ws ids.WorkspaceID) {
	if target, ok := f.relay(); ok {
		target.ReturnFeedToTail(ws)
	}
}

// verbsForwarder carries a reference to the workspace verbs for the lifecycle
// hooks the fleet is wired with before the verbs exist.
type verbsForwarder struct {
	lateBound[workspace.Verbs]
}

func (f *verbsForwarder) verbs() (workspace.Verbs, bool) {
	return f.load()
}

// bound answers the workspace verbs for a call made through the forwarder. One
// made before they are bound is a wiring defect, answered as an error naming
// WHAT happened that early.
func (f *verbsForwarder) bound(what string) (workspace.Verbs, error) {
	verbs, ok := f.verbs()
	if !ok {
		return nil, fmt.Errorf("agent-repld: %s before the workspace verbs existed", what)
	}
	return verbs, nil
}

// answerColdGate is the cold gate's answer for the fleet, built BEFORE the
// verbs, which own it: the fleet answers a standing gate by compaction through
// it when remote control is turned on at the gate.
// One asked for before the verbs are bound is a wiring defect, answered as an
// error.
func (f *verbsForwarder) answerColdGate(ctx context.Context, ws ids.WorkspaceID, answer *agentreplv1.AnswerColdGateRequest) error {
	verbs, err := f.bound("a cold gate was answered for a prompt typed on claude.ai")
	if err != nil {
		return err
	}
	return verbs.AnswerColdGate(ctx, ws, answer)
}

// answerDeployCheckColdGate answers a gate raised on a standing deploy check
// with compact-and-resume, for the fleet's gate hook. A failure is the
// verb's to record; one asked before the verbs are bound is answered as an
// error.
func (f *verbsForwarder) answerDeployCheckColdGate(ctx context.Context, ws ids.WorkspaceID) error {
	verbs, err := f.bound("a cold gate was raised on a standing deploy check")
	if err != nil {
		return err
	}
	return verbs.AnswerDeployCheckColdGate(ctx, ws)
}

// gatePasser is the prompt queue's pass of a cold gate for the agents'
// prompts waiting at it (promptqueue.GatePasser), read out of the verbs,
// which are built after the queue. A pass asked for before they are bound is
// a wiring defect: the pass answers it as an error, and the notice records it.
type gatePasser struct {
	f   *verbsForwarder
	log dlog.Logger
}

// PassColdGateForPrompts implements promptqueue.GatePasser.
func (g gatePasser) PassColdGateForPrompts(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	verbs, err := g.f.bound("a cold gate was passed for an agent's prompt")
	if err != nil {
		return false, err
	}
	return verbs.PassColdGateForPrompts(ctx, ws)
}

// TellColdGatePassFailed implements promptqueue.GatePasser.
func (g gatePasser) TellColdGatePassFailed(ctx context.Context, sender, ws ids.WorkspaceID, cause error) {
	verbs, err := g.f.bound("a sender was told its prompt's cold gate pass failed")
	if err != nil {
		g.log.Error("daemon.promptqueue.gate_pass", "the sender of a prompt whose cold gate pass failed could not be told", dlog.Context{
			"sender": string(sender), "workspace": string(ws), "pass_cause": cause.Error(), "cause": err.Error(),
		})
		return
	}
	verbs.TellColdGatePassFailed(ctx, sender, ws, cause)
}

// compactRequeuedMergeColdGate answers the gate standing on a workspace whose
// merge was requeued by a compaction, for the merge queue, once the answer's
// re-open has settled. A failure is the queue's to record; one asked before the verbs are bound is answered as an
// error.
func (f *verbsForwarder) compactRequeuedMergeColdGate(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	verbs, err := f.bound("a requeued merge's cold gate was answered by a compaction")
	if err != nil {
		return false, err
	}
	return verbs.CompactRequeuedMergeColdGate(ctx, ws)
}

// OnSignedIn is a completed sign-in's retry of a start the vendor rejected for
// the credential, for the sign-in fan-out, built BEFORE the verbs that own
// it. A sign-in completes only through a login flow the server serves, so one
// arriving before the verbs are bound is a wiring defect, answered as an
// error the fan-out records.
func (f *verbsForwarder) OnSignedIn(ws ids.WorkspaceID) error {
	verbs, err := f.bound("a sign-in completed")
	if err != nil {
		return err
	}
	verbs.OnSignedIn(ws)
	return nil
}

// publishRegistry is the roster's durable-half republish for a component built
// BEFORE the verbs, which own it. The republish reads the verbs out of the
// forwarder when it runs; one asked for before they are bound is a wiring
// defect, answered as an error naming WHAT happened that early.
func (f *verbsForwarder) publishRegistry(what string) func(context.Context) error {
	return func(ctx context.Context) error {
		verbs, err := f.bound(what)
		if err != nil {
			return err
		}
		return verbs.PublishRegistry(ctx)
	}
}

// republishRoster is publishRegistry's light form (workspace.Verbs.
// RepublishRoster), for a component that changed one durable fact and whose
// republish must cost what that fact costs, not a walk of every workspace.
func (f *verbsForwarder) republishRoster(what string) func(context.Context) error {
	return func(ctx context.Context) error {
		verbs, err := f.bound(what)
		if err != nil {
			return err
		}
		return verbs.RepublishRoster(ctx, what)
	}
}

// MergeBranch is the merge orchestrator's name resolution (merge.Names). It
// is pure, so it needs no bound verbs.
func (f *verbsForwarder) MergeBranch(name string) string { return workspace.MergeBranch(name) }

// interruptTurn is the merge orchestrator's turn stop (merge.InterruptTurnFunc):
// the user's own turn interrupt, confirmed, so the agent's detached work stops
// with it. It reads the verbs out of the forwarder when it runs.
func (f *verbsForwarder) interruptTurn(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	verbs, err := f.bound("a merge tab's agent was interrupted")
	if err != nil {
		return false, err
	}
	out, err := verbs.Interrupt(ctx, ws, workspace.InterruptTarget{Turn: true}, true)
	if err != nil {
		return false, err
	}
	return out.Turn, nil
}

// interruptTurnOf stops one named turn of a workspace when it is the one
// running (merge.Deps.InterruptTurnOf), read out of the verbs.
func (f *verbsForwarder) interruptTurnOf(ctx context.Context, ws ids.WorkspaceID, turn ids.TurnID) (bool, error) {
	verbs, err := f.bound("a production pause ended its lead's span brief")
	if err != nil {
		return false, err
	}
	out, err := verbs.Interrupt(ctx, ws, workspace.InterruptTarget{Turn: true, Only: &turn}, true)
	if err != nil {
		return false, err
	}
	return out.Turn, nil
}

// status is a workspace subscription's status read (workspacesubs.Deps.Status),
// read out of the verbs, which are built after the notifier.
func (f *verbsForwarder) status(ctx context.Context, ws ids.WorkspaceID) (*agentreplv1.WorkspaceStatus, error) {
	verbs, err := f.bound("a followed workspace's status was read")
	if err != nil {
		return nil, err
	}
	return verbs.Status(ctx, ws)
}

// retireIntakeAtTurnEnd is the turn-end edge's intake retirement (workspace.NewIntakeRetirements),
// read out of the verbs, which are built after the edges.
func (f *verbsForwarder) retireIntakeAtTurnEnd(ctx context.Context, ws ids.WorkspaceID) error {
	verbs, err := f.bound("a turn's end retired an intake workspace")
	if err != nil {
		return err
	}
	return verbs.RetireIntakeAtTurnEnd(ctx, ws)
}

// reconsiderFinishRequest is the standing finishes' judgment of one
// workspace's request (workspace.StandingFinishes), read out of the verbs,
// which are built after the edges.
func (f *verbsForwarder) reconsiderFinishRequest(ctx context.Context, ws ids.WorkspaceID) error {
	verbs, err := f.bound("a standing finish request was judged")
	if err != nil {
		return err
	}
	return verbs.ReconsiderFinishRequest(ctx, ws)
}

// FinishDue implements promptqueue.StandingFinishes, read out of the verbs,
// which are built after the queue.
func (f *verbsForwarder) FinishDue(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	verbs, err := f.bound("a standing finish was asked whether it is due")
	if err != nil {
		return false, err
	}
	return verbs.FinishDue(ctx, ws)
}

// reconsiderFinishRequests is the standing finishes' judgment of every
// request.
func (f *verbsForwarder) reconsiderFinishRequests(ctx context.Context) error {
	verbs, err := f.bound("every standing finish request was judged")
	if err != nil {
		return err
	}
	return verbs.ReconsiderFinishRequests(ctx)
}

// purgeDue is the purger's pass over the finished workspaces
// (workspace.Purger), read out of the verbs, which are built after the edges.
func (f *verbsForwarder) purgeDue(ctx context.Context, now time.Time, skip func(ids.WorkspaceID) bool) (workspace.PurgePass, []workspace.PurgeFailure, error) {
	verbs, err := f.bound("the finished workspaces were purged")
	if err != nil {
		return workspace.PurgePass{}, nil, err
	}
	return verbs.PurgeDue(ctx, now, skip)
}

// watcherHostVerbs are the workspace verbs the Watcher's host service drives
// (watcherpass.HostVerbs), through the late-bound verbs.
type watcherHostVerbs struct{ verbs *verbsForwarder }

// PullRequestEnded is a followed pull request's end, which the Watcher
// reported.
func (h watcherHostVerbs) PullRequestEnded(ctx context.Context, ws ids.WorkspaceID, merged bool) error {
	verbs, err := h.verbs.bound("a followed pull request ended")
	if err != nil {
		return err
	}
	return verbs.PullRequestEnded(ctx, ws, merged)
}

// RepublishLinks redraws WS's links, whose badges the Watcher reported
// changed.
func (h watcherHostVerbs) RepublishLinks(ctx context.Context, ws ids.WorkspaceID) error {
	verbs, err := h.verbs.bound("a workspace's links changed in the Watcher")
	if err != nil {
		return err
	}
	return verbs.RepublishLinks(ctx, ws)
}

// CreateIntake creates a fired reaction's intake, which the Watcher asked
// for.
func (h watcherHostVerbs) CreateIntake(ctx context.Context, spec workspace.IntakeSpec) (wsm.Workspace, error) {
	return h.verbs.createIntakeVia(ctx, spec)
}

// AddResponseLinks is the feed's reach into the verbs
// (feed.ResponseLinkSink), read out of them, which are built after the feed.
func (f *verbsForwarder) AddResponseLinks(ctx context.Context, ws ids.WorkspaceID, urls []string, response string) error {
	verbs, err := f.bound("a response named web links")
	if err != nil {
		return err
	}
	return verbs.AddResponseLinks(ctx, ws, urls, response)
}

// letQueueThroughAfterBypassTurn is the turn-end edge's queue resume
// (workspace.NewBypassTurnEnds), read out of the verbs, which are built after
// the edges.
func (f *verbsForwarder) letQueueThroughAfterBypassTurn(ctx context.Context, ws ids.WorkspaceID) error {
	verbs, err := f.bound("a queue bypass holder's turn ended")
	if err != nil {
		return err
	}
	return verbs.LetQueueThroughAfterBypassTurn(ctx, ws)
}

// deployChecks is the merge queue's reach into the deploy checks'
// workspaces (merge.Deps.DeployChecks), read out of the verbs, which are
// built after the merge orchestrator.
type deployChecks struct{ f *verbsForwarder }

func (d deployChecks) CreateLead(ctx context.Context, repoDir string, agent *repoconfigv1.LeadAgent) (wsm.Workspace, error) {
	verbs, err := d.f.bound("the merge queue made a standing lead")
	if err != nil {
		return wsm.Workspace{}, err
	}
	return verbs.CreateLead(ctx, repoDir, agent)
}

func (d deployChecks) SetAutoCompaction(ctx context.Context, ws ids.WorkspaceID, off bool) error {
	verbs, err := d.f.bound("a production pause or resume set its lead's auto-compaction")
	if err != nil {
		return err
	}
	return verbs.SetAutoCompaction(ctx, ws, off)
}

func (d deployChecks) SetLeadAgent(ctx context.Context, ws ids.WorkspaceID, agent *repoconfigv1.LeadAgent) error {
	verbs, err := d.f.bound("the merge queue set a standing lead's model and effort")
	if err != nil {
		return err
	}
	return verbs.SetLeadAgent(ctx, ws, agent)
}

// productionChildren is the merge queue's reach into the production
// lead's children (merge.Deps.ProductionChildren), read out of the verbs.
type productionChildren struct{ f *verbsForwarder }

func (p productionChildren) CreateChild(ctx context.Context, repoDir string, lead ids.WorkspaceID, name, prompt string) (wsm.Workspace, error) {
	verbs, err := p.f.bound("the repository lead dispatched a child")
	if err != nil {
		return wsm.Workspace{}, err
	}
	return verbs.CreateProductionChild(ctx, repoDir, lead, name, prompt)
}

func (p productionChildren) Undo(ctx context.Context, ws ids.WorkspaceID) error {
	verbs, err := p.f.bound("a refused production dispatch undid a child")
	if err != nil {
		return err
	}
	return verbs.UndoCreation(ctx, ws)
}

// Close finishes a folded child as abandoned: another child took over its
// work, which the find answers as folded (production_children.folded_into).
func (p productionChildren) Close(ctx context.Context, ws ids.WorkspaceID) error {
	verbs, err := p.f.bound("the repository lead finished a folded child")
	if err != nil {
		return err
	}
	return verbs.Finish(ctx, ws, wsm.FinishByDaemon, wsm.OutcomeAbandoned, wsm.ChildrenHold)
}

func (d deployChecks) Reopen(ctx context.Context, ws ids.WorkspaceID) error {
	verbs, err := d.f.bound("the merge queue restored a deploy remediation")
	if err != nil {
		return err
	}
	return verbs.Open(ctx, ws, nil)
}

func (d deployChecks) Refresh(ctx context.Context, ws ids.WorkspaceID) error {
	verbs, err := d.f.bound("the merge queue refreshed the standing fixer's worktree")
	if err != nil {
		return err
	}
	return verbs.RefreshDeployCheck(ctx, ws)
}

func (d deployChecks) Compact(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	verbs, err := d.f.bound("the merge queue compacted a standing deploy check")
	if err != nil {
		return false, err
	}
	return verbs.CompactDeployCheck(ctx, ws)
}

func (d deployChecks) OweCompaction(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	verbs, err := d.f.bound("the merge queue owed a standing deploy check's compaction")
	if err != nil {
		return false, err
	}
	return verbs.OweDeployCheckCompaction(ctx, ws)
}

func (d deployChecks) ContextTokens(ws ids.WorkspaceID) (int64, error) {
	verbs, err := d.f.bound("the merge queue read a deploy check's context")
	if err != nil {
		return 0, err
	}
	return verbs.DeployCheckContextTokens(ws), nil
}

func (d deployChecks) Resume(ctx context.Context, ws ids.WorkspaceID) error {
	verbs, err := d.f.bound("the merge queue brought a deploy check workspace back to work")
	if err != nil {
		return err
	}
	return verbs.ResumeDeployCheck(ctx, ws)
}

// healthForwarder carries the session watcher's diagnostics verdict to the
// health reporter, which is built after the fleet the watchers live in.
type healthForwarder struct {
	lateBound[health.Reporter]
}

func (f *healthForwarder) reporter() (health.Reporter, bool) {
	return f.load()
}

// historyForwarder is the feed resolver's history source, which is the session
// fleet's: the fleet is built after the feed resolver (it routes into it), so
// the source is bound once the fleet exists.
type historyForwarder struct {
	mu    sync.RWMutex
	fleet feed.HistorySource
	peers feed.PeerDeliverySource
	tasks feed.VendorTaskSource
}

// historyAndPeers is what the fleet serves the feed: its history, the ends of
// its cross-session messages, and the agents its task ids name.
type historyAndPeers interface {
	feed.HistorySource
	feed.PeerDeliverySource
	feed.VendorTaskSource
}

// bind installs the fleet.
func (h *historyForwarder) bind(fleet historyAndPeers) {
	h.mu.Lock()
	defer h.mu.Unlock()
	h.fleet = fleet
	h.peers = fleet
	h.tasks = fleet
}

// ResolveVendorTask asks through the fleet which agent of a session one vendor
// task id names. A lookup before the fleet exists is a boot-order defect and
// fails loudly.
func (h *historyForwarder) ResolveVendorTask(ctx context.Context, ws ids.WorkspaceID, session, vendorTaskID string) (feed.VendorTaskAgent, error) {
	h.mu.RLock()
	fleet := h.tasks
	h.mu.RUnlock()
	if fleet == nil {
		return feed.VendorTaskAgent{}, errors.New("agent-repld: a vendor task was resolved before the session fleet was built")
	}
	return fleet.ResolveVendorTask(ctx, ws, session, vendorTaskID)
}

// ReadHistory reads through the fleet. A read before the fleet exists is a
// boot-order defect and fails loudly rather than reading as "no session".
func (h *historyForwarder) ReadHistory(ctx context.Context, ws ids.WorkspaceID, target *conversationv1.AgentId, after *conversationv1.HistoryPointer) (*conversationv1.HistoryPage, error) {
	h.mu.RLock()
	fleet := h.fleet
	h.mu.RUnlock()
	if fleet == nil {
		return nil, errors.New("agent-repld: history was read before the session fleet was built")
	}
	return fleet.ReadHistory(ctx, ws, target, after)
}

// ReadInherited reads a fork's inherited past through the fleet. A read before
// the fleet exists is a boot-order defect and fails loudly.
func (h *historyForwarder) ReadInherited(ctx context.Context, ws ids.WorkspaceID, book *conversationv1.AgentId, after *conversationv1.HistoryPointer, throughMs int64) (*conversationv1.HistoryPage, error) {
	h.mu.RLock()
	fleet := h.fleet
	h.mu.RUnlock()
	if fleet == nil {
		return nil, errors.New("agent-repld: history was read before the session fleet was built")
	}
	return fleet.ReadInherited(ctx, ws, book, after, throughMs)
}

// ResolvePeerDelivery asks through the fleet which sessions hold the two ends
// of one cross-session message. A lookup before the fleet exists is a
// boot-order defect and fails loudly.
func (h *historyForwarder) ResolvePeerDelivery(ctx context.Context, ws ids.WorkspaceID, deliveryID string) (feed.PeerDeliveryEnds, error) {
	h.mu.RLock()
	fleet := h.peers
	h.mu.RUnlock()
	if fleet == nil {
		return feed.PeerDeliveryEnds{}, errors.New("agent-repld: a peer delivery was resolved before the session fleet was built")
	}
	return fleet.ResolvePeerDelivery(ctx, ws, deliveryID)
}

// deliveryForwarder carries the fleet's fork to the prompt queue's
// Exclusively: the fleet is built before the queue, and a fork is made only
// at a bring-up, after both exist. A fork asked for before the queue is bound
// is a boot-order defect and fails loudly rather than forking a parent whose
// deliveries nothing holds.
type deliveryForwarder struct {
	lateBound[promptqueue.Queue]
}

// Exclusively runs PERFORM while the queue delivers nothing to WS.
func (d *deliveryForwarder) Exclusively(ctx context.Context, ws ids.WorkspaceID, what string, perform func(context.Context) error) error {
	queue, ok := d.load()
	if !ok {
		return errors.New("agent-repld: a fork was made before the prompt queue was built")
	}
	return queue.Exclusively(ctx, ws, what, perform)
}

// vendorServesForwarder carries the footer's vendor-serves edge
// (footer.WithVendorServes) to the prompt queue, which is built after the
// footer. An edge before the queue is bound is a wiring defect, said at ERROR:
// the prompts held after reconnect would wait for the next edge.
type vendorServesForwarder struct {
	lateBound[promptqueue.Queue]
	log dlog.Logger
}

// VendorServes tells the queue the workspace's vendor serves again.
func (f *vendorServesForwarder) VendorServes(ws ids.WorkspaceID, was string) {
	queue, ok := f.load()
	if !ok {
		f.log.Error("daemon.cmd.vendor_serves", "the vendor served again before the prompt queue was wired; its after-reconnect holds were not released", dlog.Context{
			"workspace": string(ws), "vendor_block": was, "invariant_violation": "the queue is bound before any footer edge",
		})
		return
	}
	queue.OnVendorServes(ws)
}

// statusChangedForwarder carries the footer's status edge to the roster,
// which is built after the footer because it takes the footer as its status
// source.
type statusChangedForwarder struct {
	lateBound[sidebar.Resolver]
	log dlog.Logger
}

// StatusChanged tells the roster the workspace's footer status moved.
func (f *statusChangedForwarder) StatusChanged(ws ids.WorkspaceID) {
	roster, ok := f.load()
	if !ok {
		f.log.Error("daemon.cmd.status_changed", "the footer's status moved before the roster was wired; the row did not re-project it", dlog.Context{
			"workspace": string(ws), "invariant_violation": "the roster is bound before any footer edge",
		})
		return
	}
	roster.FooterStatusChanged(ws)
}

// shimHoldForwarder carries the roster's shim hold changes to the cache
// keeper, which is built after the roster.
type shimHoldForwarder struct {
	lateBound[*cachelapse.Keeper]
	log dlog.Logger
}

// ShimHoldChanged tells the keeper workspace WS's shim hold moved.
func (f *shimHoldForwarder) ShimHoldChanged(ws ids.WorkspaceID) {
	keeper, ok := f.load()
	if !ok {
		f.log.Error("daemon.cmd.shim_hold_changed", "a shim hold moved before the cache keeper was wired; its stand-down was not reconciled", dlog.Context{
			"workspace": string(ws), "invariant_violation": "the cache keeper is bound before any roster render",
		})
		return
	}
	keeper.ShimHoldChanged(ws)
}

// mergeTarget is what the merge forwarder hands on to: the orchestrator's
// handover moves and its drain.
type mergeTarget interface {
	rollout.MergeMover
	drain.MergeSuspension
	promptqueue.LeaseWatcher
	promptqueue.MergeRequests
	deploy.TestRuns
}

// mergeForwarder carries a handover's merge moves and the immediate
// shutdown's merge drain to the merge orchestrator, which is built after the
// rollout controller (it is told of a landing through it) and after the drain
// controller. Nothing transfers or adopts before the graph is whole; a move
// asked of an unbound forwarder is a wiring defect, answered as the error it
// is rather than as a move that happened. A drain asked of an unbound
// forwarder is the same defect, and the drain has no error to answer it with,
// so it panics.
type mergeForwarder struct {
	lateBound[mergeTarget]
}

var (
	_ rollout.MergeMover    = (*mergeForwarder)(nil)
	_ drain.MergeSuspension = (*mergeForwarder)(nil)
)

func (f *mergeForwarder) mover() (mergeTarget, error) {
	target, ok := f.load()
	if !ok {
		return nil, errMergeMoverUnbound
	}
	return target, nil
}

func (f *mergeForwarder) SuspendForTransfer(ctx context.Context, ws ids.WorkspaceID) error {
	m, err := f.mover()
	if err != nil {
		return err
	}
	return m.SuspendForTransfer(ctx, ws)
}

func (f *mergeForwarder) AdoptWorkspace(ctx context.Context, ws ids.WorkspaceID) error {
	m, err := f.mover()
	if err != nil {
		return err
	}
	return m.AdoptWorkspace(ctx, ws)
}

func (f *mergeForwarder) ReviewQueues(ctx context.Context, handedLater func(ids.WorkspaceID) bool) error {
	m, err := f.mover()
	if err != nil {
		return err
	}
	return m.ReviewQueues(ctx, handedLater)
}

// ServingWidened is a takeover's edge, and nothing takes over before the
// graph is whole: an unbound forwarder is a wiring defect, which the edge has
// no error to answer with, so it panics.
func (f *mergeForwarder) ServingWidened(ctx context.Context) {
	m, err := f.mover()
	if err != nil {
		panic(err)
	}
	m.ServingWidened(ctx)
}

func (f *mergeForwarder) ReturnPausedMerges(ctx context.Context, ws ids.WorkspaceID) error {
	m, err := f.mover()
	if err != nil {
		return err
	}
	return m.ReturnPausedMerges(ctx, ws)
}

func (f *mergeForwarder) Drain(ctx context.Context) {
	m, err := f.mover()
	if err != nil {
		panic(err)
	}
	m.Drain(ctx)
}

// LeaseChanged tells the orchestrator a workspace's lease changed, so a queue
// front waiting on it is offered again. Before the orchestrator is bound no
// merge exists to wait on a lease, so a change then concerns none.
func (f *mergeForwarder) LeaseChanged(ws ids.WorkspaceID) {
	if target, ok := f.load(); ok {
		target.LeaseChanged(ws)
	}
}

// TakeRequestingTurn asks the orchestrator whether a turn asked for a merge.
// Before the orchestrator is bound no merge was asked for, so none was.
func (f *mergeForwarder) TakeRequestingTurn(ws ids.WorkspaceID, turn ids.TurnID) bool {
	target, ok := f.load()
	return ok && target.TakeRequestingTurn(ws, turn)
}

// TakeTestRunsOff holds the merge gates' runs off the test service across
// its restart. Before the orchestrator is bound no merge exists, so no gate
// holds a run on the service, and none is held: the release has nothing to
// let go.
func (f *mergeForwarder) TakeTestRunsOff(ctx context.Context) (func(answered error), error) {
	if target, ok := f.load(); ok {
		return target.TakeTestRunsOff(ctx)
	}
	return func(error) {}, nil
}

// errMergeMoverUnbound is a merge move or drain asked before the orchestrator
// exists.
var errMergeMoverUnbound = errors.New("agent-repld: the merge orchestrator is not bound; a workspace's merges cannot be moved")

// reportsForwarder carries the landing reports to the merge orchestrator, the
// deploy and the rollout, which are built before the prompt handler the
// reports submit through. A report reaching it before the service is bound is
// a defect in the boot order, answered as an error.
type reportsForwarder struct {
	lateBound[*landingreports.Service]
}

func (f *reportsForwarder) service() (*landingreports.Service, error) {
	target, ok := f.load()
	if !ok {
		return nil, fmt.Errorf("agent-repld: a landing report was asked for before the landing reports existed")
	}
	return target, nil
}

// CoverLandings reaches the landing reports, which record their own
// failures; a deploy before that service exists is answered with the error.
func (f *reportsForwarder) CoverLandings(ctx context.Context) error {
	target, err := f.service()
	if err != nil {
		return err
	}
	return target.CoverLandings(ctx)
}

// DeployEnded reaches the landing reports. A deploy or a takeover cannot end
// before the graph that built the service has, so one that finds none is a
// defect in the graph's order, and panics.
func (f *reportsForwarder) DeployEnded(ctx context.Context, coveredOnly bool, deployErr error) {
	target, err := f.service()
	if err != nil {
		panic(err)
	}
	target.DeployEnded(ctx, coveredOnly, deployErr)
}

// HandBack reaches the landing reports.
func (f *reportsForwarder) HandBack(ctx context.Context, ws ids.WorkspaceID, record wsm.Workspace, out merge.Ending) error {
	target, err := f.service()
	if err != nil {
		return err
	}
	return target.HandBack(ctx, ws, record, out)
}

// holdsForwarder is the prompt queue's Supersede for a notifier built before
// the queue (workspacesubs): bound once the queue exists, and refusing,
// loudly, a supersession that arrives before it.
type holdsForwarder struct {
	lateBound[promptqueue.Service]
}

// Supersede implements untoldnotice.Holds through the bound queue.
func (f *holdsForwarder) Supersede(ctx context.Context, ws ids.WorkspaceID, turn ids.TurnID) (bool, error) {
	target, ok := f.load()
	if !ok {
		return false, fmt.Errorf("agent-repld: a notice was superseded before the prompt queue existed")
	}
	return target.Supersede(ctx, ws, turn)
}

// judgingForwarder is the merge orchestrator's LandingAwaitsJudgment for a
// notifier built before the orchestrator (workspacesubs): bound once the
// orchestrator exists, and refusing, loudly, a question that arrives before it.
type judgingForwarder struct {
	lateBound[merge.Orchestrator]
}

// LandingAwaitsJudgment implements workspacesubs.Judging through the bound
// orchestrator.
func (f *judgingForwarder) LandingAwaitsJudgment(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	target, ok := f.load()
	if !ok {
		return false, fmt.Errorf("agent-repld: a landing's verdict was asked about before the merge orchestrator existed")
	}
	return target.LandingAwaitsJudgment(ctx, ws)
}

// createProgressForwarder answers a create op's reporter from the server,
// which is built after the workspace verbs that ask for one. A held create is
// taken up only once the server is bound (Prime, the takeover), so a reporter
// asked for before then is a wiring defect.
type createProgressForwarder struct {
	lateBound[server.Server]
}

// For answers OPID's reporter.
func (f *createProgressForwarder) For(opID string) workspace.CreateProgress {
	target, ok := f.load()
	if !ok {
		panic("agent-repld: a held create's op was answered before the server was bound")
	}
	return target.CreateProgress(opID)
}

// queuedCreatesForwarder takes up the held creates through the workspace
// verbs, which are built after the rollout controller that asks at its
// takeover.
type queuedCreatesForwarder struct {
	lateBound[workspace.Verbs]
}

// RecoverQueuedCreates takes up the held creates.
func (f *queuedCreatesForwarder) RecoverQueuedCreates(ctx context.Context) error {
	target, ok := f.load()
	if !ok {
		return fmt.Errorf("agent-repld: the held creates were taken up before the workspace verbs existed")
	}
	return target.RecoverQueuedCreates(ctx)
}

// foldSweepForwarder carries the deploy's pre-build sweep of the sidebar to
// the fold sweeper, which is built after the workspace verbs it folds with,
// and the deploy is built before them.
type foldSweepForwarder struct {
	lateBound[deploy.FoldSweeper]
	log dlog.Logger
}

var _ deploy.FoldSweeper = (*foldSweepForwarder)(nil)

// Sweep runs the sweeper. A sweep asked for before the verbs are bound is a
// wiring defect, recorded and answered as an error.
func (f *foldSweepForwarder) Sweep(ctx context.Context) error {
	target, ok := f.load()
	if !ok {
		err := errors.New("agent-repld: the sidebar was swept for a deploy before the workspace verbs existed")
		f.log.Error("daemon.foldsweep.sweep", "the deploy's sweep ran before the fold sweeper was bound; nothing was folded", dlog.WithCause(nil, err))
		return err
	}
	return target.Sweep(ctx)
}

// moveForwarder carries the rollout's rename moves to the workspace verbs,
// which are built after the rollout controller.
type moveForwarder struct {
	lateBound[rollout.MoveApplier]
}

var _ rollout.MoveApplier = (*moveForwarder)(nil)

// errMoveApplierUnbound refuses a move asked before the verbs are bound.
var errMoveApplierUnbound = errors.New("agent-repld: the workspace verbs are not bound; a rename's move cannot run")

func (f *moveForwarder) ApplyOwedMove(ctx context.Context, ws ids.WorkspaceID) error {
	m, ok := f.load()
	if !ok {
		return errMoveApplierUnbound
	}
	return m.ApplyOwedMove(ctx, ws)
}

func (f *moveForwarder) MoveOwed(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	m, ok := f.load()
	if !ok {
		return false, errMoveApplierUnbound
	}
	return m.MoveOwed(ctx, ws)
}

// childrenForwarder carries the roster's registries and arm moves, and the
// summary keeper's summaries, to the children tracker, which draws into the
// feed resolver built after the roster. The roster renders nothing before a
// registry, and the first registry is installed at the boot's bring-up, after
// the graph that binds the tracker, so a fact reaching it unbound is a defect
// in the graph's order, and panics.
type childrenForwarder struct {
	lateBound[*children.Tracker]
}

func (f *childrenForwarder) tracker() *children.Tracker {
	target, ok := f.load()
	if !ok {
		panic("agent-repld: a child's fact arrived before the children tracker existed")
	}
	return target
}

// SetRegistry reaches the tracker (sidebar.RegistrySink).
func (f *childrenForwarder) SetRegistry(reg sidebar.Registry) { f.tracker().SetRegistry(reg) }

// SetMark reaches the tracker (sidebar.MarkSink).
func (f *childrenForwarder) SetMark(ws ids.WorkspaceID, mark sidebar.Mark) {
	f.tracker().SetMark(ws, mark)
}

// SetSharedColumns reaches the tracker (topbar.SharedColumnsSink, through
// the writer that takes it off the topbar's lock).
func (f *childrenForwarder) SetSharedColumns(ws ids.WorkspaceID, columns topbar.SharedColumns) {
	f.tracker().SetSharedColumns(ws, columns)
}

// columnsFan hands a workspace's topbar shared columns to the children
// tracker, whose parent footer rows repeat them, and its title to the roster,
// whose row detail draws it.
type columnsFan struct {
	children topbar.SharedColumnsSink
	title    func(ws ids.WorkspaceID, title string)
}

// SetSharedColumns states COLUMNS to both (a topbar.SharedColumnsSink).
func (f columnsFan) SetSharedColumns(ws ids.WorkspaceID, columns topbar.SharedColumns) {
	f.children(ws, columns)
	f.title(ws, columns.Title)
}

// followingsDB is the server's state client, which tells the children tracker
// every workspace subscription it takes or ends, so the subscriber's
// subscriptions panel lists the followed workspace, and stops listing it, at
// once.
type followingsDB struct {
	wsm.DB
	tracker *children.Tracker
}

// SubscribeWorkspace records the subscription, then lists it in the panel.
func (d followingsDB) SubscribeWorkspace(ctx context.Context, sub wsm.WorkspaceSubscription) (bool, error) {
	replaced, err := d.DB.SubscribeWorkspace(ctx, sub)
	if err == nil {
		d.tracker.Follow(sub.Subscriber, sub.Followed, sub.SubscribedAt)
	}
	return replaced, err
}

// UnsubscribeWorkspace ends the subscription, then drops it from the panel.
func (d followingsDB) UnsubscribeWorkspace(ctx context.Context, subscriber, followed wsm.WorkspaceID) (bool, error) {
	ended, err := d.DB.UnsubscribeWorkspace(ctx, subscriber, followed)
	if err == nil {
		d.tracker.Unfollow(subscriber, followed)
	}
	return ended, err
}

// summaryFan installs every summary in the topbar and hands it to the
// children tracker, the summary keeper's one Topbar.
type summaryFan struct {
	topbar   topbar.Resolver
	children *childrenForwarder
}

// SetSummary installs SUMMARY in both.
func (f summaryFan) SetSummary(ws ids.WorkspaceID, summary wsm.WorkspaceSummary) {
	f.topbar.SetSummary(ws, summary)
	f.children.tracker().SetSummary(ws, summary)
}

// createIntakeVia is the bound verbs' CreateIntake, refused before they
// exist.
func (f *verbsForwarder) createIntakeVia(ctx context.Context, spec workspace.IntakeSpec) (wsm.Workspace, error) {
	verbs, err := f.bound("a Slack reaction's intake create")
	if err != nil {
		return wsm.Workspace{}, err
	}
	return verbs.CreateIntake(ctx, spec)
}
