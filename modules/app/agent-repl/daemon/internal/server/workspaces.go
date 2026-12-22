package server

import (
	"time"

	"agent-repld/internal/creategate"
	"agent-repld/internal/inflight"
	"agent-repld/internal/runtimemetrics"
	"agent-repld/internal/subagentmaker"
	"context"
	"errors"
	"fmt"
	"runtime/debug"
	"strings"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/holdfold"
	"agent-repld/internal/ids"
	"agent-repld/internal/lifecycleconfig"
	"agent-repld/internal/merge"
	"agent-repld/internal/prioritywire"
	"agent-repld/internal/semver"
	"agent-repld/internal/workspace"
	"agent-repld/internal/wsm"
)

// The workspace lifecycle verbs. Every one of them resolves the echoed ref,
// refuses a workspace this daemon does not serve, and DELEGATES; the policy
// (what quiet means for a close, what a nuke destroys) lives in the verbs.

// saidParts splits a composed creation prompt into the words the creation
// spec takes and the images that ride them. The text blocks are joined
// verbatim by a newline (holdfold.SaidText); every image block is kept in
// composed order. Validation (validateCreationPrompt) has already refused any
// other block kind and a prompt of images without words, so nothing is lost.
func saidParts(said *conversationv1.UserSaid) (string, []*conversationv1.ImageBlock) {
	var images []*conversationv1.ImageBlock
	for _, block := range said.GetContent().GetBlocks() {
		if image := block.GetImage(); image != nil {
			images = append(images, image)
		}
	}
	return holdfold.SaidText(said), images
}

// saidText flattens a composed prompt into plain text, for a reader that takes
// words alone (a question's answer). The text blocks are joined verbatim and
// any other block's loss is logged rather than hidden.
func (s *server) saidText(log dlog.Logger, field string, said *conversationv1.UserSaid) string {
	if said == nil {
		return ""
	}
	var parts []string
	dropped := 0
	for _, block := range said.GetContent().GetBlocks() {
		if text := block.GetText(); text != nil {
			parts = append(parts, text.GetText())
			continue
		}
		dropped++
	}
	if dropped > 0 {
		log.Warn("daemon.server.said_text",
			"a prompt carried non-text blocks its reader cannot hold",
			dlog.Context{"field": field, "dropped": dropped})
	}
	return strings.Join(parts, "\n")
}

// repositoryFor resolves a RepositoryRef against the registry, keyed on `id`
// and falling back to the dir when the ref names only one. The bool reports
// that a registered repository matched.
func (s *server) repositoryFor(ctx context.Context, ref *workspacev1.RepositoryRef) (wsm.Repository, error, bool) {
	repositories, err := s.deps.DB.ListRepositories(ctx)
	if err != nil {
		return wsm.Repository{}, err, false
	}
	if id := ref.GetId(); id != "" {
		if repository, found := wsm.RepositoryWithID(repositories, ids.RepoID(id)); found {
			return repository, nil, true
		}
	}
	if dir := ref.GetDir(); dir != "" {
		if repository, found := wsm.RepositoryAt(repositories, dir); found {
			return repository, nil, true
		}
	}
	return wsm.Repository{}, nil, false
}

// resolveRepository resolves REF for RPC, or says the caller must answer at
// once: `done` is true with the unknown_repository refusal already on RESP
// (cerr nil), or with the read's failure as cerr. It is the one spelling of
// that refusal for every rpc that names a repository.
func (s *server) resolveRepository(
	ctx context.Context,
	rpc string,
	resp proto.Message,
	ref *workspacev1.RepositoryRef,
) (wsm.Repository, *connect.Error, bool) {
	repository, err, known := s.repositoryFor(ctx, ref)
	if err != nil {
		return wsm.Repository{}, fail(s.log, rpc, err), true
	}
	if !known {
		return wsm.Repository{}, s.refuse(s.log, rpc, resp, s.fill(refusal{
			Arm:      "unknown_repository",
			Reason:   fmt.Sprintf("no repository matches the ref %q", ref.GetId()),
			NotFound: true,
		})), true
	}
	return repository, nil, false
}

// CreateWorkspace materializes a new workspace, standard or one-shot. The
// daemon names, branches and creates everything; registration happens only
// AFTER materialization.
func (s *server) CreateWorkspace(
	ctx context.Context,
	req *connect.Request[agentreplv1.CreateWorkspaceRequest],
) (*connect.Response[agentreplv1.CreateWorkspaceResponse], error) {
	const rpc = "CreateWorkspace"
	if err := validateCreateWorkspaceRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.CreateWorkspaceResponse{}
	repository, cerr, done := s.resolveRepository(ctx, rpc, resp, req.Msg.GetRepository())
	if done {
		return answer(resp, cerr)
	}
	if refused, done := s.refuseLeadCreate(ctx, rpc, resp, req.Msg.GetRequester()); done {
		return answer(resp, refused)
	}
	if refused, done := s.refuseBypassingCreate(ctx, rpc, resp, req.Msg.GetRequester()); done {
		return answer(resp, refused)
	}
	if origin := req.Msg.GetSlackOrigin(); origin != nil {
		// A WORKSPACE MADE FOR A SLACK MESSAGE lives in Slack: its thread is
		// followed and told of its lifecycle, which the Slack features serve.
		var asker ids.WorkspaceID
		if id := requesterID(req.Msg.GetRequester()); id != nil {
			asker = *id
		}
		if refused, off := s.refuseSlackOff(s.log, rpc, resp, asker, "creating a workspace for the Slack message "+origin.GetThreadUrl()); off {
			return answer(resp, refused)
		}
	}

	spec := workspace.NewCreateSpec(originatorOf(req.Msg.GetOriginator()))
	spec.RepoDir = repository.Dir
	spec.Requester = requesterID(req.Msg.GetRequester())
	spec.ForkFrom = forkSourceID(req.Msg.GetContextOrigin())
	if sub := req.Msg.GetContextOrigin().GetSubagent(); sub != nil {
		spawner, cerr, done := s.subagentSpawner(ctx, rpc, resp, repository, sub.GetAgentId())
		if done {
			return answer(resp, cerr)
		}
		spec.ForkFrom, spec.ForkSubagent = &spawner, strings.TrimSpace(sub.GetAgentId())
	}
	spec.ForkTranscript = req.Msg.GetContextOrigin().GetTranscript().GetPath()
	spec.SlackThread = req.Msg.GetSlackOrigin().GetThreadUrl()
	spec.SlackSubscribe = slackSubscribeOf(req.Msg.GetSlackOrigin())
	spec.Backlogged = req.Msg.GetBacklogged()
	spec.Placement = createPlacementOf(req.Msg.GetPlacement())
	if standard := req.Msg.GetStandard(); standard != nil {
		spec.InitialPrompt, spec.InitialImages = saidParts(standard.GetInitialPrompt())
		spec.Name = standard.GetName()
		spec.DeployHooks = deployHooksOf(standard.GetDeployHooks())
		spec.Parent = relationshipParent(standard.GetRelationship())
		spec.Landing, spec.FromOrigin = landingChoice(standard.LandingTarget)
		spec.SourceBranch = strings.TrimSpace(standard.GetSourceBranch().GetBranch())
	}
	if oneShot := req.Msg.GetOneShot(); oneShot != nil {
		spec.OneShot = true
		spec.FinishPlacement = finishPlacementOf(oneShot.GetFinishPlacement())
		spec.InitialPrompt, spec.InitialImages = saidParts(oneShot.GetPrompt())
		spec.Name = oneShot.GetName()
		spec.Parent = relationshipParent(oneShot.GetRelationship())
		spec.Landing, spec.FromOrigin = landingChoice(oneShot.LandingTarget)
		spec.SourceBranch = strings.TrimSpace(oneShot.GetSourceBranch().GetBranch())
		spec.CleanupSourceWorktree = oneShot.GetCleanupSourceWorktree()
		spec.DeployHooks = deployHooksOf(oneShot.GetDeployHooks())
		effects := wsm.LandingEffects{CompactRequester: oneShot.GetCompactRequesterAfter(), ProfileGate: oneShot.GetProfileGate()}
		if after := oneShot.GetCloseAfter(); after != nil {
			closes, cerr, done := s.closeAfterOf(ctx, rpc, resp, repository, req.Msg.GetRequester(), after.GetWorkspace())
			if done {
				return answer(resp, cerr)
			}
			effects.CloseAfter = closes
		}
		if !effects.Zero() {
			spec.Effects = &effects
		}
		if about := oneShot.GetContext(); about != nil {
			// The context must be a registered workspace this daemon serves; a
			// refusal names it on the create's own arm.
			subject, refused, done := s.resolveNaming(ctx, rpc, resp, about.GetWorkspace(),
				map[string]string{workspace.ArmUnknownWorkspace: "unknown_context_workspace"})
			if done {
				return answer(resp, refused)
			}
			id := subject.Record.ID
			spec.ContextWorkspace = &id
			// The bubble its feed has selected as the request arrives is the
			// part of its view the commission most likely cites.
			spec.ContextSelection = s.contextSelection(id)
			subject.Log.Info("daemon.server.create_workspace", "a one-shot names this workspace as its context",
				dlog.Context{"selected": spec.ContextSelection != nil})
		}
	}
	if req.Msg.Model != nil {
		spec.Model = req.Msg.GetModel()
	}
	if req.Msg.GetAllowUngated() != nil {
		// The consent is recorded against the mode the creation asks for; the
		// verbs refuse an ungated mode with none.
		spec.ConsentedUngatedMode = spec.PermissionMode
	}
	if req.Msg.Priority != nil {
		priority := priorityOf(req.Msg.GetPriority())
		spec.Priority = &priority
	}

	// THE WORK RUNS DETACHED FROM THE REQUEST CONTEXT in both forms. bgCtx
	// keeps this request's values but drops its cancellation, so a client
	// deadline or disconnect can never cancel `git worktree add` mid-run — the
	// defect that silently failed a create. It ends only with the daemon.
	// A CREATE HOLDS A TICKET FOR ITS WHOLE RUN, released only once its
	// outcome is answered or published (creategate): a stand-down closes the
	// gate and waits the tickets out, so nothing it snapshots or exits over
	// is a create still running. One the gate will not admit is refused here,
	// before anything was named or built.
	admitted, release, err := s.deps.Creates.Admit(ctx)
	if err != nil {
		return answer(resp, s.refuseUnadmitted(rpc, resp, err))
	}
	bgCtx, cancel := s.backgroundContext(admitted)

	// OPTION B: a create that carries an op_id is ACKED NOW and worked in the
	// background. The rpc returns at once so a slow naming call or worktree add
	// never leaves the client without feedback, and every stage and the
	// terminal outcome ride WatchDaemon keyed on the op_id
	// (workspace_mutation_progress.proto). A create WITHOUT an op_id keeps the
	// legacy synchronous contract: the same detached work, but this rpc waits
	// for it and answers success/error itself.
	//
	// AN IDENTICAL REQUEST JOINS THE PENDING CREATE. The request enters the
	// pending-create set before it is acked, so the ack can say it joined a
	// create already running or held for the network; the joined op then
	// receives that create's progress and outcome.
	if opID := req.Msg.GetOpId(); opID != "" {
		ticket := s.startBackgroundCreate(bgCtx, cancel, release, spec, opID)
		accepted := &agentreplv1.CreateWorkspaceAccepted{OpId: opID}
		if ticket.Joined() {
			accepted.Joined = &agentreplv1.CreateWorkspaceJoined{Create: pendingCreateRef(ticket.ID())}
		}
		resp.Result = &agentreplv1.CreateWorkspaceResponse_Accepted{Accepted: accepted}
		s.log.Info("daemon.server.create_workspace", "accepted a create and detached it to the background",
			dlog.Context{"op_id": opID, "create_id": string(ticket.ID()), "joined": ticket.Joined()})
		return connect.NewResponse(resp), nil
	}

	defer cancel()
	defer release()
	created, err := s.deps.Verbs.RunCreate(bgCtx, s.deps.Verbs.EnterCreate(spec))
	var wait *workspace.NetworkWaitError
	if errors.As(err, &wait) {
		s.log.Info("daemon.server.create_workspace", "the create waits for the network; it completes once the network is restored",
			dlog.Context{"create_id": string(wait.ID), "evidence": string(wait.Evidence)})
		resp.Result = &agentreplv1.CreateWorkspaceResponse_WaitingForNetwork{
			WaitingForNetwork: &agentreplv1.CreateWorkspaceWaitingForNetwork{Create: pendingCreateRef(wait.ID)},
		}
		return connect.NewResponse(resp), nil
	}
	var turnWait *workspace.RequesterTurnWaitError
	if errors.As(err, &turnWait) {
		s.log.Info("daemon.server.create_workspace", "the create waits for its requester's turn to end; it completes once that turn has ended",
			dlog.Context{"create_id": string(turnWait.ID), "requester": string(turnWait.Requester)})
		resp.Result = &agentreplv1.CreateWorkspaceResponse_WaitingForRequesterTurn{
			WaitingForRequesterTurn: &agentreplv1.CreateWorkspaceWaitingForRequesterTurn{Create: pendingCreateRef(turnWait.ID)},
		}
		return connect.NewResponse(resp), nil
	}
	if err != nil {
		return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
	}
	resp.Result = &agentreplv1.CreateWorkspaceResponse_Success{Success: s.createdSuccess(created)}
	return connect.NewResponse(resp), nil
}

// createdSuccess is the success of a create that made CREATED. A NEW
// SESSION PARKED AT ITS COLD GATE (a fork of a conversation whose prompt
// cache is cold) holds the initial prompt at the gate, and the success says
// so, so the creator knows the user answers the gate before it runs (owner
// ruling, 2026-11-18).
func (s *server) createdSuccess(created wsm.Workspace) *agentreplv1.CreateWorkspaceSuccess {
	success := &agentreplv1.CreateWorkspaceSuccess{Workspace: created.Ref()}
	fields := dlog.Context{"workspace": string(created.ID), "dir": created.Dir}
	if cold, ok := s.deps.ColdGateOf(created.ID); ok {
		success.HeldAtColdGate = &agentreplv1.CreateWorkspaceHeldAtColdGate{ContextTokens: cold.GetContextTokens()}
		fields["held_at_cold_gate"] = true
		fields["context_tokens"] = cold.GetContextTokens()
	}
	s.log.Info("daemon.server.create_workspace", "created a workspace", fields)
	return success
}

// refuseUnadmitted answers a create the gate did not admit: transferring_away
// naming the successor the create is to be sent to, or standing_down when none
// is listening. Both are the stand-down's ordinary answer, never a fault.
func (s *server) refuseUnadmitted(rpc string, resp proto.Message, err error) *connect.Error {
	var closed *creategate.ClosedError
	if !errors.As(err, &closed) {
		return fail(s.log, rpc, err)
	}
	if closed.Successor != "" {
		return s.refuse(s.log, rpc, resp, s.fill(refusal{
			Arm:    workspace.ArmTransferringAway,
			Reason: err.Error(),
			Fields: map[string]any{"address": closed.Successor},
			Info:   true,
		}))
	}
	return s.refuse(s.log, rpc, resp, s.fill(refusal{Arm: "standing_down", Reason: err.Error(), Info: true}))
}

// requesterID is the requesting workspace's id, nil when the user asked.
// Whether it is registered is the create's to judge (unknown_requester).
// mergeQueueLeadCreateDetail is the requested_by_merge_queue_lead refusal's
// sentence, read by the lead's own agent.
const mergeQueueLeadCreateDetail = "the merge queue lead never creates a workspace of any kind: it does all of its work, every fix and every investigation, in its own session on its own branch, then finishes as its rules say"

// refuseLeadCreate refuses a create whose requester is its repository's
// merge queue lead, of every form, before anything is named or built: it never
// creates a workspace (owner ruling, 2026-11-18). The repository's lead creates
// workspaces as any workspace does, since it is the workspace the user works
// with (ruling B16); its production fixes are still dispatched through
// `agent-repld production-check dispatch`, which its prescription says. A
// requester the registry does not hold is the create's own to refuse later
// (unknown_requester); a failed read is answered as a failure.
func (s *server) refuseLeadCreate(ctx context.Context, rpc string, resp *agentreplv1.CreateWorkspaceResponse, requester *agentreplv1.WorkspaceRequester) (*connect.Error, bool) {
	id := requesterID(requester)
	if id == nil {
		return nil, false
	}
	record, ended, err := s.registryWorkspace(ctx, *id)
	switch {
	case ended, errors.Is(err, wsm.ErrNotFound):
		return nil, false
	case err != nil:
		return failResolution(s.log, rpc, fmt.Errorf("read the requester %s's lead standing: %w", *id, err)), true
	}
	if !record.LeadsMergeQueue() {
		return nil, false
	}
	return s.refuse(s.log, rpc, resp, s.fill(refusal{Arm: workspace.ArmRequestedByMergeQueueLead, Info: true, Reason: mergeQueueLeadCreateDetail,
		Fields: map[string]any{"workspace": record.Ref()}})), true
}

// bypassingCreateDetail is the requested_while_bypassing_queue refusal's
// sentence for the requester's agent.
const bypassingCreateDetail = "this workspace holds its repository's queue bypass mode, which never uses the merge queue and does its own work: " +
	"do this work in your own session and land it directly with land-direct.sh. A workspace the user explicitly asks for is created when the user sends the create as their own (-as-user)"

// refuseBypassingCreate refuses a create an agent's workspace asks for while
// it holds its repository's queue bypass mode (owner ruling, 2026-12-21): the
// mode does its own work, so nothing it creates can reach the merge queue. A
// create sent as the user's own names no requesting workspace and passes. A
// failed read of the standing is the rpc's failure.
func (s *server) refuseBypassingCreate(ctx context.Context, rpc string, resp *agentreplv1.CreateWorkspaceResponse, requester *agentreplv1.WorkspaceRequester) (*connect.Error, bool) {
	id := requesterID(requester)
	if id == nil {
		return nil, false
	}
	standing, err := s.deps.DB.QueueBypass(ctx, *id)
	switch {
	case errors.Is(err, wsm.ErrNotFound):
		return nil, false
	case err != nil:
		return failResolution(s.log, rpc, fmt.Errorf("read the requester %s's queue bypass standing: %w", *id, err)), true
	}
	if !standing.Holds {
		return nil, false
	}
	return s.refuse(s.log, rpc, resp, s.fill(refusal{Arm: workspace.ArmRequestedWhileBypassingQueue, Info: true, Reason: bypassingCreateDetail,
		Fields: map[string]any{"workspace": &workspacev1.WorkspaceRef{Id: string(*id)}}})), true
}

func requesterID(r *agentreplv1.WorkspaceRequester) *ids.WorkspaceID {
	asker := r.GetWorkspace()
	if asker == nil {
		return nil
	}
	id := ids.WorkspaceID(asker.GetWorkspace().GetId())
	return &id
}

// SubagentMakers answers which workspace spawned a subagent
// (subagentmaker.Finder): the session a subagent fork reads the subagent's
// own conversation from (agentrepl.v1.WorkspaceContextOriginSubagent).
type SubagentMakers interface {
	Find(ctx context.Context, repo wsm.RepoID, agentID string) (wsm.Workspace, error)
}

// subagentSpawner resolves the workspace whose session spawned the subagent
// AGENTID, read from disk. A subagent no workspace's session of REPOSITORY
// holds is refused (unknown_subagent). `done` reports that the caller must
// answer at once.
func (s *server) subagentSpawner(ctx context.Context, rpc string, resp *agentreplv1.CreateWorkspaceResponse, repository wsm.Repository, agentID string) (ids.WorkspaceID, *connect.Error, bool) {
	agentID = strings.TrimSpace(agentID)
	spawner, err := s.deps.SubagentMakers.Find(ctx, repository.ID, agentID)
	if errors.Is(err, subagentmaker.ErrNotFound) {
		return "", s.refuse(s.log, rpc, resp, s.fill(refusal{Arm: workspace.ArmUnknownSubagent, NotFound: true,
			Reason: fmt.Sprintf("no workspace's session of the repository holds the subagent %s", agentID),
			Fields: map[string]any{"agent_id": agentID}})), true
	}
	if err != nil {
		// The finder recorded the cause at ERROR.
		return "", fail(s.log, rpc, err), true
	}
	return spawner.ID, nil, false
}

// closeAfterOf resolves a one-shot's close-after workspace REF: it must be
// open, of REPOSITORY, and not the requester (unknown_close_after). `done`
// reports that the caller must answer at once.
func (s *server) closeAfterOf(ctx context.Context, rpc string, resp *agentreplv1.CreateWorkspaceResponse, repository wsm.Repository, requester *agentreplv1.WorkspaceRequester, ref *workspacev1.WorkspaceRef) (ids.WorkspaceID, *connect.Error, bool) {
	closes := ids.WorkspaceID(ref.GetId())
	refuseIt := func(reason string) (ids.WorkspaceID, *connect.Error, bool) {
		return "", s.refuse(s.log, rpc, resp, s.fill(refusal{Arm: workspace.ArmUnknownCloseAfter, NotFound: true,
			Reason: reason, Fields: map[string]any{"workspace": ref}})), true
	}
	if asker := requesterID(requester); asker != nil && *asker == closes {
		return refuseIt("a one-shot never closes the workspace that asked for it")
	}
	record, ended, err := s.registryWorkspace(ctx, closes)
	switch {
	case ended, errors.Is(err, wsm.ErrNotFound):
		return refuseIt(fmt.Sprintf("no workspace %s is registered", closes))
	case err != nil:
		return "", failResolution(s.log, rpc, fmt.Errorf("read the close-after workspace %s: %w", closes, err)), true
	case record.Finished:
		return refuseIt(fmt.Sprintf("the workspace %s is closed", closes))
	case record.Repo != repository.ID:
		return refuseIt(fmt.Sprintf("the workspace %s is of another repository", closes))
	}
	return closes, nil, false
}

// forkSourceID is the workspace whose conversation is forked, nil for a fresh
// one. Whether it is a workspace of the repository is the create's to judge
// (unknown_fork_source).
func forkSourceID(c *agentreplv1.WorkspaceContextOrigin) *ids.WorkspaceID {
	fork := c.GetFork()
	if fork == nil {
		return nil
	}
	id := ids.WorkspaceID(fork.GetWorkspace().GetId())
	return &id
}

// relationshipParent is a child's parent, nil for a peer. Whether the parent
// is registered, and whether a notice is owed it, is the create's to judge.
func relationshipParent(r *agentreplv1.WorkspaceRelationship) *ids.WorkspaceID {
	child := r.GetChild()
	if child == nil {
		return nil
	}
	id := ids.WorkspaceID(child.GetParent().GetId())
	return &id
}

// landingChoice is a request's explicit landing target -- nil when it names
// none, so the relationship's default applies -- and whether a primary
// landing is cut from origin. Every rpc that names a landing target reads it
// here, so a create and a retarget cannot read the same message two ways.
// Whether a named workspace may be landed into is the verb's to judge.
func landingChoice(t *agentreplv1.WorkspaceLandingTarget) (*wsm.LandingChoice, bool) {
	if t == nil {
		return nil, false
	}
	if into := t.GetWorkspace(); into != nil {
		id := ids.WorkspaceID(into.GetWorkspace().GetId())
		return &wsm.LandingChoice{Into: &id}, false
	}
	return &wsm.LandingChoice{}, t.GetPrimary().GetFromOrigin() != nil
}

// startBackgroundCreate enters SPEC as a create reporting on OPID and runs it
// to completion in its own goroutine under BGCTX, answering its ticket at once.
// The goroutine OWNS CANCEL and RELEASE: cancelling in the caller would tear
// bgCtx down the instant the caller returns, which is the very cancellation
// this detaches from, and the admission ticket is released only after the
// outcome is published. Every op-carrying create starts here, so none can
// drift into running under the request's context.
func (s *server) startBackgroundCreate(
	bgCtx context.Context,
	cancel context.CancelFunc,
	release func(),
	spec workspace.CreateSpec,
	opID string,
) *workspace.CreateTicket {
	reporter := s.CreateProgress(opID)
	spec.Progress = reporter
	ticket := s.deps.Verbs.EnterCreate(spec)
	inflight.Go(func() {
		defer cancel()
		defer release()
		s.runBackgroundCreate(bgCtx, ticket, reporter)
	})
	return ticket
}

// runBackgroundCreate performs an option-B create to completion and publishes
// its terminal outcome on the mutation-progress channel. It runs in its own
// goroutine under a context detached from the accepting request, so nothing the
// client does can cancel it; the daemon owns it to completion. A create held
// for the network has already said so on the op, and its outcome follows on
// the same op once the network is restored.
//
// A CREATE THAT PANICS IS ANSWERED FAILED ON ITS OP before the panic goes on
// (answerPanickedBackgroundCreate), so its requester reads a failure rather
// than an op whose stream simply ends.
func (s *server) runBackgroundCreate(ctx context.Context, ticket *workspace.CreateTicket, reporter workspace.CreateProgress) {
	defer s.answerPanickedBackgroundCreate(ticket, reporter)
	created, err := s.deps.Verbs.RunCreate(ctx, ticket)
	if workspace.IsNetworkWait(err) {
		s.log.Info("daemon.server.create_workspace", "the background create waits for the network; its outcome follows on its op",
			dlog.Context{"op_id": reporter.OpID(), "create_id": string(ticket.ID())})
		return
	}
	if workspace.IsRequesterTurnWait(err) {
		s.log.Info("daemon.server.create_workspace", "the background create waits for its requester's turn to end; its outcome follows on its op",
			dlog.Context{"op_id": reporter.OpID(), "create_id": string(ticket.ID())})
		return
	}
	if err != nil {
		reporter.Failed(err)
		return
	}
	reporter.Created(created)
}

// answerPanickedBackgroundCreate, deferred directly by runBackgroundCreate,
// answers a create that PANICKED: it records the panic, with the op, the
// create and the stack, publishes the op's Failed outcome naming the panic,
// and panics again with the original value. A panic is an invariant
// violation; the daemon does not carry on as if the create had merely failed.
// It does nothing for a create that did not panic.
func (s *server) answerPanickedBackgroundCreate(ticket *workspace.CreateTicket, reporter workspace.CreateProgress) {
	r := recover()
	if r == nil {
		return
	}
	panicked := &workspace.CreatePanicError{Value: r, Stack: debug.Stack()}
	s.log.Error("daemon.server.create_workspace", "a background create panicked: its op is answered failed, and the daemon panics again", dlog.Context{
		"op_id": reporter.OpID(), "create_id": string(ticket.ID()), "panic": fmt.Sprint(r), "stack": string(panicked.Stack),
	})
	reporter.Failed(panicked)
	panic(r)
}

// pendingCreateRef is a pending create's wire identity.
func pendingCreateRef(id workspace.PendingCreateID) *agentreplv1.PendingCreateRef {
	return &agentreplv1.PendingCreateRef{Id: string(id)}
}

// CreateProgress answers the reporter of a create's op: what relays its
// stages, its wait for the network and its outcome onto the mutation-progress
// channel. A held create a previous daemon recorded is answered on its op
// through it.
func (s *server) CreateProgress(opID string) workspace.CreateProgress {
	return createProgressReporter{server: s, opID: opID}
}

// publishCreated publishes a create's terminal success on OPID.
func (s *server) publishCreated(opID string, created wsm.Workspace) {
	s.log.Info("daemon.server.create_workspace", "created a workspace",
		dlog.Context{"workspace": string(created.ID), "dir": created.Dir, "op_id": opID})
	s.publishCreateStep(opID, &agentreplv1.WorkspaceCreateProgress{
		Step: &agentreplv1.WorkspaceCreateProgress_Succeeded{
			Succeeded: &agentreplv1.WorkspaceCreateSucceeded{Workspace: created.Ref(), Name: created.Name},
		},
	})
}

// publishCreateStep publishes one step of OPID's create.
func (s *server) publishCreateStep(opID string, step *agentreplv1.WorkspaceCreateProgress) {
	s.MutationProgress(&agentreplv1.WorkspaceMutationProgress{
		OpId:  opID,
		Event: &agentreplv1.WorkspaceMutationProgress_Create{Create: step},
	})
}

// publishCreateFailed maps a background create's error onto a terminal failure
// event, mirroring the synchronous form: a typed refusal it would have answered
// on `error`, or an internal error it would have failed the rpc with. The
// underlying cause is already in the daemon log (the verb records it at ERROR);
// an internal failure is re-surfaced here at ERROR too, because after the ack
// there is no rpc error left to carry it.
func (s *server) publishCreateFailed(rpc, opID string, err error) {
	failed := &agentreplv1.WorkspaceCreateFailed{}
	if resp := (&agentreplv1.CreateWorkspaceResponse{}); s.refuseOnto(s.log, rpc, resp, err) {
		failed.Cause = &agentreplv1.WorkspaceCreateFailed_Refusal{Refusal: resp.GetError()}
	}
	if failed.Cause == nil {
		s.log.Error("daemon.server.create_workspace", "a background create failed",
			dlog.Context{"op_id": opID, "cause": err.Error()})
		failed.Cause = &agentreplv1.WorkspaceCreateFailed_Internal{Internal: err.Error()}
	}
	s.publishCreateStep(opID, &agentreplv1.WorkspaceCreateProgress{
		Step: &agentreplv1.WorkspaceCreateProgress_Failed{Failed: failed},
	})
}

// createProgressReporter relays a create's stage transitions onto the
// mutation-progress channel, keyed on the op_id the create was accepted under.
// It satisfies workspace.CreateProgress, keeping the verb itself proto-free.
type createProgressReporter struct {
	server *server
	opID   string
}

func (r createProgressReporter) Stage(stage workspace.CreateStage) {
	wire := &agentreplv1.WorkspaceCreateStage{}
	switch stage {
	case workspace.CreateStageDerivingName:
		wire.Stage = &agentreplv1.WorkspaceCreateStage_DerivingName{DerivingName: &agentreplv1.WorkspaceCreateStageDerivingName{}}
	case workspace.CreateStageCreatingWorktree:
		wire.Stage = &agentreplv1.WorkspaceCreateStage_CreatingWorktree{CreatingWorktree: &agentreplv1.WorkspaceCreateStageCreatingWorktree{}}
	case workspace.CreateStageStartingSession:
		wire.Stage = &agentreplv1.WorkspaceCreateStage_StartingSession{StartingSession: &agentreplv1.WorkspaceCreateStageStartingSession{}}
	default:
		// An unmapped stage is a bug in this switch, not a client condition —
		// but a create's progress relay must never take the daemon down, so it
		// is surfaced loudly and the create proceeds unaffected.
		r.server.log.Error("daemon.server.create_workspace", "an unmapped create stage was reported; it was not relayed",
			dlog.Context{"op_id": r.opID, "stage": int(stage)})
		return
	}
	r.server.publishCreateStep(r.opID, &agentreplv1.WorkspaceCreateProgress{
		Step: &agentreplv1.WorkspaceCreateProgress_EnteredStage{EnteredStage: wire},
	})
}

// WaitingForNetwork publishes the create's wait for the network on the op.
func (r createProgressReporter) WaitingForNetwork(id workspace.PendingCreateID) {
	r.server.publishCreateStep(r.opID, &agentreplv1.WorkspaceCreateProgress{
		Step: &agentreplv1.WorkspaceCreateProgress_WaitingForNetwork{
			WaitingForNetwork: &agentreplv1.CreateWorkspaceWaitingForNetwork{Create: pendingCreateRef(id)},
		},
	})
}

// WaitingForRequesterTurn publishes that the create is held until its
// requester's turn ends.
func (r createProgressReporter) WaitingForRequesterTurn(id workspace.PendingCreateID) {
	r.server.publishCreateStep(r.opID, &agentreplv1.WorkspaceCreateProgress{
		Step: &agentreplv1.WorkspaceCreateProgress_WaitingForRequesterTurn{
			WaitingForRequesterTurn: &agentreplv1.CreateWorkspaceWaitingForRequesterTurn{Create: pendingCreateRef(id)},
		},
	})
}

// Created publishes the create's workspace on the op.
func (r createProgressReporter) Created(created wsm.Workspace) {
	r.server.publishCreated(r.opID, created)
}

// Failed publishes the create's failure on the op.
func (r createProgressReporter) Failed(err error) {
	r.server.publishCreateFailed("CreateWorkspace", r.opID, err)
}

// OpID is the op the reporter answers.
func (r createProgressReporter) OpID() string { return r.opID }

// openProgressReporter relays an open's stage transitions onto the
// mutation-progress channel, keyed on the op_id the request supplied. It
// satisfies workspace.OpenProgress, keeping the verb itself proto-free.
type openProgressReporter struct {
	server *server
	opID   string
}

func (r openProgressReporter) Stage(stage workspace.OpenStage) {
	wire := &agentreplv1.WorkspaceOpenStage{}
	switch stage {
	case workspace.OpenStageCheckingWorktree:
		wire.Stage = &agentreplv1.WorkspaceOpenStage_CheckingWorktree{CheckingWorktree: &agentreplv1.WorkspaceOpenStageCheckingWorktree{}}
	case workspace.OpenStageClearingClosed:
		wire.Stage = &agentreplv1.WorkspaceOpenStage_ClearingFinished{ClearingFinished: &agentreplv1.WorkspaceOpenStageClearingFinished{}}
	case workspace.OpenStageCheckingBuild:
		wire.Stage = &agentreplv1.WorkspaceOpenStage_CheckingBuild{CheckingBuild: &agentreplv1.WorkspaceOpenStageCheckingBuild{}}
	case workspace.OpenStageRestoringWorktree:
		wire.Stage = &agentreplv1.WorkspaceOpenStage_RestoringWorktree{RestoringWorktree: &agentreplv1.WorkspaceOpenStageRestoringWorktree{}}
	default:
		// An unmapped stage is a bug in this switch, not a client condition —
		// but an open's progress relay must never take the open down, so it is
		// surfaced loudly and the open proceeds unaffected.
		r.server.log.Error("daemon.server.open_workspace", "an unmapped open stage was reported; it was not relayed",
			dlog.Context{"op_id": r.opID, "stage": int(stage)})
		return
	}
	r.server.MutationProgress(&agentreplv1.WorkspaceMutationProgress{
		OpId: r.opID,
		Event: &agentreplv1.WorkspaceMutationProgress_Open{
			Open: &agentreplv1.WorkspaceOpenProgress{EnteredStage: wire},
		},
	})
}

// deployHooksOf renders a request's own deploy hooks, which the request's
// validation held to the config's rules (validateDeployHooks).
func deployHooksOf(hooks *agentreplv1.CreateWorkspaceDeployHooks) wsm.DeployHooks {
	return wsm.DeployHooks{PreDeploy: hooks.GetPreDeploy(), PostDeploy: hooks.GetPostDeploy()}
}

// priorityOf renders a wire priority as the registry's. The request's
// validation refused an unset level (validateWorkspacePriority), which reads
// as p3 here as it always has.
func priorityOf(p *agentreplv1.WorkspacePriority) wsm.Priority {
	if level, ok := prioritywire.Of(p); ok {
		return level
	}
	return wsm.PriorityP3
}

// RegisterWorkspace records a workspace Emacs announced. It is idempotent by
// normalized dir and is NOT a per-workspace verb: there is no ref to key on
// yet, so no ownership refusal applies.
func (s *server) RegisterWorkspace(
	ctx context.Context,
	req *connect.Request[agentreplv1.RegisterWorkspaceRequest],
) (*connect.Response[agentreplv1.RegisterWorkspaceResponse], error) {
	const rpc = "RegisterWorkspace"
	if err := validateRegisterWorkspaceRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.RegisterWorkspaceResponse{}
	record, err := s.deps.Verbs.Register(ctx, req.Msg.GetDir(), wsm.RegisterFacts{})
	if err != nil {
		return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
	}
	s.log.Info("daemon.server.register_workspace", "registered a workspace",
		dlog.Context{"workspace": string(record.ID), "dir": record.Dir})
	success, err := s.registered(ctx, rpc, record)
	if err != nil {
		return nil, connect.NewError(connect.CodeInternal, err)
	}
	resp.Result = &agentreplv1.RegisterWorkspaceResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}

// registered answers RECORD's registration: its ref. THE ONE SUCCESS both
// registration verbs answer, so a lone registration and a re-announcement
// cannot tell Emacs different things.
func (s *server) registered(_ context.Context, _ string, record wsm.Workspace) (*agentreplv1.RegisterWorkspaceSuccess, error) {
	return &agentreplv1.RegisterWorkspaceSuccess{Workspace: record.Ref()}, nil
}

// RegisterWorkspaces records every workspace Emacs re-announced at a link
// edge, in one call: each dir registered as RegisterWorkspace registers it,
// one after another, and the roster republished once. Every dir gets its own
// outcome, in request order. A refusal is the dir's `refused` arm, spelled
// exactly as RegisterWorkspace's error arm would spell it, and a fault is its
// `failed` arm, recorded at ERROR here, once.
func (s *server) RegisterWorkspaces(
	ctx context.Context,
	req *connect.Request[agentreplv1.RegisterWorkspacesRequest],
) (*connect.Response[agentreplv1.RegisterWorkspacesResponse], error) {
	const rpc = "RegisterWorkspaces"
	if err := validateRegisterWorkspacesRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.RegisterWorkspacesResponse{}
	for _, answer := range s.deps.Verbs.RegisterAll(ctx, req.Msg.GetDirs()) {
		resp.Outcomes = append(resp.Outcomes, s.registeredOutcome(ctx, rpc, answer))
	}
	s.log.Info("daemon.server.register_workspaces", "registered the re-announced workspaces",
		dlog.Context{"dirs": len(req.Msg.GetDirs())})
	return connect.NewResponse(resp), nil
}

// registeredOutcome renders one dir's RegisterAll answer as its outcome.
func (s *server) registeredOutcome(ctx context.Context, rpc string, answer workspace.Registered) *agentreplv1.RegisterWorkspacesOutcome {
	outcome := &agentreplv1.RegisterWorkspacesOutcome{Dir: answer.Dir}
	if answer.Err == nil {
		success, err := s.registered(ctx, rpc, answer.Record)
		if err != nil {
			outcome.Outcome = &agentreplv1.RegisterWorkspacesOutcome_Failed{
				Failed: &agentreplv1.RegisterWorkspacesFailed{Cause: err.Error()},
			}
			return outcome
		}
		outcome.Outcome = &agentreplv1.RegisterWorkspacesOutcome_Registered{Registered: success}
		return outcome
	}
	log := s.log.With(dlog.Context{"dir": answer.Dir})
	// A REFUSAL IS SPELLED AS RegisterWorkspace SPELLS IT: the same typed
	// refusal set onto the same error message.
	single := &agentreplv1.RegisterWorkspaceResponse{}
	if s.refuseOnto(log, rpc, single, answer.Err) {
		outcome.Outcome = &agentreplv1.RegisterWorkspacesOutcome_Refused{Refused: single.GetError()}
		return outcome
	}
	log.Error(rpc, "a re-announced workspace's registration failed", dlog.Context{"cause": answer.Err.Error()})
	outcome.Outcome = &agentreplv1.RegisterWorkspacesOutcome_Failed{
		Failed: &agentreplv1.RegisterWorkspacesFailed{Cause: answer.Err.Error()},
	}
	return outcome
}

// RegisterRepository records a repository resolved from any path inside it,
// and registers that repository's main worktree as an open workspace. It is
// NOT a per-workspace verb -- the REQUEST carries no ref to key on -- so no
// ownership refusal applies; the workspace in the answer is minted here,
// exactly as RegisterWorkspace mints the one it answers with.
func (s *server) RegisterRepository(
	ctx context.Context,
	req *connect.Request[agentreplv1.RegisterRepositoryRequest],
) (*connect.Response[agentreplv1.RegisterRepositoryResponse], error) {
	const rpc = "RegisterRepository"
	if err := validateRegisterRepositoryRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.RegisterRepositoryResponse{}
	registered, err := s.deps.Verbs.RegisterRepository(ctx, req.Msg.GetPath())
	if err != nil {
		return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
	}
	s.log.Info("daemon.server.register_repository", "registered a repository and its main worktree",
		dlog.Context{
			"path": req.Msg.GetPath(), "repository": string(registered.Repository.ID),
			"dir": registered.Repository.Dir, "already_known": registered.RepositoryAlreadyKnown,
			"workspace":               string(registered.Workspace.ID),
			"workspace_already_known": registered.WorkspaceAlreadyKnown,
		})
	resp.Result = &agentreplv1.RegisterRepositoryResponse_Success{
		Success: &agentreplv1.RegisterRepositorySuccess{
			Repository: &workspacev1.RepositoryRef{
				Id: string(registered.Repository.ID), Dir: registered.Repository.Dir,
			},
			AlreadyKnown:          registered.RepositoryAlreadyKnown,
			Workspace:             registered.Workspace.Ref(),
			WorkspaceAlreadyKnown: registered.WorkspaceAlreadyKnown,
		},
	}
	return connect.NewResponse(resp), nil
}

// ForgetRepository makes agent-repl stop knowing a repository, or every
// repository under a directory: their sessions stood down, then their records
// deleted, with no file touched (workspace.Verbs.ForgetRepository). Like
// RegisterRepository it carries no workspace ref, so the per-workspace
// refusals are the verb's, raised for the workspaces it found under the
// repository. The roster's new state arrives on its own stream.
func (s *server) ForgetRepository(
	ctx context.Context,
	req *connect.Request[agentreplv1.ForgetRepositoryRequest],
) (*connect.Response[agentreplv1.ForgetRepositoryResponse], error) {
	const rpc = "ForgetRepository"
	if err := validateForgetRepositoryRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.ForgetRepositoryResponse{}
	var forgotten []workspace.ForgottenRepository
	switch target := req.Msg.GetTarget().(type) {
	case *agentreplv1.ForgetRepositoryRequest_Containing:
		one, err := s.deps.Verbs.ForgetRepository(ctx, target.Containing.GetPath())
		if err != nil {
			return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
		}
		forgotten = []workspace.ForgottenRepository{one}
	case *agentreplv1.ForgetRepositoryRequest_Under:
		under, err := s.deps.Verbs.ForgetRepositoriesUnder(ctx, target.Under.GetDir())
		if err != nil {
			return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
		}
		forgotten = under
	default:
		panic(fmt.Sprintf("server: ForgetRepository target %T passed validation", target))
	}
	success := &agentreplv1.ForgetRepositorySuccess{}
	dirs := make([]string, 0, len(forgotten))
	for _, one := range forgotten {
		entry := &agentreplv1.ForgottenRepository{
			Repository: &workspacev1.RepositoryRef{Id: string(one.Repository.ID), Dir: one.Repository.Dir},
		}
		for _, ws := range one.Workspaces {
			entry.Workspaces = append(entry.Workspaces, ws.Ref())
		}
		success.Forgotten = append(success.Forgotten, entry)
		dirs = append(dirs, one.Repository.Dir)
	}
	s.log.Info("daemon.server.forget_repository", "forgot repositories", dlog.Context{"repositories": dirs})
	resp.Result = &agentreplv1.ForgetRepositoryResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}

// CreateProject makes a new project from the sidebar's new-project form: its
// directory, its repository with an empty first commit, and the repository
// registered with its main worktree open (workspace.Verbs.CreateProject). On
// success every Emacs is told to land on the new workspace
// (agentrepl.v1.DaemonProjectCreated); the answer itself moves nobody.
func (s *server) CreateProject(
	ctx context.Context,
	req *connect.Request[agentreplv1.CreateProjectRequest],
) (*connect.Response[agentreplv1.CreateProjectResponse], error) {
	const rpc = "CreateProject"
	if err := validateCreateProjectRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.CreateProjectResponse{}
	created, err := s.deps.Verbs.CreateProject(ctx, req.Msg.GetName(), projectKind(req.Msg))
	if err != nil {
		return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
	}
	ref := created.Workspace.Ref()
	// THE EDITOR LANDS, NEVER THE DAEMON. An Emacs that is not connected has
	// no frame to move; the project exists either way, and the roster draws it.
	reached := s.pushToEditors(rpc, &agentreplv1.WatchDaemonResponse{Push: &agentreplv1.WatchDaemonResponse_ProjectCreated{
		ProjectCreated: &agentreplv1.DaemonProjectCreated{Workspace: ref},
	}}, everyEditor, nil)
	s.log.Info("daemon.server.create_project", "made a project and asked the editors to land on it", dlog.Context{
		"name": req.Msg.GetName(), "repository": string(created.Repository.ID), "dir": created.Repository.Dir,
		"workspace": string(created.Workspace.ID), "editors": reached,
	})
	resp.Result = &agentreplv1.CreateProjectResponse_Success{
		Success: &agentreplv1.CreateProjectSuccess{
			Repository: &workspacev1.RepositoryRef{Id: string(created.Repository.ID), Dir: created.Repository.Dir},
			Workspace:  ref,
		},
	}
	return connect.NewResponse(resp), nil
}

// projectKind maps a validated CreateProjectRequest's kind onto the verb's.
func projectKind(req *agentreplv1.CreateProjectRequest) workspace.ProjectKind {
	switch req.GetKind().(type) {
	case *agentreplv1.CreateProjectRequest_Personal:
		return workspace.ProjectPersonal
	case *agentreplv1.CreateProjectRequest_Work:
		return workspace.ProjectWork
	}
	panic(fmt.Sprintf("invariant: a validated CreateProjectRequest carries kind %T", req.GetKind()))
}

// OpenWorkspace spawns a registered-but-closed workspace's session.
func (s *server) OpenWorkspace(
	ctx context.Context,
	req *connect.Request[agentreplv1.OpenWorkspaceRequest],
) (*connect.Response[agentreplv1.OpenWorkspaceResponse], error) {
	const rpc = "OpenWorkspace"
	began := time.Now()
	resp := &agentreplv1.OpenWorkspaceResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	// A client that minted an op_id also gets the open's STAGES, pushed onto
	// WatchDaemon keyed on it while this rpc is still in flight. A client that
	// minted none gets exactly the behavior it always had: no reporter, no
	// pushes. The terminal outcome stays on this answer either way.
	var progress workspace.OpenProgress
	if opID := req.Msg.GetOpId(); opID != "" {
		progress = openProgressReporter{server: s, opID: opID}
	}
	// A REVERT IS AN OPEN TOO: the same open runs, and the verb then queues
	// the merge-revert brief into the reopened session.
	open := s.deps.Verbs.Open
	if req.Msg.GetRevertMerge() != nil {
		open = s.deps.Verbs.OpenToRevertMerge
	}
	if err := open(ctx, subject.Record.ID, progress); err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	// THE OPEN IS TIMED TO ITS SESSION BEING UP, which is when the verb
	// returns: the live workspace_open latency.
	s.deps.Latencies.ObserveLatency(subject.Record.ID, runtimemetrics.WorkspaceOpen, time.Since(began).Seconds())
	// The verb moved the session's standing or the composer's gate; the host
	// view is recomposed from what the change left behind.
	s.PublishHostWorkspace(ctx, subject.Record.ID)
	resp.Result = &agentreplv1.OpenWorkspaceResponse_Success{
		Success: &agentreplv1.OpenWorkspaceSuccess{},
	}
	return connect.NewResponse(resp), nil
}

// WithdrawWorkspaceFinish takes back the workspace's standing finish request,
// answering whether one stood.
func (s *server) WithdrawWorkspaceFinish(
	ctx context.Context,
	req *connect.Request[agentreplv1.WithdrawWorkspaceFinishRequest],
) (*connect.Response[agentreplv1.WithdrawWorkspaceFinishResponse], error) {
	const rpc = "WithdrawWorkspaceFinish"
	if err := validateWorkspaceRequester("requester", req.Msg.GetRequester()); err != nil {
		return nil, err
	}
	resp := &agentreplv1.WithdrawWorkspaceFinishResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	withdrawn, err := s.deps.Verbs.WithdrawFinishRequest(ctx, subject.Record.ID, workspace.WithdrawnByRequest)
	if err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	success := &agentreplv1.WithdrawWorkspaceFinishSuccess{Outcome: &agentreplv1.WithdrawWorkspaceFinishSuccess_NoneStood{NoneStood: &agentreplv1.WithdrawWorkspaceFinishSuccessNoneStood{}}}
	if withdrawn {
		success.Outcome = &agentreplv1.WithdrawWorkspaceFinishSuccess_Withdrawn{Withdrawn: &agentreplv1.WithdrawWorkspaceFinishSuccessWithdrawn{}}
	}
	resp.Result = &agentreplv1.WithdrawWorkspaceFinishResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}

// KillWorkspace is the big red button for a session: forced session death,
// never blocking. The workspace stays open.
//
// A REQUEST CARRYING AN op_id IS ACKED AT ONCE (owner ruling, 2026-09-29):
// the fast half refuses what it must, the rpc answers `accepted`, and the
// session's death runs detached, its end pushed on mutation_progress. Without
// one the rpc answers once the session is dead.
func (s *server) KillWorkspace(
	ctx context.Context,
	req *connect.Request[agentreplv1.KillWorkspaceRequest],
) (*connect.Response[agentreplv1.KillWorkspaceResponse], error) {
	const rpc = "KillWorkspace"
	resp := &agentreplv1.KillWorkspaceResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	ws := subject.Record.ID
	teardown, err := s.deps.Verbs.BeginKill(ctx, ws)
	if err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	s.PublishHostWorkspace(ctx, ws)
	if opID := req.Msg.GetOpId(); opID != "" {
		s.runDetachedTeardown(ctx, subject.Log, rpc, opID, teardown, func(err error) {
			s.PublishHostWorkspace(context.Background(), ws)
			s.publishKillEnd(subject.Log, opID, err)
		})
		resp.Result = &agentreplv1.KillWorkspaceResponse_Accepted{
			Accepted: &agentreplv1.KillWorkspaceAccepted{OpId: opID},
		}
		return connect.NewResponse(resp), nil
	}
	if err := teardown(ctx); err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	// The verb moved the session's standing or the composer's gate; the host
	// view is recomposed from what the change left behind.
	s.PublishHostWorkspace(ctx, ws)
	resp.Result = &agentreplv1.KillWorkspaceResponse_Success{
		Success: &agentreplv1.KillWorkspaceSuccess{},
	}
	return connect.NewResponse(resp), nil
}

// runDetachedTeardown runs an accepted verb's teardown to completion in its
// own goroutine, under a context detached from the accepting request (a client
// that hangs up must never cut a session kill or a `git worktree remove`
// short), and hands its outcome to END.
func (s *server) runDetachedTeardown(ctx context.Context, log dlog.Logger, rpc, opID string, teardown workspace.Teardown, end func(error)) {
	bgCtx, cancel := s.backgroundContext(ctx)
	log.Info(opServerTeardown, "accepted the verb and detached its teardown", dlog.Context{"rpc": rpc, "op_id": opID})
	inflight.Go(func() {
		// The goroutine OWNS the cancel, as runBackgroundCreate's does.
		defer cancel()
		end(teardown(bgCtx))
	})
}

// publishKillEnd pushes an accepted kill's one terminal event. A failure is
// recorded at ERROR here: after the ack there is no rpc left to carry it.
func (s *server) publishKillEnd(log dlog.Logger, opID string, err error) {
	progress := &agentreplv1.WorkspaceKillProgress{}
	if err != nil {
		log.Error(opServerTeardown, "an accepted kill's teardown failed", dlog.Context{
			"rpc": "KillWorkspace", "op_id": opID, "cause": err.Error(),
		})
		progress.Step = &agentreplv1.WorkspaceKillProgress_Failed{Failed: &agentreplv1.WorkspaceKillFailed{Internal: err.Error()}}
	} else {
		log.Info(opServerTeardown, "an accepted kill's teardown finished", dlog.Context{"rpc": "KillWorkspace", "op_id": opID})
		progress.Step = &agentreplv1.WorkspaceKillProgress_Succeeded{Succeeded: &agentreplv1.WorkspaceKillSucceeded{}}
	}
	s.MutationProgress(&agentreplv1.WorkspaceMutationProgress{
		OpId:  opID,
		Event: &agentreplv1.WorkspaceMutationProgress_Kill{Kill: progress},
	})
}

// opServerTeardown records the detached teardown of an accepted kill.
const opServerTeardown = "daemon.server.workspace_teardown"

// finishRenames spells the queue's refusals as FinishWorkspace's own arms.
var finishRenames = map[string]string{
	merge.ArmAlreadyMerging: "already_deploying",
}

// FinishWorkspace ends a workspace, the one way a workspace ends, as its
// outcome says: a LANDING enqueues the deploy of the workspace's own branch,
// which runs in that workspace by its repository's deploy config and finishes
// it as landed once it deploys; a DELIVERED or ABANDONED finish ends it once it
// is quiet (finishEnding).
func (s *server) FinishWorkspace(
	ctx context.Context,
	req *connect.Request[agentreplv1.FinishWorkspaceRequest],
) (*connect.Response[agentreplv1.FinishWorkspaceResponse], error) {
	const rpc = "FinishWorkspace"
	if err := validateFinishWorkspaceRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.FinishWorkspaceResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	var success *agentreplv1.FinishWorkspaceSuccess
	switch outcome := req.Msg.GetOutcome().(type) {
	case *agentreplv1.FinishWorkspaceRequest_Land:
		success, cerr, done = s.finishLanding(ctx, subject, rpc, resp, req.Msg, outcome.Land)
	case *agentreplv1.FinishWorkspaceRequest_Delivered:
		success, cerr, done = s.finishEnding(ctx, subject, rpc, resp, req.Msg.GetRequester(), wsm.OutcomeDelivered, outcome.Delivered.GetStand(), outcome.Delivered.GetForce(), childrenPolicy(outcome.Delivered.GetDeparentChildren()))
	case *agentreplv1.FinishWorkspaceRequest_Abandoned:
		success, cerr, done = s.finishEnding(ctx, subject, rpc, resp, req.Msg.GetRequester(), wsm.OutcomeAbandoned, outcome.Abandoned.GetStand(), outcome.Abandoned.GetForce(), childrenPolicy(outcome.Abandoned.GetDeparentChildren()))
	default:
		panic(fmt.Sprintf("server: FinishWorkspace with outcome %T, which the request's validation refuses", outcome))
	}
	if done {
		return answer(resp, cerr)
	}
	// The verb moved the session's standing or the composer's gate; the host
	// view is recomposed from what the change left behind.
	s.PublishHostWorkspace(ctx, subject.Record.ID)
	resp.Result = &agentreplv1.FinishWorkspaceResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}

// finishLanding is a landing's finish: a deploy remediation or escalation
// lands directly, by its recorded role (merge.FinishRemediation); every other
// workspace's deploy joins its repository's merge queue. DONE reports that
// RESP or CERR holds the answer.
func (s *server) finishLanding(ctx context.Context, subject resolved, rpc string, resp *agentreplv1.FinishWorkspaceResponse, req *agentreplv1.FinishWorkspaceRequest, land *agentreplv1.FinishWorkspaceLand) (*agentreplv1.FinishWorkspaceSuccess, *connect.Error, bool) {
	remediation, err := s.deps.Merge.LandsDirectly(ctx, subject.Record.ID)
	if err != nil {
		subject.Log.Error("daemon.server.finish_workspace", "could not read whether the finishing workspace lands directly; nothing was finished", dlog.Context{"rpc": rpc, "error": err.Error()})
		return nil, connect.NewError(connect.CodeInternal, err), true
	}
	if remediation {
		if err := s.deps.Merge.FinishRemediation(ctx, subject.Record.ID, versionIncrement(land.GetVersionIncrement())); err != nil {
			return nil, s.answerRefusal(subject.Log, rpc, resp, err, finishRenames), true
		}
		return &agentreplv1.FinishWorkspaceSuccess{Outcome: &agentreplv1.FinishWorkspaceSuccess_LandingDirectly{LandingDirectly: &agentreplv1.FinishWorkspaceSuccessLandingDirectly{}}}, nil, false
	}
	placement, refused, cerr := s.finishPlacement(ctx, subject, rpc, resp, land)
	if refused || cerr != nil {
		return nil, cerr, true
	}
	if err := s.deps.Merge.Enqueue(ctx, finishRequest(subject.Record.ID, req.GetRequester(), land, placement)); err != nil {
		return nil, s.answerRefusal(subject.Log, rpc, resp, err, finishRenames), true
	}
	return &agentreplv1.FinishWorkspaceSuccess{Outcome: &agentreplv1.FinishWorkspaceSuccess_Queued{Queued: &agentreplv1.FinishWorkspaceSuccessQueued{}}}, nil, false
}

// finishEnding is a delivered or abandoned finish as OUTCOME: a workspace
// finishing itself always stands, finishing when its asking turn ends or once
// what else blocks it clears (workspace.FinishSelf); a finish asked to STAND
// stands while something that clears on its own blocks it
// (workspace.FinishStanding); any other is the one-time finish, refused while
// the workspace is not quiet (workspace.Finish). Each applies CHILDREN, the
// arm's `deparent_children` (childrenPolicy). DONE reports that RESP or CERR
// holds the answer.
func (s *server) finishEnding(ctx context.Context, subject resolved, rpc string, resp *agentreplv1.FinishWorkspaceResponse, requester *agentreplv1.WorkspaceRequester, outcome wsm.FinishOutcome, stand, force bool, children wsm.ChildrenPolicy) (*agentreplv1.FinishWorkspaceSuccess, *connect.Error, bool) {
	ws := subject.Record.ID
	success := &agentreplv1.FinishWorkspaceSuccess{Outcome: &agentreplv1.FinishWorkspaceSuccess_Finished{Finished: &agentreplv1.FinishWorkspaceSuccessFinished{}}}
	// A FINISH THAT STANDS answers what it waits on, and the daemon carries it
	// out once nothing blocks it (workspace.StandingFinishes).
	stands := func(waits *workspace.FinishWaits) {
		if waits != nil {
			success.Outcome = &agentreplv1.FinishWorkspaceSuccess_Stands{Stands: &agentreplv1.FinishWorkspaceSuccessStands{Waits: waits.Proto()}}
		}
	}
	by, asker := askerOf(requester)
	cause := wsm.FinishByAgent
	if by == merge.RequestedByUser {
		cause = wsm.FinishByUser
	}
	switch {
	case force:
		// Only the user's request reaches here (validateForcedFinish).
		if err := s.deps.Verbs.FinishForced(ctx, ws, outcome, children); err != nil {
			return nil, s.answerRefusal(subject.Log, rpc, resp, err, nil), true
		}
	case by == merge.RequestedByAgent && asker == ws:
		later, waits, err := s.deps.Verbs.FinishSelf(ctx, ws, outcome, children)
		if err != nil {
			return nil, s.answerRefusal(subject.Log, rpc, resp, err, nil), true
		}
		if later {
			success.Outcome = &agentreplv1.FinishWorkspaceSuccess_FinishesWhenTurnEnds{FinishesWhenTurnEnds: &agentreplv1.FinishWorkspaceSuccessFinishesWhenTurnEnds{}}
		}
		stands(waits)
	case stand:
		waits, err := s.deps.Verbs.FinishStanding(ctx, ws, cause, outcome, children)
		if err != nil {
			return nil, s.answerRefusal(subject.Log, rpc, resp, err, nil), true
		}
		stands(waits)
	default:
		if err := s.deps.Verbs.Finish(ctx, ws, cause, outcome, children); err != nil {
			return nil, s.answerRefusal(subject.Log, rpc, resp, err, nil), true
		}
	}
	return success, nil, false
}

// childrenPolicy is a delivered or abandoned arm's `deparent_children` as the
// family rule its finish applies: TRUE de-parents the open children, and
// FALSE -- what every request without the field carries -- holds for them.
func childrenPolicy(deparent bool) wsm.ChildrenPolicy {
	if deparent {
		return wsm.ChildrenDeparent
	}
	return wsm.ChildrenHold
}

// finishPlacement answers where SUBJECT's finish through the queue joins it:
// the placement its create fixed (wsm.Workspace.FinishPlacement), which a
// different one in REQ is refused against (`placement_conflicts_with_stored`,
// filled into RESP); else the one REQ names, which a finish with none fixed
// must (InvalidArgument). REFUSED reports that RESP holds the refusal. The
// stored placement is derived from the workspace's creation job, which the
// head does not carry, so the whole row is read (wsm.WorkspaceHead).
func (s *server) finishPlacement(ctx context.Context, subject resolved, rpc string, resp *agentreplv1.FinishWorkspaceResponse, req *agentreplv1.FinishWorkspaceLand) (*agentreplv1.MergeQueuePlacement, bool, *connect.Error) {
	record, err := s.wholeRow(ctx, subject)
	if err != nil {
		return nil, false, failResolution(subject.Log, rpc, err)
	}
	stored := storedPlacement(record.FinishPlacement)
	asked := req.GetPlacement()
	switch {
	case stored == nil:
		if err := validateQueuedFinishPlacement(req); err != nil {
			subject.Log.Warn("daemon.server.finish_workspace", "refused a finish through the merge queue that names no placement; nothing was finished", dlog.Context{"rpc": rpc})
			return nil, true, err
		}
		return asked, false, nil
	case asked == nil || proto.Equal(asked, stored):
		return stored, false, nil
	}
	subject.Log.Info("daemon.server.finish_workspace", "refused a finish whose placement differs from the one its create fixed; nothing was finished", dlog.Context{
		"rpc": rpc, "stored": string(record.FinishPlacement), "requested": asked.String()})
	resp.Result = &agentreplv1.FinishWorkspaceResponse_Error{Error: &agentreplv1.FinishWorkspaceError{Cause: &agentreplv1.FinishWorkspaceError_PlacementConflictsWithStored{
		PlacementConflictsWithStored: &agentreplv1.FinishWorkspacePlacementConflictsWithStored{Stored: stored, Requested: asked},
	}}}
	return nil, true, nil
}

// storedPlacement is the queue placement P fixes, nil for none.
func storedPlacement(p wsm.FinishPlacement) *agentreplv1.MergeQueuePlacement {
	switch p {
	case wsm.FinishPlacementFront:
		return &agentreplv1.MergeQueuePlacement{Place: &agentreplv1.MergeQueuePlacement_Front{Front: &agentreplv1.MergeQueuePlacementFront{}}}
	case wsm.FinishPlacementBack:
		return &agentreplv1.MergeQueuePlacement{Place: &agentreplv1.MergeQueuePlacement_Back{Back: &agentreplv1.MergeQueuePlacementBack{}}}
	}
	return nil
}

// finishPlacementOf is the placement a create fixes from P, the zero value
// for none. The request's validation refused a placement behind a merge.
func finishPlacementOf(p *agentreplv1.MergeQueuePlacement) wsm.FinishPlacement {
	switch {
	case p.GetFront() != nil:
		return wsm.FinishPlacementFront
	case p.GetBack() != nil:
		return wsm.FinishPlacementBack
	}
	return wsm.FinishPlacementAsked
}

// finishRequest reads a landing into the orchestrator's request: the
// workspace's own branch, in place, asked by REQUESTER and joining the queue
// at PLACEMENT. It finishes the workspace as landed once its deploy succeeds.
func finishRequest(ws ids.WorkspaceID, requester *agentreplv1.WorkspaceRequester, req *agentreplv1.FinishWorkspaceLand, placement *agentreplv1.MergeQueuePlacement) merge.Request {
	out := merge.Request{Workspace: ws}
	out.By, out.Asker = askerOf(requester)
	out.Source = wsm.MergeSource{Kind: wsm.MergeSourceOwnBranch}
	out.Source.Front = placement.GetFront() != nil
	out.PlaceBehind = placedBehind(placement)
	out.Source.Version = versionIncrement(req.GetVersionIncrement())
	out.Source.ProfileGate = req.GetProfileGate()
	return out
}

// placedBehind is the merge a placement puts this one directly behind, by
// the name the queue lists it under; "" for a placement at the back or the
// front.
func placedBehind(p *agentreplv1.MergeQueuePlacement) string {
	return strings.TrimSpace(p.GetBehind().GetMerge())
}

// askerOf is who asked, as the merge queue reads it: the user, or a
// workspace's agent and that workspace.
func askerOf(r *agentreplv1.WorkspaceRequester) (merge.Requester, ids.WorkspaceID) {
	if id := requesterID(r); id != nil {
		return merge.RequestedByAgent, *id
	}
	return merge.RequestedByUser, ""
}

// versionIncrement reads the request's version increment, nil when it carries
// none. The request's validation refused a malformed one before this.
func versionIncrement(v *agentreplv1.MergeWorkspaceVersionIncrement) *wsm.VersionIncrement {
	if v == nil {
		return nil
	}
	out := &wsm.VersionIncrement{ChangelogLine: v.GetChangelogLine()}
	switch v.GetIncrement().(type) {
	case *agentreplv1.MergeWorkspaceVersionIncrement_Minor:
		out.Part = semver.Minor
	case *agentreplv1.MergeWorkspaceVersionIncrement_Patch:
		out.Part = semver.Patch
	}
	return out
}

// RestartWorkspace bounces the workspace's shim and reloads its webapp page,
// immediately: there is no graceful mode.
func (s *server) RestartWorkspace(
	ctx context.Context,
	req *connect.Request[agentreplv1.RestartWorkspaceRequest],
) (*connect.Response[agentreplv1.RestartWorkspaceResponse], error) {
	const rpc = "RestartWorkspace"
	resp := &agentreplv1.RestartWorkspaceResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	if req.Msg.GetWhenIdle() {
		return s.restartWhenIdle(ctx, subject, resp)
	}
	if err := s.deps.Verbs.Restart(ctx, subject.Record.ID); err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	return s.restarted(ctx, subject.Record.ID, resp)
}

// restartWhenIdle runs RestartWorkspace's `when_idle` mode: the restart ran at
// once (`success`), or was scheduled behind the work it names (`scheduled`).
func (s *server) restartWhenIdle(
	ctx context.Context,
	subject resolved,
	resp *agentreplv1.RestartWorkspaceResponse,
) (*connect.Response[agentreplv1.RestartWorkspaceResponse], error) {
	idle, err := s.deps.Verbs.RestartWhenIdle(ctx, subject.Record.ID)
	if err != nil {
		return answer(resp, s.answerRefusal(subject.Log, "RestartWorkspace", resp, err, nil))
	}
	if !idle.Scheduled {
		return s.restarted(ctx, subject.Record.ID, resp)
	}
	resp.Result = &agentreplv1.RestartWorkspaceResponse_Scheduled{
		Scheduled: &agentreplv1.RestartWorkspaceScheduled{
			TurnInFlight:   idle.TurnInFlight,
			DetachedWork:   uint32(idle.DetachedWork),
			AlreadyPending: idle.AlreadyPending,
		},
	}
	return connect.NewResponse(resp), nil
}

// restarted answers a restart that ran.
func (s *server) restarted(
	ctx context.Context,
	ws ids.WorkspaceID,
	resp *agentreplv1.RestartWorkspaceResponse,
) (*connect.Response[agentreplv1.RestartWorkspaceResponse], error) {
	// The verb moved the session's standing or the composer's gate; the host
	// view is recomposed from what the change left behind.
	s.PublishHostWorkspace(ctx, ws)
	resp.Result = &agentreplv1.RestartWorkspaceResponse_Success{
		Success: &agentreplv1.RestartWorkspaceSuccess{},
	}
	return connect.NewResponse(resp), nil
}

// ParkWorkspace stands the workspace's session down as the keep-alive cycle
// does, under the cycle's own rules (endpoint_park_workspace.proto). The
// stand-down is asked with the beat at now, so a real turn that ran before
// the ask never keeps the session up; one that runs after it does.
func (s *server) ParkWorkspace(
	ctx context.Context,
	req *connect.Request[agentreplv1.ParkWorkspaceRequest],
) (*connect.Response[agentreplv1.ParkWorkspaceResponse], error) {
	const rpc = "ParkWorkspace"
	resp := &agentreplv1.ParkWorkspaceResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	s.deps.Drain.CycleDown(subject.Record.ID, time.Now())
	subject.Log.Info("daemon.server.park_workspace", "asked for the workspace's session to be parked as the keep-alive cycle parks it", nil)
	resp.Result = &agentreplv1.ParkWorkspaceResponse_Success{Success: &agentreplv1.ParkWorkspaceSuccess{}}
	return connect.NewResponse(resp), nil
}

// SelectWorkspace records the user's switch to this workspace and clears its
// attention marker. It is idempotent.
func (s *server) SelectWorkspace(
	ctx context.Context,
	req *connect.Request[agentreplv1.SelectWorkspaceRequest],
) (*connect.Response[agentreplv1.SelectWorkspaceResponse], error) {
	const rpc = "SelectWorkspace"
	resp := &agentreplv1.SelectWorkspaceResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	selected, cerr := s.selectSubject(ctx, rpc, subject, selectSwitch(req.Msg), req.Msg.GetReveal(), resp)
	if selected == nil {
		return answer(resp, cerr)
	}
	resp.Result = &agentreplv1.SelectWorkspaceResponse_Success{Success: selected}
	return connect.NewResponse(resp), nil
}

// SelectInEditor relays a page's row click to the editor, which makes the
// switch exactly as it makes a key's (endpoint_select_in_editor.proto): the
// frame moves on the request, rather than after the roster push a select here
// would provoke. A workspace no host stream holds has no tab to move to, and
// is selected here instead, exactly as SelectWorkspace selects it.
//
// THE ROUTE IS DECIDED BY THE EVENT'S OWN DELIVERY (publish.Events.Emit): the
// daemon selects only when the relay reached no host stream at all, so a click
// is never both relayed and selected, and never neither.
//
// A REVEAL THE CLICK CARRIES is asked of the page on either route: as the click
// is relayed, since the editor's own select carries none, or with the daemon's
// select, exactly as SelectWorkspace reveals it.
//
// A FEED'S JUMP (followed_from) is a link the reader followed in that
// workspace's page, which is recorded first as the user's interaction with it (recordLinkFollowed).
func (s *server) SelectInEditor(
	ctx context.Context,
	req *connect.Request[agentreplv1.SelectInEditorRequest],
) (*connect.Response[agentreplv1.SelectInEditorResponse], error) {
	const rpc = "SelectInEditor"
	resp := &agentreplv1.SelectInEditorResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	// A FEED'S JUMP NAMES THE PAGE IT WAS CLICKED IN, which is resolved as the
	// subject is and told it was read before either route switches.
	if from := req.Msg.GetFollowedFrom(); from != nil {
		source, cerr, done := s.subjectForField(ctx, rpc, "followed_from", from, resp)
		if done {
			return answer(resp, cerr)
		}
		s.recordLinkFollowed(ctx, source.Log, rpc, source.Record.ID)
	}
	reveal := req.Msg.GetReveal()
	narrow := req.Msg.GetNarrowKeys()
	if heard := s.pushSelectRequested(subject.Record.Ref(), narrow); heard > 0 {
		subject.Log.Info(rpc, "relayed a row click to the editor, which makes the switch",
			dlog.Context{"editors": heard, "reveal": reveal.GetValue(), "narrow_keys": narrow != nil})
		if reveal.GetValue() != "" {
			s.revealRow(subject.Log, subject.Record.ID, reveal)
		}
		resp.Result = &agentreplv1.SelectInEditorResponse_Success{Success: &agentreplv1.SelectInEditorSuccess{
			Route: &agentreplv1.SelectInEditorSuccess_Relayed{Relayed: &agentreplv1.SelectInEditorRelayed{}},
		}}
		return connect.NewResponse(resp), nil
	}
	subject.Log.Info(rpc, "no Emacs daemon stream stands; the daemon selects the workspace", nil)
	selected, cerr := s.selectSubject(ctx, rpc, subject, workspace.Switch{History: workspace.RecordSelection, NarrowKeys: narrow != nil}, reveal, resp)
	if selected == nil {
		return answer(resp, cerr)
	}
	resp.Result = &agentreplv1.SelectInEditorResponse_Success{Success: &agentreplv1.SelectInEditorSuccess{
		Route: &agentreplv1.SelectInEditorSuccess_Selected{Selected: selected},
	}}
	return connect.NewResponse(resp), nil
}

// LoadPageInEditor relays the webhost's load button to the editor, which
// loads the held-back page (endpoint_load_page_in_editor.proto): the editor
// owns which pages the host holds, so the daemon only carries the click.
// A workspace no host stream holds has no editor to load its page, and is
// refused `no_editor`.
func (s *server) LoadPageInEditor(
	ctx context.Context,
	req *connect.Request[agentreplv1.LoadPageInEditorRequest],
) (*connect.Response[agentreplv1.LoadPageInEditorResponse], error) {
	const rpc = "LoadPageInEditor"
	resp := &agentreplv1.LoadPageInEditorResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	heard := s.pushLoadPageRequested(subject.Record.ID)
	if heard == 0 {
		subject.Log.Warn(rpc, "no host stream holds the workspace, so no editor loads its page", nil)
		resp.Result = &agentreplv1.LoadPageInEditorResponse_Error{Error: &agentreplv1.LoadPageInEditorError{
			Cause: &agentreplv1.LoadPageInEditorError_NoEditor{NoEditor: &agentreplv1.LoadPageInEditorNoEditor{}},
		}}
		return connect.NewResponse(resp), nil
	}
	subject.Log.Info(rpc, "relayed a load button's click to the editor, which loads the page",
		dlog.Context{"host_streams": heard})
	resp.Result = &agentreplv1.LoadPageInEditorResponse_Success{Success: &agentreplv1.LoadPageInEditorSuccess{}}
	return connect.NewResponse(resp), nil
}

// selectSwitch is what a SelectWorkspace request states about the user's
// switch: whether it keeps the selection history, when it began, and whether
// it narrows the number keys to the selected space (a shift-click).
func selectSwitch(req *agentreplv1.SelectWorkspaceRequest) workspace.Switch {
	sw := workspace.Switch{History: workspace.RecordSelection}
	if req.GetKeepSelectionHistory() {
		sw.History = workspace.KeepSelectionHistory
	}
	if req.SwitchStartedAtMs != nil {
		at := time.UnixMilli(req.GetSwitchStartedAtMs())
		sw.StartedAt = &at
	}
	sw.NarrowKeys = req.GetNarrowKeys() != nil
	if rb := req.GetRollback(); rb != nil {
		sw.Rollback = &workspace.Rollback{Unshown: ids.WorkspaceID(rb.GetUnshown().GetId()), Cause: rollbackCause(rb.GetCause())}
	}
	return sw
}

// rollbackCause names a rollback's cause for the record: the arm, and the
// editor's error when its switch signalled. Set with no arm is a cause this
// revision does not name.
func rollbackCause(cause *agentreplv1.SelectionRollbackCause) string {
	switch c := cause.GetCause().(type) {
	case *agentreplv1.SelectionRollbackCause_NoPerspective:
		return "no_perspective"
	case *agentreplv1.SelectionRollbackCause_SwitchFailed:
		return "switch_failed: " + c.SwitchFailed.GetError()
	case nil:
		return "unnamed"
	default:
		return fmt.Sprintf("unknown %T", c)
	}
}

// selectSubject is THE ONE SELECT a client's request makes of the daemon:
// SelectWorkspace's, and SelectInEditor's for a workspace no editor holds. It
// selects SUBJECT under SW and reveals REVEAL's row when it is set, and
// answers the success to send. A nil success is no selection: a refusal set
// onto RESP's error arm with a nil error, or the error to answer.
func (s *server) selectSubject(
	ctx context.Context,
	rpc string,
	subject resolved,
	sw workspace.Switch,
	reveal *frontendv1.FeedId,
	resp proto.Message,
) (*agentreplv1.SelectWorkspaceSuccess, *connect.Error) {
	if err := s.deps.Verbs.Select(ctx, subject.Record.ID, sw); err != nil {
		// A CALLER THAT LEFT IS NOT A FAILURE. A user switching workspaces
		// quickly cancels the select of the one they switched away from while
		// its revival runs; the revival goes on without it, and the answer
		// has nobody to reach.
		if ctx.Err() != nil && errors.Is(err, ctx.Err()) {
			subject.Log.Info(rpc, "the caller left before the select finished", dlog.Context{"cause": err.Error()})
			return nil, connect.NewError(connect.CodeCanceled, err)
		}
		return nil, s.answerRefusal(subject.Log, rpc, resp, err, nil)
	}
	// THE USER CHOSE A WORKSPACE (a switch in Emacs, a handed banner's click),
	// so no banner made before the choice may steer a later return to Emacs.
	s.deps.Banners.Forget("a workspace was selected")
	// A ROW THE SELECTION NAMES is revealed on the selected workspace's page
	// (an async merge's queue entry opening its bubble in the requester).
	if reveal.GetValue() != "" {
		s.revealRow(subject.Log, subject.Record.ID, reveal)
	}
	// THE REVISION IS READ AFTER THE STAMP, whose render published under the
	// resolver's lock (sidebar.Resolver.Revision): every roster at it or later
	// carries this selection, so the editor that moved on it is never moved
	// back by a roster from before it.
	return &agentreplv1.SelectWorkspaceSuccess{RosterRevision: s.deps.Sidebar.Revision()}, nil
}

// ReportUserInteraction records that the user interacted with this workspace:
// its row is viewed until its next status change, on any status, and its
// interaction instant is the recency the editor's walk orders by. It is
// idempotent, and its senders are the editor and the workspace's page, which
// each report only the user's own acts.
func (s *server) ReportUserInteraction(
	ctx context.Context,
	req *connect.Request[agentreplv1.ReportUserInteractionRequest],
) (*connect.Response[agentreplv1.ReportUserInteractionResponse], error) {
	const rpc = "ReportUserInteraction"
	if err := validateReportUserInteractionRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.ReportUserInteractionResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	if err := s.deps.Verbs.RecordInteraction(ctx, subject.Record.ID, interactionOf(req.Msg.GetInteraction())); err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	resp.Result = &agentreplv1.ReportUserInteractionResponse_Success{
		Success: &agentreplv1.ReportUserInteractionSuccess{},
	}
	return connect.NewResponse(resp), nil
}

// interactionOf names the kind of the user's interaction for the record. The
// request's kind is validated set (validateReportUserInteractionRequest), and
// this build knows every arm the message declares.
func interactionOf(u *agentreplv1.UserInteraction) workspace.Interaction {
	switch kind := u.GetKind().(type) {
	case *agentreplv1.UserInteraction_FeedScrolled:
		return workspace.InteractionFeedScrolled
	case *agentreplv1.UserInteraction_ComposerTyped:
		return workspace.InteractionComposerTyped
	case *agentreplv1.UserInteraction_FeedNavigated:
		return workspace.InteractionFeedNavigated
	case *agentreplv1.UserInteraction_LeftWithDraft:
		return workspace.InteractionLeftWithDraft
	default:
		panic(fmt.Sprintf("ReportUserInteraction: unhandled interaction arm %T", kind))
	}
}

// SetWorkspacePriority sets or clears the roster's ordering priority. An unset
// priority is the CLEAR spelling.
func (s *server) SetWorkspacePriority(
	ctx context.Context,
	req *connect.Request[agentreplv1.SetWorkspacePriorityRequest],
) (*connect.Response[agentreplv1.SetWorkspacePriorityResponse], error) {
	const rpc = "SetWorkspacePriority"
	if err := validateSetWorkspacePriorityRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.SetWorkspacePriorityResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	var priority *wsm.Priority
	if req.Msg.Priority != nil {
		value := priorityOf(req.Msg.GetPriority())
		priority = &value
	}
	if err := s.deps.Verbs.SetPriority(ctx, subject.Record.ID, priority); err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	resp.Result = &agentreplv1.SetWorkspacePriorityResponse_Success{
		Success: &agentreplv1.SetWorkspacePrioritySuccess{},
	}
	return connect.NewResponse(resp), nil
}

// ChangeWorkspaceLinks stores, relabels or removes one of the workspace's
// links, relabels several at once, names the ones the topbar's summary menu shows, or clears them all,
// and answers every link the workspace then holds. The new menu arrives on the
// topbar stream.
func (s *server) ChangeWorkspaceLinks(
	ctx context.Context,
	req *connect.Request[agentreplv1.ChangeWorkspaceLinksRequest],
) (*connect.Response[agentreplv1.ChangeWorkspaceLinksResponse], error) {
	const rpc = "ChangeWorkspaceLinks"
	if err := validateChangeWorkspaceLinksRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.ChangeWorkspaceLinksResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	ws := subject.Record.ID
	var links []wsm.WorkspaceLink
	var err error
	switch change := req.Msg.GetChange().(type) {
	case *agentreplv1.ChangeWorkspaceLinksRequest_Set:
		owned := change.Set.GetOwnership().GetOwned()
		links, err = s.deps.Verbs.SetLink(ctx, ws, change.Set.GetUrl(), change.Set.GetLabel(), owned != nil, owned.GetAnnounces().GetUrl())
	case *agentreplv1.ChangeWorkspaceLinksRequest_Remove:
		links, err = s.deps.Verbs.RemoveLink(ctx, ws, change.Remove.GetUrl())
	case *agentreplv1.ChangeWorkspaceLinksRequest_Show:
		links, err = s.deps.Verbs.ShowLinks(ctx, ws, change.Show.GetUrls())
	case *agentreplv1.ChangeWorkspaceLinksRequest_Clear:
		links, err = s.deps.Verbs.ClearLinks(ctx, ws)
	case *agentreplv1.ChangeWorkspaceLinksRequest_Relabel:
		labels := make([]wsm.LinkLabel, len(change.Relabel.GetLabels()))
		for i, l := range change.Relabel.GetLabels() {
			labels[i] = wsm.LinkLabel{URL: l.GetUrl(), Label: l.GetLabel()}
		}
		links, err = s.deps.Verbs.RelabelLinks(ctx, ws, labels)
	}
	if err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	resp.Result = &agentreplv1.ChangeWorkspaceLinksResponse_Success{
		Success: &agentreplv1.ChangeWorkspaceLinksSuccess{Links: workspace.LinksView(links, s.deps.Verbs.LinkFollowsOf(ctx, ws, links))},
	}
	return connect.NewResponse(resp), nil
}

// SetWorkspaceName renames the workspace totally: its branch and directory
// move with its name, now or at its next freeness (workspace.Verbs.SetName).
// The new name arrives on the roster and topbar streams, and the moved
// directory on the roster once the move has run.
func (s *server) SetWorkspaceName(
	ctx context.Context,
	req *connect.Request[agentreplv1.SetWorkspaceNameRequest],
) (*connect.Response[agentreplv1.SetWorkspaceNameResponse], error) {
	const rpc = "SetWorkspaceName"
	if err := validateSetWorkspaceNameRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.SetWorkspaceNameResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	renamed, err := s.deps.Verbs.SetName(ctx, subject.Record.ID, req.Msg.GetName())
	if err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	resp.Result = &agentreplv1.SetWorkspaceNameResponse_Success{
		Success: &agentreplv1.SetWorkspaceNameSuccess{Name: renamed.Name, RosterRevision: s.deps.Sidebar.Revision(), Move: renameMove(renamed)},
	}
	return connect.NewResponse(resp), nil
}

// renameMove is where RENAMED's move stands, on the wire.
func renameMove(renamed workspace.Renamed) *agentreplv1.SetWorkspaceNameMove {
	switch renamed.Move {
	case workspace.MoveOwed:
		return &agentreplv1.SetWorkspaceNameMove{State: &agentreplv1.SetWorkspaceNameMove_Owed{
			Owed: &agentreplv1.SetWorkspaceNameMoveOwed{Branch: renamed.To.Branch, Dir: renamed.To.Dir}}}
	case workspace.MoveMoved:
		return &agentreplv1.SetWorkspaceNameMove{State: &agentreplv1.SetWorkspaceNameMove_Moved{
			Moved: &agentreplv1.SetWorkspaceNameMoved{Branch: renamed.To.Branch, Dir: renamed.To.Dir}}}
	case workspace.MoveNone:
		return &agentreplv1.SetWorkspaceNameMove{State: &agentreplv1.SetWorkspaceNameMove_None{None: &agentreplv1.SetWorkspaceNameMoveNone{}}}
	}
	panic(fmt.Sprintf("SetWorkspaceName: a rename's move %d has no wire arm", renamed.Move))
}

// SetWorkspaceSummary records the long and short summary of a workspace's
// task its agent set, and draws it in the workspace's topbar.
func (s *server) SetWorkspaceSummary(
	ctx context.Context,
	req *connect.Request[agentreplv1.SetWorkspaceSummaryRequest],
) (*connect.Response[agentreplv1.SetWorkspaceSummaryResponse], error) {
	const rpc = "SetWorkspaceSummary"
	if err := validateSetWorkspaceSummaryRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.SetWorkspaceSummaryResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	summary, err := s.deps.Verbs.SetSummary(ctx, subject.Record.ID,
		wsm.WorkspaceSummary{Long: req.Msg.GetLongSummary(), Short: req.Msg.GetShortSummary()})
	if err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	resp.Result = &agentreplv1.SetWorkspaceSummaryResponse_Success{
		Success: &agentreplv1.SetWorkspaceSummarySuccess{LongSummary: summary.Long, ShortSummary: summary.Short},
	}
	return connect.NewResponse(resp), nil
}

// SetWorkspaceActivity records the one sentence a workspace's agent set to
// say what its last turn did, and draws it on the workspace's row in its
// parent's footer.
func (s *server) SetWorkspaceActivity(
	ctx context.Context,
	req *connect.Request[agentreplv1.SetWorkspaceActivityRequest],
) (*connect.Response[agentreplv1.SetWorkspaceActivityResponse], error) {
	const rpc = "SetWorkspaceActivity"
	if err := validateSetWorkspaceActivityRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.SetWorkspaceActivityResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	activity, err := s.deps.Verbs.SetActivity(ctx, subject.Record.ID, req.Msg.GetActivity())
	if err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	resp.Result = &agentreplv1.SetWorkspaceActivityResponse_Success{
		Success: &agentreplv1.SetWorkspaceActivitySuccess{Activity: activity},
	}
	return connect.NewResponse(resp), nil
}

// ValidateWorkspaceName judges a supplied name by the naming rule a create and
// a rename refuse with (workspace.ValidateSuppliedName), so a client asks
// while the user can still edit the name and holds no copy of the rule. A
// read: nothing is recorded or reserved, and whether the name is free stays
// the create's to decide.
func (s *server) ValidateWorkspaceName(
	_ context.Context,
	req *connect.Request[agentreplv1.ValidateWorkspaceNameRequest],
) (*connect.Response[agentreplv1.ValidateWorkspaceNameResponse], error) {
	const op = "daemon.server.validate_workspace_name"
	if err := validateValidateWorkspaceNameRequest(req.Msg); err != nil {
		return nil, err
	}
	supplied := strings.TrimSpace(req.Msg.GetName())
	success := &agentreplv1.ValidateWorkspaceNameSuccess{}
	if breach := workspace.ValidateSuppliedName(supplied); breach != nil {
		s.log.Debug(op, "the supplied name breaks the naming rule", dlog.Context{
			"name": supplied, "component": breach.Component, "rule": string(breach.Rule),
		})
		// THE BREACH IS FILLED AS THE CREATE'S REFUSAL IS (setArm), so the
		// read and the refusal spell CreateWorkspaceInvalidName alike.
		if !setArm(success.ProtoReflect(), "invalid", breach.Fields(supplied)) {
			panic(fmt.Sprintf("ValidateWorkspaceName: the breach %+v has no CreateWorkspaceInvalidName spelling", breach))
		}
	} else {
		s.log.Debug(op, "the supplied name keeps the naming rule", dlog.Context{"name": supplied})
		success.Verdict = &agentreplv1.ValidateWorkspaceNameSuccess_Legal{Legal: &agentreplv1.ValidateWorkspaceNameLegal{}}
	}
	return connect.NewResponse(&agentreplv1.ValidateWorkspaceNameResponse{
		Result: &agentreplv1.ValidateWorkspaceNameResponse_Success{Success: success},
	}), nil
}

// ListCreationModels answers the models a create in a repository may name:
// the catalog of the login its workspace would spend as, read by the very
// verb CreateWorkspace's model check reads (workspace.CreationCatalog). A
// read: nothing is recorded and no session starts.
func (s *server) ListCreationModels(
	ctx context.Context,
	req *connect.Request[agentreplv1.ListCreationModelsRequest],
) (*connect.Response[agentreplv1.ListCreationModelsResponse], error) {
	const rpc = "ListCreationModels"
	if err := validateListCreationModelsRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.ListCreationModelsResponse{}
	repository, cerr, done := s.resolveRepository(ctx, rpc, resp, req.Msg.GetRepository())
	if done {
		return answer(resp, cerr)
	}
	catalog, err := s.deps.Verbs.CreationCatalog(ctx, repository.Dir)
	if err != nil {
		return nil, fail(s.log, rpc, err)
	}
	success := &agentreplv1.ListCreationModelsSuccess{ConfigDir: catalog.ConfigDir}
	if catalog.Known {
		success.Catalog = &agentreplv1.ListCreationModelsSuccess_Known{
			Known: &agentreplv1.ListCreationModelsKnown{Options: catalog.Options},
		}
	} else {
		success.Catalog = &agentreplv1.ListCreationModelsSuccess_Unknown{Unknown: &agentreplv1.ListCreationModelsUnknown{}}
	}
	resp.Result = &agentreplv1.ListCreationModelsResponse_Success{Success: success}
	return connect.NewResponse(resp), nil
}

// SetWorkspaceBacklogged moves a workspace into the roster's backlog, or
// back out of it. The new state arrives on the roster stream.
func (s *server) SetWorkspaceBacklogged(
	ctx context.Context,
	req *connect.Request[agentreplv1.SetWorkspaceBackloggedRequest],
) (*connect.Response[agentreplv1.SetWorkspaceBackloggedResponse], error) {
	const rpc = "SetWorkspaceBacklogged"
	if err := validateSetWorkspaceBackloggedRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.SetWorkspaceBackloggedResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	backlogged := req.Msg.GetHide() != nil
	if err := s.deps.Verbs.SetBacklogged(ctx, subject.Record.ID, backlogged); err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	resp.Result = &agentreplv1.SetWorkspaceBackloggedResponse_Success{
		Success: &agentreplv1.SetWorkspaceBackloggedSuccess{},
	}
	return connect.NewResponse(resp), nil
}

// SetWorkspaceParent retargets a workspace -- its parent, where its merge
// lands, or both -- and queues the notice in its session in the same
// operation (internal/retarget). The new nesting arrives on the roster
// stream.
func (s *server) SetWorkspaceParent(
	ctx context.Context,
	req *connect.Request[agentreplv1.SetWorkspaceParentRequest],
) (*connect.Response[agentreplv1.SetWorkspaceParentResponse], error) {
	const rpc = "SetWorkspaceParent"
	if err := validateSetWorkspaceParentRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.SetWorkspaceParentResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	// AN UNSET REQUESTER IS THE USER (the editor and the webapp send none),
	// whose move leaves the new parent quiet to the workspace.
	retarget := wsm.Retarget{KeepParent: req.Msg.GetUnchanged() != nil, Asker: requesterID(req.Msg.GetRequester())}
	retarget.Landing, _ = landingChoice(req.Msg.LandingTarget)
	if child := req.Msg.GetChildOf(); child != nil {
		// THE PARENT IS RESOLVED AGAINST THE REGISTRY ALONE: it is not the
		// subject of the request, so which daemon serves it does not matter,
		// and its two resolution refusals are the parent's own arms.
		resolvedParent, r, err := s.resolveRegistered(ctx, rpc, child.GetParent())
		if err != nil {
			return answer(resp, failResolution(subject.Log, rpc, err))
		}
		if r != nil {
			arm, ok := parentArms[r.Arm]
			if !ok {
				return answer(resp, fail(subject.Log, rpc, fmt.Errorf("the parent's resolution refused with %q, which has no parent arm", r.Arm)))
			}
			r.Arm = arm
			return answer(resp, s.refuse(subject.Log, rpc, resp, *r))
		}
		id := resolvedParent.Record.ID
		retarget.Parent = &id
		// A SPACE'S LEAD AS THE PARENT IS A FILING (wsm.FileIntoSpace): the
		// workspace becomes a member of its space, and nobody is told.
		if resolvedParent.Record.Leads != wsm.LeadsNothing {
			return s.fileIntoSpace(ctx, rpc, resp, subject, wsm.Filing{Space: &id, Creator: retarget.Asker}, retarget)
		}
	}
	if fresh := req.Msg.GetIntoNewSubsection(); fresh != nil {
		return s.fileIntoSpace(ctx, rpc, resp, subject, wsm.Filing{NewSubsection: fresh.GetName(), Creator: retarget.Asker}, retarget)
	}
	if err := s.deps.Retarget.Retarget(ctx, subject.Record.ID, retarget); err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	// THE VERB REPUBLISHED BEFORE ANSWERING (workspace.SetParent), so the
	// roster resolved now nests the workspace as asked.
	resp.Result = &agentreplv1.SetWorkspaceParentResponse_Success{
		Success: &agentreplv1.SetWorkspaceParentSuccess{RosterRevision: s.deps.Sidebar.Revision()},
	}
	return connect.NewResponse(resp), nil
}

// fileIntoSpace answers a SetWorkspaceParent that files SUBJECT into a space
// (FILING): the filing, then, when RETARGET names where the merge lands, that
// landing through the retarget, which tells the workspace of it, keeping the
// space it was filed into.
func (s *server) fileIntoSpace(ctx context.Context, rpc string, resp *agentreplv1.SetWorkspaceParentResponse, subject resolved, filing wsm.Filing, retarget wsm.Retarget) (*connect.Response[agentreplv1.SetWorkspaceParentResponse], error) {
	if err := s.deps.Verbs.FileIntoSpace(ctx, subject.Record.ID, filing); err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	if retarget.Landing != nil {
		landing := wsm.Retarget{KeepParent: true, Asker: retarget.Asker, Landing: retarget.Landing}
		if err := s.deps.Retarget.Retarget(ctx, subject.Record.ID, landing); err != nil {
			return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
		}
	}
	resp.Result = &agentreplv1.SetWorkspaceParentResponse_Success{
		Success: &agentreplv1.SetWorkspaceParentSuccess{RosterRevision: s.deps.Sidebar.Revision()},
	}
	return connect.NewResponse(resp), nil
}

// SwapWorkspaces exchanges two workspaces' places in the registry order. Both refs resolve as any workspace ref does, and a refusal of either
// names the ref it refused; the new order arrives on the roster stream.
func (s *server) SwapWorkspaces(
	ctx context.Context,
	req *connect.Request[agentreplv1.SwapWorkspacesRequest],
) (*connect.Response[agentreplv1.SwapWorkspacesResponse], error) {
	const rpc = "SwapWorkspaces"
	if err := validateSwapWorkspacesRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.SwapWorkspacesResponse{}
	subjects, refused, done := s.resolveAllNaming(ctx, rpc, resp, []*workspacev1.WorkspaceRef{req.Msg.GetWorkspace(), req.Msg.GetTarget()})
	if done {
		return answer(resp, refused)
	}
	if err := s.deps.Verbs.Swap(ctx, subjects[0].Record.ID, subjects[1].Record.ID); err != nil {
		return answer(resp, s.answerRefusal(subjects[0].Log, rpc, resp, err, nil))
	}
	resp.Result = &agentreplv1.SwapWorkspacesResponse_Success{
		Success: &agentreplv1.SwapWorkspacesSuccess{},
	}
	return connect.NewResponse(resp), nil
}

// MoveWorkspace moves one workspace onto another's tab in the sidebar's
// arrangement. Both refs resolve as any workspace ref does, and a refusal of
// either names the ref it refused; the new order arrives on the roster
// stream.
func (s *server) MoveWorkspace(
	ctx context.Context,
	req *connect.Request[agentreplv1.MoveWorkspaceRequest],
) (*connect.Response[agentreplv1.MoveWorkspaceResponse], error) {
	const rpc = "MoveWorkspace"
	if err := validateMoveWorkspaceRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.MoveWorkspaceResponse{}
	subjects, refused, done := s.resolveAllNaming(ctx, rpc, resp, []*workspacev1.WorkspaceRef{req.Msg.GetWorkspace(), req.Msg.GetTarget()})
	if done {
		return answer(resp, refused)
	}
	if err := s.deps.Verbs.Move(ctx, subjects[0].Record.ID, subjects[1].Record.ID); err != nil {
		return answer(resp, s.answerRefusal(subjects[0].Log, rpc, resp, err, nil))
	}
	resp.Result = &agentreplv1.MoveWorkspaceResponse_Success{
		Success: &agentreplv1.MoveWorkspaceSuccess{},
	}
	return connect.NewResponse(resp), nil
}

// parentArms renames the parent ref's resolution refusals onto
// SetWorkspaceParentError's parent arms. A resolution answers exactly these
// two, so any other arm is a defect, failed at ERROR rather than renamed.
var parentArms = map[string]string{
	workspace.ArmUnknownWorkspace:     workspace.ArmUnknownParent,
	workspace.ArmWorkspaceRefMismatch: "parent_ref_mismatch",
}

// resolveNaming resolves one of a request's workspace refs, and on a refusal
// encodes it onto resp with the refused ref on the arm's `workspace` field,
// the arm renamed through rename when the request spells it differently.
// `done` reports that the caller must answer at once with the returned error.
func (s *server) resolveNaming(
	ctx context.Context,
	rpc string,
	resp proto.Message,
	ref *workspacev1.WorkspaceRef,
	rename map[string]string,
) (resolved, *connect.Error, bool) {
	subject, r, err := s.resolveRef(ctx, rpc, ref)
	return s.answerResolution(rpc, resp, ref, rename, subject, r, err)
}

// resolveRegisteredNaming is resolveNaming for a ref resolved against the
// registry alone (resolveRegistered): a workspace named as what is read or
// followed, whichever daemon serves it.
func (s *server) resolveRegisteredNaming(
	ctx context.Context,
	rpc string,
	resp proto.Message,
	ref *workspacev1.WorkspaceRef,
	rename map[string]string,
) (resolved, *connect.Error, bool) {
	subject, r, err := s.resolveRegistered(ctx, rpc, ref)
	return s.answerResolution(rpc, resp, ref, rename, subject, r, err)
}

// answerResolution is the one answer of a ref's resolution for resolveNaming
// and resolveRegisteredNaming: the subject, or the refusal encoded onto RESP
// with the refused ref on the arm's `workspace` field and the arm renamed
// through RENAME.
func (s *server) answerResolution(
	rpc string,
	resp proto.Message,
	ref *workspacev1.WorkspaceRef,
	rename map[string]string,
	subject resolved,
	r *refusal,
	err error,
) (resolved, *connect.Error, bool) {
	if err != nil {
		return resolved{}, failResolution(s.log, rpc, err), true
	}
	if r == nil {
		return subject, nil, false
	}
	named := *r
	if to, renamed := rename[named.Arm]; renamed {
		named.Arm = to
	}
	named.Fields = map[string]any{"workspace": ref}
	for field, value := range r.Fields {
		named.Fields[field] = value
	}
	return resolved{}, s.refuse(s.log, rpc, resp, named), true
}

// resolveAllNaming resolves REFS in order through resolveNaming, each
// refusal naming the ref it refused. The first refusal answers at once, so
// nothing after it is resolved; `done' says the caller answers with refused.
func (s *server) resolveAllNaming(
	ctx context.Context,
	rpc string,
	resp proto.Message,
	refs []*workspacev1.WorkspaceRef,
) ([]resolved, *connect.Error, bool) {
	subjects := make([]resolved, 0, len(refs))
	for _, ref := range refs {
		subject, refused, done := s.resolveNaming(ctx, rpc, resp, ref, nil)
		if done {
			return nil, refused, true
		}
		subjects = append(subjects, subject)
	}
	return subjects, nil, false
}

// subjectFor validates a bare {workspace} request, resolves the ref and refuses
// an unowned workspace. `done` reports that the caller must answer at once —
// with the refusal already encoded onto resp, or with the Connect error.
func (s *server) subjectFor(
	ctx context.Context,
	rpc string,
	ref *workspacev1.WorkspaceRef,
	resp proto.Message,
) (resolved, *connect.Error, bool) {
	return s.subjectForField(ctx, rpc, "workspace", ref, resp)
}

// subjectForField is subjectFor for a ref the request carries under FIELD,
// which is the name an invalid ref is refused under.
func (s *server) subjectForField(
	ctx context.Context,
	rpc, field string,
	ref *workspacev1.WorkspaceRef,
	resp proto.Message,
) (resolved, *connect.Error, bool) {
	if err := validateWorkspaceRef(field, ref); err != nil {
		return resolved{}, err, true
	}
	subject, r, err := s.resolveRef(ctx, rpc, ref)
	if err != nil {
		return resolved{}, failResolution(s.log, rpc, err), true
	}
	if r != nil {
		return resolved{}, s.refuse(s.log, rpc, resp, *r), true
	}
	return subject, nil, false
}

// originatorOf is the kind a create's validated originator names.
func originatorOf(originator *agentreplv1.WorkspaceOriginator) lifecycleconfig.Originator {
	if originator.GetEmojiAck() != nil {
		return lifecycleconfig.OriginatorEmojiAck
	}
	return lifecycleconfig.OriginatorUserOrWorkspace
}

// createPlacementOf is the request's placement as the create verb carries it,
// nil when the request files nothing. validateCreateWorkspaceRequest has
// already required exactly one target.
func createPlacementOf(p *agentreplv1.CreateWorkspacePlacement) *workspace.CreatePlacement {
	if p == nil {
		return nil
	}
	if fresh := p.GetNewSubsection(); fresh != nil {
		return &workspace.CreatePlacement{NewSubsection: &wsm.NewSubsectionPlacement{Name: fresh.GetName(), Gather: fresh.GetGather()}}
	}
	return &workspace.CreatePlacement{Subsection: p.GetSubsection()}
}

// slackSubscribeOf is the mode a create subscribes its workspace to its Slack
// thread in, empty for none (validateCreateWorkspaceRequest refused a set
// subscription with no mode).
func slackSubscribeOf(origin *agentreplv1.CreateWorkspaceSlackOrigin) wsm.SlackThreadMode {
	if origin.GetSubscribe() == nil {
		return ""
	}
	mode, ok := slackModeOf(origin.GetSubscribe())
	if !ok {
		panic("server: a validated create's Slack subscription names no mode")
	}
	return mode
}

// RequestAddRepository asks every connected Emacs to open its repository
// picker: the sidebar's new-project popup's "Add existing" button, since the
// webapp cannot pick a directory on disk. The pick arrives as
// RegisterRepository.
func (s *server) RequestAddRepository(
	ctx context.Context,
	req *connect.Request[agentreplv1.RequestAddRepositoryRequest],
) (*connect.Response[agentreplv1.RequestAddRepositoryResponse], error) {
	const rpc = "RequestAddRepository"
	resp := &agentreplv1.RequestAddRepositoryResponse{}
	push := &agentreplv1.WatchDaemonResponse{Push: &agentreplv1.WatchDaemonResponse_AddRepositoryRequested{
		AddRepositoryRequested: &agentreplv1.DaemonAddRepositoryRequested{},
	}}
	if reached, cerr := s.relayEditorPrompt(rpc, resp, push, "repository picker"); !reached {
		return answer(resp, cerr)
	}
	resp.Result = &agentreplv1.RequestAddRepositoryResponse_Success{Success: &agentreplv1.RequestAddRepositorySuccess{}}
	return connect.NewResponse(resp), nil
}
