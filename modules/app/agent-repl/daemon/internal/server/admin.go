package server

import (
	"context"
	"fmt"
	"time"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/drain"
	"agent-repld/internal/ids"
	"agent-repld/internal/merge"
	"agent-repld/internal/workspace"
	"agent-repld/internal/wsm"
)

// The daemon-admin verbs: the drain schedule, the merge queue, the two health
// answers and the console-less client's log record.

// UpdateShutdownSchedule is the deploy tooling's drain-and-exit control. A
// schedule is ENCODED before it is durable — the drain reason is stored as its
// encoded form and never as a guessed string — and a Cancel with nothing in
// force answers `nothing_scheduled`.
func (s *server) UpdateShutdownSchedule(
	ctx context.Context,
	req *connect.Request[agentreplv1.UpdateShutdownScheduleRequest],
) (*connect.Response[agentreplv1.UpdateShutdownScheduleResponse], error) {
	const rpc = "UpdateShutdownSchedule"
	if err := validateUpdateShutdownScheduleRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.UpdateShutdownScheduleResponse{}

	var err error
	switch {
	case req.Msg.GetSchedule() != nil:
		schedule := req.Msg.GetSchedule()
		encoded, encodeErr := drain.EncodeReason(schedule.GetReason())
		if encodeErr != nil {
			return nil, fail(s.log, rpc, encodeErr)
		}
		err = s.deps.Drain.Schedule(ctx, wsm.DrainSchedule{
			Reason:   encoded,
			Deadline: time.UnixMilli(schedule.GetAtMs()),
			SetAt:    time.Now(),
		})
	case req.Msg.GetCancel() != nil:
		err = s.deps.Drain.Cancel(ctx)
	default:
		err = s.deps.Drain.ShutdownNow(ctx, req.Msg.GetNow().GetReason())
	}
	if err != nil {
		return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
	}
	s.log.Info("daemon.server.update_shutdown_schedule", "applied the shutdown schedule", nil)
	resp.Result = &agentreplv1.UpdateShutdownScheduleResponse_Success{
		Success: &agentreplv1.UpdateShutdownScheduleSuccess{},
	}
	return connect.NewResponse(resp), nil
}

// UpdateMergeQueue is the operator's control of the merge queue: pause or
// resume (daemon-wide when the repository ref is UNSET), evict one
// workspace's queued merge, or move one in its queue.
func (s *server) UpdateMergeQueue(
	ctx context.Context,
	req *connect.Request[agentreplv1.UpdateMergeQueueRequest],
) (*connect.Response[agentreplv1.UpdateMergeQueueResponse], error) {
	const rpc = "UpdateMergeQueue"
	if err := validateUpdateMergeQueueRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.UpdateMergeQueueResponse{}
	s.recordMergeQueueAsk(req.Msg)

	if evict := req.Msg.GetEvict(); evict != nil {
		return s.actOnQueuedMerge(ctx, rpc, evict.GetWorkspace(), resp, func(ws ids.WorkspaceID) error {
			return s.deps.Merge.Evict(ctx, ws)
		})
	}

	if ref, move, ok := mergeMoveOf(req.Msg); ok {
		return s.actOnQueuedMerge(ctx, rpc, ref, resp, func(ws ids.WorkspaceID) error {
			return s.deps.Merge.Move(ctx, ws, move)
		})
	}

	if to := req.Msg.GetMoveTo(); to != nil {
		anchorRef, side := moveToPlaceOf(to)
		anchor, cerr, done := s.subjectFor(ctx, rpc, anchorRef, resp)
		if done {
			return answer(resp, cerr)
		}
		return s.actOnQueuedMerge(ctx, rpc, to.GetWorkspace(), resp, func(ws ids.WorkspaceID) error {
			_, err := s.deps.Merge.MoveTo(ctx, ws, anchor.Record.ID, side)
			return err
		})
	}

	if m := req.Msg.GetDeployCheck(); m != nil {
		_, intake := askerOf(req.Msg.GetRequester())
		if err := s.deps.Merge.DecideDeployCheck(ctx, intake, decisionOf(m)); err != nil {
			return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
		}
		return s.mergeQueueActed(resp)
	}

	if ignored := req.Msg.GetIgnoredRecords(); ignored != nil {
		_, lead := askerOf(req.Msg.GetRequester())
		var err error
		switch change := ignored.GetChange().(type) {
		case *agentreplv1.UpdateMergeQueueIgnoredRecords_Add:
			err = s.deps.Merge.IgnoreRecords(ctx, lead, wsm.IgnoredRecordKind{
				Operation:       change.Add.GetKind().GetOperation(),
				MessageContains: change.Add.GetKind().GetMessageContains(),
				Why:             change.Add.GetWhy(),
			})
		case *agentreplv1.UpdateMergeQueueIgnoredRecords_Remove:
			err = s.deps.Merge.UnignoreRecords(ctx, lead, change.Remove.GetKind().GetOperation(), change.Remove.GetKind().GetMessageContains())
		default:
			panic(fmt.Sprintf("server: UpdateMergeQueue ignored_records change %T past validation", ignored.GetChange()))
		}
		if err != nil {
			return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
		}
		return s.mergeQueueActed(resp)
	}

	if give := req.Msg.GetGiveUp(); give != nil {
		return s.actOnQueuedMerge(ctx, rpc, give.GetWorkspace(), resp, func(ws ids.WorkspaceID) error {
			return s.deps.Merge.GiveUp(ctx, ws, give.GetReason())
		})
	}

	if landed := req.Msg.GetAlreadyLanded(); landed != nil {
		return s.actOnQueuedMerge(ctx, rpc, landed.GetWorkspace(), resp, func(ws ids.WorkspaceID) error {
			return s.deps.Merge.AlreadyLanded(ctx, ws, landed.GetReason())
		})
	}

	if release := req.Msg.GetReleaseEscalation(); release != nil {
		if err := s.deps.Merge.ReleaseEscalation(ctx, *scopeOf(release.GetRepository())); err != nil {
			return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
		}
		return s.mergeQueueActed(resp)
	}

	if move := req.Msg.GetMove(); move != nil {
		return s.actOnQueuedMerge(ctx, rpc, move.GetWorkspace(), resp, func(ws ids.WorkspaceID) error {
			_, err := s.deps.Merge.Place(ctx, ws, movePlaceOf(move))
			return err
		})
	}

	var scope *merge.RepositoryScope
	var err error
	if pause := req.Msg.GetPause(); pause != nil {
		scope = scopeOf(pause.GetRepository())
		by, asker := askerOf(req.Msg.GetRequester())
		pauser := merge.Pauser{By: by, Asker: asker, ToLand: pause.GetToLand()}
		if pause.GetHard() {
			err = s.deps.Merge.HardStop(ctx, scope, pauser)
		} else {
			err = s.deps.Merge.Pause(ctx, scope, pauser)
		}
	} else {
		scope = scopeOf(req.Msg.GetResume().GetRepository())
		err = s.deps.Merge.Unpause(ctx, scope)
	}
	if err != nil {
		return answer(resp, s.answerRefusal(s.log, rpc, resp, err, nil))
	}
	s.log.Info("daemon.server.update_merge_queue", "applied the merge-queue action",
		dlog.Context{"scoped": scope != nil})
	return s.mergeQueueActed(resp)
}

// actOnQueuedMerge is the one body of every UpdateMergeQueue arm that acts on
// ONE workspace's queued merge: the ref resolved to
// a registered workspace, ACT run on it, a refusal answered as its typed arm,
// and success otherwise.
func (s *server) actOnQueuedMerge(
	ctx context.Context,
	rpc string,
	ref *workspacev1.WorkspaceRef,
	resp *agentreplv1.UpdateMergeQueueResponse,
	act func(ids.WorkspaceID) error,
) (*connect.Response[agentreplv1.UpdateMergeQueueResponse], error) {
	subject, cerr, done := s.subjectFor(ctx, rpc, ref, resp)
	if done {
		return answer(resp, cerr)
	}
	if err := act(subject.Record.ID); err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	return s.mergeQueueActed(resp)
}

// mergeQueueActed is the one success every UpdateMergeQueue arm answers. THE
// ORCHESTRATOR REPUBLISHED THE QUEUE BEFORE IT RETURNED (merge.rosterQueueDB),
// so the roster standing now carries the action: its revision is the one a
// page that already drew the action waits for.
func (s *server) mergeQueueActed(resp *agentreplv1.UpdateMergeQueueResponse) (*connect.Response[agentreplv1.UpdateMergeQueueResponse], error) {
	resp.Result = &agentreplv1.UpdateMergeQueueResponse_Success{
		Success: &agentreplv1.UpdateMergeQueueSuccess{RosterRevision: s.deps.Sidebar.Revision()},
	}
	return connect.NewResponse(resp), nil
}

// recordMergeQueueAsk records WHO asked for a merge-queue action, and what,
// before it is acted on: the one record that names the asker of every
// eviction, move and pause. A merge that leaves the queue is
// never unaccounted for: an eviction the store records only as "the operator"
// could not be told from a loss (2026-10-24).
func (s *server) recordMergeQueueAsk(req *agentreplv1.UpdateMergeQueueRequest) {
	by, asker := askerOf(req.GetRequester())
	fields := dlog.Context{"action": mergeQueueActionName(req), "requested_by": by.String()}
	if asker != "" {
		fields["asker"] = string(asker)
	}
	if target := mergeQueueTarget(req); target != nil {
		fields["target"] = target.GetId()
	}
	s.log.Info("daemon.server.update_merge_queue", "asked to act on a merge queue", fields)
}

// mergeQueueActionName names an UpdateMergeQueue arm for the record.
func mergeQueueActionName(req *agentreplv1.UpdateMergeQueueRequest) string {
	switch req.GetAction().(type) {
	case *agentreplv1.UpdateMergeQueueRequest_Pause:
		return "pause"
	case *agentreplv1.UpdateMergeQueueRequest_Resume:
		return "resume"
	case *agentreplv1.UpdateMergeQueueRequest_Evict:
		return "evict"
	case *agentreplv1.UpdateMergeQueueRequest_MoveUp:
		return "move_up"
	case *agentreplv1.UpdateMergeQueueRequest_MoveDown:
		return "move_down"
	case *agentreplv1.UpdateMergeQueueRequest_MoveTo:
		return "move_to"
	case *agentreplv1.UpdateMergeQueueRequest_Move:
		return "move"
	case *agentreplv1.UpdateMergeQueueRequest_DeployCheck:
		return "deploy check"
	case *agentreplv1.UpdateMergeQueueRequest_ReleaseEscalation:
		return "release_escalation"
	case *agentreplv1.UpdateMergeQueueRequest_GiveUp:
		return "give_up"
	case *agentreplv1.UpdateMergeQueueRequest_AlreadyLanded:
		return "already_landed"
	case *agentreplv1.UpdateMergeQueueRequest_IgnoredRecords:
		return "ignored_records"
	}
	panic(fmt.Sprintf("server: UpdateMergeQueue arm %T past validation has no name", req.GetAction()))
}

// mergeQueueTarget is the workspace whose merge an arm acts on, nil for a
// queue-wide arm.
func mergeQueueTarget(req *agentreplv1.UpdateMergeQueueRequest) *workspacev1.WorkspaceRef {
	if evict := req.GetEvict(); evict != nil {
		return evict.GetWorkspace()
	}
	if give := req.GetGiveUp(); give != nil {
		return give.GetWorkspace()
	}
	if landed := req.GetAlreadyLanded(); landed != nil {
		return landed.GetWorkspace()
	}
	if ref, _, ok := mergeMoveOf(req); ok {
		return ref
	}
	if to := req.GetMoveTo(); to != nil {
		return to.GetWorkspace()
	}
	if move := req.GetMove(); move != nil {
		return move.GetWorkspace()
	}
	return nil
}

// movePlaceOf reads a move arm's place as the orchestrator's. Validation
// refused an unset place before this.
func movePlaceOf(move *agentreplv1.UpdateMergeQueueMove) merge.MovePlace {
	switch place := move.GetPlace().(type) {
	case *agentreplv1.UpdateMergeQueueMove_Front:
		return merge.MovePlace{Kind: wsm.MergePlaceFront}
	case *agentreplv1.UpdateMergeQueueMove_Back:
		return merge.MovePlace{Kind: wsm.MergePlaceBack}
	case *agentreplv1.UpdateMergeQueueMove_Behind:
		return merge.MovePlace{Kind: wsm.MergePlaceBehind, Behind: place.Behind.GetMerge()}
	case *agentreplv1.UpdateMergeQueueMove_Index:
		return merge.MovePlace{Kind: wsm.MergePlaceIndex, Index: int(place.Index.GetIndex())}
	}
	panic(fmt.Sprintf("server: UpdateMergeQueueMove place %T past validation has no place", move.GetPlace()))
}

// moveToPlaceOf reads a move_to arm's place as the anchor it names and the
// side of it the merge goes to. Validation refused an unset place before this.
func moveToPlaceOf(to *agentreplv1.UpdateMergeQueueMoveTo) (*workspacev1.WorkspaceRef, wsm.MergeSide) {
	switch place := to.GetPlace().(type) {
	case *agentreplv1.UpdateMergeQueueMoveTo_AheadOf:
		return place.AheadOf, wsm.MergeSideAheadOf
	case *agentreplv1.UpdateMergeQueueMoveTo_Behind:
		return place.Behind, wsm.MergeSideBehind
	}
	panic(fmt.Sprintf("server: UpdateMergeQueueMoveTo place %T past validation has no side", to.GetPlace()))
}

// mergeMoveOf reads a move_up or move_down arm as the workspace it names and
// the move it asks for; ok is false for every other arm.
func mergeMoveOf(req *agentreplv1.UpdateMergeQueueRequest) (*workspacev1.WorkspaceRef, wsm.MergeMove, bool) {
	switch action := req.GetAction().(type) {
	case *agentreplv1.UpdateMergeQueueRequest_MoveUp:
		return action.MoveUp.GetWorkspace(), wsm.MergeMoveUp, true
	case *agentreplv1.UpdateMergeQueueRequest_MoveDown:
		return action.MoveDown.GetWorkspace(), wsm.MergeMoveDown, true
	}
	return nil, 0, false
}

// scopeOf renders an optional RepositoryRef as the orchestrator's scope. An
// UNSET ref is every repository, which is the daemon-wide switch.
func scopeOf(ref *workspacev1.RepositoryRef) *merge.RepositoryScope {
	if ref == nil {
		return nil
	}
	return &merge.RepositoryScope{ID: ids.RepoID(ref.GetId()), Dir: ref.GetDir()}
}

// DaemonHealth answers whether the daemon itself is healthy. UNHEALTHY IS AN
// ANSWER: it is never a transport error.
func (s *server) DaemonHealth(
	ctx context.Context,
	_ *connect.Request[agentreplv1.DaemonHealthRequest],
) (*connect.Response[agentreplv1.DaemonHealthResponse], error) {
	const rpc = "DaemonHealth"
	report, err := s.deps.Health.Daemon(ctx)
	if err != nil {
		// The reporter's one error is its caller withdrawing the ask, which it
		// recorded where it decided so: it keeps its code and adds no ERROR.
		return nil, failResolution(s.log, rpc, err)
	}
	s.log.Debug("daemon.server.daemon_health", "answered the daemon's health", nil)
	return connect.NewResponse(report), nil
}

// SessionHealth answers whether one workspace's session is healthy. Unhealthy
// is an answer here too.
func (s *server) SessionHealth(
	ctx context.Context,
	req *connect.Request[agentreplv1.SessionHealthRequest],
) (*connect.Response[agentreplv1.SessionHealthResponse], error) {
	const rpc = "SessionHealth"
	resp := &agentreplv1.SessionHealthResponse{}
	subject, cerr, done := s.subjectFor(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	report, err := s.deps.Health.Session(ctx, subject.Record.ID)
	if err != nil {
		return answer(resp, s.answerRefusal(subject.Log, rpc, resp, err, nil))
	}
	subject.Log.Debug("daemon.server.session_health", "answered the session's health", nil)
	return connect.NewResponse(report), nil
}

// ClientLog persists a console-less client's diagnostic record into the OWNING
// WORKSPACE's durable log. A record whose workspace cannot be resolved is an
// invariant violation, never a global write -- EXCEPT a registered workspace
// whose directory is gone, which has no sink left to open: dlog files that
// record centrally, naming the workspace, and the rpc succeeds.
func (s *server) ClientLog(
	ctx context.Context,
	req *connect.Request[agentreplv1.ClientLogRequest],
) (*connect.Response[agentreplv1.ClientLogResponse], error) {
	const rpc = "ClientLog"
	if err := validateClientLogRequest(req.Msg); err != nil {
		return nil, err
	}
	resp := &agentreplv1.ClientLogResponse{}
	record := req.Msg.GetRecord()
	// THE WEBHOST OWNS NO WORKSPACE: its records go to the central sink, and
	// no workspace is resolved for them.
	if _, ok := req.Msg.GetSource().(*agentreplv1.ClientLogRequest_Webhost); ok {
		clientKind, err := clientRuntime(record)
		if err != nil {
			return nil, fail(s.log, rpc, err)
		}
		if err := s.deps.Log.CentralClientLog(clientRecord(clientKind, record)); err != nil {
			return nil, fail(s.log, rpc, fmt.Errorf("persist a webhost client record: %w", err))
		}
		s.observeWebhostStall(record)
		s.observeWebhostCensus(record)
		resp.Result = &agentreplv1.ClientLogResponse_Success{Success: &agentreplv1.ClientLogSuccess{}}
		return connect.NewResponse(resp), nil
	}
	subject, cerr, done := s.subjectForClientLog(ctx, rpc, req.Msg.GetWorkspace(), resp)
	if done {
		return answer(resp, cerr)
	}
	clientKind, err := clientRuntime(record)
	if err != nil {
		return nil, fail(subject.Log, rpc, err)
	}
	if err := s.deps.Log.ClientLog(subject.Record.Dir, clientRecord(clientKind, record)); err != nil {
		return nil, fail(subject.Log, rpc, fmt.Errorf("persist a client record: %w", err))
	}
	s.observePageCensus(subject.Log, subject.Record.ID, record)
	s.observePageStall(subject.Log, subject.Record.ID, record)
	resp.Result = &agentreplv1.ClientLogResponse_Success{Success: &agentreplv1.ClientLogSuccess{}}
	return connect.NewResponse(resp), nil
}

// clientRecord is RECORD, written by a client of kind CLIENT_KIND, as the
// durable log takes it.
func clientRecord(clientKind string, record *agentreplv1.ClientLogRecord) dlog.ClientRecord {
	return dlog.ClientRecord{
		ClientKind: clientKind,
		Level:      clientLevel(record),
		Operation:  record.GetOperation(),
		Message:    record.GetMessage(),
		Site:       record.GetSite(),
		Template:   record.GetTemplate(),
		Context:    dlog.Context(record.GetContext().AsMap()),
		Timestamp:  record.GetTimestamp(),
		Verbose:    record.GetVerbose(),
	}
}

// subjectForClientLog is subjectFor for ClientLog, whose unknown-workspace
// refusal is ORDINARY TRAFFIC rather than a fault.
//
// A DIAGNOSTIC RECORD IS NOT INTAKE, SO IT PASSES NO SERVING-STANDING GATE.
// During a handover a forwarder keeps dialing the address daemon.addr names,
// and the successor publishes its own only once it owns EVERY workspace — so
// for that whole window records for a workspace already transferred still
// reach the incumbent, and records can reach the successor before it has
// adopted. Gated like intake, each was refused `transferring_away` or
// `not_yet_adopted`, arms ClientLogError does not carry, and every one became
// a WARN (`daemon.refusal.unlanded_arm`) whose appearance depended only on
// how the sidecar's next poll fell against the handover — the flake in
// TestRefusalOrderingDuringHandover. A record changes no workspace state and
// its sink is keyed by the registered directory, which both daemons hold, so
// whichever daemon it reaches files it. The answer no longer depends on the
// handover's timing at all.
//
// A LATE LOG LINE AFTER A CLOSE IS EXPECTED. A forwarder learns its workspace
// is gone only by being told, and records it already wrote keep arriving for
// the seconds it takes that to happen (measured, realtest 8, 2026-09-12: a
// forgotten scratch repo drew a ClientLog eighteen seconds later). So the
// refusal is recorded at INFO — the record still names the workspace — and the
// forwarder reads `ClientLogError.unknown_workspace` as its cue to stop.
//
// A RECORD IS FILED BY ITS WORKSPACE'S ID, WHATEVER DIRECTORY ITS REF ECHOES.
// A rename moves an open workspace's directory under the same id, and the
// records its page wrote before Emacs re-pointed it still echo the old one.
// Refused as `workspace_ref_mismatch`, an arm ClientLogError does not carry,
// each was lost behind an unlanded-arm WARN (2026-12-18 15:34Z: 272 records of
// one renamed workspace's page in eleven minutes). The record changes no
// workspace state and belongs to the workspace its id names, so it goes to
// the sink the registry keys by that workspace's directory now, and the stale
// echo is recorded at INFO beside it.
func (s *server) subjectForClientLog(
	ctx context.Context,
	rpc string,
	ref *workspacev1.WorkspaceRef,
	resp proto.Message,
) (resolved, *connect.Error, bool) {
	if err := validateWorkspaceRef("workspace", ref); err != nil {
		return resolved{}, err, true
	}
	subject, r, err := s.resolveRegistered(ctx, rpc, &workspacev1.WorkspaceRef{Id: ref.GetId()})
	if err != nil {
		return resolved{}, failResolution(s.log, rpc, err), true
	}
	if r != nil {
		if r.Arm == workspace.ArmUnknownWorkspace {
			r.Info = true
		}
		return resolved{}, s.refuse(s.log, rpc, resp, *r), true
	}
	if dir := ref.GetDir(); dir != "" && dir != subject.Record.Dir {
		subject.Log.Info(rpc, "filed a record whose echoed ref names {echoed_dir}; the registry holds {registry_dir}",
			dlog.Context{"echoed_dir": dir, "registry_dir": subject.Record.Dir})
	}
	return subject, nil, false
}

// clientRuntime maps the record's runtime arm onto the daemon-owned client
// sink. UNSET intentionally means webapp: the browser was the historical
// forwarder before the runtime oneof existed, so old senders retain their
// declared routing while every set arm is handled explicitly.
func clientRuntime(record *agentreplv1.ClientLogRecord) (string, error) {
	switch record.GetRuntime().(type) {
	case nil, *agentreplv1.ClientLogRecord_Webapp:
		return dlog.RuntimeWebapp, nil
	case *agentreplv1.ClientLogRecord_Sidecar:
		return dlog.RuntimeSidecar, nil
	default:
		return "", fmt.Errorf("client log record carries an unsupported runtime arm %T", record.GetRuntime())
	}
}

// clientLevel renders the record's level arm as the log level's name.
func clientLevel(record *agentreplv1.ClientLogRecord) string {
	switch {
	case record.GetDebug() != nil:
		return dlog.LevelDebug
	case record.GetInfo() != nil:
		return dlog.LevelInfo
	case record.GetWarn() != nil:
		return dlog.LevelWarn
	default:
		return dlog.LevelError
	}
}

// decisionOf reads an intake's decision into the queue's (its validation
// refused a malformed one before this).
func decisionOf(m *agentreplv1.UpdateMergeQueueDeployCheck) merge.Decision {
	d := merge.Decision{Kind: merge.DeployCheckApprove, Summary: m.GetSummary()}
	switch m.GetDecision().(type) {
	case *agentreplv1.UpdateMergeQueueDeployCheck_Approve:
		d.Problems = problemsOf(m.GetApprove().GetIgnored())
	case *agentreplv1.UpdateMergeQueueDeployCheck_Escalate:
		d.Kind, d.Problems = merge.DeployCheckEscalate, problemsOf(m.GetEscalate().GetProblems())
	case *agentreplv1.UpdateMergeQueueDeployCheck_Dispatch:
		dispatch := m.GetDispatch()
		d.Kind, d.Problems = merge.DeployCheckDispatch, problemsOf(dispatch.GetProblems())
	}
	return d
}

// problemsOf reads a decision's problems into the queue's.
func problemsOf(problems []*agentreplv1.DeployProblem) []merge.DeployProblem {
	var out []merge.DeployProblem
	for _, p := range problems {
		problem := merge.DeployProblem{Statement: p.GetStatement(), Evidence: p.GetEvidence()}
		for _, r := range p.GetRaceFindings() {
			problem.RaceFindings = append(problem.RaceFindings, wsm.RaceFindingRef{Suite: r.GetSuite(), Test: r.GetTest()})
		}
		out = append(out, problem)
	}
	return out
}
