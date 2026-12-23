package cachelapse

import (
	"context"
	"errors"
	"fmt"
	"sync"

	"zettel/logging/logsite"
	shimv1 "zettel/proto/shim/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
)

// This file is the user's keep-alive for the backlog
// (zettel.v1.SendBackloggedKeepalives, `SPC j R`;
// docs/protobuf-design/backlogged-keepalives-on-demand.md): one keep-alive to
// every backlogged workspace's shim (shim.v1.SendKeepalive), each cadence left
// held. The keep-alive's answer re-anchors the cache, the held shim restates
// its projected lapse, and record takes it as it takes any projection: the
// countdown moves on the roster with no second path for it.

const opBeat = "daemon.cachelapse.beat"

// ErrBeatSubmitFailed is a shim's answer that it judged the keep-alive
// sendable and its submission failed. The *BeatSubmitFailed carries why.
var ErrBeatSubmitFailed = errors.New("cachelapse: the keep-alive's submission failed")

// BeatSubmitFailed is the shim's submit_failed answer.
type BeatSubmitFailed struct {
	// Detail is the submission's own failure, verbatim from the shim.
	Detail string
}

func (e *BeatSubmitFailed) Error() string {
	return fmt.Sprintf("%v: %s", ErrBeatSubmitFailed, e.Detail)
}

func (e *BeatSubmitFailed) Is(target error) bool { return target == ErrBeatSubmitFailed }

// SendBackloggedKeepalives asks the shim of every workspace in the backlog
// for one keep-alive, all at once, and answers when every one has answered.
// Each workspace's outcome is reported beside the others'; only a registry
// that cannot be read fails the request.
func (k *Keeper) SendBackloggedKeepalives(ctx context.Context) *zettelv1.SendBackloggedKeepalivesResponse {
	log := k.deps.Log.Global()
	workspaces, err := k.deps.DB.ListWorkspaces(ctx)
	if err != nil {
		log.Error(opBeat, "could not list the workspaces to send the backlog its keep-alives", dlog.Context{"cause": err.Error()})
		return &zettelv1.SendBackloggedKeepalivesResponse{Result: &zettelv1.SendBackloggedKeepalivesResponse_Error{
			Error: &zettelv1.SendBackloggedKeepalivesError{Cause: &zettelv1.SendBackloggedKeepalivesError_RegistryUnreadable{
				RegistryUnreadable: &zettelv1.SendBackloggedKeepalivesRegistryUnreadable{Detail: err.Error()},
			}},
		}}
	}
	var backlogged []wsm.Workspace
	for _, ws := range workspaces {
		if ws.InBacklog() {
			backlogged = append(backlogged, ws)
		}
	}
	outcomes := make([]*zettelv1.SendBackloggedKeepalivesWorkspace, len(backlogged))
	var wg sync.WaitGroup
	for i, ws := range backlogged {
		wg.Add(1)
		// inflight: joined: the function that starts it waits for it.
		go func() {
			defer wg.Done()
			outcomes[i] = k.beat(ctx, ws)
		}()
	}
	wg.Wait()
	log.Info(opBeat, "sent the backlog its keep-alives", tally(outcomes))
	return &zettelv1.SendBackloggedKeepalivesResponse{Result: &zettelv1.SendBackloggedKeepalivesResponse_Success{
		Success: &zettelv1.SendBackloggedKeepalivesSuccess{Workspaces: outcomes},
	}}
}

// beat asks one backlogged workspace's shim for its keep-alive, and records how
// it went.
func (k *Keeper) beat(ctx context.Context, ws wsm.Workspace) *zettelv1.SendBackloggedKeepalivesWorkspace {
	log := k.deps.Log.Global().With(dlog.Context{"workspace": string(ws.ID)})
	out := &zettelv1.SendBackloggedKeepalivesWorkspace{Workspace: ws.Ref()}
	shim, ok := k.deps.Shim(ws.ID)
	if !ok {
		log.Info(opBeat, "no session is served for the backlogged workspace; it has no cache to keep", nil)
		setNotRunning(out)
		return out
	}
	answer, err := shim.Beat(ctx)
	if err != nil {
		k.beatFailure(ctx, log, out, err)
		return out
	}
	SetBeatOutcome(out, answer)
	log.Info(opBeat, "the backlogged workspace's shim answered its keep-alive", dlog.Context{"outcome": outcomeName(out)})
	return out
}

// beatFailure sets OUT's outcome for a keep-alive call that did not answer
// a judgment, and makes its one record.
func (k *Keeper) beatFailure(ctx context.Context, log dlog.Logger, out *zettelv1.SendBackloggedKeepalivesWorkspace, err error) {
	if errors.Is(err, ErrNoSession) {
		log.Info(opBeat, "the backlogged workspace's shim holds no session; it has no cache to keep", dlog.Context{"cause": err.Error()})
		setNotRunning(out)
		return
	}
	shimCallFailed(ctx, log, opBeat, shimFailure{
		doing:     "sending a backlogged workspace its keep-alive",
		died:      logsite.Msg("the shim died under the keep-alive call; the death is recorded by daemon.shimclient.exit"),
		stoodDown: logsite.Msg("the shim was being stood down by this daemon under the keep-alive call"),
		failed:    logsite.Msg("could not send the backlogged workspace its keep-alive"),
	}, nil, err)
	var submit *BeatSubmitFailed
	detail := err.Error()
	if errors.As(err, &submit) {
		detail = submit.Detail
	}
	out.Outcome = &zettelv1.SendBackloggedKeepalivesWorkspace_Failed{Failed: &zettelv1.SendBackloggedKeepalivesFailed{Detail: detail}}
}

// SetBeatOutcome sets OUT's outcome from the shim's judgment of one asked-for
// keep-alive. It is THE ONE MAPPING from shim.v1.SendKeepalive into the
// editor's vocabulary (zettel.v1.SendBackloggedKeepalives). A judgment this
// daemon does not name is a contract violation by the shim, and fails hard.
func SetBeatOutcome(out *zettelv1.SendBackloggedKeepalivesWorkspace, answer *shimv1.SendKeepaliveSuccess) {
	switch outcome := answer.GetOutcome().(type) {
	case *shimv1.SendKeepaliveSuccess_Sent:
		out.Outcome = &zettelv1.SendBackloggedKeepalivesWorkspace_Sent{Sent: &zettelv1.SendBackloggedKeepalivesSent{}}
	case *shimv1.SendKeepaliveSuccess_Skipped:
		skipped := &zettelv1.SendBackloggedKeepalivesSkipped{}
		switch reason := outcome.Skipped.GetReason().(type) {
		case *shimv1.SendKeepaliveSkipped_MainAgentBusy:
			skipped.Reason = &zettelv1.SendBackloggedKeepalivesSkipped_Busy{Busy: &zettelv1.SendBackloggedKeepalivesSkippedBusy{
				Detail: reason.MainAgentBusy.GetDetail(),
			}}
		case *shimv1.SendKeepaliveSkipped_DetachedWorkLive:
			skipped.Reason = &zettelv1.SendBackloggedKeepalivesSkipped_DetachedWorkLive{DetachedWorkLive: &zettelv1.SendBackloggedKeepalivesSkippedDetachedWorkLive{
				LiveItems: reason.DetachedWorkLive.GetLiveItems(),
			}}
		case *shimv1.SendKeepaliveSkipped_CacheLapsed:
			skipped.Reason = &zettelv1.SendBackloggedKeepalivesSkipped_CacheLapsed{CacheLapsed: &zettelv1.SendBackloggedKeepalivesSkippedCacheLapsed{
				LapsedAtMs: reason.CacheLapsed.GetLapsedAtMs(),
			}}
		default:
			panic(fmt.Sprintf("cachelapse: the shim skipped a keep-alive for a reason this daemon does not name (%T)", reason))
		}
		out.Outcome = &zettelv1.SendBackloggedKeepalivesWorkspace_Skipped{Skipped: skipped}
	default:
		panic(fmt.Sprintf("cachelapse: the shim answered a keep-alive with an outcome this daemon does not name (%T)", outcome))
	}
}

func setNotRunning(out *zettelv1.SendBackloggedKeepalivesWorkspace) {
	out.Outcome = &zettelv1.SendBackloggedKeepalivesWorkspace_NotRunning{NotRunning: &zettelv1.SendBackloggedKeepalivesNotRunning{}}
}

// outcomeName names a workspace's outcome for the records.
func outcomeName(out *zettelv1.SendBackloggedKeepalivesWorkspace) string {
	switch o := out.GetOutcome().(type) {
	case *zettelv1.SendBackloggedKeepalivesWorkspace_Sent:
		return "sent"
	case *zettelv1.SendBackloggedKeepalivesWorkspace_Skipped:
		switch o.Skipped.GetReason().(type) {
		case *zettelv1.SendBackloggedKeepalivesSkipped_Busy:
			return "skipped_busy"
		case *zettelv1.SendBackloggedKeepalivesSkipped_DetachedWorkLive:
			return "skipped_detached_work_live"
		case *zettelv1.SendBackloggedKeepalivesSkipped_CacheLapsed:
			return "skipped_cache_lapsed"
		}
	case *zettelv1.SendBackloggedKeepalivesWorkspace_NotRunning:
		return "not_running"
	case *zettelv1.SendBackloggedKeepalivesWorkspace_Failed:
		return "failed"
	}
	panic(fmt.Sprintf("cachelapse: a keep-alive outcome with no name (%T)", out.GetOutcome()))
}

// tally counts the outcomes by name for the summary record.
func tally(outcomes []*zettelv1.SendBackloggedKeepalivesWorkspace) dlog.Context {
	fields := dlog.Context{"backlogged": len(outcomes)}
	for _, out := range outcomes {
		name := outcomeName(out)
		n, _ := fields[name].(int)
		fields[name] = n + 1
	}
	return fields
}
