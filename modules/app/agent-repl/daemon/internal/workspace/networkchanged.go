package workspace

import (
	"context"
	"errors"
	"sync"
	"time"

	shimv1 "agentrepl/proto/shim/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/hoststall"
	"agent-repld/internal/ids"
	"agent-repld/internal/shimclient"
)

// THE NETWORK CHANGING REACHES EVERY SHIM (owner ruling, 2026-10-27). The
// daemon's one watcher of the operating system's network events (netwatch)
// is followed by NetworkChanged, which tells every shim this fleet holds
// (shim.v1.NetworkChanged): a shim with something waiting on the API probes
// it now instead of at its next beat. Whether anything waits is the shim's
// judgment, answered whole.

const opNetworkChanged = "daemon.workspace.network_changed"

// networkChangedBound bounds one shim's answer. The shim answers from its
// event loop without awaiting the probe it starts, so an answer is a local
// round trip; a shim that takes longer while the host runs it is wedged,
// which is recorded, and the next change asks it again.
//
// IT IS NOT YET MEASURED. Nothing recorded how long a shim took to answer
// until agentrepl_shim_network_changed_seconds (2026-12-14), and the one miss
// on record (2026-12-07 02:25Z, nine shims) was the host stalling as it woke
// from sleep, which HostStalls now tells apart. The bound is resized to two to
// three times that histogram's healthy worst case, wakes included, once it
// holds enough changes (org/todo.md).
const networkChangedBound = 2 * time.Second

// HostStalls measures how long the host went unscheduled (hoststall.Monitor).
type HostStalls interface {
	// Mark answers the moment a window begins.
	Mark() hoststall.Mark
	// Since answers how long has passed since a mark and how much of it the
	// host stalled.
	Since(from hoststall.Mark) (elapsed, stalled time.Duration)
}

// How a shim's network-change call ended, as
// agentrepl_shim_network_changed_seconds labels it.
const (
	networkAnswerProbing   = "probing"
	networkAnswerIdle      = "idle"
	networkAnswerNoOutcome = "no_outcome"
	// networkAnswerNotTold is a call the shim client already recorded the
	// failure of, or whose caller ended.
	networkAnswerNotTold = "not_told"
	// networkAnswerMissedBound is a shim that had its whole bound of the
	// host's time and did not answer in it.
	networkAnswerMissedBound = "missed_bound"
	// networkAnswerHostStalled is a shim that did not answer before the
	// bound ran out, the host having stalled for so much of it that the shim
	// never had the bound's length to run.
	networkAnswerHostStalled = "host_stalled"
)

// NetworkChanged tells every shim the fleet holds that this machine's network
// changed, all at once, and returns once each has answered or run out its
// bound.
func (f *Fleet) NetworkChanged(ctx context.Context) {
	held := f.heldClients()
	log := f.deps.Log.Global()
	log.Debug(opNetworkChanged, "telling every held shim the network changed", dlog.Context{"shims": len(held)})
	var wg sync.WaitGroup
	for ws, client := range held {
		wg.Add(1)
		// inflight: joined: the function that starts it waits for it.
		go func() {
			defer wg.Done()
			f.tellNetworkChanged(ctx, log.With(dlog.Context{"workspace": string(ws)}), client)
		}()
	}
	wg.Wait()
}

// tellNetworkChanged asks one shim and records its answer and how long it
// took. A failure the shim client already recorded (a refusal, a death, a
// stand-down) is noted at DEBUG only. The bound running out is this call's
// own: recorded at ERROR when the shim had the bound's length of the host's
// time, and at INFO as the host's stall when the host stalled for so much of
// the bound that it did not (HostStalls).
func (f *Fleet) tellNetworkChanged(ctx context.Context, log dlog.Logger, client shimclient.Client) {
	began := f.deps.HostStalls.Mark()
	bounded, cancel := context.WithTimeout(ctx, f.networkBound)
	defer cancel()
	response, err := client.NetworkChanged(bounded, &shimv1.NetworkChangedRequest{})
	elapsed, stalled := f.deps.HostStalls.Since(began)
	outcome := networkAnswerNotTold
	switch {
	case err != nil && ctx.Err() == nil && errors.Is(bounded.Err(), context.DeadlineExceeded):
		fields := dlog.Context{
			"bound_ms": f.networkBound.Milliseconds(), "elapsed_ms": elapsed.Milliseconds(),
			"stalled_ms": stalled.Milliseconds(), "cause": err.Error(),
		}
		if elapsed-stalled < f.networkBound {
			outcome = networkAnswerHostStalled
			log.Info(opNetworkChanged, "the host stalled while the shim was told the network changed, so the shim ran out its bound without having had all of it", fields)
			break
		}
		outcome = networkAnswerMissedBound
		log.Error(opNetworkChanged, "the shim did not answer the network change within its bound", fields)
	case err != nil:
		log.Debug(opNetworkChanged, "the shim was not told the network changed; the shim client recorded why", dlog.Context{"cause": err.Error()})
	default:
		switch response.GetOutcome().(type) {
		case *shimv1.NetworkChangedResponse_Probing:
			outcome = networkAnswerProbing
			log.Info(opNetworkChanged, "the shim probes the API now that the network changed", nil)
		case *shimv1.NetworkChangedResponse_Idle:
			outcome = networkAnswerIdle
			log.Debug(opNetworkChanged, "the shim has nothing waiting on the API", nil)
		default:
			outcome = networkAnswerNoOutcome
			log.Error(opNetworkChanged, "the shim answered the network change with no outcome", dlog.Context{
				"invariant_violation": "NetworkChangedResponse always names its outcome",
			})
		}
	}
	f.deps.ShimLife.ObserveNetworkChangedAnswer(outcome, elapsed)
}

// heldClients answers every shim client the fleet holds that is not reaped.
func (f *Fleet) heldClients() map[ids.WorkspaceID]shimclient.Client {
	f.mu.RLock()
	defer f.mu.RUnlock()
	held := make(map[ids.WorkspaceID]shimclient.Client, len(f.sessions))
	for ws, session := range f.sessions {
		if !session.held() {
			continue
		}
		held[ws] = session.client
	}
	return held
}
