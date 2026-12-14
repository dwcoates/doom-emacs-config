package footer

import (
	frontendv1 "agentrepl/proto/frontend/v1"
	"strings"

	"google.golang.org/protobuf/reflect/protoreflect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/health"
	"agent-repld/internal/protoarm"
	"agent-repld/internal/resolve/ladder"
	"agent-repld/internal/shimclient"
)

// status resolves the whole status family — the coarse status, its step and
// its activity line — as ONE tree, so an illegal pairing is unrepresentable
// rather than forbidden by comment.
//
// THE PRECEDENCE IS NOT STATED HERE. It is resolve/ladder's, the one ladder the
// roster row is projected from too, so the strip and the rail cannot make
// different coarse claims about one workspace (owner ruling, 2026-09-28). This
// resolver only draws each rung it can claim (`rung`) and the idle family at
// the bottom (`idleFamily`), and asserts that what it drew projects back onto
// the claim the ladder chose.
//
// WITHIN a rung the order is this surface's detail:
//   - thinking: a momentary `loading`, then a standing cold gate's answer
//     being SPENT (it outranks the whole waiting rung, because the gate it
//     answers is not lifted until the re-open lands, and drawing the question
//     over the answer is what made a minute-long compaction look like a dead
//     button — owner's report, 2026-09-14), then the turn itself, then a
//     final response being `updating` (owner request, 2026-10-30);
//   - waiting on the user: interrupting (`waiting`), then a permission gate
//     (`permission`), then a question gate (`question`), then a cold gate
//     (`waiting`);
//   - idle: the momentary `interrupted`, then background, then the wakeup
//     fallback the contract admits ONLY where the footer would otherwise read
//     idle, then idle itself.
func (r *resolver) status(s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	return r.statusOver(s, s.merge.State, log)
}

// sessionStatusOf is the status S's own session stands on beneath its merge:
// the ladder walked with no merge to claim, so the rungs below the merge's
// answer as they would with no merge at all. A merge on any of the merge
// rungs (merging, failed, merged and still deploying) is removed. No status
// while no merge stands, since the status itself is then the session's. It
// is what a queue member's row draws its mark from
// (frontend.v1.RosterRowQueueSessionStatus).
func (r *resolver) sessionStatusOf(s *wsState, log dlog.Logger) *sessionStatus {
	if ladder.MergeClaim(s.merge.State) == "" {
		return &sessionStatus{}
	}
	return &sessionStatus{status: r.statusOver(s, "", log)}
}

// statusOver resolves S's status with MERGE as its merge's state.
func (r *resolver) statusOver(s *wsState, merge string, log dlog.Logger) *frontendv1.FooterStatus {
	claim, status := ladder.Resolve(merge, r.parkLocked(s.id, s).Standing(),
		func(claim ladder.Claim) (*frontendv1.FooterStatus, bool) {
			drawn := r.rung(claim, s, log)
			return drawn, drawn != nil
		},
		func() *frontendv1.FooterStatus { return r.idleFamily(s) })
	if drawn, ok := ladder.FooterClaim(status); !ok || drawn != claim {
		log.Error("daemon.footer.status_claim",
			"the footer drew a status that does not project onto the ladder claim it resolved",
			dlog.Context{
				"claim":               string(claim),
				"drawn":               string(drawn),
				"arm":                 statusName(status),
				"invariant_violation": "the footer and the roster must make the same coarse claim",
				"remediation":         "draw the rung's own arm, or place the arm in ladder.FooterClaim",
			})
	}
	return status
}

// rung draws one ladder rung, or nil when this workspace's facts make no claim
// there.
func (r *resolver) rung(claim ladder.Claim, s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	switch claim {
	case ladder.Merging:
		return r.merging(s, log)
	case ladder.AgentReplFault:
		return r.agentReplFault(s, log)
	case ladder.Starting:
		return r.starting(s, log)
	case ladder.NetworkFault:
		return r.networkFault(s, log)
	case ladder.Finishing:
		return r.closing(s, log)
	case ladder.MergeFailed:
		return r.mergeFailed(s, log)
	case ladder.Merged:
		return r.merged(s, log)
	case ladder.VendorFault:
		return r.vendorFault(s, log)
	case ladder.Degraded:
		return r.degraded(s, log)
	case ladder.Waiting:
		if s.coldAnswer != nil {
			// The answer being spent outranks the whole waiting rung; the
			// thinking rung draws it.
			return nil
		}
		return r.waiting(s, log)
	case ladder.DaemonImpaired:
		return r.daemonImpaired(s, log)
	case ladder.Thinking:
		if arm := r.loading(s, log); arm != nil {
			return arm
		}
		if arm := r.coldGateAnswer(s, log); arm != nil {
			return arm
		}
		if arm := r.thinking(s, log); arm != nil {
			return arm
		}
		return r.updating(s)
	default:
		log.Error("daemon.footer.status_rung", "the ladder asked the footer for a rung it has no drawing for",
			dlog.Context{
				"claim":               string(claim),
				"invariant_violation": "every ladder rung above idle has a footer drawing",
				"remediation":         "add the rung to resolver.rung",
			})
		return nil
	}
}

// idleFamily draws the bottom rung, which always answers.
func (r *resolver) idleFamily(s *wsState) *frontendv1.FooterStatus {
	if arm := r.interrupted(s); arm != nil {
		return arm
	}
	if arm := r.background(s); arm != nil {
		return arm
	}
	if arm := r.wakeup(s); arm != nil {
		return arm
	}
	return r.idle(s)
}

// agentReplFault resolves the link's step, or a standing agent-repl fault of
// the session's own, or nil while agent-repl's own services serve it. A link
// that serves WITH DEGRADATION is not a fault: it is usable, and the degraded
// rung draws it (owner ruling, 2026-09-28). An impaired DAEMON is not this
// rung's either: it outranks only idle, and daemonImpaired draws it (owner
// ruling, 2026-11-13).
//
// A PARKED SESSION NEVER REACHES HERE. The ladder skips the whole rung while
// the idle sweep's park stands (resolve/ladder): the sweep put the route down
// itself and a prompt brings it straight back, so there is no fault to report.
// The webapp makes that more than a wording question: its composer gate is
// this arm's color (render-colors.json, blue closes it), so `dead` for a
// parked session would withhold the very prompt that revives it.
func (r *resolver) agentReplFault(s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	if !s.linkSeen {
		// NO LINK STATE YET IS NOT "SERVING". A standing fault that says the
		// session cannot be reached is evidence in its own right — a bring-up
		// that never produced a link edge at all is exactly the case row N1 1
		// of the footer topology audit was about.
		// A route never seen that only awaits its bring-up is the starting
		// rung's, never a fault.
		return r.agentReplByFault(s, log)
	}
	// A VENDOR THAT DID NOT START IS THE VENDOR'S FAULT, NOT THE LINK'S: a
	// spawned shim stopped after its vendor failed reads as a dead link that
	// never connected, which is the shim PROCESS's word, and the stop was this
	// daemon's own doing. So while a vendor-start fault stands, only a route
	// still being dialed or redialed, or a standing agent-repl fault, claims
	// this rung; the vendor rung draws the rest (owner ruling, 2026-10-02).
	if s.link != shimclient.LinkDialing && s.link != shimclient.LinkRedialing && r.standingFault(s, health.FaultStatusVendorFault) != nil {
		return r.agentReplByFault(s, log)
	}
	// A STANDING COLD GATE RUNS NO SHIM until it is answered (owner ruling,
	// 2026-10-27): its route being down is the gate's own state, never a
	// fault, so only a RECORDED fault (a failed answer's re-open) claims this
	// rung, and otherwise the gate's `waiting` rung draws the workspace.
	if s.coldGate.Standing && s.link == shimclient.LinkDead {
		return r.agentReplByFault(s, log)
	}
	// A SHIM A RELAUNCH STOOD DOWN IS NO FAULT (2026-11-23): the relaunch
	// replaces it at once and the session carries on in the replacement, so
	// its dead link is this daemon's own planned step. At a deploy every
	// stale shim's stand-down drew `dead` until its replacement linked, and
	// the roster published each workspace dead and back. Only a RECORDED
	// fault (a failed resume's) claims the rung while the relaunch stands.
	if s.replacing && s.link == shimclient.LinkDead {
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: a relaunch is replacing the stood-down shim",
			dlog.Context{"function": "status", "branch": "a relaunch is replacing the stood-down shim"})
		return r.agentReplByFault(s, log)
	}
	arm := &frontendv1.FooterStatusAgentReplFault{}
	switch {
	case s.link == shimclient.LinkDialing:
		// THE SHIM IS BEING DIALED: the session is booting, which the
		// starting rung draws. The link state is the live truth about the
		// link, so a standing fault does not outrank it here; the starting
		// cell carries the fault's line instead.
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case s.link == shimclient.LinkDialing", dlog.Context{"function": "status", "branch": "case s.link == shimclient.LinkDialing"})
		return nil
	case s.link == shimclient.LinkRedialing:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case s.link == shimclient.LinkRedialing", dlog.Context{"function": "status", "branch": "case s.link == shimclient.LinkRedialing"})
		arm.Substatus = &frontendv1.FooterStatusAgentReplFault_Severed{
			Severed: &frontendv1.FooterSubStatusAgentReplFaultSevered{}}
	case s.link == shimclient.LinkDead && s.everConnected:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case s.link == shimclient.LinkDead && s.everConnected", dlog.Context{"function": "status", "branch": "case s.link == shimclient.LinkDead && s.everConnected"})
		arm.Substatus = &frontendv1.FooterStatusAgentReplFault_Dead{
			Dead: &frontendv1.FooterSubStatusAgentReplFaultDead{}}
	case s.link == shimclient.LinkDead:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case s.link == shimclient.LinkDead", dlog.Context{"function": "status", "branch": "case s.link == shimclient.LinkDead"})
		arm.Substatus = &frontendv1.FooterStatusAgentReplFault_StartFailed{
			StartFailed: &frontendv1.FooterSubStatusAgentReplFaultStartFailed{}}
	case s.hostStream != s.webStream && s.turn == nil && !s.servedOverBrokenHop:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case s.hostStream != s.webStream", dlog.Context{"function": "status", "branch": "case s.hostStream != s.webStream"})
		// SEVERED MEANS ACTUALLY SEVERED (owner ruling, 2026-10-31: a
		// workspace that answered a prompt over a down hop stayed blue, "an
		// invariant violation"). A turn in flight, or one that started or
		// ended since the hop went down, proves the route reaches a reader,
		// so the claim does not stand.
		// A HOP IS DOWN. The daemon-to-shim link serves, but one of the two
		// client streams does not while the other does, so the workspace is
		// not connected (daemon.md invariant 11) and the footer says so
		// rather than drawing a status nobody is receiving.
		//
		// NO CLIENT ATTACHED IS NOT A HOP DOWN. With both streams released
		// (the editor closed the workspace's view) no reader is attached to
		// be cut off, and this status is also the roster row's, which a
		// closed or merged workspace keeps: drawing it severed would paint
		// every workspace nobody is viewing blue.
		arm.Substatus = &frontendv1.FooterStatusAgentReplFault_Severed{
			Severed: &frontendv1.FooterSubStatusAgentReplFaultSevered{}}
	default:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: default", dlog.Context{"function": "status", "branch": "default"})
		// THE LINK SERVES. Only a standing agent-repl fault, or the last
		// turn dying with agent-repl's own machinery, can still claim the rung.
		if arm := r.agentReplByFault(s, log); arm != nil {
			return arm
		}
		if !s.agentReplTurnFault() {
			return nil
		}
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: an agent-repl turn fault stands", dlog.Context{"function": "status", "branch": "an agent-repl turn fault stands", "cause": s.turnFault.words.Cause})
		arm.Substatus = &frontendv1.FooterStatusAgentReplFault_TurnDied{
			TurnDied: &frontendv1.FooterSubStatusAgentReplFaultTurnDied{}}
	}
	arm.Activity = r.agentReplFaultActivity(s, log)
	return &frontendv1.FooterStatus{
		Status: &frontendv1.FooterStatus_AgentReplFault{AgentReplFault: arm}}
}

// starting resolves the starting rung: the session is BOOTING, an expected step
// and never a fault (owner ruling, 2026-10-13). It stands while the shim is
// being dialed, or while a turn accepted, a session announced or a bring-up
// under way awaits a route never seen (ladder.AwaitingBringUp); the
// agent_repl_fault rung above has already drawn any fault of the session's
// own that stands, and an impaired daemon ranks below this rung.
func (r *resolver) starting(s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	booting := s.linkSeen && s.link == shimclient.LinkDialing ||
		!s.linkSeen && ladder.AwaitingBringUp(s.linkSeen, s.turn != nil, s.sessionStarted, s.bringingUp)
	if !booting {
		return nil
	}
	log.Debug("daemon.footer.status_decision", "selected a footer status branch: the session is booting",
		dlog.Context{"function": "status", "branch": "the session is booting", "link_seen": s.linkSeen})
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Starting{
		Starting: &frontendv1.FooterStatusStarting{Activity: r.startingActivity(s)}}}
}

// agentReplByFault resolves the agent-repl step a STANDING FAULT OF THE
// SESSION'S OWN claims, where the link state itself claimed none. The bucket
// is the health package's verdict (THE FAULT PARTITION,
// internal/health/footer.go), taken as given: no mapping is derived here. A
// daemon-impaired fault is passed over: it stands on the ladder's
// daemon_impaired rung, which daemonImpaired draws.
func (r *resolver) agentReplByFault(s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	fault := r.strongestFault(s, func(f *Fault) bool {
		return f.Status == string(health.FaultStatusAgentReplFault) && f.SubStatus != health.FaultSubStatusDaemonImpaired
	})
	if fault == nil {
		return nil
	}
	arm := &frontendv1.FooterStatusAgentReplFault{}
	switch fault.SubStatus {
	case health.FaultSubStatusStartFailed:
		arm.Substatus = &frontendv1.FooterStatusAgentReplFault_StartFailed{
			StartFailed: &frontendv1.FooterSubStatusAgentReplFaultStartFailed{}}
	case health.FaultSubStatusDead:
		arm.Substatus = &frontendv1.FooterStatusAgentReplFault_Dead{
			Dead: &frontendv1.FooterSubStatusAgentReplFaultDead{}}
	case health.FaultSubStatusSevered:
		arm.Substatus = &frontendv1.FooterStatusAgentReplFault_Severed{
			Severed: &frontendv1.FooterSubStatusAgentReplFaultSevered{}}
	default:
		log.Error("daemon.footer.fault_bucket_unknown",
			"a standing fault claims the agent-repl fault status with a step this resolver cannot draw",
			dlog.Context{
				"kind": fault.Kind, "substatus": fault.SubStatus,
				"invariant_violation": "every agent-repl fault bucket has a drawing",
				"remediation":         "add the bucket to agentReplByFault",
			})
		return nil
	}
	log.Debug("daemon.footer.status_decision", "selected a footer status branch: agent-repl fault by standing fault",
		dlog.Context{"function": "status", "branch": "agent-repl fault by standing fault", "kind": fault.Kind})
	arm.Activity = r.agentReplFaultActivity(s, log)
	return &frontendv1.FooterStatus{
		Status: &frontendv1.FooterStatus_AgentReplFault{AgentReplFault: arm}}
}

// daemonImpaired resolves the daemon_impaired rung: a standing fault that says
// the DAEMON ITSELF cannot give the session a service it needs, or nil. It is
// the ladder's lowest claim above idle (owner ruling, 2026-11-13), so it is
// drawn only where nothing the session is doing, and nothing wrong with the
// session itself, claims the strip. It keeps the arm it has always drawn,
// `agent_repl_fault · daemon_impaired`, which ladder.FooterClaim projects onto
// this rung.
func (r *resolver) daemonImpaired(s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	fault := r.strongestFault(s, func(f *Fault) bool {
		return f.Status == string(health.FaultStatusAgentReplFault) && f.SubStatus == health.FaultSubStatusDaemonImpaired
	})
	if fault == nil {
		return nil
	}
	log.Debug("daemon.footer.status_decision", "selected a footer status branch: daemon impaired by standing fault",
		dlog.Context{"function": "status", "branch": "daemon impaired by standing fault", "kind": fault.Kind})
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_AgentReplFault{
		AgentReplFault: &frontendv1.FooterStatusAgentReplFault{
			Substatus: &frontendv1.FooterStatusAgentReplFault_DaemonImpaired{
				DaemonImpaired: &frontendv1.FooterSubStatusAgentReplFaultDaemonImpaired{}},
			Activity: r.agentReplFaultActivity(s, log),
		}}}
}

// networkFault resolves the network rung: a standing fault that says this
// machine cannot reach the network, or nil.
func (r *resolver) networkFault(s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	fault := r.standingFault(s, health.FaultStatusNetworkFault)
	if fault == nil {
		return nil
	}
	if fault.SubStatus != health.FaultSubStatusOffline {
		log.Error("daemon.footer.fault_bucket_unknown",
			"a standing fault claims the network fault status with a step this resolver cannot draw",
			dlog.Context{
				"kind": fault.Kind, "substatus": fault.SubStatus,
				"invariant_violation": "every network fault bucket has a drawing",
				"remediation":         "add the bucket to networkFault",
			})
		return nil
	}
	log.Debug("daemon.footer.status_decision", "selected a footer status branch: network fault by standing fault",
		dlog.Context{"function": "status", "branch": "network fault by standing fault", "kind": fault.Kind})
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_NetworkFault{
		NetworkFault: &frontendv1.FooterStatusNetworkFault{
			Substatus: &frontendv1.FooterStatusNetworkFault_Offline{Offline: &frontendv1.FooterSubStatusNetworkFaultOffline{}},
			Activity:  r.networkFaultActivity(s, fault),
		}}}
}

// closing resolves the close step, or nil when no close is blocked.
//
// A STANDING CLOSE REQUEST YIELDS TO WORK: it may wait for hours on a child,
// and the closing rung outranks thinking and waiting, so while a turn runs or
// the user is asked something it claims nothing and those rungs draw. A
// one-time refusal keeps its rung: the user just asked, and is answered.
func (r *resolver) closing(s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	if s.closing == nil {
		return nil
	}
	arm := &frontendv1.FooterStatusFinishing{Activity: r.closingActivity(s)}
	switch {
	case !s.closing.Standing:
		arm.Substatus = &frontendv1.FooterStatusFinishing_Blocked{Blocked: &frontendv1.FooterSubStatusFinishBlocked{}}
	case s.turnRunning() || waitsOnUser(s):
		log.Debug("daemon.footer.status_decision", "the standing close yields to the work in flight", dlog.Context{"function": "closing", "branch": "standing close yields"})
		return nil
	default:
		arm.Substatus = &frontendv1.FooterStatusFinishing_Waiting{Waiting: &frontendv1.FooterSubStatusFinishWaiting{}}
	}
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Finishing{Finishing: arm}}
}

// waitsOnUser reports whether the waiting rung draws for S: the conditions of
// waiting's steps, which a standing close request yields to.
// TestAStandingCloseYieldsExactlyWhereTheWaitingRungDraws holds the two
// together.
func waitsOnUser(s *wsState) bool {
	return s.interrupting || len(s.permissionOrder) > 0 || len(s.questionOrder) > 0 || s.coldGate.Standing
}

// interrupted resolves the momentary interrupted status.
func (r *resolver) interrupted(s *wsState) *frontendv1.FooterStatus {
	if s.interrupted == nil {
		return nil
	}
	arm := &frontendv1.FooterStatusInterrupted{Activity: r.interruptedActivity(s)}
	if s.interrupted.kind == interruptedByHostShutdown {
		arm.Substatus = &frontendv1.FooterStatusInterrupted_HostShutdown{
			HostShutdown: &frontendv1.FooterSubStatusInterruptedByHostShutdown{}}
	} else {
		arm.Substatus = &frontendv1.FooterStatusInterrupted_ByUser{
			ByUser: &frontendv1.FooterSubStatusInterruptedByUser{}}
	}
	return &frontendv1.FooterStatus{
		Status: &frontendv1.FooterStatus_Interrupted{Interrupted: arm}}
}

// loading resolves the momentary loading status. Its activity is REQUIRED: the
// injection IS the status, so an item line always exists.
func (r *resolver) loading(s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	if s.loading == nil {
		return nil
	}
	arm := &frontendv1.FooterStatusLoading{Activity: r.loadingActivity(s)}
	switch s.loading.kind {
	case loadingMemory:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case loadingMemory", dlog.Context{"function": "status", "branch": "case loadingMemory"})
		arm.Substatus = &frontendv1.FooterStatusLoading_Memory{
			Memory: &frontendv1.FooterSubStatusLoadingMemory{}}
	case loadingInvoked:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case loadingInvoked", dlog.Context{"function": "status", "branch": "case loadingInvoked"})
		arm.Substatus = &frontendv1.FooterStatusLoading_Invoked{
			Invoked: &frontendv1.FooterSubStatusLoadingInvoked{}}
	case loadingDiscovered:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case loadingDiscovered", dlog.Context{"function": "status", "branch": "case loadingDiscovered"})
		arm.Substatus = &frontendv1.FooterStatusLoading_Discovered{
			Discovered: &frontendv1.FooterSubStatusLoadingDiscovered{}}
	case loadingListing:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case loadingListing", dlog.Context{"function": "status", "branch": "case loadingListing"})
		arm.Substatus = &frontendv1.FooterStatusLoading_Listing{
			Listing: &frontendv1.FooterSubStatusLoadingListing{}}
	}
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Loading{Loading: arm}}
}

// vendorFault resolves the vendor rung: a vendor that will not start (by its
// standing fault), else the vendor or account block, else a call the vendor
// is retrying, else nil. A VENDOR-START FAULT RANKS FIRST: it means no session
// exists, so whatever a previous session's turn said about the vendor is
// stale beside it.
func (r *resolver) vendorFault(s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	if fault := r.standingFault(s, health.FaultStatusVendorFault); fault != nil {
		arm := &frontendv1.FooterStatusVendorFault{}
		switch fault.SubStatus {
		case health.FaultSubStatusVendorRetry:
			arm.Substatus = &frontendv1.FooterStatusVendorFault_VendorRetry{
				VendorRetry: &frontendv1.FooterSubStatusVendorFaultVendorRetry{}}
		case health.FaultSubStatusVendorRejection:
			arm.Substatus = &frontendv1.FooterStatusVendorFault_VendorRejection{
				VendorRejection: &frontendv1.FooterSubStatusVendorFaultVendorRejection{}}
		case health.FaultSubStatusVendorFailed:
			arm.Substatus = &frontendv1.FooterStatusVendorFault_VendorFailed{
				VendorFailed: &frontendv1.FooterSubStatusVendorFaultVendorFailed{}}
		default:
			log.Error("daemon.footer.fault_bucket_unknown",
				"a standing fault claims the vendor fault status with a step this resolver cannot draw",
				dlog.Context{
					"kind": fault.Kind, "substatus": fault.SubStatus,
					"invariant_violation": "every vendor fault bucket has a drawing",
					"remediation":         "add the bucket to vendorFault",
				})
			return nil
		}
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: vendor fault by standing fault",
			dlog.Context{"function": "status", "branch": "vendor fault by standing fault", "kind": fault.Kind})
		arm.Activity = r.vendorFaultActivity(s)
		return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_VendorFault{VendorFault: arm}}
	}
	if s.blocked == nil {
		if !s.retryBlocks() && s.vendorRetry == nil {
			if !s.vendorTurnFault() {
				return nil
			}
			// THE VENDOR ENDED OR REFUSED THE LAST TURN (owner ruling,
			// 2026-10-06): a vendor fault standing until the next turn starts,
			// its line the per-cause sentence. A standing account block keeps
			// its own step instead (below).
			log.Debug("daemon.footer.status_decision", "selected a footer status branch: a vendor turn fault stands", dlog.Context{"function": "status", "branch": "a vendor turn fault stands", "cause": s.turnFault.words.Cause})
			return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_VendorFault{VendorFault: &frontendv1.FooterStatusVendorFault{
				Substatus: &frontendv1.FooterStatusVendorFault_VendorError{VendorError: &frontendv1.FooterSubStatusVendorFaultVendorError{}},
				Activity:  r.vendorFaultActivity(s),
			}}}
		}
		// A TURN WHOSE CALL THE VENDOR IS RETRYING CANNOT ADVANCE, so it is a
		// vendor fault until the retried agent is answered (ladder/retry.go);
		// a turn agent-repl will retry is one too, until its retry runs
		// (vendorretry.go).
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: the turn's call is being retried", dlog.Context{"function": "status", "branch": "the turn's call is being retried", "agent_repl_retry": s.vendorRetry != nil})
		return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_VendorFault{VendorFault: &frontendv1.FooterStatusVendorFault{
			Substatus: &frontendv1.FooterStatusVendorFault_ApiRetrying{ApiRetrying: &frontendv1.FooterSubStatusVendorFaultApiRetrying{}},
			Activity:  r.vendorFaultActivity(s),
		}}}
	}
	arm := &frontendv1.FooterStatusVendorFault{Activity: r.vendorFaultActivity(s)}
	switch s.blocked.kind {
	case blockedAuth:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case blockedAuth", dlog.Context{"function": "status", "branch": "case blockedAuth"})
		arm.Substatus = &frontendv1.FooterStatusVendorFault_Auth{
			Auth: &frontendv1.FooterSubStatusVendorFaultAuth{}}
	case blockedUsageLimit:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case blockedUsageLimit", dlog.Context{"function": "status", "branch": "case blockedUsageLimit"})
		arm.Substatus = &frontendv1.FooterStatusVendorFault_UsageLimit{
			UsageLimit: &frontendv1.FooterSubStatusVendorFaultUsageLimit{}}
	case blockedVendorError:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case blockedVendorError", dlog.Context{"function": "status", "branch": "case blockedVendorError"})
		arm.Substatus = &frontendv1.FooterStatusVendorFault_VendorError{
			VendorError: &frontendv1.FooterSubStatusVendorFaultVendorError{}}
	case blockedBilling:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case blockedBilling", dlog.Context{"function": "status", "branch": "case blockedBilling"})
		arm.Substatus = &frontendv1.FooterStatusVendorFault_Billing{
			Billing: &frontendv1.FooterSubStatusVendorFaultBilling{}}
	case blockedQueryDied:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case blockedQueryDied", dlog.Context{"function": "status", "branch": "case blockedQueryDied"})
		arm.Substatus = &frontendv1.FooterStatusVendorFault_QueryDied{
			QueryDied: &frontendv1.FooterSubStatusVendorFaultQueryDied{}}
	}
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_VendorFault{VendorFault: arm}}
}

// merging projects a merge IN FLIGHT onto its step. The ladder calls it only
// when the merge state stands on the merging rung, so a concluded merge --
// failed or merged -- never reaches here: each is its own arm.
//
// THE STEP IS THE ORCHESTRATOR'S FACT; the footer never guesses one. A merge
// in flight whose facts name no step it knows is an orchestrator defect,
// recorded at ERROR and drawn with no substatus rather than a made-up one.
//
// A TURN THE SESSION RUNS IS DRAWN AS THE TURN (owner request, 2026-11-15):
// while one is in flight the rung makes no claim, so the ladder walks on to
// the turn's own rung, and the merge's step comes back the moment the turn
// ends. Two exceptions stay here: an ask the merge's own turn opens is the
// merge waiting on the user, and a merge awaiting the workspace falling free
// waits on that very turn, which its `awaiting_free · turn_in_flight` names.
func (r *resolver) merging(s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	if held := mergeWaitingOnUser(s); held != nil {
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: merging waiting on user", dlog.Context{"function": "status", "branch": "merging waiting on user", "step": string(s.merge.Step)})
		return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Merging{Merging: held}}
	}
	if s.turnRunning() && s.merge.Step != StepAwaitingFree {
		log.Debug("daemon.footer.status_decision", "the merge's session runs a turn, so the merging rung yields to it", dlog.Context{"function": "status", "branch": "merging yields to a turn", "step": string(s.merge.Step)})
		return nil
	}
	arm := &frontendv1.FooterStatusMerging{Activity: r.mergingActivity(s)}
	m := s.merge
	switch m.Step {
	case StepAwaitingFree:
		arm.Substatus = &frontendv1.FooterStatusMerging_AwaitingFree{AwaitingFree: r.awaitingFree(s)}
	case StepFinishing:
		arm.Substatus = &frontendv1.FooterStatusMerging_Finishing{Finishing: &frontendv1.FooterSubStatusMergingFinishing{}}
	case StepEnqueued:
		arm.Substatus = &frontendv1.FooterStatusMerging_Enqueued{Enqueued: &frontendv1.FooterSubStatusMergingEnqueued{
			Place: uint32(m.QueuePlace), Waiting: uint32(m.QueueWaiting)}}
	case StepPreDeploy:
		arm.Substatus = &frontendv1.FooterStatusMerging_PreDeploy{PreDeploy: &frontendv1.FooterSubStatusMergingPreDeploy{}}
	case StepRebasing:
		arm.Substatus = &frontendv1.FooterStatusMerging_Rebasing{Rebasing: &frontendv1.FooterSubStatusMergingRebasing{
			Replayed: uint32(m.Replayed), Total: uint32(m.Total)}}
	case StepConflictResolution:
		arm.Substatus = &frontendv1.FooterStatusMerging_ConflictResolution{ConflictResolution: &frontendv1.FooterSubStatusMergingConflictResolution{}}
	case StepTesting:
		arm.Substatus = &frontendv1.FooterStatusMerging_Testing{Testing: &frontendv1.FooterSubStatusMergingTesting{}}
	case StepFixing:
		arm.Substatus = &frontendv1.FooterStatusMerging_Fixing{Fixing: &frontendv1.FooterSubStatusMergingFixing{
			Attempt: uint32(m.Attempt), MaxAttempts: uint32(m.MaxAttempts)}}
	case StepCommitting:
		arm.Substatus = &frontendv1.FooterStatusMerging_Committing{Committing: &frontendv1.FooterSubStatusMergingCommitting{}}
	case StepDeploying:
		arm.Substatus = &frontendv1.FooterStatusMerging_Deploying{Deploying: &frontendv1.FooterSubStatusMergingDeploying{}}
	case StepPostDeploy:
		arm.Substatus = &frontendv1.FooterStatusMerging_PostDeploy{PostDeploy: &frontendv1.FooterSubStatusMergingPostDeploy{}}
	case StepAwaitingTurn:
		arm.Substatus = &frontendv1.FooterStatusMerging_AwaitingTurn{AwaitingTurn: &frontendv1.FooterSubStatusMergingAwaitingTurn{
			Ahead: uint32(m.Ahead)}}
	case StepGithubMergeQueue:
		arm.Substatus = &frontendv1.FooterStatusMerging_GithubMergeQueue{GithubMergeQueue: &frontendv1.FooterSubStatusMergingGithubMergeQueue{
			Place: uint32(m.GithubPlace), Total: uint32(m.GithubTotal)}}
	case StepTestingFix:
		arm.Substatus = &frontendv1.FooterStatusMerging_TestingFix{TestingFix: &frontendv1.FooterSubStatusMergingTestingFix{}}
	case StepDeployingFix:
		arm.Substatus = &frontendv1.FooterStatusMerging_DeployingFix{DeployingFix: &frontendv1.FooterSubStatusMergingDeployingFix{}}
	default:
		log.Error("daemon.footer.merge_step", "a merge in flight names no step the footer draws; it is drawn with no substatus",
			dlog.Context{
				"state":               m.State,
				"step":                string(m.Step),
				"invariant_violation": "every merge in flight stands on a named step",
				"remediation":         "set MergeFacts.Step with every queued or merging state",
			})
	}
	if m.Held {
		arm.Held = &frontendv1.FooterMergingHeld{}
	}
	log.Debug("daemon.footer.status_decision", "selected a footer status branch: merging", dlog.Context{"function": "status", "branch": "merging", "step": string(m.Step), "held": m.Held})
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Merging{Merging: arm}}
}

// awaitingFree draws what a merge that has not started waits on: the awaited
// workspace's turn in flight and its live work, read from the footer's own
// state of that workspace -- the requester's own, or the other workspace's
// (MergeFacts.AwaitOther). A change to the other workspace republishes this
// one (awaitersLocked), so the counts never go stale. Called under r.mu.
func (r *resolver) awaitingFree(s *wsState) *frontendv1.FooterSubStatusMergingAwaitingFree {
	awaited := s
	out := &frontendv1.FooterSubStatusMergingAwaitingFree{}
	if s.merge.AwaitOther != "" {
		out.OtherWorkspace = s.merge.AwaitOtherName
		awaited = r.states[s.merge.AwaitOther]
		if awaited == nil {
			return out
		}
	}
	out.TurnInFlight = awaited.turn != nil
	if awaited.liveWorkSeen {
		out.Subagents = uint32(len(awaited.liveWork.Agents))
		out.Shells = uint32(len(awaited.liveWork.Shells))
		out.Monitors = uint32(len(awaited.liveWork.Monitors))
		out.Pending = uint32(len(awaited.liveWork.Pending))
	}
	return out
}

// mergeWaitingOnUser draws a merge held on the user, or nil when it is not.
//
// ONLY CONFLICT RESOLUTION AND FIXING CAN BE HELD: they are the steps that
// hand this workspace's session a turn of the merge's own, so an ask the
// session opens while one stands is the merge's agent asking. The substatus
// and the line that names the ask are one decision, so neither stands alone:
// a consent ask outranks a question batch, as it does under `waiting`, and the
// earliest open one of the kind is named. The step's substatus comes back the
// moment the last ask is answered or withdrawn.
func mergeWaitingOnUser(s *wsState) *frontendv1.FooterStatusMerging {
	if s.merge.Step != StepConflictResolution && s.merge.Step != StepFixing {
		return nil
	}
	salient := &frontendv1.FooterStatusMergingSalient{}
	switch {
	case len(s.permissionOrder) > 0:
		ask := s.permissions[s.permissionOrder[0]]
		salient.At = stamp(ask.at)
		salient.Kind = &frontendv1.FooterStatusMergingSalient_GatedCall{
			GatedCall: &frontendv1.FooterStatusActivityGatedCall{Text: ask.text}}
	case len(s.questionOrder) > 0:
		batch := s.questions[s.questionOrder[0]]
		salient.At = stamp(batch.at)
		salient.Kind = &frontendv1.FooterStatusMergingSalient_QuestionLead{
			QuestionLead: &frontendv1.FooterStatusActivityQuestionLead{Text: batch.text}}
	default:
		return nil
	}
	return &frontendv1.FooterStatusMerging{
		Substatus: &frontendv1.FooterStatusMerging_WaitingOnUser{WaitingOnUser: &frontendv1.FooterSubStatusMergingWaitingOnUser{}},
		Activity:  &frontendv1.FooterStatusMergingActivity{Tier: &frontendv1.FooterStatusMergingActivity_Salient{Salient: salient}},
	}
}

// mergeFailed draws a failed merge, its substatus the AREA it failed in. A
// failed merge naming no area is an orchestrator defect, recorded at ERROR and
// drawn with no substatus rather than a made-up one.
func (r *resolver) mergeFailed(s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	arm := &frontendv1.FooterStatusMergeFailed{Activity: r.mergingActivity(s)}
	switch s.merge.FailedArea {
	case FailedConflicts:
		arm.Substatus = &frontendv1.FooterStatusMergeFailed_Conflicts{Conflicts: &frontendv1.FooterSubStatusMergeFailedConflicts{}}
	case FailedTests:
		arm.Substatus = &frontendv1.FooterStatusMergeFailed_Tests{Tests: &frontendv1.FooterSubStatusMergeFailedTests{}}
	case FailedOther:
		arm.Substatus = &frontendv1.FooterStatusMergeFailed_Other{Other: &frontendv1.FooterSubStatusMergeFailedOther{}}
	case FailedHook:
		arm.Substatus = &frontendv1.FooterStatusMergeFailed_Hook{Hook: &frontendv1.FooterSubStatusMergeFailedHook{}}
	default:
		log.Error("daemon.footer.merge_failed_area", "a failed merge names no area; it is drawn with no substatus",
			dlog.Context{
				"area":                string(s.merge.FailedArea),
				"invariant_violation": "every failed merge names the area it failed in",
				"remediation":         "set MergeFacts.FailedArea with every failed state",
			})
	}
	log.Debug("daemon.footer.status_decision", "selected a footer status branch: merge failed", dlog.Context{"function": "status", "branch": "merge failed", "area": string(s.merge.FailedArea)})
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_MergeFailed{MergeFailed: arm}}
}

// merged draws a landed merge.
func (r *resolver) merged(s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	log.Debug("daemon.footer.status_decision", "selected a footer status branch: merged", dlog.Context{"function": "status", "branch": "merged"})
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Merged{
		Merged: &frontendv1.FooterStatusMerged{Activity: r.mergingActivity(s)}}}
}

// waiting resolves the rung on which the session waits on the user: an
// interrupt landing, a permission gate, a question gate, or a cold gate. Its
// activity is REQUIRED: every one of them has a composable line by
// construction.
//
// A GATE IS NAMED BY ITS OWN STATUS (owner ruling, 2026-10-08): a permission
// gate draws `permission` and a question gate `question`, both green, never
// `waiting`. The interrupt and the cold gate keep `waiting`.
func (r *resolver) waiting(s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	arm := &frontendv1.FooterStatusWaiting{}
	// EACH STEP AND THE SALIENT LINE THAT EXPLAINS IT ARE ONE DECISION, so a
	// waiting step can never stand without its line.
	switch {
	case s.interrupting:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case s.interrupting", dlog.Context{"function": "status", "branch": "case s.interrupting"})
		arm.Substatus = &frontendv1.FooterStatusWaiting_Interrupting{
			Interrupting: &frontendv1.FooterSubStatusWaitingInterrupting{}}
		arm.Activity = waitingSalient(s.interruptingAt, func(w *frontendv1.FooterStatusWaitingSalient) {
			w.Kind = &frontendv1.FooterStatusWaitingSalient_Interrupting{
				Interrupting: &frontendv1.FooterStatusActivityInterrupting{Text: interruptingLine}}
		})
	case len(s.permissionOrder) > 0:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case len(s.permissionOrder) > 0", dlog.Context{"function": "status", "branch": "case len(s.permissionOrder) > 0"})
		ask := s.permissions[s.permissionOrder[0]]
		return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Permission{Permission: &frontendv1.FooterStatusPermission{
			Activity: &frontendv1.FooterStatusPermissionActivity{Salient: &frontendv1.FooterStatusPermissionSalient{
				At: stamp(ask.at),
				Kind: &frontendv1.FooterStatusPermissionSalient_GatedCall{
					GatedCall: &frontendv1.FooterStatusActivityGatedCall{Text: ask.text}},
			}},
		}}}
	case len(s.questionOrder) > 0:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case len(s.questionOrder) > 0", dlog.Context{"function": "status", "branch": "case len(s.questionOrder) > 0"})
		batch := s.questions[s.questionOrder[0]]
		return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Question{Question: &frontendv1.FooterStatusQuestion{
			Activity: &frontendv1.FooterStatusQuestionActivity{Salient: &frontendv1.FooterStatusQuestionSalient{
				At: stamp(batch.at),
				Kind: &frontendv1.FooterStatusQuestionSalient_QuestionLead{
					QuestionLead: &frontendv1.FooterStatusActivityQuestionLead{Text: batch.text}},
			}},
		}}}
	case s.coldGate.Standing:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case s.coldGate.Standing", dlog.Context{"function": "status", "branch": "case s.coldGate.Standing"})
		arm.Substatus = &frontendv1.FooterStatusWaiting_ColdGate{
			ColdGate: &frontendv1.FooterSubStatusWaitingColdGate{}}
		arm.Activity = waitingSalient(s.coldGateAt, func(w *frontendv1.FooterStatusWaitingSalient) {
			w.Kind = &frontendv1.FooterStatusWaitingSalient_ColdGateCost{
				ColdGateCost: coldGateCostLine(s.coldGate.Cost)}
		})
	default:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: default", dlog.Context{"function": "status", "branch": "default"})
		return nil
	}
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Waiting{Waiting: arm}}
}

// coldGateAnswer resolves a cold gate's answer while it is being spent, or nil
// when no answer is in flight.
//
// IT INVENTS NO VOCABULARY (owner ruling, 2026-09-14). The status is
// `thinking`; the step is the one the chosen remediation already has — the
// SAME `compacting` step the vendor's auto-compaction takes, so the two read
// alike — and the line is the daemon's own progress sentence.
func (r *resolver) coldGateAnswer(s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	if s.coldAnswer == nil {
		return nil
	}
	arm := &frontendv1.FooterStatusWorking{}
	switch s.coldAnswer.Choice {
	case ChoiceCompact, ChoiceCompactAndResume:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: cold gate answered with compact", dlog.Context{"function": "status", "branch": "cold gate answered with compact"})
		arm.Substatus = &frontendv1.FooterStatusWorking_Compacting{
			Compacting: &frontendv1.FooterSubStatusWorkingCompacting{}}
	case ChoiceClear:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: cold gate answered with clear", dlog.Context{"function": "status", "branch": "cold gate answered with clear"})
		arm.Substatus = &frontendv1.FooterStatusWorking_Clearing{
			Clearing: &frontendv1.FooterSubStatusWorkingClearing{}}
	default:
		// A PAID RESUME SUBMITS THE CONVERSATION AND NOTHING ELSE, which is
		// what `submitting` already says; an unrecognized choice reads the
		// same rather than falling out of the tree unpainted.
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: cold gate answered with pay", dlog.Context{"function": "status", "branch": "cold gate answered with pay"})
		arm.Substatus = &frontendv1.FooterStatusWorking_Submitting{
			Submitting: &frontendv1.FooterSubStatusWorkingSubmitting{}}
	}
	arm.Activity = r.workingActivity(s, arm)
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Working{Working: arm}}
}

// wakeup resolves the self-scheduled wakeup fallback, which the contract
// admits only where the footer would otherwise read idle.
func (r *resolver) wakeup(s *wsState) *frontendv1.FooterStatus {
	if s.wakeup == nil {
		return nil
	}
	wakeup := &frontendv1.FooterStatusActivityWakeup{WakeAtMs: epochMs(s.wakeup.wakeAt)}
	if s.wakeup.reason != "" {
		wakeup.Reason = &frontendv1.FooterStatusActivityWakeupReason{Text: s.wakeup.reason}
	}
	return &frontendv1.FooterStatus{
		Status: &frontendv1.FooterStatus_Waiting{
			Waiting: &frontendv1.FooterStatusWaiting{
				Substatus: &frontendv1.FooterStatusWaiting_Wakeup{
					Wakeup: &frontendv1.FooterSubStatusWaitingWakeup{}},
				Activity: waitingSalient(s.wakeup.at, func(w *frontendv1.FooterStatusWaitingSalient) {
					w.Kind = &frontendv1.FooterStatusWaitingSalient_Wakeup{Wakeup: wakeup}
				}),
			},
		},
	}
}

// interruptingLine is the waiting · interrupting step's line.
const interruptingLine = "stopping the current turn…"

// thinking resolves the turn's step, or nil when no turn is in flight.
//
// A VENDOR COMPACTION IS A TURN IN FLIGHT even before the turn-open edge it
// belongs to lands: `SessionUpdate.compacting` arrives first, and the roster
// draws `compacting` from that same fact the moment it does. Answering nil
// there left the strip reading idle beside a rail reading compacting.
func (r *resolver) thinking(s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	if !s.turnRunning() {
		return nil
	}
	arm := &frontendv1.FooterStatusWorking{}
	switch {
	case s.turn == nil:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case s.turn == nil (vendor compaction)", dlog.Context{"function": "status", "branch": "case s.turn == nil (vendor compaction)"})
		arm.Substatus = &frontendv1.FooterStatusWorking_Compacting{
			Compacting: &frontendv1.FooterSubStatusWorkingCompacting{}}
	case s.turn.Act == ActClear && !s.cutLanded:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case s.turn.Act == ActClear && !s.cutLanded", dlog.Context{"function": "status", "branch": "case s.turn.Act == ActClear && !s.cutLanded"})
		arm.Substatus = &frontendv1.FooterStatusWorking_Clearing{
			Clearing: &frontendv1.FooterSubStatusWorkingClearing{}}
	case (s.turn.Act == ActCompact && !s.cutLanded) || s.compacting:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case (s.turn.Act == ActCompact && !s.cutLanded) || s.compacting", dlog.Context{"function": "status", "branch": "case (s.turn.Act == ActCompact && !s.cutLanded) || s.compacting"})
		arm.Substatus = &frontendv1.FooterStatusWorking_Compacting{
			Compacting: &frontendv1.FooterSubStatusWorkingCompacting{}}
	case !s.sawActivity:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case !s.sawActivity", dlog.Context{"function": "status", "branch": "case !s.sawActivity"})
		arm.Substatus = &frontendv1.FooterStatusWorking_Submitting{
			Submitting: &frontendv1.FooterSubStatusWorkingSubmitting{WithinGrace: r.withinGrace(s)}}
	default:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: default", dlog.Context{"function": "status", "branch": "default"})
		arm.Substatus = workingStep(s, r.vendorWait(s), r.withinGrace(s)).Substatus
	}
	arm.Activity = r.workingActivity(s, arm)
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Working{Working: arm}}
}

// updating resolves a final response being rewritten from words highlighted
// in it, or nil when none is. It sits beneath the turn on the thinking rung:
// a turn in flight is drawn `working` whatever revision runs beside it.
func (r *resolver) updating(s *wsState) *frontendv1.FooterStatus {
	if !s.updating {
		return nil
	}
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Updating{
		Updating: &frontendv1.FooterStatusUpdating{Activity: r.updatingActivity(s)}}}
}

// background resolves detached work running, or correspondence awaited from
// another workspace, while the main thread is free.
//
// IT ANSWERS FROM THE WATCHER'S LIVE-WORK SET, never from a count of the
// footer's own rows: the watcher reaps each detached item at its terminal and
// is the single authority for detached liveness on this surface and on the
// roster (see livework.go). An EMPTY set is never a background arm, whatever
// rows the footer still holds.
func (r *resolver) background(s *wsState) *frontendv1.FooterStatus {
	if !s.detachedLive() && s.awaiting == "" {
		return nil
	}
	background := &frontendv1.FooterStatusBackground{Activity: r.backgroundActivity(s)}
	if s.awaiting != "" {
		background.Awaiting = &frontendv1.FooterStatusBackgroundAwaiting{AwaitedName: s.awaiting}
	}
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Background{Background: background}}
}

// degraded resolves the degraded rung: the session serves, but the daemon's
// view of it is compromised. It is nil when the view is whole.
//
// A STATE THE SHIM NEVER RE-REPORTED is named first: it is about the whole
// session (the daemon cannot see whether a turn is in flight), where an
// observation window is about holes in what is drawn.
func (r *resolver) degraded(s *wsState, log dlog.Logger) *frontendv1.FooterStatus {
	if !s.linkSeen {
		return nil
	}
	arm := &frontendv1.FooterStatusDegraded{}
	switch {
	case s.stateUnreported:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case s.stateUnreported", dlog.Context{"function": "status", "branch": "case s.stateUnreported"})
		arm.Substatus = &frontendv1.FooterStatusDegraded_StateUnreported{
			StateUnreported: &frontendv1.FooterSubStatusDegradedStateUnreported{}}
	case s.degraded:
		log.Debug("daemon.footer.status_decision", "selected a footer status branch: case s.degraded", dlog.Context{"function": "status", "branch": "case s.degraded"})
		arm.Substatus = &frontendv1.FooterStatusDegraded_Observation{
			Observation: &frontendv1.FooterSubStatusDegradedObservation{}}
	default:
		return nil
	}
	arm.Activity = r.idleActivity(s)
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Degraded{Degraded: arm}}
}

// idle is the bottom of the tree: nothing in flight.
//
// A FAILED TURN never stands here: its fault claims a rung above
// (`vendor_fault`, `agent_repl_fault`), owner ruling 2026-10-06, so the
// `turn_failed` arm is no longer emitted.
func (r *resolver) idle(s *wsState) *frontendv1.FooterStatus {
	arm := &frontendv1.FooterStatusIdle{Activity: r.idleActivity(s)}
	if s.turnEverRan {
		arm.Substatus = &frontendv1.FooterStatusIdle_Done{Done: &frontendv1.FooterSubStatusIdleDone{}}
	} else {
		arm.Substatus = &frontendv1.FooterStatusIdle_Ready{Ready: &frontendv1.FooterSubStatusIdleReady{}}
	}
	return &frontendv1.FooterStatus{Status: &frontendv1.FooterStatus_Idle{Idle: arm}}
}

// statusName is the status arm's name, for logs and for the render-colors
// footer_status table.
func statusName(status *frontendv1.FooterStatus) string {
	switch status.GetStatus().(type) {
	case *frontendv1.FooterStatus_Idle:
		return "idle"
	case *frontendv1.FooterStatus_Working:
		return "working"
	case *frontendv1.FooterStatus_Waiting:
		return "waiting"
	case *frontendv1.FooterStatus_Permission:
		return "permission"
	case *frontendv1.FooterStatus_Question:
		return "question"
	case *frontendv1.FooterStatus_Interrupted:
		return "interrupted"
	case *frontendv1.FooterStatus_Merging:
		return "merging"
	case *frontendv1.FooterStatus_Background:
		return "background"
	case *frontendv1.FooterStatus_VendorFault:
		return "vendor_fault"
	case *frontendv1.FooterStatus_NetworkFault:
		return "network_fault"
	case *frontendv1.FooterStatus_Degraded:
		return "degraded"
	case *frontendv1.FooterStatus_TurnFailed:
		return "turn_failed"
	case *frontendv1.FooterStatus_AgentReplFault:
		return "agent_repl_fault"
	case *frontendv1.FooterStatus_Starting:
		return "starting"
	case *frontendv1.FooterStatus_Finishing:
		return "finishing"
	case *frontendv1.FooterStatus_Loading:
		return "loading"
	case *frontendv1.FooterStatus_Updating:
		return "updating"
	case *frontendv1.FooterStatus_MergeFailed:
		return "merge_failed"
	case *frontendv1.FooterStatus_Merged:
		return "merged"
	default:
		return "unset"
	}
}

// substatusName names the published arm's substatus by its oneof field, "unset"
// when the arm states no finer step and "none" when the arm has no substatus at
// all. It is read off the descriptor so a substatus added to the contract is
// named without an edit here.
func substatusName(status *frontendv1.FooterStatus) string {
	name, _ := statusStep(status)
	return name
}

// statusStep walks STATUS to its step: the step's name as substatusName
// answers it, and the step's message when one is set. It is the one walk both
// substatusName and substatusKey read.
func statusStep(status *frontendv1.FooterStatus) (string, protoreflect.Message) {
	m := status.ProtoReflect()
	armField, ok := protoarm.Set(m, "status")
	if !ok {
		return "none", nil
	}
	arm := m.Get(armField).Message()
	oneof := arm.Descriptor().Oneofs().ByName("substatus")
	if oneof == nil {
		return "none", nil
	}
	field := arm.WhichOneof(oneof)
	if field == nil {
		return "unset", nil
	}
	if field.Message() == nil {
		return string(field.Name()), nil
	}
	return string(field.Name()), arm.Get(field).Message()
}

// substatusKey names the status's step as substatusName does, followed by the
// step's own set arm when the step carries a oneof (`waiting/silent`): a move
// between two readings of one step is a move the roster projects, so it is
// told as one.
//
// A wait on the vendor still within its grace is a reading of its own
// ("submitting+grace"), so the grace passing is a move the roster projects,
// whose row turns blue with it.
func substatusKey(status *frontendv1.FooterStatus) string {
	name, step := statusStep(status)
	if step != nil && step.Descriptor().Oneofs().Len() == 1 {
		if reading := step.WhichOneof(step.Descriptor().Oneofs().Get(0)); reading != nil {
			name += "/" + string(reading.Name())
		}
	}
	if ladder.WithinGrace(status) {
		name += "+grace"
	}
	return name
}

// StatusWords names a status in plain words, its arm and its substatus when
// it states one: "vendor fault · usage limit", "degraded".
func StatusWords(status *frontendv1.FooterStatus) string {
	words := strings.ReplaceAll(statusName(status), "_", " ")
	if sub := substatusName(status); sub != "none" && sub != "unset" {
		words += " · " + strings.ReplaceAll(sub, "_", " ")
	}
	return words
}

// coldGateCostLine is the cold gate's cost line on the wire: the whole line
// and the parts it is exactly made of, the figure carrying its window fill.
func coldGateCostLine(c FiguredLine) *frontendv1.FooterStatusActivityColdGateCost {
	return &frontendv1.FooterStatusActivityColdGateCost{
		Text:   c.Text(),
		Lead:   c.Lead,
		Figure: c.wireFigure(),
		Tail:   c.Tail,
	}
}

// wire is the line in its parts on the wire, nil for a line with none. Every
// line drawn around one cold-gate figure that is not the gate's own cost line
// takes its parts from here.
func (c *FiguredLine) wire() *frontendv1.FooterColdGateFiguredLine {
	if c == nil {
		return nil
	}
	return &frontendv1.FooterColdGateFiguredLine{Lead: c.Lead, Figure: c.wireFigure(), Tail: c.Tail}
}

// wireFigure is the line's figure on the wire, carrying the window fill that
// is its color. Every wire shape around a cold-gate figure takes it from here.
func (c FiguredLine) wireFigure() *frontendv1.FooterColdGateFigure {
	return &frontendv1.FooterColdGateFigure{Text: c.Figure, WindowFill: c.WindowFill}
}
