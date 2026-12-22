package footer

import (
	"time"

	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/health"
)

// WHY A FAULT STANDS, in one fixed plain English sentence per cause (owner
// ruling, 2026-12-22). The strip never draws an error's own text, an exit code
// or a process's output: those are recorded, by the edge that brought each one
// (OpenFault, SetStartFailed, OnApiError, observeVendorRetry).

// The causes this resolver words itself: the ones no recorded fault
// (health.FaultCell.Cause) and no ended turn (turnfault.Words.Plainly) states.
const (
	causeOffline         = "this machine cannot reach the network"
	causeReaderCutOff    = "one of the editor's two connections to the daemon is down"
	causeStateUnreported = "the agent process has not said what it is doing since the daemon restarted"
	causeObservation     = "the daemon missed some of what the session did"
	causeMergeConflicts  = "the merge's conflicts were not resolved"
	causeMergeTests      = "the merge's tests failed"
	causeMergeHook       = "one of the merge's hooks failed"
	causeMergeOther      = "the merge could not be carried out"
)

// blockCauses is why each standing vendor or account block stands.
var blockCauses = map[blockedKind]string{
	blockedAuth:        "the account is signed out · sign in again",
	blockedUsageLimit:  "the account has reached its usage limit",
	blockedVendorError: "the vendor is refusing requests",
	blockedBilling:     "the account could not be charged · check your billing",
	blockedQueryDied:   "Claude stopped and is being restarted",
}

// cause is a fault's cause, standing since AT.
func cause(text string, at time.Time) *frontendv1.FooterActivityCause {
	return &frontendv1.FooterActivityCause{At: stamp(at), Text: text}
}

// faultCause is a recorded fault's cause.
func faultCause(f *Fault) *frontendv1.FooterActivityCause {
	return cause(f.Cause, f.At)
}

// vendorCause is the vendor fault's cell standing on a cause.
func vendorCause(why *frontendv1.FooterActivityCause, retryAt *time.Time) *frontendv1.FooterStatusVendorFaultActivity {
	line := &frontendv1.FooterStatusVendorFaultCause{Cause: why}
	if retryAt != nil {
		line.RetryAt = stamp(*retryAt)
	}
	return &frontendv1.FooterStatusVendorFaultActivity{Line: &frontendv1.FooterStatusVendorFaultActivity_Cause{Cause: line}}
}

// blockedActivity is the cell under a standing vendor or account block. A
// refusal the last turn ended on words itself (overloaded, malformed); every
// other block has its kind's cause. The wait the vendor asked for, or
// agent-repl's own scheduled retry, is counted down when one is known.
func (s *wsState) blockedActivity() *frontendv1.FooterStatusVendorFaultActivity {
	why := blockCauses[s.blocked.kind]
	var retryAt *time.Time
	if s.vendorTurnFault() {
		retryAt = s.turnFault.retryAt
		if s.blocked.kind == blockedVendorError {
			why = s.turnFault.words.Plainly()
		}
	}
	if s.vendorRetry != nil {
		retryAt = s.vendorRetry.nextAt
	}
	return vendorCause(cause(why, s.blocked.at), retryAt)
}

// retryingActivity is the cell under `api_retrying`: the retry agent-repl
// scheduled for the failed turn, else the vendor's own of the running turn's
// call.
func (s *wsState) retryingActivity() *frontendv1.FooterStatusVendorFaultActivity {
	retry := s.vendorRetry
	if retry == nil {
		retry = s.retrying
	}
	return &frontendv1.FooterStatusVendorFaultActivity{Line: &frontendv1.FooterStatusVendorFaultActivity_Retrying{Retrying: retry.line()}}
}

// networkFaultActivity resolves the cell under a network fault. What the shim
// observed is the fault's record's.
//
// A FAILED TURN WHOSE RETRY WAITS FOR THE NETWORK is accounted for on this
// line (owner ruling, 2026-11-15): the feed draws no failure for a turn
// agent-repl retries, and the network fault outranks the retrying step, so the
// line goes on to say the retry is pending.
func (r *resolver) networkFaultActivity(s *wsState, fault *Fault) *frontendv1.FooterStatusNetworkFaultActivity {
	activity := &frontendv1.FooterStatusNetworkFaultActivity{Cause: cause(causeOffline, fault.At)}
	if retry := s.vendorRetry; retry != nil && retry.awaitingNetwork {
		// retry.attempt counts the failed turn as the first attempt (attemptOfRetry).
		activity.Retry = &frontendv1.FooterStatusActivityNetworkOfflineRetry{Attempt: uint32(retry.attempt - 1)}
	}
	return activity
}

// agentReplCause resolves the cause of an agent-repl fault drawn at SUBSTATUS:
// the bring-up failure; then the strongest recorded fault of the session's
// own, the step's own first; then the link's own state, standing since it took
// it. An impaired daemon and a turn that died state their own causes
// (daemonImpaired, agentReplFault).
func (r *resolver) agentReplCause(s *wsState, substatus string, log dlog.Logger) *frontendv1.FooterActivityCause {
	if s.startFailed != nil {
		if !s.startFailed.announced {
			s.startFailed.announced = true
			log.Info("daemon.footer.start_failed_activity",
				"the footer states a bring-up failure in plain words; the failure's own account is this record's detail",
				dlog.Context{
					"workspace_dir": s.dir,
					"detail":        s.startFailed.detail,
				})
		}
		return cause(health.SubStatusCause(health.FaultSubStatusStartFailed), s.startFailed.at)
	}
	own := func(f *Fault) bool {
		return f.Status == string(health.FaultStatusAgentReplFault) && f.SubStatus != health.FaultSubStatusDaemonImpaired
	}
	if fault := r.strongestFault(s, func(f *Fault) bool { return own(f) && f.SubStatus == substatus }); fault != nil {
		return faultCause(fault)
	}
	if fault := r.strongestFault(s, own); fault != nil {
		return faultCause(fault)
	}
	return cause(health.SubStatusCause(substatus), s.linkAt)
}
