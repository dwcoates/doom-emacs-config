package footer

import (
	"time"

	"google.golang.org/protobuf/encoding/prototext"
	"google.golang.org/protobuf/reflect/protoreflect"

	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/health"
	"agent-repld/internal/protoarm"
	"agent-repld/internal/resolve/ladder"
)

// THE ACTIVITY CELL is the strip's finest cell, and every status arm ALWAYS
// sets it. Every line belongs to exactly one TIER, defined by what ends it
// (owner rulings, 2026-09-28, 2026-09-30 and 2026-10-01; agent-repl AGENTS.md
// "Footer activity lines are salient, transient, or enduring"):
//
//	salient    ends when the system state it describes stops being true, never
//	           on a timer. Each status arm declares its own salient kinds.
//	transient  ends when a newer transient replaces it or its expiry passes
//	           (transient.go).
//	enduring   never ends (enduring.go).
//
// PRECEDENCE IS BY TIER, and this file applies it: a standing salient line
// outranks every other tier, so the cell carries EITHER the arm's salient line
// OR the unpinned tiers beneath it (`unpinned`): the transient over the
// enduring line. Within the salient tier the kind that explains the standing substatus ranks first, then an escalating
// fault, then a deploy's progress (`update`), then the rest — each arm below
// states its own order, which is footer.proto's.
//
// Every salient line ships the instant it began standing; the client ticks the
// relative age from it.

// stamp renders an activity's standing instant.
func stamp(t time.Time) *frontendv1.FooterStatusActivityAt {
	return &frontendv1.FooterStatusActivityAt{AtMs: epochMs(t)}
}

// salientFault is the standing ESCALATING fault that claims `status`, with the
// instant it began standing, or nil. A non-escalating fault is never salient:
// it was announced as a transient when it opened (faults.go).
func (r *resolver) salientFault(s *wsState, status health.FaultStatus) (*frontendv1.FooterStatusActivityFault, time.Time) {
	fault := r.standingFault(s, status)
	if fault == nil {
		return nil, time.Time{}
	}
	return &frontendv1.FooterStatusActivityFault{Kind: fault.Kind, Detail: fault.Detail}, fault.At
}

// idleActivity resolves the cell idle, turn_failed and degraded share: the
// dead-query line first, because it explains a `turn_failed` status; then the
// shared salient lines; then unpinned.
func (r *resolver) idleActivity(s *wsState) *frontendv1.FooterStatusIdleActivity {
	if s.queryDied != nil {
		return &frontendv1.FooterStatusIdleActivity{Tier: &frontendv1.FooterStatusIdleActivity_Salient{
			Salient: &frontendv1.FooterStatusIdleSalient{
				At: stamp(s.queryDied.at),
				Kind: &frontendv1.FooterStatusIdleSalient_QueryDied{
					QueryDied: &frontendv1.FooterStatusActivityQueryDied{Text: s.queryDied.text}},
			}}}
	}
	if line, ok := r.sharedSalient(s); ok {
		return &frontendv1.FooterStatusIdleActivity{Tier: &frontendv1.FooterStatusIdleActivity_Salient{
			Salient: fillShared(&frontendv1.FooterStatusIdleSalient{}, line)}}
	}
	return &frontendv1.FooterStatusIdleActivity{Tier: &frontendv1.FooterStatusIdleActivity_Unpinned{Unpinned: r.unpinned(s)}}
}

// workingActivity resolves the cell under STEP, the working status's step
// already resolved. THE STEP AND THE LINE THAT EXPLAINS IT ARE ONE DECISION:
// under `waiting` the cell is the vendor-silence line, always, so the step can
// never stand without it. Otherwise a compaction first, because it explains
// the `compacting` step; then the shared salient lines; then unpinned, which
// is most of a turn.
func (r *resolver) workingActivity(s *wsState, step *frontendv1.FooterStatusWorking) *frontendv1.FooterStatusWorkingActivity {
	if ladder.VendorWaitBlue(step) {
		return silenceActivity(s)
	}
	salient := func(at time.Time) *frontendv1.FooterStatusWorkingSalient {
		return &frontendv1.FooterStatusWorkingSalient{At: stamp(at)}
	}
	var line *frontendv1.FooterStatusWorkingSalient
	switch shared, ok := r.sharedSalient(s); {
	case s.compaction != nil:
		line = salient(s.compaction.at)
		line.Kind = &frontendv1.FooterStatusWorkingSalient_Compaction{
			Compaction: &frontendv1.FooterStatusActivityCompaction{Text: s.compaction.text, Parts: s.compaction.parts.wire()}}
	case ok:
		line = fillShared(&frontendv1.FooterStatusWorkingSalient{}, shared)
	default:
		return &frontendv1.FooterStatusWorkingActivity{Tier: &frontendv1.FooterStatusWorkingActivity_Unpinned{Unpinned: r.unpinned(s)}}
	}
	return &frontendv1.FooterStatusWorkingActivity{Tier: &frontendv1.FooterStatusWorkingActivity_Salient{Salient: line}}
}

// interruptedActivity resolves the cell while interrupted: a stopped turn has
// no line of its own, so only the shared salient lines can stand.
func (r *resolver) interruptedActivity(s *wsState) *frontendv1.FooterStatusInterruptedActivity {
	if line, ok := r.sharedSalient(s); ok {
		return &frontendv1.FooterStatusInterruptedActivity{Tier: &frontendv1.FooterStatusInterruptedActivity_Salient{
			Salient: fillShared(&frontendv1.FooterStatusInterruptedSalient{}, line)}}
	}
	return &frontendv1.FooterStatusInterruptedActivity{Tier: &frontendv1.FooterStatusInterruptedActivity_Unpinned{Unpinned: r.unpinned(s)}}
}

// mergingActivity resolves the cell merging, merge_failed and merged share:
// the merge step's own line first, because it explains the step; then the
// shared salient lines; then unpinned. The step's line is the orchestrator's,
// and it is cleared when its step ends.
func (r *resolver) mergingActivity(s *wsState) *frontendv1.FooterStatusMergingActivity {
	if s.merge.Line != nil {
		return &frontendv1.FooterStatusMergingActivity{Tier: &frontendv1.FooterStatusMergingActivity_Salient{
			Salient: &frontendv1.FooterStatusMergingSalient{
				At:   stamp(s.merge.LineAt),
				Kind: &frontendv1.FooterStatusMergingSalient_MergeStep{MergeStep: s.merge.Line},
			}}}
	}
	if line, ok := r.sharedSalient(s); ok {
		return &frontendv1.FooterStatusMergingActivity{Tier: &frontendv1.FooterStatusMergingActivity_Salient{
			Salient: fillShared(&frontendv1.FooterStatusMergingSalient{}, line)}}
	}
	return &frontendv1.FooterStatusMergingActivity{Tier: &frontendv1.FooterStatusMergingActivity_Unpinned{Unpinned: r.unpinned(s)}}
}

// backgroundActivity resolves the cell while detached work runs: the detached
// work's landings are the feed's, so only the shared salient lines can stand.
func (r *resolver) backgroundActivity(s *wsState) *frontendv1.FooterStatusBackgroundActivity {
	if line, ok := r.sharedSalient(s); ok {
		return &frontendv1.FooterStatusBackgroundActivity{Tier: &frontendv1.FooterStatusBackgroundActivity_Salient{
			Salient: fillShared(&frontendv1.FooterStatusBackgroundSalient{}, line)}}
	}
	return &frontendv1.FooterStatusBackgroundActivity{Tier: &frontendv1.FooterStatusBackgroundActivity_Unpinned{Unpinned: r.unpinned(s)}}
}

// vendorFaultActivity resolves the cell under a vendor fault: the kind that
// explains the step first — why the vendor did not start under the three
// vendor-start steps, the auth prompt under `auth`, the retry line under
// `api_retrying` — then the shared salient lines; then unpinned, where the
// enduring usage figures explain a usage-limit block.
func (r *resolver) vendorFaultActivity(s *wsState) *frontendv1.FooterStatusVendorFaultActivity {
	salient := func(at time.Time) *frontendv1.FooterStatusVendorFaultSalient {
		return &frontendv1.FooterStatusVendorFaultSalient{At: stamp(at)}
	}
	start := r.standingFault(s, health.FaultStatusVendorFault)
	shared, sharedOK := r.sharedSalient(s)
	var line *frontendv1.FooterStatusVendorFaultSalient
	switch {
	case start != nil:
		// WHY THE VENDOR IS NOT UP: the sentence the health package composed
		// out of the standing vendor fault's evidence, drawn verbatim.
		line = salient(start.At)
		line.Kind = &frontendv1.FooterStatusVendorFaultSalient_VendorStart{
			VendorStart: &frontendv1.FooterStatusActivityVendorStart{Text: start.Detail}}
	case s.blocked != nil && s.blocked.kind == blockedAuth && s.authLine != nil:
		line = salient(s.authLine.at)
		line.Kind = &frontendv1.FooterStatusVendorFaultSalient_Authenticating{
			Authenticating: &frontendv1.FooterStatusActivityAuthenticating{Line: s.authLine.text}}
	case s.vendorRetry != nil:
		// AGENT-REPL WILL RETRY THE FAILED TURN: the countdown to its next
		// try stands in place of the failure's own sentence.
		line = salient(s.vendorRetry.at)
		line.Kind = &frontendv1.FooterStatusVendorFaultSalient_Retrying{Retrying: s.vendorRetry.line()}
	case s.vendorTurnFault():
		// HOW THE VENDOR ENDED THE LAST TURN: the per-cause sentence, with
		// the vendor's wait counted down when it stated one.
		line = salient(s.turnFault.at)
		line.Kind = &frontendv1.FooterStatusVendorFaultSalient_TurnEnded{TurnEnded: s.turnEndedLine()}
	case s.blocked == nil && s.retryBlocks():
		// The `api_retrying` substatus always draws its retry line.
		line = salient(s.retrying.at)
		line.Kind = &frontendv1.FooterStatusVendorFaultSalient_Retrying{Retrying: s.retrying.line()}
	case sharedOK:
		line = fillShared(&frontendv1.FooterStatusVendorFaultSalient{}, shared)
	default:
		return &frontendv1.FooterStatusVendorFaultActivity{Tier: &frontendv1.FooterStatusVendorFaultActivity_Unpinned{Unpinned: r.unpinned(s)}}
	}
	return &frontendv1.FooterStatusVendorFaultActivity{Tier: &frontendv1.FooterStatusVendorFaultActivity_Salient{Salient: line}}
}

// networkFaultActivity resolves the cell under a network fault: the offline
// line the shim observed first, because it explains the step; it always
// stands while the fault does, so the shared lines never reach this cell.
//
// A FAILED TURN WHOSE RETRY WAITS FOR THE NETWORK is accounted for on this
// line (owner ruling, 2026-11-15): the feed draws no failure for a turn
// agent-repl retries, and the network fault's line outranks the retrying
// line, so the offline line goes on to say the retry is pending.
func (r *resolver) networkFaultActivity(s *wsState, fault *Fault) *frontendv1.FooterStatusNetworkFaultActivity {
	offline := &frontendv1.FooterStatusActivityNetworkOffline{Text: offlineLine(fault.Detail)}
	if retry := s.vendorRetry; retry != nil && retry.awaitingNetwork {
		// retry.attempt counts the failed turn as the first attempt (attemptOfRetry).
		offline.Retry = &frontendv1.FooterStatusActivityNetworkOfflineRetry{Attempt: uint32(retry.attempt - 1)}
	}
	return &frontendv1.FooterStatusNetworkFaultActivity{Tier: &frontendv1.FooterStatusNetworkFaultActivity_Salient{
		Salient: &frontendv1.FooterStatusNetworkFaultSalient{
			At:   stamp(fault.At),
			Kind: &frontendv1.FooterStatusNetworkFaultSalient_Offline{Offline: offline},
		}}}
}

// offlineLine is the network fault's line: the shim's own observation, or a
// plain statement when the shim said nothing more (the contract requires the
// line never be empty).
func offlineLine(detail string) string {
	if detail == "" {
		return "offline: this machine cannot reach the network"
	}
	return detail
}

// agentReplFaultActivity resolves the cell under an agent-repl fault: the
// bring-up failure first, because it explains the `start_failed` step; then
// an escalating agent-repl fault; then the shared salient lines; then
// unpinned (a step with no line of its own: starting, a severed link being
// retried with no fault yet).
func (r *resolver) agentReplFaultActivity(s *wsState, log dlog.Logger) *frontendv1.FooterStatusAgentReplFaultActivity {
	salient := func(at time.Time) *frontendv1.FooterStatusAgentReplFaultSalient {
		return &frontendv1.FooterStatusAgentReplFaultSalient{At: stamp(at)}
	}
	fault, faultAt := r.salientFault(s, health.FaultStatusAgentReplFault)
	shared, sharedOK := r.sharedSalient(s)
	var line *frontendv1.FooterStatusAgentReplFaultSalient
	switch {
	case s.startFailed != nil:
		if !s.startFailed.announced {
			s.startFailed.announced = true
			log.Info("daemon.footer.start_failed_activity",
				"the footer composed the bring-up failure's standing line",
				dlog.Context{
					"workspace_dir": s.dir,
					"detail":        s.startFailed.detail,
				})
		}
		line = salient(s.startFailed.at)
		line.Kind = &frontendv1.FooterStatusAgentReplFaultSalient_StartFailed{
			StartFailed: &frontendv1.FooterStatusActivityStartFailed{
				Detail: s.startFailed.detail,
			}}
	case fault != nil:
		line = salient(faultAt)
		line.Kind = &frontendv1.FooterStatusAgentReplFaultSalient_Fault{Fault: fault}
	case s.agentReplTurnFault():
		// HOW AGENT-REPL'S MACHINERY ENDED THE LAST TURN: the query died, or
		// the agent process did.
		line = salient(s.turnFault.at)
		line.Kind = &frontendv1.FooterStatusAgentReplFaultSalient_TurnEnded{TurnEnded: s.turnEndedLine()}
	case sharedOK:
		line = fillShared(&frontendv1.FooterStatusAgentReplFaultSalient{}, shared)
	default:
		return &frontendv1.FooterStatusAgentReplFaultActivity{Tier: &frontendv1.FooterStatusAgentReplFaultActivity_Unpinned{Unpinned: r.unpinned(s)}}
	}
	return &frontendv1.FooterStatusAgentReplFaultActivity{Tier: &frontendv1.FooterStatusAgentReplFaultActivity_Salient{Salient: line}}
}

// startingActivity resolves the cell while booting: a previous bring-up's
// failure first, because it explains why the session is being brought up
// again; then a standing agent-repl fault the dialing link outranks; then the
// shared salient lines; then unpinned.
func (r *resolver) startingActivity(s *wsState) *frontendv1.FooterStatusStartingActivity {
	salient := func(line *frontendv1.FooterStatusStartingSalient) *frontendv1.FooterStatusStartingActivity {
		return &frontendv1.FooterStatusStartingActivity{Tier: &frontendv1.FooterStatusStartingActivity_Salient{Salient: line}}
	}
	if s.startFailed != nil {
		return salient(&frontendv1.FooterStatusStartingSalient{
			At: stamp(s.startFailed.at),
			Kind: &frontendv1.FooterStatusStartingSalient_StartFailed{
				StartFailed: &frontendv1.FooterStatusActivityStartFailed{Detail: s.startFailed.detail}},
		})
	}
	if fault, at := r.salientFault(s, health.FaultStatusAgentReplFault); fault != nil {
		return salient(&frontendv1.FooterStatusStartingSalient{
			At:   stamp(at),
			Kind: &frontendv1.FooterStatusStartingSalient_Fault{Fault: fault},
		})
	}
	if line, ok := r.sharedSalient(s); ok {
		return salient(fillShared(&frontendv1.FooterStatusStartingSalient{}, line))
	}
	return &frontendv1.FooterStatusStartingActivity{Tier: &frontendv1.FooterStatusStartingActivity_Unpinned{Unpinned: r.unpinned(s)}}
}

// closingActivity resolves the cell while closing: the refusal first, because
// it explains the `closing · blocked` step; then the shared salient lines; then
// unpinned.
func (r *resolver) closingActivity(s *wsState) *frontendv1.FooterStatusFinishingActivity {
	if s.closing != nil {
		return &frontendv1.FooterStatusFinishingActivity{Tier: &frontendv1.FooterStatusFinishingActivity_Salient{
			Salient: &frontendv1.FooterStatusFinishingSalient{
				At: stamp(s.closingAt),
				Kind: &frontendv1.FooterStatusFinishingSalient_FinishBlocked{
					FinishBlocked: &frontendv1.FooterStatusActivityFinishBlocked{Text: s.closing.Detail}},
			}}}
	}
	if line, ok := r.sharedSalient(s); ok {
		return &frontendv1.FooterStatusFinishingActivity{Tier: &frontendv1.FooterStatusFinishingActivity_Salient{
			Salient: fillShared(&frontendv1.FooterStatusFinishingSalient{}, line)}}
	}
	return &frontendv1.FooterStatusFinishingActivity{Tier: &frontendv1.FooterStatusFinishingActivity_Unpinned{Unpinned: r.unpinned(s)}}
}

// loadingActivity resolves the cell while context is injected: the injected
// item is the `context_injected` transient the same injection raised, so only
// the shared salient lines can stand.
func (r *resolver) loadingActivity(s *wsState) *frontendv1.FooterStatusLoadingActivity {
	return sharedOrUnpinned(r, s, &frontendv1.FooterStatusLoadingActivity{}, &frontendv1.FooterStatusLoadingSalient{})
}

// updatingActivity resolves the cell while a final response is updating: the
// bubble being updated is the update's own line, so only the shared salient
// lines can stand.
func (r *resolver) updatingActivity(s *wsState) *frontendv1.FooterStatusUpdatingActivity {
	return sharedOrUnpinned(r, s, &frontendv1.FooterStatusUpdatingActivity{}, &frontendv1.FooterStatusUpdatingSalient{})
}

// waitingSalient is the one salient line a waiting status stands on. It is
// composed BY THE SAME DECISION that picks the waiting step (status.go
// waiting, wakeup), so the kind that explains the step always exists and ranks
// first: a waiting session is by construction parked on something, and the
// contract gives its cell no unpinned branch.
func waitingSalient(at time.Time, kind func(*frontendv1.FooterStatusWaitingSalient)) *frontendv1.FooterStatusWaitingActivity {
	salient := &frontendv1.FooterStatusWaitingSalient{At: stamp(at)}
	kind(salient)
	return &frontendv1.FooterStatusWaitingActivity{Salient: salient}
}

// activityLine is the published activity line as the log states it: the tier,
// the kind arm that stands and what it says. The zero value is no line.
type activityLine struct {
	tier string
	kind string
	text string
}

// name is the tier and kind for the record ("salient.update",
// "transient.tool_call", "enduring"), "none" when no line stands.
func (l activityLine) name() string {
	switch {
	case l.tier == "":
		return "none"
	case l.kind == "":
		return l.tier
	default:
		return l.tier + "." + l.kind
	}
}

// activityLineOf reads the one activity line a status carries, whichever status
// arm, tier and kind it is. It reads the contract's SHAPE — every status arm has
// an `activity` field; its line is a salient kind, a transient kind, or the
// enduring line — rather than enumerating the arms, so a kind added to the
// contract is recorded the day it is published.
//
// THE `at` AND `expiry` STAMPS ARE NOT PART OF THE LINE, and neither are the
// enduring line's figures: the line is what KIND of thing the reader sees and
// what it says, and a re-stamp or a moved percentage is not a change to it.
func activityLineOf(status *frontendv1.FooterStatus) activityLine {
	arm, ok := messageArm(status.ProtoReflect(), "status")
	if !ok {
		return activityLine{}
	}
	activityField := arm.Descriptor().Fields().ByName("activity")
	if activityField == nil || activityField.Kind() != protoreflect.MessageKind || !arm.Has(activityField) {
		return activityLine{}
	}
	activity := arm.Get(activityField).Message()
	// The waiting cell has no tier oneof: its salient line is its only field.
	if salientField := activity.Descriptor().Fields().ByName("salient"); salientField != nil && activity.Descriptor().Oneofs().ByName("tier") == nil {
		return kindLine("salient", activity.Get(salientField).Message())
	}
	tier, ok := protoarm.Set(activity, "tier")
	if !ok || tier.Kind() != protoreflect.MessageKind {
		return activityLine{}
	}
	cell := activity.Get(tier).Message()
	if tier.Name() == "salient" {
		return kindLine("salient", cell)
	}
	transientField := cell.Descriptor().Fields().ByName("transient")
	if cell.Has(transientField) {
		return kindLine("transient", cell.Get(transientField).Message())
	}
	return activityLine{tier: "enduring"}
}

// messageArm answers the message set in the named oneof, if any.
func messageArm(m protoreflect.Message, oneof string) (protoreflect.Message, bool) {
	o := m.Descriptor().Oneofs().ByName(protoreflect.Name(oneof))
	if o == nil {
		return nil, false
	}
	field := m.WhichOneof(o)
	if field == nil || field.Kind() != protoreflect.MessageKind {
		return nil, false
	}
	return m.Get(field).Message(), true
}

// kindLine reads a line message's `kind` oneof: its arm name, and its `text`
// field when it has one (otherwise the arm's whole content).
func kindLine(tier string, line protoreflect.Message) activityLine {
	kinds := line.Descriptor().Oneofs().ByName("kind")
	if kinds == nil {
		return activityLine{}
	}
	kindField := line.WhichOneof(kinds)
	if kindField == nil {
		return activityLine{}
	}
	out := activityLine{tier: tier, kind: string(kindField.Name())}
	if kindField.Kind() != protoreflect.MessageKind {
		out.text = line.Get(kindField).String()
		return out
	}
	kind := line.Get(kindField).Message()
	if text := kind.Descriptor().Fields().ByName("text"); text != nil && text.Kind() == protoreflect.StringKind {
		out.text = kind.Get(text).String()
		return out
	}
	out.text = prototext.MarshalOptions{}.Format(kind.Interface())
	return out
}
