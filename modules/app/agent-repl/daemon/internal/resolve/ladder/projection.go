package ladder

import (
	frontendv1 "agentrepl/proto/frontend/v1"
)

// THE TWO PROJECTIONS, side by side, so the correspondence between the
// surfaces' arms is read in one place. Every arm either surface can emit maps
// onto exactly one claim; an arm with no row here is one this package has not
// placed on the ladder, which each resolver reports loudly.

// rosterArmClaims places every RosterRow.status arm, by its proto name.
var rosterArmClaims = map[string]Claim{
	"merge_queued":      Merging,
	"merging":           Merging,
	"init":              Starting,
	"severed":           AgentReplFault,
	"dead":              AgentReplFault,
	"start_failed":      AgentReplFault,
	"turn_died":         AgentReplFault,
	"daemon_impaired":   DaemonImpaired,
	"network_fault":     NetworkFault,
	"finishing":         Finishing,
	"degraded":          Degraded,
	"merge_failed":      MergeFailed,
	"merged":            Merged,
	"vendor_fault":      VendorFault,
	"vendor_blocked":    VendorFault,
	"api_retrying":      VendorFault,
	"permission":        Waiting,
	"question":          Waiting,
	"waiting":           Waiting,
	"cold_gate":         Waiting,
	"submitting":        Thinking,
	"thinking":          Thinking,
	"vendor_silent":     Thinking,
	"awaiting_response": Thinking,
	"clearing":          Thinking,
	"compacting":        Thinking,
	"done":              Idle,
	"interrupted":       Idle,
	"turn_failed":       Idle,
	"idle_async":        Idle,
	"ready":             Idle,
	"none":              Idle,
	"inactive":          Inactive,
}

// RosterArmClaim names the claim a roster status arm makes, and false for an
// arm this package has not placed.
func RosterArmClaim(arm string) (Claim, bool) {
	claim, ok := rosterArmClaims[arm]
	return claim, ok
}

// RosterArms is every roster arm this package places, for the tests that hold
// the placement against the proto's own oneof.
func RosterArms() []string {
	out := make([]string, 0, len(rosterArmClaims))
	for arm := range rosterArmClaims {
		out = append(out, arm)
	}
	return out
}

// FooterClaim names the claim a footer status makes, and false for an unset
// status.
//
// TWO ARMS SPLIT ON THEIR STEP. `waiting · wakeup` is the fallback the footer
// admits only where it would otherwise read idle — a self-scheduled wakeup is
// the foreground being free — so it projects onto the idle rung, where every
// other waiting step waits on the user. `agent_repl_fault · daemon_impaired`
// is the daemon itself impaired, which stands on its own rung just above idle
// (owner ruling, 2026-11-13), where every other agent-repl fault step is the
// session's own.
func FooterClaim(status *frontendv1.FooterStatus) (Claim, bool) {
	switch arm := status.GetStatus().(type) {
	case *frontendv1.FooterStatus_Merging:
		return Merging, true
	case *frontendv1.FooterStatus_AgentReplFault:
		if arm.AgentReplFault.GetDaemonImpaired() != nil {
			return DaemonImpaired, true
		}
		return AgentReplFault, true
	case *frontendv1.FooterStatus_Starting:
		return Starting, true
	case *frontendv1.FooterStatus_NetworkFault:
		return NetworkFault, true
	case *frontendv1.FooterStatus_Finishing:
		return Finishing, true
	case *frontendv1.FooterStatus_MergeFailed:
		return MergeFailed, true
	case *frontendv1.FooterStatus_Merged:
		return Merged, true
	case *frontendv1.FooterStatus_VendorFault:
		return VendorFault, true
	case *frontendv1.FooterStatus_Degraded:
		return Degraded, true
	case *frontendv1.FooterStatus_Waiting:
		if arm.Waiting.GetWakeup() != nil {
			return Idle, true
		}
		return Waiting, true
	case *frontendv1.FooterStatus_Permission, *frontendv1.FooterStatus_Question:
		return Waiting, true
	case *frontendv1.FooterStatus_Working, *frontendv1.FooterStatus_Loading, *frontendv1.FooterStatus_Updating:
		return Thinking, true
	case *frontendv1.FooterStatus_Interrupted, *frontendv1.FooterStatus_Background,
		*frontendv1.FooterStatus_Idle, *frontendv1.FooterStatus_TurnFailed:
		return Idle, true
	default:
		return "", false
	}
}

// WithinGrace reports a footer status standing on a wait on the vendor still
// younger than the vendor-wait grace (render-colors.json#vendor_wait_grace):
// its `working · submitting` or `working · waiting · awaiting_response` step
// carries within_grace. The footer decides it with the daemon's one clock, and
// the roster draws such a wait `thinking` (sidebar.drawnArm), so the strip,
// the row and every status mark built from the row's arm never disagree about
// which red or blue to draw.
func WithinGrace(status *frontendv1.FooterStatus) bool {
	working := status.GetWorking()
	return working.GetSubmitting().GetWithinGrace() ||
		working.GetWaiting().GetAwaitingResponse().GetWithinGrace()
}

// VendorWaitBlue reports a working step standing on a wait on the vendor that
// has outlived the vendor-wait grace: the one fact that turns the workspace's
// name and status indicator blue AND starts the footer's "no API response"
// line (owner ruling, 2026-12-01). The footer resolves its activity cell from
// this predicate, the strip paints blue from the same step's within_grace, and
// the roster's arm leaves `thinking` from the same flag (sidebar.drawnArm), so
// the three can only appear together. A `submitting` or
// `awaiting_response` step is blue once its within_grace has cleared, and a
// silent vendor is always blue, its threshold exceeding the grace.
func VendorWaitBlue(working *frontendv1.FooterStatusWorking) bool {
	switch {
	case working.GetSubmitting() != nil:
		return !working.GetSubmitting().GetWithinGrace()
	case working.GetWaiting().GetAwaitingResponse() != nil:
		return !working.GetWaiting().GetAwaitingResponse().GetWithinGrace()
	default:
		return working.GetWaiting().GetSilent() != nil
	}
}
