package footer

import (
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/health"
	"zettel/daemon/internal/ids"
	"zettel/logging/logsite"
)

// THE FOOTER'S FAULT CELL. The owner's ruling of 2026-09-13 is that every
// daemon fault kind reaches the footer. The health package decides WHICH cell
// each kind claims and hands the verdict here; this file is the accumulation
// and the precedence, and nothing in it derives a mapping of its own.

// OpenFault takes one fault the daemon opened. A daemon-scoped fault (an
// empty workspace) reaches every workspace's strip.
//
// THE TWO FAULT FAMILIES DIFFER. An ESCALATING fault (one that claims a fault
// domain's status) decides the status and states its cause until it is
// retracted. A NON-ESCALATING fault (no status claimed) blocks neither the
// turn nor the user, so the strip draws nothing for it (owner ruling,
// 2026-12-22): it is recorded here, and its standing record is the fault
// store's and the topbar's.
func (r *resolver) OpenFault(ws ids.WorkspaceID, fault Fault) {
	ctx := dlog.Context{
		"fault": fault.ID, "kind": fault.Kind,
		"cause": fault.Cause, "detail": fault.Detail,
		"status": fault.Status, "substatus": fault.SubStatus,
		"escalating": fault.Status != "",
	}
	if fault.Status == "" {
		r.recordFault(ws, fault)
		return
	}
	if ws == "" {
		r.mutateAll("daemon.footer.open_fault",
			logsite.Msg("the footer took a daemon-scoped fault onto every strip"), ctx,
			func(*wsState) {}, func() { r.daemonFaults = appendFault(r.daemonFaults, fault) })
		return
	}
	r.mutate(ws, "daemon.footer.open_fault", logsite.Msg("the footer took a standing fault"), ctx,
		func(s *wsState) { s.faults = appendFault(s.faults, fault) })
}

// recordFault records a non-escalating fault: on its own workspace, or on the
// daemon's log for a daemon-scoped one.
func (r *resolver) recordFault(ws ids.WorkspaceID, fault Fault) {
	if ws == "" {
		r.log.Global().Info("daemon.footer.open_fault",
			"a non-escalating daemon-scoped fault opened; no strip draws a line for it",
			dlog.Context{"fault": fault.ID, "kind": fault.Kind, "detail": fault.Detail})
		return
	}
	r.mu.Lock()
	defer r.mu.Unlock()
	r.noteEvent(ws, r.stateLocked(ws), eventFault, "", fault.Kind+": "+fault.Detail)
}

// CloseFault retracts a standing fault by its record id.
func (r *resolver) CloseFault(ws ids.WorkspaceID, id string) {
	ctx := dlog.Context{"fault": id}
	if ws == "" {
		r.mutateAll("daemon.footer.close_fault",
			logsite.Msg("the footer retracted a daemon-scoped fault from every strip"), ctx,
			func(*wsState) {}, func() { r.daemonFaults = removeFault(r.daemonFaults, id) })
		return
	}
	r.mutate(ws, "daemon.footer.close_fault", logsite.Msg("the footer retracted a standing fault"), ctx,
		func(s *wsState) { s.faults = removeFault(s.faults, id) })
}

// appendFault adds a fault, replacing an entry with the same id so a re-opened
// record refreshes its line rather than standing twice.
func appendFault(faults []Fault, fault Fault) []Fault {
	for i := range faults {
		if faults[i].ID == fault.ID {
			faults[i] = fault
			return faults
		}
	}
	return append(faults, fault)
}

// removeFault drops the fault with this id, keeping the order of the rest.
func removeFault(faults []Fault, id string) []Fault {
	for i := range faults {
		if faults[i].ID == id {
			return append(faults[:i:i], faults[i+1:]...)
		}
	}
	return faults
}

// faultRank orders the standing faults of ONE DOMAIN by how strong a claim
// they make on the strip. A workspace with several open faults in a domain
// draws ONE line, and it is the one that says the most about why the session
// cannot be used: a session that never came up outranks one that died, which
// outranks a severed link, which outranks a daemon that cannot serve it. The
// domains themselves are ranked by the ladder, never here.
func faultRank(f Fault) int {
	switch f.SubStatus {
	case health.FaultSubStatusStartFailed:
		return 4
	case health.FaultSubStatusDead:
		return 3
	case health.FaultSubStatusSevered:
		return 2
	default:
		return 1
	}
}

// standingFault is the ONE fault of the DOMAIN status the strip draws for this
// workspace: the strongest of its own and the daemon-scoped ones that claim
// that status, and among equals the one that was opened last, because the
// newest evidence is the live one. Nil when none stands.
func (r *resolver) standingFault(s *wsState, status health.FaultStatus) *Fault {
	return r.strongestFault(s, func(f *Fault) bool { return f.Status == string(status) })
}

// strongestFault is the strongest of this workspace's own and the
// daemon-scoped faults that KEEP admits, ranked by faultRank and among equals
// the one opened last. Nil when none is admitted.
func (r *resolver) strongestFault(s *wsState, keep func(*Fault) bool) *Fault {
	var best *Fault
	consider := func(faults []Fault) {
		for i := range faults {
			f := &faults[i]
			if !keep(f) {
				continue
			}
			if best == nil || faultRank(*f) > faultRank(*best) ||
				(faultRank(*f) == faultRank(*best) && f.At.After(best.At)) {
				best = f
			}
		}
	}
	consider(s.faults)
	consider(r.daemonFaults)
	return best
}
