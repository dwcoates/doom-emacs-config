package footer

import (
	"time"

	"agentrepl/logging/logsite"

	"agent-repld/internal/ids"
)

// THE VENDOR-WAIT GRACE.
//
// A wait on the vendor draws blue only once it has lasted the grace
// (render-colors.json#vendor_wait_grace, owner ruling 2026-12-01): right after
// a prompt is sent, and after each tool call within a turn, the strip and the
// roster stay the working color, and turn blue only if the vendor has not
// answered by then. The wait's start is one of three edges, each calling
// beginVendorWait: the turn opening, the shim stating a request unanswered,
// and an ask's answer going back to the vendor. The step then carries
// within_grace while the clock is younger than the grace, and the one timer
// below republishes the strip when the grace passes, so no client times
// anything.

// beginVendorWait starts the grace clock for a wait that begins now, replacing
// the one a previous wait of the turn started.
func (r *resolver) beginVendorWait(ws ids.WorkspaceID, s *wsState) {
	r.endVendorWait(s)
	s.waitSince = r.opts.clock.Now()
	s.waitGrace = r.opts.clock.AfterFunc(r.opts.vendorWaitGrace, func() { r.vendorWaitGraceElapsed(ws) })
}

// endVendorWait stops the grace clock: the turn is over.
func (r *resolver) endVendorWait(s *wsState) {
	if s.waitGrace != nil {
		s.waitGrace.Stop()
		s.waitGrace = nil
	}
	s.waitSince = time.Time{}
}

// vendorWaitGraceElapsed republishes the strip once a wait has outlived the
// grace, so the step it carries draws its own blue. The mutation changes no
// fact: the state the strip reads from is the clock.
func (r *resolver) vendorWaitGraceElapsed(ws ids.WorkspaceID) {
	r.mutate(ws, "daemon.footer.vendor_wait_grace",
		logsite.Msg("the vendor-wait grace passed; the footer republished its working step"),
		nil, func(*wsState) {})
}

// withinGrace reports whether the wait the strip draws is younger than the
// grace. A wait whose start was never marked (a paid cold-gate resume) has no
// grace to stand in.
func (r *resolver) withinGrace(s *wsState) bool {
	return !s.waitSince.IsZero() && r.opts.clock.Now().Before(s.waitSince.Add(r.opts.vendorWaitGrace))
}
