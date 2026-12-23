package rollout

import (
	"context"
	"fmt"
	"time"

	"zettel/daemon/internal/deployprogress"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/health"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// THE ROLLOUT'S SHARE OF THE UPDATE LINE (owner request, 2026-09-27). The
// deploy states every phase up to the handover; the rollout owns the two
// endings the deploy cannot see:
//
//   - the SUCCESSOR says `updated`, because the outgoing daemon's footer
//     streams end at the transfer. It learns that it came from a deploy from
//     the intent manifest (Manifest.Deploy), the only thing the outgoing
//     daemon leaves it.
//   - an incumbent whose handover or restart CANNOT FINISH takes the line
//     down: it keeps serving, and a line saying "handing over" for the rest
//     of its life would be a lie. What went wrong is already on the fault
//     line (an expired adoption window) or in the ERROR records.
//
// A successor that will not start is a FAULT, `successor_spawn_failed`, the
// daemon-scoped kind that exists for exactly that and that the footer draws
// as `blocked · daemon_impaired`. The next handover whose successor proves it
// is serving closes it.

// opProgress is the operation the rollout's update-line statements are
// recorded under.
const opProgress = "daemon.rollout.progress"

// recordDeployTakeover latches that the handover this successor joins was a
// deploy's, so it says `updated` once it has taken over, and when that deploy
// and its handover began, so it times them then.
func (c *controller) recordDeployTakeover(m Manifest) {
	if !m.Deploy {
		return
	}
	c.mu.Lock()
	before := c.deployTakeover
	c.deployTakeover = true
	c.deployStartedAt, c.handoverStartedAt = m.DeployStartedAt, m.WrittenAt
	c.deployQueued = m.DeployQueued
	c.unlock()
	if !before {
		c.log.Info(opProgress, "the handover being joined is a deploy's; this daemon says updated once it has taken over", nil)
		c.deps.HotReload.Resume(m.HotReload)
	}
}

// shimDeferred reports whether a staleness judgement left the shim for later:
// stale, not skipped, and registered behind its work rather than bounced now.
func shimDeferred(check StaleCheck) bool {
	return check.Stale && check.Skipped == "" && !check.Bounce.Now
}

// finishDeployStory says `updated` on every strip, with each workspace's
// deferred shim noted, when this daemon took over from a deploy. It says it
// ONCE per takeover.
func (c *controller) finishDeployStory(deferred map[ids.WorkspaceID][]deployprogress.Note, fields dlog.Context) {
	c.mu.Lock()
	deploy := c.deployTakeover
	deployStarted, handoverStarted, queued := c.deployStartedAt, c.handoverStartedAt, c.deployQueued
	c.deployTakeover = false
	c.deployStartedAt, c.handoverStartedAt = time.Time{}, time.Time{}
	c.deployQueued = 0
	c.unlock()
	if !deploy {
		c.log.Debug(opProgress, "this takeover was no deploy's; there is no deploy story to finish", fields)
		return
	}
	c.timeDeployTakeover(deployStarted, handoverStarted, queued, fields)
	c.deps.HotReload.TookOver()
	c.deps.HotReload.ShimsJudged()
	c.log.Info(opProgress, "took over from a deploy's handover; saying updated on every strip",
		dlog.Merge(fields, dlog.Context{"shims_when_idle": len(deferred)}))
	c.deps.Progress.SetDeployProgress(&deployprogress.Progress{Phase: deployprogress.Updated, Notes: deferred})
}

// clearDeployLine takes the deploy's line down from an incumbent whose
// rollout cannot finish.
func (c *controller) clearDeployLine(why string, fields dlog.Context) {
	c.log.Info(opProgress, "the rollout cannot finish; taking the deploy's line down", dlog.Merge(fields, dlog.Context{"why": why}))
	c.deps.Progress.SetDeployProgress(nil)
	c.deps.HotReload.HandoverFailed("the daemon's handover could not finish: " + why)
}

// openSuccessorFault records a successor that would not start (or never
// proved it was serving) as the daemon-scoped `successor_spawn_failed` fault,
// which the footer draws on every strip. It SUPERSEDES any standing one first,
// so a run of failed handovers stands as one fault, the latest. A fault that cannot be recorded is
// ERROR: the handover's own failure is still the caller's answer.
func (c *controller) openSuccessorFault(ctx context.Context, cause error, fields dlog.Context) {
	c.openSpawnFault(ctx, fmt.Sprintf("the deploy's successor daemon did not come up; this daemon keeps serving: %v", cause), cause, fields)
}

// openSpawnFault opens the `successor_spawn_failed` fault with DETAIL as its
// line, superseding any standing one: the one door a handover's failed
// successor and a failed spawn preflight (PreflightSpawn) both open it
// through.
func (c *controller) openSpawnFault(ctx context.Context, detail string, cause error, fields dlog.Context) {
	health.CloseOnEdge(context.WithoutCancel(ctx), c.deps.DB, c.log.With(fields), health.EdgeSuperseded,
		health.EdgeScope{DaemonOnly: true, Match: func(f wsm.Fault) bool { return f.Kind == health.KindSuccessorSpawnFailed }},
		c.deps.Clock.Now())
	_, err := c.deps.DB.OpenFault(context.WithoutCancel(ctx), wsm.Fault{
		Kind:     health.KindSuccessorSpawnFailed,
		Detail:   detail,
		Evidence: map[string]string{"detail": cause.Error()},
		OpenedAt: c.deps.Clock.Now(),
	})
	if err != nil {
		c.log.Error(opProgress, "could not record the successor that would not start as a fault", dlog.WithCause(fields, err))
		return
	}
	c.log.Info(opProgress, "recorded the successor that would not start as a fault", dlog.WithCause(fields, cause))
}

// closeSuccessorFaults fires the successor-serving recovery edge once a
// successor has proved it is serving: every daemon-scoped fault whose lifetime
// ends there (`successor_spawn_failed`, an unclaimed handover's
// `adoption_window_expired`) records a condition that is over. A read or a
// close that fails is ERROR and leaves the fault standing.
func (c *controller) closeSuccessorFaults(ctx context.Context, fields dlog.Context) {
	health.CloseOnEdge(context.WithoutCancel(ctx), c.deps.DB, c.log.With(fields), health.EdgeSuccessorServing,
		health.EdgeScope{DaemonOnly: true}, c.deps.Clock.Now())
}
