package main

import (
	"context"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/wsm"
	"zettel/logging/logsite"
)

// statusChangeWriter is the one write the roster's status change sink makes.
type statusChangeWriter interface {
	SetStatusChangedAt(ctx context.Context, id wsm.WorkspaceID, at time.Time) error
}

// rosterStatusChanges is the roster's status change sink: it keeps the instant
// each workspace's status arm last moved durable, so a daemon that did not see
// the change -- a successor after a handover, a restart -- still ranks the row
// by it (frontend.v1.RosterRowLastUpdated). A write that fails is recorded at
// ERROR; the roster already ranks by the live instant, and only the next
// daemon's ranking misses it.
func rosterStatusChanges(db statusChangeWriter, log dlog.Logger) sidebar.StatusChangeSink {
	return rosterWrite(log, "daemon.cmd.roster_status_changes", logsite.Msg("could not keep the workspace's status change instant durable"),
		db.SetStatusChangedAt,
		func(at time.Time) dlog.Context { return dlog.Context{"status_changed_at": at} })
}
