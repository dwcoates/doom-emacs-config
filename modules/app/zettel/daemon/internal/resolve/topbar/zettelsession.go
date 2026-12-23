package topbar

import (
	"time"

	"zettel/logging/logsite"
	frontendv1 "zettel/proto/frontend/v1"

	"zettel/daemon/internal/dlog"
)

// SetZettelSession states Zettel's session on every strip, present and
// future: the connectivity indicator's dropdown draws it (owner ruling,
// 2026-10-06). It is a daemon-scoped fact like the persistent-wifi standing:
// the resolver holds the one session and every workspace's view carries it.
// internal/zettelsession calls it when a session begins and when a
// persisted one is carried across a daemon restart.
func (r *resolver) SetZettelSession(session *frontendv1.TopbarZettelSession) {
	r.eachStrip("daemon.topbar.zettel_session", logsite.Msg("the topbar took Zettel's session on every strip"),
		dlog.Context{"started_at": time.UnixMilli(session.GetStartedAtMs()).UTC().Format(time.RFC3339Nano)},
		func() { r.zettelSession = session },
		func(*wsState) {})
}
