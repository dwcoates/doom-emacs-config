// Package remote is the session lifecycle of a workspace whose remote control
// is on. claude.ai reaches such a workspace only through a live shim, so its
// shim is never stood down: THIS PACKAGE HAS NO PARK AND NO COLD GATE (owner
// ruling, 2026-11-27). Its type has no such methods, and the package imports
// none of the machinery that parks or gates, so a call to either does not
// compile (TestRemoteImportsNoParkOrGateMachinery pins the imports).
//
// What it owns instead: the keep-alive, sent inside the live session with no
// restore and no stand-down around it, and the automatic compaction by Haiku
// that takes the place of a cold gate when the cache lapses over a context
// above the cold threshold. The compaction runs when the gate would have been
// raised, never when a remote prompt arrives: the vendor CLI runs a claude.ai
// prompt the moment it arrives, before the daemon hears of it.
package remote

import (
	"context"
	"errors"
	"fmt"

	conversationv1 "agentrepl/proto/conversation/v1"
	shimv1 "agentrepl/proto/shim/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
)

// op is the operation every record of the remote lifecycle names.
const op = "daemon.lifecycle.remote"

// ErrBusy is a session's answer to CompactInSession that a turn or live
// detached work runs on it: a compaction never interrupts work, and the shim
// restates the cache's projection when the work ends.
var ErrBusy = errors.New("remote: the session is busy, so it is not compacted now")

// Session is what the remote lifecycle asks of the workspace's live session.
type Session interface {
	// KeepAlive sends one keep-alive on the live shim and answers the shim's
	// judgment of it. It starts and stands down nothing.
	KeepAlive(ctx context.Context, ws ids.WorkspaceID) (*shimv1.SendKeepaliveSuccess, error)
	// CompactInSession compacts the live session's conversation with the
	// default summarizer (Haiku, the whole context), leaving the workspace
	// with a live shim, and answers ErrBusy while work runs on the session.
	// COLD is the lapsed read the shim projected, nil when the compaction
	// answers a beat the shim judged lapsed.
	CompactInSession(ctx context.Context, ws ids.WorkspaceID, cold *conversationv1.SessionCold) error
}

// Lifecycle is the lifecycle of one workspace whose remote control is on.
type Lifecycle struct {
	ws      ids.WorkspaceID
	session Session
	log     dlog.Logger
}

// New mints the remote lifecycle of WS. Only the registry mints one outside a
// test, from the standing the store records.
func New(ws ids.WorkspaceID, session Session, log dlog.Logger) *Lifecycle {
	if ws == "" {
		panic("remote: a lifecycle names its workspace")
	}
	if session == nil {
		panic(fmt.Sprintf("remote: the lifecycle of %s is built without its session", ws))
	}
	return &Lifecycle{ws: ws, session: session, log: log.With(dlog.Context{"workspace": string(ws)})}
}

// Workspace answers the workspace this lifecycle belongs to.
func (l *Lifecycle) Workspace() ids.WorkspaceID { return l.ws }

// KeepAlive sends the workspace's keep-alive inside its live session, and
// answers the shim's judgment. It records nothing: the keeper classifies every
// failure of a beat (cachelapse.Keeper.sendBeat) and is the one that records
// it, for the ordinary lifecycle's beats and for this one's alike.
func (l *Lifecycle) KeepAlive(ctx context.Context) (*shimv1.SendKeepaliveSuccess, error) {
	return l.session.KeepAlive(ctx, l.ws)
}

// CompactAtLapse compacts the workspace's session (COLD nil when a beat the
// shim judged lapsed asks it), which a cold gate would
// have stood over, by Haiku and without asking. A failure is recorded here,
// the one ownership point, and answered.
func (l *Lifecycle) CompactAtLapse(ctx context.Context, cold *conversationv1.SessionCold) error {
	fields := dlog.Context{"operation": "compact_at_lapse", "context_tokens": cold.GetContextTokens()}
	err := l.session.CompactInSession(ctx, l.ws, cold)
	if errors.Is(err, ErrBusy) {
		l.log.Info(op, "work runs on the session, so its compaction at the cache lapse waits; the shim states the cache again when the work ends", fields)
		return nil
	}
	if err != nil {
		l.log.Error(op, "the automatic compaction at a cache lapse failed; the session keeps its lapsed context", dlog.WithCause(fields, err))
		return fmt.Errorf("compact remote-control workspace %q at its cache lapse: %w", l.ws, err)
	}
	l.log.Info(op, "compacted the session at its cache lapse, in place of a cold gate", fields)
	return nil
}
