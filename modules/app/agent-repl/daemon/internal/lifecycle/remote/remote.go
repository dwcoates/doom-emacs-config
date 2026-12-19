// Package remote is the session lifecycle of a workspace whose remote control
// is on. claude.ai reaches such a workspace only through a live shim, so its
// shim is never stood down: THIS PACKAGE HAS NO PARK AND NO COLD GATE (owner
// ruling, 2026-11-27). Its type has no such methods, and the package imports
// none of the machinery that parks or gates, so a call to either does not
// compile (TestRemoteImportsNoParkOrGateMachinery pins the imports).
//
// What it owns instead: the keep-alive, sent inside the live session with no
// restore and no stand-down around it. A WORKSPACE IN REMOTE CONTROL PAYS THE
// COLD READ AND RESUMES, KEEPING ITS WHOLE CONVERSATION; it is never compacted
// automatically (owner ruling, 2026-12-19, reversing the compaction of
// 2026-11-27). A cache lapse leaves the live session alone: the vendor CLI
// runs the next claude.ai prompt the moment it arrives, and that prompt pays
// the read.
package remote

import (
	"context"
	"fmt"

	conversationv1 "agentrepl/proto/conversation/v1"
	shimv1 "agentrepl/proto/shim/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
)

// op is the operation every record of the remote lifecycle names.
const op = "daemon.lifecycle.remote"

// Session is what the remote lifecycle asks of the workspace's live session.
type Session interface {
	// KeepAlive sends one keep-alive on the live shim and answers the shim's
	// judgment of it. It starts and stands down nothing.
	KeepAlive(ctx context.Context, ws ids.WorkspaceID) (*shimv1.SendKeepaliveSuccess, error)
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

// LeaveLapsed records that the workspace's cache lapsed (COLD nil when a beat
// the shim judged lapsed asks it) and that the session is left exactly as it
// is: nothing is compacted, parked or replaced, and the next claude.ai prompt
// pays the cold read inside the live conversation.
func (l *Lifecycle) LeaveLapsed(cold *conversationv1.SessionCold) {
	l.log.Info(op, "the remote-control session's cache lapsed; the session is left as it is and the next remote prompt pays the cold read", dlog.Context{
		"operation": "leave_lapsed", "context_tokens": cold.GetContextTokens(),
	})
}
