package bringup

import (
	"context"
	"fmt"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
)

// A SHIM COMES BACK AT A BOOT ONLY IF IT WAS UP WHEN THE LAST DAEMON STOPPED
// (owner ruling, 2026-10-28). Each session's record says so already: every
// stand-down this daemon makes on purpose writes its terminal (a keep-alive
// cycle's park, a hibernation, a kill), and a session nothing stood down has
// none. So a workspace whose session is on record with a conversation (a
// vendor session) and no terminal was up, and is brought up again; one parked
// just before the restart, one killed, and one that never started -- no
// record, or the spawn-facts record a create writes before any start -- stay
// as they are, until a prompt (or a
// keep-alive, or a cold gate's answer) brings each up. A boot no longer
// starts every shim it once served.

// A WORKSPACE IN REMOTE CONTROL IS ALWAYS UP (owner ruling, 2026-11-27):
// claude.ai reaches it only through a live shim, so it has no parked form to be
// left in, and a boot or a deploy starts the shim of every one that has a
// conversation, whatever its session record's terminal says (a record an
// earlier build parked is retired by the start, workspace.retireTerminalRecord).

// SessionLister reads every session record in one read, every recorded cold
// gate, and a workspace's remote-control mode.
type SessionLister interface {
	Sessions(ctx context.Context) ([]wsm.Session, error)
	ColdGateWorkspaces(ctx context.Context) ([]wsm.WorkspaceID, error)
	RemoteControl(ctx context.Context, id wsm.WorkspaceID) (wsm.RemoteControl, error)
}

// WasUp is what the records say of one workspace's shim when the last daemon
// stopped: the facts OnlyWasUp splits by, kept so each decision can be
// recorded with them.
type WasUp struct {
	// ColdGate reports that the workspace stands at a recorded cold gate.
	ColdGate bool
	// Recorded reports that the workspace has a session record.
	Recorded bool
	// Conversation reports that its session record names a vendor session.
	Conversation bool
	// Live reports that a session record of it has a conversation and no
	// terminal: nothing stood its shim down on purpose. A workspace in remote
	// control is live whatever its terminal says.
	Live bool
	// RemoteControl reports that the workspace's remote control is on.
	RemoteControl bool
	// Terminal is the terminal its session record carries, nil when none
	// does: why its shim was stood down (a park, a kill) when one was.
	Terminal *wsm.SessionTerminal
}

// Up reports that the records say the workspace's shim was up when the last
// daemon stopped: its session is live, or it stands at a recorded cold gate.
func (w WasUp) Up() bool { return w.ColdGate || w.Live }

// StartsShim reports that a start of the workspace runs a shim: its session
// is live and no recorded cold gate stands. A start of a workspace at its
// recorded gate raises the gate from the record and runs nothing
// (workspace.Fleet.Start), so nothing is starting behind it.
func (w WasUp) StartsShim() bool { return w.Live && !w.ColdGate }

// RaiseMarkers raises the bring-up marker (sidebar.Resolver.SetBringingUp)
// through RAISE for each of UP whose start runs a shim by FACTS
// (WasUp.StartsShim), and for no other.
//
// THE MARKER SAYS A SHIM IS COMING UP, and every surface reads it so: the
// roster draws the row `init`, a starting workspace counts as working, so it
// stays visible through a fold and its page is loaded. Raised for a workspace
// whose start only raised its recorded cold gate, it loaded the page of every
// gated workspace a successor took over and showed the folded ones, until the
// gate's raise lowered it: 19 pages loaded after the 2026-11-25 12:32 deploy,
// and pages booted for workspaces the daemon then stopped serving. Every
// caller that raises the marker ahead of a bring-up raises it here. Run lowers
// each marker whether or not it was raised, which states nothing false.
func RaiseMarkers(raise func(ws wsm.WorkspaceID, underWay bool), up []wsm.Workspace, facts map[wsm.WorkspaceID]WasUp) {
	for _, ws := range up {
		if facts[ws.ID].StartsShim() {
			raise(ws.ID, true)
		}
	}
}

// Context states the facts for a record.
func (w WasUp) Context() dlog.Context {
	ctx := dlog.Context{
		"was_up":         w.Up(),
		"cold_gate":      w.ColdGate,
		"recorded":       w.Recorded,
		"conversation":   w.Conversation,
		"live":           w.Live,
		"remote_control": w.RemoteControl,
	}
	if w.Terminal != nil {
		ctx["terminal"] = w.Terminal.Kind
		ctx["terminal_detail"] = w.Terminal.Detail
		ctx["terminal_at"] = w.Terminal.At.Format(time.RFC3339Nano)
	}
	return ctx
}

// WasUpFacts answers, for each of pending, what the session records and the
// recorded cold gates say of its shim when the last daemon stopped. A read
// that fails answers nothing.
func WasUpFacts(ctx context.Context, sessions SessionLister, pending []wsm.Workspace) (map[wsm.WorkspaceID]WasUp, error) {
	out := make(map[wsm.WorkspaceID]WasUp, len(pending))
	if len(pending) == 0 {
		return out, nil
	}
	all, err := sessions.Sessions(ctx)
	if err != nil {
		return nil, fmt.Errorf("bringup: read the sessions to tell which shims were up: %w", err)
	}
	gated, err := sessions.ColdGateWorkspaces(ctx)
	if err != nil {
		return nil, fmt.Errorf("bringup: read the recorded cold gates to tell which workspaces stand at one: %w", err)
	}
	for _, ws := range pending {
		out[ws.ID] = WasUp{}
	}
	for _, id := range gated {
		if f, ok := out[id]; ok {
			f.ColdGate = true
			out[id] = f
		}
	}
	for _, s := range all {
		f, ok := out[s.Workspace]
		if !ok {
			continue
		}
		f.Recorded = true
		f.Conversation = s.VendorSessionID != ""
		f.Terminal = s.Terminal
		f.Live = f.Live || s.Terminal == nil && s.VendorSessionID != ""
		out[s.Workspace] = f
	}
	for _, ws := range pending {
		remote, err := sessions.RemoteControl(ctx, ws.ID)
		if err != nil {
			return nil, fmt.Errorf("bringup: read the remote-control mode of %s to tell whether its shim was up: %w", ws.ID, err)
		}
		f := out[ws.ID]
		f.RemoteControl = remote.On
		f.Live = f.Live || remote.On && f.Conversation
		out[ws.ID] = f
	}
	return out, nil
}

// OnlyWasUp splits pending into the workspaces whose shim was up when the last
// daemon stopped and the ones left as they are (parked, killed, never
// started), each in pending's order. A workspace standing at a recorded cold
// gate is up too: it runs no shim, and its start only raises the gate from the
// record, so the gate shows the moment the daemon serves and not at the next
// prompt. A session read that fails splits nothing:
// waking a parked shim or leaving a live one down are both wrong, so the
// caller states the failure.
//
// It answers the facts it split by too, for the bring-up markers
// (RaiseMarkers).
func OnlyWasUp(ctx context.Context, sessions SessionLister, pending []wsm.Workspace) (up, left []wsm.Workspace, facts map[wsm.WorkspaceID]WasUp, err error) {
	if len(pending) == 0 {
		return nil, nil, nil, nil
	}
	facts, err = WasUpFacts(ctx, sessions, pending)
	if err != nil {
		return nil, nil, nil, err
	}
	for _, ws := range pending {
		if facts[ws.ID].Up() {
			up = append(up, ws)
			continue
		}
		left = append(left, ws)
	}
	return up, left, facts, nil
}
