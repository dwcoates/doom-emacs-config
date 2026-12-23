// Package wsrecord is the Resource Manager's own reading of the daemon's
// workspace and repository records (docs/protobuf-design/resource-manager.md).
//
// THE SERVICE NEVER READS THROUGH internal/wsm, whose closure carries the core
// protos (services/AGENTS.md, "An auxiliary service is isolated from the
// daemon"). It opens the daemon's database read-only, through a connection of
// its own, and reads the named columns of two tables: `workspaces` and
// `repositories`. It writes nothing, so a sweep never waits on the daemon's
// write lock and the daemon never waits on a sweep.
//
// The types spell again the few fields of wsm.Workspace and wsm.Repository the
// storage sweep and the worktree reaper judge by, decoded exactly as wsm
// decodes them: a stored value outside a closed set is a corrupt row and an
// error, never a default.
package wsrecord

import (
	"time"

	"zettel/daemon/internal/ids"
)

// Workspace is one workspace record, as the sweeps judge it.
type Workspace struct {
	ID ids.WorkspaceID
	// Repo is the repository the worktree belongs to.
	Repo ids.RepoID
	// Dir is the normalized worktree directory.
	Dir string
	// Name is the workspace's display name.
	Name string
	// Branch is the worktree's branch.
	Branch string
	// ParentBranch is the base the branch was cut from.
	ParentBranch string
	// Closed reports that the workspace is closed.
	Closed bool
	// CreatedAt is when the workspace was registered.
	CreatedAt time.Time
	// LastActivityAt is the workspace's most recent turn start or close, nil
	// before its first turn.
	LastActivityAt *time.Time
	// LastSelectedAt is when the workspace was last selected, nil when never.
	LastSelectedAt *time.Time
	// MergedAt is when the workspace's merge landed, nil when it never did.
	MergedAt *time.Time
	// Closure is a closed workspace's close record, nil for an open one or a
	// close made before the daemon recorded one.
	Closure *Closure
}

// Repository is one repository record.
type Repository struct {
	ID ids.RepoID
	// Dir is the repository's canonicalized main worktree.
	Dir string
	// Name is the repository's display name.
	Name string
	// DefaultBranch is the repository's default branch.
	DefaultBranch string
}

// CloseCause is who closed a workspace, as wsm.CloseCause stores it.
type CloseCause string

// The causes a close can have, the closed set wsm writes.
const (
	CloseByUser   CloseCause = "user"
	CloseByAgent  CloseCause = "agent"
	CloseByMerge  CloseCause = "merge"
	CloseByDaemon CloseCause = "daemon"
)

// valid reports whether a cause is one of the declared ones.
func (c CloseCause) valid() bool {
	switch c {
	case CloseByUser, CloseByAgent, CloseByMerge, CloseByDaemon:
		return true
	}
	return false
}

// Closure is a closed workspace's close record.
type Closure struct {
	// At is when the workspace was closed.
	At time.Time
	// By is who closed it.
	By CloseCause
}

// Stamp is one instant a workspace record says somebody was there, and which
// field said it.
type Stamp struct {
	At     time.Time
	Signal string
}

// Stamps is every instant the record says somebody was there: its creation,
// and its last activity, last selection, merge and close where set. The close
// counts: closing a workspace is the last thing somebody did with it. It is the
// one reading of a record's activity, shared by every sweep that judges
// idleness (the landed-worktree reaper, the storage sweep).
func (ws Workspace) Stamps() []Stamp {
	stamps := []Stamp{{At: ws.CreatedAt, Signal: "workspace_created"}}
	for _, stamp := range []struct {
		at     *time.Time
		signal string
	}{
		{ws.LastActivityAt, "workspace_activity"},
		{ws.LastSelectedAt, "workspace_selected"},
		{ws.MergedAt, "workspace_merged"},
	} {
		if stamp.at != nil {
			stamps = append(stamps, Stamp{At: *stamp.at, Signal: stamp.signal})
		}
	}
	if ws.Closure != nil {
		stamps = append(stamps, Stamp{At: ws.Closure.At, Signal: "workspace_closed"})
	}
	return stamps
}

// LastTouched is the newest of the record's Stamps.
func (ws Workspace) LastTouched() Stamp {
	var newest Stamp
	for _, stamp := range ws.Stamps() {
		if stamp.At.After(newest.At) {
			newest = stamp
		}
	}
	return newest
}
