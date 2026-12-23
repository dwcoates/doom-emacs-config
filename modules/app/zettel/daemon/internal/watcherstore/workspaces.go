package watcherstore

import (
	"context"
	"database/sql"
	"errors"
	"fmt"

	"zettel/daemon/internal/dlog"
)

// WorkspaceRecord is what the Watcher reads of a workspace in the daemon's
// registry: how its posts name it, and whether it is open at which life.
type WorkspaceRecord struct {
	ID     WorkspaceID
	Name   string
	Life   Life
	Closed bool
}

// Workspace reads ID from the daemon's registry. One it does not hold is
// ErrNotFound.
func (s *Store) Workspace(ctx context.Context, id WorkspaceID) (WorkspaceRecord, error) {
	var out WorkspaceRecord
	err := s.read(ctx, "watcher.store.workspace", dlog.Context{"workspace": string(id)}, func(ctx context.Context) error {
		var life int64
		err := s.db.QueryRowContext(ctx, `SELECT id, name, life, closed FROM daemon.workspaces WHERE id = ?`, id).Scan(&out.ID, &out.Name, &life, &out.Closed)
		if errors.Is(err, sql.ErrNoRows) {
			return fmt.Errorf("watcherstore: workspace %s: %w", id, ErrNotFound)
		}
		out.Life = Life(life)
		return err
	})
	return out, err
}

// RepositoryKnown reports whether the daemon's registry holds the repository
// ID.
func (s *Store) RepositoryKnown(ctx context.Context, id string) (bool, error) {
	var known bool
	err := s.read(ctx, "watcher.store.repository_known", dlog.Context{"repo_id": id}, func(ctx context.Context) error {
		return s.db.QueryRowContext(ctx, `SELECT EXISTS (SELECT 1 FROM daemon.repositories WHERE id = ?)`, id).Scan(&known)
	})
	return known, err
}
