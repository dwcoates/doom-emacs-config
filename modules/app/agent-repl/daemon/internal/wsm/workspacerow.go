package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
)

// rowQuerier is what a single-row read runs on: a transaction or the handle.
type rowQuerier interface {
	QueryRowContext(ctx context.Context, query string, args ...any) *sql.Row
}

// scanWorkspaceRow is the one read of named columns of workspace id, scanned
// into dest. An unknown id is ErrNotFound, never a bare sql.ErrNoRows, so
// every caller refuses a missing workspace the same way.
func scanWorkspaceRow(ctx context.Context, q rowQuerier, id WorkspaceID, columns string, dest ...any) error {
	err := q.QueryRowContext(ctx, `SELECT `+columns+` FROM workspaces WHERE id = ?`, id).Scan(dest...)
	if errors.Is(err, sql.ErrNoRows) {
		return fmt.Errorf("wsm: workspace %s: %w", id, ErrNotFound)
	}
	return err
}

// requireOpenWorkspaceRow is requireWorkspaceRow for a write that occupies
// the workspace: an unknown id is ErrNotFound, and a finished one is
// ErrFinished, because a finished workspace never serves again and nothing
// may take it.
func requireOpenWorkspaceRow(ctx context.Context, q rowQuerier, id WorkspaceID) error {
	var closed bool
	if err := scanWorkspaceRow(ctx, q, id, "closed", &closed); err != nil {
		return err
	}
	if closed {
		return fmt.Errorf("wsm: workspace %s: %w", id, ErrFinished)
	}
	return nil
}
