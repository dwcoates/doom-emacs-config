package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"

	"zettel/daemon/internal/dlog"
)

// freshConversationsDDL is the layout-237 addition: the vendor conversation
// the shim announced as FRESH AND EMPTY, one row per workspace.
//
// A rotation (a typed /clear, the cold gate's clear, a rollback of the first
// prompt) mints a new vendor id that has written no transcript, and the
// session record names it as the resume handle. If the shim is replaced
// before the next prompt writes that transcript, the bring-up finds no
// transcript for the recorded id, and without this fact it cannot tell that
// from a conversation whose transcript vanished: it would restore the
// directory's newest transcript, which is the conversation the user just
// cleared. The row is keyed by the conversation it names, so a later
// rotation replaces it and a row left for an older id never matches.
// A recorded turn deletes it (PutTurn): the conversation then writes its
// transcript, and a transcript missing after that is a loss, never a fresh
// start. IT IS ADDITIVE: one new table the previous build never names.
const freshConversationsDDL = `
CREATE TABLE fresh_conversations (
  workspace_id      TEXT PRIMARY KEY REFERENCES workspaces(id) ON DELETE CASCADE,
  vendor_session_id TEXT NOT NULL CHECK (vendor_session_id <> '')
);
`

// errEmptyFreshConversation refuses an announcement naming no conversation.
var errEmptyFreshConversation = errors.New("a fresh conversation announcement always names its vendor session id")

// AnnounceFreshConversation records that workspace ID's conversation
// VENDORSESSIONID was announced as fresh and empty. An unknown workspace is
// ErrNotFound; an empty id is a defect in the caller and is refused.
func (s *store) AnnounceFreshConversation(ctx context.Context, id WorkspaceID, vendorSessionID string) error {
	const op = "daemon.wsm.announce_fresh_conversation"
	fields := dlog.Context{"workspace": string(id), "vendor_session": vendorSessionID}
	if vendorSessionID == "" {
		s.log.Error(op, "refused a fresh conversation announcement naming no conversation", withError(fields, errEmptyFreshConversation))
		return errEmptyFreshConversation
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var existing string
		if err := scanWorkspaceRow(ctx, tx, id, "id", &existing); err != nil {
			return err
		}
		_, err := tx.ExecContext(ctx,
			`INSERT INTO fresh_conversations (workspace_id, vendor_session_id) VALUES (?, ?)
			 ON CONFLICT(workspace_id) DO UPDATE SET vendor_session_id = excluded.vendor_session_id`, id, vendorSessionID)
		return err
	})
}

// FreshConversationAnnounced reports whether VENDORSESSIONID is the
// conversation workspace ID's shim announced as fresh and empty, and no turn
// has been recorded since.
func (s *store) FreshConversationAnnounced(ctx context.Context, id WorkspaceID, vendorSessionID string) (bool, error) {
	var announced bool
	err := s.read(ctx, "daemon.wsm.fresh_conversation_announced", dlog.Context{"workspace": string(id), "vendor_session": vendorSessionID}, func(ctx context.Context) error {
		var one int
		err := s.q(ctx).QueryRowContext(ctx,
			`SELECT 1 FROM fresh_conversations WHERE workspace_id = ? AND vendor_session_id = ?`, id, vendorSessionID).Scan(&one)
		if errors.Is(err, sql.ErrNoRows) {
			announced = false
			return nil
		}
		if err != nil {
			return err
		}
		announced = true
		return nil
	})
	if err != nil {
		return false, fmt.Errorf("wsm: read the fresh conversation announcement of %s: %w", id, err)
	}
	return announced, nil
}
