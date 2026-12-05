package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"strings"
	"time"

	"agent-repld/internal/dlog"
	"agent-repld/internal/sqlrows"
)

// THE RECORDS THE DEPLOY CHECKS LEAVE OUT (owner ruling, 2026-11-19). A
// deploy check reads every warning and error since the last one, and some of
// those are no problem a deploy could cause: a fault of something outside
// agent-repl that passes on its own, or a one-off the user's own action
// causes. Each such KIND of record is kept here, so the daemon drops its
// records before it judges whether a window holds anything and before it
// writes the window's digest. A window that holds only such records runs no
// lead.
//
// A KIND IS UNCONDITIONAL. It matches every record of its operation, or
// every one whose message holds a text. A record that is ignorable only in
// some circumstance is not a kind: it is the lead's judgement, which it
// keeps in its notes file (docs/LEAD-NOTES.md).
//
// The table is the machine's, not a repository's: the checks of every
// repository read the same logs.

// ignoredRecordsDDL is the layout-171 addition: the kinds of record the
// deploy checks leave out, seeded with the kinds the owner ruled ignorable
// before the table existed: the spell checker's no-reply, GitHub's 404 for a
// gone parent comment, and every failure of the vendor query (owner ruling,
// 2026-11-19: a vendor or a network problem, never agent-repl's).
//
// IT IS AN ADDITIVE STEP: the build reads the table from its first deploy
// check, which runs while an older daemon may still serve. Marked a contract
// (as it first shipped, to follow the contract step 169), it was created
// only once that daemon had ended, and the check before then could not
// compose its brief (2026-11-19).
const ignoredRecordsDDL = `
CREATE TABLE deploy_ignored_records (
  operation        TEXT NOT NULL CHECK (operation <> ''),
  message_contains TEXT NOT NULL DEFAULT '',
  why              TEXT NOT NULL CHECK (why <> ''),
  added_at         INTEGER NOT NULL CHECK (added_at > 0),
  PRIMARY KEY (operation, message_contains)
);
INSERT INTO deploy_ignored_records (operation, message_contains, why, added_at) VALUES
  ('agent-repl.elisp-spell-no-reply-ws-s-buffer-s-word-s-process-s-pid-s-cause-s-outcome-reset', '',
   'a one-off user-driven error: the spell checker gave no reply for a word', 1795132800000000000),
  ('daemon.ghclient.post', 'Parent comment not found',
   'GitHub''s own 404 for a comment whose parent is gone; it passes on its own', 1795132800000000000),
  ('shim.engine.session', 'the vendor query could not be started',
   'the vendor or the network: every failure of the vendor query is one or the other', 1795132800000000000),
  ('shim.engine.session', 'the vendor query is gone',
   'the vendor or the network: every failure of the vendor query is one or the other', 1795132800000000000);
`

// renamedLeadOperations names each operation the leads renamed (2026-12-05:
// the mediators' operations became the leads' and the deploy checks'), old
// then new: the one list both steps below are written from.
var renamedLeadOperations = [][2]string{
	{"daemon.cmd.mediation_hook", "daemon.cmd.deploy_check_hook"},
	{"daemon.merge.mediation", "daemon.merge.deploy_check"},
	{"daemon.server.production_mediation", "daemon.server.production_check"},
	{"daemon.wsm.mediation_of", "daemon.wsm.deploy_check_of"},
	{"daemon.wsm.mediation_window_of", "daemon.wsm.deploy_check_window_of"},
	{"daemon.wsm.dispatch_mediation", "daemon.wsm.dispatch_deploy_check"},
	{"daemon.wsm.escalate_mediation", "daemon.wsm.escalate_deploy_check"},
	{"daemon.wsm.mark_mediation_prompted", "daemon.wsm.mark_deploy_check_prompted"},
	{"daemon.wsm.mark_mediation_resumed", "daemon.wsm.mark_deploy_check_resumed"},
	{"daemon.wsm.owe_mediation", "daemon.wsm.owe_deploy_check"},
	{"daemon.wsm.owed_mediation_start", "daemon.wsm.owed_deploy_check_start"},
	{"daemon.wsm.record_mediation_ending", "daemon.wsm.record_deploy_check_ending"},
	{"daemon.wsm.record_mediation_window", "daemon.wsm.record_deploy_check_window"},
	{"daemon.wsm.release_mediation", "daemon.wsm.release_deploy_check"},
}

// copiedLeadOperationsDDL is the layout-248 addition: each kind of record
// left out under a renamed operation is copied to the operation's new name,
// so it matches the records this build writes. A kind already recorded under
// the new name keeps that row.
//
// IT IS ADDITIVE, AND IT KEEPS EVERY OLD ROW: the build it replaces still
// writes its records under the old names until it ends, and both builds read
// the kinds, so each keeps matching what it writes through a handover of any
// length. Layout 249 drops the old rows once that build has ended.
var copiedLeadOperationsDDL = func() string {
	var b strings.Builder
	for _, op := range renamedLeadOperations {
		fmt.Fprintf(&b, "INSERT OR IGNORE INTO deploy_ignored_records (operation, message_contains, why, added_at)\n"+
			"  SELECT '%s', message_contains, why, added_at FROM deploy_ignored_records WHERE operation = '%s';\n", op[1], op[0])
	}
	return b.String()
}()

// retiredLeadOperationsDDL is the layout-249 contract: the kinds still
// recorded under a renamed operation, which no running build writes once the
// build before the rename has ended. It only removes, as a contract step must.
var retiredLeadOperationsDDL = func() string {
	olds := make([]string, len(renamedLeadOperations))
	for i, op := range renamedLeadOperations {
		olds[i] = "'" + op[0] + "'"
	}
	return "DELETE FROM deploy_ignored_records WHERE operation IN (" + strings.Join(olds, ", ") + ");\n"
}()

// IgnoredRecordKind is one kind of log record the deploy checks leave out.
type IgnoredRecordKind struct {
	// Operation is the record's operation, exactly. Required.
	Operation string
	// MessageContains is text the record's message must hold, or empty for
	// every record of the operation.
	MessageContains string
	// Why says why a record of this kind is no problem a deploy caused.
	Why string
	// AddedAt is when the kind was recorded.
	AddedAt time.Time
}

// Matches reports whether a record of OPERATION saying MESSAGE is of this
// kind.
func (k IgnoredRecordKind) Matches(operation, message string) bool {
	return operation == k.Operation && strings.Contains(message, k.MessageContains)
}

// IgnoredRecordKinds answers every kind of record the deploy checks leave
// out, by operation and then by the text its message must hold.
func (s *store) IgnoredRecordKinds(ctx context.Context) ([]IgnoredRecordKind, error) {
	const op = "daemon.wsm.ignored_record_kinds"
	var out []IgnoredRecordKind
	err := s.read(ctx, op, dlog.Context{}, func(ctx context.Context) error {
		out = nil
		rows, err := s.q(ctx).QueryContext(ctx,
			`SELECT operation, message_contains, why, added_at FROM deploy_ignored_records ORDER BY operation, message_contains`)
		if err != nil {
			return err
		}
		defer rows.Close()
		for rows.Next() {
			var (
				k     IgnoredRecordKind
				added int64
			)
			if err := rows.Scan(&k.Operation, &k.MessageContains, &k.Why, &added); err != nil {
				return err
			}
			k.AddedAt = sqlrows.FromNanos(added)
			out = append(out, k)
		}
		return rows.Err()
	})
	return out, err
}

// IgnoreRecordKind records K as a kind the deploy checks leave out. A kind
// already recorded keeps its place and takes K's reason.
func (s *store) IgnoreRecordKind(ctx context.Context, k IgnoredRecordKind) error {
	const op = "daemon.wsm.ignore_record_kind"
	fields := dlog.Context{"operation": k.Operation, "message_contains": k.MessageContains}
	if k.Operation == "" || strings.TrimSpace(k.Why) == "" || k.AddedAt.IsZero() {
		err := errors.New("wsm: an ignored record kind names its operation, why it is ignored and when it was recorded")
		s.log.Error(op, "refused an ignored record kind that names no operation, reason or time", withError(fields, err))
		return err
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		_, err := tx.ExecContext(ctx,
			`INSERT INTO deploy_ignored_records (operation, message_contains, why, added_at) VALUES (?, ?, ?, ?)
			 ON CONFLICT(operation, message_contains) DO UPDATE SET why = excluded.why`,
			k.Operation, k.MessageContains, k.Why, sqlrows.Nanos(k.AddedAt))
		return err
	})
}

// UnignoreRecordKind withdraws the kind of OPERATION whose message holds
// MESSAGECONTAINS, answering whether one was recorded.
func (s *store) UnignoreRecordKind(ctx context.Context, operation, messageContains string) (bool, error) {
	const op = "daemon.wsm.unignore_record_kind"
	removed := false
	err := s.write(ctx, op, dlog.Context{"operation": operation, "message_contains": messageContains}, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx, `DELETE FROM deploy_ignored_records WHERE operation = ? AND message_contains = ?`, operation, messageContains)
		if err != nil {
			return err
		}
		removed, err = sqlrows.TouchedRow(res)
		return err
	})
	return removed, err
}
