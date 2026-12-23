package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// scanSession decodes one session row all-or-nothing. The terminal is a whole:
// a row with a terminal instant but no kind (or the reverse) is corrupt, and a
// corrupt row fails the read rather than presenting a live session that died.
func scanSession(row interface{ Scan(...any) error }) (Session, error) {
	var (
		s        Session
		started  int64
		pid      sql.NullInt64
		restored sql.NullInt64
		work     sql.NullInt64
		user     sql.NullInt64
		kind     sql.NullString
		detail   sql.NullString
		at       sql.NullInt64
	)
	if err := row.Scan(&s.Workspace, &s.HostSessionID, &s.VendorSessionID, &s.ConfigDir, &s.SelectedConfigDir, &s.Model, &s.PermissionMode, &started, &pid, &restored, &work, &user, &kind, &detail, &at); err != nil {
		return Session{}, err
	}
	s.StartedAt = sqlrows.FromNanos(started)
	if restored.Valid {
		at := sqlrows.FromNanos(restored.Int64)
		s.KeepaliveRestoredAt = &at
	}
	if work.Valid {
		at := sqlrows.FromNanos(work.Int64)
		s.WorkBroughtUpAt = &at
	}
	if user.Valid {
		at := sqlrows.FromNanos(user.Int64)
		s.UserBroughtUpAt = &at
	}
	if pid.Valid {
		if pid.Int64 <= 0 {
			return Session{}, &DecodeError{Table: "sessions", Row: string(s.Workspace), Field: "shim_pid", Err: errors.New("a recorded shim pid is positive")}
		}
		recorded := int(pid.Int64)
		s.ShimPID = &recorded
	}
	switch {
	case !kind.Valid && !at.Valid && !detail.Valid:
	case kind.Valid && at.Valid && detail.Valid:
		s.Terminal = &SessionTerminal{Kind: kind.String, Detail: detail.String, At: sqlrows.FromNanos(at.Int64)}
	default:
		return Session{}, &DecodeError{Table: "sessions", Row: string(s.Workspace), Field: "terminal", Err: errors.New("a session terminal is stored whole or not at all")}
	}
	return s, nil
}

// terminalDeleted is the terminal kind that refuses resurrection.
const terminalDeleted = "deleted"

// PutSession records a workspace's session binding and spawn identity. A
// workspace whose session was DELETED refuses a new binding: resurrection is
// unrepresentable, not merely discouraged.
//
// A ROW WITH NO HOST SESSION IDENTITY IS REFUSED AT THE WRITE. Every session
// row is composed into the host view, and the view is WITHHELD when the row
// names no identity — so a row written without one is not a transient gap but
// a permanent one, re-failing every compose for as long as the row stands.
// This is the single chokepoint every writer passes through, so refusing here
// is what makes the missing identity unrepresentable rather than merely
// unlikely.
func (s *store) PutSession(ctx context.Context, sess Session) error {
	const op = "daemon.wsm.put_session"
	if sess.HostSessionID == "" {
		return fmt.Errorf("wsm: workspace %s: %w", sess.Workspace, ErrSessionIdentityMissing)
	}
	fields := dlog.Context{"workspace": string(sess.Workspace), "vendor_session": sess.VendorSessionID, "config_dir": sess.ConfigDir}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		return putSessionTx(ctx, tx, sess)
	})
}

// BindSession records a workspace's session bound to a DIFFERENT conversation
// (zettel.v1 BindWorkspaceSession) and, in the same transaction, forgets
// any fork it still owed. A made fork's lineage is the conversation's, keyed
// by it (fork_lineage.vendor_session_id), so it stays with that conversation:
// the conversation bound draws its own lineage, and a bind back onto a forked
// one draws its inherited past again.
//
// OWED, when set, is the work the next start of the bound conversation owes
// (OwedStartWork), recorded in the same transaction.
func (s *store) BindSession(ctx context.Context, sess Session, owed *OwedStartWork) error {
	const op = "daemon.wsm.bind_session"
	if sess.HostSessionID == "" {
		return fmt.Errorf("wsm: workspace %s: %w", sess.Workspace, ErrSessionIdentityMissing)
	}
	fields := dlog.Context{"workspace": string(sess.Workspace), "vendor_session": sess.VendorSessionID, "config_dir": sess.ConfigDir, "owed": OwedField(owed)}
	if err := validOwed(owed); err != nil {
		s.log.Error(op, "refused a binding owing malformed start work", withError(fields, err))
		return err
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		if err := bindSessionTx(ctx, tx, sess); err != nil {
			return err
		}
		return insertOwed(ctx, tx, sess.Workspace, owed)
	})
}

// validOwed refuses malformed owed work; nil owes none.
func validOwed(owed *OwedStartWork) error {
	if owed == nil {
		return nil
	}
	return validOwedStartWork(*owed)
}

// insertOwed records OWED inside the caller's transaction; nil records none.
func insertOwed(ctx context.Context, tx *sql.Tx, ws WorkspaceID, owed *OwedStartWork) error {
	if owed == nil {
		return nil
	}
	return insertOwedStartWork(ctx, tx, ws, *owed)
}

// OwedField is OWED as a record field: "none", "compact" or
// "summary_of:<id>". It is the one spelling every package's records use.
func OwedField(owed *OwedStartWork) string {
	switch {
	case owed == nil:
		return "none"
	case owed.Compact:
		return "compact"
	}
	return "summary_of:" + owed.SummaryOf
}

// BindSessionToOwnFork binds workspace SESS.Workspace to a fork of its own
// conversation PARENTVENDORSESSIONID, made at the next bring-up: in ONE
// transaction the session is bound with no vendor id, any fork it still owed
// is forgotten as BindSession forgets it, and the own fork is recorded as
// owed. There is no moment at which the record names no conversation and owes
// no fork, so no bring-up can come up fresh in between.
//
// OWED, when set, is the work the fork's first start owes, recorded in the
// same transaction.
func (s *store) BindSessionToOwnFork(ctx context.Context, sess Session, parentVendorSessionID string, owed *OwedStartWork) error {
	const op = "daemon.wsm.bind_session_to_own_fork"
	fields := dlog.Context{"workspace": string(sess.Workspace), "parent_vendor_session_id": parentVendorSessionID, "config_dir": sess.ConfigDir, "owed": OwedField(owed)}
	if err := validOwed(owed); err != nil {
		s.log.Error(op, "refused an own fork owing malformed start work", withError(fields, err))
		return err
	}
	if sess.HostSessionID == "" {
		return fmt.Errorf("wsm: workspace %s: %w", sess.Workspace, ErrSessionIdentityMissing)
	}
	fork := PendingFork{Workspace: sess.Workspace, Parent: sess.Workspace, ParentVendorSessionID: parentVendorSessionID}
	if err := validPendingFork(fork); err != nil {
		s.log.Error(op, "refused an own fork that names no conversation to copy", withError(fields, err))
		return err
	}
	if sess.VendorSessionID != "" {
		err := fmt.Errorf("wsm: workspace %s: a session bound to a fork it owes names no conversation yet, got %q", sess.Workspace, sess.VendorSessionID)
		s.log.Error(op, "refused an own fork bound onto a session that already names a conversation", withError(fields, err))
		return err
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		if err := bindSessionTx(ctx, tx, sess); err != nil {
			return err
		}
		if err := insertPendingFork(ctx, tx, fork); err != nil {
			return err
		}
		return insertOwed(ctx, tx, sess.Workspace, owed)
	})
}

// bindSessionTx is the one bind, inside the caller's transaction: the session
// upsert, then the forgetting of the fork the workspace still owed, and of the
// start work, the context summary, the response revisions and the name the
// previous binding owed, which were about the conversation it bound. A made
// fork's lineage is its conversation's, and stays.
func bindSessionTx(ctx context.Context, tx *sql.Tx, sess Session) error {
	if err := putSessionTx(ctx, tx, sess); err != nil {
		return err
	}
	for _, table := range []string{"pending_forks", "owed_start_work", "owed_context_summaries", "owed_response_revisions", "owed_renames"} {
		if _, err := tx.ExecContext(ctx, `DELETE FROM `+table+` WHERE workspace_id = ?`, sess.Workspace); err != nil {
			return err
		}
	}
	return nil
}

// putSessionTx is the one session upsert, inside the caller's transaction:
// PutSession's whole write and BindSession's first step.
func putSessionTx(ctx context.Context, tx *sql.Tx, sess Session) error {
	var kind, storedDetail sql.NullString
	var storedAt sql.NullInt64
	err := tx.QueryRowContext(ctx, `SELECT terminal_kind, terminal_detail, terminal_at FROM sessions WHERE workspace_id = ?`, sess.Workspace).Scan(&kind, &storedDetail, &storedAt)
	if err != nil && !errors.Is(err, sql.ErrNoRows) {
		return err
	}
	if kind.Valid && kind.String == terminalDeleted {
		return fmt.Errorf("wsm: workspace %s: %w", sess.Workspace, ErrSessionDeleted)
	}
	var (
		tKind, tDetail any
		tAt            any
		pid            any
		restored       any
		work           any
		user           any
	)
	if sess.Terminal != nil {
		// A park the stored row already holds, carried back unchanged by a write
		// that re-reads the session (a bind over the stop that parked it), is no
		// new park: only ParkSession records one.
		carriedPark := kind.Valid && kind.String == TerminalParked && storedAt.Valid &&
			storedAt.Int64 == sqlrows.Nanos(sess.Terminal.At) && storedDetail.String == sess.Terminal.Detail
		if sess.Terminal.Kind == TerminalParked && !carriedPark {
			return fmt.Errorf("wsm: workspace %s: %w", sess.Workspace, ErrParkOutsideParkSession)
		}
		tKind, tDetail, tAt = sess.Terminal.Kind, sess.Terminal.Detail, sqlrows.Nanos(sess.Terminal.At)
	}
	if sess.KeepaliveRestoredAt != nil {
		restored = sqlrows.Nanos(*sess.KeepaliveRestoredAt)
	}
	if sess.WorkBroughtUpAt != nil {
		work = sqlrows.Nanos(*sess.WorkBroughtUpAt)
	}
	if sess.UserBroughtUpAt != nil {
		user = sqlrows.Nanos(*sess.UserBroughtUpAt)
	}
	if sess.ShimPID != nil {
		if *sess.ShimPID <= 0 {
			return fmt.Errorf("wsm: workspace %s: a recorded shim pid is positive, got %d", sess.Workspace, *sess.ShimPID)
		}
		pid = int64(*sess.ShimPID)
	}
	// last_engagement_at IS NO CLOCK: the idle clock is the workspace's
	// last_work_at (lastwork.go), which no session write can reach. The column
	// is written once, with the start, only so a build before layout 197
	// still reads the row; no write moves it after that, and nothing in this
	// build reads it.
	_, err = tx.ExecContext(ctx,
		`INSERT INTO sessions (workspace_id, host_session_id, vendor_session_id, config_dir, selected_config_dir, model, permission_mode, started_at, last_engagement_at, shim_pid, keepalive_restored_at, work_brought_up_at, user_brought_up_at, terminal_kind, terminal_detail, terminal_at)
		 VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
		 ON CONFLICT(workspace_id) DO UPDATE SET
		   host_session_id = excluded.host_session_id,
		   vendor_session_id = excluded.vendor_session_id, config_dir = excluded.config_dir,
		   selected_config_dir = excluded.selected_config_dir, model = excluded.model,
		   permission_mode = excluded.permission_mode, started_at = excluded.started_at,
		   shim_pid = excluded.shim_pid,
		   keepalive_restored_at = excluded.keepalive_restored_at,
		   work_brought_up_at = excluded.work_brought_up_at,
		   user_brought_up_at = excluded.user_brought_up_at,
		   terminal_kind = excluded.terminal_kind,
		   terminal_detail = excluded.terminal_detail, terminal_at = excluded.terminal_at`,
		sess.Workspace, sess.HostSessionID, sess.VendorSessionID, sess.ConfigDir, sess.SelectedConfigDir, sess.Model, sess.PermissionMode,
		sqlrows.Nanos(sess.StartedAt), sqlrows.Nanos(sess.StartedAt), pid, restored, work, user, tKind, tDetail, tAt)
	return err
}

// Session loads one workspace's session; the bool reports existence.
func (s *store) Session(ctx context.Context, id WorkspaceID) (Session, bool, error) {
	var (
		out   Session
		found bool
	)
	err := s.read(ctx, "daemon.wsm.session", dlog.Context{"workspace": string(id)}, func(ctx context.Context) error {
		sess, err := scanSession(s.q(ctx).QueryRowContext(ctx,
			`SELECT `+sessionSelectColumns+` FROM sessions WHERE workspace_id = ?`, id))
		if errors.Is(err, sql.ErrNoRows) {
			out, found = Session{}, false
			return nil
		}
		if err != nil {
			return err
		}
		out, found = sess, true
		return nil
	})
	if err != nil {
		return Session{}, false, err
	}
	return out, found, nil
}

// sessionSelectColumns is the one column list every session read scans, in
// scanSession's order, so the single and the bulk read cannot drift apart.
const sessionSelectColumns = `workspace_id, host_session_id, vendor_session_id, config_dir, selected_config_dir, model, permission_mode, started_at, shim_pid, keepalive_restored_at, work_brought_up_at, user_brought_up_at, terminal_kind, terminal_detail, terminal_at`

// Sessions loads every workspace's session in ONE read, ordered by workspace.
//
// THE ROSTER READS EVERY SESSION AT ONCE. It used to read them one workspace
// at a time, and this store has one connection: each of the ~800 reads queued
// behind every other reader, so a republish under a deploy's adoption burst
// took seconds and the registrations waiting on it ran out their budget.
func (s *store) Sessions(ctx context.Context) ([]Session, error) {
	var out []Session
	err := s.read(ctx, "daemon.wsm.sessions", dlog.Context{}, func(ctx context.Context) error {
		loaded, err := sqlrows.ListRows(ctx, s.q(ctx), `SELECT `+sessionSelectColumns+` FROM sessions ORDER BY workspace_id`, scanSession)
		if err != nil {
			return err
		}
		out = loaded
		return nil
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// SessionsByWorkspace indexes every session by its workspace, from ONE read.
//
// It is the one way a pass over many workspaces reads their sessions: the
// roster, the idle sweep and the handover manifest each used to read one per
// workspace, and on this store's one connection every such read queued
// behind every other reader.
func SessionsByWorkspace(ctx context.Context, db DB) (map[WorkspaceID]Session, error) {
	// The read's error is answered as it is, like every read of this store's:
	// the caller states the failure, and the cause it records is the read's.
	all, err := db.Sessions(ctx)
	if err != nil {
		return nil, err
	}
	out := make(map[WorkspaceID]Session, len(all))
	for _, session := range all {
		out[session.Workspace] = session
	}
	return out, nil
}

// SetSessionTerminal records a session's death with its cause. A session
// already deleted takes no further terminal — its cause of death is final.
//
// IT NEVER RECORDS A PARK (owner ruling, 2026-11-27): a park is written only by
// ParkSession, the one entry that refuses a workspace whose remote control is
// on, so a terminal of kind TerminalParked is refused here with
// ErrParkOutsideParkSession.
func (s *store) SetSessionTerminal(ctx context.Context, id WorkspaceID, t SessionTerminal) error {
	const op = "daemon.wsm.set_session_terminal"
	fields := dlog.Context{"workspace": string(id), "terminal_kind": t.Kind, "terminal_at": t.At}
	if t.Kind == TerminalParked {
		err := fmt.Errorf("wsm: workspace %s: %w", id, ErrParkOutsideParkSession)
		s.log.Error(op, "refused a park recorded outside ParkSession", withError(fields, err))
		return err
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		return writeTerminal(ctx, tx, id, t)
	})
}

// ParkSession records that workspace ID's session was parked, with DETAIL at
// AT. It is THE ONE ENTRY that records a park, and it accepts only a workspace
// of the ordinary lifecycle: the workspace's remote-control mode is read in the
// SAME transaction that writes the terminal, and a workspace whose remote
// control is on is refused with ErrRemoteControlOn, nothing written. A
// workspace therefore never stands parked with remote control on.
func (s *store) ParkSession(ctx context.Context, id WorkspaceID, detail string, at time.Time) error {
	const op = "daemon.wsm.park_session"
	fields := dlog.Context{"workspace": string(id), "terminal_detail": detail, "terminal_at": at}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		remote, err := readRemoteControl(ctx, tx, id)
		if err != nil {
			return err
		}
		if remote.On {
			return fmt.Errorf("wsm: workspace %s: %w", id, ErrRemoteControlOn)
		}
		return writeTerminal(ctx, tx, id, SessionTerminal{Kind: TerminalParked, Detail: detail, At: at})
	})
}

// writeTerminal writes T as workspace ID's terminal inside TX, refusing a
// deleted session its resurrection.
func writeTerminal(ctx context.Context, tx *sql.Tx, id WorkspaceID, t SessionTerminal) error {
	var kind sql.NullString
	err := tx.QueryRowContext(ctx, `SELECT terminal_kind FROM sessions WHERE workspace_id = ?`, id).Scan(&kind)
	if errors.Is(err, sql.ErrNoRows) {
		return fmt.Errorf("wsm: session for workspace %s: %w", id, ErrNotFound)
	}
	if err != nil {
		return err
	}
	if kind.Valid && kind.String == terminalDeleted {
		return fmt.Errorf("wsm: workspace %s: %w", id, ErrSessionDeleted)
	}
	res, err := tx.ExecContext(ctx, `UPDATE sessions SET terminal_kind = ?, terminal_detail = ?, terminal_at = ? WHERE workspace_id = ?`,
		t.Kind, t.Detail, sqlrows.Nanos(t.At), id)
	if err != nil {
		return err
	}
	return requireOneRow(res, fmt.Sprintf("wsm: session for workspace %s", id))
}

// ClearSessionTerminal retires a workspace's terminal session record, and it
// is the write behind THE LIVE-SHIM INVARIANT: a workspace whose shim is live
// in the fleet carries no terminal session record. Nothing else retired one —
// a killed session's cause of death stood in the row until some later
// PutSession happened to compose a row with no terminal — so a workspace whose
// shim came back up without re-recording its facts (a bring-up parked at a
// cold gate does exactly that) went on reading KILLED to every surface that
// composes off the record, and the roster receded a row whose shim was serving.
//
// It is stated as a POSTCONDITION, not as an edit: what it guarantees is that
// the workspace carries no terminal afterwards. A workspace with no session row
// at all already satisfies that, so it is not a refusal — there is no record to
// retire, and the caller asked for none to stand.
//
// A DELETED SESSION IS NOT RESURRECTED. Deletion is final everywhere else a
// terminal is written (PutSession, SetSessionTerminal), and retirement is no
// exception: the refusal is ErrSessionDeleted and the row keeps its cause.
func (s *store) ClearSessionTerminal(ctx context.Context, id WorkspaceID) error {
	const op = "daemon.wsm.clear_session_terminal"
	fields := dlog.Context{"workspace": string(id)}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var kind sql.NullString
		err := tx.QueryRowContext(ctx, `SELECT terminal_kind FROM sessions WHERE workspace_id = ?`, id).Scan(&kind)
		if errors.Is(err, sql.ErrNoRows) {
			return nil
		}
		if err != nil {
			return err
		}
		if kind.Valid && kind.String == terminalDeleted {
			return fmt.Errorf("wsm: workspace %s: %w", id, ErrSessionDeleted)
		}
		res, err := tx.ExecContext(ctx, `UPDATE sessions SET terminal_kind = NULL, terminal_detail = NULL, terminal_at = NULL WHERE workspace_id = ?`, id)
		if err != nil {
			return err
		}
		return requireOneRow(res, fmt.Sprintf("wsm: session for workspace %s", id))
	})
}

// SetVendorSessionID records the vendor session id a later resume names, and
// answers the one it replaced. The vendor ROTATES the id (a /clear starts a new
// conversation under a new id), and the shim states the id in force on every
// rotation and on every re-announced start; a record left naming the start's
// id resumed nothing after a restart, and the session came up FRESH
// (2026-09-30). Recording the id the row already names is no change.
func (s *store) SetVendorSessionID(ctx context.Context, id WorkspaceID, vendorSessionID string) (string, error) {
	const op = "daemon.wsm.set_vendor_session_id"
	fields := dlog.Context{"workspace": string(id), "vendor_session": vendorSessionID}
	if vendorSessionID == "" {
		err := fmt.Errorf("wsm: workspace %s: a recorded vendor session id is never empty", id)
		s.log.Error(op, "refused an empty vendor session id", withError(fields, err))
		return "", err
	}
	var previous string
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		err := tx.QueryRowContext(ctx, `SELECT vendor_session_id FROM sessions WHERE workspace_id = ?`, id).Scan(&previous)
		if errors.Is(err, sql.ErrNoRows) {
			return fmt.Errorf("wsm: session for workspace %s: %w", id, ErrNotFound)
		}
		if err != nil {
			return err
		}
		res, err := tx.ExecContext(ctx, `UPDATE sessions SET vendor_session_id = ? WHERE workspace_id = ?`, vendorSessionID, id)
		if err != nil {
			return err
		}
		if err := requireOneRow(res, fmt.Sprintf("wsm: session for workspace %s", id)); err != nil {
			return err
		}
		return carryLineageTx(ctx, tx, id, previous, vendorSessionID)
	})
	if err != nil {
		return "", err
	}
	return previous, nil
}

// carryLineageTx moves workspace ID's fork lineage from conversation FROM to
// conversation TO, inside the caller's transaction: a rotation (a /clear, or
// a re-announced start naming the id in force) continues the conversation the
// lineage describes under its new id, so the inherited past stays drawn. A
// blank FROM, or FROM equal to TO, carries nothing.
func carryLineageTx(ctx context.Context, tx *sql.Tx, id WorkspaceID, from, to string) error {
	if from == "" || from == to {
		return nil
	}
	for _, table := range []string{"fork_lineage", "fork_uninherited_turns"} {
		if _, err := tx.ExecContext(ctx, `UPDATE `+table+` SET vendor_session_id = ? WHERE workspace_id = ? AND vendor_session_id = ?`, to, id, from); err != nil {
			return err
		}
	}
	return nil
}

// SetSessionModel records the model the user chose for a workspace's session.
//
// THE RECORDED MODEL IS THE WORKSPACE'S, NOT THE TRANSCRIPT'S. Every start
// names it (a fresh start as StartSessionFresh.model, a resume as
// StartSessionResume.model), so a restart brings the session back on the model
// the user last picked even when no prompt has run on it yet. Only a model the
// user chose is written here, so an empty one is refused rather than recorded
// as "no choice".
func (s *store) SetSessionModel(ctx context.Context, id WorkspaceID, model string) error {
	const op = "daemon.wsm.set_session_model"
	fields := dlog.Context{"workspace": string(id), "model": model}
	if model == "" {
		err := fmt.Errorf("wsm: workspace %s: a recorded session model is never empty", id)
		s.log.Error(op, "refused an empty session model", withError(fields, err))
		return err
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		return setSessionModelInTx(ctx, tx, id, model)
	})
}

// setSessionModelInTx is THE ONE WRITE of a session's recorded model, for
// SetSessionModel and a requeue that resumes the session on a model
// (RequeueOffQueueMerge). A workspace with no session row is refused.
func setSessionModelInTx(ctx context.Context, tx *sql.Tx, id WorkspaceID, model string) error {
	res, err := tx.ExecContext(ctx, `UPDATE sessions SET model = ? WHERE workspace_id = ?`, model, id)
	if err != nil {
		return err
	}
	return requireOneRow(res, fmt.Sprintf("wsm: session for workspace %s", id))
}

// SetShimPID records (or clears, with nil) the pid of the shim process serving
// a workspace's session. The stand-down INTENT MANIFEST names it per session
// and the incoming daemon reconciles it against the shim-held kernel lock, so
// a stale pid would make a dead session read as preserved: the pid is cleared
// at every stand-down rather than left behind.
func (s *store) SetShimPID(ctx context.Context, id WorkspaceID, pid *int) error {
	const op = "daemon.wsm.set_shim_pid"
	fields := dlog.Context{"workspace": string(id)}
	var stored any
	if pid != nil {
		if *pid <= 0 {
			err := fmt.Errorf("wsm: workspace %s: a recorded shim pid is positive, got %d", id, *pid)
			s.log.Error(op, "refused a non-positive shim pid", withError(fields, err))
			return err
		}
		fields["shim_pid"] = *pid
		stored = int64(*pid)
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx, `UPDATE sessions SET shim_pid = ? WHERE workspace_id = ?`, stored, id)
		if err != nil {
			return err
		}
		return requireOneRow(res, fmt.Sprintf("wsm: session for workspace %s", id))
	})
}
