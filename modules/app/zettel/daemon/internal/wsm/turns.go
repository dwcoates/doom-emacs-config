package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/promptorigin"
	"zettel/daemon/internal/sqlrows"
)

// turnColumns is the one select list every turn read shares.
const turnColumns = `id, workspace_id, text, origin, address, displaced, started_at, closed_at, close_kind, sent_by, thread_question, thread_parent`

// scanTurn decodes one turn all-or-nothing. A turn's close is a whole: a close
// kind without an instant (or the reverse) is corruption, and an undeclared
// close kind fails the read rather than reading as "completed".
func scanTurn(row interface{ Scan(...any) error }) (Turn, error) {
	var (
		t        Turn
		address  sql.NullString
		sentBy   sql.NullString
		started  int64
		closed   sql.NullInt64
		kind     sql.NullInt64
		question sql.NullString
		parent   []byte
	)
	if err := row.Scan(&t.ID, &t.Workspace, &t.Text, &t.Origin, &address, &t.Displaced, &started, &closed, &kind, &sentBy, &question, &parent); err != nil {
		return Turn{}, err
	}
	id := string(t.ID)
	threadQuestion, err := decodeThreadQuestion("turns", id, question, parent)
	if err != nil {
		return Turn{}, err
	}
	t.Question = threadQuestion
	if address.Valid {
		addr, err := decodeAddress("turns", id, address.String)
		if err != nil {
			return Turn{}, err
		}
		t.Address = addr
	}
	from, err := decodeSentBy("turns", id, t.Origin, sentBy)
	if err != nil {
		return Turn{}, err
	}
	t.SentBy = from
	t.StartedAt = sqlrows.FromNanos(started)
	switch {
	case !closed.Valid && !kind.Valid:
	case closed.Valid && kind.Valid:
		how := TurnClose(kind.Int64)
		if !how.valid() {
			return Turn{}, &DecodeError{Table: "turns", Row: id, Field: "close_kind", Err: fmt.Errorf("unknown turn close %d", kind.Int64)}
		}
		at := sqlrows.FromNanos(closed.Int64)
		t.ClosedAt = &at
		t.Close = &how
	default:
		return Turn{}, &DecodeError{Table: "turns", Row: id, Field: "close", Err: errors.New("a turn close is stored whole or not at all")}
	}
	return t, nil
}

// bumpLastActivity advances a workspace's last-activity stamp to at, in the
// caller's transaction, so a turn write and the activity it represents commit
// together and a turn can never be recorded without the stamp moving.
//
// IT ONLY EVER MOVES FORWARD. `MAX(existing, at)` means an out-of-order write —
// a fleet rollout re-PUTTING an in-flight turn to mark it displaced, which
// carries the turn's ORIGINAL (older) start — cannot pull the stamp back to a
// past instant and mis-report a handover as fresh activity. A NULL existing
// stamp (the workspace has never taken a turn) reads as 0 through COALESCE, so
// the first real turn always wins.
//
// A write that matched no workspace is NOT an error here: the turn write the
// caller already guarded is the id's existence check, and a turn whose
// workspace vanished under the same transaction is that guard's to catch.
func bumpLastActivity(ctx context.Context, tx *sql.Tx, id WorkspaceID, at time.Time) error {
	_, err := advanceInstant(ctx, tx, "last_activity_at", id, at)
	return err
}

// writeAdvancedInstant is the one write of a workspace instant that only moves
// forward and names a workspace that must exist: COLUMN advanced to AT
// (advanceInstant), and an id that matched no row refused as ErrNotFound
// (requireOneRow). The status change instant and the interaction instant both
// write through it, so neither can drift from the other's rule.
func (s *store) writeAdvancedInstant(ctx context.Context, op string, fields dlog.Context, column string, id WorkspaceID, at time.Time) error {
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		res, err := advanceInstant(ctx, tx, column, id, at)
		if err != nil {
			return err
		}
		return requireOneRow(res, fmt.Sprintf("wsm: workspace %s", id))
	})
}

// advanceInstant advances one workspace's instant COLUMN to at, in the
// caller's transaction, and ONLY EVER FORWARD: `MAX(existing, at)` leaves a
// later recorded instant standing, and a NULL one reads as 0 through COALESCE
// so the first write always wins. It is the one statement every forward-only
// workspace instant is written with. COLUMN is always a constant of this
// package, never caller input.
func advanceInstant(ctx context.Context, tx *sql.Tx, column string, id WorkspaceID, at time.Time) (sql.Result, error) {
	return tx.ExecContext(ctx,
		`UPDATE workspaces SET `+column+` = MAX(COALESCE(`+column+`, 0), ?) WHERE id = ?`,
		sqlrows.Nanos(at), id)
}

// PutTurn records a turn's durable origin and address.
func (s *store) PutTurn(ctx context.Context, t Turn) error {
	const op = "daemon.wsm.put_turn"
	fields := dlog.Context{"workspace": string(t.Workspace), "turn": string(t.ID), "origin": t.Origin, "displaced": t.Displaced}
	address, err := encodeAddress(t.Address)
	if err != nil {
		s.log.Error(op, "refused an unencodable turn address", withError(fields, err))
		return err
	}
	// A TURN CLOSES ONLY THROUGH THE PROMPT QUEUE'S DOOR, which draws the
	// turn's ending in the feed with the close. A record carrying a close is
	// refused, and the upsert below never touches the close columns, so a
	// re-put of a record read while it was open cannot reopen a turn that
	// closed in between either.
	if t.Close != nil || t.ClosedAt != nil {
		err := errors.New("wsm: PutTurn never writes a close; a turn closes through the prompt queue's door")
		s.log.Error(op, "refused a turn record carrying a close", withError(fields, err))
		return err
	}
	if err := promptorigin.CheckSenderNamed(t.Origin, t.SentBy != nil); err != nil {
		s.log.Error(op, "refused a turn record whose sender and origin disagree", withError(fields, err))
		return err
	}
	questionText, questionParent, err := encodeThreadQuestion(t.Question)
	if err != nil {
		s.log.Error(op, "refused an unencodable thread question", withError(fields, err))
		return err
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		// A TURN NEVER CHANGES WORKSPACE. Its id is the table's key, unique
		// across the daemon, so a re-put updates only the workspace's own row;
		// a put naming another workspace's turn changes nothing and is refused,
		// rather than moving the turn out from under its workspace.
		res, err := tx.ExecContext(ctx,
			`INSERT INTO turns (id, workspace_id, text, origin, address, displaced, started_at, closed_at, close_kind, sent_by, thread_question, thread_parent)
			 VALUES (?, ?, ?, ?, ?, ?, ?, NULL, NULL, ?, ?, ?)
			 ON CONFLICT(id) DO UPDATE SET
			   text = excluded.text, origin = excluded.origin,
			   address = excluded.address, displaced = excluded.displaced, started_at = excluded.started_at,
			   sent_by = excluded.sent_by, thread_question = excluded.thread_question, thread_parent = excluded.thread_parent
			 WHERE turns.workspace_id = excluded.workspace_id`,
			t.ID, t.Workspace, t.Text, t.Origin, address, t.Displaced, sqlrows.Nanos(t.StartedAt), sentByColumn(t.SentBy), questionText, questionParent)
		if err != nil {
			return err
		}
		touched, err := sqlrows.TouchedRow(res)
		if err != nil {
			return err
		}
		if !touched {
			return fmt.Errorf("wsm: turn %s belongs to another workspace than %s: %w", t.ID, t.Workspace, ErrTurnOfAnotherWorkspace)
		}
		// A RECORDED TURN ENDS THE FRESH ANNOUNCEMENT: the conversation now
		// writes its transcript, so one missing after this is a loss
		// (freshconversations.go).
		if _, err := tx.ExecContext(ctx, `DELETE FROM fresh_conversations WHERE workspace_id = ?`, t.Workspace); err != nil {
			return err
		}
		// A recorded turn IS activity: stamp the workspace's last-activity edge
		// in the same transaction so it advances with the turn, never at
		// compose or select time.
		return bumpLastActivity(ctx, tx, t.Workspace, t.StartedAt)
	})
}

// CloseTurn stamps a turn's close.
func (s *store) CloseTurn(ctx context.Context, turn TurnID, at time.Time, how TurnClose) error {
	const op = "daemon.wsm.close_turn"
	fields := dlog.Context{"turn": string(turn), "close_kind": int(how), "at": at}
	if !how.valid() {
		err := fmt.Errorf("wsm: undeclared turn close %d", int(how))
		s.log.Error(op, "refused an undeclared turn close", withError(fields, err))
		return err
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var ws WorkspaceID
		if err := tx.QueryRowContext(ctx, `SELECT workspace_id FROM turns WHERE id = ?`, turn).Scan(&ws); err != nil {
			if errors.Is(err, sql.ErrNoRows) {
				return fmt.Errorf("wsm: turn %s: %w", turn, ErrNotFound)
			}
			return err
		}
		res, err := tx.ExecContext(ctx, `UPDATE turns SET closed_at = ?, close_kind = ? WHERE id = ?`, sqlrows.Nanos(at), int(how), turn)
		if err != nil {
			return err
		}
		if err := requireOneRow(res, fmt.Sprintf("wsm: turn %s", turn)); err != nil {
			return err
		}
		// A turn closing IS activity — a response settled — so the workspace's
		// last-activity edge advances to the close instant in the same
		// transaction.
		return bumpLastActivity(ctx, tx, ws, at)
	})
}

// Turn answers one recorded turn of a workspace whole; ErrNotFound when the
// workspace recorded no such turn.
func (s *store) Turn(ctx context.Context, id WorkspaceID, turn TurnID) (Turn, error) {
	var out Turn
	err := s.read(ctx, "daemon.wsm.turn", dlog.Context{"workspace": string(id), "turn": string(turn)}, func(ctx context.Context) error {
		t, err := scanTurn(s.q(ctx).QueryRowContext(ctx, `SELECT `+turnColumns+` FROM turns WHERE id = ? AND workspace_id = ?`, turn, id))
		if errors.Is(err, sql.ErrNoRows) {
			return fmt.Errorf("wsm: turn %s of workspace %s: %w", turn, id, ErrNotFound)
		}
		if err != nil {
			return err
		}
		out = t
		return nil
	})
	return out, err
}

// TurnCloses answers the recorded close of each named turn of one workspace
// that has one, all-or-nothing. An open turn, and a turn this workspace never
// recorded, is simply absent.
func (s *store) TurnCloses(ctx context.Context, id WorkspaceID, turns []TurnID) (map[TurnID]RecordedClose, error) {
	out := make(map[TurnID]RecordedClose, len(turns))
	if len(turns) == 0 {
		return out, nil
	}
	err := s.read(ctx, "daemon.wsm.turn_closes", dlog.Context{"workspace": string(id), "turns": len(turns)}, func(ctx context.Context) error {
		for _, turn := range turns {
			t, err := scanTurn(s.q(ctx).QueryRowContext(ctx, `SELECT `+turnColumns+` FROM turns WHERE id = ? AND workspace_id = ?`, turn, id))
			if errors.Is(err, sql.ErrNoRows) {
				continue
			}
			if err != nil {
				return err
			}
			if t.Close != nil {
				out[turn] = RecordedClose{How: *t.Close, At: *t.ClosedAt}
			}
		}
		return nil
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// TurnAddresses answers the recorded output address of each named turn of one
// workspace, all-or-nothing. A recorded turn whose output went to the root feed
// answers nil; a turn this workspace never recorded is absent.
func (s *store) TurnAddresses(ctx context.Context, id WorkspaceID, turns []TurnID) (map[TurnID]*OutputAddress, error) {
	return turnFacts(ctx, s, "daemon.wsm.turn_addresses", id, turns, func(t Turn) (*OutputAddress, bool) {
		return t.Address, true
	})
}

// turnFacts answers one fact of each named turn of workspace ID, read under
// operation OP, all-or-nothing: PICK says what the fact is and whether the turn
// has one. A turn with none, or one this workspace never recorded, is absent
// from the answer. It is the one body every per-turn replay read shares
// (TurnAddresses, TurnMirrors, TurnSenders).
func turnFacts[T any](ctx context.Context, s *store, op string, id WorkspaceID, turns []TurnID, pick func(Turn) (T, bool)) (map[TurnID]T, error) {
	out := make(map[TurnID]T, len(turns))
	if len(turns) == 0 {
		return out, nil
	}
	err := s.read(ctx, op, dlog.Context{"workspace": string(id), "turns": len(turns)}, func(ctx context.Context) error {
		for _, turn := range turns {
			t, err := scanTurn(s.q(ctx).QueryRowContext(ctx, `SELECT `+turnColumns+` FROM turns WHERE id = ? AND workspace_id = ?`, turn, id))
			if errors.Is(err, sql.ErrNoRows) {
				continue
			}
			if err != nil {
				return err
			}
			if fact, ok := pick(t); ok {
				out[turn] = fact
			}
		}
		return nil
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// RecordedTurns answers which of the named turns this workspace RECORDED,
// open or closed, all-or-nothing. A turn another workspace recorded, and a
// turn no workspace ever recorded, is simply absent.
//
// It is the durable statement of "this workspace opened this turn": every turn
// the daemon delivers is recorded against its workspace before it is
// delivered, so a turn stamp the answer names is the workspace's own work, and
// one it omits is a turn the workspace never ran (a fork's inherited past).
func (s *store) RecordedTurns(ctx context.Context, id WorkspaceID, turns []TurnID) (map[TurnID]bool, error) {
	out := make(map[TurnID]bool, len(turns))
	if len(turns) == 0 {
		return out, nil
	}
	err := s.read(ctx, "daemon.wsm.recorded_turns", dlog.Context{"workspace": string(id), "turns": len(turns)}, func(ctx context.Context) error {
		for _, turn := range turns {
			var one int
			err := s.q(ctx).QueryRowContext(ctx, `SELECT 1 FROM turns WHERE id = ? AND workspace_id = ?`, turn, id).Scan(&one)
			if errors.Is(err, sql.ErrNoRows) {
				continue
			}
			if err != nil {
				return err
			}
			out[turn] = true
		}
		return nil
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// OpenTurns loads a workspace's turns that have no terminal, all-or-nothing.
func (s *store) OpenTurns(ctx context.Context, id WorkspaceID) ([]Turn, error) {
	var out []Turn
	err := s.read(ctx, "daemon.wsm.open_turns", dlog.Context{"workspace": string(id)}, func(ctx context.Context) error {
		loaded, err := openTurns(ctx, s.q(ctx), id)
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

// HasTurns reports whether a workspace has EVER recorded a turn.
//
// IT IS DELIBERATELY KEYED ON THE WORKSPACE, because that is how the turns
// table is keyed: no turn row names the vendor conversation it belonged to. So
// the answer is "this workspace has been engaged", not "this conversation
// has", and a workspace that rotated conversations answers TRUE for a freshly
// minted id that never took a turn. That direction is the safe one — its
// caller reads a true as "cannot prove this conversation was never engaged"
// and stays loud — and a caller must never read a true as proof of engagement
// of one particular conversation.
func (s *store) HasTurns(ctx context.Context, id WorkspaceID) (bool, error) {
	var has bool
	err := s.read(ctx, "daemon.wsm.has_turns", dlog.Context{"workspace": string(id)}, func(ctx context.Context) error {
		var one int
		err := s.q(ctx).QueryRowContext(ctx, `SELECT 1 FROM turns WHERE workspace_id = ? LIMIT 1`, id).Scan(&one)
		if errors.Is(err, sql.ErrNoRows) {
			has = false
			return nil
		}
		if err != nil {
			return err
		}
		has = true
		return nil
	})
	if err != nil {
		return false, err
	}
	return has, nil
}

// openTurns loads the turns with no terminal, all-or-nothing.
func openTurns(ctx context.Context, q sqlrows.Querier, id WorkspaceID) ([]Turn, error) {
	return sqlrows.ListRows(ctx, q, `SELECT `+turnColumns+` FROM turns WHERE workspace_id = ? AND closed_at IS NULL ORDER BY started_at, id`, scanTurn, id)
}

// ClaimIdempotencyKey binds a client's key to a turn, in ONE transaction that
// both reads what stands on the key and decides it.
//
// A DUPLICATE IS ONLY EVER A SUBMISSION THE QUEUE ACCEPTED. A key claimed for
// a submission that never reached acceptance -- its queue call hung, errored,
// was cancelled, or its process died between the claim and the acceptance --
// is not a turn anybody delivered, and refusing its retry is how a prompt was
// lost (2026-09-27: three prompts claimed, never delivered, re-driven under the
// same keys after a respawn, refused, and dropped by the client).
//
// So the claim answers one of three standings:
//
//   - no row: the key is bound to the offered turn, unaccepted (ClaimMinted);
//   - an ACCEPTED row: the accepted turn, and nothing is bound (ClaimAccepted);
//   - an UNACCEPTED row: the retry is re-driven under the turn the claim was
//     ALREADY bound to (ClaimRedriven); the offered turn is never used.
//
// THE RETRY KEEPS THE ORIGINAL TURN ID. The one window the stamp cannot close
// is a process death after the shim accepted the turn and before the stamp
// committed; the shim answers a repeated start of a turn id it already
// accepted as a no-op, so re-driving under the SAME id is what makes that
// window deliver once. A fresh id would be a second turn the shim cannot
// recognize.
//
// DURABLE EVIDENCE THE QUEUE TOOK IT MAKES AN UNSTAMPED CLAIM ACCEPTED, and
// the stamp is written here, in the same transaction as the read, so the
// evidence and the claim cannot disagree afterwards:
//
//   - a row in held_prompts under the claimed turn: the hold is the queue's
//     acceptance record, never deleted (only tombstoned);
//   - the claimed turn's row closed by a vendor terminal (completed, failed,
//     killed): only a turn the shim accepted ever ends through one.
//
// A turn row closed as ORPHANED or AGENT-DIED is no such evidence -- a boot,
// an adoption or a dying shim writes those closes for a turn nobody saw end,
// accepted or not -- so it is REOPENED here (its close cleared) before the
// retry re-drives it: the turn is about to run again under the same id, and a
// row reading closed would hide it from every open-turn read. An open turn row
// is re-driven as it stands; the queue answers a submission whose turn is
// already in flight without delivering it again.
//
// The claim lives in its own table rather than on the turn row because a key is
// claimed at submission, before the turn row exists.
func (s *store) ClaimIdempotencyKey(ctx context.Context, id WorkspaceID, key string, turn TurnID) (IdempotencyClaim, error) {
	const op = "daemon.wsm.claim_idempotency_key"
	fields := dlog.Context{"workspace": string(id), "turn": string(turn), "idempotency_key": key}
	if key == "" {
		err := errors.New("wsm: empty idempotency key")
		s.log.Error(op, "refused an empty idempotency key", withError(fields, err))
		return IdempotencyClaim{}, err
	}
	var claim IdempotencyClaim
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var (
			claimed  TurnID
			accepted sql.NullInt64
		)
		err := tx.QueryRowContext(ctx,
			`SELECT turn_id, accepted_at FROM idempotency_keys WHERE workspace_id = ? AND idempotency_key = ?`,
			id, key).Scan(&claimed, &accepted)
		if errors.Is(err, sql.ErrNoRows) {
			_, err = tx.ExecContext(ctx,
				`INSERT INTO idempotency_keys (workspace_id, idempotency_key, turn_id, claimed_at, accepted_at) VALUES (?, ?, ?, ?, NULL)`,
				id, key, turn, sqlrows.Nanos(time.Now().UTC()))
			claim = IdempotencyClaim{Standing: ClaimMinted, Turn: turn}
			return err
		}
		if err != nil {
			return err
		}
		if accepted.Valid {
			claim = IdempotencyClaim{Standing: ClaimAccepted, Turn: claimed}
			return nil
		}
		evidence, err := acceptanceEvidence(ctx, tx, id, claimed)
		if err != nil {
			return err
		}
		if evidence != "" {
			if _, err := tx.ExecContext(ctx,
				`UPDATE idempotency_keys SET accepted_at = ? WHERE workspace_id = ? AND idempotency_key = ?`,
				sqlrows.Nanos(time.Now().UTC()), id, key); err != nil {
				return err
			}
			claim = IdempotencyClaim{Standing: ClaimAccepted, Turn: claimed, Evidence: evidence}
			return nil
		}
		reopened, err := reopenAmbiguousClose(ctx, tx, id, claimed)
		if err != nil {
			return err
		}
		if _, err := tx.ExecContext(ctx,
			`UPDATE idempotency_keys SET claimed_at = ? WHERE workspace_id = ? AND idempotency_key = ?`,
			sqlrows.Nanos(time.Now().UTC()), id, key); err != nil {
			return err
		}
		claim = IdempotencyClaim{Standing: ClaimRedriven, Turn: claimed, Reopened: reopened}
		return nil
	})
	if err != nil {
		return IdempotencyClaim{}, err
	}
	s.log.Debug(op, "claimed the idempotency key", dlog.Context{
		"workspace": string(id), "idempotency_key": key, "offered_turn": string(turn),
		"standing": claim.Standing.String(), "turn": string(claim.Turn),
		"evidence": claim.Evidence, "reopened": claim.Reopened,
	})
	return claim, nil
}

// acceptanceEvidence names the durable record proving the queue accepted the
// submission bound to turn, read in the claim's transaction; empty when there
// is none. See ClaimIdempotencyKey for what counts.
func acceptanceEvidence(ctx context.Context, tx *sql.Tx, id WorkspaceID, turn TurnID) (string, error) {
	var held int
	if err := tx.QueryRowContext(ctx,
		`SELECT count(*) FROM held_prompts WHERE turn_id = ? AND workspace_id = ?`, turn, id).Scan(&held); err != nil {
		return "", err
	}
	if held > 0 {
		return EvidenceHeld, nil
	}
	var ended int
	if err := tx.QueryRowContext(ctx,
		`SELECT count(*) FROM turns WHERE id = ? AND workspace_id = ? AND close_kind IN (?, ?, ?, ?, ?)`,
		turn, id, int(CloseCompleted), int(CloseFailed), int(CloseKilled), int(CloseFolded), int(CloseWithdrawn)).Scan(&ended); err != nil {
		return "", err
	}
	if ended > 0 {
		return EvidenceTerminal, nil
	}
	return "", nil
}

// reopenAmbiguousClose clears an orphaned or agent-died close on turn, in the
// claim's transaction, and reports whether it did. A turn row with no close,
// one closed by a vendor terminal (acceptanceEvidence answered those first),
// and a turn with no row at all are left exactly as they are.
func reopenAmbiguousClose(ctx context.Context, tx *sql.Tx, id WorkspaceID, turn TurnID) (bool, error) {
	res, err := tx.ExecContext(ctx,
		`UPDATE turns SET closed_at = NULL, close_kind = NULL WHERE id = ? AND workspace_id = ? AND close_kind IN (?, ?)`,
		turn, id, int(CloseOrphaned), int(CloseAgentDied))
	if err != nil {
		return false, err
	}
	n, err := res.RowsAffected()
	if err != nil {
		return false, err
	}
	return n == 1, nil
}

// AcceptIdempotencyKey stamps the claim on key accepted: the queue took the
// submission bound to it under turn. A key not bound to that turn -- never
// claimed, rebound by a later retry, or already accepted -- is refused, because
// stamping it would mark a DIFFERENT submission accepted than the one the
// queue took.
func (s *store) AcceptIdempotencyKey(ctx context.Context, id WorkspaceID, key string, turn TurnID) error {
	const op = "daemon.wsm.accept_idempotency_key"
	fields := dlog.Context{"workspace": string(id), "turn": string(turn), "idempotency_key": key}
	if key == "" {
		err := errors.New("wsm: empty idempotency key")
		s.log.Error(op, "refused to accept an empty idempotency key", withError(fields, err))
		return err
	}
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx,
			`UPDATE idempotency_keys SET accepted_at = ?
			 WHERE workspace_id = ? AND idempotency_key = ? AND turn_id = ? AND accepted_at IS NULL`,
			sqlrows.Nanos(time.Now().UTC()), id, key, turn)
		if err != nil {
			return err
		}
		n, err := res.RowsAffected()
		if err != nil {
			return err
		}
		if n != 1 {
			return fmt.Errorf("wsm: no unaccepted claim binds key %q to turn %q on %q", key, turn, id)
		}
		return nil
	})
	if err != nil {
		return err
	}
	s.log.Debug(op, "the idempotency claim is accepted", fields)
	return nil
}

// CloseOrphans closes every turn without a terminal in ONE transaction and
// reports what it closed. Held prompts on the workspace are left exactly as
// they are — holds survive a shutdown — and the owed resumptions are recorded
// in the same transaction, so a crash mid-teardown can never leave half the
// bookkeeping done. The workspace's idle clock is not moved: a cut is no work
// (lastwork.go).
//
// A TURN STILL OPEN HERE WAS CUT, NOT LOST (owner ruling, 2026-10-30). It was
// running when its session went away under it -- a bounce, a forced deploy, a
// crash of the daemon, the user's kill -- and none of those is the work's own
// failure. So each one closes as KILLED, which the feed draws "interrupted".
// With ResumeCut it is also recorded owed a resumption in the SAME transaction
// (owed_resumptions), which the workspace's next serving session pays with the
// "continue" prompt and deletes (ClaimResumptions); the user's own kill passes
// LeaveCut, since the user stopped that work on purpose. Closing it as orphaned drew a cut as a failed
// turn and resumed nothing, and a workspace whose shim died before writing its
// own interrupted terminal lost its work silently.
func (s *store) CloseOrphans(ctx context.Context, id WorkspaceID, at time.Time, cut OrphanCut) (OrphanReport, error) {
	var report OrphanReport
	err := s.write(ctx, "daemon.wsm.close_orphans", dlog.Context{"workspace": string(id), "at": at}, func(ctx context.Context, tx *sql.Tx) error {
		// Reading through the same all-or-nothing decoder is what makes a
		// corrupt turn row abort the whole teardown rather than close a subset.
		open, err := openTurns(ctx, tx, id)
		if err != nil {
			return err
		}
		closed := make([]TurnID, 0, len(open))
		how := make(map[TurnID]TurnClose, len(open))
		for _, t := range open {
			// A TURN WHOSE SUBMISSION WAS NEVER ACCEPTED WAS NOT CUT: the vendor
			// may never have seen its prompt, and the client's retry of that
			// prompt is what re-drives it (ClaimIdempotencyKey reopens an
			// orphaned close). It stays orphaned and owes nothing, so a
			// "continue" never stands in for a prompt the conversation lacks.
			unaccepted, err := hasUnacceptedClaim(ctx, tx, id, t.ID)
			if err != nil {
				return err
			}
			kind := CloseKilled
			if unaccepted {
				kind = CloseOrphaned
			}
			if _, err := tx.ExecContext(ctx, `UPDATE turns SET closed_at = ?, close_kind = ? WHERE id = ?`,
				sqlrows.Nanos(at), int(kind), t.ID); err != nil {
				return err
			}
			if cut == ResumeCut && !unaccepted {
				if _, err := tx.ExecContext(ctx,
					`INSERT INTO owed_resumptions (turn_id, workspace_id, interrupted_at) VALUES (?, ?, ?)
					 ON CONFLICT(turn_id) DO NOTHING`, t.ID, id, sqlrows.Nanos(at)); err != nil {
					return err
				}
			}
			closed = append(closed, t.ID)
			how[t.ID] = kind
		}
		report = OrphanReport{Turns: closed, How: how, At: at.UTC()}
		return nil
	})
	if err != nil {
		return OrphanReport{}, err
	}
	return report, nil
}

// hasUnacceptedClaim reports whether turn is bound to an idempotency claim the
// prompt queue never accepted: a submission still waiting on its retry.
func hasUnacceptedClaim(ctx context.Context, tx *sql.Tx, id WorkspaceID, turn TurnID) (bool, error) {
	var n int
	if err := tx.QueryRowContext(ctx,
		`SELECT count(*) FROM idempotency_keys WHERE workspace_id = ? AND turn_id = ? AND accepted_at IS NULL`,
		id, turn).Scan(&n); err != nil {
		return false, err
	}
	return n > 0, nil
}

// AllDisplacedTurns loads every turn still marked displaced, all-or-nothing.
//
// THE READ IS NOT RESTRICTED TO OPEN TURNS. Capturing a displaced turn ENDS
// it, and the boot before this one closes whatever the crash left open, so by
// the time a recovery reads them the records it must put back are closed. The
// mark, not the close, is what says a turn is still owed to its user.
func (s *store) AllDisplacedTurns(ctx context.Context) ([]Turn, error) {
	var out []Turn
	err := s.read(ctx, "daemon.wsm.all_displaced_turns", nil, func(ctx context.Context) error {
		loaded, err := sqlrows.ListRows(ctx, s.q(ctx), `SELECT `+turnColumns+` FROM turns WHERE displaced = 1 ORDER BY started_at, id`, scanTurn)
		out = loaded
		return err
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// ClaimDisplacedTurn takes a displaced turn exclusively: it clears the mark
// and closes the turn if it is still open, in ONE transaction, and reports
// whether this caller is the one that took it and whether it closed the turn.
//
// EXACTLY-ONCE LIVES HERE, AND IT IS THE DATABASE THAT ARBITRATES. A displaced
// record has two possible owners — the merge's own lease release and the boot
// recovery's sweep — and `WHERE displaced = 1` is what lets only one of them
// win, whatever the schedule: the loser is told false and puts nothing back. A
// turn that does not exist, or was never marked, answers false the same way,
// which is the same instruction: this caller does not own it.
//
// An already-closed turn keeps the close it has; the claim is about the mark.
// A turn still open is closed as CloseOrphaned: its capture's kill never
// produced a terminal anyone saw. The caller is the prompt queue's door, which
// draws that ending in the feed.
func (s *store) ClaimDisplacedTurn(ctx context.Context, turn TurnID, resubmittedAs TurnID, at time.Time) (DisplacedClaim, error) {
	const op = "daemon.wsm.claim_displaced_turn"
	fields := dlog.Context{"turn": string(turn), "resubmitted_as": string(resubmittedAs), "at": at}
	var claim DisplacedClaim
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var closed sql.NullInt64
		var ws WorkspaceID
		err := tx.QueryRowContext(ctx, `SELECT closed_at, workspace_id FROM turns WHERE id = ? AND displaced = 1`, turn).Scan(&closed, &ws)
		if errors.Is(err, sql.ErrNoRows) {
			return nil
		}
		if err != nil {
			return err
		}
		res, err := tx.ExecContext(ctx,
			`UPDATE turns SET displaced = 0,
			   closed_at = COALESCE(closed_at, ?),
			   close_kind = COALESCE(close_kind, ?)
			 WHERE id = ? AND displaced = 1`, sqlrows.Nanos(at), int(CloseOrphaned), turn)
		if err != nil {
			return err
		}
		if err := requireOneRow(res, fmt.Sprintf("wsm: displaced turn %s", turn)); err != nil {
			return err
		}
		claim = DisplacedClaim{Claimed: true, Closed: !closed.Valid}
		return insertSuccession(ctx, tx, TurnSuccession{Workspace: ws, Turn: turn, Kind: SuccessionResubmitted, Successor: resubmittedAs, At: at})
	})
	if err != nil {
		return DisplacedClaim{}, err
	}
	return claim, nil
}
