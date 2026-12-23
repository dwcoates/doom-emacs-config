package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"

	conversationv1 "zettel/proto/conversation/v1"

	"google.golang.org/protobuf/proto"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/promptorigin"
	"zettel/daemon/internal/sqlrows"
)

// heldPromptColumns is the one select list every held-prompt read shares, so a
// column added to the row can never be decoded by only some of them. The
// retired `accepted` column is not read: every write stores 0 so the build
// before this one, which still decodes it, never sees an acceptance it would
// refuse (see schema.go).
// The stored values of the two retired cold-gate holds: one for a prompt held
// while its session was parked at its cold gate, one for a prompt kept for the
// user after the gate's answer. Neither is written any more, and no later hold
// kind may take either number.
const (
	retiredHoldColdGate     = 4
	retiredHoldColdGateKept = 5
)

const heldPromptColumns = `turn_id, workspace_id, said, origin, target, hold_kind, hold_schedule_id,
	classification_arm, classification_reason, classification_command, classification_at,
	tombstone_kind, tombstone_at, queued_at, delivery, act_kind, act_value, coalesced, sent_by, thread_parent,
	classification_turn, sent_now_at, sent_now_waits_for`

// scanHeldPrompt decodes one held prompt all-or-nothing. This is the row the
// all-or-nothing rule was written for: a corrupt hold must never restore as a
// partial set that silently loses what a user typed. An unparseable `said`
// blob, an undeclared hold kind or classification arm, a half-written
// classification or tombstone, and an unparseable target all fail the WHOLE
// read.
func scanHeldPrompt(row interface{ Scan(...any) error }) (HeldPrompt, error) {
	var (
		h        HeldPrompt
		said     []byte
		target   sql.NullString
		holdKind sql.NullInt64
		schedule sql.NullString
		arm      sql.NullInt64
		reason   sql.NullString
		command  sql.NullInt64
		classAt  sql.NullInt64
		tombKind sql.NullString
		tombAt   sql.NullInt64
		queued   int64
		delivery int64
		actKind  sql.NullString
		actValue sql.NullString
		sentBy   sql.NullString
		parent   []byte
		judged   sql.NullString
		sentAt   sql.NullInt64
		waitsFor sql.NullString
	)
	if err := row.Scan(&h.Turn, &h.Workspace, &said, &h.Origin, &target, &holdKind, &schedule,
		&arm, &reason, &command, &classAt, &tombKind, &tombAt, &queued, &delivery,
		&actKind, &actValue, &h.Coalesced, &sentBy, &parent, &judged, &sentAt, &waitsFor); err != nil {
		return HeldPrompt{}, err
	}
	id := string(h.Turn)
	from, err := decodeSentBy("held_prompts", id, h.Origin, sentBy)
	if err != nil {
		return HeldPrompt{}, err
	}
	h.SentBy = from
	ask, err := decodeThreadAsk("held_prompts", id, parent)
	if err != nil {
		return HeldPrompt{}, err
	}
	h.Ask = ask
	// A delivery this build does not know is never read as the ordinary one: a
	// deferred prompt misread would be classified and could interject.
	h.Delivery = Delivery(delivery)
	if !h.Delivery.valid() {
		return HeldPrompt{}, &DecodeError{Table: "held_prompts", Row: id, Field: "delivery", Err: fmt.Errorf("unknown delivery %d", delivery)}
	}

	// The submission is the one fact a hold exists to preserve; an unparseable
	// blob is never read as an empty prompt.
	var decoded conversationv1.UserSaid
	if err := proto.Unmarshal(said, &decoded); err != nil {
		return HeldPrompt{}, &DecodeError{Table: "held_prompts", Row: id, Field: "said", Err: err}
	}
	h.Said = &decoded

	if target.Valid {
		ref, err := decodeRef("held_prompts", id, target.String)
		if err != nil {
			return HeldPrompt{}, err
		}
		h.Target = ref
	}
	if holdKind.Valid {
		kind := HoldKind(holdKind.Int64)
		// A PREDECESSOR BUILD MAY STILL WRITE A RETIRED COLD-GATE HOLD while it
		// drains, after the step that rewrote the standing ones (layout 265).
		// Each was a wait on the session, and reads as one.
		if holdKind.Int64 == retiredHoldColdGate || holdKind.Int64 == retiredHoldColdGateKept {
			kind = HoldReconnect
		}
		if !kind.valid() {
			return HeldPrompt{}, &DecodeError{Table: "held_prompts", Row: id, Field: "hold_kind", Err: fmt.Errorf("unknown hold kind %d", holdKind.Int64)}
		}
		h.Hold = &kind
		if schedule.Valid {
			h.ScheduleID = schedule.String
		}
		// A shutdown hold waits on a specific schedule; without it the daemon
		// could not tell which drain to resume from.
		if kind == HoldShutdown && h.ScheduleID == "" {
			return HeldPrompt{}, &DecodeError{Table: "held_prompts", Row: id, Field: "hold_schedule_id", Err: errors.New("a shutdown hold names the drain schedule it waits on")}
		}
	} else if schedule.Valid && schedule.String != "" {
		return HeldPrompt{}, &DecodeError{Table: "held_prompts", Row: id, Field: "hold_schedule_id", Err: errors.New("a schedule id without a hold kind")}
	}

	switch {
	case !arm.Valid && !reason.Valid && !command.Valid && !classAt.Valid:
	case arm.Valid && reason.Valid && command.Valid && classAt.Valid:
		verdict := ClassificationArm(arm.Int64)
		if !verdict.valid() {
			return HeldPrompt{}, &DecodeError{Table: "held_prompts", Row: id, Field: "classification_arm", Err: fmt.Errorf("unknown classification arm %d", arm.Int64)}
		}
		cmd := conversationv1.SessionCommand(command.Int64)
		if _, ok := conversationv1.SessionCommand_name[int32(command.Int64)]; !ok {
			return HeldPrompt{}, &DecodeError{Table: "held_prompts", Row: id, Field: "classification_command", Err: fmt.Errorf("unknown session command %d", command.Int64)}
		}
		h.Classification = &Classification{Arm: verdict, Reason: reason.String, Command: cmd, At: sqlrows.FromNanos(classAt.Int64), Turn: TurnID(judged.String)}
	default:
		return HeldPrompt{}, &DecodeError{Table: "held_prompts", Row: id, Field: "classification", Err: errors.New("a classification is stored whole or not at all")}
	}
	switch {
	case !tombKind.Valid && !tombAt.Valid:
	case tombKind.Valid && tombAt.Valid:
		h.Tombstone = &Tombstone{Kind: tombKind.String, At: sqlrows.FromNanos(tombAt.Int64)}
	default:
		return HeldPrompt{}, &DecodeError{Table: "held_prompts", Row: id, Field: "tombstone", Err: errors.New("a tombstone is stored whole or not at all")}
	}
	switch {
	case !actKind.Valid && !actValue.Valid:
	case actKind.Valid && actValue.Valid:
		act := &HeldAct{Kind: actKind.String, Value: actValue.String}
		if err := validateAct(act); err != nil {
			return HeldPrompt{}, &DecodeError{Table: "held_prompts", Row: id, Field: "act", Err: err}
		}
		h.Act = act
	default:
		return HeldPrompt{}, &DecodeError{Table: "held_prompts", Row: id, Field: "act", Err: errors.New("an act is stored whole or not at all")}
	}
	switch {
	case !sentAt.Valid && !waitsFor.Valid:
	case sentAt.Valid && waitsFor.Valid && waitsFor.String != "":
		h.SentNow = &SentNow{At: sqlrows.FromNanos(sentAt.Int64), WaitsFor: waitsFor.String}
	default:
		return HeldPrompt{}, &DecodeError{Table: "held_prompts", Row: id, Field: "sent_now", Err: errors.New("a sent-now mark is stored whole, with what it waits for, or not at all")}
	}
	h.QueuedAt = sqlrows.FromNanos(queued)
	return h, nil
}

// validateAct refuses an act of a kind no build declares, or one that sets
// nothing.
func validateAct(act *HeldAct) error {
	switch act.Kind {
	case ActModel, ActPermissionMode:
	default:
		return fmt.Errorf("wsm: undeclared act kind %q", act.Kind)
	}
	if act.Value == "" {
		return fmt.Errorf("wsm: a %s act names the value it sets", act.Kind)
	}
	return nil
}

// PutHeldPrompt records a parked submission. WSM is the ONE durable hold store.
// A turn already TOMBSTONED refuses a new record: a retired hold never
// resurrects, so a late writer cannot bring a delivered or dropped prompt back.
func (s *store) PutHeldPrompt(ctx context.Context, h HeldPrompt) error {
	const op = "daemon.wsm.put_held_prompt"
	fields := dlog.Context{"workspace": string(h.Workspace), "turn": string(h.Turn), "origin": h.Origin, "delivery": h.Delivery.String()}
	if h.Said == nil {
		err := errors.New("wsm: a held prompt carries what the user said")
		s.log.Error(op, "refused a held prompt with no submission", withError(fields, err))
		return err
	}
	said, err := proto.Marshal(h.Said)
	if err != nil {
		wrapped := fmt.Errorf("wsm: encode held prompt submission: %w", err)
		s.log.Error(op, "refused an unencodable held-prompt submission", withError(fields, wrapped))
		return wrapped
	}
	target, err := encodeRef(h.Target)
	if err != nil {
		s.log.Error(op, "refused an unencodable held-prompt target", withError(fields, err))
		return err
	}
	if err := validateHold(h); err != nil {
		s.log.Error(op, "refused an inconsistent hold", withError(fields, err))
		return err
	}
	if err := promptorigin.CheckSenderNamed(h.Origin, h.SentBy != nil); err != nil {
		s.log.Error(op, "refused a held prompt whose sender and origin disagree", withError(fields, err))
		return err
	}
	// A PROMPT DELIVERED ON ARRIVAL IS NEVER HELD (arrivalwaits.go): one that
	// cannot go yet waits under a named arrival wait instead.
	if promptorigin.DeliveredOnArrivalNamed(h.Origin) {
		err := fmt.Errorf("%w (origin %s)", ErrHeldOnArrival, h.Origin)
		s.log.Error(op, "refused to hold a prompt delivered on arrival", withError(fields, err))
		return err
	}
	askParent, err := encodeThreadAsk(h.Ask)
	if err != nil {
		s.log.Error(op, "refused an unencodable thread ask", withError(fields, err))
		return err
	}
	if h.Hold != nil {
		fields["hold_kind"] = h.Hold.String()
	}
	if h.ReheldFrom != nil {
		fields["reheld_from"] = string(*h.ReheldFrom)
		if err := validateSuccession(TurnSuccession{Workspace: h.Workspace, Turn: *h.ReheldFrom, Kind: SuccessionReheld, Successor: h.Turn}); err != nil {
			s.log.Error(op, "refused a hold that re-holds its own turn", withError(fields, err))
			return err
		}
	}
	if err := validateSentNow(h.SentNow); err != nil {
		s.log.Error(op, "refused a sent-now mark that names nothing it waits for", withError(fields, err))
		return err
	}
	if h.Classification != nil {
		fields["classification_arm"] = h.Classification.Arm.String()
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		if err := refuseTombstoned(ctx, tx, h.Turn); err != nil {
			return err
		}
		if h.Hold != nil && *h.Hold == HoldMerge {
			if err := bindMergeHold(ctx, tx, h.Workspace); err != nil {
				return err
			}
		}
		var holdKind, schedule any
		if h.Hold != nil {
			holdKind = int(*h.Hold)
			schedule = h.ScheduleID
		}
		var arm, reason, command, classAt, judged any
		if h.Classification != nil {
			arm, reason = int(h.Classification.Arm), h.Classification.Reason
			command, classAt = int32(h.Classification.Command), sqlrows.Nanos(h.Classification.At)
			judged = judgedTurnColumn(h.Classification.Turn)
		}
		var tombKind, tombAt any
		if h.Tombstone != nil {
			tombKind, tombAt = h.Tombstone.Kind, sqlrows.Nanos(h.Tombstone.At)
		}
		var actKind, actValue any
		if h.Act != nil {
			actKind, actValue = h.Act.Kind, h.Act.Value
		}
		sentAt, waitsFor := sentNowColumns(h.SentNow)
		_, err := tx.ExecContext(ctx,
			`INSERT INTO held_prompts (turn_id, workspace_id, said, origin, target, hold_kind, hold_schedule_id,
			   classification_arm, classification_reason, classification_command, classification_at,
			   accepted, tombstone_kind, tombstone_at, queued_at, delivery, act_kind, act_value, coalesced, sent_by,
			   thread_parent, classification_turn, sent_now_at, sent_now_waits_for)
			 VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, 0, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
			 ON CONFLICT(turn_id) DO UPDATE SET
			   workspace_id = excluded.workspace_id, said = excluded.said, origin = excluded.origin,
			   target = excluded.target, hold_kind = excluded.hold_kind,
			   hold_schedule_id = excluded.hold_schedule_id,
			   classification_arm = excluded.classification_arm,
			   classification_reason = excluded.classification_reason,
			   classification_command = excluded.classification_command,
			   classification_at = excluded.classification_at,
			   classification_turn = excluded.classification_turn,
			   accepted = 0,
			   tombstone_kind = excluded.tombstone_kind, tombstone_at = excluded.tombstone_at,
			   queued_at = excluded.queued_at, delivery = excluded.delivery,
			   act_kind = excluded.act_kind, act_value = excluded.act_value, coalesced = excluded.coalesced,
			   sent_by = excluded.sent_by, thread_parent = excluded.thread_parent,
			   sent_now_at = excluded.sent_now_at, sent_now_waits_for = excluded.sent_now_waits_for`,
			h.Turn, h.Workspace, said, h.Origin, target, holdKind, schedule,
			arm, reason, command, classAt, tombKind, tombAt, sqlrows.Nanos(h.QueuedAt), int(h.Delivery),
			actKind, actValue, h.Coalesced, sentByColumn(h.SentBy), askParent, judged, sentAt, waitsFor)
		if err != nil || h.ReheldFrom == nil {
			return err
		}
		return insertSuccession(ctx, tx, TurnSuccession{Workspace: h.Workspace, Turn: *h.ReheldFrom, Kind: SuccessionReheld, Successor: h.Turn, At: h.QueuedAt})
	})
}

// validateHold refuses the combinations the row must never carry, so the
// decoder's rules and the writer's rules are the same rules.
func validateHold(h HeldPrompt) error {
	if h.Hold != nil {
		if !h.Hold.valid() {
			return fmt.Errorf("wsm: undeclared hold kind %d", int(*h.Hold))
		}
		if *h.Hold == HoldShutdown && h.ScheduleID == "" {
			return errors.New("wsm: a shutdown hold names the drain schedule it waits on")
		}
	} else if h.ScheduleID != "" {
		return errors.New("wsm: a schedule id without a hold kind")
	}
	if !h.Delivery.valid() {
		return fmt.Errorf("wsm: undeclared delivery %d", int(h.Delivery))
	}
	if h.Act != nil {
		if err := validateAct(h.Act); err != nil {
			return err
		}
	}
	if h.Classification != nil && !h.Classification.Arm.valid() {
		return fmt.Errorf("wsm: undeclared classification arm %d", int(h.Classification.Arm))
	}
	return nil
}

// refuseTombstoned refuses any write to a retired hold. It is the one place
// resurrection is checked, so no update path can forget it.
func refuseTombstoned(ctx context.Context, tx *sql.Tx, turn TurnID) error {
	var kind sql.NullString
	err := tx.QueryRowContext(ctx, `SELECT tombstone_kind FROM held_prompts WHERE turn_id = ?`, turn).Scan(&kind)
	if errors.Is(err, sql.ErrNoRows) {
		return nil
	}
	if err != nil {
		return err
	}
	if kind.Valid {
		return fmt.Errorf("wsm: held prompt %s retired as %q: %w", turn, kind.String, ErrTombstoned)
	}
	return nil
}

// requireStandingHold refuses an update to a hold that does not exist or has
// been retired. retired is what a retired hold answers: ErrTombstoned, or
// ErrHoldRetired for the writes that run against a standing hold while a
// retirement may race them (a verdict, a hold change).
func requireStandingHold(ctx context.Context, tx *sql.Tx, turn TurnID, retired error) error {
	var kind sql.NullString
	err := tx.QueryRowContext(ctx, `SELECT tombstone_kind FROM held_prompts WHERE turn_id = ?`, turn).Scan(&kind)
	if errors.Is(err, sql.ErrNoRows) {
		return fmt.Errorf("wsm: held prompt %s: %w", turn, ErrNotFound)
	}
	if err != nil {
		return err
	}
	if kind.Valid {
		return fmt.Errorf("wsm: held prompt %s retired as %q: %w", turn, kind.String, retired)
	}
	return nil
}

// UpdateHeldPromptClassification records the classifier's verdict.
func (s *store) UpdateHeldPromptClassification(ctx context.Context, turn TurnID, c Classification) error {
	const op = "daemon.wsm.update_held_prompt_classification"
	fields := dlog.Context{"turn": string(turn), "classification_arm": c.Arm.String()}
	if !c.Arm.valid() {
		err := fmt.Errorf("wsm: undeclared classification arm %d", int(c.Arm))
		s.log.Error(op, "refused an undeclared classification arm", withError(fields, err))
		return err
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		if err := requireStandingHold(ctx, tx, turn, ErrHoldRetired); err != nil {
			return err
		}
		_, err := tx.ExecContext(ctx,
			`UPDATE held_prompts SET classification_arm = ?, classification_reason = ?, classification_command = ?, classification_at = ?,
			   classification_turn = ?, accepted = 0
			 WHERE turn_id = ?`,
			int(c.Arm), c.Reason, int32(c.Command), sqlrows.Nanos(c.At), judgedTurnColumn(c.Turn), turn)
		return err
	})
}

// heldVerdictTurnDDL is the layout-117 addition: the running turn a verdict
// judged, so the verdict ends with that turn (RetireVerdictsJudgedAgainst).
const heldVerdictTurnDDL = `
ALTER TABLE held_prompts ADD COLUMN classification_turn TEXT;
`

// retireUnjudgedVerdicts clears every standing uninterruptible verdict a build
// before layout 117 stamped: such a verdict names no turn, so no turn's end
// would ever retire it. A context cut still running is refused a release by
// the queue's own running-cut check, so nothing it guards is let through.
func retireUnjudgedVerdicts(ctx context.Context, tx *sql.Tx, log dlog.Logger) error {
	res, err := tx.ExecContext(ctx,
		`UPDATE held_prompts SET classification_arm = NULL, classification_reason = NULL, classification_command = NULL,
		   classification_at = NULL, classification_turn = NULL
		 WHERE classification_arm = ? AND tombstone_kind IS NULL`, int(ArmUninterruptibleTurn))
	if err != nil {
		return err
	}
	cleared, err := res.RowsAffected()
	if err != nil {
		return err
	}
	log.Info("daemon.wsm.open", "retired the uninterruptible verdicts stamped before they named their turn", dlog.Context{"cleared": cleared})
	return nil
}

// judgedTurnColumn is a verdict's judged turn as stored: NULL for a verdict
// that judged no particular turn.
func judgedTurnColumn(turn TurnID) any {
	if turn == "" {
		return nil
	}
	return string(turn)
}

// RetireVerdictsJudgedAgainst clears the verdict of every standing held prompt
// of workspace WS that judged TURN, the running turn that has just ended, and
// answers how many it cleared. A verdict about a running turn says nothing
// once that turn ends: kept, it refused the prompt's release for a turn
// long gone (2026-11-10: a prompt stamped behind a /compact was refused as
// "uninterruptible" seventeen minutes after the compaction ended).
func (s *store) RetireVerdictsJudgedAgainst(ctx context.Context, ws WorkspaceID, turn TurnID) (int64, error) {
	const op = "daemon.wsm.retire_verdicts_judged_against"
	fields := dlog.Context{"workspace": string(ws), "turn": string(turn)}
	var cleared int64
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx,
			`UPDATE held_prompts SET classification_arm = NULL, classification_reason = NULL, classification_command = NULL,
			   classification_at = NULL, classification_turn = NULL
			 WHERE workspace_id = ? AND classification_turn = ? AND tombstone_kind IS NULL`, ws, turn)
		if err != nil {
			return err
		}
		cleared, err = res.RowsAffected()
		return err
	})
	return cleared, err
}

// UpdateHeldPromptHold changes or clears the daemon-side condition holding a
// prompt. Clearing it is part of what makes the prompt deliverable.
//
// scheduleID is the drain schedule a HoldShutdown waits on and is required for
// that arm; it is empty for every other kind.
func (s *store) UpdateHeldPromptHold(ctx context.Context, turn TurnID, h *HoldKind, scheduleID string) error {
	const op = "daemon.wsm.update_held_prompt_hold"
	fields := dlog.Context{"turn": string(turn)}
	var kind, schedule any
	if h != nil {
		if !h.valid() {
			err := fmt.Errorf("wsm: undeclared hold kind %d", int(*h))
			s.log.Error(op, "refused an undeclared hold kind", withError(fields, err))
			return err
		}
		if *h == HoldShutdown && scheduleID == "" {
			err := errors.New("wsm: a shutdown hold names the drain schedule it waits on")
			s.log.Error(op, "refused a shutdown hold with no schedule", withError(fields, err))
			return err
		}
		kind = int(*h)
		schedule = scheduleID
		fields["hold_kind"] = h.String()
		fields["hold_schedule_id"] = scheduleID
	} else if scheduleID != "" {
		err := errors.New("wsm: a schedule id without a hold kind")
		s.log.Error(op, "refused a schedule id with no hold kind", withError(fields, err))
		return err
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		if err := requireStandingHold(ctx, tx, turn, ErrHoldRetired); err != nil {
			return err
		}
		if h != nil && *h == HoldMerge {
			var ws WorkspaceID
			if err := tx.QueryRowContext(ctx, `SELECT workspace_id FROM held_prompts WHERE turn_id = ?`, turn).Scan(&ws); err != nil {
				return err
			}
			if err := bindMergeHold(ctx, tx, ws); err != nil {
				return err
			}
		}
		_, err := tx.ExecContext(ctx, `UPDATE held_prompts SET hold_kind = ?, hold_schedule_id = ? WHERE turn_id = ?`, kind, schedule, turn)
		return err
	})
}

// TombstoneHeldPrompt retires a held prompt with its reason. A prompt already
// retired is refused, so its recorded reason is final.
func (s *store) TombstoneHeldPrompt(ctx context.Context, turn TurnID, why Tombstone) error {
	return s.TombstoneHeldPrompts(ctx, []TurnID{turn}, why)
}

// TombstoneHeldPrompts retires held prompts with one reason, all or nothing: a
// prompt already retired or unknown refuses the whole batch, so a caller that
// drops several (a rollback) never leaves some dropped and some standing.
func (s *store) TombstoneHeldPrompts(ctx context.Context, turns []TurnID, why Tombstone) error {
	fields := dlog.Context{"turns": turnStrings(turns), "tombstone_kind": why.Kind, "tombstone_at": why.At}
	return s.write(ctx, "daemon.wsm.tombstone_held_prompt", fields, func(ctx context.Context, tx *sql.Tx) error {
		if why.Kind == "" {
			return errors.New("wsm: a tombstone names its reason")
		}
		if len(turns) == 0 {
			return errors.New("wsm: a tombstone names at least one held prompt")
		}
		for _, turn := range turns {
			if err := requireStandingHold(ctx, tx, turn, ErrTombstoned); err != nil {
				return err
			}
			if _, err := tx.ExecContext(ctx, `UPDATE held_prompts SET tombstone_kind = ?, tombstone_at = ? WHERE turn_id = ?`,
				why.Kind, sqlrows.Nanos(why.At), turn); err != nil {
				return err
			}
		}
		return nil
	})
}

func turnStrings(turns []TurnID) []string {
	out := make([]string, len(turns))
	for i, turn := range turns {
		out[i] = string(turn)
	}
	return out
}

// ReplaceHeldPromptSaid replaces a standing hold's content and discards its
// verdict in one transaction: the classification columns go NULL, because the
// verdict was about the content being replaced.
// queued_at is untouched, so the hold keeps its place in the queue. A retired
// or unknown hold is refused.
func (s *store) ReplaceHeldPromptSaid(ctx context.Context, turn TurnID, said *conversationv1.UserSaid) error {
	const op = "daemon.wsm.replace_held_prompt_said"
	fields := dlog.Context{"turn": string(turn)}
	if said == nil {
		err := errors.New("wsm: a held prompt carries what the user said")
		s.log.Error(op, "refused a replacement with no submission", withError(fields, err))
		return err
	}
	blob, err := proto.Marshal(said)
	if err != nil {
		wrapped := fmt.Errorf("wsm: encode held prompt submission: %w", err)
		s.log.Error(op, "refused an unencodable replacement submission", withError(fields, wrapped))
		return wrapped
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		if err := requireStandingHold(ctx, tx, turn, ErrTombstoned); err != nil {
			return err
		}
		_, err := tx.ExecContext(ctx,
			`UPDATE held_prompts SET said = ?, classification_arm = NULL, classification_reason = NULL,
			   classification_command = NULL, classification_at = NULL, accepted = 0
			 WHERE turn_id = ?`, blob, turn)
		return err
	})
}

// CoalesceHeldPrompts folds one standing hold into another in ONE transaction:
// INTO takes the merged content and is marked coalesced, and FROM is retired
// with its tombstone. Either both land or neither does, so no reader ever sees
// the merged words beside a FROM still standing, or FROM gone with nothing
// merged. INTO keeps its queued_at, so it keeps its place in the queue.
//
// It refuses, writing nothing, when either hold is unknown or retired, when the
// two are one hold, or when they stand in different workspaces.
func (s *store) CoalesceHeldPrompts(ctx context.Context, c Coalescence) error {
	const op = "daemon.wsm.coalesce_held_prompts"
	fields := dlog.Context{
		"into_turn": string(c.Into), "from_turn": string(c.From),
		"tombstone_kind": c.Retired.Kind, "discard_verdict": c.DiscardVerdict,
	}
	if err := validateCoalescence(c); err != nil {
		s.log.Error(op, "refused an inconsistent coalescence", withError(fields, err))
		return err
	}
	blob, err := proto.Marshal(c.Said)
	if err != nil {
		wrapped := fmt.Errorf("wsm: encode the coalesced submission: %w", err)
		s.log.Error(op, "refused an unencodable coalesced submission", withError(fields, wrapped))
		return wrapped
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		if err := requireStandingHold(ctx, tx, c.Into, ErrTombstoned); err != nil {
			return err
		}
		if err := requireStandingHold(ctx, tx, c.From, ErrTombstoned); err != nil {
			return err
		}
		if err := requireSameWorkspace(ctx, tx, c.Into, c.From); err != nil {
			return err
		}
		update := `UPDATE held_prompts SET said = ?, coalesced = 1 WHERE turn_id = ?`
		if c.DiscardVerdict {
			update = `UPDATE held_prompts SET said = ?, coalesced = 1, classification_arm = NULL,
			   classification_reason = NULL, classification_command = NULL, classification_at = NULL, accepted = 0
			 WHERE turn_id = ?`
		}
		if _, err := tx.ExecContext(ctx, update, blob, c.Into); err != nil {
			return err
		}
		_, err := tx.ExecContext(ctx, `UPDATE held_prompts SET tombstone_kind = ?, tombstone_at = ? WHERE turn_id = ?`,
			c.Retired.Kind, sqlrows.Nanos(c.Retired.At), c.From)
		return err
	})
}

// validateCoalescence refuses the coalescences no row may record.
func validateCoalescence(c Coalescence) error {
	switch {
	case c.Said == nil:
		return errors.New("wsm: a coalescence carries the merged submission")
	case c.Into == "" || c.From == "":
		return errors.New("wsm: a coalescence names both holds")
	case c.Into == c.From:
		return fmt.Errorf("wsm: held prompt %s cannot be coalesced into itself", c.Into)
	case c.Retired.Kind == "":
		return errors.New("wsm: a coalescence names the retired hold's tombstone")
	}
	return nil
}

// requireSameWorkspace refuses a coalescence across two workspaces' queues.
func requireSameWorkspace(ctx context.Context, tx *sql.Tx, into, from TurnID) error {
	var intoWS, fromWS string
	if err := tx.QueryRowContext(ctx, `SELECT workspace_id FROM held_prompts WHERE turn_id = ?`, into).Scan(&intoWS); err != nil {
		return err
	}
	if err := tx.QueryRowContext(ctx, `SELECT workspace_id FROM held_prompts WHERE turn_id = ?`, from).Scan(&fromWS); err != nil {
		return err
	}
	if intoWS != fromWS {
		return fmt.Errorf("wsm: held prompt %s stands in %s, not in %s with %s", from, fromWS, intoWS, into)
	}
	return nil
}

// HeldPromptByTurn loads one hold by its turn, INCLUDING a retired one, so a
// caller can tell a turn nothing was ever held under from a hold that was
// delivered or dropped. The bool reports whether any row exists.
func (s *store) HeldPromptByTurn(ctx context.Context, turn TurnID) (HeldPrompt, bool, error) {
	loaded, err := s.loadHeldPrompts(ctx, "daemon.wsm.held_prompt_by_turn", dlog.Context{"turn": string(turn)},
		`SELECT `+heldPromptColumns+` FROM held_prompts WHERE turn_id = ?`, turn)
	if err != nil {
		return HeldPrompt{}, false, err
	}
	if len(loaded) == 0 {
		return HeldPrompt{}, false, nil
	}
	return loaded[0], true, nil
}

// HeldPrompts loads one workspace's STANDING holds, all-or-nothing. Retired
// holds are not standing and are not returned.
func (s *store) HeldPrompts(ctx context.Context, id WorkspaceID) ([]HeldPrompt, error) {
	return s.loadHeldPrompts(ctx, "daemon.wsm.held_prompts", dlog.Context{"workspace": string(id)},
		`SELECT `+heldPromptColumns+` FROM held_prompts WHERE workspace_id = ? AND tombstone_kind IS NULL ORDER BY queued_at, turn_id`, id)
}

// AllHeldPrompts loads every standing hold for the boot restore, all-or-nothing:
// a corrupt row fails the read and NOTHING is loaded.
func (s *store) AllHeldPrompts(ctx context.Context) ([]HeldPrompt, error) {
	return s.loadHeldPrompts(ctx, "daemon.wsm.all_held_prompts", dlog.Context{},
		`SELECT `+heldPromptColumns+` FROM held_prompts WHERE tombstone_kind IS NULL ORDER BY queued_at, turn_id`)
}

// loadHeldPrompts is the one hold-loading path, so both readers obey the same
// all-or-nothing rule: the accumulated slice is published only after every row
// decoded.
func (s *store) loadHeldPrompts(ctx context.Context, op string, fields dlog.Context, query string, args ...any) ([]HeldPrompt, error) {
	var out []HeldPrompt
	err := s.read(ctx, op, fields, func(ctx context.Context) error {
		loaded, err := sqlrows.ListRows(ctx, s.q(ctx), query, scanHeldPrompt, args...)
		out = loaded
		return err
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// heldSentNowDDL is the layout-121 addition: the user's "Send now" on a
// prompt that could not go at once, and what it waits for. The mark is
// DURABLE so a restart or a handover still sends the prompt the moment its
// blocker clears, first among what is held (promptqueue sentnow.go).
const heldSentNowDDL = `
ALTER TABLE held_prompts ADD COLUMN sent_now_at INTEGER;
ALTER TABLE held_prompts ADD COLUMN sent_now_waits_for TEXT;
`

// validateSentNow refuses a mark that does not say what it waits for: the
// card draws that sentence, and a blank one would draw a wait with no cause.
func validateSentNow(mark *SentNow) error {
	if mark != nil && mark.WaitsFor == "" {
		return errors.New("wsm: a sent-now mark says what it waits for")
	}
	return nil
}

// sentNowColumns is a sent-now mark as stored: both NULL when none stands.
func sentNowColumns(mark *SentNow) (any, any) {
	if mark == nil {
		return nil, nil
	}
	return sqlrows.Nanos(mark.At), mark.WaitsFor
}

// SetHeldPromptSentNow records MARK on the standing hold TURN, or clears the
// mark when MARK is nil. A hold retired meanwhile answers ErrHoldRetired: a
// delivery or a drop won the race, and there is nothing left to send.
func (s *store) SetHeldPromptSentNow(ctx context.Context, turn TurnID, mark *SentNow) error {
	const op = "daemon.wsm.set_held_prompt_sent_now"
	fields := dlog.Context{"turn": string(turn), "sent_now": mark != nil}
	if err := validateSentNow(mark); err != nil {
		s.log.Error(op, "refused a sent-now mark that names nothing it waits for", withError(fields, err))
		return err
	}
	sentAt, waitsFor := sentNowColumns(mark)
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		if err := requireStandingHold(ctx, tx, turn, ErrHoldRetired); err != nil {
			return err
		}
		_, err := tx.ExecContext(ctx, `UPDATE held_prompts SET sent_now_at = ?, sent_now_waits_for = ? WHERE turn_id = ?`, sentAt, waitsFor, turn)
		return err
	})
}
