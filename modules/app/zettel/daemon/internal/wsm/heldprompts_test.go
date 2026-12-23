package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"testing"
	"time"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/feedid"
)

func TestPutHeldPromptRoundTripsTheWholeSubmission(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	turn := NewTurnID()

	// Act
	if err := s.PutHeldPrompt(context.Background(), HeldPrompt{
		Workspace: ws.ID, Turn: turn, Said: said("what the user typed"), Origin: "webapp", QueuedAt: instant,
	}); err != nil {
		t.Fatalf("PutHeldPrompt: %v", err)
	}
	got, err := s.HeldPrompts(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	if len(got) != 1 {
		t.Fatalf("loaded %d holds, want 1", len(got))
	}
	if firstText(got[0].Said) != "what the user typed" {
		t.Fatalf("said = %q, want the submission verbatim", firstText(got[0].Said))
	}
	if got[0].Origin != "webapp" || !got[0].QueuedAt.Equal(instant) {
		t.Fatalf("hold = %+v, want the recorded facts", got[0])
	}
}

func TestPutHeldPromptPreservesAnAttachedImage(t *testing.T) {
	// Arrange — a text-only column would drop this block, which is why the
	// record is the whole serialized submission.
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	submission := said("look at this")
	submission.Content.Blocks = append(submission.Content.Blocks, &conversationv1.UserContentBlock{
		Block: &conversationv1.UserContentBlock_Image{Image: &conversationv1.ImageBlock{}},
	})

	// Act
	if err := s.PutHeldPrompt(context.Background(), HeldPrompt{
		Workspace: ws.ID, Turn: NewTurnID(), Said: submission, Origin: "webapp", QueuedAt: instant,
	}); err != nil {
		t.Fatalf("PutHeldPrompt: %v", err)
	}
	got, err := s.HeldPrompts(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	if n := len(got[0].Said.GetContent().GetBlocks()); n != 2 {
		t.Fatalf("restored %d blocks, want 2", n)
	}
}

func TestPutHeldPromptRefusesAMissingSubmission(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	err := s.PutHeldPrompt(context.Background(), HeldPrompt{Workspace: ws.ID, Turn: NewTurnID(), Origin: "webapp", QueuedAt: instant})

	// Assert
	if err == nil {
		t.Fatalf("PutHeldPrompt with no submission succeeded")
	}
	if !loggedOperation(log, "daemon.wsm.put_held_prompt", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
	if errors.Is(err, ErrHoldRetired) {
		t.Fatalf("PutHeldPrompt = %v, want a resurrection refusal, not an update that raced a retirement", err)
	}
}

func TestPutHeldPromptRoundTripsTheComposerTarget(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	agent := &conversationv1.AgentId{Value: "agent-7"}
	target := feedid.Ref{
		WS:   ws.ID,
		Feed: feedid.Feed{Agent: agent},
		Row:  feedid.RowKey{Kind: feedid.KindActivity, ID: "unit-1", Sub: "agent-7"},
	}

	// Act
	if err := s.PutHeldPrompt(context.Background(), HeldPrompt{
		Workspace: ws.ID, Turn: NewTurnID(), Said: said("addressed"), Origin: "bubble", Target: &target, QueuedAt: instant,
	}); err != nil {
		t.Fatalf("PutHeldPrompt: %v", err)
	}
	got, err := s.HeldPrompts(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	restored := got[0].Target
	if restored == nil || restored.Feed.Agent.GetValue() != "agent-7" || restored.Row.ID != "unit-1" || restored.Row.Sub != "agent-7" {
		t.Fatalf("target = %+v, want the addressed row", restored)
	}
}

func TestPutHeldPromptRequiresAScheduleForAShutdownHold(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)
	hold := HoldShutdown

	// Act
	err := s.PutHeldPrompt(context.Background(), HeldPrompt{
		Workspace: ws.ID, Turn: NewTurnID(), Said: said("x"), Origin: "webapp", Hold: &hold, QueuedAt: instant,
	})

	// Assert
	if err == nil {
		t.Fatalf("a shutdown hold with no schedule id succeeded")
	}
	if !loggedOperation(log, "daemon.wsm.put_held_prompt", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
}

func TestPutHeldPromptRefusesAScheduleWithNoHold(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	err := s.PutHeldPrompt(context.Background(), HeldPrompt{
		Workspace: ws.ID, Turn: NewTurnID(), Said: said("x"), Origin: "webapp", ScheduleID: "drain-1", QueuedAt: instant,
	})

	// Assert
	if err == nil {
		t.Fatalf("a schedule id with no hold kind succeeded")
	}
}

func TestPutHeldPromptRoundTripsAShutdownHold(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	hold := HoldShutdown

	// Act
	if err := s.PutHeldPrompt(context.Background(), HeldPrompt{
		Workspace: ws.ID, Turn: NewTurnID(), Said: said("x"), Origin: "webapp",
		Hold: &hold, ScheduleID: "drain-1", QueuedAt: instant,
	}); err != nil {
		t.Fatalf("PutHeldPrompt: %v", err)
	}
	got, err := s.HeldPrompts(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	if got[0].Hold == nil || *got[0].Hold != HoldShutdown || got[0].ScheduleID != "drain-1" {
		t.Fatalf("hold = %v / schedule = %q, want a shutdown hold on drain-1", got[0].Hold, got[0].ScheduleID)
	}
}

func TestPutHeldPromptRefusesAnUndeclaredHoldKind(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	hold := HoldKind(99)

	// Act
	err := s.PutHeldPrompt(context.Background(), HeldPrompt{
		Workspace: ws.ID, Turn: NewTurnID(), Said: said("x"), Origin: "webapp", Hold: &hold, QueuedAt: instant,
	})

	// Assert
	if err == nil {
		t.Fatalf("PutHeldPrompt with an undeclared hold kind succeeded")
	}
}

func TestUpdateHeldPromptClassificationRoundTripsTheVerdict(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)

	// Act
	if err := s.UpdateHeldPromptClassification(context.Background(), turn, Classification{
		Arm: ArmUninterruptibleTurn, Reason: "the running turn is a /compact", Command: conversationv1.SessionCommand_SESSION_COMMAND_COMPACT, At: instant,
	}); err != nil {
		t.Fatalf("UpdateHeldPromptClassification: %v", err)
	}
	got, err := s.HeldPrompts(context.Background(), ws.ID)

	// Assert
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	c := got[0].Classification
	if c == nil || c.Arm != ArmUninterruptibleTurn || c.Command != conversationv1.SessionCommand_SESSION_COMMAND_COMPACT {
		t.Fatalf("classification = %+v, want the uninterruptible verdict with its command", c)
	}
	if c.Reason != "the running turn is a /compact" || !c.At.Equal(instant) {
		t.Fatalf("classification = %+v, want the recorded evidence", c)
	}
}

func TestUpdateHeldPromptClassificationRefusesAnUndeclaredArm(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)

	// Act
	err := s.UpdateHeldPromptClassification(context.Background(), turn, Classification{Arm: ClassificationArm(99), At: instant})

	// Assert
	if err == nil {
		t.Fatalf("UpdateHeldPromptClassification with an undeclared arm succeeded")
	}
	if !loggedOperation(log, "daemon.wsm.update_held_prompt_classification", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
}

func TestUpdateHeldPromptHoldClearsTheCondition(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)
	starting := HoldReconnect
	if err := s.UpdateHeldPromptHold(context.Background(), turn, &starting, ""); err != nil {
		t.Fatalf("UpdateHeldPromptHold: %v", err)
	}

	// Act
	if err := s.UpdateHeldPromptHold(context.Background(), turn, nil, ""); err != nil {
		t.Fatalf("UpdateHeldPromptHold(nil): %v", err)
	}

	// Assert
	got, err := s.HeldPrompts(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	if got[0].Hold != nil {
		t.Fatalf("hold = %v after clearing, want nil", *got[0].Hold)
	}
}

func TestUpdateHeldPromptHoldRequiresAScheduleForAShutdownHold(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)
	hold := HoldShutdown

	// Act
	err := s.UpdateHeldPromptHold(context.Background(), turn, &hold, "")

	// Assert
	if err == nil {
		t.Fatalf("a shutdown hold with no schedule id succeeded")
	}
	if !loggedOperation(log, "daemon.wsm.update_held_prompt_hold", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
}

// A retired cold-gate hold a predecessor build wrote reads as the wait on the
// session it was.
func TestARetiredColdGateHoldReadsAsTheReconnectHold(t *testing.T) {
	tests := []struct {
		name   string
		stored int
	}{
		{name: "the hold at a standing gate", stored: retiredHoldColdGate},
		{name: "the prompt kept after the gate's answer", stored: retiredHoldColdGateKept},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			db, path := migratedNamesFile(t, "cold_gate_holds_wait_on_the_session")
			turn := standingHold(t, db.(*store), "ws-main")
			execRaw(t, path, fmt.Sprintf(`UPDATE held_prompts SET hold_kind = %d WHERE turn_id = '%s'`, tt.stored, turn))

			// Act
			got, err := db.HeldPrompts(context.Background(), "ws-main")

			// Assert
			if err != nil {
				t.Fatalf("HeldPrompts: %v", err)
			}
			if len(got) != 1 || got[0].Hold == nil || *got[0].Hold != HoldReconnect {
				t.Fatalf("holds = %+v, want the one reconnect hold", got)
			}
		})
	}
}

// The layout-265 step moves every row on a retired cold-gate hold to the
// reconnect hold and leaves every other hold as it stands.
func TestTheColdGateHoldsStepMovesRetiredHoldsToTheReconnectHold(t *testing.T) {
	tests := []struct {
		name   string
		stored int
		want   int
	}{
		{name: "the hold at a standing gate", stored: retiredHoldColdGate, want: int(HoldReconnect)},
		{name: "the prompt kept after the gate's answer", stored: retiredHoldColdGateKept, want: int(HoldReconnect)},
		{name: "a merge's hold", stored: int(HoldMerge), want: int(HoldMerge)},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			_, path := migratedNamesFile(t, "cold_gate_holds_wait_on_the_session",
				fmt.Sprintf(`INSERT INTO held_prompts (turn_id, workspace_id, said, origin, hold_kind, accepted, queued_at)
					VALUES ('turn-1', 'ws-main', '{}', 'PROMPT_ORIGIN_USER_SENT', %d, 0, 1)`, tt.stored))

			// Assert
			if got := rawScalar[int](t, path, `SELECT hold_kind FROM held_prompts WHERE turn_id = 'turn-1'`); got != tt.want {
				t.Fatalf("hold_kind = %d, want %d", got, tt.want)
			}
		})
	}
}

func TestTheColdGateHoldsStepIsAdditive(t *testing.T) {
	// Act
	m := migrationTo(t, stepNamed(t, "cold_gate_holds_wait_on_the_session"))

	// Assert
	if m.Kind != MigrationAdditive {
		t.Fatalf("the step is %v, want additive: the previous build reads the reconnect hold", m.Kind)
	}
}

func TestUpdateHeldPromptHoldRefusesAnUnknownPrompt(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	hold := HoldBuildRefresh

	// Act
	err := s.UpdateHeldPromptHold(context.Background(), TurnID("absent"), &hold, "")

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("UpdateHeldPromptHold = %v, want ErrNotFound", err)
	}
}

func TestTombstoneHeldPromptRetiresTheHold(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)

	// Act
	if err := s.TombstoneHeldPrompt(context.Background(), turn, Tombstone{Kind: "delivered", At: instant}); err != nil {
		t.Fatalf("TombstoneHeldPrompt: %v", err)
	}

	// Assert
	got, err := s.HeldPrompts(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	if len(got) != 0 {
		t.Fatalf("a retired hold is still standing: %+v", got)
	}
}

func TestTombstoneHeldPromptPreventsResurrection(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)
	if err := s.TombstoneHeldPrompt(context.Background(), turn, Tombstone{Kind: "dropped", At: instant}); err != nil {
		t.Fatalf("TombstoneHeldPrompt: %v", err)
	}

	// Act
	err := s.PutHeldPrompt(context.Background(), HeldPrompt{
		Workspace: ws.ID, Turn: turn, Said: said("back from the dead"), Origin: "webapp", QueuedAt: instant,
	})

	// Assert
	if !errors.Is(err, ErrTombstoned) {
		t.Fatalf("PutHeldPrompt on a retired hold = %v, want ErrTombstoned", err)
	}
	if !loggedOperation(log, "daemon.wsm.put_held_prompt", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
}

func TestTombstoneHeldPromptRefusesARetiredHold(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)
	if err := s.TombstoneHeldPrompt(context.Background(), turn, Tombstone{Kind: "delivered", At: instant}); err != nil {
		t.Fatalf("TombstoneHeldPrompt: %v", err)
	}

	// Act
	err := s.TombstoneHeldPrompt(context.Background(), turn, Tombstone{Kind: "dropped", At: instant})

	// Assert
	if !errors.Is(err, ErrTombstoned) {
		t.Fatalf("TombstoneHeldPrompt = %v, want ErrTombstoned", err)
	}
}

func TestUpdateHeldPromptClassificationRefusesARetiredHold(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)
	if err := s.TombstoneHeldPrompt(context.Background(), turn, Tombstone{Kind: "delivered", At: instant}); err != nil {
		t.Fatalf("TombstoneHeldPrompt: %v", err)
	}

	// Act
	err := s.UpdateHeldPromptClassification(context.Background(), turn, Classification{Arm: ArmInterject, At: instant})

	// Assert
	if !errors.Is(err, ErrTombstoned) {
		t.Fatalf("UpdateHeldPromptClassification = %v, want ErrTombstoned", err)
	}
}

func TestAnUpdateRacingARetirementIsATypedRefusalAtDebug(t *testing.T) {
	kind := HoldReconnect
	tests := []struct {
		name   string
		op     string
		update func(s DB, turn TurnID) error
	}{
		{name: "a verdict", op: "daemon.wsm.update_held_prompt_classification", update: func(s DB, turn TurnID) error {
			return s.UpdateHeldPromptClassification(context.Background(), turn, Classification{Arm: ArmInterject, At: instant})
		}},
		{name: "a hold change", op: "daemon.wsm.update_held_prompt_hold", update: func(s DB, turn TurnID) error {
			return s.UpdateHeldPromptHold(context.Background(), turn, &kind, "")
		}},
		{name: "a sent-now mark", op: "daemon.wsm.set_held_prompt_sent_now", update: func(s DB, turn TurnID) error {
			return s.SetHeldPromptSentNow(context.Background(), turn, &SentNow{At: instant, WaitsFor: "the bounce"})
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)
			ws := testWorkspace(t, s)
			turn := standingHold(t, s, ws.ID)
			if err := s.TombstoneHeldPrompt(context.Background(), turn, Tombstone{Kind: "dropped", At: instant}); err != nil {
				t.Fatalf("TombstoneHeldPrompt: %v", err)
			}

			// Act
			err := tt.update(s, turn)

			// Assert
			if !errors.Is(err, ErrHoldRetired) || !errors.Is(err, ErrTombstoned) {
				t.Fatalf("update = %v, want ErrHoldRetired, which is an ErrTombstoned", err)
			}
			if loggedOperation(log, tt.op, "error") || !loggedOperation(log, tt.op, "debug") {
				t.Fatalf("records = %v, want the raced update at debug and no error", log.Records())
			}
		})
	}
}

func TestAllHeldPromptsLoadsEveryWorkspacesHolds(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	first := testWorkspace(t, s)
	second := testWorkspace(t, s)
	standingHold(t, s, first.ID)
	standingHold(t, s, second.ID)

	// Act
	got, err := s.AllHeldPrompts(context.Background())

	// Assert
	if err != nil {
		t.Fatalf("AllHeldPrompts: %v", err)
	}
	if len(got) != 2 {
		t.Fatalf("loaded %d holds, want 2", len(got))
	}
}

func TestAllHeldPromptsLoadsNothingWhenOneRowIsCorrupt(t *testing.T) {
	// Arrange — the all-or-nothing hold restore: one bad row must lose no other
	// user's typing silently, so the whole read fails.
	s, log := testStore(t)
	ws := testWorkspace(t, s)
	standingHold(t, s, ws.ID)
	broken := standingHold(t, s, ws.ID)
	corrupt(t, s, `UPDATE held_prompts SET hold_kind = 99 WHERE turn_id = ?`, broken)

	// Act
	got, err := s.AllHeldPrompts(context.Background())

	// Assert
	var refusal *DecodeError
	if !errors.As(err, &refusal) || refusal.Table != "held_prompts" || refusal.Field != "hold_kind" {
		t.Fatalf("AllHeldPrompts = %v, want a *DecodeError naming held_prompts.hold_kind", err)
	}
	if got != nil {
		t.Fatalf("loaded %d holds alongside the refusal, want none", len(got))
	}
	if !loggedOperation(log, "daemon.wsm.all_held_prompts", "error") {
		t.Fatalf("the decode failure was not logged at error: %v", log.Records())
	}
}

func TestHeldPromptsFailsWholeOnAnUnparseableSubmission(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	broken := standingHold(t, s, ws.ID)
	corrupt(t, s, `UPDATE held_prompts SET said = ? WHERE turn_id = ?`, []byte{0xff, 0xff, 0xff}, broken)

	// Act
	got, err := s.HeldPrompts(context.Background(), ws.ID)

	// Assert
	var refusal *DecodeError
	if !errors.As(err, &refusal) || refusal.Table != "held_prompts" || refusal.Field != "said" {
		t.Fatalf("HeldPrompts = %v, want a *DecodeError naming held_prompts.said", err)
	}
	if got != nil {
		t.Fatalf("loaded %d holds alongside the refusal, want none", len(got))
	}
}

func TestHeldPromptsFailsWholeOnAHalfWrittenClassification(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	broken := standingHold(t, s, ws.ID)
	corrupt(t, s, `UPDATE held_prompts SET classification_arm = 1 WHERE turn_id = ?`, broken)

	// Act
	_, err := s.HeldPrompts(context.Background(), ws.ID)

	// Assert
	var refusal *DecodeError
	if !errors.As(err, &refusal) || refusal.Field != "classification" {
		t.Fatalf("HeldPrompts = %v, want a *DecodeError naming held_prompts.classification", err)
	}
}

func TestHeldPromptsFailsWholeOnAnUndeclaredClassificationArm(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	broken := standingHold(t, s, ws.ID)
	if err := s.UpdateHeldPromptClassification(context.Background(), broken, Classification{Arm: ArmInterject, At: instant}); err != nil {
		t.Fatalf("UpdateHeldPromptClassification: %v", err)
	}
	corrupt(t, s, `UPDATE held_prompts SET classification_arm = 99 WHERE turn_id = ?`, broken)

	// Act
	_, err := s.HeldPrompts(context.Background(), ws.ID)

	// Assert
	var refusal *DecodeError
	if !errors.As(err, &refusal) || refusal.Field != "classification_arm" {
		t.Fatalf("HeldPrompts = %v, want a *DecodeError naming held_prompts.classification_arm", err)
	}
}

func TestHeldPromptsFailsWholeOnAnUnknownSessionCommand(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	broken := standingHold(t, s, ws.ID)
	if err := s.UpdateHeldPromptClassification(context.Background(), broken, Classification{Arm: ArmUninterruptibleTurn, At: instant}); err != nil {
		t.Fatalf("UpdateHeldPromptClassification: %v", err)
	}
	corrupt(t, s, `UPDATE held_prompts SET classification_command = 9999 WHERE turn_id = ?`, broken)

	// Act
	_, err := s.HeldPrompts(context.Background(), ws.ID)

	// Assert
	var refusal *DecodeError
	if !errors.As(err, &refusal) || refusal.Field != "classification_command" {
		t.Fatalf("HeldPrompts = %v, want a *DecodeError naming held_prompts.classification_command", err)
	}
}

func TestHeldPromptsFailsWholeOnAShutdownHoldWithNoSchedule(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	broken := standingHold(t, s, ws.ID)
	corrupt(t, s, `UPDATE held_prompts SET hold_kind = ?, hold_schedule_id = '' WHERE turn_id = ?`, int(HoldShutdown), broken)

	// Act
	_, err := s.HeldPrompts(context.Background(), ws.ID)

	// Assert
	var refusal *DecodeError
	if !errors.As(err, &refusal) || refusal.Field != "hold_schedule_id" {
		t.Fatalf("HeldPrompts = %v, want a *DecodeError naming held_prompts.hold_schedule_id", err)
	}
}

func TestHeldPromptsFailsWholeOnAnUnknownTargetRowKind(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	broken := standingHold(t, s, ws.ID)
	corrupt(t, s, `UPDATE held_prompts SET target = ? WHERE turn_id = ?`,
		`{"ws":"x","feed":{"root":true},"row":{"kind":"invented","id":"1"}}`, broken)

	// Act
	_, err := s.HeldPrompts(context.Background(), ws.ID)

	// Assert
	var refusal *DecodeError
	if !errors.As(err, &refusal) || refusal.Field != "row_kind" {
		t.Fatalf("HeldPrompts = %v, want a *DecodeError naming the row kind", err)
	}
}

func TestForgetDeletesAWorkspacesHolds(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	standingHold(t, s, ws.ID)

	// Act
	if _, err := s.Forget(context.Background(), ws.ID); err != nil {
		t.Fatalf("Forget: %v", err)
	}

	// Assert
	if n := scalar[int](t, s, `SELECT count(*) FROM held_prompts WHERE workspace_id = ?`, ws.ID); n != 0 {
		t.Fatalf("%d holds survived the nuke, want none", n)
	}
}

// standingHold records one unjudged, unretired hold and returns its turn.
func standingHold(t *testing.T, s *store, ws WorkspaceID) TurnID {
	t.Helper()
	turn := NewTurnID()
	if err := s.PutHeldPrompt(context.Background(), HeldPrompt{
		Workspace: ws, Turn: turn, Said: said("held"), Origin: "webapp", QueuedAt: instant,
	}); err != nil {
		t.Fatalf("PutHeldPrompt: %v", err)
	}
	return turn
}

func TestReplaceHeldPromptSaidReplacesTheContent(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)

	// Act
	if err := s.ReplaceHeldPromptSaid(context.Background(), turn, said("the edited words")); err != nil {
		t.Fatalf("ReplaceHeldPromptSaid: %v", err)
	}

	// Assert
	got, err := s.HeldPrompts(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	if firstText(got[0].Said) != "the edited words" {
		t.Fatalf("said = %q, want the replacement", firstText(got[0].Said))
	}
}

func TestReplaceHeldPromptSaidKeepsTheQueuePosition(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)

	// Act
	if err := s.ReplaceHeldPromptSaid(context.Background(), turn, said("the edited words")); err != nil {
		t.Fatalf("ReplaceHeldPromptSaid: %v", err)
	}

	// Assert
	got, err := s.HeldPrompts(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	if !got[0].QueuedAt.Equal(instant) {
		t.Fatalf("queued_at = %v, want the original %v", got[0].QueuedAt, instant)
	}
}

func TestReplaceHeldPromptSaidDiscardsTheVerdict(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)
	if err := s.UpdateHeldPromptClassification(context.Background(), turn, Classification{Arm: ArmHoldForTurnEnd, At: instant}); err != nil {
		t.Fatalf("UpdateHeldPromptClassification: %v", err)
	}

	// Act
	if err := s.ReplaceHeldPromptSaid(context.Background(), turn, said("the edited words")); err != nil {
		t.Fatalf("ReplaceHeldPromptSaid: %v", err)
	}

	// Assert
	got, err := s.HeldPrompts(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	if got[0].Classification != nil {
		t.Fatalf("hold = %+v, want the verdict discarded", got[0])
	}
}

func TestReplaceHeldPromptSaidRefusesARetiredHold(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)
	if err := s.TombstoneHeldPrompt(context.Background(), turn, Tombstone{Kind: "delivered", At: instant}); err != nil {
		t.Fatalf("TombstoneHeldPrompt: %v", err)
	}

	// Act
	err := s.ReplaceHeldPromptSaid(context.Background(), turn, said("too late"))

	// Assert
	if !errors.Is(err, ErrTombstoned) {
		t.Fatalf("ReplaceHeldPromptSaid = %v, want ErrTombstoned", err)
	}
	if !loggedOperation(log, "daemon.wsm.replace_held_prompt_said", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
}

func TestReplaceHeldPromptSaidRefusesAMissingSubmission(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)

	// Act
	err := s.ReplaceHeldPromptSaid(context.Background(), turn, nil)

	// Assert
	if err == nil {
		t.Fatalf("ReplaceHeldPromptSaid(nil) succeeded, want a refusal")
	}
	if !loggedOperation(log, "daemon.wsm.replace_held_prompt_said", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
}

func TestHeldPromptByTurnFindsAStandingHold(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)

	// Act
	got, ok, err := s.HeldPromptByTurn(context.Background(), turn)

	// Assert
	if err != nil || !ok {
		t.Fatalf("HeldPromptByTurn = (%v, %v), want the hold", ok, err)
	}
	if got.Turn != turn || got.Tombstone != nil {
		t.Fatalf("hold = %+v, want the standing hold", got)
	}
}

func TestHeldPromptByTurnFindsARetiredHold(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)
	if err := s.TombstoneHeldPrompt(context.Background(), turn, Tombstone{Kind: "dropped", At: instant}); err != nil {
		t.Fatalf("TombstoneHeldPrompt: %v", err)
	}

	// Act
	got, ok, err := s.HeldPromptByTurn(context.Background(), turn)

	// Assert
	if err != nil || !ok {
		t.Fatalf("HeldPromptByTurn = (%v, %v), want the retired hold", ok, err)
	}
	if got.Tombstone == nil || got.Tombstone.Kind != "dropped" {
		t.Fatalf("tombstone = %+v, want the dropped retirement", got.Tombstone)
	}
}

func TestHeldPromptByTurnReportsAnUnknownTurn(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	testWorkspace(t, s)

	// Act
	_, ok, err := s.HeldPromptByTurn(context.Background(), NewTurnID())

	// Assert
	if err != nil || ok {
		t.Fatalf("HeldPromptByTurn = (%v, %v), want not found and no error", ok, err)
	}
}

func TestPutHeldPromptRoundTripsTheDelivery(t *testing.T) {
	tests := []struct {
		name     string
		delivery Delivery
	}{
		{name: "an ordinary prompt", delivery: DeliveryOrdinary},
		{name: "a deferred prompt", delivery: DeliveryDeferred},
		{name: "a prompt sent now", delivery: DeliveryNow},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)

			// Act
			if err := s.PutHeldPrompt(context.Background(), HeldPrompt{
				Workspace: ws.ID, Turn: NewTurnID(), Said: said("x"), Origin: "webapp", QueuedAt: instant, Delivery: tc.delivery,
			}); err != nil {
				t.Fatalf("PutHeldPrompt: %v", err)
			}
			got, err := s.HeldPrompts(context.Background(), ws.ID)

			// Assert
			if err != nil || len(got) != 1 || got[0].Delivery != tc.delivery {
				t.Fatalf("HeldPrompts = (%+v, %v), want one hold delivered %s", got, err, tc.delivery)
			}
		})
	}
}

func TestPutHeldPromptRefusesAnUndeclaredDelivery(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	err := s.PutHeldPrompt(context.Background(), HeldPrompt{
		Workspace: ws.ID, Turn: NewTurnID(), Said: said("x"), Origin: "webapp", QueuedAt: instant, Delivery: Delivery(99),
	})

	// Assert
	if err == nil {
		t.Fatalf("PutHeldPrompt with an undeclared delivery succeeded")
	}
}

func TestAHeldPromptWithAnUnknownDeliveryIsNeverReadAsOrdinary(t *testing.T) {
	// Arrange — a deferred prompt misread as ordinary would be classified and
	// could interject, so the whole read fails instead.
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	broken := standingHold(t, s, ws.ID)
	corrupt(t, s, `UPDATE held_prompts SET delivery = 99 WHERE turn_id = ?`, broken)

	// Act
	_, err := s.AllHeldPrompts(context.Background())

	// Assert
	var refusal *DecodeError
	if !errors.As(err, &refusal) || refusal.Field != "delivery" {
		t.Fatalf("AllHeldPrompts = %v, want a *DecodeError naming held_prompts.delivery", err)
	}
}

func TestPutHeldPromptRoundTripsAHeldAct(t *testing.T) {
	tests := []struct {
		name string
		act  HeldAct
	}{
		{name: "a model change", act: HeldAct{Kind: ActModel, Value: "claude-opus-5-5"}},
		{name: "a permission-mode change", act: HeldAct{Kind: ActPermissionMode, Value: "plan"}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			act := tc.act

			// Act
			if err := s.PutHeldPrompt(context.Background(), HeldPrompt{
				Workspace: ws.ID, Turn: NewTurnID(), Said: said("/model x"), Origin: "webapp", QueuedAt: instant, Act: &act,
			}); err != nil {
				t.Fatalf("PutHeldPrompt: %v", err)
			}
			got, err := s.HeldPrompts(context.Background(), ws.ID)

			// Assert
			if err != nil || len(got) != 1 || got[0].Act == nil || *got[0].Act != tc.act {
				t.Fatalf("HeldPrompts = (%+v, %v), want one hold carrying %+v", got, err, tc.act)
			}
		})
	}
}

func TestPutHeldPromptRoundTripsAPromptAsNoAct(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	standingHold(t, s, ws.ID)

	// Act
	got, err := s.HeldPrompts(context.Background(), ws.ID)

	// Assert
	if err != nil || len(got) != 1 || got[0].Act != nil || got[0].Coalesced {
		t.Fatalf("HeldPrompts = (%+v, %v), want one uncoalesced prompt with no act", got, err)
	}
}

func TestPutHeldPromptRoundTripsTheCoalescedMark(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	if err := s.PutHeldPrompt(context.Background(), HeldPrompt{
		Workspace: ws.ID, Turn: NewTurnID(), Said: said("a\n\nb"), Origin: "webapp", QueuedAt: instant, Coalesced: true,
	}); err != nil {
		t.Fatalf("PutHeldPrompt: %v", err)
	}
	got, err := s.HeldPrompts(context.Background(), ws.ID)

	// Assert
	if err != nil || len(got) != 1 || !got[0].Coalesced {
		t.Fatalf("HeldPrompts = (%+v, %v), want one coalesced hold", got, err)
	}
}

func TestPutHeldPromptRefusesAMalformedAct(t *testing.T) {
	tests := []struct {
		name string
		act  HeldAct
	}{
		{name: "an undeclared kind", act: HeldAct{Kind: "theme", Value: "dark"}},
		{name: "no value", act: HeldAct{Kind: ActModel}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			act := tc.act

			// Act
			err := s.PutHeldPrompt(context.Background(), HeldPrompt{
				Workspace: ws.ID, Turn: NewTurnID(), Said: said("x"), Origin: "webapp", QueuedAt: instant, Act: &act,
			})

			// Assert
			if err == nil {
				t.Fatalf("PutHeldPrompt with %s succeeded", tc.name)
			}
		})
	}
}

func TestHeldPromptsFailsWholeOnAHalfWrittenAct(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	broken := standingHold(t, s, ws.ID)
	corrupt(t, s, `UPDATE held_prompts SET act_kind = 'model' WHERE turn_id = ?`, broken)

	// Act
	_, err := s.AllHeldPrompts(context.Background())

	// Assert
	var refusal *DecodeError
	if !errors.As(err, &refusal) || refusal.Field != "act" {
		t.Fatalf("AllHeldPrompts = %v, want a *DecodeError naming held_prompts.act", err)
	}
}

func TestHeldPromptsFailsWholeOnAnUndeclaredActKind(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	broken := standingHold(t, s, ws.ID)
	corrupt(t, s, `UPDATE held_prompts SET act_kind = 'theme', act_value = 'dark' WHERE turn_id = ?`, broken)

	// Act
	_, err := s.AllHeldPrompts(context.Background())

	// Assert
	var refusal *DecodeError
	if !errors.As(err, &refusal) || refusal.Field != "act" {
		t.Fatalf("AllHeldPrompts = %v, want a *DecodeError naming held_prompts.act", err)
	}
}

func TestUpdateHeldPromptClassificationRoundTripsAfterToolCall(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	err := s.PutHeldPrompt(context.Background(), HeldPrompt{
		Workspace: ws.ID, Turn: NewTurnID(), Said: said("x"), Origin: "webapp", QueuedAt: instant,
		Classification: &Classification{Arm: ArmAfterToolCall, Reason: "adds a constraint", At: instant},
	})
	got, readErr := s.HeldPrompts(context.Background(), ws.ID)

	// Assert
	if err != nil || readErr != nil || len(got) != 1 || got[0].Classification.Arm != ArmAfterToolCall {
		t.Fatalf("HeldPrompts = (%+v, %v / %v), want an after_tool_call verdict", got, err, readErr)
	}
}

// coalescePair records two standing holds in one workspace, the first queued
// ahead of the second, and returns their turns.
func coalescePair(t *testing.T, s *store, ws WorkspaceID) (into, from TurnID) {
	t.Helper()
	into, from = NewTurnID(), NewTurnID()
	for i, turn := range []TurnID{into, from} {
		if err := s.PutHeldPrompt(context.Background(), HeldPrompt{
			Workspace: ws, Turn: turn, Said: said(string(turn)), Origin: "webapp", QueuedAt: instant.Add(time.Duration(i) * time.Second),
		}); err != nil {
			t.Fatalf("PutHeldPrompt: %v", err)
		}
	}
	return into, from
}

// holdForTurnEndVerdict stamps TURN with a hold_for_turn_end verdict, the one
// a coalescence either keeps or discards.
func holdForTurnEndVerdict(t *testing.T, s *store, turn TurnID) {
	t.Helper()
	if err := s.UpdateHeldPromptClassification(context.Background(), turn, Classification{Arm: ArmHoldForTurnEnd, Reason: "waits", At: instant}); err != nil {
		t.Fatalf("UpdateHeldPromptClassification: %v", err)
	}
}

// heldRow loads one hold, retired or not, failing the test when it is absent.
func heldRow(t *testing.T, s *store, turn TurnID) HeldPrompt {
	t.Helper()
	got, ok, err := s.HeldPromptByTurn(context.Background(), turn)
	if err != nil || !ok {
		t.Fatalf("HeldPromptByTurn(%s) = (%v, %v), want the hold", turn, ok, err)
	}
	return got
}

func TestCoalesceHeldPromptsMergesIntoTheEntryAndRetiresTheFoldedOne(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	into, from := coalescePair(t, s, ws.ID)

	// Act
	err := s.CoalesceHeldPrompts(context.Background(), Coalescence{
		Into: into, From: from, Said: said("merged"), Retired: Tombstone{Kind: "coalesced", At: instant},
	})

	// Assert
	if err != nil {
		t.Fatalf("CoalesceHeldPrompts: %v", err)
	}
	gotInto, gotFrom := heldRow(t, s, into), heldRow(t, s, from)
	if firstText(gotInto.Said) != "merged" || !gotInto.Coalesced || gotInto.Tombstone != nil {
		t.Fatalf("into = %+v, want the merged words, marked coalesced, still standing", gotInto)
	}
	if gotFrom.Tombstone == nil || gotFrom.Tombstone.Kind != "coalesced" || !gotFrom.Tombstone.At.Equal(instant) {
		t.Fatalf("from tombstone = %+v, want coalesced at %v", gotFrom.Tombstone, instant)
	}
}

func TestCoalesceHeldPromptsKeepsTheEntrysQueuePosition(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	into, from := coalescePair(t, s, ws.ID)

	// Act
	err := s.CoalesceHeldPrompts(context.Background(), Coalescence{
		Into: into, From: from, Said: said("merged"), Retired: Tombstone{Kind: "coalesced", At: instant},
	})

	// Assert
	if err != nil {
		t.Fatalf("CoalesceHeldPrompts: %v", err)
	}
	if got := heldRow(t, s, into); !got.QueuedAt.Equal(instant) {
		t.Fatalf("queued_at = %v, want the original %v", got.QueuedAt, instant)
	}
}

func TestCoalesceHeldPromptsVerdict(t *testing.T) {
	tests := []struct {
		name           string
		discardVerdict bool
		wantVerdict    bool
	}{
		{name: "kept when the coalescence keeps it", discardVerdict: false, wantVerdict: true},
		{name: "discarded with the acceptance when the coalescence discards it", discardVerdict: true, wantVerdict: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			into, from := coalescePair(t, s, ws.ID)
			holdForTurnEndVerdict(t, s, into)

			// Act
			err := s.CoalesceHeldPrompts(context.Background(), Coalescence{
				Into: into, From: from, Said: said("merged"),
				Retired: Tombstone{Kind: "coalesced", At: instant}, DiscardVerdict: tt.discardVerdict,
			})

			// Assert
			if err != nil {
				t.Fatalf("CoalesceHeldPrompts: %v", err)
			}
			got := heldRow(t, s, into)
			if hasVerdict := got.Classification != nil; hasVerdict != tt.wantVerdict {
				t.Fatalf("into verdict = %+v, want verdict standing = %v", got.Classification, tt.wantVerdict)
			}
		})
	}
}

func TestCoalesceHeldPromptsRefuses(t *testing.T) {
	tests := []struct {
		name string
		// arrange returns the coalescence to attempt over the pair it was given.
		arrange func(t *testing.T, s *store, into, from TurnID) Coalescence
		wantErr error
	}{
		{
			name: "a folded hold already retired",
			arrange: func(t *testing.T, s *store, into, from TurnID) Coalescence {
				if err := s.TombstoneHeldPrompt(context.Background(), from, Tombstone{Kind: "dropped", At: instant}); err != nil {
					t.Fatalf("TombstoneHeldPrompt: %v", err)
				}
				return Coalescence{Into: into, From: from, Said: said("merged"), Retired: Tombstone{Kind: "coalesced", At: instant}}
			},
			wantErr: ErrTombstoned,
		},
		{
			name: "an entry already retired",
			arrange: func(t *testing.T, s *store, into, from TurnID) Coalescence {
				if err := s.TombstoneHeldPrompt(context.Background(), into, Tombstone{Kind: "delivered", At: instant}); err != nil {
					t.Fatalf("TombstoneHeldPrompt: %v", err)
				}
				return Coalescence{Into: into, From: from, Said: said("merged"), Retired: Tombstone{Kind: "coalesced", At: instant}}
			},
			wantErr: ErrTombstoned,
		},
		{
			name: "an entry nothing was ever held under",
			arrange: func(t *testing.T, s *store, _, from TurnID) Coalescence {
				return Coalescence{Into: NewTurnID(), From: from, Said: said("merged"), Retired: Tombstone{Kind: "coalesced", At: instant}}
			},
			wantErr: ErrNotFound,
		},
		{
			name: "a hold coalesced into itself",
			arrange: func(t *testing.T, s *store, into, _ TurnID) Coalescence {
				return Coalescence{Into: into, From: into, Said: said("merged"), Retired: Tombstone{Kind: "coalesced", At: instant}}
			},
		},
		{
			name: "no merged submission",
			arrange: func(t *testing.T, s *store, into, from TurnID) Coalescence {
				return Coalescence{Into: into, From: from, Retired: Tombstone{Kind: "coalesced", At: instant}}
			},
		},
		{
			name: "no tombstone kind",
			arrange: func(t *testing.T, s *store, into, from TurnID) Coalescence {
				return Coalescence{Into: into, From: from, Said: said("merged"), Retired: Tombstone{At: instant}}
			},
		},
		{
			name: "two workspaces' holds",
			arrange: func(t *testing.T, s *store, into, _ TurnID) Coalescence {
				other := testWorkspaceNamed(t, s, "other")
				return Coalescence{Into: into, From: standingHold(t, s, other.ID), Said: said("merged"), Retired: Tombstone{Kind: "coalesced", At: instant}}
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			into, from := coalescePair(t, s, ws.ID)
			c := tt.arrange(t, s, into, from)
			beforeInto, _, _ := s.HeldPromptByTurn(context.Background(), c.Into)

			// Act
			err := s.CoalesceHeldPrompts(context.Background(), c)

			// Assert
			if err == nil {
				t.Fatalf("CoalesceHeldPrompts succeeded, want a refusal")
			}
			if tt.wantErr != nil && !errors.Is(err, tt.wantErr) {
				t.Fatalf("CoalesceHeldPrompts = %v, want %v", err, tt.wantErr)
			}
			afterInto, _, _ := s.HeldPromptByTurn(context.Background(), c.Into)
			if firstText(afterInto.Said) != firstText(beforeInto.Said) || afterInto.Coalesced {
				t.Fatalf("into = %+v, want it untouched by the refusal", afterInto)
			}
		})
	}
}

func TestCoalesceHeldPromptsIsAtomic(t *testing.T) {
	// Arrange — the folded hold's retirement fails AFTER the merged words were
	// written in the same transaction, so only a rollback can leave the entry
	// as it was.
	s, log := testStore(t)
	ws := testWorkspace(t, s)
	into, from := coalescePair(t, s, ws.ID)
	holdForTurnEndVerdict(t, s, into)
	corrupt(t, s, `CREATE TRIGGER fail_the_retirement BEFORE UPDATE OF tombstone_kind ON held_prompts
		BEGIN SELECT RAISE(ABORT, 'the retirement failed'); END`)

	// Act
	err := s.CoalesceHeldPrompts(context.Background(), Coalescence{
		Into: into, From: from, Said: said("merged"), Retired: Tombstone{Kind: "coalesced", At: instant}, DiscardVerdict: true,
	})

	// Assert
	if err == nil {
		t.Fatalf("CoalesceHeldPrompts succeeded through a failed retirement")
	}
	gotInto, gotFrom := heldRow(t, s, into), heldRow(t, s, from)
	if firstText(gotInto.Said) != string(into) || gotInto.Coalesced || gotInto.Classification == nil {
		t.Fatalf("into = %+v, want its own words and verdict, uncoalesced", gotInto)
	}
	if gotFrom.Tombstone != nil || firstText(gotFrom.Said) != string(from) {
		t.Fatalf("from = %+v, want it standing with its own words", gotFrom)
	}
	if !loggedOperation(log, "daemon.wsm.coalesce_held_prompts", "error") {
		t.Fatalf("the failed transaction was not logged at error: %v", log.Records())
	}
}

func TestTombstoneHeldPromptsRetiresAllOrNothing(t *testing.T) {
	cases := []struct {
		name      string
		turns     func(standing, retired TurnID) []TurnID
		wantErr   bool
		wantStood bool
	}{
		{name: "every hold standing", turns: func(s, _ TurnID) []TurnID { return []TurnID{s} }},
		{name: "one already retired", turns: func(s, r TurnID) []TurnID { return []TurnID{s, r} }, wantErr: true, wantStood: true},
		{name: "none named", turns: func(TurnID, TurnID) []TurnID { return nil }, wantErr: true, wantStood: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)
			ws := testWorkspace(t, s)
			standing, retired := heldFixture(t, s, ws.ID), heldFixture(t, s, ws.ID)
			if err := s.TombstoneHeldPrompt(context.Background(), retired, Tombstone{Kind: "dropped", At: instant}); err != nil {
				t.Fatalf("seed retire: %v", err)
			}

			// Act
			err := s.TombstoneHeldPrompts(context.Background(), tc.turns(standing, retired), Tombstone{Kind: "rolled_back", At: instant})

			// Assert
			if (err != nil) != tc.wantErr {
				t.Fatalf("TombstoneHeldPrompts() error = %v, wantErr %v", err, tc.wantErr)
			}
			held, _, _ := s.HeldPromptByTurn(context.Background(), standing)
			if stood := held.Tombstone == nil; stood != tc.wantStood {
				t.Fatalf("standing hold stood = %v, want %v", stood, tc.wantStood)
			}
			if tc.wantErr && !loggedOperation(log, "daemon.wsm.tombstone_held_prompt", "error") {
				t.Fatalf("no ERROR record: %v", log.Records())
			}
		})
	}
}

// heldFixture seeds one standing held prompt and answers its turn.
func heldFixture(t *testing.T, s *store, ws WorkspaceID) TurnID {
	t.Helper()
	turn := NewTurnID()
	if err := s.PutHeldPrompt(context.Background(), HeldPrompt{Workspace: ws, Turn: turn, Said: said("held"), Origin: "webapp", QueuedAt: instant}); err != nil {
		t.Fatalf("PutHeldPrompt: %v", err)
	}
	return turn
}

// retiredAccepted reads the retired `accepted` column of TURN's row directly,
// since no HeldPrompt field carries it any more.
func retiredAccepted(t *testing.T, s *store, turn TurnID) int {
	t.Helper()
	var got int
	if err := s.db().QueryRow(`SELECT accepted FROM held_prompts WHERE turn_id = ?`, turn).Scan(&got); err != nil {
		t.Fatalf("read accepted: %v", err)
	}
	return got
}

// legacyAcceptance stamps TURN as an older build left an accepted hold: a
// hold_for_turn_end verdict with `accepted` set.
func legacyAcceptance(t *testing.T, s *store, turn TurnID) {
	t.Helper()
	holdForTurnEndVerdict(t, s, turn)
	if _, err := s.db().Exec(`UPDATE held_prompts SET accepted = 1 WHERE turn_id = ?`, turn); err != nil {
		t.Fatalf("stamp a legacy acceptance: %v", err)
	}
}

func TestHeldPromptWritersStoreTheRetiredAcceptanceAsZero(t *testing.T) {
	tests := []struct {
		name  string
		write func(t *testing.T, s *store, ws WorkspaceID, turn TurnID) error
	}{
		{
			name: "a put",
			write: func(t *testing.T, s *store, ws WorkspaceID, turn TurnID) error {
				return s.PutHeldPrompt(context.Background(), heldRow(t, s, turn))
			},
		},
		{
			name: "a classification that keeps the verdict",
			write: func(_ *testing.T, s *store, _ WorkspaceID, turn TurnID) error {
				return s.UpdateHeldPromptClassification(context.Background(), turn, Classification{Arm: ArmHoldForTurnEnd, At: instant})
			},
		},
		{
			name: "a classification that changes the verdict",
			write: func(_ *testing.T, s *store, _ WorkspaceID, turn TurnID) error {
				return s.UpdateHeldPromptClassification(context.Background(), turn, Classification{Arm: ArmInterject, At: instant})
			},
		},
		{
			name: "an edit's replacement",
			write: func(_ *testing.T, s *store, _ WorkspaceID, turn TurnID) error {
				return s.ReplaceHeldPromptSaid(context.Background(), turn, said("the edited words"))
			},
		},
		{
			name: "a coalescence that discards the verdict",
			write: func(t *testing.T, s *store, ws WorkspaceID, turn TurnID) error {
				from := standingHold(t, s, ws)
				return s.CoalesceHeldPrompts(context.Background(), Coalescence{
					Into: turn, From: from, Said: said("merged"),
					Retired: Tombstone{Kind: "coalesced", At: instant}, DiscardVerdict: true,
				})
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange — a row an older build accepted, which that build's
			// decoder still refuses beside any verdict but hold_for_turn_end.
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			turn := standingHold(t, s, ws.ID)
			legacyAcceptance(t, s, turn)

			// Act
			if err := tt.write(t, s, ws.ID, turn); err != nil {
				t.Fatalf("write: %v", err)
			}

			// Assert
			if got := retiredAccepted(t, s, turn); got != 0 {
				t.Fatalf("accepted = %d after %s, want 0", got, tt.name)
			}
		})
	}
}

func TestHeldPromptsDecodesALegacyAcceptance(t *testing.T) {
	// Arrange — an older build's accepted row beside a verdict that never
	// offered one, which this build no longer has any reason to refuse.
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)
	if err := s.UpdateHeldPromptClassification(context.Background(), turn, Classification{Arm: ArmInterject, At: instant}); err != nil {
		t.Fatalf("UpdateHeldPromptClassification: %v", err)
	}
	if _, err := s.db().Exec(`UPDATE held_prompts SET accepted = 1 WHERE turn_id = ?`, turn); err != nil {
		t.Fatalf("stamp a legacy acceptance: %v", err)
	}

	// Act
	got, err := s.HeldPrompts(context.Background(), ws.ID)

	// Assert
	if err != nil || len(got) != 1 || got[0].Classification == nil || got[0].Classification.Arm != ArmInterject {
		t.Fatalf("HeldPrompts = (%+v, %v), want the one hold with its interject verdict", got, err)
	}
}

// heldWithVerdict stores a standing prompt of WS whose uninterruptible verdict
// judged JUDGED ("" for one stamped before verdicts named their turn).
func heldWithVerdict(t *testing.T, s *store, ws WorkspaceID, judged TurnID) TurnID {
	t.Helper()
	turn := NewTurnID()
	if err := s.PutHeldPrompt(context.Background(), HeldPrompt{
		Workspace: ws, Turn: turn, Said: said("a follow-up"), Origin: "webapp", QueuedAt: instant,
		Classification: &Classification{
			Arm: ArmUninterruptibleTurn, Reason: "behind a cut", At: instant, Turn: judged,
			Command: conversationv1.SessionCommand_SESSION_COMMAND_COMPACT,
		},
	}); err != nil {
		t.Fatalf("PutHeldPrompt: %v", err)
	}
	return turn
}

func verdictOf(t *testing.T, s *store, turn TurnID) *Classification {
	t.Helper()
	got, found, err := s.HeldPromptByTurn(context.Background(), turn)
	if err != nil || !found {
		t.Fatalf("HeldPromptByTurn = (%v, %v)", found, err)
	}
	return got.Classification
}

func TestAVerdictRoundTripsTheTurnItJudged(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	turn := heldWithVerdict(t, s, ws.ID, "cut-1")

	// Assert
	if got := verdictOf(t, s, turn); got == nil || got.Turn != "cut-1" {
		t.Fatalf("verdict = %+v, want the judged turn kept", got)
	}
}

func TestRetireVerdictsJudgedAgainstTheEndedTurn(t *testing.T) {
	cases := []struct {
		name     string
		judged   TurnID
		wantKept bool
	}{
		{name: "a verdict that judged the ended turn is cleared", judged: "cut-1", wantKept: false},
		{name: "a verdict that judged another turn is kept", judged: "cut-2", wantKept: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			turn := heldWithVerdict(t, s, ws.ID, tc.judged)

			// Act
			_, err := s.RetireVerdictsJudgedAgainst(context.Background(), ws.ID, "cut-1")

			// Assert
			if err != nil {
				t.Fatalf("RetireVerdictsJudgedAgainst: %v", err)
			}
			if kept := verdictOf(t, s, turn) != nil; kept != tc.wantKept {
				t.Fatalf("verdict kept = %v, want %v", kept, tc.wantKept)
			}
		})
	}
}

func TestRetireVerdictsJudgedAgainstAnswersHowManyItCleared(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	heldWithVerdict(t, s, ws.ID, "cut-1")
	heldWithVerdict(t, s, ws.ID, "cut-1")

	// Act
	cleared, err := s.RetireVerdictsJudgedAgainst(context.Background(), ws.ID, "cut-1")

	// Assert
	if err != nil || cleared != 2 {
		t.Fatalf("cleared = %d, %v; want 2", cleared, err)
	}
}

func TestTheMigrationRetiresVerdictsThatNameNoTurn(t *testing.T) {
	// Arrange
	s, logs := testStore(t)
	ws := testWorkspace(t, s)
	turn := heldWithVerdict(t, s, ws.ID, "")

	// Act
	err := s.write(context.Background(), "test", nil, func(ctx context.Context, tx *sql.Tx) error {
		return retireUnjudgedVerdicts(ctx, tx, s.log)
	})

	// Assert
	if err != nil {
		t.Fatalf("retireUnjudgedVerdicts: %v", err)
	}
	if got := verdictOf(t, s, turn); got != nil {
		t.Fatalf("verdict = %+v, want it retired", got)
	}
	if _, ok := dlog.FindRecord(logs.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.wsm.open", Message: "retired the uninterruptible verdicts stamped before they named their turn"}); !ok {
		t.Fatalf("records = %+v, want the retirement recorded", logs.Records())
	}
}

func TestSetHeldPromptSentNowRoundTripsTheMark(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)

	// Act
	err := s.SetHeldPromptSentNow(context.Background(), turn, &SentNow{At: instant, WaitsFor: "the session is still coming up"})

	// Assert
	if err != nil {
		t.Fatalf("SetHeldPromptSentNow: %v", err)
	}
	got, err := s.HeldPrompts(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	mark := got[0].SentNow
	if mark == nil || !mark.At.Equal(instant) || mark.WaitsFor != "the session is still coming up" {
		t.Fatalf("SentNow = %+v, want the recorded mark", mark)
	}
}

func TestSetHeldPromptSentNowClearsTheMark(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)
	if err := s.SetHeldPromptSentNow(context.Background(), turn, &SentNow{At: instant, WaitsFor: "the bounce"}); err != nil {
		t.Fatalf("SetHeldPromptSentNow: %v", err)
	}

	// Act
	err := s.SetHeldPromptSentNow(context.Background(), turn, nil)

	// Assert
	if err != nil {
		t.Fatalf("SetHeldPromptSentNow(nil): %v", err)
	}
	got, err := s.HeldPrompts(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	if got[0].SentNow != nil {
		t.Fatalf("SentNow = %+v, want it cleared", got[0].SentNow)
	}
}

func TestSetHeldPromptSentNowRefusesAMarkThatWaitsForNothing(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)

	// Act
	err := s.SetHeldPromptSentNow(context.Background(), turn, &SentNow{At: instant})

	// Assert
	if err == nil {
		t.Fatalf("SetHeldPromptSentNow with no WaitsFor succeeded")
	}
	if !loggedOperation(log, "daemon.wsm.set_held_prompt_sent_now", "error") {
		t.Fatalf("the refusal was not logged at error: %v", log.Records())
	}
	got, err := s.HeldPrompts(context.Background(), ws.ID)
	if err != nil || got[0].SentNow != nil {
		t.Fatalf("HeldPrompts = %+v, %v, want the hold unmarked", got, err)
	}
}

func TestPutHeldPromptRoundTripsTheSentNowMark(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	turn := standingHold(t, s, ws.ID)
	got, err := s.HeldPrompts(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	h := got[0]
	h.SentNow = &SentNow{At: instant, WaitsFor: "a merge drives the session"}

	// Act
	err = s.PutHeldPrompt(context.Background(), h)

	// Assert
	if err != nil {
		t.Fatalf("PutHeldPrompt: %v", err)
	}
	again, err := s.HeldPrompts(context.Background(), ws.ID)
	if err != nil {
		t.Fatalf("HeldPrompts: %v", err)
	}
	if again[0].Turn != turn || again[0].SentNow == nil || again[0].SentNow.WaitsFor != "a merge drives the session" {
		t.Fatalf("SentNow = %+v, want the mark PutHeldPrompt wrote", again[0].SentNow)
	}
}

func TestHeldPromptsFailsWholeOnAHalfWrittenSentNowMark(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	broken := standingHold(t, s, ws.ID)
	corrupt(t, s, `UPDATE held_prompts SET sent_now_at = 1 WHERE turn_id = ?`, broken)

	// Act
	_, err := s.HeldPrompts(context.Background(), ws.ID)

	// Assert
	var refusal *DecodeError
	if !errors.As(err, &refusal) || refusal.Field != "sent_now" {
		t.Fatalf("HeldPrompts = %v, want a *DecodeError naming held_prompts.sent_now", err)
	}
}

func TestPutHeldPromptReheldRecordsTheMoveWithTheHold(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s).ID
	ctx := context.Background()
	from := TurnID("withdrawn")
	hold := HeldPrompt{Workspace: ws, Turn: "again", Said: said("hello"), Origin: "PROMPT_ORIGIN_USER_SENT", QueuedAt: instant, ReheldFrom: &from}

	// Act
	err := s.PutHeldPrompt(ctx, hold)

	// Assert
	if err != nil {
		t.Fatalf("PutHeldPrompt: %v", err)
	}
	if got, _ := s.SucceedingTurn(ctx, from); got != "again" {
		t.Fatalf("SucceedingTurn = %q, want the new hold's turn", got)
	}
	read, found, err := s.HeldPromptByTurn(ctx, "again")
	if err != nil || !found || read.ReheldFrom != nil {
		t.Fatalf("HeldPromptByTurn = %+v, %v, %v; want the hold read back without its move", read, found, err)
	}
}

func TestPutHeldPromptRefusesAHoldReheldFromItsOwnTurn(t *testing.T) {
	// Arrange
	s, log := testStore(t)
	ws := testWorkspace(t, s).ID
	same := TurnID("t")
	hold := HeldPrompt{Workspace: ws, Turn: same, Said: said("hello"), Origin: "PROMPT_ORIGIN_USER_SENT", QueuedAt: instant, ReheldFrom: &same}

	// Act
	err := s.PutHeldPrompt(context.Background(), hold)

	// Assert
	if err == nil {
		t.Fatal("a hold re-held its own turn")
	}
	if !loggedOperation(log, "daemon.wsm.put_held_prompt", "error") {
		t.Fatalf("the refusal was not recorded at ERROR: %v", log.Records())
	}
	if _, found, _ := s.HeldPromptByTurn(context.Background(), same); found {
		t.Fatal("the refused hold was written")
	}
}
