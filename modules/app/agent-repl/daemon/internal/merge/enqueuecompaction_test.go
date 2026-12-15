package merge

import (
	"context"
	"errors"
	"fmt"
	"slices"
	"strings"
	"testing"

	"agent-repld/internal/bounce"
	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

// requestAndWait files the harness workspace's own-branch finish and runs its
// wait to the end: the finish stage, the enqueue compaction, and its place in
// line.
func requestAndWait(t *testing.T, h *harness) {
	t.Helper()
	if err := h.request(t, ownBranch, RequestedByAgent); err != nil {
		t.Fatalf("Enqueue: %v", err)
	}
	h.runWait(t)
}

func TestAFinishEntersTheQueueCompactedOnSonnet(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	requestAndWait(t, h)

	// Assert
	if !slices.Equal(h.queueCompactions, []ids.WorkspaceID{theWorkspace}) {
		t.Fatalf("enqueue compactions = %v, want the finishing workspace's", h.queueCompactions)
	}
	if want := []modelSwitch{{ws: theWorkspace, model: EnqueueModel, applied: true}}; !slices.Equal(h.modelSwitches, want) {
		t.Fatalf("model switches = %v, want %v", h.modelSwitches, want)
	}
	if state, _ := h.entryState(); state != wsm.MergeQueued {
		t.Fatalf("queue entry state = %v, want queued once compacted", state)
	}
	if got := h.db.restoreModels[theWorkspace]; got != testSessionModel {
		t.Fatalf("restore model = %q, want the session's model before the switch %q", got, testSessionModel)
	}
	if !slices.Contains(h.briefNames, BriefEnqueueCompaction) {
		t.Fatalf("briefs = %v, want the compaction composed from %s", h.briefNames, BriefEnqueueCompaction)
	}
}

func TestTheMergeIsNotInLineWhileItsEnqueueCompactionRuns(t *testing.T) {
	// Arrange
	h := newHarness(t)
	var stateWhileCompacting wsm.MergeQueueState
	h.duringQueueCompaction = func() { stateWhileCompacting, _ = h.entryState() }

	// Act
	requestAndWait(t, h)

	// Assert
	if stateWhileCompacting != wsm.MergeRequested {
		t.Fatalf("queue entry state while compacting = %v, want only requested", stateWhileCompacting)
	}
}

func TestTheMergeIsNotInLineUntilItsModelSwitchIsApplied(t *testing.T) {
	// Arrange
	h := newHarness(t)
	var stateWhileSwitching wsm.MergeQueueState
	var compactedBeforeSwitch []ids.WorkspaceID
	h.duringModelSwitch = func() {
		stateWhileSwitching, _ = h.entryState()
		h.mu.Lock()
		compactedBeforeSwitch = slices.Clone(h.queueCompactions)
		h.mu.Unlock()
	}

	// Act
	requestAndWait(t, h)

	// Assert
	if stateWhileSwitching != wsm.MergeRequested {
		t.Fatalf("queue entry state while switching = %v, want only requested", stateWhileSwitching)
	}
	if !slices.Equal(compactedBeforeSwitch, []ids.WorkspaceID{theWorkspace}) {
		t.Fatalf("compactions when the switch was asked for = %v, want the compaction already ended", compactedBeforeSwitch)
	}
	if state, _ := h.entryState(); state != wsm.MergeQueued {
		t.Fatalf("queue entry state = %v, want queued once the switch is applied", state)
	}
}

func TestTheEnqueueCompactionRunsAfterTheFinishStage(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.finishHooks(anyTarget(promptHookOf("open the pull request")))
	var finishPromptsWhileCompacting []string
	h.duringQueueCompaction = func() { finishPromptsWhileCompacting = h.finishPrompts() }

	// Act
	requestAndWait(t, h)

	// Assert
	if !slices.Equal(finishPromptsWhileCompacting, []string{"open the pull request"}) {
		t.Fatalf("finish prompts when the compaction ran = %v, want the finish stage already run", finishPromptsWhileCompacting)
	}
}

func TestAFailedFinishStageIsNeverCompacted(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.finishHooks(anyTarget(promptHookOf("open the pull request")))
	h.turnCloses = []wsm.TurnClose{wsm.CloseFailed}

	// Act
	requestAndWait(t, h)

	// Assert
	if len(h.queueCompactions) != 0 || len(h.modelSwitches) != 0 {
		t.Fatalf("compactions = %v, switches = %v; want none for a withdrawn finish", h.queueCompactions, h.modelSwitches)
	}
}

func TestAnEnqueueCompactionThatFailsKeepsTheMergeOutOfLine(t *testing.T) {
	tests := []struct {
		name        string
		arrange     func(h *harness)
		message     string
		wantSwitch  bool
		wantCompact bool
	}{
		{
			name:    "the session is missing",
			arrange: func(h *harness) { delete(h.db.sessions, theWorkspace) },
			message: "the workspace whose merge enters the queue has no session; it is not compacted",
		},
		{
			name:    "the session names no model",
			arrange: func(h *harness) { h.db.sessions[theWorkspace] = wsm.Session{Workspace: theWorkspace} },
			message: "could not record the model the workspace returns to; it is not compacted",
		},
		{
			name:    "the brief is missing",
			arrange: func(h *harness) { delete(h.briefs, BriefEnqueueCompaction) },
			message: "could not compose the compaction's instructions; it is not compacted",
		},
		{
			name:        "the compaction cannot be run",
			arrange:     func(h *harness) { h.queueCompactionErr = errors.New("watcher closed") },
			message:     "the compaction of the workspace whose merge enters the queue could not be run; the merge is not put in line",
			wantCompact: true,
		},
		{
			name:        "the model switch is refused",
			arrange:     func(h *harness) { h.modelSwitchErr = errors.New("not_in_catalog") },
			message:     "could not switch the compacted workspace's model; the merge is not put in line",
			wantCompact: true,
			wantSwitch:  true,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tt.arrange(h)

			// Act
			requestAndWait(t, h)

			// Assert
			if state, _ := h.entryState(); state != wsm.MergeRequested {
				t.Fatalf("queue entry state = %v, want still only requested", state)
			}
			if got := len(h.queueCompactions) == 1; got != tt.wantCompact {
				t.Fatalf("compactions = %v, want compacted %v", h.queueCompactions, tt.wantCompact)
			}
			if got := len(h.modelSwitches) == 1; got != tt.wantSwitch {
				t.Fatalf("switches = %v, want switched %v", h.modelSwitches, tt.wantSwitch)
			}
			recs := h.recordsFor("error", opEnqueueCompaction, tt.message)
			if len(recs) != 1 || recs[0].Context["workspace"] != string(theWorkspace) {
				t.Fatalf("records = %v, want one error naming the workspace: %q", h.logs.Records(), tt.message)
			}
			if len(h.recordsFor("error", "daemon.merge.request", "the enqueue compaction could not be run; the request stays recorded for the next boot")) != 1 {
				t.Fatalf("the request's failure was not recorded: %v", h.logs.Records())
			}
		})
	}
}

// TestAnEnqueueCompactionThatEndsUncompletedWithdrawsTheDeploy pins that a
// compaction whose turn closed other than completed (the user's stop, the
// vendor's failure) withdraws the deploy and hands the workspace back on its
// own model, rather than leaving the request recorded for the next boot.
func TestAnEnqueueCompactionThatEndsUncompletedWithdrawsTheDeploy(t *testing.T) {
	tests := []struct {
		name   string
		closed wsm.TurnClose
	}{
		{name: "the user stopped it", closed: wsm.CloseKilled},
		{name: "the vendor failed it", closed: wsm.CloseFailed},
		{name: "its agent died under it", closed: wsm.CloseAgentDied},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.queueCompactionClose = tt.closed
			wantFailure := fmt.Sprintf("its enqueue compaction ended %s, not completed", tt.closed)

			// Act
			requestAndWait(t, h)

			// Assert
			if _, queued := h.entryState(); queued {
				t.Fatal("the request stands after its enqueue compaction ended uncompleted")
			}
			if len(h.queueCompactions) != 1 {
				t.Fatalf("compactions = %v, want the one compaction", h.queueCompactions)
			}
			if want := []modelSwitch{{ws: theWorkspace, model: testSessionModel}}; !slices.Equal(h.modelSwitches, want) {
				t.Fatalf("model switches = %v, want only the restore %v", h.modelSwitches, want)
			}
			sent := h.handBacks.sent()
			if len(sent) != 1 || sent[0].outcome.Kind != EndingFailed || !strings.Contains(sent[0].outcome.Summary, wantFailure) {
				t.Fatalf("handbacks = %+v, want the failure %q handed back", sent, wantFailure)
			}
			recs := h.recordsFor("info", opEnqueueCompaction, "the compaction of the workspace whose merge enters the queue did not complete; the deploy is withdrawn")
			if len(recs) != 1 || recs[0].Context["close"] != tt.closed.String() || recs[0].Context["workspace"] != string(theWorkspace) {
				t.Fatalf("records = %v, want one naming the workspace and its close", h.logs.Records())
			}
			if len(h.recordsFor("info", opFinishStage, "withdrew the deploy that failed before it was put in line; the workspace is told")) != 1 {
				t.Fatalf("records = %v, want the withdrawal recorded once", h.logs.Records())
			}
			for _, rec := range h.logs.Records() {
				if rec.Level == "error" {
					t.Fatalf("records = %v, want no error for an uncompleted compaction", h.logs.Records())
				}
			}
		})
	}
}

func TestAnEnqueueCompactionCutByTheRequestsWithdrawalIsNoError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.duringQueueCompaction = func() {
		if !h.o.withdrawRequest(theWorkspace) {
			t.Error("no request stood to withdraw during its enqueue compaction")
		}
	}
	h.queueCompactionErr = fmt.Errorf("agent-repld: wait for the enqueue compaction: %w", context.Canceled)

	// Act
	requestAndWait(t, h)

	// Assert
	if _, logged := h.recordFor("error", opEnqueueCompaction); logged {
		t.Fatalf("records = %v, want no error for a compaction its withdrawal cut", h.logs.Records())
	}
	if recs := h.recordsFor("info", "daemon.merge.request", "the merge request was withdrawn during its enqueue compaction"); len(recs) != 1 {
		t.Fatalf("records = %v, want the withdrawal recorded once", h.logs.Records())
	}
	if state, _ := h.entryState(); state != wsm.MergeRequested {
		t.Fatalf("queue entry state = %v, want still only requested", state)
	}
	if len(h.modelSwitches) != 0 {
		t.Fatalf("switches = %v, want none after a cut compaction", h.modelSwitches)
	}
}

func TestAModelSwitchCutByTheRequestsWithdrawalIsNoError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.duringModelSwitch = func() {
		if !h.o.withdrawRequest(theWorkspace) {
			t.Error("no request stood to withdraw while its model switch waited")
		}
	}
	h.modelSwitchErr = fmt.Errorf("set model: waiting for the held act to be applied: %w", context.Canceled)

	// Act
	requestAndWait(t, h)

	// Assert
	if _, logged := h.recordFor("error", opEnqueueCompaction); logged {
		t.Fatalf("records = %v, want no error for a switch its withdrawal cut", h.logs.Records())
	}
	if recs := h.recordsFor("info", "daemon.merge.request", "the merge request was withdrawn during its enqueue compaction"); len(recs) != 1 {
		t.Fatalf("records = %v, want the withdrawal recorded once", h.logs.Records())
	}
	if state, _ := h.entryState(); state != wsm.MergeRequested {
		t.Fatalf("queue entry state = %v, want still only requested", state)
	}
}

// TestAnEnqueueCompactionTheWorkspaceMovedAwayFromIsNoError pins that a step
// of the enqueue compaction refused because the workspace moved to the
// successor daemon (bounce.ErrMovedAway) is a handover, not a failure: the
// successor carries the request on, so this daemon records it at info, puts
// nothing in line, and records no error.
func TestAnEnqueueCompactionTheWorkspaceMovedAwayFromIsNoError(t *testing.T) {
	const (
		movedHere = "the workspace moved to the successor daemon during its enqueue compaction; the successor carries the request on"
		withdrawn = "the merge request's workspace moved to the successor daemon during its enqueue compaction; the successor carries the request on, and it is not put in line here"
	)
	movedAway := fmt.Errorf("session act \"compact\" on %q: %w", theWorkspace, bounce.ErrMovedAway)
	tests := []struct {
		name       string
		arrange    func(h *harness)
		wantSwitch bool
	}{
		{name: "the compaction is refused", arrange: func(h *harness) { h.queueCompactionErr = movedAway }},
		{name: "the model switch is refused", arrange: func(h *harness) { h.modelSwitchErr = fmt.Errorf("set model: %w", movedAway) }, wantSwitch: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tt.arrange(h)

			// Act
			requestAndWait(t, h)

			// Assert
			if state, _ := h.entryState(); state != wsm.MergeRequested {
				t.Fatalf("queue entry state = %v, want still only requested", state)
			}
			if got := len(h.modelSwitches) == 1; got != tt.wantSwitch {
				t.Fatalf("switches = %v, want switched %v", h.modelSwitches, tt.wantSwitch)
			}
			for _, op := range []string{opEnqueueCompaction, "daemon.merge.request"} {
				if _, logged := h.recordFor("error", op); logged {
					t.Fatalf("records = %v, want no error under %s for a workspace moved away", h.logs.Records(), op)
				}
			}
			if recs := h.recordsFor("info", opEnqueueCompaction, movedHere); len(recs) != 1 || recs[0].Context["workspace"] != string(theWorkspace) {
				t.Fatalf("records = %v, want the move recorded once at info naming the workspace", h.logs.Records())
			}
			if recs := h.recordsFor("info", "daemon.merge.request", withdrawn); len(recs) != 1 {
				t.Fatalf("records = %v, want the request's withdrawal recorded once at info", h.logs.Records())
			}
		})
	}
}

// snapshotHandBacks records each handback with the model switches that stood
// when it was handed.
type snapshotHandBacks struct {
	h        *harness
	switches [][]modelSwitch
}

func (s *snapshotHandBacks) HandBack(_ context.Context, _ ids.WorkspaceID, _ wsm.Workspace, _ Ending) error {
	s.h.mu.Lock()
	defer s.h.mu.Unlock()
	s.switches = append(s.switches, slices.Clone(s.h.modelSwitches))
	return nil
}

func TestAMergeThatDidNotLandRestoresTheModelBeforeTheHandback(t *testing.T) {
	// Arrange
	h := newHarness(t)
	if err := h.db.HoldMergeRestoreModel(context.Background(), theWorkspace, "opus"); err != nil {
		t.Fatalf("HoldMergeRestoreModel: %v", err)
	}
	handBacks := &snapshotHandBacks{h: h}
	h.o.deps.HandBacks = handBacks

	// Act
	h.o.handBackInPlace(context.Background(), theWorkspace, Ending{Kind: EndingFailed, Summary: "the gate failed"})

	// Assert
	want := []modelSwitch{{ws: theWorkspace, model: "opus"}}
	if len(handBacks.switches) != 1 || !slices.Equal(handBacks.switches[0], want) {
		t.Fatalf("switches at the handback = %v, want %v already made", handBacks.switches, want)
	}
	if _, held, _ := h.db.TakeMergeRestoreModel(context.Background(), theWorkspace); held {
		t.Fatal("the restore model stands after it was restored")
	}
	if len(h.queueCompactions) != 0 {
		t.Fatalf("compactions = %v, want none on a handback", h.queueCompactions)
	}
}

func TestAHandbackRestoresNoModelItDidNotSwitch(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	h.o.handBackInPlace(context.Background(), theWorkspace, Ending{Kind: EndingAbandoned})

	// Assert
	if len(h.modelSwitches) != 0 {
		t.Fatalf("switches = %v, want none with no model held", h.modelSwitches)
	}
	if len(h.handBacks.sent()) != 1 {
		t.Fatalf("handbacks = %v, want the merge handed back", h.handBacks.sent())
	}
}

func TestALandedMergeRestoresNoModel(t *testing.T) {
	// Arrange
	h := newHarness(t)
	if err := h.db.HoldMergeRestoreModel(context.Background(), theWorkspace, "opus"); err != nil {
		t.Fatalf("HoldMergeRestoreModel: %v", err)
	}

	// Act
	h.o.handBackInPlace(context.Background(), theWorkspace, Ending{Kind: EndingLanded})

	// Assert
	if len(h.modelSwitches) != 0 {
		t.Fatalf("switches = %v, want none for a landed merge, whose workspace closes", h.modelSwitches)
	}
}

func TestAFailedModelRestoreIsRecordedAndTheHandbackGoesOn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	if err := h.db.HoldMergeRestoreModel(context.Background(), theWorkspace, "opus"); err != nil {
		t.Fatalf("HoldMergeRestoreModel: %v", err)
	}
	h.modelSwitchErr = errors.New("not_in_catalog")

	// Act
	h.o.handBackInPlace(context.Background(), theWorkspace, Ending{Kind: EndingFailed})

	// Assert
	recs := h.recordsFor("error", opEnqueueCompaction, "could not switch the handed-back workspace back to its model")
	if len(recs) != 1 || recs[0].Context["model"] != "opus" {
		t.Fatalf("records = %v, want one error naming the model", h.logs.Records())
	}
	if len(h.handBacks.sent()) != 1 {
		t.Fatalf("handbacks = %v, want the merge handed back anyway", h.handBacks.sent())
	}
}
