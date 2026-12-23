package feed

import (
	"context"
	"errors"
	"slices"
	"strings"
	"sync"
	"testing"
	"time"

	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"

	kinds "zettel/daemon/internal/detachedkindtest"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/feedorder"
	"zettel/daemon/internal/ids"
)

// fakeTurnSet is an in-memory durable turn set: a RolledBackTurnStore, a
// SignedInTurnStore and a ReconnectedTurnStore alike.
type fakeTurnSet struct {
	mu      sync.Mutex
	turns   []ids.TurnID
	putErr  error
	loadErr error
}

func (f *fakeTurnSet) RecordRolledBackTurns(_ context.Context, _ ids.WorkspaceID, turns []ids.TurnID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.putErr != nil {
		return f.putErr
	}
	f.turns = append(f.turns, turns...)
	return nil
}

func (f *fakeTurnSet) RecordSignedInTurns(ctx context.Context, ws ids.WorkspaceID, turns []ids.TurnID) error {
	return f.RecordRolledBackTurns(ctx, ws, turns)
}

func (f *fakeTurnSet) SignedInTurns(ctx context.Context, ws ids.WorkspaceID) ([]ids.TurnID, error) {
	return f.RolledBackTurns(ctx, ws)
}

func (f *fakeTurnSet) RecordReconnectedTurns(ctx context.Context, ws ids.WorkspaceID, turns []ids.TurnID) error {
	return f.RecordRolledBackTurns(ctx, ws, turns)
}

func (f *fakeTurnSet) ReconnectedTurns(ctx context.Context, ws ids.WorkspaceID) ([]ids.TurnID, error) {
	return f.RolledBackTurns(ctx, ws)
}

func (f *fakeTurnSet) RolledBackTurns(context.Context, ids.WorkspaceID) ([]ids.TurnID, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.loadErr != nil {
		return nil, f.loadErr
	}
	return slices.Clone(f.turns), nil
}

// promptRowID is the root feed's prompt row of TURN.
func promptRowID(turn string) *frontendv1.FeedId {
	return testEncode(feedid.Ref{WS: testWorkspace, Feed: rootFeed(), Row: feedid.RowKey{Kind: feedid.KindPrompt, ID: turn}})
}

// threeTurns draws three answered prompts t1, t2, t3.
func threeTurns(h *harness) {
	h.t.Helper()
	for i, turn := range []string{"t1", "t2", "t3"} {
		h.deliverPromptAt(turn, "question "+turn, int64(1_000+100*i))
		h.liveResponse("u-"+turn, "answer "+turn, turn)
	}
}

func values(rows []*frontendv1.FeedId) []string {
	out := make([]string, 0, len(rows))
	for _, row := range rows {
		out = append(out, row.GetValue())
	}
	return out
}

func TestRollbackPromptsAreThePromptsThatOpenTurnsOldestFirst(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)

	// Act
	got := h.resolver.RollbackPrompts(testWorkspace)

	// Assert
	want := []string{promptRowID("t1").GetValue(), promptRowID("t2").GetValue(), promptRowID("t3").GetValue()}
	if !slices.Equal(values(got), want) {
		t.Fatalf("RollbackPrompts() = %v, want %v", values(got), want)
	}
}

func TestRollbackPromptsStopAtTheNewestContextCut(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.deliverPromptAt("t1", "before the cut", 1_000)
	// The cut states no place, so it is keyed at the moment the daemon draws
	// it (order.go), which falls between the two prompts.
	h.nowMs = 2_000
	h.liveCut("p-cut")
	h.deliverPromptAt("t2", "after the cut", 3_000)

	// Act
	got := h.resolver.RollbackPrompts(testWorkspace)

	// Assert
	if !slices.Equal(values(got), []string{promptRowID("t2").GetValue()}) {
		t.Fatalf("RollbackPrompts() = %v, want only t2", values(got))
	}
}

func TestRollbackPromptsLeaveOutAPromptFoldedIntoARunningTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.deliverPromptAt("t1", "first", 1_000)
	h.deliverFoldedPrompt("t1b", "t1", "folded in")

	// Act
	got := h.resolver.RollbackPrompts(testWorkspace)

	// Assert
	if !slices.Equal(values(got), []string{promptRowID("t1").GetValue()}) {
		t.Fatalf("RollbackPrompts() = %v, want only t1", values(got))
	}
}

func TestRollbackPromptsLeaveOutAPromptTheShimHasNotConfirmed(t *testing.T) {
	// Arrange: the queue's mirror of an accepted prompt, before the shim's
	// prompt frame says what was said.
	h := newHarness(t)
	h.resolver.UpsertSynthesized(testWorkspace, rootFeed(), &frontendv1.FeedRow{
		Id:   promptRowID("t1"),
		Turn: &conversationv1.TurnId{Value: "t1"},
		Row:  &frontendv1.FeedRow_UserPrompt{UserPrompt: &frontendv1.FeedUserPrompt{}},
	})

	// Act
	got := h.resolver.RollbackPrompts(testWorkspace)

	// Assert
	if len(got) != 0 {
		t.Fatalf("RollbackPrompts() = %v, want none", values(got))
	}
}

func TestRollbackTargetIsThePromptsTurnAndEveryLaterOne(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)

	// Act
	target, ok := h.resolver.RollbackTarget(testWorkspace, promptRowID("t2"))

	// Assert
	if !ok {
		t.Fatal("RollbackTarget(t2) found no target")
	}
	if !slices.Equal(target.Turns, []ids.TurnID{"t2", "t3"}) {
		t.Fatalf("turns = %v, want [t2 t3]", target.Turns)
	}
	if got := target.Said.GetContent().GetBlocks()[0].GetText().GetText(); got != "question t2" {
		t.Fatalf("said = %q, want the prompt as said", got)
	}
}

func TestRollbackTargetRefusesARowThatIsNoReachablePrompt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)

	// Act
	_, ok := h.resolver.RollbackTarget(testWorkspace, &frontendv1.FeedId{Value: "row|not-a-prompt"})

	// Assert
	if ok {
		t.Fatal("RollbackTarget answered a target for a row that is no prompt")
	}
}

func TestRollBackTurnsRemovesEveryRowOfTheTurnsAndKeepsTheRest(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)

	// Act
	err := h.resolver.RollBackTurns(testWorkspace, []ids.TurnID{"t2", "t3"})

	// Assert
	if err != nil {
		t.Fatalf("RollBackTurns: %v", err)
	}
	for _, row := range h.rows(rootFeed()) {
		if turn := row.GetTurn().GetValue(); turn == "t2" || turn == "t3" {
			t.Fatalf("row %s of rolled-back turn %s is still drawn", row.GetId().GetValue(), turn)
		}
	}
	if got := values(h.resolver.RollbackPrompts(testWorkspace)); !slices.Equal(got, []string{promptRowID("t1").GetValue()}) {
		t.Fatalf("RollbackPrompts() = %v, want only t1 left", got)
	}
	if got := h.resolver.FinalResponses(testWorkspace); len(got) > 1 {
		t.Fatalf("FinalResponses() = %v, want at most t1's answer", values(got))
	}
	if !h.hasRecord("info", opRollbackApply) {
		t.Fatalf("records = %+v, want the rollback recorded at INFO", h.records())
	}
}

func TestARowOfARolledBackTurnArrivingLaterIsNotDrawn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)
	if err := h.resolver.RollBackTurns(testWorkspace, []ids.TurnID{"t3"}); err != nil {
		t.Fatalf("RollBackTurns: %v", err)
	}

	// Act: a frame of the dropped turn was already in flight.
	h.liveResponse("u-late", "late words", "t3")

	// Assert
	for _, row := range h.rows(rootFeed()) {
		if row.GetTurn().GetValue() == "t3" {
			t.Fatalf("row %s of the rolled-back turn was drawn", row.GetId().GetValue())
		}
	}
}

// turnRows answers the ids of the root feed's rows of TURN, in feed order.
func turnRows(h *harness, turn string) []string {
	h.t.Helper()
	var out []string
	for _, row := range h.rows(rootFeed()) {
		if row.GetTurn().GetValue() == turn {
			out = append(out, row.GetId().GetValue())
		}
	}
	return out
}

func TestARowOfAHeldTurnIsWithheld(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)
	before := turnRows(h, "t3")
	h.resolver.HoldTurns(testWorkspace, []ids.TurnID{"t3"})

	// Act
	h.liveResponse("u-held", "words during the rollback", "t3")

	// Assert
	if got := turnRows(h, "t3"); !slices.Equal(got, before) {
		t.Fatalf("t3 rows = %v, want the held turn's new row withheld (%v)", got, before)
	}
	if !h.hasRecord("debug", opRollbackHold) {
		t.Fatalf("records = %+v, want the withheld row recorded", h.records())
	}
}

func TestAHoldLeavesOtherTurnsDrawn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)
	before := len(turnRows(h, "t2"))
	h.resolver.HoldTurns(testWorkspace, []ids.TurnID{"t3"})

	// Act
	h.liveResponse("u-t2-more", "more of t2", "t2")

	// Assert
	if got := len(turnRows(h, "t2")); got != before+1 {
		t.Fatalf("t2 rows = %d, want %d: a hold on t3 withheld a row of t2", got, before+1)
	}
}

func TestReleasingAHoldDrawsTheWithheldRowsInOrder(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)
	before := len(turnRows(h, "t3"))
	h.resolver.HoldTurns(testWorkspace, []ids.TurnID{"t3"})
	h.liveResponse("u-first", "first held", "t3")
	h.liveResponse("u-second", "second held", "t3")

	// Act
	h.resolver.ReleaseTurns(testWorkspace, []ids.TurnID{"t3"})

	// Assert
	got := turnRows(h, "t3")
	if len(got) != before+2 {
		t.Fatalf("t3 rows = %v, want both withheld rows drawn after the release", got)
	}
	first := slices.IndexFunc(got, func(id string) bool { return strings.Contains(id, "u-first") })
	second := slices.IndexFunc(got, func(id string) bool { return strings.Contains(id, "u-second") })
	if first < 0 || second < 0 || first > second {
		t.Fatalf("t3 rows = %v, want u-first drawn before u-second", got)
	}
	if !h.hasRecordWith("info", opRollbackHold, "drawn", 2) {
		t.Fatalf("records = %+v, want the release recorded at INFO with the drawn count", h.records())
	}
}

func TestARowAfterAReleaseIsDrawnAtOnce(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)
	h.resolver.HoldTurns(testWorkspace, []ids.TurnID{"t3"})
	h.resolver.ReleaseTurns(testWorkspace, []ids.TurnID{"t3"})
	before := len(turnRows(h, "t3"))

	// Act
	h.liveResponse("u-after", "after the release", "t3")

	// Assert
	if got := len(turnRows(h, "t3")); got != before+1 {
		t.Fatalf("t3 rows = %d, want %d: the released turn is still withheld", got, before+1)
	}
}

func TestRollingBackAHeldTurnDropsItsWithheldRows(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)
	h.resolver.HoldTurns(testWorkspace, []ids.TurnID{"t3"})
	h.liveResponse("u-held", "the interrupted ending", "t3")

	// Act
	if err := h.resolver.RollBackTurns(testWorkspace, []ids.TurnID{"t3"}); err != nil {
		t.Fatalf("RollBackTurns: %v", err)
	}
	h.resolver.ReleaseTurns(testWorkspace, []ids.TurnID{"t3"})

	// Assert
	if got := turnRows(h, "t3"); len(got) != 0 {
		t.Fatalf("t3 rows = %v, want none: a withheld row of a rolled-back turn was drawn", got)
	}
}

func TestARolledBackTurnStaysRolledBackAfterARestart(t *testing.T) {
	// Arrange
	store := &fakeTurnSet{}
	before := newStoredHarness(t, store)
	threeTurns(before)
	if err := before.resolver.RollBackTurns(testWorkspace, []ids.TurnID{"t3"}); err != nil {
		t.Fatalf("RollBackTurns: %v", err)
	}

	// Act: the successor replays the conversation, the dropped branch included.
	after := newStoredHarness(t, store)
	threeTurns(after)

	// Assert
	for _, row := range after.rows(rootFeed()) {
		if row.GetTurn().GetValue() == "t3" {
			t.Fatalf("row %s of the rolled-back turn was drawn after a restart", row.GetId().GetValue())
		}
	}
	if !after.hasRecord("info", opRollbackRestore) {
		t.Fatalf("records = %+v, want the load recorded at INFO", after.records())
	}
}

func TestAFailedRollbackRecordStillRemovesTheRowsAndIsRaised(t *testing.T) {
	// Arrange
	store := &fakeTurnSet{putErr: errors.New("disk full")}
	h := newStoredHarness(t, store)
	threeTurns(h)

	// Act
	err := h.resolver.RollBackTurns(testWorkspace, []ids.TurnID{"t3"})

	// Assert
	if err == nil {
		t.Fatal("RollBackTurns hid a failed record")
	}
	for _, row := range h.rows(rootFeed()) {
		if row.GetTurn().GetValue() == "t3" {
			t.Fatal("the rolled-back turn is still drawn")
		}
	}
	assertRecordedFault(t, h, opRollbackApply, "disk full")
}

func TestAFailedRollbackLoadIsLogged(t *testing.T) {
	// Arrange
	store := &fakeTurnSet{loadErr: errors.New("corrupt page")}

	// Act
	h := newStoredHarness(t, store)

	// Assert
	assertRecordedFault(t, h, opRollbackRestore, "corrupt page")
}

// ---- LiveDetachedIn ----

func TestLiveDetachedInDoesNotCountASettledDetachedHead(t *testing.T) {
	// Arrange: a detached subagent, live in t1, then settled.
	h := newHarness(t)
	h.deliverPromptAt("t1", "go look", 1_000)
	created := &conversationv1.AgentId{Value: "agent-explore"}
	h.spawnSubagent("spawn-1", created, "Explore", "map the daemon")
	h.detachWork("work-1", "spawn-1", kinds.Subagent(created))
	if got := h.resolver.LiveDetachedIn(testWorkspace, []ids.TurnID{"t1"}); got != 1 {
		t.Fatalf("LiveDetachedIn() = %d before settling, want 1", got)
	}

	// Act
	h.settleSubagent("spawn-1", created, nil)

	// Assert
	if got := h.resolver.LiveDetachedIn(testWorkspace, []ids.TurnID{"t1"}); got != 0 {
		t.Fatalf("LiveDetachedIn() = %d after settling, want 0", got)
	}
}

func TestLiveDetachedInDoesNotCountOtherTurns(t *testing.T) {
	// Arrange: a live detached subagent drawn in t1.
	h := newHarness(t)
	h.deliverPromptAt("t1", "go look", 1_000)
	created := &conversationv1.AgentId{Value: "agent-explore"}
	h.spawnSubagent("spawn-1", created, "Explore", "map the daemon")
	h.detachWork("work-1", "spawn-1", kinds.Subagent(created))

	// Act: asking about a different turn.
	got := h.resolver.LiveDetachedIn(testWorkspace, []ids.TurnID{"t2"})

	// Assert
	if got != 0 {
		t.Fatalf("LiveDetachedIn([t2]) = %d, want 0 for a head drawn in t1", got)
	}
}

func TestLiveDetachedInSumsAcrossMultipleNamedTurns(t *testing.T) {
	// Arrange: one live detached subagent in t1, another in t2.
	h := newHarness(t)
	h.deliverPromptAt("t1", "go look", 1_000)
	first := &conversationv1.AgentId{Value: "agent-explore-1"}
	h.spawnSubagent("spawn-1", first, "Explore", "map the daemon")
	h.detachWork("work-1", "spawn-1", kinds.Subagent(first))

	h.deliverPromptAt("t2", "go look again", 2_000)
	second := &conversationv1.AgentId{Value: "agent-explore-2"}
	h.spawnSubagent("spawn-2", second, "Explore", "map it again")
	h.detachWork("work-2", "spawn-2", kinds.Subagent(second))

	// Act
	got := h.resolver.LiveDetachedIn(testWorkspace, []ids.TurnID{"t1", "t2"})

	// Assert
	if got != 2 {
		t.Fatalf("LiveDetachedIn([t1 t2]) = %d, want 2 (one live head per turn)", got)
	}
}

func TestLiveDetachedInDoesNotCountAMonitor(t *testing.T) {
	// Arrange: a monitor, footer-only by design (AgentMonitor is "FOOTER-ONLY:
	// no feed bubble exists", monitorActivity's own doc comment), started in
	// t1 and then detached — exactly as TestACreatedMonitorsAnnouncementDrawsNoRowOfItsOwn
	// and TestADetachmentNamingAFooterOnlyUnitIsNotWarnedWhenTheTurnEnds arrange
	// one. It draws no feed row anywhere, so there is nothing for the feed to
	// hold live, though the rollback's files-restore would stop it too.
	h := newHarness(t)
	h.deliverPromptAt("t1", "watch the build", 1_000)
	h.resolver.OnActivity(testWorkspace, mainAgent(), monitorActivity("mon-1"), nil, nil)
	h.detachWork("work-1", "mon-1", kinds.Monitor())

	// Act
	got := h.resolver.LiveDetachedIn(testWorkspace, []ids.TurnID{"t1"})

	// Assert
	if got != 0 {
		t.Fatalf("LiveDetachedIn([t1]) = %d, want 0: a monitor has no detached head", got)
	}
}

func TestLiveDetachedInCountsLiveDetachedSubagentsAndShellsOfTheNamedTurns(t *testing.T) {
	// Arrange: one live detached subagent and one live detached shell, both
	// started in t1.
	h := newHarness(t)
	h.deliverPromptAt("t1", "start background work", 1_000)
	h.spawnSubagent("toolu_sub", &conversationv1.AgentId{Value: "agent-sub"}, "Explore", "look around")
	h.detachWork("work-sub", "toolu_sub", kinds.Subagent(&conversationv1.AgentId{Value: "agent-sub"}))
	h.send(bashCall("toolu_bash", "npm test"))
	h.detachWork("work-bash", "toolu_bash", kinds.Bash())

	// Act
	got := h.resolver.LiveDetachedIn(testWorkspace, []ids.TurnID{"t1"})

	// Assert
	if got != 2 {
		t.Fatalf("LiveDetachedIn() = %d, want 2 (one subagent, one shell)", got)
	}
}

func TestLiveDetachedInDoesNotCountASubagentThatLeftTheLiveSet(t *testing.T) {
	// Arrange: a live detached subagent started in t1, whose shim was then
	// killed: the live set held it and was republished without it.
	h := newHarness(t)
	h.deliverPromptAt("t1", "start background work", 1_000)
	h.spawnSubagent("toolu_sub", &conversationv1.AgentId{Value: "agent-sub"}, "Explore", "look around")
	h.detachWork("work-sub", "toolu_sub", kinds.Subagent(&conversationv1.AgentId{Value: "agent-sub"}))
	h.resolver.OnLiveWorkChanged(testWorkspace, liveAgents("agent-sub"))
	h.resolver.OnLiveWorkChanged(testWorkspace, liveAgents())

	// Act
	got := h.resolver.LiveDetachedIn(testWorkspace, []ids.TurnID{"t1"})

	// Assert: nothing is left for a rollback to stop.
	if got != 0 {
		t.Fatalf("LiveDetachedIn() = %d, want 0 once the subagent left the live set", got)
	}
}

// assertRecordedFault asserts an ERROR record of op naming cause, and a warning
// raised under op.
func assertRecordedFault(t *testing.T, h *harness, op, cause string) {
	t.Helper()
	found := false
	for _, record := range h.records() {
		if record.Level == "error" && record.Operation == op {
			for _, v := range record.Context {
				if s, ok := v.(string); ok && strings.Contains(s, cause) {
					found = true
				}
			}
		}
	}
	if !found {
		t.Fatalf("records = %+v, want an ERROR %s naming %q", h.records(), op, cause)
	}
}

func TestRollbackChoicesAreTheReachablePromptsOldestFirstWithTheirWords(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)

	// Act
	got := h.resolver.RollbackChoices(testWorkspace)

	// Assert
	if len(got) != 3 {
		t.Fatalf("RollbackChoices() holds %d prompts, want 3", len(got))
	}
	for i, turn := range []string{"t1", "t2", "t3"} {
		if got[i].Turn != ids.TurnID(turn) || got[i].Row.GetValue() != promptRowID(turn).GetValue() {
			t.Fatalf("choice %d = %s %s, want turn %s", i, got[i].Turn, got[i].Row.GetValue(), turn)
		}
		if text := got[i].Said.GetContent().GetBlocks()[0].GetText().GetText(); text != "question "+turn {
			t.Fatalf("choice %d said %q, want %q", i, text, "question "+turn)
		}
	}
}

func TestRollbackChoicesAreEmptyForAWorkspaceTheFeedNeverSaw(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	got := h.resolver.RollbackChoices(ids.WorkspaceID("never-seen"))

	// Assert
	if len(got) != 0 {
		t.Fatalf("RollbackChoices() = %d prompts, want none", len(got))
	}
}

func TestPromptFollowed(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		row     *frontendv1.FeedId
		want    bool
	}{
		{
			name:    "a prompt nothing has answered is bare",
			arrange: func(h *harness) { h.deliverPromptAt("t1", "first", 1_000) },
			row:     promptRowID("t1"),
		},
		{
			name: "a response bubble after the prompt follows it",
			arrange: func(h *harness) {
				h.deliverPromptAt("t1", "first", 1_000)
				h.sendAt(responseSuccessActivity("u1", "answer"), 1_010)
			},
			row:  promptRowID("t1"),
			want: true,
		},
		{
			name: "a turn's end marker alone does not follow it",
			arrange: func(h *harness) {
				h.deliverPromptAt("t1", "first", 1_000)
				h.concludeWithoutAnswer("t1")
			},
			row: promptRowID("t1"),
		},
		{
			name: "output before the prompt does not follow it",
			arrange: func(h *harness) {
				h.deliverPromptAt("t1", "first", 1_000)
				h.sendAt(responseSuccessActivity("u1", "answer"), 1_010)
				h.deliverPromptAt("t2", "second", 1_100)
			},
			row: promptRowID("t2"),
		},
		{
			name:    "a row the root feed does not hold follows nothing",
			arrange: func(h *harness) { h.deliverPromptAt("t1", "first", 1_000) },
			row:     &frontendv1.FeedId{Value: "row|not-drawn"},
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tc.arrange(h)

			// Act
			got := h.resolver.PromptFollowed(testWorkspace, tc.row)

			// Assert
			if got != tc.want {
				t.Fatalf("PromptFollowed() = %v, want %v", got, tc.want)
			}
		})
	}
}

func TestAPinnedRowAfterThePromptDoesNotFollowIt(t *testing.T) {
	// Arrange: a pinned row stands at the feed's bottom whatever it belongs to.
	h := newHarness(t)
	h.deliverPromptAt("t1", "first", 1_000)
	h.sendAt(responseSuccessActivity("u1", "answer"), 1_010)
	h.resolver.mu.Lock()
	f := h.resolver.feed(h.resolver.state(testWorkspace), rootFeed())
	id := h.responseRowID("u1")
	rank := f.rank[id]
	rank.key = string(feedorder.ClassPin) + rank.key
	f.rank[id] = rank
	h.resolver.mu.Unlock()

	// Act
	got := h.resolver.PromptFollowed(testWorkspace, promptRowID("t1"))

	// Assert
	if got {
		t.Fatal("PromptFollowed() counted a pinned row, want false")
	}
}

func TestAnswersPromptIsTheAgentOutputKinds(t *testing.T) {
	tests := []struct {
		name string
		row  *frontendv1.FeedRow
		want bool
	}{
		{name: "an activity row", row: &frontendv1.FeedRow{Row: &frontendv1.FeedRow_Activity{}}, want: true},
		{name: "a detached subagent", row: &frontendv1.FeedRow{Row: &frontendv1.FeedRow_DetachedSubagent{}}, want: true},
		{name: "a shell head", row: &frontendv1.FeedRow{Row: &frontendv1.FeedRow_ShellHead{}}, want: true},
		{name: "a permission card", row: &frontendv1.FeedRow{Row: &frontendv1.FeedRow_Permission{}}, want: true},
		{name: "a question card", row: &frontendv1.FeedRow{Row: &frontendv1.FeedRow_Question{}}, want: true},
		{name: "a turn's end", row: &frontendv1.FeedRow{Row: &frontendv1.FeedRow_TurnEnded{}}},
		{name: "a separation", row: &frontendv1.FeedRow{Row: &frontendv1.FeedRow_Separation{}}},
		{name: "a user prompt", row: &frontendv1.FeedRow{Row: &frontendv1.FeedRow_UserPrompt{}}},
		{name: "a peer message", row: &frontendv1.FeedRow{Row: &frontendv1.FeedRow_PeerMessage{}}},
		{name: "a command panel", row: &frontendv1.FeedRow{Row: &frontendv1.FeedRow_CommandPanel{}}},
		{name: "a subagent hand-back badge", row: &frontendv1.FeedRow{Row: &frontendv1.FeedRow_SubagentHandback{}}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := answersPrompt(tc.row)

			// Assert
			if got != tc.want {
				t.Fatalf("answersPrompt() = %v, want %v", got, tc.want)
			}
		})
	}
}

// settle states how a rollback dropping TURNS settled, as the shim does.
func settle(h *harness, outcome any, turns ...string) {
	h.t.Helper()
	settled := &conversationv1.SessionRollbackSettled{}
	for _, turn := range turns {
		settled.DroppedTurns = append(settled.DroppedTurns, &conversationv1.TurnId{Value: turn})
	}
	switch o := outcome.(type) {
	case *conversationv1.SessionRollbackSettled_ResumedAtCut:
		settled.Outcome = o
	case *conversationv1.SessionRollbackSettled_Refused:
		settled.Outcome = o
	case *conversationv1.SessionRollbackSettled_Failed:
		settled.Outcome = o
	case nil:
	default:
		h.t.Fatalf("settle: %T is no outcome arm", outcome)
	}
	h.resolver.OnSessionUpdate(testWorkspace, &conversationv1.SessionUpdate{
		Update: &conversationv1.SessionUpdate_RollbackSettled{RollbackSettled: settled}})
}

var (
	resumedAtCut = &conversationv1.SessionRollbackSettled_ResumedAtCut{ResumedAtCut: &conversationv1.SessionRollbackResumedAtCut{}}
	refused      = &conversationv1.SessionRollbackSettled_Refused{Refused: &conversationv1.SessionRollbackRefused{VendorMessage: "Resume rejected"}}
	failedBoot   = &conversationv1.SessionRollbackSettled_Failed{Failed: &conversationv1.SessionRollbackFailed{Detail: "did not boot"}}
)

// cutMade holds TURNS and takes their drawn rows off, as the verb does once
// the shim answers its cut.
func cutMade(h *harness, turns ...ids.TurnID) {
	h.t.Helper()
	h.resolver.HoldTurns(testWorkspace, turns)
	h.resolver.WithholdDrawnTurns(testWorkspace, turns)
}

// rootOrder answers every root-feed row id, in feed order.
func rootOrder(h *harness) []string {
	h.t.Helper()
	var out []string
	for _, row := range h.rows(rootFeed()) {
		out = append(out, row.GetId().GetValue())
	}
	return out
}

func TestWithholdingDrawnRowsTakesTheHeldTurnsRowsOffTheFeed(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)
	t2 := turnRows(h, "t2")

	// Act
	cutMade(h, "t3")

	// Assert
	if got := turnRows(h, "t3"); len(got) != 0 {
		t.Fatalf("t3 rows = %v, want none drawn while the rollback settles", got)
	}
	if got := turnRows(h, "t2"); !slices.Equal(got, t2) {
		t.Fatalf("t2 rows = %v, want %v untouched", got, t2)
	}
	if !h.hasRecordWith("info", opRollbackHold, "withheld", 2) {
		t.Fatalf("records = %+v, want the withholding recorded with its count", h.records())
	}
}

// removalsOf reads ROWS until it has seen N removals, and answers them.
func removalsOf(t *testing.T, rows <-chan *frontendv1.FeedRow, n int) []*frontendv1.FeedRow {
	t.Helper()
	var out []*frontendv1.FeedRow
	for len(out) < n {
		if row := <-rows; row.GetRemoved() != nil {
			out = append(out, row)
		}
	}
	return out
}

func TestRollbackRemovalsSayTheirTurnWasRolledBack(t *testing.T) {
	cases := []struct {
		name string
		act  func(h *harness)
	}{
		{name: "withheld when the cut is made", act: func(h *harness) { cutMade(h, "t3") }},
		{name: "retired for good by RollBackTurns", act: func(h *harness) {
			if err := h.resolver.RollBackTurns(testWorkspace, []ids.TurnID{"t3"}); err != nil {
				h.t.Fatalf("RollBackTurns: %v", err)
			}
		}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			threeTurns(h)
			rows := h.openRootTail()

			// Act
			tc.act(h)

			// Assert
			for _, removal := range removalsOf(t, rows, 2) {
				if removal.GetRemoved().GetRolledBack() == nil {
					t.Fatalf("removal of %s carries no rolled_back, want the rollback stated", removal.GetId().GetValue())
				}
			}
			if !h.hasRecordWith("info", "daemon.feed.row_retired", "rolled_back", true) {
				t.Fatalf("records = %+v, want the retirement recorded as a rollback's", h.records())
			}
		})
	}
}

func TestWithholdingDrawnRowsLeavesATurnNotHeldDrawn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)
	before := turnRows(h, "t3")

	// Act
	h.resolver.WithholdDrawnTurns(testWorkspace, []ids.TurnID{"t3"})

	// Assert
	if got := turnRows(h, "t3"); !slices.Equal(got, before) {
		t.Fatalf("t3 rows = %v, want %v: a turn no rollback holds stays drawn", got, before)
	}
}

func TestASettleResumedAtTheCutRemovesTheWithheldTurnsForGood(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)
	cutMade(h, "t3")

	// Act
	settle(h, resumedAtCut, "t3")
	h.liveResponse("u-late", "late words", "t3")

	// Assert
	if got := turnRows(h, "t3"); len(got) != 0 {
		t.Fatalf("t3 rows = %v, want the rolled-back turn gone for good", got)
	}
	if got := values(h.resolver.RollbackPrompts(testWorkspace)); slices.Contains(got, promptRowID("t3").GetValue()) {
		t.Fatalf("RollbackPrompts() = %v, want t3's prompt gone", got)
	}
}

func TestASettleTheVendorRefusedDrawsTheRowsBackWhereTheyStood(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)
	before := rootOrder(h)
	cutMade(h, "t2")

	// Act
	settle(h, refused, "t2")

	// Assert
	if got := rootOrder(h); !slices.Equal(got, before) {
		t.Fatalf("root rows = %v, want %v: the refused rollback's rows back where they stood", got, before)
	}
	named := false
	for _, record := range h.records() {
		if text, ok := record.Context["vendor_message"].(string); ok && record.Level == "warn" && record.Operation == opRollbackApply && strings.Contains(text, "Resume rejected") {
			named = true
		}
	}
	if !named {
		t.Fatalf("records = %+v, want the refusal recorded at WARN naming the vendor's words", h.records())
	}
}

func TestASettleWhoseRestartFailedDrawsTheRowsBackAndRecordsAnError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)
	before := rootOrder(h)
	cutMade(h, "t3")

	// Act
	settle(h, failedBoot, "t3")

	// Assert
	if got := rootOrder(h); !slices.Equal(got, before) {
		t.Fatalf("root rows = %v, want %v", got, before)
	}
	if !h.hasRecord("error", opRollbackApply) {
		t.Fatalf("records = %+v, want an error", h.records())
	}
}

func TestASettleForTurnsTheFeedDoesNotHoldChangesNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)
	before := rootOrder(h)

	// Act
	settle(h, resumedAtCut, "t3")

	// Assert
	if got := rootOrder(h); !slices.Equal(got, before) {
		t.Fatalf("root rows = %v, want %v: no rollback of t3 was held", got, before)
	}
	if !h.hasRecordWith("info", opRollbackApply, "held", 0) {
		t.Fatalf("records = %+v, want the unheld settle recorded", h.records())
	}
}

func TestASettleWithNoOutcomeDrawsTheRowsBackAndRecordsTheBreach(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)
	before := rootOrder(h)
	cutMade(h, "t3")

	// Act
	settle(h, nil, "t3")

	// Assert
	if got := rootOrder(h); !slices.Equal(got, before) {
		t.Fatalf("root rows = %v, want %v", got, before)
	}
	if !h.hasRecord("error", opRollbackApply) {
		t.Fatalf("records = %+v, want the breach recorded at ERROR", h.records())
	}
}

func TestAnsweredSince(t *testing.T) {
	// afterBirth is a moment past the harness's own clock, when its feed state
	// was born, so every moment below is one the feed was watching.
	const afterBirth = int64(1_800_000_000_000)
	tests := []struct {
		name    string
		arrange func(h *harness)
		// atMs is the moment asked about, after afterBirth.
		atMs int64
		want bool
	}{
		{
			name: "output drawn live after the moment answered it",
			arrange: func(h *harness) {
				h.nowMs = afterBirth + 1_000
				h.deliverPromptAt("t1", "first", 1_000)
				h.nowMs = afterBirth + 2_000
				h.sendAt(responseSuccessActivity("u1", "answer"), 2_000)
			},
			atMs: 1_500,
			want: true,
		},
		{
			name: "output drawn live the instant of the moment answered it",
			arrange: func(h *harness) {
				h.nowMs = afterBirth + 1_000
				h.deliverPromptAt("t1", "first", 1_000)
				h.nowMs = afterBirth + 2_000
				h.sendAt(responseSuccessActivity("u1", "answer"), 2_000)
			},
			atMs: 2_000,
			want: true,
		},
		{
			name: "output drawn live before the moment did not answer it",
			arrange: func(h *harness) {
				h.nowMs = afterBirth + 1_000
				h.deliverPromptAt("t1", "first", 1_000)
				h.nowMs = afterBirth + 2_000
				h.sendAt(responseSuccessActivity("u1", "answer"), 2_000)
			},
			atMs: 2_500,
		},
		{
			name: "a prompt row alone is not an answer",
			arrange: func(h *harness) {
				h.nowMs = afterBirth + 1_000
				h.deliverPromptAt("t1", "first", 1_000)
				h.nowMs = afterBirth + 2_000
				h.deliverPromptAt("t2", "second", 2_000)
			},
			atMs: 1_500,
		},
		{
			name: "a turn's end marker is not an answer",
			arrange: func(h *harness) {
				h.nowMs = afterBirth + 1_000
				h.deliverPromptAt("t1", "first", 1_000)
				h.nowMs = afterBirth + 2_000
				h.concludeWithoutAnswer("t1")
			},
			atMs: 1_500,
		},
		{
			name: "a replayed history page draws what happened before, not an answer",
			arrange: func(h *harness) {
				h.nowMs = afterBirth + 1_000
				h.deliverPromptAt("t9", "live", 1_000)
				h.nowMs = afterBirth + 2_000
				h.replay(placedPage(&conversationv1.HistoryFloor{},
					pagedEntry{atMs: 200, entry: frameEntry(mainAgent(), &conversationv1.AgentUpdate{
						Update: &conversationv1.AgentUpdate_Activity{Activity: settledResponse("unit-1", "the answer")},
					})},
					pagedEntry{atMs: 100, entry: promptEntry("turn-1", "the prompt")},
				))
			},
			atMs: 1_500,
		},
		{
			name: "a moment before a reset cannot be vouched for",
			arrange: func(h *harness) {
				h.nowMs = afterBirth + 1_000
				h.deliverPromptAt("t1", "first", 1_000)
				h.nowMs = afterBirth + 2_000
				h.reset()
			},
			atMs: 1_500,
			want: true,
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tc.arrange(h)

			// Act
			got := h.resolver.AnsweredSince(testWorkspace, time.UnixMilli(afterBirth+tc.atMs))

			// Assert
			if got != tc.want {
				t.Fatalf("AnsweredSince(%d) = %v, want %v", tc.atMs, got, tc.want)
			}
		})
	}
}

func TestAnsweredSinceCannotVouchForAMomentBeforeTheFeedBeganWatching(t *testing.T) {
	// Arrange: the harness's feed state is born at its clock's reading.
	h := newHarness(t)
	h.deliverPromptAt("t1", "first", 1_000)

	// Act
	got := h.resolver.AnsweredSince(testWorkspace, time.UnixMilli(h.nowMs-1))

	// Assert
	if !got {
		t.Fatal("AnsweredSince() = false for a moment before the feed was watching, want true")
	}
}

func TestAnsweredSinceCannotVouchForAWorkspaceTheFeedNeverSaw(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	got := h.resolver.AnsweredSince(ids.WorkspaceID("never-seen"), time.UnixMilli(h.nowMs))

	// Assert
	if !got {
		t.Fatal("AnsweredSince() = false for a workspace the feed never saw, want true")
	}
}

// deliverCreationPrompt delivers TURN's prompt as the one a workspace was
// created with (conversation.v1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_CREATED).
func deliverCreationPrompt(h *harness, turn, text string, atMs int64) {
	h.t.Helper()
	h.resolver.OnPrompt(testWorkspace, mainAgent(), &conversationv1.AgentPrompt{
		Id:     &conversationv1.TurnId{Value: turn},
		Agent:  mainAgent(),
		Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_WORKSPACE_CREATED,
		Said: &conversationv1.UserSaid{Content: &conversationv1.UserContent{
			Blocks: []*conversationv1.UserContentBlock{textBlock(text)},
		}},
	}, placeAt(atMs))
}

func TestRollbackTargetOfTheFirstPromptIsEveryTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	threeTurns(h)

	// Act
	target, ok := h.resolver.RollbackTarget(testWorkspace, promptRowID("t1"))

	// Assert
	if !ok {
		t.Fatal("RollbackTarget(t1) found no target for the conversation's first prompt")
	}
	if !slices.Equal(target.Turns, []ids.TurnID{"t1", "t2", "t3"}) {
		t.Fatalf("turns = %v, want [t1 t2 t3]", target.Turns)
	}
}

func TestRollbackTargetReachesAWorkspaceCreationPrompt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	deliverCreationPrompt(h, "t1", "the task", 1_000)

	// Act
	target, ok := h.resolver.RollbackTarget(testWorkspace, promptRowID("t1"))

	// Assert
	if !ok {
		t.Fatal("RollbackTarget(t1) found no target for the workspace's creation prompt")
	}
	if !slices.Equal(target.Turns, []ids.TurnID{"t1"}) {
		t.Fatalf("turns = %v, want [t1]", target.Turns)
	}
	if got := target.Said.GetContent().GetBlocks()[0].GetText().GetText(); got != "the task" {
		t.Fatalf("said = %q, want the creation prompt as said", got)
	}
}

func TestASettledFirstPromptRollbackLeavesTheFeedEmpty(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(h *harness)
		turns   []ids.TurnID
	}{
		{name: "after its turns ended", arrange: threeTurns, turns: []ids.TurnID{"t1", "t2", "t3"}},
		{name: "while its unanswered turn runs", arrange: func(h *harness) {
			h.deliverPromptAt("t1", "the first prompt", 1_000)
		}, turns: []ids.TurnID{"t1"}},
		{name: "of a creation prompt", arrange: func(h *harness) {
			deliverCreationPrompt(h, "t1", "the task", 1_000)
			h.liveResponse("u-t1", "answer t1", "t1")
		}, turns: []ids.TurnID{"t1"}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tc.arrange(h)
			cutMade(h, tc.turns...)
			dropped := make([]string, 0, len(tc.turns))
			for _, turn := range tc.turns {
				dropped = append(dropped, string(turn))
			}

			// Act
			settle(h, resumedAtCut, dropped...)
			h.resolver.OnSessionUpdate(testWorkspace, &conversationv1.SessionUpdate{
				Update: &conversationv1.SessionUpdate_IdentityRotated{IdentityRotated: &conversationv1.SessionIdentityRotated{
					PreviousVendorSessionId: "old", VendorSessionId: "fresh",
				}}})

			// Assert
			if got := rootOrder(h); len(got) != 0 {
				t.Fatalf("root rows = %v, want an empty conversation", got)
			}
			if got := h.resolver.RollbackPrompts(testWorkspace); len(got) != 0 {
				t.Fatalf("RollbackPrompts() = %v, want none", values(got))
			}
		})
	}
}
