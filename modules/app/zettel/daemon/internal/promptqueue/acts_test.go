package promptqueue

import (
	"context"
	"errors"
	"fmt"
	"slices"
	"strings"
	"testing"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/classifier"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/shimlife"
	"zettel/daemon/internal/wsm"
)

func TestSubmitSessionActRefusesAKindThePathDoesNotCarry(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: "reboot"})
	// Assert
	if err == nil {
		t.Fatal("an act kind the path does not carry must be refused")
	}
}

func TestSubmitSessionActSetsTheModelWhenThePathIsClear(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActSetModel, Value: "opus"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	// Assert
	if len(h.sender.models) != 1 || h.sender.models[0] != "opus" {
		t.Fatalf("models = %v, want the requested model", h.sender.models)
	}
}

func TestSubmitSessionActSetsThePermissionModeWhenThePathIsClear(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActSetPermissionMode, Value: "auto"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	// Assert
	if len(h.sender.modes) != 1 || h.sender.modes[0] != "auto" {
		t.Fatalf("modes = %v, want the requested mode", h.sender.modes)
	}
}

func TestSubmitSessionActSetsThePermissionModeDuringARunningTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	// Act
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActSetPermissionMode, Value: "plan"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	// Assert
	if len(h.sender.modes) != 1 || h.sender.modes[0] != "plan" {
		t.Fatalf("modes = %v, want the mode applied at once beside the running turn", h.sender.modes)
	}
}

func TestSubmitSessionActSetsThePermissionModeUnderAStandingHold(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.schedule = &wsm.DrainSchedule{SetAt: instant}
	h.lease(wsm.HolderDrain, wsm.PolicyHold)
	// Act
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActSetPermissionMode, Value: "plan"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	// Assert
	if len(h.sender.modes) != 1 || h.sender.modes[0] != "plan" {
		t.Fatalf("modes = %v, want the mode applied at once under the hold", h.sender.modes)
	}
}

func TestSubmitSessionActQueuesBehindARunningTurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	// Act
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActSetModel, Value: "opus"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	// Assert
	if len(h.sender.models) != 0 {
		t.Fatal("an act may never overtake the turn already running")
	}
}

func TestSubmitSessionActQueuesBehindAStandingHold(t *testing.T) {
	// Arrange: a prompt is held under the drain lease, so the act waits too.
	h := newHarness(t)
	h.db.schedule = &wsm.DrainSchedule{SetAt: instant}
	h.lease(wsm.HolderDrain, wsm.PolicyHold)
	if _, err := h.q.Submit(context.Background(), submission("t1", "hello")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	// Act
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActSetModel, Value: "opus"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	// Assert
	if len(h.sender.models) != 0 {
		t.Fatal("an act may never overtake a prompt the user already queued")
	}
}

func TestAQueuedActRunsAtTheTurnsEnd(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActSetModel, Value: "opus"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	// Assert
	if len(h.sender.models) != 1 || h.sender.models[0] != "opus" {
		t.Fatalf("models = %v, want the queued act delivered at the turn's end", h.sender.models)
	}
}

func TestAHeldActWaitsBehindThePromptHeldBeforeIt(t *testing.T) {
	// Arrange: first in, first out across prompts and acts (owner rule,
	// 2026-09-30): the prompt was held first, so it runs first.
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	heldPrompt(t, h, "t1", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActSetModel, Value: "opus"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}

	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Assert
	if started := h.sender.started(); len(started) != 1 || started[0] != "t1" {
		t.Fatalf("started = %v, want the prompt held first delivered first", started)
	}
	if len(h.sender.models) != 0 {
		t.Fatalf("models = %v, want the act still waiting behind the prompt", h.sender.models)
	}
}

func TestAHeldActIsAppliedAtTheEndOfThePromptAheadOfIt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	heldPrompt(t, h, "t1", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActSetModel, Value: "opus"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Act
	h.q.OnTurnEnded(theWorkspace, "t1", wsm.CloseCompleted)

	// Assert
	if len(h.sender.models) != 1 || h.sender.models[0] != "opus" {
		t.Fatalf("models = %v, want the act applied after the prompt ahead of it", h.sender.models)
	}
}

func TestAHeldActIsOnTheTrayInOrder(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	heldPrompt(t, h, "t1", classifier.Verdict{Route: classifier.RouteQueue, Reason: "independent"})

	// Act
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActSetModel, Value: "opus"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}

	// Assert
	standing, err := h.db.HeldPrompts(context.Background(), theWorkspace)
	if err != nil || len(standing) != 2 || standing[0].Turn != "t1" || standing[1].Act == nil || standing[1].Act.Value != "opus" {
		t.Fatalf("standing = (%+v, %v), want the prompt then the held model change", standing, err)
	}
}

func TestAContextCutIsDeliveredAsATurn(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace,
		Act{Kind: ActClear, Turn: "cut-1", Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	// Assert
	if started := h.sender.started(); len(started) != 1 || started[0] != "cut-1" {
		t.Fatalf("started = %v, want the caller's minted turn", started)
	}
	if got := saidText(h.sender.said[0]); got != "/clear" {
		t.Fatalf("text = %q, want the literal the CLI answers", got)
	}
}

func TestAContextCutCarriesItsArgument(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace,
		Act{Kind: ActCompact, Turn: "cut-1", Value: "focus on the tests"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	// Assert
	if got := saidText(h.sender.said[0]); got != "/compact focus on the tests" {
		t.Fatalf("text = %q, want the command and its argument", got)
	}
}

func TestAContextCutEarnsNoMirroredUserPromptRow(t *testing.T) {
	// Arrange: a recognized command earns no user message.
	h := newHarness(t)
	// Act
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActClear, Turn: "cut-1"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	// Assert
	if len(h.feed.mirrored()) != 0 {
		t.Fatal("a recognized command earns no user-prompt row")
	}
}

func TestAContextCutHandsItsTurnToTheWatcher(t *testing.T) {
	// Arrange
	h := newHarness(t)
	// Act
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActClear, Turn: "cut-1"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	// Assert
	if h.watcher.handovers() != 1 {
		t.Fatalf("handovers = %d, want the cut's turn handed over", h.watcher.handovers())
	}
}

func TestARefusedContextCutClearsTheUninterruptibleMark(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.startErr = errors.New("the vendor query is dead")
	// Act
	err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActClear, Turn: "cut-1"})
	// Assert
	if err == nil {
		t.Fatal("a refused context cut must be surfaced")
	}
	if cut, ok := h.q.runningCut(theWorkspace); ok {
		t.Fatalf("running cut = %+v, want it retired", cut)
	}
}

// A /clear IS REFLECTED IN THE FEED ON RECEIPT, before the shim is asked: the
// receipt call fires so the divider and the cleared feed appear at once.
func TestAClearReflectsInTheFeedBeforeTheShim(t *testing.T) {
	// Arrange: capture the feed's clear-received turns AT the shim call.
	h := newHarness(t)
	var receivedAtShim []ids.TurnID
	h.sender.startHook = func() { receivedAtShim = h.feed.clearReceivedTurns() }

	// Act
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace,
		Act{Kind: ActClear, Turn: "cut-1"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}

	// Assert: the feed already knew about the clear when StartTurn was entered.
	if len(receivedAtShim) != 1 || receivedAtShim[0] != "cut-1" {
		t.Fatalf("clear-received at StartTurn = %v, want the clear reflected before the shim", receivedAtShim)
	}
}

// A /compact REGISTERS AS A DIRECTIVE ON RECEIPT so it draws no prompt bubble.
func TestACompactRegistersAsADirectiveOnReceipt(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace,
		Act{Kind: ActCompact, Turn: "cut-1"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}

	// Assert
	if got := h.feed.compactReceivedTurns(); len(got) != 1 || got[0] != "cut-1" {
		t.Fatalf("compact-received = %v, want the compact registered", got)
	}
	if got := h.feed.clearReceivedTurns(); len(got) != 0 {
		t.Fatalf("clear-received = %v, want a compact to draw no clear divider", got)
	}
}

// A REFUSED CLEAR RETIRES ITS OPTIMISTIC DIVIDER, so the feed recovers rather
// than keeping a phantom red bar for a clear that never ran.
func TestARefusedClearRetiresItsDivider(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.startErr = errors.New("the vendor query is dead")

	// Act
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace,
		Act{Kind: ActClear, Turn: "cut-1"}); err == nil {
		t.Fatal("a refused context cut must be surfaced")
	}

	// Assert
	if got := h.feed.cutAbortedTurns(); len(got) != 1 || got[0] != "cut-1" {
		t.Fatalf("cut-aborted = %v, want the optimistic divider retired", got)
	}
}

func TestSubmitSessionActSurfacesARefusedModelChange(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.sender.setModelErr = errors.New("the model is not served")
	// Act
	err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActSetModel, Value: "nope"})
	// Assert
	if err == nil {
		t.Fatal("a refused model change must be surfaced")
	}
}

// TestAContextCutTellsTheFooterWhatItCarries pins the footer's act: nothing on
// the shim's streams states what a turn is FOR, so without this a /clear draws
// as thinking·submitting rather than as clearing.
func TestAContextCutTellsTheFooterWhatItCarries(t *testing.T) {
	tests := []struct {
		name string
		kind string
		want footer.SessionAct
	}{
		{name: "clear", kind: ActClear, want: footer.ActClear},
		{name: "compact", kind: ActCompact, want: footer.ActCompact},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{
				Kind: tc.kind, Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT,
			}); err != nil {
				t.Fatalf("SubmitSessionAct: %v", err)
			}

			// Assert
			turns := h.footer.startedTurns()
			if len(turns) != 1 || turns[0] == nil {
				t.Fatalf("footer turn facts = %v, want exactly one", turns)
			}
			if turns[0].Act != tc.want {
				t.Fatalf("footer act = %v, want %v", turns[0].Act, tc.want)
			}
		})
	}
}

func TestAContextCutTellsTheRosterWhatItCarriesBeforeTheShimStarts(t *testing.T) {
	tests := []struct {
		name string
		kind string
		want footer.SessionAct
	}{
		{name: "clear", kind: ActClear, want: footer.ActClear},
		{name: "compact", kind: ActCompact, want: footer.ActCompact},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			var atStart []*footer.TurnStarted
			h.sender.startHook = func() { atStart = h.sidebar.rosterTurns() }

			// Act
			if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{
				Kind: tc.kind, Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT,
			}); err != nil {
				t.Fatalf("SubmitSessionAct: %v", err)
			}

			// Assert
			if len(atStart) != 1 || atStart[0] == nil || atStart[0].Act != tc.want {
				t.Fatalf("roster turn facts when the shim was asked = %v, want one carrying %v", atStart, tc.want)
			}
			if turns := h.sidebar.rosterTurns(); len(turns) != 1 {
				t.Fatalf("roster turn facts = %v, want the cut's one, never cleared by a started cut", turns)
			}
		})
	}
}

// --- nothing overtakes a running /clear or /compact ------------------------

// cutRunsWithAnInterjectingPromptHeld starts a context cut down the one path,
// then submits a prompt the classifier would mark interject while it runs.
func cutRunsWithAnInterjectingPromptHeld(t *testing.T, h *harness, kind string) {
	t.Helper()
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: kind, Turn: "cut-1"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	h.watcher.running("cut-1")
	h.judge.verdict = classifier.Verdict{Route: classifier.RouteInterrupt, Reason: "it countermands the work"}
	if _, err := h.q.Submit(context.Background(), submission("t1", "actually, do it the other way")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()
}

var contextCutKinds = []struct {
	name string
	kind string
}{
	{name: "/compact", kind: ActCompact},
	{name: "/clear", kind: ActClear},
}

func TestAPromptHeldDuringAContextCutDoesNotInterruptIt(t *testing.T) {
	for _, tt := range contextCutKinds {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			// Act
			cutRunsWithAnInterjectingPromptHeld(t, h, tt.kind)
			// Assert
			if killed := h.sender.killed(); len(killed) != 0 {
				t.Fatalf("killed = %v, want the session act left to run", killed)
			}
		})
	}
}

func TestAPromptHeldDuringAContextCutIsDrawnAsAHeldRow(t *testing.T) {
	for _, tt := range contextCutKinds {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			// Act
			cutRunsWithAnInterjectingPromptHeld(t, h, tt.kind)
			// Assert
			h.holds.mu.Lock()
			defer h.holds.mu.Unlock()
			last := h.holds.pushes[len(h.holds.pushes)-1]
			if len(last) != 1 || last[0].Turn != "t1" || last[0].Tombstone != nil {
				t.Fatalf("tray = %+v, want the prompt standing as a held row", last)
			}
		})
	}
}

func TestAPromptHeldDuringAContextCutIsDeliveredAfterIt(t *testing.T) {
	for _, tt := range contextCutKinds {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			cutRunsWithAnInterjectingPromptHeld(t, h, tt.kind)
			// Act
			h.watcher.idle()
			h.q.OnTurnEnded(theWorkspace, "cut-1", wsm.CloseCompleted)
			// Assert
			if started := h.sender.started(); len(started) != 2 || started[0] != "cut-1" || started[1] != "t1" {
				t.Fatalf("started = %v, want the act and then the held prompt", started)
			}
		})
	}
}

// TestAUserInterruptOfACompactStillEndsItAndDeliversWhatWaited pins that the
// guard is on INTERJECTION only: the user's own interrupt (C-c C-k, or the
// UI's) ends the act like any turn, and the held prompt then goes.
func TestAUserInterruptOfACompactStillEndsItAndDeliversWhatWaited(t *testing.T) {
	// Arrange
	h := newHarness(t)
	cutRunsWithAnInterjectingPromptHeld(t, h, ActCompact)
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "cut-1", wsm.CloseKilled)
	// Assert
	if started := h.sender.started(); len(started) != 2 || started[1] != "t1" {
		t.Fatalf("started = %v, want the held prompt delivered once the interrupt ended the act", started)
	}
}

// actQueuedBehindARunningTurn queues a context cut behind an ordinary running
// turn, with a prompt already standing behind that turn.
func actQueuedBehindARunningTurn(t *testing.T, h *harness) {
	t.Helper()
	running(t, h, "running-turn", "the running work")
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActCompact, Turn: "cut-1"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	if _, err := h.q.Submit(context.Background(), submission("t1", "and then this")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()
}

func TestATurnEndThatStartsAQueuedCompactDeliversNoHeldPromptIntoIt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	actQueuedBehindARunningTurn(t, h)
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	// Assert
	if started := h.sender.started(); len(started) != 1 || started[0] != "cut-1" {
		t.Fatalf("started = %v, want the compaction alone", started)
	}
}

func TestAPromptQueuedBehindAHeldCompactIsNeverClassified(t *testing.T) {
	// Arrange: a /compact held behind the running turn, then a prompt the
	// classifier would rule interrupting.
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActCompact, Turn: "cut-1"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	h.judge.verdict = classifier.Verdict{Route: classifier.RouteInterrupt, Reason: "it countermands the work"}

	// Act
	if _, err := h.q.Submit(context.Background(), submission("t1", "actually, do it the other way")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()

	// Assert: the act ahead is never interrupted, so the model is not asked.
	if asked := h.judge.questions(); len(asked) != 0 {
		t.Fatalf("the classifier was asked %v, want nothing asked about a prompt behind a session act", asked)
	}
}

func TestAPromptQueuedBehindAHeldCompactIsNotDeliveredIntoIt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActCompact, Turn: "cut-1"}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	if _, err := h.q.Submit(context.Background(), submission("t1", "read the doc and continue")); err != nil {
		t.Fatalf("Submit: %v", err)
	}
	h.q.waitForClassifications()

	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)

	// Assert
	if started := h.sender.started(); len(started) != 1 || started[0] != "cut-1" {
		t.Fatalf("started = %v, want the compaction alone", started)
	}
}

func TestActsQueuedAfterAContextCutWaitForItsEnd(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	for _, act := range []Act{{Kind: ActCompact, Turn: "cut-1"}, {Kind: ActSetModel, Value: "opus"}} {
		if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, act); err != nil {
			t.Fatalf("SubmitSessionAct: %v", err)
		}
	}
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	// Assert
	if len(h.sender.models) != 0 {
		t.Fatalf("models = %v, want the model change held behind the running compaction", h.sender.models)
	}
}

func TestActsQueuedAfterAContextCutRunAtItsEnd(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	for _, act := range []Act{{Kind: ActCompact, Turn: "cut-1"}, {Kind: ActSetModel, Value: "opus"}} {
		if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, act); err != nil {
			t.Fatalf("SubmitSessionAct: %v", err)
		}
	}
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	h.watcher.running("cut-1")
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "cut-1", wsm.CloseCompleted)
	// Assert
	if len(h.sender.models) != 1 || h.sender.models[0] != "opus" {
		t.Fatalf("models = %v, want the model change run at the compaction's end", h.sender.models)
	}
}

// TestAContextCutOfTheTurnAlreadyInFlightStartsNothing pins the act path's
// re-drive: a context cut whose turn is already running is answered as the
// delivery the original was, never queued to start that turn again at its
// end, with the repeat recorded at ERROR.
func TestAContextCutOfTheTurnAlreadyInFlightStartsNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "cut-1", "/clear")
	// Act
	err := h.q.SubmitSessionAct(context.Background(), theWorkspace,
		Act{Kind: ActClear, Turn: "cut-1", Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT})
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "cut-1", wsm.CloseCompleted)
	// Assert
	if err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	if started := h.sender.started(); len(started) != 0 {
		t.Fatalf("started = %v, want the running cut never started again", started)
	}
	if !logged(h.log.Records(), "error", opSubmit, repeatedStartMessage) {
		t.Fatalf("the repeated start was not recorded at error: %v", h.log.Records())
	}
}

func TestSubmitSessionActAfterTheMoveSealedIsRefusedAsMovedAway(t *testing.T) {
	// Arrange: a dispatch-quiet move has sealed the workspace's queue.
	h := newHarness(t)
	busy(t, h)
	transfer := newGate()
	startQuietMove(t, h, transfer)
	if _, _, err := h.q.SealMove(context.Background(), theWorkspace); err != nil {
		t.Fatalf("SealMove: %v", err)
	}
	// Act
	err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActCompact, Turn: "t-compact"})
	// Assert
	if !errors.Is(err, bounce.ErrMovedAway) {
		t.Fatalf("SubmitSessionAct after the seal = %v, want ErrMovedAway", err)
	}
	transfer.finish(h, nil)
}

// TestSubmitSessionActOnAMovedOffWorkspaceIsRefusedAsMovedAway pins that a
// workspace moved off this daemon takes no act here, whether or not its shim
// still answers: with the shim handed over, the act used to be held and a
// revival started, which the successor's ownership refused
// (OpenWorkspaceError.transferring_away) and recorded as a failed delivery.
func TestSubmitSessionActOnAMovedOffWorkspaceIsRefusedAsMovedAway(t *testing.T) {
	const movedAway = "the workspace was moved off this daemon; the act is refused so it is asked of the daemon it moved to"
	tests := []struct {
		name     string
		kept     bool
		shimGone bool
	}{
		{name: "sealed, the shim still answering", kept: false, shimGone: false},
		{name: "sealed, the shim handed over", kept: false, shimGone: true},
		{name: "kept, the shim still answering", kept: true, shimGone: false},
		{name: "kept, the shim handed over", kept: true, shimGone: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			moveOff(t, h, tc.kept)
			h.clientReaped = tc.shimGone

			// Act
			err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActCompact, Turn: "t-compact"})

			// Assert
			if !errors.Is(err, bounce.ErrMovedAway) {
				t.Fatalf("SubmitSessionAct = %v, want ErrMovedAway", err)
			}
			h.waitRevivals()
			if h.revivals != 0 {
				t.Fatalf("revivals = %d, want none started for a workspace moved away", h.revivals)
			}
			noHolds(t, h)
			if !logged(h.log.Records(), "info", opAct, movedAway) {
				t.Fatalf("records = %+v, want %q at info", h.log.Records(), movedAway)
			}
		})
	}
}

// TestAContextCutBehindAnotherRunningTurnStillQueues pins that only the SAME
// turn is answered without delivery: a cut behind a different running turn
// queues and starts at that turn's end.
func TestAContextCutBehindAnotherRunningTurnStillQueues(t *testing.T) {
	// Arrange
	h := newHarness(t)
	running(t, h, "running-turn", "the running work")
	if err := h.q.SubmitSessionAct(context.Background(), theWorkspace,
		Act{Kind: ActClear, Turn: "cut-1", Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT}); err != nil {
		t.Fatalf("SubmitSessionAct: %v", err)
	}
	// Act
	h.watcher.idle()
	h.q.OnTurnEnded(theWorkspace, "running-turn", wsm.CloseCompleted)
	// Assert
	if started := h.sender.started(); len(started) != 1 || started[0] != "cut-1" {
		t.Fatalf("started = %v, want the queued cut started once at the turn's end", started)
	}
}

func TestSubmitSessionActRecordsAStandingRefusalAtItsLevelOrDebugForARedrive(t *testing.T) {
	const (
		noSession = "the workspace has no session to act on and none can be started"
		movedAway = "the workspace was moved off this daemon; the act is refused so it is asked of the daemon it moved to"
	)
	tests := []struct {
		name      string
		redrive   bool
		sealed    bool
		message   string
		wantLevel string
	}{
		{name: "a live no-session refusal warns", message: noSession, wantLevel: "warn"},
		{name: "a re-driven no-session refusal is debug", redrive: true, message: noSession, wantLevel: "debug"},
		{name: "a live moved-away refusal is info", sealed: true, message: movedAway, wantLevel: "info"},
		{name: "a re-driven moved-away refusal is debug", sealed: true, redrive: true, message: movedAway, wantLevel: "debug"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			if !tc.sealed {
				h = newHarnessWithoutRevival(t)
			}
			var transfer *gate
			if tc.sealed {
				busy(t, h)
				transfer = newGate()
				startQuietMove(t, h, transfer)
				if _, _, err := h.q.SealMove(context.Background(), theWorkspace); err != nil {
					t.Fatalf("SealMove: %v", err)
				}
			} else {
				h.noSession = true
			}
			ctx := context.Background()
			if tc.redrive {
				ctx = WithRedrive(ctx)
			}

			// Act
			err := h.q.SubmitSessionAct(ctx, theWorkspace, Act{Kind: ActCompact, Turn: "t-compact"})

			// Assert
			if err == nil {
				t.Fatal("SubmitSessionAct = nil error, want the refusal")
			}
			if !logged(h.log.Records(), tc.wantLevel, opAct, tc.message) {
				t.Fatalf("records = %+v, want %q at %s", h.log.Records(), tc.message, tc.wantLevel)
			}
			if transfer != nil {
				transfer.finish(h, nil)
			}
		})
	}
}

// A CONTEXT CUT MEETS THE SESSION AS A PROMPT DOES (2026-10-20: a /compact
// sent to a session whose start had timed out waited on a main watch that
// never opened, and every stop and restart waited behind it).
func TestSubmitSessionActGatesAContextCutOnTheSession(t *testing.T) {
	tests := []struct {
		name      string
		arrange   func(h *harness)
		wantGate  bool
		wantHold  bool
		wantTurns int
	}{
		{name: "a standing cold gate refuses it by the gate's name", arrange: func(h *harness) { h.coldGate = "the conversation is cold" }, wantGate: true},
		{name: "a session not started holds it", arrange: func(h *harness) { h.notStarted = true }, wantHold: true},
		{name: "a session with no watcher yet holds it", arrange: func(h *harness) { h.noWatcher = true }, wantHold: true},
		{name: "a serving session runs it", arrange: func(*harness) {}, wantTurns: 1},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tc.arrange(h)

			// Act
			err := h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActCompact, Turn: "cut-1"})

			// Assert
			var gate *ColdGateRefusal
			if gated := errors.As(err, &gate); gated != tc.wantGate {
				t.Fatalf("SubmitSessionAct = %v, want a cold gate refusal %t", err, tc.wantGate)
			}
			if !tc.wantGate && err != nil {
				t.Fatalf("SubmitSessionAct = %v, want no error", err)
			}
			held := h.db.held["cut-1"]
			if gotHold := held != nil && held.Hold != nil && *held.Hold == wsm.HoldReconnect; gotHold != tc.wantHold {
				t.Fatalf("held = %+v, want the reconnect hold %t", held, tc.wantHold)
			}
			if got := len(h.sender.turns); got != tc.wantTurns {
				t.Fatalf("turns started = %d, want %d", got, tc.wantTurns)
			}
		})
	}
}

// noShimAct is one session-act kind sent to a workspace with no shim: the
// act, the start cause its revival states, and how its delivery shows on the
// fake sender once the session serves.
type noShimAct struct {
	act       Act
	cause     shimlife.StartCause
	delivered func(h *harness) bool
}

// noShimActs is every kind in actKinds, keyed by kind; TestNoShimActsCoverEveryActKind
// pins that it names them all, so a kind added to the path cannot escape the
// walks below.
var noShimActs = map[string]noShimAct{
	ActClear: {
		act:   Act{Kind: ActClear, Turn: "act-1", Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT},
		cause: shimlife.StartPrompt,
		delivered: func(h *harness) bool {
			started := h.sender.started()
			return len(started) == 1 && started[0] == "act-1"
		},
	},
	ActCompact: {
		act:   Act{Kind: ActCompact, Turn: "act-1", Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT},
		cause: shimlife.StartPrompt,
		delivered: func(h *harness) bool {
			started := h.sender.started()
			return len(started) == 1 && started[0] == "act-1"
		},
	},
	ActSetModel: {
		act:       Act{Kind: ActSetModel, Value: "opus", Turn: "act-1"},
		cause:     shimlife.StartSettings,
		delivered: func(h *harness) bool { return slices.Equal(h.sender.models, []string{"opus"}) },
	},
	ActSetPermissionMode: {
		act:       Act{Kind: ActSetPermissionMode, Value: "plan", Turn: "act-1"},
		cause:     shimlife.StartSettings,
		delivered: func(h *harness) bool { return slices.Equal(h.sender.modes, []string{"plan"}) },
	},
}

func TestNoShimActsCoverEveryActKind(t *testing.T) {
	for _, kind := range actKinds {
		t.Run(kind, func(t *testing.T) {
			// Act
			_, ok := noShimActs[kind]

			// Assert
			if !ok {
				t.Fatalf("noShimActs names no case for act kind %q", kind)
			}
		})
	}
}

// A HIBERNATED SESSION IS IDLE, NOT DEAD, for every act kind (2026-11-09: a
// /compact sent to a hibernated workspace was refused no_session and never
// woke it).
func TestAnActWithNoShimIsHeldAndStartsTheShim(t *testing.T) {
	for _, kind := range actKinds {
		t.Run(kind, func(t *testing.T) {
			// Arrange
			tc := noShimActs[kind]
			h := newHarness(t)
			h.noSession = true

			// Act
			err := h.q.SubmitSessionAct(context.Background(), theWorkspace, tc.act)
			h.waitRevivals()

			// Assert
			if err != nil {
				t.Fatalf("SubmitSessionAct: %v", err)
			}
			held := h.db.held["act-1"]
			if held == nil || held.Hold == nil || *held.Hold != wsm.HoldReconnect {
				t.Fatalf("held = %+v, want the act held under the reconnect hold", held)
			}
			if !slices.Equal(h.reviveCauses, []shimlife.StartCause{tc.cause}) {
				t.Fatalf("revival causes = %v, want one %v start", h.reviveCauses, tc.cause)
			}
		})
	}
}

func TestAnActWithNoShimIsRecordedAtInfoNeverWarn(t *testing.T) {
	for _, kind := range actKinds {
		t.Run(kind, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.noSession = true
			h.reviveHook = func() { h.noSession = false }

			// Act
			_ = h.q.SubmitSessionAct(context.Background(), theWorkspace, noShimActs[kind].act)
			h.waitRevivals()

			// Assert
			if !logged(h.log.Records(), "info", opAct, "the workspace has no shim; the act is held and the shim started for it") {
				t.Fatalf("records = %+v, want the hold recorded at info", h.log.Records())
			}
			if _, warned := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "warn"}); warned {
				t.Fatalf("records = %+v, want no warn", h.log.Records())
			}
		})
	}
}

func TestAnActWithNoShimIsDeliveredOnceTheSessionServes(t *testing.T) {
	for _, kind := range actKinds {
		t.Run(kind, func(t *testing.T) {
			// Arrange
			tc := noShimActs[kind]
			h := newHarness(t)
			h.noSession = true
			h.reviveHook = func() { h.noSession = false }

			// Act
			if err := h.q.SubmitSessionAct(context.Background(), theWorkspace, tc.act); err != nil {
				t.Fatalf("SubmitSessionAct: %v", err)
			}
			h.waitRevivals()

			// Assert
			if !tc.delivered(h) {
				t.Fatalf("turns %v, models %v, modes %v: want the %s act delivered", h.sender.started(), h.sender.models, h.sender.modes, kind)
			}
		})
	}
}

func TestAnActWithNoShimAndNoRevivalIsRefused(t *testing.T) {
	for _, kind := range actKinds {
		t.Run(kind, func(t *testing.T) {
			// Arrange
			h := newHarnessWithoutRevival(t)
			h.noSession = true

			// Act
			err := h.q.SubmitSessionAct(context.Background(), theWorkspace, noShimActs[kind].act)

			// Assert
			if !errors.Is(err, ErrNoSession) {
				t.Fatalf("err = %v, want ErrNoSession", err)
			}
			if !logged(h.log.Records(), "warn", opAct, "the workspace has no session to act on and none can be started") {
				t.Fatalf("records = %+v, want the refusal recorded at warn", h.log.Records())
			}
			if standing, _ := h.db.HeldPrompts(context.Background(), theWorkspace); len(standing) != 0 {
				t.Fatalf("standing = %+v, want nothing held for a refused act", standing)
			}
		})
	}
}

func TestAnActWithNoShimAtAColdGateIsRefusedByTheGate(t *testing.T) {
	for _, kind := range actKinds {
		t.Run(kind, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.noSession = true
			h.coldGate = "cold for 2h"

			// Act
			err := h.q.SubmitSessionAct(context.Background(), theWorkspace, noShimActs[kind].act)

			// Assert
			var gate *ColdGateRefusal
			if !errors.As(err, &gate) || h.revivals != 0 {
				t.Fatalf("err = %v, revivals %d: want the gate's refusal and no start", err, h.revivals)
			}
		})
	}
}

func TestAContextCutWithNoShimTellsTheFooterWhatItCarries(t *testing.T) {
	tests := []struct {
		kind string
		want footer.SessionAct
	}{
		{kind: ActClear, want: footer.ActClear},
		{kind: ActCompact, want: footer.ActCompact},
	}
	for _, tc := range tests {
		t.Run(tc.kind, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.noSession = true

			// Act
			_ = h.q.SubmitSessionAct(context.Background(), theWorkspace, noShimActs[tc.kind].act)
			h.waitRevivals()

			// Assert
			if len(h.footer.turns) == 0 || h.footer.turns[0] == nil || h.footer.turns[0].Act != tc.want {
				t.Fatalf("footer turns = %+v, want the cut first told as %v", h.footer.turns, tc.want)
			}
		})
	}
}

func TestAPickWithNoShimTellsTheSettingsStart(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true

	// Act
	_ = h.q.SubmitSessionAct(context.Background(), theWorkspace, Act{Kind: ActSetModel, Value: "opus"})
	h.waitRevivals()

	// Assert
	if len(h.settingsStarts) != 1 || !h.settingsStarts[0].Equal(instant) {
		t.Fatalf("settings starts = %v, want one at the queue's now", h.settingsStarts)
	}
}

func TestReviveForSettingsStartsAMissingShim(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.noSession = true

	// Act
	err := h.q.ReviveForSettings(context.Background(), theWorkspace)
	h.waitRevivals()

	// Assert
	if err != nil || len(h.reviveCauses) != 1 || h.reviveCauses[0] != shimlife.StartSettings || len(h.settingsStarts) != 1 {
		t.Fatalf("err %v, causes %v, settings starts %v: want one settings start", err, h.reviveCauses, h.settingsStarts)
	}
}

func TestReviveForSettingsLeavesARunningShim(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	err := h.q.ReviveForSettings(context.Background(), theWorkspace)
	h.waitRevivals()

	// Assert
	if err != nil || h.revivals != 0 {
		t.Fatalf("err %v, revivals %d: want no revival for a running shim", err, h.revivals)
	}
}

func TestReviveForSettingsWithNoRevivalIsNoSession(t *testing.T) {
	// Arrange
	h := newHarnessWithoutRevival(t)
	h.noSession = true

	// Act
	err := h.q.ReviveForSettings(context.Background(), theWorkspace)

	// Assert
	if !errors.Is(err, ErrNoSession) {
		t.Fatalf("err = %v, want ErrNoSession", err)
	}
}

// stoodDownUnderTheCall is a shim call this daemon's stand-down of the shim
// cut: the shim refused it because it was going.
var stoodDownUnderTheCall = fmt.Errorf("%w: shim refused: vendor_refused: Query closed before response received", ErrShimStoodDown)

// AN ACT THE SHIM'S STAND-DOWN CUT IS HELD FOR THE NEXT SESSION, never
// refused: a merge's handback restored the workspace's model while the idle
// park stood its shim down, and the refused restore left the handback turn
// on the merge queue's model (2026-12-05).
func TestASessionActTheShimsStandDownCutIsHeldForTheNextSession(t *testing.T) {
	tests := []struct {
		name    string
		act     Act
		arrange func(h *harness)
		clear   func(h *harness)
		applied func(h *harness) []string
		message string
	}{
		{name: "a model change", act: Act{Kind: ActSetModel, Value: "claude-opus-5-5"},
			arrange: func(h *harness) { h.sender.setModelErr = stoodDownUnderTheCall },
			clear:   func(h *harness) { h.sender.setModelErr = nil },
			applied: func(h *harness) []string { return h.sender.models },
			message: "this daemon stood the shim down under the model change; the model was not changed"},
		{name: "a permission-mode change", act: Act{Kind: ActSetPermissionMode, Value: "default"},
			arrange: func(h *harness) { h.sender.setModeErr = stoodDownUnderTheCall },
			clear:   func(h *harness) { h.sender.setModeErr = nil },
			applied: func(h *harness) []string { return h.sender.modes },
			message: "this daemon stood the shim down under the permission-mode change; the mode was not changed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			tt.arrange(h)

			// Act.
			err := h.q.SubmitSessionAct(context.Background(), theWorkspace, tt.act)

			// Assert.
			t.Run("the act is answered held, not refused", func(t *testing.T) {
				if err != nil {
					t.Fatalf("err = %v, want the act held", err)
				}
			})
			t.Run("the act stands under the reconnect hold", func(t *testing.T) {
				turn := heldActTurn(t, h, theWorkspace)
				h.db.mu.Lock()
				held := h.db.held[turn]
				h.db.mu.Unlock()
				if held.Hold == nil || *held.Hold != wsm.HoldReconnect || held.Tombstone != nil {
					t.Fatalf("held = %+v, want the act standing under the reconnect hold", held)
				}
			})
			t.Run("the stand-down and the hold are recorded at info, nothing at error", func(t *testing.T) {
				if !logged(h.log.Records(), "info", opAct, tt.message) {
					t.Fatalf("records = %+v, want %q at info", h.log.Records(), tt.message)
				}
				record, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "info", Operation: opAct,
					Message: "the shim could not take the act; it is held until the session comes up again"})
				if !ok || !strings.Contains(fmt.Sprint(record.Context["cause"]), "Query closed before response received") {
					t.Fatalf("records = %+v, want the hold recorded at info with its cause", h.log.Records())
				}
				for _, r := range h.log.Records() {
					if r.Level == "error" {
						t.Fatalf("error record %+v, want none for the stand-down", r)
					}
				}
			})
			t.Run("the session coming up applies the held act", func(t *testing.T) {
				tt.clear(h)
				h.q.ReleaseReconnectHolds(theWorkspace)
				if got := tt.applied(h); len(got) != 1 || got[0] != tt.act.Value {
					t.Fatalf("applied = %v, want %q applied once the session came up", got, tt.act.Value)
				}
			})
		})
	}
}
