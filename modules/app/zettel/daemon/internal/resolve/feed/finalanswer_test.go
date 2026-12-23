package feed

import (
	"context"
	"errors"
	"fmt"
	"sync"
	"testing"
	"time"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/health"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// ---- the fakes ----

// fakeFaults is the fault record, remembered rather than written. It is the
// resolver's whole fault dependency, so a test asserts what the footer would be
// told by asserting what was opened and closed.
type fakeFaults struct {
	mu     sync.Mutex
	seq    int
	opened []wsm.Fault
	ids    []ids.FaultID
	closed []ids.FaultID
	// openErr fails the next open, so the unrecordable path is provable.
	openErr error
	// recordedErr fails every FaultRecorded read, so the unreadable path is
	// provable.
	recordedErr error
}

func (f *fakeFaults) OpenFault(_ context.Context, fault wsm.Fault) (ids.FaultID, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.openErr != nil {
		return "", f.openErr
	}
	f.seq++
	id := ids.FaultID(string(rune('a'+f.seq-1)) + "-fault")
	fault.ID = id
	f.opened = append(f.opened, fault)
	f.ids = append(f.ids, id)
	return id, nil
}

func (f *fakeFaults) CloseFault(_ context.Context, id ids.FaultID, _ time.Time) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.closed = append(f.closed, id)
	return nil
}

// OpenFaults answers the standing faults in scope, as the state client does.
func (f *fakeFaults) OpenFaults(_ context.Context, scope wsm.FaultScope) ([]wsm.Fault, error) {
	var out []wsm.Fault
	for _, fault := range f.standing() {
		if scope.Workspace != nil && (fault.Workspace == nil || *fault.Workspace != *scope.Workspace) {
			continue
		}
		out = append(out, fault)
	}
	return out, nil
}

// FaultRecorded answers from every fault ever opened, closed or not, as the
// state client answers from its persisted record.
func (f *fakeFaults) FaultRecorded(_ context.Context, m wsm.FaultMatch) (bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.recordedErr != nil {
		return false, f.recordedErr
	}
	for _, fault := range f.opened {
		if fault.Workspace == nil || *fault.Workspace != m.Workspace || fault.Kind != m.Kind {
			continue
		}
		matched := true
		for key, value := range m.Evidence {
			if got, ok := fault.Evidence[key]; !ok || got != value {
				matched = false
			}
		}
		if matched {
			return true, nil
		}
	}
	return false, nil
}

// standing answers the faults opened and not since closed, in open order.
func (f *fakeFaults) standing() []wsm.Fault {
	f.mu.Lock()
	defer f.mu.Unlock()
	gone := map[ids.FaultID]bool{}
	for _, id := range f.closed {
		gone[id] = true
	}
	var out []wsm.Fault
	for i, fault := range f.opened {
		if !gone[f.ids[i]] {
			out = append(out, fault)
		}
	}
	return out
}

// fakeStallTimer is one armed window, with the virtual instant it is due.
type fakeStallTimer struct {
	d       time.Duration
	due     time.Duration
	f       func()
	stopped bool
}

func (t *fakeStallTimer) Stop() bool {
	was := t.stopped
	t.stopped = true
	return !was
}

// fakeStallClock is a VIRTUAL clock: windows are armed against it and a test
// ADVANCES it rather than waiting. A window fires only once the advance has
// carried the clock to its due instant — which is what lets a test say the
// stall fires at ninety seconds and not at eighty-nine. Firing happens on the
// test's own goroutine, from outside any resolver call, exactly as the real
// clock's goroutine reaches the resolver.
type fakeStallClock struct {
	mu    sync.Mutex
	now   time.Duration
	armed []*fakeStallTimer
}

func (c *fakeStallClock) AfterFunc(d time.Duration, f func()) Timer {
	c.mu.Lock()
	defer c.mu.Unlock()
	timer := &fakeStallTimer{d: d, due: c.now + d, f: f}
	c.armed = append(c.armed, timer)
	return timer
}

// live is the one window still armed, or nil.
func (c *fakeStallClock) live() *fakeStallTimer {
	c.mu.Lock()
	defer c.mu.Unlock()
	for i := len(c.armed) - 1; i >= 0; i-- {
		if !c.armed[i].stopped {
			return c.armed[i]
		}
	}
	return nil
}

// advance carries the virtual clock forward and fires every window that came
// due, oldest first.
func (c *fakeStallClock) advance(d time.Duration) {
	c.mu.Lock()
	c.now += d
	now := c.now
	var due []*fakeStallTimer
	for _, timer := range c.armed {
		if !timer.stopped && timer.due <= now {
			timer.stopped = true
			due = append(due, timer)
		}
	}
	c.mu.Unlock()
	for _, timer := range due {
		timer.f()
	}
}

// elapse carries the clock exactly to the live window's due instant.
func (c *fakeStallClock) elapse() {
	timer := c.live()
	if timer == nil {
		return
	}
	c.mu.Lock()
	remaining := timer.due - c.now
	c.mu.Unlock()
	c.advance(remaining)
}

// ---- harness helpers ----

// standingAnswerFault is the one standing final-answer fault, or nil.
func (h *harness) standingAnswerFault() *wsm.Fault {
	h.t.Helper()
	var out *wsm.Fault
	for _, fault := range h.faults.standing() {
		if fault.Kind != health.KindFinalAnswerUnresolved {
			continue
		}
		if out != nil {
			h.t.Fatalf("two final-answer faults stand at once: %v and %v", out.Evidence, fault.Evidence)
		}
		copied := fault
		out = &copied
	}
	return out
}

// errorRecords answers the ERROR records logged under one operation.
func (h *harness) errorRecords(operation string) []dlog.Record {
	h.t.Helper()
	var out []dlog.Record
	for _, rec := range h.log.Records() {
		if rec.Level == "error" && rec.Operation == operation {
			out = append(out, rec)
		}
	}
	return out
}

// concludeWithoutAnswer ends a turn on a success that names no answering unit.
func (h *harness) concludeWithoutAnswer(turn string) {
	h.t.Helper()
	id := ids.TurnID(turn)
	h.resolver.OnAgentTerminal(testWorkspace, mainAgent(), &id, &conversationv1.AgentSuccess{
		Outcome: &conversationv1.AgentSuccess_Completed{Completed: &conversationv1.AgentCompleted{}},
	}, nil, nil)
}

// ---- LANDED ----

// TestALandedAnswerRaisesNoFault pins the silent case: the terminal names an
// answer, the row is drawn, the border goes on, and nothing reaches the footer.
func TestALandedAnswerRaisesNoFault(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")

	// Act.
	h.concludeAnswer("turn-1", "unit-1", "the answer")

	// Assert.
	if fault := h.standingAnswerFault(); fault != nil {
		t.Fatalf("a landed answer raised a fault: %v", fault.Evidence)
	}
	if got := h.errorRecords("daemon.feed.final_answer_unresolved"); len(got) != 0 {
		t.Fatalf("a landed answer logged %d unresolved records, want none", len(got))
	}
}

// TestALandedAnswerStillGreensOnReplay pins that the replay path — the same
// terminal arriving a second time, as it does when history is walked after a
// reconnect — keeps the row green and raises nothing.
func TestALandedAnswerStillGreensOnReplay(t *testing.T) {
	// Arrange: the answer landed once.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")
	h.concludeAnswer("turn-1", "unit-1", "the answer")

	// Act: the terminal replays.
	turn := ids.TurnID("turn-1")
	h.resolver.OnAgentTerminal(testWorkspace, mainAgent(), &turn, completedWith("unit-1"), nil, nil)

	// Assert: still green, still no fault.
	rows := h.responseRows()
	if len(rows) != 1 || !rows[0].GetActivity().GetResponse().GetFinalAnswer() {
		t.Fatal("the replayed terminal did not leave the answer row green")
	}
	if fault := h.standingAnswerFault(); fault != nil {
		t.Fatalf("a replayed landed answer raised a fault: %v", fault.Evidence)
	}
}

// ---- NOT LANDED ----

// TestATurnThatDidNotLandItsAnswerRaisesTheFault covers both NOT LANDED cases:
// a terminal naming no answer over drawn prose, and a terminal naming an answer
// no drawn row resolves.
func TestAVendorStartedTurnsEndMarksAndNamesItsAnsweringResponse(t *testing.T) {
	// Arrange: a turn the vendor started on its own, and its answer.
	h := newHarness(t)
	h.promptWith("turn-vendor", conversationv1.PromptOrigin_PROMPT_ORIGIN_VENDOR_STARTED)
	h.send(responseSuccessActivity("unit-answer", "the hand-back is in"))

	// Act: its terminal names that answer.
	turn := ids.TurnID("turn-vendor")
	h.resolver.OnAgentTerminal(testWorkspace, mainAgent(), &turn, completedWith("unit-answer"), nil, nil)

	// Assert: the response is the final answer, and the turn's own concluded
	// terminal names it.
	if !h.rowByID(rootFeed(), h.responseRowID("unit-answer")).GetActivity().GetResponse().GetFinalAnswer() {
		t.Fatal("the vendor turn's answering response is not marked the final answer")
	}
	terminal := h.rowByID(rootFeed(), h.turnEndedRowID("turn-vendor"))
	if got := terminal.GetTurn().GetValue(); got != "turn-vendor" {
		t.Fatalf("terminal turn = %q, want turn-vendor", got)
	}
	if got := terminal.GetTurnEnded().GetConcluded().GetAnswer().GetValue(); got != h.responseRowID("unit-answer") {
		t.Fatalf("concluded answer = %q, want the answering response %q", got, h.responseRowID("unit-answer"))
	}
}

func TestATurnThatDidNotLandItsAnswerRaisesTheFault(t *testing.T) {
	tests := []struct {
		name     string
		conclude func(h *harness)
		wantWhy  string
		wantUnit string
	}{
		{
			name:     "the terminal names no answer while the turn drew prose",
			conclude: func(h *harness) { h.concludeWithoutAnswer("turn-1") },
			wantWhy:  whyNoAnswerNamed,
			wantUnit: "unit-1",
		},
		{
			name: "the terminal names an answer no drawn row resolves",
			conclude: func(h *harness) {
				turn := ids.TurnID("turn-1")
				h.resolver.OnAgentTerminal(testWorkspace, mainAgent(), &turn,
					completedWith("unit-never-drawn"), nil, nil)
			},
			wantWhy:  whyAnswerRowUnresolved,
			wantUnit: "unit-never-drawn",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a turn that drew settled response prose.
			h := newHarness(t)
			h.deliverPrompt("turn-1", "do the thing")
			h.resolver.OnActivity(testWorkspace, mainAgent(),
				responseFrame("unit-1", &conversationv1.AgentResponseSuccess{
					Prose: &conversationv1.AgentResponseProse{Markdown: "the answer"},
				}, nil), nil, nil)

			// Act.
			tt.conclude(h)

			// Assert: the fault stands, saying which way it failed.
			fault := h.standingAnswerFault()
			if fault == nil {
				t.Fatal("no final-answer fault stands")
			}
			if fault.Evidence["why"] != tt.wantWhy {
				t.Fatalf("why = %q, want %q", fault.Evidence["why"], tt.wantWhy)
			}
			if fault.Evidence["unit"] != tt.wantUnit {
				t.Fatalf("unit = %q, want %q", fault.Evidence["unit"], tt.wantUnit)
			}
			if fault.Evidence["turn"] != "turn-1" {
				t.Fatalf("turn = %q, want turn-1", fault.Evidence["turn"])
			}
		})
	}
}

// TestATurnThatDidNotLandItsAnswerIsRecordedAtError pins the LOUDNESS: the
// condition is an ERROR record under its own operation, not a debug line.
func TestATurnThatDidNotLandItsAnswerIsRecordedAtError(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-1", &conversationv1.AgentResponseSuccess{
			Prose: &conversationv1.AgentResponseProse{Markdown: "the answer"},
		}, nil), nil, nil)

	// Act.
	h.concludeWithoutAnswer("turn-1")

	// Assert.
	records := h.errorRecords("daemon.feed.final_answer_unresolved")
	if len(records) != 1 {
		t.Fatalf("unresolved ERROR records = %d, want exactly one", len(records))
	}
	ctx := records[0].Context
	if ctx["turn"] != "turn-1" || ctx["unit"] != "unit-1" || ctx["why"] != whyNoAnswerNamed {
		t.Fatalf("record context = %v, want the turn, the unit and the why", ctx)
	}
}

// TestATurnThatDrewNoProseAndNamedNoAnswerRaisesNothing pins the edge the rule
// is scoped by: a turn with nothing to answer with lost no answer.
func TestATurnThatDrewNoProseAndNamedNoAnswerRaisesNothing(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")

	// Act.
	h.concludeWithoutAnswer("turn-1")

	// Assert.
	if fault := h.standingAnswerFault(); fault != nil {
		t.Fatalf("a turn that drew no prose raised a fault: %v", fault.Evidence)
	}
}

// TestARolledBackTurnsReplayedTerminalRaisesNothing pins that a turn the user
// rolled back owes no final answer: a successor daemon replays its prompt,
// response and terminal from the store's abandoned branch, the upsert door
// refuses every row of it, and its terminal is not judged against a row that
// is withheld by design.
func TestARolledBackTurnsReplayedTerminalRaisesNothing(t *testing.T) {
	tests := []struct {
		name     string
		conclude func(h *harness)
	}{
		{
			name: "the terminal names the turn's refused response",
			conclude: func(h *harness) {
				turn := ids.TurnID("t3")
				h.resolver.OnAgentTerminal(testWorkspace, mainAgent(), &turn, completedWith("u-t3"), nil, nil)
			},
		},
		{
			name:     "the terminal names no answer over the turn's refused prose",
			conclude: func(h *harness) { h.concludeWithoutAnswer("t3") },
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: t3 was rolled back, and a successor replays the
			// conversation, the dropped branch included.
			store := &fakeTurnSet{turns: []ids.TurnID{"t3"}}
			h := newStoredHarness(t, store)
			threeTurns(h)

			// Act.
			tt.conclude(h)

			// Assert.
			if fault := h.standingAnswerFault(); fault != nil {
				t.Fatalf("a rolled-back turn's terminal raised a fault: %v", fault.Evidence)
			}
			if got := h.errorRecords("daemon.feed.final_answer_unresolved"); len(got) != 0 {
				t.Fatalf("a rolled-back turn's terminal logged %d unresolved records, want none", len(got))
			}
			if !h.hasRecord("debug", "daemon.feed.final_answer_rolled_back_turn") {
				t.Fatalf("records = %+v, want the rolled-back conclusion recorded at DEBUG", h.records())
			}
		})
	}
}

// TestTurnDrewProseSkipsFoldsThatAreNotThisTurnsAnswerProse pins the fold
// filter: a fold of another turn, a fold with no markdown yet, and a
// directive's fold are not prose this turn drew.
func TestTurnDrewProseSkipsFoldsThatAreNotThisTurnsAnswerProse(t *testing.T) {
	tests := []struct {
		name       string
		fold       proseState
		directives map[string]bool
	}{
		{name: "a fold of another turn", fold: proseState{turn: "turn-2", markdown: "the other answer"}},
		{name: "an empty fold", fold: proseState{turn: "turn-1"}},
		{name: "a directive unit's fold", fold: proseState{turn: "turn-1", markdown: "compacted"}, directives: map[string]bool{"unit-1": true}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			fold := tt.fold
			s := &wsState{id: testWorkspace, responses: map[string]*proseState{"unit-1": &fold}, directiveUnits: tt.directives}

			// Act.
			unit, drew := h.resolver.turnDrewProse(s, "turn-1")

			// Assert.
			if drew || unit != "" {
				t.Fatalf("turnDrewProse = (%q, %v), want (\"\", false)", unit, drew)
			}
		})
	}
}

// apiErrorNotice is the vendor's synthesized "API Error" notice as a producer
// marks it: prose in the shape of an answer that no model wrote.
func apiErrorNotice() *conversationv1.AgentResponseSuccess {
	return &conversationv1.AgentResponseSuccess{
		Prose: &conversationv1.AgentResponseProse{Markdown: "API Error: Can't reach the API server"},
		Authorship: &conversationv1.AgentResponseSuccess_SynthesizedNotice{
			SynthesizedNotice: &conversationv1.AgentResponseSynthesizedNotice{
				Subject: &conversationv1.AgentResponseSynthesizedNotice_Unclassified{
					Unclassified: &conversationv1.AgentNoticeUnclassified{},
				},
			},
		},
	}
}

// TestATurnWhoseOnlyProseIsAVendorNoticeRaisesNothing pins the notice exclusion
// (the 2026-09-24 replay of turn c9d7014b): a turn the vendor answered with its
// own "API Error" notice and nothing else never had an answer to lose, so a
// terminal naming no answer over it is not a defect.
func TestATurnWhoseOnlyProseIsAVendorNoticeRaisesNothing(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")
	h.resolver.OnActivity(testWorkspace, mainAgent(), responseFrame("unit-1", apiErrorNotice(), nil), nil, nil)

	// Act.
	h.concludeWithoutAnswer("turn-1")

	// Assert.
	if got := h.errorRecords("daemon.feed.final_answer_unresolved"); len(got) != 0 {
		t.Fatalf("a notice-only turn logged %d unresolved records, want none", len(got))
	}
	if fault := h.standingAnswerFault(); fault != nil {
		t.Fatalf("a notice-only turn raised a fault: %v", fault.Evidence)
	}
}

// TestAVendorNoticeBesideModelProseStillRaisesTheFault pins that the exclusion covers the
// notice alone: model prose drawn in the same turn is still an answer the
// terminal owed a name.
func TestAVendorNoticeBesideModelProseStillRaisesTheFault(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")
	h.resolver.OnActivity(testWorkspace, mainAgent(), responseFrame("unit-1", apiErrorNotice(), nil), nil, nil)
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-2", &conversationv1.AgentResponseSuccess{
			Prose: &conversationv1.AgentResponseProse{Markdown: "the answer"},
		}, nil), nil, nil)

	// Act.
	h.concludeWithoutAnswer("turn-1")

	// Assert.
	fault := h.standingAnswerFault()
	if fault == nil {
		t.Fatal("no final-answer fault stands over the model's prose")
	}
	if fault.Evidence["unit"] != "unit-2" || fault.Evidence["why"] != whyNoAnswerNamed {
		t.Fatalf("fault evidence = %v, want unit-2 and %q", fault.Evidence, whyNoAnswerNamed)
	}
}

// TestAModelSettleOverANoticeMakesTheBlockAnswerProseAgain pins that the SETTLED WHOLE decides
// authorship: a block first settled as a notice and re-settled as the model's
// prose (the other store plane restating it) is answer prose again.
func TestAModelSettleOverANoticeMakesTheBlockAnswerProseAgain(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")
	h.resolver.OnActivity(testWorkspace, mainAgent(), responseFrame("unit-1", apiErrorNotice(), nil), nil, nil)
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-1", &conversationv1.AgentResponseSuccess{
			Prose: &conversationv1.AgentResponseProse{Markdown: "the answer"},
		}, nil), nil, nil)

	// Act.
	h.concludeWithoutAnswer("turn-1")

	// Assert.
	if fault := h.standingAnswerFault(); fault == nil || fault.Evidence["unit"] != "unit-1" {
		t.Fatalf("standing fault = %v, want one about unit-1", fault)
	}
}

// TestAContextCutDirectiveTurnRaisesNothing pins the other exclusion: /clear
// draws no answering bubble at all, so it never had an answer to lose.
func TestAContextCutDirectiveTurnRaisesNothing(t *testing.T) {
	// Arrange: a /clear turn whose response frame is suppressed.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "/clear")
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-1", &conversationv1.AgentResponseSuccess{
			Prose: &conversationv1.AgentResponseProse{Markdown: "(no content)"},
		}, nil), nil, nil)

	// Act.
	h.concludeWithoutAnswer("turn-1")

	// Assert.
	if fault := h.standingAnswerFault(); fault != nil {
		t.Fatalf("a /clear turn raised a final-answer fault: %v", fault.Evidence)
	}
}

// TestAStandingFinalAnswerFaultIsRetractedWhenTheNextTurnStarts pins the
// lifetime the owner ruled: it stands until the next turn STARTS.
func TestAStandingFinalAnswerFaultIsRetractedWhenTheNextTurnStarts(t *testing.T) {
	// Arrange: a turn that did not land its answer.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-1", &conversationv1.AgentResponseSuccess{
			Prose: &conversationv1.AgentResponseProse{Markdown: "the answer"},
		}, nil), nil, nil)
	h.concludeWithoutAnswer("turn-1")
	if h.standingAnswerFault() == nil {
		t.Fatal("arrange: no fault stands to retract")
	}

	// Act: the next turn opens.
	h.resolver.OnTurnOpened(testWorkspace, ids.TurnID("turn-2"))

	// Assert.
	if fault := h.standingAnswerFault(); fault != nil {
		t.Fatalf("the fault survived the next turn starting: %v", fault.Evidence)
	}
}

// AN OPENED TURN IS THE TURN-STARTED RECOVERY EDGE of every fault whose
// lifetime ends there (health/lifetime.go), not only the final-answer fault
// this resolver tracks.
func TestAnOpenedTurnClosesTheFaultsWhoseLifetimeEndsAtTheNextTurn(t *testing.T) {
	tests := []struct {
		name   string
		kind   string
		closes bool
	}{
		{"an abandoned conversation", health.KindConversationAbandoned, true},
		{"a failed classifier run", health.KindClassifierFailed, true},
		{"a dead shim waits for a healthy attach", health.KindShimDied, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			ws := testWorkspace
			if _, err := h.faults.OpenFault(context.Background(), wsm.Fault{Workspace: &ws, Kind: tt.kind}); err != nil {
				t.Fatalf("OpenFault: %v", err)
			}

			// Act.
			h.resolver.OnTurnOpened(testWorkspace, ids.TurnID("turn-1"))

			// Assert.
			if closed := len(h.faults.standing()) == 0; closed != tt.closes {
				t.Fatalf("%s closed = %v, want %v", tt.kind, closed, tt.closes)
			}
		})
	}
}

// A TURN REPLAYED FROM HISTORY PROVES NOTHING ABOUT THE CONVERSATION NOW, so
// it retires only the final-answer fault this resolver tracks.
func TestAReplayedTurnLeavesAnAbandonedConversationStanding(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	ws := testWorkspace
	if _, err := h.faults.OpenFault(context.Background(), wsm.Fault{Workspace: &ws, Kind: health.KindConversationAbandoned}); err != nil {
		t.Fatalf("OpenFault: %v", err)
	}

	// Act.
	h.deliverPrompt("turn-1", "do the thing")

	// Assert.
	if got := h.faults.standing(); len(got) != 1 || got[0].Kind != health.KindConversationAbandoned {
		t.Fatalf("standing = %+v, want the abandoned conversation still standing", got)
	}
}

// ---- NOT TIMELY ----

// TestAnOpenResponseStallsAtTheWindowNotBefore pins the window itself: it is
// armed for the configured stall and fires only when that window elapses.
func TestAnOpenResponseStallsAtTheWindowNotBefore(t *testing.T) {
	// Arrange: an open response fold, one frame in.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-1", &conversationv1.AgentResponseUpdate{NewMarkdown: "half an ans"}, nil), nil, nil)

	// Assert: armed for the owner's window.
	armed := h.clock.live()
	if armed == nil {
		t.Fatal("an open response fold armed no stall window")
	}
	if armed.d != DefaultAnswerStall {
		t.Fatalf("stall window = %v, want %v", armed.d, DefaultAnswerStall)
	}

	// Act: the clock reaches one second short of the window.
	h.clock.advance(DefaultAnswerStall - time.Second)

	// Assert: nothing stands at eighty-nine seconds.
	if fault := h.standingAnswerFault(); fault != nil {
		t.Fatalf("a fault stands a second before the window: %v", fault.Evidence)
	}

	// Act: the last second of the window passes.
	h.clock.advance(time.Second)

	// Assert: the stall stands.
	fault := h.standingAnswerFault()
	if fault == nil {
		t.Fatal("the elapsed stall window raised no fault")
	}
	if fault.Evidence["why"] != whyStalled {
		t.Fatalf("why = %q, want %q", fault.Evidence["why"], whyStalled)
	}
	if fault.Evidence["unit"] != "unit-1" || fault.Evidence["turn"] != "turn-1" {
		t.Fatalf("evidence = %v, want the stalled unit and its turn", fault.Evidence)
	}
}

// TestAStallIsClearedByWhateverFinallyArrives pins both clearings the owner
// ruled: a frame, and the turn's terminal.
func TestAStallIsClearedByWhateverFinallyArrives(t *testing.T) {
	tests := []struct {
		name   string
		arrive func(h *harness)
	}{
		{
			name: "a further frame arrives",
			arrive: func(h *harness) {
				h.resolver.OnActivity(testWorkspace, mainAgent(),
					responseFrame("unit-1", &conversationv1.AgentResponseUpdate{NewMarkdown: "wer"}, nil), nil, nil)
			},
		},
		{
			name: "the turn's terminal arrives",
			arrive: func(h *harness) {
				turn := ids.TurnID("turn-1")
				h.resolver.OnAgentTerminal(testWorkspace, mainAgent(), &turn,
					completedWith("unit-1"), nil, nil)
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a fold that went silent long enough to stall.
			h := newHarness(t)
			h.deliverPrompt("turn-1", "do the thing")
			h.resolver.OnActivity(testWorkspace, mainAgent(),
				responseFrame("unit-1", &conversationv1.AgentResponseUpdate{NewMarkdown: "half an ans"}, nil), nil, nil)
			h.clock.elapse()
			if h.standingAnswerFault() == nil {
				t.Fatal("arrange: the stall did not stand")
			}

			// Act.
			tt.arrive(h)

			// Assert.
			if fault := h.standingAnswerFault(); fault != nil {
				t.Fatalf("the stall survived what finally arrived: %v", fault.Evidence)
			}
		})
	}
}

// TestASettledResponseArmsNoStallWindow pins that a fold owed nothing more is
// not watched: only an OPEN fold can go silent.
func TestASettledResponseArmsNoStallWindow(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")

	// Act.
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-1", &conversationv1.AgentResponseSuccess{
			Prose: &conversationv1.AgentResponseProse{Markdown: "the answer"},
		}, nil), nil, nil)

	// Assert.
	if armed := h.clock.live(); armed != nil {
		t.Fatal("a settled response fold left a stall window armed")
	}
}

// TestAStallWindowThatLostItsRaceRaisesNothing pins the guard on the clock's
// own goroutine: a window that fired while a frame disarmed it must not report
// a fold that is moving as silent.
func TestAStallWindowThatLostItsRaceRaisesNothing(t *testing.T) {
	// Arrange: a window armed, then captured before a frame disarms it.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-1", &conversationv1.AgentResponseUpdate{NewMarkdown: "half an ans"}, nil), nil, nil)
	stale := h.clock.live()
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-1", &conversationv1.AgentResponseUpdate{NewMarkdown: "wer"}, nil), nil, nil)

	// Act: the superseded window fires anyway.
	stale.f()

	// Assert.
	if fault := h.standingAnswerFault(); fault != nil {
		t.Fatalf("a superseded stall window raised a fault: %v", fault.Evidence)
	}
}

// TestTheFooterLineIsTerseAndSaysWhichWayTheAnswerWasLost pins the chip's line:
// one short phrase per `why`, so the strip's one elastic cell can carry it.
func TestTheFooterLineIsTerseAndSaysWhichWayTheAnswerWasLost(t *testing.T) {
	tests := []struct {
		name string
		why  string
		want string
	}{
		{"the terminal named nothing", whyNoAnswerNamed, "the turn named no answering response"},
		{"the named answer resolves to nothing", whyAnswerRowUnresolved, "the named answer has no drawn row"},
		{"an open response went silent", whyStalled, "no response frame for 1m30s"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)

			// Act.
			got := h.resolver.answerFaultLine(tt.why)

			// Assert.
			if got != tt.want {
				t.Fatalf("answerFaultLine(%q) = %q, want %q", tt.why, got, tt.want)
			}
		})
	}
}

// TestASiblingFoldMovingDoesNotAnswerAnotherFoldsStall pins the scoping: the
// stall is about ONE fold, and a different response block of the same turn
// paying out says nothing about the one that went silent.
func TestASiblingFoldMovingDoesNotAnswerAnotherFoldsStall(t *testing.T) {
	// Arrange: unit-1 stalls.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-1", &conversationv1.AgentResponseUpdate{NewMarkdown: "half an ans"}, nil), nil, nil)
	h.clock.elapse()
	if h.standingAnswerFault() == nil {
		t.Fatal("arrange: the stall did not stand")
	}

	// Act: a DIFFERENT block of the same turn pays out.
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-2", &conversationv1.AgentResponseUpdate{NewMarkdown: "a second block"}, nil), nil, nil)

	// Assert: unit-1's stall still stands.
	fault := h.standingAnswerFault()
	if fault == nil {
		t.Fatal("a sibling fold's frame retracted another fold's stall")
	}
	if fault.Evidence["unit"] != "unit-1" {
		t.Fatalf("unit = %q, want the stalled fold's", fault.Evidence["unit"])
	}
}

// ---- RAISED ONCE PER OCCURRENCE ----

// The shape the owner's workspace replayed on every boot (2026-10-02): an
// ADOPTED turn — one the vendor started on its own, here a stopped background
// task's notification answered with no reply — whose terminal names an answer
// no plane stored (the shim's fold named the keep-alive's "." it had kept from
// the turn before).
const (
	adoptedTurn  = "adopted-d8d296ab-6fde-45f2-ae82-e0c896b0aaee"
	unstoredUnit = "msg_011CfcgDhgcB7pSBohLKm2Yp:0"
)

// adoptedPromptEntry is an adopted turn's opening row as the store keeps it:
// a VENDOR_STARTED prompt with no words said.
func adoptedPromptEntry(turn string) *conversationv1.HistoryEntry {
	return &conversationv1.HistoryEntry{
		Entry: &conversationv1.HistoryEntry_UserPrompt{UserPrompt: &conversationv1.AgentPrompt{
			Id:     &conversationv1.TurnId{Value: turn},
			Agent:  mainAgent(),
			Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_VENDOR_STARTED,
			Said:   &conversationv1.UserSaid{Content: &conversationv1.UserContent{}},
		}},
	}
}

// adoptedHistory is the page that carries the adopted turn: its prompt, then
// its terminal naming the unstored unit, served newest first.
func adoptedHistory() *conversationv1.HistoryPage {
	return historyPage(&conversationv1.HistoryFloor{},
		frameEntry(mainAgent(), completedWith(unstoredUnit)),
		adoptedPromptEntry(adoptedTurn))
}

// concludeAdoptedLive runs the adopted turn as it happens: its prompt, then its
// terminal naming the unstored unit.
func (h *harness) concludeAdoptedLive() {
	h.t.Helper()
	h.promptWith(adoptedTurn, conversationv1.PromptOrigin_PROMPT_ORIGIN_VENDOR_STARTED)
	turn := ids.TurnID(adoptedTurn)
	h.resolver.OnAgentTerminal(testWorkspace, mainAgent(), &turn, completedWith(unstoredUnit), nil, nil)
}

// recordedByAnEarlierDaemon seeds the fault record with the verdict a daemon
// before this one raised and that has since been retired.
func (h *harness) recordedByAnEarlierDaemon(turn, unit, why string) {
	h.t.Helper()
	ws := testWorkspace
	id, err := h.faults.OpenFault(context.Background(), wsm.Fault{
		Workspace: &ws, Kind: health.KindFinalAnswerUnresolved,
		Evidence: map[string]string{"turn": turn, "unit": unit, "why": why},
	})
	if err != nil {
		h.t.Fatalf("OpenFault: %v", err)
	}
	if err := h.faults.CloseFault(context.Background(), id, time.Time{}); err != nil {
		h.t.Fatalf("CloseFault: %v", err)
	}
}

// recordsAt answers the records logged under one operation at one level.
func (h *harness) recordsAt(level, operation string) []dlog.Record {
	h.t.Helper()
	return dlog.FilterRecords(h.log.Records(), dlog.RecordQuery{Level: level, Operation: operation})
}

// TestATerminalVerdictIsRaisedOncePerOccurrence pins that an adopted turn's
// unresolved answer is raised the first time its terminal is judged — live or
// replayed — and never again, however often the terminal arrives after.
func TestATerminalVerdictIsRaisedOncePerOccurrence(t *testing.T) {
	tests := []struct {
		name       string
		arrange    func(h *harness)
		arrive     func(h *harness)
		wantErrors int
		wantInfos  int
		wantOpened int
	}{
		{
			name:       "the terminal arrives live",
			arrange:    func(*harness) {},
			arrive:     func(h *harness) { h.concludeAdoptedLive() },
			wantErrors: 1, wantInfos: 0, wantOpened: 1,
		},
		{
			name:       "the terminal is replayed and no daemon recorded its verdict",
			arrange:    func(*harness) {},
			arrive:     func(h *harness) { h.replay(adoptedHistory()) },
			wantErrors: 1, wantInfos: 0, wantOpened: 1,
		},
		{
			name: "the terminal is replayed and an earlier daemon recorded its verdict",
			arrange: func(h *harness) {
				h.recordedByAnEarlierDaemon(adoptedTurn, unstoredUnit, whyAnswerRowUnresolved)
			},
			arrive:     func(h *harness) { h.replay(adoptedHistory()) },
			wantErrors: 0, wantInfos: 1, wantOpened: 1,
		},
		{
			name:    "the same history is replayed twice",
			arrange: func(*harness) {},
			arrive: func(h *harness) {
				h.replay(adoptedHistory())
				h.replay(adoptedHistory())
			},
			wantErrors: 1, wantInfos: 1, wantOpened: 1,
		},
		{
			name:    "the live terminal's page is replayed after it",
			arrange: func(*harness) {},
			arrive: func(h *harness) {
				h.concludeAdoptedLive()
				h.replay(adoptedHistory())
			},
			wantErrors: 1, wantInfos: 1, wantOpened: 1,
		},
		{
			name:    "the terminal arrives live again from another store plane",
			arrange: func(*harness) {},
			arrive: func(h *harness) {
				h.concludeAdoptedLive()
				turn := ids.TurnID(adoptedTurn)
				h.resolver.OnAgentTerminal(testWorkspace, mainAgent(), &turn, completedWith(unstoredUnit), nil, nil)
			},
			wantErrors: 1, wantInfos: 1, wantOpened: 1,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			tt.arrange(h)

			// Act.
			tt.arrive(h)

			// Assert.
			errs := h.recordsAt("error", "daemon.feed.final_answer_unresolved")
			infos := h.recordsAt("info", "daemon.feed.final_answer_verdict_recorded")
			opened := len(h.faults.opened)
			if len(errs) != tt.wantErrors || len(infos) != tt.wantInfos || opened != tt.wantOpened {
				t.Fatalf("errors, infos, faults opened = %d, %d, %d; want %d, %d, %d",
					len(errs), len(infos), opened, tt.wantErrors, tt.wantInfos, tt.wantOpened)
			}
		})
	}
}

// TestARecordedVerdictNamesTheAdoptedTurnAndItsUnit pins the INFO record's
// evidence: a reader of the log can still find which turn lost which answer.
func TestARecordedVerdictNamesTheAdoptedTurnAndItsUnit(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.recordedByAnEarlierDaemon(adoptedTurn, unstoredUnit, whyAnswerRowUnresolved)

	// Act.
	h.replay(adoptedHistory())

	// Assert.
	infos := h.recordsAt("info", "daemon.feed.final_answer_verdict_recorded")
	if len(infos) != 1 {
		t.Fatalf("recorded-verdict INFO records = %d, want one", len(infos))
	}
	ctx := infos[0].Context
	if ctx["turn"] != adoptedTurn || ctx["unit"] != unstoredUnit || ctx["why"] != whyAnswerRowUnresolved || ctx["plane"] != "history" {
		t.Fatalf("record context = %v, want the adopted turn, its unit, the why and the history plane", ctx)
	}
}

// TestARecordedVerdictLeavesNoFaultStanding pins that a verdict an earlier
// daemon raised does not come back to the footer on a replay.
func TestARecordedVerdictLeavesNoFaultStanding(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.recordedByAnEarlierDaemon(adoptedTurn, unstoredUnit, whyAnswerRowUnresolved)

	// Act.
	h.replay(adoptedHistory())

	// Assert.
	if fault := h.standingAnswerFault(); fault != nil {
		t.Fatalf("a recorded verdict stands again after a replay: %v", fault.Evidence)
	}
}

// TestAVerdictRecordedForAnotherTurnDoesNotAnswerForThisOne pins the match: a
// record about a different occurrence leaves this one to be raised.
func TestAVerdictRecordedForAnotherTurnDoesNotAnswerForThisOne(t *testing.T) {
	tests := []struct {
		name string
		turn string
		unit string
		why  string
	}{
		{name: "another turn", turn: "adopted-other", unit: unstoredUnit, why: whyAnswerRowUnresolved},
		{name: "another unit", turn: adoptedTurn, unit: "msg_other:0", why: whyAnswerRowUnresolved},
		{name: "another why", turn: adoptedTurn, unit: unstoredUnit, why: whyNoAnswerNamed},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			h.recordedByAnEarlierDaemon(tt.turn, tt.unit, tt.why)

			// Act.
			h.replay(adoptedHistory())

			// Assert.
			if got := h.recordsAt("error", "daemon.feed.final_answer_unresolved"); len(got) != 1 {
				t.Fatalf("unresolved ERROR records = %d, want the verdict raised once", len(got))
			}
		})
	}
}

// TestAnUnreadableFaultRecordRaisesTheVerdictAsNew pins the failure direction:
// a record that cannot answer never silences a verdict, and says so at ERROR.
func TestAnUnreadableFaultRecordRaisesTheVerdictAsNew(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.faults.recordedErr = errors.New("the state database is locked")

	// Act.
	h.replay(adoptedHistory())

	// Assert.
	unreadable := h.recordsAt("error", "daemon.feed.final_answer_record_unreadable")
	raised := h.recordsAt("error", "daemon.feed.final_answer_unresolved")
	if len(unreadable) != 1 || len(raised) != 1 {
		t.Fatalf("unreadable, unresolved ERROR records = %d, %d; want one of each", len(unreadable), len(raised))
	}
}

// TestAStallThatRecursOnTheSameFoldIsRaisedAgain pins that a stall is never
// looked up in the record: the same fold going silent a second time is a
// second stall, and it is raised.
func TestAStallThatRecursOnTheSameFoldIsRaisedAgain(t *testing.T) {
	// Arrange: the fold stalls, a frame clears it, and it goes silent again.
	h := newHarness(t)
	h.deliverPrompt("turn-1", "do the thing")
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-1", &conversationv1.AgentResponseUpdate{NewMarkdown: "half an ans"}, nil), nil, nil)
	h.clock.elapse()
	h.resolver.OnActivity(testWorkspace, mainAgent(),
		responseFrame("unit-1", &conversationv1.AgentResponseUpdate{NewMarkdown: "wer, and then"}, nil), nil, nil)

	// Act.
	h.clock.elapse()

	// Assert.
	fault := h.standingAnswerFault()
	if fault == nil || fault.Evidence["why"] != whyStalled {
		t.Fatalf("standing fault = %v, want the second stall standing", fault)
	}
	if got := len(h.faults.opened); got != 2 {
		t.Fatalf("faults opened = %d, want one per stall", got)
	}
}

// TestAnUnresolvedAnswerRecordNamesItsPlaneAndWhetherTheRowWasDrawn pins the
// diagnosis the ERROR record carries: which plane delivered the terminal, and
// whether the named answer ever drew a row.
func TestAnUnresolvedAnswerRecordNamesItsPlaneAndWhetherTheRowWasDrawn(t *testing.T) {
	tests := []struct {
		name      string
		arrive    func(h *harness)
		wantPlane string
	}{
		{
			name: "a live terminal naming a unit no row drew",
			arrive: func(h *harness) {
				h.deliverPrompt("turn-1", "do the thing")
				turn := ids.TurnID("turn-1")
				h.resolver.OnAgentTerminal(testWorkspace, mainAgent(), &turn, completedWith("unit-never-drawn"), nil, nil)
			},
			wantPlane: "live",
		},
		{
			name:      "a replayed terminal naming a unit the page never drew",
			arrive:    func(h *harness) { h.replay(adoptedHistory()) },
			wantPlane: "history",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)

			// Act.
			tt.arrive(h)

			// Assert.
			records := h.recordsAt("error", "daemon.feed.final_answer_unresolved")
			if len(records) != 1 {
				t.Fatalf("unresolved ERROR records = %d, want exactly one", len(records))
			}
			ctx := records[0].Context
			if ctx["plane"] != tt.wantPlane || ctx["answer_row_known"] != false {
				t.Fatalf("record context = %v, want plane %q and answer_row_known false", ctx, tt.wantPlane)
			}
		})
	}
}

// ---- AN ANSWER ON A PAGE THE WALK HAS NOT LOADED ----

// cutAnswerBook is turn-1 answered by ans-1 and concluded naming it, on a store
// page of two serving turn heads: [terminal ans-3 | head prompt-1, steps
// between] [ans-2 ans-1] [prompt-1 prompt-0]. The newest page holds the turn's
// terminal while the answer it names stands with its earlier steps below.
func (h *harness) cutAnswerBook() {
	book := []bookEntry{{entry: promptEntry("turn-0", "first")}, {entry: promptEntry("turn-1", "long")}}
	for i := 1; i <= 3; i++ {
		book = append(book, answerEntry("turn-1", fmt.Sprintf("ans-%d", i)))
	}
	book = append(book, bookEntry{turn: "turn-1", entry: frameEntry(mainAgent(), completedWith("ans-1"))})
	store := h.mainBook(2, book)
	store.heads = true
}

func TestAnAnswerOnAnUnloadedPageRaisesNoFault(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.cutAnswerBook()

	// Act: a reader opens the newest page, the terminal on it.
	h.openPage(rootFeed(), "reader-1")

	// Assert.
	if got := h.errorRecords("daemon.feed.final_answer_unresolved"); len(got) != 0 {
		t.Fatalf("an answer on an unloaded page logged %d unresolved records, want none", len(got))
	}
	if fault := h.standingAnswerFault(); fault != nil {
		t.Fatalf("an answer on an unloaded page raised a fault: %v", fault.Evidence)
	}
}

func TestAnAnswerOnAnUnloadedPageIsRecordedPending(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.cutAnswerBook()

	// Act.
	h.openPage(rootFeed(), "reader-1")

	// Assert.
	if !h.hasRecordWith(dlog.LevelInfo, "daemon.feed.final_answer_pending", "unit", "ans-1") {
		t.Fatal("no INFO record says the answer waits on an older page")
	}
}

func TestAPendingAnswerIsDrawnGreenWhenTheWalkLoadsItsPage(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.cutAnswerBook()
	h.openPage(rootFeed(), "reader-1")

	// Act: the walk loads the page holding ans-1.
	h.nextPage("reader-1")

	// Assert.
	row, ok := h.findRow(rootFeed(), h.responseRowID("ans-1"))
	if !ok || !row.GetActivity().GetResponse().GetFinalAnswer() {
		t.Fatalf("ans-1 row = %v, want it drawn as the turn's final answer", row)
	}
	if !h.hasRecordWith(dlog.LevelInfo, "daemon.feed.final_answer_landed_late", "unit", "ans-1") {
		t.Fatal("no INFO record says the held answer landed")
	}
}

func TestAPendingAnswerLeavesTheOtherResponsesUnmarked(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.cutAnswerBook()
	h.openPage(rootFeed(), "reader-1")

	// Act.
	h.nextPage("reader-1")

	// Assert: only the named answer is green.
	for _, unit := range []string{"ans-2", "ans-3"} {
		if row, ok := h.findRow(rootFeed(), h.responseRowID(unit)); ok && row.GetActivity().GetResponse().GetFinalAnswer() {
			t.Fatalf("%s was drawn as a final answer; only ans-1 was named", unit)
		}
	}
}
