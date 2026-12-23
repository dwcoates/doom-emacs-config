package feed

import (
	"context"
	"strings"
	"testing"
	"time"

	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"

	"google.golang.org/protobuf/proto"

	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/feedorder"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// ---- helpers: entries stated at a conversation place ----

// placeAt is a recorded conversation place at AT_MS, ordinal 0.
func placeAt(atMs int64) *conversationv1.ConversationPlace {
	return &conversationv1.ConversationPlace{AtMs: atMs}
}

// pagedEntry is one page entry and the place its serving side stated for it.
type pagedEntry struct {
	atMs  int64
	entry *conversationv1.HistoryEntry
}

// placedPage is a replayed history whose every entry carries a recorded place,
// NEWEST FIRST as a page is served, each at a pointer of its own.
func placedPage(boundary any, newestFirst ...pagedEntry) *conversationv1.HistoryPage {
	entries := make([]*conversationv1.HistoryEntry, 0, len(newestFirst))
	for _, e := range newestFirst {
		entries = append(entries, e.entry)
	}
	page := historyPage(boundary, entries...)
	for i, e := range newestFirst {
		page.Entries[i].Place = &conversationv1.HistoryEntryAt_RecordedPlace{RecordedPlace: placeAt(e.atMs)}
	}
	return page
}

// deliverPromptAt delivers a live prompt whose entry sits at AT_MS.
func (h *harness) deliverPromptAt(turn, text string, atMs int64) {
	h.t.Helper()
	h.resolver.OnPrompt(testWorkspace, mainAgent(), &conversationv1.AgentPrompt{
		Id:     &conversationv1.TurnId{Value: turn},
		Agent:  mainAgent(),
		Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT,
		Said: &conversationv1.UserSaid{Content: &conversationv1.UserContent{
			Blocks: []*conversationv1.UserContentBlock{textBlock(text)},
		}},
	}, placeAt(atMs))
}

// sendAt delivers a live activity whose entry sits at AT_MS.
func (h *harness) sendAt(act *conversationv1.AgentActivity, atMs int64) {
	h.t.Helper()
	h.resolver.OnActivity(testWorkspace, mainAgent(), act, nil, placeAt(atMs))
}

// cutPlaced delivers a live context cut whose entry sits at AT_MS.
func (h *harness) cutPlaced(at string, cut *conversationv1.ContextCut, atMs int64) {
	h.t.Helper()
	h.resolver.OnContextCut(testWorkspace, mainAgent(), cut,
		&conversationv1.HistoryPointer{Value: at}, nil, placeAt(atMs))
}

// orderOf is the order key a feed's row carries.
func (h *harness) orderOf(feed feedid.Feed, id string) string {
	h.t.Helper()
	return h.rowByID(feed, id).GetOrder().GetKey()
}

// settledResponse is a settled prose block of UNIT, as a live activity.
func settledResponse(unit, text string) *conversationv1.AgentActivity {
	return responseSuccessActivity(unit, text)
}

// ---- the key itself ----

func TestEntryBaseOrdersAsThePlace(t *testing.T) {
	// Arrange.
	tests := []struct {
		name          string
		before, after *conversationv1.ConversationPlace
	}{
		{name: "an earlier instant sorts first", before: placeAt(9), after: placeAt(10)},
		{name: "a wider instant still sorts numerically", before: placeAt(0xfff), after: placeAt(0x1000)},
		{name: "a lower ordinal of one instant sorts first", before: &conversationv1.ConversationPlace{AtMs: 5, Ordinal: 1}, after: &conversationv1.ConversationPlace{AtMs: 5, Ordinal: 2}},
	}

	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			before, after := entryBase('2', tc.before), entryBase('2', tc.after)

			// Assert.
			if !(before < after) {
				t.Fatalf("key %q does not sort before %q", before, after)
			}
		})
	}
}

func TestAFollowerSortsBetweenItsBaseAndTheNextEntry(t *testing.T) {
	// Arrange.
	base := entryBase('2', placeAt(10)) + "00000000"
	next := entryBase('2', placeAt(11)) + "00000000"

	// Act.
	follower := baseOf(base) + string(feedorder.FollowSep) + "00000001"

	// Assert.
	if !(base < follower && follower < next) {
		t.Fatalf("follower %q is not between %q and %q", follower, base, next)
	}
}

func TestBaseOf(t *testing.T) {
	// Arrange.
	tests := []struct {
		name, key, want string
	}{
		{name: "an entry's key is its own base", key: "2abc", want: "2abc"},
		{name: "a follower's base is the part before the separator", key: "2abc.00000003", want: "2abc"},
	}

	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := baseOf(tc.key)

			// Assert.
			if got != tc.want {
				t.Fatalf("baseOf(%q) = %q, want %q", tc.key, got, tc.want)
			}
		})
	}
}

// ---- every row carries its order ----

func TestEveryPublishedRowCarriesAnOrderKey(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	h.deliverPromptAt("turn-1", "a prompt", 100)
	h.sendAt(settledResponse("unit-1", "an answer"), 200)

	// Assert.
	for _, row := range h.rows(rootFeed()) {
		if row.GetOrder().GetKey() == "" {
			t.Fatalf("row %s carries no order key", row.GetId().GetValue())
		}
	}
}

func TestARowDrawnWithoutAnEntryCarriesAnOrderKey(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act: a daemon-synthesized row, drawn from no entry at all.
	h.resolver.UpsertCommandRefused(testWorkspace, "/agents", "not supported", true)

	// Assert.
	for _, row := range h.rows(rootFeed()) {
		if row.GetOrder().GetKey() == "" {
			t.Fatalf("row %s carries no order key", row.GetId().GetValue())
		}
	}
}

func TestARemovalCarriesTheRemovedRowsKey(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.deliverPromptAt("turn-1", "a prompt", 100)
	id := h.promptRowID("turn-1")
	key := h.orderOf(rootFeed(), id)
	_, token := h.openPage(rootFeed(), "reader-1")
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	tail, err := h.resolver.Tail(ctx, testWorkspace, rootFeed(), token)
	if err != nil {
		t.Fatalf("Tail: %v", err)
	}
	rows := tailRows(ctx, tail)

	// Act.
	h.resolver.mu.Lock()
	h.resolver.retire(h.resolver.state(testWorkspace), rootFeed(), id)
	h.resolver.mu.Unlock()

	// Assert.
	removal := <-rows
	if removal.GetRemoved() == nil || removal.GetOrder().GetKey() != key {
		t.Fatalf("removal = %v, want the removed row's key %q", removal, key)
	}
}

// ---- THE INCIDENT: a late row lands where it belongs ----

// TestALateRowIsPlacedAmongItsNeighbors reproduces the 2026-09-27 incident:
// two response rows written at 13:30 and 13:44 reached the feed only after the
// 14:36 answer and its turn's end. They are placed between the rows around
// their own places, never below the rows that arrived before them.
func TestALateRowIsPlacedAmongItsNeighbors(t *testing.T) {
	// Arrange: the conversation up to the 14:36 answer, drawn as it happened.
	h := newHarness(t)
	h.deliverPromptAt("turn-1", "the 13:29 prompt", 1329)
	h.sendAt(settledResponse("answer-1400", "an answer at 14:00"), 1400)
	h.sendAt(settledResponse("answer-1436", "the answer at 14:36"), 1436)

	// Act: the 13:30 and 13:44 responses arrive late.
	h.sendAt(settledResponse("late-1330", "written at 13:30"), 1330)
	h.sendAt(settledResponse("late-1344", "written at 13:44"), 1344)

	// Assert: the feed's order, and every row's key, is conversation order.
	want := []string{
		h.promptRowID("turn-1"),
		h.responseRowID("late-1330"),
		h.responseRowID("late-1344"),
		h.responseRowID("answer-1400"),
		h.responseRowID("answer-1436"),
	}
	rows := h.rows(rootFeed())
	got := rowIDs(rows)
	if strings.Join(got, "\n") != strings.Join(want, "\n") {
		t.Fatalf("feed order =\n%s\nwant\n%s", strings.Join(got, "\n"), strings.Join(want, "\n"))
	}
	for i := 1; i < len(rows); i++ {
		if !(rows[i-1].GetOrder().GetKey() < rows[i].GetOrder().GetKey()) {
			t.Fatalf("row %d's key %q does not sort after row %d's %q", i, rows[i].GetOrder().GetKey(), i-1, rows[i-1].GetOrder().GetKey())
		}
	}
}

func TestALateRowIsPushedWithTheKeyOfItsTruePlace(t *testing.T) {
	// Arrange: a reader following the tail of a feed that has moved on.
	h := newHarness(t)
	h.deliverPromptAt("turn-1", "the prompt", 1329)
	h.sendAt(settledResponse("answer-1436", "the answer at 14:36"), 1436)
	_, token := h.openPage(rootFeed(), "reader-1")
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	tail, err := h.resolver.Tail(ctx, testWorkspace, rootFeed(), token)
	if err != nil {
		t.Fatalf("Tail: %v", err)
	}
	rows := tailRows(ctx, tail)

	// Act.
	h.sendAt(settledResponse("late-1330", "written at 13:30"), 1330)

	// Assert: the push states a key between the prompt and the later answer.
	pushed := <-rows
	key := pushed.GetOrder().GetKey()
	if !(h.orderOf(rootFeed(), h.promptRowID("turn-1")) < key && key < h.orderOf(rootFeed(), h.responseRowID("answer-1436"))) {
		t.Fatalf("the late row was pushed with key %q, not between its neighbors", key)
	}
}

// ---- an update never moves a row ----

func TestAnUpdateKeepsTheRowsKey(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.sendAt(settledResponse("unit-1", "first words"), 100)
	before := h.orderOf(rootFeed(), h.responseRowID("unit-1"))

	// Act: the same unit grows, delivered at a later place (the other plane).
	h.sendAt(settledResponse("unit-1", "first words, and more"), 900)

	// Assert.
	if after := h.orderOf(rootFeed(), h.responseRowID("unit-1")); after != before {
		t.Fatalf("the update moved the row: key %q became %q", before, after)
	}
}

func TestARestatementCarryingAnotherKeyIsAnErrorAndKeepsTheKey(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.sendAt(settledResponse("unit-1", "first words"), 100)
	id := h.responseRowID("unit-1")
	key := h.orderOf(rootFeed(), id)
	restated := cloneRow(t, h.rowByID(rootFeed(), id))
	restated.Order = &frontendv1.FeedRowOrder{Key: "2-not-its-key"}
	restated.Turn = &conversationv1.TurnId{Value: "turn-restated"}

	// Act.
	h.resolver.mu.Lock()
	h.resolver.upsert(h.resolver.state(testWorkspace), placement{feed: rootFeed()}, restated, true)
	h.resolver.mu.Unlock()

	// Assert.
	if !h.hasRecord("error", "daemon.feed.order_changed") {
		t.Fatal("a restated row carrying another key was not recorded at ERROR")
	}
	if got := h.orderOf(rootFeed(), id); got != key {
		t.Fatalf("the row's key became %q, want it kept at %q", got, key)
	}
}

// ---- keys survive a restart ----

func TestKeysAreIdenticalAcrossADaemonRestart(t *testing.T) {
	// Arrange: one daemon draws the conversation live.
	live := newHarness(t)
	live.deliverPromptAt("turn-1", "the prompt", 100)
	live.sendAt(settledResponse("unit-1", "the answer"), 200)
	want := map[string]string{}
	for _, row := range live.rows(rootFeed()) {
		want[row.GetId().GetValue()] = row.GetOrder().GetKey()
	}

	// Act: a restarted daemon draws the same entries from the store's page.
	restarted := newHarness(t)
	restarted.replay(placedPage(&conversationv1.HistoryFloor{},
		pagedEntry{atMs: 200, entry: frameEntry(mainAgent(), &conversationv1.AgentUpdate{
			Update: &conversationv1.AgentUpdate_Activity{Activity: settledResponse("unit-1", "the answer")},
		})},
		pagedEntry{atMs: 100, entry: promptEntry("turn-1", "the prompt")},
	))

	// Assert.
	for id, key := range want {
		if got := restarted.orderOf(rootFeed(), id); got != key {
			t.Fatalf("row %s: key %q after the restart, %q before", id, got, key)
		}
	}
}

func TestARecordedEndingKeepsItsKeyAndTheNextPromptsAcrossADaemonRestart(t *testing.T) {
	// Arrange: one daemon draws a turn that its door closed with no terminal,
	// then the next turn's prompt, live.
	live := newHarness(t)
	live.deliverPromptAt("turn-1", "the first prompt", 100)
	live.sendAt(settledResponse("unit-1", "the answer"), 200)
	live.closeTurn("turn-1", wsm.CloseAgentDied)
	live.deliverPromptAt("turn-2", "the second prompt", 300)
	want := map[string]string{}
	for _, row := range live.rows(rootFeed()) {
		want[row.GetId().GetValue()] = row.GetOrder().GetKey()
	}

	// Act: a restarted daemon replays the same entries, and ends turn-1 from
	// its recorded close as it draws turn-2's prompt.
	restarted := newHarness(t)
	restarted.closes = map[ids.TurnID]wsm.RecordedClose{"turn-1": {How: wsm.CloseAgentDied, At: closedAt}}
	restarted.replay(placedPage(&conversationv1.HistoryFloor{},
		pagedEntry{atMs: 300, entry: promptEntry("turn-2", "the second prompt")},
		pagedEntry{atMs: 200, entry: frameEntry(mainAgent(), &conversationv1.AgentUpdate{
			Update: &conversationv1.AgentUpdate_Activity{Activity: settledResponse("unit-1", "the answer")},
		})},
		pagedEntry{atMs: 100, entry: promptEntry("turn-1", "the first prompt")},
	))

	// Assert: the ending is no row of turn-2's prompt entry, so neither row's
	// key depends on which daemon drew it.
	if _, ok := want[live.turnEndedRowID("turn-1")]; !ok {
		t.Fatal("the live daemon drew no ending for turn-1")
	}
	for id, key := range want {
		if got := restarted.orderOf(rootFeed(), id); got != key {
			t.Fatalf("row %s: key %q after the restart, %q before", id, got, key)
		}
	}
}

// ---- rows with no stated place ----

func TestAnUnplacedEntrysRowFollowsTheFeedsNewestRow(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.sendAt(settledResponse("unit-1", "placed"), 500)

	// Act: the serving side stated no place for the next entry.
	h.send(settledResponse("unit-2", "unplaced"))

	// Assert: it lands after the newest row, and says why.
	if got := rowIDs(h.rows(rootFeed())); got[len(got)-1] != h.responseRowID("unit-2") {
		t.Fatalf("feed order = %v, want the unplaced row last", got)
	}
	if !h.hasRecordWith("info", "daemon.feed.row_placed", "how", "entry_unplaced") {
		t.Fatal("the receipt-order fallback was not recorded")
	}
}

func TestANonPositivePlaceIsAnErrorAndTheRowFollows(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.sendAt(settledResponse("unit-1", "placed"), 500)

	// Act.
	h.sendAt(settledResponse("unit-2", "misplaced"), 0)

	// Assert.
	if !h.hasRecord("error", "daemon.feed.place_invalid") {
		t.Fatal("a non-positive place was not recorded at ERROR")
	}
	if got := rowIDs(h.rows(rootFeed())); got[len(got)-1] != h.responseRowID("unit-2") {
		t.Fatalf("feed order = %v, want the misplaced row to follow the newest", got)
	}
}

func TestARowTheReplayMakesFollowsTheReplaysOwnRows(t *testing.T) {
	// Arrange: a live row stands at a later place than the page will reach.
	h := newHarness(t)
	h.deliverPromptAt("turn-9", "a later turn", 900)

	// Act: a page whose last turn has no terminal on it, closed by the record,
	// so the replay draws that turn's end itself.
	h.closes = map[ids.TurnID]wsm.RecordedClose{"turn-1": {How: wsm.CloseAgentDied, At: closedAt}}
	h.replay(placedPage(&conversationv1.HistoryFloor{},
		pagedEntry{atMs: 200, entry: frameEntry(mainAgent(), &conversationv1.AgentUpdate{
			Update: &conversationv1.AgentUpdate_Activity{Activity: settledResponse("unit-1", "the answer")},
		})},
		pagedEntry{atMs: 100, entry: promptEntry("turn-1", "the prompt")},
	))

	// Assert: the turn's end sits after its answer and before the later turn.
	got := rowIDs(h.rows(rootFeed()))
	end, later := indexOfID(got, h.turnEndedRowID("turn-1")), indexOfID(got, h.promptRowID("turn-9"))
	answer := indexOfID(got, h.responseRowID("unit-1"))
	if end < 0 || !(answer < end && end < later) {
		t.Fatalf("feed order = %v, want the replayed turn end between its answer and the later turn", got)
	}
}

func TestReplayDrew(t *testing.T) {
	entry := placeAt(200)
	ownBase := entryBase(orderClass(planeHistory), entry)
	otherBase := entryBase(orderClass(planeHistory), placeAt(900))
	cases := []struct {
		name       string
		inEntry    bool
		entryPlace *conversationv1.ConversationPlace
		key        string
		seen       bool
		want       bool
	}{
		{name: "a first draw in an entry", inEntry: true, entryPlace: entry, key: otherBase + "00000000", seen: false, want: true},
		{name: "a first draw outside any entry", key: otherBase + ".00000001", seen: false, want: true},
		{name: "a restatement of a row of the entry in force", inEntry: true, entryPlace: entry, key: ownBase + "00000000", seen: true, want: true},
		{name: "a restatement of a follower of the entry in force", inEntry: true, entryPlace: entry, key: ownBase + ".00000001", seen: true, want: true},
		{name: "a restatement of another entry's row", inEntry: true, entryPlace: entry, key: otherBase + "00000000", seen: true, want: false},
		{name: "a restatement while no entry is in force", key: ownBase + "00000000", seen: true, want: false},
		{name: "a restatement while an unplaced entry is in force", inEntry: true, key: ownBase + "00000000", seen: true, want: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s := &wsState{plane: planeHistory, inEntry: tc.inEntry, entryPlace: tc.entryPlace}

			// Act
			got := s.replayDrew(tc.key, tc.seen)

			// Assert
			if got != tc.want {
				t.Fatalf("replayDrew(%q, %v) = %v, want %v", tc.key, tc.seen, got, tc.want)
			}
		})
	}
}

// drawLiveNewerTurn draws, live, a turn newer than any page the test replays:
// its prompt, a plain response, and its close, so its response is the feed's
// newest.
func (h *harness) drawLiveNewerTurn() {
	h.t.Helper()
	h.deliverPromptAt("live-turn", "a newer prompt", 1000)
	h.sendAt(settledResponse("live-1", "a plain answer"), 1100)
	h.closeTurn("live-turn", wsm.CloseAgentDied)
}

// replayLabeledTurn replays turn-1 (a prompt and a labeled response, ended by
// its recorded close) and turn-2's prompt after it.
func (h *harness) replayLabeledTurn() {
	h.t.Helper()
	h.closes = map[ids.TurnID]wsm.RecordedClose{"turn-1": {How: wsm.CloseAgentDied, At: closedAt}}
	h.replay(placedPage(&conversationv1.HistoryFloor{},
		pagedEntry{atMs: 300, entry: promptEntry("turn-2", "the second prompt")},
		pagedEntry{atMs: 200, entry: frameEntry(mainAgent(), &conversationv1.AgentUpdate{
			Update: &conversationv1.AgentUpdate_Activity{Activity: settledResponse("unit-1", answeredTree)},
		})},
		pagedEntry{atMs: 100, entry: promptEntry("turn-1", "the first prompt")},
	))
}

func TestARecordedEndingFollowsItsTurnNotTheFeedsNewestLiveResponse(t *testing.T) {
	// Arrange: a live turn's response is the feed's newest response.
	h := newHarness(t)
	h.drawLiveNewerTurn()

	// Act: a replay draws a turn whose labeled response restates every
	// response's answers, then ends that turn from its recorded close.
	h.replayLabeledTurn()

	// Assert
	ending := h.orderOf(rootFeed(), h.turnEndedRowID("turn-1"))
	answer := h.orderOf(rootFeed(), h.responseRowID("unit-1"))
	if ending == "" || baseOf(ending) != baseOf(answer) {
		t.Fatalf("ending key %q, want a follower of its turn's response %q", ending, answer)
	}
	if next := h.orderOf(rootFeed(), h.promptRowID("turn-2")); !(ending < next) {
		t.Fatalf("ending key %q, want it before the next prompt's %q", ending, next)
	}
	if live := h.orderOf(rootFeed(), h.promptRowID("live-turn")); !(ending < live) {
		t.Fatalf("ending key %q, want it before the live turn's prompt %q", ending, live)
	}
}

func TestARecordedEndingsKeyDoesNotDependOnWhatWasLiveAtReplayTime(t *testing.T) {
	// Arrange: one daemon drew a newer turn live, the other drew nothing.
	withLive, withoutLive := newHarness(t), newHarness(t)
	withLive.drawLiveNewerTurn()

	// Act
	withLive.replayLabeledTurn()
	withoutLive.replayLabeledTurn()

	// Assert
	got := withLive.orderOf(rootFeed(), withLive.turnEndedRowID("turn-1"))
	want := withoutLive.orderOf(rootFeed(), withoutLive.turnEndedRowID("turn-1"))
	if want == "" || got != want {
		t.Fatalf("ending key %q with a live turn drawn, %q without", got, want)
	}
}

func TestARecordedEndingFollowsRowsTheReplayRestatedOverLiveOnes(t *testing.T) {
	// Arrange: turn-1 was drawn live with no close and its response not yet a
	// tree, then a newer live turn.
	h := newHarness(t)
	h.deliverPromptAt("turn-1", "the first prompt", 100)
	h.sendAt(settledResponse("unit-1", "the answer so far"), 200)
	h.drawLiveNewerTurn()

	// Act: a replay restates turn-1's rows, its response now labeled, which
	// restates every response's answers, and ends turn-1 from its recorded
	// close.
	h.replayLabeledTurn()

	// Assert
	ending := h.orderOf(rootFeed(), h.turnEndedRowID("turn-1"))
	answer := h.orderOf(rootFeed(), h.responseRowID("unit-1"))
	if ending == "" || baseOf(ending) != baseOf(answer) {
		t.Fatalf("ending key %q, want a follower of its turn's restated response %q", ending, answer)
	}
	if live := h.orderOf(rootFeed(), h.responseRowID("live-1")); !(ending < live) {
		t.Fatalf("ending key %q, want it before the newer live response %q", ending, live)
	}
}

// ---- republications are recorded ----

func TestAReplayRestatingAPlacedRowIsRecordedAtInfo(t *testing.T) {
	// Arrange: a reader follows a feed whose row was drawn live.
	h := newHarness(t)
	h.deliverPromptAt("turn-1", "the prompt", 100)
	h.sendAt(settledResponse("unit-1", "early words"), 200)
	_, token := h.openPage(rootFeed(), "reader-1")
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	if _, err := h.resolver.Tail(ctx, testWorkspace, rootFeed(), token); err != nil {
		t.Fatalf("Tail: %v", err)
	}

	// Act: a replay restates it with more.
	h.replay(placedPage(&conversationv1.HistoryFloor{},
		pagedEntry{atMs: 200, entry: frameEntry(mainAgent(), &conversationv1.AgentUpdate{
			Update: &conversationv1.AgentUpdate_Activity{Activity: settledResponse("unit-1", "early words and the rest")},
		})},
		pagedEntry{atMs: 100, entry: promptEntry("turn-1", "the prompt")},
	))

	// Assert.
	if !h.hasRecordWith("info", "daemon.feed.row_republished", "reason", "history_replay") {
		t.Fatal("a replay's re-push of a placed row was not recorded at INFO")
	}
}

func TestALiveEntryGrowingItsRowIsNotRecordedAtInfo(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	h.sendAt(settledResponse("unit-1", "early words"), 200)
	_, token := h.openPage(rootFeed(), "reader-1")
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	if _, err := h.resolver.Tail(ctx, testWorkspace, rootFeed(), token); err != nil {
		t.Fatalf("Tail: %v", err)
	}

	// Act.
	h.sendAt(settledResponse("unit-1", "early words and more"), 200)

	// Assert.
	if h.hasRecord("info", "daemon.feed.row_republished") {
		t.Fatal("a live entry growing its own row was recorded at INFO")
	}
}

// ---- the page walk ----

func TestALateRowOlderThanTheLoadedPageIsServedInPlaceByTheNextPage(t *testing.T) {
	// Arrange: a reader holds the newest store page of a longer book.
	h := newHarness(t)
	h.mainBook(2, promptsBook(3))
	h.openPage(rootFeed(), "reader-1")

	// Act: a row placed before everything the reader loaded arrives late.
	h.sendAt(settledResponse("late", "written at 150"), 150)
	page, err := h.olderPageOf(rootFeed(), "reader-1")
	if err != nil {
		t.Fatalf("OlderPage: %v", err)
	}

	// Assert: the older page is exactly the rows before the reader's oldest,
	// the late row in its place among them.
	want := []string{h.promptRowID("turn-0"), h.responseRowID("late")}
	if got := rowIDs(pageRows(t, page)); strings.Join(got, ",") != strings.Join(want, ",") {
		t.Fatalf("next page = %v, want %v", got, want)
	}
}

// responseRowID is the identity a root-feed activity row of UNIT carries.
func (h *harness) responseRowID(unit string) string {
	return activityRowID(rootFeed(), unit)
}

// turnEndedRowID is the identity a root-feed turn-ended row of TURN carries.
func (h *harness) turnEndedRowID(turn string) string {
	return testEncode(feedid.Ref{
		WS: testWorkspace, Feed: rootFeed(),
		Row: feedid.RowKey{Kind: feedid.KindTurnEnded, ID: turn},
	}).GetValue()
}

// hasRecordWith reports whether a record of this level and operation carried
// FIELD with VALUE.
func (h *harness) hasRecordWith(level, operation, field string, value any) bool {
	for _, record := range h.records() {
		if record.Level == level && record.Operation == operation && record.Context[field] == value {
			return true
		}
	}
	return false
}

// cloneRow copies a stored row so a test can restate it.
func cloneRow(t *testing.T, row *frontendv1.FeedRow) *frontendv1.FeedRow {
	t.Helper()
	out, ok := proto.Clone(row).(*frontendv1.FeedRow)
	if !ok {
		t.Fatal("the row could not be cloned")
	}
	return out
}

// indexOfID is ID's index in IDS, or -1.
func indexOfID(ids []string, id string) int {
	for i, got := range ids {
		if got == id {
			return i
		}
	}
	return -1
}

func TestADaemonRowMadeAfterAnOlderDaemonRowSortsAtTheMomentItWasMade(t *testing.T) {
	// Arrange: before the newest page is loaded the daemon made one row
	// between the book's two entries (a merge, at 150) and one after both (a
	// cold gate, at 1000). The feed holds only daemon rows, so the first says
	// nothing about where the conversation's newest row stands.
	h := newHarness(t)
	h.mainBook(3, promptsBook(2))
	h.nowMs = 150
	h.resolver.UpsertSynthesized(testWorkspace, rootFeed(), &frontendv1.FeedRow{
		Id:  &frontendv1.FeedId{Value: "row|merge"},
		Row: &frontendv1.FeedRow_Activity{Activity: &frontendv1.FeedTurnActivity{}},
	})
	h.nowMs = 1_000
	h.resolver.UpsertSynthesized(testWorkspace, rootFeed(), &frontendv1.FeedRow{
		Id:  &frontendv1.FeedId{Value: "row|cold-gate"},
		Row: &frontendv1.FeedRow_Activity{Activity: &frontendv1.FeedTurnActivity{}},
	})

	// Act.
	page, _ := h.openPage(rootFeed(), "reader-1")

	// Assert: each daemon row stands where it happened among the history.
	got := strings.Join(rowIDs(pageRows(t, page)), ",")
	want := h.promptRowID("turn-0") + ",row|merge," + h.promptRowID("turn-1") + ",row|cold-gate"
	if got != want {
		t.Fatalf("page rows = %v, want %v", got, want)
	}
}

// ---- pinned rows (FeedRowOrder.pinned) ----

// rootSynthRow is a daemon-made row on the root feed named ID.
func rootSynthRow(id string) *frontendv1.FeedRow {
	return &frontendv1.FeedRow{
		Id:  testEncode(feedid.Ref{WS: testWorkspace, Feed: rootFeed(), Row: feedid.RowKey{Kind: feedid.KindSynth, ID: id}}),
		Row: &frontendv1.FeedRow_MergeTab{MergeTab: &frontendv1.FeedMergeTab{}},
	}
}

func TestAPinnedRowStandsBelowARowPlacedAfterIt(t *testing.T) {
	// Arrange
	r, _ := daemonOver(t, newFakeDurableRows())
	head, later := mergeHeadRow("queued"), rootSynthRow("later")
	r.UpsertDurablePinned(testWorkspace, rootFeed(), head)

	// Act
	r.UpsertSynthesized(testWorkspace, rootFeed(), later)

	// Assert
	rows := feedRows(r, rootFeed())
	want := []string{later.GetId().GetValue(), head.GetId().GetValue()}
	if strings.Join(rowIDs(rows), ",") != strings.Join(want, ",") {
		t.Fatalf("rows = %v, want the later row above the pinned head %v", rowIDs(rows), want)
	}
	if rows[1].GetOrder().GetPinned() == nil {
		t.Fatalf("the head's order = %+v, want it stated pinned", rows[1].GetOrder())
	}
}

func TestAPinnedRowRepublishedPinnedKeepsItsPinKey(t *testing.T) {
	// Arrange
	r, _ := daemonOver(t, newFakeDurableRows())
	r.UpsertDurablePinned(testWorkspace, rootFeed(), mergeHeadRow("queued"))
	first := feedRows(r, rootFeed())[0].GetOrder().GetKey()

	// Act
	r.UpsertDurablePinned(testWorkspace, rootFeed(), mergeHeadRow("testing"))

	// Assert
	order := feedRows(r, rootFeed())[0].GetOrder()
	if order.GetKey() != first || order.GetPinned() == nil {
		t.Fatalf("order = %+v, want the pin key %q still pinned", order, first)
	}
}

func TestSettlingAPinnedRowPlacesItAfterTheNewestPlacedRow(t *testing.T) {
	// Arrange
	r, log := daemonOver(t, newFakeDurableRows())
	head, before := mergeHeadRow("queued"), rootSynthRow("before")
	r.UpsertDurablePinned(testWorkspace, rootFeed(), head)
	r.UpsertSynthesized(testWorkspace, rootFeed(), before)

	// Act
	r.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))

	// Assert
	rows := feedRows(r, rootFeed())
	if rowIDs(rows)[1] != head.GetId().GetValue() {
		t.Fatalf("rows = %v, want the settled head after %q", rowIDs(rows), before.GetId().GetValue())
	}
	settled := rows[1].GetOrder()
	if settled.GetPinned() != nil || feedorder.IsPin(settled.GetKey()) || settled.GetKey() <= rows[0].GetOrder().GetKey() {
		t.Fatalf("settled order = %+v, want an unpinned key after %q", settled, rows[0].GetOrder().GetKey())
	}
	if !hasRecordIn(log, "info", "daemon.feed.row_settled") {
		t.Fatalf("records = %+v, want the settle recorded at info", log.Records())
	}
}

func TestSettlingAPinnedRowRestatedWithItsPinKeyIsNoOrderChange(t *testing.T) {
	// Arrange
	r, log := daemonOver(t, newFakeDurableRows())
	r.UpsertDurablePinned(testWorkspace, rootFeed(), mergeHeadRow("queued"))
	restated := cloneRow(t, feedRows(r, rootFeed())[0])
	pinKey := restated.GetOrder().GetKey()
	restated.GetActivity().GetMerge().GetHead().GetBranchLine().GetSource().Text = "abandoned"

	// Act
	r.UpsertDurable(testWorkspace, rootFeed(), restated)

	// Assert
	if hasRecordIn(log, "error", "daemon.feed.order_changed") {
		t.Fatalf("records = %+v, want no order change for a row restated with its pin key %q", log.Records(), pinKey)
	}
	if !hasRecordIn(log, "info", "daemon.feed.row_settled") {
		t.Fatalf("records = %+v, want the settle recorded at info", log.Records())
	}
	if order := feedRows(r, rootFeed())[0].GetOrder(); order.GetPinned() != nil || feedorder.IsPin(order.GetKey()) {
		t.Fatalf("order = %+v, want the row settled on an unpinned key", order)
	}
}

func TestSettlingAPinnedRowRestatedWithAnotherKeyIsAnOrderChange(t *testing.T) {
	// Arrange
	r, log := daemonOver(t, newFakeDurableRows())
	r.UpsertDurablePinned(testWorkspace, rootFeed(), mergeHeadRow("queued"))
	restated := cloneRow(t, feedRows(r, rootFeed())[0])
	restated.Order = &frontendv1.FeedRowOrder{Key: "2-not-its-key"}
	restated.GetActivity().GetMerge().GetHead().GetBranchLine().GetSource().Text = "abandoned"

	// Act
	r.UpsertDurable(testWorkspace, rootFeed(), restated)

	// Assert
	if !hasRecordIn(log, "error", "daemon.feed.order_changed") {
		t.Fatalf("records = %+v, want the foreign key recorded at ERROR", log.Records())
	}
	if order := feedRows(r, rootFeed())[0].GetOrder(); order.GetPinned() != nil || feedorder.IsPin(order.GetKey()) || order.GetKey() == "2-not-its-key" {
		t.Fatalf("order = %+v, want the row settled on its own unpinned key", order)
	}
}

func TestARowPlacedAfterASettledRowLandsBelowIt(t *testing.T) {
	// Arrange
	r, _ := daemonOver(t, newFakeDurableRows())
	head, after := mergeHeadRow("queued"), rootSynthRow("after")
	r.UpsertDurablePinned(testWorkspace, rootFeed(), head)
	r.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))

	// Act
	r.UpsertSynthesized(testWorkspace, rootFeed(), after)

	// Assert
	want := []string{head.GetId().GetValue(), after.GetId().GetValue()}
	if got := rowIDs(feedRows(r, rootFeed())); strings.Join(got, ",") != strings.Join(want, ",") {
		t.Fatalf("rows = %v, want the settled head above the later row %v", got, want)
	}
}

func TestPinningAPlacedRowIsRefusedAndItKeepsItsPlace(t *testing.T) {
	// Arrange
	r, log := daemonOver(t, newFakeDurableRows())
	r.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))
	placed := feedRows(r, rootFeed())[0].GetOrder().GetKey()

	// Act
	r.UpsertDurablePinned(testWorkspace, rootFeed(), mergeHeadRow("queued"))

	// Assert
	order := feedRows(r, rootFeed())[0].GetOrder()
	if order.GetKey() != placed || order.GetPinned() != nil {
		t.Fatalf("order = %+v, want the placed key %q unpinned", order, placed)
	}
	if !hasRecordIn(log, "error", "daemon.feed.pin_refused") {
		t.Fatalf("records = %+v, want the refusal recorded at error", log.Records())
	}
}

func TestARestatedPinnedRowStaysPinned(t *testing.T) {
	// Arrange
	r, _ := daemonOver(t, newFakeDurableRows())
	head := mergeHeadRow("queued")
	r.UpsertDurablePinned(testWorkspace, rootFeed(), head)
	pinned := feedRows(r, rootFeed())[0].GetOrder().GetKey()

	// Act: the reader folds the bubble, which restates its head.
	r.SetMergeFold(testWorkspace, head.GetId(), true)

	// Assert
	order := feedRows(r, rootFeed())[0].GetOrder()
	if order.GetKey() != pinned || order.GetPinned() == nil {
		t.Fatalf("order = %+v, want the pin key %q still pinned", order, pinned)
	}
}

func TestTwoPinnedRowsStandInTheOrderTheyWerePinned(t *testing.T) {
	// Arrange
	r, _ := daemonOver(t, newFakeDurableRows())
	first, second := rootSynthRow("pinned-first"), rootSynthRow("pinned-second")

	// Act
	r.UpsertDurablePinned(testWorkspace, rootFeed(), first)
	r.UpsertDurablePinned(testWorkspace, rootFeed(), second)

	// Assert
	want := []string{first.GetId().GetValue(), second.GetId().GetValue()}
	if got := rowIDs(feedRows(r, rootFeed())); strings.Join(got, ",") != strings.Join(want, ",") {
		t.Fatalf("rows = %v, want %v", got, want)
	}
}

func TestARepublicationWithNoTailOpenIsRecordedWithItsSequenceAndWhatChanged(t *testing.T) {
	// Arrange: a row is placed while no reader follows the feed.
	h := newHarness(t)
	h.sendAt(settledResponse("unit-1", "early words"), 200)

	// Act: it changes before any tail opens.
	h.sendAt(settledResponse("unit-1", "early words and more"), 200)

	// Assert
	for _, record := range h.log.Records() {
		if record.Level != "debug" || record.Operation != "daemon.feed.row_republished" {
			continue
		}
		changed, _ := record.Context["changed"].([]string)
		if record.Context["seq"] == nil || len(changed) == 0 {
			t.Fatalf("republication record = %v, want its sequence and the changed fields", record.Context)
		}
		return
	}
	t.Fatal("a republication with no tail open left no record")
}

// TestOrderKeysAreSpelledByFeedorder pins that the resolver mints its entry
// bases and followers through feedorder, the one spelling the store's layout
// steps share, so a key a repair writes is the key this resolver would mint.
func TestOrderKeysAreSpelledByFeedorder(t *testing.T) {
	// Arrange
	at := time.UnixMilli(0x1a2b3c)
	r, _ := daemonOverWith(t, newFakeDurableRows(), func(d *Deps) { d.Now = func() time.Time { return at } })
	_ = feedRows(r, rootFeed())
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.state(testWorkspace)
	f := r.feed(s, rootFeed())

	// Act
	base := entryBase(orderClass(planeLive), &conversationv1.ConversationPlace{AtMs: 7, Ordinal: 2})
	inherited := entryBase(orderClass(planeInherited), &conversationv1.ConversationPlace{AtMs: 7})
	follower, _ := r.mintOrder(s, f, "row-1", false)

	// Assert
	if want := feedorder.EntryBase(feedorder.ClassOwn, 7, 2); base != want {
		t.Fatalf("entryBase = %q, want %q", base, want)
	}
	if want := feedorder.EntryBase(feedorder.ClassInherited, 7, 0); inherited != want {
		t.Fatalf("inherited entryBase = %q, want %q", inherited, want)
	}
	if want := feedorder.Follower(feedorder.EntryBase(feedorder.ClassOwn, at.UnixMilli(), 0), 1); follower != want {
		t.Fatalf("mintOrder = %q, want %q", follower, want)
	}
}

// ---- a row only this daemon draws at its key is keyed at its own moment ----

// handover is a predecessor daemon that replayed turn-1's prompt (at 100, the
// turn still open) and then mirrored turn-2's prompt live at 500, and its
// successor, which replays both prompts and ends turn-1 from the orphaned
// close a boot recorded for it: the 2026-12-14 container-sidebar-overhaul
// handover, where both daemons minted turn-1's prompt's first follower.
func handover(t *testing.T) (predecessor, successor *harness) {
	t.Helper()
	predecessor = newHarness(t)
	predecessor.replay(placedPage(&conversationv1.HistoryFloor{},
		pagedEntry{atMs: 100, entry: promptEntry("turn-1", "the first prompt")},
	))
	predecessor.nowMs = 500
	predecessor.mirror("turn-2", "the second prompt")

	successor = newHarness(t)
	successor.closes = map[ids.TurnID]wsm.RecordedClose{"turn-1": {How: wsm.CloseOrphaned, At: closedAt}}
	successor.replay(placedPage(&conversationv1.HistoryFloor{},
		pagedEntry{atMs: 600, entry: promptEntry("turn-2", "the second prompt")},
		pagedEntry{atMs: 100, entry: promptEntry("turn-1", "the first prompt")},
	))
	return predecessor, successor
}

func TestADaemonAfterAHandoverMintsNoKeyItsPredecessorMinted(t *testing.T) {
	// Arrange, Act
	predecessor, successor := handover(t)
	ending := successor.orderOf(rootFeed(), successor.turnEndedRowID("turn-1"))
	mirrored := predecessor.orderOf(rootFeed(), predecessor.promptRowID("turn-2"))

	t.Run("the orphaned ending takes no key the predecessor gave another row", func(t *testing.T) {
		// Assert
		for _, row := range predecessor.rows(rootFeed()) {
			if row.GetOrder().GetKey() == ending && row.GetId().GetValue() != successor.turnEndedRowID("turn-1") {
				t.Fatalf("the successor's ending holds %q, which the predecessor gave row %s", ending, row.GetId().GetValue())
			}
		}
	})
	t.Run("the orphaned ending sorts after its turn's prompt", func(t *testing.T) {
		// Assert
		if prompt := successor.orderOf(rootFeed(), successor.promptRowID("turn-1")); ending == "" || !(prompt < ending) {
			t.Fatalf("ending key %q, want it after its prompt's %q", ending, prompt)
		}
	})
	t.Run("the orphaned ending sorts before the next prompt as either daemon keyed it", func(t *testing.T) {
		// Assert
		if next := successor.orderOf(rootFeed(), successor.promptRowID("turn-2")); !(ending < next && ending < mirrored) {
			t.Fatalf("ending key %q, want it before the next prompt's %q and its mirror's %q", ending, next, mirrored)
		}
	})
}

func TestAMirroredPromptIsKeyedAtTheMomentItIsMade(t *testing.T) {
	// Arrange, Act
	predecessor, _ := handover(t)
	prompt := predecessor.orderOf(rootFeed(), predecessor.promptRowID("turn-1"))

	t.Run("the key is the moment's first follower", func(t *testing.T) {
		// Assert
		want := feedorder.Follower(feedorder.EntryBase(feedorder.ClassOwn, 500, 0), 1)
		if got := predecessor.orderOf(rootFeed(), predecessor.promptRowID("turn-2")); got != want {
			t.Fatalf("mirror key %q, want %q", got, want)
		}
	})
	t.Run("the base it declined is recorded at info", func(t *testing.T) {
		// Assert
		records := predecessor.recordsAt("info", "daemon.feed.row_keyed_at_moment")
		if len(records) != 1 || records[0].Context["base"] != prompt ||
			records[0].Context["row"] != predecessor.promptRowID("turn-2") || records[0].Context["feed"] == "" {
			t.Fatalf("records = %+v, want one naming the feed, the mirror and the base %q", records, prompt)
		}
	})
	t.Run("the placement says how it was keyed", func(t *testing.T) {
		// Assert
		if !predecessor.hasRecordWith("info", "daemon.feed.row_placed", "how", "own_moment") {
			t.Fatal("the mirror's placement does not say it was keyed at its own moment")
		}
	})
}

func TestARowOnlyThisDaemonDrawsFollowsItsOwnMoment(t *testing.T) {
	// Arrange
	predecessor, _ := handover(t)
	predecessor.nowMs = 700

	// Act
	predecessor.mirror("turn-3", "the third prompt")

	// Assert
	want := feedorder.Follower(feedorder.EntryBase(feedorder.ClassOwn, 500, 0), 2)
	if got := predecessor.orderOf(rootFeed(), predecessor.promptRowID("turn-3")); got != want {
		t.Fatalf("second mirror key %q, want %q", got, want)
	}
}

func TestARowOnlyThisDaemonDrawsStillSortsAfterARowStampedPastTheClock(t *testing.T) {
	// Arrange: the clock stands behind the place of the row the mirror would
	// follow.
	h := newHarness(t)
	h.replay(placedPage(&conversationv1.HistoryFloor{},
		pagedEntry{atMs: 900, entry: promptEntry("turn-1", "the first prompt")},
	))
	h.nowMs = 500

	// Act
	h.mirror("turn-2", "the second prompt")

	// Assert
	got, prompt := h.orderOf(rootFeed(), h.promptRowID("turn-2")), h.orderOf(rootFeed(), h.promptRowID("turn-1"))
	if want := feedorder.Follower(feedorder.EntryBase(feedorder.ClassOwn, 901, 0), 1); got != want || !(prompt < got) {
		t.Fatalf("mirror key %q, want %q, after the prompt's %q", got, want, prompt)
	}
}

func TestAnUnreadablePredecessorIsAnErrorAndTheRowIsKeyedAtItsMoment(t *testing.T) {
	// Arrange
	at := time.UnixMilli(0x1a2b3c)
	r, log := daemonOverWith(t, newFakeDurableRows(), func(d *Deps) { d.Now = func() time.Time { return at } })
	_ = feedRows(r, rootFeed())
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.state(testWorkspace)
	f := r.feed(s, rootFeed())

	// Act
	base := r.ownMoment(s, f, "row-1", feedorder.ClassOwn, "2zzzzzzzzzzzzzzzz0000000000000000")

	// Assert
	if want := feedorder.EntryBase(feedorder.ClassOwn, at.UnixMilli(), 0); base != want {
		t.Fatalf("ownMoment = %q, want %q", base, want)
	}
	if !hasRecordIn(log, "error", "daemon.feed.predecessor_unreadable") {
		t.Fatalf("records = %+v, want the unreadable predecessor at error", log.Records())
	}
}

func TestADurableRowDrawnLiveFollowsTheRowBeforeIt(t *testing.T) {
	// Arrange: a durable row's key is restored and reserved by a new daemon,
	// so it follows the row before it as it always has.
	h := newHarness(t)
	h.deliverPromptAt("turn-1", "the prompt", 100)
	head := mergeHeadRow("landed")

	// Act
	h.resolver.UpsertDurable(testWorkspace, rootFeed(), head)

	// Assert
	rows := h.rows(rootFeed())
	if len(rows) != 2 || rows[1].GetId().GetValue() != head.GetId().GetValue() {
		t.Fatalf("rows = %v, want the durable row after the prompt", rowIDs(rows))
	}
	if want := feedorder.Follower(rows[0].GetOrder().GetKey(), 1); rows[1].GetOrder().GetKey() != want {
		t.Fatalf("durable key %q, want %q", rows[1].GetOrder().GetKey(), want)
	}
}
