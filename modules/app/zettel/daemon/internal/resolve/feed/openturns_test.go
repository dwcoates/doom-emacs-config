package feed

import (
	"errors"
	"testing"

	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// A TURN AN EARLIER DAEMON OPENED IS DRAWN FROM ITS RECORD (openturns.go): its
// rows first arrive live, after every replay, and no SenderTurn or
// AddressTurn of this process ever named it.

// drawAgentSentLive draws TURN's agent-sent prompt as the live watch serves
// it, with no sender handed over first: the daemon that recorded the turn is
// gone.
func (h *harness) drawAgentSentLive(turn string) {
	h.t.Helper()
	prompt := agentSentEntry(turn, "please review the parser").GetUserPrompt()
	h.resolver.OnPrompt(testWorkspace, mainAgent(), prompt, nil)
}

// newOpenTurnsHarness is newDurableHarness for a daemon that finds STORES'
// open turns at its start, its registry naming the sender "parser-fix".
func newOpenTurnsHarness(t *testing.T, stores durableStores) *harness {
	t.Helper()
	stores.names = map[ids.WorkspaceID]string{senderWorkspace: "parser-fix"}
	return newDurableHarness(t, stores)
}

func TestAnOpenTurnsAgentSentPromptDrawnLiveIsHeadedByItsRecordedSender(t *testing.T) {
	// Arrange
	sender := senderWorkspace
	h := newOpenTurnsHarness(t, durableStores{openTurns: []wsm.Turn{{ID: "t1", Workspace: testWorkspace, SentBy: &sender}}})

	// Act
	h.drawAgentSentLive("t1")

	// Assert
	if got := addressLine(h.only(rootFeed()).GetAgentPrompt().GetAddress()); got != "← workspace parser-fix" {
		t.Fatalf("address = %q, want the recorded sender", got)
	}
	if h.hasRecordWith("error", "daemon.feed.turn_sender_missing", "turn", "t1") {
		t.Fatalf("records = %+v, want no missing sender", h.records())
	}
}

func TestAnOpenTurnsRowsDrawnLiveLandAtItsRecordedAddress(t *testing.T) {
	// Arrange
	lease := ids.LeaseID("lease-7")
	h := newOpenTurnsHarness(t, durableStores{openTurns: []wsm.Turn{{ID: "repair-1", Workspace: testWorkspace, Address: recordedTabAddress(lease)}}})

	// Act
	h.deliverPrompt("repair-1", "resolve the conflict")

	// Assert
	if rows := h.rows(feedid.Feed{Merge: &lease}); len(rows) != 1 {
		t.Fatalf("tab rows = %v, want the turn's prompt at its recorded address", rowIDs(rows))
	}
	if rows := h.rows(rootFeed()); len(rows) != 0 {
		t.Fatalf("root rows = %v, want none", rowIDs(rows))
	}
}

func TestRestoredOpenTurnsAreSaidAtInfo(t *testing.T) {
	// Arrange
	sender := senderWorkspace
	h := newOpenTurnsHarness(t, durableStores{openTurns: []wsm.Turn{{ID: "t1", Workspace: testWorkspace, SentBy: &sender}, {ID: "t2", Workspace: testWorkspace}}})

	// Act
	h.drawAgentSentLive("t1")

	// Assert
	if !h.hasRecordWith("info", "daemon.feed.open_turns_restored", "turns", 2) {
		t.Fatalf("records = %+v, want the restore at INFO", h.records())
	}
}

func TestUnreadableOpenTurnsAreAnErrorAndTheirPromptIsHeadedUnnamed(t *testing.T) {
	// Arrange
	sender := senderWorkspace
	h := newOpenTurnsHarness(t, durableStores{
		openTurns:    []wsm.Turn{{ID: "t1", Workspace: testWorkspace, SentBy: &sender}},
		openTurnsErr: errors.New("database is locked"),
	})

	// Act
	h.drawAgentSentLive("t1")

	// Assert
	if !h.hasRecordWith("error", "daemon.feed.open_turns_unreadable", "cause", "database is locked") {
		t.Fatalf("records = %+v, want the failed read at ERROR", h.records())
	}
	if got := addressLine(h.only(rootFeed()).GetAgentPrompt().GetAddress()); got != "← unnamed workspace "+unnamedWorkspaceSender {
		t.Fatalf("address = %q, want the unnamed stand-in", got)
	}
}
