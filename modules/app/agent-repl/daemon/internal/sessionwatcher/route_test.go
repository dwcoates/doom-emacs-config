package sessionwatcher

import (
	"context"
	"encoding/json"
	"os"
	"slices"
	"testing"

	"connectrpc.com/connect"

	conversationv1 "agentrepl/proto/conversation/v1"
	shimv1 "agentrepl/proto/shim/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/ratelimittest"
	"agent-repld/internal/shimclient"
	"agent-repld/internal/wsm"
)

// TestRouteActivityGoesToTheFourSinksThatDrawFromIt covers the ordinary
// activity: the feed draws the row, the footer advances its status tree, the
// roster takes the same fact (the vendor answering a retried call ends its
// `api_retrying` as it ends the footer's), and the topbar accumulates the
// session's token spend from the usage the frame carries.
func TestRouteActivityGoesToTheFourSinksThatDrawFromIt(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(readActivity("act-1")))))

	// Assert.
	assertNames(t, got, []string{"feed.OnActivity", "footer.OnActivity", "sidebar.OnActivity", "topbar.OnActivity"})
}

// TestRouteUnmodeledActivityAlsoWarnsTheTopbar covers the extra thing an
// unmodeled activity earns beyond the ordinary routing: a warning the topbar
// shows.
func TestRouteUnmodeledActivityAlsoWarnsTheTopbar(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(unmodeledActivity("act-1", "StructuredOutput")))))

	// Assert.
	assertNames(t, got, []string{"feed.OnActivity", "footer.OnActivity", "sidebar.OnActivity", "topbar.OnActivity"})
	if !h.hasRecord("warn", "daemon.sessionwatcher.unmodeled_activity") {
		t.Fatal("an unmodeled activity was not warned about")
	}
}

// TestRouteMcpToolCallRoutesAsAnOrdinaryActivity covers an MCP server's tool:
// an ordinary tool call, routed like any other.
func TestRouteMcpToolCallRoutesAsAnOrdinaryActivity(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(mcpActivity("act-1", "mcp__claude-in-chrome__navigate")))))

	// Assert.
	assertNames(t, got, []string{"feed.OnActivity", "footer.OnActivity", "sidebar.OnActivity", "topbar.OnActivity"})
}

// TestRouteMcpToolCallIsNeverWarnedAboutAsUnmodeled covers the WARN that used
// to fire for every MCP call: it no longer does.
func TestRouteMcpToolCallIsNeverWarnedAboutAsUnmodeled(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(mcpActivity("act-1", "mcp__claude-in-chrome__navigate")))))

	// Assert.
	if h.hasRecord("warn", "daemon.sessionwatcher.unmodeled_activity") {
		t.Fatal("an MCP tool call was warned about as unmodeled")
	}
}

// TestRouteSubagentHandbackIsNeverWarnedAboutAsUnmodeled covers the WARN that
// used to fire once per finished subagent: the hand-back is modeled now.
func TestRouteSubagentHandbackIsNeverWarnedAboutAsUnmodeled(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(handbackActivity("act-1")))))

	// Assert.
	if h.hasRecord("warn", "daemon.sessionwatcher.unmodeled_activity") {
		t.Fatal("a subagent hand-back was warned about as unmodeled")
	}
}

// TestRouteSubagentHandbackRoutesAsAnOrdinaryActivity covers the hand-back
// reaching every activity sink.
func TestRouteSubagentHandbackRoutesAsAnOrdinaryActivity(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(handbackActivity("act-1")))))

	// Assert.
	assertNames(t, got, []string{"feed.OnActivity", "footer.OnActivity", "sidebar.OnActivity", "topbar.OnActivity"})
}

// TestRouteContextInjectedActivity covers a FILE-PLANE-ONLY fact: injected
// context reaches the daemon only through an agent watch's replay or follow,
// never on the session stream, and it must route as any other activity does
// when it arrives there.
func TestRouteContextInjectedActivity(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(contextInjectedActivity("act-1")))))

	// Assert.
	assertNames(t, got, []string{"feed.OnActivity", "footer.OnActivity", "sidebar.OnActivity", "topbar.OnActivity"})
}

// TestRouteQuestion covers a blocked question: the feed draws it, the footer
// moves to waiting, and the host is notified so the roster's attention marker
// rises. The sidebar has no question method and must not be reached.
func TestRouteQuestion(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", questionUpdate("q-1", "Pick a branch", "Which branch should I cut from?"))))

	// Assert.
	assertNames(t, got, []string{"feed.OnQuestion", "footer.OnQuestion", "lifecycle.OnNotification", "asks.NeedsInput"})
	note := requireEvent(t, got, "lifecycle.OnNotification").note
	if note.Kind != NotificationQuestionAsked {
		t.Fatalf("notification kind = %q, want %q", note.Kind, NotificationQuestionAsked)
	}
	if note.Header != "Pick a branch" {
		t.Fatalf("notification header = %q, want the first question's chip label", note.Header)
	}
	if note.Text != "Pick a branch" {
		t.Fatalf("notification text = %q, want the banner to carry the chip label", note.Text)
	}
}

// TestRouteQuestionFallsBackToTheQuestionText covers a batch whose first
// question carries no chip label: the notification still has to say something,
// and the question's own text is the only other thing that describes it.
func TestRouteQuestionFallsBackToTheQuestionText(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", questionUpdate("q-1", "", "Which branch should I cut from?"))))

	// Assert.
	note := requireEvent(t, got, "lifecycle.OnNotification").note
	if note.Text != "Which branch should I cut from?" {
		t.Fatalf("notification text = %q, want the question's own text", note.Text)
	}
}

// TestRoutePermission covers a blocked permission: it reaches the feed, the
// footer and the roster row, and raises the host notification that names the
// gated tool.
func TestRoutePermission(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", permissionUpdate("p-1", "act-1", "Claude wants to read foo.txt", "Read file"))))

	// Assert.
	assertNames(t, got, []string{"feed.OnPermission", "footer.OnPermission", "lifecycle.OnNotification", "asks.NeedsInput", "sidebar.OnPermission"})
	note := requireEvent(t, got, "lifecycle.OnNotification").note
	if note.Kind != NotificationPermissionRequested {
		t.Fatalf("notification kind = %q, want %q", note.Kind, NotificationPermissionRequested)
	}
}

// TestRoutePermissionReachesTheMergeQueue covers the merge queue's reading of
// the asks: a permission edge reaches its sink beside the views'.
func TestRoutePermissionReachesTheMergeQueue(t *testing.T) {
	// Arrange.
	h := newHarnessWithMerge(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", permissionUpdate("p-1", "act-1", "Claude wants to read foo.txt", "Read file"))))

	// Assert.
	requireEvent(t, got, "merge.OnPermission")
}

// TestRouteQuestionReachesTheMergeQueue covers the question edge's half.
func TestRouteQuestionReachesTheMergeQueue(t *testing.T) {
	// Arrange.
	h := newHarnessWithMerge(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", questionUpdate("q-1", "Pick a branch", "Which branch?"))))

	// Assert.
	requireEvent(t, got, "merge.OnQuestion")
}

// TestAnsweredPermissionRetiresTheAttentionMarker covers the user's own
// answer: the ask that raised the marker is settled, so the notification is
// SEEN and the marker is cleared without waiting for a workspace switch.
func TestAnsweredPermissionRetiresTheAttentionMarker(t *testing.T) {
	// Arrange: the ask is open, so the marker stands.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.route(h.main, entryFrame(frameUpdate("main-1", permissionUpdate("p-1", "act-1", "Claude wants to read foo.txt", "Read file"))))

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", permissionSettledUpdate("p-1", allowedOnce()))))

	// Assert.
	if _, ok := find(got, "lifecycle.OnAsksSettled"); !ok {
		t.Fatalf("the answered ask did not clear the attention marker: %v", names(got))
	}
}

// TestPolicyDeniedPermissionRetiresTheAttentionMarker covers a gate DECIDED
// without the user: a deny rule settles the open ask, and an ask nobody can
// answer any more is no longer something unseen.
func TestPolicyDeniedPermissionRetiresTheAttentionMarker(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.route(h.main, entryFrame(frameUpdate("main-1", permissionUpdate("p-1", "act-1", "Claude wants to read foo.txt", "Read file"))))

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", permissionSettledUpdate("p-1", deniedByPolicy()))))

	// Assert.
	if _, ok := find(got, "lifecycle.OnAsksSettled"); !ok {
		t.Fatalf("the policy-decided ask did not clear the attention marker: %v", names(got))
	}
}

// TestAnOpenAskKeepsTheAttentionMarker covers two asks with one answered: the
// marker names UNSEEN notifications, and the second ask is still one.
func TestAnOpenAskKeepsTheAttentionMarker(t *testing.T) {
	// Arrange: two asks open.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.route(h.main, entryFrame(frameUpdate("main-1", permissionUpdate("p-1", "act-1", "Claude wants to read foo.txt", "Read file"))))
	h.route(h.main, entryFrame(frameUpdate("main-1", permissionUpdate("p-2", "act-2", "Claude wants to read bar.txt", "Read file"))))

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", permissionSettledUpdate("p-1", allowedOnce()))))

	// Assert.
	if _, ok := find(got, "lifecycle.OnAsksSettled"); ok {
		t.Fatalf("the marker was cleared with an ask still open: %v", names(got))
	}
}

// TestASettleForAnAskThatNeverOpenedClearsNothing covers the policy denial
// that never had an open ask: it raised no marker, so its settle must not
// retire one another ask raised.
func TestASettleForAnAskThatNeverOpenedClearsNothing(t *testing.T) {
	// Arrange: one ask open, and a second call denied without ever asking.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.route(h.main, entryFrame(frameUpdate("main-1", permissionUpdate("p-1", "act-1", "Claude wants to read foo.txt", "Read file"))))

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", permissionSettledUpdate("p-2", deniedByPolicy()))))

	// Assert.
	if _, ok := find(got, "lifecycle.OnAsksSettled"); ok {
		t.Fatalf("a settle for an ask that never opened cleared the marker: %v", names(got))
	}
}

// TestAnsweredQuestionRetiresTheAttentionMarker covers the question ask, which
// gets a permission ask's attention treatment and must lose it the same way.
func TestAnsweredQuestionRetiresTheAttentionMarker(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.route(h.main, entryFrame(frameUpdate("main-1", questionUpdate("q-1", "Pick a branch", "Which branch should I cut from?"))))

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", questionSettledUpdate("q-1"))))

	// Assert.
	if _, ok := find(got, "lifecycle.OnAsksSettled"); !ok {
		t.Fatalf("the answered question did not clear the attention marker: %v", names(got))
	}
}

// TestPermissionToolNameComesFromTheGatedCall covers the tool name's best
// source: the permission names an ACTIVITY it gates, and that unit's own
// recorded tool is the real name — the vendor's display name is a phrase.
func TestPermissionToolNameComesFromTheGatedCall(t *testing.T) {
	// Arrange: the gated call streams first, so its tool name is known.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(readActivity("act-1")))))

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", permissionUpdate("p-1", "act-1", "Claude wants to read foo.txt", "Read file"))))

	// Assert.
	note := requireEvent(t, got, "lifecycle.OnNotification").note
	if note.ToolName != "Read" {
		t.Fatalf("tool name = %q, want the gated call's own tool", note.ToolName)
	}
}

// TestPermissionToolNameFallsBackToTheDisplayName covers a gate on a call this
// watcher never saw: the vendor's short phrase is the last resort, and naming
// nothing would leave the notification unable to say what is being asked.
func TestPermissionToolNameFallsBackToTheDisplayName(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", permissionUpdate("p-1", "never-seen", "Claude wants to read foo.txt", "Read file"))))

	// Assert.
	note := requireEvent(t, got, "lifecycle.OnNotification").note
	if note.ToolName != "Read file" {
		t.Fatalf("tool name = %q, want the vendor's display name", note.ToolName)
	}
}

// TestRouteContextCut covers the cut: the feed draws the separation divider,
// the footer needs the same record because it is the END signal for the
// compacting state SessionUpdate.compacting opened, and the topbar needs it to
// drop the context figure the cut just invalidated.
func TestRouteContextCut(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.routeNow(func(w *watcher) {
		w.routeUpdateLocked(agentID("main-1"), &conversationv1.AgentUpdate{
			Update: &conversationv1.AgentUpdate_ContextCut{ContextCut: &conversationv1.ContextCut{}},
		}, &conversationv1.HistoryPointer{Value: "entry-1"}, nil, nil)
	})

	// Assert.
	assertNames(t, got, []string{"feed.OnContextCut", "footer.OnContextCut", "topbar.OnContextCut"})
}

// TestRouteApiError covers mid-turn evidence: it is a page line, and the
// footer's and the roster's retry block, and never a terminal — the turn goes
// on.
func TestRouteApiError(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", apiErrorUpdate("529 overloaded"))))

	// Assert.
	assertNames(t, got, []string{"feed.OnApiError", "footer.OnApiError", "sidebar.OnApiError"})
	if h.w.TurnInFlight() == nil {
		t.Fatal("a mid-turn api error ended the turn; it is evidence, never a terminal")
	}
}

// TestRouteResponseRevision covers the response_revision page line: it is the
// feed's alone, which redraws the revised response's bubble, and it ends no
// turn.
func TestRouteResponseRevision(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.quiet()
	revision := &conversationv1.AgentUpdate{Update: &conversationv1.AgentUpdate_ResponseRevision{
		ResponseRevision: &conversationv1.AgentResponseRevision{
			Response: &conversationv1.AgentActivityId{Value: "msg_1:0"},
			Prose:    &conversationv1.AgentResponseProse{Markdown: "revised"},
		},
	}}

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", revision)))

	// Assert.
	assertNames(t, got, []string{"feed.OnResponseRevision"})
	if h.w.TurnInFlight() == nil {
		t.Fatal("a response revision ended the turn; it is a page line, never a terminal")
	}
}

// TestRouteApiErrorIsRecordedOnceByTheWatcher covers the failure's ONE owner:
// the watcher states it at INFO, with the agent and the vendor's message, as
// it routes it. INFO because the vendor retries its own failed request and no
// one in agent-repl can act on it; the sinks it routes to draw it for the user.
func TestRouteApiErrorIsRecordedOnceByTheWatcher(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.quiet()

	// Act.
	h.route(h.main, entryFrame(frameUpdate("main-1", apiErrorUpdate("529 overloaded"))))

	// Assert.
	var recorded []dlog.Record
	for _, r := range h.log.Records() {
		if r.Operation == "daemon.sessionwatcher.api_error" {
			recorded = append(recorded, r)
		}
	}
	if len(recorded) != 1 || recorded[0].Level != "info" || recorded[0].Context["agent_id"] != "main-1" || recorded[0].Context["message"] != "529 overloaded" {
		t.Fatalf("api_error records = %+v, want exactly one at INFO naming main-1 and the vendor's message", recorded)
	}
}

// TestRouteHistoryPage covers a watch's opening frame: the page goes to the
// feed AND the footer whole, and its entries are NOT replayed as live frames.
// The footer is on the list because a resumed conversation's prior turns reach
// this daemon only as the page.
func TestRouteHistoryPage(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, pageFrame(promptEntry("ptr-9", "turn-old", "main-1")))

	// Assert.
	assertNames(t, got, []string{"feed.OnHistoryPage", "footer.OnHistoryPage"})
	if h.w.TurnInFlight() != nil {
		t.Fatal("a page's prompt opened a turn; a page is newest-first and its turns are already over")
	}
}

// TestRouteLivePromptOpensNoTurn covers the main watch's live prompt: it is
// drawn and it names the main agent, but it opens no turn. The turn in flight
// is the queue's to state (or the session facts'), because a prompt row can be
// served again: after a store restart the shim re-served a finished turn's
// prompt row and stood that turn back up in flight in the watcher alone, so the
// queue held every later prompt behind a turn every other observer had closed.
func TestRouteLivePromptOpensNoTurn(t *testing.T) {
	tests := []struct {
		name string
		// before is what the watcher knew of the prompt's turn beforehand.
		before func(h *harness)
	}{
		{
			name:   "a prompt row for a turn the queue never stated",
			before: func(*harness) {},
		},
		{
			name: "a re-served prompt row for a turn that already ended",
			before: func(h *harness) {
				h.w.OnTurnOpening("ws-1", "turn-7")
				h.route(h.main, entryFrameAt(frameSuccess("main-1", completed()), "ptr-turn-7-terminal"))
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.w.SetMainAgent(agentID("main-1"))
			h.quiet()
			tt.before(h)

			// Act.
			got := h.route(h.main, entryPrompt("turn-7", "main-1"))

			// Assert.
			assertNames(t, got, []string{"feed.OnPrompt"})
			if turn := h.w.TurnInFlight(); turn != nil {
				t.Fatalf("turn in flight = %v, want none: a prompt row opens no turn", *turn)
			}
		})
	}
}

// TestRouteLivePromptNamesTheMainAgent covers what a live prompt on the main
// watch still does: it names the main agent, which an adopted session has no
// other source for until its next StartTurn.
func TestRouteLivePromptNamesTheMainAgent(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.route(h.main, entryPrompt("turn-7", "main-1"))

	// Assert.
	h.w.mu.Lock()
	named := h.w.mainAgent.GetValue()
	h.w.mu.Unlock()
	if named != "main-1" {
		t.Fatalf("main agent = %q, want main-1", named)
	}
}

// TestRouteLivePeerMessageGoesToTheFeedAndOpensNoTurn covers a live peer
// message: it is routed to the feed as a peer message, and — unlike a prompt —
// it opens no turn, because it is not this agent's own work.
func TestRouteLivePeerMessageGoesToTheFeedAndOpensNoTurn(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryPeer("peer-1", "main-1", "Explore"))

	// Assert.
	assertNames(t, got, []string{"feed.OnPeerMessage"})
	if h.w.TurnInFlight() != nil {
		t.Fatal("a peer message opened a turn; it is not this agent's own work and drives no turn")
	}
}

// TestRouteMainTerminalEndsTheTurn covers the turn's close: the three views
// see the terminal, and the lifecycle edge the prompt queue drains on carries
// the turn the watcher was tracking.
func TestRouteMainTerminalEndsTheTurn(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameSuccess("main-1", completed())))

	// Assert.
	assertNames(t, got, []string{
		"feed.OnAgentTerminal", "footer.OnAgentTerminal", "sidebar.OnAgentTerminal", "lifecycle.OnTurnEnded",
	})
	ended := requireEvent(t, got, "lifecycle.OnTurnEnded")
	if ended.turn == nil || *ended.turn != ids.TurnID("turn-1") {
		t.Fatalf("turn ended = %v, want turn-1", ended.turn)
	}
	if ended.close != wsm.CloseCompleted {
		t.Fatalf("close = %v, want CloseCompleted", ended.close)
	}
	if h.w.TurnInFlight() != nil {
		t.Fatal("the turn is still in flight after its terminal")
	}
	if !h.hasRecord("info", "daemon.sessionwatcher.turn_ended") {
		t.Fatal("the turn end has no info lifecycle record")
	}
}

// TestTurnEndIsWithheldUntilTheMainAgentIsNamed covers the one thing the
// watcher refuses to guess: with no main agent named, a terminal cannot be
// attributed to the turn, and draining the prompt queue on a subagent's
// terminal is worse than waiting. The WHOLE terminal waits, views included,
// so its later replay is the routing it would have had all along.
func TestTurnEndIsWithheldUntilTheMainAgentIsNamed(t *testing.T) {
	// Arrange: an adoption with a turn already in flight and no StartTurn yet.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameSuccess("main-1", completed())))

	// Assert.
	assertNames(t, got, nil)
	if !h.hasRecord("debug", "daemon.sessionwatcher.turn_end_withheld") {
		t.Fatal("the withheld turn end was not recorded")
	}
	if h.w.TurnInFlight() == nil {
		t.Fatal("the turn was closed without being attributed")
	}
}

// TestAWithheldTerminalIsReleasedWhenTheMainAgentIsNamed covers the release:
// the shim's stream plane and StartTurn's answer have no ordering between
// them, so under load the terminal lands FIRST — and the turn it ends still
// has to end, because no second terminal is ever coming for it.
func TestAWithheldTerminalIsReleasedWhenTheMainAgentIsNamed(t *testing.T) {
	// Arrange: the terminal arrives before anything has named the main agent.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.quiet()
	h.route(h.main, entryFrame(frameSuccess("main-1", completed())))

	// Act: StartTurn's answer lands second, exactly as the queue hands it over.
	h.w.SetMainAgent(agentID("main-1"))
	h.w.OnTurnOpened("ws-1", &conversationv1.AgentPrompt{
		Id:    &conversationv1.TurnId{Value: "turn-1"},
		Agent: agentID("main-1"),
	}, nil)
	// The release's lifecycle edge is dispatched OFF the caller's goroutine
	// (see flushTurnEndsAsync); this is the join Close performs.
	h.w.dispatching.Wait()
	got := h.drainNow()

	// Assert: the views see the turn OPEN before its terminal, which is the
	// order they would have seen had the answer beaten the stream.
	assertNames(t, got, []string{
		"footer.OnTurnOpened", "feed.OnTurnOpened",
		"feed.OnAgentTerminal", "footer.OnAgentTerminal", "sidebar.OnAgentTerminal", "lifecycle.OnTurnEnded",
	})
	ended := requireEvent(t, got, "lifecycle.OnTurnEnded")
	if ended.turn == nil || *ended.turn != ids.TurnID("turn-1") {
		t.Fatalf("turn ended = %v, want turn-1", ended.turn)
	}
	if ended.close != wsm.CloseCompleted {
		t.Fatalf("close = %v, want CloseCompleted", ended.close)
	}
	if h.w.TurnInFlight() != nil {
		t.Fatal("the turn is still in flight after its released terminal")
	}
}

// TestAWithheldTerminalIsRoutedUnattributedWhenTheSessionDies covers the
// release's other end: the query is dead, so the answer that would have named
// the main agent is never coming, and the terminal is routed rather than lost.
func TestAWithheldTerminalIsRoutedUnattributedWhenTheSessionDies(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.quiet()
	h.route(h.main, entryFrame(frameSuccess("main-1", completed())))

	// Act.
	got := h.routeNow(func(w *watcher) {
		w.routeQueryDiedLocked(queryDiedUpdate())
	})

	// Assert.
	requireEvent(t, got, "feed.OnAgentTerminal")
	if h.w.TurnInFlight() != nil {
		t.Fatal("the turn is still in flight after the session died")
	}
}

// TestSubagentTerminalIsNotTheTurnsEnd covers subagent parity's limit: a
// subagent's terminal is drawn like the main agent's, and closes no turn.
func TestSubagentTerminalIsNotTheTurnsEnd(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameSuccess("sub-9", completed())))

	// Assert.
	assertNames(t, got, []string{"feed.OnAgentTerminal", "footer.OnAgentTerminal", "sidebar.OnAgentTerminal"})
	if h.w.TurnInFlight() == nil {
		t.Fatal("a subagent's terminal closed the session's turn")
	}
}

// TestAReplayedTerminalNeverEndsTheOpenTurn covers the store-restart replay: the
// shim re-opens a book from a pointer that walked backward and re-serves rows
// it already served, among them the PREVIOUS turn's terminal. The frame names
// no turn, so routing it would end whichever turn is open now. A terminal row
// already served on the watch — live or on an opening page — is dropped whole.
func TestAReplayedTerminalNeverEndsTheOpenTurn(t *testing.T) {
	tests := []struct {
		name string
		// firstServing serves the old terminal row the first time.
		firstServing func(h *harness)
	}{
		{
			name: "a terminal first served live",
			firstServing: func(h *harness) {
				h.w.OnTurnOpening("ws-1", "turn-old")
				h.route(h.main, entryFrameAt(frameSuccess("main-1", completed()), "ptr-old-terminal"))
				h.w.dispatching.Wait()
			},
		},
		{
			name: "a terminal first served on an opening page",
			firstServing: func(h *harness) {
				h.route(h.main, pageFrame(frameEntryAt("ptr-old-terminal", frameSuccess("main-1", completed()))))
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.w.SetMainAgent(agentID("main-1"))
			h.quiet()
			tt.firstServing(h)
			h.w.OnTurnOpening("ws-1", "turn-live")
			h.drainNow()

			// Act.
			got := h.route(h.main, entryFrameAt(frameSuccess("main-1", completed()), "ptr-old-terminal"))

			// Assert.
			assertNames(t, got, nil)
			turn := h.w.TurnInFlight()
			if turn == nil || *turn != ids.TurnID("turn-live") {
				t.Fatalf("turn in flight = %v, want turn-live still running", turn)
			}
			if !h.hasRecord("info", "daemon.sessionwatcher.terminal_replayed") {
				t.Fatal("the dropped replay has no info record")
			}
		})
	}
}

// stampedPageEntryAt is one page entry carrying an agent frame at a pointer,
// stamped with the turn it was produced within ("" leaves it unstamped).
func stampedPageEntryAt(pointer, turn string, frame *conversationv1.AgentFrame) *conversationv1.HistoryEntryAt {
	at := frameEntryAt(pointer, frame)
	if turn != "" {
		at.Turn = &conversationv1.TurnId{Value: turn}
	}
	return at
}

// A HANDOVER'S SUCCESSOR SEES A TURN'S CLOSE ON ITS MAIN WATCH, wherever the
// close fell. The successor attaches purely, resuming from its predecessor's
// main pointer; the shim's re-announcement names the merge's turn in flight;
// the main watch then catches up from that pointer. The 2026-11-02 18:43:44
// interleaving is the first case: the turn closed between the re-announcement
// and the main watch serving, so its terminal is on the opening page, and the
// merge reattaching to the turn afterwards (AwaitTurnEnd) must be answered.
func TestAHandoverSeesTheTurnCloseWhereverItFell(t *testing.T) {
	terminal := func(pointer, turn string) *conversationv1.HistoryEntryAt {
		return stampedPageEntryAt(pointer, turn, frameSuccess("main-1", completed()))
	}
	tests := []struct {
		name string
		// inFlight is the turn the re-announcement names in flight.
		inFlight string
		// page is the main watch's opening catch-up page.
		page []*conversationv1.HistoryEntryAt
		// live is a stamped terminal the tail serves after the page, if any.
		live string
		// wantEnded is the turn the lifecycle is told ended, "" for none.
		wantEnded ids.TurnID
		// wantUnobserved is what the reconciliation closed as unobserved.
		wantUnobserved []ids.TurnID
		// wantRecord is the INFO record the close is explained by.
		wantRecord string
	}{
		{
			name:       "the turn closed between the adopt and the main watch serving",
			inFlight:   "turn-merge",
			page:       []*conversationv1.HistoryEntryAt{terminal("ptr-close", "turn-merge")},
			wantEnded:  "turn-merge",
			wantRecord: "daemon.sessionwatcher.turn_closed_on_catch_up",
		},
		{
			name:       "the turn still open at attach closes on the tail",
			inFlight:   "turn-merge",
			live:       "turn-merge",
			wantEnded:  "turn-merge",
			wantRecord: "daemon.sessionwatcher.turn_open_at_attach",
		},
		{
			name:           "no turn at attach closes the snapshot's turn once and ends nothing more",
			page:           []*conversationv1.HistoryEntryAt{terminal("ptr-close", "turn-merge")},
			wantUnobserved: []ids.TurnID{"turn-merge"},
			wantRecord:     "daemon.sessionwatcher.turn_ended_unobserved",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a pure attach resuming from its predecessor's mark, with
			// the merge's turn open in the adoption's snapshot.
			h := startHarness(t, Session{
				Opening:      ResumeFrom(Pointers{Main: &conversationv1.HistoryPointer{Value: "ptr-main"}}),
				OpenAtAttach: openRows("turn-merge"),
			}, nil)
			h.session = h.client.NextSessionOpen(t)
			h.sendSessionStarted(t, sessionStarted(tt.inFlight))
			open := h.client.NextAgentOpenFor(t, "")
			if got := open.Req.GetKnownThrough().GetValue(); got != "ptr-main" {
				t.Fatalf("the main watch caught up from %q, want ptr-main", got)
			}

			// Act.
			seen := h.route(open.Stream, pageFrame(tt.page...))
			if tt.live != "" {
				seen = append(seen, h.route(open.Stream, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-live", tt.live))...)
			}

			// Assert.
			var ended []ids.TurnID
			for _, e := range seen {
				if e.name() == "lifecycle.OnTurnEnded" && e.turn != nil {
					ended = append(ended, *e.turn)
				}
			}
			var wantEnded []ids.TurnID
			if tt.wantEnded != "" {
				wantEnded = []ids.TurnID{tt.wantEnded}
			}
			if !sameTurns(ended, wantEnded) {
				t.Fatalf("turns told ended = %v, want %v", ended, wantEnded)
			}
			if got := append(unobservedTurns(seen), unobservedTurns(h.rec.drain())...); !sameTurns(got, tt.wantUnobserved) {
				t.Fatalf("turns ended unobserved = %v, want %v", got, tt.wantUnobserved)
			}
			if turn := h.w.TurnInFlight(); turn != nil {
				t.Fatalf("TurnInFlight() = %q, want none once the close is seen", *turn)
			}
			if tt.wantEnded != "" {
				how, err := h.w.AwaitTurnEnd(context.Background(), tt.wantEnded)
				if err != nil || how != wsm.CloseCompleted {
					t.Fatalf("AwaitTurnEnd(%s) = %v, %v; want CloseCompleted, the merge's resume", tt.wantEnded, how, err)
				}
			}
			if got := h.recordContext(t, "info", tt.wantRecord)["turn_id"]; got != "turn-merge" {
				t.Fatalf("the %s record names turn %v, want turn-merge", tt.wantRecord, got)
			}
		})
	}
}

// A TERMINAL FIRST SERVED ON THE MAIN WATCH'S OPENING PAGE closes only the
// open turn its stamp names. Each case routes one page while turn-1 is in
// flight.
func TestAPageTerminalClosesOnlyTheOpenTurnItsStampNames(t *testing.T) {
	tests := []struct {
		name string
		// turn stamps the page's terminal; "" leaves it unstamped.
		turn string
		// agent is the terminal's own agent.
		agent      string
		wantEnded  bool
		wantLevel  string
		wantRecord string
	}{
		{
			name: "stamped with the turn in flight it ends that turn", turn: "turn-1", agent: "main-1",
			wantEnded: true, wantLevel: "info", wantRecord: "daemon.sessionwatcher.turn_closed_on_catch_up",
		},
		{
			name: "unstamped it is not charged to the turn in flight", agent: "main-1",
			wantLevel: "info", wantRecord: "daemon.sessionwatcher.page_terminal_history",
		},
		{
			name: "stamped with a turn not open it ends nothing", turn: "turn-0", agent: "main-1",
			wantLevel: "debug", wantRecord: "daemon.sessionwatcher.page_terminal_history",
		},
		{
			name: "another agent's terminal ends nothing", turn: "turn-1", agent: "sub-9",
			wantLevel: "info", wantRecord: "daemon.sessionwatcher.page_terminal_history",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("turn-1")})
			h.w.SetMainAgent(agentID("main-1"))
			h.quiet()

			// Act.
			got := h.route(h.main, pageFrame(stampedPageEntryAt("ptr-close", tt.turn, frameSuccess(tt.agent, completed()))))

			// Assert.
			if ended := hasEvent(got, "lifecycle.OnTurnEnded"); ended != tt.wantEnded {
				t.Fatalf("lifecycle.OnTurnEnded told = %v, want %v (events %v)", ended, tt.wantEnded, names(got))
			}
			if tt.wantEnded && hasEvent(got, "feed.OnAgentTerminal") {
				t.Fatal("the feed was handed the page's terminal again; it drew it from the page")
			}
			if open := h.w.TurnInFlight() != nil; open == tt.wantEnded {
				t.Fatalf("turn in flight = %v, want open %v", h.w.TurnInFlight(), !tt.wantEnded)
			}
			if !h.hasRecord(tt.wantLevel, tt.wantRecord) {
				t.Fatalf("no %s/%s record was logged", tt.wantLevel, tt.wantRecord)
			}
		})
	}
}

// A CATCH-UP TERMINAL ALREADY SERVED is a replay, and the turn's live
// re-serving after the page closes nothing twice.
func TestAPageTerminalClosesItsTurnOnce(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()
	h.route(h.main, pageFrame(stampedPageEntryAt("ptr-close", "turn-1", frameSuccess("main-1", completed()))))

	// Act.
	got := h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-close", "turn-1"))

	// Assert.
	assertNames(t, got, nil)
	if !h.hasRecord("info", "daemon.sessionwatcher.terminal_replayed") {
		t.Fatal("the dropped replay has no info record")
	}
}

// TestTurnCloseOf covers how each terminal arm closes a turn, including the
// two that are answers rather than failures.
func TestTurnCloseOf(t *testing.T) {
	tests := []struct {
		name    string
		success *conversationv1.AgentSuccess
		failure *conversationv1.AgentFailure
		want    TurnClose
	}{
		{
			name:    "the agent finishing on its own completes the turn",
			success: completed(),
			want:    wsm.CloseCompleted,
		},
		{
			name:    "an acknowledged stop kills the turn",
			success: interrupted(),
			want:    wsm.CloseKilled,
		},
		{
			name:    "backgrounding completes the turn: it is what was asked for",
			success: backgrounded(),
			want:    wsm.CloseCompleted,
		},
		{
			name:    "a failure fails the turn",
			failure: &conversationv1.AgentFailure{},
			want:    wsm.CloseFailed,
		},
		{
			name:    "work lost while detached fails the turn like any other failure",
			failure: lostFailure(),
			want:    wsm.CloseFailed,
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange / Act.
			got := turnCloseOf(tt.success, tt.failure)

			// Assert.
			if got != tt.want {
				t.Fatalf("turnCloseOf = %v, want %v", got, tt.want)
			}
		})
	}
}

// TestDetachedLostIsAnOrdinaryTerminal covers the DetachedLost arms: work the
// daemon lost track of ended, and it ends through the same terminal path as
// anything else — nothing about it is special to the watcher.
func TestDetachedLostIsAnOrdinaryTerminal(t *testing.T) {
	// Arrange: a detached subagent with its own watch.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", subagentWork("sub-1")))})
	open := h.client.NextAgentOpen(t)
	h.quiet()

	// Act.
	got := h.routeReaping(open.Stream, entryFrame(&conversationv1.AgentFrame{
		AgentId: agentID("sub-1"),
		Result:  &conversationv1.AgentFrame_Failure{Failure: lostFailure()},
	}))

	// Assert.
	assertNames(t, got, []string{
		"feed.OnAgentTerminal", "footer.OnAgentTerminal",
		"lifecycle.OnLiveWorkChanged", "footer.OnLiveWorkChanged", "feed.OnLiveWorkChanged",
		"sidebar.OnAgentTerminal", "sidebar.OnLiveWorkChanged",
	})
	if !h.w.LiveWork().Empty() {
		t.Fatal("lost work stayed in the live set")
	}
}

// TestRouteBashFrame covers a detached shell's progress: the feed draws the
// bubble and the footer advances the chip, and nothing else is involved.
func TestRouteBashFrame(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", bashWork()))})
	h.client.NextBashOpen(t)
	h.quiet()
	entry := h.shellWatchFor("w-1")

	// Act.
	got := h.routeNow(func(w *watcher) {
		w.routeBashLocked(entry, &conversationv1.AgentBash{
			Result: &conversationv1.AgentBash_Tail{Tail: &conversationv1.AgentBashTail{}},
		})
	})

	// Assert.
	assertNames(t, got, []string{"feed.OnBash", "footer.OnBash"})
}

// TestRouteBashTerminalSettlesTheFeedBeforeTheSetDropsIt covers the order a
// shell's own terminal reaches the feed in: the frame first, then the set that
// no longer lists the run. The terminal is what settles the bubble with its
// exit; the set arriving first would settle it lost instead.
func TestRouteBashTerminalSettlesTheFeedBeforeTheSetDropsIt(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", bashWork()))})
	h.client.NextBashOpen(t)
	h.quiet()
	entry := h.shellWatchFor("w-1")

	// Act.
	got := h.routeNow(func(w *watcher) {
		w.routeBashLocked(entry, &conversationv1.AgentBash{
			Result: &conversationv1.AgentBash_Success{Success: &conversationv1.AgentBashSuccess{}},
		})
	})

	// Assert.
	assertNames(t, got, []string{
		"feed.OnBash", "footer.OnBash",
		"lifecycle.OnLiveWorkChanged", "footer.OnLiveWorkChanged", "feed.OnLiveWorkChanged",
		"sidebar.OnLiveWorkChanged",
	})
	feed := requireEvent(t, got, "feed.OnLiveWorkChanged")
	if feed.live == nil || len(feed.live.Shells) != 0 {
		t.Fatalf("the feed was told %+v, want a set without the ended shell", feed.live)
	}
}

// TestRouteDetachedSubagentFrame covers a DETACHED run's own subagent frame:
// it reaches the footer addressed by its HANDLE, so the chip retires at the
// terminal whichever book carried it. The counterpart of TestRouteBashFrame.
func TestRouteDetachedSubagentFrame(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("sub-1", subagentWork("sub-1")))})
	open := h.client.NextAgentOpen(t)
	h.quiet()

	// Act.
	// The frame is this run's terminal, so it REAPS its own stream: it is
	// bounded by the stream's end, never by a sentinel the reap would close
	// out from under (see routeReaping).
	got := h.routeReaping(open.Stream, entryFrame(&conversationv1.AgentFrame{
		AgentId: agentID("sub-1"),
		Result: &conversationv1.AgentFrame_Update{Update: activityUpdate(&conversationv1.AgentActivity{
			ActivityId: &conversationv1.AgentActivityId{Value: "sub-unit-9"},
			Item: &conversationv1.AgentActivity_Subagent{Subagent: &conversationv1.AgentSubagent{
				Result: &conversationv1.AgentSubagent_Success{Success: &conversationv1.AgentSubagentSuccess{}},
			}},
		})},
	}))

	// Assert: the frame is this run's TERMINAL, so the live set loses it in the
	// same breath the chip retires.
	assertNames(t, got, []string{
		"feed.OnActivity", "footer.OnActivity", "footer.OnSubagent",
		"lifecycle.OnLiveWorkChanged", "footer.OnLiveWorkChanged", "feed.OnLiveWorkChanged",
		"sidebar.OnActivity", "topbar.OnActivity", "sidebar.OnLiveWorkChanged",
	})
}

// TestRouteDetachedWorkAnnouncement covers the announcement itself: the bubble
// head reaches the feed, the chip the footer, the roster row the sidebar.
func TestRouteDetachedWorkAnnouncement(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameDetached("main-1", createdWork("w-1", bashWork()))))

	// Assert.
	assertNames(t, got, []string{
		"feed.OnDetachedWork", "footer.OnDetachedWork",
		"lifecycle.OnLiveWorkChanged", "footer.OnLiveWorkChanged", "feed.OnLiveWorkChanged",
		"sidebar.OnDetachedWork", "sidebar.OnLiveWorkChanged",
	})
}

// TestAFreshAnnouncementReachesTheFooterWithItsAnnouncer is the other half of
// the footer's launch premise: work that has just started reaches the footer
// named by the agent that announced it, which is what separates it from an
// adoption.
func TestAFreshAnnouncementReachesTheFooterWithItsAnnouncer(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameDetached("main-1", createdWork("w-1", bashWork()))))

	// Assert.
	e := requireEvent(t, got, "footer.OnDetachedWork")
	if e.agent != "main-1" {
		t.Fatalf("the footer heard the announcement from %q, want main-1", e.agent)
	}
}

// TestRouteSessionUpdateArms covers the per-arm split of the session's
// standing stream. One case per arm family, because each names a different set
// of views and a wrong one is silent.
func TestRouteSessionUpdateArms(t *testing.T) {
	tests := []struct {
		name   string
		update *conversationv1.SessionUpdate
		want   []string
	}{
		{
			// The ROSTER reads it too: an open degraded window is what the
			// row's `degraded` arm is made of, and the dot and the topbar must
			// not disagree about one push. The HEALTH REPORTER IS FIRST; see
			// TestRouteDiagnosticsRecordsTheHealthFactBeforePublishingTheView.
			name:   "diagnostics is the health reporter's, the topbar's, the roster's and the footer's",
			update: diagnosticsUpdate(),
			want:   []string{"lifecycle.OnSessionDiagnostics", "footer.OnSessionUpdate", "topbar.OnSessionUpdate", "sidebar.OnSessionUpdate"},
		},
		{
			// The footer's tokens cell is the turn's growth of this same
			// reading, so both surfaces take the one update.
			name:   "context usage is the topbar's and the footer's",
			update: contextUsageUpdate(),
			want:   []string{"footer.OnSessionUpdate", "topbar.OnSessionUpdate"},
		},
		{
			name:   "identity rotation is the topbar's, and its new id is recorded as the resume handle",
			update: identityRotatedUpdate(),
			want:   []string{"topbar.OnSessionUpdate", "lifecycle.OnVendorSessionID", "lifecycle.OnConversationAnnouncedFresh"},
		},
		{
			name:   "fast mode is the topbar's",
			update: fastModeUpdate(),
			want:   []string{"topbar.OnSessionUpdate"},
		},
		{
			name:   "an mcp server's health is the topbar's, and its change the footer's",
			update: mcpServerUpdate(),
			want:   []string{"footer.OnSessionUpdate", "topbar.OnSessionUpdate"},
		},
		{
			// The vendor's ai-title was previously UNROUTED and fell to the
			// default WARN, so the topbar never drew it. It is the topbar's.
			name:   "the vendor's title is the topbar's",
			update: titleUpdate(),
			want:   []string{"topbar.OnSessionUpdate"},
		},
		{
			// An effort change puts nothing in the feed or the footer.
			name:   "the vendor's effort is the topbar's alone",
			update: effortChangedUpdate(),
			want:   []string{"topbar.OnSessionUpdate"},
		},
		{
			name:   "a model change is the topbar's, the roster's and the footer's",
			update: modelChangedUpdate(),
			want:   []string{"footer.OnSessionUpdate", "topbar.OnSessionUpdate", "sidebar.OnSessionUpdate"},
		},
		{
			name:   "a permission mode change is the topbar's, the roster's and the footer's",
			update: permissionModeChangedUpdate(),
			want:   []string{"footer.OnSessionUpdate", "topbar.OnSessionUpdate", "sidebar.OnSessionUpdate"},
		},
		{
			// Visibility only: no live-work, lifecycle or roster sink reads a
			// network-resume wait.
			name:   "the standing network-resume waits are the footer's alone",
			update: networkResumeWaitsUpdate(),
			want:   []string{"footer.OnSessionUpdate"},
		},
		{
			// The countdown, and the hold it lifts, are the footer's; an
			// abandoned retry draws the failure the feed withheld.
			name:   "agent-repl's vendor-error retry is the footer's, then the feed's",
			update: vendorErrorRetryUpdate(),
			want:   []string{"footer.OnSessionUpdate", "feed.OnSessionUpdate"},
		},
		{
			name:   "a network-resume outcome is the footer's alone",
			update: networkResumeOutcomeUpdate(),
			want:   []string{"footer.OnSessionUpdate"},
		},
		{
			// The composer's completions and the feed's prompt marks: the
			// table takes it first, because the feed's re-stamp reads it there.
			name:   "the command catalog is the table's, then the feed's",
			update: commandCatalogUpdate("merge-queue"),
			want:   []string{"commands.OnCommandCatalog", "feed.OnSessionUpdate"},
		},
		{
			name:   "the rate-limit status is the footer's",
			update: rateLimitStatusUpdate(),
			want:   []string{"footer.OnSessionUpdate"},
		},
		{
			name:   "the account's plan usage is the footer's",
			update: ratelimittest.PlanUsage(ratelimittest.PlanWindow(8, 1), nil, nil),
			want:   []string{"footer.OnSessionUpdate"},
		},
		{
			name:   "a beginning compaction is the footer's",
			update: compactingUpdate(),
			want:   []string{"footer.OnSessionUpdate"},
		},
		{
			// The roster's dot projects the footer's step, so the footer alone
			// reads whether the vendor has answered the turn's request.
			name: "the turn's wait on the vendor is the footer's alone",
			update: &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_ResponseWait{
				ResponseWait: &conversationv1.SessionResponseWait{
					Turn:  &conversationv1.TurnId{Value: "turn-1"},
					State: &conversationv1.SessionResponseWait_Awaiting{Awaiting: &conversationv1.SessionResponseWaitAwaiting{}}}}},
			want: []string{"footer.OnSessionUpdate"},
		},
		{
			name: "a compaction's progress is the footer's",
			update: &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_CompactionProgress{
				CompactionProgress: &conversationv1.SessionCompactionProgress{}}},
			want: []string{"footer.OnSessionUpdate"},
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()

			// Act.
			got := h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(tt.update) })

			// Assert.
			assertNames(t, got, tt.want)
		})
	}
}

// TestRouteDiagnosticsRecordsTheHealthFactBeforePublishingTheView pins the ONE
// ordering the diagnostics arm depends on: the health reporter is told before
// the topbar draws the warning strip.
//
// SessionHealth answers from the reporter's recorded faults, while the topbar's
// warning strip is drawn from the push itself. With the view published first, a
// client that saw the warning and immediately asked SessionHealth was answered
// "healthy" — observed at -parallel 16 as a 2.1ms window between a topbar
// republish and the matching `daemon.health.open_fault`, which cost
// TestSessionHealthReturnsToHealthyAfterAHealthyDiagnosticsPush a run.
func TestRouteDiagnosticsRecordsTheHealthFactBeforePublishingTheView(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(diagnosticsUpdate()) })

	// Assert.
	routed := names(got)
	health, topbar := positionOf(routed, "lifecycle.OnSessionDiagnostics"), positionOf(routed, "topbar.OnSessionUpdate")
	if health < 0 || topbar < 0 {
		t.Fatalf("routed to %v, want both the health reporter and the topbar", routed)
	}
	if health > topbar {
		t.Fatalf("routed to %v, want the health reporter told before the topbar publishes the warning", routed)
	}
}

// positionOf is the position of a routed sink call, or -1.
func positionOf(routed []string, name string) int {
	for i, got := range routed {
		if got == name {
			return i
		}
	}
	return -1
}

// TestRouteQueryDied covers the session's death: every view reflects it, and
// the daemon's own machinery is told, because an open turn will never get a
// terminal now and a lease holder waiting on freeness would wait forever.
func TestRouteQueryDied(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1", createdWork("w-1", bashWork()))})
	h.client.NextBashOpen(t)
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()

	// Act.
	got := h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(queryDiedUpdate()) })

	// Assert.
	// OnTurnEnded comes after the views: it is handed over off the lock (the
	// queue delivers the next prompt from it, which opens a turn back on this
	// watcher), while the view sinks are told inside it. OnQueryDied comes
	// LAST, so the queue has closed the turns the death ended before the
	// session is restarted.
	// feed.OnTurnOpened precedes feed.OnSessionUpdate: the feed draws the
	// death's terminal against the turn it believes is running, and this
	// watcher may be its only source for which turn that is.
	assertNames(t, got, []string{
		"footer.OnSessionUpdate", "feed.OnTurnOpened", "feed.OnSessionUpdate",
		"lifecycle.OnLiveWorkChanged", "footer.OnLiveWorkChanged", "feed.OnLiveWorkChanged",
		"sidebar.OnSessionUpdate", "sidebar.OnLiveWorkChanged",
		"lifecycle.OnTurnEnded", "lifecycle.OnQueryDied",
	})
	if !h.w.Free() {
		t.Fatal("a dead session is not free; a lease holder would wait forever")
	}
	if ended := requireEvent(t, got, "lifecycle.OnTurnEnded"); ended.turn == nil || *ended.turn != "turn-1" || ended.close != wsm.CloseFailed {
		t.Fatalf("turn ended = (%v, %v), want turn-1 failed", ended.turn, ended.close)
	}
}

// A DEATH WITH NO TURN IN FLIGHT -- an idle session's vendor crashing, or the
// death an adopted shim re-announces -- still restarts the session.
func TestAQueryDeathBetweenTurnsIsToldToTheLifecycleSink(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(queryDiedUpdate()) })

	// Assert.
	if n := countName(names(got), "lifecycle.OnQueryDied"); n != 1 {
		t.Fatalf("OnQueryDied told %d times, want once: %v", n, names(got))
	}
}

func TestNoOtherSessionUpdateTellsTheLifecycleSinkTheQueryDied(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.routeNow(func(w *watcher) {
		w.routeSessionUpdateLocked(&conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_Compacting{
			Compacting: &conversationv1.SessionCompacting{}}})
	})

	// Assert.
	if n := countName(names(got), "lifecycle.OnQueryDied"); n != 0 {
		t.Fatalf("OnQueryDied told %d times for a compaction: %v", n, names(got))
	}
}

func skillsChangedUpdate(paths ...string) *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_SkillsChanged{
		SkillsChanged: &conversationv1.SessionSkillsChanged{Paths: paths},
	}}
}

// A STALE SKILL SET is told to the lifecycle sink alone, off the lock, with
// the paths the shim named: no view draws it, and the sink asks for the shim's
// replacement at the next idle point.
func TestASkillsChangedUpdateIsToldToTheLifecycleSinkAlone(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.routeNow(func(w *watcher) {
		w.routeSessionUpdateLocked(skillsChangedUpdate("/c/skills/new", "/c/skills/old/SKILL.md"))
	})

	// Assert.
	assertNames(t, got, []string{"lifecycle.OnSkillsChanged"})
	if got[0].detail != "/c/skills/new,/c/skills/old/SKILL.md" {
		t.Fatalf("paths told = %q, want the shim's two", got[0].detail)
	}
}

func TestASkillsChangedUpdateIsRecordedAtInfoWithItsPaths(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(skillsChangedUpdate("/c/skills/new")) })

	// Assert.
	for _, r := range h.log.Records() {
		if r.Operation == "daemon.sessionwatcher.skills_changed" && r.Level == "info" {
			if paths, _ := r.Context["paths"].([]string); len(paths) == 1 && paths[0] == "/c/skills/new" {
				return
			}
		}
	}
	t.Fatalf("no INFO skills_changed record naming the path: %+v", h.log.Records())
}

func TestNoOtherSessionUpdateTellsTheLifecycleSinkTheSkillsChanged(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(compactingUpdate()) })

	// Assert.
	if n := countName(names(got), "lifecycle.OnSkillsChanged"); n != 0 {
		t.Fatalf("OnSkillsChanged told %d times for a compaction: %v", n, names(got))
	}
}

// TestUnroutedSessionArmIsWarnedAbout covers an arm with no route: a frame the
// daemon silently drops is a fact nobody ever draws.
func TestACompactionsProgressIsRoutedWithNoWarning(t *testing.T) {
	// Arrange
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act
	h.routeNow(func(w *watcher) {
		w.routeSessionUpdateLocked(&conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_CompactionProgress{
			CompactionProgress: &conversationv1.SessionCompactionProgress{}}})
	})

	// Assert
	if h.hasRecord("warn", "daemon.sessionwatcher.session_update_unrouted") {
		t.Fatal("a compaction's progress was warned about as unrouted")
	}
}

func TestUnroutedSessionArmIsWarnedAbout(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(&conversationv1.SessionUpdate{}) })

	// Assert.
	if !h.hasRecord("warn", "daemon.sessionwatcher.session_update_unrouted") {
		t.Fatal("an unroutable SessionUpdate arm was dropped without a warning")
	}
}

// TestActivityToolName covers the one place a tool name is derived, since a
// permission notification names the tool and nothing else can supply it.
func TestActivityToolName(t *testing.T) {
	tests := []struct {
		name string
		act  *conversationv1.AgentActivity
		want string
	}{
		{
			name: "a modeled tool call is named by its arm",
			act:  readActivity("act-1"),
			want: "Read",
		},
		{
			name: "an unmodeled call is named by the tool it stated",
			act:  unmodeledActivity("act-1", "StructuredOutput"),
			want: "StructuredOutput",
		},
		{
			name: "an MCP call is named by the tool as the agent named it",
			act:  mcpActivity("act-1", "mcp__claude-in-chrome__navigate"),
			want: "mcp__claude-in-chrome__navigate",
		},
		{
			name: "an MCP call's success is named by the tool it restates",
			act: &conversationv1.AgentActivity{
				ActivityId: &conversationv1.AgentActivityId{Value: "act-1"},
				Item: &conversationv1.AgentActivity_McpToolCall{McpToolCall: &conversationv1.AgentMcpToolCall{
					Result: &conversationv1.AgentMcpToolCall_Success{Success: &conversationv1.AgentMcpToolCallSuccess{
						Tool: &conversationv1.AgentMcpTool{Name: "mcp__claude-in-chrome__navigate"},
					}},
				}},
			},
			want: "mcp__claude-in-chrome__navigate",
		},
		{
			name: "a subagent hand-back is named by its vendor tool",
			act:  handbackActivity("act-1"),
			want: "SubagentHandback",
		},
		{
			name: "agent-repl's board call is named by its qualified tool",
			act: &conversationv1.AgentActivity{
				ActivityId: &conversationv1.AgentActivityId{Value: "act-1"},
				Item:       &conversationv1.AgentActivity_ChessBoard{ChessBoard: &conversationv1.AgentChessBoard{}},
			},
			want: "mcp__agent-repl__show_chess_board",
		},
		{
			name: "a notifications read is named by its vendor tool",
			act: &conversationv1.AgentActivity{
				ActivityId: &conversationv1.AgentActivityId{Value: "act-1"},
				Item:       &conversationv1.AgentActivity_ReadNotifications{ReadNotifications: &conversationv1.AgentReadNotifications{}},
			},
			want: "ReadNotifications",
		},
		{
			name: "a file delivery is named by its vendor tool",
			act: &conversationv1.AgentActivity{
				ActivityId: &conversationv1.AgentActivityId{Value: "act-1"},
				Item:       &conversationv1.AgentActivity_SendUserFile{SendUserFile: &conversationv1.AgentSendUserFile{}},
			},
			want: "SendUserFile",
		},
		{
			name: "prose is not a tool call and has no name",
			act:  responseActivity("act-1"),
			want: "",
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange / Act.
			got := ActivityToolName(tt.act)

			// Assert.
			if got != tt.want {
				t.Fatalf("ActivityToolName = %q, want %q", got, tt.want)
			}
		})
	}
}

// TestSessionStreamReachesRouting covers the session stream's plumbing, which
// the per-arm table deliberately bypasses: a frame pushed on WatchSession has
// to reach the routing at all.
func TestSessionStreamReachesRouting(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.sendSessionUpdate(t, compactingUpdate())

	// Assert: the wait returns the moment the footer is called.
	h.rec.until(t, "footer.OnSessionUpdate")
}

// TestBashStreamReachesRouting covers the bash stream's plumbing for the same
// reason.
func TestBashStreamReachesRouting(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", bashWork()))})
	open := h.client.NextBashOpen(t)
	h.quiet()

	// Act.
	open.Stream.Send(t, &conversationv1.AgentBash{
		Result: &conversationv1.AgentBash_Tail{Tail: &conversationv1.AgentBashTail{}},
	})

	// Assert.
	h.rec.until(t, "footer.OnBash")
}

// TestASyncSubagentSpawnOpensItsOwnWatch covers the sub-feed's supply: a
// spawned subagent's frames are addressed to the created agent and only ever
// reach the daemon on a watch opened for it.
func TestASyncSubagentSpawnOpensItsOwnWatch(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.route(h.main, entryFrame(frameUpdate("main-1", &conversationv1.AgentUpdate{
		Update: &conversationv1.AgentUpdate_Activity{Activity: subagentActivity("spawn-1", "sub-1")},
	})))

	// Assert.
	open := h.client.NextAgentOpen(t)
	if open.Req.GetTarget().GetValue() != "sub-1" {
		t.Fatalf("the spawn opened a watch on %q, want the created agent sub-1", open.Req.GetTarget().GetValue())
	}
}

// TestASyncSubagentIsNotLiveWork covers freeness: an in-turn subagent is the
// turn's own progress, so its watch must not hold the workspace unfree.
func TestASyncSubagentIsNotLiveWork(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.route(h.main, entryFrame(frameUpdate("main-1", &conversationv1.AgentUpdate{
		Update: &conversationv1.AgentUpdate_Activity{Activity: subagentActivity("spawn-1", "sub-1")},
	})))

	// Assert.
	if live := h.w.LiveWork(); len(live.Agents) != 0 {
		t.Fatalf("live work = %v, want no agents: a sync subagent is not detached work", live.Agents)
	}
}

// TestDetachedAnnouncementPromotesTheSyncWatch covers the promotion: the spawn
// was already watched as the turn's own progress, so the announcement's only
// job is to hand that watch the handle the live set reports.
func TestDetachedAnnouncementPromotesTheSyncWatch(t *testing.T) {
	// Arrange: the spawn's own watch, opened with no handle.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(subagentActivity("spawn-1", "sub-1")))))
	h.client.NextAgentOpen(t)
	h.quiet()

	// Act.
	h.route(h.main, entryFrame(frameDetached("main-1", createdWork("w-1", subagentWork("sub-1")))))

	// Assert.
	live := h.w.LiveWork()
	if len(live.Agents) != 1 || live.Agents[0].GetValue() != "sub-1" {
		t.Fatalf("live work = %v, want the promoted subagent", live.Agents)
	}
}

// TestPromotedWatchIsNotOpenedTwice covers the other half of the promotion: the
// watch that already exists is reused, never replaced by a second stream.
func TestPromotedWatchIsNotOpenedTwice(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(subagentActivity("spawn-1", "sub-1")))))
	h.client.NextAgentOpen(t)
	h.quiet()

	// Act.
	h.route(h.main, entryFrame(frameDetached("main-1", createdWork("w-1", subagentWork("sub-1")))))

	// Assert.
	h.client.NoAgentOpen(t)
}

// TestARefusedShellWatchOpenKeepsTheShellLive covers the refusal: a watch the
// shim would not open says nothing about whether the shell has ENDED, which
// only the shim's conclusion may say, so the shell stays in the live set. (Its
// stream-less entry is what the next announcement re-opens:
// TestRepeatedAnnouncementReopensARefusedShellWatch.)
func TestARefusedShellWatchOpenKeepsTheShellLive(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.SetBashErr(refusedOpenError("WatchBash", connect.CodeNotFound, "no rows for the handle yet"))

	// Act.
	h.route(h.main, entryFrame(frameDetached("main-1", createdWork("w-1", bashWork()))))
	h.client.AwaitRefusedOpen(t, "WatchBash")
	h.client.SettleOpens()

	// Assert.
	assertLiveWork(t, h.w.LiveWork(), LiveWorkSet{Shells: []*conversationv1.DetachedWorkId{workID("w-1")}})
}

// TestARefusedShellWatchOpenNeverSeversTheLink pins the classification for a
// shell: the shim refuses WatchBash until its store holds the handle's rows,
// and that refusal says nothing about the link.
func TestARefusedShellWatchOpenNeverSeversTheLink(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.SetBashErr(refusedOpenError("WatchBash", connect.CodeNotFound, "no rows for the handle yet"))

	// Act.
	h.route(h.main, entryFrame(frameDetached("main-1", createdWork("w-1", bashWork()))))
	h.client.AwaitRefusedOpen(t, "WatchBash")

	// Assert.
	if got := h.w.Link(); got != shimclient.LinkConnected {
		t.Fatalf("the link after a refused shell open = %v, want LinkConnected", got)
	}
}

// TestRepeatedAnnouncementReopensARefusedSubagentWatch is the subagent's half
// of the retry: the shim refuses WatchAgent for a book it has not registered,
// and the repeated announcement is the occasion to open one.
func TestRepeatedAnnouncementReopensARefusedSubagentWatch(t *testing.T) {
	// Arrange: a first announcement the shim refused.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.SetAgentErr(refusedOpenError("WatchAgent", connect.CodeNotFound, "no such agent"))
	h.route(h.main, entryFrame(frameDetached("main-1", createdWork("w-1", subagentWork("sub-1")))))
	h.client.AwaitRefusedOpen(t, "WatchAgent")
	h.client.SetAgentErr(nil)

	// Act.
	h.route(h.main, entryFrame(frameDetached("main-1", createdWork("w-1", subagentWork("sub-1")))))

	// Assert.
	if open := h.client.NextAgentOpen(t); open.Req.GetTarget().GetValue() != "sub-1" {
		t.Fatalf("re-opened watch = %q, want sub-1", open.Req.GetTarget().GetValue())
	}
}

// TestRepeatedAnnouncementReopensARefusedShellWatch covers the retry: the shim
// refuses WatchBash until its store holds the handle, and the repeat is what
// gets the shell watched and drawn.
func TestRepeatedAnnouncementReopensARefusedShellWatch(t *testing.T) {
	// Arrange: a first announcement the shim refused.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.SetBashErr(refusedOpenError("WatchBash", connect.CodeNotFound, "no rows for the handle yet"))
	h.route(h.main, entryFrame(frameDetached("main-1", createdWork("w-1", bashWork()))))
	h.client.AwaitRefusedOpen(t, "WatchBash")
	h.client.SetBashErr(nil)

	// Act.
	h.route(h.main, entryFrame(frameDetached("main-1", createdWork("w-1", bashWork()))))

	// Assert.
	if open := h.client.NextBashOpen(t); open.Work.GetValue() != "w-1" {
		t.Fatalf("re-opened watch = %q, want w-1", open.Work.GetValue())
	}
	if live := h.w.LiveWork(); len(live.Shells) != 1 {
		t.Fatalf("live work = %v, want the re-opened shell", live.Shells)
	}
}

// TestDetachedSubagentSettlesOutOfTheLiveSet covers the settle a detached run
// actually gets: its own stream carries no agent terminal, so the SPAWN UNIT's
// success arm — addressed by the work handle — is what drops it from the live
// set.
func TestDetachedSubagentSettlesOutOfTheLiveSet(t *testing.T) {
	// Arrange.
	h := detachedSubagentHarness(t)

	// Act.
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(settledSubagentActivity("spawn-1", false)))))

	// Assert.
	if live := h.w.LiveWork(); len(live.Agents) != 0 {
		t.Fatalf("live work = %v, want no agents once the detached run settled", live.Agents)
	}
}

// TestDetachedSubagentSettledOnItsOwnStreamSettlesOutOfTheLiveSet covers the
// settle a detached run gets on its OWN stream, under a unit id of that book's
// own minting (nothing joins it to the spawn unit). The run's terminal empties
// the live set and the footer is told an empty agent set.
//
// The frame REAPS the stream it arrives on, so it is bounded by the stream's
// end (routeReaping). Routing it with route would send a sentinel into a
// stream the reap is closing, and that send races the close: it is the
// "watcher never received the frame" failure this test first showed.
func TestDetachedSubagentSettledOnItsOwnStreamSettlesOutOfTheLiveSet(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("sub-1", subagentWork("sub-1")))})
	open := h.client.NextAgentOpen(t)
	h.quiet()

	// Act.
	got := h.routeReaping(open.Stream, entryFrame(frameUpdate("sub-1", activityUpdate(settledSubagentActivity("sub-unit-9", false)))))

	// Assert.
	if live := h.w.LiveWork(); len(live.Agents) != 0 {
		t.Fatalf("live work = %v, want no agents once the run settled on its own stream", live.Agents)
	}
	told, ok := find(got, "footer.OnLiveWorkChanged")
	if !ok {
		t.Fatalf("events = %v, want footer.OnLiveWorkChanged", names(got))
	}
	if len(told.live.Agents) != 0 {
		t.Fatalf("footer was told live agents %v, want an empty set", told.live.Agents)
	}
}

// TestFailedDetachedSubagentSettlesOutOfTheLiveSet covers the other terminal
// arm: a run that ended without reporting is just as settled as one that
// reported, and holding it live would keep the workspace unfree over work that
// is over.
func TestFailedDetachedSubagentSettlesOutOfTheLiveSet(t *testing.T) {
	// Arrange.
	h := detachedSubagentHarness(t)

	// Act.
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(settledSubagentActivity("spawn-1", true)))))

	// Assert.
	if live := h.w.LiveWork(); len(live.Agents) != 0 {
		t.Fatalf("live work = %v, want no agents once the detached run failed", live.Agents)
	}
}

// TestRunningDetachedSubagentStaysLive covers the half that is NOT a settle: an
// update arm is progress, and reaping on it would drop a run that is still
// going.
func TestRunningDetachedSubagentStaysLive(t *testing.T) {
	// Arrange.
	h := detachedSubagentHarness(t)

	// Act.
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(runningSubagentActivity("spawn-1")))))

	// Assert.
	live := h.w.LiveWork()
	if len(live.Agents) != 1 || live.Agents[0].GetValue() != "sub-1" {
		t.Fatalf("live work = %v, want the still-running detached subagent", live.Agents)
	}
}

// TestOpeningPageOpensAWatchForAnInTurnSpawnedSubagent covers the resume
// wiring: a subagent that ran in a PRIOR session reaches this daemon only as a
// spawn frame on the main agent's opening page, and its own conversation lives
// on the child's book — so the page must open the child's watch, exactly as the
// live spawn path does. Without it the expanded bubble shows only the parent's
// commission.
func TestOpeningPageOpensAWatchForAnInTurnSpawnedSubagent(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act: the main agent's opening page carries an in-turn spawn.
	h.route(h.main, pageFrame(frameEntryAt("ptr-1",
		frameUpdate("main-1", activityUpdate(subagentActivity("spawn-1", "sub-1"))))))

	// Assert.
	open := h.client.NextAgentOpen(t)
	if open.Req.GetTarget().GetValue() != "sub-1" {
		t.Fatalf("the opening page opened a watch on %q, want the created agent sub-1", open.Req.GetTarget().GetValue())
	}
}

// TestOpeningPageOpensAWatchForADetachedAnnouncedSubagent covers the second
// spawn shape a page carries: a detached-work announcement's created arm names
// the child agent the same way an in-turn spawn does, and a settled detached
// subagent is neither live work nor re-adopted on resume, so its book is
// fetched only if the page opens its watch.
func TestOpeningPageOpensAWatchForADetachedAnnouncedSubagent(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act: the opening page carries a detached-subagent announcement.
	h.route(h.main, pageFrame(frameEntryAt("ptr-1",
		frameDetached("main-1", createdWork("w-1", subagentWork("sub-1"))))))

	// Assert.
	open := h.client.NextAgentOpen(t)
	if open.Req.GetTarget().GetValue() != "sub-1" {
		t.Fatalf("the opening page opened a watch on %q, want the created agent sub-1", open.Req.GetTarget().GetValue())
	}
}

// A SPAWN ABOVE THE PAGE'S NEWEST CUT opens no watch: the feed begins at the
// cut, so its bubble is withheld and its child's book has no reader. Each case
// is one cut standing between the spawn and the page's head.
func TestOpeningPageSpawnAboveItsNewestCutOpensNoWatch(t *testing.T) {
	cases := []struct {
		name string
		cut  *conversationv1.ContextCut
	}{
		{name: "above a compaction", cut: compactedCut()},
		{name: "above a clear", cut: clearedCut()},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()

			// Act: newest first — the cut, then the older spawn behind it.
			h.route(h.main, pageFrame(
				frameEntryAt("ptr-2", frameUpdate("main-1", cutUpdate(tc.cut))),
				frameEntryAt("ptr-1", frameUpdate("main-1", activityUpdate(subagentActivity("spawn-1", "sub-1")))),
			))

			// Assert.
			h.client.NoAgentOpen(t)
		})
	}
}

func TestOpeningPageSpawnBelowItsNewestCutStillOpensAWatch(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act: newest first — the spawn AFTER the cut.
	h.route(h.main, pageFrame(
		frameEntryAt("ptr-2", frameUpdate("main-1", activityUpdate(subagentActivity("spawn-1", "sub-1")))),
		frameEntryAt("ptr-1", frameUpdate("main-1", cutUpdate(compactedCut()))),
	))

	// Assert.
	open := h.client.NextAgentOpen(t)
	if open.Req.GetTarget().GetValue() != "sub-1" {
		t.Fatalf("the page opened a watch on %q, want sub-1", open.Req.GetTarget().GetValue())
	}
}

// TestOpeningPageDoesNotReopenAnAlreadyWatchedSubagent covers idempotency: a
// spawn already watched — here by a live frame that arrived before the page —
// opens no second stream when the page restates the same spawn.
func TestOpeningPageDoesNotReopenAnAlreadyWatchedSubagent(t *testing.T) {
	// Arrange: the live spawn opened sub-1's watch.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(subagentActivity("spawn-1", "sub-1")))))
	h.client.NextAgentOpen(t)
	h.quiet()

	// Act: the opening page restates the same spawn.
	h.route(h.main, pageFrame(frameEntryAt("ptr-1",
		frameUpdate("main-1", activityUpdate(subagentActivity("spawn-1", "sub-1"))))))

	// Assert.
	h.client.NoAgentOpen(t)
}

// TestOpeningPageOpensWatchesForNestedSpawnsRecursively covers the whole
// subtree: a child's own opening page flows through the same routeOpeningPage
// path, so a spawn ON the child's page opens the grandchild's watch too. This
// is what carries a NESTED subagent's head-settle home on resume — that settle
// is a line in the parent-subagent's book, not the main agent's, so without the
// child watch the nested bubble restored unsettled.
func TestOpeningPageOpensWatchesForNestedSpawnsRecursively(t *testing.T) {
	// Arrange: the main page names child sub-1, whose watch opens.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.route(h.main, pageFrame(frameEntryAt("ptr-1",
		frameUpdate("main-1", activityUpdate(subagentActivity("spawn-1", "sub-1"))))))
	child := h.client.NextAgentOpen(t)
	if child.Req.GetTarget().GetValue() != "sub-1" {
		t.Fatalf("first open = %q, want the child sub-1", child.Req.GetTarget().GetValue())
	}

	// Act: the child's OWN opening page names grandchild sub-2.
	child.Stream.Send(t, pageFrame(frameEntryAt("ptr-2",
		frameUpdate("sub-1", activityUpdate(subagentActivity("spawn-2", "sub-2"))))))

	// Assert.
	grandchild := h.client.NextAgentOpen(t)
	if grandchild.Req.GetTarget().GetValue() != "sub-2" {
		t.Fatalf("second open = %q, want the grandchild sub-2", grandchild.Req.GetTarget().GetValue())
	}
}

// TestACutOnACatchUpPageReachesEveryViewOnce covers the cut a re-opened watch
// finds on its catch-up page: it was written while no stream stood, so it is an
// edge the views missed, and it reaches the footer and the topbar exactly as a
// live cut does — once, and after the page itself. The feed takes no second
// call: it draws the divider from the page it was just handed.
func TestACutOnACatchUpPageReachesEveryViewOnce(t *testing.T) {
	tests := []struct {
		name string
		cut  *conversationv1.ContextCut
		// summaryReset is whether the cut ended the summarized conversation.
		summaryReset bool
	}{
		{name: "a completed compaction", cut: compactedCut(), summaryReset: false},
		{name: "a clear", cut: clearedCut(), summaryReset: true},
		{name: "a failed compaction", cut: failedCompactionCut(), summaryReset: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()
			h.relink(t)
			h.quiet()
			ts := h.withSummary()

			// Act.
			got := h.route(h.main, pageFrame(cutEntryAt("ptr-cut", tt.cut)))

			// Assert.
			assertNames(t, got, []string{"feed.OnHistoryPage", "footer.OnHistoryPage", "footer.OnContextCut", "topbar.OnContextCut"})
			if ts.reset() != tt.summaryReset {
				t.Fatalf("summary reset = %v, want %v", ts.reset(), tt.summaryReset)
			}
			ctx := h.recordContext(t, "info", "daemon.sessionwatcher.context_cut")
			if ctx["source"] != "caught_up" || ctx["pointer"] != "ptr-cut" {
				t.Fatalf("the caught-up cut's record = %v, want source caught_up at ptr-cut", ctx)
			}
		})
	}
}

// TestACutIsRoutedOncePerPointer covers the cut's identity: whichever serving
// comes first — live, or on a page — is the only one routed, and a second
// serving of the same row is a replay, recorded, that hands the footer the
// compaction identity it concludes and nothing else
// (FooterSink.OnContextCutRestated): the same row has two producers, and the
// second serving may be the first to name that compaction.
func TestACutIsRoutedOncePerPointer(t *testing.T) {
	tests := []struct {
		name string
		// first serves the cut row the first time, and leaves the harness quiet.
		first func(t *testing.T, h *harness)
		// again serves the same row a second time and returns what it provoked.
		again func(t *testing.T, h *harness) []event
		want  []string
	}{
		{
			name: "seen live, then re-served on a catch-up page",
			first: func(t *testing.T, h *harness) {
				h.route(h.main, liveCutAt("ptr-cut", compactedCut()))
				h.relink(t)
				h.quiet()
			},
			again: func(t *testing.T, h *harness) []event {
				return h.route(h.main, pageFrame(cutEntryAt("ptr-cut", compactedCut())))
			},
			want: []string{"feed.OnHistoryPage", "footer.OnHistoryPage", "footer.OnContextCutRestated"},
		},
		{
			name: "caught up on a page, then re-served live",
			first: func(t *testing.T, h *harness) {
				h.relink(t)
				h.quiet()
				h.route(h.main, pageFrame(cutEntryAt("ptr-cut", compactedCut())))
			},
			again: func(t *testing.T, h *harness) []event {
				return h.route(h.main, liveCutAt("ptr-cut", compactedCut()))
			},
			want: []string{"footer.OnContextCutRestated"},
		},
		{
			name: "seen live, then re-served live",
			first: func(t *testing.T, h *harness) {
				h.route(h.main, liveCutAt("ptr-cut", compactedCut()))
			},
			again: func(t *testing.T, h *harness) []event {
				return h.route(h.main, liveCutAt("ptr-cut", compactedCut()))
			},
			want: []string{"footer.OnContextCutRestated"},
		},
		{
			name: "history on a first page, then re-served live",
			first: func(t *testing.T, h *harness) {
				h.route(h.main, pageFrame(cutEntryAt("ptr-cut", compactedCut())))
			},
			again: func(t *testing.T, h *harness) []event {
				return h.route(h.main, liveCutAt("ptr-cut", compactedCut()))
			},
			want: []string{"footer.OnContextCutRestated"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()
			tt.first(t, h)

			// Act.
			got := tt.again(t, h)

			// Assert.
			assertNames(t, got, tt.want)
			ctx := h.recordContext(t, "info", "daemon.sessionwatcher.context_cut_replayed")
			if ctx["pointer"] != "ptr-cut" {
				t.Fatalf("the replay's record names pointer %v, want ptr-cut", ctx["pointer"])
			}
		})
	}
}

// TestACutOnAFirstPageIsAnEdge covers a watch's FIRST page: no watch replays
// history, so whatever its opening page carries was written after what the
// daemon holds, and a cut on it reaches the footer and the topbar.
func TestACutOnAFirstPageIsAnEdge(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, pageFrame(cutEntryAt("ptr-cut", compactedCut())))

	// Assert.
	assertNames(t, got, []string{"feed.OnHistoryPage", "footer.OnHistoryPage", "footer.OnContextCut", "topbar.OnContextCut"})
}

// TestACompactingEndedByACaughtUpCutLeavesNothingStanding covers the defect:
// the vendor's `compacting` is seen live, the watch re-opens, and the cut that
// ends the compaction is on the catch-up page. The footer must take the cut —
// the compaction's end — and nothing on the page may raise `compacting` again.
func TestACompactingEndedByACaughtUpCutLeavesNothingStanding(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.quiet()
	h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(compactingUpdate()) })
	h.relink(t)
	h.quiet()

	// Act.
	got := h.route(h.main, pageFrame(
		cutEntryAt("ptr-cut", compactedCut()),
		frameEntryAt("ptr-before", frameUpdate("main-1", activityUpdate(readActivity("act-1")))),
	))

	// Assert.
	assertNames(t, got, []string{"feed.OnHistoryPage", "footer.OnHistoryPage", "footer.OnContextCut", "topbar.OnContextCut"})
}

// TestAPagesClosingsAreTakenOldestFirst covers two cuts on one catch-up page:
// the page is newest first, and the views take the cuts in the order they were
// written, so the one left standing is the newest.
func TestAPagesClosingsAreTakenOldestFirst(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.relink(t)
	h.quiet()

	// Act.
	h.route(h.main, pageFrame(
		cutEntryAt("ptr-newer", clearedCut()),
		cutEntryAt("ptr-older", compactedCut()),
	))

	// Assert.
	var pointers []any
	for _, r := range h.log.Records() {
		if r.Level == "info" && r.Operation == "daemon.sessionwatcher.context_cut" {
			pointers = append(pointers, r.Context["pointer"])
		}
	}
	if len(pointers) != 2 || pointers[0] != "ptr-older" || pointers[1] != "ptr-newer" {
		t.Fatalf("cuts routed at %v, want ptr-older then ptr-newer", pointers)
	}
}

// TestACutOnAStartTurnPageIsLeftToTheMainWatch covers the page StartTurn's
// answer carries: the standing main watch serves the same rows live, so a cut
// on that page is neither routed nor counted served, and the live row that
// follows still reaches the views.
func TestACutOnAStartTurnPageIsLeftToTheMainWatch(t *testing.T) {
	tests := []struct {
		name string
		// act is the serving under test, returning what it provoked.
		act  func(h *harness) []event
		want []string
	}{
		{
			name: "the page itself routes no cut",
			act: func(h *harness) []event {
				h.w.OnTurnOpened("ws-1", &conversationv1.AgentPrompt{
					Id: &conversationv1.TurnId{Value: "turn-1"}, Agent: agentID("main-1"),
				}, &conversationv1.HistoryPage{Entries: []*conversationv1.HistoryEntryAt{cutEntryAt("ptr-cut", clearedCut())}})
				return h.drainNow()
			},
			want: []string{"footer.OnTurnOpened", "feed.OnTurnOpened", "feed.OnHistoryPage", "footer.OnHistoryPage"},
		},
		{
			name: "the live row that follows is routed",
			act: func(h *harness) []event {
				h.w.OnTurnOpened("ws-1", &conversationv1.AgentPrompt{
					Id: &conversationv1.TurnId{Value: "turn-1"}, Agent: agentID("main-1"),
				}, &conversationv1.HistoryPage{Entries: []*conversationv1.HistoryEntryAt{cutEntryAt("ptr-cut", clearedCut())}})
				h.drainNow()
				return h.route(h.main, liveCutAt("ptr-cut", clearedCut()))
			},
			want: []string{"feed.OnContextCut", "footer.OnContextCut", "topbar.OnContextCut"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()
			h.w.OnTurnOpening("ws-1", "turn-1")
			h.drainNow()

			// Act.
			got := tt.act(h)

			// Assert.
			assertNames(t, got, tt.want)
			if !h.hasRecord("debug", "daemon.sessionwatcher.context_cut_on_turn_page") {
				t.Fatal("the turn page's cut left no debug record")
			}
		})
	}
}

// A TERMINAL ON STARTTURN'S PAGE IS NOT COUNTED SERVED (2026-11-12): a
// prompt joining turn-1 just as turn-1 ended got a StartTurn page carrying
// turn-1's terminal. Counting that row served made the live serving of it read
// as a replay, so turn-1 stood in flight for good and held every later prompt.

// joinedPageCarryingTurn1sEnd stands turn-1 accepted with turn-2 joining it,
// then hands turn-2's StartTurn answer a page carrying turn-1's terminal.
func joinedPageCarryingTurn1sEnd(t *testing.T) *harness {
	t.Helper()
	h, _ := joiningHarness(t)
	h.w.OnTurnOpened("ws-1", &conversationv1.AgentPrompt{
		Id: &conversationv1.TurnId{Value: "turn-2"}, Agent: agentID("main-1"),
	}, &conversationv1.HistoryPage{Entries: []*conversationv1.HistoryEntryAt{
		stampedPageEntryAt("ptr-1-end", "turn-1", frameSuccess("main-1", completed())),
	}})
	h.drainNow()
	return h
}

func TestATerminalOnAJoiningTurnsPageEndsNothingByItself(t *testing.T) {
	// Arrange, Act.
	h := joinedPageCarryingTurn1sEnd(t)

	// Assert.
	if turn := h.w.TurnInFlight(); turn == nil || *turn != "turn-1" {
		t.Fatalf("turn in flight = %v, want turn-1 until the live stream serves its end", turn)
	}
}

func TestTheLiveTerminalAfterAJoiningTurnsPageEndsTheTurnItNames(t *testing.T) {
	// Arrange.
	h := joinedPageCarryingTurn1sEnd(t)

	// Act.
	got := h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-1-end", "turn-1"))

	// Assert.
	ended := requireEvent(t, got, "lifecycle.OnTurnEnded")
	if ended.turn == nil || *ended.turn != "turn-1" {
		t.Fatalf("turn ended = %v, want turn-1", ended.turn)
	}
	if h.hasRecord("info", "daemon.sessionwatcher.terminal_replayed") {
		t.Fatal("the live terminal was dropped as a replay")
	}
}

func TestTheJoiningTurnStandsInFlightOnceTheTurnItJoinedEnds(t *testing.T) {
	// Arrange.
	h := joinedPageCarryingTurn1sEnd(t)

	// Act.
	h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-1-end", "turn-1"))

	// Assert.
	if turn := h.w.TurnInFlight(); turn == nil || *turn != "turn-2" {
		t.Fatalf("turn in flight = %v, want turn-2", turn)
	}
}

func TestATerminalServedLiveTwiceAfterAJoiningTurnsPageIsAReplay(t *testing.T) {
	// Arrange.
	h := joinedPageCarryingTurn1sEnd(t)
	h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-1-end", "turn-1"))

	// Act.
	got := h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-1-end", "turn-1"))

	// Assert.
	if hasEvent(got, "lifecycle.OnTurnEnded") || !h.hasRecord("info", "daemon.sessionwatcher.terminal_replayed") {
		t.Fatalf("events = %+v, want the second serving dropped as a replay", got)
	}
}

// TestAClosingRowWithNoPointerIsRoutedAndRecorded covers a producer defect: a
// row closing an act that carries no pointer has no identity, so it can never
// be recognized as a replay. It is routed rather than lost, and the missing
// pointer is recorded at ERROR.
func TestAClosingRowWithNoPointerIsRoutedAndRecorded(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.relink(t)
	h.quiet()
	entry := cutEntryAt("", compactedCut())
	entry.At = nil

	// Act.
	got := h.route(h.main, pageFrame(entry))

	// Assert.
	assertNames(t, got, []string{"feed.OnHistoryPage", "footer.OnHistoryPage", "footer.OnContextCut", "topbar.OnContextCut"})
	ctx := h.recordContext(t, "error", "daemon.sessionwatcher.closing_unaddressed")
	if ctx["closing"] != "context_cut" || ctx["agent_id"] != "main-1" {
		t.Fatalf("the missing pointer's record = %v, want a context_cut of main-1", ctx)
	}
}

// acceptTurn hands the watcher an accepted turn-1 whose opening page carries
// the given entries under the given boundary.
func acceptTurn(h *harness, page *conversationv1.HistoryPage) {
	h.w.OnTurnOpening("ws-1", "turn-1")
	h.w.OnTurnOpened("ws-1", &conversationv1.AgentPrompt{
		Id: &conversationv1.TurnId{Value: "turn-1"}, Agent: agentID("main-1"),
	}, page)
}

// TestATurnPageNeverWalksTheMainMarkBack covers the high-water mark StartTurn's
// page may set: the main watch serves the turn's rows live and may be AHEAD of
// the page, so the page moves the mark only when the watch holds none.
func TestATurnPageNeverWalksTheMainMarkBack(t *testing.T) {
	tests := []struct {
		name string
		// served is what the main watch was served before the page.
		served func(w *watcher)
		want   string
	}{
		{
			name: "a mark the main watch holds stands",
			served: func(w *watcher) {
				w.routeAgentResponseLocked(w.main, entryFrameAt(frameUpdate("main-1", activityUpdate(readActivity("act-1"))), "ptr-live-2"))
			},
			want: "ptr-live-2",
		},
		{
			name:   "a main watch served nothing takes the turn's row",
			served: func(*watcher) {},
			want:   "ptr-prompt-1",
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.routeNow(tt.served)

			// Act.
			acceptTurn(h, &conversationv1.HistoryPage{Entries: []*conversationv1.HistoryEntryAt{
				promptEntry("ptr-prompt-1", "turn-1", "main-1"),
			}})

			// Assert.
			if got := h.w.MainKnownThrough().GetValue(); got != tt.want {
				t.Fatalf("main mark = %q, want %q", got, tt.want)
			}
		})
	}
}

// TestATurnOpeningReFiresNoHistory covers the owner's rule on the turn path at
// the watcher: the accepted turn's page is the turn's own prompt row, and
// handing it over draws that row and nothing else — no cut, no terminal, no
// activity, no detached work re-resolved.
func TestATurnOpeningReFiresNoHistory(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	acceptTurn(h, &conversationv1.HistoryPage{Entries: []*conversationv1.HistoryEntryAt{
		promptEntry("ptr-prompt-1", "turn-1", "main-1"),
	}})
	got := h.drainNow()

	// Assert.
	assertNames(t, got, []string{"footer.OnTurnOpened", "feed.OnTurnOpened", "feed.OnHistoryPage", "footer.OnHistoryPage"})
	if page := requireEvent(t, got, "feed.OnHistoryPage"); page.detail != "1" {
		t.Fatalf("the turn page drew %s entries, want the prompt row alone", page.detail)
	}
}

// TestTheFeedIsHandedNoBoundaryOnAnOpeningPage covers what a page's boundary
// means to the feed: whether older history remains below the TOP of the book.
// No opening page is read from there any more — a watch opens tail_only or
// catches up from its pointer, and a turn page likewise — so none says
// anything, and only a reader's own page load (the feed's) states a floor.
func TestTheFeedIsHandedNoBoundaryOnAnOpeningPage(t *testing.T) {
	floor := &conversationv1.HistoryPage_Floor{Floor: &conversationv1.HistoryFloor{}}
	more := &conversationv1.HistoryPage_More{More: &conversationv1.HistoryMore{}}
	tests := []struct {
		name string
		// act serves the page under test and answers what it provoked.
		act  func(h *harness) []event
		want string
	}{
		{
			name: "a tail-only watch's first page's floor is withheld",
			act: func(h *harness) []event {
				return h.route(h.main, &shimv1.WatchAgentResponse{Frame: &shimv1.WatchAgentResponse_Page{
					Page: &conversationv1.HistoryPage{Boundary: floor},
				}})
			},
		},
		{
			name: "a catch-up page's floor is withheld",
			act: func(h *harness) []event {
				h.quiet()
				h.relink(t)
				h.drainNow()
				return h.route(h.main, &shimv1.WatchAgentResponse{Frame: &shimv1.WatchAgentResponse_Page{
					Page: &conversationv1.HistoryPage{Boundary: floor},
				}})
			},
		},
		{
			name: "a turn page's more is withheld",
			act: func(h *harness) []event {
				acceptTurn(h, &conversationv1.HistoryPage{
					Entries:  []*conversationv1.HistoryEntryAt{promptEntry("ptr-prompt-1", "turn-1", "main-1")},
					Boundary: more,
				})
				return h.drainNow()
			},
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.drainNow()

			// Act.
			got := tt.act(h)

			// Assert.
			if page := requireEvent(t, got, "feed.OnHistoryPage"); page.boundary != tt.want {
				t.Fatalf("the feed was handed boundary %q, want %q", page.boundary, tt.want)
			}
		})
	}
}

// TestARetiredDetachedHandleIsNeverReadmitted covers the "added agent" churn:
// the vendor's end-of-run notification upserts the announcement row, and that
// row rides the live watch AFTER the run settled. It still reaches the views,
// but the work stays out of the live set and no watch is re-opened for it.
func TestARetiredDetachedHandleIsNeverReadmitted(t *testing.T) {
	tests := []struct {
		name string
		// settle brings the harness to a settled handle and answers the
		// re-served announcement.
		settle func(t *testing.T) (*harness, *conversationv1.AgentDetachedWork)
	}{
		{
			name: "a settled subagent",
			settle: func(t *testing.T) (*harness, *conversationv1.AgentDetachedWork) {
				h := detachedSubagentHarness(t)
				h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(settledSubagentActivity("spawn-1", false)))))
				return h, detachedWork("w-1", "spawn-1", subagentKind("sub-1"))
			},
		},
		{
			name: "a settled shell",
			settle: func(t *testing.T) (*harness, *conversationv1.AgentDetachedWork) {
				h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-2", bashWork()))})
				h.client.NextBashOpen(t)
				h.quiet()
				entry := h.shellWatchFor("w-2")
				h.routeNow(func(w *watcher) {
					w.routeBashLocked(entry, &conversationv1.AgentBash{
						Result: &conversationv1.AgentBash_Success{Success: &conversationv1.AgentBashSuccess{}},
					})
				})
				return h, createdWork("w-2", bashWork())
			},
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h, again := tt.settle(t)
			if !h.w.LiveWork().Empty() {
				t.Fatalf("live work = %+v before the re-serving, want it settled", h.w.LiveWork())
			}

			// Act.
			got := h.route(h.main, entryFrame(frameDetached("main-1", again)))

			// Assert.
			requireEvent(t, got, "feed.OnDetachedWork")
			if _, published := find(got, "lifecycle.OnLiveWorkChanged"); published {
				t.Fatalf("the re-served announcement republished the live set: %v", names(got))
			}
			if !h.w.LiveWork().Empty() {
				t.Fatalf("live work = %+v, want the settled work kept out", h.w.LiveWork())
			}
			h.client.NoAgentOpen(t)
			h.client.NoBashOpen(t)
			if !h.hasRecord("debug", "daemon.sessionwatcher.detached_work_retired") {
				t.Fatal("the re-served announcement left no debug record")
			}
		})
	}
}

// A SPAWN MADE BY A DETACHED RUN IS NOT THE RUN. Its frames ride the run's own
// stream, and addressing them by the run's handle rewrote the parent's footer
// row with the child and retired it at the child's launch receipt.
func TestANestedSpawnOnADetachedRunsStreamIsNotAddressedByTheRunsHandle(t *testing.T) {
	tests := []struct {
		name  string
		frame *conversationv1.AgentActivity
	}{
		{name: "the nested spawn's start", frame: subagentActivity("nested-unit", "nested-agent")},
		{name: "the nested spawn's settle", frame: settledSubagentActivity("nested-unit", false)},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a detached run whose own stream has already started a
			// nested spawn (so the unit is known to name another agent).
			h := newHarness(t, Session{Started: sessionStarted("", createdWork("sub-1", subagentWork("sub-1")))})
			open := h.client.NextAgentOpen(t)
			h.route(open.Stream, entryFrame(frameUpdate("sub-1", activityUpdate(subagentActivity("nested-unit", "nested-agent")))))
			h.quiet()

			// Act
			got := h.route(open.Stream, entryFrame(frameUpdate("sub-1", activityUpdate(tt.frame))))

			// Assert
			if _, routed := find(got, "footer.OnSubagent"); routed {
				t.Fatalf("events = %v, want no footer.OnSubagent for a nested spawn's frame", names(got))
			}
			if live := h.w.LiveWork(); len(live.Agents) != 1 || live.Agents[0].GetValue() != "sub-1" {
				t.Fatalf("live work = %v, want the parent run still live", live.Agents)
			}
		})
	}
}

// TestTheMainWatchNamesTheRootsOwnerForTheViews pins the feed's one source for
// the root's owner: the feed used to latch the FIRST agent it ever saw as the
// main one, a default that a subagent's frame arriving first would have turned
// into the whole conversation drawn on a sub-feed. The main watch names it
// instead, before the frame that needs it is routed.
func TestTheMainWatchNamesTheRootsOwnerForTheViews(t *testing.T) {
	for _, tc := range []struct {
		name string
		// frames are routed on the main watch, in order.
		frames []*shimv1.WatchAgentResponse
		want   []string
	}{
		{
			name:   "a main-watch frame names its agent for the feed",
			frames: []*shimv1.WatchAgentResponse{entryFrame(frameSuccess("main-1", backgrounded()))},
			want:   []string{"feed:main-1", "footer:main-1"},
		},
		{
			name:   "a main-watch page names the agent of its first row",
			frames: []*shimv1.WatchAgentResponse{pageFrame(frameEntryAt("ptr-1", frameSuccess("main-1", completed())))},
			want:   []string{"feed:main-1", "footer:main-1"},
		},
		{
			name: "a later row naming another agent on the main watch is not a rename",
			frames: []*shimv1.WatchAgentResponse{
				entryFrame(frameSuccess("main-1", backgrounded())),
				entryFrame(frameSuccess("sub-9", backgrounded())),
			},
			want: []string{"feed:main-1", "footer:main-1"},
		},
	} {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			// NO quiet(): the harness's sentinel rides the main watch as its own
			// agent, and would itself be the first row to name the main agent.

			// Act.
			for _, frame := range tc.frames {
				h.route(h.main, frame)
			}

			// Assert.
			if got := h.rec.mainNamings(); !slices.Equal(got, tc.want) {
				t.Fatalf("main namings = %v, want %v", got, tc.want)
			}
		})
	}
}

// TestAMainWatchPageReachesTheFeedWithItsAgentBeforeStartTurnNamesIt pins the
// replay half: an adopted session's opening page arrives before any StartTurn,
// and the feed must still be told whose rows it is drawing rather than being
// handed no agent at all.
func TestAMainWatchPageReachesTheFeedWithItsAgentBeforeStartTurnNamesIt(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	// NO quiet(): the harness's sentinel rides the main watch as its own
	// agent, and would itself be the first row to name the main agent.

	// Act.
	got := h.route(h.main, pageFrame(frameEntryAt("ptr-1", frameSuccess("main-1", completed()))))

	// Assert.
	e := requireEvent(t, got, "feed.OnHistoryPage")
	if e.agent != "main-1" {
		t.Fatalf("the feed replayed the main page as %q, want main-1", e.agent)
	}
}

// stampedFrameAt wraps an AgentFrame as one live entry at a pointer, stamped
// with the turn it was produced within ("" leaves it unstamped).
func stampedFrameAt(frame *conversationv1.AgentFrame, pointer, turn string) *shimv1.WatchAgentResponse {
	return &shimv1.WatchAgentResponse{Frame: &shimv1.WatchAgentResponse_Entry{Entry: stampedPageEntryAt(pointer, turn, frame)}}
}

// A MAIN TERMINAL ENDS THE TURN ITS STAMP NAMES, never merely the open one.
// Each case routes one main-agent terminal while turn-1 is in flight.
func TestAMainTerminalIsChargedToTheTurnItsStampNames(t *testing.T) {
	tests := []struct {
		name      string
		stamp     string
		wantEnded bool
		level     string
		operation string
	}{
		{name: "stamped with the open turn, it ends it", stamp: "turn-1", wantEnded: true, level: "info", operation: "daemon.sessionwatcher.turn_ended"},
		{name: "stamped with a turn nobody opened, it ends nothing and is an error", stamp: "turn-ghost", wantEnded: false, level: "error", operation: "daemon.sessionwatcher.terminal_turn_unknown"},
		{name: "unstamped, it ends the turn in flight and says so at info", stamp: "", wantEnded: true, level: "info", operation: "daemon.sessionwatcher.terminal_unstamped"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("turn-1")})
			h.w.SetMainAgent(agentID("main-1"))
			h.quiet()

			// Act.
			got := h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-t", tt.stamp))

			// Assert.
			_, ended := find(got, "lifecycle.OnTurnEnded")
			if ended != tt.wantEnded {
				t.Fatalf("turn ended = %v, want %v (events %v)", ended, tt.wantEnded, got)
			}
			if !h.hasRecord(tt.level, tt.operation) {
				t.Fatalf("no %s record %q", tt.level, tt.operation)
			}
		})
	}
}

func TestATerminalOfAnEndedTurnDoesNotEndTheOpenOne(t *testing.T) {
	// Arrange: turn-1 ended, turn-2 is in flight.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()
	h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-1", "turn-1"))
	h.w.dispatching.Wait()
	h.w.OnTurnOpening("ws-1", "turn-2")
	h.drainNow()

	// Act: a second terminal, at a new pointer, names turn-1.
	h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-2", "turn-1"))

	// Assert.
	turn := h.w.TurnInFlight()
	if turn == nil || *turn != ids.TurnID("turn-2") {
		t.Fatalf("turn in flight = %v, want turn-2 still running", turn)
	}
	if !h.hasRecord("debug", "daemon.sessionwatcher.terminal_turn_not_open") {
		t.Fatal("the terminal of an ended turn was not recorded")
	}
}

// TestAnAdoptedTurnEndsOnItsMainWatchTerminal covers the turn a PURE ATTACH
// finds running: no StartTurn of this watcher's will ever name the main agent
// for it, so the main watch's terminal names it, and the adopted turn ends
// rather than waiting forever for a name.
func TestAnAdoptedTurnEndsOnItsMainWatchTerminal(t *testing.T) {
	// Arrange: a pure attach whose shim re-announces a running turn.
	h := newHarnessAttachingPurely(t)
	h.sendSessionStarted(t, sessionStarted("turn-1"))
	open := h.client.NextAgentOpen(t)
	h.main, h.mainReq = open.Stream, open.Req
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameSuccess("main-1", completed())))

	// Assert.
	ended := requireEvent(t, got, "lifecycle.OnTurnEnded")
	if ended.turn == nil || *ended.turn != ids.TurnID("turn-1") {
		t.Fatalf("turn ended = %v, want the adopted turn-1", ended.turn)
	}
}

// TestRouteRetiredEntryReachesItsFeedRemoval covers the `retired` arm: each
// retirable kind is handed to the feed method that removes what its live
// counterpart drew, and to nothing else.
func TestRouteRetiredEntryReachesItsFeedRemoval(t *testing.T) {
	tests := []struct {
		name  string
		entry *conversationv1.HistoryEntryAt
		want  string
	}{
		{
			name:  "a retired prompt",
			entry: promptEntry("ptr-1", "turn-7", "main-1"),
			want:  "feed.OnPromptRetired",
		},
		{
			name:  "a retired peer message",
			entry: peerEntryAt("ptr-2", "peer-1", "main-1"),
			want:  "feed.OnPeerMessageRetired",
		},
		{
			name:  "a retired api error",
			entry: frameEntryAt("ptr-3", frameUpdate("main-1", apiErrorUpdate("529 overloaded"))),
			want:  "feed.OnApiErrorRetired",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.w.SetMainAgent(agentID("main-1"))
			h.quiet()

			// Act.
			got := h.route(h.main, retiredFrame(tt.entry))

			// Assert.
			assertNames(t, got, []string{tt.want})
		})
	}
}

// TestRouteRetiredEntryIsNeverUnrouted covers the arm's routing itself: it is
// a frame the watcher knows, so it never falls into the unrouted warning.
func TestRouteRetiredEntryIsNeverUnrouted(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()

	// Act.
	h.route(h.main, retiredFrame(promptEntry("ptr-1", "turn-7", "main-1")))

	// Assert.
	if h.hasRecord("warn", "daemon.sessionwatcher.agent_frame_unrouted") {
		t.Fatal("a retired frame was reported unrouted")
	}
}

// TestRouteRetiredUnretirableKindDrawsNothing covers a producer breaking the
// contract: a retired entry of a kind the store never retires reaches no view.
func TestRouteRetiredUnretirableKindDrawsNothing(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()

	// Act.
	got := h.route(h.main, retiredFrame(frameEntryAt("ptr-1", frameUpdate("main-1", activityUpdate(readActivity("act-1"))))))

	// Assert.
	assertNames(t, got, nil)
}

// TestRouteRetiredUnretirableKindIsRecordedAtError covers the same violation's
// record: it names the kind the producer sent.
func TestRouteRetiredUnretirableKindIsRecordedAtError(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()

	// Act.
	h.route(h.main, retiredFrame(frameEntryAt("ptr-1", frameUpdate("main-1", activityUpdate(readActivity("act-1"))))))

	// Assert.
	ctx := h.recordContext(t, "error", "daemon.sessionwatcher.retired_unretirable")
	if ctx["kind"] != "agent_update" || ctx["pointer"] != "ptr-1" {
		t.Fatalf("the violation's record = %v, want an agent_update at ptr-1", ctx)
	}
}

// TestRouteRetiredPointerIsNotAdoptedAsTheMark covers the high-water mark: a
// retired row keeps its old position, so taking it would walk the watch's
// mark backwards and the next re-open would re-serve drawn rows.
func TestRouteRetiredPointerIsNotAdoptedAsTheMark(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()
	h.route(h.main, entryFrameAt(frameUpdate("main-1", activityUpdate(readActivity("act-1"))), "ptr-newest"))

	// Act: routed directly, because the sentinel a streamed frame is bounded
	// by is itself an entry that moves the mark.
	h.routeNow(func(w *watcher) {
		w.routeAgentResponseLocked(w.main, retiredFrame(promptEntry("ptr-old", "turn-1", "main-1")))
	})

	// Assert.
	if got := h.w.Pointers().Main.GetValue(); got == "ptr-old" {
		t.Fatalf("main mark = %q, want the retired row's old pointer never adopted", got)
	}
}

// THE VENDOR-STARTED TURN. The vendor runs turns nobody submitted (a
// subagent's hand-back, a task notification); the shim adopts each and opens
// it with a PROMPT_ORIGIN_VENDOR_STARTED prompt row, the one statement anywhere
// that the turn opened. These tests hold the watcher to taking it up.

// vendorPrompt is the vendor-started prompt row the shim writes as a turn's
// first.
func vendorPrompt(turn, agent string) *conversationv1.AgentPrompt {
	return &conversationv1.AgentPrompt{
		Id:     &conversationv1.TurnId{Value: turn},
		Agent:  agentID(agent),
		Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_VENDOR_STARTED,
	}
}

// entryVendorPrompt wraps a vendor-started prompt row as one live entry.
func entryVendorPrompt(turn, agent string) *shimv1.WatchAgentResponse {
	return &shimv1.WatchAgentResponse{Frame: &shimv1.WatchAgentResponse_Entry{
		Entry: &conversationv1.HistoryEntryAt{
			At: &conversationv1.HistoryPointer{Value: "ptr-" + turn},
			Entry: &conversationv1.HistoryEntry{
				Entry: &conversationv1.HistoryEntry_UserPrompt{UserPrompt: vendorPrompt(turn, agent)},
			},
		},
	}}
}

// adoptionHarness is a watcher whose session runs no turn and whose main agent
// is already named, so a routed prompt provokes only what the adoption does.
func adoptionHarness(t *testing.T) *harness {
	t.Helper()
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()
	return h
}

func TestAVendorStartedPromptStandsItsTurnInFlight(t *testing.T) {
	// Arrange.
	h := adoptionHarness(t)

	// Act.
	h.route(h.main, entryVendorPrompt("turn-v", "main-1"))

	// Assert.
	if turn := h.w.TurnInFlight(); turn == nil || *turn != "turn-v" {
		t.Fatalf("turn in flight = %v, want turn-v", turn)
	}
}

func TestAVendorStartedPromptTellsEveryTurnOpenObserver(t *testing.T) {
	// Arrange.
	h := adoptionHarness(t)

	// Act.
	got := h.route(h.main, entryVendorPrompt("turn-v", "main-1"))

	// Assert: the views take the open edge under the lock, the feed draws the
	// row, and the queue is told off the lock.
	assertNames(t, got, []string{"footer.OnTurnOpened", "feed.OnTurnOpened", "feed.OnPrompt", "lifecycle.OnTurnAdopted"})
	adopted := requireEvent(t, got, "lifecycle.OnTurnAdopted")
	if adopted.turn == nil || *adopted.turn != "turn-v" {
		t.Fatalf("adopted turn = %v, want turn-v", adopted.turn)
	}
}

func TestAVendorStartedAdoptionIsRecordedAtInfo(t *testing.T) {
	// Arrange.
	h := adoptionHarness(t)

	// Act.
	h.route(h.main, entryVendorPrompt("turn-v", "main-1"))

	// Assert.
	if !h.hasRecord("info", "daemon.sessionwatcher.turn_adopted") {
		t.Fatal("the adoption has no info record")
	}
}

func TestAVendorStartedPromptServedAgainAdoptsNothingMore(t *testing.T) {
	// Arrange: the turn was already taken up once.
	h := adoptionHarness(t)
	h.route(h.main, entryVendorPrompt("turn-v", "main-1"))

	// Act.
	got := h.route(h.main, entryVendorPrompt("turn-v", "main-1"))

	// Assert.
	assertNames(t, got, []string{"feed.OnPrompt"})
}

func TestAVendorStartedPromptReServedAfterItsTurnEndedStandsNothing(t *testing.T) {
	// Arrange: the adopted turn ran to its terminal.
	h := adoptionHarness(t)
	h.route(h.main, entryVendorPrompt("turn-v", "main-1"))
	h.route(h.main, entryFrameAt(frameSuccess("main-1", completed()), "ptr-turn-v-terminal"))

	// Act: the store's re-opened watch serves the row again.
	h.route(h.main, entryVendorPrompt("turn-v", "main-1"))

	// Assert.
	if turn := h.w.TurnInFlight(); turn != nil {
		t.Fatalf("turn in flight = %v, want none: a re-served row stands nothing back up", *turn)
	}
}

func TestAVendorStartedPromptNamingNoTurnIsAnError(t *testing.T) {
	// Arrange.
	h := adoptionHarness(t)

	// Act.
	h.route(h.main, entryVendorPrompt("", "main-1"))

	// Assert.
	if !h.hasRecord("error", "daemon.sessionwatcher.turn_adopted_unidentified") {
		t.Fatal("a vendor-started prompt naming no turn was not recorded at error")
	}
}

func TestAVendorStartedPromptNamingNoTurnStandsNothing(t *testing.T) {
	// Arrange.
	h := adoptionHarness(t)

	// Act.
	h.route(h.main, entryVendorPrompt("", "main-1"))

	// Assert.
	if turn := h.w.TurnInFlight(); turn != nil {
		t.Fatalf("turn in flight = %v, want none", *turn)
	}
}

func TestAVendorStartedPromptDisplacesATurnStillOpening(t *testing.T) {
	// Arrange: the queue is handing a turn of its own to the shim, which will
	// refuse it because the vendor's turn holds the slot.
	h := adoptionHarness(t)
	h.w.OnTurnOpening("ws-1", "turn-q")

	// Act.
	h.route(h.main, entryVendorPrompt("turn-v", "main-1"))

	// Assert.
	if turn := h.w.TurnInFlight(); turn == nil || *turn != "turn-v" {
		t.Fatalf("turn in flight = %v, want the vendor-started turn-v", turn)
	}
}

func TestAVendorStartedPromptOnASubagentWatchStandsNothing(t *testing.T) {
	// Arrange.
	h := adoptionHarness(t)

	// Act.
	h.routeNow(func(w *watcher) {
		w.routePromptLocked(&agentWatch{id: agentID("sub-1")}, vendorPrompt("turn-v", "sub-1"), nil)
	})

	// Assert.
	if turn := h.w.TurnInFlight(); turn != nil {
		t.Fatalf("turn in flight = %v, want none: only the main watch adopts", *turn)
	}
}

func TestAnAdoptedTurnsTerminalEndsIt(t *testing.T) {
	// Arrange.
	h := adoptionHarness(t)
	h.route(h.main, entryVendorPrompt("turn-v", "main-1"))

	// Act.
	got := h.route(h.main, entryFrameAt(frameSuccess("main-1", completed()), "ptr-turn-v-terminal"))

	// Assert.
	ended := requireEvent(t, got, "lifecycle.OnTurnEnded")
	if ended.turn == nil || *ended.turn != "turn-v" || ended.close != wsm.CloseCompleted {
		t.Fatalf("turn ended = (%v, %v), want turn-v completed", ended.turn, ended.close)
	}
}

func TestAnAdoptionIsHandedOverBeforeATurnEndOnTheSameFlush(t *testing.T) {
	// Arrange: a turn short enough to open and end within one flush.
	h := adoptionHarness(t)

	// Act.
	got := h.routeNow(func(w *watcher) {
		w.pendingTurnEnds = append(w.pendingTurnEnds, endedTurn{turn: "turn-v", how: wsm.CloseCompleted})
		w.pendingAdoptions = append(w.pendingAdoptions, AdoptedTurn{Turn: "turn-v", Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_VENDOR_STARTED})
	})

	// Assert.
	assertNames(t, got, []string{"lifecycle.OnTurnAdopted", "lifecycle.OnTurnEnded"})
}

// A TURN WAITS BEHIND A VENDOR-STARTED TURN (ruled 2026-09-28). The shim
// matches every reply to its send by id and never refuses a StartTurn because
// the vendor started a turn of its own: the daemon's turn is delivered into the
// vendor's queue and runs after the vendor's turn. These tests hold the
// watcher to standing the running turn in flight and the daemon's turn behind
// it, rather than displacing either.

// acceptQueuedTurn hands the queue's accepted turn to the watcher, as a
// successful StartTurn does.
func acceptQueuedTurn(h *harness, turn string) {
	h.t.Helper()
	h.w.OnTurnOpened("ws-1", &conversationv1.AgentPrompt{Id: &conversationv1.TurnId{Value: turn}, Agent: agentID("main-1")}, nil)
	h.drainNow()
}

// raceBehindAdopted stands the daemon's turn-q as opening or accepted, then
// routes the vendor-started turn-v's prompt row ahead of it.
func raceBehindAdopted(t *testing.T, accepted bool) *harness {
	t.Helper()
	h := adoptionHarness(t)
	h.w.OnTurnOpening("ws-1", "turn-q")
	if accepted {
		acceptQueuedTurn(h, "turn-q")
	}
	h.route(h.main, entryVendorPrompt("turn-v", "main-1"))
	return h
}

// endAdopted routes turn-v's own stamped terminal.
func endAdopted(h *harness) []event {
	h.t.Helper()
	return h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-v-end", "turn-v"))
}

func TestADaemonTurnStandsInFlightAgainWhenTheAdoptedTurnAheadOfItEnds(t *testing.T) {
	for _, tt := range []struct {
		name     string
		accepted bool
	}{
		{name: "a turn still opening", accepted: false},
		{name: "an accepted turn", accepted: true},
	} {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := raceBehindAdopted(t, tt.accepted)

			// Act.
			endAdopted(h)

			// Assert.
			if turn := h.w.TurnInFlight(); turn == nil || *turn != "turn-q" {
				t.Fatalf("turn in flight = %v, want the waiting turn-q", turn)
			}
		})
	}
}

func TestTheAdoptedTurnsEndIsHandedOverWithTheWaitingTurnAlreadyInFlight(t *testing.T) {
	// Arrange.
	h := raceBehindAdopted(t, true)
	var running *ids.TurnID
	h.lifecycle.onTurnEnded = func() { running = h.w.TurnInFlight() }

	// Act.
	endAdopted(h)

	// Assert: the queue, told of turn-v's end, finds turn-q running and pops
	// nothing into it.
	if running == nil || *running != "turn-q" {
		t.Fatalf("turn in flight when the end was handed over = %v, want turn-q", running)
	}
}

func TestAWaitingTurnTakesItsOpenEdgesWhenItStandsInFlightOnlyIfAccepted(t *testing.T) {
	for _, tt := range []struct {
		name     string
		accepted bool
		want     []string
	}{
		{name: "accepted, the views are given its open edge", accepted: true, want: []string{"footer.OnTurnOpened", "feed.OnTurnOpened"}},
		{name: "still opening, its own OnTurnOpened gives it later", accepted: false, want: nil},
	} {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := raceBehindAdopted(t, tt.accepted)

			// Act.
			got := endAdopted(h)

			// Assert.
			var opened []string
			for _, e := range got {
				if (e.name() == "footer.OnTurnOpened" || e.name() == "feed.OnTurnOpened") && e.detail == "turn-q" {
					opened = append(opened, e.name())
				}
			}
			if !slices.Equal(opened, tt.want) {
				t.Fatalf("open edges for turn-q = %v, want %v", opened, tt.want)
			}
		})
	}
}

func TestAnAcceptedTurnLandingBehindTheAdoptedTurnDisplacesNothing(t *testing.T) {
	// Arrange: the vendor's row beat StartTurn's answer back.
	h := raceBehindAdopted(t, false)

	// Act.
	acceptQueuedTurn(h, "turn-q")

	// Assert.
	if turn := h.w.TurnInFlight(); turn == nil || *turn != "turn-v" {
		t.Fatalf("turn in flight = %v, want the running vendor-started turn-v", turn)
	}
}

func TestAWaitingTurnsOwnTerminalEndsItAndLeavesTheAdoptedTurnRunning(t *testing.T) {
	// Arrange.
	h := raceBehindAdopted(t, true)

	// Act.
	got := h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-q-end", "turn-q"))

	// Assert.
	ended := requireEvent(t, got, "lifecycle.OnTurnEnded")
	running := h.w.TurnInFlight()
	if ended.turn == nil || *ended.turn != "turn-q" || running == nil || *running != "turn-v" {
		t.Fatalf("ended %v with %v in flight, want turn-q ended and turn-v running", ended.turn, running)
	}
}

// TestEachOfTwoRacingTurnsEndsOnItsOwnStampedTerminal covers a daemon turn
// racing a vendor-started one: the vendor's stamped terminal ends the vendor's
// turn alone, and the daemon turn's own stamped terminal then ends it.
func TestEachOfTwoRacingTurnsEndsOnItsOwnStampedTerminal(t *testing.T) {
	// Arrange.
	h := raceBehindAdopted(t, true)

	// Act.
	vendorEnd := endAdopted(h)
	racingEnd := h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-q-end", "turn-q"))

	// Assert.
	endedTurns := func(events []event) []ids.TurnID {
		var turns []ids.TurnID
		for _, e := range events {
			if e.name() == "lifecycle.OnTurnEnded" && e.turn != nil {
				turns = append(turns, *e.turn)
			}
		}
		return turns
	}
	if got := endedTurns(vendorEnd); !slices.Equal(got, []ids.TurnID{"turn-v"}) {
		t.Fatalf("the vendor's terminal ended %v, want turn-v alone", got)
	}
	if got := endedTurns(racingEnd); !slices.Equal(got, []ids.TurnID{"turn-q"}) {
		t.Fatalf("the racing turn's terminal ended %v, want turn-q alone", got)
	}
	if turn := h.w.TurnInFlight(); turn != nil {
		t.Fatalf("turn in flight = %v, want none once both ended", *turn)
	}
}

func TestAWaitingTurnTheShimRefusedStandsNothingWhenTheAdoptedTurnEnds(t *testing.T) {
	// Arrange.
	h := raceBehindAdopted(t, false)
	h.w.OnTurnOpenFailed("ws-1", "turn-q")

	// Act.
	endAdopted(h)

	// Assert.
	if turn := h.w.TurnInFlight(); turn != nil {
		t.Fatalf("turn in flight = %v, want none", *turn)
	}
}

func TestTheWorkspaceIsNotFreeWhileATurnWaitsBehindTheAdoptedOne(t *testing.T) {
	// Arrange.
	h := raceBehindAdopted(t, true)

	// Act.
	endAdopted(h)

	// Assert.
	if h.w.Free() {
		t.Fatal("the workspace reads free while the waiting turn-q still runs")
	}
}

func TestTheAdoptionRecordNamesTheTurnWaitingBehindIt(t *testing.T) {
	// Arrange / Act.
	h := raceBehindAdopted(t, true)

	// Assert.
	var behind any
	for _, r := range h.log.Records() {
		if r.Operation == "daemon.sessionwatcher.turn_adopted" && r.Level == "info" {
			behind = r.Context["behind"]
		}
	}
	if behind != "turn-q" {
		t.Fatalf("the adoption record names %v behind it, want turn-q", behind)
	}
}

func TestTheQuerysDeathEndsTheAdoptedTurnAndTheTurnWaitingBehindIt(t *testing.T) {
	// Arrange.
	h := raceBehindAdopted(t, true)

	// Act.
	got := h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(queryDiedUpdate()) })

	// Assert.
	var ended []string
	for _, e := range got {
		if e.name() == "lifecycle.OnTurnEnded" && e.turn != nil {
			ended = append(ended, string(*e.turn))
		}
	}
	if !slices.Equal(ended, []string{"turn-v", "turn-q"}) {
		t.Fatalf("turns ended = %v, want turn-v then turn-q", ended)
	}
}

// placed stamps a live entry with the conversation place its serving side
// recorded for it.
func placed(resp *shimv1.WatchAgentResponse, atMs int64, ordinal uint32) *shimv1.WatchAgentResponse {
	resp.GetEntry().Place = &conversationv1.HistoryEntryAt_RecordedPlace{
		RecordedPlace: &conversationv1.ConversationPlace{AtMs: atMs, Ordinal: ordinal},
	}
	return resp
}

// TestALiveEntrysPlaceReachesTheFeed covers the one fact the feed mints a row's
// order key from: whatever arm a live entry is, the feed call it becomes carries
// the entry's conversation place.
func TestALiveEntrysPlaceReachesTheFeed(t *testing.T) {
	// Arrange.
	tests := []struct {
		name  string
		entry *shimv1.WatchAgentResponse
		call  string
	}{
		{name: "a prompt", entry: entryPrompt("turn-1", "main-1"), call: "feed.OnPrompt"},
		{name: "a peer message", entry: entryPeer("peer-1", "main-1", "agent-x"), call: "feed.OnPeerMessage"},
		{name: "an activity", entry: entryFrame(frameUpdate("main-1", activityUpdate(readActivity("act-1")))), call: "feed.OnActivity"},
		{name: "a context cut", entry: entryFrame(frameUpdate("main-1", clearedCutUpdate())), call: "feed.OnContextCut"},
		{name: "a terminal", entry: entryFrame(frameSuccess("main-1", completed())), call: "feed.OnAgentTerminal"},
	}

	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			h := newHarness(t, Session{Started: sessionStarted("turn-1")})
			h.w.SetMainAgent(agentID("main-1"))
			h.quiet()

			// Act.
			got := h.route(h.main, placed(tc.entry, 1_700_000_000_123, 2))

			// Assert.
			call := requireEvent(t, got, tc.call)
			if call.place.GetAtMs() != 1_700_000_000_123 || call.place.GetOrdinal() != 2 {
				t.Fatalf("%s carried place %v, want at_ms 1700000000123 ordinal 2", tc.call, call.place)
			}
		})
	}
}

// TestAnUnplacedLiveEntryReachesTheFeedWithNoPlace covers the serving side
// that states no place: the feed is told so, never handed a made-up one.
func TestAnUnplacedLiveEntryReachesTheFeedWithNoPlace(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(readActivity("act-1")))))

	// Assert.
	if call := requireEvent(t, got, "feed.OnActivity"); call.place != nil {
		t.Fatalf("an unplaced entry reached the feed with place %v", call.place)
	}
}

// TestAWithheldTerminalKeepsItsPlace covers the held terminal: released once
// the main agent is named, the row it draws is ordered by the entry it came
// from, not by when the naming landed.
func TestAWithheldTerminalKeepsItsPlace(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.quiet()
	h.route(h.main, placed(entryFrame(frameSuccess("main-1", completed())), 1_700_000_000_500, 0))

	// Act.
	got := h.routeNow(func(w *watcher) { w.routeQueryDiedLocked(queryDiedUpdate()) })

	// Assert.
	if call := requireEvent(t, got, "feed.OnAgentTerminal"); call.place.GetAtMs() != 1_700_000_000_500 {
		t.Fatalf("the released terminal carried place %v, want at_ms 1700000000500", call.place)
	}
}

func TestSessionArmNamesTheCompactionAndNetworkResumeArms(t *testing.T) {
	tests := []struct {
		name   string
		update *conversationv1.SessionUpdate
		want   string
	}{
		{
			name: "compaction progress",
			update: &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_CompactionProgress{
				CompactionProgress: &conversationv1.SessionCompactionProgress{}}},
			want: "compaction_progress",
		},
		{name: "the standing network-resume waits", update: networkResumeWaitsUpdate(), want: "network_resume_waits"},
		{name: "a network-resume outcome", update: networkResumeOutcomeUpdate(), want: "network_resume_outcome"},
		{name: "the vendor's effort", update: effortChangedUpdate(), want: "effort_changed"},
		{name: "agent-repl's vendor-error retry", update: vendorErrorRetryUpdate(), want: "vendor_error_retry"},
		{name: "a joining prompt withdrawn", update: joinWithdrawnUpdate("turn-2", "turn-1"), want: "join_withdrawn"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange, Act.
			got := sessionArm(tt.update)

			// Assert.
			if got != tt.want {
				t.Fatalf("sessionArm = %q, want %q", got, tt.want)
			}
		})
	}
}

// A PROMPT JOINING THE RUNNING TURN (StartTurnRequest.join_running_turn,
// 2026-09-30). It waits behind the daemon's turn in flight: a folded prompt
// row ends it unrun, and the turn ahead ending first stands it in flight.

// joiningHarness stands the daemon's turn-1 accepted in flight and turn-2
// recorded as joining it, answering what OnTurnJoining reported.
func joiningHarness(t *testing.T) (*harness, bool) {
	t.Helper()
	h := adoptionHarness(t)
	h.w.OnTurnOpening("ws-1", "turn-1")
	acceptQueuedTurn(h, "turn-1")
	joined := h.w.OnTurnJoining("ws-1", "turn-2")
	return h, joined
}

// entryFoldedPrompt is TURN's prompt row, folded into INTO.
func entryFoldedPrompt(turn, into, agent string) *shimv1.WatchAgentResponse {
	resp := entryVendorPrompt(turn, agent)
	prompt := resp.GetEntry().GetEntry().GetUserPrompt()
	prompt.Origin = conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT
	prompt.FoldedInto = &conversationv1.TurnId{Value: into}
	resp.GetEntry().At = &conversationv1.HistoryPointer{Value: "ptr-folded-" + turn}
	return resp
}

// endTurn1 routes turn-1's own stamped terminal.
func endTurn1(h *harness) []event {
	h.t.Helper()
	return h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-1-end", "turn-1"))
}

func TestAJoiningTurnIsRecordedBehindTheDaemonsTurnInFlight(t *testing.T) {
	// Arrange, Act.
	h, joined := joiningHarness(t)

	// Assert.
	if turn := h.w.TurnInFlight(); !joined || turn == nil || *turn != "turn-1" {
		t.Fatalf("joined = %v, turn in flight = %v; want recorded, with turn-1 still in flight", joined, turn)
	}
}

func TestAFoldedPromptRowEndsItsJoiningTurnAsFolded(t *testing.T) {
	// Arrange.
	h, _ := joiningHarness(t)

	// Act.
	got := h.route(h.main, entryFoldedPrompt("turn-2", "turn-1", "main-1"))

	// Assert.
	ended := requireEvent(t, got, "lifecycle.OnTurnEnded")
	if ended.turn == nil || *ended.turn != "turn-2" || ended.close != wsm.CloseFolded {
		t.Fatalf("turn ended = (%v, %v), want turn-2 folded", ended.turn, ended.close)
	}
}

func TestAFoldedPromptLeavesTheTurnItJoinedInFlight(t *testing.T) {
	// Arrange.
	h, _ := joiningHarness(t)

	// Act.
	h.route(h.main, entryFoldedPrompt("turn-2", "turn-1", "main-1"))

	// Assert.
	if turn := h.w.TurnInFlight(); turn == nil || *turn != "turn-1" {
		t.Fatalf("turn in flight = %v, want turn-1", turn)
	}
}

func TestTheTurnAFoldedPromptJoinedEndsWithNothingBehindIt(t *testing.T) {
	// Arrange.
	h, _ := joiningHarness(t)
	h.route(h.main, entryFoldedPrompt("turn-2", "turn-1", "main-1"))

	// Act.
	endTurn1(h)

	// Assert.
	if turn := h.w.TurnInFlight(); turn != nil {
		t.Fatalf("turn in flight = %v, want none once the joined turn ends", turn)
	}
}

// TestTheTurnAFoldedPromptJoinedEndsTheFootersTurnAndOpensNoOther pins what
// the footer is handed when the folded-into turn ends: that turn's terminal,
// and no turn opened behind it, since the fold ran none of its own (the strip
// then reads idle·done).
func TestTheTurnAFoldedPromptJoinedEndsTheFootersTurnAndOpensNoOther(t *testing.T) {
	// Arrange.
	h, _ := joiningHarness(t)
	h.route(h.main, entryFoldedPrompt("turn-2", "turn-1", "main-1"))

	// Act.
	got := endTurn1(h)

	// Assert.
	terminal := requireEvent(t, got, "footer.OnAgentTerminal")
	if terminal.turn == nil || *terminal.turn != "turn-1" {
		t.Fatalf("footer terminal turn = %v, want turn-1", terminal.turn)
	}
	if _, opened := find(got, "footer.OnTurnOpened"); opened {
		t.Fatalf("routed to %v, want no turn opened on the footer behind a fold", names(got))
	}
}

func TestAnUnfoldedJoiningTurnStandsInFlightWhenTheTurnAheadEnds(t *testing.T) {
	// Arrange.
	h, _ := joiningHarness(t)
	var running *ids.TurnID
	h.lifecycle.onTurnEnded = func() { running = h.w.TurnInFlight() }

	// Act.
	endTurn1(h)

	// Assert: the queue, told of turn-1's end, finds turn-2 running and pops
	// nothing into it.
	if running == nil || *running != "turn-2" {
		t.Fatalf("turn in flight when turn-1's end was handed over = %v, want turn-2", running)
	}
}

func TestTheOldestOfSeveralJoiningTurnsStandsInFlightWhenTheTurnAheadEnds(t *testing.T) {
	// Arrange: the shim runs the joins in the order they were sent.
	h, _ := joiningHarness(t)
	h.w.OnTurnJoining("ws-1", "turn-3")
	var running *ids.TurnID
	h.lifecycle.onTurnEnded = func() { running = h.w.TurnInFlight() }

	// Act.
	endTurn1(h)

	// Assert.
	if running == nil || *running != "turn-2" {
		t.Fatalf("turn in flight when turn-1's end was handed over = %v, want turn-2", running)
	}
}

func TestAJoinFoldedIntoTheOldestJoinAsItsBatchEndsUnrun(t *testing.T) {
	// Arrange: turn-2 ran as its own turn, and the vendor ran turn-3 with it
	// as one prompt batch.
	h, _ := joiningHarness(t)
	h.w.OnTurnJoining("ws-1", "turn-3")
	endTurn1(h)

	// Act.
	got := h.route(h.main, entryFoldedPrompt("turn-3", "turn-2", "main-1"))

	// Assert.
	ended := requireEvent(t, got, "lifecycle.OnTurnEnded")
	if ended.turn == nil || *ended.turn != "turn-3" || ended.close != wsm.CloseFolded {
		t.Fatalf("turn ended = (%v, %v), want turn-3 folded", ended.turn, ended.close)
	}
	if turn := h.w.TurnInFlight(); turn == nil || *turn != "turn-2" {
		t.Fatalf("turn in flight = %v, want turn-2 still running", turn)
	}
}

func TestAFoldedPromptRowServedAgainEndsNothingMore(t *testing.T) {
	// Arrange.
	h, _ := joiningHarness(t)
	h.route(h.main, entryFoldedPrompt("turn-2", "turn-1", "main-1"))

	// Act.
	got := h.route(h.main, entryFoldedPrompt("turn-2", "turn-1", "main-1"))

	// Assert.
	for _, e := range got {
		if e.name() == "lifecycle.OnTurnEnded" {
			t.Fatalf("events = %v, want no second end for a re-served folded row", got)
		}
	}
}

func TestAFoldedPromptRowForATurnNotHeldEndsNothing(t *testing.T) {
	// Arrange.
	h := adoptionHarness(t)
	h.w.OnTurnOpening("ws-1", "turn-1")
	acceptQueuedTurn(h, "turn-1")

	// Act.
	got := h.route(h.main, entryFoldedPrompt("turn-9", "turn-1", "main-1"))

	// Assert.
	for _, e := range got {
		if e.name() == "lifecycle.OnTurnEnded" {
			t.Fatalf("events = %v, want nothing ended for a join this watcher never held", got)
		}
	}
	if !h.hasRecord("info", "daemon.sessionwatcher.turn_folded_unheld") {
		t.Fatal("a folded row naming a turn nobody held must be recorded")
	}
}

func TestAJoiningTurnStandsInFlightAtOnceWhenNoTurnRuns(t *testing.T) {
	// Arrange.
	h := adoptionHarness(t)

	// Act.
	joined := h.w.OnTurnJoining("ws-1", "turn-2")

	// Assert.
	if turn := h.w.TurnInFlight(); !joined || turn == nil || *turn != "turn-2" {
		t.Fatalf("joined = %v, turn in flight = %v; want turn-2 standing", joined, turn)
	}
}

func TestAJoinBehindAVendorStartedTurnIsRefused(t *testing.T) {
	// Arrange.
	h := adoptionHarness(t)
	h.route(h.main, entryVendorPrompt("turn-v", "main-1"))

	// Act.
	joined := h.w.OnTurnJoining("ws-1", "turn-2")

	// Assert.
	if joined {
		t.Fatal("only a turn of the daemon's is joined")
	}
	endAdopted(h)
	if turn := h.w.TurnInFlight(); turn != nil {
		t.Fatalf("turn in flight = %v, want nothing recorded behind the vendor-started turn", turn)
	}
}

func TestAnAcceptedJoiningTurnKeepsWaitingBehindTheTurnAhead(t *testing.T) {
	// Arrange.
	h, _ := joiningHarness(t)

	// Act.
	acceptQueuedTurn(h, "turn-2")

	// Assert.
	if turn := h.w.TurnInFlight(); turn == nil || *turn != "turn-1" {
		t.Fatalf("turn in flight = %v, want turn-1 still running ahead of the accepted join", turn)
	}
}

func TestARefusedJoiningTurnLeavesNothingBehindTheTurnAhead(t *testing.T) {
	// Arrange.
	h, _ := joiningHarness(t)
	h.w.OnTurnOpenFailed("ws-1", "turn-2")

	// Act.
	endTurn1(h)

	// Assert.
	if turn := h.w.TurnInFlight(); turn != nil {
		t.Fatalf("turn in flight = %v, want none: the refused join never waited", turn)
	}
}

func TestAJoiningTurnRefusedAtTheWatchersEdgesIsAnError(t *testing.T) {
	tests := []struct {
		name      string
		ws        ids.WorkspaceID
		turn      ids.TurnID
		operation string
	}{
		{name: "another workspace's turn", ws: "ws-other", turn: "turn-2", operation: "daemon.sessionwatcher.turn_joining_foreign"},
		{name: "a turn with no id", ws: "ws-1", turn: "", operation: "daemon.sessionwatcher.turn_joining_unidentified"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := adoptionHarness(t)
			h.w.OnTurnOpening("ws-1", "turn-1")
			acceptQueuedTurn(h, "turn-1")

			// Act.
			joined := h.w.OnTurnJoining(tt.ws, tt.turn)

			// Assert.
			if joined || !h.hasRecord("error", tt.operation) {
				t.Fatalf("joined = %v, want refused with %s recorded at error", joined, tt.operation)
			}
		})
	}
}

// countName counts the routed sink calls named name.
func countName(have []string, name string) int {
	n := 0
	for _, h := range have {
		if h == name {
			n++
		}
	}
	return n
}

// vendorSessionIDsTold answers the ids the lifecycle sink was told, in order.
func vendorSessionIDsTold(got []event) []string {
	var ids []string
	for _, e := range got {
		if e.name() == "lifecycle.OnVendorSessionID" {
			ids = append(ids, e.detail)
		}
	}
	return ids
}

// A TURN DOES NOT MOVE THE RESUME HANDLE: only a rotation names a new vendor
// conversation, so a turn run to its terminal, however it ended, tells the
// lifecycle sink no vendor session id.
func TestATurnEndedOnItsTerminalTellsNoVendorSessionID(t *testing.T) {
	tests := []struct {
		name  string
		frame *conversationv1.AgentFrame
	}{
		{name: "a success terminal", frame: frameSuccess("main-1", completed())},
		{name: "a failure terminal", frame: &conversationv1.AgentFrame{
			AgentId: agentID("main-1"),
			Result:  &conversationv1.AgentFrame_Failure{Failure: &conversationv1.AgentFailure{}},
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a turn in flight on a named main agent.
			h := newHarness(t, Session{Started: sessionStarted("turn-1")})
			h.w.SetMainAgent(agentID("main-1"))
			h.quiet()

			// Act.
			got := h.route(h.main, entryFrame(tt.frame))

			// Assert.
			requireEvent(t, got, "lifecycle.OnTurnEnded")
			if told := vendorSessionIDsTold(got); len(told) != 0 {
				t.Fatalf("told %v, want no vendor session id for a turn", told)
			}
		})
	}
}

// A ROTATION MOVES THE RESUME HANDLE: the id it names is what a later resume
// must name (2026-09-30: a /clear's new id never reached the record, and a
// restart came up FRESH).
func TestARotationTellsTheLifecycleSinkTheNewResumeHandle(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(identityRotatedUpdate()) })

	// Assert.
	if told := vendorSessionIDsTold(got); len(told) != 1 || told[0] != "vendor-2" {
		t.Fatalf("told %v, want the rotation's new id once", told)
	}
}

// freshAnnouncementsTold answers the ids the lifecycle sink was told were
// fresh, empty conversations, in order.
func freshAnnouncementsTold(got []event) []string {
	var ids []string
	for _, e := range got {
		if e.name() == "lifecycle.OnConversationAnnouncedFresh" {
			ids = append(ids, e.detail)
		}
	}
	return ids
}

// A ROTATION MINTS A CONVERSATION THAT HAS WRITTEN NOTHING: the lifecycle sink
// is told so, after the resume handle, so a shim replaced before the next
// prompt does not read the missing transcript as a loss.
func TestARotationTellsTheLifecycleSinkTheNewConversationIsFresh(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(identityRotatedUpdate()) })

	// Assert.
	if told := freshAnnouncementsTold(got); len(told) != 1 || told[0] != "vendor-2" {
		t.Fatalf("told fresh %v, want the rotation's new id once", told)
	}
}

// A RE-ANNOUNCED START DOES NOT SAY WHETHER ITS ID HAS WRITTEN A TRANSCRIPT,
// so it announces nothing fresh.
func TestAReannouncedStartAnnouncesNoFreshConversation(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	reannounced := &conversationv1.SessionStarted{VendorSessionId: "vendor-rotated-while-unwatched"}

	// Act.
	got := h.routeNow(func(w *watcher) { w.reannouncedLocked(reannounced, 0) })

	// Assert.
	if told := freshAnnouncementsTold(got); len(told) != 0 {
		t.Fatalf("told fresh %v, want nothing", told)
	}
}

// A RE-ANNOUNCED ID THAT SUPERSEDES THE ROTATION'S IS NOT ANNOUNCED FRESH: only
// the id still in force at the flush is, and it is the re-announced one.
func TestARotationSupersededBeforeTheFlushAnnouncesNoFreshConversation(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	reannounced := &conversationv1.SessionStarted{VendorSessionId: "vendor-later"}

	// Act.
	got := h.routeNow(func(w *watcher) {
		w.routeSessionUpdateLocked(identityRotatedUpdate())
		w.reannouncedLocked(reannounced, 0)
	})

	// Assert.
	if told := vendorSessionIDsTold(got); len(told) != 1 || told[0] != "vendor-later" {
		t.Fatalf("told %v, want the later id once", told)
	}
	if told := freshAnnouncementsTold(got); len(told) != 0 {
		t.Fatalf("told fresh %v, want nothing for a superseded rotation", told)
	}
}

// A CLOSE HANDS OFF WORK A ROUTE RECORDED BUT HAD NOT YET DISPATCHED: the
// daemon closes the state client once Close returns, so a dispatch after it
// wrote through a closed database (2026-10-03).
func TestCloseDispatchesARecordedResumeHandleBeforeItReturns(t *testing.T) {
	// Arrange: a rotation recorded under the mutex, its dispatch not yet run.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.w.mu.Lock()
	h.w.routeSessionUpdateLocked(identityRotatedUpdate())
	h.w.mu.Unlock()

	// Act.
	if err := h.w.Close(); err != nil {
		t.Fatalf("Close: %v", err)
	}

	// Assert.
	if told := vendorSessionIDsTold(h.drainNow()); len(told) != 1 || told[0] != "vendor-2" {
		t.Fatalf("told %v by the time Close returned, want the recorded id once", told)
	}
}

func TestAReannouncedStartTellsTheLifecycleSinkItsResumeHandle(t *testing.T) {
	// Arrange: the facts are already held, so only the re-announced id is
	// news -- a rotation that happened while no daemon watched.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	reannounced := &conversationv1.SessionStarted{VendorSessionId: "vendor-rotated-while-unwatched"}

	// Act.
	got := h.routeNow(func(w *watcher) { w.reannouncedLocked(reannounced, 0) })

	// Assert.
	if told := vendorSessionIDsTold(got); len(told) != 1 || told[0] != "vendor-rotated-while-unwatched" {
		t.Fatalf("told %v, want the re-announced id once", told)
	}
}

func TestShowChessBoardToolNameMatchesTheVocabulary(t *testing.T) {
	// Arrange.
	raw, err := os.ReadFile("../../../proto/vocab/agent-repl-tools.json")
	if err != nil {
		t.Fatalf("read the agent-repl tools vocabulary: %v", err)
	}
	var vocab struct {
		Tools []struct {
			Tool      string `json:"tool"`
			Qualified string `json:"qualified"`
		} `json:"tools"`
	}
	if err := json.Unmarshal(raw, &vocab); err != nil {
		t.Fatalf("decode the vocabulary: %v", err)
	}

	// Act.
	var qualified string
	for _, tool := range vocab.Tools {
		if tool.Tool == "show_chess_board" {
			qualified = tool.Qualified
		}
	}

	// Assert.
	if qualified != ShowChessBoardToolName {
		t.Fatalf("vocabulary names %q, the daemon %q", qualified, ShowChessBoardToolName)
	}
}

// TestRouteCacheLapseHandsTheProjectionToTheKeeper covers that a held shim's
// projected lapse reaches the cache keeper as stated.
func TestRouteCacheLapseHandsTheProjectionToTheKeeper(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	update := &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_CacheLapse{CacheLapse: &conversationv1.SessionCacheLapse{
		LapsesAtMs: 1_800_000_000_000,
		AfterLapse: &conversationv1.SessionCacheLapse_Ungated{Ungated: &conversationv1.SessionCacheLapseUngated{}},
	}}}

	// Act.
	got := h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(update) })

	// Assert.
	e := requireEvent(t, got, "cachelapse.OnCacheLapse")
	if e.detail != "1800000000000" {
		t.Fatalf("the keeper was handed %q, want 1800000000000", e.detail)
	}
}

// TestRouteKeepaliveFailedHandsTheAnswerToTheKeeper covers that a keep-alive's
// failed answer reaches the cache keeper as stated.
func TestRouteKeepaliveFailedHandsTheAnswerToTheKeeper(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	update := &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_KeepaliveFailed{KeepaliveFailed: &conversationv1.SessionKeepaliveFailed{
		Detail: "Can't reach the API server (ENOTFOUND)",
	}}}

	// Act.
	got := h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(update) })

	// Assert.
	e := requireEvent(t, got, "cachelapse.OnKeepaliveFailed")
	if e.detail != "Can't reach the API server (ENOTFOUND)" {
		t.Fatalf("the keeper was handed %q, want the failure's detail", e.detail)
	}
}

// TestRouteCommandCatalogHandsOverTheWholeCatalog covers that the table is
// handed the catalog the session stated, every command of it, in order.
func TestRouteCommandCatalogHandsOverTheWholeCatalog(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.routeNow(func(w *watcher) {
		w.routeSessionUpdateLocked(commandCatalogUpdate("merge-queue", "compact", "plugin:skill"))
	})

	// Assert.
	e := requireEvent(t, got, "commands.OnCommandCatalog")
	if e.detail != "merge-queue,compact,plugin:skill" {
		t.Fatalf("the table was handed %q, want merge-queue,compact,plugin:skill", e.detail)
	}
}

// pushActivity is the agent's PushNotification call in its start state, which
// is the one state that reaches the user.
func pushActivity(activityID, message string) *conversationv1.AgentActivity {
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: activityID},
		Item: &conversationv1.AgentActivity_PushNotification{PushNotification: &conversationv1.AgentPushNotification{
			State: &conversationv1.AgentPushNotification_Start{Start: &conversationv1.AgentPushNotificationStart{
				Message:   message,
				StartedAt: &conversationv1.AgentActivityStartedAt{AtMs: 1700000000000},
			}},
		}},
	}
}

// TestAPushNotificationStartRaisesAnAgentAddressedNotification covers the one
// fan-out of the agent addressing an absent user: the pushed message is the
// notification's line.
func TestAPushNotificationStartRaisesAnAgentAddressedNotification(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(pushActivity("act-1", "the build is green")))))

	// Assert.
	note := requireEvent(t, got, "lifecycle.OnNotification").note
	if note.Kind != NotificationAgentAddressed || note.Text != "the build is green" {
		t.Fatalf("notification = %+v, want agent_addressed carrying the pushed message", note)
	}
}

// TestAPushNotificationsLaterStateRaisesNoSecondNotification covers the
// vendor's report on a send already announced: re-raising it would mark the
// workspace twice for one message.
func TestAPushNotificationsLaterStateRaisesNoSecondNotification(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(pushActivity("act-1", "the build is green")))))
	settled := &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: "act-1"},
		Item: &conversationv1.AgentActivity_PushNotification{PushNotification: &conversationv1.AgentPushNotification{
			State: &conversationv1.AgentPushNotification_Success{Success: &conversationv1.AgentPushNotificationSuccess{}},
		}},
	}

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-2", activityUpdate(settled))))

	// Assert.
	if _, ok := find(got, "lifecycle.OnNotification"); ok {
		t.Fatalf("a push notification's later state raised a notification: %v", names(got))
	}
}

// TestRoutingAnEntryRecordsThatItWasRouted pins the DEBUG record that follows
// every routed entry: its arm, its pointer, its turn and whether it was the
// main watch's, so a reader of the log knows each entry's rows are drawn.
func TestRoutingAnEntryRecordsThatItWasRouted(t *testing.T) {
	tests := []struct {
		name        string
		resp        *shimv1.WatchAgentResponse
		wantArm     string
		wantPointer string
	}{
		{name: "a user prompt", resp: entryPrompt("turn-1", "main-1"), wantArm: "user_prompt", wantPointer: "ptr-turn-1"},
		{name: "an agent frame", resp: entryFrameAt(frameUpdate("main-1", activityUpdate(readActivity("act-1"))), "ptr-7"), wantArm: "agent_frame", wantPointer: "ptr-7"},
		{name: "a peer message", resp: entryPeer("peer-1", "main-1", "other"), wantArm: "peer_message", wantPointer: "ptr-peer-1"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("turn-1")})
			h.quiet()

			// Act.
			h.routeNow(func(w *watcher) { w.routeAgentResponseLocked(w.main, tt.resp) })

			// Assert.
			var routed []map[string]any
			for _, r := range h.log.Records() {
				// h.quiet() routed its own sentinel entry; only this one counts.
				if r.Level == "debug" && r.Operation == "daemon.sessionwatcher.entry_routed" && r.Context["pointer"] == tt.wantPointer {
					routed = append(routed, r.Context)
				}
			}
			if len(routed) != 1 || routed[0]["arm"] != tt.wantArm || routed[0]["main"] != true {
				t.Fatalf("entry_routed records = %v, want one main-watch %s record at %s", routed, tt.wantArm, tt.wantPointer)
			}
		})
	}
}

// TestRoutingASessionUpdateRecordsThatItWasRouted pins the DEBUG record that
// follows every routed session update, naming its arm.
func TestRoutingASessionUpdateRecordsThatItWasRouted(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(diagnosticsUpdate()) })

	// Assert.
	var routed []map[string]any
	for _, r := range h.log.Records() {
		if r.Level == "debug" && r.Operation == "daemon.sessionwatcher.session_update_routed" {
			routed = append(routed, r.Context)
		}
	}
	if len(routed) != 1 || routed[0]["arm"] != "diagnostics" {
		t.Fatalf("session_update_routed records = %v, want one naming the diagnostics arm", routed)
	}
}

// TestRouteRollbackSettledHandsTheSettleToTheFeedAlone covers how a
// rollback's restart settled: the feed's withheld rows leave or come back, and
// no other view hears of it.
func TestRouteRollbackSettledHandsTheSettleToTheFeedAlone(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	update := &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_RollbackSettled{RollbackSettled: &conversationv1.SessionRollbackSettled{
		DroppedTurns: []*conversationv1.TurnId{{Value: "t1"}},
		Outcome: &conversationv1.SessionRollbackSettled_ResumedAtCut{
			ResumedAtCut: &conversationv1.SessionRollbackResumedAtCut{}},
	}}}

	// Act.
	got := h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(update) })

	// Assert.
	e := requireEvent(t, got, "feed.OnSessionUpdate")
	if e.detail != "rollback_settled" {
		t.Fatalf("the feed was handed %q, want rollback_settled", e.detail)
	}
	if len(got) != 1 {
		t.Fatalf("events = %+v, want the feed's alone", got)
	}
}

// A JOINING PROMPT AN ASK OVERTOOK (conversation.v1.SessionJoinWithdrawn): the
// vendor gave it back, so its own turn ends unrun as withdrawn.

// joinWithdrawnUpdate states TURN, sent to join INTO, withdrawn.
func joinWithdrawnUpdate(turn, into string) *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_JoinWithdrawn{
		JoinWithdrawn: &conversationv1.SessionJoinWithdrawn{
			Turn: &conversationv1.TurnId{Value: turn},
			Into: &conversationv1.TurnId{Value: into},
		},
	}}
}

func TestAWithdrawnJoinEndsItsJoiningTurnAsWithdrawn(t *testing.T) {
	// Arrange.
	h, _ := joiningHarness(t)

	// Act.
	got := h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(joinWithdrawnUpdate("turn-2", "turn-1")) })

	// Assert.
	ended := requireEvent(t, got, "lifecycle.OnTurnEnded")
	if ended.turn == nil || *ended.turn != "turn-2" || ended.close != wsm.CloseWithdrawn {
		t.Fatalf("turn ended = (%v, %v), want turn-2 withdrawn", ended.turn, ended.close)
	}
}

func TestAWithdrawnJoinLeavesTheTurnItWasToJoinInFlight(t *testing.T) {
	// Arrange.
	h, _ := joiningHarness(t)

	// Act.
	h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(joinWithdrawnUpdate("turn-2", "turn-1")) })

	// Assert.
	if turn := h.w.TurnInFlight(); turn == nil || *turn != "turn-1" {
		t.Fatalf("turn in flight = %v, want turn-1", turn)
	}
}

func TestTheTurnAWithdrawnJoinWasToJoinEndsWithNothingBehindIt(t *testing.T) {
	// Arrange.
	h, _ := joiningHarness(t)
	h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(joinWithdrawnUpdate("turn-2", "turn-1")) })

	// Act.
	endTurn1(h)

	// Assert.
	if turn := h.w.TurnInFlight(); turn != nil {
		t.Fatalf("turn in flight = %v, want none once the joined turn ends", turn)
	}
}

func TestAWithdrawnJoinThatHadStoodInFlightEndsAsTheTurnInFlight(t *testing.T) {
	// Arrange: turn-1 ended first, so turn-2 stands in flight.
	h, _ := joiningHarness(t)
	endTurn1(h)

	// Act.
	got := h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(joinWithdrawnUpdate("turn-2", "turn-1")) })

	// Assert.
	ended := requireEvent(t, got, "lifecycle.OnTurnEnded")
	if ended.turn == nil || *ended.turn != "turn-2" || ended.close != wsm.CloseWithdrawn || h.w.TurnInFlight() != nil {
		t.Fatalf("turn ended = (%v, %v), in flight = %v; want turn-2 withdrawn and nothing in flight", ended.turn, ended.close, h.w.TurnInFlight())
	}
}

func TestAWithdrawalServedAgainEndsNothingMore(t *testing.T) {
	// Arrange.
	h, _ := joiningHarness(t)
	h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(joinWithdrawnUpdate("turn-2", "turn-1")) })

	// Act.
	got := h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(joinWithdrawnUpdate("turn-2", "turn-1")) })

	// Assert.
	if hasEvent(got, "lifecycle.OnTurnEnded") {
		t.Fatalf("events = %+v, want no second end for a withdrawal served again", got)
	}
}

func TestAWithdrawalOfATurnNeverHeldEndsNothing(t *testing.T) {
	// Arrange.
	h, _ := joiningHarness(t)

	// Act.
	got := h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(joinWithdrawnUpdate("turn-9", "turn-1")) })

	// Assert.
	if hasEvent(got, "lifecycle.OnTurnEnded") {
		t.Fatalf("events = %+v, want nothing ended for a turn this watcher never held", got)
	}
	if turn := h.w.TurnInFlight(); turn == nil || *turn != "turn-1" {
		t.Fatalf("turn in flight = %v, want turn-1 untouched", turn)
	}
}

// remoteControlPrompt is the prompt row the shim adopts a claude.ai prompt's
// turn with: a turn no queue delivered, and the words the user typed there.
func remoteControlPrompt(turn, agent, text string) *shimv1.WatchAgentResponse {
	prompt := vendorPrompt(turn, agent)
	prompt.Origin = conversationv1.PromptOrigin_PROMPT_ORIGIN_REMOTE_CONTROL
	prompt.Said = &conversationv1.UserSaid{Content: &conversationv1.UserContent{Blocks: []*conversationv1.UserContentBlock{{
		Block: &conversationv1.UserContentBlock_Text{Text: &conversationv1.TextBlock{Text: text}},
	}}}}
	return &shimv1.WatchAgentResponse{Frame: &shimv1.WatchAgentResponse_Entry{
		Entry: &conversationv1.HistoryEntryAt{
			At:    &conversationv1.HistoryPointer{Value: "ptr-" + turn},
			Entry: &conversationv1.HistoryEntry{Entry: &conversationv1.HistoryEntry_UserPrompt{UserPrompt: prompt}},
		},
	}}
}

func TestARemoteControlPromptStandsItsTurnInFlight(t *testing.T) {
	// Arrange.
	h := adoptionHarness(t)

	// Act.
	h.route(h.main, remoteControlPrompt("turn-r", "main-1", "fix the build"))

	// Assert.
	if turn := h.w.TurnInFlight(); turn == nil || *turn != "turn-r" {
		t.Fatalf("turn in flight = %v, want turn-r", turn)
	}
}

func TestARemoteControlPromptTellsEveryTurnOpenObserver(t *testing.T) {
	// Arrange.
	h := adoptionHarness(t)

	// Act.
	got := h.route(h.main, remoteControlPrompt("turn-r", "main-1", "fix the build"))

	// Assert.
	assertNames(t, got, []string{"footer.OnTurnOpened", "feed.OnTurnOpened", "feed.OnPrompt", "lifecycle.OnTurnAdopted"})
}

func TestARemoteControlAdoptionCarriesItsOriginAndWords(t *testing.T) {
	// Arrange.
	h := adoptionHarness(t)

	// Act.
	got := h.route(h.main, remoteControlPrompt("turn-r", "main-1", "fix the build"))

	// Assert.
	adopted := requireEvent(t, got, "lifecycle.OnTurnAdopted").adopted
	if adopted == nil || adopted.Origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_REMOTE_CONTROL ||
		adopted.Said.GetContent().GetBlocks()[0].GetText().GetText() != "fix the build" {
		t.Fatalf("adopted = %+v, want the remote-control origin and its words", adopted)
	}
}

// A REMOTE PROMPT FOLDED INTO THE RUNNING TURN (2026-11-12): a prompt typed
// on claude.ai while a turn runs is written folded into that turn, and opens
// no turn of its own. Adopting it stood a turn in flight that no terminal
// ever ended, so every later prompt waited behind it.

// remoteControlFolded is TURN's remote-control prompt row, folded into INTO.
func remoteControlFolded(turn, into, agent string) *shimv1.WatchAgentResponse {
	resp := remoteControlPrompt(turn, agent, "and also this")
	resp.GetEntry().GetEntry().GetUserPrompt().FoldedInto = &conversationv1.TurnId{Value: into}
	resp.GetEntry().At = &conversationv1.HistoryPointer{Value: "ptr-folded-" + turn}
	return resp
}

// foldedRemoteHarness stands remote-control turn-r in flight and routes a
// remote prompt, turn-f, folded into it.
func foldedRemoteHarness(t *testing.T) (*harness, []event) {
	t.Helper()
	h := adoptionHarness(t)
	h.route(h.main, remoteControlPrompt("turn-r", "main-1", "fix the build"))
	return h, h.route(h.main, remoteControlFolded("turn-f", "turn-r", "main-1"))
}

func TestARemoteControlPromptFoldedIntoTheRunningTurnLeavesThatTurnInFlight(t *testing.T) {
	// Arrange, Act.
	h, _ := foldedRemoteHarness(t)

	// Assert.
	if turn := h.w.TurnInFlight(); turn == nil || *turn != "turn-r" {
		t.Fatalf("turn in flight = %v, want turn-r", turn)
	}
}

func TestARemoteControlPromptFoldedIntoTheRunningTurnAdoptsNoTurn(t *testing.T) {
	// Arrange, Act.
	_, got := foldedRemoteHarness(t)

	// Assert.
	for _, name := range []string{"lifecycle.OnTurnAdopted", "footer.OnTurnOpened", "feed.OnTurnOpened", "lifecycle.OnTurnEnded"} {
		if hasEvent(got, name) {
			t.Fatalf("events = %+v, want no %s for a folded prompt", got, name)
		}
	}
}

func TestARemoteControlPromptFoldedIntoTheRunningTurnIsStillDrawn(t *testing.T) {
	// Arrange, Act.
	_, got := foldedRemoteHarness(t)

	// Assert.
	requireEvent(t, got, "feed.OnPrompt")
}

func TestTheTurnARemoteControlPromptFoldedIntoEndsWithNothingLeftInFlight(t *testing.T) {
	// Arrange.
	h, _ := foldedRemoteHarness(t)

	// Act.
	h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-r-end", "turn-r"))

	// Assert.
	if turn := h.w.TurnInFlight(); turn != nil {
		t.Fatalf("turn in flight = %v, want none once turn-r ended", *turn)
	}
}

func TestARemoteControlPromptFoldedIntoTheRunningTurnIsRecorded(t *testing.T) {
	// Arrange, Act.
	h, _ := foldedRemoteHarness(t)

	// Assert.
	if !h.hasRecord("debug", "daemon.sessionwatcher.adopted_prompt_folded") {
		t.Fatal("the folded remote prompt has no debug record")
	}
}

func TestAVendorStartedAdoptionCarriesItsOrigin(t *testing.T) {
	// Arrange.
	h := adoptionHarness(t)

	// Act.
	got := h.route(h.main, entryVendorPrompt("turn-v", "main-1"))

	// Assert.
	adopted := requireEvent(t, got, "lifecycle.OnTurnAdopted").adopted
	if adopted == nil || adopted.Origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_VENDOR_STARTED || adopted.Said != nil {
		t.Fatalf("adopted = %+v, want the vendor-started origin and no words", adopted)
	}
}

// retryStated is a vendor-error retry statement whose arm is STATED, nil for none.
func retryStated(stated any) *conversationv1.SessionUpdate {
	retry := &conversationv1.SessionVendorErrorRetry{}
	switch arm := stated.(type) {
	case *conversationv1.SessionVendorErrorRetryScheduled:
		retry.Stated = &conversationv1.SessionVendorErrorRetry_Scheduled{Scheduled: arm}
	case *conversationv1.SessionVendorErrorRetryAwaitingNetwork:
		retry.Stated = &conversationv1.SessionVendorErrorRetry_AwaitingNetwork{AwaitingNetwork: arm}
	case *conversationv1.SessionVendorErrorRetryAttempting:
		retry.Stated = &conversationv1.SessionVendorErrorRetry_Attempting{Attempting: arm}
	}
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_VendorErrorRetry{VendorErrorRetry: retry}}
}

func TestRetryOwedFollowsTheLatestVendorErrorRetryStatement(t *testing.T) {
	tests := []struct {
		name    string
		updates []*conversationv1.SessionUpdate
		want    bool
	}{
		{name: "no statement owes no retry", want: false},
		{
			name:    "a scheduled retry is owed",
			updates: []*conversationv1.SessionUpdate{retryStated(&conversationv1.SessionVendorErrorRetryScheduled{Attempt: 1})},
			want:    true,
		},
		{
			name:    "a retry waiting for the network is owed",
			updates: []*conversationv1.SessionUpdate{retryStated(&conversationv1.SessionVendorErrorRetryAwaitingNetwork{Attempt: 1})},
			want:    true,
		},
		{
			name:    "a retry being made is carried by its own turn, so none is owed",
			updates: []*conversationv1.SessionUpdate{retryStated(&conversationv1.SessionVendorErrorRetryAttempting{Attempt: 1})},
			want:    false,
		},
		{
			name: "a statement of none after a scheduled retry owes nothing",
			updates: []*conversationv1.SessionUpdate{
				retryStated(&conversationv1.SessionVendorErrorRetryScheduled{Attempt: 1}),
				retryStated(nil),
			},
			want: false,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()

			// Act.
			for _, update := range tt.updates {
				h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(update) })
			}

			// Assert.
			if got := h.w.RetryOwed(); got != tt.want {
				t.Fatalf("RetryOwed = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestLogUnmodeledRecordsAGapOncePerUnitAndNoGapForAToolNotOffered(t *testing.T) {
	cases := []struct {
		name      string
		unmodeled *conversationv1.AgentUnmodeled
		level     string
		message   string
	}{
		{name: "a call to a tool the schema does not model warns at its start",
			unmodeled: &conversationv1.AgentUnmodeled{Result: &conversationv1.AgentUnmodeled_Start{Start: &conversationv1.AgentUnmodeledStart{ToolName: "StructuredOutput"}}},
			level:     "warn", message: "an activity the schema does not model"},
		{name: "a call to a tool the session does not offer is recorded at info",
			unmodeled: &conversationv1.AgentUnmodeled{Result: &conversationv1.AgentUnmodeled_Start{Start: &conversationv1.AgentUnmodeledStart{ToolName: "bash", NotOffered: true}}},
			level:     "info", message: "the agent called a tool the session does not offer; the vendor refuses it"},
		{name: "a later frame of the unit is recorded at debug",
			unmodeled: &conversationv1.AgentUnmodeled{Result: &conversationv1.AgentUnmodeled_Failure{Failure: &conversationv1.AgentUnmodeledFailure{ToolName: "bash"}}},
			level:     "debug", message: "a later frame of an activity the schema does not model"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			log := dlog.NewTestLogger()

			// Act.
			logUnmodeled(log, &conversationv1.AgentId{Value: "a1"}, tc.unmodeled)

			// Assert.
			records := log.Records()
			if len(records) != 1 || records[0].Level != tc.level || records[0].Message != tc.message {
				t.Fatalf("records = %+v, want one %s %q", records, tc.level, tc.message)
			}
		})
	}
}

// spawnUpdateActivity is a spawn's running update stamped with CONTRACT, naming
// CREATED as its created agent ("" names none).
func spawnUpdateActivity(activityID, created string, contract conversationv1.AgentActivityContract) *conversationv1.AgentActivity {
	update := &conversationv1.AgentSubagentUpdate{}
	if created != "" {
		update.CreatedAgentId = agentID(created)
	}
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: activityID},
		Contract:   contract,
		Item: &conversationv1.AgentActivity_Subagent{Subagent: &conversationv1.AgentSubagent{
			Result: &conversationv1.AgentSubagent_Update{Update: update},
		}},
	}
}

// A RUNNING SPAWN'S UPDATE STANDS FOR ITS START ON AN OPENING PAGE: the update
// upserts the start's row, so a page served while the child runs carries no
// start. Each case is one update the page carries and the watch it owes.
func TestOpeningPageRunningSpawnUpdateWatch(t *testing.T) {
	const revision4 = conversationv1.AgentActivityContract_AGENT_ACTIVITY_CONTRACT_SUBAGENT_UPDATE_NAMES_ITS_AGENT
	const revision3 = conversationv1.AgentActivityContract_AGENT_ACTIVITY_CONTRACT_MONITOR_FAILURE_RESTATES_ITS_CALL
	cases := []struct {
		name      string
		act       *conversationv1.AgentActivity
		wantWatch string
		wantLevel string
		wantOp    string
	}{
		{name: "a revision-4 update opens its child's watch", act: spawnUpdateActivity("spawn-1", "sub-1", revision4), wantWatch: "sub-1"},
		{name: "a revision-3 update naming no agent is old data and opens nothing", act: spawnUpdateActivity("spawn-1", "", revision3), wantLevel: "info", wantOp: "daemon.sessionwatcher.page_spawn_predates_contract"},
		{name: "a revision-4 update naming no agent is a producer defect", act: spawnUpdateActivity("spawn-1", "", revision4), wantLevel: "error", wantOp: "daemon.sessionwatcher.subagent_unaddressable"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()

			// Act.
			h.route(h.main, pageFrame(frameEntryAt("ptr-1", frameUpdate("main-1", activityUpdate(tc.act)))))
			h.quiet()

			// Assert.
			if tc.wantWatch == "" {
				h.client.NoAgentOpen(t)
				if !h.hasRecord(tc.wantLevel, tc.wantOp) {
					t.Fatalf("records = %+v, want %s %s", h.log.Records(), tc.wantLevel, tc.wantOp)
				}
				return
			}
			open := h.client.NextAgentOpen(t)
			if open.Req.GetTarget().GetValue() != tc.wantWatch {
				t.Fatalf("the opening page opened a watch on %q, want %q", open.Req.GetTarget().GetValue(), tc.wantWatch)
			}
		})
	}
}

// SpawnCreatedAgent reads the created agent off every arm that names one, so
// each consumer learns it from the same frames.
func TestSpawnCreatedAgent(t *testing.T) {
	created := agentID("sub-1")
	cases := []struct {
		name  string
		spawn *conversationv1.AgentSubagent
		want  string
	}{
		{name: "a start", spawn: &conversationv1.AgentSubagent{Result: &conversationv1.AgentSubagent_Start{Start: &conversationv1.AgentSubagentStart{CreatedAgentId: created}}}, want: "sub-1"},
		{name: "a running update", spawn: &conversationv1.AgentSubagent{Result: &conversationv1.AgentSubagent_Update{Update: &conversationv1.AgentSubagentUpdate{CreatedAgentId: created}}}, want: "sub-1"},
		{name: "a success", spawn: &conversationv1.AgentSubagent{Result: &conversationv1.AgentSubagent_Success{Success: &conversationv1.AgentSubagentSuccess{CreatedAgentId: created}}}, want: "sub-1"},
		{name: "a failure", spawn: &conversationv1.AgentSubagent{Result: &conversationv1.AgentSubagent_Failure{Failure: &conversationv1.AgentSubagentFailure{CreatedAgentId: created}}}, want: "sub-1"},
		{name: "an update from before revision 4", spawn: &conversationv1.AgentSubagent{Result: &conversationv1.AgentSubagent_Update{Update: &conversationv1.AgentSubagentUpdate{}}}, want: ""},
		{name: "no arm", spawn: &conversationv1.AgentSubagent{}, want: ""},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := SpawnCreatedAgent(tc.spawn).GetValue()

			// Assert.
			if got != tc.want {
				t.Fatalf("SpawnCreatedAgent = %q, want %q", got, tc.want)
			}
		})
	}
}
