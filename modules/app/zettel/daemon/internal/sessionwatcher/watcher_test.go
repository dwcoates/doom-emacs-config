package sessionwatcher

import (
	"context"
	"errors"
	"fmt"
	"io"
	"reflect"
	"slices"
	"strings"
	"sync"
	"testing"
	"time"
	"zettel/daemon/internal/sessionwatcher/watchtest"

	"connectrpc.com/connect"

	conversationv1 "zettel/proto/conversation/v1"
	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/lockwatch"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/wsm"
)

func TestWatcherStateTransitionsRecordTheirBeforeAndAfter(t *testing.T) {
	tests := []struct {
		name      string
		operation string
		state     string
		before    any
		after     any
		legacyKey string
		legacy    any
		act       func(*harness)
	}{
		{
			name: "the main agent is named", operation: "daemon.sessionwatcher.main_agent",
			state: "main_agent", before: "", after: "main-9", legacyKey: "agent_id", legacy: "main-9",
			act: func(h *harness) { h.w.SetMainAgent(agentID("main-9")) },
		},
		{
			name: "a turn enters flight", operation: "daemon.sessionwatcher.turn_opening",
			state: "turn_in_flight", before: "", after: "turn-9", legacyKey: "turn_id", legacy: "turn-9",
			act: func(h *harness) { h.w.OnTurnOpening("ws-1", "turn-9") },
		},
		{
			name: "a refused turn leaves flight", operation: "daemon.sessionwatcher.turn_open_failed",
			state: "turn_in_flight", before: "turn-9", after: "", legacyKey: "turn_id", legacy: "turn-9",
			act: func(h *harness) {
				h.w.OnTurnOpening("ws-1", "turn-9")
				h.w.OnTurnOpenFailed("ws-1", "turn-9")
			},
		},
		{
			name: "the session-ending latch rises", operation: "daemon.sessionwatcher.state_transition",
			state: "session_ended", before: false, after: true,
			act: func(h *harness) { h.w.SessionEnding("test shutdown") },
		},
		{
			name: "the connected link starts redialing", operation: "daemon.sessionwatcher.state_transition",
			state: "link", before: int(shimclient.LinkConnected), after: int(shimclient.LinkRedialing),
			act: func(h *harness) {
				h.w.mu.Lock()
				h.w.setLinkLocked(shimclient.LinkRedialing)
				h.w.mu.Unlock()
			},
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			beforeRecords := len(h.log.Records())

			// Act.
			tt.act(h)

			// Assert.
			for _, record := range h.log.Records()[beforeRecords:] {
				if record.Level == "debug" && record.Operation == tt.operation && record.Context["state"] == tt.state &&
					reflect.DeepEqual(record.Context["before"], tt.before) && reflect.DeepEqual(record.Context["after"], tt.after) &&
					(tt.legacyKey == "" || reflect.DeepEqual(record.Context[tt.legacyKey], tt.legacy)) {
					return
				}
			}
			t.Fatalf("records = %+v, want %s state %s before=%v after=%v %s=%v", h.log.Records()[beforeRecords:], tt.operation, tt.state, tt.before, tt.after, tt.legacyKey, tt.legacy)
		})
	}
}

// TestStartOpensTheSessionAndMainWatches covers the opening: WatchSession goes
// up immediately and the main agent's watch is addressed by an UNSET target,
// which the shim resolves to the session's prompt thread.
func TestStartOpensTheSessionAndMainWatches(t *testing.T) {
	// Arrange / Act.
	h := newHarness(t, Session{Started: sessionStarted("")})

	// Assert.
	if h.session == nil {
		t.Fatal("WatchSession was not opened")
	}
	if h.mainReq.Target != nil {
		t.Fatalf("the main watch was addressed to %q, want an unset target", h.mainReq.GetTarget().GetValue())
	}
	if !h.hasRecord("info", "daemon.sessionwatcher.start") {
		t.Fatal("the watch-fleet bring-up has no info lifecycle record")
	}
}

// TestStartOpensTailOnlyWhenNothingIsHeld covers ruling 2 of feed paging on
// demand: a watch of an agent the daemon holds nothing of replays no history.
func TestStartOpensTailOnlyWhenNothingIsHeld(t *testing.T) {
	// Arrange / Act.
	h := newHarness(t, Session{Started: sessionStarted("")})

	// Assert.
	if h.mainReq.GetTailOnly() == nil {
		t.Fatalf("the main watch opened with %v, want tail_only", h.mainReq.GetOpening())
	}
}

// TestStartCatchesUpFromThePersistedPointer covers the caller's persisted
// mark: passing it is what makes the opening page a catch-up of what was
// written after what the daemon already holds.
func TestStartCatchesUpFromThePersistedPointer(t *testing.T) {
	// Arrange / Act.
	h := newHarness(t, Session{
		Started: sessionStarted(""),
		Opening: ResumeFrom(Pointers{Main: &conversationv1.HistoryPointer{Value: "ptr-main"}}),
	})

	// Assert.
	if h.mainReq.GetKnownThrough().GetValue() != "ptr-main" {
		t.Fatalf("known_through = %q, want ptr-main", h.mainReq.GetKnownThrough().GetValue())
	}
}

// TestStartOpensOneWatchPerLiveWorkKind covers the opening LEVEL: a daemon
// that restarted was not there for the announcements, so it is told the
// membership once and opens the matching stream for each item by kind.
func TestStartOpensOneWatchPerLiveWorkKind(t *testing.T) {
	tests := []struct {
		name       string
		item       *conversationv1.AgentDetachedWork
		wantAgent  string
		wantShell  bool
		wantLive   LiveWorkSet
		wantKicked bool
	}{
		{
			name:      "a detached subagent is watched on its created agent id",
			item:      createdWork("w-1", subagentWork("sub-1")),
			wantAgent: "sub-1",
			wantLive:  LiveWorkSet{Agents: []*conversationv1.AgentId{agentID("sub-1")}},
		},
		{
			name:      "a detached shell is watched by its handle",
			item:      createdWork("w-1", bashWork()),
			wantShell: true,
			wantLive:  LiveWorkSet{Shells: []*conversationv1.DetachedWorkId{workID("w-1")}},
		},
		{
			name:     "a monitor is live with no stream at all",
			item:     createdWork("w-1", monitorWork()),
			wantLive: LiveWorkSet{Monitors: []*conversationv1.DetachedWorkId{workID("w-1")}},
		},
		{
			name:       "a workflow is kicked, never watched and never live",
			item:       createdWork("w-1", workflowWork()),
			wantLive:   LiveWorkSet{},
			wantKicked: true,
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange / Act.
			h := newHarness(t, Session{Started: sessionStarted("", tt.item)})

			// Assert.
			if tt.wantAgent != "" {
				open := h.client.NextAgentOpen(t)
				if open.Req.GetTarget().GetValue() != tt.wantAgent {
					t.Fatalf("watched %q, want %q", open.Req.GetTarget().GetValue(), tt.wantAgent)
				}
			} else {
				h.client.NoAgentOpen(t)
			}
			if tt.wantShell {
				h.client.NextBashOpen(t)
			} else {
				h.client.NoBashOpen(t)
			}
			assertLiveWork(t, h.w.LiveWork(), tt.wantLive)
			if tt.wantKicked && !h.hasRecord("info", "daemon.sessionwatcher.workflow_kicked") {
				t.Fatal("a workflow was not recorded as kicked")
			}
		})
	}
}

// TestDetachedAnnouncementOpensExactlyOneWatch covers the eager leg: the
// announcement opens the watch, and a REPEATED announcement (a re-announcement
// after a restart states the original instant again) must not open a second.
func TestDetachedAnnouncementOpensExactlyOneWatch(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	announcement := createdWork("w-1", subagentWork("sub-1"))

	// Act.
	h.route(h.main, entryFrame(frameDetached("main-1", announcement)))
	h.client.NextAgentOpen(t)
	h.route(h.main, entryFrame(frameDetached("main-1", announcement)))

	// Assert.
	h.client.NoAgentOpen(t)
	assertLiveWork(t, h.w.LiveWork(), LiveWorkSet{Agents: []*conversationv1.AgentId{agentID("sub-1")}})
}

// TestDetachedOriginTakesItsKindFromTheAnnouncement covers the `detached`
// origin, which names only the in-turn unit the work used to be: the kind, and
// a subagent's agent, are the ANNOUNCEMENT's, whatever that unit was.
func TestDetachedOriginTakesItsKindFromTheAnnouncement(t *testing.T) {
	tests := []struct {
		name      string
		activity  *conversationv1.AgentActivity
		kind      *conversationv1.DetachedWorkKind
		wantAgent string
		wantShell bool
	}{
		{
			name:      "an Agent spawn unit opens its created agent's watch",
			activity:  subagentActivity("act-1", "sub-1"),
			kind:      subagentKind("sub-1"),
			wantAgent: "sub-1",
		},
		{
			name:      "a shell unit opens a bash watch",
			activity:  bashActivity("act-1"),
			kind:      bashKind(),
			wantShell: true,
		},
		{
			name:      "a SendMessage unit opens the resumed agent's watch",
			activity:  sendMessageActivity("act-1"),
			kind:      subagentKind("sub-1"),
			wantAgent: "sub-1",
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()
			h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(tt.activity))))

			// Act.
			h.route(h.main, entryFrame(frameDetached("main-1", detachedWork("w-1", "act-1", tt.kind))))

			// Assert.
			if tt.wantAgent != "" {
				open := h.client.NextAgentOpen(t)
				if open.Req.GetTarget().GetValue() != tt.wantAgent {
					t.Fatalf("watched %q, want %q", open.Req.GetTarget().GetValue(), tt.wantAgent)
				}
			}
			if tt.wantShell {
				open := h.client.NextBashOpen(t)
				if open.Work.GetValue() != "w-1" {
					t.Fatalf("watched shell %q, want w-1", open.Work.GetValue())
				}
			}
		})
	}
}

// TestASubagentResumedBySendMessageIsLiveWork covers the 2026-09-27 defect: a
// subagent resumed through SendMessage is announced as detached from the SEND,
// and it enters the live set under the agent the announcement names, which is
// what the footer is handed.
func TestASubagentResumedBySendMessageIsLiveWork(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(sendMessageActivity("send-1")))))

	// Act.
	events := h.route(h.main, entryFrame(frameDetached("main-1", detachedWork("w-send", "send-1", subagentKind("spawn-1")))))

	// Assert.
	h.client.NextAgentOpen(t)
	assertLiveWork(t, h.w.LiveWork(), LiveWorkSet{Agents: []*conversationv1.AgentId{agentID("spawn-1")}})
	if got, ok := lastFooterLiveWork(events); !ok || len(got.Agents) != 1 || got.Agents[0].GetValue() != "spawn-1" {
		t.Fatalf("the footer was handed %+v, want the resumed agent spawn-1", got)
	}
}

// TestAnAgentDetachedFromAnUnseenUnitIsLiveWork covers work whose unit this
// watcher never saw (a restored session): the announcement alone names its
// kind and agent, so it enters the live set and is handed to the footer.
func TestAnAgentDetachedFromAnUnseenUnitIsLiveWork(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	events := h.route(h.main, entryFrame(frameDetached("main-1", detachedWork("w-1", "never-seen", subagentKind("sub-1")))))

	// Assert.
	h.client.NextAgentOpen(t)
	assertLiveWork(t, h.w.LiveWork(), LiveWorkSet{Agents: []*conversationv1.AgentId{agentID("sub-1")}})
	if got, ok := lastFooterLiveWork(events); !ok || len(got.Agents) != 1 || got.Agents[0].GetValue() != "sub-1" {
		t.Fatalf("the footer was handed %+v, want sub-1", got)
	}
}

// TestAnUnseenUnitsTerminalRetiresItsWork covers the join the announcement
// records for a unit this watcher never saw: the unit's own terminal, arriving
// later on the spawning agent's book, still retires the work.
func TestAnUnseenUnitsTerminalRetiresItsWork(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.route(h.main, entryFrame(frameDetached("main-1", detachedWork("w-1", "never-seen", subagentKind("sub-1")))))
	h.client.NextAgentOpen(t)

	// Act.
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(settledSubagentActivity("never-seen", false)))))

	// Assert.
	if !h.w.LiveWork().Empty() {
		t.Fatalf("the settled work is still live: %+v", h.w.LiveWork())
	}
}

// TestARestoredDetachedItemWithNoKindIsRefusedAtStart covers the opening
// level's own malformed item: a restored detached item that states no kind is
// recorded at ERROR and skipped, opening no watch and reaching no view.
func TestARestoredDetachedItemWithNoKindIsRefusedAtStart(t *testing.T) {
	// Arrange / Act.
	h := newHarness(t, Session{Started: sessionStarted("", detachedWork("restored-detached-1", "some-earlier-activity", nil))})

	// Assert.
	if !h.hasRecord("error", "daemon.sessionwatcher.detached_kind_unknown") {
		t.Fatal("the kindless restored item was not recorded at ERROR")
	}
	if !h.w.LiveWork().Empty() {
		t.Fatalf("live work = %+v, want the item skipped", h.w.LiveWork())
	}
	h.client.NoAgentOpen(t)
	h.client.NoBashOpen(t)
	if hasEvent(h.rec.drain(), "feed.OnStandingWork") {
		t.Fatal("the kindless restored item reached the feed as standing work")
	}
}

// TestAMalformedAnnouncementIsRefused covers the refusals: an announcement
// the watcher cannot route is recorded at ERROR, opens nothing, reaches no
// view, and leaves the live set as it was.
func TestAMalformedAnnouncementIsRefused(t *testing.T) {
	tests := []struct {
		name      string
		work      *conversationv1.AgentDetachedWork
		operation string
	}{
		{
			name:      "a detached announcement with no kind",
			work:      detachedWork("w-1", "act-1", nil),
			operation: "daemon.sessionwatcher.detached_kind_unknown",
		},
		{
			name:      "a created announcement with no kind",
			work:      withKind(createdWork("w-1", bashWork()), nil),
			operation: "daemon.sessionwatcher.detached_kind_unknown",
		},
		{
			name:      "a subagent kind naming neither an agent nor a handle",
			work:      detachedWork("", "act-1", subagentKind("")),
			operation: "daemon.sessionwatcher.detached_subagent_unaddressable",
		},
		{
			name:      "a created description of a different kind",
			work:      withKind(createdWork("w-1", bashWork()), monitorKind()),
			operation: "daemon.sessionwatcher.detached_kind_conflict",
		},
		{
			name:      "a created spawn of a different agent",
			work:      withKind(createdWork("w-1", subagentWork("sub-1")), subagentKind("sub-2")),
			operation: "daemon.sessionwatcher.detached_kind_conflict",
		},
		{
			name:      "a created spawn whose commission disagrees with its start",
			work:      withKind(createdWork("w-1", subagentWork("sub-1")), commissionedKind("sub-1", "not what the start says")),
			operation: "daemon.sessionwatcher.detached_commission_conflict",
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()
			h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(subagentActivity("act-1", "sub-1")))))
			h.client.NextAgentOpen(t)
			before := h.w.LiveWork()

			// Act.
			events := h.route(h.main, entryFrame(frameDetached("main-1", tt.work)))

			// Assert.
			h.client.NoAgentOpen(t)
			h.client.NoBashOpen(t)
			assertLiveWork(t, h.w.LiveWork(), before)
			if !h.hasRecord("error", tt.operation) {
				t.Fatalf("records = %+v, want an ERROR %s", h.log.Records(), tt.operation)
			}
			for _, e := range events {
				if e.method == "OnDetachedWork" {
					t.Fatalf("the refused announcement reached the %s", e.sink)
				}
			}
		})
	}
}

// A COMMISSION THAT RESTATES ITS START is the ordinary created announcement,
// and is admitted like any other.
func TestACreatedSpawnWhoseCommissionAgreesIsAdmitted(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	work := subagentWork("sub-1")
	description := "fix the shim"
	work.GetSubagent().GetStart().Prompt = &conversationv1.AgentSubagentPrompt{Text: "go", Description: &description}
	kind := commissionedKind("sub-1", description)

	// Act.
	h.route(h.main, entryFrame(frameDetached("main-1", withKind(createdWork("w-1", work), kind))))

	// Assert.
	h.client.NextAgentOpen(t)
	assertLiveWork(t, h.w.LiveWork(), LiveWorkSet{Agents: []*conversationv1.AgentId{agentID("sub-1")}})
}

// TestAgentTerminalReapsItsWatch covers the reap: the open set IS the live
// set, so a subagent's terminal has to close its watch and leave the set.
func TestAgentTerminalReapsItsWatch(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", subagentWork("sub-1")))})
	open := h.client.NextAgentOpen(t)
	h.quiet()

	// Act.
	h.routeReaping(open.Stream, entryFrame(frameSuccess("sub-1", completed())))

	// Assert.
	if !h.w.LiveWork().Empty() {
		t.Fatalf("the reaped subagent is still live: %+v", h.w.LiveWork())
	}
}

// TestBashTerminalReapsItsWatch covers the same for a detached shell, whose
// terminal is the bash unit's own success arm.
func TestBashTerminalReapsItsWatch(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", bashWork()))})
	h.client.NextBashOpen(t)
	h.quiet()
	entry := h.shellWatchFor("w-1")

	// Act.
	h.routeNow(func(w *watcher) {
		w.routeBashLocked(entry, &conversationv1.AgentBash{
			Result: &conversationv1.AgentBash_Success{Success: &conversationv1.AgentBashSuccess{}},
		})
	})

	// Assert.
	if !h.w.LiveWork().Empty() {
		t.Fatalf("the reaped shell is still live: %+v", h.w.LiveWork())
	}
}

// TestMonitorIsRetiredByItsOwnTerminal covers the one live item with no
// stream: a monitor can only be retired by its activity's terminal arm.
func TestMonitorIsRetiredByItsOwnTerminal(t *testing.T) {
	// Arrange: the monitor detaches from a unit, which is what ties the
	// handle to the activity that will end it.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(monitorActivity("act-1", false)))))
	h.route(h.main, entryFrame(frameDetached("main-1", detachedWork("w-1", "act-1", monitorKind()))))
	if h.w.LiveWork().Empty() {
		t.Fatal("the announced monitor was not live")
	}

	// Act.
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(monitorActivity("act-1", true)))))

	// Assert.
	if !h.w.LiveWork().Empty() {
		t.Fatalf("the ended monitor is still live: %+v", h.w.LiveWork())
	}
}

// TestACreatedMonitorIsRetiredByItsEndedFrame covers the re-adopted monitor:
// it was never announced on this watch, so nothing ties an activity to its
// handle — but DetachedWorkId.value IS the unit's AgentActivityId.value, so
// the monitor's own ended frame retires it.
func TestACreatedMonitorIsRetiredByItsEndedFrame(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("act-1", monitorWork()))})
	h.quiet()
	if h.w.LiveWork().Empty() {
		t.Fatal("the re-adopted monitor was not live")
	}

	// Act.
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(monitorActivity("act-1", true)))))

	// Assert.
	if !h.w.LiveWork().Empty() {
		t.Fatalf("the ended monitor is still live: %+v", h.w.LiveWork())
	}
}

// TestACreatedMonitorIsRetiredByItsFailureFrame covers the other terminal arm:
// a watch that could not be armed is over, so it leaves the live set too.
func TestACreatedMonitorIsRetiredByItsFailureFrame(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("act-1", monitorWork()))})
	h.quiet()
	if h.w.LiveWork().Empty() {
		t.Fatal("the re-adopted monitor was not live")
	}

	// Act.
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(monitorFailedActivity("act-1")))))

	// Assert.
	if !h.w.LiveWork().Empty() {
		t.Fatalf("the failed monitor is still live: %+v", h.w.LiveWork())
	}
}

// TestTheRosterHearsTheEmptiedLiveWorkSet covers the roster's half of the
// live-work seam: the set the watcher republishes when the last detached item
// is reaped reaches the sidebar, which is what retires `idle_async`.
func TestTheRosterHearsTheEmptiedLiveWorkSet(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("act-1", monitorWork()))})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(monitorFailedActivity("act-1")))))

	// Assert.
	e := requireEvent(t, got, "sidebar.OnLiveWorkChanged")
	if e.live == nil || !e.live.Empty() {
		t.Fatalf("the roster was told %+v, want an empty live-work set", e.live)
	}
}

// TestTheFooterHearsTheEmptiedLiveWorkSet covers the FOOTER's half of the same
// seam. The strip's `background` arm and the roster's `idle_async` arm are two
// renderings of one fact, so the set that retires one must reach the other: a
// footer told nothing decided liveness from its own frame ledger, and reported
// a background task for work that had ended.
func TestTheFooterHearsTheEmptiedLiveWorkSet(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("act-1", monitorWork()))})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(monitorFailedActivity("act-1")))))

	// Assert.
	e := requireEvent(t, got, "footer.OnLiveWorkChanged")
	if e.live == nil || !e.live.Empty() {
		t.Fatalf("the footer was told %+v, want an empty live-work set", e.live)
	}
}

// TestTheFooterHearsAnAdoptedItemWithNoAnnouncer pins the premise the footer's
// launch focus rests on: an item the session says is ALREADY live reaches the
// footer with no announcing agent, and before the set that lists it, so the
// footer can tell an adoption from a launch.
func TestTheFooterHearsAnAdoptedItemWithNoAnnouncer(t *testing.T) {
	// Arrange / Act: the watcher starts on a session with one live shell.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", bashWork()))})
	h.client.NextBashOpen(t)

	// Assert.
	got := h.rec.drain()
	announced, ok := find(got, "footer.OnDetachedWork")
	if !ok {
		t.Fatalf("the footer never heard the adopted item; saw %v", names(got))
	}
	if announced.agent != "" {
		t.Fatalf("the adopted item reached the footer announced by %q, want no announcer", announced.agent)
	}
	for _, e := range got {
		if e.name() == "footer.OnDetachedWork" {
			break
		}
		if e.name() == "footer.OnLiveWorkChanged" && e.live != nil && len(e.live.Shells) > 0 {
			t.Fatalf("the footer was handed a set listing the adopted item before its announcement; saw %v", names(got))
		}
	}
}

// TestTheFeedHearsAnAdoptedItemAsStandingWork pins that an item the session
// says is ALREADY live reaches the feed as standing work, never as a stream's
// news: its spawning call was made before the attach, and the feed must not
// report a call it never draws as one that failed to.
func TestTheFeedHearsAnAdoptedItemAsStandingWork(t *testing.T) {
	// Arrange / Act: the watcher starts on a session with one live shell.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", bashWork()))})
	h.client.NextBashOpen(t)

	// Assert.
	got := h.rec.drain()
	standing, ok := find(got, "feed.OnStandingWork")
	if !ok || standing.detail != "w-1" {
		t.Fatalf("the feed was not told w-1 is standing work; saw %v", names(got))
	}
	if _, news := find(got, "feed.OnDetachedWork"); news {
		t.Fatalf("the adopted item also reached the feed as a stream's announcement; saw %v", names(got))
	}
}

// TestAStreamsAnnouncementReachesTheFeedAsNews is the other side: work
// announced on an agent's stream is news, and reaches the feed as such.
func TestAStreamsAnnouncementReachesTheFeedAsNews(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	got := h.route(h.main, entryFrame(frameDetached("main-1", createdWork("w-1", bashWork()))))

	// Assert.
	if _, ok := find(got, "feed.OnDetachedWork"); !ok {
		t.Fatalf("the stream's announcement never reached the feed; saw %v", names(got))
	}
	if _, standing := find(got, "feed.OnStandingWork"); standing {
		t.Fatalf("a stream's announcement reached the feed as standing work; saw %v", names(got))
	}
}

// TestBothViewSinksHearOneLiveWorkSet is the fan-out itself: the roster and the
// footer are handed the SAME value on the same edge, which is what makes a
// disagreement between the two surfaces unrepresentable.
func TestBothViewSinksHearOneLiveWorkSet(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act: one detached item is announced.
	got := h.route(h.main, entryFrame(frameDetached("main-1", createdWork("w-1", monitorWork()))))

	// Assert.
	roster := requireEvent(t, got, "sidebar.OnLiveWorkChanged")
	footer := requireEvent(t, got, "footer.OnLiveWorkChanged")
	if roster.live == nil || footer.live == nil {
		t.Fatalf("a view sink was handed no set: roster %+v, footer %+v", roster.live, footer.live)
	}
	assertLiveWork(t, *roster.live, *footer.live)
}

// TestTheFeedHearsTheLiveWorkSetTheFooterHears covers the feed's half of the
// fan-out: a detached shell's bubble settles when its run leaves the set, so
// the feed must be handed the same value the footer is.
func TestTheFeedHearsTheLiveWorkSetTheFooterHears(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act: one detached item is announced.
	got := h.route(h.main, entryFrame(frameDetached("main-1", createdWork("w-1", monitorWork()))))

	// Assert.
	footer := requireEvent(t, got, "footer.OnLiveWorkChanged")
	feed := requireEvent(t, got, "feed.OnLiveWorkChanged")
	if footer.live == nil || feed.live == nil {
		t.Fatalf("a sink was handed no set: footer %+v, feed %+v", footer.live, feed.live)
	}
	assertLiveWork(t, *footer.live, *feed.live)
}

// TestATerminalForUnannouncedWorkChangesNothing covers the levels rule: the
// live set is the announcements and the terminals of what was announced, and
// an unpaired terminal edge must not invent or retire membership.
func TestATerminalForUnannouncedWorkChangesNothing(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", subagentWork("sub-1")))})
	h.client.NextAgentOpen(t)
	h.quiet()

	// Act: a terminal for a subagent that was never announced.
	got := h.route(h.main, entryFrame(frameSuccess("sub-unknown", completed())))

	// Assert.
	if _, changed := find(got, "lifecycle.OnLiveWorkChanged"); changed {
		t.Fatal("an unpaired terminal edge changed the live set")
	}
	assertLiveWork(t, h.w.LiveWork(), LiveWorkSet{Agents: []*conversationv1.AgentId{agentID("sub-1")}})
}

// TestFree covers freeness, which is the whole reason the watcher tracks both
// halves: no turn in flight AND an empty live set.
func TestFree(t *testing.T) {
	tests := []struct {
		name    string
		session Session
		want    bool
	}{
		{
			name:    "an idle session with nothing detached is free",
			session: Session{Started: sessionStarted("")},
			want:    true,
		},
		{
			name:    "a turn in flight is not free",
			session: Session{Started: sessionStarted("turn-1")},
			want:    false,
		},
		{
			name:    "a live subagent is not free",
			session: Session{Started: sessionStarted("", createdWork("w-1", subagentWork("sub-1")))},
			want:    false,
		},
		{
			name:    "a live monitor is not free even though it has no stream",
			session: Session{Started: sessionStarted("", createdWork("w-1", monitorWork()))},
			want:    false,
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange / Act.
			h := newHarness(t, tt.session)

			// Assert.
			if got := h.w.Free(); got != tt.want {
				t.Fatalf("Free() = %v, want %v", got, tt.want)
			}
		})
	}
}

// TestStartPublishesTheOpeningFacts covers what a started session owes its
// views before a single frame arrives: its identity, its roster row and the
// link it is serving on.
func TestStartPublishesTheOpeningFacts(t *testing.T) {
	// Arrange / Act.
	h := newHarness(t, Session{Started: sessionStarted("")})
	got := h.quietAll()

	// Assert.
	assertNames(t, got, []string{
		"footer.OnSessionStarted", "feed.OnSessionStarted",
		"footer.OnLink", "lifecycle.OnLinkChanged",
		"lifecycle.OnLiveWorkChanged", "footer.OnLiveWorkChanged", "feed.OnLiveWorkChanged",
		// The roster and the topbar take theirs once Start releases the
		// watcher's lock, in the order they were queued (viewedges.go).
		"topbar.OnSessionStarted", "sidebar.OnSessionStarted",
		"topbar.OnLink", "sidebar.OnLink",
		"sidebar.OnLiveWorkChanged",
	})
	if !h.w.Connected() {
		t.Fatal("a started session is not connected")
	}
}

// TestATurnDrivenToItsTerminalOpensTheMainWatchExactlyOnce covers the count
// itself: the main agent's book is watched by ONE standing WatchAgent for the
// life of the session, and a turn running and ending on it is not an occasion
// to open another.
//
// A SECOND TAIL ON ONE BOOK IS A STALL, not merely waste. The shim registers
// every open WatchAgent for its teardown and concludes each one through the
// book's head; a tail nobody drains cannot reach that head, so the shim's
// `KillSession` spends its whole conclusion budget on it and the daemon's stop
// waits inside that call.
func TestATurnDrivenToItsTerminalOpensTheMainWatchExactlyOnce(t *testing.T) {
	// Arrange: the session's one main watch, and the turn it is about to run.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()

	// Act: the turn's prompt, one activity, and the terminal that ends it.
	h.route(h.main, entryPrompt("turn-1", "main-1"))
	h.route(h.main, entryFrameAt(frameUpdate("main-1", activityUpdate(readActivity("act-1"))), "ptr-42"))
	h.route(h.main, entryFrame(frameSuccess("main-1", completed())))

	// Assert.
	h.client.NoAgentOpen(t)
}

// TestSeveredLinkReopensFromTheTrackedPointer covers the transport failure:
// only the consumer knows a stream should still be open, so a WatchSession that
// ends while the session lives severs the link, and the return re-opens the
// fleet catching up from the newest pointer each watch was served.
func TestSeveredLinkReopensFromTheTrackedPointer(t *testing.T) {
	// Arrange: a frame first, so the watcher holds a pointer to catch up from.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.main.Send(t, entryFrameAt(frameUpdate("main-1", activityUpdate(readActivity("act-1"))), "ptr-42"))
	h.rec.until(t, "footer.OnActivity")

	// Act: the session stream dies, then the client reports the link back.
	h.session.Fail(errors.New("connection reset"))
	h.rec.until(t, "sidebar.OnLink")
	if h.w.Connected() {
		t.Fatal("the link is connected while a standing stream is down")
	}
	h.client.LinkBack()

	// Assert.
	h.client.NextSessionOpen(t)
	reopened := h.client.NextAgentOpen(t)
	if reopened.Req.GetKnownThrough().GetValue() != "ptr-42" {
		t.Fatalf("re-opened with known_through %q, want ptr-42", reopened.Req.GetKnownThrough().GetValue())
	}
	if !h.hasRecord("error", "daemon.sessionwatcher.watch_session") {
		t.Fatal("the transport failure was not recorded as an error")
	}
	if !h.hasRecord("warn", "daemon.sessionwatcher.reopen") {
		t.Fatal("the re-open was not warned about")
	}
}

// awaitLinkChanged reads the recorder up to the lifecycle sink hearing the
// link go to this attachment, which is how a test knows runLink consumed it.
func awaitLinkChanged(t *testing.T, h *harness, attached bool) {
	t.Helper()
	h.rec.untilEvent(t, "lifecycle.OnLinkChanged", func(e event) bool {
		return e.name() == "lifecycle.OnLinkChanged" && e.attached != nil && *e.attached == attached
	})
}

// TestAStreamEndingAfterTheLinkCameBackReopensAtOnce covers the order the
// connectivity feed and a stream's end do not share: the client's redial is
// consumed, connected, while every stream still reads as standing (so nothing
// is re-opened), and only then does the session stream's end arrive. The
// connected edge that would repair it is already spent, so the fleet re-opens
// at once. It waited instead, and the session watch stayed down for good
// (the integration suite's hung-shell bounce, ~1 run in 50).
func TestAStreamEndingAfterTheLinkCameBackReopensAtOnce(t *testing.T) {
	// Arrange: the client's redial is consumed with every stream standing.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.Links <- shimclient.LinkRedialing
	h.client.LinkBack()
	awaitLinkChanged(t, h, true)

	// Act: the session stream's end arrives after the reconnect.
	h.session.Fail(errors.New("connection reset"))

	// Assert.
	h.client.NextSessionOpen(t)
	h.awaitRecord(t, "info", "daemon.sessionwatcher.reopen_after_reconnect")
	if !h.w.Connected() {
		t.Fatalf("Link() = %d after the re-open on a link already back, want connected", h.w.Link())
	}
}

// TestAStreamEndingWithNoReconnectInItsGenerationWaitsForTheLink pins the
// other side: a stream that ends while the client has not come back since the
// generation opened has no connected edge behind it, so the fleet degrades
// and waits for the link rather than re-opening against a broken one.
func TestAStreamEndingWithNoReconnectInItsGenerationWaitsForTheLink(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.session.Fail(errors.New("connection reset"))
	awaitLinkChanged(t, h, false)

	// Assert.
	h.client.NoSessionOpen(t)
	if h.hasRecord("info", "daemon.sessionwatcher.reopen_after_reconnect") {
		t.Fatal("the fleet re-opened on a severing with no reconnect behind it")
	}
}

// TestAReconnectTheFleetReopenedOnIsNotSpentTwice pins the generation reset:
// a reconnect that re-opened a degraded fleet is that generation's own, so a
// stream of the new generation that ends later waits for the next one.
func TestAReconnectTheFleetReopenedOnIsNotSpentTwice(t *testing.T) {
	// Arrange: a severing, then the reconnect that re-opens the fleet.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.session.Fail(errors.New("connection reset"))
	awaitLinkChanged(t, h, false)
	h.client.LinkBack()
	reopened := h.client.NextSessionOpen(t)
	awaitLinkChanged(t, h, true)

	// Act: the re-opened generation's session stream ends.
	reopened.Fail(errors.New("connection reset"))
	awaitLinkChanged(t, h, false)

	// Assert.
	h.client.NoSessionOpen(t)
	if h.hasRecord("info", "daemon.sessionwatcher.reopen_after_reconnect") {
		t.Fatal("a reconnect the fleet already re-opened on was spent again")
	}
}

// TestABringUpLinkReplayWithEveryStreamStandingDoesNotReopen covers the
// connectivity feed's HISTORY: the client publishes dialing and then connected
// during bring-up, and the watcher is created afterwards holding a connected
// link. Replaying those transitions is not a link that broke, so nothing is
// re-opened -- a re-open here tears down the streams bring-up just
// established, and the session is then left with no standing watch at all.
func TestABringUpLinkReplayWithEveryStreamStandingDoesNotReopen(t *testing.T) {
	// Arrange: a started session whose every stream is standing.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act: the bring-up transitions arrive after the watcher already exists.
	// Neither publishes a link: the replayed dial is refused as stale and the
	// `connected` that follows is the state already held, so the replay is
	// observed through the watcher's own record of refusing it.
	h.client.Links <- shimclient.LinkDialing
	h.awaitRecord(t, "debug", "daemon.sessionwatcher.link_replay")
	h.client.Links <- shimclient.LinkConnected
	h.quiet()

	// Assert.
	h.client.NoAgentOpen(t)
	if h.hasRecord("warn", "daemon.sessionwatcher.reopen") {
		t.Fatal("the fleet was re-opened on a link replay with every stream standing")
	}
}

// TestABringUpLinkReplayNeverWalksTheLinkBackToDialing pins the other half of
// the replay: the watcher is born on the connected link, so the bring-up's
// own `dialing` arriving late must not be published as a transition. It was,
// and the roster painted `init` over a workspace whose turn was already
// accepted (a headless run's cold start measured `submitting` -> `init` ->
// `submitting` within 1ms of the first StartTurn).
func TestABringUpLinkReplayNeverWalksTheLinkBackToDialing(t *testing.T) {
	// Arrange: a started session, already published as connected.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act: the bring-up's own first dial arrives after the fact.
	h.client.Links <- shimclient.LinkDialing
	h.awaitRecord(t, "debug", "daemon.sessionwatcher.link_replay")
	events := h.quietAll()

	// Assert: no sink was told the link went anywhere, and the watcher still
	// answers connected.
	for _, e := range events {
		if e.method == "OnLink" {
			t.Fatalf("%s published link %d on a stale first-dial replay; the link must stay as it was", e.name(), e.link)
		}
	}
	if !h.w.Connected() {
		t.Fatalf("Link() = %d after a stale first-dial replay, want connected", h.w.Link())
	}
}

// TestReopenRestoresEveryDetachedWatch covers the fleet, not just the main
// watch: a live subagent whose stream died has to be followed again or its
// bubble stops growing with no terminal ever arriving.
func TestReopenRestoresEveryDetachedWatch(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", subagentWork("sub-1")))})
	h.client.NextAgentOpen(t)
	h.quiet()

	// Act.
	h.session.Fail(errors.New("connection reset"))
	h.rec.until(t, "sidebar.OnLink")
	h.client.LinkBack()

	// Assert: the session, the main watch and the subagent all come back.
	h.client.NextSessionOpen(t)
	first := h.client.NextAgentOpen(t)
	second := h.client.NextAgentOpen(t)
	targets := map[string]bool{
		first.Req.GetTarget().GetValue():  true,
		second.Req.GetTarget().GetValue(): true,
	}
	if !targets[""] || !targets["sub-1"] {
		t.Fatalf("re-opened %v, want the main watch and sub-1", targets)
	}
}

// TestStreamEndAfterTheSessionDiedIsNotAFailure covers the one legal end: once
// query_died has been seen the session is over, and reporting its streams'
// ends as transport failures would sever a link that has nothing to reconnect.
func TestStreamEndAfterTheSessionDiedIsNotAFailure(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.routeNow(func(w *watcher) { w.routeSessionUpdateLocked(queryDiedUpdate()) })

	// Act.
	h.main.Close()

	// Assert: the watcher stays connected and logs the end as ordinary.
	h.awaitRecord(t, "debug", "daemon.sessionwatcher.stream_closed")
	if !h.w.Connected() {
		t.Fatal("a stream ending with its dead session severed the link")
	}
}

// TestStreamEndAfterTheDaemonEndedTheSessionIsNotAFailure covers the OTHER
// legal end: the daemon itself is standing the session down, so the streams
// the shim closes on its way out are that stand-down, never a severing to
// redial.
func TestStreamEndAfterTheDaemonEndedTheSessionIsNotAFailure(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.w.SessionEnding("the daemon is ending the session")

	// Act.
	h.main.Close()

	// Assert.
	h.awaitRecord(t, "debug", "daemon.sessionwatcher.stream_closed")
	if !h.w.Connected() {
		t.Fatal("a stream ending with the daemon's own stand-down severed the link")
	}
}

// TestCloseClosesEveryStream covers the teardown: it ends every watch and
// KILLS NOTHING, because attaching created nothing.
func TestCloseClosesEveryStream(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", bashWork()))})
	bash := h.client.NextBashOpen(t)
	h.quiet()

	// Act.
	if err := h.w.Close(); err != nil {
		t.Fatalf("Close: %v", err)
	}

	// Assert.
	if !h.session.IsClosed() {
		t.Fatal("the session stream was left open")
	}
	if !h.main.IsClosed() {
		t.Fatal("the main agent stream was left open")
	}
	if !bash.Stream.IsClosed() {
		t.Fatal("the detached shell's stream was left open")
	}
	if !h.hasRecord("info", "daemon.sessionwatcher.close") {
		t.Fatal("the watch-fleet shutdown has no info lifecycle record")
	}
}

// TestCloseIsIdempotent covers the second call: a workspace teardown and a
// drain can both reach it, and the second must not panic on closed streams.
func TestCloseIsIdempotent(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})

	// Act.
	first := h.w.Close()
	second := h.w.Close()

	// Assert.
	if first != nil || second != nil {
		t.Fatalf("Close returned %v then %v, want nil twice", first, second)
	}
}

// TestSetMainAgentNamesTheTurnsAgent covers the authoritative source: the
// prompt queue hands over StartTurnSuccess.prompt.agent, and that is what
// makes a terminal attributable to the turn.
func TestSetMainAgentNamesTheTurnsAgent(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.quiet()

	// Act.
	h.w.SetMainAgent(agentID("main-1"))
	got := h.route(h.main, entryFrame(frameSuccess("main-1", completed())))

	// Assert.
	if _, ok := find(got, "lifecycle.OnTurnEnded"); !ok {
		t.Fatalf("the turn did not end: %v", names(got))
	}
}

// TestMainAgentIsRecoveredFromTheOpeningPage covers an adoption with a turn
// already in flight: no StartTurn has happened in this process, and the
// opening page's prompt is the only thing that names the recipient.
func TestMainAgentIsRecoveredFromTheOpeningPage(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.quiet()

	// Act.
	h.route(h.main, pageFrame(promptEntry("ptr-1", "turn-1", "main-1")))
	got := h.route(h.main, entryFrame(frameSuccess("main-1", completed())))

	// Assert.
	if _, ok := find(got, "lifecycle.OnTurnEnded"); !ok {
		t.Fatalf("the turn did not end: %v", names(got))
	}
}

// TestOnTurnOpenedTracksTheTurnAndItsPage covers the queue's hand-over: it
// names the main agent, records the turn, states the turn-open edge to BOTH
// surfaces that have no other source for it (the footer's clock and the feed's
// running turn), and feeds StartTurnSuccess's page through the opening-page
// path without mirroring the prompt a second time.
func TestOnTurnOpenedTracksTheTurnAndItsPage(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.w.OnTurnOpened("ws-1", &conversationv1.AgentPrompt{
		Id:    &conversationv1.TurnId{Value: "turn-9"},
		Agent: agentID("main-1"),
	}, &conversationv1.HistoryPage{})
	got := h.drainNow()

	// Assert.
	assertNames(t, got, []string{"footer.OnTurnOpened", "feed.OnTurnOpened", "feed.OnHistoryPage", "footer.OnHistoryPage"})
	turn := h.w.TurnInFlight()
	if turn == nil || *turn != ids.TurnID("turn-9") {
		t.Fatalf("turn in flight = %v, want turn-9", turn)
	}
}

// TestOnTurnOpeningRecordsTheTurnBeforeTheShimTakesIt covers the pre-record:
// the caller has not yet dispatched StartTurn, and the turn must already stand
// in flight so a terminal arriving first is attributable.
func TestOnTurnOpeningRecordsTheTurnBeforeTheShimTakesIt(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.w.OnTurnOpening("ws-1", ids.TurnID("turn-9"))

	// Assert.
	turn := h.w.TurnInFlight()
	if turn == nil || *turn != ids.TurnID("turn-9") {
		t.Fatalf("turn in flight = %v, want turn-9", turn)
	}
}

// TestATerminalAheadOfTheAcceptanceStillEndsTheTurn covers the race the
// pre-record exists for: the shim put the turn's terminal on the agent stream
// before StartTurn's response was processed, and the turn must still end.
func TestATerminalAheadOfTheAcceptanceStillEndsTheTurn(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.w.SetMainAgent(agentID("main-1"))
	h.w.OnTurnOpening("ws-1", ids.TurnID("turn-9"))

	// Act.
	got := h.route(h.main, entryFrame(frameSuccess("main-1", completed())))

	// Assert.
	if _, ok := find(got, "lifecycle.OnTurnEnded"); !ok {
		t.Fatalf("the turn did not end: %v", names(got))
	}
}

// TestAnAcceptanceDoesNotReopenATurnThatAlreadyEnded covers the other half of
// that race: the late acceptance must not stand the dead turn back up, because
// no edge is left to take it down again.
func TestAnAcceptanceDoesNotReopenATurnThatAlreadyEnded(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.w.SetMainAgent(agentID("main-1"))
	h.w.OnTurnOpening("ws-1", ids.TurnID("turn-9"))
	h.route(h.main, entryFrame(frameSuccess("main-1", completed())))

	// Act.
	h.w.OnTurnOpened("ws-1", &conversationv1.AgentPrompt{
		Id:    &conversationv1.TurnId{Value: "turn-9"},
		Agent: agentID("main-1"),
	}, &conversationv1.HistoryPage{})

	// Assert.
	if turn := h.w.TurnInFlight(); turn != nil {
		t.Fatalf("turn in flight = %v, want none: the turn had already ended", *turn)
	}
}

// TestAnAcceptanceOfATurnThatAlreadyEndedIsStillRecorded pins that the
// hand-over is recorded whatever became of the turn: a turn whose terminal
// beat StartTurn's response back was still opened, on its own page.
func TestAnAcceptanceOfATurnThatAlreadyEndedIsStillRecorded(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.w.SetMainAgent(agentID("main-1"))
	h.w.OnTurnOpening("ws-1", ids.TurnID("turn-9"))
	h.route(h.main, entryFrame(frameSuccess("main-1", completed())))

	// Act.
	h.w.OnTurnOpened("ws-1", &conversationv1.AgentPrompt{
		Id:    &conversationv1.TurnId{Value: "turn-9"},
		Agent: agentID("main-1"),
	}, &conversationv1.HistoryPage{})

	// Assert.
	found := false
	for _, r := range h.log.Records() {
		if r.Operation == "daemon.sessionwatcher.turn_opened" && r.Context["turn_id"] == "turn-9" {
			found = r.Level == "info"
		}
	}
	if !found {
		t.Fatalf("records = %+v, want an info turn_opened for turn-9", h.log.Records())
	}
}

// TestOnTurnOpenFailedRetiresTheRecordedTurn covers the refusal: the shim never
// took the turn, so it must not stand in flight and block the next submission.
func TestOnTurnOpenFailedRetiresTheRecordedTurn(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.w.OnTurnOpening("ws-1", ids.TurnID("turn-9"))

	// Act.
	h.w.OnTurnOpenFailed("ws-1", ids.TurnID("turn-9"))

	// Assert.
	if turn := h.w.TurnInFlight(); turn != nil {
		t.Fatalf("turn in flight = %v, want none after the shim refused it", *turn)
	}
}

// TestOnTurnOpenFailedLeavesALaterTurnAlone covers the stale refusal: it clears
// only the turn it names, never whatever is running now.
func TestOnTurnOpenFailedLeavesALaterTurnAlone(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.w.OnTurnOpening("ws-1", ids.TurnID("turn-10"))

	// Act.
	h.w.OnTurnOpenFailed("ws-1", ids.TurnID("turn-9"))

	// Assert.
	turn := h.w.TurnInFlight()
	if turn == nil || *turn != ids.TurnID("turn-10") {
		t.Fatalf("turn in flight = %v, want turn-10 left standing", turn)
	}
}

// TestOnTurnOpeningRefusesAnotherWorkspacesTurn covers the same invariant
// OnTurnOpened holds: a watcher is one workspace's.
func TestOnTurnOpeningRefusesAnotherWorkspacesTurn(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.w.OnTurnOpening("ws-other", ids.TurnID("turn-9"))

	// Assert.
	if h.w.TurnInFlight() != nil {
		t.Fatal("another workspace's turn was adopted")
	}
	if !h.hasRecord("error", "daemon.sessionwatcher.turn_opening_foreign") {
		t.Fatal("a foreign opening turn was not recorded as an error")
	}
}

// TestOnTurnOpeningRefusesAnUnidentifiedTurn covers the empty id: nothing can
// be attributed to it, so it is recorded rather than stored.
func TestOnTurnOpeningRefusesAnUnidentifiedTurn(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.w.OnTurnOpening("ws-1", ids.TurnID(""))

	// Assert.
	if !h.hasRecord("error", "daemon.sessionwatcher.turn_opening_unidentified") {
		t.Fatal("an unidentified opening turn was not recorded as an error")
	}
}

// TestOnTurnOpenedRaisesTheFootersTurnOpenEdge covers the edge nothing on the
// shim's streams states: the accepted turn reaches the footer, which is what
// raises `thinking submitting` before the first frame of the turn arrives.
func TestOnTurnOpenedRaisesTheFootersTurnOpenEdge(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.w.OnTurnOpened("ws-1", &conversationv1.AgentPrompt{
		Id:    &conversationv1.TurnId{Value: "turn-9"},
		Agent: agentID("main-1"),
	}, nil)
	got := h.drainNow()

	// Assert.
	ev, ok := find(got, "footer.OnTurnOpened")
	if !ok {
		t.Fatalf("the footer never took the turn-open edge: %v", names(got))
	}
	if ev.detail != "turn-9" {
		t.Fatalf("footer.OnTurnOpened turn = %q, want turn-9", ev.detail)
	}
	if !h.hasRecord("info", "daemon.sessionwatcher.turn_opened") {
		t.Fatal("the turn start has no info lifecycle record")
	}
}

// TestOnTurnOpenedRefusesAnotherWorkspacesTurn covers the invariant: a
// watcher is one workspace's, and a turn handed to the wrong one has no useful
// treatment beyond being recorded loudly.
func TestOnTurnOpenedRefusesAnotherWorkspacesTurn(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.w.OnTurnOpened("ws-other", &conversationv1.AgentPrompt{
		Id:    &conversationv1.TurnId{Value: "turn-9"},
		Agent: agentID("main-1"),
	}, &conversationv1.HistoryPage{})

	// Assert.
	if h.w.TurnInFlight() != nil {
		t.Fatal("another workspace's turn was adopted")
	}
	if !h.hasRecord("error", "daemon.sessionwatcher.turn_opened_foreign") {
		t.Fatal("a foreign turn was not recorded as an error")
	}
}

// TestSinkCallsAreSerializedPerWorkspace covers the ordering guarantee the
// resolvers depend on: many streams, one mutex, so each agent's frames reach
// the sinks in that stream's order however they interleave.
func TestSinkCallsAreSerializedPerWorkspace(t *testing.T) {
	// Arrange: the main watch plus a detached subagent's own watch.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", subagentWork("sub-1")))})
	sub := h.client.NextAgentOpen(t)
	h.quiet()

	const frames = 25
	var wg sync.WaitGroup
	wg.Add(2)
	send := func(stream *watchtest.Stream[*shimResponse], agent string) {
		defer wg.Done()
		for i := 0; i < frames; i++ {
			stream.Send(t, entryFrame(frameUpdate(agent, activityUpdate(readActivity(agent+"-"+itoa(i))))))
		}
	}

	// Act.
	go send(h.main, "main-1")
	go send(sub.Stream, "sub-1")
	wg.Wait()

	// Assert: per agent, every view saw its activities in the order they were
	// sent, with nothing interleaved between one frame's feed and footer
	// calls. Each frame reaches four sinks: the feed, the footer, the roster
	// and the topbar.
	got := h.collect(t, 2*frames*4)
	assertPerAgentOrder(t, got, "main-1", frames)
	assertPerAgentOrder(t, got, "sub-1", frames)
}

// TestAReopenWhoseStreamCloseBlocksStillAnswersTurnInFlight covers the one
// thing a stream Close may never do: hold the watcher's lock. The real
// transport's Close drains the response body and returns only when the server
// ends the stream, which a standing watch never does on its own, so closing
// under the lock wedges every reader of the watcher.
func TestAReopenWhoseStreamCloseBlocksStillAnswersTurnInFlight(t *testing.T) {
	// Arrange: a session whose stream will not finish closing.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	release := make(chan struct{})
	h.session.BlockClose = release
	t.Cleanup(func() { close(release) })

	// Act: sever the link and bring it back, which re-opens the fleet.
	h.session.Fail(errors.New("connection reset"))
	h.rec.until(t, "sidebar.OnLink")
	h.client.LinkBack()
	h.client.NextSessionOpen(t)

	answered := make(chan struct{})
	go func() {
		h.w.TurnInFlight()
		close(answered)
	}()

	// Assert: the freeness read is answered while the close is still standing.
	select {
	case <-answered:
	case <-time.After(waitDeadline):
		t.Fatal("TurnInFlight never answered while a stream close was in flight")
	}
}

// TestADeadLinkIsNeverWalkedBackToRedialing covers the terminal-death
// invariant: the shim process being gone is stronger evidence than any stream
// break, and the breaks that follow the death are its consequence.
func TestADeadLinkIsNeverWalkedBackToRedialing(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.Links <- shimclient.LinkDead
	h.rec.until(t, "sidebar.OnLink")

	// Act: a standing stream breaks after the death, as every one of them does.
	h.session.Fail(errors.New("connection reset"))

	// Assert.
	h.awaitRecord(t, "info", "daemon.sessionwatcher.link")
	if got := h.w.Link(); got != shimclient.LinkDead {
		t.Fatalf("the link after a post-death stream break = %v, want LinkDead", got)
	}
}

// TestASeveredStreamRaisesASeveredLinkFault pins the evidence half of a broken
// standing stream: the views get the link state, and the lifecycle sink gets
// the fault the session's health answer is built from.
func TestASeveredStreamRaisesASeveredLinkFault(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.session.Fail(errors.New("connection reset"))

	// Assert.
	got := h.awaitLinkFault(t)
	if got.Kind != LinkFaultSevered {
		t.Fatalf("link fault kind = %q, want %q", got.Kind, LinkFaultSevered)
	}
	if got.ExitCode != nil {
		t.Fatalf("link fault exit code = %d, want none: the shim is still running", *got.ExitCode)
	}
}

// TestADeadLinkRaisesAShimDiedFaultCarryingTheExitCode pins that the reap's
// own decoding travels with the fault, which is what the two booleans of the
// liveness probe could never carry.
func TestADeadLinkRaisesAShimDiedFaultCarryingTheExitCode(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.SetReaped(shimclient.ExitInfo{PID: 4242, Code: 3})

	// Act.
	h.client.Links <- shimclient.LinkDead

	// Assert.
	got := h.awaitLinkFault(t)
	if got.Kind != LinkFaultDead {
		t.Fatalf("link fault kind = %q, want %q", got.Kind, LinkFaultDead)
	}
	if got.ExitCode == nil || *got.ExitCode != 3 {
		t.Fatalf("link fault exit code = %v, want 3", got.ExitCode)
	}
}

// TestADeadLinkWithNoDecodedExitRaisesNoExitCode pins presence over sentinels:
// an exit nothing decoded is ABSENT, never a zero that reads as a clean exit.
func TestADeadLinkWithNoDecodedExitRaisesNoExitCode(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.client.Links <- shimclient.LinkDead

	// Assert.
	got := h.awaitLinkFault(t)
	if got.ExitCode != nil {
		t.Fatalf("link fault exit code = %d, want none", *got.ExitCode)
	}
}

// TestTheLinkComingBackRaisesNoFault pins that only a LOST link is evidence: a
// link that connects is the ordinary path.
//
// The loss is spelled `redialing`, which is how a client that has already
// connected reports a link it is re-establishing. It was `dialing` here, and
// that only ever passed because the watcher applied a first-time dial it had
// already outrun -- the replay `setLinkLocked` now refuses.
func TestTheLinkComingBackRaisesNoFault(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.client.Links <- shimclient.LinkRedialing
	h.client.LinkBack()

	// Assert: the connected edge reaches the views, and no fault rides with it.
	h.rec.until(t, "lifecycle.OnLinkChanged")
	select {
	case e := <-h.rec.ch:
		if e.name() == "lifecycle.OnLinkFault" {
			t.Fatalf("a link coming back raised %+v, want no fault", e.linkFault)
		}
	default:
	}
}

// ---------------------------------------------------------------------------
// The landing-7 re-announcement: WatchSessionResponse.session_started
// ---------------------------------------------------------------------------

// TestAPureAttachTakesTheSessionFactsFromTheReannouncement is the adoption
// case: a watcher opened with NO facts (crash boot, handover) learns the
// session's identity and its turn in flight from the shim's own re-announcement
// rather than from a durable record.
func TestAPureAttachTakesTheSessionFactsFromTheReannouncement(t *testing.T) {
	// Arrange: a pure attach — Session carries nothing.
	h := newHarnessAttachingPurely(t)

	// Act.
	h.sendSessionStarted(t, sessionStarted("turn-7"))
	h.sendSessionUpdate(t, compactingUpdate())

	// Assert: the facts reached the surfaces, and the open turn is held.
	seen := h.rec.until(t, "footer.OnSessionUpdate")
	if !hasEvent(seen, "topbar.OnSessionStarted") {
		t.Fatalf("the re-announcement routed %v, want topbar.OnSessionStarted", names(seen))
	}
	turn := h.w.TurnInFlight()
	if turn == nil || *turn != ids.TurnID("turn-7") {
		t.Fatalf("TurnInFlight() = %v, want the re-announced turn-7", turn)
	}
}

// TestAReannouncementNamesTheMainAgentBeforeItsLiveWorkIsRouted covers the
// handover race of 2026-11-13: the subagent the facts name live was routed
// before the main watch named the main agent, so it had no feed.
func TestAReannouncementNamesTheMainAgentBeforeItsLiveWorkIsRouted(t *testing.T) {
	// Arrange: a pure attach, whose facts name the main agent and a live
	// subagent.
	h := newHarnessAttachingPurely(t)
	started := sessionStarted("turn-7", createdWork("toolu_live", subagentWork("toolu_live")))
	started.MainAgent = &conversationv1.AgentId{Value: "main-1"}

	// Act.
	h.sendSessionStarted(t, started)
	h.sendSessionUpdate(t, compactingUpdate())
	h.rec.until(t, "footer.OnSessionUpdate")

	// Assert: the views were told the main agent from the facts, before any
	// other naming.
	namings := h.rec.mainNamings()
	if len(namings) == 0 || !slices.Contains(namings, "feed:main-1") {
		t.Fatalf("main-agent namings = %v, want the feed told main-1 from the facts", namings)
	}
	h.w.mu.Lock()
	defer h.w.mu.Unlock()
	if h.w.mainAgent.GetValue() != "main-1" {
		t.Fatalf("main agent = %q, want main-1", h.w.mainAgent.GetValue())
	}
}

// TestAReannouncementFromAShimThatNamesNoMainAgentLeavesItUnnamed covers a
// shim whose build predates the field: the main watch names the agent as
// before.
func TestAReannouncementFromAShimThatNamesNoMainAgentLeavesItUnnamed(t *testing.T) {
	// Arrange.
	h := newHarnessAttachingPurely(t)

	// Act.
	h.sendSessionStarted(t, sessionStarted("turn-7"))
	h.sendSessionUpdate(t, compactingUpdate())
	h.rec.until(t, "footer.OnSessionUpdate")

	// Assert.
	h.w.mu.Lock()
	defer h.w.mu.Unlock()
	if h.w.mainAgent != nil {
		t.Fatalf("main agent = %q, want none named by facts that name none", h.w.mainAgent.GetValue())
	}
}

// TestSessionFactsNeverReopenAnEndedTurn covers the session facts taking the
// same guarded edge the queue's turn opening does: a turn whose end this
// watcher already handed to every observer is not stood back up in flight by
// facts naming it, because nothing would ever end it a second time.
func TestSessionFactsNeverReopenAnEndedTurn(t *testing.T) {
	// Arrange: a pure attach that has already seen turn-7 end.
	h := newHarnessAttachingPurely(t)
	h.w.mu.Lock()
	h.w.rememberClosedTurnLocked("turn-7", wsm.CloseCompleted)
	h.w.mu.Unlock()

	// Act.
	h.sendSessionStarted(t, sessionStarted("turn-7"))
	h.sendSessionUpdate(t, compactingUpdate())
	h.rec.until(t, "footer.OnSessionUpdate")

	// Assert.
	if turn := h.w.TurnInFlight(); turn != nil {
		t.Fatalf("TurnInFlight() = %v, want none: turn-7 already ended", *turn)
	}
}

// TestAPureAttachOpensNoAgentWatchBeforeTheReannouncement pins the refusal
// this design removes: the shim resolves an unset WatchAgent target through
// the session's identity, so a survivor with no session answers `not_found: no
// session has been started on this shim`. That is not a race and cannot be
// waited out, so the daemon must not ask before the session announces itself.
func TestAPureAttachOpensNoAgentWatchBeforeTheReannouncement(t *testing.T) {
	// Arrange, Act: a pure attach opens with no facts at all.
	h := newHarnessAttachingPurely(t)

	// Assert.
	select {
	case open := <-h.client.AgentOpens:
		t.Fatalf("a pure attach opened WatchAgent(%v) before any session announced itself", open.Req.GetTarget())
	default:
	}
}

// TestAPureAttachOpensTheAgentWatchOnTheReannouncement is the other half: the
// deferral is not an omission, and the facts are the occasion.
func TestAPureAttachOpensTheAgentWatchOnTheReannouncement(t *testing.T) {
	// Arrange.
	h := newHarnessAttachingPurely(t)

	// Act.
	h.sendSessionStarted(t, sessionStarted(""))

	// Assert.
	open := h.client.NextAgentOpen(t)
	if open.Req.GetTarget() != nil {
		t.Fatalf("WatchAgent target = %v, want the unset main target", open.Req.GetTarget())
	}
}

// TestAWatcherOpenedWithFactsStillOpensTheAgentWatchAtOnce pins that the
// deferral is scoped to a PURE ATTACH: a fresh bring-up already holds the
// session's identity, so nothing about its main watch waits.
func TestAWatcherOpenedWithFactsStillOpensTheAgentWatchAtOnce(t *testing.T) {
	// Arrange, Act.
	h := startHarness(t, Session{Started: sessionStarted("")}, nil)
	h.session = h.client.NextSessionOpen(t)

	// Assert.
	open := h.client.NextAgentOpen(t)
	if open.Req.GetTarget() != nil {
		t.Fatalf("WatchAgent target = %v, want the unset main target", open.Req.GetTarget())
	}
}

// TestAReannouncementOnAWatchThatAlreadyHoldsTheFactsIsIgnored is the
// idempotence half: the re-announcement rides EVERY new watch, including each
// re-open after a link break, so a watcher that already holds the facts must
// not republish them.
func TestAReannouncementOnAWatchThatAlreadyHoldsTheFactsIsIgnored(t *testing.T) {
	// Arrange: a watcher that opened WITH the facts.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.sendSessionStarted(t, sessionStarted(""))
	h.sendSessionUpdate(t, compactingUpdate())

	// Assert: nothing was republished, and the ordinary case is not warned.
	seen := h.rec.until(t, "footer.OnSessionUpdate")
	if hasEvent(seen, "topbar.OnSessionStarted") {
		t.Fatalf("a repeat re-announcement routed %v, want no re-publication", names(seen))
	}
	if h.hasRecord("warn", "daemon.sessionwatcher.watch_session") {
		t.Fatal("a repeat re-announcement was warned; it is the ordinary case")
	}
}

// TestASessionFrameWithNoArmIsRecordedAsAnError is the validation half: the
// frame oneof is never guessed at, and an unset one is surfaced.
func TestASessionFrameWithNoArmIsRecordedAsAnError(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.session.Send(t, &shimv1.WatchSessionResponse{})
	h.sendSessionUpdate(t, compactingUpdate())

	// Assert.
	h.rec.until(t, "footer.OnSessionUpdate")
	if !h.hasRecord("error", "daemon.sessionwatcher.watch_session") {
		t.Fatal("an armless session frame was not recorded as an error")
	}
}

// hasEvent reports whether a run of recorded sink calls contains one by name.
func hasEvent(seen []event, name string) bool {
	for _, e := range seen {
		if e.name() == name {
			return true
		}
	}
	return false
}

// TestShellStreamEndingEarlyReopensTheWatch covers a watch the shim drops
// before the shell settles: the shell's terminal frame is what reaps the watch,
// so a stream ending while the entry is still registered means the daemon lost
// sight of live work and must open the watch again.
func TestShellStreamEndingEarlyReopensTheWatch(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", bashWork()))})
	first := h.client.NextBashOpen(t)
	h.quiet()

	// Act.
	first.Stream.Fail(errors.New("stream ended"))

	// Assert.
	if second := h.client.NextBashOpen(t); second.Work.GetValue() != "w-1" {
		t.Fatalf("re-opened watch = %q, want w-1", second.Work.GetValue())
	}
}

// TestShellStreamEndingAfterTheTerminalIsNotReopened covers the reaped case: a
// settled shell's watch was already forgotten, so its stream ending is the
// teardown and nothing is opened again.
func TestShellStreamEndingAfterTheTerminalIsNotReopened(t *testing.T) {
	// Arrange: a shell that has settled.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", bashWork()))})
	open := h.client.NextBashOpen(t)
	entry := h.shellWatchFor("w-1")
	h.quiet()
	h.routeNow(func(w *watcher) {
		w.routeBashLocked(entry, &conversationv1.AgentBash{
			Result: &conversationv1.AgentBash_Success{Success: &conversationv1.AgentBashSuccess{}},
		})
	})

	// Act.
	open.Stream.Fail(errors.New("stream ended"))
	h.quiet()

	// Assert.
	h.client.NoBashOpen(t)
}

// TestAShellStreamEndingMidRunIsRecordedAtTheLevelItsCauseMeans covers what
// a still-registered shell's stream ending records: the store's failure
// cutting it (the shim's own unavailable answer, which the shim records as
// its own fault) is INFO, any other early end a WARN, and both count toward
// shellReopenLimit, so a store-cut stream at the limit still severs.
func TestAShellStreamEndingMidRunIsRecordedAtTheLevelItsCauseMeans(t *testing.T) {
	const operation = "daemon.sessionwatcher.watch_bash"
	storeCut := fmt.Errorf("%w: %w", shimclient.ErrStoreUnreachable,
		connect.NewError(connect.CodeUnavailable, errors.New("WatchBash(w-1): the store is unreachable")))
	tests := []struct {
		name string
		err  error
		// reopens is the shell watch's re-open count before its stream ends.
		reopens     int
		wantLevel   string
		absentLevel string
		wantReopen  bool
	}{
		{
			name:        "the store's failure cut it, so INFO and re-opened",
			err:         storeCut,
			reopens:     0,
			wantLevel:   "info",
			absentLevel: "warn",
			wantReopen:  true,
		},
		{
			name:        "it ended plainly, so WARN and re-opened",
			err:         io.EOF,
			reopens:     0,
			wantLevel:   "warn",
			absentLevel: "info",
			wantReopen:  true,
		},
		{
			name:        "the store's failure cut it at the limit, so it severs",
			err:         storeCut,
			reopens:     shellReopenLimit,
			wantLevel:   "error",
			absentLevel: "info",
			wantReopen:  false,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", bashWork()))})
			first := h.client.NextBashOpen(t)
			entry := h.shellWatchFor("w-1")
			h.quiet()
			h.routeNow(func(*watcher) { entry.reopens = tt.reopens })

			// Act.
			first.Stream.Fail(tt.err)

			// Assert.
			if tt.wantReopen {
				if second := h.client.NextBashOpen(t); second.Work.GetValue() != "w-1" {
					t.Fatalf("re-opened watch = %q, want w-1", second.Work.GetValue())
				}
				h.w.mu.Lock()
				got := entry.reopens
				h.w.mu.Unlock()
				if got != tt.reopens+1 {
					t.Fatalf("reopens = %d, want %d", got, tt.reopens+1)
				}
			} else {
				h.rec.until(t, "sidebar.OnLink")
				h.client.NoBashOpen(t)
			}
			if !h.hasRecord(tt.wantLevel, operation) {
				t.Fatalf("no %s record on %s: %+v", tt.wantLevel, operation, h.log.Records())
			}
			if h.hasRecord(tt.absentLevel, operation) {
				t.Fatalf("the stream's end was ALSO recorded at %s on %s: %+v", tt.absentLevel, operation, h.log.Records())
			}
		})
	}
}

// ---------------------------------------------------------------------------
// A REFUSED watch open is not a severed link
// ---------------------------------------------------------------------------

// TestRefusedOpenClassification pins which failures on a watch OPEN are the
// shim's semantic refusal and which are the transport failing.
func TestRefusedOpenClassification(t *testing.T) {
	tests := []struct {
		name string
		err  error
		want bool
	}{
		{
			name: "not found on the open is a refusal",
			err:  refusedOpenError("WatchAgent", connect.CodeNotFound, "no such agent"),
			want: true,
		},
		{
			name: "failed precondition on the open is a refusal",
			err:  refusedOpenError("WatchBash", connect.CodeFailedPrecondition, "no rows yet"),
			want: true,
		},
		{
			name: "unavailable on the open is the transport failing",
			err:  refusedOpenError("WatchAgent", connect.CodeUnavailable, "connection refused"),
			want: false,
		},
		{
			name: "a bare transport error is not a refusal",
			err:  errors.New("connection reset"),
			want: false,
		},
		{
			name: "a connect refusal that is NOT an open error is not a refusal",
			err:  connect.NewError(connect.CodeNotFound, errors.New("no such agent")),
			want: false,
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got := refusedOpen(tc.err)

			// Assert.
			if got != tc.want {
				t.Fatalf("refusedOpen(%v) = %v, want %v", tc.err, got, tc.want)
			}
		})
	}
}

// TestARefusedMainWatchOpenAtBringUpNeverSeversTheLink is the defect: the
// store has not registered the main agent's book at a fresh bring-up, and the
// refusal that answers is a semantic one — not a transport that broke.
func TestARefusedMainWatchOpenAtBringUpNeverSeversTheLink(t *testing.T) {
	// Arrange & Act: bring up a watcher whose main watch the shim refuses.
	h := newHarnessRefusingAgents(t, Session{Started: sessionStarted("")},
		refusedOpenError("WatchAgent", connect.CodeNotFound, "no such agent"))

	// Assert: the link is intact, and the refusal was logged rather than raised.
	if got := h.w.Link(); got != shimclient.LinkConnected {
		t.Fatalf("the link after a refused main open = %v, want LinkConnected", got)
	}
	if !h.hasRecord("info", "daemon.sessionwatcher.watch_agent") {
		t.Fatalf("a refused main open logged %v, want an info record", h.log.Records())
	}
}

// TestARefusedMainWatchOpenRaisesNoLinkFault is the evidence half: nothing
// severed, so nothing is recorded as severed.
func TestARefusedMainWatchOpenRaisesNoLinkFault(t *testing.T) {
	// Arrange & Act.
	h := newHarnessRefusingAgents(t, Session{Started: sessionStarted("")},
		refusedOpenError("WatchAgent", connect.CodeNotFound, "no such agent"))

	// Assert: the start's own events are drained; no fault is among them.
	for _, e := range h.rec.drain() {
		if e.name() == "lifecycle.OnLinkFault" || e.name() == "lifecycle.OnWatchOpenRefused" {
			t.Fatalf("a refused main open raised %s, want no fault", e.name())
		}
	}
}

// TestARefusedMainWatchIsReopenedWhenTheBookAppears pins the retry: nothing
// re-announces the main agent, so a frame on the session's own stream is the
// occasion to open its watch again.
func TestARefusedMainWatchIsReopenedWhenTheBookAppears(t *testing.T) {
	// Arrange: a bring-up whose main open was refused, then a shim that holds
	// the book.
	h := newHarnessRefusingAgents(t, Session{Started: sessionStarted("")},
		refusedOpenError("WatchAgent", connect.CodeNotFound, "no such agent"))
	h.client.SetAgentErr(nil)

	// Act.
	h.sendSessionUpdate(t, compactingUpdate())

	// Assert.
	if open := h.client.NextAgentOpen(t); open.Req.GetTarget() != nil {
		t.Fatalf("the re-opened watch targeted %q, want the main agent's unset target", open.Req.GetTarget().GetValue())
	}
}

// TestARefusedMainWatchPastTheBoundRaisesItsOwnFault pins the bound: a shim
// that refuses past the bring-up race is reported, and still never severs the
// link.
func TestARefusedMainWatchPastTheBoundRaisesItsOwnFault(t *testing.T) {
	// Arrange: a shim that refuses every open.
	h := newHarnessRefusingAgents(t, Session{Started: sessionStarted("")},
		refusedOpenError("WatchAgent", connect.CodeNotFound, "no such agent"))

	// Act: drive the retries past the bound, each one ruled on before the
	// next frame, since a retry is not made while one is in flight.
	for i := 0; i < openRefusalLimit; i++ {
		h.sendSessionUpdate(t, compactingUpdate())
		h.client.AwaitRefusedOpen(t, "WatchAgent")
	}

	// Assert.
	got := h.awaitRefusal(t)
	if got.Operation != "watch_agent" {
		t.Fatalf("refusal operation = %q, want watch_agent", got.Operation)
	}
	if link := h.w.Link(); link != shimclient.LinkConnected {
		t.Fatalf("the link after exhausted retries = %v, want LinkConnected", link)
	}
}

// refuseMainPastTheBound drives a refusing shim's main watch past the bound,
// to the reported fault.
func refuseMainPastTheBound(t *testing.T) *harness {
	t.Helper()
	h := newHarnessRefusingAgents(t, Session{Started: sessionStarted("")},
		refusedOpenError("WatchAgent", connect.CodeNotFound, "no such agent"))
	for i := 0; i < openRefusalLimit; i++ {
		h.sendSessionUpdate(t, compactingUpdate())
		h.client.AwaitRefusedOpen(t, "WatchAgent")
	}
	h.awaitRefusal(t)
	return h
}

// TestAReportedMainWatchIsStillReopened pins that reporting never ends the
// retries: the main agent's watch is the feed's, and a watch given up on
// leaves the feed dead for the session's life.
func TestAReportedMainWatchIsStillReopened(t *testing.T) {
	// Arrange: the fault is reported, then the shim holds the book.
	h := refuseMainPastTheBound(t)
	h.client.SetAgentErr(nil)

	// Act.
	h.sendSessionUpdate(t, compactingUpdate())

	// Assert.
	if open := h.client.NextAgentOpen(t); open.Req.GetTarget() != nil {
		t.Fatalf("the re-opened watch targeted %q, want the main agent's unset target", open.Req.GetTarget().GetValue())
	}
}

// TestAReportedWatchThatOpensTellsTheLifecycle pins the fault's end: the
// watch the shim refused opening is the edge that closes the refusal.
func TestAReportedWatchThatOpensTellsTheLifecycle(t *testing.T) {
	// Arrange.
	h := refuseMainPastTheBound(t)
	h.client.SetAgentErr(nil)

	// Act.
	h.sendSessionUpdate(t, compactingUpdate())

	// Assert.
	h.rec.until(t, "lifecycle.OnWatchOpened")
}

// TestARunOfRefusalsIsReportedOnce pins the report's level: the fault the
// first report opened stands, so the refusals after it are recorded at DEBUG
// and reported no more.
func TestARunOfRefusalsIsReportedOnce(t *testing.T) {
	// Arrange.
	h := refuseMainPastTheBound(t)

	// Act: two more refusals past the report.
	for i := 0; i < 2; i++ {
		h.sendSessionUpdate(t, compactingUpdate())
		h.client.AwaitRefusedOpen(t, "WatchAgent")
	}
	h.awaitMessages(t, "debug", "the shim still refuses the watch open; its fault stands", 2)

	// Assert.
	for _, e := range h.rec.drain() {
		if e.name() == "lifecycle.OnWatchOpenRefused" {
			t.Fatal("a refusal past the report was reported again")
		}
	}
}

// TestARefusedOpenOnAnUnannouncedHandleRaisesItsOwnFault pins the other half
// of the classification: nothing announced this agent, so the refusal is a
// disagreement about what exists and is reported at once.
func TestARefusedOpenOnAnUnannouncedHandleRaisesItsOwnFault(t *testing.T) {
	// Arrange: a healthy watcher whose shim refuses agent opens.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.SetAgentErr(refusedOpenError("WatchAgent", connect.CodeNotFound, "no such agent"))

	// Act: open a watch for a handle no announcement ever registered.
	h.w.mu.Lock()
	h.w.openAgentStreamLocked(&agentWatch{id: agentID("ghost-1")})
	h.w.mu.Unlock()

	// Assert.
	got := h.awaitRefusal(t)
	if got.Handle != "ghost-1" {
		t.Fatalf("refusal handle = %q, want ghost-1", got.Handle)
	}
	if link := h.w.Link(); link != shimclient.LinkConnected {
		t.Fatalf("the link after an unannounced refusal = %v, want LinkConnected", link)
	}
}

// TestARefusedOpenOnAnUnannouncedHandleIsWarned pins the level: an unexpected
// refusal is a warning, not the ordinary bring-up race's info line.
func TestARefusedOpenOnAnUnannouncedHandleIsWarned(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.SetAgentErr(refusedOpenError("WatchAgent", connect.CodeNotFound, "no such agent"))

	// Act.
	h.w.mu.Lock()
	h.w.openAgentStreamLocked(&agentWatch{id: agentID("ghost-1")})
	h.w.mu.Unlock()
	h.awaitRefusal(t)

	// Assert.
	if !h.hasRecord("warn", "daemon.sessionwatcher.watch_open_refused") {
		t.Fatalf("an unannounced refusal logged %v, want a warn record", h.log.Records())
	}
}

// TestAnAgentStreamEndingAfterOpeningStillSevers pins that the fix narrowed
// nothing else: a stream that OPENED and then ended while the session is live
// is a transport failure exactly as before.
func TestAnAgentStreamEndingAfterOpeningStillSevers(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.main.Fail(errors.New("connection reset"))

	// Assert.
	got := h.awaitLinkFault(t)
	if got.Kind != LinkFaultSevered {
		t.Fatalf("link fault kind = %q, want %q", got.Kind, LinkFaultSevered)
	}
}

// TestAnUnavailableWatchOpenStillSevers pins the same for the OPEN: a
// transport that will not carry the stream is a severed link, refusals or no
// refusals.
func TestAnUnavailableWatchOpenStillSevers(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.SetAgentErr(refusedOpenError("WatchAgent", connect.CodeUnavailable, "connection refused"))

	// Act.
	h.w.mu.Lock()
	h.w.openAgentStreamLocked(&agentWatch{id: agentID("sub-1")})
	h.w.mu.Unlock()

	// Assert.
	got := h.awaitLinkFault(t)
	if got.Kind != LinkFaultSevered {
		t.Fatalf("link fault kind = %q, want %q", got.Kind, LinkFaultSevered)
	}
}

// ---- a teardown this daemon ordered is not a fault ----

// TestStreamEndAfterAnAskedStandDownIsNotAFailure covers the teardown route
// that announces NOTHING. `Fleet.KillSession` tells the watcher through
// SessionEnding, but the rollout's stand-down and the verbs' kill reach the
// shim's `KillSession` rpc directly, and the shim ends its process on it. The
// watcher reads the shim's own latch instead of waiting to be told, so the
// streams the shim closes on its way out are the answer to an act this daemon
// performed rather than a severing to redial.
//
// MEASURED: a stale-build relaunch bounce recorded two ERRORs, a link_severed
// WARN and its health fault against exactly this, in the realtest sweep of
// 2026-09-12T15:23:03.
func TestStreamEndAfterAnAskedStandDownIsNotAFailure(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.StandDown()

	// Act.
	h.main.Close()

	// Assert.
	h.awaitRecord(t, "debug", "daemon.sessionwatcher.stream_closed")
	if !h.w.Connected() {
		t.Fatal("a stream ending inside an asked-for stand-down severed the link")
	}
}

// TestASessionStreamEndAfterAnAskedStandDownIsNotAFailure is the same edge on
// the SESSION stream, which is the other standing stream a stand-down ends and
// the one the sweep recorded first.
func TestASessionStreamEndAfterAnAskedStandDownIsNotAFailure(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.StandDown()

	// Act.
	h.session.Close()

	// Assert.
	h.awaitRecord(t, "debug", "daemon.sessionwatcher.stream_closed")
	if h.hasRecord("error", "daemon.sessionwatcher.watch_session") {
		t.Fatal("the session stream's end inside an asked-for stand-down was recorded as a severing")
	}
}

// TestAStreamEndWithNoStandDownStillSevers is the other half, and it is the
// point of the whole distinction: nothing asked this shim to stand down, so a
// standing stream ending is exactly as loud as it has always been.
func TestAStreamEndWithNoStandDownStillSevers(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.session.Fail(errors.New("connection reset"))

	// Assert.
	got := h.awaitLinkFault(t)
	if got.Kind != LinkFaultSevered {
		t.Fatalf("link fault kind = %q, want %q", got.Kind, LinkFaultSevered)
	}
	if !h.hasRecord("error", "daemon.sessionwatcher.watch_session") {
		t.Fatal("an unasked stream end was not recorded as a severing")
	}
}

// TestADeadLinkInsideAnAskedStandDownRaisesNoFault covers the fault half. The
// shim's process going is the END of the teardown this daemon ordered, and a
// `link_dead` fault raised against it would stand on the health surface for a
// workspace whose session the user deliberately ended.
func TestADeadLinkInsideAnAskedStandDownRaisesNoFault(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.StandDown()

	// Act.
	h.client.Links <- shimclient.LinkDead

	// Assert.
	h.awaitRecord(t, "debug", "daemon.sessionwatcher.link_fault")
	for _, e := range h.rec.drain() {
		if e.name() == "lifecycle.OnLinkFault" {
			t.Fatal("a link fault was raised inside a stand-down this daemon asked for")
		}
	}
}

// TestADeadLinkWithNoStandDownStillRaisesItsFault is that fault's other half:
// a shim that went away unasked is still the loudest thing the watcher says.
func TestADeadLinkWithNoStandDownStillRaisesItsFault(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.client.Links <- shimclient.LinkDead

	// Assert.
	got := h.awaitLinkFault(t)
	if got.Kind != LinkFaultDead {
		t.Fatalf("link fault kind = %q, want %q", got.Kind, LinkFaultDead)
	}
}

// linkFaultsIn counts the link faults among EVENTS.
func linkFaultsIn(events []event) []LinkFault {
	var out []LinkFault
	for _, e := range events {
		if e.name() == "lifecycle.OnLinkFault" {
			out = append(out, *e.linkFault)
		}
	}
	return out
}

// TestACloseThatBeatsTheDeadLinkStillRaisesTheDeathsFault: a revival closes
// the fleet of a shim that died before the connectivity feed told the watcher,
// and the death's fault is raised all the same.
func TestACloseThatBeatsTheDeadLinkStillRaisesTheDeathsFault(t *testing.T) {
	// Arrange: the shim is reaped, and the feed has not delivered its death.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.SetReaped(shimclient.ExitInfo{PID: 4242, Code: 3})

	// Act.
	closeWatcher(t, h)

	// Assert.
	faults := linkFaultsIn(h.rec.drain())
	if len(faults) != 1 || faults[0].Kind != LinkFaultDead || faults[0].ExitCode == nil || *faults[0].ExitCode != 3 {
		t.Fatalf("link faults after closing a reaped shim's fleet = %+v, want one dead fault with exit code 3", faults)
	}
}

// TestACloseAfterTheDeadLinkRaisesNoSecondFault: one death is one fault,
// whichever of the feed and the close applied it first.
func TestACloseAfterTheDeadLinkRaisesNoSecondFault(t *testing.T) {
	// Arrange: the feed has delivered the death.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.SetReaped(shimclient.ExitInfo{PID: 4242, Code: 3})
	h.client.Links <- shimclient.LinkDead
	h.awaitLinkFault(t)

	// Act.
	closeWatcher(t, h)

	// Assert.
	if faults := linkFaultsIn(h.rec.drain()); len(faults) != 0 {
		t.Fatalf("link faults raised by the close = %+v, want none", faults)
	}
}

// TestClosingTheWatchOfARunningShimRaisesNoLinkFault: a close that only stops
// watching a live shim says nothing about its link.
func TestClosingTheWatchOfARunningShimRaisesNoLinkFault(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	closeWatcher(t, h)

	// Assert.
	if faults := linkFaultsIn(h.rec.drain()); len(faults) != 0 {
		t.Fatalf("link faults raised by closing a running shim's watch = %+v, want none", faults)
	}
}

// ---- a severing states what the daemon knows about the peer ----

// TestASeveringNamesALivingShim covers the case the log could not previously
// tell from any other: the shim is UP and ended one stream of several.
//
// MEASURED, realtest run 2026-09-13T16:03:25. Adopted shim pid 3031 ended
// workspace 2b81f45a724642ef's agent stream with EOF; its session stream
// stayed open, the process was alive enough for the teardown eleven seconds
// later to kill it, and the shim's own log recorded nothing. The daemon's
// record said only "agent stream ended while the session was live", which is
// equally true of a shim that had simply died -- and the two are remediated in
// different systems.
func TestASeveringNamesALivingShim(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act: the main agent stream ends with the session live and nothing asked.
	h.main.Close()

	// Assert.
	h.awaitRecord(t, "error", "daemon.sessionwatcher.watch_agent")
	got := h.recordContext(t, "error", "daemon.sessionwatcher.watch_agent")
	if got["shim_reaped"] != false {
		t.Fatalf("shim_reaped = %v, want false: the shim is still running", got["shim_reaped"])
	}
	if got["stream"] != "agent" {
		t.Fatalf("stream = %v, want the agent stream named", got["stream"])
	}
	if got["shim_pid"] != 4242 {
		t.Fatalf("shim_pid = %v, want the peer's pid on the record", got["shim_pid"])
	}
}

// TestASeveringNamesADeadShim is the other half of the same distinction: when
// the peer HAS been reaped, the record says so and carries the exit, because
// that is a session to bring back rather than a watch the shim dropped. It is
// the death's effect, so it is INFO: the death's one ERROR is
// daemon.shimclient.exit's.
func TestASeveringNamesADeadShim(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.SetReaped(shimclient.ExitInfo{PID: 4242, Code: 9})

	// Act.
	h.main.Close()

	// Assert.
	h.awaitRecord(t, "info", "daemon.sessionwatcher.watch_agent")
	got := h.recordContext(t, "info", "daemon.sessionwatcher.watch_agent")
	if got["cause"] != "the shim died" {
		t.Fatalf("cause = %v, want the death named", got["cause"])
	}
	if got["shim_exit_code"] != 9 {
		t.Fatalf("shim_exit_code = %v, want 9", got["shim_exit_code"])
	}
}

// TestAReOpenedWatchCatchesUpFromWhatItWasServed covers what a re-open asks
// for: the pointer it was served, or tail_only when it was served none. Either
// way nothing on the new page was drawn before, so a cut on it is an edge.
func TestAReOpenedWatchCatchesUpFromWhatItWasServed(t *testing.T) {
	tests := []struct {
		name string
		// served is what the main watch was served before the link broke.
		served func(w *watcher)
		// wantPointer is the known_through the re-open asks with.
		wantPointer string
		want        []string
	}{
		{
			name: "served a row, so re-opened from its pointer",
			served: func(w *watcher) {
				w.routeAgentResponseLocked(w.main, entryFrameAt(frameUpdate("main-1", activityUpdate(readActivity("act-1"))), "ptr-1"))
			},
			wantPointer: "ptr-1",
			want:        []string{"feed.OnHistoryPage", "footer.OnHistoryPage", "footer.OnContextCut", "topbar.OnContextCut"},
		},
		{
			name: "served an empty page, so re-opened with no pointer",
			served: func(w *watcher) {
				w.routeAgentResponseLocked(w.main, pageFrame())
			},
			wantPointer: "",
			want:        []string{"feed.OnHistoryPage", "footer.OnHistoryPage", "footer.OnContextCut", "topbar.OnContextCut"},
		},
		{
			name:        "served nothing, so re-opened tail_only",
			served:      func(*watcher) {},
			wantPointer: "",
			want:        []string{"feed.OnHistoryPage", "footer.OnHistoryPage", "footer.OnContextCut", "topbar.OnContextCut"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.drainNow()
			h.routeNow(tt.served)
			req := h.relink(t)
			h.drainNow()

			// Act.
			got := h.route(h.main, pageFrame(cutEntryAt("ptr-cut", compactedCut())))

			// Assert.
			if req.GetKnownThrough().GetValue() != tt.wantPointer {
				t.Fatalf("re-opened with known_through %q, want %q", req.GetKnownThrough().GetValue(), tt.wantPointer)
			}
			assertNames(t, got, tt.want)
		})
	}
}

// TestStartRefusesAnUndecidedOpening covers the rule's structural half in the
// watcher: a caller that did not decide whether the watcher replays is refused
// loudly, because the undecided default would be a silent replay.
func TestStartRefusesAnUndecidedOpening(t *testing.T) {
	// Arrange.
	rec := newRecorder()
	log := newTestLogger()
	sinks := Sinks{
		Feed:       &feedSink{rec: rec},
		Footer:     &footerSink{rec: rec},
		Topbar:     &topbarSink{rec: rec},
		Sidebar:    &sidebarSink{rec: rec},
		Lifecycle:  &lifecycleSink{rec: rec},
		Commands:   &commandSink{rec: rec},
		CacheLapse: &cacheLapseSink{rec: rec},
		Clock:      newManualClock(),
	}

	// Act.
	_, err := Start(t.Context(), "ws-1", watchtest.NewClient(), Session{Started: sessionStarted("")}, sinks, log)

	// Assert.
	if !errors.Is(err, errUndecidedOpening) {
		t.Fatalf("Start with no opening = %v, want %v", err, errUndecidedOpening)
	}
	for _, r := range log.Records() {
		if r.Level == "error" && r.Operation == "daemon.sessionwatcher.start_refused" {
			return
		}
	}
	t.Fatal("the refused start has no error record")
}

// TestOpeningDecidesEachWatchsFirstRequest covers what each opening asks the
// shim for: a replay asks every watch for its first page, and a resume asks
// every watch its predecessor was served for only what came after.
func TestOpeningDecidesEachWatchsFirstRequest(t *testing.T) {
	tests := []struct {
		name     string
		opening  Opening
		wantMain string
		wantSub  string
	}{
		{
			name:    "a workspace's opening asks every watch for its first page",
			opening: WorkspaceOpened(),
		},
		{
			name:    "a transcript selection asks every watch for its first page",
			opening: TranscriptSelected(),
		},
		{
			name: "a resume asks every served watch for what came after its pointer",
			opening: ResumeFrom(Pointers{
				Main:   &conversationv1.HistoryPointer{Value: "ptr-main"},
				Agents: map[string]*conversationv1.HistoryPointer{"sub-1": {Value: "ptr-sub"}},
			}),
			wantMain: "ptr-main",
			wantSub:  "ptr-sub",
		},
		{
			name:     "a resume asks a watch it was never served for its first page",
			opening:  ResumeFrom(Pointers{Main: &conversationv1.HistoryPointer{Value: "ptr-main"}}),
			wantMain: "ptr-main",
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange / Act: the live subagent is adopted at start.
			h := newHarness(t, Session{
				Started: sessionStarted("", createdWork("w-1", subagentWork("sub-1"))),
				Opening: tt.opening,
			})
			sub := h.client.NextAgentOpen(t)

			// Assert.
			if got := h.mainReq.GetKnownThrough().GetValue(); got != tt.wantMain {
				t.Fatalf("main known_through = %q, want %q", got, tt.wantMain)
			}
			if got := sub.Req.GetKnownThrough().GetValue(); got != tt.wantSub {
				t.Fatalf("sub-1 known_through = %q, want %q", got, tt.wantSub)
			}
		})
	}
}

// TestAReopenedDetachedWatchResumesFromItsPointer covers the detached half of
// a re-open: a subagent's watch that was served rows re-opens after them, so
// its sub-feed is never re-placed from nothing.
func TestAReopenedDetachedWatchResumesFromItsPointer(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", subagentWork("sub-1")))})
	sub := h.client.NextAgentOpen(t)
	h.quiet()
	sub.Stream.Send(t, entryFrameAt(frameUpdate("sub-1", activityUpdate(readActivity("act-1"))), "ptr-sub-7"))
	h.rec.until(t, "footer.OnActivity")

	// Act.
	h.relink(t)
	reopened := h.client.NextAgentOpen(t)

	// Assert.
	if reopened.Req.GetTarget().GetValue() != "sub-1" {
		t.Fatalf("re-opened %q, want sub-1", reopened.Req.GetTarget().GetValue())
	}
	if got := reopened.Req.GetKnownThrough().GetValue(); got != "ptr-sub-7" {
		t.Fatalf("sub-1 re-opened with known_through %q, want ptr-sub-7", got)
	}
}

// TestPointersAreAnsweredAfterClose covers the successor's read: the fleet
// asks a RETIRED watcher for what it was served, so Close must not lose it.
func TestPointersAreAnsweredAfterClose(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("", createdWork("w-1", subagentWork("sub-1")))})
	sub := h.client.NextAgentOpen(t)
	h.quiet()
	sub.Stream.Send(t, entryFrameAt(frameUpdate("sub-1", activityUpdate(readActivity("act-1"))), "ptr-sub-3"))
	h.rec.until(t, "footer.OnActivity")
	main := h.w.MainKnownThrough()

	// Act.
	if err := h.w.Close(); err != nil {
		t.Fatalf("Close: %v", err)
	}
	got := h.w.Pointers()

	// Assert.
	if got.Main.GetValue() != main.GetValue() || got.Main == nil {
		t.Fatalf("main pointer after close = %v, want %v", got.Main, main)
	}
	if got.Agents["sub-1"].GetValue() != "ptr-sub-3" {
		t.Fatalf("sub-1 pointer after close = %v, want ptr-sub-3", got.Agents["sub-1"])
	}
}

// TestMainKnownThroughIsTheNewestMainEntry covers the pointer StartTurn is
// bounded by: nothing before the main watch is served, then its newest row.
func TestMainKnownThroughIsTheNewestMainEntry(t *testing.T) {
	tests := []struct {
		name string
		// served is what the main watch was served.
		served func(w *watcher)
		want   string
	}{
		{
			name:   "a main watch served nothing has no pointer",
			served: func(*watcher) {},
		},
		{
			name: "a main watch served rows answers the newest",
			served: func(w *watcher) {
				w.routeAgentResponseLocked(w.main, entryFrameAt(frameUpdate("main-1", activityUpdate(readActivity("act-1"))), "ptr-1"))
				w.routeAgentResponseLocked(w.main, entryFrameAt(frameUpdate("main-1", activityUpdate(readActivity("act-2"))), "ptr-2"))
			},
			want: "ptr-2",
		},
		{
			name: "an older row re-written after a newer one leaves the mark on the newer",
			served: func(w *watcher) {
				w.routeAgentResponseLocked(w.main, entryFrameAt(frameUpdate("main-1", activityUpdate(readActivity("act-1"))), "ptr-1"))
				w.routeAgentResponseLocked(w.main, entryFrameAt(frameUpdate("main-1", activityUpdate(readActivity("act-2"))), "ptr-2"))
				w.routeAgentResponseLocked(w.main, entryFrameAt(frameUpdate("main-1", activityUpdate(readActivity("act-1"))), "ptr-1"))
			},
			want: "ptr-2",
		},
		{
			name: "a row first served on a page and re-written live leaves the mark",
			served: func(w *watcher) {
				w.routeAgentResponseLocked(w.main, &shimv1.WatchAgentResponse{Frame: &shimv1.WatchAgentResponse_Page{Page: &conversationv1.HistoryPage{
					Entries: []*conversationv1.HistoryEntryAt{{At: &conversationv1.HistoryPointer{Value: "ptr-2"}}, {At: &conversationv1.HistoryPointer{Value: "ptr-1"}}},
				}}})
				w.routeAgentResponseLocked(w.main, entryFrameAt(frameUpdate("main-1", activityUpdate(readActivity("act-1"))), "ptr-1"))
			},
			want: "ptr-2",
		},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.routeNow(tt.served)

			// Act.
			got := h.w.MainKnownThrough()

			// Assert.
			if got.GetValue() != tt.want {
				t.Fatalf("MainKnownThrough() = %q, want %q", got.GetValue(), tt.want)
			}
		})
	}
}

// TestStartTurnsNamingRenamesTheViewsMainAgentLoudly pins the one path that
// may rename the root's owner: the authoritative naming. A rename is an
// anomaly, so it is recorded at WARN with both identities.
func TestStartTurnsNamingRenamesTheViewsMainAgentLoudly(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	// NO quiet(): the harness's sentinel rides the main watch as its own
	// agent, and would itself be the first row to name the main agent.
	h.route(h.main, entryFrame(frameSuccess("main-1", backgrounded())))

	// Act.
	h.w.SetMainAgent(agentID("main-2"))

	// Assert.
	want := []string{"feed:main-1", "footer:main-1", "feed:main-2", "footer:main-2"}
	if got := h.rec.mainNamings(); !slices.Equal(got, want) {
		t.Fatalf("main namings = %v, want %v", got, want)
	}
	if !h.hasRecord("warn", "daemon.sessionwatcher.views_main_agent_changed") {
		t.Fatalf("records = %+v, want a WARN naming the rename", h.log.Records())
	}
}

// ---- the shim's departure resolves its in-flight work ----

// TestADepartureIsToldOnceWithHowTheShimWent covers every edge a watcher
// establishes its shim's departure on, and how each is classified: a
// departure is what the bounce registry takes a dead shim's bounce on, since
// a dead shim produces no other freeness edge.
func TestADepartureIsToldOnceWithHowTheShimWent(t *testing.T) {
	tests := []struct {
		name string
		// arrange puts the client in the state the edge meets.
		arrange func(h *harness)
		// act drives the edge.
		act  func(t *testing.T, h *harness)
		want Departure
	}{
		{
			name:    "the link going dead on its own is an unordered departure",
			arrange: func(*harness) {},
			act:     func(_ *testing.T, h *harness) { h.client.Links <- shimclient.LinkDead },
			want:    Departure{Ordered: false, Cause: DepartureLinkDead},
		},
		{
			name:    "the link going dead inside an asked stand-down is ordered",
			arrange: func(h *harness) { h.client.StandDown() },
			act:     func(_ *testing.T, h *harness) { h.client.Links <- shimclient.LinkDead },
			want:    Departure{Ordered: true, Cause: DepartureLinkDead},
		},
		{
			name:    "a close on a session the daemon is ending is ordered",
			arrange: func(h *harness) { h.w.SessionEnding("a test ends the session") },
			act:     closeWatcher,
			want:    Departure{Ordered: true, Cause: DepartureClosed},
		},
		{
			name:    "a close on a stand-down is ordered",
			arrange: func(h *harness) { h.client.StandDown() },
			act:     closeWatcher,
			want:    Departure{Ordered: true, Cause: DepartureClosed},
		},
		{
			name:    "a close on an already reaped shim is an unordered departure",
			arrange: func(h *harness) { h.client.SetReaped(shimclient.ExitInfo{PID: 4242, Code: 1}) },
			act:     closeWatcher,
			want:    Departure{Ordered: false, Cause: DepartureClosed},
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()
			tc.arrange(h)

			// Act.
			tc.act(t, h)

			// Assert.
			got := h.awaitDeparture(t)
			if got.departure != tc.want {
				t.Fatalf("departure = %+v, want %+v", got.departure, tc.want)
			}
			if got.departed != h.w {
				t.Fatalf("the departure named another watcher")
			}
			if held, ok := h.w.Departed(); !ok || held != tc.want {
				t.Fatalf("Departed() = %+v, %v; want %+v", held, ok, tc.want)
			}
		})
	}
}

// closeWatcher closes the harness's watcher, failing the test on an error.
func closeWatcher(t *testing.T, h *harness) {
	t.Helper()
	if err := h.w.Close(); err != nil {
		t.Fatalf("Close: %v", err)
	}
}

func TestClosingTheWatchOfARunningShimIsNoDeparture(t *testing.T) {
	// Arrange: the daemon's own exit stops WATCHING shims it leaves running
	// for the next daemon to adopt.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	closeWatcher(t, h)

	// Assert.
	h.noMoreDepartures(t)
	if _, departed := h.w.Departed(); departed {
		t.Fatalf("a watcher closed on a running shim reports it departed")
	}
}

// TestShimGone pins what ShimGone answers: a running shim is not gone, a
// reaped client is gone before its dead-link edge records the departure, and
// a departed shim is gone.
func TestShimGone(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, h *harness)
		want    bool
	}{
		{name: "a running shim is not gone", arrange: func(*testing.T, *harness) {}, want: false},
		{
			name: "a reaped client is gone before its departure is recorded",
			arrange: func(_ *testing.T, h *harness) {
				h.client.SetReaped(shimclient.ExitInfo{PID: 4242, Code: 1})
			},
			want: true,
		},
		{
			name: "a departed shim is gone",
			arrange: func(t *testing.T, h *harness) {
				h.client.SetReaped(shimclient.ExitInfo{PID: 4242, Code: 1})
				h.client.Links <- shimclient.LinkDead
				h.awaitDeparture(t)
			},
			want: true,
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()
			tc.arrange(t, h)

			// Act.
			got := h.w.ShimGone()

			// Assert.
			if got != tc.want {
				t.Fatalf("ShimGone() = %v, want %v", got, tc.want)
			}
		})
	}
}

func TestADepartureIsToldOnlyOnceAcrossItsEdges(t *testing.T) {
	// Arrange: the link dies, and the dead session is then retired.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.SetReaped(shimclient.ExitInfo{PID: 4242, Code: 1})
	h.client.Links <- shimclient.LinkDead
	first := h.awaitDeparture(t)

	// Act.
	closeWatcher(t, h)

	// Assert.
	if first.departure.Cause != DepartureLinkDead {
		t.Fatalf("first departure cause = %q, want the dead link", first.departure.Cause)
	}
	h.noMoreDepartures(t)
}

// ---------------------------------------------------------------------------
// The adoption's open turns against the shim's own turn_in_flight
// ---------------------------------------------------------------------------

// unobservedTurns answers the turns every OnTurnsEndedUnobserved in seen
// carried, in order.
func unobservedTurns(seen []event) []ids.TurnID {
	var out []ids.TurnID
	for _, e := range seen {
		if e.name() == "lifecycle.OnTurnsEndedUnobserved" {
			out = append(out, e.turns...)
		}
	}
	return out
}

// sameTurns reports whether two turn lists are equal, element for element.
func sameTurns(got, want []ids.TurnID) bool {
	if len(got) != len(want) {
		return false
	}
	for i := range got {
		if got[i] != want[i] {
			return false
		}
	}
	return true
}

// TestAnAdoptionClosesTheOpenTurnsTheShimNoLongerRuns covers the comparison a
// pure attach makes when the shim re-announces itself: every turn the
// adoption found open that the shim does not name ended while no daemon was
// watching, and the one it names stays open.
func TestAnAdoptionClosesTheOpenTurnsTheShimNoLongerRuns(t *testing.T) {
	tests := []struct {
		name         string
		openAtAttach []ids.TurnID
		inFlight     string
		waiting      []string
		wantClosed   []ids.TurnID
		wantInFlight string
	}{
		{
			name:         "a turn that finished unobserved is closed",
			openAtAttach: []ids.TurnID{"turn-1"},
			wantClosed:   []ids.TurnID{"turn-1"},
		},
		{
			name:         "the turn the shim still runs stays open",
			openAtAttach: []ids.TurnID{"turn-1"},
			inFlight:     "turn-1",
			wantInFlight: "turn-1",
		},
		{
			name:         "only the turns the shim does not name are closed",
			openAtAttach: []ids.TurnID{"turn-1", "turn-2"},
			inFlight:     "turn-2",
			wantClosed:   []ids.TurnID{"turn-1"},
			wantInFlight: "turn-2",
		},
		{
			name:         "a turn waiting behind the one in flight stays open",
			openAtAttach: []ids.TurnID{"turn-v", "turn-q"},
			inFlight:     "turn-v",
			waiting:      []string{"turn-q"},
			wantInFlight: "turn-v",
		},
		{
			name:     "an adoption that found nothing open closes nothing",
			inFlight: "turn-3",
			// The shim's own turn is in flight; nothing was open to close.
			wantInFlight: "turn-3",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a pure attach carrying the adoption's snapshot.
			h := startHarness(t, Session{OpenAtAttach: openRows(tt.openAtAttach...)}, nil)
			h.session = h.client.NextSessionOpen(t)

			// Act.
			h.sendSessionStarted(t, sessionStartedWaiting(tt.inFlight, tt.waiting...))
			h.sendSessionUpdate(t, compactingUpdate())
			seen := h.rec.until(t, "footer.OnSessionUpdate")

			// Assert.
			if got := unobservedTurns(seen); !sameTurns(got, tt.wantClosed) {
				t.Fatalf("turns handed over as ended unobserved = %v, want %v", got, tt.wantClosed)
			}
			got := ""
			if turn := h.w.TurnInFlight(); turn != nil {
				got = string(*turn)
			}
			if got != tt.wantInFlight {
				t.Fatalf("TurnInFlight() = %q, want %q", got, tt.wantInFlight)
			}
		})
	}
}

// TestAnAdoptionTellsNoTurnEndForATurnThatEndedUnobserved covers what the
// close is NOT: none of those turns was this watcher's turn in flight, so no
// turn end is told for it and nothing is delivered on its account.
func TestAnAdoptionTellsNoTurnEndForATurnThatEndedUnobserved(t *testing.T) {
	// Arrange.
	h := startHarness(t, Session{OpenAtAttach: openRows("turn-1")}, nil)
	h.session = h.client.NextSessionOpen(t)

	// Act.
	h.sendSessionStarted(t, sessionStarted(""))
	h.sendSessionUpdate(t, compactingUpdate())
	seen := h.rec.until(t, "footer.OnSessionUpdate")

	// Assert.
	if hasEvent(seen, "lifecycle.OnTurnEnded") {
		t.Fatalf("the reconciliation told %v, want no turn end", names(seen))
	}
}

// TestAnAdoptionReconcilesItsOpenTurnsOnce covers the snapshot's lifetime: it
// describes the moment of attaching, so a later re-announcement (a re-opened
// session watch) compares nothing again.
func TestAnAdoptionReconcilesItsOpenTurnsOnce(t *testing.T) {
	// Arrange: the first re-announcement has already been reconciled.
	h := startHarness(t, Session{OpenAtAttach: openRows("turn-1")}, nil)
	h.session = h.client.NextSessionOpen(t)
	h.sendSessionStarted(t, sessionStarted(""))
	h.sendSessionUpdate(t, compactingUpdate())
	h.rec.until(t, "footer.OnSessionUpdate")

	// Act.
	h.sendSessionStarted(t, sessionStarted(""))
	h.sendSessionUpdate(t, compactingUpdate())
	seen := h.rec.until(t, "footer.OnSessionUpdate")

	// Assert.
	if got := unobservedTurns(seen); len(got) != 0 {
		t.Fatalf("a second re-announcement closed %v, want nothing", got)
	}
}

// TestFactsHandedToStartReconcileTheOpenTurnsAtOnce covers the other way the
// facts arrive: with Start itself, where the closes are handed over before
// Start returns.
func TestFactsHandedToStartReconcileTheOpenTurnsAtOnce(t *testing.T) {
	// Arrange, Act.
	h := startHarness(t, Session{Started: sessionStarted(""), OpenAtAttach: openRows("turn-1")}, nil)

	// Assert.
	if got := unobservedTurns(h.rec.drain()); !sameTurns(got, []ids.TurnID{"turn-1"}) {
		t.Fatalf("turns handed over as ended unobserved = %v, want [turn-1]", got)
	}
}

// TestATurnThatEndedUnobservedIsRecordedAtInfo covers the record: the close
// is an ordinary reconciliation, so it is stated at INFO and never warned.
func TestATurnThatEndedUnobservedIsRecordedAtInfo(t *testing.T) {
	// Arrange.
	h := startHarness(t, Session{OpenAtAttach: openRows("turn-1")}, nil)
	h.session = h.client.NextSessionOpen(t)

	// Act.
	h.sendSessionStarted(t, sessionStarted(""))
	h.sendSessionUpdate(t, compactingUpdate())
	h.rec.until(t, "footer.OnSessionUpdate")

	// Assert.
	if got := h.recordContext(t, "info", "daemon.sessionwatcher.turn_ended_unobserved")["turn_id"]; got != "turn-1" {
		t.Fatalf("the INFO record names turn %v, want turn-1", got)
	}
}

// TestATurnStillInFlightAtAttachIsRecordedAtInfo covers the other record: a
// kept turn is said to be kept, so "why is it still open" has an answer.
func TestATurnStillInFlightAtAttachIsRecordedAtInfo(t *testing.T) {
	// Arrange.
	h := startHarness(t, Session{OpenAtAttach: openRows("turn-1")}, nil)
	h.session = h.client.NextSessionOpen(t)

	// Act.
	h.sendSessionStarted(t, sessionStarted("turn-1"))
	h.sendSessionUpdate(t, compactingUpdate())
	h.rec.until(t, "footer.OnSessionUpdate")

	// Assert.
	if got := h.recordContext(t, "info", "daemon.sessionwatcher.turn_open_at_attach")["turn_id"]; got != "turn-1" {
		t.Fatalf("the INFO record names turn %v, want turn-1", got)
	}
}

// TestATurnWaitingAtAttachIsRecordedAtInfoAndKeptOpen covers the turn an
// adoption finds waiting behind a vendor-started turn: the shim holds it too,
// so it is said to be kept, and never closed as ended unobserved.
func TestATurnWaitingAtAttachIsRecordedAtInfoAndKeptOpen(t *testing.T) {
	// Arrange.
	h := startHarness(t, Session{OpenAtAttach: openRows("turn-v", "turn-q")}, nil)
	h.session = h.client.NextSessionOpen(t)

	// Act.
	h.sendSessionStarted(t, sessionStartedWaiting("turn-v", "turn-q"))
	h.sendSessionUpdate(t, compactingUpdate())
	seen := h.rec.until(t, "footer.OnSessionUpdate")

	// Assert.
	if _, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.sessionwatcher.turn_open_at_attach",
		Match: func(r dlog.Record) bool { return r.Context["turn_id"] == "turn-q" }}); !ok {
		t.Fatalf("records = %+v, want turn-q kept open at INFO", h.log.Records())
	}
	if got := unobservedTurns(seen); len(got) != 0 {
		t.Fatalf("turns closed as ended unobserved = %v, want none", got)
	}
}

// TestTheTurnWaitingBehindAnAdoptedTurnIsRecordedResumedAtItsEnd covers the
// edge at which the waiting turn starts to run: the turn ahead ended, and
// the record names the turn now in flight.
func TestTheTurnWaitingBehindAnAdoptedTurnIsRecordedResumedAtItsEnd(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStartedWaiting("turn-v", "turn-q")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()

	// Act.
	endAdopted(h)

	// Assert.
	if got := h.recordContext(t, "info", "daemon.sessionwatcher.turn_resumed")["turn_id"]; got != "turn-q" {
		t.Fatalf("the INFO record names turn %v, want turn-q", got)
	}
}

// TestTheTurnWaitingBehindAnAdoptedTurnEndsOnItsOwnTerminal covers the
// waiting turn's close once it runs: its own stamped success ends it
// completed, and nothing is left in flight.
func TestTheTurnWaitingBehindAnAdoptedTurnEndsOnItsOwnTerminal(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStartedWaiting("turn-v", "turn-q")})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()
	endAdopted(h)

	// Act.
	got := h.route(h.main, stampedFrameAt(frameSuccess("main-1", completed()), "ptr-q-end", "turn-q"))

	// Assert.
	ended := requireEvent(t, got, "lifecycle.OnTurnEnded")
	if ended.turn == nil || *ended.turn != "turn-q" || ended.close != wsm.CloseCompleted {
		t.Fatalf("turn ended = (%v, %v), want turn-q completed", ended.turn, ended.close)
	}
	if turn := h.w.TurnInFlight(); turn != nil {
		t.Fatalf("turn in flight = %v, want none", *turn)
	}
}

// TestAMainWatchOpenedWithNoMarkOverAnAttachedTurnIsRecorded covers the one
// opening no catch-up covers: a pure attach with no main mark opens tail_only,
// so a turn the facts stood open closes on the tail alone, and the record says
// so. A resume from a mark catches up, and records nothing.
func TestAMainWatchOpenedWithNoMarkOverAnAttachedTurnIsRecorded(t *testing.T) {
	tests := []struct {
		name       string
		opening    Opening
		inFlight   string
		wantRecord bool
	}{
		{name: "no mark and a turn in flight is recorded", opening: WorkspaceOpened(), inFlight: "turn-1", wantRecord: true},
		{name: "no mark and no turn records nothing", opening: WorkspaceOpened()},
		{
			name:     "a mark and a turn in flight records nothing",
			opening:  ResumeFrom(Pointers{Main: &conversationv1.HistoryPointer{Value: "ptr-main"}}),
			inFlight: "turn-1",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := startHarness(t, Session{Opening: tt.opening}, nil)
			h.session = h.client.NextSessionOpen(t)

			// Act.
			h.sendSessionStarted(t, sessionStarted(tt.inFlight))
			h.client.NextAgentOpenFor(t, "")

			// Assert.
			if got := h.hasRecord("info", "daemon.sessionwatcher.main_watch_tail_only_at_attach"); got != tt.wantRecord {
				t.Fatalf("tail_only-at-attach record logged = %v, want %v", got, tt.wantRecord)
			}
			if tt.wantRecord {
				if got := h.recordContext(t, "info", "daemon.sessionwatcher.main_watch_tail_only_at_attach")["turn_id"]; got != tt.inFlight {
					t.Fatalf("the record names turn %v, want %s", got, tt.inFlight)
				}
			}
		})
	}
}

// ---------------------------------------------------------------------------
// A shim that dies on its own ends the turn it was running
// ---------------------------------------------------------------------------

// TestAShimDeathEndsTheTurnItCut covers what a death does to the turn in
// flight: an unordered death ends it truthfully (the queue hears the agent
// process died, and its door draws that ending) BEFORE the departure is told;
// a death
// this daemon ordered, or one with nothing running, ends nothing here.
func TestAShimDeathEndsTheTurnItCut(t *testing.T) {
	tests := []struct {
		name      string
		turn      string
		standDown bool
		wantCut   bool
	}{
		{name: "a death under a running turn ends it", turn: "turn-1", wantCut: true},
		{name: "a death this daemon ordered ends nothing here", turn: "turn-1", standDown: true},
		{name: "a death with no turn running ends nothing", turn: ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted(tt.turn)})
			h.quiet()
			if tt.standDown {
				h.client.StandDown()
			}
			h.client.SetReaped(shimclient.ExitInfo{PID: 4242, Code: 1})

			// Act.
			h.client.Links <- shimclient.LinkDead
			h.awaitDeparture(t)

			// Assert: everything the death told was told before its departure.
			seen := h.rec.drain()
			ended, cut := find(seen, "lifecycle.OnTurnEnded")
			if cut != tt.wantCut {
				t.Fatalf("turn end told = %v, want %v; saw %v", cut, tt.wantCut, names(seen))
			}
			if hasEvent(seen, "feed.OnSessionUpdate") {
				t.Fatalf("the watcher drew a query death; the door draws the agent process's death instead")
			}
			if !tt.wantCut {
				return
			}
			if ended.turn == nil || *ended.turn != ids.TurnID(tt.turn) || ended.close != wsm.CloseAgentDied {
				t.Fatalf("turn end = (%v, %v), want %s agent_died", ended.turn, ended.close, tt.turn)
			}
			if h.w.TurnInFlight() != nil {
				t.Fatal("the cut turn still stands in flight")
			}
		})
	}
}

// TestACutTurnIsRecordedAtInfo covers the watcher's record of the cut.
func TestACutTurnIsRecordedAtInfo(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.quiet()
	h.client.SetReaped(shimclient.ExitInfo{PID: 4242, Code: 1})

	// Act.
	h.client.Links <- shimclient.LinkDead
	h.awaitDeparture(t)

	// Assert.
	if got := h.recordContext(t, "info", "daemon.sessionwatcher.turn_cut")["turn_id"]; got != "turn-1" {
		t.Fatalf("the INFO record names turn %v, want turn-1", got)
	}
}

// TestAShimDeathTellsTheFeedTheTurnItCut covers the one feed fact the death
// states: the turn it cut, so the queue's door has a turn to draw the ending
// under even when no frame of it was ever routed.
func TestAShimDeathTellsTheFeedTheTurnItCut(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("turn-1")})
	h.quiet()
	h.client.SetReaped(shimclient.ExitInfo{PID: 4242, Code: 1})

	// Act.
	h.client.Links <- shimclient.LinkDead
	h.awaitDeparture(t)

	// Assert.
	if !hasEvent(h.rec.drain(), "feed.OnTurnOpened") {
		t.Fatal("the feed was not told the turn the death cut")
	}
}

// ---------------------------------------------------------------------------
// No shim I/O is ever performed under the watcher's lock
// ---------------------------------------------------------------------------

// withinDeadline runs f on a goroutine of its own and fails the test if it
// does not return: a call waiting on a wedged watcher's mutex never does, and
// the test must fail rather than hang with it.
func withinDeadline(t *testing.T, what string, f func()) {
	t.Helper()
	done := make(chan struct{})
	go func() {
		defer close(done)
		f()
	}()
	select {
	case <-done:
	case <-time.After(waitDeadline):
		t.Fatalf("%s never returned: the watcher's lock is held across a watch open", what)
	}
}

// relinkWith severs the session stream and brings the link back, which
// re-opens the whole fleet; the caller takes the re-opened streams itself,
// because one of them may be held by a gate.
func (h *harness) relinkWith(t *testing.T) {
	t.Helper()
	h.session.Fail(errors.New("connection reset"))
	h.rec.until(t, "sidebar.OnLink")
	h.client.LinkBack()
}

// TestAHungWatchOpenHoldsNoLock is the 2026-09-27T14:00:44 wedge. A detached
// shell's WatchBash open never got its first frame from the shim, the open was
// made under the watcher's mutex, and for eighteen minutes TurnInFlight -- and
// through it every SubmitPrompt for the workspace -- and every other stream's
// routing waited on that mutex. Every kind of open is held here, forever, and
// the watcher must go on answering and routing around it.
func TestAHungWatchOpenHoldsNoLock(t *testing.T) {
	tests := []struct {
		name string
		// gate arranges the open that will hang.
		gate func(c *watchtest.Client) *watchtest.Gate
		// provoke makes the watcher decide that open.
		provoke func(t *testing.T, h *harness)
	}{
		{
			name: "a detached shell's WatchBash",
			gate: func(c *watchtest.Client) *watchtest.Gate { return c.GateIn(&c.BashGate, true) },
			provoke: func(t *testing.T, h *harness) {
				h.main.Send(t, entryFrame(frameDetached("main-1", createdWork("w-1", bashWork()))))
			},
		},
		{
			name: "a detached subagent's WatchAgent",
			gate: func(c *watchtest.Client) *watchtest.Gate { return c.GateIn(&c.AgentGate, true) },
			provoke: func(t *testing.T, h *harness) {
				h.main.Send(t, entryFrame(frameDetached("main-1", createdWork("w-1", subagentWork("sub-1")))))
			},
		},
		{
			name: "the session's WatchSession re-open",
			gate: func(c *watchtest.Client) *watchtest.Gate { return c.GateIn(&c.SessionGate, true) },
			provoke: func(t *testing.T, h *harness) {
				h.relinkWith(t)
				open := h.client.NextAgentOpenFor(t, "")
				h.main, h.mainReq = open.Stream, open.Req
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("turn-1")})
			h.quiet()
			g := tt.gate(h.client)

			// Act: the open is made, and the shim never answers it.
			tt.provoke(t, h)
			g.AwaitBlocked(t)

			// Assert: the prompt queue's read answers, and another stream's
			// frames route.
			var inFlight *ids.TurnID
			withinDeadline(t, "TurnInFlight", func() { inFlight = h.w.TurnInFlight() })
			if inFlight == nil || *inFlight != "turn-1" {
				t.Fatalf("TurnInFlight = %v, want turn-1", inFlight)
			}
			withinDeadline(t, "LiveWork", func() { h.w.LiveWork() })
			withinDeadline(t, "routing a main-watch frame", h.quiet)
		})
	}
}

// TestAStaleWatchOpenIsNeverInstalled pins the other half of the off-lock
// open: an open the fleet stopped wanting while it was in flight -- the fleet
// closed, re-opened in a new generation, or reaped the watch -- is DISCARDED
// when it completes, and the stream it got is closed rather than consumed.
func TestAStaleWatchOpenIsNeverInstalled(t *testing.T) {
	tests := []struct {
		name string
		// honorCtx is whether the held open ends with its context.
		honorCtx bool
		// act makes the held open stale and lets it complete, answering the
		// stream a re-open installed in its place, if any.
		act func(t *testing.T, h *harness, g *watchtest.Gate) *watchtest.Stream[*conversationv1.AgentBash]
		// assert checks what became of it.
		assert func(t *testing.T, h *harness, fresh *watchtest.Stream[*conversationv1.AgentBash])
	}{
		{
			name:     "an open that succeeds after Close is closed, not installed",
			honorCtx: false,
			act: func(t *testing.T, h *harness, g *watchtest.Gate) *watchtest.Stream[*conversationv1.AgentBash] {
				closed := make(chan struct{})
				go func() {
					defer close(closed)
					_ = h.w.Close()
				}()
				// Close closes the main stream only after it has marked the
				// fleet closed, so from here the held open is stale.
				select {
				case <-h.main.Closed:
				case <-time.After(waitDeadline):
					t.Fatal("Close never closed the standing streams")
				}
				close(g.Release)
				select {
				case <-closed:
				case <-time.After(waitDeadline):
					t.Fatal("Close never joined the completed open")
				}
				return nil
			},
			assert: func(t *testing.T, h *harness, _ *watchtest.Stream[*conversationv1.AgentBash]) {
				stale := h.client.NextBashOpen(t)
				if !stale.Stream.IsClosed() {
					t.Fatal("the stale open's stream was left open")
				}
				h.w.mu.Lock()
				defer h.w.mu.Unlock()
				if s := h.w.shells["w-1"]; s == nil || s.stream != nil {
					t.Fatalf("shell watch = %+v, want the entry with no stream installed", s)
				}
			},
		},
		{
			name:     "an open that succeeds after a re-open is closed, not installed",
			honorCtx: false,
			act: func(t *testing.T, h *harness, g *watchtest.Gate) *watchtest.Stream[*conversationv1.AgentBash] {
				h.relinkWith(t)
				h.session = h.client.NextSessionOpen(t)
				open := h.client.NextAgentOpenFor(t, "")
				h.main, h.mainReq = open.Stream, open.Req
				// The re-open's own shell open is not held: the gate held one.
				fresh := h.client.NextBashOpen(t)
				close(g.Release)
				h.client.SettleOpens()
				return fresh.Stream
			},
			assert: func(t *testing.T, h *harness, fresh *watchtest.Stream[*conversationv1.AgentBash]) {
				stale := h.client.NextBashOpen(t)
				if !stale.Stream.IsClosed() {
					t.Fatal("the stale open's stream was left open")
				}
				h.w.mu.Lock()
				defer h.w.mu.Unlock()
				s := h.w.shells["w-1"]
				installed, ok := s.stream.(*ticketedStream[*conversationv1.AgentBash])
				if !ok || installed.Stream != shimclient.Stream[*conversationv1.AgentBash](fresh) {
					t.Fatalf("installed shell stream = %v, want the re-open's own", s.stream)
				}
			},
		},
		{
			name:     "an open still hung at Close is cancelled and discarded",
			honorCtx: true,
			act: func(t *testing.T, h *harness, g *watchtest.Gate) *watchtest.Stream[*conversationv1.AgentBash] {
				withinDeadline(t, "Close", func() { _ = h.w.Close() })
				return nil
			},
			assert: func(t *testing.T, h *harness, _ *watchtest.Stream[*conversationv1.AgentBash]) {
				if !h.hasRecord("info", "daemon.sessionwatcher.open_discarded") {
					t.Fatalf("a cancelled open logged %v, want an info discard record", h.log.Records())
				}
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a detached shell whose open the shim holds.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()
			g := h.client.GateIn(&h.client.BashGate, tt.honorCtx)
			h.route(h.main, entryFrame(frameDetached("main-1", createdWork("w-1", bashWork()))))
			g.AwaitBlocked(t)

			// Act.
			fresh := tt.act(t, h, g)

			// Assert.
			tt.assert(t, h, fresh)
		})
	}
}

// TestAReapedWatchReleasesItsHungOpen pins that a watch reaped while its open
// hangs does not leave that open waiting for the watcher's close: the reap
// cancels it, and its completion is discarded.
func TestAReapedWatchReleasesItsHungOpen(t *testing.T) {
	// Arrange: a spawned subagent whose open the shim holds, then detached.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	g := h.client.GateIn(&h.client.AgentGate, true)
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(subagentActivity("spawn-1", "sub-1")))))
	g.AwaitBlocked(t)
	h.route(h.main, entryFrame(frameDetached("main-1", detachedWork("w-1", "spawn-1", subagentKind("sub-1")))))

	// Act: the detached run settles, which reaps its watch.
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(settledSubagentActivity("spawn-1", false)))))

	// Assert.
	withinDeadline(t, "the reaped watch's open", h.client.SettleOpens)
	if !h.hasRecord("info", "daemon.sessionwatcher.open_discarded") {
		t.Fatalf("the reaped watch's open logged %v, want an info discard record", h.log.Records())
	}
}

// fakeStalls is a lockwatch.Registry that records what it was asked.
type fakeStalls struct {
	mu        sync.Mutex
	watched   []watchedLock
	unwatched int
}

type watchedLock struct {
	m    *lockwatch.Mutex
	lock string
	ws   ids.WorkspaceID
}

func (f *fakeStalls) Watch(m *lockwatch.Mutex, lock string, ws ids.WorkspaceID, _ dlog.Logger) func() {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.watched = append(f.watched, watchedLock{m: m, lock: lock, ws: ws})
	return func() {
		f.mu.Lock()
		defer f.mu.Unlock()
		f.unwatched++
	}
}

// TestStartWatchesTheWatcherMutex pins that an open watcher's mutex, and the
// lock its view edges are delivered under, are registered with the stall
// watchdog under their names and its workspace.
func TestStartWatchesTheWatcherMutex(t *testing.T) {
	// Arrange.
	stalls := &fakeStalls{}

	// Act.
	h := startHarnessWatched(t, Session{}, nil, stalls)

	// Assert.
	want := []watchedLock{
		{m: &h.w.mu.Mutex, lock: "sessionwatcher.watcher", ws: "ws-1"},
		{m: &h.w.mu.delivering, lock: "sessionwatcher.views", ws: "ws-1"},
	}
	if !reflect.DeepEqual(stalls.watched, want) {
		t.Fatalf("watched = %+v, want %+v", stalls.watched, want)
	}
}

// TestCloseUnwatchesTheWatcherMutex pins unregistration when the workspace's
// watcher is retired, so a closed workspace is not watched forever.
func TestCloseUnwatchesTheWatcherMutex(t *testing.T) {
	// Arrange.
	stalls := &fakeStalls{}
	h := startHarnessWatched(t, Session{}, nil, stalls)

	// Act.
	if err := h.w.Close(); err != nil {
		t.Fatalf("Close: %v", err)
	}

	// Assert.
	if stalls.unwatched != 2 {
		t.Fatalf("unwatched = %d, want 2: the watcher's mutex and its view-delivery lock", stalls.unwatched)
	}
}

// TestAWedgedWatcherMutexIsReportedInTheWorkspaceLog pins the incident end to
// end: the watcher's mutex held past the threshold is ONE ERROR in the
// workspace's own log, naming the lock and the workspace.
func TestAWedgedWatcherMutexIsReportedInTheWorkspaceLog(t *testing.T) {
	// Arrange.
	ticks := make(chan time.Time)
	dog, err := lockwatch.New(lockwatch.Deps{
		Log: dlog.NewTestLogger(), Threshold: 2 * time.Second, Every: time.Second, Ticks: ticks,
		Dump: func() (string, int) { return "goroutine 1 [sync.Mutex.Lock]:", 1 },
	})
	if err != nil {
		t.Fatalf("lockwatch.New: %v", err)
	}
	h := startHarnessWatched(t, Session{}, nil, dog)
	ctx, cancel := context.WithCancel(context.Background())
	done := make(chan error, 1)
	go func() { done <- dog.Run(ctx) }()
	h.w.mu.Lock()
	start := time.Date(2026, 9, 27, 14, 0, 44, 0, time.UTC)

	// Act.
	for i := range 4 {
		ticks <- start.Add(time.Duration(i) * time.Second)
	}
	cancel()
	select {
	case <-done:
	case <-time.After(time.Second):
		t.Fatal("the watchdog did not stop within 1s")
	}
	h.w.mu.Unlock()

	// Assert.
	var stalls []dlog.Record
	for _, r := range h.log.Records() {
		if r.Operation == "daemon.lockwatch.stall" {
			stalls = append(stalls, r)
		}
	}
	if len(stalls) != 1 || stalls[0].Level != dlog.LevelError ||
		stalls[0].Context["lock"] != "sessionwatcher.watcher" || stalls[0].Context["workspace_id"] != "ws-1" {
		t.Fatalf("stall records = %+v, want one ERROR naming the watcher's lock in ws-1", stalls)
	}
}

// ---- a severing heard after the link already came back ----

// linkBackBeforeTheSevering replays the losing order of the 2026-09-28 race:
// the client's redial wins, so runLink consumes redialing and then connected
// while every stream still looks standing, and only then does the watcher
// hear its own session stream end.
func linkBackBeforeTheSevering(t *testing.T, h *harness) {
	t.Helper()
	h.client.Links <- shimclient.LinkRedialing
	h.rec.until(t, "sidebar.OnLink")
	h.client.LinkBack()
	h.rec.until(t, "sidebar.OnLink")
	h.session.Fail(errors.New("connection reset"))
}

func TestTheReopenAfterAReconnectNamesBothConnectionCounts(t *testing.T) {
	// Arrange
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act
	linkBackBeforeTheSevering(t, h)

	// Assert
	h.client.NextSessionOpen(t)
	h.awaitRecord(t, "info", "daemon.sessionwatcher.reopen_after_reconnect")
	for _, r := range h.log.Records() {
		if r.Operation == "daemon.sessionwatcher.reopen_after_reconnect" && r.Context["client_connections"] == uint64(2) && r.Context["fleet_connections"] == uint64(1) {
			return
		}
	}
	t.Fatalf("no record names the fleet's and the client's connection counts; records: %+v", h.log.Records())
}

// The connectivity feed replays bring-up's dialing and connected to a watcher
// that was handed a connected link. That replay announces no new connection,
// so a stream that ends after it degrades and waits like any other.
func TestAReplayedBringUpConnectedIsNotAReconnect(t *testing.T) {
	// Arrange
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.Links <- shimclient.LinkDialing
	h.awaitRecord(t, "debug", "daemon.sessionwatcher.link_replay")
	h.client.Links <- shimclient.LinkConnected
	h.quiet()

	// Act
	h.session.Fail(errors.New("connection reset"))
	awaitLinkChanged(t, h, false)

	// Assert
	h.client.NoSessionOpen(t)
	if h.hasRecord("info", "daemon.sessionwatcher.reopen_after_reconnect") {
		t.Fatal("a replayed bring-up edge was taken for a reconnect")
	}
}

// TestAReplayedConnectedHeardAfterTheSeveringIsNotAReconnect pins the other
// order the replay and a stream's end do not share: the end is heard FIRST,
// so the fleet is degraded when the bring-up's replayed `connected` arrives.
// That edge names no connection newer than the broken fleet's, so it neither
// re-opens the fleet nor paints the link connected. It did both, and
// TestAReplayedBringUpConnectedIsNotAReconnect failed 6 runs in 40.
func TestAReplayedConnectedHeardAfterTheSeveringIsNotAReconnect(t *testing.T) {
	tests := []struct {
		name string
	}{
		{name: "the replayed connected edge follows the severing"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the session stream's end is heard before the replay.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()
			h.session.Fail(errors.New("connection reset"))
			awaitLinkChanged(t, h, false)

			// Act: the bring-up's replayed edges arrive.
			h.client.Links <- shimclient.LinkDialing
			h.client.Links <- shimclient.LinkConnected
			h.awaitRecord(t, "debug", "daemon.sessionwatcher.link_not_a_reconnect")

			// Assert.
			h.client.NoSessionOpen(t)
			if got := h.w.Link(); got != shimclient.LinkRedialing {
				t.Fatalf("link = %v, want redialing: the fleet's streams are still down", got)
			}
		})
	}
}

// TestTurnsTheFactsNameAsWaitingStandInFlightWhenTheTurnAheadEnds covers a
// daemon attaching while a turn of its own waits behind a vendor-started one:
// the facts name the running turn in flight and the rest as waiting, and each
// waiting turn stands in flight, first listed first, when the turn ahead of it
// ends. Told only of the running turn, the watcher went idle at its end while
// the shim went on to run the waiting one.
func TestTurnsTheFactsNameAsWaitingStandInFlightWhenTheTurnAheadEnds(t *testing.T) {
	tests := []struct {
		name    string
		waiting []string
		want    string
	}{
		{name: "one waiting turn stands in flight", waiting: []string{"turn-q"}, want: "turn-q"},
		{name: "the first of two listed runs first", waiting: []string{"turn-q1", "turn-q2"}, want: "turn-q1"},
		{name: "the turn in flight listed as waiting is not stood behind itself", waiting: []string{"turn-v"}, want: ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStartedWaiting("turn-v", tt.waiting...)})
			h.w.SetMainAgent(agentID("main-1"))
			h.quiet()

			// Act.
			endAdopted(h)

			// Assert.
			got := ""
			if turn := h.w.TurnInFlight(); turn != nil {
				got = string(*turn)
			}
			if got != tt.want {
				t.Fatalf("turn in flight = %q, want %q", got, tt.want)
			}
		})
	}
}

// TestATurnTheFactsNameAsWaitingTakesItsOpenEdgesWhenItStandsInFlight covers
// the views: the waiting turn's send reached the shim, so it is accepted, and
// the footer and the feed are given its open edge when it starts to run.
func TestATurnTheFactsNameAsWaitingTakesItsOpenEdgesWhenItStandsInFlight(t *testing.T) {
	tests := []struct {
		name string
		want []string
	}{
		{name: "the footer then the feed", want: []string{"footer.OnTurnOpened", "feed.OnTurnOpened"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStartedWaiting("turn-v", "turn-q")})
			h.w.SetMainAgent(agentID("main-1"))
			h.quiet()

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

// A JOIN THE FACTS NAME (conversation.v1.SessionStarted.turns_joining) is held
// as the join OnTurnJoining stood: a daemon re-attaching while a peer-sent join
// waited closed it as ended unobserved, then met its fold as a turn it was not
// holding (2026-12-05).

// joinsAtAttachHarness is a watcher whose facts name turn-1 in flight and
// JOINING sent to join it.
func joinsAtAttachHarness(t *testing.T, joining ...string) *harness {
	t.Helper()
	h := newHarness(t, Session{Started: sessionStartedJoining("turn-1", joining...)})
	h.w.SetMainAgent(agentID("main-1"))
	h.quiet()
	return h
}

func TestAJoinTheFactsNameIsEndedFoldedByItsFoldedPromptRow(t *testing.T) {
	// Arrange.
	h := joinsAtAttachHarness(t, "turn-2")

	// Act.
	got := h.route(h.main, entryFoldedPrompt("turn-2", "turn-1", "main-1"))

	// Assert.
	ended := requireEvent(t, got, "lifecycle.OnTurnEnded")
	if ended.turn == nil || *ended.turn != "turn-2" || ended.close != wsm.CloseFolded {
		t.Fatalf("turn ended = (%v, %v), want turn-2 folded", ended.turn, ended.close)
	}
	if h.hasRecord("info", "daemon.sessionwatcher.turn_folded_unheld") {
		t.Fatalf("records = %+v, want the fold met as a join this watcher holds", h.log.Records())
	}
}

func TestJoinsTheFactsNameStandInFlightOldestFirstWhenTheTurnAheadEnds(t *testing.T) {
	tests := []struct {
		name    string
		joining []string
		want    string
	}{
		{name: "one join stands in flight", joining: []string{"turn-2"}, want: "turn-2"},
		{name: "the first of two sent runs first", joining: []string{"turn-2", "turn-3"}, want: "turn-2"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := joinsAtAttachHarness(t, tt.joining...)

			// Act.
			endTurn1(h)

			// Assert.
			got := ""
			if turn := h.w.TurnInFlight(); turn != nil {
				got = string(*turn)
			}
			if got != tt.want {
				t.Fatalf("turn in flight = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestAJoinTheFactsNameTakesItsOpenEdgesWhenItStandsInFlight(t *testing.T) {
	// Arrange.
	h := joinsAtAttachHarness(t, "turn-2")

	// Act.
	got := endTurn1(h)

	// Assert.
	var opened []string
	for _, e := range got {
		if (e.name() == "footer.OnTurnOpened" || e.name() == "feed.OnTurnOpened") && e.detail == "turn-2" {
			opened = append(opened, e.name())
		}
	}
	if want := []string{"footer.OnTurnOpened", "feed.OnTurnOpened"}; !slices.Equal(opened, want) {
		t.Fatalf("open edges for turn-2 = %v, want %v", opened, want)
	}
}

func TestAJoinTheFactsNameIsRecordedRestoredAtInfo(t *testing.T) {
	// Arrange, Act.
	h := joinsAtAttachHarness(t, "turn-2")

	// Assert.
	if got := h.recordContext(t, "info", "daemon.sessionwatcher.turn_joining_restored")["turn_id"]; got != "turn-2" {
		t.Fatalf("the INFO record names turn %v, want turn-2", got)
	}
}

func TestAJoinOpenAtAttachIsKeptOpenAndNeverClosedUnobserved(t *testing.T) {
	// Arrange.
	h := startHarness(t, Session{OpenAtAttach: openRows("turn-1", "turn-2")}, nil)
	h.session = h.client.NextSessionOpen(t)

	// Act.
	h.sendSessionStarted(t, sessionStartedJoining("turn-1", "turn-2"))
	h.sendSessionUpdate(t, compactingUpdate())
	seen := h.rec.until(t, "footer.OnSessionUpdate")

	// Assert.
	if _, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.sessionwatcher.turn_open_at_attach",
		Match: func(r dlog.Record) bool { return r.Context["turn_id"] == "turn-2" }}); !ok {
		t.Fatalf("records = %+v, want turn-2 kept open at INFO", h.log.Records())
	}
	if got := unobservedTurns(seen); len(got) != 0 {
		t.Fatalf("turns closed as ended unobserved = %v, want none", got)
	}
}

// restoredJoins answers, in order, the "turn<-into" of every restored join in
// SEEN the lifecycle sink was handed.
func restoredJoins(seen []event) []string {
	var out []string
	for _, e := range seen {
		if e.name() == "lifecycle.OnJoiningRestored" && e.turn != nil {
			out = append(out, string(*e.turn)+"<-"+e.detail)
		}
	}
	return out
}

func TestJoinsTheFactsNameAreHandedToTheLifecycleSinkInOrder(t *testing.T) {
	tests := []struct {
		name    string
		joining []string
		want    []string
	}{
		{name: "one join", joining: []string{"turn-2"}, want: []string{"turn-2<-turn-1"}},
		{name: "two joins in the order sent", joining: []string{"turn-2", "turn-3"}, want: []string{"turn-2<-turn-1", "turn-3<-turn-1"}},
		{name: "no join with no id or naming the turn in flight", joining: []string{"", "turn-1", "turn-2"}, want: []string{"turn-2<-turn-1"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange, Act.
			h := newHarness(t, Session{Started: sessionStartedJoining("turn-1", tt.joining...)})

			// Assert.
			if got := restoredJoins(h.rec.drain()); !slices.Equal(got, tt.want) {
				t.Fatalf("restored joins = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestAJoinTheReannouncedFactsNameIsHandedOverBeforeItsFold(t *testing.T) {
	// Arrange: a pure attach, whose facts arrive on the session stream.
	h := newHarnessAttachingPurely(t)
	started := sessionStartedJoining("turn-1", "turn-2")
	started.MainAgent = &conversationv1.AgentId{Value: "main-1"}
	h.sendSessionStarted(t, started)
	open := h.client.NextAgentOpenFor(t, "")
	h.main, h.mainReq = open.Stream, open.Req

	// Act.
	seen := append(h.rec.drain(), h.route(h.main, entryFoldedPrompt("turn-2", "turn-1", "main-1"))...)

	// Assert.
	restoredAt, foldedAt := -1, -1
	for i, e := range seen {
		switch {
		case e.name() == "lifecycle.OnJoiningRestored" && e.turn != nil && *e.turn == "turn-2":
			restoredAt = i
		case e.name() == "lifecycle.OnTurnEnded" && e.turn != nil && *e.turn == "turn-2":
			foldedAt = i
		}
	}
	if restoredAt < 0 || foldedAt < 0 || restoredAt > foldedAt {
		t.Fatalf("restored at %d, folded at %d in %v; want the restore handed over before the fold", restoredAt, foldedAt, names(seen))
	}
}

func TestATurnEndWaitsForAFlushHandingOverRestoredJoins(t *testing.T) {
	// Arrange: one flush is inside the sink with a restored join while a turn
	// end is recorded for another.
	h := newHarnessAttachingPurely(t)
	entered, release := make(chan struct{}), make(chan struct{})
	h.lifecycle.onJoiningRestored = func() {
		close(entered)
		<-release
	}
	releasedFirst := make(chan bool, 1)
	h.lifecycle.onTurnEnded = func() {
		select {
		case <-release:
			releasedFirst <- true
		default:
			releasedFirst <- false
		}
	}
	h.w.mu.Lock()
	h.w.pendingJoinsRestored = append(h.w.pendingJoinsRestored, restoredJoin{turn: "turn-2", into: "turn-1"})
	h.w.mu.Unlock()
	restoring := make(chan struct{})
	go func() {
		defer close(restoring)
		h.w.flushTurnEnds()
	}()
	<-entered
	h.w.mu.Lock()
	h.w.pendingTurnEnds = append(h.w.pendingTurnEnds, endedTurn{turn: "turn-2", how: wsm.CloseFolded})
	h.w.mu.Unlock()
	ending := make(chan struct{})
	go func() {
		defer close(ending)
		h.w.flushTurnEnds()
	}()

	// Act.
	close(release)
	<-restoring
	<-ending

	// Assert.
	if !<-releasedFirst {
		t.Fatal("the turn end was handed over while the restored join was still being handed over")
	}
}

// TestMalformedWaitingTurnsInTheFactsAreErrors covers the shapes the
// facts must never take: turns waiting behind or joining no turn in flight,
// a waiting or joining turn with no id, and the turn in flight joining
// itself. Each is recorded at ERROR and stood behind nothing.
func TestMalformedWaitingTurnsInTheFactsAreErrors(t *testing.T) {
	tests := []struct {
		name      string
		started   *conversationv1.SessionStarted
		operation string
	}{
		{
			name:      "turns waiting behind no turn in flight",
			started:   sessionStartedWaiting("", "turn-q"),
			operation: "daemon.sessionwatcher.turns_waiting_unanchored",
		},
		{
			name:      "a waiting turn with no id",
			started:   sessionStartedWaiting("turn-v", ""),
			operation: "daemon.sessionwatcher.turn_waiting_unidentified",
		},
		{
			name:      "turns joining no turn in flight",
			started:   sessionStartedJoining("", "turn-2"),
			operation: "daemon.sessionwatcher.turns_waiting_unanchored",
		},
		{
			name:      "a joining turn with no id",
			started:   sessionStartedJoining("turn-1", ""),
			operation: "daemon.sessionwatcher.turn_joining_unidentified",
		},
		{
			name:      "the turn in flight listed as joining itself",
			started:   sessionStartedJoining("turn-1", "turn-1"),
			operation: "daemon.sessionwatcher.turn_joining_in_flight",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange, Act.
			h := newHarness(t, Session{Started: tt.started})

			// Assert.
			if !h.hasRecord("error", tt.operation) {
				t.Fatalf("no ERROR %s was recorded", tt.operation)
			}
		})
	}
}

// TestASessionThisDaemonIsEndingOpensNoWatch pins that no watch is opened on
// a shim this daemon has asked to stand down: the shim is closing every stream
// it serves, so the open could only race its exit and come back EOF.
//
// MEASURED, deploy 2026-09-29T17:15:29: a WatchAgent opened after the
// successor's bounce stood a stale shim down was refused with "incomplete
// envelope: unexpected EOF" and recorded as two ERRORs.
func TestASessionThisDaemonIsEndingOpensNoWatch(t *testing.T) {
	tests := []struct {
		name string
		// decide asks the watcher to open one watch.
		decide func(w *watcher)
		// noOpen asserts the fake was asked for no open of that verb.
		noOpen func(t *testing.T, c *watchtest.Client)
	}{
		{
			name:   "WatchAgent",
			decide: func(w *watcher) { w.openAgentStreamLocked(&agentWatch{id: agentID("sub-1")}) },
			noOpen: func(t *testing.T, c *watchtest.Client) { c.NoAgentOpen(t) },
		},
		{
			name:   "WatchBash",
			decide: func(w *watcher) { w.openShellStreamLocked(&shellWatch{work: workID("w-1")}) },
			noOpen: func(t *testing.T, c *watchtest.Client) { c.NoBashOpen(t) },
		},
		{
			name:   "WatchSession",
			decide: func(w *watcher) { w.openSessionLocked() },
			noOpen: func(t *testing.T, c *watchtest.Client) { c.NoSessionOpen(t) },
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()
			h.client.StandDown()

			// Act.
			h.w.mu.Lock()
			tt.decide(h.w)
			h.w.mu.Unlock()

			// Assert.
			tt.noOpen(t, h.client)
			if !h.hasRecord("debug", "daemon.sessionwatcher.open_skipped") {
				t.Fatalf("the skipped open logged %v, want a debug open_skipped record", h.log.Records())
			}
		})
	}
}

// TestAStandDownStillAwaitingItsAnswerSkipsNoOpen pins the open on a SETTLED
// stand-down (2026-11-18, send-slack-link-formatting): while a KillSession
// awaits the shim's answer, the shim may refuse and serve on, and an open
// skipped then was never made, so a new subagent's watch never opened and its
// shell was drawn in no feed. Only a settled stand-down skips an open.
func TestAStandDownStillAwaitingItsAnswerSkipsNoOpen(t *testing.T) {
	tests := []struct {
		name   string
		decide func(w *watcher)
		opened func(t *testing.T, c *watchtest.Client)
	}{
		{
			name:   "WatchAgent",
			decide: func(w *watcher) { w.openAgentStreamLocked(&agentWatch{id: agentID("sub-1")}) },
			opened: func(t *testing.T, c *watchtest.Client) { c.NextAgentOpen(t) },
		},
		{
			name:   "WatchBash",
			decide: func(w *watcher) { w.openShellStreamLocked(&shellWatch{work: workID("w-1")}) },
			opened: func(t *testing.T, c *watchtest.Client) { c.NextBashOpen(t) },
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a KillSession is in flight, its answer unread.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()
			h.client.Mu.Lock()
			h.client.StandDownLatched, h.client.AskedOnly = true, true
			h.client.Mu.Unlock()

			// Act.
			h.w.mu.Lock()
			tt.decide(h.w)
			h.w.mu.Unlock()

			// Assert.
			tt.opened(t, h.client)
		})
	}
}

// TestAnOpenInFlightWhenTheStandDownIsAskedEndsWithTheTeardown pins the other
// half: an open decided BEFORE the stand-down was asked is still in flight
// when the shim closes on its way out. Its failure is classified by the
// stand-down latch, as an installed stream's end is, so it neither severs the
// link nor raises a refusal fault.
func TestAnOpenInFlightWhenTheStandDownIsAskedEndsWithTheTeardown(t *testing.T) {
	eof := refusedOpenError("WatchAgent", connect.CodeInvalidArgument, "protocol error: incomplete envelope: unexpected EOF")
	tests := []struct {
		name      string
		procedure string
		// arrange gates the verb's next open and sets the error it answers.
		arrange func(c *watchtest.Client) *watchtest.Gate
		decide  func(w *watcher)
		// operation is the record a severing or refusal would carry.
		operation string
	}{
		{
			name:      "a WatchAgent the shim answers with EOF",
			procedure: "WatchAgent",
			arrange: func(c *watchtest.Client) *watchtest.Gate {
				c.SetAgentErr(eof)
				return c.GateIn(&c.AgentGate, false)
			},
			decide:    func(w *watcher) { w.openAgentStreamLocked(&agentWatch{id: agentID("sub-1")}) },
			operation: "daemon.sessionwatcher.watch_agent",
		},
		{
			name:      "a WatchAgent the shim refuses as not_found",
			procedure: "WatchAgent",
			arrange: func(c *watchtest.Client) *watchtest.Gate {
				c.SetAgentErr(refusedOpenError("WatchAgent", connect.CodeNotFound, "no such book"))
				return c.GateIn(&c.AgentGate, false)
			},
			decide:    func(w *watcher) { w.openAgentStreamLocked(&agentWatch{id: agentID("sub-1")}) },
			operation: "daemon.sessionwatcher.watch_agent",
		},
		{
			name:      "a WatchBash the shim answers with EOF",
			procedure: "WatchBash",
			arrange: func(c *watchtest.Client) *watchtest.Gate {
				c.SetBashErr(eof)
				return c.GateIn(&c.BashGate, false)
			},
			decide:    func(w *watcher) { w.openShellStreamLocked(&shellWatch{work: workID("w-1")}) },
			operation: "daemon.sessionwatcher.watch_bash",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the open is decided and held by the shim.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()
			g := tt.arrange(h.client)
			h.w.mu.Lock()
			tt.decide(h.w)
			h.w.mu.Unlock()
			g.AwaitBlocked(t)

			// Act: the stand-down is asked, then the shim fails the open on
			// its way out.
			h.client.StandDown()
			close(g.Release)
			h.client.AwaitRefusedOpen(t, tt.procedure)

			// Assert.
			if !h.hasRecord("debug", "daemon.sessionwatcher.open_ended") {
				t.Fatalf("the failed open logged %v, want a debug open_ended record", h.log.Records())
			}
			for _, level := range []string{"error", "warn", "info"} {
				if h.hasRecord(level, tt.operation) {
					t.Fatalf("the failed open inside the teardown was recorded at %s as %s", level, tt.operation)
				}
			}
			if !h.w.Connected() {
				t.Fatal("an open that failed inside an ordered teardown severed the link")
			}
		})
	}
}

// openRows is the adoption's snapshot of open turn rows, each started at the
// fixed attachStart.
func openRows(turns ...ids.TurnID) []OpenTurn {
	rows := make([]OpenTurn, 0, len(turns))
	for _, turn := range turns {
		rows = append(rows, OpenTurn{ID: turn, StartedAt: attachStart})
	}
	return rows
}

// attachStart is when every snapshot row in these tests was opened.
var attachStart = time.Date(2026, 9, 29, 12, 0, 0, 0, time.UTC)

// TestARunningTurnFoundAtAttachStandsOnTheViews pins that the turn an adopted
// shim is running is told to the footer and the roster, with its row's own
// start when the daemon holds one. Without it a daemon that took a busy
// workspace over drew it idle until the turn ended (owner report, 2026-09-29).
func TestARunningTurnFoundAtAttachStandsOnTheViews(t *testing.T) {
	tests := []struct {
		name         string
		openAtAttach []ids.TurnID
		inFlight     string
		want         string
	}{
		{name: "a running turn with a row stands from the row's start", openAtAttach: []ids.TurnID{"turn-1"}, inFlight: "turn-1", want: "turn-1|2026-09-29T12:00:00Z"},
		{name: "a running turn with no row stands with no known start", inFlight: "turn-3", want: "turn-3|start-unknown"},
		{name: "an idle shim stands nothing", openAtAttach: []ids.TurnID{"turn-1"}, want: ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := startHarness(t, Session{OpenAtAttach: openRows(tt.openAtAttach...)}, nil)
			h.session = h.client.NextSessionOpen(t)

			// Act.
			h.sendSessionStarted(t, sessionStartedWaiting(tt.inFlight))
			h.sendSessionUpdate(t, compactingUpdate())
			seen := h.rec.until(t, "footer.OnSessionUpdate")

			// Assert.
			for _, sink := range []string{"footer", "sidebar"} {
				got := ""
				for _, ev := range seen {
					if ev.sink == sink && ev.method == "OnTurnRunningAtAttach" {
						got = ev.detail
					}
				}
				if got != tt.want {
					t.Fatalf("%s running-at-attach = %q, want %q", sink, got, tt.want)
				}
			}
		})
	}
}

// TestARunningTurnFoundAtAttachCarriesItsOpenItemsToTheFooter pins that the
// main agent's items the session's facts state open reach the footer with the
// running turn, so a call running across the attach reads as running rather
// than as the vendor gone silent (2026-12-01).
func TestARunningTurnFoundAtAttachCarriesItsOpenItemsToTheFooter(t *testing.T) {
	tests := []struct {
		name  string
		units []string
		want  string
	}{
		{name: "an open call", units: []string{"u-bash"}, want: "turn-1|start-unknown|open:u-bash"},
		{name: "open items in the order they surfaced", units: []string{"u-bash", "u-read"}, want: "turn-1|start-unknown|open:u-bash|open:u-read"},
		{name: "no open item", want: "turn-1|start-unknown"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := startHarness(t, Session{}, nil)
			h.session = h.client.NextSessionOpen(t)
			started := sessionStartedWaiting("turn-1")
			for _, unit := range tt.units {
				started.OpenActivity = append(started.OpenActivity, &conversationv1.SessionOpenActivity{
					Activity: &conversationv1.AgentActivity{ActivityId: &conversationv1.AgentActivityId{Value: unit}},
				})
			}

			// Act.
			h.sendSessionStarted(t, started)
			h.sendSessionUpdate(t, compactingUpdate())
			seen := h.rec.until(t, "footer.OnSessionUpdate")

			// Assert.
			got := ""
			for _, ev := range seen {
				if ev.sink == "footer" && ev.method == "OnTurnRunningAtAttach" {
					got = ev.detail
				}
			}
			if got != tt.want {
				t.Fatalf("footer running-at-attach = %q, want %q", got, tt.want)
			}
		})
	}
}

// TestAnAskOpenAtAttachStandsOnTheGateViews pins that every ask the session's
// facts name open reaches the footer, the roster and the merge queue as its
// live start would have, while the feed and the host are not told again.
// Without it a daemon that took a workspace over mid-question drew the running
// turn `working`, red, until the answer (owner report, 2026-10-08).
func TestAnAskOpenAtAttachStandsOnTheGateViews(t *testing.T) {
	tests := []struct {
		name string
		ask  *conversationv1.SessionOpenAsk
		want []string
	}{
		{
			name: "an open consent ask",
			ask: &conversationv1.SessionOpenAsk{Agent: agentID("main-1"), Ask: &conversationv1.SessionOpenAsk_Permission{
				Permission: permissionUpdate("p-1", "act-1", "Claude wants to read foo.txt", "Read file").GetPermission()}},
			want: []string{"footer.OnPermission", "merge.OnPermission", "sidebar.OnPermission"},
		},
		{
			name: "an open question batch",
			ask: &conversationv1.SessionOpenAsk{Agent: agentID("main-1"), Ask: &conversationv1.SessionOpenAsk_Question{
				Question: questionUpdate("q-1", "Pick", "Which?").GetQuestion()}},
			want: []string{"footer.OnQuestion", "merge.OnQuestion"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := startHarnessSinks(t, Session{}, nil, nil, &mergeSink{})
			h.session = h.client.NextSessionOpen(t)
			started := sessionStarted("turn-1")
			started.OpenAsks = []*conversationv1.SessionOpenAsk{tt.ask}

			// Act
			h.sendSessionStarted(t, started)
			h.sendSessionUpdate(t, compactingUpdate())
			seen := h.rec.until(t, "footer.OnSessionUpdate")

			// Assert
			var asks []string
			for _, ev := range seen {
				switch ev.method {
				case "OnPermission", "OnQuestion", "OnNotification", "NeedsInput":
					asks = append(asks, ev.name())
				}
			}
			if !slices.Equal(asks, tt.want) {
				t.Fatalf("ask edges = %v, want %v", asks, tt.want)
			}
			if !h.hasRecord("info", "daemon.sessionwatcher.open_ask_at_attach") {
				t.Fatalf("records = %v, want an info open_ask_at_attach", h.log.Records())
			}
		})
	}
}

// TestAnAskTheFactsNameThatIsNotOpenIsRefusedLoudly pins that a settled ask
// in SessionStarted.open_asks is a producer defect: nothing is stood for it and
// it is recorded at ERROR.
func TestAnAskTheFactsNameThatIsNotOpenIsRefusedLoudly(t *testing.T) {
	// Arrange
	h := startHarnessSinks(t, Session{}, nil, nil, &mergeSink{})
	h.session = h.client.NextSessionOpen(t)
	started := sessionStarted("turn-1")
	started.OpenAsks = []*conversationv1.SessionOpenAsk{{Agent: agentID("main-1"), Ask: &conversationv1.SessionOpenAsk_Question{
		Question: questionSettledUpdate("q-1").GetQuestion()}}}

	// Act
	h.sendSessionStarted(t, started)
	h.sendSessionUpdate(t, compactingUpdate())
	seen := h.rec.until(t, "footer.OnSessionUpdate")

	// Assert
	if hasEvent(seen, "footer.OnQuestion") || hasEvent(seen, "merge.OnQuestion") {
		t.Fatalf("events = %v, want no ask stood for a settled one", names(seen))
	}
	if !h.hasRecord("error", "daemon.sessionwatcher.open_ask_malformed") {
		t.Fatalf("records = %v, want an error open_ask_malformed", h.log.Records())
	}
}

// TestATurnThisWatcherOpenedIsNotStoodAsFoundAtAttach pins that the facts
// naming a turn this watcher's own delivery opened tell the views nothing new:
// the queue already stood it.
func TestATurnThisWatcherOpenedIsNotStoodAsFoundAtAttach(t *testing.T) {
	// Arrange.
	h := startHarness(t, Session{}, nil)
	h.session = h.client.NextSessionOpen(t)
	h.w.OnTurnOpening("ws-1", "turn-7")

	// Act.
	h.sendSessionStarted(t, sessionStartedWaiting("turn-7"))
	h.sendSessionUpdate(t, compactingUpdate())
	seen := h.rec.until(t, "footer.OnSessionUpdate")

	// Assert.
	if hasEvent(seen, "footer.OnTurnRunningAtAttach") || hasEvent(seen, "sidebar.OnTurnRunningAtAttach") {
		t.Fatalf("events = %v, want no running-at-attach for the watcher's own turn", names(seen))
	}
}

// ---- one death, one error: what the death takes down attributes to it ----

// deathStaging says when, relative to a stream's end, the client decides its
// shim died.
type deathStaging int

const (
	// diedBefore: the exit was decided before the stream ended.
	diedBefore deathStaging = iota
	// exitingUnreaped: the stream ended while the process reads exiting and
	// its reap is not in, the order a SIGKILL's EOF and its reap race in.
	exitingUnreaped
)

// stage arranges the fake client's death verdict per staging.
func (s deathStaging) stage(c *watchtest.Client) {
	exit := shimclient.ExitInfo{PID: 4242, Code: 9}
	switch s {
	case diedBefore:
		c.SetReaped(exit)
	case exitingUnreaped:
		c.Mu.Lock()
		c.Exiting = &exit
		c.Mu.Unlock()
	}
}

// TestAStandingStreamTheShimsDeathEndedIsAttributedToIt pins the consumer half
// of ONE DEATH, ONE ERROR: a standing stream that ended because its shim died
// is recorded at INFO with the death as its cause -- whether the reap was in
// when the stream ended or the process only read exiting -- and never at ERROR.
//
// MEASURED, live logs 2026-10-03 (workspace `definitions`): six shim deaths
// each wrote `watch_session` AND `watch_agent` ERROR "a standing stream ended
// without the session ending" within 2ms of `daemon.shimclient.exit`'s own.
func TestAStandingStreamTheShimsDeathEndedIsAttributedToIt(t *testing.T) {
	tests := []struct {
		name      string
		staging   deathStaging
		operation string
		end       func(h *harness)
	}{
		{name: "the agent stream, death decided first", staging: diedBefore, operation: "daemon.sessionwatcher.watch_agent", end: func(h *harness) { h.main.Close() }},
		{name: "the agent stream, death decided in the wait", staging: exitingUnreaped, operation: "daemon.sessionwatcher.watch_agent", end: func(h *harness) { h.main.Close() }},
		{name: "the session stream, death decided first", staging: diedBefore, operation: "daemon.sessionwatcher.watch_session", end: func(h *harness) { h.session.Close() }},
		{name: "the session stream, death decided in the wait", staging: exitingUnreaped, operation: "daemon.sessionwatcher.watch_session", end: func(h *harness) { h.session.Close() }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()
			tt.staging.stage(h.client)

			// Act.
			tt.end(h)

			// Assert.
			h.awaitRecord(t, "info", tt.operation)
			if got := h.recordContext(t, "info", tt.operation)["cause"]; got != "the shim died" {
				t.Fatalf("cause = %v, want the death named: %+v", got, h.log.Records())
			}
			if h.hasRecord("error", tt.operation) {
				t.Fatalf("the death's effect was ALSO recorded at error: %+v", h.log.Records())
			}
		})
	}
}

// TestAShellStreamTheShimsDeathEndedIsNotReopened pins the shell half: the
// stream is the death's effect, recorded at INFO, and is not re-opened onto a
// shim that is gone.
func TestAShellStreamTheShimsDeathEndedIsNotReopened(t *testing.T) {
	tests := []struct {
		name    string
		staging deathStaging
	}{
		{name: "death decided first", staging: diedBefore},
		{name: "death decided in the wait", staging: exitingUnreaped},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a live detached shell, its watch open.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()
			h.route(h.main, entryFrame(frameDetached("main-1", createdWork("w-1", bashWork()))))
			open := h.client.NextBashOpen(t)
			h.client.SettleOpens()
			tt.staging.stage(h.client)

			// Act.
			open.Stream.Close()

			// Assert.
			h.awaitRecord(t, "info", "daemon.sessionwatcher.watch_bash")
			if got := h.recordContext(t, "info", "daemon.sessionwatcher.watch_bash")["cause"]; got != "the shim died" {
				t.Fatalf("cause = %v, want the death named: %+v", got, h.log.Records())
			}
			if h.hasRecord("warn", "daemon.sessionwatcher.watch_bash") {
				t.Fatalf("the dead shim's shell watch was re-opened: %+v", h.log.Records())
			}
		})
	}
}

// TestAWatchOpenTheShimsDeathCutIsAttributedToIt pins the open half: an open
// the client already attributed to the death (shimclient.ErrShimDied) is the
// death's effect, INFO, never a severing.
func TestAWatchOpenTheShimsDeathCutIsAttributedToIt(t *testing.T) {
	// Arrange.
	cut := fmt.Errorf("%w: %w", shimclient.ErrShimDied,
		connect.NewError(connect.CodeUnavailable, errors.New("unexpected EOF")))
	h := startHarness(t, Session{Started: sessionStarted("")}, func(c *watchtest.Client) {
		c.SetReaped(shimclient.ExitInfo{PID: 4242, Code: 9})
		c.SetAgentErr(cut)
	})

	// Act: the start's own main-agent open is the one the death cut.
	h.client.NextSessionOpen(t)

	// Assert.
	h.awaitRecord(t, "info", "daemon.sessionwatcher.watch_agent")
	if h.hasRecord("error", "daemon.sessionwatcher.watch_agent") {
		t.Fatalf("the open the death cut was recorded at error: %+v", h.log.Records())
	}
}

// TestADeadLinksFaultIsRecordedAsTheDeathsEffect pins the link fault a dead
// link raises: the session still stands on it, and its record is INFO, since
// LinkDead is published only by the death `daemon.shimclient.exit` records.
func TestADeadLinksFaultIsRecordedAsTheDeathsEffect(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	h.client.Links <- shimclient.LinkDead

	// Assert.
	h.awaitRecord(t, "info", "daemon.sessionwatcher.link_fault")
	if h.hasRecord("warn", "daemon.sessionwatcher.link_fault") {
		t.Fatalf("the dead link's fault was recorded at warn: %+v", h.log.Records())
	}
	h.rec.until(t, "lifecycle.OnLinkFault")
}

// TestTheMainWatchOpensExpected pins the flag on the main agent's watch: the
// session always has it, so the shim tails its book rather than refusing it.
func TestTheMainWatchOpensExpected(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})

	// Act: newHarness took the main watch's open.
	req := h.mainReq

	// Assert.
	if !req.GetExpected() {
		t.Fatal("the main agent's watch opened without expected")
	}
}

// TestAStrayAgentWatchOpensUnexpected pins the flag's other side: a watch on
// an agent nothing announced does not vouch for it.
func TestAStrayAgentWatchOpensUnexpected(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	stray := &agentWatch{id: &conversationv1.AgentId{Value: "agent-stray"}}

	// Act.
	h.routeNow(func(w *watcher) { w.openAgentStreamLocked(stray) })
	open := h.client.NextAgentOpenFor(t, "agent-stray")

	// Assert.
	if open.Req.GetExpected() {
		t.Fatal("a stray agent's watch opened with expected")
	}
}

// refuseAnnouncedShell announces a shell the shim refuses to watch and waits
// for the refusal to be ruled on.
// It answers the events the announcement's routing read, which may already
// hold the refusal.
func refuseAnnouncedShell(t *testing.T, h *harness) []event {
	t.Helper()
	h.client.SetBashErr(refusedOpenError("WatchBash", connect.CodeNotFound, "the store holds no rows for shell run w-1"))
	seen := h.route(h.main, entryFrame(frameDetached("main-1", createdWork("w-1", bashWork()))))
	h.client.AwaitRefusedOpen(t, "WatchBash")
	return seen
}

// TestARefusedExpectedShellIsReportedAsABrokenContract pins the report: the
// open carried expected, so the shim owed a wait, and its refusal is a fault.
func TestARefusedExpectedShellIsReportedAsABrokenContract(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	seen := refuseAnnouncedShell(t, h)
	refusal := h.awaitRefusalAfter(t, seen)

	// Assert.
	if refusal.Operation != "watch_bash" || refusal.Handle != "w-1" {
		t.Fatalf("refusal = %+v, want watch_bash on w-1", refusal)
	}
}

// TestARefusedExpectedShellIsRecordedAtError pins the record's level.
func TestARefusedExpectedShellIsRecordedAtError(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	refuseAnnouncedShell(t, h)

	// Assert.
	h.awaitMessages(t, "error", "the shim refused a watch opened with expected, which its contract says it waits on; the watch has no stream until an announcement or the fleet re-opens it", 1)
}

// TestARefusedShellArmsNothingOnTheClock pins the removal of the timer: no
// refusal re-asks on a clock.
func TestARefusedShellArmsNothingOnTheClock(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act.
	refuseAnnouncedShell(t, h)
	h.quiet()

	// Assert.
	h.clock.noneArmed(t)
}

// TestAnUnannouncedAgentRefusalIsRecordedAtWarn pins the other report: a
// handle nothing announced is a disagreement, not a broken contract.
func TestAnUnannouncedAgentRefusalIsRecordedAtWarn(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	stray := &agentWatch{id: &conversationv1.AgentId{Value: "agent-stray"}}

	// Act.
	h.client.SetAgentErr(refusedOpenError("WatchAgent", connect.CodeNotFound, "no such agent"))
	h.routeNow(func(w *watcher) { w.openAgentStreamLocked(stray) })
	h.client.AwaitRefusedOpen(t, "WatchAgent")

	// Assert.
	h.awaitMessages(t, "warn", "the shim refused a watch open for a handle it will not serve", 1)
}

// TestARefusedMainWatchArmsNothingOnTheClock pins the main watch: the
// session's own stream re-opens it, never a timer.
func TestARefusedMainWatchArmsNothingOnTheClock(t *testing.T) {
	// Arrange.
	h := newHarnessRefusingAgents(t, Session{Started: sessionStarted("")},
		refusedOpenError("WatchAgent", connect.CodeNotFound, "no such agent"))

	// Act: newHarnessRefusingAgents joined the refused open, whose ruling
	// is where a re-open would have been armed.

	// Assert.
	h.clock.noneArmed(t)
}

// TestAFleetSeveredUnderALiveShimReopensOnItsPace covers a stream a LIVE shim
// ended (its store read gave up during a store restart): no connection broke,
// so no reconnect will ever come, and the fleet re-opens itself after
// reopenPace instead of sitting severed until the session is stopped by hand
// (owner report, 2026-11-14).
func TestAFleetSeveredUnderALiveShimReopensOnItsPace(t *testing.T) {
	// Arrange
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.session.Fail(errors.New("store unreachable"))
	awaitLinkChanged(t, h, false)

	// Act
	if pace := h.clock.awaitArmed(t); pace != reopenPace {
		t.Fatalf("armed %s, want the re-open pace %s", pace, reopenPace)
	}
	h.clock.fireLast()

	// Assert
	h.client.NextSessionOpen(t)
	awaitLinkChanged(t, h, true)
	h.awaitRecord(t, "info", "daemon.sessionwatcher.paced_reopen")
}

// TestAPacedReopenThatDoesNotTakeArmsTheNextAtInfo covers an outage that
// outlasts one pace: the re-open's severing is the outage still standing,
// recorded at INFO (the first severing was the ERROR), and the next re-open is
// armed.
func TestAPacedReopenThatDoesNotTakeArmsTheNextAtInfo(t *testing.T) {
	// Arrange: one severing; the store is still down, so the shim refuses
	// the re-open's agent watch.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.session.Fail(errors.New("store unreachable"))
	awaitLinkChanged(t, h, false)
	h.clock.awaitArmed(t)
	h.client.SetAgentErr(errors.New("connect ENOENT store.sock"))

	// Act
	h.clock.fireLast()

	// Assert
	if pace := h.clock.awaitArmed(t); pace != reopenPace {
		t.Fatalf("armed %s, want the next re-open on the pace", pace)
	}
	h.awaitRecord(t, "info", "daemon.sessionwatcher.watch_agent")
	errs := 0
	for _, r := range h.log.Records() {
		if r.Level == "error" && strings.HasPrefix(r.Operation, "daemon.sessionwatcher.watch_") {
			errs++
		}
	}
	if errs != 1 {
		t.Fatalf("ERROR records of the severing = %d, want the first only", errs)
	}
}

// TestAReconnectBeforeThePaceLeavesThePacedReopenNothingToDo covers the two
// menders racing: the client's reconnect re-opens the fleet first, so the
// paced timer finds a newer generation and opens nothing more.
func TestAReconnectBeforeThePaceLeavesThePacedReopenNothingToDo(t *testing.T) {
	// Arrange: a severing, then the reconnect that re-opens the fleet.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.session.Fail(errors.New("connection reset"))
	awaitLinkChanged(t, h, false)
	h.clock.awaitArmed(t)
	h.client.LinkBack()
	h.client.NextSessionOpen(t)
	awaitLinkChanged(t, h, true)

	// Act: the paced timer fires late.
	h.clock.fireLast()

	// Assert
	h.client.NoSessionOpen(t)
	if h.hasRecord("info", "daemon.sessionwatcher.paced_reopen") {
		t.Fatal("the paced re-open ran over a fleet the reconnect had already re-opened")
	}
}

// TestAReapedShimArmsNoPacedReopen: a shim that is gone has no streams to
// re-open; its revival is a new client and a new watcher.
func TestAReapedShimArmsNoPacedReopen(t *testing.T) {
	// Arrange
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.client.SetReaped(shimclient.ExitInfo{Code: 1})

	// Act
	h.session.Fail(errors.New("the shim exited"))
	h.awaitRecord(t, "info", "daemon.sessionwatcher.watch_session")

	// Assert
	h.clock.noneArmed(t)
}

// TestALinkSeveredUnderALiveShimIsRestoredOnceAnAgentWatchOpensAgain covers
// the severing's end (2026-11-16): a store restart severed live shims, the
// paced re-open took, and their rows stood severed while the workspaces
// worked. An agent watch opening again after the severing tells the
// lifecycle the link serves again, which closes the severing's fault.
func TestALinkSeveredUnderALiveShimIsRestoredOnceAnAgentWatchOpensAgain(t *testing.T) {
	// Arrange
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	h.session.Fail(errors.New("store unreachable"))
	awaitLinkChanged(t, h, false)
	h.clock.awaitArmed(t)

	// Act
	h.clock.fireLast()

	// Assert
	h.rec.until(t, "lifecycle.OnLinkRestored")
	h.awaitRecord(t, "info", "daemon.sessionwatcher.link_restored")
}

func TestAnAgentWatchOpeningRestoresNoLinkThatWasNotSevered(t *testing.T) {
	tests := []struct {
		name    string
		arrange func(t *testing.T, h *harness)
	}{
		{name: "a bring-up with no severing",
			arrange: func(t *testing.T, h *harness) { h.quiet() }},
		{name: "a paced re-open that did not take",
			arrange: func(t *testing.T, h *harness) {
				h.session.Fail(errors.New("store unreachable"))
				awaitLinkChanged(t, h, false)
				h.clock.awaitArmed(t)
				h.client.SetAgentErr(errors.New("connect ENOENT store.sock"))
				h.clock.fireLast()
				h.clock.awaitArmed(t)
				h.awaitRecord(t, "info", "daemon.sessionwatcher.watch_agent")
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()

			// Act
			tt.arrange(t, h)

			// Assert: the record is the restore's account, written beside every
			// telling (linkRestoredLocked), so its absence is the telling's.
			if h.hasRecord("info", "daemon.sessionwatcher.link_restored") {
				t.Fatal("a link_restored record stands for a link that was not restored")
			}
		})
	}
}

// storeOutageOpenError is the open the shim answers while its store is
// unreachable, as shimclient classifies it (shimclient.ErrStoreUnreachable).
func storeOutageOpenError(procedure string) error {
	return &shimclient.StreamOpenError{
		Procedure: procedure,
		Err: fmt.Errorf("%w: %w", shimclient.ErrStoreUnreachable,
			connect.NewError(connect.CodeUnavailable, errors.New("the store is unreachable"))),
	}
}

// refuseAgentOnStoreOutage opens a stray agent watch the shim answers with
// the store being unreachable, and joins the open.
func refuseAgentOnStoreOutage(t *testing.T, h *harness) {
	t.Helper()
	h.client.SetAgentErr(storeOutageOpenError("WatchAgent"))
	h.routeNow(func(w *watcher) { w.openAgentStreamLocked(&agentWatch{id: agentID("agent-outage")}) })
	h.client.AwaitRefusedOpen(t, "WatchAgent")
}

// TestAStoreOutageOnAnOpenRaisesNoLinkFault pins the deploy of
// 2026-11-17T00:10:46Z: a store restart's refused WatchBash severed a whole
// link and raised link_severed beside the shim's own store_unreachable fault.
// The shim answered over a whole link, so no link fault is raised.
func TestAStoreOutageOnAnOpenRaisesNoLinkFault(t *testing.T) {
	// Arrange
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act
	refuseAgentOnStoreOutage(t, h)

	// Assert
	h.awaitRecord(t, "info", "daemon.sessionwatcher.watch_agent")
	if faults := linkFaultsIn(h.rec.drain()); len(faults) != 0 {
		t.Fatalf("link faults on a store outage = %+v, want none", faults)
	}
}

// TestAStoreOutageOnAnOpenRecordsNoError pins the record: the outage is the
// shim's fault to report, so the watcher records it at INFO.
func TestAStoreOutageOnAnOpenRecordsNoError(t *testing.T) {
	// Arrange
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act
	refuseAgentOnStoreOutage(t, h)
	h.awaitRecord(t, "info", "daemon.sessionwatcher.watch_agent")

	// Assert
	for _, r := range h.log.Records() {
		if r.Level == "error" || r.Level == "warn" {
			t.Fatalf("a store outage recorded %s %s %q, want INFO only", r.Level, r.Operation, r.Message)
		}
	}
}

// TestAStoreOutageOnAnOpenReopensTheFleetOnItsPace covers the probe: the
// fleet is re-opened after reopenPace, on a link that stays connected.
func TestAStoreOutageOnAnOpenReopensTheFleetOnItsPace(t *testing.T) {
	// Arrange
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	refuseAgentOnStoreOutage(t, h)

	// Act
	if pace := h.clock.awaitArmed(t); pace != reopenPace {
		t.Fatalf("armed %s, want the re-open pace %s", pace, reopenPace)
	}
	h.clock.fireLast()

	// Assert
	h.client.NextSessionOpen(t)
	h.awaitRecord(t, "info", "daemon.sessionwatcher.paced_reopen")
}

// TestASecondStoreOutageBeforeThePaceArmsNoSecondReopen: one outage is one
// paced re-open, however many opens it refuses.
func TestASecondStoreOutageBeforeThePaceArmsNoSecondReopen(t *testing.T) {
	// Arrange
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()
	refuseAgentOnStoreOutage(t, h)
	h.clock.awaitArmed(t)

	// Act
	refuseAgentOnStoreOutage(t, h)

	// Assert
	h.clock.noneArmed(t)
}

// TestAStoreOutageKeepsTheLinkConnected: the link is whole, so it is never
// drawn redialing for the store's outage.
func TestAStoreOutageKeepsTheLinkConnected(t *testing.T) {
	// Arrange
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.quiet()

	// Act
	refuseAgentOnStoreOutage(t, h)
	h.clock.awaitArmed(t)

	// Assert
	for _, e := range h.rec.drain() {
		if e.name() == "lifecycle.OnLinkChanged" && e.attached != nil && !*e.attached {
			t.Fatal("a store outage drew the link detached")
		}
	}
}

// TestWorkFirstAnnouncedAtItsConclusionSaysWhetherItsShellWasOpened pins the
// record's `record_read`: it said "opened" even when the open was skipped
// (2026-11-18, send-slack-link-formatting), so a reader could not tell the
// shell's output was never read.
func TestWorkFirstAnnouncedAtItsConclusionSaysWhetherItsShellWasOpened(t *testing.T) {
	tests := []struct {
		name    string
		ordered bool
		want    string
	}{
		{name: "a shell whose watch opens says opened", want: "opened"},
		{name: "a shell whose open a settled stand-down skipped says skipped", ordered: true, want: "skipped"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t, Session{Started: sessionStarted("")})
			h.quiet()
			if tt.ordered {
				h.client.StandDown()
			}
			work := detachedWork("w-1", "u-1", bashKind())
			work.Concluded = &conversationv1.DetachedWorkConcluded{}

			// Act.
			h.w.mu.Lock()
			h.w.concludedFirstLocked(work, kindBash)
			h.w.mu.Unlock()
			h.client.SettleOpens()

			// Assert.
			rec, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.sessionwatcher.detached_work_concluded",
				Message: "work first announced at its conclusion is recorded concluded and never enters the live set"})
			if !ok || rec.Context["record_read"] != tt.want {
				t.Fatalf("records = %+v, want record_read %q", h.log.Records(), tt.want)
			}
		})
	}
}

// TestRelinkLeavesNoLinkEdgeForTheNextRoute covers the harness's own bound: a
// relink returns only once the re-connected link's view edges, delivered after
// the runLink hold is released, have all been read, so what a test routes next
// is attributed to its own frame alone (the merge gate of 2026-12-03 saw the
// topbar's and sidebar's OnLink land among a later cut's routing).
func TestRelinkLeavesNoLinkEdgeForTheNextRoute(t *testing.T) {
	// Arrange.
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.drainNow()
	h.relink(t)
	h.drainNow()

	// Act.
	got := h.route(h.main, pageFrame(cutEntryAt("ptr-cut", compactedCut())))

	// Assert.
	for _, e := range got {
		if e.method == "OnLink" {
			t.Fatalf("the relink's %s was routed with the cut: %v", e.name(), names(got))
		}
	}
}
