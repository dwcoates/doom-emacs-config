package sessionwatcher

import (
	"context"
	"errors"
	"slices"
	"strconv"
	"strings"
	"sync"
	"testing"
	"time"
	"zettel/daemon/internal/sessionwatcher/watchtest"

	"connectrpc.com/connect"

	conversationv1 "zettel/proto/conversation/v1"
	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/commandcatalog/catalogtest"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/lockwatch"
	"zettel/daemon/internal/shimclient"
)

// waitDeadline is how long a test waits for a frame to reach a sink before it
// declares the watcher wedged. It is a FAILURE DEADLINE, never a
// synchronization device: every wait below returns the moment its event
// arrives.
const waitDeadline = 5 * time.Second

// ---- recording sinks ----

// event is one sink call, as the recorder saw it.
type event struct {
	sink   string
	method string
	agent  string
	detail string
	turn   *ids.TurnID
	close  TurnClose
	// turns is the lifecycle sink's batch of turns that ended unobserved.
	turns []ids.TurnID
	live  *LiveWorkSet
	note  *HostNotification
	link  LinkState
	// attached is the lifecycle sink's bare shim-attachment edge.
	attached *bool
	// linkFault is the lost-link evidence the lifecycle sink was handed.
	linkFault *LinkFault
	// refusal is the refused-open evidence the lifecycle sink was handed.
	refusal *WatchOpenRefusal
	// boundary is the boundary arm of a page the feed was handed: "floor",
	// "more" or "" for none.
	boundary string
	// place is the conversation place an entry-driven feed call carried.
	place *conversationv1.ConversationPlace
	// adopted is the adopted turn the lifecycle sink was handed whole.
	adopted *AdoptedTurn
}

// name is the "sink.Method" spelling the assertions compare on.
func (e event) name() string { return e.sink + "." + e.method }

// recorder is the ordered record of every sink call, on a channel so a test
// waits for routing to finish rather than sleeping through it.
type recorder struct {
	ch chan event
	// frees carries every OnFree edge on a channel of its own. The edge is
	// told on a goroutine, so its arrival relative to the ordered sink calls
	// is not fixed, and folding it into ch would make every sequence
	// assertion depend on scheduling.
	frees chan ids.WorkspaceID
	// freeWork carries each OnFree edge's workEnded, in the same order.
	freeWork chan bool
	// departures carries every OnDeparted edge, on a channel of its own for
	// the same reason.
	departures chan departedEdge

	// mu guards mains.
	mu sync.Mutex
	// mains is every main-agent naming the views were given, as
	// "<sink>:<agent>", in order.
	mains []string
}

func newRecorder() *recorder {
	return &recorder{
		ch:         make(chan event, 512),
		frees:      make(chan ids.WorkspaceID, 64),
		freeWork:   make(chan bool, 64),
		departures: make(chan departedEdge, 64),
	}
}

func (r *recorder) emit(e event) { r.ch <- e }

// nameMain records one main-agent naming a view was given.
func (r *recorder) nameMain(sink, agent string) {
	r.mu.Lock()
	defer r.mu.Unlock()
	r.mains = append(r.mains, sink+":"+agent)
}

// mainNamings answers every main-agent naming the views were given so far.
func (r *recorder) mainNamings() []string {
	r.mu.Lock()
	defer r.mu.Unlock()
	return append([]string(nil), r.mains...)
}

// until reads events until the named one arrives and returns everything
// BEFORE it. Sending a sentinel frame down the same stream after the frame
// under test is what bounds a routing assertion: the stream's frames are
// consumed one at a time, so the sentinel cannot be routed until the frame
// before it has been.
func (r *recorder) until(t *testing.T, name string) []event {
	t.Helper()
	return r.untilEvent(t, name, func(e event) bool { return e.name() == name })
}

// untilEvent is until for the first event the predicate accepts, which is how
// a sentinel is told from a call of the same name the frame under test made.
func (r *recorder) untilEvent(t *testing.T, name string, is func(event) bool) []event {
	t.Helper()
	var seen []event
	for {
		select {
		case e := <-r.ch:
			if is(e) {
				return seen
			}
			seen = append(seen, e)
		case <-time.After(waitDeadline):
			t.Fatalf("the sentinel %s never arrived; saw %v", name, names(seen))
			return nil
		}
	}
}

// drain returns every event already recorded, without waiting for another. It
// is for a NEGATIVE assertion whose subject has already happened: the
// watcher's start queues every sink call it made before Start returned.
func (r *recorder) drain() []event {
	var seen []event
	for {
		select {
		case e := <-r.ch:
			seen = append(seen, e)
		default:
			return seen
		}
	}
}

// names renders a run of events for an assertion message.
func names(events []event) []string {
	out := make([]string, 0, len(events))
	for _, e := range events {
		out = append(out, e.name())
	}
	return out
}

// find returns the first event with the given name, and whether there was one.
func find(events []event, name string) (event, bool) {
	for _, e := range events {
		if e.name() == name {
			return e, true
		}
	}
	return event{}, false
}

type feedSink struct {
	rec *recorder

	// mu guards standing and settles.
	mu sync.Mutex
	// standing is what AsksStanding answers: the asks the feed stands, less
	// every one a settle routed here since.
	standing []*conversationv1.SessionOpenAsk
	// settles is every settle routed here, as "kind:id:arm".
	settles []string
}

// AsksStanding answers the standing asks no settle has retired.
func (s *feedSink) AsksStanding(ids.WorkspaceID) []*conversationv1.SessionOpenAsk {
	s.mu.Lock()
	defer s.mu.Unlock()
	return slices.Clone(s.standing)
}

// settled records a settle of the ask KEY and retires it from standing.
func (s *feedSink) settled(key, arm string) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.settles = append(s.settles, key+":"+arm)
	s.standing = slices.DeleteFunc(s.standing, func(a *conversationv1.SessionOpenAsk) bool { return openAskKey(a) == key })
}

// settledAsks answers every settle routed here, in order.
func (s *feedSink) settledAsks() []string {
	s.mu.Lock()
	defer s.mu.Unlock()
	return slices.Clone(s.settles)
}

// stand adds an ask to the feed's standing set.
func (s *feedSink) stand(ask *conversationv1.SessionOpenAsk) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.standing = append(s.standing, ask)
}

func (s *feedSink) OnTurnOpened(_ ids.WorkspaceID, turn ids.TurnID) {
	s.rec.emit(event{sink: "feed", method: "OnTurnOpened", detail: string(turn)})
}

func (s *feedSink) OnPrompt(_ ids.WorkspaceID, agent *conversationv1.AgentId, prompt *conversationv1.AgentPrompt, place *conversationv1.ConversationPlace) {
	s.rec.emit(event{sink: "feed", method: "OnPrompt", agent: agent.GetValue(), detail: prompt.GetId().GetValue(), place: place})
}

func (s *feedSink) OnPeerMessage(_ ids.WorkspaceID, peer *conversationv1.PeerMessage, _ *conversationv1.TurnId, place *conversationv1.ConversationPlace) {
	s.rec.emit(event{sink: "feed", method: "OnPeerMessage", agent: peer.GetAgent().GetValue(), detail: peer.GetId(), place: place})
}

func (s *feedSink) OnPromptRetired(_ ids.WorkspaceID, prompt *conversationv1.AgentPrompt) {
	s.rec.emit(event{sink: "feed", method: "OnPromptRetired", agent: prompt.GetAgent().GetValue(), detail: prompt.GetId().GetValue()})
}

func (s *feedSink) OnPeerMessageRetired(_ ids.WorkspaceID, peer *conversationv1.PeerMessage) {
	s.rec.emit(event{sink: "feed", method: "OnPeerMessageRetired", agent: peer.GetAgent().GetValue(), detail: peer.GetId()})
}

func (s *feedSink) OnApiErrorRetired(_ ids.WorkspaceID, agent *conversationv1.AgentId, failed *conversationv1.ApiRequestFailed, _ *conversationv1.TurnId) {
	s.rec.emit(event{sink: "feed", method: "OnApiErrorRetired", agent: agent.GetValue(), detail: failed.GetMessage()})
}

func (s *feedSink) OnActivity(_ ids.WorkspaceID, agent *conversationv1.AgentId, act *conversationv1.AgentActivity, _ *conversationv1.TurnId, place *conversationv1.ConversationPlace) {
	s.rec.emit(event{sink: "feed", method: "OnActivity", agent: agent.GetValue(), detail: act.GetActivityId().GetValue(), place: place})
}

func (s *feedSink) OnQuestion(_ ids.WorkspaceID, agent *conversationv1.AgentId, q *conversationv1.AgentQuestion, _ *conversationv1.TurnId, place *conversationv1.ConversationPlace) {
	if success := q.GetSuccess(); success != nil {
		arm := "answered"
		if success.GetAbandoned() != nil {
			arm = "abandoned"
		}
		s.settled(askKey(string(AskKindQuestion), q.GetId().GetValue()), arm)
	}
	s.rec.emit(event{sink: "feed", method: "OnQuestion", agent: agent.GetValue(), detail: q.GetId().GetValue(), place: place})
}

func (s *feedSink) OnPermission(_ ids.WorkspaceID, agent *conversationv1.AgentId, p *conversationv1.AgentPermission, _ *conversationv1.TurnId, place *conversationv1.ConversationPlace) {
	if success := p.GetSuccess(); success != nil {
		arm := "decided"
		if success.GetAbandoned() != nil {
			arm = "abandoned"
		}
		s.settled(askKey(string(AskKindPermission), p.GetId().GetValue()), arm)
	}
	s.rec.emit(event{sink: "feed", method: "OnPermission", agent: agent.GetValue(), detail: p.GetId().GetValue(), place: place})
}

func (s *feedSink) OnContextCut(_ ids.WorkspaceID, agent *conversationv1.AgentId, _ *conversationv1.ContextCut, _ *conversationv1.HistoryPointer, _ *conversationv1.TurnId, place *conversationv1.ConversationPlace) {
	s.rec.emit(event{sink: "feed", method: "OnContextCut", agent: agent.GetValue(), place: place})
}

func (s *feedSink) OnApiError(_ ids.WorkspaceID, agent *conversationv1.AgentId, failed *conversationv1.ApiRequestFailed, _ *conversationv1.TurnId, place *conversationv1.ConversationPlace) {
	s.rec.emit(event{sink: "feed", method: "OnApiError", agent: agent.GetValue(), detail: failed.GetMessage(), place: place})
}

func (s *feedSink) OnResponseRevision(_ ids.WorkspaceID, agent *conversationv1.AgentId, revision *conversationv1.AgentResponseRevision) {
	s.rec.emit(event{sink: "feed", method: "OnResponseRevision", agent: agent.GetValue(), detail: revision.GetResponse().GetValue()})
}

func (s *feedSink) OnAgentTerminal(_ ids.WorkspaceID, agent *conversationv1.AgentId, turn *ids.TurnID, _ *conversationv1.AgentSuccess, _ *conversationv1.AgentFailure, place *conversationv1.ConversationPlace) {
	s.rec.emit(event{sink: "feed", method: "OnAgentTerminal", agent: agent.GetValue(), turn: turn, place: place})
}

// OnMainAgent is recorded BESIDE the event stream rather than in it: the
// naming precedes the routing it serves, and threading it through every exact
// routing sequence would restate one fact in every assertion.
func (s *feedSink) OnMainAgent(_ ids.WorkspaceID, agent *conversationv1.AgentId) {
	s.rec.nameMain("feed", agent.GetValue())
}

func (s *feedSink) OnDetachedWork(_ ids.WorkspaceID, agent *conversationv1.AgentId, work *conversationv1.AgentDetachedWork, _ *conversationv1.TurnId, place *conversationv1.ConversationPlace) {
	s.rec.emit(event{sink: "feed", method: "OnDetachedWork", agent: agent.GetValue(), detail: work.GetWork().GetValue(), place: place})
}
func (s *feedSink) OnStandingWork(_ ids.WorkspaceID, work *conversationv1.AgentDetachedWork) {
	s.rec.emit(event{sink: "feed", method: "OnStandingWork", detail: work.GetWork().GetValue()})
}

func (s *feedSink) OnBash(_ ids.WorkspaceID, work *conversationv1.DetachedWorkId, _ *conversationv1.AgentBash) {
	s.rec.emit(event{sink: "feed", method: "OnBash", detail: work.GetValue()})
}

func (s *feedSink) OnLiveWorkChanged(_ ids.WorkspaceID, live LiveWorkSet) {
	held := live
	s.rec.emit(event{sink: "feed", method: "OnLiveWorkChanged", live: &held})
}

func (s *feedSink) OnSessionUpdate(_ ids.WorkspaceID, update *conversationv1.SessionUpdate) {
	s.rec.emit(event{sink: "feed", method: "OnSessionUpdate", detail: sessionArm(update)})
}

func (s *feedSink) OnHistoryPage(_ ids.WorkspaceID, agent *conversationv1.AgentId, page *conversationv1.HistoryPage) {
	boundary := ""
	switch page.GetBoundary().(type) {
	case *conversationv1.HistoryPage_Floor:
		boundary = "floor"
	case *conversationv1.HistoryPage_More:
		boundary = "more"
	}
	s.rec.emit(event{sink: "feed", method: "OnHistoryPage", agent: agent.GetValue(), detail: itoa(len(page.GetEntries())), boundary: boundary})
}

func (s *feedSink) OnSessionStarted(_ ids.WorkspaceID, started *conversationv1.SessionStarted) {
	s.rec.emit(event{sink: "feed", method: "OnSessionStarted", detail: started.GetVendorSessionId()})
}

type footerSink struct{ rec *recorder }

func (s *footerSink) OnTurnRunningAtAttach(_ ids.WorkspaceID, turn ids.TurnID, startedAt *time.Time, open []*conversationv1.SessionOpenActivity) {
	s.rec.emit(event{sink: "footer", method: "OnTurnRunningAtAttach", detail: runningDetail(turn, startedAt) + openDetail(open)})
}

// openDetail names the open items stood with a running-at-attach turn, none
// naming nothing.
func openDetail(open []*conversationv1.SessionOpenActivity) string {
	var detail string
	for _, item := range open {
		detail += "|open:" + item.GetActivity().GetActivityId().GetValue()
	}
	return detail
}

// runningDetail names a running-at-attach turn and whether its start is known.
func runningDetail(turn ids.TurnID, startedAt *time.Time) string {
	if startedAt == nil {
		return string(turn) + "|start-unknown"
	}
	return string(turn) + "|" + startedAt.UTC().Format(time.RFC3339)
}

func (s *footerSink) OnTurnOpened(_ ids.WorkspaceID, turn ids.TurnID) {
	s.rec.emit(event{sink: "footer", method: "OnTurnOpened", detail: string(turn)})
}

// OnMainAgent is recorded beside the event stream, as the feed's naming is.
func (s *footerSink) OnMainAgent(_ ids.WorkspaceID, agent *conversationv1.AgentId) {
	s.rec.nameMain("footer", agent.GetValue())
}

func (s *footerSink) OnActivity(_ ids.WorkspaceID, agent *conversationv1.AgentId, act *conversationv1.AgentActivity) {
	s.rec.emit(event{sink: "footer", method: "OnActivity", agent: agent.GetValue(), detail: act.GetActivityId().GetValue()})
}

func (s *footerSink) OnQuestion(_ ids.WorkspaceID, agent *conversationv1.AgentId, _ *conversationv1.AgentQuestion) {
	s.rec.emit(event{sink: "footer", method: "OnQuestion", agent: agent.GetValue()})
}

func (s *footerSink) OnPermission(_ ids.WorkspaceID, agent *conversationv1.AgentId, _ *conversationv1.AgentPermission) {
	s.rec.emit(event{sink: "footer", method: "OnPermission", agent: agent.GetValue()})
}

func (s *footerSink) OnContextCut(_ ids.WorkspaceID, agent *conversationv1.AgentId, _ *conversationv1.ContextCut) {
	s.rec.emit(event{sink: "footer", method: "OnContextCut", agent: agent.GetValue()})
}

func (s *footerSink) OnContextCutRestated(_ ids.WorkspaceID, cut *conversationv1.ContextCut) {
	s.rec.emit(event{sink: "footer", method: "OnContextCutRestated", detail: cut.GetCompacted().GetCompaction().GetValue()})
}

func (s *footerSink) OnHistoryPage(_ ids.WorkspaceID, agent *conversationv1.AgentId, page *conversationv1.HistoryPage) {
	s.rec.emit(event{sink: "footer", method: "OnHistoryPage", agent: agent.GetValue(), detail: strconv.Itoa(len(page.GetEntries()))})
}

func (s *footerSink) OnApiError(_ ids.WorkspaceID, agent *conversationv1.AgentId, _ *conversationv1.ApiRequestFailed) {
	s.rec.emit(event{sink: "footer", method: "OnApiError", agent: agent.GetValue()})
}

func (s *footerSink) OnAgentTerminal(_ ids.WorkspaceID, agent *conversationv1.AgentId, turn *ids.TurnID, _ *conversationv1.AgentSuccess, _ *conversationv1.AgentFailure) {
	s.rec.emit(event{sink: "footer", method: "OnAgentTerminal", agent: agent.GetValue(), turn: turn})
}

func (s *footerSink) OnDetachedWork(_ ids.WorkspaceID, agent *conversationv1.AgentId, work *conversationv1.AgentDetachedWork) {
	s.rec.emit(event{sink: "footer", method: "OnDetachedWork", agent: agent.GetValue(), detail: work.GetWork().GetValue()})
}

func (s *footerSink) OnBash(_ ids.WorkspaceID, work *conversationv1.DetachedWorkId, _ *conversationv1.AgentBash) {
	s.rec.emit(event{sink: "footer", method: "OnBash", detail: work.GetValue()})
}

func (s *footerSink) OnSubagent(_ ids.WorkspaceID, work *conversationv1.DetachedWorkId, _ *conversationv1.AgentSubagent) {
	s.rec.emit(event{sink: "footer", method: "OnSubagent", detail: work.GetValue()})
}

func (s *footerSink) OnSessionUpdate(_ ids.WorkspaceID, update *conversationv1.SessionUpdate) {
	s.rec.emit(event{sink: "footer", method: "OnSessionUpdate", detail: sessionArm(update)})
}

func (s *footerSink) OnSessionStarted(_ ids.WorkspaceID, _ *conversationv1.SessionStarted) {
	s.rec.emit(event{sink: "footer", method: "OnSessionStarted"})
}

func (s *footerSink) OnLiveWorkChanged(_ ids.WorkspaceID, live LiveWorkSet) {
	held := live
	s.rec.emit(event{sink: "footer", method: "OnLiveWorkChanged", live: &held})
}

func (s *footerSink) OnLink(_ ids.WorkspaceID, link LinkState) {
	s.rec.emit(event{sink: "footer", method: "OnLink", link: link})
}

type topbarSink struct{ rec *recorder }

func (s *topbarSink) OnSessionStarted(_ ids.WorkspaceID, _ *conversationv1.SessionStarted) {
	s.rec.emit(event{sink: "topbar", method: "OnSessionStarted"})
}

func (s *topbarSink) OnSessionUpdate(_ ids.WorkspaceID, update *conversationv1.SessionUpdate) {
	s.rec.emit(event{sink: "topbar", method: "OnSessionUpdate", detail: sessionArm(update)})
}

func (s *topbarSink) OnContextCut(_ ids.WorkspaceID, agent *conversationv1.AgentId, _ *conversationv1.ContextCut) {
	s.rec.emit(event{sink: "topbar", method: "OnContextCut", agent: agent.GetValue()})
}

func (s *topbarSink) OnActivity(_ ids.WorkspaceID, agent *conversationv1.AgentId, act *conversationv1.AgentActivity) {
	s.rec.emit(event{sink: "topbar", method: "OnActivity", agent: agent.GetValue(), detail: act.GetActivityId().GetValue()})
}

func (s *topbarSink) OnLink(_ ids.WorkspaceID, link LinkState) {
	s.rec.emit(event{sink: "topbar", method: "OnLink", link: link})
}

// mergeSink records the merge queue's ask edges.
type mergeSink struct{ rec *recorder }

func (s *mergeSink) OnPermission(_ ids.WorkspaceID, agent *conversationv1.AgentId, _ *conversationv1.AgentPermission) {
	s.rec.emit(event{sink: "merge", method: "OnPermission", agent: agent.GetValue()})
}

func (s *mergeSink) OnQuestion(_ ids.WorkspaceID, agent *conversationv1.AgentId, _ *conversationv1.AgentQuestion) {
	s.rec.emit(event{sink: "merge", method: "OnQuestion", agent: agent.GetValue()})
}

// asksSink records each live ask edge.
type asksSink struct{ rec *recorder }

func (s *asksSink) NeedsInput(ids.WorkspaceID) {
	s.rec.emit(event{sink: "asks", method: "NeedsInput"})
}

// mergeSinkOf binds a merge sink to the recorder, or answers no sink at all
// (a nil interface, not a typed nil) when none was asked for.
func mergeSinkOf(merge *mergeSink, rec *recorder) MergeSink {
	if merge == nil {
		return nil
	}
	merge.rec = rec
	return merge
}

type sidebarSink struct{ rec *recorder }

func (s *sidebarSink) OnTurnRunningAtAttach(_ ids.WorkspaceID, turn ids.TurnID, startedAt *time.Time) {
	s.rec.emit(event{sink: "sidebar", method: "OnTurnRunningAtAttach", detail: runningDetail(turn, startedAt)})
}

func (s *sidebarSink) OnSessionStarted(_ ids.WorkspaceID, _ *conversationv1.SessionStarted) {
	s.rec.emit(event{sink: "sidebar", method: "OnSessionStarted"})
}

func (s *sidebarSink) OnAgentTerminal(_ ids.WorkspaceID, agent *conversationv1.AgentId, turn *ids.TurnID, _ *conversationv1.AgentSuccess, _ *conversationv1.AgentFailure) {
	s.rec.emit(event{sink: "sidebar", method: "OnAgentTerminal", agent: agent.GetValue(), turn: turn})
}

func (s *sidebarSink) OnActivity(_ ids.WorkspaceID, agent *conversationv1.AgentId, act *conversationv1.AgentActivity) {
	s.rec.emit(event{sink: "sidebar", method: "OnActivity", agent: agent.GetValue(), detail: act.GetActivityId().GetValue()})
}

func (s *sidebarSink) OnDetachedWork(_ ids.WorkspaceID, agent *conversationv1.AgentId, work *conversationv1.AgentDetachedWork) {
	s.rec.emit(event{sink: "sidebar", method: "OnDetachedWork", agent: agent.GetValue(), detail: work.GetWork().GetValue()})
}

func (s *sidebarSink) OnApiError(_ ids.WorkspaceID, agent *conversationv1.AgentId, _ *conversationv1.ApiRequestFailed) {
	s.rec.emit(event{sink: "sidebar", method: "OnApiError", agent: agent.GetValue()})
}

func (s *sidebarSink) OnPermission(_ ids.WorkspaceID, agent *conversationv1.AgentId, _ *conversationv1.AgentPermission) {
	s.rec.emit(event{sink: "sidebar", method: "OnPermission", agent: agent.GetValue()})
}

func (s *sidebarSink) OnSessionUpdate(_ ids.WorkspaceID, update *conversationv1.SessionUpdate) {
	s.rec.emit(event{sink: "sidebar", method: "OnSessionUpdate", detail: sessionArm(update)})
}

func (s *sidebarSink) OnLink(_ ids.WorkspaceID, link LinkState) {
	s.rec.emit(event{sink: "sidebar", method: "OnLink", link: link})
}

func (s *sidebarSink) OnLiveWorkChanged(_ ids.WorkspaceID, live LiveWorkSet) {
	held := live
	s.rec.emit(event{sink: "sidebar", method: "OnLiveWorkChanged", live: &held})
}

// commandSink records every catalog the watcher hands the command catalog
// table, with its command names joined into the event's detail.
type commandSink struct {
	rec *recorder
}

func (s *commandSink) OnCommandCatalog(_ ids.WorkspaceID, catalog *conversationv1.SessionCommandCatalog) {
	names := make([]string, 0, len(catalog.GetCommands()))
	for _, entry := range catalog.GetCommands() {
		names = append(names, entry.GetName())
	}
	s.rec.emit(event{sink: "commands", method: "OnCommandCatalog", detail: strings.Join(names, ",")})
}

type cacheLapseSink struct {
	rec *recorder
}

func (s *cacheLapseSink) OnCacheLapse(_ ids.WorkspaceID, lapse *conversationv1.SessionCacheLapse) {
	s.rec.emit(event{sink: "cachelapse", method: "OnCacheLapse", detail: strconv.FormatInt(lapse.GetLapsesAtMs(), 10)})
}

func (s *cacheLapseSink) OnKeepaliveFailed(_ ids.WorkspaceID, failed *conversationv1.SessionKeepaliveFailed) {
	s.rec.emit(event{sink: "cachelapse", method: "OnKeepaliveFailed", detail: failed.GetDetail()})
}

type lifecycleSink struct {
	rec *recorder
	// onTurnEnded, when set, runs inside OnTurnEnded: what the queue would do
	// on the same call, such as ask the watcher which turn is running.
	onTurnEnded func()
	// onJoiningRestored, when set, runs inside OnJoiningRestored, before the
	// call is recorded.
	onJoiningRestored func()
}

func (s *lifecycleSink) OnTurnEnded(_ ids.WorkspaceID, turn ids.TurnID, how TurnClose) {
	held := turn
	s.rec.emit(event{sink: "lifecycle", method: "OnTurnEnded", turn: &held, close: how})
	if s.onTurnEnded != nil {
		s.onTurnEnded()
	}
}

func (s *lifecycleSink) OnTurnAdopted(_ ids.WorkspaceID, adopted AdoptedTurn) {
	held := adopted.Turn
	s.rec.emit(event{sink: "lifecycle", method: "OnTurnAdopted", turn: &held, adopted: &adopted})
}

func (s *lifecycleSink) OnTurnsEndedUnobserved(_ ids.WorkspaceID, turns []ids.TurnID) {
	s.rec.emit(event{sink: "lifecycle", method: "OnTurnsEndedUnobserved", turns: append([]ids.TurnID(nil), turns...)})
}

func (s *lifecycleSink) OnJoiningRestored(_ ids.WorkspaceID, turn, into ids.TurnID) {
	if s.onJoiningRestored != nil {
		s.onJoiningRestored()
	}
	held := turn
	s.rec.emit(event{sink: "lifecycle", method: "OnJoiningRestored", turn: &held, detail: string(into)})
}

func (s *lifecycleSink) OnVendorSessionID(_ ids.WorkspaceID, vendorSessionID string) {
	s.rec.emit(event{sink: "lifecycle", method: "OnVendorSessionID", detail: vendorSessionID})
}

func (s *lifecycleSink) OnConversationAnnouncedFresh(_ ids.WorkspaceID, vendorSessionID string) {
	s.rec.emit(event{sink: "lifecycle", method: "OnConversationAnnouncedFresh", detail: vendorSessionID})
}

func (s *lifecycleSink) OnQueryDied(ids.WorkspaceID) {
	s.rec.emit(event{sink: "lifecycle", method: "OnQueryDied"})
}

func (s *lifecycleSink) OnSkillsChanged(_ ids.WorkspaceID, paths []string) {
	s.rec.emit(event{sink: "lifecycle", method: "OnSkillsChanged", detail: strings.Join(paths, ",")})
}

func (s *lifecycleSink) OnLiveWorkChanged(_ ids.WorkspaceID, live LiveWorkSet) {
	held := live
	s.rec.emit(event{sink: "lifecycle", method: "OnLiveWorkChanged", live: &held})
}

func (s *lifecycleSink) OnFree(ws ids.WorkspaceID, workEnded bool) {
	s.rec.freeWork <- workEnded
	s.rec.frees <- ws
}

// departedEdge is one OnDeparted call.
type departedEdge struct {
	ws        ids.WorkspaceID
	departed  Watcher
	departure Departure
}

func (s *lifecycleSink) OnDeparted(ws ids.WorkspaceID, departed Watcher, departure Departure) {
	s.rec.departures <- departedEdge{ws: ws, departed: departed, departure: departure}
}

func (s *lifecycleSink) OnLinkChanged(_ ids.WorkspaceID, attached bool) {
	s.rec.emit(event{sink: "lifecycle", method: "OnLinkChanged", attached: &attached})
}

func (s *lifecycleSink) OnLinkFault(_ ids.WorkspaceID, fault LinkFault) {
	held := fault
	s.rec.emit(event{sink: "lifecycle", method: "OnLinkFault", linkFault: &held})
}

func (s *lifecycleSink) OnWatchOpenRefused(_ ids.WorkspaceID, refusal WatchOpenRefusal) {
	held := refusal
	s.rec.emit(event{sink: "lifecycle", method: "OnWatchOpenRefused", refusal: &held})
}

func (s *lifecycleSink) OnWatchOpened(_ ids.WorkspaceID) {
	s.rec.emit(event{sink: "lifecycle", method: "OnWatchOpened"})
}

func (s *lifecycleSink) OnLinkRestored(_ ids.WorkspaceID) {
	s.rec.emit(event{sink: "lifecycle", method: "OnLinkRestored"})
}

func (s *lifecycleSink) OnSessionDiagnostics(_ ids.WorkspaceID, _ *conversationv1.SessionDiagnostics) {
	s.rec.emit(event{sink: "lifecycle", method: "OnSessionDiagnostics"})
}

func (s *lifecycleSink) OnNotification(_ ids.WorkspaceID, note HostNotification) {
	held := note
	s.rec.emit(event{sink: "lifecycle", method: "OnNotification", note: &held})
}

func (s *lifecycleSink) OnAsksSettled(_ ids.WorkspaceID) {
	s.rec.emit(event{sink: "lifecycle", method: "OnAsksSettled"})
}

// itoa keeps the recorder free of a strconv import at every call site.
func itoa(n int) string {
	if n == 0 {
		return "0"
	}
	var digits []byte
	for n > 0 {
		digits = append([]byte{byte('0' + n%10)}, digits...)
		n /= 10
	}
	return string(digits)
}

// ---- the harness ----

// harness is one started watcher plus everything a test drives it with.
type harness struct {
	// feed is the feed fake, whose standing asks and settles a test reads.
	feed *feedSink
	// measurements receives every shim measurements frame the watcher folds.
	measurements *measurementsSink
	t            *testing.T
	client       *watchtest.Client
	rec          *recorder
	log          *dlog.TestLogger
	w            *watcher

	session *watchtest.Stream[*shimv1.WatchSessionResponse]
	main    *watchtest.Stream[*shimv1.WatchAgentResponse]
	mainReq *shimv1.WatchAgentRequest

	// lifecycle is the lifecycle sink the watcher was built with.
	lifecycle *lifecycleSink
	// clock is the watcher's clock; a refused open's re-open fires only when
	// a test fires it.
	clock *manualClock

	// sentinels counts the sentinels sent, so each one is a row of its own:
	// a cut is routed once per pointer, and a second sentinel at the first
	// one's pointer would be dropped as a replay.
	sentinels int
}

// newHarness starts a watcher on the given opening session and drains
// everything the start itself emitted, so a test asserts only on what it
// sends.
func newHarness(t *testing.T, session Session) *harness {
	t.Helper()
	h := startHarness(t, session, nil)
	h.session = h.client.NextSessionOpen(t)
	open := h.client.NextAgentOpenFor(t, "")
	h.main, h.mainReq = open.Stream, open.Req
	return h
}

// newHarnessAttachingPurely starts a watcher opened with NO session facts: the
// adopting daemon's case. NO main agent watch is opened at start — there is no
// main agent until a session announces itself — so the caller takes only the
// session stream, and the agent open is taken after the re-announcement.
func newHarnessAttachingPurely(t *testing.T) *harness {
	t.Helper()
	h := startHarness(t, Session{}, nil)
	h.session = h.client.NextSessionOpen(t)
	return h
}

// newHarnessRefusingAgents starts a watcher whose every WatchAgent open the
// shim refuses, which is the fresh-bring-up race: the store has not registered
// the main agent's book yet. The MAIN watch is therefore never opened, so the
// caller takes only the session stream.
func newHarnessRefusingAgents(t *testing.T, session Session, refusal error) *harness {
	t.Helper()
	h := startHarness(t, session, func(c *watchtest.Client) { c.SetAgentErr(refusal) })
	h.session = h.client.NextSessionOpen(t)
	// The start's main open is made off the watcher's lock: it is joined
	// here, so every test begins with the refusal already ruled on.
	h.client.AwaitRefusedOpen(t, "WatchAgent")
	return h
}

// refusedOpenError is a watch open the SHIM refused, shaped exactly as the
// shim client shapes one: a StreamOpenError wrapping the Connect refusal.
func refusedOpenError(procedure string, code connect.Code, message string) error {
	return &shimclient.StreamOpenError{
		Procedure: procedure,
		Err:       connect.NewError(code, errors.New(message)),
	}
}

// startHarness starts a watcher, applying prep to the fake client first, and
// consumes nothing the start emitted.
func startHarness(t *testing.T, session Session, prep func(*watchtest.Client)) *harness {
	t.Helper()
	return startHarnessWatched(t, session, prep, nil)
}

// startHarnessWatched is startHarness with the watcher's mutex registered with
// stalls.
func startHarnessWatched(t *testing.T, session Session, prep func(*watchtest.Client), stalls lockwatch.Registry) *harness {
	t.Helper()
	return startHarnessSinks(t, session, prep, stalls, nil)
}

// newHarnessWithMerge is newHarness with the merge queue's ask sink wired.
func newHarnessWithMerge(t *testing.T, session Session) *harness {
	t.Helper()
	h := startHarnessSinks(t, session, nil, nil, &mergeSink{})
	h.session = h.client.NextSessionOpen(t)
	open := h.client.NextAgentOpenFor(t, "")
	h.main, h.mainReq = open.Stream, open.Req
	return h
}

// startHarnessSinks starts a watcher with the stall registry and, when set,
// the merge sink, which records into the harness's recorder.
func startHarnessSinks(t *testing.T, session Session, prep func(*watchtest.Client), stalls lockwatch.Registry, merge *mergeSink) *harness {
	t.Helper()
	return startHarnessFeed(t, session, prep, stalls, merge, nil)
}

// startHarnessFeed is startHarnessSinks with the feed fake FEED, whose
// standing asks the watcher reads at its start; nil is an empty feed.
func startHarnessFeed(t *testing.T, session Session, prep func(*watchtest.Client), stalls lockwatch.Registry, merge *mergeSink, feed *feedSink) *harness {
	t.Helper()
	h := &harness{t: t, client: watchtest.NewClient(), rec: newRecorder(), log: dlog.NewTestLogger(), clock: newManualClock(), measurements: &measurementsSink{folded: make(chan foldedMeasurements, 8)}}
	h.lifecycle = &lifecycleSink{rec: h.rec}
	if prep != nil {
		prep(h.client)
	}
	// A test that states no opening is a workspace's first opening: the
	// watcher every test before the replay rule was written against.
	if session.Opening.validate() != nil {
		session.Opening = WorkspaceOpened()
	}

	if feed == nil {
		feed = &feedSink{}
	}
	feed.rec = h.rec
	h.feed = feed
	started, err := Start(context.Background(), ids.WorkspaceID("ws-1"), h.client, session, Sinks{
		Feed:         feed,
		Footer:       &footerSink{rec: h.rec},
		Topbar:       &topbarSink{rec: h.rec},
		Sidebar:      &sidebarSink{rec: h.rec},
		Lifecycle:    h.lifecycle,
		Commands:     &commandSink{rec: h.rec},
		CacheLapse:   &cacheLapseSink{rec: h.rec},
		Merge:        mergeSinkOf(merge, h.rec),
		Stalls:       stalls,
		Measurements: h.measurementsSink(),
		Clock:        h.clock,
		Asks:         &asksSink{rec: h.rec},
	}, h.log)
	if err != nil {
		t.Fatalf("Start: %v", err)
	}
	h.w = started.(*watcher)
	h.client.Settle = h.w.opens.Wait
	t.Cleanup(func() { _ = h.w.Close() })
	return h
}

// quiet drains every event emitted so far by routing a sentinel down the main
// agent's stream and reading up to it.
func (h *harness) quiet() {
	h.t.Helper()
	h.sentinel(h.main)
}

// sentinel pushes a context cut, whose routing is fixed and short (the feed,
// then the footer, then the topbar), and reads the recorder up to it.
// Everything returned is what the frame under test provoked.
func (h *harness) sentinel(stream *watchtest.Stream[*shimv1.WatchAgentResponse]) []event {
	h.t.Helper()
	h.sentinels++
	stream.Send(h.t, entryFrameAt(frameUpdate("sentinel", &conversationv1.AgentUpdate{
		Update: &conversationv1.AgentUpdate_ContextCut{ContextCut: &conversationv1.ContextCut{}},
	}), "ptr-sentinel-"+itoa(h.sentinels)))
	// The cut reaches the feed, the footer AND the topbar in that order, so
	// the TOPBAR's call is the sentinel: reading to any earlier one would
	// leave the later cut calls behind to pollute the next assertion. The two
	// that precede it are the sentinel's own, not the frame's, so they are
	// stripped from the tail. EVERY MATCH IS ON THE SENTINEL'S OWN AGENT, so a
	// frame under test that is itself a cut is never taken for the sentinel.
	seen := h.rec.untilEvent(h.t, "the sentinel's topbar.OnContextCut", func(e event) bool {
		return e.name() == "topbar.OnContextCut" && e.agent == "sentinel"
	})
	for _, name := range []string{"footer.OnContextCut", "feed.OnContextCut"} {
		if n := len(seen); n > 0 && seen[n-1].name() == name && seen[n-1].agent == "sentinel" {
			seen = seen[:n-1]
		}
	}
	return seen
}

// route sends one frame down a stream and returns exactly the sink calls it
// provoked.
func (h *harness) route(stream *watchtest.Stream[*shimv1.WatchAgentResponse], frame *shimv1.WatchAgentResponse) []event {
	h.t.Helper()
	stream.Send(h.t, frame)
	return h.sentinel(stream)
}

// hasRecord reports whether the watcher logged a record with this operation at
// this level.
func (h *harness) hasRecord(level, operation string) bool {
	_, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: level, Operation: operation})
	return ok
}

// ---- frame builders ----

// agentID is the AgentId spelling every builder takes.
func agentID(value string) *conversationv1.AgentId {
	return &conversationv1.AgentId{Value: value}
}

// workID is the DetachedWorkId spelling every builder takes.
func workID(value string) *conversationv1.DetachedWorkId {
	return &conversationv1.DetachedWorkId{Value: value}
}

// frameUpdate wraps an AgentUpdate as the agent's frame.
func frameUpdate(agent string, update *conversationv1.AgentUpdate) *conversationv1.AgentFrame {
	return &conversationv1.AgentFrame{
		AgentId: agentID(agent),
		Result:  &conversationv1.AgentFrame_Update{Update: update},
	}
}

// frameSuccess is an agent's stream ending on terms the consumer asked for.
// The oneof wrapper types are unexported by the generated package, so every
// builder here takes the whole message rather than one arm.
func frameSuccess(agent string, success *conversationv1.AgentSuccess) *conversationv1.AgentFrame {
	return &conversationv1.AgentFrame{
		AgentId: agentID(agent),
		Result:  &conversationv1.AgentFrame_Success{Success: success},
	}
}

// completed, interrupted and backgrounded are the three success arms.
func completed() *conversationv1.AgentSuccess {
	return &conversationv1.AgentSuccess{Outcome: &conversationv1.AgentSuccess_Completed{Completed: &conversationv1.AgentCompleted{}}}
}

func interrupted() *conversationv1.AgentSuccess {
	return &conversationv1.AgentSuccess{Outcome: &conversationv1.AgentSuccess_Interrupted{Interrupted: &conversationv1.AgentInterrupted{}}}
}

func backgrounded() *conversationv1.AgentSuccess {
	return &conversationv1.AgentSuccess{Outcome: &conversationv1.AgentSuccess_Backgrounded{Backgrounded: &conversationv1.AgentBackgrounded{}}}
}

// frameDetached is a detached-work announcement riding an agent's stream.
func frameDetached(agent string, work *conversationv1.AgentDetachedWork) *conversationv1.AgentFrame {
	return &conversationv1.AgentFrame{
		AgentId: agentID(agent),
		Result:  &conversationv1.AgentFrame_DetachedWork{DetachedWork: work},
	}
}

// entryFrame wraps an AgentFrame as one live history entry.
func entryFrame(frame *conversationv1.AgentFrame) *shimv1.WatchAgentResponse {
	return &shimv1.WatchAgentResponse{Frame: &shimv1.WatchAgentResponse_Entry{
		Entry: &conversationv1.HistoryEntryAt{
			At: &conversationv1.HistoryPointer{Value: "ptr-" + frame.GetAgentId().GetValue()},
			Entry: &conversationv1.HistoryEntry{
				Entry: &conversationv1.HistoryEntry_AgentFrame{AgentFrame: frame},
			},
		},
	}}
}

// entryFrameAt wraps an AgentFrame as one live history entry at a stated
// pointer, for the catch-up assertions.
func entryFrameAt(frame *conversationv1.AgentFrame, pointer string) *shimv1.WatchAgentResponse {
	resp := entryFrame(frame)
	resp.GetEntry().At = &conversationv1.HistoryPointer{Value: pointer}
	return resp
}

// entryPrompt wraps a prompt as one live history entry.
func entryPrompt(turn, agent string) *shimv1.WatchAgentResponse {
	return &shimv1.WatchAgentResponse{Frame: &shimv1.WatchAgentResponse_Entry{
		Entry: &conversationv1.HistoryEntryAt{
			At: &conversationv1.HistoryPointer{Value: "ptr-" + turn},
			Entry: &conversationv1.HistoryEntry{
				Entry: &conversationv1.HistoryEntry_UserPrompt{UserPrompt: &conversationv1.AgentPrompt{
					Id:    &conversationv1.TurnId{Value: turn},
					Agent: agentID(agent),
				}},
			},
		},
	}}
}

// entryPeer wraps a peer message as one live history entry.
func entryPeer(id, agent, sender string) *shimv1.WatchAgentResponse {
	return &shimv1.WatchAgentResponse{Frame: &shimv1.WatchAgentResponse_Entry{
		Entry: &conversationv1.HistoryEntryAt{
			At: &conversationv1.HistoryPointer{Value: "ptr-" + id},
			Entry: &conversationv1.HistoryEntry{
				Entry: &conversationv1.HistoryEntry_PeerMessage{PeerMessage: &conversationv1.PeerMessage{
					Agent:  agentID(agent),
					Sender: sender,
					Id:     id,
				}},
			},
		},
	}}
}

// retiredFrame carries an entry the store retired, as the shim last served it.
func retiredFrame(at *conversationv1.HistoryEntryAt) *shimv1.WatchAgentResponse {
	return &shimv1.WatchAgentResponse{Frame: &shimv1.WatchAgentResponse_Retired{Retired: at}}
}

// peerEntryAt is one entry carrying a peer message.
func peerEntryAt(pointer, id, agent string) *conversationv1.HistoryEntryAt {
	return &conversationv1.HistoryEntryAt{
		At: &conversationv1.HistoryPointer{Value: pointer},
		Entry: &conversationv1.HistoryEntry{
			Entry: &conversationv1.HistoryEntry_PeerMessage{PeerMessage: &conversationv1.PeerMessage{
				Agent: agentID(agent),
				Id:    id,
			}},
		},
	}
}

// pageFrame is a watch's opening catch-up page.
func pageFrame(entries ...*conversationv1.HistoryEntryAt) *shimv1.WatchAgentResponse {
	return &shimv1.WatchAgentResponse{Frame: &shimv1.WatchAgentResponse_Page{
		Page: &conversationv1.HistoryPage{Entries: entries},
	}}
}

// frameEntryAt is one page entry carrying an agent frame, for opening-page
// assertions.
func frameEntryAt(pointer string, frame *conversationv1.AgentFrame) *conversationv1.HistoryEntryAt {
	return &conversationv1.HistoryEntryAt{
		At: &conversationv1.HistoryPointer{Value: pointer},
		Entry: &conversationv1.HistoryEntry{
			Entry: &conversationv1.HistoryEntry_AgentFrame{AgentFrame: frame},
		},
	}
}

// promptEntry is one page entry carrying a prompt.
func promptEntry(pointer, turn, agent string) *conversationv1.HistoryEntryAt {
	return &conversationv1.HistoryEntryAt{
		At: &conversationv1.HistoryPointer{Value: pointer},
		Entry: &conversationv1.HistoryEntry{
			Entry: &conversationv1.HistoryEntry_UserPrompt{UserPrompt: &conversationv1.AgentPrompt{
				Id:    &conversationv1.TurnId{Value: turn},
				Agent: agentID(agent),
			}},
		},
	}
}

// activityUpdate wraps one unit of synchronous progress as an AgentUpdate.
func activityUpdate(act *conversationv1.AgentActivity) *conversationv1.AgentUpdate {
	return &conversationv1.AgentUpdate{Update: &conversationv1.AgentUpdate_Activity{Activity: act}}
}

// readActivity is an ordinary modeled tool call.
func readActivity(activityID string) *conversationv1.AgentActivity {
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: activityID},
		Item:       &conversationv1.AgentActivity_Read{Read: &conversationv1.AgentRead{}},
	}
}

// unmodeledActivity is a call the schema does not model, which is the one
// activity the topbar sees.
func unmodeledActivity(activityID, tool string) *conversationv1.AgentActivity {
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: activityID},
		Item: &conversationv1.AgentActivity_Unmodeled{Unmodeled: &conversationv1.AgentUnmodeled{
			Result: &conversationv1.AgentUnmodeled_Start{Start: &conversationv1.AgentUnmodeledStart{ToolName: tool}},
		}},
	}
}

// handbackActivity is a subagent handing its final report back.
func handbackActivity(activityID string) *conversationv1.AgentActivity {
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: activityID},
		Item: &conversationv1.AgentActivity_SubagentHandback{SubagentHandback: &conversationv1.AgentSubagentHandback{
			Result: &conversationv1.AgentSubagentHandback_Start{Start: &conversationv1.AgentSubagentHandbackStart{
				Report: &conversationv1.AgentSubagentHandbackReport{Text: "the report"},
			}},
		}},
	}
}

// mcpActivity is an MCP server's tool call announcing itself.
func mcpActivity(activityID, tool string) *conversationv1.AgentActivity {
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: activityID},
		Item: &conversationv1.AgentActivity_McpToolCall{McpToolCall: &conversationv1.AgentMcpToolCall{
			Result: &conversationv1.AgentMcpToolCall_Start{Start: &conversationv1.AgentMcpToolCallStart{
				Tool: &conversationv1.AgentMcpTool{Name: tool},
			}},
		}},
	}
}

// subagentActivity is the spawn that names the agent a detached subagent watch
// is addressed by.
func subagentActivity(activityID, created string) *conversationv1.AgentActivity {
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: activityID},
		Item: &conversationv1.AgentActivity_Subagent{Subagent: &conversationv1.AgentSubagent{
			Result: &conversationv1.AgentSubagent_Start{Start: &conversationv1.AgentSubagentStart{
				CreatedAgentId: agentID(created),
			}},
		}},
	}
}

// detachedSubagentHarness arranges the whole life of a DETACHED run up to the
// point it settles: the spawn is streamed as the turn's own progress, its watch
// is opened, and the announcement then promotes that watch to detached work
// under the handle "w-1". The run is live and addressed by its handle when this
// returns, which is the only state its terminal is interesting from.
func detachedSubagentHarness(t *testing.T) *harness {
	t.Helper()
	h := newHarness(t, Session{Started: sessionStarted("")})
	h.route(h.main, entryFrame(frameUpdate("main-1", activityUpdate(subagentActivity("spawn-1", "sub-1")))))
	h.client.NextAgentOpen(t)
	h.route(h.main, entryFrame(frameDetached("main-1", detachedWork("w-1", "spawn-1", subagentKind("sub-1")))))
	if live := h.w.LiveWork(); len(live.Agents) != 1 {
		t.Fatalf("live work = %v, want the detached subagent live before its terminal", live.Agents)
	}
	h.quiet()
	return h
}

// settledSubagentActivity is the SPAWN UNIT's terminal arm — the frame a
// detached run actually settles on, since its own stream never carries an agent
// terminal. `failed` picks the failure arm over the success one.
func settledSubagentActivity(activityID string, failed bool) *conversationv1.AgentActivity {
	sub := &conversationv1.AgentSubagent{
		Result: &conversationv1.AgentSubagent_Success{Success: &conversationv1.AgentSubagentSuccess{}},
	}
	if failed {
		sub.Result = &conversationv1.AgentSubagent_Failure{Failure: &conversationv1.AgentSubagentFailure{}}
	}
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: activityID},
		Item:       &conversationv1.AgentActivity_Subagent{Subagent: sub},
	}
}

// runningSubagentActivity is the spawn unit's UPDATE arm: the run reported
// progress and has not settled.
func runningSubagentActivity(activityID string) *conversationv1.AgentActivity {
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: activityID},
		Item: &conversationv1.AgentActivity_Subagent{Subagent: &conversationv1.AgentSubagent{
			Result: &conversationv1.AgentSubagent_Update{Update: &conversationv1.AgentSubagentUpdate{}},
		}},
	}
}

// bashActivity is an in-turn shell call, the unit a detached shell detaches
// from.
// sendMessageActivity is a SendMessage call's start: the unit a resumed
// subagent detaches from.
func sendMessageActivity(activityID string) *conversationv1.AgentActivity {
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: activityID},
		Item: &conversationv1.AgentActivity_SendMessage{SendMessage: &conversationv1.AgentSendMessage{
			Result: &conversationv1.AgentSendMessage_Start{Start: &conversationv1.AgentSendMessageStart{AddressedTo: "a5583"}},
		}},
	}
}

// withKind restates an announcement's kind, for the announcements a producer
// must never send.
func withKind(work *conversationv1.AgentDetachedWork, kind *conversationv1.DetachedWorkKind) *conversationv1.AgentDetachedWork {
	work.Kind = kind
	return work
}

// lastFooterLiveWork answers the last live-work set the footer was handed
// among `events`.
func lastFooterLiveWork(events []event) (LiveWorkSet, bool) {
	var last *LiveWorkSet
	for _, e := range events {
		if e.name() == "footer.OnLiveWorkChanged" && e.live != nil {
			last = e.live
		}
	}
	if last == nil {
		return LiveWorkSet{}, false
	}
	return *last, true
}

func bashActivity(activityID string) *conversationv1.AgentActivity {
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: activityID},
		Item: &conversationv1.AgentActivity_Bash{Bash: &conversationv1.AgentBash{
			Result: &conversationv1.AgentBash_Start{Start: &conversationv1.AgentBashStart{}},
		}},
	}
}

// monitorActivity is a background watcher, live or ended.
func monitorActivity(activityID string, ended bool) *conversationv1.AgentActivity {
	monitor := &conversationv1.AgentMonitor{Result: &conversationv1.AgentMonitor_Start{Start: &conversationv1.AgentMonitorStart{}}}
	if ended {
		monitor = &conversationv1.AgentMonitor{Result: &conversationv1.AgentMonitor_Ended{Ended: &conversationv1.AgentMonitorEnded{}}}
	}
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: activityID},
		Item:       &conversationv1.AgentActivity_Monitor{Monitor: monitor},
	}
}

// monitorFailedActivity is a background watcher that could not be armed.
func monitorFailedActivity(activityID string) *conversationv1.AgentActivity {
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: activityID},
		Item: &conversationv1.AgentActivity_Monitor{Monitor: &conversationv1.AgentMonitor{
			Result: &conversationv1.AgentMonitor_Failure{Failure: &conversationv1.AgentMonitorFailure{}},
		}},
	}
}

// createdWork is a detached-work announcement whose origin describes the work,
// stating the SAME kind as its description, as a producer does.
func createdWork(work string, created *conversationv1.DetachableWork) *conversationv1.AgentDetachedWork {
	return &conversationv1.AgentDetachedWork{
		Work:   workID(work),
		Kind:   kindDescribing(created),
		Origin: &conversationv1.AgentDetachedWork_Created{Created: &conversationv1.DetachedWorkCreated{WorkCreated: created}},
	}
}

// kindDescribing is the kind a producer states beside a `created` description.
func kindDescribing(created *conversationv1.DetachableWork) *conversationv1.DetachedWorkKind {
	switch arm := created.GetWork().(type) {
	case *conversationv1.DetachableWork_Subagent:
		return subagentKind(arm.Subagent.GetStart().GetCreatedAgentId().GetValue())
	case *conversationv1.DetachableWork_Bash:
		return bashKind()
	case *conversationv1.DetachableWork_Monitor:
		return monitorKind()
	case *conversationv1.DetachableWork_Workflow:
		return workflowKind()
	default:
		return nil
	}
}

// detachedWork is an announcement whose origin names only the in-turn unit the
// work used to be, and whose kind the producer states beside it.
func detachedWork(work, from string, kind *conversationv1.DetachedWorkKind) *conversationv1.AgentDetachedWork {
	return &conversationv1.AgentDetachedWork{
		Work: workID(work),
		Kind: kind,
		Origin: &conversationv1.AgentDetachedWork_Detached{Detached: &conversationv1.DetachedWorkDetached{
			DetachedFromId: &conversationv1.AgentActivityId{Value: from},
			Cause:          &conversationv1.DetachedWorkDetached_Requested{Requested: &conversationv1.DetachedCauseRequested{}},
		}},
	}
}

// subagentKind, bashKind, monitorKind and workflowKind are the four kinds an
// announcement can state; a subagent's names the agent that is running.
func subagentKind(agent string) *conversationv1.DetachedWorkKind {
	return &conversationv1.DetachedWorkKind{Kind: &conversationv1.DetachedWorkKind_Subagent{
		Subagent: &conversationv1.DetachedWorkKindSubagent{AgentId: agentID(agent)},
	}}
}

// commissionedKind is subagentKind stating the commission DESCRIPTION (with
// the instruction "go"), as every subagent announcement does.
func commissionedKind(agent, description string) *conversationv1.DetachedWorkKind {
	kind := subagentKind(agent)
	kind.GetSubagent().Commission = &conversationv1.AgentSubagentPrompt{Text: "go", Description: &description}
	return kind
}

func bashKind() *conversationv1.DetachedWorkKind {
	return &conversationv1.DetachedWorkKind{Kind: &conversationv1.DetachedWorkKind_Bash{Bash: &conversationv1.DetachedWorkKindBash{}}}
}

func monitorKind() *conversationv1.DetachedWorkKind {
	return &conversationv1.DetachedWorkKind{Kind: &conversationv1.DetachedWorkKind_Monitor{Monitor: &conversationv1.DetachedWorkKindMonitor{}}}
}

func workflowKind() *conversationv1.DetachedWorkKind {
	return &conversationv1.DetachedWorkKind{Kind: &conversationv1.DetachedWorkKind_Workflow{Workflow: &conversationv1.DetachedWorkKindWorkflow{}}}
}

// subagentWork, bashWork, monitorWork and workflowWork are the four kinds a
// `created` announcement can name.
func subagentWork(created string) *conversationv1.DetachableWork {
	return &conversationv1.DetachableWork{Work: &conversationv1.DetachableWork_Subagent{
		Subagent: &conversationv1.AgentSubagent{Result: &conversationv1.AgentSubagent_Start{
			Start: &conversationv1.AgentSubagentStart{CreatedAgentId: agentID(created)},
		}},
	}}
}

func bashWork() *conversationv1.DetachableWork {
	return &conversationv1.DetachableWork{Work: &conversationv1.DetachableWork_Bash{
		Bash: &conversationv1.AgentBash{Result: &conversationv1.AgentBash_Start{Start: &conversationv1.AgentBashStart{}}},
	}}
}

func monitorWork() *conversationv1.DetachableWork {
	return &conversationv1.DetachableWork{Work: &conversationv1.DetachableWork_Monitor{
		Monitor: &conversationv1.AgentMonitor{Result: &conversationv1.AgentMonitor_Start{Start: &conversationv1.AgentMonitorStart{}}},
	}}
}

func workflowWork() *conversationv1.DetachableWork {
	return &conversationv1.DetachableWork{Work: &conversationv1.DetachableWork_Workflow{
		Workflow: &conversationv1.AgentWorkflowStart{},
	}}
}

// sessionStarted is the opening level a watcher is started on.
func sessionStarted(turn string, live ...*conversationv1.AgentDetachedWork) *conversationv1.SessionStarted {
	started := &conversationv1.SessionStarted{VendorSessionId: "vendor-1", LiveWork: live}
	if turn != "" {
		started.TurnInFlight = &conversationv1.TurnId{Value: turn}
	}
	return started
}

// sessionStartedWaiting is sessionStarted naming the turns waiting behind the
// turn in flight, in the order they will run.
func sessionStartedWaiting(turn string, waiting ...string) *conversationv1.SessionStarted {
	started := sessionStarted(turn)
	for _, w := range waiting {
		started.TurnsWaiting = append(started.TurnsWaiting, &conversationv1.TurnId{Value: w})
	}
	return started
}

// sessionStartedJoining is sessionStarted naming the turns sent to join the
// turn in flight, in the order they were sent.
func sessionStartedJoining(turn string, joining ...string) *conversationv1.SessionStarted {
	started := sessionStarted(turn)
	for _, j := range joining {
		started.TurnsJoining = append(started.TurnsJoining, &conversationv1.TurnId{Value: j})
	}
	return started
}

// newTestLogger is the logger every test starts a watcher with.
func newTestLogger() *dlog.TestLogger { return dlog.NewTestLogger() }

// contains is strings.Contains, kept local so the assertions read as
// assertions.
func contains(haystack, needle string) bool {
	return len(needle) == 0 || len(haystack) >= len(needle) && indexOf(haystack, needle) >= 0
}

func indexOf(haystack, needle string) int {
	for i := 0; i+len(needle) <= len(haystack); i++ {
		if haystack[i:i+len(needle)] == needle {
			return i
		}
	}
	return -1
}

// ---- assertions ----

// assertNames asserts a frame's routing was EXACTLY this run of sink calls, in
// order. Exactness is the point: a route to one sink too many is a duplicated
// row, and one too few is a fact nobody draws.
func assertNames(t *testing.T, got []event, want []string) {
	t.Helper()
	have := names(got)
	if len(have) != len(want) {
		t.Fatalf("routed to %v, want %v", have, want)
	}
	for i := range want {
		if have[i] != want[i] {
			t.Fatalf("routed to %v, want %v", have, want)
		}
	}
}

// requireEvent returns the named event, failing when the routing did not
// produce one.
func requireEvent(t *testing.T, got []event, name string) event {
	t.Helper()
	e, ok := find(got, name)
	if !ok {
		t.Fatalf("no %s in %v", name, names(got))
	}
	return e
}

// ---- more frame builders ----

// questionUpdate is an agent blocked on the user's choice.
func questionUpdate(id, header, text string) *conversationv1.AgentUpdate {
	return &conversationv1.AgentUpdate{Update: &conversationv1.AgentUpdate_Question{
		Question: &conversationv1.AgentQuestion{
			Id: &conversationv1.AgentQuestionId{Value: id},
			Result: &conversationv1.AgentQuestion_Start{Start: &conversationv1.AgentQuestionStart{
				Batch: &conversationv1.AgentQuestionBatch{Questions: []*conversationv1.AgentQuestionAsked{{
					Question: &conversationv1.AgentQuestionText{Text: text},
					Header:   header,
				}}},
				StartedAt: &conversationv1.AgentActivityStartedAt{AtMs: 1700000000000},
			}},
		},
	}}
}

// permissionUpdate is an agent blocked on the user's consent for one call.
func permissionUpdate(id, gatedCall, title, displayName string) *conversationv1.AgentUpdate {
	return &conversationv1.AgentUpdate{Update: &conversationv1.AgentUpdate_Permission{
		Permission: &conversationv1.AgentPermission{
			Id:        &conversationv1.AgentPermissionId{Value: id},
			GatedCall: &conversationv1.AgentActivityId{Value: gatedCall},
			Result: &conversationv1.AgentPermission_Start{Start: &conversationv1.AgentPermissionStart{
				Prompt:    &conversationv1.AgentPermissionPrompt{Title: title, DisplayName: displayName},
				StartedAt: &conversationv1.AgentActivityStartedAt{AtMs: 1700000000000},
			}},
		},
	}}
}

// permissionSettledUpdate is a permission ask DECIDED, which is what retires
// the attention marker the open ask raised. `decision` is the success arm.
func permissionSettledUpdate(id string, decision *conversationv1.AgentPermissionSuccess) *conversationv1.AgentUpdate {
	return &conversationv1.AgentUpdate{Update: &conversationv1.AgentUpdate_Permission{
		Permission: &conversationv1.AgentPermission{
			Id:     &conversationv1.AgentPermissionId{Value: id},
			Result: &conversationv1.AgentPermission_Success{Success: decision},
		},
	}}
}

// allowedOnce is the user's own answer on an open ask.
func allowedOnce() *conversationv1.AgentPermissionSuccess {
	return &conversationv1.AgentPermissionSuccess{
		Decision: &conversationv1.AgentPermissionSuccess_Allowed{
			Allowed: &conversationv1.AgentPermissionAllowed{
				Scope: &conversationv1.AgentPermissionAllowed_Once{
					Once: &conversationv1.AgentPermissionAllowedOnce{},
				},
			},
		},
	}
}

// deniedByPolicy is a refusal nobody was asked for.
func deniedByPolicy() *conversationv1.AgentPermissionSuccess {
	return &conversationv1.AgentPermissionSuccess{
		Decision: &conversationv1.AgentPermissionSuccess_Denied{
			Denied: &conversationv1.AgentPermissionDenied{
				By: &conversationv1.AgentPermissionDenied_Policy{
					Policy: &conversationv1.AgentPermissionDeniedByPolicy{},
				},
			},
		},
	}
}

// questionSettledUpdate is a question ask that concluded, however it did.
func questionSettledUpdate(id string) *conversationv1.AgentUpdate {
	return &conversationv1.AgentUpdate{Update: &conversationv1.AgentUpdate_Question{
		Question: &conversationv1.AgentQuestion{
			Id: &conversationv1.AgentQuestionId{Value: id},
			Result: &conversationv1.AgentQuestion_Success{Success: &conversationv1.AgentQuestionSuccess{
				Batch: &conversationv1.AgentQuestionBatch{},
				Outcome: &conversationv1.AgentQuestionSuccess_Answered{
					Answered: &conversationv1.AgentQuestionAnswers{},
				},
			}},
		},
	}}
}

// apiErrorUpdate is a vendor request that failed MID-TURN, which is evidence
// and never a terminal.
func apiErrorUpdate(message string) *conversationv1.AgentUpdate {
	return &conversationv1.AgentUpdate{Update: &conversationv1.AgentUpdate_ApiError{
		ApiError: &conversationv1.ApiRequestFailed{
			Message: message,
			Kind:    &conversationv1.ApiRequestFailed_Overloaded{Overloaded: &conversationv1.ApiOverloaded{}},
		},
	}}
}

// contextInjectedActivity is a FILE-PLANE-ONLY fact: it arrives through an
// agent watch's replay or follow and never on the live session stream.
func contextInjectedActivity(activityID string) *conversationv1.AgentActivity {
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: activityID},
		Item: &conversationv1.AgentActivity_ContextInjected{
			ContextInjected: &conversationv1.AgentContextInjected{},
		},
	}
}

// responseActivity is prose, which is not a tool call.
func responseActivity(activityID string) *conversationv1.AgentActivity {
	return &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: activityID},
		Item:       &conversationv1.AgentActivity_Response{Response: &conversationv1.AgentResponse{}},
	}
}

// lostFailure is a DetachedLost terminal: work the daemon lost track of. It is
// an ORDINARY terminal, which is exactly what this builder exists to prove.
func lostFailure() *conversationv1.AgentFailure {
	return &conversationv1.AgentFailure{
		Failure: &conversationv1.AgentFailure_Lost{Lost: &conversationv1.DetachedLost{
			How: &conversationv1.DetachedLost_WentSilent{WentSilent: &conversationv1.DetachedLostWentSilent{}},
		}},
	}
}

// ---- session update builders, one per routed arm ----

func diagnosticsUpdate() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_Diagnostics{
		Diagnostics: &conversationv1.SessionDiagnostics{
			Health: &conversationv1.SessionDiagnostics_Healthy{Healthy: &conversationv1.SessionHealthy{}},
		},
	}}
}

func contextUsageUpdate() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_ContextUsage{
		ContextUsage: &conversationv1.SessionContextUsage{TotalTokens: 1000, MaxTokens: 200000},
	}}
}

func identityRotatedUpdate() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_IdentityRotated{
		IdentityRotated: &conversationv1.SessionIdentityRotated{
			PreviousVendorSessionId: "vendor-1", VendorSessionId: "vendor-2",
		},
	}}
}

func fastModeUpdate() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_FastMode{
		FastMode: &conversationv1.SessionFastMode{
			State: &conversationv1.SessionFastMode_On{On: &conversationv1.SessionFastModeOn{}},
		},
	}}
}

func effortChangedUpdate() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_EffortChanged{
		EffortChanged: &conversationv1.SessionEffortChanged{
			EffectiveEffort: conversationv1.AgentEffortLevel_AGENT_EFFORT_LEVEL_HIGH,
		},
	}}
}

func commandCatalogUpdate(names ...string) *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_CommandCatalog{
		CommandCatalog: catalogtest.Named(names...),
	}}
}

func titleUpdate() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_Title{
		Title: &conversationv1.SessionTitle{Text: "Add SPC j keybinding support"},
	}}
}

func mcpServerUpdate() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_McpServer{
		McpServer: &conversationv1.SessionMcpServer{
			Name:   "things",
			Health: &conversationv1.SessionMcpServer_Connected{Connected: &conversationv1.SessionMcpServerConnected{}},
		},
	}}
}

func modelChangedUpdate() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_ModelChanged{
		ModelChanged: &conversationv1.SessionModelChanged{},
	}}
}

func permissionModeChangedUpdate() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_PermissionModeChanged{
		PermissionModeChanged: &conversationv1.SessionPermissionModeChanged{},
	}}
}

func networkResumeWaitsUpdate() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_NetworkResumeWaits{
		NetworkResumeWaits: &conversationv1.SessionNetworkResumeWaits{
			Waits: []*conversationv1.SessionNetworkResumeWait{{
				Work:        &conversationv1.DetachedWorkId{Value: "w-1"},
				FailedAtMs:  1700000000000,
				GivesUpAtMs: 1700001800000,
			}},
		},
	}}
}

func vendorErrorRetryUpdate() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_VendorErrorRetry{
		VendorErrorRetry: &conversationv1.SessionVendorErrorRetry{
			Stated: &conversationv1.SessionVendorErrorRetry_Scheduled{Scheduled: &conversationv1.SessionVendorErrorRetryScheduled{Attempt: 1, NextAttemptAtMs: 1700000030000, Status: "Overloaded"}},
		},
	}}
}

func networkResumeOutcomeUpdate() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_NetworkResumeOutcome{
		NetworkResumeOutcome: &conversationv1.SessionNetworkResumeOutcome{
			Work:    &conversationv1.DetachedWorkId{Value: "w-1"},
			Outcome: &conversationv1.SessionNetworkResumeOutcome_Resumed{Resumed: &conversationv1.SessionNetworkResumeResumed{}},
		},
	}}
}

func rateLimitStatusUpdate() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_RateLimitStatus{
		RateLimitStatus: &conversationv1.SessionRateLimitStatus{
			Status: &conversationv1.SessionRateLimitStatus_Allowed{Allowed: &conversationv1.SessionRateLimitAllowed{}},
		},
	}}
}

func compactingUpdate() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_Compacting{
		Compacting: &conversationv1.SessionCompacting{},
	}}
}

func queryDiedUpdate() *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_QueryDied{
		QueryDied: &conversationv1.SessionQueryDied{
			Cause: &conversationv1.SessionQueryDied_UnexpectedEof{UnexpectedEof: &conversationv1.SessionQueryUnexpectedEof{}},
		},
	}}
}

// routeNow applies one frame through the watcher's own routing SYNCHRONOUSLY
// and returns exactly the sink calls it made.
//
// WHY NOT A SENTINEL: the sentinel bound works only WITHIN one stream, because
// one stream's frames are consumed one at a time. Two streams are two
// goroutines with no order between them, so a frame on the session or a bash
// stream cannot be bounded by a sentinel on the agent stream. A synchronous
// call is the exact bound, and the stream plumbing that would otherwise be
// skipped has tests of its own.
func (h *harness) routeNow(apply func(w *watcher)) []event {
	h.t.Helper()
	h.w.mu.Lock()
	apply(h.w)
	h.w.mu.Unlock()
	// The turn ends recorded under mu reach the lifecycle sink only once it is
	// released, exactly as every stream goroutine does it.
	h.w.flushTurnEnds()
	// A STREAM GOROUTINE'S FLUSH MAY HAVE TAKEN THEM FIRST, between the unlock
	// and the flush above, and still be telling the sinks. Every dispatcher
	// joins `dispatching` before it takes the pending ends under mu, so once
	// this flush found them taken, waiting on it waits for their delivery
	// (the merge gate of 2026-11-25 drained before the lifecycle's two calls).
	h.w.dispatching.Wait()
	return h.drainNow()
}

// drainNow reads everything already recorded and returns it.
func (h *harness) drainNow() []event {
	var seen []event
	for {
		select {
		case e := <-h.rec.ch:
			seen = append(seen, e)
		default:
			return seen
		}
	}
}

// shellWatchFor returns the watcher's own entry for one detached shell.
func (h *harness) shellWatchFor(work string) *shellWatch {
	h.t.Helper()
	h.w.mu.Lock()
	defer h.w.mu.Unlock()
	entry, ok := h.w.shells[work]
	if !ok {
		h.t.Fatalf("no shell watch for %q", work)
	}
	return entry
}

// shimResponse is the agent stream's frame type, spelled once so the
// serialization test's helper signature stays readable.
type shimResponse = shimv1.WatchAgentResponse

// quietAll drains everything the START emitted and returns it, so a test can
// assert on the opening facts themselves.
func (h *harness) quietAll() []event {
	h.t.Helper()
	return h.sentinel(h.main)
}

// collect reads exactly n events.
func (h *harness) collect(t *testing.T, n int) []event {
	t.Helper()
	seen := make([]event, 0, n)
	for len(seen) < n {
		select {
		case e := <-h.rec.ch:
			seen = append(seen, e)
		case <-time.After(waitDeadline):
			t.Fatalf("only %d of %d events arrived", len(seen), n)
		}
	}
	return seen
}

// awaitRecord waits for the watcher to log a record, which is how a test
// observes a branch that touches no sink.
func (h *harness) awaitRecord(t *testing.T, level, operation string) {
	t.Helper()
	ctx, cancel := context.WithTimeout(context.Background(), waitDeadline)
	defer cancel()
	if _, err := h.log.Await(ctx, dlog.RecordQuery{Level: level, Operation: operation}); err != nil {
		t.Fatalf("the record %s/%s was never logged: %v", level, operation, err)
	}
}

// awaitMessages waits for the watcher to log n records of one message, the
// way awaitRecord waits for one record of an operation.
func (h *harness) awaitMessages(t *testing.T, level, message string, n int) {
	t.Helper()
	ctx, cancel := context.WithTimeout(context.Background(), waitDeadline)
	defer cancel()
	if _, err := h.log.AwaitCount(ctx, dlog.RecordQuery{Level: level, Message: message}, n); err != nil {
		t.Fatalf("records of %s/%q: %v", level, message, err)
	}
}

// feedFor addresses one subagent bubble's sub-feed.
func feedFor(agent string) feedid.Feed {
	return feedid.Feed{Agent: agentID(agent)}
}

// assertLiveWork asserts the live set is exactly this one.
func assertLiveWork(t *testing.T, got, want LiveWorkSet) {
	t.Helper()
	assertIDs(t, "agents", agentValues(got.Agents), agentValues(want.Agents))
	assertIDs(t, "shells", workValues(got.Shells), workValues(want.Shells))
	assertIDs(t, "monitors", workValues(got.Monitors), workValues(want.Monitors))
	assertIDs(t, "pending", workValues(got.Pending), workValues(want.Pending))
}

func assertIDs(t *testing.T, what string, got, want []string) {
	t.Helper()
	if len(got) != len(want) {
		t.Fatalf("live %s = %v, want %v", what, got, want)
	}
	for i := range want {
		if got[i] != want[i] {
			t.Fatalf("live %s = %v, want %v", what, got, want)
		}
	}
}

func agentValues(ids []*conversationv1.AgentId) []string {
	out := make([]string, 0, len(ids))
	for _, id := range ids {
		out = append(out, id.GetValue())
	}
	return out
}

func workValues(ids []*conversationv1.DetachedWorkId) []string {
	out := make([]string, 0, len(ids))
	for _, id := range ids {
		out = append(out, id.GetValue())
	}
	return out
}

// assertPerAgentOrder asserts every view saw one agent's activities in the
// order they were sent. The feed and the footer are told under the watcher's
// lock, so each frame's feed call is immediately followed by its footer call:
// nothing from another stream lands between the two. The roster and the
// topbar are told once the lock is released (viewedges.go), so another
// stream's frame may land before them, but each still sees one agent's frames
// in the order sent.
func assertPerAgentOrder(t *testing.T, got []event, agent string, frames int) {
	t.Helper()
	seen := 0
	for i, e := range got {
		if e.name() != "feed.OnActivity" || e.agent != agent {
			continue
		}
		want := agent + "-" + itoa(seen)
		if e.detail != want {
			t.Fatalf("%s activity %d = %q, want %q", agent, seen, e.detail, want)
		}
		if i+1 >= len(got) || got[i+1].name() != "footer.OnActivity" || got[i+1].detail != want {
			t.Fatalf("%s activity %q was interrupted between the feed and the footer", agent, want)
		}
		seen++
	}
	if seen != frames {
		t.Fatalf("the feed saw %d of %s's %d activities", seen, agent, frames)
	}
	for _, view := range []string{"sidebar.OnActivity", "topbar.OnActivity"} {
		n := 0
		for _, e := range got {
			if e.name() != view || e.agent != agent {
				continue
			}
			if want := agent + "-" + itoa(n); e.detail != want {
				t.Fatalf("%s took %s activity %d = %q, want %q", view, agent, n, e.detail, want)
			}
			n++
		}
		if n != frames {
			t.Fatalf("%s took %d of %s's %d activities", view, n, agent, frames)
		}
	}
}

// routeReaping sends a frame that REAPS its own stream and returns exactly the
// sink calls it provoked.
//
// A SENTINEL CANNOT BE USED HERE, and using one is a real flake rather than a
// theoretical one. The reap closes the very stream the sentinel would ride
// (reapAgentLocked hands the stream to `go stream.Close()`), so the sentinel
// send races that goroutine: on a quiet box the reader is back in Recv first
// and takes the frame, and under load the close wins, Recv answers io.EOF, the
// reader exits, and the send blocks until the failure deadline.
//
// The bound is the stream's OWN END instead. The reader returns to Recv only
// after routing and its off-lock flush have finished, so an io.EOF answered
// there means every sink call this frame provoked is already recorded -- which
// makes the drain below both complete AND exhaustive, so an unexpected extra
// call still fails the assertion.
func (h *harness) routeReaping(stream *watchtest.Stream[*shimResponse], frame *shimResponse) []event {
	h.t.Helper()
	stream.Send(h.t, frame)
	stream.AwaitDrained(h.t)
	return h.drainNow()
}

// awaitLinkFault reads events until the lifecycle sink's lost-link evidence
// arrives, and answers it.
func (h *harness) awaitLinkFault(t *testing.T) LinkFault {
	t.Helper()
	deadline := time.After(waitDeadline)
	var seen []event
	for {
		select {
		case e := <-h.rec.ch:
			if e.name() == "lifecycle.OnLinkFault" {
				return *e.linkFault
			}
			seen = append(seen, e)
		case <-deadline:
			t.Fatalf("no link fault arrived; saw %v", names(seen))
			return LinkFault{}
		}
	}
}

// awaitRefusal waits for the refused-open evidence the lifecycle sink is
// handed.
func (h *harness) awaitRefusal(t *testing.T) WatchOpenRefusal {
	t.Helper()
	return h.awaitRefusalAfter(t, nil)
}

// awaitRefusalAfter is awaitRefusal for a refusal that may already be among
// SEEN, the events a route or sentinel read returned: an open's refusal lands
// on its own goroutine, so a sentinel read after the frame that provoked the
// open may have consumed it before the test asks.
func (h *harness) awaitRefusalAfter(t *testing.T, seenEarlier []event) WatchOpenRefusal {
	t.Helper()
	for _, e := range seenEarlier {
		if e.name() == "lifecycle.OnWatchOpenRefused" {
			return *e.refusal
		}
	}
	deadline := time.After(waitDeadline)
	var seen []event
	for {
		select {
		case e := <-h.rec.ch:
			if e.name() == "lifecycle.OnWatchOpenRefused" {
				return *e.refusal
			}
			seen = append(seen, e)
		case <-deadline:
			t.Fatalf("no refused-open fault arrived; saw %v", names(seen))
			return WatchOpenRefusal{}
		}
	}
}

// sendSessionUpdate pushes one SessionUpdate as the session stream's `update`
// frame, which is the shape the shim client hands the watcher.
func (h *harness) sendSessionUpdate(t *testing.T, u *conversationv1.SessionUpdate) {
	t.Helper()
	h.session.Send(t, &shimv1.WatchSessionResponse{
		Frame: &shimv1.WatchSessionResponse_Update{Update: u},
	})
}

// sendSessionStarted pushes the shim's once-per-watch re-announcement.
func (h *harness) sendSessionStarted(t *testing.T, started *conversationv1.SessionStarted) {
	t.Helper()
	h.session.Send(t, &shimv1.WatchSessionResponse{
		Frame: &shimv1.WatchSessionResponse_SessionStarted{SessionStarted: started},
	})
}

// recordContext answers the context of the FIRST record at one level for one
// operation, which is how a test asserts what a record NAMES rather than only
// that it happened.
func (h *harness) recordContext(t *testing.T, level, operation string) dlog.Context {
	t.Helper()
	if r, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: level, Operation: operation}); ok {
		return dlog.Context(r.Context)
	}
	t.Fatalf("no %s/%s record was logged", level, operation)
	return nil
}

// relink severs the session's standing stream and brings the link back, which
// re-opens the whole fleet. The main watch's re-open is taken as the harness's
// main stream, and its request is returned so a test can read what it asked
// for. Nothing emitted is drained: the caller quiets when it wants to.
func (h *harness) relink(t *testing.T) *shimv1.WatchAgentRequest {
	t.Helper()
	h.session.Fail(errors.New("connection reset"))
	// THE SEVERING'S EDGE IS NAMED BY ITS LINK STATE: a caller that did not
	// quiet the bring-up still holds its connected edge in the recorder, and
	// a wait on the name alone took it for the severing's, so the link was
	// brought back before the severing was seen, which re-opens the fleet
	// without ever leaving connected (the 2026-12-03 gate's
	// TestAWatchOfAnAgentWhoseNewestPageWasLoadedCatchesUp waited forever on
	// a connected edge that was never published).
	h.rec.untilEvent(t, "the severing's sidebar.OnLink", func(e event) bool {
		return e.name() == "sidebar.OnLink" && e.link == shimclient.LinkRedialing
	})
	// THE SEVERING IS RAISED BEFORE THE LINK IS PUBLISHED (setLinkLocked),
	// so the sidebar's link edge read above settles whether one was.
	h.w.mu.Lock()
	severed := h.w.severingRaised
	h.w.mu.Unlock()
	h.client.LinkBack()
	h.session = h.client.NextSessionOpen(t)
	open := h.client.NextAgentOpenFor(t, "")
	h.main, h.mainReq = open.Stream, open.Req
	// THE RE-CONNECTED LINK'S TOPBAR AND SIDEBAR EDGES ARE DELIVERED AFTER THE
	// RUNLINK HOLD IS RELEASED, on that goroutine, while the re-opens read
	// above were served under the hold itself, so the opens returning says
	// nothing about those edges. The sidebar's is the last one publishLinkLocked
	// queues and the queue is delivered in order, so reading to it bounds them
	// (the merge gate of 2026-12-03 saw both land among a later route's cut).
	// The predicate names the CONNECTED edge, so a severing's edge the caller
	// has not yet read is never taken for it.
	seen := h.rec.untilEvent(t, "the re-connected link's sidebar.OnLink", func(e event) bool {
		return e.name() == "sidebar.OnLink" && e.link == shimclient.LinkConnected
	})
	// A RAISED SEVERING ENDS WITH THE RE-OPENED WATCH (linkRestoredLocked):
	// its telling is awaited here, so it never lands among what a test
	// routes next. It comes on the agent stream's goroutine, unordered against
	// the edges above, so one already read is not waited on again.
	if severed && !slices.Contains(names(seen), "lifecycle.OnLinkRestored") {
		h.rec.until(t, "lifecycle.OnLinkRestored")
	}
	return open.Req
}

// withSummary installs a recording summary sink, under the watcher's own lock
// because the stream goroutines read the sink set under it.
func (h *harness) withSummary() *recordingSummarySink {
	ts := &recordingSummarySink{}
	h.w.mu.Lock()
	h.w.sinks.Summary = ts
	h.w.mu.Unlock()
	return ts
}

// cutUpdate wraps a context cut as an agent-plane update.
func cutUpdate(cut *conversationv1.ContextCut) *conversationv1.AgentUpdate {
	return &conversationv1.AgentUpdate{Update: &conversationv1.AgentUpdate_ContextCut{ContextCut: cut}}
}

// compactedCut is a completed compaction.
func compactedCut() *conversationv1.ContextCut {
	return &conversationv1.ContextCut{Cut: &conversationv1.ContextCut_Compacted{Compacted: &conversationv1.ContextCompacted{}}}
}

// clearedCut is a /clear.
func clearedCut() *conversationv1.ContextCut {
	return &conversationv1.ContextCut{Cut: &conversationv1.ContextCut_Cleared{Cleared: &conversationv1.ContextCleared{}}}
}

// failedCompactionCut is a compaction that cut nothing.
func failedCompactionCut() *conversationv1.ContextCut {
	return &conversationv1.ContextCut{Cut: &conversationv1.ContextCut_CompactionFailed{
		CompactionFailed: &conversationv1.ContextCompactionFailed{Error: "prompt too long"},
	}}
}

// cutEntryAt is one page entry carrying the main agent's context cut.
func cutEntryAt(pointer string, cut *conversationv1.ContextCut) *conversationv1.HistoryEntryAt {
	return frameEntryAt(pointer, frameUpdate("main-1", cutUpdate(cut)))
}

// liveCutAt is the main agent's context cut served as a live entry.
func liveCutAt(pointer string, cut *conversationv1.ContextCut) *shimv1.WatchAgentResponse {
	return entryFrameAt(frameUpdate("main-1", cutUpdate(cut)), pointer)
}

// awaitDeparture waits for the lifecycle sink's departure edge.
func (h *harness) awaitDeparture(t *testing.T) departedEdge {
	t.Helper()
	select {
	case d := <-h.rec.departures:
		return d
	case <-time.After(waitDeadline):
		t.Fatalf("no departure was told to the lifecycle sink")
		return departedEdge{}
	}
}

// noMoreDepartures fails if a departure is already standing. Every caller asks
// after a synchronous Close, which tells its departure before it returns, so
// the check waits on nothing.
func (h *harness) noMoreDepartures(t *testing.T) {
	t.Helper()
	select {
	case d := <-h.rec.departures:
		t.Fatalf("an unexpected departure was told: %+v", d.departure)
	default:
	}
}

// foldedMeasurements is one frame the measurements sink was handed.
type foldedMeasurements struct {
	ws ids.WorkspaceID
	m  *shimv1.ShimMeasurements
}

// measurementsSink hands every folded frame to its channel.
type measurementsSink struct {
	folded chan foldedMeasurements
}

func (s *measurementsSink) FoldShimMeasurements(ws ids.WorkspaceID, m *shimv1.ShimMeasurements) {
	s.folded <- foldedMeasurements{ws: ws, m: m}
}

// measurementsSink answers the harness's sink, or none when a test cleared
// it before the start.
func (h *harness) measurementsSink() MeasurementsSink {
	if h.measurements == nil {
		return nil
	}
	return h.measurements
}

// sendMeasurements pushes one measurements frame on the session stream.
func (h *harness) sendMeasurements(t *testing.T, m *shimv1.ShimMeasurements) {
	t.Helper()
	h.session.Send(t, &shimv1.WatchSessionResponse{
		Frame: &shimv1.WatchSessionResponse_Measurements{Measurements: m},
	})
}
