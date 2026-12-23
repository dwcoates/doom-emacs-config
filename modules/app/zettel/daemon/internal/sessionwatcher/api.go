// Package sessionwatcher owns every shim watch for one live workspace, and is
// the daemon's source of connectivity truth for the daemon-to-shim hop.
//
// One instance per live workspace. It opens WatchSession immediately, opens
// WatchAgent for the turn in flight, opens one watch per live-work item and
// one for every detached-work announcement, and reaps each at its terminal.
// Frames flow straight to their consumers: nothing is relayed module by
// module. FREENESS — no in-flight turn AND an empty live-work set — is
// answered here. See ARCHITECTURE.md "sessionwatcher".
package sessionwatcher

import (
	"context"
	"sort"
	"time"
	"zettel/daemon/internal/clock"

	conversationv1 "zettel/proto/conversation/v1"
	shimv1 "zettel/proto/shim/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/lockwatch"
	"zettel/daemon/internal/proflabel"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/wsm"
)

// LinkState is the daemon-to-shim hop of connectivity truth, as the watcher
// republishes it. It aliases the shim client's spelling so the two never
// drift; the render-colors topbar_connectivity table is keyed by it.
type LinkState = shimclient.LinkState

// TurnClose is how a turn ended. It aliases wsm's spelling so the durable
// record and the lifecycle notification cannot disagree.
type TurnClose = wsm.TurnClose

// OutputAddress is where a turn's rows land (wsm.OutputAddress). It aliases
// wsm's spelling for the same reason.
type OutputAddress = wsm.OutputAddress

// LiveWorkSet is the set of detached work items currently live on a session:
// detached subagents and detached shells. An EMPTY set plus no turn in flight
// is what freeness means.
type LiveWorkSet struct {
	// Agents are the live detached subagents.
	Agents []*conversationv1.AgentId
	// Shells are the live detached shells.
	Shells []*conversationv1.DetachedWorkId
	// Monitors are the live background watchers. A monitor opens no stream
	// of its own (the contract gives it none; its feed entry is its call's
	// tool-call card, drawn from the call's own frames), so the watcher
	// tracks its liveness from the announcement and from the monitor
	// activity's own terminal. It counts toward freeness like any other
	// detached item: a session with a live monitor is not free.
	Monitors []*conversationv1.DetachedWorkId
	// Pending are the items the shim's live-work level names whose
	// announcement has not arrived yet, so nothing says what they are. They
	// are LIVE -- freeness counts them -- and a view draws them once their
	// announcement describes them and they move to their own kind's list.
	Pending []*conversationv1.DetachedWorkId
	// ProcessEnded is true on the one publication that follows the vendor
	// process ending -- the shim departing, or the session's query dying --
	// so a view can tell work that LOST its process (nothing will ever state
	// its outcome from that process) from work that simply left the level
	// (whose outcome is on its way).
	ProcessEnded bool
}

// Empty reports whether any detached work is live.
func (s LiveWorkSet) Empty() bool {
	return len(s.Agents) == 0 && len(s.Shells) == 0 && len(s.Monitors) == 0 && len(s.Pending) == 0
}

// AgentMembers answers the set's subagents by value: each live agent's id and
// each pending handle (a pending item is a subagent the level named before its
// announcement described it).
func (s LiveWorkSet) AgentMembers() map[string]struct{} {
	members := make(map[string]struct{}, len(s.Agents)+len(s.Pending))
	for _, agent := range s.Agents {
		members[agent.GetValue()] = struct{}{}
	}
	for _, handle := range s.Pending {
		members[handle.GetValue()] = struct{}{}
	}
	return members
}

// AgentsNewSince answers, sorted, the set's AgentMembers that PREV did not
// hold: the subagents the watcher admitted since the publication PREV was read
// from.
//
// A SUBAGENT NEW TO THE SET IS RUNNING, EVEN ONE A VIEW SAW END. The watcher
// lists a handle it retired only once a live-work level has dropped it, and
// every level naming it after that states a NEW run of the same handle (a
// subagent that resumes on its own keeps its handle; watcher.heldByLevel). So
// a view that took a run's end as final takes a subagent new to the set as
// that new run, and draws it live again.
func (s LiveWorkSet) AgentsNewSince(prev map[string]struct{}) []string {
	var fresh []string
	for id := range s.AgentMembers() {
		if _, held := prev[id]; !held {
			fresh = append(fresh, id)
		}
	}
	sort.Strings(fresh)
	return fresh
}

// The prefixes a live item's record name carries: its kind, then its handle.
const (
	NameAgent   = "agent:"
	NameShell   = "shell:"
	NameMonitor = "monitor:"
	NamePending = "pending:"
)

// Names spells every live item for a record, kind and handle ("agent:<id>",
// "shell:<id>", "monitor:<id>", "pending:<id>"), sorted, so a record of what
// a wait is waiting on names each item the way every live-work record does.
func (s LiveWorkSet) Names() []string {
	names := make([]string, 0, len(s.Agents)+len(s.Shells)+len(s.Monitors)+len(s.Pending))
	for _, a := range s.Agents {
		names = append(names, NameAgent+a.GetValue())
	}
	for _, w := range s.Shells {
		names = append(names, NameShell+w.GetValue())
	}
	for _, w := range s.Monitors {
		names = append(names, NameMonitor+w.GetValue())
	}
	for _, w := range s.Pending {
		names = append(names, NamePending+w.GetValue())
	}
	sort.Strings(names)
	return names
}

// NotificationKind names what a host notification is about. A typed spelling
// rather than a bare string so a new kind is a compiler-visible addition
// rather than a literal invented at a call site.
type NotificationKind string

// The notification kinds.
const (
	// NotificationAgentAddressed is an agent addressing the user — today a
	// blocked question, whose header is the notification's text.
	NotificationAgentAddressed NotificationKind = "agent_addressed"
	// NotificationPermissionRequested is an agent blocked on consent, with the
	// gated call's tool named.
	NotificationPermissionRequested NotificationKind = "permission_requested"
	// NotificationQuestionAsked is a question batch blocking the agent, which
	// gets a permission ask's attention treatment. It carries the first
	// question's chip label, as HostNotificationQuestionAsked.header does.
	NotificationQuestionAsked NotificationKind = "question_asked"
)

// HostNotification is a notification bound for the workspace's host stream:
// what raises the roster's attention marker.
type HostNotification struct {
	// Text is the notification line.
	Text string
	// At is when it was raised.
	At time.Time
	// Kind names it.
	Kind NotificationKind
	// ToolName is set for a permission notification, empty otherwise. It is
	// HostNotificationPermissionRequested.tool_name.
	ToolName string
	// Header is set for a question notification, empty otherwise. It is
	// HostNotificationQuestionAsked.header: the first question's chip label.
	Header string
}

// PlaceOf is where one served entry sits in its conversation: its
// HistoryEntryAt.place, whichever arm established it (a producer's recorded
// place or the store's received stand-in order identically). Nil when the
// serving side stated no place at all.
func PlaceOf(at *conversationv1.HistoryEntryAt) *conversationv1.ConversationPlace {
	if place := at.GetRecordedPlace(); place != nil {
		return place
	}
	return at.GetReceivedPlace()
}

// FeedSink receives everything the feed resolver draws a row from. No method
// carries an output address: the resolver places each row by the address its
// own turn was recorded with (resolve/feed/turnaddress.go).
type FeedSink interface {
	// OnTurnOpened is the TURN-OPEN EDGE: the prompt queue's accepted turn,
	// handed over by the watcher. Nothing on the shim's streams states it for
	// a turn the DAEMON opened -- StartTurn answers with the prompt rather
	// than echoing it on the agent's stream -- so without this edge the feed
	// does not know which turn is running, and a session-scoped death
	// (query_died) has no turn to draw a terminal for.
	OnTurnOpened(ws ids.WorkspaceID, turn ids.TurnID)
	// OnPrompt is a prompt one agent addressed to another.
	OnPrompt(ws ids.WorkspaceID, agent *conversationv1.AgentId, prompt *conversationv1.AgentPrompt, place *conversationv1.ConversationPlace)
	// OnPeerMessage is a message ANOTHER Claude session sent into this
	// conversation — an inter-session peer message or a subagent hand-back. It
	// is never a person's prompt and never this agent's own work; the feed draws
	// it as the abbreviated, right-aligned, purple, expandable peer bubble.
	OnPeerMessage(ws ids.WorkspaceID, peer *conversationv1.PeerMessage, turn *conversationv1.TurnId, place *conversationv1.ConversationPlace)
	// OnPromptRetired removes every row OnPrompt drew for a prompt the store
	// retired (WatchAgentResponse.retired): the user-prompt row, or an agent
	// prompt's two ends.
	OnPromptRetired(ws ids.WorkspaceID, prompt *conversationv1.AgentPrompt)
	// OnPeerMessageRetired removes the row OnPeerMessage drew for a peer
	// message the store retired.
	OnPeerMessageRetired(ws ids.WorkspaceID, peer *conversationv1.PeerMessage)
	// OnApiErrorRetired withdraws the evidence OnApiError recorded for an
	// api_error page line the store retired. `turn` is the retired entry's own
	// stamp.
	OnApiErrorRetired(ws ids.WorkspaceID, agent *conversationv1.AgentId, failed *conversationv1.ApiRequestFailed, turn *conversationv1.TurnId)
	// OnActivity is one unit of a turn's synchronous progress.
	//
	// EVERY ENTRY-DRIVEN METHOD CARRIES `turn`: the entry's own stamp
	// (conversation.v1 HistoryEntryAt.turn), which the feed attributes the row
	// to. Unset for an entry no producer stamped; the feed then falls back to
	// the turn it has in flight.
	//
	// EVERY ENTRY-DRIVEN METHOD ALSO CARRIES `place`: where the entry sits in
	// its conversation (conversation.v1 HistoryEntryAt.place, see PlaceOf),
	// which the feed mints the order key of every row the entry draws from.
	// Nil for an entry whose serving side stated no place; the feed then
	// orders its rows by receipt, after the row they follow.
	OnActivity(ws ids.WorkspaceID, agent *conversationv1.AgentId, act *conversationv1.AgentActivity, turn *conversationv1.TurnId, place *conversationv1.ConversationPlace)
	// OnQuestion is the agent blocking on a choice.
	OnQuestion(ws ids.WorkspaceID, agent *conversationv1.AgentId, q *conversationv1.AgentQuestion, turn *conversationv1.TurnId, place *conversationv1.ConversationPlace)
	// AsksStanding answers every ask whose card stands open, oldest first,
	// each as the start its card was drawn from under the agent that asked.
	// THE FEED IS THE REGISTRY OF STANDING ASKS: every ask any view stands
	// was drawn on it, live or from a page. The watcher reads it to settle
	// every ask the session's facts no longer name open (askreconcile.go).
	AsksStanding(ws ids.WorkspaceID) []*conversationv1.SessionOpenAsk
	// OnPermission is the agent blocking on consent.
	OnPermission(ws ids.WorkspaceID, agent *conversationv1.AgentId, p *conversationv1.AgentPermission, turn *conversationv1.TurnId, place *conversationv1.ConversationPlace)
	// OnContextCut is the AgentUpdate.context_cut page line — /clear, a
	// compaction, or a compaction that failed. The feed draws the separation
	// divider from it. Instantaneous: one frame, no lifecycle.
	//
	// `at` IS THE CUT'S IDENTITY. A cut reaches this daemon once per plane —
	// the shim's stream and the sidecar's file both write the same store entry
	// — so the feed keys its divider on the entry's own stable position rather
	// than on a count of arrivals. See feed.drawContextCut.
	OnContextCut(ws ids.WorkspaceID, agent *conversationv1.AgentId, cut *conversationv1.ContextCut, at *conversationv1.HistoryPointer, turn *conversationv1.TurnId, place *conversationv1.ConversationPlace)
	// OnApiError is the AgentUpdate.api_error page line: a vendor request that
	// failed MID-TURN and the turn went on. EVIDENCE, never a terminal — the
	// turn's end is the frame-level failure arm and nothing else.
	OnApiError(ws ids.WorkspaceID, agent *conversationv1.AgentId, failed *conversationv1.ApiRequestFailed, turn *conversationv1.TurnId, place *conversationv1.ConversationPlace)
	// OnResponseRevision is the AgentUpdate.response_revision page line: a
	// settled response rewritten whole after it settled. The feed draws no
	// row for it and redraws the revised response's bubble instead.
	OnResponseRevision(ws ids.WorkspaceID, agent *conversationv1.AgentId, revision *conversationv1.AgentResponseRevision)
	// OnAgentTerminal is how one agent's stream ended: exactly one of success
	// and failure is set, and turn is set when the terminal ENDS a turn — the
	// main agent's, the turn its own stamp names (or, unstamped, the turn in
	// flight).
	OnAgentTerminal(ws ids.WorkspaceID, agent *conversationv1.AgentId, turn *ids.TurnID, success *conversationv1.AgentSuccess, failure *conversationv1.AgentFailure, place *conversationv1.ConversationPlace)
	// OnMainAgent names the session's MAIN agent: the one whose work is drawn
	// on the root feed. It is stated before any frame that agent's watch
	// carries is routed, and again whenever the naming changes. Nothing else
	// puts an agent on the root: an agent the feed has not been told is the
	// main one and never saw created is unplaceable, never defaulted.
	OnMainAgent(ws ids.WorkspaceID, agent *conversationv1.AgentId)
	// OnDetachedWork is work leaving the stream, which is what makes a bubble
	// outlive its turn.
	OnDetachedWork(ws ids.WorkspaceID, agent *conversationv1.AgentId, work *conversationv1.AgentDetachedWork, turn *conversationv1.TurnId, place *conversationv1.ConversationPlace)
	// OnStandingWork is work the session's opening (SessionStarted.live_work)
	// restated as already running when this watch attached. It is the same
	// work OnDetachedWork would describe, but it is not news: its spawning
	// call was made before the attach, so the feed must not read a call it
	// never draws as a fault.
	OnStandingWork(ws ids.WorkspaceID, work *conversationv1.AgentDetachedWork)
	// OnBash is one detached shell's progress.
	OnBash(ws ids.WorkspaceID, work *conversationv1.DetachedWorkId, bash *conversationv1.AgentBash)
	// OnLiveWorkChanged republishes the AUTHORITATIVE live-work set. A
	// detached shell that leaves it with no terminal of its own will never
	// report again, so its bubble must not go on drawing it running.
	OnLiveWorkChanged(ws ids.WorkspaceID, live LiveWorkSet)
	// OnSessionUpdate is a session-scoped fact that changes rows —
	// query_died, compacting, identity_rotated.
	OnSessionUpdate(ws ids.WorkspaceID, update *conversationv1.SessionUpdate)
	// OnHistoryPage is a watch's opening catch-up page.
	OnHistoryPage(ws ids.WorkspaceID, agent *conversationv1.AgentId, page *conversationv1.HistoryPage)
	// OnSessionStarted is the session's start: the model it runs (which a
	// failed turn's outcome marker names), and the edge on which an
	// Zettel fault's marker learns the restart that followed it worked.
	OnSessionStarted(ws ids.WorkspaceID, started *conversationv1.SessionStarted)
}

// FooterSink receives what the footer's status tree, live-work chips and
// tokens cell resolve from.
type FooterSink interface {
	// OnTurnRunningAtAttach stands a turn the adopted shim was already running
	// when this watcher attached. No turn-open edge will come for it (that
	// passed under the daemon before this one), and no delivery of this
	// daemon's opened it. It is told under the watcher's lock BEFORE the main
	// agent's watch opens, so the running turn's frames land on a turn that
	// already stands. startedAt is the turn row's start, nil when the daemon
	// holds no row for it (the vendor started it while no daemon watched).
	// open is the main agent's items of the turn the shim states still open
	// (conversation.v1.SessionStarted.open_activity), each as the frame that
	// surfaced it, so a call running across the attach stands as running.
	OnTurnRunningAtAttach(ws ids.WorkspaceID, turn ids.TurnID, startedAt *time.Time, open []*conversationv1.SessionOpenActivity)
	// OnTurnOpened is the TURN-OPEN EDGE: the prompt queue's accepted turn,
	// handed over by the watcher. Nothing on the shim's streams states it —
	// the first frame of a turn is an activity, by which time `submitting` is
	// already over — so the footer is told here, and this is what raises
	// `thinking submitting` and starts the strip's clock.
	OnTurnOpened(ws ids.WorkspaceID, turn ids.TurnID)
	// OnMainAgent names the session's MAIN agent, whenever the feed is told
	// it and in the same breath: the working step is the main agent's, and an
	// agent the footer has not been told is the main one is never taken for
	// it.
	OnMainAgent(ws ids.WorkspaceID, agent *conversationv1.AgentId)
	// OnActivity advances the status tree and the activity line.
	OnActivity(ws ids.WorkspaceID, agent *conversationv1.AgentId, act *conversationv1.AgentActivity)
	// OnQuestion moves the footer to waiting.
	OnQuestion(ws ids.WorkspaceID, agent *conversationv1.AgentId, q *conversationv1.AgentQuestion)
	// OnPermission moves the footer to waiting.
	OnPermission(ws ids.WorkspaceID, agent *conversationv1.AgentId, p *conversationv1.AgentPermission)
	// OnApiError is mid-turn evidence the footer draws as a retry notice.
	OnApiError(ws ids.WorkspaceID, agent *conversationv1.AgentId, failed *conversationv1.ApiRequestFailed)
	// OnContextCut is the cut's END SIGNAL. SessionUpdate.compacting says a
	// compaction BEGAN and nothing upstream says it finished, so this record
	// is what clears the footer's compacting and clearing states — which is
	// why the footer sees a page line the feed also draws. A FAILED compaction
	// ends the compacting state too, and the producer's account becomes the
	// footer's evidence rather than passing silently. The cut never ends the
	// TURN: an auto-compaction runs inside one that carries on after it, and
	// the main agent's terminal ends every turn, a `/compact` included.
	OnContextCut(ws ids.WorkspaceID, agent *conversationv1.AgentId, cut *conversationv1.ContextCut)
	// OnContextCutRestated is a cut this watch already routed, served again:
	// it carries only what a second serving can add, the identity of the
	// compaction it concludes, which the first serving may have lacked (the
	// sidecar's version of the same row cannot name it).
	OnContextCutRestated(ws ids.WorkspaceID, cut *conversationv1.ContextCut)
	// OnAgentTerminal retires an agent from the status tree.
	OnAgentTerminal(ws ids.WorkspaceID, agent *conversationv1.AgentId, turn *ids.TurnID, success *conversationv1.AgentSuccess, failure *conversationv1.AgentFailure)
	// OnDetachedWork adds or updates a live-work chip.
	OnDetachedWork(ws ids.WorkspaceID, agent *conversationv1.AgentId, work *conversationv1.AgentDetachedWork)
	// OnBash advances a shell chip.
	OnBash(ws ids.WorkspaceID, work *conversationv1.DetachedWorkId, bash *conversationv1.AgentBash)
	// OnSubagent advances a DETACHED subagent's chip and retires it at that
	// run's own terminal. The counterpart of OnBash: a detached run is
	// addressed by its HANDLE, so its terminal retires the chip whichever
	// stream carried the frame, and the spawning call's stream is never read
	// as a statement about a run that has already left the turn.
	OnSubagent(ws ids.WorkspaceID, work *conversationv1.DetachedWorkId, sub *conversationv1.AgentSubagent)
	// OnSessionUpdate carries context usage, the rate-limit status and the
	// terminals the footer reflects.
	OnSessionUpdate(ws ids.WorkspaceID, update *conversationv1.SessionUpdate)
	// OnSessionStarted is the session's (re)start, which lifts a standing
	// vendor or account block exactly as it lifts the roster's vendor_blocked:
	// the two surfaces must lift it on the same event (resolve/ladder).
	OnSessionStarted(ws ids.WorkspaceID, started *conversationv1.SessionStarted)
	// OnHistoryPage is a watch's opening catch-up page — the frame a RESUMED
	// session's whole prior conversation arrives as.
	//
	// The footer reads ONE thing out of it: that this conversation has
	// already run turns, so an idle strip reads `done` rather than `ready`.
	// Nothing else can state that after a daemon relaunch — the turn-open
	// edge and the turn's terminal both belong to a turn some EARLIER daemon
	// process watched — and a rehydrated feed under a `ready` footer says the
	// conversation never happened.
	OnHistoryPage(ws ids.WorkspaceID, agent *conversationv1.AgentId, page *conversationv1.HistoryPage)
	// OnLink is the connectivity change the footer reflects.
	OnLink(ws ids.WorkspaceID, link LinkState)
	// OnLiveWorkChanged republishes the AUTHORITATIVE live-work set, which is
	// what the footer's `background` arm and its live-work chips mean by LIVE.
	// The same set the roster takes: the watcher reaps each item's watch at
	// its terminal, so it is the one party that knows an item has ENDED, and
	// a footer that decided liveness from its own frame ledger could — and
	// did — report a background task for work that had finished while the
	// roster said ready.
	OnLiveWorkChanged(ws ids.WorkspaceID, live LiveWorkSet)
}

// TopbarSink receives what the topbar's title, model selector, connectivity
// glyph, warnings and context chip resolve from.
type TopbarSink interface {
	// OnSessionStarted carries the session's identity and spawn facts.
	OnSessionStarted(ws ids.WorkspaceID, started *conversationv1.SessionStarted)
	// OnSessionUpdate carries model changes, diagnostics, context usage,
	// account usage and session faults.
	OnSessionUpdate(ws ids.WorkspaceID, update *conversationv1.SessionUpdate)
	// OnContextCut is the cut's END SIGNAL — /clear or a compaction — and the
	// chip's evidence that its last `context_usage` no longer describes the
	// context. A clear or a completed compaction discards the transcript the
	// stale total was read off, so the chip drops that figure rather than
	// stating it until the next reading; a FAILED compaction cut nothing, so
	// the chip keeps the total it already had.
	OnContextCut(ws ids.WorkspaceID, agent *conversationv1.AgentId, cut *conversationv1.ContextCut)
	// OnActivity is here only for the unmodeled-activity warning: an activity
	// the schema does not model is a warning the topbar shows.
	OnActivity(ws ids.WorkspaceID, agent *conversationv1.AgentId, act *conversationv1.AgentActivity)
	// OnLink drives the connectivity glyph and its tone.
	OnLink(ws ids.WorkspaceID, link LinkState)
}

// SidebarSink receives what a roster row's status arm resolves from.
type SidebarSink interface {
	// OnTurnRunningAtAttach stands a turn the adopted shim was already
	// running when this watcher attached, as FooterSink's does.
	OnTurnRunningAtAttach(ws ids.WorkspaceID, turn ids.TurnID, startedAt *time.Time)
	// OnSessionStarted marks the row live.
	OnSessionStarted(ws ids.WorkspaceID, started *conversationv1.SessionStarted)
	// OnAgentTerminal retires the row's thinking state.
	OnAgentTerminal(ws ids.WorkspaceID, agent *conversationv1.AgentId, turn *ids.TurnID, success *conversationv1.AgentSuccess, failure *conversationv1.AgentFailure)
	// OnActivity moves the row to thinking.
	OnActivity(ws ids.WorkspaceID, agent *conversationv1.AgentId, act *conversationv1.AgentActivity)
	// OnDetachedWork moves the row to background.
	OnDetachedWork(ws ids.WorkspaceID, agent *conversationv1.AgentId, work *conversationv1.AgentDetachedWork)
	// OnPermission moves the row to waiting.
	OnPermission(ws ids.WorkspaceID, agent *conversationv1.AgentId, p *conversationv1.AgentPermission)
	// OnApiError is the same mid-turn retry evidence FooterSink.OnApiError
	// takes: the row draws `api_retrying` while it stands, so the roster and
	// the footer are turquoise together, and OnActivity's answer ends both.
	OnApiError(ws ids.WorkspaceID, agent *conversationv1.AgentId, failed *conversationv1.ApiRequestFailed)
	// OnSessionUpdate carries the terminals and faults the row reflects.
	OnSessionUpdate(ws ids.WorkspaceID, update *conversationv1.SessionUpdate)
	// OnLink drives the severed and dead arms.
	OnLink(ws ids.WorkspaceID, link LinkState)
	// OnLiveWorkChanged republishes the AUTHORITATIVE live-work set. The
	// roster's `idle_async` arm is what detached work makes a row say, and an
	// announcement alone can only ever raise it: nothing on the agent's stream
	// states that a detached item has ENDED. The watcher owns that fact — it
	// reaps each item's watch at its terminal — so the set is routed to the
	// roster too, and the arm retires the moment the last item ends rather
	// than at the next turn.
	OnLiveWorkChanged(ws ids.WorkspaceID, live LiveWorkSet)
}

// HoldsSink is deliberately empty of watch-driven methods: the hold tray is
// fed by the prompt queue and the merge orchestrator, never by the watcher.
// It exists so the watcher's constructor takes the same shape as the other
// four sinks and so the tray's owner is named in one place.
type HoldsSink interface{}

// LifecycleSink receives the facts that drive the daemon's own machinery
// rather than a view.
type LifecycleSink interface {
	// OnTurnEnded is what pops the prompt queue and releases a
	// hold-for-turn-end.
	OnTurnEnded(ws ids.WorkspaceID, turn ids.TurnID, how TurnClose)
	// OnTurnAdopted is a turn no queue delivered, which the shim adopted and
	// announced with its prompt row (promptorigin.Adopted): one the VENDOR
	// started on its own (a subagent's hand-back arriving, a task
	// notification; PromptOrigin.VENDOR_STARTED), or one a prompt typed on
	// claude.ai started through the session's Remote Control bridge
	// (PromptOrigin.REMOTE_CONTROL). It is the queue that owns the turn rows
	// and the roster's turn fact, so the queue records it exactly as it
	// records a turn it delivered, and a held prompt waits behind it. Told off
	// the lock, like OnTurnEnded, and always BEFORE that turn's own
	// OnTurnEnded.
	OnTurnAdopted(ws ids.WorkspaceID, adopted AdoptedTurn)
	// OnTurnsEndedUnobserved hands over the turns an adoption found open that
	// the adopted shim's own facts say are no longer in flight: each ended
	// while no daemon was watching. They were never this watcher's turn in
	// flight, so no turn end is told for them and nothing is delivered on
	// their account; their durable rows are closed. It is told off the lock,
	// like OnTurnEnded, and at most once per watcher.
	OnTurnsEndedUnobserved(ws ids.WorkspaceID, turns []ids.TurnID)
	// OnJoiningRestored hands over one turn the session's facts name as
	// JOINING the turn in flight (restoreJoiningLocked): TURN was sent to join
	// INTO by a daemon before this one, and the queue rebuilds that join so
	// its fold or end is met as a join's. It is told off the lock, once per
	// restored join, in the order the facts list them, and BEFORE any turn end
	// or adoption a flush hands over (flushTurnEnds), so a fold never reaches
	// the queue ahead of the join it closes.
	OnJoiningRestored(ws ids.WorkspaceID, turn, into ids.TurnID)
	// OnQueryDied reports that the session's vendor query died: nothing in the
	// shim restarts it, and no prompt can be taken until the session is
	// restarted. It is told off the lock, like OnTurnEnded, and AFTER the turn
	// ends the death closed. An adopted shim whose query had already died
	// re-announces the death, so a boot that adopts it is told too.
	OnQueryDied(ws ids.WorkspaceID)
	// OnSkillsChanged reports that the session's vendor's skill set went
	// stale on disk (conversation.v1.SessionSkillsChanged), naming the paths
	// whose change the shim saw. The vendor loads its skills once, at its
	// start, so the session is owed a new vendor process. It is told off the
	// lock, like OnTurnEnded, on every statement the watch receives -- the
	// shim restates the level on every watch, so a new daemon is told too.
	OnSkillsChanged(ws ids.WorkspaceID, paths []string)
	// OnVendorSessionID reports the vendor session id in force as the shim
	// stated it -- a rotation (a /clear), or a re-announced start on a new
	// watch -- which is the id a later resume names and so the one the session
	// record must hold. It is told off the lock, like OnTurnEnded.
	OnVendorSessionID(ws ids.WorkspaceID, vendorSessionID string)
	// OnConversationAnnouncedFresh reports that the vendor session id a
	// rotation just stated is a fresh, empty conversation: it has written no
	// transcript, so a bring-up that finds none for it has lost nothing. It
	// is told right after OnVendorSessionID, off the lock.
	OnConversationAnnouncedFresh(ws ids.WorkspaceID, vendorSessionID string)
	// OnLiveWorkChanged republishes the live-work set; combined with the
	// in-flight turn it is the freeness answer every lease holder waits on.
	OnLiveWorkChanged(ws ids.WorkspaceID, live LiveWorkSet)
	// OnFree is the FREENESS EDGE: the workspace just went from having work in
	// flight (a turn, or live detached work) to having none. It is told OFF the
	// watcher's lock, on a goroutine of its own that Close joins, because the
	// sink is the prompt queue's bounce registry, which reads this watcher
	// under its own delivery lock. It is told once per transition, never while
	// the workspace simply stays free. WORKENDED is false for a pure attach's
	// first facts, which start the watcher busy so the edge is heard: no work
	// ended there, and the keep-alive cycle's hour of grace is not restarted
	// by it (2026-10-26: every handover reset it).
	OnFree(ws ids.WorkspaceID, workEnded bool)
	// OnNotification raises a host notification and the roster's attention
	// marker.
	OnNotification(ws ids.WorkspaceID, note HostNotification)
	// OnAsksSettled reports that every ask whose notification raised this
	// workspace's attention marker has SETTLED — answered by the user, decided
	// without them, or failed to be put at all. It CLEARS the marker: the
	// marker means an UNSEEN notification, and an ask that is over is not one.
	//
	// It is the counterpart of OnNotification rather than a second spelling of
	// SelectWorkspace's clear: a user who answers a card has looked at the
	// workspace whether or not they ever selected it, and a workspace that is
	// never selected would otherwise wear its marker forever.
	OnAsksSettled(ws ids.WorkspaceID)
	// OnLinkFault reports a link this daemon LOST, as evidence rather than as
	// a view fact: a severed standing stream, or a reaped shim process with
	// its exit code. Each becomes a per-session fault record, which is what
	// SessionHealth answers with — the liveness probe's two booleans cannot
	// carry an exit code and cannot tell a process that died from a stream
	// that broke.
	OnLinkFault(ws ids.WorkspaceID, fault LinkFault)
	// OnDeparted reports that the shim this watcher watched is GONE: its
	// process died (the link went dead), or the watcher was closed on a
	// session that was ending or already reaped. A departure RESOLVES ALL OF
	// ITS IN-FLIGHT WORK -- a turn or a detached item that ran inside the
	// shim's vendor child has ended with it -- and it is the prompt queue's
	// bounce registry that must hear it, because a dead shim produces no
	// other freeness edge. `departed` names the watcher that departed, so a
	// late edge is never taken for a newer shim's. It is told ONCE per
	// watcher.
	//
	// IT MUST NOT BLOCK. It is told inline from Close, and Close runs under
	// the prompt queue's own delivery lock when a held prompt's revival
	// retires the dead session it replaces.
	OnDeparted(ws ids.WorkspaceID, departed Watcher, departure Departure)
	// OnWatchOpenRefused reports a watch open the shim refused for a handle
	// NOTHING announced, or for an expected one whose refusals outlasted the
	// bring-up race. It is evidence of a daemon/shim disagreement about what
	// exists rather than of a broken link. It is told once per run of
	// refusals; the watch is re-opened until it opens.
	OnWatchOpenRefused(ws ids.WorkspaceID, refusal WatchOpenRefusal)
	// OnWatchOpened reports a watch the shim had refused opening after all,
	// which ends the disagreement OnWatchOpenRefused reported.
	OnWatchOpened(ws ids.WorkspaceID)
	// OnLinkRestored reports the link OnLinkFault reported severed serving
	// again under the same live shim: an agent watch opened after the
	// severing, its open reading the store through the shim. It ends the
	// severing.
	OnLinkRestored(ws ids.WorkspaceID)
	// OnLinkChanged reports the shim link's attachment. The VIEWS take the
	// link on their own sinks; this arm exists because the HOST view's
	// `shim_attached` is composed by the server, which cannot see the edge.
	OnLinkChanged(ws ids.WorkspaceID, attached bool)
	// OnSessionDiagnostics is the shim's own health verdict, handed at the
	// daemon's machinery as well as at the topbar: the health reporter's
	// per-session faults are what SessionHealth answers with, and a verdict
	// that only reached a view would never reach that answer. The push is the
	// WHOLE current verdict, so a healthy one retracts the standing faults.
	OnSessionDiagnostics(ws ids.WorkspaceID, diagnostics *conversationv1.SessionDiagnostics)
}

// LinkFaultKind names how the daemon-to-shim link was lost.
type LinkFaultKind string

const (
	// LinkFaultSevered is a standing stream that ended while the shim process
	// is still alive. The daemon redials.
	LinkFaultSevered LinkFaultKind = "severed"
	// LinkFaultDead is a shim process that is gone. Redial stops here.
	LinkFaultDead LinkFaultKind = "dead"
)

// WatchOpenRefusal is a watch OPEN the shim REFUSED before any frame: a
// not_found or failed_precondition answer to the Watch call itself. It is not
// a lost link -- the transport is serving, the shim simply has no such handle
// yet -- so it travels on its own arm and never as a LinkFault.
type WatchOpenRefusal struct {
	// Operation is the rpc whose open was refused ("watch_agent",
	// "watch_bash").
	Operation string
	// Handle is what the open addressed: an AgentId.value, a
	// DetachedWorkId.value, or empty for the main agent's unset target.
	Handle string
	// Detail is the sentence the fault record carries.
	Detail string
}

// LinkFault is one lost link, with whatever evidence the loss carried.
type LinkFault struct {
	// Kind is how the link was lost.
	Kind LinkFaultKind
	// ExitCode is the reaped process's decoded exit status. It is set only on
	// LinkFaultDead, and only when the reap actually decoded one: presence,
	// never a sentinel zero.
	ExitCode *int32
	// Detail is the sentence the fault record carries.
	Detail string
}

// AsksSink is told that an ask of a workspace opened. It returns at once.
type AsksSink interface {
	NeedsInput(ws ids.WorkspaceID)
}

// Sinks is the set a watcher routes into.
type Sinks struct {
	Feed      FeedSink
	Footer    FooterSink
	Topbar    TopbarSink
	Sidebar   SidebarSink
	Holds     HoldsSink
	Lifecycle LifecycleSink
	// Commands keeps the workspace's standing slash-command catalog, which the
	// Emacs composer completes from. REQUIRED: it is not a view, and the
	// catalog has no other reader.
	Commands CommandCatalogSink
	// CacheLapse keeps a backlogged workspace's cache until it lapses
	// (cachelapse.Keeper): every projected lapse a held shim states. REQUIRED:
	// it is not a view, and the projection has no other reader.
	CacheLapse CacheLapseSink
	// Summary is the workspace summary's keeper, told of every /clear.
	// OPTIONAL: nil leaves the summary standing across a clear, which is what
	// every test that does not exercise it leaves it. Production always wires
	// it.
	Summary SummarySink
	// Merge is the merge queue's reading of the session's asks. OPTIONAL:
	// nil routes the asks to the views alone, which is what every test that
	// does not exercise a merge leaves it. Production always wires it, so a
	// merge whose conflict resolution or fixing asks the user draws its tab
	// waiting on the user.
	Merge MergeSink
	// Asks is told each ask that opens LIVE, a question or a permission
	// (wsedges.Hub): the one origin of the needs-input edge agents are told
	// of. An ask restated at attach opened while no daemon watched, and is no
	// edge. OPTIONAL: nil tells no one, which is what every test that does
	// not exercise it leaves it. Production always wires it.
	Asks AsksSink
	// Stalls is the lock stall watchdog the watcher registers its mutex with
	// for as long as it is open. OPTIONAL: nil leaves the mutex unwatched,
	// which is what every test that does not exercise it leaves it.
	// Production always wires it: this mutex is what Submit reads the turn in
	// flight under, and it is the lock that held a workspace for eighteen
	// minutes on 2026-09-27 without a record.
	Stalls lockwatch.Registry
	// Measurements takes the shim's performance counters (the session
	// stream's measurements arm) into the daemon's metrics
	// (runtimemetrics.Surface). OPTIONAL: nil drops them, which is what every
	// test that does not exercise them leaves it. Production always wires it.
	// Its call takes only its own lock, never the watcher's.
	Measurements MeasurementsSink
	// Clock is NOT A SINK but rides the same wiring: the one view of time the
	// watcher stamps its recorded waits with (await.go). REQUIRED: production
	// wires clock.System, and a test a clock it controls.
	Clock clock.Clock
}

// MeasurementsSink folds one shim measurements frame for a workspace.
type MeasurementsSink interface {
	FoldShimMeasurements(ws ids.WorkspaceID, m *shimv1.ShimMeasurements)
}

// CommandCatalogSink is the slash-command catalog table, seen from the
// watcher: every catalog the session states, whole.
type CommandCatalogSink interface {
	// OnCommandCatalog installs the catalog the session just stated,
	// replacing the one that stood.
	OnCommandCatalog(ws ids.WorkspaceID, catalog *conversationv1.SessionCommandCatalog)
}

// CacheLapseSink is the backlogged workspaces' cache keeper, seen from the
// watcher: every projected lapse a held shim states, as stated.
type CacheLapseSink interface {
	OnCacheLapse(ws ids.WorkspaceID, lapse *conversationv1.SessionCacheLapse)
	// OnKeepaliveFailed is a keep-alive whose turn ended in a failure: the
	// answer its request gave when it re-anchored nothing.
	OnKeepaliveFailed(ws ids.WorkspaceID, failed *conversationv1.SessionKeepaliveFailed)
}

// MergeSink is the merge queue, seen from the watcher: every permission and
// question edge, opened by a start and closed by any other result, the same
// edges the footer reads.
type MergeSink interface {
	// OnPermission is a consent ask's edge.
	OnPermission(ws ids.WorkspaceID, agent *conversationv1.AgentId, p *conversationv1.AgentPermission)
	// OnQuestion is a question batch's edge.
	OnQuestion(ws ids.WorkspaceID, agent *conversationv1.AgentId, q *conversationv1.AgentQuestion)
}

// SummarySink is the workspace summary's keeper (wssummary.Keeper), seen from
// the watcher. It is a SEPARATE sink from TopbarSink because it is not a view:
// a /clear ends the conversation the workspace's agent summarized, so the
// keeper drops the summary, and the workspace owes a new one.
type SummarySink interface {
	// OnContextReset is a /clear. A /compact keeps the conversation it
	// summarizes, so it is not a reset.
	OnContextReset(ws ids.WorkspaceID)
	// OnVendorTitle is the vendor's own title for the conversation (its
	// ai-title); empty retracts it.
	OnVendorTitle(ws ids.WorkspaceID, title string)
}

// Departure is how a watched shim went away. See LifecycleSink.OnDeparted.
type Departure struct {
	// Ordered reports that this daemon ended the session itself -- a stop, a
	// kill, a stand-down, a session it announced as ending -- rather than the
	// shim dying on its own.
	Ordered bool
	// Cause names the edge that established the departure.
	Cause DepartureCause
}

// DepartureCause is the edge a departure was established on.
type DepartureCause string

// The departure causes.
const (
	// DepartureLinkDead is the shim's process observed gone: the link went
	// dead while the watcher was open.
	DepartureLinkDead DepartureCause = "link_dead"
	// DepartureClosed is the watcher closed on a session that was ending or
	// whose process was already reaped.
	DepartureClosed DepartureCause = "watcher_closed"
	// DepartureNotTakenUp is a session its shim handed on that no other shim
	// took up (Lost).
	DepartureNotTakenUp DepartureCause = "not_taken_up"
)

// Watcher is one live workspace's watch fleet.
type Watcher interface {
	// AbandonRefusedAsk settles, as abandoned, the ask of KIND under ID when
	// the feed still stands it, because the shim refused an answer to it
	// `no_open_ask`: no gate holds it. It reports whether a standing ask was
	// settled (askreconcile.go).
	AbandonRefusedAsk(kind AskKind, id string) bool
	// Departed reports whether the shim this watcher watched is gone, and
	// how. A departed watcher's recorded turn and live work are HISTORY, not
	// work in flight: they ended with the shim.
	Departed() (Departure, bool)
	// ShimGone reports whether the watched shim is gone: departed, OR reaped
	// with the dead-link edge that records its departure still on its way.
	// The shim client marks itself reaped BEFORE it publishes that edge, so a
	// caller that saw no client (shimclient.Client.Reaped) reads the same
	// fact here and never falls in the gap between the two.
	ShimGone() bool
	// Connected reports whether the daemon-to-shim link is serving.
	Connected() bool
	// Link is the current link state.
	Link() LinkState
	// LiveWork is the current live-work set.
	LiveWork() LiveWorkSet
	// Pointers is the newest pointer this watcher was served on each watch. It
	// is what a SUCCESSOR watcher of the same conversation resumes from
	// (ResumeFrom), and it stays readable after Close for exactly that reason.
	Pointers() Pointers
	// MainKnownThrough is the newest pointer the MAIN agent's watch was served,
	// nil when it was served none. StartTurn states it as known_through, so the
	// accepted turn's opening page carries only what the turn itself wrote.
	MainKnownThrough() *conversationv1.HistoryPointer
	// NoteHistoryLoaded is told every history page a READER'S REQUEST loaded
	// through ReadHistory for one agent (nil: the main agent), and whether it
	// was that agent's NEWEST page. Watches replay no history, so a loaded page
	// is the views' one statement of the conversation before this daemon's
	// streams: it names the main agent when nothing has, tells the footer a
	// turn has already run, and — a newest page only — gives an agent the
	// daemon held no pointer of the pointer its next open catches up from.
	NoteHistoryLoaded(agent *conversationv1.AgentId, page *conversationv1.HistoryPage, newest bool)
	// TurnInFlight reports the open turn, nil when none is.
	TurnInFlight() *ids.TurnID
	// RetryOwed reports that the shim's latest statement of its vendor-error
	// retry (conversation.v1.SessionVendorErrorRetry) is a retry still to be
	// made: scheduled at an instant, or waiting for the network. A retry
	// being made, or none, owes nothing the session's own turns do not carry.
	// It stays readable after the shim departs, which is when it is asked.
	RetryOwed() bool
	// Free reports freeness: no turn in flight, an empty live-work set, an
	// idle vendor, and no standing statement of the shim's that work is live
	// in it (ShimLive). Never judged except while holding the workspace's
	// lease.
	Free() bool
	// OnStandDownRefusedLive takes the shim's refusal of an unforced
	// stand-down as `live` (shim.v1.KillSessionFailure.live) as a fact: the
	// shim is the sole authority on its own liveness, so the workspace is not
	// free until the shim itself states a change -- the named turn's end, a
	// re-announcement or session update leaving the refusal's facts behind, or
	// this watcher's close or departure. Never on a timer (shimlive.go).
	OnStandDownRefusedLive(live *conversationv1.SessionLive)
	// ShimLive reports the shim's standing statement of work live in it, and
	// false when none stands.
	ShimLive() (ShimLive, bool)
	// AwaitFree blocks until the workspace is free, or until ctx ends. It is
	// driven by the stream edges — OnTurnEnded and OnLiveWorkChanged — so a
	// lease holder waits on an EVENT rather than on a poll. A watcher closed
	// under a standing wait answers ErrWatcherClosed.
	AwaitFree(ctx context.Context) error
	// AwaitTurnEnd blocks until the named turn ends and reports how. A turn
	// that ended just before the call is answered from the watcher's memory of
	// recently closed turns, so the caller cannot miss the edge it submitted.
	// A watcher closed under the wait, or before it, answers
	// ErrClosedBeforeTurn when it never had the turn in hand (no caller
	// recorded it going to the shim through this watcher, and no stream or
	// session fact named it), so the turn may yet run on the session's next
	// watcher; otherwise it answers ErrWatcherClosed. ErrClosedBeforeTurn
	// wraps ErrWatcherClosed.
	AwaitTurnEnd(ctx context.Context, turn ids.TurnID) (TurnClose, error)
	// AwaitTurnSettled blocks until the WORK the named turn was opened for
	// ends, and reports how its last turn closed. It is AwaitTurnEnd for every
	// turn but one that failed with a retry Zettel promised
	// (conversation.v1.AgentFailure.retry_promised): that failure ends
	// nothing, and the wait goes on to the turn that ends next on the session,
	// which continues the work, or to the chain's abandonment
	// (conversation.v1.SessionVendorErrorRetryAbandoned), which ends it with
	// the failure. A watcher closed under a chain still awaiting its next turn
	// answers ErrWatcherClosed.
	AwaitTurnSettled(ctx context.Context, turn ids.TurnID) (TurnClose, error)
	// AwaitSessionFacts blocks until the session facts have been taken up
	// (StartSession's answer, or an adopted shim's re-announcement), so a
	// caller adopting a shim mid-work reads its turn in flight rather than
	// the nil before the facts. A watcher closed first answers
	// ErrWatcherClosed.
	AwaitSessionFacts(ctx context.Context) error
	// AwaitMainWatching blocks until the main agent's watch has served its
	// opening page, so a turn started after it loses no frame: the shim opens
	// that page and the watch's live tail together. A watcher closed first
	// answers ErrWatcherClosed.
	AwaitMainWatching(ctx context.Context) error
	// SessionFactsIn reports, without waiting, whether the session facts have
	// been taken up. Until they are, TurnInFlight answers nil for a turn an
	// adopted shim may be running, so "no turn runs" cannot be read from it.
	SessionFactsIn() bool
	// SetMainAgent names the session's main agent — the WatchAgent address the
	// turn runs under. The prompt queue calls it with
	// StartTurnSuccess.prompt.agent after every accepted turn; it is the
	// AUTHORITATIVE source, and the only other one is the main watch's opening
	// history page (an AgentPrompt names its recipient), which is what an
	// adoption with a turn already in flight has to go on. Until one of the
	// two has named it, a terminal cannot be attributed to the main agent and
	// OnTurnEnded is withheld rather than guessed.
	SetMainAgent(agent *conversationv1.AgentId)
	// OnTurnOpening records the turn a caller is ABOUT to hand to the shim,
	// before StartTurn is dispatched. It exists because the shim can put the
	// turn's first frames — its terminal included — on the agent stream
	// before StartTurn's response has been processed here: a terminal routed
	// while no turn is recorded in flight is attributable to nothing and the
	// turn's end is lost, hanging every AwaitTurnEnd on it forever. Recording
	// the turn first makes the attribution independent of that ordering.
	//
	// The caller MUST pair it with either OnTurnOpened (the shim accepted the
	// turn) or OnTurnOpenFailed (it did not).
	OnTurnOpening(ws ids.WorkspaceID, turn ids.TurnID)
	// OnTurnJoining records a turn a caller is ABOUT to send to join the turn
	// in flight (shim.v1.StartTurnRequest.join_running_turn), before StartTurn
	// is dispatched. It waits BEHIND the turn in flight: when the vendor folds
	// its prompt in, its prompt row (conversation.v1.AgentPrompt.folded_into)
	// ends it as wsm.CloseFolded; when the turn in flight ends first, it stands
	// in flight in its place. With no turn in flight it stands at once, as the
	// shim then starts it as its own turn.
	//
	// It reports false, recording nothing, when the turn in flight is one the
	// vendor started: only a turn of the daemon's is joined. The caller MUST
	// pair a true with OnTurnOpened or OnTurnOpenFailed, as OnTurnOpening.
	OnTurnJoining(ws ids.WorkspaceID, turn ids.TurnID) bool
	// OnTurnOpenFailed retires a turn recorded by OnTurnOpening that the shim
	// then refused, so a turn that never started does not stand as in flight.
	OnTurnOpenFailed(ws ids.WorkspaceID, turn ids.TurnID)
	// OnTurnOpened is the prompt queue handing over an accepted turn: the
	// prompt as StartTurn delivered it, and the opening page
	// StartTurnSuccess now carries. It is the ONE entry point for a turn the
	// watcher did not see opened on a stream — it names the main agent,
	// records the turn a terminal will be attributed to, and feeds the page
	// through the same history-page path a watch's own opening page takes.
	//
	// IT DOES NOT MIRROR THE PROMPT: the queue draws the accepted prompt's
	// row itself, and the prompt also arrives as a history entry on the main
	// watch. Two feed rows for one prompt is what routing it here would cost.
	OnTurnOpened(ws ids.WorkspaceID, prompt *conversationv1.AgentPrompt, page *conversationv1.HistoryPage)
	// SessionEnding records that THIS DAEMON is ending the session, before the
	// verb that ends it is dispatched.
	//
	// The shim closes its standing streams as the session goes, and a watcher
	// that has not been told reads the daemon's own act as a transport fault:
	// it records a severing at ERROR, marks the link degraded, and redials
	// watches at a shim the same call is about to stop. Only the caller knows
	// the difference, so only the caller can say.
	SessionEnding(reason string)
	// LetGo records that the watched shim handed its running session on
	// (shim.v1 DetachSession's success). Every watch on it closes and none
	// opens; the turn in flight, the live work and every standing wait stay as
	// they are, because the work still runs. The caller hangs up on the shim
	// only after this returns, so its exit is never read as the session's end.
	// Exactly one of TakeUp and Lost follows, unless the watcher closes first.
	LetGo()
	// TakeUp has this watcher watch client, the shim that attached to the
	// session LetGo let go. Every watch opens on it, catching up from the
	// newest pointer it was served, as after a broken link. A watcher closed
	// meanwhile answers ErrWatcherClosed.
	TakeUp(client shimclient.Client) error
	// Lost records that the session LetGo let go could not be taken over, so
	// its work ended with the shim: the session departs as one whose shim died
	// on its own, and the turn in flight ends as cut.
	Lost(reason string)
	// Close tears down every watch this workspace owns.
	Close() error
}

// Session is what the caller learned when it opened the session, and how the
// watcher's watches begin. The watcher needs both: the SessionStarted states
// the LEVEL it must open watches for (the turn in flight and every live
// detached item), and the Opening decides whether each opening page is the
// first page (a replay) or a catch-up from a predecessor's pointers. See
// opening.go.
type Session struct {
	// Started is StartSession's success, whole.
	Started *conversationv1.SessionStarted
	// Opening is REQUIRED: Start refuses the zero value.
	Opening Opening
	// OpenAtAttach is the workspace's turn rows that were OPEN when this
	// watcher attached to an already-running shim: the adoption's snapshot,
	// taken before the adopted client could be served. When the session facts
	// arrive, every one the shim does not name as its turn in flight, a turn
	// waiting behind it, or a turn joining it ended while no daemon was
	// watching, and is handed to LifecycleSink.OnTurnsEndedUnobserved. A turn delivered after the snapshot
	// is never in it, so a turn this daemon opens is never closed this way.
	// The one the shim names as its turn in flight is still running: the
	// views are told it stands (OnTurnRunningAtAttach), from its row's own
	// start.
	OpenAtAttach []OpenTurn
}

// OpenTurn is one turn row open when a watcher attached.
type OpenTurn struct {
	ID ids.TurnID
	// StartedAt is when the turn row was opened.
	StartedAt time.Time
}

// Start builds and starts one workspace's watcher against its shim client.
// Every goroutine the watcher runs is labeled by its workspace
// (internal/proflabel), so a CPU profile splits by workspace.
func Start(ctx context.Context, ws ids.WorkspaceID, client shimclient.Client, session Session, sinks Sinks, log dlog.Logger) (w Watcher, err error) {
	proflabel.Do(ctx, ws, func(ctx context.Context) { w, err = start(ctx, ws, client, session, sinks, log) })
	return w, err
}

// AdoptedTurn is a turn the shim adopted, as its prompt row announced it.
type AdoptedTurn struct {
	// Turn is the turn the shim minted.
	Turn ids.TurnID
	// Origin is the prompt row's origin, one promptorigin.Adopted names.
	Origin conversationv1.PromptOrigin
	// Said is what the prompt row says: the claude.ai prompt's text for a
	// REMOTE_CONTROL turn, nothing for a VENDOR_STARTED one.
	Said *conversationv1.UserSaid
}
