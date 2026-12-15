package feed

import (
	"context"
	"errors"
	"fmt"
	"sync"
	"time"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"google.golang.org/protobuf/proto"

	"agent-repld/internal/dlog"
	"agent-repld/internal/feedid"
	"agent-repld/internal/feedorder"
	"agent-repld/internal/ids"
	"agent-repld/internal/inflight"
	"agent-repld/internal/keyedmutex"
	"agent-repld/internal/latestmodel"
	"agent-repld/internal/paint"
	"agent-repld/internal/publish"
	"agent-repld/internal/pullrefs"
	"agent-repld/internal/sessionwatcher"
	"agent-repld/internal/wsm"
)

// errNotARow is what a family function answers for a frame that DRAWS NOTHING
// — an unmodeled tool, a succeeded hook, an artifact listing. It is a typed
// answer rather than a nil row so a caller can never mistake "nothing to draw"
// for "the resolver failed".
var errNotARow = errors.New("feed: this frame draws no row")

// resolver is the feed resolver. One instance serves every workspace; the
// per-workspace state hangs off it under one mutex, because every input is an
// event and none of them is long-running.
type resolver struct {
	deps Deps

	mu         heldMutex
	workspaces map[ids.WorkspaceID]*wsState
	// primes is each workspace's facts read off the mutex (prime.go), keyed
	// by workspace: a sync.Map, because it is read and filled without mu.
	primes sync.Map
	// names is every workspace's display name read off the mutex
	// (names.go), keyed by workspace.
	names sync.Map
	// tokens is the whole watch-token table: minting here is what makes a
	// token opaque, foreign tokens detectable, and pinning exact.
	tokens map[string]*watchToken
	// tokenSeq mints token values.
	tokenSeq uint64
	// loggers caches each workspace's resolved durable logger.
	loggers map[ids.WorkspaceID]dlog.Logger
	// loads serializes each workspace's page loads across the read they make
	// off mu (book.go loadMu).
	loads keyedmutex.Set[ids.WorkspaceID]
	// held is each workspace's held section accumulation (held.go). It lives
	// here rather than on wsState so a bind's reset, which empties the feed,
	// keeps what the prompt queue and the merge orchestrator still hold.
	held map[ids.WorkspaceID]*heldState
	// askMu guards hostAsks, which is read OFF mu (hostask.go).
	askMu sync.Mutex
	// hostAsks is each workspace's standing ask as the host view carries it.
	hostAsks map[ids.WorkspaceID]*agentreplv1.HostAsk
	// askChanges announces every workspace whose hostAsks entry moved.
	askChanges publish.Events[ids.WorkspaceID]
	// labelChanges announces every workspace whose root feed changed what a
	// composer's entry can target (composer.go).
	labelChanges publish.Events[ids.WorkspaceID]
	// deliveries is every cross-session message a row here was drawn for, by
	// its delivery id: what is known of its two ends, and the rows waiting to
	// name them (peerdelivery.go). Across workspaces, because one message's two
	// ends are two workspaces' rows.
	deliveries map[string]*peerDelivery
	// pullTargets is the GitHub repository each workspace's `#<number>`
	// references link into (pullrefs.go). It lives here rather than on
	// wsState so a reset, which empties the feed, keeps it.
	pullTargets map[ids.WorkspaceID]pullrefs.Target
	// pullUnowned is the account root of each workspace whose references
	// link nowhere for want of a GitHub owner (pullrefs.go). It lives here
	// for the reason pullTargets does.
	pullUnowned map[ids.WorkspaceID]string
	// pullKnown is the pull requests each workspace's text has named, which
	// its bare references resolve against (pullrefs.go, knownPulls). It lives
	// here for the reason pullTargets does.
	pullKnown map[ids.WorkspaceID]*pullrefs.Known
	// responseLinksSeen is the web links each workspace's responses named
	// that the response link sink took (responselinks.go).
	responseLinksSeen map[ids.WorkspaceID]map[string]bool
	// responseLinkOutbox is the response links handed over and not yet
	// stored, drained off mu in draw order (responselinks.go).
	responseLinkOutbox responseLinkOutbox
}

// wsState is one workspace's whole feed universe plus the accumulation every
// piecemeal frame folds into.
type wsState struct {
	// sourceUps counts the history sources that came up (SourceUp) and the
	// watches that opened (kickWaitingReaders): a read that found no source
	// compares it with the count it began at, so a source that came up while
	// the read was in flight loads the page at once (awaitSource), never lost
	// between the failed read and the reader's mark.
	sourceUps uint64
	// answeredAt is when agent output a reader sees as the agent answering
	// (answersPrompt) was last first drawn live in the root feed, or when this
	// state was born if none has been since: the feed cannot vouch for what
	// was drawn before it was watching (AnsweredSince).
	answeredAt time.Time
	// rolledBack is the turns rolled back (rollback.go): no row of one is
	// drawn.
	rolledBack map[ids.TurnID]bool
	// rollingBack is the turns a rollback is cutting away while it runs
	// (rollback.go, HoldTurns): a row of one is withheld rather than drawn
	// until the rollback settles.
	rollingBack map[ids.TurnID]bool
	// withheld is the rows of rollingBack turns that arrived while held, in
	// arrival order: dropped when the rollback lands, drawn when it is refused.
	withheld []withheldRow
	// signedIn is the turns whose account failure a completed sign-in
	// answered (signin.go): no failure row of one is drawn.
	signedIn map[ids.TurnID]bool
	// signInTurns is the turns whose ending offers the sign-in action, so
	// every broken bubble of one carries the action too (signin.go).
	signInTurns map[ids.TurnID]bool
	// reconnected is the turns whose connection failure the network coming
	// back answered (reconnect.go): their connection-failed card is not drawn.
	reconnected map[ids.TurnID]bool
	// networkFaults is the network faults standing for the workspace, by
	// record id (reconnect.go): the last one closing is the connection back.
	networkFaults map[string]bool
	// networkBackAtMs is when the last network fault closed, epoch ms, 0 when
	// none has closed in this process (reconnect.go): a connection-failed
	// ending that failed at or before it was answered by that return.
	networkBackAtMs int64
	// promptSaid is each delivered prompt as said, by the turn it opened, so a
	// rollback can hand it back to the composer (rollback.go).
	promptSaid map[ids.TurnID]*conversationv1.UserSaid
	id         ids.WorkspaceID

	// feeds are the workspace's feeds, keyed by the encoded feed address.
	feeds map[string]*feedState
	// feedAddrs remembers each key's decoded address, for breadcrumbs.
	feedAddrs map[string]feedid.Feed
	// subFeeds maps a sub-feed's key to the bubble row that owns it, which is
	// how a page deep inside nesting draws its crumbs.
	subFeeds map[string]*subFeedHead

	// address is the output address a lease holder installed, nil when none
	// stands. IT DRAWS NOTHING BY ITSELF: it is the address the prompt queue
	// records on a turn the lease holder itself starts (turnaddress.go), and a
	// row is drawn at its own turn's address, never at this one.
	address *sessionwatcher.OutputAddress
	// turnAddresses is the address each addressed turn draws at, as the
	// prompt queue recorded it (AddressTurn) or a replay read it back
	// (Deps.TurnAddresses). A turn absent from it draws on the root feed and
	// its agents' sub-feeds. See turnaddress.go.
	turnAddresses map[ids.TurnID]*sessionwatcher.OutputAddress
	// turnSenders is the workspace whose agent sent each agent-sent turn's
	// prompt, as the prompt queue recorded it (SenderTurn) or a replay read it
	// back (Deps.TurnSenders). See turnsender.go.
	turnSenders map[ids.TurnID]ids.WorkspaceID
	// outlivedReported records each addressed turn whose frame was drawn after
	// the address it was recorded at stopped standing, so that is said once.
	outlivedReported map[ids.TurnID]bool

	// mainAgent is the session's main agent, as the session watcher NAMED it
	// (OnMainAgent). Its rows are the root feed's; every other agent's rows are
	// on the sub-feed its spawn minted. An agent that is neither is
	// UNPLACEABLE: nothing is drawn for it, and the failure is reported loudly
	// rather than landing on the root — the root is the main agent's because it
	// IS the main agent, never as a default.
	mainAgent string
	// newConversation is set when the session came up on a NEW conversation
	// (NoteFreshBook: a fresh start or a fork) and cleared by the naming that
	// follows. A new conversation has a new main agent, so the naming it
	// awaits replaces the one standing because the conversation changed,
	// never because the main agent was renamed under the same one.
	newConversation bool
	// agentFeeds maps a created subagent's id to its sub-feed key.
	agentFeeds map[string]string

	// chessBoards is every drawn chess board, by its unit, so a change to its
	// session's board re-publishes it (chessboard.go).
	chessBoards map[string]chessBoardRow

	// synthSeq is the per-workspace monotonically increasing synthesized
	// sequence non-durable rows mint their identity from.
	synthSeq uint64

	// plane is the ORDERING PLANE rows are currently being drawn into. It is
	// planeLive except while a history page is being replayed, and it is what
	// keeps a fork's inherited past below the rows the fork draws for itself
	// no matter which of the two arrives first.
	plane rowPlane
	// lineage is where a fork's inherited past is read from, nearest
	// generation first, and inheritedAgents its books: a row of one of them is
	// a root-feed row (lineage.go). Both empty for a workspace that is no fork.
	lineage         []LineageSegment
	inheritedAgents map[string]bool
	// holdingPushes is set while a history page is being replayed: every
	// publication is held on its feed until the page is wholly placed
	// (resolver.holdPushes).
	holdingPushes bool
	// load is the reader-requested page load being drawn, nil outside one
	// (book.go): what its feed's book is told of every row it draws.
	load *pageLoad

	// units is the per-activity accumulation: the start facts a settled frame
	// is drawn against, and the fold of a growing one.
	units map[string]*unitState
	// responses is the prose fold, keyed by activity id.
	responses map[string]*proseState
	// thinking is the reasoning fold, keyed by activity id. Kept SEPARATE from
	// responses so the response-only logic (directive suppression, answer-row
	// filing) can never reach a thinking fold: a thinking bubble is never the
	// turn's answer and is never suppressed as a directive's empty prose.
	thinking map[string]*proseState
	// plans is the agent's current plan episode, keyed by agent id. It is the
	// OPEN one, or the last one once that has settled.
	plans map[string]*planState
	// planUnits attributes a plan-mode call to its episode, keyed by activity
	// id, so the same call re-delivered is never taken for a new episode.
	planUnits map[string]*planState
	// shells is the detached-shell accumulation, keyed by detached work id.
	shells map[string]*shellState
	// liveShells is the detached shells the session watcher's live set held at
	// its last publication, keyed by work id. A shell that leaves it without
	// having settled is settled lost (settleShellsLeftLive).
	liveShells map[string]struct{}
	// liveMonitors is the monitors the live set held at its last publication,
	// keyed by unit. A monitor that leaves it with its card still running has
	// that card settled (settleMonitorsLeftLive).
	liveMonitors map[string]struct{}
	// liveAgents is the detached subagents the live set held at its last
	// publication, keyed by the id the set lists each by (its agent, or its
	// handle). A bubble whose subagent leaves it still drawn live is settled
	// lost (settleSubagentsLeftLive).
	liveAgents map[string]struct{}
	// levelMode records that the session's shim speaks the live-work level
	// (conversation.v1 SessionContract), so the live set is the vendor
	// process's own statement and a bubble it does not name is NOT running.
	levelMode bool
	// levelKnown records that a live set has been published since the
	// session's facts were taken: until then nothing may be judged against it.
	levelKnown bool
	// everLive is every id any published live set has named, so a bubble that
	// LEFT the set (settling) is told from one no set ever named (lost).
	everLive map[string]struct{}
	// replaying is true while a history page is being drawn, so a bubble
	// created by the page is marked as drawn from the record (fromHistory).
	replaying bool
	// heldDetachments are what a held detachment's announcement said about
	// whose work it is, by unit, kept so the claim can check it against the
	// agent that turns out to carry the unit, and so a detachment that never
	// finds its unit is reported with its full context.
	heldDetachments map[string]heldDetachment
	// announcedAgents are the agents a detachment announcement NAMED for a
	// unit that had drawn no bubble yet, by unit. The announcement's subagent
	// kind names the running agent (AgentDetachedWork.kind), and for a
	// subagent RESUMED BY SENDMESSAGE nothing else ever does: the unit is the
	// send, so no spawn start will arrive to name it. The bubble takes it when
	// it is first drawn (drawSubagent).
	announcedAgents map[string]*conversationv1.AgentId
	// detachedUnits are the units a detachment announced BEFORE this resolver
	// had drawn them, kept so the placement survives the order the frames
	// arrive in. A store replay is the ordinary case: a unit's row replays at
	// the position of its LAST upsert — its terminal — which is after the
	// detachment that was announced while it was still running, so a resolver
	// that could only apply a detachment to an already-drawn unit redrew the
	// work as if it had never left the turn.
	detachedUnits map[string]string
	// unitsBeforeView is every unit a held detachment showed was called
	// before this view could see it, by the source that showed it (holdSource).
	// Unit ids are unique, so the facts outlive the hold and the turn.
	unitsBeforeView map[string]detachmentSource
	// runningAtAttach is every turn a session opening named as in flight
	// while this view had not seen it opened live (OnSessionStarted): a turn
	// this view attached to in its middle, whose earlier calls it never heard.
	runningAtAttach map[ids.TurnID]bool
	// openedLive is every turn this view saw opened as it happened, by the
	// daemon's hand-over or a live prompt (knowTurn).
	openedLive map[ids.TurnID]bool
	// subagents is the bubble accumulation, keyed by the SPAWN unit's id.
	subagents map[string]*subagentState
	// peerMessages is every inter-session peer message drawn here, by its id,
	// so its bubble can be drawn again when the workspace that sent it becomes
	// known (peerdelivery.go).
	peerMessages map[string]*conversationv1.PeerMessage
	// vendorTasks is every sender task id a message from an agent of this
	// session named, what the record answered for it, and the bubbles waiting
	// on it (vendortask.go).
	vendorTasks map[string]*vendorTask
	// standing holds each permission row's offered standing token, DAEMON-SIDE.
	standing map[string]*conversationv1.AgentPermissionStanding
	// permissionRows maps a permission ask id to the row it drew, so a
	// decision upserts the same row.
	permissionRows map[string]*permissionState
	// gatedCalls maps a permission ask id to the activity it gates, so a
	// denial marks that call denied.
	gatedCalls map[string]string
	// questionAsks maps a question ask id to what the daemon SERVED for it, so
	// an answer is delivered to the right agent and echoed against the batch
	// the user actually saw.
	questionAsks map[string]*questionState
	// askSeq numbers the asks this workspace opened, so the oldest standing
	// one is decidable (StandingAsk).
	askSeq uint64
	// turnEvidence collects per-turn evidence lines — a mid-turn api error, a
	// compaction that failed — that the turn's terminal row surfaces.
	turnEvidence map[string][]turnEvidenceLine
	// turnRefusals records that a response in this turn ended on the vendor's
	// REFUSAL. conversation.v1's AgentModelError is an empty message, so the
	// terminal alone cannot say whether the model errored or refused; the
	// response's own AgentResponseFailureReason.refused is the only place that
	// fact is stated, and the terminal row is drawn after it.
	turnRefusals map[string]bool
	// turnProduced records that a turn drew a row besides its prompt and its
	// ending: a turn that produced nothing offers to resend its prompt on its
	// ending's outcome marker (marker.go).
	turnProduced map[ids.TurnID]bool
	// awaitingRestart are the agent-repl-fault endings drawn live that wait
	// on the session's next start, which says on each that the restart that
	// followed worked (marker.go).
	awaitingRestart []restartWatch
	// model is the model the session runs, from its start and its model
	// changes; "" until one is seen. A live ending's marker names it.
	model string
	// account is the logged-in email the session spends as, and accountKnown
	// whether one is (SetAccount). A live ending's marker names it.
	account      string
	accountKnown bool
	// turnInFlight is the turn the session is running, learned from the rows
	// it stamps. It is what a session-scoped death (query_died) terminates.
	turnInFlight *ids.TurnID
	// turnStamp is the turn ROWS ARE ATTRIBUTED TO. It tracks turnInFlight
	// except across a QUERY DEATH, which is the one ending that still OWES
	// rows: the gate's stand-down denies every permission ask left pending,
	// and those denials arrive after the death's terminal row. They belong to
	// the turn that was running — feed.proto leaves `turn` unset only "for a
	// row that belongs to no turn" — so the death keeps the stamp standing
	// while an ordinary terminal clears it.
	turnStamp *ids.TurnID
	// replayTurn is the turn a HISTORY REPLAY is standing in: the turn of the
	// last main-agent prompt THIS PAGE drew, cleared by the terminal that ends
	// it and at both ends of every page. A replayed terminal is charged to this
	// and never to turnInFlight, because the page's head can open mid-turn: its
	// oldest terminals end turns whose prompts are older than the page, and the
	// live turn the queue just opened is not one of them. Charging that orphan
	// to turnInFlight drew a turn_ended row for a turn that had only begun
	// (every turn open repaints the opening page) and settled its prompt.
	replayTurn *ids.TurnID
	// replayCloses is the durable close of every turn the page being replayed
	// opens, read before the replay (recordedCloses). A replayed turn left with
	// no terminal of its own is ended from it (turnclosed.go). Nil outside a
	// replay.
	replayCloses map[ids.TurnID]wsm.RecordedClose
	// entryTurn is the STAMP of the entry being drawn (HistoryEntryAt.turn),
	// in force only while that entry is drawn (drawingEntry). Nil for an
	// unstamped entry, which is what selects the positional fallback.
	entryTurn *ids.TurnID
	// entryPlace is the CONVERSATION PLACE of the entry being drawn
	// (HistoryEntryAt.place), in force only while that entry is drawn
	// (placingEntry): what the order key of every row it first draws is
	// minted from (order.go). Nil for an entry whose serving side stated none,
	// and outside any entry.
	entryPlace *conversationv1.ConversationPlace
	// inEntry reports that an entry is being drawn at all, placed or not, so a
	// row an unplaced entry draws is recorded as the protocol's receipt-order
	// fallback rather than as a row the daemon made itself.
	inEntry bool
	// replayTail is, per feed key, the order key the replay in progress last
	// drew in that feed (placed, or restated from the entry in force, never a
	// restatement of another row: replayDrew): what a row the replay makes
	// itself follows (order.go). Emptied at the start of every replay.
	replayTail map[string]string
	// knownTurns is every turn this feed has seen OPENED: a prompt drawn for
	// it, or the daemon handing it over (entryturn.go).
	knownTurns map[ids.TurnID]bool
	// predatesPage is every turn a replay met at a page's head whose prompt is
	// older than the page, so its later entries are not judged again.
	predatesPage map[ids.TurnID]bool
	// unknownTurnsReported is every stamped turn already reported as naming a
	// prompt its book does not carry, so the ERROR is written once per turn.
	unknownTurnsReported map[ids.TurnID]bool
	// replayPromptDrawn, replayAtFloor and replayUnstamped describe the page
	// being replayed: whether it has drawn a main-agent prompt yet, whether it
	// claims to reach the book's floor, and how many of its entries carried no
	// stamp and were attributed by position.
	replayPromptDrawn bool
	replayAtFloor     bool
	replayUnstamped   int
	// clearTurns is the set of turns the daemon opened as a `/clear`. A clear's
	// visible outcome is the cleared divider it leaves, NOT a terminal row: the
	// turn is interrupted to make the cut, and drawing that interrupt as a
	// bubble below the divider is the "response cut short" card a clear must
	// never leave. Membership is what lets drawTerminal suppress that bubble and
	// lets drawContextCut recognise the cut as the confirmation of the optimistic
	// red bar the receipt path drew.
	clearTurns map[ids.TurnID]bool
	// clearConfirmed records that a clear turn's ContextCut(Cleared) actually
	// arrived — the clear SUCCEEDED. Only a confirmed clear suppresses its
	// terminal; a clear that never confirmed FAILED, and its failure is surfaced
	// loudly while its optimistic red bar is retired.
	clearConfirmed map[ids.TurnID]bool
	// clearedTurnByPointer maps a confirmed clear cut's store pointer back to the
	// turn it belongs to, so the SECOND plane's delivery of the same cut — which
	// can land after the turn's terminal, with no turn in flight — still resolves
	// to the one turn-keyed divider row rather than minting a second red bar.
	clearedTurnByPointer map[string]ids.TurnID
	// directiveTurns is the set of turns the daemon opened as a context-cut
	// DIRECTIVE — /clear or /compact. A directive is not a conversational prompt,
	// so it draws no user-prompt bubble AND no response bubble: its only visible
	// outcome is the separation bar and the feed it clears. The set is what lets
	// drawAgentPrompt and drawResponse skip the prompt/response frames the shim
	// emits for the directive turn.
	//
	// IT IS NEVER FORGOTTEN once set. Each store plane delivers the directive's
	// frames independently, and the file plane's copy can land AFTER the turn's
	// terminal has cleared the in-flight fact; a set that dropped the turn at the
	// terminal let that late copy draw a stale bubble below the bar (the owner's
	// "/clear renders after a later prompt").
	directiveTurns map[ids.TurnID]bool
	// directiveUnits is the set of response units a directive turn produced, so a
	// LATE re-delivery of that response — after the terminal cleared the in-flight
	// turn, when the unit can no longer be attributed to its directive turn — is
	// suppressed too.
	directiveUnits map[string]bool
	// answerRows maps a response activity id to the row it drew, so the turn's
	// conclusion can name its answering row.
	answerRows map[string]*frontendv1.FeedId
	// pendingAnswers are the answers a replayed terminal named whose turn's
	// earlier steps stand on an older page the walk has not loaded
	// (finalanswer.go, answerOnUnloadedPage), by answering unit, each with its
	// turn. The row is stamped final the moment the walk draws it.
	pendingAnswers map[string]string

	// finalAnswers is the ORDERED list of this workspace's root-feed
	// final-response rows — the rows a concluded turn named as its answer, the
	// ones the webapp draws with the GREEN final-answer border. It is the
	// selectable set reply-to-a-past-response mode walks (SelectResponse), in
	// feed order: a turn concludes after its rows are drawn, so conclusion
	// order IS root-feed order. Subagent terminals never reach the conclusion
	// site (drawTerminal returns early when turn is nil), so only the main
	// turn's answers land here.
	finalAnswers []*frontendv1.FeedId
	// finalAnswerSeen dedupes finalAnswers by FeedId value: a turn's terminal
	// replays across planes (history then live, the file plane after the
	// stream plane), and the same answer row must be appended once, not once
	// per replay.
	finalAnswerSeen map[string]bool
	// endedTurns is every turn this resolver has seen END — its terminal drawn
	// (or suppressed, for a confirmed /clear), its query died, or its prompt
	// ported from a parent workspace where it had already ended. It is the one
	// input to a prompt row's `working` flag (stampPromptWorking): a prompt
	// works exactly while its turn is absent from this set. Never unlearned —
	// turn ids are unique, and no turn ever resumes after its terminal.
	endedTurns map[ids.TurnID]bool
	// answerFault is the ONE standing `final_answer_unresolved` fault, nil when
	// none stands. It is raised at a terminal whose answer did not land, or by
	// an open response fold's stall window elapsing, and retracted when the next
	// turn starts (or, for the stall, by the frame that finally arrived).
	answerFault *answerFaultState
	// stalls are the armed stall windows, keyed by the response unit.
	stalls map[string]*stallState
	// stallSeq numbers the armed windows so a timer that fired and is waiting
	// on the resolver's mutex can tell it is no longer the armed one.
	stallSeq uint64

	// answerMarkdown copies each final-response row's settled markdown, keyed
	// by its FeedId value, so a reply-to-a-past-response submission can PREPEND
	// the referenced response verbatim without re-walking the fold. It holds
	// only the selectable finals, so a lookup that misses is a feedid the
	// daemon does not deem selectable — the submit path's refusal, never a
	// silent empty prefix.
	answerMarkdown map[string]string

	// revisions files each revised response's prose by its response unit, and
	// revisionStates each unit's pending or failed revision (revision.go).
	// Every draw of the response consults both, so a revision stands whatever
	// order it and its response arrive in.
	revisions      map[string]string
	revisionStates map[string]*frontendv1.FeedResponseRevision

	// liveEndings files each turn that ended LIVE with what its end said, for
	// the desktop banner (liveending.go). The prompt queue's turn end takes
	// each entry once.
	liveEndings map[ids.TurnID]TurnEnding

	// THE RETRIED FAILURES (retriedfailure.go). withheldEndings keeps each
	// errored row whose failure agent-repl promised to retry, off the feed;
	// abandonedRetries names each turn whose promised retry was abandoned, so
	// its failure draws whichever of the terminal and the abandonment comes
	// second.
	withheldEndings  map[ids.TurnID]withheldEnding
	abandonedRetries map[ids.TurnID]bool

	// THE FRESH-INPUT ACCOUNTS (usage.go). unitAccount files each
	// usage-carrying unit in its agent's account — the main agent's turn or a
	// subagent's lifetime — and unitFresh is that unit's fresh input, replaced
	// on every restating frame.
	unitAccount map[string]string
	unitFresh   map[string]uint64
	// accountTally is each account's fresh input so far; accountStated reports
	// that the account stated any usage at all (absence draws no stamp).
	accountTally  map[string]uint64
	accountStated map[string]bool
	// accountLanded is each account's tally when its latest response bubble
	// LANDED: the base the account's next bubble counts its delta from.
	accountLanded map[string]uint64
	// accountSinceMs is the instant each account's current span began, epoch
	// ms: the later of its latest bubble's settle and the latest prompt its
	// agent was given. accountOpenedMs is the instant its first prompt arrived
	// (usage.go). An account with no known instant has no entry.
	accountSinceMs  map[string]int64
	accountOpenedMs map[string]int64
	// accountInstants is every instant each account's span start moved to,
	// in arrival order, so a bubble drawn after a later instant arrived (a
	// replay after a live prompt) can take the instant before its own settle
	// (landStamp).
	accountInstants map[string][]int64
	// agentModel is the model each agent's latest API response named — what a
	// subagent's card draws after its label (subagentmodel.go).
	agentModel latestmodel.Ledger

	// contextReadings files, per usage-carrying unit of the MAIN agent, how
	// full the context was when that API response was made, at the place the
	// unit's entry sits (context.go). A rollback choice reads the newest one
	// before its prompt.
	contextReadings map[string]contextReading
}

// subFeedHead is the bubble row a sub-feed lives inside.
type subFeedHead struct {
	// row is the head row's identity.
	row *frontendv1.FeedId
	// parentFeed is the key of the feed that head row sits on.
	parentFeed string
	// label is the crumb's drawn text.
	label string
}

// THE FEED'S ORDERING KEY IS THE PLANE A ROW WAS DRAWN IN, then the order it
// was drawn within that plane. It is not bare arrival order, and the reason is
// a FORK: a forked workspace's feed carries three things — the parent's
// conversation the fork ported, the store's replay of the ported transcript,
// and the rows the fork draws as it runs — and the first two arrive by routes
// that race the third. Ordered by arrival alone, one run put the parent's
// answer above the fork's first question and the next run put it below.
//
// Within a plane the order is still first appearance, and an upsert still
// never moves a row: a plane is decided when a row is FIRST drawn.
type rowPlane uint8

const (
	// planeInherited is the conversation a fork inherited, read from its
	// parent's book on a page (lineage.go). Older than anything the fork
	// produced, by construction.
	planeInherited rowPlane = iota
	// planeHistory is the store's own replayed history.
	planeHistory
	// planeLive is everything drawn as it happens.
	planeLive
)

// replayed reports whether rows drawn in this plane are a replay of settled
// history — a page, or a fork's inherited past — rather than the conversation
// as it happens.
func (p rowPlane) replayed() bool {
	return p == planeHistory || p == planeInherited
}

// inheritedPast reports whether rows drawn in this plane are the conversation
// a fork inherited from its parent, and so precede everything the fork
// produced.
func (p rowPlane) inheritedPast() bool {
	return p == planeInherited
}

// String names a plane for a log record. A row's plane is recorded beside its
// order key, which is the whole story of where it landed (order.go).
func (p rowPlane) String() string {
	switch p {
	case planeInherited:
		return "inherited"
	case planeHistory:
		return "history"
	case planeLive:
		return "live"
	}
	return "unknown"
}

// rowRank is one row's place in its feed's order, fixed at its first draw.
type rowRank struct {
	// plane is the plane the row was first drawn in.
	plane rowPlane
	// key is the row's order key (order.go): what the feed sorts by, and what
	// every publication of the row carries as FeedRow.order.
	key string
}

// before reports whether this rank sorts ahead of other.
func (r rowRank) before(other rowRank) bool {
	return r.key < other.key
}

// feedState is one feed: its rows in first-appearance order, the publication
// log a tail replays from, and the subscribers following it.
type feedState struct {
	// key is the encoded feed address.
	key string
	// order is the row ids in ORDER-KEY order (order.go); an upsert never
	// moves a row.
	order []string
	// rank is each row's ordering key, kept so an insertion knows where the
	// row belongs among the rows already drawn.
	rank map[string]rowRank
	// rows is the current whole of each row.
	rows map[string]*frontendv1.FeedRow
	// nonDurable marks the rows that exist in resolver memory only and never
	// appear in a page.
	nonDurable map[string]bool
	// superseded marks the THINKING rows a later response row in this feed has
	// superseded (superseded.go): the record `upsert` stamps
	// FeedResponse.superseded from on every draw.
	superseded map[string]bool
	// interim marks the prose rows a later row of their turn has proved
	// interim (interim.go): the record `upsert` stamps FeedResponse.interim
	// from on every draw.
	interim map[string]bool
	// sentAtMs is the instant each prompt row's prompt was sent, epoch ms:
	// the place of the first conversation entry that drew it, the record
	// `upsert` stamps the row's hover stamp from (hover.go).
	sentAtMs map[string]int64
	// sentDrawn marks the prompt rows whose sentAtMs is the instant they were
	// first drawn outside any entry, a stand-in the entry's place replaces.
	sentDrawn map[string]bool
	// entryRows is, per entry base, how many rows that entry has first drawn
	// in this feed: the next row's sub-index (order.go).
	entryRows map[string]uint32
	// followers is, per entry base, how many rows have been minted to follow
	// it (order.go).
	followers map[string]uint32
	// ownMoments are the bases this daemon keyed rows only it draws at their
	// keys at (order.go, ownMoment): the only bases such a row follows.
	ownMoments map[string]bool
	// seq is the publication counter: every upsert publication takes the next
	// value, and a watch token pins to one.
	seq uint64
	// log is the retained publication log, oldest first.
	log []*loggedPublication
	// retention caps the log.
	retention int
	// subs are the tails following this feed.
	subs map[*tailSub]struct{}
	// quietHeld are the publications the quiet gate held back from subs, the
	// latest per row only (holdQuiet); quietSlot is each held row's index in
	// it. Both are empty while the gate is open.
	quietHeld []*Publication
	quietSlot map[string]int
	// pending are the publications a history replay is holding back from subs
	// until its page is wholly placed (resolver.holdPushes). Empty outside a
	// replay.
	pending []Publication
	// book is the feed's loaded history when it is an agent's book (book.go):
	// the pages a reader's request loaded, and what the next one reads.
	book bookState
	// served is the feed's newest row that showed the vendor serving, which
	// answers every card of another turn before it (vendorrecovery.go).
	served servedEvidence
	// servedByModel is the feed's newest row the model produced, which
	// answers every card before it, of its own turn too (vendorrecovery.go).
	servedByModel servedEvidence
}

// walk is one request's page position: the order key of the OLDEST row the
// reader holds, which the reader names and the walk moves down as it serves.
// It lives for one request; the daemon keeps none between requests.
type walk struct {
	// oldest is the order key of the oldest row held so far; nil when the
	// walk has been served nothing, which stands it at the feed's start —
	// unless top is set.
	oldest *string
	// top reports a walk that holds nothing and stands above every row: an
	// opening, and a LoadFeedThrough from a reader holding no row, begin here
	// so their first page is the newest (pages.go, stepPage).
	top bool
}

// watchToken is one minted tail address: which feed, and the publication the
// tail begins AFTER.
type watchToken struct {
	ws       ids.WorkspaceID
	feedKey  string
	afterSeq uint64
}

// newResolver validates the dependencies and builds the resolver.
func newResolver(deps Deps) (*resolver, error) {
	if deps.Log == nil {
		return nil, errors.New("feed: Deps.Log is required")
	}
	if deps.Instance == "" {
		return nil, errors.New("feed: Deps.Instance is required")
	}
	if deps.WorkspaceDir == nil {
		return nil, errors.New("feed: Deps.WorkspaceDir is required")
	}
	if deps.Encode == nil {
		deps.Encode = feedid.Encode
	}
	if deps.Decode == nil {
		deps.Decode = feedid.Decode
	}
	if deps.EncodeFeed == nil {
		deps.EncodeFeed = feedid.EncodeFeed
	}
	if deps.StripSentinels == nil {
		deps.StripSentinels = func(s string) string { return s }
	}
	if deps.Now == nil {
		deps.Now = time.Now
	}
	if deps.AfterFunc == nil {
		deps.AfterFunc = func(d time.Duration, f func()) Timer { return time.AfterFunc(d, f) }
	}
	if deps.AnswerStall <= 0 {
		deps.AnswerStall = DefaultAnswerStall
	}
	if deps.TailRetention <= 0 {
		deps.TailRetention = DefaultTailRetention
	}
	if deps.Go == nil {
		deps.Go = inflight.Go
	}
	r := &resolver{
		deps:              deps,
		workspaces:        map[ids.WorkspaceID]*wsState{},
		tokens:            map[string]*watchToken{},
		loggers:           map[ids.WorkspaceID]dlog.Logger{},
		held:              map[ids.WorkspaceID]*heldState{},
		hostAsks:          map[ids.WorkspaceID]*agentreplv1.HostAsk{},
		deliveries:        map[string]*peerDelivery{},
		pullTargets:       map[ids.WorkspaceID]pullrefs.Target{},
		pullUnowned:       map[ids.WorkspaceID]string{},
		pullKnown:         map[ids.WorkspaceID]*pullrefs.Known{},
		responseLinksSeen: map[ids.WorkspaceID]map[string]bool{},
	}
	r.mu.report = &holdReport{log: deps.Log.Global(), now: deps.Now}
	r.mu.owner = r
	deps.Quiet.Follow(QuietViewName, r.followQuiet)
	// ONE MUTEX FOR EVERY WORKSPACE'S FEED, so its stall is the run log's
	// record. It lives as long as the process and is never unwatched.
	if deps.Stalls != nil {
		deps.Stalls.Watch(&r.mu.Mutex, stallLock, "", deps.Log.Global())
	}
	return r, nil
}

// stallLock is how the stall watchdog names the resolver's mutex.
const stallLock = "feed.resolver"

// logger answers a workspace's durable logger, as prime resolved it
// (prime.go resolveLogger). A logger resolved for good is cached; one a
// cancelled registry read left on the global surface is not, so the next
// prime resolves it again.
func (r *resolver) logger(ws ids.WorkspaceID) dlog.Logger {
	// A CACHED LOGGER IS NO EVENT: it was the feed's most frequent record
	// (some 50 per workspace switch, 2026-10-15).
	if l, ok := r.loggers[ws]; ok {
		return l
	}
	entry := r.primedFor(ws)
	entry.mu.Lock()
	l, keep := entry.log, entry.logCached
	entry.mu.Unlock()
	if keep {
		r.loggers[ws] = l
	}
	return l
}

// state resolves a workspace's state, creating it on first sight.
func (r *resolver) state(ws ids.WorkspaceID) *wsState {
	s, ok := r.workspaces[ws]
	if ok {
		r.logger(ws).Debug("daemon.feed.row_decision", "selected a feed row condition: ok", dlog.Context{"function": "feed", "condition": "ok"})
		return s
	}
	// THE RESTORES INSTALL WHAT PRIME READ (prime.go): nothing is read here,
	// under the mutex.
	entry := r.primedFor(ws)
	s = newWSState(ws, r.deps.Now())
	r.workspaces[ws] = s
	r.restoreDurable(s, entry)
	r.restoreRolledBack(s, entry)
	r.restoreSignedIn(s, entry)
	r.restoreReconnected(s, entry)
	r.restoreOpenTurns(s, entry)
	return s
}

// newWSState is the ONE place a workspace's feed state is born, so a workspace
// seen for the first time and a workspace RESET to empty (see reset.go) start
// from the same zero. A field added to wsState is initialised here and is
// therefore dropped by a reset without that reset having to name it — which is
// what makes "the feed is as empty as one never opened" hold as the state grows.
//
// BORN is when the state begins watching the workspace: answeredAt starts
// there, so output drawn before it is never taken as absent.
func newWSState(ws ids.WorkspaceID, born time.Time) *wsState {
	return &wsState{
		id:                   ws,
		answeredAt:           born,
		feeds:                map[string]*feedState{},
		feedAddrs:            map[string]feedid.Feed{},
		subFeeds:             map[string]*subFeedHead{},
		agentFeeds:           map[string]string{},
		units:                map[string]*unitState{},
		responses:            map[string]*proseState{},
		chessBoards:          map[string]chessBoardRow{},
		thinking:             map[string]*proseState{},
		plans:                map[string]*planState{},
		planUnits:            map[string]*planState{},
		shells:               map[string]*shellState{},
		liveShells:           map[string]struct{}{},
		liveMonitors:         map[string]struct{}{},
		liveAgents:           map[string]struct{}{},
		everLive:             map[string]struct{}{},
		detachedUnits:        map[string]string{},
		unitsBeforeView:      map[string]detachmentSource{},
		runningAtAttach:      map[ids.TurnID]bool{},
		openedLive:           map[ids.TurnID]bool{},
		heldDetachments:      map[string]heldDetachment{},
		announcedAgents:      map[string]*conversationv1.AgentId{},
		subagents:            map[string]*subagentState{},
		peerMessages:         map[string]*conversationv1.PeerMessage{},
		vendorTasks:          map[string]*vendorTask{},
		standing:             map[string]*conversationv1.AgentPermissionStanding{},
		permissionRows:       map[string]*permissionState{},
		questionAsks:         map[string]*questionState{},
		gatedCalls:           map[string]string{},
		turnEvidence:         map[string][]turnEvidenceLine{},
		turnRefusals:         map[string]bool{},
		turnProduced:         map[ids.TurnID]bool{},
		clearTurns:           map[ids.TurnID]bool{},
		clearConfirmed:       map[ids.TurnID]bool{},
		clearedTurnByPointer: map[string]ids.TurnID{},
		directiveTurns:       map[ids.TurnID]bool{},
		knownTurns:           map[ids.TurnID]bool{},
		predatesPage:         map[ids.TurnID]bool{},
		unknownTurnsReported: map[ids.TurnID]bool{},
		directiveUnits:       map[string]bool{},
		answerRows:           map[string]*frontendv1.FeedId{},
		pendingAnswers:       map[string]string{},
		finalAnswerSeen:      map[string]bool{},
		rolledBack:           map[ids.TurnID]bool{},
		rollingBack:          map[ids.TurnID]bool{},
		signedIn:             map[ids.TurnID]bool{},
		signInTurns:          map[ids.TurnID]bool{},
		reconnected:          map[ids.TurnID]bool{},
		networkFaults:        map[string]bool{},
		promptSaid:           map[ids.TurnID]*conversationv1.UserSaid{},
		turnAddresses:        map[ids.TurnID]*sessionwatcher.OutputAddress{},
		turnSenders:          map[ids.TurnID]ids.WorkspaceID{},
		outlivedReported:     map[ids.TurnID]bool{},
		endedTurns:           map[ids.TurnID]bool{},
		answerMarkdown:       map[string]string{},
		revisions:            map[string]string{},
		revisionStates:       map[string]*frontendv1.FeedResponseRevision{},
		liveEndings:          map[ids.TurnID]TurnEnding{},
		withheldEndings:      map[ids.TurnID]withheldEnding{},
		abandonedRetries:     map[ids.TurnID]bool{},
		stalls:               map[string]*stallState{},
		replayTail:           map[string]string{},

		unitAccount:   map[string]string{},
		unitFresh:     map[string]uint64{},
		accountTally:  map[string]uint64{},
		accountStated: map[string]bool{},
		accountLanded: map[string]uint64{},
		agentModel:    latestmodel.Ledger{},

		accountSinceMs:  map[string]int64{},
		accountOpenedMs: map[string]int64{},
		accountInstants: map[string][]int64{},

		contextReadings: map[string]contextReading{},

		plane: planeLive,
	}
}

// feed resolves one feed's state within a workspace, creating it on first
// sight and remembering its address for breadcrumbs.
func (r *resolver) feed(s *wsState, addr feedid.Feed) *feedState {
	key := r.feedKey(s.id, addr)
	f, ok := s.feeds[key]
	if ok {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: ok", dlog.Context{"function": "feed", "condition": "ok"})
		return f
	}
	f = &feedState{
		key:        key,
		rows:       map[string]*frontendv1.FeedRow{},
		rank:       map[string]rowRank{},
		nonDurable: map[string]bool{},
		superseded: map[string]bool{},
		interim:    map[string]bool{},
		sentAtMs:   map[string]int64{},
		sentDrawn:  map[string]bool{},
		entryRows:  map[string]uint32{},
		followers:  map[string]uint32{},
		ownMoments: map[string]bool{},
		retention:  r.deps.TailRetention,
		subs:       map[*tailSub]struct{}{},
	}
	s.feeds[key] = f
	s.feedAddrs[key] = addr
	return f
}

// insert files a row's id at the place its rank names.
//
// THE SCAN IS BACKWARD because the ordinary case is a live row after every row
// already drawn, which the first comparison settles. Only a plane that arrives
// late — a history page replayed into a feed that already carries live rows —
// walks any distance, and it walks it once per row.
func (f *feedState) insert(id string, rank rowRank) {
	f.rank[id] = rank
	at := len(f.order)
	for at > 0 && rank.before(f.rank[f.order[at-1]]) {
		at--
	}
	f.order = append(f.order, "")
	copy(f.order[at+1:], f.order[at:])
	f.order[at] = id
}

// drop takes a row's id out of the feed's order and forgets its rank, leaving
// its content in place: the first half of re-filing a settling row, which
// insert completes at its new rank.
func (f *feedState) drop(id string) {
	if at := f.indexOf(id); at >= 0 {
		f.order = append(f.order[:at], f.order[at+1:]...)
	}
	delete(f.rank, id)
}

// firstRank is the rank a row takes at its first draw: the rank of the row it
// replaces when the placement says so, a freshly minted key otherwise.
func (r *resolver) firstRank(s *wsState, f *feedState, id string, at placement) (rowRank, string) {
	if at.inherit != nil {
		// THE ROW TAKES THE PLACE OF THE ONE IT REPLACES, so a page walk
		// draws it where that row stood rather than below everything drawn
		// since.
		return *at.inherit, "inherited"
	}
	if at.pin == pinDraw {
		return rowRank{plane: s.plane, key: r.mintPin(f)}, "pinned"
	}
	if !at.moment.IsZero() {
		return rowRank{plane: planeLive, key: mintAtMoment(f, at.moment)}, "moment"
	}
	key, how := r.mintOrder(s, f, id, at.persists)
	return rowRank{plane: s.plane, key: key}, how
}

// recordRepublication records that an already-placed row was published again
// to the tails following its feed, and why. A late or reordered row on screen
// is explained by these records, so every re-push a reader can see is at INFO
// — except the one that is the conversation happening: a live entry growing
// its own row (a streamed response, a tool's result), which is DEBUG because
// it is every frame of every turn.
//
// A REPUBLICATION WITH NO TAIL OPEN IS STILL A PUBLICATION: it takes the next
// sequence and the retained log replays it to every tail pinned before it. It
// is recorded at DEBUG with that sequence and the fields that changed, because
// a reader's tail later opened against an older pin is handed it, and without
// this record a row re-delivered across the page/tail seam had no evidence of
// what re-rendered it (TestWatchFeedTailsExactlyAfterTheOpenedPageWithNoGapOrOverlap,
// 2026-10-12: a tail pinned after 3 replayed a resp-1 published at 4 that no
// record named).
func (r *resolver) recordRepublication(s *wsState, f *feedState, id string, rank rowRank, before, after *frontendv1.FeedRow) {
	seq := f.seq + 1
	if len(f.subs) == 0 {
		r.logger(s.id).Debug("daemon.feed.row_republished",
			"a row already placed changed with no tail open; the retained log replays it to tails pinned before it",
			dlog.Context{"feed": f.key, "row": id, "key": rank.key, "seq": seq, "plane": s.plane.String(),
				"live_entry": s.inEntry, "changed": changedFields(before, after)})
		return
	}
	reason := "daemon_restated"
	switch {
	case s.plane.replayed():
		reason = "history_replay"
	case s.inEntry:
		r.logger(s.id).Debug("daemon.feed.row_republished",
			"a live entry updated a row already placed; it was published to the feed's open tails",
			dlog.Context{"feed": f.key, "row": id, "key": rank.key, "seq": seq, "reason": "live_entry", "tails": len(f.subs)})
		return
	}
	r.logger(s.id).Info("daemon.feed.row_republished",
		"a row already placed was published again to the feed's open tails",
		dlog.Context{"feed": f.key, "row": id, "key": rank.key, "seq": seq, "reason": reason, "plane": s.plane.String(),
			"tails": len(f.subs), "changed": changedFields(before, after)})
}

// feedKey renders a feed address as the string this resolver keys by.
func (r *resolver) feedKey(ws ids.WorkspaceID, addr feedid.Feed) string {
	id := r.deps.EncodeFeed(ws, addr)
	if id.GetValue() != "" {
		r.logger(ws).Debug("daemon.feed.row_decision", "selected a feed row condition: id.GetValue() != \"\"", dlog.Context{"function": "feed", "condition": "id.GetValue() != \"\""})
		return id.GetValue()
	}
	// A feedid implementation that has not landed yet encodes to the empty
	// value for every address. Keying every feed alike would silently merge
	// the universe, so the resolver derives a key of its own from the address
	// rather than trusting an empty encoding.
	switch {
	case addr.Merge != nil:
		return "merge:" + string(*addr.Merge)
	case addr.Agent != nil:
		return "agent:" + addr.Agent.GetValue()
	case addr.Shell != nil:
		return "shell:" + string(*addr.Shell)
	default:
		return "root"
	}
}

// placement is where one frame's row lands: which feed, and which row it nests
// under for presentation.
type placement struct {
	feed   feedid.Feed
	parent *frontendv1.FeedRowParent
	// inherit, when set, is the ordering key a row TAKES OVER at its first
	// draw instead of minting a new one: a detached shell's head replacing the
	// running card it was, at that card's own position in the feed.
	inherit *rowRank
	// pin says what this publication does to the row's PINNED condition
	// (feedorder.ClassPin). The zero value keeps whatever the row already is,
	// so a restatement — a fold, a supersede re-push — never moves a row; only
	// a producer naming pinDraw or pinSettle does.
	pin pinIntent
	// moment, when set, is the moment a row is keyed at at its first draw,
	// in place of following the row before it (UpsertDurableAt).
	moment time.Time
	// persists marks a row every daemon draws at the key it is minted here: a
	// durable row, whose key a new daemon restores and reserves (durable.go),
	// and a turn's ending drawn from its recorded close, which a replay draws
	// again as the same follower of its turn's rows (turnclosed.go). Only such
	// a row, drawn live outside an entry, follows a base another daemon may
	// number; every other is keyed at a moment of its own (order.go).
	persists bool
}

// pinIntent is what one publication does to a row's pinned condition.
type pinIntent int

const (
	// pinKeep restates the row as it stands: pinned stays pinned, placed
	// stays placed. A row first drawn this way is placed.
	pinKeep pinIntent = iota
	// pinDraw draws the row pinned: a pin key at its first draw, and pinned
	// on every publication after. A row already placed is refused (settleRank).
	pinDraw
	// pinSettle settles a pinned row where it stands (settleRank); a row that
	// is not pinned is restated, and one first drawn this way is placed.
	pinSettle
)

// place answers where an agent's rows go, and whether they can go anywhere,
// for the row's own turn (rowTurn): see placeTurn.
func (r *resolver) place(s *wsState, agent *conversationv1.AgentId) (placement, bool) {
	return r.placeTurn(s, agent, s.rowTurn())
}

// placeTurn answers where an agent's rows of TURN go. A row of an ADDRESSED
// turn goes on the turn's addressed feed under the addressed row, whichever
// agent drew it (turnaddress.go); any other row of the main agent goes on the
// root, and any other agent's on its own sub-feed.
//
// THERE IS NO FALLBACK. An agent that is neither the named main agent nor one
// whose spawn minted a sub-feed is UNPLACEABLE: the caller draws nothing, and
// the failure is logged at ERROR and raised on the topbar. It used to land on
// the root feed with a WARN — and that is how a subagent's background shell
// came to be drawn under the main agent's last answer.
func (r *resolver) placeTurn(s *wsState, agent *conversationv1.AgentId, turn *ids.TurnID) (placement, bool) {
	if at, addressed := r.addressedPlacement(s, turn); addressed {
		return at, true
	}
	id := agent.GetValue()
	feed, err := s.agentFeed(id)
	if err == nil && feed.Agent != nil {
		if _, minted := s.agentFeeds[id]; !minted {
			err = errAgentFeedUnminted
		}
	}
	if err != nil {
		r.reportUnplaceableAgent(s, id, err)
		return placement{}, false
	}
	return placement{feed: feed}, true
}

// errAgentFeedUnminted is why an agent that is not the main one has no feed:
// no spawn this resolver drew ever created it.
var errAgentFeedUnminted = errors.New("feed: no drawn spawn created this agent, so it has no sub-feed")

// reportUnplaceableAgent records, loudly and once per frame, that an agent's
// row could not be placed and was not drawn.
func (r *resolver) reportUnplaceableAgent(s *wsState, agent string, cause error) {
	r.logger(s.id).Error("daemon.feed.unplaceable_agent",
		"a frame arrived for an agent that has no feed; nothing was drawn for it",
		dlog.Context{"agent": agent, "main_agent": s.mainAgent, "cause": cause.Error()})
}

// outputPlacement is where a row of TURN the SESSION ITSELF draws belongs — a
// person's prompt, a clear's divider, a turn's terminal the daemon composes —
// rather than any agent's work: the turn's addressed placement, or the root
// feed, which is the session's own, when the turn is not addressed.
func (r *resolver) outputPlacement(s *wsState, turn *ids.TurnID) placement {
	if at, addressed := r.addressedPlacement(s, turn); addressed {
		return at
	}
	r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: the turn is not addressed", dlog.Context{"function": "feed", "condition": "the turn is not addressed"})
	return placement{feed: feedid.Feed{Root: true}}
}

// upsert replaces one row whole and publishes it on its feed's tail. It is the
// ONE write path: every family function ends here, so identity, ordering and
// publication can never disagree between families. A row is drawn on the ONE
// feed its placement names; nothing copies it onto another.
func (r *resolver) upsert(s *wsState, at placement, row *frontendv1.FeedRow, durable bool) {
	f := r.feed(s, at.feed)
	if r.rolledBackRow(s, f, row) || r.withheldRollingBack(s, f, at, row, durable) || r.signedInRow(s, f, row) ||
		r.reconnectedRow(s, f, row) || r.noticeFoldedIntoEnding(s, f, at, row) || r.noticeFoldedIntoWithheld(s, f, at, row) {
		return
	}
	id := row.GetId().GetValue()
	if id == "" {
		r.logger(s.id).Error("daemon.feed.row_without_identity",
			"a composed row carried no FeedId and cannot be upserted",
			dlog.Context{"feed": f.key})
		return
	}
	if at.parent != nil && row.Parent == nil {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: at.parent != nil && row.Parent == nil", dlog.Context{"function": "feed", "condition": "at.parent != nil && row.Parent == nil"})
		row.Parent = at.parent
	}
	// A ROW IS PUBLISHED AS A SNAPSHOT. A family composes its row from
	// accumulated state it keeps mutating, so the value handed here can be the
	// very object a later frame edits: retaining it would let a published row
	// change under a reader, and would make it compare equal to its own
	// successor.
	snapshot, ok := proto.Clone(row).(*frontendv1.FeedRow)
	if !ok {
		r.logger(s.id).Error("daemon.feed.row_not_clonable",
			"a composed row could not be snapshotted for publication",
			dlog.Context{"feed": f.key, "row": id})
		return
	}
	// A PROMPT ROW'S `working` IS STATED HERE, on the one path every producer's
	// row takes — the resolver's own draws and the prompt queue's mirror alike —
	// so no producer can publish a prompt that disagrees with the turn's
	// lifecycle.
	stampPromptWorking(s, snapshot)
	// A USER PROMPT'S `commands` IS STATED HERE TOO, from the catalog in hand,
	// on the same one path (commands.go).
	stampPromptCommands(snapshot, r.catalogOf(s))
	// A THINKING ROW'S `superseded` IS STATED HERE TOO, from the feed's own
	// record, so every draw of the fold restates it (superseded.go).
	stampSuperseded(f, id, snapshot)
	// A PROSE ROW'S `interim` IS STATED HERE TOO (interim.go).
	stampInterim(f, id, snapshot)
	// A RESPONSE'S `answers` IS STATED HERE TOO, from the feed's own order
	// (answers.go).
	stampAnswers(f, id, snapshot)
	// A ROW'S `selectable` IS STATED HERE, on every publication, so a response
	// gains it on the publication that settles it and no producer can publish
	// a row whose selectability disagrees with the one rule (selection.go).
	stampSelectable(at.feed, snapshot)
	// A ROW'S `hover` IS STATED HERE TOO, by the one rule over its kind, so
	// every hoverable kind's stamp follows every redraw of it (hover.go).
	stampHover(s, f, id, r.deps.Now().UnixMilli(), snapshot)
	// A FAULT ENDING TAKES ITS TURN'S VENDOR NOTICES, whose rows are retired
	// after this row's own publication (notice.go).
	for _, notice := range r.foldNoticesIntoEnding(s, f, id, snapshot) {
		defer r.retire(s, at.feed, notice)
	}
	existing, seen := f.rows[id]
	// THE ROW'S ORDER KEY IS FIXED AT ITS FIRST DRAW and stated on every
	// publication of it (order.go), so it is settled before the snapshot is
	// compared with what was published last.
	// A restatement is judged against the key the row had before this
	// publication; a first draw has none, so it is judged against its own.
	rank, how := f.rank[id], "restated"
	placed := rank.key
	if !seen {
		rank, how = r.firstRank(s, f, id, at)
		placed = rank.key
	} else {
		rank, how = r.settleRank(s, f, id, rank, at)
	}
	r.stampOrder(s, f, id, snapshot, placed, rank.key)
	if s.plane != planeLive && s.replayDrew(rank.key, seen) {
		s.replayTail[f.key] = rank.key
	}
	// THE REVISION IS STATED LAST, over every stamp above, so it is the row's
	// whole content and an unchanged row compares equal below (rowrevision.go).
	if err := stampRevision(snapshot); err != nil {
		r.logger(s.id).Error("daemon.feed.row_revision_failed",
			"a composed row could not be digested for its revision, so it is not published",
			dlog.WithCause(dlog.Context{"feed": f.key, "row": id}, err))
		return
	}
	quiet := r.noteBook(s, f, id, rank.key, !seen)
	if seen && proto.Equal(existing, snapshot) {
		// AN IDENTICAL ROW IS NOT A PUBLICATION. A repeated frame — a stream
		// re-opening with the start it already announced, a re-delivered
		// upsert — states nothing new, and pushing it again is churn every
		// reader would have to filter for itself.
		r.logger(s.id).Debug("daemon.feed.row_unchanged",
			"an upsert restated the row it already published",
			dlog.Context{"feed": f.key, "row": id})
		return
	}
	// A PROMPT'S ENTRIES OR A RESPONSE'S LABELS CHANGED: every response of the
	// feed restates its answers once this row is published (answers.go).
	if answersChanged(existing, snapshot) {
		defer r.restateAnswers(s, at.feed, "a prompt's entries or a response's labels were drawn or changed")
	}
	// A ROW A READER'S LOAD DREW BELOW EVERYTHING LOADED BEFORE is QUIET: it
	// is that reader's page, the page delivers it, and it is stored where it
	// belongs without being published, so no tail inserts it ahead of the
	// page (book.go).
	if seen && !quiet {
		r.recordRepublication(s, f, id, rank, existing, snapshot)
	}
	if !seen {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: !seen", dlog.Context{"function": "feed", "condition": "!seen"})
		f.insert(id, rank)
		r.noteAnswered(s, f, rank, snapshot)
		// THE ORDERING TRACE. A row's order key is fixed HERE, at first draw,
		// and the feed sorts by it forever after — so this one line per row is
		// the whole account of why any row landed where it did relative to
		// every other: `how` says whether the key came from the row's entry's
		// conversation place, from following the row before it, or from the
		// row it replaced. At INFO so it survives at normal verbosity; the row
		// id encodes the feed, kind and key, and the turn ties it to its turn.
		r.logger(s.id).Info("daemon.feed.row_placed",
			"a row was placed in the feed order at first draw",
			dlog.Context{
				"feed":  f.key,
				"row":   id,
				"plane": rank.plane.String(),
				"key":   rank.key,
				"how":   how,
				"index": f.indexOf(id),
				// The sequence its publication takes, which is the next one.
				"seq":   f.seq + 1,
				"turn":  row.GetTurn().GetValue(),
				"quiet": quiet,
			})
		// A RESPONSE ROW'S PLACEMENT SUPERSEDES THE THINKING ROW BEFORE IT. The
		// earlier row is re-pushed AFTER this row's own publication, so a reader
		// sees the new response land and then the thinking above it collapse,
		// and the two publications take sequences in that order.
		if isResponseRow(snapshot) {
			if earlier := r.supersedeOnPlace(s, f, id, snapshot); earlier != "" {
				defer r.republishSuperseded(s, at.feed, earlier)
			}
		}
		// ANY LATER ROW OF THE TURN PROVES THE RESPONSE BEFORE IT INTERIM, re-pushed
		// after this row's own publication (interim.go).
		if earlier := r.interimOnPlace(s, f, id, snapshot); earlier != "" {
			defer r.republishInterim(s, at.feed, earlier)
		}
	}
	f.rows[id] = snapshot
	// A VENDOR SERVING AGAIN ANSWERS THE OUTAGE CARDS BEFORE IT, settled after
	// this row's own publication (vendorrecovery.go).
	defer r.settleVendorRecovery(s, at.feed, id)
	s.noteProduced(snapshot)
	if !durable {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: !durable", dlog.Context{"function": "feed", "condition": "!durable"})
		f.nonDurable[id] = true
	}
	if quiet {
		return
	}
	r.emitRow(s, f, snapshot)
}

// noteBook tells a feed's book of one row drawn in it, and reports whether the
// row is QUIET (pageLoad.noteDrawn). A row an entry draws NEW outside a
// reader's load means the agent's newest store page has moved since it was
// loaded (bookState.liveSince).
func (r *resolver) noteBook(s *wsState, f *feedState, id, key string, fresh bool) bool {
	if s.load != nil && s.load.feedKey == f.key {
		return s.load.noteDrawn(id, key, fresh)
	}
	if fresh && s.inEntry && f.book.newestLoaded && !f.book.liveSince {
		f.book.liveSince = true
		r.logger(s.id).Debug("daemon.feed.newest_page_moved",
			"an entry drew a new row after the feed's newest page was loaded; the next open reads the newest page again",
			dlog.Context{"feed": f.key, "row": id})
	}
	return false
}

// publish hands one publication — an upsert's snapshot, a removal, or a held
// section's change — to the feed's tails. It is the ONE door every publication
// leaves by.
//
// A HISTORY REPLAY HOLDS ITS PUBLICATIONS until its page is wholly placed
// (holdPushes). A page is drawn oldest first and the delivery bound is read off
// the order, so a page published row by row served every row above its newest
// cut BEFORE the cut that withholds it had been drawn: the reader drew each
// one, then took the cut and truncated them all. Held, the page is published
// once the order holds its newest cut, and every row that cut withholds is
// kept off the wire by the same rule a page walk reads.
func (r *resolver) publish(s *wsState, f *feedState, pub Publication) {
	if s.holdingPushes {
		f.pending = append(f.pending, pub)
		return
	}
	r.push(s, f, pub)
}

// push enqueues one publication on every tail following the feed, unless it
// is an upsert the delivery rules keep off the wire (withheldFromPush). A
// removal always goes: it retracts, and a reader that never held the row
// drops nothing. A held section's change always goes: its rows are settled at
// the bottom of the live conversation, which no delivery bound withholds.
func (r *resolver) push(s *wsState, f *feedState, pub Publication) {
	if r.withheldPublication(s, f, pub) {
		return
	}
	r.enqueue(f, pub)
}

// enqueue hands one publication to every tail following the feed, or, while
// the quiet gate stands, holds it for the tails instead (holdQuiet). It is
// the one place a publication reaches a tail live.
func (r *resolver) enqueue(f *feedState, pub Publication) {
	if r.deps.Quiet.Quiet() {
		holdQuiet(f, pub)
		r.deps.Quiet.Skipped(QuietViewName)
		return
	}
	for sub := range f.subs {
		sub.Enqueue(pub)
	}
}

// QuietViewName names the feed tails in the quiet gate's records and
// counters.
const QuietViewName = "feed"

// holdQuiet keeps one publication for the tails while the quiet gate stands.
// A ROW IS HELD ONCE, AT ITS LATEST: an upsert or removal of a row already
// held replaces it and moves to the end, so the release hands each row its
// current state once, after every held-section change it followed. A held
// section's change is kept in order, every one, because each carries the
// rows that moved with it.
func holdQuiet(f *feedState, pub Publication) {
	if f.quietSlot == nil {
		f.quietSlot = map[string]int{}
	}
	held := pub
	if row := pub.Row; row != nil {
		id := row.GetId().GetValue()
		if slot, ok := f.quietSlot[id]; ok {
			f.quietHeld[slot] = nil
		}
		f.quietSlot[id] = len(f.quietHeld)
	}
	f.quietHeld = append(f.quietHeld, &held)
}

// followQuiet is the quiet gate's follower: leaving the quiet state hands
// every tail each feed's held publications, judged against the feed as it now
// stands exactly as a history replay's release is (holdPushes), so a row the
// feed no longer delivers never reaches a tail. Entering needs nothing.
func (r *resolver) followQuiet(quiet bool) {
	if quiet {
		return
	}
	r.mu.Lock()
	defer r.mu.Unlock()
	for ws, s := range r.workspaces {
		released := 0
		for _, f := range s.feeds {
			held := f.quietHeld
			f.quietHeld, f.quietSlot = nil, nil
			for _, pub := range held {
				if pub == nil {
					continue
				}
				if row := pub.Row; row != nil {
					if _, stands := f.rows[row.GetId().GetValue()]; row.GetRemoved() == nil && !stands {
						continue
					}
				}
				if r.withheldPublication(s, f, *pub) {
					continue
				}
				for sub := range f.subs {
					sub.Enqueue(*pub)
				}
				released++
			}
		}
		if released > 0 {
			r.logger(ws).Debug("daemon.feed.quiet_resync", "the lid opened; the feed's tails were handed each held row at its current state",
				dlog.Context{"released": released})
		}
	}
}

// withheldPublication reports whether a publication is kept off the live
// push: a row upsert the delivery rules withhold (withheldFromPush), and
// nothing else.
func (r *resolver) withheldPublication(s *wsState, f *feedState, pub Publication) bool {
	row := pub.Row
	return row != nil && row.GetRemoved() == nil && r.withheldFromPush(s, f, row.GetId().GetValue())
}

// holdPushes starts holding this workspace's publications for a history
// replay, and answers the release the replay defers. The release publishes
// every held row in the order it was drawn, judged against the order AS IT
// NOW STANDS: a row the page's own later cut withholds never reaches a tail,
// and a row the page retired again is not re-published (its removal, held
// behind it, is).
func (r *resolver) holdPushes(s *wsState) func() {
	s.holdingPushes = true
	return func() {
		s.holdingPushes = false
		for _, f := range s.feeds {
			pending := f.pending
			f.pending = nil
			for _, pub := range pending {
				if row := pub.Row; row != nil {
					if _, stands := f.rows[row.GetId().GetValue()]; row.GetRemoved() == nil && !stands {
						continue
					}
				}
				r.push(s, f, pub)
			}
		}
	}
}

// withheldFromPush reports whether an upsert of ID must be kept off the live
// push. It stays stored (order, rank, log) so a page still serves it where
// it belongs; it only never reaches a tail.
//
// THE DELIVERY BOUND GOVERNS THE PUSH, NOT JUST THE PAGE. A separation that cut
// context withholds every row that sorts ABOVE it: a page walk clamps to it
// (see pages.go), and the live push must too. Without this a row first drawn
// AFTER the divider yet sorting above it — a file-plane history row the
// sidecar forwards late — would be pushed to every tail, and a reader would
// draw a row the cut ended back above the divider.
//
// A FORK'S INHERITED PAST IS NEVER PUSHED (lineage.go): it sorts above every
// row the fork has of its own, and an inherited cut pushed live would truncate
// the fork's own conversation off the reader's screen. Pages serve it where it
// belongs.
func (r *resolver) withheldFromPush(s *wsState, f *feedState, id string) bool {
	if rank, ok := f.rank[id]; ok && rank.plane == planeInherited {
		r.logger(s.id).Debug("daemon.feed.push_withheld_inherited",
			"a row of a fork's inherited past was stored but kept off the live push; pages serve it",
			dlog.Context{"feed": f.key, "row": id})
		return true
	}
	return r.pushWithheldByBound(s, f, id)
}

// pushWithheldByBound reports whether ID is hidden by the feed's newest
// context-cutting separation (a clear or a compaction) and must therefore be
// kept off the live push. The separation itself, and every row the cut does
// not hide, always pushes. A row above a compaction still reaches a reader, but
// only through the walk (see `deliverable`): the push carries what follows
// where the feed opens. It shares the ONE rule pages.go's deliverable uses
// (boundHides), so the live push and the page can never disagree about which
// side of a cut a row is on — the same rule that keeps a reconnect's replayed
// post-cut conversation on the wire rather than blanking it.
func (r *resolver) pushWithheldByBound(s *wsState, f *feedState, id string) bool {
	bi := cutIndex(f, f.order)
	if bi < 0 {
		return false
	}
	if !boundHides(f.rank[id], f.rank[f.order[bi]]) {
		return false
	}
	r.logger(s.id).Info("daemon.feed.push_withheld",
		"a row hidden by the newest context-cut divider was stored but kept off the live push",
		dlog.Context{"feed": f.key, "row": id, "bound": f.order[bi]})
	return true
}

// retire removes a row from a feed and publishes that removal on the feed's
// tail. A retired row stops appearing in pages, AND — the DUAL of upsert — a
// removal row is pushed to every connected tail so an already-open feed drops
// the row live rather than showing it stale until the next reload (the
// foreground Bash that detaches, whose running tool card is retired in favor
// of the shell bubble). The tail's already-delivered upserts of the row are
// history; the removal is a new publication that supersedes them.
func (r *resolver) retire(s *wsState, addr feedid.Feed, id string) bool {
	return r.retireAs(s, addr, id, &frontendv1.FeedRowRemoved{})
}

// retireRolledBack is retire for a row whose turn is being rolled back: its
// removal says so (frontend.v1.FeedRowRemoved.rolled_back), and the client
// lands the reader at the feed's tail.
func (r *resolver) retireRolledBack(s *wsState, addr feedid.Feed, id string) bool {
	return r.retireAs(s, addr, id, &frontendv1.FeedRowRemoved{RolledBack: &frontendv1.FeedRowRolledBack{}})
}

// retireAs is THE ONE RETIREMENT behind retire and retireRolledBack: REMOVED
// is the removal the tail is told.
func (r *resolver) retireAs(s *wsState, addr feedid.Feed, id string, removed *frontendv1.FeedRowRemoved) bool {
	f := r.feed(s, addr)
	if _, ok := f.rows[id]; !ok {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: _, ok := f.rows[id]; !ok", dlog.Context{"function": "feed", "condition": "_, ok := f.rows[id]; !ok"})
		return false
	}
	// A RETIRED PROMPT WITH ENTRIES, OR A RETIRED RESPONSE WITH A TREE, changes
	// what the feed's answers are read from: they are restated once the
	// removal is published (answers.go).
	if answersRead(f.rows[id]) {
		defer r.restateAnswers(s, addr, "a prompt with entries or a response with a tree was removed")
	}
	wasResponse := isResponseRow(f.rows[id])
	retiredTurn := f.rows[id].GetTurn().GetValue()
	retiredCounted := countsAfter(f.rows[id], retiredTurn)
	key := f.rank[id].key
	delete(f.rows, id)
	delete(f.nonDurable, id)
	delete(f.rank, id)
	delete(f.superseded, id)
	delete(f.interim, id)
	delete(f.sentAtMs, id)
	delete(f.sentDrawn, id)
	at := -1
	for i, existing := range f.order {
		if existing == id {
			r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: existing == id", dlog.Context{"function": "feed", "condition": "existing == id"})
			f.order = append(f.order[:i], f.order[i+1:]...)
			at = i
			break
		}
	}
	// A RETIRED RESPONSE MAY HAVE BEEN THE ONLY ONE AFTER A THINKING ROW, which
	// is then the feed's latest response again; it is re-pushed after the
	// removal's own publication (superseded.go).
	if wasResponse && at >= 0 {
		if earlier := r.unsupersedeOnRetire(s, f, id, at); earlier != "" {
			defer r.republishSuperseded(s, addr, earlier)
		}
	}
	// A RETIRED ROW MAY HAVE BEEN THE ONLY ONE OF ITS TURN AFTER A RESPONSE,
	// which may then be the answer again (interim.go).
	if retiredCounted && at >= 0 {
		if earlier := r.interimOnRetire(s, f, id, retiredTurn, at); earlier != "" {
			defer r.republishInterim(s, addr, earlier)
		}
	}
	// PUBLISH THE REMOVAL, exactly as upsert publishes a change: mint a
	// sequence, append it to the retained log so a tail that connects later
	// replays it, and enqueue it to every connected tail so an open feed
	// updates NOW. The removal row carries ONLY its id — the arm's presence is
	// the instruction, and the client drops the row that id keys. It carries
	// the removed row's order key, as every row does.
	removal := removalRow(id, key, removed)
	r.logger(s.id).Info("daemon.feed.row_retired",
		"a row was retired and its removal published on the feed tail",
		dlog.Context{"feed": f.key, "row": id, "key": key, "seq": f.seq + 1, "rolled_back": removed.GetRolledBack() != nil})
	r.emitRow(s, f, removal)
	return true
}

// removalRow is the publication REMOVED that retracts row ID, whose order key
// was KEY.
func removalRow(id, key string, removed *frontendv1.FeedRowRemoved) *frontendv1.FeedRow {
	return &frontendv1.FeedRow{
		Id:    &frontendv1.FeedId{Value: id},
		Order: &frontendv1.FeedRowOrder{Key: key},
		Row:   &frontendv1.FeedRow_Removed{Removed: removed},
	}
}

// rowID composes a row's identity from the address of what it DRAWS.
func (r *resolver) rowID(ws ids.WorkspaceID, addr feedid.Feed, key feedid.RowKey) *frontendv1.FeedId {
	id := r.deps.Encode(feedid.Ref{WS: ws, Feed: addr, Row: key})
	if id.GetValue() != "" {
		r.logger(ws).Debug("daemon.feed.row_decision", "selected a feed row condition: id.GetValue() != \"\"", dlog.Context{"function": "feed", "condition": "id.GetValue() != \"\""})
		return id
	}
	// The same fallback the feed key takes, and for the same reason: an
	// unlanded encoder must not collapse every row onto one identity.
	return &frontendv1.FeedId{Value: fmt.Sprintf("%s|%s|%s|%s|%s",
		ws, r.feedKey(ws, addr), key.Kind, key.ID, key.Sub)}
}

// SetOutputAddress installs the address a lease holder wants the turns it
// starts drawn at; nil withdraws it. It moves no row and redirects no turn
// already recorded: only a turn the prompt queue records while it stands takes
// it (turnaddress.go).
func (r *resolver) SetOutputAddress(ws ids.WorkspaceID, addr *sessionwatcher.OutputAddress) {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.state(ws)
	s.address = addr
	target := "root"
	if addr != nil {
		r.logger(ws).Debug("daemon.feed.row_decision", "selected a feed row condition: addr != nil", dlog.Context{"function": "feed", "condition": "addr != nil"})
		target = r.feedKey(ws, addr.Feed)
	}
	r.logger(ws).Debug("daemon.feed.output_address",
		"the feed's output address changed", dlog.Context{"feed": target, "cleared": addr == nil})
}

// OutputAddress answers a copy of the address standing for one workspace's
// session output, nil when none stands.
func (r *resolver) OutputAddress(ws ids.WorkspaceID) *sessionwatcher.OutputAddress {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	s, ok := r.workspaces[ws]
	if !ok || s.address == nil {
		return nil
	}
	copied := *s.address
	return &copied
}

// UpsertAtTurnAddress upserts a daemon-synthesized row of TURN AT THE TURN'S
// ADDRESS: the row's identity is composed from the feed the turn draws on and
// it is parented exactly as the resolver's own draw of the same row key will
// be, so the two are ONE row rather than a copy the turn's draw can never
// replace.
func (r *resolver) UpsertAtTurnAddress(ws ids.WorkspaceID, turn ids.TurnID, key feedid.RowKey, row *frontendv1.FeedRow) {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.state(ws)
	at := r.outputPlacement(s, &turn)
	row.Id = r.rowID(ws, at.feed, key)
	r.logger(ws).Debug("daemon.feed.synthesized_at_turn_address",
		"a daemon-synthesized row was upserted at its turn's address",
		dlog.Context{"feed": r.feedKey(ws, at.feed), "row": row.GetId().GetValue(), "turn": string(turn)})
	r.upsert(s, at, row, true)
}

// UpsertSynthesized upserts a daemon-synthesized row on the named feed.
func (r *resolver) UpsertSynthesized(ws ids.WorkspaceID, feed feedid.Feed, row *frontendv1.FeedRow) {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.state(ws)
	r.logger(ws).Debug("daemon.feed.synthesized",
		"a daemon-synthesized row was upserted",
		dlog.Context{"feed": r.feedKey(ws, feed), "row": row.GetId().GetValue()})
	r.upsert(s, placement{feed: feed}, row, true)
}

// UpsertDurable upserts a daemon-synthesized row and records it for a new
// daemon. The record is written UNDER THE FEED'S LOCK, in publication order, so
// two publications of one row can never be recorded out of the order they
// were published in.
func (r *resolver) UpsertDurable(ws ids.WorkspaceID, feed feedid.Feed, row *frontendv1.FeedRow) {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.state(ws)
	r.logger(ws).Debug("daemon.feed.durable",
		"a durable daemon-synthesized row was upserted",
		dlog.Context{"feed": r.feedKey(ws, feed), "row": row.GetId().GetValue()})
	r.upsertDurable(s, placement{feed: feed, pin: pinSettle}, row)
}

// UpsertDurableAt is UpsertDurable for a row keyed at AT at its first draw
// (api.go).
func (r *resolver) UpsertDurableAt(ws ids.WorkspaceID, feed feedid.Feed, row *frontendv1.FeedRow, at time.Time) {
	r.prime(ws)
	if at.IsZero() {
		panic("feed: UpsertDurableAt requires the moment its row is keyed at")
	}
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.state(ws)
	r.logger(ws).Debug("daemon.feed.durable",
		"a durable daemon-synthesized row was upserted at a moment of its own",
		dlog.Context{"feed": r.feedKey(ws, feed), "row": row.GetId().GetValue(), "at_ms": at.UnixMilli()})
	r.upsertDurable(s, placement{feed: feed, moment: at}, row)
}

// UpsertDurablePinned is UpsertDurable for a row PINNED to its feed's bottom
// (frontend.v1 FeedRowOrder.pinned): it is drawn below every placed row, and
// stays there on every publication through this method. Its next publication
// through UpsertDurable settles it where it stands, once and for good.
func (r *resolver) UpsertDurablePinned(ws ids.WorkspaceID, feed feedid.Feed, row *frontendv1.FeedRow) {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.state(ws)
	r.logger(ws).Debug("daemon.feed.durable",
		"a durable daemon-synthesized row was upserted pinned",
		dlog.Context{"feed": r.feedKey(ws, feed), "row": row.GetId().GetValue()})
	r.upsertDurable(s, placement{feed: feed, pin: pinDraw}, row)
}

// upsertDurable is the one durable write: the row is published, then recorded
// at the key it was published with — and when this publication settled a
// pinned row, recorded as moving from its pin key (wsm.DurableFeedRow
// .SettledFrom). Called with r.mu held.
//
// A ROW THIS DAEMON NEVER DREW IS DRAWN WHERE THE STORE RECORDS IT, and the
// store's rank is read off the lock (storework.go): the row is drawn once
// the lock is released, after the read, by the same caller before it
// returns. Every caller draws it last in its hold.
func (r *resolver) upsertDurable(s *wsState, at placement, row *frontendv1.FeedRow) {
	f, id := r.feed(s, at.feed), row.GetId().GetValue()
	if _, seen := f.rank[id]; seen || r.deps.DurableRows == nil || at.inherit != nil {
		r.drawDurable(s, at, row)
		return
	}
	ws := s.id
	r.afterUnlock(func(hold storeHold) {
		var read rankRead
		read.plane, read.key, read.found, read.err = r.deps.DurableRows.DurableFeedRowRank(context.Background(), ws, id)
		hold.settle(func() {
			s := r.state(ws)
			placed := at
			if _, seen := r.feed(s, at.feed).rank[id]; !seen {
				placed = r.recordedRank(s, r.feed(s, at.feed), id, at, read)
			}
			r.drawDurable(s, placed, row)
		})
	})
}

// drawDurable publishes durable ROW at AT and records it. Called with r.mu
// held.
func (r *resolver) drawDurable(s *wsState, at placement, row *frontendv1.FeedRow) {
	// A MERGE HEAD'S FOLD IS SETTLED HERE, AND ONLY IN mergefold.go.
	r.settleMergeFold(s, at.feed, row)
	f, id := r.feed(s, at.feed), row.GetId().GetValue()
	prior, seen := f.rank[id]
	at.persists = true
	r.upsert(s, at, row, true)
	settledFrom := ""
	if seen && feedorder.IsPin(prior.key) && f.rank[id].key != prior.key {
		settledFrom = prior.key
	}
	r.recordDurable(s, at.feed, id, settledFrom)
}

// UpsertCommandPanel mints a NON-DURABLE root-feed row carrying a recognized
// command's panel.
func (r *resolver) UpsertCommandPanel(ws ids.WorkspaceID, panel *frontendv1.FeedCommandPanel) *frontendv1.FeedId {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.state(ws)
	root := feedid.Feed{Root: true}
	id := r.synthID(s, root)
	row := &frontendv1.FeedRow{Id: id, Row: &frontendv1.FeedRow_CommandPanel{CommandPanel: panel}}
	r.logger(ws).Debug("daemon.feed.command_panel",
		"a recognized command's panel was mirrored into the root feed as a non-durable row",
		dlog.Context{"row": id.GetValue()})
	r.upsert(s, placement{feed: root}, row, false)
	return id
}

// UpsertCommandRefused mints a NON-DURABLE root-feed refusal card.
func (r *resolver) UpsertCommandRefused(ws ids.WorkspaceID, command, reason string, addSupport bool) *frontendv1.FeedId {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.state(ws)
	root := feedid.Feed{Root: true}
	id := r.synthID(s, root)
	refused := &frontendv1.FeedCommandRefused{
		Command: &frontendv1.FeedCommandRefusedCommand{Text: command},
		Reason:  &frontendv1.FeedCommandRefusedReason{Text: reason},
	}
	if addSupport {
		r.logger(ws).Debug("daemon.feed.row_decision", "selected a feed row condition: addSupport", dlog.Context{"function": "feed", "condition": "addSupport"})
		refused.AddSupport = &frontendv1.FeedCommandAddSupportOffer{}
	}
	row := &frontendv1.FeedRow{Id: id, Row: &frontendv1.FeedRow_CommandRefused{CommandRefused: refused}}
	r.logger(ws).Debug("daemon.feed.command_refused",
		"a recognized-but-unsupported command's refusal card was mirrored into the root feed",
		dlog.Context{"row": id.GetValue(), "command": command, "add_support": addSupport})
	r.upsert(s, placement{feed: root}, row, false)
	return id
}

// synthID mints the next synthesized identity for a workspace.
func (r *resolver) synthID(s *wsState, addr feedid.Feed) *frontendv1.FeedId {
	s.synthSeq++
	return r.rowID(s.id, addr, feedid.RowKey{
		Kind: feedid.KindSynth,
		ID:   fmt.Sprintf("%d", s.synthSeq),
	})
}

// RetireRow removes a synthesized row whose reason to exist ended.
func (r *resolver) RetireRow(ws ids.WorkspaceID, feed feedid.Feed, id *frontendv1.FeedId) {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.state(ws)
	removed := r.retire(s, feed, id.GetValue())
	r.logger(ws).Debug("daemon.feed.retire_row",
		"a row was retired from its feed",
		dlog.Context{"feed": r.feedKey(ws, feed), "row": id.GetValue(), "found": removed})
}

// StandingFor answers a permission row's held standing token.
func (r *resolver) StandingFor(ws ids.WorkspaceID, id *frontendv1.FeedId) (*conversationv1.AgentPermissionStanding, bool) {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.state(ws)
	standing, ok := s.standing[id.GetValue()]
	return standing, ok
}

// ServedPermission answers what the daemon served for one permission ask: the
// agent that is blocked on it, and the standing token the vendor offered
// (nil when none was). It reports false when this workspace drew no such ask.
//
// The ANSWER VERB is the caller: a client sends back only the ask's identity,
// and the agent it must be delivered to lives nowhere else.
func (r *resolver) ServedPermission(ws ids.WorkspaceID, ask string) (*conversationv1.AgentId, *conversationv1.AgentPermissionStanding, bool) {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.state(ws)
	state, ok := s.permissionRows[ask]
	if !ok {
		r.logger(ws).Debug("daemon.feed.row_decision", "selected a feed row condition: !ok", dlog.Context{"function": "feed", "condition": "!ok"})
		return nil, nil, false
	}
	return state.agent, s.standing[state.row.GetValue()], true
}

// ServedQuestion answers what the daemon served for one question ask: the
// agent that is blocked on it and the batch as served. It reports false when
// this workspace drew no such ask.
func (r *resolver) ServedQuestion(ws ids.WorkspaceID, ask string) (*conversationv1.AgentId, *conversationv1.AgentQuestionBatch, bool) {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.state(ws)
	state, ok := s.questionAsks[ask]
	if !ok {
		r.logger(ws).Debug("daemon.feed.row_decision", "selected a feed row condition: !ok", dlog.Context{"function": "feed", "condition": "!ok"})
		return nil, nil, false
	}
	return state.agent, state.batch, true
}

// MintSubFeedHead records a bubble row's sub-feed and its crumb label.
func (r *resolver) MintSubFeedHead(ws ids.WorkspaceID, head *frontendv1.FeedId, headFeed feedid.Feed, sub feedid.Feed, label string) {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	s := r.state(ws)
	r.mintSubFeed(s, head, headFeed, sub, label)
}

// mintSubFeed is MintSubFeedHead's body, called with the lock held.
//
// THE PARENT IS THE FEED THE HEAD IS DRAWN ON, STATED BY THE CALLER. It used to
// be searched for among the rows already placed, which a subagent bubble mints
// BEFORE its row is upserted — so a first compose found nothing and recorded
// the ROOT as the parent of a bubble drawn on another subagent's sub-feed. The
// crumb chain of a subagent of a subagent then stopped one level short, and a
// footer jump to it walked from the root into a crumb the root does not hold.
func (r *resolver) mintSubFeed(s *wsState, head *frontendv1.FeedId, headFeed feedid.Feed, sub feedid.Feed, label string) {
	key := r.feedKey(s.id, sub)
	parentKey := r.feedKey(s.id, headFeed)
	s.subFeeds[key] = &subFeedHead{row: head, parentFeed: parentKey, label: label}
	if sub.Agent != nil {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: sub.Agent != nil", dlog.Context{"function": "feed", "condition": "sub.Agent != nil"})
		s.agentFeeds[sub.Agent.GetValue()] = key
	}
	r.feed(s, sub)
	r.logger(s.id).Debug("daemon.feed.sub_feed",
		"a bubble row's sub-feed was recorded",
		dlog.Context{"feed": key, "head": head.GetValue(), "parent_feed": parentKey, "label": label})
}

// painter answers the injected painter, or a plain one when none was
// injected: an unpainted read is a drawable card, and refusing the whole row
// over a missing highlighter would lose the file the agent read.
func (r *resolver) painter() paint.Painter {
	return r.deps.Painter
}
