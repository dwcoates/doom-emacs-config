// Package server is the Connect surface: handlers, publisher wiring, the
// static asset origin, and the transport.
//
// One loopback listener serves Connect (HTTP/1.1 and h2c, binary and JSON) and
// the webapp assets on ONE origin. Handlers validate through the base
// functions and DELEGATE; they hold no policy. An rpc naming a workspace this
// daemon does not own is REFUSED rather than served. See ARCHITECTURE.md
// "server".
package server

import (
	"context"
	"fmt"
	"net/http"
	"strconv"
	"sync"
	"time"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	"agentrepl/proto/agentrepl/v1/agentreplv1connect"
	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	"agentrepl/proto/resourcemanager/v1/resourcemanagerv1connect"
	"agentrepl/proto/watcher/v1/watcherv1connect"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/briefprompt"
	"agent-repld/internal/chessboardrpc"
	"agent-repld/internal/creategate"
	"agent-repld/internal/deploy"
	"agent-repld/internal/desktopnotify"
	"agent-repld/internal/dlog"
	"agent-repld/internal/drain"
	"agent-repld/internal/features"
	"agent-repld/internal/feedid"
	"agent-repld/internal/ghrefs"
	"agent-repld/internal/health"
	"agent-repld/internal/ids"
	"agent-repld/internal/imageorigin"
	"agent-repld/internal/inflight"
	"agent-repld/internal/lifecycleconfig"
	"agent-repld/internal/loginrpc"
	"agent-repld/internal/merge"
	"agent-repld/internal/metricsquery"
	"agent-repld/internal/pageheld"
	"agent-repld/internal/prompthandler"
	"agent-repld/internal/promptqueue"
	"agent-repld/internal/publish"
	"agent-repld/internal/resolve/feed"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/resolve/topbar"
	"agent-repld/internal/restarttiming"
	"agent-repld/internal/retarget"
	"agent-repld/internal/rollout"
	"agent-repld/internal/workspace"
	"agent-repld/internal/wsm"
)

// Deps names every dependency the handler graph needs. It is a struct rather
// than a constructor argument list so a wave-2 agent adding a handler adds a
// field here and nowhere else.
type Deps struct {
	// DeployConfig reads a worktree's deploy config, for the test script a
	// test run runs. Required.
	DeployConfig lifecycleconfig.Files
	// Notices measures each prompt one workspace's agent sends another
	// (briefprompt.Meter, notice type agent_sent), beside the daemon's own
	// notices. REQUIRED.
	Notices briefprompt.Meter
	// TestBarrier serves the test barrier (AwaitIdle): set only for a daemon
	// a test harness started (AGENT_REPL_TEST_BARRIER=1), which every other
	// daemon refuses.
	TestBarrier bool
	// InFlight is the work count the barrier waits on; nil is
	// inflight.Default, the daemon's one tracker.
	InFlight *inflight.Tracker
	// Instance is this daemon process's identity, for serving ownership.
	Instance ids.InstanceID
	// Tests runs a workspace's test script for RunTests (scriptrunner).
	Tests TestRunner
	// DB is the durable state, for the ownership check and the registry
	// answers.
	DB wsm.DB

	// Prompts is SubmitPrompt's body.
	Prompts prompthandler.Handler
	// Queue backs UpdateHeldPrompt's three arms.
	Queue promptqueue.Queue
	// HeldRollback backs a turn stop's take-back of a held prompt nothing
	// has answered since it was queued (Interrupt).
	HeldRollback promptqueue.HeldRollback
	// Verbs backs every workspace, task, answer and link verb.
	Verbs workspace.Verbs
	// Watcher backs every pull-request, merge-queue, workflow-run and Slack
	// rpc, passed through to the Watcher service (watcherpass.Client).
	Watcher Watcher
	// WatcherHost is the host service the daemon serves the Watcher alone
	// (watcherpass.Host), mounted beside the agent API.
	WatcherHost watcherv1connect.WatcherHostHandler
	// Remotes reads a workspace's `origin`, so `#<number>` names a pull
	// request in its repository.
	Remotes ghrefs.RemoteReader
	// Retarget backs SetWorkspaceParent: the retarget and its notice to the
	// workspace's session, as one operation.
	Retarget retarget.Retargeter
	// Merge backs MergeWorkspace, UpdateMergeQueue and AnswerMergeQueueOffer.
	Merge merge.Orchestrator
	// Metrics reads the metrics store, which GetMergeQueueSummary's timings
	// come from. REQUIRED.
	Metrics metricsquery.Reader
	// SubagentMakers answers the workspace that spawned a subagent, whose
	// session a subagent fork reads it from
	// (agentrepl.v1.WorkspaceContextOriginSubagent).
	SubagentMakers SubagentMakers
	// Drain backs UpdateShutdownSchedule.
	Drain drain.Controller
	// Rollout backs AdoptHostWorkspace and AdoptWebWorkspace.
	Rollout rollout.Controller
	// Deploy backs the Deploy rpc: the daemon's own build-and-roll-out.
	Deploy Deployer
	// Health backs DaemonHealth and SessionHealth.
	Health health.Reporter
	// SessionFacts answers the LIVE half of the host view — the session
	// identity, the controller generation, whether the shim is attached and
	// the transcript's backfill. Only the party that spawns and supervises
	// shims can know them, and the server must not reach into it for them.
	SessionFacts SessionFacts
	// SlashCommands backs ListSlashCommands: every workspace's standing
	// slash-command catalog, as its session last stated it.
	SlashCommands SlashCommandCatalogs
	// SlackChannels backs ListSlackChannels: the user's work Slack channels,
	// as the daemon last read them.
	SlackChannels SlackChannels
	// Mentions backs the host stream's `mentions` arm: each workspace's record
	// of the names its own final responses mentioned (composermentions.go).
	Mentions ComposerMentions
	// Selections backs ReportComposerSelection and the host stream's
	// `composer_selections` arm: the record of every candidate the reader took
	// from a composer's completion (composerselections.go).
	Selections ComposerSelections
	// Login backs the four login verbs, which the daemon passes through to
	// the Login service (loginroute.Router); WatchLoginTerminal is a SERVER
	// stream and SendLoginInput is unary.
	Login LoginTerminal
	// AccountRootFor answers the Claude config dir a directory is routed to
	// (account.Resolver.ConfigDirFor): the login a repository belongs to,
	// which FindWorkspacesRequest.login narrows by.
	AccountRootFor func(dir string) string

	// Ownership answers a workspace's SERVING STANDING, which is what every
	// per-workspace rpc refuses on before it delegates.
	//
	// SEAM ADDITION (recorded in the report): workspace.Verbs consults its own
	// Ownership internally, but the rpcs that do NOT route through the verbs —
	// the feed pages, the merge and drain verbs, health, login and every
	// per-workspace stream — need the same truth, and the alternative was for
	// each of them to invent an ownership rule of its own.
	Ownership workspace.Ownership
	// SuccessorAddress answers the address a transferred workspace moved to,
	// which is `transferring_away{address}`'s only field. It answers the empty
	// string when no handover is in flight.
	//
	// SEAM ADDITION (recorded in the report): workspace.Ownership reports the
	// STANDING but carries no address, and the arm has nowhere else to get one.
	SuccessorAddress func() string
	// KnownAccountRoots answers the account roots the daemon knows
	// (account.Resolver.Roots), which FindWorkspaces checks a login named by
	// its root against.
	KnownAccountRoots func() []string
	// IncumbentAddress answers the address of the daemon that serves a
	// workspace this joining daemon has not adopted yet, which is
	// `not_yet_adopted{address}`'s only field: the client views and acts on
	// the workspace there until the adoption re-homes it. It answers the empty
	// string when no other daemon serves it, and the arm then names none.
	IncumbentAddress func() string
	// ServingElsewhere answers the private address of the OTHER live daemon
	// whose serving row holds the workspace, with ok true, or ok false when
	// no other daemon holds it: this one does, or its row stands released for
	// the adoption under way here (forwardTarget). Required.
	ServingElsewhere func(ctx context.Context, ws ids.WorkspaceID) (address string, ok bool, err error)
	// ColdGateOf answers the cold facts of WS's standing cold gate, false when
	// none stands (workspace.Fleet.StandingColdGate): a create whose new
	// session parked at its gate says so in its success. REQUIRED.
	ColdGateOf func(ws ids.WorkspaceID) (*conversationv1.SessionCold, bool)
	// SharedAddress answers the shared address the daemons advertise through
	// their socket holder, "" when they share none. Every address a refusal
	// tells a client is it when set (daemonaddr.ClientAddress): a client never learns a
	// daemon's private address, which closes with its daemon. Required.
	SharedAddress func() string
	// InstanceAddress answers the private address of daemon INSTANCE and
	// whether that daemon runs: where a call naming a daemon is forwarded
	// (forward.go instanceTarget). An instance that no longer runs answers
	// alive false and no error. Required.
	InstanceAddress func(instance ids.InstanceID) (address string, alive bool, err error)
	// Forward is the client a call for a workspace another daemon serves is
	// forwarded on (forward.go): h2c to that daemon's private address.
	// Required.
	Forward *http.Client
	// AwaitTurnEnd blocks until one submitted turn of a workspace ends and
	// reports how (workspace.Fleet.AwaitTurnEnd): SetWorkspaceModel awaits
	// its compaction with it before setting the model. REQUIRED.
	AwaitTurnEnd func(ctx context.Context, ws ids.WorkspaceID, turn ids.TurnID) (wsm.TurnClose, error)
	// Creates admits every create this surface is asked for, and refuses one
	// while the daemon stands down (creategate).
	Creates *creategate.Gate

	// Feed backs OpenFeed, WatchFeed and GetFeedPage.
	Feed feed.Resolver
	// Images resolves the image an OpenFeedImage names into what the feed's
	// overlay draws (feed_image.go).
	Images feed.ImageSources
	// Footer backs WatchFooter.
	Footer footer.Resolver
	// Topbar backs WatchTopbar.
	Topbar topbar.Resolver
	// Sidebar backs WatchWorkspaceRoster, the one editor-global stream.
	Sidebar sidebar.Resolver
	// Memory backs the rail's two memory popups (GetMemoryOverview,
	// GetWorkspaceMemory).
	Memory MemoryPopups
	// Chat backs the chat verbs and WatchChat (internal/chat).
	Chat Chat
	// Gathers backs GatherWorkspaces and GetGatherStatus (internal/gather).
	Gathers Gathers
	// Revisions revises a final response a highlighted prompt asks about
	// (internal/revision).
	Revisions Revisions
	// LoudFaults is the daemon's standing loud faults, the `faults_standing`
	// state every Emacs WatchDaemon stream subscribes to (a webview's never
	// does: its topbar and footer views carry the same faults).
	LoudFaults *publish.Topic[*agentreplv1.DaemonFaultsStanding]
	// Focus is Emacs's desktop focus: an Emacs WatchDaemon stream attaches it
	// for the stream's lifetime, and ReportEditorFocus moves it.
	Focus *desktopnotify.Focus
	// Emacs measures the Emacs whose WatchDaemon stream stands, for as long
	// as the stream does (runtimemetrics.Surface.AttachEmacs).
	Emacs EmacsMeasure
	// Banners is claimed by ReportEditorFocus's focus gain, and SelectWorkspace
	// lets every held banner go: a workspace the user chose outranks any
	// banner made before.
	Banners Banners
	// PersistentWifi backs UpdatePersistentWifiMode, and its topic is the
	// `persistent_wifi` state every Emacs WatchDaemon stream subscribes to (a
	// webview's never does: its topbar view carries the same standing).
	PersistentWifi PersistentWifi
	// Configuration is the Configuration Monitor: ReportUnconfiguredFeature
	// hands it another system's report, and the daemon's own sites (a
	// persistent wifi change that met no hotspot) report to it directly.
	Configuration ConfigurationMonitor
	// Features are the optional features that are on: a Slack verb is
	// refused while the Slack features are off (refuseSlackOff).
	Features features.Set
	// BackloggedKeepalives backs SendBackloggedKeepalives: one keep-alive to every
	// backlogged workspace's session (internal/cachelapse).
	BackloggedKeepalives BackloggedKeepalives
	// KeepLives backs KeepLiveWorkspace: the cache keeper's one keep-alive
	// subroutine, run on one workspace now (internal/cachelapse).
	KeepLives KeepLives
	// NewsDigest backs DismissNewsDigest and RefreshNewsDigest, and its topic
	// is the `news_digest` state every WEBVIEW WatchDaemon stream subscribes
	// to (an Emacs stream's never does: only a webview draws the overlay).
	NewsDigest NewsDigest
	// Resources backs PruneStorage and ReapWorktrees: the Resource Manager
	// service, which owns the storage sweep and the landed-worktree reaper.
	Resources Resources
	// ResourcesHost is the host verb the daemon serves the Resource Manager
	// alone (resourcesclient.Host), mounted beside the agent API.
	ResourcesHost resourcemanagerv1connect.ResourceManagerHostHandler
	// ClassifierPrompt backs UpdateClassifierPrompt: the routing brief's
	// rewrite and its commit (internal/classifierupdate).
	ClassifierPrompt ClassifierPrompt
	// EditorInstances judges each Emacs WatchDaemon's process identity, so a
	// full Emacs restart is told apart from a reconnect.
	EditorInstances EditorInstances
	// Opens serves OpenTabs and holds the page facts it waits on: which
	// attached page stream serves which workspace, and which has drawn
	// (internal/opentabs).
	Opens Opens
	// StallBeat watches the webhost's main-thread stalls for WebKit's
	// memory-pressure beat, raising sustained memory pressure as an error
	// (internal/stallbeat).
	StallBeat StallBeat
	// Pages raises a replaced page that goes on subscribing: an unloaded
	// page's script still running (internal/pagesupersede).
	Pages SupersededPages

	// WebappDist is the webapp's dist directory, served on the same origin.
	// Its entry point is re-stat'd per request and answered with
	// Cache-Control: no-store; nothing else gets that header.
	WebappDist string
	// ImageOrigin serves the images a drawn feed refers to, mounted on
	// imageorigin.Route beneath the same origin as the webapp and the Connect
	// routes -- which is what lets a bubble's `<img src="/feed-images/...">`
	// load without a second host. It is REQUIRED like every other dependency:
	// a daemon that cannot draw an attached image is not one to start.
	ImageOrigin http.Handler
	// Latencies records what ReportLatencies accepts: the daemon's metrics
	// surface, whose off value records nothing.
	Latencies LatencyRecorder
	// Pages holds which pages Emacs's web view holds, as ReportPageState
	// reports them, each forgotten when its workspace's last host stream
	// ends. REQUIRED.
	HeldPages *pageheld.Table
	// PopupRelay carries the sidebar's popups to the shown page and the
	// page's gestures back (internal/popuprelay). REQUIRED.
	PopupRelay PopupRelay
	// VendorSpend records what ReportVendorSpend accepts: the daemon's metrics
	// surface, whose off value records nothing. REQUIRED.
	VendorSpend VendorSpendRecorder
	// RPCs times every unary rpc the daemon answers, from its arrival to its
	// handler's return: the daemon's metrics surface, whose off value records
	// nothing. REQUIRED.
	RPCs RPCRecorder
	// Reconnects is told each host and webview stream that opens, so a
	// restart that expected it times its return. REQUIRED.
	Reconnects *restarttiming.Reconnects
	// HotReload is told each webview and web view host page that attaches,
	// with the webapp build it runs, and each workspace whose last webview
	// closed: the deploy's hot reload card is drawn from them
	// (hotreload.Tracker). REQUIRED.
	HotReload WebappReports
	// ChessBoards answers a feed chess board's square clicks
	// (chessboardrpc.Boards). REQUIRED, like every dependency.
	ChessBoards ChessSquares
	// ChessWidgetBundle serves the chess widget's script and stylesheet,
	// mounted on chessboardrpc.BundleRoute beneath the webapp's origin so the
	// webapp imports the widget same-origin (chessboardrpc.Boards). REQUIRED.
	ChessWidgetBundle http.Handler
	// LogSites answers the log sites that fired in a window
	// (logsites.Tallier.Window), for ListLogSites. REQUIRED, like every
	// dependency.
	LogSites LogSites
	// Log is the server's logger.
	Log dlog.Surfaces
}

// Server is the running Connect surface plus the host-push relay the workspace
// verbs use.
type Server interface {
	http.Handler
	// WorkspacePusher is the rollout's per-workspace relay: `transferred` on
	// the host stream and `transferred{address}` on the web stream.
	rollout.WorkspacePusher
	// ParticipantSource answers which of a workspace's two per-workspace
	// streams are held, which is what terminates the adoption rendezvous.
	rollout.ParticipantSource
	// Announcer publishes the daemon-scoped pushes onto every WatchDaemon
	// stream. It also satisfies rollout.Announcer, whose one method it shares.
	drain.Announcer
	// Clients are the connected clients' reported builds and the reload pushes
	// a deploy addresses to the stale ones (deploy.go).
	deploy.Clients

	// Relay is the host-push relay the workspace verbs use. It is a SEPARATE
	// value rather than an embedded interface because workspace.HostRelay's
	// OpenInEditor(ws, path, line) and the OpenInEditor RPC handler cannot both
	// be methods of one type; the relay wraps the same push topics.
	Relay() workspace.HostRelay

	// NotificationClicked pushes notification_clicked onto every Emacs daemon
	// stream. It is the desktop notifier's ClickSink.
	NotificationClicked(ws ids.WorkspaceID)

	// PublishHostWorkspace recomposes and publishes one workspace's host view.
	// It is exported because the SESSION EDGES that move the view — a shim
	// dying, a merge parking, a lease released — happen inside the fleet and
	// the merge orchestrator, not inside an rpc the server handles. Those
	// parties call it; the topic's proto.Equal dedupe means a caller never has
	// to decide whether its edge actually changed anything.
	PublishHostWorkspace(ctx context.Context, ws ids.WorkspaceID)

	// Daemon pushes a daemon-scoped fact onto every WatchDaemon stream — the
	// graceful rollout's stand-down announcement. It serves Emacs AND every
	// webview alike (R3).
	Daemon(push any)

	// SeedFeedTextScale publishes the persisted feed text zoom onto the feed
	// watch topic. Prime calls it at boot, after the surface is bound and
	// before anything is served, so a feed opened before the first nudge shows
	// the zoom the user last chose. It is the feed-zoom sibling of the drain
	// controller's Republish.
	SeedFeedTextScale(scale float64)
	// CreateProgress answers the reporter of a create's op (workspace
	// Deps.CreateProgressFor): a held create a previous daemon recorded is
	// answered on its op through it.
	CreateProgress(opID string) workspace.CreateProgress

	// Close ends every open stream.
	Close() error
}

// server is the running surface. It owns the per-workspace push topics, the
// daemon-level one, the feed watch-token memo, and the lifetime every open
// stream hangs off.
type server struct {
	// addressedPushes counts each push addressed to one WatchDaemon stream
	// until the stream sent it (publish.StreamPushes in the daemon).
	addressedPushes *inflight.Tracker
	deps            Deps
	log             dlog.Logger

	// frames counts every accepted standing stream's written frames, for the
	// test barrier (AwaitIdle).
	frames streamFrames

	mux http.Handler

	// life is cancelled by Close, which is what ends every open stream.
	life   context.Context
	cancel context.CancelFunc
	// closeOnce makes Close idempotent: the orderly exit ends the streams
	// through it while it still serves, and the teardown's deferred Close
	// then finds nothing left to do.
	closeOnce sync.Once

	// registry orders every registry read a request's RESOLUTION makes
	// against Close: a read holds it shared, Close takes it exclusively and
	// sets registryClosed before cancelling life. The daemon closes this
	// surface before it closes the state client, so a read either completes
	// before Close returns or is never made -- see readRegistry.
	registry       sync.RWMutex
	registryClosed bool

	mu sync.Mutex
	// hostNoticeTopics is one NOTICE topic per workspace's WatchHostWorkspace
	// stream, carrying `transferred`: a notice stands until retracted, so a
	// subscriber arriving after it is handed it.
	hostNoticeTopics map[ids.WorkspaceID]*publish.Topic[*agentreplv1.WatchHostWorkspaceResponse]
	// hostEvents carries the host stream's EVENTS (open_in_editor,
	// notification_clicked, reload_webapp). They are not on a Topic because a
	// Topic replays its latest value and drops an identical repeat: a second
	// click on the same link was dropped, and a late subscriber was handed the
	// last click again (2026-10-14).
	hostEvents map[ids.WorkspaceID]*publish.Events[*agentreplv1.WatchHostWorkspaceResponse]
	// hostStateTopics is one STATE topic per workspace, carrying the `host`
	// arm. It is separate from the event topic because a Topic replays exactly
	// its latest value: sharing one would hand a late subscriber whichever
	// event happened last instead of the state it subscribed for.
	hostStateTopics map[ids.WorkspaceID]*publish.Topic[*agentreplv1.HostWorkspace]
	// webEvents carries the web stream's EVENTS (prompt_echo), on Events for
	// the reason hostEvents is: a Topic would hand a late page an echo it did
	// not see happen.
	webEvents map[ids.WorkspaceID]*publish.Events[*agentreplv1.WatchWebWorkspaceResponse]
	// webTopics is one EVENT topic per workspace's WatchWebWorkspace stream.
	webTopics map[ids.WorkspaceID]*publish.Topic[*agentreplv1.WatchWebWorkspaceResponse]
	// webStateTopics is one STATE topic per workspace, carrying the
	// `session_identity` arm. It is separate from the event topic for the same
	// reason hostStateTopics is separate from hostNoticeTopics: a Topic replays
	// exactly its latest value, so a subscriber arriving after `transferred`
	// would be handed the identity instead of the transfer notice, and never
	// learn the workspace had moved.
	webStateTopics map[ids.WorkspaceID]*publish.Topic[*agentreplv1.WebWorkspaceSessionIdentity]
	// webReveals is each workspace's row reveals (webreveal.go), guarded by
	// webRevealsMu.
	webRevealsMu sync.Mutex
	webReveals   map[ids.WorkspaceID]*webReveal
	// daemonTopic is the one daemon-level push topic, for Emacs and every
	// webview alike. It carries STATE — the standing drain schedule and the
	// stand-down announcement — which publish.Topic replays to a late
	// subscriber so it draws the current banner the instant it attaches.
	daemonTopic publish.Topic[*agentreplv1.WatchDaemonResponse]
	// daemonEventTopic carries daemon-level EVENTS — workspace-mutation
	// progress — merged onto the same WatchDaemon wire. It is SEPARATE from
	// daemonTopic for the reason webTopics is separate from webStateTopics: a
	// Topic replays exactly its latest value, so an event sharing the state
	// topic would be replayed to a late subscriber IN PLACE OF the standing
	// drain banner, and a create's stale progress would masquerade as daemon
	// state. A late subscriber may still replay this topic's last event, which
	// carries an op_id it never issued and therefore ignores.
	daemonEventTopic publish.Topic[*agentreplv1.WatchDaemonResponse]
	// hostHeld and webHeld count the live holders of each workspace's two
	// streams, which is what ParticipantSource answers from.
	hostHeld map[ids.WorkspaceID]int
	webHeld  map[ids.WorkspaceID]int
	// editorHosts counts the live host streams each editor holds of each
	// workspace: the scope of what that editor reports of the workspace's
	// page (holdEditorHost, applyPageReport). Guarded by mu.
	editorHosts map[pageheld.Page]int
	// webSeen marks the workspaces whose page has connected a web stream
	// since the later of their host stream opening and Emacs's last
	// ReportPageUnloading. Only a page that was seen can be MISSING; one not
	// seen is awaited, and an awaited web hop is never drawn as a fault
	// (participantHops). Scoped to the host stream: the last host close
	// forgets it.
	webSeen map[ids.WorkspaceID]bool
	// hostSeen marks the workspaces whose host stream this daemon has held.
	// Only an editor that was seen can be MISSING; one not seen yet -- a
	// successor whose page arrived before Emacs re-attached -- is awaited,
	// and an awaited host hop is never drawn as a fault (participantHops).
	// Never forgotten: the last host close is the editor going away.
	hostSeen map[ids.WorkspaceID]bool
	// movedAway is every workspace whose transfer notice this daemon pushed
	// and has not retracted. Its stream edges from then on are the move, not
	// its connectivity: they are counted, never published (holdParticipant).
	// Guarded by mu.
	movedAway map[ids.WorkspaceID]bool
	// evals correlates the evaluations pushed to editors with their answers
	// (evaluate.go).
	evals *editorEvals
	// evalDeadline is how long EvaluateInEditor waits for its answer
	// (evaluationDeadline).
	evalDeadline time.Duration
	// daemonWatchers are the live WatchDaemon streams whose subscription
	// already exists. The stand-down announcement is flushed onto every one of
	// them BEFORE the orderly exit cancels serving, so a client learns the
	// daemon is standing down from the announcement rather than from the
	// socket going away underneath it.
	daemonWatchers map[*daemonWatcher]struct{}
	// daemonWatcherSeq names each WatchDaemon stream, so a deploy's elisp
	// reload is addressed to exactly the Emacs streams it judged stale.
	daemonWatcherSeq uint64
	// webBuilds is the webapp build every open web stream reported, per
	// workspace and per stream: what a deploy compares the fresh build to.
	webBuilds map[ids.WorkspaceID]map[string]string
	// webStreamSeq names each web stream's entry in webBuilds and
	// webhostPages.
	webStreamSeq uint64
	// webhostPages is what every web view host's page stream stated of
	// itself (WatchPageRequest.webhost), by the stream's sequence number,
	// while it stands.
	webhostPages map[uint64]*agentreplv1.WebhostPage
	// watchTokens memoizes which workspace and feed each minted watch token
	// addresses. WatchFeedRequest carries ONLY the token while the feed
	// resolver's Tail takes the workspace and feed explicitly, so the one mint
	// site — OpenFeed — records the pair here.
	watchTokens map[string]tokenTarget
	// pages are the attached browser pages, by the id each minted for itself.
	// A page holds ONE stream and multiplexes every standing subscription onto
	// it, because HTTP/1.1 caps a browser at about six connections per host and
	// a server-streaming call pins one for its whole life (page.go).
	pages map[string]*pageStream
	// pageSeq numbers the attachments this daemon issues
	// (PageAttachment.sequence): never reissued, so a call left over from a
	// page's earlier attachment is told apart from its current one's.
	pageSeq uint64
	// pagesHandedOff is set once the successor accepts on the shared address
	// (EndPageStreams): every page stream here is ended for it, and one that
	// attaches after is ended at once.
	pagesHandedOff bool
	// pagePresence counts what holds each page id connected to this daemon:
	// its own stream here (attachPage), and every relayed subscription
	// another daemon runs here for it (holdRelayedPage). The opens are told
	// of a page while its count is above zero. Guarded by mu.
	pagePresence map[string]int
	// hostIdentityAwaited records when a workspace's host view was FIRST
	// withheld because its session record carries no host identity yet. Right
	// after Emacs subscribes to WatchHostWorkspace, the shim may not have
	// described the session, so the identity is legitimately absent for a
	// moment: the first withholding per workspace is a STARTUP TRANSIENT logged
	// at DEBUG, and only a withholding that persists past
	// hostIdentityDescribeBound escalates to the ERROR that names a genuine
	// mint defect. A successful compose clears the entry.
	hostIdentityAwaited map[ids.WorkspaceID]time.Time
	// now is the clock, injected in tests so the transient-versus-defect
	// escalation can be exercised without waiting real seconds.
	now func() time.Time

	// selectionMu serializes every feed-selection change WITH its publication
	// (setSelection), so the topic's order is the order the changes were made
	// and no client can see an older selection overwrite a newer one. It is
	// taken before mu (selectionTopic takes mu), never the other way round.
	selectionMu sync.Mutex
	// selections is each workspace's feed selection (select_feed_row.go): a
	// selected response or prompt, ABSENT for none. The daemon is its only
	// holder: Emacs and the webapp move it (SelectFeedRow) and are pushed it,
	// and a sent prompt and a rollback read it here. Guarded by selectionMu.
	selections map[ids.WorkspaceID]*selectionState
	// highlights is each workspace's held response highlight
	// (response_text.go): while one is held, the next prompt revises the
	// highlighted final response.
	highlights responseHighlights
	// responseHighlightTopics is one FeedResponseHighlight push topic per
	// workspace (responseHighlightTopic).
	responseHighlightTopics map[ids.WorkspaceID]*publish.Topic[*frontendv1.FeedResponseHighlight]
	// questions is each workspace's held question about a final response
	// (response_question.go): while one stands, the next prompt is forked into
	// a child workspace that answers it.
	questions responseQuestions
	// responseQuestionTopics is one FeedResponseQuestion push topic per
	// workspace, carried on its root feed's watch.
	responseQuestionTopics map[ids.WorkspaceID]*publish.Topic[*frontendv1.FeedResponseQuestion]
	// fanOut bounds how many unrelated workspaces an agent prompts
	// (fanout.go).
	fanOut *fanOut
	// rollbackPlans are the rollbacks planned and not yet performed, by the
	// token PlanRollback minted (rollback.go). In memory: a daemon restart
	// forgets them, and a token it never minted is refused as a stale plan.
	// Guarded by mu.
	rollbackPlans map[string]rollbackPlan
	// selectionTopics is one FeedSelection push topic per workspace, subscribed
	// by the ROOT feed's WatchFeed so a selection change reaches every open
	// webview. A publish.Topic replays its latest value, so a webview that
	// attaches mid-selection is handed the current selection at once.
	// imageOverlayTopics is one FeedImageOverlay push topic per workspace,
	// subscribed by that workspace's root feed watch (feed_image.go).
	imageOverlayTopics map[ids.WorkspaceID]*publish.Topic[*frontendv1.FeedImageOverlay]
	selectionTopics    map[ids.WorkspaceID]*publish.Topic[*selectionState]

	// composerMu guards the composer's entries below (composer_entries.go):
	// the last report per workspace, and the labels it last restated as
	// answering nothing.
	composerMu         sync.Mutex
	composerReports    map[ids.WorkspaceID]composerReport
	composerUnanswered map[ids.WorkspaceID][]string
	// composerEntryTopics is one FeedComposerEntry push topic per workspace,
	// subscribed by that workspace's root feed watch.
	composerEntryTopics map[ids.WorkspaceID]*publish.Topic[*frontendv1.FeedComposerEntry]
	// composerChanges announces every workspace whose composer report or
	// selection moved, for followComposerEntries.
	composerChanges publish.Events[ids.WorkspaceID]

	// feedTextScaleMu guards the feed text zoom below. It is SEPARATE from mu so
	// an AdjustFeedTextScale that persists to the state store never blocks a
	// feed watch, a host push, or any other rpc that takes mu.
	feedTextScaleMu sync.Mutex
	// feedTextScale is the single daemon-global feed text zoom multiplier — one
	// value for every feed, not per-workspace, because "the feed text size" is
	// one setting. Seeded from the state store at boot (SeedFeedTextScale) and
	// moved by AdjustFeedTextScale and SetFeedTextScale, which persist each change. Guarded by
	// feedTextScaleMu.
	feedTextScale float64
	// feedTextScaleTopic is the one global FeedTextScale push topic. EVERY open
	// feed's watch subscribes to it — root and expanded sub-feeds alike, since
	// all of them draw feed text — so a zoom change reaches every open webview.
	// A publish.Topic replays its latest value, so a feed opened mid-session is
	// handed the current zoom the instant it attaches.
	feedTextScaleTopic publish.Topic[*frontendv1.FeedTextScale]
}

// hostIdentityDescribeBound is how long a session record may carry no host
// identity after WatchHostWorkspace subscribes before the missing identity
// stops being a startup transient and becomes a defect. It mirrors the boot
// adoption window within which the shim adopts a workspace and describes its
// session; past it, an unminted identity is the real defect the ERROR names.
const hostIdentityDescribeBound = 10 * time.Second

// tokenTarget is the workspace and feed one minted watch token addresses, and
// the workspace whose page opened it.
type tokenTarget struct {
	// WS is the workspace that owns the feed.
	WS ids.WorkspaceID
	// Feed is the feed within WS.
	Feed feedid.Feed
	// Viewer is the workspace whose page opened the feed: WS itself, or an
	// ancestor of WS whose page draws a child's feed in a child bubble.
	Viewer ids.WorkspaceID
}

// pageRoot reports whether the token tails the root feed OF THE PAGE THAT
// OPENED IT, the one feed the page's root-only pushes (its selection, image
// overlay, composer entry, response question and highlight) ride. A child's
// root feed drawn in its parent's bubble is a sub-feed of that page and
// carries none of them.
func (t tokenTarget) pageRoot() bool {
	return t.Feed.Root && t.WS == t.Viewer
}

// New builds the handler graph. The returned handler serves Connect over
// HTTP/1.1 and h2c on one origin, with the webapp assets beneath it.
func New(deps Deps) (Server, error) {
	missing := func(what string) error { return fmt.Errorf("server: %s is required", what) }
	switch {
	case deps.DB == nil:
		return nil, missing("a state client")
	case deps.Prompts == nil:
		return nil, missing("a prompt handler")
	case deps.Queue == nil:
		return nil, missing("a prompt queue")
	case deps.Verbs == nil:
		return nil, missing("the workspace verbs")
	case deps.Retarget == nil:
		return nil, missing("the retarget operation")
	case deps.Watcher == nil:
		return nil, missing("the Watcher's passthrough")
	case deps.WatcherHost == nil:
		return nil, missing("the Watcher's host service")
	case deps.Tests == nil:
		return nil, missing("a test runner")
	case deps.DeployConfig == nil:
		return nil, missing("a deploy config reader")
	case deps.Merge == nil:
		return nil, missing("a merge orchestrator")
	case deps.Metrics == nil:
		return nil, missing("a metrics store reader")
	case deps.SubagentMakers == nil:
		return nil, missing("a subagent maker finder")
	case deps.Drain == nil:
		return nil, missing("a drain controller")
	case deps.Rollout == nil:
		return nil, missing("a rollout controller")
	case deps.Deploy == nil:
		return nil, missing("a deployer")
	case deps.Health == nil:
		return nil, missing("a health reporter")
	case deps.Login == nil:
		return nil, missing("a login manager")
	case deps.AccountRootFor == nil:
		return nil, missing("an account router")
	case deps.Ownership == nil:
		return nil, missing("an ownership source")
	case deps.SuccessorAddress == nil:
		return nil, missing("a successor address source")
	case deps.KnownAccountRoots == nil:
		return nil, missing("a known account roots source")
	case deps.IncumbentAddress == nil:
		return nil, missing("an incumbent address source")
	case deps.SharedAddress == nil:
		return nil, missing("a shared address source")
	case deps.ServingElsewhere == nil:
		return nil, missing("the serving-row lookup")
	case deps.InstanceAddress == nil:
		return nil, missing("the daemon instance address lookup")
	case deps.ColdGateOf == nil:
		return nil, missing("the cold gate lookup")
	case deps.Forward == nil:
		return nil, missing("the forwarding client")
	case deps.Creates == nil:
		return nil, missing("the create gate")
	case deps.Feed == nil:
		return nil, missing("a feed resolver")
	case deps.Images == nil:
		return nil, missing("the feed's image sources")
	case deps.Footer == nil:
		return nil, missing("a footer resolver")
	case deps.Topbar == nil:
		return nil, missing("a topbar resolver")
	case deps.Sidebar == nil:
		return nil, missing("a sidebar resolver")
	case deps.Memory == nil:
		return nil, missing("the memory popups")
	case deps.Chat == nil:
		return nil, missing("a chat service")
	case deps.Gathers == nil:
		return nil, missing("the gather service")
	case deps.Revisions == nil:
		return nil, missing("the response reviser")
	case deps.LoudFaults == nil:
		return nil, missing("the standing loud faults")
	case deps.Focus == nil:
		return nil, missing("Emacs's focus")
	case deps.Emacs == nil:
		return nil, missing("the Emacs measure")
	case deps.Latencies == nil:
		return nil, missing("a latency recorder")
	case deps.HeldPages == nil:
		return nil, missing("the held-page table")
	case deps.PopupRelay == nil:
		return nil, missing("the sidebar popup relay")
	case deps.VendorSpend == nil:
		return nil, missing("a vendor spend recorder")
	case deps.RPCs == nil:
		return nil, missing("an rpc recorder")
	case deps.Reconnects == nil:
		return nil, missing("a reconnect tracker")
	case deps.HotReload == nil:
		return nil, missing("the hot reload tracker")
	case deps.Banners == nil:
		return nil, missing("the desktop banners")
	case deps.PersistentWifi == nil:
		return nil, missing("the persistent-wifi controller")
	case deps.BackloggedKeepalives == nil:
		return nil, missing("the backlogged workspaces' cache keeper")
	case deps.KeepLives == nil:
		return nil, missing("the cache keeper's keep-live")
	case deps.NewsDigest == nil:
		return nil, missing("the news digest")
	case deps.Resources == nil:
		return nil, missing("the Resource Manager")
	case deps.ResourcesHost == nil:
		return nil, missing("the Resource Manager's host verb")
	case deps.ClassifierPrompt == nil:
		return nil, missing("the classifier prompt updater")
	case deps.EditorInstances == nil:
		return nil, missing("the editor instance tracker")
	case deps.Opens == nil:
		return nil, missing("the editor's opens")
	case deps.StallBeat == nil:
		return nil, missing("the stall beat detector")
	case deps.Pages == nil:
		return nil, missing("the superseded-page tracker")
	case deps.WebappDist == "":
		return nil, missing("the webapp dist directory")
	case deps.ImageOrigin == nil:
		return nil, missing("an image origin")
	case deps.ChessBoards == nil:
		return nil, missing("the chess boards")
	case deps.ChessWidgetBundle == nil:
		return nil, missing("the chess widget bundle")
	case deps.LogSites == nil:
		return nil, missing("the log site tally")
	case deps.Log == nil:
		return nil, missing("log surfaces")
	case deps.SessionFacts == nil:
		// The host view's live half is REQUIRED, like every other Deps field:
		// without it no workspace with a session can be served a host view at
		// all, and a daemon that cannot do that is not one to start.
		return nil, missing("a session-facts source")
	case deps.SlashCommands == nil:
		return nil, missing("the slash-command catalogs")
	case deps.SlackChannels == nil:
		return nil, missing("the Slack channels")
	case deps.Mentions == nil:
		return nil, missing("the composer mentions")
	case deps.Selections == nil:
		return nil, missing("the composer selections")
	}

	life, cancel := context.WithCancel(context.Background())
	s := &server{
		addressedPushes:         publish.StreamPushes,
		deps:                    deps,
		log:                     deps.Log.Global(),
		life:                    life,
		cancel:                  cancel,
		hostNoticeTopics:        make(map[ids.WorkspaceID]*publish.Topic[*agentreplv1.WatchHostWorkspaceResponse]),
		hostEvents:              make(map[ids.WorkspaceID]*publish.Events[*agentreplv1.WatchHostWorkspaceResponse]),
		hostStateTopics:         make(map[ids.WorkspaceID]*publish.Topic[*agentreplv1.HostWorkspace]),
		webStateTopics:          make(map[ids.WorkspaceID]*publish.Topic[*agentreplv1.WebWorkspaceSessionIdentity]),
		webTopics:               make(map[ids.WorkspaceID]*publish.Topic[*agentreplv1.WatchWebWorkspaceResponse]),
		webEvents:               make(map[ids.WorkspaceID]*publish.Events[*agentreplv1.WatchWebWorkspaceResponse]),
		webReveals:              make(map[ids.WorkspaceID]*webReveal),
		daemonWatchers:          make(map[*daemonWatcher]struct{}),
		webBuilds:               make(map[ids.WorkspaceID]map[string]string),
		webhostPages:            make(map[uint64]*agentreplv1.WebhostPage),
		hostHeld:                make(map[ids.WorkspaceID]int),
		editorHosts:             make(map[pageheld.Page]int),
		evals:                   newEditorEvals("eval-" + string(deps.Instance)),
		evalDeadline:            evaluationDeadline,
		webHeld:                 make(map[ids.WorkspaceID]int),
		webSeen:                 make(map[ids.WorkspaceID]bool),
		hostSeen:                make(map[ids.WorkspaceID]bool),
		movedAway:               make(map[ids.WorkspaceID]bool),
		watchTokens:             make(map[string]tokenTarget),
		pages:                   make(map[string]*pageStream),
		pagePresence:            make(map[string]int),
		hostIdentityAwaited:     make(map[ids.WorkspaceID]time.Time),
		now:                     time.Now,
		selections:              make(map[ids.WorkspaceID]*selectionState),
		rollbackPlans:           make(map[string]rollbackPlan),
		selectionTopics:         make(map[ids.WorkspaceID]*publish.Topic[*selectionState]),
		imageOverlayTopics:      make(map[ids.WorkspaceID]*publish.Topic[*frontendv1.FeedImageOverlay]),
		composerReports:         make(map[ids.WorkspaceID]composerReport),
		highlights:              responseHighlights{held: map[ids.WorkspaceID]responseHighlight{}},
		responseHighlightTopics: make(map[ids.WorkspaceID]*publish.Topic[*frontendv1.FeedResponseHighlight]),
		questions:               responseQuestions{held: map[ids.WorkspaceID]*frontendv1.FeedId{}},
		responseQuestionTopics:  make(map[ids.WorkspaceID]*publish.Topic[*frontendv1.FeedResponseQuestion]),
		fanOut:                  newFanOut(),
		composerUnanswered:      make(map[ids.WorkspaceID][]string),
		composerEntryTopics:     make(map[ids.WorkspaceID]*publish.Topic[*frontendv1.FeedComposerEntry]),
		// The zoom starts at the persistence default; Prime seeds the stored
		// value onto the topic before anything is served.
		feedTextScale: wsm.DefaultFeedTextScale,
	}

	// THE STANDING ASK moves on the feed's edges, not on any of the host
	// view's other publish sites, so the server follows the feed's own stream
	// of them for its whole life. Subscribed before New returns, so no move
	// after construction is missed.
	hostAsks, ackHostAsk := deps.Feed.WatchHostAsks(life)
	inflight.Standing(func() { s.followHostAsks(life, hostAsks, ackHostAsk) })
	// WHAT THE COMPOSER'S ENTRIES ANSWER moves with a report, the selection
	// and a response's tree, so one follower restates it on each, subscribed
	// before New returns (composer_entries.go).
	composerChanges, ackComposer := s.composerChanges.SubscribeCounted(life)
	labelChanges, ackLabel := deps.Feed.WatchLabelChanges(life)
	inflight.Standing(func() { s.followComposerEntries(life, composerChanges, ackComposer, labelChanges, ackLabel) })

	mux := http.NewServeMux()
	path, handler := agentreplv1connect.NewAgentReplHandler(&requestLoggingServer{server: s})
	mountService(mux, path, withWebhostCORS(handler))
	// THE WATCHER'S HOST SERVICE rides the daemon's own address, which its
	// socket holder keeps across a handover, so a host call queues for the
	// daemon that accepts next. Its standing stream (WatchHotspot) ends with
	// this surface's lifetime, so the Watcher reads its end at every exit.
	hostPath, hostHandler := watcherv1connect.NewWatcherHostHandler(deps.WatcherHost)
	mountService(mux, hostPath, endsWithLife(life, hostHandler))
	// The Connect routes and the image origin sit on their own longer
	// prefixes, so http.ServeMux gives them precedence over the asset origin
	// at "/".
	mux.Handle(imageorigin.Route, deps.ImageOrigin)
	// THE RESOURCE MANAGER'S HOST VERB is the one route a service calls: it
	// answers this daemon's pid and its standing Emacs (resourcesclient.Host).
	resourcesPath, resourcesHandler := resourcemanagerv1connect.NewResourceManagerHostHandler(deps.ResourcesHost)
	mountService(mux, resourcesPath, endsWithLife(life, resourcesHandler))
	mux.Handle(chessboardrpc.BundleRoute, deps.ChessWidgetBundle)
	mux.Handle("/", s.assets())
	s.mux = withAcceptWriter(mux, &s.frames)
	return s, nil
}

// ServeHTTP serves the Connect routes and the asset origin on one mux.
func (s *server) ServeHTTP(w http.ResponseWriter, r *http.Request) { s.mux.ServeHTTP(w, r) }

// Close ends every open stream by cancelling the lifetime they hang off.
func (s *server) Close() error {
	s.closeOnce.Do(func() {
		// THE REGISTRY GATE CLOSES FIRST: every resolution read already
		// admitted finishes, and none is admitted after, so no request of this
		// surface reads a state client the exit is about to close.
		s.registry.Lock()
		s.registryClosed = true
		s.registry.Unlock()
		s.cancel()
		s.log.Info("daemon.server.close", "every open stream was ended", nil)
	})
	return nil
}

// perWorkspace answers the workspace's entry in m, minting a zero one on first
// use. It is the one lazy accessor every per-workspace topic and event source
// goes through, under the server's mu.
func perWorkspace[V any](s *server, m map[ids.WorkspaceID]*V, ws ids.WorkspaceID) *V {
	s.mu.Lock()
	defer s.mu.Unlock()
	v, ok := m[ws]
	if !ok {
		v = new(V)
		m[ws] = v
	}
	return v
}

// hostNoticeTopic answers a workspace's host notice topic, creating it on
// first use.
func (s *server) hostNoticeTopic(ws ids.WorkspaceID) *publish.Topic[*agentreplv1.WatchHostWorkspaceResponse] {
	return perWorkspace(s, s.hostNoticeTopics, ws)
}

// hostEventStream answers a workspace's host events, creating them on first
// use.
func (s *server) hostEventStream(ws ids.WorkspaceID) *publish.Events[*agentreplv1.WatchHostWorkspaceResponse] {
	return perWorkspace(s, s.hostEvents, ws)
}

// webTopic answers a workspace's web push topic, creating it on first use.
func (s *server) webTopic(ws ids.WorkspaceID) *publish.Topic[*agentreplv1.WatchWebWorkspaceResponse] {
	return perWorkspace(s, s.webTopics, ws)
}

// webEventStream answers a workspace's web events, creating them on first
// use.
func (s *server) webEventStream(ws ids.WorkspaceID) *publish.Events[*agentreplv1.WatchWebWorkspaceResponse] {
	return perWorkspace(s, s.webEvents, ws)
}

// webStateTopic answers a workspace's web STATE topic, minting it on first use
// exactly as webTopic mints the event one.
func (s *server) webStateTopic(
	ws ids.WorkspaceID,
) *publish.Topic[*agentreplv1.WebWorkspaceSessionIdentity] {
	return perWorkspace(s, s.webStateTopics, ws)
}

// hostRelay is the server's workspace.HostRelay face. It exists as its own
// type because the relay's OpenInEditor and the OpenInEditor RPC handler would
// otherwise be two methods of the same name on *server.
type hostRelay struct{ s *server }

// Relay answers the host-push relay the workspace verbs push through.
func (s *server) Relay() workspace.HostRelay { return hostRelay{s: s} }

// OpenInEditor pushes the open_in_editor arm onto the workspace's host stream.
func (r hostRelay) OpenInEditor(ws ids.WorkspaceID, path string, line *uint32) {
	r.s.pushOpenInEditor(ws, path, line)
}

// ReloadWebapp pushes the reload_webapp arm onto the workspace's host stream.
func (r hostRelay) ReloadWebapp(ws ids.WorkspaceID) { r.s.ReloadWebapp(ws) }

// PublishHostWorkspace republishes the workspace's host state. The lifetime is
// the SERVER's, not any caller's: the edges that call it are async (a shim
// dying, a lease released) and carry no request context of their own.
func (r hostRelay) PublishHostWorkspace(ws ids.WorkspaceID) {
	r.s.PublishHostWorkspace(r.s.life, ws)
}

// ReturnFeedToTail ends the workspace's feed selection with return_to_tail,
// because the user switched to it. The lifetime is the SERVER's, as for
// PublishHostWorkspace: the verb that calls it has no stream of its own.
func (r hostRelay) ReturnFeedToTail(ws ids.WorkspaceID) {
	r.s.returnFeedToTail(r.s.life, ws)
}

// OpenCommitLog pushes the open_commit_log arm onto the workspace's host
// stream.
func (r hostRelay) OpenCommitLog(ws ids.WorkspaceID, target *agentreplv1.OpenInEditorCommitLog) {
	r.s.pushOpenCommitLog(ws, target)
}

// pushOpenCommitLog publishes the open_commit_log arm, the target verbatim.
func (s *server) pushOpenCommitLog(ws ids.WorkspaceID, target *agentreplv1.OpenInEditorCommitLog) {
	s.log.Debug("daemon.server.open_commit_log", "relayed a landed commit's click to the host stream",
		dlog.Context{"workspace": string(ws), "repository_dir": target.GetRepositoryDir(),
			"branch": target.GetBranch(), "commit": target.GetCommit()})
	s.hostEventStream(ws).Emit(&agentreplv1.WatchHostWorkspaceResponse{
		Push: &agentreplv1.WatchHostWorkspaceResponse_OpenCommitLog{OpenCommitLog: target},
	})
}

// RunInTerminal pushes the run_in_terminal arm onto the workspace's host
// stream.
func (r hostRelay) RunInTerminal(ws ids.WorkspaceID, target *agentreplv1.OpenInEditorTerminalCommand) {
	r.s.pushRunInTerminal(ws, target)
}

// pushRunInTerminal publishes the run_in_terminal arm, the command verbatim.
func (s *server) pushRunInTerminal(ws ids.WorkspaceID, target *agentreplv1.OpenInEditorTerminalCommand) {
	s.log.Debug("daemon.server.run_in_terminal", "relayed a shell code block's run click to the host stream",
		dlog.Context{"workspace": string(ws), "characters": len(target.GetCommand())})
	s.hostEventStream(ws).Emit(&agentreplv1.WatchHostWorkspaceResponse{
		Push: &agentreplv1.WatchHostWorkspaceResponse_RunInTerminal{RunInTerminal: target},
	})
}

// pushOpenInEditor publishes the open_in_editor arm.
func (s *server) pushOpenInEditor(ws ids.WorkspaceID, path string, line *uint32) {
	s.log.Debug("daemon.server.open_in_editor", "relayed a link click to the host stream",
		dlog.Context{"workspace": string(ws), "path": path})
	s.hostEventStream(ws).Emit(&agentreplv1.WatchHostWorkspaceResponse{
		Push: &agentreplv1.WatchHostWorkspaceResponse_OpenInEditor{
			OpenInEditor: &agentreplv1.HostOpenInEditor{Path: path, Line: line},
		},
	})
}

// ReloadWebapp pushes the reload_webapp arm onto the workspace's host stream,
// naming no build: Emacs reloads this workspace's page alone.
func (s *server) ReloadWebapp(ws ids.WorkspaceID) { s.pushReloadWebapp(ws, nil) }

// PushReloadWebapp is the rollout's spelling of ReloadWebapp.
func (s *server) PushReloadWebapp(ws ids.WorkspaceID) { s.ReloadWebapp(ws) }

// PushReloadWebappBuild pushes the reload_webapp arm naming BUILD, the webapp
// build a deploy brings: Emacs reloads its host onto it once, however many
// workspaces the deploy tells. It answers how many Emacs host streams of WS
// it reached.
func (s *server) PushReloadWebappBuild(ws ids.WorkspaceID, build string) int {
	return s.pushReloadWebapp(ws, &build)
}

// pushReloadWebapp emits the reload_webapp arm, naming BUILD when it is set,
// and answers how many host streams of WS it reached.
func (s *server) pushReloadWebapp(ws ids.WorkspaceID, build *string) int {
	fields := dlog.Context{"workspace": string(ws)}
	if build != nil {
		fields["webapp_build"] = *build
	}
	s.log.Debug("daemon.server.reload_webapp", "asked the host to reload the webview", fields)
	return s.hostEventStream(ws).Emit(&agentreplv1.WatchHostWorkspaceResponse{
		Push: &agentreplv1.WatchHostWorkspaceResponse_ReloadWebapp{
			ReloadWebapp: &agentreplv1.HostWorkspaceReloadWebapp{WebappBuild: build},
		},
	})
}

// NotificationClicked pushes notification_clicked onto every Emacs daemon
// stream: the user clicked the workspace's desktop banner, and Emacs raises its
// frame and switches to the workspace, visible or not
// (frontend.v1.RosterRowVisibility).
// It is the desktop notifier's ClickSink. A workspace the registry cannot read
// is recorded at ERROR and pushes nothing: the click names no workspace Emacs
// could switch to.
func (s *server) NotificationClicked(ws ids.WorkspaceID) {
	const op = "daemon.server.notification_clicked"
	fields := dlog.Context{"workspace": string(ws)}
	record, err := s.deps.DB.Workspace(context.Background(), ws)
	if err != nil {
		s.log.Error(op, "could not read the clicked banner's workspace; the click switches nothing", dlog.WithCause(fields, err))
		return
	}
	editors := s.pushToEditors(op, &agentreplv1.WatchDaemonResponse{
		Push: &agentreplv1.WatchDaemonResponse_NotificationClicked{
			NotificationClicked: &agentreplv1.DaemonWorkspaceNotificationClicked{Workspace: record.Ref()},
		},
	}, everyEditor, nil)
	s.log.Info(op, "relayed a desktop banner click to the editors", dlog.Merge(fields, dlog.Context{"editors": editors}))
}

// pushSelectRequested pushes select_requested onto every Emacs daemon stream:
// the user clicked REF's row in a page's rail, and Emacs switches to it as it
// switches for a key (SelectInEditor), held or not. NARROW, a shift-click's
// ask, rides the event to the editor's select. It answers how many Emacs
// streams the event was handed to.
func (s *server) pushSelectRequested(ref *workspacev1.WorkspaceRef, narrow *agentreplv1.NarrowKeysToSelection) int {
	return s.pushToEditors("SelectInEditor", &agentreplv1.WatchDaemonResponse{
		Push: &agentreplv1.WatchDaemonResponse_SelectRequested{
			SelectRequested: &agentreplv1.DaemonWorkspaceSelectRequested{Workspace: ref, NarrowKeys: narrow},
		},
	}, everyEditor, nil)
}

// recordLinkFollowed records that the reader followed a link in WS's page
// (OpenExternal, OpenInEditor, or SelectInEditor's followed_from) as the
// user's interaction with WS (workspace.Verbs.RecordInteraction): following a
// link is the user acting on the page, so WS is viewed and most recent. It is
// recorded BEFORE the click's own action, so a switch the click makes lands
// after it. A recording that fails was recorded by the verb that failed; the
// click's own action goes ahead regardless, and this notes it. RPC names the
// click's rpc for the record.
func (s *server) recordLinkFollowed(ctx context.Context, log dlog.Logger, rpc string, ws ids.WorkspaceID) {
	if err := s.deps.Verbs.RecordInteraction(ctx, ws, workspace.InteractionLinkFollowed); err != nil {
		log.Info(rpc, "the followed link was not recorded as the user's interaction; the click goes ahead",
			dlog.Context{"cause": err.Error()})
		return
	}
	log.Info(rpc, "recorded the followed link as the user's interaction with the workspace", nil)
}

// pushLoadPageRequested pushes load_page_requested onto the workspace's host
// stream: the user clicked the load button the webhost draws for its
// held-back page, and Emacs loads the page (LoadPageInEditor). It answers how
// many host streams the event was handed to.
func (s *server) pushLoadPageRequested(ws ids.WorkspaceID) int {
	return s.hostEventStream(ws).Emit(&agentreplv1.WatchHostWorkspaceResponse{
		Push: &agentreplv1.WatchHostWorkspaceResponse_LoadPageRequested{
			LoadPageRequested: &agentreplv1.HostWorkspaceLoadPageRequested{},
		},
	})
}

// PushTransferred pushes `transferred` on the host stream and
// `transferred{address}` on the web stream.
//
// THE RECORD NAMES WHO WAS THERE TO HEAR IT. The notice is what the
// successor's adoption rendezvous waits on, and a notice no participant
// received is an adoption that cannot land; without the live holders on the
// record, a window that expired could not say whether anyone was told
// (2026-10-12).
func (s *server) PushTransferred(ws ids.WorkspaceID, successorAddress string) {
	// THE MARK PRECEDES THE NOTICE, so every stream edge the notice causes
	// finds it: the participants leaving now are the workspace moving to its
	// successor, and drawing them as a hop down painted every row severed on
	// every handover (2026-10-24).
	s.mu.Lock()
	s.movedAway[ws] = true
	s.mu.Unlock()
	live := s.Participants(ws)
	s.log.Info("daemon.server.transferred", "announced the workspace's transfer",
		dlog.Context{
			"workspace":   string(ws),
			"successor":   successorAddress,
			"host_stream": live.Host,
			"web_stream":  live.Web,
		})
	s.hostNoticeTopic(ws).Publish(&agentreplv1.WatchHostWorkspaceResponse{
		Push: &agentreplv1.WatchHostWorkspaceResponse_Transferred{
			Transferred: &agentreplv1.HostWorkspaceTransferred{},
		},
	})
	s.webTopic(ws).Publish(&agentreplv1.WatchWebWorkspaceResponse{
		Push: &agentreplv1.WatchWebWorkspaceResponse_Transferred{
			Transferred: &agentreplv1.WebWorkspaceTransferred{Address: successorAddress},
		},
	})
}

// RetractTransferred withdraws a workspace's standing `transferred` notice from
// its host and web topics, because the outgoing daemon took the workspace back.
//
// A NOTICE THAT IS NO LONGER TRUE IS NOT REPLAYED. The topics replay their
// latest value to a late subscriber, which is right while the workspace is
// gone and wrong once it is served here again: the page reloaded onto this
// daemon after the take-back was handed the old notice and went quiet, and the
// next transfer's notice, identical to it, was dropped as a repeat -- so no
// participant heard of it and that adoption window expired too (2026-10-12).
func (s *server) RetractTransferred(ws ids.WorkspaceID) {
	hostTopic := s.hostNoticeTopic(ws)
	host := hostTopic.ClearIf(func(push *agentreplv1.WatchHostWorkspaceResponse) bool {
		return push.GetTransferred() != nil
	})
	// THE HOST STREAMS ALREADY TOLD ARE TOLD IT IS WITHDRAWN. Clearing the
	// replay reaches only a late subscriber; Emacs, which heard the notice and
	// is adopting on the successor, was never told, and re-adopted there every
	// 10s, reloading the page each time, until the workspace's next transfer
	// (2026-10-26). The withdrawal is then cleared too, so it is never
	// replayed.
	hostTopic.Publish(&agentreplv1.WatchHostWorkspaceResponse{
		Push: &agentreplv1.WatchHostWorkspaceResponse_TransferWithdrawn{
			TransferWithdrawn: &agentreplv1.HostWorkspaceTransferWithdrawn{},
		},
	})
	hostTopic.ClearIf(func(push *agentreplv1.WatchHostWorkspaceResponse) bool {
		return push.GetTransferWithdrawn() != nil
	})
	web := s.webTopic(ws).ClearIf(func(push *agentreplv1.WatchWebWorkspaceResponse) bool {
		return push.GetTransferred() != nil
	})
	// SERVED HERE AGAIN, ITS HOPS ARE STATED AGAIN: the edges counted while it
	// was moving were never published, so the resolvers still hold the hops
	// from before the notice.
	s.mu.Lock()
	delete(s.movedAway, ws)
	hops := s.participantHopsLocked(ws)
	s.mu.Unlock()
	fields := hops.fields()
	fields["workspace"], fields["host_retracted"], fields["web_retracted"] = string(ws), host, web
	s.log.Info("daemon.server.transfer_retracted", "withdrew the workspace's transfer notice; it is served here again", fields)
	s.publishParticipants(ws, hops)
}

// Participants reports which of a workspace's two per-workspace streams are
// held right now.
func (s *server) Participants(ws ids.WorkspaceID) rollout.Participants {
	s.mu.Lock()
	defer s.mu.Unlock()
	return rollout.Participants{Host: s.hostHeld[ws] > 0, Web: s.webHeld[ws] > 0}
}

// Daemon pushes a daemon-scoped fact onto every WatchDaemon stream. The push is
// typed `any` at the seam because three producers raise it; an unrecognized
// value is an invariant violation and is raised loudly rather than dropped.
func (s *server) Daemon(push any) {
	switch p := push.(type) {
	case *agentreplv1.WatchDaemonResponse:
		s.daemonTopic.Publish(p)
	case *agentreplv1.DaemonShutdownAnnounced:
		s.ShutdownAnnounced(p)
	case *agentreplv1.DaemonDrainScheduled:
		s.DrainScheduled(p)
	case *agentreplv1.DaemonDrainCancelled:
		s.DrainCancelled(p)
	default:
		s.log.Error("daemon.server.daemon_push", "a daemon push of an unknown shape was raised",
			dlog.Context{"type": fmt.Sprintf("%T", push)})
	}
}

// DrainScheduled publishes the standing drain schedule.
func (s *server) DrainScheduled(push *agentreplv1.DaemonDrainScheduled) {
	s.log.Debug("daemon.server.drain_scheduled", "published the drain schedule", nil)
	s.daemonTopic.Publish(&agentreplv1.WatchDaemonResponse{
		Push: &agentreplv1.WatchDaemonResponse_DrainScheduled{DrainScheduled: push},
	})
}

// DrainCancelled publishes the schedule's cancellation.
func (s *server) DrainCancelled(push *agentreplv1.DaemonDrainCancelled) {
	s.log.Debug("daemon.server.drain_cancelled", "published the drain cancellation", nil)
	s.daemonTopic.Publish(&agentreplv1.WatchDaemonResponse{
		Push: &agentreplv1.WatchDaemonResponse_DrainCancelled{DrainCancelled: push},
	})
}

// ShutdownAnnounced publishes the stand-down announcement AND BLOCKS until
// every WatchDaemon stream that was live when it was published has actually
// sent it, or has ended.
//
// The wait is the point. Publishing is asynchronous — publish.Topic hands each
// subscriber an unbounded queue drained by its own goroutine — and every
// caller of this method exits the process immediately afterwards by cancelling
// the serving lifetime. Without the wait, the cancellation races the delivery
// and the announcement is simply lost: the client sees its stream end with no
// error and no reason, which is exactly the "the daemon vanished" state the
// announcement exists to prevent.
func (s *server) ShutdownAnnounced(push *agentreplv1.DaemonShutdownAnnounced) {
	waiting := s.snapshotDaemonWatchers()
	s.daemonTopic.Publish(&agentreplv1.WatchDaemonResponse{
		Push: &agentreplv1.WatchDaemonResponse_ShutdownAnnounced{ShutdownAnnounced: push},
	})
	undelivered := s.awaitAnnouncement(waiting)
	if undelivered > 0 {
		// NOT SWALLOWED, and not waited on forever either: a client wedged
		// mid-write would otherwise hold the daemon's shutdown open
		// indefinitely, so the failure to reach it is recorded loudly and the
		// stand-down proceeds.
		s.log.Warn("daemon.server.shutdown_announced", "the stand-down announcement did not reach every client before the exit",
			dlog.Context{"undelivered": undelivered, "bound_ms": announcementFlush.Milliseconds()})
	}
	s.log.Info("daemon.server.shutdown_announced", "published the stand-down announcement",
		dlog.Context{"clients": len(waiting)})
}

// announcementFlush bounds the stand-down announcement's delivery wait. It is
// not a poll cadence and no healthy path ever rides it: a live stream takes
// the announcement in microseconds, and a stream that has gone away satisfies
// the wait at once. It exists purely so a wedged client cannot hold the
// orderly exit open forever.
const announcementFlush = 2 * time.Second

// daemonWatcher is one live WatchDaemon stream, as the announcer sees it: a
// latch closed the moment that stream has sent a stand-down announcement, or
// has ended without one.
type daemonWatcher struct {
	once sync.Once
	sent chan struct{}
	// id names the stream for an addressed push.
	id string
	// emacs reports that the client is Emacs, which states elispBuild.
	emacs      bool
	elispBuild string
	// elisp carries the pushes addressed to this stream alone, each counted
	// on publish.StreamPushes until the stream sent it.
	elisp chan addressedPush
}

func (w *daemonWatcher) done() { w.once.Do(func() { close(w.sent) }) }

// editorPushQueue is how many addressed pushes an Emacs daemon stream holds
// before a push to it is dropped and recorded at ERROR (pushToEditors). The
// stream's own loop writes each as it comes, so the queue only absorbs a
// burst: a rail or banner click, and an agent's evaluation each, besides the
// deploy's reloads, and several agents may evaluate at once.
const editorPushQueue = 64

// addressedPush is one push addressed to a single WatchDaemon stream, and the
// end of its count: the stream calls sent once it has sent it.
type addressedPush struct {
	push *agentreplv1.WatchDaemonResponse
	sent func()
}

func (s *server) addDaemonWatcher(w *daemonWatcher) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.daemonWatcherSeq++
	w.id = "watch-daemon-" + strconv.FormatUint(s.daemonWatcherSeq, 10)
	s.daemonWatchers[w] = struct{}{}
}

func (s *server) removeDaemonWatcher(w *daemonWatcher) {
	s.mu.Lock()
	delete(s.daemonWatchers, w)
	// THE EVALUATIONS THIS STREAM TOOK are answered by nobody once it is the
	// last stream they reached. Under the lock a push is queued under, so no
	// evaluation can reach it after this.
	s.evals.editorGone(w)
	s.mu.Unlock()
	w.done()
	// NOTHING IS SENT TO A REMOVED STREAM: pushes are queued under the lock
	// the removal took, so what is queued now is all there will be, and none
	// of it will be written. Its counts end here.
	for {
		select {
		case pending := <-w.elisp:
			pending.sent()
		default:
			return
		}
	}
}

// snapshotDaemonWatchers lists the streams an announcement must reach. It is
// taken BEFORE the publish: a stream that opens afterwards subscribes to the
// topic's latest value and therefore receives the announcement anyway, and
// waiting on one that had not subscribed yet would be waiting on a stream the
// publish never reached.
func (s *server) snapshotDaemonWatchers() []*daemonWatcher {
	s.mu.Lock()
	defer s.mu.Unlock()
	out := make([]*daemonWatcher, 0, len(s.daemonWatchers))
	for w := range s.daemonWatchers {
		out = append(out, w)
	}
	return out
}

// awaitAnnouncement waits for every snapshotted stream to have sent the
// announcement or ended, and reports how many did neither inside the bound.
func (s *server) awaitAnnouncement(waiting []*daemonWatcher) int {
	if len(waiting) == 0 {
		return 0
	}
	// ONE DEADLINE FOR THE WHOLE SET, not one per stream: the bound is how
	// long the exit is willing to be held, and a per-stream timer would
	// multiply it by the number of clients.
	deadline, cancel := context.WithTimeout(context.Background(), announcementFlush)
	defer cancel()
	undelivered := 0
	for _, w := range waiting {
		select {
		case <-w.sent:
		case <-deadline.Done():
			undelivered++
		}
	}
	return undelivered
}

// UnlandedArm is the standard refusal for a state whose typed error arm does
// not exist in the contract yet. It answers a Connect error —
// CodeFailedPrecondition for a state refusal, CodeNotFound for an unknown id —
// whose message is exactly "intended arm: <RpcName>Error.<arm_name>: <reason>",
// and logs the intended arm at WARN with operation
// "daemon.refusal.unlanded_arm". Every call site is recorded in
// daemon/ERROR-ARMS.md.
func UnlandedArm(log dlog.Logger, rpc, arm, reason string, notFound bool) *connect.Error {
	message := fmt.Sprintf("intended arm: %sError.%s: %s", rpc, arm, reason)
	code := connect.CodeFailedPrecondition
	if notFound {
		code = connect.CodeNotFound
	}
	if log != nil {
		log.Warn(opUnlandedArm, "intended arm: {rpc}Error.{arm}: {reason}", dlog.Context{
			"rpc": rpc, "arm": arm, "reason": reason, "not_found": notFound,
		})
	}
	return connect.NewError(code, fmt.Errorf("%s", message))
}

// opUnlandedArm is the operation every unlanded-arm refusal is logged under, so
// the ledger in daemon/ERROR-ARMS.md reconciles against the log.
const opUnlandedArm = "daemon.refusal.unlanded_arm"

// TransportClosed answers a refused open of a STANDING STREAM. A Watch* rpc has
// no `<Rpc>Error` message at all: the refusal IS the closed transport, which is
// the settled shape rather than a gap, so it is NOT an unlanded arm. It answers
// a Connect error — CodeNotFound for an unknown id, CodeFailedPrecondition
// otherwise — whose message names the cause without the "intended arm:"
// spelling, and records the refusal at INFO under
// "daemon.refusal.transport_closed" with structured `rpc` and `cause`.
func TransportClosed(log dlog.Logger, rpc, cause, reason string, notFound bool) *connect.Error {
	return transportClosed(log, rpc, cause, reason, notFound, "")
}

// transportClosed is TransportClosed for a refusal that names a daemon:
// ADDRESS, when not empty, rides the Connect error's metadata under
// RefusalAddressKey and the INFO record's `address`.
func transportClosed(log dlog.Logger, rpc, cause, reason string, notFound bool, address string) *connect.Error {
	message := fmt.Sprintf("%s closed the stream: %s: %s", rpc, cause, reason)
	code := connect.CodeFailedPrecondition
	if notFound {
		code = connect.CodeNotFound
	}
	ctx := dlog.Context{"rpc": rpc, "cause": cause, "reason": reason, "not_found": notFound}
	if address != "" {
		ctx["address"] = address
	}
	if log != nil {
		log.With(ctx).Info(opTransportClosed, "{rpc} closed the stream: {cause}: {reason}", dlog.Context{"rpc": rpc, "cause": cause, "reason": reason})
	}
	err := connect.NewError(code, fmt.Errorf("%s", message))
	if address != "" {
		err.Meta().Set(RefusalAddressKey, address)
	}
	// A HANDED-AWAY STREAM NAMES ITS SUCCESSOR AS A REFUSED VERB DOES
	// (SuccessorHeader), so a client follows the handover the same way for
	// every rpc; read as a transport failure, every page filed the daemon
	// unreachable at ERROR on every deploy (2026-11-18).
	if address != "" && cause == workspace.ArmTransferringAway {
		err.Meta().Set(SuccessorHeader, address)
	}
	// A STREAM WITHHELD FROM A WORKSPACE THAT IS NOT VISIBLE SAYS SO BY TYPE
	// (WithheldHeader), so a page reads the planned refusal apart from an
	// outage; read as a transport failure, it filed the daemon unreachable
	// at ERROR on the 2026-11-25 12:32 deploy.
	if cause == armNotVisible {
		err.Meta().Set(WithheldHeader, "1")
	}
	return err
}

// RefusalAddressKey is the Connect error metadata a refused STREAM names the
// daemon its refusal points at under: the successor of a transferring_away,
// the daemon serving the workspace meanwhile of a not_yet_adopted. A unary
// rpc carries that address in its arm's `address` field; a stream has no
// error message, so the address rides here, and connect-go writes it into
// the end-stream frame's `metadata` object, where a client reads it.
const RefusalAddressKey = "Agent-Repl-Refusal-Address"

// opTransportClosed is the operation every refused stream open is recorded
// under. ERROR-ARMS.md's transport-closed section reconciles against it.
const opTransportClosed = "daemon.refusal.transport_closed"

// LoginTerminal is what the four login verbs pass through to: the Login
// service, reached by the workspace's account root (loginroute.Router). The
// daemon translates each core message one to one into the service's own
// (loginrpc speaks login.v1), and holds no login logic.
type LoginTerminal interface {
	// Open starts the login flow for the workspace's account, or joins the
	// one running, and answers the account root the flow runs under.
	Open(ctx context.Context, ws ids.WorkspaceID) (configDir string, err error)
	// Watch attaches to the workspace's login terminal: the scrollback first,
	// then live output, ending on the closed frame.
	Watch(ctx context.Context, ws ids.WorkspaceID) (<-chan loginrpc.Output, error)
	// SendKeystrokes writes raw bytes to the pty.
	SendKeystrokes(ctx context.Context, ws ids.WorkspaceID, data []byte) error
	// SendResize sets the pty's geometry.
	SendResize(ctx context.Context, ws ids.WorkspaceID, size loginrpc.Resize) error
	// Close ends the workspace's login session.
	Close(ctx context.Context, ws ids.WorkspaceID) error
}
