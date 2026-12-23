package workspace

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"slices"
	"strconv"
	"strings"
	"sync"
	"time"

	"golang.org/x/text/language"
	"golang.org/x/text/message"
	"google.golang.org/protobuf/proto"

	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"
	shimv1 "zettel/proto/shim/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/account"
	"zettel/daemon/internal/bringup"
	"zettel/daemon/internal/cachelapse"
	"zettel/daemon/internal/changesignal"
	"zettel/daemon/internal/ctxend"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/features"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/headless"
	"zettel/daemon/internal/health"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/inflight"
	"zettel/daemon/internal/keyedmutex"
	"zettel/daemon/internal/lifecycle/remote"
	"zettel/daemon/internal/opentabs"
	"zettel/daemon/internal/resolve/feed"
	"zettel/daemon/internal/resolve/footer"
	"zettel/daemon/internal/resolve/ladder"
	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/resolve/topbar"
	"zettel/daemon/internal/restarttiming"
	"zettel/daemon/internal/sessionlock"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/shimlife"
	"zettel/daemon/internal/shimsocket"
	"zettel/daemon/internal/startingshim"
	"zettel/daemon/internal/startslots"
	"zettel/daemon/internal/wsm"
)

// ProbeFunc probes ONE workspace's kernel lock, deriving the lock path from the
// run directory and the worktree. It takes the two inputs rather than a path so
// the whole derive-and-probe step is one injection point, which is what lets a
// test drive the spawn-versus-adopt decision without a real shim holding a real
// flock.
type ProbeFunc func(runDir, workspaceDir string) (sessionlock.State, error)

// SocketProbeFunc probes ONE workspace's shim socket path for a listener. It
// is a SECOND kernel fact beside the lock: the lock says a conversation is
// owned, and only the socket says the owner is reachable.
type SocketProbeFunc func(socketPath string) (shimsocket.State, error)

// recordedSession is a workspace's session as recorded.
type recordedSession struct {
	session wsm.Session
	// recorded is whether the workspace has a session row at all.
	recorded bool
}

// hasConversation is the ONE statement of "this workspace holds a
// conversation": a recorded session with a vendor id. A fork's parent must
// have one, and only a workspace with one has transcripts to watch, revive or
// claim.
func (r recordedSession) hasConversation() bool {
	return r.recorded && r.session.VendorSessionID != ""
}

// readRecordedSession reads WS's session for hasConversation.
func readRecordedSession(ctx context.Context, db wsm.DB, ws ids.WorkspaceID) (recordedSession, error) {
	session, recorded, err := db.Session(ctx, ws)
	if err != nil {
		return recordedSession{}, err
	}
	return recordedSession{session: session, recorded: recorded}, nil
}

// probeShimSocket builds the production socket probe over log.
func probeShimSocket(log dlog.Logger) SocketProbeFunc {
	log = log.With(dlog.Context{"component": "daemon.workspace.probe_shim_socket"})
	return func(socketPath string) (shimsocket.State, error) {
		return shimsocket.ProbeWithLog(log, socketPath)
	}
}

// probeWorkspaceLock builds the production probe over log. Every probe result
// — held, free, and could-not-tell — lands a record, because a lock probe is a
// diagnosis-critical event and a silent one defeats the boot report. Any error
// other than "held" is StateUnknown WITH the error, because an unreadable lock
// is never reported as free.
func probeWorkspaceLock(log dlog.Logger) ProbeFunc {
	log = log.With(dlog.Context{"component": "daemon.workspace.probe_workspace_lock"})
	return func(runDir, workspaceDir string) (sessionlock.State, error) {
		path, err := sessionlock.WorkspaceLockPath(runDir, workspaceDir)
		if err != nil {
			log.Error("daemon.workspace.probe_workspace_lock", "could not derive the workspace lock path",
				dlog.Context{"run_dir": runDir, "workspace_dir": workspaceDir, "error": err.Error()})
			return sessionlock.StateUnknown, fmt.Errorf("derive the workspace lock path: %w", err)
		}
		return sessionlock.ProbeWithLog(log, path)
	}
}

// AwaitLockFunc waits for a workspace's lock to read free, until ctx ends,
// answering StateHeld once ctx ends first.
type AwaitLockFunc func(ctx context.Context, runDir, workspaceDir string) (sessionlock.State, error)

// awaitWorkspaceLockFree is the production AwaitLockFunc.
func awaitWorkspaceLockFree(log dlog.Logger) AwaitLockFunc {
	log = log.With(dlog.Context{"component": "daemon.workspace.await_workspace_lock"})
	return func(ctx context.Context, runDir, workspaceDir string) (sessionlock.State, error) {
		path, err := sessionlock.WorkspaceLockPath(runDir, workspaceDir)
		if err != nil {
			log.Error("daemon.workspace.await_workspace_lock", "could not derive the workspace lock path",
				dlog.Context{"run_dir": runDir, "workspace_dir": workspaceDir, "error": err.Error()})
			return sessionlock.StateUnknown, fmt.Errorf("derive the workspace lock path: %w", err)
		}
		return sessionlock.AwaitFree(ctx, path)
	}
}

// WatcherStarter opens one workspace's watch fleet against its shim client.
type WatcherStarter func(ctx context.Context, ws ids.WorkspaceID, client shimclient.Client, session sessionwatcher.Session, sinks sessionwatcher.Sinks, log dlog.Logger) (sessionwatcher.Watcher, error)

// ShimBundle is the installed shim bundle a spawn runs: buildid.ShimBundle.
type ShimBundle interface {
	// Hold answers the bundle's build and holds it installed until release,
	// which the caller runs once the spawned shim has answered.
	Hold() (build string, release func(), err error)
}

// FleetDeps are what the session fleet needs to bring a session up.
type FleetDeps struct {
	// OwedWorktrees is what a start awaits in a workspace that still owes its
	// worktree (internal/owedworktrees): the service that makes it. REQUIRED.
	OwedWorktrees OwedWorktreeAwaiter
	// Features are the optional features that are on: they decide which of
	// Zettel's own tools an agent session offers (agentTools).
	Features features.Set
	// Network is the daemon's network state (netstate.Monitor): a new shim's
	// bridge the vendor refused while the network is down, and a vendor start
	// the network failed, are asked again once it is restored. REQUIRED.
	Network Network
	// GateDock states a workspace's shown cold gate to the webhost's dock
	// (sidebar.Resolver.SetColdGate): its row id and card, or nil for both
	// when none is shown. Nil states nothing.
	GateDock func(ws ids.WorkspaceID, row *frontendv1.FeedId, gate *frontendv1.FeedColdGate)
	// StoreHistory is the store's read-only face, which every workspace's
	// history is read from (ReadHistory). REQUIRED.
	StoreHistory StoreHistory
	// PersistedBook answers the book the shim persisted for the workspace at
	// a directory (shimidentity.Book), read for a workspace with no recorded
	// book; found false is a workspace with no conversation yet. REQUIRED.
	PersistedBook func(workspaceDir string) (book string, found bool, err error)
	// StartSlots caps the vendor starts in flight. It is the SAME pool the
	// bounce registry takes a shim restart's slot from, so a restart's resume
	// is answered from the slot its restart holds. Nil gives the fleet a pool
	// of its own (startslots.DefaultSize).
	StartSlots *startslots.Pool
	// DB holds the session record the fresh-versus-resume decision is made
	// from.
	DB wsm.DB
	// Instance identifies this daemon process for serving ownership. Every
	// client the fleet begins holding claims the workspace for it; see
	// claimServing. Required: a fleet that cannot claim serves sessions its
	// own handover would never hand over.
	Instance ids.InstanceID
	// InstanceRunning answers whether the daemon INSTANCE still runs on this
	// state root (daemonaddr.Alive): its life lock is held. Nil in tests
	// with no other daemon.
	InstanceRunning func(instance ids.InstanceID) (bool, error)
	// Accounts routes a workspace to its config root and locates a
	// conversation's transcript, which is what the resume guard checks.
	Accounts account.Resolver
	// Supervisor spawns and adopts shim processes.
	Supervisor shimclient.Supervisor
	// Sinks are the five resolvers plus the lifecycle sink the watcher routes
	// into.
	Sinks sessionwatcher.Sinks
	// BringUps is told when a start of a workspace's session begins (true)
	// and ends (false), whatever it came to: the roster holds the row's
	// availability at `pending` between the two until a link connects
	// (sidebar.Resolver.SetBringingUp).
	BringUps func(ws ids.WorkspaceID, underWay bool)
	// VendorStarts is told where a workspace's vendor-start run stands
	// whenever that changes (sidebar.Resolver.SetVendorStart): the roster
	// draws a run being retried as the bring-up and a stopped one as
	// start_failed.
	VendorStarts func(ws ids.WorkspaceID, state sidebar.VendorStart)
	// Feed carries the cold gate's row.
	Feed feed.Resolver
	// Footer carries the parked-session status a standing cold gate produces.
	Footer footer.Resolver
	// Topbar carries the cold-gate state of the STRIP. A cold-gated workspace
	// never starts a session, so the topbar's session facts never arrive and
	// its readiness gate never passes: without this the strip is blank for as
	// long as the gate stands. It is set from the same call sites as the feed
	// row and the footer status, so one gate cannot be three answers.
	Topbar topbar.Resolver
	// SocketPath answers a workspace's shim socket path under the state root.
	SocketPath func(ws ids.WorkspaceID) string
	// StoreSocket is passed to every shim explicitly.
	StoreSocket string
	// NodeBin and MainJS are the shim's command line.
	NodeBin, MainJS string
	// ShimBundle is the installed shim bundle every spawn runs. A spawn HOLDS
	// it from the moment it hashes the bundle — the build it stamps the shim
	// with, and the build the shim reports back — until the shim has answered,
	// so an install can never swap the bytes between the hash and node's read.
	ShimBundle ShimBundle
	// Fake forces the shim's offline scripted SDK.
	Fake bool
	// ForbidVendor sets ZETTEL_FORBID_VENDOR_CALLS on every spawn.
	ForbidVendor bool
	// LockDir is the absolute directory the shim-held kernel locks live in,
	// which the daemon only ever PROBES. It is resolved ONCE, at boot, by
	// sessionlock.ResolveRunDir, so the fleet, the boot sequence and the
	// reaper cannot disagree about it, and none of them guesses a default.
	LockDir string
	// Probe probes the workspace lock; nil means sessionlock.Probe.
	Probe ProbeFunc
	// AwaitLockFree waits for the workspace lock to read free, until ctx
	// ends; nil means sessionlock.AwaitFree, a blocking acquire the holder's
	// release answers in the kernel.
	AwaitLockFree AwaitLockFunc
	// Deliveries holds a fork's PARENT's turn sequence while the fork is made
	// (forking.go): the prompt queue's Exclusively.
	Deliveries DeliveryExclusion
	// Standing reads a workspace's serving standing (Ownership.Standing) at
	// bring-up: a daemon never brings up or adopts the shim of a workspace it
	// handed over or never had in its served set. Required.
	Standing func(ctx context.Context, ws ids.WorkspaceID) (Standing, error)
	// ChatSystemPrompt reads a learn chat thread's system prompt at use time
	// (the corpus's chat-thread-system.md), which every thread's StartSession
	// carries in its chat profile (sessionProfile). Required.
	ChatSystemPrompt func() (string, error)
	// SocketProbe probes a workspace's shim socket for a listener; nil means
	// shimsocket.Probe. It is injected for the same reason Probe is.
	SocketProbe SocketProbeFunc
	// StartWatcher opens one workspace's watch fleet; nil means
	// sessionwatcher.Start. It is a function for the same reason Probe is: the
	// fleet's decisions are exercised without a shim process behind them.
	StartWatcher WatcherStarter
	// Log is the fleet's logger.
	Log dlog.Surfaces
	// Restarts records how long each step of a session's start took
	// (restarttiming.SessionStart). Required.
	Restarts restarttiming.Recorder
	// Windows measures the workspace's shim while its session starts: its
	// CPU and memory over the start (restarttiming.Windows). Required.
	Windows restarttiming.Windows
	// ShimLife records every shim start by its cause and every deliberate
	// stand-down by its reason, each read off the context its caller stated
	// it on (shimlife). Required.
	ShimLife ShimLifeTelemetry
	// HostStalls measures how much of a network change's bound the host
	// stalled (hoststall.Monitor), so a miss the stall caused is recorded as
	// the stall's (networkchanged.go). Required.
	HostStalls HostStalls
	// Now supplies the instants the fleet stamps; nil means time.Now.
	Now func() time.Time
	// AdoptBound bounds ONE adoption of an already-running shim. Zero means
	// shimclient.DefaultAdoptBound, which is where the sizing is stated; it is
	// a field for the same reason Probe is, so the give-up is exercised
	// without waiting the real bound out.
	AdoptBound time.Duration
	// StartBound bounds ONE StartSession call. Zero means
	// DefaultStartSessionBound, which is where the sizing is stated; it is a
	// field for the same reason AdoptBound is.
	StartBound time.Duration
	// SummarizeBound bounds ONE SummarizeConversation call. Zero means
	// DefaultSummarizeBound, which is where the sizing is stated; it is a
	// field for the same reason StartBound is.
	SummarizeBound time.Duration
	// Clock drives the wait for a PREDECESSOR'S STARTING SHIM to announce
	// itself on its socket. Nil means startingshim.SystemClock; it is a field
	// so a test of that wait drives time rather than sleeping through it.
	Clock startingshim.Clock
	// ShimAlive reports whether a recorded spawn's process still runs. Nil
	// means startingshim.Alive, which compares the pid's kernel start stamp.
	ShimAlive func(recorded ids.ProcessIdentity) (bool, error)
	// ShimSocketChanges follows a shim socket's directory while a recorded
	// spawn is awaited, and ShimExit waits for that spawn's exit; nil is the
	// kernel's own report (startingshim.Waiter).
	ShimSocketChanges func(ctx context.Context, dir string) (<-chan error, func())
	ShimExit          func(ctx context.Context, pid int) error
	// PublishHost recomposes and republishes one workspace's HOST view. The
	// fleet owns the edges that move it and the server cannot see them: a
	// session coming up, a session going away, a shim replaced. Nil means no
	// host surface is wired yet (the boot sequence runs before the server),
	// which is why every call goes through publishHost.
	PublishHost func(ids.WorkspaceID)
	// NetworkChanged answers a channel closed at this machine's next network
	// change (netwatch.Watcher.Changed). A vendor start the network failed
	// selects on it next to its wait, so a reconnect retries it at once.
	// Required.
	NetworkChanged func() <-chan struct{}
	// RetryAfter is the vendor-start run's wait between attempts: it answers
	// a channel that fires once d has passed. Nil means time.After; it is a
	// field so the backoff is driven by a test rather than slept through.
	RetryAfter func(d time.Duration) <-chan time.Time
	// VendorRetryWindow is how long a run of retryable vendor-start failures
	// is retried, from its first failure. Zero means DefaultVendorRetryWindow
	// (owner ruling); it is a field so the exhaustion is exercised without
	// waiting ten minutes.
	VendorRetryWindow time.Duration
	// Steps is told every step of every bring-up this fleet runs, whoever
	// asked for it: the editor's opens (internal/opentabs) relay them and
	// answer each workspace `opened` on them.
	Steps opentabs.StepSink
	// SessionsUp is told that a session has come up on a workspace, however
	// it came up -- a start, a retried vendor start, a relaunch's resume, a
	// cold-gate re-open, an adoption -- so the prompts held until it
	// reconnected are delivered (promptqueue.Queue.ReleaseReconnectHolds).
	SessionsUp func(ws ids.WorkspaceID)
	// ColdGateRaised is told that a workspace's session parked at its cold
	// gate, so a merge it has in the queue keeps its place there, skipped
	// (owner ruling, 2026-11-11, reversing the 2026-10-13 ejection). Nil
	// tells nobody. RAISE is why the gate stands: a shim judged it just now,
	// it was raised again from its record or carried over a handover, or an
	// answer to it failed (ColdGateRaise).
	ColdGateRaised func(ws ids.WorkspaceID, raise ColdGateRaise)
	// ColdGateRetired is told that a workspace's recorded cold gate was
	// retired (retireRecordedGate): a session came up, or the workspace was
	// pointed at another conversation. Nil tells nobody.
	ColdGateRetired func(ws ids.WorkspaceID)
	// AnswerColdGate answers WS's standing cold gate through the verb the
	// editor's answer takes (zettel.v1.AnswerColdGate). A workspace turned
	// to remote control while a gate stands has the gate answered by pay
	// through it, since the remote lifecycle has no gate
	// (putRemoteControlInForce). Required.
	AnswerColdGate func(ctx context.Context, ws ids.WorkspaceID, answer *zettelv1.AnswerColdGateRequest) error
	// Lifecycles decides each workspace's lifecycle: a cold refusal of a
	// workspace in remote control pays the read instead of being gated
	// (askToStartSession), and only the ordinary lifecycle stands a gate.
	// Required.
	Lifecycles Lifecycles
}

// Lifecycles decides a workspace's lifecycle (lifecycle.Registry).
type Lifecycles interface {
	// Remote answers WS's lifecycle when it is the remote one, and false
	// when it is the ordinary one.
	Remote(ctx context.Context, ws ids.WorkspaceID) (*remote.Lifecycle, bool, error)
}

// live is one workspace's live session: the client, its watcher, and the facts
// the verbs read back.
type live struct {
	client  shimclient.Client
	watcher sessionwatcher.Watcher
	// freshStart reports a shim brought up for a FRESH conversation with no
	// session started on it yet. The book it persisted names the conversation
	// the fresh one replaces, so it is no history source until its session
	// starts (history.go): a reader is never served the conversation the user
	// just left.
	freshStart bool
	// configDir is the account root the shim was spawned under, empty for a
	// shim this daemon did not spawn. A start that reuses a held shim with no
	// session (a failed start's) reuses it only under the root the start
	// routes to: a root moved since is a different account.
	configDir string
	// hostSessionID is the session's host-facing identity, remembered here so
	// the host view's live half is answered from what this daemon IS
	// operating rather than from a durable row that may outlive the session.
	hostSessionID string
	// sessionStarted reports whether a SESSION exists on this client's shim.
	//
	// A CLIENT IS NOT A SESSION. The fleet installs a client on two paths that
	// leave the shim with no session at all: a bring-up the shim answered COLD
	// keeps its client so the gate's answer can re-open through it, and the
	// relaunch engine installs its prelaunched shim before Resume runs. Both
	// leave an entry in `sessions` that every session-directed verb would then
	// address, and the shim answers each one `no_session`.
	//
	// That is what the idle sweep did for ten hours: `Serving` read the entry,
	// the sweep sent Hibernate every five minutes, the shim refused
	// `no_session` every five minutes, and the WARN repeated forever for a
	// workspace whose session had never started (2026-09-13 log sweep, 142
	// records for one workspace). It is also what made a forced teardown of a
	// cold-gated workspace warn that "the session kill did not answer".
	//
	// It is set where a session is KNOWN to exist on the shim -- a session
	// this daemon started, and a shim it adopted, which has already started
	// its one -- and nowhere else.
	sessionStarted bool
	// sessionAbsent reports that this client's shim is KNOWN to hold no
	// session: the relaunch's prelaunched shim, from the moment its Resume
	// begins until a StartSession on it succeeds. It is not !sessionStarted:
	// an adopted shim is installed before its started session is noted, and
	// in that window its session is UNKNOWN, never absent (SessionAbsent).
	sessionAbsent bool
}

// held reports whether the entry's shim is still held: its client is not
// reaped. A reaped client is NO SESSION, whatever the map says: the entry
// outlives the process, and a verb sent over it would answer a raw transport
// error where the contract spells no_session.
func (l *live) held() bool {
	_, reaped := l.client.Reaped()
	return !reaped
}

// Fleet brings sessions up and down. It is the SPAWN-ON-MOUNT semantics in one
// place, and it is what Deps.Sessions, Deps.Shim and Deps.Freeness are wired
// from, so the four answers cannot disagree about one workspace.
type Fleet struct {
	deps        FleetDeps
	probe       ProbeFunc
	awaitLock   AwaitLockFunc
	socketProbe SocketProbeFunc
	watch       WatcherStarter
	now         func() time.Time
	// adoptBound bounds ONE adoption; see FleetDeps.AdoptBound.
	adoptBound time.Duration
	// startBound bounds ONE StartSession; see DefaultStartSessionBound.
	startBound time.Duration
	// summarizeBound bounds ONE SummarizeConversation; see
	// DefaultSummarizeBound.
	summarizeBound time.Duration
	// networkBound bounds one shim's answer to a network change; see
	// networkChangedBound.
	networkBound time.Duration
	// after is the vendor-start run's wait; see FleetDeps.RetryAfter.
	after func(time.Duration) <-chan time.Time
	// vendorWindow is the vendor-start run's window; see
	// FleetDeps.VendorRetryWindow.
	vendorWindow time.Duration
	// starting waits for a predecessor's still-starting shim to announce
	// itself, so a bring-up never spawns a second shim onto one session
	// socket. See startingshim.
	starting startingshim.Waiter
	mu       sync.RWMutex
	sessions map[ids.WorkspaceID]*live
	// terminalMu orders every write of a session record's terminal against
	// the map: a clear (the live-shim invariant) runs after its client is in
	// the map, and an end (the ended-shim invariant) checks the map and
	// writes under the same lock, so an end can never land after a newer
	// session's clear (terminalrecord.go). Taken before mu.
	terminalMu sync.Mutex
	// sessionsMoved announces every change to a workspace's entry in sessions
	// or its watcher (movedLocked). A freeness wait whose
	// watcher closed, or whose session is still coming up, waits on it for the
	// workspace's next watcher rather than failing or reading the gap as free.
	sessionsMoved changesignal.Signal
	coldGates     map[ids.WorkspaceID]coldGate
	// handedOver names the workspaces a handover has taken from this daemon
	// (HandOver), until a reclaim gives one back (Reclaimed). A start that
	// spawns after its workspace was handed over must not serve it: see hold.
	handedOver map[ids.WorkspaceID]bool
	// sdkVersion is the Agent SDK version the shim last reported on a session
	// start (SessionRuntime.sdk_version); empty until one has. Under mu.
	sdkVersion string
	// lastCold is the shim's own cold facts for a parked workspace, kept whole
	// so the relaunch engine's cold arm carries what the shim stated rather
	// than a reconstruction of it.
	lastCold map[ids.WorkspaceID]*conversationv1.SessionCold
	// generation counts the shims this daemon has spawned per workspace, which
	// is what makes a prelaunched shim's socket path distinct from the running
	// one's.
	generation map[ids.WorkspaceID]int
	// startGates serialize the STARTS of one workspace. See Start: the
	// liveness check cannot do it, because a session is remembered only once
	// its shim is up. Each gate is held ACROSS a whole start, which is why it
	// is not mu itself.
	startGates keyedmutex.Set[ids.WorkspaceID]
	// fenced are the workspaces a forget is removing (FenceStarts): a start
	// reads the mark under the start gate and begins nothing. Guarded by mu.
	fenced map[ids.WorkspaceID]bool
	// startCancels end the start under way of each workspace, scoped to that
	// one start (start), so a forget can end it instead of waiting on it.
	// Guarded by mu.
	startCancels map[ids.WorkspaceID]context.CancelCauseFunc
	// remoteControlGates serialize, per workspace, every read of the
	// remote-control mode with the SetSessionRemoteControl that puts it in
	// force (remotecontrol.go).
	remoteControlGates keyedmutex.Set[ids.WorkspaceID]
	// startSlots caps the vendor starts in flight across every workspace,
	// shared with the bounce registry's shim restarts (startslots).
	startSlots *startslots.Pool
	// startsUnderWay names the workspaces whose start is under way, from the gate's
	// liveness check until the start returns. Guarded by mu. See Serving.
	startsUnderWay map[ids.WorkspaceID]bool
	// standDowns counts, per workspace, the sessions this daemon stood down
	// out of the map (removeStoodDownLocked). Guarded by mu. See StandDowns.
	standDowns map[ids.WorkspaceID]uint64
	// moving holds, per workspace whose session is moving to another shim, the
	// latch its verbs wait on (HoldVerbs).
	moving map[ids.WorkspaceID]chan struct{}
	// watching is, per workspace, the shim its newest watcher watches
	// (watchedShim).
	watching map[ids.WorkspaceID]*watchedShim
	// watched is the LAST watcher this process started per workspace, kept
	// after it closes: its pointers are what its successor resumes from, so a
	// restart, a revival or a relaunch never replays history. See opening.go.
	watched map[ids.WorkspaceID]sessionwatcher.Watcher
	// selected marks a workspace pointed at a different transcript since its
	// last watcher: the next watcher replays the selected transcript's first
	// page. See opening.go.
	selected map[ids.WorkspaceID]bool
	// carried is, per workspace, the pointers a handover's incumbent was
	// served (rollout.CarriedPointers): the next watcher here catches up from
	// them, since it replaces a watcher that served the same conversation in
	// another daemon. Spent by the watcher that starts. See opening.go.
	carried map[ids.WorkspaceID]sessionwatcher.Pointers
	// reapedAt is, per workspace, when the last shim THIS DAEMON HELD for it
	// was concluded gone (shimclient.ExitInfo.At). Nothing that shim wrote can
	// be later, so a transcript last written at or before it has no writer
	// this daemon cannot account for. See noteReap and newestAdoptable.
	reapedAt map[ids.WorkspaceID]time.Time
	// vendorRuns is each workspace's vendor-start run: its anchor, its
	// attempt count, its standing faults and the bring-up asking. Guarded by
	// mu. See vendorstart.go.
	vendorRuns map[ids.WorkspaceID]*vendorRun

	// detached counts the session starts running OFF a caller's goroutine, and
	// detachedCtx is the context every one of them runs under. See
	// StartDetached and DrainStarts: the pair is this fleet's own lifetime for
	// work no request is waiting on, so the exit can end those starts and join
	// them rather than close the state client under one.
	detached    sync.WaitGroup
	detachedCtx context.Context
	endDetached context.CancelFunc
}

// StartDetached brings a workspace's session up WITHOUT the caller waiting for
// it, reporting the outcome to `done` on the start's own goroutine.
//
// CAUSE is why it starts (shimlife), stated on the start's context.
//
// THE CONTEXT IS THE FLEET'S, NOT THE CALLER'S. The caller's dies with its
// answer, which would cancel the very start being detached from it. The
// fleet's own is ended by DrainStarts at the exit, so an in-flight start is
// ended and joined rather than left writing into a closing state client.
func (f *Fleet) StartDetached(ws ids.WorkspaceID, cause shimlife.StartCause, done func(error)) {
	f.runDetached(ws, func(ctx context.Context) error { return f.Start(shimlife.WithStart(ctx, cause), ws) },
		func(_ context.Context, err error) {
			if done != nil {
				done(err)
			}
		})
}

// StandingDown implements Sessions: the supervisor's latch, which refuses
// every spawn once this daemon has begun standing down.
func (f *Fleet) StandingDown() bool { return f.deps.Supervisor.StandingDown() }

// ResumeColdDetached re-opens a parked session with the answered remediation
// OFF the caller's goroutine, reporting the outcome to `done` with the
// fleet's own context when it settles. An answered cold gate is ACKNOWLEDGED
// the moment the answer is taken (owner ruling, 2026-09-29: the gate
// disappears as soon as the daemon has the choice), and the remediation it
// starts -- a compaction can run for a minute -- is occasioned by that answer
// rather than contained in it.
func (f *Fleet) ResumeColdDetached(ws ids.WorkspaceID, resume ColdResume, done func(context.Context, error)) {
	f.runDetached(ws, func(ctx context.Context) error { return f.ResumeCold(ctx, ws, resume) }, done)
}

// runDetached is THE ONE WAY session work runs off a caller's goroutine: under
// the fleet's own context and counted by `detached`, so DrainStarts ends and
// joins every piece of it at the exit rather than leaving any writing into a
// closing state client. `done`, when given, receives the outcome and the
// context the work ran under.
// Detach runs work no request waits on under the fleet's own lifetime, joined
// by DrainStarts at the daemon's exit exactly as StartDetached's starts are.
// The editor's opens run their bring-ups here, and a withheld workspace's
// stand-down runs here too.
//
// THE WORK IS WS'S, counted on WS's tracker (inflight.ForWorkspace): a fold's
// stand-down waits minutes by design, and counted as no workspace's it held
// every scoped idle wait of every other workspace for as long.
func (f *Fleet) Detach(ws ids.WorkspaceID, run func(context.Context)) {
	f.runDetached(ws, func(ctx context.Context) error { run(ctx); return nil }, nil)
}

func (f *Fleet) runDetached(ws ids.WorkspaceID, run func(context.Context) error, done func(context.Context, error)) {
	f.detached.Add(1)
	inflight.ForWorkspace(string(ws)).Go(func() {
		defer f.detached.Done()
		err := run(f.detachedCtx)
		if done != nil {
			done(f.detachedCtx, err)
		}
	})
}

// DrainStarts ends every detached start and waits, bounded, for it to leave.
// It answers false when one is still running at the bound, which is the
// caller's cue to say so loudly: the state client closes next, and a start
// still writing through it is a refused write on a path that owes no error.
func (f *Fleet) DrainStarts(bound time.Duration) bool {
	f.endDetached()
	left := make(chan struct{})
	// inflight: joined: the function that starts it waits for it.
	go func() {
		f.detached.Wait()
		close(left)
	}()
	select {
	case <-left:
		return true
	case <-time.After(bound):
		return false
	}
}

// startGate answers the gate that serializes one workspace's starts, minting
// it on first use. It is never removed: a gate is one mutex per workspace this
// daemon has ever started, and dropping one while a waiter held it would hand
// the next caller a gate nobody is behind.
func (f *Fleet) startGate(ws ids.WorkspaceID) *sync.Mutex {
	return f.startGates.For(ws)
}

// NewFleet builds the session fleet.
func NewFleet(deps FleetDeps) (*Fleet, error) {
	switch {
	case deps.DB == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs a state client")
	case deps.StoreHistory == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs the store's read-only face")
	case deps.PersistedBook == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs the shim's persisted book")
	case deps.Instance == "":
		return nil, fmt.Errorf("workspace: the session fleet needs this daemon's instance id; every session it holds is claimed for it")
	case deps.Accounts == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs an account resolver")
	case deps.Supervisor == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs a shim supervisor")
	case deps.SocketPath == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs a socket path resolver")
	case deps.ShimBundle == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs the installed shim bundle")
	case deps.Log == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs log surfaces")
	case !filepath.IsAbs(deps.LockDir):
		return nil, fmt.Errorf("workspace: the session fleet needs the absolute kernel-lock directory, got %q", deps.LockDir)
	case deps.BringUps == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs a bring-up marker; the roster holds a starting workspace unopened by it")
	case deps.SessionsUp == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs a session-up hook; prompts held until a session reconnects are delivered by it")
	case deps.VendorStarts == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs a vendor-start marker; the roster draws a retried or failed vendor start by it")
	case deps.Steps == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs a bring-up step sink; the editor's startup is told each step by it")
	case deps.Restarts == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs a restart recorder; each step of a session's start is timed into it")
	case deps.ShimLife == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs the shim lifecycle telemetry; every start and stand-down is counted into it")
	case deps.ChatSystemPrompt == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs the chat system prompt; every chat thread's session starts under it")
	case deps.NetworkChanged == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs the network-change signal; a vendor start the network failed is retried at a reconnect by it")
	case deps.Standing == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs the serving standing; a workspace this daemon does not serve is never brought up by it")
	case deps.AnswerColdGate == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs the cold gate's answer; a workspace turned to remote control at a standing gate has it answered by pay through it")
	case deps.Lifecycles == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs the lifecycle registry; a remote-control workspace's cold refusal pays the read, never gated, by its decision")
	case deps.Network == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs the network state; a bridge the network refused is asked again at its restoration by it")
	case deps.Windows == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs the resource windows; each session start's shim is measured while it starts by them")
	case deps.OwedWorktrees == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs the owed worktrees' maker")
	case deps.HostStalls == nil:
		return nil, fmt.Errorf("workspace: the session fleet needs the host's stalls; a network change's missed bound is told apart from a stalled host by them")
	}
	probe := deps.Probe
	if probe == nil {
		probe = probeWorkspaceLock(deps.Log.Global())
	}
	awaitLock := deps.AwaitLockFree
	if awaitLock == nil {
		awaitLock = awaitWorkspaceLockFree(deps.Log.Global())
	}
	socketProbe := deps.SocketProbe
	if socketProbe == nil {
		socketProbe = probeShimSocket(deps.Log.Global())
	}
	watch := deps.StartWatcher
	if watch == nil {
		watch = sessionwatcher.Start
	}
	now := deps.Now
	if now == nil {
		now = time.Now
	}
	adoptBound := deps.AdoptBound
	if adoptBound <= 0 {
		adoptBound = shimclient.DefaultAdoptBound
	}
	startBound := deps.StartBound
	if startBound <= 0 {
		startBound = DefaultStartSessionBound
	}
	summarizeBound := deps.SummarizeBound
	if summarizeBound <= 0 {
		summarizeBound = DefaultSummarizeBound
	}
	after := deps.RetryAfter
	if after == nil {
		after = time.After
	}
	vendorWindow := deps.VendorRetryWindow
	if vendorWindow <= 0 {
		vendorWindow = DefaultVendorRetryWindow
	}
	detachedCtx, endDetached := context.WithCancel(context.Background())
	return &Fleet{
		networkBound:   networkChangedBound,
		after:          after,
		vendorWindow:   vendorWindow,
		vendorRuns:     map[ids.WorkspaceID]*vendorRun{},
		detachedCtx:    detachedCtx,
		endDetached:    endDetached,
		deps:           deps,
		probe:          probe,
		awaitLock:      awaitLock,
		socketProbe:    socketProbe,
		watch:          watch,
		now:            now,
		adoptBound:     adoptBound,
		startBound:     startBound,
		summarizeBound: summarizeBound,

		starting: startingshim.Waiter{
			Alive:   deps.ShimAlive,
			Probe:   socketProbe,
			Clock:   deps.Clock,
			Changes: deps.ShimSocketChanges,
			Exit:    deps.ShimExit,
		},

		sessions:       map[ids.WorkspaceID]*live{},
		coldGates:      map[ids.WorkspaceID]coldGate{},
		handedOver:     map[ids.WorkspaceID]bool{},
		lastCold:       map[ids.WorkspaceID]*conversationv1.SessionCold{},
		reapedAt:       map[ids.WorkspaceID]time.Time{},
		generation:     map[ids.WorkspaceID]int{},
		fenced:         map[ids.WorkspaceID]bool{},
		startCancels:   map[ids.WorkspaceID]context.CancelCauseFunc{},
		startSlots:     startSlotsOf(deps.StartSlots),
		startsUnderWay: map[ids.WorkspaceID]bool{},
		standDowns:     map[ids.WorkspaceID]uint64{},
		moving:         map[ids.WorkspaceID]chan struct{}{},
		watching:       map[ids.WorkspaceID]*watchedShim{},
		watched:        map[ids.WorkspaceID]sessionwatcher.Watcher{},
		carried:        map[ids.WorkspaceID]sessionwatcher.Pointers{},
		selected:       map[ids.WorkspaceID]bool{},
	}, nil
}

// publishHost republishes the workspace's host view when a surface is wired.
// Before the server exists there is nothing to publish onto, and that is not a
// failure: the boot sequence deliberately runs first.
func (f *Fleet) publishHost(ws ids.WorkspaceID) {
	// THE DOCK FOLLOWS THE HOST VIEW: every gate edge republishes the host
	// view, so the same edge states the gate's dock.
	f.syncGateDock(ws)
	if f.deps.PublishHost == nil {
		return
	}
	f.deps.PublishHost(ws)
}

// Live reports whether the workspace has nothing for a start to do: a session
// runs on its shim, or a cold gate stands on the workspace, which only the
// gate's answer re-opens -- with or without a shim behind it, since a gate's
// shim is stood down (standDownAtGate). A shim held with NO session and no gate
// (a failed start's) is not live: the next start reuses it.
//
// A SHIM IS NOT A SESSION. The fleet records every shim from the moment it is
// spawned or adopted (Held), and whether a session runs on it is a separate
// fact (sessionStarted).
func (f *Fleet) Live(ws ids.WorkspaceID) bool {
	f.mu.RLock()
	defer f.mu.RUnlock()
	if _, gated := f.coldGates[ws]; gated {
		return true
	}
	session, ok := f.sessions[ws]
	return ok && session.sessionStarted
}

// Held reports whether the fleet holds a shim for the workspace, a session on
// it or not. A teardown stands every held shim down; a start reuses one with
// no session.
func (f *Fleet) Held(ws ids.WorkspaceID) bool {
	_, ok := f.Client(ws)
	return ok
}

// idleHeld answers the held shim a start may reuse: one this fleet holds with
// no session on it and no cold gate parking it, whose process is still up.
func (f *Fleet) idleHeld(ws ids.WorkspaceID) (*live, bool) {
	f.mu.RLock()
	defer f.mu.RUnlock()
	session, ok := f.sessions[ws]
	if !ok || session.sessionStarted {
		return nil, false
	}
	if _, gated := f.coldGates[ws]; gated {
		return nil, false
	}
	if !session.held() {
		return nil, false
	}
	held := *session
	return &held, true
}

// Running answers what is in flight, which is the freeness the close verb and
// the interrupt verb are judged from. It is the FreenessFunc the verbs take.
func (f *Fleet) Running(ws ids.WorkspaceID) (Running, bool) {
	f.mu.RLock()
	session, ok := f.sessions[ws]
	_, gated := f.coldGates[ws]
	f.mu.RUnlock()
	if !ok {
		// A STANDING GATE IS A QUIET SESSION, its shim stood down or not:
		// nothing runs behind it until it is answered.
		return Running{}, gated
	}
	// A SESSION PARKED BEHIND A COLD GATE HAS NO WATCHER: the client is up and
	// the gate's answer re-opens through it, but no session was ever started,
	// so nothing is in flight and nothing is live. That is an ANSWER — the
	// close verb reads it as quiet, which is exactly right for a standing gate.
	if session.watcher == nil {
		return Running{}, true
	}
	return Running{Turn: session.watcher.TurnInFlight(), LiveWork: session.watcher.LiveWork()}, true
}

// busy is THE judgement of whether the workspace's session has work in
// flight that a replacement of its shim, or a cold gate raised over it,
// would cut: it is the negation of Free, so a turn in flight, live detached
// work, and the vendor's own busy statement (sessionwatcher/vendoractivity.go,
// which an owed vendor-error retry keeps standing) each make the session
// busy. A workspace with no session is not busy. Every such check in this
// package asks it, so no site judges busy by a narrower expression of its own.
//
// THE VENDOR'S STATEMENT COUNTS (2026-11-29): a remote-control session was
// compacted at its cache lapse while its vendor-error retry was owed, because
// the lapse judged only turn and live work; the teardown dropped the retry and
// closed the watcher the merge orchestrator was awaiting.
func (f *Fleet) busy(ws ids.WorkspaceID) bool {
	return !f.Free(ws)
}

// Blockers names what keeps a workspace from being free: its turn in flight
// and each live detached item, for a record of what a freeness wait waits on.
// A workspace with no session, or one parked behind a cold gate, has none.
func (f *Fleet) Blockers(ws ids.WorkspaceID) []string {
	running, _ := f.Running(ws)
	names := running.LiveWork.Names()
	if running.Turn != nil {
		names = append([]string{"turn:" + string(*running.Turn)}, names...)
	}
	return names
}

// Health answers the liveness probe health.Deps.Live takes: whether a session
// exists and whether its link is serving.
func (f *Fleet) Health(ws ids.WorkspaceID) (bool, bool) {
	f.mu.RLock()
	session, ok := f.sessions[ws]
	_, gated := f.coldGates[ws]
	f.mu.RUnlock()
	if !ok {
		// A STANDING GATE IS A SESSION THAT EXISTS AND DOES NOT SERVE, as it
		// always was: its shim is stood down until it is answered, which is no
		// absence to report.
		return gated, false
	}
	// A gate-parked session has no watcher and so no link truth: the session
	// exists and is not serving.
	if session.watcher == nil {
		return true, false
	}
	return true, session.watcher.Connected()
}

// coldGate is one workspace's gate as the fleet holds it: the menu it served,
// and whether an answer has already TAKEN it and its remediation is running.
//
// AN ANSWERED GATE IS NOT YET GONE. Its row leaves the feed the moment the
// answer is taken (owner ruling, 2026-09-29), but until the remediation it
// chose settles a handover still carries it (ColdGateStanding). The menu stops
// being offered, so a second answer finds nothing to spend, and a prompt is no
// longer refused by the gate's name (ColdGateDetail): it waits for the session
// the answer is bringing up.
type coldGate struct {
	served    ServedColdGate
	answering bool
	// configDir is the account root the parked session spends from, kept so
	// a gate raised again serves the same menu.
	configDir string
	// standing is the gate row's facts as raised.
	standing *frontendv1.FeedColdGateStanding
}

// ColdGate answers the menu a STANDING cold gate served, which is what the
// cold-gate answer is echoed against. A gate an answer has taken offers no
// menu.
func (f *Fleet) ColdGate(ws ids.WorkspaceID) (ServedColdGate, bool) {
	f.mu.RLock()
	defer f.mu.RUnlock()
	held, ok := f.coldGates[ws]
	if !ok || held.answering {
		return ServedColdGate{}, false
	}
	return held.served, true
}

// TakeColdGate spends the standing gate for the conversation VENDORSESSIONID,
// answering whether this caller took it. Taking is ONE step under the fleet's
// lock -- the check and the removal cannot be split -- so of two answers racing
// for one gate exactly one spends it and the other finds nothing standing. A
// gate standing for a different conversation is not taken.
func (f *Fleet) TakeColdGate(ws ids.WorkspaceID, vendorSessionID string) bool {
	f.mu.Lock()
	held, stood := f.coldGates[ws]
	taken := stood && !held.answering && held.served.VendorSessionID == vendorSessionID
	if taken {
		held.answering = true
		f.coldGates[ws] = held
	}
	f.mu.Unlock()
	if taken {
		f.logTransition(ws, "cold_gate_standing", true, false, dlog.Context{"reason": "answered"})
		f.publishHost(ws)
	}
	return taken
}

// EndColdGate retires a TAKEN gate for VENDORSESSIONID once its remediation
// brought the session back: nothing is parked any more, so a prompt is no
// longer refused by the gate's name. A gate that was raised again or replaced
// since is left alone.
func (f *Fleet) EndColdGate(ws ids.WorkspaceID, vendorSessionID string) {
	f.mu.Lock()
	held, ok := f.coldGates[ws]
	ended := ok && held.answering && held.served.VendorSessionID == vendorSessionID
	if ended {
		delete(f.coldGates, ws)
	}
	f.mu.Unlock()
	if ended {
		f.logTransition(ws, "cold_gate_answering", true, false, dlog.Context{"reason": "remediated"})
	}
}

// StandingColdGate answers the cold facts the shim stated for a STANDING cold
// gate: the session is parked on the user's choice, so its conversation is
// already cold (cachelapse.Keeper records the gate's lapse on a backlogged or
// closed row). A gate an answer has taken is not standing: its remediation is
// bringing the session back warm.
func (f *Fleet) StandingColdGate(ws ids.WorkspaceID) (*conversationv1.SessionCold, bool) {
	f.mu.RLock()
	defer f.mu.RUnlock()
	return f.standingColdGateLocked(ws)
}

// standingColdGateLocked is StandingColdGate under the fleet's lock, which
// the caller holds.
func (f *Fleet) standingColdGateLocked(ws ids.WorkspaceID) (*conversationv1.SessionCold, bool) {
	held, ok := f.coldGates[ws]
	if !ok || held.answering {
		return nil, false
	}
	cold, ok := f.lastCold[ws]
	if !ok {
		panic(fmt.Sprintf("workspace: the standing cold gate of %s has no cold facts; raiseColdGate records both under one lock", ws))
	}
	return cold, true
}

// ReraiseColdGate stands the gate for VENDORSESSIONID again from the cold facts
// the shim stated when it was first raised, answering false when those facts
// are gone (the session was stopped or reaped since). It is how an answered
// gate whose remediation FAILED comes back: the session is still parked, so
// the choice is the user's again.
func (f *Fleet) ReraiseColdGate(ws ids.WorkspaceID, vendorSessionID string) bool {
	f.mu.RLock()
	cold := f.lastCold[ws]
	held, stood := f.coldGates[ws]
	f.mu.RUnlock()
	if cold == nil || !stood {
		return false
	}
	f.raiseColdGate(ws, vendorSessionID, cold, held.configDir, RaiseAfterFailedAnswer)
	// THE GATE RUNS NO SHIM AGAIN: the one the failed answer spawned, or found
	// still held, is stood down.
	f.Detach(ws, func(ctx context.Context) { f.standDownAtGate(ctx, ws) })
	return true
}

// source is the decided way a session comes up: fresh, or a resume of one named
// conversation.
type source struct {
	// Fresh is legal ONLY with proof the workspace never had a conversation.
	Fresh bool
	// VendorSessionID is the conversation a resume names.
	VendorSessionID string
	// ColdRemediation is the answered cold gate's choice, carried on the
	// resume so the shim pays, clears or compacts instead of refusing the read
	// again. It is nil on every path but Fleet.ResumeCold: a bring-up names no
	// remediation, which is exactly what makes the shim state the cost.
	ColdRemediation *conversationv1.SessionColdRemediation
	// Rebind marks the resume that follows a BindWorkspaceSession: the
	// workspace was just pointed at a DIFFERENT conversation, so the shim
	// adopts that conversation's identity as the workspace's book instead of
	// keeping the persisted one. It is true on the Fleet.StartRebound path and
	// nowhere else — every other bring-up is the workspace continuing the
	// conversation it is already on, and marking those would let a rotated
	// resume handle orphan the records filed before the rotation.
	Rebind bool
	// Fork is the fork this bring-up owes: the conversation is made, as the
	// vendor's fork of the parent's, on the spawned shim before it is resumed
	// (forking.go). Nil for every bring-up but a fork's first.
	Fork *wsm.PendingFork
	// WorkspaceName is the workspace's name, which the session's system prompt
	// states (shim.v1.StartSessionRequest.workspace_name).
	WorkspaceName string
}

// withRecord answers SRC with the facts every bring-up takes from the
// workspace's RECORD, as the record the bring-up started from reads: its
// name. It is the one place a bring-up copies the record onto its source, so
// no path can start a session missing it.
func (src source) withRecord(record wsm.Workspace) source {
	src.WorkspaceName = record.Name
	return src
}

// classifySource makes the FRESH-CONVERSATION decision, and it is the ONE
// classifier both bring-up paths use: Fleet.Start and Fleet.Resume.
//
// StartSession(fresh) is legal ONLY with proof the workspace has no
// conversation to resume — abandonment is irreversible, every alternative is
// recoverable — and the transcript IS that proof, so the decision is
// transcript-aware rather than a test of the recorded id alone:
//
//   - no session record, or an empty vendor id: FRESH;
//   - a DELETED session: refused outright rather than resurrected;
//   - a vendor id whose transcript is found: RESUME;
//   - a vendor id whose transcript is MISSING: FRESH, at a loudness that
//     depends on whether anything was lost (below).
//
// TWO POPULATIONS REACH THE MISSING-TRANSCRIPT BRANCH, and they are told apart
// by whether the workspace has ever recorded a turn (Fleet.neverEngaged).
// A pre-minted id that NEVER TOOK A TURN writes no transcript, so nothing was
// ever there to lose: this is the ORDINARY state of a session bounced before
// its first turn — a stale-build relaunch mints an id at spawn and stands the
// shim down milliseconds later — and it is recorded at INFO with no fault,
// because there is no abandoned conversation to report. A conversation that
// DID take turns and whose transcript then VANISHED off disk is the other
// population: coming up fresh silently abandons real history, so it stays
// exactly as loud as it has always been, a WARN plus the
// once-per-conversation `conversation_abandoned` fault, which is the only
// record the user gets.
//
// Either way the session comes up FRESH rather than resuming: a resume names
// a conversation the shim rightly refuses as `unknown_session`, which left the
// workspace with no client at all.
func (f *Fleet) classifySource(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, dir string, session wsm.Session, exists bool) (source, error) {
	if !exists {
		log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: !exists", dlog.Context{"function": "workspace", "condition": "!exists"})
		// NO SESSION RECORD IS THE ONE BRANCH THAT MAY ADOPT. Owner ruling
		// 2026-09-15: when the workspace has never recorded a session of its
		// own, an existing on-disk transcript — a conversation begun in the
		// interactive vendor CLI, say — should be CONTINUED rather than left
		// behind for an empty new session. This is confined to the no-record
		// branch on purpose: every branch below has a recorded id whose fate is
		// already settled (resume it, refuse a deleted one, or come up fresh
		// for a lost transcript), and re-opening that decision here would change
		// behavior the owner asked to leave exactly as it is.
		return f.adoptOrFresh(ctx, log, ws, dir), nil
	}
	if session.Terminal != nil && session.Terminal.Kind == "deleted" {
		log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: session.Terminal != nil && session.Terminal.Kind == \"deleted\"", dlog.Context{"function": "workspace", "condition": "session.Terminal != nil && session.Terminal.Kind == \"deleted\""})
		return source{}, fmt.Errorf("the session was deleted: %s", session.Terminal.Detail)
	}
	if session.VendorSessionID == "" {
		// A FORK NOT MADE YET is no fresh conversation: it continues its
		// parent's, and the bring-up makes it before the session resumes.
		pending, owed, err := f.deps.DB.PendingFork(ctx, ws)
		if err != nil {
			log.Error(opBringUp, "whether the workspace owes a fork could not be read", dlog.Context{"cause": err.Error()})
			return source{}, fmt.Errorf("read the workspace's pending fork: %w", err)
		}
		if owed {
			log.Debug(opBringUp, "the workspace owes a fork of its parent; the bring-up makes it", dlog.Context{"parent": string(pending.Parent)})
			return source{Fork: &pending}, nil
		}
		log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: session.VendorSessionID == \"\"", dlog.Context{"function": "workspace", "condition": "session.VendorSessionID == \"\""})
		return source{Fresh: true}, nil
	}
	if _, err := f.deps.Accounts.FindTranscript(ctx, dir, session.VendorSessionID); err != nil {
		if f.neverEngaged(ctx, log, ws) {
			log.Info(opBringUp, "the recorded conversation never took a turn and wrote no transcript; the session comes up FRESH", dlog.Context{
				"vendor_session_id": session.VendorSessionID, "cause": err.Error(),
			})
			return source{Fresh: true}, nil
		}
		// A CONVERSATION THE SHIM ANNOUNCED FRESH AND EMPTY WROTE NO TRANSCRIPT
		// YET, so none missing is no loss. A rotation (a typed /clear, the cold
		// gate's clear) records the id it minted as the resume handle before
		// any prompt writes it; a shim replaced in between comes up here, and
		// the directory's newest transcript is the conversation the rotation
		// LEFT, so restoring it below would undo the clear. The shim's own
		// statement is what makes this decidable: no turn proof can, since
		// turns are keyed by workspace.
		if f.freshAnnounced(ctx, log, ws, session.VendorSessionID) {
			log.Info(opBringUp, "the recorded conversation was announced fresh and wrote no transcript yet; the session comes up FRESH without restoring the directory's newest transcript", dlog.Context{
				"vendor_session_id": session.VendorSessionID, "cause": err.Error(),
			})
			return source{Fresh: true}, nil
		}
		// THE DIRECTORY'S LAST SESSION IS RESTORED. The recorded id can name
		// a conversation whose transcript is gone while the conversation the
		// workspace really ran sits in its own directory (2026-09-30: a stale
		// id after an unrecorded rotation lost the master workspace's whole
		// conversation). Owner ruling: restore the directory's newest
		// transcript; come up fresh only when there is none to restore.
		if candidate, ok := f.newestAdoptable(ctx, log, dir, f.writerGoneAt(ws)); ok {
			log.Info(opBringUp, "the recorded conversation has no transcript on disk; restoring the directory's newest transcript", dlog.Context{
				"recorded_vendor_session_id": session.VendorSessionID,
				"adopted_vendor_session_id":  candidate.VendorSessionID,
				"cause":                      err.Error(),
			})
			f.recordAdopted(ctx, log, ws, candidate.VendorSessionID)
			if err := f.bindNewConversation(ctx, log, ws, session.VendorSessionID); err != nil {
				return source{}, err
			}
			return source{VendorSessionID: candidate.VendorSessionID}, nil
		}
		log.Warn(opBringUp, "the recorded conversation has no transcript on disk; the session comes up FRESH", dlog.Context{
			"vendor_session_id": session.VendorSessionID, "cause": err.Error(),
		})
		f.noteConversationAbandoned(ctx, log, ws, session.VendorSessionID, err)
		if err := f.bindNewConversation(ctx, log, ws, session.VendorSessionID); err != nil {
			return source{}, err
		}
		return source{Fresh: true}, nil
	}
	log.Debug(opBringUp, "the classifier found the transcript; the session resumes", dlog.Context{
		"vendor_session_id": session.VendorSessionID,
	})
	return source{VendorSessionID: session.VendorSessionID}, nil
}

// bindNewConversation records that WS's session runs a conversation other
// than RECORDED, the one its cache clock timed, before the shim is served
// (wsm.DB.BindNewConversation): the cache keeper then owes the new
// conversation no keep-alive until a turn of its own closes. A write that
// fails fails the bring-up, since a session served under the old clock would
// be beaten for a cache it never had.
func (f *Fleet) bindNewConversation(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, recorded string) error {
	if err := f.deps.DB.BindNewConversation(ctx, ws, f.now()); err != nil {
		log.Error(opBringUp, "could not record that the session runs a new conversation; the bring-up stops so no keep-alive is timed from the lost conversation's clock", dlog.Context{
			"recorded_vendor_session_id": recorded, "cause": err.Error(),
		})
		return fmt.Errorf("record the new conversation's cache clock: %w", err)
	}
	log.Debug(opBringUp, "recorded that the session runs a new conversation; its cache clock starts empty", dlog.Context{
		"recorded_vendor_session_id": recorded,
	})
	return nil
}

// TranscriptAdoptionIdleWindow is how quiet a transcript must have been on disk
// before a no-record bring-up will adopt it.
//
// THE GUARD EXISTS BECAUSE TWO WRITERS ON ONE TRANSCRIPT CORRUPT IT. A vendor
// process still holding the file open — an interactive `claude` in the same
// folder, mid-conversation — writes lines the shim would then interleave its
// own with, which is exactly the hazard the shim warns of in engine/session.ts.
// A recent modification is the only signal the daemon has that another writer
// may be live, so a transcript touched inside this window is treated as in-use
// and the session comes up FRESH instead; a stale one is safe to continue.
// ~45s is comfortably longer than the gap between an idle interactive session's
// own writes while staying short enough that a genuinely finished conversation
// is adoptable almost immediately after the user walks away.
const TranscriptAdoptionIdleWindow = 45 * time.Second

// adoptOrFresh decides how a workspace with NO session record of its own comes
// up: it ADOPTS the newest idle transcript already on disk when there is one,
// and otherwise starts FRESH.
func (f *Fleet) adoptOrFresh(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, dir string) source {
	// NO RECORD IS NO WRITER THIS DAEMON CAN ACCOUNT FOR, so the idle guard
	// stands whatever this daemon reaped.
	candidate, ok := f.newestAdoptable(ctx, log, dir, time.Time{})
	if !ok {
		return source{Fresh: true}
	}
	log.Info(opBringUp, "no session record; adopting the newest idle on-disk transcript", dlog.Context{
		"workspace_dir":     dir,
		"vendor_session_id": candidate.VendorSessionID,
		"last_record_at":    candidate.LastRecordAt.Format(time.RFC3339Nano),
	})
	return source{VendorSessionID: candidate.VendorSessionID}
}

// newestAdoptable is THE ONE DECISION whether the directory's newest on-disk
// transcript may be adopted: it answers the candidate and true when it may.
//
// THE IDLE GUARD IS WAIVED FOR A TRANSCRIPT WHOSE WRITER IS ACCOUNTED FOR.
// writerGoneAt is when the last shim this daemon held for the workspace was
// concluded gone, zero when there is none. A transcript last written at or
// before it was written by nothing still running that this daemon cannot
// account for, so the two-writer hazard the guard exists for does not arise
// -- and right after a relaunch or a shim's death the transcript was always
// just written, so the guard would otherwise refuse the very conversation
// being restored. A write after it is another writer's, and the guard stands.
//
// EVERY REFUSAL IS LOGGED HERE, with its reason, so a caller that then comes
// up fresh is never silent about a transcript it declined. A probe or parse
// error never crashes the bring-up and never mis-routes it.
func (f *Fleet) newestAdoptable(ctx context.Context, log dlog.Logger, dir string, writerGoneAt time.Time) (account.AdoptableTranscript, bool) {
	candidate, err := f.deps.Accounts.NewestTranscript(ctx, dir)
	if err != nil {
		if errors.Is(err, account.ErrNoTranscripts) {
			log.Debug(opBringUp, "no on-disk transcript to adopt; the session comes up FRESH", dlog.Context{
				"workspace_dir": dir,
			})
			return account.AdoptableTranscript{}, false
		}
		log.Warn(opBringUp, "could not probe for a transcript to adopt; the session comes up FRESH", dlog.Context{
			"workspace_dir": dir, "cause": err.Error(),
		})
		return account.AdoptableTranscript{}, false
	}

	if !writerGoneAt.IsZero() && !candidate.ModTime.After(writerGoneAt) {
		log.Info(opBringUp, "the newest transcript was last written before this daemon's own shim for it was gone; the idle guard is waived", dlog.Context{
			"workspace_dir":     dir,
			"vendor_session_id": candidate.VendorSessionID,
			"modified_at":       candidate.ModTime.Format(time.RFC3339Nano),
			"writer_gone_at":    writerGoneAt.Format(time.RFC3339Nano),
		})
		return candidate, true
	}
	if idle := f.now().Sub(candidate.ModTime); idle < TranscriptAdoptionIdleWindow {
		// TOO FRESH TO ADOPT: another writer may still hold it. See
		// TranscriptAdoptionIdleWindow — two writers on one transcript corrupt
		// it, so a recently touched one is left alone and the session comes up
		// fresh.
		log.Info(opBringUp, "the newest transcript was modified too recently to adopt safely; the session comes up FRESH", dlog.Context{
			"workspace_dir":     dir,
			"vendor_session_id": candidate.VendorSessionID,
			"idle_ms":           idle.Milliseconds(),
			"idle_window_ms":    TranscriptAdoptionIdleWindow.Milliseconds(),
		})
		return account.AdoptableTranscript{}, false
	}
	return candidate, true
}

// noteReap records that a shim this daemon held for the workspace is gone, at
// the instant its death was concluded. A client not yet reaped records
// nothing: its writes may not be over.
func (f *Fleet) noteReap(ws ids.WorkspaceID, c shimclient.Client) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.noteReapLocked(ws, c)
}

// noteReapLocked is noteReap with the fleet's lock already held.
func (f *Fleet) noteReapLocked(ws ids.WorkspaceID, c shimclient.Client) {
	info, reaped := c.Reaped()
	if !reaped {
		return
	}
	if info.At.After(f.reapedAt[ws]) {
		f.reapedAt[ws] = info.At
	}
}

// writerGoneAt answers when the last shim this daemon held for the workspace
// was concluded gone, zero when this daemon reaped none.
func (f *Fleet) writerGoneAt(ws ids.WorkspaceID) time.Time {
	f.mu.RLock()
	defer f.mu.RUnlock()
	return f.reapedAt[ws]
}

// recordAdopted records an adopted conversation as the session's resume
// handle, so the next bring-up resumes it directly. A record that fails is an
// ERROR and the session still resumes the adopted conversation: the record
// only saves the next bring-up the adoption.
func (f *Fleet) recordAdopted(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, vendorSessionID string) {
	replaced, err := f.deps.DB.SetVendorSessionID(ctx, ws, vendorSessionID)
	if err != nil {
		log.Error(opBringUp, "could not record the adopted conversation as the session's resume handle; the session still resumes it", dlog.Context{
			"adopted_vendor_session_id": vendorSessionID, "cause": err.Error(),
		})
		return
	}
	log.Debug(opBringUp, "recorded the adopted conversation as the session's resume handle", dlog.Context{
		"adopted_vendor_session_id": vendorSessionID, "replaced_vendor_session_id": replaced,
	})
}

// neverEngaged is the PROOF that a missing transcript lost nothing: the
// workspace has never recorded a turn, so no conversation of its has ever
// spoken and no vendor ever had reason to write a transcript file.
//
// IT ANSWERS TRUE ONLY ON PROOF. The turns table is keyed by workspace, not by
// vendor conversation (wsm.Turn, internal/wsm/types.go), so a workspace that
// ROTATED conversations reads as engaged even for a freshly minted id that
// never took a turn. That is deliberate: the question the caller is really
// asking is "may I be quiet about this", and everything short of proof —
// turns present, or a read that failed — answers false and leaves the caller
// loud. A read failure is recorded at ERROR in its own right, because a state
// client that cannot answer an existence query is a fault of its own; it is
// never allowed to quiet the abandonment.
func (f *Fleet) neverEngaged(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID) bool {
	engaged, err := f.deps.DB.HasTurns(ctx, ws)
	if err != nil {
		log.Error(opBringUp, "could not tell whether the workspace ever took a turn; the abandoned conversation stays loud", dlog.Context{
			"cause": err.Error(),
		})
		return false
	}
	return !engaged
}

// freshAnnounced is whether the shim announced VENDORSESSIONID as a fresh,
// empty conversation that no turn has since been recorded on. It answers true
// only on that proof: a read that failed answers false, at ERROR, so the
// caller keeps the loud path (restore or abandon) rather than silently
// treating an unknown as nothing lost.
func (f *Fleet) freshAnnounced(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, vendorSessionID string) bool {
	announced, err := f.deps.DB.FreshConversationAnnounced(ctx, ws, vendorSessionID)
	if err != nil {
		log.Error(opBringUp, "could not tell whether the recorded conversation was announced fresh; the missing transcript stays loud", dlog.Context{
			"vendor_session_id": vendorSessionID, "cause": err.Error(),
		})
		return false
	}
	return announced
}

// noteConversationAbandoned records the abandoned conversation ONCE, keyed on
// the vendor id it names: the workspace keeps a live session, so the fault is
// the only record that the recorded conversation was left behind, and a
// re-classification of the SAME id must not stack a second copy of it.
func (f *Fleet) noteConversationAbandoned(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, vendorSessionID string, cause error) {
	workspace := ws
	standing, err := f.deps.DB.OpenFaults(ctx, wsm.FaultScope{Workspace: &workspace, Kind: health.KindConversationAbandoned})
	if err != nil {
		log.Error(opBringUp, "could not read the standing abandoned-conversation faults", dlog.Context{"cause": err.Error()})
		return
	}
	for _, fault := range standing {
		if fault.Evidence["vendor_session_id"] == vendorSessionID {
			log.Debug(opBringUp, "the abandoned conversation already carries its fault", dlog.Context{
				"vendor_session_id": vendorSessionID,
			})
			return
		}
	}
	if _, err := f.deps.DB.OpenFault(ctx, wsm.Fault{
		Workspace: &workspace,
		Kind:      health.KindConversationAbandoned,
		Detail:    "the recorded conversation had no transcript; the session came up fresh",
		Evidence:  map[string]string{"vendor_session_id": vendorSessionID, "cause": cause.Error()},
		OpenedAt:  f.now(),
	}); err != nil {
		log.Error(opBringUp, "could not record the abandoned conversation", dlog.Context{"cause": err.Error()})
	}
}

// MarkUnserved states, on every session view, that this daemon serves no
// session for ws: its link is dead and never connected. It is the boot's
// answer for a workspace whose kernel lock or socket could not tell whether a
// survivor owns it — the daemon neither adopts nor spawns there, and without
// a link state its roster row would stay `pending` forever.
func (f *Fleet) MarkUnserved(ws ids.WorkspaceID) {
	f.deps.Log.Global().Info(opBringUp, "this daemon serves no session for an undetermined workspace; its views say so", dlog.Context{
		dlog.KeyWorkspaceID: string(ws),
	})
	f.deps.Sinks.Footer.OnLink(ws, shimclient.LinkDead)
	f.deps.Sinks.Topbar.OnLink(ws, shimclient.LinkDead)
	f.deps.Sinks.Sidebar.OnLink(ws, shimclient.LinkDead)
}

// Start brings a workspace's session up: the mount IS the revival.
//
// The order is what the rulings fix:
//
//  1. decide fresh-versus-resume from the durable record;
//  2. run the RESUME GUARD — a resume whose vendor transcript is missing is
//     refused BEFORE any process spawns, because a vanished file yields no death
//     evidence and the redial ladder would loop forever on an unchangeable fact;
//  3. PROBE the workspace's kernel lock — held means a surviving shim already
//     owns this conversation, so the daemon ADOPTS it rather than spawning a
//     second one, and "could not tell" is never read as free;
//  4. start the session, answering a cold refusal with the gate rather than
//     paying for it;
//  5. record the session facts and start the watcher.
func (f *Fleet) Start(ctx context.Context, ws ids.WorkspaceID) error {
	return f.start(ctx, ws, false)
}

// StartRebound is Start for the ONE start that follows a BindWorkspaceSession:
// the workspace has just been pointed at a DIFFERENT conversation, and the
// resume says so on the wire (`shim.v1.StartSessionResume.rebind`).
//
// WHY THE SHIM HAS TO BE TOLD, rather than inferring it from the record it is
// handed: the shim keeps a persisted main AgentId per workspace — the book the
// daemon reads history under — and a plain resume deliberately keeps whatever
// was persisted, so that a rotated resume handle cannot orphan the records
// filed before the rotation. That rule is right for every OTHER start and
// wrong for exactly this one, and nothing in a resume request distinguishes
// them but this.
//
// EVERY OTHER BRING-UP GOES THROUGH Start AND STAYS A PLAIN RESUME: a
// revival, a restart, a rollout relaunch, a boot bring-up and a cold-gate
// re-open are all the workspace continuing the conversation it is already on.
func (f *Fleet) StartRebound(ctx context.Context, ws ids.WorkspaceID) error {
	return f.start(ctx, ws, true)
}

// start is the one bring-up body. `rebind` is true only for StartRebound.
//
// THE CALLER'S END ENDS A START'S WAITS, NEVER ITS RECORDS. Everything a start
// waits on (an owed worktree, a starting survivor, an adoption, a spawn, a
// vendor-start slot, the shim's own calls) runs on the caller's context, so a
// caller that leaves -- the daemon's exit above all -- ends the start at once.
// The start's reads and writes of the state client are milliseconds of local
// work and run on `settled`, which the caller cannot cancel: a read cut there
// is a decision made on nothing, and a write cut there loses a fact about a
// shim that is already running.
func (f *Fleet) start(ctx context.Context, ws ids.WorkspaceID, rebind bool) error {
	// ONE START PER WORKSPACE AT A TIME, and it is a LOCK rather than the
	// liveness check below because that check is a check-then-act: the session
	// is remembered only after the shim is up, so two starts that overlap both
	// read "not live" and both spawn. The second then reaches the workspace's
	// socket, finds the FIRST one's shim listening behind a lock its
	// StartSession has not taken yet, and attaches to it as an inert survivor
	// — a warning about a race rather than a session.
	//
	// It stopped being hypothetical when the boot's bring-up moved out of the
	// reconciliation and beside the accept loop (internal/boot: BringUp): a
	// relaunch now has Emacs announcing the workspaces it holds while the boot
	// is still starting their sessions, which is two starts of one workspace
	// on two goroutines. The waiter re-reads liveness under the gate and
	// answers the session the winner brought up.
	gate := f.startGate(ws)
	gate.Lock()
	defer gate.Unlock()
	// A WORKSPACE BEING FORGOTTEN STARTS NOTHING, and the start under way
	// can be ended by the forget rather than waited on (FenceStarts).
	ctx, done, err := f.enterStart(ctx, ws)
	if err != nil {
		return err
	}
	defer done()
	settled := context.WithoutCancel(ctx)
	// A DEAD SHIM'S ROW IS RETIRED BEFORE LIVENESS IS JUDGED. The row outlives
	// the process, so a bring-up that read map presence alone answered "already
	// live" for a workspace whose shim was killed out from under the daemon —
	// and a prompt's revival then had nothing to revive.
	f.retireReaped(ws)
	if f.Live(ws) {
		return nil
	}
	// THE WORKSPACE AND ITS LOG ARE RESOLVED BEFORE ANYTHING IS RAISED FOR
	// IT. A workspace whose directory is gone has no log sink and was never
	// bound to the views, so it fails its start here, before its recorded
	// cold gate is raised on views that do not know it (2026-11-21 15:22: a
	// held prompt of a workspace whose worktree was deleted revived it at
	// boot, its recorded gate reached the topbar unbound, and every boot of
	// the daemon panicked).
	record, err := f.deps.DB.Workspace(settled, ws)
	if err != nil {
		return fmt.Errorf("start session for %q: %w", ws, err)
	}
	// A CLOSED WORKSPACE IS NEVER STARTED (bringup.ErrWorkspaceClosed): a
	// kill marks it closed before it stops the session, so a revival that
	// reads the record after the mark refuses here, and one already under
	// way is stood down by the kill's stop. The open verb marks it open
	// before anything starts it.
	if record.Finished {
		err := fmt.Errorf("start session for %q: %w", ws, bringup.ErrWorkspaceClosed)
		f.deps.Log.Global().Info(opBringUp, "refused to start a session in a closed workspace; only the open verb brings it back", dlog.Context{
			"workspace": string(ws), "dir": record.Dir, "cause": err.Error(),
		})
		return err
	}
	// NO SESSION STARTS IN A WORKSPACE THAT OWES ITS WORKTREE
	// (wsm.Workspace.WorktreeOwed): its directory is not made yet, so the
	// start awaits it, bounded, and fails when it could not be made.
	if record.WorktreeOwed() {
		if err := f.deps.OwedWorktrees.Await(ctx, ws); err != nil {
			if cut := startCut(ctx, f.deps.Log.Global().With(dlog.Context{"workspace": string(ws), "dir": record.Dir}), "the workspace's owed worktree", err); cut != nil {
				return fmt.Errorf("start session for %q: %w: %w", ws, ErrWorktreeOwed, cut)
			}
			err = fmt.Errorf("start session for %q: %w: %w", ws, ErrWorktreeOwed, err)
			f.deps.Log.Global().Error(opBringUp, "refused to start a session in a workspace whose owed worktree was not made", dlog.Context{
				"workspace": string(ws), "dir": record.Dir, "owed_at": record.WorktreeOwedAt.UnixNano(), "cause": err.Error(),
			})
			return err
		}
		if record, err = f.deps.DB.Workspace(settled, ws); err != nil {
			return fmt.Errorf("start session for %q: %w", ws, err)
		}
	}
	// A SESSION STARTS ONLY IN A WORKSPACE WHOSE VIEWS ARE BOUND: a lead's
	// directory did not exist when it was registered or when the daemon booted
	// (BindViews binds only a directory that exists), so its session's first
	// footer and topbar records would meet resolvers that do not know where it
	// is. The binding is idempotent, so every start makes it.
	for _, bind := range []struct {
		name string
		set  func(ids.WorkspaceID, string) error
	}{{"footer", f.deps.Footer.SetWorkspaceDir}, {"topbar", f.deps.Topbar.SetWorkspaceDir}} {
		if err := bind.set(ws, record.Dir); err != nil {
			f.deps.Log.Global().Error(opBringUp, "a resolver could not be bound to the directory a session starts in", dlog.Context{
				"workspace": string(ws), "dir": record.Dir, "resolver": bind.name, "cause": err.Error(),
			})
			return fmt.Errorf("start session for %q: bind the %s resolver to %q: %w", ws, bind.name, record.Dir, err)
		}
	}
	log, err := f.deps.Log.Workspace(record.Dir)
	if err != nil {
		return fmt.Errorf("start session for %q: resolve log sink: %w", ws, err)
	}
	log = log.With(dlog.Context{"workspace": string(ws)})
	// A WORKSPACE IN REMOTE CONTROL NEVER PARKS (owner ruling, 2026-11-27): a
	// park an earlier build recorded for it is retired before anything reads
	// its standing, which would otherwise answer parked with remote control
	// on as a broken invariant. The layout-227 repair cannot reach such a
	// park: the predecessor build writes to the store until it exits, and its
	// drain parked a workspace in remote control after the repair ran
	// (2026-11-28 01:09:25, test-suite-duration-metrics).
	if retired, err := f.deps.DB.RetireParkInRemoteControl(settled, ws); err != nil {
		return fmt.Errorf("start session for %q: %w", ws, err)
	} else if retired {
		log.Info(opBringUp, "the start retired the park an earlier build recorded; a workspace in remote control never parks", nil)
	}
	// A RECORDED COLD GATE IS RAISED, NEVER SPAWNED FOR (owner ruling,
	// 2026-10-27: a workspace at its cold gate runs no shim until the user
	// answers it). A rebind points the workspace at another conversation, so
	// the gate it stood on is retired and the start goes on.
	if rebind {
		if err := f.retireRecordedGate(settled, ws, "the workspace was pointed at another conversation"); err != nil {
			return err
		}
	} else if _, isRemote, err := f.deps.Lifecycles.Remote(settled, ws); err != nil {
		return fmt.Errorf("start session for %q: %w", ws, err)
	} else if isRemote {
		// A WORKSPACE IN REMOTE CONTROL HAS NO COLD GATE (owner ruling,
		// 2026-12-19): a gate an earlier build recorded for it is retired, and
		// the start goes on, paying the read if the shim refuses it cold.
		if err := f.retireRecordedGate(settled, ws, "a workspace in remote control has no cold gate; its start pays a cold session's read"); err != nil {
			return err
		}
	} else if raised, err := f.raiseRecordedGate(settled, ws); err != nil || raised {
		return err
	}
	// THE BRING-UP IS UNDER WAY FROM HERE UNTIL THIS START RETURNS, however
	// it ends. A success has connected the link and a failure has stated it
	// dead before the lowering runs, so the row never reads `available` in
	// between for want of either.
	f.deps.BringUps(ws, true)
	defer f.deps.BringUps(ws, false)
	f.markStarting(ws, true)
	defer f.markStarting(ws, false)
	began := f.now()
	err = endedByFence(ctx, ws, f.startUp(ctx, ws, record, log, rebind))
	f.noteStartEnded(ws, err)
	f.observeShimStart(ctx, ws, began, err)
	return err
}

// markStarting raises or lowers the workspace's start-under-way mark.
func (f *Fleet) markStarting(ws ids.WorkspaceID, on bool) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if on {
		f.startsUnderWay[ws] = true
		return
	}
	delete(f.startsUnderWay, ws)
}

// noteStartEnded tells the startup a bring-up's service-level failure. A
// session that came up, a vendor that would not start, a restart that ended
// the vendor run and a stand-down this daemon ordered have each said so (or
// are no failure of Zettel's); every other error is the bring-up failing.
func (f *Fleet) noteStartEnded(ws ids.WorkspaceID, err error) {
	if err == nil || errors.Is(err, ErrShimTaken) {
		return
	}
	var label *startLabel
	if errors.As(err, &label) && (label.vendor || label.network) {
		return
	}
	f.deps.Steps(ws, opentabs.Step{Kind: opentabs.StepFailed, Text: err.Error()})
}

// startUp is start's body, under the start gate, with the bring-up marker
// raised.
func (f *Fleet) startUp(ctx context.Context, ws ids.WorkspaceID, record wsm.Workspace, log dlog.Logger, rebind bool) error {
	began := f.now()
	settled := context.WithoutCancel(ctx) // see start
	// A SELECTED TRANSCRIPT IS A DIFFERENT CONVERSATION: the watcher this
	// start opens replays its first page, and the previous watcher's pointers,
	// which name another book, are forgotten. See opening.go.
	if rebind {
		f.noteTranscriptSelected(ws)
	}

	session, exists, err := f.deps.DB.Session(settled, ws)
	if err != nil {
		log.Error(opBringUp, "could not read the session record", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("start session for %q: read the session record: %w", ws, err)
	}
	if exists && session.Parked() {
		f.deps.Steps(ws, opentabs.Step{Kind: opentabs.StepWaking})
	} else {
		f.deps.Steps(ws, opentabs.Step{Kind: opentabs.StepStartingSession})
	}

	src, err := f.classifySource(settled, log, ws, record.Dir, session, exists)
	if err != nil {
		return refuse(log, "OpenWorkspace", ArmSessionDeleted, err.Error(), false)
	}
	// THE FEED IS TOLD WHERE A FORK'S PAST IS READ FROM at every bring-up, so a
	// restarted daemon pages a fork's inherited past as the first one did.
	if err := f.noteLineage(settled, log, ws); err != nil {
		return err
	}
	// THE REBIND RIDES THE SOURCE, decided by the CALLER rather than the
	// classifier: the classifier reads the durable record, which says which
	// conversation the workspace is on and not whether the user has just
	// changed it. A fresh start carries no resume to mark, so the marker is
	// simply never composed for one.
	src.Rebind = rebind
	// A FRESH START IS A NEW CONVERSATION: its book is new, and the previous
	// watcher's pointers name lines of another one. See forgetPointers.
	if src.Fresh {
		f.forgetPointers(ws)
		// AND ITS BOOK IS EMPTY AS A FACT: no reader's open asks the store for
		// a book that only its first prompt's row will register.
		f.deps.Feed.NoteFreshBook(ws)
	}
	log.Debug(opBringUp, "decided how the session comes up", dlog.Context{
		"fresh": src.Fresh, "vendor_session_id": src.VendorSessionID, "rebind": src.Rebind,
	})
	// THE START IS TIMED FROM HERE ON, now that its kind is known; a record
	// that cannot be read began no start to time.
	timing := f.timing(ws, startKind(src.Fresh, exists && session.Parked()))
	return f.timedStart(ctx, log, ws, record, session, src, timing, began)
}

// timedStart is startUp past its decision of how the session comes up: the
// shim, the vendor start and the watches, each step timed into TIMING, and the
// whole start from BEGAN.
func (f *Fleet) timedStart(
	ctx context.Context,
	log dlog.Logger,
	ws ids.WorkspaceID,
	record wsm.Workspace,
	session wsm.Session,
	src source,
	timing sessionTiming,
	began time.Time,
) (err error) {
	parked := false
	settled := context.WithoutCancel(ctx) // see start
	closeWindow := f.deps.Windows.OpenWindow(restarttiming.SessionStart, string(restarttiming.SessionTotal), sessionWindowBound,
		restarttiming.Watched{Process: restarttiming.ProcessShim, Workspace: ws})
	defer func() {
		closeWindow()
		// A START PARKED AT ITS COLD GATE IS NOT UP, and not failed either:
		// its total is not a session start's.
		if !parked {
			timing.since(restarttiming.SessionTotal, began, err)
		}
	}()

	// THE ACCOUNT ROUTING IS DECIDED AT EVERY START (daemon.md 10a), never
	// inherited from the record: $MULTI_REPO_ROOT can move between boots, and
	// a session resumed under the root it was FILED in rather than the one it
	// now ROUTES to would run the whole conversation against the wrong
	// account. When the two disagree, the vendor transcript is carried into
	// the newly routed root BEFORE the resume is sent — a resume against a
	// root that does not hold the transcript is a resume of nothing.
	configDir := accountRootFor(f.deps.Accounts, record.Dir, session)
	if session.ConfigDir != "" && session.ConfigDir != configDir {
		if err := f.portAcrossAccounts(settled, log, record.Dir, session, configDir, src); err != nil {
			return err
		}
	}
	udsPath := f.deps.SocketPath(ws)

	// THE HOST SESSION IDENTITY IS DECIDED BEFORE THE SPAWN, because the shim
	// is stamped with it (ZETTEL_SESSION_ID, for log correlation) and a
	// stamp cannot be applied after the process is running. A RESUME keeps the
	// identity it was given -- it is the same session -- and a FRESH start
	// mints a new one, because a fresh conversation on one workspace is a new
	// session and Emacs correlates fault windows against exactly this.
	hostSessionID := session.HostSessionID
	if hostSessionID == "" || src.Fresh {
		hostSessionID = wsm.NewHostSessionID()
		log.Debug(opBringUp, "minted the session's host identity", dlog.Context{
			"host_session_id": hostSessionID, "fresh": src.Fresh,
		})
	}
	// THE DAEMON STAMPS THE IDENTITY IT HANDS THE SHIM. The shim is spawned
	// with ZETTEL_SESSION_ID=<hostSessionID>, so every daemon record about
	// this bring-up carries the same zettel_session_id its shim's records
	// do and the two sides of one session join on that field. The stamp is
	// applied to a logger resolved fresh for THIS start, so a rotated identity
	// restamps and nothing carries a previous session's id forward.
	log = stampSession(log, hostSessionID)

	// A START WHOSE CALLER LEFT WHILE IT DECIDED reaches for no shim: a process
	// forked now would only be stopped again.
	if err := startCut(ctx, log, "the start's own decision", ctx.Err()); err != nil {
		return fmt.Errorf("start session for %q: %w", ws, err)
	}

	// A HELD SHIM WITH NO SESSION IS REUSED, never spawned over and never
	// adopted a second time: a failed start left it held exactly so a retry,
	// a revival or the next prompt starts the session on it.
	shimFrom := f.now()
	client, path, err := f.reuseOrBringUp(ctx, log, ws, record.Dir, udsPath, configDir, hostSessionID, src)
	adopted := path == pathAdopted
	if adopted {
		timing = timing.as(restarttiming.SessionAdopted)
	}
	timing.since(restarttiming.SessionShim, shimFrom, err)
	if err != nil {
		return err
	}
	if path == pathHeld {
		hostSessionID = f.heldHostSessionID(ws, hostSessionID)
	}
	// THE HEALTHY ATTACH IS A RECOVERY EDGE. Bring-up gates on the shim's
	// first healthy diagnostics, so reaching here IS the repair of every
	// standing fault whose lifetime ends at a healthy attach: a lost link, a
	// start that failed, an undetermined bounce. A mid-stream redial is NOT
	// this moment: a severing ends there only once an agent watch opens again
	// under the live shim (health.EdgeLinkRestored, the session watcher's).
	f.closeOnEdge(settled, log, ws, health.EdgeHealthyAttach)
	// ZETTEL'S OWN SERVICES SERVE THE WORKSPACE from here, whatever the
	// vendor goes on to do: this is the moment the editor's tab may open.
	f.deps.Steps(ws, opentabs.Step{Kind: opentabs.StepServing})

	// AN ADOPTED SHIM IS ATTACHED TO, NEVER STARTED. The lock probe selected
	// the adopt path precisely because a shim is still alive on this
	// conversation, and a live shim has ALREADY started its one session:
	// shim.v1 answers a second StartSession with `already_started`, so sending
	// one turns a perfectly good mount into a failed rpc. The session facts
	// come from the shim's own re-announcement of SessionStarted on the watch
	// this install opens (landing 7) — the same attach-only path the
	// handover's successor and the boot adoption take.
	if adopted {
		// AN ADOPTED SHIM HAS ALREADY STARTED ITS ONE SESSION -- that is the
		// premise of the whole branch -- so the entry says so, and every
		// session-directed verb may address it.
		if err := f.hold(ctx, log, ws, &live{client: client, hostSessionID: hostSessionID, sessionStarted: true}); err != nil {
			return err
		}
		if err := f.Install(settled, ws, client); err != nil {
			log.Error(opBringUp, "the adopted shim could not be installed", dlog.Context{"cause": err.Error()})
			return fmt.Errorf("start session for %q: install the adopted shim: %w", ws, err)
		}
		// AFTER the install, which rewrote the entry the remember above wrote.
		f.noteSessionStarted(ws)
		log.Info(opBringUp, "attached to a surviving shim without starting a session", dlog.Context{
			"adopted": true, "shim_pid": client.PID(),
		})
		f.deps.SessionsUp(ws)
		f.deps.Steps(ws, opentabs.Step{Kind: opentabs.StepUp})
		return nil
	}

	// A FORK IS MADE BEFORE ITS SESSION RESUMES, on the shim just held, and
	// recorded, so everything below is the plain resume of a conversation that
	// exists. A failure leaves the shim held and the fork owed: the next
	// bring-up makes it.
	if src.Fork != nil {
		forked, err := f.makeFork(ctx, log, ws, client, *src.Fork)
		if err != nil {
			return err
		}
		src = source{VendorSessionID: forked}
		session.VendorSessionID = forked
		if err := f.noteLineage(settled, log, ws); err != nil {
			return err
		}
		// THE FORK'S OWN BOOK IS NEW, AND EMPTY UNTIL ITS FIRST TURN: the
		// feed reads the inherited past from the parent's book below it.
		f.deps.Feed.NoteFreshBook(ws)
	}

	// THE VENDOR-START RUN IS CANCELLABLE BY A RESTART until this start has
	// finished with it.
	runCtx, finishRun := f.beginVendorStart(ctx, ws)
	if !src.Fresh {
		f.deps.Steps(ws, opentabs.Step{Kind: opentabs.StepResuming})
	}
	src = src.withRecord(record)
	started, err := f.startSession(runCtx, log, ws, client, src, session, configDir, timing)
	if errors.Is(err, errSessionAlreadyRunning) {
		finishRun()
		return f.takeRunningSession(settled, log, ws, client)
	}
	if err != nil {
		defer finishRun()
		// A FAILED START KEEPS ITS SHIM HELD, with no session on it, exactly
		// as a cold gate keeps its own: the shim still serves the workspace's
		// book (the feed reads history through it), and a retry, a revival or
		// the next prompt starts the session on it (reuseOrBringUp), while a
		// restart replaces it. Nothing is stopped and nothing is adopted
		// twice: the held entry is what every later bring-up finds first. A
		// shim taken from this start meanwhile (a handover's transfer, a
		// kill) is not this start's to keep.
		if taken := f.shimTakenFrom(ws, client, err); taken != nil {
			return taken
		}
		log.Info(opBringUp, "the failed start's shim stays held with no session; the next start reuses it", dlog.Context{
			"shim_pid": client.PID(), "cause": err.Error(),
		})
		return err
	}
	finishRun()
	if started == nil {
		// The session is parked behind a standing cold gate, which the views
		// draw over whatever the link does: a standing gate is a park to the
		// footer's ladder and no_session to the topbar's indicator, so the
		// stand-down below leaves the gate, never a fault, on every surface.
		//
		// THE PARKED SESSION KEEPS ITS HOST IDENTITY. The gate's answer re-opens
		// through this very entry, and a resume that had to mint a second
		// identity would report a NEW session for a conversation that never
		// ended.
		// AND NO SESSION EXISTS ON THE SHIM. `sessionStarted` stays false, so
		// the idle sweep skips the workspace instead of directing a shim that
		// can only refuse `no_session`, and a teardown stops the process
		// without asking it to end a session it never began.
		if err := f.restate(ws, &live{client: client, hostSessionID: hostSessionID, configDir: configDir}); err != nil {
			return err
		}
		f.publishHost(ws)
		log.Info(opBringUp, "the session is parked at its cold gate", dlog.Context{
			"shim_pid": client.PID(), "host_session_id": hostSessionID,
		})
		f.deps.Steps(ws, opentabs.Step{Kind: opentabs.StepColdGate})
		parked = true
		// AND THE SHIM GOES (owner ruling, 2026-10-27): a gate needs no shim,
		// so it is stood down before this start returns, under its start
		// gate, and the answer spawns the one it resumes through (ResumeCold).
		f.standDownAtGate(ctx, ws)
		return nil
	}

	watchFrom := f.now()
	err = f.sessionUp(ctx, log, ws, client, started, session, configDir, hostSessionID)
	timing.since(restarttiming.SessionWatch, watchFrom, err)
	if err != nil {
		return err
	}
	f.deps.Steps(ws, opentabs.Step{Kind: opentabs.StepUp})
	return nil
}

// sessionUp is EVERYTHING a started session still needs, and it is the ONE
// place that does it: the watcher that opens the session's watches, the facts
// the session record keeps, and the host view's statement that a session now
// exists. Both paths that can produce a SessionStarted run through it — the
// cold start (Fleet.Start) and the remediated re-open an answered cold gate
// performs (Fleet.ResumeCold) — because a second copy is how the re-open came
// to install no watcher and never report live, which refused the very next
// prompt with `no_session`.
func (f *Fleet) sessionUp(
	ctx context.Context,
	log dlog.Logger,
	ws ids.WorkspaceID,
	client shimclient.Client,
	started *conversationv1.SessionStarted,
	previous wsm.Session,
	configDir, hostSessionID string,
) error {
	// A SESSION UP STANDS ON NO GATE: a recorded one is retired, so no later
	// start raises it again. A record that cannot be retired is recorded at
	// ERROR by retireRecordedGate and leaves the session up.
	// The shim RUNS this session whether or not the caller still waits, so what
	// the start owes the state client is written on `settled` (see start).
	settled := context.WithoutCancel(ctx)
	_ = f.retireRecordedGate(settled, ws, "a session came up")
	// The watcher is handed the opening LEVEL: the turn in flight and every
	// live detached item are what it opens its watches for, and nothing else
	// states them.
	//
	// Its context is DETACHED from the caller's: the watch fleet outlives the
	// verb that brought the session up (an OpenWorkspace rpc, a create, the
	// relaunch engine), and every stream it opens -- now and on every redial --
	// is opened against this context. Bound to the request instead, the whole
	// fleet is canceled the instant the rpc answers, and the session is then
	// left with no standing WatchSession and no standing WatchAgent at all.
	// THE SESSION IS REMEMBERED BEFORE ITS WATCHER OPENS. Starting the watcher
	// publishes its opening facts synchronously -- the link among them -- and
	// the host view is recomposed from that edge; a fleet that did not yet
	// know the session would answer "no live facts" for a workspace whose
	// session record already exists, and the host view would be withheld with
	// an invariant violation for a session that is coming up perfectly well.
	if err := f.restate(ws, &live{client: client, hostSessionID: hostSessionID, configDir: configDir, sessionStarted: true}); err != nil {
		return err
	}
	// THE SESSION FACTS ARE DURABLE BEFORE THE WATCH OPENS. The shim
	// re-announces its session on every new watch, and the watcher records
	// the vendor id it states as the resume handle (SetVendorSessionID) --
	// which writes the session row recordFacts creates. Opened first, the
	// watch could land that write before the row existed: "wsm: not found",
	// an ERROR for a session coming up perfectly well (integration
	// TestABlockedHookDrawsACard under load, 2026-10-03). A failure to record
	// is still returned, after the watch opens, so the session it started
	// stays watched and usable.
	factsErr := f.recordFacts(settled, log, ws, previous, started, configDir, hostSessionID, client.PID())
	watcher, err := f.startWatcher(ctx, log, ws, client, sessionwatcher.Session{Started: started})
	if err != nil {
		log.Error(opBringUp, "could not start the session watcher", dlog.Context{"cause": err.Error()})
		return errors.Join(fmt.Errorf("start session for %q: start the watcher: %w", ws, err), factsErr)
	}
	if err := f.restate(ws, &live{client: client, watcher: watcher, hostSessionID: hostSessionID, configDir: configDir, sessionStarted: true}); err != nil {
		// THE WATCHER OPENED FOR A SHIM THIS START NO LONGER HOLDS: it watches
		// for nobody, so it is closed rather than left streaming.
		f.closeDisplaced(ws, watcher, "the shim was taken from the start that opened this watcher")
		return err
	}
	if factsErr != nil {
		return factsErr
	}
	// A NEW SHIM STARTS AT THE ROOT'S LEVEL, while the reader picked another
	// for the rest of the session: put it back before the session is called
	// up. An ADOPTED shim never comes through here; it kept its level.
	f.reapplyEffort(ctx, log, ws, client)
	log.Info(opBringUp, "the session is up", dlog.Context{
		"adopted": false, "vendor_session_id": started.GetVendorSessionId(), "shim_pid": client.PID(),
	})
	// A SESSION NOW EXISTS where none did: the host view's whole session arm
	// changed, and nothing the server can see says so.
	f.publishHost(ws)
	f.deps.SessionsUp(ws)
	// A NEW SHIM STARTS WITH NO BRIDGE, while the workspace's mode may be on:
	// put it in remote control. AFTER the session is called up, so a held
	// prompt is never kept waiting on claude.ai's bridge; an ADOPTED shim
	// never comes through here, and kept its bridge (remotecontrol.go).
	f.reapplyRemoteControl(ctx, log, ws, client)
	return nil
}

// ResumeCold re-opens a session parked behind a standing cold gate, carrying
// the remediation the user chose, and completes the SAME bring-up the cold
// start performs. It is what an answered cold gate spends: daemon.md's "The
// daemon reopens naming a remediation — pay | clear | compact — chosen by the
// user (AnswerColdGate)".
//
// The shim it re-opens through is the one the park left serving: a parked
// session's client stays up precisely so the answer has somewhere to go, and a
// workspace with no live client has no gate to answer.
//
// THE FACTS ARE RE-DERIVED, never carried over from the refused attempt: the
// account routing is decided at every start (daemon.md 10a) and the record is
// what the resume must be filed against, so both are read here exactly as
// Fleet.Start reads them.
func (f *Fleet) ResumeCold(ctx context.Context, ws ids.WorkspaceID, resume ColdResume) error {
	began := f.now()
	// THE CAUSE RIDES THE BRING-UP ITSELF, not only its count: the session's
	// record says it came up for the work the answer resumes
	// (recordFacts, wsm.Session.WorkBroughtUpAt), so nothing parks it before
	// that work's turn closes.
	ctx = shimlife.WithStart(ctx, shimlife.StartColdGateAnswer)
	err := f.resumeCold(ctx, ws, resume)
	f.observeShimStart(ctx, ws, began, err)
	return err
}

// resumeCold is ResumeCold's body; ResumeCold counts it as a shim start.
func (f *Fleet) resumeCold(ctx context.Context, ws ids.WorkspaceID, resume ColdResume) error {
	record, err := f.deps.DB.Workspace(ctx, ws)
	if err != nil {
		return fmt.Errorf("re-open session for %q: %w", ws, err)
	}
	log, err := f.deps.Log.Workspace(record.Dir)
	if err != nil {
		return fmt.Errorf("re-open session for %q: resolve log sink: %w", ws, err)
	}
	log = log.With(dlog.Context{"workspace": string(ws)})

	previous, _, err := f.deps.DB.Session(ctx, ws)
	if err != nil {
		log.Error(opColdGate, "could not read the session record", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("re-open session for %q: read the session record: %w", ws, err)
	}

	// ONLY A GATE STANDING ON THIS CONVERSATION IS RE-OPENED, its answer taken
	// or not: with none there is nothing parked, and no shim is spawned.
	f.mu.RLock()
	gate, gated := f.coldGates[ws]
	f.mu.RUnlock()
	if !gated || gate.served.VendorSessionID != resume.VendorSessionID {
		return refuse(log, "AnswerColdGate", ArmNoSession,
			fmt.Sprintf("no cold gate stands on workspace %q's conversation %q to re-open", ws, resume.VendorSessionID), false)
	}
	// THE GATE RUNS NO SHIM, SO THE ANSWER SPAWNS THE ONE IT RESUMES THROUGH
	// (owner ruling, 2026-10-27). A shim still held at the gate -- its
	// stand-down not yet run -- is used as it is.
	session, err := f.heldForAnswer(ctx, log, ws, record, previous, resume)
	if err != nil {
		return err
	}

	return f.resumeThrough(ctx, log, ws, session, record, previous, resume)
}

// resumeThrough re-opens WS's conversation on SESSION, a shim held with no
// session, carrying RESUME's remediation, and completes the SAME bring-up the
// cold start performs. It is the body both an answered cold gate (resumeCold)
// and (until 2026-12-19) a remote-control session's automatic compaction
// ran.
func (f *Fleet) resumeThrough(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, session *live, record wsm.Workspace, previous wsm.Session, resume ColdResume) error {
	// THE PARK'S HOST IDENTITY IS KEPT. The remediated re-open resumes the same
	// conversation the refused attempt named, so it is the same session and
	// Emacs correlates its fault windows against exactly this id.
	hostSessionID := session.hostSessionID
	if hostSessionID == "" {
		hostSessionID = previous.HostSessionID
	}
	if hostSessionID == "" {
		hostSessionID = wsm.NewHostSessionID()
	}
	log = stampSession(log, hostSessionID)

	// THE PHASES ARE WATCHED BEFORE THE SHIM IS DIALED, and that ordering is
	// the whole point: the compaction runs INSIDE StartSession, so a watch
	// opened after the call would subscribe to a fan-out that had already sent
	// every frame it was going to send. The stream is closed the moment
	// StartSession answers, whichever way it answered.
	configDir := accountRootFor(f.deps.Accounts, record.Dir, previous)
	// THE ANSWER IS DURABLE BEFORE THE SHIM IS ASKED, so no bring-up after
	// this one can ask the user to pay for the same read again
	// (recordColdAnswer).
	if err := f.recordColdAnswer(ctx, log, ws, resume); err != nil {
		return err
	}
	stopPhases := f.relayCompactionPhases(ctx, log, ws, session.client, resume.OnPhase)
	runCtx, finishRun := f.beginVendorStart(ctx, ws)
	started, err := f.startSession(runCtx, log, ws, session.client, source{
		VendorSessionID: resume.VendorSessionID,
		ColdRemediation: resume.Remediation,
	}.withRecord(record), previous, configDir, f.timing(ws, restarttiming.SessionColdAnswer))
	finishRun()
	stopPhases()
	if err != nil {
		// A RE-OPEN WHOSE SHIM THE HANDOVER TOOK serves nothing, and says
		// so as the cold start's bring-up does (shimTakenFrom), so the
		// gate's answer reads it as abandoned rather than failed.
		if taken := f.shimTakenFrom(ws, session.client, err); taken != nil {
			return taken
		}
		return err
	}
	if started == nil {
		// THE SHIM REFUSED THE REMEDIATED RESUME AS COLD AGAIN. startSession has
		// already raised a fresh gate from that refusal, so the session is parked
		// once more rather than up — and saying so is what keeps the caller from
		// reporting a re-opened session that does not exist.
		return refuse(log, "AnswerColdGate", ArmNoSession,
			fmt.Sprintf("the shim refused the remediated resume of %q as cold again", ws), false)
	}
	return f.sessionUp(ctx, log, ws, session.client, started, previous, configDir, hostSessionID)
}

// relayCompactionPhases opens a WatchSession on the parked shim for the
// duration of one remediated re-open and hands every compaction phase it
// carries to `onPhase`, recording each one.
//
// GROUNDED (owner's report, 2026-09-14). The gate's `compact` remediation
// compacted a 101.6k-token conversation with the daemon writing exactly one
// record — at the very end — and the footer saying nothing at all for the
// whole of it. Every phase is now one INFO record and one footer line.
//
// IT IS ADDITIVE AND IT NEVER FAILS THE RE-OPEN. A watch that will not open,
// or a stream that ends early, costs the re-open its narration and nothing
// else: the session bring-up is the act, and refusing to bring a session up
// because its commentary was unavailable would be a worse failure than the
// silence this exists to end. The returned func closes the watch and JOINS the
// reader, so nothing is still writing to the footer after the verb returns.
func (f *Fleet) relayCompactionPhases(
	ctx context.Context,
	log dlog.Logger,
	ws ids.WorkspaceID,
	client shimclient.Client,
	onPhase func(*conversationv1.SessionCompactionProgress),
) func() {
	if onPhase == nil {
		return func() {}
	}
	watchCtx, cancel := context.WithCancel(context.WithoutCancel(ctx))
	stream, err := client.WatchSession(watchCtx)
	if err != nil {
		cancel()
		log.Warn(opColdGate, "the remediated re-open runs without its compaction phases: the watch would not open",
			dlog.Context{"cause": err.Error()})
		return func() {}
	}
	done := make(chan struct{})
	inflight.Standing(func() {
		defer close(done)
		for {
			frame, err := stream.Recv()
			if err != nil {
				// The ordinary end is this relay's own cancel when the re-open
				// answers, which is not news.
				if watchCtx.Err() == nil {
					log.Info(opColdGate, "the compaction phase stream ended before the re-open did",
						dlog.Context{"cause": err.Error()})
				}
				return
			}
			progress := frame.GetUpdate().GetCompactionProgress()
			if progress == nil {
				continue
			}
			log.Info(opColdGate, "the cold gate's compaction reported a phase", dlog.Context{
				"workspace":     string(ws),
				"phase":         progress.GetPhase().String(),
				"tokens_before": progress.GetTokensBefore(),
				"tokens_after":  progress.GetTokensAfter(),
				"error":         progress.GetError(),
			})
			onPhase(progress)
		}
	})
	return func() {
		// BOTH, IN THIS ORDER. The cancel ends the request the stream was
		// opened under; the Close ends the stream from this side, which is
		// what unblocks a Recv that is already parked on a frame that will
		// never come. Either alone has left the reader goroutine parked.
		cancel()
		stream.Close()
		<-done
	}
}

// bringUpPath is WHICH of the three ways a client came up, and it is a
// distinct answer from "was it adopted" because the caller has to act on the
// third one. A shim THIS bring-up spawned is this daemon's to stop when the
// start that follows fails: an error returned before the client is remembered
// leaves nothing else holding it, and the shim keeps serving the workspace
// socket for the next bring-up to find.
type bringUpPath int

const (
	// pathNone is no client at all: the bring-up refused or failed.
	pathNone bringUpPath = iota
	// pathSpawned is a shim THIS bring-up started.
	pathSpawned
	// pathAdopted is a surviving shim that holds the workspace lock, and
	// therefore already has its one session.
	pathAdopted
	// pathInert is a surviving shim that is LISTENING while holding no lock:
	// it has no session yet, so it is attached to and then started.
	pathInert
	// pathHeld is a shim this fleet already holds with no session on it (a
	// failed start's): it is started, never probed, spawned over or adopted.
	pathHeld
)

// errSessionAlreadyRunning is a StartSession the shim answered
// `already_started`: the session runs, and the start takes it.
var errSessionAlreadyRunning = errors.New("workspace: the shim already runs its session")

// takeRunningSession takes the session a held shim already runs, which a
// start learned of only from the shim's `already_started` answer: the entry
// records it running, and a shim not yet watched has its watches opened,
// attach-only, exactly as an adoption's are. It is a session up, not a failed
// start.
func (f *Fleet) takeRunningSession(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, client shimclient.Client) error {
	if !f.noteSessionRunningOn(ws, client) {
		return fmt.Errorf("start session for %q: %w", ws, ErrShimTaken)
	}
	f.mu.RLock()
	watched := f.sessions[ws] != nil && f.sessions[ws].watcher != nil
	f.mu.RUnlock()
	if !watched {
		openAtAttach, err := f.openTurns(ctx, ws)
		if err != nil {
			return fmt.Errorf("start session for %q: %w", ws, err)
		}
		if err := f.watchInstalled(ctx, ws, client, openAtAttach); err != nil {
			return err
		}
	}
	log.Info(opBringUp, "the held shim already runs its session; the start takes it rather than starting one", dlog.Context{
		"shim_pid": client.PID(), "watched_already": watched,
	})
	f.publishHost(ws)
	f.deps.SessionsUp(ws)
	f.deps.Steps(ws, opentabs.Step{Kind: opentabs.StepUp})
	return nil
}

// noteSessionRunningOn records that CLIENT's shim runs a session, when the
// workspace's entry still holds CLIENT, and answers whether it does.
func (f *Fleet) noteSessionRunningOn(ws ids.WorkspaceID, client shimclient.Client) bool {
	f.mu.Lock()
	session, ok := f.sessions[ws]
	if !ok || session.client != client {
		f.mu.Unlock()
		return false
	}
	was := session.sessionStarted
	session.sessionStarted, session.sessionAbsent, session.freshStart = true, false, false
	f.mu.Unlock()
	if !was {
		f.logTransition(ws, "session_started", false, true, dlog.Context{"shim_pid": client.PID()})
	}
	return true
}

// reuseOrBringUp answers the shim a start starts its session on: the one the
// fleet holds with no session (pathHeld), else a shim bringUpClient spawns or
// attaches to. A spawned or attached inert shim is HELD from this moment, with
// no session, before StartSession is asked: every shim the fleet brings up is
// recorded the moment it exists, so a handover sees it and a failed start
// leaves it held rather than untracked. An ADOPTED shim's entry is the
// caller's to write: it already runs its session.
func (f *Fleet) reuseOrBringUp(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, dir, udsPath, configDir, hostSessionID string, src source) (shimclient.Client, bringUpPath, error) {
	if held, ok := f.idleHeld(ws); ok {
		if held.configDir == "" || held.configDir == configDir {
			log.Info(opBringUp, "a shim is held with no session; starting the session on it", dlog.Context{
				"shim_pid": held.client.PID(), "config_dir": configDir, "fresh": src.Fresh,
			})
			// WHETHER IT IS A HISTORY SOURCE follows THIS start's source: a
			// resume's shim reads the book it resumes, a fresh one's does not.
			held.freshStart, held.sessionAbsent = src.Fresh, true
			if err := f.restate(ws, held); err != nil {
				return nil, pathNone, err
			}
			if !src.Fresh {
				f.deps.Feed.SourceUp(ws)
			}
			return held.client, pathHeld, nil
		}
		// THE ACCOUNT ROUTING MOVED since the held shim was spawned: it runs
		// the other account, so it is replaced rather than reused.
		log.Info(opBringUp, "the held shim with no session runs another account's root; replacing it", dlog.Context{
			"shim_pid": held.client.PID(), "held_config_dir": held.configDir, "config_dir": configDir,
		})
		if err := f.Stop(shimlife.WithStandDown(ctx, shimlife.StandDownReplaced), ws, true); err != nil {
			log.Error(opBringUp, "the held shim of another account's root could not be stopped", dlog.Context{"cause": err.Error()})
			return nil, pathNone, fmt.Errorf("start session for %q: stop the held shim of another root: %w", ws, err)
		}
	}
	client, path, err := f.bringUpClient(ctx, log, ws, dir, udsPath, configDir, hostSessionID, src)
	if err != nil {
		return nil, pathNone, err
	}
	if path == pathSpawned || path == pathInert {
		heldConfigDir := ""
		if path == pathSpawned {
			heldConfigDir = configDir
		}
		if err := f.hold(ctx, log, ws, &live{client: client, hostSessionID: hostSessionID, configDir: heldConfigDir, sessionAbsent: true, freshStart: src.Fresh}); err != nil {
			return nil, pathNone, err
		}
	}
	return client, path, nil
}

// heldHostSessionID answers the identity of the held shim a start reuses: it
// was stamped with it at its spawn, and the session it now starts is that
// shim's. FALLBACK is the start's own, for an entry that names none.
func (f *Fleet) heldHostSessionID(ws ids.WorkspaceID, fallback string) string {
	f.mu.RLock()
	defer f.mu.RUnlock()
	if session, ok := f.sessions[ws]; ok && session.hostSessionID != "" {
		return session.hostSessionID
	}
	return fallback
}

// bringUpClient probes the workspace lock and either ADOPTS the surviving shim
// that holds it or SPAWNS a new one. A probe that could not tell is never read
// as free: spawning a second shim onto one conversation is the failure the lock
// exists to prevent.
// servedByElder answers the older daemon still serving WS, empty when none
// does: its serving row names another instance whose life lock is held.
func (f *Fleet) servedByElder(ctx context.Context, ws ids.WorkspaceID) (ids.InstanceID, error) {
	if f.deps.InstanceRunning == nil {
		return "", nil
	}
	owner, err := f.deps.DB.Serving(ctx, ws)
	if err != nil {
		return "", err
	}
	if owner == nil || *owner == "" || *owner == f.deps.Instance {
		return "", nil
	}
	running, err := f.deps.InstanceRunning(*owner)
	if err != nil || !running {
		return "", err
	}
	return *owner, nil
}

func (f *Fleet) bringUpClient(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, dir, udsPath, configDir, hostSessionID string, src source) (shimclient.Client, bringUpPath, error) {
	// A DEPARTING DAEMON BRINGS NOTHING UP, and it says so BEFORE it probes or
	// spawns. The supervisor already refuses the spawn -- that is the latch's
	// backstop and it stays -- but reaching the refusal that way costs a
	// wasted fork attempt and, worse, three loud records for a state the
	// daemon decided on purpose: measured at realtest 2026-09-13T18:32:16 as
	// `daemon.shimclient.spawn` WARN, `daemon.workspace.bring_up` ERROR "the
	// shim did not come up" and `daemon.workspace.register` ERROR, plus a
	// `shim_start_failed` FAULT and a footer failure line, all for an
	// announcement that arrived while the daemon was leaving.
	//
	// IT IS A REFUSAL, NOT A FAILURE, so it is recorded at INFO through the
	// package's typed-refusal path and opens no workspace fault: nothing is
	// wrong with this workspace, and the next daemon revives it. The arm is
	// `spawn_failed`, which is the arm the caller already read for this state
	// and the only landed one that fits; the error additionally wraps
	// shimclient.ErrStandingDown so the register can tell the departure from a
	// shim that genuinely would not come up.
	if f.deps.Supervisor.StandingDown() {
		log.Info(opBringUp, "no shim is brought up: this daemon is standing down", dlog.Context{
			"workspace": string(ws), "socket": udsPath,
		})
		return nil, pathNone, fmt.Errorf("%w: %w", shimclient.ErrStandingDown,
			refuse(log, "OpenWorkspace", ArmSpawnFailed, shimclient.ErrStandingDown.Error(), false))
	}
	// A DAEMON BRINGS UP ONLY WHAT IT SERVES (2026-10-30 17:49:27: the
	// outgoing daemon of a long handover took a prompt for a workspace its
	// SUCCESSOR had created, revived it, and adopted the successor's shim).
	// A workspace transferred away, or outside the served set a handover
	// fixed, is the successor's: its lock and socket are not this daemon's to
	// probe, adopt or spawn on.
	settled := context.WithoutCancel(ctx) // see start
	standing, err := f.deps.Standing(settled, ws)
	if err != nil {
		log.Error(opBringUp, "could not read the serving standing; nothing is brought up", dlog.Context{
			"workspace": string(ws), "cause": err.Error(),
		})
		return nil, pathNone, fmt.Errorf("start session for %q: serving standing: %w", ws, err)
	}
	if standing == StandingTransferringAway {
		log.Info(opBringUp, "no shim is brought up: the workspace is the successor's, not this daemon's", dlog.Context{
			"workspace": string(ws), "socket": udsPath, "standing": "transferring_away",
		})
		return nil, pathNone, refuse(log, "OpenWorkspace", ArmTransferringAway,
			fmt.Sprintf("workspace %q is served by the successor daemon", ws), false)
	}
	// A WORKSPACE AN OLDER DAEMON STILL SERVES IS NEVER TAKEN FROM IT
	// (docs/investigations/2026-11-16-several-daemons-plan.md). An older
	// daemon keeps the workspaces busy at its handover until each is free to
	// move, and its serving row names it while it does; one that moves a
	// workspace releases the row first. So a row naming another instance
	// whose life lock is held is a live shim of a live daemon, which a boot
	// that found the boot claim free (the newest daemon died) would otherwise
	// adopt as an orphan and drive beside its owner.
	if elder, err := f.servedByElder(settled, ws); err != nil {
		log.Error(opBringUp, "could not read whether an older daemon still serves the workspace; nothing is brought up", dlog.Context{
			"workspace": string(ws), "cause": err.Error(),
		})
		return nil, pathNone, fmt.Errorf("start session for %q: elder standing: %w", ws, err)
	} else if elder != "" {
		log.Info(opBringUp, "no shim is brought up: an older daemon still serves the workspace, and it moves it here once it is free", dlog.Context{
			"workspace": string(ws), "socket": udsPath, "elder": string(elder),
		})
		return nil, pathNone, refuse(log, "OpenWorkspace", ArmNotYetAdopted,
			fmt.Sprintf("workspace %q is still served by the older daemon %s", ws, elder), false)
	}
	lockPath := f.deps.LockDir
	state, err := f.probe(lockPath, dir)
	// THE SOCKET IS THE SECOND KERNEL FACT. The lock says whether this
	// conversation is OWNED; only the socket says whether its owner is
	// REACHABLE, and a bring-up that spawned on the lock alone put a second
	// shim onto a path the survivor still held — the newcomer could not bind
	// and died, this daemon dialed the path and reached the SURVIVOR, and the
	// answer was StartSession{already_started} over a turn already running.
	//
	// THE PATH IS THE SHIM'S CURRENT GENERATION, not the layout's base name,
	// for the reason boot's adopt states: a relaunch moves the workspace's
	// shim onto `<base>.nN.sock` and the counter that minted N lives in the
	// fleet's MEMORY, so a bring-up after a daemon restart dialed a path the
	// survivor has not held since the relaunch while its lock still read HELD.
	// Boot resolved this with shimsocket.NewestLive and the fleet did not,
	// which is one probe disagreeing with the other about the same shim.
	socketPath, socket, socketErr := shimsocket.NewestLive(f.socketProbe, udsPath)
	// THE BRANCH CHOICE IS RECORDED WITH BOTH KERNEL FACTS ON IT. Which path a
	// bring-up took, and why, was reconstructible only from DEBUG records that
	// never reach a deployed log — so an adoption that dialed a socket nobody
	// was listening on read, on disk, as an unexplained ten-second failure.
	log.Info(opBringUp, "probed the two kernel facts the bring-up branches on", dlog.Context{
		"lock_dir": lockPath, "lock_state": state.String(),
		"socket": socketPath, "socket_state": socket.String(),
		"socket_base": udsPath,
	})
	// A LISTENER IS NOT A SESSION. The shim takes its two conversation locks
	// INSIDE StartSession (shim.md), so an INERT shim — spawned, serving, no
	// session — is listening while holding NEITHER lock. That is exactly the
	// shim left behind by a StartSession that REFUSED (vendor_start_failed
	// rolls the locks back and the process keeps serving), and the rollout's
	// prelaunched shim. Such a survivor is ATTACHED TO rather than spawned
	// over — a second shim could not bind the path anyway — but it is then
	// STARTED, because nothing on this conversation has a session yet. Only a
	// HELD lock says the conversation is already owned and must not be
	// started a second time.
	//
	// IT IS NOT AN ANOMALY, AND IT IS NOT A WARNING. The shim takes its locks
	// INSIDE StartSession, so free-and-listening is what an inert shim looks
	// like BY CONTRACT -- and recording it as a disagreement between two
	// kernel facts states something untrue. The BOOT's own copy of this exact
	// branch already says so at INFO ("a shim is listening with no session of
	// its own; adopting the inert survivor", internal/boot/sequence.go), and
	// `TestAnInertSurvivorIsNotWarnedAbout` pins the level there; one
	// condition recorded at two levels by two callers is the drift, not the
	// state.
	//
	// IT IS NOT THE PHANTOM-SHIM CLASS EITHER, and the lock is what tells
	// them apart. A phantom is a shim that OUTLIVED a lock it had taken; this
	// is a shim that never took one, because its StartSession refused and
	// rolled them back. The realtest's own occurrence (2026-09-13T18:18:41)
	// followed a `vendor_start_failed` on the very shim being adopted, one
	// bring-up earlier -- the designed recovery, working.
	inert := false
	if state == sessionlock.StateFree && socket == shimsocket.StateLive {
		log.Info(opBringUp, "the workspace lock reads free but a shim is listening; attaching to the inert survivor and starting its session",
			dlog.Context{"lock": lockPath, "socket": socketPath, "lock_state": state.String()})
		inert = true
	}
	// A SOCKET THAT COULD NOT BE PROBED IS NEVER SPAWNED ONTO, for the same
	// reason an unreadable lock is never read as free.
	if state == sessionlock.StateFree && socket == shimsocket.StateUndetermined {
		log.Error(opBringUp, "the shim socket probe could not tell", dlog.Context{
			"socket": socketPath, "cause": errText(socketErr),
		})
		return nil, pathNone, fmt.Errorf("start session for %q: the shim socket at %q could not be probed: %w", ws, socketPath, socketErr)
	}
	// A PREDECESSOR'S SHIM MAY BE STILL STARTING. A free lock and an absent
	// socket are also what a shim spawned moments ago looks like: it takes its
	// conversation locks inside StartSession and its socket is bound by Node
	// tens of milliseconds after the fork. The registry's recorded spawn pid
	// is the only witness, and it is consulted BEFORE the spawn branch below
	// concludes there is nothing here. See startingshim.
	if !inert && state == sessionlock.StateFree {
		announced, path, err := f.awaitStartingSurvivor(ctx, log, ws, udsPath)
		if cut := startCut(ctx, log, "a starting survivor's announcement", err); cut != nil {
			return nil, pathNone, fmt.Errorf("start session for %q: %w", ws, cut)
		}
		if err != nil {
			f.noteStartFailed(ctx, log, ws, err)
			return nil, pathNone, err
		}
		if announced {
			socketPath, socket, inert = path, shimsocket.StateLive, true
		}
	}
	if inert {
		if err := f.refuseAdoptingOurOwnSpawn(ctx, log, ws, socketPath, "inert_survivor"); err != nil {
			return nil, pathNone, err
		}
		client, err := f.adoptBounded(ctx, log, ws, dir, socketPath, "inert_survivor")
		if cut := startCut(ctx, log, "an inert survivor's adoption", err); cut != nil {
			return nil, pathNone, fmt.Errorf("start session for %q: adopt: %w", ws, cut)
		}
		if err != nil {
			log.Error(opBringUp, "could not attach to the inert survivor", dlog.Context{"cause": err.Error()})
			f.noteStartFailed(ctx, log, ws, err)
			return nil, pathNone, fmt.Errorf("start session for %q: adopt: %w", ws, err)
		}
		return client, pathInert, nil
	}
	// A HELD LOCK WITH NOTHING LISTENING IS, FIRST, AN OWNER GOING AWAY. A
	// shim that has just died leaves its socket behind before its lock holder
	// (shim-lock, a child that releases on its stdin's EOF) has finished
	// exiting: for that window the lock reads held over a stale socket. A
	// revival that refused in it -- two ERRORs, "the lock's owner is
	// unreachable" -- refused a workspace about to be free (e2e
	// TestASessionlessWorkspaceHandedOverDrawsItsFeedWithNoPrompt under load,
	// 2026-10-03). So the bring-up waits, bounded, for the lock to go; one
	// that never goes is the unreachable owner below.
	if state == sessionlock.StateHeld && (socket == shimsocket.StateAbsent || socket == shimsocket.StateStale) {
		state, err = f.awaitLockReleased(ctx, log, lockPath, dir)
		if cut := startCut(ctx, log, "the workspace lock's release", err); cut != nil {
			return nil, pathNone, fmt.Errorf("start session for %q: %w", ws, cut)
		}
		if state == sessionlock.StateFree {
			socketPath, socket, socketErr = shimsocket.NewestLive(f.socketProbe, udsPath)
			if socket == shimsocket.StateLive || socket == shimsocket.StateUndetermined {
				// A LISTENER APPEARED while the lock went: the kernel facts
				// moved under the wait, so the bring-up is decided again
				// from the start rather than spawned onto a live path.
				log.Info(opBringUp, "a shim began listening while the workspace lock was released; deciding the bring-up again", dlog.Context{
					"socket": socketPath, "socket_state": socket.String(), "cause": errText(socketErr),
				})
				return f.bringUpClient(ctx, log, ws, dir, udsPath, configDir, hostSessionID, src)
			}
		}
	}
	switch state {
	case sessionlock.StateHeld:
		// A HELD LOCK WITH NO LISTENER IS NOT AN ADOPTABLE SHIM. The lock is
		// keyed by the workspace DIRECTORY and the socket by the workspace ID,
		// so a shim left running for a registry row that has since been
		// forgotten keeps holding the directory's lock while the id's socket
		// never existed — and the daemon then spent the whole adoption bound
		// dialing a path nothing was ever bound to, once per prompt. Every
		// generation on disk has already been probed above, so "none is live"
		// is the whole kernel truth: the owner is UNREACHABLE, which is a
		// different sentence from "the shim refused", and dialing it cannot
		// make it true. Spawning is not the alternative — the lock is what
		// forbids a second shim on one conversation, and the survivor's own
		// StartSession would answer `conversation_owned` — so this refuses,
		// loudly and at once, naming both facts.
		if socket == shimsocket.StateAbsent || socket == shimsocket.StateStale {
			unreachable := fmt.Errorf(
				"start session for %q: the workspace lock at %q reads held but no shim is listening at %q (socket %s): the lock's owner is unreachable",
				ws, lockPath, socketPath, socket.String())
			log.Error(opBringUp, "the workspace lock is held but no shim is listening; there is nothing to adopt", dlog.Context{
				"lock_dir": lockPath, "lock_state": state.String(),
				"socket": socketPath, "socket_state": socket.String(),
			})
			f.noteStartFailed(ctx, log, ws, unreachable)
			return nil, pathNone, unreachable
		}
		log.Info(opBringUp, "a surviving shim holds the workspace lock; adopting it", dlog.Context{
			"lock_dir": lockPath, "socket": socketPath, "socket_state": socket.String(),
		})
		if err := f.refuseAdoptingOurOwnSpawn(ctx, log, ws, socketPath, "lock_held"); err != nil {
			return nil, pathNone, err
		}
		client, err := f.adoptBounded(ctx, log, ws, dir, socketPath, "lock_held")
		if cut := startCut(ctx, log, "a surviving shim's adoption", err); cut != nil {
			return nil, pathNone, fmt.Errorf("start session for %q: adopt: %w", ws, cut)
		}
		if err != nil {
			log.Error(opBringUp, "could not adopt the surviving shim", dlog.Context{"cause": err.Error()})
			// A FAILED ADOPTION IS A WORKSPACE FAULT, exactly as a failed spawn
			// is. It was not: an adoption that never landed opened no fault and
			// stated no dead link, so the footer showed nothing at all while
			// the queue dropped the prompt that was waiting on it.
			f.noteStartFailed(ctx, log, ws, err)
			return nil, pathNone, fmt.Errorf("start session for %q: adopt: %w", ws, err)
		}
		return client, pathAdopted, nil
	case sessionlock.StateFree:
		// THE CLASSIFIER ALREADY SETTLED FRESH-VERSUS-RESUME, transcript and
		// all, before this probe ran: a resume reaching here names a
		// transcript that was found, and a recorded conversation with none
		// comes up FRESH with its own fault rather than being refused. There
		// is nothing left for a spawn-side guard to test.
		log.Info(opBringUp, "the workspace lock is free; spawning a shim", dlog.Context{
			"lock_dir": lockPath, "socket": udsPath, "socket_state": socket.String(),
		})
		// A DEAD SHIM'S SOCKET FILE OUTLIVES IT: an AF_UNIX path is not
		// reclaimed on process death the way a flock is, so the spawn's bind
		// would fail for a reason that no longer exists. Clearing re-probes
		// before it unlinks, so a listener that appeared in the meantime is
		// refused rather than stranded, and a clear that fails refuses the
		// spawn LOUDLY instead of handing the shim a path it cannot bind.
		if clearErr := shimsocket.ClearStale(log, udsPath); clearErr != nil {
			log.Error(opBringUp, "the shim socket path could not be cleared for a spawn", dlog.Context{
				"socket": udsPath, "cause": clearErr.Error(),
			})
			f.noteStartFailed(ctx, log, ws, clearErr)
			return nil, pathNone, refuse(log, "OpenWorkspace", ArmSpawnFailed, clearErr.Error(), false)
		}
		sink, err := f.deps.Log.ShimSink(dir)
		if err != nil {
			log.Error(opBringUp, "could not borrow the shim log sink", dlog.Context{"cause": err.Error()})
			return nil, pathNone, fmt.Errorf("start session for %q: shim log sink: %w", ws, err)
		}
		// THE BUNDLE IS HELD FROM THE HASH TO THE SHIM'S ANSWER: the build the
		// spawn states is the bytes node runs.
		build, release, err := f.deps.ShimBundle.Hold()
		if err != nil {
			log.Error(opBringUp, "the installed shim bundle's build is unresolvable; no shim is spawned", dlog.Context{"cause": err.Error()})
			f.noteStartFailed(ctx, log, ws, err)
			return nil, pathNone, refuse(log, "OpenWorkspace", ArmSpawnFailed, err.Error(), false)
		}
		client, err := f.spawnRecorded(ctx, log, ws, shimclient.Spec{
			WorkspaceID:     ws,
			WorkspaceDir:    dir,
			UDSPath:         udsPath,
			StoreSocket:     f.deps.StoreSocket,
			ConfigDir:       configDir,
			SessionID:       hostSessionID,
			ShimBuildSHA:    build,
			NodeBin:         f.deps.NodeBin,
			MainJS:          f.deps.MainJS,
			Fake:            f.deps.Fake,
			LogSink:         sink.File(),
			LogWarningsSink: sink.WarningsFile(),
			ForbidVendor:    f.deps.ForbidVendor,
			// THE SPAWN IS DURABLE FROM THE FORK (spawnRecorded). Spawn blocks
			// until the shim has bound and answered; a daemon killed inside
			// that window leaves a shim its successor cannot tell from no
			// shim at all.
		})
		release()
		if errors.Is(err, shimclient.ErrStandingDown) {
			// THE SUPERVISOR BEGAN STANDING DOWN between the check above and
			// this spawn: the supervisor's own refusal is the authoritative
			// answer, and it is the same refusal, recorded the same way.
			log.Info(opBringUp, "no shim is brought up: this daemon began standing down as the spawn was asked", dlog.Context{
				"workspace": string(ws), "socket": udsPath,
			})
			return nil, pathNone, fmt.Errorf("%w: %w", shimclient.ErrStandingDown,
				refuse(log, "OpenWorkspace", ArmSpawnFailed, shimclient.ErrStandingDown.Error(), false))
		}
		if err != nil && errors.Is(err, context.Canceled) && ctx.Err() != nil {
			// THE CALLER WITHDREW THE BRING-UP: its context was cancelled (a
			// daemon handing the workspace to its successor cancels the open
			// it was serving), and the supervisor has already stopped the
			// spawned shim. Nothing about this workspace failed, so no fault
			// is filed, and a fault's write would only fail on the same
			// cancelled context.
			log.Info(opBringUp, "no shim is brought up: the bring-up was cancelled by its caller", dlog.Context{
				"workspace": string(ws), "socket": udsPath, "cause": err.Error(),
			})
			return nil, pathNone, refuse(log, "OpenWorkspace", ArmSpawnFailed, err.Error(), false)
		}
		if errors.Is(err, dlog.ErrWorkspaceDirGone) {
			// THE WORKSPACE'S DIRECTORY IS GONE (a landing reaped the
			// worktree): no shim can ever start in it, which is no fault of
			// the workspace's. The chain is kept, so a keep-alive's restore
			// retires what it owes (cachelapse.Keeper.restored).
			log.Info(opBringUp, "no shim is brought up: the workspace's directory is gone", dlog.Context{
				"workspace": string(ws), "cause": err.Error(),
			})
			return nil, pathNone, fmt.Errorf("%w: %w", err, refuse(log, "OpenWorkspace", ArmSpawnFailed, err.Error(), false))
		}
		if err != nil {
			log.Error(opBringUp, "the shim did not come up", dlog.Context{"cause": err.Error()})
			// A BRING-UP DEATH IS A WORKSPACE FAULT, not only a failed rpc.
			// The rpc answers whoever asked; the fault and the dead link are
			// what every OTHER surface reads, and without them a workspace
			// whose shim will not start looks merely idle.
			f.noteStartFailed(ctx, log, ws, err)
			return nil, pathNone, refuse(log, "OpenWorkspace", ArmSpawnFailed, err.Error(), false)
		}
		return client, pathSpawned, nil
	default:
		log.Debug("daemon.workspace.transition_decision", "selected a workspace transition branch: default", dlog.Context{"function": "workspace", "branch": "default"})
		log.Error(opBringUp, "the workspace lock probe could not tell", dlog.Context{
			"lock": lockPath, "cause": errText(err),
		})
		return nil, pathNone, fmt.Errorf("start session for %q: the workspace lock at %q could not be probed: %w", ws, lockPath, err)
	}
}

// startCut answers the error of a start whose caller went away while it waited
// on DURING, recording it once at INFO, and nil when ERR is the wait's own
// outcome. The daemon's exit, a forget or a handover ended the start: nothing
// about the workspace failed, so its caller raises no fault. A caller's
// DEADLINE is still a failure, because what it waited on was too slow.
func startCut(ctx context.Context, log dlog.Logger, during string, err error) error {
	if err == nil || !errors.Is(ctx.Err(), context.Canceled) {
		return nil
	}
	log.Info(opBringUp, "the start was cut short: its caller went away while it waited", dlog.Context{
		"during": during, "cause": err.Error(),
	})
	return fmt.Errorf("the caller went away during %s: %w: %w", during, context.Cause(ctx), errors.Join(ctx.Err(), err))
}

// lockReleaseBound bounds the wait for a workspace lock whose owner is going
// away. A dying shim's lock holder exits within milliseconds of its stdin's
// EOF on a quiet host; the bound is a generous multiple of that for a loaded
// one.
const lockReleaseBound = 3 * time.Second

// awaitLockReleased waits, bounded, for the workspace lock to read free,
// answering the state it ended on and the wait's error. The wait is the
// kernel's (FleetDeps.AwaitLockFree): a blocking acquire the holder's release
// or exit answers.
func (f *Fleet) awaitLockReleased(ctx context.Context, log dlog.Logger, lockDir, dir string) (sessionlock.State, error) {
	log.Info(opBringUp, "the workspace lock is held with no shim listening; waiting for its owner to finish going away", dlog.Context{
		"lock_dir": lockDir, "bound_ms": lockReleaseBound.Milliseconds(),
	})
	waitCtx, cancel := context.WithTimeout(ctx, lockReleaseBound)
	defer cancel()
	state, err := f.awaitLock(waitCtx, lockDir, dir)
	if state != sessionlock.StateHeld {
		log.Info(opBringUp, "the workspace lock's owner went away", dlog.Context{"lock_state": state.String(), "cause": errText(err)})
	}
	return state, err
}

// noteStartFailed records a bring-up death as the workspace's own fault and
// states the DEAD link on every surface. The link matters as much as the fault:
// the footer's disconnected step reads a dead link that never connected as
// `start_failed`, which is the sentence the user needs.
func (f *Fleet) noteStartFailed(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, cause error) {
	workspace := ws
	fault := wsm.Fault{
		Workspace: &workspace,
		Kind:      health.KindShimStartFailed,
		Detail:    "the workspace's shim would not come up",
		Evidence:  map[string]string{"stderr_tail": cause.Error()},
		OpenedAt:  f.now(),
	}
	var death *shimclient.BringUpDeathError
	if errors.As(cause, &death) {
		log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: errors.As(cause, &death)", dlog.Context{"function": "workspace", "condition": "errors.As(cause, &death)"})
		fault.Evidence["exit_code"] = strconv.Itoa(death.Exit.Code)
		fault.Evidence["stderr_tail"] = death.Exit.Stderr
	}
	// A start its caller left files nothing (startCut), so what reaches here
	// failed on its own and is recorded whoever still waits (see start).
	if _, err := f.deps.DB.OpenFault(context.WithoutCancel(ctx), fault); err != nil {
		log.Error(opBringUp, "could not record the failed bring-up", dlog.Context{"cause": err.Error()})
	}
	// THE FOOTER ALONE CARRIES A BRING-UP FAILURE (the owner's ruling of
	// 2026-09-12: no feed row). The dead link below states the `start_failed`
	// step; this states the line that explains it, out of the fault's own
	// evidence so the two cannot disagree.
	f.deps.Footer.SetStartFailed(ws, &footer.StartFailed{Detail: health.StartFailedDetail(fault)})
	f.deps.Sinks.Footer.OnLink(ws, shimclient.LinkDead)
	f.deps.Sinks.Topbar.OnLink(ws, shimclient.LinkDead)
	f.deps.Sinks.Sidebar.OnLink(ws, shimclient.LinkDead)
	f.publishHost(ws)
}

// noteSessionRefused records a StartSession the shim would not serve as the
// workspace's OWN fault, so it reaches a surface a user reads.
//
// GROUNDED, 2026-09-13: a shim refused the start of one workspace on every
// boot, and `daemon.boot.bring_up` logged it, counted it and went on. Nothing
// else happened — no fault, no line anywhere — so the workspace looked merely
// idle while it was in fact unserveable, and the same silence met the start a
// cold-gate answer re-opens with.
//
// NOT `shim_start_failed`, AND THE LINK IS NOT DEAD. That kind and the dead
// link both name the shim PROCESS, which here is up and answering: what it
// refused is the SESSION. `resume_failed` is the kind for that, its typed arm
// carries the shim's own account as the cause, and nothing about the link is
// restated — saying it died would send every surface hunting a process that is
// right there.
func (f *Fleet) noteSessionRefused(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, cause error) {
	if ctx.Err() != nil {
		// A CANCELLED CONTEXT IS A DAEMON STANDING DOWN, not a fault to file:
		// the write would fail, and the error it logged would be about the
		// shutdown rather than about this workspace.
		return
	}
	workspace := ws
	fault := wsm.Fault{
		Workspace: &workspace,
		Kind:      health.KindResumeFailed,
		Detail:    "the shim refused to start this workspace's session",
		Evidence:  map[string]string{"cause": cause.Error()},
		OpenedAt:  f.now(),
	}
	if _, err := f.deps.DB.OpenFault(ctx, fault); err != nil {
		log.Error(opBringUp, "could not record the refused session start", dlog.Context{"cause": err.Error()})
		return
	}
	f.publishHost(ws)
}

// closeOnEdge closes every standing fault of one workspace whose declared
// lifetime (health/lifetime.go) ends at edge. The kinds are the table's, never
// a list here: a healthy attach and a started session once closed hand-listed
// kinds, and the kinds nobody listed stood until the next daemon restart.
func (f *Fleet) closeOnEdge(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, edge health.Edge) {
	workspace := ws
	health.CloseOnEdge(ctx, f.deps.DB, log, edge, health.EdgeScope{Workspace: &workspace}, f.now())
}

// portAcrossAccounts carries a session's vendor transcript from the root it
// was filed under into the one this boot routes the workspace to.
//
// A FRESH start ports nothing: there is no conversation to carry, and the new
// root is simply where this one is filed.
func (f *Fleet) portAcrossAccounts(
	ctx context.Context,
	log dlog.Logger,
	dir string,
	session wsm.Session,
	routed string,
	src source,
) error {
	log.Info(opBringUp, "the workspace's account routing changed since the session was recorded", dlog.Context{
		"recorded_config_dir": session.ConfigDir, "routed_config_dir": routed, "fresh": src.Fresh,
	})
	if src.Fresh {
		log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: src.Fresh", dlog.Context{"function": "workspace", "condition": "src.Fresh"})
		return nil
	}
	transcript, err := f.deps.Accounts.FindTranscript(ctx, dir, src.VendorSessionID)
	if err != nil {
		// The resume guard below refuses a missing transcript with its own
		// arm; nothing is invented here.
		log.Warn(opBringUp, "no transcript to port across the account switch", dlog.Context{
			"vendor_session_id": src.VendorSessionID, "cause": err.Error(),
		})
		return nil
	}
	if transcript.ConfigDir == routed {
		log.Debug(opBringUp, "the transcript already lives under the routed root", dlog.Context{
			"config_dir": routed,
		})
		return nil
	}
	if err := f.deps.Accounts.MoveTranscript(ctx, transcript.Path, routed, dir); err != nil {
		log.Error(opBringUp, "could not port the transcript across the account switch", dlog.Context{
			"from": transcript.ConfigDir, "to": routed, "cause": err.Error(),
		})
		return fmt.Errorf("port the transcript of %q into %q: %w", dir, routed, err)
	}
	log.Info(opBringUp, "ported the transcript across the account switch", dlog.Context{
		"from": transcript.ConfigDir, "to": routed, "vendor_session_id": src.VendorSessionID,
	})
	return nil
}

// DefaultLaunchModel is the model a fresh session runs under when the user
// named none (owner ruling 2026-09-14: "the default model should be opus ...
// what's selected if the user does nothing").
//
// `opus` is a FAMILY ALIAS, not a pinned version: the SDK's availableModels
// documents that "opus" allows any opus version, and the served catalog carries
// an opus row of its own — so naming the alias here launches a real, nameable
// model that modelSelector can match to its option, rather than the empty
// override that surfaces as the `<synthetic>` marker.
//
// IT IS THE MODEL FAMILY THIS REPO ALREADY NAMES: the fake catalog's own
// default model is spelled "opus" (fakeshim.DefaultModel), so the daemon states
// the same word its own catalog does rather than inventing a pinned id.
const DefaultLaunchModel = "opus"

// WorkDefaultLaunchModel is the model a fresh session runs under when the user
// named none AND the session spends as the configured work account (owner
// ruling 2026-10-19: "the default model used for the configured work account
// [should] be sonnet instead of opus. default model for other workspaces
// should not be changed").
//
// THE ACCOUNT, NOT THE PATH, DECIDES. The predicate is account.IsMultiRepo on
// the config dir the session actually spends under (accountRootFor's answer),
// so a workspace whose reader picked the work account in the topbar gets the
// work default, and one routed to the work root but switched to personal does
// not. `sonnet` is the family alias for the same reason `opus` is: the served
// catalog carries a sonnet row the selector can match.
const WorkDefaultLaunchModel = "sonnet"

// freshModel answers the model a fresh session names.
//
// A CHOICE, OR THE DEFAULT — NEVER THE VENDOR'S OWN. StartSessionFresh.model is
// optional on the wire, but an unset one let the SDK pick whatever it liked and
// the CLI then reported that pick as the `<synthetic>` marker, which names no
// selectable model — so the button had no selection and "the actual default"
// was nothing at all. This reverses landing 7's "substitute nothing": an unset
// choice becomes DefaultLaunchModel, so a session the user never modeled runs
// under the login's default (loginDefaultModel: the reader's "Make default",
// else the built-in) and the selector draws it as the selection.
// A recorded choice outranks the default.
// SessionStarted.effective_model is what took effect, and recordFacts persists
// that.
func freshModel(recorded, loginDefault string) *conversationv1.AgentModel {
	if recorded != "" {
		return &conversationv1.AgentModel{Name: recorded}
	}
	return &conversationv1.AgentModel{Name: loginDefault}
}

// sessionProfile is the session a workspace runs: an agent's, or a learn
// chat thread's, which runs tool-less under the chat system prompt.
func (f *Fleet) sessionProfile(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID) (*shimv1.SessionProfile, error) {
	record, err := f.deps.DB.Workspace(ctx, ws)
	if err != nil {
		log.Error(opBringUp, "the workspace record could not be read; the session was not started", dlog.Context{"cause": err.Error()})
		return nil, fmt.Errorf("start session for %q: read the workspace: %w", ws, err)
	}
	if !record.IsThread() {
		standing, err := f.agentStanding(ctx, log, ws, record)
		if err != nil {
			return nil, err
		}
		// THE LANDING IS THE HOLD'S: a workspace holding its repository's
		// queue bypass mode runs its bypass conversation, whose system prompt
		// lands straight on the main branch (queuebypass.go).
		bypass, err := f.deps.DB.QueueBypass(ctx, ws)
		if err != nil {
			log.Error(opBringUp, "the workspace's queue bypass standing could not be read; the session was not started", dlog.Context{"cause": err.Error()})
			return nil, fmt.Errorf("start session for %q: read the queue bypass standing: %w", ws, err)
		}
		// A LEAD LANDS BY THE ONE LEAD PRESCRIPTION, by its stored kind
		// (ruling B7), unless it holds the bypass mode, so every turn of it runs
		// under one system prompt.
		return agentProfile(record, standing, bypass.Holds, f.agentTools()), nil
	}
	text, err := f.deps.ChatSystemPrompt()
	if err == nil && strings.TrimSpace(text) == "" {
		err = errors.New("the chat system prompt is empty")
	}
	if err != nil {
		log.Error(opBringUp, "the chat system prompt could not be read; the thread's session was not started", dlog.Context{"cause": err.Error()})
		return nil, fmt.Errorf("start session for %q: the chat system prompt: %w", ws, err)
	}
	log.Debug(opBringUp, "the session starts as a chat thread's", dlog.Context{"system_prompt_chars": len(text)})
	return &shimv1.SessionProfile{Kind: &shimv1.SessionProfile_Chat{Chat: &shimv1.SessionProfileChat{
		SystemPrompt: &shimv1.SessionProfileChatSystemPrompt{Text: text},
	}}}, nil
}

// agentProfile is RECORD's agent session's profile: STANDING, landing as the
// lead prescription when RECORD leads a space, else through the merge queue,
// or straight on the main branch when BYPASSING, offering TOOLS, compacting
// itself unless RECORD's auto-compaction is off. The one builder every agent
// profile is composed with, so a session's start and its parked conversation's
// keep-alive agree on the system prompt and the tools the cache is keyed on.
func agentProfile(record wsm.Workspace, standing *shimv1.SessionProfileAgentStanding, bypassing bool, tools *shimv1.SessionProfileAgentTools) *shimv1.SessionProfile {
	landing := &shimv1.SessionProfileAgentLanding{Landing: &shimv1.SessionProfileAgentLanding_ThroughQueue{ThroughQueue: &shimv1.SessionProfileAgentLandingThroughQueue{}}}
	switch {
	case bypassing:
		landing = &shimv1.SessionProfileAgentLanding{Landing: &shimv1.SessionProfileAgentLanding_BypassingQueue{BypassingQueue: &shimv1.SessionProfileAgentLandingBypassingQueue{}}}
	case record.Leads != wsm.LeadsNothing:
		landing = &shimv1.SessionProfileAgentLanding{Landing: &shimv1.SessionProfileAgentLanding_Lead{Lead: &shimv1.SessionProfileAgentLandingLead{}}}
	}
	profile := agentProfileLanding(standing, landing, tools)
	profile.GetAgent().AutoCompaction = AutoCompactionOf(record.AutoCompactionOff)
	return profile
}

// AutoCompactionOf is the session setting for a workspace whose
// auto-compaction is OFF, or on.
func AutoCompactionOf(off bool) *shimv1.SessionProfileAgentAutoCompaction {
	if off {
		return &shimv1.SessionProfileAgentAutoCompaction{Setting: &shimv1.SessionProfileAgentAutoCompaction_Off{Off: &shimv1.SessionProfileAgentAutoCompactionOff{}}}
	}
	return &shimv1.SessionProfileAgentAutoCompaction{Setting: &shimv1.SessionProfileAgentAutoCompaction_On{On: &shimv1.SessionProfileAgentAutoCompactionOn{}}}
}

// agentProfileLanding is an agent session's profile: STANDING, landing as
// LANDING says, offering TOOLS.
func agentProfileLanding(standing *shimv1.SessionProfileAgentStanding, landing *shimv1.SessionProfileAgentLanding, tools *shimv1.SessionProfileAgentTools) *shimv1.SessionProfile {
	return &shimv1.SessionProfile{Kind: &shimv1.SessionProfile_Agent{Agent: &shimv1.SessionProfileAgent{Standing: standing, Landing: landing, Tools: tools}}}
}

// agentTools are Zettel's own tools every agent session offers: the
// chess board's only while the Chess.com features are on, since only they
// serve the chess board service its boards are drawn from.
func (f *Fleet) agentTools() *shimv1.SessionProfileAgentTools {
	tools := &shimv1.SessionProfileAgentTools{}
	if f.deps.Features.Chesscom {
		tools.ChessBoard = &shimv1.SessionProfileAgentToolsChessBoard{}
	}
	return tools
}

// ParkedKeepalive answers the keep-alive request for WS's parked conversation
// (shim.v1.SendKeepaliveParked), nil when it parks none. The parked
// conversation lands the other way from the one WS runs: the queue one while
// WS holds the bypass mode, the bypass one once it released it.
func (f *Fleet) ParkedKeepalive(ctx context.Context, ws ids.WorkspaceID) (*shimv1.SendKeepaliveParked, error) {
	log := f.logFor(ctx, ws)
	bypass, err := f.deps.DB.QueueBypass(ctx, ws)
	if err != nil {
		log.Error(opQueueBypass, "the workspace's queue bypass standing could not be read; its parked conversation is not kept", dlog.Context{"cause": err.Error()})
		return nil, fmt.Errorf("parked keep-alive for %q: read the queue bypass standing: %w", ws, err)
	}
	if bypass.ParkedVendorSessionID == "" {
		return nil, nil
	}
	record, err := f.deps.DB.Workspace(ctx, ws)
	if err != nil {
		log.Error(opQueueBypass, "the workspace record could not be read; its parked conversation is not kept", dlog.Context{"cause": err.Error()})
		return nil, fmt.Errorf("parked keep-alive for %q: read the workspace: %w", ws, err)
	}
	standing, err := f.agentStanding(ctx, log, ws, record)
	if err != nil {
		return nil, err
	}
	return &shimv1.SendKeepaliveParked{VendorSessionId: bypass.ParkedVendorSessionID, Profile: agentProfile(record, standing, !bypass.Holds, f.agentTools())}, nil
}

// agentStanding is how an agent's workspace stands within its repository, as
// the session's system prompt states it last (shim.v1.SessionProfileAgent):
// its repository's main workspace, or a linked worktree.
func (f *Fleet) agentStanding(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, record wsm.Workspace) (*shimv1.SessionProfileAgentStanding, error) {
	lead := &shimv1.SessionProfileAgentLead{}
	switch record.Leads {
	case wsm.LeadsNothing:
		return &shimv1.SessionProfileAgentStanding{Kind: &shimv1.SessionProfileAgentStanding_LinkedWorkspace{LinkedWorkspace: &shimv1.SessionProfileAgentLinkedWorkspace{}}}, nil
	case wsm.SpaceRepository:
		lead.Space = &shimv1.SessionProfileAgentLead_Repository{Repository: &shimv1.SessionProfileAgentLeadRepository{}}
	case wsm.SpaceMergeQueue:
		lead.Space = &shimv1.SessionProfileAgentLead_MergeQueue{MergeQueue: &shimv1.SessionProfileAgentLeadMergeQueue{}}
	case wsm.SpaceSubsection:
		lead.Space = &shimv1.SessionProfileAgentLead_Subsection{Subsection: &shimv1.SessionProfileAgentLeadSubsection{}}
	case wsm.SpaceOneShots:
		lead.Space = &shimv1.SessionProfileAgentLead_OneShots{OneShots: &shimv1.SessionProfileAgentLeadOneShots{}}
	default:
		err := fmt.Errorf("the workspace leads a %q space, which no session standing names", record.Leads)
		log.Error(opBringUp, "the workspace leads a kind of space no session standing names; the session was not started", dlog.Context{"leads": string(record.Leads)})
		return nil, fmt.Errorf("start session for %q: %w", ws, err)
	}
	log.Debug(opBringUp, "the session starts as its space's lead", dlog.Context{"dir": record.Dir, "leads": string(record.Leads)})
	return &shimv1.SessionProfileAgentStanding{Kind: &shimv1.SessionProfileAgentStanding_Lead{Lead: lead}}, nil
}

// DefaultStartSessionBound bounds ONE StartSession call.
//
// A START THAT NEVER ANSWERS IS A WORKSPACE THAT NEVER COMES BACK. StartSession
// was the one step of the bring-up with no bound at all: the shim client's
// dial ladder is bounded, an adoption is bounded by AdoptBound, and then the
// rpc that actually starts the session was allowed to take forever. It also
// holds the workspace's START GATE for its whole duration, so every other
// route to starting that workspace waits behind it.
//
// MEASURED, realtest run 2026-09-13T16:20:34. Workspace 2b81f45a724642ef's
// shim accepted the start, logged `shim.convert.hooks: a hook blocked the
// gated action` on `SessionStart:resume`, and never answered. Three daemon
// generations each sat in that call until the NEXT deploy's SIGTERM ended the
// process -- 35s, 3m30s and 8m30s -- with the workspace sessionless the whole
// time and nothing in the daemon's log saying why.
//
// IT IS A PRODUCT WINDOW, NOT A BOUND ON THE DAEMON'S OWN WORK, and it is
// sized the way boot.DefaultAdoptBound is. What it has to cover is the shim's
// vendor resume plus whatever SessionStart hooks the user has configured,
// which are arbitrary commands this daemon cannot measure. Every HEALTHY start
// in that same run finished far inside it: the whole bring-up -- spawn, ready,
// StartSession and the watcher -- ran 116ms, 245ms and 254ms, and the
// StartSession rpc is a fraction of each. 60s is therefore ~240x the slowest
// healthy start observed, which is deliberate: this bound exists to end a
// start that has HUNG, never to hurry a slow one.
//
// IT NEVER COVERS A SUMMARIZER. A cold gate's compaction and a carried
// summary are asked of SummarizeConversation before the start, under
// DefaultSummarizeBound (summarizeBeforeStart), so this window is the vendor
// opening's alone, whatever the size of the conversation.
//
// ZETTEL_START_SESSION_BOUND overrides it; a malformed or non-positive
// value is REFUSED, never ignored.
const DefaultStartSessionBound = 60 * time.Second

// DefaultSummarizeBound bounds ONE SummarizeConversation call: the shim's
// summarizer reading the whole conversation and writing its summary.
//
// MEASURED 2026-11-13 from the shim's own phase records (`bin/logs.sh --all
// --since 2000h`, each shim.engine.session SUMMARIZING record paired with the
// same vendor session's SUMMARIZED): 55 successful summarizations on Haiku
// between 2026-10-27 and 2026-11-13 took 4.7s to 95.0s, loosely tied to size
// (11k tokens 20.4s, 663k 56.8s, 872k 36.2s). The healthy worst case is 95.0s
// (593,525 tokens, 2026-10-27), and a 596,848-token summary on 2026-11-13 ran
// past the 60s start bound it used to share. 240s is about 2.5x that worst
// case. A bound that fires fails the start loudly, naming the bound and
// summarizeExpected, and is never retried.
const DefaultSummarizeBound = 240 * time.Second

// summarizeExpected is the measured healthy worst case DefaultSummarizeBound
// is sized from, stated on the record of a bound that fired.
const summarizeExpected = 95 * time.Second

// startSessionRequest is the StartSession that brings SRC up: the source as
// recorded (a fresh start's model and permission mode, or a resume's model,
// permission mode, rolled-back turns and rebind), and the session's profile. It is the one
// builder of a StartSession, so a start, a gate's answer and a remote-control
// workspace's compaction resume exactly the same conversation.
func (f *Fleet) startSessionRequest(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, src source, session wsm.Session, configDir string) (*shimv1.StartSessionRequest, error) {
	req := &shimv1.StartSessionRequest{WorkspaceName: src.WorkspaceName}
	if src.Fresh {
		log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: src.Fresh", dlog.Context{"function": "workspace", "condition": "src.Fresh"})
		loginDefault, err := loginDefaultModel(ctx, f.deps.DB, f.deps.Accounts, configDir)
		if err != nil {
			log.Error(opBringUp, "the login's default model could not be read; the session was not started", dlog.Context{
				"config_dir": configDir, "cause": err.Error(),
			})
			return nil, fmt.Errorf("start session for %q: %w", ws, err)
		}
		req.Source = &shimv1.StartSessionRequest_Fresh{Fresh: &shimv1.StartSessionFresh{
			Model:          freshModel(session.Model, loginDefault),
			PermissionMode: permissionMode(session.PermissionMode),
		}}
	} else {
		resume := &shimv1.StartSessionResume{
			VendorSessionId: src.VendorSessionID,
			ColdRemediation: src.ColdRemediation,
			// THE WORKSPACE'S MODE, NEVER THE TRANSCRIPT'S, which states the
			// mode of whatever last wrote to it. The session row holds the mode
			// in force (wsm PutWorkspacePermissionMode).
			PermissionMode: permissionMode(session.PermissionMode),
		}
		// THE WORKSPACE'S MODEL, NOT THE TRANSCRIPT'S: a switch nobody has
		// prompted on yet is in no response, so the shim is told the recorded
		// choice. Only a workspace with none recorded leaves the shim to read
		// the transcript's last model back.
		if session.Model != "" {
			resume.Model = &conversationv1.AgentModel{Name: session.Model}
		}
		// A ROLLED-BACK TURN STAYS ROLLED BACK ACROSS A RESTART: the vendor's
		// transcript still ends on the dropped branch until the next prompt
		// appends past the cut, so the shim is told every rolled-back turn and
		// resumes before them (StartSessionResume.rolled_back_turns).
		rolledBack, err := f.deps.DB.RolledBackTurns(ctx, ws)
		if err != nil {
			log.Error("daemon.workspace.start_session", "the rolled-back turns could not be read; the session was not resumed",
				dlog.Context{"cause": err.Error()})
			return nil, fmt.Errorf("read the rolled-back turns of %q: %w", ws, err)
		}
		for _, turn := range rolledBack {
			resume.RolledBackTurns = append(resume.RolledBackTurns, &conversationv1.TurnId{Value: string(turn)})
		}
		// A FORK IS TOLD THE BOOKS ITS PAST CAME FROM: the vendor reports the
		// background tasks its parent's records left running as concluded, and
		// only the books the shim is told of let it recognize such a task as an
		// origin's rather than settle it (StartSessionResume.inherited_books).
		lineage, err := f.deps.DB.Lineage(ctx, ws)
		if err != nil {
			log.Error("daemon.workspace.start_session", "the fork lineage could not be read; the session was not resumed",
				dlog.Context{"cause": err.Error()})
			return nil, fmt.Errorf("read the fork lineage of %q: %w", ws, err)
		}
		resume.InheritedBooks = inheritedBooks(lineage)
		if src.Rebind {
			// PRESENCE IS THE FACT. The marker tells the shim to adopt this
			// conversation's own identity as the workspace's book; without it
			// the shim keeps the persisted one and the feed replays the
			// conversation the user just replaced.
			resume.Rebind = &shimv1.StartSessionRebind{}
		}
		req.Source = &shimv1.StartSessionRequest_Resume{Resume: resume}
	}
	// EVERY START NAMES THE SESSION IT IS: an agent's, or a chat thread's.
	profile, err := f.sessionProfile(ctx, log, ws)
	if err != nil {
		return nil, err
	}
	req.Profile = profile
	return req, nil
}

// askToStartSession sends ONE StartSession and answers its outcome. A nil
// SessionStarted with a nil error means the session is parked behind a
// standing cold gate, which is an answer and not a failure. Every refusal is
// LABELED (startLabel) with the shim's verdict on whether asking again can
// help; startSession owns what follows from it.
func (f *Fleet) askToStartSession(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, client shimclient.Client, src source, session wsm.Session, configDir string) (*conversationv1.SessionStarted, error) {
	settled := context.WithoutCancel(ctx) // see start
	req, err := f.startSessionRequest(settled, log, ws, src, session, configDir)
	if err != nil {
		return nil, err
	}
	carried, err := f.carryOwedStartWork(settled, log, ws, req)
	if err != nil {
		return nil, err
	}
	// THE SUMMARIES COME FIRST, EACH UNDER ITS OWN BOUND, so the start below
	// is bounded by the vendor opening alone.
	summary, err := f.summarizeBeforeStart(ctx, log, ws, client, req, carried)
	if err != nil {
		return nil, err
	}

	// THE CALL IS BOUNDED. See DefaultStartSessionBound: a shim that accepts
	// the start and never answers held this call, and the workspace's start
	// gate with it, until the process died.
	startCtx, endStart := context.WithTimeout(ctx, f.startBound)
	defer endStart()
	response, err := client.StartSession(startCtx, req)
	if err != nil {
		// AN EXPIRED BOUND IS NAMED, never left as a bare deadline. "context
		// deadline exceeded" says nothing about which step spent it, and this
		// one is the difference between a shim that is not there and a shim
		// that took the request and went quiet -- which are remediated
		// differently and which the log has to tell apart.
		if errors.Is(err, context.DeadlineExceeded) && ctx.Err() == nil {
			log.Error(opBringUp, "the shim accepted the start and did not answer inside its bound", dlog.Context{
				"bound_ms": f.startBound.Milliseconds(), "shim_pid": client.PID(), "cause": err.Error(),
			})
			return nil, fmt.Errorf("start session for %q: the shim did not answer StartSession within %s: %w",
				ws, f.startBound, err)
		}
		// A START THAT DIED IN A TEARDOWN THIS DAEMON ORDERED IS NOT A FAILED
		// START. The shim client latches the KillSession or Kill the daemon
		// asked for, and a StartSession still in flight to that shim then
		// comes back `unavailable: unexpected EOF` -- not because the session
		// would not come up, but because the daemon killed the shim it was
		// asking. The error is still returned and the bring-up still stops;
		// only the record says which of the two happened.
		if errors.Is(err, shimclient.ErrStandDownOrdered) {
			log.Info(opBringUp, "the StartSession call ended in a stand-down this daemon ordered",
				dlog.Context{"cause": err.Error()})
			return nil, fmt.Errorf("start session for %q: %w", ws, err)
		}
		// A START THAT FAILED AFTER THE HANDOVER IS NOT A FAILED START
		// EITHER: its shim is the successor's since the Detach
		// (shimTakenFrom).
		if errors.Is(err, shimclient.ErrDetached) {
			log.Info(opBringUp, "the StartSession call ended in the handover of its shim to a successor",
				dlog.Context{"cause": err.Error()})
			return nil, fmt.Errorf("start session for %q: %w", ws, err)
		}
		// A START ITS CALLER WENT AWAY FROM IS NOT A FAILED START either: the
		// daemon's exit, or a teardown that forgot the workspace, ended the
		// bring-up's context before the shim answered. The shim client has
		// stated the abandoned call; the start still stops.
		if ctxend.Is(err) && ctx.Err() != nil {
			log.Info(opBringUp, "the StartSession call was abandoned: the bring-up's caller went away before the shim answered",
				dlog.Context{"cause": err.Error()})
			return nil, fmt.Errorf("start session for %q: %w", ws, err)
		}
		log.Error(opBringUp, "the StartSession call failed", dlog.Context{"cause": err.Error()})
		return nil, fmt.Errorf("start session for %q: %w", ws, err)
	}
	// EVERY ANSWER NAMES THE BOOK, a refusal as much as a start: a workspace
	// at its cold gate is exactly the one whose conversation must show with
	// no shim up.
	f.recordBook(settled, log, ws, response.GetBook())
	if failure := response.GetFailure(); failure != nil {
		if cold := failure.GetCold(); cold != nil {
			// A WORKSPACE IN REMOTE CONTROL IS NEVER GATED (owner ruling,
			// 2026-12-19): where an ordinary session's gate would stand, its
			// resume pays the cold read, without asking, on this very start.
			// A remediated resume the shim refuses cold again has no gate to
			// fall back on, and is a failed start.
			// THE MODE IS READ ON A CONTEXT THE CALLER CANNOT CANCEL: the
			// shim's judgment is already given, and a caller that gave up on
			// the start must not leave the gate unraised.
			_, isRemote, err := f.deps.Lifecycles.Remote(settled, ws)
			if err != nil {
				return nil, fmt.Errorf("start session for %q: %w", ws, err)
			}
			if isRemote {
				return f.payInPlaceOfGate(ctx, log, ws, client, src, session, configDir, cold)
			}
			// A READ THE USER ALREADY PAID FOR IS PAID, not asked about
			// again: the refusal names the read a gate's pay answer recorded,
			// and only a bounce or a restart stood between that answer and
			// this resume (recordColdAnswer). A resume that already carries a
			// remediation was refused cold DESPITE it, which is the gate's to
			// state again.
			if src.ColdRemediation == nil {
				paid, err := f.paidColdRead(settled, log, ws, src.VendorSessionID, cold)
				if err != nil {
					return nil, fmt.Errorf("start session for %q: %w", ws, err)
				}
				if paid {
					log.Info(opBringUp, "the shim refused the resume cold for a read the user already paid for; the resume pays it", dlog.Context{
						"vendor_session_id":  src.VendorSessionID,
						"last_request_at_ms": cold.GetLastRequestAtMs(),
						"context_tokens":     cold.GetContextTokens(),
					})
					src.ColdRemediation = payRemediation()
					return f.askToStartSession(ctx, log, ws, client, src, session, configDir)
				}
			}
			f.raiseColdGate(ws, src.VendorSessionID, cold, configDir, RaiseJudged)
			f.recordGate(ctx, log, ws, wsm.ColdGateRecord{VendorSessionID: src.VendorSessionID, Cold: cold, ConfigDir: configDir})
			// AN ANSWER, NOT A FAILURE -- as this function's own doc says. The
			// gate is a designed product state: the shim states the cost of
			// resuming a large context, `raiseColdGate` publishes it to the
			// footer and the feed, and the USER chooses pay, clear or compact.
			// Nothing is broken and nothing is to be fixed, so it is INFO,
			// carrying the cost facts that no other record does.
			log.Info(opBringUp, "the session is parked behind a cold gate", dlog.Context{
				"context_tokens":  cold.GetContextTokens(),
				"requested_model": cold.GetRequestedModel().GetName(),
			})
			return nil, nil
		}
		if failure.GetConversationOwned() != nil {
			log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: failure.GetConversationOwned() != nil", dlog.Context{"function": "workspace", "condition": "failure.GetConversationOwned() != nil"})
			// ANOTHER SHIM HOLDS THIS CONVERSATION. It took the workspace
			// kernel lock first, which is exactly what that lock is for: two
			// vendor processes on one conversation is the state it prevents.
			// The refusal is the shim's own verdict, relayed. NOT RETRYABLE:
			// the other shim's ownership is a real conflict.
			return nil, labeled(refuse(log, "OpenWorkspace", ArmConversationOwned,
				fmt.Sprintf("another shim holds workspace %q's conversation: %s", ws, failure.GetDetail()), false),
				false, false, failure.GetDetail())
		}
		if unavailable := failure.GetLockHolderUnavailable(); unavailable != nil {
			log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: failure.GetLockHolderUnavailable() != nil", dlog.Context{"function": "workspace", "condition": "failure.GetLockHolderUnavailable() != nil"})
			// THE SHIM'S OWN LOCK HELPER FAILED. No claim was completed, so
			// nobody is known to own the conversation: saying "another shim
			// holds it" here would send the reader hunting for a process that
			// does not exist. The shim's LockHolderFailure rides the typed arm
			// whole, because how that binary failed is the remediation.
			holder := unavailable.GetFailure()
			how, stated := describeLockHolderFailure(holder)
			if !stated {
				log.Error(opBringUp, "the shim's lock_holder_unavailable refusal states no how; relayed as given",
					dlog.Context{"binary": holder.GetBinary(), "detail": failure.GetDetail()})
			}
			// RETRYABLE (shim.v1): a holder that failed to spawn or answer may
			// succeed on the next StartSession on the same shim.
			return nil, labeled(refuseWith(log, "OpenWorkspace", ArmLockHolderUnavailable,
				fmt.Sprintf("the shim's lock helper %s %s for workspace %q; nobody owns the conversation",
					holder.GetBinary(), how, ws), false,
				map[string]any{"failure": holder}),
				true, false, fmt.Sprintf("the lock helper %s %s", holder.GetBinary(), how))
		}
		if failure.GetUnknownSession() != nil {
			log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: failure.GetUnknownSession() != nil", dlog.Context{"function": "workspace", "condition": "failure.GetUnknownSession() != nil"})
			// THE RESUME NAMED A CONVERSATION THE SHIM HAS NO TRANSCRIPT FOR.
			// The classifier is what keeps a never-turned session off this
			// path; reaching it anyway is a real vanished transcript, and it
			// gets its NAMED arm rather than a generic sentence, because
			// "no transcript exists" is remediated differently from every
			// other StartSession refusal.
			// NOT RETRYABLE: the transcript will not reappear by asking again.
			return nil, labeled(unknownSessionRefusal(log, src.VendorSessionID, failure.GetDetail()),
				false, false, failure.GetDetail())
		}
		if vendor := failure.GetVendorStartFailed(); vendor != nil {
			log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: failure.GetVendorStartFailed() != nil", dlog.Context{"function": "workspace", "condition": "failure.GetVendorStartFailed() != nil"})
			return nil, vendorStartLabel(log, ws, vendor, failure.GetDetail(), false)
		}
		if failure.GetAlreadyStarted() != nil {
			log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: failure.GetAlreadyStarted() != nil", dlog.Context{"function": "workspace", "condition": "failure.GetAlreadyStarted() != nil"})
			// THE SHIM ALREADY SERVES A SESSION. One shim serves exactly one,
			// so this is a StartSession the daemon should never have sent: the
			// bring-up dialed a shim that is already live. It is a NAMED state
			// with its own remediation (attach, do not start), and an untyped
			// `internal` on a contract path hides it from every client.
			return nil, refuse(log, "OpenWorkspace", ArmAlreadyStarted,
				fmt.Sprintf("the shim serving workspace %q already started its session: %s", ws, failure.GetDetail()), false)
		}
		// THE CAUSE ONEOF IS UNSET — illegal on the wire. It is surfaced under
		// its own arm rather than guessed at or collapsed into an untyped
		// error, exactly as SetSessionModelFailure's unset cause is.
		log.Error(opBringUp, "StartSession refused", dlog.Context{"detail": failure.GetDetail()})
		return nil, refuse(log, "OpenWorkspace", ArmStartSessionUnspecified,
			fmt.Sprintf("the shim refused to start workspace %q's session with no cause set: %s", ws, failure.GetDetail()), false)
	}
	if err := f.settleOwedStartWork(settled, log, ws, carried, summary); err != nil {
		return nil, err
	}
	return response.GetSuccess().GetSession(), nil
}

// vendorStartLabel labels the shim's account of a vendor query that failed:
// a start's own opening (shim.v1.StartSessionFailure.vendor_start_failed), or
// the summarizer a start was preceded by
// (shim.v1.SummarizeConversationFailure.summarizer_failed), which COMPACTION
// marks so a queue-bypass switch answers compaction_failed rather than
// switch_failed (compactionFailure).
//
// THE VENDOR FAILED INSIDE A HEALTHY SHIM. The shim process is up and serving
// -- only its answer is a refusal -- so neither `spawn_failed` nor
// `shim_start_failed`, which both name the SHIM PROCESS, describes it.
// OpenWorkspaceError.vendor_start_failed carries the shim's OWN account in
// `detail`, so the verdict is relayed typed. THE SHIM LABELS WHETHER ASKING
// AGAIN CAN HELP, and the daemon never re-derives it from `detail`; a frame
// with neither arm is malformed and is treated as a rejection, loudly.
func vendorStartLabel(log dlog.Logger, ws ids.WorkspaceID, vendor *shimv1.StartSessionVendorStartFailed, detail string, compaction bool) error {
	refusal := vendorStartRefusal(log, ws, detail)
	switch retry := vendor.GetRetry().(type) {
	case *shimv1.StartSessionVendorStartFailed_Retryable:
		// WHOSE FAILURE IT WAS is the shim's to say too: an unreachable
		// network is not the vendor's fault, and the daemon draws it as a
		// network fault while it retries.
		switch retry.Retryable.GetCause().(type) {
		case *shimv1.StartSessionVendorStartRetryable_Network:
			return markCompaction(labeledNetwork(refusal, detail), compaction)
		case *shimv1.StartSessionVendorStartRetryable_Vendor:
		default:
			log.Error(opBringUp, "the shim's retryable vendor start names no cause; it is read as the vendor's", dlog.Context{
				"detail":              detail,
				"invariant_violation": "StartSessionVendorStartRetryable.cause is always set",
			})
		}
		return markCompaction(labeled(refusal, true, true, detail), compaction)
	case *shimv1.StartSessionVendorStartFailed_Rejected:
		// A CREDENTIAL THE VENDOR REJECTED is cured by signing in again: the
		// ONE predicate a turn's account failure is read by decides it for a
		// start too.
		label := labeled(refusal, false, true, detail).(*startLabel)
		if refused := retry.Rejected.GetApiFailure(); ladder.ApiFailureCuredBySignIn(refused) {
			label.signIn = refused.GetMessage()
		}
		return markCompaction(label, compaction)
	default:
		log.Error(opBringUp, "the shim's vendor_start_failed states neither retryable nor rejected; treated as a rejection", dlog.Context{
			"detail":              detail,
			"invariant_violation": "StartSessionVendorStartFailed.retry is always set",
		})
		return markCompaction(labeled(refusal, false, true, detail), compaction)
	}
}

// vendorStartRefusal is the OpenWorkspace refusal of workspace WS's vendor
// query that did not come up, carrying the shim's own account, DETAIL, typed:
// the one spelling of it, whether the opening, its summarizer or the
// summarizer's bound failed.
func vendorStartRefusal(log dlog.Logger, ws ids.WorkspaceID, detail string) *Refusal {
	return refuseWith(log, "OpenWorkspace", ArmVendorStartFailed,
		fmt.Sprintf("the vendor failed to start for workspace %q: %s", ws, detail), false,
		map[string]any{"detail": detail})
}

// unknownSessionRefusal is the OpenWorkspace refusal of a conversation,
// VENDORSESSIONID, the shim has no transcript for, with the shim's account,
// DETAIL: the one spelling of it, whether the start or a summary before it
// found the transcript missing.
func unknownSessionRefusal(log dlog.Logger, vendorSessionID, detail string) *Refusal {
	return refuse(log, "OpenWorkspace", ArmUnknownSession,
		fmt.Sprintf("the shim has no transcript for conversation %q: %s", vendorSessionID, detail), false)
}

// raiseColdGate publishes the gate's row and the footer's parked status, and
// remembers the MENU it served so the answer can be echoed against it.
//
// The compact menu is the summarizers the session could be compacted by (see
// coldCompactMenu). Every scope but the unspecified one is offered, because an
// unspecified scope is not a choice.
func (f *Fleet) raiseColdGate(ws ids.WorkspaceID, vendorSessionID string, cold *conversationv1.SessionCold, configDir string, raise ColdGateRaise) {
	// EVERY ACCOUNT IS OFFERED COMPACTION (owner ruling 2026-10-06, reversing
	// the 2026-09-30 work-account exclusion): the work account's gate offers
	// compact too.
	compact, menu := coldCompactMenu()

	window := f.deps.Topbar.ContextWindow(ws)
	detail := coldGateCost(cold)

	standing := &frontendv1.FeedColdGateStanding{
		ContextTokens: &frontendv1.FeedColdGateContextTokens{
			Tokens: int64(cold.GetContextTokens()), WindowFill: topbar.WindowFill(int64(cold.GetContextTokens()), window)},
		LastRequest: &frontendv1.FeedColdGateLastRequest{AtMs: cold.GetLastRequestAtMs()},
		Model:       &frontendv1.FeedColdGateModel{Model: cold.GetRequestedModel()},
		Compact:     menu,
	}

	f.mu.Lock()
	held, stood := f.coldGates[ws]
	stood = stood && !held.answering
	f.coldGates[ws] = coldGate{served: ServedColdGate{
		VendorSessionID: vendorSessionID, Compact: compact, Detail: detail}, configDir: configDir, standing: standing}
	f.lastCold[ws] = cold
	f.mu.Unlock()
	f.logTransition(ws, "cold_gate_standing", stood, true,
		dlog.Context{"vendor_session_id": vendorSessionID, "compaction_offered": compact != nil})
	if f.deps.ColdGateRaised != nil {
		f.deps.ColdGateRaised(ws, raise)
	}

	f.publishColdGateRow(ws)
	f.deps.Footer.SetColdGate(ws, footer.ColdGate{Standing: true})
	f.deps.Topbar.SetColdGate(ws, topbar.ColdGate{
		Standing:      true,
		ContextTokens: int64(cold.GetContextTokens()),
	})
	f.publishHost(ws)
}

// retireGateViews retires GATE, which the fleet dropped, from the views it
// raised it on: its feed row, the footer (and the sidebar row, which follows
// the footer's arm) and the topbar's strip. The host view and the webhost's
// dock follow the fleet's own standing (publishHost). It is the one retirement for every drop that is no
// answer (a stop, a reaped shim, a replacement shim), so a gate the fleet no
// longer holds is never drawn over the session that replaced it (2026-11-10:
// a queue-bypass switch stopped the gated queue session, and the bypass
// session ran under a cold gate the footer and topbar still drew). THE FEED ROW
// IS ONE OF THEM: left standing, the page docked it below the composer Emacs
// had put back for the gate the host view no longer carried (2026-12-22
// 15:02:38, shim-handoff-daemon). An answered
// gate retires its views in coldGateSettled, ordered against its answer line.
func (f *Fleet) retireGateViews(ws ids.WorkspaceID, gate coldGate, reason string) {
	f.deps.Feed.RetireRow(ws, rootFeed(), coldGateRowID(ws, gate.served.VendorSessionID))
	f.deps.Footer.SetColdGate(ws, footer.ColdGate{Standing: false})
	f.deps.Topbar.SetColdGate(ws, topbar.ColdGate{Standing: false})
	f.logTransition(ws, "cold_gate_standing", true, false, dlog.Context{"reason": reason})
}

// publishColdGateRow publishes the standing gate's row: its facts as raised.
// A gate an answer has taken publishes nothing: its row is already retired.
func (f *Fleet) publishColdGateRow(ws ids.WorkspaceID) {
	id, card, ok := f.coldGateCard(ws)
	if !ok {
		return
	}
	f.deps.Feed.UpsertSynthesized(ws, feedid.Feed{Root: true}, &frontendv1.FeedRow{
		Id:  id,
		Row: &frontendv1.FeedRow_ColdGate{ColdGate: card},
	})
	f.syncGateDock(ws)
}

// coldGateCard answers WS's shown gate (ColdGateShown) as its card and row id:
// its facts as raised. The feed's row and the webhost's dock are drawn from
// this one card.
func (f *Fleet) coldGateCard(ws ids.WorkspaceID) (*frontendv1.FeedId, *frontendv1.FeedColdGate, bool) {
	f.mu.RLock()
	gate, ok := f.coldGates[ws]
	f.mu.RUnlock()
	if !ok || gate.answering {
		return nil, nil, false
	}
	standing := proto.Clone(gate.standing).(*frontendv1.FeedColdGateStanding)
	return coldGateRowID(ws, gate.served.VendorSessionID),
		&frontendv1.FeedColdGate{State: &frontendv1.FeedColdGate_Standing{Standing: standing}}, true
}

// syncGateDock states WS's shown gate to the webhost's dock (the roster's
// cold_gates), or its absence: the dock is on screen exactly while Emacs hides
// the composer for the gate, both following ColdGateShown (owner request,
// 2026-10-29: the gate is on screen the instant its workspace is).
func (f *Fleet) syncGateDock(ws ids.WorkspaceID) {
	if f.deps.GateDock == nil {
		return
	}
	id, card, _ := f.coldGateCard(ws)
	f.deps.GateDock(ws, id, card)
}

// coldCompactMenu is the compact menu a gate serves: Haiku then Sonnet as the
// summarizer, and every scope but the unspecified one, which is not a choice.
// The served half is what the answer is echoed against; the drawn half is the
// gate card's submenu.
//
// THE SUMMARIZER DEFAULTS TO HAIKU (owner ruling, 2026-10-17): the card
// pre-selects the first model served, and a summary is a job a cheap model
// does well, so the session's own (often Opus) model is not offered. Sonnet
// is the stronger choice for a transcript Haiku would summarize too thinly.
func coldCompactMenu() (*ServedColdGateCompact, *frontendv1.FeedColdGateCompactMenu) {
	served := &ServedColdGateCompact{
		Models: []*conversationv1.AgentModel{
			{Name: headless.ModelHaiku},
			{Name: headless.ModelSonnet},
		},
		Scopes: []conversationv1.SessionCompactScope{
			conversationv1.SessionCompactScope_SESSION_COMPACT_SCOPE_ALL,
			conversationv1.SessionCompactScope_SESSION_COMPACT_SCOPE_PROMPTS,
			conversationv1.SessionCompactScope_SESSION_COMPACT_SCOPE_RESPONSES,
		},
	}
	options := make([]*frontendv1.FeedColdGateModelOption, 0, len(served.Models))
	for _, m := range served.Models {
		options = append(options, &frontendv1.FeedColdGateModelOption{Model: m})
	}
	return served, &frontendv1.FeedColdGateCompactMenu{Models: options, Scopes: served.Scopes}
}

// englishPrinter groups digits ("409,051") in counts a user reads.
var englishPrinter = message.NewPrinter(language.English)

// coldGateCost is the ONE sentence a standing gate is accounted for by. The
// served gate the verbs read and the `cold_gate` arm a prompt to a parked
// workspace is refused with both take it from here: two surfaces wording one
// gate two ways is how a user comes to think they are looking at two problems.
func coldGateCost(cold *conversationv1.SessionCold) string {
	return englishPrinter.Sprintf("the conversation is cold at %d context tokens", cold.GetContextTokens())
}

// ColdGateShown answers whether a cold gate stands on the workspace UNANSWERED:
// the gate the user sees and must answer. It is the host view's gate, and the
// feed's standing gate row holds exactly as long (the row retires the moment an
// answer takes the gate, and returns when a failed re-open raises it again), so
// Emacs's backlogged input and the webapp's docked banner move together.
func (f *Fleet) ColdGateShown(ws ids.WorkspaceID) bool {
	f.mu.RLock()
	defer f.mu.RUnlock()
	held, ok := f.coldGates[ws]
	return ok && !held.answering
}

// ColdGateDetail answers the standing gate's account for a workspace, false
// when no gate stands. It is the promptqueue's ColdGateFunc: a prompt to a
// parked session is refused by the gate's OWN name, carrying the gate's own
// sentence.
//
// AN ANSWERED GATE REFUSES NOTHING. Once an answer takes it, the user has
// chosen and the gate is gone from every surface, so a prompt is the queue's
// to hold until the session the answer brings up serves (sessionWait), never a
// refusal by a gate nobody can see. It used to refuse until the shim accepted
// the remediated resume: on 2026-10-20 that resume ran past the daemon's start
// bound, and every prompt sent after the payment was refused "the
// conversation is cold" for a read already paid for. A failed re-open raises
// the gate again (ReraiseColdGate), and it refuses again from then.
func (f *Fleet) ColdGateDetail(ws ids.WorkspaceID) (string, bool) {
	f.mu.RLock()
	defer f.mu.RUnlock()
	held, ok := f.coldGates[ws]
	if !ok || held.answering {
		return "", false
	}
	return held.served.Detail, true
}

// ColdGateStage answers, in ONE read under the fleet's lock, where WS's cold
// gate stands: STANDING with its detail while unanswered (as ColdGateDetail
// answers it), or ANSWERING once an answer has taken it and its resume is
// bringing the session up. Neither is no gate at all. The prompt queue reads
// both in one step, so an answer cannot be taken between a read that finds no
// standing gate and a read that finds no answer under way (2026-11-25 11:20:56:
// a revival started beside a compact answer found neither a gate nor a session
// and recorded a revival that lied).
func (f *Fleet) ColdGateStage(ws ids.WorkspaceID) (detail string, standing, answering bool) {
	f.mu.RLock()
	defer f.mu.RUnlock()
	held, ok := f.coldGates[ws]
	if !ok {
		return "", false, false
	}
	if held.answering {
		return "", false, true
	}
	return held.served.Detail, true, false
}

// recordBook records the book the shim stated for WS
// (shim.v1.StartSessionResponse.book): the store agent the workspace's
// conversation is filed under, which its history is read from with no shim up
// (ReadHistory). A shim that stated none -- a workspace whose session never
// settled an identity -- leaves any earlier record standing. A record that
// cannot be written is an ERROR and leaves the start to go on: the history is
// then read through a shim, as before the book was recorded.
func (f *Fleet) recordBook(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, book *conversationv1.AgentId) {
	if book.GetValue() == "" {
		log.Debug(opBringUp, "the shim named no book for the workspace; any recorded one stands", nil)
		return
	}
	if err := f.deps.DB.SetWorkspaceBook(ctx, ws, book.GetValue()); err != nil {
		log.Error(opBringUp, "could not record the workspace's book; its history is read through its shim until a start records it",
			dlog.Context{"book": book.GetValue(), "cause": err.Error()})
		return
	}
	log.Debug(opBringUp, "recorded the workspace's book", dlog.Context{"book": book.GetValue()})
}

// recordFacts persists the session facts that outlive one shim process: the
// vendor identity, the config dir it was spawned under, and the model and mode
// in force. A START IS NO WORK: the workspace's idle clock
// (wsm.Workspace.LastWorkAt) is not the session row's, so a keep-alive's
// restore, a deploy's start or a takeover recorded here never moves when the
// session parks. The shim pid and the shim's build are LOGGED rather than persisted,
// because both belong to the process rather than to the session.
func (f *Fleet) recordFacts(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, previous wsm.Session, started *conversationv1.SessionStarted, configDir, hostSessionID string, pid int) error {
	now := f.now()
	next := wsm.Session{
		Workspace:       ws,
		HostSessionID:   hostSessionID,
		VendorSessionID: started.GetVendorSessionId(),
		ConfigDir:       configDir,
		// THE CHOICE SURVIVES THE START THAT HONORED IT. recordFacts composes
		// the row fresh, so a selected root left out here would be erased by
		// the very bring-up it asked for and the next one would re-route.
		SelectedConfigDir: previous.SelectedConfigDir,
		Model:             recordedModel(previous.Model, started),
		PermissionMode:    permissionModeName(started.GetPermissionMode()),
		StartedAt:         previous.StartedAt,
	}
	// A KEEP-ALIVE'S RESTORE IS RECORDED AS ONE, as evidence of why the
	// session came up; any other bring-up's record clears it.
	cause, _ := shimlife.StartOf(ctx)
	if cause == shimlife.StartKeepalive {
		next.KeepaliveRestoredAt = &now
	}
	// A BRING-UP FOR WORK IS RECORDED AS ONE, so the cache keeper never parks
	// the session before the turn it came up for has closed
	// (wsm.Session.Initializing); any other bring-up's record clears it.
	if cause.ForWork() {
		next.WorkBroughtUpAt = &now
	}
	if cause.UserStarted() {
		next.UserBroughtUpAt = &now
	}
	f.noteSDKVersion(log, started.GetRuntime().GetSdkVersion())
	if next.StartedAt.IsZero() {
		log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: next.StartedAt.IsZero()", dlog.Context{"function": "workspace", "condition": "next.StartedAt.IsZero()"})
		next.StartedAt = now
	}
	if err := f.deps.DB.PutSession(ctx, next); err != nil {
		log.Error(opBringUp, "could not record the session facts", dlog.Context{"cause": err.Error()})
		return fmt.Errorf("start session for %q: record the session facts: %w", ws, err)
	}
	log.Debug(opBringUp, "recorded the session facts", dlog.Context{
		"host_session_id":   next.HostSessionID,
		"vendor_session_id": next.VendorSessionID,
		"config_dir":        next.ConfigDir,
		"model":             next.Model,
		"permission_mode":   next.PermissionMode,
		"shim_pid":          pid,
		"shim_build_sha":    started.GetRuntime().GetShimBuildSha(),
	})
	return nil
}

// recordedModel answers the model a start leaves recorded as the workspace's.
//
// A RECORDED CHOICE IS NEVER REPLACED BY A START. Every start names it
// (StartSessionFresh.model, StartSessionResume.model), so the model in effect
// is the recorded one, and only SetModel changes it (sender.SetModel). A
// workspace with none recorded takes what the start put in effect: the
// default a fresh start launched under, or the model a resume read back from
// the transcript.
func recordedModel(previous string, started *conversationv1.SessionStarted) string {
	if previous != "" {
		return previous
	}
	return started.GetEffectiveModel().GetName()
}

// noteSDKVersion keeps the Agent SDK version a session start reported as the
// one Zettel runs. The shim states it on every start, so an empty one is
// a malformed report: recorded at ERROR and not kept, never a guessed version.
func (f *Fleet) noteSDKVersion(log dlog.Logger, version string) {
	if version == "" {
		log.Error(opBringUp, "the session start reported no Agent SDK version", dlog.Context{
			"invariant_violation": "SessionRuntime.sdk_version is stated on every session start",
		})
		return
	}
	f.mu.Lock()
	before := f.sdkVersion
	f.sdkVersion = version
	f.mu.Unlock()
	if before != version {
		log.Info(opBringUp, "the shim reported the Agent SDK version Zettel runs", dlog.Context{
			"sdk_version": version, "previous": before,
		})
	}
}

// SDKVersion answers the Agent SDK version the shim last reported on a session
// start, false when no session has started since this daemon did.
func (f *Fleet) SDKVersion() (string, bool) {
	f.mu.RLock()
	defer f.mu.RUnlock()
	return f.sdkVersion, f.sdkVersion != ""
}

// Stop ends a workspace's session. Forced stops kill the process; a graceful
// stop leaves the shim to end its own session first. Stopping a workspace with
// no live session is SUCCESS: the caller asked for a state that already holds.
//
// A PARK LEAVES THE COLD GATE STANDING (shimlife.StandDownReason.KeepsColdGate):
// the gate's own park stops its session here.
func (f *Fleet) Stop(ctx context.Context, ws ids.WorkspaceID, force bool) error {
	reason, _ := shimlife.StandDownOf(ctx)
	f.mu.Lock()
	session, ok := f.sessions[ws]
	if ok {
		f.removeStoodDownLocked(ws)
	}
	gate, gated := f.coldGates[ws]
	if gated && reason.KeepsColdGate() {
		gated = false
	} else {
		delete(f.coldGates, ws)
		delete(f.lastCold, ws)
	}
	f.mu.Unlock()
	if gated {
		f.retireGateViews(ws, gate, "session_stopped")
	}
	if !ok {
		// A gate can stand with no session in the map; its retirement still
		// moves the host view.
		if gated {
			f.publishHost(ws)
		}
		return nil
	}
	return f.teardown(ctx, ws, session, force, "the workspace's session was stopped")
}

// killErrOf is the error a stop whose kill failed with ERR answers, nil when
// it did not fail.
func killErrOf(ws ids.WorkspaceID, err error) error {
	if err == nil {
		return nil
	}
	return fmt.Errorf("stop session for %q: kill the shim: %w", ws, err)
}

// recordStopEnded records the end of WS's shim for the ordered stop CTX names
// the reason of (shimEndTerminal), on a context its caller's end cannot
// cancel: the record is the workspace's own accounting, owed once the shim is
// gone. The detail is the caller's (shimlife.WithStandDownDetail) when it
// stated one, else the stand-down reason and WHY, the stop's own account.
func (f *Fleet) recordStopEnded(ctx context.Context, ws ids.WorkspaceID, why string) error {
	reason, stated := shimlife.StandDownOf(ctx)
	if !stated {
		reason = shimlife.StandDownUnstated
	}
	kind, record := shimEndTerminal(reason)
	if !record {
		return nil
	}
	log := f.logFor(ctx, ws).With(dlog.Context{"stand_down": string(reason)})
	detail := string(reason) + ": " + why
	if stated, ok := shimlife.StandDownDetailOf(ctx); ok {
		detail = stated
	}
	return f.recordEnded(context.WithoutCancel(ctx), log, ws, kind, detail, nil)
}

// clearTerminal retires WS's terminal record for a client the caller has
// already put in the map, under terminalMu (see Fleet.terminalMu).
func (f *Fleet) clearTerminal(ctx context.Context, log dlog.Logger, operation string, ws ids.WorkspaceID) error {
	f.terminalMu.Lock()
	defer f.terminalMu.Unlock()
	return retireTerminalRecord(ctx, log, f.deps.DB, operation, ws)
}

// ReconcileLiveTerminal retires WS's terminal record when a session is live
// for it, the check and the write one step under terminalMu, so no stop's end
// can fall between them. It answers whether the workspace was live.
func (f *Fleet) ReconcileLiveTerminal(ctx context.Context, log dlog.Logger, operation string, ws ids.WorkspaceID) (bool, error) {
	f.terminalMu.Lock()
	defer f.terminalMu.Unlock()
	if !f.Live(ws) {
		return false, nil
	}
	return true, retireTerminalRecord(ctx, log, f.deps.DB, operation, ws)
}

// recordEnded records the end of WS's shim (recordShimEnded) unless the map
// holds a newer session for WS, the check and the write one step under
// terminalMu. ENDED reports whether a session the map still holds is the one
// that ended (a death the fleet has not retired yet); nil means the ended
// session has already left the map.
func (f *Fleet) recordEnded(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, kind, detail string, ended func(*live) bool) error {
	f.terminalMu.Lock()
	defer f.terminalMu.Unlock()
	f.mu.RLock()
	session, held := f.sessions[ws]
	f.mu.RUnlock()
	if held && (ended == nil || !ended(session)) {
		log.Info(opBringUp, "a newer session holds the workspace, so the end of its last shim is not recorded", dlog.Context{
			"terminal": kind, "terminal_detail": detail,
		})
		return nil
	}
	return recordShimEnded(ctx, log, f.deps.DB, opBringUp, ws, kind, detail, f.now())
}

// RecordEndedUnlessHeld records the end of WS's session for a caller outside
// the fleet (a takeover repairing a record that read running), unless the
// fleet holds a session for WS (recordEnded).
func (f *Fleet) RecordEndedUnlessHeld(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, kind, detail string) error {
	return f.recordEnded(ctx, log, ws, kind, detail, func(*live) bool { return false })
}

// recordDeath records the death of CLIENT's shim, which its watcher saw go
// with nothing stopping it, unless a newer session holds the workspace.
func (f *Fleet) recordDeath(ws ids.WorkspaceID, client shimclient.Client) {
	_ = f.recordEnded(context.Background(), f.logFor(context.Background(), ws), ws, wsm.TerminalParked,
		"shim_died: the shim exited with nothing stopping it", func(s *live) bool { return s.client == client })
}

// removeStoodDownLocked takes WS's session out of the map for a stand-down
// this daemon ordered, and counts it (StandDowns) IN THE SAME CRITICAL
// SECTION: whoever reads the session gone under mu reads the count that
// explains it, with no window between the two. Every ordered removal goes
// through it; a reaped shim's row (retireReaped) is a death, not a
// stand-down, and is not counted. Caller holds f.mu for writing.
func (f *Fleet) removeStoodDownLocked(ws ids.WorkspaceID) {
	delete(f.sessions, ws)
	f.standDowns[ws]++
	f.movedLocked()
}

// StandDowns answers how many of WS's sessions this daemon has stood down
// out of its map since it started. A revival reads it before and after its
// bring-up: a count that moved means a stand-down this daemon ordered (a
// kill, a forget, a cold gate, a handover) explains a session that is gone
// once the bring-up returned.
func (f *Fleet) StandDowns(ws ids.WorkspaceID) uint64 {
	f.mu.RLock()
	defer f.mu.RUnlock()
	return f.standDowns[ws]
}

// teardown ends SESSION, already out of the fleet's map: the stand-down is
// latched, the watcher closed, the shim killed (gracefully unless FORCE) and
// the views told the link is dead. REASON attributes the kill. It is Stop's
// body, and a gate's stand-down's (standDownAtGate).
func (f *Fleet) teardown(ctx context.Context, ws ids.WorkspaceID, session *live, force bool, reason string) error {
	f.countStandDown(ctx, ws)
	f.logTransition(ws, "session_live", true, false, dlog.Context{"force": force})
	// THE SESSION IS GONE from this daemon's point of view the moment it
	// leaves the map: the host view's session arm changes here, whatever the
	// teardown below then does.
	defer f.publishHost(ws)
	// THE STAND-DOWN IS ARMED BEFORE THE WATCHER CLOSES. A stop is a teardown
	// this daemon orders, and the watcher's close reads the latch to tell the
	// bounce registry HOW the shim departed: an ordered departure unregisters
	// a registered shim bounce, while an unasked one relaunches the shim. Left
	// to the kill below, the latch arrived after the close, so a stop that no
	// KillSession preceded (a transcript bind's swap) read as a close on a
	// running shim, the registry heard no departure at all, and a bounce
	// registered behind the stopped session's work waited for the next
	// session's edges instead of being decided.
	session.client.StandDown()
	if session.watcher != nil {
		if err := session.watcher.Close(); err != nil {
			return fmt.Errorf("stop session for %q: close the watcher: %w", ws, err)
		}
	}
	// THE CALLER'S BOUND REACHES THE KILL. It did not: this handed Kill no
	// context at all, so the drain's stand-down sat through the whole SIGTERM
	// grace and the escalation after it whatever its own budget said. The
	// bound is real now, and shimclient.GracefulKillBound is what a caller
	// must leave for a graceful stop to fit inside it.
	killErr := session.client.Kill(ctx, shimclient.KillAttribution{
		Actor:  "workspace.stop",
		Reason: reason,
		Force:  force,
	})
	// THE VIEWS ARE TOLD HERE, not left to the connectivity feed, AND ON EVERY
	// PATH OUT. The watcher was closed above, so the client's own LinkDead
	// publish has nobody left to route it: whether the views ever saw the death
	// would otherwise depend on the exit landing before the close, which is a
	// race the stop itself can settle.
	//
	// A FAILED KILL IS STILL A DEAD SESSION AS FAR AS THE VIEWS GO. The session
	// left this fleet's map at the top of this function and the kill has sent
	// everything it is going to send; a return that skipped this would leave the
	// footer, topbar and sidebar showing a live link for a session nothing is
	// serving. The error below is what says the reap was never witnessed.
	f.deps.Sinks.Footer.OnLink(ws, shimclient.LinkDead)
	f.deps.Sinks.Topbar.OnLink(ws, shimclient.LinkDead)
	f.deps.Sinks.Sidebar.OnLink(ws, shimclient.LinkDead)
	// THE END IS RECORDED BEFORE THIS RETURNS (terminalrecord.go), on every
	// path that leaves no shim behind: a kill that answered, and one whose
	// bound ran out with the SIGKILL already gone out. A SIGKILL that could
	// not be sent may leave the shim running, so that stop records nothing.
	if killErr == nil || errors.Is(killErr, shimclient.ErrSIGKILLed) {
		if err := f.recordStopEnded(ctx, ws, reason); err != nil {
			return errors.Join(err, killErrOf(ws, killErr))
		}
	}
	if killErr != nil {
		return killErrOf(ws, killErr)
	}
	f.noteReap(ws, session.client)
	// THE SHIM'S VERDICT ENDS WITH THE SHIM. A fault the shim reported stands
	// until its next diagnostics push, and a shim this daemon stood down
	// sends none: a cold gate's stand-down left a network fault drawing the
	// row blue until the gate was answered. The close is the workspace's own
	// accounting, so a stop under a cancelled context still makes it.
	f.closeOnEdge(context.WithoutCancel(ctx), f.logFor(ctx, ws), ws, health.EdgeShimStoodDown)
	f.deps.Log.Global().With(dlog.Context{"workspace": string(ws)}).Info(opBringUp,
		"stopped the workspace session", dlog.Context{"force": force, "shim_pid": session.client.PID(), "reason": reason})
	return nil
}

// Shim answers the narrow shim surface the verbs drive. It is the ShimFunc
// Deps.Shim takes.
//
// A SESSION THAT IS MOVING TO ANOTHER SHIM IS WAITED FOR (HoldVerbs), so an
// interrupt or an answer given meanwhile reaches the shim that takes the
// session up.
func (f *Fleet) Shim(ws ids.WorkspaceID) (Shim, bool) {
	f.awaitVerbs(ws)
	return f.shimNow(ws)
}

// shimNow is Shim without the wait: the shim serving the workspace at this
// instant.
func (f *Fleet) shimNow(ws ids.WorkspaceID) (Shim, bool) {
	f.mu.RLock()
	session, ok := f.sessions[ws]
	f.mu.RUnlock()
	if !ok {
		return nil, false
	}
	// A REAPED CLIENT IS NO SESSION. The map entry outlives the process — a
	// shim killed out from under the daemon leaves its row behind until
	// something tears it down — and reading liveness from map presence alone
	// would send the verb over a dead connection, which answers a raw transport
	// error where the contract spells no_session.
	if !session.held() {
		return nil, false
	}
	return &shimAdapter{client: session.client}, true
}

// Keepalives answers the keep-alive cadence of the shim serving WS, on the
// same terms as Shim: false for no session and for a reaped client. It never
// waits for a moving session: the keeper times every workspace under one lock,
// and a keep-alive that finds no shim is timed again.
func (f *Fleet) Keepalives(ws ids.WorkspaceID) (cachelapse.Keepalives, bool) {
	shim, ok := f.shimNow(ws)
	if !ok {
		return nil, false
	}
	return shim.(*shimAdapter), true
}

// Workspaces answers every workspace this fleet holds a session for, sorted.
// It reads the fleet's own map, never the state client, so it still answers
// when the store under the state root is gone -- the state-root-loss
// stand-down walks it to stop every shim nothing will be left to adopt.
func (f *Fleet) Workspaces() []ids.WorkspaceID {
	f.mu.RLock()
	out := make([]ids.WorkspaceID, 0, len(f.sessions))
	for ws := range f.sessions {
		out = append(out, ws)
	}
	f.mu.RUnlock()
	slices.Sort(out)
	return out
}

// CloseWatchers closes every live session's watcher and JOINS whatever sink
// work each of them still had in flight. It KILLS NOTHING -- a watcher's close
// ends watching, never the session -- and it is the daemon's teardown step
// before the state client is closed: a watcher's sinks read that client, and a
// turn end being handled while the store closes under it is a refused read on
// a path that owes no error at all.
func (f *Fleet) CloseWatchers() {
	f.mu.Lock()
	watchers := make([]sessionwatcher.Watcher, 0, len(f.sessions))
	for _, session := range f.sessions {
		if session.watcher != nil {
			watchers = append(watchers, session.watcher)
		}
	}
	f.mu.Unlock()
	for _, w := range watchers {
		if err := w.Close(); err != nil {
			f.deps.Log.Global().Error("daemon.workspace.close_watchers",
				"a session watcher could not be closed", dlog.Context{"error": err.Error()})
		}
	}
}

// stampSession binds a workspace logger to the session identity the daemon
// exported to that session's shim (ZETTEL_SESSION_ID), so daemon and shim
// records of one session correlate through zettel_session_id. An empty
// identity leaves the logger unstamped rather than writing an empty field.
func stampSession(log dlog.Logger, hostSessionID string) dlog.Logger {
	if hostSessionID == "" {
		log.Debug("daemon.workspace.flow_decision", "selected a workspace flow branch: hostSessionID == \"\"", dlog.Context{"function": "workspace", "condition": "hostSessionID == \"\""})
		return log
	}
	return log.With(dlog.Context{dlog.KeyZettelSessionID: hostSessionID})
}

// retireReaped drops the workspace's session row when the process behind it is
// GONE, and closes the watches that were open on it. It is the teardown a shim
// killed out from under the daemon never gets: nothing signals the fleet that
// the row is stale, so the next bring-up is what tears it down.
//
// It is a NO-OP on a live session, which is what lets every bring-up call it
// unconditionally. The dead link's faults are untouched — they are the
// operator's record of the death and the next healthy attach retracts them.
func (f *Fleet) retireReaped(ws ids.WorkspaceID) {
	f.mu.Lock()
	session, ok := f.sessions[ws]
	if !ok {
		f.mu.Unlock()
		return
	}
	if session.held() {
		f.mu.Unlock()
		return
	}
	delete(f.sessions, ws)
	f.movedLocked()
	gate, gated := f.coldGates[ws]
	delete(f.coldGates, ws)
	delete(f.lastCold, ws)
	f.noteReapLocked(ws, session.client)
	f.mu.Unlock()
	f.logTransition(ws, "session_live", true, false,
		dlog.Context{"reason": "shim_reaped", "shim_pid": session.client.PID()})
	if gated {
		f.retireGateViews(ws, gate, "shim_reaped")
	}

	// The watcher is closed OUTSIDE the lock: closing joins whatever sink work
	// it still had in flight, and those sinks read the fleet.
	if session.watcher != nil {
		if err := session.watcher.Close(); err != nil {
			f.deps.Log.Global().Error(opBringUp, "a dead session's watcher could not be closed",
				dlog.Context{"workspace": string(ws), "cause": err.Error()})
		}
	}
	f.deps.Log.Global().Info(opBringUp, "retired the session of a shim that is gone", dlog.Context{
		"workspace": string(ws), "shim_pid": session.client.PID(),
	})
	// A SHIM THAT IS GONE ENDED ITS SESSION, whether a stand-down this daemon
	// asked for made it leave or it died: the end is recorded before this
	// returns (terminalrecord.go). A failure is recorded there and is all the
	// reaper can do with it.
	detail := "shim_died: the shim exited with nothing stopping it"
	if session.client.StandingDown() {
		detail = "stood_down: the shim left after the stand-down this daemon asked for"
	}
	_ = f.recordEnded(context.Background(), f.logFor(context.Background(), ws), ws, wsm.TerminalParked, detail, nil)
	f.publishHost(ws)
}

// remember records a workspace's live session.
//
// A DISPLACED WATCHER IS CLOSED HERE, not left to the caller. The map entry is
// the only handle a watcher has: overwriting it with a new session dropped the
// old one on the floor with its streams still standing, and those streams then
// ended on their own -- against a fleet nothing had told, which recorded the
// end as a severing. Closing it in the one place a session is displaced is what
// makes that unrepresentable rather than a rule each caller must remember.
//
// The close runs OFF the lock: it cancels the watcher's context, drains its
// streams and joins its in-flight sink dispatch, none of which may hold the
// fleet's lock.
// hold is how the fleet BEGINS holding a live client for a workspace, and it
// is what makes THE LIVE-SHIM INVARIANT structural rather than a step each
// arrival has to remember to take: the workspace's terminal session record is
// retired in the same breath as the client is installed, so no surface that
// composes off the record can go on calling a serving workspace's session dead
// (see retireTerminalRecord for what that cost).
//
// A RESTATEMENT OF THE SAME CLIENT IS NOT A NEW ARRIVAL. sessionUp states its
// entry twice — once before the watcher opens, because the opening facts are
// published synchronously against it, and once after, to carry the watcher —
// and the record was already retired when that client arrived, so the second
// statement writes nothing.
func (f *Fleet) hold(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, session *live) error {
	f.mu.RLock()
	previous, held := f.sessions[ws]
	handedOver := f.handedOver[ws]
	f.mu.RUnlock()
	restated := held && previous != nil && previous.client == session.client
	// A SHIM THAT ARRIVES AFTER ITS WORKSPACE WAS HANDED OVER SERVES NOTHING.
	// The transfer found nothing to detach -- the start had not spawned yet --
	// and released the serving row; holding the client and claiming the row
	// now would leave the successor waiting for a release that never comes
	// (e2e TestEmacsHandoverTransfersAtFreeness, 2026-10-03). The shim is the
	// successor's: detached, never stopped, it keeps its lock and the
	// successor adopts it as it adopts any handed shim.
	if !restated && handedOver {
		session.client.Detach()
		log.Info(opBringUp, "a shim arrived after its workspace was handed to a successor; it is left running for the successor to adopt", dlog.Context{
			"shim_pid": session.client.PID(),
		})
		return fmt.Errorf("start session for %q: %w", ws, ErrShimTaken)
	}
	f.remember(ws, session)
	if restated {
		return nil
	}
	// A NEW ARRIVAL IS SERVED BY THIS DAEMON, and the durable row says so
	// before the bring-up can report the session up. See claimServing.
	// Both writes are owed for a shim that already runs, so a caller that
	// left does not cut them (see start).
	settled := context.WithoutCancel(ctx)
	if err := f.claimServing(settled, log, ws); err != nil {
		return err
	}
	if err := f.clearTerminal(settled, log, opBringUp, ws); err != nil {
		return err
	}
	// A HELD CLIENT WITH NO SESSION STARTED IS A HISTORY SOURCE all the same
	// (a cold gate, a parked adoption): a reader that opened before it has the
	// newest page pushed (history.go). A STARTED session's readers are kicked
	// by its watch opening, as they always were: a fresh book is not written
	// until its first turn, and reading it before then asks the store for a
	// book that does not exist yet.
	if !session.sessionStarted && !session.freshStart {
		f.deps.Feed.SourceUp(ws)
	}
	return nil
}

func (f *Fleet) remember(ws ids.WorkspaceID, session *live) {
	f.mu.Lock()
	previous, stood := f.sessions[ws]
	f.sessions[ws] = session
	f.movedLocked()
	f.mu.Unlock()
	if stood && previous != nil && previous.watcher != nil && previous.watcher != session.watcher {
		f.closeDisplaced(ws, previous.watcher, "the workspace's session was replaced")
	}
	f.logTransition(ws, "session_live", stood, true,
		dlog.Context{"shim_pid": session.client.PID(), "watcher_attached": session.watcher != nil})
}

// restate rewrites the entry of a client THIS START already holds: the cold
// gate's park, the session coming up on it. It is never an arrival, so it
// claims nothing; and a client the entry no longer holds was taken from the
// start meanwhile (a handover's transfer detached it, a kill stopped it), so
// the start serves nothing and says so with ErrShimTaken.
func (f *Fleet) restate(ws ids.WorkspaceID, session *live) error {
	f.mu.Lock()
	previous, ok := f.sessions[ws]
	if !ok || previous.client != session.client {
		f.mu.Unlock()
		return fmt.Errorf("start session for %q: %w", ws, ErrShimTaken)
	}
	f.sessions[ws] = session
	f.movedLocked()
	f.mu.Unlock()
	if previous.watcher != nil && previous.watcher != session.watcher {
		f.closeDisplaced(ws, previous.watcher, "the workspace's session was replaced")
	}
	f.logTransition(ws, "session_live", true, true,
		dlog.Context{"shim_pid": session.client.PID(), "watcher_attached": session.watcher != nil, "session_started": session.sessionStarted})
	return nil
}

// holds reports whether the workspace's entry still holds CLIENT.
func (f *Fleet) holds(ws ids.WorkspaceID, client shimclient.Client) bool {
	f.mu.RLock()
	defer f.mu.RUnlock()
	session, ok := f.sessions[ws]
	return ok && session.client == client
}

// shimTakenFrom answers ERR, a start's failure on CLIENT, wrapped as
// ErrShimTaken when the shim was taken from that start while it ran, and nil
// when the start still holds it. It is taken when the fleet no longer holds
// CLIENT (a handover's transfer, a kill), and when the call itself failed
// after the handover's Detach (shimclient.ErrDetached): a handover that
// lands between the fleet's release of the entry and the call's return is
// caught by the first, and a call that failed on the handed-over shim before
// the entry was released by the second. Every start path labels its failure through this
// one function (the cold start's bring-up and the cold gate's re-open), so
// the cold gate's abandoned arm (ErrShimTaken) reads the same event
// however the handover interleaved with the call.
func (f *Fleet) shimTakenFrom(ws ids.WorkspaceID, client shimclient.Client, err error) error {
	if err == nil {
		return nil
	}
	if f.holds(ws, client) && !errors.Is(err, shimclient.ErrDetached) {
		return nil
	}
	return fmt.Errorf("start session for %q: %w: %w", ws, ErrShimTaken, err)
}

// noteSessionStarted marks the workspace's installed client as one whose shim
// holds a started session. It is the ONE mutation of that fact after the entry
// exists, and it exists because Install rewrites the entry: an adoption that
// remembered the fact first would have it erased by the very install that
// attaches to the started session.
//
// A workspace with no entry is not created here: nothing was installed, so
// there is nothing to say a session started on.
func (f *Fleet) noteSessionStarted(ws ids.WorkspaceID) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if session, ok := f.sessions[ws]; ok {
		session.sessionStarted = true
		session.sessionAbsent = false
	}
}

// markSessionAbsent records that the workspace's installed client, when it is
// C, is KNOWN to hold no session. A workspace holding another client is left
// alone: the fact is about one shim.
func (f *Fleet) markSessionAbsent(ws ids.WorkspaceID, c shimclient.Client) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if session, ok := f.sessions[ws]; ok && session.client == c {
		session.sessionAbsent = true
	}
}

// SessionAbsent reports whether the workspace's installed shim is KNOWN to
// hold no session. It is the prompt queue's Deps.SessionAbsent: such a shim
// runs no turn and holds no live work, so it never holds a bounce, while an
// adopted shim whose facts have not arrived (neither started nor absent)
// still does.
func (f *Fleet) SessionAbsent(ws ids.WorkspaceID) bool {
	f.mu.RLock()
	defer f.mu.RUnlock()
	session, ok := f.sessions[ws]
	return ok && session.sessionAbsent
}

// sessionStarted reports whether the workspace's installed client's shim holds
// a started session. A workspace with no entry has no shim at all, so it has no
// session either.
func (f *Fleet) sessionStarted(ws ids.WorkspaceID) bool {
	f.mu.RLock()
	defer f.mu.RUnlock()
	session, ok := f.sessions[ws]
	return ok && session.sessionStarted
}

// closeDisplaced closes a watcher no handle points at any more. A close is a
// DELIBERATE teardown -- it bumps the fleet's generation before it cancels, so
// every stream end it causes reads as the tear-down it is -- and a failure to
// close is surfaced rather than swallowed: the streams and the sink dispatch it
// owns outlive it.
func (f *Fleet) closeDisplaced(ws ids.WorkspaceID, watcher sessionwatcher.Watcher, reason string) {
	log := f.deps.Log.Global().With(dlog.Context{"workspace": string(ws)})
	if err := watcher.Close(); err != nil {
		log.Error(opBringUp, "could not close the watcher a new session displaced", dlog.Context{
			"reason": reason, "cause": err.Error(),
		})
		return
	}
	log.Debug(opBringUp, "closed the watcher a new session displaced", dlog.Context{"reason": reason})
}

// logTransition records one workspace fleet state edge with enough context to
// reconstruct the in-memory lifecycle from the trace.
func (f *Fleet) logTransition(ws ids.WorkspaceID, state string, before, after any, extra dlog.Context) {
	fields := dlog.Context{"state": state, "before": before, "after": after}
	for key, value := range extra {
		fields[key] = value
	}
	f.deps.Log.Global().With(dlog.Context{"workspace": string(ws)}).Debug(
		"daemon.workspace.state_transition", "workspace fleet state changed", fields)
}

// errText renders an error for a log context without a nil check at every site.
func errText(err error) string {
	if err == nil {
		return ""
	}
	return err.Error()
}

// permissionMode renders a recorded mode name as the vendor's mode oneof.
//
// AN UNRECOGNIZED, EMPTY, OR `default` NAME YIELDS `auto` (owner ruling
// 2026-09-14: "the default permission mode should be auto for the SDK/shim").
// `auto` is a GATED mode — a classifier decides each ask rather than the user,
// which is why it is absent from UngatedPermissionModes — so this fallback
// still never resolves an unknown name to a mode that drops the gate.
//
// THIS IS ALSO WHERE A STORED `default` IS UPGRADED. A session row written
// before the ruling carries "default"; the next start asks the shim for `auto`
// here, the shim reports `auto` back, and recordFacts rewrites the row to
// "auto" from that report. Nothing rewrites the row without a start, because
// nothing else knows the session came up.
func permissionMode(name string) *conversationv1.AgentPermissionMode {
	switch name {
	case "acceptEdits", "accept_edits":
		return &conversationv1.AgentPermissionMode{Mode: &conversationv1.AgentPermissionMode_AcceptEdits{AcceptEdits: &conversationv1.AgentPermissionModeAcceptEdits{}}}
	case "bypassPermissions", "bypass":
		return &conversationv1.AgentPermissionMode{Mode: &conversationv1.AgentPermissionMode_Bypass{Bypass: &conversationv1.AgentPermissionModeBypass{}}}
	case "plan":
		return &conversationv1.AgentPermissionMode{Mode: &conversationv1.AgentPermissionMode_Plan{Plan: &conversationv1.AgentPermissionModePlan{}}}
	case "dontAsk", "dont_ask":
		return &conversationv1.AgentPermissionMode{Mode: &conversationv1.AgentPermissionMode_DontAsk{DontAsk: &conversationv1.AgentPermissionModeDontAsk{}}}
	default:
		return &conversationv1.AgentPermissionMode{Mode: &conversationv1.AgentPermissionMode_Auto{Auto: &conversationv1.AgentPermissionModeAuto{}}}
	}
}

// permissionModeName is the recorded spelling of a mode the shim REPORTED.
//
// It is permissionMode's inverse on every arm the shim can pick, and the one
// place `default` is still written down: the vendor may report it for a
// session started before the auto ruling, and that fact is recorded as it was
// reported rather than relabeled. permissionMode then upgrades it at the next
// start.
func permissionModeName(mode *conversationv1.AgentPermissionMode) string {
	switch mode.GetMode().(type) {
	case *conversationv1.AgentPermissionMode_AcceptEdits:
		return "acceptEdits"
	case *conversationv1.AgentPermissionMode_Bypass:
		return "bypassPermissions"
	case *conversationv1.AgentPermissionMode_Plan:
		return "plan"
	case *conversationv1.AgentPermissionMode_DontAsk:
		return "dontAsk"
	case *conversationv1.AgentPermissionMode_Auto:
		return "auto"
	default:
		return "default"
	}
}

// shimAdapter narrows a shim client down to the verbs' Shim surface, which is
// what keeps every verb testable against a fake instead of a whole process.
type shimAdapter struct{ client shimclient.Client }

func (a *shimAdapter) KillTurn(ctx context.Context, turn ids.TurnID, force bool, commandedBy *conversationv1.AgentInterruptedByUser) error {
	return killTurn(ctx, a.client, turn, force, commandedBy)
}

func (a *shimAdapter) StopAgent(ctx context.Context, agent *conversationv1.AgentId) error {
	return a.updateAgent(ctx, agent, &conversationv1.AgentInput{
		Input: &conversationv1.AgentInput_Stop{Stop: &conversationv1.AgentStop{}},
	})
}

func (a *shimAdapter) Answer(ctx context.Context, agent *conversationv1.AgentId, answer *conversationv1.AgentAnswer) error {
	return a.updateAgent(ctx, agent, &conversationv1.AgentInput{
		Input: &conversationv1.AgentInput_Answer{Answer: answer},
	})
}

func (a *shimAdapter) updateAgent(ctx context.Context, agent *conversationv1.AgentId, input *conversationv1.AgentInput) error {
	response, err := a.client.UpdateAgent(ctx, &shimv1.UpdateAgentRequest{Target: agent, Input: input})
	if err != nil {
		return err
	}
	if failure := response.GetFailure(); failure != nil {
		return shimRefused(a.client, "UpdateAgent", updateAgentArm(failure), failure.GetDetail())
	}
	return nil
}

func (a *shimAdapter) StopBash(ctx context.Context, work *conversationv1.DetachedWorkId) error {
	response, err := a.client.StopBash(ctx, &shimv1.StopBashRequest{Work: work})
	if err != nil {
		return err
	}
	if failure := response.GetFailure(); failure != nil {
		return shimRefused(a.client, "StopBash", stopBashArm(failure), failure.GetDetail())
	}
	return nil
}

// ReadTranscripts relays the shim's whole answer, arms and all. Unlike every
// other method here it does NOT collapse a refusal into a ShimRefusal: the
// failure's arms carry their own evidence — the path searched and the read's
// account — and a collapse to a bare arm name and sentence would lose it.
func (a *shimAdapter) ReadTranscripts(ctx context.Context) (*shimv1.ReadTranscriptsResponse, error) {
	return a.client.ReadTranscripts(ctx, &shimv1.ReadTranscriptsRequest{})
}

// Beat asks the session for one keep-alive now (cachelapse.Keepalives). The shim's refusals are cachelapse.ErrNoSession and
// a *cachelapse.BeatSubmitFailed; its judgment is the success, whole.
func (a *shimAdapter) Beat(ctx context.Context) (*shimv1.SendKeepaliveSuccess, error) {
	return keepaliveAnswer(a.client.SendKeepalive(ctx, &shimv1.SendKeepaliveRequest{}))
}

// keepaliveAnswer maps one SendKeepalive answer onto cachelapse's: the shim's
// refusals are cachelapse.ErrNoSession and a *cachelapse.BeatSubmitFailed, and
// its judgment is the success, whole. The one mapping both beats share.
func keepaliveAnswer(response *shimv1.SendKeepaliveResponse, err error) (*shimv1.SendKeepaliveSuccess, error) {
	if err != nil {
		return nil, err
	}
	if failure := response.GetError(); failure != nil {
		switch kind := failure.GetKind().(type) {
		case *shimv1.SendKeepaliveError_NoSession:
			return nil, cachelapse.ErrNoSession
		case *shimv1.SendKeepaliveError_SubmitFailed:
			return nil, &cachelapse.BeatSubmitFailed{Detail: kind.SubmitFailed.GetDetail()}
		default:
			return nil, &ShimRefusal{Verb: "SendKeepalive", Arm: "unknown", Detail: "the shim refused with an arm this daemon does not name"}
		}
	}
	success := response.GetSuccess()
	if success == nil {
		return nil, fmt.Errorf("workspace: SendKeepalive answered no outcome")
	}
	return success, nil
}

// BeatParked asks the shim for one keep-alive of PARKED, a conversation of
// the workspace no session runs (cachelapse.Keepalives), with Beat's arms.
func (a *shimAdapter) BeatParked(ctx context.Context, parked *shimv1.SendKeepaliveParked) (*shimv1.SendKeepaliveSuccess, error) {
	return keepaliveAnswer(a.client.SendKeepalive(ctx, &shimv1.SendKeepaliveRequest{Parked: parked}))
}

// StandDown arms the client's stand-down latch. See Shim.StandDown.
func (a *shimAdapter) StandDown() bool { return a.client.StandDown() }

func (a *shimAdapter) KillSession(ctx context.Context, force bool) error {
	response, err := a.client.KillSession(ctx, &shimv1.KillSessionRequest{Force: force})
	if err != nil {
		return err
	}
	if failure := response.GetFailure(); failure != nil {
		return &ShimRefusal{Verb: "KillSession", Arm: killSessionArm(failure), Detail: failure.GetDetail()}
	}
	return nil
}

// The compile-time assertions that the two concrete types answer the seams the
// rest of the daemon is wired against.
var (
	_ Sessions = (*Fleet)(nil)
	_ Verbs    = (*verbs)(nil)
)

// adoptBounded dials an already-running shim under the ONE adoption bound
// (`shimclient.DefaultAdoptBound`), and records the attempt on both sides of
// the call.
//
// THE BOUND IS THE WHOLE POINT. `shimclient.bringUp` is a dial ladder with no
// attempt limit, and an adopted client concludes death only when the socket is
// gone AND the workspace lock reads FREE — so a lock that reads HELD for a
// shim whose socket path is gone is redialed forever. The boot sequence has
// bounded its own adoptions since that shape cost a daemon ten hours of
// serving nothing; the fleet's were still unbounded, and the same shape then
// stranded realtest 7's prompt: the queue held it under `session_starting`,
// the background revival called Adopt, and nothing was ever heard from it
// again, so no turn was ever recorded and the tray's own loud drop — which
// exists for exactly this — could not fire.
//
// THE ATTEMPT IS VISIBLE EITHER WAY. Before the fix, the whole of an adoption
// that never finished was one INFO record saying it had begun; a reader could
// not tell "it never happened" from "it is still dialing a socket that is not
// there". Both edges are recorded here, and an adoption that spent its whole
// bound says so as its own cause.
func (f *Fleet) adoptBounded(
	ctx context.Context,
	log dlog.Logger,
	ws ids.WorkspaceID,
	dir, udsPath, why string,
) (shimclient.Client, error) {
	fields := dlog.Context{"socket": udsPath, "reason": why, "bound_ms": f.adoptBound.Milliseconds()}
	log.Info(opBringUp, "adopting an already-running shim under the adoption bound", fields)

	bounded, cancel := context.WithTimeout(ctx, f.adoptBound)
	defer cancel()
	started := f.now()
	client, err := f.deps.Supervisor.Adopt(bounded, ws, dir, udsPath)
	elapsed := f.now().Sub(started)
	fields["elapsed_ms"] = elapsed.Milliseconds()
	if err != nil {
		// THE OVERRUN IS NAMED, not folded into the dial error. "the shim did
		// not answer within the bound" and "the shim refused" send a reader to
		// two different places, and only the caller's context can tell them
		// apart.
		if errors.Is(bounded.Err(), context.DeadlineExceeded) && ctx.Err() == nil {
			log.Error(opBringUp, "the adoption spent its whole bound without an answer", fields)
			return nil, fmt.Errorf(
				"adopt %q: the shim at %q did not answer within %s", ws, udsPath, f.adoptBound)
		}
		return nil, err
	}
	// THE PID IS NAMED HERE, and this is the one record that can name it: the
	// probe two callers up sees a live socket and nothing else, so an adoption
	// is the first moment the daemon learns WHICH process it attached to. A
	// reader correlating an inert survivor's adoption against the spawn that
	// left it -- which is how the 2026-09-13T18:18:41 pair was read at all --
	// needs both pids, and the spawn record already carries its own.
	fields["shim_pid"] = client.PID()
	log.Info(opBringUp, "adopted the running shim", fields)
	return client, nil
}

// OwedWorktreeAwaiter waits until a workspace owes no worktree, bounded
// (internal/owedworktrees), answering why when it could not be made.
type OwedWorktreeAwaiter interface {
	Await(ctx context.Context, ws ids.WorkspaceID) error
}
