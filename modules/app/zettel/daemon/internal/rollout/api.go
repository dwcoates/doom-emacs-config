// Package rollout is the deploy's ACTING half: the daemon handover, the adopt
// rendezvous, the shim bounce engine, the build-staleness bounce, the intent
// manifest and the reload_webapp push. The deploy (internal/deploy) builds and
// decides WHAT is out of date; this package replaces it, each piece WHEN it
// may.
//
// EVERY SHIM BOUNCE GOES THROUGH THE PROMPT QUEUE'S BOUNCE REGISTRY, and so
// does every handover transfer. The queue owns dispatch, so it is the one
// place "the workspace is free" and "replace what serves it" can be decided
// as one step: a free workspace is bounced at once, a busy one is registered
// and taken on its own freeness edge, and nothing waits per workspace here.
// The bounce engine itself deliberately does NOT use Hibernate: it kills
// gracefully and reaps. See ARCHITECTURE.md "rollout".
//
// NO DAEMON-TO-DAEMON CHANNEL. The outgoing and incoming daemons coordinate
// through three things only: the Emacs relay (the announcement and the adopt
// verbs), WSM facts (serving ownership, and the user's selection, which
// internal/selectionfollow carries to the other daemon's roster), and the
// shim-held kernel locks. The
// INTENT MANIFEST is a WSM-adjacent file in the shared state root, not a
// channel: the outgoing daemon writes it and then never reads it again.
package rollout

import (
	"context"
	"errors"
	"fmt"
	"time"

	conversationv1 "zettel/proto/conversation/v1"
	shimv1 "zettel/proto/shim/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/bringup"
	"zettel/daemon/internal/clock"
	"zettel/daemon/internal/creategate"
	"zettel/daemon/internal/deployprogress"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/drain"
	"zettel/daemon/internal/hotreload"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/restarttiming"
	"zettel/daemon/internal/rostermirror"
	"zettel/daemon/internal/sessionlock"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/daemon/internal/shimclient"
	"zettel/daemon/internal/wsm"
)

// RelaunchReason names why the bounce engine was invoked. The engine is one
// path; the reason is what the log and the hold record say.
type RelaunchReason string

// waitsBehindAMerge reports whether an unforced bounce for this reason waits
// for a merge holding the workspace to release it, rather than ending the
// merge's run: true for the replacements nothing is waiting on (a stale build,
// a stale skill set), which owe the session only a fresher process.
func (r RelaunchReason) waitsBehindAMerge() bool {
	return r == ReasonBuildStale || r == ReasonSkillsChanged || r == ReasonRename
}

// carriesWork reports whether a bounce for this reason may hand the session's
// running work to its fresh shim instead of waiting for it to end: true for the
// replacements that want only a fresher shim process. Every other reason wants
// what the vendor process holds gone too (its skills, its account, its
// directory, its dead query), and only its end gives that.
func (r RelaunchReason) carriesWork() bool {
	return r == ReasonBuildStale || r == ReasonShimLogCeiling
}

// movesFirst reports whether the bounce moves the workspace before its
// replacement shim is spawned: a rename's move, which changes the directory
// the shim is spawned in, so it stands the old shim down first and
// prelaunches only once the workspace stands where it moved.
func (r RelaunchReason) movesFirst() bool {
	return r == ReasonRename
}

// The bounce reasons.
const (
	// ReasonBuildStale is the build-staleness bounce: the shim reports a build
	// that is not the installed bundle's.
	ReasonBuildStale RelaunchReason = "build_stale"
	// ReasonSkillsChanged is a session whose vendor's skill set went stale on
	// disk (conversation.v1.SessionSkillsChanged): the vendor loads its skills
	// once, at its start, so only a new process loads the current set.
	// Unforced, like a stale build, it waits for the session's next idle point.
	ReasonSkillsChanged RelaunchReason = "skills_changed"
	// ReasonRestartVerb is an operator's RestartWorkspace.
	ReasonRestartVerb RelaunchReason = "restart_verb"
	// ReasonShimLogCeiling is dlog forcing a process roll after shim.log
	// reached its hard ceiling.
	ReasonShimLogCeiling RelaunchReason = "shim_log_hard_ceiling"
	// ReasonQueryDied is a session whose vendor query died: nothing in the
	// shim restarts a query it lost, so the daemon replaces the shim, and the
	// replacement's resume brings the session back.
	ReasonQueryDied RelaunchReason = "query_died"
	// ReasonHandoverTransfer is a workspace handed to a successor daemon. It is
	// a bounce of what SERVES the workspace (the daemon), not of its shim, and
	// it keeps the workspace drained on this daemon afterwards.
	ReasonHandoverTransfer RelaunchReason = "handover_transfer"
	// ReasonRename is a rename's move (zettel.v1.SetWorkspaceName): the
	// workspace's branch and worktree directory move with its name, which
	// needs its shim down. Unforced, it waits for the session's freeness,
	// and behind a merge holding the workspace.
	ReasonRename RelaunchReason = "rename"
)

// MoveApplier runs and reads the moves renames owe (workspace.Verbs).
type MoveApplier interface {
	// ApplyOwedMove runs the move a rename owes WS; none owed is nothing to
	// do.
	ApplyOwedMove(ctx context.Context, ws ids.WorkspaceID) error
	// MoveOwed reports whether a rename owes WS a move not yet under way.
	MoveOwed(ctx context.Context, ws ids.WorkspaceID) (bool, error)
}

// Ask is what a deploy asks of a handover or a layout restart.
type Ask struct {
	// Force moves every workspace at once, ending running turns.
	Force bool
	// DeployStartedAt is when the asking deploy began. REQUIRED: the
	// manifest carries it to the successor, which times the whole deploy
	// from it once it has taken over (restarttiming.DeployTotal).
	DeployStartedAt time.Time
	// Queued is how long the landing that asked for the deploy waited for it
	// to begin, zero when none did. The manifest carries it to the successor,
	// which states the landing-to-updated total (restarttiming.DeployLandedTotal).
	Queued time.Duration
	// HotReload is the deploy's hot reload card (hotreload.Tracker.Handoff),
	// which the manifest carries to the successor so it goes on drawing it.
	// Empty when the deploy draws no card.
	HotReload []byte
}

// HotReload is the slice of the deploy's hot reload card the rollout tells.
type HotReload interface {
	Resume(handoff []byte)
	TookOver()
	HandoverFailed(why string)
	ShimsJudged()
	ShimJudged(ctx context.Context, ws ids.WorkspaceID, outcome hotreload.ShimOutcome)
	ShimReplaceFailed(ws ids.WorkspaceID, err error)
}

// ErrNoDeployStart refuses a handover or restart asked without the instant
// its deploy began.
var ErrNoDeployStart = errors.New("rollout: a handover or restart is asked by a deploy, which must say when it began")

// Controller is the rollout surface.
type Controller interface {
	// EldersGone answers the latch that closes once no older daemon of this
	// state root runs, so this daemon may do what only the last daemon may.
	EldersGone() <-chan struct{}
	// HandOver begins a blue-green handover: spawn the successor with
	// --joining, announce the stand-down on WatchDaemon, write the intent
	// manifest, and ask the bounce registry to TRANSFER every served workspace
	// — each at its own freeness, independently, or all at once when forced.
	// It answers the handover's ACCEPTANCE; the transfers and the exit run on
	// the daemon's lifetime. It refuses with *ErrAlreadyRollingOut while a
	// handover is in flight, and with ErrJoining on a joining successor.
	HandOver(ctx context.Context, ask Ask) (HandoverAcceptance, error)
	// Restart rolls a fresh build out STOP-THEN-START, for a build whose
	// state layout differs from this one's (a joining successor cannot carry
	// an older layout forward on its read-only handle). Every served
	// workspace's serving stands down through the bounce registry at its own
	// freeness (all at once when forced), its shim detached and left running;
	// then a replacement is spawned on the fresh binary, waiting on the boot
	// claim, and this daemon exits. A restart that cannot finish takes every
	// workspace back and keeps serving. It shares HandOver's one slot and
	// refusals.
	Restart(ctx context.Context, ask Ask) (HandoverAcceptance, error)
	// BounceShim asks the bounce registry to replace one workspace's shim with
	// a fresh one on the installed bundle: at once when nothing is in flight or
	// force is set, else when the workspace's work ends. endWork, when set,
	// ends the work the bounce cuts once the workspace is DRAINED, before the
	// old shim is stood down, so nothing that work's end releases is
	// dispatched to the shim being replaced. done, when set, is told how the
	// bounce ended.
	BounceShim(ctx context.Context, ws ids.WorkspaceID, reason RelaunchReason, force bool, endWork func(context.Context), done func(error)) (bounce.Decision, error)
	// TakeUpOwedMove asks for the move a rename owes a workspace, when one
	// is owed and not under way: the boot's, and every adoption's, take-up
	// of the moves renames recorded.
	TakeUpOwedMove(ctx context.Context, ws ids.WorkspaceID)
	// ShimReported takes one live shim's build report — every shim reports it
	// on the opening diagnostics of every watch — and bounces the shim through
	// the registry when the build is not the installed bundle's. It never
	// blocks its caller, which is a stream router holding its own lock.
	ShimReported(ws ids.WorkspaceID, build string)
	// SettleBoot ends a FRESH boot (never a successor's, whose takeover does
	// the same): every live shim is judged against the installed build, and
	// then every owed landing report is paid, since what this daemon runs
	// carries every landing before it started.
	SettleBoot(ctx context.Context)
	// PreflightSpawn proves this daemon can spawn its own successor: every
	// step of that spawn short of the exec (SuccessorSpawner.Preflight). A
	// joining successor answers a failure, and its boot ends before it
	// serves; a daemon that owns its state opens `successor_spawn_failed`
	// and answers nil, so it serves. Every outcome is recorded under
	// daemon.rollout.spawn_preflight.
	PreflightSpawn(ctx context.Context) error
	// CheckStaleness re-judges a workspace's last reported shim build against
	// the installed bundle, bouncing it through the registry when they differ.
	// It is what a deploy and a mount call; neither waits on the bounce.
	CheckStaleness(ctx context.Context, ws ids.WorkspaceID, force bool) (StaleCheck, error)
	// Joining reports that this daemon is a successor still joining: it serves
	// nothing yet, so it has nothing to deploy onto.
	Joining() bool
	// RollingOut reports whether a handover is in flight, and the workspaces it
	// has not transferred yet.
	RollingOut() ([]ids.WorkspaceID, bool)
	// TookOver closes when this daemon has taken over from the daemon it
	// joined: the edge on which a deploy refused for joining may run.
	TookOver() <-chan struct{}
	// ServesIntake reports whether THIS daemon takes the on-disk intakes (the
	// command-file and held-prompt ingresses): it is not a successor still
	// joining, and no handover or restart of its own is in flight. See
	// internal/intakegate.
	ServesIntake() bool
	// IntakeChanged answers a channel that closes at the next change of
	// ServesIntake's answer: what an intake waits on to start or stop taking
	// entries, instead of asking again on a timer.
	IntakeChanged() <-chan struct{}
	// ServesQueue reports whether THIS daemon's merge queues may advance: no
	// handover of its own is in flight, and, as a successor, it owns a
	// workspace it was handed.
	ServesQueue() bool
	// QueueChanged answers a channel that closes at the next change of
	// ServesQueue's answer.
	QueueChanged() <-chan struct{}
	// ServesWorkspace reports whether THIS daemon serves WS now: it did not
	// hand it to a successor, and, as a successor, it finished adopting it.
	ServesWorkspace(ws ids.WorkspaceID) bool
	// Join is the JOINING daemon's half: read the intent manifest, reconcile it
	// against the kernel locks, arm the rendezvous, and adopt every headless
	// workspace at once. A daemon that is not joining finds no manifest and
	// says so at DEBUG.
	Join(ctx context.Context) error
	// AdoptHost is Emacs's half of the rendezvous, called on the NEW daemon.
	// It completes when every expected participant recorded at announcement
	// has called; a headless daemon expects zero participants and completes at
	// once.
	AdoptHost(ctx context.Context, ws ids.WorkspaceID) error
	// AcceptHanded arms this daemon's rendezvous for WS, a workspace the
	// older daemon OUTGOING is about to move here, with the participants it
	// expects (AcceptHandedWorkspace). A daemon itself handing over is no
	// longer the newest and refuses with ErrNotNewest.
	AcceptHanded(ctx context.Context, ws ids.WorkspaceID, outgoing ids.InstanceID, expected Participants) error
	// AdoptWeb is the webview's half of the same rendezvous. THE WEB SIDE NEVER
	// REDIALS: the reloaded page calls this once at boot, so
	// ErrNoTransferAnnounced is the ORDINARY answer on every non-handover page
	// boot and is recorded at INFO, never as a warning or a fault.
	AdoptWeb(ctx context.Context, ws ids.WorkspaceID) error
	// ReloadWebapp pushes reload_webapp to one workspace's webview.
	ReloadWebapp(ctx context.Context, ws ids.WorkspaceID) error
	// ExpectedParticipants reports who the announcement recorded as owing an
	// adoption call for a workspace, which is what makes the rendezvous
	// terminate.
	ExpectedParticipants(ws ids.WorkspaceID) int
	// RendezvousArmed reports whether this daemon holds an adopt rendezvous
	// for WS that it armed as the JOINING daemon. AN ADOPT CALL FOR SUCH A
	// WORKSPACE IS SERVED HERE, whatever the serving row says: the rendezvous
	// is what the call exists to join, and it decides participants and awaits
	// the incumbent's release itself. The outgoing daemon's own entry
	// (servedHere) does not count: it is armed at announcement by the daemon
	// handing the workspace over, and a call there is served by the
	// incumbent's own standing rules.
	RendezvousArmed(ws ids.WorkspaceID) bool
	// Standing answers a workspace's SERVING STANDING on this daemon, which is
	// what every per-workspace rpc refuses on before it delegates. The two
	// non-owned standings are the two the rollout itself creates: a workspace
	// transferred away, and one a joining daemon has not adopted yet.
	Standing(ws ids.WorkspaceID) Standing
	// AwaitAdopted waits, within Deps.AdoptionWaitBound, until WS's standing is
	// no longer not_yet_adopted, and answers the standing it reached. A
	// request the incumbent sent on to this daemon mid-adoption waits for
	// the adoption rather than being refused. A bound that fires is an
	// ERROR, answered with the standing still not_yet_adopted.
	AwaitAdopted(ctx context.Context, ws ids.WorkspaceID) (Standing, error)
	// SuccessorAddress answers the address a transferred workspace moved to,
	// empty when no handover is in flight.
	SuccessorAddress() string
	// Created records that THIS daemon minted the workspace (a create's
	// registration): it is owned here from that moment, so no standing a
	// rollout derives ever answers it not_yet_adopted on its own daemon.
	Created(ws ids.WorkspaceID)
	// IncumbentAddress answers the address of the daemon that serves the
	// workspaces this joining daemon has not adopted yet, which is
	// `not_yet_adopted{address}`'s only field. It is empty once the incumbent
	// has exited (the takeover is done, or the incumbent died), and on a
	// daemon that never joined: then nothing but this daemon serves.
	IncumbentAddress() string
	// Reconcile reads the intent manifest against the kernel locks actually
	// held and answers one disposition PER SESSION. PRESERVED, ROLLED, DIED
	// and UNKNOWN are never collapsed and never counted.
	//
	// survivors.Adopted is the SESSIONS whose surviving shim this boot adopted
	// — never an inert survivor. A shim takes the workspace lock at StartSession and not
	// at process start (agent-shim/claude/shim/src/engine/session.ts, "it lands
	// HERE rather than at process start because an inert shim owns no
	// conversation"), so a live shim whose lock reads FREE carries NO SESSION:
	// there is no process whose survival could be judged, exactly as for a
	// manifest entry that reads IntentNoSession. The boot passes only the
	// lock-held survivors, and passing an inert one would raise a fault over a
	// workspace that never had a session to lose.
	//
	// AN ADOPTED SESSION NEVER RECORDS bounce_unknown: its adoption accounts
	// for it (PRESERVED), with a manifest or without one.
	//
	// With NO MANIFEST — a crash or a force-kill, where the outgoing daemon
	// never stood down — each session in survivors.Unadopted (the lock says it
	// may survive, and this boot did not adopt it) is one whose bounce nobody
	// accounted for, and BOUNCE ACCOUNTABILITY says which sessions were left
	// unaccounted is surfaced per workspace rather than passed over, so each
	// gets an OPEN bounce_unknown fault.
	Reconcile(ctx context.Context, survivors Survivors) ([]Disposition, error)
	// TakeUpCarries is a FRESH boot's half of a carried move: every carry the
	// outgoing daemon named in the reconciled manifest wrote is read and
	// retired, and each adopted workspace's is taken up -- the queue memory
	// installed and a carried cold gate raised again -- BEFORE the boot
	// releases the outgoing daemon's holds, whose drain runs the carried
	// memory ahead of the held prompts. A carry that cannot be listed or read
	// fails the boot: the daemon would not know what the queue held. A part
	// that cannot be installed is ERROR and the boot goes on, as a successor's
	// adoption drains the held prompts without it.
	TakeUpCarries(ctx context.Context, adopted []ids.WorkspaceID) error
	// FinishCarries runs, once the boot has released the outgoing daemon's
	// holds, what each taken-up carry leaves for after the drain: the held
	// prompts' verdicts re-judged and the carried shim replacements asked for.
	FinishCarries(ctx context.Context)
}

// HandoverAcceptance is a handover that was ACCEPTED and is under way. It is
// not a completion: every transfer waits on its workspace's freeness unless
// the handover was forced.
type HandoverAcceptance struct {
	// Workspaces is how many workspaces the handover transfers.
	Workspaces int
	// Busy is how many of them were NOT free at acceptance.
	Busy int
	// Forced reports that the transfers do not wait.
	Forced bool
}

// StaleCheck is what one staleness judgement found.
type StaleCheck struct {
	// Stale reports that the shim's reported build is not the installed
	// bundle's (or that it reported none).
	Stale bool
	// Reported and Installed are the two builds compared.
	Reported, Installed string
	// Bounce is the registry's decision when Stale; zero otherwise.
	Bounce bounce.Decision
	// Skipped names why a stale shim was not bounced again: its bounce for this
	// very build already ran and the relaunched shim still reports it
	// (SkippedAlreadyBounced), or that bounce is still registered or running
	// (SkippedBounceInFlight).
	Skipped string
}

// Deps are the controller's collaborators.
// LandingReports tells the workspaces whose landings a deploy carries that it
// ended (landingreports.Service.DeployEnded).
type LandingReports interface {
	DeployEnded(ctx context.Context, coveredOnly bool, deployErr error)
}

type Deps struct {
	// Reports pays the landing reports a deploy covered, once the shims this
	// daemon serves have been judged against the build it installed.
	Reports LandingReports
	// SelfExe is the daemon binary a successor is spawned from.
	SelfExe string
	// SelfAddress is this daemon's own `127.0.0.1:<port>`, handed to the
	// successor as --joining and never inferred by it.
	SelfAddress string
	// IncumbentAddress is the `127.0.0.1:<port>` of the daemon this one joins
	// (its --joining value), empty for a daemon that boots as the incumbent.
	// It is what a not_yet_adopted refusal names while the incumbent still
	// serves the workspace (Controller.IncumbentAddress).
	IncumbentAddress string
	// SharedAddress answers the shared address this daemon advertises when
	// the daemons share one through their socket holder, "" when they do
	// not (docs/investigations/2026-11-18-stable-sockets-design.md). Every
	// address a CLIENT is told -- the stand-down announcement, a transfer's
	// page reload -- is it when set: a client never learns a daemon's
	// private address, which closes with its daemon. Required.
	SharedAddress func() string
	// DialIncumbentRoster opens the incumbent's WatchWorkspaceRoster stream
	// (rostermirror.DialIncumbent), and IncumbentArms installs the status
	// arms the mirror reads off it (sidebar.Resolver.SetIncumbentArms). A
	// JOINING daemon draws each workspace it has not adopted yet from its
	// incumbent's own row (Join). NextRosterPublication tells its callback
	// the revision of the next roster this daemon publishes
	// (sidebar.Resolver.NotifyNextPublication), which the mirror marks as the
	// first after the incumbent's roster stream ended. All three are required
	// beside IncumbentAddress.
	DialIncumbentRoster   rostermirror.Dial
	IncumbentArms         func(arms map[ids.WorkspaceID]string)
	NextRosterPublication func(fn func(revision uint64))
	// Instance identifies this daemon process for serving ownership.
	Instance ids.InstanceID
	// StateDir is the state root; the successor reports its address in it.
	StateDir string
	// IntentManifest is the stand-down manifest path.
	IntentManifest string
	// DB holds the lease, serving ownership, the session facts the manifest is
	// built from, and the fault records the accounting writes.
	DB wsm.DB
	// Spawner starts the successor and waits for it to report its address.
	Spawner SuccessorSpawner
	// Announcer publishes the WatchDaemon shutdown announcement.
	Announcer Announcer
	// Pusher relays the per-workspace handover and webapp pushes.
	Pusher WorkspacePusher
	// PublishHost recomposes and republishes one workspace's HOST view. The
	// restart-pending hold is the composer's `restarting` arm, and the server
	// cannot see a lease taken or released. Nil means no host surface.
	PublishHost func(ids.WorkspaceID)
	// Participants is the expected-participant snapshot: who holds a
	// workspace's two per-workspace streams at announcement.
	Participants ParticipantSource
	// Quiesce holds ALL intake for one workspace: from the transfer notice on,
	// this daemon does no work for it.
	Quiesce QuiesceFunc
	// DrainIntake releases the held intake IN ORDER once the successor owns the
	// workspace.
	DrainIntake DrainIntakeFunc
	// LeaseChanged tells the prompt queue a workspace's lease set changed, so
	// it re-evaluates every standing hold against it. RELEASING THE RESTART
	// HOLD IS WHAT UN-STAMPS THE INTAKE, and the release alone does not reach
	// the queue: without this hook a bounce leaves the intake held forever.
	LeaseChanged LeaseChangedFunc
	// Bounces is the prompt queue's per-workspace BOUNCE REGISTRY. Every shim
	// bounce and every handover transfer is asked of it: it decides when, under
	// the same lock it dispatches under.
	Bounces BounceRegistry
	// Freeness answers a workspace's freeness right now — for the handover's
	// acceptance count only. Nothing here WAITS on freeness: the registry does.
	Freeness Freeness
	// Shims is how the controller reaches the shim fleet.
	Shims ShimFleet
	// Merges moves a workspace's merges with the workspace: a transfer
	// suspends the merge at a stopping point before the shim is detached, and
	// the adopting daemon -- the successor, or this one taking a transfer back
	// -- resumes it at its recorded step. Required.
	Merges MergeMover
	// Moves runs the move a rename owes a workspace once its rename bounce
	// has stood the shim down (workspace.Verbs.ApplyOwedMove), and reads
	// whether one is owed, so an adoption takes an owed move up. Required.
	Moves MoveApplier
	// QueuedCreates takes up the creates the outgoing daemon held for the
	// network, at the takeover: until then they are still its own. Required.
	QueuedCreates QueuedCreateRecovery
	// LockProbe probes a workspace's shim-held kernel lock. It is what makes a
	// headless transfer and the bounce accounting possible without any channel.
	LockProbe LockProbeFunc
	// StartSession brings one workspace's session up through the one path
	// every bring-up takes (workspace.Fleet.Start). A successor that comes to
	// serve an open workspace with no shim behind it -- handed over with a
	// free lock, or never handed over at all -- starts its session through
	// it, so the workspace's feed draws its history with no prompt needed.
	// Required.
	StartSession bringup.StartFunc
	// BringingUp raises or lowers the roster's bring-up marker
	// (sidebar.Resolver.SetBringingUp) around those starts, so the row reads
	// as starting rather than idle and usable while nothing is behind it.
	// Required.
	BringingUp func(ws ids.WorkspaceID, underWay bool)
	// Replacing raises or lowers the fact that a relaunch is replacing the
	// workspace's shim (footer and sidebar SetReplacing): raised before the
	// old shim's stand-down, lowered once the relaunch has ended, however it
	// ended, so the stand-down's dead link is never drawn as a fault.
	// Required.
	Replacing func(ws ids.WorkspaceID, replacing bool)
	// FactsSettled declares a workspace's own facts established
	// (sidebar.Resolver.SettleFacts), each by the event that establishes them:
	// an adoption once the rest of it, past ownership, has run; a session the
	// takeover starts once its start has ended; and a workspace the orphan
	// pass starts nothing for once the pass decided so. Required.
	FactsSettled func(ws ids.WorkspaceID)
	// OweFacts raises or lowers the fact that an adoption of a workspace
	// under way owes its facts (sidebar.Resolver.OweFacts): raised as the
	// adoption begins, lowered on every path that ends before ownership.
	// Required.
	OweFacts func(ws ids.WorkspaceID, owed bool)
	// ServingSettled is told once this daemon owns every workspace it serves
	// and the sessions it started are up: at a fresh boot's settle
	// (SettleBoot) and once a successor's takeover settled. What a previous
	// daemon held only in memory is derived again there from the durable
	// state (drain.Controller.ResumeFolded). Required.
	ServingSettled func(ctx context.Context)
	// PublishViews republishes a workspace's whole views once it is owned.
	PublishViews PublishViewsFunc
	// StateUnreported tells every status surface whether a shim taken back
	// after a failed handover has re-reported its session state (unreported
	// true) — the degraded rung, turquoise and usable (owner ruling,
	// 2026-09-28). A session start lifts it on the surfaces themselves. Nil
	// in tests that do not observe it.
	StateUnreported StateUnreportedFunc
	// WriteDaemonAddr writes daemon.addr. A joining daemon calls it ONLY once
	// every workspace is adopted, and otherwise never writes it.
	WriteDaemonAddr WriteDaemonAddrFunc
	// AwaitBootClaim returns once this daemon HOLDS the boot claim, which the
	// outgoing daemon releases by exiting (daemonaddr.Claim.AwaitBootClaim).
	// A successor takes over on it: the wait is the kernel's, never a poll,
	// so the takeover follows the incumbent's exit at once. Required whenever
	// WriteDaemonAddr is set.
	AwaitBootClaim AwaitBootClaimFunc
	// YieldBootClaim gives the boot claim to the successor once this daemon's
	// handover has finished its transfer pass, while this daemon keeps
	// serving what is still busy here (daemonaddr.Claim.Yield). Nil in tests
	// that observe no yield.
	YieldBootClaim func() error
	// LiveElders answers the daemons older than this one still running on
	// its state root (daemonaddr.LiveOthers), and AwaitElders returns once
	// each of them has ended (daemonaddr.AwaitGone). What only the last
	// daemon may do waits on them: contract steps, recovering shims no daemon
	// owns, the creates an outgoing daemon held for the network. Nil in tests
	// with no elders.
	LiveElders  func() ([]string, error)
	AwaitElders func(ctx context.Context, elders []string) error
	// NewestDaemon answers the address daemon.addr advertises now: the newest
	// daemon of the state root (daemonaddr.ReadAdvertisement). AnnounceHanded
	// tells the daemon at an address that OUTGOING, this daemon, is about to
	// move WS there with EXPECTED participants (AcceptHandedWorkspace); it
	// answers ErrNotNewest when that daemon hands over itself. Both nil in
	// tests whose handovers have one successor.
	NewestDaemon   func() (string, error)
	AnnounceHanded func(ctx context.Context, address string, ws wsm.Workspace, outgoing ids.InstanceID, expected Participants) error
	// ShimBuild answers the INSTALLED shim bundle's build: the content hash a
	// fresh spawn would report. It is the staleness authority every reported
	// build is judged against.
	ShimBuild ShimBuildFunc
	// ColdGate raises the ordinary cold gate when a resume answers `cold`.
	ColdGate ColdGateFunc
	// Progress is the footer's update line. A SUCCESSOR says `updated` on it
	// once it has taken over from a deploy's handover (the old daemon's
	// streams ended at the transfer), and an incumbent whose handover or
	// restart cannot finish takes the deploy's line down.
	Progress deployprogress.Sink
	// StandDrainAside gives this daemon's exit to a handover or restart: no
	// scheduled drain stops the daemon from its answer until StandDrainBack.
	// It refuses when the daemon is already exiting for one. REQUIRED.
	StandDrainAside func() error
	// StandDrainBack lets a scheduled drain fire again once a handover was
	// abandoned. REQUIRED.
	StandDrainBack func()
	// Exit performs the daemon's orderly exit after the last transfer.
	Exit ExitFunc
	// ExpectedOutage is the bounded outage the announcement states, so clients
	// size their quiet window instead of reading the link death as unexplained.
	ExpectedOutage time.Duration
	// AdoptionWindow is how long the OUTGOING daemon gives an adoption before
	// recording the workspace's own fault. Expiry is remediated as it comes up:
	// there is deliberately no abort and no retry machinery.
	AdoptionWindow time.Duration
	// Creates is the create gate. A handover or restart closes it and waits
	// every create in flight out before it lists what this daemon serves, and
	// reopens it when it ends with this daemon still serving (creategate).
	// REQUIRED.
	Creates *creategate.Gate
	// AdoptAwaitsParticipants is a TEST RUN'S seam
	// (EnvTestAdoptAwaitsParticipants): the successor's own adoption of a
	// workspace that names participants waits until every one of them has
	// called, which holds the transferred-but-not-adopted gap open for a test
	// that observes it. A live daemon never sets it: there no participant
	// holds an adoption (adoptClaimed).
	AdoptAwaitsParticipants bool
	// HoldoutWarnEvery is the cadence a handover waiting on busy workspaces
	// names them at. A never-free workspace is waited on FOREVER; this is only
	// how often it is named.
	HoldoutWarnEvery time.Duration
	// StandDownWindow is how long a gracefully killed shim has before the
	// force-kill. Its expiry is a LOUD log, not an invariant.
	StandDownWindow time.Duration
	// StandDownCallBound bounds the stand-down's KillSession call itself.
	// Zero means drain.DefaultStandBound, which contains the shim's own
	// teardown worst case; it is a field so a hung shim is exercised without
	// waiting the real bound out.
	StandDownCallBound time.Duration
	// AdoptionWaitBound bounds AwaitAdopted (DefaultAdoptionWaitBound when
	// zero).
	AdoptionWaitBound time.Duration
	// ReadyBound bounds the wait for a spawned successor to prove it is
	// serving (Successor.Ready). Zero means DefaultReadyBound.
	ReadyBound time.Duration
	// FactsBound bounds a successor's wait, on every dialed adoption, for the
	// adopted shim to re-announce its session facts. A MID-WORK adoption
	// whose shim does not is refused, and the incumbent transfers the
	// workspace at freeness; a free one is adopted with the lateness recorded
	// at ERROR. Zero means DefaultFactsBound.
	FactsBound time.Duration
	// Clock is the controller's view of time.
	Clock Clock
	// Restarts records how long shim replacements, transfers, a successor's
	// takeover and its sessions' starts took (internal/restarttiming).
	// runtimemetrics.Surface is the production one.
	Restarts restarttiming.Recorder
	// HotReload is the deploy's hot reload card (hotreload.Tracker): a
	// successor takes the card its deploy handed over and draws it on once it
	// has taken over, every shim judgement is told to it, and an incumbent
	// whose rollout cannot finish fails it. Required.
	HotReload HotReload
	// Reconnects is told which workspaces' streams a handover being joined
	// expects back, so each one's return is timed. REQUIRED.
	Reconnects *restarttiming.Reconnects
	// Lifetime is the daemon's serving lifetime. Work the controller runs past
	// the rpc that started it ends with it. Nil leaves such work bounded by the
	// process alone.
	Lifetime context.Context
	// Log is the controller's logger.
	Log dlog.Surfaces
}

// MergeMover is the slice of the merge orchestrator a handover moves a
// workspace's merges through (merge.Orchestrator's SuspendForTransfer and
// AdoptWorkspace).
type MergeMover interface {
	// SuspendForTransfer brings the workspace's merge to a stopping point and
	// stops this daemon running any merge of it.
	SuspendForTransfer(ctx context.Context, ws ids.WorkspaceID) error
	// AdoptWorkspace takes every merge of a workspace this daemon now serves
	// from its durable rows, resuming an admitted one at its recorded step.
	AdoptWorkspace(ctx context.Context, ws ids.WorkspaceID) error
	// ReviewQueues reads every repository's merge queue again from its
	// durable rows and offers each to this daemon's pump. The takeover asks
	// it once the outgoing daemon is gone: a queue change that daemon made
	// while both served (a resume) reached only its own pump. It leaves
	// alone every merge of a workspace HANDEDLATER names: the handover's
	// adoptions finish after the takeover, and each hands its workspace's
	// merges here through AdoptWorkspace; taken up by the review first, a
	// merge was resumed before its workspace's session had arrived and its
	// wait on the repairing turn found none (2026-11-26 16:44:14,
	// persistent-wifi-service).
	ReviewQueues(ctx context.Context, handedLater func(ids.WorkspaceID) bool) error
	// ServingWidened tells the merge queue this daemon now serves workspaces
	// no adoption of its own told it of (AdoptWorkspace): joining mode's end
	// at the takeover, and the stragglers marked owned. Its deploy check
	// runs again for the rounds it passed over while their leads were
	// not served here.
	ServingWidened(ctx context.Context)
	// ReturnPausedMerges puts the workspace's merge a handover paused back
	// at its place in line: the workspace waits on this daemon for its work
	// to end, and its merge must not hold the queue the successor serves.
	ReturnPausedMerges(ctx context.Context, ws ids.WorkspaceID) error
	// Drain suspends every merge this daemon still runs and waits, within
	// its own bound, for each to let go. The handover asks it before its
	// exit: a merge of a workspace no transfer moved (one with no session)
	// is still running here, and the successor takes over -- and reviews
	// every queue -- the moment this daemon's shutdown begins.
	Drain(ctx context.Context)
}

// QueuedCreateRecovery takes up the creates a previous daemon held for the
// network (workspace.Verbs.RecoverQueuedCreates).
type QueuedCreateRecovery interface {
	RecoverQueuedCreates(ctx context.Context) error
}

// BounceRegistry is the prompt queue's bounce registry, as the rollout asks it.
type BounceRegistry interface {
	// RequestBounce asks for one workspace to be bounced; see
	// promptqueue.Queue.RequestBounce.
	RequestBounce(ctx context.Context, ws ids.WorkspaceID, req bounce.Request) (bounce.Decision, error)
	// EndKeptDrain ends the drain a handover transfer left standing, once
	// this daemon has taken the workspace back; see
	// promptqueue.Queue.EndKeptDrain.
	EndKeptDrain(ws ids.WorkspaceID)
	// SealMove takes, for a running transfer, what the queue holds for the
	// workspace only in memory and the replacements the move carries; see
	// promptqueue.Queue.SealMove.
	SealMove(ctx context.Context, ws ids.WorkspaceID) (bounce.Handoff, []bounce.Request, error)
	// UnsealMove puts a seal's memory back for a move that did not land.
	UnsealMove(ctx context.Context, ws ids.WorkspaceID, handoff bounce.Handoff) error
	// AdoptHandoff installs the carried queue memory on the adopting daemon.
	AdoptHandoff(ctx context.Context, ws ids.WorkspaceID, handoff bounce.Handoff) error
	// RejudgeHeld re-judges the held prompts whose verdicts the seal
	// superseded, against the adopted shim's running turn.
	RejudgeHeld(ctx context.Context, ws ids.WorkspaceID) error
}

// ShimBuildFunc answers the installed shim bundle's content hash.
type ShimBuildFunc func() (string, error)

// SuccessorSpawner starts the blue-green successor and waits for it to report
// its address.
type SuccessorSpawner interface {
	// Spawn starts `<self exe> --joining <incumbent address>` with THIS
	// process's environment and returns the successor once it has reported its
	// address. The report travels through <state>/joining.addr, which the
	// successor writes atomically the moment its listener is bound.
	//
	// WHOEVER HOLDS A NON-NIL SUCCESSOR OWNS ITS LIFETIME. Spawn answers one
	// whenever it started a process -- alongside an error too, when the process
	// started and never reported -- so no path out of a spawn leaves a joining
	// daemon running with nothing holding it. A nil Successor means no process
	// was started.
	Spawn(ctx context.Context, incumbentAddress string) (Successor, error)
	// SpawnReplacement starts `<self exe> --replacing` -- an ORDINARY daemon,
	// not a joining one -- with this process's environment and answers its
	// pid once it is started. It waits on the boot claim this process holds,
	// so it opens the state only after this process has exited. The process
	// outlives this one by design and is never stopped by it.
	SpawnReplacement(ctx context.Context) (int, error)
	// Preflight runs every step of the successor spawn this daemon would make,
	// told selfAddress as its incumbent, EXCEPT the exec: the binary, the argv
	// and the environment, through the same preparation Spawn uses, so it
	// cannot pass where Spawn would fail before its exec. It starts nothing
	// and changes nothing. Controller.PreflightSpawn is its one caller.
	Preflight(selfAddress string) error
}

// Successor is one spawned successor daemon: the address it reported, and the
// handle that stops it.
//
// A HANDOVER THAT FAILS AFTER THE SPAWN STOPS ITS SUCCESSOR. Left running, the
// successor waits in joining for a manifest that never comes, the next deploy
// spawns a second one beside it, and the two poll the same manifest path and
// race for every workspace. One that SUCCEEDS is never stopped: the successor
// outlives this process by design.
type Successor interface {
	// Address is the successor's own `127.0.0.1:<port>`, as it reported it;
	// empty when it never reported one.
	Address() string
	// PID is the successor's process id, for the records that name it.
	PID() int
	// Ready answers nil ONLY once the successor has proven it is serving: a
	// real DaemonHealth round trip on its reported address. A reported
	// address is not that proof -- it is written the instant the listener is
	// bound, before the successor has opened its state or reached its server.
	// It answers *SuccessorExitedError when the process ends first, and an
	// error wrapping ctx's when the bound runs out first.
	Ready(ctx context.Context) error
	// Stop ends the successor and returns nil ONLY once the process is
	// confirmed gone (reaped). An error means it may still be running, and the
	// caller must go on treating it as alive.
	Stop(ctx context.Context) error
}

// Announcer publishes this daemon's WatchDaemon shutdown announcement.
type Announcer interface {
	// ShutdownAnnounced publishes the stand-down, address and all.
	ShutdownAnnounced(push *zettelv1.DaemonShutdownAnnounced)
}

// WorkspacePusher relays the per-workspace pushes of a rollout. Both are
// PUSHES, never terminal frames: the client cancels its own streams after
// acting.
type WorkspacePusher interface {
	// PushTransferred pushes `transferred` on the workspace's HOST stream and
	// `transferred{address}` on its WEB stream. The address rides the web arm
	// because a webview has no daemon-level stream to have learned it from.
	PushTransferred(ws ids.WorkspaceID, successorAddress string)
	// RetractTransferred withdraws the standing `transferred` notice once the
	// workspace is taken back, so it is neither replayed to a participant
	// that attaches here again nor left to swallow the next transfer's
	// identical notice.
	RetractTransferred(ws ids.WorkspaceID)
	// PushReloadWebapp pushes the EMPTY reload_webapp arm on the workspace's
	// host stream: no address rides it, because the daemon is not changing.
	PushReloadWebapp(ws ids.WorkspaceID)
	// EndPageStreams ends every web page's stream this daemon holds with its
	// planned ending, once the successor accepts on the shared address: the
	// handover's promotion, after which a page's one reattach can reach only
	// the successor.
	EndPageStreams()
}

// ParticipantSource answers who holds a workspace's two per-workspace streams.
// The snapshot is taken AT ANNOUNCEMENT and is what makes the rendezvous
// terminate.
type ParticipantSource interface {
	// Participants reports which of the workspace's two streams have a holder
	// right now.
	Participants(ws ids.WorkspaceID) Participants
}

// Participants is one workspace's stream occupancy. The HOST side is Emacs,
// which is singular. The WEB side is one slot however many webviews are open:
// the ruling is that the reloaded page's first AdoptWebWorkspace, from any
// connection, satisfies it.
type Participants struct {
	// Host reports whether a WatchHostWorkspace stream is held.
	Host bool
	// Web reports whether a WatchWebWorkspace stream is held.
	Web bool
}

// Count is how many adoption calls the pair owes.
func (p Participants) Count() int {
	n := 0
	if p.Host {
		n++
	}
	if p.Web {
		n++
	}
	return n
}

// QuiesceFunc holds ALL intake for one workspace: queue, views, anything. From
// the transfer notice on the outgoing daemon does no work for it.
//
// It answers the lease it TOOK, empty when another holder's lease already held
// the intake: a transfer that fails, or whose adoption window expires, releases
// exactly that lease and never another holder's.
type QuiesceFunc func(ctx context.Context, ws ids.WorkspaceID) (ids.LeaseID, error)

// LeaseChangedFunc re-evaluates one workspace's standing holds against its new
// lease set. It is promptqueue.Queue.OnLeaseChanged.
type LeaseChangedFunc func(ws ids.WorkspaceID)

// DrainIntakeFunc releases a quiesced workspace's held intake IN ORDER, on the
// daemon that now owns it. hold is the lease the incumbent's quiesce took, as
// its carry names it (Carry.Hold): empty when it took none, nil when the
// incumbent predates the field.
type DrainIntakeFunc func(ctx context.Context, ws ids.WorkspaceID, hold *ids.LeaseID) error

// PublishViewsFunc republishes one workspace's whole views after adoption, so
// the re-attaching clients land on fresh state rather than on nothing.
type PublishViewsFunc func(ctx context.Context, ws ids.WorkspaceID) error

// StateUnreportedFunc states whether a taken-back shim's session state is
// still unreported.
type StateUnreportedFunc func(ws ids.WorkspaceID, unreported bool)

// WriteDaemonAddrFunc writes daemon.addr. It exists as a hook because a
// JOINING daemon must not write it until it owns every workspace.
type WriteDaemonAddrFunc func(ctx context.Context) error

// AwaitBootClaimFunc returns once this daemon holds the boot claim, or ctx's
// error when ctx ends first.
type AwaitBootClaimFunc func(ctx context.Context) error

// ColdGateFunc raises the ordinary cold gate for a resume that answered `cold`.
type ColdGateFunc func(ctx context.Context, ws ids.WorkspaceID, cold *conversationv1.SessionCold) error

// ExitFunc performs the daemon's orderly exit.
type ExitFunc func(ctx context.Context) error

// LockProbeFunc probes one workspace's shim-held kernel lock. StateUnknown is
// NEVER read as free.
type LockProbeFunc func(workspaceDir string) (sessionlock.State, error)

// Freeness answers a workspace's freeness right now.
type Freeness interface {
	// Free reports freeness right now: no turn in flight and no live detached
	// work.
	Free(ws ids.WorkspaceID) bool
}

// ShimFleet is how the controller reaches the shim processes. It is a hook
// rather than the supervisor itself because the socket paths, the account root
// and the log sink belong to the component that spawns shims for every other
// reason too.
type ShimFleet interface {
	// Client answers the workspace's current shim client, false when none is
	// up.
	Client(ws ids.WorkspaceID) (shimclient.Client, bool)
	// RecordEndedUnlessHeld records the end of the workspace's session, as
	// KIND with DETAIL, unless the fleet holds a session for it, the check
	// and the write one step under the lock that orders every terminal write
	// against the fleet's map (workspace.Fleet.terminalMu).
	RecordEndedUnlessHeld(ctx context.Context, log dlog.Logger, ws ids.WorkspaceID, kind, detail string) error
	// Prelaunch brings up a NEW shim for the workspace on a fresh socket,
	// INERT BY CONSTRUCTION: connected but with no session started, so it
	// coexists with the old one indefinitely.
	Prelaunch(ctx context.Context, ws ids.WorkspaceID) (shimclient.Client, error)
	// Install makes c the workspace's shim client, retiring whatever was there.
	Install(ctx context.Context, ws ids.WorkspaceID, c shimclient.Client) error
	// HoldStarts holds the workspace's starts off until the answered release
	// is called: a start asked meanwhile waits, then finds the session the
	// holder brought up. The relaunch holds it from the stand-down through
	// the resume.
	HoldStarts(ws ids.WorkspaceID) (release func())
	// CarryHeldBack answers why the workspace's running session may not move
	// to a shim prelaunched now, empty when it may.
	CarryHeldBack(ctx context.Context, ws ids.WorkspaceID) (string, error)
	// HoldVerbs has every verb that asks for the workspace's shim wait until
	// the release is called, so none reaches a shim letting its session go.
	// The release may be called more than once.
	HoldVerbs(ws ids.WorkspaceID) (release func())
	// LetGo tells the session's watcher that its shim let the session go, so
	// that shim's exit is not read as the session's end. TakeUp or Lost
	// follows.
	LetGo(ws ids.WorkspaceID)
	// TakeUp has c take over the running session DETACHED names and makes c
	// the workspace's shim, its watcher and every wait on it kept. An error
	// leaves the fleet as it was and c the caller's to end; ErrTakenAway says
	// a stop took the session meanwhile, and c is ended.
	TakeUp(ctx context.Context, ws ids.WorkspaceID, c shimclient.Client, detached *shimv1.DetachedSession) error
	// Lost tells the session's watcher that no shim took the let-go session
	// up, for REASON: its work ended, as a dead shim's does.
	Lost(ws ids.WorkspaceID, reason string)
	// Adopt dials the workspace's ALREADY RUNNING shim without spawning — the
	// successor's half of a transfer, and a crash boot's surviving process.
	Adopt(ctx context.Context, ws ids.WorkspaceID) (shimclient.Client, error)
	// StandDown ends the workspace's session and stops its shim, THROUGH THE
	// FLEET rather than through the client. The fleet is what tells the
	// session watcher first, and a watcher that has not been told reads this
	// daemon's own act as a transport fault: it records a severing at ERROR,
	// marks the link degraded, and reopens watches at a shim the next line is
	// about to stop.
	StandDown(ctx context.Context, ws ids.WorkspaceID) error
	// HandOver closes the workspace's watches and detaches its shim, leaving
	// the process running for the successor; false when there is no session.
	HandOver(ws ids.WorkspaceID) (bool, error)
	// Reclaimed gives a handed-over workspace back: after it, a start on the
	// workspace serves it here again.
	Reclaimed(ws ids.WorkspaceID)
	// Resume runs StartSession(resume) on c. A cold context is an ANSWER, not
	// an error: it comes back on Resumed.Cold for the ordinary cold gate.
	Resume(ctx context.Context, ws ids.WorkspaceID, c shimclient.Client) (Resumed, error)
	// AwaitFacts blocks until the adopted watcher has taken up the session
	// facts the shim re-announced, or ctx ends: a mid-work adoption lets no
	// held prompt go before it knows the turn in flight.
	AwaitFacts(ctx context.Context, ws ids.WorkspaceID) error
	// ColdGateStanding answers the facts of a cold gate standing on the
	// workspace, false when none stands: the carry takes it across.
	ColdGateStanding(ws ids.WorkspaceID) (*conversationv1.SessionCold, bool)
	// WatchPointers answers the newest pointer each of the workspace's watches
	// was served, false when this daemon never watched it: the carry takes
	// them across, so the successor's watches catch up from them.
	WatchPointers(ws ids.WorkspaceID) (sessionwatcher.Pointers, bool)
	// ResumeWatchesFrom has the workspace's next watcher catch up from FROM,
	// the pointers its incumbent was served, rather than open tail_only.
	ResumeWatchesFrom(ws ids.WorkspaceID, from sessionwatcher.Pointers)
	// AdoptParked dials a running shim parked at its cold gate, holds it with
	// no watcher, and raises the carried gate on this daemon.
	AdoptParked(ctx context.Context, ws ids.WorkspaceID, cold *conversationv1.SessionCold) (shimclient.Client, error)
	// StandDownInert adopts and stands down, under the workspace's start
	// gate, the inert survivor of a workspace this daemon serves with no shim
	// -- a process listening whose lock reads free -- answering its pid and
	// true once it is stood down, and false when no survivor is there: no
	// listener, or a client this daemon's own bring-up holds
	// (workspace.Fleet.StandDownInert).
	StandDownInert(ctx context.Context, ws ids.WorkspaceID) (int, bool, error)
	// RaiseCarriedColdGate raises a carried cold gate over the parked shim a
	// fresh boot already adopted: the boot's adoption dials it, the gate is
	// daemon memory the carry brought across.
	RaiseCarriedColdGate(ctx context.Context, ws ids.WorkspaceID, cold *conversationv1.SessionCold) error
}

// Resumed is what a resume answered.
type Resumed struct {
	// Cold is set when the resume answered `cold` and nothing was resumed.
	Cold *conversationv1.SessionCold
}

// Clock is the controller's view of time; see internal/clock.
type Clock = clock.Clock

// SystemClock is the production Clock.
type SystemClock = clock.System

// The rendezvous refusals. Each is one arm of AdoptHostWorkspaceError and
// AdoptWebWorkspaceError; the server maps them onto the typed arm.
var (
	// EnvTestAdoptAwaitsParticipants names the test-run seam behind
	// Deps.AdoptAwaitsParticipants: "1" sets it, and only a test run may.
	EnvTestAdoptAwaitsParticipants = "ZETTEL_TEST_ADOPT_AWAITS_PARTICIPANTS"
	// ErrNoTransferAnnounced is the ORDINARY answer on every non-handover boot:
	// no transfer was announced for this workspace.
	ErrNoTransferAnnounced = errors.New("rollout: no transfer was announced for this workspace")
	// ErrParticipantNotExpected is a caller whose stream was not open at
	// announcement.
	ErrParticipantNotExpected = errors.New("rollout: this participant's stream was not open at announcement")
	// ErrNotYetAdopted is answered while adoption is still in progress.
	ErrNotYetAdopted = errors.New("rollout: this workspace is not adopted yet")
	// ErrTransferredAway answers an adopt call made on the daemon that HANDED
	// the workspace to a successor: the rendezvous it joins is the
	// successor's, so the caller is lagging and is pointed onward at once.
	ErrTransferredAway = errors.New("rollout: this daemon handed the workspace to a successor; adopt it there")
	// ErrReclaimed settles a rendezvous whose workspace the incumbent took
	// back: its adoption window expired, or its transfer failed.
	ErrReclaimed = errors.New("rollout: the incumbent took this workspace back; it is not being handed over")
	// ErrNotNewest refuses a workspace an older daemon would move here while
	// this daemon is handing over itself: a newer daemon serves the state
	// root, and the caller moves the workspace there instead.
	ErrNotNewest = errors.New("rollout: this daemon is handing over itself, so it is no longer the newest")
)

// AttemptFailedError answers a participant whose wait ended with an adoption
// attempt that failed while the daemon goes on retrying it (retryAdoption). It
// IS an ErrNotYetAdopted: the workspace is not adopted yet and will be, so the
// caller asks again. CAUSE is the attempt's own failure, for the record.
//
// Answered as the bare failure, the attempt read as an rpc that broke: on
// 2026-12-23 13:54:02 two pages took it as final and closed their streams for
// good, half a second before the daemon's first retry adopted both workspaces.
type AttemptFailedError struct {
	Cause error
}

func (e *AttemptFailedError) Error() string {
	return fmt.Sprintf("%v: an adoption attempt failed and is retried: %v", ErrNotYetAdopted, e.Cause)
}

// Unwrap names both what the answer is and why.
func (e *AttemptFailedError) Unwrap() []error { return []error{ErrNotYetAdopted, e.Cause} }

// New builds the controller.
func New(deps Deps) (Controller, error) {
	if deps.Log == nil {
		return nil, errors.New("rollout: log surfaces are required")
	}
	if deps.DB == nil {
		return nil, errors.New("rollout: a state client is required")
	}
	if deps.LeaseChanged == nil {
		return nil, errors.New("rollout: a lease-changed hook is required; a bounce that releases the restart hold without it leaves the intake held")
	}
	if deps.Creates == nil {
		return nil, errors.New("rollout: the create gate is required; a handover that listed what it serves while a create was still running would leave that create's workspace behind")
	}
	if deps.Bounces == nil {
		return nil, errors.New("rollout: the prompt queue's bounce registry is required; every bounce and every transfer is decided there")
	}
	if deps.SharedAddress == nil {
		return nil, errors.New("rollout: the shared address is required; a client told a private address loses it when that daemon exits")
	}
	if deps.WriteDaemonAddr != nil && deps.AwaitBootClaim == nil {
		return nil, errors.New("rollout: the boot-claim wait is required beside the daemon.addr writer; a successor takes over on it")
	}
	if deps.ShimBuild == nil {
		return nil, errors.New("rollout: the installed shim build is required; a reported build is judged against it")
	}
	if deps.Progress == nil {
		return nil, errors.New("rollout: the deploy progress sink is required; a successor ends the deploy's story on it")
	}
	if deps.StartSession == nil {
		return nil, errors.New("rollout: a session starter is required; a successor that serves an open workspace with no shim must start its session")
	}
	if deps.ServingSettled == nil {
		return nil, errors.New("rollout: the serving-settled hook is required; what the previous daemon held only in memory is derived again there")
	}
	if deps.StandDrainAside == nil || deps.StandDrainBack == nil {
		return nil, errors.New("rollout: the scheduled drain's standing aside is required; one that fires during a handover stops the daemon before every workspace has moved")
	}
	if deps.Merges == nil {
		return nil, errors.New("rollout: the merge mover is required; a workspace whose merge runs must carry it across a handover")
	}
	if deps.Moves == nil {
		return nil, errors.New("rollout: the move applier is required; a rename's move runs once its bounce has stood the shim down")
	}
	if deps.QueuedCreates == nil {
		return nil, errors.New("rollout: the held creates' recovery is required; a successor takes up the creates its predecessor held for the network")
	}
	if deps.Reports == nil {
		return nil, errors.New("rollout: the owed landing reports are required; a successor pays the reports its deploy covered")
	}
	if deps.BringingUp == nil {
		return nil, errors.New("rollout: the bring-up marker is required; a workspace whose session is starting must not read as usable")
	}
	if deps.FactsSettled == nil {
		return nil, errors.New("rollout: the facts-settled declaration is required; a successor must not draw an adopted row from facts it has not taken")
	}
	if deps.OweFacts == nil {
		return nil, errors.New("rollout: the adoption's debt of facts is required; a start an adoption drains must not settle a row before its merges are taken")
	}
	if deps.Replacing == nil {
		return nil, errors.New("rollout: the replacement fact is required; a relaunch's stand-down must not read as a dead session")
	}
	if deps.Reconnects == nil {
		return nil, errors.New("rollout: a reconnect tracker is required; a handover's returning streams are timed")
	}
	if deps.HotReload == nil {
		return nil, errors.New("rollout: the hot reload tracker is required; the deploy's card is drawn across the handover")
	}
	if deps.Restarts == nil {
		return nil, errors.New("rollout: a restart recorder is required; every shim replacement and transfer is timed")
	}
	if deps.IncumbentAddress != "" && (deps.DialIncumbentRoster == nil || deps.IncumbentArms == nil || deps.NextRosterPublication == nil) {
		return nil, errors.New("rollout: a joining daemon needs the incumbent's roster dial, the arms sink and the next roster publication's notice; a row it has not adopted would draw its frozen footer instead of the incumbent's status")
	}
	if deps.Clock == nil {
		deps.Clock = SystemClock{}
	}
	if deps.ExpectedOutage <= 0 {
		deps.ExpectedOutage = DefaultExpectedOutage
	}
	if deps.AdoptionWindow <= 0 {
		deps.AdoptionWindow = DefaultAdoptionWindow
	}
	if deps.HoldoutWarnEvery <= 0 {
		deps.HoldoutWarnEvery = DefaultHoldoutWarnEvery
	}
	if deps.StandDownWindow <= 0 {
		deps.StandDownWindow = DefaultStandDownWindow
	}
	if deps.StandDownCallBound <= 0 {
		deps.StandDownCallBound = drain.DefaultStandBound
	}
	if deps.AdoptionWaitBound <= 0 {
		deps.AdoptionWaitBound = DefaultAdoptionWaitBound
	}
	if deps.ReadyBound <= 0 {
		deps.ReadyBound = DefaultReadyBound
	}
	if deps.FactsBound <= 0 {
		deps.FactsBound = DefaultFactsBound
	}
	c := &controller{
		deps:          deps,
		log:           deps.Log.Global(),
		rendezvous:    make(map[ids.WorkspaceID]*entry),
		bouncedStamp:  make(map[ids.WorkspaceID]string),
		staleInFlight: make(map[ids.WorkspaceID]bool),
		reported:      make(map[ids.WorkspaceID]string),
		settled:       make(chan struct{}),
	}
	c.serving = newServingWatch(c)
	c.order = newAdoptionOrder(c.log)
	c.intake.answer = c.servesIntakeLocked()
	c.queue.answer = c.servesQueueLocked()
	// NO TAKEOVER IS COMING until Join says one is.
	close(c.settled)
	c.log.Debug(opNew, "the rollout controller is up", dlog.Context{
		"adoption_window":    deps.AdoptionWindow.String(),
		"holdout_warn_every": deps.HoldoutWarnEvery.String(),
		"stand_down_window":  deps.StandDownWindow.String(),
	})
	return c, nil
}

// ErrResumeRestarted is the cause a Shims.Resume answers when a RESTART ended
// the vendor-start retry run it was in (the workspace fleet's
// CancelVendorStart). It is not a failed relaunch: the restart wants this
// workspace's shim relaunched at once, so the bounce engine stands the shim it
// just installed down and relaunches over it.
var ErrResumeRestarted = errors.New("rollout: a restart ended the resume's vendor-start run")
