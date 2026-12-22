// Package restarttiming is the vocabulary of how long agent-repl's RESTARTS
// take, for the daemon's always-on metrics (docs/PLAN-runtime-metrics.md,
// "Restarts").
//
// A restart is anything that takes what serves the user down and brings it
// back: a deploy, a daemon's boot, a store or sidecar restart, a workspace's
// session start during a boot or a takeover, each step of a session's start,
// a shim replacement, a workspace's transfer to a successor daemon, and the
// editor's own startup. Each one is timed by the code that sees it START and
// END, in the one process that runs it (the editor's startup by the editor,
// which reports it), and stated here as one Observation.
//
// AN OBSERVATION CAN ONLY BE BUILT RIGHT. Its fields are unexported and each
// kind of restart has its own constructor taking that kind's own phase type,
// so a phase of one restart can never be recorded under another, and every
// label value comes from a closed set declared here or, for a shim
// replacement's reason, from rollout.RelaunchReason.
//
// It is a leaf of its own so the parties that time restarts (deploy, rollout,
// bringup, the daemon's boot) and the party that publishes the series
// (runtimemetrics) share one spelling without importing each other.
package restarttiming

import (
	"fmt"
	"time"

	"agent-repld/internal/ids"
)

// Restart names the kind of restart, the series' `restart` label.
type Restart string

// The restarts.
const (
	// Deploy is a deploy: build, install, the services, the decisions, and,
	// when the daemon moves, the handover to its successor.
	Deploy Restart = "deploy"
	// DaemonBoot is one daemon process from its start until its sessions are
	// up.
	DaemonBoot Restart = "daemon_boot"
	// ServiceRestart is the store or the sidecar restarted until it serves.
	ServiceRestart Restart = "service_restart"
	// WorkspaceStart is ONE workspace's session started by a boot's or a
	// takeover's bring-up, until the session is live.
	WorkspaceStart Restart = "workspace_start"
	// ShimRestart is ONE workspace's shim replaced by a fresh one.
	ShimRestart Restart = "shim_restart"
	// Transfer is ONE workspace moved from this daemon to its successor.
	Transfer Restart = "handover_transfer"
	// SessionStart is ONE workspace's session start inside the session fleet,
	// step by step, whoever asked for it: a bring-up, an editor's open, a
	// revival, a shim relaunch's resume, an answered cold gate.
	SessionStart Restart = "session_start"
	// EditorStart is one editor process's startup, each milestone timed by
	// the editor from its own process start and reported to the daemon.
	EditorStart Restart = "editor_start"
	// DeployBuildStep is ONE step of a deploy's build, by the step it is:
	// the protobufs, a build-frontend target (a service), or the Wi-Fi
	// helper. A deploy's whole build is the deploy's own build phase.
	DeployBuildStep Restart = "deploy_build"
	// DeployInstallStep is ONE artifact of a deploy's install: a staged
	// artifact whose content differs from the installed one, put in place.
	DeployInstallStep Restart = "deploy_install"
	// DeployDecideStep is ONE judgement or push inside a deploy's decide
	// phase: the layout read, the handover's acceptance, the stale-shim
	// judgement, the webapp reload push, the elisp push.
	DeployDecideStep Restart = "deploy_decide"
)

// Outcome is how the timed restart or phase ended, the `outcome` label.
type Outcome string

// The outcomes.
const (
	OK     Outcome = "ok"
	Failed Outcome = "failed"
)

// OutcomeOf answers OK for a nil error and Failed for any other.
func OutcomeOf(err error) Outcome {
	if err != nil {
		return Failed
	}
	return OK
}

// DeployPhase is one phase of a deploy.
type DeployPhase string

// The deploy phases.
const (
	// DeployBuild is the build into staging.
	DeployBuild DeployPhase = "build"
	// DeployInstall is the staged build installed over the running one.
	DeployInstall DeployPhase = "install"
	// DeployServices is the out-of-date store and sidecar restarted.
	DeployServices DeployPhase = "restart_services"
	// DeployDecide is every remaining component decided: Emacs and the
	// webviews told to reload, stale shims bounced or registered, and a
	// moving daemon's handover accepted.
	DeployDecide DeployPhase = "decide"
	// DeployHandover is a moving daemon's handover, from its intent manifest
	// to the successor having taken every workspace over. The successor
	// records it.
	DeployHandover DeployPhase = "handover"
	// DeployTotal is the whole deploy, from its start until `updated`: said by
	// the daemon that stays, or by the successor of one that moved.
	DeployTotal DeployPhase = "total"
	// DeployQueued is the time a landing waited for its deploy to begin: from
	// the landing reaching the deployer until the deploy committed, which a
	// deploy already running, or one waiting out a takeover, stretches. Only
	// a deploy a landing asked for has it.
	DeployQueued DeployPhase = "queued"
	// DeploySetup is the glue before the build: from the deploy's commit
	// until its build began (the landing reports covered, the hot reload
	// begun, the sidebar swept, the staging directory made).
	DeploySetup DeployPhase = "setup"
	// DeployGap is the time no other phase of the deploy covers, stated by
	// the deploying daemon: a deploy that stays, its total less setup, build,
	// install, restart_services and decide; a deploy that moves the daemon,
	// the commit-to-decision time those five left over (what follows the
	// decision is the successor's handover).
	DeployGap DeployPhase = "gap"
	// DeployLandedTotal is the deploy-in-flight total: from the landing
	// reaching the deployer until `updated` (queued plus total). Only a deploy
	// a landing asked for has it.
	DeployLandedTotal DeployPhase = "landed_total"
)

// BootPhase is one phase of a daemon's boot, each measured from the
// process's own start.
type BootPhase string

// The boot phases.
const (
	// BootClaim is the boot claim held: the process may serve its state root.
	BootClaim BootPhase = "claim"
	// BootReconciled is the boot reconciliation finished.
	BootReconciled BootPhase = "reconciled"
	// BootServing is the daemon serving: its address advertised, so every
	// client dials it.
	BootServing BootPhase = "serving"
	// BootSessionsUp is the bring-up finished: every pending open workspace's
	// session started (or failed).
	BootSessionsUp BootPhase = "sessions_up"
)

// BootMode is how the daemon booted, the boot's `cause` label.
type BootMode string

// The boot modes.
const (
	// BootCold is an ordinary boot, owning its state root from the start.
	BootCold BootMode = "cold"
	// BootSuccessor is a successor spawned by a handover, joining.
	BootSuccessor BootMode = "successor"
)

// Service is a launchd service a restart timed, the `phase` of a
// ServiceRestart.
type Service string

// The services.
const (
	Store   Service = "store"
	Sidecar Service = "sidecar"
	// The services a deploy restarts besides the store and the sidecar,
	// each timed from its restart's start until it is back in service.
	Holder         Service = "holder"
	Zettel         Service = "zettel"
	Tests          Service = "tests"
	PersistentWifi Service = "persistent_wifi"
	Watcher        Service = "watcher"
	Login          Service = "login"
	Chessboard     Service = "chessboard"
	NewsDigest     Service = "news_digest"
	Resources      Service = "resources"
	Launcher       Service = "launcher"
)

// StartVia is the bring-up that started a workspace's session, its `cause`.
type StartVia string

// The bring-ups.
const (
	// StartBoot is a daemon's own boot.
	StartBoot StartVia = "boot"
	// StartTakeover is a successor taking workspaces over.
	StartTakeover StartVia = "takeover"
)

// StartPhase is what a workspace's start was, its `phase`.
type StartPhase string

// The start phases.
const (
	// StartFresh is a session started anew or resumed.
	StartFresh StartPhase = "start"
	// StartWake is a hibernated session woken.
	StartWake StartPhase = "wake"
)

// ShimPhase is one step of a shim replacement.
type ShimPhase string

// The shim replacement steps, in the order they run.
const (
	// ShimWait is the time from the replacement being asked until it runs:
	// the workspace's own work ending, and a restart slot coming free.
	ShimWait ShimPhase = "wait"
	// ShimPrelaunch is the fresh shim spawned, inert.
	ShimPrelaunch ShimPhase = "prelaunch"
	// ShimStandDown is the old shim stood down and confirmed gone.
	ShimStandDown ShimPhase = "stand_down"
	// ShimResume is the fresh shim installed and its session resumed.
	ShimResume ShimPhase = "resume"
	// ShimDetach is the old shim letting its running session go for the fresh
	// one, until it is gone. It and the next two stand in for the stand-down
	// and the resume when the session's work is carried.
	ShimDetach ShimPhase = "detach"
	// ShimAttach is the fresh shim taking that session up, until it serves it.
	ShimAttach ShimPhase = "attach"
	// ShimCarry is the whole move, detach and attach: the time no shim could
	// take a verb for the session.
	ShimCarry ShimPhase = "carry"
	// ShimRun is the whole replacement, from running until it finished: the
	// time the workspace is drained and takes no prompt.
	ShimRun ShimPhase = "run"
)

// TransferPhase is one part of a workspace's transfer.
type TransferPhase string

// The transfer phases.
const (
	// TransferWait is the time from the transfer being asked until it runs.
	TransferWait TransferPhase = "wait"
	// TransferRun is the transfer itself, the time the workspace is drained
	// on this daemon.
	TransferRun TransferPhase = "run"
)

// SessionPhase is one step of a workspace's session start.
type SessionPhase string

// The session start steps, in the order they run. Each is its own duration,
// not a time since the start began, so a slow step is read off directly.
const (
	// SessionShim is the shim spawned, adopted or reused, until its first
	// healthy diagnostics: the workspace's own services serve it from here.
	SessionShim SessionPhase = "shim"
	// SessionSlotWait is one wait for a slot among the vendor starts in
	// flight, before a StartSession attempt.
	SessionSlotWait SessionPhase = "slot_wait"
	// SessionVendor is one StartSession attempt: the vendor's session started
	// or resumed, or the attempt refused.
	SessionVendor SessionPhase = "vendor"
	// SessionWatch is the started session's watches opened and its facts
	// recorded.
	SessionWatch SessionPhase = "watch"
	// SessionTotal is the whole start, until the session is up.
	SessionTotal SessionPhase = "total"
)

// SessionKind is what kind of start a session start was, its `cause`.
type SessionKind string

// The session start kinds.
const (
	// SessionFresh is a new conversation.
	SessionFresh SessionKind = "fresh"
	// SessionResume is a conversation resumed.
	SessionResume SessionKind = "resume"
	// SessionWake is a hibernated conversation woken.
	SessionWake SessionKind = "wake"
	// SessionAdopted is a surviving shim attached to: it already runs its
	// session, so the start has no vendor step.
	SessionAdopted SessionKind = "adopted"
	// SessionRelaunch is a shim relaunch's resume onto its fresh shim.
	SessionRelaunch SessionKind = "relaunch"
	// SessionColdAnswer is the resume an answered cold gate re-opens.
	SessionColdAnswer SessionKind = "cold_answer"
)

// EditorMilestone is one milestone of an editor's startup, its `phase`.
type EditorMilestone string

// The editor startup milestones, in the order a startup reaches them.
const (
	// EditorInit is the editor's own initialization finished.
	EditorInit EditorMilestone = "init"
	// EditorDaemonLinked is the editor linked to a serving daemon.
	EditorDaemonLinked EditorMilestone = "daemon_linked"
	// EditorFirstTab is the editor's first workspace tab opened.
	EditorFirstTab EditorMilestone = "first_tab"
	// EditorAllTabs is every tab the startup opens opened or failed.
	EditorAllTabs EditorMilestone = "all_tabs"
)

// EditorDaemon is how an editor came to a daemon, an editor startup's
// `cause`.
type EditorDaemon string

// The ways an editor comes to a daemon.
const (
	// EditorSpawned is a startup that started the daemon itself.
	EditorSpawned EditorDaemon = "spawned"
	// EditorRunning is a startup that linked to a daemon already serving.
	EditorRunning EditorDaemon = "running"
)

// Observation is one timed restart or phase. Build one with the constructor
// of its restart; the zero value is not an observation.
type Observation struct {
	restart   Restart
	phase     string
	cause     string
	outcome   Outcome
	workspace ids.WorkspaceID
	seconds   float64
}

// Restart answers the observation's restart.
func (o Observation) Restart() Restart { return o.restart }

// Phase answers the observation's phase.
func (o Observation) Phase() string { return o.phase }

// Cause answers why or how the restart ran: a boot's mode, a bring-up's
// kind, a shim replacement's reason. Empty for a restart that has none.
func (o Observation) Cause() string { return o.cause }

// Outcome answers how it ended.
func (o Observation) Outcome() Outcome { return o.outcome }

// Workspace answers the workspace a per-workspace restart timed, empty for
// one that is not.
func (o Observation) Workspace() ids.WorkspaceID { return o.workspace }

// Seconds answers the duration.
func (o Observation) Seconds() float64 { return o.seconds }

func observation(r Restart, phase, cause string, outcome Outcome, ws ids.WorkspaceID, d time.Duration) Observation {
	// A NEGATIVE DURATION IS A DEFECT IN THE CALLER: every duration here is
	// measured on one process's monotonic clock, or between two instants of
	// one host's wall clock taken in order.
	if d < 0 {
		panic(fmt.Sprintf("restarttiming: %s %s took %v, which is not a duration", r, phase, d))
	}
	return Observation{restart: r, phase: phase, cause: cause, outcome: outcome, workspace: ws, seconds: d.Seconds()}
}

// OfDeploy is one deploy phase.
func OfDeploy(p DeployPhase, outcome Outcome, d time.Duration) Observation {
	return observation(Deploy, string(p), "", outcome, "", d)
}

// DecideStep is one step inside a deploy's decide phase, the `phase` of a
// DeployDecideStep.
type DecideStep string

// The decide steps.
const (
	// DecideLayout is the fresh daemon's state layout read, and its migrations
	// judged additive or breaking.
	DecideLayout DecideStep = "layout"
	// DecideHandoverAccepted is the daemon's handover (or its restart across
	// a layout change) asked of the rollout until it accepted.
	DecideHandoverAccepted DecideStep = "handover_accepted"
	// DecideShimJudgement is every live shim judged against the installed
	// bundle, each stale one registered to bounce.
	DecideShimJudgement DecideStep = "shim_judgement"
	// DecideWebappReload is every webview on an older webapp told to reload.
	DecideWebappReload DecideStep = "webapp_reload"
	// DecideElispPush is the fresh elisp decided and pushed to every Emacs.
	DecideElispPush DecideStep = "elisp_push"
)

// OfDeployDecide is one step inside a deploy's decide phase.
func OfDeployDecide(step DecideStep, outcome Outcome, d time.Duration) Observation {
	return observation(DeployDecideStep, string(step), "", outcome, "", d)
}

// OfInstallStep is one artifact of a deploy's install. artifact is the
// installer's artifact name, a closed set the deploy declares.
func OfInstallStep(artifact string, outcome Outcome, d time.Duration) Observation {
	return observation(DeployInstallStep, artifact, "", outcome, "", d)
}

// OfBoot is one boot phase, measured from the process's start.
func OfBoot(p BootPhase, mode BootMode, d time.Duration) Observation {
	return observation(DaemonBoot, string(p), string(mode), OK, "", d)
}

// OfService is one service restart.
func OfService(s Service, outcome Outcome, d time.Duration) Observation {
	return observation(ServiceRestart, string(s), "", outcome, "", d)
}

// OfWorkspaceStart is one workspace's session start during a bring-up.
func OfWorkspaceStart(ws ids.WorkspaceID, p StartPhase, via StartVia, outcome Outcome, d time.Duration) Observation {
	return observation(WorkspaceStart, string(p), string(via), outcome, ws, d)
}

// OfShimRestart is one step of one workspace's shim replacement. reason is
// the replacement's rollout.RelaunchReason, a closed set.
func OfShimRestart(ws ids.WorkspaceID, p ShimPhase, reason string, outcome Outcome, d time.Duration) Observation {
	return observation(ShimRestart, string(p), reason, outcome, ws, d)
}

// OfTransfer is one part of one workspace's transfer.
func OfTransfer(ws ids.WorkspaceID, p TransferPhase, outcome Outcome, d time.Duration) Observation {
	return observation(Transfer, string(p), "", outcome, ws, d)
}

// OfSessionStart is one step of one workspace's session start.
func OfSessionStart(ws ids.WorkspaceID, p SessionPhase, kind SessionKind, outcome Outcome, d time.Duration) Observation {
	return observation(SessionStart, string(p), string(kind), outcome, ws, d)
}

// OfEditorStart is one milestone of an editor's startup, measured from the
// editor's process start.
func OfEditorStart(m EditorMilestone, daemon EditorDaemon, d time.Duration) Observation {
	return observation(EditorStart, string(m), string(daemon), OK, "", d)
}

// OfBuildStep is one step of a deploy's build. step is the build step's
// name, from the deploy builder's closed set (deploy.ScriptBuilder's steps).
func OfBuildStep(step string, outcome Outcome, d time.Duration) Observation {
	return observation(DeployBuildStep, step, "", outcome, "", d)
}

// Recorder records restart observations. runtimemetrics.Surface is the
// production one; its off surface records nothing. Observe never blocks on
// anything but its own short lock.
type Recorder interface {
	ObserveRestart(o Observation)
	// ObserveAffected records how many workspaces or sessions one restart
	// affected.
	ObserveAffected(a Affected)
}

// BootTimer times one daemon process's boot phases, each from the process's
// own start.
type BootTimer struct {
	recorder Recorder
	mode     BootMode
	started  time.Time
	now      func() time.Time
}

// NewBootTimer answers the timer of a process that started at started and
// booted in mode, reading the clock through now.
func NewBootTimer(recorder Recorder, mode BootMode, started time.Time, now func() time.Time) BootTimer {
	return BootTimer{recorder: recorder, mode: mode, started: started, now: now}
}

// Reached records that the boot reached phase now.
func (b BootTimer) Reached(phase BootPhase) {
	b.recorder.ObserveRestart(OfBoot(phase, b.mode, b.now().Sub(b.started)))
}

// The process groups agent-repl's processes are measured in, the `process`
// label of every process series (procmetrics) and what a resource window
// watches.
const (
	ProcessDaemon      = "daemon"
	ProcessDaemonTools = "daemon_tools"
	ProcessStore       = "store"
	ProcessSidecar     = "sidecar"
	// ProcessPersistentWifi is the persistent-wifi service and every tool it
	// runs (pmset, the Wi-Fi helper, the application freeze).
	ProcessPersistentWifi = "persistent_wifi"
	// ProcessWatcher is the Watcher service and every tool it runs (gns).
	ProcessWatcher = "watcher"
	// ProcessChessboard is the chess board service and every command it runs
	// (npm, go, gns, cee-webapp's launcher).
	ProcessChessboard = "chessboard"
	// ProcessNewsDigest is the news digest service and the vendor CLI runs it
	// starts for the digest's model calls.
	ProcessNewsDigest = "news_digest"
	// ProcessResources is the Resource Manager service and every tool it
	// runs (the worktree reaper's git).
	ProcessResources = "resources"
	ProcessShim      = "shim"
	ProcessShimTools = "shim_tools"
	ProcessEmacs     = "emacs"
	// The WebKit processes Emacs is responsible for, by role.
	ProcessWebKitWebContent = "webkit_webcontent"
	ProcessWebKitNetworking = "webkit_networking"
	ProcessWebKitGPU        = "webkit_gpu"
)

// Watched is one process group a resource window watches: its `process`
// (procmetrics' group names: daemon, store, sidecar, shim, emacs,
// webkit_webcontent, ...) and, for a per-workspace group, its workspace.
// An empty workspace watches the group in every workspace.
type Watched struct {
	Process   string
	Workspace ids.WorkspaceID
}

// Windows measures what the watched processes use while a restart's phase
// runs: their CPU and resident memory, sampled faster while any window is
// open, and recorded once per window when it closes (procmetrics.Windows).
// OpenWindow never blocks on a read; the close it answers does not either.
// A window still open at its bound (two to three times the phase's measured
// p99, stated at each caller) is closed unrecorded.
type Windows interface {
	OpenWindow(r Restart, phase string, bound time.Duration, watch ...Watched) (close func())
}

// NoWindows is the Windows that measures nothing: a daemon with no process
// collector, and tests that do not measure resources.
type NoWindows struct{}

// OpenWindow implements Windows.
func (NoWindows) OpenWindow(Restart, string, time.Duration, ...Watched) func() { return func() {} }

// AffectedKind is what one restart's count of affected things counts, the
// `phase` of agentrepl_restart_affected.
type AffectedKind string

// The affected kinds.
const (
	// AffectedHost is the workspaces whose Emacs host stream a restart
	// expected back.
	AffectedHost AffectedKind = "host"
	// AffectedWeb is the workspaces whose webview stream a restart expected
	// back.
	AffectedWeb AffectedKind = "web"
	// AffectedShim is the shim sessions a restart's bring-up started.
	AffectedShim AffectedKind = "shim"
)

// Affected is how many workspaces or sessions ONE restart affected: a
// restart is a daemon boot, a successor's takeover or a webapp reload, its
// `cause`.
type Affected struct {
	kind  AffectedKind
	cause ReconnectCause
	count int
}

// OfAffected is count things of kind affected by one restart of cause.
func OfAffected(kind AffectedKind, cause ReconnectCause, count int) Affected {
	return Affected{kind: kind, cause: cause, count: count}
}

// Kind is what was counted.
func (a Affected) Kind() AffectedKind { return a.kind }

// Cause is the restart the count belongs to.
func (a Affected) Cause() ReconnectCause { return a.cause }

// Count is how many were affected.
func (a Affected) Count() int { return a.count }

// RestartCause is the restart cause a bring-up of via belongs to, and false
// for a bring-up that is no restart (an editor opening its tabs).
func (v StartVia) RestartCause() (ReconnectCause, bool) {
	switch v {
	case StartBoot:
		return ReconnectCold, true
	case StartTakeover:
		return ReconnectSuccessor, true
	}
	return "", false
}
