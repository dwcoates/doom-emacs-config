// Package deploy is how the DAEMON deploys (owner design, 2026-09-23). There
// is no deploy script: a caller asks (the Deploy rpc, which the
// `agent-repld deploy` verb and Emacs's `agent-repl-deploy` both call), or a
// complete change lands on master through the daemon's own merge, and the
// daemon
//
//  1. BUILDS every component into a staging directory (a failure deploys
//     nothing and is the caller's answer),
//  2. decides what is OUT OF DATE by content hash — each running process's
//     reported build against the fresh one, never "did this build change the
//     file",
//  3. INSTALLS the staged artifacts, and
//  4. restarts what is out of date, each WHEN it may: the store and sidecar at
//     once in the recorded safe order; the daemon by the blue-green handover;
//     each stale shim through the prompt queue's bounce registry (at once when
//     free, when its work ends otherwise); elisp and the webapp by a pushed
//     reload.
//
// AN UNFORCED DEPLOY ENDS NO TURN. A forced one does not wait.
package deploy

import (
	"context"
	"errors"
	"fmt"
	"io/fs"
	"os"
	"path/filepath"
	"sort"
	"sync"
	"syscall"
	"time"

	"agentrepl/logging/buildreport"
	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/bounce"
	"agent-repld/internal/buildid"
	"agent-repld/internal/deployprogress"
	"agent-repld/internal/dlog"
	"agent-repld/internal/features"
	"agent-repld/internal/gitclient"
	"agent-repld/internal/health"
	"agent-repld/internal/holderensure"
	"agent-repld/internal/hotreload"
	"agent-repld/internal/ids"
	"agent-repld/internal/inflight"
	"agent-repld/internal/restarttiming"
	"agent-repld/internal/rollout"
	"agent-repld/internal/sessionlock"
	"agent-repld/internal/wsm"
)

// The deploy's operations. Every decision — built, stale, bounced now,
// registered, restarted, pushed, handed over, forced — is recorded under one
// of them with the component and the builds compared.
const (
	opDeploy  = "daemon.deploy.run"
	opDecide  = "daemon.deploy.decide"
	opLanding = "daemon.deploy.landing"
)

// Component is a deployable part of the stack.
type Component string

// The components, in the order a deploy reports them.
const (
	ComponentStore   Component = "store"
	ComponentSidecar Component = "sidecar"
	ComponentZettel  Component = "zettel"
	ComponentTests   Component = "tests"
	// ComponentPersistentWifi is the persistent-wifi service, which holds
	// the persistent-wifi mode.
	ComponentPersistentWifi Component = "persistent-wifi"
	// ComponentWatcher is the Watcher service, which follows pull requests,
	// GitHub merge queues and workflow runs, and Slack threads.
	ComponentWatcher Component = "watcher"
	// ComponentLogin is the Login service, which holds the vendor's login
	// terminal per account root.
	ComponentLogin Component = "login"
	// ComponentChessboard is the chess board service, which builds and runs
	// the CEE CLI webapp for the feed's chess boards.
	ComponentChessboard Component = "chessboard"
	// ComponentNewsDigest is the news digest service, which makes and stands
	// the daily Claude news digest.
	ComponentNewsDigest Component = "news-digest"
	// ComponentResources is the Resource Manager service, which measures
	// every agent-repl process and runs the storage sweep and the worktree
	// reaper.
	ComponentResources Component = "resources"
	// ComponentLauncher is the launcher, Zettel.app, which posts every macOS
	// desktop banner.
	ComponentLauncher Component = "launcher"
	ComponentElisp    Component = "elisp"
	ComponentDaemon   Component = "daemon"
	ComponentShim     Component = "shim"
	ComponentWebapp   Component = "webapp"
)

// Arm names a component on the wire.
func (c Component) Arm() agentreplv1.DeployComponent {
	switch c {
	case ComponentDaemon:
		return agentreplv1.DeployComponent_DEPLOY_COMPONENT_DAEMON
	case ComponentShim:
		return agentreplv1.DeployComponent_DEPLOY_COMPONENT_SHIM
	case ComponentWebapp:
		return agentreplv1.DeployComponent_DEPLOY_COMPONENT_WEBAPP
	case ComponentStore:
		return agentreplv1.DeployComponent_DEPLOY_COMPONENT_STORE
	case ComponentSidecar:
		return agentreplv1.DeployComponent_DEPLOY_COMPONENT_SIDECAR
	case ComponentElisp:
		return agentreplv1.DeployComponent_DEPLOY_COMPONENT_ELISP
	case ComponentZettel:
		return agentreplv1.DeployComponent_DEPLOY_COMPONENT_ZETTEL
	case ComponentTests:
		return agentreplv1.DeployComponent_DEPLOY_COMPONENT_TESTS
	case ComponentPersistentWifi:
		return agentreplv1.DeployComponent_DEPLOY_COMPONENT_PERSISTENT_WIFI
	case ComponentWatcher:
		return agentreplv1.DeployComponent_DEPLOY_COMPONENT_WATCHER
	case ComponentLogin:
		return agentreplv1.DeployComponent_DEPLOY_COMPONENT_LOGIN
	case ComponentChessboard:
		return agentreplv1.DeployComponent_DEPLOY_COMPONENT_CHESSBOARD
	case ComponentNewsDigest:
		return agentreplv1.DeployComponent_DEPLOY_COMPONENT_NEWS_DIGEST
	case ComponentResources:
		return agentreplv1.DeployComponent_DEPLOY_COMPONENT_RESOURCES
	case ComponentLauncher:
		return agentreplv1.DeployComponent_DEPLOY_COMPONENT_LAUNCHER
	default:
		return agentreplv1.DeployComponent_DEPLOY_COMPONENT_UNSPECIFIED
	}
}

// OutcomeKind is what a deploy decided for one component.
type OutcomeKind string

// The decisions.
const (
	UpToDate            OutcomeKind = "up_to_date"
	Restarted           OutcomeKind = "restarted"
	HandingOver         OutcomeKind = "handing_over"
	ShimsBouncing       OutcomeKind = "shims"
	ReloadPushed        OutcomeKind = "reload_pushed"
	DeferredToSuccessor OutcomeKind = "deferred_to_successor"
	// RestartingAcrossLayout is a stale daemon whose fresh build changes the
	// state layout by a BREAKING step: it is rolled out stop-then-start
	// (rollout.Controller.Restart), never handed over, because a joining
	// successor carries an older layout forward by additive steps alone
	// (wsm.OpenJoining).
	RestartingAcrossLayout OutcomeKind = "restarting_across_layout"
)

// Outcome is one component's decision.
type Outcome struct {
	Component Component
	// Build is the fresh build's content hash.
	Build string
	Kind  OutcomeKind
	// Handover is set for HandingOver and RestartingAcrossLayout.
	Handover rollout.HandoverAcceptance
	// Layouts is set for RestartingAcrossLayout: the running and the fresh
	// state layout.
	Layouts LayoutChange
	// Shims is set for ShimsBouncing: one entry per stale shim.
	Shims []ShimBounce
	// Recipients is set for ReloadPushed.
	Recipients int
}

// LayoutChange is the state layout a running daemon writes and the one its
// fresh build writes.
type LayoutChange struct {
	Running, Fresh int
}

// ShimBounce is one stale shim and the registry's decision for it.
type ShimBounce struct {
	Workspace ids.WorkspaceID
	Decision  bounce.Decision
}

// Result is a whole deploy's decisions, one per component.
type Result struct {
	Outcomes []Outcome
}

// ErrAlreadyDeploying refuses a deploy asked for while one runs.
var ErrAlreadyDeploying = errors.New("deploy: a deploy is already running")

// ServiceRestartFailed is a launchd service that did not come back onto the
// fresh build. Its artifacts ARE installed.
type ServiceRestartFailed struct {
	Component Component
	Detail    string
}

func (e *ServiceRestartFailed) Error() string {
	return fmt.Sprintf("deploy: restart the %s: %s", e.Component, e.Detail)
}

// Rollout is the slice of the rollout controller a deploy acts through.
type Rollout interface {
	HandOver(ctx context.Context, ask rollout.Ask) (rollout.HandoverAcceptance, error)
	Restart(ctx context.Context, ask rollout.Ask) (rollout.HandoverAcceptance, error)
	CheckStaleness(ctx context.Context, ws ids.WorkspaceID, force bool) (rollout.StaleCheck, error)
	Joining() bool
	RollingOut() ([]ids.WorkspaceID, bool)
	// TookOver closes when a successor has taken over from the daemon it
	// joined: the edge on which a deploy refused for joining may run.
	TookOver() <-chan struct{}
}

// EmacsClient is one open Emacs WatchDaemon stream and the elisp it reported.
type EmacsClient struct {
	ID    string
	Build string
}

// Clients are the connected clients whose builds a deploy compares: every
// Emacs states its elisp on WatchDaemon, every webview its webapp on
// WatchWebWorkspace.
type Clients interface {
	// EmacsBuilds answers every open Emacs stream's reported elisp build.
	EmacsBuilds() []EmacsClient
	// PushReloadElisp pushes reload_elisp to the named Emacs streams and
	// answers how many it reached.
	PushReloadElisp(streams []string, moduleRoot, build string) int
	// WebviewBuilds answers, per workspace, the webapp build every open
	// webview of it reported.
	WebviewBuilds() map[ids.WorkspaceID][]string
	// PushReloadWebappBuild pushes reload_webapp on one workspace's host
	// stream, naming the webapp build the deploy brings, and answers how many
	// Emacs host streams of the workspace it reached.
	PushReloadWebappBuild(ws ids.WorkspaceID, build string) int
	// WebhostPages answers what every standing web view host page stream
	// stated of itself: its webapp build and its reload generation.
	WebhostPages() []*agentreplv1.WebhostPage
	// PushReloadWebhost pushes reload_webhost to every Emacs, naming the
	// webapp build the deploy brings, and answers how many it reached.
	PushReloadWebhost(build string) int
}

// Services restarts the launchd services.
type Services interface {
	RestartStore(ctx context.Context) error
	RestartSidecar(ctx context.Context) error
	RestartStandalone(ctx context.Context, s Standalone) error
	// RestartLauncher registers the installed launcher with LaunchServices
	// and restarts its launchd agent onto it.
	RestartLauncher(ctx context.Context) error
	// RestartHolder restarts the socket holder H and answers once it serves
	// again.
	RestartHolder(ctx context.Context, h holderensure.Holder) error
}

// HolderBinary is the socket holder's binary, which every holder runs
// (agent-shim/sockethold).
const HolderBinary = "sockethold"

// VendorHolderBinary is the binary the shim holds each vendor child with
// (agent-shim/vendor-holder): build-frontend's target and the installed name.
const VendorHolderBinary = "vendor-holder"

// Clock is the deploy's view of time.
type Clock = rollout.Clock

// HotReload is where a deploy tells its hot reload as it happens: the card
// the merge queue lead's feed draws (hotreload.Tracker). The deploy states
// facts; the tracker resolves every word of the card.
type HotReload interface {
	Begin(ctx context.Context, started time.Time)
	Built(fresh map[string]string)
	InstallBegan()
	ArtifactInstalled(service string, primary bool, previous string, replaced bool)
	InstallEnded()
	ServiceRestarting(service string)
	ServiceRestarted(service string)
	ServiceCurrent(service string)
	DaemonCurrent()
	DaemonMoving(ctx context.Context, words string, staleWebviews []ids.WorkspaceID)
	Handoff() []byte
	HandoverFailed(why string)
	ShimsJudging()
	ShimsJudged()
	WebviewReloading(ctx context.Context, ws ids.WorkspaceID)
	WebviewUnreached(ws ids.WorkspaceID)
	WebhostReloading()
	WebappJudged()
	ElispPushed(recipients int)
	ElispCurrent()
	Failed(err error)
}

// hotReloadService names component C as the hot reload's card names it.
func hotReloadService(c Component) string {
	switch c {
	case ComponentStore:
		return hotreload.ServiceStore
	case ComponentSidecar:
		return hotreload.ServiceSidecar
	case ComponentZettel:
		return hotreload.ServiceZettel
	case ComponentTests:
		return hotreload.ServiceTests
	case ComponentPersistentWifi:
		return hotreload.ServicePersistentWifi
	case ComponentWatcher:
		return hotreload.ServiceWatcher
	case ComponentLogin:
		return hotreload.ServiceLogin
	case ComponentChessboard:
		return hotreload.ServiceChessboard
	case ComponentNewsDigest:
		return hotreload.ServiceNewsDigest
	case ComponentResources:
		return hotreload.ServiceResources
	case ComponentLauncher:
		return hotreload.ServiceLauncher
	case ComponentDaemon:
		return hotreload.ServiceDaemon
	case ComponentShim:
		return hotreload.ServiceShim
	case ComponentWebapp:
		return hotreload.ServiceWebapp
	case ComponentElisp:
		return hotreload.ServiceElisp
	default:
		panic(fmt.Sprintf("deploy: %q is no component the hot reload draws", c))
	}
}

// Deps are a Deployer's collaborators.
// LandingReports covers the landings a deploy carries when it commits, and
// tells their workspaces once it ends (landingreports.Service).
type LandingReports interface {
	CoverLandings(ctx context.Context) error
	DeployEnded(ctx context.Context, coveredOnly bool, deployErr error)
}

type Deps struct {
	// Features are the optional features that are on: a standalone service
	// of a feature that is off is never installed, restarted or checked
	// (StandalonesFor).
	Features features.Set
	// Holders answers the socket holders the checkout declares NOW
	// (holderensure.Declared over the fresh source tree the deploy builds
	// from), each restarted before the daemon rolls out when it does not run
	// the fresh sockethold build. Every deploy reads it anew, so a holder a
	// landing added since this daemon booted is installed before the daemon
	// rolls out. REQUIRED.
	Holders func() ([]holderensure.Holder, error)
	// Live names the installed artifacts.
	Live Live
	// Reports are the landing reports a deploy covers when it commits and
	// tells once it has run, unless it hands this daemon over: then the
	// successor tells them at its takeover.
	Reports LandingReports
	// StagingRoot is where each deploy's staging directory is made.
	StagingRoot string
	Builder     Builder
	// Bundle guards the installed shim bundle: it is replaced only while no
	// spawn holds it.
	Bundle *buildid.ShimBundle
	// DaemonBuild is THIS process's build: the content hash of the binary it
	// was exec'd from, taken at boot.
	DaemonBuild string
	Rollout     Rollout
	// Workspaces answers every registered workspace; the staleness check
	// skips the ones with no live shim.
	Workspaces func(ctx context.Context) ([]ids.WorkspaceID, error)
	Clients    Clients
	Services   Services
	// StopWifiAsks stops the Wi-Fi helper's asks still running from the
	// build an install just replaced, and reports whether one was
	// (persistentwifi.StopAsks). REQUIRED when Live names a helper.
	StopWifiAsks func(ctx context.Context) (bool, error)
	// Launcher reports whether the platform has the launcher (macOS), which
	// is then built, installed, judged by its build report and restarted;
	// elsewhere none is.
	Launcher bool
	// ReportDir is where the services write their build reports.
	ReportDir string
	// Alive reports whether a process is running; nil is the kernel's answer.
	Alive func(pid int) bool
	// Lifetime bounds the deploys a landing starts; nil leaves them bounded by
	// the process alone.
	Lifetime context.Context
	// StateLayout answers the state layout a daemon binary writes; nil is
	// BinaryLayout, which asks the binary itself.
	StateLayout func(ctx context.Context, bin string) (int, error)
	// MigrationKind answers what a daemon binary's migration steps from a
	// running layout up to its own mean for the running build; nil is
	// BinaryMigrationKind, which asks the binary itself.
	MigrationKind func(ctx context.Context, bin string, from int) (wsm.MigrationKind, error)
	// RunningLayout is the state layout THIS process writes; zero is
	// wsm.LayoutVersion, which is what this binary was built with.
	RunningLayout int
	Clock         Clock
	// Progress is where the deploy states each phase it enters: the footer's
	// update line on every workspace's strip (owner request, 2026-09-27). It
	// is the ONE entry point for that line.
	Progress deployprogress.Sink
	// Faults is the state client a failed build, install or service restart
	// is recorded through as the daemon-scoped `deploy_failed` fault, and
	// through which a step a later deploy gets through closes it. It must be
	// the OBSERVED client (health.ObserveFaults), so the footer draws it.
	Faults Faults
	// Deployed is told, without blocking, each time a deploy gets all the
	// way through: the metrics surface re-resolves the deployed version
	// (runtimemetrics.VersionLoop.Kick). Nil tells nobody.
	Deployed func()
	// Restarts records how long each deploy phase took, and the whole deploy
	// when this daemon stays (restarttiming.Deploy). runtimemetrics.Surface
	// is the production one.
	Restarts restarttiming.Recorder
	// Reconnects is told each webview a reload is pushed to, so its return
	// is timed. REQUIRED.
	Reconnects *restarttiming.Reconnects
	// FoldSweep folds the sidebar's idle sections as every deploy begins
	// building (internal/foldsweep). A sweep that fails records itself and
	// never fails the deploy. Nil sweeps nothing.
	FoldSweep FoldSweeper
	// HotReload is told every step of every deploy, which the deploy
	// lead's feed draws as the deploy's hot reload. REQUIRED.
	HotReload HotReload
	Log       dlog.Surfaces
}

// FoldSweeper folds the sidebar's idle sections, answering the failures of
// the folds it could not make (foldsweep.Sweeper).
type FoldSweeper interface {
	Sweep(ctx context.Context) error
}

// Deployer runs deploys, one at a time.
type Deployer struct {
	deps Deps
	log  dlog.Logger
	// standalones are the standalone services the deploy keeps: those whose
	// feature Deps.Features leaves on (StandalonesFor).
	standalones []Standalone

	// webhost is what the web view host's reconcile last pushed (webhost.go).
	webhost webhostReload

	mu sync.Mutex
	// running is true while a deploy runs.
	running bool
	// landed is a landing no deploy has covered yet: it arrived while no
	// deploy was running and none could start, or while one was already past
	// its start.
	landed bool
	// landedAt is when the first landing no deploy has covered yet reached
	// the deployer, zero when none is owed: the deploy that covers it times
	// how long the landing waited for it (restarttiming.DeployQueued).
	landedAt time.Time
	// awaitingTakeover is true while a landing's deploy, refused because this
	// successor is still joining, waits for the takeover: a landing that
	// arrives meanwhile is covered by that deploy rather than starting another.
	awaitingTakeover bool
	// landings joins the deploys landings started.
	landings sync.WaitGroup
}

// New builds a Deployer.
func New(deps Deps) (*Deployer, error) {
	switch {
	case deps.Log == nil:
		return nil, errors.New("deploy: log surfaces are required")
	case deps.Builder == nil:
		return nil, errors.New("deploy: a builder is required")
	case deps.Bundle == nil:
		return nil, errors.New("deploy: the shim bundle guard is required")
	case deps.Rollout == nil:
		return nil, errors.New("deploy: the rollout controller is required")
	case deps.Reports == nil:
		return nil, errors.New("deploy: the owed landing reports are required; a deploy pays the reports it covered")
	case deps.Workspaces == nil:
		return nil, errors.New("deploy: the workspace list is required")
	case deps.Clients == nil:
		return nil, errors.New("deploy: the connected clients are required")
	case deps.Services == nil:
		return nil, errors.New("deploy: the service restarter is required")
	case deps.Holders == nil:
		return nil, errors.New("deploy: the declared socket holders are required; every deploy restarts them before the daemon rolls out")
	case deps.Progress == nil:
		return nil, errors.New("deploy: the progress sink is required")
	case deps.Faults == nil:
		return nil, errors.New("deploy: the fault recorder is required")
	case deps.HotReload == nil:
		return nil, errors.New("deploy: the hot reload tracker is required; every deploy draws its hot reload")
	case deps.Reconnects == nil:
		return nil, errors.New("deploy: the reconnect tracker is required; a reloaded webview's return is timed")
	case deps.Restarts == nil:
		return nil, errors.New("deploy: the restart recorder is required; every deploy phase is timed")
	case deps.DaemonBuild == "":
		return nil, errors.New("deploy: this daemon's own build is required")
	case deps.StagingRoot == "" || deps.ReportDir == "":
		return nil, errors.New("deploy: the staging root and the report directory are required")
	case deps.Live.WifiApp != "" && deps.StopWifiAsks == nil:
		return nil, errors.New("deploy: the Wi-Fi helper's ask stopper is required where a helper is installed")
	}
	if deps.Clock == nil {
		deps.Clock = rollout.SystemClock{}
	}
	if deps.Alive == nil {
		deps.Alive = processAlive
	}
	if deps.StateLayout == nil {
		deps.StateLayout = BinaryLayout
	}
	if deps.MigrationKind == nil {
		deps.MigrationKind = BinaryMigrationKind
	}
	if deps.RunningLayout == 0 {
		deps.RunningLayout = wsm.LayoutVersion
	}
	return &Deployer{deps: deps, log: deps.Log.Global(), standalones: StandalonesFor(deps.Features)}, nil
}

// Deploy builds, installs and puts into service what is out of date. See the
// package doc. It answers the DECISIONS, not their completion.
func (d *Deployer) Deploy(ctx context.Context, force bool) (result Result, err error) {
	fields := dlog.Context{"forced": force, "daemon_build": d.deps.DaemonBuild}
	if !d.begin() {
		d.log.Info(opDeploy, "refused a deploy while one is running", fields)
		return Result{}, ErrAlreadyDeploying
	}
	committed := false
	defer func() { d.end(committed) }()
	// A COMMITTED DEPLOY PAYS THE LANDING REPORTS IT COVERED, once it has
	// decided every component: a stale shim was bounced, or registered to be
	// once its work ends, and the prompt queue takes a registered bounce
	// before it delivers anything queued. A deploy that failed pays them too,
	// saying so. One that hands this daemon over leaves them to the
	// successor, which pays them once it has judged the shims it adopted.
	defer func() {
		switch {
		case !committed:
		case err != nil:
			d.deps.Reports.DeployEnded(ctx, true, err)
		case !movesDaemon(result):
			d.deps.Reports.DeployEnded(ctx, true, nil)
		}
	}()

	if d.deps.Rollout.Joining() {
		d.log.Info(opDeploy, "refused a deploy asked of a successor still joining", fields)
		return Result{}, rollout.ErrJoining
	}
	if waiting, rolling := d.deps.Rollout.RollingOut(); rolling {
		d.log.Info(opDeploy, "refused a deploy while a handover is in flight", dlog.Merge(fields, dlog.Context{"waiting_on": ids.Strings(waiting)}))
		return Result{}, &rollout.ErrAlreadyRollingOut{WaitingOn: waiting}
	}

	// THE DEPLOY IS COMMITTED: it builds the checkout as it stands, so it
	// covers every landing before this instant. A deploy refused above covered
	// none, so a landing it was asked for stays owed.
	landedAt := d.commit()
	committed = true
	// THE DEPLOY IS TIMED FROM ITS COMMIT. A deploy that fails is timed to
	// its failure here; one that stays is timed to `updated` below; one that
	// moves the daemon hands this instant to its successor, which times it
	// once it has taken over.
	began := d.deps.Clock.Now()
	// A DEPLOY A LANDING ASKED FOR TIMES THE LANDING'S WAIT FOR IT, and its
	// whole stretch from the landing to `updated` (landed_total).
	var queued time.Duration
	if !landedAt.IsZero() {
		queued = began.Sub(landedAt)
		d.deps.Restarts.ObserveRestart(restarttiming.OfDeploy(restarttiming.DeployQueued, restarttiming.OK, queued))
	}
	// accounted is the sum of the phases that partition the deploy (setup,
	// build, install, restart_services, decide), so the deploy's gap is the
	// time no phase covers.
	var accounted time.Duration
	account := func(phase restarttiming.DeployPhase, since time.Time, err error) {
		accounted += d.timePhase(phase, since, err)
	}
	defer func() {
		if err != nil {
			d.timePhase(restarttiming.DeployTotal, began, err)
		}
	}()
	// EVERY LANDING REPORT OWED BEFORE THIS INSTANT IS THIS DEPLOY'S TO PAY:
	// what it builds carries those landings. A cover that fails is recorded
	// by its owner, and the reports wait for the next deploy.
	_ = d.deps.Reports.CoverLandings(ctx)

	// FROM HERE THE LINE IS THIS DEPLOY'S. A deploy that stops short of the
	// phase that ends it (updated here, or a handover whose successor says it)
	// takes its line down, and a build, an install or a service restart that
	// failed stands as the `deploy_failed` fault line: the rpc's answer
	// reaches only its caller, and a landing's deploy has none. A handover
	// whose successor would not start is the rollout's own fault.
	d.progress(&deployprogress.Progress{Phase: deployprogress.Building, Components: builtComponents})
	d.deps.HotReload.Begin(ctx, began)
	// THE SIDEBAR IS SWEPT AS THE BUILD STARTS: what the user has not worked
	// in is folded before the new instances come up. A sweep's failures are
	// recorded by the sweeper, its owner, and never fail the deploy.
	if d.deps.FoldSweep != nil {
		_ = d.deps.FoldSweep.Sweep(ctx)
	}
	var rollback rolledBack
	defer func() {
		if err != nil {
			d.progress(nil)
			d.recordFailure(ctx, err, rollback)
			d.deps.HotReload.Failed(err)
		}
	}()

	nonce := nonceOf(d.deps.Clock.Now().UnixNano())
	staging := filepath.Join(d.deps.StagingRoot, nonce)
	if err := os.MkdirAll(staging, 0o755); err != nil {
		d.log.Error(opDeploy, "could not create the staging directory; nothing was built", dlog.WithCause(dlog.Merge(fields, dlog.Context{"staging": staging}), err))
		return Result{}, &BuildFailed{Step: "setup", Detail: err.Error(), Log: staging}
	}
	defer func() {
		if err := os.RemoveAll(staging); err != nil {
			d.log.Error(opDeploy, "could not remove the staging directory", dlog.WithCause(dlog.Context{"staging": staging}, err))
		}
	}()
	fields["staging"] = staging

	// A FAILURE AFTER THE INSTALL BEGAN ROLLS BACK: what the install replaced
	// is put back, and every service the deploy restarted is restarted onto
	// it (rollback.go). This defer runs BEFORE the staging directory, which
	// holds the kept build, is removed, and before the failure is recorded.
	prev := &previous{root: filepath.Join(staging, ".previous")}
	defer func() {
		if err == nil || !prev.touched() {
			return
		}
		rollback = rolledBack{ran: true, err: d.rollback(ctx, prev, nonce, err)}
	}()
	d.log.Info(opDeploy, "deploying: building every component into staging", fields)
	building := d.deps.Clock.Now()
	account(restarttiming.DeploySetup, began, nil)

	if err = d.deps.Builder.Build(ctx, staging); err != nil {
		account(restarttiming.DeployBuild, building, err)
		var failed *BuildFailed
		if !errors.As(err, &failed) {
			failed = &BuildFailed{Step: "build", Detail: err.Error()}
		}
		d.log.Error(opDeploy, "the build failed; NOTHING WAS DEPLOYED", dlog.Merge(fields, dlog.Context{
			"step": failed.Step, "detail": failed.Detail, "log": failed.Log,
		}))
		return Result{}, failed
	}

	fresh, err := d.hashStaged(Staged{Dir: staging})
	if err != nil {
		d.log.Error(opDeploy, "a staged artifact could not be hashed; NOTHING WAS DEPLOYED", dlog.WithCause(fields, err))
		return Result{}, err
	}
	account(restarttiming.DeployBuild, building, nil)
	d.log.Info(opDeploy, "built", dlog.Merge(fields, dlog.Context{"builds": fresh.fields()}))
	d.deps.HotReload.Built(fresh.byService())
	d.stepSucceeded(ctx, health.DeployStepBuild)

	d.progress(&deployprogress.Progress{Phase: deployprogress.Installing})
	installing := d.deps.Clock.Now()
	d.deps.HotReload.InstallBegan()
	err = d.install(ctx, Staged{Dir: staging}, fresh, nonce, prev)
	if err == nil {
		d.deps.HotReload.InstallEnded()
	}
	account(restarttiming.DeployInstall, installing, err)
	if err != nil {
		d.log.Error(opDeploy, "the staged build could not be installed; nothing was restarted", dlog.WithCause(fields, err))
		return Result{}, err
	}
	d.stepSucceeded(ctx, health.DeployStepInstall)

	restarting := d.deps.Clock.Now()
	services, err := d.services(ctx, fresh, prev)
	account(restarttiming.DeployServices, restarting, err)
	result.Outcomes = append(result.Outcomes, services...)
	if err != nil {
		return result, err
	}
	d.stepSucceeded(ctx, health.DeployStepRestartServices)
	deciding := d.deps.Clock.Now()
	rest, err := d.daemonShimWebapp(ctx, Staged{Dir: staging}, fresh, rollout.Ask{Force: force, DeployStartedAt: began, Queued: queued})
	account(restarttiming.DeployDecide, deciding, err)
	if err != nil {
		// THE ELISP IS NOT PUSHED onto a daemon that is not the fresh build:
		// the reloaded editor would speak a contract the serving daemon does
		// not.
		d.log.Info(opDecide, "the daemon was not moved onto the fresh build, so no Emacs is pushed the fresh elisp", dlog.WithCause(fields, err))
		result.Outcomes = append(result.Outcomes, rest...)
		return result, err
	}
	elisping := d.deps.Clock.Now()
	result.Outcomes = append(result.Outcomes, d.elispAfter(rest, fresh))
	d.timeDecideStep(restarttiming.DecideElispPush, elisping, nil)
	result.Outcomes = append(result.Outcomes, rest...)
	// A DEPLOY THAT GOT ALL THE WAY THROUGH installed and decided every
	// component, so no earlier rollback's partial state stands.
	d.stepSucceeded(ctx, health.DeployStepRollback)
	d.log.Info(opDeploy, "deployed: every component decided", dlog.Merge(fields, dlog.Context{"decisions": summarize(result)}))
	if d.deps.Deployed != nil {
		d.deps.Deployed()
	}
	if !movesDaemon(result) {
		// THIS DAEMON STAYS, so it ends its own story. A daemon that moves
		// leaves `updated` to its successor, whose streams are the ones left.
		total := d.timePhase(restarttiming.DeployTotal, began, nil)
		d.timeGap(total, accounted)
		if queued > 0 {
			d.deps.Restarts.ObserveRestart(restarttiming.OfDeploy(restarttiming.DeployLandedTotal, restarttiming.OK, queued+total))
		}
		d.progress(&deployprogress.Progress{Phase: deployprogress.Updated, Notes: deferredNotes(result), Unchanged: unchanged(result)})
	} else {
		// A MOVING DAEMON'S TOTAL IS THE SUCCESSOR'S, so its glue here is
		// what its own phases left from the commit to the decision's end;
		// the time after it is the handover's.
		d.timeGap(d.deps.Clock.Now().Sub(began), accounted)
	}
	return result, nil
}

// timePhase records how long a deploy phase that began at since took, and
// how it ended, and answers the duration.
func (d *Deployer) timePhase(phase restarttiming.DeployPhase, since time.Time, err error) time.Duration {
	took := d.deps.Clock.Now().Sub(since)
	d.deps.Restarts.ObserveRestart(restarttiming.OfDeploy(phase, restarttiming.OutcomeOf(err), took))
	return took
}

// timeGap records the deploy's gap: the part of TOTAL that the phases it
// timed (ACCOUNTED, their sum) do not cover. A gap is never negative: the
// phases run back to back inside the total on one clock, so a sum over the
// total is a broken invariant, recorded at ERROR and not timed.
func (d *Deployer) timeGap(total, accounted time.Duration) {
	if accounted > total {
		d.log.Error(opDeploy, "the deploy's timed phases outlast its total; its gap is not timed", dlog.Context{
			"total_seconds": total.Seconds(), "phases_seconds": accounted.Seconds()})
		return
	}
	d.deps.Restarts.ObserveRestart(restarttiming.OfDeploy(restarttiming.DeployGap, restarttiming.OK, total-accounted))
}

// timeDecideStep records how long one step inside the decide phase that began
// at since took, and how it ended.
func (d *Deployer) timeDecideStep(step restarttiming.DecideStep, since time.Time, err error) {
	d.deps.Restarts.ObserveRestart(restarttiming.OfDeployDecide(step, restarttiming.OutcomeOf(err), d.deps.Clock.Now().Sub(since)))
}

// builtComponents are the running components a deploy's build stages, named
// on the building line. shim-lock and vendor-holder ride with the shim (see Targets).
var builtComponents = []deployprogress.Component{
	deployprogress.Shim, deployprogress.Webapp, deployprogress.Daemon,
	deployprogress.Store, deployprogress.Sidecar, deployprogress.Zettel, deployprogress.Launcher,
}

// progress states one phase on the update line.
func (d *Deployer) progress(p *deployprogress.Progress) {
	d.deps.Progress.SetDeployProgress(p)
}

// movesDaemon reports whether the deploy handed this daemon over or restarted
// it, in which case its successor says `updated`.
func movesDaemon(r Result) bool {
	for _, o := range r.Outcomes {
		if o.Kind == HandingOver || o.Kind == RestartingAcrossLayout {
			return true
		}
	}
	return false
}

// unchanged reports whether R changed nothing: every component it decided
// was up to date.
func unchanged(r Result) bool {
	for _, o := range r.Outcomes {
		if o.Kind != UpToDate {
			return false
		}
	}
	return len(r.Outcomes) > 0
}

// deferredNotes are the per-workspace notes a deploy that stays leaves: a
// stale shim REGISTERED behind its work is replaced when the session is idle.
func deferredNotes(r Result) map[ids.WorkspaceID][]deployprogress.Note {
	notes := map[ids.WorkspaceID][]deployprogress.Note{}
	for _, o := range r.Outcomes {
		for _, shim := range o.Shims {
			if !shim.Decision.Now {
				notes[shim.Workspace] = append(notes[shim.Workspace], deployprogress.ShimWhenIdle)
			}
		}
	}
	return notes
}

// Landed is the merge orchestrator's hook: ONE COMPLETE CHANGE landed on
// master through the daemon's own merge — however many commits it carries —
// and it deploys ONCE. A landing that arrives while a deploy runs is covered by
// ONE follow-up deploy after it, however many landings that is: every landing
// is deployed, and nothing deploys per commit.
func (d *Deployer) Landed(ctx context.Context, commits []gitclient.Commit) {
	fields := dlog.Context{"commits": len(commits)}
	if len(commits) > 0 {
		fields["landed"] = commits[len(commits)-1].SHA
	}
	d.mu.Lock()
	d.landed = true
	if d.landedAt.IsZero() {
		d.landedAt = d.deps.Clock.Now()
	}
	running, awaiting := d.running, d.awaitingTakeover
	d.mu.Unlock()
	if running {
		d.log.Info(opLanding, "a change landed while a deploy runs; one deploy follows it", fields)
		return
	}
	if awaiting {
		d.log.Info(opLanding, "a change landed while a landing's deploy waits for the takeover; that deploy covers it", fields)
		return
	}
	d.log.Info(opLanding, "a change landed; deploying it once", fields)
	d.deployLanding(ctx)
}

// deployLanding runs one landing's deploy off the caller, joinably.
func (d *Deployer) deployLanding(ctx context.Context) {
	lifetime := d.deps.Lifetime
	if lifetime == nil {
		lifetime = context.WithoutCancel(ctx)
	}
	d.landings.Add(1)
	inflight.Standing(func() {
		defer d.landings.Done()
		result, err := d.Deploy(lifetime, false)
		if errors.Is(err, rollout.ErrJoining) {
			result, err = d.deployAfterTakeover(lifetime)
		}
		switch {
		case errors.Is(err, errLifetimeEnded):
			d.log.Info(opLanding, "the daemon stopped before it took over; the landing is deployed by whichever daemon serves next", nil)
		case errors.Is(err, ErrAlreadyDeploying):
			// THE LANDING IS NOT LOST: it is still marked, and the deploy
			// holding the slot starts one more when it ends.
			d.log.Debug(opLanding, "another deploy holds the slot; it deploys the landing when it ends", nil)
		case err != nil:
			d.log.Error(opLanding, "the landing's deploy failed", dlog.WithCause(nil, err))
		default:
			d.log.Info(opLanding, "the landing is deployed", dlog.Context{"decisions": summarize(result)})
		}
	})
}

// errLifetimeEnded is a landing's deploy abandoned because the daemon's
// lifetime ended while it waited for the takeover.
var errLifetimeEnded = errors.New("deploy: the daemon's lifetime ended before the takeover")

// deployAfterTakeover runs a landing's deploy that was refused because this
// successor is still joining: it waits for the takeover -- the one edge on
// which the refusal stops holding -- and deploys then. It never retries on a
// clock; the wait is the rollout's own latch.
func (d *Deployer) deployAfterTakeover(lifetime context.Context) (Result, error) {
	d.mu.Lock()
	d.awaitingTakeover = true
	d.mu.Unlock()
	defer func() {
		d.mu.Lock()
		d.awaitingTakeover = false
		d.mu.Unlock()
	}()
	d.log.Info(opLanding, "this daemon is still taking over from the one it joined; the landing deploys once it has", nil)
	select {
	case <-d.deps.Rollout.TookOver():
	case <-lifetime.Done():
		return Result{}, errLifetimeEnded
	}
	d.mu.Lock()
	d.awaitingTakeover = false
	d.mu.Unlock()
	return d.Deploy(lifetime, false)
}

// WaitLandings joins every deploy a landing started.
func (d *Deployer) WaitLandings() { d.landings.Wait() }

// DrainLandings waits, at most bound, for every deploy a landing started, and
// reports whether they all ended.
//
// THE EXIT WAITS FOR A LANDING'S DEPLOY TO SAY HOW IT ENDED. A landing's
// deploy runs off the merge's goroutine and records its outcome only after
// Deploy returns -- and a deploy that hands this daemon over returns while
// the daemon is already standing down. Unjoined, a loaded host let the
// process exit first and the outcome ("the landing is deployed", or its
// failure) was never written
// (TestAMergeRunningThroughAHandoverResumesInTheSuccessorAndLands, 2 of 16
// runs under four-copy load, 2026-10-12). The deploy runs on the daemon's
// lifetime, which the exit has cancelled, so the wait is short.
func (d *Deployer) DrainLandings(bound time.Duration) bool {
	done := make(chan struct{})
	// inflight: joined: the function that starts it waits for it.
	go func() {
		d.landings.Wait()
		close(done)
	}()
	timer := time.NewTimer(bound)
	defer timer.Stop()
	select {
	case <-done:
		return true
	case <-timer.C:
		return false
	}
}

// begin takes the one deploy slot.
func (d *Deployer) begin() bool {
	d.mu.Lock()
	defer d.mu.Unlock()
	if d.running {
		return false
	}
	d.running = true
	return true
}

// commit marks the slot's deploy as one that BUILDS: it covers every landing
// before it, because it builds the checkout as it stands. It answers when the
// first landing it covers reached the deployer, zero for a deploy no landing
// asked for.
func (d *Deployer) commit() time.Time {
	d.mu.Lock()
	defer d.mu.Unlock()
	d.landed = false
	landedAt := d.landedAt
	d.landedAt = time.Time{}
	return landedAt
}

// end releases the slot, and starts the one deploy owed to landings that
// arrived while this one ran.
//
// ONLY A COMMITTED DEPLOY OWES ONE: a deploy refused before it built covered
// nothing, and starting another from its end would meet the same refusal.
// The landing it leaves owed is driven by the refusal's own edge
// (deployAfterTakeover) or by the next deploy that does build.
func (d *Deployer) end(committed bool) {
	d.mu.Lock()
	d.running = false
	again := committed && d.landed
	d.mu.Unlock()
	if again {
		d.log.Info(opLanding, "changes landed during the deploy that just ended; deploying them once", nil)
		d.deployLanding(context.Background())
	}
}

// builds are the fresh builds of one deploy.
type builds struct {
	shim, webapp, daemon, store, sidecar, lock, elisp string
	// holder is the socket holder binary's fresh build (HolderBinary).
	holder string
	// vendorHolder is the vendor-holder binary's fresh build (VendorHolderBinary).
	vendorHolder string
	// standalone is each standalone service's fresh build, by component.
	standalone map[Component]string
	// wifi is the Wi-Fi helper's source hash (wifiSourceHash); empty where
	// the platform has no helper (Live.WifiApp).
	wifi string
	// launcher is empty on a platform with no launcher.
	launcher string
}

// byService answers each built service's fresh build, by the name the hot
// reload's card gives it.
func (b builds) byService() map[string]string {
	out := map[string]string{
		hotreload.ServiceShim: b.shim, hotreload.ServiceWebapp: b.webapp, hotreload.ServiceDaemon: b.daemon,
		hotreload.ServiceStore: b.store, hotreload.ServiceSidecar: b.sidecar, hotreload.ServiceElisp: b.elisp,
	}
	for _, s := range Standalones {
		if build, ok := b.standalone[s.Component]; ok {
			out[hotReloadService(s.Component)] = build
		}
	}
	if b.launcher != "" {
		out[hotreload.ServiceLauncher] = b.launcher
	}
	return out
}

func (b builds) fields() dlog.Context {
	out := dlog.Context{
		"shim": b.shim, "webapp": b.webapp, "daemon": b.daemon,
		"store": b.store, "sidecar": b.sidecar, "lock": b.lock, "elisp": b.elisp,
		"wifi":     b.wifi,
		"launcher": b.launcher,
		"holder":   b.holder,

		"vendor_holder": b.vendorHolder,
	}
	for _, s := range Standalones {
		if build, ok := b.standalone[s.Component]; ok {
			out[string(s.Component)] = build
		}
	}
	return out
}

// hashStaged names every staged artifact by content hash, and the checkout's
// elisp by its module-set hash.
func (d *Deployer) hashStaged(s Staged) (builds, error) {
	var b builds
	var err error
	step := func(component string, value *string, fn func() (string, error)) {
		if err != nil {
			return
		}
		v, hashErr := fn()
		if hashErr != nil {
			// The build reported success, so its log has nothing to say:
			// the hash failure is the whole story.
			err = &BuildFailed{Step: component, Detail: "the staged " + component + " could not be hashed, though its build reported success: " + hashErr.Error()}
			return
		}
		*value = v
	}
	step("shim", &b.shim, func() (string, error) { return buildid.File(s.ShimMain()) })
	step("webapp", &b.webapp, func() (string, error) { return buildid.Webapp(s.WebappDist()) })
	step("daemon", &b.daemon, func() (string, error) { return buildid.File(s.DaemonBin()) })
	step("store", &b.store, func() (string, error) { return buildid.File(s.CacheBin(buildreport.ServiceStore)) })
	step("sidecar", &b.sidecar, func() (string, error) { return buildid.File(s.CacheBin(buildreport.ServiceSidecar)) })
	b.standalone = map[Component]string{}
	for _, sv := range d.standalones {
		var hash string
		step(string(sv.Component), &hash, func() (string, error) { return buildid.File(s.CacheBin(sv.Service)) })
		b.standalone[sv.Component] = hash
	}
	step("lock", &b.lock, func() (string, error) { return buildid.File(s.CacheBin(sessionlock.HolderBinary)) })
	step(VendorHolderBinary, &b.vendorHolder, func() (string, error) { return buildid.File(s.CacheBin(VendorHolderBinary)) })
	step(HolderBinary, &b.holder, func() (string, error) { return buildid.File(s.CacheBin(HolderBinary)) })
	step("elisp", &b.elisp, func() (string, error) { return buildid.Elisp(d.deps.Live.ModuleRoot) })
	if d.deps.Live.WifiApp != "" {
		step("wifi", &b.wifi, func() (string, error) { return wifiSourceHash(s.WifiApp()) })
	}
	if d.deps.Launcher {
		step("launcher", &b.launcher, func() (string, error) {
			return buildid.File(filepath.Join(s.CacheBin(LauncherStaged), LauncherExecutable))
		})
	}
	return b, err
}

// install puts every staged artifact whose content differs from the installed
// one into place, KEEPING what stood at every path it writes in prev first, so
// a later failure can roll it back. Nothing has been restarted when it runs.
func (d *Deployer) install(ctx context.Context, s Staged, fresh builds, nonce string, prev *previous) error {
	live := d.deps.Live
	in := installer{nonce: nonce, log: d.log}
	type artifact struct {
		component Component
		name      string
		fresh     string
		installed func() (string, error)
		install   func() error
		// writes are the live paths the install writes: the artifact first,
		// then the stamps beside it.
		writes []string
		// tree is a directory artifact; bundle is the shim bundle.
		tree, bundle bool
		// restamp installs only the stamps beside the artifact; nil for an
		// artifact whose stamps live inside it (the webapp's tree).
		restamp func() error
		// rider is an artifact that rides with its component (shim-lock and
		// vendor-holder with the shim, the Wi-Fi helper with the daemon): the component's builds
		// are named by its own artifact, never by a rider's.
		rider bool
	}
	// livePaths lists an artifact's live path and the live side of its stamps.
	livePaths := func(artifact string, stamps map[string]string) []string {
		out := []string{artifact}
		for _, to := range stamps {
			out = append(out, to)
		}
		sort.Strings(out[1:])
		return out
	}
	cacheBin := func(name string) (func() error, []string, func() error) {
		stamps := stampsBeside(filepath.Dir(s.CacheBin(name)), live.CacheBin, name+".")
		return func() error {
				return in.file(s.CacheBin(name), live.CacheBinPath(name), stamps)
			}, livePaths(live.CacheBinPath(name), stamps),
			func() error { return in.stamps(stamps) }
	}
	shimStamps := stampsBeside(filepath.Dir(s.ShimMain()), filepath.Dir(live.ShimMain()), "")
	daemonStamps := stampsBeside(filepath.Dir(s.DaemonBin()), filepath.Dir(live.DaemonBin()), "")
	storeInstall, storeWrites, storeRestamp := cacheBin(buildreport.ServiceStore)
	sidecarInstall, sidecarWrites, sidecarRestamp := cacheBin(buildreport.ServiceSidecar)
	lockInstall, lockWrites, lockRestamp := cacheBin(sessionlock.HolderBinary)
	vendorHolderInstall, vendorHolderWrites, vendorHolderRestamp := cacheBin(VendorHolderBinary)
	holderInstall, holderWrites, holderRestamp := cacheBin(HolderBinary)
	artifacts := []artifact{
		{component: ComponentShim, name: "shim", fresh: fresh.shim, installed: d.deps.Bundle.Build, install: func() error {
			// THE BUNDLE IS REPLACED ONLY WHILE NO SPAWN HOLDS IT: a spawn
			// states the hash it read, and node must run those very bytes.
			return d.deps.Bundle.Replace(func() error {
				return in.file(s.ShimMain(), live.ShimMain(), shimStamps)
			})
		}, writes: livePaths(live.ShimMain(), shimStamps), bundle: true,
			restamp: func() error { return in.stamps(shimStamps) }},
		{component: ComponentWebapp, name: "webapp", fresh: fresh.webapp, installed: func() (string, error) { return buildid.Webapp(live.WebappDist()) }, install: func() error {
			return in.dir(s.WebappDist(), live.WebappDist())
		}, writes: []string{live.WebappDist()}, tree: true},
		{component: ComponentDaemon, name: "daemon", fresh: fresh.daemon, installed: func() (string, error) { return buildid.File(live.DaemonBin()) }, install: func() error {
			return in.file(s.DaemonBin(), live.DaemonBin(), daemonStamps)
		}, writes: livePaths(live.DaemonBin(), daemonStamps),
			restamp: func() error { return in.stamps(daemonStamps) }},
		{component: ComponentStore, name: buildreport.ServiceStore, fresh: fresh.store, installed: func() (string, error) {
			return buildid.File(live.CacheBinPath(buildreport.ServiceStore))
		}, install: storeInstall, writes: storeWrites, restamp: storeRestamp},
		{component: ComponentSidecar, name: buildreport.ServiceSidecar, fresh: fresh.sidecar, installed: func() (string, error) {
			return buildid.File(live.CacheBinPath(buildreport.ServiceSidecar))
		}, install: sidecarInstall, writes: sidecarWrites, restamp: sidecarRestamp},
		{component: ComponentShim, name: sessionlock.HolderBinary, fresh: fresh.lock, installed: func() (string, error) {
			return buildid.File(live.CacheBinPath(sessionlock.HolderBinary))
		}, install: lockInstall, writes: lockWrites, restamp: lockRestamp, rider: true},
		// A RUNNING HOLDER KEEPS THE BUILD IT STARTED FROM until its vendor
		// child ends: the install renames a new file into place, and nothing
		// is restarted for it.
		{component: ComponentShim, name: VendorHolderBinary, fresh: fresh.vendorHolder, installed: func() (string, error) {
			return buildid.File(live.CacheBinPath(VendorHolderBinary))
		}, install: vendorHolderInstall, writes: vendorHolderWrites, restamp: vendorHolderRestamp, rider: true},
		// THE SOCKET HOLDER RIDES WITH THE DAEMON, whose newer requests it
		// answers: its restart (services) is no component of its own.
		{component: ComponentDaemon, name: HolderBinary, fresh: fresh.holder, installed: func() (string, error) {
			return buildid.File(live.CacheBinPath(HolderBinary))
		}, install: holderInstall, writes: holderWrites, restamp: holderRestamp, rider: true},
	}
	for _, sv := range d.standalones {
		install, writes, restamp := cacheBin(sv.Service)
		artifacts = append(artifacts, artifact{component: sv.Component, name: sv.Service, fresh: fresh.standalone[sv.Component], installed: func() (string, error) {
			return buildid.File(live.CacheBinPath(sv.Service))
		}, install: install, writes: writes, restamp: restamp})
	}
	if live.WifiApp != "" {
		// THE HELPER RIDES WITH THE DAEMON, its one user, as shim-lock rides
		// with the shim: no process runs it standing, so nothing restarts,
		// save an ask of the replaced build still waiting on the owner, which
		// is stopped: it holds the bundle's one Location Services client.
		artifacts = append(artifacts, artifact{component: ComponentDaemon, name: "wifi-helper", fresh: fresh.wifi,
			installed: func() (string, error) { return wifiSourceHash(live.WifiApp) }, install: func() error {
				// A HELPER THAT STOOD NOWHERE REPLACED NOTHING, so no ask of a
				// replaced build can be waiting and none is stopped: the
				// first install of the helper spawns no pkill (2026-11-17,
				// a merge gate's first deploy over no helper failed on the
				// stop's bound while its host starved it of CPU).
				replaced, err := pathStands(live.WifiApp)
				if err != nil {
					return fmt.Errorf("read whether a Wi-Fi helper stood before this install: %w", err)
				}
				if err := in.dir(s.WifiApp(), live.WifiApp); err != nil {
					return err
				}
				if !replaced {
					d.log.Info(opInstall, "no Wi-Fi helper stood before this install, so no ask of a replaced build can be waiting", dlog.Context{"app": live.WifiApp})
					return nil
				}
				// THE STOP IS TIMED, so every install records what its bound
				// (persistentwifi.StopAsks) is measured against.
				asking := d.deps.Clock.Now()
				stopped, err := d.deps.StopWifiAsks(ctx)
				took := d.deps.Clock.Now().Sub(asking)
				if err != nil {
					return fmt.Errorf("stop the replaced Wi-Fi helper's waiting asks: %w (after %s)", err, took.Round(time.Millisecond))
				}
				fields := dlog.Context{"app": live.WifiApp, "took_ms": took.Milliseconds()}
				if stopped {
					d.log.Info(opInstall, "stopped the replaced Wi-Fi helper's ask waiting on the owner; the next scan asks again from the installed helper", fields)
				} else {
					d.log.Info(opInstall, "no ask of the replaced Wi-Fi helper was waiting on the owner", fields)
				}
				return nil
			}, writes: []string{live.WifiApp}, tree: true, rider: true})
	}
	// THE LAUNCHER IS A BUNDLE, installed whole into ~/Applications the way
	// the webapp's tree is: swapped in by rename, so a banner's click or an
	// open by hand never finds a half-copied app.
	if d.deps.Launcher {
		// ITS STAMPS STAND BESIDE THE INSTALLED APP, in the Applications
		// directory, where a staging run looks for the launcher to reuse.
		launcherStamps := stampsBeside(filepath.Dir(s.CacheBin(LauncherStaged)), live.Applications, LauncherBundle+".")
		artifacts = append(artifacts, artifact{component: ComponentLauncher, name: LauncherBundle, fresh: fresh.launcher,
			installed: func() (string, error) {
				return buildid.File(filepath.Join(live.LauncherApp(), LauncherExecutable))
			}, install: func() error {
				if err := in.dropStamps(launcherStamps); err != nil {
					return err
				}
				if err := in.dir(s.CacheBin(LauncherStaged), live.LauncherApp()); err != nil {
					return err
				}
				if err := d.removeStrayLauncherApp(live); err != nil {
					return err
				}
				return in.stamps(launcherStamps)
			}, writes: append([]string{live.LauncherApp()}, livePaths("", launcherStamps)[1:]...), tree: true,
			restamp: func() error { return in.stamps(launcherStamps) }})
	}
	for _, a := range artifacts {
		fields := dlog.Context{"artifact": a.name, "fresh": a.fresh}
		installed, err := a.installed()
		if err == nil && installed == a.fresh {
			// THE STAMPS STILL MOVE TO THE FRESH SOURCE. A change outside what
			// the artifact compiles from (a proto the store never imports)
			// builds the very same bytes, and leaving the stamps on the older
			// source tree had the readiness report call a current store stale
			// (owner's report, 2026-10-30): the stamps say what source the
			// standing bytes are the build of, and that is now this source.
			if a.restamp != nil {
				if err := a.restamp(); err != nil {
					d.log.Error(opInstall, "could not move the unchanged artifact's stamps to the fresh source", dlog.WithCause(fields, err))
					return &InstallFailed{Component: a.component, Detail: err.Error()}
				}
			}
			d.log.Debug(opInstall, "the installed artifact is already the fresh build; its stamps now name the fresh source", fields)
			d.deps.HotReload.ArtifactInstalled(hotReloadService(a.component), !a.rider, installed, false)
			continue
		}
		if err != nil {
			// AN UNREADABLE OR ABSENT INSTALLED ARTIFACT IS REPLACED: there is
			// nothing standing that the fresh build could be the same as.
			fields["installed_unreadable"] = err.Error()
		} else {
			fields["installed"] = installed
		}
		// WHAT STANDS IS KEPT BEFORE IT IS REPLACED, so a later failure can
		// put it back. A path that cannot be kept is not replaced.
		// Only the artifact itself (the first write) is a tree: the stamps
		// written after it are files.
		for i, path := range a.writes {
			if err := prev.keep(a.component, a.name, path, a.tree && i == 0, a.bundle); err != nil {
				d.log.Error(opInstall, "could not keep the previous build before replacing it; it is not replaced", dlog.WithCause(fields, err))
				return &InstallFailed{Component: a.component, Detail: err.Error()}
			}
		}
		installingArtifact := d.deps.Clock.Now()
		installErr := a.install()
		d.deps.Restarts.ObserveRestart(restarttiming.OfInstallStep(a.name, restarttiming.OutcomeOf(installErr), d.deps.Clock.Now().Sub(installingArtifact)))
		if installErr != nil {
			d.log.Error(opInstall, "could not install the fresh build", dlog.WithCause(fields, installErr))
			return &InstallFailed{Component: a.component, Detail: installErr.Error()}
		}
		d.log.Info(opInstall, "installed the fresh build", fields)
		previous := ""
		if err == nil {
			previous = installed
		}
		d.deps.HotReload.ArtifactInstalled(hotReloadService(a.component), !a.rider, previous, true)
	}
	return nil
}

// services restarts the store and the sidecar, and each standalone service,
// when the processes launchd runs report a build that is not the fresh one.
// They hold no turn state, so nothing is waited on. A standalone service is
// independent of the other two: no shim writes into it, and its restart moves
// neither.
func (d *Deployer) services(ctx context.Context, fresh builds, prev *previous) ([]Outcome, error) {
	storeStale := d.serviceStale(ComponentStore, buildreport.ServiceStore, fresh.store)
	sidecarStale := d.serviceStale(ComponentSidecar, buildreport.ServiceSidecar, fresh.sidecar)
	store := Outcome{Component: ComponentStore, Build: fresh.store, Kind: UpToDate}
	sidecar := Outcome{Component: ComponentSidecar, Build: fresh.sidecar, Kind: UpToDate}
	standalone := make([]Outcome, len(d.standalones))
	for i, sv := range d.standalones {
		standalone[i] = Outcome{Component: sv.Component, Build: fresh.standalone[sv.Component], Kind: UpToDate}
	}
	outcomes := func() []Outcome { return append([]Outcome{store, sidecar}, standalone...) }
	// EVERY SOCKET HOLDER RUNS THE FRESH BUILD BEFORE ANYTHING ELSE MOVES, and
	// above all before the daemon rolls out (daemonShimWebapp runs after this
	// returns): a fresh daemon asks its holder for requests an older holder
	// refuses, and would fail to take the shared address.
	//
	// THE HOLDERS ARE THE ONES THE CHECKOUT DECLARES NOW, never a list read
	// when this daemon booted: a holder a landing adds is installed here,
	// before the fresh daemon that serves through it rolls out.
	holders, err := d.deps.Holders()
	if err != nil {
		d.log.Error(opDecide, "the declared socket holders could not be read; the daemon is not rolled out", dlog.WithCause(dlog.Context{}, err))
		return outcomes(), &ServiceRestartFailed{Component: ComponentDaemon, Detail: "read the declared socket holders: " + err.Error()}
	}
	for _, h := range holders {
		fields := dlog.Context{"holder": h.ID, "label": h.Label, "holder_build": fresh.holder}
		if !d.serviceStale(ComponentDaemon, h.Service, fresh.holder) {
			d.log.Debug(opDecide, "the socket holder runs the fresh build", fields)
			continue
		}
		if err := d.deps.Services.RestartHolder(ctx, h); err != nil {
			d.log.Error(opDecide, "the socket holder's restart failed; the daemon is not rolled out", dlog.WithCause(fields, err))
			return outcomes(), &ServiceRestartFailed{Component: ComponentDaemon, Detail: err.Error()}
		}
		d.log.Info(opDecide, "restarted the socket holder onto the fresh build, before the daemon rolls out", fields)
	}
	switch {
	case storeStale:
		d.progress(&deployprogress.Progress{Phase: deployprogress.RestartingServices,
			Components: []deployprogress.Component{deployprogress.Store, deployprogress.Sidecar}})
		// A STORE RESTART ALWAYS RESTARTS THE SIDECAR: its socket is out while
		// the store restarts, and a fresh pair is the known-good state.
		prev.store = true
		d.deps.HotReload.ServiceRestarting(hotreload.ServiceStore)
		d.deps.HotReload.ServiceRestarting(hotreload.ServiceSidecar)
		if err := d.deps.Services.RestartStore(ctx); err != nil {
			d.log.Error(opDecide, "the store restart failed", dlog.WithCause(dlog.Context{"component": string(ComponentStore)}, err))
			return outcomes(), &ServiceRestartFailed{Component: ComponentStore, Detail: err.Error()}
		}
		store.Kind, sidecar.Kind = Restarted, Restarted
		d.deps.HotReload.ServiceRestarted(hotreload.ServiceStore)
		d.deps.HotReload.ServiceRestarted(hotreload.ServiceSidecar)
		d.log.Info(opDecide, "restarted the store and the sidecar onto the fresh build", dlog.Context{
			"store_build": fresh.store, "sidecar_build": fresh.sidecar,
		})
	case sidecarStale:
		d.deps.HotReload.ServiceCurrent(hotreload.ServiceStore)
		if err := d.restartOnto(ctx, ComponentSidecar, "the sidecar", "the sidecar", deployprogress.Sidecar, func() { prev.sidecar = true },
			d.deps.Services.RestartSidecar, dlog.Context{"sidecar_build": fresh.sidecar}); err != nil {
			return outcomes(), err
		}
		sidecar.Kind = Restarted
	default:
		d.deps.HotReload.ServiceCurrent(hotreload.ServiceStore)
		d.deps.HotReload.ServiceCurrent(hotreload.ServiceSidecar)
	}
	for i, sv := range d.standalones {
		build := fresh.standalone[sv.Component]
		if !d.serviceStale(sv.Component, sv.Service, build) {
			d.deps.HotReload.ServiceCurrent(hotReloadService(sv.Component))
			continue
		}
		if err := d.restartOnto(ctx, sv.Component, "the "+sv.Short, sv.Display, sv.Progress,
			func() { prev.restartedStandalone(sv.Component) },
			sv.restartWith(d.deps.Services),
			dlog.Context{string(sv.Component) + "_build": build}); err != nil {
			return outcomes(), err
		}
		standalone[i].Kind = Restarted
	}
	if !d.deps.Launcher {
		return outcomes(), nil
	}
	// THE LAUNCHER REPORTS ITS BUILD IN ITS BUILD REPORT, as every service
	// does, so it is judged by the one staleness every service shares: stale
	// when the process the report names is gone or runs another build.
	launcher := Outcome{Component: ComponentLauncher, Build: fresh.launcher, Kind: UpToDate}
	withLauncher := func() []Outcome { return append(outcomes(), launcher) }
	if !d.serviceStale(ComponentLauncher, buildreport.ServiceLauncher, fresh.launcher) {
		d.deps.HotReload.ServiceCurrent(hotreload.ServiceLauncher)
		return withLauncher(), nil
	}
	if err := d.restartOnto(ctx, ComponentLauncher, "the launcher", "the launcher", deployprogress.Launcher, func() { prev.launcher = true },
		d.deps.Services.RestartLauncher, dlog.Context{"launcher_build": fresh.launcher}); err != nil {
		return withLauncher(), err
	}
	launcher.Kind = Restarted
	return withLauncher(), nil
}

// restartOnto restarts one service onto the fresh build (named `failed` in
// the failure record, "<failed> restart failed", and `what` in the success
// record, "restarted <what> onto the fresh build"): it states the phase on the update line, records that the
// deploy asked for the restart (ask, so a rollback restarts it too, even
// after a failure), and answers a failure as the deploy's
// ServiceRestartFailed. done is the success record's fields.
func (d *Deployer) restartOnto(ctx context.Context, component Component, failed, what string, progress deployprogress.Component,
	ask func(), restart func(context.Context) error, done dlog.Context) error {
	d.progress(&deployprogress.Progress{Phase: deployprogress.RestartingServices,
		Components: []deployprogress.Component{progress}})
	ask()
	d.deps.HotReload.ServiceRestarting(hotReloadService(component))
	if err := restart(ctx); err != nil {
		d.log.Error(opDecide, "{failed} restart failed", dlog.Context{"failed": failed, "component": string(component), "cause": err.Error()})
		return &ServiceRestartFailed{Component: component, Detail: err.Error()}
	}
	d.deps.HotReload.ServiceRestarted(hotReloadService(component))
	d.log.With(done).Info(opDecide, "restarted {what} onto the fresh build", dlog.Context{"what": what})
	return nil
}

// serviceStale reports whether the process launchd runs for a service is not
// running the fresh build (see serviceStaleness.stale).
func (d *Deployer) serviceStale(component Component, service, fresh string) bool {
	return serviceStaleness{reportDir: d.deps.ReportDir, alive: d.deps.Alive, log: d.log, op: opDecide}.stale(component, service, fresh)
}

// serviceStaleness is THE ONE JUDGEMENT of whether a launchd service runs the
// fresh build. A deploy (Deployer.services) and a boot (Restarter.EnsureCurrent)
// both ask it, so the two can never disagree about what "stale" means.
type serviceStaleness struct {
	// reportDir is where the services write their build reports.
	reportDir string
	// alive reports whether a process is running.
	alive func(pid int) bool
	log   dlog.Logger
	// op is the operation the judgement is recorded under.
	op string
}

// stale reports whether the service is not running the fresh build: no
// report, a report whose process is gone, or a different build are all stale.
// A report that cannot be read is stale too -- and said so loudly -- because
// nothing can prove the service current.
func (s serviceStaleness) stale(component Component, service, fresh string) bool {
	fields := dlog.Context{"component": string(component), "fresh": fresh}
	report, found, err := buildreport.Read(s.reportDir, service)
	switch {
	case err != nil:
		s.log.Error(s.op, "the service's build report is unreadable; it cannot be proven current, so it is restarted", dlog.WithCause(fields, err))
		return true
	case !found:
		s.log.Info(s.op, "the service reports no build; restarting it", fields)
		return true
	case !s.alive(report.PID):
		s.log.Info(s.op, "the process that reported the service's build is gone; restarting it", dlog.Merge(fields, dlog.Context{"pid": report.PID}))
		return true
	case report.Build != fresh:
		s.log.Info(s.op, "the service runs an older build; restarting it", dlog.Merge(fields, dlog.Context{"running": report.Build, "pid": report.PID}))
		return true
	default:
		s.log.Debug(s.op, "the service runs the fresh build", fields)
		return false
	}
}

// elispAfter decides the elisp once the daemon's own move is decided (REST).
//
// THE EDITOR RELOADS ONLY AGAINST A DAEMON OF ITS OWN BUILD. The reload was
// pushed before the daemon's move, so a restart that waited on busy turns left
// the fresh elisp speaking to the old daemon: on 2026-11-15 the 0.443 roster
// decoder refused every push of the 0.442 daemon for 8 minutes. A daemon that
// moves leaves the reload to its successor, which decides each Emacs stream
// as it connects (ElispVerdict); one that stays pushes it now.
func (d *Deployer) elispAfter(rest []Outcome, fresh builds) Outcome {
	if movesDaemon(Result{Outcomes: rest}) {
		d.log.Info(opDecide, "the daemon moves to the fresh build; its successor decides each Emacs's elisp as its stream connects", dlog.Context{"fresh": fresh.elisp})
		return Outcome{Component: ComponentElisp, Build: fresh.elisp, Kind: DeferredToSuccessor}
	}
	return d.elisp(fresh)
}

// The triggers of an elisp decision, recorded on every one (elispStale).
const (
	// ElispOnConnect is an Emacs WatchDaemon stream connecting.
	ElispOnConnect = "connect"
	// ElispOnDeploy is a deploy that changed the checkout without moving the
	// daemon, deciding every Emacs stream already standing.
	ElispOnDeploy = "deploy"
)

// ElispVerdict is one connecting Emacs stream's elisp decision.
type ElispVerdict struct {
	// Fresh is the checkout's elisp build the stream's was compared with.
	Fresh string
	// ModuleRoot is the checkout the fresh elisp is loaded from.
	ModuleRoot string
	// Stale is whether the stream runs other elisp than Fresh, and must
	// reload before it is served anything else.
	Stale bool
}

// ElispVerdict decides the Emacs WatchDaemon stream STREAM, which connects
// running the elisp build RUNNING, against the checkout's elisp.
//
// THE DECISION IS CONNECTION-SCOPED. It was once made only when a successor
// daemon settled, against whichever Emacs streams stood at that instant; on
// 2026-11-20 Emacs reconnected 3s after the settle, was never pushed the
// reload, and refused the new daemon's roster for 14 minutes. Deciding each
// stream as it connects makes the order of the settle and the reconnect
// irrelevant. A checkout whose elisp build cannot be read is an error,
// recorded at ERROR: no stream can be proven current against it.
func (d *Deployer) ElispVerdict(stream, running string) (ElispVerdict, error) {
	fresh, err := buildid.Elisp(d.deps.Live.ModuleRoot)
	if err != nil {
		d.log.Error(opDecide, "the checkout's elisp build could not be read; the Emacs stream cannot be decided", dlog.WithCause(dlog.Context{
			"stream": stream, "running": running, "module_root": d.deps.Live.ModuleRoot, "trigger": ElispOnConnect,
		}, err))
		return ElispVerdict{}, fmt.Errorf("deploy: read the checkout's elisp build: %w", err)
	}
	return ElispVerdict{
		Fresh:      fresh,
		ModuleRoot: d.deps.Live.ModuleRoot,
		Stale:      d.elispStale(ElispOnConnect, stream, running, fresh),
	}, nil
}

// elispStale is THE ONE elisp decision, which every path takes: whether the
// Emacs stream STREAM, running RUNNING, runs other elisp than FRESH. Both
// outcomes are recorded at INFO with the stream, both builds and TRIGGER.
func (d *Deployer) elispStale(trigger, stream, running, fresh string) bool {
	fields := dlog.Context{"stream": stream, "running": running, "fresh": fresh, "trigger": trigger}
	if running != fresh {
		d.log.Info(opDecide, "an Emacs runs older elisp; it is pushed the reload", fields)
		return true
	}
	d.log.Info(opDecide, "an Emacs runs the checkout's elisp", fields)
	return false
}

// elisp pushes reload_elisp to every standing Emacs stream whose loaded
// elisp is not the checkout's: a deploy that does not move the daemon. The
// daemon's contract did not change, so the streams keep serving.
func (d *Deployer) elisp(fresh builds) Outcome {
	out := Outcome{Component: ComponentElisp, Build: fresh.elisp, Kind: UpToDate}
	var stale []string
	for _, client := range d.deps.Clients.EmacsBuilds() {
		if d.elispStale(ElispOnDeploy, client.ID, client.Build, fresh.elisp) {
			stale = append(stale, client.ID)
		}
	}
	if len(stale) == 0 {
		d.deps.HotReload.ElispCurrent()
		return out
	}
	out.Kind = ReloadPushed
	out.Recipients = d.deps.Clients.PushReloadElisp(stale, d.deps.Live.ModuleRoot, fresh.elisp)
	d.deps.HotReload.ElispPushed(out.Recipients)
	return out
}

// daemonShimWebapp decides the three components the daemon itself serves. A
// stale daemon is HANDED OVER, and its successor takes the shims and the
// webviews onto the fresh build; otherwise each stale shim goes to the bounce
// registry and each stale webview is told to reload.
func (d *Deployer) daemonShimWebapp(ctx context.Context, staged Staged, fresh builds, ask rollout.Ask) ([]Outcome, error) {
	force := ask.Force
	daemon := Outcome{Component: ComponentDaemon, Build: fresh.daemon, Kind: UpToDate}
	if fresh.daemon != d.deps.DaemonBuild {
		// THE FRESH BINARY IS ASKED WHICH LAYOUT IT WRITES before anything is
		// decided. A handover's successor may carry the state forward only by
		// ADDITIVE steps (wsm.OpenJoining); a layout change it cannot make is
		// a successor that dies at boot (2026-09-27), so a breaking one is
		// rolled out stop-then-start instead (restartsAcrossLayout). A binary
		// that cannot answer is not handed over on a guess.
		laying := d.deps.Clock.Now()
		layout, err := d.deps.StateLayout(ctx, staged.DaemonBin())
		d.timeDecideStep(restarttiming.DecideLayout, laying, err)
		fields := dlog.Context{"running": d.deps.DaemonBuild, "fresh": fresh.daemon, "forced": force}
		if err != nil {
			d.log.Error(opDecide, "the fresh daemon's state layout could not be read; the daemon is neither handed over nor restarted", dlog.WithCause(fields, err))
			return []Outcome{daemon}, fmt.Errorf("deploy: read the fresh daemon's state layout: %w", err)
		}
		fields["running_layout"], fields["fresh_layout"] = d.deps.RunningLayout, layout
		restart, err := d.restartsAcrossLayout(ctx, staged, layout, fields)
		if err != nil {
			return []Outcome{daemon}, err
		}
		if restart {
			d.log.Info(opDecide, "this daemon runs an older build whose state layout the fresh one changes by a breaking step; restarting it rather than handing over", fields)
			d.progress(&deployprogress.Progress{Phase: deployprogress.RestartingServices,
				Components: []deployprogress.Component{deployprogress.Daemon}, Draining: !force})
			ask.HotReload = d.handOffHotReload(ctx, "restarting across a state layout change", fresh)
			accepting := d.deps.Clock.Now()
			accepted, err := d.deps.Rollout.Restart(ctx, ask)
			d.timeDecideStep(restarttiming.DecideHandoverAccepted, accepting, err)
			if err != nil {
				d.log.Error(opDecide, "the restart was not accepted", dlog.WithCause(fields, err))
				d.deps.HotReload.HandoverFailed("the daemon's restart was not accepted: " + err.Error())
				return []Outcome{daemon}, err
			}
			daemon.Kind, daemon.Handover = RestartingAcrossLayout, accepted
			daemon.Layouts = LayoutChange{Running: d.deps.RunningLayout, Fresh: layout}
			return []Outcome{
				daemon,
				{Component: ComponentShim, Build: fresh.shim, Kind: DeferredToSuccessor},
				{Component: ComponentWebapp, Build: fresh.webapp, Kind: DeferredToSuccessor},
			}, nil
		}
		d.log.Info(opDecide, "this daemon runs an older build; handing over", fields)
		d.progress(&deployprogress.Progress{Phase: deployprogress.HandingOver, Draining: !force})
		ask.HotReload = d.handOffHotReload(ctx, "handing over every workspace", fresh)
		accepting := d.deps.Clock.Now()
		accepted, err := d.deps.Rollout.HandOver(ctx, ask)
		d.timeDecideStep(restarttiming.DecideHandoverAccepted, accepting, err)
		if err != nil {
			d.log.Error(opDecide, "the handover was not accepted", dlog.WithCause(dlog.Context{"forced": force}, err))
			d.deps.HotReload.HandoverFailed("the handover was not accepted: " + err.Error())
			return []Outcome{daemon}, err
		}
		daemon.Kind, daemon.Handover = HandingOver, accepted
		return []Outcome{
			daemon,
			{Component: ComponentShim, Build: fresh.shim, Kind: DeferredToSuccessor},
			{Component: ComponentWebapp, Build: fresh.webapp, Kind: DeferredToSuccessor},
		}, nil
	}
	d.log.Debug(opDecide, "this daemon runs the fresh build", dlog.Context{"fresh": fresh.daemon})
	d.deps.HotReload.DaemonCurrent()
	judging := d.deps.Clock.Now()
	shims, err := d.shims(ctx, fresh, force)
	d.timeDecideStep(restarttiming.DecideShimJudgement, judging, err)
	if err != nil {
		return []Outcome{daemon}, err
	}
	reloading := d.deps.Clock.Now()
	webapp := d.webapp(fresh)
	d.timeDecideStep(restarttiming.DecideWebappReload, reloading, nil)
	return []Outcome{daemon, shims, webapp}, nil
}

// handOffHotReload tells the hot reload that the daemon moves, with WORDS,
// naming each workspace whose web view runs an older webapp than FRESH's, and
// answers the card for the successor to go on drawing.
func (d *Deployer) handOffHotReload(ctx context.Context, words string, fresh builds) []byte {
	var stale []ids.WorkspaceID
	for ws, running := range d.deps.Clients.WebviewBuilds() {
		for _, build := range running {
			if build != fresh.webapp {
				stale = append(stale, ws)
				break
			}
		}
	}
	sort.Slice(stale, func(i, j int) bool { return stale[i] < stale[j] })
	d.deps.HotReload.DaemonMoving(ctx, words, stale)
	return d.deps.HotReload.Handoff()
}

// restartsAcrossLayout decides whether a stale daemon is restarted rather
// than handed over. The same layout is handed over. A NEWER layout reached
// only by ADDITIVE steps is handed over too: the joining successor applies
// them while the incumbent still serves (wsm.OpenJoining), which the steps
// leave working. A breaking step, or a layout this build would move
// backwards, is restarted across. A binary that cannot say what its steps
// mean is neither handed over nor restarted on a guess.
func (d *Deployer) restartsAcrossLayout(ctx context.Context, staged Staged, layout int, fields dlog.Context) (bool, error) {
	switch {
	case layout == d.deps.RunningLayout:
		return false, nil
	case layout < d.deps.RunningLayout:
		return true, nil
	}
	kind, err := d.deps.MigrationKind(ctx, staged.DaemonBin(), d.deps.RunningLayout)
	if err != nil {
		d.log.Error(opDecide, "the fresh daemon could not say whether its migrations are additive; the daemon is neither handed over nor restarted", dlog.WithCause(fields, err))
		return false, fmt.Errorf("deploy: read the fresh daemon's migration kind: %w", err)
	}
	fields["migration_kind"] = kind.String()
	if kind == wsm.MigrationAdditive {
		d.log.Info(opDecide, "the fresh daemon's state layout differs by additive steps alone; its successor applies them while joining, so it is handed over", fields)
		return false, nil
	}
	return true, nil
}

// shims asks the rollout to judge every live shim against the installed
// bundle; each stale one goes to the bounce registry.
func (d *Deployer) shims(ctx context.Context, fresh builds, force bool) (Outcome, error) {
	out := Outcome{Component: ComponentShim, Build: fresh.shim, Kind: UpToDate}
	// EACH JUDGEMENT IS TOLD TO THE HOT RELOAD BY THE ROLLOUT, which makes
	// it (rollout.Deps.HotReload); the deploy tells only the bounds.
	d.deps.HotReload.ShimsJudging()
	defer d.deps.HotReload.ShimsJudged()
	workspaces, err := d.deps.Workspaces(ctx)
	if err != nil {
		d.log.Error(opDecide, "could not list the workspaces whose shims are judged", dlog.WithCause(nil, err))
		return out, fmt.Errorf("deploy: list the workspaces: %w", err)
	}
	for _, ws := range workspaces {
		check, err := d.deps.Rollout.CheckStaleness(ctx, ws, force)
		if err != nil {
			// ONE WORKSPACE THAT CANNOT BE JUDGED IS ITS OWN LOUD FAILURE; the
			// rest are still judged.
			d.log.Error(opDecide, "a workspace's shim could not be judged", dlog.WithCause(dlog.Context{"workspace": string(ws)}, err))
			continue
		}
		if !check.Stale || check.Skipped != "" {
			continue
		}
		out.Shims = append(out.Shims, ShimBounce{Workspace: ws, Decision: check.Bounce})
		d.log.Info(opDecide, "a stale shim went to the bounce registry", dlog.Context{
			"workspace": string(ws), "running": check.Reported, "fresh": check.Installed,
			"now": check.Bounce.Now, "forced": check.Bounce.Forced,
			"turn_in_flight": check.Bounce.TurnInFlight, "detached_work": check.Bounce.DetachedWork,
		})
	}
	if len(out.Shims) > 0 {
		out.Kind = ShimsBouncing
	}
	return out, nil
}

// webapp tells every workspace with a webview on an older build to reload it.
func (d *Deployer) webapp(fresh builds) Outcome {
	out := Outcome{Component: ComponentWebapp, Build: fresh.webapp, Kind: UpToDate}
	type staleWebview struct {
		ws      ids.WorkspaceID
		running []string
	}
	var stale []staleWebview
	for ws, running := range d.deps.Clients.WebviewBuilds() {
		for _, build := range running {
			if build != fresh.webapp {
				stale = append(stale, staleWebview{ws: ws, running: running})
				break
			}
		}
	}
	// EVERY WEBVIEW ABOUT TO RELOAD IS EXPECTED BACK AS ONE WAVE, opened
	// before the first push so no reload can come back unexpected: a wave per
	// webview would time each alone.
	reloading := make([]ids.WorkspaceID, len(stale))
	for i, s := range stale {
		reloading[i] = s.ws
	}
	d.deps.Reconnects.Expect(restarttiming.ReconnectWebappReload, d.deps.Clock.Now(), restarttiming.ReconnectWeb, reloading...)
	for _, s := range stale {
		fields := dlog.Context{"workspace": string(s.ws), "running": s.running, "fresh": fresh.webapp}
		d.deps.HotReload.WebviewReloading(context.Background(), s.ws)
		if d.deps.Clients.PushReloadWebappBuild(s.ws, fresh.webapp) == 0 {
			// ONLY EMACS RELOADS A WEBVIEW, through its workspace's host
			// stream, so a webview standing with no such stream is a page
			// Emacs no longer holds: it stays on its build until it ends
			// (2026-12-15: a torn-down tab's page ran a pre-fix webapp
			// for an hour through four deploys, each recorded as pushed).
			d.deps.Reconnects.Withdraw(s.ws, restarttiming.ReconnectWeb)
			d.deps.HotReload.WebviewUnreached(s.ws)
			d.log.Error(opDecide, "a webview runs an older webapp and no Emacs host stream of its workspace stands to reload it", fields)
			continue
		}
		out.Recipients++
		d.log.Info(opDecide, "a webview runs an older webapp; pushed the reload", fields)
	}
	// THE WEB VIEW HOST is no workspace's webview, and a handover no longer
	// reloads it: its reload is the one reconcile every edge that can bring
	// it onto the installed webapp runs (webhost.go), this deploy among them.
	webhost := d.ReconcileWebhost(WebhostEdgeDeploy)
	if webhost > 0 {
		d.deps.HotReload.WebhostReloading()
	}
	d.deps.HotReload.WebappJudged()
	out.Recipients += webhost
	if out.Recipients > 0 {
		out.Kind = ReloadPushed
	}
	return out
}

// summarize renders a result for a record.
func summarize(r Result) map[string]string {
	out := make(map[string]string, len(r.Outcomes))
	for _, o := range r.Outcomes {
		out[string(o.Component)] = string(o.Kind)
	}
	return out
}

// processAlive is the kernel's answer: signal 0 reaches a live process.
func processAlive(pid int) bool {
	if pid <= 0 {
		return false
	}
	return syscall.Kill(pid, 0) == nil
}

// pathStands reports whether anything stands at PATH, and fails only a read
// that could not tell.
func pathStands(path string) (bool, error) {
	_, err := os.Lstat(path)
	switch {
	case err == nil:
		return true, nil
	case errors.Is(err, fs.ErrNotExist):
		return false, nil
	default:
		return false, err
	}
}
