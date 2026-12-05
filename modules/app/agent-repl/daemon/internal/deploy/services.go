package deploy

import (
	"bytes"
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"strings"
	"time"

	"agentrepl/logging/buildreport"
	"agentrepl/logging/logsite"

	"agent-repld/internal/buildid"
	"agent-repld/internal/deployprogress"
	"agent-repld/internal/dlog"
	"agent-repld/internal/features"
	"agent-repld/internal/holderensure"
	"agent-repld/internal/kernelevent"
	"agent-repld/internal/restarttiming"
)

// The labels of the services a deploy restarts: each is the launchd label,
// and the systemd unit's name before its `.service`.
const (
	StoreLabel   = "com.agentrepl.shim-store"
	SidecarLabel = "com.agentrepl.shim-claude-sidecar"
	ZettelLabel  = "com.agentrepl.zettel"
	TestsLabel   = "com.agentrepl.tests"
	// WifiLabel is the persistent-wifi service.
	WifiLabel = "com.agentrepl.persistent-wifi"
	// WatcherLabel is the Watcher service.
	WatcherLabel = "com.agentrepl.watcher"
	// LoginLabel is the Login service.
	LoginLabel = "com.agentrepl.login"
	// ChessboardLabel is the chess board service.
	ChessboardLabel = "com.agentrepl.chessboard"
	// NewsDigestLabel is the news digest service.
	NewsDigestLabel = "com.agentrepl.news-digest"
	// ResourcesLabel is the Resource Manager service.
	ResourcesLabel = "com.agentrepl.resources"
	// LauncherLabel is the launcher's launchd agent.
	LauncherLabel = "app.zettel.launcher"
	// RetiredNotifierLabel is the launch agent the launcher replaced. Both
	// ran the same Zettel.app --resident, so a machine still holding the old
	// one saw it lose the run lock and exit, and launchd (KeepAlive) start it
	// again every ThrottleInterval, forever.
	RetiredNotifierLabel = "com.agentrepl.notifier"
)

// Standalone is a service no other service's restart moves, and that moves
// none: zettel, the test service, the persistent-wifi service, the Watcher
// service, the login service, the chess board service, the news digest service
// and the Resource Manager. Every one is built, installed, judged, restarted,
// rolled back and kept current at boot by the same code, from its entry in
// Standalones.
type Standalone struct {
	// Component names it in a deploy's outcomes.
	Component Component
	// Label is its service manager label.
	Label string
	// Service is its binary's and its build report's name.
	Service string
	// Progress names it on the update line.
	Progress deployprogress.Component
	// Short and Display name it in records: "the <Short> restart failed",
	// "restarted <Display>".
	Short, Display string
	// Held is a service that takes its socket from a socket holder
	// (Restarter.Holders), ensured before it starts or restarts.
	Held bool
	// Timing names its restart in the restart series
	// (restarttiming.ServiceRestart).
	Timing restarttiming.Service
	// Feature is the optional feature it belongs to (features.Names), empty
	// for a service every machine runs. While its feature is off it is
	// never installed, restarted or checked, and the installer removes it.
	Feature string
}

// The standalone services.
var (
	Zettel = Standalone{Component: ComponentZettel, Label: ZettelLabel, Service: buildreport.ServiceZettel,
		Progress: deployprogress.Zettel, Short: "zettel", Display: "zettel", Timing: restarttiming.Zettel}
	Tests = Standalone{Component: ComponentTests, Label: TestsLabel, Service: buildreport.ServiceTests,
		Progress: deployprogress.Tests, Short: "test service", Display: "the test service", Timing: restarttiming.Tests}
	Wifi = Standalone{Component: ComponentPersistentWifi, Label: WifiLabel, Service: buildreport.ServicePersistentWifi,
		Progress: deployprogress.PersistentWifi, Short: "persistent-wifi service", Display: "the persistent-wifi service",
		Held: true, Timing: restarttiming.PersistentWifi}
	Watcher = Standalone{Component: ComponentWatcher, Label: WatcherLabel, Service: buildreport.ServiceWatcher,
		Progress: deployprogress.Watcher, Short: "Watcher service", Display: "the Watcher service",
		Held: true, Timing: restarttiming.Watcher}
	Login = Standalone{Component: ComponentLogin, Label: LoginLabel, Service: buildreport.ServiceLogin,
		Progress: deployprogress.Login, Short: "login service", Display: "the login service",
		Held: true, Timing: restarttiming.Login}
	Chessboard = Standalone{Component: ComponentChessboard, Label: ChessboardLabel, Service: buildreport.ServiceChessboard,
		Progress: deployprogress.Chessboard, Short: "chess board service", Display: "the chess board service",
		Held: true, Timing: restarttiming.Chessboard, Feature: features.Chesscom}
	NewsDigest = Standalone{Component: ComponentNewsDigest, Label: NewsDigestLabel, Service: buildreport.ServiceNewsDigest,
		Progress: deployprogress.NewsDigest, Short: "news digest service", Display: "the news digest service",
		Held: true, Timing: restarttiming.NewsDigest}
	Resources = Standalone{Component: ComponentResources, Label: ResourcesLabel, Service: buildreport.ServiceResources,
		Progress: deployprogress.Resources, Short: "Resource Manager", Display: "the Resource Manager",
		Held: true, Timing: restarttiming.Resources}
)

// Standalones is every standalone service, in the order a deploy reports them.
var Standalones = []Standalone{Zettel, Tests, Wifi, Watcher, Login, Chessboard, NewsDigest, Resources}

// StandalonesFor answers the standalone services whose feature ON leaves on,
// in Standalones' order. A Feature that names no feature is a bug in this
// table, so it panics.
func StandalonesFor(on features.Set) []Standalone {
	var out []Standalone
	for _, s := range Standalones {
		var enabledBy []string
		if s.Feature != "" {
			enabledBy = []string{s.Feature}
		}
		enabled, err := on.Enables(enabledBy)
		if err != nil {
			panic(fmt.Sprintf("deploy: the standalone service %s: %v", s.Component, err))
		}
		if enabled {
			out = append(out, s)
		}
	}
	return out
}

// restartWith is S's restart through services, in the one shape a deploy's
// restartOnto and its rollbackRestart take.
func (s Standalone) restartWith(services Services) func(context.Context) error {
	return func(ctx context.Context) error { return services.RestartStandalone(ctx, s) }
}

const opServices = "daemon.deploy.services"

// ServiceManager is the slice of the host's service manager a service restart
// drives: launchd on macOS (Launchctl), systemd's per-user manager on Linux
// (SystemdUser). Every service is kept alive (launchd's KeepAlive, systemd's
// Restart=always), so a service the manager HOLDS comes back on its own when
// its process dies, and one it does not hold stays down until something starts
// it. A test drives a scripted fake, and NO TEST EVER REACHES A LIVE SERVICE
// MANAGER.
type ServiceManager interface {
	// Status reports whether the manager holds the label (keeps it running)
	// and, when it does, the running pid (0 when held but not running).
	Status(ctx context.Context, label string) (held bool, pid int, err error)
	// Restart restarts a held service in place, on the definition the
	// manager loaded.
	Restart(ctx context.Context, label string) error
	// Stop takes the service out of the manager's keeping, so nothing
	// relaunches it. A service the manager no longer holds may answer an
	// error wrapping ErrServiceNotLoaded: it is already where Stop leads.
	Stop(ctx context.Context, label string) error
	// Start brings the service back from its installed definition AS IT IS
	// NOW and runs it: a definition changed since the manager last loaded it
	// is the one started.
	Start(ctx context.Context, label string) error
	// Definition is the installed definition Start brings label back from:
	// a launchd plist, or a systemd unit file.
	Definition(label string) string
}

// ServiceWindows bound a service restart's waits. Each is a FAILURE BOUND,
// never a cadence: every wait ends on the kernel's own report (a process's
// exit, the socket's directory or the store's log changing), and a window
// only says how long that report may take before the step is a failure.
type ServiceWindows struct {
	// Stall is how long the store may go without writing a byte to its log
	// while its socket is still absent before it is called wedged. A boot that
	// is visibly working resets it.
	Stall time.Duration
	// Max is the upper bound on any one wait, however busy the service looks.
	Max time.Duration
}

// DefaultServiceWindows are the ported deploy chain's bounds: a 15s stall
// budget and a 180s ceiling.
var DefaultServiceWindows = ServiceWindows{Stall: 15 * time.Second, Max: 180 * time.Second}

// Restarter restarts the store and the sidecar in the RECORDED SAFE ORDER.
//
// WHY THE SIDECAR IS STOPPED BEFORE THE STORE IS RESTARTED. A store
// restart unlinks store.sock and does not rebind it until the new process is
// serving. The sidecar writes into that socket continuously, so a store
// restart taken underneath a RUNNING sidecar is an error storm in the
// sidecar's log for as long as the gap lasts (2026-09-13: `storeclient-write-
// batch` "no such file or directory", `store-write` "cursor not advanced",
// `production-suspended`, every one of them the deploy's own doing). The order
// with none of that — sidecar down, store down, store up, sidecar up — is the
// one bin/store-reset.sh records too.
//
// AND THE STOP IS THE SERVICE MANAGER'S, NOT `kill`: every service is kept
// alive, so the manager answers a signalled process with a new pid within a
// second. Stop takes the service out of the manager's keeping (launchd's
// bootout, systemd's stop); Start puts it back.
type Restarter struct {
	Services ServiceManager
	// Features are the optional features that are on: the boot ensures only
	// the standalone services they leave on (StandalonesFor).
	Features features.Set
	// StoreSocket is the store's socket, which the new process binds once it
	// is serving.
	StoreSocket string
	// StoreLog is the store's standard error log: the only view of a
	// boot in progress.
	StoreLog string
	Windows  ServiceWindows
	Clock    Clock
	Log      dlog.Logger
	// CacheBin is where the service manager runs the services from: the installed build a
	// running service is judged against (EnsureCurrent).
	CacheBin string
	// ReportDir is where the services write their build reports.
	ReportDir string
	// Alive reports whether a process is running; nil is the kernel's answer.
	Alive func(pid int) bool
	// ProcessExit waits for a process's exit, until ctx ends; nil is the
	// kernel's own exit event (kernelevent.WaitExit). A process already gone
	// answers at once.
	ProcessExit func(ctx context.Context, pid int) error
	// Restarts records how long each store and sidecar restart took
	// (restarttiming.ServiceRestart). REQUIRED; runtimemetrics.Surface is
	// the production one.
	Restarts restarttiming.Recorder
	// ResourceWindows measures the restarted services while each restart
	// runs: their CPU and memory as they come back
	// (restarttiming.Windows). REQUIRED; runtimemetrics.Surface is the
	// production one.
	ResourceWindows restarttiming.Windows
	// Define writes label's definition from its requirements entry, where
	// Services.Definition finds it, so a restart runs the definition its
	// requirements render now (redefine). REQUIRED; ScriptRequirements.Define
	// is the production one (bin/requirements.sh define-service).
	Define func(ctx context.Context, label string) error
	// EnsureService builds and installs label's program when it is not
	// installed, writes its definition from its requirements entry, and
	// starts it when the service manager does not hold it, leaving a held one
	// running: a service added since this machine's install is built and
	// installed before it is started, never started on a program that is not
	// there. REQUIRED; ScriptRequirements.EnsureService is the production one
	// (bin/requirements.sh ensure-service).
	EnsureService func(ctx context.Context, label string) error
	// EnsureHolder proves the socket holder ID serves, installing it when
	// none does (holderensure.Ensurer.EnsureID). The store takes its sockets
	// from StoreHolder, so the holder is ensured before the store starts or
	// restarts. REQUIRED.
	EnsureHolder func(ctx context.Context, id string) error
	// HolderServing reports whether the socket holder ID serves, by its cheap
	// probe (holderensure.Ensurer.ServingID), installing nothing. REQUIRED
	// when StoreHolder is set.
	HolderServing func(ctx context.Context, id string) (bool, error)
	// TestRuns takes every merge gate's run off the test service before its
	// restart and holds the gates off it until it answers again
	// (merge.Orchestrator.TakeTestRunsOff). REQUIRED to restart the test
	// service.
	TestRuns TestRuns
	// TestsSocket is the test service's socket, which its new process binds
	// once it serves. REQUIRED to restart the test service.
	TestsSocket string
	// TestsAnswer makes one call of the test service and answers nil once it
	// answered (testsclient.Client.Answers). REQUIRED to restart the test
	// service.
	TestsAnswer func(ctx context.Context) error
	// StoreHolder is the id of the socket holder that holds StoreSocket, the
	// one the store takes its sockets from (holderensure.HolderOfSocket);
	// empty when no declared holder holds that socket, and then the store
	// binds its own and no holder is ensured for it.
	StoreHolder string
	// LauncherApp is the installed launcher (Live.LauncherApp), RegisterApp
	// registers a bundle with LaunchServices (lsregister -f), and
	// LauncherHolder is the id of the socket holder that holds the socket
	// the launcher accepts banners on (holderensure.HolderOfSocket), ensured
	// before the launcher starts or restarts; empty when no declared holder
	// holds that socket (a harness's own), and then none is ensured. All three
	// are set on macOS only, where RestartLauncher runs.
	LauncherApp    string
	RegisterApp    func(ctx context.Context, bundle string) error
	LauncherHolder string
	// Holders are the id of the socket holder that holds each Held
	// standalone's socket (holderensure.HolderOfSocket), by its component,
	// ensured before the service starts or restarts; a service with none (a
	// harness's own socket, no declared holder) has none ensured.
	Holders map[Component]string
}

// serviceWindowBounds bound each service restart's resource window: about
// three times the p99 of its restart over the 7 days to 2026-11-20 (the
// store's 12s, the sidecar's 6.4s).
var serviceWindowBounds = map[restarttiming.Service]time.Duration{
	restarttiming.Store:   30 * time.Second,
	restarttiming.Sidecar: 20 * time.Second,
}

// serviceWatches are the processes each service restart brings back: the
// store's restart takes the sidecar down and back with it.
var serviceWatches = map[restarttiming.Service][]restarttiming.Watched{
	restarttiming.Store:   {{Process: restarttiming.ProcessStore}, {Process: restarttiming.ProcessSidecar}},
	restarttiming.Sidecar: {{Process: restarttiming.ProcessSidecar}},
}

// timed runs restart and records how long it took as service's restart,
// measuring the services it brings back while it runs.
func (r *Restarter) timed(service restarttiming.Service, restart func() error) error {
	began := r.Clock.Now()
	// ONLY THE STORE AND THE SIDECAR ARE WATCHED: the other services are
	// timed alone, since no resource window bound was measured for them.
	closeWindow := func() {}
	if watches, watched := serviceWatches[service]; watched {
		closeWindow = r.ResourceWindows.OpenWindow(restarttiming.ServiceRestart, string(service), serviceWindowBounds[service], watches...)
	}
	err := restart()
	closeWindow()
	r.Restarts.ObserveRestart(restarttiming.OfService(service, restarttiming.OutcomeOf(err), r.Clock.Now().Sub(began)))
	return err
}

// RestartStore restarts the store — and, because its socket is out while it
// restarts, the sidecar with it — in the recorded safe order. It is timed as
// the store's restart, from the sidecar's stop to its bootstrap back.
func (r *Restarter) RestartStore(ctx context.Context) error {
	return r.timed(restarttiming.Store, func() error { return r.restartStore(ctx, false) })
}

// restartStore restarts the store in the safe order. RELOAD reloads it on
// its definition even when the rewrite left the file as it was: a store
// moved onto its holder runs the definition on disk, never the one launchd
// loaded before the holder existed.
func (r *Restarter) restartStore(ctx context.Context, reload bool) error {
	definition := r.Services.Definition(SidecarLabel)
	fields := dlog.Context{"store": StoreLabel, "sidecar": SidecarLabel, "sidecar_definition": definition}

	// THE DEFINITION IS PROVED BEFORE ANYTHING IS STOPPED. A stop with no definition
	// to bootstrap back from would leave the host with no sidecar and no way
	// to return one.
	if _, err := os.Stat(definition); err != nil {
		r.Log.Error(opServices, "the sidecar's service definition is missing; nothing was stopped", dlog.WithCause(fields, err))
		return fmt.Errorf("deploy: the store restart boots the sidecar out and needs %s to bring it back: %w "+
			"(re-run .claude/install.sh)", definition, err)
	}
	// THE STORE'S HOLDER AND ITS DEFINITION ARE SETTLED BEFORE ANYTHING IS
	// STOPPED: a store whose definition takes its sockets from a holder that
	// is not up could not boot, and the sidecar would be left down with it.
	if err := r.ensureStoreHolder(ctx, fields); err != nil {
		return err
	}
	changed, err := r.redefine(ctx, StoreLabel, fields)
	if err != nil {
		return err
	}
	if err := r.stopService(ctx, SidecarLabel, "the sidecar", "the store was NOT restarted", fields); err != nil {
		return err
	}
	r.Log.Info(opServices, "restarting the store", dlog.Merge(fields, dlog.Context{"definition_changed": changed, "reload": reload}))
	if err := r.restartOn(ctx, StoreLabel, changed || reload, fields); err != nil {
		r.failed(logsite.Msg("the store restart failed; the sidecar is down and was NOT started again"), fields, err)
		return fmt.Errorf("deploy: restart %s: %w", StoreLabel, err)
	}
	if err := r.awaitStoreSocket(ctx, fields); err != nil {
		return err
	}
	r.Log.Info(opServices, "the store is serving; starting the sidecar", fields)
	if err := r.Services.Start(ctx, SidecarLabel); err != nil {
		r.failed(logsite.Msg("the sidecar could not be started back"), fields, err)
		return fmt.Errorf("deploy: start %s: %w", SidecarLabel, err)
	}
	r.Log.Info(opServices, "restarted the store and the sidecar in the safe order", fields)
	return nil
}

// EnsureLoaded makes sure the service manager holds both services, STARTING
// ONE IT DOES NOT HOLD, so a daemon never brings shims up against a host
// whose store is gone for good. Both plists set KeepAlive, so a loaded service
// that dies comes back on its own; an UNLOADED one (a `launchctl bootout`, a
// deploy that ended between its bootout and its bootstrap) stays down until
// something bootstraps it, and every shim then retries a socket that never
// appears. MEASURED, 2026-09-30 22:41:12: a boot with the store booted out
// brought five shims up into ~80s of `connect ENOENT .../store.sock` and
// blank feeds, until a hand-run bootstrap brought it back.
//
// The store comes first and its socket is awaited before the sidecar is
// bootstrapped, the same order RestartStore keeps: a sidecar started against
// an absent socket is an error storm in its log. A service already loaded is
// left exactly as it is.
func (r *Restarter) EnsureLoaded(ctx context.Context) error {
	_, _, err := r.ensureBothLoaded(ctx)
	return err
}

// ensureBothLoaded is EnsureLoaded, answering which of the two it bootstrapped.
func (r *Restarter) ensureBothLoaded(ctx context.Context) (storeBootstrapped, sidecarBootstrapped bool, err error) {
	fields := dlog.Context{"store": StoreLabel, "sidecar": SidecarLabel}
	storeBootstrapped, err = r.ensureLoaded(ctx, StoreLabel, fields)
	if err != nil {
		return false, false, err
	}
	if storeBootstrapped {
		if err := r.awaitStoreSocket(ctx, fields); err != nil {
			return true, false, err
		}
	}
	sidecarBootstrapped, err = r.ensureLoaded(ctx, SidecarLabel, fields)
	if err != nil {
		return storeBootstrapped, false, err
	}
	r.Log.Debug(opServices, "the service manager holds both services", fields)
	return storeBootstrapped, sidecarBootstrapped, nil
}

// RestartLauncher ensures the launcher's socket holder serves, registers the
// installed launcher with LaunchServices, so macOS attributes its banners to
// the bundle now standing, and restarts its service onto it. A banner posted
// while the launcher is out waits in its held socket's backlog until it
// accepts again.
func (r *Restarter) RestartLauncher(ctx context.Context) error {
	return r.timed(restarttiming.Launcher, func() error { return r.restartLauncher(ctx) })
}

// restartLauncher is RestartLauncher's work.
func (r *Restarter) restartLauncher(ctx context.Context) error {
	fields := dlog.Context{"launcher": LauncherLabel, "app": r.LauncherApp, "holder": r.LauncherHolder}
	if r.RegisterApp == nil || r.LauncherApp == "" {
		panic("deploy: RestartLauncher on a restarter with no launcher to register")
	}
	if err := r.retireService(ctx, RetiredNotifierLabel, "the retired notifier", fields); err != nil {
		return err
	}
	if err := r.ensureHolderOf(ctx, "the launcher", r.LauncherHolder, fields); err != nil {
		return err
	}
	if err := r.RegisterApp(ctx, r.LauncherApp); err != nil {
		r.failed(logsite.Msg("registering the launcher with LaunchServices failed"), fields, err)
		return fmt.Errorf("deploy: register %s: %w", r.LauncherApp, err)
	}
	// A SERVICE THAT IS NOT LOADED IS STARTED from its installed definition,
	// which starts the installed app; one whose definition the installer
	// never wrote fails naming .claude/install.sh.
	bootstrapped, err := r.ensureLoaded(ctx, LauncherLabel, fields)
	if err != nil {
		return err
	}
	if bootstrapped {
		r.Log.Info(opServices, "registered the launcher and started its service", fields)
		return nil
	}
	if err := r.Services.Restart(ctx, LauncherLabel); err != nil {
		r.failed(logsite.Msg("the launcher restart failed"), fields, err)
		return fmt.Errorf("deploy: restart %s: %w", LauncherLabel, err)
	}
	r.Log.Info(opServices, "registered and restarted the launcher", fields)
	return nil
}

// retireService boots a service this build no longer ships out of the service
// manager and deletes its installed definition, so every machine that
// installed it heals on its next deploy. A service the manager does not hold
// and a definition that is absent are the retired state already, and log
// nothing. A bootout or removal that fails is logged and is the error: the
// retired service would keep running beside its replacement.
func (r *Restarter) retireService(ctx context.Context, label, what string, fields dlog.Context) error {
	fields = dlog.Merge(fields, dlog.Context{"retired_label": label})
	definition := r.Services.Definition(label)
	held, pid, err := r.Services.Status(ctx, label)
	if err != nil {
		r.failed(logsite.Msg("could not read the retired service's service-manager state"), fields, err)
		return fmt.Errorf("deploy: read %s: %w", label, err)
	}
	if held {
		if err := r.Services.Stop(ctx, label); err != nil && !errors.Is(err, ErrServiceNotLoaded) {
			r.failed(logsite.Msg("booting out the retired service failed"), dlog.Merge(fields, dlog.Context{"pid": pid}), err)
			return fmt.Errorf("deploy: retire %s: %w", label, err)
		}
		r.Log.With(fields).Info(opServices, "booted out {what}", dlog.Context{"what": what, "pid": pid})
	}
	if err := os.Remove(definition); errors.Is(err, os.ErrNotExist) {
		return nil
	} else if err != nil {
		r.failed(logsite.Msg("deleting the retired service's definition failed"), dlog.Merge(fields, dlog.Context{"definition": definition}), err)
		return fmt.Errorf("deploy: delete %s: %w", definition, err)
	}
	r.Log.With(fields).Info(opServices, "deleted {what}'s definition", dlog.Context{"what": what, "definition": definition})
	return nil
}

// RestartStandalone restarts standalone service S alone. Nothing else
// depends on its socket but the daemon's own calls, which fail loudly while
// it is out -- but for the merge gates' runs on the test service, which are
// taken off it first and held until it answers again (restartTests).
func (r *Restarter) RestartStandalone(ctx context.Context, s Standalone) error {
	return r.timed(s.Timing, func() error {
		if s.Component == ComponentTests {
			return r.restartTests(ctx, s)
		}
		return r.restartStandalone(ctx, s)
	})
}

// restartStandalone is RestartStandalone's restart of S on the service
// manager.
func (r *Restarter) restartStandalone(ctx context.Context, s Standalone) error {
	fields := dlog.Context{s.Short: s.Label}
	if err := r.ensureStandaloneHolder(ctx, s, fields); err != nil {
		return err
	}
	if err := r.ensureStandaloneInstalled(ctx, s, fields); err != nil {
		return err
	}
	// A SERVICE THE MANAGER DOES NOT HOLD CANNOT BE KICKSTARTED (2026-11-16:
	// the test service's first deploy failed with launchctl exit 113 and
	// rolled the whole deploy back). It is loaded from its definition, or
	// built, installed and loaded from its requirements entry when that is
	// missing (ensureLoaded), and a service just started from the installed
	// build needs no restart.
	bootstrapped, err := r.ensureLoaded(ctx, s.Label, fields)
	if err != nil {
		return err
	}
	if bootstrapped {
		r.Log.With(fields).Info(opServices, "{display} was not loaded; it was started from the installed build, so it is not restarted", dlog.Context{"display": s.Display})
		return nil
	}
	changed, err := r.redefine(ctx, s.Label, fields)
	if err != nil {
		return err
	}
	if err := r.restartOn(ctx, s.Label, changed, fields); err != nil {
		r.failed(logsite.Msg("the {short} restart failed"), dlog.Merge(fields, dlog.Context{"short": s.Short}), err)
		return fmt.Errorf("deploy: restart %s: %w", s.Label, err)
	}
	r.Log.With(fields).Info(opServices, "restarted {display}", dlog.Context{"display": s.Display})
	return nil
}

// EnsureStandaloneCurrent is the boot's step for standalone service S: the
// service manager holds it, and it runs the installed build (restarted alone
// when it does not). It is independent of the store and the sidecar -- no
// shim writes into it -- so the boot runs it beside the bring-ups, never
// before a shim starts.
func (r *Restarter) EnsureStandaloneCurrent(ctx context.Context, s Standalone) error {
	fields := dlog.Context{s.Short: s.Label}
	if err := r.ensureStandaloneHolder(ctx, s, fields); err != nil {
		return err
	}
	if err := r.ensureStandaloneInstalled(ctx, s, fields); err != nil {
		return err
	}
	bootstrapped, err := r.ensureLoaded(ctx, s.Label, fields)
	if err != nil {
		return err
	}
	stale, err := r.runningStale(ctx, bootstrapped, s.Component, s.Label, s.Service)
	if err != nil {
		return err
	}
	if stale {
		r.Log.Info(opServices, "the running {short} is not the installed build; restarting it", dlog.Context{"short": s.Short})
		return r.RestartStandalone(ctx, s)
	}
	r.Log.Debug(opServices, "{short} runs the installed build", dlog.Context{"short": s.Short})
	return nil
}

// EnsureStandaloneLoaded makes sure the service manager holds standalone
// service S, and touches nothing that runs: a joining successor's step,
// which must not restart a service the incumbent is still serving through.
func (r *Restarter) EnsureStandaloneLoaded(ctx context.Context, s Standalone) error {
	fields := dlog.Context{s.Short: s.Label}
	if err := r.ensureStandaloneHolder(ctx, s, fields); err != nil {
		return err
	}
	if err := r.ensureStandaloneInstalled(ctx, s, fields); err != nil {
		return err
	}
	_, err := r.ensureLoaded(ctx, s.Label, fields)
	return err
}

// ensureStandaloneInstalled builds and installs standalone service S from its
// requirements entry when its binary is not installed in CacheBin
// (EnsureService), so nothing loads, starts or judges a service whose program
// is not there: a definition written with no binary beside it (2026-11-26,
// the persistent-wifi service) had launchd respawn it at exit 127 every 10s.
// Its holder is ensured first (ensureStandaloneHolder).
func (r *Restarter) ensureStandaloneInstalled(ctx context.Context, s Standalone, fields dlog.Context) error {
	installed := filepath.Join(r.CacheBin, s.Service)
	fields = dlog.Merge(fields, dlog.Context{"label": s.Label, "service": s.Service, "installed": installed})
	_, err := os.Stat(installed)
	if err == nil {
		return nil
	}
	if !errors.Is(err, os.ErrNotExist) {
		r.Log.Error(opServices, "the service's installed binary cannot be read", dlog.WithCause(fields, err))
		return fmt.Errorf("deploy: read the installed %s %s: %w", s.Service, installed, err)
	}
	r.Log.Info(opServices, "the service's binary is not installed; it is built and installed from its requirements entry", fields)
	if err := r.EnsureService(ctx, s.Label); err != nil {
		r.failed(logsite.Msg("a service whose binary is not installed could not be built and installed from its requirements entry"), fields, err)
		return fmt.Errorf("deploy: build and install %s from its requirements entry: %w", s.Label, err)
	}
	return nil
}

// ensureStandaloneHolder ensures the socket holder of standalone service S,
// when S is Held, before anything starts S: its definition takes its socket
// from the holder, S's own (Holders): the persistent-wifi, Watcher, login and
// news digest services and the Resource Manager.
func (r *Restarter) ensureStandaloneHolder(ctx context.Context, s Standalone, fields dlog.Context) error {
	if !s.Held {
		return nil
	}
	return r.ensureHolderOf(ctx, s.Display, r.Holders[s.Component], fields)
}

// EnsureStandalonesCurrent is EnsureStandaloneCurrent for every standalone
// service, each tried whatever the others answered; the first failure is the
// answer.
func (r *Restarter) EnsureStandalonesCurrent(ctx context.Context) error {
	return r.eachStandalone(func(s Standalone) error { return r.EnsureStandaloneCurrent(ctx, s) })
}

// EnsureStandalonesLoaded is EnsureStandaloneLoaded for every standalone
// service, each tried whatever the others answered.
func (r *Restarter) EnsureStandalonesLoaded(ctx context.Context) error {
	return r.eachStandalone(func(s Standalone) error { return r.EnsureStandaloneLoaded(ctx, s) })
}

// eachStandalone runs STEP for every standalone service whose feature
// r.Features leaves on, and joins what failed.
func (r *Restarter) eachStandalone(step func(Standalone) error) error {
	var errs []error
	for _, s := range StandalonesFor(r.Features) {
		if err := step(s); err != nil {
			errs = append(errs, err)
		}
	}
	return errors.Join(errs...)
}

// EnsureCurrent is the BOOT's service step: the service manager holds both services
// (EnsureLoaded), and neither RUNS an older build than the one installed in
// CacheBin. A running service whose build report is not the installed build
// is restarted in the recorded safe order (RestartStore, which takes the
// sidecar with it, or RestartSidecar alone), judged by the ONE staleness
// check a deploy uses (serviceStaleness).
//
// The boot runs it as its two halves (EnsureStoreCurrent before any shim
// starts, then the sidecar half it answers, beside the bring-ups);
// EnsureCurrent is both, in order.
//
// THE STORE IS CURRENT BEFORE ANY SHIM STARTS, and that is the whole point of
// it. A bounce rebuilds and installs the services' binaries, stands the daemon
// down, and leaves the services to the daemon that boots next: restarted here,
// the store is down only while no shim exists to lose it. Stopped from outside instead,
// they went down under whatever the freshly relaunched daemon had already
// started (2026-10-03).
//
// Only a RUNNING service is judged. One this call just bootstrapped runs the
// installed build by construction, and one launchd holds with no process
// starts from the installed build when it next runs; restarting either would
// buy nothing. An installed build that cannot be read is an error: nothing
// can then prove the running service current, and nothing could restart it
// onto a build that is not there.
func (r *Restarter) EnsureCurrent(ctx context.Context) error {
	sidecar, err := r.EnsureStoreCurrent(ctx)
	if err != nil {
		return err
	}
	if err := sidecar(ctx); err != nil {
		return err
	}
	return r.EnsureStandalonesCurrent(ctx)
}

// EnsureStoreCurrent is EnsureCurrent's FIRST HALF, the one shims must wait
// for: the service manager holds both services, and the store runs the installed build
// (restarted, with the sidecar, when it did not). It answers the SECOND
// HALF, the sidecar's own judgement and restart, for the caller to run once
// shims may start.
//
// THE SIDECAR NEED NOT BE CURRENT BEFORE A SHIM STARTS. Only the store is: a
// shim writes into it from its first record, and a store restart under a
// shim loses what the shim wrote meanwhile. The sidecar only reads
// transcripts the shims write and resumes from the cursors it keeps in the
// store, so a sidecar-only restart beside running shims loses nothing —
// exactly what a deploy's RestartSidecar already does under live sessions.
// Holding every bring-up on it instead cost a boot the whole kickstart: 29s
// on 2026-10-12, with every workspace's tab waiting on it.
func (r *Restarter) EnsureStoreCurrent(ctx context.Context) (func(context.Context) error, error) {
	storeBootstrapped, sidecarBootstrapped, err := r.ensureBothLoaded(ctx)
	if err != nil {
		return nil, err
	}
	storeStale, err := r.runningStale(ctx, storeBootstrapped, ComponentStore, StoreLabel, buildreport.ServiceStore)
	if err != nil {
		return nil, err
	}
	offHolder, err := r.storeOffItsHolder(ctx)
	if err != nil {
		return nil, err
	}
	if storeStale || offHolder {
		// A STORE RESTART RESTARTS THE SIDECAR TOO: its socket is out while the
		// store restarts, and a fresh pair is the known-good state.
		if storeStale {
			r.Log.Info(opServices, "the running store is not the installed build; restarting it, and the sidecar with it, before any shim starts", nil)
		} else {
			r.Log.Info(opServices, "the store's holder is not up, so the store binds its own sockets; moving it onto its holder, and restarting the sidecar with it, before any shim starts", dlog.Context{"holder": r.StoreHolder})
		}
		if err := r.timed(restarttiming.Store, func() error { return r.restartStore(ctx, offHolder) }); err != nil {
			return nil, err
		}
		return func(context.Context) error {
			r.Log.Debug(opServices, "the store's restart already restarted the sidecar onto the installed build", nil)
			return nil
		}, nil
	}
	return func(ctx context.Context) error { return r.ensureSidecarCurrent(ctx, sidecarBootstrapped) }, nil
}

// storeOffItsHolder reports whether the store's declared holder is not
// serving, so the store still binds its own sockets (a machine onto which the
// holder came after its install): the cheap probe is the whole cost when it
// serves (HolderServing). A store at a socket no holder declares is never off
// one.
func (r *Restarter) storeOffItsHolder(ctx context.Context) (bool, error) {
	if r.StoreHolder == "" {
		return false, nil
	}
	serving, err := r.HolderServing(ctx, r.StoreHolder)
	if err != nil {
		// The probe recorded its own failure (holderensure).
		return false, fmt.Errorf("deploy: probe the store's socket holder %s: %w", r.StoreHolder, err)
	}
	return !serving, nil
}

// ensureSidecarCurrent is EnsureCurrent's second half: the sidecar's build
// judged and, when stale, the sidecar restarted alone. BOOTSTRAPPED says the
// first half just started it from the installed build.
func (r *Restarter) ensureSidecarCurrent(ctx context.Context, bootstrapped bool) error {
	sidecarStale, err := r.runningStale(ctx, bootstrapped, ComponentSidecar, SidecarLabel, buildreport.ServiceSidecar)
	if err != nil {
		return err
	}
	if sidecarStale {
		r.Log.Info(opServices, "the running sidecar is not the installed build; restarting it", nil)
		return r.RestartSidecar(ctx)
	}
	r.Log.Debug(opServices, "both services run the installed build", nil)
	return nil
}

// runningStale answers whether the service the manager runs under label is
// running a build other than the one installed for it. BOOTSTRAPPED says this
// boot just started it, from the installed build.
func (r *Restarter) runningStale(ctx context.Context, bootstrapped bool, component Component, label, service string) (bool, error) {
	fields := dlog.Context{"label": label, "service": service}
	if bootstrapped {
		r.Log.Debug(opServices, "the service was just started from the installed build", fields)
		return false, nil
	}
	_, pid, err := r.Services.Status(ctx, label)
	if err != nil {
		r.failed(logsite.Msg("could not read a service's service-manager state to judge its build"), fields, err)
		return false, fmt.Errorf("deploy: read %s: %w", label, err)
	}
	if pid == 0 {
		r.Log.Debug(opServices, "the service manager runs no process for the service; it starts from the installed build", fields)
		return false, nil
	}
	installed := filepath.Join(r.CacheBin, service)
	fresh, err := buildid.File(installed)
	if err != nil {
		r.Log.Error(opServices, "the service's installed build could not be read; its running build cannot be judged", dlog.WithCause(dlog.Merge(fields, dlog.Context{"installed": installed}), err))
		return false, fmt.Errorf("deploy: read the installed %s %s: %w", service, installed, err)
	}
	alive := r.Alive
	if alive == nil {
		alive = processAlive
	}
	return serviceStaleness{reportDir: r.ReportDir, alive: alive, log: r.Log, op: opServices}.stale(component, service, fresh), nil
}

// ensureLoaded starts label from its installed definition when the service
// manager does not hold it, and reports whether it did. A service with no
// definition is built, installed and started from its requirements entry
// (EnsureService).
func (r *Restarter) ensureLoaded(ctx context.Context, label string, fields dlog.Context) (bool, error) {
	definition := r.Services.Definition(label)
	fields = dlog.Merge(fields, dlog.Context{"label": label, "definition": definition})
	loaded, _, err := r.Services.Status(ctx, label)
	if err != nil {
		r.failed(logsite.Msg("could not read a service's service-manager state"), fields, err)
		return false, fmt.Errorf("deploy: read %s: %w", label, err)
	}
	if loaded {
		return false, nil
	}
	_, statErr := os.Stat(definition)
	if statErr != nil && !errors.Is(statErr, os.ErrNotExist) {
		r.Log.Error(opServices, "a service is not loaded and its definition cannot be read", dlog.WithCause(fields, statErr))
		return false, fmt.Errorf("deploy: %s is not loaded and %s cannot be read: %w", label, definition, statErr)
	}
	if label == StoreLabel {
		if err := r.ensureStoreHolder(ctx, fields); err != nil {
			return false, err
		}
	}
	if errors.Is(statErr, os.ErrNotExist) {
		// A SERVICE ADDED SINCE THIS MACHINE'S INSTALL (2026-11-16: the test
		// service shipped, and no deploy could start it, so no merge gate
		// ran): it is brought up from its requirements entry, by the same
		// renderer install uses. AND ITS PROGRAM IS BUILT AND INSTALLED FIRST
		// (2026-11-26: the persistent-wifi service's first deploy was run by
		// a daemon that predated it, so no binary was installed, and the
		// definition alone had launchd respawn it at exit 127 every 10s).
		r.Log.Info(opServices, "a service is not loaded and has no definition; it is built, installed and loaded from its requirements entry", fields)
		if err := r.EnsureService(ctx, label); err != nil {
			r.failed(logsite.Msg("a service could not be built, installed and loaded from its requirements entry"), fields, err)
			return false, fmt.Errorf("deploy: bring up %s from its requirements entry: %w", label, err)
		}
		if _, err := os.Stat(definition); err != nil {
			r.Log.Error(opServices, "a service's definition is still missing after it was written", dlog.WithCause(fields, err))
			return false, fmt.Errorf("deploy: %s was written but %s is still unreadable: %w", label, definition, err)
		}
		return true, nil
	}
	r.Log.Info(opServices, "a service was not loaded; starting it", fields)
	if err := r.Services.Start(ctx, label); err != nil {
		r.failed(logsite.Msg("a service could not be started"), fields, err)
		return false, fmt.Errorf("deploy: start %s: %w", label, err)
	}
	return true, nil
}

// ensureStoreHolder proves the store's socket holder serves, installing it
// when none does: the store's definition takes its sockets from it.
func (r *Restarter) ensureStoreHolder(ctx context.Context, fields dlog.Context) error {
	return r.ensureHolderOf(ctx, "the store", r.StoreHolder, fields)
}

// ensureHolderOf ensures HOLDER, the socket holder that holds the socket
// SERVICE accepts on, before SERVICE starts or restarts. An empty holder is a
// socket no declared holder holds, which the service binds itself.
func (r *Restarter) ensureHolderOf(ctx context.Context, service, holder string, fields dlog.Context) error {
	if holder == "" {
		r.Log.With(fields).Debug(opServices, "no declared holder holds {service}'s socket; it binds its own", dlog.Context{"service": service})
		return nil
	}
	if err := r.EnsureHolder(ctx, holder); err != nil {
		// The ensure recorded its own failure (holderensure).
		return fmt.Errorf("deploy: %s's socket holder %s: %w", service, holder, err)
	}
	return nil
}

// redefine writes label's definition from its requirements entry as it
// renders now (Define), and reports whether that changed the installed one.
// EVERY RESTART RUNS THE DEFINITION ITS REQUIREMENTS RENDER: a requirement
// changed since this machine's install (2026-11-18: the store's `--holder`)
// reaches the service at its next restart, never only at the next install.
// A held service whose definition is missing is a changed one.
func (r *Restarter) redefine(ctx context.Context, label string, fields dlog.Context) (bool, error) {
	definition := r.Services.Definition(label)
	fields = dlog.Merge(fields, dlog.Context{"label": label, "definition": definition})
	before, err := os.ReadFile(definition)
	if err != nil && !errors.Is(err, os.ErrNotExist) {
		r.Log.Error(opServices, "a service's installed definition could not be read before it was rewritten; nothing was restarted", dlog.WithCause(fields, err))
		return false, fmt.Errorf("deploy: read %s: %w", definition, err)
	}
	if err := r.Define(ctx, label); err != nil {
		r.failed(logsite.Msg("a service's definition could not be written from its requirements entry; nothing was restarted"), fields, err)
		return false, fmt.Errorf("deploy: write the definition of %s: %w", label, err)
	}
	after, err := os.ReadFile(definition)
	if err != nil {
		r.Log.Error(opServices, "a service's definition is unreadable after it was written; nothing was restarted", dlog.WithCause(fields, err))
		return false, fmt.Errorf("deploy: %s was written but %s is unreadable: %w", label, definition, err)
	}
	changed := !bytes.Equal(before, after)
	if changed {
		r.Log.Info(opServices, "a service's definition changed since it was loaded; it is reloaded on it", fields)
	}
	return changed, nil
}

// restartOn restarts service label: on its definition as it is now when that
// CHANGED, in place otherwise.
//
// A SERVICE THE MANAGER DOES NOT HOLD IS STARTED, never restarted in place
// (2026-11-18: a rollback's kickstart of a store booted out by the failed
// deploy found nothing to restart, exit 113).
//
// A CHANGED DEFINITION IS LOADED ONLY ONCE THE MANAGER HAS LET GO OF THE OLD
// ONE (2026-11-18: a bootstrap run straight after its bootout found launchd
// still holding the store, "Bootstrap failed: 5: Input/output error"): the
// service is stopped through stopService, which waits on the kernel's report
// of its process's exit and confirms the manager no longer holds it, and only
// then started.
func (r *Restarter) restartOn(ctx context.Context, label string, changed bool, fields dlog.Context) error {
	held, _, err := r.Services.Status(ctx, label)
	if err != nil {
		return fmt.Errorf("deploy: read %s: %w", label, err)
	}
	if !held {
		r.Log.Info(opServices, "the service manager does not hold the service; it is started from its definition", dlog.Merge(fields, dlog.Context{"label": label}))
		return r.Services.Start(ctx, label)
	}
	if !changed {
		return r.Services.Restart(ctx, label)
	}
	if err := r.stopService(ctx, label, label, "it was NOT started on its changed definition", fields); err != nil {
		return err
	}
	return r.Services.Start(ctx, label)
}

// RestartHolder restarts the socket holder H on the definition its installer
// wrote, and answers once it serves its control socket again (EnsureHolder).
// NOTHING IT HOLDS GOES OUT: the service manager owns every held socket, so
// a connect made while the holder restarts queues in the kernel as ever.
//
// A HOLDER THE SERVICE MANAGER DOES NOT HOLD IS INSTALLED, NEVER STARTED:
// only its installer (EnsureHolder) writes its definition, so a holder that
// was never installed has no definition to start. It goes straight to
// EnsureHolder, whose installer writes the definition and loads it. On
// 2026-11-30 a never-installed watcher holder was started from a definition
// no installer had written, and the deploy's bootstrap of the missing plist
// failed with exit 5.
func (r *Restarter) RestartHolder(ctx context.Context, h holderensure.Holder) error {
	return r.timed(restarttiming.Holder, func() error { return r.restartHolder(ctx, h) })
}

// restartHolder is RestartHolder's work.
func (r *Restarter) restartHolder(ctx context.Context, h holderensure.Holder) error {
	fields := dlog.Context{"holder": h.ID, "label": h.Label}
	held, _, err := r.Services.Status(ctx, h.Label)
	if err != nil {
		err = fmt.Errorf("deploy: read %s: %w", h.Label, err)
	} else if held {
		err = r.restartOn(ctx, h.Label, false, fields)
	}
	if err != nil {
		r.failed(logsite.Msg("the socket holder's restart failed"), fields, err)
		return fmt.Errorf("deploy: restart the socket holder %s: %w", h.Label, err)
	}
	if !held {
		r.Log.Info(opServices, "the service manager does not hold the socket holder; it is installed from its requirement", fields)
		if err := r.EnsureHolder(ctx, h.ID); err != nil {
			// The ensure recorded its own failure (holderensure).
			return fmt.Errorf("deploy: the socket holder %s could not be installed: %w", h.ID, err)
		}
		return nil
	}
	if err := r.EnsureHolder(ctx, h.ID); err != nil {
		// The ensure recorded its own failure (holderensure).
		return fmt.Errorf("deploy: the restarted socket holder %s: %w", h.ID, err)
	}
	r.Log.Info(opServices, "restarted the socket holder; it serves its control socket", fields)
	return nil
}

// RestartSidecar restarts the sidecar alone. The store never moved, so its
// socket is up throughout and a plain kickstart loses nothing.
func (r *Restarter) RestartSidecar(ctx context.Context) error {
	return r.timed(restarttiming.Sidecar, func() error { return r.restartSidecar(ctx) })
}

func (r *Restarter) restartSidecar(ctx context.Context) error {
	fields := dlog.Context{"sidecar": SidecarLabel}
	changed, err := r.redefine(ctx, SidecarLabel, fields)
	if err != nil {
		return err
	}
	if err := r.restartOn(ctx, SidecarLabel, changed, fields); err != nil {
		r.failed(logsite.Msg("the sidecar restart failed"), fields, err)
		return fmt.Errorf("deploy: restart %s: %w", SidecarLabel, err)
	}
	r.Log.Info(opServices, "restarted the sidecar", fields)
	return nil
}

// stopService stops service LABEL (called WHAT in its records) and waits for
// its process's exit, the kernel's report that it left; the service manager,
// which let go of the label in the stop, must then no longer hold it. A stop
// that cannot be confirmed is a failure whose record says CONSEQUENCE.
func (r *Restarter) stopService(ctx context.Context, label, what, consequence string, fields dlog.Context) error {
	fields = dlog.Merge(fields, dlog.Context{"label": label, "what": what})
	loaded, pid, err := r.Services.Status(ctx, label)
	if err != nil {
		r.failed(logsite.Msg("could not read {what}'s service-manager state; nothing was stopped"), fields, err)
		return fmt.Errorf("deploy: read %s: %w", label, err)
	}
	if !loaded {
		r.Log.With(fields).Info(opServices, "{what} is already stopped", dlog.Context{"what": what})
		return nil
	}
	fields = dlog.Merge(fields, dlog.Context{"pid": pid})
	r.Log.With(fields).Info(opServices, "stopping {what}", dlog.Context{"what": what})
	if err := r.Services.Stop(ctx, label); errors.Is(err, ErrServiceNotLoaded) {
		// THE SERVICE LEFT BETWEEN THE LOOK AND THE STOP: the domain no longer
		// holds it, which is the state the stop was asked to reach.
		r.Log.With(dlog.WithCause(fields, err)).Info(opServices, "{what} had already stopped when it was stopped", dlog.Context{"what": what})
	} else if err != nil {
		// A stop that errs may still have taken effect; the exit and the
		// service manager's view below are the authority on whether it did.
		r.Log.With(dlog.WithCause(fields, err)).Warn(opServices, "{what}'s stop answered an error; waiting on its process's exit", dlog.Context{"what": what})
	}
	if pid != 0 {
		if err := r.awaitExit(ctx, pid); err != nil {
			if ctx.Err() == nil {
				r.Log.With(fields).Error(opServices, "{what}'s process did not exit within the upper bound; {consequence}",
					dlog.Context{"what": what, "consequence": consequence, "max": r.Windows.Max.String(), "cause": err.Error()})
			} else {
				r.failed(logsite.Msg("{what}'s stop ended with its context"), fields, ctx.Err())
			}
			return fmt.Errorf("deploy: %s (pid %d) did not exit: %w", label, pid, err)
		}
	}
	loaded, _, err = r.Services.Status(ctx, label)
	if err != nil {
		r.failed(logsite.Msg("could not read {what}'s service-manager state once it stopped"), fields, err)
		return fmt.Errorf("deploy: read %s: %w", label, err)
	}
	if loaded {
		r.Log.With(fields).Error(opServices, "the service manager still holds {what} after its stop and its process's exit; {consequence}", dlog.Context{"what": what, "consequence": consequence})
		return fmt.Errorf("deploy: the service manager still holds %s after its stop", label)
	}
	r.Log.With(fields).Info(opServices, "{what} is stopped", dlog.Context{"what": what})
	return nil
}

// awaitExit waits for pid's exit, bounded by the upper bound.
func (r *Restarter) awaitExit(ctx context.Context, pid int) error {
	waitCtx, cancel := context.WithCancel(ctx)
	defer cancel()
	exited := make(chan error, 1)
	// inflight: joined: the function that starts it waits for it.
	go func() { exited <- r.processExit()(waitCtx, pid) }()
	select {
	case err := <-exited:
		return err
	case <-r.Clock.After(r.Windows.Max):
		cancel()
		<-exited
		return fmt.Errorf("no exit within %s", r.Windows.Max)
	}
}

// processExit is ProcessExit, defaulting to the kernel's exit event.
func (r *Restarter) processExit() func(ctx context.Context, pid int) error {
	if r.ProcessExit != nil {
		return r.ProcessExit
	}
	return kernelevent.WaitExit
}

// awaitStoreSocket waits ON THE SERVICE, NOT ON A STOPWATCH: it wakes on the
// kernel's reports -- the socket's directory changing, the store's log
// growing, the store's process exiting -- and a boot slower than any constant
// (a nuked database being replaced) is still working while its log grows. It
// ends on the socket, or on one of three loud terminals: the store died, it
// is wedged (its log has not grown for the stall budget), or it is past the
// upper bound. The two budgets are failure bounds; nothing here looks again
// on a timer.
func (r *Restarter) awaitStoreSocket(ctx context.Context, fields dlog.Context) error {
	fields = dlog.Merge(fields, dlog.Context{"socket": r.StoreSocket, "store_log": r.StoreLog})
	start := r.Clock.Now()
	served := func() error {
		r.Log.Info(opServices, "the store's socket is up", dlog.Merge(fields, dlog.Context{
			"after": r.Clock.Now().Sub(start).String(),
		}))
		return nil
	}
	// THE WATCH IS TAKEN BEFORE THE FIRST LOOK, so a socket bound or a byte
	// written in between is already reported: the socket's directory (the
	// socket bound), the log's directory (the log made) and the log itself.
	changed, stopWatching := kernelevent.Follow(ctx, filepath.Dir(r.StoreSocket), filepath.Dir(r.StoreLog), r.StoreLog)
	defer stopWatching()
	if socketExists(r.StoreSocket) {
		return served()
	}
	_, pid, err := r.Services.Status(ctx, StoreLabel)
	if err != nil {
		r.failed(logsite.Msg("could not read the store's service-manager state while it boots"), fields, err)
		return fmt.Errorf("deploy: read %s: %w", StoreLabel, err)
	}
	died := func() error {
		// LOOK AGAIN BEFORE CALLING IT A DEATH: the socket can appear in the
		// same instant the process is seen gone.
		if socketExists(r.StoreSocket) {
			return served()
		}
		r.Log.Error(opServices, "the store died before its socket appeared; the sidecar was NOT started again",
			dlog.Merge(fields, dlog.Context{"last_words": r.storeLogTail()}))
		return fmt.Errorf("deploy: %s died before %s appeared", StoreLabel, r.StoreSocket)
	}
	if pid == 0 {
		return died()
	}
	waitCtx, cancel := context.WithCancel(ctx)
	defer cancel()
	exited := make(chan error, 1)
	// inflight: joined: the function that starts it waits for it.
	go func() { exited <- r.processExit()(waitCtx, pid) }()
	lastSize := r.storeLogSize()
	stall, max := r.Clock.After(r.Windows.Stall), r.Clock.After(r.Windows.Max)
	for {
		if socketExists(r.StoreSocket) {
			return served()
		}
		select {
		case <-ctx.Done():
			r.failed(logsite.Msg("a service restart ended with its context"), fields, ctx.Err())
			return fmt.Errorf("deploy: service restart: %w", ctx.Err())
		case err := <-exited:
			if err != nil && ctx.Err() == nil {
				r.Log.Error(opServices, "could not wait on the store's exit while it boots", dlog.WithCause(fields, err))
				return fmt.Errorf("deploy: wait on %s (pid %d): %w", StoreLabel, pid, err)
			}
			return died()
		case err := <-changed:
			if err != nil {
				r.Log.Error(opServices, "the watch on the store's boot failed; the sidecar was NOT started again", dlog.WithCause(fields, err))
				return fmt.Errorf("deploy: watch %s: %w", StoreLabel, err)
			}
			if size := r.storeLogSize(); size != lastSize {
				lastSize = size
				stall = r.Clock.After(r.Windows.Stall)
			}
		case <-stall:
			r.Log.Error(opServices, "the store is wedged: no socket and nothing written for the stall budget; the sidecar was NOT started again",
				dlog.Merge(fields, dlog.Context{"pid": pid, "stall": r.Windows.Stall.String(), "last_words": r.storeLogTail()}))
			return fmt.Errorf("deploy: %s (pid %d) wrote nothing for %s and its socket never appeared", StoreLabel, pid, r.Windows.Stall)
		case <-max:
			r.Log.Error(opServices, "the store's socket did not appear within the upper bound; the sidecar was NOT started again",
				dlog.Merge(fields, dlog.Context{"pid": pid, "max": r.Windows.Max.String(), "last_words": r.storeLogTail()}))
			return fmt.Errorf("deploy: %s did not appear within %s", r.StoreSocket, r.Windows.Max)
		}
	}
}

// failed records a service step's failure at ERROR, unless its caller
// CANCELLED it. A daemon standing down cuts its own service step short on
// purpose; that is the caller's decision, not a failure of the step, so it is
// INFO (as scriptrunner records the cancelled script under it). A deadline
// that passed stays an ERROR: the step ran out of the time it was given.
func (r *Restarter) failed(message logsite.Message, fields dlog.Context, err error) {
	if errors.Is(err, context.Canceled) {
		r.Log.With(dlog.WithCause(fields, err)).Info(opServices, "a service step was cut short by its caller: {step}",
			dlog.Context{"step": stepText(message, fields)})
		return
	}
	r.Log.Log(dlog.LevelError, opServices, message, dlog.WithCause(fields, err))
}

// stepText is MESSAGE rendered from FIELDS, the step a cut record names. Its
// placeholders are the fields' as the failure record's would be, so a
// template naming a value the fields do not hold is the same defect of its
// call as it is there (dlog renders it the same way): it panics.
func stepText(message logsite.Message, fields dlog.Context) string {
	return logsite.MustRender(opServices, message.Template(), fields)
}

// storeLogSize is how much the store has written: a boot still emitting
// records is WORKING, not wedged. An absent log is zero.
func (r *Restarter) storeLogSize() int64 {
	info, err := os.Stat(r.StoreLog)
	if err != nil {
		return 0
	}
	return info.Size()
}

// storeLogTail is the store's last words, for the record a failed boot writes.
func (r *Restarter) storeLogTail() string {
	raw, err := os.ReadFile(r.StoreLog)
	if errors.Is(err, os.ErrNotExist) {
		return "(no " + r.StoreLog + ")"
	}
	if err != nil {
		return "(unreadable " + r.StoreLog + ": " + err.Error() + ")"
	}
	lines := strings.Split(strings.TrimRight(string(raw), "\n"), "\n")
	if len(lines) > 5 {
		lines = lines[len(lines)-5:]
	}
	return strings.Join(lines, "\n")
}

// socketExists reports whether a unix socket stands at path.
func socketExists(path string) bool {
	info, err := os.Stat(path)
	return err == nil && info.Mode()&os.ModeSocket != 0
}
