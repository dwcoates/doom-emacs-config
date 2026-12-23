package main

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"runtime"
	"time"

	"zettel/logging/buildreport"
	"zettel/logging/sockethold"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/buildid"
	"zettel/daemon/internal/deploy"
	"zettel/daemon/internal/deployprogress"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/features"
	"zettel/daemon/internal/holderensure"
	"zettel/daemon/internal/hotreload"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/persistentwifi"
	"zettel/daemon/internal/restarttiming"
	"zettel/daemon/internal/rollout"
	"zettel/daemon/internal/testsclient"
	"zettel/daemon/internal/wsm"
	"zettel/logging/zettelhome"
)

// THE DAEMON'S OWN DEPLOY (internal/deploy), wired against the checkout this
// binary was deployed from, the services in the user's own service manager
// (launchd's GUI domain on macOS, systemd's user manager on Linux), and the
// connected clients the server holds.

// The deploy's operator contracts. Each exists so that a harness can keep a
// deploy away from the host: no test ever builds for real or reaches a live
// service manager.
const (
	// envDeployBuilder names ONE executable a deploy runs as
	// `<exe> --out <staging>` in place of the real build.
	envDeployBuilder = "ZETTEL_DEPLOY_BUILDER"
	// envRequirementsScript names the executable a deploy runs in place of
	// the checkout's bin/requirements.sh, to write a service's definition
	// and to install a socket holder.
	envRequirementsScript = "ZETTEL_REQUIREMENTS_SCRIPT"
	// envLaunchctl is the launchctl a service restart drives, the same
	// contract bin/store-reset.sh honors.
	envLaunchctl = "ZETTEL_LAUNCHCTL"
	// envLaunchAgentsDir is where the services' plists are installed, the same
	// contract bin/store-reset.sh honors.
	envLaunchAgentsDir = "ZETTEL_LAUNCH_AGENTS_DIR"
	// envSystemctl is the systemctl a service restart drives on Linux.
	envSystemctl = "ZETTEL_SYSTEMCTL"
	// envSystemdUserDir is where the services' units are installed on Linux.
	envSystemdUserDir = "ZETTEL_SYSTEMD_USER_DIR"
	// envApplicationsDir is where the launcher is installed, the same
	// contract bin/build-launcher.sh honors.
	envApplicationsDir = "ZETTEL_APPLICATIONS_DIR"
	// envLSRegister is the lsregister a launcher restart registers the app
	// with, the same contract bin/build-launcher.sh honors.
	envLSRegister = "ZETTEL_LSREGISTER"
)

// deployerParams are what buildDeployer needs from the composition root.
type deployerParams struct {
	Surfaces dlog.Surfaces
	// Launcher reports whether the platform has the launcher (macOS), which
	// the deploy builds, installs and restarts; elsewhere a banner program
	// posts and no launcher is deployed.
	Launcher bool
	// LauncherSocket is the socket the launcher accepts banners on, whose
	// declared holder the launcher's restart ensures.
	LauncherSocket string
	// Checkout is the Zettel module root the daemon was deployed from.
	Checkout string
	// WorkConfigRoot is the work account's config root this daemon routes
	// sessions to (its -multi-repo-config-dir), which the requirements
	// script renders the sidecar's roots from (deploy.ScriptRequirements).
	WorkConfigRoot string
	// ShimMain and WebappDist are where the daemon runs the shim bundle and
	// serves the webapp from.
	ShimMain, WebappDist string
	// StateDir is the state root; staging and build logs live under it.
	StateDir string
	// SelfExe is this daemon's binary, whose content hash is its build.
	SelfExe string
	Bundle  *buildid.ShimBundle
	Rollout deploy.Rollout
	// Reports are the landing reports a deploy covers and tells.
	Reports deploy.LandingReports
	Clients deploy.Clients
	Runner  deploy.Runner
	// WifiTools is the persistent Wi-Fi tool set (persistentwifi.ToolsFromEnv),
	// so the deploy stops the helper's asks with the tools the persistent-wifi
	// service uses: a harness's fakes under test, never the host's own pkill.
	WifiTools persistentwifi.Tools
	// WifiSocket is the persistent-wifi service's socket, whose socket holder
	// a restart of the service ensures.
	WifiSocket string
	// WatcherSocket is the Watcher service's socket, whose socket holder a
	// restart of the service ensures.
	WatcherSocket string
	// LoginSocket is the Login service's socket, whose socket holder a deploy
	// ensures.
	LoginSocket string
	// ChessboardSocket is the chess board service's socket, whose socket
	// holder a deploy ensures before it starts the service.
	ChessboardSocket string
	// NewsDigestSocket is the news digest service's socket, whose socket holder
	// the deploy ensures.
	NewsDigestSocket string
	// ResourcesSocket is the Resource Manager's socket, whose socket holder a
	// restart of the service ensures.
	ResourcesSocket string
	// Store is the store's socket, which a store restart awaits.
	Store string
	// TestsSocket is the test service's socket, which a restart of the
	// service awaits its answer on.
	TestsSocket string
	// TestRuns holds the merge gates' runs off the test service across its
	// restart (the merge orchestrator, late-bound).
	TestRuns deploy.TestRuns
	// Workspace answers every workspace with a live session.
	Workspace func() []ids.WorkspaceID
	// Progress is the footer's update line, where the deploy states each phase.
	Progress deployprogress.Sink
	// Faults is the OBSERVED state client a failed deploy stands on as a
	// fault, so the footer draws it.
	Faults deploy.Faults
	// Joining is a successor still joining: its state handle is read-only, so
	// it leaves the standing deploy faults alone.
	Joining bool
	Getenv  func(string) string
	// Features are the optional features that are on: the deploy keeps only
	// the services and socket holders they leave on.
	Features features.Set
	// Deployed is told each time a deploy gets all the way through.
	Deployed func()
	// Restarts records how long each deploy phase and service restart took.
	Restarts restarttiming.Recorder
	// Windows measures the services a restart brings back while it runs.
	Windows restarttiming.Windows
	// Reconnects times each reloaded webview's return.
	Reconnects *restarttiming.Reconnects
	// HotReload draws each deploy's hot reload in the merge queue lead's feed.
	HotReload *hotreload.Tracker
	// FoldSweep folds the sidebar's idle sections as each deploy starts
	// building.
	FoldSweep deploy.FoldSweeper
}

// hotReloadLeads is the slice of the state store the hot reload reads
// the merge queue lead and the workspaces' names from.
type hotReloadLeads interface {
	WorkspaceByDir(ctx context.Context, dir string) (wsm.Workspace, error)
	LeadOf(ctx context.Context, kind wsm.SpaceKind, repo wsm.RepoID) (wsm.Lead, bool, error)
	WorkspaceName(ctx context.Context, id wsm.WorkspaceID) (string, error)
}

// newHotReloadTracker builds the deploy's hot reload tracker: its card is
// drawn in FEED, for the merge queue lead of the repository whose main
// checkout is CHECKOUT, which its registered workspace there (the repository's
// own lead) names. LAUNCHER reports whether the platform deploys the launcher.
func newHotReloadTracker(db hotReloadLeads, feed hotreload.Publisher, checkout string, launcher bool, log dlog.Logger) (*hotreload.Tracker, error) {
	return hotreload.New(hotreload.Deps{
		Feed:     feed,
		Launcher: launcher,
		Lead: func(ctx context.Context) (ids.WorkspaceID, bool, error) {
			main, err := db.WorkspaceByDir(ctx, checkout)
			if errors.Is(err, wsm.ErrNotFound) {
				return "", false, nil
			}
			if err != nil {
				return "", false, fmt.Errorf("resolve the repository of %s: %w", checkout, err)
			}
			m, found, err := db.LeadOf(ctx, wsm.SpaceMergeQueue, main.Repo)
			return m.Workspace, found, err
		},
		WorkspaceName: db.WorkspaceName,
		Now:           time.Now,
		Log:           log,
	})
}

// deployPaths are the host locations a deploy works against.
type deployPaths struct {
	cacheBin, plistDir, unitDir, storeLog, reportDir string
	// wifiApp is where the deploy installs the Wi-Fi helper app; empty on a
	// platform with no helper (wifiAppOn).
	wifiApp string
	// applications is where the launcher is installed.
	applications string
	// labelSuffix is what this install adds to each service's label.
	labelSuffix string
}

// wifiAppOn is where a deploy on GOOS installs the Wi-Fi helper app under
// HOME: the failover's own (persistentwifi.WifiAppIn) on macOS, the one
// platform the helper is built for, and nowhere elsewhere.
func wifiAppOn(goos string, home zettelhome.Home) string {
	if goos != "darwin" {
		return ""
	}
	return persistentwifi.WifiAppIn(home)
}

// resolveDeployPaths answers the host locations, the operator overrides first.
func resolveDeployPaths(getenv func(string) string) (deployPaths, error) {
	home, err := os.UserHomeDir()
	if err != nil {
		return deployPaths{}, fmt.Errorf("zettel: resolve the home directory the services live under: %w", err)
	}
	zettel, err := zettelhome.ResolveWith(getenv)
	if err != nil {
		return deployPaths{}, fmt.Errorf("zettel: resolve the home the services run from: %w", err)
	}
	reportDir, err := buildreport.ResolveDir(getenv)
	if err != nil {
		return deployPaths{}, fmt.Errorf("zettel: resolve the services' build-report directory: %w", err)
	}
	return deployPaths{
		cacheBin:     zettel.Bin(),
		plistDir:     firstNonEmpty(getenv(envLaunchAgentsDir), filepath.Join(home, "Library", "LaunchAgents")),
		unitDir:      firstNonEmpty(getenv(envSystemdUserDir), filepath.Join(firstNonEmpty(getenv("XDG_CONFIG_HOME"), filepath.Join(home, ".config")), "systemd", "user")),
		storeLog:     filepath.Join(zettel.Log(), "shim-store.err.log"),
		reportDir:    reportDir,
		wifiApp:      wifiAppOn(runtime.GOOS, zettel),
		applications: firstNonEmpty(getenv(envApplicationsDir), filepath.Dir(zettel.App(filepath.Join(home, "Applications", deploy.LauncherBundle)))),
		labelSuffix:  zettel.LabelSuffix(),
	}, nil
}

// serviceManagerFor is the service manager the services live in on goos:
// launchd on macOS, systemd's user manager on Linux. Any other system has none
// Zettel knows, which the boot refuses loudly.
func serviceManagerFor(goos string, where deployPaths, p deployerParams) (deploy.ServiceManager, error) {
	switch goos {
	case "darwin":
		return deploy.InstallLabels{Suffix: where.labelSuffix, Manager: &deploy.Launchctl{
			Binary:   firstNonEmpty(p.Getenv(envLaunchctl), "launchctl"),
			UID:      os.Getuid(),
			PlistDir: where.plistDir,
			Dir:      p.Checkout,
			Runner:   p.Runner,
		}}, nil
	case "linux":
		return deploy.InstallLabels{Suffix: where.labelSuffix, Manager: &deploy.SystemdUser{
			Binary:  firstNonEmpty(p.Getenv(envSystemctl), "systemctl"),
			UnitDir: where.unitDir,
			Dir:     p.Checkout,
			Runner:  p.Runner,
		}}, nil
	default:
		return nil, fmt.Errorf("zettel: %s has no service manager Zettel knows (launchd on darwin, systemd on linux) to run the store, sidecar and learn under", goos)
	}
}

// buildDeployer builds the daemon's deploy. The daemon's own build is the
// content hash of the binary it was exec'd from, taken HERE, at boot: an
// install replaces the file under it, and the running process is still the
// old build.
// buildDeployer also answers its service restarter, which the boot's bring-up
// ensures the launchd services with.
func buildDeployer(ctx context.Context, p deployerParams) (*deploy.Deployer, *deploy.Restarter, error) {
	if p.HotReload == nil {
		return nil, nil, errors.New("zettel: the deploy needs the hot reload tracker; every deploy draws its hot reload")
	}
	log := p.Surfaces.Global()
	selfBuild, err := buildid.FileCached(p.SelfExe)
	if err != nil {
		return nil, nil, fmt.Errorf("zettel: hash this daemon's own binary %s: %w", p.SelfExe, err)
	}
	where, err := resolveDeployPaths(p.Getenv)
	if err != nil {
		return nil, nil, err
	}
	deployDir := filepath.Join(p.StateDir, "deploy")
	builder := &deploy.ScriptBuilder{
		ModuleRoot:    p.Checkout,
		LogDir:        filepath.Join(deployDir, "logs"),
		Override:      p.Getenv(envDeployBuilder),
		WifiInstalled: where.wifiApp,
		Runner:        p.Runner,
		Clock:         rollout.SystemClock{},
		Observer:      p.HotReload,
		Log:           log,
		Restarts:      p.Restarts,
		Launcher:      p.Launcher,
	}
	services, err := serviceManagerFor(runtime.GOOS, where, p)
	if err != nil {
		return nil, nil, err
	}
	requirements := deploy.ScriptRequirements{ModuleRoot: p.Checkout, WorkConfigRoot: p.WorkConfigRoot, Script: p.Getenv(envRequirementsScript), Runner: p.Runner}
	home, err := zettelhome.Resolve()
	if err != nil {
		return nil, nil, fmt.Errorf("zettel: the home the socket holders' paths stand under: %w", err)
	}
	// THE BOOT-TIME READ NAMES THE HOLDERS OF THE SERVICES THIS BINARY RUNS
	// (the store's, the launcher's, each standalone's). The deploy and the
	// ensurer read the checkout anew at each use (declaredNow), since a
	// landing may declare a holder this daemon never knew.
	holders, err := holderensure.Declared(p.Checkout, home, p.Features)
	if err != nil {
		return nil, nil, fmt.Errorf("zettel: the socket holders the deploy brings up: %w", err)
	}
	declaredNow := func() ([]holderensure.Holder, error) { return holderensure.Declared(p.Checkout, home, p.Features) }
	// The store takes its sockets from the holder that holds its socket, if
	// one is declared (holderensure.HolderOfSocket).
	storeHolder, _ := holderensure.HolderOfSocket(holders, p.Store)
	ensurer := &holderensure.Ensurer{Holders: declaredNow, Probe: sockethold.Probe, Install: requirements.EnsureHolder, Log: log}
	restarter := &deploy.Restarter{
		Features:        p.Features,
		Services:        services,
		StoreSocket:     p.Store,
		StoreLog:        where.storeLog,
		Windows:         deploy.DefaultServiceWindows,
		Clock:           rollout.SystemClock{},
		Log:             log,
		CacheBin:        where.cacheBin,
		ReportDir:       where.reportDir,
		Restarts:        p.Restarts,
		ResourceWindows: p.Windows,
		Define:          requirements.Define,
		EnsureService:   requirements.EnsureService,
		EnsureHolder:    ensurer.EnsureID,
		HolderServing:   ensurer.ServingID,
		StoreHolder:     storeHolder,
		TestRuns:        p.TestRuns,
		TestsSocket:     p.TestsSocket,
		TestsAnswer:     testsclient.New(p.TestsSocket).Answers,
	}
	// THE LAUNCHER IS DEPLOYED ON MACOS ALONE: elsewhere the platform's
	// banner program posts, and there is no app to build or install.
	live := deploy.Live{
		ModuleRoot: p.Checkout, CacheBin: where.cacheBin,
		Shim: p.ShimMain, Webapp: p.WebappDist, WifiApp: where.wifiApp,
	}
	restarter.Holders = standaloneHolders(holders, map[deploy.Component]string{
		deploy.ComponentPersistentWifi: p.WifiSocket,
		deploy.ComponentWatcher:        p.WatcherSocket,
		deploy.ComponentLogin:          p.LoginSocket,
		deploy.ComponentChessboard:     p.ChessboardSocket,
		deploy.ComponentNewsDigest:     p.NewsDigestSocket,
		deploy.ComponentResources:      p.ResourcesSocket,
	})
	if p.Launcher {
		live.Applications = where.applications
		restarter.LauncherApp = live.LauncherApp()
		restarter.LauncherHolder, _ = holderensure.HolderOfSocket(holders, p.LauncherSocket)
		restarter.RegisterApp = deploy.LSRegister{
			Binary: firstNonEmpty(p.Getenv(envLSRegister), deploy.DefaultLSRegister),
			Dir:    p.Checkout, Runner: p.Runner,
		}.Register
	}
	deployer, err := deploy.New(deploy.Deps{
		Features:    p.Features,
		Restarts:    p.Restarts,
		Reconnects:  p.Reconnects,
		Live:        live,
		StagingRoot: filepath.Join(deployDir, "staging"),
		Builder:     builder,
		Bundle:      p.Bundle,
		DaemonBuild: selfBuild,
		Rollout:     p.Rollout,
		Reports:     p.Reports,
		Workspaces: func(context.Context) ([]ids.WorkspaceID, error) {
			return p.Workspace(), nil
		},
		Clients:  p.Clients,
		Services: restarter,
		// EVERY HOLDER IS RESTARTED ONTO THE FRESH BUILD before the daemon
		// rolls out (deploy.Deployer.services), read from the checkout at
		// each deploy.
		Holders: declaredNow,
		StopWifiAsks: func(ctx context.Context) (bool, error) {
			tools := p.WifiTools
			tools.WifiApp = where.wifiApp
			return persistentwifi.StopAsks(ctx, p.Runner, tools)
		},
		Launcher:  p.Launcher,
		ReportDir: where.reportDir,
		Lifetime:  ctx,
		Progress:  p.Progress,
		Faults:    p.Faults,
		Deployed:  p.Deployed,
		HotReload: p.HotReload,
		FoldSweep: p.FoldSweep,
		Log:       p.Surfaces,
	})
	if err != nil {
		return nil, nil, fmt.Errorf("zettel: build the deploy: %w", err)
	}
	if p.Joining {
		log.Debug(graphOperation, "a joining successor leaves the standing deploy faults to the incumbent that opened them", nil)
	} else {
		deployer.CloseEarlierFailures(ctx)
	}
	log.Info(graphOperation, "the deploy is wired", dlog.Context{
		"daemon_build": selfBuild, "checkout": p.Checkout, "staging": filepath.Join(deployDir, "staging"),
		"builder_override": builder.Override != "", "report_dir": where.reportDir,
	})
	return deployer, restarter, nil
}

// rolloutForwarder carries the session watcher's build reports to the rollout
// controller, which is built after the fleet the watchers live in.
type rolloutForwarder struct {
	lateBound[rollout.Controller]
}

func (f *rolloutForwarder) controller() (rollout.Controller, bool) {
	return f.load()
}

// deployClientsForwarder carries the deploy's reads of the connected clients'
// builds, and its reload pushes, to the server, which is built after the
// deploy. With no server yet no client can be connected, so the reads answer
// none — the truth rather than a stand-in for it — and a push reaches nobody.
type deployClientsForwarder struct {
	lateBound[deploy.Clients]
}

var _ deploy.Clients = (*deployClientsForwarder)(nil)

func (f *deployClientsForwarder) bound() (deploy.Clients, bool) {
	return f.load()
}

func (f *deployClientsForwarder) EmacsBuilds() []deploy.EmacsClient {
	if target, ok := f.bound(); ok {
		return target.EmacsBuilds()
	}
	return nil
}

func (f *deployClientsForwarder) PushReloadElisp(streams []string, moduleRoot, build string) int {
	if target, ok := f.bound(); ok {
		return target.PushReloadElisp(streams, moduleRoot, build)
	}
	return 0
}

func (f *deployClientsForwarder) WebviewBuilds() map[ids.WorkspaceID][]string {
	if target, ok := f.bound(); ok {
		return target.WebviewBuilds()
	}
	return nil
}

func (f *deployClientsForwarder) PushReloadWebappBuild(ws ids.WorkspaceID, build string) int {
	if target, ok := f.bound(); ok {
		return target.PushReloadWebappBuild(ws, build)
	}
	return 0
}

func (f *deployClientsForwarder) WebhostPages() []*zettelv1.WebhostPage {
	if target, ok := f.bound(); ok {
		return target.WebhostPages()
	}
	return nil
}

func (f *deployClientsForwarder) PushReloadWebhost(build string) int {
	if target, ok := f.bound(); ok {
		return target.PushReloadWebhost(build)
	}
	return 0
}

// standaloneHolders answers the socket holder of each held standalone
// service, by component, from the declared HOLDERS and the socket each
// service serves on (SOCKETS): a service at a socket no declared holder holds
// (a harness's own) has no entry, and a restart ensures no holder for it.
func standaloneHolders(holders []holderensure.Holder, sockets map[deploy.Component]string) map[deploy.Component]string {
	out := map[deploy.Component]string{}
	for component, socket := range sockets {
		if id, ok := holderensure.HolderOfSocket(holders, socket); ok {
			out[component] = id
		}
	}
	return out
}
