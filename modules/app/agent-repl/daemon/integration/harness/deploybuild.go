package harness

import (
	"crypto/sha256"
	"encoding/hex"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"testing"

	"agentrepl/logging/buildreport"

	"agent-repld/internal/persistentwifi"
	"agent-repld/internal/shellword"
	"agent-repld/internal/wsm"
)

// THE DEPLOY'S FAKE BUILD.
//
// The daemon's deploy runs AGENT_REPL_DEPLOY_BUILDER as `<exe> --out
// <staging>` in place of the real build. A harness never builds: the fake
// records the invocation and writes the staging layout build-frontend.sh's
// --out mode writes, with every component equal to what is already running
// (DeployCurrent, the default), so a deploy a landing runs decides every
// component up to date and changes nothing. A harness daemon runs no store or
// sidecar, so the harness states their build reports as the staged binaries,
// from the daemon's own pid (which is alive), and the deploy never reaches
// launchd. A world that runs the REAL services names their binaries
// (Opts.ServiceBinaries, DeploySources.Store/Sidecar): the staged cache-bin
// then carries hard links to them, and the processes' own reports are the ones
// the deploy reads. Every real binary the staging names (the daemon, the
// services) is LINKED, never copied: a deploy reads the staged files and
// copies them into place, never writes them, and copying a binary per staged
// deploy filled a coverage run's RAM disk (2026-11-25, `cp ... agent-repl-tests:
// No space left on device` at 3770 of 4096 MiB). A link across volumes fails
// the build loudly, naming the two paths. No world runs a real zettel, so zettel is a placeholder
// in every world, and its report is always the harness's to state.
//
// A test that needs a deploy to CHANGE something — a handover, a webview
// reload — or to FAIL stages it with Daemon.StageDeployBuild (or
// DeployBuilder.Stage) first.

// DeployBuild is what a staged deploy build changes.
type DeployBuild string

// The staged builds.
const (
	// DeployCurrent stages exactly what is running: every component is up to
	// date. It is every daemon's default.
	DeployCurrent DeployBuild = "current"
	// DeployFails fails the build, so the deploy installs and restarts
	// nothing, and says so loudly.
	DeployFails DeployBuild = "fails"
	// DeployStaleDaemon stages a daemon binary that is not the running one
	// and writes the running state layout, so the deploy hands the daemon
	// over. The staged binary is a stand-in that answers `-layout-version`,
	// the one question a deploy asks of it.
	DeployStaleDaemon DeployBuild = "stale-daemon"
	// DeployStaleDaemonNewLayout stages a daemon binary that writes the NEXT
	// state layout by a BREAKING step, so the deploy restarts the daemon
	// rather than handing it over (a joining successor carries an older
	// layout forward by additive steps alone).
	DeployStaleDaemonNewLayout DeployBuild = "stale-daemon-new-layout"
	// DeployStaleDaemonAdditiveLayout stages a daemon binary that writes the
	// NEXT state layout by ADDITIVE steps alone, so the deploy hands the
	// daemon over as it does for the same layout.
	DeployStaleDaemonAdditiveLayout DeployBuild = "stale-daemon-additive-layout"
	// DeployStaleWebapp stages a webapp whose entry bundle is not the one the
	// webviews report, so the deploy pushes them the reload.
	DeployStaleWebapp DeployBuild = "stale-webapp"
)

// FakeWebappEntry is the entry bundle hash the harness's served webapp dist
// names (and so the build every served page runs).
const FakeWebappEntry = "harness"

// stagedWebappEntry is the entry a DeployStaleWebapp build stages.
const stagedWebappEntry = "harnessfresh"

// fakeServiceBinary is the staged content of a cache-bin service binary.
func fakeServiceBinary(name string) string { return "harness " + name + "\n" }

// DeploySources are what a fake deploy build stages as the CURRENT build:
// the artifacts the stack under test really runs.
type DeploySources struct {
	// ShimMain is the shim bundle every spawn runs (--shim-main).
	ShimMain string
	// WebappDist is the dist the daemon serves (--webapp-dist).
	WebappDist string
	// Store and Sidecar, when set, are the shim-store and shim-claude-sidecar
	// binaries the world really runs. The staged cache-bin carries links to
	// them, so a deploy judges those processes — which report their own builds
	// into the lock dir — up to date, and nothing is restarted. Unset, the
	// staged cache-bin carries placeholder bytes whose reports the harness
	// states itself (Daemon.StageDeployBuild). Both or neither.
	Store, Sidecar string
	// Tests, when set, is the test service binary the world really runs
	// (TestServiceBinary): every harness daemon runs one, which reports its
	// own build into the lock dir, so the staged cache-bin carries a copy of
	// it and a deploy judges it up to date. Unset, the staged test service
	// is a placeholder whose report the harness states itself.
	Tests string
	// Wifi, when set, is the persistent-wifi service binary the world really
	// runs (wifiservice.go), staged the way Tests is. Unset, the staged
	// service is a placeholder whose report the harness states itself.
	Wifi string
	// Login, when set, is the Login service binary the world really runs
	// (loginservice.go), staged the way Wifi is.
	Login string
	// Chessboard, when set, is the chess board service binary the world
	// really runs (chessboardservice.go), staged the way Tests is. Unset, the
	// staged service is a placeholder whose report the harness states itself.
	Chessboard string
	// NewsDigest, when set, is the news digest service binary the world really
	// runs (newsdigestservice.go), staged the way Wifi is. Unset, the staged
	// service is a placeholder whose report the harness states itself.
	NewsDigest string
	// Resources, when set, is the Resource Manager binary the world really
	// runs (resourcesservice.go), staged the way Tests is. Unset, the staged
	// service is a placeholder whose report the harness states itself.
	Resources string
}

// realServices reports whether the staged services are real binaries.
func (s DeploySources) realServices() bool { return s.Store != "" }

// placeholderServices are the cache-bin services this build stages as
// placeholder bytes, whose reports the harness states itself
// (Daemon.StateServiceBuilds): zettel and the Watcher service always (no
// test daemon's world runs a Watcher), the store and the sidecar when the
// world runs no real ones, and the test service, the persistent-wifi service
// and the news digest service and the Resource Manager, each when it runs
// none.
func (s DeploySources) placeholderServices() []string {
	var out []string
	if !s.realServices() {
		out = append(out, buildreport.ServiceStore, buildreport.ServiceSidecar)
	}
	out = append(out, buildreport.ServiceZettel, buildreport.ServiceWatcher)
	if s.Tests == "" {
		out = append(out, buildreport.ServiceTests)
	}
	if s.Wifi == "" {
		out = append(out, buildreport.ServicePersistentWifi)
	}
	if s.Login == "" {
		out = append(out, buildreport.ServiceLogin)
	}
	if s.Chessboard == "" {
		out = append(out, buildreport.ServiceChessboard)
	}
	if s.NewsDigest == "" {
		out = append(out, buildreport.ServiceNewsDigest)
	}
	if s.Resources == "" {
		out = append(out, buildreport.ServiceResources)
	}
	return out
}

// DeployBuilder is the deploy's fake build: a Recorder, so a test can count
// and read the deploys' builds, that stages one DeployBuild.
type DeployBuilder struct {
	*Recorder
	sources DeploySources
}

// NewFakeDeployBuilder writes the fake build into dir, bound to the artifacts
// src names and to the harness's own daemon binary. Until Stage is called it
// fails, as a harness that never builds does; StartDaemon stages
// DeployCurrent at once. A world that starts its daemon some other way (the
// Emacs layer's launcher) points AGENT_REPL_DEPLOY_BUILDER at Path itself.
func NewFakeDeployBuilder(t testing.TB, dir string, src DeploySources) *DeployBuilder {
	t.Helper()
	if (src.Store == "") != (src.Sidecar == "") {
		t.Fatalf("harness: the deploy's real services are both or neither, got store %q and sidecar %q", src.Store, src.Sidecar)
	}
	r := NewRecorderExecutable(t, dir, "deploy-build")
	body, err := os.ReadFile(r.Path)
	if err != nil {
		t.Fatalf("harness: read %s: %v", r.Path, err)
	}
	service := func(name, real string) string {
		if real == "" {
			return `printf 'harness %s\n' ` + shellword.Quote(name) + ` > "$out/cache-bin/` + name + `"`
		}
		return `ln ` + shellword.Quote(real) + ` "$out/cache-bin/` + name + `"`
	}
	// The staging arm runs AFTER the invocation is recorded and BEFORE the
	// scripted exit, so a staged build still counts as one invocation.
	staging := `if [ -f "$control.staged" ]; then
  set -e
  out="$2"
  mode="$(cat "$control.staged")"
  mkdir -p "$out/agent-shim/claude/shim/dist" "$out/webapp/dist" "$out/daemon/bin" "$out/cache-bin"
  cp ` + shellword.Quote(src.ShimMain) + ` "$out/agent-shim/claude/shim/dist/main.js"
  cp -R ` + shellword.Quote(src.WebappDist) + `/. "$out/webapp/dist/"
  if [ "$mode" = "` + string(DeployStaleDaemon) + `" ]; then
    printf '#!/bin/sh\n# a harness daemon build\necho ` + strconv.Itoa(wsm.LayoutVersion) + `\n' > "$out/daemon/bin/agent-repld"
    chmod +x "$out/daemon/bin/agent-repld"
  elif [ "$mode" = "` + string(DeployStaleDaemonNewLayout) + `" ]; then
    printf '#!/bin/sh\n# a harness daemon build on the next layout, by a breaking step\ncase "$1" in -migration-kind-from=*) echo breaking ;; *) echo ` + strconv.Itoa(wsm.LayoutVersion+1) + ` ;; esac\n' > "$out/daemon/bin/agent-repld"
    chmod +x "$out/daemon/bin/agent-repld"
  elif [ "$mode" = "` + string(DeployStaleDaemonAdditiveLayout) + `" ]; then
    printf '#!/bin/sh\n# a harness daemon build on the next layout, by additive steps\ncase "$1" in -migration-kind-from=*) echo additive ;; *) echo ` + strconv.Itoa(wsm.LayoutVersion+1) + ` ;; esac\n' > "$out/daemon/bin/agent-repld"
    chmod +x "$out/daemon/bin/agent-repld"
  else
    ln ` + shellword.Quote(daemonBinary) + ` "$out/daemon/bin/agent-repld"
  fi
  if [ "$mode" = "` + string(DeployStaleWebapp) + `" ]; then
    printf '<html><script src="/assets/index-` + stagedWebappEntry + `.js"></script></html>' > "$out/webapp/dist/index.html"
    printf '// fresh\n' > "$out/webapp/dist/assets/index-` + stagedWebappEntry + `.js"
  fi
  for f in built-sha source-tree; do
    printf 'harness\n' > "$out/agent-shim/claude/shim/dist/.$f"
    printf 'harness\n' > "$out/daemon/bin/.$f"
  done
  ` + service(buildreport.ServiceStore, src.Store) + `
  ` + service(buildreport.ServiceSidecar, src.Sidecar) + `
  ` + service(buildreport.ServiceZettel, "") + `
  ` + service(buildreport.ServiceTests, src.Tests) + `
  ` + service(buildreport.ServicePersistentWifi, src.Wifi) + `
  ` + service(buildreport.ServiceWatcher, "") + `
  ` + service(buildreport.ServiceLogin, src.Login) + `
  ` + service(buildreport.ServiceChessboard, src.Chessboard) + `
  ` + service(buildreport.ServiceNewsDigest, src.NewsDigest) + `
  ` + service(buildreport.ServiceResources, src.Resources) + `
  printf 'harness shim-lock\n' > "$out/cache-bin/shim-lock"
  printf 'harness vendor-holder\n' > "$out/cache-bin/vendor-holder"
  printf 'harness sockethold\n' > "$out/cache-bin/sockethold"
  mkdir -p "$out/wifi-helper/` + persistentwifi.WifiAppName + `/Contents/Resources"
  printf 'harness\n' > "$out/wifi-helper/` + persistentwifi.WifiAppName + `/Contents/Resources/source-sha256"
  if [ "$(uname)" = Darwin ]; then
    mkdir -p "$out/cache-bin/Zettel.app/Contents/MacOS"
    printf ` + shellword.Quote(strings.TrimSuffix(fakeLauncherExecutable, "\n")+"\n") + ` > "$out/cache-bin/Zettel.app/Contents/MacOS/Zettel"
    for f in built-sha source-tree; do printf 'harness\n' > "$out/cache-bin/.Zettel.app.$f"; done
  fi
  for n in shim-store shim-claude-sidecar zettel agent-repl-tests agent-repl-wifi agent-repl-watcher agent-repl-login agent-repl-chessboard agent-repl-newsdigest agent-repl-resources shim-lock vendor-holder sockethold; do
    for f in built-sha source-tree; do printf 'harness\n' > "$out/cache-bin/.$n.$f"; done
  done
  exit 0
fi
`
	script := strings.Replace(string(body), `if [ -f "$control.stdout" ]`, staging+`if [ -f "$control.stdout" ]`, 1)
	writeExecutable(t, r.Path, script)
	r.SetStdout(FakeDeployBuildRefusal + "\n")
	r.SetExitCode(1)
	return &DeployBuilder{Recorder: r, sources: src}
}

// Stage makes the next deploys' build the named one. It states no service
// build report; Daemon.StageDeployBuild does, for a daemon whose world runs
// no real services.
func (b *DeployBuilder) Stage(build DeployBuild) {
	b.t.Helper()
	if build == DeployFails {
		if err := os.Remove(b.Control + ".staged"); err != nil && !os.IsNotExist(err) {
			b.t.Fatalf("harness: unstage the deploy build: %v", err)
		}
		b.SetExitCode(1)
		return
	}
	if err := os.WriteFile(b.Control+".staged", []byte(build), 0o644); err != nil {
		b.t.Fatalf("harness: stage the deploy build: %v", err)
	}
	b.SetExitCode(0)
}

// StageDeployBuild makes the next deploys' build the named one, and states
// the staged placeholder services' builds from the daemon's own pid; real
// services state their own.
func (d *Daemon) StageDeployBuild(build DeployBuild) {
	d.t.Helper()
	d.Deploy.Stage(build)
	if build == DeployFails {
		return
	}
	d.StateServiceBuilds(d.PID())
}

// StateServiceBuilds states the placeholder services' builds as run by PID
// (DeployBuilder.StatePlaceholderBuilds). A report names a live process, so a
// world whose deploys reach a handover successor restates them under the
// successor's pid once the incumbent that StageDeployBuild named has exited.
func (d *Daemon) StateServiceBuilds(pid int) {
	d.t.Helper()
	d.Deploy.StatePlaceholderBuilds(d.t, d.LockDir, pid)
}

// StatePlaceholderBuilds states, into lockDir, the builds of the services
// this build stages as placeholders (DeploySources.placeholderServices) as
// run by PID, a live process. A world whose daemon some other launcher starts
// (the Emacs layer's) calls it beside Stage, as StageDeployBuild does.
func (b *DeployBuilder) StatePlaceholderBuilds(t testing.TB, lockDir string, pid int) {
	t.Helper()
	for _, service := range b.sources.placeholderServices() {
		sum := sha256.Sum256([]byte(fakeServiceBinary(service)))
		if err := buildreport.Write(lockDir, service, buildreport.Report{PID: pid, Build: hex.EncodeToString(sum[:])}); err != nil {
			t.Fatalf("harness: state the %s build report: %v", service, err)
		}
	}
}

// pinnedConfigEl is the elisp loader the pinned checkout carries: the deploy
// hashes the checkout's elisp by it. It names one module with no file, which
// contributes nothing, exactly as a module absent from a checkout does.
const pinnedConfigEl = "(agent-repl--load-module \"core\")\n"

// PinnedElispBuild is the pinned checkouts' elisp build, which every Emacs
// stream the harness opens reports: an Emacs running the checkout's elisp is
// one a deploy leaves alone. runPinned states it once, before any test; every
// daemon's checkout carries the same loader, so the same build.
var PinnedElispBuild string

// writePinnedConfig lays the loader into a pinned checkout.
func writePinnedConfig(dir string) error {
	return os.WriteFile(filepath.Join(dir, "config.el"), []byte(pinnedConfigEl), 0o644)
}
