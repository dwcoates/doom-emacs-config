package main

import (
	"context"
	"errors"
	"maps"
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"

	frontendv1 "zettel/proto/frontend/v1"
	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/buildid"
	"zettel/daemon/internal/deploy"
	"zettel/daemon/internal/deployprogress"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/health"
	"zettel/daemon/internal/hotreload"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/restarttiming"
	"zettel/daemon/internal/restarttiming/restarttimingtest"
	"zettel/daemon/internal/rollout"
	"zettel/daemon/internal/wsm"
	"zettel/logging/zettelhome"
)

func envOf(values map[string]string) func(string) string {
	return func(key string) string { return values[key] }
}

func TestTheDeployPathsHonorTheOperatorOverrides(t *testing.T) {
	tests := []struct {
		name         string
		env          map[string]string
		wantPlistDir string
		wantReport   string
	}{
		{name: "the plist directory override", env: map[string]string{envLaunchAgentsDir: "/agents", "ZETTEL_LOCK_DIR": "/run", "ZETTEL_HOME": "/z"},
			wantPlistDir: "/agents", wantReport: "/run"},
		{name: "the default plist directory", env: map[string]string{"ZETTEL_LOCK_DIR": "/run", "ZETTEL_HOME": "/z"},
			wantPlistDir: "Library/LaunchAgents", wantReport: "/run"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got, err := resolveDeployPaths(envOf(tc.env))

			// Assert
			if err != nil {
				t.Fatalf("resolveDeployPaths: %v", err)
			}
			if !strings.HasSuffix(got.plistDir, tc.wantPlistDir) {
				t.Fatalf("plist dir = %q, want it to end %q", got.plistDir, tc.wantPlistDir)
			}
			if got.reportDir != tc.wantReport {
				t.Fatalf("report dir = %q, want %q", got.reportDir, tc.wantReport)
			}
			if got.cacheBin != "/z/bin" {
				t.Fatalf("cache bin = %q, want the services' install directory", got.cacheBin)
			}
		})
	}
}

func TestTheUnitDirectoryHonorsTheOperatorOverrides(t *testing.T) {
	tests := []struct {
		name string
		env  map[string]string
		want string
	}{
		{name: "the unit directory override", env: map[string]string{envSystemdUserDir: "/units", "ZETTEL_LOCK_DIR": "/run", "ZETTEL_HOME": "/z"}, want: "/units"},
		{name: "XDG_CONFIG_HOME's systemd user directory", env: map[string]string{"XDG_CONFIG_HOME": "/xdg", "ZETTEL_LOCK_DIR": "/run", "ZETTEL_HOME": "/z"}, want: "/xdg/systemd/user"},
		{name: "the default systemd user directory", env: map[string]string{"ZETTEL_LOCK_DIR": "/run", "ZETTEL_HOME": "/z"}, want: filepath.Join(".config", "systemd", "user")},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got, err := resolveDeployPaths(envOf(tc.env))

			// Assert
			if err != nil || !strings.HasSuffix(got.unitDir, tc.want) {
				t.Fatalf("unit dir = %q, %v; want it to end %q", got.unitDir, err, tc.want)
			}
		})
	}
}

func TestTheServiceManagerIsThePlatformsOwn(t *testing.T) {
	where := deployPaths{plistDir: "/agents", unitDir: "/units", labelSuffix: ".ab"}
	tests := []struct {
		name           string
		goos           string
		env            map[string]string
		wantDefinition string
		wantErr        string
	}{
		{name: "launchd on darwin", goos: "darwin", wantDefinition: "/agents/x.ab.plist"},
		{name: "systemd's user manager on linux", goos: "linux", wantDefinition: "/units/x.ab.service"},
		{name: "no service manager anywhere else", goos: "plan9", wantErr: "plan9 has no service manager Zettel knows"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			p := deployerParams{Getenv: envOf(tc.env)}

			// Act
			sm, err := serviceManagerFor(tc.goos, where, p)

			// Assert
			if tc.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tc.wantErr) {
					t.Fatalf("serviceManagerFor(%s) = %v, want %q", tc.goos, err, tc.wantErr)
				}
				return
			}
			if err != nil || sm.Definition("x") != tc.wantDefinition {
				t.Fatalf("serviceManagerFor(%s) = %+v, %v; want a definition at %s", tc.goos, sm, err, tc.wantDefinition)
			}
		})
	}
}

func TestTheServiceManagersToolHonorsTheOperatorOverride(t *testing.T) {
	tests := []struct {
		name string
		goos string
		env  map[string]string
		want string
	}{
		{name: "launchctl's override", goos: "darwin", env: map[string]string{envLaunchctl: "/fake/launchctl"}, want: "/fake/launchctl"},
		{name: "launchctl off PATH", goos: "darwin", want: "launchctl"},
		{name: "systemctl's override", goos: "linux", env: map[string]string{envSystemctl: "/fake/systemctl"}, want: "/fake/systemctl"},
		{name: "systemctl off PATH", goos: "linux", want: "systemctl"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			sm, err := serviceManagerFor(tc.goos, deployPaths{}, deployerParams{Getenv: envOf(tc.env)})

			// Assert
			var got string
			labels, _ := sm.(deploy.InstallLabels)
			switch m := labels.Manager.(type) {
			case *deploy.Launchctl:
				got = m.Binary
			case *deploy.SystemdUser:
				got = m.Binary
			}
			if err != nil || got != tc.want {
				t.Fatalf("tool = %q, %v; want %q", got, err, tc.want)
			}
		})
	}
}

func deployerParamsFor(t *testing.T, selfExe string) deployerParams {
	t.Helper()
	// The checkout's requirements declare the holders the deploy brings up
	// (holderensure.Declared); this one declares none.
	checkout := t.TempDir()
	if err := os.WriteFile(filepath.Join(checkout, "requirements.json"), []byte(`{"requirements": []}`), 0o600); err != nil {
		t.Fatal(err)
	}
	return deployerParams{
		Surfaces:   dlog.NewTestSurfaces(),
		Checkout:   checkout,
		StateDir:   t.TempDir(),
		SelfExe:    selfExe,
		Bundle:     buildid.NewShimBundle(filepath.Join(t.TempDir(), "main.js"), "fake-build"),
		Rollout:    nil,
		Clients:    &deployClientsForwarder{},
		Runner:     nil,
		Store:      "/sock/store.sock",
		Workspace:  func() []ids.WorkspaceID { return nil },
		Getenv:     envOf(map[string]string{"ZETTEL_LOCK_DIR": t.TempDir()}),
		Restarts:   &restarttimingtest.Recorder{},
		Windows:    restarttiming.NoWindows{},
		Reconnects: restarttiming.NewReconnects(&restarttimingtest.Recorder{}, restarttiming.NoWindows{}, time.Now),
		HotReload:  testHotReload(t),
	}
}

// testHotReload is a hot reload tracker over no merge queue lead: it draws no
// card, and a deploy wired to it runs as any other.
func testHotReload(t *testing.T) *hotreload.Tracker {
	t.Helper()
	tracker, err := hotreload.New(hotreload.Deps{
		Feed:          hotReloadFeed{},
		Lead:          func(context.Context) (ids.WorkspaceID, bool, error) { return "", false, nil },
		WorkspaceName: func(_ context.Context, ws ids.WorkspaceID) (string, error) { return string(ws), nil },
		Now:           time.Now,
		Log:           dlog.NewTestLogger(),
	})
	if err != nil {
		t.Fatalf("hotreload.New: %v", err)
	}
	return tracker
}

// hotReloadFeed is a feed no card is ever drawn in.
type hotReloadFeed struct{}

func (hotReloadFeed) UpsertDurable(ids.WorkspaceID, feedid.Feed, *frontendv1.FeedRow) {
	panic("a tracker with no merge queue lead drew a card")
}

// checkoutUnread is a state store whose read of the checkout's workspace
// fails, and which a hot reload must not ask anything else: asking it fails
// the test.
type checkoutUnread struct {
	t   *testing.T
	err error
}

func (m checkoutUnread) WorkspaceByDir(context.Context, string) (wsm.Workspace, error) {
	return wsm.Workspace{}, m.err
}

func (m checkoutUnread) LeadOf(context.Context, wsm.SpaceKind, wsm.RepoID) (wsm.Lead, bool, error) {
	m.t.Error("the merge queue lead was read for a repository that was never resolved")
	return wsm.Lead{}, false, nil
}

func (m checkoutUnread) WorkspaceName(context.Context, wsm.WorkspaceID) (string, error) {
	m.t.Error("a workspace was named for a card that was never drawn")
	return "", nil
}

func TestAHotReloadWhoseRepositoryCannotBeResolvedDrawsNoCardAndSaysWhy(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	readErr := errors.New("database is locked")
	tracker, err := newHotReloadTracker(checkoutUnread{t: t, err: readErr}, hotReloadFeed{}, "/checkout", false, log)
	if err != nil {
		t.Fatalf("newHotReloadTracker: %v", err)
	}

	// Act
	tracker.Begin(context.Background(), time.UnixMilli(1_700_000_000_000))

	// Assert
	record, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelError,
		Message: "could not read the merge queue lead to draw the hot reload for; this deploy draws no card"})
	if !ok {
		t.Fatalf("records = %+v, want the unresolved repository at ERROR", log.Records())
	}
	cause, _ := record.Context["cause"].(string)
	if !strings.Contains(cause, "resolve the repository of /checkout") || !strings.Contains(cause, readErr.Error()) {
		t.Fatalf("cause = %q, want it to name the checkout and the read's failure", cause)
	}
}

func TestAHotReloadOfACheckoutNoWorkspaceIsRegisteredAtDrawsNoCard(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	tracker, err := newHotReloadTracker(checkoutUnread{t: t, err: wsm.ErrNotFound}, hotReloadFeed{}, "/checkout", false, log)
	if err != nil {
		t.Fatalf("newHotReloadTracker: %v", err)
	}

	// Act
	tracker.Begin(context.Background(), time.UnixMilli(1_700_000_000_000))

	// Assert
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelError}); ok {
		t.Fatalf("records = %+v, want no ERROR for a checkout with no lead", log.Records())
	}
}

func TestADeployerIsNotBuiltWithoutItsHotReloadTracker(t *testing.T) {
	// Arrange
	exe := filepath.Join(t.TempDir(), "zettel")
	if err := os.WriteFile(exe, []byte("binary"), 0o755); err != nil {
		t.Fatalf("write: %v", err)
	}
	p := deployerParamsFor(t, exe)
	p.HotReload = nil

	// Act
	_, _, err := buildDeployer(context.Background(), p)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "hot reload tracker") {
		t.Fatalf("buildDeployer = %v, want the missing hot reload tracker refused", err)
	}
}

func TestADeployerIsNotBuiltWithoutItsCheckoutsRequirements(t *testing.T) {
	// Arrange: the checkout declares no requirements at all.
	exe := filepath.Join(t.TempDir(), "zettel")
	if err := os.WriteFile(exe, []byte("binary"), 0o755); err != nil {
		t.Fatalf("write: %v", err)
	}
	p := deployerParamsFor(t, exe)
	p.Checkout = t.TempDir()

	// Act
	_, _, err := buildDeployer(context.Background(), p)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "the socket holders the deploy brings up") {
		t.Fatalf("buildDeployer = %v, want the refusal naming the holders", err)
	}
}

func TestTheDeployersStoreHolderIsTheOneHoldingTheStoresSocket(t *testing.T) {
	tests := []struct {
		name   string
		socket string
		want   string
	}{
		{name: "a declared holder holding the store's socket is the store's", socket: "/sock/store.sock", want: "store-holder"},
		{name: "a store at a socket no holder holds has none", socket: "/sock/other.sock", want: ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			exe := filepath.Join(t.TempDir(), "zettel")
			if err := os.WriteFile(exe, []byte("binary"), 0o755); err != nil {
				t.Fatalf("write: %v", err)
			}
			p := deployerParamsFor(t, exe)
			p.Rollout, p.Progress, p.Faults = idleRollout{}, noProgress{}, &deployFaults{}
			p.Reports = &reportsForwarder{}
			p.Store = tt.socket
			manifest := `{"requirements": [{"id": "store-holder", "kind": "socket_holder", "control": "/sock/c.sock", "sockets": [{"name": "store", "unix": "/sock/store.sock"}]}]}`
			if err := os.WriteFile(filepath.Join(p.Checkout, "requirements.json"), []byte(manifest), 0o600); err != nil {
				t.Fatal(err)
			}

			// Act
			_, restarter, err := buildDeployer(context.Background(), p)

			// Assert
			if err != nil || restarter.StoreHolder != tt.want {
				t.Fatalf("buildDeployer = %v, store holder %q; want %q", err, restarter.StoreHolder, tt.want)
			}
		})
	}
}

func TestTheDeployersHeldStandaloneHoldersAreEachTheOneHoldingItsSocket(t *testing.T) {
	tests := []struct {
		name            string
		wifiSocket      string
		resourcesSocket string
		want            map[deploy.Component]string
	}{
		{name: "each held service's declared holder is its own", wifiSocket: "/sock/wifi.sock", resourcesSocket: "/sock/resources.sock",
			want: map[deploy.Component]string{deploy.ComponentPersistentWifi: "wifi-holder", deploy.ComponentResources: "resources-holder"}},
		{name: "a Resource Manager at a socket no holder holds has none", wifiSocket: "/sock/wifi.sock", resourcesSocket: "/sock/other.sock",
			want: map[deploy.Component]string{deploy.ComponentPersistentWifi: "wifi-holder"}},
		{name: "a persistent-wifi service at a socket no holder holds has none", wifiSocket: "/sock/other.sock", resourcesSocket: "/sock/resources.sock",
			want: map[deploy.Component]string{deploy.ComponentResources: "resources-holder"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			exe := filepath.Join(t.TempDir(), "zettel")
			if err := os.WriteFile(exe, []byte("binary"), 0o755); err != nil {
				t.Fatalf("write: %v", err)
			}
			p := deployerParamsFor(t, exe)
			p.Rollout, p.Progress, p.Faults = idleRollout{}, noProgress{}, &deployFaults{}
			p.Reports = &reportsForwarder{}
			p.WifiSocket, p.ResourcesSocket = tt.wifiSocket, tt.resourcesSocket
			manifest := `{"requirements": [
  {"id": "wifi-holder", "kind": "socket_holder", "control": "/sock/wc.sock", "sockets": [{"name": "persistent-wifi", "unix": "/sock/wifi.sock"}]},
  {"id": "resources-holder", "kind": "socket_holder", "control": "/sock/rc.sock", "sockets": [{"name": "resources", "unix": "/sock/resources.sock"}]}]}`
			if err := os.WriteFile(filepath.Join(p.Checkout, "requirements.json"), []byte(manifest), 0o600); err != nil {
				t.Fatal(err)
			}

			// Act
			_, restarter, err := buildDeployer(context.Background(), p)

			// Assert
			if err != nil || !maps.Equal(restarter.Holders, tt.want) {
				t.Fatalf("buildDeployer = %v, holders %v; want %v", err, restarter.Holders, tt.want)
			}
		})
	}
}

func TestTheDeployersHolderProbeReadsTheCheckoutAtEachCall(t *testing.T) {
	// Arrange: the checkout declares a new holder after the deployer is built,
	// as a landing that adds a service and its holder does.
	exe := filepath.Join(t.TempDir(), "zettel")
	if err := os.WriteFile(exe, []byte("binary"), 0o755); err != nil {
		t.Fatalf("write: %v", err)
	}
	p := deployerParamsFor(t, exe)
	p.Rollout, p.Progress, p.Faults = idleRollout{}, noProgress{}, &deployFaults{}
	p.Reports = &reportsForwarder{}
	sockets := shortRoot(t)
	manifest := filepath.Join(p.Checkout, "requirements.json")
	declare := func(body string) {
		t.Helper()
		if err := os.WriteFile(manifest, []byte(body), 0o600); err != nil {
			t.Fatal(err)
		}
	}
	store := `{"id": "store-holder", "kind": "socket_holder", "control": "` + filepath.Join(sockets, "s.sock") + `", "sockets": [{"name": "store", "unix": "/sock/store.sock"}]}`
	declare(`{"requirements": [` + store + `]}`)
	_, restarter, err := buildDeployer(context.Background(), p)
	if err != nil {
		t.Fatalf("buildDeployer: %v", err)
	}
	declare(`{"requirements": [` + store + `,
  {"id": "resources-holder", "kind": "socket_holder", "control": "` + filepath.Join(sockets, "r.sock") + `", "sockets": [{"name": "resources", "unix": "/sock/resources.sock"}]}]}`)

	// Act
	serving, err := restarter.HolderServing(context.Background(), "resources-holder")

	// Assert: the new holder is declared, and nothing serves its socket yet.
	if err != nil || serving {
		t.Fatalf("HolderServing = (%v, %v), want the newly declared holder found and not serving", serving, err)
	}
}

func TestADeployerIsNotBuiltWithoutItsOwnBuild(t *testing.T) {
	// Arrange: the binary this daemon claims to run from does not exist.
	p := deployerParamsFor(t, filepath.Join(t.TempDir(), "gone"))

	// Act
	_, _, err := buildDeployer(context.Background(), p)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "hash this daemon's own binary") {
		t.Fatalf("buildDeployer = %v, want the refusal naming its own binary", err)
	}
}

func TestADeployerIsNotBuiltWithoutARollout(t *testing.T) {
	// Arrange
	exe := filepath.Join(t.TempDir(), "zettel")
	if err := os.WriteFile(exe, []byte("binary"), 0o755); err != nil {
		t.Fatalf("write: %v", err)
	}
	p := deployerParamsFor(t, exe)

	// Act
	_, _, err := buildDeployer(context.Background(), p)

	// Assert: the deploy's own constructor refuses the missing collaborator.
	if err == nil || !strings.Contains(err.Error(), "rollout controller is required") {
		t.Fatalf("buildDeployer = %v, want the deploy's refusal", err)
	}
}

// idleRollout is a rollout controller with nothing in flight.
type idleRollout struct{}

func (idleRollout) HandOver(context.Context, rollout.Ask) (rollout.HandoverAcceptance, error) {
	return rollout.HandoverAcceptance{}, nil
}

func (idleRollout) Restart(context.Context, rollout.Ask) (rollout.HandoverAcceptance, error) {
	return rollout.HandoverAcceptance{}, nil
}

func (idleRollout) CheckStaleness(context.Context, ids.WorkspaceID, bool) (rollout.StaleCheck, error) {
	return rollout.StaleCheck{}, nil
}

func (idleRollout) Joining() bool { return false }

func (idleRollout) RollingOut() ([]ids.WorkspaceID, bool) { return nil, false }

// TookOver is a latch that never closes: an idle rollout never joined.
func (idleRollout) TookOver() <-chan struct{} { return nil }

// noProgress drops the update line.
type noProgress struct{}

func (noProgress) SetDeployProgress(*deployprogress.Progress) {}

// deployFaults is a fault table holding one standing deploy fault.
type deployFaults struct {
	standing wsm.Fault
	closed   []ids.FaultID
}

func (f *deployFaults) OpenFault(context.Context, wsm.Fault) (ids.FaultID, error) { return "", nil }

func (f *deployFaults) OpenFaults(context.Context, wsm.FaultScope) ([]wsm.Fault, error) {
	return []wsm.Fault{f.standing}, nil
}

func (f *deployFaults) CloseFault(_ context.Context, id ids.FaultID, _ time.Time) error {
	f.closed = append(f.closed, id)
	return nil
}

func TestTheBootingDeployerClosesTheDeployFaultsAnEarlierDaemonLeft(t *testing.T) {
	tests := []struct {
		name       string
		joining    bool
		wantClosed int
	}{
		{name: "a daemon that owns its state closes them", joining: false, wantClosed: 1},
		{name: "a joining successor leaves them to its incumbent", joining: true, wantClosed: 0},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			exe := filepath.Join(t.TempDir(), "zettel")
			if err := os.WriteFile(exe, []byte("binary"), 0o755); err != nil {
				t.Fatalf("write: %v", err)
			}
			faults := &deployFaults{standing: wsm.Fault{ID: "earlier", Kind: health.KindDeployFailed,
				Evidence: health.DeployFailure{Step: health.DeployStepBuild}.Evidence()}}
			p := deployerParamsFor(t, exe)
			p.Rollout, p.Progress, p.Faults, p.Joining = idleRollout{}, noProgress{}, faults, tc.joining
			p.Reports = &reportsForwarder{}

			// Act
			if _, _, err := buildDeployer(context.Background(), p); err != nil {
				t.Fatalf("buildDeployer: %v", err)
			}

			// Assert
			if len(faults.closed) != tc.wantClosed {
				t.Fatalf("closed = %v, want %d closed", faults.closed, tc.wantClosed)
			}
		})
	}
}

// fakeClients records what a bound forwarder hands on.
type fakeClients struct {
	pushedElisp   []string
	pushedWebapp  []ids.WorkspaceID
	pushedWebhost []string
}

func (f *fakeClients) EmacsBuilds() []deploy.EmacsClient {
	return []deploy.EmacsClient{{ID: "s1", Build: "old"}}
}

func (f *fakeClients) PushReloadElisp(streams []string, _, _ string) int {
	f.pushedElisp = append(f.pushedElisp, streams...)
	return len(streams)
}

func (f *fakeClients) WebviewBuilds() map[ids.WorkspaceID][]string {
	return map[ids.WorkspaceID][]string{"w1": {"old"}}
}

func (f *fakeClients) PushReloadWebappBuild(ws ids.WorkspaceID, _ string) int {
	f.pushedWebapp = append(f.pushedWebapp, ws)
	return 1
}

func (f *fakeClients) WebhostPages() []*zettelv1.WebhostPage {
	return []*zettelv1.WebhostPage{{WebappBuild: "old"}}
}

func (f *fakeClients) PushReloadWebhost(build string) int {
	f.pushedWebhost = append(f.pushedWebhost, build)
	return 1
}

func TestAnUnboundClientsForwarderAnswersNoClient(t *testing.T) {
	// Arrange
	f := &deployClientsForwarder{}

	// Act
	emacs, webviews, reached := f.EmacsBuilds(), f.WebviewBuilds(), f.PushReloadElisp([]string{"s1"}, "/r", "b")
	webappReached := f.PushReloadWebappBuild("w1", "b")

	// Assert
	if len(emacs) != 0 || len(webviews) != 0 || reached != 0 || webappReached != 0 {
		t.Fatalf("unbound = (%v, %v, %d, %d), want no client and no push reached", emacs, webviews, reached, webappReached)
	}
}

func TestABoundClientsForwarderHandsEverythingOn(t *testing.T) {
	// Arrange
	target := &fakeClients{}
	f := &deployClientsForwarder{}
	f.bind(target)

	// Act
	emacs, webviews := f.EmacsBuilds(), f.WebviewBuilds()
	reached := f.PushReloadElisp([]string{"s1"}, "/r", "b")
	webappReached := f.PushReloadWebappBuild("w1", "b")

	// Assert
	if len(emacs) != 1 || len(webviews["w1"]) != 1 || reached != 1 || webappReached != 1 {
		t.Fatalf("bound = (%v, %v, %d, %d), want the server's answers", emacs, webviews, reached, webappReached)
	}
	if len(target.pushedElisp) != 1 || len(target.pushedWebapp) != 1 {
		t.Fatalf("pushes = (%v, %v), want both handed on", target.pushedElisp, target.pushedWebapp)
	}
}

func TestTheClientsForwarderHandsOnTheWebhostPages(t *testing.T) {
	tests := []struct {
		name      string
		bound     bool
		wantPages int
	}{
		{name: "an unbound forwarder answers no host", bound: false, wantPages: 0},
		{name: "a bound forwarder answers the server's hosts", bound: true, wantPages: 1},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := &deployClientsForwarder{}
			if tt.bound {
				f.bind(&fakeClients{})
			}

			// Act
			pages := f.WebhostPages()

			// Assert
			if len(pages) != tt.wantPages {
				t.Fatalf("WebhostPages = %v, want %d", pages, tt.wantPages)
			}
		})
	}
}

func TestTheWifiHelperIsInstalledOnlyWhereThePlatformHasOne(t *testing.T) {
	tests := []struct {
		goos string
		want string
	}{
		{goos: "darwin", want: "/z/ZettelWifi.app"},
		{goos: "linux", want: ""},
	}
	for _, tc := range tests {
		t.Run(tc.goos, func(t *testing.T) {
			// Act
			got := wifiAppOn(tc.goos, zettelhome.At("/z"))

			// Assert
			if got != tc.want {
				t.Fatalf("wifiAppOn(%q) = %q, want %q", tc.goos, got, tc.want)
			}
		})
	}
}
