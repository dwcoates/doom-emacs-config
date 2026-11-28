package harness

import (
	"crypto/sha256"
	"encoding/hex"
	"os"
	"os/exec"
	"path/filepath"
	"slices"
	"strings"
	"testing"

	"agentrepl/logging/buildreport"
)

// TestFakeDeployBuilderStagesTheServicesTheWorldRuns pins what the staged
// cache-bin carries for each service: a link to the real binary a world names
// (so the real process's own report reads up to date), else the placeholder
// whose report the harness states itself.
//
// Not parallel: the staging links the harness's daemon binary, a package
// global only Main sets, which this test points at a stand-in.
func TestFakeDeployBuilderStagesTheServicesTheWorldRuns(t *testing.T) {
	tests := []struct {
		name           string
		real           bool
		realTests      bool
		realWifi       bool
		realLogin      bool
		realChess      bool
		realNewsDigest bool
		realResources  bool
		service        string
		want           func(store, sidecar, tests string) string
	}{
		{name: "a real store is staged as a link to its binary", real: true, service: "shim-store",
			want: func(store, _, _ string) string { return readOrFail(t, store) }},
		{name: "a real sidecar is staged as a link to its binary", real: true, service: "shim-claude-sidecar",
			want: func(_, sidecar, _ string) string { return readOrFail(t, sidecar) }},
		{name: "no real store stages the placeholder", service: "shim-store",
			want: func(_, _, _ string) string { return fakeServiceBinary("shim-store") }},
		{name: "no real sidecar stages the placeholder", service: "shim-claude-sidecar",
			want: func(_, _, _ string) string { return fakeServiceBinary("shim-claude-sidecar") }},
		{name: "zettel stages the placeholder beside real services", real: true, service: "zettel",
			want: func(_, _, _ string) string { return fakeServiceBinary("zettel") }},
		{name: "a real test service is staged as a link to its binary", realTests: true, service: "agent-repl-tests",
			want: func(_, _, tests string) string { return readOrFail(t, tests) }},
		{name: "no real test service stages the placeholder", service: "agent-repl-tests",
			want: func(_, _, _ string) string { return fakeServiceBinary("agent-repl-tests") }},
		{name: "a real persistent-wifi service is staged as a link to its binary", realWifi: true, service: "agent-repl-wifi",
			want: func(_, _, _ string) string { return "the real persistent-wifi service\n" }},
		{name: "no real persistent-wifi service stages the placeholder", service: "agent-repl-wifi",
			want: func(_, _, _ string) string { return fakeServiceBinary("agent-repl-wifi") }},
		{name: "a real login service is staged as a link to its binary", realLogin: true, service: "agent-repl-login",
			want: func(_, _, _ string) string { return "the real login service\n" }},
		{name: "no real login service stages the placeholder", service: "agent-repl-login",
			want: func(_, _, _ string) string { return fakeServiceBinary("agent-repl-login") }},
		{name: "a real chess board service is staged as a link to its binary", realChess: true, service: "agent-repl-chessboard",
			want: func(_, _, _ string) string { return "the real chess board service\n" }},
		{name: "no real chess board service stages the placeholder", service: "agent-repl-chessboard",
			want: func(_, _, _ string) string { return fakeServiceBinary("agent-repl-chessboard") }},
		{name: "a real news digest service is staged as a link to its binary", realNewsDigest: true, service: "agent-repl-newsdigest",
			want: func(_, _, _ string) string { return "the real news digest service\n" }},
		{name: "no real news digest service stages the placeholder", service: "agent-repl-newsdigest",
			want: func(_, _, _ string) string { return fakeServiceBinary("agent-repl-newsdigest") }},
		{name: "a real Resource Manager is staged as a link to its binary", realResources: true, service: "agent-repl-resources",
			want: func(_, _, _ string) string { return "the real Resource Manager\n" }},
		{name: "no real Resource Manager stages the placeholder", service: "agent-repl-resources",
			want: func(_, _, _ string) string { return fakeServiceBinary("agent-repl-resources") }},
		{name: "zettel stages the placeholder beside placeholder services", service: "zettel",
			want: func(_, _, _ string) string { return fakeServiceBinary("zettel") }},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: stand-ins for every artifact the staging copies.
			dir := t.TempDir()
			previous := daemonBinary
			daemonBinary = writeStandIn(t, dir, "agent-repld", "a daemon\n")
			t.Cleanup(func() { daemonBinary = previous })
			dist := filepath.Join(dir, "dist")
			if err := os.MkdirAll(dist, 0o755); err != nil {
				t.Fatalf("mkdir %s: %v", dist, err)
			}
			src := DeploySources{
				ShimMain:   writeStandIn(t, dir, "main.js", "// shim\n"),
				WebappDist: dist,
			}
			store := writeStandIn(t, dir, "real-store", "the real store\n")
			sidecar := writeStandIn(t, dir, "real-sidecar", "the real sidecar\n")
			if tc.real {
				src.Store, src.Sidecar = store, sidecar
			}
			tests := writeStandIn(t, dir, "real-tests", "the real test service\n")
			if tc.realTests {
				src.Tests = tests
			}
			if tc.realChess {
				src.Chessboard = writeStandIn(t, dir, "real-chessboard", "the real chess board service\n")
			}
			if tc.realWifi {
				src.Wifi = writeStandIn(t, dir, "real-wifi", "the real persistent-wifi service\n")
			}
			if tc.realLogin {
				src.Login = writeStandIn(t, dir, "real-login", "the real login service\n")
			}
			if tc.realNewsDigest {
				src.NewsDigest = writeStandIn(t, dir, "real-newsdigest", "the real news digest service\n")
			}
			if tc.realResources {
				src.Resources = writeStandIn(t, dir, "real-resources", "the real Resource Manager\n")
			}
			b := NewFakeDeployBuilder(t, filepath.Join(dir, "bin"), src)
			b.Stage(DeployCurrent)
			out := filepath.Join(dir, "staging")

			// Act.
			if raw, err := exec.Command(b.Path, "--out", out).CombinedOutput(); err != nil {
				t.Fatalf("the fake build = %v:\n%s", err, raw)
			}

			// Assert.
			if got, want := readOrFail(t, filepath.Join(out, "cache-bin", tc.service)), tc.want(store, sidecar, tests); got != want {
				t.Fatalf("staged %s = %q, want %q", tc.service, got, want)
			}
		})
	}
}

// TestFakeDeployBuilderLinksEveryRealBinaryItStages pins that the staging
// hard-links the real binaries it names rather than copying them: a copy per
// staged deploy filled a coverage run's RAM disk (2026-11-25).
//
// Not parallel: it points the package's daemon binary at a stand-in.
func TestFakeDeployBuilderLinksEveryRealBinaryItStages(t *testing.T) {
	// Arrange
	dir := t.TempDir()
	previous := daemonBinary
	daemonBinary = writeStandIn(t, dir, "agent-repld", "a daemon\n")
	t.Cleanup(func() { daemonBinary = previous })
	dist := filepath.Join(dir, "dist")
	if err := os.MkdirAll(dist, 0o755); err != nil {
		t.Fatalf("mkdir %s: %v", dist, err)
	}
	src := DeploySources{
		ShimMain:   writeStandIn(t, dir, "main.js", "// shim\n"),
		WebappDist: dist,
		Store:      writeStandIn(t, dir, "real-store", "the real store\n"),
		Sidecar:    writeStandIn(t, dir, "real-sidecar", "the real sidecar\n"),
		Tests:      writeStandIn(t, dir, "real-tests", "the real test service\n"),
		Wifi:       writeStandIn(t, dir, "real-wifi", "the real persistent-wifi service\n"),
		Login:      writeStandIn(t, dir, "real-login", "the real login service\n"),
		Chessboard: writeStandIn(t, dir, "real-chessboard", "the real chess board service\n"),
		NewsDigest: writeStandIn(t, dir, "real-newsdigest", "the real news digest service\n"),
		Resources:  writeStandIn(t, dir, "real-resources", "the real Resource Manager\n"),
	}
	b := NewFakeDeployBuilder(t, filepath.Join(dir, "bin"), src)
	b.Stage(DeployCurrent)
	out := filepath.Join(dir, "staging")

	// Act
	if raw, err := exec.Command(b.Path, "--out", out).CombinedOutput(); err != nil {
		t.Fatalf("the fake build = %v:\n%s", err, raw)
	}

	// Assert
	for staged, real := range map[string]string{
		filepath.Join(out, "daemon", "bin", "agent-repld"):                 daemonBinary,
		filepath.Join(out, "cache-bin", buildreport.ServiceStore):          src.Store,
		filepath.Join(out, "cache-bin", buildreport.ServiceSidecar):        src.Sidecar,
		filepath.Join(out, "cache-bin", buildreport.ServiceTests):          src.Tests,
		filepath.Join(out, "cache-bin", buildreport.ServicePersistentWifi): src.Wifi,
		filepath.Join(out, "cache-bin", buildreport.ServiceLogin):          src.Login,
		filepath.Join(out, "cache-bin", buildreport.ServiceChessboard):     src.Chessboard,
		filepath.Join(out, "cache-bin", buildreport.ServiceNewsDigest):     src.NewsDigest,
		filepath.Join(out, "cache-bin", buildreport.ServiceResources):      src.Resources,
	} {
		a, err := os.Stat(staged)
		if err != nil {
			t.Fatalf("stat %s: %v", staged, err)
		}
		r, err := os.Stat(real)
		if err != nil {
			t.Fatalf("stat %s: %v", real, err)
		}
		if !os.SameFile(a, r) {
			t.Errorf("staged %s is not a link to %s", staged, real)
		}
	}
}

func writeStandIn(t *testing.T, dir, name, content string) string {
	t.Helper()
	path := filepath.Join(dir, name)
	if err := os.WriteFile(path, []byte(content), 0o755); err != nil {
		t.Fatalf("write %s: %v", path, err)
	}
	return path
}

func readOrFail(t *testing.T, path string) string {
	t.Helper()
	raw, err := os.ReadFile(path)
	if err != nil {
		t.Fatalf("read %s: %v", path, err)
	}
	return string(raw)
}

// TestStateServiceBuildsNamesThePidItIsGiven pins that each placeholder
// service's stated report names the pid it is handed and the placeholder's own
// build, so a world can restate them under a handover successor once the
// incumbent StageDeployBuild named has exited.
func TestStateServiceBuildsNamesThePidItIsGiven(t *testing.T) {
	for _, service := range []string{buildreport.ServiceStore, buildreport.ServiceSidecar, buildreport.ServiceZettel, buildreport.ServiceTests} {
		t.Run(service, func(t *testing.T) {
			// Arrange
			d := &Daemon{t: t, LockDir: t.TempDir(), Deploy: &DeployBuilder{}}
			sum := sha256.Sum256([]byte(fakeServiceBinary(service)))

			// Act
			d.StateServiceBuilds(4242)

			// Assert
			got, ok, err := buildreport.Read(d.LockDir, service)
			if err != nil || !ok {
				t.Fatalf("Read(%s) = %v, %v, %v, want the stated report", service, got, ok, err)
			}
			if got.PID != 4242 || got.Build != hex.EncodeToString(sum[:]) {
				t.Fatalf("report = %+v, want pid 4242 and the placeholder's build", got)
			}
		})
	}
}

// TestPlaceholderServicesAreTheOnesNoWorldRunsForReal pins which services the
// harness states the builds of: zettel in every world, the store and the
// sidecar only in a world that runs no real ones, and the test service only
// in a world that runs none.
func TestPlaceholderServicesAreTheOnesNoWorldRunsForReal(t *testing.T) {
	tests := []struct {
		name    string
		sources DeploySources
		want    []string
	}{
		{name: "no real services", sources: DeploySources{}, want: []string{buildreport.ServiceStore, buildreport.ServiceSidecar, buildreport.ServiceZettel, buildreport.ServiceWatcher, buildreport.ServiceTests, buildreport.ServicePersistentWifi, buildreport.ServiceLogin, buildreport.ServiceChessboard, buildreport.ServiceNewsDigest, buildreport.ServiceResources}},
		{name: "a real store and sidecar", sources: DeploySources{Store: "/bin/store", Sidecar: "/bin/sidecar"}, want: []string{buildreport.ServiceZettel, buildreport.ServiceWatcher, buildreport.ServiceTests, buildreport.ServicePersistentWifi, buildreport.ServiceLogin, buildreport.ServiceChessboard, buildreport.ServiceNewsDigest, buildreport.ServiceResources}},
		{name: "a real test service", sources: DeploySources{Tests: "/bin/tests"}, want: []string{buildreport.ServiceStore, buildreport.ServiceSidecar, buildreport.ServiceZettel, buildreport.ServiceWatcher, buildreport.ServicePersistentWifi, buildreport.ServiceLogin, buildreport.ServiceChessboard, buildreport.ServiceNewsDigest, buildreport.ServiceResources}},
		{name: "a real persistent-wifi service", sources: DeploySources{Wifi: "/bin/wifi"}, want: []string{buildreport.ServiceStore, buildreport.ServiceSidecar, buildreport.ServiceZettel, buildreport.ServiceWatcher, buildreport.ServiceTests, buildreport.ServiceLogin, buildreport.ServiceChessboard, buildreport.ServiceNewsDigest, buildreport.ServiceResources}},
		{name: "a real login service", sources: DeploySources{Login: "/bin/login"}, want: []string{buildreport.ServiceStore, buildreport.ServiceSidecar, buildreport.ServiceZettel, buildreport.ServiceWatcher, buildreport.ServiceTests, buildreport.ServicePersistentWifi, buildreport.ServiceChessboard, buildreport.ServiceNewsDigest, buildreport.ServiceResources}},
		{name: "a real chess board service", sources: DeploySources{Chessboard: "/bin/chessboard"}, want: []string{buildreport.ServiceStore, buildreport.ServiceSidecar, buildreport.ServiceZettel, buildreport.ServiceWatcher, buildreport.ServiceTests, buildreport.ServicePersistentWifi, buildreport.ServiceLogin, buildreport.ServiceNewsDigest, buildreport.ServiceResources}},
		{name: "a real news digest service", sources: DeploySources{NewsDigest: "/bin/newsdigest"}, want: []string{buildreport.ServiceStore, buildreport.ServiceSidecar, buildreport.ServiceZettel, buildreport.ServiceWatcher, buildreport.ServiceTests, buildreport.ServicePersistentWifi, buildreport.ServiceLogin, buildreport.ServiceChessboard, buildreport.ServiceResources}},
		{name: "a real Resource Manager", sources: DeploySources{Resources: "/bin/resources"}, want: []string{buildreport.ServiceStore, buildreport.ServiceSidecar, buildreport.ServiceZettel, buildreport.ServiceWatcher, buildreport.ServiceTests, buildreport.ServicePersistentWifi, buildreport.ServiceLogin, buildreport.ServiceChessboard, buildreport.ServiceNewsDigest}},
		{name: "every service real but zettel and the Watcher", sources: DeploySources{Store: "/bin/store", Sidecar: "/bin/sidecar", Tests: "/bin/tests", Wifi: "/bin/wifi", Login: "/bin/login", Chessboard: "/bin/chessboard", NewsDigest: "/bin/newsdigest", Resources: "/bin/resources"}, want: []string{buildreport.ServiceZettel, buildreport.ServiceWatcher}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := tt.sources.placeholderServices()

			// Assert
			if !slices.Equal(got, tt.want) {
				t.Fatalf("placeholderServices() = %v, want %v", got, tt.want)
			}
		})
	}
}

// TestUnservedZettelEnvNamesTheZettelSocketUnderDir pins the one statement
// every test-daemon launcher makes: the zettel socket, under the world's dir.
func TestUnservedZettelEnvNamesTheZettelSocketUnderDir(t *testing.T) {
	// Act
	got := UnservedZettelEnv("/tmp/w")

	// Assert
	if want := "AGENT_REPL_ZETTEL_SOCKET=/tmp/w/unused-zettel.sock"; got != want {
		t.Fatalf("UnservedZettelEnv = %q, want %q", got, want)
	}
}

// TestTheHarnessDaemonStatesTheUnservedZettel pins the harness's own launcher
// to UnservedZettelEnv, so no harness daemon can reach the owner's zettel. The
// Emacs e2e world's launcher is pinned by its own package
// (e2e/emacs_zettel_unit_test.go).
func TestTheHarnessDaemonStatesTheUnservedZettel(t *testing.T) {
	// Act
	source := readOrFail(t, "daemon.go")

	// Assert
	if !strings.Contains(source, "UnservedZettelEnv(") {
		t.Fatal("daemon.go states no UnservedZettelEnv")
	}
}

// TestWritePinnedConfigLaysOnlyTheLoader pins that laying a checkout's loader
// writes config.el and nothing global: runPinned states PinnedElispBuild once,
// and a per-daemon write from parallel tests would race on it.
func TestWritePinnedConfigLaysOnlyTheLoader(t *testing.T) {
	tests := []struct {
		name  string
		check func(t *testing.T, dir string)
	}{
		{
			name: "config.el carries the pinned loader",
			check: func(t *testing.T, dir string) {
				body, err := os.ReadFile(filepath.Join(dir, "config.el"))
				if err != nil || string(body) != pinnedConfigEl {
					t.Fatalf("config.el = %q, %v; want %q", body, err, pinnedConfigEl)
				}
			},
		},
		{
			name: "PinnedElispBuild is untouched",
			check: func(t *testing.T, _ string) {
				if PinnedElispBuild != "stated-once" {
					t.Fatalf("PinnedElispBuild = %q, want it untouched", PinnedElispBuild)
				}
			},
		},
	}

	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			previous := PinnedElispBuild
			PinnedElispBuild = "stated-once"
			t.Cleanup(func() { PinnedElispBuild = previous })
			dir := t.TempDir()

			// Act
			if err := writePinnedConfig(dir); err != nil {
				t.Fatalf("writePinnedConfig = %v", err)
			}

			// Assert
			tc.check(t, dir)
		})
	}
}
