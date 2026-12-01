package gobuild

import (
	"bufio"
	"bytes"
	"errors"
	"fmt"
	"io"
	"os"
	"os/exec"
	"path/filepath"
	"reflect"
	"strings"
	"syscall"
	"testing"
	"time"

	"agentrepl/testrun/internal/testtimes"
)

func write(t *testing.T, path, body string) {
	t.Helper()
	if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(path, []byte(body), 0o644); err != nil {
		t.Fatal(err)
	}
}

func TestBinPathGivesEveryPackageItsOwnDirectory(t *testing.T) {
	tests := []struct {
		rel, want string
	}{
		{".", "/bin/_.test"},
		{"a", "/bin/a/_.test"},
		{"a/b", "/bin/a/b/_.test"},
		// Two packages whose binaries `go test -c -o DIR` would both name
		// agent-repld.test.
		{"cmd/agent-repld", "/bin/cmd/agent-repld/_.test"},
	}
	for _, tt := range tests {
		t.Run(tt.rel, func(t *testing.T) {
			// Act
			got := BinPath("/bin", tt.rel)

			// Assert
			if got != tt.want {
				t.Fatalf("BinPath(/bin, %s) = %s, want %s", tt.rel, got, tt.want)
			}
		})
	}
}

func TestGoTestArgs(t *testing.T) {
	tests := []struct {
		name string
		o    Options
		want []string
	}{
		{
			name: "a plain build",
			o:    Options{Module: "/m", BinDir: "/b", Self: "/testrun", Packages: []string{".", "a"}},
			want: []string{"test", "-json", "-vet=off", "-count=1", "-exec", "/testrun stash-test -module /m -bindir /b", "-ldflags=-w", "-run", "^$", ".", "./a"},
		},
		{
			name: "debug info keeps DWARF",
			o:    Options{Module: "/m", BinDir: "/b", Self: "/testrun", DebugInfo: true, Packages: []string{"a"}},
			want: []string{"test", "-json", "-vet=off", "-count=1", "-exec", "/testrun stash-test -module /m -bindir /b", "-run", "^$", "./a"},
		},
		{
			name: "tags and coverage",
			o:    Options{Module: "/m", BinDir: "/b", Self: "/testrun", Tags: "integration", Cover: true, Packages: []string{"a"}},
			want: []string{"test", "-json", "-vet=off", "-count=1", "-exec", "/testrun stash-test -module /m -bindir /b", "-tags", "integration", "-cover", "-coverpkg=./...", "-ldflags=-w", "-run", "^$", "./a"},
		},
		{
			name: "a path with a space is quoted for -exec",
			o:    Options{Module: "/my mod", BinDir: "/b", Self: "/testrun", Packages: []string{"a"}},
			want: []string{"test", "-json", "-vet=off", "-count=1", "-exec", "/testrun stash-test -module '/my mod' -bindir /b", "-ldflags=-w", "-run", "^$", "./a"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := GoTestArgs(tt.o)

			// Assert
			if err != nil || !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("GoTestArgs = %q, %v; want %q", got, err, tt.want)
			}
		})
	}
}

func TestLinkFlags(t *testing.T) {
	tests := []struct {
		name      string
		debugInfo bool
		extra     []string
		want      []string
	}{
		{name: "a default link drops DWARF", want: []string{"-ldflags=-w"}},
		{name: "extra flags follow -w in one argument", extra: []string{"-X a.b=/c", "-X d.e=/f"}, want: []string{"-ldflags=-w -X a.b=/c -X d.e=/f"}},
		{name: "debug info with extra flags passes only them", debugInfo: true, extra: []string{"-X a.b=/c"}, want: []string{"-ldflags=-X a.b=/c"}},
		{name: "debug info with no extra flags passes no -ldflags", debugInfo: true, want: nil},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := LinkFlags(tt.debugInfo, tt.extra...)

			// Assert
			if !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("LinkFlags(%v, %q) = %q, want %q", tt.debugInfo, tt.extra, got, tt.want)
			}
		})
	}
}

func TestGoTestArgsRefuses(t *testing.T) {
	tests := []struct {
		name string
		o    Options
		want string
	}{
		{"no packages", Options{Module: "/m", BinDir: "/b", Self: "/t"}, "a build of no packages"},
		{"a path -exec cannot spell", Options{Module: `/a'b"c`, BinDir: "/b", Self: "/t", Packages: []string{"a"}}, "both quote characters"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			_, err := GoTestArgs(tt.o)

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.want) {
				t.Fatalf("GoTestArgs = %v, want %q", err, tt.want)
			}
		})
	}
}

const failedStream = `{"ImportPath":"x/b [x/b.test]","Action":"build-output","Output":"# x/b [x/b.test]\n"}
{"ImportPath":"x/b [x/b.test]","Action":"build-output","Output":"b/b_test.go:3:27: undefined: y\n"}
{"ImportPath":"x/b [x/b.test]","Action":"build-fail"}
{"ImportPath":"x/dep","Action":"build-output","Output":"dep/dep.go:1: bad\n"}
{"Action":"start","Package":"x/a"}
{"Action":"output","Package":"x/a","Output":"ok  \tx/a\t0.005s\n"}
{"Action":"pass","Package":"x/a"}
{"Action":"fail","Package":"x/b","FailedBuild":"x/b [x/b.test]"}
{"Action":"fail","Package":"x/c","FailedBuild":"x/dep"}
`

func TestFailedBuildsNamesEachPackagesCompilerOutput(t *testing.T) {
	// Act
	got, err := FailedBuilds([]byte(failedStream))

	// Assert
	want := map[string]string{
		"x/b": "# x/b [x/b.test]\nb/b_test.go:3:27: undefined: y\n",
		// A package that fails on a dependency gets the dependency's output.
		"x/c": "dep/dep.go:1: bad\n",
	}
	if err != nil || !reflect.DeepEqual(got, want) {
		t.Fatalf("FailedBuilds = %q, %v; want %q", got, err, want)
	}
}

func TestFailedBuildsRefuses(t *testing.T) {
	tests := []struct {
		name, stream, want string
	}{
		{"output that is not go test -json", "FAIL x/b [build failed]\n", "read go test -json output"},
		{"a failed build that printed nothing", `{"Action":"fail","Package":"x/b","FailedBuild":"x/b [x/b.test]"}` + "\n", "printed no compiler output"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			_, err := FailedBuilds([]byte(tt.stream))

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.want) {
				t.Fatalf("FailedBuilds = %v, want %q", err, tt.want)
			}
		})
	}
}

func TestModulePath(t *testing.T) {
	tests := []struct {
		name, gomod, want, wantErr string
	}{
		{"a plain directive", "module x/y\n\ngo 1.24\n", "x/y", ""},
		{"a quoted directive", "// c\nmodule \"x/y\"\n", "x/y", ""},
		{"a line that only starts with module", "modulex y\n", "", "no module directive"},
		{"no directive", "go 1.24\n", "", "no module directive"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			dir := t.TempDir()
			write(t, filepath.Join(dir, "go.mod"), tt.gomod)

			// Act
			got, err := ModulePath(dir)

			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("ModulePath = %q, %v; want %q", got, err, tt.wantErr)
				}
				return
			}
			if err != nil || got != tt.want {
				t.Fatalf("ModulePath = %q, %v; want %q", got, err, tt.want)
			}
		})
	}
}

func TestModulePathOfADirectoryWithoutAGoMod(t *testing.T) {
	// Act
	_, err := ModulePath(t.TempDir())

	// Assert
	if err == nil || !strings.Contains(err.Error(), "read the module's go.mod") {
		t.Fatalf("ModulePath = %v, want the missing go.mod named", err)
	}
}

// fakeBuild is a GoTest that links a stand-in binary for each of built and
// prints stream, as the go command and its -exec would.
func fakeBuild(t *testing.T, binDir string, built []string, stream string) (GoTest, *[]string) {
	var gotEnv []string
	return func(dir string, args, env []string) ([]byte, []byte, error) {
		gotEnv = env
		for _, rel := range built {
			write(t, BinPath(binDir, rel), "binary")
		}
		return []byte(stream), []byte("stderr text"), nil
	}, &gotEnv
}

func buildFixture(t *testing.T) Options {
	t.Helper()
	module := t.TempDir()
	write(t, filepath.Join(module, "go.mod"), "module x\n")
	return Options{Module: module, BinDir: filepath.Join(t.TempDir(), "bin"), Self: "/testrun", Packages: []string{"a", "b", "c"}}
}

func TestBuildRecordsEachFailedPackageAndPasses(t *testing.T) {
	// Arrange
	o := buildFixture(t)
	goTest, env := fakeBuild(t, o.BinDir, []string{"a"}, failedStream)

	// Act
	res, err := Build(o, goTest)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	if !reflect.DeepEqual(res.Built, []string{"a"}) || len(res.Failed) != 2 {
		t.Fatalf("Build = %+v, want a built and b, c failed", res)
	}
	data, err := os.ReadFile(FailurePath(BinPath(o.BinDir, "b")))
	if err != nil || !strings.Contains(string(data), "undefined: y") {
		t.Fatalf("b's failure record = %q, %v", data, err)
	}
	if want := []string{"GOTMPDIR=" + GoTmpDir(o.BinDir)}; !reflect.DeepEqual(*env, want) {
		t.Fatalf("go test ran with env %v, want %v", *env, want)
	}
	if info, err := os.Stat(GoTmpDir(o.BinDir)); err != nil || !info.IsDir() {
		t.Fatalf("the go command's scratch directory was not made: %v", err)
	}
}

func TestBuildFails(t *testing.T) {
	tests := []struct {
		name   string
		built  []string
		stream string
		runErr error
		want   string
	}{
		{"a package neither built nor failed", []string{"a"}, `{"Action":"pass","Package":"x/a"}` + "\n", nil, "neither built nor failed to build b, c"},
		{"go test could not run", nil, "", errors.New("exec: no go"), "run go test"},
		{"output that is not go test -json", nil, "garbage\n", nil, "read go test -json output"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			o := buildFixture(t)
			goTest, _ := fakeBuild(t, o.BinDir, tt.built, tt.stream)
			if tt.runErr != nil {
				goTest = func(string, []string, []string) ([]byte, []byte, error) { return nil, []byte("boom"), tt.runErr }
			}

			// Act
			_, err := Build(o, goTest)

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.want) {
				t.Fatalf("Build = %v, want %q", err, tt.want)
			}
		})
	}
}

func TestStashLinksTheBinaryToItsPackagesPath(t *testing.T) {
	// Arrange
	module := t.TempDir()
	pkg := filepath.Join(module, "a", "b")
	binDir := filepath.Join(t.TempDir(), "bin")
	linked := filepath.Join(t.TempDir(), "b.test")
	write(t, filepath.Join(pkg, "b.go"), "package b\n")
	write(t, linked, "binary")

	// Act
	err := Stash(module, binDir, pkg, linked)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	a, errA := os.Stat(linked)
	b, errB := os.Stat(BinPath(binDir, "a/b"))
	if errA != nil || errB != nil || !os.SameFile(a, b) {
		t.Fatalf("the stash is not a hard link of the binary: %v %v", errA, errB)
	}
}

func TestStashFails(t *testing.T) {
	tests := []struct {
		name string
		cwd  func(module string) string
		pre  func(t *testing.T, binDir string)
		want string
	}{
		{"a directory outside the module", func(string) string { return os.TempDir() }, nil, "is not in the module"},
		{"a binary already stashed", func(m string) string { return m }, func(t *testing.T, binDir string) { write(t, BinPath(binDir, "."), "old") }, "link .'s test binary"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			module := t.TempDir()
			binDir := filepath.Join(t.TempDir(), "bin")
			linked := filepath.Join(t.TempDir(), "x.test")
			write(t, linked, "binary")
			if tt.pre != nil {
				tt.pre(t, binDir)
			}

			// Act
			err := Stash(module, binDir, tt.cwd(module), linked)

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.want) {
				t.Fatalf("Stash = %v, want %q", err, tt.want)
			}
		})
	}
}

func TestCheck(t *testing.T) {
	tests := []struct {
		name    string
		bin     bool
		failure string
		wantErr string
		wantOut string
	}{
		{"a built binary", true, "", "", ""},
		{"a package that did not compile", false, "a.go:1: bad\n", "did not compile", "a.go:1: bad\n"},
		{"a binary neither built nor failed", false, "", "neither built nor failed", ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			bin := filepath.Join(t.TempDir(), "_.test")
			if tt.bin {
				write(t, bin, "binary")
			}
			if tt.failure != "" {
				write(t, FailurePath(bin), tt.failure)
			}
			var out bytes.Buffer

			// Act
			err := Check(bin, &out)

			// Assert
			if tt.wantErr == "" && err != nil || tt.wantErr != "" && (err == nil || !strings.Contains(err.Error(), tt.wantErr)) {
				t.Fatalf("Check = %v, want %q", err, tt.wantErr)
			}
			if out.String() != tt.wantOut {
				t.Fatalf("Check printed %q, want %q", out.String(), tt.wantOut)
			}
		})
	}
}

// script writes an executable shell script standing in for a test binary.
func script(t *testing.T, body string) string {
	t.Helper()
	bin := filepath.Join(t.TempDir(), "_.test")
	if err := os.WriteFile(bin, []byte("#!/bin/sh\n"+body), 0o755); err != nil {
		t.Fatal(err)
	}
	return bin
}

// stampedAt is a clock answering T0 plus one second per read.
func stampedAt() (func() time.Time, time.Time) {
	t0 := time.Unix(1_800_000_000, 0)
	n := 0
	return func() time.Time { n++; return t0.Add(time.Duration(n) * time.Second) }, t0
}

func TestExecTestRunsTheBinaryAndStampsEachTestsStart(t *testing.T) {
	// Arrange
	bin := script(t, `echo "args: $*"
echo "=== RUN   TestA"
echo "=== PAUSE TestA"
echo "=== CONT  TestA"
echo "on stderr" >&2
echo "--- PASS: TestA (0.00s)"
exit 3
`)
	now, t0 := stampedAt()
	var out, errOut bytes.Buffer

	// Act
	code, err := ExecTest(bin, []string{"-test.v", "-test.run=^TestA$"}, &out, &errOut, now, nil)

	// Assert
	if err != nil || code != 3 {
		t.Fatalf("ExecTest = %d, %v; want the binary's exit 3", code, err)
	}
	want := "args: -test.v -test.run=^TestA$\n" +
		testtimes.StartLine(t0.Add(time.Second), "TestA") + "\n=== RUN   TestA\n=== PAUSE TestA\n" +
		testtimes.StartLine(t0.Add(2*time.Second), "TestA") + "\n=== CONT  TestA\n--- PASS: TestA (0.00s)\n"
	if out.String() != want {
		t.Fatalf("output =\n%s\nwant\n%s", out.String(), want)
	}
	if errOut.String() != "on stderr\n" {
		t.Fatalf("stderr = %q, want the binary's own", errOut.String())
	}
}

func TestExecTestForwardsATerminationSignalAndOutlivesTheBinary(t *testing.T) {
	tests := []struct {
		name string
		sent syscall.Signal
		want string
	}{
		{name: "SIGTERM reaches the binary as SIGQUIT", sent: syscall.SIGTERM, want: "got-QUIT"},
		{name: "SIGINT reaches the binary as SIGQUIT", sent: syscall.SIGINT, want: "got-QUIT"},
		{name: "SIGHUP reaches the binary as it is", sent: syscall.SIGHUP, want: "got-HUP"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a binary that traps each signal, says it is ready,
			// and exits 7 only once a trapped signal arrives, naming it. Its
			// sleep is started before it says ready, so the trap's $! names
			// it, and is SIGKILLed: it holds the output pipe, and a SIGTERM
			// left it running out its 60s (measured 2026-12-01, every case).
			bin := script(t, `trap 'echo got-QUIT; kill -KILL $!; exit 7' QUIT
trap 'echo got-HUP; kill -KILL $!; exit 7' HUP
trap 'echo got-TERM; kill -KILL $!; exit 7' TERM
trap 'echo got-INT; kill -KILL $!; exit 7' INT
sleep 60 &
echo ready
wait
`)
			now, _ := stampedAt()
			r, w := io.Pipe()
			signals := make(chan os.Signal, 1)
			type result struct {
				code int
				err  error
			}
			done := make(chan result, 1)

			// Act: the wrapper receives the signal once the binary is ready.
			go func() {
				code, err := ExecTest(bin, nil, w, &bytes.Buffer{}, now, signals)
				w.Close()
				done <- result{code, err}
			}()
			lines := bufio.NewScanner(r)
			if !lines.Scan() || lines.Text() != "ready" {
				t.Fatalf("first line %q, want ready", lines.Text())
			}
			signals <- tt.sent
			var rest []string
			for lines.Scan() {
				rest = append(rest, lines.Text())
			}
			got := <-done

			// Assert: the binary got the forwarded signal, and the wrapper
			// answered only with its exit.
			if got.err != nil || got.code != 7 {
				t.Fatalf("ExecTest = %d, %v; want the binary's own exit 7", got.code, got.err)
			}
			if !reflect.DeepEqual(rest, []string{tt.want}) {
				t.Fatalf("the binary printed %q after ready; want only %s", rest, tt.want)
			}
		})
	}
}

// hungEnv makes this test binary act as a Go test binary hung in its test
// (TestMain): blockedFixtureTest says ready, then blocks forever.
const hungEnv = "GOBUILD_TEST_ACT_AS_HUNG_TEST"

// blockedFixtureTest is the hung test: it blocks forever on a channel no one
// sends on. A second goroutine blocks opening the never-written FIFO NEVER,
// in the kernel, so the runtime never reads the process as deadlocked.
func blockedFixtureTest(never string) {
	go func() {
		f, err := os.Open(never)
		panic(fmt.Sprintf("the never-written FIFO opened: %v, %v", f, err))
	}()
	os.Stdout.WriteString("ready\n")
	<-make(chan struct{})
}

func TestExecTestForwardsTheRunnersKillAsSIGQUITSoAHungTestDumpsItsGoroutines(t *testing.T) {
	// Arrange: this test binary, hung in blockedFixtureTest, its standard
	// error a file as a unit's is.
	self, err := os.Executable()
	if err != nil {
		t.Fatal(err)
	}
	never := filepath.Join(t.TempDir(), "never")
	if err := syscall.Mkfifo(never, 0o600); err != nil {
		t.Fatal(err)
	}
	t.Setenv(hungEnv, never)
	stderr, err := os.Create(filepath.Join(t.TempDir(), "stderr"))
	if err != nil {
		t.Fatal(err)
	}
	defer stderr.Close()
	now, _ := stampedAt()
	r, w := io.Pipe()
	signals := make(chan os.Signal, 1)
	type result struct {
		code int
		err  error
	}
	done := make(chan result, 1)

	// Act: the runner's SIGTERM reaches the wrapper once the test is hung.
	go func() {
		code, err := ExecTest(self, nil, w, stderr, now, signals)
		w.Close()
		done <- result{code, err}
	}()
	lines := bufio.NewScanner(r)
	if !lines.Scan() || lines.Text() != "ready" {
		t.Fatalf("first line %q, want ready", lines.Text())
	}
	signals <- syscall.SIGTERM
	var output strings.Builder
	for lines.Scan() {
		output.WriteString(lines.Text() + "\n")
	}
	got := <-done
	dump, err := os.ReadFile(stderr.Name())
	if err != nil {
		t.Fatal(err)
	}
	output.Write(dump)

	// Assert: the binary died of SIGQUIT, which the Go runtime answers with
	// every goroutine's stack and exit status 2.
	if got.err != nil || got.code != 2 {
		t.Fatalf("ExecTest = %d, %v; want the Go runtime's exit 2 after SIGQUIT", got.code, got.err)
	}
	for _, want := range []string{"SIGQUIT", "goroutine ", "blockedFixtureTest"} {
		if !strings.Contains(output.String(), want) {
			t.Errorf("the hung binary's output lacks %q:\n%s", want, output.String())
		}
	}
}

func TestForwardAs(t *testing.T) {
	tests := []struct {
		name     string
		received []os.Signal
		want     []os.Signal
	}{
		{name: "SIGTERM becomes SIGQUIT", received: []os.Signal{syscall.SIGTERM}, want: []os.Signal{syscall.SIGQUIT}},
		{name: "SIGINT becomes SIGQUIT", received: []os.Signal{syscall.SIGINT}, want: []os.Signal{syscall.SIGQUIT}},
		{name: "SIGHUP is forwarded as it is", received: []os.Signal{syscall.SIGHUP}, want: []os.Signal{syscall.SIGHUP}},
		{name: "a second termination sends no second SIGQUIT", received: []os.Signal{syscall.SIGTERM, syscall.SIGINT}, want: []os.Signal{syscall.SIGQUIT}},
		{name: "the group's SIGQUIT is never forwarded", received: []os.Signal{syscall.SIGQUIT}, want: nil},
		{name: "no SIGQUIT follows the group's", received: []os.Signal{syscall.SIGQUIT, syscall.SIGTERM}, want: nil},
		{name: "SIGHUP still follows a SIGQUIT", received: []os.Signal{syscall.SIGQUIT, syscall.SIGHUP}, want: []os.Signal{syscall.SIGHUP}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			quitSent := false
			var got []os.Signal

			// Act
			for _, sig := range tt.received {
				if fwd, ok := forwardAs(sig, &quitSent); ok {
					got = append(got, fwd)
				}
			}

			// Assert
			if !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("forwarded %v for %v, want %v", got, tt.received, tt.want)
			}
		})
	}
}

func TestExecTestAnswersASignalledBinaryAs128PlusItsSignal(t *testing.T) {
	// Arrange
	bin := script(t, "kill -TERM $$\n")
	now, _ := stampedAt()

	// Act
	code, err := ExecTest(bin, nil, &bytes.Buffer{}, &bytes.Buffer{}, now, nil)

	// Assert
	if err != nil || code != 128+int(syscall.SIGTERM) {
		t.Fatalf("ExecTest = %d, %v; want %d", code, err, 128+int(syscall.SIGTERM))
	}
}

func TestExecTestSurfacesABinaryThatCannotStart(t *testing.T) {
	// Arrange: built, but not executable.
	bin := filepath.Join(t.TempDir(), "_.test")
	write(t, bin, "binary")
	now, _ := stampedAt()

	// Act
	_, err := ExecTest(bin, nil, &bytes.Buffer{}, &bytes.Buffer{}, now, nil)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "gobuild: start "+bin) {
		t.Fatalf("ExecTest = %v, want the failed start surfaced", err)
	}
}

func TestExecTestOfAPackageThatDidNotCompileNeverRuns(t *testing.T) {
	// Arrange: the binary would leave a mark if it ran.
	dir := t.TempDir()
	ran := filepath.Join(dir, "ran")
	bin := script(t, "touch "+ran+"\n")
	write(t, FailurePath(bin), "a.go:1: bad\n")
	now, _ := stampedAt()
	var out bytes.Buffer

	// Act
	_, err := ExecTest(bin, nil, &out, &bytes.Buffer{}, now, nil)

	// Assert
	if !errors.Is(err, ErrDidNotCompile) || out.String() != "a.go:1: bad\n" {
		t.Fatalf("ExecTest = %v printing %q, want the compiler output and ErrDidNotCompile", err, out.String())
	}
	if _, statErr := os.Stat(ran); !errors.Is(statErr, os.ErrNotExist) {
		t.Fatalf("the binary ran for a package that did not compile (stat: %v)", statErr)
	}
}

func TestStampStarts(t *testing.T) {
	cases := []struct {
		name string
		in   string
		want func(t0 time.Time) string
	}{
		{
			name: "a run and a continue are stamped, nothing else is",
			in:   "=== RUN   TestA/sub\n=== PAUSE TestA/sub\n=== NAME  TestA\n=== CONT  TestA/sub\nlog\n",
			want: func(t0 time.Time) string {
				return testtimes.StartLine(t0.Add(time.Second), "TestA/sub") + "\n=== RUN   TestA/sub\n=== PAUSE TestA/sub\n=== NAME  TestA\n" +
					testtimes.StartLine(t0.Add(2*time.Second), "TestA/sub") + "\n=== CONT  TestA/sub\nlog\n"
			},
		},
		{
			name: "an unterminated last line is copied as it is",
			in:   "ok tail",
			want: func(time.Time) string { return "ok tail" },
		},
		{
			name: "a line merely mentioning a run is not stamped",
			in:   "  === RUN   TestA\n",
			want: func(time.Time) string { return "  === RUN   TestA\n" },
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			now, t0 := stampedAt()
			var out bytes.Buffer

			// Act
			err := StampStarts(strings.NewReader(tc.in), &out, now)

			// Assert
			if err != nil || out.String() != tc.want(t0) {
				t.Fatalf("StampStarts = %v, wrote %q; want %q", err, out.String(), tc.want(t0))
			}
		})
	}
}

// failingWriter refuses every write.
type failingWriter struct{}

func (failingWriter) Write([]byte) (int, error) { return 0, errors.New("disk full") }

func TestStampStartsSurfacesAFailedWrite(t *testing.T) {
	// Arrange
	now, _ := stampedAt()

	// Act
	err := StampStarts(strings.NewReader("=== RUN   TestA\n"), failingWriter{}, now)

	// Assert
	if err == nil || !strings.Contains(err.Error(), "disk full") {
		t.Fatalf("StampStarts = %v, want the failed write surfaced", err)
	}
}

func TestParseBuildArgsRoundTripsArgs(t *testing.T) {
	tests := []struct {
		name string
		o    Options
	}{
		{"tags and coverage", Options{Module: "/m", BinDir: "/b", Tags: "integration", Cover: true, Packages: []string{".", "a"}}},
		{"debug info", Options{Module: "/m", BinDir: "/b", DebugInfo: true, Packages: []string{"a"}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := ParseBuildArgs(tt.o.Args())

			// Assert
			if err != nil || !reflect.DeepEqual(got, tt.o) {
				t.Fatalf("ParseBuildArgs(Args()) = %+v, %v; want %+v", got, err, tt.o)
			}
		})
	}
}

func TestParseBuildArgsRefuses(t *testing.T) {
	tests := []struct {
		name string
		argv []string
		want string
	}{
		{"a flag without its value", []string{"-module"}, "-module needs a value"},
		{"an unknown argument", []string{"-x"}, `unknown argument "-x"`},
		{"no module", []string{"-bindir", "/b", "--", "a"}, "needs -module and -bindir"},
		{"a relative directory", []string{"-module", "m", "-bindir", "/b", "--", "a"}, "must be absolute"},
		{"no packages", []string{"-module", "/m", "-bindir", "/b", "--"}, "names no package"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			_, err := ParseBuildArgs(tt.argv)

			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.want) {
				t.Fatalf("ParseBuildArgs(%q) = %v, want %q", tt.argv, err, tt.want)
			}
		})
	}
}

// stashEnv makes this test binary act as `testrun stash-test` (TestMain), so
// the real go command's -exec can run it.
const stashEnv = "GOBUILD_TEST_ACT_AS_STASH"

func TestMain(m *testing.M) {
	if never := os.Getenv(hungEnv); never != "" {
		blockedFixtureTest(never)
	}
	if os.Getenv(stashEnv) == "1" {
		// os.Args: stash-test -module DIR -bindir DIR BINARY ARGS...
		cwd, err := os.Getwd()
		if err == nil {
			err = Stash(os.Args[3], os.Args[5], cwd, os.Args[6])
		}
		if err != nil {
			os.Stderr.WriteString(err.Error() + "\n")
			os.Exit(1)
		}
		os.Exit(0)
	}
	os.Exit(m.Run())
}

// The real go command, so the -json events and the -exec contract Build
// reads are the toolchain's own: one module of a package that builds, one
// that does not, and two whose binaries `go test -c -o DIR` would collide on.
func TestBuildOverTheRealGoCommand(t *testing.T) {
	// Arrange
	self, err := os.Executable()
	if err != nil {
		t.Fatal(err)
	}
	module := t.TempDir()
	write(t, filepath.Join(module, "go.mod"), "module x\n\ngo 1.24\n")
	write(t, filepath.Join(module, "x.go"), "package x\n")
	write(t, filepath.Join(module, "x_test.go"), "package x\nimport \"testing\"\nfunc TestX(t *testing.T) {}\n")
	write(t, filepath.Join(module, "cmd", "x", "x.go"), "package main\nfunc main() {}\n")
	write(t, filepath.Join(module, "cmd", "x", "x_test.go"), "package main\nimport \"testing\"\nfunc TestCmd(t *testing.T) {}\n")
	write(t, filepath.Join(module, "bad", "bad.go"), "package bad\n")
	write(t, filepath.Join(module, "bad", "bad_test.go"), "package bad\nimport \"testing\"\nfunc TestBad(t *testing.T) { undefinedName }\n")
	o := Options{Module: module, BinDir: filepath.Join(t.TempDir(), "bin"), Self: self, Packages: []string{".", "bad", "cmd/x"}}
	goTest := func(dir string, args, env []string) ([]byte, []byte, error) {
		c := exec.Command("go", args...)
		c.Dir = dir
		c.Env = append(append(os.Environ(), stashEnv+"=1", "GOWORK=off"), env...)
		var stdout, stderr bytes.Buffer
		c.Stdout, c.Stderr = &stdout, &stderr
		err := c.Run()
		var exit *exec.ExitError
		if errors.As(err, &exit) {
			err = nil
		}
		return stdout.Bytes(), stderr.Bytes(), err
	}

	// Act
	res, err := Build(o, goTest)

	// Assert
	if err != nil {
		t.Fatal(err)
	}
	if !reflect.DeepEqual(res.Built, []string{".", "cmd/x"}) {
		t.Fatalf("built %v, want . and cmd/x", res.Built)
	}
	if !strings.Contains(res.Failed["bad"], "undefinedName") {
		t.Fatalf("bad's compiler output = %q, want the undefined name", res.Failed["bad"])
	}
	out, err := exec.Command(BinPath(o.BinDir, "cmd/x"), "-test.v").CombinedOutput()
	if err != nil || !strings.Contains(string(out), "--- PASS: TestCmd") {
		t.Fatalf("cmd/x's stashed binary ran %v: %s", err, out)
	}
}
