package main

import (
	"bufio"
	"encoding/json"
	"fmt"
	"io"
	"net"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"sync"
	"syscall"
	"testing"
	"time"

	sharedlogging "agentrepl/logging"
	"agentrepl/logging/recordlog"
)

// childEnv names the mode the test binary runs in when the holder spawns it as
// its child.
const childEnv = "VENDOR_HOLDER_TEST_CHILD"

// guard bounds every wait on a holder this test runs: kernel-local exchanges
// on a unix socket and a pipe, finished in well under a millisecond healthy.
// It guards against a hang and is never a wait.
const guard = 5 * time.Second

// floodLines is how many numbered lines the flood child writes: about 600KB,
// far past what the pipe and the holder's one chunk can hold, so the child is
// still writing when it is detached.
const floodLines = 60000

func TestMain(m *testing.M) {
	switch os.Getenv(childEnv) {
	case "echo":
		// Answers each stdin line, then says eof and exits 7 at stdin's end.
		in := bufio.NewScanner(os.Stdin)
		for in.Scan() {
			fmt.Printf("got:%s\n", in.Text())
		}
		fmt.Println("eof")
		os.Exit(7)
	case "flood":
		// Waits for one stdin line, writes the numbered lines and `done`,
		// then exits at stdin's end.
		in := bufio.NewReader(os.Stdin)
		if _, err := in.ReadString('\n'); err != nil {
			os.Exit(3)
		}
		w := bufio.NewWriter(os.Stdout)
		for i := range floodLines {
			fmt.Fprintf(w, "line-%d\n", i)
		}
		fmt.Fprintln(w, "done")
		_ = w.Flush()
		_, _ = io.Copy(io.Discard, in)
		os.Exit(0)
	case "":
		os.Exit(m.Run())
	default:
		os.Exit(4)
	}
}

// sink is the holder's log: whole records, each also announced so a test can
// wait for the one it needs instead of sleeping.
type sink struct {
	mu    sync.Mutex
	lines []string
	added chan struct{}
}

func newSink() *sink { return &sink{added: make(chan struct{}, 1024)} }

func (s *sink) Write(p []byte) (int, error) {
	s.mu.Lock()
	s.lines = append(s.lines, strings.TrimRight(string(p), "\n"))
	s.mu.Unlock()
	s.added <- struct{}{}
	return len(p), nil
}

func (s *sink) has(level, operation, message string) bool {
	s.mu.Lock()
	defer s.mu.Unlock()
	for _, line := range s.lines {
		var rec map[string]any
		if json.Unmarshal([]byte(line), &rec) != nil {
			continue
		}
		if rec["level"] == level && rec["operation"] == operation && rec["template"] == message {
			return true
		}
	}
	return false
}

// await blocks until the record is written.
func (s *sink) await(t *testing.T, level, operation, message string) {
	t.Helper()
	deadline := time.After(guard)
	for !s.has(level, operation, message) {
		select {
		case <-s.added:
		case <-deadline:
			t.Fatalf("no %s record %q under %s; records: %v", level, message, operation, s.lines)
		}
	}
}

// running is one holder run, in this process.
type running struct {
	dir      string
	cfg      config
	signals  chan os.Signal
	log      *sink
	exitCode chan int
	childPID int
}

// shortDir is a directory whose socket paths fit the unix limit (104 bytes on
// macOS), which t.TempDir's paths overrun.
func shortDir(t *testing.T) string {
	t.Helper()
	dir, err := os.MkdirTemp("/tmp", "vh")
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { _ = os.RemoveAll(dir) })
	return dir
}

func configIn(t *testing.T, dir, mode string, bound time.Duration) config {
	t.Helper()
	exe, err := os.Executable()
	if err != nil {
		t.Fatal(err)
	}
	t.Setenv(childEnv, mode)
	return config{
		socket:      filepath.Join(dir, "h.sock"),
		exitFile:    filepath.Join(dir, "exit.json"),
		stderr:      filepath.Join(dir, "stderr"),
		detachBound: bound,
		argv:        []string{exe},
	}
}

// start runs a holder for a child in MODE and waits for its ready line.
func start(t *testing.T, mode string, bound time.Duration) *running {
	t.Helper()
	return startConfig(t, configIn(t, shortDir(t), mode, bound), func(*config) {})
}

// startConfig runs a holder on CFG, as EDIT changes it, and waits for its
// ready line.
func startConfig(t *testing.T, cfg config, edit func(*config)) *running {
	t.Helper()
	edit(&cfg)
	r := &running{dir: filepath.Dir(cfg.socket), cfg: cfg, signals: make(chan os.Signal, 8), log: newSink(), exitCode: make(chan int, 1)}
	readyR, readyW := io.Pipe()
	logger := recordlog.New(runtimeName, r.log, r.log, sharedlogging.FixedWindow(sharedlogging.LevelDebug), time.Now)
	go func() { r.exitCode <- run(r.cfg, r.signals, readyW, logger) }()
	line := make(chan string, 1)
	go func() {
		l, _ := bufio.NewReader(readyR).ReadString('\n')
		line <- l
	}()
	select {
	case l := <-line:
		pid, err := strconv.Atoi(strings.TrimSpace(strings.TrimPrefix(l, "ready ")))
		if !strings.HasPrefix(l, "ready ") || err != nil {
			t.Fatalf("ready line = %q", l)
		}
		r.childPID = pid
	case code := <-r.exitCode:
		t.Fatalf("the holder exited %d before its ready line; records: %v", code, r.log.lines)
	case <-time.After(guard):
		t.Fatal("no ready line")
	}
	return r
}

// awaitExit waits for the holder's run to answer.
func (r *running) awaitExit(t *testing.T) int {
	t.Helper()
	select {
	case code := <-r.exitCode:
		return code
	case <-time.After(guard):
		t.Fatalf("the holder never exited; records: %v", r.log.lines)
		return -1
	}
}

func (r *running) exit(t *testing.T) exitRecord {
	t.Helper()
	raw, err := os.ReadFile(r.cfg.exitFile)
	if err != nil {
		t.Fatalf("read the exit file: %v", err)
	}
	var rec exitRecord
	if err := json.Unmarshal(raw, &rec); err != nil {
		t.Fatalf("exit file %q: %v", raw, err)
	}
	return rec
}

// conn is one client of the holder.
type conn struct {
	c  *net.UnixConn
	in *bufio.Reader
}

func (r *running) dial(t *testing.T) *conn {
	t.Helper()
	c, err := net.DialUnix("unix", nil, &net.UnixAddr{Name: r.cfg.socket, Net: "unix"})
	if err != nil {
		t.Fatalf("dial: %v", err)
	}
	t.Cleanup(func() { _ = c.Close() })
	_ = c.SetDeadline(time.Now().Add(guard))
	return &conn{c: c, in: bufio.NewReader(c)}
}

func (c *conn) send(t *testing.T, line string) {
	t.Helper()
	if _, err := c.c.Write([]byte(line + "\n")); err != nil {
		t.Fatalf("send %q: %v", line, err)
	}
}

func (c *conn) line(t *testing.T) string {
	t.Helper()
	l, err := c.in.ReadString('\n')
	if err != nil {
		t.Fatalf("read a line: %v (got %q)", err, l)
	}
	return strings.TrimSuffix(l, "\n")
}

// rest reads to EOF.
func (c *conn) rest(t *testing.T) string {
	t.Helper()
	b, err := io.ReadAll(c.in)
	if err != nil {
		t.Fatalf("read to EOF: %v", err)
	}
	return string(b)
}

func intp(n int) *int { return &n }

func TestRunRefusesIncompleteArguments(t *testing.T) {
	full := config{socket: "/tmp/x.sock", exitFile: "/tmp/x.exit", stderr: "/tmp/x.err", detachBound: time.Second, argv: []string{"true"}}
	tests := []struct {
		name   string
		mutate func(*config)
	}{
		{name: "no socket", mutate: func(c *config) { c.socket = "" }},
		{name: "no exit file", mutate: func(c *config) { c.exitFile = "" }},
		{name: "no stderr file", mutate: func(c *config) { c.stderr = "" }},
		{name: "no detach bound", mutate: func(c *config) { c.detachBound = 0 }},
		{name: "no command", mutate: func(c *config) { c.argv = nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			cfg := full
			tt.mutate(&cfg)
			log := newSink()
			logger := recordlog.New(runtimeName, log, log, sharedlogging.FixedWindow(sharedlogging.LevelDebug), time.Now)

			// Act
			code := run(cfg, nil, io.Discard, logger)

			// Assert
			if code != 2 {
				t.Fatalf("exit code = %d, want 2", code)
			}
			if !log.has("error", "vendor-holder.run", "the holder was not given a socket, an exit file, a stderr file, a detach bound and a command") {
				t.Fatalf("no refusal record: %v", log.lines)
			}
		})
	}
}

func TestStartFailuresAreRecorded(t *testing.T) {
	tests := []struct {
		name    string
		prepare func(t *testing.T, cfg *config)
	}{
		{name: "the socket path is taken", prepare: func(t *testing.T, cfg *config) {
			if err := os.WriteFile(cfg.socket, nil, 0o600); err != nil {
				t.Fatal(err)
			}
		}},
		{name: "the command does not exist", prepare: func(t *testing.T, cfg *config) {
			cfg.argv = []string{filepath.Join(filepath.Dir(cfg.socket), "missing")}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			cfg := configIn(t, shortDir(t), "echo", time.Second)
			tt.prepare(t, &cfg)
			log := newSink()
			logger := recordlog.New(runtimeName, log, log, sharedlogging.FixedWindow(sharedlogging.LevelDebug), time.Now)

			// Act
			code := run(cfg, nil, io.Discard, logger)

			// Assert
			if code != 1 {
				t.Fatalf("exit code = %d, want 1", code)
			}
			if !log.has("error", "vendor-holder.run", "the holder could not start: {step}") {
				t.Fatalf("no start failure record: %v", log.lines)
			}
		})
	}
}

func TestReadyLineNamesARunningChild(t *testing.T) {
	// Arrange and Act
	r := start(t, "echo", guard)

	// Assert
	if err := syscall.Kill(r.childPID, 0); err != nil {
		t.Fatalf("the ready line's pid %d is not a running process: %v", r.childPID, err)
	}
	c := r.dial(t)
	r.signals <- syscall.SIGTERM
	_ = c.rest(t)
	r.awaitExit(t)
}

func TestAChildNoClientEverAttachesToEndsAtTheBound(t *testing.T) {
	// Arrange and Act
	r := start(t, "echo", 20*time.Millisecond)

	// Assert
	if code := r.awaitExit(t); code != 0 {
		t.Fatalf("holder exit = %d", code)
	}
	if !r.log.has("error", "vendor-holder.detach", "no client attached within the detach bound; ending the child's stdin") {
		t.Fatalf("no bound record: %v", r.log.lines)
	}
	if rec := r.exit(t); rec.Code == nil || *rec.Code != 7 {
		t.Fatalf("exit record = %+v, want the child's own exit at its stdin's end", rec)
	}
}

func TestAnAttachedClientExchangesBytesWithTheChild(t *testing.T) {
	// Arrange
	r := start(t, "echo", guard)
	c := r.dial(t)

	// Act
	c.send(t, "alpha")

	// Assert
	if got := c.line(t); got != "got:alpha" {
		t.Fatalf("answer = %q", got)
	}
	r.signals <- syscall.SIGTERM
	r.awaitExit(t)
}

func TestTheClientClosingItsEndEndsTheChildAndItsExitIsWritten(t *testing.T) {
	// Arrange
	r := start(t, "echo", guard)
	c := r.dial(t)
	c.send(t, "alpha")

	// Act
	if err := c.c.CloseWrite(); err != nil {
		t.Fatal(err)
	}

	// Assert
	if got := c.rest(t); got != "got:alpha\neof\n" {
		t.Fatalf("output after close = %q", got)
	}
	if code := r.awaitExit(t); code != 0 {
		t.Fatalf("holder exit = %d", code)
	}
	if rec := r.exit(t); rec.Code == nil || *rec.Code != 7 || rec.Signal != nil {
		t.Fatalf("exit record = %+v, want code 7", rec)
	}
}

func TestADetachedChildServesTheNextClient(t *testing.T) {
	// Arrange
	r := start(t, "echo", guard)
	first := r.dial(t)
	first.send(t, "alpha")
	if got := first.line(t); got != "got:alpha" {
		t.Fatalf("first answer = %q", got)
	}

	// Act
	r.signals <- syscall.SIGUSR1
	if rest := first.rest(t); rest != "" {
		t.Fatalf("bytes after the detach's cut = %q", rest)
	}
	first.send(t, "bravo") // still copied: the client's end is open until it closes
	_ = first.c.Close()
	r.log.await(t, "info", "vendor-holder.detach", "the client detached; the child waits for the next client")
	second := r.dial(t)
	second.send(t, "charlie")

	// Assert
	if got := second.line(t); got != "got:bravo" {
		t.Fatalf("the next client's first line = %q, want the detached client's last write answered", got)
	}
	if got := second.line(t); got != "got:charlie" {
		t.Fatalf("the next client's answer = %q", got)
	}
	r.signals <- syscall.SIGTERM
	r.awaitExit(t)
}

func TestOutputWrittenAcrossADetachReachesTheClientsWholeAndInOrder(t *testing.T) {
	// Arrange
	r := start(t, "flood", guard)
	first := r.dial(t)
	first.send(t, "go")
	if got := first.line(t); got != "line-0" {
		t.Fatalf("first line = %q", got)
	}

	// Act
	r.signals <- syscall.SIGUSR1
	before := "line-0\n" + first.rest(t)
	_ = first.c.Close()
	r.log.await(t, "info", "vendor-holder.detach", "the client detached; the child waits for the next client")
	second := r.dial(t)
	var after strings.Builder
	for {
		l := second.line(t)
		after.WriteString(l + "\n")
		if l == "done" {
			break
		}
	}

	// Assert
	var want strings.Builder
	for i := range floodLines {
		fmt.Fprintf(&want, "line-%d\n", i)
	}
	want.WriteString("done\n")
	if got := before + after.String(); got != want.String() {
		t.Fatalf("the two clients' bytes are not the child's output exactly once (%d bytes before the cut, %d after, %d wanted)", len(before), after.Len(), want.Len())
	}
	_ = second.c.CloseWrite()
	r.awaitExit(t)
}

func TestASecondClientIsRefusedWhileOneIsAttached(t *testing.T) {
	// Arrange
	r := start(t, "echo", guard)
	first := r.dial(t)
	first.send(t, "alpha")
	_ = first.line(t)

	// Act
	second := r.dial(t)

	// Assert
	if rest := second.rest(t); rest != "" {
		t.Fatalf("the refused client read %q", rest)
	}
	r.log.await(t, "error", "vendor-holder.attach", "refused a second client while one is attached")
	first.send(t, "bravo")
	if got := first.line(t); got != "got:bravo" {
		t.Fatalf("the attached client's answer after the refusal = %q", got)
	}
	r.signals <- syscall.SIGTERM
	r.awaitExit(t)
}

func TestAClientThatComesBeforeTheDetachingOneClosedWaitsForIt(t *testing.T) {
	// Arrange: the first client is let go and has not closed yet.
	r := start(t, "echo", guard)
	first := r.dial(t)
	first.send(t, "alpha")
	_ = first.line(t)
	r.signals <- syscall.SIGUSR1
	_ = first.rest(t)

	// Act
	second := r.dial(t)
	r.log.await(t, "info", "vendor-holder.attach", "the next client waits for the detaching one to close")
	third := r.dial(t)
	refused := third.rest(t)
	first.send(t, "bravo")
	_ = first.c.Close()
	second.send(t, "charlie")

	// Assert: the first one's last line reached the child before the second's.
	if got := []string{second.line(t), second.line(t)}; got[0] != "got:bravo" || got[1] != "got:charlie" {
		t.Fatalf("the waiting client read %q, want both answers in order", got)
	}
	if refused != "" {
		t.Fatalf("a second waiting client read %q, want it refused", refused)
	}
	r.signals <- syscall.SIGTERM
	r.awaitExit(t)
}

func TestTheDetachBoundEndsAnAbandonedChild(t *testing.T) {
	// Arrange
	r := start(t, "echo", 20*time.Millisecond)
	c := r.dial(t)
	c.send(t, "alpha")
	_ = c.line(t)

	// Act
	r.signals <- syscall.SIGUSR1
	_ = c.rest(t)
	_ = c.c.Close()

	// Assert
	if code := r.awaitExit(t); code != 0 {
		t.Fatalf("holder exit = %d", code)
	}
	if !r.log.has("error", "vendor-holder.detach", "no client attached within the detach bound; ending the child's stdin") {
		t.Fatalf("no bound record: %v", r.log.lines)
	}
	if rec := r.exit(t); rec.Code == nil || *rec.Code != 7 {
		t.Fatalf("exit record = %+v, want the child's own exit at its stdin's end", rec)
	}
}

func TestSignalsAreForwardedToTheChild(t *testing.T) {
	tests := []struct {
		name string
		sig  syscall.Signal
	}{
		{name: "SIGTERM", sig: syscall.SIGTERM},
		{name: "SIGINT", sig: syscall.SIGINT},
		{name: "SIGHUP", sig: syscall.SIGHUP},
		{name: "SIGQUIT", sig: syscall.SIGQUIT},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			dir := shortDir(t)
			r := startConfig(t, configIn(t, dir, "echo", guard), func(cfg *config) { cfg.argv = []string{"/bin/cat"} })
			c := r.dial(t)

			// Act
			r.signals <- tt.sig

			// Assert
			_ = c.rest(t)
			r.awaitExit(t)
			if rec := r.exit(t); rec.Signal == nil || *rec.Signal != int(tt.sig) {
				t.Fatalf("exit record = %+v, want signal %d", rec, tt.sig)
			}
		})
	}
}

func TestADetachWithNoClientIsRefusedLoudly(t *testing.T) {
	// Arrange
	r := start(t, "echo", guard)

	// Act
	r.signals <- syscall.SIGUSR1

	// Assert
	r.log.await(t, "error", "vendor-holder.detach", "a detach was asked with no attached client to detach")
	c := r.dial(t)
	c.send(t, "alpha")
	if got := c.line(t); got != "got:alpha" {
		t.Fatalf("a client attached after the refused detach got %q", got)
	}
	r.signals <- syscall.SIGTERM
	r.awaitExit(t)
}

func TestTheChildsStderrIsAppendedToTheStderrFile(t *testing.T) {
	// Arrange
	dir := shortDir(t)
	cfg := configIn(t, dir, "echo", guard)
	cfg.argv = []string{"/bin/sh", "-c", "echo oops >&2; cat"}
	log := newSink()
	logger := recordlog.New(runtimeName, log, log, sharedlogging.FixedWindow(sharedlogging.LevelDebug), time.Now)
	exit := make(chan int, 1)
	readyR, readyW := io.Pipe()
	go func() { exit <- run(cfg, nil, readyW, logger) }()
	_, _ = bufio.NewReader(readyR).ReadString('\n')
	c, err := net.DialUnix("unix", nil, &net.UnixAddr{Name: cfg.socket, Net: "unix"})
	if err != nil {
		t.Fatal(err)
	}

	// Act
	_ = c.CloseWrite()
	_, _ = io.ReadAll(c)
	select {
	case <-exit:
	case <-time.After(guard):
		t.Fatal("the holder never exited")
	}

	// Assert
	raw, err := os.ReadFile(cfg.stderr)
	if err != nil || string(raw) != "oops\n" {
		t.Fatalf("stderr file = %q (%v)", raw, err)
	}
}

func TestExitRecordShapes(t *testing.T) {
	tests := []struct {
		name string
		rec  exitRecord
		want string
	}{
		{name: "an exit code", rec: exitRecord{Code: intp(0)}, want: `{"code":0}`},
		{name: "a signal", rec: exitRecord{Signal: intp(15)}, want: `{"signal":15}`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			raw, err := json.Marshal(tt.rec)

			// Assert
			if err != nil || string(raw) != tt.want {
				t.Fatalf("exit record = %s (%v), want %s", raw, err, tt.want)
			}
		})
	}
}
