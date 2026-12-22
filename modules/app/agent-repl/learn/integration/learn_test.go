// Package integration boots the REAL learn binary on a private unix socket and
// drives it only through learn.v1 Connect clients, the way the daemon does.
// It proves what needs the process itself: the boot, the wire, the graph
// outliving a restart, and the orderly exit on SIGTERM. Every graph rule is
// proven at the unit tier (internal/graph, internal/server).
package integration

import (
	"bufio"
	"context"
	"crypto/tls"
	"errors"
	"fmt"
	"net"
	"net/http"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"syscall"
	"testing"
	"time"

	sharedlogging "agentrepl/logging"
	learnv1 "agentrepl/proto/learn/v1"
	"agentrepl/proto/learn/v1/learnv1connect"
	"agentrepl/testrun/testenv"

	"connectrpc.com/connect"
	"golang.org/x/net/http2"
)

var binary string

func TestMain(m *testing.M) {
	dir := ""
	built, err := testenv.ProgramOr(os.Getenv, "learn", func() (string, error) {
		d, err := os.MkdirTemp("", "learn-itest-bin")
		if err != nil {
			return "", err
		}
		dir = d
		out := filepath.Join(d, "learn")
		build := exec.Command("go", "build", "-buildvcs=false", "-o", out, ".")
		build.Dir = ".."
		build.Stdout, build.Stderr = os.Stderr, os.Stderr
		return out, build.Run()
	})
	if err != nil {
		fmt.Fprintf(os.Stderr, "integration: building learn: %v\n", err)
		os.Exit(1)
	}
	binary = built
	code := m.Run()
	if dir != "" {
		_ = os.RemoveAll(dir)
	}
	os.Exit(code)
}

type process struct {
	cmd    *exec.Cmd
	socket string
	log    string
	db     string
	done   chan error
}

// readyBound is twice the measured healthy boot (a few milliseconds) plus the
// exec of a cold binary on a loaded host.
const readyBound = 10 * time.Second

func start(t *testing.T, db string) *process {
	t.Helper()
	sockDir, err := os.MkdirTemp("/tmp", "zt")
	if err != nil {
		t.Fatal(err)
	}
	t.Cleanup(func() { _ = os.RemoveAll(sockDir) })
	work := t.TempDir()
	p := &process{socket: filepath.Join(sockDir, "z.sock"), log: filepath.Join(work, "learn.log"), db: db, done: make(chan error, 1)}
	p.cmd = exec.Command(binary, "--socket", p.socket, "--db", db, "--log", p.log)
	p.cmd.Env = append(os.Environ(), "AGENT_REPL_LOCK_DIR="+filepath.Join(work, "run"), "XDG_CACHE_HOME="+work)
	if err := p.cmd.Start(); err != nil {
		t.Fatal(err)
	}
	go func() { p.done <- p.cmd.Wait() }()
	t.Cleanup(func() {
		if p.cmd.ProcessState == nil {
			_ = p.cmd.Process.Kill()
			<-p.done
		}
	})
	// READINESS IS OBSERVED, NOT WAITED OUT: the socket accepting is the
	// service's own statement that it serves.
	deadline := time.Now().Add(readyBound)
	tick := time.NewTicker(5 * time.Millisecond)
	defer tick.Stop()
	for {
		if conn, err := net.Dial("unix", p.socket); err == nil {
			_ = conn.Close()
			return p
		}
		select {
		case err := <-p.done:
			t.Fatalf("learn exited before serving: %v\n%s", err, p.logText())
		case <-tick.C:
		}
		if time.Now().After(deadline) {
			t.Fatalf("learn did not accept within %s\n%s", readyBound, p.logText())
		}
	}
}

// logText is the process's whole log: the log file and its warnings file.
func (p *process) logText() string {
	b, _ := os.ReadFile(p.log)
	w, _ := os.ReadFile(sharedlogging.WarningsPath(p.log))
	return string(b) + string(w)
}

func (p *process) client() learnv1connect.LearnClient {
	transport := &http2.Transport{AllowHTTP: true, DialTLSContext: func(ctx context.Context, _, _ string, _ *tls.Config) (net.Conn, error) {
		var d net.Dialer
		return d.DialContext(ctx, "unix", p.socket)
	}}
	return learnv1connect.NewLearnClient(&http.Client{Transport: transport}, "http://learn")
}

func (p *process) stop(t *testing.T) {
	t.Helper()
	if err := p.cmd.Process.Signal(syscall.SIGTERM); err != nil {
		t.Fatal(err)
	}
	select {
	case err := <-p.done:
		if err != nil {
			t.Fatalf("learn exited with %v after SIGTERM\n%s", err, p.logText())
		}
	case <-time.After(readyBound):
		t.Fatalf("learn did not exit within %s of SIGTERM", readyBound)
	}
}

func TestServesTheGraphOverTheSocketAndKeepsItAcrossARestart(t *testing.T) {
	// Arrange
	db := filepath.Join(t.TempDir(), "learn.db")
	first := start(t, db)
	ctx := context.Background()
	recorded, err := first.client().RecordExchange(ctx, connect.NewRequest(&learnv1.RecordExchangeRequest{
		Thread: &learnv1.ThreadId{Id: "t1"}, Turn: &learnv1.ExchangeTurn{TurnId: "turn1"},
		Question:       &learnv1.NodeQuestion{Text: "What are quarks?"},
		Parent:         &learnv1.NodeParent{Origin: &learnv1.NodeParent_ThreadStart{ThreadStart: &learnv1.NodeParentThreadStart{}}},
		AnswerMarkdown: "Elementary particles.",
	}))
	if err != nil || recorded.Msg.GetSuccess() == nil {
		t.Fatalf("RecordExchange: %v %v", err, recorded)
	}
	first.stop(t)

	// Act
	second := start(t, db)
	thread, err := second.client().GetThread(ctx, connect.NewRequest(&learnv1.GetThreadRequest{Thread: &learnv1.ThreadId{Id: "t1"}}))

	// Assert
	if err != nil || len(thread.Msg.GetSuccess().GetNodes()) != 1 ||
		thread.Msg.GetSuccess().GetNodes()[0].GetAnswer().GetMarkdown() != "Elementary particles." {
		t.Fatalf("GetThread after restart = %v, %v; want the node carried forward", thread, err)
	}
	second.stop(t)
}

func TestExitsCleanlyOnSIGTERMAndSaysSo(t *testing.T) {
	// Arrange
	p := start(t, filepath.Join(t.TempDir(), "learn.db"))

	// Act
	p.stop(t)

	// Assert
	lines := strings.Split(strings.TrimSpace(p.logText()), "\n")
	last := lines[len(lines)-1]
	if !strings.Contains(last, `"operation":"learn.exit"`) || !strings.Contains(last, "cleanly") {
		t.Errorf("last record = %q, want the clean exit", last)
	}
	if _, err := os.Stat(p.socket); !errors.Is(err, os.ErrNotExist) {
		t.Errorf("the socket outlived the process: %v", err)
	}
}

func TestRefusesASecondInstanceOnALiveSocket(t *testing.T) {
	// Arrange
	first := start(t, filepath.Join(t.TempDir(), "a.db"))
	work := t.TempDir()
	logPath := filepath.Join(work, "second.log")
	cmd := exec.Command(binary, "--socket", first.socket, "--db", filepath.Join(work, "b.db"), "--log", logPath)
	cmd.Env = append(os.Environ(), "AGENT_REPL_LOCK_DIR="+filepath.Join(work, "run"))

	// Act
	err := cmd.Run()

	// Assert
	var exit *exec.ExitError
	if !errors.As(err, &exit) || exit.ExitCode() != 1 {
		t.Fatalf("second instance err = %v, want exit 1", err)
	}
	// The refusal is an error record, so it lands in the log's warnings file
	// (proto/vocab/log-warnings-sink.json).
	f, _ := os.Open(sharedlogging.WarningsPath(logPath))
	defer f.Close()
	found := false
	for s := bufio.NewScanner(f); s.Scan(); {
		if strings.Contains(s.Text(), `"step":"occupied"`) {
			found = true
		}
	}
	if !found {
		t.Error("the second instance did not log the occupied socket")
	}
	first.stop(t)
}
