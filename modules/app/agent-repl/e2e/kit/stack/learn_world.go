// learn_world.go — the real learn service a chat world runs beside its
// daemon (WorldOpts.Learn): built once per run, started on a socket and a
// graph database of the world's own, and held to the same guarantee as the
// store and the sidecar (an exit the test did not ask for fails it).
package stack

import (
	"context"
	"errors"
	"os"
	"os/exec"
	"path/filepath"
	"testing"
	"time"

	"connectrpc.com/connect"

	learnv1 "agentrepl/proto/learn/v1"
	"agentrepl/proto/learn/v1/learnv1connect"

	"agent-repld/integration/grantedclock"
)

var learnProgram = &ProgramOnce{Name: "learn", Build: func() (string, error) {
	return goBuildCovered(Repo.learnDir, filepath.Join(E2eBinDir(), "learn"))
}}

// requireLearnBinary builds the real learn, once per run.
func requireLearnBinary(t testing.TB) string {
	t.Helper()
	return learnProgram.Require(t, "a chat world runs against the REAL learn, which does not build")
}

// Learn is one running learn service.
type Learn struct {
	t       testing.TB
	Socket  string
	DBPath  string
	LogPath string
	// Client is a learn.v1 client of the service, for a test that reads the
	// graph the daemon wrote.
	Client  learnv1connect.LearnClient
	cmd     *exec.Cmd
	exit    *processExit
	stopped bool
}

// startLearn starts the real learn on SOCKET over the graph at DBPATH,
// logging to LOGPATH and reporting its build into LOCKDIR, and answers once
// it serves.
func startLearn(t testing.TB, socket, dbPath, logPath, lockDir string) *Learn {
	t.Helper()
	bin := requireLearnBinary(t)
	if lockDir == "" {
		t.Fatal("e2e: learn needs the world's lock dir; an empty one would write its build report over the owner's own in ~/.cache/agent-repl/run")
	}
	cmd := startService(t, "learn", "start", bin, []string{"--socket", socket, "--db", dbPath, "--log", logPath}, lockDir)
	z := &Learn{
		t: t, Socket: socket, DBPath: dbPath, LogPath: logPath,
		Client: learnv1connect.NewLearnClient(udsHTTPClient(socket), "http://learn"),
		cmd:    cmd, exit: watchProcess(cmd),
	}
	t.Cleanup(func() {
		if !z.Exited() {
			z.Stop()
		}
	})
	z.awaitReady()
	return z
}

// awaitReady waits until learn answers a read: its listener comes up after
// its build report and its graph open, so only an answer says it serves.
func (z *Learn) awaitReady() {
	z.t.Helper()
	ctx, cancel := grantedclock.WithBound(context.Background(), DefaultTimeout)
	defer cancel()
	ticker := time.NewTicker(PollInterval)
	defer ticker.Stop()
	for {
		if _, err := z.Client.GetThread(ctx, connect.NewRequest(&learnv1.GetThreadRequest{Thread: &learnv1.ThreadId{Id: "readiness"}})); err == nil {
			return
		}
		select {
		case <-z.exit.done:
			z.t.Fatalf("e2e: learn exited before readiness (%s)", z.exit.status())
		case <-ctx.Done():
			z.t.Fatalf("e2e: learn never answered GetThread within %s; process was %s", DefaultTimeout, z.exit.status())
		case <-ticker.C:
		}
	}
}

// Exited reports whether the learn process has already left.
func (z *Learn) Exited() bool {
	select {
	case <-z.exit.done:
		return true
	default:
		return false
	}
}

// Stop terminates learn and waits for it, recording the exit as the test's.
func (z *Learn) Stop() {
	z.t.Helper()
	if z.stopped {
		return
	}
	z.stopped = true
	stopProcess(z.t, "learn", z.cmd, z.exit, z.LogPath)
	if err := os.Remove(z.Socket); err != nil && !errors.Is(err, os.ErrNotExist) {
		z.t.Errorf("e2e: remove learn socket %s: %v", z.Socket, err)
	}
}
