package harness

import (
	"context"
	"net"
	"os"
	"os/exec"
	"path/filepath"
	"sync"
	"syscall"
	"testing"

	"agent-repld/integration/grantedclock"
	"agent-repld/internal/newsdigestfront"
)

// EVERY DAEMON'S NEWS DIGEST RUNS ON A REAL NEWS DIGEST SERVICE OF ITS TEST,
// never the owner's (~/.cache/agent-repl/sock/news-digest.sock): a test
// daemon pointed at the owner's service would stand the owner's digest and
// dismiss it. The service reads a test's own sources (a sources file named
// through ExtraEnv) and calls the test's fake claude.
//
// The service is keyed to the STATE ROOT, as the persistent-wifi and test
// services are: sharing a state root is how this suite spells "the same daemon,
// restarted", and the service outlives each of those daemons, standing the
// digest across them as the production service does. Its environment is the
// first daemon's ExtraEnv, which names its sources and its fake claude.
//
// THE HARNESS BINDS THE SOCKET AND HANDS IT OVER (--listen-fd), so a daemon's
// first connect queues in the socket's backlog until the service accepts:
// there is no readiness to wait for.

// newsDigestServiceStopBound bounds the service's exit on SIGTERM: its orderly
// drain (cmd/agent-repl-newsdigest's shutdownGrace, 100ms) and the process's
// own exit, at the persistent-wifi service's bound for the same stop
// (wifiServiceStopBound).
const newsDigestServiceStopBound = wifiServiceStopBound

// newsDigestServices is the service of each state root this process started
// one for.
var newsDigestServices sync.Map

// NewsDigestSocketFor is the socket of the news digest service of the daemons
// over STATEDIR: a sibling of the state root, named for that root, so two
// state roots under one parent never bind one socket.
func NewsDigestSocketFor(stateDir string) string {
	return filepath.Join(filepath.Dir(stateDir), "news-digest-"+filepath.Base(stateDir), "news-digest.sock")
}

// ensureNewsDigestService starts the news digest service of the daemons over
// d's state root the first time one starts, with extraEnv in its environment,
// and answers the service's socket. The service ends with the test that
// started it.
func ensureNewsDigestService(t testing.TB, d *Daemon, extraEnv []string) string {
	t.Helper()
	if v, started := newsDigestServices.Load(d.StateDir); started {
		return v.(string)
	}
	socket := NewsDigestSocketFor(d.StateDir)
	if err := os.MkdirAll(filepath.Dir(socket), 0o755); err != nil {
		t.Fatalf("harness: mkdir the news digest service's socket directory: %v", err)
	}
	ln, err := net.Listen("unix", socket)
	if err != nil {
		t.Fatalf("harness: bind the news digest service's socket %s: %v", socket, err)
	}
	listener := ln.(*net.UnixListener)
	file, err := listener.File()
	if err != nil {
		t.Fatalf("harness: the news digest service's listener as a file: %v", err)
	}
	// The child holds the socket from here; the harness's copy closes
	// without unlinking the path the child serves on.
	listener.SetUnlinkOnClose(false)
	_ = listener.Close()
	cmd := exec.Command(NewsDigestServiceBinary(t), "--socket", socket, "--state-dir", d.StateDir,
		"--prompts-dir", d.PromptsDir, "--listen-fd", "3")
	cmd.ExtraFiles = []*os.File{file}
	// Its build report goes to the daemons' lock directory, never the
	// owner's ~/.cache/agent-repl/run.
	cmd.Env = append(cleanGitEnv(os.Environ()),
		"AGENT_REPL_LOCK_DIR="+d.LockDir,
		"AGENT_REPL_STATE_DIR="+d.StateDir,
		newsdigestfront.EnvSocket+"="+socket,
		"AGENT_REPL_FORBID_VENDOR_CALLS=1",
		"AGENT_REPL_LOG_LEVEL=debug",
	)
	cmd.Env = append(cmd.Env, HostNeutralNewsDigestEnv()...)
	cmd.Env = append(cmd.Env, extraEnv...)
	cmd.Stdout, cmd.Stderr = os.Stderr, os.Stderr
	if err := cmd.Start(); err != nil {
		t.Fatalf("harness: start the news digest service: %v", err)
	}
	_ = file.Close()
	// THE SERVICE NAMES THE STATE ROOT in its argv (--state-dir) and outlives
	// every daemon over it by design, so it is the TEST's process, never a
	// stray of the daemon's tree: the test stops it at its end, below.
	SpareFromStrayReaping(t, cmd.Process.Pid)
	exited := make(chan error, 1)
	go func() { exited <- cmd.Wait() }()
	newsDigestServices.Store(d.StateDir, socket)
	t.Cleanup(func() {
		newsDigestServices.Delete(d.StateDir)
		_ = cmd.Process.Signal(syscall.SIGTERM)
		// THE BOUND IS ON THE GRANTED CLOCK: the service is this binary's
		// child, so a host too busy to schedule it never reads as a hang.
		wait, cancel := grantedclock.WithBound(context.Background(), newsDigestServiceStopBound)
		defer cancel()
		select {
		case <-exited:
		case <-wait.Done():
			_ = cmd.Process.Kill()
			<-exited
			t.Errorf("harness: the news digest service did not exit within %s granted of SIGTERM; killed: %v", newsDigestServiceStopBound, grantedclock.Explain(wait))
		}
	})
	return socket
}
