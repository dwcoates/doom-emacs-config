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
	"time"

	"agent-repld/integration/grantedclock"
	"agent-repld/internal/loginrpc"
)

// EVERY DAEMON'S LOGIN VERBS PASS THROUGH TO A REAL LOGIN SERVICE OF ITS TEST,
// over the fake vendor binary, never the owner's
// (~/.cache/agent-repl/sock/login.sock): a test daemon pointed at the owner's
// service would open the owner's real login.
//
// The service is keyed to the STATE ROOT, as the persistent-wifi service is:
// sharing a state root is how this suite spells "the same daemon, restarted",
// and the service outlives each of those daemons.
//
// THE HARNESS BINDS THE SOCKET AND HANDS IT OVER (--listen-fd), so a daemon's
// first connect queues in the socket's backlog until the service accepts:
// there is no readiness to wait for.

// loginServiceStopBound bounds the service's exit on SIGTERM: its orderly
// drain (cmd/agent-repl-login's shutdownGrace, 100ms) and the process's own
// exit, at the persistent-wifi service's own 10s bound for the same stop.
const loginServiceStopBound = 2 * 5 * time.Second

// loginServices is the service of each state root this process started one
// for.
var loginServices sync.Map

// LoginSocketFor is the socket of the Login service of the daemons over
// STATEDIR: a sibling of the state root, named for that root, so two state
// roots under one parent never bind one socket.
func LoginSocketFor(stateDir string) string {
	return filepath.Join(filepath.Dir(stateDir), "login-"+filepath.Base(stateDir), "login.sock")
}

// ensureLoginService starts the Login service of the daemons over d's state
// root the first time one starts, running vendorBin (the fake claude) as its
// login child, and answers its socket. The service ends with the test that
// started it. noFake leaves the vendor binary unnamed, so the service runs the
// default `claude` and the vendor guard refuses it.
func ensureLoginService(t testing.TB, d *Daemon, vendorBin string, noFake bool) string {
	t.Helper()
	if v, started := loginServices.Load(d.StateDir); started {
		return v.(string)
	}
	socket := LoginSocketFor(d.StateDir)
	if err := os.MkdirAll(filepath.Dir(socket), 0o755); err != nil {
		t.Fatalf("harness: mkdir the login service's socket directory: %v", err)
	}
	ln, err := net.Listen("unix", socket)
	if err != nil {
		t.Fatalf("harness: bind the login service's socket %s: %v", socket, err)
	}
	listener := ln.(*net.UnixListener)
	file, err := listener.File()
	if err != nil {
		t.Fatalf("harness: the login service's listener as a file: %v", err)
	}
	// The child holds the socket from here; the harness's copy closes
	// without unlinking the path the child serves on.
	listener.SetUnlinkOnClose(false)
	_ = listener.Close()
	args := []string{"--socket", socket, "--state-dir", d.StateDir, "--listen-fd", "3"}
	if !noFake {
		args = append(args, "--vendor-bin", vendorBin)
	}
	cmd := exec.Command(LoginServiceBinary(t), args...)
	cmd.ExtraFiles = []*os.File{file}
	// Its build report goes to the daemons' lock directory, never the
	// owner's ~/.cache/agent-repl/run.
	cmd.Env = append(cleanGitEnv(os.Environ()),
		"AGENT_REPL_LOCK_DIR="+d.LockDir,
		"AGENT_REPL_STATE_DIR="+d.StateDir,
		"AGENT_REPL_FORBID_VENDOR_CALLS=1",
		loginrpc.EnvSocket+"="+socket,
		"AGENT_REPL_LOG_LEVEL=debug",
	)
	cmd.Stdout, cmd.Stderr = os.Stderr, os.Stderr
	if err := cmd.Start(); err != nil {
		t.Fatalf("harness: start the login service: %v", err)
	}
	_ = file.Close()
	// THE SERVICE NAMES THE STATE ROOT in its argv (--state-dir) and outlives
	// every daemon over it by design, so it is the TEST's process, never a
	// stray of the daemon's tree: the test stops it at its end, below.
	SpareFromStrayReaping(t, cmd.Process.Pid)
	exited := make(chan error, 1)
	go func() { exited <- cmd.Wait() }()
	loginServices.Store(d.StateDir, socket)
	t.Cleanup(func() {
		loginServices.Delete(d.StateDir)
		_ = cmd.Process.Signal(syscall.SIGTERM)
		// THE BOUND IS ON THE GRANTED CLOCK: the service is this binary's
		// child, so a host too busy to schedule it never reads as a hang.
		wait, cancel := grantedclock.WithBound(context.Background(), loginServiceStopBound)
		defer cancel()
		select {
		case <-exited:
		case <-wait.Done():
			_ = cmd.Process.Kill()
			<-exited
			t.Errorf("harness: the login service did not exit within %s granted of SIGTERM; killed: %v", loginServiceStopBound, grantedclock.Explain(wait))
		}
	})
	return socket
}
