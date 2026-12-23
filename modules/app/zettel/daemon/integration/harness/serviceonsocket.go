package harness

import (
	"context"
	"errors"
	"net"
	"os"
	"os/exec"
	"path/filepath"
	"syscall"
	"testing"
	"time"

	"zettel/daemon/integration/grantedclock"
)

// serviceOnSocket is one service of a test, started over a socket the
// harness binds and hands over.
type serviceOnSocket struct {
	// label names the service in failures ("the persistent-wifi service").
	label string
	// binary is the built service.
	binary string
	// socket is the unix socket path the service serves on.
	socket string
	// args are the service's flags beyond --socket and --listen-fd, which the
	// harness adds.
	args []string
	// env is the service's environment beyond the harness's own.
	env []string
	// stopBound bounds the service's exit on SIGTERM: its orderly drain and
	// the process's own exit.
	stopBound time.Duration
}

// startServiceOnSocket binds the service's socket, starts the service over it
// (--listen-fd), and stops it at the end of the test. THE HARNESS BINDS THE
// SOCKET AND HANDS IT OVER, so a daemon's first connect queues in the
// socket's backlog until the service accepts: there is no readiness to wait
// for.
func startServiceOnSocket(t testing.TB, s serviceOnSocket, onStop func()) {
	t.Helper()
	if err := os.MkdirAll(filepath.Dir(s.socket), 0o755); err != nil {
		t.Fatalf("harness: mkdir %s's socket directory: %v", s.label, err)
	}
	ln, err := net.Listen("unix", s.socket)
	if err != nil {
		t.Fatalf("harness: bind %s's socket %s: %v", s.label, s.socket, err)
	}
	listener := ln.(*net.UnixListener)
	file, err := listener.File()
	if err != nil {
		t.Fatalf("harness: %s's listener as a file: %v", s.label, err)
	}
	// The child holds the socket from here; the harness's copy closes
	// without unlinking the path the child serves on.
	listener.SetUnlinkOnClose(false)
	_ = listener.Close()
	cmd := exec.Command(s.binary, append([]string{"--socket", s.socket, "--listen-fd", "3"}, s.args...)...)
	cmd.ExtraFiles = []*os.File{file}
	cmd.Env = serviceOnSocketEnv(os.Environ(), s.env)
	cmd.Stdout, cmd.Stderr = os.Stderr, os.Stderr
	if err := cmd.Start(); err != nil {
		t.Fatalf("harness: start %s: %v", s.label, err)
	}
	_ = file.Close()
	// THE SERVICE NAMES THE STATE ROOT in its argv (--state-dir) and outlives
	// every daemon over it by design, so it is the TEST's process, never a
	// stray of the daemon's tree: the test stops it at its end, below.
	SpareFromStrayReaping(t, cmd.Process.Pid)
	exited := make(chan error, 1)
	go func() { exited <- cmd.Wait() }()
	t.Cleanup(func() {
		onStop()
		// THE SERVICE'S DESCENDANTS ARE AWAITED WITH IT. They are spared
		// with it (listStrays), so no reap stops them: they are the host
		// tools its scripts run, which its drain cancels, so their exits
		// are part of its stop and fall under the same bound.
		table, err := processTable()
		if err != nil {
			t.Errorf("harness: list %s's descendants before its stop: %v", s.label, err)
		}
		descendants := descendantsOf(table, cmd.Process.Pid)
		argsOf := make(map[int]string, len(table))
		for _, e := range table {
			argsOf[e.pid] = e.args
		}
		_ = cmd.Process.Signal(syscall.SIGTERM)
		// THE BOUND IS ON THE GRANTED CLOCK: the service is this binary's
		// child, so a host too busy to schedule it never reads as a hang.
		wait, cancel := grantedclock.WithBound(context.Background(), s.stopBound)
		defer cancel()
		select {
		case <-exited:
		case <-wait.Done():
			_ = cmd.Process.Kill()
			<-exited
			t.Errorf("harness: %s did not exit within %s granted of SIGTERM; killed: %v", s.label, s.stopBound, grantedclock.Explain(wait))
		}
		for _, pid := range descendants {
			if err := WaitProcessExit(wait, pid); err != nil {
				stopStrandedDescendant(t, s.label, s.stopBound, pid, argsOf[pid], err)
			}
		}
	})
}

// serviceOnSocketEnv is a service's environment: HOST (the test process's
// own) scrubbed of repository selectors, so no inherited GIT_DIR reaches the
// git a service runs, then the service's own variables (EXTRA), last so each
// beats what the host set.
func serviceOnSocketEnv(host, extra []string) []string {
	return append(cleanGitEnv(host), extra...)
}

// stopStrandedDescendant reports and kills a descendant of a service still
// alive when the service's stop bound fired, waitErr being why its wait
// ended. One whose argv no longer matches the snapshot taken before the stop
// exited and had its pid recycled into a stranger's process, which is left
// alone.
func stopStrandedDescendant(t testing.TB, label string, stopBound time.Duration, pid int, args string, waitErr error) {
	t.Helper()
	table, err := processTable()
	if err != nil {
		t.Errorf("harness: list the processes to find %s's descendant %d (%s), whose exit was not seen: %v (its wait: %v)", label, pid, args, err, waitErr)
		return
	}
	for _, e := range table {
		if e.pid != pid {
			continue
		}
		if e.args != args {
			return
		}
		t.Errorf("harness: %s's descendant %d (%s) outlived the service's stop bound of %s; killed: %v", label, pid, args, stopBound, waitErr)
		if err := syscall.Kill(pid, syscall.SIGKILL); err != nil && !errors.Is(err, syscall.ESRCH) {
			t.Errorf("harness: SIGKILL %s's descendant %d: %v", label, pid, err)
			return
		}
		if err := WaitProcessExit(context.Background(), pid); err != nil {
			t.Errorf("harness: await the SIGKILLed descendant %d's exit: %v", pid, err)
		}
		return
	}
}
