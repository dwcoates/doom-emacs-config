package run

import (
	"bytes"
	"errors"
	"fmt"
	"io"
	"os"
	"os/exec"
	"slices"
	"strings"
	"syscall"
	"time"
)

// KillGrace is how long a unit's process group has to exit after its kill
// signal (Spec.KillSignal) before it is SIGKILLed.
//
// IT BOUNDS A GO UNIT'S GOROUTINE DUMP. A Go test unit's kill signal is
// SIGQUIT, which the binary answers by writing every goroutine's stack before
// it exits. Measured 2026-12-01 (go1.24, darwin/arm64, a test binary blocked
// forever, stderr to a file as a unit's is): 300 goroutines dumped and exited
// in 39ms, 3,000 in 333ms, 30,000 in 3.4s, about 0.11ms a goroutine. Ten
// seconds holds the dump of about 90,000 goroutines, far past any unit's.
const KillGrace = 10 * time.Second

// OSExec runs units as real processes, each the leader of its own process
// group so a kill reaches everything it started.
//
// Output goes to an unlinked temp FILE, not a pipe: a pipe would make Wait
// block until every descendant holding it closed it, so one leaked grandchild
// would hang the run. A file lets Wait return when the unit itself exits,
// exactly as the old serial script's `time cmd` did.
//
// EVERY UNIT HAS ITS OWN TEMP ROOT. Start makes a fresh directory under
// TmpParent and hands it to the unit as TMPDIR, so every temp file the unit and
// everything it starts makes lands there and nowhere else; Wait removes it
// after the unit exits. A root that cannot be removed fails the unit: it holds
// a file the unit made unremovable, or one a process it left behind is still
// writing. Before this, the suites' temp files went to the user's shared temp
// directory, which their leaks grew to 856,127 entries.
type OSExec struct {
	// Log records a kill that failed: Kill has no caller to return it to.
	Log *Log
	// Grace is how long a killed group has between its kill signal and
	// SIGKILL.
	Grace time.Duration
	// TmpParent is where each unit's temp root is made. It is kept short
	// (DefaultTmpParent): a unix socket path is capped at 104 bytes on macOS,
	// and the user temp directory's own path spends 49 of them.
	TmpParent string
	// Prefix, when set, is prepended to every unit's command line: a run
	// whose root is on a RAM disk starts each unit under
	// `taskpolicy -d default` (see ramdisk.UnitPrefix).
	Prefix []string
}

// DefaultTmpParent is the parent of every unit's temp root.
const DefaultTmpParent = "/tmp"

type osProcess struct {
	cmd   *exec.Cmd
	file  *os.File
	out   *bytes.Buffer
	done  chan struct{}
	log   *Log
	grace time.Duration
	kill  syscall.Signal
	id    string
	root  string
}

// Start implements Executor.
func (e OSExec) Start(spec Spec, out *bytes.Buffer) (Process, error) {
	if e.Log == nil || e.Grace <= 0 || e.TmpParent == "" {
		return nil, fmt.Errorf("run: OSExec needs a Log, a positive Grace and a TmpParent (log set: %v, grace %v, tmp parent %q)", e.Log != nil, e.Grace, e.TmpParent)
	}
	if len(spec.Argv) == 0 {
		return nil, fmt.Errorf("run: unit %s has no command", spec.ID)
	}
	root, err := os.MkdirTemp(e.TmpParent, "tu-")
	if err != nil {
		return nil, fmt.Errorf("run: make the temp root of %s: %w", spec.ID, err)
	}
	p, err := e.start(spec, out, root)
	if err != nil {
		if rmErr := os.RemoveAll(root); rmErr != nil {
			return nil, fmt.Errorf("%w (and its temp root %s could not be removed: %v)", err, root, rmErr)
		}
		return nil, err
	}
	return p, nil
}

// installEnv names the running install, which the daemon sets for every session
// it starts. A unit that inherited them would test against the user's own
// files, and as a second install wherever it sets a HOME of its own.
var installEnv = map[string]bool{"ZETTEL_HOME": true, "ZETTEL_STATE_DIR": true}

// withoutInstall is environ without installEnv.
func withoutInstall(environ []string) []string {
	return slices.DeleteFunc(environ, func(kv string) bool {
		name, _, _ := strings.Cut(kv, "=")
		return installEnv[name]
	})
}

func (e OSExec) start(spec Spec, out *bytes.Buffer, root string) (Process, error) {
	f, err := os.CreateTemp(root, "unit-output-*")
	if err != nil {
		return nil, fmt.Errorf("run: create the output file for %s: %w", spec.ID, err)
	}
	if err := os.Remove(f.Name()); err != nil {
		f.Close()
		return nil, fmt.Errorf("run: unlink the output file %s of %s: %w", f.Name(), spec.ID, err)
	}
	argv := append(append([]string(nil), e.Prefix...), spec.Argv...)
	cmd := exec.Command(argv[0], argv[1:]...)
	cmd.Dir = spec.Dir
	// The unit's own Env comes last, so a unit that names its TMPDIR keeps it.
	cmd.Env = append(append(withoutInstall(os.Environ()), "TMPDIR="+root), spec.Env...)
	cmd.Stdout, cmd.Stderr = f, f
	cmd.SysProcAttr = &syscall.SysProcAttr{Setpgid: true}
	if err := cmd.Start(); err != nil {
		f.Close()
		return nil, fmt.Errorf("run: start %s (%v in %s): %w", spec.ID, spec.Argv, spec.Dir, err)
	}
	kill := spec.KillSignal
	if kill == 0 {
		kill = syscall.SIGTERM
	}
	return &osProcess{cmd: cmd, file: f, out: out, done: make(chan struct{}), log: e.Log, grace: e.Grace, kill: kill, id: spec.ID, root: root}, nil
}

// Wait implements Process. The unit's temp root is removed once it has exited;
// a root that cannot be removed fails the wait, whatever the unit's status.
func (p *osProcess) Wait() (int, Usage, error) {
	exit, usage, err := p.wait()
	if rmErr := os.RemoveAll(p.root); rmErr != nil {
		rmErr = fmt.Errorf("run: remove the temp root %s of %s: %w", p.root, p.id, rmErr)
		if err != nil {
			return exit, usage, fmt.Errorf("%w; %w", err, rmErr)
		}
		return -1, usage, rmErr
	}
	return exit, usage, err
}

// usageOf is what an exited process used: its CPU and, where the kernel's
// wait accounting reports it, its peak resident set and block I/O.
func usageOf(st *os.ProcessState) Usage {
	u := Usage{CPU: (st.UserTime() + st.SystemTime()).Seconds()}
	if ru, ok := st.SysUsage().(*syscall.Rusage); ok {
		u.MaxRSSBytes = maxRSSBytes(ru.Maxrss)
		u.BlockReads, u.BlockWrites = ru.Inblock, ru.Oublock
	}
	return u
}

func (p *osProcess) wait() (int, Usage, error) {
	defer close(p.done)
	defer p.file.Close()
	waitErr := p.cmd.Wait()
	if _, err := p.file.Seek(0, io.SeekStart); err != nil {
		return -1, Usage{}, fmt.Errorf("run: rewind the output of pid %d: %w", p.cmd.Process.Pid, err)
	}
	if _, err := io.Copy(p.out, p.file); err != nil {
		return -1, Usage{}, fmt.Errorf("run: read the output of pid %d: %w", p.cmd.Process.Pid, err)
	}
	usage := usageOf(p.cmd.ProcessState)
	var exitErr *exec.ExitError
	switch {
	case waitErr == nil:
		return 0, usage, nil
	case errors.As(waitErr, &exitErr):
		if ws, ok := exitErr.Sys().(syscall.WaitStatus); ok && ws.Signaled() {
			return 128 + int(ws.Signal()), usage, nil
		}
		return exitErr.ExitCode(), usage, nil
	default:
		return -1, usage, waitErr
	}
}

// Kill implements Process: the unit's kill signal (SIGTERM unless its Spec
// names another) to the group, SIGKILL after the grace.
func (p *osProcess) Kill() {
	pgid := p.cmd.Process.Pid
	p.signalGroup(pgid, p.kill)
	go func() {
		select {
		case <-p.done:
		case <-time.After(p.grace):
			p.signalGroup(pgid, syscall.SIGKILL)
		}
	}()
}

// signalGroup signals the unit's process group. A group that is already gone
// (ESRCH) has nothing left to stop; any other failure is logged, because the
// unit may then outlive the run.
func (p *osProcess) signalGroup(pgid int, sig syscall.Signal) {
	if err := syscall.Kill(-pgid, sig); err != nil && !errors.Is(err, syscall.ESRCH) {
		p.log.Errorf("unit %s: send %v to its process group %d: %v", p.id, sig, pgid, err)
	}
}

// WallClock is the real clock.
type WallClock struct{}

// Now implements Clock.
func (WallClock) Now() time.Time { return time.Now() }
