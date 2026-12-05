// Package handovercheck is the merge queue's HANDOVER GATE: it proves the
// build a landing deploys over (the target tip, the incumbent once the
// landing deploys) can still read and write the state file after the
// landing's build (the branch, its successor) joins it, and that the branch
// can read what the tip kept writing.
//
// Every deploy is a handover: the successor applies its additive wsm steps
// while the incumbent still serves (wsm.MigrationKind). No test can prove the
// two builds agree, since a test runs one build's reader on both sides; on
// 2026-12-05 an additive step the previous build could not read was landed,
// and every workspace read of the serving daemon failed until a forced
// bounce. So the gate builds both builds' state probe
// (cmd/agent-repl-wsm-probe) and runs, against one fresh file:
//
//  1. the tip's incumbent: create the file and seed the tip's corpus, then
//     wait;
//  2. the branch's join: the additive steps from the tip's layout;
//  3. the tip's incumbent again: every read, every write a handover makes,
//     every read again, on the handle it opened before the join;
//  4. the branch's successor: every read of what the tip wrote.
//
// Any error fails the check, naming the step. A chain with a breaking step is
// EXEMPT: the deploy restarts across it rather than handing over. A tip that
// carries no probe yet is SKIPPED: there is nothing of it to run.
package handovercheck

import (
	"agent-repld/internal/childproc"
	"agent-repld/internal/shorthash"

	"archive/tar"
	"bufio"
	"bytes"
	"context"
	"errors"
	"fmt"
	"io"
	"os"
	"os/exec"
	"path"
	"path/filepath"
	"strconv"
	"strings"
	"sync"
	"time"
)

// ProbePackage is the state probe's package, relative to the module's daemon
// directory.
const ProbePackage = "./cmd/agent-repl-wsm-probe"

// probeExitBreaking is the probe's exit for a join across a breaking step
// (cmd/agent-repl-wsm-probe's ExitBreaking): part of its contract between
// builds.
const probeExitBreaking = 3

// Bound is how long the whole check may take before it is cut and fails: the
// tip's source read out of git, both probes built, and the four probe runs
// over the whole corpus. MEASURED 2026-12-05 on the owner's host in High
// Power Mode at a load average of 11-12 (other workspaces' runs going), with
// the branch changing wsm: 6.9-7.1s with the build cache warm (three runs),
// 21.8s (32.8 CPU-seconds) with it empty, the worst case (a toolchain change
// or a pruned cache). About 2.75 times the worst case.
const Bound = 60 * time.Second

// buildCores is how many cores each probe build is held to, pinned through
// both -p and GOMAXPROCS: the check runs beside the host's test runs, outside
// the test runner's CPU governor.
const buildCores = 2

// Request is one check: the branch at Repo, rebased onto Tip.
type Request struct {
	// Repo is the merging worktree's root, the rebased branch checked out.
	Repo string
	// Module is the agent-repl module's directory within the repository
	// (modules/app/agent-repl), whose daemon directory holds the probe.
	Module string
	// Tip is the commit the branch is rebased onto, whose build serves when
	// the landing deploys.
	Tip string
	// WorkDir is a directory the check owns and may fill, never a temporary
	// one: the probe registers the corpus's worktrees beneath it, and the
	// registry refuses temporary directories.
	WorkDir string
	// Log receives every command the check runs and all of its output.
	Log io.Writer
}

// Verdict is how one check ended. At most one of its fields is set; none is
// a pass.
type Verdict struct {
	// Skipped says why the check did not run.
	Skipped string
	// Exempt says why the branch's steps are exempt from the check.
	Exempt string
	// Failed names the step that failed and why.
	Failed string
}

// Commander makes the commands the check runs, each in an absolute directory;
// production's is childproc.CommandContext, a test's runs its own fakes.
type Commander func(ctx context.Context, dir, name string, args ...string) *exec.Cmd

// Checker runs checks.
type Checker struct {
	command Commander
	bound   time.Duration
}

// New answers a checker that runs its commands through COMMAND, each check
// bounded by BOUND.
func New(command Commander, bound time.Duration) *Checker {
	if command == nil || bound <= 0 {
		panic("handovercheck: a checker needs a commander and a bound")
	}
	return &Checker{command: command, bound: bound}
}

// Production is the checker the daemon runs.
func Production() *Checker { return New(childproc.CommandContext, Bound) }

// Check runs the check for REQ, bounded by the checker's bound. A Verdict is
// the branch's; an error is the check's own, such as an unreadable tip, a tip
// whose probe does not build, or a check past its bound, none of which the
// branch can repair.
func (c *Checker) Check(ctx context.Context, req Request) (Verdict, error) {
	ctx, cancel := context.WithTimeout(ctx, c.bound)
	defer cancel()
	// THE LOG IS WRITTEN FROM SEVERAL COPIES AT ONCE (the incumbent's output
	// and its error output beside each later step), so its writes are
	// serialized.
	req.Log = &lockedWriter{w: req.Log}
	v, err := c.check(ctx, req)
	if errors.Is(ctx.Err(), context.DeadlineExceeded) {
		return Verdict{}, fmt.Errorf("handovercheck: the check ran past its %s bound (%v, %+v)", c.bound, err, v)
	}
	return v, err
}

func (c *Checker) check(ctx context.Context, req Request) (Verdict, error) {
	daemon := path.Join(req.Module, "daemon")
	probeMain := path.Join(daemon, strings.TrimPrefix(ProbePackage, "./"), "main.go")
	if _, err := c.output(ctx, req, req.Repo, "git", "cat-file", "-e", req.Tip+":"+probeMain); err != nil {
		var exit *exec.ExitError
		if errors.As(err, &exit) {
			return Verdict{Skipped: fmt.Sprintf("the tip %s carries no state probe (%s)", shorthash.Of(req.Tip, 10), probeMain)}, nil
		}
		return Verdict{}, fmt.Errorf("handovercheck: look for the tip's state probe: %w", err)
	}
	tipTree := filepath.Join(req.WorkDir, "tip")
	if err := c.extractTip(ctx, req, daemon, tipTree); err != nil {
		return Verdict{}, err
	}
	tipProbe, branchProbe := filepath.Join(req.WorkDir, "tip-probe"), filepath.Join(req.WorkDir, "branch-probe")
	if err := c.build(ctx, req, filepath.Join(tipTree, filepath.FromSlash(daemon)), tipProbe); err != nil {
		return Verdict{}, fmt.Errorf("handovercheck: build the tip's state probe: %w", err)
	}
	if err := c.build(ctx, req, filepath.Join(req.Repo, filepath.FromSlash(daemon)), branchProbe); err != nil {
		return Verdict{Failed: fmt.Sprintf("the branch's state probe does not build: %v", err)}, nil
	}
	return c.handover(ctx, req, tipProbe, branchProbe)
}

// handover runs the four probe steps against one fresh file.
func (c *Checker) handover(ctx context.Context, req Request, tipProbe, branchProbe string) (Verdict, error) {
	db, corpus := filepath.Join(req.WorkDir, "wsm.db"), filepath.Join(req.WorkDir, "corpus")
	incumbent := c.command(ctx, req.WorkDir, tipProbe, "incumbent", db, corpus)
	release, err := incumbent.StdinPipe()
	if err != nil {
		return Verdict{}, fmt.Errorf("handovercheck: the tip's incumbent's input: %w", err)
	}
	stdout, err := incumbent.StdoutPipe()
	if err != nil {
		return Verdict{}, fmt.Errorf("handovercheck: the tip's incumbent's output: %w", err)
	}
	var incumbentErr bytes.Buffer
	incumbent.Stderr = io.MultiWriter(&incumbentErr, req.Log)
	say(req.Log, "$ %s\n", strings.Join(incumbent.Args, " "))
	if err := incumbent.Start(); err != nil {
		return Verdict{}, fmt.Errorf("handovercheck: start the tip's incumbent: %w", err)
	}
	// THE INCUMBENT IS REAPED ON EVERY PATH: a step that fails before its
	// release closes its input, which ends its wait.
	waited := false
	var drained chan struct{}
	wait := func() error {
		release.Close()
		waited = true
		// The incumbent's output is read to its end before Wait closes it.
		if drained != nil {
			<-drained
		}
		return incumbent.Wait()
	}
	defer func() {
		if !waited {
			wait()
		}
	}()
	lines := bufio.NewReader(stdout)
	ready, readErr := lines.ReadString('\n')
	say(req.Log, "%s", ready)
	if readErr != nil {
		return Verdict{Failed: c.stepFailed("the tip's incumbent could not seed the tip's corpus", wait(), &incumbentErr)}, nil
	}
	drained = make(chan struct{})
	// inflight: joined
	go func() {
		defer close(drained)
		io.Copy(req.Log, lines)
	}()
	layout, ok := strings.CutPrefix(strings.TrimSpace(ready), "ready ")
	if _, err := strconv.Atoi(layout); !ok || err != nil {
		return Verdict{}, fmt.Errorf("handovercheck: the tip's incumbent said %q, not its ready line", ready)
	}

	var joinOut bytes.Buffer
	join := c.command(ctx, req.WorkDir, branchProbe, "join", db, layout)
	switch err := c.runInto(req, join, &joinOut); {
	case exitCode(err) == probeExitBreaking:
		return Verdict{Exempt: fmt.Sprintf("the branch's steps from layout %s include a breaking step, so its deploy restarts rather than hands over: %s", layout, strings.TrimSpace(joinOut.String()))}, nil
	case err != nil:
		return Verdict{Failed: c.stepFailed("the branch could not join the tip's file (its additive steps from layout "+layout+")", err, &joinOut)}, nil
	}

	if _, err := io.WriteString(release, "joined\n"); err != nil {
		return Verdict{Failed: c.stepFailed("the tip's incumbent stopped before the branch joined", wait(), &incumbentErr)}, nil
	}
	if err := wait(); err != nil {
		return Verdict{Failed: c.stepFailed("the tip's incumbent could not read or write the file the branch joined", err, &incumbentErr)}, nil
	}

	var successorOut bytes.Buffer
	if err := c.runInto(req, c.command(ctx, req.WorkDir, branchProbe, "successor", db), &successorOut); err != nil {
		return Verdict{Failed: c.stepFailed("the branch could not read what the tip's incumbent wrote", err, &successorOut)}, nil
	}
	return Verdict{}, nil
}

// stepFailed is the failure line of a step: what failed, its exit, and its
// own error output.
func (c *Checker) stepFailed(step string, err error, output *bytes.Buffer) string {
	return fmt.Sprintf("%s (%v): %s", step, err, strings.TrimSpace(output.String()))
}

// extractTip writes the tip's daemon module, and every module its go.mod
// replaces with a directory, under DEST.
func (c *Checker) extractTip(ctx context.Context, req Request, daemon, dest string) error {
	goMod, err := c.output(ctx, req, req.Repo, "git", "show", req.Tip+":"+path.Join(daemon, "go.mod"))
	if err != nil {
		return fmt.Errorf("handovercheck: read the tip's daemon go.mod: %w", err)
	}
	trees := []string{daemon}
	for _, rel := range localReplacements(goMod) {
		trees = append(trees, path.Clean(path.Join(daemon, rel)))
	}
	archive := c.command(ctx, req.Repo, "git", append([]string{"archive", "--format=tar", req.Tip, "--"}, trees...)...)
	capture, err := childproc.CaptureStderr(archive)
	if err != nil {
		return fmt.Errorf("handovercheck: the tip's archive: %w", err)
	}
	say(req.Log, "$ %s\n", strings.Join(archive.Args, " "))
	out, err := archive.StdoutPipe()
	if err != nil {
		return errors.Join(fmt.Errorf("handovercheck: the tip's archive: %w", err), capture.Close())
	}
	if err := archive.Start(); err != nil {
		return errors.Join(fmt.Errorf("handovercheck: archive the tip: %w", err), capture.Close())
	}
	untarErr := untar(out, dest)
	if untarErr != nil {
		io.Copy(io.Discard, out)
	}
	waitErr := archive.Wait()
	stderr, finishErr := capture.Finish()
	if finishErr != nil {
		return fmt.Errorf("handovercheck: read the tip's archive errors: %w", finishErr)
	}
	if waitErr != nil {
		return fmt.Errorf("handovercheck: archive the tip: %w: %s", waitErr, strings.TrimSpace(stderr))
	}
	if untarErr != nil {
		return fmt.Errorf("handovercheck: extract the tip: %w", untarErr)
	}
	return nil
}

// localReplacements are the directories GOMOD's replace directives name,
// relative to its own directory.
func localReplacements(goMod []byte) []string {
	var dirs []string
	for line := range strings.SplitSeq(string(goMod), "\n") {
		line = strings.TrimSpace(strings.TrimPrefix(strings.TrimSpace(line), "replace"))
		_, target, ok := strings.Cut(line, "=>")
		if !ok {
			continue
		}
		target = strings.TrimSpace(target)
		if strings.HasPrefix(target, "./") || strings.HasPrefix(target, "../") {
			dirs = append(dirs, target)
		}
	}
	return dirs
}

// untar writes the tar stream R under DEST, refusing any entry that would
// land outside it.
func untar(r io.Reader, dest string) error {
	tr := tar.NewReader(r)
	for {
		hdr, err := tr.Next()
		if err == io.EOF {
			return nil
		}
		if err != nil {
			return err
		}
		target := filepath.Join(dest, filepath.FromSlash(hdr.Name))
		if !strings.HasPrefix(target, filepath.Clean(dest)+string(filepath.Separator)) {
			return fmt.Errorf("the archive's entry %q lands outside %s", hdr.Name, dest)
		}
		switch hdr.Typeflag {
		case tar.TypeDir:
			if err := os.MkdirAll(target, 0o755); err != nil {
				return err
			}
		case tar.TypeReg:
			if err := os.MkdirAll(filepath.Dir(target), 0o755); err != nil {
				return err
			}
			f, err := os.OpenFile(target, os.O_CREATE|os.O_WRONLY|os.O_TRUNC, os.FileMode(hdr.Mode)&0o777)
			if err != nil {
				return err
			}
			_, copyErr := io.Copy(f, tr)
			if err := errors.Join(copyErr, f.Close()); err != nil {
				return err
			}
		case tar.TypeSymlink:
			if err := os.MkdirAll(filepath.Dir(target), 0o755); err != nil {
				return err
			}
			if err := os.Symlink(hdr.Linkname, target); err != nil {
				return err
			}
		}
	}
}

// build builds the probe of the daemon module in DIR into OUT, held to
// buildCores. -trimpath keeps the build cache's keys free of DIR, so the
// tip's extracted tree reuses what its deploy already compiled.
func (c *Checker) build(ctx context.Context, req Request, dir, out string) error {
	cmd := c.command(ctx, dir, "go", "build", "-trimpath", "-buildvcs=false", "-p", strconv.Itoa(buildCores), "-o", out, ProbePackage)
	// THE ENVIRONMENT IS ADDED TO, NEVER REPLACED: the commander's own
	// environment stands under it.
	cmd.Env = append(cmd.Environ(), "GOMAXPROCS="+strconv.Itoa(buildCores), "GOWORK=off", "GOFLAGS=")
	var output bytes.Buffer
	if err := c.runInto(req, cmd, &output); err != nil {
		return fmt.Errorf("%w: %s", err, strings.TrimSpace(output.String()))
	}
	return nil
}

// output runs NAME in DIR and answers its standard output, its error output
// going to the log.
func (c *Checker) output(ctx context.Context, req Request, dir, name string, args ...string) ([]byte, error) {
	cmd := c.command(ctx, dir, name, args...)
	cmd.Stderr = req.Log
	say(req.Log, "$ %s\n", strings.Join(cmd.Args, " "))
	return cmd.Output()
}

// runInto runs CMD to its end, its whole output into OUTPUT and the log.
func (c *Checker) runInto(req Request, cmd *exec.Cmd, output *bytes.Buffer) error {
	say(req.Log, "$ %s\n", strings.Join(cmd.Args, " "))
	w := io.MultiWriter(output, req.Log)
	cmd.Stdout, cmd.Stderr = w, w
	return cmd.Run()
}

// say writes one line of the check's log, which is the check's product and
// no diagnostic of the daemon's own.
func say(w io.Writer, format string, args ...any) {
	fmt.Fprintf(w, format, args...)
}

// lockedWriter serializes the writes to w.
type lockedWriter struct {
	mu sync.Mutex
	w  io.Writer
}

func (l *lockedWriter) Write(p []byte) (int, error) {
	l.mu.Lock()
	defer l.mu.Unlock()
	return l.w.Write(p)
}

// exitCode is ERR's exit status, or -1 when ERR is no exit.
func exitCode(err error) int {
	var exit *exec.ExitError
	if errors.As(err, &exit) {
		return exit.ExitCode()
	}
	return -1
}
