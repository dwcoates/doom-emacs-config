// Package command runs the helper commands testrun itself needs, never a
// unit (units run through run.OSExec): those of planning and reporting
// (`go list`, `vitest list`, a harness's --list, `go tool cover`) through
// Output and Combined, each held to its Limit, a command whose exit status is an answer through Verdict, and every command held to a bound (the RAM disk's disk-manager
// probes, the reap's `ps`) through Bounded and Outcome.
package command

import (
	"bytes"
	"context"
	"errors"
	"fmt"
	"io"
	"os/exec"
	"strings"
	"time"
)

// Limit is how long one helper command may take.
type Limit struct {
	// Expected is the command's measured healthy worst case under load.
	Expected time.Duration
	// Bound is when the command is killed: two to three times Expected.
	Bound time.Duration
}

// Call is one helper command and its Limit.
type Call struct {
	// What names the operation in a failure ("list the packages").
	What  string
	Limit Limit
	// Dir is the command's directory; "" is the caller's.
	Dir string
	// Env is the command's whole environment; nil is the caller's.
	Env  []string
	Name string
	Args []string
}

// Output runs c and returns its stdout. A failure names the command line and
// its directory and carries everything the command wrote to stderr, so the
// run log alone says why it failed. A command still running at its bound is
// killed, with every process of its group, and answers an *Unanswered naming
// the operation, the bound and the expected time. Nothing is retried.
func Output(c Call) ([]byte, error) {
	var stdout, stderr bytes.Buffer
	if err := c.run(&stdout, &stderr, &stderr); err != nil {
		return nil, err
	}
	return stdout.Bytes(), nil
}

// Combined is Output for a command whose failure is read off both its
// streams: it returns stdout and stderr as one, and a failure carries them.
func Combined(c Call) ([]byte, error) {
	var both bytes.Buffer
	if err := c.run(&both, &both, &both); err != nil {
		return nil, err
	}
	return both.Bytes(), nil
}

// run runs c writing to stdout and stderr, its failure carrying printed.
func (c Call) run(stdout, stderr io.Writer, printed *bytes.Buffer) error {
	l := c.Limit
	if c.What == "" || l.Expected <= 0 || l.Bound < 2*l.Expected || l.Bound > 3*l.Expected {
		panic(fmt.Sprintf("command: %q needs a name and a bound of two to three times its expected time, got %+v", c.What, l))
	}
	ctx, cancel := context.WithTimeout(context.Background(), l.Bound)
	defer cancel()
	cmd := Bounded(ctx, c.Name, c.Args...)
	cmd.Dir, cmd.Env = c.Dir, c.Env
	cmd.Stdout, cmd.Stderr = stdout, stderr
	err := cmd.Run()
	line := fmt.Sprintf("%s (in %s)", Line(c.Name, c.Args), c.Dir)
	if errors.Is(ctx.Err(), context.DeadlineExceeded) {
		silent := Outcome(ctx, l.Bound, c.What, fmt.Sprintf("it is expected within %s", l.Expected), nil, err)
		return fmt.Errorf("%w\n%s\n%s", silent, line, printed.String())
	}
	if err != nil {
		return fmt.Errorf("%s: %s: %w\n%s", c.What, line, err, printed.String())
	}
	return nil
}

// Verdict runs cmd and returns its stdout, its stderr and whether it exited
// zero, for a command whose non-zero exit is an answer to read from its
// output rather than a failure (a `go test` or `go vet` over packages, one of
// which did not compile or pass). Only a command that could not run at all
// is an error. cmd.Stdout and cmd.Stderr must be unset: Verdict owns them.
func Verdict(cmd *exec.Cmd) (stdout, stderr []byte, exitedZero bool, err error) {
	if cmd.Stdout != nil || cmd.Stderr != nil {
		panic(fmt.Sprintf("command: Verdict owns the output of %v", cmd.Args))
	}
	var out, errOut bytes.Buffer
	cmd.Stdout, cmd.Stderr = &out, &errOut
	err = cmd.Run()
	var exit *exec.ExitError
	if errors.As(err, &exit) {
		return out.Bytes(), errOut.Bytes(), false, nil
	}
	if err != nil {
		return nil, nil, false, fmt.Errorf("%s (in %s): %w", strings.Join(cmd.Args, " "), cmd.Dir, err)
	}
	return out.Bytes(), errOut.Bytes(), true, nil
}
