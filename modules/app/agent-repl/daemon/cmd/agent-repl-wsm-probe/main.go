// Command agent-repl-wsm-probe runs one build's side of the merge queue's
// handover gate (daemon/internal/handovercheck) against a state file: the
// incumbent's or the successor's, each through the build's own wsm
// (wsm/handoverprobe.go).
//
// THE COMMAND LINE IS A CONTRACT BETWEEN BUILDS: the gate runs the target
// tip's build of this command beside the branch's, so a subcommand, its
// arguments, its pipe protocol and its exit codes change only by adding,
// never by renaming or reshaping.
//
//	incumbent DB ROOT   create DB as a serving daemon does (wsm.Open), seed
//	                    the corpus under ROOT, and write "ready LAYOUT" on
//	                    standard output, LAYOUT being this build's layout
//	                    version. Then wait for one line on standard input
//	                    (the successor has joined) and, on the same handle,
//	                    run every read, every write an incumbent makes during
//	                    a handover, and every read again.
//	join DB FROM        join DB as a successor does (wsm.OpenJoining): apply
//	                    this build's additive steps from layout FROM. A chain
//	                    with a breaking step is refused untouched and exits
//	                    ExitBreaking, since the deploy restarts across it
//	                    rather than handing over.
//	successor DB        open DB as a joining successor serves it
//	                    (wsm.OpenJoining) and run every read.
//
// Exit 0 is success. Any failure writes "agent-repl-wsm-probe: SUBCOMMAND:
// ERROR" on standard error, each line of ERROR naming the read or write
// that failed, and exits 1; a usage error exits 2.
package main

import (
	"bufio"
	"context"
	"errors"
	"fmt"
	"io"
	"os"
	"strconv"

	"agent-repld/internal/wsm"
)

// The exit codes of the contract.
const (
	exitOK       = 0
	exitFailed   = 1
	exitUsage    = 2
	ExitBreaking = 3
)

func main() {
	os.Exit(run(context.Background(), os.Args[1:], os.Stdin, os.Stdout, os.Stderr))
}

// run runs the subcommand ARGS name and answers its exit code. OPTS are
// passed to every open; only a test passes any (its temporary-directory
// guard).
func run(ctx context.Context, args []string, stdin io.Reader, stdout, stderr io.Writer, opts ...wsm.Option) int {
	usage := func(why string) int {
		fmt.Fprintf(stderr, "agent-repl-wsm-probe: %s\nusage: agent-repl-wsm-probe incumbent DB ROOT | join DB FROM | successor DB\n", why)
		return exitUsage
	}
	if len(args) == 0 {
		return usage("no subcommand")
	}
	failed := func(err error) int {
		fmt.Fprintf(stderr, "agent-repl-wsm-probe: %s: %v\n", args[0], err)
		return exitFailed
	}
	switch args[0] {
	case "incumbent":
		if len(args) != 3 {
			return usage("incumbent takes DB and ROOT")
		}
		if err := incumbent(ctx, args[1], args[2], stdin, stdout, opts); err != nil {
			return failed(err)
		}
	case "join":
		if len(args) != 3 {
			return usage("join takes DB and FROM")
		}
		from, err := strconv.Atoi(args[2])
		if err != nil {
			return usage(fmt.Sprintf("FROM %q is no layout version", args[2]))
		}
		breaking, err := join(ctx, args[1], from, opts)
		switch {
		case err != nil:
			return failed(err)
		case breaking:
			fmt.Fprintf(stdout, "breaking: the steps from layout %d to %d include a breaking step; the deploy restarts across it\n", from, wsm.LayoutVersion)
			return ExitBreaking
		}
	case "successor":
		if len(args) != 2 {
			return usage("successor takes DB")
		}
		if err := successor(ctx, args[1], opts); err != nil {
			return failed(err)
		}
	default:
		return usage(fmt.Sprintf("no subcommand is %q", args[0]))
	}
	return exitOK
}

// incumbent is the incumbent's side: seed, report ready, wait for the join,
// then read, write and read again on the handle it seeded through.
func incumbent(ctx context.Context, path, root string, stdin io.Reader, stdout io.Writer, opts []wsm.Option) (err error) {
	db, err := wsm.Open(ctx, path, opts...)
	if err != nil {
		return err
	}
	defer func() { err = errors.Join(err, db.Close()) }()
	if err := wsm.SeedCorpus(ctx, db, root, "incumbent"); err != nil {
		return err
	}
	if _, err := fmt.Fprintf(stdout, "ready %d\n", wsm.LayoutVersion); err != nil {
		return fmt.Errorf("report ready: %w", err)
	}
	if _, err := bufio.NewReader(stdin).ReadString('\n'); err != nil {
		return fmt.Errorf("wait for the successor's join: %w", err)
	}
	if err := wsm.ProbeEveryRead(ctx, db); err != nil {
		return fmt.Errorf("on the joined file: %w", err)
	}
	if err := wsm.ProbeEveryWrite(ctx, db, root); err != nil {
		return fmt.Errorf("on the joined file: %w", err)
	}
	if err := wsm.ProbeEveryRead(ctx, db); err != nil {
		return fmt.Errorf("after its own writes on the joined file: %w", err)
	}
	return nil
}

// join is the successor's join, answering whether the chain from FROM is
// breaking, in which case the file is left untouched.
func join(ctx context.Context, path string, from int, opts []wsm.Option) (breaking bool, err error) {
	// A FILE ALREADY AT THIS BUILD'S LAYOUT HAS NO CHAIN TO JUDGE: the join
	// applies nothing.
	if from != wsm.LayoutVersion {
		kind, err := wsm.ChainKind(from)
		if err != nil {
			return false, err
		}
		if kind == wsm.MigrationBreaking {
			return true, nil
		}
	}
	db, err := wsm.OpenJoining(ctx, path, opts...)
	if err != nil {
		return false, err
	}
	return false, db.Close()
}

// successor is the successor's read of the file the incumbent kept writing.
func successor(ctx context.Context, path string, opts []wsm.Option) (err error) {
	db, err := wsm.OpenJoining(ctx, path, opts...)
	if err != nil {
		return err
	}
	defer func() { err = errors.Join(err, db.Close()) }()
	return wsm.ProbeEveryRead(ctx, db)
}
