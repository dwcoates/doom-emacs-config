// Command vendor-holder holds ONE vendor child (the `claude` process a shim
// drives through the agent SDK) so the shim can be replaced by a new build
// without ending the child, its running turn, or its detached work.
//
// IT IS EXTREMELY LIGHTWEIGHT ON PURPOSE, AND MUST STAY SO. It is the one
// process whose own replacement still ends live work: the vendor child is its
// child, so a holder that has to change takes its session down with it. Every
// line here is a line that could make it stale, so it does as little as can
// be done: it speaks no protocol, parses no byte it carries, and knows nothing
// about the SDK, the shim, or the session. Anything that can live in the shim
// lives in the shim, because the shim can be replaced under live work and this
// cannot (agent-shim/vendor-holder/AGENTS.md).
//
// What it does, all of it:
//
//   - It spawns COMMAND with ARGS as its child, the child's stderr appended to
//     the --stderr file, and listens on the --socket path.
//
//   - It copies bytes between the child's stdin/stdout and ONE connected client
//     (the shim), unchanged. A second connection while one is attached is
//     closed at once.
//
//   - With no client attached it stops reading the child's stdout, so the
//     pipe's backpressure stalls the child; nothing is buffered or lost.
//
//   - The client closing its end ends the child's stdin, so the child ends
//     exactly as it would with no holder: a shim that exits or crashes ends its
//     session, as it always has.
//
//   - SIGUSR1 DETACHES the client instead: the holder stops sending it the
//     child's stdout (the client reads to EOF, so it has every byte the holder
//     gave it), keeps copying what the client still writes until the client
//     closes, and leaves the child's stdin open for the next client.
//
//   - A child with no client for --detach-bound (none attached since the
//     start, or since a detach) has its stdin closed, so an abandoned child
//     ends rather than stalls forever.
//
//   - SIGTERM, SIGINT, SIGHUP and SIGQUIT are forwarded to the child.
//
//   - When the child's stdout ends it waits for the child, writes the child's
//     exit to the --exit-file (written before the client's connection closes,
//     so a client that reads EOF finds it), and exits.
//
//     argv: --socket PATH --exit-file PATH --stderr PATH --detach-bound DURATION
//     [--log PATH] -- COMMAND [ARGS...]
//     stdout: the one line `ready <child pid>` once the socket listens and the
//     child runs; nothing else, ever
//     exit 0: the child ended and its exit was written; 1: anything failed;
//     exit 2: the arguments were wrong
package main

import (
	"encoding/json"
	"errors"
	"flag"
	"fmt"
	"io"
	"net"
	"os"
	"os/exec"
	"os/signal"
	"path/filepath"
	"syscall"
	"time"

	"agentrepl/logging/recordlog"
)

// runtimeName is the runtime every holder record carries.
const runtimeName = "vendor-holder"

// chunkSize is one read of the child's stdout. Holding one chunk in hand is
// the most the holder ever buffers; the rest stays in the kernel's pipe.
const chunkSize = 64 * 1024

// config is the holder's arguments.
type config struct {
	socket      string
	exitFile    string
	stderr      string
	detachBound time.Duration
	argv        []string
}

func main() {
	var cfg config
	flag.StringVar(&cfg.socket, "socket", "", "the unix socket path the shim connects to")
	flag.StringVar(&cfg.exitFile, "exit-file", "", "the file the child's exit is written to")
	flag.StringVar(&cfg.stderr, "stderr", "", "the file the child's stderr is appended to")
	flag.DurationVar(&cfg.detachBound, "detach-bound", 0, "how long a detached child waits for a client before its stdin is closed")
	logPath := flag.String("log", defaultLog(), "log file path")
	flag.Parse()
	cfg.argv = flag.Args()
	log, closeLog, err := recordlog.Open(runtimeName, *logPath, os.Stderr, os.Getenv, time.Now)
	if err != nil {
		fmt.Fprintf(os.Stderr, "vendor-holder: opening the log failed: %v\n", err)
		os.Exit(1)
	}
	signals := make(chan os.Signal, 8)
	signal.Notify(signals, syscall.SIGUSR1, syscall.SIGTERM, syscall.SIGINT, syscall.SIGHUP, syscall.SIGQUIT)
	// A write to a client that went away must be an error the holder handles,
	// never a signal that kills it and the child with it.
	signal.Ignore(syscall.SIGPIPE)
	code := run(cfg, signals, os.Stdout, log)
	_ = closeLog()
	os.Exit(code)
}

// client is the one connection the child's bytes flow to and from.
type client struct {
	conn *net.UnixConn
	// stop asks the pump to stop sending the child's stdout (a detach).
	stop chan struct{}
}

// The holder's events, all handled by run's one loop.
type (
	evConnected struct{ conn *net.UnixConn }
	// evClientClosed: the client's end reached EOF (or failed).
	evClientClosed struct {
		c   *client
		err error
	}
	// evStdoutEnded: the child's stdout reached EOF and every byte was sent on.
	evStdoutEnded struct{}
)

// run is the holder. It answers the process's exit code, and records every
// failure before it returns.
func run(cfg config, signals <-chan os.Signal, ready io.Writer, log *recordlog.Logger) int {
	fields := recordlog.Context{"socket": cfg.socket}
	if cfg.socket == "" || cfg.exitFile == "" || cfg.stderr == "" || cfg.detachBound <= 0 || len(cfg.argv) == 0 {
		log.Error("vendor-holder.run", "the holder was not given a socket, an exit file, a stderr file, a detach bound and a command", recordlog.Context{
			"socket": cfg.socket, "exit_file": cfg.exitFile, "stderr": cfg.stderr, "detach_bound": cfg.detachBound.String(), "argc": len(cfg.argv),
		})
		return 2
	}
	fail := func(message string, err error) int {
		log.Error("vendor-holder.run", "the holder could not start: {step}", recordlog.Context{"socket": cfg.socket, "step": message, "cause": err.Error()})
		return 1
	}
	ln, err := net.ListenUnix("unix", &net.UnixAddr{Name: cfg.socket, Net: "unix"})
	if err != nil {
		return fail("listening on the socket", err)
	}
	defer ln.Close()
	if err := os.Chmod(cfg.socket, 0o600); err != nil {
		return fail("making the socket private", err)
	}
	errFile, err := os.OpenFile(cfg.stderr, os.O_WRONLY|os.O_APPEND|os.O_CREATE, 0o600)
	if err != nil {
		return fail("opening the stderr file", err)
	}
	cmd := exec.Command(cfg.argv[0], cfg.argv[1:]...)
	cmd.Stderr = errFile
	stdin, err := cmd.StdinPipe()
	if err != nil {
		return fail("making the child's stdin", err)
	}
	stdout, err := cmd.StdoutPipe()
	if err != nil {
		return fail("making the child's stdout", err)
	}
	if err := cmd.Start(); err != nil {
		return fail("starting the child", err)
	}
	_ = errFile.Close()
	fields = recordlog.Context{"socket": cfg.socket, "child_pid": cmd.Process.Pid}
	log.Info("vendor-holder.run", "holding the child and listening for its client", fields)
	if _, err := fmt.Fprintf(ready, "ready %d\n", cmd.Process.Pid); err != nil {
		_ = cmd.Process.Kill()
		_ = cmd.Wait()
		return fail("writing the ready line", err)
	}

	// THE CHILD'S STDOUT IS READ ONLY ON DEMAND: a chunk is read, then handed
	// over an unbuffered channel that only an attached client's pump receives
	// from. With no client nothing receives, this goroutine blocks, the pipe
	// fills, and the child stalls on its next write.
	out := make(chan []byte)
	go func() {
		defer close(out)
		for {
			buf := make([]byte, chunkSize)
			n, err := stdout.Read(buf)
			if n > 0 {
				out <- buf[:n]
			}
			if err != nil {
				if !errors.Is(err, io.EOF) {
					log.Error("vendor-holder.stdout", "reading the child's stdout failed", recordlog.Context{"child_pid": cmd.Process.Pid, "cause": err.Error()})
				}
				return
			}
		}
	}()

	events := make(chan any)
	go func() {
		for {
			conn, err := ln.AcceptUnix()
			if err != nil {
				return
			}
			events <- evConnected{conn: conn}
		}
	}()

	// THE HOLDER IS NEVER WITHOUT A CLIENT FOR LONGER THAN THE BOUND: it runs
	// from the start, until the shim that spawned it attaches, and again from
	// every detach.
	var (
		cur         *client
		next        *net.UnixConn
		detaching   bool
		stdinClosed bool
		bound       = time.After(cfg.detachBound)
	)
	closeStdin := func() {
		if stdinClosed {
			return
		}
		stdinClosed = true
		if err := stdin.Close(); err != nil {
			log.Error("vendor-holder.stdin", "closing the child's stdin failed", recordlog.Context{"child_pid": cmd.Process.Pid, "cause": err.Error()})
		}
	}
	attach := func(conn *net.UnixConn) {
		c := &client{conn: conn, stop: make(chan struct{})}
		cur, bound = c, nil
		log.Info("vendor-holder.attach", "a client attached", fields)
		go pump(c, out, events, log)
		go func() {
			_, err := io.Copy(stdin, conn)
			events <- evClientClosed{c: c, err: err}
		}()
	}

	for {
		select {
		case ev := <-events:
			switch ev := ev.(type) {
			case evConnected:
				if detaching && next == nil {
					// THE NEXT CLIENT MAY COME BEFORE THE LAST ONE'S CLOSE IS
					// READ HERE, though it closed first: two sockets keep no
					// order between them. It waits for that close.
					next = ev.conn
					log.Info("vendor-holder.attach", "the next client waits for the detaching one to close", fields)
					continue
				}
				if cur != nil {
					// One client at a time is what keeps the child's stdin a
					// single writer's. The shim's replacement attaches only
					// after the old shim detached, so this is a caller's bug.
					log.Error("vendor-holder.attach", "refused a second client while one is attached", fields)
					_ = ev.conn.Close()
					continue
				}
				attach(ev.conn)
			case evClientClosed:
				if ev.c != cur {
					continue
				}
				if ev.err != nil {
					log.Error("vendor-holder.client", "copying the client's bytes to the child failed", recordlog.Context{"child_pid": cmd.Process.Pid, "cause": ev.err.Error()})
				}
				if detaching {
					// THE DETACH IS COMPLETE: every byte the client wrote is
					// in the child's stdin, which stays open for the next.
					cur, detaching = nil, false
					bound = time.After(cfg.detachBound)
					log.Info("vendor-holder.detach", "the client detached; the child waits for the next client", fields)
					if next != nil {
						attach(next)
						next = nil
					}
					continue
				}
				// THE CLIENT ENDED ITS SESSION (or died): end the child's stdin,
				// exactly as the child's own stdin would have ended without a
				// holder. Its remaining stdout still goes to the client.
				log.Info("vendor-holder.client", "the client closed its end; ending the child's stdin", fields)
				closeStdin()
			case evStdoutEnded:
				return finish(cmd, cfg.exitFile, cur, log)
			}
		case sig := <-signals:
			if sig != syscall.SIGUSR1 {
				if err := cmd.Process.Signal(sig); err != nil {
					log.Error("vendor-holder.signal", "forwarding {signal} to the child failed", recordlog.Context{"signal": sig.String(), "child_pid": cmd.Process.Pid, "cause": err.Error()})
				} else {
					log.Info("vendor-holder.signal", "forwarded {signal} to the child", recordlog.Context{"signal": sig.String(), "child_pid": cmd.Process.Pid})
				}
				continue
			}
			if cur == nil || detaching {
				log.Error("vendor-holder.detach", "a detach was asked with no attached client to detach", recordlog.Context{"child_pid": cmd.Process.Pid, "detaching": detaching})
				continue
			}
			detaching = true
			close(cur.stop)
			log.Info("vendor-holder.detach", "detaching the client: its stdout ends here", fields)
		case <-bound:
			bound = nil
			// AN ABANDONED CHILD ENDS, IT NEVER STALLS FOREVER. Its output from
			// here on has no reader, so it is discarded so the child can exit.
			log.Error("vendor-holder.detach", "no client attached within the detach bound; ending the child's stdin", recordlog.Context{"child_pid": cmd.Process.Pid, "detach_bound": cfg.detachBound.String()})
			closeStdin()
			cur = &client{stop: make(chan struct{})}
			go discard(out, events)
		}
	}
}

// pump sends the child's stdout to C until the child's stdout ends or C is
// detached. A write that fails (the client went away) discards the rest, so
// the child is never stalled by a reader that is gone, unless C was being
// detached: then the child is kept for the next client and only the chunk in
// hand is lost, loudly.
func pump(c *client, out <-chan []byte, events chan<- any, log *recordlog.Logger) {
	for {
		// A detach wins over a chunk that is also ready, so the cut comes as
		// soon as it is asked.
		select {
		case <-c.stop:
			endDetached(c, log)
			return
		default:
		}
		select {
		case <-c.stop:
			endDetached(c, log)
			return
		case chunk, ok := <-out:
			if !ok {
				events <- evStdoutEnded{}
				return
			}
			if _, err := c.conn.Write(chunk); err != nil {
				select {
				case <-c.stop:
					log.Error("vendor-holder.detach", "the detaching client went away before reading its last bytes", recordlog.Context{"lost_bytes": len(chunk), "cause": err.Error()})
					return
				default:
				}
				log.Error("vendor-holder.client", "the client stopped reading the child's stdout; the rest is discarded", recordlog.Context{"lost_bytes": len(chunk), "cause": err.Error()})
				discard(out, events)
				return
			}
		}
	}
}

// endDetached ends a detached client's stdout, so the client reads to EOF.
func endDetached(c *client, log *recordlog.Logger) {
	if err := c.conn.CloseWrite(); err != nil {
		log.Error("vendor-holder.detach", "ending the detached client's stdout failed", recordlog.Context{"cause": err.Error()})
	}
}

// discard drains the child's stdout to nowhere until it ends.
func discard(out <-chan []byte, events chan<- any) {
	for range out {
	}
	events <- evStdoutEnded{}
}

// exitRecord is the --exit-file's one JSON object: the child's exit code, or
// the number of the signal that ended it.
type exitRecord struct {
	Code   *int `json:"code,omitempty"`
	Signal *int `json:"signal,omitempty"`
}

// finish waits for the child, writes its exit, closes the client and answers
// the holder's exit code.
func finish(cmd *exec.Cmd, exitFile string, cur *client, log *recordlog.Logger) int {
	err := cmd.Wait()
	var rec exitRecord
	var exitErr *exec.ExitError
	switch {
	case err == nil || errors.As(err, &exitErr):
		status := cmd.ProcessState.Sys().(syscall.WaitStatus)
		if status.Signaled() {
			n := int(status.Signal())
			rec.Signal = &n
		} else {
			n := status.ExitStatus()
			rec.Code = &n
		}
	default:
		log.Error("vendor-holder.exit", "waiting for the child failed", recordlog.Context{"child_pid": cmd.Process.Pid, "cause": err.Error()})
		return 1
	}
	raw, _ := json.Marshal(rec)
	if err := writeAtomically(exitFile, raw); err != nil {
		log.Error("vendor-holder.exit", "writing the child's exit failed", recordlog.Context{"child_pid": cmd.Process.Pid, "exit_file": exitFile, "cause": err.Error()})
		return 1
	}
	log.Info("vendor-holder.exit", "the child exited; its exit is written", recordlog.Context{"child_pid": cmd.Process.Pid, "exit": string(raw)})
	if cur != nil && cur.conn != nil {
		_ = cur.conn.Close()
	}
	return 0
}

// writeAtomically writes DATA to PATH through a sibling and a rename, so a
// reader finds the whole file or none.
func writeAtomically(path string, data []byte) error {
	tmp := path + ".tmp"
	if err := os.WriteFile(tmp, data, 0o600); err != nil {
		return err
	}
	return os.Rename(tmp, path)
}

func defaultLog() string {
	if d := os.Getenv("XDG_CACHE_HOME"); d != "" {
		return filepath.Join(d, "agent-repl", "log", "vendor-holder.log")
	}
	home, _ := os.UserHomeDir()
	return filepath.Join(home, ".cache", "agent-repl", "log", "vendor-holder.log")
}
