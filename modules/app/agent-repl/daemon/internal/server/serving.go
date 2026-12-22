package server

import (
	"context"
	"fmt"
	"net"
	"net/http"
	"runtime/debug"
	"sort"
	"strings"
	"sync"
	"time"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	resourcemanagerv1 "agentrepl/proto/resourcemanager/v1"
	watcherv1 "agentrepl/proto/watcher/v1"

	"golang.org/x/net/http2"
	"golang.org/x/net/http2/h2c"
	"google.golang.org/protobuf/reflect/protoreflect"

	"agent-repld/internal/ctxend"
	"agent-repld/internal/dlog"
	"agent-repld/internal/inflight"
	"agent-repld/internal/publish"
)

// RequestGate is what an orderly exit waits on before it stops serving: the
// calls that are still being answered, and every stream's end on the socket.
type RequestGate interface {
	// AwaitQuiet waits, bounded, for every in-flight call's handler to return
	// and reports how many were still running when the bound expired.
	AwaitQuiet(bound time.Duration) int
	// Listener wraps the listener this handler serves, so every h2 stream
	// counts until its end is on the socket (WriteBarrier).
	Listener(inner net.Listener) net.Listener
	// AwaitPushesSent waits, up to deadline, until every push enqueued for a
	// standing stream has been sent on it (publish.StreamPushes), and reports
	// whether it was. It covers the daemon's last words: a push sent before
	// its stream ends is written before the stream's end frame.
	AwaitPushesSent(deadline time.Time) bool
	// EndStreams runs end, which ends every standing stream the daemon
	// serves.
	EndStreams(deadline time.Time, end func())
	// AwaitStreamsEnded waits, up to deadline, for every standing stream's
	// handler to return AND every h2 stream's end -- each answer's and each
	// end frame -- to be on the socket, and reports how many were not.
	AwaitStreamsEnded(deadline time.Time) int
	// GoAway refuses every new stream: it sends every h2 connection its
	// GOAWAY and waits, up to deadline, until each is on the socket, and
	// reports how many connections were not. The listener must have stopped
	// accepting first.
	GoAway(deadline time.Time) int
}

// Serving is the daemon's one serving handler: h2c over the loopback listener,
// with the in-flight calls counted so an orderly exit can wait for them.
//
// THE COUNT EXISTS BECAUSE net/http's OWN GRACE CANNOT SEE THESE CALLS, and
// that is not a subtlety — it is the whole of the daemon's graceful shutdown
// being inoperative for the only transport its clients use. `h2c.NewHandler`
// serves a prior-knowledge h2c connection by HIJACKING it, and net/http's
// `Server.Shutdown` "does not attempt to close nor wait for hijacked
// connections": every h2 stream on that connection is invisible to it, so
// `Shutdown` returns at once and the process tears down over calls it is still
// answering.
//
// Measured, in the e2e sandbox: an `UpdateShutdownSchedule{now}` handler
// recorded "applied the shutdown schedule" and the serving lifetime had ended
// every open stream 211 microseconds later, so Emacs read `unexpected EOF`
// from a stop the daemon had in fact performed.
//
// THE STANDING STREAMS ARE NOT COUNTED AS CALLS. A `Watch*` handler returns
// only when its client goes away, so counting one in AwaitQuiet would make the
// exit spend its whole grace on every stop and would bound nothing. They are
// counted APART (streams), and the exit ENDS them itself -- EndStreams, then
// AwaitStreamsEnded -- so every client reads its stream's end frame rather
// than a connection cut under it.
//
// A STREAM IS EITHER ANSWERED OR NEVER ADMITTED. A client keeps calling on a
// connection it already holds while the exit runs, so a call can reach the
// daemon after every wait above has ended; admitted, it would be cut by the
// process exit. GoAway ends admission itself: every h2 connection gets its
// GOAWAY, after which the server discards every new stream unprocessed and
// the client knows to open it anew, so the streams admitted before it are a
// closed set the exit's last wait sees whole.
//
// A HANDLER RETURNING IS NOT ITS ANSWER LEAVING. The counts here come down
// when handlers return; what the sockets have written is the barrier's
// (WriteBarrier), which the exit's last wait reads.
//
// Regression, 2026-09-27: the exit let `http.Server.Shutdown` "close" the
// standing streams, which on a hijacked h2c connection closes nothing, and the
// server's own close ran as a deferred call the process exit raced. Emacs read
// `WatchHostWorkspace: producer closed without an end frame` for every
// workspace still watched, and the same on its roster stream.
type Serving struct {
	handler http.Handler
	log     dlog.Logger
	// barrier knows which h2 streams' ends are on the socket, because a
	// handler returning is not its answer leaving. See WriteBarrier.
	barrier WriteBarrier
	// pushes counts the values on their way to a standing stream
	// (publish.StreamPushes in the daemon).
	pushes *inflight.Tracker
	// goAwaySender is never served: its Shutdown is the one exported way to
	// make the h2 server write a GOAWAY on every connection it holds, the
	// hook http2.ConfigureServer registers on it. See sendGoAway.
	goAwaySender *http.Server
	// startGoAway starts goAwaySender's GOAWAY: its Shutdown, and a test's
	// failing stand-in, so the failure's record is pinned.
	startGoAway func(context.Context) error

	mu sync.Mutex
	// answering holds the calls in flight: each one's procedure, its peer
	// and when it was admitted, so an exit that gives up on one names it.
	answering map[*answeringCall]struct{}
	// quiet is closed when the count reaches zero. It exists only while
	// somebody is waiting, so an ordinary call pays one comparison.
	quiet chan struct{}
	// awaitingQuiet is nil outside tests. A test sets it to learn that
	// AwaitQuiet has registered its wait on quiet, which no other event shows.
	awaitingQuiet func()
	// streams counts the standing streams whose handler has not returned.
	streams int
	// streamPaths counts the same streams by procedure path, so an exit that
	// leaves some open names which (`daemon.server.await_streams_ended`).
	streamPaths map[string]int
	// streamsGone is closed when streams reaches zero, only while somebody is
	// waiting.
	streamsGone chan struct{}
}

// Listener wraps the listener this handler serves, so every h2 stream counts
// until its end is on the socket and not merely produced.
func (s *Serving) Listener(inner net.Listener) net.Listener {
	return s.barrier.Listener(inner)
}

// H2C wraps the Connect handler so ONE loopback listener serves both HTTP/1.1
// and cleartext HTTP/2. The daemon binds one listener and serves the rpcs and
// the webapp assets on one origin, which is what makes the webview URL and the
// Connect endpoint the same host.
//
// The counting sits INSIDE the h2c handler, because outside it there is only
// the single hijacked connection to see and never the streams carried on it.
func H2C(h http.Handler, log dlog.Logger) *Serving {
	s := &Serving{log: log, pushes: publish.StreamPushes, goAwaySender: &http.Server{}}
	h2 := &http2.Server{}
	// CONFIGURED SO ITS CONNECTIONS ARE HELD: an h2 server that was never
	// configured keeps no set of the connections it serves, and so has none
	// to send a GOAWAY (GoAway).
	if err := http2.ConfigureServer(s.goAwaySender, h2); err != nil {
		panic(fmt.Sprintf("server: configuring the h2 server for its GOAWAY: %v", err))
	}
	s.startGoAway = s.goAwaySender.Shutdown
	s.handler = h2c.NewHandler(s.counted(s.recordingPanics(h)), h2)
	return s
}

// GoAway refuses every new stream on every h2 connection and waits, up to
// deadline, until each connection's GOAWAY is on the socket, saying so loudly
// when the deadline passes first: a stream those connections admit after it
// is cut by the exit rather than answered or refused.
func (s *Serving) GoAway(deadline time.Time) int {
	left := s.barrier.GoAway(s.sendGoAway, deadline)
	if left > 0 && s.log != nil {
		s.log.Error("daemon.server.go_away",
			"the exit's deadline passed with connections whose GOAWAY never reached the socket; a call they admit from here is cut by the exit",
			dlog.Context{"connections": left, "remote": s.barrier.Owing(), "deadline": deadline.Format(time.RFC3339Nano)})
	}
	return left
}

// sendGoAway makes the h2 server write a GOAWAY on every connection it holds.
// It returns at once; the frames are written by each connection's own serve
// loop, which the barrier reads.
func (s *Serving) sendGoAway() {
	if s.log != nil {
		s.log.Info("daemon.server.go_away", "refusing every new stream: a GOAWAY is sent on every h2 connection", nil)
	}
	if err := s.startGoAway(context.Background()); err != nil {
		if s.log == nil {
			panic(fmt.Sprintf("server: the h2 server's GOAWAY could not be started, and there is no logger to say so: %v", err))
		}
		s.log.Error("daemon.server.go_away", "the h2 server's GOAWAY could not be started; its connections keep admitting calls the exit will cut",
			dlog.Context{"cause": err.Error()})
	}
}

// ServeHTTP serves one request through the h2c handler.
//
// THE h2c UPGRADE IS REFUSED: it is the one way an HTTP/1.1 connection turns
// into h2 after its first bytes, which WriteBarrier reads to know a
// connection's protocol, so an upgraded connection's streams would be
// uncounted and an exit would cut them. Every client of this daemon dials h2
// with prior knowledge; one that asks to upgrade is refused loudly.
func (s *Serving) ServeHTTP(w http.ResponseWriter, r *http.Request) {
	if strings.EqualFold(r.Header.Get("Upgrade"), "h2c") {
		if s.log != nil {
			s.log.Error("daemon.server.h2c_upgrade_refused",
				"a client asked to upgrade HTTP/1.1 to h2c, which this daemon refuses: dial h2 with prior knowledge",
				dlog.Context{"path": r.URL.Path, "remote": r.RemoteAddr, "user_agent": r.UserAgent()})
		}
		http.Error(w, "h2c upgrade is not served; dial h2 with prior knowledge", http.StatusBadRequest)
		return
	}
	s.handler.ServeHTTP(w, r)
}

// counted counts one call for as long as its handler runs: a standing stream
// apart from the other calls (streams), so the exit can end the one and wait
// for the other. What leaves the socket after a handler returns is the
// barrier's (WriteBarrier).
func (s *Serving) counted(inner http.Handler) http.Handler {
	return http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		if standingStreamPaths[r.URL.Path] {
			s.enterStream(r.URL.Path)
			defer s.leaveStream(r.URL.Path)
			inner.ServeHTTP(w, r)
			return
		}
		call := s.enter(r)
		defer s.leave(call)
		inner.ServeHTTP(w, r)
	})
}

// recordingPanics records a handler's panic on the daemon's log, with the call
// and the stack, and panics again with the original value: a panic is an
// invariant violation, and net/http's own recovery, which resets the call,
// prints it to stderr alone (2026-12-21, FindWorkspaces). http.ErrAbortHandler
// is net/http's deliberate abort of a response and is not recorded. A nil log
// records nothing.
func (s *Serving) recordingPanics(inner http.Handler) http.Handler {
	return http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		defer func() {
			panicked := recover()
			if panicked == nil {
				return
			}
			if s.log != nil && panicked != http.ErrAbortHandler {
				s.log.Error("daemon.server.handler_panic", "a request's handler panicked: the call is cut, unanswered",
					dlog.Context{"path": r.URL.Path, "remote": r.RemoteAddr, "panic": fmt.Sprint(panicked), "stack": string(debug.Stack())})
			}
			panic(panicked)
		}()
		inner.ServeHTTP(w, r)
	})
}

// answeringCall is one call in flight: what an exit that gives up on it
// names, so the record alone says which procedure and which client it cut.
type answeringCall struct {
	path   string
	remote string
	began  time.Time
}

func (s *Serving) enter(r *http.Request) *answeringCall {
	call := &answeringCall{path: r.URL.Path, remote: r.RemoteAddr, began: time.Now()}
	s.mu.Lock()
	if s.answering == nil {
		s.answering = map[*answeringCall]struct{}{}
	}
	s.answering[call] = struct{}{}
	s.mu.Unlock()
	return call
}

func (s *Serving) leave(call *answeringCall) {
	s.mu.Lock()
	delete(s.answering, call)
	if len(s.answering) == 0 && s.quiet != nil {
		close(s.quiet)
		s.quiet = nil
	}
	s.mu.Unlock()
}

// AwaitQuiet waits for the calls in flight to be answered, and says so loudly
// when the bound expires with some still running: the exit then ends the
// daemon's lifetime under them, and a caller whose call has not answered by
// the streams' end reads a cut connection rather than its answer.
func (s *Serving) AwaitQuiet(bound time.Duration) int {
	s.mu.Lock()
	if len(s.answering) == 0 {
		s.mu.Unlock()
		return 0
	}
	if s.quiet == nil {
		s.quiet = make(chan struct{})
	}
	quiet := s.quiet
	s.mu.Unlock()
	if s.awaitingQuiet != nil {
		s.awaitingQuiet()
	}

	timer := time.NewTimer(bound)
	defer timer.Stop()
	select {
	case <-quiet:
		return 0
	case <-timer.C:
		s.mu.Lock()
		left, calls := len(s.answering), s.answeringCallsLocked()
		s.mu.Unlock()
		if s.log != nil {
			s.log.Warn("daemon.server.await_quiet", "the exit's grace expired with calls still being answered; the exit ends the daemon's lifetime under them, and a call not answered by the streams' end is cut",
				dlog.Context{"in_flight": left, "calls": calls, "bound_ms": bound.Milliseconds()})
		}
		return left
	}
}

func (s *Serving) enterStream(path string) {
	s.mu.Lock()
	s.streams++
	if s.streamPaths == nil {
		s.streamPaths = map[string]int{}
	}
	s.streamPaths[path]++
	s.mu.Unlock()
}

func (s *Serving) leaveStream(path string) {
	s.mu.Lock()
	s.streams--
	if s.streamPaths[path]--; s.streamPaths[path] == 0 {
		delete(s.streamPaths, path)
	}
	if s.streams == 0 && s.streamsGone != nil {
		close(s.streamsGone)
		s.streamsGone = nil
	}
	s.mu.Unlock()
}

// EndStreams runs end, which ends every standing stream, recording what was
// open.
func (s *Serving) EndStreams(deadline time.Time, end func()) {
	s.mu.Lock()
	open, paths := s.streams, s.openStreamPathsLocked()
	s.mu.Unlock()
	if s.log != nil {
		s.log.Info("daemon.server.end_streams", "ending every standing stream with its end frame", dlog.Context{"open": open, "paths": paths})
	}
	end()
}

// AwaitStreamsEnded waits for every standing stream's handler to return and
// then for every h2 stream's end to be on the socket, and says so loudly when
// the exit's deadline passes first: those clients will read a cut connection
// instead of their answer or end frame.
func (s *Serving) AwaitStreamsEnded(deadline time.Time) int {
	if left := s.awaitStreamHandlers(deadline); left > 0 {
		return left
	}
	left := s.barrier.AwaitStreamsWritten(deadline)
	if left > 0 && s.log != nil {
		_, byConn := s.barrier.Open()
		s.mu.Lock()
		unanswered := s.answeringCallsLocked()
		s.mu.Unlock()
		s.log.Error("daemon.server.streams_unwritten",
			"the exit's deadline passed with streams whose end never reached the socket; their clients will read a cut connection rather than an answer or an end frame",
			dlog.Context{"open": left, "by_connection": byConn, "unanswered": unanswered, "deadline": deadline.Format(time.RFC3339Nano)})
	}
	return left
}

// awaitStreamHandlers waits for every standing stream's handler to return,
// and says so loudly when deadline passes first.
func (s *Serving) awaitStreamHandlers(deadline time.Time) int {
	s.mu.Lock()
	if s.streams == 0 {
		s.mu.Unlock()
		return 0
	}
	if s.streamsGone == nil {
		s.streamsGone = make(chan struct{})
	}
	gone := s.streamsGone
	s.mu.Unlock()

	timer := time.NewTimer(time.Until(deadline))
	defer timer.Stop()
	select {
	case <-gone:
		return 0
	case <-timer.C:
		s.mu.Lock()
		left, paths := s.streams, s.openStreamPathsLocked()
		s.mu.Unlock()
		if s.log != nil {
			s.log.Error("daemon.server.await_streams_ended", "the exit's deadline passed with standing streams still open; their clients will read a cut connection rather than an end frame",
				dlog.Context{"open": left, "paths": paths, "deadline": deadline.Format(time.RFC3339Nano)})
		}
		return left
	}
}

// openStreamPathsLocked answers the open standing streams as "path=count"
// entries, sorted, for a record. s.mu is held.
func (s *Serving) openStreamPathsLocked() []string {
	paths := make([]string, 0, len(s.streamPaths))
	for path, n := range s.streamPaths {
		paths = append(paths, fmt.Sprintf("%s=%d", path, n))
	}
	sort.Strings(paths)
	return paths
}

// answeringCallsLocked answers the calls in flight as "path from remote for
// Nms" entries, sorted, for a record: a count alone left the exits that cut
// a call from 2026-11-29 on with no way to tell which procedure it was.
// s.mu is held.
func (s *Serving) answeringCallsLocked() []string {
	now := time.Now()
	calls := make([]string, 0, len(s.answering))
	for call := range s.answering {
		calls = append(calls, fmt.Sprintf("%s from %s for %dms", call.path, call.remote, now.Sub(call.began).Milliseconds()))
	}
	sort.Strings(calls)
	return calls
}

// AwaitPushesSent waits for every push enqueued for a standing stream to
// have been sent on it, so the exit does not end the streams over the
// daemon's own last push.
//
// THE COUNTED CALLS ARE NOT THE WHOLE OF WHAT IS OWED. `counted` skips
// standingStreamPaths deliberately, so `AwaitQuiet` reports zero in flight
// while a `DaemonShutdownAnnounced` the drain pushed a moment earlier is still
// on its way onto every WatchDaemon stream. Each push is counted from its
// enqueue until its stream sent it (publish.StreamPushes); a sent push is
// ahead of its stream's end frame, which AwaitStreamsEnded waits onto the
// socket.
func (s *Serving) AwaitPushesSent(deadline time.Time) bool {
	ctx, cancel := context.WithDeadline(context.Background(), deadline)
	defer cancel()
	err := s.pushes.AwaitIdle(ctx)
	if err == nil {
		return true
	}
	if s.log != nil {
		s.log.Warn("daemon.server.await_pushes_sent",
			"the exit's deadline passed with pushes not yet sent on their streams; the streams are ended over them",
			dlog.Context{"pending": s.pushes.InFlight(), "sites": s.pushes.InFlightSites(), "cause": err.Error()})
	}
	return false
}

// standingStreamPaths are the procedure paths whose handler does not return
// until its client goes away.
//
// DERIVED FROM THE SERVICE DESCRIPTORS, never listed by hand: a streaming verb
// added to a proto is excluded here on the day it lands, and a list that had
// drifted would make every orderly exit wait out its whole grace on a stream
// that was never going to end.
var standingStreamPaths = serverStreamPaths()

// servedServices are every Connect service the daemon's mux serves: its own,
// and the host services its auxiliary services dial it on. mountService
// refuses to mount any other, so a service mounted on the daemon is always one
// whose streams the exit counts and ends.
//
// Regression, 2026-12-03: the set was read from agentrepl.v1 alone, so the
// Watcher's standing watcher.v1.WatcherHost/WatchHotspot was counted as a call
// still being answered, and every handover exit cut it.
var servedServices = []protoreflect.ServiceDescriptor{
	agentreplv1.File_agentrepl_v1_service_proto.Services().ByName("AgentRepl"),
	watcherv1.File_watcher_v1_service_proto.Services().ByName("WatcherHost"),
	resourcemanagerv1.File_resourcemanager_v1_service_proto.Services().ByName("ResourceManagerHost"),
}

func serverStreamPaths() map[string]bool {
	out := map[string]bool{}
	for _, service := range servedServices {
		methods := service.Methods()
		for j := 0; j < methods.Len(); j++ {
			method := methods.Get(j)
			if !method.IsStreamingServer() && !method.IsStreamingClient() {
				continue
			}
			out["/"+string(service.FullName())+"/"+string(method.Name())] = true
		}
	}
	return out
}

// mountService mounts a Connect service's handler on MUX at PATH, which must
// be one of servedServices': a service mounted outside that set would have
// its standing streams counted as calls and cut by every exit, so the mount
// panics instead.
func mountService(mux *http.ServeMux, path string, handler http.Handler) {
	for _, service := range servedServices {
		if path == "/"+string(service.FullName())+"/" {
			mux.Handle(path, handler)
			return
		}
	}
	panic(fmt.Sprintf("server: %s is not one of servedServices, so the exit would neither count nor end its streams", path))
}

// endsWithLife serves HANDLER with each standing stream's request context
// ended by LIFE too, so a host service's stream, which ends only when its
// context does, ends with the surface's lifetime (server.Close) and its
// client reads the stream's end rather than a cut connection. Every other
// call keeps its own context: the exit waits for those, and never ends them.
func endsWithLife(life context.Context, handler http.Handler) http.Handler {
	return http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		if !standingStreamPaths[r.URL.Path] {
			handler.ServeHTTP(w, r)
			return
		}
		ctx, release := ctxend.WithLife(r.Context(), life)
		defer release()
		handler.ServeHTTP(w, r.WithContext(ctx))
	})
}
