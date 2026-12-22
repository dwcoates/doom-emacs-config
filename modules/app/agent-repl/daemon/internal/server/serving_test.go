package server

import (
	"agent-repld/internal/dlog"
	"agent-repld/internal/inflight"
	"agent-repld/internal/server/servertest"
	"context"
	"errors"
	"io"
	"net"
	"net/http"
	"net/http/httptest"
	neturl "net/url"
	"reflect"
	"regexp"
	"strings"
	"sync"
	"sync/atomic"
	"testing"
	"time"

	"agentrepl/proto/watcher/v1/watcherv1connect"
)

// TestAwaitQuietWaitsForACallStillBeingAnswered pins the whole point of the
// gate: an exit that fired while a unary call was in flight must not proceed
// until that call has been answered.
func TestAwaitQuietWaitsForACallStillBeingAnswered(t *testing.T) {
	// Arrange: a handler parked inside one unary call.
	entered := make(chan struct{})
	release := make(chan struct{})
	serving := H2C(http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) {
		close(entered)
		<-release
		w.WriteHeader(http.StatusOK)
	}), nil)
	httpServer := servedThroughTheGate(serving)
	defer httpServer.Close()
	answered := make(chan struct{})
	go func() {
		defer close(answered)
		resp, err := httpServer.Client().Get(httpServer.URL + "/agentrepl.v1.AgentRepl/SelectWorkspace")
		if err == nil {
			_ = resp.Body.Close()
		}
	}()
	<-entered

	// Act: the exit's wait while the call is parked, then once it returned.
	parked := serving.AwaitQuiet(0)
	close(release)
	<-answered
	settled := serving.AwaitQuiet(time.Minute)

	// Assert.
	if parked != 1 || settled != 0 {
		t.Fatalf("AwaitQuiet = (%d parked, %d answered), want (1, 0)", parked, settled)
	}
}

// TestAwaitQuietReportsTheCallsItGaveUpOn pins the loud half: a bound that
// expires answers how many callers are about to read a cut connection.
func TestAwaitQuietReportsTheCallsItGaveUpOn(t *testing.T) {
	// Arrange
	entered := make(chan struct{})
	release := make(chan struct{})
	serving := H2C(http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) {
		close(entered)
		<-release
		w.WriteHeader(http.StatusOK)
	}), nil)
	httpServer := servedThroughTheGate(serving)
	// THE PARKED HANDLER IS RELEASED BEFORE THE SERVER IS CLOSED: httptest's
	// Close waits for every outstanding request, so the reverse order is a
	// deadlock rather than a teardown.
	defer httpServer.Close()
	defer close(release)
	go func() {
		resp, err := httpServer.Client().Get(httpServer.URL + "/agentrepl.v1.AgentRepl/SelectWorkspace")
		if err == nil {
			_ = resp.Body.Close()
		}
	}()
	<-entered

	// Act
	left := serving.AwaitQuiet(0)

	// Assert
	if left != 1 {
		t.Fatalf("AwaitQuiet = %d after its bound expired on one parked call, want 1", left)
	}
}

// parkedCall serves one unary call through the gate whose handler holds until
// release is closed, answering once the handler has entered and a channel
// closed once its caller has read the answer.
func parkedCall(t *testing.T, log dlog.Logger, release <-chan struct{}) (*Serving, <-chan struct{}) {
	t.Helper()
	entered := make(chan struct{})
	serving := H2C(http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) {
		close(entered)
		<-release
		w.WriteHeader(http.StatusOK)
	}), log)
	httpServer := servedThroughTheGate(serving)
	t.Cleanup(httpServer.Close)
	answered := make(chan struct{})
	go func() {
		defer close(answered)
		resp, err := httpServer.Client().Get(httpServer.URL + "/agentrepl.v1.AgentRepl/SelectWorkspace")
		if err == nil {
			_ = resp.Body.Close()
		}
	}()
	<-entered
	return serving, answered
}

// TestAwaitQuietReturnsWhenTheLastCallIsAnsweredInsideItsBound pins the wait's
// own end: a call answered while the exit waits ends the wait at once, with
// nothing left in flight and nothing recorded.
func TestAwaitQuietReturnsWhenTheLastCallIsAnsweredInsideItsBound(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	release := make(chan struct{})
	serving, answered := parkedCall(t, log, release)
	waiting := make(chan struct{})
	serving.awaitingQuiet = func() { close(waiting) }
	left := make(chan int, 1)
	go func() { left <- serving.AwaitQuiet(time.Minute) }()
	<-waiting

	// Act
	close(release)
	got := <-left
	<-answered

	// Assert
	if got != 0 {
		t.Fatalf("AwaitQuiet = %d once the parked call was answered, want 0", got)
	}
	if recs := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: "daemon.server.await_quiet"}); len(recs) != 0 {
		t.Fatalf("await_quiet records = %+v, want none for a wait that ended quiet", recs)
	}
}

// TestAwaitQuietRecordsTheCallsItGaveUpOnAtWarn pins the record the expired
// bound writes: the calls still in flight and the bound, at WARN.
func TestAwaitQuietRecordsTheCallsItGaveUpOnAtWarn(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	release := make(chan struct{})
	serving, _ := parkedCall(t, log, release)
	defer close(release)

	// Act
	left := serving.AwaitQuiet(0)

	// Assert
	recs := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: "daemon.server.await_quiet"})
	if left != 1 || len(recs) != 1 || recs[0].Level != dlog.LevelWarn || recs[0].Context["in_flight"] != 1 {
		t.Fatalf("AwaitQuiet = %d, records %+v, want 1 and one WARN naming one call in flight", left, recs)
	}
}

// answeringCallEntry matches one entry of a record's "calls" or "unanswered":
// the call's procedure, its peer and how long it had been answered.
var answeringCallEntry = regexp.MustCompile(`^/agentrepl\.v1\.AgentRepl/SelectWorkspace from 127\.0\.0\.1:\d+ for \d+ms$`)

// TestAwaitQuietNamesTheCallsItGaveUpOn pins that the expired bound's record
// names each call it gives up on by procedure and peer, so the record alone
// says which call the exit cuts.
func TestAwaitQuietNamesTheCallsItGaveUpOn(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	release := make(chan struct{})
	serving, _ := parkedCall(t, log, release)
	defer close(release)

	// Act
	serving.AwaitQuiet(0)

	// Assert
	recs := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: "daemon.server.await_quiet"})
	if len(recs) != 1 {
		t.Fatalf("await_quiet records = %+v, want one", recs)
	}
	calls, ok := recs[0].Context["calls"].([]string)
	if !ok || len(calls) != 1 || !answeringCallEntry.MatchString(calls[0]) {
		t.Fatalf("calls = %#v, want the one parked call named by procedure, peer and age", recs[0].Context["calls"])
	}
}

// TestAStreamUnwrittenUnderACallStillBeingAnsweredNamesTheCall pins that the
// exit's unwritten-stream record names the call whose handler never returned,
// so its connection is tied to a procedure (2026-12-03T17:41Z handover: one
// stream to 127.0.0.1:58241 cut, its call named nowhere).
func TestAStreamUnwrittenUnderACallStillBeingAnsweredNamesTheCall(t *testing.T) {
	// Arrange: one call parked in its handler, dialed h2c as the daemon's
	// clients dial, so the barrier counts its stream.
	var held writeHold
	release := make(chan struct{})
	t.Cleanup(func() { close(release) })
	entered := make(chan struct{})
	log := dlog.NewTestLogger()
	serving := H2C(http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) {
		close(entered)
		<-release
	}), log)
	url := serveHeld(t, serving, &held, release)
	go func() {
		resp, err := h2cClient().Post(url+"/agentrepl.v1.AgentRepl/SelectWorkspace", "application/proto", nil)
		if err == nil {
			_ = resp.Body.Close()
		}
	}()
	<-entered

	// Act
	left := serving.AwaitStreamsEnded(time.Now())

	// Assert
	recs := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: "daemon.server.streams_unwritten"})
	if left != 1 || len(recs) != 1 {
		t.Fatalf("AwaitStreamsEnded = %d, records %+v, want 1 and one record", left, recs)
	}
	unanswered, ok := recs[0].Context["unanswered"].([]string)
	if !ok || len(unanswered) != 1 || !answeringCallEntry.MatchString(unanswered[0]) {
		t.Fatalf("unanswered = %#v, want the one parked call named by procedure, peer and age", recs[0].Context["unanswered"])
	}
}

// TestAwaitQuietDoesNotWaitForAStandingStream pins the exclusion. A Watch*
// handler returns only when its client goes away, so counting one would spend
// the exit's whole grace on every stop and bound nothing.
func TestAwaitQuietDoesNotWaitForAStandingStream(t *testing.T) {
	// Arrange
	entered := make(chan struct{})
	release := make(chan struct{})
	serving := H2C(http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) {
		close(entered)
		<-release
		w.WriteHeader(http.StatusOK)
	}), nil)
	httpServer := servedThroughTheGate(serving)
	defer httpServer.Close()
	defer close(release)
	go func() {
		resp, err := httpServer.Client().Get(httpServer.URL + "/agentrepl.v1.AgentRepl/WatchDaemon")
		if err == nil {
			_ = resp.Body.Close()
		}
	}()
	<-entered

	// Act, Assert
	if left := serving.AwaitQuiet(time.Minute); left != 0 {
		t.Fatalf("AwaitQuiet = %d while only a standing stream was open, want 0 at once", left)
	}
}

// TestStandingStreamPathsComeFromTheDescriptor pins that the exclusion set is
// derived rather than listed: every server-streaming verb in the service is in
// it, and no unary one is.
func TestStandingStreamPathsComeFromTheDescriptor(t *testing.T) {
	// Arrange, Act
	paths := serverStreamPaths()

	// Assert
	if !paths["/agentrepl.v1.AgentRepl/WatchDaemon"] {
		t.Fatalf("WatchDaemon is not in the standing-stream set: %v", paths)
	}
	if paths["/agentrepl.v1.AgentRepl/SelectWorkspace"] {
		t.Fatal("SelectWorkspace, a unary verb, is in the standing-stream set")
	}
}

// TestStandingStreamPathsCoverEveryServedService pins that the set reads every
// service the daemon serves, not agentrepl.v1 alone: the Watcher's hotspot
// watch counted as a call was cut by every handover exit (2026-12-03).
func TestStandingStreamPathsCoverEveryServedService(t *testing.T) {
	// Arrange, Act
	paths := serverStreamPaths()

	// Assert
	if !paths[watcherv1connect.WatcherHostWatchHotspotProcedure] {
		t.Fatalf("WatchHotspot is not in the standing-stream set: %v", paths)
	}
	if paths[watcherv1connect.WatcherHostSubmitNoticeProcedure] {
		t.Fatal("SubmitNotice, a unary host verb, is in the standing-stream set")
	}
}

// TestMountServiceRefusesAServiceTheExitDoesNotKnow pins mountService's
// two branches: a served service is mounted, and any other path panics, so
// no service's streams escape the exit's count.
func TestMountServiceRefusesAServiceTheExitDoesNotKnow(t *testing.T) {
	tests := []struct {
		name      string
		path      string
		wantPanic bool
	}{
		{"the daemon's own service", "/agentrepl.v1.AgentRepl/", false},
		{"the watcher's host service", "/watcher.v1.WatcherHost/", false},
		{"the resource manager's host service", "/resourcemanager.v1.ResourceManagerHost/", false},
		{"a service not in servedServices", "/watcher.v1.Watcher/", true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			mux := http.NewServeMux()
			var recovered any

			// Act
			func() {
				defer func() { recovered = recover() }()
				mountService(mux, tt.path, http.NotFoundHandler())
			}()

			// Assert
			if (recovered != nil) != tt.wantPanic {
				t.Fatalf("panic = %v, want panic %v", recovered, tt.wantPanic)
			}
		})
	}
}

// TestEndsWithLifeEndsOnlyStandingStreams pins endsWithLife's two branches:
// a standing stream's context ends when the lifetime does, and a unary
// call's context is its own, which the lifetime never ends.
func TestEndsWithLifeEndsOnlyStandingStreams(t *testing.T) {
	tests := []struct {
		name     string
		path     string
		wantDone bool
	}{
		{"a standing stream", watcherv1connect.WatcherHostWatchHotspotProcedure, true},
		{"a unary call", watcherv1connect.WatcherHostSubmitNoticeProcedure, false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			life, end := context.WithCancel(context.Background())
			var done bool
			handler := endsWithLife(life, http.HandlerFunc(func(_ http.ResponseWriter, r *http.Request) {
				end()
				if !tt.wantDone {
					// Nothing ties a unary call's context to the lifetime,
					// so it is read at once.
					done = r.Context().Err() != nil
					return
				}
				// The lifetime ends the stream's context on its own
				// goroutine (context.AfterFunc); the bound guards a hang.
				select {
				case <-r.Context().Done():
					done = true
				case <-time.After(streamReleaseBound):
				}
			}))

			// Act
			handler.ServeHTTP(httptest.NewRecorder(), httptest.NewRequest(http.MethodPost, tt.path, nil))

			// Assert
			if done != tt.wantDone {
				t.Fatalf("request context ended with the lifetime = %v, want %v", done, tt.wantDone)
			}
		})
	}
}

// heldAnswer serves one h2c unary call whose handler writes its answer and
// returns, over a socket whose writes park from then until release is
// closed. It answers once the handler returned, with a channel closed once
// the caller has read the answer.
func heldAnswer(t *testing.T, log dlog.Logger, release chan struct{}) (*Serving, <-chan struct{}) {
	t.Helper()
	var held writeHold
	returned := make(chan struct{})
	serving := H2C(http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) {
		_, _ = io.WriteString(w, "ok")
		held.hold()
		close(returned)
	}), log)
	url := serveHeld(t, serving, &held, release)
	answered := make(chan struct{})
	go func() {
		defer close(answered)
		resp, err := h2cClient().Post(url+"/agentrepl.v1.AgentRepl/SelectWorkspace", "application/proto", nil)
		if err == nil {
			_, _ = io.Copy(io.Discard, resp.Body)
			_ = resp.Body.Close()
		}
	}()
	<-returned
	return serving, answered
}

// TestHeldAnswerKeepsTheAnswerOffTheSocketUntilReleased pins heldAnswer's
// guarantee to its callers: the handler has returned, its call is no longer
// in flight, and its caller reads the answer only once release is closed.
func TestHeldAnswerKeepsTheAnswerOffTheSocketUntilReleased(t *testing.T) {
	// Arrange
	release := make(chan struct{})
	serving, answered := heldAnswer(t, nil, release)

	// Act
	inFlight := serving.AwaitQuiet(time.Minute)
	unwritten := serving.AwaitStreamsEnded(time.Now())
	select {
	case <-answered:
		t.Fatal("the caller read the answer before release was closed")
	default:
	}
	close(release)
	<-answered

	// Assert
	if inFlight != 0 || unwritten != 1 {
		t.Fatalf("(in flight, unwritten) = (%d, %d) before release, want (0, 1)", inFlight, unwritten)
	}
}

// TestAwaitStreamsEndedWaitsForTheAnswerToLeave is the difference this gate
// has twice got wrong: the handler had returned, the exit proceeded, and the
// caller still read a cut connection because the response had not been
// written yet.
//
// IT DRIVES A REAL SOCKET, and it has to: the connection's own writes are
// held, which is the only statement of "the answer has not left" that is not
// a belief about http2's internals.
func TestAwaitStreamsEndedWaitsForTheAnswerToLeave(t *testing.T) {
	// Arrange: one h2c call whose response frames cannot reach the socket
	// until the test lets them.
	release := make(chan struct{})
	serving, answered := heldAnswer(t, nil, release)
	serving.EndStreams(time.Now(), func() {})

	// Act: the wait with the answer parked, then once the socket took it.
	parked := serving.AwaitStreamsEnded(time.Now())
	close(release)
	<-answered
	written := serving.AwaitStreamsEnded(time.Now().Add(time.Minute))

	// Assert.
	if parked != 1 || written != 0 {
		t.Fatalf("AwaitStreamsEnded = (%d parked, %d written), want (1, 0)", parked, written)
	}
}

// TestAnAnswerNotWrittenByTheExitsDeadlineIsRecordedAtError pins the loud
// half: the record says how many streams were left and on which connection.
func TestAnAnswerNotWrittenByTheExitsDeadlineIsRecordedAtError(t *testing.T) {
	// Arrange.
	release := make(chan struct{})
	t.Cleanup(func() { close(release) })
	log := dlog.NewTestLogger()
	serving, _ := heldAnswer(t, log, release)
	deadline := time.Now()

	// Act.
	serving.AwaitStreamsEnded(deadline)

	// Assert.
	got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: "daemon.server.streams_unwritten"})
	if len(got) != 1 || got[0].Level != dlog.LevelError || got[0].Context["open"] != 1 ||
		got[0].Context["deadline"] != deadline.Format(time.RFC3339Nano) {
		t.Fatalf("records = %+v, want one ERROR naming the one unwritten stream and the deadline", got)
	}
}

// TestAStreamUnwrittenAfterItsCallReturnedNamesNoUnansweredCall pins the
// other half: a handler that returned is no call still being answered, so
// an unwritten answer names none.
func TestAStreamUnwrittenAfterItsCallReturnedNamesNoUnansweredCall(t *testing.T) {
	// Arrange.
	release := make(chan struct{})
	t.Cleanup(func() { close(release) })
	log := dlog.NewTestLogger()
	serving, _ := heldAnswer(t, log, release)
	// THE HANDLER'S RETURN IS AWAITED AS A LATCH: its call leaves the
	// count only after the handler returned past `returned`.
	if n := serving.AwaitQuiet(time.Minute); n != 0 {
		t.Fatalf("AwaitQuiet = %d after the handler returned, want 0", n)
	}

	// Act.
	serving.AwaitStreamsEnded(time.Now())

	// Assert.
	got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: "daemon.server.streams_unwritten"})
	if len(got) != 1 {
		t.Fatalf("records = %+v, want one", got)
	}
	if unanswered, ok := got[0].Context["unanswered"].([]string); !ok || len(unanswered) != 0 {
		t.Fatalf("unanswered = %#v, want none once the handler returned", got[0].Context["unanswered"])
	}
}

// TestAnH2cUpgradeIsRefused pins the one way an HTTP/1.1 connection could turn
// into uncounted h2 streams.
func TestAnH2cUpgradeIsRefused(t *testing.T) {
	// Arrange.
	reached := false
	log := dlog.NewTestLogger()
	serving := H2C(http.HandlerFunc(func(http.ResponseWriter, *http.Request) { reached = true }), log)
	req := httptest.NewRequest(http.MethodGet, "/agentrepl.v1.AgentRepl/SelectWorkspace", nil)
	req.Header.Set("Connection", "Upgrade, HTTP2-Settings")
	req.Header.Set("Upgrade", "h2c")
	req.Header.Set("HTTP2-Settings", "")
	rec := httptest.NewRecorder()

	// Act.
	serving.ServeHTTP(rec, req)

	// Assert.
	if rec.Code != http.StatusBadRequest || reached {
		t.Fatalf("upgrade answered %d (handler reached %t), want 400 and no handler", rec.Code, reached)
	}
}

// TestAnH2cUpgradeIsRecordedAtError pins the refusal's record.
func TestAnH2cUpgradeIsRecordedAtError(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	serving := H2C(http.NotFoundHandler(), log)
	req := httptest.NewRequest(http.MethodGet, "/agentrepl.v1.AgentRepl/SelectWorkspace", nil)
	req.Header.Set("Upgrade", "h2c")

	// Act.
	serving.ServeHTTP(httptest.NewRecorder(), req)

	// Assert.
	got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: "daemon.server.h2c_upgrade_refused"})
	if len(got) != 1 || got[0].Level != dlog.LevelError || got[0].Context["path"] != "/agentrepl.v1.AgentRepl/SelectWorkspace" {
		t.Fatalf("records = %+v, want one ERROR naming the path", got)
	}
}

// TestAwaitPushesSentWaitsForAPushNotYetSent pins the exit's wait on the
// daemon's last words: a push counted on its way to a stream holds it.
func TestAwaitPushesSentWaitsForAPushNotYetSent(t *testing.T) {
	// Arrange.
	serving := H2C(http.NotFoundHandler(), dlog.NewTestLogger())
	serving.pushes = &inflight.Tracker{}
	sent := serving.pushes.Begin()

	// Act.
	pending := serving.AwaitPushesSent(time.Now())
	sent()
	settled := serving.AwaitPushesSent(time.Now().Add(time.Minute))

	// Assert.
	if pending || !settled {
		t.Fatalf("AwaitPushesSent = (%t pending, %t sent), want (false, true)", pending, settled)
	}
}

// TestAPushNotSentByTheExitsDeadlineIsRecordedAtWarn pins the record of a
// stream ended over a push.
func TestAPushNotSentByTheExitsDeadlineIsRecordedAtWarn(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	serving := H2C(http.NotFoundHandler(), log)
	serving.pushes = &inflight.Tracker{}
	defer serving.pushes.Begin()()

	// Act.
	serving.AwaitPushesSent(time.Now())

	// Assert.
	got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: "daemon.server.await_pushes_sent"})
	if len(got) != 1 || got[0].Level != dlog.LevelWarn || got[0].Context["pending"] != 1 {
		t.Fatalf("records = %+v, want one WARN naming the one pending push", got)
	}
}

// writeHold is the switch that parks a connection's writes. Taking it waits
// out every write already passing through, so once hold returns no write that
// began before it can still complete: every write the socket takes from then
// on waits for the test's release.
type writeHold struct {
	mu   sync.RWMutex
	held bool
}

// hold parks every write from now on, once the writes in flight have ended.
func (h *writeHold) hold() {
	h.mu.Lock()
	h.held = true
	h.mu.Unlock()
}

// heldWriteListener hands out connections whose writes park until the test
// releases them, standing in for a socket that has not taken the answer yet.
type heldWriteListener struct {
	net.Listener
	held    *writeHold
	release chan struct{}
}

func (l *heldWriteListener) Accept() (net.Conn, error) {
	conn, err := l.Listener.Accept()
	if err != nil {
		return nil, err
	}
	return &heldWriteConn{Conn: conn, held: l.held, release: l.release}, nil
}

type heldWriteConn struct {
	net.Conn
	held    *writeHold
	release chan struct{}
}

func (c *heldWriteConn) Write(p []byte) (int, error) {
	c.held.mu.RLock()
	if c.held.held {
		c.held.mu.RUnlock()
		<-c.release
		return c.Conn.Write(p)
	}
	defer c.held.mu.RUnlock()
	return c.Conn.Write(p)
}

// serveHeld serves SERVING the way run.go serves the real one -- through the
// gate's own listener -- over a socket whose writes park on held, and answers
// its base URL.
func serveHeld(t *testing.T, serving *Serving, held *writeHold, release chan struct{}) string {
	t.Helper()
	tcp, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatalf("listen: %v", err)
	}
	httpServer := &http.Server{Handler: serving}
	go func() {
		_ = httpServer.Serve(serving.Listener(&heldWriteListener{Listener: tcp, held: held, release: release}))
	}()
	t.Cleanup(func() { _ = httpServer.Close() })
	return "http://" + tcp.Addr().String()
}

// servedThroughTheGate starts a test server the way run.go serves the real one:
// through the gate's OWN listener. A test that served the bare listener would
// be testing a gate the daemon does not run.
func servedThroughTheGate(serving *Serving) *httptest.Server {
	httpServer := httptest.NewUnstartedServer(serving)
	httpServer.Listener = serving.Listener(httpServer.Listener)
	httpServer.Start()
	return httpServer
}

// standingStreamServing serves one standing stream whose handler flushes its
// headers and then holds until ended is closed, through a listener whose
// writes park once the handler has returned, until release is closed.
func standingStreamServing(t *testing.T, ended <-chan struct{}, held *writeHold, release chan struct{}) (*Serving, string) {
	t.Helper()
	return standingStreamServingLogged(t, ended, held, release, nil)
}

// standingStreamServingLogged is standingStreamServing recording into log.
func standingStreamServingLogged(t *testing.T, ended <-chan struct{}, held *writeHold, release chan struct{}, log dlog.Logger) (*Serving, string) {
	t.Helper()
	serving := H2C(http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) {
		w.WriteHeader(http.StatusOK)
		w.(http.Flusher).Flush()
		<-ended
		held.hold()
	}), log)
	return serving, serveHeld(t, serving, held, release) + "/agentrepl.v1.AgentRepl/WatchDaemon"
}

// openStream opens the standing stream and answers once its headers arrived,
// so the stream is counted before the test acts.
func openStream(t *testing.T, url string) {
	t.Helper()
	opened := make(chan struct{})
	go func() {
		resp, err := h2cClient().Get(url)
		close(opened)
		if err == nil {
			_, _ = io.Copy(io.Discard, resp.Body)
			_ = resp.Body.Close()
		}
	}()
	<-opened
}

// TestAwaitStreamsEndedWaitsForTheEndFrameToLeave pins that the exit's stream
// wait is a statement about the SOCKET: a standing stream the exit ended has
// returned from its handler before its end frame is written, and the wait
// holds until the socket has taken it.
func TestAwaitStreamsEndedWaitsForTheEndFrameToLeave(t *testing.T) {
	// Arrange.
	var held writeHold
	ended, release := make(chan struct{}), make(chan struct{})
	serving, url := standingStreamServing(t, ended, &held, release)
	openStream(t, url)
	serving.EndStreams(time.Now().Add(time.Minute), func() { close(ended) })
	if left := serving.awaitStreamHandlers(time.Now().Add(time.Minute)); left != 0 {
		t.Fatalf("the ended stream's handler never returned: %d left", left)
	}

	// Act: the wait with the end frame parked, then once the socket took it.
	parked := serving.AwaitStreamsEnded(time.Now())
	close(release)
	written := serving.AwaitStreamsEnded(time.Now().Add(time.Minute))

	// Assert.
	if parked != 1 || written != 0 {
		t.Fatalf("AwaitStreamsEnded = (%d parked, %d written), want (1, 0)", parked, written)
	}
}

// TestAwaitStreamsEndedReportsTheStreamsStillOpen pins the loud half: a stream
// that did not end by the deadline is answered, because its client will read
// a cut connection rather than an end frame.
func TestAwaitStreamsEndedReportsTheStreamsStillOpen(t *testing.T) {
	// Arrange.
	var held writeHold
	ended, release := make(chan struct{}), make(chan struct{})
	t.Cleanup(func() { close(ended); close(release) })
	serving, url := standingStreamServing(t, ended, &held, release)
	openStream(t, url)

	// Act.
	deadline := time.Now()
	serving.EndStreams(deadline, func() {})
	left := serving.AwaitStreamsEnded(deadline)

	// Assert.
	if left != 1 {
		t.Fatalf("AwaitStreamsEnded = %d, want the one stream that never ended", left)
	}
}

// TestAStreamStillOpenAtTheExitsDeadlineIsRecordedAtError pins the loud half
// of the exit's one deadline: the record names how many streams were left
// open and the deadline that passed.
func TestAStreamStillOpenAtTheExitsDeadlineIsRecordedAtError(t *testing.T) {
	// Arrange.
	var held writeHold
	ended, release := make(chan struct{}), make(chan struct{})
	t.Cleanup(func() { close(ended); close(release) })
	log := dlog.NewTestLogger()
	serving, url := standingStreamServingLogged(t, ended, &held, release, log)
	openStream(t, url)
	deadline := time.Now()

	// Act.
	serving.EndStreams(deadline, func() {})
	serving.AwaitStreamsEnded(deadline)

	// Assert.
	got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: "daemon.server.await_streams_ended"})
	if len(got) != 1 || got[0].Level != dlog.LevelError || got[0].Context["open"] != 1 ||
		got[0].Context["deadline"] != deadline.Format(time.RFC3339Nano) {
		t.Fatalf("records = %+v, want one ERROR naming the one open stream and the deadline", got)
	}
}

// TestTheExitsStreamRecordsNameEachOpenStreamByItsPath pins what makes an
// overrun diagnosable: both the exit's start and its overrun name the
// standing streams still open, by procedure path.
func TestTheExitsStreamRecordsNameEachOpenStreamByItsPath(t *testing.T) {
	tests := []struct {
		name      string
		operation string
	}{
		{name: "the exit's start", operation: "daemon.server.end_streams"},
		{name: "the exit's overrun", operation: "daemon.server.await_streams_ended"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			var held writeHold
			ended, release := make(chan struct{}), make(chan struct{})
			t.Cleanup(func() { close(ended); close(release) })
			log := dlog.NewTestLogger()
			serving, streamURL := standingStreamServingLogged(t, ended, &held, release, log)
			openStream(t, streamURL)
			parsed, err := neturl.Parse(streamURL)
			if err != nil {
				t.Fatal(err)
			}
			deadline := time.Now()

			// Act.
			serving.EndStreams(deadline, func() {})
			serving.AwaitStreamsEnded(deadline)

			// Assert.
			want := []string{parsed.Path + "=1"}
			var got []any
			for _, r := range log.Records() {
				if r.Operation == tt.operation {
					got = append(got, r.Context["paths"])
				}
			}
			if len(got) != 1 || !reflect.DeepEqual(got[0], want) {
				t.Fatalf("%s paths = %v, want one record naming %v", tt.operation, got, want)
			}
		})
	}
}

// TestAnEndFrameWrittenBeforeTheDeadlineRecordsNothing pins the quiet half:
// an exit whose streams end within the deadline records no error.
func TestAnEndFrameWrittenBeforeTheDeadlineRecordsNothing(t *testing.T) {
	// Arrange.
	var held writeHold
	ended, release := make(chan struct{}), make(chan struct{})
	log := dlog.NewTestLogger()
	serving, url := standingStreamServingLogged(t, ended, &held, release, log)
	openStream(t, url)
	deadline := time.Now().Add(time.Minute)

	// Act.
	serving.EndStreams(deadline, func() { close(ended) })
	close(release)
	left := serving.AwaitStreamsEnded(deadline)

	// Assert.
	if left != 0 {
		t.Fatalf("AwaitStreamsEnded = %d, want 0", left)
	}
	for _, r := range log.Records() {
		if r.Level == dlog.LevelError {
			t.Fatalf("records = %+v, want no error", log.Records())
		}
	}
}

// TestAwaitStreamsEndedWithNoStreamSettlesAtOnce pins that a daemon nothing
// watches has no end frame to wait for.
func TestAwaitStreamsEndedWithNoStreamSettlesAtOnce(t *testing.T) {
	// Arrange.
	serving := H2C(http.NotFoundHandler(), nil)

	// Act.
	serving.EndStreams(time.Now(), func() {})
	left := serving.AwaitStreamsEnded(time.Now())

	// Assert.
	if left != 0 {
		t.Fatalf("AwaitStreamsEnded = %d with no stream open, want 0", left)
	}
}

// goAwayServing serves a handler that answers every call at once and counts
// the calls it was given, through the gate's own listener, and answers its
// address. Every accepted connection is reported on accepted.
func goAwayServing(t *testing.T, log dlog.Logger) (serving *Serving, addr string, calls *atomic.Int32, accepted chan struct{}) {
	t.Helper()
	calls = &atomic.Int32{}
	serving = H2C(http.HandlerFunc(func(w http.ResponseWriter, _ *http.Request) {
		calls.Add(1)
		w.WriteHeader(http.StatusOK)
	}), log)
	accepted = make(chan struct{}, 8)
	httpServer := httptest.NewUnstartedServer(serving)
	httpServer.Listener = serving.Listener(httpServer.Listener)
	httpServer.Config.ConnState = func(_ net.Conn, state http.ConnState) {
		if state == http.StateNew {
			accepted <- struct{}{}
		}
	}
	httpServer.Start()
	t.Cleanup(httpServer.Close)
	return serving, httpServer.Listener.Addr().String(), calls, accepted
}

// answeredConn is an h2 connection on which stream 1 was answered, so the
// h2 server holds it.
func answeredConn(t *testing.T, addr string) *servertest.Conn {
	t.Helper()
	conn := servertest.Dial(t, addr)
	conn.Request(t, 1, "/agentrepl.v1.AgentRepl/SelectWorkspace")
	if _, err := conn.Await(servertest.Ended(1)); err != nil {
		t.Fatalf("stream 1 was never answered: %v", err)
	}
	return conn
}

// TestGoAwaySendsAnOpenConnectionItsGoAway pins the refusal's frame: a
// connection the server already holds is told which streams it admitted.
func TestGoAwaySendsAnOpenConnectionItsGoAway(t *testing.T) {
	// Arrange
	serving, addr, _, _ := goAwayServing(t, dlog.NewTestLogger())
	conn := answeredConn(t, addr)

	// Act
	left := serving.GoAway(time.Now().Add(time.Minute))

	// Assert
	got, err := conn.Await(servertest.GoAway)
	if left != 0 || err != nil || got.LastStream != 1 {
		t.Fatalf("GoAway() = %d, frame = %+v (%v), want 0 and a GOAWAY admitting stream 1", left, got, err)
	}
}

// TestAStreamOpenedAfterTheGoAwayIsNeverAdmitted pins that the GOAWAY closes
// admission: a stream its client opens after it never reaches a handler, so
// the exit has nothing of it to cut.
func TestAStreamOpenedAfterTheGoAwayIsNeverAdmitted(t *testing.T) {
	// Arrange
	serving, addr, calls, _ := goAwayServing(t, dlog.NewTestLogger())
	conn := answeredConn(t, addr)
	serving.GoAway(time.Now().Add(time.Minute))
	if _, err := conn.Await(servertest.GoAway); err != nil {
		t.Fatalf("no GOAWAY: %v", err)
	}

	// Act: a call after the GOAWAY, then a PING whose answer proves the
	// server read past it.
	conn.Request(t, 3, "/agentrepl.v1.AgentRepl/SelectWorkspace")
	conn.Ping(t, [8]byte{1})
	if _, err := conn.Await(servertest.PingAck); err != nil {
		t.Fatalf("no PING acknowledgement: %v", err)
	}

	// Assert
	if got := calls.Load(); got != 1 {
		t.Fatalf("calls handled = %d, want 1: the stream opened after the GOAWAY was admitted", got)
	}
	if open, _ := serving.barrier.Open(); open != 0 {
		t.Fatalf("streams owed = %d, want 0: a stream never admitted is owed nothing", open)
	}
}

// TestGoAwayIsRecordedAtInfo pins that the refusal is not an invisible act.
func TestGoAwayIsRecordedAtInfo(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	serving, _, _, _ := goAwayServing(t, log)

	// Act
	serving.GoAway(time.Now().Add(time.Minute))

	// Assert
	got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: "daemon.server.go_away"})
	if len(got) != 1 || got[0].Level != dlog.LevelInfo {
		t.Fatalf("records = %+v, want one INFO saying every new stream is refused", got)
	}
}

// TestAConnectionOwingItsGoAwayAtTheDeadlineIsRecordedAtError pins the loud
// half: a connection whose GOAWAY never reached the socket can still admit a
// call the exit cuts, and the exit says so.
func TestAConnectionOwingItsGoAwayAtTheDeadlineIsRecordedAtError(t *testing.T) {
	// Arrange: a connection accepted that has sent nothing, so it could still
	// turn out to be h2.
	log := dlog.NewTestLogger()
	serving, addr, _, accepted := goAwayServing(t, log)
	silent, err := net.Dial("tcp", addr)
	if err != nil {
		t.Fatalf("dial: %v", err)
	}
	t.Cleanup(func() { _ = silent.Close() })
	<-accepted
	deadline := time.Now()

	// Act
	left := serving.GoAway(deadline)

	// Assert
	got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: "daemon.server.go_away", Level: dlog.LevelError})
	if left != 1 || len(got) != 1 || got[0].Context["connections"] != 1 ||
		got[0].Context["deadline"] != deadline.Format(time.RFC3339Nano) {
		t.Fatalf("GoAway() = %d, records = %+v, want 1 and one ERROR naming the one connection and the deadline", left, got)
	}
}

// TestAGoAwayThatCannotStartIsRecordedAtError pins the GOAWAY's own failure:
// its connections keep admitting calls the exit will cut, said loudly with
// its cause, and with no logger to say it the daemon panics.
func TestAGoAwayThatCannotStartIsRecordedAtError(t *testing.T) {
	cases := []struct {
		name   string
		logged bool
	}{
		{name: "recorded at ERROR with its cause", logged: true},
		{name: "a panic when there is no logger", logged: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			serving, _, _, _ := goAwayServing(t, log)
			serving.startGoAway = func(context.Context) error { return errors.New("shutdown refused") }
			if !tc.logged {
				serving.log = nil
			}

			// Act
			panicked := func() (p any) {
				defer func() { p = recover() }()
				serving.sendGoAway()
				return nil
			}()

			// Assert
			if !tc.logged {
				if msg, _ := panicked.(string); !strings.Contains(msg, "shutdown refused") {
					t.Fatalf("panic = %v, want one naming the cause", panicked)
				}
				return
			}
			if panicked != nil {
				t.Fatalf("panicked %v, want the failure recorded", panicked)
			}
			got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: "daemon.server.go_away", Level: dlog.LevelError})
			if len(got) != 1 || got[0].Context["cause"] != "shutdown refused" {
				t.Fatalf("records = %+v, want one ERROR naming the cause", log.Records())
			}
		})
	}
}

// TestAHandlersPanic covers what the serving handler records of a handler's
// panic, which it always passes on.
func TestAHandlersPanic(t *testing.T) {
	cases := []struct {
		name     string
		panicked any
		records  int
	}{
		{name: "is recorded at ERROR with its path and stack", panicked: "names a workspace the listing does not hold", records: 1},
		{name: "that aborts the response is not recorded", panicked: http.ErrAbortHandler},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			log := dlog.NewTestLogger()
			serving := &Serving{log: log}
			handler := serving.recordingPanics(http.HandlerFunc(func(http.ResponseWriter, *http.Request) { panic(tc.panicked) }))
			req := httptest.NewRequest(http.MethodPost, "/agentrepl.v1.AgentRepl/FindWorkspaces", nil)
			var passedOn any

			// Act.
			func() {
				defer func() { passedOn = recover() }()
				handler.ServeHTTP(httptest.NewRecorder(), req)
			}()

			// Assert.
			if passedOn != tc.panicked {
				t.Fatalf("passed on %v, want %v", passedOn, tc.panicked)
			}
			got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: "daemon.server.handler_panic"})
			if len(got) != tc.records {
				t.Fatalf("records = %+v, want %d", got, tc.records)
			}
			if tc.records == 1 && (got[0].Level != dlog.LevelError || got[0].Context["path"] != req.URL.Path ||
				got[0].Context["panic"] != tc.panicked || got[0].Context["stack"] == "") {
				t.Fatalf("record = %+v, want an ERROR naming the path, the panic and its stack", got[0])
			}
		})
	}
}

// TestTheServingHandlerRecordsItsHandlersPanic pins that the handler H2C
// serves is the recording one.
func TestTheServingHandlerRecordsItsHandlersPanic(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	serving := H2C(http.HandlerFunc(func(http.ResponseWriter, *http.Request) { panic("boom") }), log)
	req := httptest.NewRequest(http.MethodPost, "/agentrepl.v1.AgentRepl/FindWorkspaces", nil)

	// Act.
	func() {
		defer func() { _ = recover() }()
		serving.ServeHTTP(httptest.NewRecorder(), req)
	}()

	// Assert.
	if got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Operation: "daemon.server.handler_panic"}); len(got) != 1 {
		t.Fatalf("records = %+v, want the panic recorded once", log.Records())
	}
}
