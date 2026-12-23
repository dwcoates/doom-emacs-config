package server

import (
	"errors"
	"io"
	"net"
	"os"
	"sync"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
)

// guardBound bounds a wait on a fake holder in these tests: a guard against a
// hang, never a wait, since every fake ends its stream at once when asked.
const guardBound = 5 * time.Second

// testSharedOpts is a SharedAccept's options for a test that is not about
// the hand-back: one that takes the connection and answers nothing.
func testSharedOpts(log dlog.Logger) SharedOpts {
	return SharedOpts{HandBack: func(*os.File) error { return nil }, EndBound: guardBound, Log: log}
}

// sharedPair answers a listener standing for the holder's shared socket and a
// second copy of it, as a successor would take it: two listeners on one
// socket.
func sharedPair(t *testing.T) (net.Listener, net.Listener) {
	t.Helper()
	first, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}
	f, err := first.(*net.TCPListener).File()
	if err != nil {
		t.Fatal(err)
	}
	defer f.Close()
	second, err := net.FileListener(f)
	if err != nil {
		t.Fatal(err)
	}
	return first, second
}

func dialTCP(t *testing.T, addr net.Addr) net.Conn {
	t.Helper()
	c, err := net.Dial("tcp", addr.String())
	if err != nil {
		t.Fatalf("dial %s: %v", addr, err)
	}
	t.Cleanup(func() { c.Close() })
	return c
}

func TestSharedAcceptAcceptsOnBothListeners(t *testing.T) {
	// Arrange
	private, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}
	shared, successorCopy := sharedPair(t)
	defer successorCopy.Close()
	l := NewSharedAccept(private)
	if err := l.AddShared(shared, newFakeReturned(), testSharedOpts(dlog.NewTestLogger())); err != nil {
		t.Fatalf("AddShared: %v", err)
	}
	defer l.Close()

	// Act
	dialTCP(t, private.Addr())
	dialTCP(t, shared.Addr())
	first, err1 := l.Accept()
	second, err2 := l.Accept()

	// Assert
	if err1 != nil || err2 != nil {
		t.Fatalf("Accept = %v, %v; want both connections", err1, err2)
	}
	first.Close()
	second.Close()
}

func TestAStoppedSharedListenerLeavesItsConnectsToTheNextDaemon(t *testing.T) {
	// Arrange
	private, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}
	shared, successorCopy := sharedPair(t)
	defer successorCopy.Close()
	sharedAddr := shared.Addr()
	l := NewSharedAccept(private)
	if err := l.AddShared(shared, newFakeReturned(), testSharedOpts(dlog.NewTestLogger())); err != nil {
		t.Fatalf("AddShared: %v", err)
	}
	defer l.Close()

	// Act
	stopErr := l.StopShared()
	dialTCP(t, sharedAddr)
	conn, acceptErr := successorCopy.Accept()
	dialTCP(t, private.Addr())
	own, ownErr := l.Accept()

	// Assert: the next daemon accepted the shared connect, and this one still
	// accepts on its private listener.
	if stopErr != nil {
		t.Fatalf("StopShared: %v", stopErr)
	}
	if acceptErr != nil {
		t.Fatalf("the next daemon's accept = %v, want the queued connect", acceptErr)
	}
	conn.Close()
	if ownErr != nil {
		t.Fatalf("the private accept after the stop = %v, want it served", ownErr)
	}
	own.Close()
}

// TestAStoppedSharedListenerNeverAcceptsAgain pins that the accept right on
// the shared address, once given up, is never taken back: an AddShared after
// StopShared adds nothing and starts no accept loop, while one before it
// still serves.
func TestAStoppedSharedListenerNeverAcceptsAgain(t *testing.T) {
	cases := []struct {
		name      string
		stopFirst bool
		wantErr   error
	}{
		{name: "an add before the stop accepts on the shared listener"},
		{name: "an add after the stop is refused and adds nothing", stopFirst: true, wantErr: ErrSharedStopped},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			private, err := net.Listen("tcp", "127.0.0.1:0")
			if err != nil {
				t.Fatal(err)
			}
			shared, err := net.Listen("tcp", "127.0.0.1:0")
			if err != nil {
				t.Fatal(err)
			}
			defer shared.Close()
			l := NewSharedAccept(private)
			defer l.Close()
			if tc.stopFirst {
				if err := l.StopShared(); err != nil {
					t.Fatalf("StopShared: %v", err)
				}
			}

			// Act
			addErr := l.AddShared(shared, newFakeReturned(), testSharedOpts(dlog.NewTestLogger()))

			// Assert
			if !errors.Is(addErr, tc.wantErr) || (tc.wantErr == nil && addErr != nil) {
				t.Fatalf("AddShared = %v, want %v", addErr, tc.wantErr)
			}
			l.mu.Lock()
			added := l.shared != nil || l.returned != nil
			l.mu.Unlock()
			if added == tc.stopFirst {
				t.Fatalf("shared listener added = %v after a stop first = %v", added, tc.stopFirst)
			}
			if tc.stopFirst {
				return
			}
			dialTCP(t, shared.Addr())
			conn, err := l.Accept()
			if err != nil {
				t.Fatalf("Accept on the added shared listener = %v", err)
			}
			conn.Close()
		})
	}
}

// TestAStopRacingAnAddLeavesNoSharedAccept pins that the add and the stop
// are one critical section: whichever wins, no shared listener is left
// accepting once both returned. The add either landed first, and the stop
// closed it, or was refused.
func TestAStopRacingAnAddLeavesNoSharedAccept(t *testing.T) {
	for round := 0; round < 32; round++ {
		// Arrange
		private, err := net.Listen("tcp", "127.0.0.1:0")
		if err != nil {
			t.Fatal(err)
		}
		shared, err := net.Listen("tcp", "127.0.0.1:0")
		if err != nil {
			t.Fatal(err)
		}
		l := NewSharedAccept(private)
		start := make(chan struct{})
		var wg sync.WaitGroup
		var addErr, stopErr error
		wg.Add(2)
		go func() {
			defer wg.Done()
			<-start
			addErr = l.AddShared(shared, newFakeReturned(), testSharedOpts(dlog.NewTestLogger()))
		}()
		go func() { defer wg.Done(); <-start; stopErr = l.StopShared() }()

		// Act
		close(start)
		wg.Wait()

		// Assert
		if stopErr != nil {
			t.Fatalf("round %d: StopShared = %v", round, stopErr)
		}
		switch {
		case addErr == nil:
			// The add won: the stop must have closed the listener it added
			// (a deadline set on an open listener succeeds; on a closed one
			// it answers net.ErrClosed, without blocking either way).
			if err := shared.(*net.TCPListener).SetDeadline(time.Now()); !errors.Is(err, net.ErrClosed) {
				t.Fatalf("round %d: the added shared listener is still open after the stop (SetDeadline = %v)", round, err)
			}
		case errors.Is(addErr, ErrSharedStopped):
			l.mu.Lock()
			added := l.shared != nil
			l.mu.Unlock()
			if added {
				t.Fatalf("round %d: a refused add left a shared listener", round)
			}
			shared.Close()
		default:
			t.Fatalf("round %d: AddShared = %v, want nil or ErrSharedStopped", round, addErr)
		}
		l.Close()
	}
}

func TestSharedAcceptClosesBoth(t *testing.T) {
	// Arrange
	private, err := net.Listen("tcp", "127.0.0.1:0")
	if err != nil {
		t.Fatal(err)
	}
	l := NewSharedAccept(private)

	// Act
	closeErr := l.Close()
	_, acceptErr := l.Accept()

	// Assert
	if closeErr != nil {
		t.Fatalf("Close: %v", closeErr)
	}
	if !errors.Is(acceptErr, net.ErrClosed) {
		t.Fatalf("Accept after Close = %v, want net.ErrClosed", acceptErr)
	}
	if l.StopShared() != nil {
		t.Fatal("StopShared with no shared listener must be a no-op")
	}
}

// fakeReturned is a holder's accept stream the test feeds: Next answers each
// connection put on conns, then io.EOF once the stream is stopped.
type fakeReturned struct {
	conns chan net.Conn
	stop  chan struct{}
	once  sync.Once
}

func newFakeReturned() *fakeReturned {
	return &fakeReturned{conns: make(chan net.Conn, 4), stop: make(chan struct{})}
}

func (f *fakeReturned) Next() (net.Conn, error) {
	select {
	case c := <-f.conns:
		return c, nil
	case <-f.stop:
		return nil, io.EOF
	}
}

func (f *fakeReturned) Stop() error { f.once.Do(func() { close(f.stop) }); return nil }

func (f *fakeReturned) Close() error { return f.Stop() }

func TestCloseJoinsThePumpReturnedBeforeItReturns(t *testing.T) {
	// Arrange
	private, shared := sharedPair(t)
	log := dlog.NewTestLogger()
	l := NewSharedAccept(private)
	if err := l.AddShared(shared, newFakeReturned(), testSharedOpts(log)); err != nil {
		t.Fatal(err)
	}

	// Act
	closeErr := l.Close()
	// Everything the pump records is in the log by now, so the run log can
	// close right after Close without refusing a late write.
	records := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Message: "the holder ended its stream of handed-back connections"})

	// Assert
	if closeErr != nil {
		t.Fatalf("Close: %v", closeErr)
	}
	if len(records) != 1 {
		t.Fatalf("the pump's stream-end records when Close returned = %d, want 1: Close must join the pump", len(records))
	}
}

// heldReturned is a holder's stream whose end the test releases by hand:
// Next blocks until release is closed, or until Close, and Stop records
// that it was asked.
type heldReturned struct {
	release chan struct{}
	closed  chan struct{}
	stopped chan struct{}
	once    sync.Once
}

func newHeldReturned() *heldReturned {
	return &heldReturned{release: make(chan struct{}), closed: make(chan struct{}), stopped: make(chan struct{})}
}

func (h *heldReturned) Next() (net.Conn, error) {
	select {
	case <-h.release:
		return nil, io.EOF
	case <-h.closed:
		return nil, net.ErrClosed
	}
}

func (h *heldReturned) Stop() error { h.once.Do(func() { close(h.stopped) }); return nil }

func (h *heldReturned) Close() error {
	select {
	case <-h.closed:
	default:
		close(h.closed)
	}
	return nil
}

func TestStopSharedReturnsOnceTheHolderEndedTheStream(t *testing.T) {
	// Arrange: a holder that has not yet ended the stream it was asked to
	// stop.
	private, shared := sharedPair(t)
	returned := newHeldReturned()
	log := dlog.NewTestLogger()
	l := NewSharedAccept(private)
	if err := l.AddShared(shared, returned, testSharedOpts(log)); err != nil {
		t.Fatal(err)
	}
	defer l.Close()

	// Act
	stopped := make(chan error, 1)
	go func() { stopped <- l.StopShared() }()
	<-returned.stopped
	select {
	case err := <-stopped:
		t.Fatalf("StopShared returned %v before the holder ended the stream", err)
	case <-time.After(50 * time.Millisecond):
	}
	close(returned.release)

	// Assert: the stop returns once the pump read the end, and says so.
	select {
	case err := <-stopped:
		if err != nil {
			t.Fatalf("StopShared: %v", err)
		}
	case <-time.After(guardBound):
		t.Fatal("StopShared did not return after the holder ended the stream")
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Message: "the holder ended this daemon's accept stream once asked to stop"}); !ok {
		t.Fatalf("records = %+v, want the stream's end recorded with its wait", log.Records())
	}
}

func TestStopSharedReportsAHolderThatNeverEndsTheStream(t *testing.T) {
	// Arrange: a holder that never ends the stream.
	private, shared := sharedPair(t)
	returned := newHeldReturned()
	log := dlog.NewTestLogger()
	l := NewSharedAccept(private)
	opts := testSharedOpts(log)
	opts.EndBound = 20 * time.Millisecond
	if err := l.AddShared(shared, returned, opts); err != nil {
		t.Fatal(err)
	}
	defer l.Close()

	// Act
	err := l.StopShared()

	// Assert: the stop returns at the bound, and the bound's run-out is an
	// ERROR.
	if err != nil {
		t.Fatalf("StopShared: %v", err)
	}
	r, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.server.returned"})
	if !ok || r.Context["bound_ms"] != int64(20) {
		t.Fatalf("records = %+v, want the bound's run-out at ERROR naming the bound", log.Records())
	}
}

func TestAConnectionThePumpHoldsAtTheCloseIsHandedBack(t *testing.T) {
	// Arrange: the holder handed a connection over, and nothing accepts it
	// here any more.
	private, shared := sharedPair(t)
	returned := newFakeReturned()
	log := dlog.NewTestLogger()
	l := NewSharedAccept(private)
	handedBack := make(chan net.Conn, 1)
	opts := testSharedOpts(log)
	opts.HandBack = func(file *os.File) error {
		conn, err := net.FileConn(file)
		if err != nil {
			return err
		}
		handedBack <- conn
		return nil
	}
	if err := l.AddShared(shared, returned, opts); err != nil {
		t.Fatal(err)
	}
	client, handed := tcpPair(t)
	returned.conns <- handed

	// Act: the pump has the connection and no Accept takes it; the close
	// finds it held.
	time.Sleep(20 * time.Millisecond)
	closeErr := l.Close()

	// Assert: the holder got it back, with the client's call still unread.
	if closeErr != nil {
		t.Fatalf("Close: %v", closeErr)
	}
	select {
	case next := <-handedBack:
		defer next.Close()
		callReaches(t, client, next)
	default:
		t.Fatalf("the connection held at the close was not handed back; records = %+v", log.Records())
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Message: "a connection held when the accept closed was handed back to the holder, for the daemon accepting next"}); !ok {
		t.Fatalf("records = %+v, want the hand-back at the close recorded", log.Records())
	}
	// The close released the pump before it awaited the stream's end, so
	// the wait never ran out.
	if r, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error"}); ok {
		t.Fatalf("record = %+v, want no ERROR: the pump only needed releasing", r)
	}
}

func TestHandBackAtCloseRecordsEachOutcome(t *testing.T) {
	giveErr := errors.New("the holder is gone")
	cases := []struct {
		name      string
		conn      func(t *testing.T) (client, held net.Conn)
		give      func(*os.File) error
		wantLevel string
		wantMsg   string
	}{
		{name: "handed back", conn: sharedTCP, give: func(*os.File) error { return nil },
			wantLevel: "info", wantMsg: "a connection held when the accept closed was handed back to the holder, for the daemon accepting next"},
		{name: "the hand-back failed", conn: sharedTCP, give: func(*os.File) error { return giveErr },
			wantLevel: "error", wantMsg: "a connection held when the accept closed could not be handed back; it was closed with its call unread"},
		{name: "read from already", conn: func(t *testing.T) (net.Conn, net.Conn) {
			client, held := sharedTCP(t)
			if _, err := client.Write([]byte("x")); err != nil {
				t.Fatal(err)
			}
			if _, err := held.Read(make([]byte, 1)); err != nil {
				t.Fatal(err)
			}
			return client, held
		}, give: func(*os.File) error { return nil },
			wantLevel: "error", wantMsg: "a connection held when the accept closed was not unread, so it could not be handed back; it was closed"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			_, held := tc.conn(t)
			log := dlog.NewTestLogger()
			l := &SharedAccept{opts: SharedOpts{HandBack: tc.give, EndBound: guardBound, Log: log}}

			// Act
			l.handBackAtClose(held, log)

			// Assert
			if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: tc.wantLevel, Message: tc.wantMsg}); !ok {
				t.Fatalf("records = %+v, want %s %q", log.Records(), tc.wantLevel, tc.wantMsg)
			}
		})
	}
}

// sharedTCP answers a client and the shared connection the daemon took for it.
func sharedTCP(t *testing.T) (client, held net.Conn) {
	t.Helper()
	client, server := tcpPair(t)
	return client, newSharedConn(server)
}

func TestAHandedBackConnectionReceivedIsRecorded(t *testing.T) {
	// Arrange
	private, shared := sharedPair(t)
	returned := newFakeReturned()
	log := dlog.NewTestLogger()
	l := NewSharedAccept(private)
	if err := l.AddShared(shared, returned, testSharedOpts(log)); err != nil {
		t.Fatal(err)
	}
	defer l.Close()
	client, handed := tcpPair(t)
	defer client.Close()

	// Act
	returned.conns <- handed
	conn, err := l.Accept()

	// Assert
	if err != nil {
		t.Fatalf("Accept: %v", err)
	}
	defer conn.Close()
	r, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Message: "a connection a departing daemon handed back reached this daemon from the holder"})
	if !ok || r.Context["remote"] != client.LocalAddr().String() {
		t.Fatalf("records = %+v, want the connection's arrival recorded with the client's address", log.Records())
	}
}

func TestSharedOptsRequireEveryField(t *testing.T) {
	cases := []struct {
		name string
		opts SharedOpts
	}{
		{name: "no hand-back", opts: SharedOpts{EndBound: guardBound, Log: dlog.NewTestLogger()}},
		{name: "no bound", opts: SharedOpts{HandBack: func(*os.File) error { return nil }, Log: dlog.NewTestLogger()}},
		{name: "no log", opts: SharedOpts{HandBack: func(*os.File) error { return nil }, EndBound: guardBound}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			private, shared := sharedPair(t)
			defer shared.Close()
			l := NewSharedAccept(private)
			defer l.Close()

			// Act
			defer func() {
				// Assert
				if recover() == nil {
					t.Fatal("AddShared accepted options with a field missing, want a panic")
				}
			}()
			_ = l.AddShared(shared, newFakeReturned(), tc.opts)
		})
	}
}
