package server

import (
	"errors"
	"fmt"
	"io"
	"net"
	"os"
	"sync"
	"time"

	"zettel/daemon/internal/dlog"
)

// SharedAccept is the daemon's listener: its own private one, which every
// forwarded call reaches it on, and the shared one its holder keeps, which
// only the daemon holding the boot claim accepts on
// (docs/investigations/2026-11-18-stable-sockets-design.md, D2).
//
// THE SHARED LISTENER STOPS BEFORE THE CLAIM GOES. StopShared closes this
// daemon's copy of it while the private listener keeps accepting: from then
// on a connect to the shared address waits in the kernel's backlog for the
// daemon that takes the claim next, and none reaches this one.
type SharedAccept struct {
	private net.Listener
	shared  net.Listener
	// returned is the holder's accept stream of the connections a departing
	// daemon handed back (HandBackUnread), nil until AddShared.
	returned Returned
	// returnedEnded is closed when the pump of RETURNED has read the
	// stream's end or failure: the holder sends nothing more on it.
	returnedEnded chan struct{}
	// opts is what AddShared was given.
	opts    SharedOpts
	conns   chan acceptResult
	done    chan struct{}
	once    sync.Once
	stop    sync.Once
	wg      sync.WaitGroup
	mu      sync.Mutex
	stopped bool
	// stopAsked is whether the stop asked the holder to end the stream.
	stopAsked bool
}

// SharedOpts is what accepting on the shared listener needs besides it.
// Every field is required.
type SharedOpts struct {
	// HandBack gives the holder a connection of the shared address this
	// daemon took and never read (sockethold.Return), for the daemon
	// accepting next.
	HandBack func(*os.File) error
	// EndBound bounds StopShared's wait for the holder to end the accept
	// stream once asked: a kernel-local exchange with the holder, sized as
	// the holder's other exchanges are (sockethold.TakeBound).
	EndBound time.Duration
	// Log records the stream's end, each connection it hands over, and a
	// wait that ran out.
	Log dlog.Logger
}

// check panics on a missing field: every one is required, and a daemon
// without one would lose connections silently.
func (o SharedOpts) check() {
	switch {
	case o.HandBack == nil:
		panic("server: SharedAccept was given no hand-back; a connection held at the close would be closed with its call unread")
	case o.EndBound <= 0:
		panic("server: SharedAccept was given no bound on the holder ending its stream")
	case o.Log == nil:
		panic("server: SharedAccept was given no logger")
	}
}

type acceptResult struct {
	conn net.Conn
	err  error
}

// NewSharedAccept serves PRIVATE; AddShared adds the shared listener once
// this daemon holds the boot claim.
func NewSharedAccept(private net.Listener) *SharedAccept {
	l := &SharedAccept{private: private, conns: make(chan acceptResult), done: make(chan struct{})}
	l.wg.Add(1)
	// inflight: joined: Close waits for every pump.
	go l.pump(private, false)
	return l
}

// Returned is the holder's accept stream of handed-back connections
// (sockethold.Returned).
type Returned interface {
	Next() (net.Conn, error)
	Stop() error
	Close() error
}

// ErrSharedStopped marks an AddShared refused because StopShared already
// ran: this daemon gave up its accept right on the shared address, and a
// listener added after that would take connects meant for the daemon that
// accepts next.
var ErrSharedStopped = errors.New("the shared listener was stopped, so this daemon accepts on it no more")

// AddShared starts accepting on SHARED, the listener taken from the holder
// under the boot claim, and on RETURNED, the holder's stream of the
// connections a departing daemon handed back. OPTS carries the hand-back,
// the bound on the stream's end and the log, every one required. A second
// shared listener is a programming error.
//
// A STOPPED SHARED LISTENER NEVER ACCEPTS AGAIN. Once StopShared ran,
// AddShared adds nothing, starts no accept loop and answers ErrSharedStopped;
// the check and the add are under l.mu, as StopShared's stop is, so an add
// racing the stop either lands first, and the stop closes it, or is refused.
// No healthy path adds after a stop: the stop is the shutdown's first step
// (beginShutdown) or the handover's yield (yieldBootClaim), and both end
// this daemon's accept right for good.
func (l *SharedAccept) AddShared(shared net.Listener, returned Returned, opts SharedOpts) error {
	opts.check()
	l.mu.Lock()
	if l.stopped {
		l.mu.Unlock()
		return ErrSharedStopped
	}
	if l.shared != nil {
		l.mu.Unlock()
		panic("server: SharedAccept was given a second shared listener")
	}
	l.shared = shared
	l.returned = returned
	l.returnedEnded = make(chan struct{})
	l.opts = opts
	// Counted under l.mu, before a stop can see the listener: Close stops
	// under this lock and then waits, so its wait never starts ahead of
	// these two pumps' count.
	l.wg.Add(2)
	l.mu.Unlock()
	// inflight: joined: Close waits for every pump.
	go l.pump(shared, true)
	// inflight: joined: Close waits for every pump.
	go l.pumpReturned(returned, l.returnedEnded, opts.Log)
	return nil
}

// pumpReturned feeds every handed-back connection to Accept, wrapped as one
// taken from the shared address, until the holder ends the stream, and
// closes ENDED once it has. A stream that fails is recorded at ERROR and
// ends: the shared listener goes on.
func (l *SharedAccept) pumpReturned(returned Returned, ended chan<- struct{}, log dlog.Logger) {
	defer l.wg.Done()
	defer close(ended)
	for {
		conn, err := returned.Next()
		if errors.Is(err, io.EOF) {
			log.Info("daemon.server.returned", "the holder ended its stream of handed-back connections", nil)
			return
		}
		if err != nil {
			if l.sharedStopped() {
				return
			}
			log.Error("daemon.server.returned", "the holder's stream of handed-back connections failed; none more reach this daemon", dlog.Context{"error": err.Error()})
			return
		}
		log.Info("daemon.server.returned", "a connection a departing daemon handed back reached this daemon from the holder", dlog.Context{"remote": RemoteAddress(conn)})
		shared := newSharedConn(conn)
		select {
		case l.conns <- acceptResult{conn: shared}:
		case <-l.done:
			l.handBackAtClose(shared, log)
			return
		}
	}
}

// pump feeds IN's connections to Accept until IN fails. The shared
// listener's failure after StopShared is its stop, not an error.
func (l *SharedAccept) pump(in net.Listener, shared bool) {
	defer l.wg.Done()
	for {
		conn, err := in.Accept()
		if err != nil && shared && l.sharedStopped() {
			return
		}
		if err == nil && shared {
			conn = newSharedConn(conn)
		}
		select {
		case l.conns <- acceptResult{conn: conn, err: err}:
		case <-l.done:
			if conn != nil && shared {
				l.handBackAtClose(conn, l.opts.Log)
			} else if conn != nil {
				conn.Close()
			}
			return
		}
		if err != nil {
			return
		}
	}
}

// handBackAtClose gives the holder CONN, a connection of the shared address
// a pump held when the accept closed, so the daemon accepting next answers
// its call.
//
// A CONNECTION HELD AT THE CLOSE IS THE NEXT DAEMON'S, NEVER CLOSED. Nothing
// accepts it here any more: the close ended the accept loop, so a connection
// the pump took just before it, or one the holder handed over after this
// daemon's stop went unheard, has no server in this process. Closed with its
// client's call unread, it reset that client (2026-12-15). It is handed back
// as the exit hands back every unread connection (HandBackUnread); a
// hand-back that fails closes it and is an ERROR, the one record of a call
// lost.
func (l *SharedAccept) handBackAtClose(conn net.Conn, log dlog.Logger) {
	remote := RemoteAddress(conn)
	outcome, err := HandBackUnread(conn, l.opts.HandBack)
	switch {
	case err != nil:
		log.Error("daemon.server.returned", "a connection held when the accept closed could not be handed back; it was closed with its call unread", dlog.Context{"remote": remote, "error": err.Error()})
	case outcome == HandedBack:
		log.Info("daemon.server.returned", "a connection held when the accept closed was handed back to the holder, for the daemon accepting next", dlog.Context{"remote": remote})
	default:
		// Read from, or not a shared connection: nothing of it is the next
		// daemon's, and nothing here answers it any more.
		conn.Close()
		log.Error("daemon.server.returned", "a connection held when the accept closed was not unread, so it could not be handed back; it was closed", dlog.Context{"remote": remote, "outcome": fmt.Sprint(outcome)})
	}
}

func (l *SharedAccept) sharedStopped() bool {
	l.mu.Lock()
	defer l.mu.Unlock()
	return l.stopped
}

// Accept answers the next connection from either listener, or the first
// failure of either that is not the shared listener's stop.
func (l *SharedAccept) Accept() (net.Conn, error) {
	select {
	case r := <-l.conns:
		return r.conn, r.err
	case <-l.done:
		return nil, net.ErrClosed
	}
}

// StopShared closes this daemon's copy of the shared listener; the private
// one goes on. It is idempotent, and a no-op with no shared listener.
//
// THE STOP RETURNS ONLY ONCE THE HOLDER HAS ENDED THE STREAM. Asking the
// holder to stop (Returned.Stop) is one write; until the holder has read it,
// the stream still stands at the holder, and a connection handed back by
// this very daemon (the exit's HandBackUnread) is sent on it. Closing the
// stream then does not end it in the kernel while the pump's read still
// holds the descriptor, so the holder's send landed in a socket nothing
// read again, and the holder, reading the stream's end, released the
// connection's last copy: the client read a reset instead of the successor's
// answer (2026-12-15, TestADeployHandoverDrawsAMidWorkHoldoutsRowFromTheIncumbent).
// So the stop waits for the pump to read the end the holder sends once it
// has the stop, bounded by EndBound: from then on the holder sends nothing
// more on this stream, and every connection it sent before is in Accept's
// hands. A bound that runs out is an ERROR, and the stop still returns.
func (l *SharedAccept) StopShared() error {
	err, asked := l.stopShared()
	if asked {
		l.mu.Lock()
		ended, opts := l.returnedEnded, l.opts
		l.mu.Unlock()
		l.awaitStreamEnd(ended, opts)
	}
	return err
}

// stopShared is the stop itself, once: the shared listener's close and the
// holder asked to end the stream. ASKED is whether the holder was asked (a
// stop that failed to ask has nothing to wait for: the holder ends a stream
// it was told to stop, and that one was not).
func (l *SharedAccept) stopShared() (err error, asked bool) {
	l.stop.Do(func() {
		l.mu.Lock()
		l.stopped = true
		shared, returned := l.shared, l.returned
		l.mu.Unlock()
		if shared != nil {
			err = shared.Close()
		}
		// THE STREAM ENDS WITH THE ACCEPT RIGHT: the holder sends nothing
		// more, and what it sent already is still served here.
		if returned != nil {
			if serr := returned.Stop(); serr != nil {
				err = errors.Join(err, serr)
			} else {
				l.stopAsked = true
			}
		}
	})
	l.mu.Lock()
	defer l.mu.Unlock()
	return err, l.stopAsked
}

// awaitStreamEnd waits, up to OPTS.EndBound, for the pump of the holder's
// stream to read its end, recording how long it took, or that the bound ran
// out.
func (l *SharedAccept) awaitStreamEnd(ended <-chan struct{}, opts SharedOpts) {
	start := time.Now()
	timer := time.NewTimer(opts.EndBound)
	defer timer.Stop()
	select {
	case <-ended:
		opts.Log.Info("daemon.server.returned", "the holder ended this daemon's accept stream once asked to stop", dlog.Context{"took_ms": time.Since(start).Milliseconds(), "bound_ms": opts.EndBound.Milliseconds()})
	case <-timer.C:
		opts.Log.Error("daemon.server.returned", "the holder did not end this daemon's accept stream within the bound; a connection it still sends on it is handed back again at the close, or lost if the stream closes under it", dlog.Context{"bound_ms": opts.EndBound.Milliseconds()})
	}
}

// Close stops both listeners.
//
// THE PUMPS ARE RELEASED BEFORE THE STREAM'S END IS AWAITED. Nothing accepts
// once Close runs, so a pump holding a connection for Accept waits there
// until done closes, and a pump that holds one reads no stream end: awaiting
// the end first would wait the whole bound for a pump that only needed
// releasing (the shutdown's own StopShared, run while Serve still accepts,
// has usually ended the stream long before). So the holder is asked to stop,
// done closes and each pump hands back what it holds, and only then is the
// stream's end awaited, before the stream closes under the pump.
func (l *SharedAccept) Close() error {
	var err error
	l.once.Do(func() {
		stopErr, asked := l.stopShared()
		err = errors.Join(stopErr, l.private.Close())
		close(l.done)
		l.mu.Lock()
		returned, ended, opts := l.returned, l.returnedEnded, l.opts
		l.mu.Unlock()
		if asked {
			l.awaitStreamEnd(ended, opts)
		}
		if returned != nil {
			err = errors.Join(err, returned.Close())
		}
		l.wg.Wait()
	})
	return err
}

// Addr is the private listener's address.
func (l *SharedAccept) Addr() net.Addr { return l.private.Addr() }
