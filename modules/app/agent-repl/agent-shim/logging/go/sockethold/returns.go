package sockethold

import (
	"bufio"
	"context"
	"errors"
	"fmt"
	"io"
	"net"
	"os"
	"strings"
	"sync"
	"syscall"
	"time"
)

// A CONNECTION ACCEPTED ON A HELD SOCKET OUTLIVES THE SERVER THAT ACCEPTED IT.
// A server stopping hands back every connection it accepted and never read a
// byte of (Return); the holder keeps each for the server accepting on that
// socket next, and hands it over on that server's accept stream (Subscribe).
// The client's bytes are still unread in the kernel, so the next server reads
// the call as if it had accepted the connection itself, and nothing a client
// sent is lost to a handover (2026-11-21: an adoption call to the shared
// address hit a broken pipe, accepted by the departing daemon and closed
// before it was read).
//
// Two requests carry this, each one line naming its socket:
//
//   - "return NAME", with the connection's fd attached, answered StatusOK once
//     the holder has it (or StatusRefused and a reason).
//   - "accept NAME", which stays open: the holder sends StatusOK with one fd
//     attached for every connection handed back, queued ones first, and the
//     client answers StreamReceived for each fd it took, until the client
//     sends StreamStop (Returned.Stop), or half-closes, when the holder ends
//     the stream. A newer stream for NAME ends the older one.
//
// A DESCRIPTOR IN FLIGHT IS NEVER THE SOCKET'S ONLY ONE. While every
// descriptor of a socket is in flight in a unix socket's buffer, darwin's
// collector of unreachable in-flight descriptors, which runs whenever any
// unix socket on the host closes, flushes the socket's receive side: the
// client's next segment is answered with a reset, and the server that takes
// the descriptor finds the connection closed (2026-11-22: a successor
// received a handed-back connection already CLOSED, getpeername EINVAL, and
// the client read "connection reset by peer"). So every sender keeps its
// copy until the receiver has the descriptor: Return's caller until the
// holder's answer, which follows its taking the fd; the holder each one it
// sent on a stream until that stream's client answers StreamReceived for it,
// or the stream ends.

// Return hands the connection FILE, accepted on the held socket NAME and
// never read, to the holder serving CONTROL, for the server accepting on NAME
// next. CTX bounds the exchange. The caller still closes FILE: the holder
// keeps a duplicate.
func Return(ctx context.Context, control, name string, file *os.File) error {
	if err := checkName(name); err != nil {
		return err
	}
	uc, err := dial(ctx, control)
	if err != nil {
		return err
	}
	defer uc.Close()
	if _, _, err := uc.WriteMsgUnix([]byte(VerbReturn.prefix()+name+"\n"), syscall.UnixRights(int(file.Fd())), nil); err != nil {
		return fmt.Errorf("sockethold: hand %s a connection of %q: %w", control, name, err)
	}
	reader := bufio.NewReader(uc)
	status, err := reader.ReadByte()
	if err != nil {
		return fmt.Errorf("sockethold: read %s's answer to a connection of %q: %w", control, name, err)
	}
	switch status {
	case StatusOK:
		return nil
	case StatusRefused:
		reason, _ := reader.ReadString('\n')
		return fmt.Errorf("%w: return %s: %s", ErrRefused, name, strings.TrimSpace(reason))
	}
	return fmt.Errorf("sockethold: %s answered a connection of %q with status %q", control, name, status)
}

// Returned is one server's accept stream of the connections handed back for
// a held socket.
type Returned struct {
	uc   *net.UnixConn
	name string
	// receiptErr is the failure to tell the holder a connection was
	// received, answered by the Next after the one that received it.
	receiptErr error
	// mu guards ended: Next and Stop run on different goroutines.
	mu sync.Mutex
	// ended is set once the stream has ended: Next answered an error (its
	// io.EOF, a refusal, a failed read), or Stop found the holder's end gone.
	ended bool
}

// Subscribe opens the accept stream of the held socket NAME at the holder
// serving CONTROL. CTX bounds opening it only; the stream lasts until Stop.
func Subscribe(ctx context.Context, control, name string) (*Returned, error) {
	if err := checkName(name); err != nil {
		return nil, err
	}
	uc, err := dial(ctx, control)
	if err != nil {
		return nil, err
	}
	if _, err := uc.Write([]byte(VerbAccept.prefix() + name + "\n")); err != nil {
		uc.Close()
		return nil, fmt.Errorf("sockethold: open %s's accept stream of %q: %w", control, name, err)
	}
	// THE STREAM OUTLIVES THE OPENING'S BOUND: only the request was bounded.
	if err := uc.SetDeadline(timeZero); err != nil {
		uc.Close()
		return nil, fmt.Errorf("sockethold: unbound %s's accept stream of %q: %w", control, name, err)
	}
	return &Returned{uc: uc, name: name}, nil
}

// Next answers the next connection handed back, blocking until the holder
// sends one. io.EOF is the stream's end: the holder ended it after Stop, or
// for a newer stream of the socket. A refusal (the holder holds no such
// socket) answers ErrRefused.
func (r *Returned) Next() (net.Conn, error) {
	conn, err := r.next()
	if err != nil {
		r.end()
	}
	return conn, err
}

// end records that the stream has ended.
func (r *Returned) end() {
	r.mu.Lock()
	defer r.mu.Unlock()
	r.ended = true
}

// hasEnded reports whether the stream has ended.
func (r *Returned) hasEnded() bool {
	r.mu.Lock()
	defer r.mu.Unlock()
	return r.ended
}

// next is Next, before the stream's end is recorded.
func (r *Returned) next() (net.Conn, error) {
	if r.receiptErr != nil {
		return nil, r.receiptErr
	}
	buf := make([]byte, 1)
	oob := make([]byte, syscall.CmsgSpace(4))
	n, oobn, _, _, err := r.uc.ReadMsgUnix(buf, oob)
	if err != nil {
		return nil, fmt.Errorf("sockethold: read the accept stream of %q: %w", r.name, err)
	}
	if n == 0 {
		return nil, io.EOF
	}
	if buf[0] == StatusRefused {
		reason, _ := bufio.NewReader(r.uc).ReadString('\n')
		return nil, fmt.Errorf("%w: accept %s: %s", ErrRefused, r.name, strings.TrimSpace(reason))
	}
	if buf[0] != StatusOK {
		return nil, fmt.Errorf("sockethold: the accept stream of %q sent status %q", r.name, buf[0])
	}
	msgs, err := syscall.ParseSocketControlMessage(oob[:oobn])
	if err != nil || len(msgs) != 1 {
		return nil, fmt.Errorf("sockethold: the accept stream of %q sent no readable fd: %v", r.name, err)
	}
	fds, err := syscall.ParseUnixRights(&msgs[0])
	if err != nil || len(fds) != 1 {
		return nil, fmt.Errorf("sockethold: the accept stream of %q sent %d fds: %v", r.name, len(fds), err)
	}
	// THE FD IS THIS SERVER'S NOW, so the holder may close its copy. A
	// failure to say so is answered by the next Next, never by losing the
	// connection received.
	if _, err := r.uc.Write([]byte{StreamReceived}); err != nil {
		r.receiptErr = fmt.Errorf("sockethold: tell the accept stream of %q a connection was received: %w", r.name, err)
	}
	file := os.NewFile(uintptr(fds[0]), r.name)
	defer file.Close()
	conn, err := net.FileConn(file)
	if err != nil {
		return nil, fmt.Errorf("sockethold: the accept stream of %q sent a fd that is no connection: %w", r.name, err)
	}
	return conn, nil
}

// Stop asks the holder to end the stream: it sends nothing more, and Next
// answers what was already on its way, then io.EOF. The stream stays open
// both ways until Close, so what Next receives after Stop is still told to
// the holder.
//
// A STREAM ALREADY ENDED IS STOPPED: Stop exists to reach the stream's end,
// so it answers nil, sending nothing, once Next has answered any error (its
// io.EOF, a refusal), and nil when its own write finds the holder's end gone
// (EPIPE, ENOTCONN, ECONNRESET): that errno IS the stream's end, whose cause
// the stream's reader records when its Next reads it. Whether Next observed
// the end before Stop ran never changes Stop's answer (2026-11-22: a stream
// the holder had refused and closed long before failed the daemon's stop,
// and the boot claim was never yielded). Every other write failure is
// answered.
func (r *Returned) Stop() error {
	if r.hasEnded() {
		return nil
	}
	if _, err := r.uc.Write([]byte{StreamStop}); err != nil {
		if peerGone(err) {
			r.end()
			return nil
		}
		return fmt.Errorf("sockethold: end the accept stream of %q: %w", r.name, err)
	}
	return nil
}

// peerGone reports whether ERR is a write's finding that the other end of
// its connection is gone.
func peerGone(err error) bool {
	return errors.Is(err, syscall.EPIPE) || errors.Is(err, syscall.ENOTCONN) || errors.Is(err, syscall.ECONNRESET)
}

// Close releases the stream.
func (r *Returned) Close() error { return r.uc.Close() }

// checkName refuses a socket name no request can carry.
func checkName(name string) error {
	if strings.ContainsAny(name, "\n\x00") || name == "" {
		return fmt.Errorf("sockethold: socket name %q is empty or holds a line break", name)
	}
	return nil
}

// returns is the holder's state of the connections handed back: those
// waiting, per socket, and each socket's current accept stream.
type returns struct {
	mu      sync.Mutex
	waiting map[string][]*os.File
	streams map[string]*stream
	// deliverFailed, when set, runs after a delivery failed and before put
	// looks at the socket's stream again: a seam for the test that puts a
	// newer stream in between.
	deliverFailed func(name string)
}

// stream is one server's accept stream, which sends one connection at a time.
type stream struct {
	conn *net.UnixConn
	send sync.Mutex
	done bool
	// sent are the connections sent and not yet received, oldest first: the
	// holder's copies, closed as the client answers StreamReceived for each;
	// at the stream's end they go to the socket's next stream (requeue).
	sent []*os.File
	// sentCount and receivedCount count the connections ever sent on the
	// stream and the receipts its client answered, for the stream's record.
	sentCount     int
	receivedCount int
}

// StreamStats is what an accept stream moved by its end, for its record.
type StreamStats struct {
	// Sent is how many connections the holder sent on the stream.
	Sent int
	// Received is how many of them the client told the holder it received.
	Received int
	// Requeued is how many were sent and never told received, so they went
	// to the socket's next stream.
	Requeued int
}

func newReturns() *returns {
	return &returns{waiting: map[string][]*os.File{}, streams: map[string]*stream{}}
}

// put keeps FILE for NAME: sent on its stream when one stands, else queued.
// It answers whether FILE was sent on a stream (false: queued).
//
// A DELIVERY THAT FAILS IS DECIDED AGAIN AGAINST THE STREAM THAT STANDS NOW.
// Delivering runs outside r.mu, so a newer stream can subscribe, take the
// queue and start waiting between a failed delivery on the older stream and
// the queueing of its connection; queued then, the connection waited for a
// stream that never came (2026-12-15: a connection stranded that way is a
// client whose call is never answered). The failure is followed by another
// look under r.mu: the same stream still standing means the connection is
// queued for the next, and any other stream is delivered to.
func (r *returns) put(name string, file *os.File) bool {
	for {
		r.mu.Lock()
		s := r.streams[name]
		if s == nil {
			r.waiting[name] = append(r.waiting[name], file)
			r.mu.Unlock()
			return false
		}
		r.mu.Unlock()
		if r.deliver(name, s, file) {
			return true
		}
		if r.deliverFailed != nil {
			r.deliverFailed(name)
		}
		r.mu.Lock()
		if r.streams[name] == s {
			r.waiting[name] = append(r.waiting[name], file)
			r.mu.Unlock()
			return false
		}
		r.mu.Unlock()
	}
}

// deliver sends FILE on S, answering false when S has ended (the file stays
// the holder's). The holder's copy stays open until the client received it
// (received).
func (r *returns) deliver(name string, s *stream, file *os.File) bool {
	s.send.Lock()
	defer s.send.Unlock()
	if s.done {
		return false
	}
	if _, _, err := s.conn.WriteMsgUnix([]byte{StatusOK}, syscall.UnixRights(int(file.Fd())), nil); err != nil {
		s.done = true
		return false
	}
	s.sent = append(s.sent, file)
	s.sentCount++
	return true
}

// errNothingSent is a client's receipt on a stream with nothing in flight.
var errNothingSent = errors.New("the client told of a connection received with none sent")

// received closes the holder's copy of the oldest connection sent on S, which
// its client now has.
func (s *stream) received() error {
	s.send.Lock()
	defer s.send.Unlock()
	if len(s.sent) == 0 {
		return errNothingSent
	}
	file := s.sent[0]
	s.sent = s.sent[1:]
	s.receivedCount++
	return file.Close()
}

// unreceived takes every connection sent on S and not told received, at the
// stream's end, leaving S with none.
func (s *stream) unreceived() []*os.File {
	s.send.Lock()
	defer s.send.Unlock()
	files := s.sent
	s.sent = nil
	return files
}

// requeue gives every connection sent on S and never told received to NAME's
// next stream, at S's end, and answers S's stats.
//
// A CONNECTION SENT AND NEVER RECEIVED IS THE NEXT SERVER'S, NEVER CLOSED. A
// client that received a connection told the holder so before anything else
// on the stream, so one its end found unreceived never reached its server:
// the client's stream socket closed with the descriptor still in its buffer,
// and the kernel discarded that copy as the socket died. The holder's copy is
// the connection's last, and closing it here reset the client's unread call
// (2026-12-15: a handed-back connection the departing daemon's own stream
// received and never read, reset at the stream's end, failed a merge gate).
// It is put again instead, delivered to the stream that stands or queued for
// the next, with its client's bytes still unread in the kernel.
func (r *returns) requeue(name string, s *stream) StreamStats {
	files := s.unreceived()
	for _, file := range files {
		r.put(name, file)
	}
	s.send.Lock()
	defer s.send.Unlock()
	return StreamStats{Sent: s.sentCount, Received: s.receivedCount, Requeued: len(files)}
}

// subscribe makes CONN NAME's accept stream, ending the one before it, sends
// every connection waiting, and holds the stream until its client asks to
// stop, half-closes, or the holder stops. READ is what its client wrote past
// the request line. It answers what the stream moved, and the client's
// breach of the stream or the failure reading it.
func (r *returns) subscribe(ctx context.Context, name string, conn *net.UnixConn, read []byte) (StreamStats, error) {
	s := &stream{conn: conn}
	r.mu.Lock()
	older := r.streams[name]
	r.streams[name] = s
	waiting := r.waiting[name]
	delete(r.waiting, name)
	r.mu.Unlock()
	if older != nil {
		r.end(older)
	}
	for i, file := range waiting {
		if !r.deliver(name, s, file) {
			r.mu.Lock()
			r.waiting[name] = append(waiting[i:], r.waiting[name]...)
			r.mu.Unlock()
			break
		}
	}
	stop := context.AfterFunc(ctx, func() { conn.Close() })
	defer stop()
	err := r.serveStream(ctx, name, s, read)
	r.mu.Lock()
	if r.streams[name] == s {
		delete(r.streams, name)
	}
	r.mu.Unlock()
	r.end(s)
	return r.requeue(name, s), err
}

// serveStream reads S's client, from what was READ already, until it
// closes: StreamReceived for each connection it took, StreamStop to end the
// stream, which then still reads its receipts. A half-close or close ends
// the stream, the holder's stop included; any other byte is a breach,
// answered.
func (r *returns) serveStream(ctx context.Context, name string, s *stream, read []byte) error {
	buf := make([]byte, 64)
	for {
		for _, b := range read {
			switch b {
			case StreamReceived:
				if rerr := s.received(); rerr != nil {
					return fmt.Errorf("the accept stream of %q: %w", name, rerr)
				}
			case StreamStop:
				r.end(s)
			default:
				return fmt.Errorf("the accept stream of %q sent %q, neither a receipt nor a stop", name, b)
			}
		}
		n, err := s.conn.Read(buf)
		read = buf[:n]
		if n > 0 {
			continue
		}
		if errors.Is(err, io.EOF) || (err != nil && ctx.Err() != nil) {
			return nil
		}
		if err != nil {
			return fmt.Errorf("read the accept stream of %q: %w", name, err)
		}
	}
}

// end ends S: nothing more is sent, and its client reads EOF.
func (r *returns) end(s *stream) {
	s.send.Lock()
	defer s.send.Unlock()
	if s.done {
		return
	}
	s.done = true
	_ = s.conn.CloseWrite()
}

// closeAll closes every connection still waiting, at the holder's exit.
func (r *returns) closeAll() {
	r.mu.Lock()
	defer r.mu.Unlock()
	for name, files := range r.waiting {
		for _, f := range files {
			f.Close()
		}
		delete(r.waiting, name)
	}
}

// timeZero clears a deadline.
var timeZero time.Time

// errNoFD is a return that carried no connection.
var errNoFD = errors.New("the request carried no connection")
