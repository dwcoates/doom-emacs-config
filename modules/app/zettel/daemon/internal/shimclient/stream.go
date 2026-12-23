package shimclient

import (
	"context"
	"io"
	"sync"
	"zettel/daemon/internal/inflight"

	"connectrpc.com/connect"
)

// mappedStream is one Connect server stream, projected onto the type its
// consumer wants. Recv returns io.EOF ONLY when the producer ended the stream;
// a transport failure is that failure's error, and the CONSUMER decides
// whether an end without a terminal frame was legal.
type mappedStream[W any, T any] struct {
	procedure string
	stream    *connect.ServerStreamForClient[W]
	project   func(*W) (T, error)
	// cancel ends the underlying request. Closing a still-live server stream
	// must never block draining a producer that has not finished, so the
	// request is canceled BEFORE the connection is closed.
	cancel    context.CancelFunc
	closeOnce sync.Once
}

// Recv blocks for the next frame.
func (m *mappedStream[W, T]) Recv() (T, error) {
	var zero T
	if !m.stream.Receive() {
		if err := m.stream.Err(); err != nil {
			return zero, receiveFailure(err)
		}
		return zero, io.EOF
	}
	return m.project(m.stream.Msg())
}

// receiveFailure is the error a mid-run receive failure is returned as. The
// shim's own unavailable answer means what it means on an open
// (answeredStoreUnreachable): the shim's read of the store gave up and the
// shim records it as its own fault. It is marked ErrStoreUnreachable exactly
// as refusedOpen marks a refused open, so the consumer tells the store's
// outage apart from any other mid-run end. Every other failure is returned
// as it came.
func receiveFailure(err error) error {
	if answeredStoreUnreachable(err) {
		return storeUnreachable(err)
	}
	return err
}

// Close ends the stream from this side. Closing twice is harmless: a consumer
// that closes on its own and a supervisor tearing the link down both do it.
//
// THE CANCEL IS WHAT ENDS IT; the drain is asynchronous. Connect's own Close
// reads the response body to its end, and a standing watch has a RECEIVER
// goroutine already blocked reading that same body: two readers on one body
// is a deadlock, and the caller tearing a session down would wait on it
// forever (a KillWorkspace that never answers). Cancelling the request is
// synchronous and is what actually stops the stream; the body's drain is left
// to run on its own, exactly as the fleet's re-open already does.
func (m *mappedStream[W, T]) Close() {
	m.closeOnce.Do(func() {
		m.cancel()
		// The close only releases a transport the caller already cancelled;
		// it changes nothing anything observes, and a peer that never
		// answers would hold it open, so it is not counted.
		inflight.Standing(func() { _ = m.stream.Close() })
	})
}
