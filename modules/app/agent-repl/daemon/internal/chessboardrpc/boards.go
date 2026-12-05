package chessboardrpc

import (
	"context"
	"errors"
	"fmt"
	"sort"
	"sync"
	"time"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	chessboardv1 "agentrepl/proto/chessboard/v1"
	"agentrepl/proto/chessboard/v1/chessboardv1connect"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/h2cclient"
	"agent-repld/internal/inflight"
	"agent-repld/internal/unconfigured"
)

// EnvSocket overrides the service socket's default path, so a test harness
// can point the daemon and the service at a private socket without editing a
// command line. The daemon's --chessboard-socket beats it.
const EnvSocket = "AGENT_REPL_CHESSBOARD_SOCKET"

// Operations the client's records carry.
const (
	opAsk    = "daemon.chessboardrpc.ask"
	opWatch  = "daemon.chessboardrpc.watch"
	opSquare = "daemon.chessboardrpc.square"
	opBundle = "daemon.chessboardrpc.bundle"
)

// DefaultAskBound bounds one GetBoard ask. The service answers it at once (it
// registers the board and starts its resolution), so the only long ask is one
// made while the service restarts, which queues on the held socket until the
// replacement accepts. The bound is the time that wait may take before the
// board shows the service unreachable. UNMEASURED: every ask records its
// took_ms (opAsk, DEBUG), and this bound is to be re-sized from those records
// once a deploy has restarted the service under load.
const DefaultAskBound = 5 * time.Second

// InspectBound bounds one square click through the service: twice the
// service's own two-minute bound on a CEE call (internal/chessboard's
// callTimeout), which a click can spend after the service has started
// cee-webapp.
const InspectBound = 4 * time.Minute

// BundleBound bounds one bundle file read through the service: a file of a few
// hundred kilobytes over a local socket. UNMEASURED: every read records its
// took_ms (opBundle, DEBUG), and the bound is to be re-sized from those
// records.
const BundleBound = 10 * time.Second

// ErrSessionGone is a square click on a board whose session no longer holds
// its game.
var ErrSessionGone = errors.New("chessboardrpc: the CEE session no longer holds the game")

// ErrBackend is a square click the chess widget's backend gave no answer to,
// or that never reached the service.
var ErrBackend = errors.New("chessboardrpc: the chess widget's backend gave no answer")

// errNoWatchOpen is the watch ending before the service opened it.
var errNoWatchOpen = errors.New("chessboardrpc: the chess board service did not open its change watch")

// Deps are the client's collaborators.
type Deps struct {
	// RPC is the service's Connect client. Required.
	RPC chessboardv1connect.ChessBoardClient
	// CloseIdle closes the idle connections RPC holds, so the next call dials
	// fresh: a connection that ended is never reused, since the service behind
	// it may be the one that is going away (Dial answers it). Required.
	CloseIdle func()
	// Log is the daemon's global logger. Required.
	Log dlog.Logger
	// Life is the daemon's lifetime: it bounds every ask and ends Run.
	// Required.
	Life context.Context
	// AskBound is DefaultAskBound when zero.
	AskBound time.Duration
}

// Dial answers a service client over the unix socket at socketPath, and the
// function that closes its idle connections. Nothing is dialed until the
// first call.
func Dial(socketPath string) (chessboardv1connect.ChessBoardClient, func()) {
	transport := h2cclient.UnixTransport(socketPath, nil)
	return chessboardv1connect.NewChessBoardClient(httpClient(transport), "http://chessboard.uds"), transport.CloseIdleConnections
}

// Boards is the daemon's view of every board it has drawn: the latest state
// the service served for each, translated into the feed's bubble on demand.
//
// THE DAEMON NEVER SHOWS A STATE THE SERVICE DID NOT SERVE ON THE CONNECTION
// IT HOLDS. When the change watch ends, every drawn board is recorded
// unavailable ("the service is unreachable") before the watch reopens, and
// when the reopened watch reports it is open, each drawn board is asked for
// again, so a board is never shown from before a restart. The asks follow the
// open message, so no change falls between an ask and the watch.
type Boards struct {
	deps  Deps
	bound time.Duration

	mu sync.Mutex
	// boards is each drawn session's latest state.
	boards map[Session]*chessboardv1.BoardState
	// changed is every session whose bubble changed since the apply loop last
	// took it.
	changed map[Session]struct{}
	// wake is signalled when changed gains a session.
	wake chan struct{}
	// asks counts every ask under way, so Wait (and Run, when it stops) joins
	// them.
	asks sync.WaitGroup
}

// New builds the client.
func New(deps Deps) (*Boards, error) {
	switch {
	case deps.RPC == nil:
		return nil, errors.New("chessboardrpc: Deps.RPC is required")
	case deps.CloseIdle == nil:
		return nil, errors.New("chessboardrpc: Deps.CloseIdle is required")
	case deps.Log == nil:
		return nil, errors.New("chessboardrpc: Deps.Log is required")
	case deps.Life == nil:
		return nil, errors.New("chessboardrpc: Deps.Life is required")
	}
	bound := deps.AskBound
	if bound == 0 {
		bound = DefaultAskBound
	}
	return &Boards{
		deps:    deps,
		bound:   bound,
		boards:  map[Session]*chessboardv1.BoardState{},
		changed: map[Session]struct{}{},
		wake:    make(chan struct{}, 1),
	}, nil
}

// Board answers the bubble for a session as it stands, and asks the service
// for the board in the background: the board's state arrives on the watch,
// as every change to it does. A served board meets no unconfigured feature,
// so the workspace's Gaps are never told anything here.
func (b *Boards) Board(s Session, _ unconfigured.Gaps) *frontendv1.FeedChessBoard {
	b.mu.Lock()
	state, ok := b.boards[s]
	if !ok {
		state = preparingState(firstStep)
		b.boards[s] = state
	}
	out := bubbleOf(s, state)
	b.asks.Add(1)
	b.mu.Unlock()
	inflight.Go(func() {
		defer b.asks.Done()
		b.ask(s)
	})
	return out
}

// View answers a session's bubble as it stands without asking the service:
// what a re-publication after a change draws. A session never drawn is an
// invariant violation (only drawn boards change), and panics.
func (b *Boards) View(s Session) *frontendv1.FeedChessBoard {
	b.mu.Lock()
	defer b.mu.Unlock()
	state, ok := b.boards[s]
	if !ok {
		panic(fmt.Sprintf("chessboardrpc: View of session %v, which was never drawn", s))
	}
	return bubbleOf(s, state)
}

// Wait blocks until every ask under way has ended. Each is bounded, so Wait
// returns promptly.
func (b *Boards) Wait() { b.asks.Wait() }

// ask asks the service for a board. A served ask carries no state: THE WATCH
// IS THE ONE CHANNEL A BOARD'S STATE TRAVELS ON (follow), so an ask's answer
// can never land after a change the watch carried and overwrite it
// (2026-12-01: an answer saying "preparing" landed after the watch's
// "unavailable", and the board stayed preparing for good). A failure is
// recorded at ERROR and the board shows the service unreachable.
func (b *Boards) ask(s Session) {
	began := time.Now()
	ctx, cancel := context.WithTimeout(b.deps.Life, b.bound)
	defer cancel()
	log := b.deps.Log.With(dlog.Context{"cee_session_id": s.ID, "cee_game_id": s.GameID})
	resp, err := b.deps.RPC.GetBoard(ctx, connect.NewRequest(&chessboardv1.GetBoardRequest{
		BoardSession: s.named(),
	}))
	if err != nil {
		log.Error(opAsk, "the chess board service did not answer a board ask", dlog.Context{
			"cause": err.Error(), "code": connect.CodeOf(err).String(), "bound": b.bound.String(), "took_ms": time.Since(began).Milliseconds()})
		b.set(s, unavailableState(unreachableReason(err)))
		return
	}
	switch result := resp.Msg.GetResult().(type) {
	case *chessboardv1.GetBoardResponse_Success:
		log.Debug(opAsk, "the chess board service took a board ask; the board's state arrives on the watch", dlog.Context{"took_ms": time.Since(began).Milliseconds()})
	case *chessboardv1.GetBoardResponse_Error:
		detail := result.Error.GetInvalidSession().GetDetailText()
		log.Error(opAsk, "the chess board service refused a board ask", dlog.Context{"detail": detail})
		b.set(s, unavailableState("The chess board service refused the board: "+detail))
	default:
		log.Error(opAsk, "the chess board service answered a board ask with neither a state nor a refusal", nil)
		b.set(s, unavailableState("The chess board service gave no answer for the board."))
	}
}

// set records a board's state and, when that changes its bubble, marks the
// board changed.
func (b *Boards) set(s Session, state *chessboardv1.BoardState) {
	b.mu.Lock()
	defer b.mu.Unlock()
	if proto.Equal(b.boards[s], state) {
		return
	}
	b.boards[s] = state
	b.changed[s] = struct{}{}
	select {
	case b.wake <- struct{}{}:
	default:
	}
}

// markUnreachable records every drawn board unavailable, the service being
// unreachable.
func (b *Boards) markUnreachable(cause error) {
	b.mu.Lock()
	sessions := make([]Session, 0, len(b.boards))
	for s := range b.boards {
		sessions = append(sessions, s)
	}
	b.mu.Unlock()
	for _, s := range sessions {
		b.set(s, unavailableState(unreachableReason(cause)))
	}
}

// askAll asks the service for every drawn board again.
func (b *Boards) askAll() {
	b.mu.Lock()
	sessions := make([]Session, 0, len(b.boards))
	for s := range b.boards {
		sessions = append(sessions, s)
	}
	b.mu.Unlock()
	for _, s := range sessions {
		b.ask(s)
	}
}

// Changed blocks until at least one board's bubble has changed, and answers
// every changed session. It answers ctx's error when ctx ends first.
func (b *Boards) Changed(ctx context.Context) ([]Session, error) {
	for {
		b.mu.Lock()
		if len(b.changed) > 0 {
			out := make([]Session, 0, len(b.changed))
			for s := range b.changed {
				out = append(out, s)
			}
			b.changed = map[Session]struct{}{}
			b.mu.Unlock()
			sort.Slice(out, func(i, j int) bool {
				if out[i].ID != out[j].ID {
					return out[i].ID < out[j].ID
				}
				return out[i].GameID < out[j].GameID
			})
			return out, nil
		}
		b.mu.Unlock()
		select {
		case <-b.wake:
		case <-ctx.Done():
			return nil, ctx.Err()
		}
	}
}

// Run follows the service's change watch and hands every changed session to
// apply, until ctx ends. It returns only once every ask under way has ended,
// so the component that runs it stops with no board still asking. See Boards
// for what ends a watch and what reopens it. A watch that ends before the
// service opened it ends Run with an error, since reopening it at once would
// only spin.
func (b *Boards) Run(ctx context.Context, apply func([]Session)) error {
	ctx, cancel := context.WithCancel(ctx)
	applied := make(chan struct{})
	inflight.Standing(func() {
		defer close(applied)
		for {
			sessions, err := b.Changed(ctx)
			if err != nil {
				b.deps.Log.Info(opWatch, "stopped re-publishing chess boards: the daemon is standing down", dlog.Context{"cause": err.Error()})
				return
			}
			apply(sessions)
		}
	})
	defer func() { cancel(); <-applied; b.Wait() }()
	for {
		opened, answered, err := b.follow(ctx)
		if ctx.Err() != nil {
			return nil
		}
		// The next connection is a fresh one, never the one that ended.
		b.deps.CloseIdle()
		if !opened && !answered {
			b.deps.Log.Error(opWatch, "the chess board service's change watch ended before it opened; it is not reopened", dlog.Context{"cause": errString(err)})
			b.markUnreachable(fmt.Errorf("%w: %s", errNoWatchOpen, errString(err)))
			return fmt.Errorf("%w: %s", errNoWatchOpen, errString(err))
		}
		b.markUnreachable(fmt.Errorf("the change watch ended: %s", errString(err)))
		// A watch that opened and ended is the service restarting under it (a
		// deploy replacing its binary ends every stream it serves) and the
		// reopen is the designed handover, so the record is INFO.
		b.deps.Log.Info(opWatch, "the chess board service's change watch ended; its boards are unreachable until the watch is reopened", dlog.Context{"cause": errString(err), "opened": opened})
	}
}

// follow runs one watch connection and answers whether the service opened it,
// whether the service answered at all (it refused the watch with Unavailable,
// as a draining service does), and the error that ended it.
func (b *Boards) follow(ctx context.Context) (opened, answered bool, err error) {
	stream, err := b.deps.RPC.WatchChanges(ctx, connect.NewRequest(&chessboardv1.WatchChangesRequest{}))
	if err != nil {
		return false, false, err
	}
	defer func() { _ = stream.Close() }()
	for stream.Receive() {
		switch event := stream.Msg().GetEvent().(type) {
		case *chessboardv1.WatchChangesResponse_Opened:
			opened = true
			b.askAll()
		case *chessboardv1.WatchChangesResponse_Changed:
			s := sessionOfBoard(event.Changed.GetBoardSession())
			b.set(s, event.Changed.GetBoardState())
		default:
			b.deps.Log.Error(opWatch, "the chess board service sent a watch event this daemon does not name", nil)
		}
	}
	err = stream.Err()
	return opened, len(stream.ResponseHeader()) > 0, err
}

func errString(err error) string {
	if err == nil {
		return "the stream ended cleanly"
	}
	return err.Error()
}

// InspectSquare asks the service what the engine says about one square of a
// board's game, and answers cee-webapp's GetSquareEventsResponse whole. A
// failure wraps ErrSessionGone or ErrBackend.
func (b *Boards) InspectSquare(ctx context.Context, s Session, gamePoint int64, square uint32) ([]byte, error) {
	log := b.deps.Log.With(dlog.Context{"cee_session_id": s.ID, "cee_game_id": s.GameID, "game_point": gamePoint, "square": square})
	ctx, cancel := context.WithTimeout(ctx, InspectBound)
	defer cancel()
	resp, err := b.deps.RPC.InspectSquare(ctx, connect.NewRequest(&chessboardv1.InspectSquareRequest{
		BoardSession: s.named(),
		GamePoint:    gamePoint,
		Square:       square,
	}))
	if err != nil {
		log.Error(opSquare, "the chess board service did not answer a square click", dlog.Context{"cause": err.Error(), "code": connect.CodeOf(err).String(), "bound": InspectBound.String()})
		return nil, fmt.Errorf("%w: the chess board service is unreachable: %v", ErrBackend, err)
	}
	switch result := resp.Msg.GetResult().(type) {
	case *chessboardv1.InspectSquareResponse_Success:
		return result.Success.GetCeeSquareEventsResponse(), nil
	case *chessboardv1.InspectSquareResponse_Error:
		switch cause := result.Error.GetCause().(type) {
		case *chessboardv1.InspectSquareError_SessionGone:
			return nil, fmt.Errorf("%w: %s", ErrSessionGone, cause.SessionGone.GetDetailText())
		case *chessboardv1.InspectSquareError_BackendUnreachable:
			return nil, fmt.Errorf("%w: %s", ErrBackend, cause.BackendUnreachable.GetDetailText())
		}
	}
	log.Error(opSquare, "the chess board service answered a square click with no outcome this daemon names", nil)
	return nil, fmt.Errorf("%w: the chess board service answered with no outcome this daemon names", ErrBackend)
}
