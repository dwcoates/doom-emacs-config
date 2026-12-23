package chessboard

import (
	"context"
	"errors"
	"fmt"
	"net/http"
	"os"
	"path/filepath"
	"sort"
	"sync"
	"time"

	"google.golang.org/protobuf/proto"

	chessboardv1 "zettel/proto/chessboard/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/inflight"
)

// callTimeout bounds one CEE call: a widget resolution walks the whole game
// tree, which a large analysis makes slow but never this slow.
const callTimeout = 2 * time.Minute

// Deps is what Boards needs from its host.
type Deps struct {
	// Log is the service's global logger. Required.
	Log dlog.Logger
	// Run runs the backend's commands (npm, go, pkill, gns). Required;
	// production binds internal/scriptrunner.
	Run Runner
	// Getenv reads the service's environment, for the checkout. Required.
	Getenv func(string) string
	// PluginDir is the gns cee plugin's install directory. Required.
	PluginDir string
	// HTTP makes the CEE calls. Required.
	HTTP *http.Client
	// Life is the service's lifetime: it bounds every readying run and CEE
	// call. Required.
	Life context.Context
	// Telemetry counts each finished resolution. Required.
	Telemetry Telemetry
}

// The outcomes a finished resolution has, as Telemetry counts them.
const (
	// OutcomeReady is a resolution that left the board ready to mount.
	OutcomeReady = "ready"
	// OutcomeUnavailable is a resolution that left the board unavailable.
	OutcomeUnavailable = "unavailable"
)

// Telemetry is the service's metrics, as Boards reports to them
// (internal/chessboardmetrics implements it).
type Telemetry interface {
	// CountResolution counts one finished resolution by its outcome
	// (OutcomeReady or OutcomeUnavailable).
	CountResolution(outcome string)
}

// Boards is every board's state, keyed by its session. A board is resolved
// when it is first drawn and again on every later draw that finds it at rest,
// so a board drawn from history after its session has gone shows as
// unavailable rather than as the last widget it had.
type Boards struct {
	deps    Deps
	backend *backend

	mu sync.Mutex
	// boards is each session's state.
	boards map[Session]*board
	// watchers is every open change watch (Watch).
	watchers map[*Watcher]struct{}
	// resolutions counts every resolution goroutine under way, so Wait (and
	// the service's stop) joins them: no resolution outlives the boards'
	// owner, writing into a plugin dir or checkout its owner is tearing down.
	resolutions sync.WaitGroup
	// settled is told each session whose resolution ended, after its body is
	// recorded. nil in production; a test waits on it, because a resolution
	// that changes nothing publishes nothing to wait on.
	settled func(Session)
}

// board is one session's state.
type board struct {
	// state is the board's state as it stands.
	state *chessboardv1.BoardState
	// resolving is set while a resolution of this board is under way.
	resolving bool
}

// Change is one board whose state changed, and the state it changed to.
type Change struct {
	Session Session
	State   *chessboardv1.BoardState
}

// New builds the boards.
func New(deps Deps) (*Boards, error) {
	switch {
	case deps.Log == nil:
		return nil, errors.New("chessboard: Deps.Log is required")
	case deps.Run == nil:
		return nil, errors.New("chessboard: Deps.Run is required")
	case deps.Getenv == nil:
		return nil, errors.New("chessboard: Deps.Getenv is required")
	case deps.PluginDir == "":
		return nil, errors.New("chessboard: Deps.PluginDir is required")
	case deps.HTTP == nil:
		return nil, errors.New("chessboard: Deps.HTTP is required")
	case deps.Life == nil:
		return nil, errors.New("chessboard: Deps.Life is required")
	case deps.Telemetry == nil:
		return nil, errors.New("chessboard: Deps.Telemetry is required")
	}
	b := &Boards{
		deps:     deps,
		boards:   map[Session]*board{},
		watchers: map[*Watcher]struct{}{},
	}
	b.backend = &backend{
		log:       deps.Log,
		run:       deps.Run,
		getenv:    deps.Getenv,
		pluginDir: deps.PluginDir,
		onStep:    b.onStep,
		life:      deps.Life,
	}
	return b, nil
}

// Board takes an ask for a session's board: it starts resolving the board when
// no resolution of it is under way, and announces the board's state as it
// stands to every open watch. THE WATCH IS THE ONE CHANNEL A STATE TRAVELS ON:
// Board answers no state, so an ask's answer can never land after a change
// the watch carried and overwrite it (2026-12-01: an ask answered "preparing"
// after the watch had sent "unavailable", and the daemon's board stayed
// preparing for good).
func (b *Boards) Board(s Session) {
	b.mu.Lock()
	defer b.mu.Unlock()
	e, ok := b.boards[s]
	if !ok {
		e = &board{state: preparing(stepGettingReady)}
		b.boards[s] = e
	}
	if !e.resolving {
		e.resolving = true
		b.resolutions.Add(1)
		inflight.Go(func() {
			defer b.resolutions.Done()
			b.resolve(s)
		})
	}
	b.announceLocked(s, e)
}

// Watch opens a change watch: every board whose state changes after it opens
// is handed to its Changed. It sends nothing at its start, so the watch is
// scoped to its caller's connection and a caller that reconnects asks for
// each board it holds again (Board). Close it when the caller goes away.
func (b *Boards) Watch() *Watcher {
	w := &Watcher{boards: b, pending: map[Session]*chessboardv1.BoardState{}, wake: make(chan struct{}, 1)}
	b.mu.Lock()
	b.watchers[w] = struct{}{}
	b.mu.Unlock()
	return w
}

// Watcher is one open change watch.
type Watcher struct {
	boards *Boards
	// pending is every session whose state changed since Changed last
	// answered, with its latest state. Guarded by boards.mu.
	pending map[Session]*chessboardv1.BoardState
	// wake is signalled when pending gains a session.
	wake chan struct{}
}

// Changed blocks until at least one board's state has changed, and answers
// every changed board with its latest state, ordered by session. It answers
// ctx's error when ctx ends first.
func (w *Watcher) Changed(ctx context.Context) ([]Change, error) {
	b := w.boards
	for {
		b.mu.Lock()
		if len(w.pending) > 0 {
			out := make([]Change, 0, len(w.pending))
			for s, state := range w.pending {
				out = append(out, Change{Session: s, State: state})
			}
			w.pending = map[Session]*chessboardv1.BoardState{}
			b.mu.Unlock()
			sort.Slice(out, func(i, j int) bool {
				if out[i].Session.ID != out[j].Session.ID {
					return out[i].Session.ID < out[j].Session.ID
				}
				return out[i].Session.GameID < out[j].Session.GameID
			})
			return out, nil
		}
		b.mu.Unlock()
		select {
		case <-w.wake:
		case <-ctx.Done():
			return nil, ctx.Err()
		}
	}
}

// Close ends the watch: the boards stop recording changes for it.
func (w *Watcher) Close() {
	w.boards.mu.Lock()
	defer w.boards.mu.Unlock()
	delete(w.boards.watchers, w)
}

// Wait blocks until every resolution under way has ended. Each one is bounded
// by Deps.Life, so ending Life makes Wait return promptly.
func (b *Boards) Wait() {
	b.resolutions.Wait()
}

// resolve readies the backend and fetches the session's widget data, then
// settles the board.
func (b *Boards) resolve(s Session) {
	log := b.deps.Log.With(dlog.Context{"cee_session_id": s.ID, "cee_game_id": s.GameID})
	srv, f := b.backend.ensure(b.deps.Life)
	if f != nil {
		b.settle(s, unavailable(f.reason))
		return
	}
	b.setIfPreparing(s, stepLoadingGame)
	ctx, cancel := context.WithTimeout(b.deps.Life, callTimeout)
	defer cancel()
	poll, f := b.backend.pollSession(ctx, srv.checkout, s)
	if f != nil {
		b.settle(s, unavailable(f.reason))
		return
	}
	if !poll.live {
		log.Info(opBoard, "the board's CEE session no longer holds its game; the board is unavailable", dlog.Context{"poll": poll.account})
		b.settle(s, unavailable(fmt.Sprintf("CEE session %s no longer holds game %s.", s.ID, s.GameID)))
		return
	}
	widget, err := getWidget(ctx, b.deps.HTTP, srv.baseURL, s)
	switch {
	case errors.Is(err, errSessionGone):
		log.Info(opBoard, "the board's widget read found its CEE session gone; the board is unavailable", dlog.Context{"cause": err.Error()})
		b.settle(s, unavailable(fmt.Sprintf("CEE session %s no longer holds game %s.", s.ID, s.GameID)))
	case err != nil:
		log.Error(opBoard, "cee-webapp did not answer the board's widget request", dlog.Context{"cause": err.Error(), "url": srv.baseURL})
		b.settle(s, unavailable("The chess widget's backend did not answer: "+err.Error()))
	default:
		log.Info(opBoard, "the board's widget data arrived; the board is ready", dlog.Context{"widget_bytes": len(widget), "widget_stamp": srv.widgetStamp})
		b.settle(s, ready(&chessboardv1.BoardStateReady{
			CeeWebWidget:       widget,
			WidgetStamp:        srv.widgetStamp,
			ScriptFileName:     WidgetScript,
			StylesheetFileName: WidgetStylesheet,
			RootGamePoint:      poll.root,
		}))
	}
}

// settle records a board's resolved body, ending its resolution.
func (b *Boards) settle(s Session, state *chessboardv1.BoardState) {
	b.mu.Lock()
	e := b.boards[s]
	e.resolving = false
	b.setLocked(s, e, state)
	outcome := OutcomeUnavailable
	if state.GetReady() != nil {
		outcome = OutcomeReady
	}
	b.deps.Telemetry.CountResolution(outcome)
	settled := b.settled
	b.mu.Unlock()
	if settled != nil {
		settled(s)
	}
}

// setIfPreparing shows a step on a board that is still preparing; a board that
// is already drawn keeps its body while it is re-resolved.
func (b *Boards) setIfPreparing(s Session, step string) {
	b.mu.Lock()
	defer b.mu.Unlock()
	e := b.boards[s]
	if e.state.GetPreparing() != nil {
		b.setLocked(s, e, preparing(step))
	}
}

// onStep shows a readying run's step on every board still preparing.
func (b *Boards) onStep(step string) {
	b.mu.Lock()
	defer b.mu.Unlock()
	for s, e := range b.boards {
		if e.state.GetPreparing() != nil && e.resolving {
			b.setLocked(s, e, preparing(step))
		}
	}
}

// setLocked replaces a board's state and, when that changes it, records the
// change for every open watch. Called with mu held.
func (b *Boards) setLocked(s Session, e *board, state *chessboardv1.BoardState) {
	if proto.Equal(e.state, state) {
		return
	}
	e.state = state
	b.announceLocked(s, e)
}

// announceLocked records a board's state as it stands for every open watch,
// changed or not: what an ask answers, and what a change carries. Each watch
// holds only a board's latest state, so an announcement never carries an older
// state than one the watch sent before it. Called with mu held.
func (b *Boards) announceLocked(s Session, e *board) {
	for w := range b.watchers {
		w.pending[s] = e.state
		select {
		case w.wake <- struct{}{}:
		default:
		}
	}
}

// ErrSessionGone is a square click on a board whose session no longer holds
// its game.
var ErrSessionGone = errSessionGone

// ErrBackend is a square click the backend gave no answer to.
var ErrBackend = errors.New("chessboard: the chess widget's backend gave no answer")

// InspectSquare asks cee-webapp what the engine says about one square of a
// board's game, and answers the GetSquareEventsResponse whole. The singleton
// is ensured on every click (it is reused when live, which is the common
// case), so a stopped backend is restarted by the click rather than failing
// it. A failure wraps ErrSessionGone or ErrBackend.
func (b *Boards) InspectSquare(ctx context.Context, s Session, gamePoint int64, square uint32) ([]byte, error) {
	log := b.deps.Log.With(dlog.Context{"cee_session_id": s.ID, "cee_game_id": s.GameID, "game_point": gamePoint, "square": square})
	url, f := b.backend.webappURL(ctx)
	if f != nil {
		return nil, fmt.Errorf("%w: %s", ErrBackend, f.reason)
	}
	ctx, cancel := context.WithTimeout(ctx, callTimeout)
	defer cancel()
	answer, err := getSquareEvents(ctx, b.deps.HTTP, url, s, gamePoint, square)
	switch {
	case errors.Is(err, errSessionGone):
		log.Info(opSquare, "a square was clicked on a board whose CEE session no longer holds its game", dlog.Context{"cause": err.Error()})
		return nil, err
	case err != nil:
		log.Error(opSquare, "cee-webapp did not answer a square click", dlog.Context{"cause": err.Error(), "url": url})
		return nil, fmt.Errorf("%w: %v", ErrBackend, err)
	}
	log.Debug(opSquare, "cee-webapp answered a square click", dlog.Context{"answer_bytes": len(answer)})
	return answer, nil
}

// ErrBundleNotServed is a bundle file the service does not serve: another
// build's stamp, a name the build does not name, or no build yet.
var ErrBundleNotServed = errors.New("chessboard: the bundle file is not the current build's")

// ErrBundleMissing is a bundle file the current build lost on disk.
var ErrBundleMissing = errors.New("chessboard: the current widget build is missing a bundle file")

// ReadBundleFile answers one file of the widget build the backend last
// served. A stale stamp or any other name is ErrBundleNotServed; the daemon
// answers it as a 404 a page re-reading its board's current names never asks
// for.
func (b *Boards) ReadBundleFile(stamp, name string) ([]byte, error) {
	built, ok := b.backend.builtWidget()
	if !ok || stamp != built.widgetStamp || (name != WidgetScript && name != WidgetStylesheet) {
		b.deps.Log.Info(opBundle, "refused a chess widget bundle request for no current build file", dlog.Context{
			"stamp": stamp, "name": name, "current_stamp": built.widgetStamp,
		})
		return nil, fmt.Errorf("%w: stamp %q, file %q", ErrBundleNotServed, stamp, name)
	}
	path := filepath.Join(built.widgetDist, name)
	content, err := os.ReadFile(path)
	if err != nil {
		b.deps.Log.Error(opBundle, "the current chess widget build is missing a bundle file", dlog.Context{"path": path, "cause": err.Error()})
		return nil, fmt.Errorf("%w: %v", ErrBundleMissing, err)
	}
	return content, nil
}

// RecoverBuilt is the service's boot recovery of what a restart loses: the
// widget build the previous run served. It reads the checkout's widget output
// and, when it stands under the stamp of its current sources, serves it, so a
// bundle URL a feed row drew before the restart resolves again before any
// board does. A machine with no checkout, or no build yet, recovers nothing.
func (b *Boards) RecoverBuilt() {
	checkout, err := resolveCheckout(b.deps.Getenv)
	if err != nil {
		b.deps.Log.Info(opBackend, "no explanation-engine checkout to recover a widget build from", dlog.Context{"cause": err.Error()})
		return
	}
	cli := filepath.Join(checkout, cliDir)
	stamp, err := widgetStamp(cli)
	if err != nil {
		b.deps.Log.Error(opBackend, "the checkout's widget sources could not be read to recover its build", dlog.Context{"cli_dir": cli, "cause": err.Error()})
		return
	}
	dist := widgetDist(cli)
	if !widgetBuilt(dist, stamp) {
		b.deps.Log.Info(opBackend, "the checkout's widget is not built under its current sources; nothing to recover", dlog.Context{"stamp": stamp, "dist": dist})
		return
	}
	b.backend.recover(serving{checkout: checkout, widgetStamp: stamp, widgetDist: dist})
	b.deps.Log.Info(opBackend, "recovered the checkout's widget build", dlog.Context{"stamp": stamp, "dist": dist})
}

// preparing composes the progress state.
func preparing(step string) *chessboardv1.BoardState {
	return &chessboardv1.BoardState{State: &chessboardv1.BoardState_Preparing{Preparing: &chessboardv1.BoardStatePreparing{StepText: step}}}
}

// unavailable composes the unavailable state.
func unavailable(reason string) *chessboardv1.BoardState {
	return &chessboardv1.BoardState{State: &chessboardv1.BoardState_Unavailable{Unavailable: &chessboardv1.BoardStateUnavailable{ReasonText: reason}}}
}

// ready composes the ready state.
func ready(r *chessboardv1.BoardStateReady) *chessboardv1.BoardState {
	return &chessboardv1.BoardState{State: &chessboardv1.BoardState_Ready{Ready: r}}
}
