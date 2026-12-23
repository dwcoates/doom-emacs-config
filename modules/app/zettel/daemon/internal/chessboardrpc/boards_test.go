package chessboardrpc

import (
	"context"
	"errors"
	"net/http"
	"net/http/httptest"
	"path/filepath"
	"strings"
	"testing"
	"time"

	"connectrpc.com/connect"

	chessboardv1 "zettel/proto/chessboard/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/tempdirs/tempdirstest"
	"zettel/daemon/internal/unconfigured"
)

func readyState(widget string) *chessboardv1.BoardState {
	return &chessboardv1.BoardState{State: &chessboardv1.BoardState_Ready{Ready: &chessboardv1.BoardStateReady{
		CeeWebWidget: []byte(widget), WidgetStamp: "abc", ScriptFileName: "w.js", StylesheetFileName: "w.css", RootGamePoint: 3,
	}}}
}

// changes collects the batches Run hands apply.
func collect(applied chan []Session) func([]Session) {
	return func(s []Session) { applied <- s }
}

func waitApplied(t *testing.T, applied chan []Session) []Session {
	t.Helper()
	select {
	case got := <-applied:
		return got
	case <-time.After(testWait):
		t.Fatal("no change was applied")
		return nil
	}
}

func runBoards(t *testing.T, f *boardsFixture, apply func([]Session)) (stop func() error) {
	t.Helper()
	ctx, cancel := context.WithCancel(context.Background())
	done := make(chan error, 1)
	go func() { done <- f.boards.Run(ctx, apply) }()
	return func() error {
		cancel()
		select {
		case err := <-done:
			return err
		case <-time.After(testWait):
			t.Fatal("Run did not return")
			return nil
		}
	}
}

func TestNewRefusesMissingDeps(t *testing.T) {
	f := newBoardsFixture(t)
	full := Deps{RPC: f.boards.deps.RPC, CloseIdle: func() {}, Log: dlog.NewTestLogger(), Life: context.Background()}
	tests := []struct {
		name  string
		strip func(*Deps)
	}{
		{name: "rpc", strip: func(d *Deps) { d.RPC = nil }},
		{name: "close idle", strip: func(d *Deps) { d.CloseIdle = nil }},
		{name: "log", strip: func(d *Deps) { d.Log = nil }},
		{name: "life", strip: func(d *Deps) { d.Life = nil }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			deps := full
			tt.strip(&deps)

			// Act.
			_, err := New(deps)

			// Assert.
			if err == nil {
				t.Fatalf("New without %s succeeded", tt.name)
			}
		})
	}
}

func TestAFirstDrawShowsPreparingAndTheServicesStateArrivesOnTheWatch(t *testing.T) {
	// Arrange: the watch opens, so an ask made before it is asked again and announced.
	f := newBoardsFixture(t)
	f.svc.answer[testSession] = readyState("w")
	applied := make(chan []Session, 8)
	f.svc.watch = func(ctx context.Context, send func(*chessboardv1.WatchChangesResponse) error) error {
		_ = send(&chessboardv1.WatchChangesResponse{Event: &chessboardv1.WatchChangesResponse_Opened{Opened: &chessboardv1.WatchChangesOpened{}}})
		<-ctx.Done()
		return nil
	}
	stop := runBoards(t, f, collect(applied))
	defer stop()

	// Act.
	first := f.boards.Board(testSession, unconfigured.NoWorkspace{})
	got := waitApplied(t, applied)

	// Assert.
	if first.GetPreparing().GetStep().GetText() != firstStep {
		t.Fatalf("first draw = %v, want the first step", first)
	}
	if len(got) != 1 || got[0] != testSession || f.boards.View(testSession).GetReady() == nil {
		t.Fatalf("applied %v, view %v; want the board's session, now ready", got, f.boards.View(testSession))
	}
}

// AN ASK'S ANSWER SETS NO STATE: the watch is the one channel a board's state
// travels on, so an answer that lands after a change the watch carried cannot
// overwrite it (2026-12-01: a "preparing" answer landed after the watch's
// "unavailable" and the board stayed preparing).
func TestAnAsksAnswerSetsNoStateOnlyTheWatchDoes(t *testing.T) {
	// Arrange: a drawn board the watch has shown ready; the service announces nothing on the next ask.
	f := newBoardsFixture(t)
	applied := make(chan []Session, 8)
	f.svc.watch = func(ctx context.Context, send func(*chessboardv1.WatchChangesResponse) error) error {
		_ = send(&chessboardv1.WatchChangesResponse{Event: &chessboardv1.WatchChangesResponse_Opened{Opened: &chessboardv1.WatchChangesOpened{}}})
		_ = send(&chessboardv1.WatchChangesResponse{Event: &chessboardv1.WatchChangesResponse_Changed{Changed: &chessboardv1.WatchChangesChanged{
			BoardSession: testSession.named(), BoardState: readyState("w"),
		}}})
		<-ctx.Done()
		return nil
	}
	f.boards.Board(testSession, unconfigured.NoWorkspace{})
	stop := runBoards(t, f, collect(applied))
	defer stop()
	for f.boards.View(testSession).GetReady() == nil {
		waitApplied(t, applied)
	}
	before := len(f.svc.askedSessions())

	// Act: another ask, answered as served, carrying no state.
	f.boards.Board(testSession, unconfigured.NoWorkspace{})
	f.svc.awaitAsks(t, before+1)
	f.boards.Wait()

	// Assert: the board still shows what the watch last carried.
	if string(f.boards.View(testSession).GetReady().GetWidget().GetCeeWebWidget()) != "w" {
		t.Fatalf("view = %v, want the watch's ready state kept", f.boards.View(testSession))
	}
}

func TestAnAskTheServiceCannotAnswerShowsTheBoardUnreachableAndLogsIt(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.svc.getBoard = func(*chessboardv1.GetBoardRequest) (*chessboardv1.GetBoardResponse, error) {
		return nil, connect.NewError(connect.CodeUnavailable, errString2("down"))
	}

	// Act.
	f.boards.Board(testSession, unconfigured.NoWorkspace{})
	f.boards.Wait()

	// Assert.
	got := f.boards.View(testSession).GetUnavailable().GetReason().GetText()
	if !strings.HasPrefix(got, "The chess board service is unreachable: ") {
		t.Fatalf("view reason = %q, want the unreachable line", got)
	}
	for _, rec := range f.log.Records() {
		if rec.Level == "error" && rec.Operation == opAsk && rec.Context["cee_session_id"] == "agent-a" {
			return
		}
	}
	t.Fatalf("no ERROR %s record naming the session in %+v", opAsk, f.log.Records())
}

func TestAnAskTheServiceRefusesShowsTheRefusalAndLogsIt(t *testing.T) {
	tests := []struct {
		name   string
		answer *chessboardv1.GetBoardResponse
		want   string
	}{
		{name: "an invalid session", want: "The chess board service refused the board: bad ids", answer: &chessboardv1.GetBoardResponse{Result: &chessboardv1.GetBoardResponse_Error{
			Error: &chessboardv1.GetBoardError{Cause: &chessboardv1.GetBoardError_InvalidSession{InvalidSession: &chessboardv1.GetBoardErrorInvalidSession{DetailText: "bad ids"}}}}}},
		{name: "no outcome at all", want: "The chess board service gave no answer for the board.", answer: &chessboardv1.GetBoardResponse{}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newBoardsFixture(t)
			f.svc.getBoard = func(*chessboardv1.GetBoardRequest) (*chessboardv1.GetBoardResponse, error) { return tt.answer, nil }

			// Act.
			f.boards.Board(testSession, unconfigured.NoWorkspace{})
			f.boards.Wait()

			// Assert.
			if got := f.boards.View(testSession).GetUnavailable().GetReason().GetText(); got != tt.want {
				t.Fatalf("view reason = %q, want %q", got, tt.want)
			}
			for _, rec := range f.log.Records() {
				if rec.Level == "error" && rec.Operation == opAsk {
					return
				}
			}
			t.Fatalf("no ERROR %s record in %+v", opAsk, f.log.Records())
		})
	}
}

func TestViewOfANeverDrawnSessionPanics(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	defer func() {
		// Assert.
		if recover() == nil {
			t.Fatal("View of a never-drawn session did not panic")
		}
	}()

	// Act.
	f.boards.View(testSession)
}

func TestAnOpenedWatchAsksForEveryDrawnBoardAgain(t *testing.T) {
	// Arrange: a board drawn before the watch opens, and a service that keeps its watch.
	f := newBoardsFixture(t)
	f.svc.answer[testSession] = readyState("w")
	f.boards.Board(testSession, unconfigured.NoWorkspace{})
	f.boards.Wait()
	before := len(f.svc.askedSessions())
	opened := make(chan struct{})
	f.svc.watch = func(ctx context.Context, send func(*chessboardv1.WatchChangesResponse) error) error {
		_ = send(&chessboardv1.WatchChangesResponse{Event: &chessboardv1.WatchChangesResponse_Opened{Opened: &chessboardv1.WatchChangesOpened{}}})
		close(opened)
		<-ctx.Done()
		return nil
	}

	// Act.
	stop := runBoards(t, f, func([]Session) {})
	<-opened
	f.svc.awaitAsks(t, before+1)
	err := stop()

	// Assert: Run returned only after its asks ended, so the count is final.
	if err != nil {
		t.Fatalf("Run() = %v", err)
	}
	if after := f.svc.askedSessions(); len(after) != before+1 || after[len(after)-1] != testSession {
		t.Fatalf("asked %v after the open, want one more ask of the drawn board (before: %d)", after, before)
	}
}

func TestAChangeOnTheWatchIsRecordedAndApplied(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.boards.Board(testSession, unconfigured.NoWorkspace{})
	f.boards.Wait()
	applied := make(chan []Session, 8)
	f.svc.watch = func(ctx context.Context, send func(*chessboardv1.WatchChangesResponse) error) error {
		_ = send(&chessboardv1.WatchChangesResponse{Event: &chessboardv1.WatchChangesResponse_Changed{Changed: &chessboardv1.WatchChangesChanged{
			BoardSession: testSession.named(), BoardState: readyState("later"),
		}}})
		<-ctx.Done()
		return nil
	}

	// Act.
	stop := runBoards(t, f, collect(applied))
	defer stop()
	var got []Session
	for string(f.boards.View(testSession).GetReady().GetWidget().GetCeeWebWidget()) != "later" {
		got = waitApplied(t, applied)
	}

	// Assert: the change that showed the widget was applied for the board's session.
	if len(got) != 1 || got[0] != testSession {
		t.Fatalf("applied %v, want the board's session", got)
	}
}

func TestAWatchThatEndedAfterOpeningMarksEveryBoardUnreachableThenReopens(t *testing.T) {
	// Arrange: the first watch opens and ends, the second opens and stays.
	f := newBoardsFixture(t)
	f.svc.answer[testSession] = readyState("w")
	f.boards.Board(testSession, unconfigured.NoWorkspace{})
	f.boards.Wait()
	applied := make(chan []Session, 16)
	secondOpened := make(chan struct{})
	f.svc.watch = func(ctx context.Context, send func(*chessboardv1.WatchChangesResponse) error) error {
		f.svc.mu.Lock()
		n := f.svc.watches
		f.svc.mu.Unlock()
		_ = send(&chessboardv1.WatchChangesResponse{Event: &chessboardv1.WatchChangesResponse_Opened{Opened: &chessboardv1.WatchChangesOpened{}}})
		if n == 1 {
			return connect.NewError(connect.CodeUnavailable, errString2("restarting"))
		}
		close(secondOpened)
		<-ctx.Done()
		return nil
	}

	// Act.
	stop := runBoards(t, f, collect(applied))
	<-secondOpened
	f.svc.awaitAsks(t, 3)
	err := stop()

	// Assert: the board went unreachable between the watches, then was asked for again.
	if err != nil {
		t.Fatalf("Run() = %v", err)
	}
	asked := f.svc.askedSessions()
	if len(asked) < 3 {
		t.Fatalf("asked %v, want the draw's ask and one ask per opened watch", asked)
	}
	select {
	case <-f.closeIdles:
	default:
		t.Fatal("the client reopened the watch without closing its idle connections")
	}
	sawUnreachable := false
	for _, rec := range f.log.Records() {
		if rec.Level == "info" && rec.Operation == opWatch && strings.Contains(rec.Message, "unreachable until the watch is reopened") {
			sawUnreachable = true
		}
	}
	if !sawUnreachable {
		t.Fatalf("no INFO %s record of the ended watch in %+v", opWatch, f.log.Records())
	}
}

func TestAWatchThatEndsBeforeOpeningEndsRunWithAnErrorAndMarksBoardsUnreachable(t *testing.T) {
	// Arrange: a service nothing listens for, so the watch fails with no answer from it; a board is drawn first.
	f := newBoardsFixture(t)
	f.svc.answer[testSession] = readyState("w")
	f.boards.Board(testSession, unconfigured.NoWorkspace{})
	f.boards.Wait()
	rpc, closeIdle := Dial(filepath.Join(tempdirstest.ShortDir(t, "cbnone"), "absent.sock"))
	f.boards.deps.RPC, f.boards.deps.CloseIdle = rpc, closeIdle

	// Act.
	err := f.boards.Run(context.Background(), func([]Session) {})

	// Assert.
	if !errors.Is(err, errNoWatchOpen) {
		t.Fatalf("Run() = %v, want errNoWatchOpen", err)
	}
	if got := f.boards.View(testSession).GetUnavailable().GetReason().GetText(); !strings.HasPrefix(got, "The chess board service is unreachable: ") {
		t.Fatalf("view reason = %q, want the unreachable line", got)
	}
	for _, rec := range f.log.Records() {
		if rec.Level == "error" && rec.Operation == opWatch {
			return
		}
	}
	t.Fatalf("no ERROR %s record in %+v", opWatch, f.log.Records())
}

func TestInspectSquareMapsEachOutcome(t *testing.T) {
	tests := []struct {
		name    string
		answer  *chessboardv1.InspectSquareResponse
		err     error
		want    string
		wantErr error
	}{
		{name: "an answer relayed whole", want: "\x08\x01", answer: &chessboardv1.InspectSquareResponse{Result: &chessboardv1.InspectSquareResponse_Success{
			Success: &chessboardv1.InspectSquareSuccess{CeeSquareEventsResponse: []byte{0x08, 0x01}}}}},
		{name: "a session gone", wantErr: ErrSessionGone, answer: &chessboardv1.InspectSquareResponse{Result: &chessboardv1.InspectSquareResponse_Error{
			Error: &chessboardv1.InspectSquareError{Cause: &chessboardv1.InspectSquareError_SessionGone{SessionGone: &chessboardv1.InspectSquareErrorSessionGone{DetailText: "gone"}}}}}},
		{name: "a backend that did not answer", wantErr: ErrBackend, answer: &chessboardv1.InspectSquareResponse{Result: &chessboardv1.InspectSquareResponse_Error{
			Error: &chessboardv1.InspectSquareError{Cause: &chessboardv1.InspectSquareError_BackendUnreachable{BackendUnreachable: &chessboardv1.InspectSquareErrorBackendUnreachable{DetailText: "down"}}}}}},
		{name: "an answer naming no outcome", wantErr: ErrBackend, answer: &chessboardv1.InspectSquareResponse{}},
		{name: "a service that cannot be reached", wantErr: ErrBackend, err: connect.NewError(connect.CodeUnavailable, errString2("down"))},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newBoardsFixture(t)
			f.svc.inspect = func(req *chessboardv1.InspectSquareRequest) (*chessboardv1.InspectSquareResponse, error) {
				if req.GetGamePoint() != 7 || req.GetSquare() != 1 || req.GetBoardSession().GetCeeSessionId() != "agent-a" {
					t.Errorf("service was asked %v, want agent-a's square 1 at game point 7", req)
				}
				return tt.answer, tt.err
			}

			// Act.
			got, err := f.boards.InspectSquare(context.Background(), testSession, 7, 1)

			// Assert.
			if tt.wantErr != nil {
				if !errors.Is(err, tt.wantErr) {
					t.Fatalf("InspectSquare() error = %v, want %v", err, tt.wantErr)
				}
				return
			}
			if err != nil || string(got) != tt.want {
				t.Fatalf("InspectSquare() = %q, %v; want %q", got, err, tt.want)
			}
		})
	}
}

func TestInspectSquareWithNoServiceAnswerIsLogged(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.svc.inspect = func(*chessboardv1.InspectSquareRequest) (*chessboardv1.InspectSquareResponse, error) {
		return nil, connect.NewError(connect.CodeUnavailable, errString2("down"))
	}

	// Act.
	_, _ = f.boards.InspectSquare(context.Background(), testSession, 7, 1)

	// Assert.
	for _, rec := range f.log.Records() {
		if rec.Level == "error" && rec.Operation == opSquare && rec.Context["square"] == uint32(1) {
			return
		}
	}
	t.Fatalf("no ERROR %s record naming the square in %+v", opSquare, f.log.Records())
}

func serveBundle(f *boardsFixture, path string) *httptest.ResponseRecorder {
	rec := httptest.NewRecorder()
	f.boards.ServeHTTP(rec, httptest.NewRequest(http.MethodGet, path, nil))
	return rec
}

func TestTheBundleRouteServesWhatTheServiceReads(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.svc.bundle = func(req *chessboardv1.ReadBundleFileRequest) (*chessboardv1.ReadBundleFileResponse, error) {
		if req.GetWidgetStamp() != "abc" || req.GetFileName() != "w.js" {
			t.Errorf("service was asked %v, want stamp abc file w.js", req)
		}
		return &chessboardv1.ReadBundleFileResponse{Result: &chessboardv1.ReadBundleFileResponse_Success{Success: &chessboardv1.ReadBundleFileSuccess{Content: []byte("console.log(1)")}}}, nil
	}

	// Act.
	rec := serveBundle(f, "/chess-widget/abc/w.js")

	// Assert.
	if rec.Code != http.StatusOK || rec.Body.String() != "console.log(1)" || rec.Header().Get("Cache-Control") != "no-cache" || !strings.Contains(rec.Header().Get("Content-Type"), "javascript") {
		t.Fatalf("GET = %d %q (%v), want the script, uncached, as javascript", rec.Code, rec.Body.String(), rec.Header())
	}
}

func TestTheBundleRouteAnswersWhatTheServiceRefusesAndWhatItCannotReach(t *testing.T) {
	tests := []struct {
		name   string
		answer *chessboardv1.ReadBundleFileResponse
		err    error
		want   int
		level  string
	}{
		{name: "a file the service does not serve is 404", want: http.StatusNotFound, answer: &chessboardv1.ReadBundleFileResponse{Result: &chessboardv1.ReadBundleFileResponse_Error{
			Error: &chessboardv1.ReadBundleFileError{Cause: &chessboardv1.ReadBundleFileError_NotServed{NotServed: &chessboardv1.ReadBundleFileErrorNotServed{}}}}}},
		{name: "a file the build lost is 404", want: http.StatusNotFound, answer: &chessboardv1.ReadBundleFileResponse{Result: &chessboardv1.ReadBundleFileResponse_Error{
			Error: &chessboardv1.ReadBundleFileError{Cause: &chessboardv1.ReadBundleFileError_Missing{Missing: &chessboardv1.ReadBundleFileErrorMissing{DetailText: "gone"}}}}}},
		{name: "an answer naming no outcome is 502 and logged", want: http.StatusBadGateway, level: "error", answer: &chessboardv1.ReadBundleFileResponse{}},
		{name: "a service that cannot be reached is 502 and logged", want: http.StatusBadGateway, level: "error", err: connect.NewError(connect.CodeUnavailable, errString2("down"))},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newBoardsFixture(t)
			f.svc.bundle = func(*chessboardv1.ReadBundleFileRequest) (*chessboardv1.ReadBundleFileResponse, error) {
				return tt.answer, tt.err
			}

			// Act.
			rec := serveBundle(f, "/chess-widget/abc/w.js")

			// Assert.
			if rec.Code != tt.want {
				t.Fatalf("GET = %d, want %d", rec.Code, tt.want)
			}
			if tt.level == "" {
				return
			}
			for _, r := range f.log.Records() {
				if r.Level == tt.level && r.Operation == opBundle {
					return
				}
			}
			t.Fatalf("no %s %s record in %+v", tt.level, opBundle, f.log.Records())
		})
	}
}
