package chessboard

import (
	"context"
	"errors"
	"net/http"
	"os"
	"path/filepath"
	"strings"
	"sync"
	"testing"
	"time"

	chessboardv1 "agentrepl/proto/chessboard/v1"

	"agent-repld/internal/dlog"
)

// boardsWait bounds a test's wait for a board to settle: every backend
// command is a fake answering at once, so a settle takes milliseconds.
const boardsWait = 5 * time.Second

var testSession = Session{ID: "agent-a", GameID: "g-1"}

// boardsFixture is a Boards over a fake runner, checkout and cee-webapp.
type boardsFixture struct {
	boards *Boards
	runner *fakeRunner
	webapp *fakeWebapp
	log    *dlog.TestLogger
	cli    string
	// settles receives every session whose resolution ended.
	settles chan Session
	// telemetry counts the resolutions' outcomes.
	telemetry *fakeTelemetry
}

func newBoardsFixture(t *testing.T) *boardsFixture {
	t.Helper()
	checkout, cli := fakeCheckout(t)
	r := newFakeRunner()
	buildsTheWidget(r, cli)
	buildsTheWebapp(r, "webapp")
	w := newFakeWebapp(t)
	servesAt(r, w.server.URL)
	pollsAs(r, livePoll)
	log := dlog.NewTestLogger()
	telemetry := &fakeTelemetry{}
	life, cancel := context.WithCancel(context.Background())
	b, err := New(Deps{
		Log: log, Run: r, Getenv: envOf(map[string]string{EngineDirEnv: checkout}),
		PluginDir: t.TempDir(), HTTP: http.DefaultClient, Life: life, Telemetry: telemetry,
	})
	if err != nil {
		t.Fatalf("New: %v", err)
	}
	// Registered after every TempDir above, so it runs before their removal:
	// the boards' lifetime ends and every resolution is joined first, and no
	// resolution writes into a fixture dir being removed.
	t.Cleanup(func() {
		cancel()
		b.Wait()
	})
	settles := make(chan Session, 64)
	b.settled = func(s Session) { settles <- s }
	return &boardsFixture{boards: b, runner: r, webapp: w, log: log, cli: cli, settles: settles, telemetry: telemetry}
}

// settled waits for s's next resolution to end and answers its state.
func (f *boardsFixture) settled(t *testing.T, s Session) *chessboardv1.BoardState {
	t.Helper()
	timeout := time.NewTimer(boardsWait)
	defer timeout.Stop()
	for {
		select {
		case got := <-f.settles:
			if got != s {
				continue
			}
			f.boards.mu.Lock()
			defer f.boards.mu.Unlock()
			return f.boards.boards[s].state
		case <-timeout.C:
			t.Fatalf("board %v did not settle within %v", s, boardsWait)
		}
	}
}

func TestNewRefusesMissingDeps(t *testing.T) {
	full := Deps{Log: dlog.NewTestLogger(), Run: newFakeRunner(), Getenv: envOf(nil), PluginDir: "/p", HTTP: http.DefaultClient, Life: context.Background(), Telemetry: &fakeTelemetry{}}
	tests := []struct {
		name  string
		strip func(*Deps)
	}{
		{name: "log", strip: func(d *Deps) { d.Log = nil }},
		{name: "run", strip: func(d *Deps) { d.Run = nil }},
		{name: "getenv", strip: func(d *Deps) { d.Getenv = nil }},
		{name: "plugin dir", strip: func(d *Deps) { d.PluginDir = "" }},
		{name: "http", strip: func(d *Deps) { d.HTTP = nil }},
		{name: "life", strip: func(d *Deps) { d.Life = nil }},
		{name: "telemetry", strip: func(d *Deps) { d.Telemetry = nil }},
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

func TestAFirstAskAnnouncesTheBoardPreparingToAnOpenWatch(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.answerWidget([]byte{0x0a, 0x00})
	ctx, cancel := context.WithTimeout(context.Background(), boardsWait)
	defer cancel()
	w := f.boards.Watch()
	defer w.Close()

	// Act.
	f.boards.Board(testSession)
	got, err := w.Changed(ctx)

	// Assert: the first announcement is the preparing state, and the ask started the resolution.
	if err != nil || len(got) != 1 || got[0].Session != testSession {
		t.Fatalf("Changed() = %v, %v; want the asked board alone", got, err)
	}
	if got[0].State.GetPreparing() != nil && got[0].State.GetPreparing().GetStepText() != stepGettingReady && got[0].State.GetReady() == nil {
		t.Fatalf("announced %v, want the preparing state or the settled one", got[0].State)
	}
	f.settled(t, testSession)
}

// AN ASK ANNOUNCES THE BOARD AS IT STANDS, settled or not: the daemon's answer
// to an ask is the watch, never the ask itself, so a board a watch missed (the
// watch opened after it settled) reaches the watch on the next ask.
func TestAnAskReannouncesASettledBoardToEveryOpenWatch(t *testing.T) {
	// Arrange: a board settled before any watch opened.
	f := newBoardsFixture(t)
	f.webapp.answerWidget([]byte{0x0a, 0x00})
	f.boards.Board(testSession)
	f.settled(t, testSession)
	ctx, cancel := context.WithTimeout(context.Background(), boardsWait)
	defer cancel()
	w := f.boards.Watch()
	defer w.Close()

	// Act.
	f.boards.Board(testSession)
	got, err := w.Changed(ctx)

	// Assert.
	if err != nil || len(got) != 1 || got[0].Session != testSession || got[0].State.GetReady() == nil {
		t.Fatalf("Changed() = %v, %v; want the settled board, ready", got, err)
	}
}

func TestABoardBecomesReadyWithTheWidgetAndTheBundleItNames(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.answerWidget([]byte{0x0a, 0x00})
	f.boards.Board(testSession)

	// Act.
	ready := f.settled(t, testSession).GetReady()

	// Assert.
	stamp, _ := widgetStamp(f.cli)
	if string(ready.GetCeeWebWidget()) != string([]byte{0x0a, 0x00}) ||
		ready.GetWidgetStamp() != stamp ||
		ready.GetScriptFileName() != WidgetScript ||
		ready.GetStylesheetFileName() != WidgetStylesheet {
		t.Fatalf("ready = %v, want the widget bytes and the stamped bundle's names", ready)
	}
}

func TestABoardWhoseSessionIsGoneIsUnavailable(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.refuse(procGetCeeWebWidget, "failed_precondition")
	f.boards.Board(testSession)

	// Act.
	view := f.settled(t, testSession)

	// Assert.
	if view.GetUnavailable().GetReasonText() != "CEE session agent-a no longer holds game g-1." {
		t.Fatalf("view = %v, want the session-gone line", view)
	}
}

func TestABoardWhoseBackendRefusesIsUnavailableAndLogged(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.refuse(procGetCeeWebWidget, "internal")
	f.boards.Board(testSession)

	// Act.
	view := f.settled(t, testSession)

	// Assert.
	if !strings.HasPrefix(view.GetUnavailable().GetReasonText(), "The chess widget's backend did not answer: ") {
		t.Fatalf("view = %v, want the backend line", view)
	}
	for _, rec := range f.log.Records() {
		if rec.Level == "error" && rec.Operation == opBoard && rec.Context["cee_session_id"] == "agent-a" {
			return
		}
	}
	t.Fatalf("no ERROR %s record naming the session in %+v", opBoard, f.log.Records())
}

func TestABoardWhoseBackendCannotBeReadiedIsUnavailable(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.runner.on("npm ci", func(string, []string) (string, int, error) { return "npm error E401", 1, nil })
	f.boards.Board(testSession)

	// Act.
	view := f.settled(t, testSession)

	// Assert.
	if view.GetUnavailable().GetReasonText() != "Building the chess widget failed: npm error E401" {
		t.Fatalf("view = %v, want the build failure", view)
	}
}

func TestARedrawOfAReadyBoardKeepsItReadyWhileReResolving(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.answerWidget([]byte{0x0a, 0x00})
	f.boards.Board(testSession)
	f.settled(t, testSession)
	ctx, cancel := context.WithTimeout(context.Background(), boardsWait)
	defer cancel()
	w := f.boards.Watch()
	defer w.Close()

	// Act: the redraw's own announcement, before its re-resolution settles.
	f.boards.Board(testSession)
	got, err := w.Changed(ctx)

	// Assert.
	if err != nil || len(got) != 1 || got[0].State.GetReady() == nil {
		t.Fatalf("redraw announced %v, %v; want the ready board while it is re-resolved", got, err)
	}
	f.settled(t, testSession)
}

func TestARedrawAfterTheSessionWentAwayTurnsTheBoardUnavailable(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.answerWidget([]byte{0x0a, 0x00})
	f.boards.Board(testSession)
	f.settled(t, testSession)
	f.webapp.refuse(procGetCeeWebWidget, "failed_precondition")

	// Act.
	f.boards.Board(testSession)
	view := f.settled(t, testSession)

	// Assert.
	if view.GetUnavailable() == nil {
		t.Fatalf("view = %v, want unavailable once the session is gone", view)
	}
}

func TestAWatchAnswersEveryBoardThatChangedWithItsLatestState(t *testing.T) {
	// Arrange. agent-a's changes are drained first, so only agent-b's remain.
	f := newBoardsFixture(t)
	f.webapp.answerWidget(nil)
	ctx, cancel := context.WithTimeout(context.Background(), boardsWait)
	defer cancel()
	w := f.boards.Watch()
	defer w.Close()
	f.boards.Board(testSession)
	f.settled(t, testSession)
	if drained, err := w.Changed(ctx); err != nil || len(drained) != 1 {
		t.Fatalf("drain agent-a: %v, %v", drained, err)
	}
	other := Session{ID: "agent-b", GameID: "g-1"}
	f.boards.Board(other)
	f.settled(t, other)

	// Act.
	got, err := w.Changed(ctx)

	// Assert.
	if err != nil || len(got) != 1 || got[0].Session != other || got[0].State.GetReady() == nil {
		t.Fatalf("Changed() = %v, %v; want agent-b alone, ready", got, err)
	}
}

func TestAWatchHearsNothingOfWhatChangedBeforeItOpened(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.answerWidget(nil)
	f.boards.Board(testSession)
	f.settled(t, testSession)
	w := f.boards.Watch()
	defer w.Close()
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	_, err := w.Changed(ctx)

	// Assert.
	if !errors.Is(err, context.Canceled) {
		t.Fatalf("Changed() error = %v, want it to wait and answer context.Canceled", err)
	}
}

func TestEachOpenWatchHearsEveryChange(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.answerWidget(nil)
	first, second := f.boards.Watch(), f.boards.Watch()
	defer first.Close()
	defer second.Close()
	ctx, cancel := context.WithTimeout(context.Background(), boardsWait)
	defer cancel()

	// Act.
	f.boards.Board(testSession)
	f.settled(t, testSession)
	gotFirst, errFirst := first.Changed(ctx)
	gotSecond, errSecond := second.Changed(ctx)

	// Assert.
	if errFirst != nil || errSecond != nil || len(gotFirst) != 1 || len(gotSecond) != 1 {
		t.Fatalf("watches heard %v (%v) and %v (%v), want one change each", gotFirst, errFirst, gotSecond, errSecond)
	}
}

func TestAClosedWatchRecordsNoMoreChanges(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.answerWidget(nil)
	w := f.boards.Watch()
	w.Close()

	// Act.
	f.boards.Board(testSession)
	f.settled(t, testSession)

	// Assert.
	f.boards.mu.Lock()
	defer f.boards.mu.Unlock()
	if len(w.pending) != 0 || len(f.boards.watchers) != 0 {
		t.Fatalf("a closed watch holds %d pending changes among %d watchers, want none", len(w.pending), len(f.boards.watchers))
	}
}

func TestAWatchAnswersTheContextsEnd(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	w := f.boards.Watch()
	defer w.Close()
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	_, err := w.Changed(ctx)

	// Assert.
	if !errors.Is(err, context.Canceled) {
		t.Fatalf("Changed() error = %v, want context.Canceled", err)
	}
}

// blockTheWidgetBuild makes the widget build wait for release, signalling
// entered once it starts, so a resolution is held under way.
func blockTheWidgetBuild(f *boardsFixture, cli string) (entered, release chan struct{}) {
	entered, release = make(chan struct{}), make(chan struct{})
	f.runner.on("npm run build", func(string, []string) (string, int, error) {
		close(entered)
		<-release
		return writeWidgetDist(cli)
	})
	return entered, release
}

func TestWaitJoinsAResolutionUnderWay(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.answerWidget(nil)
	entered, release := blockTheWidgetBuild(f, f.cli)
	f.boards.Board(testSession)
	<-entered
	waited := make(chan struct{})
	go func() { f.boards.Wait(); close(waited) }()

	// Act.
	close(release)
	<-waited

	// Assert: the resolution had settled by the time Wait returned.
	select {
	case got := <-f.settles:
		if got != testSession {
			t.Fatalf("settled %v, want the board's session", got)
		}
	default:
		t.Fatal("Wait returned while the board's resolution was still under way")
	}
}

func TestInspectSquareAnswersCeeWebappsAnswerWhole(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.answers[procGetSquareEvents] = func() (int, []byte) { return http.StatusOK, []byte{0x08, 0x01} }

	// Act.
	got, err := f.boards.InspectSquare(context.Background(), testSession, 7, 1)

	// Assert.
	if err != nil || string(got) != string([]byte{0x08, 0x01}) {
		t.Fatalf("InspectSquare() = %v, %v; want the answer whole", got, err)
	}
}

func TestInspectSquareOnAGoneSessionAnswersSessionGone(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.refuse(procGetSquareEvents, "failed_precondition")

	// Act.
	_, err := f.boards.InspectSquare(context.Background(), testSession, 7, 1)

	// Assert.
	if !errors.Is(err, ErrSessionGone) {
		t.Fatalf("InspectSquare() error = %v, want ErrSessionGone", err)
	}
}

func TestInspectSquareWithNoAnswerIsABackendErrorAndLogged(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.refuse(procGetSquareEvents, "unavailable")

	// Act.
	_, err := f.boards.InspectSquare(context.Background(), testSession, 7, 1)

	// Assert.
	if !errors.Is(err, ErrBackend) {
		t.Fatalf("InspectSquare() error = %v, want ErrBackend", err)
	}
	for _, rec := range f.log.Records() {
		if rec.Level == "error" && rec.Operation == opSquare && rec.Context["square"] == uint32(1) {
			return
		}
	}
	t.Fatalf("no ERROR %s record naming the square in %+v", opSquare, f.log.Records())
}

func TestInspectSquareWhoseBackendWontStartIsABackendError(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.runner.on("gns cee debug webapp", func(string, []string) (string, int, error) { return "no plugin", 1, nil })

	// Act.
	_, err := f.boards.InspectSquare(context.Background(), testSession, 7, 1)

	// Assert.
	if !errors.Is(err, ErrBackend) {
		t.Fatalf("InspectSquare() error = %v, want ErrBackend", err)
	}
}

func TestReadBundleFileAnswersTheCurrentBuildsFiles(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.answerWidget(nil)
	f.boards.Board(testSession)
	ready := f.settled(t, testSession).GetReady()

	// Act.
	script, scriptErr := f.boards.ReadBundleFile(ready.GetWidgetStamp(), ready.GetScriptFileName())
	sheet, sheetErr := f.boards.ReadBundleFile(ready.GetWidgetStamp(), ready.GetStylesheetFileName())

	// Assert.
	if scriptErr != nil || sheetErr != nil || string(script) != "built" || string(sheet) != "built" {
		t.Fatalf("ReadBundleFile = %q (%v), %q (%v), want the built files", script, scriptErr, sheet, sheetErr)
	}
}

func TestReadBundleFileRefusesWhatIsNotTheCurrentBuilds(t *testing.T) {
	tests := []struct {
		name  string
		build bool
		stamp func(ready *chessboardv1.BoardStateReady) string
		file  string
	}{
		{name: "a stale stamp", build: true, stamp: func(*chessboardv1.BoardStateReady) string { return "0000000000000000" }, file: WidgetScript},
		{name: "any other file", build: true, stamp: func(r *chessboardv1.BoardStateReady) string { return r.GetWidgetStamp() }, file: widgetStampFile},
		{name: "a request before any build", build: false, stamp: func(*chessboardv1.BoardStateReady) string { return "x" }, file: WidgetScript},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newBoardsFixture(t)
			ready := &chessboardv1.BoardStateReady{}
			if tt.build {
				f.webapp.answerWidget(nil)
				f.boards.Board(testSession)
				ready = f.settled(t, testSession).GetReady()
			}

			// Act.
			_, err := f.boards.ReadBundleFile(tt.stamp(ready), tt.file)

			// Assert.
			if !errors.Is(err, ErrBundleNotServed) {
				t.Fatalf("ReadBundleFile() error = %v, want ErrBundleNotServed", err)
			}
		})
	}
}

func TestReadBundleFileLogsAMissingBuildFile(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.answerWidget(nil)
	f.boards.Board(testSession)
	ready := f.settled(t, testSession).GetReady()
	removeFile(t, filepath.Join(widgetDist(f.cli), WidgetStylesheet))

	// Act.
	_, err := f.boards.ReadBundleFile(ready.GetWidgetStamp(), ready.GetStylesheetFileName())

	// Assert.
	if !errors.Is(err, ErrBundleMissing) {
		t.Fatalf("ReadBundleFile() error = %v, want ErrBundleMissing", err)
	}
	for _, r := range f.log.Records() {
		if r.Level == "error" && r.Operation == opBundle {
			return
		}
	}
	t.Fatalf("no ERROR %s record in %+v", opBundle, f.log.Records())
}

func TestRecoverBuiltServesTheBuildAPreviousRunLeft(t *testing.T) {
	// Arrange: a checkout whose widget is built, on a boards that served nothing.
	f := newBoardsFixture(t)
	stamp, _ := widgetStamp(f.cli)
	if _, _, err := writeWidgetDist(f.cli); err != nil {
		t.Fatalf("write the widget dist: %v", err)
	}
	if err := os.WriteFile(filepath.Join(widgetDist(f.cli), widgetStampFile), []byte(stamp+"\n"), 0o644); err != nil {
		t.Fatalf("write the stamp: %v", err)
	}

	// Act.
	f.boards.RecoverBuilt()
	got, err := f.boards.ReadBundleFile(stamp, WidgetScript)

	// Assert.
	if err != nil || string(got) != "built" {
		t.Fatalf("after recovery ReadBundleFile() = %q, %v; want the recovered build's script", got, err)
	}
}

func TestRecoverBuiltRecoversNothingWithoutABuildUnderTheCurrentSources(t *testing.T) {
	tests := []struct {
		name  string
		setup func(t *testing.T, f *boardsFixture)
	}{
		{name: "no build on disk", setup: func(*testing.T, *boardsFixture) {}},
		{name: "a build under other sources", setup: func(t *testing.T, f *boardsFixture) {
			if _, _, err := writeWidgetDist(f.cli); err != nil {
				t.Fatalf("write the widget dist: %v", err)
			}
			if err := os.WriteFile(filepath.Join(widgetDist(f.cli), widgetStampFile), []byte("0000000000000000\n"), 0o644); err != nil {
				t.Fatalf("write the stamp: %v", err)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newBoardsFixture(t)
			tt.setup(t, f)
			stamp, _ := widgetStamp(f.cli)

			// Act.
			f.boards.RecoverBuilt()
			_, err := f.boards.ReadBundleFile(stamp, WidgetScript)

			// Assert.
			if !errors.Is(err, ErrBundleNotServed) {
				t.Fatalf("ReadBundleFile() error = %v, want ErrBundleNotServed", err)
			}
		})
	}
}

func TestRecoverBuiltWithNoCheckoutRecoversNothingAndSaysSo(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	b, err := New(Deps{Log: log, Run: newFakeRunner(), Getenv: envOf(nil), PluginDir: t.TempDir(), HTTP: http.DefaultClient, Life: context.Background(), Telemetry: &fakeTelemetry{}})
	if err != nil {
		t.Fatalf("New: %v", err)
	}

	// Act.
	b.RecoverBuilt()

	// Assert.
	if _, ok := b.backend.builtWidget(); ok {
		t.Fatal("a machine with no checkout recovered a build")
	}
	if len(log.Records()) == 0 {
		t.Fatal("recovering nothing left no record")
	}
}

func TestRecoverBuiltKeepsABuildAReadyingRunAlreadyServed(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.answerWidget(nil)
	f.boards.Board(testSession)
	ready := f.settled(t, testSession).GetReady()

	// Act.
	f.boards.backend.recover(serving{widgetStamp: "0000000000000000", widgetDist: "/elsewhere"})

	// Assert.
	if built, _ := f.boards.backend.builtWidget(); built.widgetStamp != ready.GetWidgetStamp() {
		t.Fatalf("recovery replaced the served build with %q, want %q kept", built.widgetStamp, ready.GetWidgetStamp())
	}
}

func TestAReadyBoardStartsAtItsGamesRoot(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.webapp.answerWidget(nil)
	f.boards.Board(testSession)

	// Act.
	ready := f.settled(t, testSession).GetReady()

	// Assert.
	if ready.GetRootGamePoint() != 7 {
		t.Fatalf("root game point = %v, want the poll's root 7", ready.GetRootGamePoint())
	}
}

func TestABoardWhosePollFindsAnotherGameIsUnavailableWithoutAFetch(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	pollsAs(f.runner, `{"active":true,"has_game":true,"game_id":"g-9","root_gamepoint":1}`)
	f.boards.Board(testSession)

	// Act.
	view := f.settled(t, testSession)

	// Assert.
	if view.GetUnavailable().GetReasonText() != "CEE session agent-a no longer holds game g-1." {
		t.Fatalf("view = %v, want the session-gone line", view)
	}
	if _, fetched := f.webapp.requests[procGetCeeWebWidget]; fetched {
		t.Fatal("a board whose poll found another game still fetched the widget")
	}
}

func TestABoardWhosePollFailsIsUnavailable(t *testing.T) {
	// Arrange.
	f := newBoardsFixture(t)
	f.runner.on("gns cee session poll", func(string, []string) (string, int, error) { return "boom", 1, nil })
	f.boards.Board(testSession)

	// Act.
	view := f.settled(t, testSession)

	// Assert.
	if view.GetUnavailable().GetReasonText() != "The CEE session could not be read: boom" {
		t.Fatalf("view = %v, want the failed poll's line", view)
	}
}

// fakeTelemetry records the outcomes counted.
type fakeTelemetry struct {
	mu       sync.Mutex
	outcomes []string
}

func (f *fakeTelemetry) CountResolution(outcome string) {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.outcomes = append(f.outcomes, outcome)
}

func (f *fakeTelemetry) counted() []string {
	f.mu.Lock()
	defer f.mu.Unlock()
	return append([]string(nil), f.outcomes...)
}

func TestAFinishedResolutionIsCountedByItsOutcome(t *testing.T) {
	tests := []struct {
		name  string
		setup func(f *boardsFixture)
		want  string
	}{
		{name: "a ready board", setup: func(f *boardsFixture) { f.webapp.answerWidget(nil) }, want: "ready"},
		{name: "an unavailable board", setup: func(f *boardsFixture) { f.webapp.refuse(procGetCeeWebWidget, "failed_precondition") }, want: "unavailable"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newBoardsFixture(t)
			tt.setup(f)

			// Act.
			f.boards.Board(testSession)
			f.settled(t, testSession)

			// Assert.
			if got := f.telemetry.counted(); len(got) != 1 || got[0] != tt.want {
				t.Fatalf("counted %v, want one %s", got, tt.want)
			}
		})
	}
}
