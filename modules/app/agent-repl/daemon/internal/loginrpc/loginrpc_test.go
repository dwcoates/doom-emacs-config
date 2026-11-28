package loginrpc

import (
	"context"
	"errors"
	"net"
	"path/filepath"
	"sync"
	"testing"
	"time"

	"connectrpc.com/connect"

	loginv1 "agentrepl/proto/login/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/loginpty"
	"agent-repld/internal/tempdirs/tempdirstest"
)

// awaitBound is a FAILURE bound on every wait below, never a synchronization
// device: each assertion waits on a channel.
const awaitBound = 15 * time.Second

// fakeManager is the pty manager the service serves, scripted per test.
type fakeManager struct {
	mu        sync.Mutex
	opened    []string
	closed    []string
	keys      []string
	resizes   []loginpty.Resize
	openErr   error
	sendErr   error
	closeErr  error
	watchErr  error
	watchOut  chan loginpty.Output
	closeDirs []string
}

func (f *fakeManager) Open(_ context.Context, dir string) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.opened = append(f.opened, dir)
	return f.openErr
}

func (f *fakeManager) Watch(_ context.Context, _ string) (<-chan loginpty.Output, error) {
	if f.watchErr != nil {
		return nil, f.watchErr
	}
	return f.watchOut, nil
}

func (f *fakeManager) SendKeystrokes(_ context.Context, dir string, data []byte) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.keys = append(f.keys, dir+":"+string(data))
	return f.sendErr
}

func (f *fakeManager) SendResize(_ context.Context, _ string, size loginpty.Resize) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.resizes = append(f.resizes, size)
	return f.sendErr
}

func (f *fakeManager) Close(_ context.Context, dir string) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.closed = append(f.closed, dir)
	return f.closeErr
}

func (f *fakeManager) CloseAll(context.Context) {}

// heldListener is a unix listener a server's Shutdown stops accepting on
// without closing it, as a socket holder keeps its sockets open across a
// service's restart: a connect made while no server accepts queues in its
// backlog, and a later server serves the same listener again (Reopen).
type heldListener struct{ *net.UnixListener }

func (h heldListener) Close() error  { return h.SetDeadline(time.Now()) }
func (h heldListener) Reopen() error { return h.SetDeadline(time.Time{}) }

// served starts a Server over manager and flows on a held unix socket and
// answers the socket's path, the held listener and the server.
func served(t *testing.T, manager loginpty.Manager, flows *Flows, log dlog.Logger) (string, heldListener, *Server) {
	t.Helper()
	ln, err := net.Listen("unix", filepath.Join(tempdirstest.ShortDir(t, "lr"), "l.sock"))
	if err != nil {
		t.Fatalf("listen: %v", err)
	}
	held := heldListener{ln.(*net.UnixListener)}
	t.Cleanup(func() { _ = ln.Close() })
	srv := NewServer(manager, flows, log)
	go func() { _ = srv.Serve(held) }()
	t.Cleanup(func() { _ = srv.Shutdown(context.Background()) })
	return ln.Addr().String(), held, srv
}

// clientFor answers a Client of the service at socket, over a logger.
func clientFor(t *testing.T, socket string, log dlog.Logger) *Client {
	t.Helper()
	rpc, closeIdle := Dial(socket)
	c, err := NewClient(rpc, closeIdle, log)
	if err != nil {
		t.Fatalf("NewClient() = %v", err)
	}
	return c
}

// recorder is a FlowObserver that signals each event.
type recorder struct{ events chan string }

func newRecorder() *recorder { return &recorder{events: make(chan string, 32)} }

func (r *recorder) LoginOpened(dir string) { r.events <- "opened " + dir }
func (r *recorder) LoginEnded(dir string)  { r.events <- "ended " + dir }

func (r *recorder) await(t *testing.T, want string) {
	t.Helper()
	select {
	case got := <-r.events:
		if got != want {
			t.Fatalf("event = %q, want %q", got, want)
		}
	case <-time.After(awaitBound):
		t.Fatalf("no event %q within %v", want, awaitBound)
	}
}

func TestServerOpenAnswersSuccessAndSpawnFailure(t *testing.T) {
	tests := []struct {
		name       string
		openErr    error
		wantDetail string
	}{
		{name: "a started flow answers success"},
		{name: "a spawn that fails answers spawn_failed with the failure's text", openErr: errors.New("fork/exec /no/such/claude: no such file"), wantDetail: "/no/such/claude"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			manager := &fakeManager{openErr: tt.openErr}
			socket, _, _ := served(t, manager, NewFlows(), dlog.NewTestLogger())
			client := clientFor(t, socket, dlog.NewTestLogger())

			// Act.
			err := client.Open(context.Background(), "/roots/a")

			// Assert.
			if tt.wantDetail == "" {
				if err != nil {
					t.Fatalf("Open() = %v, want nil", err)
				}
				if len(manager.opened) != 1 || manager.opened[0] != "/roots/a" {
					t.Fatalf("manager opened %v, want [/roots/a]", manager.opened)
				}
				return
			}
			var failed *SpawnFailed
			if !errors.As(err, &failed) || failed.Detail != tt.openErr.Error() {
				t.Fatalf("Open() = %v, want SpawnFailed carrying %q", err, tt.openErr)
			}
		})
	}
}

func TestServerRefusesARequestNamingNoAccountRootAndRecordsIt(t *testing.T) {
	// Arrange.
	manager := &fakeManager{}
	log := dlog.NewTestLogger()
	socket, _, _ := served(t, manager, NewFlows(), log)
	rpc, _ := Dial(socket)

	// Act.
	_, err := rpc.Open(context.Background(), connect.NewRequest(&loginv1.OpenRequest{}))

	// Assert.
	if connect.CodeOf(err) != connect.CodeInvalidArgument {
		t.Fatalf("Open(\"\") = %v, want InvalidArgument", err)
	}
	if len(manager.opened) != 0 {
		t.Fatalf("the manager opened %v, want nothing", manager.opened)
	}
	if got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opOpen}); len(got) != 1 {
		t.Fatalf("ERROR %s records = %+v, want the one refusal", opOpen, got)
	}
}

func TestServerSendInputRefusesARequestCarryingNoInputAndRecordsIt(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	socket, _, _ := served(t, &fakeManager{}, NewFlows(), log)
	rpc, _ := Dial(socket)

	// Act.
	_, err := rpc.SendInput(context.Background(), connect.NewRequest(&loginv1.SendInputRequest{ConfigDir: "/roots/a"}))

	// Assert.
	if connect.CodeOf(err) != connect.CodeInvalidArgument {
		t.Fatalf("SendInput() = %v, want InvalidArgument", err)
	}
	if got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opSendInput}); len(got) != 1 {
		t.Fatalf("ERROR %s records = %+v, want the one refusal", opSendInput, got)
	}
}

func TestSendInputCarriesKeystrokesAndResizesAndTypesAnAbsentLogin(t *testing.T) {
	tests := []struct {
		name    string
		sendErr error
		send    func(c *Client) error
		wantErr error
		check   func(t *testing.T, m *fakeManager)
	}{
		{name: "keystrokes reach the manager under the account root",
			send: func(c *Client) error { return c.SendKeystrokes(context.Background(), "/roots/a", []byte("y")) },
			check: func(t *testing.T, m *fakeManager) {
				if len(m.keys) != 1 || m.keys[0] != "/roots/a:y" {
					t.Fatalf("manager keys = %v, want [/roots/a:y]", m.keys)
				}
			}},
		{name: "a resize reaches the manager with its rows and columns",
			send: func(c *Client) error {
				return c.SendResize(context.Background(), "/roots/a", Resize{Rows: 50, Cols: 200})
			},
			check: func(t *testing.T, m *fakeManager) {
				if len(m.resizes) != 1 || m.resizes[0].Rows != 50 || m.resizes[0].Cols != 200 {
					t.Fatalf("manager resizes = %v, want 50x200", m.resizes)
				}
			}},
		{name: "keystrokes to an absent login are ErrNoLoginOpen",
			sendErr: loginpty.ErrNoSession, wantErr: ErrNoLoginOpen,
			send: func(c *Client) error { return c.SendKeystrokes(context.Background(), "/roots/a", []byte("y")) }},
		{name: "a resize of an absent login is ErrNoLoginOpen",
			sendErr: loginpty.ErrNoSession, wantErr: ErrNoLoginOpen,
			send: func(c *Client) error { return c.SendResize(context.Background(), "/roots/a", Resize{Rows: 1, Cols: 1}) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			manager := &fakeManager{sendErr: tt.sendErr}
			socket, _, _ := served(t, manager, NewFlows(), dlog.NewTestLogger())
			client := clientFor(t, socket, dlog.NewTestLogger())

			// Act.
			err := tt.send(client)

			// Assert.
			if !errors.Is(err, tt.wantErr) {
				t.Fatalf("send = %v, want %v", err, tt.wantErr)
			}
			if tt.check != nil {
				tt.check(t, manager)
			}
		})
	}
}

func TestSendInputOfAFailingPtyIsAnErrorAndNotNoLoginOpen(t *testing.T) {
	// Arrange.
	manager := &fakeManager{sendErr: errors.New("write /dev/ptmx: input/output error")}
	socket, _, _ := served(t, manager, NewFlows(), dlog.NewTestLogger())
	client := clientFor(t, socket, dlog.NewTestLogger())

	// Act.
	err := client.SendKeystrokes(context.Background(), "/roots/a", []byte("y"))

	// Assert.
	if err == nil || errors.Is(err, ErrNoLoginOpen) {
		t.Fatalf("SendKeystrokes() = %v, want a failure that is not ErrNoLoginOpen", err)
	}
}

func TestCloseAnAbsentLoginIsSuccessAndAFailureIsAnError(t *testing.T) {
	tests := []struct {
		name     string
		closeErr error
		wantErr  bool
	}{
		{name: "a closed flow is success"},
		{name: "an absent flow is success", closeErr: loginpty.ErrNoSession},
		{name: "a close that fails is an error naming the failure", closeErr: errors.New("kill: no such process"), wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			manager := &fakeManager{closeErr: tt.closeErr}
			socket, _, _ := served(t, manager, NewFlows(), dlog.NewTestLogger())
			client := clientFor(t, socket, dlog.NewTestLogger())

			// Act.
			err := client.Close(context.Background(), "/roots/a")

			// Assert.
			if (err != nil) != tt.wantErr {
				t.Fatalf("Close() = %v, wantErr %v", err, tt.wantErr)
			}
			if len(manager.closed) != 1 || manager.closed[0] != "/roots/a" {
				t.Fatalf("manager closed %v, want [/roots/a]", manager.closed)
			}
		})
	}
}

func TestWatchStreamsBytesThenTheClosedFrameAndEnds(t *testing.T) {
	// Arrange.
	out := make(chan loginpty.Output, 3)
	out <- loginpty.Output{Bytes: []byte("hello")}
	out <- loginpty.Output{Bytes: []byte(" world")}
	out <- loginpty.Output{Closed: true}
	socket, _, _ := served(t, &fakeManager{watchOut: out}, NewFlows(), dlog.NewTestLogger())
	client := clientFor(t, socket, dlog.NewTestLogger())

	// Act.
	frames, err := client.Watch(context.Background(), "/roots/a")

	// Assert.
	if err != nil {
		t.Fatalf("Watch() = %v", err)
	}
	want := []Output{{Bytes: []byte("hello")}, {Bytes: []byte(" world")}, {Closed: true}}
	for i, w := range want {
		select {
		case got := <-frames:
			if string(got.Bytes) != string(w.Bytes) || got.Closed != w.Closed {
				t.Fatalf("frame %d = %+v, want %+v", i, got, w)
			}
		case <-time.After(awaitBound):
			t.Fatalf("no frame %d within %v", i, awaitBound)
		}
	}
	select {
	case _, ok := <-frames:
		if ok {
			t.Fatal("a frame followed the closed frame")
		}
	case <-time.After(awaitBound):
		t.Fatal("the channel stayed open after the closed frame")
	}
}

func TestWatchOfAnAbsentLoginIsErrNoLoginOpen(t *testing.T) {
	// Arrange.
	socket, _, _ := served(t, &fakeManager{watchErr: loginpty.ErrNoSession}, NewFlows(), dlog.NewTestLogger())
	client := clientFor(t, socket, dlog.NewTestLogger())

	// Act.
	frames, err := client.Watch(context.Background(), "/roots/a")

	// Assert.
	if !errors.Is(err, ErrNoLoginOpen) || frames != nil {
		t.Fatalf("Watch() = (%v, %v), want ErrNoLoginOpen", frames, err)
	}
}

func TestWatchEndsWhenTheCallersContextEnds(t *testing.T) {
	// Arrange.
	out := make(chan loginpty.Output, 1)
	out <- loginpty.Output{Bytes: []byte("x")}
	socket, _, _ := served(t, &fakeManager{watchOut: out}, NewFlows(), dlog.NewTestLogger())
	client := clientFor(t, socket, dlog.NewTestLogger())
	ctx, cancel := context.WithCancel(context.Background())
	frames, err := client.Watch(ctx, "/roots/a")
	if err != nil {
		t.Fatalf("Watch() = %v", err)
	}
	<-frames

	// Act.
	cancel()

	// Assert.
	select {
	case _, ok := <-frames:
		if ok {
			t.Fatal("a frame arrived after the context ended")
		}
	case <-time.After(awaitBound):
		t.Fatal("the channel stayed open after the context ended")
	}
}

func TestACallThatCannotReachTheServiceIsRecordedOnceAndUnavailable(t *testing.T) {
	// Arrange: a socket nothing listens on.
	log := dlog.NewTestLogger()
	client := clientFor(t, filepath.Join(tempdirstest.ShortDir(t, "lr"), "none.sock"), log)

	// Act.
	err := client.Open(context.Background(), "/roots/a")

	// Assert.
	if !errors.Is(err, ErrUnavailable) {
		t.Fatalf("Open() = %v, want ErrUnavailable", err)
	}
	got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opClientOpen})
	if len(got) != 1 || got[0].Context["config_dir"] != "/roots/a" {
		t.Fatalf("ERROR %s records = %+v, want one naming the account root", opClientOpen, got)
	}
}

func TestNewClientRefusesAMissingCollaborator(t *testing.T) {
	rpc, closeIdle := Dial("/nowhere.sock")
	tests := []struct {
		name string
		make func() (*Client, error)
	}{
		{"no service client", func() (*Client, error) { return NewClient(nil, closeIdle, dlog.NewTestLogger()) }},
		{"no way to close idle connections", func() (*Client, error) { return NewClient(rpc, nil, dlog.NewTestLogger()) }},
		{"no logger", func() (*Client, error) { return NewClient(rpc, closeIdle, nil) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if _, err := tt.make(); err == nil {
				t.Fatal("NewClient() = nil error, want a refusal")
			}
		})
	}
}

func TestFollowFlowsTellsTheStandingThenEachOpeningAndEnding(t *testing.T) {
	// Arrange: one flow is open before the follow connects.
	flows := NewFlows()
	flows.LoginOpened("/roots/a")
	socket, _, _ := served(t, &fakeManager{}, flows, dlog.NewTestLogger())
	client := clientFor(t, socket, dlog.NewTestLogger())
	observer := newRecorder()
	ctx, cancel := context.WithCancel(context.Background())
	done := make(chan error, 1)
	go func() { done <- client.FollowFlows(ctx, observer) }()

	// Act / Assert.
	observer.await(t, "opened /roots/a")
	flows.LoginOpened("/roots/b")
	observer.await(t, "opened /roots/b")
	flows.LoginEnded("/roots/a")
	observer.await(t, "ended /roots/a")
	cancel()
	if err := <-done; err != nil {
		t.Fatalf("FollowFlows() = %v after its context ended, want nil", err)
	}
}

func TestFollowFlowsAfterAServiceRestartTellsTheEndingOfEveryFlowItLost(t *testing.T) {
	// Arrange: a flow stands, then the service restarts. Its ptys died with it,
	// so the next service starts with no flow: its standing is empty.
	first := NewFlows()
	first.LoginOpened("/roots/a")
	socket, held, firstServer := served(t, &fakeManager{}, first, dlog.NewTestLogger())
	client := clientFor(t, socket, dlog.NewTestLogger())
	observer := newRecorder()
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	done := make(chan error, 1)
	go func() { done <- client.FollowFlows(ctx, observer) }()
	observer.await(t, "opened /roots/a")

	// Act: the first service stops, and a second one serves the held socket.
	if err := firstServer.Shutdown(context.Background()); err != nil {
		t.Fatalf("Shutdown() = %v", err)
	}
	second := NewServer(&fakeManager{}, NewFlows(), dlog.NewTestLogger())
	if err := held.Reopen(); err != nil {
		t.Fatalf("Reopen() = %v", err)
	}
	go func() { _ = second.Serve(held) }()
	t.Cleanup(func() { _ = second.Shutdown(context.Background()) })

	// Assert: the follow, reconnected, learns the lost flow ended.
	observer.await(t, "ended /roots/a")
	cancel()
	<-done
}

func TestFollowFlowsEndsWithAnErrorWhenNoServiceEverServed(t *testing.T) {
	// Arrange: nothing listens, so a reopen would only spin.
	log := dlog.NewTestLogger()
	client := clientFor(t, filepath.Join(tempdirstest.ShortDir(t, "lr"), "none.sock"), log)

	// Act.
	err := client.FollowFlows(context.Background(), newRecorder())

	// Assert.
	if !errors.Is(err, ErrUnavailable) {
		t.Fatalf("FollowFlows() = %v, want ErrUnavailable", err)
	}
	if got := dlog.FilterRecords(log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opClientWatchFlows}); len(got) != 1 {
		t.Fatalf("ERROR %s records = %+v, want the one", opClientWatchFlows, got)
	}
}

func TestReconcileTellsEndingsBeforeOpeningsAndOnlyTheDifference(t *testing.T) {
	tests := []struct {
		name     string
		known    []string
		standing []string
		want     []string
	}{
		{name: "an empty standing against nothing known tells nothing"},
		{name: "a root open now that was unknown is an opening", standing: []string{"/a"}, want: []string{"opened /a"}},
		{name: "a root known that is absent is an ending", known: []string{"/a"}, want: []string{"ended /a"}},
		{name: "a root in both is told nothing", known: []string{"/a"}, standing: []string{"/a"}},
		{name: "an ending is told before an opening", known: []string{"/a"}, standing: []string{"/b"}, want: []string{"ended /a", "opened /b"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			open := map[string]struct{}{}
			for _, dir := range tt.known {
				open[dir] = struct{}{}
			}
			observer := newRecorder()

			// Act.
			reconcile(observer, open, tt.standing)

			// Assert.
			close(observer.events)
			var got []string
			for e := range observer.events {
				got = append(got, e)
			}
			if len(got) != len(tt.want) {
				t.Fatalf("events = %v, want %v", got, tt.want)
			}
			for i := range got {
				if got[i] != tt.want[i] {
					t.Fatalf("events = %v, want %v", got, tt.want)
				}
			}
			if len(open) != len(tt.standing) {
				t.Fatalf("known roots = %v, want the standing %v", open, tt.standing)
			}
		})
	}
}
