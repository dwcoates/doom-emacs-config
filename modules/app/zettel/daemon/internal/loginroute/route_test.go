package loginroute

import (
	"context"
	"errors"
	"testing"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/loginrpc"
)

// fakeService records the verbs the router passes through.
type fakeService struct {
	calls []string
	err   error
	out   chan loginrpc.Output
}

func (f *fakeService) Open(_ context.Context, dir string) error {
	f.calls = append(f.calls, "open "+dir)
	return f.err
}

func (f *fakeService) Watch(_ context.Context, dir string) (<-chan loginrpc.Output, error) {
	f.calls = append(f.calls, "watch "+dir)
	return f.out, f.err
}

func (f *fakeService) SendKeystrokes(_ context.Context, dir string, data []byte) error {
	f.calls = append(f.calls, "keys "+dir+" "+string(data))
	return f.err
}

func (f *fakeService) SendResize(_ context.Context, dir string, size loginrpc.Resize) error {
	f.calls = append(f.calls, "resize "+dir)
	return f.err
}

func (f *fakeService) Close(_ context.Context, dir string) error {
	f.calls = append(f.calls, "close "+dir)
	return f.err
}

// routes puts ws-a and ws-b on one account root and ws-c on another.
func routes(ws ids.WorkspaceID) (string, error) {
	switch ws {
	case "ws-a", "ws-b":
		return "/roots/default", nil
	case "ws-c":
		return "/roots/multi", nil
	case "ws-empty":
		return "", nil
	}
	return "", errors.New("no account root for " + string(ws))
}

func newRouter(t *testing.T, svc *fakeService, log dlog.Logger) *Router {
	t.Helper()
	r, err := New(svc, routes, log)
	if err != nil {
		t.Fatalf("New() = %v", err)
	}
	return r
}

func TestEveryVerbReachesTheServiceUnderTheWorkspacesAccountRoot(t *testing.T) {
	tests := []struct {
		name string
		ws   ids.WorkspaceID
		do   func(r *Router, ws ids.WorkspaceID) error
		want string
	}{
		{"open", "ws-a", func(r *Router, ws ids.WorkspaceID) error { _, err := r.Open(context.Background(), ws); return err }, "open /roots/default"},
		{"watch", "ws-c", func(r *Router, ws ids.WorkspaceID) error { _, err := r.Watch(context.Background(), ws); return err }, "watch /roots/multi"},
		{"keystrokes", "ws-b", func(r *Router, ws ids.WorkspaceID) error {
			return r.SendKeystrokes(context.Background(), ws, []byte("y"))
		}, "keys /roots/default y"},
		{"resize", "ws-c", func(r *Router, ws ids.WorkspaceID) error {
			return r.SendResize(context.Background(), ws, loginrpc.Resize{Rows: 1, Cols: 2})
		}, "resize /roots/multi"},
		{"close", "ws-a", func(r *Router, ws ids.WorkspaceID) error { return r.Close(context.Background(), ws) }, "close /roots/default"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			svc := &fakeService{}
			r := newRouter(t, svc, dlog.NewTestLogger())

			// Act.
			err := tt.do(r, tt.ws)

			// Assert.
			if err != nil {
				t.Fatalf("verb = %v, want nil", err)
			}
			if len(svc.calls) != 1 || svc.calls[0] != tt.want {
				t.Fatalf("service calls = %v, want [%s]", svc.calls, tt.want)
			}
		})
	}
}

func TestOpenAnswersTheRoutedAccountRoot(t *testing.T) {
	// Arrange.
	r := newRouter(t, &fakeService{}, dlog.NewTestLogger())

	// Act.
	got, err := r.Open(context.Background(), "ws-c")

	// Assert.
	if err != nil || got != "/roots/multi" {
		t.Fatalf("Open() = (%q, %v), want /roots/multi", got, err)
	}
}

func TestTwoWorkspacesOnOneAccountRootReachTheSameLogin(t *testing.T) {
	// Arrange.
	svc := &fakeService{}
	r := newRouter(t, svc, dlog.NewTestLogger())

	// Act.
	_, _ = r.Open(context.Background(), "ws-a")
	_, _ = r.Open(context.Background(), "ws-b")

	// Assert.
	if len(svc.calls) != 2 || svc.calls[0] != svc.calls[1] {
		t.Fatalf("service calls = %v, want the same account root twice", svc.calls)
	}
}

func TestAWorkspaceWithNoResolvableAccountRootReachesNothingAndIsRecorded(t *testing.T) {
	tests := []struct {
		name   string
		ws     ids.WorkspaceID
		branch string
	}{
		{"an unknown workspace", "ws-none", "route-error"},
		{"a workspace routed to an empty root", "ws-empty", "empty-config-dir"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			svc := &fakeService{}
			log := dlog.NewTestLogger()
			r := newRouter(t, svc, log)

			// Act.
			_, err := r.Open(context.Background(), tt.ws)

			// Assert.
			if err == nil {
				t.Fatal("Open() = nil error, want the routing failure surfaced")
			}
			if len(svc.calls) != 0 {
				t.Fatalf("the service was called %v, want nothing", svc.calls)
			}
			rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: "daemon.loginroute.open"})
			if !ok || rec.Context["branch"] != tt.branch || rec.Context["workspace"] != string(tt.ws) {
				t.Fatalf("ERROR daemon.loginroute.open = %+v (%v), want branch %q naming the workspace", rec, ok, tt.branch)
			}
		})
	}
}

func TestTheServicesRefusalReachesTheCallerUnchanged(t *testing.T) {
	// Arrange.
	svc := &fakeService{err: loginrpc.ErrNoLoginOpen}
	r := newRouter(t, svc, dlog.NewTestLogger())

	// Act.
	err := r.SendKeystrokes(context.Background(), "ws-a", []byte("y"))

	// Assert.
	if !errors.Is(err, loginrpc.ErrNoLoginOpen) {
		t.Fatalf("SendKeystrokes() = %v, want ErrNoLoginOpen", err)
	}
}

func TestNewRefusesAMissingCollaborator(t *testing.T) {
	tests := []struct {
		name string
		make func() (*Router, error)
	}{
		{"no service", func() (*Router, error) { return New(nil, routes, dlog.NewTestLogger()) }},
		{"no resolver", func() (*Router, error) { return New(&fakeService{}, nil, dlog.NewTestLogger()) }},
		{"no logger", func() (*Router, error) { return New(&fakeService{}, routes, nil) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			if _, err := tt.make(); err == nil {
				t.Fatal("New() = nil error, want a refusal")
			}
		})
	}
}
