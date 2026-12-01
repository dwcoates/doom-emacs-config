package resourcesclient

import (
	"context"
	"errors"
	"sync"
	"testing"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	rmv1 "agentrepl/proto/resourcemanager/v1"
	"agentrepl/proto/resourcemanager/v1/resourcemanagerv1connect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/h2cclient/h2ctest"
	"agent-repld/internal/restarttiming"
)

// fakeService is a scripted Resource Manager, recording what it was asked.
type fakeService struct {
	resourcemanagerv1connect.UnimplementedResourceManagerHandler
	mu     sync.Mutex
	prune  *rmv1.PruneStorageResponse
	reap   *rmv1.ReapWorktreesResponse
	snap   *rmv1.SnapshotResponse
	err    error
	asked  []proto.Message
	opened chan *rmv1.OpenWindowRequest
	closed chan *rmv1.CloseWindowRequest
}

func (f *fakeService) record(m proto.Message) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	f.asked = append(f.asked, m)
	return f.err
}

func (f *fakeService) PruneStorage(_ context.Context, req *connect.Request[rmv1.PruneStorageRequest]) (*connect.Response[rmv1.PruneStorageResponse], error) {
	if err := f.record(req.Msg); err != nil {
		return nil, err
	}
	return connect.NewResponse(f.prune), nil
}

func (f *fakeService) ReapWorktrees(_ context.Context, req *connect.Request[rmv1.ReapWorktreesRequest]) (*connect.Response[rmv1.ReapWorktreesResponse], error) {
	if err := f.record(req.Msg); err != nil {
		return nil, err
	}
	return connect.NewResponse(f.reap), nil
}

func (f *fakeService) Snapshot(_ context.Context, req *connect.Request[rmv1.SnapshotRequest]) (*connect.Response[rmv1.SnapshotResponse], error) {
	if err := f.record(req.Msg); err != nil {
		return nil, err
	}
	return connect.NewResponse(f.snap), nil
}

func (f *fakeService) OpenWindow(_ context.Context, req *connect.Request[rmv1.OpenWindowRequest]) (*connect.Response[rmv1.OpenWindowResponse], error) {
	err := f.record(req.Msg)
	f.opened <- req.Msg
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(&rmv1.OpenWindowResponse{}), nil
}

func (f *fakeService) CloseWindow(_ context.Context, req *connect.Request[rmv1.CloseWindowRequest]) (*connect.Response[rmv1.CloseWindowResponse], error) {
	err := f.record(req.Msg)
	f.closed <- req.Msg
	if err != nil {
		return nil, err
	}
	return connect.NewResponse(&rmv1.CloseWindowResponse{}), nil
}

// served is a Client of f over a real unix socket.
func served(t *testing.T, f *fakeService) (*Client, *dlog.TestLogger) {
	t.Helper()
	f.opened, f.closed = make(chan *rmv1.OpenWindowRequest, 1), make(chan *rmv1.CloseWindowRequest, 1)
	path, handler := resourcemanagerv1connect.NewResourceManagerHandler(f)
	sock := h2ctest.ServeUnix(t, path, handler)
	log := dlog.NewTestLogger()
	return New(Dial(sock), log), log
}

func TestThePassthroughsAnswerTheServicesResponseWhole(t *testing.T) {
	// Arrange
	f := &fakeService{
		prune: &rmv1.PruneStorageResponse{Result: &rmv1.PruneStorageResponse_Success{Success: &rmv1.PruneStorageSuccess{DryRun: true, Bytes: 9}}},
		reap:  &rmv1.ReapWorktreesResponse{Result: &rmv1.ReapWorktreesResponse_Success{Success: &rmv1.ReapWorktreesSuccess{Worktrees: 3}}},
		snap:  &rmv1.SnapshotResponse{ProcessesSampled: true, Footprints: []*rmv1.GroupFootprint{{Process: "daemon", Bytes: 7}}},
	}
	c, _ := served(t, f)
	ctx := context.Background()

	// Act
	prune, pruneErr := c.PruneStorage(ctx, &rmv1.PruneStorageRequest{DryRun: true})
	reap, reapErr := c.ReapWorktrees(ctx, &rmv1.ReapWorktreesRequest{Force: true})
	snap, snapErr := c.Snapshot(ctx)

	// Assert
	if pruneErr != nil || !proto.Equal(prune, f.prune) {
		t.Errorf("PruneStorage = (%v, %v), want %v", prune, pruneErr, f.prune)
	}
	if reapErr != nil || !proto.Equal(reap, f.reap) {
		t.Errorf("ReapWorktrees = (%v, %v), want %v", reap, reapErr, f.reap)
	}
	if snapErr != nil || !proto.Equal(snap, f.snap) {
		t.Errorf("Snapshot = (%v, %v), want %v", snap, snapErr, f.snap)
	}
	want := []proto.Message{&rmv1.PruneStorageRequest{DryRun: true}, &rmv1.ReapWorktreesRequest{Force: true}, &rmv1.SnapshotRequest{}}
	for i, m := range want {
		if i >= len(f.asked) || !proto.Equal(f.asked[i], m) {
			t.Fatalf("the service was asked %v, want %v", f.asked, want)
		}
	}
}

func TestAFailedCallIsUnavailableAndRecorded(t *testing.T) {
	calls := map[string]func(*Client) error{
		"PruneStorage": func(c *Client) error {
			_, err := c.PruneStorage(context.Background(), &rmv1.PruneStorageRequest{})
			return err
		},
		"ReapWorktrees": func(c *Client) error {
			_, err := c.ReapWorktrees(context.Background(), &rmv1.ReapWorktreesRequest{})
			return err
		},
		"Snapshot": func(c *Client) error { _, err := c.Snapshot(context.Background()); return err },
	}
	for verb, call := range calls {
		t.Run(verb, func(t *testing.T) {
			// Arrange
			c, log := served(t, &fakeService{err: connect.NewError(connect.CodeInternal, errors.New("boom"))})

			// Act
			err := call(c)

			// Assert
			if !errors.Is(err, ErrUnavailable) {
				t.Fatalf("%s = %v, want ErrUnavailable", verb, err)
			}
			rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: opCall, Message: "a call to the Resource Manager failed"})
			if !ok || rec.Context["verb"] != verb {
				t.Fatalf("records = %+v, want the failed %s recorded", log.Records(), verb)
			}
		})
	}
}

func TestAWindowOpensThenClosesUnderOneID(t *testing.T) {
	// Arrange
	f := &fakeService{}
	c, _ := served(t, f)

	// Act
	closeWindow := c.OpenWindow(restarttiming.ShimRestart, "total", 3e9, restarttiming.Watched{Process: restarttiming.ProcessShim, Workspace: "ws1"})
	closeWindow()
	opened, closed := <-f.opened, <-f.closed

	// Assert
	want := &rmv1.OpenWindowRequest{WindowId: opened.GetWindowId(), Restart: string(restarttiming.ShimRestart), Phase: "total", BoundNanos: 3e9,
		Watch: []*rmv1.WatchedGroup{{Process: restarttiming.ProcessShim, Workspace: "ws1"}}}
	if opened.GetWindowId() == "" || !proto.Equal(opened, want) {
		t.Fatalf("opened %v, want %v", opened, want)
	}
	if closed.GetWindowId() != opened.GetWindowId() {
		t.Fatalf("closed %q, opened %q; want one id", closed.GetWindowId(), opened.GetWindowId())
	}
}

func TestAFailedWindowCallIsRecorded(t *testing.T) {
	// Arrange
	f := &fakeService{err: connect.NewError(connect.CodeInternal, errors.New("boom"))}
	c, log := served(t, f)

	// Act
	c.OpenWindow(restarttiming.ShimRestart, "total", 3e9)()
	<-f.opened
	<-f.closed

	// Assert: both failures are recorded once their calls return. Each wait is
	// bounded by the test runner's own bound on the unit.
	for _, message := range []string{
		"the Resource Manager did not open a restart window; it is not measured",
		"the Resource Manager did not close a restart window; it ends at its bound unrecorded",
	} {
		if _, err := log.Await(t.Context(), dlog.RecordQuery{Level: "error", Operation: opWindow, Message: message}); err != nil {
			t.Fatalf("awaiting %q: %v", message, err)
		}
	}
}

func TestNewRequiresItsCollaborators(t *testing.T) {
	defer func() {
		if recover() == nil {
			t.Fatal("New(nil, nil) did not panic")
		}
	}()
	New(nil, nil)
}
