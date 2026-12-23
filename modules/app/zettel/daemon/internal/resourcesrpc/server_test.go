package resourcesrpc

import (
	"context"
	"errors"
	"testing"
	"time"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	rmv1 "zettel/proto/resourcemanager/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/procmetrics"
	"zettel/daemon/internal/restarttiming"
	"zettel/daemon/internal/webfootprint"
)

func TestSnapshotAnswersBothSamples(t *testing.T) {
	// Arrange
	h := newHarness(t)
	at := time.UnixMicro(1_700_000_000_000_000)
	h.Processes.snap = procmetrics.Snapshot{Footprints: map[procmetrics.Group]uint64{
		{Process: procmetrics.ProcessShim, Workspace: "ws2"}: 30,
		{Process: procmetrics.ProcessDaemon}:                 10,
		{Process: procmetrics.ProcessShim, Workspace: "ws1"}: 20,
	}}
	h.Processes.sampled = true
	h.Footprint.reading, h.Footprint.read = webfootprint.Reading{At: at, Processes: 3, LargestBytes: 99,
		Footprints: []webfootprint.Process{{PID: 41, FootprintBytes: 99}, {PID: 57, FootprintBytes: 12}}}, true
	want := &rmv1.SnapshotResponse{
		ProcessesSampled: true,
		Footprints: []*rmv1.GroupFootprint{
			{Process: procmetrics.ProcessDaemon, Bytes: 10},
			{Process: procmetrics.ProcessShim, Workspace: "ws1", Bytes: 20},
			{Process: procmetrics.ProcessShim, Workspace: "ws2", Bytes: 30},
		},
		WebSampled: true,
		Web: &rmv1.WebFootprint{AtUnixMicros: at.UnixMicro(), Processes: 3, LargestBytes: 99,
			ProcessFootprints: []*rmv1.WebFootprintProcess{{Pid: 41, Bytes: 99}, {Pid: 57, Bytes: 12}}},
	}

	// Act
	resp, err := h.Client.Snapshot(context.Background(), connect.NewRequest(&rmv1.SnapshotRequest{}))

	// Assert
	if err != nil || !proto.Equal(resp.Msg, want) {
		t.Fatalf("Snapshot = (%v, %v), want %v", resp, err, want)
	}
}

func TestSnapshotBeforeAnySampleSaysSo(t *testing.T) {
	h := newHarness(t)

	resp, err := h.Client.Snapshot(context.Background(), connect.NewRequest(&rmv1.SnapshotRequest{}))

	if err != nil || !proto.Equal(resp.Msg, &rmv1.SnapshotResponse{}) {
		t.Fatalf("Snapshot = (%v, %v), want nothing sampled", resp, err)
	}
}

func TestSnapshotCarriesAFailedListing(t *testing.T) {
	h := newHarness(t)
	h.Processes.snap, h.Processes.sampled = procmetrics.Snapshot{Failed: errors.New("sysctl refused")}, true

	resp, err := h.Client.Snapshot(context.Background(), connect.NewRequest(&rmv1.SnapshotRequest{}))

	if err != nil || !resp.Msg.GetProcessesSampled() || resp.Msg.GetProcessesFailed() != "sysctl refused" || len(resp.Msg.GetFootprints()) != 0 {
		t.Fatalf("Snapshot = (%v, %v), want the failed listing", resp, err)
	}
}

func openRequest(id string) *connect.Request[rmv1.OpenWindowRequest] {
	return connect.NewRequest(&rmv1.OpenWindowRequest{WindowId: id, Restart: string(restarttiming.DaemonBoot), Phase: "sessions_up",
		BoundNanos: uint64(time.Minute), Watch: []*rmv1.WatchedGroup{{Process: restarttiming.ProcessShim, Workspace: "ws1"}}})
}

func TestOpenAndCloseWindowMeasureOneWindow(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	_, openErr := h.Client.OpenWindow(context.Background(), openRequest("w1"))
	_, closeErr := h.Client.CloseWindow(context.Background(), connect.NewRequest(&rmv1.CloseWindowRequest{WindowId: "w1"}))

	// Assert
	got := h.Windows.Windows()
	if openErr != nil || closeErr != nil || len(got) != 1 {
		t.Fatalf("open %v close %v windows %+v, want one window", openErr, closeErr, got)
	}
	w := got[0]
	if w.Restart != restarttiming.DaemonBoot || w.Phase != "sessions_up" || w.Bound != time.Minute || !w.Closed ||
		len(w.Watch) != 1 || w.Watch[0] != (restarttiming.Watched{Process: restarttiming.ProcessShim, Workspace: "ws1"}) {
		t.Fatalf("window %+v, want the daemon's window, closed", w)
	}
}

func TestARepeatedOpenOpensOneWindow(t *testing.T) {
	h := newHarness(t)

	_, _ = h.Client.OpenWindow(context.Background(), openRequest("w1"))
	_, err := h.Client.OpenWindow(context.Background(), openRequest("w1"))

	if err != nil || len(h.Windows.Windows()) != 1 {
		t.Fatalf("repeated open = %v, windows %+v; want one window", err, h.Windows.Windows())
	}
}

func TestClosingAnUnknownWindowIsAnswered(t *testing.T) {
	h := newHarness(t)

	_, err := h.Client.CloseWindow(context.Background(), connect.NewRequest(&rmv1.CloseWindowRequest{WindowId: "never"}))

	if err != nil {
		t.Fatalf("CloseWindow = %v, want the idempotent close answered", err)
	}
}

func TestAnIncompleteWindowIsRefusedAndRecorded(t *testing.T) {
	for name, req := range map[string]*rmv1.OpenWindowRequest{
		"no id":      {Restart: "daemon_boot", BoundNanos: 1},
		"no restart": {WindowId: "w", BoundNanos: 1},
		"no bound":   {WindowId: "w", Restart: "daemon_boot"},
	} {
		t.Run(name, func(t *testing.T) {
			h := newHarness(t)

			_, err := h.Client.OpenWindow(context.Background(), connect.NewRequest(req))

			if connect.CodeOf(err) != connect.CodeInvalidArgument || len(h.Windows.Windows()) != 0 {
				t.Fatalf("OpenWindow = %v, windows %+v; want an invalid argument and no window", err, h.Windows.Windows())
			}
			if _, ok := dlog.FindRecord(h.Log.Records(), dlog.RecordQuery{Level: "error", Operation: opWindow,
				Message: "refused a restart window the daemon asked for"}); !ok {
				t.Fatalf("records = %+v, want the refusal recorded", h.Log.Records())
			}
		})
	}
}

func TestNewServerRequiresEveryCollaborator(t *testing.T) {
	defer func() {
		if recover() == nil {
			t.Fatal("NewServer(Deps{}) did not panic")
		}
	}()
	NewServer(Deps{})
}
