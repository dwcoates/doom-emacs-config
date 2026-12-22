package main

import (
	"bytes"
	"context"
	"errors"
	"net/http"
	"net/http/httptest"
	"strings"
	"sync/atomic"
	"testing"

	"connectrpc.com/connect"
	"golang.org/x/net/http2"
	"golang.org/x/net/http2/h2c"
	"google.golang.org/protobuf/reflect/protoreflect"
	"google.golang.org/protobuf/types/descriptorpb"

	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"
	"zettel/proto/zettel/v1/zettelv1connect"
)

// countingDaemon counts the calls that reach it.
type countingDaemon struct {
	zettelv1connect.UnimplementedZettelHandler
	kills, statuses, footers atomic.Int32
}

func (d *countingDaemon) KillWorkspace(context.Context, *connect.Request[zettelv1.KillWorkspaceRequest]) (*connect.Response[zettelv1.KillWorkspaceResponse], error) {
	d.kills.Add(1)
	return connect.NewResponse(&zettelv1.KillWorkspaceResponse{}), nil
}

func (d *countingDaemon) GetWorkspaceStatus(context.Context, *connect.Request[zettelv1.GetWorkspaceStatusRequest]) (*connect.Response[zettelv1.GetWorkspaceStatusResponse], error) {
	d.statuses.Add(1)
	return connect.NewResponse(&zettelv1.GetWorkspaceStatusResponse{}), nil
}

func (d *countingDaemon) WatchFooter(context.Context, *connect.Request[zettelv1.WatchFooterRequest], *connect.ServerStream[zettelv1.WatchFooterResponse]) error {
	d.footers.Add(1)
	return nil
}

// dryRunClient serves a counting daemon and answers a client to it whose
// dry run prints to the answered buffer.
func dryRunClient(t *testing.T) (*countingDaemon, zettelv1connect.ZettelClient, *bytes.Buffer) {
	t.Helper()
	daemon := &countingDaemon{}
	path, handler := zettelv1connect.NewZettelHandler(daemon)
	mux := http.NewServeMux()
	mux.Handle(path, handler)
	server := httptest.NewServer(h2c.NewHandler(mux, &http2.Server{}))
	t.Cleanup(server.Close)
	var out bytes.Buffer
	return daemon, newDaemonClient(server.Listener.Addr().String(), connect.WithInterceptors(dryRunInterceptor(&out))), &out
}

func TestADryRunPrintsAChangeInsteadOfSendingIt(t *testing.T) {
	// Arrange
	daemon, client, out := dryRunClient(t)

	// Act
	_, err := client.KillWorkspace(context.Background(), connect.NewRequest(&zettelv1.KillWorkspaceRequest{Workspace: &workspacev1.WorkspaceRef{Id: "ws-peer"}}))

	// Assert
	if !errors.Is(err, errDryRun) || daemon.kills.Load() != 0 {
		t.Fatalf("err %v, kills %d; want the dry run's answer and nothing sent", err, daemon.kills.Load())
	}
	if !strings.Contains(out.String(), "would call /zettel.v1.Zettel/KillWorkspace") || !strings.Contains(out.String(), `"ws-peer"`) {
		t.Fatalf("printed %q, want the procedure and the request", out.String())
	}
}

func TestADryRunLetsAReadThrough(t *testing.T) {
	// Arrange
	daemon, client, out := dryRunClient(t)

	// Act
	_, err := client.GetWorkspaceStatus(context.Background(), connect.NewRequest(&zettelv1.GetWorkspaceStatusRequest{}))

	// Assert
	if err != nil || daemon.statuses.Load() != 1 || out.Len() != 0 {
		t.Fatalf("err %v, statuses %d, printed %q; want the read sent and nothing printed", err, daemon.statuses.Load(), out.String())
	}
}

func TestADryRunStopsAStreamThatIsNoRead(t *testing.T) {
	// Arrange
	daemon, client, out := dryRunClient(t)

	// Act
	stream, err := client.WatchFooter(context.Background(), connect.NewRequest(&zettelv1.WatchFooterRequest{}))
	if err == nil {
		stream.Receive()
		err = stream.Err()
	}

	// Assert
	if err == nil || daemon.footers.Load() != 0 || !strings.Contains(out.String(), "WatchFooter") {
		t.Fatalf("err %v, footers %d, printed %q; want the stream stopped and printed", err, daemon.footers.Load(), out.String())
	}
}

func TestTheReadsTheCLIReliesOnAreMarkedReads(t *testing.T) {
	// The roster read and the status reads resolve a dry run's arguments, so
	// a dry run that stopped them could not resolve anything. `workspace
	// place` resolves its subsection off the sidebar arrangement, `workspace
	// find` is itself a read, every WORKSPACE argument and the calling
	// workspace are located off the registry, and merged rows are read off
	// their pages.
	service := zettelv1.File_zettel_v1_service_proto.Services().ByName("Zettel")
	for _, name := range []protoreflect.Name{"WatchWorkspaceRoster", "GetWorkspaceStatus", "GetMergeQueueStatus", "DaemonHealth", "GetSidebarArrangement", "FindWorkspaces", "LocateWorkspace", "ListMergedWorkspaces"} {
		t.Run(string(name), func(t *testing.T) {
			// Act
			options := service.Methods().ByName(name).Options().(*descriptorpb.MethodOptions)

			// Assert
			if options.GetIdempotencyLevel() != descriptorpb.MethodOptions_NO_SIDE_EFFECTS {
				t.Fatalf("%s is not marked NO_SIDE_EFFECTS", name)
			}
		})
	}
}

func TestDryRunAsksForTheInterceptor(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "kill", "peer", "-dry-run")

	// Assert
	if code != exitSuccess || f.dialOptions != 1 {
		t.Fatalf("exit %d, dial options %d; want the dry run's interceptor installed", code, f.dialOptions)
	}
}

func TestAnswerDescribedTreatsAStoppedRequestAsSuccess(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	c := &cliCall{out: &f.out, errOut: &f.errOut, name: "workspace kill"}

	// Act
	code := answerDescribed(c, (*connect.Response[zettelv1.KillWorkspaceResponse])(nil), errDryRun, func(msg *zettelv1.KillWorkspaceResponse) (string, error) {
		return describeKillRefusal("peer", msg.GetError())
	})

	// Assert
	if code != exitSuccess || f.errOut.Len() != 0 {
		t.Fatalf("exit %d, stderr %q; want success and no failure", code, f.errOut.String())
	}
}
