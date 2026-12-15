package resourcesclient

import (
	"context"
	"testing"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	rmv1 "agentrepl/proto/resourcemanager/v1"

	"agent-repld/internal/ids"
)

type standing struct {
	pid int
	ok  bool
}

func (s standing) EmacsPID() (int, bool) { return s.pid, s.ok }

type pages map[int]ids.WorkspaceID

func (p pages) Processes() map[int]ids.WorkspaceID { return p }

func TestHostProcessesAnswersTheDaemonAndItsEmacs(t *testing.T) {
	for _, tc := range []struct {
		name  string
		emacs standing
		pages pages
		want  *rmv1.HostProcessesResponse
	}{
		{"an Emacs stands", standing{pid: 20, ok: true}, nil, &rmv1.HostProcessesResponse{DaemonPid: 10, EmacsStanding: true, EmacsPid: 20}},
		{"no Emacs stands", standing{}, nil, &rmv1.HostProcessesResponse{DaemonPid: 10}},
		{"page views name their processes, ordered by pid", standing{}, pages{57: "ws-b", 41: "ws-a"}, &rmv1.HostProcessesResponse{DaemonPid: 10,
			PageProcesses: []*rmv1.HostPageProcess{{Pid: 41, Workspace: "ws-a"}, {Pid: 57, Workspace: "ws-b"}}}},
	} {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := Host{Self: 10, Emacs: tc.emacs, Pages: tc.pages}

			// Act
			resp, err := h.HostProcesses(context.Background(), connect.NewRequest(&rmv1.HostProcessesRequest{}))

			// Assert
			if err != nil || !proto.Equal(resp.Msg, tc.want) {
				t.Fatalf("HostProcesses = (%v, %v), want %v", resp, err, tc.want)
			}
		})
	}
}
