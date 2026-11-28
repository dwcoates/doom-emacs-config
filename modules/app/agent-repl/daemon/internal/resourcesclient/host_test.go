package resourcesclient

import (
	"context"
	"testing"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	rmv1 "agentrepl/proto/resourcemanager/v1"
)

type standing struct {
	pid int
	ok  bool
}

func (s standing) EmacsPID() (int, bool) { return s.pid, s.ok }

func TestHostProcessesAnswersTheDaemonAndItsEmacs(t *testing.T) {
	for _, tc := range []struct {
		name  string
		emacs standing
		want  *rmv1.HostProcessesResponse
	}{
		{"an Emacs stands", standing{pid: 20, ok: true}, &rmv1.HostProcessesResponse{DaemonPid: 10, EmacsStanding: true, EmacsPid: 20}},
		{"no Emacs stands", standing{}, &rmv1.HostProcessesResponse{DaemonPid: 10}},
	} {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := Host{Self: 10, Emacs: tc.emacs}

			// Act
			resp, err := h.HostProcesses(context.Background(), connect.NewRequest(&rmv1.HostProcessesRequest{}))

			// Assert
			if err != nil || !proto.Equal(resp.Msg, tc.want) {
				t.Fatalf("HostProcesses = (%v, %v), want %v", resp, err, tc.want)
			}
		})
	}
}
