package harness

import (
	"context"
	"testing"

	zettelv1 "zettel/proto/zettel/v1"
)

// hostPush builds a host push whose session is live, with ATTACHED and, when
// OPEN, the composer open; LIVE false leaves the session ended.
func hostPush(live, attached, open bool) *zettelv1.WatchHostWorkspaceResponse {
	existing := &zettelv1.HostSessionExisting{}
	if live {
		session := &zettelv1.HostSessionLive{ShimAttached: attached}
		if open {
			session.Composer = &zettelv1.HostSessionLive_Open{Open: &zettelv1.HostComposerOpen{}}
		} else {
			session.Composer = &zettelv1.HostSessionLive_Merging{Merging: &zettelv1.HostComposerMerging{}}
		}
		existing.Standing = &zettelv1.HostSessionExisting_Live{Live: session}
	} else {
		existing.Standing = &zettelv1.HostSessionExisting_Terminal{Terminal: &zettelv1.HostSessionTerminal{}}
	}
	return &zettelv1.WatchHostWorkspaceResponse{Push: &zettelv1.WatchHostWorkspaceResponse_Host{
		Host: &zettelv1.HostWorkspace{Session: &zettelv1.HostWorkspace_Existing{Existing: existing}},
	}}
}

func TestSessionServes(t *testing.T) {
	tests := []struct {
		name string
		push *zettelv1.WatchHostWorkspaceResponse
		want bool
	}{
		{name: "live, attached and open serves", push: hostPush(true, true, true), want: true},
		{name: "a detached shim does not", push: hostPush(true, false, true), want: false},
		{name: "a composer not open does not", push: hostPush(true, true, false), want: false},
		{name: "an ended session does not", push: hostPush(false, false, false), want: false},
		{name: "a push carrying no host view does not", push: &zettelv1.WatchHostWorkspaceResponse{}, want: false},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act / Assert
			if got := SessionServes(tc.push); got != tc.want {
				t.Fatalf("SessionServes = %t, want %t", got, tc.want)
			}
		})
	}
}

func TestAwaitSessionServesAnswersTheFirstServingPush(t *testing.T) {
	// Arrange
	pushes := make(chan *zettelv1.WatchHostWorkspaceResponse, 2)
	pushes <- hostPush(true, false, true)
	serving := hostPush(true, true, true)
	pushes <- serving
	s := &Stream[*zettelv1.WatchHostWorkspaceResponse]{C: pushes}

	// Act
	got := AwaitSessionServes(t, context.Background(), s)

	// Assert
	if got != serving {
		t.Fatalf("answered %v, want the serving push", got)
	}
}
