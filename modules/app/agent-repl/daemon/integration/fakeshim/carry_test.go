package main

import (
	"context"
	"os"
	"path/filepath"
	"testing"

	conversationv1 "agentrepl/proto/conversation/v1"
	shimv1 "agentrepl/proto/shim/v1"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"
)

// carrying answers a fake with a running session holding a turn, an open ask,
// a detached shell and a page of history, keeping let-go sessions in dir.
func carrying(t *testing.T, dir string, p Profile) *server {
	t.Helper()
	srv := newServer(NewRecorder(), p, nil)
	srv.carryDir = dir
	started := &conversationv1.SessionStarted{VendorSessionId: "vendor-1", Runtime: &conversationv1.SessionRuntime{ShimBuildSha: "old"}}
	srv.noteVendorSession(&shimv1.StartSessionResponse{Result: &shimv1.StartSessionResponse_Success{Success: &shimv1.StartSessionSuccess{Session: started}}})
	srv.openTurn(&conversationv1.TurnId{Value: "turn-1"})
	srv.setLiveWork([]*conversationv1.AgentDetachedWork{{Work: &conversationv1.DetachedWorkId{Value: "work-1"}}})
	srv.rememberBashStart("work-1", &conversationv1.AgentBash{Result: &conversationv1.AgentBash_Start{Start: &conversationv1.AgentBashStart{
		Command: &conversationv1.AgentBashCommand{Line: "sleep 5"}}}})
	ask := &conversationv1.AgentFrame{AgentId: &conversationv1.AgentId{Value: MainAgentID}, Result: &conversationv1.AgentFrame_Update{Update: &conversationv1.AgentUpdate{
		Update: &conversationv1.AgentUpdate_Permission{Permission: &conversationv1.AgentPermission{
			Id: &conversationv1.AgentPermissionId{Value: "ask-1"}, GatedCall: &conversationv1.AgentActivityId{Value: "call-1"},
			Result: &conversationv1.AgentPermission_Start{Start: &conversationv1.AgentPermissionStart{}}}}}}}
	srv.rememberPushedPermission(MainAgentID, ask)
	srv.publishAgent(agentFrame{agent: MainAgentID, frame: ask})
	return srv
}

// detach asks srv to let its session go for a successor reading shape.
func detach(t *testing.T, srv *server, shape string) *shimv1.DetachSessionResponse {
	t.Helper()
	resp, err := srv.DetachSession(context.Background(), connect.NewRequest(&shimv1.DetachSessionRequest{Successor: &shimv1.CarryShape{Value: shape}}))
	if err != nil {
		t.Fatalf("DetachSession() error = %v", err)
	}
	return resp.Msg
}

// attach starts on srv the session kept at path.
func attach(t *testing.T, srv *server, path string) *shimv1.StartSessionResponse {
	t.Helper()
	resp, err := srv.StartSession(context.Background(), connect.NewRequest(&shimv1.StartSessionRequest{
		Source: &shimv1.StartSessionRequest_Attach{Attach: &shimv1.StartSessionAttach{Detached: &shimv1.DetachedSession{CarryPath: path}}}}))
	if err != nil {
		t.Fatalf("StartSession(attach) error = %v", err)
	}
	return resp.Msg
}

func TestDescribeCarryAnswersTheShapeTheFakeReads(t *testing.T) {
	tests := []struct {
		name    string
		profile Profile
		want    string
	}{
		{name: "the default", want: DefaultCarryShape},
		{name: "the profile's own", profile: Profile{CarryShape: "newer"}, want: "newer"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			srv := newServer(NewRecorder(), tt.profile, nil)

			// Act.
			resp, err := srv.DescribeCarry(context.Background(), connect.NewRequest(&shimv1.DescribeCarryRequest{}))

			// Assert.
			if err != nil || resp.Msg.GetSuccess().GetShape().GetValue() != tt.want {
				t.Fatalf("DescribeCarry() = %v, %v, want shape %q", resp, err, tt.want)
			}
		})
	}
}

func TestDetachSessionLetsTheSessionGo(t *testing.T) {
	// Arrange.
	srv := carrying(t, t.TempDir(), Profile{})
	var released int
	srv.releaseLocks = func() { released++ }
	_, stream := srv.sessions.subscribe()

	// Act.
	resp := detach(t, srv, DefaultCarryShape)

	// Assert.
	if _, err := os.Stat(resp.GetSuccess().GetDetached().GetCarryPath()); err != nil {
		t.Fatalf("the let-go session was not kept: %v", err)
	}
	if !srv.isLeaving() || released != 1 {
		t.Fatalf("leaving = %v, locks released %d time(s); want true, 1", srv.isLeaving(), released)
	}
	if _, open := <-stream; open {
		t.Fatal("the session's watch stream outlived the detach")
	}
}

func TestDetachSessionRefusals(t *testing.T) {
	tests := []struct {
		name  string
		build func(t *testing.T) *server
		want  func(*shimv1.DetachSessionFailure) bool
	}{
		{name: "no session", build: func(*testing.T) *server { return newServer(NewRecorder(), Profile{}, nil) },
			want: func(f *shimv1.DetachSessionFailure) bool { return f.GetNoSession() != nil }},
		{name: "another shape", build: func(t *testing.T) *server { return carrying(t, t.TempDir(), Profile{CarryShape: "older"}) },
			want: func(f *shimv1.DetachSessionFailure) bool { return f.GetShapeDiffers().GetOwn().GetValue() == "older" }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			srv := tt.build(t)

			// Act.
			resp := detach(t, srv, DefaultCarryShape)

			// Assert.
			if !tt.want(resp.GetFailure()) || srv.isLeaving() {
				t.Fatalf("DetachSession() = %v, leaving %v; want the refusal and the shim serving on", resp, srv.isLeaving())
			}
		})
	}
}

func TestAttachTakesTheWholeSessionOver(t *testing.T) {
	// Arrange.
	dir := t.TempDir()
	path := detach(t, carrying(t, dir, Profile{}), DefaultCarryShape).GetSuccess().GetDetached().GetCarryPath()
	next := newServer(NewRecorder(), Profile{BuildSHA: "new"}, nil)

	// Act.
	session := attach(t, next, path).GetSuccess().GetSession()

	// Assert.
	want := []struct {
		name string
		ok   bool
	}{
		{"the vendor session", session.GetVendorSessionId() == "vendor-1"},
		{"the serving build", session.GetRuntime().GetShimBuildSha() == "new"},
		{"the turn in flight", session.GetTurnInFlight().GetValue() == "turn-1"},
		{"the live work", len(session.GetLiveWork()) == 1 && session.GetLiveWork()[0].GetWork().GetValue() == "work-1"},
		{"the open ask", len(session.GetOpenAsks()) == 1 && session.GetOpenAsks()[0].GetPermission().GetId().GetValue() == "ask-1"},
		{"the shell's start", next.bashStart("work-1").GetStart().GetCommand().GetLine() == "sleep 5"},
		{"the history", len(next.book.entries[MainAgentID]) == 1},
	}
	for _, w := range want {
		if !w.ok {
			t.Errorf("%s was not carried: %v", w.name, session)
		}
	}
	if _, err := os.Stat(path); !os.IsNotExist(err) {
		t.Errorf("the let-go session was not spent: %v", err)
	}
	if !next.settlePermission(&conversationv1.AgentPermissionDecision{Ask: &conversationv1.AgentPermissionId{Value: "ask-1"},
		Decision: &conversationv1.AgentPermissionDecision_Allowed{Allowed: &conversationv1.AgentPermissionAllowed{}}}) {
		t.Error("the carried ask could not be answered on the next fake")
	}
}

func TestAttachFailsOnASessionItCannotRead(t *testing.T) {
	// Arrange.
	next := newServer(NewRecorder(), Profile{}, nil)

	// Act.
	resp := attach(t, next, filepath.Join(t.TempDir(), "absent.json"))

	// Assert.
	if resp.GetFailure().GetAttachFailed() == nil || !next.isLeaving() {
		t.Fatalf("StartSession(attach) = %v, leaving %v; want attach_failed on a shim that leaves", resp, next.isLeaving())
	}
}

func TestAnUnforcedKillIsRefusedByAWorkingSession(t *testing.T) {
	tests := []struct {
		name  string
		force bool
		want  *shimv1.KillSessionResponse
	}{
		{name: "unforced", force: false, want: &shimv1.KillSessionResponse{Result: &shimv1.KillSessionResponse_Failure{Failure: &shimv1.KillSessionFailure{
			Detail: "the session is working", Cause: &shimv1.KillSessionFailure_Live{Live: &conversationv1.SessionLive{
				TurnInFlight: &conversationv1.TurnId{Value: "turn-1"}, LiveWork: []*conversationv1.DetachedWorkId{{Value: "work-1"}}}}}}}},
		{name: "forced", force: true, want: &shimv1.KillSessionResponse{Result: &shimv1.KillSessionResponse_Success{Success: &shimv1.KillSessionSuccess{
			Closed: &conversationv1.SessionKilled{How: &conversationv1.SessionKilled_Idle{Idle: &conversationv1.SessionKilledIdle{}}}}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			srv := carrying(t, t.TempDir(), Profile{})

			// Act.
			resp, err := srv.KillSession(context.Background(), connect.NewRequest(&shimv1.KillSessionRequest{Force: tt.force}))

			// Assert.
			if err != nil || !proto.Equal(resp.Msg, tt.want) {
				t.Fatalf("KillSession(force=%v) = %v, %v, want %v", tt.force, resp, err, tt.want)
			}
		})
	}
}
