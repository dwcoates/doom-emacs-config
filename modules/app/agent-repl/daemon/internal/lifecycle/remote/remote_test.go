package remote

import (
	"context"
	"errors"
	"testing"

	conversationv1 "agentrepl/proto/conversation/v1"
	shimv1 "agentrepl/proto/shim/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
)

type fakeSession struct {
	keepAliveErr error
	beats        int
}

func (s *fakeSession) KeepAlive(context.Context, ids.WorkspaceID) (*shimv1.SendKeepaliveSuccess, error) {
	s.beats++
	return &shimv1.SendKeepaliveSuccess{}, s.keepAliveErr
}

func TestAKeepAliveIsSentInsideTheLiveSession(t *testing.T) {
	// Arrange
	session := &fakeSession{}
	life := New("ws-1", session, dlog.NewTestLogger())

	// Act
	answer, err := life.KeepAlive(context.Background())

	// Assert
	if err != nil || answer == nil || session.beats != 1 {
		t.Fatalf("KeepAlive = %v, %v after %d beats; want one beat answered", answer, err, session.beats)
	}
}

func TestAFailedKeepAliveIsAnsweredAndRecordsNothingHere(t *testing.T) {
	// Arrange
	boom := errors.New("shim unreachable")
	log := dlog.NewTestLogger()
	life := New("ws-1", &fakeSession{keepAliveErr: boom}, log)

	// Act
	_, err := life.KeepAlive(context.Background())

	// Assert
	if !errors.Is(err, boom) {
		t.Fatalf("KeepAlive = %v, want the shim's error", err)
	}
	if got := log.Records(); len(got) != 0 {
		t.Fatalf("records = %+v, want none: the keeper classifies and records a failed beat", got)
	}
}

func TestALapseIsLeftAsItIsAndRecordedAtInfo(t *testing.T) {
	// Arrange
	session := &fakeSession{}
	log := dlog.NewTestLogger()
	life := New("ws-1", session, log)
	cold := &conversationv1.SessionCold{ContextTokens: 120_000}

	// Act
	life.LeaveLapsed(cold)

	// Assert
	record, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: op, Message: "the remote-control session's cache lapsed; the session is left as it is and the next remote prompt pays the cold read"})
	if !ok || record.Context["workspace"] != "ws-1" || record.Context["context_tokens"] != uint64(120_000) {
		t.Fatalf("records = %+v, want the lapse at info naming the workspace and the context", log.Records())
	}
	if session.beats != 0 {
		t.Fatalf("beats = %d, want the live session asked nothing", session.beats)
	}
}

func TestALapseWithNoProjectedReadIsLeftAsItIs(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	life := New("ws-1", &fakeSession{}, log)

	// Act
	life.LeaveLapsed(nil)

	// Assert
	record, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: op})
	if !ok || record.Context["context_tokens"] != uint64(0) {
		t.Fatalf("records = %+v, want the lapse at info with no context", log.Records())
	}
	if _, failed := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error"}); failed {
		t.Fatalf("records = %+v, want no error for a lapse", log.Records())
	}
}

func TestALifecycleIsNotBuiltWithoutItsWorkspaceOrItsSession(t *testing.T) {
	tests := []struct {
		name  string
		build func()
	}{
		{name: "no workspace", build: func() { New("", &fakeSession{}, dlog.NewTestLogger()) }},
		{name: "no session", build: func() { New("ws-1", nil, dlog.NewTestLogger()) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			defer func() {
				// Assert
				if recover() == nil {
					t.Fatal("New returned, want a broken invariant to panic")
				}
			}()
			tt.build()
		})
	}
}
