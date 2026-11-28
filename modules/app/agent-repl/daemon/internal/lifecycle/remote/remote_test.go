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
	compactErr   error
	compacted    []*conversationv1.SessionCold
	beats        int
}

func (s *fakeSession) KeepAlive(context.Context, ids.WorkspaceID) (*shimv1.SendKeepaliveSuccess, error) {
	s.beats++
	return &shimv1.SendKeepaliveSuccess{}, s.keepAliveErr
}

func (s *fakeSession) CompactInSession(_ context.Context, _ ids.WorkspaceID, cold *conversationv1.SessionCold) error {
	s.compacted = append(s.compacted, cold)
	return s.compactErr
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

func TestACompactionAtALapseIsRecordedAtInfo(t *testing.T) {
	// Arrange
	session := &fakeSession{}
	log := dlog.NewTestLogger()
	life := New("ws-1", session, log)
	cold := &conversationv1.SessionCold{ContextTokens: 120_000}

	// Act
	err := life.CompactAtLapse(context.Background(), cold)

	// Assert
	if err != nil || len(session.compacted) != 1 || session.compacted[0] != cold {
		t.Fatalf("CompactAtLapse = %v, compacted %v; want the session compacted once", err, session.compacted)
	}
	record, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: op, Message: "compacted the session at its cache lapse, in place of a cold gate"})
	if !ok || record.Context["workspace"] != "ws-1" || record.Context["context_tokens"] != uint64(120_000) {
		t.Fatalf("records = %+v, want the compaction at info naming the workspace and the context", log.Records())
	}
}

func TestACompactionAtALapseWithNoProjectedReadIsAllowed(t *testing.T) {
	// Arrange
	session := &fakeSession{}
	life := New("ws-1", session, dlog.NewTestLogger())

	// Act
	err := life.CompactAtLapse(context.Background(), nil)

	// Assert
	if err != nil || len(session.compacted) != 1 {
		t.Fatalf("CompactAtLapse = %v, compacted %v; want the session compacted for a beat judged lapsed", err, session.compacted)
	}
}

func TestAFailedCompactionIsRecordedAtErrorWithItsCauseAndAnswered(t *testing.T) {
	// Arrange
	boom := errors.New("summarizer refused")
	log := dlog.NewTestLogger()
	life := New("ws-1", &fakeSession{compactErr: boom}, log)

	// Act
	err := life.CompactAtLapse(context.Background(), &conversationv1.SessionCold{ContextTokens: 5})

	// Assert
	if !errors.Is(err, boom) {
		t.Fatalf("CompactAtLapse = %v, want the cause answered", err)
	}
	record, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: op, Message: "the automatic compaction at a cache lapse failed; the session keeps its lapsed context"})
	if !ok || record.Context["cause"] != boom.Error() || record.Context["operation"] != "compact_at_lapse" {
		t.Fatalf("records = %+v, want the failure at error with its cause", log.Records())
	}
}

func TestACompactionOfABusySessionWaitsAndIsNoFailure(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	life := New("ws-1", &fakeSession{compactErr: ErrBusy}, log)

	// Act
	err := life.CompactAtLapse(context.Background(), &conversationv1.SessionCold{})

	// Assert
	if err != nil {
		t.Fatalf("CompactAtLapse = %v, want a busy session left as it is", err)
	}
	if _, failed := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error"}); failed {
		t.Fatalf("records = %+v, want no error for a busy session", log.Records())
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: op, Message: "work runs on the session, so its compaction at the cache lapse waits; the shim states the cache again when the work ends"}); !ok {
		t.Fatalf("records = %+v, want the wait at info", log.Records())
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
