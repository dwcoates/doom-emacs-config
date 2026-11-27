package remote

import (
	"context"
	"errors"
	"go/parser"
	"go/token"
	"os"
	"path/filepath"
	"strings"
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

// THE REMOTE LIFECYCLE HAS NO ACCESS TO PARKING OR THE COLD GATE (owner ruling,
// 2026-11-27): the package imports none of the machinery that parks or gates,
// so a call to either does not compile.
func TestRemoteImportsNoParkOrGateMachinery(t *testing.T) {
	// Arrange
	forbidden := []string{
		"agent-repld/internal/lifecycle/ordinary",
		"agent-repld/internal/drain",
		"agent-repld/internal/workspace",
		"agent-repld/internal/cachelapse",
		"agent-repld/internal/standdown",
		"agent-repld/internal/coldbacklog",
	}
	files, err := filepath.Glob("*.go")
	if err != nil || len(files) == 0 {
		t.Fatalf("Glob = %v, %v; want the package's sources", files, err)
	}

	// Act, Assert
	for _, name := range files {
		if strings.HasSuffix(name, "_test.go") {
			continue
		}
		source, err := os.ReadFile(name)
		if err != nil {
			t.Fatalf("read %s: %v", name, err)
		}
		parsed, err := parser.ParseFile(token.NewFileSet(), name, source, parser.ImportsOnly)
		if err != nil {
			t.Fatalf("parse %s: %v", name, err)
		}
		for _, imported := range parsed.Imports {
			path := strings.Trim(imported.Path.Value, `"`)
			for _, bad := range forbidden {
				if path == bad {
					t.Errorf("%s imports %s, which parks or gates", name, path)
				}
			}
		}
	}
}

// THE REMOTE LIFECYCLE'S TYPE HAS NO PARK OR GATE METHOD: its exported methods
// are the ones named here, and a new one fails this until the owner rules it in.
func TestRemoteLifecycleHasOnlyItsOwnMethods(t *testing.T) {
	// Arrange
	source, err := os.ReadFile("remote.go")
	if err != nil {
		t.Fatalf("read remote.go: %v", err)
	}
	want := map[string]bool{"Workspace": true, "KeepAlive": true, "CompactAtLapse": true}

	// Act
	var got []string
	for _, line := range strings.Split(string(source), "\n") {
		if strings.HasPrefix(line, "func (l *Lifecycle) ") {
			name := strings.TrimPrefix(line, "func (l *Lifecycle) ")
			got = append(got, name[:strings.Index(name, "(")])
		}
	}

	// Assert
	if len(got) != len(want) {
		t.Fatalf("methods = %v, want exactly %v", got, want)
	}
	for _, name := range got {
		if !want[name] {
			t.Errorf("method %s is not one the remote lifecycle owns", name)
		}
	}
}
