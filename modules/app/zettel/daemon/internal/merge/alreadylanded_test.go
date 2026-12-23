package merge

import (
	"context"
	"errors"
	"testing"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
)

// theDeclaration is the reason a conflict resolution gives for declaring the
// branch's work already on the target.
const theDeclaration = "master carries this fix as 774e33bd4b"

// theWorkspacesQueue answers the queue the harness's workspace's entry stands
// on.
func theWorkspacesQueue(t *testing.T, h *harness) wsm.RepoKey {
	t.Helper()
	h.db.mu.Lock()
	defer h.db.mu.Unlock()
	for repo, entries := range h.db.queues {
		for _, entry := range entries {
			if entry.Workspace == theWorkspace {
				return repo
			}
		}
	}
	t.Fatal("the harness's workspace has no queue entry")
	return ""
}

// resolvedEntry stands a resolved rebase on the harness's workspace's queue
// entry, as the conflict resolution's prompt records it, and answers the
// queue it stands on.
func resolvedEntry(t *testing.T, h *harness) wsm.RepoKey {
	t.Helper()
	repo := theWorkspacesQueue(t, h)
	h.db.mu.Lock()
	defer h.db.mu.Unlock()
	for i, entry := range h.db.queues[repo] {
		if entry.Workspace == theWorkspace {
			h.db.queues[repo][i].Resolved = &wsm.ResolvedRebase{Tip: "tip-sha", BranchHead: "head-sha", Turn: "turn-resolve"}
		}
	}
	return repo
}

// declarationOf answers the declaration the harness's workspace's queue entry
// carries, "" when it carries none.
func declarationOf(t *testing.T, h *harness, repo wsm.RepoKey) string {
	t.Helper()
	h.db.mu.Lock()
	defer h.db.mu.Unlock()
	for _, entry := range h.db.queues[repo] {
		if entry.Workspace == theWorkspace && entry.Resolved != nil {
			return entry.Resolved.AlreadyLanded
		}
	}
	return ""
}

func TestAlreadyLandedRecordsTheConflictResolutionsDeclaration(t *testing.T) {
	// Arrange
	h := newHarness(t)
	enqueue(t, h)
	repo := resolvedEntry(t, h)
	openTurn(h, "turn-resolve", conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR)

	// Act
	err := h.o.AlreadyLanded(context.Background(), theWorkspace, theDeclaration)

	// Assert
	if err != nil {
		t.Fatalf("AlreadyLanded: %v", err)
	}
	if got := declarationOf(t, h, repo); got != theDeclaration {
		t.Fatalf("declaration = %q, want %q", got, theDeclaration)
	}
	record, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: "daemon.merge.already_landed"})
	if !ok || record.Context["workspace"] != string(theWorkspace) || record.Context["reason"] != theDeclaration || record.Context["repo"] != string(repo) {
		t.Fatalf("records = %v, want the declaration at INFO with the workspace, its reason and its queue", h.logs.Records())
	}
}

func TestAlreadyLandedRefusesAWorkspaceRunningNoConflictResolution(t *testing.T) {
	tests := []struct {
		name   string
		origin conversationv1.PromptOrigin
	}{
		{name: "no turn runs"},
		{name: "only the user's own turn runs", origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT},
		{name: "only a fixing turn runs", origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_TEST_REPAIR},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			enqueue(t, h)
			repo := resolvedEntry(t, h)
			if tt.origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_UNSPECIFIED {
				openTurn(h, "turn-other", tt.origin)
			}

			// Act
			err := h.o.AlreadyLanded(context.Background(), theWorkspace, theDeclaration)

			// Assert
			var refusal *RefusalError
			if !errors.As(err, &refusal) || refusal.Arm != ArmNoRepairTurn {
				t.Fatalf("AlreadyLanded = %v, want it refused %s", err, ArmNoRepairTurn)
			}
			if got := declarationOf(t, h, repo); got != "" {
				t.Fatalf("declaration = %q, want none recorded", got)
			}
			if _, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: "daemon.merge.already_landed",
				Message: "refused a declaration that the branch already landed from a workspace running no conflict resolution of its merge"}); !ok {
				t.Fatalf("records = %v, want the refusal at INFO", h.logs.Records())
			}
		})
	}
}

func TestAlreadyLandedThatCannotReadOrRecordFailsLoudly(t *testing.T) {
	tests := []struct {
		name       string
		arrange    func(h *harness)
		wantErr    error
		wantRecord string
	}{
		{
			name:       "the open turns cannot be read",
			arrange:    func(h *harness) { h.db.openTurnsErr = errors.New("turns unreadable") },
			wantErr:    errors.New("turns unreadable"),
			wantRecord: "could not read whether the workspace runs a conflict resolution; the declaration that its branch already landed is not recorded",
		},
		{
			name:       "the declaration cannot be recorded",
			arrange:    func(h *harness) { h.db.declareLandedErr = errors.New("queue unwritable") },
			wantErr:    errors.New("queue unwritable"),
			wantRecord: "could not record the conflict resolution's declaration that the branch already landed",
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			enqueue(t, h)
			repo := resolvedEntry(t, h)
			openTurn(h, "turn-resolve", conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_CONFLICT_REPAIR)
			h.db.mu.Lock()
			tt.arrange(h)
			h.db.mu.Unlock()

			// Act
			err := h.o.AlreadyLanded(context.Background(), theWorkspace, theDeclaration)

			// Assert
			if err == nil || err.Error() != tt.wantErr.Error() {
				t.Fatalf("AlreadyLanded = %v, want %v", err, tt.wantErr)
			}
			if got := declarationOf(t, h, repo); got != "" {
				t.Fatalf("declaration = %q, want none recorded", got)
			}
			record, ok := dlog.FindRecord(h.logs.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: "daemon.merge.already_landed", Message: tt.wantRecord})
			if !ok || record.Context["workspace"] != string(theWorkspace) || record.Context["error"] != tt.wantErr.Error() {
				t.Fatalf("records = %v, want %q at ERROR with the workspace and the cause", h.logs.Records(), tt.wantRecord)
			}
		})
	}
}

// TestEveryRepairOnlyVerbAsksTheOneTurnCheck pins that GiveUp and AlreadyLanded
// share runsTurnOf: each is refused the same way for an unreadable turn store,
// and neither reads the turns by a check of its own.
func TestEveryRepairOnlyVerbAsksTheOneTurnCheck(t *testing.T) {
	verbs := []struct {
		name string
		act  func(h *harness) error
	}{
		{name: "give-up", act: func(h *harness) error { return h.o.GiveUp(context.Background(), theWorkspace, "cannot resolve") }},
		{name: "already-landed", act: func(h *harness) error { return h.o.AlreadyLanded(context.Background(), theWorkspace, theDeclaration) }},
	}
	for _, verb := range verbs {
		t.Run(verb.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			enqueue(t, h)
			h.db.openTurnsErr = errors.New("turns unreadable")

			// Act
			err := verb.act(h)

			// Assert
			if err == nil || err.Error() != "turns unreadable" {
				t.Fatalf("%s = %v, want runsTurnOf's error", verb.name, err)
			}
		})
	}
}
