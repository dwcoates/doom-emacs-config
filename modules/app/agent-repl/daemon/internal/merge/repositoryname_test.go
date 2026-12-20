package merge

import (
	"context"
	"errors"
	"slices"
	"testing"

	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

// namedRepository registers the harness's target as the repository NAME, so
// its queue's metrics carry NAME.
func namedRepository(h *harness, name string) {
	h.registerRepo(ids.RepoID(name), h.targetD)
}

func TestRepositoryNameIsTheRegisteredRepositorysName(t *testing.T) {
	// Arrange
	h := newHarness(t)
	namedRepository(h, "agent-repl")

	// Act
	got := h.o.repositoryName(context.Background(), h.repoKey())

	// Assert
	if got != "agent-repl" {
		t.Fatalf("repositoryName = %q, want the registered repository's name", got)
	}
}

func TestRepositoryNameReadsTheRegistryOnce(t *testing.T) {
	// Arrange
	h := newHarness(t)
	namedRepository(h, "agent-repl")
	h.o.repositoryName(context.Background(), h.repoKey())
	h.db.mu.Lock()
	h.db.reposErr = errors.New("the registry is gone")
	h.db.mu.Unlock()

	// Act
	got := h.o.repositoryName(context.Background(), h.repoKey())

	// Assert
	if got != "agent-repl" {
		t.Fatalf("repositoryName = %q, want the remembered name without a registry read", got)
	}
}

func TestRepositoryNameOfAForgottenRepositorysQueueIsRecordedAtInfo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	key := wsm.RepoKey("/nowhere/.git")

	// Act
	got := h.o.repositoryName(context.Background(), key)

	// Assert
	if got != "" {
		t.Fatalf("repositoryName = %q, want no name for an unregistered queue", got)
	}
	records := h.recordsFor("info", opRepositoryName, "the repository whose queue a metric was recorded for is no longer registered; the metric names none")
	if len(records) != 1 || records[0].Context["repo"] != string(key) {
		t.Fatalf("records = %+v, want one info record naming the queue key", h.logs.Records())
	}
	for _, r := range h.logs.Records() {
		if r.Level == "error" {
			t.Fatalf("records = %+v, want no ERROR for a forgotten repository", h.logs.Records())
		}
	}
}

func TestRepositoryNameWhenTheRegistryCannotBeReadIsRecordedAtError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.mu.Lock()
	h.db.reposErr = errors.New("the registry is gone")
	h.db.mu.Unlock()

	// Act
	got := h.o.repositoryName(context.Background(), h.repoKey())

	// Assert
	if got != "" {
		t.Fatalf("repositoryName = %q, want no name when the registry cannot be read", got)
	}
	records := h.recordsFor("error", opRepositoryName, "could not read the registered repositories to name a queue's metrics")
	if len(records) != 1 || records[0].Context["repo"] != string(h.repoKey()) {
		t.Fatalf("records = %+v, want one error naming the queue key", records)
	}
}

func TestALandedMergesMetricsNameItsRepository(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.emacsRepo()
	namedRepository(h, "agent-repl")
	h.landsCleanly("abc123def4567")
	h.git.changed = []string{"modules/app/agent-repl/daemon/x.go"}
	h.gatePasses("daemon")
	enqueue(t, h)

	// Act
	if err := h.admit(context.Background()); err != nil {
		t.Fatalf("the merge failed: %v", err)
	}

	// Assert
	got := h.meter.recordedFor("agent-repl")
	for _, want := range []string{SpanTotal + ":" + OutcomeLanded, "rounds:tests:landed:1", "change:enqueued:", "head:" + HeadExitLanded} {
		if !slices.ContainsFunc(got, func(e string) bool { return e == want }) {
			t.Errorf("recorded for agent-repl = %v, want %q", got, want)
		}
	}
	if !slices.ContainsFunc(got, func(e string) bool { return len(e) > 5 && e[:5] == "step:" }) {
		t.Errorf("recorded for agent-repl = %v, want a step", got)
	}
	if other := h.meter.recordedFor("zettel-emacs"); len(other) != 0 {
		t.Errorf("recorded for zettel-emacs = %v, want nothing from another repository's merge", other)
	}
}
