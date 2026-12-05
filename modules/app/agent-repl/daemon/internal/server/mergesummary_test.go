package server

import (
	"context"
	"errors"
	"strings"
	"testing"
	"time"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/merge"
	"agent-repld/internal/metricsquery"
	"agent-repld/internal/wsm"
)

// summaryOf asks for the summary of SCOPE over WINDOW.
func summaryOf(h *harness, req *agentreplv1.GetMergeQueueSummaryRequest) (*connect.Response[agentreplv1.GetMergeQueueSummaryResponse], error) {
	return h.Client.GetMergeQueueSummary(context.Background(), connect.NewRequest(req))
}

func oneRepository(id string) *agentreplv1.GetMergeQueueSummaryRequest_Repository {
	return &agentreplv1.GetMergeQueueSummaryRequest_Repository{Repository: &workspacev1.RepositoryRef{Id: id}}
}

func queueOf(id, name string) merge.SummaryFacts {
	return merge.SummaryFacts{Status: merge.QueueStatus{Repository: wsm.Repository{ID: wsm.RepoID(id), Name: name}}}
}

func TestGetMergeQueueSummaryAsksForTheScopedRepositoryOnly(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Merge.summaries = []merge.SummaryFacts{queueOf("repo-1", "doom")}

	// Act
	resp, err := summaryOf(h, &agentreplv1.GetMergeQueueSummaryRequest{Scope: oneRepository("repo-1"), WindowMs: 3_600_000})

	// Assert
	if err != nil {
		t.Fatalf("GetMergeQueueSummary: %v", err)
	}
	if scopes := h.Merge.summaryScopes; len(scopes) != 1 || scopes[0] == nil || scopes[0].ID != "repo-1" {
		t.Fatalf("summary scopes = %+v; want repo-1 alone", scopes)
	}
	if ask := h.Merge.landingsAsked; len(ask) != 1 || ask[0].scope.ID != "repo-1" {
		t.Fatalf("landings asked = %+v; want repo-1's", ask)
	}
	if !strings.HasPrefix(resp.Msg.GetSuccess().GetText(), "Queue: running\n\nMerge queue lead: idle\n\n") {
		t.Fatalf("text = %q; want the queue's lines, each set apart by a blank line", resp.Msg.GetSuccess().GetText())
	}
}

func TestGetMergeQueueSummaryOfAllRepositoriesNamesNoScope(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Merge.summaries = []merge.SummaryFacts{queueOf("repo-1", "doom"), queueOf("repo-2", "explanation-engine")}

	// Act
	resp, err := summaryOf(h, &agentreplv1.GetMergeQueueSummaryRequest{
		Scope: &agentreplv1.GetMergeQueueSummaryRequest_All{All: &agentreplv1.GetMergeQueueSummaryAllRepositories{}}, WindowMs: 3_600_000})

	// Assert
	if err != nil {
		t.Fatalf("GetMergeQueueSummary: %v", err)
	}
	if scopes := h.Merge.summaryScopes; len(scopes) != 1 || scopes[0] != nil {
		t.Fatalf("summary scopes = %+v; want one unscoped ask", scopes)
	}
	text := resp.Msg.GetSuccess().GetText()
	if !strings.Contains(text, "Repository: doom") || !strings.Contains(text, "Repository: explanation-engine") {
		t.Fatalf("text = %q; want each repository under its name", text)
	}
	if len(h.Merge.landingsAsked) != 2 {
		t.Fatalf("landings asked = %+v; want each repository's", h.Merge.landingsAsked)
	}
}

func TestGetMergeQueueSummaryReadsTheLandingsAndTheStoreOverTheWindow(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Merge.summaries = []merge.SummaryFacts{queueOf("repo-1", "doom")}

	// Act
	_, err := summaryOf(h, &agentreplv1.GetMergeQueueSummaryRequest{Scope: oneRepository("repo-1"), WindowMs: 7_200_000})

	// Assert
	if err != nil {
		t.Fatalf("GetMergeQueueSummary: %v", err)
	}
	ask := h.Merge.landingsAsked[0]
	if got := ask.until.Sub(ask.since); got != 2*time.Hour {
		t.Fatalf("landings window = %s; want the 2h the request named", got)
	}
	if len(h.Metrics.asked) == 0 {
		t.Fatal("the metrics store was not read")
	}
	for _, q := range h.Metrics.asked {
		if !strings.Contains(q, "[7200s]") {
			t.Fatalf("query %q does not cover the 2h window", q)
		}
	}
}

func TestGetMergeQueueSummaryRefusesRequestsThatAreMalformed(t *testing.T) {
	tests := []struct {
		name string
		req  *agentreplv1.GetMergeQueueSummaryRequest
	}{
		{"no scope", &agentreplv1.GetMergeQueueSummaryRequest{WindowMs: 1000}},
		{"a repository naming nothing", &agentreplv1.GetMergeQueueSummaryRequest{Scope: &agentreplv1.GetMergeQueueSummaryRequest_Repository{Repository: &workspacev1.RepositoryRef{}}, WindowMs: 1000}},
		{"no window", &agentreplv1.GetMergeQueueSummaryRequest{Scope: oneRepository("repo-1")}},
		{"a negative window", &agentreplv1.GetMergeQueueSummaryRequest{Scope: oneRepository("repo-1"), WindowMs: -5}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			_, err := summaryOf(h, tc.req)

			// Assert
			if connect.CodeOf(err) != connect.CodeInvalidArgument {
				t.Fatalf("error = %v; want InvalidArgument", err)
			}
			if len(h.Merge.summaryScopes) != 0 {
				t.Fatalf("a malformed request must read nothing, read %+v", h.Merge.summaryScopes)
			}
		})
	}
}

func TestGetMergeQueueSummaryAnswersAnUnknownRepositoryAsItsArm(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Merge.summaryErr = &merge.RefusalError{Arm: merge.ArmUnknownRepository, Reason: "no such repository"}

	// Act
	resp, err := summaryOf(h, &agentreplv1.GetMergeQueueSummaryRequest{Scope: oneRepository("repo-9"), WindowMs: 1000})

	// Assert
	if err != nil || resp.Msg.GetError().GetUnknownRepository() == nil || resp.Msg.GetSuccess() != nil {
		t.Fatalf("GetMergeQueueSummary = %v, %v; want unknown_repository", resp, err)
	}
	if len(h.Metrics.asked) != 0 {
		t.Fatalf("a refused summary must not read the store: %v", h.Metrics.asked)
	}
}

func TestGetMergeQueueSummaryAnswersAnUnknownRepositoryOfTheLandingsRead(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Merge.summaries = []merge.SummaryFacts{queueOf("repo-1", "doom")}
	h.Merge.landingsErr = &merge.RefusalError{Arm: merge.ArmUnknownRepository, Reason: "gone"}

	// Act
	resp, err := summaryOf(h, &agentreplv1.GetMergeQueueSummaryRequest{Scope: oneRepository("repo-1"), WindowMs: 1000})

	// Assert
	if err != nil || resp.Msg.GetError().GetUnknownRepository() == nil {
		t.Fatalf("GetMergeQueueSummary = %v, %v; want unknown_repository", resp, err)
	}
}

func TestGetMergeQueueSummaryFailsLoudlyOnAnUnexpectedFactsError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Merge.summaryErr = errors.New("the database is gone")

	// Act
	_, err := summaryOf(h, &agentreplv1.GetMergeQueueSummaryRequest{Scope: oneRepository("repo-1"), WindowMs: 1000})

	// Assert
	if connect.CodeOf(err) != connect.CodeInternal {
		t.Fatalf("error = %v; want Internal", err)
	}
}

func TestGetMergeQueueSummaryTellsAMetricsStoreFailureInTheTextAndTheLog(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	h := newHarness(t, func(deps *Deps) { deps.Log = &fakeSurfaces{global: log} })
	h.Merge.summaries = []merge.SummaryFacts{queueOf("repo-1", "doom")}
	h.Metrics.err = errors.New("connection refused")

	// Act
	resp, err := summaryOf(h, &agentreplv1.GetMergeQueueSummaryRequest{Scope: oneRepository("repo-1"), WindowMs: 3_600_000})

	// Assert
	if err != nil {
		t.Fatalf("GetMergeQueueSummary: %v", err)
	}
	text := resp.Msg.GetSuccess().GetText()
	if !strings.Contains(text, "Failure and timing figures are unavailable: the metrics store could not be read: connection refused") ||
		!strings.Contains(text, "Queue: running") {
		t.Fatalf("text = %q; want the queue's facts and the line naming the store's failure", text)
	}
	record, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: "daemon.server.merge_queue_summary"})
	if !ok {
		t.Fatalf("records = %+v; want the canonical ERROR record of the failed store read", log.Records())
	}
	for _, field := range []string{"window", "scoped", "queues", "cause"} {
		if _, has := record.Context[field]; !has {
			t.Fatalf("record context = %+v; want %q for diagnosing the failure from the log alone", record.Context, field)
		}
	}
}

func TestGetMergeQueueSummaryTellsTheStoresFiguresInTheText(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.Merge.summaries = []merge.SummaryFacts{queueOf("repo-1", "doom")}
	h.Metrics.answer = func(q string) []metricsquery.Sample {
		if strings.Contains(q, `round="tests"`) {
			return []metricsquery.Sample{{Value: 360}}
		}
		return nil
	}

	// Act
	resp, err := summaryOf(h, &agentreplv1.GetMergeQueueSummaryRequest{Scope: oneRepository("repo-1"), WindowMs: 3_600_000})

	// Assert
	if err != nil {
		t.Fatalf("GetMergeQueueSummary: %v", err)
	}
	if text := resp.Msg.GetSuccess().GetText(); !strings.Contains(text, "Test gate: average 6m") {
		t.Fatalf("text = %q; want the gate's average from the store", text)
	}
}
