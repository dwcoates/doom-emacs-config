package watcherstore

import (
	"context"
	"reflect"
	"strconv"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
)

// statePR is the pull request the state tests link and read.
var statePR = PullRequestKey{Owner: "ChessCom", Repo: "doom", Number: 7}

// stateReadAt is the instant the state tests' reads are made at.
var stateReadAt = time.Date(2026, 11, 18, 12, 0, 0, 0, time.UTC)

// linkPR stores a reference link on WS naming PR, keyed as the verb keys it
// and labeled by its URL so no two of its links read alike.
func linkPR(t *testing.T, s *rig, ws WorkspaceID, pr PullRequestKey) {
	t.Helper()
	key := pr
	url := "https://github.com/" + pr.Owner + "/" + pr.Repo + "/pull/" + strconv.FormatUint(uint64(pr.Number), 10)
	if _, err := s.daemon.SetWorkspaceLink(context.Background(), ws, wsm.LinkSet{URL: url, Label: "The pull request at " + url, PullRequest: &key}); err != nil {
		t.Fatalf("SetWorkspaceLink: %v", err)
	}
}

// recordState records STATE for PR and fails the test on an error.
func recordState(t *testing.T, s *rig, pr PullRequestKey, state PullRequestState) []WorkspaceID {
	t.Helper()
	return recordTitled(t, s, pr, state, "")
}

// recordTitled records STATE and TITLE for PR and fails the test on an error.
func recordTitled(t *testing.T, s *rig, pr PullRequestKey, state PullRequestState, title string) []WorkspaceID {
	t.Helper()
	got, err := s.RecordPullRequestState(context.Background(), pr, state, title, stateReadAt)
	if err != nil {
		t.Fatalf("RecordPullRequestState(%s, %s): %v", pr, state, err)
	}
	return got
}

func TestRecordPullRequestStateAnswersTheWorkspacesToRedraw(t *testing.T) {
	other := PullRequestKey{Owner: "ChessCom", Repo: "doom", Number: 8}
	tests := []struct {
		name  string
		prior []PullRequestState
		state PullRequestState
		want  func(linking, closed, unrelated wsm.Workspace) []WorkspaceID
	}{
		{name: "a first read answers every open workspace linking it", state: PullRequestStateOpen,
			want: func(linking, _, _ wsm.Workspace) []WorkspaceID { return []WorkspaceID{linking.ID} }},
		{name: "a state that stands answers none", prior: []PullRequestState{PullRequestStateOpen}, state: PullRequestStateOpen,
			want: func(wsm.Workspace, wsm.Workspace, wsm.Workspace) []WorkspaceID { return nil }},
		{name: "a changed state answers them again", prior: []PullRequestState{PullRequestStateDraft}, state: PullRequestStateMerged,
			want: func(linking, _, _ wsm.Workspace) []WorkspaceID { return []WorkspaceID{linking.ID} }},
		{name: "a reopened pull request answers them", prior: []PullRequestState{PullRequestStateOpen, PullRequestStateClosed}, state: PullRequestStateOpen,
			want: func(linking, _, _ wsm.Workspace) []WorkspaceID { return []WorkspaceID{linking.ID} }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			linking := testWorkspaceNamed(t, s, "linking")
			closed := testWorkspaceNamed(t, s, "closed")
			unrelated := testWorkspaceNamed(t, s, "unrelated")
			linkPR(t, s, linking.ID, statePR)
			linkPR(t, s, closed.ID, statePR)
			linkPR(t, s, unrelated.ID, other)
			if err := s.daemon.MarkFinished(context.Background(), closed.ID, wsm.Finish{At: instant, By: wsm.FinishByUser, Outcome: wsm.OutcomeAbandoned}); err != nil {
				t.Fatalf("MarkFinished: %v", err)
			}
			for _, prior := range tt.prior {
				recordState(t, s, statePR, prior)
			}

			// Act
			got := recordState(t, s, statePR, tt.state)

			// Assert
			if want := tt.want(linking, closed, unrelated); !reflect.DeepEqual(got, want) {
				t.Fatalf("RecordPullRequestState = %v, want %v", got, want)
			}
			if stored := scalar[string](t, s, `SELECT state FROM pull_request_states WHERE number = 7`); stored != string(tt.state) {
				t.Fatalf("stored state = %q, want %q", stored, tt.state)
			}
		})
	}
}

func TestRecordPullRequestStateAnswersAChangedTitle(t *testing.T) {
	tests := []struct {
		name       string
		priorTitle string
		title      string
		wantRedraw bool
	}{
		{name: "a title read for the first time redraws the links", priorTitle: "", title: "Fix the backoff", wantRedraw: true},
		{name: "a renamed pull request redraws the links", priorTitle: "Fix the backoff", title: "Fix the reconnect backoff", wantRedraw: true},
		{name: "a title that stands redraws none", priorTitle: "Fix the backoff", title: "Fix the backoff", wantRedraw: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			linking := testWorkspaceNamed(t, s, "linking")
			linkPR(t, s, linking.ID, statePR)
			recordTitled(t, s, statePR, PullRequestStateOpen, tt.priorTitle)

			// Act
			got := recordTitled(t, s, statePR, PullRequestStateOpen, tt.title)

			// Assert
			if redrawn := len(got) == 1 && got[0] == linking.ID; redrawn != tt.wantRedraw {
				t.Fatalf("RecordPullRequestState = %v, want a redraw of %v: %v", got, linking.ID, tt.wantRedraw)
			}
			if stored := scalar[string](t, s, `SELECT title FROM pull_request_states WHERE number = 7`); stored != tt.title {
				t.Fatalf("stored title = %q, want %q", stored, tt.title)
			}
		})
	}
}

func TestRecordPullRequestStateRefusesWhatNoReadFinds(t *testing.T) {
	tests := []struct {
		name  string
		pr    PullRequestKey
		state PullRequestState
	}{
		{name: "a state never read", pr: statePR, state: ""},
		{name: "a state GitHub has none of", pr: statePR, state: "locked"},
		{name: "a key missing its number", pr: PullRequestKey{Owner: "ChessCom", Repo: "doom"}, state: PullRequestStateOpen},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, logs := testStore(t)

			// Act
			_, err := s.RecordPullRequestState(context.Background(), tt.pr, tt.state, "", stateReadAt)

			// Assert
			if err == nil {
				t.Fatal("RecordPullRequestState accepted it")
			}
			if _, ok := dlog.FindRecord(logs.Records(), dlog.RecordQuery{Level: "error", Operation: "watcher.store.record_pull_request_state"}); !ok {
				t.Fatalf("no error record of the refusal: %+v", logs.Records())
			}
			if n := scalar[int](t, s, `SELECT count(*) FROM pull_request_states`); n != 0 {
				t.Fatalf("%d states stored, want none", n)
			}
		})
	}
}

func TestLinkedPullRequestsAreTheOnesWhoseStateCanChange(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	a, b, gone := testWorkspaceNamed(t, s, "a"), testWorkspaceNamed(t, s, "b"), testWorkspaceNamed(t, s, "gone")
	unread, open, closed, merged, onlyGone := statePR, PullRequestKey{Owner: "ChessCom", Repo: "doom", Number: 8},
		PullRequestKey{Owner: "ChessCom", Repo: "doom", Number: 9}, PullRequestKey{Owner: "ChessCom", Repo: "doom", Number: 10},
		PullRequestKey{Owner: "ChessCom", Repo: "doom", Number: 11}
	for _, pr := range []PullRequestKey{unread, open, closed, merged} {
		linkPR(t, s, a.ID, pr)
	}
	linkPR(t, s, b.ID, open)
	linkPR(t, s, gone.ID, onlyGone)
	if _, err := s.daemon.SetWorkspaceLink(context.Background(), a.ID, wsm.LinkSet{URL: "https://example.com/doc", Label: "The design doc"}); err != nil {
		t.Fatalf("SetWorkspaceLink: %v", err)
	}
	if err := s.daemon.MarkFinished(context.Background(), gone.ID, wsm.Finish{At: instant, By: wsm.FinishByUser, Outcome: wsm.OutcomeAbandoned}); err != nil {
		t.Fatalf("MarkFinished: %v", err)
	}
	recordState(t, s, open, PullRequestStateOpen)
	recordState(t, s, closed, PullRequestStateClosed)
	recordState(t, s, merged, PullRequestStateMerged)

	// Act
	got, err := s.LinkedPullRequests(context.Background())

	// Assert: once each, merged and closed-workspace-only ones left out.
	if want := []PullRequestKey{unread, open, closed}; err != nil || !reflect.DeepEqual(got, want) {
		t.Fatalf("LinkedPullRequests = %v, %v; want %v", got, err, want)
	}
}

func TestWorkspaceLinksCarryTheirPullRequestsState(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	unread := PullRequestKey{Owner: "ChessCom", Repo: "doom", Number: 8}
	linkPR(t, s, ws.ID, statePR)
	linkPR(t, s, ws.ID, unread)
	if _, err := s.daemon.SetWorkspaceLink(context.Background(), ws.ID, wsm.LinkSet{URL: "https://example.com/doc", Label: "The design doc"}); err != nil {
		t.Fatalf("SetWorkspaceLink: %v", err)
	}
	recordState(t, s, statePR, PullRequestStateMerged)

	// Act
	links, err := s.daemon.WorkspaceLinks(context.Background(), ws.ID)

	// Assert: most recently set first.
	if err != nil {
		t.Fatalf("WorkspaceLinks: %v", err)
	}
	var got []PullRequestState
	for _, l := range links {
		got = append(got, l.State)
	}
	if want := []PullRequestState{"", "", PullRequestStateMerged}; !reflect.DeepEqual(got, want) {
		t.Fatalf("states = %q, want %q", got, want)
	}
}
