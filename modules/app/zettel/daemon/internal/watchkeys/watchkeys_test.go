package watchkeys

import (
	"testing"

	"zettel/daemon/internal/slacklink"
)

func TestPullRequestKeyRoundTripsItsSpelling(t *testing.T) {
	tests := []struct {
		name string
		text string
		want PullRequestKey
		ok   bool
	}{
		{name: "a key", text: "acme/widgets#12", want: PullRequestKey{Owner: "acme", Repo: "widgets", Number: 12}, ok: true},
		{name: "no number", text: "acme/widgets#", ok: false},
		{name: "a zero number", text: "acme/widgets#0", ok: false},
		{name: "a padded number", text: "acme/widgets#012", ok: false},
		{name: "no repository", text: "acme#12", ok: false},
		{name: "no owner", text: "/widgets#12", ok: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := ParsePullRequestKey(tt.text)

			// Assert
			if (err == nil) != tt.ok || got != tt.want {
				t.Fatalf("ParsePullRequestKey(%q) = %+v, %v; want %+v ok=%v", tt.text, got, err, tt.want, tt.ok)
			}
			if tt.ok && got.String() != tt.text {
				t.Fatalf("String() = %q, want %q", got.String(), tt.text)
			}
		})
	}
}

func TestGithubMergeQueueKeyRoundTripsItsSpelling(t *testing.T) {
	tests := []struct {
		name string
		text string
		want GithubMergeQueueKey
		ok   bool
	}{
		{name: "a key", text: "acme/widgets@main", want: GithubMergeQueueKey{Owner: "acme", Repo: "widgets", Branch: "main"}, ok: true},
		{name: "a branch holding an at sign", text: "acme/widgets@release@2", want: GithubMergeQueueKey{Owner: "acme", Repo: "widgets", Branch: "release@2"}, ok: true},
		{name: "no branch", text: "acme/widgets@", ok: false},
		{name: "no repository", text: "acme@main", ok: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := ParseGithubMergeQueueKey(tt.text)

			// Assert
			if (err == nil) != tt.ok || got != tt.want {
				t.Fatalf("ParseGithubMergeQueueKey(%q) = %+v, %v; want %+v ok=%v", tt.text, got, err, tt.want, tt.ok)
			}
			if tt.ok && got.String() != tt.text {
				t.Fatalf("String() = %q, want %q", got.String(), tt.text)
			}
		})
	}
}

func TestGithubWorkflowRunKeyRoundTripsItsSpelling(t *testing.T) {
	tests := []struct {
		name string
		text string
		want GithubWorkflowRunKey
		ok   bool
	}{
		{name: "a key past 32 bits", text: "acme/widgets/runs/12345678901", want: GithubWorkflowRunKey{Owner: "acme", Repo: "widgets", RunID: 12345678901}, ok: true},
		{name: "a zero id", text: "acme/widgets/runs/0", ok: false},
		{name: "no id", text: "acme/widgets/runs/", ok: false},
		{name: "no runs segment", text: "acme/widgets/12", ok: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := ParseGithubWorkflowRunKey(tt.text)

			// Assert
			if (err == nil) != tt.ok || got != tt.want {
				t.Fatalf("ParseGithubWorkflowRunKey(%q) = %+v, %v; want %+v ok=%v", tt.text, got, err, tt.want, tt.ok)
			}
			if tt.ok && got.String() != tt.text {
				t.Fatalf("String() = %q, want %q", got.String(), tt.text)
			}
		})
	}
}

func TestKeysAreValidOnlyWithEveryPart(t *testing.T) {
	tests := []struct {
		name  string
		valid bool
		want  bool
	}{
		{name: "a whole pull request", valid: PullRequestKey{Owner: "o", Repo: "r", Number: 1}.Valid(), want: true},
		{name: "a pull request with no number", valid: PullRequestKey{Owner: "o", Repo: "r"}.Valid(), want: false},
		{name: "a whole merge queue", valid: GithubMergeQueueKey{Owner: "o", Repo: "r", Branch: "b"}.Valid(), want: true},
		{name: "a merge queue with no branch", valid: GithubMergeQueueKey{Owner: "o", Repo: "r"}.Valid(), want: false},
		{name: "a whole run", valid: GithubWorkflowRunKey{Owner: "o", Repo: "r", RunID: 1}.Valid(), want: true},
		{name: "a run with no id", valid: GithubWorkflowRunKey{Owner: "o", Repo: "r"}.Valid(), want: false},
		{name: "a whole thread", valid: SlackThreadKey{Channel: "C1", ThreadTS: "1.2"}.Valid(), want: true},
		{name: "a thread with no root", valid: SlackThreadKey{Channel: "C1"}.Valid(), want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Assert
			if tt.valid != tt.want {
				t.Fatalf("Valid() = %v, want %v", tt.valid, tt.want)
			}
		})
	}
}

func TestPullRequestStateIsValidOnlyForTheFourStates(t *testing.T) {
	tests := []struct {
		state PullRequestState
		want  bool
	}{
		{state: PullRequestStateDraft, want: true},
		{state: PullRequestStateOpen, want: true},
		{state: PullRequestStateMerged, want: true},
		{state: PullRequestStateClosed, want: true},
		{state: "", want: false},
		{state: "reopened", want: false},
	}
	for _, tt := range tests {
		t.Run(string(tt.state), func(t *testing.T) {
			// Assert
			if got := tt.state.Valid(); got != tt.want {
				t.Fatalf("Valid(%q) = %v, want %v", tt.state, got, tt.want)
			}
		})
	}
}

func TestSlackThreadNamedFindsTheRootOrTheLinkedMessage(t *testing.T) {
	key := SlackThreadKey{Channel: "C1", ThreadTS: "100.000001"}
	tests := []struct {
		name   string
		url    string
		thread slacklink.Thread
		want   bool
	}{
		{name: "the root itself", url: "https://acme.slack.com/archives/C1/p100000001", thread: slacklink.Thread{Channel: "C1", TS: "100.000001"}, want: true},
		{name: "the reply the subscription's link names", url: "https://acme.slack.com/archives/C1/p200000002", thread: slacklink.Thread{Channel: "C1", TS: "200.000002"}, want: true},
		{name: "another message of the channel", url: "https://acme.slack.com/archives/C1/p100000001", thread: slacklink.Thread{Channel: "C1", TS: "300.000003"}, want: false},
		{name: "another channel", url: "https://acme.slack.com/archives/C1/p100000001", thread: slacklink.Thread{Channel: "C2", TS: "100.000001"}, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := SlackThreadNamed(key, tt.url, tt.thread)

			// Assert
			if got != tt.want {
				t.Fatalf("SlackThreadNamed = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestPriorityRoundTripsItsSpelling(t *testing.T) {
	tests := []struct {
		priority Priority
		spelled  string
	}{
		{priority: PriorityP05, spelled: "p05"},
		{priority: PriorityP1, spelled: "p1"},
		{priority: PriorityP2, spelled: "p2"},
		{priority: PriorityP3, spelled: "p3"},
	}
	for _, tt := range tests {
		t.Run(tt.spelled, func(t *testing.T) {
			// Act
			parsed, ok := ParsePriority(tt.spelled)

			// Assert
			if tt.priority.Spelled() != tt.spelled || !ok || parsed != tt.priority || !tt.priority.Valid() {
				t.Fatalf("%d spells %q and %q parses to %d, %v; want a round trip", tt.priority, tt.priority.Spelled(), tt.spelled, parsed, ok)
			}
		})
	}
}

func TestPriorityRefusesAnUndeclaredLevel(t *testing.T) {
	// Assert
	if Priority(4).Valid() || Priority(-1).Valid() {
		t.Fatal("an undeclared level reads as valid")
	}
	if _, ok := ParsePriority("p4"); ok {
		t.Fatal("ParsePriority read an undeclared spelling")
	}
	defer func() {
		if recover() == nil {
			t.Fatal("Spelled of an undeclared level did not panic")
		}
	}()
	Priority(4).Spelled()
}

func TestSlackThreadModeValidIsTheDeclaredThree(t *testing.T) {
	tests := []struct {
		mode SlackThreadMode
		want bool
	}{
		{mode: SlackThreadModeListen, want: true},
		{mode: SlackThreadModeRespond, want: true},
		{mode: SlackThreadModeInteract, want: true},
		{mode: "shout"},
		{mode: ""},
	}
	for _, tt := range tests {
		t.Run(string(tt.mode), func(t *testing.T) {
			// Act
			got := tt.mode.Valid()

			// Assert
			if got != tt.want {
				t.Fatalf("%q.Valid() = %v, want %v", tt.mode, got, tt.want)
			}
		})
	}
}
