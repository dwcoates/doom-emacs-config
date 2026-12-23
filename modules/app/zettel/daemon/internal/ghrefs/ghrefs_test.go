package ghrefs

import (
	"context"
	"errors"
	"testing"

	"zettel/daemon/internal/pullrefs"
	"zettel/daemon/internal/watchkeys"
)

func TestParseURLNamesAGitHubPullRequest(t *testing.T) {
	want := watchkeys.PullRequestKey{Owner: "ChessCom", Repo: "explanation-engine", Number: 8047}
	tests := []struct {
		name string
		url  string
		ok   bool
	}{
		{name: "the pull request", url: "https://github.com/ChessCom/explanation-engine/pull/8047", ok: true},
		{name: "one of its tabs", url: "https://github.com/ChessCom/explanation-engine/pull/8047/files", ok: true},
		{name: "a comment's anchor", url: "https://github.com/ChessCom/explanation-engine/pull/8047#issuecomment-1", ok: true},
		{name: "an issue", url: "https://github.com/ChessCom/explanation-engine/issues/8047"},
		{name: "another host", url: "https://gitlab.com/ChessCom/explanation-engine/pull/8047"},
		{name: "not a url", url: "#8047"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, ok := ParseURL(tt.url)

			// Assert
			if ok != tt.ok || (ok && got != want) {
				t.Fatalf("ParseURL(%q) = %v, %v; want ok=%v", tt.url, got, ok, tt.ok)
			}
		})
	}
}

func TestRepositoryOfRemoteReadsEveryGitHubSpelling(t *testing.T) {
	tests := []struct {
		remote      string
		owner, repo string
		ok          bool
	}{
		{remote: "git@github.com:/dwcoates/doom-emacs-config.git", owner: "dwcoates", repo: "doom-emacs-config", ok: true},
		{remote: "git@github.com:ChessCom/explanation-engine.git", owner: "ChessCom", repo: "explanation-engine", ok: true},
		{remote: "https://github.com/ChessCom/explanation-engine", owner: "ChessCom", repo: "explanation-engine", ok: true},
		{remote: "ssh://git@github.com/ChessCom/definitions.git", owner: "ChessCom", repo: "definitions", ok: true},
		{remote: "git@gitlab.com:a/b.git"},
	}
	for _, tt := range tests {
		t.Run(tt.remote, func(t *testing.T) {
			// Act
			owner, repo, ok := repositoryOfRemote(tt.remote)

			// Assert
			if ok != tt.ok || owner != tt.owner || repo != tt.repo {
				t.Fatalf("repositoryOfRemote = %q, %q, %v; want %q, %q, %v", owner, repo, ok, tt.owner, tt.repo, tt.ok)
			}
		})
	}
}

type fakeRemotes struct {
	url string
	err error
}

func (f fakeRemotes) RemoteURL(context.Context, string, string) (string, bool, error) {
	return f.url, f.url != "", f.err
}

func TestResolveNamesAPullRequestOrSaysWhyNot(t *testing.T) {
	gitErr := errors.New("no such remote")
	tests := []struct {
		name       string
		text       string
		remotes    fakeRemotes
		want       watchkeys.PullRequestKey
		unparsable bool
		err        error
	}{
		{name: "a url", text: "https://github.com/o/r/pull/3", want: watchkeys.PullRequestKey{Owner: "o", Repo: "r", Number: 3}},
		{name: "a number in the repository, by its remote rather than its directory", text: "#4",
			remotes: fakeRemotes{url: "git@github.com:/dwcoates/doom-emacs-config.git"}, want: watchkeys.PullRequestKey{Owner: "dwcoates", Repo: "doom-emacs-config", Number: 4}},
		{name: "a number in a repository not on github.com", text: "#4", remotes: fakeRemotes{url: "git@gitlab.com:a/b.git"}, unparsable: true},
		{name: "a number in a repository with no origin", text: "#4", unparsable: true},
		{name: "text that names nothing", text: "the PR", unparsable: true},
		{name: "a remote that cannot be read", text: "#4", remotes: fakeRemotes{err: gitErr}, err: gitErr},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := Resolve(context.Background(), tt.remotes, "/repo", tt.text)

			// Assert
			var unparsable *UnparsableError
			switch {
			case tt.unparsable:
				if !errors.As(err, &unparsable) {
					t.Fatalf("Resolve = %v, want unparsable", err)
				}
			case tt.err != nil:
				if !errors.Is(err, tt.err) {
					t.Fatalf("Resolve = %v, want %v", err, tt.err)
				}
			case err != nil || got != tt.want:
				t.Fatalf("Resolve = %v, %v; want %v", got, err, tt.want)
			}
		})
	}
}

func TestURLOfSpellsTheAddressAsPullrefsDoes(t *testing.T) {
	// Arrange
	pr := watchkeys.PullRequestKey{Owner: "ChessCom", Repo: "gns-server", Number: 613}

	// Act
	got := URLOf(pr)

	// Assert: one spelling of the address, so the two never drift apart.
	if want := (pullrefs.Target{Owner: "ChessCom", Repo: "gns-server"}).PullURL("613"); got != want {
		t.Fatalf("URLOf = %q, want pullrefs' %q", got, want)
	}
}

func TestParseURLIsPullrefsReading(t *testing.T) {
	// Arrange
	raw := "https://github.com/ChessCom/gns-server/pull/613/files"
	owner, repo, number, _ := pullrefs.ParseURL(raw)

	// Act
	got, ok := ParseURL(raw)

	// Assert: one reading of a url, so the watcher and the store never key a
	// pull request two ways.
	if want := (watchkeys.PullRequestKey{Owner: owner, Repo: repo, Number: number}); !ok || got != want {
		t.Fatalf("ParseURL = %v, %v; want pullrefs' %v", got, ok, want)
	}
}

func TestOriginRepositoryReadsTheOriginsGitHubIdentity(t *testing.T) {
	broken := errors.New("No such remote 'origin'")
	tests := []struct {
		name                    string
		remotes                 fakeRemotes
		wantOwner, wantRepo     string
		wantOnGithub, wantError bool
	}{
		{name: "an origin on github.com", remotes: fakeRemotes{url: "git@github.com:dwcoates/doom-emacs-config.git"},
			wantOwner: "dwcoates", wantRepo: "doom-emacs-config", wantOnGithub: true},
		{name: "an origin off github.com", remotes: fakeRemotes{url: "git@gitlab.com:x/y.git"}},
		{name: "a repository with no origin", remotes: fakeRemotes{}},
		{name: "an origin that cannot be read", remotes: fakeRemotes{err: broken}, wantError: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			owner, repo, remote, onGithub, err := OriginRepository(context.Background(), tt.remotes, "/r")

			// Assert
			if (err != nil) != tt.wantError || tt.wantError && !errors.Is(err, broken) {
				t.Fatalf("err = %v, want error %v wrapping the read's", err, tt.wantError)
			}
			if owner != tt.wantOwner || repo != tt.wantRepo || onGithub != tt.wantOnGithub || !tt.wantError && remote != tt.remotes.url {
				t.Fatalf("OriginRepository = %q, %q, %q, %v; want %q, %q, the remote, %v", owner, repo, remote, onGithub, tt.wantOwner, tt.wantRepo, tt.wantOnGithub)
			}
		})
	}
}

func TestParseRunURL(t *testing.T) {
	tests := []struct {
		name string
		text string
		want watchkeys.GithubWorkflowRunKey
		ok   bool
	}{
		{name: "a run", text: "https://github.com/ChessCom/explanation-engine/actions/runs/43771255095", want: watchkeys.GithubWorkflowRunKey{Owner: "ChessCom", Repo: "explanation-engine", RunID: 43771255095}, ok: true},
		{name: "a run's job", text: "https://github.com/o/r/actions/runs/5/job/9", want: watchkeys.GithubWorkflowRunKey{Owner: "o", Repo: "r", RunID: 5}, ok: true},
		{name: "an attempt with a fragment", text: " https://github.com/o/r.js/actions/runs/5/attempts/2#summary ", want: watchkeys.GithubWorkflowRunKey{Owner: "o", Repo: "r.js", RunID: 5}, ok: true},
		{name: "a pull request", text: "https://github.com/o/r/pull/5", ok: false},
		{name: "a workflow, not a run", text: "https://github.com/o/r/actions/workflows/release.yaml", ok: false},
		{name: "another host", text: "https://gitlab.com/o/r/actions/runs/5", ok: false},
		{name: "a zero id", text: "https://github.com/o/r/actions/runs/0", ok: false},
		{name: "a bare id", text: "43771255095", ok: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := ParseRunURL(tt.text)

			// Assert
			var unparsable *UnparsableError
			if tt.ok && (err != nil || got != tt.want) {
				t.Fatalf("ParseRunURL(%q) = %v, %v; want %v", tt.text, got, err, tt.want)
			}
			if !tt.ok && !errors.As(err, &unparsable) {
				t.Fatalf("ParseRunURL(%q) = %v, %v; want an *UnparsableError", tt.text, got, err)
			}
		})
	}
}
