// Package ghrefs reads the GitHub references a caller writes, on the
// daemon's side of the Watcher: a pull request's or a workflow run's
// github.com address, a `#<number>` against a worktree's `origin` remote,
// and a repository's GitHub identity off that remote. It is the daemon's,
// because only the daemon reads a worktree; the Watcher is handed the keys it
// resolves.
package ghrefs

import (
	"context"
	"fmt"
	"net/url"
	"regexp"
	"strconv"
	"strings"

	"zettel/daemon/internal/pullrefs"
	"zettel/daemon/internal/watchkeys"
)

// ParseURL answers the pull request a github.com url names, and false for any
// other url (pullrefs.ParseURL).
func ParseURL(raw string) (watchkeys.PullRequestKey, bool) {
	owner, repo, number, ok := pullrefs.ParseURL(raw)
	return watchkeys.PullRequestKey{Owner: owner, Repo: repo, Number: number}, ok
}

// URLOf is the pull request's web address.
func URLOf(pr watchkeys.PullRequestKey) string {
	return pullrefs.Target{Owner: pr.Owner, Repo: pr.Repo}.PullURL(strconv.FormatUint(uint64(pr.Number), 10))
}

// remoteShapes are the spellings of a github.com remote: scp-like ssh
// (`git@github.com:owner/repo.git`, with or without a leading slash in the
// path) and url forms (https, ssh, git).
var remoteShapes = []*regexp.Regexp{
	regexp.MustCompile(`^[A-Za-z0-9_.-]+@github\.com:/?([A-Za-z0-9][A-Za-z0-9-]*)/([A-Za-z0-9._-]+?)(?:\.git)?/?$`),
	regexp.MustCompile(`^(?:https?|ssh|git)://(?:[^@/]+@)?github\.com(?::[0-9]+)?/([A-Za-z0-9][A-Za-z0-9-]*)/([A-Za-z0-9._-]+?)(?:\.git)?/?$`),
}

// repositoryOfRemote answers the GitHub owner and name a remote url names,
// and false for a remote that is not on github.com. It is unexported: every
// other package reads a repository's identity through OriginRepository.
func repositoryOfRemote(remote string) (owner, repo string, ok bool) {
	for _, shape := range remoteShapes {
		if m := shape.FindStringSubmatch(strings.TrimSpace(remote)); m != nil {
			return m[1], m[2], true
		}
	}
	return "", "", false
}

// RemoteReader is the part of the git leaf a `#<number>` reference reads.
type RemoteReader interface {
	RemoteURL(ctx context.Context, repoDir, remote string) (url string, set bool, err error)
}

// OriginRepository reads the `origin` remote of the repository whose checkout
// is REPODIR and answers the GitHub owner and name it names, ONGITHUB false
// (with the remote, for the caller to name) for one off github.com, and false
// with no remote for a repository that has no origin at all. A remote that
// cannot be read is the git leaf's error. It is the one reading of a
// repository's GitHub identity off its origin, so a `#<number>` reference, a
// merge-queue subscription and a feed's pull request links name the same
// repository.
func OriginRepository(ctx context.Context, git RemoteReader, repoDir string) (owner, repo, remote string, onGithub bool, err error) {
	remote, set, err := git.RemoteURL(ctx, repoDir, "origin")
	if err != nil {
		return "", "", "", false, fmt.Errorf("ghrefs: read the origin remote of %s: %w", repoDir, err)
	}
	if !set {
		return "", "", "", false, nil
	}
	owner, repo, onGithub = repositoryOfRemote(remote)
	return owner, repo, remote, onGithub, nil
}

// shortRef is `#<number>`.
var shortRef = regexp.MustCompile(`^#([1-9][0-9]*)$`)

// UnparsableError is text that names no pull request. It is an answer to the
// caller, never a failure of the daemon.
type UnparsableError struct {
	Text   string
	Reason string
}

func (e *UnparsableError) Error() string {
	return fmt.Sprintf("ghrefs: %q names no pull request: %s", e.Text, e.Reason)
}

// Resolve answers the pull request TEXT names: a github.com pull request url,
// or `#<number>` in the repository whose main checkout is REPODIR, through its
// `origin` remote. Text that names none is an *UnparsableError; a remote that
// cannot be read is the git leaf's error.
func Resolve(ctx context.Context, git RemoteReader, repoDir, text string) (watchkeys.PullRequestKey, error) {
	if pr, ok := ParseURL(text); ok {
		return pr, nil
	}
	m := shortRef.FindStringSubmatch(strings.TrimSpace(text))
	if m == nil {
		return watchkeys.PullRequestKey{}, &UnparsableError{Text: text, Reason: "not a github.com pull request url, nor `#<number>`"}
	}
	n, err := strconv.ParseUint(m[1], 10, 32)
	if err != nil {
		return watchkeys.PullRequestKey{}, &UnparsableError{Text: text, Reason: "the number is out of range"}
	}
	owner, repo, remote, ok, err := OriginRepository(ctx, git, repoDir)
	if err != nil {
		return watchkeys.PullRequestKey{}, err
	}
	if !ok && remote == "" {
		return watchkeys.PullRequestKey{}, &UnparsableError{Text: text, Reason: "the repository has no origin remote"}
	}
	if !ok {
		return watchkeys.PullRequestKey{}, &UnparsableError{Text: text, Reason: fmt.Sprintf("the repository's origin %q is not on github.com", remote)}
	}
	return watchkeys.PullRequestKey{Owner: owner, Repo: repo, Number: uint32(n)}, nil
}

// runPath is a github.com workflow run's path: /owner/repo/actions/runs/id,
// optionally followed by an attempt, a job, or a fragment.
var runPath = regexp.MustCompile(`^/([A-Za-z0-9][A-Za-z0-9-]*)/([A-Za-z0-9._-]+)/actions/runs/([1-9][0-9]*)(?:/.*)?$`)

// ParseRunURL answers the run a github.com url names, or an
// *UnparsableError for any other text.
func ParseRunURL(raw string) (watchkeys.GithubWorkflowRunKey, error) {
	u, err := url.Parse(strings.TrimSpace(raw))
	if err != nil || (u.Scheme != "https" && u.Scheme != "http") || !strings.EqualFold(u.Host, "github.com") {
		return watchkeys.GithubWorkflowRunKey{}, &UnparsableError{Text: raw, Reason: "not a github.com url"}
	}
	m := runPath.FindStringSubmatch(u.Path)
	if m == nil {
		return watchkeys.GithubWorkflowRunKey{}, &UnparsableError{Text: raw, Reason: "not a workflow run's address (/OWNER/REPO/actions/runs/ID)"}
	}
	id, err := strconv.ParseUint(m[3], 10, 64)
	if err != nil {
		return watchkeys.GithubWorkflowRunKey{}, &UnparsableError{Text: raw, Reason: "the run id is out of range"}
	}
	return watchkeys.GithubWorkflowRunKey{Owner: m[1], Repo: m[2], RunID: id}, nil
}
