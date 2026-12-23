// Package watchkeys names what the daemon and the Watcher service both name:
// a GitHub pull request, merge queue and workflow run, a Slack thread, and
// how a pull request stands. It is a leaf both sides import, proto-free, so
// the Watcher's closure carries no core proto through it
// (services/AGENTS.md, "An auxiliary service is isolated from the daemon"),
// and a key spelled in a record by one side is read back by the other with
// the same rule.
package watchkeys

import (
	"fmt"
	"regexp"
	"strconv"
	"strings"

	"zettel/daemon/internal/slacklink"
)

// PullRequestKey names one pull request on github.com.
type PullRequestKey struct {
	Owner  string
	Repo   string
	Number uint32
}

// String is the key as `owner/repo#number`, the subject an untold notice is
// recorded under and the spelling every record carries.
func (k PullRequestKey) String() string { return fmt.Sprintf("%s/%s#%d", k.Owner, k.Repo, k.Number) }

// Valid reports whether every part is set.
func (k PullRequestKey) Valid() bool { return k.Owner != "" && k.Repo != "" && k.Number > 0 }

// ParsePullRequestKey reads a key spelled `owner/repo#number`.
func ParsePullRequestKey(text string) (PullRequestKey, error) {
	slug, number, ok := strings.Cut(text, "#")
	owner, repo, ok2 := strings.Cut(slug, "/")
	var n uint32
	if _, err := fmt.Sscanf(number, "%d", &n); !ok || !ok2 || err != nil || fmt.Sprint(n) != number {
		return PullRequestKey{}, fmt.Errorf("watchkeys: %q is not a pull request key", text)
	}
	key := PullRequestKey{Owner: owner, Repo: repo, Number: n}
	if !key.Valid() {
		return PullRequestKey{}, fmt.Errorf("watchkeys: %q is not a pull request key", text)
	}
	return key, nil
}

// PullRequestEnd is how a followed pull request ended.
type PullRequestEnd struct {
	// Merged is true for a merge, false for a close without one.
	Merged bool
	// MergeSHA is the merge commit; empty unless Merged.
	MergeSHA string
}

// PullRequestState is how a pull request stands on GitHub.
type PullRequestState string

// The states. The zero value is a state never read.
const (
	PullRequestStateDraft  PullRequestState = "draft"
	PullRequestStateOpen   PullRequestState = "open"
	PullRequestStateMerged PullRequestState = "merged"
	PullRequestStateClosed PullRequestState = "closed"
)

// Valid reports whether the state is one of the four.
func (s PullRequestState) Valid() bool {
	switch s {
	case PullRequestStateDraft, PullRequestStateOpen, PullRequestStateMerged, PullRequestStateClosed:
		return true
	}
	return false
}

// GithubMergeQueueKey names one repository branch's merge queue on
// github.com.
type GithubMergeQueueKey struct {
	Owner  string
	Repo   string
	Branch string
}

// String is the key as `owner/repo@branch`, the subject an untold notice is
// recorded under and the spelling every record carries. A GitHub owner or
// repository name holds no `@`, so the first one is the separator however
// the branch is named.
func (k GithubMergeQueueKey) String() string {
	return fmt.Sprintf("%s/%s@%s", k.Owner, k.Repo, k.Branch)
}

// Valid reports whether every part is set.
func (k GithubMergeQueueKey) Valid() bool { return k.Owner != "" && k.Repo != "" && k.Branch != "" }

// githubMergeQueueKeyText is `owner/repo@branch`.
var githubMergeQueueKeyText = regexp.MustCompile(`^([^/@]+)/([^/@]+)@(.+)$`)

// ParseGithubMergeQueueKey reads a key spelled `owner/repo@branch`.
func ParseGithubMergeQueueKey(text string) (GithubMergeQueueKey, error) {
	m := githubMergeQueueKeyText.FindStringSubmatch(text)
	if m == nil {
		return GithubMergeQueueKey{}, fmt.Errorf("watchkeys: %q is not a merge queue key", text)
	}
	return GithubMergeQueueKey{Owner: m[1], Repo: m[2], Branch: m[3]}, nil
}

// GithubWorkflowRunKey names one GitHub Actions workflow run.
type GithubWorkflowRunKey struct {
	Owner string
	Repo  string
	// RunID is GitHub's id of the run; ids exceed 32 bits.
	RunID uint64
}

// String is the key as `owner/repo/runs/id`, the subject an untold notice is
// recorded under and the spelling every record carries. A GitHub owner or
// repository name holds no `/`, so it reads back unambiguously.
func (k GithubWorkflowRunKey) String() string {
	return fmt.Sprintf("%s/%s/runs/%d", k.Owner, k.Repo, k.RunID)
}

// Valid reports whether every part is set.
func (k GithubWorkflowRunKey) Valid() bool { return k.Owner != "" && k.Repo != "" && k.RunID != 0 }

// githubWorkflowRunKeyText is `owner/repo/runs/id`.
var githubWorkflowRunKeyText = regexp.MustCompile(`^([^/]+)/([^/]+)/runs/([1-9][0-9]*)$`)

// ParseGithubWorkflowRunKey reads a key spelled `owner/repo/runs/id`.
func ParseGithubWorkflowRunKey(text string) (GithubWorkflowRunKey, error) {
	m := githubWorkflowRunKeyText.FindStringSubmatch(text)
	if m == nil {
		return GithubWorkflowRunKey{}, fmt.Errorf("watchkeys: %q is not a workflow run key", text)
	}
	id, err := strconv.ParseUint(m[3], 10, 64)
	if err != nil {
		return GithubWorkflowRunKey{}, fmt.Errorf("watchkeys: %q is not a workflow run key: %w", text, err)
	}
	return GithubWorkflowRunKey{Owner: m[1], Repo: m[2], RunID: id}, nil
}

// SlackThreadKey names one Slack thread: its channel and root timestamp.
type SlackThreadKey struct {
	Channel  string
	ThreadTS string
}

// String is the key as `channel/thread_ts`, the spelling every record carries.
func (k SlackThreadKey) String() string { return k.Channel + "/" + k.ThreadTS }

// Valid reports whether both parts are set.
func (k SlackThreadKey) Valid() bool { return k.Channel != "" && k.ThreadTS != "" }

// SlackThreadNamed reports whether a subscription to KEY, taken through the
// link URL, follows the thread THREAD names: the subscription rooted at the
// link's message, or the one whose own link names that message. The ONE rule
// every "is this thread subscribed" question answers by, so a verb that finds
// a subscription and a view that draws one never disagree about which thread
// a link names.
func SlackThreadNamed(key SlackThreadKey, url string, thread slacklink.Thread) bool {
	if key.Channel != thread.Channel {
		return false
	}
	if key.ThreadTS == thread.TS {
		return true
	}
	named, err := slacklink.ParseThread(url)
	return err == nil && named.TS == thread.TS
}

// Priority is a workspace's roster ordering priority: what a workspace is
// created with, and what a Slack reaction binding gives the workspace its
// intake forks into. ITS VALUES ARE DURABLE: both sides store them.
type Priority int

// The priorities, highest first.
const (
	PriorityP05 Priority = iota
	PriorityP1
	PriorityP2
	PriorityP3
)

// Valid reports whether the priority is a declared one.
func (p Priority) Valid() bool { return p >= PriorityP05 && p <= PriorityP3 }

// prioritySpellings are the command line's, in level order: the one table
// `-priority` is written and read by.
var prioritySpellings = map[Priority]string{PriorityP05: "p05", PriorityP1: "p1", PriorityP2: "p2", PriorityP3: "p3"}

// Spelled spells P as `-priority` does. A level no one declares is a defect,
// and panics.
func (p Priority) Spelled() string {
	text, ok := prioritySpellings[p]
	if !ok {
		panic(fmt.Sprintf("watchkeys: no priority %d", int(p)))
	}
	return text
}

// ParsePriority reads a `-priority` spelling, false for one that names no
// level.
func ParsePriority(text string) (Priority, bool) {
	for p, spelled := range prioritySpellings {
		if spelled == text {
			return p, true
		}
	}
	return 0, false
}

// SlackThreadMode is what a workspace subscribed to a Slack thread may do in
// it: read only, reply on its own, or act on requests and report back. ITS
// VALUES ARE DURABLE spellings, stored by the Watcher and named by the
// daemon's creates.
type SlackThreadMode string

// The modes.
const (
	SlackThreadModeListen   SlackThreadMode = "listen"
	SlackThreadModeRespond  SlackThreadMode = "respond"
	SlackThreadModeInteract SlackThreadMode = "interact"
)

// Valid reports whether the mode is one of the declared three.
func (m SlackThreadMode) Valid() bool {
	return m == SlackThreadModeListen || m == SlackThreadModeRespond || m == SlackThreadModeInteract
}
