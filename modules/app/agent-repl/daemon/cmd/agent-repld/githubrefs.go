package main

import (
	"strings"

	agentreplv1 "agentrepl/proto/agentrepl/v1"

	"agent-repld/internal/wsm"
)

// The agent API's spellings of the GitHub keys the command line reads, each
// one mapping, here.

// pullRequestRef spells KEY as the agent API does.
func pullRequestRef(key wsm.PullRequestKey) *agentreplv1.PullRequestRef {
	return &agentreplv1.PullRequestRef{Owner: key.Owner, Repo: key.Repo, Number: key.Number}
}

// mergeQueueRef spells KEY as the agent API does.
func mergeQueueRef(key wsm.GithubMergeQueueKey) *agentreplv1.GithubMergeQueueRef {
	return &agentreplv1.GithubMergeQueueRef{Repository: &agentreplv1.GithubRepositoryRef{Owner: key.Owner, Repo: key.Repo}, Branch: key.Branch}
}

// workflowRunRef spells KEY as the agent API does.
func workflowRunRef(key wsm.GithubWorkflowRunKey) *agentreplv1.GithubWorkflowRunRef {
	return &agentreplv1.GithubWorkflowRunRef{Repository: &agentreplv1.GithubRepositoryRef{Owner: key.Owner, Repo: key.Repo}, RunId: key.RunID}
}

// pullRequestEventPrefix opens every agentrepl.v1.PullRequestNoticeEvent
// value's name.
const pullRequestEventPrefix = "PULL_REQUEST_NOTICE_EVENT_"

// pullRequestEventNames are pr-subscribe's -events spellings, read off the
// contract's enum itself (its value's name less the prefix, lowercased), so a
// new event is spelled here with no second list to keep in step; in number
// order.
func pullRequestEventNames() ([]string, map[string]agentreplv1.PullRequestNoticeEvent) {
	byName := map[string]agentreplv1.PullRequestNoticeEvent{}
	var names []string
	for n := int32(1); ; n++ {
		name, declared := agentreplv1.PullRequestNoticeEvent_name[n]
		if !declared {
			break
		}
		spelled := strings.ToLower(strings.TrimPrefix(name, pullRequestEventPrefix))
		names = append(names, spelled)
		byName[spelled] = agentreplv1.PullRequestNoticeEvent(n)
	}
	return names, byName
}
