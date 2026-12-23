package main

import (
	"strings"

	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/wsm"
)

// The agent API's spellings of the GitHub keys the command line reads, each
// one mapping, here.

// pullRequestRef spells KEY as the agent API does.
func pullRequestRef(key wsm.PullRequestKey) *zettelv1.PullRequestRef {
	return &zettelv1.PullRequestRef{Owner: key.Owner, Repo: key.Repo, Number: key.Number}
}

// mergeQueueRef spells KEY as the agent API does.
func mergeQueueRef(key wsm.GithubMergeQueueKey) *zettelv1.GithubMergeQueueRef {
	return &zettelv1.GithubMergeQueueRef{Repository: &zettelv1.GithubRepositoryRef{Owner: key.Owner, Repo: key.Repo}, Branch: key.Branch}
}

// workflowRunRef spells KEY as the agent API does.
func workflowRunRef(key wsm.GithubWorkflowRunKey) *zettelv1.GithubWorkflowRunRef {
	return &zettelv1.GithubWorkflowRunRef{Repository: &zettelv1.GithubRepositoryRef{Owner: key.Owner, Repo: key.Repo}, RunId: key.RunID}
}

// pullRequestEventPrefix opens every zettel.v1.PullRequestNoticeEvent
// value's name.
const pullRequestEventPrefix = "PULL_REQUEST_NOTICE_EVENT_"

// pullRequestEventNames are pr-subscribe's -events spellings, read off the
// contract's enum itself (its value's name less the prefix, lowercased), so a
// new event is spelled here with no second list to keep in step; in number
// order.
func pullRequestEventNames() ([]string, map[string]zettelv1.PullRequestNoticeEvent) {
	byName := map[string]zettelv1.PullRequestNoticeEvent{}
	var names []string
	for n := int32(1); ; n++ {
		name, declared := zettelv1.PullRequestNoticeEvent_name[n]
		if !declared {
			break
		}
		spelled := strings.ToLower(strings.TrimPrefix(name, pullRequestEventPrefix))
		names = append(names, spelled)
		byName[spelled] = zettelv1.PullRequestNoticeEvent(n)
	}
	return names, byName
}
