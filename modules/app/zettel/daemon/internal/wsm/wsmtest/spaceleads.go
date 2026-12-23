// Package wsmtest holds test fixtures of the workspace store's invariants, so
// every package's fake store holds them the one way.
package wsmtest

import (
	"time"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// RepositoryLeadID is the id of the fixture lead SpaceLeads gives REPO.
func RepositoryLeadID(repo ids.RepoID) ids.WorkspaceID {
	return ids.WorkspaceID("lead-" + string(repo))
}

// MergeQueueLeadID is the id of the fixture merge queue lead SpaceLeads gives
// REPO.
func MergeQueueLeadID(repo ids.RepoID) ids.WorkspaceID {
	return ids.WorkspaceID("merge-queue-lead-" + string(repo))
}

// LeadWorktreeOwedAt is when every lead SpaceLeads makes with its space began
// to owe its worktree.
var LeadWorktreeOwedAt = time.Date(2026, 12, 4, 0, 0, 0, 0, time.UTC)

// SpaceLeads answers the leads the store always holds (wsm's spaces.go) that
// a fixture's WORKSPACES leave out: the lead of every repository of
// REPOSITORIES with none among them, once per repository, folded as the
// repository is, its merge queue lead likewise, and the lead of every one of SUBSECTIONS whose id is not
// among them, its id, name and fold the subsection's. A fixture then names
// only the workspaces its case is about.
//
// A LEAD MADE WITH ITS SPACE OWES ITS WORKTREE (wsm's worktreeowed.go), as the
// store holds one whose worktree the daemon has not made: the fixture makes
// none, so it names no directory and owes one from LeadWorktreeOwedAt.
func SpaceLeads(workspaces []wsm.Workspace, repositories []wsm.Repository, subsections []wsm.Subsection) []wsm.Workspace {
	listed := map[ids.WorkspaceID]bool{}
	led := map[ids.RepoID]bool{}
	queueLed := map[ids.RepoID]bool{}
	for _, ws := range workspaces {
		listed[ws.ID] = true
		if ws.LeadsRepository() {
			led[ws.Repo] = true
		}
		if ws.LeadsMergeQueue() {
			queueLed[ws.Repo] = true
		}
	}
	var out []wsm.Workspace
	for _, repo := range repositories {
		if !led[repo.ID] {
			led[repo.ID] = true
			out = append(out, wsm.Workspace{
				ID: RepositoryLeadID(repo.ID), Repo: repo.ID, Dir: repo.Dir, Name: wsm.MainWorkspaceName(repo.Name),
				Branch: repo.DefaultBranch, Leads: wsm.SpaceRepository, ChildrenFolded: repo.Folded,
			})
		}
		if !queueLed[repo.ID] {
			queueLed[repo.ID] = true
			out = append(out, wsm.Workspace{
				ID: MergeQueueLeadID(repo.ID), Repo: repo.ID, Name: wsm.MergeQueueLeadName, Leads: wsm.SpaceMergeQueue,
				WorktreeOwedAt: owedAt(),
			})
		}
	}
	for _, sub := range subsections {
		if listed[ids.WorkspaceID(sub.ID)] {
			continue
		}
		kind := wsm.SpaceSubsection
		if sub.OneShots {
			kind = wsm.SpaceOneShots
		}
		out = append(out, wsm.Workspace{
			ID: ids.WorkspaceID(sub.ID), Repo: sub.Repo, Name: sub.Name, Leads: kind, ChildrenFolded: sub.Folded,
			WorktreeOwedAt: owedAt(),
		})
	}
	return out
}

// owedAt answers a lead's own copy of LeadWorktreeOwedAt.
func owedAt() *time.Time {
	at := LeadWorktreeOwedAt
	return &at
}
