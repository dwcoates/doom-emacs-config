package sidebar

import (
	"fmt"
	"slices"

	frontendv1 "agentrepl/proto/frontend/v1"
	workspacev1 "agentrepl/proto/workspace/v1"
	"agentrepl/protohelpers/rosterwalk"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/repodivergence"
	"agent-repld/internal/wsm"
)

// MergedSectionLabel is the Recently Merged section's heading (owner
// request, 2026-11-01; it was "Deploys", which drew the queues too). It has
// one author for the same reason every other drawn string does.
const MergedSectionLabel = "Recently Merged"

// MergeQueueSpaceLabel is the merge queue space's header, named as the
// one-shots space is (the approved mock,
// docs/mocks/sidebar-overhaul/merge-queue-options.html).
const MergeQueueSpaceLabel = "Merge queue"

// BacklogSectionLabel is the backlog's heading. The section
// is drawn as the BACKLOG (owner request, 2026-10-26).
const BacklogSectionLabel = "Backlog"

// OpenSectionLabel is the open-workspaces section's heading.
const OpenSectionLabel = "Open"

// repositoryView resolves the Open section from the Open tree (openTree):
// ONE ROW PER REPOSITORY, its lead drawn as its header, in the arrangement's
// order, every space beneath it its lead's row, each open row carrying its
// tab numbered in this very walk (tabNumberer), so the sidebar's numbers and
// the tab bar's are one fact.
//
// A repository with no rows still draws its header, and a subsection with no
// rows still draws: both are registered, and a space that vanished when its
// last workspace left would make the grouping flicker (and leave an empty
// subsection nowhere to drag a workspace into).
func (r *resolver) repositoryView(spaces []openNode, orphans map[ids.RepoID][]wsm.Workspace, rc rowContext, log dlog.Logger) *frontendv1.RosterRepositoryView {
	out := &frontendv1.RosterRepositoryView{}
	numbers := &tabNumberer{}
	for _, space := range spaces {
		repoLog := log.With(dlog.Context{"repo_id": string(space.space.repo.ID)})
		out.Spaces = append(out.Spaces, r.openRow(space, nil, numbers, rc, repoLog))
	}
	r.assertRepositoryInvariant(orphans, "daemon.sidebar.repository_view", "the repo grouping", log)
	// THE KEYS NUMBER THE SECTION SHOWN: Open's tabs, narrowed or not, or
	// none of them while another section is shown (shownsection.go).
	if r.state.follow.shown == wsm.ShowsOpen {
		narrowTabs(out.Spaces, r.state.reg.View.KeysNarrowedTo, r.state.selected, log)
	} else {
		unnumberOpen(out.Spaces)
	}
	r.state.spaces = out.Spaces
	out.OpenCount = openCount(out.Spaces)
	return out
}

// openCount counts ROWS, open rows of the Open section, as the Open heading
// does (frontendv1.RosterOpenCount): every row of their walk, nested family
// rows included, and the ones among them no fold hides, which are exactly the
// rows whose tab this walk numbered. A header whose lead takes no tab is no
// workspace row of the count. A row without a tab arm is a resolver that
// skipped its numbering, and panics.
func openCount(rows []*frontendv1.RosterOpenRow) *frontendv1.RosterOpenCount {
	count := &frontendv1.RosterOpenCount{}
	for _, row := range rosterwalk.FlattenOpen(rows) {
		switch tab := row.GetTab().GetTab().(type) {
		case *frontendv1.RosterOpenRowTab_Numbered, *frontendv1.RosterOpenRowTab_Unnumbered:
			count.Workspaces++
			count.Unfolded++
		case *frontendv1.RosterOpenRowTab_Folded:
			count.Workspaces++
		case *frontendv1.RosterOpenRowTab_Untabbed:
		default:
			panic(fmt.Sprintf("sidebar: open row %s carries no tab arm (%T)", row.GetRow().GetWorkspace().GetWorkspace().GetId(), tab))
		}
	}
	return count
}

// foldHides states the fold indicator (frontendv1.RosterFoldHides, owner
// ruling 2026-12-01) of a box over the rows COUNT counts (openCount), at every
// depth: how many of them are hidden, their tab folded. It is THE ONE count of
// a fold indicator, for every kind of space alike, and it is nil while nothing
// under the box is hidden (empty, or every row surfaced), so a box that hides
// nothing draws neither the strike nor the count. COUNTED says whether the
// box counts at all: a folded box does, and so does an expanded one that no
// fold above covers, for what a collapsed descendant's fold (a cold-gated
// child's, say) hides under it.
func foldHides(counted bool, count *frontendv1.RosterOpenCount) *frontendv1.RosterFoldHides {
	hidden := hiddenOf(count)
	if !counted || hidden == 0 {
		return nil
	}
	return &frontendv1.RosterFoldHides{Workspaces: hidden}
}

// repoQueue is one repository's merge queue as its space draws it
// (queueSpace): the merges in line front first, and the pause.
type repoQueue struct {
	line        []QueueEntry
	remediating []QueueEntry
	pause       *wsm.MergeQueuePause
	deployCheck *DeployCheckHold
	// github are the repository's workspaces standing in a GitHub merge
	// queue, in queue order.
	github []GithubQueueEntry
	// offQueue are the repository's merges off their queue, oldest departure
	// first.
	offQueue []OffQueueEntry
	// mediation is the deploy check the queue waits on, nil for none.
	mediation *QueueDeployCheck
	// deploying is the landed merge still deploying, nil for none.
	deploying *QueueEntry
}

// repoQueues answers every repository's merge queue, keyed by the repository
// of the workspace each merge runs in: a queue is keyed by its repository's
// git common dir, which only the merge orchestrator resolves, and every merge
// on one queue is a workspace of that queue's repository.
//
// TWO QUEUES ON ONE REPOSITORY, and a merge naming a workspace the registry
// does not carry, are INVARIANT VIOLATIONS (one queue per repository; a queue
// entry references a registered workspace), recorded loudly here as
// assertRepositoryInvariant records its own. Nothing is dropped to hide the
// first: both queues' merges are drawn, in queue-key order. A merge with no
// record cannot be drawn and is named in the record.
func (r *resolver) repoQueues(log dlog.Logger) map[ids.RepoID]repoQueue {
	const op = "daemon.sidebar.queue_lines"
	keys := make([]wsm.RepoKey, 0, len(r.state.queues))
	for key := range r.state.queues {
		keys = append(keys, key)
	}
	slices.Sort(keys)
	out := map[ids.RepoID]repoQueue{}
	queueOf := map[ids.RepoID]wsm.RepoKey{}
	claim := func(key wsm.RepoKey, repo ids.RepoID, ws ids.WorkspaceID) {
		if first, seen := queueOf[repo]; seen && first != key {
			log.Error(op, "two merge queues hold merges of one repository; both are drawn", dlog.Context{
				"repo_id": string(repo), "first_queue": string(first), "second_queue": string(key), "workspace_id": string(ws),
				"invariant_violation": "one merge queue per repository"})
			return
		}
		queueOf[repo] = key
	}
	for _, key := range keys {
		q := r.state.queues[key]
		// THE QUEUE'S REPOSITORY CARRIES ITS PAUSE whether or not a merge
		// stands on it, so an empty queue's header still draws it.
		if q.repository != "" {
			claim(key, q.repository, "")
			onQueue(out, q.repository, q, func(*repoQueue) {})
		}
		for _, entry := range q.line {
			ws, ok := r.state.record(entry.Workspace)
			if !ok {
				log.Error(op, "a merge in line names a workspace the registry does not carry, so its queue row is not drawn", dlog.Context{
					"repo": string(key), "workspace_id": string(entry.Workspace),
					"invariant_violation": "a merge queue entry references a registered workspace"})
				continue
			}
			claim(key, ws.Repo, entry.Workspace)
			onQueue(out, ws.Repo, q, func(rq *repoQueue) { rq.line = append(rq.line, entry) })
		}
		for _, entry := range q.remediating {
			ws, ok := r.state.record(entry.Workspace)
			if !ok {
				log.Error(op, "a merge remediating out of line names a workspace the registry does not carry, so it is not drawn", dlog.Context{
					"repo": string(key), "workspace_id": string(entry.Workspace),
					"invariant_violation": "a merge queue entry references a registered workspace"})
				continue
			}
			claim(key, ws.Repo, entry.Workspace)
			onQueue(out, ws.Repo, q, func(rq *repoQueue) { rq.remediating = append(rq.remediating, entry) })
		}
		if d := q.deploying; d != nil {
			ws, ok := r.state.record(d.Workspace)
			if !ok {
				log.Error(op, "the landed merge still deploying names a workspace the registry does not carry, so it is not drawn", dlog.Context{
					"repo": string(key), "workspace_id": string(d.Workspace),
					"invariant_violation": "a merge queue entry references a registered workspace"})
			} else {
				claim(key, ws.Repo, d.Workspace)
				onQueue(out, ws.Repo, q, func(rq *repoQueue) { rq.deploying = d })
			}
		}
		// THE MEDIATION NAMES THE REPOSITORY whose queue it holds: the
		// lead is no workspace the sidebar draws.
		if m := q.mediation; m != nil {
			claim(key, m.Repo, "")
			onQueue(out, m.Repo, q, func(rq *repoQueue) { rq.mediation = m })
		}
	}
	for _, entry := range r.state.github {
		ws, ok := r.state.record(entry.Workspace)
		if !ok {
			log.Error(op, "a workspace standing in a GitHub merge queue is not in the registry, so it is not drawn", dlog.Context{
				"workspace_id":        string(entry.Workspace),
				"invariant_violation": "a pull request's owner is a registered workspace"})
			continue
		}
		rq := out[ws.Repo]
		rq.github = append(rq.github, entry)
		out[ws.Repo] = rq
	}
	for _, entry := range r.state.offQueue {
		ws, ok := r.state.record(entry.Workspace)
		if !ok {
			log.Error(op, "a merge off its queue names a workspace the registry does not carry, so it is not drawn", dlog.Context{
				"workspace_id": string(entry.Workspace), "invariant_violation": "a merge off its queue references a registered workspace"})
			continue
		}
		// A CLOSE ENDS THE REQUEST in the close's own store write
		// (wsm.markFinishedInTx), and the roster learns of the close from the
		// registry before the orchestrator's next set arrives, so a closed
		// workspace's merge is already gone.
		if ws.Finished {
			continue
		}
		rq := out[ws.Repo]
		rq.offQueue = append(rq.offQueue, entry)
		out[ws.Repo] = rq
	}
	return out
}

// onQueue files part of queue Q under REPO's merge queue in OUT: the
// repository's queue takes Q's pause and deploy check hold, and ADD adds the
// part to it. Every part of a queue repoQueues files goes through it, so no
// part is filed without its queue's hold.
func onQueue(out map[ids.RepoID]repoQueue, repo ids.RepoID, q mergeQueue, add func(*repoQueue)) {
	rq := out[repo]
	rq.pause, rq.deployCheck = q.pause, q.deployCheck
	add(&rq)
	out[repo] = rq
}

// openRow composes one open row, its tab, and its open family below it: its
// own-repository children, then one repository block per other repository,
// each headed by one divider naming its repository
// (frontend.v1.RosterOpenRow.repository_blocks). Tabs are numbered in that
// same order, so a block's rows take their tabs after the own-repository
// children's. FOLD is the fold over the rows above NODE (walkOpen's).
func (r *resolver) openRow(node openNode, fold *Fold, numbers *tabNumberer, rc rowContext, log dlog.Logger) *frontendv1.RosterOpenRow {
	own := headerFold(node, fold)
	out := &frontendv1.RosterOpenRow{Row: r.row(node.ws, rc, log), RecencyGutter: r.recencyGutter(node.ws.ID)}
	// A VISIBLE ROW'S TAB IS NUMBERED, whatever folds cover it, and one a fold
	// covers is drawn inside the fold (wsm.Visibilities): the bar and the
	// sidebar draw exactly the workspaces the editor holds. A lead that takes
	// no tab is drawn as its header, which no fold covers.
	if leadTakesTab(node) {
		drawn := r.state.visibility[node.ws.ID].Visible()
		out.Tab, out.FoldCover = numbers.tab(!drawn), foldCoverOf(own != nil, drawn, r.state.drawnIfCovered[node.ws.ID])
	} else {
		out.Tab, out.FoldCover = untabbed(), foldCoverOf(own != nil, true, true)
	}
	// THE CHILDREN FOLD COVERS EVERY CHILD, the own-repository ones and every
	// repository block's rows alike (frontend.v1.RosterOpenRow.children_fold).
	// A REPOSITORY'S FOLD IS STATED WHATEVER ITS MEMBERS, so an empty
	// repository folds too: its fold is what lets its lead's page unload.
	if len(node.children) > 0 || len(node.blocks) > 0 || (node.space != nil && node.space.kind == wsm.SpaceRepository) {
		out.ChildrenFold = childrenFold(node.ws.ChildrenFolded)
	}
	kin := familyFold(node, own)
	for _, child := range node.children {
		out.Children = append(out.Children, r.openRow(child, kin, numbers, rc, log))
	}
	for _, block := range node.blocks {
		repo := r.blockRepository(node.ws, block.repo, log)
		composed := &frontendv1.RosterOpenRowRepositoryBlock{
			Repository: repoKey(repo).Repository,
			Divider:    &frontendv1.RosterOpenRowRepositoryDivider{Name: repo.Name, MainWorkspace: r.mainWorkspace(repo)},
		}
		for _, child := range block.members {
			composed.Rows = append(composed.Rows, r.openRow(child, kin, numbers, rc, log))
		}
		out.RepositoryBlocks = append(out.RepositoryBlocks, composed)
	}
	// THE ROW'S FOLD INDICATOR counts its whole family hidden, the
	// own-repository children and every block's rows, at every depth
	// (frontend.v1.RosterOpenRow.fold_hides): under its own fold, or, for an
	// ordinary workspace no fold above covers, under a descendant's.
	family := openCount(rosterwalk.OpenFamily(out))
	out.FoldHides = foldHides(node.ws.ChildrenFolded || (node.space == nil && own == nil), family)
	// THE SPACE'S HEADER counts what its family hides, so it is stated once
	// the family is composed.
	out.Space = r.spaceHeader(node, rc.queue, hiddenOf(family))
	return out
}

// spaceHeader states the header NODE is drawn as (frontend.v1.RosterOpenRow.space),
// nil for an ordinary workspace's row. A repository's header carries its key
// and its divergence, a subsection's and the one-shots' their key, the lead's
// id (frontend.v1.RosterOpenRowSpaceSubsection.key).
func (r *resolver) spaceHeader(node openNode, queue queueSpace, hidden uint32) *frontendv1.RosterOpenRowSpace {
	if node.space == nil {
		return nil
	}
	out := &frontendv1.RosterOpenRowSpace{Name: &frontendv1.RosterOpenRowSpaceName{Text: node.space.name}}
	if node.space.kind == wsm.SpaceMergeQueue {
		out.Kind = &frontendv1.RosterOpenRowSpace_MergeQueue{MergeQueue: queue.header(r, node.space.repo, hidden)}
		return out
	}
	return withSpaceKind(out, node, r.state.divergence[node.space.repo.ID], hidden)
}

// hiddenOf is how many of the rows COUNT counts (openCount) are hidden, their
// tab folded: the rows no fold surfaces, at every depth. It is THE ONE
// subtraction of a hidden count, read by the fold indicator (foldHides) and
// by every space header's count
// (frontend.v1.RosterOpenRowSpaceSubsectionCount.hidden,
// RosterOpenRowSpaceOneShotsCount.hidden, RosterOpenRowSpaceMergeQueueCount.hidden).
func hiddenOf(count *frontendv1.RosterOpenCount) uint32 {
	return count.GetWorkspaces() - count.GetUnfolded()
}

// mainWorkspace answers REPO's lead (wsm.Workspace.LeadsRepository) as the
// ref a click on a block divider's name selects, as a click on its space's
// header does: its header is drawn whatever its own closed state
// (leadAlwaysListed). Nil when the registry holds none for it.
func (r *resolver) mainWorkspace(repo wsm.Repository) *workspacev1.WorkspaceRef {
	for _, ws := range r.state.reg.Workspaces {
		if ws.Repo == repo.ID && ws.LeadsRepository() {
			return ws.Ref()
		}
	}
	return nil
}

// blockRepository answers repository ID of a block under PARENT. A block
// whose repository the registry does not carry is an invariant violation
// (assertRepositoryInvariant) and fails hard.
func (r *resolver) blockRepository(parent wsm.Workspace, id ids.RepoID, log dlog.Logger) wsm.Repository {
	if repo, ok := r.repositoryByID(id); ok {
		return repo
	}
	log.Error("daemon.sidebar.repository_block", "a repository block names a repository the registry does not carry",
		dlog.Context{"parent_id": string(parent.ID), "repo_id": string(id), "invariant_violation": "workspace.Repo names no registered repository"})
	panic(fmt.Sprintf("sidebar: a block under workspace %s names repository %s, which the registry does not carry", parent.ID, id))
}

// repositoryOf returns the registered repository WS belongs to, and whether
// the registry carries it. The one lookup every row-level repository fact
// (the divider, RosterRow.repository) goes through; each caller decides how
// a repository the registry does not carry fails.
func (r *resolver) repositoryOf(ws wsm.Workspace) (wsm.Repository, bool) {
	return r.repositoryByID(ws.Repo)
}

// repositoryByID returns the registered repository ID, and whether the
// registry carries it: repositoryOf's lookup, for a repository named by id
// rather than by a workspace (a repository block's).
func (r *resolver) repositoryByID(id ids.RepoID) (wsm.Repository, bool) {
	for _, repo := range r.state.reg.Repositories {
		if repo.ID == id {
			return repo, true
		}
	}
	return wsm.Repository{}, false
}

// repoKey is a repository's join key, as its section and its merged group
// both carry it.
func repoKey(repo wsm.Repository) *frontendv1.RosterRepoKey {
	return &frontendv1.RosterRepoKey{
		Repository: &workspacev1.RepositoryRef{Id: string(repo.ID), Dir: repo.Dir}}
}

// childrenFold states a row's children's fold, the fold of the space the
// row's workspace leads: the ONE arm the sidebar and the Emacs tab bar both
// draw from.
func childrenFold(folded bool) *frontendv1.RosterOpenRowChildrenFold {
	if folded {
		return &frontendv1.RosterOpenRowChildrenFold{Fold: &frontendv1.RosterOpenRowChildrenFold_Collapsed{
			Collapsed: &frontendv1.RosterOpenRowChildrenCollapsed{}}}
	}
	return &frontendv1.RosterOpenRowChildrenFold{Fold: &frontendv1.RosterOpenRowChildrenFold_Expanded{
		Expanded: &frontendv1.RosterOpenRowChildrenExpanded{}}}
}

// untabbed is the tab of a header whose lead takes no tab (leadTakesTab).
func untabbed() *frontendv1.RosterOpenRowTab {
	return &frontendv1.RosterOpenRowTab{Tab: &frontendv1.RosterOpenRowTab_Untabbed{Untabbed: &frontendv1.RosterOpenRowTabUntabbed{}}}
}

// withSpaceKind sets OUT's kind arm from the space NODE leads: a repository's
// carrying its key and MEASURE, its divergence, a subsection's and the
// one-shots' the lead's id as their key and HIDDEN as their count (hiddenOf).
// Every kind a node is drawn as a header for (openTree) but the merge
// queue's, whose header is its queue's (queueSpace.header), is an arm; any
// other is a resolver defect, and panics.
func withSpaceKind(out *frontendv1.RosterOpenRowSpace, node openNode, measure repodivergence.Measure, hidden uint32) *frontendv1.RosterOpenRowSpace {
	space, lead := node.space, node.ws.ID
	switch space.kind {
	case wsm.SpaceRepository:
		out.Kind = &frontendv1.RosterOpenRowSpace_Repository{Repository: &frontendv1.RosterOpenRowSpaceRepository{
			Key: repoKey(space.repo), Divergence: repoDivergence(measure)}}
	case wsm.SpaceSubsection:
		out.Kind = &frontendv1.RosterOpenRowSpace_Subsection{Subsection: &frontendv1.RosterOpenRowSpaceSubsection{
			Key:   &frontendv1.RosterSubsectionKey{SubsectionId: string(lead)},
			Count: &frontendv1.RosterOpenRowSpaceSubsectionCount{Hidden: hidden}}}
	case wsm.SpaceOneShots:
		out.Kind = &frontendv1.RosterOpenRowSpace_OneShots{OneShots: &frontendv1.RosterOpenRowSpaceOneShots{
			Key:   &frontendv1.RosterSubsectionKey{SubsectionId: string(lead)},
			Count: &frontendv1.RosterOpenRowSpaceOneShotsCount{Hidden: hidden}}}
	default:
		panic(fmt.Sprintf("sidebar: a header drawn for a space of kind %q", space.kind))
	}
	return out
}

// repoDivergence projects a repository's measure onto its section's label
// hover: no measure yet is pending. Every Measure is one of the three arms.
func repoDivergence(measure repodivergence.Measure) *frontendv1.RosterRepoDivergence {
	out := &frontendv1.RosterRepoDivergence{}
	switch m := measure.(type) {
	case nil:
		out.State = &frontendv1.RosterRepoDivergence_Pending{Pending: &frontendv1.RosterRepoDivergencePending{}}
	case repodivergence.Counted:
		out.State = &frontendv1.RosterRepoDivergence_Counted{Counted: &frontendv1.RosterRepoDivergenceCounted{
			Branch: m.Branch, Upstream: m.Upstream, Ahead: uint32(m.Ahead), Behind: uint32(m.Behind)}}
	case repodivergence.NoUpstream:
		out.State = &frontendv1.RosterRepoDivergence_NoUpstream{NoUpstream: &frontendv1.RosterRepoDivergenceNoUpstream{Branch: m.Branch}}
	case repodivergence.Failed:
		out.State = &frontendv1.RosterRepoDivergence_Failed{Failed: &frontendv1.RosterRepoDivergenceFailed{Reason: m.Reason}}
	default:
		panic(fmt.Sprintf("sidebar: repository divergence measure %T has no arm", measure))
	}
	return out
}

// assertRepositoryInvariant records a workspace whose `Repo` names no
// registered repository. IT IS UNREACHABLE, and the assertion is what says so
// out loud rather than letting the roster quietly draw one workspace fewer.
//
// A workspace whose repository is unregistered is an INVARIANT VIOLATION and
// must be impossible (owner ruling, 2026-09-13). Three layers hold it and the
// roster is none of them: `workspaces.repo_id` is `NOT NULL REFERENCES
// repositories(id)` and every state-store handle carries
// `_pragma=foreign_keys(1)`, so SQLite refuses the row; `RegisterWorkspace`
// mints the repository row through `ensureRepo` FIRST, in the workspace
// insert's own transaction; and `Create` refuses a repository the registry does
// not hold before anything is built. The state store's open reports a row that
// was already there when it boots.
//
// So reaching here is a defect in one of those, not a state to render, and it
// is recorded the way this resolver records every other assertion it cannot
// serve (see assertArm): loudly, once, naming the remedy.
func (r *resolver) assertRepositoryInvariant(byRepo map[ids.RepoID][]wsm.Workspace, operation, leftOutOf string, log dlog.Logger) {
	for repo, orphans := range byRepo {
		log.Error(operation,
			"workspaces name a repository the registry does not carry and were left out of {left_out_of}",
			dlog.Context{
				"left_out_of":         leftOutOf,
				"repo_id":             string(repo),
				"workspaces":          len(orphans),
				"invariant_violation": "workspace.Repo names no registered repository",
				"remediation":         "re-register the workspace's directory, which mints its repository row, or forget the workspace",
			})
	}
}

// repoGroupHeader is the header a repository's group draws in the Recently
// Merged section: the repository's name.
func repoGroupHeader(repo wsm.Repository) *frontendv1.RosterMergedRepoGroupHeader {
	return &frontendv1.RosterMergedRepoGroupHeader{Label: &frontendv1.RosterLabel{Text: repo.Name}}
}

// backlogSection resolves the backlog: the open workspaces the user hid
// (SetWorkspaceBacklogged), which have NO TAB. Its rows are all top-level,
// since a move into the backlog clears the workspace's parent (wsm's
// backlogRow, owner ruling 2026-12-01), so no row nests. They are grouped as
// the Open section's are (A1, A2, A17; backlogSpaces), and the flat
// `backlog_rows` is that grouping's walk; within each group they go in HIDE
// ORDER, the latest hide first (sortBackloggedNewestFirst, owner request
// 2026-10-13). Its count is the rows it draws.
func (r *resolver) backlogSection(backlogged []wsm.Workspace, rc rowContext, log dlog.Logger) *frontendv1.RosterBacklogSection {
	log = log.With(dlog.Context{"section": "backlog"})
	spaces, walk, orphans := backlogSpaces(r.state.reg, sortBackloggedNewestFirst(backlogged))
	r.assertRepositoryInvariant(orphans, "daemon.sidebar.backlog", "the Backlog", log)
	rows := make(map[ids.WorkspaceID]*frontendv1.RosterBacklogRow, len(walk))
	flat := &frontendv1.RosterBacklogRows{}
	for _, ws := range walk {
		row := &frontendv1.RosterBacklogRow{Row: r.row(ws, rc, log)}
		rows[ws.ID] = row
		flat.Rows = append(flat.Rows, row)
	}
	if r.state.follow.shown == wsm.ShowsBacklog {
		numberBacklog(flat.Rows)
	}
	section := &frontendv1.RosterBacklogSection{
		Header:      sectionHeader(BacklogSectionLabel, len(flat.GetRows())),
		BacklogRows: flat,
		Spaces:      spaces.message(rows),
	}
	setBacklogFold(section, r.state.reg.View.BacklogFolded)
	setBacklogHeight(section, r.state.reg.View.BacklogHeight)
	return section
}

// backlogGrouping is the Backlog's grouping before its rows are built: one
// group per repository holding a backlogged workspace.
type backlogGrouping []backlogRepository

// backlogRepository is one repository's backlogged workspaces: its loose
// ones, then each of its subsections'.
type backlogRepository struct {
	repo        wsm.Repository
	loose       []wsm.Workspace
	subsections []backlogSubsection
}

// backlogSubsection is one subsection's backlogged workspaces.
type backlogSubsection struct {
	sub     wsm.Subsection
	members []wsm.Workspace
}

// backlogSpaces groups BACKLOGGED, already in hide order, by REG's
// repositories and subsections through the arrangement the Open section is
// drawn from (arrange): repositories in their stored order; in each, its
// loose workspaces first (in no subsection), then its subsections in their
// order with the one-shots space last, each group in hide order and each
// subsection holding none left out. A REPOSITORY ALWAYS DRAWS ITS LOOSE ROWS
// BEFORE ITS SUBSECTIONS, here as in the Open section (wsm.Walk). Every
// subsection a workspace names is one REG carries (assertArrangement fails
// hard otherwise), and a deleted subsection's workspaces were filed under
// their repository, so they are loose. It answers the grouping, its walk
// (every grouped workspace in drawn order), and the workspaces whose
// repository REG does not hold, by repository, which no group draws.
func backlogSpaces(reg Registry, backlogged []wsm.Workspace) (backlogGrouping, []wsm.Workspace, map[ids.RepoID][]wsm.Workspace) {
	hidden := make(map[ids.WorkspaceID]int, len(backlogged))
	for i, ws := range backlogged {
		hidden[ws.ID] = i
	}
	byHide := func(in []wsm.Workspace) []wsm.Workspace {
		out := slices.Clone(in)
		slices.SortStableFunc(out, func(a, b wsm.Workspace) int { return hidden[a.ID] - hidden[b.ID] })
		return out
	}
	arranged, orphans := arrange(reg, backlogged)
	var out backlogGrouping
	var walk []wsm.Workspace
	for _, placed := range arranged {
		group := backlogRepository{repo: placed.repo}
		var oneShots *backlogSubsection
		for _, b := range placed.buckets {
			switch {
			case len(b.workspaces) == 0:
			case b.subsection == nil:
				group.loose = byHide(append(group.loose, b.workspaces...))
			case b.subsection.OneShots:
				oneShots = &backlogSubsection{sub: *b.subsection, members: byHide(b.workspaces)}
			default:
				group.subsections = append(group.subsections, backlogSubsection{sub: *b.subsection, members: byHide(b.workspaces)})
			}
		}
		if oneShots != nil {
			group.subsections = append(group.subsections, *oneShots)
		}
		if len(group.loose) == 0 && len(group.subsections) == 0 {
			continue
		}
		walk = append(walk, group.loose...)
		for _, held := range group.subsections {
			walk = append(walk, held.members...)
		}
		out = append(out, group)
	}
	return out, walk, orphans
}

// message states the grouping (frontend.v1.RosterBacklogSpaces), each
// workspace drawn as its row in ROWS, the very row the flat list carries.
func (g backlogGrouping) message(rows map[ids.WorkspaceID]*frontendv1.RosterBacklogRow) *frontendv1.RosterBacklogSpaces {
	rowsOf := func(workspaces []wsm.Workspace) []*frontendv1.RosterBacklogRow {
		out := make([]*frontendv1.RosterBacklogRow, 0, len(workspaces))
		for _, ws := range workspaces {
			out = append(out, rows[ws.ID])
		}
		return out
	}
	out := &frontendv1.RosterBacklogSpaces{}
	for _, group := range g {
		repo := &frontendv1.RosterBacklogRepository{
			Header: &frontendv1.RosterBacklogRepositoryHeader{
				Key:  repoKey(group.repo),
				Name: &frontendv1.RosterBacklogRepositoryName{Text: group.repo.Name},
			},
			Rows: rowsOf(group.loose),
		}
		for _, held := range group.subsections {
			header := &frontendv1.RosterBacklogSubsectionHeader{
				Name:  &frontendv1.RosterBacklogSubsectionName{Text: held.sub.Name},
				Count: &frontendv1.RosterBacklogSubsectionCount{Members: uint32(len(held.members))},
			}
			if held.sub.OneShots {
				header.Kind = &frontendv1.RosterBacklogSubsectionHeader_OneShots{OneShots: &frontendv1.RosterBacklogSubsectionKindOneShots{}}
			} else {
				header.Kind = &frontendv1.RosterBacklogSubsectionHeader_Subsection{Subsection: &frontendv1.RosterBacklogSubsectionKindSubsection{}}
			}
			repo.Subsections = append(repo.Subsections, &frontendv1.RosterBacklogSubsection{Header: header, Rows: rowsOf(held.members)})
		}
		out.Repositories = append(out.Repositories, repo)
	}
	return out
}

// closedRows resolves the closed list: the closed workspaces that never
// merged, in roster order, which CLOSED is already in (registryIndex). No sidebar section draws it; the editor offers them
// again and routes their records by it.
func (r *resolver) closedRows(closed []wsm.Workspace, rc rowContext, log dlog.Logger) *frontendv1.RosterFinishedRows {
	built := r.stats.rowsBuilt
	rows := make([]*frontendv1.RosterRow, 0, len(closed))
	for _, ws := range closed {
		rows = append(rows, r.row(ws, rc, log))
	}
	// A CLOSED LIST OF THE SAME WORKSPACES, NONE OF WHOSE ROWS WAS BUILT
	// AGAIN, IS THE LAST PUSH'S OWN: every kept row is the one the last full
	// render drew, which that push carries or equals. It is answered as that
	// push's message, which the push compares by pointer rather than walking
	// every closed row (resolvePush).
	if r.last != nil && r.stats.rowsBuilt == built && sameWorkspaces(r.last.GetFinished().GetRows(), closed) {
		return r.last.Finished
	}
	out := &frontendv1.RosterFinishedRows{Rows: make([]*frontendv1.RosterFinishedRow, 0, len(rows))}
	for _, row := range rows {
		out.Rows = append(out.Rows, &frontendv1.RosterFinishedRow{Row: row})
	}
	return out
}

// sameWorkspaces reports whether ROWS are CLOSED's rows, in order.
func sameWorkspaces(rows []*frontendv1.RosterFinishedRow, closed []wsm.Workspace) bool {
	if len(rows) != len(closed) {
		return false
	}
	for i, row := range rows {
		if row.GetRow().GetWorkspace().GetWorkspace().GetId() != string(closed[i].ID) {
			return false
		}
	}
	return true
}

// setBacklogFold states the backlog's fold. The fold is the daemon's so
// every page draws the same one (UpdateSidebarView); it folds sidebar rows
// only, never a tab.
func setBacklogFold(section *frontendv1.RosterBacklogSection, folded bool) {
	if folded {
		section.Fold = &frontendv1.RosterBacklogSection_Collapsed{Collapsed: &frontendv1.RosterBacklogSectionCollapsed{}}
		return
	}
	section.Fold = &frontendv1.RosterBacklogSection_Expanded{Expanded: &frontendv1.RosterBacklogSectionExpanded{}}
}

// openSection resolves the open-workspaces section: its heading and its fold.
// The groupings it boxes stay on the roster, each carrying its own count
// (openCount). The fold is the daemon's so every page draws the same one
// (UpdateSidebarView); it folds sidebar rows only, never a tab.
func (r *resolver) openSection() *frontendv1.RosterOpenSection {
	section := &frontendv1.RosterOpenSection{Label: &frontendv1.RosterLabel{Text: OpenSectionLabel}}
	if r.state.reg.View.OpenFolded {
		section.Fold = &frontendv1.RosterOpenSection_Collapsed{Collapsed: &frontendv1.RosterOpenSectionCollapsed{}}
	} else {
		section.Fold = &frontendv1.RosterOpenSection_Expanded{Expanded: &frontendv1.RosterOpenSectionExpanded{}}
	}
	return section
}

// setMergedFold states the recently-merged band's fold. The fold is the
// daemon's so every page draws the same one (UpdateSidebarView).
func setMergedFold(section *frontendv1.RosterMergedSection, folded bool) {
	if folded {
		section.Fold = &frontendv1.RosterMergedSection_Collapsed{Collapsed: &frontendv1.RosterMergedSectionCollapsed{}}
		return
	}
	section.Fold = &frontendv1.RosterMergedSection_Expanded{Expanded: &frontendv1.RosterMergedSectionExpanded{}}
}

// setMergedHeight states the Recently Merged section's height. The height is
// the daemon's so every page draws the same one (UpdateSidebarView).
func setMergedHeight(section *frontendv1.RosterMergedSection, height wsm.SectionHeight) {
	if lines, sized := height.Lines(); sized {
		section.Height = &frontendv1.RosterMergedSection_Sized{Sized: &frontendv1.RosterMergedSectionSized{Lines: lines}}
		return
	}
	section.Height = &frontendv1.RosterMergedSection_Fitted{Fitted: &frontendv1.RosterMergedSectionFitted{}}
}

// setBacklogHeight states the backlog's height. The height is the
// daemon's so every page draws the same one (UpdateSidebarView).
func setBacklogHeight(section *frontendv1.RosterBacklogSection, height wsm.SectionHeight) {
	if lines, sized := height.Lines(); sized {
		section.Height = &frontendv1.RosterBacklogSection_Sized{Sized: &frontendv1.RosterBacklogSectionSized{Lines: lines}}
		return
	}
	section.Height = &frontendv1.RosterBacklogSection_Fitted{Fitted: &frontendv1.RosterBacklogSectionFitted{}}
}

// sectionHeader composes a header outside the Open section (the Backlog's):
// its label and the count a FOLDED section draws beside it, which its caller
// reads off the very rows the section carries, so it can never disagree with
// them, and no client counts rows for itself.
func sectionHeader(label string, count int) *frontendv1.RosterSectionHeader {
	return &frontendv1.RosterSectionHeader{
		Label: &frontendv1.RosterLabel{Text: label},
		Count: &frontendv1.RosterSectionCount{Workspaces: uint32(count)},
	}
}

// foldCoverOf states an open row's standing under the folds: uncovered when
// no fold covers it (FOLDED false), else surfaced when it is drawn anyway
// (DRAWN, its visibility) and backlogged when it is not. It is THE ONE spelling of
// the arm, so the sidebar never re-derives coverage from the folds it draws.
// DRAWN_IF_COVERED states whether a fold covering the row would draw it
// anyway (drawnIfCovered), whichever arm it stands in now.
func foldCoverOf(folded, drawn, drawnIfCovered bool) *frontendv1.RosterOpenRowFoldCover {
	cover := foldCoverArm(folded, drawn)
	cover.DrawnIfCovered = drawnIfCovered
	return cover
}

// foldCoverArm is foldCoverOf's arm alone.
func foldCoverArm(folded, drawn bool) *frontendv1.RosterOpenRowFoldCover {
	switch {
	case !folded:
		return &frontendv1.RosterOpenRowFoldCover{Cover: &frontendv1.RosterOpenRowFoldCover_Uncovered{Uncovered: &frontendv1.RosterOpenRowFoldCoverUncovered{}}}
	case drawn:
		return &frontendv1.RosterOpenRowFoldCover{Cover: &frontendv1.RosterOpenRowFoldCover_Surfaced{Surfaced: &frontendv1.RosterOpenRowFoldCoverSurfaced{}}}
	default:
		return &frontendv1.RosterOpenRowFoldCover{Cover: &frontendv1.RosterOpenRowFoldCover_Hidden{Hidden: &frontendv1.RosterOpenRowFoldCoverHidden{}}}
	}
}
