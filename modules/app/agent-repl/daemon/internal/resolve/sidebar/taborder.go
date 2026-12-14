package sidebar

import (
	"fmt"
	"slices"

	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
	"agentrepl/logging/logsite"
)

// THE OPEN SECTION IS THE TAB BAR. One tree, built here (openTree), is drawn
// by the sidebar's Open section (repositoryView) and walked by the editor's
// tab bar (each RosterOpenRow states its own tab), and the daemon's own tab
// reading (Tabs) walks the very same tree, so none of them can disagree.
//
// EVERY SPACE IS ITS LEAD'S NODE (docs/PLAN-sidebar-spaces-and-leads.md, B3,
// B18): the tree's roots are the repositories' leads, each drawn as its
// repository's header, and a subsection, the one-shots space and the merge
// queue's space are their leads' nodes beneath it, each drawn as its header,
// their members their children. The conditions the tree holds, each by
// construction:
//
//   - EVERY WORKSPACE IS IN ONE LIST. A workspace is OPEN (here), BACKLOGGED
//     (backlogSection) or MERGED (mergedSection), never two (listOf).
//   - IN OPEN IF AND ONLY IF IT HAS A TAB, save the leads drawn as headers
//     whose lead takes no tab (leadTakesTab). A folded space's rows keep a
//     FOLDED tab: open, but drawn by neither surface and given no number.
//   - NUMBERS MATCH POSITION. Tabs are numbered 1..N with no gap in the
//     tree's depth-first walk, numbered tabs only, so tab N is always the row
//     drawn immediately before tab N+1, in the sidebar and on the bar.
//   - A SPACE'S MEMBERS: the workspaces its lead created (its followed
//     children) first, then the others in its repository's walk (wsm.Walk):
//     its rows in no subsection, then its subsections' headers, then the
//     one-shots space, and the merge queue's space last.
//   - A WORKSPACE WHOSE PARENT IS NOT OPEN TAKES ITS PARENT'S PLACE. The rules
//     against hiding or closing a parent with open children keep this from
//     arising; a family that predates them is still drawn, its open members
//     where the closed or backlogged ancestor stood.

// openNode is one open workspace of the Open section and its open family:
// its children of its own repository, then one block per other repository
// (blocks.go). A node whose workspace leads a space is drawn as that space's
// header (space).
type openNode struct {
	ws       wsm.Workspace
	space    *openSpace
	children []openNode
	blocks   []repoGroup[openNode]
}

// oneShotsMembersOf answers every workspace SPACES draws inside a one-shots
// space: its members and every workspace nested under one, never the space's
// lead, whose node is the header.
func oneShotsMembersOf(spaces []openNode) map[ids.WorkspaceID]bool {
	out := map[ids.WorkspaceID]bool{}
	var walk func(nodes []openNode, inside bool)
	walk = func(nodes []openNode, inside bool) {
		for _, node := range nodes {
			if inside {
				out[node.ws.ID] = true
			}
			in := inside || (node.space != nil && node.space.kind == wsm.SpaceOneShots)
			walk(node.children, in)
			for _, block := range node.blocks {
				walk(block.members, in)
			}
		}
	}
	walk(spaces, false)
	return out
}

// openSpace is the space a node's workspace leads, drawn as its header: the
// kind, its name, and the repository it is a space of.
type openSpace struct {
	kind wsm.SpaceKind
	name string
	repo wsm.Repository
}

// alwaysDrawn reports whether the header is drawn whatever folds the rows
// above it: a subsection's header, the one-shots' and the merge queue's,
// since a header is how its own rows are unfolded again. Its rows answer to
// its own fold and the folds beneath it, never to the folds above it
// (frontend.v1.RosterOpenRowFoldCover). A repository's header is a root, so
// nothing is above it.
func (s *openSpace) alwaysDrawn() bool {
	return s != nil && s.kind != wsm.SpaceRepository
}

// leadTakesTab is THE ONE ANSWER to whether a space's lead takes a tab: a
// number in the sidebar, a tab on the Emacs tab bar and the visibility that
// goes with one. A lead drawn as its space's header takes none, so its header
// draws no number (frontend.v1.RosterOpenRowTabUntabbed), the tab bar never
// draws it, and it is visible only while it is the selection: the approved
// sidebar draws a header without a number. An ordinary workspace always
// takes a tab.
func leadTakesTab(node openNode) bool {
	return node.space == nil
}

// listedOpen reports whether WS is drawn in the Open section (listOf).
func listedOpen(ws wsm.Workspace) bool {
	return listOf(ws) == listOpen
}

// leadAlwaysListed is THE ONE ANSWER to how the roster takes a repository's
// lead that is backlogged or closed: a repository's header is its lead's
// row, and a repository's space never ends, so its lead is drawn as its
// header in the Open section, and in no other list, whatever its own
// backlogged or closed state. Every other lead is listed as any workspace is:
// a subsection's space ends by closing its lead (wsm's closeLead). The
// merge queue's lead is taken the same way: its space is inherent to its
// repository (B20), drawn whenever a merge stands on the queue, whatever the
// lead's own standing.
func leadAlwaysListed(ws wsm.Workspace) bool {
	return ws.Leads == wsm.SpaceRepository || ws.Leads == wsm.SpaceMergeQueue
}

// openTree builds the Open section from REG: one tree per repository, rooted
// at its lead, every open workspace filed by the arrangement and nested by
// family, and the workspaces REG's open ones descend from that are not open
// themselves, which are TRANSPARENT (their open descendants take their
// place). Open workspaces of a repository REG does not carry are answered as
// orphans. A repository without its lead, or a subsection whose lead REG does
// not carry, is a broken store, recorded on LOG and failing hard
// (failSpaceTree).
func (r *resolver) openTree(reg Registry, queue queueMembership, log dlog.Logger) ([]openNode, map[ids.RepoID][]wsm.Workspace) {
	return openTree(reg, queue, log, failSpaceTree(log, "daemon.sidebar.open_tree"))
}

// failSpaceTree records a broken space tree on LOG under OP, once, at ERROR,
// and panics with its message: THE ONE FAILURE of every reader of the Open
// tree (the roster, the tab bar's Tabs). The store holds every repository's
// lead and every subsection's (wsm's spaces.go) and reads them in one
// snapshot (wsm.ReadArrangement), so reaching here is a defect in one of
// those, never a tree to draw around.
func failSpaceTree(log dlog.Logger, op string) func(logsite.Message, dlog.Context) {
	return func(message logsite.Message, ctx dlog.Context) {
		ctx["invariant_violation"] = "every repository's walk holds its lead, and every subsection's lead"
		ctx["remediation"] = "compose the registry from one wsm.ReadArrangement, with its space leads (wsm.Arrangement.RosterWorkspaces)"
		log.Log(dlog.LevelError, op, message, ctx)
		panic(fmt.Sprintf("sidebar: %s: %v", message.Template(), ctx))
	}
}

// openTree is the resolver's openTree for any reader holding a registry
// (Tabs), FAIL recording and refusing a broken store.
func openTree(reg Registry, queue queueMembership, log dlog.Logger, fail func(logsite.Message, dlog.Context)) ([]openNode, map[ids.RepoID][]wsm.Workspace) {
	byID := map[ids.WorkspaceID]wsm.Workspace{}
	for _, ws := range reg.Workspaces {
		byID[ws.ID] = ws
	}
	// THE TRANSPARENT ANCESTORS: every not-open ancestor of an open workspace,
	// so a legacy child is drawn where its parent stood. Ancestors of nothing
	// open are left out, which keeps a long history of closed workspaces out of
	// every render.
	placed := map[ids.WorkspaceID]bool{}
	for _, ws := range reg.Workspaces {
		// A chat thread is in no repository section and has no tab: threads
		// are not in workspace cycling (owner ruling, 2026-10-24).
		if !listedOpen(ws) {
			continue
		}
		placed[ws.ID] = true
		for parent := ws.Parent; parent != nil; {
			ancestor, ok := byID[*parent]
			if !ok || placed[ancestor.ID] {
				break
			}
			placed[ancestor.ID] = true
			parent = ancestor.Parent
		}
	}
	var members []wsm.Workspace
	for _, ws := range reg.Workspaces {
		if placed[ws.ID] {
			// THE SELECTION IS REG.CURRENT's, whatever the row's own flag says
			// (the resolver takes a switch between registry installs), and it
			// is what a fold draws inside itself (wsm.Visibility).
			ws.Current = reg.Current != nil && *reg.Current == ws.ID
			members = append(members, ws)
		}
	}
	arranged, orphaned := arrange(reg, members)
	order := newBlockOrder(reg)
	var out []openNode
	queues := make([]*openNode, 0, len(arranged))
	for _, placedRepo := range arranged {
		space, mergeQueue := repositorySpace(placedRepo, order, log, fail)
		out, queues = append(out, space), append(queues, mergeQueue)
	}
	// A QUEUE'S MEMBERS ARE DRAWN IN ITS SPACE AND NOWHERE ELSE (A12): each is
	// taken out of wherever its family drew it, across every repository,
	// with its own family, and drawn under its queue's lead after the
	// workspaces the lead created (B26, B27), in the queue's order (A15).
	lifted := map[ids.RepoID][]openNode{}
	for i := range out {
		out[i].children = liftQueueMembers(out[i].children, queue, lifted)
		for j := range out[i].blocks {
			out[i].blocks[j].members = liftQueueMembers(out[i].blocks[j].members, queue, lifted)
		}
	}
	for i, placedRepo := range arranged {
		members := lifted[placedRepo.repo.ID]
		delete(lifted, placedRepo.repo.ID)
		mergeQueue := queues[i]
		if mergeQueue == nil {
			if len(members) > 0 {
				fail(logsite.Msg("merges stand on a repository's queue and its merge queue lead is not drawn"),
					dlog.Context{"repo_id": string(placedRepo.repo.ID), "repository": placedRepo.repo.Name, "members": len(members)})
			}
			continue
		}
		slices.SortStableFunc(members, func(a, b openNode) int { return queue.compare(a.ws.ID, b.ws.ID) })
		head := *mergeQueue
		head.children = append(head.children, members...)
		// A FOLDED REPOSITORY DRAWS NO MERGE QUEUE SPACE: the header would
		// stand alone under a repository whose rows are folded away. The
		// rows the queue holds (the lead's own workspaces, then the members
		// in the queue's order) are drawn directly in the repository, where
		// its fold covers them as it covers every other row, so a merge at
		// work stays drawn (wsm.Visibilities) with its standing.
		if out[i].ws.ChildrenFolded {
			out[i].children = append(out[i].children, head.children...)
			continue
		}
		// THE MERGE QUEUE'S SPACE IS BUILT IN (wsm.SpaceKind.BuiltIn): drawn
		// at the bottom of its repository, members or not, so an empty queue
		// still shows its header and its pause (owner ruling, 2026-12-07).
		head.space = &openSpace{kind: wsm.SpaceMergeQueue, name: MergeQueueSpaceLabel, repo: placedRepo.repo}
		out[i].children = append(out[i].children, head)
	}
	for repo, members := range lifted {
		fail(logsite.Msg("merges stand on the queue of a repository the Open tree does not draw"),
			dlog.Context{"repo_id": string(repo), "members": len(members)})
	}
	orphans := map[ids.RepoID][]wsm.Workspace{}
	for repo, workspaces := range orphaned {
		for _, ws := range workspaces {
			if listedOpen(ws) {
				orphans[repo] = append(orphans[repo], ws)
			}
		}
	}
	return out, orphans
}

// repositorySpace builds one repository's tree from its arrangement PLACED:
// its lead's node, drawn as the repository's header, holding first the
// workspaces the lead created, then the repository's walk (its rows in no
// subsection and its subsections' headers, each holding the workspaces its
// lead created and then its members), and last the merge queue's space,
// drawn members or not.
func repositorySpace(placed repoArrangement, order blockOrder, log dlog.Logger, fail func(logsite.Message, dlog.Context)) (openNode, *openNode) {
	repo := placed.repo
	// The leads are roots of the repository's runs (a space's member reads as
	// having no parent, wsm's readParentColumn), or the repository lead's own
	// children, each with the workspaces it created nested under it; they are
	// drawn where their space stands, never where they sit in a run.
	var lead, mergeQueue *openNode
	leads := map[ids.WorkspaceID]openNode{}
	take := func(nodes []openNode) []openNode {
		var rest []openNode
		for _, node := range nodes {
			switch node.ws.Leads {
			case wsm.SpaceRepository:
				if node.ws.Repo != repo.ID || lead != nil {
					fail(logsite.Msg("a repository's walk holds a second lead of a repository's space"),
						dlog.Context{"repo_id": string(repo.ID), "row_workspace": string(node.ws.ID)})
				}
				lead = &node
			case wsm.SpaceSubsection, wsm.SpaceOneShots:
				leads[node.ws.ID] = node
			case wsm.SpaceMergeQueue:
				mergeQueue = &node
			default:
				rest = append(rest, node)
			}
		}
		return rest
	}
	runs := make([][]openNode, len(placed.buckets))
	for i, b := range placed.buckets {
		tree := nest(b.workspaces, log)
		runs[i] = take(openNodes(tree, order, tree.roots))
	}
	if lead == nil {
		fail(logsite.Msg("a repository has no lead of its own space drawn in its walk"), dlog.Context{"repo_id": string(repo.ID), "repository": repo.Name})
	}
	lead.children = take(lead.children)
	space := *lead
	space.space = &openSpace{kind: wsm.SpaceRepository, name: repo.Name, repo: repo}
	var oneShots *openNode
	for i, b := range placed.buckets {
		if b.subsection == nil {
			space.children = append(space.children, runs[i]...)
			continue
		}
		head, ok := leads[ids.WorkspaceID(b.subsection.ID)]
		if !ok {
			fail(logsite.Msg("a subsection's lead is not drawn in its repository's walk"),
				dlog.Context{"repo_id": string(repo.ID), "subsection": string(b.subsection.ID), "subsection_name": b.subsection.Name})
		}
		kind := wsm.SpaceSubsection
		if b.subsection.OneShots {
			kind = wsm.SpaceOneShots
		}
		head.space = &openSpace{kind: kind, name: b.subsection.Name, repo: repo}
		head.children = append(head.children, runs[i]...)
		if kind == wsm.SpaceOneShots {
			oneShots = &head
			continue
		}
		space.children = append(space.children, head)
	}
	// THE BUILT-IN SPACES STAND AT THE BOTTOM OF THEIR REPOSITORY
	// (wsm.SpaceKind.BuiltIn; docs/PLAN-sidebar-spaces-and-leads.md section 4):
	// the one-shots space, drawn only while it holds a member (it stands only
	// then, wsm's openSubsectionLeadW), and below it the merge queue's, drawn
	// members or not by openTree once its members are lifted into it.
	if oneShots != nil {
		space.children = append(space.children, *oneShots)
	}
	return space, mergeQueue
}

// openNodes answers the open nodes of LIST and their families in TREE, each
// not-open workspace replaced in place by its own open descendants. An open
// workspace's drawn children are grouped by repository under it (group, in
// ORDER), so a descendant standing in for a not-open child joins the block
// of its own repository.
func openNodes(tree forest, order blockOrder, list []wsm.Workspace) []openNode {
	var out []openNode
	for _, ws := range list {
		children := openNodes(tree, order, tree.children[ws.ID])
		if !listedOpen(ws) {
			out = append(out, children...)
			continue
		}
		own, blocks := group(order, ws, children, func(n openNode) ids.RepoID { return n.ws.Repo })
		out = append(out, openNode{ws: ws, children: own, blocks: blocks})
	}
	return out
}

// headerFold is the fold over NODE's own row given the FOLD over the rows
// above it: none for a header drawn whatever folds it (openSpace.alwaysDrawn).
func headerFold(node openNode, fold *Fold) *Fold {
	if node.space.alwaysDrawn() {
		return nil
	}
	return fold
}

// walkOpen visits every open workspace of NODES depth-first, in drawn order,
// each before its family (its own-repository children, then its blocks'),
// with the FOLD covering it: the folds above it (headerFold), and a node
// whose children are folded folds every row below it, block rows included
// (familyFold). It is the sections' own reading: which of the covered
// workspaces are drawn anyway is the visibility (visibility.go).
func walkOpen(nodes []openNode, fold *Fold, visit func(node openNode, fold *Fold)) {
	for _, node := range nodes {
		own := headerFold(node, fold)
		visit(node, own)
		walkOpen(flatten(node.children, node.blocks), familyFold(node, own), visit)
	}
}

// familyFold names what folds NODE's family off the tab bar, given the FOLD
// over NODE's own row: a covered row covers all below it under the same fold,
// and a node whose children are folded folds its children's, named by the
// kind of space it leads.
func familyFold(node openNode, fold *Fold) *Fold {
	if fold != nil {
		return fold
	}
	if !node.ws.ChildrenFolded {
		return nil
	}
	switch kind := node.space; {
	case kind == nil || kind.kind == wsm.SpaceMergeQueue:
		return &Fold{By: FoldedByParent, Parent: node.ws.ID, ParentName: node.ws.Name}
	case kind.kind == wsm.SpaceRepository:
		return &Fold{By: FoldedByRepository, Repository: kind.repo.Name}
	default:
		return &Fold{By: FoldedBySubsection, Repository: kind.repo.Name, Subsection: kind.name}
	}
}

// FoldedBy is which collapse folds a tab off the tab bar.
type FoldedBy int

const (
	// FoldedByRepository: the tab's repository section is collapsed.
	FoldedByRepository FoldedBy = iota + 1
	// FoldedBySubsection: the named subsection the tab sits in is collapsed.
	FoldedBySubsection
	// FoldedByParent: an ancestor's children are folded (SetChildrenFolded).
	FoldedByParent
)

// String names the collapse for a record.
func (b FoldedBy) String() string {
	switch b {
	case FoldedByRepository:
		return "repository"
	case FoldedBySubsection:
		return "subsection"
	case FoldedByParent:
		return "parent"
	default:
		return fmt.Sprintf("FoldedBy(%d)", int(b))
	}
}

// Fold names the collapse that folds a tab off the tab bar, so a record of
// what the fold did can say which section, subsection or parent it was.
type Fold struct {
	By FoldedBy
	// Repository is the collapsed repository's name, or the one the
	// collapsed subsection sits in.
	Repository string
	// Subsection is the collapsed subsection's name.
	Subsection string
	// Parent is the workspace whose children are folded, and ParentName its
	// name.
	Parent     ids.WorkspaceID
	ParentName string
}

// Fields is the fold as a record's context.
func (f Fold) Fields() dlog.Context {
	fields := dlog.Context{"fold": f.By.String()}
	switch f.By {
	case FoldedByRepository:
		fields["fold_repository"] = f.Repository
	case FoldedBySubsection:
		fields["fold_repository"], fields["fold_subsection"] = f.Repository, f.Subsection
	case FoldedByParent:
		fields["fold_parent"], fields["fold_parent_name"] = string(f.Parent), f.ParentName
	default:
		panic(fmt.Sprintf("sidebar: Fold.Fields of a fold that names no collapse: %d", int(f.By)))
	}
	return fields
}

// Tab is one tab of the editor's tab bar: an open workspace, and whether a
// fold keeps it from being drawn.
type Tab struct {
	Workspace wsm.Workspace
	Withheld  wsm.Withholding
	// Fold names the collapse that withholds the tab, nil for a drawn one.
	Fold *Fold
}

// Tabs answers the editor's tab bar: every open workspace that takes a tab,
// in the Open section's walk (openTree), a folded one's withheld as
// collapsed. It is the same walk the roster numbers its open rows by, so
// hiding the current workspace lands the user on the neighbour the bar
// actually draws. A broken store is recorded on LOG and fails hard.
func Tabs(reg Registry, log dlog.Logger) []Tab {
	spaces, _ := openTree(reg, storedQueueMembership{}, log, failSpaceTree(log, "daemon.sidebar.tabs"))
	return tabsOf(spaces)
}

// tabsOf is Tabs over an Open tree already built (openTree), so the roster
// asks the tab bar's reading of the tree it is drawing rather than building
// the tree twice. A lead that takes no tab (leadTakesTab) is no tab.
func tabsOf(spaces []openNode) []Tab {
	var out []Tab
	// THE TAB'S WITHHOLDING IS wsm.Workspace.Withheld, the one statement
	// the daemon's Runs and Holds read, so the bar and the daemon cannot
	// disagree about a tab. An open row is never in the backlog, so it is
	// Drawn or WithheldCollapsed.
	walkOpen(spaces, nil, func(node openNode, fold *Fold) {
		if !leadTakesTab(node) {
			return
		}
		out = append(out, Tab{Workspace: node.ws, Withheld: node.ws.Withheld(fold != nil), Fold: fold})
	})
	return out
}

// CollapsedFolds answers which workspaces a fold keeps off the tab bar, each
// with the collapse that folds it, from TABS (Tabs): a tab drawn in spite of
// its fold (a top-priority one, wsm.Workspace.Withheld) is folded by nothing.
// It is the one reading of the tab bar's folds, for the roster's own render
// (Resolver.Standing) and for a boot's read of the stored arrangement
// (bringup.Folds) alike.
func CollapsedFolds(tabs []Tab) map[ids.WorkspaceID]Fold {
	out := map[ids.WorkspaceID]Fold{}
	for _, tab := range tabs {
		if tab.Withheld != wsm.WithheldCollapsed {
			continue
		}
		if tab.Fold == nil {
			panic(fmt.Sprintf("sidebar: the tab bar withheld workspace %s as collapsed and named no fold", tab.Workspace.ID))
		}
		out[tab.Workspace.ID] = *tab.Fold
	}
	return out
}

// tabNumberer hands out tab numbers in the Open section's walk: 1, 2, ... to
// every tab of an unfolded region, none to a folded one's.
type tabNumberer struct {
	next uint32
}

// tab answers the next open row's tab, given whether its region is folded.
func (n *tabNumberer) tab(folded bool) *frontendv1.RosterOpenRowTab {
	if folded {
		return &frontendv1.RosterOpenRowTab{Tab: &frontendv1.RosterOpenRowTab_Folded{Folded: &frontendv1.RosterOpenRowTabFolded{}}}
	}
	n.next++
	return &frontendv1.RosterOpenRowTab{Tab: &frontendv1.RosterOpenRowTab_Numbered{Numbered: &frontendv1.RosterOpenRowTabNumbered{Number: n.next}}}
}
