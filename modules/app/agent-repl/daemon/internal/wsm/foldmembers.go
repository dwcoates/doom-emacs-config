package wsm

// FoldMembers says which workspaces a fold that hides tabs folds: a
// repository's section (RepositoryMembers) or one subsection of it
// (SubsectionMembers). It is THE ONE MEMBERSHIP every reader of such a fold
// asks, so the sessions a collapse stands down, the refusal of a collapse
// that holds the current workspace, and the roster's word on whether a
// collapse may be asked can never disagree about which workspaces a section
// holds.
type FoldMembers func(Workspace) bool

// RepositoryMembers are the workspaces REPO's section draws, in one of its
// subsections or in none, given where SECTION (SectionRepos over every
// workspace) files each one. A FAMILY IS FILED BY ITS ROOT: a child of another
// repository than its parent's sits in its parent's section, so a collapse of
// that section folds the child's tab and stands its session down, exactly as
// the tab bar (resolve/sidebar's Tabs) draws it. A workspace SECTION does not
// file is in no section.
func RepositoryMembers(section map[WorkspaceID]RepoID, repo RepoID) FoldMembers {
	return func(ws Workspace) bool {
		filed, ok := section[ws.ID]
		return ok && filed == repo
	}
}

// SubsectionMembers are the workspaces sitting in SUB.
func SubsectionMembers(sub SubsectionID) FoldMembers {
	return func(ws Workspace) bool { return ws.Subsection != nil && *ws.Subsection == sub }
}

// DescendantMembers are the workspaces below ROOT in the family tree ALL
// records by parent, ROOT itself not among them: the workspaces a fold of
// ROOT's children folds. A parent chain that cycles ends the walk.
func DescendantMembers(all []Workspace, root WorkspaceID) FoldMembers {
	below := map[WorkspaceID]bool{}
	for grew := true; grew; {
		grew = false
		for _, ws := range all {
			if below[ws.ID] || ws.Parent == nil {
				continue
			}
			if *ws.Parent == root || below[*ws.Parent] {
				below[ws.ID] = true
				grew = true
			}
		}
	}
	delete(below, root)
	return func(ws Workspace) bool { return below[ws.ID] }
}

// StandsDown reports whether collapsing the section stands WS's session
// down: WS is a member and still open.
func (m FoldMembers) StandsDown(ws Workspace) bool {
	return m(ws) && !ws.Finished
}

// HoldsCurrent reports whether WS is the current workspace and collapsing
// the section would stand it down, which is the collapse the daemon refuses.
// A nil WS (no workspace is current) is held by no section.
func (m FoldMembers) HoldsCurrent(ws *Workspace) bool {
	return ws != nil && m.StandsDown(*ws)
}

// FoldSpare is why a fold that hides a workspace leaves its session running.
type FoldSpare string

// The spares a workspace's own record answers. A turn in flight or live
// detached work is not among them: that is the stand-down gate's live
// answer (drain's gate), which holds a stand-down back until the session
// falls free.
const (
	// FoldSpareOneShot is a one-shot: its work runs unattended, so a fold
	// never stops it.
	FoldSpareOneShot FoldSpare = "one_shot"
	// FoldSpareMergePending is a workspace with a merge queue entry standing,
	// waiting or running, its deploy hooks included.
	FoldSpareMergePending FoldSpare = "merge_pending"
)

// FoldSpare answers why a fold leaves WS's session running, false when
// nothing in WS's record spares it (owner ruling, 2026-10-25: a fold hides a
// busy workspace and never changes its status).
//
// ONLY A FOLD SPARES. A workspace the user hid, or one closed, is withheld by
// that act rather than by a fold, so it is spared nothing here and its cache
// lapse stands it down as before.
func (ws Workspace) FoldSpare() (FoldSpare, bool) {
	switch {
	case ws.Finished || ws.Backlogged:
		return "", false
	case ws.OneShot:
		return FoldSpareOneShot, true
	case ws.MergePending:
		return FoldSpareMergePending, true
	default:
		return "", false
	}
}

// SpaceFold is what the fold of one space covers: the workspaces it folds,
// and the stamp the user's own open of it leaves (OpenedFold), which the
// deploy's fold sweep reads to spare it.
type SpaceFold struct {
	Members FoldMembers
	Opened  OpenedFold
}

// SpaceFoldOf answers the fold of the space LEAD leads, given every workspace
// ALL: THE ONE READING of a space's fold by the kind of space LEAD leads, for
// the fold verb and the fold sweep alike. A repository's folds the
// repository's workspaces (RepositoryMembers), a subsection's and the
// one-shots' their members (SubsectionMembers), and any other workspace's
// (the merge queue's lead, a parent) its descendants (DescendantMembers). The
// lead itself is never its own space's member: its row is the space's
// header, which its own fold never covers.
func SpaceFoldOf(lead Workspace, all []Workspace) SpaceFold {
	var members FoldMembers
	var opened OpenedFold
	switch lead.Leads {
	case SpaceRepository:
		members = RepositoryMembers(SectionRepos(all), lead.Repo)
		opened = OpenedFold{Kind: AttentionOpenedRepository, Target: string(lead.Repo)}
	case SpaceSubsection, SpaceOneShots:
		members = SubsectionMembers(SubsectionID(lead.ID))
		opened = OpenedFold{Kind: AttentionOpenedSubsection, Target: string(lead.ID)}
	default:
		members = DescendantMembers(all, lead.ID)
		opened = OpenedFold{Kind: AttentionOpenedChildren, Target: string(lead.ID)}
	}
	return SpaceFold{Members: func(ws Workspace) bool { return ws.ID != lead.ID && members(ws) }, Opened: opened}
}
