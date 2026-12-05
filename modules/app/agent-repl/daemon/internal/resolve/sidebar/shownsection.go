package sidebar

import (
	"fmt"

	frontendv1 "agentrepl/proto/frontend/v1"
	"agentrepl/protohelpers/rosterwalk"

	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
)

// THE ONE SECTION HEADING (docs/protobuf-design/2026-12-05-section-heading-menu.md;
// A6, A14, B25 of docs/PLAN-sidebar-spaces-and-leads.md): Open, Recently
// Merged and Backlog are mutually exclusive, the heading's menu picks the one
// shown (wsm.SidebarView.Shown), and the number keys number that section's
// rows: Open's tabs, or the backlog's rows (backlogKeyNumbers), or the merged
// rows in the section's canonical order (mergedKeyNumbers).

// MergedKeyTargets is how many merged workspaces the Recently Merged section
// names as number keys' targets: `M-1` to `M-9`.
const MergedKeyTargets = 9

// sectionMenuLabels are the menu's options in drawn order, each with its
// label. Every ShownSection is one.
var sectionMenuLabels = []struct {
	section wsm.ShownSection
	label   string
}{
	{wsm.ShowsOpen, OpenSectionLabel},
	{wsm.ShowsRecentlyMerged, MergedSectionLabel},
	{wsm.ShowsBacklog, BacklogSectionLabel},
}

// sectionMenu states the heading's menu with SHOWN checked.
func sectionMenu(shown wsm.ShownSection) *frontendv1.RosterSectionMenu {
	out := &frontendv1.RosterSectionMenu{Shown: shownSectionArm(shown)}
	for _, option := range sectionMenuLabels {
		drawn := &frontendv1.RosterSectionMenuOption{
			Label:   &frontendv1.RosterSectionMenuOptionLabel{Text: option.label},
			Section: shownSectionArm(option.section),
		}
		if option.section == shown {
			drawn.Shown = &frontendv1.RosterSectionMenuOptionShown{}
		}
		out.Options = append(out.Options, drawn)
	}
	return out
}

// shownSectionArm is SECTION on the wire. A section with no arm is a
// ShownSection value no store reads back (wsm's shownSectionOf), and panics.
func shownSectionArm(section wsm.ShownSection) *frontendv1.RosterShownSection {
	switch section {
	case wsm.ShowsOpen:
		return &frontendv1.RosterShownSection{Section: &frontendv1.RosterShownSection_Open{Open: &frontendv1.RosterShownSectionOpen{}}}
	case wsm.ShowsRecentlyMerged:
		return &frontendv1.RosterShownSection{Section: &frontendv1.RosterShownSection_RecentlyMerged{RecentlyMerged: &frontendv1.RosterShownSectionRecentlyMerged{}}}
	case wsm.ShowsBacklog:
		return &frontendv1.RosterShownSection{Section: &frontendv1.RosterShownSection_Backlog{Backlog: &frontendv1.RosterShownSectionBacklog{}}}
	}
	panic(fmt.Sprintf("sidebar: shown section %d has no arm", int(section)))
}

// unnumberOpen draws every numbered row of SPACES unnumbered: another
// section than Open is shown, so its rows take the keys and the tab bar
// keeps every tab (B24).
func unnumberOpen(spaces []*frontendv1.RosterOpenRow) {
	for _, row := range rosterwalk.FlattenOpen(spaces) {
		if row.GetTab().GetNumbered() != nil {
			row.Tab = unnumbered()
		}
	}
}

// numberBacklog numbers ROWS from 1 in the backlog's order while the Backlog
// is shown.
func numberBacklog(rows []*frontendv1.RosterBacklogRow) {
	for i, row := range rows {
		row.KeyNumber = &frontendv1.RosterBacklogRowKeyNumber{Number: uint32(i + 1)}
	}
}

// mergedKeysShown reports whether the merged rows carry their number keys:
// Recently Merged is the section shown.
func (r *resolver) mergedKeysShown() bool {
	return r.state.reg.View.Shown == wsm.ShowsRecentlyMerged
}

// mergedKeyNumbers answers each merged workspace's number key while Recently
// Merged is shown, nil otherwise: its place in the section's CANONICAL ORDER,
// newest merge first over every repository the registry carries, whatever
// order or filter a page draws it under. MERGED is the merged set. It is the
// one numbering of merged rows, for the pages and the section's targets.
func (r *resolver) mergedKeyNumbers(merged []wsm.Workspace) map[ids.WorkspaceID]*frontendv1.RosterMergedRowKeyNumber {
	if !r.mergedKeysShown() {
		return nil
	}
	out := map[ids.WorkspaceID]*frontendv1.RosterMergedRowKeyNumber{}
	number := uint32(0)
	for _, ws := range sortMergedNewestFirst(merged) {
		if _, ok := r.repositoryOf(ws); !ok {
			continue
		}
		number++
		out[ws.ID] = &frontendv1.RosterMergedRowKeyNumber{Number: number}
	}
	return out
}

// mergedKeyTargets answers the merged workspaces numbered 1 to
// MergedKeyTargets, in number order, for the editor's number keys: empty
// while another section is shown.
func (r *resolver) mergedKeyTargets(merged []wsm.Workspace) []*frontendv1.RosterMergedKeyTarget {
	numbers := r.mergedKeyNumbers(merged)
	var out []*frontendv1.RosterMergedKeyTarget
	for _, ws := range sortMergedNewestFirst(merged) {
		n, ok := numbers[ws.ID]
		if !ok || n.GetNumber() > MergedKeyTargets {
			continue
		}
		out = append(out, &frontendv1.RosterMergedKeyTarget{Number: n.GetNumber(), Workspace: ws.Ref()})
	}
	return out
}
