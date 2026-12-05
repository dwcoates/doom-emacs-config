package sidebar

import (
	"fmt"

	frontendv1 "agentrepl/proto/frontend/v1"
	"agentrepl/protohelpers/rosterwalk"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
)

// THE NUMBER KEYS' NARROWING (docs/protobuf-design/2026-12-05-narrowed-keys.md;
// B11, B12, B21, B24, B31 of docs/PLAN-sidebar-spaces-and-leads.md). A select
// records the space the keys are narrowed to beside the selection
// (wsm.SidebarView.KeysNarrowedTo), decided by nextNarrowing; the roster
// numbers only that space's members while the narrowing applies
// (narrowTabs). Both read "inside a space" through rosterwalk.SpaceHolds over
// the one Open tree the roster drew.

// nextNarrowing is THE ONE RULE of the narrowing, a function of the selection
// (coordinator ruling, 2026-12-05): a shift-click (NARROW) narrows to
// SELECTED whatever the narrowing is; a selection inside the space NARROWED
// keeps it; any other selection narrows to SELECTED, which numbers its
// members while it is an unfolded space with members and narrows nothing
// otherwise (narrowTabs). SPACES is the Open tree the roster drew. A NARROWED
// space the tree no longer draws holds nothing, so the selection narrows to
// itself.
func nextNarrowing(spaces []*frontendv1.RosterOpenRow, narrowed *ids.WorkspaceID, selected ids.WorkspaceID, narrow bool) *ids.WorkspaceID {
	if !narrow && narrowed != nil {
		if space := rosterwalk.FindOpen(spaces, string(*narrowed)); space != nil && rosterwalk.SpaceHolds(space, string(selected)) {
			return narrowed
		}
	}
	return &selected
}

// KeysNarrowedAfter answers nextNarrowing over the Open tree the last render
// drew and the narrowing the registry holds.
func (r *resolver) KeysNarrowedAfter(selected ids.WorkspaceID, narrow bool) *ids.WorkspaceID {
	r.awaitApplied()
	r.mu.Lock()
	defer r.mu.Unlock()
	return nextNarrowing(r.state.spaces, r.state.reg.View.KeysNarrowedTo, selected, narrow)
}

// narrowTabs renumbers SPACES, the Open tree with every tab numbered in the
// whole walk, for the narrowing NARROWED while CURRENT is selected. The
// narrowing applies only while the narrowed space is drawn, unfolded, holds a
// member and holds the selection (a narrowing a build before this one left
// behind by selecting elsewhere holds no selection, and narrows nothing).
// While it applies, the space's members, at every depth, are numbered from 1
// in drawn order, every other numbered row is unnumbered, and folded rows and
// headers that take no tab keep their arm. A row with no tab arm is a
// resolver that skipped its numbering, and panics.
func narrowTabs(spaces []*frontendv1.RosterOpenRow, narrowed, current *ids.WorkspaceID, log dlog.Logger) {
	if narrowed == nil || current == nil {
		return
	}
	space := rosterwalk.FindOpen(spaces, string(*narrowed))
	if space == nil || space.GetChildrenFold().GetExpanded() == nil || len(rosterwalk.OpenFamily(space)) == 0 || !rosterwalk.SpaceHolds(space, string(*current)) {
		return
	}
	inside := map[*frontendv1.RosterOpenRow]bool{}
	for _, row := range rosterwalk.FlattenOpen(rosterwalk.OpenFamily(space)) {
		inside[row] = true
	}
	numbers := &tabNumberer{}
	for _, row := range rosterwalk.FlattenOpen(spaces) {
		switch tab := row.GetTab().GetTab().(type) {
		case *frontendv1.RosterOpenRowTab_Numbered:
			if inside[row] {
				row.Tab = numbers.tab(false)
			} else {
				row.Tab = unnumbered()
			}
		case *frontendv1.RosterOpenRowTab_Folded, *frontendv1.RosterOpenRowTab_Untabbed:
		default:
			panic(fmt.Sprintf("sidebar: open row %s carries no tab arm to narrow (%T)", row.GetRow().GetWorkspace().GetWorkspace().GetId(), tab))
		}
	}
	log.Debug("daemon.sidebar.keys_narrowed", "the number keys are narrowed to {space}: its members are numbered from 1", dlog.Context{
		"space": string(*narrowed), "numbered": numbers.next})
}

// unnumbered is the tab of a drawn row outside the space the keys are
// narrowed to.
func unnumbered() *frontendv1.RosterOpenRowTab {
	return &frontendv1.RosterOpenRowTab{Tab: &frontendv1.RosterOpenRowTab_Unnumbered{Unnumbered: &frontendv1.RosterOpenRowTabUnnumbered{}}}
}
