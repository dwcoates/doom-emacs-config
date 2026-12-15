package sidebar

import (
	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/wsm"
	"agentrepl/logging/logsite"
)

// THE SHOWN SECTION FOLLOWS THE SELECTION. The sidebar shows one of Open,
// Recently Merged and Backlog (shownsection.go), and the selected workspace
// must be drawn as selected, so the section it is drawn in is the one shown.
//
// THE RESOLVER DERIVES IT, never a call site: shownFollow.settle runs after
// every mutation (applyBatch), whatever made it, and moves the shown section
// when one of three things happened since the last settle.
//
//   - A NEW SELECTION: the selected workspace is not the one last followed
//     (a click, a number or cycle key, `agent-repld workspace select`, an
//     Emacs switch, another daemon's selection in the registry). Shown becomes
//     the section the new selection is drawn in.
//   - A STANDING CHANGE of the followed selection: it was backlogged, landed,
//     or reopened, so the section it is drawn in changed. Shown becomes that
//     section.
//   - A HAND PICK: the heading's menu picked a section (pick). Shown becomes
//     the pick, and stays there until the next selection or standing change,
//     so a user may browse another section while a workspace is selected.
//
// A re-selection of the followed workspace is none of the three, so it never
// undoes a hand pick.

// shownFollow is the shown section and what it last followed.
type shownFollow struct {
	// shown is the section the roster draws.
	shown wsm.ShownSection
	// pickSeen and picked are the registry's persisted pick as last seen, so
	// a registry that carries another pick (a writer other than the heading's
	// menu) is read as a hand pick too.
	pickSeen bool
	picked   wsm.ShownSection
	// followed is the selection and the section it was drawn in at the last
	// settle, nil before any selection settled.
	followed *followedSelection
}

// followedSelection is a selection and the section it was drawn in.
type followedSelection struct {
	ws      ids.WorkspaceID
	section wsm.ShownSection
}

// sectionOfList is the section a workspace of LIST is drawn in, and false for
// a list no section draws (a thread, a closed or retired workspace).
func sectionOfList(l list) (wsm.ShownSection, bool) {
	switch l {
	case listOpen:
		return wsm.ShowsOpen, true
	case listBacklog:
		return wsm.ShowsBacklog, true
	case listMerged:
		return wsm.ShowsRecentlyMerged, true
	case listClosed, listThreads, listNone:
	}
	return 0, false
}

// pick records a hand pick of SECTION, whatever the persisted pick was.
func (f *shownFollow) pick(section wsm.ShownSection) {
	f.shown = section
	f.picked, f.pickSeen = section, true
}

// settle moves the shown section by what changed since the last settle (the
// rules above). REG is the registry the roster holds, SELECTED the selection
// and SELECTED_REC its record, nil when the registry carries none. It answers
// whether the shown section moved.
func (f *shownFollow) settle(reg Registry, selected *ids.WorkspaceID, selectedRec *wsm.Workspace) bool {
	before := f.shown
	if !f.pickSeen || f.picked != reg.View.Shown {
		f.pick(reg.View.Shown)
	}
	if selected == nil || selectedRec == nil {
		return f.shown != before
	}
	section, drawn := sectionOfList(listOf(*selectedRec))
	if !drawn {
		return f.shown != before
	}
	if f.followed == nil || f.followed.ws != *selected || f.followed.section != section {
		f.shown = section
	}
	f.followed = &followedSelection{ws: *selected, section: section}
	return f.shown != before
}

// settleShown settles the shown section against the selection the roster
// holds now, moving every row's version when it moved (the rows' numbers
// follow the shown section). It runs under the lock.
func (r *resolver) settleShown() {
	var rec *wsm.Workspace
	if r.state.selected != nil {
		rec, _ = r.state.record(*r.state.selected)
	}
	if r.state.follow.settle(r.state.reg, r.state.selected, rec) {
		r.state.touchAll()
	}
}

// PickSection records the section the heading's menu picked as the one shown,
// until the next selection or standing change of the selected workspace.
func (r *resolver) PickSection(section wsm.ShownSection) {
	r.mutate("daemon.sidebar.pick_section", logsite.Msg("the roster took the section the heading picked"),
		dlog.Context{"section": section.String()}, r.log.Global(), func() {
			r.state.follow.pick(section)
		})
}
