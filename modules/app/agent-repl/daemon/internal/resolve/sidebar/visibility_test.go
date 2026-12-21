package sidebar_test

import (
	"reflect"
	"slices"
	"sync"
	"testing"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	"agentrepl/protohelpers/rosterwalk"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/shimclient"
	"agent-repld/internal/wsm"
	"agent-repld/internal/wsm/wsmtest"
)

// visibilityName reads a row's visibility arm by name.
func visibilityName(v *frontendv1.RosterRowVisibility) string {
	switch v.GetVisibility().(type) {
	case *frontendv1.RosterRowVisibility_NotVisible:
		return "not_visible"
	case *frontendv1.RosterRowVisibility_UnselectedVisible:
		return "unselected_visible"
	case *frontendv1.RosterRowVisibility_Selected:
		return "selected"
	default:
		return "unset"
	}
}

// visibilities reads the visibility of every row the resolver last published,
// of every merged row it pages, and of every thread row, by id.
func visibilities(t *testing.T, r sidebar.Resolver) map[string]string {
	t.Helper()
	push := latestPush(t, r)
	out := map[string]string{}
	for _, row := range append(rosterwalk.AllRows(push), mergedRows(t, r)...) {
		out[row.GetWorkspace().GetWorkspace().GetId()] = visibilityName(row.GetVisibility())
	}
	for _, row := range push.GetWorkspaces().GetThreads().GetRows() {
		out[row.GetThread().GetId()] = visibilityName(row.GetVisibility())
	}
	return out
}

// foldedOne is theWS alone, in a collapsed repository section.
func foldedOne() sidebar.Registry {
	reg := registry(workspace(string(theWS), "one"))
	reg.Repositories[0].Folded = true
	return withSpaceLeads(reg)
}

// liveSession brings WS to a proven, idle session: its link connected and its
// session started.
func liveSession(r sidebar.Resolver, ws ids.WorkspaceID) {
	r.OnLink(ws, shimclient.LinkConnected)
	r.OnSessionStarted(ws, &conversationv1.SessionStarted{VendorSessionId: "vendor-" + string(ws)})
}

// liveRegistry brings every workspace REG registers to a proven, idle session
// (liveSession), so none is the not-yet-started one a fold leaves visible.
func liveRegistry(r sidebar.Resolver, reg sidebar.Registry) {
	for _, ws := range reg.Workspaces {
		liveSession(r, ws.ID)
	}
}

// working brings WS to a running turn: its session is live and a prompt's
// turn runs.
func working(r sidebarResolver, ws ids.WorkspaceID) {
	liveSession(r, ws)
	r.SetTurn(ws, &footer.TurnStarted{At: epoch, Act: footer.ActPrompt})
	r.AckTurn(ws)
}

// finished runs one turn of WS to its end, its result unread.
func turnFinished(r sidebarResolver, ws ids.WorkspaceID) {
	working(r, ws)
	r.SetTurnEnded(ws, wsm.CloseCompleted)
}

func TestAFoldedIdleWorkspaceIsNotVisible(t *testing.T) {
	// Arrange
	r := arrange(t, foldedOne().Workspaces...)
	r.SetRegistry(foldedOne())
	live(t, r)

	// Act
	got := visibilities(t, r)

	// Assert
	if got[string(theWS)] != "not_visible" {
		t.Fatalf("visibility = %s, want not_visible: a fold covers an idle, read workspace", got[string(theWS)])
	}
}

func TestAFoldedWorkingWorkspaceIsVisible(t *testing.T) {
	// Arrange
	r := arrange(t)
	r.SetRegistry(foldedOne())

	// Act
	working(r, theWS)

	// Assert
	if got := visibilities(t, r)[string(theWS)]; got != "unselected_visible" {
		t.Fatalf("visibility = %s, want unselected_visible: a working workspace is visible under a fold", got)
	}
}

func TestAFoldedUnviewedWorkspaceIsVisible(t *testing.T) {
	// Arrange
	r := arrange(t)
	r.SetRegistry(foldedOne())

	// Act
	turnFinished(r, theWS)

	// Assert
	if got := visibilities(t, r)[string(theWS)]; got != "unselected_visible" {
		t.Fatalf("visibility = %s, want unselected_visible: an unread result keeps a folded workspace visible", got)
	}
}

func TestAFoldedUnviewedWorkspaceStaysVisibleWhileItsTabOpens(t *testing.T) {
	// Arrange: kept visible only by its unread result, which an open in
	// flight draws as `inactive`.
	r := arrange(t)
	r.SetRegistry(foldedOne())
	turnFinished(r, theWS)

	// Act
	r.SetOpening(theWS, true)

	// Assert: the open is the editor acting on the visibility, and moves none.
	if got := visibilities(t, r)[string(theWS)]; got != "unselected_visible" {
		t.Fatalf("visibility = %s, want unselected_visible while the tab opens", got)
	}
	if got := statusName(onlyRow(t, r)); got != "inactive" {
		t.Fatalf("status = %q, want the opening row drawn inactive", got)
	}
}

// hopDown holds WS's host and web streams as HOST and WEB, as an editor
// opening or closing its tab does: the footer reads a hop-down (one held
// without the other) as `severed`.
func hopDown(r sidebarResolver, ws ids.WorkspaceID, host, web bool) {
	r.Resolver.(*fanned).footer.SetParticipants(ws, host, web)
}

func TestAFoldedUnviewedWorkspaceStaysVisibleWhileItsHopIsDown(t *testing.T) {
	cases := []struct {
		name      string
		host, web bool
	}{
		{name: "the host stream held without the page, as a tab opens", host: true},
		{name: "the page held without the host stream, as a tab closes", web: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: kept visible only by its unread result.
			r := arrange(t)
			r.SetRegistry(foldedOne())
			turnFinished(r, theWS)

			// Act
			hopDown(r, theWS, tc.host, tc.web)

			// Assert: the editor's own streams move no visibility.
			if got := statusName(onlyRow(t, r)); got != "severed" {
				t.Fatalf("status = %q, want the hop-down drawn severed", got)
			}
			if got := visibilities(t, r)[string(theWS)]; got != "unselected_visible" {
				t.Fatalf("visibility = %s, want unselected_visible while the hop is down", got)
			}
		})
	}
}

func TestAFoldedReadWorkspaceStaysNotVisibleWhileItsHopIsDown(t *testing.T) {
	// Arrange: an idle workspace whose result is read, under a fold.
	r := arrange(t)
	r.SetRegistry(foldedOne())
	liveRegistry(r, foldedOne())

	// Act
	hopDown(r, theWS, true, false)

	// Assert: a hop-down shows nothing the fold hides.
	if got := visibilities(t, r)[string(theWS)]; got != "not_visible" {
		t.Fatalf("visibility = %s, want not_visible while the hop is down", got)
	}
}

func TestAFoldedReadWorkspaceStaysNotVisibleWhileItsTabOpens(t *testing.T) {
	// Arrange: an idle workspace whose result is read, under a fold.
	r := arrange(t)
	r.SetRegistry(foldedOne())
	liveRegistry(r, foldedOne())

	// Act
	r.SetOpening(theWS, true)

	// Assert: the open shows nothing the fold hides.
	if got := visibilities(t, r)[string(theWS)]; got != "not_visible" {
		t.Fatalf("visibility = %s, want not_visible while the tab opens", got)
	}
}

func TestAFoldedStartingWorkspaceIsVisible(t *testing.T) {
	// Arrange
	r := arrange(t)
	r.SetRegistry(foldedOne())

	// Act: the session is dialing, which draws the grey init mark.
	r.OnLink(theWS, shimclient.LinkDialing)

	// Assert
	if got := visibilities(t, r)[string(theWS)]; got != "unselected_visible" {
		t.Fatalf("visibility = %s, want unselected_visible: a starting workspace is visible under a fold", got)
	}
}

func TestAFoldedWorkspaceWithNoSessionYetIsVisible(t *testing.T) {
	// Arrange: just created, before its session's first dial.
	r := arrange(t, foldedOne().Workspaces...)

	// Act
	r.SetRegistry(foldedOne())

	// Assert
	if got := visibilities(t, r)[string(theWS)]; got != "unselected_visible" {
		t.Fatalf("visibility = %s, want unselected_visible: a workspace not yet started is visible under a fold", got)
	}
}

func TestAFoldedWorkspaceOfTopPriorityIsVisible(t *testing.T) {
	tests := []struct {
		name     string
		priority wsm.Priority
		want     string
	}{
		{name: "P0.5", priority: wsm.PriorityP05, want: "unselected_visible"},
		{name: "P1", priority: wsm.PriorityP1, want: "unselected_visible"},
		{name: "P2", priority: wsm.PriorityP2, want: "not_visible"},
		{name: "P3", priority: wsm.PriorityP3, want: "not_visible"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			reg := foldedOne()
			reg.Workspaces[0] = prioritized(reg.Workspaces[0], tt.priority)
			r := arrange(t, reg.Workspaces...)

			// Act
			r.SetRegistry(reg)
			liveRegistry(r, reg)

			// Assert
			if got := visibilities(t, r)[string(theWS)]; got != tt.want {
				t.Fatalf("visibility = %s, want %s", got, tt.want)
			}
		})
	}
}

func TestTheParentOfAFoldedTopPriorityWorkspaceIsVisible(t *testing.T) {
	// Arrange
	parent, child := workspace("w-parent", "parent"), prioritized(workspace("w-child", "child"), wsm.PriorityP1)
	pid := ids.WorkspaceID("w-parent")
	child.Parent = &pid
	reg := registry(parent, child)
	reg.Repositories[0].Folded = true
	r := arrange(t, reg.Workspaces...)

	// Act
	r.SetRegistry(reg)

	// Assert
	got := visibilities(t, r)
	if got["w-parent"] != "unselected_visible" || got["w-child"] != "unselected_visible" {
		t.Fatalf("visibilities = %v, want the top-priority child and its parent visible", got)
	}
}

func TestAFoldedWorkspaceWhoseResultIsReadIsNotVisible(t *testing.T) {
	// Arrange
	r := arrange(t)
	r.SetRegistry(foldedOne())
	turnFinished(r, theWS)

	// Act
	r.SetInteracted(theWS, afterTurnEnd)

	// Assert
	if got := visibilities(t, r)[string(theWS)]; got != "not_visible" {
		t.Fatalf("visibility = %s, want not_visible once the result is read", got)
	}
}

func TestAVisibleRowUnderAFoldHasANumberedSurfacedTab(t *testing.T) {
	// Arrange
	r := arrange(t)
	r.SetRegistry(foldedOne())

	// Act
	working(r, theWS)

	// Assert
	row := rosterwalk.FlattenOpen(rosterwalk.MemberRows(latest(t, r).GetRepository().GetSpaces()[0]))[0]
	_, surfaced := row.GetFoldCover().GetCover().(*frontendv1.RosterOpenRowFoldCover_Surfaced)
	if _, numbered := row.GetTab().GetTab().(*frontendv1.RosterOpenRowTab_Numbered); !numbered || !surfaced {
		t.Fatalf("tab = %v fold cover = %v, want a numbered tab drawn inside the fold", row.GetTab(), row.GetFoldCover())
	}
}

func TestTheParentOfAVisibleWorkspaceUnderAFoldIsVisible(t *testing.T) {
	// Arrange: the family sits in a collapsed repository; one child works.
	reg := blockFamily()
	reg.Repositories[0].Folded = true
	r := arrange(t)
	r.SetRegistry(reg)

	// Act
	working(r, "w-a1")

	// Assert
	got := visibilities(t, r)
	if got["w-p"] != "unselected_visible" || got["w-a1"] != "unselected_visible" {
		t.Fatalf("parent %s, child %s; want both visible: the parent of a visible workspace is visible", got["w-p"], got["w-a1"])
	}
}

func TestASiblingOfAVisibleWorkspaceUnderAFoldStaysNotVisible(t *testing.T) {
	// Arrange
	reg := blockFamily()
	reg.Repositories[0].Folded = true
	r := arrange(t)
	r.SetRegistry(reg)
	liveRegistry(r, reg)

	// Act
	working(r, "w-a1")

	// Assert
	if got := visibilities(t, r)["w-g1"]; got != "not_visible" {
		t.Fatalf("sibling visibility = %s, want not_visible", got)
	}
}

func TestTheSelectionIsSelectedUnderAFold(t *testing.T) {
	// Arrange
	r := arrange(t)

	// Act
	r.SetRegistrySelected(foldedOne(), theWS, sidebar.SelectStamp{})

	// Assert
	if got := visibilities(t, r)[string(theWS)]; got != "selected" {
		t.Fatalf("visibility = %s, want selected", got)
	}
}

func TestABackloggedSelectionIsSelected(t *testing.T) {
	// Arrange
	r := arrange(t)

	// Act
	r.SetRegistrySelected(registry(backloggedWorkspace(string(theWS), "one")), theWS, sidebar.SelectStamp{})

	// Assert
	if got := visibilities(t, r)[string(theWS)]; got != "selected" {
		t.Fatalf("visibility = %s, want selected: the selection is selected whatever excludes it", got)
	}
}

func TestABackloggedWorkspaceNobodyIsOnIsNotVisible(t *testing.T) {
	// Arrange
	r := arrange(t)

	// Act
	r.SetRegistry(registry(backloggedWorkspace(string(theWS), "one")))

	// Assert
	if got := visibilities(t, r)[string(theWS)]; got != "not_visible" {
		t.Fatalf("visibility = %s, want not_visible", got)
	}
}

func TestAThreadIsSelectedOnlyWhileItIsTheSelection(t *testing.T) {
	cases := []struct {
		name     string
		selected ids.WorkspaceID
		want     string
	}{
		{name: "the selected thread", selected: "t-1", want: "selected"},
		{name: "a thread the user left", selected: "w-a", want: "not_visible"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)

			// Act
			r.SetRegistrySelected(withThreads(thread("t-1", "why", nil)), tc.selected, sidebar.SelectStamp{})

			// Assert
			if got := visibilities(t, r)["t-1"]; got != tc.want {
				t.Fatalf("thread visibility = %s, want %s", got, tc.want)
			}
		})
	}
}

// visibilitySink records every change the resolver hands its visibility sink.
type visibilitySink struct {
	mu      sync.Mutex
	changes []map[ids.WorkspaceID]wsm.Visibility
}

func (s *visibilitySink) record(changes map[ids.WorkspaceID]wsm.Visibility) {
	s.mu.Lock()
	defer s.mu.Unlock()
	s.changes = append(s.changes, changes)
}

func (s *visibilitySink) all() []map[ids.WorkspaceID]wsm.Visibility {
	s.mu.Lock()
	defer s.mu.Unlock()
	return append([]map[ids.WorkspaceID]wsm.Visibility(nil), s.changes...)
}

func TestEveryVisibilityChangeIsHandedToTheSink(t *testing.T) {
	// Arrange
	sink := &visibilitySink{}
	r, _ := newResolver(t, sidebar.WithVisibilitySink(sink.record))

	// Act: drawn first, then folded away.
	r.SetRegistry(registry(workspace(string(theWS), "one")))
	liveRegistry(r, registry(workspace(string(theWS), "one")))
	r.SetRegistry(foldedOne())
	liveRegistry(r, foldedOne())

	// Assert
	got := sink.all()
	if len(got) != 2 || got[0][theWS] != wsm.UnselectedVisible || got[1][theWS] != wsm.NotVisible {
		t.Fatalf("changes = %v, want visible then not visible", got)
	}
}

func TestAnOpenOfAFoldedUnviewedWorkspaceHandsTheSinkNoChange(t *testing.T) {
	// Arrange: kept visible only by its unread result. Each editor open raises
	// the opening marker and lowers it once the open answers; on 2026-11-23 the
	// marker's `inactive` moved the visibility both ways, so every open tore
	// the tab down and every teardown opened it again, about 800 times.
	sink := &visibilitySink{}
	resolver, surfaces := newResolver(t, sidebar.WithVisibilitySink(sink.record))
	r := sidebarResolver{Resolver: resolver, surfaces: surfaces}
	r.SetRegistry(foldedOne())
	turnFinished(r, theWS)
	before := len(sink.all())

	// Act: the open cycle the editor runs, more than once.
	for range 3 {
		r.SetOpening(theWS, true)
		r.SetOpening(theWS, false)
	}

	// Assert
	if got := sink.all()[before:]; len(got) != 0 {
		t.Fatalf("changes = %v, want none: an open acts on the visibility and moves none", got)
	}
	if got := r.Visibility(theWS); got != wsm.UnselectedVisible {
		t.Fatalf("visibility = %v, want unselected_visible after the opens", got)
	}
}

func TestATabOpenAndCloseOfAFoldedUnviewedWorkspaceHandsTheSinkNoChange(t *testing.T) {
	// Arrange: kept visible only by its unread result. An editor opening its
	// tab holds the host stream before the page connects, and closing it
	// drops the host stream before the page; on 2026-12-18 the `severed`
	// either drew hid the unread turn end, so every open tore the tab down and
	// every teardown opened it again, each a "conversation read." line.
	sink := &visibilitySink{}
	resolver, surfaces := newResolver(t, sidebar.WithVisibilitySink(sink.record))
	r := sidebarResolver{Resolver: resolver, surfaces: surfaces}
	r.SetRegistry(foldedOne())
	turnFinished(r, theWS)
	before := len(sink.all())

	// Act: the stream cycle the editor's open and close run, more than once.
	for range 3 {
		hopDown(r, theWS, false, false)
		hopDown(r, theWS, true, false)
		hopDown(r, theWS, true, true)
		hopDown(r, theWS, false, true)
	}

	// Assert
	if got := sink.all()[before:]; len(got) != 0 {
		t.Fatalf("changes = %v, want none: the editor's streams act on the visibility and move none", got)
	}
	if got := r.Visibility(theWS); got != wsm.UnselectedVisible {
		t.Fatalf("visibility = %v, want unselected_visible after the opens", got)
	}
}

func TestAnUnchangedVisibilityIsNotHandedToTheSinkAgain(t *testing.T) {
	// Arrange
	sink := &visibilitySink{}
	r, _ := newResolver(t, sidebar.WithVisibilitySink(sink.record))
	r.SetRegistry(registry(workspace(string(theWS), "one")))

	// Act
	r.SetRegistry(registry(workspace(string(theWS), "one")))

	// Assert
	if got := sink.all(); len(got) != 1 {
		t.Fatalf("changes = %v, want the one change only", got)
	}
}

func TestAVisibilityTheStoreAlreadyHoldsIsNotWrittenAgain(t *testing.T) {
	// Arrange
	sink := &visibilitySink{}
	r, _ := newResolver(t, sidebar.WithVisibilitySink(sink.record))
	ws := workspace(string(theWS), "one")
	reg := registry(ws)
	// The empty merge queue's lead is not drawn, so its derived value is
	// not_visible; every other workspace is drawn unselected.
	for i := range reg.Workspaces {
		if reg.Workspaces[i].ID != wsmtest.MergeQueueLeadID(reg.Repositories[0].ID) {
			reg.Workspaces[i].Visibility = wsm.UnselectedVisible
		}
	}

	// Act
	r.SetRegistry(reg)

	// Assert
	if got := sink.all(); len(got) != 0 {
		t.Fatalf("changes = %v, want none: the store already holds the derived value", got)
	}
}

func TestVisibilityAnswersTheLastRendersValue(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)

	// Act
	r.SetRegistrySelected(registry(workspace(string(theWS), "one"), workspace("w2", "two")), theWS, sidebar.SelectStamp{})

	// Assert
	if r.Visibility(theWS) != wsm.Selected || r.Visibility("w2") != wsm.UnselectedVisible || r.Visibility("w-gone") != wsm.NotVisible {
		t.Fatalf("visibility = %v, %v, %v; want selected, visible, and not visible for a workspace never derived",
			r.Visibility(theWS), r.Visibility("w2"), r.Visibility("w-gone"))
	}
}

func TestVisibilityBeforeAnyRenderIsTheStoredOne(t *testing.T) {
	cases := []struct {
		name string
		ws   ids.WorkspaceID
		want wsm.Visibility
	}{
		{name: "a workspace stored selected", ws: "w-selected", want: wsm.Selected},
		{name: "a workspace stored visible", ws: "w-visible", want: wsm.UnselectedVisible},
		{name: "a workspace stored not visible", ws: "w-backlogged", want: wsm.NotVisible},
		{name: "a workspace the registry does not carry", ws: "w-unknown", want: wsm.NotVisible},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: a resolver that booted or joined and has not rendered.
			r := sidebar.UnrenderedHolding(
				wsm.Workspace{ID: "w-selected", Visibility: wsm.Selected},
				wsm.Workspace{ID: "w-visible", Visibility: wsm.UnselectedVisible},
				wsm.Workspace{ID: "w-backlogged", Visibility: wsm.NotVisible},
			)

			// Act
			got := r.Visibility(tc.ws)

			// Assert
			if got != tc.want {
				t.Fatalf("Visibility(%s) = %v, want %v", tc.ws, got, tc.want)
			}
		})
	}
}

func TestStandingAnswersTheLastRendersVisibilityAndFold(t *testing.T) {
	repositoryFold := &sidebar.Fold{By: sidebar.FoldedByRepository, Repository: repo.Name}
	cases := []struct {
		name     string
		reg      func() sidebar.Registry
		ws       ids.WorkspaceID
		wantVis  wsm.Visibility
		wantFold *sidebar.Fold
	}{
		{name: "an idle workspace a fold covers names the fold", reg: foldedOne, ws: theWS, wantVis: wsm.NotVisible, wantFold: repositoryFold},
		{name: "a top-priority workspace a fold covers is visible and still names the fold", reg: func() sidebar.Registry {
			reg := foldedOne()
			reg.Workspaces[0] = prioritized(reg.Workspaces[0], wsm.PriorityP1)
			return reg
		}, ws: theWS, wantVis: wsm.UnselectedVisible, wantFold: repositoryFold},
		{name: "a workspace no fold covers names none", reg: func() sidebar.Registry { return registry(workspace(string(theWS), "one")) },
			ws: theWS, wantVis: wsm.UnselectedVisible},
		{name: "a workspace the registry does not carry names none", reg: foldedOne, ws: "w-gone", wantVis: wsm.NotVisible},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			reg := tc.reg()
			r := arrange(t, reg.Workspaces...)
			r.SetRegistry(reg)
			liveRegistry(r, reg)

			// Act
			vis, fold := r.Standing(tc.ws)

			// Assert
			if vis != tc.wantVis || !reflect.DeepEqual(fold, tc.wantFold) {
				t.Fatalf("Standing(%s) = %v under %+v, want %v under %+v", tc.ws, vis, fold, tc.wantVis, tc.wantFold)
			}
		})
	}
}

func TestStandingFollowsTheRenderThatUnfoldsTheWorkspace(t *testing.T) {
	// Arrange
	r := arrange(t, foldedOne().Workspaces...)
	r.SetRegistry(foldedOne())
	live(t, r)
	if _, fold := r.Standing(theWS); fold == nil {
		t.Fatal("Standing named no fold while the section was collapsed")
	}

	// Act
	r.SetRegistry(registry(foldedOne().Workspaces...))

	// Assert
	if vis, fold := r.Standing(theWS); vis != wsm.UnselectedVisible || fold != nil {
		t.Fatalf("Standing = %v under %+v, want visible under no fold once unfolded", vis, fold)
	}
}

func TestStandingBeforeAnyRenderFoldsByTheHeldRegistry(t *testing.T) {
	// Arrange: a resolver that booted or joined and has not rendered.
	reg := foldedOne()
	reg.Workspaces[0].Visibility = wsm.NotVisible
	r := sidebar.UnrenderedRegistry(reg)

	// Act
	vis, fold := r.Standing(theWS)

	// Assert
	want := &sidebar.Fold{By: sidebar.FoldedByRepository, Repository: repo.Name}
	if vis != wsm.NotVisible || !reflect.DeepEqual(fold, want) {
		t.Fatalf("Standing = %v under %+v, want the stored visibility under %+v", vis, fold, want)
	}
}

// visibilityRecords answers every visibility change record of WS.
func visibilityRecords(surfaces *dlog.TestSurfaces, ws ids.WorkspaceID) []dlog.Record {
	var out []dlog.Record
	for _, rec := range dlog.FilterRecords(surfaces.Records(), dlog.RecordQuery{Operation: "daemon.sidebar.visibility_changed"}) {
		if rec.Context[dlog.KeyWorkspaceID] == string(ws) {
			out = append(out, rec)
		}
	}
	return out
}

func TestAVisibilityChangeIsRecordedWithItsCauseInputsAndRevision(t *testing.T) {
	// Arrange
	r, surfaces := newResolver(t)
	r.SetRegistry(registry(workspace(string(theWS), "one")))
	liveRegistry(r, registry(workspace(string(theWS), "one")))

	// Act: folded away.
	r.SetRegistry(foldedOne())

	// Assert
	recs := visibilityRecords(surfaces, theWS)
	if len(recs) == 0 {
		t.Fatalf("no visibility change record: %v", surfaces.Records())
	}
	got := recs[len(recs)-1]
	want := dlog.Context{
		"visibility": "not_visible", "previous": "unselected_visible", "cause": "daemon.sidebar.set_registry",
		"arm": "ready", "open": true, "covered": true, "working": false, "unviewed": false, "starting": false,
		"top_priority": false, "selected": false, "published": true, "revision": latestPush(t, r).GetRevision(),
	}
	for key, value := range want {
		if got.Context[key] != value {
			t.Fatalf("context[%q] = %v, want %v (record %v)", key, got.Context[key], value, got.Context)
		}
	}
	if got.Level != dlog.LevelInfo {
		t.Fatalf("level = %q, want info", got.Level)
	}
}

func TestAFoldedWorkspaceWithNoSessionYetIsRecordedVisibleForStarting(t *testing.T) {
	// Arrange
	r, surfaces := newResolver(t)

	// Act
	r.SetRegistry(foldedOne())

	// Assert
	recs := visibilityRecords(surfaces, theWS)
	if len(recs) != 1 {
		t.Fatalf("visibility records = %v, want the one change", recs)
	}
	ctx := recs[0].Context
	if ctx["visibility"] != "unselected_visible" || ctx["starting"] != true || ctx["covered"] != true || ctx["arm"] != "none" {
		t.Fatalf("context = %v, want visible under the fold because it is starting", ctx)
	}
}

func TestAVisibilityChangeAQuietRosterHoldsBackIsRecordedUnpublished(t *testing.T) {
	// Arrange
	r, gate, _, _, surfaces := quietResolver(t)
	gate.Set(true)

	// Act
	r.SetRegistry(foldedOne())

	// Assert
	recs := visibilityRecords(surfaces, theWS)
	got := recs[len(recs)-1]
	if got.Context["visibility"] != "not_visible" || got.Context["published"] != false {
		t.Fatalf("context = %v, want the change recorded unpublished", got.Context)
	}
	if _, ok := got.Context["revision"]; ok {
		t.Fatalf("context = %v, want no revision for a roster not published", got.Context)
	}
}

func TestTheNextPublicationIsToldItsRevisionOnce(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	r.SetRegistry(registry(workspace(string(theWS), "one")))
	var told []uint64
	r.NotifyNextPublication(func(revision uint64) { told = append(told, revision) })

	// Act
	r.SetSummary(theWS, "a first summary")
	first := latestPush(t, r).GetRevision()
	r.SetSummary(theWS, "a second summary")

	// Assert
	if len(told) != 1 || told[0] != first {
		t.Fatalf("told = %v, want once, the revision %d", told, first)
	}
}

func TestACommitThatPublishesNothingTellsNoNextPublication(t *testing.T) {
	// Arrange
	r, gate, _, _, _ := quietResolver(t)
	var told []uint64
	r.NotifyNextPublication(func(revision uint64) { told = append(told, revision) })
	gate.Set(true)

	// Act
	r.SetSummary(theWS, "a summary while the lid is closed")

	// Assert
	if len(told) != 0 {
		t.Fatalf("told = %v, want nothing for a roster not published", told)
	}
}

// visibilityTelemetry records what the resolver tells its visibility
// telemetry.
type visibilityTelemetry struct {
	mu      sync.Mutex
	counts  []map[wsm.VisibilityReason]int
	changes []string
	reads   []sidebar.ResultReadBy
}

func (v *visibilityTelemetry) SetVisibilityCounts(counts map[wsm.VisibilityReason]int) {
	v.mu.Lock()
	defer v.mu.Unlock()
	v.counts = append(v.counts, counts)
}

func (v *visibilityTelemetry) CountVisibilityChange(from, to wsm.Visibility, reason wsm.VisibilityReason) {
	v.mu.Lock()
	defer v.mu.Unlock()
	v.changes = append(v.changes, from.String()+">"+to.String()+":"+reason.String())
}

func (v *visibilityTelemetry) CountResultRead(by sidebar.ResultReadBy) {
	v.mu.Lock()
	defer v.mu.Unlock()
	v.reads = append(v.reads, by)
}

func (v *visibilityTelemetry) last() map[wsm.VisibilityReason]int {
	v.mu.Lock()
	defer v.mu.Unlock()
	if len(v.counts) == 0 {
		return nil
	}
	return v.counts[len(v.counts)-1]
}

func TestTheVisibilityCountsNameEveryWorkspacesReason(t *testing.T) {
	// Arrange
	tel := &visibilityTelemetry{}
	plain, surfaces := newResolver(t, sidebar.WithVisibilityTelemetry(tel))
	r := sidebarResolver{Resolver: plain, surfaces: surfaces}
	reg := foldedOne()
	reg.Workspaces = append(reg.Workspaces, workspace("w2", "two"))
	reg.Workspaces[1].Repo = reg.Workspaces[0].Repo

	// Act: the folded workspace works, the other is idle under the same fold.
	r.SetRegistry(reg)
	liveRegistry(r, reg)
	working(r, theWS)

	// Assert
	got := tel.last()
	if got[wsm.ReasonCoveredWorking] != 1 || got[wsm.ReasonCovered] != 1 || len(got) != len(wsm.VisibilityReasonsAll) {
		t.Fatalf("counts = %v, want one covered_working, one covered, every reason named", got)
	}
}

func TestAnUnchangedVisibilityCountIsNotSetAgain(t *testing.T) {
	// Arrange
	tel := &visibilityTelemetry{}
	r, _ := newResolver(t, sidebar.WithVisibilityTelemetry(tel))
	r.SetRegistry(registry(workspace(string(theWS), "one")))
	before := len(tel.counts)

	// Act
	r.SetRegistry(registry(workspace(string(theWS), "one")))

	// Assert
	if len(tel.counts) != before {
		t.Fatalf("counts were set %d more times for a render that changed none", len(tel.counts)-before)
	}
}

func TestEveryVisibilityChangeIsCountedWithItsReason(t *testing.T) {
	// Arrange
	tel := &visibilityTelemetry{}
	r, _ := newResolver(t, sidebar.WithVisibilityTelemetry(tel))

	// Act: drawn first, then folded away while idle. The repository's lead
	// is drawn with it and folds away with it; the empty merge queue's lead
	// is never drawn.
	r.SetRegistry(registry(workspace(string(theWS), "one")))
	liveRegistry(r, registry(workspace(string(theWS), "one")))
	r.SetRegistry(foldedOne())
	liveRegistry(r, foldedOne())

	// Assert
	want := []string{
		"not_visible>unselected_visible:uncovered",
		"not_visible>unselected_visible:unfolded_lead",
		"unselected_visible>not_visible:covered",
		"unselected_visible>not_visible:not_open",
	}
	got := slices.Clone(tel.changes)
	slices.Sort(got)
	slices.Sort(want)
	if !slices.Equal(got, want) {
		t.Fatalf("changes = %v, want %v", tel.changes, want)
	}
}

func TestAResultReadIsCountedByWhatReadIt(t *testing.T) {
	tests := []struct {
		name string
		act  func(r sidebarResolver)
		want []sidebar.ResultReadBy
	}{
		{name: "an interaction that views the row", act: func(r sidebarResolver) {
			turnFinished(r, theWS)
			r.SetInteracted(theWS, afterTurnEnd)
		}, want: []sidebar.ResultReadBy{sidebar.ReadByInteraction}},
		{name: "a repeat on a row already viewed is not counted again", act: func(r sidebarResolver) {
			turnFinished(r, theWS)
			r.SetInteracted(theWS, afterTurnEnd)
			r.SetInteracted(theWS, afterTurnEnd.Add(time.Second))
		}, want: []sidebar.ResultReadBy{sidebar.ReadByInteraction}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			tel := &visibilityTelemetry{}
			plain, surfaces := newResolver(t, sidebar.WithVisibilityTelemetry(tel))
			r := sidebarResolver{Resolver: plain, surfaces: surfaces}
			r.SetRegistry(registry(workspace(string(theWS), "one")))

			// Act
			tt.act(r)

			// Assert
			if len(tel.reads) != len(tt.want) || (len(tt.want) == 1 && tel.reads[0] != tt.want[0]) {
				t.Fatalf("reads = %v, want %v", tel.reads, tt.want)
			}
		})
	}
}

func TestAVisibilityChangeRecordNamesItsReason(t *testing.T) {
	// Arrange
	r, surfaces := newResolver(t)
	r.SetRegistry(registry(workspace(string(theWS), "one")))
	liveRegistry(r, registry(workspace(string(theWS), "one")))

	// Act: folded away while idle.
	r.SetRegistry(foldedOne())

	// Assert
	recs := visibilityRecords(surfaces, theWS)
	if len(recs) == 0 || recs[len(recs)-1].Context["reason"] != "covered" {
		t.Fatalf("visibility records = %v, want the last naming reason covered", recs)
	}
}

// subsectionFamily is a parent with a child and a grandchild, all in one
// subsection of a repository section, beside a workspace in no subsection.
func subsectionFamily(repositoryFolded, subsectionFolded bool) sidebar.Registry {
	sub := subsection("sub-1", "work", 1)
	sub.Folded = subsectionFolded
	parent := in(placed(workspace("s-p", "parent"), 1), sub)
	kid := in(placed(workspace("s-k", "kid"), 1), sub)
	kid.Parent = &parent.ID
	grand := in(placed(workspace("s-g", "grand"), 1), sub)
	grand.Parent = &kid.ID
	reg := registry(parent, kid, grand, placed(workspace("s-loose", "loose"), 2))
	reg.Repositories[0].Folded = repositoryFolded
	reg.Subsections = []wsm.Subsection{sub}
	return reg
}

func TestTheNearestFoldDecidesASubsectionsRows(t *testing.T) {
	tests := []struct {
		name             string
		repositoryFolded bool
		subsectionFolded bool
		// want maps a row to its visibility; "" is a row not drawn at all.
		want map[string]string
	}{
		{
			name:             "an unfolded subsection in a collapsed repository shows its whole family",
			repositoryFolded: true,
			subsectionFolded: false,
			want:             map[string]string{"s-p": "unselected_visible", "s-k": "unselected_visible", "s-g": "unselected_visible", "s-loose": "not_visible"},
		},
		{
			name:             "a folded subsection hides its rows at every depth",
			repositoryFolded: false,
			subsectionFolded: true,
			want:             map[string]string{"s-p": "not_visible", "s-k": "not_visible", "s-g": "not_visible", "s-loose": "unselected_visible"},
		},
		{
			name:             "a folded subsection with no visible row is not drawn in a collapsed repository",
			repositoryFolded: true,
			subsectionFolded: true,
			want:             map[string]string{"s-p": "", "s-k": "", "s-g": "", "s-loose": "not_visible"},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			reg := subsectionFamily(tt.repositoryFolded, tt.subsectionFolded)
			r := arrange(t)
			r.SetRegistry(reg)

			// Act
			liveRegistry(r, reg)

			// Assert
			got := visibilities(t, r)
			for id, want := range tt.want {
				if got[id] != want {
					t.Errorf("%s visibility = %s, want %s", id, got[id], want)
				}
			}
		})
	}
}

func TestAFoldedSubsectionsWorkingGrandchildIsVisibleWithItsChain(t *testing.T) {
	// Arrange
	reg := subsectionFamily(true, true)
	r := arrange(t)
	r.SetRegistry(reg)
	liveRegistry(r, reg)

	// Act
	working(r, "s-g")

	// Assert
	got := visibilities(t, r)
	for _, id := range []string{"s-p", "s-k", "s-g"} {
		if got[id] != "unselected_visible" {
			t.Errorf("%s visibility = %s, want unselected_visible: a working grandchild keeps its chain drawn", id, got[id])
		}
	}
}

// foldCoverName reads an open row's fold cover arm by name.
func foldCoverName(row *frontendv1.RosterOpenRow) string {
	switch row.GetFoldCover().GetCover().(type) {
	case *frontendv1.RosterOpenRowFoldCover_Uncovered:
		return "uncovered"
	case *frontendv1.RosterOpenRowFoldCover_Hidden:
		return "hidden"
	case *frontendv1.RosterOpenRowFoldCover_Surfaced:
		return "surfaced"
	default:
		return "unset"
	}
}

func TestEveryOpenRowStatesItsFoldCover(t *testing.T) {
	tests := []struct {
		name    string
		folded  bool
		working bool
		wantArm string
	}{
		{name: "a row no fold covers is uncovered", folded: false, wantArm: "uncovered"},
		{name: "an idle row a fold covers is hidden", folded: true, wantArm: "hidden"},
		{name: "a working row a fold covers is surfaced", folded: true, working: true, wantArm: "surfaced"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			reg := registry(workspace(string(theWS), "one"))
			reg.Repositories[0].Folded = tt.folded
			r := arrange(t)
			r.SetRegistry(reg)
			liveRegistry(r, reg)

			// Act
			if tt.working {
				working(r, theWS)
			}

			// Assert
			row := rosterwalk.FlattenOpen(rosterwalk.MemberRows(latest(t, r).GetRepository().GetSpaces()[0]))[0]
			if got := foldCoverName(row); got != tt.wantArm {
				t.Fatalf("fold cover = %s, want %s", got, tt.wantArm)
			}
		})
	}
}

func TestAnOpenRowStatesWhetherAFoldCoveringItWouldDrawIt(t *testing.T) {
	tests := []struct {
		name    string
		folded  bool
		working bool
		want    bool
	}{
		{name: "an idle row no fold covers would be hidden", folded: false, want: false},
		{name: "a working row no fold covers would be drawn", folded: false, working: true, want: true},
		{name: "an idle row a fold covers stays hidden", folded: true, want: false},
		{name: "a working row a fold covers stays drawn", folded: true, working: true, want: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			reg := registry(workspace(string(theWS), "one"))
			reg.Repositories[0].Folded = tt.folded
			r := arrange(t)
			r.SetRegistry(reg)
			liveRegistry(r, reg)

			// Act
			if tt.working {
				working(r, theWS)
			}

			// Assert
			row := rosterwalk.FlattenOpen(rosterwalk.MemberRows(latest(t, r).GetRepository().GetSpaces()[0]))[0]
			if got := row.GetFoldCover().GetDrawnIfCovered(); got != tt.want {
				t.Fatalf("drawn_if_covered = %v, want %v (fold cover %s)", got, tt.want, foldCoverName(row))
			}
		})
	}
}

func TestTheParentOfAWorkingChildWouldBeDrawnUnderAFold(t *testing.T) {
	// Arrange: the family sits in no fold; one child works.
	r := arrange(t)
	r.SetRegistry(blockFamily())

	// Act
	working(r, "w-a1")

	// Assert
	rows := map[string]bool{}
	for _, row := range rosterwalk.FlattenOpen(rosterwalk.MemberRows(latest(t, r).GetRepository().GetSpaces()[0])) {
		rows[row.GetRow().GetWorkspace().GetWorkspace().GetId()] = row.GetFoldCover().GetDrawnIfCovered()
	}
	if !rows["w-a1"] || !rows["w-p"] {
		t.Fatalf("drawn_if_covered by row = %v, want the working child and its parent true", rows)
	}
}

func TestAnAlwaysShownWorkspaceIsVisibleUnderAFold(t *testing.T) {
	tests := []struct {
		name string
		mark func(ws *wsm.Workspace)
	}{
		{name: "a queue-bypass holder", mark: func(ws *wsm.Workspace) { ws.QueueBypassHeld = true }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			reg := foldedOne()
			tt.mark(&reg.Workspaces[0])
			r := arrange(t)
			r.SetRegistry(reg)

			// Act
			liveRegistry(r, reg)

			// Assert
			if got := visibilities(t, r)[string(theWS)]; got != "unselected_visible" {
				t.Fatalf("visibility = %s, want unselected_visible: a fold never hides it", got)
			}
		})
	}
}

func TestAMergeInTheQueueDrawsItsVisibility(t *testing.T) {
	tests := []struct {
		name   string
		folded bool
		facts  footer.MergeFacts
		want   string
	}{
		{name: "an actively merging workspace under a fold is visible", folded: true,
			facts: footer.MergeFacts{State: "merging", Step: footer.StepTesting}, want: "unselected_visible"},
		{name: "a waiting merge under a fold is not visible", folded: true,
			facts: footer.MergeFacts{State: "queued", Step: footer.StepEnqueued, QueuePlace: 1, QueueWaiting: 1}, want: "not_visible"},
		{name: "a waiting merge no fold covers is not visible", folded: false,
			facts: footer.MergeFacts{State: "queued", Step: footer.StepEnqueued, QueuePlace: 1, QueueWaiting: 1}, want: "not_visible"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			reg := registry(workspace(string(theWS), "one"))
			reg.Repositories[0].Folded = tt.folded
			r := arrange(t)
			r.SetRegistry(reg)
			liveRegistry(r, reg)

			// Act
			r.SetMerge(theWS, tt.facts)

			// Assert
			if got := visibilities(t, r)[string(theWS)]; got != tt.want {
				t.Fatalf("visibility = %s, want %s", got, tt.want)
			}
		})
	}
}

func TestAnUnfoldedRepositorysDrawnLeadsAreVisible(t *testing.T) {
	tests := []struct {
		name          string
		pause         *wsm.MergeQueuePause
		wantQueueLead wsm.Visibility
	}{
		{name: "an empty running queue's lead is not drawn", wantQueueLead: wsm.NotVisible},
		{name: "an empty paused queue's lead is drawn", pause: &wsm.MergeQueuePause{}, wantQueueLead: wsm.UnselectedVisible},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			reg := withSpaceLeads(registry(workspace(string(theWS), "one")))
			repo := reg.Repositories[0].ID
			r := arrange(t)
			r.SetMergeQueue(theRepo, sidebar.MergeQueue{Repository: repo, Pause: tt.pause})

			// Act
			r.SetRegistry(reg)

			// Assert
			if got := r.Visibility(wsmtest.RepositoryLeadID(repo)); got != wsm.UnselectedVisible {
				t.Fatalf("repository lead visibility = %v, want unselected_visible: an unfolded repository keeps its lead's page loaded", got)
			}
			if got := r.Visibility(wsmtest.MergeQueueLeadID(repo)); got != tt.wantQueueLead {
				t.Fatalf("merge queue lead visibility = %v, want %v", got, tt.wantQueueLead)
			}
		})
	}
}

func TestAFoldedRepositorysLeadsAreNotVisible(t *testing.T) {
	// Arrange
	reg := foldedOne()
	repo := reg.Repositories[0].ID
	r := arrange(t)

	// Act
	r.SetRegistry(reg)

	// Assert
	for name, id := range map[string]ids.WorkspaceID{"repository lead": wsmtest.RepositoryLeadID(repo), "merge queue lead": wsmtest.MergeQueueLeadID(repo)} {
		if got := r.Visibility(id); got != wsm.NotVisible {
			t.Fatalf("%s visibility = %v, want not_visible: a folded repository holds no lead's page", name, got)
		}
	}
}

// foldedLeadAwaiting is foldedOne with its repository's lead's record changed
// by EDIT, and that lead's id.
func foldedLeadAwaiting(edit func(*wsm.Workspace)) (sidebar.Registry, ids.WorkspaceID) {
	reg := foldedOne()
	lead := wsmtest.RepositoryLeadID(reg.Repositories[0].ID)
	for i := range reg.Workspaces {
		if reg.Workspaces[i].ID == lead {
			edit(&reg.Workspaces[i])
		}
	}
	return reg, lead
}

func TestAFoldedRepositorysLeadIsVisibleWhileItAwaitsTheUser(t *testing.T) {
	asking := func(ws *wsm.Workspace) { ws.Attention = true }
	tests := []struct {
		name string
		edit func(*wsm.Workspace)
		act  func(t *testing.T, r sidebarResolver, lead ids.WorkspaceID)
		want wsm.Visibility
	}{
		{name: "a lead whose turn ended with its result unread holds its page",
			edit: func(*wsm.Workspace) {},
			act:  func(_ *testing.T, r sidebarResolver, lead ids.WorkspaceID) { turnFinished(r, lead) },
			want: wsm.UnselectedVisible},
		{name: "a lead whose unread result the user then read holds none",
			edit: func(*wsm.Workspace) {},
			act: func(_ *testing.T, r sidebarResolver, lead ids.WorkspaceID) {
				turnFinished(r, lead)
				r.SetInteracted(lead, afterTurnEnd)
			},
			want: wsm.NotVisible},
		{name: "a lead whose ask waits on the user holds its page",
			edit: asking,
			act:  func(_ *testing.T, r sidebarResolver, lead ids.WorkspaceID) { liveSession(r, lead) },
			want: wsm.UnselectedVisible},
		{name: "a lead whose ask waits at its cold gate holds none",
			edit: asking,
			act: func(t *testing.T, r sidebarResolver, lead ids.WorkspaceID) {
				liveSession(r, lead)
				footerOf(t, r).SetColdGate(lead, footer.ColdGate{Standing: true, Cost: footer.FiguredLine{Lead: "cold"}})
				r.FooterStatusChanged(lead)
			},
			want: wsm.NotVisible},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			reg, lead := foldedLeadAwaiting(tt.edit)
			r := arrange(t)
			r.SetRegistry(reg)

			// Act
			tt.act(t, r, lead)

			// Assert
			if got := r.Visibility(lead); got != tt.want {
				t.Fatalf("lead visibility = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestLiveSessionBringsAWorkspaceToAnIdleProvenSession(t *testing.T) {
	// Arrange
	r := arrange(t)
	r.SetRegistry(registry(workspace(string(theWS), "one")))

	// Act
	liveSession(r, theWS)

	// Assert
	if got := statusName(onlyRow(t, r)); got != "ready" {
		t.Fatalf("status = %q, want ready: the link is connected and the session started", got)
	}
}
