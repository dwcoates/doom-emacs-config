package sidebar_test

import (
	"fmt"
	"maps"
	"sync"
	"testing"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/shimclient"
	"agent-repld/internal/wsm"
)

// pageName reads a row's page verdict arm by name.
func pageName(row *frontendv1.RosterRow) string {
	switch row.GetPage().GetPage().(type) {
	case *frontendv1.RosterRowPage_Loaded:
		return "loaded"
	case *frontendv1.RosterRowPage_Unloaded:
		return "unloaded"
	default:
		return "unset"
	}
}

// pageRig is a roster on a clock the test moves, with the page clock's armed
// timer held for the test to fire.
type pageRig struct {
	sidebarResolver
	mu    sync.Mutex
	now   time.Time
	armed func()
	after time.Duration
}

// newPageRig is a roster of workspaces "a" and "b", both live and idle, on a
// clock standing at epoch; MARK, when set, edits a's record first. Its recent
// floor is zero, so the rules alone decide every verdict.
func newPageRig(t *testing.T, mark ...func(*wsm.Workspace)) *pageRig {
	t.Helper()
	return newFloorRig(t, 0, []string{"a", "b"}, mark...)
}

// newFloorRig is a roster of workspaces NAMES, all live and idle, on a clock
// standing at epoch, whose recent floor holds FLOOR pages; MARK, when set,
// edits the first workspace's record first.
func newFloorRig(t *testing.T, floor int, names []string, mark ...func(*wsm.Workspace)) *pageRig {
	t.Helper()
	rig := &pageRig{now: epoch}
	r, surfaces := newResolver(t,
		sidebar.WithPageRecentFloor(floor),
		sidebar.WithClock(func() time.Time { rig.mu.Lock(); defer rig.mu.Unlock(); return rig.now }),
		sidebar.WithPageClock(func(d time.Duration, fn func()) func() bool {
			rig.mu.Lock()
			defer rig.mu.Unlock()
			rig.armed, rig.after = fn, d
			return func() bool { rig.mu.Lock(); defer rig.mu.Unlock(); rig.armed = nil; return true }
		}))
	var wss []wsm.Workspace
	for _, name := range names {
		wss = append(wss, workspace(name, name))
	}
	for _, m := range mark {
		m(&wss[0])
	}
	reg := registry(wss...)
	r.SetRegistry(reg)
	for _, ws := range reg.Workspaces {
		r.OnLink(ws.ID, shimclient.LinkConnected)
		r.OnSessionStarted(ws.ID, &conversationv1.SessionStarted{VendorSessionId: "vendor-" + string(ws.ID)})
	}
	rig.sidebarResolver = sidebarResolver{Resolver: r, surfaces: surfaces}
	return rig
}

// advance moves the clock by D and fires the page clock when it is due.
func (rig *pageRig) advance(t *testing.T, d time.Duration) {
	t.Helper()
	rig.mu.Lock()
	rig.now = rig.now.Add(d)
	fire := rig.armed
	rig.mu.Unlock()
	if fire != nil {
		fire()
	}
}

// pageOf reads workspace ID's page verdict off the last roster.
func (rig *pageRig) pageOf(t *testing.T, id string) string {
	t.Helper()
	return pageName(rowFor(repoRows(t, latest(t, rig.Resolver)), id))
}

func TestTheSelectionHoldsItsPageAndAnIdleOneOffScreenDoesNot(t *testing.T) {
	// Arrange
	rig := newPageRig(t)

	// Act
	rig.SetSelected("a")

	// Assert
	if got := []string{rig.pageOf(t, "a"), rig.pageOf(t, "b")}; got[0] != "loaded" || got[1] != "unloaded" {
		t.Fatalf("pages a, b = %v, want loaded, unloaded", got)
	}
}

func TestAWorkspaceLeftKeepsItsPageForTheLeaveGraceThenLetsItGo(t *testing.T) {
	// Arrange
	rig := newPageRig(t)
	rig.SetSelected("a")

	// Act
	rig.SetSelected("b")
	during := rig.pageOf(t, "a")
	rig.advance(t, sidebar.PageLeaveGrace)
	after := rig.pageOf(t, "a")

	// Assert
	if during != "loaded" || after != "unloaded" {
		t.Fatalf("page during the grace = %s, after = %s; want loaded then unloaded", during, after)
	}
	if !hasRecord(rig.surfaces.Records(), "info", "daemon.sidebar.page_verdict_changed") {
		t.Fatal("no daemon.sidebar.page_verdict_changed record: the clock's flip was not recorded")
	}
}

func TestAPageTheRosterHoldsOnItsFirstRenderIsRecordedWithWhy(t *testing.T) {
	// Arrange: a is a one-shot, whose away grace this roster starts when it
	// first sees it, so its first verdict holds the page.
	var ws ids.WorkspaceID = "a"

	// Act
	rig := newPageRig(t, func(w *wsm.Workspace) { w.OneShot = true })

	// Assert
	rec, ok := dlog.FindRecord(rig.surfaces.Records(), dlog.RecordQuery{
		Level: "info", Operation: "daemon.sidebar.page_verdict_changed",
		Match: func(r dlog.Record) bool { return r.Context["first_derived"] == true && r.Context["loaded"] == true },
	})
	if !ok {
		t.Fatalf("no first_derived page_verdict_changed record for %s: the first render's held page named no rule", ws)
	}
	if rec.Context["away_unloaded"] != true {
		t.Fatalf("record context = %v, want away_unloaded true", rec.Context)
	}
}

func TestAVisitThatFirstViewedTheWorkspaceKeepsItsPageForTheFirstViewGrace(t *testing.T) {
	// Arrange: a's turn ended, unread, and the user reads it on a visit.
	rig := newPageRig(t)
	turnFinished(rig.sidebarResolver, "a")
	rig.SetSelected("a")
	rig.SetInteracted("a", rig.now)

	// Act
	rig.SetSelected("b")
	rig.advance(t, sidebar.PageLeaveGrace)
	kept := rig.pageOf(t, "a")
	rig.advance(t, sidebar.PageFirstViewGrace)
	gone := rig.pageOf(t, "a")

	// Assert
	if kept != "loaded" || gone != "unloaded" {
		t.Fatalf("page past the leave grace = %s, past the first-view grace = %s; want loaded then unloaded", kept, gone)
	}
}

func TestAWorkspaceThatIsNotVisibleHoldsNoPage(t *testing.T) {
	// Arrange: a collapsed section folds an idle, read workspace away.
	reg := foldedOne()
	r := arrange(t)
	r.SetRegistry(reg)
	liveRegistry(r, reg)

	// Act
	row := onlyRow(t, r)

	// Assert
	if got := pageName(row); got != "unloaded" {
		t.Fatalf("page = %s, want unloaded: a workspace that is not visible never holds one", got)
	}
}

func TestAFoldedUnreadWorkspaceKeepsItsPageWhileItsHopIsDown(t *testing.T) {
	// Arrange: a folded workspace kept visible, page and all, by its unread
	// result.
	r := arrange(t)
	r.SetRegistry(foldedOne())
	turnFinished(r, theWS)

	// Act: the editor holds its host stream before its page connects.
	hopDown(r, theWS, true, false)

	// Assert
	if got := pageName(onlyRow(t, r)); got != "loaded" {
		t.Fatalf("page = %s, want loaded: the hop-down leaves the result unread", got)
	}
}

func TestAOneShotOffScreenKeepsItsPageForTheAwayGraceEvenWhileWorking(t *testing.T) {
	// Arrange: a working one-shot the user is not looking at.
	rig := newPageRig(t, func(ws *wsm.Workspace) { ws.OneShot = true })
	rig.SetSelected("b")
	working(rig.sidebarResolver, "a")
	during := rig.pageOf(t, "a")

	// Act
	rig.advance(t, sidebar.PageAwayGrace)

	// Assert
	if after := rig.pageOf(t, "a"); during != "loaded" || after != "unloaded" {
		t.Fatalf("page within the away grace = %s, after = %s; want loaded then unloaded", during, after)
	}
}

func TestAWorkingWorkspaceOffScreenHoldsItsPage(t *testing.T) {
	// Arrange
	r := arrange(t, workspace(string(theWS), "one"), workspace("other", "other"))
	r.SetSelected("other")

	// Act
	working(r, theWS)

	// Assert
	if got := pageName(rowFor(repoRows(t, latest(t, r)), string(theWS))); got != "loaded" {
		t.Fatalf("page = %s, want loaded", got)
	}
}

func TestASwitchAwayTellsTheShimHoldSinkAndHoldsTheShimForTheGrace(t *testing.T) {
	// Arrange
	var mu sync.Mutex
	told := map[string]int{}
	r, _ := newResolver(t, sidebar.WithShimHoldSink(func(ws ids.WorkspaceID) {
		mu.Lock()
		defer mu.Unlock()
		told[string(ws)]++
	}))
	reg := registry(workspace("a", "a"), workspace("b", "b"))
	r.SetRegistry(reg)
	liveRegistry(r, reg)
	r.SetSelected("a")
	mu.Lock()
	before := told["a"]
	mu.Unlock()

	// Act
	r.SetSelected("b")

	// Assert
	mu.Lock()
	after := told["a"]
	mu.Unlock()
	if after <= before {
		t.Fatalf("a's shim hold changes told = %d, want more than %d after the switch away", after, before)
	}
	if got := r.ShimHold("a"); got.Indefinite {
		t.Fatalf("a's shim hold = %+v, want it no longer held while selected", got)
	}
}

// selectPath is one way the roster's selection is installed.
type selectPath struct {
	name  string
	apply func(rig *pageRig, ws string, again bool)
}

// selectPaths are every way a selection reaches the roster: the one-workspace
// setter, the select's change, the registry with the selection, and a plain
// registry that moves it.
var selectPaths = []selectPath{
	{name: "SetSelected", apply: func(rig *pageRig, ws string, again bool) { rig.SetSelected(ids.WorkspaceID(ws)) }},
	{name: "SetSelection", apply: func(rig *pageRig, ws string, again bool) {
		other := map[string]string{"a": "b", "b": "a"}[ws]
		sel := selectionOf(workspace(ws, ws), workspace(other, other))
		sel.Again = again
		rig.SetSelection(sel, sidebar.SelectStamp{ID: "sel"})
	}},
	{name: "SetRegistrySelected", apply: func(rig *pageRig, ws string, again bool) {
		reg := registry(workspace("a", "a"), workspace("b", "b"))
		current := ids.WorkspaceID(ws)
		reg.Current = &current
		rig.SetRegistrySelected(reg, current, sidebar.SelectStamp{ID: "sel"})
	}},
	{name: "a registry moving the selection", apply: func(rig *pageRig, ws string, again bool) {
		reg := registry(workspace("a", "a"), workspace("b", "b"))
		current := ids.WorkspaceID(ws)
		reg.Current = &current
		rig.SetRegistry(reg)
	}},
}

func TestEverySelectionPathStartsTheLeaveGraceForTheWorkspaceLeft(t *testing.T) {
	for _, path := range selectPaths {
		t.Run(path.name, func(t *testing.T) {
			// Arrange
			rig := newPageRig(t)
			path.apply(rig, "a", false)

			// Act
			path.apply(rig, "b", false)
			during := rig.pageOf(t, "a")
			rig.advance(t, sidebar.PageLeaveGrace)
			after := rig.pageOf(t, "a")

			// Assert
			if during != "loaded" || after != "unloaded" {
				t.Fatalf("page during the grace = %s, after = %s; want loaded then unloaded", during, after)
			}
		})
	}
}

func TestEverySelectionPathBeginsAVisitForTheWorkspaceSelected(t *testing.T) {
	for _, path := range selectPaths {
		t.Run(path.name, func(t *testing.T) {
			// Arrange: a's unread result is read on the visit the path begins.
			rig := newPageRig(t)
			turnFinished(rig.sidebarResolver, "a")
			path.apply(rig, "a", false)
			rig.SetInteracted("a", rig.now)

			// Act
			path.apply(rig, "b", false)
			rig.advance(t, sidebar.PageLeaveGrace)
			kept := rig.pageOf(t, "a")
			rig.advance(t, sidebar.PageFirstViewGrace)
			gone := rig.pageOf(t, "a")

			// Assert
			if kept != "loaded" || gone != "unloaded" {
				t.Fatalf("page past the leave grace = %s, past the first-view grace = %s; want loaded then unloaded", kept, gone)
			}
		})
	}
}

func TestAReSelectionNotesNoNewVisit(t *testing.T) {
	for _, path := range selectPaths {
		t.Run(path.name, func(t *testing.T) {
			// Arrange: b's unread result is read on the visit that began first.
			rig := newPageRig(t)
			turnFinished(rig.sidebarResolver, "b")
			path.apply(rig, "b", false)
			rig.SetInteracted("b", rig.now)

			// Act: the re-selection must not restart the visit as already viewed.
			path.apply(rig, "b", true)
			path.apply(rig, "a", false)
			rig.advance(t, sidebar.PageLeaveGrace)

			// Assert
			if got := rig.pageOf(t, "b"); got != "loaded" {
				t.Fatalf("page of the workspace whose visit first viewed it = %s, want loaded for the first-view grace", got)
			}
		})
	}
}

// gateStanding raises workspace a's cold gate in its footer, as a session
// start into a lapsed cache does.
func (rig *pageRig) gateStanding(t *testing.T) {
	t.Helper()
	footerOf(t, rig.sidebarResolver).SetColdGate("a", footer.ColdGate{Standing: true, Cost: footer.FiguredLine{Lead: "cold"}})
	rig.FooterStatusChanged("a")
}

func TestAColdGatedWorkspaceHoldsNoPageUntilItsGateIsAnswered(t *testing.T) {
	tests := []struct {
		name string
		act  func(t *testing.T, rig *pageRig)
		want string
	}{
		{name: "the selection standing at its gate holds none", want: "unloaded",
			act: func(t *testing.T, rig *pageRig) { rig.SetSelected("a"); rig.gateStanding(t) }},
		{name: "the selection holds its page again once the gate is answered", want: "loaded",
			act: func(t *testing.T, rig *pageRig) {
				rig.SetSelected("a")
				rig.gateStanding(t)
				footerOf(t, rig.sidebarResolver).SetColdGate("a", footer.ColdGate{})
				rig.FooterStatusChanged("a")
			}},
		{name: "a gate raised on a page already held lets it go", want: "unloaded",
			act: func(t *testing.T, rig *pageRig) {
				rig.SetSelected("a")
				if got := rig.pageOf(t, "a"); got != "loaded" {
					t.Fatalf("page before the gate = %s, want loaded", got)
				}
				rig.gateStanding(t)
			}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			rig := newPageRig(t)

			// Act
			tt.act(t, rig)

			// Assert
			if got := rig.pageOf(t, "a"); got != tt.want {
				t.Fatalf("page = %s, want %s", got, tt.want)
			}
		})
	}
}

func TestOpeningAGatedWorkspacePublishesNoTransientArmOrPage(t *testing.T) {
	// Arrange
	rig := newPageRig(t)
	rig.SetSelected("a")
	rig.gateStanding(t)

	tests := []struct {
		name    string
		opening bool
	}{
		{name: "the open begins", opening: true},
		{name: "the open ends", opening: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			rig.SetOpening("a", tt.opening)

			// Assert
			row := rowFor(repoRows(t, latest(t, rig.Resolver)), "a")
			if got := statusName(row); got != "cold_gate" {
				t.Fatalf("status = %q, want cold_gate through the open", got)
			}
			if got := pageName(row); got != "unloaded" {
				t.Fatalf("page = %s, want unloaded through the open", got)
			}
		})
	}
}

// visitInTurn selects each of NAMES in turn, then moves the clock past the
// first-view grace, so every rule but the selection's has let its page go.
func (rig *pageRig) visitInTurn(t *testing.T, names []string) {
	t.Helper()
	for _, name := range names {
		rig.SetSelected(ids.WorkspaceID(name))
		rig.advance(t, time.Second)
	}
	rig.advance(t, sidebar.PageFirstViewGrace)
}

// pagesOf reads the page verdict of every one of NAMES off the last roster.
func (rig *pageRig) pagesOf(t *testing.T, names []string) map[string]string {
	t.Helper()
	out := make(map[string]string, len(names))
	for _, name := range names {
		out[name] = rig.pageOf(t, name)
	}
	return out
}

func TestTheRecentFloorHoldsTheTenMostRecentlyLoadedPages(t *testing.T) {
	// Arrange: twelve workspaces, each visited once in order, on the
	// production floor.
	var names []string
	for i := range sidebar.PageRecentFloor + 2 {
		names = append(names, fmt.Sprintf("w%02d", i))
	}
	rig := newFloorRig(t, sidebar.PageRecentFloor, names)

	// Act
	rig.visitInTurn(t, names)

	// Assert: the selection and the nine visited last hold their pages, and
	// the two visited first let theirs go.
	want := make(map[string]string, len(names))
	for i, name := range names {
		want[name] = "loaded"
		if i < 2 {
			want[name] = "unloaded"
		}
	}
	if got := rig.pagesOf(t, names); !maps.Equal(got, want) {
		t.Fatalf("pages = %v, want %v", got, want)
	}
}

func TestTheRecentFloor(t *testing.T) {
	tests := []struct {
		name string
		act  func(t *testing.T, rig *pageRig)
		want map[string]string
	}{
		{name: "a page the rules let go stays while under the floor",
			act:  func(t *testing.T, rig *pageRig) { rig.visitInTurn(t, []string{"a", "b"}) },
			want: map[string]string{"a": "loaded", "b": "loaded", "c": "unloaded"}},
		{name: "a newer page outranks the oldest once the floor is full",
			act:  func(t *testing.T, rig *pageRig) { rig.visitInTurn(t, []string{"a", "b", "c"}) },
			want: map[string]string{"a": "unloaded", "b": "loaded", "c": "loaded"}},
		{name: "revisiting the oldest page ranks it most recent again",
			act:  func(t *testing.T, rig *pageRig) { rig.visitInTurn(t, []string{"a", "b", "c", "a"}) },
			want: map[string]string{"a": "loaded", "b": "unloaded", "c": "loaded"}},
		{name: "a page never loaded is not held",
			act:  func(t *testing.T, rig *pageRig) { rig.visitInTurn(t, []string{"a"}) },
			want: map[string]string{"a": "loaded", "b": "unloaded", "c": "unloaded"}},
		{name: "a page held by a rule counts toward the floor",
			act: func(t *testing.T, rig *pageRig) {
				rig.visitInTurn(t, []string{"a", "b"})
				working(rig.sidebarResolver, "c")
			},
			want: map[string]string{"a": "unloaded", "b": "loaded", "c": "loaded"}},
		{name: "a page whose rule held it longest ranks above one left later",
			act: func(t *testing.T, rig *pageRig) {
				// a's unread result is read on its visit, so leaving it keeps
				// its page for the first-view grace, past b's leave grace.
				turnFinished(rig.sidebarResolver, "a")
				rig.SetSelected("a")
				rig.SetInteracted("a", rig.now)
				rig.SetSelected("b")
				rig.advance(t, time.Second)
				rig.SetSelected("c")
				rig.advance(t, sidebar.PageFirstViewGrace)
			},
			want: map[string]string{"a": "loaded", "b": "unloaded", "c": "loaded"}},
		{name: "a gate standing on a page the floor holds lets it go",
			act: func(t *testing.T, rig *pageRig) {
				rig.visitInTurn(t, []string{"a", "b"})
				rig.gateStanding(t)
			},
			want: map[string]string{"a": "unloaded", "b": "loaded", "c": "unloaded"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			names := []string{"a", "b", "c"}
			rig := newFloorRig(t, 2, names)

			// Act
			tt.act(t, rig)

			// Assert
			if got := rig.pagesOf(t, names); !maps.Equal(got, tt.want) {
				t.Fatalf("pages = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestTheRecentFloorHoldsNoPageForAWorkspaceThatIsNotVisible(t *testing.T) {
	// Arrange: a folded, read workspace the user interacted with.
	reg := foldedOne()
	at := epoch
	reg.Workspaces[0].InteractedAt = &at
	r := arrange(t)
	r.SetRegistry(reg)
	liveRegistry(r, reg)

	// Act
	row := onlyRow(t, r)

	// Assert
	if got := []string{visibilityName(row.GetVisibility()), pageName(row)}; got[0] != "not_visible" || got[1] != "unloaded" {
		t.Fatalf("visibility, page = %v, want not_visible, unloaded", got)
	}
}

func TestTheRecentFloorHoldsAPageTheUserInteractedWithBeforeAHandover(t *testing.T) {
	// Arrange: a successor daemon's roster, whose rules saw no page held, and
	// a's durable record names an interaction.
	at := epoch.Add(-time.Hour)

	// Act
	rig := newFloorRig(t, 1, []string{"a", "b"}, func(ws *wsm.Workspace) { ws.InteractedAt = &at })

	// Assert
	if got := rig.pagesOf(t, []string{"a", "b"}); got["a"] != "loaded" || got["b"] != "unloaded" {
		t.Fatalf("pages = %v, want a loaded and b unloaded", got)
	}
	if _, ok := dlog.FindRecord(rig.surfaces.Records(), dlog.RecordQuery{
		Level: "info", Operation: "daemon.sidebar.page_verdict_changed",
		Match: func(r dlog.Record) bool {
			return r.Context["first_derived"] == true && r.Context["floor_held"] == true && fmt.Sprint(r.Context["loaded_floor"]) == "1"
		},
	}); !ok {
		t.Fatal("no first_derived page_verdict_changed record naming the floor: the floor's held page named no rule")
	}
}
