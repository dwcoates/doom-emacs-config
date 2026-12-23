package pageheld

import (
	"context"
	"errors"
	"fmt"
	"maps"
	"slices"
	"testing"
	"time"

	"zettel/daemon/internal/clock/clocktest"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/viewquiet"
)

// counts records what a table counted.
type counts struct {
	loads   []LoadReason
	unloads []UnloadReason
}

func (c *counts) CountPageLoad(r LoadReason)     { c.loads = append(c.loads, r) }
func (c *counts) CountPageUnload(r UnloadReason) { c.unloads = append(c.unloads, r) }

// table answers an empty table counting into C, recording on a test logger.
func table(c *counts) *Table { return New(c, dlog.NewTestLogger()) }

// pg answers WS's page as the unnamed editor holds it.
func pg(ws ids.WorkspaceID) Page { return Page{Workspace: ws} }

// view attaches a page view of WS, its page stream named after it.
func view(t *Table, ws ids.WorkspaceID) { t.ViewAttached("page-"+string(ws), pg(ws)) }

func TestALoadIsHeldAndCounted(t *testing.T) {
	// Arrange
	c := &counts{}
	tab := table(c)

	// Act
	tab.Loaded(pg("a"), LoadAllocated, NoProcess)

	// Assert
	if got := tab.Reported(); len(got) != 1 || got["a"] != LoadAllocated || len(c.loads) != 1 || c.loads[0] != LoadAllocated {
		t.Fatalf("pages %v, loads %v; want a held for allocated, counted once", got, c.loads)
	}
}

func TestAnUnloadDropsThePageAndIsCounted(t *testing.T) {
	// Arrange
	c := &counts{}
	tab := table(c)
	tab.Loaded(pg("a"), LoadShown, ProcessOf(41))

	// Act
	tab.Unloaded(pg("a"), UnloadDeallocated)

	// Assert
	if got := tab.Reported(); len(got) != 0 || len(c.unloads) != 1 || c.unloads[0] != UnloadDeallocated {
		t.Fatalf("pages %v, unloads %v; want none held, one unload", got, c.unloads)
	}
	if _, ok := tab.ProcessOf("a"); ok {
		t.Fatal("the unloaded page's process is still named")
	}
}

func TestARestatementIsHeldButNeverCounted(t *testing.T) {
	// Arrange
	c := &counts{}
	tab := table(c)

	// Act
	tab.Held(pg("a"), LoadSlot, NoProcess)
	tab.Held(pg("b"), LoadShown, NoProcess)
	tab.Forget(pg("b"))

	// Assert
	if got := tab.Reported(); len(got) != 1 || got["a"] != LoadSlot || len(c.loads)+len(c.unloads) != 0 {
		t.Fatalf("pages %v, loads %v, unloads %v; want a held, nothing counted", got, c.loads, c.unloads)
	}
}

func TestEachPageViewsProcess(t *testing.T) {
	tests := []struct {
		name string
		act  func(*Table)
		want map[int]ids.WorkspaceID
	}{
		{name: "a load naming its process", act: func(t *Table) { t.Loaded(pg("a"), LoadShown, ProcessOf(41)) }, want: map[int]ids.WorkspaceID{41: "a"}},
		{name: "a load whose view has no process yet", act: func(t *Table) { t.Loaded(pg("a"), LoadShown, NoProcess) }, want: map[int]ids.WorkspaceID{}},
		{name: "a restatement naming the view's new process", act: func(t *Table) {
			t.Loaded(pg("a"), LoadShown, ProcessOf(41))
			t.Held(pg("a"), LoadShown, ProcessOf(57))
		}, want: map[int]ids.WorkspaceID{57: "a"}},
		{name: "the page forgotten", act: func(t *Table) {
			t.Loaded(pg("a"), LoadShown, ProcessOf(41))
			t.Forget(pg("a"))
		}, want: map[int]ids.WorkspaceID{}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			tab := table(&counts{})

			// Act
			tt.act(tab)

			// Assert
			got := tab.Processes()
			if len(got) != len(tt.want) {
				t.Fatalf("processes = %v, want %v", got, tt.want)
			}
			for pid, ws := range tt.want {
				if got[pid] != ws {
					t.Fatalf("processes = %v, want %v", got, tt.want)
				}
				if p, ok := tab.ProcessOf(ws); !ok || p != pid {
					t.Fatalf("ProcessOf(%s) = %d, %v; want %d", ws, p, ok, pid)
				}
			}
		})
	}
}

func TestANonPositiveProcessPanics(t *testing.T) {
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("ProcessOf(0) did not panic")
		}
	}()

	// Act
	ProcessOf(0)
}

func TestEveryAnswerIsACopy(t *testing.T) {
	tests := []struct {
		name   string
		answer func(*Table) map[ids.WorkspaceID]LoadReason
	}{
		{name: "the snapshot", answer: (*Table).Snapshot},
		{name: "Emacs's report", answer: (*Table).Reported},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			tab := table(&counts{})
			tab.Held(pg("a"), LoadSlot, NoProcess)
			view(tab, "a")

			// Act
			delete(tt.answer(tab), "a")

			// Assert
			if len(tt.answer(tab)) != 1 {
				t.Fatal("changing the answer changed the table")
			}
		})
	}
}

func TestTheSnapshotIsThePageViewsLabelledWithEmacssReasons(t *testing.T) {
	// Arrange
	tab := table(&counts{})
	tab.Held(pg("a"), LoadAllocated, NoProcess)
	tab.Held(pg("emacs-only"), LoadShown, NoProcess)

	// Act
	view(tab, "a")
	view(tab, "view-only")

	// Assert
	got := tab.Snapshot()
	if len(got) != 2 || got["a"] != LoadAllocated || got["view-only"] != LoadUnreported {
		t.Fatalf("snapshot = %v, want a for allocated and view-only unreported, never emacs-only", got)
	}
}

func TestAViewGoesWithItsLastStream(t *testing.T) {
	tests := []struct {
		name    string
		streams int
		want    int
	}{
		{name: "its only stream ends", streams: 1, want: 0},
		{name: "one of two streams ends, a replacement still standing", streams: 2, want: 1},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			tab := table(&counts{})
			for i := range tt.streams {
				tab.ViewAttached(string(rune('p'+i)), pg("a"))
			}

			// Act
			tab.ViewGone("p")

			// Assert
			if got := tab.Snapshot(); len(got) != tt.want {
				t.Fatalf("snapshot = %v, want %d pages", got, tt.want)
			}
		})
	}
}

func TestAMalformedViewStreamPanics(t *testing.T) {
	tests := []struct {
		name string
		act  func(*Table)
	}{
		{name: "a stream naming no page", act: func(t *Table) { t.ViewAttached("", pg("a")) }},
		{name: "a stream naming no workspace", act: func(t *Table) { t.ViewAttached("p", pg("")) }},
		{name: "one stream attached twice", act: func(t *Table) { t.ViewAttached("p", pg("a")); t.ViewAttached("p", pg("a")) }},
		{name: "an end that no attach preceded", act: func(t *Table) { t.ViewGone("p") }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			tab := table(&counts{})
			defer func() {
				// Assert
				if recover() == nil {
					t.Fatal("no panic")
				}
			}()

			// Act
			tt.act(tab)
		})
	}
}

func TestADisagreementBeginsOnlyWhenItStandsAcrossTwoTicks(t *testing.T) {
	tests := []struct {
		name string
		// arrange runs before the first tick.
		arrange func(*Table)
		// between runs after the first tick.
		between func(*Table)
		want    []Cause
	}{
		{
			name:    "a view Emacs reports nothing of",
			arrange: func(t *Table) { view(t, "a") },
			want:    []Cause{ViewOnly},
		},
		{
			name:    "a page Emacs reports whose view has no stream",
			arrange: func(t *Table) { t.Held(pg("a"), LoadShown, NoProcess) },
			want:    []Cause{EmacsOnly},
		},
		{
			name:    "both ways at once",
			arrange: func(t *Table) { view(t, "a"); t.Held(pg("e"), LoadShown, NoProcess) },
			want:    []Cause{ViewOnly, EmacsOnly},
		},
		{
			name:    "Emacs's report of another workspace between the ticks",
			arrange: func(t *Table) { view(t, "a") },
			between: func(t *Table) { t.Loaded(pg("b"), LoadShown, NoProcess); t.Unloaded(pg("b"), UnloadReleased) },
			want:    []Cause{ViewOnly},
		},
		{
			name:    "Emacs's report of the workspace between the ticks: a report in flight",
			arrange: func(t *Table) { view(t, "a") },
			between: func(t *Table) { t.Forget(pg("a")) },
		},
		{
			name:    "a view that went and came back between the ticks",
			arrange: func(t *Table) { view(t, "a") },
			between: func(t *Table) { t.ViewGone("page-a"); view(t, "a") },
		},
		{
			name:    "a disagreement gone by the next tick",
			arrange: func(t *Table) { view(t, "a") },
			between: func(t *Table) { t.ViewGone("page-a") },
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			tab := table(&counts{})
			tt.arrange(tab)
			tab.Tick()
			if tt.between != nil {
				tt.between(tab)
			}

			// Act
			var began []Cause
			for _, d := range tab.Tick().Began {
				began = append(began, d.Cause)
			}

			// Assert
			if !slices.Equal(began, tt.want) {
				t.Fatalf("began %v, want %v", began, tt.want)
			}
		})
	}
}

func TestABeganDisagreementNamesItsPagesAndBothSets(t *testing.T) {
	// Arrange
	tab := table(&counts{})
	tab.Held(pg("c"), LoadShown, NoProcess)
	tab.Held(pg("a"), LoadShown, NoProcess)
	view(tab, "b")
	view(tab, "a")
	tab.Tick()

	// Act
	check := tab.Tick()

	// Assert
	want := []Disagreement{
		{Cause: ViewOnly, Pages: []Page{pg("b")}, Views: []Page{pg("a"), pg("b")}, Emacs: []Page{pg("a"), pg("c")}},
		{Cause: EmacsOnly, Pages: []Page{pg("c")}, Views: []Page{pg("a"), pg("b")}, Emacs: []Page{pg("a"), pg("c")}},
	}
	if len(check.Began) != len(want) {
		t.Fatalf("began %+v, want %+v", check.Began, want)
	}
	for i, d := range check.Began {
		w := want[i]
		if d.Cause != w.Cause || !slices.Equal(d.Pages, w.Pages) || !slices.Equal(d.Views, w.Views) || !slices.Equal(d.Emacs, w.Emacs) {
			t.Fatalf("began %+v, want %+v", check.Began, want)
		}
	}
}

func TestAStandingCauseBeginsOnceAndClearsOnce(t *testing.T) {
	// Arrange
	tab := table(&counts{})
	view(tab, "a")
	tab.Tick()
	began := tab.Tick()

	// Act
	view(tab, "b")
	again := tab.Tick()
	tab.ViewGone("page-a")
	tab.ViewGone("page-b")
	cleared := tab.Tick()
	after := tab.Tick()

	// Assert
	if len(began.Began) != 1 || len(again.Began) != 0 || len(again.Cleared) != 0 {
		t.Fatalf("began %+v, then %+v; want one begin while the cause stands", began, again)
	}
	if !slices.Equal(cleared.Cleared, []Cause{ViewOnly}) || len(after.Cleared) != 0 {
		t.Fatalf("cleared %v, then %v; want view_only cleared once", cleared.Cleared, after.Cleared)
	}
}

func TestRunRecordsEachCauseAtItsBeginAndItsClearing(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	tab := New(&counts{}, log)
	view(tab, "a")
	tab.Tick()
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	clk := clocktest.New(time.Unix(0, 0))
	done := make(chan error, 1)
	go func() { done <- tab.Run(ctx, clk) }()

	// Act: each Fire runs one tick, and the next Asked is the loop back at its
	// wait with that tick done.
	<-clk.Asked
	clk.Fire <- time.Unix(60, 0)
	<-clk.Asked
	tab.ViewGone("page-a")
	clk.Fire <- time.Unix(120, 0)
	<-clk.Asked
	cancel()
	<-done

	// Assert
	warn, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "warn", Operation: op})
	if !ok || warn.Context["cause"] != string(ViewOnly) || !slices.Equal(warn.Context["pages"].([]string), []string{"a"}) {
		t.Fatalf("warn = %+v, found %v; want view_only naming a", warn, ok)
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: op, Message: "the page views and Emacs's report agree again"}); !ok {
		t.Fatalf("records = %+v, want the clearing at INFO", log.Records())
	}
}

func TestAnUndeclaredLoadReasonPanics(t *testing.T) {
	// Arrange
	tab := table(&counts{})
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("an undeclared load reason did not panic")
		}
	}()

	// Act
	tab.Loaded(pg("a"), "whim", NoProcess)
}

func TestATableWithoutItsCollaboratorsPanics(t *testing.T) {
	tests := []struct {
		name string
		make func()
	}{
		{name: "no telemetry", make: func() { New(nil, dlog.NewTestLogger()) }},
		{name: "no logger", make: func() { New(&counts{}, nil) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			defer func() {
				// Assert
				if recover() == nil {
					t.Fatal("New did not panic")
				}
			}()

			// Act
			tt.make()
		})
	}
}

// on answers WS's page as EDITOR holds it.
func on(editor Editor, ws ids.WorkspaceID) Page { return Page{Editor: editor, Workspace: ws} }

func TestOneEditorsReportNeverChangesAnothersPage(t *testing.T) {
	tests := []struct {
		name string
		act  func(*Table)
	}{
		{name: "the other editor restates it holds no page of the workspace", act: func(t *Table) { t.Forget(on("second", "a")) }},
		{name: "the other editor unloads its own page of the workspace", act: func(t *Table) {
			t.Loaded(on("second", "a"), LoadShown, NoProcess)
			t.Unloaded(on("second", "a"), UnloadReleased)
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			tab := table(&counts{})
			tab.Held(on("main", "a"), LoadSlot, ProcessOf(41))
			tab.ViewAttached("page-a", on("main", "a"))
			tab.Tick()

			// Act
			tt.act(tab)

			// Assert
			if got := tab.Reported(); got["a"] != LoadSlot {
				t.Fatalf("reported = %v, want a still held for slot", got)
			}
			if pid, ok := tab.ProcessOf("a"); !ok || pid != 41 {
				t.Fatalf("ProcessOf(a) = %d, %v; want 41", pid, ok)
			}
			if began := tab.Tick().Began; len(began) != 0 {
				t.Fatalf("began %+v, want no disagreement", began)
			}
		})
	}
}

func TestAViewIsComparedWithItsOwnEditorsReport(t *testing.T) {
	tests := []struct {
		name string
		// report is the page the report names; the view is main's page of a.
		report Page
		want   []Cause
	}{
		{name: "its own editor reports the page", report: on("main", "a")},
		{name: "only another editor reports a page of the workspace", report: on("second", "a"), want: []Cause{ViewOnly, EmacsOnly}},
		{name: "an editor of an older build reports a page of the workspace", report: on(UnnamedEditor, "a")},
		{name: "an editor of an older build reports a page of another workspace", report: on(UnnamedEditor, "b"), want: []Cause{ViewOnly, EmacsOnly}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			tab := table(&counts{})
			tab.ViewAttached("page-a", on("main", "a"))
			tab.Held(tt.report, LoadShown, NoProcess)
			tab.Tick()

			// Act
			var began []Cause
			for _, d := range tab.Tick().Began {
				began = append(began, d.Cause)
			}

			// Assert
			if !slices.Equal(began, tt.want) {
				t.Fatalf("began %v, want %v", began, tt.want)
			}
		})
	}
}

func TestAWorkspaceTwoEditorsHoldIsAnsweredOnce(t *testing.T) {
	// Arrange
	tab := table(&counts{})
	tab.ViewAttached("page-1", on("main", "a"))
	tab.ViewAttached("page-2", on("second", "a"))
	tab.Held(on("second", "a"), LoadAllocated, ProcessOf(57))

	// Act
	snapshot, reported := tab.Snapshot(), tab.Reported()
	pid, ok := tab.ProcessOf("a")

	// Assert
	if len(snapshot) != 1 || snapshot["a"] != LoadAllocated {
		t.Fatalf("snapshot = %v, want a once, for the reason the reporting editor gave", snapshot)
	}
	if len(reported) != 1 || reported["a"] != LoadAllocated || !ok || pid != 57 {
		t.Fatalf("reported = %v, process %d %v; want a for allocated in 57", reported, pid, ok)
	}
}

func TestEachEditorsProcessIsNamedAndTheFirstEditorAnswersForItsWorkspace(t *testing.T) {
	// Arrange
	tab := table(&counts{})
	tab.Held(on("main", "a"), LoadShown, ProcessOf(41))
	tab.Held(on("second", "a"), LoadShown, ProcessOf(57))

	// Act
	processes := tab.Processes()
	pid, ok := tab.ProcessOf("a")

	// Assert
	if len(processes) != 2 || processes[41] != "a" || processes[57] != "a" {
		t.Fatalf("processes = %v, want both editors' views of a", processes)
	}
	if !ok || pid != 41 {
		t.Fatalf("ProcessOf(a) = %d, %v; want main's 41", pid, ok)
	}
}

func TestAPageIsNamedByItsWorkspaceAndItsEditor(t *testing.T) {
	tests := []struct {
		name string
		page Page
		want string
	}{
		{name: "an editor of an older build", page: on(UnnamedEditor, "a"), want: "a"},
		{name: "a named editor", page: on("emacs-1-x", "a"), want: "a@emacs-1-x"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := tt.page.String()

			// Assert
			if got != tt.want {
				t.Fatalf("String() = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestAViewLoadedBeforeItsURLNamedAnEditorIsComparedByWorkspace(t *testing.T) {
	tests := []struct {
		name string
		// views and reports are the pages each party holds.
		views   []Page
		reports []Page
		want    []Cause
	}{
		{name: "an unnamed view and the same page reported by a named editor agree", views: []Page{pg("a")}, reports: []Page{on("main", "a")}},
		{name: "an unnamed view and two editors' reports of the workspace agree", views: []Page{pg("a")}, reports: []Page{on("main", "a"), on("second", "a")}},
		{name: "an unnamed view whose workspace no editor reports disagrees", views: []Page{pg("a")}, reports: []Page{on("main", "b")}, want: []Cause{ViewOnly, EmacsOnly}},
		{name: "a report whose workspace has no view disagrees", views: nil, reports: []Page{on("main", "a")}, want: []Cause{EmacsOnly}},
		{name: "an unnamed view with no report disagrees", views: []Page{pg("a")}, want: []Cause{ViewOnly}},
		{name: "a named view of another editor than the report still disagrees", views: []Page{on("second", "a")}, reports: []Page{on("main", "a")}, want: []Cause{ViewOnly, EmacsOnly}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			tab := table(&counts{})
			for i, v := range tt.views {
				tab.ViewAttached(fmt.Sprintf("page-%d", i), v)
			}
			for _, r := range tt.reports {
				tab.Held(r, LoadShown, NoProcess)
			}
			tab.Tick()

			// Act
			var began []Cause
			for _, d := range tab.Tick().Began {
				began = append(began, d.Cause)
			}

			// Assert
			if !slices.Equal(began, tt.want) {
				t.Fatalf("began %v, want %v", began, tt.want)
			}
		})
	}
}

func TestAViewLoadedBeforeTheDeployIsLabelledWithItsEditorsReason(t *testing.T) {
	// Arrange
	tab := table(&counts{})
	view(tab, "a")

	// Act
	tab.Held(on("emacs-1-x", "a"), LoadSlot, NoProcess)

	// Assert
	if got := tab.Snapshot(); len(got) != 1 || got["a"] != LoadSlot {
		t.Fatalf("snapshot = %v, want a for slot", got)
	}
}

func TestACounterpartIsThePageItselfOrOneOfItsWorkspaceWhenEitherNamesNoEditor(t *testing.T) {
	tests := []struct {
		name   string
		page   Page
		other  []Page
		want   Page
		wantOK bool
	}{
		{name: "the page itself", page: on("main", "a"), other: []Page{on(UnnamedEditor, "a"), on("main", "a")}, want: on("main", "a"), wantOK: true},
		{name: "an unnamed page matches the first named page of its workspace", page: pg("a"), other: []Page{on("second", "a"), on("main", "a"), on("main", "b")}, want: on("main", "a"), wantOK: true},
		{name: "a named page matches an unnamed page of its workspace", page: on("main", "a"), other: []Page{pg("a")}, want: pg("a"), wantOK: true},
		{name: "a named page never matches another editor's", page: on("main", "a"), other: []Page{on("second", "a")}},
		{name: "an unnamed page never matches another workspace's", page: pg("a"), other: []Page{on("main", "b"), pg("b")}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			other := map[Page]Page{}
			for _, p := range tt.other {
				other[p] = p
			}

			// Act
			got, ok := counterpart(tt.page, other)

			// Assert
			if ok != tt.wantOK || got != tt.want {
				t.Fatalf("counterpart(%s) = %s, %v; want %s, %v", tt.page, got, ok, tt.want, tt.wantOK)
			}
		})
	}
}

func TestTheSnapshotWhileQuietIsEmacssReport(t *testing.T) {
	tests := []struct {
		name  string
		moves []bool
		want  map[ids.WorkspaceID]LoadReason
	}{
		{name: "while the quiet state stands", moves: []bool{true}, want: map[ids.WorkspaceID]LoadReason{"suspended": LoadAllocated}},
		{name: "once it ended", moves: []bool{true, false}, want: map[ids.WorkspaceID]LoadReason{"view-only": LoadUnreported}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			gate := viewquiet.New(nil)
			tab := New(&counts{}, dlog.NewTestLogger(), WithQuiet(gate))
			tab.Held(pg("suspended"), LoadAllocated, NoProcess)
			view(tab, "view-only")

			// Act
			for _, quiet := range tt.moves {
				gate.Set(quiet)
			}

			// Assert
			if got := tab.Snapshot(); !maps.Equal(got, tt.want) {
				t.Fatalf("snapshot = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestADisagreementIsConfirmedOnlyByTwoTicksOfOneWakingSpan(t *testing.T) {
	tick := func(tab *Table, _ *viewquiet.Gate) { tab.Tick() }
	enter := func(_ *Table, g *viewquiet.Gate) { g.Set(true) }
	leave := func(_ *Table, g *viewquiet.Gate) { g.Set(false) }
	reattach := func(tab *Table, _ *viewquiet.Gate) { view(tab, "a") }
	type step = func(*Table, *viewquiet.Gate)
	tests := []struct {
		name  string
		steps []step
		want  []Cause
	}{
		{name: "ticks while quiet", steps: []step{enter, tick, tick}},
		{name: "a tick before the quiet state and one after it", steps: []step{tick, enter, leave}},
		{name: "ticks while quiet and one after it", steps: []step{enter, tick, tick, leave}},
		{name: "a page that attaches again once the lid opens", steps: []step{enter, tick, leave, tick, reattach}},
		{name: "a page still without its view two ticks after the lid opened", steps: []step{enter, tick, leave, tick}, want: []Cause{EmacsOnly}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			gate := viewquiet.New(nil)
			tab := New(&counts{}, dlog.NewTestLogger(), WithQuiet(gate))
			tab.Held(pg("a"), LoadShown, NoProcess)
			for _, s := range tt.steps {
				s(tab, gate)
			}

			// Act
			var began []Cause
			for _, d := range tab.Tick().Began {
				began = append(began, d.Cause)
			}

			// Assert
			if !slices.Equal(began, tt.want) {
				t.Fatalf("began %v, want %v", began, tt.want)
			}
		})
	}
}

func TestAStandingCauseWaitsOutTheQuietStateToClear(t *testing.T) {
	// Arrange
	gate := viewquiet.New(nil)
	tab := New(&counts{}, dlog.NewTestLogger(), WithQuiet(gate))
	tab.Held(pg("a"), LoadShown, NoProcess)
	tab.Tick()
	tab.Tick()
	gate.Set(true)
	view(tab, "a")

	// Act
	quiet := tab.Tick()
	gate.Set(false)
	waking := tab.Tick()

	// Assert
	if len(quiet.Cleared) != 0 || !slices.Equal(waking.Cleared, []Cause{EmacsOnly}) {
		t.Fatalf("cleared %v while quiet, then %v; want emacs_only cleared by the waking tick alone", quiet.Cleared, waking.Cleared)
	}
}

func TestEachQuietMoveIsRecordedWithWhatEachPartyHolds(t *testing.T) {
	tests := []struct {
		name    string
		moves   []bool
		message string
	}{
		{name: "it began", moves: []bool{true}, message: "the lid-closed quiet state began; the count follows Emacs's report and nothing is compared"},
		{name: "it ended", moves: []bool{true, false}, message: "the lid-closed quiet state ended; the count follows the page views and they are compared again"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			gate := viewquiet.New(nil)
			tab := New(&counts{}, log, WithQuiet(gate))
			tab.Held(pg("a"), LoadShown, NoProcess)

			// Act
			for _, quiet := range tt.moves {
				gate.Set(quiet)
			}

			// Assert
			rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: op, Message: tt.message})
			if !ok || rec.Context["page_views"] != 0 || rec.Context["emacs_pages"] != 1 {
				t.Fatalf("record = %+v, found %v; want no page view and one Emacs page", rec, ok)
			}
		})
	}
}

// daemonsRead scripts what each reading of the other running daemons answers,
// in order.
type daemonsRead struct {
	others []string
	err    error
}

// runReadings runs a table that a page view alone stands in, recording on LOG,
// for one tick per reading after the first, which Run takes as it starts.
func runReadings(t *testing.T, log *dlog.TestLogger, readings []daemonsRead) {
	t.Helper()
	next := 0
	tab := New(&counts{}, log, WithOtherDaemons(func() ([]string, error) {
		r := readings[next]
		next++
		return r.others, r.err
	}))
	view(tab, "a")
	ctx, cancel := context.WithCancel(context.Background())
	defer cancel()
	clk := clocktest.New(time.Unix(0, 0))
	done := make(chan error, 1)
	go func() { done <- tab.Run(ctx, clk) }()
	<-clk.Asked
	for i := range readings[1:] {
		clk.Fire <- time.Unix(int64(60*(i+1)), 0)
		<-clk.Asked
	}
	cancel()
	<-done
}

func TestADisagreementIsConfirmedOnlyByTwoTicksWithNoOtherDaemonRunning(t *testing.T) {
	alone := daemonsRead{}
	split := daemonsRead{others: []string{"elder"}}
	failed := daemonsRead{err: errors.New("sealed lock")}
	tests := []struct {
		name     string
		readings []daemonsRead
		want     bool
	}{
		{name: "the only daemon", readings: []daemonsRead{alone, alone, alone}, want: true},
		{name: "another daemon runs throughout", readings: []daemonsRead{split, split, split, split}},
		{name: "one tick after the other daemon ended", readings: []daemonsRead{split, split, alone}},
		{name: "two ticks after the other daemon ended", readings: []daemonsRead{split, split, alone, alone}, want: true},
		{name: "another daemon starts between the two ticks", readings: []daemonsRead{alone, alone, split, alone}},
		{name: "a failed reading between the two ticks", readings: []daemonsRead{alone, alone, failed, alone}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()

			// Act
			runReadings(t, log, tt.readings)

			// Assert
			if _, warned := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "warn", Operation: op}); warned != tt.want {
				t.Fatalf("warned = %v, want %v; records %+v", warned, tt.want, log.Records())
			}
		})
	}
}

func TestEachReadingOfTheOtherDaemonsThatMattersIsRecorded(t *testing.T) {
	split := daemonsRead{others: []string{"elder"}}
	tests := []struct {
		name     string
		readings []daemonsRead
		level    string
		message  string
		others   []string
		cause    any
	}{
		{name: "another daemon runs", readings: []daemonsRead{split}, level: "info", others: []string{"elder"},
			message: "another daemon of this state root runs; the page views and Emacs's report may stand on different daemons, so nothing is compared"},
		{name: "the other daemon ended", readings: []daemonsRead{split, {}}, level: "info",
			message: "no other daemon of this state root runs any more; the page views and Emacs's report are compared again"},
		{name: "the reading failed", readings: []daemonsRead{{err: errors.New("sealed lock")}}, level: "error", cause: "sealed lock",
			message: "could not read which other daemons run; the page views and Emacs's report are not compared this tick"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()

			// Act
			runReadings(t, log, tt.readings)

			// Assert
			rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: tt.level, Operation: op, Message: tt.message})
			if !ok {
				t.Fatalf("records = %+v, want %q", log.Records(), tt.message)
			}
			if others, _ := rec.Context["other_daemons"].([]string); !slices.Equal(others, tt.others) || rec.Context["cause"] != tt.cause || rec.Context["page_views"] != 1 {
				t.Fatalf("context = %+v, want others %v, cause %v and one page view", rec.Context, tt.others, tt.cause)
			}
		})
	}
}

func TestAStandingCauseWaitsForTheOtherDaemonsEndToClear(t *testing.T) {
	// Arrange
	running := []string(nil)
	tab := New(&counts{}, dlog.NewTestLogger(), WithOtherDaemons(func() ([]string, error) { return running, nil }))
	view(tab, "a")
	tab.Tick()
	tab.Tick()
	running = []string{"successor"}
	tab.readOtherDaemons()
	tab.ViewGone("page-a")

	// Act
	split := tab.Tick()
	running = nil
	tab.readOtherDaemons()
	alone := tab.Tick()

	// Assert
	if len(split.Cleared) != 0 || !slices.Equal(alone.Cleared, []Cause{ViewOnly}) {
		t.Fatalf("cleared %v beside another daemon, then %v; want view_only cleared only once alone", split.Cleared, alone.Cleared)
	}
}
