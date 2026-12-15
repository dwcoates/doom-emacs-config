package pageheld

import (
	"context"
	"slices"
	"testing"
	"time"

	"agent-repld/internal/clock/clocktest"
	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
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

// view attaches a page view of WS, its page stream named after it.
func view(t *Table, ws ids.WorkspaceID) { t.ViewAttached("page-"+string(ws), ws) }

func TestALoadIsHeldAndCounted(t *testing.T) {
	// Arrange
	c := &counts{}
	tab := table(c)

	// Act
	tab.Loaded("a", LoadAllocated, NoProcess)

	// Assert
	if got := tab.Reported(); len(got) != 1 || got["a"] != LoadAllocated || len(c.loads) != 1 || c.loads[0] != LoadAllocated {
		t.Fatalf("pages %v, loads %v; want a held for allocated, counted once", got, c.loads)
	}
}

func TestAnUnloadDropsThePageAndIsCounted(t *testing.T) {
	// Arrange
	c := &counts{}
	tab := table(c)
	tab.Loaded("a", LoadShown, ProcessOf(41))

	// Act
	tab.Unloaded("a", UnloadDeallocated)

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
	tab.Held("a", LoadSlot, NoProcess)
	tab.Held("b", LoadShown, NoProcess)
	tab.Forget("b")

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
		{name: "a load naming its process", act: func(t *Table) { t.Loaded("a", LoadShown, ProcessOf(41)) }, want: map[int]ids.WorkspaceID{41: "a"}},
		{name: "a load whose view has no process yet", act: func(t *Table) { t.Loaded("a", LoadShown, NoProcess) }, want: map[int]ids.WorkspaceID{}},
		{name: "a restatement naming the view's new process", act: func(t *Table) {
			t.Loaded("a", LoadShown, ProcessOf(41))
			t.Held("a", LoadShown, ProcessOf(57))
		}, want: map[int]ids.WorkspaceID{57: "a"}},
		{name: "the page forgotten", act: func(t *Table) {
			t.Loaded("a", LoadShown, ProcessOf(41))
			t.Forget("a")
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
			tab.Held("a", LoadSlot, NoProcess)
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
	tab.Held("a", LoadAllocated, NoProcess)
	tab.Held("emacs-only", LoadShown, NoProcess)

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
				tab.ViewAttached(string(rune('p'+i)), "a")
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
		{name: "a stream naming no page", act: func(t *Table) { t.ViewAttached("", "a") }},
		{name: "a stream naming no workspace", act: func(t *Table) { t.ViewAttached("p", "") }},
		{name: "one stream attached twice", act: func(t *Table) { t.ViewAttached("p", "a"); t.ViewAttached("p", "a") }},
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
			arrange: func(t *Table) { t.Held("a", LoadShown, NoProcess) },
			want:    []Cause{EmacsOnly},
		},
		{
			name:    "both ways at once",
			arrange: func(t *Table) { view(t, "a"); t.Held("e", LoadShown, NoProcess) },
			want:    []Cause{ViewOnly, EmacsOnly},
		},
		{
			name:    "Emacs's report of another workspace between the ticks",
			arrange: func(t *Table) { view(t, "a") },
			between: func(t *Table) { t.Loaded("b", LoadShown, NoProcess); t.Unloaded("b", UnloadReleased) },
			want:    []Cause{ViewOnly},
		},
		{
			name:    "Emacs's report of the workspace between the ticks: a report in flight",
			arrange: func(t *Table) { view(t, "a") },
			between: func(t *Table) { t.Forget("a") },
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

func TestABeganDisagreementNamesItsWorkspacesAndBothSets(t *testing.T) {
	// Arrange
	tab := table(&counts{})
	tab.Held("c", LoadShown, NoProcess)
	tab.Held("a", LoadShown, NoProcess)
	view(tab, "b")
	view(tab, "a")
	tab.Tick()

	// Act
	check := tab.Tick()

	// Assert
	want := []Disagreement{
		{Cause: ViewOnly, Workspaces: []ids.WorkspaceID{"b"}, Views: []ids.WorkspaceID{"a", "b"}, Emacs: []ids.WorkspaceID{"a", "c"}},
		{Cause: EmacsOnly, Workspaces: []ids.WorkspaceID{"c"}, Views: []ids.WorkspaceID{"a", "b"}, Emacs: []ids.WorkspaceID{"a", "c"}},
	}
	if len(check.Began) != len(want) {
		t.Fatalf("began %+v, want %+v", check.Began, want)
	}
	for i, d := range check.Began {
		w := want[i]
		if d.Cause != w.Cause || !slices.Equal(d.Workspaces, w.Workspaces) || !slices.Equal(d.Views, w.Views) || !slices.Equal(d.Emacs, w.Emacs) {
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
	if !ok || warn.Context["cause"] != string(ViewOnly) || !slices.Equal(warn.Context["workspaces"].([]string), []string{"a"}) {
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
	tab.Loaded("a", "whim", NoProcess)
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
