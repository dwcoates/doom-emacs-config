package children

import (
	"slices"
	"testing"
	"time"

	frontendv1 "agentrepl/proto/frontend/v1"

	"google.golang.org/protobuf/encoding/prototext"
	"google.golang.org/protobuf/proto"

	"agent-repld/internal/dlog"
	"agent-repld/internal/feedid"
	"agent-repld/internal/ids"
	"agent-repld/internal/resolve/footer"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/resolve/topbar"
	"agent-repld/internal/wsm"
)

const (
	parent = ids.WorkspaceID("ws-parent")
	childA = ids.WorkspaceID("ws-a")
	childB = ids.WorkspaceID("ws-b")
)

var epoch = time.Unix(1_800_000_000, 0)

type upsert struct {
	ws  ids.WorkspaceID
	row *frontendv1.FeedRow
	at  time.Time
}

type fakeFeed struct{ upserts []upsert }

func (f *fakeFeed) UpsertDurableAt(ws ids.WorkspaceID, _ feedid.Feed, row *frontendv1.FeedRow, at time.Time) {
	f.upserts = append(f.upserts, upsert{ws: ws, row: row, at: at})
}

// bubble is the last bubble drawn for CHILD, nil when none was.
func (f *fakeFeed) bubble(child ids.WorkspaceID) *frontendv1.FeedChild {
	want := Row(parent, child, nil).GetId().GetValue()
	for i := len(f.upserts) - 1; i >= 0; i-- {
		if f.upserts[i].row.GetId().GetValue() == want {
			return f.upserts[i].row.GetChild()
		}
	}
	return nil
}

type fakeFooter struct{ sets [][]footer.OpenChild }

func (f *fakeFooter) SetOpenChildren(_ ids.WorkspaceID, children []footer.OpenChild) {
	f.sets = append(f.sets, children)
}

func (f *fakeFooter) last() []footer.OpenChild {
	if len(f.sets) == 0 {
		return nil
	}
	return f.sets[len(f.sets)-1]
}

type fakeTopbar struct{ sets [][]topbar.ClosedChild }

func (f *fakeTopbar) SetClosedChildren(_ ids.WorkspaceID, children []topbar.ClosedChild) {
	f.sets = append(f.sets, children)
}

func (f *fakeTopbar) last() []topbar.ClosedChild {
	if len(f.sets) == 0 {
		return nil
	}
	return f.sets[len(f.sets)-1]
}

type fixture struct {
	t      *Tracker
	feed   *fakeFeed
	footer *fakeFooter
	topbar *fakeTopbar
	log    *dlog.TestLogger
	now    time.Time
}

func newFixture() *fixture {
	f := &fixture{feed: &fakeFeed{}, footer: &fakeFooter{}, topbar: &fakeTopbar{}, log: dlog.NewTestLogger(), now: epoch.Add(time.Hour)}
	f.t = New(Deps{Feed: f.feed, Footer: f.footer, Topbar: f.topbar,
		Now: func() time.Time { return f.now }, Log: f.log})
	return f
}

// child is an open child of the parent named NAME, created AFTER the epoch.
func child(id ids.WorkspaceID, name string, after time.Duration) wsm.Workspace {
	p := parent
	return wsm.Workspace{ID: id, Name: name, Parent: &p, Repo: "repo-1", CreatedAt: epoch.Add(after)}
}

func registry(workspaces ...wsm.Workspace) sidebar.Registry {
	return sidebar.Registry{Workspaces: append([]wsm.Workspace{{ID: parent, Name: "parent", Repo: "repo-1"}}, workspaces...),
		Repositories: []wsm.Repository{{ID: "repo-1", Name: "doom", Dir: "/home/u/.config/doom"}}}
}

// closedRegistry is registry with the parent closed.
func closedRegistry(workspaces ...wsm.Workspace) sidebar.Registry {
	reg := registry(workspaces...)
	reg.Workspaces[0].Closed = true
	return reg
}

// closedAndOpenChildren are an abandoned child and a working one.
func closedAndOpenChildren() []wsm.Workspace {
	abandoned := child(childA, "abandoned", 0)
	abandoned.Closed, abandoned.Closure = true, &wsm.Closure{At: epoch.Add(time.Hour)}
	return []wsm.Workspace{abandoned, child(childB, "working", time.Minute)}
}

// handed is how many bubbles, footer lists and menus F was handed.
func (f *fixture) handed() [3]int {
	return [3]int{len(f.feed.upserts), len(f.footer.sets), len(f.topbar.sets)}
}

func names(open []footer.OpenChild) []string {
	var out []string
	for _, c := range open {
		out = append(out, c.Name)
	}
	return out
}

func TestAnOpenChildsBubbleIsDrawnInItsParentsFeed(t *testing.T) {
	// Arrange
	f := newFixture()

	// Act
	f.t.SetRegistry(registry(child(childA, "fix-a", time.Minute)))
	f.t.SetMark(childA, sidebar.Mark{Arm: "thinking", Tone: "red"})
	f.t.SetSummary(childA, wsm.WorkspaceSummary{Short: "Fix the a", Long: "It fixes a. It pins b."})

	// Assert
	b := f.feed.bubble(childA)
	if f.feed.upserts[0].ws != parent || b == nil {
		t.Fatalf("upserts = %+v, want the bubble in the parent's feed", f.feed.upserts)
	}
	head := b.GetHead()
	if head.GetName().GetText() != "fix-a" || head.GetName().GetSelect().GetTarget().GetId() != string(childA) ||
		head.GetTarget().GetText() != "main (doom)" || head.GetStanding().GetOpen() == nil ||
		head.GetRuntime().GetStartedAtMs() != epoch.Add(time.Minute).UnixMilli() || head.GetRuntime().EndedAtMs != nil {
		t.Fatalf("head = %v, want the open child's head", head)
	}
	if head.GetMark().GetArm().GetName() != "thinking" || b.GetSummary().GetShortSummary().GetText() != "Fix the a" ||
		b.GetSummary().GetLongSummary().GetMarkdown() == "" {
		t.Fatalf("bubble = %v, want its thinking mark and both summaries", b)
	}
}

// THE BUBBLE'S MARK IS THE ROW'S MARK: every fact the sidebar draws the
// child's status mark from rides the head, and nothing else.
func TestAChildsMarkCarriesItsRowsMarkFacts(t *testing.T) {
	tests := []struct {
		name string
		mark sidebar.Mark
		want string
	}{
		{name: "a bare arm", mark: sidebar.Mark{Arm: "ready", Tone: "green"}, want: `arm:{name:"ready"}`},
		{name: "a one-shot", mark: sidebar.Mark{Arm: "thinking", Tone: "red", OneShot: true}, want: `arm:{name:"thinking"} one_shot:{}`},
		{name: "a merge turn", mark: sidebar.Mark{Arm: "thinking", Tone: "red", MergeTurn: true}, want: `arm:{name:"thinking"} merge_turn:{}`},
		{name: "a paused merge", mark: sidebar.Mark{Arm: "merge_queued", Tone: "purple", MergePaused: true}, want: `arm:{name:"merge_queued"} merge_paused:{}`},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			f.t.SetRegistry(registry(child(childA, "fix-a", time.Minute)))

			// Act
			f.t.SetMark(childA, tt.mark)

			// Assert
			want := &frontendv1.FeedChildMark{}
			if err := prototext.Unmarshal([]byte(tt.want), want); err != nil {
				t.Fatal(err)
			}
			if got := f.feed.bubble(childA).GetHead().GetMark(); !proto.Equal(got, want) {
				t.Fatalf("mark = %v, want %v", got, want)
			}
		})
	}
}

func TestAnUnchangedBubbleIsNotDrawnAgain(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
	f.t.SetMark(childA, sidebar.Mark{Arm: "thinking", Tone: "red"})
	drawn := len(f.feed.upserts)

	// Act
	f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
	f.t.SetMark(childA, sidebar.Mark{Arm: "thinking", Tone: "red"})

	// Assert
	if len(f.feed.upserts) != drawn {
		t.Fatalf("upserts = %d, want %d: nothing changed", len(f.feed.upserts), drawn)
	}
}

func TestAChildsStandingFollowsItsArmAndItsRecord(t *testing.T) {
	merged := epoch.Add(2 * time.Hour)
	tests := []struct {
		name     string
		record   func(ws *wsm.Workspace)
		arm      string
		want     string
		wantMark bool
	}{
		{name: "an open child", arm: "ready", want: "open", wantMark: true},
		{name: "a child waiting in its queue", arm: "merge_queued", want: "waiting", wantMark: true},
		{name: "a child being merged", arm: "merging", want: "merging", wantMark: true},
		{name: "a backlogged child", arm: "ready", record: func(ws *wsm.Workspace) { ws.Backlogged = true }, want: "open"},
		{name: "a landed child", arm: "merged", record: func(ws *wsm.Workspace) { ws.Closed, ws.MergedAt = true, &merged }, want: "merged"},
		{name: "a child closed without landing", arm: "ready", record: func(ws *wsm.Workspace) {
			ws.Closed, ws.Closure = true, &wsm.Closure{At: merged}
		}, want: "closed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			c := child(childA, "fix-a", 0)
			if tt.record != nil {
				tt.record(&c)
			}

			// Act
			f.t.SetMark(childA, sidebar.Mark{Arm: tt.arm, Tone: "purple"})
			f.t.SetRegistry(registry(c))

			// Assert
			s := f.feed.bubble(childA).GetHead().GetStanding()
			got := map[bool]string{true: "open"}[s.GetOpen() != nil]
			switch {
			case s.GetMerging().GetWaiting() != nil:
				got = "waiting"
			case s.GetMerging().GetMerging() != nil:
				got = "merging"
			case s.GetMerged() != nil:
				got = "merged"
			case s.GetClosed() != nil:
				got = "closed"
			}
			mark := f.feed.bubble(childA).GetHead().GetMark()
			if got != tt.want || (mark != nil) != tt.wantMark {
				t.Fatalf("standing = %v mark %v, want %s with mark %v", s, mark, tt.want, tt.wantMark)
			}
		})
	}
}

func TestARemovedChildKeepsItsBubbleWithNoDoorAndLeavesBothLists(t *testing.T) {
	// Arrange
	f := newFixture()
	merged := epoch.Add(30 * time.Minute)
	landed := child(childA, "fix-a", 0)
	landed.Closed, landed.MergedAt = true, &merged
	f.t.SetRegistry(registry(landed))

	// Act: the registry stops carrying it.
	f.t.SetRegistry(registry())

	// Assert
	b := f.feed.bubble(childA)
	if b.GetHead().GetName().GetSelect() != nil || b.GetHead().GetStanding().GetRemoved().GetRemovedAtMs() != f.now.UnixMilli() {
		t.Fatalf("bubble = %v, want removed at now with no door", b)
	}
	if len(f.topbar.last()) != 0 || len(f.footer.last()) != 0 {
		t.Fatalf("menu %v, footer %v; want the removed child in neither", f.topbar.last(), f.footer.last())
	}
}

func TestEachChildIsInExactlyOneOfTheFooterAndTheMenu(t *testing.T) {
	// Arrange
	f := newFixture()
	early, late := epoch.Add(time.Hour), epoch.Add(2*time.Hour)
	mergedChild := child(childA, "landed", 0)
	mergedChild.Closed, mergedChild.MergedAt = true, &early
	closedChild := child(childB, "abandoned", time.Minute)
	closedChild.Closed, closedChild.Closure = true, &wsm.Closure{At: late}
	reopened := child("ws-c", "reopened", 2*time.Minute)
	reopened.MergedAt = &early
	open := child("ws-d", "working", 3*time.Minute)

	// Act
	f.t.SetMark("ws-c", sidebar.Mark{Arm: "ready", Tone: "turquoise"})
	f.t.SetRegistry(registry(open, mergedChild, closedChild, reopened))
	f.t.SetMark("ws-d", sidebar.Mark{Arm: "permission", Tone: "green"})

	// Assert: open children oldest first, a reopened merged one included;
	// the rest most recently ended first.
	if got := names(f.footer.last()); !slices.Equal(got, []string{"reopened", "working"}) {
		t.Fatalf("footer = %v, want the reopened and the working child", got)
	}
	if w := f.footer.last()[1]; !w.WaitingOnUser || w.Status != "permission" || w.Tone != "green" {
		t.Fatalf("working child = %+v, want it waiting on the user, green", w)
	}
	menu := f.topbar.last()
	if len(menu) != 2 || menu[0].Name != "abandoned" || menu[0].Merged || menu[1].Name != "landed" || !menu[1].Merged {
		t.Fatalf("menu = %+v, want abandoned then landed", menu)
	}
}

func TestAChildRetargetedAwayRedrawsItsOldParent(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetMark(childA, sidebar.Mark{Arm: "thinking", Tone: "red"})
	f.t.SetRegistry(registry(child(childA, "fix-a", 0)))

	// Act: it is no longer the parent's child.
	moved := child(childA, "fix-a", 0)
	moved.Parent = nil
	f.t.SetRegistry(registry(moved))

	// Assert
	if got := f.footer.last(); len(got) != 0 {
		t.Fatalf("footer = %v, want the old parent's list emptied", got)
	}
}

func TestATargetIsTheWorkspaceTheChildLandsInto(t *testing.T) {
	tests := []struct {
		name string
		reg  func() sidebar.Registry
		want string
	}{
		{name: "a child landing into another workspace", reg: func() sidebar.Registry {
			into := ids.WorkspaceID("ws-into")
			c := child(childA, "fix-a", 0)
			c.LandsInto = &into
			return registry(c, wsm.Workspace{ID: into, Name: "feature-into", Dir: "/home/u/wt/into"})
		}, want: "feature-into"},
		{name: "a child landing into the main branch names the main workspace", reg: func() sidebar.Registry {
			return registry(child(childA, "fix-a", 0))
		}, want: "main (doom)"},
		{name: "a child whose repository is unknown draws no arrow", reg: func() sidebar.Registry {
			reg := registry(child(childA, "fix-a", 0))
			reg.Repositories = nil
			return reg
		}},
		{name: "a child whose landing target is unknown draws no arrow", reg: func() sidebar.Registry {
			into := ids.WorkspaceID("ws-gone")
			c := child(childA, "fix-a", 0)
			c.LandsInto = &into
			return registry(c)
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()

			// Act
			f.t.SetRegistry(tt.reg())

			// Assert
			head := f.feed.bubble(childA).GetHead()
			if (head.GetTarget() != nil) != (tt.want != "") || head.GetTarget().GetText() != tt.want {
				t.Fatalf("target = %v, want %q", head.GetTarget(), tt.want)
			}
		})
	}
}

func TestARetractedSummaryLeavesTheBubbleTheHeadAlone(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
	f.t.SetSummary(childA, wsm.WorkspaceSummary{Short: "Fix the a"})

	// Act
	f.t.SetSummary(childA, wsm.WorkspaceSummary{})

	// Assert
	if s := f.feed.bubble(childA).GetSummary(); s != nil {
		t.Fatalf("summary = %v, want none", s)
	}
}

func TestNewRefusesAMissingCollaborator(t *testing.T) {
	defer func() {
		if recover() == nil {
			t.Fatal("New with no collaborators did not panic")
		}
	}()
	New(Deps{})
}

func TestAParentThatIsNotOpenDrawsNothing(t *testing.T) {
	tests := []struct {
		name string
		reg  func() sidebar.Registry
	}{
		{name: "a closed parent with a closed and an open child", reg: func() sidebar.Registry {
			return closedRegistry(closedAndOpenChildren()...)
		}},
		{name: "a parent absent from the registry", reg: func() sidebar.Registry {
			unknown := ids.WorkspaceID("ws-unknown")
			reg := registry(closedAndOpenChildren()...)
			for i := range reg.Workspaces[1:] {
				reg.Workspaces[i+1].Parent = &unknown
			}
			return reg
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()

			// Act
			f.t.SetRegistry(tt.reg())
			f.t.SetMark(childB, sidebar.Mark{Arm: "thinking", Tone: "red"})
			f.t.SetSummary(childB, wsm.WorkspaceSummary{Short: "Work"})

			// Assert
			if got := f.handed(); got != [3]int{} {
				t.Fatalf("handed %v bubbles, footer lists and menus; want none", got)
			}
		})
	}
}

func TestAParentClosedAfterBeingDrawnIsHandedNothingMore(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetRegistry(registry(closedAndOpenChildren()...))
	drawn := f.handed()

	// Act
	f.t.SetRegistry(closedRegistry(closedAndOpenChildren()...))
	f.t.SetMark(childB, sidebar.Mark{Arm: "thinking", Tone: "red"})
	f.t.SetSummary(childB, wsm.WorkspaceSummary{Short: "Work"})

	// Assert
	if got := f.handed(); got != drawn {
		t.Fatalf("handed %v bubbles, footer lists and menus; want %v, nothing after the close", got, drawn)
	}
}

func TestAReopenedParentIsDrawnAfresh(t *testing.T) {
	tests := []struct {
		name  string
		first func() sidebar.Registry
	}{
		{name: "a parent drawn, closed, then reopened", first: func() sidebar.Registry {
			return registry(closedAndOpenChildren()...)
		}},
		{name: "a parent closed from the start, then reopened", first: func() sidebar.Registry {
			return closedRegistry(closedAndOpenChildren()...)
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			f.t.SetMark(childB, sidebar.Mark{Arm: "thinking", Tone: "red"})
			f.t.SetRegistry(tt.first())
			f.t.SetRegistry(closedRegistry(closedAndOpenChildren()...))
			before := f.handed()

			// Act
			f.t.SetRegistry(registry(closedAndOpenChildren()...))

			// Assert
			if got := f.handed(); got != [3]int{before[0] + 2, before[1] + 1, before[2] + 1} {
				t.Fatalf("handed %v bubbles, footer lists and menus, from %v; want both bubbles, the footer list and the menu again", got, before)
			}
			if f.feed.upserts[len(f.feed.upserts)-1].ws != parent || f.feed.bubble(childA) == nil || f.feed.bubble(childB) == nil {
				t.Fatalf("upserts = %+v, want both bubbles in the parent's feed", f.feed.upserts)
			}
			if got := names(f.footer.last()); !slices.Equal(got, []string{"working"}) {
				t.Fatalf("footer = %v, want the working child", got)
			}
			if menu := f.topbar.last(); len(menu) != 1 || menu[0].Name != "abandoned" {
				t.Fatalf("menu = %+v, want the abandoned child", menu)
			}
		})
	}
}

func TestAChildWhoseArmIsUndecidedIsNotListedInTheFooter(t *testing.T) {
	tests := []struct {
		name      string
		children  []wsm.Workspace
		arms      map[ids.WorkspaceID]string
		wantSets  int
		wantNames []string
	}{
		{name: "the only child, with no arm, hands the footer nothing",
			children: []wsm.Workspace{child(childA, "fix-a", 0)}},
		{name: "of two children only the armed one is listed",
			children: []wsm.Workspace{child(childA, "fix-a", 0), child(childB, "fix-b", time.Minute)},
			arms:     map[ids.WorkspaceID]string{childB: "thinking"}, wantSets: 1, wantNames: []string{"fix-b"}},
		{name: "the armed children stay in creation order around an unarmed one",
			children: []wsm.Workspace{child(childA, "fix-a", 0), child(childB, "fix-b", time.Minute), child("ws-c", "fix-c", 2*time.Minute)},
			arms:     map[ids.WorkspaceID]string{childA: "ready", "ws-c": "thinking"}, wantSets: 1, wantNames: []string{"fix-a", "fix-c"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			for ws, name := range tt.arms {
				f.t.SetMark(ws, sidebar.Mark{Arm: name, Tone: "red"})
			}

			// Act
			f.t.SetRegistry(registry(tt.children...))

			// Assert
			if len(f.footer.sets) != tt.wantSets || !slices.Equal(names(f.footer.last()), tt.wantNames) {
				t.Fatalf("footer sets = %+v, want %d set listing %v", f.footer.sets, tt.wantSets, tt.wantNames)
			}
			for _, c := range f.footer.last() {
				if c.Status == "" || c.Tone == "" {
					t.Fatalf("footer child = %+v, want its status word and tone", c)
				}
			}
		})
	}
}

func TestAnArmsArrivalListsTheChildWithItsStatusAndTone(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetRegistry(registry(child(childA, "fix-a", 0)))

	// Act
	f.t.SetMark(childA, sidebar.Mark{Arm: "merge_queued", Tone: "purple"})

	// Assert
	got := f.footer.last()
	if len(f.footer.sets) != 1 || len(got) != 1 || got[0].Name != "fix-a" || got[0].Status != "queued" || got[0].Tone != "purple" {
		t.Fatalf("footer sets = %+v, want one list carrying the child, merge queued and purple", f.footer.sets)
	}
}

func TestAChildWhoseArmNeverChangesIsListedAfterADaemonRestart(t *testing.T) {
	// Arrange: the daemon before the restart listed the child, thinking.
	before := newFixture()
	before.t.SetRegistry(registry(child(childA, "fix-a", 0)))
	before.t.SetMark(childA, sidebar.Mark{Arm: "thinking", Tone: "red"})
	if got := names(before.footer.last()); !slices.Equal(got, []string{"fix-a"}) {
		t.Fatalf("footer before the restart = %v, want fix-a", got)
	}
	after := newFixture()
	after.t.SetRegistry(registry(child(childA, "fix-a", 0)))

	// Act: the restarted sidebar reports the same arm once, as the first
	// arm it decides (sidebar.MarkSink), and never moves it.
	after.t.SetMark(childA, sidebar.Mark{Arm: "thinking", Tone: "red"})

	// Assert.
	got := after.footer.last()
	if len(got) != 1 || got[0].Name != "fix-a" || got[0].Status != "thinking" || got[0].Tone != "red" {
		t.Fatalf("footer after the restart = %+v, want fix-a, thinking and red", after.footer.sets)
	}
}

func TestAWithheldChildIsRecordedAtInfoOncePerWithhold(t *testing.T) {
	const message = "withheld a child from its parent's footer until the sidebar decides its arm"
	tests := []struct {
		name   string
		act    func(f *fixture)
		wantWS []ids.WorkspaceID
	}{
		{name: "a child withheld across several redraws is recorded once",
			act: func(f *fixture) {
				f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
				f.t.SetSummary(childA, wsm.WorkspaceSummary{Short: "a summary"})
				f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
			},
			wantWS: []ids.WorkspaceID{childA}},
		{name: "each withheld child is recorded",
			act: func(f *fixture) {
				f.t.SetRegistry(registry(child(childA, "fix-a", 0), child(childB, "fix-b", time.Minute)))
			},
			wantWS: []ids.WorkspaceID{childA, childB}},
		{name: "a child whose arm is decided is not recorded",
			act: func(f *fixture) {
				f.t.SetMark(childA, sidebar.Mark{Arm: "thinking", Tone: "red"})
				f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
			}},
		{name: "a redraw after the arm arrives records nothing more",
			act: func(f *fixture) {
				f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
				f.t.SetMark(childA, sidebar.Mark{Arm: "thinking", Tone: "red"})
				f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
			},
			wantWS: []ids.WorkspaceID{childA}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()

			// Act
			tt.act(f)

			// Assert
			var got []ids.WorkspaceID
			for _, r := range dlog.FilterRecords(f.log.Records(), dlog.RecordQuery{Operation: op, Message: message}) {
				if r.Level != "info" || r.Context["parent"] != string(parent) {
					t.Fatalf("record = %+v, want an info record naming the parent", r)
				}
				got = append(got, ids.WorkspaceID(r.Context["child"].(string)))
			}
			if !slices.Equal(got, tt.wantWS) {
				t.Fatalf("withheld records name %v, want %v", got, tt.wantWS)
			}
		})
	}
}

func TestAChildWhoseArmIsUndecidedStillHasItsBubbleWithNoMark(t *testing.T) {
	// Arrange
	f := newFixture()

	// Act
	f.t.SetRegistry(registry(child(childA, "fix-a", 0)))

	// Assert
	b := f.feed.bubble(childA)
	if b == nil || b.GetHead().GetName().GetText() != "fix-a" || b.GetHead().GetStanding().GetOpen() == nil {
		t.Fatalf("bubble = %v, want the open child's bubble in the parent's feed", b)
	}
	if b.GetHead().GetMark() != nil {
		t.Fatalf("mark = %v, want none while no arm is decided", b.GetHead().GetMark())
	}
}

// A CHILD'S BUBBLE IS PLACED AT ITS CHILD'S CREATION, never at the moment it
// is first drawn: a child created long before this daemon drew it stands
// where it was created.
func TestAChildsBubbleIsPlacedAtItsChildsCreation(t *testing.T) {
	// Arrange
	f := newFixture()

	// Act
	f.t.SetRegistry(registry(child(childA, "old", time.Minute), child(childB, "older", time.Second)))

	// Assert
	want := map[string]time.Time{
		Row(parent, childA, nil).GetId().GetValue(): epoch.Add(time.Minute),
		Row(parent, childB, nil).GetId().GetValue(): epoch.Add(time.Second),
	}
	if len(f.feed.upserts) != 2 {
		t.Fatalf("upserts = %+v, want one bubble per child", f.feed.upserts)
	}
	for _, u := range f.feed.upserts {
		if at, ok := want[u.row.GetId().GetValue()]; !ok || !u.at.Equal(at) {
			t.Fatalf("bubble %s placed at %v, want its child's creation %v", u.row.GetId().GetValue(), u.at, at)
		}
	}
}

func TestAChildInAMergeReadsItsStepsWord(t *testing.T) {
	tests := []struct {
		name string
		arm  string
		step footer.MergeStep
		want string
	}{
		{name: "waiting in line", arm: "merge_queued", step: footer.StepEnqueued, want: "waiting"},
		{name: "in the merge's test run", arm: "merging", step: footer.StepTesting, want: "testing"},
		{name: "rebasing", arm: "merging", step: footer.StepRebasing, want: "rebasing"},
		{name: "deploying", arm: "merging", step: footer.StepDeploying, want: "deploying"},
		{name: "fixing tests in the merge's own turn", arm: "thinking", step: footer.StepFixing, want: "fixing"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
			f.t.SetMark(childA, sidebar.Mark{Arm: tt.arm, Tone: "purple"})

			// Act
			f.t.SetMerge(childA, footer.MergeFacts{State: "merging", Step: tt.step})

			// Assert
			if got := f.footer.last(); len(got) != 1 || got[0].Status != tt.want {
				t.Fatalf("footer = %+v, want the child drawn %q", got, tt.want)
			}
		})
	}
}

func TestAMergesEndReturnsTheChildToItsArmsWord(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
	f.t.SetMark(childA, sidebar.Mark{Arm: "merging", Tone: "purple"})
	f.t.SetMerge(childA, footer.MergeFacts{State: "merging", Step: footer.StepCommitting})

	// Act
	f.t.SetMerge(childA, footer.MergeFacts{State: "failed"})
	f.t.SetMark(childA, sidebar.Mark{Arm: "merge_failed", Tone: "blue"})

	// Assert
	if got := f.footer.last(); len(got) != 1 || got[0].Status != "failed" {
		t.Fatalf("footer = %+v, want the child drawn in its arm's word", got)
	}
}

func TestAnUnmovedStepHandsNoNewList(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
	f.t.SetMark(childA, sidebar.Mark{Arm: "merging", Tone: "purple"})
	f.t.SetMerge(childA, footer.MergeFacts{State: "merging", Step: footer.StepTesting})
	before := f.handed()

	// Act
	f.t.SetMerge(childA, footer.MergeFacts{State: "merging", Step: footer.StepTesting})

	// Assert
	if after := f.handed(); after != before {
		t.Fatalf("handed %v after %v, want nothing handed for an unmoved step", after, before)
	}
}

func TestAChildsSessionFiguresAndOpeningInstantReachItsFooterRow(t *testing.T) {
	tests := []struct {
		name    string
		figures *topbar.SessionFigures
		want    footer.OpenChild
	}{
		{name: "a child whose topbar stated nothing carries no figures",
			want: footer.OpenChild{OpenedAt: epoch.Add(time.Minute)}},
		{name: "a child carries the figures its topbar states",
			figures: &topbar.SessionFigures{Tokens: 12_000, TokensKnown: true, Model: "claude-opus-5"},
			want: footer.OpenChild{SessionTokens: 12_000, SessionTokensKnown: true, Model: "claude-opus-5",
				OpenedAt: epoch.Add(time.Minute)}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			f.t.SetRegistry(registry(child(childA, "fix-a", time.Minute)))
			f.t.SetMark(childA, sidebar.Mark{Arm: "thinking", Tone: "red"})

			// Act
			if tt.figures != nil {
				f.t.SetSessionFigures(childA, *tt.figures)
			}

			// Assert
			got := f.footer.last()
			if len(got) != 1 {
				t.Fatalf("footer list = %+v, want the one child", got)
			}
			c := got[0]
			if c.SessionTokens != tt.want.SessionTokens || c.SessionTokensKnown != tt.want.SessionTokensKnown ||
				c.Model != tt.want.Model || !c.OpenedAt.Equal(tt.want.OpenedAt) {
				t.Fatalf("child = %+v, want figures %+v", c, tt.want)
			}
		})
	}
}

func TestUnchangedSessionFiguresHandTheFooterNothing(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
	f.t.SetMark(childA, sidebar.Mark{Arm: "thinking", Tone: "red"})
	figures := topbar.SessionFigures{Tokens: 12_000, TokensKnown: true, Model: "claude-opus-5"}
	f.t.SetSessionFigures(childA, figures)
	before := f.handed()

	// Act
	f.t.SetSessionFigures(childA, figures)

	// Assert
	if after := f.handed(); after != before {
		t.Fatalf("handed = %v after the same figures, want %v unchanged", after, before)
	}
}

func TestAChildsChangedSessionFiguresHandTheFooterANewList(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
	f.t.SetMark(childA, sidebar.Mark{Arm: "thinking", Tone: "red"})
	f.t.SetSessionFigures(childA, topbar.SessionFigures{Tokens: 12_000, TokensKnown: true})
	sets := len(f.footer.sets)

	// Act
	f.t.SetSessionFigures(childA, topbar.SessionFigures{Tokens: 15_000, TokensKnown: true})

	// Assert
	if len(f.footer.sets) != sets+1 || f.footer.last()[0].SessionTokens != 15_000 {
		t.Fatalf("footer sets = %+v, want one more list carrying 15000 tokens", f.footer.sets)
	}
}

func TestAnOpenChildsActivityRidesItsFooterRow(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
	f.t.SetMark(childA, sidebar.Mark{Arm: "idle", Tone: "green"})

	// Act
	f.t.SetActivity(childA, "Fixed the footer.")

	// Assert
	if got := f.footer.last(); len(got) != 1 || got[0].Activity != "Fixed the footer." {
		t.Fatalf("footer = %+v, want the child carrying its activity", got)
	}
}

func TestARetractedActivityLeavesTheRowWithout(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
	f.t.SetMark(childA, sidebar.Mark{Arm: "idle", Tone: "green"})
	f.t.SetActivity(childA, "Fixed the footer.")

	// Act
	f.t.SetActivity(childA, "")

	// Assert
	if got := f.footer.last(); len(got) != 1 || got[0].Activity != "" {
		t.Fatalf("footer = %+v, want the child with no activity", got)
	}
}

func TestAnUnchangedActivityIsNotHandedAgain(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
	f.t.SetMark(childA, sidebar.Mark{Arm: "idle", Tone: "green"})
	f.t.SetActivity(childA, "Fixed the footer.")
	before := f.handed()

	// Act
	f.t.SetActivity(childA, "Fixed the footer.")

	// Assert
	if after := f.handed(); after != before {
		t.Fatalf("handed %v after the same activity, want %v", after, before)
	}
}

func TestAnActivityOfAWorkspaceWithNoParentHandsNothing(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetRegistry(registry())
	before := f.handed()

	// Act
	f.t.SetActivity(parent, "Fixed the footer.")

	// Assert
	if after := f.handed(); after != before {
		t.Fatalf("handed %v after a parentless activity, want %v", after, before)
	}
}

func TestAFooterChildRowDrawsOneWordPerStatus(t *testing.T) {
	for _, tc := range []struct{ arm, tone, word string }{
		{"idle_async", "yellow", "detached"},
		{"vendor_fault", "turquoise", "vendor"},
		{"thinking", "red", "thinking"},
		{"permission", "green", "permission"},
	} {
		t.Run(tc.arm, func(t *testing.T) {
			// Arrange
			f := newFixture()
			f.t.SetRegistry(registry(child(childA, "fix-a", 0)))

			// Act
			f.t.SetMark(childA, sidebar.Mark{Arm: tc.arm, Tone: tc.tone})

			// Assert
			if got := f.footer.last(); len(got) != 1 || got[0].Status != tc.word || got[0].Tone != tc.tone {
				t.Fatalf("footer = %+v, want %q in %q", got, tc.word, tc.tone)
			}
		})
	}
}

func TestAFooterChildRowDrawsAColdGateAsColdInGrey(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetRegistry(registry(child(childA, "fix-a", 0)))

	// Act
	f.t.SetMark(childA, sidebar.Mark{Arm: "cold_gate", Tone: "green"})

	// Assert
	if got := f.footer.last(); len(got) != 1 || got[0].Status != "cold" || got[0].Tone != "none" {
		t.Fatalf("footer = %+v, want cold in none (grey)", got)
	}
}

func TestAMergeStepIsDrawnAsOneWord(t *testing.T) {
	// Arrange
	f := newFixture()
	f.t.SetRegistry(registry(child(childA, "fix-a", 0)))
	f.t.SetMark(childA, sidebar.Mark{Arm: "merging", Tone: "purple"})

	// Act
	f.t.SetMerge(childA, footer.MergeFacts{State: "merging", Step: footer.StepConflictResolution})

	// Assert
	if got := f.footer.last(); len(got) != 1 || got[0].Status != "conflicts" {
		t.Fatalf("footer = %+v, want conflicts", got)
	}
}
