package sidebar

import (
	"go/ast"
	"go/parser"
	"go/token"
	"path/filepath"
	"strings"
	"testing"
	"time"

	"agent-repld/internal/wsm"
)

func TestPageVerdict(t *testing.T) {
	now := time.UnixMilli(1_700_000_000_000)
	ago := func(d time.Duration) *time.Time { at := now.Add(-d); return &at }
	tests := []struct {
		name       string
		in         pageInputs
		wantLoaded bool
		wantFlips  time.Time
	}{
		{name: "a workspace that is not visible holds no page, whatever else holds",
			in: pageInputs{selected: true, working: true, unread: true}, wantLoaded: false},
		{name: "the selection holds its page",
			in: pageInputs{visible: true, selected: true, awayUnloaded: true}, wantLoaded: true},
		{name: "a one-shot or sync merge off screen holds no page, even working",
			in: pageInputs{visible: true, awayUnloaded: true, working: true}, wantLoaded: false},
		{name: "a one-shot or sync merge keeps its page for the away grace",
			in: pageInputs{visible: true, awayUnloaded: true, awayFrom: ago(20 * time.Second)}, wantLoaded: true, wantFlips: now.Add(PageAwayGrace - 20*time.Second)},
		{name: "a one-shot or sync merge lets its page go after the away grace",
			in: pageInputs{visible: true, awayUnloaded: true, awayFrom: ago(PageAwayGrace)}, wantLoaded: false},
		{name: "a working workspace holds its page",
			in: pageInputs{visible: true, working: true, leftAt: ago(time.Hour)}, wantLoaded: true},
		{name: "an unread result holds its page inside the hour after its turn ended",
			in: pageInputs{visible: true, unread: true, turnEndedAt: ago(59 * time.Minute)}, wantLoaded: true, wantFlips: now.Add(time.Minute)},
		{name: "an unread result lets its page go an hour after its turn ended",
			in: pageInputs{visible: true, unread: true, turnEndedAt: ago(PageUnreadHold)}, wantLoaded: false},
		{name: "an unread result whose hour ran out keeps its page for the leave grace",
			in: pageInputs{visible: true, unread: true, turnEndedAt: ago(2 * time.Hour), leftAt: ago(4 * time.Second)}, wantLoaded: true, wantFlips: now.Add(PageLeaveGrace - 4*time.Second)},
		{name: "an unread result whose hour ran out lets its page go after the leave grace",
			in: pageInputs{visible: true, unread: true, turnEndedAt: ago(2 * time.Hour), leftAt: ago(PageLeaveGrace)}, wantLoaded: false},
		{name: "an unread result inside its hour outlasts an earlier leave grace",
			in: pageInputs{visible: true, unread: true, turnEndedAt: ago(30 * time.Minute), leftAt: ago(PageLeaveGrace)}, wantLoaded: true, wantFlips: now.Add(30 * time.Minute)},
		{name: "a viewed workspace holds its page for the leave grace",
			in: pageInputs{visible: true, leftAt: ago(5 * time.Second)}, wantLoaded: true, wantFlips: now.Add(5 * time.Second)},
		{name: "a viewed workspace lets its page go after the leave grace",
			in: pageInputs{visible: true, leftAt: ago(PageLeaveGrace)}, wantLoaded: false},
		{name: "a visit that first viewed it holds the page for the first-view grace",
			in: pageInputs{visible: true, leftAt: ago(14 * time.Minute), leftFirstViewed: true}, wantLoaded: true, wantFlips: now.Add(time.Minute)},
		{name: "a visit that first viewed it lets the page go after the first-view grace",
			in: pageInputs{visible: true, leftAt: ago(PageFirstViewGrace), leftFirstViewed: true}, wantLoaded: false},
		{name: "a workspace never left and idle holds no page",
			in: pageInputs{visible: true}, wantLoaded: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			loaded, flips := pageVerdict(tt.in, now)

			// Assert
			if loaded != tt.wantLoaded || !flips.Equal(tt.wantFlips) {
				t.Fatalf("pageVerdict = (%v, %v), want (%v, %v)", loaded, flips, tt.wantLoaded, tt.wantFlips)
			}
		})
	}
}

func TestPageWorking(t *testing.T) {
	tests := []struct {
		name string
		arm  string
		top  bool
		want bool
	}{
		{name: "a running turn is working", arm: "thinking", want: true},
		{name: "a booting session is working", arm: startingArm, want: true},
		{name: "a workspace with no session yet is not working", arm: noSessionYetArm, want: false},
		{name: "a finished turn is not working", arm: "done", want: false},
		{name: "top priority is working whatever its arm", arm: "done", top: true, want: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := pageWorking(tt.arm, tt.top)

			// Assert
			if got != tt.want {
				t.Fatalf("pageWorking(%q, %v) = %v, want %v", tt.arm, tt.top, got, tt.want)
			}
		})
	}
}

func TestVerdictRecorded(t *testing.T) {
	tests := []struct {
		name              string
		was, seen, loaded bool
		want              bool
	}{
		{name: "a first verdict that holds the page is recorded", seen: false, loaded: true, want: true},
		{name: "a first verdict that holds nothing is not recorded", seen: false, loaded: false, want: false},
		{name: "a verdict turned loaded is recorded", was: false, seen: true, loaded: true, want: true},
		{name: "a verdict turned unloaded is recorded", was: true, seen: true, loaded: false, want: true},
		{name: "an unchanged loaded verdict is not recorded", was: true, seen: true, loaded: true, want: false},
		{name: "an unchanged unloaded verdict is not recorded", was: false, seen: true, loaded: false, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := verdictRecorded(tt.was, tt.seen, tt.loaded)

			// Assert
			if got != tt.want {
				t.Fatalf("verdictRecorded(%v, %v, %v) = %v, want %v", tt.was, tt.seen, tt.loaded, got, tt.want)
			}
		})
	}
}

func TestADepartureRecordsWhetherTheVisitFirstViewedTheWorkspace(t *testing.T) {
	tests := []struct {
		name              string
		viewedAtArrival   bool
		viewedAtDeparture bool
		want              bool
	}{
		{name: "a visit that viewed an unread workspace first viewed it", viewedAtArrival: false, viewedAtDeparture: true, want: true},
		{name: "a visit to an already viewed workspace did not", viewedAtArrival: true, viewedAtDeparture: true, want: false},
		{name: "a visit that viewed nothing did not", viewedAtArrival: false, viewedAtDeparture: false, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s := &wsState{}
			if tt.viewedAtArrival {
				s.viewedArm = "done"
			}
			noteArrival(s)
			s.viewedArm = ""
			if tt.viewedAtDeparture {
				s.viewedArm = "done"
			}
			left := time.UnixMilli(1_700_000_000_000)

			// Act
			noteDeparture(s, left)

			// Assert
			if s.leftFirstViewed != tt.want || s.leftAt == nil || !s.leftAt.Equal(left) {
				t.Fatalf("leftFirstViewed = %v, leftAt = %v; want %v at %v", s.leftFirstViewed, s.leftAt, tt.want, left)
			}
		})
	}
}

func TestShimHoldOf(t *testing.T) {
	now := time.UnixMilli(1_700_000_000_000)
	ago := func(d time.Duration) *time.Time { at := now.Add(-d); return &at }
	tests := []struct {
		name string
		in   pageInputs
		want wsm.ShimHold
	}{
		{name: "a workspace that is not visible holds none", in: pageInputs{working: true}, want: wsm.ShimHold{}},
		{name: "the selection holds it while selected", in: pageInputs{visible: true, selected: true}, want: wsm.ShimHold{Indefinite: true}},
		{name: "a working workspace holds it while working", in: pageInputs{visible: true, working: true}, want: wsm.ShimHold{Indefinite: true}},
		{name: "a lead or bypass holder always holds it", in: pageInputs{visible: true, alwaysShown: true}, want: wsm.ShimHold{Indefinite: true}},
		{name: "a one-shot keeps running", in: pageInputs{visible: true, oneShot: true, awayUnloaded: true}, want: wsm.ShimHold{Indefinite: true}},
		{name: "a sync merge at an active step holds it", in: pageInputs{visible: true, awayUnloaded: true, mergeActive: true}, want: wsm.ShimHold{Indefinite: true}},
		{name: "a sync merge waiting in line holds none: its merge parks it", in: pageInputs{visible: true, awayUnloaded: true, turnEndedAt: ago(time.Second)}, want: wsm.ShimHold{}},
		{name: "an idle workspace holds it fifteen minutes after its turn ended",
			in: pageInputs{visible: true, turnEndedAt: ago(time.Minute)}, want: wsm.ShimHold{Until: now.Add(ShimIdleHold - time.Minute)}},
		{name: "a later interaction moves the fifteen minutes",
			in: pageInputs{visible: true, turnEndedAt: ago(10 * time.Minute), interactedAt: ago(5 * time.Minute)}, want: wsm.ShimHold{Until: now.Add(ShimIdleHold - 5*time.Minute)}},
		{name: "an earlier interaction leaves the turn's end deciding",
			in: pageInputs{visible: true, turnEndedAt: ago(time.Minute), interactedAt: ago(5 * time.Minute)}, want: wsm.ShimHold{Until: now.Add(ShimIdleHold - time.Minute)}},
		{name: "past the fifteen minutes it holds none",
			in: pageInputs{visible: true, turnEndedAt: ago(ShimIdleHold)}, want: wsm.ShimHold{}},
		{name: "an idle workspace with no turn and no interaction holds none", in: pageInputs{visible: true}, want: wsm.ShimHold{}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := shimHoldOf(tt.in, now)

			// Assert
			if got != tt.want {
				t.Fatalf("shimHoldOf = %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestLaterOf(t *testing.T) {
	early := time.UnixMilli(1_700_000_000_000)
	late := early.Add(time.Minute)
	tests := []struct {
		name string
		a, b *time.Time
		want *time.Time
	}{
		{name: "neither known", want: nil},
		{name: "only a", a: &early, want: &early},
		{name: "only b", b: &early, want: &early},
		{name: "b later", a: &early, b: &late, want: &late},
		{name: "a later", a: &late, b: &early, want: &late},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := laterOf(tt.a, tt.b)

			// Assert
			if (got == nil) != (tt.want == nil) || (got != nil && !got.Equal(*tt.want)) {
				t.Fatalf("laterOf = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestLeaveGrace(t *testing.T) {
	tests := []struct {
		name string
		in   pageInputs
		want time.Duration
	}{
		{name: "a visit that first viewed the workspace keeps it for the first-view grace", in: pageInputs{leftFirstViewed: true}, want: PageFirstViewGrace},
		{name: "any other visit keeps it for the leave grace", in: pageInputs{}, want: PageLeaveGrace},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act / Assert
			if got := leaveGrace(tt.in); got != tt.want {
				t.Fatalf("leaveGrace = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestLastTurnEnd(t *testing.T) {
	early := time.UnixMilli(1_700_000_000_000)
	late := early.Add(time.Minute)
	tests := []struct {
		name     string
		seen     *time.Time
		recorded *time.Time
		want     *time.Time
	}{
		{name: "neither knows an end", want: nil},
		{name: "only this roster saw it", seen: &early, want: &early},
		{name: "only the record holds it", recorded: &early, want: &early},
		{name: "the later of the two wins, the record's", seen: &early, recorded: &late, want: &late},
		{name: "the later of the two wins, the roster's", seen: &late, recorded: &early, want: &late},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s := &wsState{turnEndedAt: tt.seen}

			// Act
			got := s.lastTurnEnd(tt.recorded)

			// Assert
			if (got == nil) != (tt.want == nil) || (got != nil && !got.Equal(*tt.want)) {
				t.Fatalf("lastTurnEnd = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestAnIdleWorkspacesShimHoldIsTheIdleHoldFromItsLaterClock(t *testing.T) {
	// Arrange
	now := time.UnixMilli(1_700_000_000_000)
	ended, interacted := now.Add(-2*time.Minute), now.Add(-time.Minute)
	in := pageInputs{visible: true, turnEndedAt: &ended, interactedAt: &interacted}

	// Act / Assert
	if got, want := shimHoldOf(in, now), wsm.IdleHoldFrom(interacted, now); got != want {
		t.Fatalf("shimHoldOf = %+v, want IdleHoldFrom's %+v", got, want)
	}
}

// TestTheSelectionChangesOnlyThroughMoveSelection pins that every install of
// the roster's selection goes through moveSelection, which notes the visit
// edges, so no path can move the selection without starting the leave grace.
// forgetNuked may only clear it.
func TestTheSelectionChangesOnlyThroughMoveSelection(t *testing.T) {
	files, err := filepath.Glob("*.go")
	if err != nil {
		t.Fatal(err)
	}
	allowed := map[string]bool{"moveSelection": true, "forgetNuked": true}
	for _, file := range files {
		if strings.HasSuffix(file, "_test.go") {
			continue
		}
		t.Run(file, func(t *testing.T) {
			// Arrange
			parsed, err := parser.ParseFile(token.NewFileSet(), file, nil, 0)
			if err != nil {
				t.Fatal(err)
			}

			// Act
			var offenders []string
			for _, decl := range parsed.Decls {
				fn, ok := decl.(*ast.FuncDecl)
				if !ok || allowed[fn.Name.Name] {
					continue
				}
				ast.Inspect(fn, func(n ast.Node) bool {
					assign, ok := n.(*ast.AssignStmt)
					if !ok {
						return true
					}
					for _, lhs := range assign.Lhs {
						if sel, ok := lhs.(*ast.SelectorExpr); ok && sel.Sel.Name == "selected" {
							if inner, ok := sel.X.(*ast.SelectorExpr); ok && inner.Sel.Name == "state" {
								offenders = append(offenders, fn.Name.Name)
							}
						}
					}
					return true
				})
			}

			// Assert
			if len(offenders) > 0 {
				t.Fatalf("%s installs the selection in %v: only moveSelection may, so the visit edges are noted", file, offenders)
			}
		})
	}
}
