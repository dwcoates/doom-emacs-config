package footer

import (
	"slices"
	"testing"
	"time"

	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/dlog"
)

// openChild is an open child named NAME, waiting on the user when WAITING.
func openChild(name string, waiting bool) OpenChild {
	return OpenChild{Ref: &workspacev1.WorkspaceRef{Id: "ws-" + name}, Name: name, Status: "thinking", Tone: "red",
		ShortSummary: "Summary of " + name, WaitingOnUser: waiting}
}

func TestTheChildrenChipCountsTheOpenChildrenAndThoseWaitingOnTheUser(t *testing.T) {
	tests := []struct {
		name        string
		children    []OpenChild
		wantCount   uint32
		wantWaiting uint32
	}{
		{name: "no open child raises no chip"},
		{name: "open children none waiting", children: []OpenChild{openChild("a", false), openChild("b", false)}, wantCount: 2},
		{name: "open children one waiting", children: []OpenChild{openChild("a", true), openChild("b", false)}, wantCount: 2, wantWaiting: 1},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)

			// Act
			h.r.SetOpenChildren(testWS, tt.children)

			// Assert
			chip := h.view(t).GetStrip().GetLiveWork().GetChildren()
			if chip.GetCount() != tt.wantCount || chip.GetWaitingOnUser().GetCount() != tt.wantWaiting {
				t.Fatalf("children chip = %v, want count %d waiting %d", chip, tt.wantCount, tt.wantWaiting)
			}
			if (chip.GetWaitingOnUser() != nil) != (tt.wantWaiting > 0) {
				t.Fatalf("waiting glyph = %v, want one iff a child waits", chip.GetWaitingOnUser())
			}
		})
	}
}

func TestTheChildrenPanelListsEachOpenChildInTheTrackersOrder(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	bare := openChild("c", false)
	bare.ShortSummary = ""

	// Act
	h.r.SetOpenChildren(testWS, []OpenChild{openChild("b", false), openChild("a", true), bare})

	// Assert
	var got []string
	for _, row := range h.view(t).GetExpanded().GetChildren().GetRows() {
		got = append(got, row.GetName().GetText()+"|"+row.GetStatus().GetText()+"|"+row.GetStatus().GetTone()+"|"+row.GetShortSummary().GetText()+"|"+row.GetSelect().GetTarget().GetId())
	}
	want := []string{"b|thinking|red|Summary of b|ws-b", "a|thinking|red|Summary of a|ws-a", "c|thinking|red||ws-c"}
	if !slices.Equal(got, want) {
		t.Fatalf("rows = %v, want %v", got, want)
	}
}

func TestEmptyingTheOpenChildrenRetiresTheChipAndEmptiesThePanel(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetOpenChildren(testWS, []OpenChild{openChild("a", false)})

	// Act
	h.r.SetOpenChildren(testWS, nil)

	// Assert
	view := h.view(t)
	if chip := view.GetStrip().GetLiveWork().GetChildren(); chip != nil {
		t.Fatalf("children chip = %v, want none", chip)
	}
	if rows := view.GetExpanded().GetChildren().GetRows(); len(rows) != 0 {
		t.Fatalf("panel rows = %v, want none", rows)
	}
}

func TestTheOpenChildrenAreCopiedNotShared(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	children := []OpenChild{openChild("a", false)}
	h.r.SetOpenChildren(testWS, children)

	// Act: the caller reuses its slice.
	children[0].Name = "changed"
	h.r.SetOpenChildren(testWS, []OpenChild{openChild("a", false), openChild("b", false)})
	h.r.SetOpenChildren(testWS, children[:1])

	// Assert: the installed list is the one handed at the last call.
	rows := h.view(t).GetExpanded().GetChildren().GetRows()
	if len(rows) != 1 || rows[0].GetName().GetText() != "changed" {
		t.Fatalf("rows = %v, want the one child as last installed", rows)
	}
}

func TestAnOpenChildWithoutItsStatusOrToneIsRecordedAndFailsHard(t *testing.T) {
	tests := []struct {
		name  string
		blank func(*OpenChild)
	}{
		{name: "empty tone", blank: func(c *OpenChild) { c.Tone = "" }},
		{name: "empty status", blank: func(c *OpenChild) { c.Status = "" }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			bad := openChild("b", false)
			tt.blank(&bad)
			defer func() {
				// Assert
				if recover() == nil {
					t.Fatal("a child without its status or tone did not fail hard")
				}
				errs := recordsOf(h.log.Records(), "daemon.footer.set_open_children")
				var got []dlog.Record
				for _, rec := range errs {
					if rec.Level == dlog.LevelError {
						got = append(got, rec)
					}
				}
				if len(got) != 1 {
					t.Fatalf("ERROR records = %+v, want one", got)
				}
				ctx := got[0].Context
				if ctx["parent"] != string(testWS) || ctx["child_id"] != "ws-b" || ctx["child_name"] != "b" ||
					ctx["invariant_violation"] != "the children tracker hands only children whose arm is decided" {
					t.Fatalf("record context = %v, want the parent, the child's ref id and name, and the invariant", ctx)
				}
			}()

			// Act
			h.r.SetOpenChildren(testWS, []OpenChild{openChild("a", false), bad})
		})
	}
}

func TestAChildRowCarriesItsSessionFigures(t *testing.T) {
	opened := time.UnixMilli(1_700_000_000_000)
	tests := []struct {
		name       string
		edit       func(*OpenChild)
		wantTokens *string
		wantModel  *string
	}{
		{name: "a child with no token reading and no model draws neither", edit: func(*OpenChild) {}},
		{name: "a child with a token reading draws the formatted total", edit: func(c *OpenChild) {
			c.SessionTokens, c.SessionTokensKnown = 12_400, true
		}, wantTokens: ptr("12.4k")},
		{name: "a child whose reading is zero draws zero, not an absence", edit: func(c *OpenChild) {
			c.SessionTokensKnown = true
		}, wantTokens: ptr("0")},
		{name: "a child with a model draws it verbatim", edit: func(c *OpenChild) {
			c.Model = "claude-opus-5"
		}, wantModel: ptr("claude-opus-5")},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			c := openChild("a", false)
			c.OpenedAt = opened
			tt.edit(&c)

			// Act
			h.r.SetOpenChildren(testWS, []OpenChild{c})

			// Assert
			row := h.view(t).GetExpanded().GetChildren().GetRows()[0]
			if got := row.GetRuntime().GetStartedAtMs(); got != opened.UnixMilli() {
				t.Errorf("runtime started_at_ms = %d, want %d", got, opened.UnixMilli())
			}
			if (row.Tokens == nil) != (tt.wantTokens == nil) || (tt.wantTokens != nil && row.GetTokens().GetText() != *tt.wantTokens) {
				t.Errorf("tokens = %v, want %v", row.Tokens, tt.wantTokens)
			}
			if (row.Model == nil) != (tt.wantModel == nil) || (tt.wantModel != nil && row.GetModel().GetName() != *tt.wantModel) {
				t.Errorf("model = %v, want %v", row.Model, tt.wantModel)
			}
		})
	}
}

func TestAChildRowDrawsItsActivityOnlyWhenSet(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	busy := openChild("a", false)
	busy.Activity = "Fixed the footer."

	// Act
	h.r.SetOpenChildren(testWS, []OpenChild{busy, openChild("b", false)})

	// Assert
	rows := h.view(t).GetExpanded().GetChildren().GetRows()
	if len(rows) != 2 || rows[0].GetActivity().GetText() != "Fixed the footer." {
		t.Fatalf("rows = %v, want the first row carrying its activity", rows)
	}
	if rows[1].Activity != nil {
		t.Fatalf("row without an activity drew %v, want none", rows[1].GetActivity())
	}
}
