package footer

import (
	"slices"
	"testing"
	"time"

	workspacev1 "zettel/proto/workspace/v1"

	frontendv1 "zettel/proto/frontend/v1"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/topbar"
	"zettel/daemon/internal/vocab"
	"zettel/daemon/internal/wsm"
)

// openChild is an open child named NAME, waiting on the user when WAITING.
func openChild(name string, waiting bool) OpenChild {
	return OpenChild{Ref: &workspacev1.WorkspaceRef{Id: "ws-" + name}, Name: name,
		Mark:    &frontendv1.FeedChildMark{Arm: &frontendv1.FeedChildMarkArm{Name: "thinking"}},
		Columns: topbar.SharedColumns{Title: "Summary of " + name}, WaitingOnUser: waiting}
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
	bare.Columns.Title = ""

	// Act
	h.r.SetOpenChildren(testWS, []OpenChild{openChild("b", false), openChild("a", true), bare})

	// Assert
	var got []string
	for _, row := range h.view(t).GetExpanded().GetChildren().GetRows() {
		got = append(got, row.GetName().GetText()+"|"+row.GetMark().GetArm().GetName()+"|"+row.GetShortSummary().GetText()+"|"+row.GetSelect().GetTarget().GetId())
	}
	want := []string{"b|thinking|Summary of b|ws-b", "a|thinking|Summary of a|ws-a", "c|thinking||ws-c"}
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

func TestAnOpenChildWithoutItsStatusMarkIsRecordedAndFailsHard(t *testing.T) {
	tests := []struct {
		name  string
		blank func(*OpenChild)
	}{
		{name: "no mark", blank: func(c *OpenChild) { c.Mark = nil }},
		{name: "a mark with no arm", blank: func(c *OpenChild) { c.Mark = &frontendv1.FeedChildMark{} }},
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
					t.Fatal("a child without its status mark did not fail hard")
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

func TestAChildRowCopiesItsTopbarColumnsVerbatim(t *testing.T) {
	opened := time.UnixMilli(1_700_000_000_000)
	tests := []struct {
		name        string
		columns     topbar.SharedColumns
		wantSummary *string
		wantTokens  *string
		wantModel   *string
	}{
		{name: "a child whose topbar stated nothing draws no cell"},
		{name: "a child's chip text is drawn as given", columns: topbar.SharedColumns{Tokens: "12.4k"}, wantTokens: ptr("12.4k")},
		{name: "a child's unknown dash is drawn as given", columns: topbar.SharedColumns{Tokens: "—"}, wantTokens: ptr("—")},
		{name: "a child's model button text is drawn as given", columns: topbar.SharedColumns{Model: "Opus 5"}, wantModel: ptr("Opus 5")},
		{name: "a child's title is drawn as its summary", columns: topbar.SharedColumns{Title: "Fix the footer."}, wantSummary: ptr("Fix the footer.")},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)
			c := openChild("a", false)
			c.OpenedAt = opened
			c.Columns = tt.columns

			// Act
			h.r.SetOpenChildren(testWS, []OpenChild{c})

			// Assert
			row := h.view(t).GetExpanded().GetChildren().GetRows()[0]
			if got := row.GetRuntime().GetStartedAtMs(); got != opened.UnixMilli() {
				t.Errorf("runtime started_at_ms = %d, want %d", got, opened.UnixMilli())
			}
			if (row.ShortSummary == nil) != (tt.wantSummary == nil) || (tt.wantSummary != nil && row.GetShortSummary().GetText() != *tt.wantSummary) {
				t.Errorf("short summary = %v, want %v", row.ShortSummary, tt.wantSummary)
			}
			if (row.Tokens == nil) != (tt.wantTokens == nil) || (tt.wantTokens != nil && row.GetTokens().GetText() != *tt.wantTokens) {
				t.Errorf("tokens = %v, want %v", row.Tokens, tt.wantTokens)
			}
			if (row.Model == nil) != (tt.wantModel == nil) || (tt.wantModel != nil && row.GetModel().GetText() != *tt.wantModel) {
				t.Errorf("model = %v, want %v", row.Model, tt.wantModel)
			}
		})
	}
}

// TestAChildRowMirrorsItsOwnTopbar builds a real topbar strip and a child row
// from the same workspace state, the row fed the columns the strip's sink
// states, and asserts every shared cell is equal, so a site that draws a
// shared cell through a computation of its own fails.
func TestAChildRowMirrorsItsOwnTopbar(t *testing.T) {
	const child = ids.WorkspaceID("ws-child")
	tests := []struct {
		name string
		act  func(r topbar.Resolver)
	}{
		{name: "a live context", act: func(r topbar.Resolver) {}},
		{name: "a cut with no fresh reading", act: func(r topbar.Resolver) {
			r.OnContextCut(child, &conversationv1.AgentId{Value: "main"}, &conversationv1.ContextCut{
				Cut: &conversationv1.ContextCut_Cleared{Cleared: &conversationv1.ContextCleared{}}})
		}},
		{name: "a banked cut and a fresh reading", act: func(r topbar.Resolver) {
			r.OnContextCut(child, &conversationv1.AgentId{Value: "main"}, &conversationv1.ContextCut{
				Cut: &conversationv1.ContextCut_Cleared{Cleared: &conversationv1.ContextCleared{}}})
			r.OnSessionUpdate(child, childContextUsage(3_000))
		}},
		{name: "a standing cold gate", act: func(r topbar.Resolver) {
			r.SetColdGate(child, topbar.ColdGate{Standing: true, ContextTokens: 40_000})
		}},
		{name: "a catalog model and a summary", act: func(r topbar.Resolver) {
			r.SetModelCatalog(child, []*conversationv1.ModelOption{{
				Model: &conversationv1.AgentModel{Name: "claude-opus-5"}, DisplayName: "Opus 5"}})
			r.SetSummary(child, wsm.WorkspaceSummary{Long: "Long.", Short: "Fix the footer."})
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, err := topbar.New(vocab.RenderColors{
				TopbarConnectivity: map[string]string{"connected": "green", "connecting": "blue", "severed": "blue", "dead": "blue", "no_session": "none"},
				TopbarTones:        []string{"none", "blue", "purple", "red", "yellow", "green"},
			}, dlog.NewTestSurfaces())
			if err != nil {
				t.Fatalf("topbar.New: %v", err)
			}
			if err := r.SetWorkspaceDir(child, t.TempDir()); err != nil {
				t.Fatalf("SetWorkspaceDir: %v", err)
			}
			var columns topbar.SharedColumns
			r.BindSharedColumns(func(ws ids.WorkspaceID, c topbar.SharedColumns) {
				if ws == child {
					columns = c
				}
			})
			r.SetNaming(child, topbar.Naming{Name: "split-remote-lifecycle", ConfigDir: "/root"})
			r.SetAccount(child, topbar.Account{Email: "dev@example.com", ConfigDir: "/root", DefaultModel: "opus",
				Options: []topbar.AccountOption{{ConfigDir: "/root", Email: "dev@example.com", Current: true}}})
			r.OnSessionStarted(child, &conversationv1.SessionStarted{VendorSessionId: "vend-1",
				EffectiveModel: &conversationv1.AgentModel{Name: "claude-opus-5"}})
			r.OnSessionUpdate(child, childContextUsage(142_300))
			tt.act(r)
			c := openChild("split-remote-lifecycle", false)
			c.Columns = columns

			// Act
			bar, ok := r.Topic(child).Latest()
			if !ok {
				t.Fatalf("the child's topbar published no view")
			}
			row := childRows([]OpenChild{c})[0]

			// Assert
			if got, want := row.GetShortSummary().GetText(), bar.GetTitle().GetText(); got != want {
				t.Errorf("row summary = %q, topbar title = %q", got, want)
			}
			if got, want := row.GetTokens().GetText(), bar.GetContext().GetText(); got != want {
				t.Errorf("row tokens = %q, topbar chip = %q", got, want)
			}
			if got, want := row.GetModel().GetText(), bar.GetModelSelector().GetSelected().GetDisplayName(); got != want {
				t.Errorf("row model = %q, topbar model = %q", got, want)
			}
		})
	}
}

// childContextUsage is a context reading of TOTAL tokens.
func childContextUsage(total int64) *conversationv1.SessionUpdate {
	return &conversationv1.SessionUpdate{Update: &conversationv1.SessionUpdate_ContextUsage{
		ContextUsage: &conversationv1.SessionContextUsage{TotalTokens: total, MaxTokens: 200_000, Model: "claude-opus-5"}}}
}
