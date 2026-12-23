package sidebar_test

import (
	"fmt"
	"testing"
	"time"

	"zettel/protohelpers/rosterwalk"

	"zettel/daemon/internal/resolve/sidebar"
	"zettel/daemon/internal/wsm"
)

// The one section heading (shownsection.go): the menu, and the number keys
// numbering the section shown.

// shownRegistry holds two open workspaces, two backlogged ones and twelve
// merged ones, with SHOWN the section shown.
func shownRegistry(shown wsm.ShownSection) sidebar.Registry {
	reg := pagedRegistry(12)
	reg.Workspaces = append(reg.Workspaces, placed(workspace("w1", "one"), 20), placed(workspace("w2", "two"), 21),
		backloggedAt(workspace("b1", "first"), 2*time.Minute), backloggedAt(workspace("b2", "second"), time.Minute))
	reg = withSpaceLeads(reg)
	reg.View.Shown = shown
	return reg
}

func TestTheSectionMenuChecksTheShownSection(t *testing.T) {
	tests := []struct {
		name  string
		shown wsm.ShownSection
		want  string
	}{{"open", wsm.ShowsOpen, sidebar.OpenSectionLabel}, {"recently merged", wsm.ShowsRecentlyMerged, sidebar.MergedSectionLabel}, {"backlog", wsm.ShowsBacklog, sidebar.BacklogSectionLabel}}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)

			// Act
			r.SetRegistry(shownRegistry(tt.shown))

			// Assert
			menu := latest(t, r).GetSectionMenu()
			var labels, checked []string
			for _, option := range menu.GetOptions() {
				labels = append(labels, option.GetLabel().GetText())
				if option.GetShown() != nil {
					checked = append(checked, option.GetLabel().GetText())
				}
			}
			if want := []string{sidebar.OpenSectionLabel, sidebar.MergedSectionLabel, sidebar.BacklogSectionLabel}; !equal(labels, want) {
				t.Fatalf("options = %v, want %v", labels, want)
			}
			if !equal(checked, []string{tt.want}) {
				t.Fatalf("checked = %v, want [%s]", checked, tt.want)
			}
		})
	}
}

func TestTheShownSectionTakesTheNumberKeys(t *testing.T) {
	tests := []struct {
		name         string
		shown        wsm.ShownSection
		wantOpen     string
		wantBacklog  []uint32
		wantTargets  int
		wantPageKeys bool
	}{
		{name: "open", shown: wsm.ShowsOpen, wantOpen: "numbered", wantBacklog: []uint32{0, 0}},
		{name: "backlog", shown: wsm.ShowsBacklog, wantOpen: "unnumbered", wantBacklog: []uint32{1, 2}},
		{name: "recently merged", shown: wsm.ShowsRecentlyMerged, wantOpen: "unnumbered", wantBacklog: []uint32{0, 0}, wantTargets: sidebar.MergedKeyTargets, wantPageKeys: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)

			// Act
			r.SetRegistry(shownRegistry(tt.shown))

			// Assert
			push := latestPush(t, r)
			for _, row := range rosterwalk.WorkspaceRows(push.GetWorkspaces().GetRepository().GetSpaces()) {
				got := "numbered"
				if row.GetTab().GetUnnumbered() != nil {
					got = "unnumbered"
				}
				if got != tt.wantOpen {
					t.Errorf("%s's tab is %s, want %s", row.GetRow().GetName().GetText(), got, tt.wantOpen)
				}
			}
			var backlog []uint32
			for _, row := range push.GetWorkspaces().GetBacklog().GetBacklogRows().GetRows() {
				backlog = append(backlog, row.GetKeyNumber().GetNumber())
			}
			if fmt.Sprint(backlog) != fmt.Sprint(tt.wantBacklog) {
				t.Errorf("backlog numbers = %v, want %v", backlog, tt.wantBacklog)
			}
			targets := push.GetRecentlyMerged().GetKeyTargets()
			if len(targets) != tt.wantTargets {
				t.Fatalf("merged targets = %d, want %d", len(targets), tt.wantTargets)
			}
			for i, target := range targets {
				if target.GetNumber() != uint32(i+1) || target.GetWorkspace().GetId() != fmt.Sprintf("m-%02d", i) {
					t.Errorf("target %d = %v, want number %d naming m-%02d, newest merge first", i, target, i+1, i)
				}
			}
			page, err := r.MergedPage(sidebar.MergedPageQuery{Order: sidebar.MergedByMerge, Page: 1})
			if err != nil {
				t.Fatalf("MergedPage: %v", err)
			}
			if first := page.Rows[0].GetKeyNumber(); (first != nil) != tt.wantPageKeys || (first != nil && first.GetNumber() != uint32(sidebar.MergedPageSize+1)) {
				t.Fatalf("the second page's first key number = %v, want set %v at %d", first, tt.wantPageKeys, sidebar.MergedPageSize+1)
			}
		})
	}
}

func TestAMergedRowKeepsItsCanonicalNumberUnderAnotherOrder(t *testing.T) {
	// Arrange: by creation the oldest merge comes first.
	r, _ := newResolver(t)
	reg := shownRegistry(wsm.ShowsRecentlyMerged)
	for i := range reg.Workspaces {
		if reg.Workspaces[i].MergedAt != nil {
			reg.Workspaces[i].CreatedAt = epoch.Add(-reg.Workspaces[i].MergedAt.Sub(epoch))
		}
	}
	r.SetRegistry(reg)
	latest(t, r)

	// Act
	page, err := r.MergedPage(sidebar.MergedPageQuery{Order: sidebar.MergedByCreation})

	// Assert: each row's number is its place newest merge first.
	if err != nil {
		t.Fatalf("MergedPage: %v", err)
	}
	for _, row := range page.Rows {
		var i int
		if _, err := fmt.Sscanf(row.GetRow().GetName().GetText(), "m-%02d", &i); err != nil {
			t.Fatalf("row name %q: %v", row.GetRow().GetName().GetText(), err)
		}
		if got := row.GetKeyNumber().GetNumber(); got != uint32(i+1) {
			t.Fatalf("%s's number = %d, want %d", row.GetRow().GetName().GetText(), got, i+1)
		}
	}
}

func TestShowingRecentlyMergedMovesTheMergedToken(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	r.SetRegistry(shownRegistry(wsm.ShowsOpen))
	before := latestPush(t, r).GetRecentlyMerged().GetMergedRevision().GetRevision()

	// Act
	r.SetRegistry(shownRegistry(wsm.ShowsRecentlyMerged))

	// Assert: a page under the old token carried no numbers, so the token moves.
	if after := latestPush(t, r).GetRecentlyMerged().GetMergedRevision().GetRevision(); after == before {
		t.Fatalf("the merged token stayed %d, want it to move when the rows gain their numbers", before)
	}
}

func TestTheNarrowingNumbersNothingWhileAnotherSectionIsShown(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	reg := narrowedRegistry(narrowedTo("sub-1"), false)
	reg.View.Shown = wsm.ShowsBacklog

	// Act
	r.SetRegistrySelected(reg, "w2", sidebar.SelectStamp{})
	liveRegistry(r, reg)
	// The selection moved the shown section to Open, so the Backlog is shown
	// by a hand pick (followshown.go).
	r.PickSection(wsm.ShowsBacklog)

	// Assert
	for _, row := range rosterwalk.FlattenOpen(latest(t, r).GetRepository().GetSpaces()) {
		if row.GetTab().GetNumbered() != nil {
			t.Fatalf("%s is numbered, want every open row unnumbered while the Backlog is shown", row.GetRow().GetName().GetText())
		}
	}
}
