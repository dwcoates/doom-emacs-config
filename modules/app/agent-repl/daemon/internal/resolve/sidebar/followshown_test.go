package sidebar_test

import (
	"os"
	"path/filepath"
	"regexp"
	"strings"
	"testing"
	"time"

	"agent-repld/internal/ids"
	"agent-repld/internal/resolve/sidebar"
	"agent-repld/internal/wsm"
)

// The shown section follows the selection (followshown.go).

// shownLabel is the one option the heading's menu checks.
func shownLabel(t *testing.T, r sidebar.Resolver) string {
	t.Helper()
	var checked []string
	for _, option := range latest(t, r).GetSectionMenu().GetOptions() {
		if option.GetShown() != nil {
			checked = append(checked, option.GetLabel().GetText())
		}
	}
	if len(checked) != 1 {
		t.Fatalf("checked options = %v, want exactly one", checked)
	}
	return checked[0]
}

// followRegistry is shownRegistry showing OPEN with CURRENT selected.
func followRegistry(current ids.WorkspaceID) sidebar.Registry {
	reg := shownRegistry(wsm.ShowsOpen)
	reg.Current = &current
	for i := range reg.Workspaces {
		reg.Workspaces[i].Current = reg.Workspaces[i].ID == current
	}
	return reg
}

// selectionOf is the store's read-back of selecting CURRENT in REG.
func readBackOfSelecting(reg sidebar.Registry, current ids.WorkspaceID) wsm.Selection {
	sel := wsm.Selection{Current: current, Repository: reg.Repositories[0]}
	for _, ws := range reg.Workspaces {
		ws.Current = ws.ID == current
		sel.Workspaces = append(sel.Workspaces, ws)
	}
	return sel
}

func TestTheShownSectionFollowsEverySelectionPath(t *testing.T) {
	selects := map[string]func(r sidebar.Resolver, reg sidebar.Registry, ws ids.WorkspaceID){
		"SetSelected": func(r sidebar.Resolver, _ sidebar.Registry, ws ids.WorkspaceID) { r.SetSelected(ws) },
		"SetRegistrySelected": func(r sidebar.Resolver, reg sidebar.Registry, ws ids.WorkspaceID) {
			r.SetRegistrySelected(followRegistry(ws), ws, sidebar.SelectStamp{})
		},
		"SetSelection": func(r sidebar.Resolver, reg sidebar.Registry, ws ids.WorkspaceID) {
			if !r.SetSelection(readBackOfSelecting(reg, ws), sidebar.SelectStamp{}) {
				panic("the roster cannot take the selection")
			}
		},
		"SetRegistry carrying another daemon's selection": func(r sidebar.Resolver, _ sidebar.Registry, ws ids.WorkspaceID) {
			r.SetRegistry(followRegistry(ws))
		},
	}
	targets := []struct {
		name string
		ws   ids.WorkspaceID
		want string
	}{
		{"backlogged", "b1", sidebar.BacklogSectionLabel},
		{"merged", "m-03", sidebar.MergedSectionLabel},
		{"open", "w2", sidebar.OpenSectionLabel},
	}
	for path, selectIt := range selects {
		for _, tt := range targets {
			t.Run(path+"/"+tt.name, func(t *testing.T) {
				// Arrange: a selected open workspace, the section Open shown.
				r, _ := newResolver(t)
				reg := followRegistry("w1")
				r.SetRegistry(reg)

				// Act
				selectIt(r, reg, tt.ws)

				// Assert
				if got := shownLabel(t, r); got != tt.want {
					t.Fatalf("shown = %q, want %q", got, tt.want)
				}
			})
		}
	}
}

func TestTheShownSectionFollowsTheSelectedWorkspacesStandingChanges(t *testing.T) {
	tests := []struct {
		name   string
		start  string
		change func(ws *wsm.Workspace)
		want   string
	}{
		{"backlogged", "w1", func(ws *wsm.Workspace) { ws.Backlogged = true; ws.BackloggedAt = at(time.Minute) }, sidebar.BacklogSectionLabel},
		{"landed", "w1", func(ws *wsm.Workspace) { *ws = mergedAt(string(ws.ID), time.Minute) }, sidebar.MergedSectionLabel},
		{"reopened from the backlog", "b1", func(ws *wsm.Workspace) { ws.Backlogged = false }, sidebar.OpenSectionLabel},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r, _ := newResolver(t)
			reg := followRegistry(ids.WorkspaceID(tt.start))
			r.SetRegistry(reg)
			changed := followRegistry(ids.WorkspaceID(tt.start))
			for i := range changed.Workspaces {
				if changed.Workspaces[i].ID == ids.WorkspaceID(tt.start) {
					tt.change(&changed.Workspaces[i])
				}
			}

			// Act
			r.SetRegistry(changed)

			// Assert
			if got := shownLabel(t, r); got != tt.want {
				t.Fatalf("shown = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestAHandPickIsBrowsedUntilTheNextSelection(t *testing.T) {
	// Arrange: a backlogged workspace selected, so Backlog is shown.
	r, _ := newResolver(t)
	r.SetRegistry(followRegistry("w1"))
	r.SetSelected("b1")

	// Act and Assert, step by step.
	r.PickSection(wsm.ShowsOpen)
	if got := shownLabel(t, r); got != sidebar.OpenSectionLabel {
		t.Fatalf("after the pick, shown = %q, want Open", got)
	}
	r.SetSelected("b1")
	if got := shownLabel(t, r); got != sidebar.OpenSectionLabel {
		t.Fatalf("after a re-selection, shown = %q, want the browsed Open", got)
	}
	r.SetSelected("b2")
	if got := shownLabel(t, r); got != sidebar.BacklogSectionLabel {
		t.Fatalf("after a new selection, shown = %q, want Backlog", got)
	}
}

func TestAPickOfAnotherSectionInTheRegistryIsBrowsed(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	r.SetRegistry(followRegistry("b1"))

	// Act: the registry's persisted pick changes while b1 stays selected.
	reg := followRegistry("b1")
	reg.View.Shown = wsm.ShowsRecentlyMerged
	r.SetRegistry(reg)

	// Assert
	if got := shownLabel(t, r); got != sidebar.MergedSectionLabel {
		t.Fatalf("shown = %q, want the picked Recently Merged", got)
	}
}

func TestAnUnselectedRosterShowsTheRegistrysPick(t *testing.T) {
	// Arrange and Act
	r, _ := newResolver(t)
	reg := shownRegistry(wsm.ShowsBacklog)
	r.SetRegistry(reg)

	// Assert
	if got := shownLabel(t, r); got != sidebar.BacklogSectionLabel {
		t.Fatalf("shown = %q, want Backlog", got)
	}
}

// TestEverySelectionInstallGoesThroughTheSharedFunctions pins the structure:
// the selection is assigned only by moveSelection (and cleared by
// forgetNuked), and applyBatch settles the shown section after every
// mutation, so no install can move the selection without the section
// following.
func TestEverySelectionInstallGoesThroughTheSharedFunctions(t *testing.T) {
	assign := regexp.MustCompile(`state\.selected\s*=[^=]`)
	files, err := filepath.Glob("*.go")
	if err != nil {
		t.Fatal(err)
	}
	owners := map[string]bool{"moveSelection": true, "forgetNuked": true}
	for _, file := range files {
		if strings.HasSuffix(file, "_test.go") {
			continue
		}
		src, err := os.ReadFile(file)
		if err != nil {
			t.Fatal(err)
		}
		fn := ""
		for _, line := range strings.Split(string(src), "\n") {
			if m := regexp.MustCompile(`^func (?:\([^)]*\) )?(\w+)`).FindStringSubmatch(line); m != nil {
				fn = m[1]
			}
			if assign.MatchString(line) && !owners[fn] {
				t.Errorf("%s: %q assigns the selection outside moveSelection and forgetNuked", file, strings.TrimSpace(line))
			}
		}
	}
	resolver, err := os.ReadFile("resolver.go")
	if err != nil {
		t.Fatal(err)
	}
	if !strings.Contains(string(resolver), "m.changed = m.apply(m.log)\n\t\t// THE SHOWN SECTION IS SETTLED") {
		t.Error("applyBatch does not settle the shown section right after applying each mutation")
	}
}
