package sidebar_test

import (
	"testing"
	"time"

	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/wsm"
)

// The Backlog grouped as the Open section is (sections.go's backlogSpaces;
// A1, A2, A17): repositories, their loose rows, then their subsections.

// backlogShape spells the Backlog's grouping: each repository as "name:",
// its loose rows by name, then each subsection as "[name n: rows]".
func backlogShape(spaces *frontendv1.RosterBacklogSpaces) []string {
	var out []string
	for _, repo := range spaces.GetRepositories() {
		out = append(out, repo.GetHeader().GetName().GetText()+":")
		for _, row := range repo.GetRows() {
			out = append(out, row.GetRow().GetName().GetText())
		}
		for _, sub := range repo.GetSubsections() {
			entry := "[" + sub.GetHeader().GetName().GetText()
			if sub.GetHeader().GetOneShots() != nil {
				entry += " one-shots"
			}
			for _, row := range sub.GetRows() {
				entry += " " + row.GetRow().GetName().GetText()
			}
			out = append(out, entry+"]")
		}
	}
	return out
}

// flatNames reads the flat backlog's names, in order.
func flatNames(roster *frontendv1.WorkspaceRoster) []string {
	return rowNames(topBacklog(roster))
}

// hidden is workspace ID named NAME of REPO, backlogged D after the epoch.
func hidden(id, name string, r wsm.Repository, d time.Duration) wsm.Workspace {
	ws := backloggedAt(workspace(id, name), d)
	ws.Repo = r.ID
	return ws
}

func TestTheBacklogIsGroupedAsTheOpenSectionIs(t *testing.T) {
	// Arrange: two repositories; doom's loose rows, a subsection and the
	// one-shots space, the latest hide first within each.
	r, _ := newResolver(t)
	notes := subsection("sub-notes", "notes", 1)
	shots := subsection("sub-shots", "One-shots", 2)
	shots.OneShots = true
	reg := twoRepoRegistry(
		in(hidden("w1", "shot", repo, time.Minute), shots),
		hidden("w2", "loose-old", repo, time.Minute),
		in(hidden("w3", "noted", repo, 2*time.Minute), notes),
		hidden("w4", "loose-new", repo, 3*time.Minute),
		hidden("w5", "beta-row", otherRepo, time.Minute),
	)
	reg.Subsections = []wsm.Subsection{shots, notes}

	// Act
	r.SetRegistry(reg)

	// Assert
	want := []string{repo.Name + ":", "loose-new", "loose-old", "[notes noted]", "[One-shots one-shots shot]", otherRepo.Name + ":", "beta-row"}
	if got := backlogShape(latest(t, r).GetBacklog().GetSpaces()); !equal(got, want) {
		t.Fatalf("the Backlog's grouping = %v, want %v", got, want)
	}
}

func TestTheFlatBacklogIsTheGroupingsWalk(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	notes := subsection("sub-notes", "notes", 1)
	reg := registry(in(hidden("w1", "noted", repo, 3*time.Minute), notes), hidden("w2", "loose", repo, time.Minute))
	reg.Subsections = []wsm.Subsection{notes}
	reg.View.Shown = wsm.ShowsBacklog

	// Act
	r.SetRegistry(reg)

	// Assert: the loose row first though the noted one was hidden later, and
	// the key numbers count down that one order.
	roster := latest(t, r)
	var numbers []uint32
	for _, row := range roster.GetBacklog().GetBacklogRows().GetRows() {
		numbers = append(numbers, row.GetKeyNumber().GetNumber())
	}
	if got := flatNames(roster); !equal(got, []string{"loose", "noted"}) || len(numbers) != 2 || numbers[0] != 1 || numbers[1] != 2 {
		t.Fatalf("the flat Backlog = %v numbered %v, want [loose noted] numbered [1 2]", got, numbers)
	}
}

func TestTheGroupingCarriesTheFlatListsRows(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)

	// Act
	r.SetRegistry(registry(backloggedWorkspace("w1", "one")))

	// Assert
	backlog := latest(t, r).GetBacklog()
	grouped := backlog.GetSpaces().GetRepositories()[0].GetRows()[0]
	if grouped != backlog.GetBacklogRows().GetRows()[0] {
		t.Fatalf("the grouping's row %v is not the flat list's", grouped)
	}
}

func TestABackloggedRowInNoSubsectionIsLooseBesideItsRepositorysSubsections(t *testing.T) {
	// Arrange: a subsection holds an open workspace, none backlogged.
	r, _ := newResolver(t)
	notes := subsection("sub-notes", "notes", 1)
	reg := registry(in(workspace("w-open", "open"), notes), hidden("w1", "loose", repo, 0))
	reg.Subsections = []wsm.Subsection{notes}

	// Act
	r.SetRegistry(reg)

	// Assert: the empty subsection is not listed.
	if got, want := backlogShape(latest(t, r).GetBacklog().GetSpaces()), []string{repo.Name + ":", "loose"}; !equal(got, want) {
		t.Fatalf("the Backlog's grouping = %v, want %v", got, want)
	}
}

func TestABacklogSubsectionCountsItsRows(t *testing.T) {
	// Arrange
	r, _ := newResolver(t)
	notes := subsection("sub-notes", "notes", 1)
	reg := registry(in(hidden("w1", "a", repo, 0), notes), in(hidden("w2", "b", repo, time.Minute), notes))
	reg.Subsections = []wsm.Subsection{notes}

	// Act
	r.SetRegistry(reg)

	// Assert
	header := latest(t, r).GetBacklog().GetSpaces().GetRepositories()[0].GetSubsections()[0].GetHeader()
	if header.GetCount().GetMembers() != 2 || header.GetSubsection() == nil {
		t.Fatalf("the subsection's header = %v, want a plain subsection counting 2", header)
	}
}

func TestABackloggedRowOfAnUnregisteredRepositoryIsRecordedAndDrawnNowhere(t *testing.T) {
	// Arrange
	r, surfaces := newResolver(t)
	stray := hidden("w-stray", "stray", wsm.Repository{ID: "repo-unregistered"}, 0)

	// Act
	r.SetRegistry(registry(stray))

	// Assert
	roster := latest(t, r)
	if len(flatNames(roster)) != 0 || len(roster.GetBacklog().GetSpaces().GetRepositories()) != 0 {
		t.Fatalf("the stray was drawn: flat %v, grouped %v", flatNames(roster), backlogShape(roster.GetBacklog().GetSpaces()))
	}
	if !hasError(surfaces.Records(), "daemon.sidebar.backlog") {
		t.Fatal("no error record names the Backlog's unregistered repository")
	}
}
