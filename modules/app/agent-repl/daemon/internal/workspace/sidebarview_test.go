package workspace

import (
	"context"
	"errors"
	"testing"

	"agent-repld/internal/dlog"
	"agent-repld/internal/wsm"
)

// loggedAtError reports whether the fixture's log carries an ERROR record
// under operation.
func loggedAtError(f *fixture, operation string) bool {
	return loggedAt(f, dlog.LevelError, operation)
}

// loggedAt reports whether OPERATION was recorded at LEVEL.
func loggedAt(f *fixture, level, operation string) bool {
	_, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: level, Operation: operation})
	return ok
}

func TestFoldMergedSectionRecordsTheFoldAndRepublishesTheRoster(t *testing.T) {
	tests := []struct {
		name   string
		folded bool
	}{{"collapse", true}, {"expand", false}}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			prior := wsm.DefaultSidebarView
			prior.MergedFolded = !tt.folded
			f.db.view = &prior

			// Act
			err := f.verbs.FoldMergedSection(context.Background(), tt.folded)

			// Assert
			if err != nil {
				t.Fatalf("FoldMergedSection: %v", err)
			}
			if len(f.sidebar.registries) != 1 {
				t.Fatalf("roster republications = %d, want exactly one", len(f.sidebar.registries))
			}
			if got := f.sidebar.registries[0].View.MergedFolded; got != tt.folded {
				t.Fatalf("republished band fold = %v, want %v", got, tt.folded)
			}
		})
	}
}

func TestFoldMergedSectionSurfacesAFailedWriteAtError(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.setMergedFoldedErr = errors.New("disk I/O error")

	// Act
	err := f.verbs.FoldMergedSection(context.Background(), false)

	// Assert
	if err == nil {
		t.Fatal("a failed fold write was answered as success")
	}
	if !loggedAtError(f, opFoldMergedSection) {
		t.Fatal("the failed write was not recorded at error")
	}
	if len(f.sidebar.registries) != 0 {
		t.Fatalf("roster republications = %d, want none for a failed fold", len(f.sidebar.registries))
	}
}

func TestFoldBacklogRecordsTheFoldAndRepublishesTheRoster(t *testing.T) {
	tests := []struct {
		name   string
		folded bool
	}{{"collapse", true}, {"expand", false}}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			prior := wsm.DefaultSidebarView
			prior.BacklogFolded = !tt.folded
			f.db.view = &prior

			// Act
			err := f.verbs.FoldBacklog(context.Background(), tt.folded)

			// Assert
			if err != nil {
				t.Fatalf("FoldBacklog: %v", err)
			}
			if len(f.sidebar.registries) != 1 {
				t.Fatalf("roster republications = %d, want exactly one", len(f.sidebar.registries))
			}
			if got := f.sidebar.registries[0].View.BacklogFolded; got != tt.folded {
				t.Fatalf("republished backlogged fold = %v, want %v", got, tt.folded)
			}
		})
	}
}

func TestFoldOpenSectionRecordsTheFoldAndRepublishesTheRoster(t *testing.T) {
	tests := []struct {
		name   string
		folded bool
	}{{"collapse", true}, {"expand", false}}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			prior := wsm.DefaultSidebarView
			prior.OpenFolded = !tt.folded
			f.db.view = &prior

			// Act
			err := f.verbs.FoldOpenSection(context.Background(), tt.folded)

			// Assert
			if err != nil {
				t.Fatalf("FoldOpenSection: %v", err)
			}
			if len(f.sidebar.registries) != 1 {
				t.Fatalf("roster republications = %d, want exactly one", len(f.sidebar.registries))
			}
			if got := f.sidebar.registries[0].View.OpenFolded; got != tt.folded {
				t.Fatalf("republished open fold = %v, want %v", got, tt.folded)
			}
		})
	}
}

func TestFoldOpenSectionSurfacesAFailedWriteAtError(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.setOpenFoldedErr = errors.New("disk I/O error")

	// Act
	err := f.verbs.FoldOpenSection(context.Background(), false)

	// Assert
	if err == nil {
		t.Fatal("a failed fold write was answered as success")
	}
	if !loggedAtError(f, opFoldOpenSection) {
		t.Fatal("the failed write was not recorded at error")
	}
	if len(f.sidebar.registries) != 0 {
		t.Fatalf("roster republications = %d, want none for a failed fold", len(f.sidebar.registries))
	}
}

func TestFoldMergeQueueSectionRecordsTheFoldAndRepublishesTheRoster(t *testing.T) {
	tests := []struct {
		name   string
		folded bool
	}{{"collapse", true}, {"expand", false}}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			prior := wsm.DefaultSidebarView
			prior.MergeQueueFolded = !tt.folded
			f.db.view = &prior

			// Act
			err := f.verbs.FoldMergeQueueSection(context.Background(), tt.folded)

			// Assert
			if err != nil {
				t.Fatalf("FoldMergeQueueSection: %v", err)
			}
			if len(f.sidebar.registries) != 1 {
				t.Fatalf("roster republications = %d, want exactly one", len(f.sidebar.registries))
			}
			view := f.sidebar.registries[0].View
			if view.MergeQueueFolded != tt.folded || view.MergedFolded != prior.MergedFolded {
				t.Fatalf("republished view = %+v, want the queue fold %v and the merged fold untouched", view, tt.folded)
			}
		})
	}
}

func TestFoldMergeQueueSectionSurfacesAFailedWriteAtError(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.setMergeQueueFoldedErr = errors.New("disk I/O error")

	// Act
	err := f.verbs.FoldMergeQueueSection(context.Background(), false)

	// Assert
	if err == nil {
		t.Fatal("a failed fold write was answered as success")
	}
	if !loggedAtError(f, opFoldMergeQueueSection) {
		t.Fatal("the failed write was not recorded at error")
	}
	if len(f.sidebar.registries) != 0 {
		t.Fatalf("roster republications = %d, want none for a failed fold", len(f.sidebar.registries))
	}
}

func TestFoldBacklogSurfacesAFailedWriteAtError(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.setBacklogFoldedErr = errors.New("disk I/O error")

	// Act
	err := f.verbs.FoldBacklog(context.Background(), false)

	// Assert
	if err == nil {
		t.Fatal("a failed fold write was answered as success")
	}
	if !loggedAtError(f, opFoldBacklog) {
		t.Fatal("the failed write was not recorded at error")
	}
	if len(f.sidebar.registries) != 0 {
		t.Fatalf("roster republications = %d, want none for a failed fold", len(f.sidebar.registries))
	}
}

func TestTheRepublishedRosterCarriesTheDefaultViewWhenNoneWasSet(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.repositories = append(f.db.repositories, wsm.Repository{ID: "repo-1"})

	// Act
	if err := foldRepository(context.Background(), f, "repo-1", true, testRequester); err != nil {
		t.Fatalf("FoldRepository: %v", err)
	}

	// Assert
	if got := f.sidebar.registries[0].View; got != wsm.DefaultSidebarView {
		t.Fatalf("republished view = %+v, want the default %+v", got, wsm.DefaultSidebarView)
	}
}

func TestARepublishThatCannotReadTheViewPublishesNothingAndSaysSoAtError(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.viewErr = errors.New("disk I/O error")

	// Act
	err := f.verbs.FoldMergedSection(context.Background(), false)

	// Assert
	if err != nil {
		t.Fatalf("FoldMergedSection: %v", err)
	}
	if len(f.sidebar.registries) != 0 {
		t.Fatalf("roster republications = %d, want none from an unreadable view", len(f.sidebar.registries))
	}
	if !loggedAtError(f, opFoldMergedSection) {
		t.Fatal("the unreadable view was not recorded at error")
	}
}

func TestPublishRegistryCarriesTheRecordedView(t *testing.T) {
	// Arrange
	f := newFixture(t)
	recorded := wsm.SidebarView{MergedFolded: true, BacklogFolded: true}
	f.db.view = &recorded

	// Act
	if err := f.verbs.PublishRegistry(context.Background()); err != nil {
		t.Fatalf("PublishRegistry: %v", err)
	}

	// Assert
	if len(f.sidebar.registries) != 1 || f.sidebar.registries[0].View != recorded {
		t.Fatalf("opening registries = %+v, want one carrying the recorded view", f.sidebar.registries)
	}
}

func TestPublishRegistryRefusesWhenTheViewCannotBeRead(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.viewErr = errors.New("the state client is closed")

	// Act
	err := f.verbs.PublishRegistry(context.Background())

	// Assert
	if err == nil {
		t.Fatal("PublishRegistry = nil, want the view read's failure surfaced")
	}
	if len(f.sidebar.registries) != 0 {
		t.Fatalf("roster publications = %d, want none from a view that could not be read", len(f.sidebar.registries))
	}
	if !loggedAtError(f, opRegister) {
		t.Fatal("the unreadable view was not recorded at error")
	}
}

func TestFoldSingletonSectionWritesLogsAndRepublishes(t *testing.T) {
	// Arrange
	f := newFixture(t)
	var wrote []bool
	write := func(_ context.Context, folded bool) error {
		wrote = append(wrote, folded)
		return nil
	}

	// Act
	err := f.verbs.(*verbs).foldSingletonSection(context.Background(), "daemon.workspace.fold_test_section", "test band", write, true)

	// Assert
	if err != nil {
		t.Fatalf("foldSingletonSection: %v", err)
	}
	if len(wrote) != 1 || !wrote[0] {
		t.Fatalf("writes = %v, want one collapse", wrote)
	}
	if len(f.sidebar.registries) != 1 {
		t.Fatalf("roster republications = %d, want exactly one", len(f.sidebar.registries))
	}
}

func TestFoldSingletonSectionSurfacesAFailedWriteWithItsContext(t *testing.T) {
	// Arrange
	f := newFixture(t)
	cause := errors.New("disk I/O error")
	write := func(context.Context, bool) error { return cause }

	// Act
	err := f.verbs.(*verbs).foldSingletonSection(context.Background(), "daemon.workspace.fold_test_section", "test band", write, false)

	// Assert
	if !errors.Is(err, cause) {
		t.Fatalf("err = %v, want the write's cause wrapped", err)
	}
	var record *dlog.Record
	for _, r := range f.log.logger.Records() {
		if r.Level == dlog.LevelError && r.Operation == "daemon.workspace.fold_test_section" {
			r := r
			record = &r
		}
	}
	if record == nil {
		t.Fatal("the failed write was not recorded at error")
	}
	if record.Context["section"] != "test band" || record.Context["cause"] != cause.Error() || record.Context["folded"] != false {
		t.Fatalf("error context = %v, want the section, the cause and the fold", record.Context)
	}
	if len(f.sidebar.registries) != 0 {
		t.Fatalf("roster republications = %d, want none for a failed fold", len(f.sidebar.registries))
	}
}

// TestEverySingletonSectionFoldSharesOneShape pins that each fold of a
// section the roster carries exactly one of goes through
// foldSingletonSection: its record names the section, which a hand-rolled
// fold would not.
func TestEverySingletonSectionFoldSharesOneShape(t *testing.T) {
	tests := []struct {
		name    string
		op      string
		section string
		fold    func(Verbs) error
	}{
		{"recently merged", opFoldMergedSection, "recently merged section", func(v Verbs) error { return v.FoldMergedSection(context.Background(), true) }},
		{"merge queue", opFoldMergeQueueSection, "merge queue section", func(v Verbs) error { return v.FoldMergeQueueSection(context.Background(), true) }},
		{"backlogged", opFoldBacklog, "backlog", func(v Verbs) error { return v.FoldBacklog(context.Background(), true) }},
		{"open", opFoldOpenSection, "open section", func(v Verbs) error { return v.FoldOpenSection(context.Background(), true) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)

			// Act
			if err := tt.fold(f.verbs); err != nil {
				t.Fatalf("fold: %v", err)
			}

			// Assert
			found := false
			for _, r := range f.log.logger.Records() {
				if r.Level == dlog.LevelInfo && r.Operation == tt.op && r.Context["section"] == tt.section {
					found = true
				}
			}
			if !found {
				t.Fatalf("no info record under %s naming section %q: %v", tt.op, tt.section, f.log.logger.Records())
			}
		})
	}
}

func TestSizeSectionsRecordsEveryHeightAndRepublishesTheRoster(t *testing.T) {
	tests := []struct {
		name    string
		prior   wsm.SidebarView
		changes []wsm.SectionHeightChange
		want    wsm.SidebarView
	}{
		{
			name:    "a drag under the Open section sizes the Merge Queue section alone",
			changes: []wsm.SectionHeightChange{{Section: wsm.BandMergeQueue, Height: wsm.SizedHeight(7)}},
			want:    wsm.SidebarView{MergeQueueHeight: wsm.SizedHeight(7)},
		},
		{
			name: "a drag between two bands sizes both at once",
			changes: []wsm.SectionHeightChange{
				{Section: wsm.BandMerged, Height: wsm.SizedHeight(2)},
				{Section: wsm.BandBacklog, Height: wsm.SizedHeight(0)},
			},
			want: wsm.SidebarView{MergedHeight: wsm.SizedHeight(2), BacklogHeight: wsm.SizedHeight(0)},
		},
		{
			name:    "a fitted height replaces a sized one and keeps the folds",
			prior:   wsm.SidebarView{BacklogFolded: true, BacklogHeight: wsm.SizedHeight(4), MergedHeight: wsm.SizedHeight(3)},
			changes: []wsm.SectionHeightChange{{Section: wsm.BandBacklog, Height: wsm.FittedHeight()}},
			want:    wsm.SidebarView{BacklogFolded: true, MergedHeight: wsm.SizedHeight(3)},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			prior := tt.prior
			f.db.view = &prior

			// Act
			err := f.verbs.SizeSections(context.Background(), tt.changes)

			// Assert
			if err != nil {
				t.Fatalf("SizeSections: %v", err)
			}
			if len(f.sidebar.registries) != 1 {
				t.Fatalf("roster republications = %d, want exactly one", len(f.sidebar.registries))
			}
			if got := f.sidebar.registries[0].View; got != tt.want {
				t.Fatalf("republished view = %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestSizeSectionsLogsEachHeight(t *testing.T) {
	// Arrange
	f := newFixture(t)

	// Act
	err := f.verbs.SizeSections(context.Background(), []wsm.SectionHeightChange{
		{Section: wsm.BandMergeQueue, Height: wsm.SizedHeight(5)},
		{Section: wsm.BandMerged, Height: wsm.FittedHeight()},
	})

	// Assert
	if err != nil {
		t.Fatalf("SizeSections: %v", err)
	}
	for _, r := range f.log.logger.Records() {
		if r.Level == dlog.LevelInfo && r.Operation == opSizeSections {
			if r.Context[string(wsm.BandMergeQueue)] != uint32(5) || r.Context[string(wsm.BandMerged)] != "fitted" {
				t.Fatalf("size record context = %v, want each section's height", r.Context)
			}
			return
		}
	}
	t.Fatalf("no info record under %s: %v", opSizeSections, f.log.logger.Records())
}

func TestSizeSectionsSurfacesAFailedWriteAtError(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.setSectionHeightsErr = errors.New("disk I/O error")

	// Act
	err := f.verbs.SizeSections(context.Background(), []wsm.SectionHeightChange{{Section: wsm.BandBacklog, Height: wsm.SizedHeight(1)}})

	// Assert
	if err == nil {
		t.Fatal("a failed height write was answered as success")
	}
	if !loggedAtError(f, opSizeSections) {
		t.Fatal("the failed write was not recorded at error")
	}
	if f.db.view != nil {
		t.Fatalf("view = %+v after a failed write, want it untouched", *f.db.view)
	}
	if len(f.sidebar.registries) != 0 {
		t.Fatalf("roster republications = %d, want none for a failed write", len(f.sidebar.registries))
	}
}

func TestShowSectionRecordsTheSectionAndRepublishesTheRoster(t *testing.T) {
	tests := []struct {
		name    string
		section wsm.ShownSection
	}{{"open", wsm.ShowsOpen}, {"recently merged", wsm.ShowsRecentlyMerged}, {"backlog", wsm.ShowsBacklog}}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)

			// Act
			err := f.verbs.ShowSection(context.Background(), tt.section)

			// Assert
			if err != nil {
				t.Fatalf("ShowSection: %v", err)
			}
			if len(f.sidebar.registries) != 1 {
				t.Fatalf("roster republications = %d, want exactly one", len(f.sidebar.registries))
			}
			if got := f.sidebar.registries[0].View.Shown; got != tt.section {
				t.Fatalf("republished shown section = %v, want %v", got, tt.section)
			}
		})
	}
}

func TestShowSectionSurfacesAFailedWriteAtError(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.db.setShownErr = errors.New("disk I/O error")

	// Act
	err := f.verbs.ShowSection(context.Background(), wsm.ShowsBacklog)

	// Assert
	if err == nil {
		t.Fatal("a failed write was answered as success")
	}
	if !loggedAtError(f, opShowSection) {
		t.Fatal("the failed write was not recorded at error")
	}
	if len(f.sidebar.registries) != 0 {
		t.Fatalf("roster republications = %d, want none for a failed write", len(f.sidebar.registries))
	}
}
