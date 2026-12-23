package wsm

import (
	"context"
	"errors"
	"slices"
	"testing"
	"time"
	"zettel/daemon/internal/sqlrows"
)

// productionRepo is a repository key for the production check tests, and
// its normalized form.
func productionRepo(t *testing.T) (RepoKey, RepoKey) {
	t.Helper()
	repo := RepoKey(t.TempDir())
	key, err := normalizeRepoKey(repo)
	if err != nil {
		t.Fatal(err)
	}
	return repo, key
}

// readThrough records that REPO's last deploy check read through AT.
func readThrough(t *testing.T, s *store, key RepoKey, at time.Time) {
	t.Helper()
	if _, err := s.db().ExecContext(context.Background(),
		`INSERT INTO merge_queue_repos (repo_key, paused, checked_through) VALUES (?, 0, ?)
		 ON CONFLICT(repo_key) DO UPDATE SET checked_through = excluded.checked_through`, string(key), sqlrows.Nanos(at)); err != nil {
		t.Fatal(err)
	}
}

// toldCheck owes, makes due and tells the span ending UNTIL.
func toldCheck(t *testing.T, s *store, repo RepoKey, until time.Time) {
	t.Helper()
	ctx := context.Background()
	if _, owed, err := s.OweProductionCheck(ctx, repo, until, ""); err != nil || owed != ProductionSpanOwed {
		t.Fatalf("OweProductionCheck = (%v, %v)", owed, err)
	}
	if _, err := s.MarkProductionChecksDue(ctx, repo, until.Add(time.Minute)); err != nil {
		t.Fatal(err)
	}
	if told, err := s.MarkProductionCheckPrompted(ctx, repo, until, until.Add(2*time.Minute), "turn-1"); err != nil || !told {
		t.Fatalf("MarkProductionCheckPrompted = (%v, %v)", told, err)
	}
}

func TestAProductionSpanRunsFromTheLastReadToTheLanding(t *testing.T) {
	cases := []struct {
		name string
		// read is how long before the landing the last deploy check read
		// to; zero for a repository never checked.
		read time.Duration
		// lastSpan is how long before the landing the previous production
		// span ended; zero for none.
		lastSpan time.Duration
		// priorDeploy is how long before the landing the deploy before it
		// began; zero for none.
		priorDeploy time.Duration
		// wantSince is how long before the landing the span starts; zero
		// for no span owed.
		wantSince time.Duration
	}{
		{name: "a span starts where the last deploy check read to", read: time.Hour, wantSince: time.Hour},
		{name: "a span starts where the previous span ended when that is later", read: 2 * time.Hour, lastSpan: 30 * time.Minute, wantSince: 30 * time.Minute},
		{name: "a repository no check read starts at the deploy before", priorDeploy: 90 * time.Minute, wantSince: 90 * time.Minute},
		{name: "a repository with no earlier deploy owes no span"},
		{name: "a landing that began before the last read owes no span", read: -time.Minute},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ctx := context.Background()
			repo, key := productionRepo(t)
			landing := instant.Add(3 * time.Hour)
			if tc.read != 0 {
				readThrough(t, s, key, landing.Add(-tc.read))
			}
			if tc.priorDeploy != 0 {
				if _, err := s.db().ExecContext(ctx, `INSERT INTO log_site_deploys (started_at) VALUES (?)`, sqlrows.Nanos(landing.Add(-tc.priorDeploy))); err != nil {
					t.Fatal(err)
				}
			}
			if tc.lastSpan != 0 {
				if _, owed, err := s.OweProductionCheck(ctx, repo, landing.Add(-tc.lastSpan), ""); err != nil || owed != ProductionSpanOwed {
					t.Fatalf("the previous span = (%v, %v)", owed, err)
				}
			}

			// Act
			check, owed, err := s.OweProductionCheck(ctx, repo, landing, "0.2.0")

			// Assert
			if err != nil || (owed == ProductionSpanOwed) != (tc.wantSince != 0) {
				t.Fatalf("OweProductionCheck = (%+v, %v, %v), want owed %v", check, owed, err, tc.wantSince != 0)
			}
			if owed == ProductionSpanOwed && (!check.Since.Equal(landing.Add(-tc.wantSince)) || !check.Until.Equal(landing) || check.Version != "0.2.0") {
				t.Fatalf("the span = %+v, want %v through %v at 0.2.0", check, landing.Add(-tc.wantSince), landing)
			}
		})
	}
}

func TestAProductionCheckIsToldOnlyOnceDue(t *testing.T) {
	// Arrange: two spans owed, neither due.
	s, _ := testStore(t)
	ctx := context.Background()
	repo, key := productionRepo(t)
	readThrough(t, s, key, instant)
	first, second := instant.Add(time.Hour), instant.Add(2*time.Hour)
	for _, until := range []time.Time{first, second} {
		if _, owed, err := s.OweProductionCheck(ctx, repo, until, ""); err != nil || owed != ProductionSpanOwed {
			t.Fatalf("OweProductionCheck = (%v, %v)", owed, err)
		}
	}
	before, err := s.ProductionCheckOf(ctx, repo)
	if err != nil {
		t.Fatal(err)
	}

	// Act
	n, err := s.MarkProductionChecksDue(ctx, repo, second.Add(time.Minute))
	after, err2 := s.ProductionCheckOf(ctx, repo)

	// Assert: nothing is told before its landing's deploy ends, and then the
	// oldest span first.
	if before != nil {
		t.Fatalf("before any deploy ended the check to decide = %+v, want none", before)
	}
	if err != nil || err2 != nil || n != 2 || after == nil || !after.Until.Equal(first) || after.DueAt == nil {
		t.Fatalf("after = (%+v, %d, %v, %v), want both due and the first to decide", after, n, err, err2)
	}
}

func TestAProductionCheckComparesAgainstTheSpanBefore(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ctx := context.Background()
	repo, key := productionRepo(t)
	readThrough(t, s, key, instant)
	first, second := instant.Add(time.Hour), instant.Add(2*time.Hour)
	for _, until := range []time.Time{first, second} {
		if _, _, err := s.OweProductionCheck(ctx, repo, until, ""); err != nil {
			t.Fatal(err)
		}
	}

	// Act
	before, found, err := s.PreviousProductionSpan(ctx, repo, second)
	none, foundNone, err2 := s.PreviousProductionSpan(ctx, repo, first)

	// Assert
	if err != nil || !found || !before.Since.Equal(instant) || !before.Until.Equal(first) {
		t.Fatalf("the span before the second = (%+v, %v, %v), want the first", before, found, err)
	}
	if err2 != nil || foundNone {
		t.Fatalf("the span before the first = (%+v, %v, %v), want none", none, foundNone, err2)
	}
}

func TestAProductionDecisionRecordsItsChildrenAndTheirSites(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ctx := context.Background()
	repo, key := productionRepo(t)
	readThrough(t, s, key, instant)
	until := instant.Add(time.Hour)
	toldCheck(t, s, repo, until)
	a, b := testWorkspaceNamed(t, s, "child-a"), testWorkspaceNamed(t, s, "child-b")

	// Act
	err := s.DecideProductionCheck(ctx, repo, until, until.Add(time.Hour), ProductionDispatched, "two fixes", []ProductionChild{
		{Workspace: a.ID, Kind: ProductionRemediation, Sites: []string{"aaaaaaaaaaaa", "bbbbbbbbbbbb"}},
		{Workspace: b.ID, Kind: ProductionInvestigation, Sites: []string{"cccccccccccc"}},
	})

	// Assert
	owned, err2 := s.OwnedSites(ctx, repo)
	children, err3 := s.ProductionChildrenOf(ctx, repo)
	next, err4 := s.ProductionCheckOf(ctx, repo)
	if err != nil || err2 != nil || err3 != nil || err4 != nil {
		t.Fatalf("errors = %v, %v, %v, %v", err, err2, err3, err4)
	}
	if owned["aaaaaaaaaaaa"] != a.ID || owned["bbbbbbbbbbbb"] != a.ID || owned["cccccccccccc"] != b.ID || len(owned) != 3 {
		t.Fatalf("owned sites = %v, want a's two and b's one", owned)
	}
	if len(children) != 2 || children[0].Kind != ProductionRemediation || children[1].Kind != ProductionInvestigation || !slices.Equal(children[0].Sites, []string{"aaaaaaaaaaaa", "bbbbbbbbbbbb"}) {
		t.Fatalf("children = %+v, want a remediation and an investigation with their sites", children)
	}
	if next != nil {
		t.Fatalf("the check to decide after the decision = %+v, want none", next)
	}
}

func TestAProductionDecisionIsRefusedWhole(t *testing.T) {
	cases := []struct {
		name string
		// held is a site an open child already owns before the decision.
		held string
		// sites are each dispatched child's sites.
		sites [][]string
		// told is whether the check was told before the decision.
		told bool
		// wantErr checks the refusal.
		wantErr func(error) bool
	}{
		{
			name: "a site an open child owns", held: "aaaaaaaaaaaa", sites: [][]string{{"aaaaaaaaaaaa"}}, told: true,
			wantErr: func(err error) bool { var e *SiteOwnedError; return errors.As(err, &e) && e.Holder != "" },
		},
		{
			name: "a site two children name", sites: [][]string{{"bbbbbbbbbbbb"}, {"bbbbbbbbbbbb"}}, told: true,
			wantErr: func(err error) bool {
				var e *SiteOwnedError
				return errors.As(err, &e) && e.Holder == "" && e.Index == 1
			},
		},
		{
			name: "a check never told", sites: [][]string{{"cccccccccccc"}},
			wantErr: func(err error) bool { return errors.Is(err, ErrNoProductionCheckOwed) },
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ctx := context.Background()
			repo, key := productionRepo(t)
			if tc.held != "" {
				readThrough(t, s, key, instant.Add(-time.Hour))
				toldCheck(t, s, repo, instant)
				holder := testWorkspaceNamed(t, s, "holder")
				if err := s.DecideProductionCheck(ctx, repo, instant, instant, ProductionDispatched, "held", []ProductionChild{{Workspace: holder.ID, Kind: ProductionRemediation, Sites: []string{tc.held}}}); err != nil {
					t.Fatal(err)
				}
			}
			readThrough(t, s, key, instant)
			until := instant.Add(time.Hour)
			if tc.told {
				toldCheck(t, s, repo, until)
			} else if _, _, err := s.OweProductionCheck(ctx, repo, until, ""); err != nil {
				t.Fatal(err)
			}
			var children []ProductionChild
			for i, sites := range tc.sites {
				ws := testWorkspaceNamed(t, s, "child-"+string(rune('a'+i)))
				children = append(children, ProductionChild{Workspace: ws.ID, Kind: ProductionRemediation, Sites: sites})
			}
			ownedBefore, _ := s.OwnedSites(ctx, repo)

			// Act
			err := s.DecideProductionCheck(ctx, repo, until, until, ProductionDispatched, "refused", children)

			// Assert: refused, and nothing of it was recorded.
			ownedAfter, _ := s.OwnedSites(ctx, repo)
			open, _ := s.ProductionChildrenOf(ctx, repo)
			if !tc.wantErr(err) || len(ownedAfter) != len(ownedBefore) || len(open) != len(ownedBefore) {
				t.Fatalf("DecideProductionCheck = %v, owned %v (before %v), open %d; want the refusal and nothing recorded", err, ownedAfter, ownedBefore, len(open))
			}
		})
	}
}

func TestApprovedProductionChildrenAreRecordedApartFromAnyCheck(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ctx := context.Background()
	repo, key := productionRepo(t)
	readThrough(t, s, key, instant)
	until := instant.Add(time.Hour)
	toldCheck(t, s, repo, until)
	child := testWorkspaceNamed(t, s, "child-a")
	at := until.Add(time.Minute)

	// Act
	err := s.RecordApprovedProductionChildren(ctx, repo, at, []ProductionChild{{Workspace: child.ID, Kind: ProductionInvestigation, Sites: []string{"aaaaaaaaaaaa"}}})

	// Assert: the child and its site are recorded, its check is its own
	// dispatch, and the told span is still owed.
	owned, err2 := s.OwnedSites(ctx, repo)
	children, err3 := s.ProductionChildrenOf(ctx, repo)
	owed, err4 := s.ProductionCheckOf(ctx, repo)
	if err != nil || err2 != nil || err3 != nil || err4 != nil {
		t.Fatalf("errors = %v, %v, %v, %v", err, err2, err3, err4)
	}
	if owned["aaaaaaaaaaaa"] != child.ID || len(children) != 1 || !children[0].Check.Equal(at) || !children[0].DispatchedAt.Equal(at) {
		t.Fatalf("owned %v, children %+v; want the child owning its site, checked and dispatched at %v", owned, children, at)
	}
	if owed == nil || !owed.Until.Equal(until) {
		t.Fatalf("the check owed after the approved dispatch = %+v, want the told span ending %v", owed, until)
	}
}

func TestApprovedProductionChildrenAreRefusedWhole(t *testing.T) {
	cases := []struct {
		name string
		// held is a site an open child owns before the dispatch.
		held string
		// sites are each approved child's sites.
		sites [][]string
		// wantErr checks the refusal.
		wantErr func(error) bool
		// wantLogged is the ERROR record the refusal leaves, empty for none.
		wantLogged string
	}{
		{
			name: "a site an open child owns", held: "aaaaaaaaaaaa", sites: [][]string{{"aaaaaaaaaaaa"}},
			wantErr: func(err error) bool { var e *SiteOwnedError; return errors.As(err, &e) && e.Holder != "" },
		},
		{
			name: "a site two children name", sites: [][]string{{"bbbbbbbbbbbb"}, {"bbbbbbbbbbbb"}},
			wantErr: func(err error) bool {
				var e *SiteOwnedError
				return errors.As(err, &e) && e.Holder == "" && e.Index == 1
			},
		},
		{
			name: "no child", sites: nil,
			wantErr:    func(err error) bool { return err != nil },
			wantLogged: "refused an approved production dispatch naming no child",
		},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)
			ctx := context.Background()
			repo, _ := productionRepo(t)
			if tc.held != "" {
				holder := testWorkspaceNamed(t, s, "holder")
				if err := s.RecordApprovedProductionChildren(ctx, repo, instant, []ProductionChild{{Workspace: holder.ID, Kind: ProductionRemediation, Sites: []string{tc.held}}}); err != nil {
					t.Fatal(err)
				}
			}
			var children []ProductionChild
			for i, sites := range tc.sites {
				ws := testWorkspaceNamed(t, s, "child-"+string(rune('a'+i)))
				children = append(children, ProductionChild{Workspace: ws.ID, Kind: ProductionRemediation, Sites: sites})
			}
			ownedBefore, _ := s.OwnedSites(ctx, repo)

			// Act
			err := s.RecordApprovedProductionChildren(ctx, repo, instant.Add(time.Hour), children)

			// Assert: refused, and nothing of it was recorded.
			ownedAfter, _ := s.OwnedSites(ctx, repo)
			open, _ := s.ProductionChildrenOf(ctx, repo)
			if !tc.wantErr(err) || len(ownedAfter) != len(ownedBefore) || len(open) != len(ownedBefore) {
				t.Fatalf("RecordApprovedProductionChildren = %v, owned %v (before %v), open %d; want the refusal and nothing recorded", err, ownedAfter, ownedBefore, len(open))
			}
			if tc.wantLogged != "" && !hasRecord(log, "error", "daemon.wsm.record_approved_production_children", tc.wantLogged) {
				t.Fatalf("records = %v, want the ERROR %q", log.Records(), tc.wantLogged)
			}
		})
	}
}

func TestAFoldMovesTheFoldedChildsSitesToTheSurvivor(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ctx := context.Background()
	repo, key := productionRepo(t)
	readThrough(t, s, key, instant)
	until := instant.Add(time.Hour)
	toldCheck(t, s, repo, until)
	a, b := testWorkspaceNamed(t, s, "child-a"), testWorkspaceNamed(t, s, "child-b")
	if err := s.DecideProductionCheck(ctx, repo, until, until, ProductionDispatched, "two", []ProductionChild{
		{Workspace: a.ID, Kind: ProductionRemediation, Sites: []string{"aaaaaaaaaaaa"}},
		{Workspace: b.ID, Kind: ProductionRemediation, Sites: []string{"bbbbbbbbbbbb"}},
	}); err != nil {
		t.Fatal(err)
	}

	// Act
	err := s.FoldProductionChild(ctx, a.ID, b.ID, until.Add(time.Hour))

	// Assert
	owned, _ := s.OwnedSites(ctx, repo)
	folded, _, _ := s.ProductionChildOf(ctx, a.ID)
	if err != nil || owned["aaaaaaaaaaaa"] != b.ID || owned["bbbbbbbbbbbb"] != b.ID || folded.Ending != ProductionChildFolded || folded.Open() {
		t.Fatalf("fold = %v, owned %v, folded child %+v; want both sites the survivor's and the folded child ended", err, owned, folded)
	}
	if folded.FoldedInto == nil || *folded.FoldedInto != b.ID {
		t.Fatalf("folded into = %v, want %s", folded.FoldedInto, b.ID)
	}
	folds, err := s.FoldedChildren(ctx)
	if err != nil || len(folds) != 1 || folds[a.ID] != b.ID {
		t.Fatalf("FoldedChildren = %v, %v; want %s folded into %s", folds, err, a.ID, b.ID)
	}
	children, err := s.ProductionChildrenOpenSince(ctx, repo, until)
	if err != nil || len(children) != 2 || !slices.Equal(children[0].Named, []string{"aaaaaaaaaaaa"}) || !slices.Equal(children[1].Named, []string{"aaaaaaaaaaaa", "bbbbbbbbbbbb"}) {
		t.Fatalf("children = %+v, %v; want the folded child keeping its site and the survivor given both", children, err)
	}
}

func TestAFoldIsRefusedForAnythingButTwoOpenChildren(t *testing.T) {
	cases := []struct {
		name string
		// folded and surviving pick the fold's sides from the open child,
		// a stranger, and an ended child.
		folded, surviving string
	}{
		{name: "a child folded into itself", folded: "open", surviving: "open"},
		{name: "a workspace that is no child", folded: "stranger", surviving: "open"},
		{name: "a survivor that is no child", folded: "open", surviving: "stranger"},
		{name: "a child that already ended", folded: "ended", surviving: "open"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ctx := context.Background()
			repo, key := productionRepo(t)
			readThrough(t, s, key, instant)
			until := instant.Add(time.Hour)
			toldCheck(t, s, repo, until)
			named := map[string]WorkspaceID{
				"open": testWorkspaceNamed(t, s, "open").ID, "stranger": testWorkspaceNamed(t, s, "stranger").ID, "ended": testWorkspaceNamed(t, s, "ended").ID,
			}
			if err := s.DecideProductionCheck(ctx, repo, until, until, ProductionDispatched, "two", []ProductionChild{
				{Workspace: named["open"], Kind: ProductionRemediation, Sites: []string{"aaaaaaaaaaaa"}},
				{Workspace: named["ended"], Kind: ProductionRemediation, Sites: []string{"bbbbbbbbbbbb"}},
			}); err != nil {
				t.Fatal(err)
			}
			if _, err := s.EndProductionChild(ctx, named["ended"], ProductionChildClosed, until); err != nil {
				t.Fatal(err)
			}

			// Act
			err := s.FoldProductionChild(ctx, named[tc.folded], named[tc.surviving], until.Add(time.Hour))

			// Assert
			owned, _ := s.OwnedSites(ctx, repo)
			if !errors.Is(err, ErrNotFoldable) || owned["aaaaaaaaaaaa"] != named["open"] {
				t.Fatalf("fold = %v, owned %v; want ErrNotFoldable and nothing moved", err, owned)
			}
		})
	}
}

func TestAnEndedChildReleasesItsSites(t *testing.T) {
	cases := []struct {
		name      string
		how       ProductionChildEnding
		wantFixed bool
	}{
		{name: "a landed child's sites are recorded fixed", how: ProductionChildLanded, wantFixed: true},
		{name: "a closed child's sites are released unfixed", how: ProductionChildClosed},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ctx := context.Background()
			repo, key := productionRepo(t)
			readThrough(t, s, key, instant)
			until := instant.Add(time.Hour)
			toldCheck(t, s, repo, until)
			child := testWorkspaceNamed(t, s, "child")
			if err := s.DecideProductionCheck(ctx, repo, until, until, ProductionDispatched, "one", []ProductionChild{{Workspace: child.ID, Kind: ProductionRemediation, Sites: []string{"aaaaaaaaaaaa"}}}); err != nil {
				t.Fatal(err)
			}
			at := until.Add(time.Hour)

			// Act
			ended, err := s.EndProductionChild(ctx, child.ID, tc.how, at)
			again, err2 := s.EndProductionChild(ctx, child.ID, tc.how, at)

			// Assert
			owned, _ := s.OwnedSites(ctx, repo)
			fixed, _ := s.FixedSites(ctx, repo)
			gotFixed := len(fixed) == 1 && fixed[0].Site == "aaaaaaaaaaaa" && fixed[0].Workspace == child.ID && fixed[0].LandedAt.Equal(at)
			if err != nil || err2 != nil || !ended || again || len(owned) != 0 || gotFixed != tc.wantFixed || (!tc.wantFixed && len(fixed) != 0) {
				t.Fatalf("ended %v then %v (%v, %v), owned %v, fixed %+v; want it ended once, its sites released, fixed %v", ended, again, err, err2, owned, fixed, tc.wantFixed)
			}
		})
	}
}

func TestProductionChildrenOpenSinceAnswersTheChildrenOpenDuringASpan(t *testing.T) {
	// Arrange: three children of one dispatch. One is still open, one ended
	// before the span began, and one ended inside it.
	s, _ := testStore(t)
	ctx := context.Background()
	repo, key := productionRepo(t)
	readThrough(t, s, key, instant)
	until := instant.Add(time.Hour)
	toldCheck(t, s, repo, until)
	open, early, late := testWorkspaceNamed(t, s, "child-open"), testWorkspaceNamed(t, s, "child-early"), testWorkspaceNamed(t, s, "child-late")
	if err := s.DecideProductionCheck(ctx, repo, until, until, ProductionDispatched, "three", []ProductionChild{
		{Workspace: open.ID, Kind: ProductionRemediation, Sites: []string{"aaaaaaaaaaaa"}},
		{Workspace: early.ID, Kind: ProductionInvestigation, Sites: []string{"bbbbbbbbbbbb"}},
		{Workspace: late.ID, Kind: ProductionRemediation, Sites: []string{"cccccccccccc"}},
	}); err != nil {
		t.Fatal(err)
	}
	spanSince := until.Add(2 * time.Hour)
	if _, err := s.EndProductionChild(ctx, early.ID, ProductionChildClosed, spanSince.Add(-time.Second)); err != nil {
		t.Fatal(err)
	}
	if _, err := s.EndProductionChild(ctx, late.ID, ProductionChildLanded, spanSince); err != nil {
		t.Fatal(err)
	}

	// Act
	got, err := s.ProductionChildrenOpenSince(ctx, repo, spanSince)

	// Assert: the open one and the one ended at the span's start, in
	// dispatch order, the landed one keeping the site it no longer owns.
	if err != nil || len(got) != 2 || got[0].Workspace != open.ID || got[1].Workspace != late.ID {
		t.Fatalf("ProductionChildrenOpenSince = %+v, %v; want the open child and the one ended inside the span", got, err)
	}
	if got[1].Ending != ProductionChildLanded || got[1].EndedAt == nil || !got[1].EndedAt.Equal(spanSince) || len(got[1].Sites) != 0 || !slices.Equal(got[1].Named, []string{"cccccccccccc"}) {
		t.Fatalf("landed child = %+v, want landed at the span's start, owning nothing, named its site", got[1])
	}
	if !slices.Equal(got[0].Sites, []string{"aaaaaaaaaaaa"}) || !slices.Equal(got[0].Named, []string{"aaaaaaaaaaaa"}) || got[0].FoldedInto != nil {
		t.Fatalf("open child = %+v, want it owning and named its site", got[0])
	}
}

func TestAProductionChildFoldedIntoNoneIsACorruptRow(t *testing.T) {
	// Arrange: a folded child the store holds with no survivor.
	s, _ := testStore(t)
	ctx := context.Background()
	repo, key := productionRepo(t)
	readThrough(t, s, key, instant)
	until := instant.Add(time.Hour)
	toldCheck(t, s, repo, until)
	child := testWorkspaceNamed(t, s, "child")
	if err := s.DecideProductionCheck(ctx, repo, until, until, ProductionDispatched, "one", []ProductionChild{{Workspace: child.ID, Kind: ProductionRemediation, Sites: []string{"aaaaaaaaaaaa"}}}); err != nil {
		t.Fatal(err)
	}
	corrupt(t, s, `UPDATE production_children SET ending = 'folded', ended_at = 1 WHERE workspace_id = ?`, child.ID)

	// Act
	_, err := s.ProductionChildrenOpenSince(ctx, repo, time.Unix(0, 0))

	// Assert
	var decode *DecodeError
	if !errors.As(err, &decode) || decode.Field != "folded_into" {
		t.Fatalf("ProductionChildrenOpenSince = %v, want a folded_into decode error", err)
	}
}

func TestACrashsSpanIsDroppedSoTheSpanRunsOn(t *testing.T) {
	// Arrange: a span owed by a deploy that turned out to be a crash's.
	s, _ := testStore(t)
	ctx := context.Background()
	repo, key := productionRepo(t)
	readThrough(t, s, key, instant)
	crash := instant.Add(time.Hour)
	if _, owed, err := s.OweProductionCheck(ctx, repo, crash, ""); err != nil || owed != ProductionSpanOwed {
		t.Fatalf("OweProductionCheck = (%v, %v)", owed, err)
	}

	// Act
	dropped, err := s.DropProductionCheck(ctx, repo, crash)
	next, owed, err2 := s.OweProductionCheck(ctx, repo, instant.Add(2*time.Hour), "")

	// Assert: the next span starts where the dropped one did.
	if err != nil || err2 != nil || !dropped || owed != ProductionSpanOwed || !next.Since.Equal(instant) {
		t.Fatalf("dropped %v (%v), next %+v owed %v (%v); want the next span from %v", dropped, err, next, owed, err2, instant)
	}
}

func TestAnUnansweredCheckIsRecordedOnlyAfterItsResumption(t *testing.T) {
	cases := []struct {
		name    string
		resumed bool
		wantErr bool
	}{
		{name: "a resumed check is recorded unanswered", resumed: true},
		{name: "a check never resumed is not", wantErr: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ctx := context.Background()
			repo, key := productionRepo(t)
			readThrough(t, s, key, instant)
			until := instant.Add(time.Hour)
			toldCheck(t, s, repo, until)
			if tc.resumed {
				if _, err := s.MarkProductionCheckResumed(ctx, repo, until, "turn-2"); err != nil {
					t.Fatal(err)
				}
			}

			// Act
			err := s.DecideProductionCheck(ctx, repo, until, until.Add(time.Hour), ProductionUnanswered, "decided nothing", nil)

			// Assert
			next, _ := s.ProductionCheckOf(ctx, repo)
			if (err != nil) != tc.wantErr || (next == nil) == tc.wantErr {
				t.Fatalf("DecideProductionCheck = %v, still to decide %+v; want error %v", err, next, tc.wantErr)
			}
		})
	}
}

func TestFoldedChildrenRefusesAFoldNamingNoSurvivor(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ctx := context.Background()
	repo, key := productionRepo(t)
	readThrough(t, s, key, instant)
	until := instant.Add(time.Hour)
	toldCheck(t, s, repo, until)
	child := testWorkspaceNamed(t, s, "child")
	if err := s.DecideProductionCheck(ctx, repo, until, until, ProductionDispatched, "one", []ProductionChild{{Workspace: child.ID, Kind: ProductionRemediation, Sites: []string{"aaaaaaaaaaaa"}}}); err != nil {
		t.Fatal(err)
	}
	corrupt(t, s, `UPDATE production_children SET ending = 'folded', ended_at = 1 WHERE workspace_id = ?`, child.ID)

	// Act
	_, err := s.FoldedChildren(ctx)

	// Assert
	var decode *DecodeError
	if !errors.As(err, &decode) || decode.Field != "folded_into" {
		t.Fatalf("FoldedChildren = %v, want a folded_into decode error", err)
	}
}

func TestAToldProductionCheckNamesTheWorkspaceItsTurnBelongsTo(t *testing.T) {
	cases := []struct {
		name      string
		submitted bool
		want      bool
	}{
		{name: "a turn submitted names its workspace", submitted: true, want: true},
		{name: "a turn never submitted names none", submitted: false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			repo, key := productionRepo(t)
			readThrough(t, s, key, instant)
			until := instant.Add(time.Hour)
			toldCheck(t, s, repo, until)
			if tc.submitted {
				if err := s.PutTurn(context.Background(), Turn{ID: "turn-1", Workspace: ws.ID, Text: "the span", Origin: "production", StartedAt: until}); err != nil {
					t.Fatalf("PutTurn: %v", err)
				}
			}

			// Act
			c, err := s.ProductionCheckOf(context.Background(), repo)

			// Assert
			want := WorkspaceID("")
			if tc.want {
				want = ws.ID
			}
			if err != nil || c == nil || c.TurnWorkspace != want {
				t.Fatalf("ProductionCheckOf = (%+v, %v), want its turn's workspace %q", c, err, want)
			}
		})
	}
}

func TestRetellingAProductionCheckForgetsItWasTold(t *testing.T) {
	cases := []struct {
		name       string
		until      time.Duration
		wantRetold bool
	}{
		{name: "the told check is forgotten as told", wantRetold: true},
		{name: "a span no undecided check ends retells nothing", until: time.Hour},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			repo, key := productionRepo(t)
			readThrough(t, s, key, instant)
			until := instant.Add(time.Hour)
			toldCheck(t, s, repo, until)

			// Act
			retold, err := s.RetellProductionCheck(context.Background(), repo, until.Add(tc.until))

			// Assert
			if err != nil || retold != tc.wantRetold {
				t.Fatalf("RetellProductionCheck = (%v, %v), want %v", retold, err, tc.wantRetold)
			}
			c, err := s.ProductionCheckOf(context.Background(), repo)
			if err != nil || c == nil || c.Prompted() == tc.wantRetold || (tc.wantRetold && (c.Turn != "" || c.Resumed)) {
				t.Fatalf("ProductionCheckOf = (%+v, %v), want told %v", c, err, !tc.wantRetold)
			}
		})
	}
}
