package wsm

import (
	"context"
	"testing"
	"time"
)

// aFixerTurn is a fixer's brief for a dispatch a test records.
var aFixerTurn = FixerTurn{ID: "turn-fixer", Brief: "fix the deploy's problems", Origin: 1}

// fixerTurnOf reads the fixer's brief REPO's owed check records.
func fixerTurnOf(t *testing.T, s *store, repo RepoKey) FixerTurn {
	t.Helper()
	m, err := s.DeployCheckOf(context.Background(), repo)
	if err != nil || m == nil {
		t.Fatalf("DeployCheckOf = (%+v, %v), want a check owed", m, err)
	}
	return m.FixerTurn
}

func TestADispatchRecordsTheFixersBriefWithIt(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	repo := RepoKey(t.TempDir())
	oweAt(t, s, repo, instant)

	// Act
	dispatchAt(t, s, repo, instant)

	// Assert
	if got := fixerTurnOf(t, s, repo); got != aFixerTurn {
		t.Fatalf("FixerTurn = %+v, want %+v", got, aFixerTurn)
	}
}

func TestAFixersBriefMustNameItsTurnAndText(t *testing.T) {
	tests := []struct {
		name string
		turn FixerTurn
	}{
		{name: "no turn", turn: FixerTurn{Brief: "fix it"}},
		{name: "no text", turn: FixerTurn{ID: "turn-1"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)
			ctx := context.Background()
			repo := RepoKey(t.TempDir())
			oweAt(t, s, repo, instant)

			// Act
			dispatched, dispatchErr := s.DispatchDeployCheck(ctx, repo, instant, instant, tt.turn)
			recorded, recordErr := s.RecordFixerTurn(ctx, repo, instant, tt.turn)

			// Assert
			m, _ := s.DeployCheckOf(ctx, repo)
			if dispatched || dispatchErr == nil || recorded || recordErr == nil || m.Dispatched || m.FixerTurn != (FixerTurn{}) {
				t.Fatalf("DispatchDeployCheck = (%v, %v), RecordFixerTurn = (%v, %v), check %+v; want both refused and nothing written", dispatched, dispatchErr, recorded, recordErr, m)
			}
			if len(log.Records()) == 0 {
				t.Fatal("want the refusals recorded")
			}
		})
	}
}

func TestRecordFixerTurn(t *testing.T) {
	later := FixerTurn{ID: "turn-later", Brief: "the gate failed; fix it", Origin: 2}
	tests := []struct {
		name     string
		dispatch bool
		owed     time.Time
		want     bool
		wantTurn FixerTurn
	}{
		{name: "a dispatched check takes the lead's later brief", dispatch: true, owed: instant, want: true, wantTurn: later},
		{name: "a check with no fix dispatched records none", owed: instant},
		{name: "an older deploy's check records nothing on the newer", dispatch: true, owed: instant.Add(-time.Minute), wantTurn: aFixerTurn},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			repo := RepoKey(t.TempDir())
			oweAt(t, s, repo, instant)
			if tt.dispatch {
				dispatchAt(t, s, repo, instant)
			}

			// Act
			got, err := s.RecordFixerTurn(context.Background(), repo, tt.owed, later)

			// Assert
			if err != nil || got != tt.want || fixerTurnOf(t, s, repo) != tt.wantTurn {
				t.Fatalf("RecordFixerTurn = (%v, %v), turn %+v; want %v, %+v", got, err, fixerTurnOf(t, s, repo), tt.want, tt.wantTurn)
			}
		})
	}
}

func TestANewerDeployCarriesTheFixersBriefOnlyWithTheDispatch(t *testing.T) {
	tests := []struct {
		name       string
		fixDeploys bool
		want       FixerTurn
	}{
		{name: "the fix's own deploy owes a check no fixer is dispatched for", fixDeploys: true},
		{name: "another deploy carries the dispatch and its brief on", want: aFixerTurn},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ctx := context.Background()
			repo := RepoKey(t.TempDir())
			oweAt(t, s, repo, instant)
			dispatchAt(t, s, repo, instant)
			if tt.fixDeploys {
				finishDeploying(t, s, repo, "remedy", instant.Add(30*time.Second))
				coverLandings(t, s)
			}

			// Act
			if _, err := s.OweDeployCheck(ctx, repo, instant.Add(time.Minute), ""); err != nil {
				t.Fatal(err)
			}

			// Assert
			if got := fixerTurnOf(t, s, repo); got != tt.want {
				t.Fatalf("FixerTurn = %+v, want %+v", got, tt.want)
			}
		})
	}
}

func TestAReleasedCheckForgetsTheFixersBrief(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ctx := context.Background()
	repo := RepoKey(t.TempDir())
	oweAt(t, s, repo, instant)
	dispatchAt(t, s, repo, instant)
	if _, err := s.ReleaseDeployCheck(ctx, repo, instant); err != nil {
		t.Fatal(err)
	}

	// Act
	oweAt(t, s, repo, instant.Add(time.Hour))

	// Assert
	if got := fixerTurnOf(t, s, repo); got != (FixerTurn{}) {
		t.Fatalf("FixerTurn = %+v, want none on a fresh check", got)
	}
}
