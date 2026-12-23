package landingreports

import (
	"context"
	"errors"
	"testing"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
)

// takingDB answers TakeDeployedLandings with taken, or err, and records the
// coveredOnly it was asked with.
type takingDB struct {
	wsm.DB
	taken       []wsm.UndeployedLanding
	err         error
	coveredOnly []bool
}

func (d *takingDB) TakeDeployedLandings(_ context.Context, coveredOnly bool) ([]wsm.UndeployedLanding, error) {
	d.coveredOnly = append(d.coveredOnly, coveredOnly)
	return d.taken, d.err
}

func TestADeployEndSettlesTheLandingsItCarriesAndTellsNobody(t *testing.T) {
	tests := []struct {
		name        string
		coveredOnly bool
		deployErr   error
	}{
		{name: "a deploy's own end settles only the covered landings", coveredOnly: true},
		{name: "a fresh boot settles every landing"},
		{name: "a failed deploy settles its landings too", coveredOnly: true, deployErr: errors.New("the build failed")},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			db := &takingDB{taken: []wsm.UndeployedLanding{{MergeWorkspace: "ws-1"}, {MergeWorkspace: "ws-2"}}}
			logs := dlog.NewTestSurfaces()
			s := New(Deps{DB: db, Log: logs})

			// Act
			s.DeployEnded(context.Background(), tt.coveredOnly, tt.deployErr)

			// Assert
			if len(db.coveredOnly) != 1 || db.coveredOnly[0] != tt.coveredOnly {
				t.Fatalf("TakeDeployedLandings asked with %v, want once with coveredOnly %v", db.coveredOnly, tt.coveredOnly)
			}
			record, ok := dlog.FindRecord(logs.Records(), dlog.RecordQuery{Level: "info", Operation: op, Message: "the deploy's end settled the landings it carries"})
			if !ok || record.Context["landings"] != 2 || record.Context["deploy_failed"] != (tt.deployErr != nil) {
				t.Fatalf("records = %+v, want the settlement recorded with 2 landings and the deploy's outcome", logs.Records())
			}
		})
	}
}

func TestADeployEndWhoseLandingsCannotBeTakenIsRecordedAtError(t *testing.T) {
	// Arrange
	db := &takingDB{err: errors.New("disk full")}
	logs := dlog.NewTestSurfaces()
	s := New(Deps{DB: db, Log: logs})

	// Act
	s.DeployEnded(context.Background(), true, nil)

	// Assert
	if _, ok := dlog.FindRecord(logs.Records(), dlog.RecordQuery{Level: "error", Operation: op,
		Message: "could not take the landings the deploy carries; they stay waiting for the next deploy"}); !ok {
		t.Fatalf("records = %+v, want the failed take at error", logs.Records())
	}
}
