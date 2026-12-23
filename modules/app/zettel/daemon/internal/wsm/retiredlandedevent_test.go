package wsm

import (
	"context"
	"testing"

	"zettel/daemon/internal/dlog"
)

// landedSubscriptionsFixture is a layout-237 file holding one subscription
// per row of events, subscriber ws-sub-N following ws-followed.
func landedSubscriptionsFixture(t *testing.T, events []int) string {
	t.Helper()
	path := fixtureAt(t, 237)
	ids := []string{"ws-followed"}
	for i := range events {
		ids = append(ids, "ws-sub-"+string(rune('a'+i)))
	}
	for _, id := range ids {
		execRaw(t, path, `INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, closed, attention, is_current, created_at)
			VALUES (?, 'repo-1', '/tmp/' || ?, ?, ?, 'master', 0, 0, 0, 1)`, id, id, id, id)
	}
	for i, e := range events {
		execRaw(t, path, `INSERT INTO workspace_subscriptions (subscriber, followed, events, subscribed_at) VALUES (?, 'ws-followed', ?, 1)`,
			"ws-sub-"+string(rune('a'+i)), e)
	}
	return path
}

func TestTheRetiredLandedEventStepIsAdditiveWithARowRepair(t *testing.T) {
	// Arrange / Act
	step := migrationTo(t, 238)

	// Assert
	if step.Name != "retired_landed_event" || step.Kind != MigrationAdditive || step.Rewrite == nil || step.DDL != "" {
		t.Fatalf("migration 238 = %s (%v), want retired_landed_event, additive, a row repair alone", step.Name, step.Kind)
	}
}

func TestTheRetiredLandedEventStepRewritesTheLandedBitToTheDeployedBit(t *testing.T) {
	const landed, closed, deployed, turnEnded = 1 << 4, 1 << 5, 1 << 7, 1 << 2
	tests := []struct {
		name string
		held int
		want int
	}{
		{name: "landed alone", held: landed, want: deployed},
		{name: "landed beside another event", held: landed | closed, want: deployed | closed},
		{name: "landed beside deployed", held: landed | deployed, want: deployed},
		{name: "no landed bit", held: turnEnded | closed, want: turnEnded | closed},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			path := landedSubscriptionsFixture(t, []int{tt.held})

			// Act
			handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
			if err != nil {
				t.Fatalf("Open on a layout-237 database: %v", err)
			}
			handle.Close()

			// Assert
			if got := rawScalar[int](t, path, `SELECT events FROM workspace_subscriptions WHERE subscriber = 'ws-sub-a'`); got != tt.want {
				t.Fatalf("events = %b, want %b", got, tt.want)
			}
		})
	}
}

func TestTheRetiredLandedEventStepRecordsHowManySubscriptionsItRewrote(t *testing.T) {
	// Arrange
	path := landedSubscriptionsFixture(t, []int{1 << 4, 1 << 4, 1 << 5})
	log := dlog.NewTestLogger()

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(log))
	if err != nil {
		t.Fatalf("Open on a layout-237 database: %v", err)
	}
	handle.Close()

	// Assert
	if record, ok := recordFor(log, "daemon.wsm.open", "info", "rewrote every workspace subscription that named the retired landed event to name deployed"); !ok || record.Context["rewritten"] != int64(2) {
		t.Fatalf("records = %v, want the repair recorded with its 2 rows", log.Records())
	}
}
