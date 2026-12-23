package wsm

import (
	"context"
	"strings"
	"testing"

	frontendv1 "zettel/proto/frontend/v1"

	"google.golang.org/protobuf/proto"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/feedorder"
)

// storedPromptCarrying is the stored row id and row of a prompt row of ws-1's
// root feed whose encoded row carries ORDER.
func storedPromptCarrying(t *testing.T, turn string, order *frontendv1.FeedRowOrder) (string, []byte) {
	t.Helper()
	id := feedid.Encode(feedid.Ref{WS: "ws-1", Feed: feedid.Feed{Root: true}, Row: feedid.RowKey{Kind: feedid.KindPrompt, ID: turn}})
	return id.GetValue(), marshalled(t, &frontendv1.FeedRow{Id: id, Order: order, Row: &frontendv1.FeedRow_UserPrompt{UserPrompt: &frontendv1.FeedUserPrompt{}}})
}

// storedAt228 is a layout-228 file holding each of ROWS (id, column key, row).
func storedAt228(t *testing.T, rows ...[3]any) string {
	t.Helper()
	path := fixtureAt(t, 228)
	for _, r := range rows {
		execRaw(t, path, `INSERT INTO durable_feed_rows (workspace_id, row_id, plane, order_key, row) VALUES ('ws-1', ?, 2, ?, ?)`, r[0], r[1], r[2])
	}
	return path
}

// openedPast228 opens PATH, so layout 229 runs over it, and answers each
// stored row by its id.
func openedPast228(t *testing.T, path string, log dlog.Logger) map[string]DurableFeedRow {
	t.Helper()
	handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(log))
	if err != nil {
		t.Fatalf("Open on a layout-228 database: %v", err)
	}
	t.Cleanup(func() { handle.Close() })
	rows, err := handle.DurableFeedRows(context.Background(), "ws-1")
	if err != nil {
		t.Fatal(err)
	}
	out := map[string]DurableFeedRow{}
	for _, r := range rows {
		out[r.RowID] = r
	}
	return out
}

func TestTheRowOrderStepIsAdditiveWithARowRepair(t *testing.T) {
	// Arrange / Act
	step := migrationTo(t, 229)

	// Assert
	if step.Name != "durable_rows_order_in_row" || step.Kind != MigrationAdditive || step.Rewrite == nil || step.DDL != "" {
		t.Fatalf("migration 229 = %s (%v), want durable_rows_order_in_row, additive, a row repair alone", step.Name, step.Kind)
	}
}

func TestTheRowOrderStepWritesTheColumnsKeyIntoTheRow(t *testing.T) {
	placed := feedorder.Follower(feedorder.EntryBase(feedorder.ClassOwn, 2_000, 0), 1)
	pin := "~000000000000000700000000"
	tests := []struct {
		name        string
		column      string
		carried     *frontendv1.FeedRowOrder
		wantChanged bool
		wantPinned  bool
	}{
		{name: "a row carrying another key is re-encoded at its column's", column: placed, carried: &frontendv1.FeedRowOrder{Key: clumpKey}, wantChanged: true},
		{name: "a row carrying its column's key is left byte for byte", column: placed, carried: &frontendv1.FeedRowOrder{Key: placed}},
		{name: "a pinned row re-encoded at its column's pin key stays pinned", column: pin, carried: &frontendv1.FeedRowOrder{Key: "~000000000000000300000000", Pinned: &frontendv1.FeedRowOrderPinned{}}, wantChanged: true, wantPinned: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			id, raw := storedPromptCarrying(t, "turn-1", tt.carried)
			path := storedAt228(t, [3]any{id, tt.column, raw})

			// Act
			got := openedPast228(t, path, dlog.NewTestLogger())[id]

			// Assert
			if got.OrderKey != tt.column {
				t.Fatalf("the column = %q, want it unchanged at %q", got.OrderKey, tt.column)
			}
			if !tt.wantChanged && string(got.Row) != string(raw) {
				t.Fatal("a row carrying its column's key was rewritten")
			}
			row := &frontendv1.FeedRow{}
			if err := proto.Unmarshal(got.Row, row); err != nil {
				t.Fatal(err)
			}
			if row.GetOrder().GetKey() != tt.column || (row.GetOrder().GetPinned() != nil) != tt.wantPinned || row.GetUserPrompt() == nil {
				t.Fatalf("row = %v, want the prompt carrying %q, pinned %v", row, tt.column, tt.wantPinned)
			}
		})
	}
}

func TestTheRowOrderStepRecordsHowManyRowsItReEncoded(t *testing.T) {
	// Arrange: two rows that disagree with their column, one that agrees.
	placed := feedorder.Follower(feedorder.EntryBase(feedorder.ClassOwn, 2_000, 0), 1)
	a, aRow := storedPromptCarrying(t, "turn-a", &frontendv1.FeedRowOrder{Key: clumpKey})
	b, bRow := storedPromptCarrying(t, "turn-b", nil)
	c, cRow := storedPromptCarrying(t, "turn-c", &frontendv1.FeedRowOrder{Key: placed + "c"})
	path := storedAt228(t, [3]any{a, placed + "a", aRow}, [3]any{b, placed + "b", bRow}, [3]any{c, placed + "c", cRow})
	log := dlog.NewTestLogger()

	// Act
	openedPast228(t, path, log)

	// Assert
	if record, ok := recordFor(log, "daemon.wsm.open", "info", "re-encoded every stored row whose order key disagreed with its column"); !ok || record.Context["rows"] != 2 {
		t.Fatalf("records = %v, want the repair recorded with its 2 rows", log.Records())
	}
}

func TestTheRowOrderStepRefusesARowThatDoesNotDecode(t *testing.T) {
	// Arrange
	path := storedAt228(t, [3]any{"row-garbage", clumpKey, []byte{0xff, 0xff, 0xff}})

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites())

	// Assert: the open fails naming the row, and the step rolled back.
	if err == nil {
		handle.Close()
		t.Fatal("Open migrated a row that does not decode, want it refused")
	}
	if !strings.Contains(err.Error(), "ws-1/row-garbage") {
		t.Fatalf("Open = %v, want the refusal to name the row", err)
	}
	if got := rawScalar[int](t, path, `SELECT version FROM layout WHERE id = 1`); got != 228 {
		t.Fatalf("layout = %d, want the file left at 228", got)
	}
}
