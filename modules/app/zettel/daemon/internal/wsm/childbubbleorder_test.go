package wsm

import (
	"context"
	"testing"

	frontendv1 "zettel/proto/frontend/v1"

	"google.golang.org/protobuf/proto"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/feedorder"
)

// clumpKey is the deploy instant every pre-existing child bubble was keyed at.
var clumpKey = feedorder.Follower(feedorder.EntryBase(feedorder.ClassOwn, 9_000_000, 0), 1)

// storedChild is the stored row id and bubble of CHILD in parent ws-1's root
// feed, its child created at CREATEDMS.
func storedChild(t *testing.T, child string, createdMs int64) (string, []byte) {
	t.Helper()
	id := feedid.Encode(feedid.Ref{WS: "ws-1", Feed: feedid.Feed{Root: true}, Row: feedid.RowKey{Kind: feedid.KindChild, ID: child}})
	return id.GetValue(), marshalled(t, &frontendv1.FeedRow{Id: id, Row: &frontendv1.FeedRow_Child{Child: &frontendv1.FeedChild{
		Head: &frontendv1.FeedChildHead{Runtime: &frontendv1.FeedChildRuntime{StartedAtMs: createdMs}},
	}}})
}

// storedPrompt is the stored row id of a prompt row of ws-1's root feed.
func storedPrompt(t *testing.T, turn string) (string, []byte) {
	t.Helper()
	id := feedid.Encode(feedid.Ref{WS: "ws-1", Feed: feedid.Feed{Root: true}, Row: feedid.RowKey{Kind: feedid.KindPrompt, ID: turn}})
	return id.GetValue(), marshalled(t, &frontendv1.FeedRow{Id: id, Row: &frontendv1.FeedRow_UserPrompt{UserPrompt: &frontendv1.FeedUserPrompt{}}})
}

// storedAt227 is a layout-227 file holding each of ROWS at its key.
func storedAt227(t *testing.T, rows ...[3]any) string {
	t.Helper()
	path := fixtureAt(t, 227)
	for _, r := range rows {
		execRaw(t, path, `INSERT INTO durable_feed_rows (workspace_id, row_id, plane, order_key, row) VALUES ('ws-1', ?, 2, ?, ?)`, r[0], r[1], r[2])
	}
	return path
}

// keysAfter opens PATH, so layout 228 runs over it, and answers each row's key.
func keysAfter(t *testing.T, path string, log dlog.Logger) map[string]string {
	t.Helper()
	handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(log))
	if err != nil {
		t.Fatalf("Open on a layout-227 database: %v", err)
	}
	t.Cleanup(func() { handle.Close() })
	rows, err := handle.DurableFeedRows(context.Background(), "ws-1")
	if err != nil {
		t.Fatal(err)
	}
	out := map[string]string{}
	for _, r := range rows {
		out[r.RowID] = r.OrderKey
	}
	return out
}

func TestTheChildBubblesStepIsAdditiveWithARowRepair(t *testing.T) {
	// Arrange / Act
	step := migrationTo(t, 228)

	// Assert
	if step.Name != "child_bubbles_at_creation" || step.Kind != MigrationAdditive || step.Rewrite == nil || step.DDL != "" {
		t.Fatalf("migration 228 = %s (%v), want child_bubbles_at_creation, additive, a row repair alone", step.Name, step.Kind)
	}
}

func TestTheChildBubblesStepReKeysAClumpedBubbleAtItsChildsCreation(t *testing.T) {
	// Arrange: two bubbles clumped at a deploy's instant.
	early, earlyRow := storedChild(t, "ws-early", 2_000)
	late, lateRow := storedChild(t, "ws-late", 5_000)
	path := storedAt227(t, [3]any{late, clumpKey, lateRow}, [3]any{early, feedorder.Follower(feedorder.EntryBase(feedorder.ClassOwn, 9_000_000, 0), 2), earlyRow})
	log := dlog.NewTestLogger()

	// Act
	keys := keysAfter(t, path, log)

	// Assert
	want := map[string]string{
		early: feedorder.Follower(feedorder.EntryBase(feedorder.ClassOwn, 2_000, 0), 1),
		late:  feedorder.Follower(feedorder.EntryBase(feedorder.ClassOwn, 5_000, 0), 1),
	}
	for id, key := range want {
		if keys[id] != key {
			t.Fatalf("keys = %v, want %v", keys, want)
		}
	}
	if record, ok := recordFor(log, "daemon.wsm.open", "info", "re-keyed every stored child bubble at its child's creation"); !ok || record.Context["rows"] != 2 {
		t.Fatalf("records = %v, want the repair recorded with its 2 rows", log.Records())
	}
}

func TestTheChildBubblesStepReKeysTheBubblesRowWithItsColumn(t *testing.T) {
	// Arrange: a clumped bubble whose row carries the clump's key, as the
	// resolver recorded it.
	child, _ := storedChild(t, "ws-child", 2_000)
	id := feedid.Encode(feedid.Ref{WS: "ws-1", Feed: feedid.Feed{Root: true}, Row: feedid.RowKey{Kind: feedid.KindChild, ID: "ws-child"}})
	row := marshalled(t, &frontendv1.FeedRow{Id: id, Order: &frontendv1.FeedRowOrder{Key: clumpKey}, Row: &frontendv1.FeedRow_Child{Child: &frontendv1.FeedChild{
		Head: &frontendv1.FeedChildHead{Runtime: &frontendv1.FeedChildRuntime{StartedAtMs: 2_000}},
	}}})
	path := storedAt227(t, [3]any{child, clumpKey, row})

	// Act
	keys := keysAfter(t, path, dlog.NewTestLogger())

	// Assert: the row carries the key its column moved to.
	want := feedorder.Follower(feedorder.EntryBase(feedorder.ClassOwn, 2_000, 0), 1)
	stored := &frontendv1.FeedRow{}
	if err := proto.Unmarshal(rawScalar[[]byte](t, path, `SELECT row FROM durable_feed_rows WHERE row_id = ?`, child), stored); err != nil {
		t.Fatal(err)
	}
	if keys[child] != want || stored.GetOrder().GetKey() != want || stored.GetOrder().GetPinned() != nil {
		t.Fatalf("column %q, row's order %v; want both at %q, placed", keys[child], stored.GetOrder(), want)
	}
	if stored.GetChild().GetHead().GetRuntime().GetStartedAtMs() != 2_000 {
		t.Fatalf("row = %v, want the bubble itself kept", stored)
	}
}

func TestTheChildBubblesStepFollowsARowAlreadyKeyedOnTheMoment(t *testing.T) {
	// Arrange: a prompt row already follows the child's creation moment, and
	// two children were created in that one millisecond.
	base := feedorder.EntryBase(feedorder.ClassOwn, 2_000, 0)
	prompt, promptRow := storedPrompt(t, "turn-1")
	a, aRow := storedChild(t, "ws-a", 2_000)
	b, bRow := storedChild(t, "ws-b", 2_000)
	path := storedAt227(t, [3]any{prompt, feedorder.Follower(base, 4), promptRow}, [3]any{b, clumpKey, bRow}, [3]any{a, clumpKey + "x", aRow})

	// Act
	keys := keysAfter(t, path, dlog.NewTestLogger())

	// Assert: the prompt keeps its key, and the children follow it in row order.
	first, second := a, b
	if b < a {
		first, second = b, a
	}
	if keys[prompt] != feedorder.Follower(base, 4) || keys[first] != feedorder.Follower(base, 5) || keys[second] != feedorder.Follower(base, 6) {
		t.Fatalf("keys = %v, want the prompt at 4 and the children at 5 and 6", keys)
	}
}

func TestTheChildBubblesStepLeavesEveryOtherRowsKey(t *testing.T) {
	// Arrange
	prompt, promptRow := storedPrompt(t, "turn-1")
	path := storedAt227(t, [3]any{prompt, clumpKey, promptRow})

	// Act
	keys := keysAfter(t, path, dlog.NewTestLogger())

	// Assert
	if keys[prompt] != clumpKey {
		t.Fatalf("the prompt's key = %q, want it kept at %q", keys[prompt], clumpKey)
	}
}

func TestTheChildBubblesStepRefusesABubbleThatStatesNoCreation(t *testing.T) {
	// Arrange
	child, row := storedChild(t, "ws-child", 0)
	path := storedAt227(t, [3]any{child, clumpKey, row})

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites())

	// Assert: the open fails, and the step's transaction rolled back.
	if err == nil {
		handle.Close()
		t.Fatal("Open migrated a bubble that states no creation, want it refused")
	}
	if got := rawScalar[string](t, path, `SELECT order_key FROM durable_feed_rows WHERE row_id = ?`, child); got != clumpKey {
		t.Fatalf("the bubble's key = %q, want it untouched at %q", got, clumpKey)
	}
	if got := rawScalar[int](t, path, `SELECT version FROM layout WHERE id = 1`); got != 227 {
		t.Fatalf("layout = %d, want the file left at 227", got)
	}
}
