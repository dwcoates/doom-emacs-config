package feed

import (
	"context"
	"errors"
	"maps"
	"sort"
	"sync"
	"testing"
	"time"

	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"

	"google.golang.org/protobuf/encoding/protowire"
	"google.golang.org/protobuf/proto"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/feedorder"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// fakeDurableRows is an in-memory durable row record, shared between the
// resolvers that stand for two daemons.
type fakeDurableRows struct {
	mu   sync.Mutex
	rows map[ids.WorkspaceID]map[string]wsm.DurableFeedRow
	// putErr, readErr and clearErr fail their call when set.
	putErr, readErr, clearErr error
	cleared                   []ids.WorkspaceID
}

func newFakeDurableRows() *fakeDurableRows {
	return &fakeDurableRows{rows: map[ids.WorkspaceID]map[string]wsm.DurableFeedRow{}}
}

func (f *fakeDurableRows) PutDurableFeedRow(_ context.Context, row wsm.DurableFeedRow) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.putErr != nil {
		return f.putErr
	}
	if f.rows[row.Workspace] == nil {
		f.rows[row.Workspace] = map[string]wsm.DurableFeedRow{}
	}
	f.rows[row.Workspace][row.RowID] = row
	return nil
}

func (f *fakeDurableRows) DurableFeedRows(_ context.Context, id ids.WorkspaceID) ([]wsm.DurableFeedRow, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.readErr != nil {
		return nil, f.readErr
	}
	out := make([]wsm.DurableFeedRow, 0, len(f.rows[id]))
	for _, row := range f.rows[id] {
		out = append(out, row)
	}
	sort.Slice(out, func(i, j int) bool { return out[i].OrderKey < out[j].OrderKey })
	return out, nil
}

func (f *fakeDurableRows) ClearDurableFeedRows(_ context.Context, id ids.WorkspaceID) error {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.clearErr != nil {
		return f.clearErr
	}
	delete(f.rows, id)
	f.cleared = append(f.cleared, id)
	return nil
}

func (f *fakeDurableRows) DurableFeedRowRank(_ context.Context, id ids.WorkspaceID, rowID string) (int, string, bool, error) {
	f.mu.Lock()
	defer f.mu.Unlock()
	if f.readErr != nil {
		return 0, "", false, f.readErr
	}
	row, ok := f.rows[id][rowID]
	return row.Plane, row.OrderKey, ok, nil
}

// recorded answers one recorded row.
func (f *fakeDurableRows) recorded(ws ids.WorkspaceID, id string) (wsm.DurableFeedRow, bool) {
	f.mu.Lock()
	defer f.mu.Unlock()
	row, ok := f.rows[ws][id]
	return row, ok
}

// daemonOver builds a resolver standing for one daemon over the durable
// record, with the harness's deterministic encoding.
func daemonOver(t *testing.T, store DurableRows) (*resolver, *dlog.TestLogger) {
	t.Helper()
	return daemonOverWith(t, store, nil)
}

// daemonOverWith is daemonOver with ADJUST applied to its deps first (nil
// adjusts nothing).
func daemonOverWith(t *testing.T, store DurableRows, adjust func(*Deps)) (*resolver, *dlog.TestLogger) {
	t.Helper()
	log := dlog.NewTestLogger()
	deps := Deps{
		Instance:     testInstance,
		Log:          &fakeSurfaces{log: log},
		WorkspaceDir: func(ids.WorkspaceID) (string, error) { return "/tmp/ws", nil },
		Encode:       testEncode,
		Decode:       testDecode,
		EncodeFeed:   testEncodeFeed,
		Painter:      &fakePainter{},
		ResolveImage: func(*conversationv1.ImageBlock) (string, string, error) { return "", "", nil },
		DurableRows:  store,
	}
	if adjust != nil {
		adjust(&deps)
	}
	r, err := newResolver(deps)
	if err != nil {
		t.Fatalf("newResolver: %v", err)
	}
	guardStores(t, r)
	return r, log
}

// mergeHeadRow is a merge head on the root feed with LABEL.
func mergeHeadRow(label string) *frontendv1.FeedRow {
	return &frontendv1.FeedRow{
		Id: testEncode(feedid.Ref{WS: testWorkspace, Feed: rootFeed(), Row: feedid.RowKey{Kind: feedid.KindMergeTab, ID: "lease-7", Sub: "head"}}),
		Row: &frontendv1.FeedRow_Activity{Activity: &frontendv1.FeedTurnActivity{
			Unit: &frontendv1.FeedTurnActivity_Merge{Merge: &frontendv1.FeedMerge{
				Head: &frontendv1.FeedMergeHead{
					BranchLine: &frontendv1.FeedMergeBranchLine{Source: &frontendv1.FeedMergeBranchLineSource{Text: label}},
				},
			}},
		}},
	}
}

// mergeTabRow is the tests tab of lease-7's sub-feed.
func mergeTabRow() (feedid.Feed, *frontendv1.FeedRow) {
	lease := ids.LeaseID("lease-7")
	feed := feedid.Feed{Merge: &lease}
	return feed, &frontendv1.FeedRow{
		Id:  testEncode(feedid.Ref{WS: testWorkspace, Feed: feed, Row: feedid.RowKey{Kind: feedid.KindMergeTab, ID: "lease-7", Sub: "tests:1"}}),
		Row: &frontendv1.FeedRow_MergeTab{MergeTab: liveTestsTab()},
	}
}

// liveTestsTab is a live tests tab: a merge tab of a kind every daemon draws.
func liveTestsTab() *frontendv1.FeedMergeTab {
	return &frontendv1.FeedMergeTab{
		Label: &frontendv1.FeedMergeTabLabel{Words: &frontendv1.FeedMergeTabLabel_Text{Text: "tests"}, Round: 1},
		Kind: &frontendv1.FeedMergeTab_Tests{Tests: &frontendv1.FeedMergeTabTests{
			State: &frontendv1.FeedMergeTabTests_Live{Live: &frontendv1.FeedMergeTabLive{StartedAtMs: 1}},
		}},
	}
}

// labelOf answers a merge head row's label.
func labelOf(row *frontendv1.FeedRow) string {
	return row.GetActivity().GetMerge().GetHead().GetBranchLine().GetSource().GetText()
}

func TestUpsertDurableRecordsTheRowAsPublishedAtItsOrderKey(t *testing.T) {
	// Arrange
	store := newFakeDurableRows()
	r, _ := daemonOver(t, store)
	row := mergeHeadRow("branch → master")

	// Act
	r.UpsertDurable(testWorkspace, rootFeed(), row)

	// Assert
	published := feedRows(r, rootFeed())[0]
	recorded, ok := store.recorded(testWorkspace, row.GetId().GetValue())
	if !ok {
		t.Fatal("the durable row was not recorded")
	}
	decoded := &frontendv1.FeedRow{}
	if err := proto.Unmarshal(recorded.Row, decoded); err != nil {
		t.Fatalf("the recorded row does not decode: %v", err)
	}
	if !proto.Equal(decoded, published) || recorded.OrderKey != published.GetOrder().GetKey() {
		t.Fatalf("recorded %+v at %q, want the published row %+v at %q", decoded, recorded.OrderKey, published, published.GetOrder().GetKey())
	}
}

func TestUpsertDurableRecordsTheLatestPublication(t *testing.T) {
	// Arrange
	store := newFakeDurableRows()
	r, _ := daemonOver(t, store)
	r.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("running"))
	first, _ := store.recorded(testWorkspace, mergeHeadRow("").GetId().GetValue())

	// Act
	r.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))

	// Assert
	latest, _ := store.recorded(testWorkspace, mergeHeadRow("").GetId().GetValue())
	decoded := &frontendv1.FeedRow{}
	if err := proto.Unmarshal(latest.Row, decoded); err != nil {
		t.Fatalf("the recorded row does not decode: %v", err)
	}
	if labelOf(decoded) != "landed" || latest.OrderKey != first.OrderKey {
		t.Fatalf("recorded %q at %q, want the landed row at the first key %q", labelOf(decoded), latest.OrderKey, first.OrderKey)
	}
}

func TestANewDaemonDrawsTheDurableRowsAgainWhereTheyStood(t *testing.T) {
	// Arrange: the first daemon draws a head and its tab; the second shares
	// only the record.
	store := newFakeDurableRows()
	first, _ := daemonOver(t, store)
	first.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))
	tabFeed, tab := mergeTabRow()
	first.UpsertDurable(testWorkspace, tabFeed, tab)
	wantHead := feedRows(first, rootFeed())
	wantTabs := feedRows(first, tabFeed)

	// Act: the second daemon's clock reads a minute later, so a row it
	// stamped with its own draw instant would differ.
	second, log := daemonOverWith(t, store, func(d *Deps) {
		d.Now = func() time.Time { return time.Now().Add(time.Minute) }
	})
	gotHead := feedRows(second, rootFeed())
	gotTabs := feedRows(second, tabFeed)

	// Assert
	if len(gotHead) != 1 || !proto.Equal(gotHead[0], wantHead[0]) {
		t.Fatalf("root = %+v, want %+v", gotHead, wantHead)
	}
	if len(gotTabs) != 1 || !proto.Equal(gotTabs[0], wantTabs[0]) {
		t.Fatalf("merge feed = %+v, want %+v", gotTabs, wantTabs)
	}
	if !hasRecordIn(log, "info", opDurable) {
		t.Fatalf("records = %+v, want the redraw recorded", log.Records())
	}
}

func TestARowDrawnAfterTheRedrawFollowsIt(t *testing.T) {
	// Arrange: a new daemon has drawn the bubble again.
	store := newFakeDurableRows()
	first, _ := daemonOver(t, store)
	first.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))
	second, _ := daemonOver(t, store)
	redrawn := feedRows(second, rootFeed())[0]

	// Act: the new daemon makes a row of its own.
	later := &frontendv1.FeedRow{
		Id:  testEncode(feedid.Ref{WS: testWorkspace, Feed: rootFeed(), Row: feedid.RowKey{Kind: feedid.KindSynth, ID: "after"}}),
		Row: &frontendv1.FeedRow_MergeTab{MergeTab: liveTestsTab()},
	}
	second.UpsertSynthesized(testWorkspace, rootFeed(), later)

	// Assert
	rows := feedRows(second, rootFeed())
	if len(rows) != 2 || rows[0].GetId().GetValue() != redrawn.GetId().GetValue() {
		t.Fatalf("rows = %+v, want the redrawn bubble first and the new row after it", rows)
	}
}

func TestARowDrawnAfterSeveralRedrawnRowsFollowsThemAll(t *testing.T) {
	// Arrange: the first daemon drew three rows on the merge's feed, each
	// minted to follow the one before; a new daemon has drawn them again.
	store := newFakeDurableRows()
	first, _ := daemonOver(t, store)
	tabFeed, _ := mergeTabRow()
	for _, id := range []string{"one", "two", "three"} {
		first.UpsertDurable(testWorkspace, tabFeed, &frontendv1.FeedRow{
			Id:  testEncode(feedid.Ref{WS: testWorkspace, Feed: tabFeed, Row: feedid.RowKey{Kind: feedid.KindSynth, ID: id}}),
			Row: &frontendv1.FeedRow_MergeTab{MergeTab: liveTestsTab()},
		})
	}
	second, _ := daemonOver(t, store)

	// Act: the new daemon draws a row of its own on the same feed.
	later := &frontendv1.FeedRow{
		Id:  testEncode(feedid.Ref{WS: testWorkspace, Feed: tabFeed, Row: feedid.RowKey{Kind: feedid.KindSynth, ID: "four"}}),
		Row: &frontendv1.FeedRow_MergeTab{MergeTab: liveTestsTab()},
	}
	second.UpsertDurable(testWorkspace, tabFeed, later)

	// Assert
	rows := feedRows(second, tabFeed)
	if len(rows) != 4 || rows[3].GetId().GetValue() != later.GetId().GetValue() {
		t.Fatalf("rows = %+v, want the new row after every redrawn row", rows)
	}
}

func TestARedrawnRowWhoseKeyCannotBeReadIsAnErrorAndDrawsNothing(t *testing.T) {
	// Arrange: a record whose order key carries no count after its separator.
	store := newFakeDurableRows()
	first, _ := daemonOver(t, store)
	first.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))
	for id, row := range store.rows[testWorkspace] {
		row.OrderKey = "L.zz"
		store.rows[testWorkspace][id] = row
	}

	// Act
	second, log := daemonOver(t, store)

	// Assert
	if rows := feedRows(second, rootFeed()); len(rows) != 0 {
		t.Fatalf("rows = %+v, want none drawn", rows)
	}
	if !hasRecordIn(log, "error", opDurable) {
		t.Fatalf("records = %+v, want the unreadable key recorded at ERROR", log.Records())
	}
}

func TestAFailedRecordIsAnErrorAndTheRowStillStands(t *testing.T) {
	// Arrange
	store := newFakeDurableRows()
	store.putErr = errors.New("disk I/O error")
	r, log := daemonOver(t, store)

	// Act
	r.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))

	// Assert
	if rows := feedRows(r, rootFeed()); len(rows) != 1 {
		t.Fatalf("rows = %d, want the row drawn for this daemon's readers", len(rows))
	}
	if !hasRecordIn(log, "error", opDurable) {
		t.Fatalf("records = %+v, want the failed record at error", log.Records())
	}
}

func TestAnUnreadableRecordIsAnErrorAndDrawsNothing(t *testing.T) {
	// Arrange
	store := newFakeDurableRows()
	first, _ := daemonOver(t, store)
	first.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))
	store.readErr = errors.New("disk I/O error")

	// Act
	second, log := daemonOver(t, store)
	rows := feedRows(second, rootFeed())

	// Assert
	if len(rows) != 0 {
		t.Fatalf("rows = %+v, want nothing drawn from an unreadable record", rows)
	}
	if !hasRecordIn(log, "error", opDurable) {
		t.Fatalf("records = %+v, want the failed read at error", log.Records())
	}
}

func TestAnUndecodableRowIsAnErrorAndTheOthersAreStillDrawn(t *testing.T) {
	// Arrange: one good row, and one whose bytes are no FeedRow.
	store := newFakeDurableRows()
	first, _ := daemonOver(t, store)
	first.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))
	if err := store.PutDurableFeedRow(context.Background(), wsm.DurableFeedRow{
		Workspace: testWorkspace, RowID: "row|garbage", Plane: int(planeLive), OrderKey: "2zzzz", Row: []byte{0xff, 0xff, 0xff},
	}); err != nil {
		t.Fatalf("PutDurableFeedRow: %v", err)
	}

	// Act
	second, log := daemonOver(t, store)
	rows := feedRows(second, rootFeed())

	// Assert
	if len(rows) != 1 || labelOf(rows[0]) != "landed" {
		t.Fatalf("rows = %+v, want the good row alone", rows)
	}
	if !hasRecordIn(log, "error", opDurable) {
		t.Fatalf("records = %+v, want the undecodable row at error", log.Records())
	}
}

func TestARedrawnMergeTabOfARetiredKindIsNotDrawn(t *testing.T) {
	// Arrange: a merge tab recorded with a kind arm the schema retired. Tag 5
	// was the conflicts tab; it decodes as a tab with no kind.
	store := newFakeDurableRows()
	first, _ := daemonOver(t, store)
	tabFeed, tab := mergeTabRow()
	first.UpsertDurable(testWorkspace, tabFeed, tab)
	retired, err := proto.Marshal(&frontendv1.FeedRow{
		Id:  testEncode(feedid.Ref{WS: testWorkspace, Feed: tabFeed, Row: feedid.RowKey{Kind: feedid.KindMergeTab, ID: "conflicts", Sub: "1"}}),
		Row: &frontendv1.FeedRow_MergeTab{MergeTab: &frontendv1.FeedMergeTab{Label: &frontendv1.FeedMergeTabLabel{Words: &frontendv1.FeedMergeTabLabel_Text{Text: "conflicts"}, Round: 1}}},
	})
	if err != nil {
		t.Fatalf("Marshal: %v", err)
	}
	retired = append(retired, protowireRetiredConflictsArm()...)
	if err := store.PutDurableFeedRow(context.Background(), wsm.DurableFeedRow{
		Workspace: testWorkspace, RowID: "row|retired", Plane: int(planeLive), OrderKey: "2zzzz", Row: retired,
	}); err != nil {
		t.Fatalf("PutDurableFeedRow: %v", err)
	}

	// Act
	second, log := daemonOver(t, store)
	rows := feedRows(second, tabFeed)

	// Assert: the tab with a kind is drawn, the retired one is not, and the
	// skip is recorded at INFO, never at WARN or ERROR.
	if len(rows) != 1 || rows[0].GetMergeTab().GetTests() == nil {
		t.Fatalf("rows = %+v, want the tests tab alone", rows)
	}
	if !hasRecordIn(log, "info", opDurable) {
		t.Fatalf("records = %+v, want the retired tab recorded at info", log.Records())
	}
	if hasRecordIn(log, "error", opDurable) || hasRecordIn(log, "warn", opDurable) {
		t.Fatalf("records = %+v, want no warn or error for a retired tab", log.Records())
	}
}

func TestARedrawnMergeHeadWithItsRetiredLabelIsDrawnWithItsBranchLine(t *testing.T) {
	// Arrange: a merge head recorded before its branch line, carrying the
	// whole line as the retired label (2), at the key a daemon recorded it at.
	store := newFakeDurableRows()
	first, _ := daemonOver(t, store)
	row := mergeHeadRow("")
	first.UpsertDurable(testWorkspace, rootFeed(), row)
	recorded := store.rows[testWorkspace][row.GetId().GetValue()]
	row = proto.Clone(row).(*frontendv1.FeedRow)
	row.GetActivity().GetMerge().GetHead().BranchLine = nil
	label, err := proto.Marshal(&frontendv1.FeedFixGateLabel{Text: "feature → master"})
	if err != nil {
		t.Fatalf("Marshal: %v", err)
	}
	head := row.GetActivity().GetMerge().GetHead().ProtoReflect()
	head.SetUnknown(protowire.AppendBytes(protowire.AppendTag(nil, 2, protowire.BytesType), label))
	raw, err := proto.Marshal(row)
	if err != nil {
		t.Fatalf("Marshal: %v", err)
	}
	if err := store.PutDurableFeedRow(context.Background(), wsm.DurableFeedRow{
		Workspace: testWorkspace, RowID: recorded.RowID, Plane: recorded.Plane, OrderKey: recorded.OrderKey, Row: raw,
	}); err != nil {
		t.Fatalf("PutDurableFeedRow: %v", err)
	}

	// Act
	r, log := daemonOver(t, store)
	rows := feedRows(r, rootFeed())

	// Assert: drawn with the line split into its source and target, and
	// nothing refused.
	if len(rows) != 1 {
		t.Fatalf("rows = %+v (records %+v), want the head drawn", rows, log.Records())
	}
	if line := rows[0].GetActivity().GetMerge().GetHead().GetBranchLine(); line.GetSource().GetText() != "feature" || line.GetTarget().GetText() != "master" {
		t.Fatalf("line = %+v, want the head drawn with its branch line", line)
	}
	if hasRecordIn(log, "error", opDurable) {
		t.Fatalf("records = %+v, want no error for a head carrying its retired label", log.Records())
	}
}

func TestARedrawnRowCarryingAFieldThisBuildCannotDescribeIsAnErrorAndDrawsNothing(t *testing.T) {
	// Arrange: one good row, and an agent prompt whose text block carries a
	// field number the schema has no descriptor for.
	store := newFakeDurableRows()
	first, _ := daemonOver(t, store)
	first.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))
	block := &frontendv1.FeedTextBlock{}
	block.ProtoReflect().SetUnknown(protowire.AppendString(protowire.AppendTag(nil, 1, protowire.BytesType), "raw text"))
	unknown, err := proto.Marshal(&frontendv1.FeedRow{Row: &frontendv1.FeedRow_AgentPrompt{AgentPrompt: &frontendv1.FeedAgentPrompt{
		Body: &frontendv1.FeedAgentPromptBody{Blocks: []*frontendv1.FeedAgentPromptBlock{{Block: &frontendv1.FeedAgentPromptBlock_Text{Text: block}}}},
	}}})
	if err != nil {
		t.Fatalf("Marshal: %v", err)
	}
	if err := store.PutDurableFeedRow(context.Background(), wsm.DurableFeedRow{
		Workspace: testWorkspace, RowID: "row|unknown", Plane: int(planeLive), OrderKey: "2zzzz", Row: unknown,
	}); err != nil {
		t.Fatalf("PutDurableFeedRow: %v", err)
	}

	// Act
	second, log := daemonOver(t, store)
	rows := feedRows(second, rootFeed())

	// Assert
	if len(rows) != 1 || labelOf(rows[0]) != "landed" {
		t.Fatalf("rows = %+v, want the good row alone", rows)
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: opDurable,
		Message: "a durable row carries fields this build has no descriptor for and is drawn nowhere"}); !ok {
		t.Fatalf("records = %+v, want the row refused at error for its unknown field", log.Records())
	}
}

// protowireRetiredConflictsArm encodes the retired FeedRow.merge_tab (14) ->
// FeedMergeTab.conflicts (5) field as an empty message, as a row recorded
// before the arm was retired carries it.
func protowireRetiredConflictsArm() []byte {
	// merge_tab: field 14, wire type 2, holding conflicts: field 5, wire type 2,
	// length 0.
	return []byte{14<<3 | 2, 2, 5<<3 | 2, 0}
}

func TestAResetForgetsTheDurableRows(t *testing.T) {
	// Arrange
	store := newFakeDurableRows()
	r, _ := daemonOver(t, store)
	r.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))

	// Act
	r.ResetWorkspace(testWorkspace, "bound to another conversation")

	// Assert
	if _, ok := store.recorded(testWorkspace, mergeHeadRow("").GetId().GetValue()); ok {
		t.Fatal("a reset left the durable row recorded; a new daemon would draw it again")
	}
}

func TestAResetThatCannotForgetIsAnError(t *testing.T) {
	// Arrange
	store := newFakeDurableRows()
	r, log := daemonOver(t, store)
	r.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))
	store.clearErr = errors.New("disk I/O error")

	// Act
	r.ResetWorkspace(testWorkspace, "bound to another conversation")

	// Assert
	if !hasRecordIn(log, "error", opDurable) {
		t.Fatalf("records = %+v, want the failed forget at error", log.Records())
	}
}

func TestReserveOrderAdvancesTheCounterItsKeyWasMintedFrom(t *testing.T) {
	tests := []struct {
		name          string
		key           string
		wantFollowers map[string]uint32
		wantEntryRows map[string]uint32
	}{
		{name: "a follower key", key: "L.0000000a", wantFollowers: map[string]uint32{"L": 10}, wantEntryRows: map[string]uint32{}},
		{name: "an entry key", key: "E000000000000000100000002" + "00000004", wantFollowers: map[string]uint32{}, wantEntryRows: map[string]uint32{"E000000000000000100000002": 5}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := &feedState{followers: map[string]uint32{}, entryRows: map[string]uint32{}}

			// Act
			err := reserveOrder(f, tt.key)

			// Assert
			if err != nil {
				t.Fatalf("reserveOrder(%q) = %v", tt.key, err)
			}
			if !maps.Equal(f.followers, tt.wantFollowers) || !maps.Equal(f.entryRows, tt.wantEntryRows) {
				t.Fatalf("followers = %v, entryRows = %v, want %v and %v", f.followers, f.entryRows, tt.wantFollowers, tt.wantEntryRows)
			}
		})
	}
}

func TestReserveOrderNeverMovesACounterBack(t *testing.T) {
	// Arrange
	f := &feedState{followers: map[string]uint32{"L": 9}, entryRows: map[string]uint32{}}

	// Act
	err := reserveOrder(f, "L.00000002")

	// Assert
	if err != nil || f.followers["L"] != 9 {
		t.Fatalf("reserveOrder = %v, followers = %v, want L kept at 9", err, f.followers)
	}
}

func TestReserveOrderRefusesAKeyTooShortToBeAnEntryKey(t *testing.T) {
	// Arrange
	f := &feedState{followers: map[string]uint32{}, entryRows: map[string]uint32{}}

	// Act
	err := reserveOrder(f, "E01")

	// Assert
	if err == nil {
		t.Fatal("reserveOrder accepted a key too short to be an entry key")
	}
}

// A REDRAWN ROW IS JUDGED BY THE KEY ITS RECORD CARRIES: a record whose row
// carries its column's key redraws silently, and one whose column moved
// without its row (layout 228's first build, 2026-11-29) is a row restated at
// another key, recorded at ERROR.
func TestARedrawnRowIsAnOrderChangeExactlyWhenItsRowCarriesAnotherKey(t *testing.T) {
	moved := feedorder.Follower(feedorder.EntryBase(feedorder.ClassOwn, 5_000, 0), 1)
	tests := []struct {
		name        string
		moveColumn  bool
		wantChanged bool
	}{
		{name: "a row carrying its column's key redraws silently"},
		{name: "a row whose column moved without it is an order change", moveColumn: true, wantChanged: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			store := newFakeDurableRows()
			first, _ := daemonOver(t, store)
			first.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))
			if tt.moveColumn {
				id := mergeHeadRow("").GetId().GetValue()
				row := store.rows[testWorkspace][id]
				row.OrderKey = moved
				store.rows[testWorkspace][id] = row
			}

			// Act
			second, log := daemonOver(t, store)
			rows := feedRows(second, rootFeed())

			// Assert
			if len(rows) != 1 {
				t.Fatalf("rows = %+v, want the head redrawn", rows)
			}
			if got := hasRecordIn(log, "error", "daemon.feed.order_changed"); got != tt.wantChanged {
				t.Fatalf("order_changed recorded %v, want %v (records %+v)", got, tt.wantChanged, log.Records())
			}
		})
	}
}

// A ROW'S RECORD CARRIES ITS KEY IN THE ROW, pinned and settled alike, which
// is what the store refuses a record without (wsm DurableFeedRow.validate).
func TestARecordedRowCarriesTheKeyItIsRecordedAt(t *testing.T) {
	tests := []struct {
		name       string
		settle     bool
		wantPinned bool
	}{
		{name: "a pinned row carries its pin key, pinned", wantPinned: true},
		{name: "a settled row carries its settled key, placed", settle: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			store := newFakeDurableRows()
			r, _ := daemonOver(t, store)

			// Act
			r.UpsertDurablePinned(testWorkspace, rootFeed(), mergeHeadRow("queued"))
			if tt.settle {
				r.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))
			}

			// Assert
			recorded, _ := store.recorded(testWorkspace, mergeHeadRow("").GetId().GetValue())
			decoded := &frontendv1.FeedRow{}
			if err := proto.Unmarshal(recorded.Row, decoded); err != nil {
				t.Fatalf("the recorded row does not decode: %v", err)
			}
			if decoded.GetOrder().GetKey() != recorded.OrderKey || (decoded.GetOrder().GetPinned() != nil) != tt.wantPinned {
				t.Fatalf("recorded at %q carrying %v, want the row carrying its key, pinned %v", recorded.OrderKey, decoded.GetOrder(), tt.wantPinned)
			}
			if tt.settle && recorded.SettledFrom == "" {
				t.Fatalf("record = %+v, want the settle recorded", recorded)
			}
		})
	}
}

func TestSettlingAPinnedRowRecordsItsMoveFromThePinKey(t *testing.T) {
	// Arrange
	store := newFakeDurableRows()
	r, _ := daemonOver(t, store)
	r.UpsertDurablePinned(testWorkspace, rootFeed(), mergeHeadRow("queued"))
	pinned, _ := store.recorded(testWorkspace, mergeHeadRow("").GetId().GetValue())

	// Act
	r.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))

	// Assert
	settled, _ := store.recorded(testWorkspace, mergeHeadRow("").GetId().GetValue())
	published := feedRows(r, rootFeed())[0].GetOrder().GetKey()
	if settled.SettledFrom != pinned.OrderKey || settled.OrderKey != published {
		t.Fatalf("recorded %q from %q, want %q from the pin key %q", settled.OrderKey, settled.SettledFrom, published, pinned.OrderKey)
	}
}

func TestANewDaemonDrawsAPinnedRowAgainStillPinned(t *testing.T) {
	// Arrange
	store := newFakeDurableRows()
	first, _ := daemonOver(t, store)
	first.UpsertDurablePinned(testWorkspace, rootFeed(), mergeHeadRow("queued"))
	want := feedRows(first, rootFeed())[0].GetOrder()

	// Act
	second, _ := daemonOver(t, store)

	// Assert
	got := feedRows(second, rootFeed())[0].GetOrder()
	if got.GetKey() != want.GetKey() || got.GetPinned() == nil {
		t.Fatalf("order = %+v, want %+v still pinned", got, want)
	}
}

// A ROW'S ORDER KEY IS FIXED FOR ITS WHOLE LIFE, across daemons: a row
// another daemon recorded after this one was born is drawn here where the
// store records it, never at a key of this daemon's own (2026-11-16: a merge
// head drawn at a fresh key during a handover, its record refused 46 times).
func TestARowAnotherDaemonRecordedSinceThisOneWasBornIsDrawnAtItsRecordedKey(t *testing.T) {
	// Arrange: the successor is born, then the outgoing daemon draws the head.
	store := newFakeDurableRows()
	outgoing, _ := daemonOver(t, store)
	// The successor's clock reads a minute later, so a key of its own would
	// differ from the one the outgoing daemon recorded.
	successor, log := daemonOverWith(t, store, func(d *Deps) {
		d.Now = func() time.Time { return time.Now().Add(time.Minute) }
	})
	_ = feedRows(successor, rootFeed())
	outgoing.UpsertDurablePinned(testWorkspace, rootFeed(), mergeHeadRow("queued"))
	want := feedRows(outgoing, rootFeed())[0].GetOrder().GetKey()

	// Act: the successor draws the same head.
	successor.UpsertDurablePinned(testWorkspace, rootFeed(), mergeHeadRow("merging"))

	// Assert
	rows := feedRows(successor, rootFeed())
	if len(rows) != 1 || rows[0].GetOrder().GetKey() != want || rows[0].GetOrder().GetPinned() == nil {
		t.Fatalf("successor's rows = %+v, want the head pinned at %q", rows, want)
	}
	if rec, ok := store.recorded(testWorkspace, rows[0].GetId().GetValue()); !ok || rec.OrderKey != want {
		t.Fatalf("record = %+v, want it kept at %q", rec, want)
	}
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: opDurable, Message: "a durable row this daemon never drew is drawn where the store records it"}); !ok {
		t.Fatalf("records = %+v, want the adopted key recorded", log.Records())
	}
}

func TestARowWhoseRecordCannotBeReadIsAnError(t *testing.T) {
	// Arrange
	store := newFakeDurableRows()
	r, log := daemonOver(t, store)
	_ = feedRows(r, rootFeed())
	store.mu.Lock()
	store.readErr = errors.New("disk gone")
	store.mu.Unlock()

	// Act
	r.UpsertDurablePinned(testWorkspace, rootFeed(), mergeHeadRow("queued"))

	// Assert
	if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: opDurable, Message: "could not read where a durable row is recorded; it is drawn at a key of its own"}); !ok {
		t.Fatalf("records = %+v, want the failed read at ERROR", log.Records())
	}
}

// childRow is CHILD's bubble on the root feed.
func childRow(child string) *frontendv1.FeedRow {
	return &frontendv1.FeedRow{
		Id:  testEncode(feedid.Ref{WS: testWorkspace, Feed: rootFeed(), Row: feedid.RowKey{Kind: feedid.KindChild, ID: child}}),
		Row: &frontendv1.FeedRow_Child{Child: &frontendv1.FeedChild{}},
	}
}

// A ROW KEYED AT A MOMENT OF ITS OWN, drawn for the first time and recorded
// nowhere, stands at that moment, never at the feed's bottom where a row
// drawn now would (2026-11-27: every old child's bubble clumped at a
// deploy's instant).
func TestARowNeverDrawnIsPlacedAtItsMomentNotTheBottom(t *testing.T) {
	// Arrange: a row drawn now, and a child created an hour before.
	store := newFakeDurableRows()
	now := time.UnixMilli(1_800_000_000_000)
	r, _ := daemonOverWith(t, store, func(d *Deps) { d.Now = func() time.Time { return now } })
	r.UpsertDurable(testWorkspace, rootFeed(), mergeHeadRow("landed"))
	created := now.Add(-time.Hour)

	// Act
	r.UpsertDurableAt(testWorkspace, rootFeed(), childRow("ws-child"), created)

	// Assert
	rows := feedRows(r, rootFeed())
	want := feedorder.Follower(feedorder.EntryBase(feedorder.ClassOwn, created.UnixMilli(), 0), 1)
	if len(rows) != 2 || rows[0].GetId().GetValue() != childRow("ws-child").GetId().GetValue() || rows[0].GetOrder().GetKey() != want {
		t.Fatalf("rows = %+v, want the child's bubble first at %q", rows, want)
	}
	if rec, ok := store.recorded(testWorkspace, rows[0].GetId().GetValue()); !ok || rec.OrderKey != want {
		t.Fatalf("record = %+v, want it recorded at %q", rec, want)
	}
}

// A ROW THE STORE ALREADY RECORDS keeps its recorded key when it is keyed at
// a moment: the moment decides only a row recorded nowhere.
func TestARowKeyedAtAMomentKeepsItsStoredRank(t *testing.T) {
	// Arrange: another daemon recorded the bubble at a key of its own.
	store := newFakeDurableRows()
	r, _ := daemonOver(t, store)
	_ = feedRows(r, rootFeed())
	recorded := feedorder.Follower(feedorder.EntryBase(feedorder.ClassOwn, 5_000, 0), 3)
	if err := store.PutDurableFeedRow(context.Background(), wsm.DurableFeedRow{
		Workspace: testWorkspace, RowID: childRow("ws-child").GetId().GetValue(), Plane: int(planeLive), OrderKey: recorded, Row: []byte{},
	}); err != nil {
		t.Fatalf("PutDurableFeedRow: %v", err)
	}

	// Act
	r.UpsertDurableAt(testWorkspace, rootFeed(), childRow("ws-child"), time.UnixMilli(9_000))

	// Assert
	rows := feedRows(r, rootFeed())
	if len(rows) != 1 || rows[0].GetOrder().GetKey() != recorded {
		t.Fatalf("rows = %+v, want the bubble at its recorded key %q", rows, recorded)
	}
}

// A ROW ALREADY DRAWN keeps its key when it is published at another moment.
func TestARowAlreadyDrawnKeepsItsKeyAtAnotherMoment(t *testing.T) {
	// Arrange
	r, _ := daemonOver(t, newFakeDurableRows())
	r.UpsertDurableAt(testWorkspace, rootFeed(), childRow("ws-child"), time.UnixMilli(5_000))
	first := feedRows(r, rootFeed())[0].GetOrder().GetKey()

	// Act
	r.UpsertDurableAt(testWorkspace, rootFeed(), childRow("ws-child"), time.UnixMilli(9_000))

	// Assert
	if got := feedRows(r, rootFeed())[0].GetOrder().GetKey(); got != first {
		t.Fatalf("key = %q, want the first key %q", got, first)
	}
}

func TestUpsertDurableAtRefusesTheZeroMoment(t *testing.T) {
	// Arrange
	r, _ := daemonOver(t, newFakeDurableRows())
	defer func() {
		if recover() == nil {
			t.Fatal("UpsertDurableAt took the zero moment, want a panic")
		}
	}()

	// Act
	r.UpsertDurableAt(testWorkspace, rootFeed(), childRow("ws-child"), time.Time{})
}
