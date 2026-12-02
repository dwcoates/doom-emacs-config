package footer

import (
	"slices"
	"testing"

	workspacev1 "agentrepl/proto/workspace/v1"

	"google.golang.org/protobuf/proto"
)

func TestTheSubscriptionsChipCountsTheRows(t *testing.T) {
	tests := []struct {
		name      string
		followed  []OpenChild
		wantCount uint32
	}{
		{name: "no subscription raises no chip"},
		{name: "two subscriptions", followed: []OpenChild{openChild("a", false), openChild("b", true)}, wantCount: 2},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)

			// Act
			h.r.SetSubscriptions(testWS, tt.followed)

			// Assert
			chip := h.view(t).GetStrip().GetLiveWork().GetSubscriptions()
			if chip.GetCount() != tt.wantCount || (chip != nil) != (tt.wantCount > 0) {
				t.Fatalf("subscriptions chip = %v, want count %d", chip, tt.wantCount)
			}
		})
	}
}

func TestTheSubscriptionsPanelListsRowsInTheTrackersOrderAndIsTheChildrenRowShape(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	followed := []OpenChild{openChild("b", false), openChild("a", true)}

	// Act
	h.r.SetSubscriptions(testWS, followed)

	// Assert
	panel := h.view(t).GetExpanded().GetSubscriptions()
	var got []string
	for _, row := range panel.GetRows() {
		got = append(got, row.GetName().GetText())
	}
	if want := []string{"b", "a"}; !slices.Equal(got, want) {
		t.Fatalf("rows = %v, want %v", got, want)
	}
	for i, row := range childRows(followed) {
		if !proto.Equal(row, panel.GetRows()[i]) {
			t.Errorf("row %d = %v, want the children panel's row %v", i, panel.GetRows()[i], row)
		}
	}
}

func TestEmptyingTheSubscriptionsRetiresTheChipAndEmptiesThePanel(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetSubscriptions(testWS, []OpenChild{openChild("a", false)})

	// Act
	h.r.SetSubscriptions(testWS, nil)

	// Assert
	view := h.view(t)
	if view.GetStrip().GetLiveWork().GetSubscriptions() != nil || len(view.GetExpanded().GetSubscriptions().GetRows()) != 0 {
		t.Fatalf("chip %v panel %v, want both empty", view.GetStrip().GetLiveWork().GetSubscriptions(), view.GetExpanded().GetSubscriptions())
	}
}

func TestASubscribedWorkspaceWithNeitherAMarkNorTheSettledFlagOrBothFailsHard(t *testing.T) {
	tests := []struct {
		name string
		row  OpenChild
	}{
		{"neither a mark nor settled", OpenChild{Name: "a"}},
		{"both a mark and settled", OpenChild{Name: "a", Settled: true, Mark: openChild("a", false).Mark}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)

			// Act / Assert
			defer func() {
				if recover() == nil {
					t.Fatal("expected a panic")
				}
			}()
			h.r.SetSubscriptions(testWS, []OpenChild{tt.row})
		})
	}
}

func TestASettledSubscribedWorkspaceDrawsARowWithNoMark(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetSubscriptions(testWS, []OpenChild{{Ref: &workspacev1.WorkspaceRef{Id: "ws-a"}, Name: "a", Settled: true}})

	// Assert
	rows := h.view(t).GetExpanded().GetSubscriptions().GetRows()
	if len(rows) != 1 || rows[0].Mark != nil {
		t.Fatalf("rows = %v, want the one row with no mark", rows)
	}
}
