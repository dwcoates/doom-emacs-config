package wsm

import (
	"bytes"
	"context"
	"testing"

	frontendv1 "agentrepl/proto/frontend/v1"

	"google.golang.org/protobuf/proto"
	"google.golang.org/protobuf/reflect/protoreflect"
)

// todaysChild is a child bubble carrying every field today's build writes.
func todaysChild() *frontendv1.FeedChild {
	return &frontendv1.FeedChild{
		Head: &frontendv1.FeedChildHead{
			Mark:     &frontendv1.FeedChildMark{Arm: &frontendv1.FeedChildMarkArm{Name: "working"}},
			Name:     &frontendv1.FeedChildName{Text: "fix-the-thing"},
			Target:   &frontendv1.FeedChildTarget{Text: "master"},
			Standing: &frontendv1.FeedChildStanding{Standing: &frontendv1.FeedChildStanding_Open{Open: &frontendv1.FeedChildStandingOpen{}}},
			Runtime:  &frontendv1.FeedChildRuntime{StartedAtMs: 1_790_000_000_000},
		},
		Summary: &frontendv1.FeedChildSummary{ShortSummary: &frontendv1.FeedChildShortSummary{Text: "fixing the thing"}},
	}
}

// storedChildRow is a stored row whose child bubble is CHILD.
func storedChildRow(child *frontendv1.FeedChild) []byte {
	return marshalledOrPanic(&frontendv1.FeedRow{Row: &frontendv1.FeedRow_Child{Child: child}})
}

// staleChild is today's child bubble carrying the retired head glyph when
// GLYPH and the retired border when BORDER, as a build before layout 231
// stored it.
func staleChild(glyph, border bool) *frontendv1.FeedChild {
	child := todaysChild()
	if glyph {
		withRetiredBytes(child.Head, retiredChildHeadGlyphTag, []byte{0x0a, 0x03, 'k', 'i', 'd'})
	}
	if border {
		withRetiredBytes(child, retiredChildBorderTag, []byte{0x0a, 0x05, 'g', 'r', 'e', 'e', 'n'})
	}
	return child
}

// unknownAnywhere answers whether any message reachable from ROW carries
// unknown fields, as the resolver's restore refuses.
func unknownAnywhere(t *testing.T, row *frontendv1.FeedRow) bool {
	t.Helper()
	found, err := walkMessages(row.ProtoReflect(), func(m protoreflect.Message) (bool, error) {
		return len(m.GetUnknown()) != 0, nil
	})
	if err != nil {
		t.Fatal(err)
	}
	return found
}

func TestDropRetiredChildGlyphAndBorder(t *testing.T) {
	clean := storedChildRow(todaysChild())
	tests := []struct {
		name   string
		glyph  bool
		border bool
	}{
		{name: "a child carrying the retired glyph and border loses both", glyph: true, border: true},
		{name: "a child carrying the retired glyph alone loses it", glyph: true},
		{name: "a child carrying the retired border alone loses it", border: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			raw := storedChildRow(staleChild(tt.glyph, tt.border))

			// Act
			out, changed, err := DropRetiredChildGlyphAndBorder(raw)

			// Assert
			if err != nil || !changed {
				t.Fatalf("drop = (%v, %v), want a rewritten row", changed, err)
			}
			row := &frontendv1.FeedRow{}
			if err := proto.Unmarshal(out, row); err != nil {
				t.Fatalf("Unmarshal: %v", err)
			}
			if unknownAnywhere(t, row) {
				t.Fatalf("the rewritten row still carries unknown fields: %v", row)
			}
			if !bytes.Equal(out, clean) {
				t.Fatalf("rewritten row = %x, want today's row %x", out, clean)
			}
		})
	}
}

func TestDropRetiredChildGlyphAndBorderLeavesTodaysRowsAlone(t *testing.T) {
	tests := []struct {
		name string
		raw  []byte
	}{
		{name: "today's child row", raw: storedChildRow(todaysChild())},
		{name: "a merge head row", raw: storedHeadRow(&frontendv1.FeedMergeHead{BranchLine: &frontendv1.FeedMergeBranchLine{Source: &frontendv1.FeedMergeBranchLineSource{Text: "feature"}}})},
		{name: "a prompt row", raw: marshalledOrPanic(&frontendv1.FeedRow{Row: &frontendv1.FeedRow_AgentPrompt{AgentPrompt: &frontendv1.FeedAgentPrompt{}}})},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			out, changed, err := DropRetiredChildGlyphAndBorder(tt.raw)

			// Assert
			if err != nil || changed || !bytes.Equal(out, tt.raw) {
				t.Fatalf("drop = (%v, %v), want the row answered as it is", changed, err)
			}
		})
	}
}

func TestDropRetiredChildGlyphAndBorderRefusesARowThatDoesNotDecode(t *testing.T) {
	// Act
	_, changed, err := DropRetiredChildGlyphAndBorder([]byte{0xff, 0xff})

	// Assert
	if err == nil || changed {
		t.Fatalf("drop = (%v, %v), want an error and nothing rewritten", changed, err)
	}
}

func TestTheRetiredChildFieldsStepIsAdditiveWithARowRepair(t *testing.T) {
	// Arrange / Act
	step := migrationTo(t, 231)

	// Assert
	if step.Name != "durable_rows_retired_child_glyph_border" || step.Kind != MigrationAdditive || step.Rewrite == nil || step.DDL != "" {
		t.Fatalf("migration 231 = %s (%v), want durable_rows_retired_child_glyph_border, additive, a row repair alone", step.Name, step.Kind)
	}
}

func TestTheMigrationDropsStoredChildGlyphsAndBordersAndKeepsTheRest(t *testing.T) {
	// Arrange -- a layout-230 file holding a stale child bubble beside
	// today's, carried to layout 231 alone.
	path := fixtureAt(t, 230)
	withStepsThrough(t, 231)
	current := storedChildRow(todaysChild())
	execRaw(t, path, `INSERT INTO durable_feed_rows (workspace_id, row_id, plane, order_key, row) VALUES ('ws-1', 'child-stale', 0, 'k1', ?)`,
		storedChildRow(staleChild(true, true)))
	execRaw(t, path, `INSERT INTO durable_feed_rows (workspace_id, row_id, plane, order_key, row) VALUES ('ws-1', 'child-today', 0, 'k2', ?)`, current)

	// Act
	handle, err := Open(context.Background(), path, WithUnsyncedWrites())
	if err != nil {
		t.Fatalf("Open on a layout-230 database: %v", err)
	}
	defer handle.Close()

	// Assert
	s := handle.(*store)
	row := &frontendv1.FeedRow{}
	if err := proto.Unmarshal(scalar[[]byte](t, s, `SELECT row FROM durable_feed_rows WHERE row_id = 'child-stale'`), row); err != nil {
		t.Fatal(err)
	}
	if unknownAnywhere(t, row) {
		t.Fatalf("the stored stale child still carries a retired field: %v", row)
	}
	if got := scalar[[]byte](t, s, `SELECT row FROM durable_feed_rows WHERE row_id = 'child-today'`); !bytes.Equal(got, current) {
		t.Fatal("today's child row was rewritten")
	}
}
