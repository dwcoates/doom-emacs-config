package wsm

import (
	"context"
	"database/sql"

	"agentrepl/logging/logsite"
	frontendv1 "agentrepl/proto/frontend/v1"

	"google.golang.org/protobuf/encoding/protowire"
	"google.golang.org/protobuf/reflect/protoreflect"

	"agent-repld/internal/dlog"
)

// LAYOUT 231 DROPS THE STORED CHILD BUBBLES' RETIRED GLYPH AND BORDER. A child
// bubble's head led with a fixed kind glyph (FeedChildHead.glyph, 1) and the
// bubble wore a status-colored border (FeedChild.border, 3) until 2026-11-27
// (8bea60c80b), when the head took the child's status mark
// (FeedChildHead.mark, 6) and the border was retired. Every stored child row
// still carrying either was refused by the resolver's restore as carrying
// fields this build has no descriptor for (daemon.feed.durable), so no child
// bubble was redrawn after a boot. Neither field is carried onto a successor:
// the mark is derived from the child's live roster status, which the daemon
// republishes whenever it moves, so both are DROPPED.
//
// IT IS ADDITIVE, as every row rewrite is (TestAContractStepOnlyRemoves): the
// build before it reads a child row without the retired fields as any other.

// The retired child bubble fields this step drops.
const (
	retiredChildHeadGlyphTag protowire.Number = 1 // FeedChildHead.glyph
	retiredChildBorderTag    protowire.Number = 3 // FeedChild.border
)

// dropRetiredChildGlyphAndBorderRows is layout 231's row rewrite.
func dropRetiredChildGlyphAndBorderRows(ctx context.Context, tx *sql.Tx, log dlog.Logger) error {
	return rewriteDurableRows(ctx, tx, log, logsite.Msg("dropped the stored child bubbles' retired glyphs and borders"), DropRetiredChildGlyphAndBorder)
}

// DropRetiredChildGlyphAndBorder re-encodes one stored frontend.v1.FeedRow
// whose child bubble carries the retired head glyph or the retired border
// with both dropped, and reports whether it did. Every other row is answered
// as it is.
func DropRetiredChildGlyphAndBorder(raw []byte) ([]byte, bool, error) {
	return editFeedRow(raw, func(row *frontendv1.FeedRow) (bool, error) {
		return walkMessages(row.ProtoReflect(), func(m protoreflect.Message) (bool, error) {
			switch m.Interface().(type) {
			case *frontendv1.FeedChildHead:
				return dropUnknown(m, retiredChildHeadGlyphTag)
			case *frontendv1.FeedChild:
				return dropUnknown(m, retiredChildBorderTag)
			default:
				return false, nil
			}
		})
	})
}
