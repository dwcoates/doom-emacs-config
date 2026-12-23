package server

import (
	"context"
	"fmt"

	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"

	"zettel/daemon/internal/account"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/replyquote"
	"zettel/daemon/internal/resolve/feed"
)

// quoteBubble is SAID replying to QUOTED, the root-feed bubble ROW names, in
// workspace WS: replyquote.Quote, and when the bubble was said before the
// workspace's most recent compaction, with the note naming the transcript that
// still holds it (replyquote.PrecompactionNote). The note rides the quote's
// block, so the agent reads it with the quote and the expanded bubble draws it.
//
// The transcript is the workspace session's own: a compaction appends its
// boundary to the vendor's transcript, so the conversation it summarized stays
// above that boundary in the same file. A workspace with no session, or a
// session naming no config root or vendor session, cannot have a bubble from
// before a compaction, so the quote is refused rather than sent without the
// path.
func (s *server) quoteBubble(ctx context.Context, ws ids.WorkspaceID, said *conversationv1.UserSaid, quoted feed.RowText, row *frontendv1.FeedId) (*conversationv1.UserSaid, error) {
	if !quoted.BeforeCompaction {
		return replyquote.Quote(said, quoted.Markdown, quoted.Prompt, row.GetValue()), nil
	}
	record, err := s.deps.DB.Workspace(ctx, ws)
	if err != nil {
		return nil, fmt.Errorf("quote precompaction row %q: read workspace %s: %w", row.GetValue(), ws, err)
	}
	session, has, err := s.deps.DB.Session(ctx, ws)
	if err != nil {
		return nil, fmt.Errorf("quote precompaction row %q: read session of workspace %s: %w", row.GetValue(), ws, err)
	}
	if !has || session.ConfigDir == "" || session.VendorSessionID == "" {
		return nil, fmt.Errorf("quote precompaction row %q: workspace %s has no session transcript to name (has session %v, config dir %q, vendor session %q)",
			row.GetValue(), ws, has, session.ConfigDir, session.VendorSessionID)
	}
	transcript := account.TranscriptPath(session.ConfigDir, record.Dir, session.VendorSessionID)
	return replyquote.QuoteWithNote(said, quoted.Markdown, quoted.Prompt, row.GetValue(), replyquote.PrecompactionNote(transcript)), nil
}
