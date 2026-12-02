package feed

import (
	"slices"
	"strings"

	"agentrepl/logging/logsite"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/feedid"
	"agent-repld/internal/ids"
)

// The feed resolver's read side for bubble selection (reply-to mode). The
// resolver draws every row, so it owns which rows are SELECTABLE (stamped on the
// row itself, FeedRow.selectable), what each selectable row SAYS, and the
// ordered turn boundaries the composer's `M-s-j`/`M-s-k` walk. The SELECTION
// CURSOR itself (which row is selected, and its pushes) is the server's: this
// package answers only what can be selected and what it said.

// recordFinalAnswer appends one concluded turn's answering row to the
// workspace's ordered selectable set and copies its settled markdown. It is
// called from the conclusion site under r.mu, append-once by FeedId value
// because a terminal replays across planes.
func (r *resolver) recordFinalAnswer(s *wsState, id *frontendv1.FeedId, unit string) {
	value := id.GetValue()
	if value == "" {
		return
	}
	if !s.finalAnswerSeen[value] {
		s.finalAnswerSeen[value] = true
		s.finalAnswers = append(s.finalAnswers, id)
	}
	// The markdown is (re)copied on every conclusion: a terminal that replays
	// after the fold settled carries the same text, and a fold that grew
	// between drawings is captured at its latest settled state, which is what
	// the user saw as the final answer.
	if fold, ok := s.foldOfAnswer(id, unit); ok {
		s.answerMarkdown[value] = fold.markdown
		r.tellAnswerSettled(s.id, fold)
	}
}

// tellAnswerSettled hands FOLD's settled markdown and settle instant to
// Deps.AnswerSettled, OFF the resolver's lock (Deps.Go), on every conclusion
// alike: the receiver orders by the instant, so a replayed conclusion and two
// answers told out of order record the same thing.
func (r *resolver) tellAnswerSettled(ws ids.WorkspaceID, fold *proseState) {
	if r.deps.AnswerSettled == nil {
		return
	}
	markdown, at := fold.markdown, fold.settledAtMs
	r.deps.Go(func() { r.deps.AnswerSettled(ws, markdown, at) })
}

// foldOfAnswer is the fold that OWNS the answering row, which is NOT always
// the fold filed under the named unit. A response block delivered under two
// divergent activity ids leaves one row standing and retires the other fold,
// and the retired unit is ALIASED onto the survivor's row (response.go's
// aliasAnswerRow) so a terminal naming it still resolves. Reading the named
// unit's fold in that case would copy the RETIRED FRAGMENT's partial text as
// the final answer's markdown, and would find no row to re-stamp at all — so
// the row's own owner is looked up first, and the named unit's fold is the
// fallback for every ordinary answer, where the two are the same fold.
func (s *wsState) foldOfAnswer(id *frontendv1.FeedId, unit string) (*proseState, bool) {
	if _, fold, ok := s.foldOfRow(id); ok {
		return fold, true
	}
	fold, ok := s.responses[unit]
	return fold, ok
}

// restampFinalAnswer re-publishes an already-drawn answer row with
// final_answer=true, and REPORTS WHETHER IT FOUND ONE TO STAMP. False is the
// whole of "the terminal named an answer no drawn response row resolves": the
// fold is gone, or it drew no row, or the row has left the feed. The caller
// raises the final-answer fault on it rather than concluding silently.
//
// restampFinalAnswer re-publishes an already-drawn answer row with
// final_answer=true. The response frames precede the turn's terminal both live
// and on history replay, so the answering row was drawn WITHOUT the flag by the
// time the terminal names it the answer. Rather than recompose the bubble (and
// risk drifting from drawResponse's arm/notice/usage handling), this re-pushes
// the row the fold already composed, reusing it verbatim and flipping only the
// data flag. It is the ONE site that makes the green appear at turn-end AND on
// a reloaded/replayed feed with no live turn-ended event: replay runs the same
// terminal path, so the recorded answer row is re-stamped there too. The write
// is idempotent — an already-stamped row upserts to an equal snapshot, which
// upsert drops as churn.
func (r *resolver) restampFinalAnswer(s *wsState, id *frontendv1.FeedId, unit string) bool {
	fold, ok := s.foldOfAnswer(id, unit)
	if !ok || fold.row == nil {
		return false
	}
	f := r.feed(s, fold.feed)
	existing, ok := f.rows[fold.row.GetValue()]
	if !ok {
		return false
	}
	resp := existing.GetActivity().GetResponse()
	if resp == nil {
		// A ROW THAT IS NOT A RESPONSE BUBBLE IS NOT AN ANSWER. Rule 1 asks for
		// a drawn, NON-THINKING response row, and this is the one place that can
		// tell: a thinking bubble folds through its own map and its row carries
		// no response arm.
		return false
	}
	if resp.GetFinalAnswer() {
		// ALREADY GREEN — the terminal replayed across planes. Landed, and the
		// upsert it would produce is churn.
		return true
	}
	return r.restateRow(s, placement{feed: fold.feed}, existing, true, unclonable{
		operation: "daemon.feed.final_answer_restamp_unclonable",
		message:   logsite.Msg("the recorded answer row could not be cloned to stamp final_answer"),
		context:   dlog.Context{"unit": unit, "row": fold.row.GetValue()},
	}, func(clone *frontendv1.FeedRow) {
		bubble := clone.GetActivity().GetResponse()
		bubble.FinalAnswer = true
		// THE FINAL ANSWER CARRIES THE TURN'S WHOLE FRESH INPUT. The bubble
		// landed with its own frozen delta; turning green re-stamps it ONCE with
		// the main agent's turn tally (usage.go), keeping its settled instant.
		if s.stampFinalAnswerTotal(fold) {
			bubble.Usage = usageStamp(fold, bubble.GetUsage().GetAtMs())
		}
	})
}

// FinalResponses answers the workspace's ordered selectable final-response
// rows — the rows drawn with the green final-answer border, oldest first, so
// the last element is the most recent. It returns a copy so a caller may hold
// it without racing later conclusions. An empty slice is a workspace with no
// final responses yet, never an error.
func (r *resolver) FinalResponses(ws ids.WorkspaceID) []*frontendv1.FeedId {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	s, ok := r.workspaces[ws]
	if !ok {
		return nil
	}
	out := make([]*frontendv1.FeedId, len(s.finalAnswers))
	copy(out, s.finalAnswers)
	return out
}

// TurnBoundaryKind is which end of a turn a TurnBoundary row is.
type TurnBoundaryKind int

const (
	// TurnBoundaryPrompt is a prompt a rollback can reach: it opens a turn.
	TurnBoundaryPrompt TurnBoundaryKind = iota
	// TurnBoundaryResponse is a final response: it concludes a turn.
	TurnBoundaryResponse
)

func (k TurnBoundaryKind) String() string {
	if k == TurnBoundaryPrompt {
		return "prompt"
	}
	return "response"
}

// TurnBoundary is one row the composer's turn-boundary step walks.
type TurnBoundary struct {
	// Row is the root-feed row.
	Row *frontendv1.FeedId
	// Kind is whether the row opens its turn or concludes it.
	Kind TurnBoundaryKind
}

// TurnBoundaries answers the prompts a rollback can reach (RollbackPrompts)
// and the final responses (FinalResponses) as ONE sequence, oldest first, in
// the root feed's own drawn order, so the two kinds interleave exactly as the
// reader sees them. A final response that is no longer drawn on the root feed
// is not a row a reader can step to, so the walk leaves it out. Empty is
// "nothing to step to", never an error.
func (r *resolver) TurnBoundaries(ws ids.WorkspaceID) []TurnBoundary {
	r.prime(ws)
	r.mu.Lock()
	defer r.mu.Unlock()
	s, ok := r.workspaces[ws]
	if !ok {
		return nil
	}
	f, ok := s.feeds[r.feedKey(ws, feedid.Feed{Root: true})]
	if !ok {
		return nil
	}
	kinds := make(map[string]TurnBoundaryKind, len(s.finalAnswers))
	for _, id := range s.finalAnswers {
		kinds[id.GetValue()] = TurnBoundaryResponse
	}
	for _, prompt := range r.rollbackPrompts(s) {
		kinds[prompt.row.GetValue()] = TurnBoundaryPrompt
	}
	var out []TurnBoundary
	for _, id := range f.order {
		if kind, ok := kinds[id]; ok {
			out = append(out, TurnBoundary{Row: f.rows[id].GetId(), Kind: kind})
		}
	}
	return out
}

// RowText is one root-feed bubble's text and which side of the conversation
// said it.
type RowText struct {
	// Markdown is the row's text as markdown source, verbatim.
	Markdown string
	// Prompt is true for a prompt (a user's, or one agent's to another) and
	// false for an agent's response bubble, so a quote can say which it quotes.
	Prompt bool
	// BeforeCompaction is true when the row sits above the feed's newest
	// compaction divider: it was said before the workspace's most recent
	// compaction. False when the feed holds no compaction divider.
	BeforeCompaction bool
}

// SelectableText answers the text of one selectable root-feed row as
// markdown, and whether the daemon deems the feedid selectable at all. It reads
// the row exactly as it was last published, so what a reply prepends and what
// the composer searches is what the reader saw. A miss (false) is a feedid that
// names no selectable row of this workspace's root feed — the caller's to
// refuse, never to paper over with an empty text.
func (r *resolver) SelectableText(ws ids.WorkspaceID, id *frontendv1.FeedId) (RowText, bool) {
	r.prime(ws)
	return r.rootRowText(ws, id, selectableMarkdown)
}

// BubbleText answers the text of one root-feed bubble as markdown, whether or
// not it can be selected: a thinking bubble has text a link clicked inside it
// can quote, though the reader never selects it. A miss (false) is a feedid
// that names no landed bubble of this workspace's root feed.
func (r *resolver) BubbleText(ws ids.WorkspaceID, id *frontendv1.FeedId) (RowText, bool) {
	r.prime(ws)
	return r.rootRowText(ws, id, bubbleMarkdown)
}

// rootRowText reads the root-feed row ID names, as last published, through
// RULE.
func (r *resolver) rootRowText(ws ids.WorkspaceID, id *frontendv1.FeedId, rule func(*frontendv1.FeedRow) (string, bool)) (RowText, bool) {
	r.mu.Lock()
	defer r.mu.Unlock()
	s, ok := r.workspaces[ws]
	if !ok {
		return RowText{}, false
	}
	root, ok := s.feeds[r.feedKey(ws, feedid.Feed{Root: true})]
	if !ok {
		return RowText{}, false
	}
	row, ok := root.rows[id.GetValue()]
	if !ok {
		return RowText{}, false
	}
	markdown, ok := rule(row)
	return RowText{Markdown: markdown, Prompt: isPromptRow(row), BeforeCompaction: beforeCompaction(root, id.GetValue())}, ok
}

// beforeCompaction reports whether the row ID sits above F's newest compaction
// divider (the newest separation that compacted, not one that cleared).
func beforeCompaction(f *feedState, id string) bool {
	order := durableOrder(f)
	compacted := newestIndex(f, order, compactsContext)
	if compacted < 0 {
		return false
	}
	at := slices.Index(order, id)
	return at >= 0 && at < compacted
}

// bubbleMarkdown is THE ONE RULE for which rows are bubbles with text, and
// what each says: a prompt (a user's or another agent's) or a LANDED response
// bubble (final, interim or thinking); a response still arriving, a broken one
// and a vendor notice are not, and neither is any other kind.
func bubbleMarkdown(row *frontendv1.FeedRow) (string, bool) {
	switch {
	case row.GetUserPrompt() != nil:
		return joinPromptText(userPromptTexts(row.GetUserPrompt())), true
	case row.GetAgentPrompt() != nil:
		return joinPromptText(agentPromptTexts(row.GetAgentPrompt())), true
	case row.GetActivity().GetResponse() != nil:
		resp := row.GetActivity().GetResponse()
		if resp.GetNotice() != nil || resp.GetSuccess() == nil {
			return "", false
		}
		return resp.GetSuccess().GetProse().GetProse().GetSource().GetMarkdown(), true
	}
	return "", false
}

// selectableMarkdown is THE ONE RULE for which rows the reader can select, and
// what a selected row says: every bubble with text (bubbleMarkdown) except a
// THINKING bubble and an INTERIM response. A click on either only expands it,
// with no selection (owner specification, 2026-10-14, extended to the interim
// the same day), so the daemon never offers one for selection and refuses a
// click that names one. Stamping (stampSelectable) and reading
// (SelectableText) both go through it, so a row is selectable exactly when its
// text can be read as a selection's. The interim flag is stamped before the
// selectable one on the one write path (`upsert`), so the edge that proves a
// response interim republishes it unselectable. A response is INTERIM here
// exactly as the webapp draws one (response.ts `isInterimResponse`): flagged
// interim and not the turn's answer, which stays selectable whatever follows
// it (a broken one is no bubble with text at all).
func selectableMarkdown(row *frontendv1.FeedRow) (string, bool) {
	resp := row.GetActivity().GetResponse()
	if resp.GetThinking() || (resp.GetInterim() && !resp.GetFinalAnswer()) {
		return "", false
	}
	return bubbleMarkdown(row)
}

// stampSelectable states FeedRow.selectable on a row about to be published to
// FEED: present exactly when the row is on the ROOT feed and selectableMarkdown
// admits it, absent otherwise (a sub-feed's rows are never selectable).
func stampSelectable(feed feedid.Feed, row *frontendv1.FeedRow) {
	if _, ok := selectableMarkdown(row); ok && feed.Root {
		row.Selectable = &frontendv1.FeedRowSelectable{}
		return
	}
	row.Selectable = nil
}

// userPromptTexts answers a user prompt's text blocks, in order.
func userPromptTexts(prompt *frontendv1.FeedUserPrompt) []string {
	var out []string
	for _, block := range prompt.GetSuccess().GetBody().GetBlocks() {
		if text := block.GetText(); text != nil {
			out = append(out, text.GetProse().GetSource().GetMarkdown())
		}
	}
	return out
}

// agentPromptTexts answers an agent prompt's text blocks, in order.
func agentPromptTexts(prompt *frontendv1.FeedAgentPrompt) []string {
	var out []string
	for _, block := range prompt.GetBody().GetBlocks() {
		if text := block.GetText(); text != nil {
			out = append(out, text.GetProse().GetSource().GetMarkdown())
		}
	}
	return out
}

// joinPromptText joins a prompt's text blocks with a blank line between each,
// the markdown paragraph break a reader sees between them.
func joinPromptText(texts []string) string {
	return strings.Join(texts, "\n\n")
}
