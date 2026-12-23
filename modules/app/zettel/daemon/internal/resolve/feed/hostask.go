package feed

import (
	"context"

	"google.golang.org/protobuf/proto"

	zettelv1 "zettel/proto/zettel/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/ids"
)

// THE HOST VIEW'S ASK (zettel.v1.HostWorkspace.ask): the root feed's oldest
// standing ask, as Emacs answers it by number. It is the same ask a typed
// answer goes to (oldestStandingAsk), projected onto the choices a number
// names.
//
// THE SNAPSHOT LIVES OFF THE FEED'S LOCK. The server composes the host view
// from it, and the composition must never wait on the feed's mutex: the feed
// calls out while holding it, and a reader taking it from the other side is a
// lock-order inversion waiting to happen. So every card draw recomputes the
// view under the feed's lock (refreshHostAsk), stores it under askMu, and
// emits the workspace on askChanges when it moved; the server follows that
// stream and republishes from HostAsk.

const opHostAsk = "daemon.feed.host_ask"

// HostAsk answers the workspace's standing ask as the host view carries it,
// nil when none stands. The value is IMMUTABLE: refreshHostAsk replaces a
// workspace's entry whole and never edits one, so the answer is shared rather
// than copied, and no caller may edit it.
func (r *resolver) HostAsk(ws ids.WorkspaceID) *zettelv1.HostAsk {
	r.prime(ws)
	r.askMu.Lock()
	defer r.askMu.Unlock()
	return r.hostAsks[ws]
}

// WatchHostAsks yields every workspace whose standing ask moved, from this
// call on, until ctx is cancelled, each counted as work in flight until the
// reader acks it.
func (r *resolver) WatchHostAsks(ctx context.Context) (<-chan ids.WorkspaceID, func()) {
	return r.askChanges.SubscribeCounted(ctx)
}

// refreshHostAsk recomputes s's host-view ask and, when it moved, stores it
// and announces the workspace. Called under the feed's lock after every edge
// that can change which ask stands or what it offers: a card's draw, a draft
// edit, a delivery's release, a reset.
func (r *resolver) refreshHostAsk(s *wsState) {
	view := r.hostAskView(s)
	r.askMu.Lock()
	previous, had := r.hostAsks[s.id]
	moved := had != (view != nil) || (view != nil && !proto.Equal(previous, view))
	if moved {
		if view == nil {
			delete(r.hostAsks, s.id)
		} else {
			r.hostAsks[s.id] = view
		}
	}
	r.askMu.Unlock()
	if !moved {
		return
	}
	r.logger(s.id).Info(opHostAsk, "the host view's standing ask moved", dlog.Context{
		"standing": view != nil,
		"row":      view.GetRow().GetValue(),
		"kind":     hostAskKind(view),
	})
	r.askChanges.Emit(s.id)
}

// hostAskView projects the root feed's oldest standing ask, nil when none
// stands.
func (r *resolver) hostAskView(s *wsState) *zettelv1.HostAsk {
	ask, found := r.oldestStandingAsk(s, r.feedKey(s.id, feedid.Feed{Root: true}))
	if !found {
		return nil
	}
	switch ask.Kind {
	case AskPermission:
		p := s.permissionRows[ask.ID]
		permission := &zettelv1.HostAskPermission{}
		if p.card.GetStandingOffered() != nil {
			permission.StandingOffered = &zettelv1.HostAskPermissionStandingOffered{}
		}
		return &zettelv1.HostAsk{
			Row:  p.row,
			Kind: &zettelv1.HostAsk_Permission{Permission: permission},
		}
	case AskQuestion:
		q := s.questionAsks[ask.ID]
		question, ok := r.hostAskQuestion(s, q)
		if !ok {
			return nil
		}
		return &zettelv1.HostAsk{
			Row:  q.row,
			Kind: &zettelv1.HostAsk_Question{Question: question},
		}
	}
	panic("feed: oldestStandingAsk answered an unnamed ask kind")
}

// hostAskQuestion projects a standing batch's SHOWN question. A question the
// vendor served with neither selection arm offers nothing to number: it is
// recorded at ERROR and the ask is left out of the host view, so a typed
// number stays text rather than naming a choice the card does not draw.
func (r *resolver) hostAskQuestion(s *wsState, q *questionState) (*zettelv1.HostAskQuestion, bool) {
	asked := q.batch.GetQuestions()[q.active]
	options := hostAskOptions(servedLabels(asked))
	question := &zettelv1.HostAskQuestion{QuestionText: asked.GetQuestion().GetText()}
	switch {
	case asked.GetSingleSelect() != nil:
		question.Selection = &zettelv1.HostAskQuestion_SingleSelect{
			SingleSelect: &zettelv1.HostAskQuestionSingleSelect{Options: options},
		}
	case asked.GetMultiSelect() != nil:
		question.Selection = &zettelv1.HostAskQuestion_MultiSelect{
			MultiSelect: &zettelv1.HostAskQuestionMultiSelect{Options: options},
		}
	default:
		r.logger(s.id).Error(opHostAsk, "the shown question carries no selection arm; the host view names no ask",
			dlog.Context{"row": q.row.GetValue(), "question": q.active})
		return nil, false
	}
	return question, true
}

// hostAskOptions wraps served labels as the host view's numbered options, in
// the served order.
func hostAskOptions(labels []string) []*zettelv1.HostAskQuestionOption {
	options := make([]*zettelv1.HostAskQuestionOption, 0, len(labels))
	for _, label := range labels {
		options = append(options, &zettelv1.HostAskQuestionOption{Label: label})
	}
	return options
}

// hostAskKind names a host-view ask's arm for the log, "" when none stands.
func hostAskKind(ask *zettelv1.HostAsk) string {
	switch ask.GetKind().(type) {
	case *zettelv1.HostAsk_Permission:
		return "permission"
	case *zettelv1.HostAsk_Question:
		return "question"
	}
	return ""
}
