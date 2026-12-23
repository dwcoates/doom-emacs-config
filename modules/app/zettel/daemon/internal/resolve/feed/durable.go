package feed

import (
	"context"
	"fmt"
	"strconv"

	"zettel/logging/logsite"
	frontendv1 "zettel/proto/frontend/v1"

	"google.golang.org/protobuf/proto"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/feedorder"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// The operation this file's records carry.
const opDurable = "daemon.feed.durable"

// recordDurable writes one durable row, as just published and at its order key,
// through to Deps.DurableRows. SETTLEDFROM is the pin key the row stood at
// before this publication settled it, empty for every other publication. The
// row is encoded under the lock, as published, and written once the lock is
// released, in the order the holds released (storework.go). The caller holds
// the lock.
//
// A FAILED RECORD IS AN ERROR, AND THE ROW STANDS: it is drawn for every reader
// of this daemon, and only a new daemon would miss it.
func (r *resolver) recordDurable(s *wsState, feed feedid.Feed, id, settledFrom string) {
	if r.deps.DurableRows == nil {
		return
	}
	f := r.feed(s, feed)
	published, rank := f.rows[id], f.rank[id]
	fields := dlog.Context{"feed": f.key, "row": id, "key": rank.key, "settled_from": settledFrom}
	log := r.logger(s.id)
	encoded, err := proto.Marshal(published)
	if err != nil {
		fields["cause"] = err.Error()
		log.Error(opDurable, "a durable row could not be encoded; a new daemon will not draw it", fields)
		return
	}
	row := wsm.DurableFeedRow{
		Workspace: s.id, RowID: id, Plane: int(rank.plane), OrderKey: rank.key, SettledFrom: settledFrom, Row: encoded,
	}
	r.writeAfterUnlock(func(ctx context.Context) error { return r.deps.DurableRows.PutDurableFeedRow(ctx, row) },
		func(err error) {
			fields["cause"] = err.Error()
			log.Error(opDurable, "a durable row could not be recorded; a new daemon will not draw it", fields)
		}, nil)
}

// restoreDurable draws a workspace's recorded durable rows again, each on its
// own feed and at the order key it was first drawn at, so the rows stand where
// they stood before this daemon. It runs once, as the workspace's feed state is
// born, from the rows PRIMED read off the lock (prime.go). The caller holds
// the lock.
//
// A ROW THAT CANNOT BE READ BACK IS AN ERROR and is drawn nowhere; the others
// are still drawn.
func (r *resolver) restoreDurable(s *wsState, primed *primedWorkspace) {
	undecodable := logsite.Msg("a durable row could not be decoded and is drawn nowhere")
	if r.deps.DurableRows == nil {
		return
	}
	log := r.logger(s.id)
	rows, err := primed.durable, primed.durableErr
	if err != nil {
		log.Error(opDurable, "the durable rows could not be read; none is drawn again", dlog.Context{"cause": err.Error()})
		return
	}
	drawn := 0
	for _, stored := range rows {
		fields := dlog.Context{"row": stored.RowID, "key": stored.OrderKey}
		// A MERGE HEAD STORED WITH ITS RETIRED LABEL is read as layout 175
		// will rewrite it, so a head the layout step has not yet reached
		// is drawn rather than refused.
		row, raw, err := wsm.DecodeDurableFeedRow(stored.Row)
		if err != nil {
			fields["cause"] = err.Error()
			log.Log(dlog.LevelError, opDurable, undecodable, fields)
			continue
		}
		if retiredMergeTab(row) {
			log.Info(opDurable, "a durable merge tab of a kind this daemon no longer draws is not drawn again", fields)
			continue
		}
		// A ROW CARRYING FIELDS THIS BUILD HAS NO DESCRIPTOR FOR is refused
		// alone: served, the webapp refuses the whole page it is on. A retired
		// shape is re-encoded by a wsm layout step, so one reaching here is a
		// retirement no step carried over.
		if carriesUnknownFields(raw, row) {
			log.Error(opDurable, "a durable row carries fields this build has no descriptor for and is drawn nowhere", fields)
			continue
		}
		ref, err := r.deps.Decode(row.GetId())
		if err != nil {
			fields["cause"] = err.Error()
			log.Error(opDurable, "a durable row's id names no feed and is drawn nowhere", fields)
			continue
		}
		rank := rowRank{plane: rowPlane(stored.Plane), key: stored.OrderKey}
		// A restored merge head is repainted with the daemon's default unless
		// the reader folded it (mergefold.go).
		r.resettleRestoredMergeFold(s, row)
		if err := reserveOrder(r.feed(s, ref.Feed), stored.OrderKey); err != nil {
			fields["cause"] = err.Error()
			log.Error(opDurable, "a durable row's order key cannot be read and the row is drawn nowhere", fields)
			continue
		}
		// The row keeps the instant it was first drawn, which its hover
		// stamp recorded, rather than this daemon's (hover.go).
		recordRestoredDrawn(r.feed(s, ref.Feed), row.GetId().GetValue(), row)
		r.upsert(s, placement{feed: ref.Feed, inherit: &rank}, row, true)
		drawn++
	}
	if drawn > 0 {
		log.Info(opDurable, "drew this workspace's durable rows again, each where it stood", dlog.Context{"rows": drawn})
	}
}

// forgetDurable drops a workspace's recorded durable rows, as a reset drops
// the rows themselves, once the lock is released (storework.go). The caller
// holds the lock.
func (r *resolver) forgetDurable(ws ids.WorkspaceID) {
	if r.deps.DurableRows == nil {
		return
	}
	log := r.logger(ws)
	r.writeAfterUnlock(func(ctx context.Context) error { return r.deps.DurableRows.ClearDurableFeedRows(ctx, ws) },
		func(err error) {
			log.Error(opDurable, "the durable rows could not be forgotten; a new daemon would draw the reset conversation's rows again",
				dlog.Context{"cause": err.Error()})
		}, nil)
}

// reserveOrder advances a feed's key counters past a key restored into it, so
// a row this daemon mints later can never take a restored row's key or sort
// above it: the counters live only in memory, and a new daemon's start at zero.
func reserveOrder(f *feedState, key string) error {
	if base, n, follower, err := feedorder.SplitFollower(key); follower {
		if err != nil {
			return err
		}
		if f.followers[base] < n {
			f.followers[base] = n
		}
		return nil
	}
	const subWidth = 8
	if len(key) <= subWidth {
		return fmt.Errorf("the order key %q is too short to be an entry key", key)
	}
	base := key[:len(key)-subWidth]
	sub, err := strconv.ParseUint(key[len(key)-subWidth:], 16, 32)
	if err != nil {
		return fmt.Errorf("the order key %q has no entry index: %w", key, err)
	}
	if uint64(f.entryRows[base]) <= sub {
		f.entryRows[base] = uint32(sub) + 1
	}
	return nil
}

// retiredMergeTab reports whether ROW is a merge tab recorded with a kind
// arm frontend.v1.FeedMergeTab has retired (the conflicts and fixes tabs, now
// parts of a commit's and a run's subtabs): it decodes with no kind, and no
// client can draw it.
// carriesUnknownFields reports whether ROW, decoded from RAW, carries anywhere
// in it a field this build has no descriptor for: proto.Equal compares unknown
// fields, so the row differs from RAW decoded with them discarded.
func carriesUnknownFields(raw []byte, row *frontendv1.FeedRow) bool {
	known := &frontendv1.FeedRow{}
	if err := (proto.UnmarshalOptions{DiscardUnknown: true}).Unmarshal(raw, known); err != nil {
		return true
	}
	return !proto.Equal(row, known)
}

func retiredMergeTab(row *frontendv1.FeedRow) bool {
	tab := row.GetMergeTab()
	return tab != nil && tab.GetKind() == nil
}

// rankRead is the store's answer for where one durable row is recorded
// (DurableRows.DurableFeedRowRank), read off the lock.
type rankRead struct {
	plane int
	key   string
	found bool
	err   error
}

// recordedRank is AT for the first draw in this daemon of durable row ID on
// feed F: the rank the store records it at (READ), when it records it. A
// ROW'S ORDER KEY IS FIXED FOR ITS WHOLE LIFE (wsm.PutDurableFeedRow), but
// this daemon's memory of it is only what it restored as the workspace's feed
// state was born, and another daemon may record the row after that (a
// handover: both daemons write for the workspace until its transfer lands).
// Drawn at a key of its own, the row's record was refused and a new daemon
// never drew it again (2026-11-16, merge-queue-active-clock's merge head, 46
// times). A read that failed is an ERROR, and the row is drawn at a key of
// its own, whose record the store refuses if it disagrees. The caller holds
// the lock; the read was made before it was taken (upsertDurable).
func (r *resolver) recordedRank(s *wsState, f *feedState, id string, at placement, read rankRead) placement {
	fields := dlog.Context{"row": id}
	if read.err != nil {
		fields["cause"] = read.err.Error()
		r.logger(s.id).Error(opDurable, "could not read where a durable row is recorded; it is drawn at a key of its own", fields)
		return at
	}
	if !read.found {
		return at
	}
	if err := reserveOrder(f, read.key); err != nil {
		fields["cause"], fields["key"] = err.Error(), read.key
		r.logger(s.id).Error(opDurable, "a durable row's recorded order key cannot be read; it is drawn at a key of its own", fields)
		return at
	}
	r.logger(s.id).Info(opDurable, "a durable row this daemon never drew is drawn where the store records it", withKey(fields, read.key))
	at.inherit = &rowRank{plane: rowPlane(read.plane), key: read.key}
	return at
}

// withKey is FIELDS naming KEY.
func withKey(fields dlog.Context, key string) dlog.Context {
	fields["key"] = key
	return fields
}
