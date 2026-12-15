package feed

import (
	"fmt"
	"strings"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/feedorder"
)

// ROW ORDER: WHERE A ROW BELONGS, NEVER WHEN IT ARRIVED (owner ruling
// 2026-09-27: a late row is placed where it would have been had it not been
// late).
//
// Every row carries frontend.v1 FeedRowOrder: an opaque key, minted HERE at the
// row's first draw and never changed, which a feed's rows sort by — in this
// resolver's own order (feedState.order), in every page, and on every client,
// which draws the order verbatim. The key is built from facts that survive a
// daemon restart, so a restarted daemon mints the identical key for a row drawn
// from the same stored entry:
//
//	<class><at_ms:16 hex><ordinal:8 hex><sub:8 hex>   a row drawn from an entry
//	<base>.<n:8 hex>                                  a row the daemon made itself
//
//   - CLASS is the row's plane family: a fork's ported conversation (0), its
//     inherited past (1), and the workspace's own conversation (2), history and
//     live alike. The fork's past precedes everything the fork produced by
//     construction (lineage.go), so it sorts first whatever its places say.
//   - AT_MS AND ORDINAL are the entry's conversation place (conversation.v1
//     ConversationPlace, served as HistoryEntryAt.place): where the entry sits
//     in its conversation, which the store keeps from the entry's first stated
//     place, so re-reads and restarts serve the same one.
//   - SUB is the row's index among the rows first drawn from that one entry in
//     that one feed (an agent prompt's ends, a tool card and its detached
//     head).
//   - A ROW THE DAEMON MAKES ITSELF — a turn's end it composes, a mirrored
//     prompt, a divider, a panel — or one drawn from an entry whose serving side
//     stated no place, FOLLOWS the row before it: it takes that row's entry
//     base and the next follow count on it, so it sorts just after that row
//     and every earlier follower, and before the next entry's rows. The row it
//     follows is the one the replay last drew while a replay draws (placed, or
//     restated from the entry in force, never a restatement of another row),
//     and the feed's newest row of its class otherwise; with no such row, a
//     live one follows the moment it was made (orderNowBase).
//   - A ROW ONLY THIS DAEMON DRAWS AT ITS KEY — a live row it makes outside any
//     entry that no other daemon draws again where this one did (a prompt
//     mirrored ahead of its entry, a panel, a notice) — never follows a row
//     whose followers another daemon numbers: it is keyed at a moment of its
//     own (ownMoment), and a later such row follows that moment. A follow
//     count lives in one process's memory, so two daemons numbering the same
//     base mint the same key for two rows (2026-12-14, container-sidebar-
//     overhaul: the predecessor daemon mirrored a prompt as a turn's prompt's
//     first follower, its successor drew that turn's orphaned ending from the
//     record as the same first follower, and the webapp held both). The rows
//     that DO follow a base anywhere are the ones every daemon draws at the
//     same key (placement.persists): a replay's rows, a turn's ending drawn
//     from its recorded close, and a durable row, whose key a new daemon
//     restores and reserves (reserveOrder).
//
// The fixed-width hex fields make key order the numeric order of the places,
// and '.' (0x2E) sorts below every hex digit, so a follower lands between its
// base and the next entry. Every character is printable ASCII, so byte order
// and a client's code-unit order agree.

// orderClass is the leading character of a key: the plane family.
func orderClass(p rowPlane) byte {
	if p == planeInherited {
		return feedorder.ClassInherited
	}
	return feedorder.ClassOwn
}

// PINNED ROWS (frontend.v1 FeedRowOrder.pinned) are keyed in their own class,
// which sorts after every plane class, so a pinned row stands below every
// placed row of its feed however many arrive after it:
//
//	~<at_ms:16 hex><n:8 hex>   a pinned row: the moment it was pinned, and its
//	                           index among the rows pinned in that millisecond
//
// The moment makes a pin key unique across daemon restarts with no counter
// kept on disk, and pins sort among themselves in the order they were made. A
// pinned row is never a predecessor (predecessor matches the plane class), so
// a placed row never follows one. When the row SETTLES it is re-keyed exactly
// once with a placed key (settleRank), and the pin key is never seen again.
// The pin class is feedorder.ClassPin, the one spelling of keys.

// mintPin mints the key of a row being pinned at its first draw.
func (r *resolver) mintPin(f *feedState) string {
	base := fmt.Sprintf("%c%016x", feedorder.ClassPin, uint64(r.deps.Now().UnixMilli()))
	n := f.entryRows[base]
	f.entryRows[base] = n + 1
	return fmt.Sprintf("%s%08x", base, n)
}

// entryBase is the key prefix every row drawn from one entry shares.
func entryBase(class byte, place *conversationv1.ConversationPlace) string {
	return feedorder.EntryBase(class, place.GetAtMs(), place.GetOrdinal())
}

// baseOf is the entry base a key was minted on: the whole key for an entry's
// row, the part before the separator for a follower.
func baseOf(key string) string {
	if i := strings.IndexByte(key, feedorder.FollowSep); i >= 0 {
		return key[:i]
	}
	return key
}

// usablePlace answers the entry place a row may be keyed from: the place in
// force, or nil when none was stated. A stated place that is not positive is a
// producer breaking the contract (ConversationPlace.at_ms is "always
// positive"); it is recorded at ERROR and the row is ordered as one whose
// place was never stated, rather than sorted to the feed's top.
func (r *resolver) usablePlace(s *wsState, f *feedState, id string) *conversationv1.ConversationPlace {
	place := s.entryPlace
	if place == nil {
		return nil
	}
	if place.GetAtMs() <= 0 {
		r.logger(s.id).Error("daemon.feed.place_invalid",
			"an entry was served with a non-positive conversation place; its row follows the row before it instead",
			dlog.Context{"feed": f.key, "row": id, "at_ms": place.GetAtMs(), "ordinal": place.GetOrdinal()})
		return nil
	}
	return place
}

// mintOrder mints the order key of a row being drawn for the first time, and
// answers how it was minted for the placement record. PERSISTS is
// placement.persists: whether every daemon draws the row at the key minted
// here.
func (r *resolver) mintOrder(s *wsState, f *feedState, id string, persists bool) (string, string) {
	class := orderClass(s.plane)
	if place := r.usablePlace(s, f, id); place != nil {
		base := entryBase(class, place)
		sub := f.entryRows[base]
		f.entryRows[base] = sub + 1
		return fmt.Sprintf("%s%08x", base, sub), "entry"
	}
	base, how := baseOf(r.predecessor(s, f, class)), "follows"
	if s.plane == planeLive && !persists && !f.ownMoments[base] {
		// A ROW ONLY THIS DAEMON DRAWS AT ITS KEY follows no base another
		// daemon numbers (the header above).
		base, how = r.ownMoment(s, f, id, class, base), "own_moment"
	} else if base == "" {
		base = r.orderNowBase(s, class)
	} else if now := r.orderNowBase(s, class); now > base && r.awaitsNewestPage(s, f) {
		// ROWS THE DAEMON HOLDS ARE NOT THE CONVERSATION'S NEWEST while the
		// book's newest page is unloaded: a merge row restored from before a
		// restart is older than the turns run since, and following it would
		// stand a row made now in the middle of the history a reader's load
		// then draws. The row follows the moment it was made instead.
		base = now
	}
	n := f.followers[base] + 1
	f.followers[base] = n
	if s.inEntry {
		// THE PROTOCOL'S STATED FALLBACK (HistoryEntryAt.place: "a consumer
		// then orders the entry by its own receipt and records that it did").
		how = "entry_unplaced"
	}
	return feedorder.Follower(base, n), how
}

// ownMoment is the base a row only this daemon draws at its key is keyed at:
// the moment it is made, or, when the row it would have followed (AFTER, a
// base) stands at or past that moment, the millisecond just after that row's,
// so it still sorts after every row it would have followed and before every
// entry written after it. The base is this daemon's own from then on, and a
// later such row follows it (mintOrder). Declining a base it would have
// followed is recorded at INFO; an unreadable AFTER is recorded at ERROR and
// the row is keyed at the moment it is made. Called with r.mu held.
func (r *resolver) ownMoment(s *wsState, f *feedState, id string, class byte, after string) string {
	at := r.deps.Now().UnixMilli()
	if after != "" {
		afterAt, placed, err := feedorder.AtMs(after)
		switch {
		case err != nil:
			r.logger(s.id).Error("daemon.feed.predecessor_unreadable",
				"the row a daemon-made row would have followed carries no readable moment; the row is keyed at the moment it was made",
				dlog.WithCause(dlog.Context{"feed": f.key, "row": id, "base": after}, err))
		case placed && afterAt >= at:
			at = afterAt + 1
		}
	}
	base := feedorder.EntryBase(class, at, 0)
	f.ownMoments[base] = true
	if after != "" {
		r.logger(s.id).Info("daemon.feed.row_keyed_at_moment",
			"a row only this daemon draws at its key was keyed at a moment of its own, not as a follower of a row whose followers another daemon may number",
			dlog.Context{"feed": f.key, "row": id, "base": after, "moment_base": base})
	}
	return base
}

// mintAtMoment mints the key of a row keyed at a MOMENT of its own
// (placement.moment): the next follower of the moment's base in the
// workspace's own class, so it sorts after every entry written before the
// moment and before every entry written after it, whenever it is drawn.
func mintAtMoment(f *feedState, at time.Time) string {
	base := feedorder.EntryBase(feedorder.ClassOwn, at.UnixMilli(), 0)
	n := f.followers[base] + 1
	f.followers[base] = n
	return feedorder.Follower(base, n)
}

// orderNowBase is the base a row follows when its feed holds no row of its
// class to follow: the moment it is made, as a conversation place. History is
// loaded only on a reader's request (book.go), so a feed can hold nothing yet
// while its conversation has a long past, and a daemon-made row keyed at the
// top of the feed would be served with the conversation's oldest page and
// stand above all of it. Keyed at the moment it was made, it sorts after every
// entry written before it and before every entry written after it.
//
// A REPLAY'S rows and a fork's past keep the bare class base: they are drawn
// from what the page placed, never at a moment of the daemon's own.
func (r *resolver) orderNowBase(s *wsState, class byte) string {
	if s.plane != planeLive {
		return string(class)
	}
	return entryBase(class, &conversationv1.ConversationPlace{AtMs: r.deps.Now().UnixMilli()})
}

// awaitsNewestPage reports that F is an agent's book whose newest store page
// has not been loaded, so what it holds says nothing about where the
// conversation's newest row stands. Called with r.mu held.
func (r *resolver) awaitsNewestPage(s *wsState, f *feedState) bool {
	if _, isBook := bookTarget(s.feedAddrs[f.key]); !isBook || r.deps.History == nil {
		return false
	}
	return !f.book.newestLoaded
}

// predecessor is the key of the row a row the daemon makes itself follows:
// while a replay draws, the row that replay last drew in this feed (replayDrew:
// a replayed turn's end follows its turn, not rows drawn live since);
// otherwise the feed's newest row of the same class. Empty when there is none.
func (r *resolver) predecessor(s *wsState, f *feedState, class byte) string {
	if s.plane != planeLive {
		if key, ok := s.replayTail[f.key]; ok && key[0] == class {
			return key
		}
	}
	for i := len(f.order) - 1; i >= 0; i-- {
		if key := f.rank[f.order[i]].key; key != "" && key[0] == class {
			return key
		}
	}
	return ""
}

// replayDrew reports whether a publication in a history plane is a row the
// replay itself drew, which is what a row the replay composes follows
// (predecessor): a first draw, or a restatement of a row of the entry in force.
// A restatement of any other row is not: restateAnswers re-upserts every
// response of the feed after a labeled response is drawn, the live newest
// last, and those come out unchanged, so taking them as the tail would have a
// replayed turn's ending follow a live row and land at the feed's bottom
// (2026-11-27, main (doom)'s replayed endings keyed on a live activity row).
//
// A row of the entry is one whose key begins with the entry's base: an entry's
// row is the base and its sub, a follower the base and its follow count, and
// the base is fixed-width, so no other entry's key shares it.
func (s *wsState) replayDrew(key string, seen bool) bool {
	if !seen {
		return true
	}
	return s.inEntry && s.entryPlace != nil && strings.HasPrefix(key, entryBase(orderClass(s.plane), s.entryPlace))
}

// stampOrder writes a row's order onto the snapshot about to be published,
// and states it pinned exactly when its key is a pin key, so the pinned
// condition can never disagree with the key a reader sorts by.
//
// A KEY NEVER CHANGES once placed. A family restating a row it copied carries
// the key that row already had, so the carried key is judged against PLACED,
// the key the row had before this publication, while KEY is the one stamped.
// One carrying any OTHER key is this resolver contradicting itself, recorded
// at ERROR — and the row keeps its own key, so a reader never sees it move.
// The one move a row makes, a pinned row settling, is decided by settleRank
// before this, never by a carried key: a settling row restated with the pin
// key it had is no contradiction, and takes its settled key all the same.
func (r *resolver) stampOrder(s *wsState, f *feedState, id string, snapshot *frontendv1.FeedRow, placed, key string) {
	if carried := snapshot.GetOrder().GetKey(); carried != "" && carried != placed {
		r.logger(s.id).Error("daemon.feed.order_changed",
			"a row was restated with an order key other than the one it was placed with; it keeps its original key",
			dlog.Context{"feed": f.key, "row": id, "key": key, "restated_key": carried})
	}
	snapshot.Order = feedorder.RowOrder(key)
}

// settleRank answers the rank a row ALREADY DRAWN takes for this publication.
//
//   - A PINNED row published to settle (pinSettle) SETTLES: it leaves its pin
//     key, takes a placed key just after the feed's newest placed row
//     (mintOrder), and keeps that key for good. It is the one move a row ever
//     makes.
//   - A PLACED row published to pin (pinDraw) is refused at ERROR and keeps
//     its place: a row never re-pins, because a reader would see a settled row
//     jump.
//   - Anything else — every restatement (pinKeep) — restates the rank the row
//     already has.
func (r *resolver) settleRank(s *wsState, f *feedState, id string, rank rowRank, at placement) (rowRank, string) {
	switch {
	case at.pin == pinDraw && !feedorder.IsPin(rank.key):
		r.logger(s.id).Error("daemon.feed.pin_refused",
			"a placed row was published pinned; a row never pins again once placed, and it keeps its place",
			dlog.Context{"feed": f.key, "row": id, "key": rank.key})
	case at.pin == pinSettle && feedorder.IsPin(rank.key):
		f.drop(id)
		key, how := r.mintOrder(s, f, id, at.persists)
		settled := rowRank{plane: s.plane, key: key}
		f.insert(id, settled)
		r.logger(s.id).Info("daemon.feed.row_settled",
			"a pinned row settled where it stood: it left the feed's bottom for a fixed key after the newest placed row",
			dlog.Context{"feed": f.key, "row": id, "pin_key": rank.key, "key": key, "how": how, "index": f.indexOf(id)})
		return settled, "settled"
	}
	return rank, "restated"
}
