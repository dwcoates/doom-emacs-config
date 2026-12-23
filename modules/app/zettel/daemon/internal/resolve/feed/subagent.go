package feed

import (
	"zettel/daemon/internal/prose"
	conversationv1 "zettel/proto/conversation/v1"
	frontendv1 "zettel/proto/frontend/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/feedid"
	"zettel/daemon/internal/protoarm"
	"zettel/daemon/internal/sessionwatcher"
	"zettel/logging/logsite"
)

// THE SUBAGENT BUBBLE — sync or detached, ONE component. The bubble IS a feed:
// its rows never ride this row. This is the COLLAPSED HEAD, carried on the
// parent feed so every bubble paints from the parent's one connection; the
// child's own connection exists only while expanded.

// drawSubagent draws a spawn's bubble head. detached selects the placement
// wrapper — sync-vs-detached is PLACEMENT, never a second drawing.
//
// A FRAME THAT NAMES NO CREATED AGENT, BEFORE ANY FRAME HAS, DRAWS NOTHING YET.
// See subagentState.held: the row's identity carries the created agent. The
// start always states it, and a success MAY (AgentSubagentSuccess.created_agent_id),
// which is what lets a settled-only delivery — a replayed history, a transcript
// read with no live producer watching — draw an addressable row with no start
// ever arriving.
func (r *resolver) drawSubagent(s *wsState, at placement, act *conversationv1.AgentActivity, spawn *conversationv1.AgentSubagent, detached bool) (*frontendv1.FeedRow, error) {
	unitID := act.GetActivityId().GetValue()
	state, ok := s.subagents[unitID]
	if !ok {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: !ok", dlog.Context{"function": "feed", "condition": "!ok"})
		state = &subagentState{fromHistory: s.replaying}
		s.subagents[unitID] = state
		// AN ANNOUNCEMENT ALREADY NAMED THIS UNIT'S AGENT: the bubble is born
		// addressing its sub-feed rather than held for a start that, for a
		// subagent resumed by SendMessage, never comes.
		if named, announced := s.announcedAgents[unitID]; announced {
			state.created = named
			delete(s.announcedAgents, unitID)
			r.logger(s.id).Debug("daemon.feed.subagent_named_by_announcement",
				"a spawn's first frame took the agent its detachment announcement named",
				dlog.Context{"unit": unitID, "agent": named.GetValue()})
		}
	}
	// A SPAWN HAS ONE HOME: the feed its first frame was drawn in. A later frame
	// of the same unit carried on another agent's book (the task stream's
	// progress and terminal ride the main agent's) restates the unit and never
	// moves it — moving it would mint a second bubble on another feed.
	if state.feed.feed != (feedid.Feed{}) && state.feed.feed != at.feed {
		r.logger(s.id).Debug("daemon.feed.subagent_home_kept",
			"a spawn's frame arrived through another feed; the bubble stays in the feed it was first drawn in",
			dlog.Context{"unit": unitID})
		at = state.feed
	}
	// THE MARK IS CLAIMED UNCONDITIONALLY, never behind the flag: a detachment
	// announced before this unit drew is exactly the case the flag cannot
	// carry, and leaving the mark standing would report the unit as one
	// nothing ever drew.
	announcedWork, announcedDetached := s.claimDetached(unitID)
	delete(s.heldDetachments, unitID)
	if detached || announcedDetached {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: detached || announcedDetached", dlog.Context{"function": "feed", "condition": "detached || announcedDetached"})
		state.detached = true
	}
	switch {
	case announcedDetached:
		state.work = announcedWork
	case detached:
		// BORN DETACHED: the announcement's own handle is this unit's id (the
		// created arm is drawn under an activity keyed by the work).
		state.work = unitID
	}
	if state.bubble == nil {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: state.bubble == nil", dlog.Context{"function": "feed", "condition": "state.bubble == nil"})
		state.bubble = &frontendv1.FeedSubagent{}
	}

	_, isStart := spawn.GetResult().(*conversationv1.AgentSubagent_Start)
	// A START IS TAKEN AS NAMING THE AGENT WHATEVER IT CARRIES: created_agent_id
	// is not optional there, so a start with an empty one is a producer fault
	// that still retires the hold rather than joining it — a start held against
	// itself would wait for a frame that has already arrived.
	namesAgent := isStart || sessionwatcher.SpawnCreatedAgent(spawn).GetValue() != ""
	settle := subagentSettled(spawn)
	if !namesAgent && state.created.GetValue() == "" {
		if !subagentArmDraws(spawn) {
			r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: !subagentArmDraws(spawn)", dlog.Context{"function": "feed", "condition": "!subagentArmDraws(spawn)"})
			return nil, errNotARow
		}
		// A SETTLE FROM A PRODUCER BOUND BY THE STANDS-ALONE CONTRACT ALWAYS
		// NAMES ITS AGENT, so one that does not, with nothing yet naming it,
		// has violated the contract: it draws no row and is recorded at ERROR
		// rather than waiting on a start a replay will never serve. A
		// pre-contract settle is old data and waits as it always has.
		if settle && standsAlone(act) {
			return nil, unrestatedErr(act, "subagent")
		}
		// THE PLACEMENT IS RECORDED WITH THE HOLD: the frames were carried on
		// this feed, and the retirement that draws them has no frame of its
		// own to place them from.
		state.feed = at
		state.held = append(state.held, spawn)
		state.heldBound = state.heldBound || boundToNameAgent(act, spawn)
		r.logger(s.id).Debug("daemon.feed.subagent_held",
			"a spawn's frame arrived before any frame named the created agent; it is held until one does",
			dlog.Context{"unit": unitID, "held": len(state.held)})
		return nil, nil
	}

	// THE NAMING FRAME RETIRES THE HOLD, and the frames are folded in the order
	// THE RUN happened rather than the order they arrived: a start is the run's
	// first frame however late it lands, so it folds before what was held; any
	// other naming frame is later than everything held, so it folds after. Fold
	// a settled terminal before a held update and the update would draw the
	// finished bubble live again.
	if settle {
		r.gradeSubagentSettle(s, act, state, spawn)
	}
	held := state.held
	state.held = nil
	state.heldBound = false
	if !isStart {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: !isStart", dlog.Context{"function": "feed", "condition": "!isStart"})
		r.foldHeldSubagentFrames(s, unitID, state, held, "when a later frame named the created agent")
		held = nil
	}
	if err := r.foldSubagentFrame(s, unitID, state, spawn); err != nil {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: err := r.foldSubagentFrame(s, unitID, state, spawn); err != nil", dlog.Context{"function": "feed", "condition": "err := r.foldSubagentFrame(s, unitID, state, spawn); err != nil"})
		// THE HOLD IS PUT BACK rather than lost with the frame that failed:
		// this frame drew nothing, so nothing has named the created agent yet
		// and what was waiting is still waiting.
		state.held = held
		return nil, err
	}
	r.foldHeldSubagentFrames(s, unitID, state, held, "once its start landed")

	return r.composeSubagent(s, at, unitID, state, commissionOf(spawn)), nil
}

// boundToNameAgent reports whether the producer of a spawn frame that names no
// created agent was bound to name it: a settle from the stands-alone contract
// (revision 1), an update from SUBAGENT_UPDATE_NAMES_ITS_AGENT (revision 4).
// A frame below its arm's revision is expected old data.
func boundToNameAgent(act *conversationv1.AgentActivity, spawn *conversationv1.AgentSubagent) bool {
	if _, update := spawn.GetResult().(*conversationv1.AgentSubagent_Update); update {
		return sessionwatcher.SubagentUpdateNamesItsAgent(act)
	}
	return standsAlone(act)
}

// subagentSettled reports whether a spawn frame is one of its settles.
func subagentSettled(spawn *conversationv1.AgentSubagent) bool {
	switch spawn.GetResult().(type) {
	case *conversationv1.AgentSubagent_Success, *conversationv1.AgentSubagent_Failure:
		return true
	}
	return false
}

// settleInstantOf answers the settle instant a spawn's settle carries, nil when
// it carries none (a person's stop, a loss: neither observed an instant).
func settleInstantOf(spawn *conversationv1.AgentSubagent) *conversationv1.AgentActivitySettledAt {
	switch frame := spawn.GetResult().(type) {
	case *conversationv1.AgentSubagent_Success:
		return frame.Success.GetSettledAt()
	case *conversationv1.AgentSubagent_Failure:
		return frame.Failure.GetError().GetSettledAt()
	}
	return nil
}

// gradeSubagentSettle records what a spawn's settle failed to restate, graded
// by its producer's contract (unrestated). The settle is still drawn: what it
// names — the created agent — is already in hand, so a missing commission
// costs the bubble its description and a missing start costs it the
// authoritative clock, and nothing more.
func (r *resolver) gradeSubagentSettle(s *wsState, act *conversationv1.AgentActivity, state *subagentState, spawn *conversationv1.AgentSubagent) {
	if sessionwatcher.SpawnCreatedAgent(spawn).GetValue() == "" {
		r.unrestated(s, act, "subagent", "created_agent_id", "the agent a start this process held named")
	}
	if commissionOf(spawn) == nil {
		r.unrestated(s, act, "subagent", "prompt", "the commission already drawn")
	}
	if instant := settleInstantOf(spawn); instant != nil && instant.GetStartedAt() == nil {
		drawn := "a clock with no restated start"
		if state.bubble.GetRuntime().GetStartedAtMs() != 0 {
			drawn = "the start this process held"
		}
		r.unrestated(s, act, "subagent", "started_at", drawn)
	}
}

// applyRestatedStart takes a settle's restated start as the bubble's clock
// when no start has drawn one: a replay serves the settle alone, and the start
// it restates is the run's own instant.
func applyRestatedStart(bubble *frontendv1.FeedSubagent, spawn *conversationv1.AgentSubagent) {
	start := settleInstantOf(spawn).GetStartedAt()
	if start == nil || bubble.GetRuntime().GetStartedAtMs() != 0 {
		return
	}
	bubble.Runtime = &frontendv1.FeedSubagentRuntime{StartedAtMs: start.GetAtMs()}
}

// foldHeldSubagentFrames folds frames released from the hold, reporting any
// that cannot be folded rather than dropping them silently.
func (r *resolver) foldHeldSubagentFrames(s *wsState, unitID string, state *subagentState, held []*conversationv1.AgentSubagent, occasion string) {
	for _, frame := range held {
		if err := r.foldSubagentFrame(s, unitID, state, frame); err != nil {
			r.logger(s.id).Error("daemon.feed.subagent_held_frame_undrawable",
				"a held spawn frame could not be folded {occasion}",
				dlog.Context{"unit": unitID, "cause": err.Error(), "occasion": occasion})
		}
	}
}

// subagentArmDraws reports whether a spawn frame carries an arm this family
// draws. An unset or unknown arm is never held: a hold exists to be folded,
// and a frame nothing can fold would sit until the turn's terminal reported it.
func subagentArmDraws(spawn *conversationv1.AgentSubagent) bool {
	switch spawn.GetResult().(type) {
	case *conversationv1.AgentSubagent_Start,
		*conversationv1.AgentSubagent_Update,
		*conversationv1.AgentSubagent_Success,
		*conversationv1.AgentSubagent_Failure:
		return true
	}
	return false
}

// foldSubagentFrame folds ONE frame onto the bubble the state carries. It is
// the whole of a frame's effect on the head, so a held frame folded later is
// folded exactly as a live one would have been.
func (r *resolver) foldSubagentFrame(s *wsState, unitID string, state *subagentState, spawn *conversationv1.AgentSubagent) error {
	bubble := state.bubble
	// THE AGENT'S NAME, from whichever frame restates the commission. Never
	// overwritten with nothing: a frame that restates none leaves the name the
	// earlier one gave.
	if name := commissionOf(spawn).GetRequestedName(); name != "" {
		state.requestedName = name
	}
	switch frame := spawn.GetResult().(type) {
	case *conversationv1.AgentSubagent_Start:
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row decision: case *conversationv1.AgentSubagent_Start", dlog.Context{"function": "foldSubagentFrame", "branch": "case *conversationv1.AgentSubagent_Start"})
		state.created = frame.Start.GetCreatedAgentId()
		applyPrompt(bubble, frame.Start.GetPrompt())
		// The ORIGINAL instant: a start is re-announced on the work's own
		// stream when the spawn detaches, and it repeats the same instant, so
		// the clock never resets when work moves.
		bubble.Runtime = &frontendv1.FeedSubagentRuntime{StartedAtMs: frame.Start.GetStartedAt().GetAtMs()}
		// THE SPAWN IS THE SUBAGENT'S FIRST PROMPT: its account's span opens
		// at the instant it was spawned (usage.go).
		s.promptArrived(s.accountOf(state.created, nil), frame.Start.GetStartedAt().GetAtMs())
		// A START AFTER A TERMINAL DOES NOT REOPEN. The same re-announcement
		// the instant above is guarded against also replays the start of work
		// that has ALREADY SETTLED, and taking it as live would un-settle a
		// finished bubble that nothing will ever settle again.
		if !headEnded(bubble) {
			r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: !headEnded(bubble)", dlog.Context{"function": "feed", "condition": "!headEnded(bubble)"})
			bubble.State = &frontendv1.FeedSubagent_Live{Live: &frontendv1.FeedSubagentLive{}}
		}
	case *conversationv1.AgentSubagent_Update:
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row decision: case *conversationv1.AgentSubagent_Update", dlog.Context{"function": "foldSubagentFrame", "branch": "case *conversationv1.AgentSubagent_Update"})
		// AN UPDATE NAMES THE CREATED AGENT from contract revision 4: it
		// upserts its start's row, so on a replay of a run still going it is
		// the only frame the row's identity can come from. Never overwritten
		// with nothing: an older producer's update leaves what a start told us.
		if created := frame.Update.GetCreatedAgentId(); created.GetValue() != "" {
			state.created = created
		}
		applyPrompt(bubble, frame.Update.GetPrompt())
		// A LATE BEAT NEVER REVIVES A HEAD THAT ENDED: the agent's own stream
		// shares no ordering with the session's level, so progress frames can
		// trail the level's statement that the run stopped.
		if headEnded(bubble) {
			r.logger(s.id).Debug("daemon.feed.subagent_late_progress", "a progress frame arrived for a head that already stopped; it stays stopped", dlog.Context{"unit": unitID})
			break
		}
		bubble.State = &frontendv1.FeedSubagent_Live{Live: &frontendv1.FeedSubagentLive{
			LastProgress: &frontendv1.FeedSubagentLastProgress{AtMs: r.deps.Now().UnixMilli()},
		}}
	case *conversationv1.AgentSubagent_Success:
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row decision: case *conversationv1.AgentSubagent_Success", dlog.Context{"function": "foldSubagentFrame", "branch": "case *conversationv1.AgentSubagent_Success"})
		// A SETTLED FRAME MAY NAME THE CREATED AGENT, and when it does this is
		// the only place the row's identity can come from — no start is coming
		// on a settled-only delivery. It never OVERWRITES with nothing: a
		// producer that did not know the id leaves it unset, and whatever the
		// start already told us stands.
		if created := frame.Success.GetCreatedAgentId(); created.GetValue() != "" {
			r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: created := frame.Success.GetCreatedAgentId(); created.GetValue() != \"\"", dlog.Context{"function": "feed", "condition": "created := frame.Success.GetCreatedAgentId(); created.GetValue() != \"\""})
			state.created = created
		}
		applyPrompt(bubble, frame.Success.GetPrompt())
		applyRestatedStart(bubble, spawn)
		// THE SETTLED SPAN, kept so a settled-only replay (no start frame) can
		// reconstruct the clock's start as end − duration. See subagentStart.
		state.durationMs = frame.Success.GetTotals().GetDurationMs()
		bubble.State = &frontendv1.FeedSubagent_Settled{Settled: &frontendv1.FeedSubagentSettled{
			EndedAtMs: frame.Success.GetSettledAt().GetAtMs(),
			Outcome:   &frontendv1.FeedSubagentSettled_Succeeded{Succeeded: &frontendv1.FeedSubagentSucceeded{}},
		}}
	case *conversationv1.AgentSubagent_Failure:
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row decision: case *conversationv1.AgentSubagent_Failure", dlog.Context{"function": "foldSubagentFrame", "branch": "case *conversationv1.AgentSubagent_Failure"})
		// The failure NAMES ITS AGENT and restates its commission, so a
		// settled-only replay draws the same bubble a live run would have.
		// Neither ever OVERWRITES with nothing: a pre-contract failure restates
		// neither, and whatever the start told us stands.
		if created := frame.Failure.GetCreatedAgentId(); created.GetValue() != "" {
			state.created = created
		}
		applyPrompt(bubble, frame.Failure.GetPrompt())
		applyRestatedStart(bubble, spawn)
		settled := &frontendv1.FeedSubagentSettled{EndedAtMs: failureSettledMs(frame.Failure.GetError())}
		subagentFailureOutcome(r.logger(s.id), unitID, frame.Failure)(settled)
		bubble.State = &frontendv1.FeedSubagent_Settled{Settled: settled}
	default:
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row decision: default", dlog.Context{"function": "foldSubagentFrame", "branch": "default"})
		return errNotARow
	}
	return nil
}

// composeSubagent renders the bubble the state now holds into its row, mints
// the sub-feed the row addresses, and draws the commission on it.
func (r *resolver) composeSubagent(s *wsState, at placement, unitID string, state *subagentState, commission *conversationv1.AgentSubagentPrompt) *frontendv1.FeedRow {
	bubble := state.bubble
	// THE CLOCK NEVER COUNTS FROM THE EPOCH. An authoritative start wins; a
	// settled-only replay reconstructs its start from the run's duration; a
	// live bubble with no start yet counts from a first-observed instant. Only
	// a zero here (the old fallback) drew the ~492762h clock.
	start := r.subagentStart(state)
	if bubble.Runtime == nil {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: bubble.Runtime == nil", dlog.Context{"function": "feed", "condition": "bubble.Runtime == nil"})
		bubble.Runtime = &frontendv1.FeedSubagentRuntime{}
	}
	bubble.Runtime.StartedAtMs = start
	// THE FIGURE AND THE MODEL ARE READ OFF THE SUBAGENT'S OWN RESPONSES on
	// every compose (usage.go applyResponseFacts), so no frame of the spawn
	// can draw another quantity over them.
	s.applyResponseFacts(bubble, state.created)
	if bubble.Label == nil {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: bubble.Label == nil", dlog.Context{"function": "feed", "condition": "bubble.Label == nil"})
		bubble.Label = &frontendv1.FeedSubagentLabel{Text: "Agent"}
	}

	stampDetachedWork(state)
	id := r.rowID(s.id, at.feed, feedid.RowKey{
		Kind: feedid.KindActivity, ID: unitID, Sub: state.created.GetValue(),
	})
	r.announceEntry(s, unitID, state.row, id)
	state.row = id
	state.feed = at

	// The bubble's own FeedId IS the sub-feed's address; recording it is what
	// makes an expand's OpenFeed resolve and a page's crumbs draw.
	if state.created.GetValue() != "" {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: state.created.GetValue() != \"\"", dlog.Context{"function": "feed", "condition": "state.created.GetValue() != \"\""})
		r.mintSubFeed(s, id, at.feed, feedid.Feed{Agent: state.created}, bubbleLabel(bubble))
		r.drawCommission(s, at, unitID, state, commission)
	}

	row := &frontendv1.FeedRow{Id: id}
	if state.detached {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: state.detached", dlog.Context{"function": "feed", "condition": "state.detached"})
		row.Row = &frontendv1.FeedRow_DetachedSubagent{DetachedSubagent: &frontendv1.FeedDetachedSubagent{
			Subagent: bubble,
		}}
	} else {
		row.Row = &frontendv1.FeedRow_Activity{Activity: &frontendv1.FeedTurnActivity{
			Unit: &frontendv1.FeedTurnActivity_Subagent{Subagent: bubble},
		}}
	}
	return row
}

// stampDetachedWork puts the run's detached-work id on its head, and only on a
// detached one: a synchronous spawn is the turn's own progress and names none.
// A detached bubble whose handle the resolver never learned draws none rather
// than a guessed one.
func stampDetachedWork(state *subagentState) {
	if !state.detached || state.work == "" {
		state.bubble.WorkId = nil
		return
	}
	state.bubble.WorkId = &frontendv1.FeedDetachedWorkId{Text: state.work}
}

// announceEntry tells Deps.EntryPlaced where UNIT's entry is drawn, when that
// is news: the first draw, or a FeedId that changed. A redraw at the same
// address announces nothing, so the receiver is not woken on every frame.
func (r *resolver) announceEntry(s *wsState, unit string, previous, current *frontendv1.FeedId) {
	if r.deps.EntryPlaced == nil || unit == "" {
		return
	}
	if previous.GetValue() == current.GetValue() {
		return
	}
	r.logger(s.id).Debug("daemon.feed.entry_placed",
		"a detached-work-capable entry was placed; its address was handed to the footer",
		dlog.Context{"unit": unit, "row": current.GetValue(), "previous": previous.GetValue()})
	r.deps.EntryPlaced(s.id, unit, current)
}

// retireHeldSpawns draws every spawn whose frames are still waiting for one
// that names the created agent, and empties the hold.
//
// AN IDENTITY THAT NEVER CAME IS A PRODUCER FAULT, not a reason to lose the
// spawn. A settled-only delivery is no longer such a fault — either settle arm
// can name the agent itself, as can an update from contract revision 4 — so
// what reaches here is a spawn where no frame that names the agent ever
// arrived:
// the bubble is drawn from what did arrive, and it is warned, because its row
// carries no created agent and so addresses no sub-feed. A hold of nothing but
// rows that PREDATE the stands-alone contract is not a fault but old data, and
// is recorded at INFO instead. Nothing is left held
// afterwards — a hold that outlived the delivery it was waiting on would sit
// in this workspace's state for the rest of the daemon's life.
func (r *resolver) retireHeldSpawns(s *wsState, occasion string) {
	log := r.logger(s.id)
	for unitID, state := range s.subagents {
		if len(state.held) == 0 {
			r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: len(state.held) == 0", dlog.Context{"function": "feed", "condition": "len(state.held) == 0"})
			continue
		}
		held := state.held
		bound := state.heldBound
		state.held = nil
		state.heldBound = false
		if bound {
			log.Warn("daemon.feed.subagent_without_start",
				"a spawn's frames arrived with none of them naming the created agent; its bubble is drawn but addresses no sub-feed",
				dlog.Context{"unit": unitID, "frames": len(held), "occasion": occasion})
		} else {
			// EVERY HELD FRAME PREDATES THE STANDS-ALONE CONTRACT: rows the
			// store kept from before a settle named its agent, replayed with no
			// start beside them. Expected old data, drawn as before.
			log.Info("daemon.feed.settle_predates_contract",
				"a spawn's pre-contract frames name no created agent and no start was held; its bubble is drawn but addresses no sub-feed",
				dlog.Context{"unit": unitID, "kind": "subagent", "field": "created_agent_id", "frames": len(held), "occasion": occasion})
		}
		r.drawReleasedSpawn(s, unitID, state, held, "at its retirement")
	}
}

// drawReleasedSpawn draws a spawn whose held frames were released from the
// hold: each is folded in arrival order, a frame that cannot be folded is
// reported rather than dropped, and the bubble is composed and pushed from
// what folded. ONE PLACE, for every occasion a hold is released without a
// naming frame of its own to fold beside it.
func (r *resolver) drawReleasedSpawn(s *wsState, unitID string, state *subagentState, held []*conversationv1.AgentSubagent, occasion string) {
	var commission *conversationv1.AgentSubagentPrompt
	for _, frame := range held {
		if err := r.foldSubagentFrame(s, unitID, state, frame); err != nil {
			r.logger(s.id).Error("daemon.feed.subagent_held_frame_undrawable",
				"a held spawn frame could not be folded {occasion}",
				dlog.Context{"unit": unitID, "cause": err.Error(), "occasion": occasion})
			continue
		}
		if p := commissionOf(frame); p != nil {
			r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: p := commissionOf(frame); p != nil", dlog.Context{"function": "feed", "condition": "p := commissionOf(frame); p != nil"})
			commission = p
		}
	}
	row := r.composeSubagent(s, state.feed, unitID, state, commission)
	r.stampTurn(s, row, nil)
	r.upsert(s, state.feed, row, true)
}

// applyPrompt folds the commission's label and description onto the head. The
// description is UNSET when the spawn carried none: the head then draws the
// label alone, never a synthesized description.
func applyPrompt(bubble *frontendv1.FeedSubagent, prompt *conversationv1.AgentSubagentPrompt) {
	if prompt == nil {
		return
	}
	if t := prompt.GetSubagentType(); t != "" {
		bubble.Label = &frontendv1.FeedSubagentLabel{Text: t}
	}
	if prompt.Description != nil && prompt.GetDescription() != "" {
		bubble.Description = &frontendv1.FeedSubagentDescription{Text: prompt.GetDescription()}
	}
}

// commissionOf answers the commission carried on whichever arm this frame is.
// EVERY frame of a spawn restates it (agent_activity.proto: "Carried on every
// frame of the spawn, so each frame stands alone"), so the body redraws from
// the frame in hand rather than from a remembered one.
func commissionOf(spawn *conversationv1.AgentSubagent) *conversationv1.AgentSubagentPrompt {
	switch frame := spawn.GetResult().(type) {
	case *conversationv1.AgentSubagent_Start:
		return frame.Start.GetPrompt()
	case *conversationv1.AgentSubagent_Update:
		return frame.Update.GetPrompt()
	case *conversationv1.AgentSubagent_Success:
		return frame.Success.GetPrompt()
	case *conversationv1.AgentSubagent_Failure:
		return frame.Failure.GetPrompt()
	}
	return nil
}

// drawCommission draws THE INSTRUCTION the subagent was given, on the
// subagent's OWN feed.
//
// WHERE THE PROTO PUTS IT. AgentSubagentPrompt.text is "the full instruction
// the subagent was given. Drawn only where there is room for it — A BUBBLE'S
// BODY, NOT ITS HEAD" (conversation/v1/agent_activity.proto), and a bubble's
// body IS its sub-feed (frontend/v1/feed.proto: "THE BUBBLE IS A FEED: its
// rows are never carried here"). So the commission is a row on the created
// agent's feed, drawn with the ONE kind the contract has for what an agent
// addressed to another agent — FeedAgentPrompt, on the recipient's end, whose
// address line is "from <sender>".
//
// The SENDER'S END IS THE BUBBLE ITSELF, which is why no second row is drawn
// on the caller's feed: the head already carries the label and the
// description, and the contract reserves the head for exactly those.
func (r *resolver) drawCommission(s *wsState, at placement, unitID string, state *subagentState, prompt *conversationv1.AgentSubagentPrompt) {
	if prompt.GetText() == "" {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: prompt.GetText() == \"\"", dlog.Context{"function": "feed", "condition": "prompt.GetText() == \"\""})
		// A COMMISSION WITH NO INSTRUCTION DRAWS NOTHING rather than an empty
		// bubble body: the field is the whole row, and a blank one would say
		// the caller asked for nothing.
		return
	}
	sub := feedid.Feed{Agent: state.created}
	row := &frontendv1.FeedRow{
		Id: r.rowID(s.id, sub, feedid.RowKey{
			Kind: feedid.KindPrompt, ID: unitID, Sub: "commission",
		}),
		Row: &frontendv1.FeedRow_AgentPrompt{AgentPrompt: &frontendv1.FeedAgentPrompt{
			Address: receivedFromAgent(r.agentOfFeed(s, r.feedKey(s.id, at.feed))),
			Body: &frontendv1.FeedAgentPromptBody{Blocks: []*frontendv1.FeedAgentPromptBlock{{
				Block: &frontendv1.FeedAgentPromptBlock_Text{
					Text: &frontendv1.FeedTextBlock{Prose: r.parsedProse(s, prompt.GetText(), prose.Settled)},
				},
			}}},
		}},
	}
	r.stampTurn(s, row, nil)
	r.logger(s.id).Debug("daemon.feed.subagent_commission",
		"a spawn's commission was drawn on the subagent's own feed",
		dlog.Context{"unit": unitID, "agent": state.created.GetValue()})
	r.upsert(s, placement{feed: sub}, row, true)
}

// subagentFailureOutcome picks the settled treatment. A person's stop is NOT a
// fault, and work we merely stopped being able to see is LOST rather than
// failed — the word carries the distinction so it never draws as a plain
// failure.
func subagentFailureOutcome(log dlog.Logger, unitID string, failure *conversationv1.AgentSubagentFailure) subagentOutcome {
	if cause := lostCauseOfSubagent(failure); cause != lostNone {
		return func(settled *frontendv1.FeedSubagentSettled) {
			lost := &frontendv1.FeedSubagentLost{}
			if !applySubagentLostHow(lost, cause) {
				log.Warn("daemon.feed.subagent_lost_unlanded_arm",
					"a spawn was lost in a way this build does not draw; the bubble carries no cause",
					dlog.Context{"unit": unitID, "cause": cause.String()})
			}
			settled.Outcome = &frontendv1.FeedSubagentSettled_Lost{Lost: lost}
		}
	}
	if _, stopped := failure.GetCause().(*conversationv1.AgentSubagentFailure_StoppedByUser); stopped {
		return func(settled *frontendv1.FeedSubagentSettled) {
			settled.Outcome = &frontendv1.FeedSubagentSettled_Cancelled{Cancelled: &frontendv1.FeedSubagentCancelled{}}
		}
	}
	// A RESTART IS NOT A FAILURE AND NOT A STOP: the vendor process restarted
	// under the run (its `worker_restart`), and the bubble says exactly that.
	if _, restarted := failure.GetCause().(*conversationv1.AgentSubagentFailure_WorkerRestarted); restarted {
		return func(settled *frontendv1.FeedSubagentSettled) {
			settled.Outcome = &frontendv1.FeedSubagentSettled_Restarted{Restarted: &frontendv1.FeedSubagentRestarted{}}
		}
	}
	return func(settled *frontendv1.FeedSubagentSettled) {
		settled.Outcome = &frontendv1.FeedSubagentSettled_Failed{Failed: &frontendv1.FeedSubagentFailed{}}
	}
}

// subagentOutcome sets a settled bubble's outcome arm. A setter rather than the
// generated oneof interface, whose method is unexported and unimplementable
// from here.
type subagentOutcome func(*frontendv1.FeedSubagentSettled)

// bubbleLabel composes the crumb a page inside the bubble draws: the
// commission's description when there is one, the type otherwise.
func bubbleLabel(bubble *frontendv1.FeedSubagent) string {
	if d := bubble.GetDescription().GetText(); d != "" {
		return d
	}
	return bubble.GetLabel().GetText()
}

// ---- DETACHED WORK: the announcement, and the shell's own bubble ----

// DETACHED WORK IS DRAWN ONLY IN THE FEED IT BELONGS TO: the main agent's on
// the root, a subagent's in that subagent's own feed, at the spawning call's
// own row. REGRESSION FIX (2026-09-23, a subagent's background shell drawn on
// the root): the placement used to be the ANNOUNCER's, and the shim announces
// every task-stream item on the main agent's book whoever spawned it, so a
// subagent's `npm test` landed on the root feed under the last final answer,
// with no turn. The owner is now the announcement's stated owner or the agent
// whose stream carried the spawning call, the head is drawn where that call's
// card stood, and anything that cannot be placed so draws NOTHING and is
// reported (reportUnplaceableWork) — never defaulted to the root.

// drawDetachedWork draws work that left the stream. It is announced HERE and
// nowhere else, so this is where a bubble first becomes a detached one.
//
// SOURCE is how the feed heard of the work, which a held detachment keeps for
// the turn's terminal (turnended.go).
func (r *resolver) drawDetachedWork(s *wsState, announcer *conversationv1.AgentId, work *conversationv1.AgentDetachedWork, source detachmentSource) {
	// THE KIND IS REQUIRED on a live announcement and a replayed one alike: the
	// session watcher refuses a live one without it before any view takes it
	// (resolveDetachedLocked), and the shim never records one.
	protoarm.Must(work.GetKind().ProtoReflect(), "kind", "daemon.feed.draw_detached_work")
	log := r.logger(s.id)
	workID := work.GetWork().GetValue()
	stated := work.GetOwner().GetValue()

	switch origin := work.GetOrigin().(type) {
	case *conversationv1.AgentDetachedWork_Detached:
		unitID := origin.Detached.GetDetachedFromId().GetValue()
		// THE ANNOUNCED AGENT NAMES THE BUBBLE'S SUB-FEED. A subagent resumed
		// by SendMessage detaches from the SEND, whose frames never name the
		// agent, so without this its bubble addressed no sub-feed
		// (daemon.feed.subagent_without_start, 2026-09-27).
		if agent := work.GetKind().GetSubagent().GetAgentId(); agent.GetValue() != "" {
			r.nameAnnouncedAgent(s, unitID, agent)
		}
		// ONE IDENTITY SPANS THE MOVE: the element already on screen continues
		// as a detached one rather than being replaced by a second drawing.
		r.detachUnit(s, announcer, unitID, workID, stated, source)
	case *conversationv1.AgentDetachedWork_Created:
		switch created := origin.Created.GetWorkCreated().GetWork().(type) {
		case *conversationv1.DetachableWork_Subagent:
			r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row decision: case *conversationv1.DetachableWork_Subagent", dlog.Context{"function": "drawDetachedWork", "branch": "case *conversationv1.DetachableWork_Subagent"})
			r.drawCreatedSubagent(s, announcer, workID, stated, created.Subagent)
		case *conversationv1.DetachableWork_Bash:
			// A CREATED SHELL IS STILL A CALL'S WORK. The announcement describes
			// it, but the head is drawn only where its spawning card stands —
			// which is the same move a detachment makes, keyed by the same bytes.
			r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row decision: case *conversationv1.DetachableWork_Bash", dlog.Context{"function": "drawDetachedWork", "branch": "case *conversationv1.DetachableWork_Bash"})
			r.detachUnit(s, announcer, workID, workID, stated, source)
		case *conversationv1.DetachableWork_Monitor:
			// A MONITOR'S ENTRY IS ITS CALL'S OWN CARD, drawn from the call's
			// frames (a replay serves them too); the announcement describes the
			// watch for the footer and draws nothing more.
			log.Debug("daemon.feed.detached_monitor_card_is_entry",
				"a created monitor's announcement draws nothing; its tool-call card is its entry",
				dlog.Context{"work": workID})
		default:
			// A workflow is kicked this wave: it has no feed row.
			log.Debug("daemon.feed.detached_draws_nothing",
				"a detached-work kind draws no feed row", dlog.Context{"work": workID})
		}
	}
}

// nameAnnouncedAgent takes the agent a subagent detachment announced as the
// created agent of the unit it detached from:
//
//   - no bubble, the unit's own row drawn (a SendMessage's): the bubble is
//     drawn now, beside that row (drawAnnouncedBubble);
//   - no bubble and no row yet: the name is kept, for whichever draws first;
//   - a bubble holding frames that named no agent: they are released now,
//     drawn addressing the announced agent's sub-feed;
//   - a bubble whose start already named an agent: the start stands, and an
//     announcement naming a DIFFERENT one is a producer contract violation,
//     recorded at ERROR.
func (r *resolver) nameAnnouncedAgent(s *wsState, unitID string, agent *conversationv1.AgentId) {
	state, ok := s.subagents[unitID]
	if !ok {
		if u, drawn := s.units[unitID]; drawn && u.carrier != "" {
			r.drawAnnouncedBubble(s, unitID, agent, u)
			return
		}
		s.announcedAgents[unitID] = agent
		r.logger(s.id).Debug("daemon.feed.announced_agent_held",
			"a subagent detachment named its agent before the unit drew; the bubble takes it when it does",
			dlog.Context{"unit": unitID, "agent": agent.GetValue()})
		return
	}
	if created := state.created.GetValue(); created != "" {
		if created != agent.GetValue() {
			r.logger(s.id).Error("daemon.feed.announced_agent_conflict",
				"a subagent detachment named a different agent than the spawn's own start; the start's agent stands",
				dlog.Context{"unit": unitID, "created": created, "announced": agent.GetValue()})
		}
		return
	}
	state.created = agent
	held := state.held
	if len(held) == 0 {
		return
	}
	state.held = nil
	state.heldBound = false
	r.logger(s.id).Debug("daemon.feed.subagent_named_by_announcement",
		"a spawn's held frames are drawn under the agent its detachment announcement named",
		dlog.Context{"unit": unitID, "agent": agent.GetValue(), "frames": len(held)})
	r.drawReleasedSpawn(s, unitID, state, held, "when its detachment named the agent")
}

// drawAnnouncedBubble draws the bubble of a subagent an announcement named from
// a unit that is not its spawn -- the SendMessage that resumed it -- at that
// unit's own placement, addressing the announced agent's sub-feed.
//
// DRAWN AT THE ANNOUNCEMENT, NOT AT THE RUN'S FIRST FRAME. The session watcher
// opens the agent's own watch only AFTER this resolver took the announcement,
// so drawing here mints the sub-feed before the agent's first page can arrive;
// a bubble left for the run's first beat raced that page, and a page that
// lands first has no feed to go to.
func (r *resolver) drawAnnouncedBubble(s *wsState, unitID string, agent *conversationv1.AgentId, u *unitState) {
	state := &subagentState{
		fromHistory: s.replaying,
		created:     agent,
		carrier:     u.carrier,
		bubble: &frontendv1.FeedSubagent{State: &frontendv1.FeedSubagent_Live{
			Live: &frontendv1.FeedSubagentLive{},
		}},
	}
	s.subagents[unitID] = state
	delete(s.announcedAgents, unitID)
	row := r.composeSubagent(s, u.at, unitID, state, nil)
	r.stampTurn(s, row, nil)
	r.upsert(s, u.at, row, true)
	r.logger(s.id).Debug("daemon.feed.subagent_named_by_announcement",
		"a subagent resumed from a unit that is not its spawn was drawn at the announcement, addressing its sub-feed",
		dlog.Context{"unit": unitID, "agent": agent.GetValue(), "owner": u.carrier})
}

// detachUnit moves the unit a detachment names to its detached drawing, in its
// owner's feed at its own row — or holds the detachment until that unit draws.
func (r *resolver) detachUnit(s *wsState, announcer *conversationv1.AgentId, unitID, workID, stated string, source detachmentSource) {
	log := r.logger(s.id)
	if state, ok := s.subagents[unitID]; ok {
		if _, err := feedid.DetachedOwner(stated, state.carrier); err != nil {
			r.reportUnplaceableWork(s, workID, "subagent", stated, announcer.GetValue(), err.Error())
			return
		}
		state.detached = true
		state.work = workID
		r.republishSubagent(s, unitID, state)
		log.Debug("daemon.feed.detached_subagent",
			"a subagent bubble moved to its detached placement",
			dlog.Context{"unit": unitID, "work": workID})
		return
	}
	// A MONITOR'S CARD IS ALREADY ITS ENTRY: the watch was detached from
	// birth, so its announcement continues the card as it stands.
	if u, ok := s.units[unitID]; ok && u.monitor {
		if _, err := feedid.DetachedOwner(stated, u.carrier); err != nil {
			r.reportUnplaceableWork(s, workID, "monitor", stated, announcer.GetValue(), err.Error())
			return
		}
		log.Debug("daemon.feed.detached_monitor_card_is_entry",
			"a monitor's detachment continues its tool-call card, which is its entry",
			dlog.Context{"unit": unitID, "work": workID})
		return
	}
	if u, ok := s.units[unitID]; ok && u.input != "" && u.at.feed != (feedid.Feed{}) {
		if _, err := feedid.DetachedOwner(stated, u.carrier); err != nil {
			r.reportUnplaceableWork(s, workID, "shell", stated, announcer.GetValue(), err.Error())
			return
		}
		r.detachForegroundShell(s, unitID, workID)
		return
	}
	// A UNIT WHOSE KIND DRAWS NOTHING is not a unit that has yet to draw: its
	// announcement has no row to continue and never will, and holding it
	// would report the footer's own bookkeeping as a producer fault at the
	// turn's terminal.
	if s.undrawable(unitID) {
		log.Debug("daemon.feed.detachment_draws_nothing",
			"a detachment named a unit whose kind draws no feed row; the footer carries the work",
			dlog.Context{"unit": unitID, "work": workID})
		return
	}
	// THE UNIT MAY SIMPLY NOT HAVE DRAWN YET. The announcement is held
	// against its identity so the unit lands through the detached
	// placement when it does draw — in the feed of the agent that carries
	// it; a mark still standing when the turn ends is reported as
	// unplaceable, in drawTerminal.
	source = s.holdSource(unitID, source)
	s.markDetached(unitID, workID)
	s.heldDetachments[unitID] = heldDetachment{work: workID, owner: stated, announcer: announcer.GetValue(), source: source}
	log.Debug("daemon.feed.detachment_held",
		"a detachment named a unit this resolver has not drawn yet; it is held until the unit draws",
		dlog.Context{"unit": unitID, "work": workID, "owner": stated, "announcer": announcer.GetValue(), "source": source.String()})
}

// drawCreatedSubagent draws a subagent that was detached from birth, in the
// feed of the agent that spawned it.
func (r *resolver) drawCreatedSubagent(s *wsState, announcer *conversationv1.AgentId, workID, stated string, spawn *conversationv1.AgentSubagent) {
	var at placement
	if state, ok := s.subagents[workID]; ok && state.feed.feed != (feedid.Feed{}) {
		// THE BUBBLE ALREADY HAS A HOME: its spawn was drawn, and the
		// announcement names the same unit.
		if _, err := feedid.DetachedOwner(stated, state.carrier); err != nil {
			r.reportUnplaceableWork(s, workID, "subagent", stated, announcer.GetValue(), err.Error())
			return
		}
		at = state.feed
	} else {
		placed, err := r.ownerPlacement(s, stated)
		if err != nil {
			r.reportUnplaceableWork(s, workID, "subagent", stated, announcer.GetValue(), err.Error())
			return
		}
		at = placed
	}
	act := &conversationv1.AgentActivity{
		ActivityId: &conversationv1.AgentActivityId{Value: workID},
		Item:       &conversationv1.AgentActivity_Subagent{Subagent: spawn},
	}
	row, err := r.drawSubagent(s, at, act, spawn, true)
	if err != nil {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: err != nil", dlog.Context{"function": "feed", "condition": "err != nil"})
		return
	}
	if state, ok := s.subagents[workID]; ok && state.carrier == "" {
		state.carrier = stated
	}
	if row == nil {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: row == nil", dlog.Context{"function": "feed", "condition": "row == nil"})
		// HELD: the announcement carried a frame that is not the
		// spawn's start, so nothing names the created agent yet.
		return
	}
	r.stampTurn(s, row, nil)
	r.upsert(s, at, row, true)
}

// ownerPlacement is where an owner's detached work goes when no row of it has
// been drawn yet: the owner's own feed, by the one rule (feedid.AgentFeed),
// and never a default.
func (r *resolver) ownerPlacement(s *wsState, owner string) (placement, error) {
	if at, addressed := r.addressedPlacement(s, s.rowTurn()); addressed {
		return at, nil
	}
	feed, err := s.agentFeed(owner)
	if err != nil {
		return placement{}, err
	}
	if feed.Agent != nil {
		if _, minted := s.agentFeeds[owner]; !minted {
			return placement{}, errAgentFeedUnminted
		}
	}
	return placement{feed: feed}, nil
}

// reportUnplaceableWork records detached work that could not be placed in its
// owner's feed — nothing was drawn for it — at ERROR with the whole context.
func (r *resolver) reportUnplaceableWork(s *wsState, workID, kind, owner, announcer, reason string) {
	r.logger(s.id).Error("daemon.feed.detached_unplaceable",
		"detached work could not be placed in the feed it belongs to; nothing was drawn for it",
		dlog.Context{
			"work": workID, "kind": kind, "owner": owner, "announcer": announcer,
			"main_agent": s.mainAgent, "reason": reason,
		})
}

// detachForegroundShell turns an already-drawn foreground shell into its
// canonical detached bubble, answering whether there was one to turn.
//
// RETIRE THEN REDRAW, IN PLACE. The foreground call drew a running tool card
// (KindActivity); its work has now moved to the background, where the shell
// bubble is its head. The head's kind (KindShellHead) differs from the card's,
// so the card cannot simply change arm under one identity the way a subagent
// bubble does — it is RETIRED, and the KindShellHead bubble is drawn in its
// place: on the card's own feed, at the card's own ordering key, carrying the
// card's own turn. The unit is marked moved so every later frame of it (the
// vendor's launch receipt, the other plane's replay, the next turn's live-work
// reconciliation) draws nothing rather than a second, stale card beside the
// bubble.
func (r *resolver) detachForegroundShell(s *wsState, unitID, workID string) bool {
	u, ok := s.units[unitID]
	if !ok || u.input == "" || u.at.feed == (feedid.Feed{}) {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: !ok || u.input == \"\" || u.at.feed == (feedid.Feed{{}})", dlog.Context{"function": "feed", "condition": "!ok || u.input == \"\" || u.at.feed == (feedid.Feed{})"})
		return false
	}
	if u.moved && u.movedTo == workID {
		// A RESTATEMENT OF A MOVE ALREADY MADE — the next turn's live-work
		// reconciliation, the other plane's replay. The head already stands in
		// the card's place with the card's turn; it is republished as it is,
		// and nothing about where or when it was spawned is re-read from a card
		// that no longer exists.
		r.publishShell(s, workID, s.shell(workID), nil)
		r.logger(s.id).Debug("daemon.feed.detached_shell_restated",
			"a detachment restated a shell already drawn in its card's place; the head was republished as it stands",
			dlog.Context{"unit": unitID, "work": workID})
		return true
	}
	at := u.at
	f := r.feed(s, at.feed)
	cardID := r.rowID(s.id, at.feed, feedid.RowKey{Kind: feedid.KindActivity, ID: unitID}).GetValue()
	if rank, ranked := f.rank[cardID]; ranked {
		at.inherit = &rank
	}
	var turn *conversationv1.TurnId
	if card, drawn := f.rows[cardID]; drawn {
		turn = card.GetTurn()
	}
	retired := r.retire(s, at.feed, cardID)
	u.moved = true
	u.movedTo = workID
	sh := s.shell(workID)
	sh.command = u.input
	sh.startedAtMs = u.startedAtMs
	sh.feed = at
	sh.turn = turn
	// THE CALL MAY HAVE ENDED ALREADY. Its result and its move are separate
	// records, and a result drawn first is still the work's ending: the head
	// is drawn settled from it rather than live.
	r.publishShell(s, workID, sh, shellEnding(r.logger(s.id), workID, u.ending))
	r.logger(s.id).Debug("daemon.feed.detached_shell",
		"a foreground shell's running card was retired and redrawn as its detached shell bubble in its place",
		dlog.Context{"unit": unitID, "work": workID, "card_retired": retired, "ended": u.ending != nil,
			"feed": f.key, "owner": u.carrier, "turn": turn.GetValue()})
	return true
}

// applyHeldDetachment completes a detachment that was announced BEFORE the
// unit it named had drawn. A subagent claims its own mark while composing its
// bubble, because the mark decides which wrapper the bubble rides; a shell has
// no such choice, so its held detachment is applied once its foreground row
// exists — in the feed of the agent that carried it, provided that agent is
// the owner the announcement stated.
func (r *resolver) applyHeldDetachment(s *wsState, unitID string) {
	// A SUBAGENT NAMED BY AN ANNOUNCEMENT THAT PRECEDED ITS UNIT'S ROW is drawn
	// now that the row stands, exactly as it would have been had the row come
	// first (nameAnnouncedAgent).
	if agent, named := s.announcedAgents[unitID]; named {
		if _, bubbled := s.subagents[unitID]; !bubbled {
			if u, drawn := s.units[unitID]; drawn && u.carrier != "" {
				r.drawAnnouncedBubble(s, unitID, agent, u)
			}
		}
	}
	work, held := s.claimDetached(unitID)
	if !held {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: !held", dlog.Context{"function": "feed", "condition": "!held"})
		return
	}
	said := s.heldDetachments[unitID]
	delete(s.heldDetachments, unitID)
	if u, ok := s.units[unitID]; ok {
		kind := "shell"
		if u.monitor {
			kind = "monitor"
		}
		if _, err := feedid.DetachedOwner(said.owner, u.carrier); err != nil {
			r.reportUnplaceableWork(s, work, kind, said.owner, said.announcer, err.Error())
			return
		}
		// A MONITOR'S CARD, NOW DRAWN, IS THE ENTRY the held announcement
		// was waiting for; there is no shell head to move it to.
		if u.monitor {
			r.logger(s.id).Debug("daemon.feed.detached_monitor_card_is_entry",
				"a held monitor detachment found its tool-call card, which is its entry",
				dlog.Context{"unit": unitID, "work": work})
			return
		}
	}
	// THE BUBBLE drawAnnouncedBubble JUST DREW beside the unit's row takes the
	// held detachment: it is the detached run's head.
	if state, ok := s.subagents[unitID]; ok {
		state.detached = true
		state.work = work
		r.republishSubagent(s, unitID, state)
		r.logger(s.id).Debug("daemon.feed.detached_subagent",
			"a held subagent detachment moved the announced bubble to its detached placement",
			dlog.Context{"unit": unitID, "work": work})
		return
	}
	if r.detachForegroundShell(s, unitID, work) {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: r.detachForegroundShell(s, unitID, work)", dlog.Context{"function": "feed", "condition": "r.detachForegroundShell(s, unitID, work)"})
		return
	}
	// NOT DRAWABLE AS A SHELL AND NOT A SPAWN: the mark goes back, so the
	// turn's terminal still reports a detachment that never found its unit.
	s.markDetached(unitID, work)
	s.heldDetachments[unitID] = said
}

// retireDetachment drops a detachment held against a unit whose kind draws no
// feed row. The mark exists so a row can ride the detached wrapper when it
// draws; a unit that will never draw one has nothing to hand it to, and a mark
// left standing is reported at the turn's terminal as a producer fault.
func (r *resolver) retireDetachment(s *wsState, unitID string) {
	work, held := s.claimDetached(unitID)
	if !held {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: !held", dlog.Context{"function": "feed", "condition": "!held"})
		return
	}
	delete(s.heldDetachments, unitID)
	r.logger(s.id).Debug("daemon.feed.detachment_retired",
		"a held detachment named a unit whose kind draws no feed row; the mark is retired",
		dlog.Context{"unit": unitID, "work": work})
}

// republishSubagent re-pushes a bubble whose placement wrapper changed.
func (r *resolver) republishSubagent(s *wsState, unitID string, state *subagentState) {
	stampDetachedWork(state)
	row := &frontendv1.FeedRow{Id: state.row}
	if state.detached {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: state.detached", dlog.Context{"function": "feed", "condition": "state.detached"})
		row.Row = &frontendv1.FeedRow_DetachedSubagent{DetachedSubagent: &frontendv1.FeedDetachedSubagent{
			Subagent: state.bubble,
		}}
	} else {
		row.Row = &frontendv1.FeedRow_Activity{Activity: &frontendv1.FeedTurnActivity{
			Unit: &frontendv1.FeedTurnActivity_Subagent{Subagent: state.bubble},
		}}
	}
	r.stampTurn(s, row, nil)
	r.upsert(s, state.feed, row, true)
}

// drawDetachedShell draws one detached shell's bubble: the command head and
// the spool's TAIL, as the producer cut it, replaced whole on every push.
func (r *resolver) drawDetachedShell(s *wsState, work *conversationv1.DetachedWorkId, bash *conversationv1.AgentBash) {
	log := r.logger(s.id)
	workID := work.GetValue()
	sh := s.shell(workID)

	var settled *frontendv1.FeedShellSettled
	switch frame := bash.GetResult().(type) {
	case *conversationv1.AgentBash_Start:
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row decision: case *conversationv1.AgentBash_Start", dlog.Context{"function": "drawDetachedShell", "branch": "case *conversationv1.AgentBash_Start"})
		sh.stateCommand(frame.Start.GetCommand().GetLine())
		if sh.startedAtMs == 0 {
			r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: sh.startedAtMs == 0", dlog.Context{"function": "feed", "condition": "sh.startedAtMs == 0"})
			sh.startedAtMs = frame.Start.GetStartedAt().GetAtMs()
		}
	case *conversationv1.AgentBash_Tail:
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row decision: case *conversationv1.AgentBash_Tail", dlog.Context{"function": "drawDetachedShell", "branch": "case *conversationv1.AgentBash_Tail"})
		// THE TAIL IS A SNAPSHOT, DRAWN VERBATIM. The producer holds the run's
		// window and cuts it exactly as it is drawn, so each frame supersedes
		// the last whole and nothing here concatenates, joins or re-cuts.
		// There is no offset and no gap to detect (owner ruling 2026-09-23:
		// output beyond what is rendered is not stored).
		tail := frame.Tail
		if n := len(tail.GetText()); n > spoolCap {
			// A PRODUCER DEFECT, refused rather than cut here: the cap is the
			// contract's one number, and a tail past it means the writer and
			// the renderer no longer agree on it.
			log.Error("daemon.feed.spool_over_cap",
				"a detached shell's tail is longer than the contract's cap; the frame was refused",
				dlog.Context{"work": workID, "tail_bytes": n, "cap": spoolCap})
			return
		}
		written := tail.GetBytesOmitted() + uint64(len(tail.GetText()))
		switch {
		case written == sh.written && tail.GetText() == sh.spool:
			// A RE-DELIVERY IS NOT GROWTH: a re-opened watch replays the tail
			// it already drew, and the run has said nothing new.
			log.Debug("daemon.feed.spool_replay",
				"a detached shell's tail re-delivered the window already drawn",
				dlog.Context{"work": workID, "written": written})
		case written < sh.written:
			// THE SPOOL STARTED OVER (a truncated or rotated file): the
			// producer's window restarted with it, and the newest window is
			// what the run now says.
			log.Info("daemon.feed.spool_restarted",
				"a detached shell's tail accounts for fewer bytes than the one drawn; the spool started over",
				dlog.Context{"work": workID, "written": written, "held_written": sh.written})
			sh.lastProgressMs = r.deps.Now().UnixMilli()
		default:
			// SPOOL GROWTH IS THE BEAT, and the daemon stamps it on the growth
			// it just observed. FeedShellLive says so in the contract: the
			// drawn instant is "the last output the daemon observed", so this
			// ONE observer at this ONE point is the whole of it.
			sh.lastProgressMs = r.deps.Now().UnixMilli()
		}
		sh.spool = tail.GetText()
		sh.linesOmitted = tail.GetLinesOmitted()
		sh.written = written
	case *conversationv1.AgentBash_Progress:
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row decision: case *conversationv1.AgentBash_Progress", dlog.Context{"function": "drawDetachedShell", "branch": "case *conversationv1.AgentBash_Progress"})
		// A BEAT MOVES NOTHING HERE, deliberately.
		//
		// This used to overwrite lastProgressMs with
		// AgentToolCallProgress.last_progress_at_ms, which is not a value that
		// belongs in this field. That instant is the PRODUCER's — when the shim
		// or the sidecar observed the vendor report the call alive — while the
		// appends above are stamped by the DAEMON on receipt. Two observers
		// stamping at two points in the pipeline are not one timeline, so
		// last-write-wins between them made the drawn instant jump, and jump
		// BACKWARDS whenever a beat carrying an older producer instant arrived
		// after an append the daemon had already stamped. The client ticks
		// "quiet for N" off that instant, so the row's age ran backwards.
		//
		// The contract settles which of the two the field means: FeedShellLive
		// is "spool growth IS the beat — the daemon stamps it on each append it
		// observes", and AgentBash.progress is explicitly "NOT an update — no
		// growth is reported". A frame that reports no growth therefore has
		// nothing to say about the last growth, and the beat is still what
		// re-pushes the row.
		//
		// This is NOT the tool-call rule: FeedToolCallLastProgress is "when the
		// vendor last reported this call alive", so toolcall.go rightly carries
		// the producer's instant through. Two fields, two meanings, one
		// observer each.
	case *conversationv1.AgentBash_Success:
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row decision: case *conversationv1.AgentBash_Success", dlog.Context{"function": "drawDetachedShell", "branch": "case *conversationv1.AgentBash_Success"})
		sh.stateCommand(frame.Success.GetCommand().GetLine())
		settled = shellEnding(log, workID, bash)
	case *conversationv1.AgentBash_Failure:
		// The failure restates the command, as the success does, so a head
		// drawn from its ending alone still names what ran.
		sh.stateCommand(frame.Failure.GetCommand().GetLine())
		settled = shellEnding(log, workID, bash)
	}

	r.publishShell(s, workID, sh, settled)
}

// settleShellsLeftLive settles, as LOST, every drawn detached shell that the
// live set held at its previous publication and no longer holds, unless the
// shell has already settled.
//
// A RUN THAT LEFT THE LIVE SET HAS ENDED FOR EVERY READER. The live set is the
// open watch set: a shell leaves it at its own terminal (which settled the
// head before the set was republished, so nothing is left to do here), or
// because nothing will report it again -- its stream could not be re-opened,
// the link was severed, the session's query died. In those cases no terminal
// is coming, and a head left running drew an orange dot and a stop button
// forever over work nobody could see any more. "We stopped being able to see
// it" is exactly FeedShellLost; no staleness ruling stated WHY, so the arm
// carries no cause.
//
// ONLY A SHELL THE SET HELD. A shell the feed drew but the watcher never held
// (its first watch open was refused while the store had no rows for it yet)
// has not left anything: a repeated announcement is its re-open.
func (r *resolver) settleShellsLeftLive(s *wsState, live sessionwatcher.LiveWorkSet) {
	now := make(map[string]struct{}, len(live.Shells))
	for _, work := range live.Shells {
		now[work.GetValue()] = struct{}{}
	}
	for workID := range s.liveShells {
		if _, still := now[workID]; still {
			continue
		}
		delete(s.liveShells, workID)
		sh, drawn := s.shells[workID]
		if !drawn || sh.row == nil {
			r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: !drawn || sh.row == nil", dlog.Context{"function": "settleShellsLeftLive", "condition": "!drawn || sh.row == nil"})
			continue
		}
		if sh.settled != nil {
			r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: sh.settled != nil", dlog.Context{"function": "settleShellsLeftLive", "condition": "sh.settled != nil"})
			continue
		}
		r.publishShell(s, workID, sh, &frontendv1.FeedShellSettled{
			EndedAtMs: r.deps.Now().UnixMilli(),
			Outcome:   &frontendv1.FeedShellSettled_Lost{Lost: shellLostOnLeaving(s, live)},
		})
		r.logger(s.id).Info("daemon.feed.detached_shell_left_live",
			"a detached shell left the live set with no terminal; its head is settled lost",
			dlog.Context{"work": workID})
	}
	for workID := range now {
		s.liveShells[workID] = struct{}{}
	}
}

// settleSubagentsLeftLive settles, as LOST, every detached subagent bubble whose
// subagent the live set held at its previous publication and no longer holds,
// while the bubble is still drawn live. It is the subagent's half of
// settleShellsLeftLive, for the same reason.
//
// A SUBAGENT THAT LEFT THE LIVE SET HAS ENDED FOR EVERY READER. Its own
// terminal settles the bubble BEFORE the set is republished (the watcher routes
// the frame to the feed, then concludes the item), so a bubble still live here
// is one no terminal is coming for: its shim was killed by a restart or a
// close, or died, and the vendor process that ran it went with it. Left alone,
// the bubble kept its live dot and its stop button over work nobody could see
// any more, and a files-restoring rollback counted it among the work it had to
// stop (LiveDetachedIn). No staleness ruling stated WHY it was lost, so the arm
// carries no cause, exactly as a shell's does.
//
// A LATER TERMINAL STILL WINS. A bubble settled lost here is settled again by
// its spawn's own success or failure if one ever arrives (foldSubagentFrame
// replaces the state), so this can only ever be overtaken by the truth.
//
// ONLY A SUBAGENT THE SET HELD. A bubble the feed drew but the watcher never
// listed has not left anything.
func (r *resolver) settleSubagentsLeftLive(s *wsState, live sessionwatcher.LiveWorkSet) {
	// A PENDING HANDLE IS LIVE: the level named it before its announcement
	// described it, and the head that announcement draws must not be judged
	// stopped for want of a description.
	now := live.AgentMembers()
	if s.levelMode {
		r.reviveSubagentsRunAgain(s, live.AgentsNewSince(s.liveAgents))
	}
	for id := range s.liveAgents {
		if _, still := now[id]; still {
			continue
		}
		delete(s.liveAgents, id)
		unitID, state, drawn := s.subagentListedAs(id)
		if !drawn || state.row == nil || state.bubble == nil {
			r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: !drawn || state.row == nil || state.bubble == nil", dlog.Context{"function": "settleSubagentsLeftLive", "condition": "!drawn || state.row == nil || state.bubble == nil"})
			continue
		}
		if state.bubble.GetLive() == nil {
			r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: bubble not live", dlog.Context{"function": "settleSubagentsLeftLive", "condition": "bubble not live"})
			continue
		}
		r.stopSubagentHead(s, unitID, state, live.ProcessEnded, id)
	}
	for id := range now {
		s.liveAgents[id] = struct{}{}
		s.everLive[id] = struct{}{}
	}
	if !s.levelMode {
		return
	}
	// THE PROCESS ENDING SETTLES EVERY STOPPED HEAD: nothing will state the
	// outcome of work whose process is gone, so a settling head is lost.
	if live.ProcessEnded {
		for unitID, state := range s.subagents {
			if state.row == nil || state.bubble.GetSettling() == nil {
				continue
			}
			r.loseSubagentHead(s, unitID, state, "daemon.feed.detached_subagent_lost",
				logsite.Msg("a settling subagent's process ended before its outcome was stated; its head is settled lost"),
				dlog.Context{"why": "process_ended_while_settling"})
		}
	}
	s.levelKnown = true
	r.judgeHistoryBubbles(s)
}

// reviveSubagentsRunAgain draws live again every head among IDS, the
// subagents new to the live set, that the feed drew as ended.
//
// A SUBAGENT NEW TO THE SET RUNS AGAIN (sessionwatcher's AgentsNewSince): one
// that backgrounded a shell and ended its own turn is woken by that shell's
// notification and runs a second time under the same handle, and its head,
// settled at the first run's end, stood settled over a subagent at work while
// the second run's rows went undrawn (2026-11-18). Only the set can revive a
// head; no frame can, since a replayed start or a late beat is no new run.
func (r *resolver) reviveSubagentsRunAgain(s *wsState, ids []string) {
	for _, id := range ids {
		unitID, state, drawn := s.subagentListedAs(id)
		if !drawn || state.row == nil || state.bubble == nil || !headEnded(state.bubble) {
			continue
		}
		was := "settled"
		if state.bubble.GetSettling() != nil {
			was = "settling"
		}
		state.bubble.State = &frontendv1.FeedSubagent_Live{Live: &frontendv1.FeedSubagentLive{}}
		r.republishSubagent(s, unitID, state)
		r.logger(s.id).Info("daemon.feed.detached_subagent_runs_again",
			"a subagent whose head was drawn ended is new to the live set, so it runs again; its head is live",
			dlog.Context{"listed_as": id, "unit": unitID, "row": state.row.GetValue(), "was": was})
	}
}

// stopSubagentHead draws a live head whose subagent left the live set with no
// terminal of its own. Under the live-work level that is SETTLING -- the
// vendor states the outcome on its own edge, which may follow -- or LOST when
// the process ending is what emptied the set. Before the level contract the
// set is the announcements' account, and the head is settled lost as it
// always was.
func (r *resolver) stopSubagentHead(s *wsState, unitID string, state *subagentState, processEnded bool, listedAs string) {
	if !s.levelMode || processEnded {
		r.loseSubagentHead(s, unitID, state, "daemon.feed.detached_subagent_left_live",
			logsite.Msg("a detached subagent left the live set with its bubble live and no terminal; its bubble is settled lost"),
			dlog.Context{"listed_as": listedAs, "process_ended": processEnded})
		return
	}
	state.bubble.State = &frontendv1.FeedSubagent_Settling{Settling: &frontendv1.FeedSubagentSettling{
		StoppedAtMs: r.deps.Now().UnixMilli(),
	}}
	r.republishSubagent(s, unitID, state)
	r.logger(s.id).Info("daemon.feed.detached_subagent_settling",
		"a detached subagent left the live-work level with no terminal yet; its head settles while its outcome is on its way",
		dlog.Context{"listed_as": listedAs, "unit": unitID, "row": state.row.GetValue()})
}

// loseSubagentHead settles a head lost: its run stopped and no outcome will
// be stated for it. Under the live-work level the cause is the process
// ending; before it the set's account is all there is, and no cause is named.
func (r *resolver) loseSubagentHead(s *wsState, unitID string, state *subagentState, operation string, message logsite.Message, context dlog.Context) {
	lost := &frontendv1.FeedSubagentLost{}
	if s.levelMode {
		lost.How = &frontendv1.FeedSubagentLost_ProcessEnded{ProcessEnded: &frontendv1.FeedSubagentLostProcessEnded{}}
	}
	state.bubble.State = &frontendv1.FeedSubagent_Settled{Settled: &frontendv1.FeedSubagentSettled{
		EndedAtMs: r.deps.Now().UnixMilli(),
		Outcome:   &frontendv1.FeedSubagentSettled_Lost{Lost: lost},
	}}
	r.republishSubagent(s, unitID, state)
	context["unit"] = unitID
	context["row"] = state.row.GetValue()
	context["level_mode"] = s.levelMode
	r.logger(s.id).Log(dlog.LevelInfo, operation, message, context)
}

// judgeHistoryBubbles settles every head a HISTORY PAGE drew live that no live
// set has named: under the live-work level the vendor process states every
// item it runs, so work the record shows running and no level names ran in an
// earlier process, which is gone. Judged only once a set is known for the
// session's facts, and never for a head drawn from the live tail, whose
// level push may still follow it.
func (r *resolver) judgeHistoryBubbles(s *wsState) {
	if !s.levelMode || !s.levelKnown || s.replaying {
		return
	}
	for unitID, state := range s.subagents {
		if !state.fromHistory || state.row == nil || state.bubble.GetLive() == nil {
			continue
		}
		if s.namedLive(unitID, state) {
			continue
		}
		r.loseSubagentHead(s, unitID, state, "daemon.feed.detached_subagent_lost",
			logsite.Msg("the record drew a subagent running that no live-work level names; it ran in an earlier vendor process and its head is settled lost"),
			dlog.Context{"why": "history_not_in_level"})
	}
}

// namedLive reports whether the current live set names the bubble, by any of
// the three ids the contract makes one value (unit, handle, created agent).
func (s *wsState) namedLive(unitID string, state *subagentState) bool {
	for _, id := range []string{unitID, state.work, state.created.GetValue()} {
		if id == "" {
			continue
		}
		if _, ok := s.liveAgents[id]; ok {
			return true
		}
	}
	return false
}

// headEnded reports whether a head has stopped -- settled, or settling -- so
// no frame that trails the stop draws it running again.
func headEnded(bubble *frontendv1.FeedSubagent) bool {
	switch bubble.GetState().(type) {
	case *frontendv1.FeedSubagent_Settled, *frontendv1.FeedSubagent_Settling:
		return true
	}
	return false
}

// shellLostOnLeaving is the lost row a shell that left the live set with no
// terminal draws: under the live-work level, when the vendor process ending
// emptied the set, it names that cause; otherwise the set's account is all
// there is and no cause is named.
func shellLostOnLeaving(s *wsState, live sessionwatcher.LiveWorkSet) *frontendv1.FeedShellLost {
	if s.levelMode && live.ProcessEnded {
		return &frontendv1.FeedShellLost{How: &frontendv1.FeedShellLost_ProcessEnded{ProcessEnded: &frontendv1.FeedShellLostProcessEnded{}}}
	}
	return &frontendv1.FeedShellLost{}
}

// subagentListedAs answers the bubble the live set's id names. The set lists a
// subagent by its created agent, or by its handle when it named no agent, and
// the contract makes the handle, the spawn unit and the created agent one value
// (DetachedWorkId.value == AgentActivityId.value), so any of the three matches.
func (s *wsState) subagentListedAs(id string) (string, *subagentState, bool) {
	if id == "" {
		return "", nil, false
	}
	if state, ok := s.subagents[id]; ok {
		return id, state, true
	}
	for unitID, state := range s.subagents {
		if state.work == id || state.created.GetValue() == id {
			return unitID, state, true
		}
	}
	return "", nil, false
}

// shellStart answers the instant a run's clock counts from. The authoritative
// start wins whenever one has landed; until then the run's first-observed
// instant stands in, stamped ONCE here off the daemon clock, so the clock never
// counts from the epoch while a producer's re-announced `start` is still in
// flight (see shellState.firstObservedMs).
func (r *resolver) shellStart(sh *shellState) int64 {
	if sh.startedAtMs != 0 {
		return sh.startedAtMs
	}
	if sh.firstObservedMs == 0 {
		sh.firstObservedMs = r.deps.Now().UnixMilli()
	}
	return sh.firstObservedMs
}

// subagentStart answers the instant a subagent bubble's clock counts from,
// never the epoch. It mirrors shellStart's intent, with one difference the
// subagent needs: a subagent bubble is often delivered SETTLED-ONLY (a replayed
// history carries no start), and a settled clock draws end − start, so a
// first-observed instant stamped at replay time would read end − now and, since
// end is in the past, clamp to "0s" rather than the run's real span.
//
// The order is therefore: an authoritative start (from a start frame) wins;
// else a settled run reconstructs its start from the totals' duration
// (end − duration), so the settled clock shows the true elapsed; else a LIVE
// run with no start yet counts from the first-observed instant, stamped ONCE
// off the daemon clock (see subagentState.firstObservedMs). formatElapsed
// clamps a negative span to "0s", so a settled run with neither a start nor a
// duration draws "0s" rather than an absurd age.
func (r *resolver) subagentStart(state *subagentState) int64 {
	bubble := state.bubble
	if ms := bubble.GetRuntime().GetStartedAtMs(); ms != 0 {
		return ms
	}
	if settled, ok := bubble.GetState().(*frontendv1.FeedSubagent_Settled); ok {
		end := settled.Settled.GetEndedAtMs()
		if end != 0 && state.durationMs != 0 && end >= int64(state.durationMs) {
			return end - int64(state.durationMs)
		}
	}
	if state.firstObservedMs == 0 {
		state.firstObservedMs = r.deps.Now().UnixMilli()
	}
	return state.firstObservedMs
}

// spoolCap is how much of a spool's tail the daemon draws: the contract's
// AgentBashTailCap, the ONE number the sidecar bounds the stored tail by too
// (owner ruling 2026-09-23: output beyond what is rendered is not stored). The
// body is a SNAPSHOT replaced whole on every push, so the cap is what keeps
// watching a long command from costing more than running it.
const spoolCap = int(conversationv1.AgentBashTailCap_AGENT_BASH_TAIL_CAP_BYTES)

// shellSubFeed is the sub-feed a detached shell's spool BODY rides — the feed
// the head's FeedId resolves to, keyed by the run's own work id.
func shellSubFeed(workID string) feedid.Feed {
	id := feedid.ShellID(workID)
	return feedid.Feed{Shell: &id}
}

// publishShell renders and upserts a detached shell's CANONICAL BUBBLE: a
// spool-less HEAD on the parent feed (command + clock + stop), and — once there
// is output — a spool-only BODY row on the shell's own sub-feed. This mirrors
// the subagent bubble: the head is carried on the parent's one connection, and
// the head's FeedId IS the sub-feed's address, so an expand's OpenFeed resolves
// and the spool streams LAZILY — a collapsed bubble tails nothing, because only
// a reader that opened the sub-feed subscribes to it.
func (r *resolver) publishShell(s *wsState, workID string, sh *shellState, settled *frontendv1.FeedShellSettled) {
	// A SETTLED RUN STAYS SETTLED. The ending is remembered on the run rather
	// than read off the frame in hand, because every push after the terminal —
	// a replayed announcement, the other plane's spool replay, a beat — carries
	// no ending at all and would otherwise draw the finished run live again.
	if settled != nil {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: settled != nil", dlog.Context{"function": "feed", "condition": "settled != nil"})
		sh.settled = settled
	}

	// A HEAD WITH NOWHERE TO LAND IS NOT DRAWN, and never drawn on the root in
	// its place. The run's frames are still folded — its spool, its ending —
	// so the head is drawn whole the moment its spawning card places it
	// (detachForegroundShell); until then, and for good if the work is
	// unplaceable (already reported), nothing is published.
	if sh.feed.feed == (feedid.Feed{}) {
		r.logger(s.id).Debug("daemon.feed.detached_shell_unplaced",
			"a detached shell's frame was folded; its head has no placement yet and nothing was published",
			dlog.Context{"work": workID, "spooled": len(sh.spool), "settled": sh.settled != nil})
		return
	}

	head := &frontendv1.FeedShell{
		Command: &frontendv1.FeedShellCommand{Text: sh.command},
		Runtime: &frontendv1.FeedShellRuntime{StartedAtMs: r.shellStart(sh)},
		// A shell bubble exists only for detached work, so every head names it.
		WorkId: &frontendv1.FeedDetachedWorkId{Text: workID},
	}
	if sh.settled != nil {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: sh.settled != nil", dlog.Context{"function": "feed", "condition": "sh.settled != nil"})
		head.State = &frontendv1.FeedShell_Settled{Settled: sh.settled}
	} else {
		live := &frontendv1.FeedShellLive{}
		if sh.lastProgressMs > 0 {
			r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: sh.lastProgressMs > 0", dlog.Context{"function": "feed", "condition": "sh.lastProgressMs > 0"})
			live.LastProgress = &frontendv1.FeedShellLastProgress{AtMs: sh.lastProgressMs}
		}
		head.State = &frontendv1.FeedShell_Live{Live: live}
	}

	// THE HEAD, on the parent feed. NO SPOOL: the command, clock and stop live
	// here; the spool is the body, on the sub-feed.
	headID := r.rowID(s.id, sh.feed.feed, feedid.RowKey{Kind: feedid.KindShellHead, ID: workID})
	r.announceEntry(s, workID, sh.row, headID)
	sh.row = headID
	headRow := &frontendv1.FeedRow{
		Id:  headID,
		Row: &frontendv1.FeedRow_ShellHead{ShellHead: head},
	}
	// THE HEAD IS THE SPAWNING TURN'S, the turn the card it replaced was
	// stamped with — never whatever turn happens to be running when the move
	// lands. A card drawn outside any turn (a subagent working between the
	// main agent's turns) hands its head no turn either.
	headRow.Turn = sh.turn
	r.upsert(s, sh.feed, headRow, true)

	// The head's own FeedId IS the sub-feed's address; recording it is what
	// makes an expand's OpenFeed resolve and the body's crumbs draw. Minted
	// after the head is upserted so the parent feed is known.
	sub := shellSubFeed(workID)
	r.mintSubFeed(s, headID, sh.feed.feed, sub, sh.command)

	// THE BODY: the spool tail, on the shell's own sub-feed, present from the
	// first output. Snapshot semantics — capped and replaced whole on every
	// push. Nothing is pushed to a tail that has not opened this sub-feed.
	if sh.written == 0 {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: sh.written == 0", dlog.Context{"function": "feed", "condition": "sh.written == 0"})
		r.logger(s.id).Debug("daemon.feed.detached_shell_row",
			"a detached shell's head was upserted with no spool body yet",
			dlog.Context{"work": workID, "settled": sh.settled != nil})
		return
	}
	spool := &frontendv1.FeedShellSpool{Text: sh.spool}
	if sh.linesOmitted > 0 {
		r.logger(s.id).Debug("daemon.feed.row_decision", "selected a feed row condition: sh.linesOmitted > 0", dlog.Context{"function": "feed", "condition": "sh.linesOmitted > 0"})
		spool.Omitted = &frontendv1.FeedShellOmitted{Text: formatEarlierLines(sh.linesOmitted)}
	}
	// THE BODY IS SPOOL-ONLY. The command, clock and state live on the head;
	// carrying them here too would duplicate them, so the body FeedShell sets
	// only its spool (feed.proto: FeedDetachedShell is the spool BODY row).
	body := &frontendv1.FeedShell{Spool: spool}
	bodyID := r.rowID(s.id, sub, feedid.RowKey{Kind: feedid.KindDetachedShell, ID: workID})
	bodyRow := &frontendv1.FeedRow{
		Id:  bodyID,
		Row: &frontendv1.FeedRow_DetachedShell{DetachedShell: &frontendv1.FeedDetachedShell{Shell: body}},
	}
	r.stampTurn(s, bodyRow, nil)
	r.upsert(s, placement{feed: sub}, bodyRow, true)
	r.logger(s.id).Debug("daemon.feed.detached_shell_row",
		"a detached shell's head and spool body were upserted",
		dlog.Context{"work": workID, "spool_bytes": len(sh.spool), "written": sh.written, "settled": sh.settled != nil})
}

// shellEnding renders how a shell ended from its terminal frame, and nil for
// a frame that is not one (or for no frame at all). ONE rendering for every
// source of a shell's ending -- its own run stream, or the call's own result
// when the call's work had moved -- so the two can never draw it differently.
func shellEnding(log dlog.Logger, workID string, bash *conversationv1.AgentBash) *frontendv1.FeedShellSettled {
	switch frame := bash.GetResult().(type) {
	case *conversationv1.AgentBash_Success:
		return shellSettled(log, workID, frame.Success)
	case *conversationv1.AgentBash_Failure:
		return &frontendv1.FeedShellSettled{
			EndedAtMs: failureSettledMs(frame.Failure.GetError()),
			Outcome:   &frontendv1.FeedShellSettled_Cancelled{Cancelled: &frontendv1.FeedShellCancelled{}},
		}
	}
	return nil
}

// shellJudgment judges a completed shell from how its process terminated:
// exit 0 succeeded, a non-zero exit or a signal failed. A run that carried no
// termination is left unjudged (set but unassigned), which draws as an
// ordinary completion.
func shellJudgment(termination *conversationv1.AgentBashTermination) *frontendv1.FeedShellCompleted {
	switch how := termination.GetHow().(type) {
	case *conversationv1.AgentBashTermination_Exited:
		if how.Exited.GetCode() == 0 {
			return &frontendv1.FeedShellCompleted{Judgment: &frontendv1.FeedShellCompleted_Succeeded{Succeeded: &frontendv1.FeedShellCompletedSucceeded{}}}
		}
		return &frontendv1.FeedShellCompleted{Judgment: &frontendv1.FeedShellCompleted_Failed{Failed: &frontendv1.FeedShellCompletedFailed{}}}
	case *conversationv1.AgentBashTermination_Killed:
		return &frontendv1.FeedShellCompleted{Judgment: &frontendv1.FeedShellCompleted_Failed{Failed: &frontendv1.FeedShellCompletedFailed{}}}
	}
	return &frontendv1.FeedShellCompleted{}
}

// shellSettled renders a settled shell. A process that ended on its own
// COMPLETED, and the daemon judges whether it succeeded from how it
// terminated (shellJudgment), so no client reads an exit code to decide.
func shellSettled(log dlog.Logger, workID string, success *conversationv1.AgentBashSuccess) *frontendv1.FeedShellSettled {
	settled := &frontendv1.FeedShellSettled{EndedAtMs: success.GetSettledAt().GetAtMs()}
	switch outcome := success.GetOutcome().(type) {
	case *conversationv1.AgentBashSuccess_Completed:
		termination := outcome.Completed.GetTermination()
		if exited, ok := termination.GetHow().(*conversationv1.AgentBashTermination_Exited); ok {
			settled.Exit = &frontendv1.FeedShellExit{Code: exited.Exited.GetCode()}
		}
		settled.Outcome = &frontendv1.FeedShellSettled_Completed{Completed: shellJudgment(termination)}
	case *conversationv1.AgentBashSuccess_Interrupted:
		if cause := lostCauseOfBash(outcome.Interrupted); cause != lostNone {
			lost := &frontendv1.FeedShellLost{}
			if !applyShellLostHow(lost, cause) {
				log.Warn("daemon.feed.shell_lost_unlanded_arm",
					"a shell was lost in a way this build does not draw; the bubble carries no cause",
					dlog.Context{"work": workID, "cause": cause.String()})
			}
			settled.Outcome = &frontendv1.FeedShellSettled_Lost{Lost: lost}
			break
		}
		settled.Outcome = &frontendv1.FeedShellSettled_Cancelled{Cancelled: &frontendv1.FeedShellCancelled{}}
	default:
		settled.Outcome = &frontendv1.FeedShellSettled_Completed{Completed: &frontendv1.FeedShellCompleted{}}
	}
	return settled
}
