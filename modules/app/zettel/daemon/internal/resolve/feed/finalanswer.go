package feed

import (
	"context"
	"sort"
	"time"

	"zettel/logging/logsite"
	frontendv1 "zettel/proto/frontend/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/health"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// FINAL ANSWER: LANDED, NOT LANDED, NOT TIMELY.
//
// A turn's terminal NAMES the response that answered it, and the feed draws
// that row with the green final-answer border. Three outcomes, and only the
// first is silent:
//
//  1. LANDED. The terminal names an answer activity id AND this resolver
//     resolves it to a drawn, non-thinking response row. That row is published
//     final_answer=true, live and on replay (recordFinalAnswer /
//     restampFinalAnswer).
//  2. NOT LANDED. The terminal arrives and either names NO answer while this
//     turn drew response prose, or names an answer no drawn row resolves. The
//     daemon records it at ERROR and raises the `final_answer_unresolved`
//     fault, which stands on the footer until the NEXT TURN STARTS.
//  3. NOT TIMELY. An open response fold has had no frame and no terminal for
//     the stall window. Same fault kind, `why` = "stalled", cleared the instant
//     a frame or the turn's terminal arrives.
//
// THE FAULT IS THE ONLY SURFACE. The bubble is never marked: the prose on
// screen is exactly what the agent said, and a turn whose answer the workspace
// cannot POINT AT is a fact about the workspace, not about the prose. It reaches
// the footer as the standing fault's activity line, through the same chip every
// other fault kind uses.
//
// IT IS NON-ESCALATING, and that is a decision made once in health/footer.go:
// the session is serving, and `disconnected` would close the composer over a
// session that is perfectly healthy.

// The `why` vocabulary — SessionFaultFinalAnswerUnresolved.why, spelled here
// once and carried as the fault record's own evidence.
const (
	// whyNoAnswerNamed is a terminal that concluded naming no answer at all
	// while the turn had drawn response prose.
	whyNoAnswerNamed = "no_answer_named"
	// whyAnswerRowUnresolved is a terminal whose named answer resolves to no
	// drawn response row.
	whyAnswerRowUnresolved = "answer_row_unresolved"
	// whyStalled is an open response fold that went silent.
	whyStalled = "stalled"
)

// DefaultAnswerStall is how long an OPEN response fold may go with neither a
// frame nor a terminal before the turn is called not timely. The owner's
// window; it is injectable only so a test can name its own.
const DefaultAnswerStall = 90 * time.Second

// Timer is one scheduled stall window. Stop cancels it, reporting whether it
// had not yet fired.
type Timer interface {
	Stop() bool
}

// FaultRecorder is the daemon's fault record, as this resolver needs it. It is
// the SAME state client every other raise site shares — the one decorated by
// health.ObserveFaults — so a fault opened here reaches the footer by the one
// path every fault reaches it by, rather than by plumbing beside this raise.
type FaultRecorder interface {
	// OpenFault records a fault that now stands.
	OpenFault(ctx context.Context, f wsm.Fault) (ids.FaultID, error)
	// CloseFault retracts one by id.
	CloseFault(ctx context.Context, id ids.FaultID, at time.Time) error
	// OpenFaults lists the standing faults in scope, which is what the
	// turn-started recovery edge reads to close every fault that ends there.
	OpenFaults(ctx context.Context, scope wsm.FaultScope) ([]wsm.Fault, error)
	// FaultRecorded answers whether a fault raised about the same occurrence
	// was ever recorded, open or resolved, by this daemon or any before it.
	// It is what a turn's terminal verdict reads before it is raised, so a
	// terminal replayed on every boot raises its verdict once.
	FaultRecorded(ctx context.Context, m wsm.FaultMatch) (bool, error)
}

// answerFaultState is the ONE final-answer fault standing for a workspace.
// One, because the reader is told a fact about the workspace's latest turn and
// a queue of them would say nothing more.
type answerFaultState struct {
	// id is the record's id, which is what closes it again.
	id ids.FaultID
	// why is the vocabulary value the standing fault carries.
	why string
	// unit is the activity id it was raised about.
	unit string
	// openedAt is when it was raised, which is what a close measures how
	// long it stood against.
	openedAt time.Time
}

// stallState is one armed stall window. The sequence is what makes a timer
// that has already fired — and is blocked on the resolver's mutex while a
// frame disarms it — recognise that it is no longer the armed one.
type stallState struct {
	timer Timer
	seq   uint64
}

// answerOnUnloadedPage answers whether TURN's terminal is being replayed by a
// reader's load while the turn's earlier steps -- its answering response
// among them -- stand on an older page the walk has not loaded: the load drew
// the turn's prompt from the page's turn heads with an earlier-steps row under
// it, and no load has met the prompt itself since (heads.go). The newest page
// is loaded first, so a turn cut by a page bound is exactly this, and on every
// boot it recorded an answer that had landed as one that had not
// (2026-10-25, `remove-analyze-position-skill`, 15:44:34).
func (r *resolver) answerOnUnloadedPage(s *wsState, turn string) bool {
	if !s.replaying || s.load == nil {
		return false
	}
	_, gap := s.load.book.gaps[ids.TurnID(turn)]
	return gap
}

// holdPendingAnswer holds UNIT, the answer TURN's replayed terminal named, until
// the walk draws its row (landPendingAnswer).
func (r *resolver) holdPendingAnswer(s *wsState, turn, unit string) {
	s.pendingAnswers[unit] = turn
	r.logger(s.id).Info("daemon.feed.final_answer_pending",
		"the turn's answer stands with its earlier steps on an older page the walk has not loaded; it is stamped final when that page draws it",
		dlog.Context{"turn": turn, "unit": unit, "plane": s.plane.String()})
}

// landPendingAnswer records the row ID just drawn for UNIT as its turn's final
// answer when a replayed terminal held UNIT pending, so the draw that follows
// carries the green border (drawResponse stamps every recorded answer).
func (r *resolver) landPendingAnswer(s *wsState, id *frontendv1.FeedId, unit string) {
	turn, pending := s.pendingAnswers[unit]
	if !pending {
		return
	}
	delete(s.pendingAnswers, unit)
	r.recordFinalAnswer(s, id, unit)
	r.logger(s.id).Info("daemon.feed.final_answer_landed_late",
		"the walk drew a held answer from an older page; it is recorded as its turn's final answer",
		dlog.Context{"turn": turn, "unit": unit, "row": id.GetValue()})
}

// answerFaultLine is the TERSE line the footer's fault chip draws beside the
// kind, one per `why`. It is short because the chip is one elastic cell on a
// one-line strip; the explanatory sentence is the ERROR record's, not the
// reader's.
func (r *resolver) answerFaultLine(why string) string {
	switch why {
	case whyNoAnswerNamed:
		return "the turn named no answering response"
	case whyAnswerRowUnresolved:
		return "the named answer has no drawn row"
	case whyStalled:
		return "no response frame for " + r.deps.AnswerStall.String()
	}
	return why
}

// raiseAnswerFault records a turn whose answer did not land, at ERROR, and
// opens the standing fault the footer draws. A fault already standing for the
// same unit and the same reason is left exactly as it is, so a terminal that
// replays across store planes neither doubles the record nor moves the line's
// age.
//
// A TERMINAL'S VERDICT IS RAISED ONCE, NOT ON EVERY ARRIVAL OF THE TERMINAL.
// A turn concludes once, but its terminal arrives again and again: every boot
// and every scroll back replays its page, and another store plane's copy can
// follow the first. Each arrival carries the same verdict. One the fault
// record already holds (answerVerdictRecorded) is recorded at INFO and raised
// no further: re-raising it made every boot of a workspace log the same dozen
// ERRORs and churn the same dozen faults through the footer. One the record
// does NOT hold — the turn concluding now, or a turn that concluded while no
// daemon watched it — is raised, so no unresolved answer is ever silent, and
// the record that raise leaves is what every later arrival finds.
//
// A STALL IS NOT A TERMINAL'S VERDICT. The same fold can go silent, recover
// and go silent again, and each is a stall of its own, so a stall is never
// looked up in the record.
//
// `message` is the ERROR record's explanatory sentence; the footer's line is
// composed from `why` by answerFaultLine, so the strip stays terse and the log
// stays readable without either wording the other.
func (r *resolver) raiseAnswerFault(s *wsState, turn, unit, why string, message logsite.Message) {
	// THE PLANE AND THE ANSWER'S DRAWN ROW ARE THE DIAGNOSIS: a terminal
	// replayed from history ahead of the response it names, and a response
	// drawn under another id, read the same from `why` alone. Both are read
	// as the verdict is reached, not once the record has answered.
	_, drawn := s.answerRows[unit]
	verdict := answerVerdict{turn: turn, unit: unit, why: why, plane: s.plane, drawn: drawn, message: message}
	if why == whyStalled || r.deps.Faults == nil {
		r.raiseAnswerFaultJudged(s, verdict, false)
		return
	}
	// THE RECORD IS ASKED OFF THE LOCK (storework.go), and the verdict is
	// raised, or not, under it once the answer is in.
	ws, log := s.id, r.logger(s.id)
	r.afterUnlock(func(hold storeHold) {
		recorded := r.answerVerdictRecorded(log, ws, turn, unit, why)
		hold.settle(func() { r.raiseAnswerFaultJudged(r.state(ws), verdict, recorded) })
	})
}

// answerVerdict is one turn's unresolved answer as raiseAnswerFault reached
// it: the turn, its unit and why, the store plane it was reached on, and
// whether the answer's row had been drawn.
type answerVerdict struct {
	turn, unit, why string
	plane           rowPlane
	drawn           bool
	message         logsite.Message
}

// raiseAnswerFaultJudged is raiseAnswerFault once the fault record has said
// whether it already holds VERDICT (RECORDED). Called with r.mu held.
func (r *resolver) raiseAnswerFaultJudged(s *wsState, verdict answerVerdict, recorded bool) {
	turn, unit, why, message := verdict.turn, verdict.unit, verdict.why, verdict.message
	log := r.logger(s.id)
	if recorded {
		log.Info("daemon.feed.final_answer_verdict_recorded",
			"a turn's answer did not land, and the fault record already holds that verdict; its terminal arriving again raises nothing new",
			dlog.Context{"turn": turn, "unit": unit, "why": why, "plane": verdict.plane.String()})
		return
	}
	log.Log(dlog.LevelError, "daemon.feed.final_answer_unresolved", message,
		dlog.Context{"turn": turn, "unit": unit, "why": why, "plane": verdict.plane.String(), "answer_row_known": verdict.drawn})
	if s.answerFault != nil && s.answerFault.why == why && s.answerFault.unit == unit {
		log.Debug("daemon.feed.final_answer_fault_already_standing",
			"the same final-answer fault already stands; the record and its age are left alone",
			dlog.Context{"turn": turn, "unit": unit, "why": why})
		return
	}
	// A DIFFERENT final-answer fault stands: it is superseded, not accumulated.
	r.closeAnswerFault(s, health.EdgeSuperseded, "a later final-answer fault superseded it")
	if r.deps.Faults == nil {
		log.Debug("daemon.feed.final_answer_fault_unrecorded",
			"no fault recorder is wired into the feed resolver; the fault reaches no footer",
			dlog.Context{"turn": turn, "unit": unit, "why": why})
		return
	}
	ws := s.id
	line := r.answerFaultLine(why)
	fault := &answerFaultState{why: why, unit: unit, openedAt: r.deps.Now()}
	s.answerFault = fault
	// THE FAULT IS OPENED OFF THE LOCK (storework.go). Its id is set by the
	// open, and a later close of it is queued behind the open, so it reads
	// the id the open set. An open that fails leaves no fault standing.
	r.afterUnlock(func(hold storeHold) {
		id, err := r.deps.Faults.OpenFault(context.Background(), wsm.Fault{
			Workspace: &ws,
			Kind:      health.KindFinalAnswerUnresolved,
			Detail:    message.Template(),
			Evidence:  map[string]string{"turn": turn, "unit": unit, "why": why, "detail": line},
			OpenedAt:  fault.openedAt,
		})
		if err != nil {
			log.Error("daemon.feed.final_answer_fault_unopenable",
				"the final-answer fault could not be recorded; the footer carries no line for it",
				dlog.Context{"turn": turn, "unit": unit, "why": why, "cause": err.Error()})
			hold.settle(func() {
				if s := r.state(ws); s.answerFault == fault {
					s.answerFault = nil
				}
			})
			return
		}
		fault.id = id
	})
}

// answerVerdictRecorded answers whether the fault record already holds this
// verdict: a final-answer fault of this workspace raised about the same turn,
// unit and reason, open or long resolved, by this daemon or any before it. A
// record that cannot be read answers false, so the verdict is raised rather
// than dropped on a read that failed; the failure itself is ERROR. It runs off
// the lock (raiseAnswerFault).
func (r *resolver) answerVerdictRecorded(log dlog.Logger, ws ids.WorkspaceID, turn, unit, why string) bool {
	recorded, err := r.deps.Faults.FaultRecorded(context.Background(), wsm.FaultMatch{
		Workspace: ws,
		Kind:      health.KindFinalAnswerUnresolved,
		Evidence:  map[string]string{"turn": turn, "unit": unit, "why": why},
	})
	if err != nil {
		log.Error("daemon.feed.final_answer_record_unreadable",
			"the fault record could not say whether a turn's verdict was already raised; it is raised as new",
			dlog.Context{"turn": turn, "unit": unit, "why": why, "cause": err.Error()})
		return false
	}
	return recorded
}

// closeAnswerFault retracts the standing final-answer fault, if one stands,
// on the recovery edge that ended it. The close goes through the health
// package's one door (health.CloseFaultOn), which refuses an edge the kind
// does not declare and records the close at INFO; a close that fails is ERROR
// there, and the footer may keep drawing the fault. It runs off the lock,
// queued behind the fault's open (storework.go); a fault whose open failed
// was never recorded, and has nothing to close.
func (r *resolver) closeAnswerFault(s *wsState, edge health.Edge, because string) {
	fault := s.answerFault
	if fault == nil {
		return
	}
	s.answerFault = nil
	if r.deps.Faults == nil {
		return
	}
	ws := s.id
	log := r.logger(s.id).With(dlog.Context{"why": fault.why, "because": because})
	at := r.deps.Now()
	r.afterUnlock(func(storeHold) {
		if fault.id == "" {
			return
		}
		health.CloseFaultOn(context.Background(), r.deps.Faults, log, edge, wsm.Fault{
			ID:        fault.id,
			Workspace: &ws,
			Kind:      health.KindFinalAnswerUnresolved,
			OpenedAt:  fault.openedAt,
		}, at)
	})
}

// clearStalledAnswerFault retracts a standing fault ONLY when it is the stall
// raised about THIS fold: a stall is answered by the frame that finally arrived
// on the very fold that went silent, and a sibling fold moving says nothing
// about it. The two NOT-LANDED faults are never cleared here — they are raised
// at the terminal and stand until the next turn starts.
func (r *resolver) clearStalledAnswerFault(s *wsState, unit, because string) {
	if s.answerFault == nil || s.answerFault.why != whyStalled || s.answerFault.unit != unit {
		return
	}
	r.closeAnswerFault(s, health.EdgeAnswerArrived, because)
}

// clearTurnStalledAnswerFault is the terminal's clearing: the turn ended, so
// every fold of it is answered, including the one the stall was raised about.
func (r *resolver) clearTurnStalledAnswerFault(s *wsState, turn, because string) {
	if s.answerFault == nil || s.answerFault.why != whyStalled {
		return
	}
	fold, ok := s.responses[s.answerFault.unit]
	if !ok || fold.turn != turn {
		return
	}
	r.closeAnswerFault(s, health.EdgeAnswerArrived, because)
}

// turnStarted is what every turn-start site calls: the standing final-answer
// fault is a statement about the turn that just ended, and the next turn
// beginning is what retires it.
func (r *resolver) turnStarted(s *wsState, turn ids.TurnID) {
	r.closeAnswerFault(s, health.EdgeTurnStarted, "the next turn started: "+string(turn))
}

// liveTurnStarted is the turn-started recovery edge for a turn the daemon
// OPENED, never one replayed from history: every standing fault of the
// workspace whose lifetime ends at the next turn (health/lifetime.go) is
// closed, the conversation-level ones (an abandoned conversation, a failed
// classifier run) with the final-answer one. A replayed turn retires only
// the final-answer fault this resolver tracks, because replaying a
// conversation's history proves nothing about it now.
func (r *resolver) liveTurnStarted(s *wsState, turn ids.TurnID) {
	r.turnStarted(s, turn)
	if r.deps.Faults == nil {
		return
	}
	ws := s.id
	log := r.logger(s.id).With(dlog.Context{"turn": string(turn)})
	at := r.deps.Now()
	// THE CLOSES RUN OFF THE LOCK (storework.go).
	r.afterUnlock(func(storeHold) {
		health.CloseOnEdge(context.Background(), r.deps.Faults, log, health.EdgeTurnStarted,
			health.EdgeScope{Workspace: &ws}, at)
	})
}

// armAnswerStall starts (or restarts) one response fold's stall window. Every
// frame for the fold rearms it, so the window is always measured from the LAST
// thing that happened rather than from the fold opening.
func (r *resolver) armAnswerStall(s *wsState, unit, turn string) {
	r.disarmAnswerStall(s, unit)
	if r.deps.AfterFunc == nil {
		return
	}
	s.stallSeq++
	seq := s.stallSeq
	ws := s.id
	timer := r.deps.AfterFunc(r.deps.AnswerStall, func() {
		r.answerStallFired(ws, unit, turn, seq)
	})
	s.stalls[unit] = &stallState{timer: timer, seq: seq}
}

// disarmAnswerStall cancels one fold's stall window.
func (r *resolver) disarmAnswerStall(s *wsState, unit string) {
	armed, ok := s.stalls[unit]
	if !ok {
		return
	}
	armed.timer.Stop()
	delete(s.stalls, unit)
}

// disarmTurnStalls cancels every stall window a turn had open. The terminal
// answers all of them at once: no fold of a turn that ended is still expecting
// a frame.
func (r *resolver) disarmTurnStalls(s *wsState, turn string) {
	for unit, fold := range s.responses {
		if fold.turn == turn {
			r.disarmAnswerStall(s, unit)
		}
	}
}

// answerStallFired is the stall window elapsing. It runs on the clock's own
// goroutine, so it re-reads the state under the resolver's mutex and raises
// only when the window it was armed for is STILL the armed one — a frame that
// disarmed it while this call waited on the mutex is the answer to the stall,
// and firing anyway would report a fold that is moving as silent.
func (r *resolver) answerStallFired(ws ids.WorkspaceID, unit, turn string, seq uint64) {
	r.mu.Lock()
	defer r.mu.Unlock()
	s, ok := r.workspaces[ws]
	if !ok {
		return
	}
	armed, ok := s.stalls[unit]
	if !ok || armed.seq != seq {
		return
	}
	delete(s.stalls, unit)
	r.raiseAnswerFault(s, turn, unit, whyStalled,
		logsite.Msg("an open response has had no frame and no terminal for the stall window"))
}

// turnDrewProse answers whether this turn drew any response prose at all, and
// the unit of the fold that did. A DIRECTIVE's response draws no bubble and
// folds no markdown, so a /clear or /compact turn concluding with no answer is
// not a turn that lost one.
//
// The lowest unit id among the candidates is answered rather than whichever the
// map yields first, so the fault's evidence is the same on two runs of the same
// conversation.
func (r *resolver) turnDrewProse(s *wsState, turn string) (string, bool) {
	var candidates []string
	for unit, fold := range s.responses {
		if fold.turn != turn || fold.markdown == "" || s.directiveUnits[unit] {
			continue
		}
		if fold.notice {
			// A VENDOR NOTICE IS NOT AN ANSWER. The vendor wrote it in the
			// shape of prose (a turn cut off by an unreachable API ends on
			// "API Error: …" and nothing else), the feed already draws it as a
			// notice, and a turn left with nothing else never had an answer to
			// lose.
			r.logger(s.id).Debug("daemon.feed.final_answer_notice_not_prose",
				"a vendor-synthesized notice drawn in this turn is not answer prose; it owes no final answer",
				dlog.Context{"turn": turn, "unit": unit})
			continue
		}
		candidates = append(candidates, unit)
	}
	if len(candidates) == 0 {
		return "", false
	}
	sort.Strings(candidates)
	return candidates[0], true
}
