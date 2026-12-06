package merge

import (
	"fmt"

	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/wsm"
)

// This file reads a merge's stages off its ledger for the roster's merge queue
// space (frontend.v1.RosterRowDetail.merge_stages on the merge's row). THE LEDGER IS THE ONE TRUTH:
// every tab round a run opens is recorded there with its start (openTab), and
// its end and outcome when it closes (closeTab), so the stages survive a
// daemon restart exactly as the bubble's durable tabs do.

// stageGroup is the top-level stage a ledger kind is drawn under: a conflict
// resolution under the rebasing stage and a fixing attempt under the tests
// stage, the step each serves. The bubble draws them as tabs of their own
// (frontTabLabel), but a stage is one step of the merge, and the ledger
// closes the rebasing round failed when its conflict is handed over, so a
// rebasing stage of its own rounds alone would read failed while the
// resolution runs. COLLAPSED reports a stage drawn ONCE over all its rounds,
// as the bubble's one rebasing and one tests tab are. An unknown kind answers
// false.
func stageGroup(kind string) (group string, collapsed bool, ok bool) {
	switch kind {
	case TabRebasing, TabConflicts:
		return TabRebasing, true, true
	case TabTests, TabFixes:
		return TabTests, true, true
	case TabQueue, TabCommitting, TabPreDeploy, TabDeploy, TabPostDeploy:
		return kind, false, true
	}
	return "", false, false
}

// stagesOf answers the stages INTERVALS draw on the roster, in the order each
// began: the rendering of the merge's one view (viewOf) under QUEUEHELD.
// DEPLOYING draws a landed merge whose deploy's check is still owed, its last
// deploy stage live (deployingView).
func stagesOf(intervals []wsm.TabInterval, queueHeld, deploying bool) ([]*frontendv1.RosterRowDetailMergeStage, error) {
	view, err := viewOf(intervals, queueHeld)
	if err != nil {
		return nil, err
	}
	if deploying {
		view = deployingView(view)
	}
	return rosterStages(view), nil
}

// rosterStages renders VIEW as the stage strip of the merge's row's detail
// panel. A held stage whose hold names no instant of its own (its queue's
// hold) carries none.
func rosterStages(view mergeView) []*frontendv1.RosterRowDetailMergeStage {
	out := make([]*frontendv1.RosterRowDetailMergeStage, 0, len(view.stages))
	for _, st := range view.stages {
		drawn := &frontendv1.RosterRowDetailMergeStage{Label: &frontendv1.RosterRowDetailMergeStageLabel{Text: st.label, Round: uint32(st.round)}}
		switch st.state {
		case stageLive:
			drawn.State = &frontendv1.RosterRowDetailMergeStage_Live{Live: &frontendv1.RosterRowDetailMergeStageLive{StartedAtMs: st.startedMS}}
		case stageHeld:
			held := &frontendv1.RosterRowDetailMergeStageHeld{StartedAtMs: st.startedMS}
			if since := st.heldMS; since != 0 {
				held.HeldSinceMs = &since
			}
			drawn.State = &frontendv1.RosterRowDetailMergeStage_Held{Held: held}
		case stageSucceeded:
			drawn.State = &frontendv1.RosterRowDetailMergeStage_Succeeded{Succeeded: &frontendv1.RosterRowDetailMergeStageSucceeded{StartedAtMs: st.startedMS, EndedAtMs: st.endedMS}}
		case stageFailed:
			drawn.State = &frontendv1.RosterRowDetailMergeStage_Failed{Failed: &frontendv1.RosterRowDetailMergeStageFailed{StartedAtMs: st.startedMS, EndedAtMs: st.endedMS}}
		default:
			panic(fmt.Sprintf("merge: a view stage of %s has no state", st.label))
		}
		out = append(out, drawn)
	}
	return out
}
