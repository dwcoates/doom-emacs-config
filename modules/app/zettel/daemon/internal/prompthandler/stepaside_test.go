package prompthandler

import (
	"context"
	"errors"
	"reflect"
	"testing"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/classifier"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/prompts"
	"zettel/daemon/internal/wsm"
)

// fakeStepAside is the merge queue's step aside: whether the workspace's merge
// waits, and what was asked of it.
type fakeStepAside struct {
	waiting       bool
	waitingErr    error
	steppedAside  bool
	stepAsideErr  error
	stepAsideRace bool
	requeueErr    error

	waitingAsked int
	stepAsides   int
	requeues     int
}

func (f *fakeStepAside) StandsWaiting(context.Context, ids.WorkspaceID) (bool, error) {
	f.waitingAsked++
	return f.waiting, f.waitingErr
}

func (f *fakeStepAside) StepAsideForPrompt(context.Context, ids.WorkspaceID) (bool, error) {
	f.stepAsides++
	if f.stepAsideErr != nil || f.stepAsideRace {
		return false, f.stepAsideErr
	}
	f.steppedAside = true
	return true, nil
}

func (f *fakeStepAside) RequeueSteppedAside(context.Context, ids.WorkspaceID) (bool, error) {
	f.requeues++
	return f.requeueErr == nil, f.requeueErr
}

// fakeImperative answers one verdict, and records what it was asked.
type fakeImperative struct {
	verdict classifier.ImperativeVerdict
	err     error
	asked   []string
}

func (f *fakeImperative) Imperative(_ context.Context, text string) (classifier.ImperativeVerdict, error) {
	f.asked = append(f.asked, text)
	return f.verdict, f.err
}

func stepAsideNoteBlock() string { return prompts.Wrap("stepped aside\n\n") }

func TestAnImperativePromptTakesTheWaitingMergeOffTheQueueAndOpensWithTheNote(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.merge.waiting = true
	h.judge.verdict = classifier.ImperativeVerdict{Imperative: true, Reason: "scripted"}

	// Act
	_, err := h.submit("rename the helper")

	// Assert
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if got, want := forwardedTexts(t, h), []string{stepAsideNoteBlock(), "rename the helper"}; !reflect.DeepEqual(got, want) {
		t.Fatalf("forwarded blocks = %q, want %q", got, want)
	}
	if !h.merge.steppedAside || h.merge.requeues != 0 {
		t.Fatalf("step asides %d (stepped %v), requeues %d; want the merge stepped aside and not requeued", h.merge.stepAsides, h.merge.steppedAside, h.merge.requeues)
	}
	if rec, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "info", Operation: opStepAside}); !ok || rec.Context["brief"] != BriefStepAside {
		t.Fatalf("records = %+v, want the step aside at INFO naming the brief", h.log.Records())
	}
}

func TestTheJudgeIsAskedTheUsersWordsAloneNotTheDaemonsNotes(t *testing.T) {
	// Arrange: a tree-wrap note opens the prompt before the step aside reads it.
	h := newHarness(t)
	h.db.treeWrap = 40
	h.merge.waiting = true
	h.judge.verdict = classifier.ImperativeVerdict{Imperative: true}

	// Act
	_, err := h.submit("rename the helper")

	// Assert
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if want := []string{"rename the helper"}; !reflect.DeepEqual(h.judge.asked, want) {
		t.Fatalf("the judge was asked %q, want %q", h.judge.asked, want)
	}
}

func TestAPromptThatLeavesTheMergeWhereItStandsForwardsUnchanged(t *testing.T) {
	cases := []struct {
		name  string
		setup func(h *harness)
		// wantAsked is whether the judge ran.
		wantAsked bool
	}{
		{name: "no merge waits", setup: func(h *harness) { h.judge.verdict.Imperative = true }},
		{name: "the prompt is not imperative", setup: func(h *harness) { h.merge.waiting = true }, wantAsked: true},
		{name: "the judge fails", setup: func(h *harness) {
			h.merge.waiting = true
			h.judge.err = errors.New("vendor down")
		}, wantAsked: true},
		{name: "the merge was admitted as the prompt arrived", setup: func(h *harness) {
			h.merge.waiting = true
			h.merge.stepAsideRace = true
			h.judge.verdict.Imperative = true
		}, wantAsked: true},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tc.setup(h)

			// Act
			_, err := h.submit("rename the helper")

			// Assert
			if err != nil {
				t.Fatalf("Submit: %v", err)
			}
			if got := forwardedTexts(t, h); !reflect.DeepEqual(got, []string{"rename the helper"}) {
				t.Fatalf("forwarded blocks = %q, want the prompt alone", got)
			}
			if h.merge.steppedAside || h.merge.requeues != 0 {
				t.Fatal("the merge was moved")
			}
			if asked := len(h.judge.asked) > 0; asked != tc.wantAsked {
				t.Fatalf("the judge ran = %v, want %v", asked, tc.wantAsked)
			}
		})
	}
}

func TestAJudgeFailureIsRecordedAtError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.merge.waiting = true
	h.judge.err = errors.New("vendor down")

	// Act
	_, err := h.submit("rename the helper")

	// Assert
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if rec, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opStepAside}); !ok || rec.Context["cause"] != "vendor down" {
		t.Fatalf("records = %+v, want the judge's failure at ERROR with its cause", h.log.Records())
	}
}

func TestOnlyAPromptThatCarriesADirectiveStepsTheMergeAside(t *testing.T) {
	// Arrange: a daemon-born brief is no request of anyone's.
	h := newHarness(t)
	h.merge.waiting = true
	h.judge.verdict.Imperative = true

	// Act
	_, err := h.h.Submit(context.Background(), theWorkspace, userSaid("hello"), "key-1",
		conversationv1.PromptOrigin_PROMPT_ORIGIN_PRODUCTION_MEDIATION, nil, wsm.DeliveryOrdinary, nil)

	// Assert
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if h.merge.waitingAsked != 0 || h.merge.steppedAside {
		t.Fatal("a prompt that carries no directive reached the step aside")
	}
}

func TestAQueueRefusalPutsTheSteppedAsideMergeBack(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.merge.waiting = true
	h.judge.verdict.Imperative = true
	h.queue.submitErr = errors.New("the queue refused")

	// Act
	_, err := h.submit("rename the helper")

	// Assert
	if err == nil {
		t.Fatal("Submit succeeded, want the queue's refusal")
	}
	if h.merge.requeues != 1 {
		t.Fatalf("requeues = %d, want the merge put back once", h.merge.requeues)
	}
}

func TestAFailedRequeueOfARefusedPromptIsRecordedAtError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.merge.waiting = true
	h.merge.requeueErr = errors.New("branch gone")
	h.judge.verdict.Imperative = true
	h.queue.submitErr = errors.New("the queue refused")

	// Act
	_, _ = h.submit("rename the helper")

	// Assert
	if rec, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opStepAside}); !ok || rec.Context["cause"] != "branch gone" {
		t.Fatalf("records = %+v, want the failed requeue at ERROR with its cause", h.log.Records())
	}
}

func TestAMergeQueueFailureRefusesThePromptLoudly(t *testing.T) {
	cases := []struct {
		name  string
		setup func(h *harness)
	}{
		{name: "the read of the waiting merge fails", setup: func(h *harness) { h.merge.waitingErr = errors.New("store down") }},
		{name: "the step aside fails", setup: func(h *harness) {
			h.merge.waiting = true
			h.judge.verdict.Imperative = true
			h.merge.stepAsideErr = errors.New("store down")
		}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tc.setup(h)

			// Act
			_, err := h.submit("rename the helper")

			// Assert: nothing was forwarded.
			if err == nil {
				t.Fatal("Submit succeeded, want the failure")
			}
			if h.queue.attempts != 0 {
				t.Fatal("the prompt reached the queue")
			}
		})
	}
}
