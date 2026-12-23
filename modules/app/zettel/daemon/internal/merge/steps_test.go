package merge

import (
	"context"
	"errors"
	"slices"
	"testing"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/footer"
)

// steppedRun is a run of the harness workspace that publishes facts.
func steppedRun(h *harness) *run {
	return &run{o: h.o, ws: theWorkspace, repo: h.repoKey(), git: newGatedGit(h.o.deps.Git, h.o.deps.Now)}
}

func TestANewStepClearsTheLastStepsLine(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	r := steppedRun(h)
	r.setStep(context.Background(), footer.StepCommitting, func(f *footer.MergeFacts) { f.Line = committingLine("merge(x): y") })

	// Act.
	r.setStep(context.Background(), footer.StepPostDeploy, nil)

	// Assert.
	if got := h.footer.last(); got.Line != nil || got.Step != footer.StepPostDeploy {
		t.Fatalf("facts = %+v, want postprocessing with no line", got)
	}
}

func TestEveryStepCarriesWhenTheMergeWasQueued(t *testing.T) {
	queued := int64(1_700_000_000_000)
	tests := []struct {
		name string
		act  func(r *run)
	}{
		{name: "a new step", act: func(r *run) { r.setStep(context.Background(), footer.StepPostDeploy, nil) }},
		{name: "progress on the standing step", act: func(r *run) { r.updateFacts(func(f *footer.MergeFacts) { f.Replayed = 1 }) }},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			r := steppedRun(h)
			r.queuedMS = queued
			r.setStep(context.Background(), footer.StepRebasing, nil)

			// Act.
			tc.act(r)

			// Assert.
			if got := h.footer.last().QueuedAt.UnixMilli(); got != queued {
				t.Fatalf("facts are queued at %d, want the run's %d", got, queued)
			}
		})
	}
}

func TestTheEnqueuedLineNamesTheRequesterAndItsStepInPlainWords(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	r := steppedRun(h)
	r.setStep(context.Background(), footer.StepConflictResolution, nil)

	// Act.
	line, _ := r.enqueuedLine("fix-reconnect")

	// Assert.
	if got := line.GetEnqueued(); got.GetWorkspaceName() != "fix-reconnect" || got.GetStep() != "conflict resolution" {
		t.Fatalf("enqueued line = %+v, want fix-reconnect: conflict resolution", got)
	}
}

func TestTheEnqueuedLineIsDatedWhenTheStepBegan(t *testing.T) {
	// Arrange.
	h := newHarness(t)
	r := steppedRun(h)
	r.setStep(context.Background(), footer.StepRebasing, nil)
	_, began := r.enqueuedLine("x")

	// Act: progress on the same step.
	r.updateFacts(func(f *footer.MergeFacts) { f.Replayed = 1 })
	_, after := r.enqueuedLine("x")

	// Assert.
	if !after.Equal(began) {
		t.Fatalf("the line's date moved from %v to %v within one step", began, after)
	}
}

func TestPromptLinesCarryTheFirstLineOfThePrompt(t *testing.T) {
	// Act.
	pre := promptLine(TabPreDeploy, "run the review\nthen more")
	deploy := promptLine(TabDeploy, "open the pull request")
	post := promptLine(TabPostDeploy, "tidy up")

	// Assert.
	if pre.GetPreDeploy().GetPrompt().GetText() != "run the review" || deploy.GetDeploying().GetPrompt().GetText() != "open the pull request" ||
		post.GetPostDeploy().GetPrompt().GetText() != "tidy up" {
		t.Fatalf("prompt lines = %+v, %+v and %+v", pre, deploy, post)
	}
}

func TestAStepsRepublishLevelsTheQueueReadByItsCause(t *testing.T) {
	tests := []struct {
		name      string
		readErr   error
		wantLevel string
	}{
		{name: "a read cut by its context", readErr: context.Canceled, wantLevel: dlog.LevelInfo},
		{name: "a read that failed", readErr: errors.New("database is locked"), wantLevel: dlog.LevelError},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			r := steppedRun(h)
			h.db.mu.Lock()
			h.db.queueReadErr = tt.readErr
			h.db.mu.Unlock()

			// Act.
			r.setStep(context.Background(), footer.StepTesting, nil)

			// Assert.
			rec, ok := h.recordFor(tt.wantLevel, "daemon.merge.step")
			if !ok || rec.Context["step"] != string(footer.StepTesting) || rec.Context["error"] != tt.readErr.Error() {
				t.Fatalf("record %+v (found %v), want the step's republish at %s with the step and the cause", rec, ok, tt.wantLevel)
			}
		})
	}
}

// mergeStatusesTold answers, in order, the status each merge fact told WS's
// footer draws, collapsed to its changes: `merge_queued` for a merge in line
// or one whose step says it has not started, `merging` for a running step,
// and the state itself otherwise -- the projection the roster draws its row
// from (sidebar projectArm).
func mergeStatusesTold(f *fakeFooter, ws ids.WorkspaceID) []string {
	f.mu.Lock()
	defer f.mu.Unlock()
	var out []string
	for i, facts := range f.facts {
		if f.told[i] != ws {
			continue
		}
		status := facts.State
		switch {
		case facts.State == StateQueued:
			status = "merge_queued"
		case facts.State == StateMerging && (facts.Step == footer.StepEnqueued || facts.Step == footer.StepAwaitingFree):
			status = "merge_queued"
		}
		if len(out) == 0 || out[len(out)-1] != status {
			out = append(out, status)
		}
	}
	return out
}

func TestAWaitingMergesRebaseKeepsItInLineOnTheFooter(t *testing.T) {
	// Arrange
	w := newWaitingWorld(t, "ws-c")

	// Act
	w.land(t)
	w.awaitPass(t)

	// Assert
	if got := mergeStatusesTold(w.h.footer, "ws-c"); !slices.Equal(got, []string{"merge_queued"}) {
		t.Fatalf("ws-c's footer drew %v across the landing's rebase, want it in line throughout", got)
	}
	w.finish(t)
}

func TestAWaitingMergesRebaseShowsItsProgressOnItsStandingInLine(t *testing.T) {
	// Arrange
	w := newWaitingWorld(t, "ws-c")

	// Act
	w.land(t)
	w.awaitPass(t)

	// Assert
	w.h.footer.mu.Lock()
	var shown bool
	for i, facts := range w.h.footer.facts {
		if w.h.footer.told[i] == "ws-c" && facts.State == StateQueued && facts.Line.GetRebasing() != nil {
			shown = true
			if facts.QueuePlace != 2 || facts.QueueWaiting != 2 {
				t.Errorf("the rebase's progress stood at enqueued %d/%d, want the place the queue drew behind ws-b (2/2)", facts.QueuePlace, facts.QueueWaiting)
			}
		}
	}
	w.h.footer.mu.Unlock()
	if !shown {
		t.Fatal("ws-c's footer never showed its rebase's progress on its standing in line")
	}
	w.finish(t)
}

func TestAHandoverCuttingAWaitingMergesRebaseChangesNoStatus(t *testing.T) {
	// Arrange: ws-c's background rebase is parked mid-way when a handover
	// holds the queue, and its command ends once the cut waits for it.
	w := newWaitingWorld(t, "ws-c")
	entered, release := w.git.holdRebase(w.dirs["ws-c"])
	w.land(t)
	receiveWithin(t, entered, "ws-c's background rebase starting")

	w.h.o.onGitStopWait = func() { close(release) }

	// Act: the handover's cut waits for the parked command, which then ends.
	w.h.standing.set(false)
	serves, _ := w.h.o.followStandingOnce(context.Background(), true)
	w.awaitPass(t)
	w.h.standing.set(true)
	w.h.o.followStandingOnce(context.Background(), serves)
	if err := w.h.o.AdoptWorkspace(context.Background(), "ws-c"); err != nil {
		t.Fatalf("taking ws-c's merges back after the handover = %v", err)
	}

	// Assert
	if got := mergeStatusesTold(w.h.footer, "ws-c"); !slices.Equal(got, []string{"merge_queued"}) {
		t.Fatalf("ws-c's footer drew %v across the handover, want it in line throughout", got)
	}
	w.finish(t)
}

func TestAHandoverChangesNoStatusOfTheRunningMerge(t *testing.T) {
	// Arrange: the head holds in its gate.
	c, done, release := headHeldInGate(t)

	// Act: a handover holds the queue and gives it back, and the merge is
	// taken on at its step.
	c.h.standing.set(false)
	serves, _ := c.h.o.followStandingOnce(context.Background(), true)
	<-done
	close(release)
	c.h.standing.set(true)
	c.h.o.followStandingOnce(context.Background(), serves)
	c.promote(t)

	// Assert
	if got := mergeStatusesTold(c.h.footer, theWorkspace); !slices.Equal(got, []string{"merge_queued", "merging", StateMerged}) {
		t.Fatalf("the head's footer drew %v, want it queued, then merging until it landed, with no change across the handover", got)
	}
}

func TestARunningMergeThatGoesBackInLineStillSaysSo(t *testing.T) {
	// Arrange: the head holds in its gate when a handover pauses it.
	c, done, release := headHeldInGate(t)
	c.h.standing.set(false)
	c.h.o.followStandingOnce(context.Background(), true)
	<-done
	defer close(release)

	// Act: its workspace stays here, so the paused merge goes back in line.
	if err := c.h.o.ReturnPausedMerges(context.Background(), theWorkspace); err != nil {
		t.Fatalf("ReturnPausedMerges = %v", err)
	}

	// Assert
	if got := mergeStatusesTold(c.h.footer, theWorkspace); !slices.Equal(got, []string{"merge_queued", "merging", "merge_queued"}) {
		t.Fatalf("the head's footer drew %v, want its return to the line published", got)
	}
}

func TestPublishFacts(t *testing.T) {
	queued := int64(1_700_000_000_000)
	line := rebaseCommandLine("pick abc123 a commit")
	tests := []struct {
		name       string
		background bool
		resolving  bool
		standing   *footer.MergeFacts
		wantState  string
		wantStep   footer.MergeStep
		wantPlace  int
		wantSilent bool
	}{
		{name: "a head's step is published as its own", wantState: StateMerging, wantStep: footer.StepRebasing},
		{name: "a resolving rebase stands out of line and publishes its step", background: true, resolving: true,
			wantState: StateMerging, wantStep: footer.StepRebasing},
		{name: "a waiting member's rebase annotates its standing in line", background: true,
			standing:  &footer.MergeFacts{State: StateQueued, QueuedAt: time.UnixMilli(queued), Step: footer.StepEnqueued, QueuePlace: 2, QueueWaiting: 3},
			wantState: StateQueued, wantStep: footer.StepEnqueued, wantPlace: 2},
		{name: "a waiting member with no standing drawn publishes nothing", background: true, wantSilent: true},
		{name: "a waiting member whose standing is not in line publishes nothing", background: true,
			standing: &footer.MergeFacts{State: StateFailed}, wantSilent: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			r := steppedRun(h)
			r.queuedMS, r.background, r.resolving = queued, tt.background, tt.resolving
			if tt.standing != nil {
				h.o.publish(h.repoKey(), theWorkspace, *tt.standing)
			}
			before := len(h.footer.facts)

			// Act
			r.setStep(context.Background(), footer.StepRebasing, func(f *footer.MergeFacts) { f.Line = line })

			// Assert
			h.footer.mu.Lock()
			told := h.footer.facts[before:]
			h.footer.mu.Unlock()
			if tt.wantSilent {
				if len(told) != 0 {
					t.Fatalf("published %+v, want nothing", told)
				}
				if !loggedLike(h, logLike{level: "error", op: "daemon.merge.rebase_waiting", text: "has no standing in line drawn",
					context: map[string]string{"workspace": string(theWorkspace), "repo": string(h.repoKey()), "step": string(footer.StepRebasing)}}) {
					t.Fatalf("records = %+v, want the missing standing at ERROR with its context", h.logs.Records())
				}
				return
			}
			if len(told) != 1 {
				t.Fatalf("published %d facts, want one", len(told))
			}
			got := told[0]
			if got.State != tt.wantState || got.Step != tt.wantStep || got.QueuePlace != tt.wantPlace || got.Line != line {
				t.Fatalf("published %+v, want state %s at step %s, place %d, with the rebase's line", got, tt.wantState, tt.wantStep, tt.wantPlace)
			}
			if r.currentStep() != footer.StepRebasing {
				t.Fatalf("the run stands at %s, want its own step kept as rebasing", r.currentStep())
			}
		})
	}
}

func TestInLine(t *testing.T) {
	tests := []struct {
		name                  string
		background, resolving bool
		want                  bool
	}{
		{name: "a head runs out of line", want: false},
		{name: "a waiting member's rebase stays in line", background: true, want: true},
		{name: "the resolving-conflicts slot's rebase stands out of line", background: true, resolving: true, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			r := &run{background: tt.background, resolving: tt.resolving}

			// Act
			got := r.inLine()

			// Assert
			if got != tt.want {
				t.Fatalf("inLine() = %v, want %v", got, tt.want)
			}
		})
	}
}
