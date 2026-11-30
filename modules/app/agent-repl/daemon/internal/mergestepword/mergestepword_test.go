package mergestepword

import (
	"strings"
	"testing"

	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/resolve/footer"
)

func TestOfIsTheOwnersWordForEachStep(t *testing.T) {
	tests := []struct {
		step footer.MergeStep
		want string
	}{
		{footer.StepAwaitingFree, "waiting"},
		{footer.StepFinishing, "finishing"},
		{footer.StepEnqueued, "waiting"},
		{footer.StepPreDeploy, "pre-deploy"},
		{footer.StepRebasing, "rebasing"},
		{footer.StepConflictResolution, "resolving conflicts"},
		{footer.StepTesting, "testing"},
		{footer.StepFixing, "fixing tests"},
		{footer.StepCommitting, "committing"},
		{footer.StepDeploying, "deploying"},
		{footer.StepPostDeploy, "post-deploy"},
		{footer.StepAwaitingTurn, "waiting"},
		{footer.StepGithubMergeQueue, "waiting"},
		{footer.StepTestingFix, "testing"},
		{footer.StepDeployingFix, "deploying"},
	}
	for _, tt := range tests {
		t.Run(string(tt.step), func(t *testing.T) {
			// Act
			got := Of(tt.step)

			// Assert
			if got != tt.want {
				t.Fatalf("Of(%s) = %q, want %q", tt.step, got, tt.want)
			}
		})
	}
}

// TestEveryFooterMergeStepHasAWord walks frontend.v1.FooterStatusMerging's
// substatus arms, which footer.MergeStep spells, so a step added to the
// footer without a word fails here rather than panicking in a drawing.
func TestEveryFooterMergeStepHasAWord(t *testing.T) {
	oneof := (&frontendv1.FooterStatusMerging{}).ProtoReflect().Descriptor().Oneofs().ByName("substatus")
	for i := 0; i < oneof.Fields().Len(); i++ {
		name := string(oneof.Fields().Get(i).Name())
		if name == "waiting_on_user" {
			// No step: the merge's own turn waiting on an ask, drawn over
			// whatever step it stands on.
			continue
		}
		t.Run(name, func(t *testing.T) {
			// Act
			_, ok := words[footer.MergeStep(name)]

			// Assert
			if !ok {
				t.Fatalf("merge step %q has no word", name)
			}
		})
	}
}

func TestOfPanicsOnAStepOutsideTheTable(t *testing.T) {
	// Arrange
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("Of did not panic on an unknown step")
		}
	}()

	// Act
	Of("no_such_step")
}

func TestShortReducesEveryMultiWordWordOfTheTableToOne(t *testing.T) {
	for step, word := range words {
		t.Run(word, func(t *testing.T) {
			// Act
			got := Short(Of(step))

			// Assert
			if strings.ContainsAny(got, " -") {
				t.Fatalf("Short(%q) = %q, want one word", word, got)
			}
		})
	}
}
