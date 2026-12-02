// Package mergestepword is THE ONE TABLE of the words a merge step is drawn
// in. The merge bubble's tab labels (internal/merge) read it, so a step is
// drawn in one word (owner ruling, 2026-11-27; a child's footer row no longer
// draws a status word, owner request, 2026-12-02).
package mergestepword

import (
	"agent-repld/internal/resolve/footer"
)

// words is every merge step's drawn word. A merge that has not started,
// whether it waits in line, for its workspace to fall free, for the deploys
// ahead or in its GitHub merge queue, is waiting its turn.
var words = map[footer.MergeStep]string{
	footer.StepAwaitingFree:       "waiting",
	footer.StepFinishing:          "finishing",
	footer.StepEnqueued:           "waiting",
	footer.StepPreDeploy:          "pre-deploy",
	footer.StepRebasing:           "rebasing",
	footer.StepConflictResolution: "resolving conflicts",
	footer.StepTesting:            "testing",
	footer.StepFixing:             "fixing tests",
	footer.StepCommitting:         "committing",
	footer.StepDeploying:          "deploying",
	footer.StepPostDeploy:         "post-deploy",
	footer.StepAwaitingTurn:       "waiting",
	footer.StepGithubMergeQueue:   "waiting",
	footer.StepTestingFix:         "testing",
	footer.StepDeployingFix:       "deploying",
}

// Of is STEP's drawn word. Every step a merge stands on is in the table, so
// a step outside it is a bug, and panics.
func Of(step footer.MergeStep) string {
	word, ok := words[step]
	if !ok {
		panic("mergestepword: no word for merge step " + string(step))
	}
	return word
}
