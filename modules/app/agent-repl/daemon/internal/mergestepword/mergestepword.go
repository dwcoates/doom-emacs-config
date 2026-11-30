// Package mergestepword is THE ONE TABLE of the words a merge step is drawn
// in. The merge bubble's tab labels (internal/merge) and a child's status
// word in its parent's footer children panel (internal/children) both read
// it, so the two surfaces can never draw one step in different words (owner
// ruling, 2026-11-27).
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

// shorts are the one-word forms of the table's multi-word words, as the
// footer's child row draws them (owner request, 2026-11-30).
var shorts = map[string]string{
	"pre-deploy":          "predeploy",
	"post-deploy":         "postdeploy",
	"resolving conflicts": "conflicts",
	"fixing tests":        "fixing",
}

// Short is WORD, a word of the table, as one word; a word already one is
// returned as it is.
func Short(word string) string {
	if short, ok := shorts[word]; ok {
		return short
	}
	return word
}
