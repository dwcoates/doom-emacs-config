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

// queueWords is the ONE WORD each step a merge at active work stands on is
// drawn in on its row in the merge queue's space (frontend.v1.RosterRowQueueWord,
// owner ruling A9: always one word), and how far along the merge's steps it
// stands: the queue draws the member furthest along highest (ruling A15).
// A merge in a GitHub merge queue never stands in agent-repl's queue, so its
// step has no queue word.
var queueWords = map[footer.MergeStep]QueueWord{
	footer.StepAwaitingFree:       {Text: "finishing", Progress: 1},
	footer.StepFinishing:          {Text: "finishing", Progress: 1},
	footer.StepEnqueued:           {Text: "rebasing", Progress: 2},
	footer.StepRebasing:           {Text: "rebasing", Progress: 2},
	footer.StepConflictResolution: {Text: "fixing", Progress: 2},
	footer.StepPreDeploy:          {Text: "building", Progress: 3},
	footer.StepTesting:            {Text: "testing", Progress: 4},
	footer.StepTestingFix:         {Text: "testing", Progress: 4},
	footer.StepFixing:             {Text: "fixing", Progress: 4},
	footer.StepCommitting:         {Text: "committing", Progress: 5},
	footer.StepAwaitingTurn:       {Text: "deploying", Progress: 6},
	footer.StepDeploying:          {Text: "deploying", Progress: 6},
	footer.StepDeployingFix:       {Text: "deploying", Progress: 6},
	footer.StepPostDeploy:         {Text: "deploying", Progress: 6},
}

// QueueWord is a merge queue member's word and how far along its steps it
// stands.
type QueueWord struct {
	// Text is the word, one word, lower case.
	Text string
	// Progress orders the members at active work: higher is further along.
	Progress int
}

// QueueWordOf is STEP's word in the merge queue's space. A step a merge in
// agent-repl's queue never stands on is a bug, and panics.
func QueueWordOf(step footer.MergeStep) QueueWord {
	word, ok := queueWords[step]
	if !ok {
		panic("mergestepword: no queue word for merge step " + string(step))
	}
	return word
}
