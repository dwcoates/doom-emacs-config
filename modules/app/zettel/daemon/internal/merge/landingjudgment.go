package merge

import (
	"context"
	"fmt"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// This file is THE VERDICT ON A LANDING'S DEPLOY, told to whoever waits for
// it. A landing in a repository whose deploys the merge queue lead checks is
// not done when it lands: its deploy may be held and remediated. A parent's
// one update about its one-shot child's landing therefore waits for the
// check's release, which is the one place the verdict is known
// (releaseCheck), and is told from there, never by a poll or a delay.
//
// THE LANDINGS A VERDICT COVERS are taken from the landings' own durable
// record (wsm merge_landings): every landing recorded at or before the
// released check's deploy whose verdict was not told yet, marked told as they
// are taken (TakeUnjudgedMergeLandings), so each landing hears one verdict
// (2026-12-14: every release re-told every landing ever recorded, and the
// purged ones among them failed to read, 902 times in two releases). A take
// that failed marks nothing and tells no one, so the next verdict covers them.

const opJudgment = "daemon.merge.judgment"

// DeployJudgment is a deploy check's verdict on the landings it covers.
type DeployJudgment struct {
	// Repo is the checked repository's queue key.
	Repo wsm.RepoKey
	// Landed are the workspaces whose landings the released check covers.
	Landed []ids.WorkspaceID
	// Approved reports that the deploy was approved: by the lead, by
	// changing nothing, by a quiet window, or by the repository checking its
	// deploys no more. False is a check released as escalated: the deploy was
	// never approved.
	Approved bool
	// Outcome is how the check ended (DeployCheck*).
	Outcome string
}

// DeployJudgments is told each verdict. DeployJudged must not block.
type DeployJudgments interface {
	DeployJudged(j DeployJudgment)
}

// approvedOutcome reports whether a check that ended OUTCOME approved its
// deploy. An outcome that releases a check and is none of these is a broken
// invariant.
func approvedOutcome(outcome string) bool {
	switch outcome {
	case DeployCheckApproved, DeployCheckUnchanged, DeployCheckQuiet, DeployCheckUnchecked:
		return true
	case DeployCheckEscalated:
		return false
	}
	panic(fmt.Sprintf("merge: a check released as %q, which is no verdict on its deploy", outcome))
}

// judgeLandings tells the verdict of the check M of REPO, released as OUTCOME,
// to every workspace whose landing it covers. A failed read is recorded at
// ERROR, and no one is told: their updates stay unspent for the next verdict.
func (o *orchestrator) judgeLandings(ctx context.Context, repo wsm.RepoKey, m wsm.DeployCheck, outcome string) {
	approved := approvedOutcome(outcome)
	fields := dlog.Context{"repo": string(repo), "outcome": outcome, "owed_at": m.OwedAt.UTC().Format(time.RFC3339Nano)}
	landings, err := o.deps.DB.TakeUnjudgedMergeLandings(ctx, repo, m.OwedAt, o.deps.Now())
	if err != nil {
		o.deps.Log.Global().Error(opJudgment, "could not take the landings the released check covers; their parents are not told its verdict, and the next verdict covers them", dlog.WithCause(fields, err))
		return
	}
	seen := map[ids.WorkspaceID]bool{}
	var landed []ids.WorkspaceID
	for _, landing := range landings {
		if landing.Workspace == "" || seen[landing.Workspace] {
			continue
		}
		seen[landing.Workspace] = true
		landed = append(landed, landing.Workspace)
	}
	if len(landed) == 0 {
		return
	}
	o.deps.Log.Global().Info(opJudgment, "told the verdict of the released check to the landings it covers", withField(fields, "landed", len(landed)))
	o.deps.Judgments.DeployJudged(DeployJudgment{Repo: repo, Landed: landed, Approved: approved, Outcome: outcome})
}

// LandingAwaitsJudgment implements Orchestrator.
func (o *orchestrator) LandingAwaitsJudgment(ctx context.Context, ws ids.WorkspaceID) (bool, error) {
	const what = "whether a landing awaits its deploy's verdict"
	fields := dlog.Context{"workspace": string(ws)}
	record, err := o.deps.DB.Workspace(ctx, ws)
	if err != nil {
		return false, fmt.Errorf("merge: reading %s's workspace to find %s: %w", ws, what, err)
	}
	queues, err := o.registeredQueues(ctx, opJudgment)
	if err != nil {
		return false, fmt.Errorf("merge: listing the queues to find %s of %s: %w", what, ws, err)
	}
	for _, queue := range queues {
		if queue.repository.ID != record.Repo {
			continue
		}
		key := queue.key
		_, checked, err := o.checkedQueueOf(ctx, key)
		if err != nil || !checked {
			return false, err
		}
		awaits, err := o.deps.DB.UnjudgedLandingOf(ctx, key, ws)
		if err != nil {
			return false, err
		}
		if awaits {
			o.deps.Log.Global().Info(opJudgment, "a landing awaits its deploy's verdict", fields)
		}
		return awaits, nil
	}
	return false, fmt.Errorf("merge: %s's repository %s is not registered", ws, record.Repo)
}
