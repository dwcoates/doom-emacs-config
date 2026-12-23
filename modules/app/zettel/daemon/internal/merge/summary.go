package merge

import (
	"context"
	"fmt"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/semver"
	"zettel/daemon/internal/wsm"
)

// The facts the merge queue summary (zettel.v1.GetMergeQueueSummary) is
// composed from, beyond what the queue's status already answers: the pause's
// record, the deploy hold, each merge's place marks, and the active merge's
// repairs and version. Everything is read in one pass per queue, and the text
// itself is composed in queuesummary, the one place that writes it.

// SummaryEntry is one merge of a queue as the summary tells it.
type SummaryEntry struct {
	// Member is the merge as the queue's status lists it.
	Member QueueMember
	// Out reports a merge out of line for a repair.
	Out bool
	// EnqueuedAt is when it joined the queue.
	EnqueuedAt time.Time
	// ColdGated reports that its workspace stands at its cold gate.
	ColdGated bool
	// WaitsOnName is the merge it is placed behind, "" while it waits on none
	// that still stands.
	WaitsOnName string
	// ActiveSince is when its active stretch began, zero while it waits.
	ActiveSince time.Time
	// Version is how it moves the version once it lands, nil when it moves
	// none.
	Version *wsm.VersionIncrement
}

// SummaryActive is what the summary tells of the merge running now.
type SummaryActive struct {
	SummaryEntry
	// FixAttempts and ConflictAttempts are the repair rounds so far.
	FixAttempts      int
	ConflictAttempts int
	// FailingSuites and ConflictFiles are what the repairs were for.
	FailingSuites []string
	ConflictFiles []string
	// NextVersion is the tag the merge will create, "" when it moves none or
	// the repository's tags could not be read (VersionErr says which).
	NextVersion string
	// VersionErr is why NextVersion could not be told, nil otherwise.
	VersionErr error
}

// SummaryFacts is one repository's queue as the summary needs it.
type SummaryFacts struct {
	// Status is the queue as GetMergeQueueStatus answers it.
	Status QueueStatus
	// Pause is the standing pause, nil while the queue is not paused.
	Pause *wsm.MergeQueuePause
	// DeployHold is the repository's deploy hold.
	DeployHold wsm.DeployHold
	// Entries are the merges in line then out of line, each as its status
	// lists it.
	Entries []SummaryEntry
	// Active is the merge running now, nil when none runs.
	Active *SummaryActive
}

// Summary implements Orchestrator: each scoped repository's SummaryFacts.
func (o *orchestrator) Summary(ctx context.Context, scope *RepositoryScope) ([]SummaryFacts, error) {
	const op = "daemon.merge.summary"
	statuses, err := o.Status(ctx, scope)
	if err != nil {
		return nil, err
	}
	out := make([]SummaryFacts, 0, len(statuses))
	for _, status := range statuses {
		facts, err := o.summaryOf(ctx, status)
		if err != nil {
			o.deps.Log.Global().Error(op, "could not read the facts of a repository's merge queue summary", dlog.WithCause(dlog.Context{"repository": string(status.Repository.ID)}, err))
			return nil, fmt.Errorf("merge: reading the summary facts of %s: %w", status.Repository.ID, err)
		}
		out = append(out, facts)
	}
	return out, nil
}

// summaryOf reads one queue's SummaryFacts, STATUS being its status now.
func (o *orchestrator) summaryOf(ctx context.Context, status QueueStatus) (SummaryFacts, error) {
	key := status.Queue.Repo
	facts := SummaryFacts{Status: status}
	var err error
	if facts.Pause, err = o.deps.DB.MergeQueuePause(ctx, key); err != nil {
		return facts, fmt.Errorf("reading the queue's pause: %w", err)
	}
	if facts.DeployHold, err = o.deps.DB.DeployHoldOf(ctx, key); err != nil {
		return facts, fmt.Errorf("reading the deploy hold: %w", err)
	}
	stored, err := o.deps.DB.MergeQueue(ctx, key)
	if err != nil {
		return facts, fmt.Errorf("reading the queue's entries: %w", err)
	}
	byWorkspace := make(map[ids.WorkspaceID]wsm.MergeQueueEntry, len(stored))
	for _, entry := range stored {
		byWorkspace[entry.Workspace] = entry
	}
	add := func(member QueueMember, out bool) SummaryEntry {
		entry := byWorkspace[member.Workspace]
		e := SummaryEntry{Member: member, Out: out, EnqueuedAt: entry.EnqueuedAt, ColdGated: entry.ColdGated, Version: entry.Source.Version}
		if entry.HeldBehind() {
			e.WaitsOnName = entry.WaitsOnName
		}
		if entry.Clock.Phase == wsm.MergeClockActive {
			e.ActiveSince = entry.Clock.Since
		}
		facts.Entries = append(facts.Entries, e)
		return e
	}
	for _, member := range status.Queue.Members {
		e := add(member, false)
		if member.Started && member.Step != "" && facts.Active == nil {
			active, err := o.summaryActive(ctx, status.Repository, e)
			if err != nil {
				return facts, err
			}
			facts.Active = active
		}
	}
	for _, member := range status.Queue.Remediating {
		add(member, true)
	}
	return facts, nil
}

// summaryActive reads the repairs and the version of the merge running in
// ENTRY. A version that cannot be told is the answer's own fact (VersionErr),
// logged at ERROR, and never fails the summary.
func (o *orchestrator) summaryActive(ctx context.Context, repository wsm.Repository, entry SummaryEntry) (*SummaryActive, error) {
	const op = "daemon.merge.summary_active"
	active := &SummaryActive{SummaryEntry: entry}
	stored, found, err := o.deps.DB.MergeProgressOf(ctx, entry.Member.Workspace)
	if err != nil {
		return nil, fmt.Errorf("reading the progress of %s: %w", entry.Member.Name, err)
	}
	if found {
		doc, err := decodeProgress(stored)
		if err != nil {
			return nil, err
		}
		active.FixAttempts, active.ConflictAttempts = doc.FixAttempt, doc.ConflictAttempts
		active.FailingSuites, active.ConflictFiles = doc.FailingSuites, doc.ConflictFiles
	}
	if entry.Version == nil {
		return active, nil
	}
	reachable, err := o.deps.Git.TagsMerged(ctx, repository.Dir, repository.DefaultBranch)
	if err != nil {
		active.VersionErr = err
		o.deps.Log.Global().Error(op, "could not read the version tags the active merge's version counts from", dlog.WithCause(dlog.Context{
			"repository": string(repository.ID), "workspace": string(entry.Member.Workspace), "dir": repository.Dir, "branch": repository.DefaultBranch}, err))
		return active, nil
	}
	previous, ok := semver.Highest(reachable)
	if !ok {
		active.VersionErr = fmt.Errorf("no version tag is reachable from %s", repository.DefaultBranch)
		o.deps.Log.Global().Error(op, "no version tag is reachable, so the active merge's version cannot be told", dlog.Context{
			"repository": string(repository.ID), "workspace": string(entry.Member.Workspace), "dir": repository.Dir, "branch": repository.DefaultBranch})
		return active, nil
	}
	active.NextVersion = previous.Next(entry.Version.Part).String()
	return active, nil
}
