package wsm

import (
	"cmp"
	"context"
	"database/sql"
	"errors"
	"fmt"
	"slices"
	"time"

	"agent-repld/internal/dlog"
	"agent-repld/internal/sqlrows"
)

// This file is EVERY LANDING ONTO A REPOSITORY'S MAIN BRANCH, one row each,
// written at landing time and naming the path the landing took, so "how many
// merged through the queue" and "what landed otherwise" are reads of what the
// daemon recorded, never reconstructions from commit messages
// (agentrepl.v1.ListMergeLandings; owner request, 2026-11-20: master's
// first-parent history had to be counted by hand, and the queue-bypass
// landings were told apart only by their paired changelog commits).
//
// THE ROW OUTLIVES EVERYTHING ELSE ABOUT THE MERGE: the queue row, the
// undeployed landing (undeployedlandings.go) and the merge workspace all go
// when the merge ends, so none of them can answer for a past window.
//
// ONE ROW PER (repository, head). A landing reported twice (the deploy
// lead's direct landing is recorded by the daemon's finish and reported
// by land-direct.sh it runs) keeps the first row, so a repeated report never
// counts twice.

// mergeLandingsDDL is the layout-183 addition: merge_landings, and
// merge_landings_recording, the one instant recording began, stamped by the
// statement that creates it, so a window reaching back before it is told
// apart from one in which nothing landed. IT IS ADDITIVE: two new tables the
// previous build never names.
//
// The fresh-file schema appends this same text (schema.go), so a migrated file
// and a created one cannot differ.
const mergeLandingsDDL = `
CREATE TABLE merge_landings (
  repo_key       TEXT NOT NULL,
  head           TEXT NOT NULL,
  path           TEXT NOT NULL,
  branch         TEXT NOT NULL,
  workspace_id   TEXT NOT NULL DEFAULT '',
  workspace_name TEXT NOT NULL DEFAULT '',
  landed_at      INTEGER NOT NULL,
  PRIMARY KEY (repo_key, head)
);
CREATE INDEX merge_landings_by_time ON merge_landings(repo_key, landed_at);

CREATE TABLE merge_landings_recording (
  id       INTEGER PRIMARY KEY CHECK (id = 1),
  began_at INTEGER NOT NULL
);
INSERT INTO merge_landings_recording (id, began_at)
  VALUES (1, CAST((julianday('now') - 2440587.5) * 86400000000000 AS INTEGER));
`

// mergeLandingsDurationVersionDDL is the layout-226 addition: how long a
// queue landing took from its enqueue to its landing (duration, ns) and the
// version tag it created, so the merge queue summary
// (agentrepl.v1.GetMergeQueueSummary) tells each recent landing's version and
// duration from what the daemon recorded. Both are NULL for a landing recorded
// before this layout and for any landing that is not the queue's or moved no
// version. IT IS ADDITIVE: the previous build names neither column. The
// fresh-file schema appends this same text (schema.go).
const mergeLandingsDurationVersionDDL = `
ALTER TABLE merge_landings ADD COLUMN duration INTEGER;
ALTER TABLE merge_landings ADD COLUMN version TEXT;
`

// mergeLandingsJudgedDDL is the layout-260 addition: when a landing's deploy
// verdict was told to its workspace (judged_at, ns), NULL while it has not
// been. A released deploy check tells its verdict to the unjudged landings at
// or before its deploy and marks them in the same statement
// (TakeUnjudgedMergeLandings), so a verdict is told to each landing ONCE
// (2026-12-14: every released check re-told its verdict to every landing ever
// recorded, and the records of the purged ones among them failed to read, 902
// times in two releases). Every landing recorded before this layout was told
// its verdict by the releases since, so the backfill marks them all. IT IS
// ADDITIVE: the previous build never names the column. The fresh-file schema
// appends this same text (schema.go).
const mergeLandingsJudgedDDL = `
ALTER TABLE merge_landings ADD COLUMN judged_at INTEGER;
UPDATE merge_landings SET judged_at = landed_at;
`

// nullableDuration stores an unrecorded (zero) duration as NULL.
func nullableDuration(d time.Duration) any {
	if d == 0 {
		return nil
	}
	return int64(d)
}

// LandingPath is the way a landing reached the main branch.
type LandingPath string

// The landing paths.
const (
	// LandingThroughQueue is a merge the repository's merge queue ran and
	// landed: a workspace's finish, a one-shot's, an async merge.
	LandingThroughQueue LandingPath = "queue"
	// LandingQueueBypass is land-direct.sh run by the workspace holding the
	// repository's queue bypass mode.
	LandingQueueBypass LandingPath = "queue_bypass"
	// LandingMergeQueueLead is the merge queue lead's own fix, landed directly
	// by the daemon's remediation finish.
	LandingMergeQueueLead LandingPath = "deploy_mediator"
	// LandingDirect is land-direct.sh run by a caller holding neither role.
	LandingDirect LandingPath = "direct"
)

// LandingPaths is every landing path, the queue's first.
var LandingPaths = []LandingPath{LandingThroughQueue, LandingQueueBypass, LandingMergeQueueLead, LandingDirect}

// valid reports whether p is one of LandingPaths.
func (p LandingPath) valid() bool {
	return slices.Contains(LandingPaths, p)
}

// MergeLanding is one landing onto a repository's main branch.
type MergeLanding struct {
	// Repo is the queue key of the repository landed on.
	Repo RepoKey
	// Head is the main branch's commit once the landing was done.
	Head string
	// Path is the way it landed.
	Path LandingPath
	// Branch is the branch that landed.
	Branch string
	// Workspace and WorkspaceName are the workspace whose landing it was,
	// both empty for a direct landing no workspace asked for.
	Workspace     WorkspaceID
	WorkspaceName string
	// LandedAt is when it landed.
	LandedAt time.Time
	// Duration is how long the merge took from its enqueue to its landing;
	// zero when not recorded (a landing before layout 226, or one the queue
	// did not make).
	Duration time.Duration
	// Version is the version tag the landing created, "" when it moved none
	// or was recorded before layout 226.
	Version string
	// JudgedAt is when the landing's deploy verdict was told to its
	// workspace; zero while it has not been (TakeUnjudgedMergeLandings).
	JudgedAt time.Time
}

// mergeLandingColumns are the columns scanLandingRows reads, in its order.
const mergeLandingColumns = `head, path, branch, workspace_id, workspace_name, landed_at, COALESCE(duration, 0), COALESCE(version, ''), COALESCE(judged_at, 0)`

// scanLandingRows decodes every row of ROWS, each selected as
// mergeLandingColumns, as REPO's landing.
func scanLandingRows(rows *sql.Rows, repo RepoKey) ([]MergeLanding, error) {
	var out []MergeLanding
	for rows.Next() {
		l := MergeLanding{Repo: repo}
		var path string
		var at, duration, judged int64
		if err := rows.Scan(&l.Head, &path, &l.Branch, &l.Workspace, &l.WorkspaceName, &at, &duration, &l.Version, &judged); err != nil {
			return nil, err
		}
		l.Path, l.LandedAt, l.Duration = LandingPath(path), sqlrows.FromNanos(at), time.Duration(duration)
		if judged != 0 {
			l.JudgedAt = sqlrows.FromNanos(judged)
		}
		if !l.Path.valid() {
			return nil, &DecodeError{Table: "merge_landings", Row: l.Head, Field: "path", Err: fmt.Errorf("unknown landing path %q", path)}
		}
		out = append(out, l)
	}
	return out, rows.Err()
}

// ErrIncompleteLanding refuses a landing record missing what names it.
var ErrIncompleteLanding = errors.New("wsm: a landing names its repository, head, path, branch and instant")

// RecordMergeLanding records LANDING, answering whether it was new: a second
// record of the same repository and head keeps the first. A record missing
// its repository, head, branch or instant, or naming no known path, is
// refused with ErrIncompleteLanding and writes nothing.
func (s *store) RecordMergeLanding(ctx context.Context, landing MergeLanding) (bool, error) {
	const op = "daemon.wsm.record_merge_landing"
	fields := dlog.Context{
		"repo": string(landing.Repo), "head": landing.Head, "path": string(landing.Path), "branch": landing.Branch,
		"workspace": string(landing.Workspace), "landed_at": landing.LandedAt}
	if landing.Repo == "" || landing.Head == "" || landing.Branch == "" || landing.LandedAt.IsZero() || !landing.Path.valid() {
		s.log.Error(op, "refused an incomplete landing record", withError(fields, ErrIncompleteLanding))
		return false, ErrIncompleteLanding
	}
	repo, err := s.normalizedRepoKey(op, landing.Repo, fields)
	if err != nil {
		return false, err
	}
	added := false
	err = s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx,
			`INSERT INTO merge_landings (repo_key, head, path, branch, workspace_id, workspace_name, landed_at, duration, version)
			 VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?) ON CONFLICT(repo_key, head) DO NOTHING`,
			string(repo), landing.Head, string(landing.Path), landing.Branch, string(landing.Workspace), landing.WorkspaceName, sqlrows.Nanos(landing.LandedAt),
			nullableDuration(landing.Duration), nullableText(landing.Version))
		if err != nil {
			return err
		}
		added, err = sqlrows.TouchedRow(res)
		return err
	})
	return added, err
}

// MergeLandingsIn answers REPO's landings with since <= landed_at <= until,
// oldest first, and the instant recording began.
func (s *store) MergeLandingsIn(ctx context.Context, repo RepoKey, since, until time.Time) ([]MergeLanding, time.Time, error) {
	const op = "daemon.wsm.merge_landings_in"
	fields := dlog.Context{"repo": string(repo), "since": since, "until": until}
	if until.Before(since) {
		err := fmt.Errorf("wsm: a landing window ends (%s) before it starts (%s)", until, since)
		s.log.Error(op, "refused a reversed landing window", withError(fields, err))
		return nil, time.Time{}, err
	}
	repo, err := s.normalizedRepoKey(op, repo, fields)
	if err != nil {
		return nil, time.Time{}, err
	}
	var (
		out   []MergeLanding
		began int64
	)
	err = s.read(ctx, op, fields, func(ctx context.Context) error {
		if err := s.q(ctx).QueryRowContext(ctx, `SELECT began_at FROM merge_landings_recording WHERE id = 1`).Scan(&began); err != nil {
			return fmt.Errorf("wsm: read when landings began to be recorded: %w", err)
		}
		rows, err := s.q(ctx).QueryContext(ctx,
			`SELECT `+mergeLandingColumns+` FROM merge_landings
			 WHERE repo_key = ? AND landed_at >= ? AND landed_at <= ? ORDER BY landed_at, head`,
			string(repo), sqlrows.Nanos(since), sqlrows.Nanos(until))
		if err != nil {
			return err
		}
		defer rows.Close()
		out, err = scanLandingRows(rows, repo)
		return err
	})
	if err != nil {
		return nil, time.Time{}, err
	}
	return out, sqlrows.FromNanos(began), nil
}

// TakeUnjudgedMergeLandings marks every landing of REPO at or before UNTIL
// whose deploy verdict has not been told as told AT, and answers them, oldest
// first: the landings a released deploy check tells its verdict to. A second
// take answers none of them, so a verdict is told to each landing once.
func (s *store) TakeUnjudgedMergeLandings(ctx context.Context, repo RepoKey, until, at time.Time) ([]MergeLanding, error) {
	const op = "daemon.wsm.take_unjudged_merge_landings"
	fields := dlog.Context{"repo": string(repo), "until": until, "at": at}
	repo, err := s.normalizedRepoKey(op, repo, fields)
	if err != nil {
		return nil, err
	}
	var out []MergeLanding
	err = s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		out = nil
		rows, err := tx.QueryContext(ctx,
			`UPDATE merge_landings SET judged_at = ?
			 WHERE repo_key = ? AND judged_at IS NULL AND landed_at <= ?
			 RETURNING `+mergeLandingColumns,
			sqlrows.Nanos(at), string(repo), sqlrows.Nanos(until))
		if err != nil {
			return err
		}
		defer rows.Close()
		out, err = scanLandingRows(rows, repo)
		return err
	})
	if err != nil {
		return nil, err
	}
	slices.SortFunc(out, func(a, b MergeLanding) int {
		if c := a.LandedAt.Compare(b.LandedAt); c != 0 {
			return c
		}
		return cmp.Compare(a.Head, b.Head)
	})
	return out, nil
}

// UnjudgedLandingOf reports whether workspace WS has a landing on REPO whose
// deploy verdict has not been told: a landing still awaiting its deploy check.
func (s *store) UnjudgedLandingOf(ctx context.Context, repo RepoKey, ws WorkspaceID) (bool, error) {
	const op = "daemon.wsm.unjudged_landing_of"
	fields := dlog.Context{"repo": string(repo), "workspace": string(ws)}
	repo, err := s.normalizedRepoKey(op, repo, fields)
	if err != nil {
		return false, err
	}
	var awaits bool
	err = s.read(ctx, op, fields, func(ctx context.Context) error {
		return s.q(ctx).QueryRowContext(ctx,
			`SELECT EXISTS (SELECT 1 FROM merge_landings WHERE repo_key = ? AND workspace_id = ? AND judged_at IS NULL)`,
			string(repo), string(ws)).Scan(&awaits)
	})
	return awaits, err
}
