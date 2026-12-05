package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"sort"
	"strings"
	"time"

	"agent-repld/internal/dlog"
	"agent-repld/internal/semver"
	"agent-repld/internal/sqlrows"
)

// remediationFinishesDDL is the layout-139 addition: the FINISH of a deploy
// remediation workspace (agentrepl.v1.FinishWorkspaceSuccess
// .landing_directly), one row per workspace finishing. The daemon runs the
// full gate on its branch, lands it directly on the main branch, and deploys,
// and each step is recorded here BEFORE it starts: the deploy restarts the
// daemon, so the one that serves after it reads where the finish stood.
//
// The chain's last dispatch instant rides the owed deploy check with its roles
// (DeployCheck.LastDispatchedAt), so each remediation is measured from it.
//
// IT IS ADDITIVE: the build before it neither reads nor writes the table or
// the column.
const remediationFinishesDDL = `
ALTER TABLE merge_queue_repos ADD COLUMN mediation_dispatched_at INTEGER;
CREATE TABLE deploy_remediation_finishes (
  workspace_id   TEXT PRIMARY KEY,
  repo_key       TEXT NOT NULL,
  step           TEXT NOT NULL,
  step_at        INTEGER NOT NULL,
  gate_rounds    INTEGER NOT NULL DEFAULT 0,
  version_part   TEXT NOT NULL DEFAULT '',
  changelog_line TEXT NOT NULL DEFAULT '',
  started_at     INTEGER NOT NULL,
  landed_head    TEXT NOT NULL DEFAULT '',
  landed_paths   TEXT NOT NULL DEFAULT ''
);
`

// RemediationStep is where a remediation workspace's finish stands.
type RemediationStep string

const (
	// RemediationGating: the full gate runs on the workspace's branch,
	// rebased onto the main branch.
	RemediationGating RemediationStep = "gating"
	// RemediationFixing: the gate failed and the workspace was resumed with
	// the failures; its next finish gates again.
	RemediationFixing RemediationStep = "fixing"
	// RemediationLanding: the gate passed and the branch is landing directly
	// on the main branch.
	RemediationLanding RemediationStep = "landing"
	// RemediationDeploying: the branch landed and the deploy is starting; the
	// deploy owes the chain's next check.
	RemediationDeploying RemediationStep = "deploying"
	// RemediationDeployed: the deploy began and owes the chain's next check.
	// The row stays until the chain ends, so the intake's brief names what
	// the chain's fixes landed; a restored workspace's next finish gates
	// again from it.
	RemediationDeployed RemediationStep = "deployed"
)

// valid reports whether the step is one of the four.
func (s RemediationStep) valid() bool {
	switch s {
	case RemediationGating, RemediationFixing, RemediationLanding, RemediationDeploying, RemediationDeployed:
		return true
	}
	return false
}

// RemediationFinish is one remediation workspace's finish.
type RemediationFinish struct {
	// Workspace is the remediation workspace finishing.
	Workspace WorkspaceID
	// Repo is the queue whose check the remediation answers.
	Repo RepoKey
	// Step is where the finish stands, and StepAt when it got there.
	Step   RemediationStep
	StepAt time.Time
	// GateRounds counts the gates that failed and resumed the workspace.
	GateRounds int
	// Version is how the landing moves the repository's version, nil when
	// the repository versions nothing.
	Version *VersionIncrement
	// StartedAt is the first finish's instant.
	StartedAt time.Time
	// LandedHead is the main branch's head the last landing made, empty
	// before one; LandedPaths every path the workspace's landings changed.
	LandedHead string
	// GatedHead is the commit the finish's full gate passed on, which its
	// landing lands without running the suite again (bin/land-direct.sh
	// --gated-at); empty until a gate passes.
	GatedHead   string
	LandedPaths []string
	// ServesEscalation is whether the finish settles an escalated check:
	// it outlives its chain until its own deploy. A finish of a fix
	// dispatched for a check is its chain's, kept until the chain ends, so
	// the next check's brief names what it landed. It is the check's at the
	// finish's start, never its workspace's: the merge queue lead does both.
	ServesEscalation bool
	// Covered is whether a deploy committed over the finish's landing while
	// it deploys (CoverDeployingLandings): only that deploy's check takes the
	// finish's hold on (OweDeployCheck). Every landing clears it.
	Covered bool
}

// remediationFinishCoveredDDL is the layout-207 addition: whether a deploy
// covered a deploying finish's landing (RemediationFinish.Covered). A finish
// the previous build left deploying reads as uncovered, so the daemon that
// serves next deploys it again (merge.DeployUncheckedLandings) rather than
// taking a deploy that may not carry it for its own.
//
// The fresh-file schema appends this same text (schema.go), so a migrated file
// and a created one cannot differ.
const remediationFinishCoveredDDL = `
ALTER TABLE deploy_remediation_finishes ADD COLUMN covered INTEGER NOT NULL DEFAULT 0;
`

// remediationEscalationDDL is the layout-167 addition: the escalation a
// remediation finish serves (RemediationFinish.ServesEscalation), which was
// read off its workspace (deploy_escalations) until one workspace both fixed
// dispatches and settled escalations (owner ruling, 2026-11-17). Rows from
// before keep the rule they were begun under. IT IS ADDITIVE: a defaulted
// column the previous build never names.
const remediationEscalationDDL = `
ALTER TABLE deploy_remediation_finishes ADD COLUMN serves_escalation INTEGER NOT NULL DEFAULT 0;
` + remediationEscalationBackfill

// remediationEscalationBackfill marks every finish begun before the column
// as its workspace's rule had it: one of a recorded escalation serves it.
const remediationEscalationBackfill = `
UPDATE deploy_remediation_finishes SET serves_escalation = 1 WHERE workspace_id IN (SELECT workspace_id FROM deploy_escalations);
`

// ErrRemediationFinishing refuses a finish of a remediation workspace whose
// finish is already gating, landing or deploying.
var ErrRemediationFinishing = errors.New("wsm: the remediation workspace's finish is already running")

// BeginRemediationFinish records F's finish at the gating step: a first
// finish inserts its row, a finish after a failed gate (step fixing) moves
// the row back to gating, keeping its rounds and taking F's version, and a
// restored workspace's finish after its deploy (step deployed) gates afresh,
// keeping what it landed. A finish already gating, landing or deploying is
// ErrRemediationFinishing.
// It answers the row as recorded.
func (s *store) BeginRemediationFinish(ctx context.Context, f RemediationFinish) (RemediationFinish, error) {
	const op = "daemon.wsm.begin_remediation_finish"
	fields := dlog.Context{"workspace": string(f.Workspace), "repo": string(f.Repo)}
	key, err := normalizeRepoKey(f.Repo)
	if err != nil || f.Workspace == "" || f.StartedAt.IsZero() {
		if err == nil {
			err = fmt.Errorf("wsm: a remediation finish names its workspace and instant (%+v)", f)
		}
		s.log.Error(op, "refused a remediation finish that names no workspace, queue or instant", withError(fields, err))
		return RemediationFinish{}, err
	}
	part, line := versionColumns(f.Version)
	var out RemediationFinish
	err = s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		prior, err := scanRemediationFinish(tx.QueryRowContext(ctx, remediationFinishQuery+` WHERE workspace_id = ?`, string(f.Workspace)))
		if err != nil {
			return err
		}
		switch {
		case prior == nil:
			_, err = tx.ExecContext(ctx,
				`INSERT INTO deploy_remediation_finishes (workspace_id, repo_key, step, step_at, gate_rounds, version_part, changelog_line, started_at, serves_escalation) VALUES (?, ?, ?, ?, 0, ?, ?, ?, ?)`,
				string(f.Workspace), string(key), string(RemediationGating), sqlrows.Nanos(f.StartedAt), part, line, sqlrows.Nanos(f.StartedAt), f.ServesEscalation)
			out = RemediationFinish{Workspace: f.Workspace, Repo: key, Step: RemediationGating, StepAt: f.StartedAt.UTC(), Version: f.Version, StartedAt: f.StartedAt.UTC(), ServesEscalation: f.ServesEscalation}
		case prior.Step == RemediationFixing || prior.Step == RemediationDeployed:
			out = *prior
			if prior.Step == RemediationDeployed {
				out.GateRounds = 0
			}
			_, err = tx.ExecContext(ctx,
				`UPDATE deploy_remediation_finishes SET step = ?, step_at = ?, version_part = ?, changelog_line = ?, gate_rounds = ?, serves_escalation = ? WHERE workspace_id = ?`,
				string(RemediationGating), sqlrows.Nanos(f.StartedAt), part, line, out.GateRounds, f.ServesEscalation, string(f.Workspace))
			out.Step, out.StepAt, out.Version, out.ServesEscalation = RemediationGating, f.StartedAt.UTC(), f.Version, f.ServesEscalation
		default:
			return ErrRemediationFinishing
		}
		return err
	})
	if err != nil {
		return RemediationFinish{}, err
	}
	return out, nil
}

// versionColumns spells V as its two columns, empty for none.
func versionColumns(v *VersionIncrement) (string, string) {
	if v == nil {
		return "", ""
	}
	return v.Part.String(), v.ChangelogLine
}

// AdvanceRemediationFinish moves WS's finish from step FROM to step TO at AT,
// answering false when the finish is not at FROM (it moved meanwhile, or
// ended). A move to fixing counts a failed gate round.
func (s *store) AdvanceRemediationFinish(ctx context.Context, ws WorkspaceID, from, to RemediationStep, at time.Time) (bool, error) {
	const op = "daemon.wsm.advance_remediation_finish"
	fields := dlog.Context{"workspace": string(ws), "from": string(from), "to": string(to)}
	if !from.valid() || !to.valid() {
		err := fmt.Errorf("wsm: a remediation finish moves between its steps, not %q to %q", from, to)
		s.log.Error(op, "refused a remediation finish step that is no step", withError(fields, err))
		return false, err
	}
	rounds := 0
	if to == RemediationFixing {
		rounds = 1
	}
	changed := false
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx,
			`UPDATE deploy_remediation_finishes SET step = ?, step_at = ?, gate_rounds = gate_rounds + ? WHERE workspace_id = ? AND step = ?`,
			string(to), sqlrows.Nanos(at), rounds, string(ws), string(from))
		if err != nil {
			return err
		}
		changed, err = sqlrows.TouchedRow(res)
		return err
	})
	return changed, err
}

// RecordRemediationLanded moves WS's finish from landing to deploying at AT,
// recording HEAD, the main branch's head its landing made, and adding PATHS
// to the paths its landings changed. It answers false when the finish is not
// landing.
func (s *store) RecordRemediationLanded(ctx context.Context, ws WorkspaceID, head string, paths []string, at time.Time) (bool, error) {
	const op = "daemon.wsm.record_remediation_landed"
	fields := dlog.Context{"workspace": string(ws), "head": head, "paths": len(paths)}
	if head == "" {
		err := errors.New("wsm: a landing names the head it made")
		s.log.Error(op, "refused a remediation landing that names no head", withError(fields, err))
		return false, err
	}
	changed := false
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		prior, err := scanRemediationFinish(tx.QueryRowContext(ctx, remediationFinishQuery+` WHERE workspace_id = ?`, string(ws)))
		if err != nil || prior == nil || prior.Step != RemediationLanding {
			return err
		}
		res, err := tx.ExecContext(ctx,
			`UPDATE deploy_remediation_finishes SET step = ?, step_at = ?, landed_head = ?, landed_paths = ?, covered = 0 WHERE workspace_id = ? AND step = ?`,
			string(RemediationDeploying), sqlrows.Nanos(at), head, joinPaths(prior.LandedPaths, paths), string(ws), string(RemediationLanding))
		if err != nil {
			return err
		}
		changed, err = sqlrows.TouchedRow(res)
		return err
	})
	return changed, err
}

// joinPaths is the union of A and B, sorted, one per line.
func joinPaths(a, b []string) string {
	seen := map[string]bool{}
	var all []string
	for _, p := range append(append([]string(nil), a...), b...) {
		if p != "" && !seen[p] {
			seen[p] = true
			all = append(all, p)
		}
	}
	sort.Strings(all)
	return strings.Join(all, "\n")
}

// EndRemediationFinishesOf removes every DEPLOYED remediation finish of
// REPO's queue, answering how many: its chain ended, and what the chain's
// fixes landed is forgotten. A finish still under way (gating, fixing,
// landing, deploying) is kept: it holds the queue until its own deploy owes
// the next check (owner ruling, 2026-11-22), and a chain's end ended by the
// approval of an earlier deploy forgot it while its gate ran, letting the
// queue's head run beside it (2026-11-22 12:24:51). A finish that serves an escalation
// (RemediationFinish.ServesEscalation) is no chain's: it outlives every chain
// until its own deploy, and a chain that ended meanwhile forgot it, stranding
// its failed gate (2026-11-15, deploy-escalation-20261115-174608).
func (s *store) EndRemediationFinishesOf(ctx context.Context, repo RepoKey) (int, error) {
	const op = "daemon.wsm.end_remediation_finishes_of"
	key, err := s.normalizedRepoKey(op, repo, dlog.Context{"repo": string(repo)})
	if err != nil {
		return 0, err
	}
	n := 0
	err = s.write(ctx, op, dlog.Context{"repo": string(key)}, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx, `DELETE FROM deploy_remediation_finishes WHERE repo_key = ? AND serves_escalation = 0 AND step = ?`, string(key), string(RemediationDeployed))
		if err != nil {
			return err
		}
		rows, err := res.RowsAffected()
		n = int(rows)
		return err
	})
	return n, err
}

// remediationGatedHeadDDL is the layout-148 addition: the commit a finish's
// gate passed on, so its landing does not run the full suite a second time
// (it outlived the landing's bound, 2026-11-15 20:30).
const remediationGatedHeadDDL = `
ALTER TABLE deploy_remediation_finishes ADD COLUMN gated_head TEXT NOT NULL DEFAULT '';
`

// remediationUngatedLandingsDDL is the layout-149 addition: a finish that
// reached its landing before layout 148 recorded no commit its gate passed
// on, so its landing cannot name one; it goes back to its gate, which runs
// again and records it (2026-11-15 20:58: the 20:07 remediation stood at its
// landing with none). A previous build reads the gating step as it always has.
const remediationUngatedLandingsDDL = `
UPDATE deploy_remediation_finishes SET step = 'gating' WHERE step = 'landing' AND gated_head = '';
`

// PassRemediationGate moves WS's finish from its gate to its landing,
// recording HEAD as the commit the gate passed on, answering whether it was
// at its gate.
func (s *store) PassRemediationGate(ctx context.Context, ws WorkspaceID, head string, at time.Time) (bool, error) {
	const op = "daemon.wsm.pass_remediation_gate"
	fields := dlog.Context{"workspace": string(ws), "head": head}
	if head == "" {
		err := errors.New("wsm: a passed gate names the commit it passed on")
		s.log.Error(op, "refused a passed remediation gate that names no commit", withError(fields, err))
		return false, err
	}
	changed := false
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx,
			`UPDATE deploy_remediation_finishes SET step = ?, step_at = ?, gated_head = ? WHERE workspace_id = ? AND step = ?`,
			string(RemediationLanding), sqlrows.Nanos(at), head, string(ws), string(RemediationGating))
		if err != nil {
			return err
		}
		changed, err = sqlrows.TouchedRow(res)
		return err
	})
	return changed, err
}

// RemediationFinishOf answers WS's finish, nil when it has none.
func (s *store) RemediationFinishOf(ctx context.Context, ws WorkspaceID) (*RemediationFinish, error) {
	const op = "daemon.wsm.remediation_finish_of"
	var out *RemediationFinish
	err := s.read(ctx, op, dlog.Context{"workspace": string(ws)}, func(ctx context.Context) error {
		f, err := scanRemediationFinish(s.q(ctx).QueryRowContext(ctx, remediationFinishQuery+` WHERE workspace_id = ?`, string(ws)))
		out = f
		return err
	})
	return out, err
}

// RemediationFinishes answers every remediation finish recorded, oldest
// first: what a daemon serving the queues takes up at its boot.
func (s *store) RemediationFinishes(ctx context.Context) ([]RemediationFinish, error) {
	const op = "daemon.wsm.remediation_finishes"
	var out []RemediationFinish
	err := s.read(ctx, op, nil, func(ctx context.Context) error {
		finishes, err := sqlrows.ListRows(ctx, s.q(ctx), remediationFinishQuery+` ORDER BY started_at, workspace_id`, scanRemediationFinishRow)
		out = finishes
		return err
	})
	return out, err
}

// DeployCheckHold is everything that may hold a queue for its deploy
// lead, read together: the check its last deploy owes, nil for none,
// every remediation finish of the queue, oldest first, and its landed merge
// still deploying, nil for none.
type DeployCheckHold struct {
	DeployCheck *DeployCheck
	Finishes    []RemediationFinish
	Deploying   *DeployingMerge
}

// DeployCheckHoldOf answers REPO's owed check, remediation finishes and landed
// merge still deploying in ONE snapshot of the store. Read apart, a finish
// that begins while its check is approved could fall between the two reads,
// so that neither is seen and the queue reads as held by nothing at an
// instant both stood.
func (s *store) DeployCheckHoldOf(ctx context.Context, repo RepoKey) (DeployCheckHold, error) {
	const op = "daemon.wsm.deploy_check_hold_of"
	key, err := s.normalizedRepoKey(op, repo, dlog.Context{"repo": string(repo)})
	if err != nil {
		return DeployCheckHold{}, err
	}
	var out DeployCheckHold
	err = s.snapshot(ctx, op, "the deploy check hold read", dlog.Context{"repo": string(key)}, func(ctx context.Context, tx *sql.Tx) error {
		m, err := scanDeployCheck(string(key), tx.QueryRowContext(ctx, deployCheckQuery, key))
		if err != nil {
			return err
		}
		finishes, err := sqlrows.ListRows(ctx, tx, remediationFinishQuery+` WHERE repo_key = ? ORDER BY started_at, workspace_id`, scanRemediationFinishRow, string(key))
		if err != nil {
			return err
		}
		deploying, err := scanDeployingMerge(tx.QueryRowContext(ctx, deployingMergeQuery+` WHERE repo_key = ?`, string(key)))
		if err != nil {
			return err
		}
		out = DeployCheckHold{DeployCheck: m, Finishes: finishes, Deploying: deploying}
		return nil
	})
	if err != nil {
		return DeployCheckHold{}, err
	}
	return out, nil
}

// EndRemediationFinish removes WS's finish, answering whether one was
// recorded.
func (s *store) EndRemediationFinish(ctx context.Context, ws WorkspaceID) (bool, error) {
	const op = "daemon.wsm.end_remediation_finish"
	changed := false
	err := s.write(ctx, op, dlog.Context{"workspace": string(ws)}, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx, `DELETE FROM deploy_remediation_finishes WHERE workspace_id = ?`, string(ws))
		if err != nil {
			return err
		}
		changed, err = sqlrows.TouchedRow(res)
		return err
	})
	return changed, err
}

// remediationFinishQuery reads the finish columns; callers add the WHERE.
const remediationFinishQuery = `SELECT workspace_id, repo_key, step, step_at, gate_rounds, version_part, changelog_line, started_at, landed_head, landed_paths, gated_head, serves_escalation, covered FROM deploy_remediation_finishes`

// scanRemediationFinish decodes ROW, nil when there is none.
func scanRemediationFinish(row *sql.Row) (*RemediationFinish, error) {
	f, err := scanRemediationFinishRow(row)
	if errors.Is(err, sql.ErrNoRows) {
		return nil, nil
	}
	if err != nil {
		return nil, err
	}
	return &f, nil
}

// scanRemediationFinishRow is the one decoding of a finish row. A step or a
// version part the daemon never writes is a DecodeError.
func scanRemediationFinishRow(row interface{ Scan(...any) error }) (RemediationFinish, error) {
	var ws, repo, step, part, line, head, paths, gated string
	var stepAt, started int64
	var rounds int
	var escalation, covered bool
	if err := row.Scan(&ws, &repo, &step, &stepAt, &rounds, &part, &line, &started, &head, &paths, &gated, &escalation, &covered); err != nil {
		return RemediationFinish{}, err
	}
	f := RemediationFinish{Workspace: WorkspaceID(ws), Repo: RepoKey(repo), Step: RemediationStep(step), StepAt: sqlrows.FromNanos(stepAt),
		GateRounds: rounds, StartedAt: sqlrows.FromNanos(started), LandedHead: head, GatedHead: gated, ServesEscalation: escalation, Covered: covered}
	if paths != "" {
		f.LandedPaths = strings.Split(paths, "\n")
	}
	if !f.Step.valid() {
		return RemediationFinish{}, &DecodeError{Table: "deploy_remediation_finishes", Row: ws, Field: "step", Err: fmt.Errorf("no such step %q", step)}
	}
	if part != "" {
		p, err := semver.ParsePart(part)
		if err != nil {
			return RemediationFinish{}, &DecodeError{Table: "deploy_remediation_finishes", Row: ws, Field: "version_part", Err: err}
		}
		f.Version = &VersionIncrement{Part: p, ChangelogLine: line}
	}
	return f, nil
}
