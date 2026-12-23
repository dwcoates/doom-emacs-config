package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"time"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// mediationDDL is the layout-132 addition: the DEPLOY MEDIATION a
// repository owes (repoconfig.v1.LifecycleConfig.deploy_mediator), on the row
// that holds its queue's pause. A deploy owes one at its start
// (OweDeployCheck), so a handover between the deploy and its check leaves it
// owed; the queue advances nothing while one is owed; and the lead's
// decision releases exactly the deploy it was told of (ReleaseDeployCheck).
// IT IS ADDITIVE: the previous build neither reads nor writes the columns.
const mediationDDL = `
ALTER TABLE merge_queue_repos ADD COLUMN mediation_owed_at INTEGER;
ALTER TABLE merge_queue_repos ADD COLUMN mediation_prompted_at INTEGER;
ALTER TABLE merge_queue_repos ADD COLUMN mediation_version TEXT NOT NULL DEFAULT '';
ALTER TABLE merge_queue_repos ADD COLUMN mediation_turn TEXT NOT NULL DEFAULT '';
`

// DeployCheck is the deploy check a repository owes.
type DeployCheck struct {
	// DeployEnding is how the checked deploy ended (RecordDeployCheckEnding),
	// empty while it has not, or for a check owed before endings were kept.
	DeployEnding DeployEnding
	// OwedAt is the deploy's start, the identity of this deploy check.
	OwedAt time.Time
	// LandingStartedAt is when the landing this deploy belongs to began: the
	// earliest start of the queue's merges still running as the deploy
	// began, since a landing logs from its merge on (owner ruling,
	// 2026-11-16), or the deploy's own start when none was running (a direct
	// landing, a crash). The merge queue lead's window opens here, and the
	// production checks' span between landings closes here (owner ruling,
	// 2026-11-23).
	LandingStartedAt time.Time
	// PromptedAt is when the lead was told of it; nil while it has not
	// been.
	PromptedAt *time.Time
	// Turn is the lead's turn it was told in, set with PromptedAt: the
	// turn whose end, with the deploy check still owed, is a deploy check the
	// lead decided nothing about.
	Turn TurnID
	// Version is the build the deploy installed, as its version names it;
	// empty when the deploy named none.
	Version string
	// ChainStartedAt is when the CHAIN this deploy check belongs to began: the
	// deploy whose deploy check no earlier one was owed beside. A deploy check a
	// newer deploy replaces hands its chain on, so the chain lasts until the
	// queue advances, however many deploys remediated in between.
	ChainStartedAt time.Time
	// ChainRedeploys is how many deploy checks of the chain were replaced while
	// a fix was dispatched for them: the remediations deployed in a row
	// before the queue advanced.
	ChainRedeploys int
	// Dispatched reports that the repository's merge queue lead dispatched a
	// fix of THIS deploy check's deploy to itself: it is at work, and the queue
	// starts no new work until its fix's deploy replaces this deploy check.
	Dispatched bool
	// LastDispatchedAt is when the chain's last fix was dispatched, nil
	// before its first: each remediation is measured from it to the check
	// that ends it.
	LastDispatchedAt *time.Time
	// EscalationBrief is what the check was escalated with: set when it is
	// escalated, which holds the queue until the lead's fix deploys or
	// the user releases it (owner ruling, 2026-11-16), and EscalationTold
	// whether the escalation reached the lead and the user. Empty and
	// false while the check is not escalated.
	EscalationBrief string
	EscalationTold  bool
	// FixerTurn is the latest brief the daemon gave the dispatched fixer:
	// set with the dispatch, and again by each brief after it (a failed
	// gate's). Zero while no fix is dispatched, and on a dispatch an earlier
	// build recorded.
	FixerTurn FixerTurn
	// Resumed reports that the lead's turn on this deploy check ended once
	// deciding nothing, and it was resumed in Turn to decide it (owner
	// ruling, 2026-11-16): a second such end is the lead's fault.
	Resumed bool
}

// Escalated reports whether the check was escalated: it holds the queue for
// the user, and the lead decides it no more.
func (m DeployCheck) Escalated() bool { return m.EscalationBrief != "" }

// mediationEscalationDDL is the layout-160 addition: the escalation an owed
// deploy check waits on (DeployCheck.Escalation, EscalationBrief). IT IS
// ADDITIVE: the build before it neither reads nor writes the columns, so a
// deploy check it owes carries no escalation.
const mediationEscalationDDL = `
ALTER TABLE merge_queue_repos ADD COLUMN mediation_escalation TEXT NOT NULL DEFAULT '';
ALTER TABLE merge_queue_repos ADD COLUMN mediation_escalation_brief TEXT NOT NULL DEFAULT '';
`

// mediationResumedDDL is the layout-159 addition: the owed instant of the
// deploy check whose intake was resumed once (DeployCheck.Resumed). IT NAMES THE
// MEDIATION IT WAS SET FOR, never a bare flag, so a mark left by a write
// that does not clear it (the build before this one owing a newer deploy)
// can never be read as a later deploy check's. IT IS ADDITIVE: the build before
// it neither reads nor writes the column.
const mediationResumedDDL = `
ALTER TABLE merge_queue_repos ADD COLUMN mediation_resumed_owed_at INTEGER;
`

// mediationRolesDDL is the layout-138 addition: each owed deploy check carries
// its chain's intake and last remediation workspaces, and whether a fix was
// dispatched for its own deploy (DeployCheck.Intake, Remediation, Dispatched).
// The roles pass along the chain with it, and its release clears them.
//
// IT IS ADDITIVE: the build before it neither reads nor writes the columns.
const mediationRolesDDL = `
ALTER TABLE merge_queue_repos ADD COLUMN mediation_intake TEXT NOT NULL DEFAULT '';
ALTER TABLE merge_queue_repos ADD COLUMN mediation_remediation TEXT NOT NULL DEFAULT '';
ALTER TABLE merge_queue_repos ADD COLUMN mediation_dispatched INTEGER NOT NULL DEFAULT 0;
`

// mediationChainDDL is the layout-135 addition: each owed deploy check carries
// its chain (DeployCheck.ChainStartedAt, ChainRedeploys), so remediations
// deployed in a row are counted across the daemon restarts each one makes. A
// deploy check already owed begins its chain at its own deploy.
//
// THE TRIGGERS KEEP EVERY OWED MEDIATION CHAINED, whichever build wrote it: a
// build from before the chain (the outgoing daemon of a handover) owes a
// deploy check without one, and the trigger begins its chain at its own deploy,
// so no owed deploy check is ever left without a chain (scanDeployCheck).
const mediationChainDDL = `
ALTER TABLE merge_queue_repos ADD COLUMN mediation_chain_started_at INTEGER;
ALTER TABLE merge_queue_repos ADD COLUMN mediation_chain_redeploys INTEGER NOT NULL DEFAULT 0;
UPDATE merge_queue_repos SET mediation_chain_started_at = mediation_owed_at WHERE mediation_owed_at IS NOT NULL;
CREATE TRIGGER merge_queue_mediation_chained_on_insert AFTER INSERT ON merge_queue_repos
WHEN NEW.mediation_owed_at IS NOT NULL AND NEW.mediation_chain_started_at IS NULL
BEGIN
  UPDATE merge_queue_repos SET mediation_chain_started_at = NEW.mediation_owed_at WHERE repo_key = NEW.repo_key;
END;
CREATE TRIGGER merge_queue_mediation_chained_on_update AFTER UPDATE OF mediation_owed_at ON merge_queue_repos
WHEN NEW.mediation_owed_at IS NOT NULL AND NEW.mediation_chain_started_at IS NULL
BEGIN
  UPDATE merge_queue_repos SET mediation_chain_started_at = NEW.mediation_owed_at WHERE repo_key = NEW.repo_key;
END;
`

// ReplacedDeployCheck is a deploy check a newer deploy replaced
// (Store.OweDeployCheck), and whether the fix dispatched for it carries on into
// the newer deploy's deploy check: true when the newer deploy is not that fix's.
type ReplacedDeployCheck struct {
	DeployCheck
	DispatchCarried bool
}

// Prompted reports whether the lead was told of this deploy check.
func (m DeployCheck) Prompted() bool { return m.PromptedAt != nil }

// OweDeployCheck records that REPO owes a deploy check of the deploy that started
// AT, installing VERSION. A deploy check still owed is replaced by the newer
// deploy's, never stacked: the lead checks the window from the newest
// deploy's start, and the older deploy's decision would release nothing
// (ReleaseDeployCheck). Its prompt is owed afresh. It answers the deploy check it
// replaced, read in the same write, nil when none was owed: the replacement
// is how that deploy check ended, so it is counted exactly once.
//
// THE LANDINGS THE DEPLOY COVERED PASS THEIR HOLD TO THIS CHECK IN THIS
// WRITE: its landed merge still deploying moves to DeployingChecked, and each
// remediation finish it covered moves to deployed at AT. One it did not cover
// keeps holding the queue for the deploy that carries it.
//
// A DISPATCHED FIX OUTLIVES A DEPLOY THAT IS NOT ITS OWN: the newer deploy
// ends the dispatch only when it is the remediation's, its finish deploying
// (deploy_remediation_finishes). Any other deploy carries the dispatch into
// its own deploy check, so the remediation keeps landing directly and the
// intake decides nothing until the fix's deploy (2026-11-15 20:57: a
// landing's deploy replaced a dispatched check, and its intake approved that
// deploy and ended the chain while the remediation's fix stood unlanded).
func (s *store) OweDeployCheck(ctx context.Context, repo RepoKey, at time.Time, version string) (*ReplacedDeployCheck, error) {
	const op = "daemon.wsm.owe_deploy_check"
	key, err := s.normalizedRepoKey(op, repo, dlog.Context{"repo": string(repo)})
	if err != nil {
		return nil, err
	}
	if at.IsZero() {
		err := fmt.Errorf("wsm: a deploy check of %s names no deploy instant", key)
		s.log.Error(op, "refused a deploy check that names no deploy instant", withError(dlog.Context{"repo": string(key)}, err))
		return nil, err
	}
	fields := dlog.Context{"repo": string(key), "owed_at": sqlrows.Nanos(at), "version": version}
	var replaced *ReplacedDeployCheck
	err = s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		prior, err := scanDeployCheck(string(key), tx.QueryRowContext(ctx, deployCheckQuery, key))
		if err != nil {
			return err
		}
		// THE MEDIATOR'S OWN DEPLOY is the one that covered its finish's
		// landing (RemediationFinish.Covered, at the deploy's commit): only
		// its finishes stand in the repository's queue.
		ownDeploy := func() (bool, error) {
			var own int
			err := tx.QueryRowContext(ctx,
				`SELECT count(*) FROM deploy_remediation_finishes WHERE repo_key = ? AND step = ? AND covered = 1`,
				string(key), string(RemediationDeploying)).Scan(&own)
			return own > 0, err
		}
		carried := false
		if prior != nil && prior.Dispatched {
			own, err := ownDeploy()
			if err != nil {
				return err
			}
			carried = !own
		}
		// AN ESCALATION HOLDS THROUGH EVERY DEPLOY BUT ITS OWN FIX'S: the
		// newer deploy's check stays escalated, and only the lead's own
		// deploy leaves a check it decides afresh.
		var escalationBrief string
		escalationTold := false
		if prior != nil && prior.Escalated() {
			own, err := ownDeploy()
			if err != nil {
				return err
			}
			if !own {
				escalationBrief, escalationTold = prior.EscalationBrief, prior.EscalationTold
			}
		}
		if prior != nil {
			replaced = &ReplacedDeployCheck{DeployCheck: *prior, DispatchCarried: carried}
		}
		landingStarted, err := landingStartedIn(ctx, tx, key, at)
		if err != nil {
			return err
		}
		// THE CHAIN PASSES TO THE NEWER DEPLOY: it begins only where no
		// deploy check was owed, and counts a replaced deploy check that had a fix
		// dispatched as one remediation deployed. The newer deploy's own
		// dispatch is owed afresh.
		chainStart, redeploys := at, 0
		var dispatchedAt sql.NullInt64
		var fixer FixerTurn
		if prior != nil && carried {
			fixer = prior.FixerTurn
		}
		if prior != nil {
			chainStart, redeploys = prior.ChainStartedAt, prior.ChainRedeploys
			if prior.Dispatched && !carried {
				redeploys++
			}
			if prior.LastDispatchedAt != nil {
				dispatchedAt = sql.NullInt64{Int64: sqlrows.Nanos(*prior.LastDispatchedAt), Valid: true}
			}
		}
		_, err = tx.ExecContext(ctx,
			`INSERT INTO merge_queue_repos (repo_key, paused, mediation_owed_at, mediation_prompted_at, mediation_version, mediation_turn, mediation_chain_started_at, mediation_chain_redeploys, mediation_dispatched, mediation_dispatched_at, mediation_escalation_brief, mediation_escalation_told, mediation_landing_started_at) VALUES (?, 0, ?, NULL, ?, '', ?, ?, ?, ?, ?, ?, ?)
			 ON CONFLICT(repo_key) DO UPDATE SET mediation_owed_at = excluded.mediation_owed_at, mediation_landing_started_at = excluded.mediation_landing_started_at,
			   mediation_prompted_at = NULL, mediation_version = excluded.mediation_version, mediation_turn = '', mediation_window = '', mediation_window_start = NULL,
			   mediation_chain_started_at = excluded.mediation_chain_started_at, mediation_chain_redeploys = excluded.mediation_chain_redeploys,
			   mediation_dispatched = excluded.mediation_dispatched, mediation_dispatched_at = excluded.mediation_dispatched_at,
			   mediation_escalation_brief = excluded.mediation_escalation_brief, mediation_escalation_told = excluded.mediation_escalation_told, mediation_deploy_ending = '',
			   mediation_fixer_turn = ?, mediation_fixer_brief = ?, mediation_fixer_origin = ?`,
			key, sqlrows.Nanos(at), version, sqlrows.Nanos(chainStart), redeploys, carried, dispatchedAt, escalationBrief, escalationTold, sqlrows.Nanos(landingStarted),
			string(fixer.ID), fixer.Brief, fixer.Origin)
		if err != nil {
			return err
		}
		// THE LANDED MERGE THIS DEPLOY COVERED IS CHECKED BY THIS CHECK, in
		// the write that owes it (DeployingChecked).
		if err := checkDeployingMergeInTx(ctx, tx, key); err != nil {
			return err
		}
		// SO IS THE REMEDIATION FINISH IT COVERED: the finish's hold passes
		// to this check in this write, deployed at AT, and a deploy that did
		// not carry the fix leaves its finish holding the queue for the
		// deploy that does.
		_, err = tx.ExecContext(ctx,
			`UPDATE deploy_remediation_finishes SET step = ?, step_at = ? WHERE repo_key = ? AND step = ? AND covered = 1`,
			string(RemediationDeployed), sqlrows.Nanos(at), string(key), string(RemediationDeploying))
		return err
	})
	if err != nil {
		return nil, err
	}
	return replaced, nil
}

// landingStartedIn answers when the landing of KEY's deploy that began AT
// began, inside TX: the earliest opening of the ledger of a merge of KEY's
// queue still running (admitted or remediating) and opened by AT, or AT
// itself when none is.
func landingStartedIn(ctx context.Context, tx *sql.Tx, key RepoKey, at time.Time) (time.Time, error) {
	var opened sql.NullInt64
	err := tx.QueryRowContext(ctx,
		`SELECT MIN(l.opened_at) FROM merge_queue AS q JOIN merge_ledger AS l ON l.lease_id = q.ledger_id
		 WHERE q.repo_key = ? AND q.state IN (?, ?) AND l.opened_at <= ?`,
		string(key), int(MergeAdmitted), int(MergeRemediating), sqlrows.Nanos(at)).Scan(&opened)
	if err != nil {
		return time.Time{}, fmt.Errorf("wsm: read when the landing of %s's deploy began: %w", key, err)
	}
	if !opened.Valid {
		return at, nil
	}
	return sqlrows.FromNanos(opened.Int64), nil
}

// landingWindowsDDL is the layout-200 addition: when each owed check's
// landing began (DeployCheck.LandingStartedAt). IT IS ADDITIVE: a column the
// previous build never names. A check owed before it reads its deploy's
// start.
const landingWindowsDDL = `
ALTER TABLE merge_queue_repos ADD COLUMN mediation_landing_started_at INTEGER;
`

// deployCheckQuery reads one repository's deploy check columns, keyed by repo.
const deployCheckQuery = `SELECT mediation_owed_at, mediation_prompted_at, mediation_version, mediation_turn, mediation_chain_started_at, mediation_chain_redeploys, mediation_dispatched, mediation_dispatched_at, mediation_resumed_owed_at, mediation_escalation_brief, mediation_escalation_told, mediation_deploy_ending, mediation_fixer_turn, mediation_fixer_brief, mediation_fixer_origin, mediation_landing_started_at FROM merge_queue_repos WHERE repo_key = ?`

// scanDeployCheck decodes ROW of deployCheckQuery, REPO's: nil when the
// repository has no row or owes no deploy check. It is the one deploy check
// decoding path. An owed deploy check with no chain is a DecodeError: every
// write that owes one records its chain.
func scanDeployCheck(repo string, row *sql.Row) (*DeployCheck, error) {
	var owed, prompted, chainStart, dispatchedAt, resumedOwed, landingStarted sql.NullInt64
	var version, turn, escalationBrief, ending, fixerTurn, fixerBrief string
	var redeploys int
	var fixerOrigin int32
	var dispatched, escalationTold bool
	err := row.Scan(&owed, &prompted, &version, &turn, &chainStart, &redeploys, &dispatched, &dispatchedAt, &resumedOwed, &escalationBrief, &escalationTold, &ending, &fixerTurn, &fixerBrief, &fixerOrigin, &landingStarted)
	if errors.Is(err, sql.ErrNoRows) {
		return nil, nil
	}
	if err != nil || !owed.Valid {
		return nil, err
	}
	if !chainStart.Valid {
		return nil, &DecodeError{Table: "merge_queue_repos", Row: repo, Field: "mediation_chain_started_at", Err: errors.New("an owed deploy check records no chain")}
	}
	m := &DeployCheck{OwedAt: sqlrows.FromNanos(owed.Int64), Version: version, Turn: TurnID(turn), ChainStartedAt: sqlrows.FromNanos(chainStart.Int64), ChainRedeploys: redeploys,
		Dispatched: dispatched, Resumed: resumedOwed.Valid && resumedOwed.Int64 == owed.Int64,
		EscalationBrief: escalationBrief, EscalationTold: escalationTold, DeployEnding: DeployEnding(ending),
		FixerTurn: FixerTurn{ID: TurnID(fixerTurn), Brief: fixerBrief, Origin: fixerOrigin}}
	m.LandingStartedAt = m.OwedAt
	if landingStarted.Valid {
		m.LandingStartedAt = sqlrows.FromNanos(landingStarted.Int64)
	}
	if prompted.Valid {
		at := sqlrows.FromNanos(prompted.Int64)
		m.PromptedAt = &at
	}
	if dispatchedAt.Valid {
		at := sqlrows.FromNanos(dispatchedAt.Int64)
		m.LastDispatchedAt = &at
	}
	return m, nil
}

// DeployCheckOf answers the deploy check REPO owes, nil when it owes none.
func (s *store) DeployCheckOf(ctx context.Context, repo RepoKey) (*DeployCheck, error) {
	const op = "daemon.wsm.deploy_check_of"
	key, err := s.normalizedRepoKey(op, repo, dlog.Context{"repo": string(repo)})
	if err != nil {
		return nil, err
	}
	var out *DeployCheck
	err = s.read(ctx, op, dlog.Context{"repo": string(key)}, func(ctx context.Context) error {
		m, err := scanDeployCheck(string(key), s.q(ctx).QueryRowContext(ctx, deployCheckQuery, key))
		out = m
		return err
	})
	return out, err
}

// MarkDeployCheckPrompted records that REPO's lead was told, at AT, in
// TURN, of the deploy check owed at OWED, answering false when that deploy check is
// no longer the one owed (a newer deploy replaced it, or it was released).
func (s *store) MarkDeployCheckPrompted(ctx context.Context, repo RepoKey, owed, at time.Time, turn TurnID) (bool, error) {
	return s.deployCheckWrite(ctx, "daemon.wsm.mark_deploy_check_prompted", repo, owed,
		`UPDATE merge_queue_repos SET mediation_prompted_at = ?, mediation_turn = ? WHERE repo_key = ? AND mediation_owed_at = ?`, sqlrows.Nanos(at), string(turn))
}

// MarkDeployCheckResumed records that REPO's intake, whose turn on the
// deploy check owed at OWED ended deciding nothing, is resumed in TURN to decide
// it. It answers false when that deploy check is no longer the one owed, was
// dispatched meanwhile, or was resumed already: the intake is resumed once.
func (s *store) MarkDeployCheckResumed(ctx context.Context, repo RepoKey, owed time.Time, turn TurnID) (bool, error) {
	if turn == "" {
		err := errors.New("wsm: a resumed intake names the turn it is resumed in")
		s.log.Error("daemon.wsm.mark_deploy_check_resumed", "refused to resume an intake in no turn", withError(dlog.Context{"repo": string(repo)}, err))
		return false, err
	}
	return s.deployCheckWrite(ctx, "daemon.wsm.mark_deploy_check_resumed", repo, owed,
		`UPDATE merge_queue_repos SET mediation_turn = ?, mediation_resumed_owed_at = mediation_owed_at
		 WHERE repo_key = ? AND mediation_owed_at = ? AND mediation_dispatched = 0
		   AND (mediation_resumed_owed_at IS NULL OR mediation_resumed_owed_at <> mediation_owed_at)`, string(turn))
}

// EscalateDeployCheck records that the deploy check REPO owes at OWED is
// escalated with BRIEF (the escalation's summary and findings, encoded by
// its caller), before its escalation workspace is made: the check then
// holds the queue for the user, and no intake decides it. A dispatch it
// carried is over. It answers false when that deploy check is no longer the
// one owed or is escalated already; an empty brief is refused.
func (s *store) EscalateDeployCheck(ctx context.Context, repo RepoKey, owed time.Time, brief string) (bool, error) {
	if brief == "" {
		err := errors.New("wsm: an escalated deploy check names what it was escalated with")
		s.log.Error("daemon.wsm.escalate_deploy_check", "refused to escalate a deploy check with no brief", withError(dlog.Context{"repo": string(repo)}, err))
		return false, err
	}
	return s.deployCheckWrite(ctx, "daemon.wsm.escalate_deploy_check", repo, owed,
		`UPDATE merge_queue_repos SET mediation_escalation_brief = ?, mediation_dispatched = 0 WHERE repo_key = ? AND mediation_owed_at = ? AND mediation_escalation_brief = ''`, brief)
}

// MarkEscalationTold records that the escalation of the deploy check REPO owes
// at OWED reached the lead and the user. It answers false when that
// deploy check is no longer the one owed or is not escalated.
func (s *store) MarkEscalationTold(ctx context.Context, repo RepoKey, owed time.Time) (bool, error) {
	return s.deployCheckWrite(ctx, "daemon.wsm.mark_escalation_told", repo, owed,
		`UPDATE merge_queue_repos SET mediation_escalation_told = 1 WHERE repo_key = ? AND mediation_owed_at = ? AND mediation_escalation_brief <> ''`)
}

// DeployCheckRelease is what a check's release did: whether it released the
// check, and the landed merge still deploying it ended with it, nil for none.
type DeployCheckRelease struct {
	Released  bool
	Deploying *DeployingMerge
}

// ReleaseDeployCheck clears the deploy check REPO owes when it is still the one
// owed at OWED, answering whether it did: a decision on an older deploy
// releases nothing a newer deploy owes. THE LANDED MERGE THE CHECK IS OWED OF
// ENDS IN THE SAME WRITE (DeployingChecked), so a queue's head is never held
// by a merge whose check was released.
func (s *store) ReleaseDeployCheck(ctx context.Context, repo RepoKey, owed time.Time) (DeployCheckRelease, error) {
	const op = "daemon.wsm.release_deploy_check"
	key, err := s.normalizedRepoKey(op, repo, dlog.Context{"repo": string(repo)})
	if err != nil {
		return DeployCheckRelease{}, err
	}
	var out DeployCheckRelease
	err = s.write(ctx, op, dlog.Context{"repo": string(key), "owed_at": sqlrows.Nanos(owed)}, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx,
			`UPDATE merge_queue_repos SET mediation_owed_at = NULL, mediation_prompted_at = NULL, mediation_turn = '', mediation_resumed_owed_at = NULL, mediation_window = '', mediation_window_start = NULL, mediation_chain_started_at = NULL, mediation_chain_redeploys = 0, mediation_dispatched = 0, mediation_dispatched_at = NULL, mediation_escalation_brief = '', mediation_escalation_told = 0, mediation_fixer_turn = '', mediation_fixer_brief = '', mediation_fixer_origin = 0 WHERE repo_key = ? AND mediation_owed_at = ?`,
			key, sqlrows.Nanos(owed))
		if err != nil {
			return err
		}
		if out.Released, err = sqlrows.TouchedRow(res); err != nil || !out.Released {
			return err
		}
		out.Deploying, err = endDeployingMergeInTx(ctx, tx, key, DeployingChecked)
		return err
	})
	if err != nil {
		return DeployCheckRelease{}, err
	}
	return out, nil
}

// deployCheckWrite runs QUERY against the deploy check of REPO owed at OWED, its
// leading ARGS before the key and the instant, answering whether a row
// changed.
func (s *store) deployCheckWrite(ctx context.Context, op string, repo RepoKey, owed time.Time, query string, args ...any) (bool, error) {
	key, err := s.normalizedRepoKey(op, repo, dlog.Context{"repo": string(repo)})
	if err != nil {
		return false, err
	}
	changed := false
	err = s.write(ctx, op, dlog.Context{"repo": string(key), "owed_at": sqlrows.Nanos(owed)}, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx, query, append(args, key, sqlrows.Nanos(owed))...)
		if err != nil {
			return err
		}
		changed, err = sqlrows.TouchedRow(res)
		return err
	})
	return changed, err
}

// DispatchDeployCheck records that the lead dispatched a fix of the
// deploy whose deploy check REPO owes at OWED to itself, at AT, answering false
// when that deploy check is no longer the one owed or was dispatched already.
// TURN, the lead's turn the fix is made in, is recorded in the same write
// (FixerTurn), so no dispatch stands without the turn that waits on its fix.
func (s *store) DispatchDeployCheck(ctx context.Context, repo RepoKey, owed, at time.Time, turn FixerTurn) (bool, error) {
	if err := turn.valid(); err != nil {
		s.log.Error("daemon.wsm.dispatch_deploy_check", "refused a dispatch whose fixer's brief is incomplete", withError(dlog.Context{"repo": string(repo)}, err))
		return false, err
	}
	return s.deployCheckWrite(ctx, "daemon.wsm.dispatch_deploy_check", repo, owed,
		`UPDATE merge_queue_repos SET mediation_dispatched = 1, mediation_dispatched_at = ?, mediation_fixer_turn = ?, mediation_fixer_brief = ?, mediation_fixer_origin = ? WHERE mediation_dispatched = 0 AND repo_key = ? AND mediation_owed_at = ?`,
		sqlrows.Nanos(at), string(turn.ID), turn.Brief, turn.Origin)
}
