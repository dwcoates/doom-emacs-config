package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"path/filepath"
	"slices"
	"strings"
	"time"

	"agent-repld/internal/dirpath"
	"agent-repld/internal/dlog"
	"agent-repld/internal/sqlrows"
	"agent-repld/internal/tempdirs"
	"agentrepl/logging/logsite"
)

// normalizeDir is the ONE spelling of a worktree directory this store keys on:
// dirpath.Canonical's — absolute, cleaned, symlinks resolved, and every
// existing component in its on-disk case. Registration is idempotent by it, so
// every spelling of one directory, case included, reaches the same row.
func normalizeDir(dir string) (string, error) {
	if dir == "" {
		return "", errors.New("wsm: empty workspace dir")
	}
	normalized, err := dirpath.Canonical(dir)
	if err != nil {
		return "", fmt.Errorf("wsm: normalize %q: %w", dir, err)
	}
	return normalized, nil
}

// workspaceColumns is the one select list every workspace read shares, so a
// column added to the row can never be decoded by only some of them.
//
// The last three columns are DERIVED, not stored on the row: whether the
// workspace's creation job asked for the one-shot form, whether its own merge
// queue entry stands, and when its last turn ended. Every read selects FROM
// workspaces unaliased, so the correlated subqueries name `workspaces.id`.
//
// THE QUEUE COLUMN IS A KEYED LOOKUP, never a scan: merge_queue_by_workspace
// finds a queue row by its workspace (layout 75). Spelled as a scan over the
// registry, listing ~800 workspaces held the store's one connection for over a
// second, every read (2026-10-24).
//
// THE LAST TURN END IS READ OFF THE TURNS THEMSELVES rather than stamped on
// the row, so it cannot drift from the closes it summarizes: CloseTurn's one
// write of closed_at is the only edge, and turns_by_workspace keeps the MAX an
// index range.
const workspaceColumns = `id, repo_id, dir, name, branch, parent_branch, ` + readParentColumn + `, ` + readParentFollowsColumn + `, closed, attention, priority, task_id, last_selected_at, last_activity_at, merged_at, spawned_shim_pid, spawned_shim_start, created_at, result_end, backlogged, backlogged_at, landing_compact_requester, landing_close_after, landing_cleanup_dir, landing_profile_gate, commit_count, place, cache_lapses_at, cache_lapse_gated_tokens, closure_at, closure_by, finish_outcome, status_changed_at, is_current, ` + workspaceSubsectionColumn + `, context_from, requested_by, close_requested_at, close_requested_by, finish_requested_outcome, finish_requested_deparent_at, awaiting_correspondence, kind, last_keepalive_at, cache_cold_turn_at, conversation_bound_at, nuke_owed_at, keepalive_owed_none_at, keepalive_owed_from, settings_visit_at, last_work_at, viewed_status, last_interacted_at, ` +
	`EXISTS (SELECT 1 FROM creation_jobs WHERE creation_jobs.workspace_id = workspaces.id AND creation_jobs.one_shot = 1), ` +
	`EXISTS (SELECT 1 FROM merge_queue WHERE merge_queue.workspace_id = workspaces.id), ` +
	`(SELECT MAX(turns.closed_at) FROM turns WHERE turns.workspace_id = workspaces.id), ` +
	`(SELECT MAX(turns.started_at) FROM turns WHERE turns.workspace_id = workspaces.id), ` +
	`(SELECT MAX(turns.started_at) FROM turns WHERE turns.workspace_id = workspaces.id AND turns.thread_question IS NOT NULL), ` +
	mergeTurnStartedColumn + `, ` +
	landsIntoColumn + `, children_folded, ` + keepaliveRunColumn + `, visibility, ` +
	`leads, worktree_owed_at, worktree_owed_failure, auto_compaction_off, ` +
	emojiAckColumn + `, ` +
	`COALESCE((SELECT creation_jobs.finish_placement FROM creation_jobs WHERE creation_jobs.workspace_id = workspaces.id), ''), ` +
	`EXISTS (SELECT 1 FROM queue_bypass_holders WHERE queue_bypass_holders.workspace_id = workspaces.id), ` +
	`EXISTS (SELECT 1 FROM intake_workspaces WHERE intake_workspaces.workspace_id = workspaces.id), life, queue_joined`

// emojiAckColumn derives EmojiAck: whether the workspace's recorded originator
// (workspace_originators, keyed by its primary key) is the Slack emoji-ack
// reaction system, spelled as lifecycleconfig.OriginatorEmojiAck.String().
const emojiAckColumn = `EXISTS (SELECT 1 FROM workspace_originators WHERE workspace_originators.workspace_id = workspaces.id AND workspace_originators.originator = '` + OriginatorEmojiAck + `')`

// OriginatorEmojiAck is the stored spelling of the emoji-ack originator
// (lifecycleconfig.OriginatorEmojiAck.String()), which emojiAckColumn matches.
const OriginatorEmojiAck = "emoji_ack"

// mergeTurnStartedColumn derives MergeTurnStartedAt: the newest start of the
// workspace's turns that began at or before its own merge-queue entry was
// enqueued, so the turn that asked for the merge. NULL while the workspace has
// no queue entry of its own. Both instants are the store's nanoseconds.
const mergeTurnStartedColumn = `(SELECT MAX(turns.started_at) FROM turns WHERE turns.workspace_id = workspaces.id ` +
	`AND turns.started_at <= (SELECT MIN(merge_queue.enqueued_at) FROM merge_queue WHERE merge_queue.workspace_id = workspaces.id))`

// scanWorkspace decodes one workspace row all-or-nothing: an out-of-range
// priority is a decode failure, never a silently substituted default.
func scanWorkspace(row interface{ Scan(...any) error }) (Workspace, error) {
	var (
		ws            Workspace
		parent        sql.NullString
		priority      sql.NullInt64
		task          sql.NullString
		selected      sql.NullInt64
		activity      sql.NullInt64
		merged        sql.NullInt64
		spawned       sql.NullInt64
		created       int64
		end           sql.NullString
		compact       bool
		closes        sql.NullString
		cleanDir      sql.NullString
		profileGate   bool
		commits       sql.NullInt64
		ended         sql.NullInt64
		started       sql.NullInt64
		asked         sql.NullInt64
		mergeTurn     sql.NullInt64
		backloggedAt  sql.NullInt64
		lapsesAt      sql.NullInt64
		gated         sql.NullInt64
		closedAt      sql.NullInt64
		closedBy      sql.NullString
		finishOutcome sql.NullString
		statusChanged sql.NullInt64
		subsection    sql.NullString
		contextFrom   sql.NullString
		requestedBy   sql.NullString
		closeAt       sql.NullInt64
		closeBy       sql.NullString
		closeOutcome  sql.NullString
		closeDeparent sql.NullInt64
		awaiting      sql.NullString
		kind          string
		lastKeepalive sql.NullInt64
		cacheCold     sql.NullInt64
		boundAt       sql.NullInt64
		nukeOwed      sql.NullInt64
		owedNone      sql.NullInt64
		owedFrom      sql.NullInt64
		visitAt       sql.NullInt64
		lastWork      sql.NullInt64
		viewedStatus  sql.NullString
		interacted    sql.NullInt64
		landsInto     sql.NullString
		spawnedStart  sql.NullInt64
		visibility    string
		leads         string
		worktreeOwed  sql.NullInt64
		owedFailure   sql.NullString
	)
	if err := row.Scan(&ws.ID, &ws.Repo, &ws.Dir, &ws.Name, &ws.Branch, &ws.ParentBranch, &parent, &ws.ParentFollows, &ws.Finished, &ws.Attention, &priority, &task, &selected, &activity, &merged, &spawned, &spawnedStart, &created, &end, &ws.Backlogged, &backloggedAt, &compact, &closes, &cleanDir, &profileGate, &commits, &ws.Place, &lapsesAt, &gated, &closedAt, &closedBy, &finishOutcome, &statusChanged, &ws.Current, &subsection, &contextFrom, &requestedBy, &closeAt, &closeBy, &closeOutcome, &closeDeparent, &awaiting, &kind, &lastKeepalive, &cacheCold, &boundAt, &nukeOwed, &owedNone, &owedFrom, &visitAt, &lastWork, &viewedStatus, &interacted, &ws.OneShot, &ws.MergePending, &ended, &started, &asked, &mergeTurn, &landsInto, &ws.ChildrenFolded, &ws.KeepaliveRunBeats, &visibility, &leads, &worktreeOwed, &owedFailure, &ws.AutoCompactionOff, &ws.EmojiAck, &ws.FinishPlacement, &ws.QueueBypassHeld, &ws.Intake, &ws.Life, &ws.QueueJoined); err != nil {
		return Workspace{}, err
	}
	var err error
	if ws.Leads, err = parseSpaceKind(leads); err != nil {
		return Workspace{}, &DecodeError{Table: "workspaces", Row: string(ws.ID), Field: "leads", Err: err}
	}
	if worktreeOwed.Valid {
		at := sqlrows.FromNanos(worktreeOwed.Int64)
		ws.WorktreeOwedAt = &at
	}
	ws.WorktreeOwedFailure = owedFailure.String
	v, err := parseVisibility(visibility)
	if err != nil {
		return Workspace{}, &DecodeError{Table: "workspaces", Row: string(ws.ID), Field: "visibility", Err: err}
	}
	ws.Visibility = v
	if ws.Kind, err = decodeWorkspaceKind(ws.ID, kind); err != nil {
		return Workspace{}, err
	}
	if effects := (LandingEffects{CloseAfter: WorkspaceID(closes.String), CleanupDir: cleanDir.String, CompactRequester: compact, ProfileGate: profileGate}); !effects.Zero() {
		ws.Effects = &effects
	}
	if end.Valid {
		result := TurnResultEnd(end.String)
		if !result.valid() {
			return Workspace{}, &DecodeError{Table: "workspaces", Row: string(ws.ID), Field: "result_end", Err: fmt.Errorf("unknown turn-end arm %q", end.String)}
		}
		ws.Result = &TurnResult{End: result}
	}
	if spawned.Valid {
		// A NON-POSITIVE RECORDED PID IS A CORRUPT ROW, never a silently
		// dropped one: the whole point of the value is that a successor probes
		// the process it names, and kill(0) on a non-positive pid addresses
		// a process GROUP or every process this daemon may signal.
		if spawned.Int64 <= 0 {
			return Workspace{}, &DecodeError{Table: "workspaces", Row: string(ws.ID), Field: "spawned_shim_pid", Err: errors.New("a recorded spawned shim pid is positive")}
		}
		// A PID WITH NO START STAMP was recorded by a build that kept none,
		// and names no process this build can tell from a reused pid: it is
		// read as no spawn, exactly as the stamped spawn of a process that
		// has gone is. Read as standing, it once held a workspace at its
		// adoption bound for an unrelated root daemon every 10s (2026-11-21).
		if spawnedStart.Valid {
			ws.SpawnedShim = &ProcessIdentity{PID: int(spawned.Int64), StartUnixMicros: spawnedStart.Int64}
		}
	}
	if parent.Valid {
		id := WorkspaceID(parent.String)
		ws.Parent = &id
	}
	// A FOLLOWING WITH NO PARENT IS CORRUPTION: the trigger clears it whenever
	// the parent goes (parentfollows.go).
	if err := (ParentEdge{Parent: ws.Parent, Follows: ws.ParentFollows}).check(ws.ID); err != nil {
		return Workspace{}, &DecodeError{Table: "workspaces", Row: string(ws.ID), Field: "parent_follows", Err: err}
	}
	if contextFrom.Valid {
		id := WorkspaceID(contextFrom.String)
		ws.ContextFrom = &id
	}
	if landsInto.Valid {
		id := WorkspaceID(landsInto.String)
		ws.LandsInto = &id
	}
	if requestedBy.Valid {
		id := WorkspaceID(requestedBy.String)
		ws.RequestedBy = &id
	}
	if priority.Valid {
		p := Priority(priority.Int64)
		if !p.Valid() {
			return Workspace{}, &DecodeError{Table: "workspaces", Row: string(ws.ID), Field: "priority", Err: fmt.Errorf("unknown priority %d", priority.Int64)}
		}
		ws.Priority = &p
	}
	if task.Valid {
		id := TaskID(task.String)
		ws.Task = &id
	}
	ws.Subsection = nullSubsection(subsection)
	ws.LastSelectedAt = optTime(selected)
	ws.LastActivityAt = optTime(activity)
	ws.LastTurnEndedAt = optTime(ended)
	ws.LastTurnStartedAt = optTime(started)
	ws.LastAskedAt = optTime(asked)
	ws.MergeTurnStartedAt = optTime(mergeTurn)
	ws.StatusChangedAt = optTime(statusChanged)
	standing, err := finishRequestOf(closeAt, closeBy, closeOutcome, closeDeparent)
	if err != nil {
		return Workspace{}, &DecodeError{Table: "workspaces", Row: string(ws.ID), Field: "close_requested_by", Err: err}
	}
	ws.FinishRequest = standing
	ws.LastKeepaliveAt = optTime(lastKeepalive)
	ws.CacheColdTurnAt = optTime(cacheCold)
	ws.ConversationBoundAt = optTime(boundAt)
	ws.PurgeOwedAt = optTime(nukeOwed)
	ws.KeepaliveOwedNoneAt = optTime(owedNone)
	ws.KeepaliveOwedFrom = optTime(owedFrom)
	ws.SettingsVisitAt = optTime(visitAt)
	ws.LastWorkAt = optTime(lastWork)
	ws.InteractedAt = optTime(interacted)
	if viewedStatus.Valid {
		if viewedStatus.String == "" {
			return Workspace{}, &DecodeError{Table: "workspaces", Row: string(ws.ID), Field: "viewed_status", Err: errors.New("a recorded viewed status names an arm")}
		}
		ws.ViewedStatus = viewedStatus.String
	}
	if awaiting.Valid {
		id := WorkspaceID(awaiting.String)
		ws.Awaiting = &id
	}
	ws.MergedAt = optTime(merged)
	ws.CreatedAt = sqlrows.FromNanos(created)
	// BACKLOGGED AND ITS INSTANT STAND AND FALL TOGETHER (SetBacklogged writes both in
	// one statement, and layout 43 stamped every row already backlogged), so a
	// row with one and not the other is corrupt.
	if ws.Backlogged != backloggedAt.Valid {
		return Workspace{}, &DecodeError{Table: "workspaces", Row: string(ws.ID), Field: "backlogged_at", Err: errors.New("a workspace records when it was backlogged exactly while it is backlogged")}
	}
	ws.BackloggedAt = optTime(backloggedAt)
	lapse, err := decodeCacheLapse(ws, lapsesAt, gated)
	if err != nil {
		return Workspace{}, err
	}
	ws.CacheLapse = lapse
	closure, err := decodeFinish(ws, closedAt, closedBy, finishOutcome)
	if err != nil {
		return Workspace{}, err
	}
	ws.Finish = closure
	count, err := decodeCommitCount(ws.ID, commits)
	if err != nil {
		return Workspace{}, err
	}
	ws.CommitCount = count
	return ws, nil
}

// RegisterWorkspace records a workspace, idempotent by normalized dir. It mints
// the WorkspaceID (or takes facts.CreationJob's, marking that creation job
// materialized in the same transaction) and, on first sight of the
// repository, the RepoID. The bool
// reports whether the record was created. A new workspace whose parent is not
// open is refused with ParentNotOpenError, nothing written (family.go); a
// merge workspace is exempt, being drawn nowhere until it is revealed.
func (s *store) RegisterWorkspace(ctx context.Context, dir string, facts RegisterFacts) (Workspace, bool, error) {
	const op = "daemon.wsm.register_workspace"
	normalized, err := normalizeDir(dir)
	if err != nil {
		s.log.Error(op, "refused a workspace dir that cannot be normalized", withError(dlog.Context{"dir": dir}, err))
		return Workspace{}, false, err
	}
	fields := dlog.Context{"dir": normalized, "requested_dir": dir, "originator": facts.Originator}
	// BOTH DIRECTORIES ARE CHECKED BEFORE ANYTHING IS READ OR WRITTEN: the
	// workspace's own, and the repository it would mint on first sight. A
	// workspace row already standing for a temporary directory is refused too
	// rather than handed back -- the boot retires such rows, and an
	// announcement must not keep one alive.
	if err := s.refuseTemporary(op, normalized); err != nil {
		return Workspace{}, false, err
	}
	if facts.RepoDir != "" {
		if err := s.refuseTemporary(op, facts.RepoDir); err != nil {
			return Workspace{}, false, err
		}
	}

	var (
		out     Workspace
		created bool
		// vacated is the landed row this create moved off its directory.
		vacated *Workspace
		// unparented is the parent a child born backlogged was born without.
		unparented *unparenting
	)
	err = s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		vacated, unparented = nil, nil
		existing, err := scanWorkspace(tx.QueryRowContext(ctx, `SELECT `+workspaceColumns+` FROM workspaces WHERE dir = ?`, normalized))
		switch {
		case err == nil && facts.CreationJob != "" && existing.MergedAt != nil:
			// A LANDED ROW HOLDS NO DIRECTORY: its worktree was removed when
			// it landed, so a create reusing its name claims the directory
			// derived from that name, and the landed row moves off it in
			// this same transaction (vacateLandedDir).
			if err := vacateLandedDir(ctx, tx, existing); err != nil {
				return err
			}
			vacated = &existing
		case err == nil && facts.CreationJob != "":
			// A CREATE MATERIALIZED A FRESH WORKTREE HERE, so no row that
			// has not landed can stand at its directory: git refuses
			// `worktree add` into one that exists.
			return fmt.Errorf("wsm: register %s: a create's directory is already registered as workspace %s", normalized, existing.ID)
		case err == nil:
			out, created = existing, false
			return nil
		case !errors.Is(err, sql.ErrNoRows):
			return err
		}
		// A NEW CHILD IS ONLY EVER MADE UNDER AN OPEN PARENT (family.go).
		edge := createdEdge(facts.Parent, facts.RequestedBy)
		if facts.Parent != nil {
			if err := requireOpenParent(ctx, tx, *facts.Parent); err != nil {
				return err
			}
			// A CREATE STRAIGHT INTO A SPACE IS A FILING (filing.go): the
			// space's lead follows only the members it created itself (B17).
			leads, err := workspaceLeads(ctx, tx, *facts.Parent)
			if err != nil {
				return err
			}
			if leads != LeadsNothing && (facts.RequestedBy == nil || *facts.RequestedBy != *facts.Parent) {
				edge.Follows = false
			}
		}
		repoDir, err := normalizeDir(facts.RepoDir)
		if err != nil {
			return err
		}
		repo, err := ensureRepo(ctx, tx, repoDir, facts.DefaultBranch, normalized)
		if err != nil {
			return err
		}
		var priority any
		if facts.Priority != nil {
			if !facts.Priority.Valid() {
				return fmt.Errorf("wsm: unknown priority %d", int(*facts.Priority))
			}
			priority = int(*facts.Priority)
		}
		name := facts.Name
		if name == "" && IsMainWorktree(normalized, repoDir) {
			name = MainWorkspaceName(filepath.Base(repoDir))
		}
		if name == "" {
			name = filepath.Base(normalized)
		}
		id := facts.CreationJob
		if id == "" {
			id = NewWorkspaceID()
		}
		out = Workspace{
			ID:           id,
			Kind:         WorkspaceKindRepository,
			Leads:        registeredLeads(normalized, repoDir),
			Repo:         repo,
			Dir:          normalized,
			Name:         name,
			Branch:       facts.Branch,
			ParentBranch: facts.ParentBranch,
			Parent:       facts.Parent,
			Priority:     facts.Priority,
			// A CREATE'S PARENT FOLLOWS the child an agent asked for, never
			// one the user made (parentfollows.go).
			ParentFollows: edge.Follows,
			CreatedAt:     time.Now().UTC(),
			Effects:       facts.Effects,
			OneShot:       facts.OneShot,
			ContextFrom:   facts.ContextFrom,
			RequestedBy:   facts.RequestedBy,
			LandsInto:     facts.LandsInto,
		}
		var closeAfter, cleanupDir any
		compactRequester, profileGate := false, false
		if e := out.Effects; e != nil {
			closeAfter, cleanupDir = nullableText(string(e.CloseAfter)), nullableText(e.CleanupDir)
			compactRequester, profileGate = e.CompactRequester, e.ProfileGate
		}
		// THE PLACEMENT IS JUDGED BEFORE ANY ROW IS WRITTEN.
		var placed *resolvedPlacement
		if facts.Placement != nil {
			resolved, err := checkPlacement(ctx, tx, repo, *facts.Placement, facts.Parent)
			if err != nil {
				return err
			}
			placed = &resolved
		}
		out.Place, err = landingPlace(ctx, tx, out.Priority, out.ID)
		if err != nil {
			return err
		}
		// A WORKSPACE BORN FINISHED carries its finish record from the
		// insert, so the row is never open for an instant (closure.go: the
		// instant, the cause and the outcome stand and fall with the flag).
		var closureAt, closureBy, finishOutcome any
		if facts.Finish != nil {
			if !facts.Finish.By.valid() {
				return fmt.Errorf("wsm: register %s: unknown finish cause %q", normalized, facts.Finish.By)
			}
			if !facts.Finish.Outcome.stored() {
				return fmt.Errorf("wsm: register %s: a finish is never written as %s", normalized, facts.Finish.Outcome)
			}
			out.Finished = true
			out.Finish = facts.Finish
			closureAt, closureBy, finishOutcome = sqlrows.Nanos(facts.Finish.At), string(facts.Finish.By), string(facts.Finish.Outcome)
		}
		// A WORKSPACE NAMING NO PARENT IS FILED IN ITS REPOSITORY'S OWN SPACE,
		// as its lead's quiet member (spaces.go); a placement the insert
		// carries files it elsewhere below. The repository's lead itself has
		// no parent.
		storedParent := out.Parent
		if storedParent == nil && out.Leads != SpaceRepository {
			lead, err := repositoryLead(ctx, tx, repo)
			if err != nil {
				return err
			}
			storedParent = &lead
		}
		_, err = tx.ExecContext(ctx,
			`INSERT INTO workspaces (id, repo_id, dir, name, branch, parent_branch, parent_id, parent_follows, leads, closed, attention, priority, task_id, is_current, last_selected_at, merged_at, serving_instance, created_at, landing_compact_requester, landing_close_after, landing_cleanup_dir, landing_profile_gate, place, context_from, requested_by, closure_at, closure_by, finish_outcome)
			 VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, 0, ?, NULL, 0, NULL, NULL, NULL, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)`,
			out.ID, out.Repo, out.Dir, out.Name, out.Branch, out.ParentBranch, nullWorkspace(storedParent), out.ParentFollows, string(out.Leads), out.Finished, priority, sqlrows.Nanos(out.CreatedAt), compactRequester, closeAfter, cleanupDir, profileGate, out.Place, nullWorkspace(out.ContextFrom), nullWorkspace(out.RequestedBy), closureAt, closureBy, finishOutcome)
		if err != nil {
			return err
		}
		// A REPOSITORY IS BORN WITH ITS BUILT-IN SPACES (SpaceKind.BuiltIn):
		// its lead is registered once, and its one-shots space and its merge
		// queue's space are made with it.
		if out.Leads == SpaceRepository {
			if _, err := insertLead(ctx, tx, repo, SpaceOneShots, OneShotsSubsectionName, nil, out.CreatedAt); err != nil {
				return err
			}
			if _, err := insertLead(ctx, tx, repo, SpaceMergeQueue, MergeQueueLeadName, nil, out.CreatedAt); err != nil {
				return err
			}
		}
		// A CREATED WORKSPACE IS BORN WITH ITS CREATION JOB. The job was
		// recorded under this id before the worktree was made; marking it
		// materialized here, in the insert's own transaction, makes the row
		// and its merge geometry one write. A create whose job is missing is
		// refused with nothing written.
		if facts.CreationJob != "" {
			res, err := tx.ExecContext(ctx, `UPDATE creation_jobs SET materialized = 1 WHERE workspace_id = ?`, out.ID)
			if err != nil {
				return err
			}
			if err := requireOneRow(res, fmt.Sprintf("wsm: register %s: the creation job of %s", normalized, out.ID)); err != nil {
				return err
			}
		}
		// BORN BACKLOGGED, BORN AN INTAKE, BORN PLACED, BORN WITH ITS ORIGINATOR:
		// written in this very transaction, so no read of the roster ever
		// finds the row visible, unmarked, unsectioned or without its name's
		// glyph (the flash an after-the-fact write left).
		// A CHILD BORN BACKLOGGED IS BORN TOP-LEVEL (backlogRow).
		if facts.Backlogged || facts.Intake {
			unparented, err = backlogRow(ctx, tx, out.ID, out.CreatedAt)
			if err != nil {
				return err
			}
			out.Backlogged, out.BackloggedAt = true, &out.CreatedAt
			if unparented != nil {
				out.Parent = nil
			}
		}
		if facts.IntakeCard != nil && !facts.Intake {
			return fmt.Errorf("wsm: register %s: an intake card is recorded only for an intake workspace", normalized)
		}
		if facts.Intake {
			if err := insertIntakeRow(ctx, tx, out.ID, out.CreatedAt, facts.IntakeCard); err != nil {
				return err
			}
		}
		if facts.Request != nil {
			if !facts.Intake {
				return fmt.Errorf("wsm: register %s: a service request is recorded only for an intake workspace", normalized)
			}
			if err := recordServiceRequestInTx(ctx, tx, *facts.Request, out.ID); err != nil {
				return err
			}
		}
		if facts.Originator != "" {
			if _, err := tx.ExecContext(ctx, `INSERT INTO workspace_originators (workspace_id, originator) VALUES (?, ?)`, out.ID, facts.Originator); err != nil {
				return err
			}
			out.EmojiAck = facts.Originator == OriginatorEmojiAck
		}
		if placed != nil {
			if err := applyPlacement(ctx, tx, out.ID, *placed); err != nil {
				return err
			}
		}
		// A CHILD SITS WHEREVER ITS PARENT DOES (arrange.go): the record
		// answered reads its subsection the way every read does.
		var sub sql.NullString
		if err := tx.QueryRowContext(ctx, `SELECT `+workspaceSubsectionColumn+` FROM workspaces WHERE id = ?`, out.ID).Scan(&sub); err != nil {
			return err
		}
		out.Subsection = nullSubsection(sub)
		created = true
		return nil
	})
	if err != nil {
		return Workspace{}, false, err
	}
	if vacated != nil {
		s.log.Info(op, "a create claimed a landed workspace's directory; the landed row moved off it", dlog.Context{
			"dir": normalized, "workspace": string(out.ID), "landed_workspace": string(vacated.ID),
			"landed_name": vacated.Name, "vacated_dir": VacatedDir(normalized, vacated.ID)})
	}
	s.recordUnparented(op, unparented)
	return out, created, nil
}

// vacatedDirMark joins a landed row's former directory to its id in the
// directory it is moved to (VacatedDir). A colon never appears in a git
// branch name, so no name a create is given derives a directory holding it.
const vacatedDirMark = ":landed-"

// VacatedDir answers the directory a LANDED workspace's row moves to when a
// create claims the directory it held, DIR (RegisterWorkspace): unique to
// the row, and never a directory any create derives (vacatedDirMark).
func VacatedDir(dir string, id WorkspaceID) string {
	return dir + vacatedDirMark + string(id)
}

// IsVacatedDir reports whether DIR is one VacatedDir answered: the row was
// moved off its directory, which a later workspace now holds.
func IsVacatedDir(dir string) bool {
	return strings.Contains(dir, vacatedDirMark)
}

// vacateLandedDir moves LANDED, a row whose work landed and whose worktree
// is gone, off its directory to VacatedDir, inside the create's own
// transaction. A DIRECTORY BELONGS ONLY TO A WORKSPACE THAT CAN STILL OWN A
// WORKTREE THERE: a landed row keeping it would refuse every create reusing
// its name, since the directory is derived from the name. The row's history
// (turns, feed, links) stays under its id.
func vacateLandedDir(ctx context.Context, tx *sql.Tx, landed Workspace) error {
	if landed.MergedAt == nil {
		return fmt.Errorf("wsm: vacate %s: workspace %s has not landed", landed.Dir, landed.ID)
	}
	// THE ROW WAS READ IN THIS SAME TRANSACTION, so its landing and its
	// directory still stand as read when it moves.
	if err := updateWorkspaceColumns(ctx, tx, landed.ID, workspaceColumn{name: "dir", value: VacatedDir(landed.Dir, landed.ID)}); err != nil {
		return fmt.Errorf("wsm: vacate %s: %w", landed.Dir, err)
	}
	return nil
}

// RefuseTemporary is refuseTemporary for a verb that asks before it registers.
func (s *store) RefuseTemporary(dir string) error {
	return s.refuseTemporary("daemon.wsm.refuse_temporary", dir)
}

// refuseTemporary is the registry's ONE temporary-directory check, run by the
// write that mints a row (RegisterWorkspace) before it touches the database: a directory inside a temporary root never becomes a
// repository or a workspace (owner ruling, 2026-10-06).
//
// The refusal is an ANSWER the verb above reports at INFO through its typed
// refusal, so here it is recorded at DEBUG; the answer surfaces as a
// *tempdirs.InsideError the caller reads with tempdirs.AsInside. A dir the
// guard cannot canonicalize is a fault and is recorded at ERROR.
func (s *store) refuseTemporary(op, dir string) error {
	err := s.temporary.Check(dir)
	if err == nil {
		return nil
	}
	if inside, ok := tempdirs.AsInside(err); ok {
		s.log.Debug(op, "refused a directory inside a temporary root", dlog.Context{
			"dir": inside.Dir, "temporary_root": inside.Root,
		})
		return fmt.Errorf("wsm: %w", err)
	}
	s.log.Error(op, "could not judge whether the directory is temporary", withError(dlog.Context{"dir": dir}, err))
	return fmt.Errorf("wsm: judge %q: %w", dir, err)
}

// ensureRepo returns the repository for a normalized main-worktree dir,
// minting one on first sight. The display name is the dir's base name; the
// default branch is the announcing caller's, which is the only party that
// reads it off git.
//
// ONLY THE MAIN WORKTREE MINTS ITS REPOSITORY. A repository is known exactly
// as long as its main worktree is a registered workspace, so the registration
// minting the row must be that main worktree's own: workspaceDir is the
// directory being registered, and a mint for any other directory is refused
// with ErrMainWorktreeUnregistered, nothing written. The daemon registers the
// main worktree before any linked one (workspace.verbs.ensureMainWorktree),
// so the refusal is an invariant breach and never an ordinary answer.
//
// An EMPTY defaultBranch leaves a recorded one alone: "the caller did not look
// it up" is not "the repository has no default branch", and overwriting a known
// value with a blank would silently unset the merge target every later
// announcement depends on.
func ensureRepo(ctx context.Context, tx *sql.Tx, repoDir, defaultBranch, workspaceDir string) (RepoID, error) {
	var id RepoID
	err := tx.QueryRowContext(ctx, `SELECT id FROM repositories WHERE dir = ?`, repoDir).Scan(&id)
	switch {
	case err == nil:
		if defaultBranch != "" {
			if _, err := tx.ExecContext(ctx, `UPDATE repositories SET default_branch = ? WHERE id = ?`, defaultBranch, id); err != nil {
				return "", err
			}
		}
		return id, nil
	case !errors.Is(err, sql.ErrNoRows):
		return "", err
	}
	if !IsMainWorktree(workspaceDir, repoDir) {
		return "", fmt.Errorf("register %s under %s: %w", workspaceDir, repoDir, ErrMainWorktreeUnregistered)
	}
	id = NewRepoID()
	// A NEW REPOSITORY LANDS AFTER EVERY OTHER ONE (arrange.go).
	if _, err := tx.ExecContext(ctx, `INSERT INTO repositories (id, dir, name, default_branch, place) VALUES (?, ?, ?, ?, (SELECT COALESCE(MAX(place), 0) + 1 FROM repositories))`, id, repoDir, filepath.Base(repoDir), defaultBranch); err != nil {
		return "", err
	}
	return id, nil
}

// Workspace loads one workspace by id.
func (s *store) Workspace(ctx context.Context, id WorkspaceID) (Workspace, error) {
	var out Workspace
	err := s.read(ctx, "daemon.wsm.workspace", dlog.Context{"workspace": string(id)}, func(ctx context.Context) error {
		ws, err := scanWorkspace(s.q(ctx).QueryRowContext(ctx, `SELECT `+workspaceColumns+` FROM workspaces WHERE id = ?`, id))
		if errors.Is(err, sql.ErrNoRows) {
			return fmt.Errorf("wsm: workspace %s: %w", id, ErrNotFound)
		}
		out = ws
		return err
	})
	return out, err
}

// WorkspaceByDir loads one workspace by its worktree directory, in any spelling.
func (s *store) WorkspaceByDir(ctx context.Context, dir string) (Workspace, error) {
	const op = "daemon.wsm.workspace_by_dir"
	normalized, err := normalizeDir(dir)
	if err != nil {
		s.log.Error(op, "refused a workspace dir that cannot be normalized", withError(dlog.Context{"dir": dir}, err))
		return Workspace{}, err
	}
	var out Workspace
	err = s.read(ctx, op, dlog.Context{"dir": normalized}, func(ctx context.Context) error {
		ws, err := scanWorkspace(s.q(ctx).QueryRowContext(ctx, `SELECT `+workspaceColumns+` FROM workspaces WHERE dir = ?`, normalized))
		if errors.Is(err, sql.ErrNoRows) {
			return fmt.Errorf("wsm: workspace at %q: %w", normalized, ErrNotFound)
		}
		out = ws
		return err
	})
	return out, err
}

// ListWorkspaces loads every workspace, all-or-nothing, the leads of the
// subsections and the one-shots spaces among them (listWorkspaces).
func (s *store) ListWorkspaces(ctx context.Context) ([]Workspace, error) {
	var out []Workspace
	err := s.read(ctx, "daemon.wsm.list_workspaces", dlog.Context{}, func(ctx context.Context) error {
		loaded, err := listWorkspaces(ctx, s.q(ctx))
		out = loaded
		return err
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// listWorkspaces loads EVERY workspace through Q, all-or-nothing: THE ONE
// LISTING every reader of the registry shares. A SPACE'S LEAD IS A WORKSPACE
// LIKE ANY OTHER to everything but the roster's drawing: it runs a session,
// is served by a daemon, is handed over, stood down, swept and purged, so the
// listing carries it. On 2026-12-21 a listing that left the subsection and
// one-shots leads out made the handover's served set blind to two leads with
// live sessions: the incumbent exited with their serving rows naming it, and
// the successor refused every call for them until Emacs announced each again.
// Only the roster's composition sets the leads apart, reading the members
// (listRosterMembers) and the leads (listSpaceLeads) each on their own.
func listWorkspaces(ctx context.Context, q sqlrows.Querier) ([]Workspace, error) {
	return listWorkspacesWhere(ctx, q, "")
}

// listRosterMembers loads every workspace but the leads of the subsections
// and the one-shots spaces through Q, all-or-nothing, in listWorkspaces's
// order: the roster's members, each drawn as a row of its space, where
// listSpaceLeads's leads are drawn as their spaces' headers
// (Arrangement.RosterWorkspaces). The two are disjoint, and together they are
// listWorkspaces's open workspaces.
func listRosterMembers(ctx context.Context, q sqlrows.Querier) ([]Workspace, error) {
	return listWorkspacesWhere(ctx, q, `leads NOT IN ('subsection', 'one_shots')`)
}

// listSpaceLeads loads the open leads of the subsections and the one-shots
// spaces through Q, which listWorkspaces leaves out, in the order it lists
// workspaces, all-or-nothing.
func listSpaceLeads(ctx context.Context, q sqlrows.Querier) ([]Workspace, error) {
	return listWorkspacesWhere(ctx, q, `leads IN ('subsection', 'one_shots') AND NOT closed`)
}

// listWorkspacesWhere loads the workspaces WHERE holds of through Q, every
// one when WHERE is empty, all-or-nothing, in THE ONE ORDER every listing of
// workspaces shares: creation, then id. Every listing of the workspaces table
// is this select, so the columns read and the order given never differ
// between the registry's listing, the roster's members and the space leads.
func listWorkspacesWhere(ctx context.Context, q sqlrows.Querier, where string) ([]Workspace, error) {
	query := `SELECT ` + workspaceColumns + ` FROM workspaces`
	if where != "" {
		query += ` WHERE ` + where
	}
	return sqlrows.ListRows(ctx, q, query+` ORDER BY created_at, id`, scanWorkspace)
}

// repositoryColumns is every column a Repository is read from, in
// scanRepository's order: the ONE column list both reads share.
// The repository's fold is its lead's children fold (spaces.go); a repository
// with no lead (the zettel home, which holds only chats) has nothing to fold.
const repositoryColumns = `id, dir, name, default_branch, COALESCE((SELECT lead.children_folded FROM workspaces AS lead WHERE lead.repo_id = repositories.id AND lead.leads = 'repository'), 0), place, kind`

// scanRepository reads one Repository from a row of repositoryColumns.
func scanRepository(row interface{ Scan(...any) error }) (Repository, error) {
	var repo Repository
	var kind string
	if err := row.Scan(&repo.ID, &repo.Dir, &repo.Name, &repo.DefaultBranch, &repo.Folded, &repo.Place, &kind); err != nil {
		return Repository{}, err
	}
	switch RepositoryKind(kind) {
	case RepositoryKindGit, RepositoryKindZettel:
		repo.Kind = RepositoryKind(kind)
	default:
		return Repository{}, &DecodeError{Table: "repositories", Row: string(repo.ID), Field: "kind", Err: fmt.Errorf("unknown repository kind %q", kind)}
	}
	return repo, nil
}

// ListRepositories loads every repository, all-or-nothing.
func (s *store) ListRepositories(ctx context.Context) ([]Repository, error) {
	var out []Repository
	err := s.read(ctx, "daemon.wsm.list_repositories", dlog.Context{}, func(ctx context.Context) error {
		loaded, err := listRepositories(ctx, s.q(ctx))
		out = loaded
		return err
	})
	if err != nil {
		return nil, err
	}
	return out, nil
}

// Registry is every workspace and every repository, read as ONE snapshot
// (ReadRegistry). Read apart, a repository and its first workspace
// registered between the two reads left the workspace naming a repository
// the list did not hold (2026-11-22, FindWorkspaces on a shared test daemon).
type Registry struct {
	Workspaces   []Workspace
	Repositories []Repository
}

// ReadRegistry reads every workspace and every repository in one read
// transaction.
func (s *store) ReadRegistry(ctx context.Context) (Registry, error) {
	var out Registry
	err := s.snapshot(ctx, "daemon.wsm.read_registry", "the registry read", dlog.Context{}, func(ctx context.Context, tx *sql.Tx) error {
		var read Registry
		var err error
		if read.Workspaces, err = listWorkspaces(ctx, tx); err != nil {
			return err
		}
		if read.Repositories, err = listRepositories(ctx, tx); err != nil {
			return err
		}
		out = read
		return nil
	})
	return out, err
}

// listRepositories loads every repository through Q, in their stored order,
// all-or-nothing.
func listRepositories(ctx context.Context, q sqlrows.Querier) ([]Repository, error) {
	all, err := sqlrows.ListRows(ctx, q, `SELECT `+repositoryColumns+` FROM repositories ORDER BY place`, scanRepository)
	if err != nil {
		return nil, err
	}
	// EVERY ROW IS DECODED, so a corrupt kind fails the read loudly; only then
	// is the zettel home left out (db.go).
	return slices.DeleteFunc(all, Repository.IsZettelHome), nil
}

// setWorkspaceField is the one write path for a single workspace column: it
// refuses an unknown workspace rather than silently affecting no rows.
func (s *store) setWorkspaceField(ctx context.Context, op, column string, id WorkspaceID, value any, fields dlog.Context) error {
	return s.setWorkspaceColumns(ctx, op, id, fields, workspaceColumn{name: column, value: value})
}

// workspaceColumn is one column setWorkspaceColumns assigns, and its value.
type workspaceColumn struct {
	name  string
	value any
}

// setWorkspaceColumns assigns COLUMNS on one workspace's row in ONE statement,
// so they land together or not at all. It is the one write path for a plain
// update of a workspace's own columns, and it refuses an unknown workspace
// rather than silently affecting no rows.
func (s *store) setWorkspaceColumns(ctx context.Context, op string, id WorkspaceID, fields dlog.Context, columns ...workspaceColumn) error {
	fields["workspace"] = string(id)
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		return updateWorkspaceColumns(ctx, tx, id, columns...)
	})
}

// updateWorkspaceColumns is setWorkspaceColumns's statement, inside a
// transaction the caller already holds: for a write whose columns depend on a
// read of the same row (Reopen), so the read and the update cannot interleave
// with another write.
func updateWorkspaceColumns(ctx context.Context, tx *sql.Tx, id WorkspaceID, columns ...workspaceColumn) error {
	assignments := make([]string, len(columns))
	args := make([]any, 0, len(columns)+1)
	for i, column := range columns {
		assignments[i] = column.name + " = ?"
		args = append(args, column.value)
	}
	args = append(args, id)
	res, err := tx.ExecContext(ctx, `UPDATE workspaces SET `+strings.Join(assignments, ", ")+` WHERE id = ?`, args...)
	if err != nil {
		return err
	}
	return requireOneRow(res, fmt.Sprintf("wsm: workspace %s", id))
}

// requireOneRow turns "no rows affected" into a refusal. A write that matched
// nothing is an unknown id, never a success.
func requireOneRow(res sql.Result, what string) error {
	touched, err := sqlrows.TouchedRow(res)
	if err != nil {
		return err
	}
	if !touched {
		return fmt.Errorf("%s: %w", what, ErrNotFound)
	}
	return nil
}

// MarkFinished records that a workspace FINISHED, and, in the same statement,
// WHEN, BY WHOM and HOW ITS WORK ENDED (frontend.v1.RosterRowFinish). It is
// the one helper every finish goes through, and finishing is the only way a
// workspace ends.
//
// A FINISHED WORKSPACE IS SERVED BY NO DAEMON. Finishing releases the serving
// ownership and clears the recorded spawned shim pid IN THE SAME UPDATE that
// sets the flag, so no finish path (a finish, a merge's landing, boot's
// missing-directory finish) can leave a finished row a later handover
// transfers.
//
// A GESTURE NEVER FINISHES A PARENT OVER ITS OPEN CHILDREN: a finish by the
// user or an agent (FinishCause.IsGesture) of a workspace with an open
// descendant is refused with HasOpenChildrenError, nothing written
// (family.go).
//
// THE FIRST FINISH IS THE ONE RECORDED: a row already finished keeps its
// record (a boot finishes a finished row again only to release its serving
// ownership).
func (s *store) MarkFinished(ctx context.Context, id WorkspaceID, finish Finish) error {
	_, err := s.markFinished(ctx, "daemon.wsm.mark_finished", id, finish, ChildrenHold)
	return err
}

// FinishDeparentingChildren is MarkFinished under ChildrenDeparent, for a
// user's or an agent's finish (agentrepl.v1.FinishWorkspaceDelivered
// .deparent_children): in ONE TRANSACTION the workspace is finished and every
// member of its open child frontier is filed in its repository's own space
// with no parent (deparentOpenChildren). A workspace landing into it keeps
// that landing. Only an open workspace landing into it whose merge stands
// refuses the finish, with HasOpenChildrenError naming it (family.go). It
// answers the workspaces it de-parented, each also recorded.
func (s *store) FinishDeparentingChildren(ctx context.Context, id WorkspaceID, finish Finish) ([]FamilyRef, error) {
	if !finish.By.IsGesture() {
		err := fmt.Errorf("wsm: workspace %s: a finish by %q never de-parents children; only a user's or an agent's does", id, finish.By)
		s.log.Error("daemon.wsm.finish_deparenting_children", "refused to de-parent the children of a finish no user or agent asked for", withError(dlog.Context{"workspace": string(id), "finish_by": string(finish.By)}, err))
		return nil, err
	}
	return s.markFinished(ctx, "daemon.wsm.finish_deparenting_children", id, finish, ChildrenDeparent)
}

// markFinished is MarkFinished and FinishDeparentingChildren's one body: the
// finish written under CHILDREN (markFinishedInTx), and its effects recorded
// under OP once it commits.
func (s *store) markFinished(ctx context.Context, op string, id WorkspaceID, finish Finish, children ChildrenPolicy) ([]FamilyRef, error) {
	fields := dlog.Context{"workspace": string(id), "finish_at": finish.At, "finish_by": string(finish.By), "finish_outcome": finish.Outcome.String(), "children": children.String()}
	if !finish.By.valid() {
		err := fmt.Errorf("wsm: workspace %s: unknown finish cause %q", id, finish.By)
		s.log.Error(op, "refused a finish with no declared cause", withError(fields, err))
		return nil, err
	}
	if !finish.Outcome.stored() {
		err := fmt.Errorf("wsm: workspace %s: a finish is never written as %s", id, finish.Outcome)
		s.log.Error(op, "refused a finish with no outcome", withError(fields, err))
		return nil, err
	}
	var effects closeEffects
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var err error
		effects, err = markFinishedInTx(ctx, tx, id, finish, children)
		return err
	})
	if err != nil {
		return nil, err
	}
	s.logCloseEffects(op, id, effects)
	return effects.deparented, nil
}

// closeEffects is what one close released beside the row's own flag, for the
// records the close leaves once its transaction commits.
type closeEffects struct {
	released      sql.NullString
	subscriptions int64
	followings    int64
	// offQueue reports that the close ended the workspace's merge request
	// standing off its queue (offqueue.go).
	offQueue bool
	// releasedQueueBypass reports that the close cleared the workspace's hold
	// on its repository's queue bypass mode (queuebypass.go).
	releasedQueueBypass bool
	// removedSubsection is the subsection the user's close left with no open
	// workspace and so removed (usercloses.go), nil for none.
	removedSubsection *Subsection
	// deparented is every workspace a finish under ChildrenDeparent took out
	// of the family (deparentOpenChildren).
	deparented []FamilyRef
}

// markFinishedInTx is THE ONE FINISH WRITE, run inside the caller's
// transaction, so a finish is the same statement wherever it is made. The
// cause and the outcome are validated by the caller. CHILDREN is the family
// rule a user's or an agent's finish applies (refuseFamilyFinish); under
// ChildrenDeparent the open child frontier leaves the family in the same
// transaction.
func markFinishedInTx(ctx context.Context, tx *sql.Tx, id WorkspaceID, finish Finish, children ChildrenPolicy) (closeEffects, error) {
	if !finish.By.valid() || !finish.Outcome.stored() {
		panic(fmt.Sprintf("wsm: finish of %s by %q as %q: every caller validates the cause and the outcome first", id, finish.By, finish.Outcome))
	}
	var (
		effects closeEffects
		closed  bool
	)
	err := scanWorkspaceRow(ctx, tx, id, "serving_instance, closed", &effects.released, &closed)
	if err != nil {
		return closeEffects{}, err
	}
	// A REPOSITORY'S LEAD NEVER FINISHES, whoever asks (family.go): the
	// daemon's own finishes are refused too.
	if !closed {
		if err := refuseRepositoryLead(ctx, tx, id); err != nil {
			return closeEffects{}, err
		}
	}
	// A USER'S OR AN AGENT'S FINISH OF A WORKSPACE WITH OPEN CHILDREN IS
	// REFUSED (family.go), unless it de-parents them, which takes them out of
	// the family here, before the row closes. The daemon's own finishes record
	// what already happened, and a row already finished is no finish at all.
	if !closed && finish.By.IsGesture() {
		if err := refuseFamilyFinish(ctx, tx, id, children); err != nil {
			return closeEffects{}, err
		}
		if children == ChildrenDeparent {
			if effects.deparented, err = deparentOpenChildren(ctx, tx, id); err != nil {
				return closeEffects{}, err
			}
		}
	}
	// The record is written only by the finish that ends the row's open life:
	// SQLite reads every right-hand side off the row as it stood BEFORE this
	// update, so `closed = 0` is the old flag.
	res, err := tx.ExecContext(ctx, `UPDATE workspaces SET closed = 1, serving_instance = NULL, spawned_shim_pid = NULL, spawned_shim_start = NULL, close_requested_at = NULL, close_requested_by = NULL, finish_requested_outcome = NULL, finish_requested_deparent_at = NULL, awaiting_correspondence = NULL, `+
		`closure_at = CASE WHEN closed = 0 THEN ? ELSE closure_at END, `+
		`closure_by = CASE WHEN closed = 0 THEN ? ELSE closure_by END, `+
		`finish_outcome = CASE WHEN closed = 0 THEN ? ELSE finish_outcome END WHERE id = ?`,
		sqlrows.Nanos(finish.At), string(finish.By), string(finish.Outcome), id)
	if err != nil {
		return closeEffects{}, err
	}
	if err := requireOneRow(res, fmt.Sprintf("wsm: workspace %s", id)); err != nil {
		return closeEffects{}, err
	}
	// A CLOSE ENDS THE WORKSPACE'S SUBSCRIPTIONS -- to merge queues and
	// to other workspaces -- in the same transaction, so no close path can
	// leave one standing (mergesubscriptions.go,
	// workspacesubscriptions.go).
	if effects.subscriptions, err = endSubscriptionsInTx(ctx, tx, id); err != nil {
		return closeEffects{}, err
	}
	if effects.followings, err = endWorkspaceSubscriptionsInTx(ctx, tx, id); err != nil {
		return closeEffects{}, err
	}
	// A REQUEST NEVER OUTLIVES ITS WORKSPACE: the close is the explicit end
	// of a merge request standing off its queue, in the same transaction.
	if effects.offQueue, err = dropOffQueueInTx(ctx, tx, id); err != nil {
		return closeEffects{}, err
	}
	// A CLOSED WORKSPACE HOLDS NO QUEUE BYPASS MODE: the hold goes with the
	// close, in the same transaction, so no close, kill or nuke can leave its
	// repository's queue stopped for a workspace nobody is working in.
	if effects.releasedQueueBypass, err = releaseQueueBypassInTx(ctx, tx, id); err != nil {
		return closeEffects{}, err
	}
	// THE USER'S CLOSE OF A SUBSECTION'S LAST OPEN WORKSPACE removes the
	// subsection (usercloses.go). Only the close that ends the row's open
	// life counts: a row already closed was not emptied by this one.
	if !closed && finish.By == FinishByUser {
		if effects.removedSubsection, err = removeSubsectionUserCloseEmptied(ctx, tx, id); err != nil {
			return closeEffects{}, err
		}
	}
	return effects, nil
}

// logCloseEffects records what a committed close released, under OP.
func (s *store) logCloseEffects(op string, id WorkspaceID, effects closeEffects) {
	if effects.released.Valid && effects.released.String != "" {
		s.log.Info(op, "the close released the workspace's serving ownership",
			dlog.Context{"workspace": string(id), "instance": effects.released.String})
	}
	if effects.subscriptions > 0 {
		s.log.Info(op, "the close ended the workspace's merge queue subscriptions",
			dlog.Context{"workspace": string(id), "subscriptions": effects.subscriptions})
	}
	if effects.followings > 0 {
		s.log.Info(op, "the close ended the workspace's subscriptions to other workspaces",
			dlog.Context{"workspace": string(id), "subscriptions": effects.followings})
	}
	if effects.offQueue {
		s.log.Info(op, "the close ended the workspace's merge request standing off its queue",
			dlog.Context{"workspace": string(id)})
	}
	if effects.releasedQueueBypass {
		s.log.Info(op, "the close released the workspace's hold on its repository's queue bypass mode",
			dlog.Context{"workspace": string(id)})
	}
	for _, child := range effects.deparented {
		s.log.Info(op, "the finish de-parented an open child; it stands in its repository's own space with no parent, and keeps where it lands", dlog.Context{
			"workspace": string(id), "child": string(child.ID), "child_name": child.Name})
	}
	if sub := effects.removedSubsection; sub != nil {
		fields := dlog.Context{"workspace": string(id), "subsection": string(sub.ID), "name": sub.Name, "repo_id": string(sub.Repo), "write": op}
		s.log.Info(opRemoveUserClosedSubsection, "removed the subsection the user's close left with no open workspace", fields)
	}
}

// Reopen records that a workspace's editor state stands again, and clears its
// close record in the same statement.
//
// A RE-OPEN MOVES NOTHING: the workspace returns to the place it held in the
// registry when it was closed (place.go). Re-opening touches only the flag,
// the record, a merge's settlement and the serving ownership.
//
// A REOPENED WORKSPACE IS SERVED BY THE DAEMON REOPENING IT, claimed in the
// same update that clears the flag: the mirror of MarkFinished's release. The
// claim used to be left to the bring-up, and a close leaves the session
// alone, so a workspace reopened while its shim still ran brought nothing up
// and stood open with no owner. Its live shim was then handed over only
// because the handover reclaims such a row at ERROR (2026-10-25: six
// workspaces the daemon closed when their worktrees were deleted, reopened
// once the worktrees were restored). An empty serving instance is refused.
//
// AN OPEN WORKSPACE IS NEVER MERGED. Re-opening a merged workspace is the user
// taking it back to revise what it landed, so the same statement retires the
// merge's settlement: merged_at (the row leaves Recently Merged for its
// groupings), the count the merge landed (commit_count goes back to "never
// counted", and the next turn close recounts it live). A row that is not
// merged keeps both columns as it stands.
//
// A CLOSED WORKSPACE WHOSE PARENT IS NOT OPEN IS NOT RE-OPENED: the family
// rules refuse it with ParentNotOpenError, and nothing is written (family.go).
//
// A REOPENED WORKSPACE KEEPS ITS CACHE WARM AGAIN, so the same statement
// clears the projected cache lapse its close left (cachelapse.Keeper), unless
// the row is still backlogged, whose projection is the hide's.
func (s *store) Reopen(ctx context.Context, id WorkspaceID, serving InstanceID) error {
	const op = "daemon.wsm.reopen"
	fields := dlog.Context{"workspace": string(id), "instance": string(serving)}
	if err := s.requireInstance(op, fields, serving, logsite.Msg("refused a re-open with no instance to serve it")); err != nil {
		return err
	}
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var merged, purgeOwed sql.NullInt64
		var backlogged, closed bool
		var life uint64
		if err := scanWorkspaceRow(ctx, tx, id, "merged_at, backlogged, closed, life, nuke_owed_at", &merged, &backlogged, &closed, &life, &purgeOwed); err != nil {
			return err
		}
		// A WORKSPACE WHOSE PURGE HAS BEGUN IS NEVER REOPENED: its transcripts
		// and record are being deleted (OwePurge).
		if purgeOwed.Valid {
			return fmt.Errorf("wsm: workspace %s: %w", id, ErrPurgeOwed)
		}
		// A CLOSED CHILD IS RE-OPENED ONLY UNDER AN OPEN PARENT (family.go).
		// A workspace already open is no re-open, so a legacy open child is
		// never refused for a parent it already outlived.
		if closed {
			if err := requireOpenParentOf(ctx, tx, id); err != nil {
				return err
			}
		}
		fields["was_merged"] = merged.Valid
		columns := []workspaceColumn{
			{name: "closed", value: false},
			{name: "closure_at", value: nil},
			{name: "closure_by", value: nil},
			{name: "closure_how", value: nil},
			{name: "finish_outcome", value: nil},
			{name: "serving_instance", value: string(serving)},
		}
		// A REOPEN STARTS A NEW LIFE: every follow the Watcher held for the
		// workspace's last one stays ended (watcherservice.go).
		if closed {
			columns = append(columns, workspaceColumn{name: "life", value: life + 1})
		}
		if !backlogged {
			columns = append(columns,
				workspaceColumn{name: "cache_lapses_at", value: nil},
				workspaceColumn{name: "cache_lapse_gated_tokens", value: nil})
		}
		if merged.Valid {
			columns = append(columns,
				workspaceColumn{name: "merged_at", value: nil},
				workspaceColumn{name: "commit_count", value: nil})
		}
		return updateWorkspaceColumns(ctx, tx, id, columns...)
	})
}

// SetSpawnedShim records, or clears with nil, the identity of a shim a daemon
// SPAWNED for this workspace: its pid and its kernel start stamp.
//
// IT IS WRITTEN AT THE FORK, not at a started session, and that is the whole
// point of it. A shim's socket is bound by Node several tens of milliseconds
// after the fork returns, and its two conversation locks are taken later still
// (inside StartSession), so for that whole window the spawn leaves NO KERNEL
// TRACE: a successor daemon booting into it reads "lock free, socket absent",
// concludes no shim survives, and spawns a SECOND shim onto one session
// socket, which the shim itself then refuses at bind and dies. Measured
// 2026-09-13: shim spawned at T+0, daemon killed at T+60ms, successor booted
// at T+65ms and spawned its own at T+80ms, the first bound at T+110ms and the
// second died at T+190ms. These columns are that missing trace, and the spawn
// retires them once the shim announces itself (RetireSpawnedShim).
//
// A NON-POSITIVE PID IS REFUSED at the write, the same way Session.ShimPID is:
// the value is handed to the kernel, where 0 and negatives address process
// groups rather than the one process meant.
func (s *store) SetSpawnedShim(ctx context.Context, id WorkspaceID, spawn *ProcessIdentity) error {
	const op = "daemon.wsm.set_spawned_shim"
	fields := dlog.Context{"workspace": string(id)}
	var pid, start any
	if spawn != nil {
		if spawn.PID <= 0 {
			err := fmt.Errorf("wsm: workspace %s: a recorded spawned shim pid is positive, got %d", id, spawn.PID)
			s.log.Error(op, "refused a non-positive spawned shim pid", withError(fields, err))
			return err
		}
		fields["shim_pid"] = spawn.PID
		fields["shim_start_unix_micros"] = spawn.StartUnixMicros
		pid, start = int64(spawn.PID), spawn.StartUnixMicros
	}
	return s.setWorkspaceColumns(ctx, op, id, fields,
		workspaceColumn{name: "spawned_shim_pid", value: pid},
		workspaceColumn{name: "spawned_shim_start", value: start})
}

// RetireSpawnedShim clears the spawn recorded for this workspace when it is
// still SPAWN, answering whether it was. The spawn calls it once its shim has
// announced itself: from then on the shim's live socket is its trace, and a
// record left standing would outlive the shim and name whatever process the
// kernel hands its pid to next. A record another spawn has written since is
// that spawn's, and is left as it stands.
func (s *store) RetireSpawnedShim(ctx context.Context, id WorkspaceID, spawn ProcessIdentity) (bool, error) {
	const op = "daemon.wsm.retire_spawned_shim"
	fields := dlog.Context{"workspace": string(id), "shim_pid": spawn.PID, "shim_start_unix_micros": spawn.StartUnixMicros}
	retired := false
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx, `UPDATE workspaces SET spawned_shim_pid = NULL, spawned_shim_start = NULL `+
			`WHERE id = ? AND spawned_shim_pid = ? AND spawned_shim_start = ?`, id, int64(spawn.PID), spawn.StartUnixMicros)
		if err != nil {
			return err
		}
		retired, err = sqlrows.TouchedRow(res)
		return err
	})
	return retired, err
}

// SetAttention sets or clears the roster's attention marker.
func (s *store) SetAttention(ctx context.Context, id WorkspaceID, on bool) error {
	return s.setWorkspaceField(ctx, "daemon.wsm.set_attention", "attention", id, on, dlog.Context{"attention": on})
}

// SetResult records, or clears with nil, the roster's last turn result. An
// undeclared turn-end arm is refused rather than stored for a later read to
// trip over.
func (s *store) SetResult(ctx context.Context, id WorkspaceID, result *TurnResult) error {
	const op = "daemon.wsm.set_result"
	fields := dlog.Context{"workspace": string(id)}
	var end any
	if result != nil {
		if !result.End.valid() {
			err := fmt.Errorf("wsm: unknown turn-end arm %q", result.End)
			s.log.Error(op, "refused an undeclared turn-end arm", withError(fields, err))
			return err
		}
		end = string(result.End)
		fields["end"] = string(result.End)
	}
	return s.setWorkspaceColumns(ctx, op, id, fields, workspaceColumn{name: "result_end", value: end})
}

// SetMergedAt records that the workspace's merge landed, and, when COMMITS is
// set, the commit count the merge brought in, in the same statement: from this
// write on, SetLiveCommitCount leaves the count alone. A nil COMMITS keeps the
// count the workspace's turns last recorded.
func (s *store) SetMergedAt(ctx context.Context, id WorkspaceID, at time.Time, commits *uint32) error {
	const op = "daemon.wsm.set_merged_at"
	fields := dlog.Context{"workspace": string(id), "merged_at": at}
	if commits == nil {
		fields["commit_count"] = nil
		return s.setWorkspaceField(ctx, op, "merged_at", id, sqlrows.Nanos(at), fields)
	}
	fields["commit_count"] = *commits
	return s.setWorkspaceColumns(ctx, op, id, fields,
		workspaceColumn{name: "merged_at", value: sqlrows.Nanos(at)},
		workspaceColumn{name: "commit_count", value: int64(*commits)})
}

// SetPriority sets or clears a workspace's priority. SETTING one moves the
// workspace to second-to-last among the open workspaces of that priority, in
// the same transaction (place.go); CLEARING one moves nothing. An undeclared
// priority is refused rather than stored for a later read to trip over.
func (s *store) SetPriority(ctx context.Context, id WorkspaceID, p *Priority) error {
	const op = "daemon.wsm.set_priority"
	fields := dlog.Context{"workspace": string(id)}
	if p == nil {
		fields["priority"] = nil
		return s.setWorkspaceField(ctx, op, "priority", id, nil, fields)
	}
	if !p.Valid() {
		err := fmt.Errorf("wsm: unknown priority %d", int(*p))
		s.log.Error(op, "refused an undeclared priority", withError(fields, err))
		return err
	}
	fields["priority"] = int(*p)
	fields["workspace"] = string(id)
	return s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		res, err := tx.ExecContext(ctx, `UPDATE workspaces SET priority = ? WHERE id = ?`, int(*p), id)
		if err != nil {
			return err
		}
		if err := requireOneRow(res, fmt.Sprintf("wsm: workspace %s", id)); err != nil {
			return err
		}
		at, err := reland(ctx, tx, id, p)
		fields["place"] = at
		return err
	})
}

// SetBacklogged records whether a workspace sits in the roster's backlog,
// and, in the same statement, WHEN it was backlogged: AT while it is backlogged, none
// once it is shown again. The same statement CLEARS the projected cache lapse
// either way: a shown workspace keeps its cache warm again, and a fresh hide
// waits for the shim's own projection rather than reading an old one. Hiding a workspace already backlogged re-stamps it, so
// the instant is always the latest hide. An unknown workspace is refused
// (ErrNotFound), never a write that touched nothing.
//
// A WORKSPACE WITH OPEN CHILDREN IS NOT BACKLOGGED, and a backlogged child is not
// shown under a parent that is not open: both are refused by the family rules,
// nothing written (family.go).
//
// A BACKLOGGED WORKSPACE HAS NO PARENT: the hide clears it in the same
// statement's transaction, for good (backlogRow).
func (s *store) SetBacklogged(ctx context.Context, id WorkspaceID, backlogged bool, at time.Time) error {
	const op = "daemon.wsm.set_backlogged"
	fields := dlog.Context{"workspace": string(id), "backlogged": backlogged}
	if backlogged {
		fields["backlogged_at"] = at
	}
	var unparented *unparenting
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		unparented = nil
		var was bool
		if err := scanWorkspaceRow(ctx, tx, id, "backlogged", &was); err != nil {
			return err
		}
		// A FAMILY IS BACKLOGGED CHILD FIRST AND SHOWN PARENT FIRST (family.go).
		// Only a change is judged: a re-stamp of a hide, or a show of a shown
		// workspace, moves nothing between lists.
		switch {
		case backlogged && !was:
			if err := refuseOpenChildren(ctx, tx, id); err != nil {
				return err
			}
		case !backlogged && was:
			if err := requireOpenParentOf(ctx, tx, id); err != nil {
				return err
			}
		}
		if !backlogged {
			return updateWorkspaceColumns(ctx, tx, id, hideColumns(false, at)...)
		}
		var err error
		unparented, err = backlogRow(ctx, tx, id, at)
		return err
	})
	if err != nil {
		return err
	}
	s.recordUnparented(op, unparented)
	return nil
}

// unparenting is one workspace a move into the backlog took out of its
// family: the workspace, and the parent it had.
type unparenting struct {
	workspace, formerParent WorkspaceID
}

// backlogRow moves ID into the backlog at AT inside TX: hideColumns and
// EXTRA, and the clear of its recorded parent, answering the unparenting
// when it had one (nil when it was already top-level).
//
// EVERY MOVE INTO THE BACKLOG GOES THROUGH IT (SetBacklogged, HideFamily,
// a workspace born backlogged), so the Backlog never holds a
// child (owner ruling, 2026-12-01): a backlogged child of an open parent was
// listed only under Backlog, so its parent's row neither nested nor counted
// it, yet the family rules still counted it and refused the parent's close.
// The parent is cleared FOR GOOD: showing the workspace again leaves it
// top-level. Its own closed children keep it as their parent; it has no open
// ones, which the family rules refuse a hide for (refuseOpenChildren).
func backlogRow(ctx context.Context, tx *sql.Tx, id WorkspaceID, at time.Time, extra ...workspaceColumn) (*unparenting, error) {
	if err := refuseRepositoryLead(ctx, tx, id); err != nil {
		return nil, err
	}
	var parent sql.NullString
	if err := scanWorkspaceRow(ctx, tx, id, readParentColumn, &parent); err != nil {
		return nil, err
	}
	if err := updateWorkspaceColumns(ctx, tx, id, append(hideColumns(true, at), extra...)...); err != nil {
		return nil, err
	}
	if !parent.Valid {
		return nil, nil
	}
	if err := writeParent(ctx, tx, id, TopLevel); err != nil {
		return nil, err
	}
	return &unparenting{workspace: id, formerParent: WorkspaceID(parent.String)}, nil
}

// recordUnparented records each workspace a committed move into the backlog
// took out of its family, once the write that did it has committed, so an
// aborted write records none.
func (s *store) recordUnparented(op string, done ...*unparenting) {
	for _, u := range done {
		if u == nil {
			continue
		}
		s.log.Info(op, "unparented a workspace moved into the backlog; it is top-level from now on", dlog.Context{
			"workspace": string(u.workspace), "former_parent": string(u.formerParent)})
	}
}

// hideColumns are the columns a move into or out of the backlog
// writes: the flag, its instant (AT while backlogged, none once shown), and the
// projected cache lapse, cleared either way, since a shown workspace keeps
// its cache warm again and a fresh hide waits for the shim's own projection.
// Every move into or out of the backlog writes them, so no two moves
// can disagree about what a backlogged row holds (TestHideColumnsAreTheOneHideShape).
func hideColumns(backlogged bool, at time.Time) []workspaceColumn {
	var backloggedAt any
	if backlogged {
		backloggedAt = sqlrows.Nanos(at)
	}
	return []workspaceColumn{
		{name: "backlogged", value: backlogged},
		{name: "backlogged_at", value: backloggedAt},
		{name: "cache_lapses_at", value: nil},
		{name: "cache_lapse_gated_tokens", value: nil},
		// An ordinary move forgets which family hide hid the workspace;
		// HideFamily marks its members after.
		{name: "backlogged_with", value: nil},
	}
}

// SetCurrent records the user's selection of a workspace at an instant. At most
// one workspace is current, which the unique index makes structural: the clear
// and the set are one transaction.
//
// SELECTING A WORKSPACE CLEARS ITS PROJECTED CACHE LAPSE, as showing it does
// (SetBacklogged): the backlogged workspace the user looks at keeps its cache warm
// (Workspace.LetsCacheLapse), and once they move off it the lapse is the
// shim's fresh projection, never the one that stood before the selection. A
// CLOSED workspace keeps its lapse: it lapses whether or not it is selected.
//
// A SELECTION THAT LEAVES A RECENCY WALK'S LANDING COMMITS IT: the workspace
// being left takes the instant the walk landed on it (walk_landed_at) as its
// last-selected instant, so it stands as the workspace selected before this
// one (walklanding.go).
func (s *store) SetCurrent(ctx context.Context, id WorkspaceID, at time.Time) error {
	return s.setCurrent(ctx, "daemon.wsm.set_current", id, &at, nil)
}

// SetCurrentKeepingLastSelected is SetCurrent for a step of a walk through the
// selection history: the workspace becomes current at AT, and its
// last-selected instant stands, so the walk never reorders the history it
// walks. AT is kept as the walk's landing, which the selection ending the walk
// commits (walklanding.go); a further step replaces it uncommitted, because
// the user did not stop on the step it leaves.
func (s *store) SetCurrentKeepingLastSelected(ctx context.Context, id WorkspaceID, at time.Time) error {
	return s.setCurrent(ctx, "daemon.wsm.set_current_keeping_last_selected", id, nil, &at)
}

// setCurrent is SetCurrent's and SetCurrentKeepingLastSelected's one write.
// A nil STAMP leaves last_selected_at as it stands; a non-nil one first
// commits the walk landing it leaves (walklanding.go). WALKED, set only for a
// walk step, is the new current workspace's walk_landed_at; every other row's
// is cleared, so at most one workspace ever carries one.
//
// SELECTING A WORKSPACE NEVER OPENS A FOLD (owner ruling, 2026-11-15,
// replacing the 2026-10-25 opening). A switch from anywhere -- `SPC p p`, a
// walk's step, a notification, an agent's select -- to a workspace a fold
// hides leaves the fold folded: the roster draws the current workspace inside
// the fold, as its persisted visibility says (Workspace.Visibility), until
// the user switches out of it.
func (s *store) setCurrent(ctx context.Context, op string, id WorkspaceID, stamp, walked *time.Time) error {
	fields := selectionFields(id, stamp, walked)
	var change currentChange
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var err error
		change, err = setCurrentTx(ctx, tx, id, stamp, walked)
		return err
	})
	if err != nil {
		return err
	}
	s.logCurrentChange(op, fields, change)
	return nil
}

// selectionFields is the record context every selection write carries.
func selectionFields(id WorkspaceID, stamp, walked *time.Time) dlog.Context {
	fields := dlog.Context{"workspace": string(id)}
	if stamp != nil {
		fields["at"] = *stamp
	}
	if walked != nil {
		fields["walked_at"] = *walked
	}
	return fields
}

// currentChange is what setCurrentTx changed beyond the current flag: the
// workspace that stopped being current, the walk landing it committed, and
// the walk landing it committed.
type currentChange struct {
	previous  sql.NullString
	committed sql.NullString
}

// setCurrentTx is the selection's one write, inside TX: setCurrent's and
// Select's alike, so the two can never select differently.
func setCurrentTx(ctx context.Context, tx *sql.Tx, id WorkspaceID, stamp, walked *time.Time) (currentChange, error) {
	var change currentChange
	err := tx.QueryRowContext(ctx, `SELECT id FROM workspaces WHERE is_current = 1`).Scan(&change.previous)
	if err != nil && !errors.Is(err, sql.ErrNoRows) {
		return change, err
	}
	if stamp != nil {
		var landedAt int64
		err := tx.QueryRowContext(ctx, `SELECT id, walk_landed_at FROM workspaces WHERE is_current = 1 AND walk_landed_at IS NOT NULL AND id <> ?`, id).Scan(&change.committed, &landedAt)
		switch {
		case errors.Is(err, sql.ErrNoRows):
		case err != nil:
			return change, err
		default:
			if err := updateWorkspaceColumns(ctx, tx, WorkspaceID(change.committed.String),
				workspaceColumn{name: "last_selected_at", value: landedAt}); err != nil {
				return change, err
			}
		}
	}
	// ONLY THE CURRENT ROW EVER CARRIES A WALK LANDING (it is set on the
	// row made current below), so clearing the current row clears it.
	if _, err := tx.ExecContext(ctx, `UPDATE workspaces SET is_current = 0, walk_landed_at = NULL WHERE is_current = 1`); err != nil {
		return change, err
	}
	res, err := tx.ExecContext(ctx, `UPDATE workspaces SET is_current = 1, last_selected_at = COALESCE(?, last_selected_at), walk_landed_at = ?, cache_lapses_at = CASE WHEN closed = 1 THEN cache_lapses_at END, cache_lapse_gated_tokens = CASE WHEN closed = 1 THEN cache_lapse_gated_tokens END WHERE id = ?`, nullNanos(stamp), nullNanos(walked), id)
	if err != nil {
		return change, err
	}
	if err := requireOneRow(res, fmt.Sprintf("wsm: workspace %s", id)); err != nil {
		return change, err
	}
	return change, nil
}

// logCurrentChange records what a selection write changed beyond the
// current flag, after it committed.
func (s *store) logCurrentChange(op string, fields dlog.Context, change currentChange) {
	if change.committed.Valid {
		s.log.Info(op, "the selection left a recency walk's landing; the landing's selection instant is the walk's", dlog.Merge(fields, dlog.Context{
			"landing": change.committed.String,
		}))
	}
}

// SelectionWrite says what a Select writes when the workspace is not
// current already.
type SelectionWrite int

const (
	// SelectRecording makes the workspace current and stamps its
	// last-selected instant (SetCurrent).
	SelectRecording SelectionWrite = iota
	// SelectKeepingHistory makes the workspace current and keeps the instant
	// as a recency walk's landing (SetCurrentKeepingLastSelected).
	SelectKeepingHistory
)

// String names the write for the record.
func (w SelectionWrite) String() string {
	switch w {
	case SelectRecording:
		return "recording"
	case SelectKeepingHistory:
		return "keeping_history"
	}
	panic(fmt.Sprintf("wsm: unknown selection write %d", int(w)))
}

// Selection is what one Select changed, READ BACK INSIDE THE WRITE'S OWN
// TRANSACTION: the rows as the write left them, so a caller that keeps the
// registry in memory takes the selection from the same decision the store
// recorded, and the two can never disagree.
type Selection struct {
	// Current is the workspace the select made current.
	Current WorkspaceID
	// Again is true when Current was current already: a RE-SELECTION, which
	// changes no view, so the current flag and every instant stand and only
	// the attention marker is cleared.
	Again bool
	// Previous is the workspace that stopped being current, nil when none
	// was or on a re-selection.
	Previous *WorkspaceID
	// Workspaces are the rows of every workspace the write touched: the one
	// made current first, then the one that stopped being current and a
	// recency walk's landing it committed. Each appears once.
	Workspaces []Workspace
	// Repository is the repository holding Current, its section expanded.
	Repository Repository
	// Subsection is the subsection Current's family sits in, expanded; nil
	// when it sits in none.
	Subsection *Subsection
	// KeysNarrowedTo is the narrowing the write recorded beside the selection
	// (SidebarView.KeysNarrowedTo), nil for none.
	KeysNarrowedTo *WorkspaceID
}

// Select records the user's selection of workspace ID at AT as WRITE says,
// clears its attention marker, records NARROWED as the space the number keys
// are narrowed to (SidebarView.KeysNarrowedTo, nil for none), and answers the
// rows the write changed (Selection), all in ONE transaction. A workspace
// already current is a RE-SELECTION, decided in the same transaction: the
// current flag and every instant stand, and the narrowing is still recorded,
// since a shift-click on the selection narrows to it.
func (s *store) Select(ctx context.Context, id WorkspaceID, write SelectionWrite, narrowed *WorkspaceID, at time.Time) (Selection, error) {
	var stamp, walked *time.Time
	switch write {
	case SelectRecording:
		stamp = &at
	case SelectKeepingHistory:
		walked = &at
	default:
		panic(fmt.Sprintf("wsm: unknown selection write %d", int(write)))
	}
	const op = "daemon.wsm.select"
	fields := selectionFields(id, stamp, walked)
	fields["write"] = write.String()
	fields["keys_narrowed_to"] = nullWorkspace(narrowed)
	var (
		out    Selection
		change currentChange
		again  bool
	)
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		err := scanWorkspaceRow(ctx, tx, id, "is_current", &again)
		if err != nil {
			return err
		}
		if !again {
			if change, err = setCurrentTx(ctx, tx, id, stamp, walked); err != nil {
				return err
			}
		}
		if err := updateWorkspaceColumns(ctx, tx, id, workspaceColumn{name: "attention", value: false}); err != nil {
			return err
		}
		if err := mintSidebarView(ctx, tx); err != nil {
			return err
		}
		if _, err := tx.ExecContext(ctx, `UPDATE sidebar_view SET keys_narrowed_to = ? WHERE id = 1`, nullWorkspace(narrowed)); err != nil {
			return fmt.Errorf("wsm: record the keys' narrowing: %w", err)
		}
		out, err = readSelection(ctx, tx, id, change)
		out.KeysNarrowedTo = narrowed
		return err
	})
	if err != nil {
		return Selection{}, err
	}
	out.Again = again
	s.logCurrentChange(op, fields, change)
	return out, nil
}

// readSelection reads, inside TX, the rows a selection of ID changed.
func readSelection(ctx context.Context, tx *sql.Tx, id WorkspaceID, change currentChange) (Selection, error) {
	touched := []WorkspaceID{id}
	others := []WorkspaceID{}
	for _, other := range []sql.NullString{change.previous, change.committed} {
		if other.Valid {
			others = append(others, WorkspaceID(other.String))
		}
	}
	for _, other := range others {
		if !slices.Contains(touched, other) {
			touched = append(touched, other)
		}
	}
	out := Selection{Current: id}
	if change.previous.Valid {
		previous := WorkspaceID(change.previous.String)
		out.Previous = &previous
	}
	for _, ws := range touched {
		row, err := scanWorkspace(tx.QueryRowContext(ctx, `SELECT `+workspaceColumns+` FROM workspaces WHERE id = ?`, ws))
		if err != nil {
			return Selection{}, fmt.Errorf("wsm: read back the selected row %s: %w", ws, err)
		}
		out.Workspaces = append(out.Workspaces, row)
	}
	repo, err := scanRepository(tx.QueryRowContext(ctx, `SELECT `+repositoryColumns+` FROM repositories WHERE id = ?`, out.Workspaces[0].Repo))
	if err != nil {
		return Selection{}, fmt.Errorf("wsm: read back the selected workspace's repository: %w", err)
	}
	out.Repository = repo
	if sub := out.Workspaces[0].Subsection; sub != nil {
		read, err := leadSubsection(ctx, tx, *sub)
		if err != nil {
			return Selection{}, fmt.Errorf("wsm: read back the selected workspace's subsection: %w", err)
		}
		out.Subsection = &read
	}
	return out, nil
}

// Current reports the currently selected workspace, nil when none is.
func (s *store) Current(ctx context.Context) (*WorkspaceID, error) {
	var out *WorkspaceID
	err := s.read(ctx, "daemon.wsm.current", dlog.Context{}, func(ctx context.Context) error {
		id, err := optionalWorkspaceID(ctx, s.q(ctx), `SELECT id FROM workspaces WHERE is_current = 1`)
		out = id
		return err
	})
	return out, err
}

// optionalWorkspaceID answers the one workspace id QUERY selects, nil when it
// selects none. Every read of a workspace that may not exist scans through
// it, so "none" is always nil and never a zero id.
func optionalWorkspaceID(ctx context.Context, q rowQuerier, query string, args ...any) (*WorkspaceID, error) {
	var id WorkspaceID
	err := q.QueryRowContext(ctx, query, args...).Scan(&id)
	if errors.Is(err, sql.ErrNoRows) {
		return nil, nil
	}
	if err != nil {
		return nil, err
	}
	return &id, nil
}

// deleteRepositoryRows deletes a repository's own records: its row, and the
// merge queue's per-repository row. It is the ONE removal of a repository
// record; Forget reaches it when a repository's last workspace goes, and
// RetireRepository when a repository's directory is gone.
func deleteRepositoryRows(ctx context.Context, tx *sql.Tx, repo RepoID, repoDir string) error {
	if _, err := tx.ExecContext(ctx, `DELETE FROM repositories WHERE id = ?`, repo); err != nil {
		return err
	}
	// The merge queue's per-repository row is keyed by the repository's own
	// dir rather than by its id, so the cascade cannot reach it. A pause flag
	// for a repository no workspace is registered under names the same path
	// the repository row just stopped naming.
	if _, err := tx.ExecContext(ctx, `DELETE FROM merge_queue_repos WHERE repo_key = ?`, repoDir); err != nil {
		return err
	}
	return nil
}

// Forget deletes a workspace's every record — the nuke's durable half, and the
// whole of the forget verb. The dependent rows cascade; the creation job, which
// predates registration and so carries no reference, is deleted here in the
// same transaction.
//
// THE MAIN WORKTREE'S WORKSPACE IS REFUSED (ErrMainWorktreeInUse) while any
// other workspace is registered under its repository: it stands as long as the
// repository is known.
//
// THE REPOSITORY GOES TOO when the forgotten workspace was the last one
// registered under it -- which, the main worktree being refused until then, is
// always the main worktree's own. Registering a directory mints BOTH records and nothing
// else ever deleted the repository one, so every register-then-clean-up left a
// repository row naming a path that may no longer exist — and a row naming a
// deleted path breaks workspace and sink resolution elsewhere. A repository
// still referenced by another workspace is left exactly as it was.
//
// The whole deletion is ONE transaction: a Forget either removes every record
// or removes none, so a failure mid-way cannot leave a workspace whose
// repository is gone or a repository whose workspaces are.
func (s *store) Forget(ctx context.Context, id WorkspaceID) (ForgetReport, error) {
	var out ForgetReport
	err := s.write(ctx, "daemon.wsm.forget", dlog.Context{"workspace": string(id)}, func(ctx context.Context, tx *sql.Tx) error {
		out = ForgetReport{}
		var (
			repo    RepoID
			repoDir string
		)
		err := tx.QueryRowContext(ctx,
			`SELECT repositories.id, repositories.dir
			   FROM workspaces JOIN repositories ON repositories.id = workspaces.repo_id
			  WHERE workspaces.id = ?`, id).Scan(&repo, &repoDir)
		switch {
		case errors.Is(err, sql.ErrNoRows):
			return fmt.Errorf("wsm: workspace %s: %w", id, ErrNotFound)
		case err != nil:
			return err
		}
		// THE MAIN WORKTREE GOES ONLY WITH ITS REPOSITORY: its workspace
		// stands as long as the repository is known, so while any other
		// workspace is registered under the repository it is refused, nothing
		// deleted. As the repository's last workspace it takes the repository
		// with it below, exactly as any last workspace does.
		leads, err := workspaceLeads(ctx, tx, id)
		if err != nil {
			return err
		}
		if leads == SpaceRepository {
			// A space's lead holding no member is structure the repository
			// carries, not another workspace: it goes with the repository's
			// own lead.
			if _, err := tx.ExecContext(ctx, `DELETE FROM workspaces WHERE repo_id = ? AND leads IN ('subsection', 'one_shots', 'merge_queue')
				AND NOT EXISTS (SELECT 1 FROM workspaces m WHERE m.parent_id = workspaces.id OR m.queue_parent_id = workspaces.id)`, repo); err != nil {
				return err
			}
			var others int
			if err := tx.QueryRowContext(ctx, `SELECT count(*) FROM workspaces WHERE repo_id = ? AND id != ?`, repo, id).Scan(&others); err != nil {
				return err
			}
			if others > 0 {
				return fmt.Errorf("wsm: forget %s (%d other workspaces under %s): %w", id, others, repoDir, ErrMainWorktreeInUse)
			}
		}
		if _, err := tx.ExecContext(ctx, `DELETE FROM creation_jobs WHERE workspace_id = ?`, id); err != nil {
			return err
		}
		// ITS CHILDREN STAY IN THE TREE (spacetreeinvariants.go): each is
		// filed into the space it sits in before the workspace goes.
		if err := fileChildrenOf(ctx, tx, id); err != nil {
			return err
		}
		// THE WORKSPACE'S QUEUE ENTRIES GO WITH IT (a cascade), which can
		// hand the head of a line to the merge behind it: each queue it stood
		// on is restamped in this transaction, as writeQueue does.
		queues, err := queueKeysOf(ctx, tx, id)
		if err != nil {
			return err
		}
		res, err := tx.ExecContext(ctx, `DELETE FROM workspaces WHERE id = ?`, id)
		if err != nil {
			return err
		}
		if err := requireOneRow(res, fmt.Sprintf("wsm: workspace %s", id)); err != nil {
			return err
		}
		for _, key := range queues {
			if err := restampMergeSlots(ctx, tx, key, s.now()); err != nil {
				return err
			}
		}
		var remaining int
		if err := tx.QueryRowContext(ctx, `SELECT count(*) FROM workspaces WHERE repo_id = ?`, repo).Scan(&remaining); err != nil {
			return err
		}
		if remaining > 0 {
			return nil
		}
		if err := deleteRepositoryRows(ctx, tx, repo, repoDir); err != nil {
			return err
		}
		out.Repository = repo
		out.RepositoryDir = repoDir
		return nil
	})
	if err != nil {
		return ForgetReport{}, err
	}
	return out, nil
}
