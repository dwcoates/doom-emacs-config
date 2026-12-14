package sidebar

import (
	"fmt"
	"time"

	frontendv1 "agentrepl/proto/frontend/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/resolve/nameprefix"
	"agent-repld/internal/shimclient"
	"agent-repld/internal/wsm"
)

// rowContext is everything a row needs that is not the workspace record
// itself, assembled once per render rather than looked up per row.
type rowContext struct {
	// sessions are the durable session records, by workspace.
	sessions map[ids.WorkspaceID]*wsm.Session
	// selected is the current selection, nil when none is.
	selected *ids.WorkspaceID
	// cause is the operation whose fact is being rendered.
	cause string
	// causes names a combined commit's own cause per workspace it changed
	// (causeOf); nil outside one.
	causes map[ids.WorkspaceID]string
	// children are each workspace's children, by parent (childrenOf).
	children map[ids.WorkspaceID][]wsm.Workspace
	// arms are every workspace's status arm for this render (resolveArms),
	// decided before any row is drawn.
	arms map[ids.WorkspaceID]string
	// queue is every merge queue's space as this render draws it
	// (queueSpace): each row's standing in it and the head's stages.
	queue queueSpace
}

// causeOf is the operation a row's status arm change is attributed to: the
// last change to that workspace in the combined commit being rendered, else
// the commit's own cause.
func (rc rowContext) causeOf(ws ids.WorkspaceID) string {
	if cause, ok := rc.causes[ws]; ok {
		return cause
	}
	return rc.cause
}

// rowRepository names REC's repository as its section is headed
// (`frontend.v1.RosterRow.repository`). A workspace whose repository the
// registry does not carry is the invariant violation the sections already log
// and leave out of their grouping (assertRepositoryInvariant); its row is
// logged the same way and carries no repository.
func (r *resolver) rowRepository(rec wsm.Workspace, log dlog.Logger) *frontendv1.RosterRowRepository {
	if repo, ok := r.repositoryOf(rec); ok {
		return &frontendv1.RosterRowRepository{Name: repo.Name}
	}
	log.Error("daemon.sidebar.row_repository", "a row's workspace names a repository the registry does not carry, so the row names no repository",
		dlog.Context{
			"repo_id":             string(rec.Repo),
			"invariant_violation": "workspace.Repo names no registered repository",
			"remediation":         "re-register the workspace's directory, which mints its repository row, or forget the workspace",
		})
	return nil
}

// row composes one workspace's row, as every list draws it. Its family is
// its list's own row type's (openRow, backlogRow).
// row composes REC's row.
func (r *resolver) row(rec wsm.Workspace, rc rowContext, log dlog.Logger) *frontendv1.RosterRow {
	// A ROW WHOSE INPUTS DID NOT MOVE IS KEPT (kept.go): its facts were
	// derived from them, and its row built from them, by a render before.
	var key rowKey
	var k *kept
	if !r.readOnly {
		if arm, decided := rc.arms[rec.ID]; decided {
			k, key = r.state.keptOf(rec.ID), r.rowKeyOf(rec.ID, arm, rc)
			switch {
			case r.factsOnly && k.factsKept && k.factsKey == key:
				r.stats.factsKept++
				return &frontendv1.RosterRow{}
			case !r.factsOnly && k.row != nil && k.rowKey == key:
				r.stats.rowsKept++
				return k.row
			}
		}
	}
	s := r.state.workspace(rec.ID)
	session := rc.sessions[rec.ID]
	// THE ROW'S RECORDS ARE ITS WORKSPACE'S, in its own sink (logFor), never
	// the sink of whichever workspace's change ran the render.
	rowLog := r.logFor(rec.ID)

	var armName string
	var markers statusMarkers
	var wasViewed bool
	if r.readOnly {
		// AN ON-DEMAND ROW IS A READ (readRow): it draws the arm the roster
		// last derived for the workspace and derives nothing, so it reports no
		// result, no status change and no departure. A workspace no render
		// has derived yet is projected, and nothing of it is noted.
		armName = s.lastArm
		if !s.lastArmSeen {
			armName = statusArm(s, rec, session, r.footer.Status(rec.ID), r.now(), rowLog)
		}
		markers = r.statusMarkersOf(rec, s, armName, rowLog)
		wasViewed = s.viewed()
	} else {
		// THE ARM WAS DECIDED BEFORE ANY ROW (resolveArms), so the visibility
		// the rows are numbered by read the same arm this row draws.
		var decided bool
		armName, decided = rc.arms[rec.ID]
		if !decided {
			rowLog.Error("daemon.sidebar.row", "a row was drawn for a workspace the render decided no arm for",
				dlog.Context{"invariant_violation": "resolveArms covers every registry workspace"})
			panic(fmt.Sprintf("sidebar: no arm decided for workspace %s", rec.ID))
		}
		_, mirrored := r.state.incumbentArms[rec.ID]
		markers = r.statusMarkersOf(rec, s, armName, rowLog)
		r.noteResult(rec.ID, s, rowLog)
		// THE MARKER IS DERIVED FROM THE VIEWED FACT, in the same breath as
		// the status, so the row's display mode cannot lag its status by a
		// push (`wsState.viewedOn`).
		wasViewed = s.viewed()
		note := s.noteArm(armName)
		r.noteViewed(rec.ID, s, !mirrored, rowLog)
		if note.changed {
			r.logArmChange(rec.ID, armName, note.previous, rc.causeOf(rec.ID))
			r.noteStatusChange(rec.ID, s, !mirrored)
			if departureArm(armName) {
				r.departures = append(r.departures, departure{ws: rec.ID, arm: armName})
			}
		}
		// THE MARK IS NOTED BESIDE THE ARM, from the same markers the row
		// carries below, so the children tracker draws a child's bubble mark
		// exactly as its row draws its own (MarkSink).
		if mark := r.markOf(armName, markers); s.noteMark(mark) && r.markChanges != nil {
			r.pendingMarks = append(r.pendingMarks, markChange{ws: rec.ID, mark: mark})
		}
		k.factsKey, k.factsKept = key, true
		if r.factsOnly {
			r.stats.factsDerived++
			// A FACTS-ONLY RENDER (renderFacts) stops here: everything above
			// is what an agent or the durable record depends on, everything
			// below draws the row for a page nobody can see.
			return &frontendv1.RosterRow{}
		}
	}
	if !r.readOnly {
		r.stats.rowsBuilt++
	}
	viewed := s.viewed()
	current := rc.selected != nil && *rc.selected == rec.ID
	closed := recedes(rec, session)
	detachedLive := s.asyncLive()

	if !r.readOnly {
		rowLog.Debug("daemon.sidebar.row", "the roster resolved a row", dlog.Context{
			"status":        armName,
			"current":       current,
			"closed":        closed,
			"viewed":        viewed,
			"result":        s.result.String(),
			"reviving":      s.reviving,
			"detached_live": detachedLive,
			"was_viewed":    wasViewed,
		})
	}
	r.assertArm(armName, rowLog)

	// ONE READ OF THE MERGE AND THE CLOCK feeds both the when-column and the
	// turn boundary, so the two cannot disagree about a running turn or a
	// standing sync merge.
	mergeStartedAt, clock := r.footer.MergeStartedAt(rec.ID), r.footer.TurnClock(rec.ID)
	out := &frontendv1.RosterRow{
		Workspace: &frontendv1.RosterRowWorkspace{
			Workspace: rec.Ref()},
		// THE NAME WEARS ITS PREFIX (the priority icon first), decided once
		// for every surface that draws the name (nameprefix).
		Name:     &frontendv1.RosterRowName{Text: rec.Name, Prefix: nameprefix.Of(rec)},
		Current:  &frontendv1.RosterRowCurrent{Current: current},
		When:     when(rec, mergeStartedAt, clock),
		Detail:   detail(rec, s.summary, rc),
		Finished: &frontendv1.RosterRowFinished{Finished: closed},
		// ALWAYS SET: an editor opens the workspace only once this leaves
		// `pending`, so a row without it would never be opened.
		Availability: availability(s),
		// ALWAYS SET: what a click on the row does, read off the record as
		// the lists are (listOf).
		Click: clickOf(rec, rowLog),
	}
	// THE ROW'S VISIBILITY, as this render derived it (resolveVisibility).
	out.Visibility = visibilityOf(r.state.visibility[rec.ID])
	out.Repository = r.rowRepository(rec, rowLog)
	out.Queue = r.queueRowOf(rec, s, session, armName, rc, rowLog)
	// PRESENCE IS THE FACT, as `frontend.v1.RosterRowOneShotsMember` states
	// it: the row is drawn inside its one-shots space, whose header alone
	// draws the one-shot glyph (owner ruling B22).
	if r.state.oneShotsMembers[rec.ID] {
		out.OneShotsMember = &frontendv1.RosterRowOneShotsMember{}
	}
	setStatus(out, armName, rowLog)
	if attention(rec, current) {
		out.Attention = &frontendv1.RosterRowAttention{}
	}
	// PRESENCE IS THE MODE: the marker is set for PARTIAL and omitted for
	// FULL, exactly as `frontend.v1.RosterRowViewed` states it.
	if viewed {
		out.Viewed = &frontendv1.RosterRowViewed{}
	}
	// PRESENCE IS THE FACT, as `frontend.v1.RosterRowIdleAsyncUnread` states
	// it: set while the row is idle_async over a turn end the user has not
	// interacted with, resolved from the same viewed fact as the marker above.
	out.IdleAsyncUnread = idleAsyncUnreadMarker(s, armName, rowLog)
	// PRESENCE IS THE FACT, as `frontend.v1.RosterRowReviving` states it: set
	// while the revival is in flight, omitted otherwise.
	if s.reviving {
		out.Reviving = &frontendv1.RosterRowReviving{}
	}
	// THE PAGE VERDICT, derived before any row (resolvePages, page.go).
	out.Page = pageOf(r.state.page[rec.ID])
	// PRESENCE IS THE FACT, as `frontend.v1.RosterRowDetachedLive` states it:
	// set exactly while detached work counts as live (asyncLive), on any arm.
	// Every arm above the idle rung (thinking, a permission ask) can stand
	// beside it, so the status alone cannot say it.
	if detachedLive {
		out.DetachedLive = &frontendv1.RosterRowDetachedLive{}
	}
	// PRESENCE IS THE FACT, as `frontend.v1.RosterRowOneShot` states it: set
	// for a workspace created as a one-shot, for its whole life.
	out.OneShot = markers.oneShot
	// PRESENCE IS THE FACT, as `frontend.v1.RosterRowOpenOwnedPullRequest`
	// states it: set while the workspace owns a pull request still open.
	if s.openOwnedPullRequest {
		out.OpenOwnedPullRequest = &frontendv1.RosterRowOpenOwnedPullRequest{}
	}
	// PRESENCE IS THE FACT, as `frontend.v1.RosterRowContextHeat` states it:
	// set while the context holds ContextHeatTokens or more.
	if s.contextHeat != nil {
		out.ContextHeat = &frontendv1.RosterRowContextHeat{WindowFill: *s.contextHeat}
	}
	// PRESENCE IS THE FACT, as `frontend.v1.RosterRowOpening` states it: set
	// while an open of the workspace is in flight, when the status is
	// `inactive` and the row takes no click.
	if s.opening {
		out.Opening = &frontendv1.RosterRowOpening{}
	}
	// PRESENCE IS THE FACT, as `frontend.v1.RosterRowMergeTurn` states it:
	// set while the workspace's own merge is in flight and its session runs a
	// turn, which the arm draws.
	out.MergeTurn = markers.mergeTurn
	// PRESENCE IS THE FACT, as `frontend.v1.RosterRowMergePaused` states it:
	// set while a merge indicator the row draws is on a paused queue.
	out.MergePaused = markers.mergePaused
	// THE DURABLE SELECTION INSTANT, for ordering only: clients order
	// most-recently-selected first by it (the landing after a close, the
	// editor's jump to the most recent workspace), and it survives a restart
	// of every client because it is WSM's. Unset when never selected.
	out.LastSelected = lastSelected(rec)
	out.LastInteracted = lastInteracted(rec, s)
	// THE DURABLE TURN-END INSTANT, for ordering only: the editor's jump to
	// the workspace that most recently finished ranks by it. Unset when no
	// turn of the workspace has closed.
	out.LastTurnEnded = lastTurnEnded(rec)
	// THE TURN-ACTIVITY INSTANT, for ordering only: the editor's one-line tab
	// bar keeps the tabs whose turns most recently moved. Unset when no turn
	// has started.
	out.LastTurnBoundary = lastTurnBoundary(rec, mergeStartedAt, clock)
	// THE TURN-START INSTANT, for ordering only: the editor's jump to the
	// workspace that most recently started a turn ranks by it. Unset when no
	// turn has started.
	out.LastTurnStarted = lastTurnStarted(rec, clock)
	// THE DURABLE CLOSE RECORD, for filtering and ordering only: the editor's
	// switcher offers the workspaces the user most recently closed. Unset
	// while open, and on a close that predates the record.
	out.Finish = closure(rec, rowLog)
	// THE UPDATE RECENCY, for ordering only: the editor's switcher offers
	// workspaces most-recently-updated first. Always set.
	out.LastUpdated = lastUpdated(rec, s.statusChangedAt)
	if !r.readOnly {
		k.row, k.rowKey = out, key
	}
	return out
}

// clickOf resolves what a click on REC's row does
// (frontend.v1.RosterRowClick), from the list the record sorts it into
// (listOf): an open workspace is selected, a backlogged one shown again, and
// a closed one reopened, with its merge's revert offered when it merged. A
// chat thread and a retired intake workspace are drawn as no row, so a row
// built for one is a defect.
func clickOf(rec wsm.Workspace, log dlog.Logger) *frontendv1.RosterRowClick {
	switch l := listOf(rec); l {
	case listOpen:
		return &frontendv1.RosterRowClick{Click: &frontendv1.RosterRowClick_Select{Select: &frontendv1.RosterRowClickSelect{}}}
	case listBacklog:
		return &frontendv1.RosterRowClick{Click: &frontendv1.RosterRowClick_Show{Show: &frontendv1.RosterRowClickShow{}}}
	case listMerged:
		return &frontendv1.RosterRowClick{Click: &frontendv1.RosterRowClick_Reopen{
			Reopen: &frontendv1.RosterRowClickReopen{Revert: &frontendv1.RosterRowClickReopenRevert{}}}}
	case listClosed:
		return &frontendv1.RosterRowClick{Click: &frontendv1.RosterRowClick_Reopen{Reopen: &frontendv1.RosterRowClickReopen{}}}
	default:
		log.Error("daemon.sidebar.row", "a row was built for a workspace that no row list draws", dlog.Context{
			"workspace_id": string(rec.ID), "list": int(l), "thread": rec.IsThread(), "closed": rec.Finished, "intake": rec.Intake,
			"invariant_violation": "only an open, backlogged, merged or closed workspace has a row"})
		panic(fmt.Sprintf("sidebar: a row was built for workspace %s, which is drawn in no row list (list %d)", rec.ID, l))
	}
}

// availability resolves whether an editor may open the workspace yet
// (frontend.v1.RosterRowAvailability): AVAILABLE once a link has connected
// under this daemon, which never lapses; otherwise PENDING while a bring-up is
// under way; otherwise UNAVAILABLE when the link is dead (it died before it
// ever connected, the condition `start_failed` draws); otherwise AVAILABLE,
// since a workspace with nothing under way and nothing failed has nothing to
// wait for.
func availability(s *wsState) *frontendv1.RosterRowAvailability {
	switch {
	case s.everConnected:
		return &frontendv1.RosterRowAvailability{Availability: &frontendv1.RosterRowAvailability_Available{
			Available: &frontendv1.RosterRowAvailabilityAvailable{}}}
	case s.bringingUp:
		return &frontendv1.RosterRowAvailability{Availability: &frontendv1.RosterRowAvailability_Pending{
			Pending: &frontendv1.RosterRowAvailabilityPending{}}}
	case s.linkSeen && s.link == shimclient.LinkDead:
		return &frontendv1.RosterRowAvailability{Availability: &frontendv1.RosterRowAvailability_Unavailable{
			Unavailable: &frontendv1.RosterRowAvailabilityUnavailable{}}}
	default:
		return &frontendv1.RosterRowAvailability{Availability: &frontendv1.RosterRowAvailability_Available{
			Available: &frontendv1.RosterRowAvailabilityAvailable{}}}
	}
}

// interactedAt resolves a workspace's interaction recency: the later of the
// instant this resolver heard (SetInteracted) and the durable record's, or nil
// for a workspace the user never interacted with. It is the ONE reading every
// row that states the recency takes (lastInteracted, the thread rows), and S
// may be nil for a workspace this resolver holds no facts of.
func interactedAt(rec wsm.Workspace, s *wsState) *time.Time {
	at := rec.InteractedAt
	if s != nil && s.interactedAt != nil && (at == nil || s.interactedAt.After(*at)) {
		at = s.interactedAt
	}
	return at
}

// lastInteracted states a workspace row's interaction recency (interactedAt),
// nil for a workspace the user never interacted with. Like lastSelected it is
// never drawn.
func lastInteracted(rec wsm.Workspace, s *wsState) *frontendv1.RosterRowLastInteracted {
	at := interactedAt(rec, s)
	if at == nil {
		return nil
	}
	return &frontendv1.RosterRowLastInteracted{AtMs: at.UnixMilli()}
}

// lastSelected resolves the row's durable selection instant, or nil for a
// workspace the user never selected. It is NOT the when-column (see when):
// the column shows activity, and this field is never drawn.
func lastSelected(rec wsm.Workspace) *frontendv1.RosterRowLastSelected {
	if rec.LastSelectedAt == nil {
		return nil
	}
	return &frontendv1.RosterRowLastSelected{AtMs: rec.LastSelectedAt.UnixMilli()}
}

// lastTurnEnded resolves the row's durable turn-end instant, or nil for a
// workspace none of whose turns has closed. Like lastSelected it is never
// drawn: the when-column shows the running turn, not this.
func lastTurnEnded(rec wsm.Workspace) *frontendv1.RosterRowLastTurnEnded {
	if rec.LastTurnEndedAt == nil {
		return nil
	}
	return &frontendv1.RosterRowLastTurnEnded{AtMs: rec.LastTurnEndedAt.UnixMilli()}
}

// runningTurnStart answers the start of the turn the footer clock shows
// RUNNING, in epoch ms, or nil when none runs: a clock with a start and an end
// is the last turn's, frozen. The one reading of "a turn is running" every row
// field resolved from the clock shares.
func runningTurnStart(clock *frontendv1.FooterClock) *int64 {
	if clock.TurnStartedAtMs == nil || clock.TurnEndedAtMs != nil {
		return nil
	}
	return clock.TurnStartedAtMs
}

// lastTurnBoundary resolves the row's newest turn start or end
// (frontend.v1.RosterRowLastTurnBoundary), or nil when it has none. Turn
// boundaries alternate, so the newest is the running turn's start when a turn
// runs and the last end otherwise -- except under a SYNC MERGE, which
// continues the turn that finished into it (owner ruling, 2026-10-31: the
// workspace takes no prompt, so to the user the merge is still that turn),
// and so counts from that turn's START (wsm MergeTurnStartedAt) whatever
// turns the merge itself runs. mergeStartedAt and clock are the footer's
// published facts the when-column reads too.
func lastTurnBoundary(rec wsm.Workspace, mergeStartedAt *int64, clock *frontendv1.FooterClock) *frontendv1.RosterRowLastTurnBoundary {
	var at *time.Time
	switch {
	case mergeStartedAt != nil:
		at = rec.MergeTurnStartedAt
	case runningTurnStart(clock) != nil:
		return &frontendv1.RosterRowLastTurnBoundary{AtMs: *runningTurnStart(clock)}
	default:
		at = rec.LastTurnEndedAt
	}
	if at == nil {
		return nil
	}
	return &frontendv1.RosterRowLastTurnBoundary{AtMs: at.UnixMilli()}
}

// lastTurnStarted resolves the row's newest turn START
// (frontend.v1.RosterRowLastTurnStarted), or nil when no turn has started:
// the running turn's start from the footer clock while one runs (the same
// reading the boundary and the when-column share), else the durable newest
// start.
func lastTurnStarted(rec wsm.Workspace, clock *frontendv1.FooterClock) *frontendv1.RosterRowLastTurnStarted {
	if running := runningTurnStart(clock); running != nil {
		return &frontendv1.RosterRowLastTurnStarted{AtMs: *running}
	}
	if rec.LastTurnStartedAt == nil {
		return nil
	}
	return &frontendv1.RosterRowLastTurnStarted{AtMs: rec.LastTurnStartedAt.UnixMilli()}
}

// lastUpdated resolves the row's update recency
// (frontend.v1.RosterRowLastUpdated): the LATEST of the record's creation, its
// latest turn start or close, its close record, its backlogged instant, its merge
// landing, and its status change -- the durable one
// and LIVE, the one this daemon stamped (wsState.statusChangedAt), whichever
// is later. The selection instant is deliberately not among them: viewing a
// workspace is not an update to it. Like lastSelected it is never drawn.
func lastUpdated(rec wsm.Workspace, live *time.Time) *frontendv1.RosterRowLastUpdated {
	var closedAt *time.Time
	if rec.Finish != nil {
		closedAt = &rec.Finish.At
	}
	latest := rec.CreatedAt
	for _, at := range []*time.Time{rec.LastActivityAt, rec.LastTurnEndedAt, closedAt, rec.BackloggedAt, rec.MergedAt, rec.StatusChangedAt, live} {
		if at != nil && at.After(latest) {
			latest = *at
		}
	}
	return &frontendv1.RosterRowLastUpdated{AtMs: latest.UnixMilli()}
}

// closure resolves the row's durable finish record, or nil for an open
// workspace and for a finished one whose finish predates the record. A cause
// or an outcome outside wsm's declared set is impossible (the record refuses
// it at the write and at the read), so reaching one here fails hard. A finish
// recorded before outcomes were leaves the outcome unassigned.
func closure(rec wsm.Workspace, log dlog.Logger) *frontendv1.RosterRowFinish {
	if rec.Finish == nil {
		return nil
	}
	out := &frontendv1.RosterRowFinish{AtMs: rec.Finish.At.UnixMilli()}
	switch rec.Finish.By {
	case wsm.FinishByUser:
		out.By = &frontendv1.RosterRowFinish_User{User: &frontendv1.RosterRowFinishByUser{}}
	case wsm.FinishByAgent:
		out.By = &frontendv1.RosterRowFinish_Agent{Agent: &frontendv1.RosterRowFinishByAgent{}}
	case wsm.FinishByMerge:
		out.By = &frontendv1.RosterRowFinish_Merge{Merge: &frontendv1.RosterRowFinishByMerge{}}
	case wsm.FinishByDaemon:
		out.By = &frontendv1.RosterRowFinish_Daemon{Daemon: &frontendv1.RosterRowFinishByDaemon{}}
	default:
		log.Error("daemon.sidebar.closure", "the finish record names an undeclared cause", dlog.Context{"finished_by": string(rec.Finish.By)})
		panic(fmt.Sprintf("sidebar: workspace %s: undeclared finish cause %q", rec.ID, rec.Finish.By))
	}
	switch rec.Finish.Outcome {
	case wsm.OutcomeLanded:
		out.Outcome = &frontendv1.RosterRowFinish_Landed{Landed: &frontendv1.RosterRowFinishLanded{}}
	case wsm.OutcomeDelivered:
		out.Outcome = &frontendv1.RosterRowFinish_Delivered{Delivered: &frontendv1.RosterRowFinishDelivered{}}
	case wsm.OutcomeAbandoned:
		out.Outcome = &frontendv1.RosterRowFinish_Abandoned{Abandoned: &frontendv1.RosterRowFinishAbandoned{}}
	case wsm.OutcomeUnrecorded:
	default:
		log.Error("daemon.sidebar.closure", "the finish record names an undeclared outcome", dlog.Context{"finish_outcome": string(rec.Finish.Outcome)})
		panic(fmt.Sprintf("sidebar: workspace %s: undeclared finish outcome %q", rec.ID, rec.Finish.Outcome))
	}
	return out
}

// attention reports whether the row draws the attention marker.
//
// The marker is RAISED by a host notification (WSM's own flag, which the
// notification path sets) and CLEARED by selecting the workspace, or by the
// last ask that raised it settling (the workspace verbs' AsksSettled, which
// clears the same flag). Selection is
// what clears it, so the workspace being looked at never wears one: the daemon
// stamps the selection the moment SelectWorkspace arrives, and the marker goes
// with it rather than waiting for WSM to echo the clear back.
func attention(rec wsm.Workspace, current bool) bool {
	return rec.Attention && !current
}

// recedes reports whether the row draws GREYED. Two settled ends recede a row
// and they are deliberately one field rather than two: its editor state was
// CLOSED (a settled merge is closed too), or its session was KILLED. A merge
// time alone recedes nothing: OPEN BEATS MERGED, so a merged workspace that
// was reopened is drawn like any open one. Receding is orthogonal to the
// lifecycle — a receded workspace still has one — which is why it is not a
// status arm.
func recedes(rec wsm.Workspace, session *wsm.Session) bool {
	if rec.Finished {
		return true
	}
	return session != nil && session.Terminal != nil && session.Terminal.Kind == "killed"
}

// when resolves the when-column's ONE value.
//
// Precedence: MERGED WINS (that the workspace is done is the more interesting
// fact), else a SYNC MERGE the workspace's footer strip draws (owner
// request, 2026-10-14), counted from when it joined the queue, else the TURN
// CLOCK the strip shows (owner request, 2026-10-13): a running turn counts
// from the clock's own start instant, so the row and the strip read the same
// duration, and a workspace with no turn running counts from its durable last turn end
// (wsm LastTurnEndedAt), and draws "0s" if none has ended.
//
// A BACKLOGGED ROW IS THE STANDARD ROW (A17,
// docs/PLAN-sidebar-spaces-and-leads.md): its column is the turn clock an
// open row's is, never its hide or its cache's lapse. The
// RosterRowWhenBacklogged arm is no longer sent; a page of this build still
// draws it from a daemon of the previous one through a handover.
//
// THE MERGE OUTRANKS THE TURN: the turns a merge runs (its prompts, conflict
// resolution, fixing) are the merge's work, so the row counts the whole merge
// rather than restarting at each of them.
//
// Both instants are the footer's PUBLISHED ones (footer.Resolver's
// MergeStartedAt and TurnClock), never state this resolver keeps for itself,
// so the row and the strip cannot disagree; a clock with a start and an end
// is the last turn's, frozen, and no turn is running.
func when(rec wsm.Workspace, mergeStartedAt *int64, clock *frontendv1.FooterClock) *frontendv1.RosterRowWhen {
	out := &frontendv1.RosterRowWhen{}
	switch {
	case rec.MergedAt != nil:
		out.Shown = &frontendv1.RosterRowWhen_Merged{
			Merged: &frontendv1.RosterRowWhenMerged{AtMs: rec.MergedAt.UnixMilli()}}
	case mergeStartedAt != nil:
		out.Shown = &frontendv1.RosterRowWhen_SyncMerging{
			SyncMerging: &frontendv1.RosterRowWhenSyncMerging{StartedAtMs: *mergeStartedAt}}
	case runningTurnStart(clock) != nil:
		out.Shown = &frontendv1.RosterRowWhen_TurnRunning{
			TurnRunning: &frontendv1.RosterRowWhenTurnRunning{StartedAtMs: *runningTurnStart(clock)}}
	default:
		// THE DURABLE END INSTANT, never the footer clock's: the clock is
		// restated only from a history page, while the workspace record
		// survives any shutdown, so the count is right after a long one.
		idle := &frontendv1.RosterRowWhenNoTurnRunning{}
		if rec.LastTurnEndedAt != nil {
			ended := rec.LastTurnEndedAt.UnixMilli()
			idle.LastTurnEndedAtMs = &ended
		}
		out.Shown = &frontendv1.RosterRowWhen_NoTurnRunning{NoTurnRunning: idle}
	}
	return out
}

// detail composes the expanded panel. Each line is OMITTED when there is
// nothing to say rather than drawn blank, which is why each is its own message
// rather than a string on the panel. The commit count is the record's as the
// last turn close (or, merged, the landing) left it; a workspace never counted
// carries no count line.
func detail(rec wsm.Workspace, summary string, rc rowContext) *frontendv1.RosterRowDetail {
	out := &frontendv1.RosterRowDetail{}
	if rec.Branch != "" {
		out.Branch = &frontendv1.RosterRowDetailBranch{Name: rec.Branch}
	}
	if rec.ParentBranch != "" {
		out.ParentBranch = &frontendv1.RosterRowDetailParentBranch{Name: rec.ParentBranch}
	}
	if summary != "" {
		out.Summary = &frontendv1.RosterRowDetailSummary{Text: summary}
	}
	if rec.CommitCount != nil {
		out.Commits = &frontendv1.RosterRowDetailCommits{Count: *rec.CommitCount}
	}
	out.MergeStages = rc.queue.stagesOf(rec)
	for _, child := range rc.children[rec.ID] {
		item := &frontendv1.RosterRowDetailChild{
			Workspace: child.Ref(),
			Name:      child.Name,
		}
		if recedes(child, rc.sessions[child.ID]) {
			item.Receded = &frontendv1.RosterRowDetailChildReceded{}
		}
		out.Children = append(out.Children, item)
	}
	return out
}

// childrenOf answers each workspace's children over the WHOLE registry, in
// roster order: every workspace whose recorded parent is that workspace,
// whichever section draws it. Unlike nest, which nests a row only under a
// parent drawn beside it, the detail panel names every child. A workspace
// recorded as its own parent is ill-formed and lists nothing.
func childrenOf(in []wsm.Workspace) map[ids.WorkspaceID][]wsm.Workspace {
	out := map[ids.WorkspaceID][]wsm.Workspace{}
	for _, ws := range sortWorkspaces(in) {
		if ws.Parent == nil || *ws.Parent == ws.ID {
			continue
		}
		out[*ws.Parent] = append(out[*ws.Parent], ws)
	}
	return out
}

// firstLine is the summary's whole rule: the last prompt's FIRST LINE. A
// prompt is often a paragraph and the row has one line to give it.
func firstLine(text string) string {
	for i, c := range text {
		if c == '\n' {
			return text[:i]
		}
	}
	return text
}

// noteResult queues a report of the workspace's last turn result when it
// differs from what the durable record holds, for mutate to hand the result
// sink once the lock is released.
func (r *resolver) noteResult(ws ids.WorkspaceID, s *wsState, log dlog.Logger) {
	snapshot := s.resultSnapshot()
	if sameResult(snapshot, s.persisted) {
		return
	}
	s.persisted = snapshot
	if r.results == nil {
		return
	}
	log.Debug("daemon.sidebar.result_changed", "the last turn result changed; the durable record is told", dlog.Context{
		"result": s.result.String(), "end": s.turnEndArm(),
	})
	r.pendingResults = append(r.pendingResults, resultChange{ws: ws, result: snapshot})
}

// noteViewed queues a report of the workspace's viewed fact when it differs
// from what the durable record holds, for mutate to hand the viewed sink once
// the lock is released. A MIRRORED row's fact is not durable here, as its
// status change is not (noteStatusChange): the incumbent is its writer.
func (r *resolver) noteViewed(ws ids.WorkspaceID, s *wsState, durable bool, log dlog.Logger) {
	if s.viewedArm == s.persistedViewed || !durable {
		return
	}
	s.persistedViewed = s.viewedArm
	if r.viewedChanges == nil {
		return
	}
	log.Debug("daemon.sidebar.viewed_changed", "the viewed fact changed; the durable record is told", dlog.Context{
		"viewed_on": s.viewedArm,
	})
	r.pendingViewed = append(r.pendingViewed, viewedChange{ws: ws, arm: s.viewedArm})
}

// noteStatusChange stamps the workspace's live status change instant at the
// moment its published arm moved, and, when DURABLE, queues the instant for
// mutate to hand the status change sink once the lock is released.
//
// A MIRRORED ARM'S MOVE IS NOT DURABLE HERE: it is the incumbent's own status
// change, which the incumbent keeps durable as the workspace's writer, and a
// joining daemon's handle refuses every write until it adopts.
func (r *resolver) noteStatusChange(ws ids.WorkspaceID, s *wsState, durable bool) {
	at := r.now()
	s.statusChangedAt = &at
	if r.statusChanges == nil || !durable {
		return
	}
	r.pendingStatusChanges = append(r.pendingStatusChanges, statusChange{ws: ws, at: at})
}

// departureArm reports whether ARM says a merge is taking the row's
// workspace: `merging` from the merge's start, `merged` once it landed. The
// merge removes the workspace's worktree, so the editor must hold one of
// these before the directory goes (applyBatch publishes them while quiet).
func departureArm(arm string) bool {
	return arm == "merging" || arm == "merged"
}

// logArmChange records a row's PUBLISHED status arm whenever it changes, and
// only then, on that workspace's own log sink. It is the roster's half of the
// footer's `daemon.footer.status_arm_changed`: with both, a disagreement
// between the strip and the sidebar or tab bar is diagnosable from the log
// alone, and a row that never leaves a fault shows which fact last moved it.
// The caller holds r.mu (logFor reads the registry).
func (r *resolver) logArmChange(ws ids.WorkspaceID, arm, previous, cause string) {
	r.logFor(ws).Info("daemon.sidebar.status_arm_changed", "the roster published a new status arm for the row",
		dlog.Context{"arm": arm, "previous_arm": previous, "cause": cause})
}
