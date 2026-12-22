package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"
	"os"
	"strconv"
	"strings"
	"time"

	"agent-repld/internal/dlog"
)

// THE WORKSPACE STATE DATABASE IS THE USER'S DATA, and it is carried FORWARD,
// never thrown away.
//
// This file exists because the opposite rule shipped and cost a person their
// whole workspace state: a purely additive layout change (one new table) took
// the layout stamp from 3 to 4, and the deployed daemon then refused every
// database written by the build before it — so the daemon exited at boot and
// nothing served their editor at all. A layout change that can be EXPRESSED as
// a migration is applied; only a layout this build genuinely cannot interpret
// is refused, and a refusal never rewrites the file it refused.
//
// A DOWNGRADE IS NOT A MIGRATION. A file stamped NEWER than this build was
// written by a build that knew things this one does not, so it is refused
// rather than "migrated" backwards into a shape that silently drops whatever
// the newer build recorded.

// migration is ONE step forward: the statements that turn a file stamped with
// To-1 into a file stamped with To. Steps are dense and ordered, so the list
// itself is the only place a layout version is introduced.
type migration struct {
	// To is the layout version the file carries once this step has committed.
	To int
	// Name says what the step does, for the record the open path writes.
	Name string
	// Kind says whether the build BEFORE this step keeps working against the
	// file once the step has run. It decides how a deploy that crosses the
	// step is rolled out (see MigrationKind), so every step declares one.
	Kind MigrationKind
	// DDL is the whole step, run as one script inside the step's transaction.
	// Empty for a step that is a Rewrite alone.
	DDL string
	// Rewrite, when set, runs in the same transaction after DDL: the part of
	// a step SQL cannot say, such as re-encoding stored protobuf rows. Nil for
	// a step that is DDL alone.
	Rewrite func(ctx context.Context, tx *sql.Tx, log dlog.Logger) error
}

// MigrationKind is what one migration step means for the build before it.
//
// AN ADDITIVE STEP IS HANDED OVER; ONLY A BREAKING STEP IS A RESTART. An
// additive step (a new table, a new column with a default or NULL, a backfill
// of a value the old build never read) leaves the old build working: its
// statements name their columns, so a wider schema is invisible to it. The
// joining successor applies such a step while the incumbent still serves
// (OpenJoining), and the deploy hands over as it does for any build. A
// breaking step (a dropped or renamed column or table, a column whose meaning
// changed) would break the incumbent's statements mid-flight, so it needs
// the incumbent gone first: the deploy restarts across it.
//
// A CHANGE THAT WOULD BREAK IS SHIPPED AS AN ADDITIVE STEP AND A CONTRACT
// STEP: the additive step adds the new shape beside the old (the code writes
// both and reads the new), and the contract step drops the old shape once no
// running build reads it, which the successor does itself when its incumbent
// exits (MigrationContract). Neither is a restart: every deploy is a handover,
// and the two daemons serve side by side for as long as a busy turn holds the
// old one.
//
// "ADDITIVE" IS PROVED, NOT DECLARED: the merge queue's handover check runs
// the serving build's probe against a file this build joined, and the
// landing fails when the serving build cannot read or write it
// (handoverprobe.go, daemon/internal/handovercheck). Layout 245, declared
// additive, wrote a row the layout-244 build refused (2026-12-05).
type MigrationKind int

// The migration kinds. The zero value is no kind at all, which the guard test
// refuses: a step that does not say is never guessed at.
const (
	migrationUnmarked MigrationKind = iota
	// MigrationAdditive is a step the previous build keeps working across.
	MigrationAdditive
	// MigrationBreaking is a step the previous build cannot survive. NO NEW
	// STEP IS BREAKING (owner ruling, 2026-11-15): a breaking step forced a
	// stop-then-start deploy that waited on every busy turn, and the 0.443
	// restart held every workspace for 8 minutes. A change that would break
	// is an additive step now and a MigrationContract step for what it
	// retires (TestNoStepPastTheLastBreakingOneBreaks).
	MigrationBreaking
	// MigrationContract is a step that only REMOVES a shape or rows no build
	// still running reads: a dropped table, column, index or trigger, deleted
	// rows. It runs only on a handle no predecessor shares -- a fresh boot's,
	// or a successor's once the incumbent has exited (DB.ApplyContracts) --
	// so a handover never waits on it.
	//
	// A CONTRACT STEP ADDS AND REWRITES NOTHING, so it commutes with every
	// later step that is no contract: a join applies those past the
	// contracts it owes (layoutstamp.go), and the file then holds every shape
	// the build reads whatever is still owed. A step that adds a shape, or
	// repairs rows, is additive, however it is placed in the list
	// (TestAContractStepOnlyRemoves).
	MigrationContract
	// MigrationConstraint is a step that only TIGHTENS what may be written:
	// it repairs rows to the shape the rule wants and adds triggers that
	// refuse (RAISE) a write breaking it. It is DEFERRED AS A CONTRACT IS: it
	// runs only on a handle no predecessor shares (DB.ApplyContracts), so the
	// incumbent never meets a refusal its own build would never expect, and a
	// join applies later steps past it.
	//
	// A CONSTRAINT STEP IS IDEMPOTENT, so it commutes with later steps as a
	// contract does: its repairs are no-ops on rows already in shape, its
	// triggers are created only if they do not exist, and it adds no shape a
	// build reads (TestAConstraintStepOnlyRepairsAndRefuses). An additive
	// step before it repairs the rows while the incumbent still serves.
	MigrationConstraint
)

// deferred reports whether a step of kind K waits until the daemon serves
// alone: a contract's removal, or a constraint's refusal, neither of which a
// running predecessor may meet.
func (k MigrationKind) deferred() bool {
	return k == MigrationContract || k == MigrationConstraint
}

// lastBreakingLayout is the To of the last breaking step this repository
// ever shipped; every step past it is additive or a contract.
const lastBreakingLayout = 141

// String names the kind as the deploy's flag answer spells it.
func (k MigrationKind) String() string {
	switch k {
	case MigrationAdditive:
		return "additive"
	case MigrationBreaking:
		return "breaking"
	case MigrationContract:
		return "contract"
	case MigrationConstraint:
		return "constraint"
	default:
		return "unmarked"
	}
}

// migrations is the ordered list of every step this build can apply, ascending
// by To, each one past the step before it. The last entry's To IS
// LayoutVersion, which is derived from it.
//
// EACH STEP REUSES THE FRESH-FILE DDL rather than restating it, so a migrated
// file and a created one cannot drift into two different shapes. The one
// exception is a table a later step reshapes (agent_repl_session: layout 21
// created it, layout 26 dropped two of its columns; account_usage: layout 24
// created it, layout 91 dropped the columns nothing produces;
// workspace_summaries: layout 56 created it, layout 110 dropped its digest
// columns), whose earlier
// steps keep their text as shipped; a test pins that each migrated table
// matches a fresh one.
var migrations = []migration{
	{To: 4, Name: "ported_prompts", Kind: MigrationAdditive, DDL: portedPromptsDDL},
	{To: 5, Name: "host_session_identity_backfill", Kind: MigrationAdditive, DDL: hostSessionIdentityBackfillDDL},
	{To: 6, Name: "creation_jobs_drop_one_shot_finish", Kind: MigrationBreaking, DDL: creationJobsDropOneShotFinishDDL},
	{To: 7, Name: "sessions_selected_config_dir", Kind: MigrationAdditive, DDL: sessionsSelectedConfigDirDDL},
	{To: 8, Name: "workspaces_spawned_shim_pid", Kind: MigrationAdditive, DDL: spawnedShimPidDDL},
	{To: 9, Name: "workspaces_last_activity_at", Kind: MigrationAdditive, DDL: lastActivityAtDDL},
	{To: 10, Name: "feed_text_scale", Kind: MigrationAdditive, DDL: feedTextScaleDDL},
	{To: 11, Name: "idempotency_keys_accepted_at", Kind: MigrationAdditive, DDL: acceptedAtDDL},
	{To: 12, Name: "held_prompts_delivery", Kind: MigrationAdditive, DDL: heldPromptsDeliveryDDL},
	{To: 13, Name: "workspaces_turn_result", Kind: MigrationAdditive, DDL: turnResultDDL},
	{To: 14, Name: "held_prompts_act_and_coalesced", Kind: MigrationAdditive, DDL: heldPromptsActDDL},
	{To: 15, Name: "merge_queue_source", Kind: MigrationAdditive, DDL: mergeQueueSourceDDL},
	{To: 16, Name: "durable_feed_rows", Kind: MigrationAdditive, DDL: durableFeedRowsDDL},
	{To: 17, Name: "repositories_folded", Kind: MigrationAdditive, DDL: repositoriesFoldedDDL},
	{To: 18, Name: "rolled_back_turns", Kind: MigrationAdditive, DDL: rolledBackTurnsDDL},
	{To: 19, Name: "news_digest", Kind: MigrationAdditive, DDL: newsDigestDDL},
	{To: 20, Name: "news_digest_redisplay", Kind: MigrationAdditive, DDL: newsDigestRedisplayDDL},
	{To: 21, Name: "agent_repl_session", Kind: MigrationAdditive, DDL: agentReplSessionLayout21DDL},
	{To: 22, Name: "news_digest_history", Kind: MigrationAdditive, DDL: newsDigestHistoryDDL},
	{To: 23, Name: "sidebar_view", Kind: MigrationAdditive, DDL: sidebarViewDDL},
	{To: 24, Name: "account_usage", Kind: MigrationAdditive, DDL: accountUsageLayout24DDL},
	{To: 25, Name: "account_usage_seat_spend", Kind: MigrationAdditive, DDL: accountUsageSeatDDL},
	{To: 26, Name: "agent_repl_session_drop_traffic", Kind: MigrationBreaking, DDL: agentReplSessionDropTrafficDDL},
	{To: 27, Name: "reveal_gaps", Kind: MigrationAdditive, DDL: revealGapsDDL},
	{To: 28, Name: "merge_progress", Kind: MigrationAdditive, DDL: mergeProgressDDL},
	{To: 29, Name: "sidebar_view_maturity_folds", Kind: MigrationAdditive, DDL: maturityFoldsDDL},
	{To: 30, Name: "reveal_burst_gaps", Kind: MigrationAdditive, DDL: revealBurstGapsDDL},
	{To: 31, Name: "reveal_block_speeds", Kind: MigrationAdditive, DDL: revealBlockSpeedsDDL},
	{To: 32, Name: "hidden_workspaces", Kind: MigrationAdditive, DDL: hiddenWorkspacesDDL},
	{To: 33, Name: "merge_workspaces", Kind: MigrationAdditive, DDL: mergeWorkspacesDDL},
	{To: 34, Name: "commit_count", Kind: MigrationAdditive, DDL: commitCountDDL},
	{To: 35, Name: "workspaces_place", Kind: MigrationAdditive, DDL: workspacePlaceDDL},
	{To: 36, Name: "merge_queue_front", Kind: MigrationAdditive, DDL: mergeQueueFrontDDL},
	{To: 37, Name: "merge_rollout_hold", Kind: MigrationAdditive, DDL: mergeRolloutHoldDDL},
	{To: 38, Name: "owed_resumptions", Kind: MigrationAdditive, DDL: owedResumptionsDDL},
	{To: 39, Name: "sync_async_merges", Kind: MigrationAdditive, DDL: syncAsyncMergesDDL},
	{To: 40, Name: "viewed_workspaces", Kind: MigrationAdditive, DDL: viewedWorkspacesDDL},
	{To: 41, Name: "detached_landings", Kind: MigrationAdditive, DDL: landedDDL},
	{To: 42, Name: "signed_in_turns", Kind: MigrationAdditive, DDL: signedInTurnsDDL},
	{To: 43, Name: "workspaces_hidden_and_dwelt_at", Kind: MigrationAdditive, DDL: hiddenAndDweltAtDDL},
	{To: 44, Name: "compact_after_merge", Kind: MigrationAdditive, DDL: compactAfterDDL},
	{To: 45, Name: "async_merge_landing_effects", Kind: MigrationAdditive, DDL: asyncLandingDDL},
	{To: 46, Name: "sidebar_view_open_folded", Kind: MigrationAdditive, DDL: openFoldedDDL},
	{To: 47, Name: "fork_lineage", Kind: MigrationAdditive, DDL: forkLineageDDL},
	{To: 48, Name: "hidden_cache_lapse", Kind: MigrationAdditive, DDL: cacheLapseDDL},
	{To: 49, Name: "merge_version_increment", Kind: MigrationAdditive, DDL: versionIncrementDDL},
	{To: 50, Name: "owed_handbacks", Kind: MigrationAdditive, DDL: owedHandBacksDDL},
	{To: 51, Name: "async_merge_actions", Kind: MigrationAdditive, DDL: asyncMergeActionsDDL},
	{To: 52, Name: "workspace_closure", Kind: MigrationAdditive, DDL: closureDDL},
	{To: 53, Name: "merge_racing_disabled", Kind: MigrationAdditive, DDL: racingDisabledDDL},
	{To: 54, Name: "workspaces_status_changed_at", Kind: MigrationAdditive, DDL: statusChangedAtDDL},
	{To: 55, Name: "merge_queue_subscriptions", Kind: MigrationAdditive, DDL: mergeQueueSubscriptionsDDL},
	{To: 56, Name: "workspace_summaries", Kind: MigrationAdditive, DDL: workspaceSummariesLayout56DDL},
	{To: 57, Name: "cold_read_payments", Kind: MigrationAdditive, DDL: coldReadPaymentsDDL},
	{To: 58, Name: "sidebar_arrangement", Kind: MigrationAdditive, DDL: arrangementDDL},
	{To: 59, Name: "subsection_folds", Kind: MigrationAdditive, DDL: subsectionFoldsDDL},
	{To: 60, Name: "workspace_derivation", Kind: MigrationAdditive, DDL: derivationDDL},
	{To: 61, Name: "async_merge_maker", Kind: MigrationAdditive, DDL: asyncMergeMakerDDL},
	{To: 62, Name: "workspace_subscriptions", Kind: MigrationAdditive, DDL: workspaceSubscriptionsDDL},
	{To: 63, Name: "self_close", Kind: MigrationAdditive, DDL: selfCloseDDL},
	{To: 64, Name: "standings", Kind: MigrationAdditive, DDL: standingsDDL},
	{To: 65, Name: "prompt_sent_by", Kind: MigrationAdditive, DDL: sentByDDL},
	{To: 66, Name: "subsection_slots", Kind: MigrationAdditive, DDL: subsectionSlotsDDL},
	{To: 67, Name: "deploy_holds", Kind: MigrationAdditive, DDL: deployHoldDDL},
	{To: 68, Name: "deploy_hooks", Kind: MigrationBreaking, DDL: deployHooksDDL, Rewrite: rewriteDeployQueueRows},
	{To: 69, Name: "merge_queue_untold_notices", Kind: MigrationAdditive, DDL: mergeQueueUntoldNoticesDDL},
	{To: 70, Name: "workspace_untold_notices", Kind: MigrationAdditive, DDL: workspaceUntoldNoticesDDL},
	{To: 71, Name: "principal_link", Kind: MigrationAdditive, DDL: principalLinkDDL},
	{To: 72, Name: "account_usage_windows", Kind: MigrationAdditive, DDL: accountUsageWindowsDDL},
	{To: 73, Name: "durable_rows_parsed_prose", Kind: MigrationAdditive, Rewrite: rewriteParsedProseRows},
	{To: 74, Name: "merge_queue_behind", Kind: MigrationAdditive, DDL: mergeQueueBehindDDL},
	{To: 75, Name: "merge_queue_lookup_indexes", Kind: MigrationAdditive, DDL: mergeQueueLookupIndexesDDL},
	{To: 76, Name: "sidebar_view_open_shows", Kind: MigrationAdditive, DDL: openShowsDDL},
	// IT IS ADDITIVE: the build before it already reads and writes only the
	// successors, so a rewritten row is the shape it draws (retiredshapes.go).
	{To: 77, Name: "durable_rows_retired_shapes", Kind: MigrationAdditive, Rewrite: rewriteRetiredShapeRows},
	{To: 78, Name: "threads", Kind: MigrationAdditive, DDL: threadsDDL},
	{To: 79, Name: "durable_rows_retired_merge_tabs", Kind: MigrationAdditive, Rewrite: dropRetiredMergeTabRows},
	{To: 80, Name: "agent_subsections", Kind: MigrationAdditive, DDL: agentSubsectionsDDL},
	{To: 81, Name: "last_keepalive", Kind: MigrationAdditive, DDL: lastKeepaliveDDL},
	{To: 82, Name: "reconnected_turns", Kind: MigrationAdditive, DDL: reconnectedTurnsDDL},
	{To: 83, Name: "merge_queue_pause_record", Kind: MigrationAdditive, DDL: mergeQueuePauseRecordDDL},
	{To: 84, Name: "account_default_models", Kind: MigrationAdditive, DDL: accountDefaultModelsDDL},
	{To: 85, Name: "workspace_links", Kind: MigrationAdditive, DDL: workspaceLinksDDL},
	{To: 86, Name: "queued_creates", Kind: MigrationAdditive, DDL: queuedCreatesDDL},
	{To: 87, Name: "workspace_book", Kind: MigrationAdditive, DDL: workspaceBookDDL},
	{To: 88, Name: "cold_gate", Kind: MigrationAdditive, DDL: coldGateDDL},
	{To: 89, Name: "selections", Kind: MigrationAdditive, DDL: selectionsDDL},
	{To: 90, Name: "cache_cold", Kind: MigrationAdditive, DDL: cacheColdDDL},
	{To: 91, Name: "account_usage_drop_unproduced", Kind: MigrationBreaking, DDL: accountUsageDropUnproducedDDL},
	{To: 92, Name: "link_ownership", Kind: MigrationAdditive, DDL: linkOwnershipDDL},
	{To: 93, Name: "workspace_slack_origins", Kind: MigrationAdditive, DDL: slackOriginsDDL},
	{To: 94, Name: "queue_drain_owed", Kind: MigrationAdditive, DDL: queueDrainOwedDDL},
	{To: 95, Name: "remote_control", Kind: MigrationAdditive, DDL: remoteControlDDL},
	{To: 96, Name: "pull_requests", Kind: MigrationAdditive, DDL: pullRequestsDDL},
	{To: 97, Name: "sidebar_view_merge_queue_folded", Kind: MigrationAdditive, DDL: mergeQueueFoldedDDL},
	{To: 98, Name: "walk_landing", Kind: MigrationAdditive, DDL: walkLandingDDL},
	{To: 99, Name: "persistent_wifi_lid_dim", Kind: MigrationAdditive, DDL: persistentWifiLidDimDDL},
	{To: 100, Name: "workspace_slack_posts", Kind: MigrationAdditive, DDL: slackPostsDDL},
	{To: 101, Name: "merge_queue_slot", Kind: MigrationAdditive, DDL: mergeQueueSlotDDL},
	{To: 102, Name: "lifecycle_hooks", Kind: MigrationAdditive, DDL: lifecycleHooksDDL},
	{To: 103, Name: "drop_workspace_slack_posts", Kind: MigrationBreaking, DDL: slackPostsDropDDL},
	{To: 104, Name: "github_merge_queues", Kind: MigrationAdditive, DDL: githubMergeQueuesDDL},
	{To: 105, Name: "owned_links_follow_the_merge_queue", Kind: MigrationBreaking, DDL: ownedLinksFollowTheMergeQueueDDL},
	{To: 106, Name: "cold_gate_backlog", Kind: MigrationAdditive, DDL: coldGateBacklogDDL},
	{To: 107, Name: "parked_terminal", Kind: MigrationBreaking, DDL: parkedTerminalDDL},
	{To: 108, Name: "children_folded", Kind: MigrationAdditive, DDL: childrenFoldedDDL},
	{To: 109, Name: "workspace_context_usage", Kind: MigrationAdditive, DDL: workspaceContextUsageDDL},
	{To: 110, Name: "workspace_summaries_drop_digest", Kind: MigrationBreaking, DDL: workspaceSummariesDropDigestDDL},
	{To: 111, Name: "one_pull_request_owner", Kind: MigrationBreaking, DDL: onePullRequestOwnerDDL},
	// IT IS ADDITIVE: the build before it reads a commit tab without the
	// section as one no agent resolved, and draws it (retiredconflictsections.go).
	{To: 112, Name: "durable_rows_retired_conflict_sections", Kind: MigrationAdditive, Rewrite: dropRetiredConflictSectionRows},
	{To: 113, Name: "queue_bypass", Kind: MigrationAdditive, DDL: queueBypassDDL},
	{To: 114, Name: "own_fork", Kind: MigrationAdditive, DDL: ownForkDDL},
	{To: 115, Name: "intake_workspaces", Kind: MigrationAdditive, DDL: intakeWorkspacesDDL},
	{To: 116, Name: "parked_clock", Kind: MigrationAdditive, DDL: parkedClockDDL},
	{To: 117, Name: "held_verdict_turn", Kind: MigrationAdditive, DDL: heldVerdictTurnDDL, Rewrite: retireUnjudgedVerdicts},
	{To: 118, Name: "parent_update", Kind: MigrationAdditive, DDL: parentUpdateDDL},
	{To: 119, Name: "retire_github_failure_notices", Kind: MigrationAdditive, Rewrite: retireGithubFailureNotices},
	{To: 120, Name: "page_residency", Kind: MigrationAdditive, DDL: pageResidencyDDL},
	{To: 121, Name: "held_sent_now", Kind: MigrationAdditive, DDL: heldSentNowDDL},
	// IT IS ADDITIVE: three new tables the previous build never names.
	{To: 122, Name: "gathers", Kind: MigrationAdditive, DDL: turnSuccessionsDDL + gathersDDL},
	{To: 123, Name: "owed_start_work", Kind: MigrationAdditive, DDL: owedStartWorkDDL},
	{To: 124, Name: "repository_blocks", Kind: MigrationAdditive, DDL: repositoryBlocksDDL},
	{To: 125, Name: "merge_queue_returned", Kind: MigrationAdditive, DDL: mergeQueueReturnedDDL},
	// IT IS BREAKING: see mergeQueueThreeSlotsDDL.
	{To: 126, Name: "merge_queue_three_slots", Kind: MigrationBreaking, DDL: mergeQueueThreeSlotsDDL},
	{To: 127, Name: "merge_queue_waits_on", Kind: MigrationAdditive, DDL: mergeQueueWaitsOnDDL},
	// IT IS BREAKING: it moves every async request standing off its
	// requester's merge_queue row into async_merge_requests, where the build
	// before it would never look for one, so that build would lose them.
	{To: 128, Name: "async_merge_requests", Kind: MigrationBreaking, DDL: asyncMergeRequestsDDL + moveAsyncMergeRequestsDML},
	// IT IS BREAKING: the build before it deletes a request on every queue
	// exit, closes an evicted async merge's merge workspace, and closes a
	// workspace without ending its record, so a handover across it would
	// leave requests lost and records standing for closed workspaces, which
	// this build holds impossible (offqueue.go). The step also adopts every
	// merge workspace left open with no request standing.
	{To: 129, Name: "off_queue_merges", Kind: MigrationBreaking, DDL: offQueueMergesDDL + adoptOffQueueMergesDML},
	{To: 130, Name: "merge_queue_return_rank", Kind: MigrationAdditive, DDL: returnRankDDL},
	{To: 131, Name: "merge_queue_pauser_workspace", Kind: MigrationAdditive, DDL: mergeQueuePauserWorkspaceDDL},
	{To: 132, Name: "merge_queue_mediation", Kind: MigrationAdditive, DDL: mediationDDL},
	// IT IS BREAKING: see mergeQueueConflictsUnslottedDDL.
	{To: 133, Name: "merge_queue_conflicts_unslotted", Kind: MigrationBreaking, DDL: mergeQueueConflictsUnslottedDDL},
	{To: 134, Name: "off_queue_merges_beside_a_queue_row_end", Kind: MigrationAdditive, DDL: endOffQueueBesideAQueueRowDML},
	// IT IS ADDITIVE: the build before it neither reads nor writes the
	// chain, and an owed deploy check it writes after this step is chained by
	// the step's triggers.
	{To: 135, Name: "merge_queue_mediation_chain", Kind: MigrationAdditive, DDL: mediationChainDDL},
	{To: 136, Name: "pull_references", Kind: MigrationAdditive, DDL: pullReferencesDDL},
	{To: 137, Name: "merge_queue_pause_purpose", Kind: MigrationAdditive, DDL: mergeQueuePausePurposeDDL},
	// IT IS ADDITIVE: see mediationRolesDDL.
	{To: 138, Name: "merge_queue_mediation_roles", Kind: MigrationAdditive, DDL: mediationRolesDDL},
	// IT IS ADDITIVE: see remediationFinishesDDL.
	{To: 139, Name: "deploy_remediation_finishes", Kind: MigrationAdditive, DDL: remediationFinishesDDL},
	// IT IS BREAKING: see retiredColumnsDDL.
	{To: 140, Name: "retired_columns_dropped", Kind: MigrationBreaking, DDL: retiredColumnsDDL},
	// IT IS BREAKING: see forkLineageByConversationDDL.
	{To: 141, Name: "fork_lineage_by_conversation", Kind: MigrationBreaking, DDL: forkLineageByConversationDDL},
	{To: 142, Name: "owed_nukes", Kind: MigrationAdditive, DDL: owedNukeDDL},
	{To: 143, Name: "owed_placement_notes", Kind: MigrationAdditive, DDL: owedPlacementNotesDDL},
	// undeployed_landings: every landing in the daemon's own checkout until
	// the deploy that carries it ends, so its notice names one-shots too.
	// IT IS ADDITIVE: the build before it neither reads nor writes the table.
	{To: 144, Name: "undeployed_landings", Kind: MigrationAdditive, DDL: undeployedLandingsDDL},
	{To: 145, Name: "owed_response_revisions", Kind: MigrationAdditive, DDL: owedRevisionsDDL},
	{To: 146, Name: "owed_renames", Kind: MigrationAdditive, DDL: owedRenamesDDL},
	{To: 147, Name: "deploy_escalations", Kind: MigrationAdditive, DDL: deployEscalationsDDL},
	{To: 148, Name: "remediation_gated_head", Kind: MigrationAdditive, DDL: remediationGatedHeadDDL},
	{To: 149, Name: "remediation_ungated_landings", Kind: MigrationAdditive, DDL: remediationUngatedLandingsDDL},
	{To: 150, Name: "lifted_remote_control", Kind: MigrationAdditive, DDL: liftedRemoteControlDDL},
	{To: 151, Name: "composer_mentions", Kind: MigrationAdditive, DDL: composerMentionsDDL},
	{To: 152, Name: "keepalive_run", Kind: MigrationAdditive, DDL: keepaliveRunDDL},
	{To: 153, Name: "surfaced_work", Kind: MigrationAdditive, DDL: surfacedWorkDDL},
	{To: 154, Name: "intake_cards", Kind: MigrationAdditive, DDL: intakeCardsDDL},
	{To: 155, Name: "settled_live_rounds", Kind: MigrationAdditive, DDL: settledLiveRoundsDDL},
	{To: 156, Name: "deploy_problems", Kind: MigrationAdditive, DDL: deployProblemsDDL},
	{To: 157, Name: "merge_round_hold", Kind: MigrationAdditive, DDL: mergeRoundHoldDDL},
	{To: 158, Name: "folded_merge_ledgers", Kind: MigrationAdditive, Rewrite: foldExtraMergeLedgers},
	{To: 159, Name: "mediation_resumed", Kind: MigrationAdditive, DDL: mediationResumedDDL},
	{To: 160, Name: "mediation_escalation", Kind: MigrationAdditive, DDL: mediationEscalationDDL},
	{To: 161, Name: "deploy_problem_fixes", Kind: MigrationAdditive, DDL: deployProblemFixesDDL},
	{To: 162, Name: "keepalive_owing", Kind: MigrationAdditive, DDL: keepaliveOwingDDL},
	{To: 163, Name: "keepalive_owing_history", Kind: MigrationAdditive, DDL: keepaliveOwingHistoryDDL},
	{To: 164, Name: "deploy_standing", Kind: MigrationAdditive, DDL: deployStandingDDL},
	{To: 165, Name: "hidden_with", Kind: MigrationAdditive, DDL: hiddenWithDDL},
	{To: 166, Name: "mediation_fixer_turn", Kind: MigrationAdditive, DDL: mediationFixerTurnDDL},
	{To: 167, Name: "remediation_escalation", Kind: MigrationAdditive, DDL: remediationEscalationDDL},
	{To: 168, Name: "deploy_mediators", Kind: MigrationAdditive, DDL: deployMediatorsDDL},
	{To: 169, Name: "retired_deploy_checks", Kind: MigrationContract, DDL: retiredDeployChecksDDL},
	{To: 170, Name: "unheld_settled_rounds", Kind: MigrationAdditive, DDL: unheldSettledRoundsDDL},
	{To: 171, Name: "deploy_ignored_records", Kind: MigrationAdditive, DDL: ignoredRecordsDDL},
	// IT IS ADDITIVE: three nullable columns the previous build never names.
	{To: 172, Name: "sidebar_view_section_heights", Kind: MigrationAdditive, DDL: sectionHeightsDDL},
	{To: 173, Name: "merge_queue_cold_gated", Kind: MigrationAdditive, DDL: mergeQueueColdGatedDDL},
	{To: 174, Name: "settled_rounds_unheld", Kind: MigrationAdditive, DDL: settledRoundsUnheldDDL},
	// IT IS ADDITIVE: it rewrites rows (retiredmergelabels.go).
	{To: 175, Name: "durable_rows_retired_merge_labels", Kind: MigrationAdditive, Rewrite: carryRetiredMergeHeadLabelRows},
	{To: 176, Name: "pull_request_states", Kind: MigrationAdditive, DDL: pullRequestStatesDDL, Rewrite: backfillPullRequestStates},
	{To: 177, Name: "settings_visit", Kind: MigrationAdditive, DDL: settingsVisitDDL},
	{To: 178, Name: "retired_quiet_compaction", Kind: MigrationContract, DDL: retiredQuietCompactionDDL},
	{To: 179, Name: "merge_queue_resolved_rebase", Kind: MigrationAdditive, DDL: mergeQueueResolvedRebaseDDL},
	// merge_queue_clock: each entry's active or waiting clock (MergeClock).
	// IT IS ADDITIVE: see mergeQueueClockDDL.
	{To: 180, Name: "merge_queue_clock", Kind: MigrationAdditive, DDL: mergeQueueClockDDL},
	// IT IS ADDITIVE: see sessionContextBankDDL.
	{To: 181, Name: "session_context_bank", Kind: MigrationAdditive, DDL: sessionContextBankDDL},
	{To: 182, Name: "account_usage_monthly_spend", Kind: MigrationAdditive, DDL: accountUsageMonthlySpendDDL},
	// IT IS ADDITIVE: two new tables the previous build never names.
	{To: 183, Name: "merge_landings", Kind: MigrationAdditive, DDL: mergeLandingsDDL},
	{To: 184, Name: "github_workflow_runs", Kind: MigrationAdditive, DDL: githubWorkflowRunsDDL},
	{To: 185, Name: "workspace_vendor_titles", Kind: MigrationAdditive, DDL: workspaceVendorTitlesDDL},
	// IT IS ADDITIVE: a new table the previous build never names.
	{To: 186, Name: "user_attention", Kind: MigrationAdditive, DDL: userAttentionDDL},
	// IT IS ADDITIVE, as layout 119's drop of standing notices was: a new
	// table the previous build never names, and the standing holds of prompts
	// delivered on arrival moved into it (moveArrivalHolds), which the
	// successor's boot delivers.
	{To: 187, Name: "arrival_waits", Kind: MigrationAdditive, DDL: arrivalWaitsDDL, Rewrite: moveArrivalHolds},
	{To: 188, Name: "workspaces_spawned_shim_start", Kind: MigrationAdditive, DDL: spawnedShimStartDDL},
	{To: 189, Name: "merge_profile_gate", Kind: MigrationAdditive, DDL: mergeProfileGateDDL},
	// IT IS ADDITIVE: a new table the previous build never names.
	{To: 190, Name: "workspace_test_cases", Kind: MigrationAdditive, DDL: testCasesDDL},
	{To: 191, Name: "keepalive_run_spend", Kind: MigrationAdditive, DDL: keepaliveRunSpendDDL},
	// IT IS ADDITIVE: a new column the previous build never names, filled
	// from what the file records (seedVisibility).
	{To: 192, Name: "visibility", Kind: MigrationAdditive, DDL: visibilityDDL, Rewrite: seedVisibility},
	// IT IS ADDITIVE: three tables the previous build never names.
	{To: 193, Name: "log_sites", Kind: MigrationAdditive, DDL: logSitesDDL},
	// IT IS ADDITIVE: a new table the previous build never names.
	{To: 194, Name: "projected_cold_gate", Kind: MigrationAdditive, DDL: projectedColdGateDDL},
	// IT IS ADDITIVE: six new tables the previous build never names.
	{To: 195, Name: "slack_threads", Kind: MigrationAdditive, DDL: slackThreadsDDL},
	// IT IS ADDITIVE: a new nullable column the previous build never names.
	{To: 196, Name: "sessions_keepalive_restored_at", Kind: MigrationAdditive, DDL: sessionsKeepaliveRestoredAtDDL},
	// IT IS ADDITIVE: a new nullable column the previous build never names,
	// filled from last_activity_at.
	{To: 197, Name: "workspaces_last_work_at", Kind: MigrationAdditive, DDL: lastWorkDDL},
	// IT IS ADDITIVE: two new nullable columns the previous build never names.
	{To: 198, Name: "workspaces_interaction", Kind: MigrationAdditive, DDL: interactionDDL},
	{To: 199, Name: "retired_result_read", Kind: MigrationContract, DDL: retiredResultReadDDL},
	// IT IS ADDITIVE: a new column the previous build never names.
	{To: 200, Name: "landing_windows", Kind: MigrationAdditive, DDL: landingWindowsDDL},
	// IT IS ADDITIVE: new tables the previous build never names.
	{To: 201, Name: "production_checks", Kind: MigrationAdditive, DDL: productionChecksDDL},
	// IT IS ADDITIVE: a defaulted column the previous build never names.
	{To: 202, Name: "finish_placements", Kind: MigrationAdditive, DDL: finishPlacementsDDL},
	// IT IS ADDITIVE: a defaulted column and an index the previous build
	// never names.
	{To: 203, Name: "one_shots_subsection", Kind: MigrationAdditive, DDL: oneShotsSubsectionDDL},
	// IT IS ADDITIVE: one new table the previous build never names.
	{To: 204, Name: "composer_selections", Kind: MigrationAdditive, DDL: composerSelectionsDDL},
	// IT IS ADDITIVE: one new table the previous build never names.
	{To: 205, Name: "deploying_merges", Kind: MigrationAdditive, DDL: deployingMergesDDL},
	// IT IS ADDITIVE: a defaulted column the previous build never names.
	{To: 206, Name: "deploying_merge_stage", Kind: MigrationAdditive, DDL: deployingMergeStageDDL},
	// IT IS ADDITIVE: a defaulted column the previous build never names.
	{To: 207, Name: "remediation_finish_covered", Kind: MigrationAdditive, DDL: remediationFinishCoveredDDL},
	// IT IS ADDITIVE: two defaulted columns the previous build never names.
	{To: 208, Name: "slack_thread_poll", Kind: MigrationAdditive, DDL: slackThreadPollDDL},
	// IT IS ADDITIVE: a new nullable column the previous build never names.
	{To: 209, Name: "sessions_brought_up_at", Kind: MigrationAdditive, DDL: sessionsBroughtUpAtDDL},
	// IT IS ADDITIVE: the backlog's columns beside the hidden ones, kept
	// equal by triggers while the previous build writes the hidden ones
	// (backlogged.go).
	{To: 210, Name: "workspaces_backlogged", Kind: MigrationAdditive, DDL: backloggedDDL},
	{To: 211, Name: "retired_hidden_columns", Kind: MigrationContract, DDL: retiredHiddenColumnsDDL},
	// IT IS ADDITIVE: one new table the previous build never names.
	{To: 212, Name: "owed_moves", Kind: MigrationAdditive, DDL: owedMovesDDL},
	// IT IS ADDITIVE: a new nullable column the previous build never names.
	{To: 213, Name: "slack_reaction_searched_through", Kind: MigrationAdditive, DDL: slackReactionSearchedThroughDDL},
	// IT IS ADDITIVE: three new tables the previous build never names, and
	// the races seen before their detection (racefindings.go).
	{To: 214, Name: "queue_race_findings", Kind: MigrationAdditive, DDL: raceFindingsDDL},
	// IT IS ADDITIVE: the standing close request's columns beside the
	// self-close mark, kept equal by triggers while the previous build writes
	// the mark (closerequest.go).
	{To: 215, Name: "close_requests", Kind: MigrationAdditive, DDL: closeRequestDDL},
	{To: 216, Name: "retired_self_close", Kind: MigrationContract, DDL: retiredSelfCloseDDL},
	// IT IS ADDITIVE: a nullable column the previous build never names.
	{To: 217, Name: "workspace_summaries_long", Kind: MigrationAdditive, DDL: workspaceSummariesLongDDL},
	// IT IS ADDITIVE: one new table the previous build never names.
	{To: 218, Name: "production_pauses", Kind: MigrationAdditive, DDL: productionPauseDDL},
	// IT IS ADDITIVE: two nullable columns the previous build never names.
	{To: 219, Name: "closure_how", Kind: MigrationAdditive, DDL: closureHowDDL},
	// IT IS ADDITIVE: one new table the previous build never names.
	{To: 220, Name: "log_site_marks", Kind: MigrationAdditive, DDL: logSiteMarksDDL},
	// IT IS ADDITIVE: four defaulted columns the previous build never names,
	// and the stored feed rows' retired shapes dropped (retiredasyncmerges.go).
	{To: 221, Name: "landing_effects", Kind: MigrationAdditive, DDL: landingEffectsDDL, Rewrite: retireAsyncMergeRows},
	{To: 222, Name: "retired_async_merges", Kind: MigrationContract, DDL: retiredAsyncMergesDDL},
	// IT IS ADDITIVE: the previous build reads the carried origin and the
	// queue entries without their retired bubble (retiredasyncmerges.go).
	{To: 223, Name: "retired_async_merge_rows", Kind: MigrationAdditive, DDL: retiredAsyncMergeRowsDDL, Rewrite: retireAsyncMergeQueueEntries},
	// IT IS ADDITIVE: one nullable column the previous build never names.
	{To: 224, Name: "merge_restore_model", Kind: MigrationAdditive, DDL: mergeRestoreModelDDL},
	// IT IS ADDITIVE: one nullable column the previous build never names.
	{To: 225, Name: "tree_wrap_columns", Kind: MigrationAdditive, DDL: treeWrapColumnsDDL},
	// IT IS ADDITIVE: two nullable columns the previous build never names.
	{To: 226, Name: "merge_landings_duration_version", Kind: MigrationAdditive, DDL: mergeLandingsDurationVersionDDL},
	// IT IS ADDITIVE: it clears terminals the previous build reads as a
	// session that is running, which a build that never parks such a
	// workspace again starts at its boot (parkedinremotecontrol.go).
	{To: 227, Name: "retire_parks_in_remote_control", Kind: MigrationAdditive, DDL: retireParksInRemoteControlDDL},
	// IT IS ADDITIVE: stored child bubbles re-keyed, which the previous build
	// reads as any other row (childbubbleorder.go).
	{To: 228, Name: "child_bubbles_at_creation", Kind: MigrationAdditive, Rewrite: rekeyChildBubbles},
	// IT IS ADDITIVE: stored rows re-encoded with the key their column
	// already holds, which the previous build reads as any other row
	// (roworderinrow.go).
	{To: 229, Name: "durable_rows_order_in_row", Kind: MigrationAdditive, Rewrite: encodeDurableRowsOrderKeys},
	// IT IS ADDITIVE: a defaulted column and two tables the previous build
	// never names; the previous build still writes the watcher tables this
	// layout keeps, which the Watcher no longer reads (watcherservice.go).
	{To: 230, Name: "watcher_service", Kind: MigrationAdditive, DDL: watcherServiceDDL, Rewrite: backfillPullRequestOwners},
	// IT IS ADDITIVE: stored child bubbles lose fields the previous build no
	// longer describes, and it reads them as any other row
	// (retiredchildfields.go).
	{To: 231, Name: "durable_rows_retired_child_glyph_border", Kind: MigrationAdditive, Rewrite: dropRetiredChildGlyphAndBorderRows},
	// IT IS ADDITIVE: one new table the previous build never names.
	{To: 232, Name: "workspace_activities", Kind: MigrationAdditive, DDL: workspaceActivitiesDDL},
	{To: 233, Name: "retired_cold_gate_backlog", Kind: MigrationContract, DDL: retiredColdGateBacklogDDL},
	// IT IS ADDITIVE: backlogged rows lose a parent, which the previous build
	// reads as any top-level row (unparentbacklogged.go).
	{To: 234, Name: "unparent_backlogged_children", Kind: MigrationAdditive, Rewrite: unparentBackloggedChildren},
	// IT IS ADDITIVE: one new table the previous build never names.
	{To: 235, Name: "configuration_notices", Kind: MigrationAdditive, DDL: configurationNoticesDDL},
	// IT IS ADDITIVE: two nullable columns the previous build never names.
	{To: 236, Name: "fork_transcript", Kind: MigrationAdditive, DDL: forkTranscriptDDL},
	// IT IS ADDITIVE: one new table the previous build never names.
	{To: 237, Name: "fresh_conversations", Kind: MigrationAdditive, DDL: freshConversationsDDL},
	// IT IS ADDITIVE: subscriptions that named the retired landed event name
	// deployed (retiredlandedevent.go); the previous build reads that bit as
	// the deployed event it always was.
	{To: 238, Name: "retired_landed_event", Kind: MigrationAdditive, Rewrite: retireLandedSubscriptions},
	// IT IS ADDITIVE: a defaulted column and a trigger the previous build
	// never names (parentfollows.go).
	{To: 239, Name: "parent_follows", Kind: MigrationAdditive, DDL: parentFollowsDDL},
	// IT IS ADDITIVE: two defaulted columns and an index the previous build
	// never names (spacekind.go).
	{To: 240, Name: "space_kinds", Kind: MigrationAdditive, DDL: spaceKindsDDL},
	// IT IS ADDITIVE: rows the previous build reads in both shapes, every
	// retired shape kept as it stood (spacetreemigration.go).
	{To: 241, Name: "space_tree", Kind: MigrationAdditive, DDL: worktreeOwedFailureDDL, Rewrite: fileIntoSpaceTree},
	// IT IS ADDITIVE: the rows the previous build wrote in the old shape,
	// filed into the tree it reads in both shapes (spacetreeinvariants.go).
	{To: 242, Name: "space_tree_stragglers", Kind: MigrationAdditive, Rewrite: fileSpaceTreeStragglers},
	// IT IS ADDITIVE: triggers that refuse only writes the previous build,
	// which writes the tree, never makes.
	{To: 243, Name: "space_tree_invariants", Kind: MigrationAdditive, DDL: spaceTreeInvariantsDDL},
	{To: 244, Name: "retired_subsection_storage", Kind: MigrationContract, DDL: retiredSubsectionStorageDDL},
	// IT IS ADDITIVE: two defaulted columns the previous build never names,
	// and a kind it already reads off deploy_mediators (leads.go).
	{To: 245, Name: "leads_consolidated", Kind: MigrationAdditive, DDL: leadsConsolidatedDDL},
	// IT IS ADDITIVE: rows rewritten in shapes the previous build reads
	// (leads.go).
	{To: 246, Name: "leads_stragglers", Kind: MigrationAdditive, DDL: leadsStragglersDDL},
	{To: 247, Name: "retired_mediator_tables", Kind: MigrationContract, DDL: retiredMediatorTablesDDL},
	// IT IS ADDITIVE: rows copied to names the previous build never writes,
	// keeping the ones it does (ignoredrecords.go).
	{To: 248, Name: "copied_lead_operations", Kind: MigrationAdditive, DDL: copiedLeadOperationsDDL},
	{To: 249, Name: "retired_lead_operations", Kind: MigrationContract, DDL: retiredLeadOperationsDDL},
	// IT IS ADDITIVE: the restore writes shapes the previous build reads and
	// refuses nothing (leadstaysopen.go).
	{To: 250, Name: "repository_leads_restored", Kind: MigrationAdditive, DDL: repositoryLeadsRestoredDDL},
	// IT IS A CONSTRAINT: its refusals wait until the previous build has
	// ended (leadstaysopen.go).
	{To: 251, Name: "repository_lead_stays_open", Kind: MigrationConstraint, DDL: repositoryLeadStaysOpenDDL},
	// IT IS ADDITIVE: a repair into a shape every build reads
	// (leadstaysopen.go).
	{To: 252, Name: "stranded_cache_lapses_cleared", Kind: MigrationAdditive, DDL: strandedCacheLapsesClearedDDL},
	// IT IS ADDITIVE: one nullable column the previous build never names.
	{To: 253, Name: "sidebar_view_keys_narrowed_to", Kind: MigrationAdditive, DDL: keysNarrowedToDDL},
	// IT IS ADDITIVE: one column with a default the previous build never names.
	{To: 254, Name: "sidebar_view_shown_section", Kind: MigrationAdditive, DDL: shownSectionDDL},
	// IT IS ADDITIVE: defaulted columns and triggers that move a parent the
	// previous build reads as any parent (queuemembers.go).
	{To: 255, Name: "merge_queue_members", Kind: MigrationAdditive, DDL: mergeQueueMembersDDL, Rewrite: fileMergeQueueMembers},
	// IT IS ADDITIVE: one index the previous build never names.
	{To: 256, Name: "workspaces_by_parent", Kind: MigrationAdditive, DDL: workspacesByParentDDL},
	// IT IS ADDITIVE: two nullable columns the previous build never names
	// (closure.go).
	{To: 257, Name: "finish_outcomes", Kind: MigrationAdditive, DDL: finishOutcomeDDL},
	// IT IS ADDITIVE: clears a value the previous build never names, on rows
	// the layout-257 backfill wrote it onto without a finish record (closure.go).
	{To: 258, Name: "finish_outcomes_on_records", Kind: MigrationAdditive, DDL: finishOutcomeOnRecordsDDL},
	// IT IS ADDITIVE: a table and a trigger the previous build never names
	// (forgottennames.go).
	{To: 259, Name: "forgotten_workspace_names", Kind: MigrationAdditive, DDL: forgottenNamesDDL},
	// IT IS ADDITIVE: one nullable column the previous build never names,
	// backfilled on every row (mergelandings.go).
	{To: 260, Name: "merge_landings_judged", Kind: MigrationAdditive, DDL: mergeLandingsJudgedDDL},
	// IT IS ADDITIVE: rows in a table the previous build reads as it reads
	// the trigger's (forgottennames.go).
	{To: 261, Name: "forgotten_landed_names", Kind: MigrationAdditive, DDL: forgottenLandedNamesDDL},
	// IT IS ADDITIVE: one nullable column the previous build never names
	// (mergeresolvedrebase.go).
	{To: 262, Name: "merge_queue_already_landed", Kind: MigrationAdditive, DDL: mergeQueueAlreadyLandedDDL},
	// IT IS ADDITIVE: one nullable column the previous build never names,
	// read only while it equals the request's own instant (closerequest.go).
	{To: 263, Name: "finish_requested_deparent", Kind: MigrationAdditive, DDL: finishDeparentDDL},
	// IT IS ADDITIVE: a table the previous build never names
	// (sidebartextscale.go).
	{To: 264, Name: "sidebar_text_scale", Kind: MigrationAdditive, DDL: sidebarTextScaleDDL},
	// IT IS ADDITIVE: rows move from two retired hold kinds to the reconnect
	// hold, which the previous build reads and releases as ever
	// (heldprompts.go).
	{To: 265, Name: "cold_gate_holds_wait_on_the_session", Kind: MigrationAdditive, DDL: coldGateHoldsDDL},
}

// coldGateHoldsDDL is the layout-265 rewrite (owner ruling, 2026-12-22): a
// prompt is held for a cold gate only while the gate stands, so no row stores
// that. Every row on either retired cold-gate hold waits on its session: the
// tray draws it at the gate while one stands, and it is delivered once the
// session is up.
const coldGateHoldsDDL = `
UPDATE held_prompts SET hold_kind = 1 WHERE hold_kind IN (4, 5);
`

// sessionsBroughtUpAtDDL is the layout-209 addition: when a bring-up for work
// (a prompt, a merge step, a create, a fork, ...) last
// brought a session up (Session.WorkBroughtUpAt), and when one the user asked
// for that runs no turn of its own (a restart, a relaunch, a rebind, a swap,
// a cold gate's answer)
// did (Session.UserBroughtUpAt), so the cache keeper never parks a session in
// the initialization they begin (Session.BringUpHold), and a successor reads
// the same instants.
const sessionsBroughtUpAtDDL = `
ALTER TABLE sessions ADD COLUMN work_brought_up_at INTEGER;
ALTER TABLE sessions ADD COLUMN user_brought_up_at INTEGER;
`

// sessionsKeepaliveRestoredAtDDL is the layout-196 addition: when a
// keep-alive's restore last brought a session up (Session.KeepaliveRestoredAt),
// so a successor still tells a session up only for its keep-alive from one up
// for work.
const sessionsKeepaliveRestoredAtDDL = `
ALTER TABLE sessions ADD COLUMN keepalive_restored_at INTEGER;
`

// mergeQueueLookupIndexesDDL keys the two lookups every workspace read makes
// for its "in a merge queue" column: a queue row by its workspace, and a
// workspace's merge workspaces by merge_of. Without them the column scanned
// the whole registry for each queue row of each workspace, and listing ~800
// workspaces held the store's one connection for over a second, every read
// (2026-10-24's handovers). IT IS ADDITIVE: an index changes no row, and the
// previous build's statements run on unchanged.
const mergeQueueLookupIndexesDDL = `
CREATE INDEX merge_queue_by_workspace ON merge_queue(workspace_id);
CREATE INDEX workspaces_by_merge_of ON workspaces(merge_of) WHERE merge_of IS NOT NULL;
`

// mergeQueueBehindDDL records the merge a merge asked to be put in line
// directly behind (MergeSource.Behind). IT IS ADDITIVE: the previous build's
// INSERT names no such column, so a row it writes takes NULL -- placed at the
// back or the front, which is all that build could ask for.
const mergeQueueBehindDDL = `
ALTER TABLE merge_queue ADD COLUMN source_behind TEXT;
`

// mergeQueueWaitsOnDDL records the merge each entry was placed behind and
// waits on (MergeQueueEntry.WaitsOn), the name it was placed behind by, and
// the cause that merge left the queue for. IT IS ADDITIVE: the previous
// build's INSERT names none of the columns, so a row it writes takes NULL --
// a merge that waits on nothing, which is all that build placed.
const mergeQueueWaitsOnDDL = `
ALTER TABLE merge_queue ADD COLUMN waits_on TEXT;
ALTER TABLE merge_queue ADD COLUMN waits_on_name TEXT;
ALTER TABLE merge_queue ADD COLUMN waits_on_left TEXT;
`

// mergeQueueFrontDDL records whether a merge asked to go to the FRONT of its
// queue (MergeSource.Front). IT IS ADDITIVE: the previous build's INSERT names
// no such column, so a row it writes takes the default 0 -- an ordinary merge,
// which is exactly what that build asked for.
const mergeQueueFrontDDL = `
ALTER TABLE merge_queue ADD COLUMN source_front INTEGER NOT NULL DEFAULT 0;
`

// workspacePlaceDDL adds the registry order (schema.go's `place`) and seeds it
// from the tab order the bar drew before places existed, so the first bar
// after the upgrade looks exactly like the last one before it: repository
// sections by name, each section's rows by priority (strongest first,
// unprioritized last), then name, then id, a child right after its parent,
// and the merged workspaces last, the most recent merge first. Nesting is
// taken from the recorded parent; a workspace nested only by branch lineage
// seeds at its section's top level, which moves it at most within its
// section, and a row whose recorded parents form a cycle seeds after every
// other row.
//
// IT IS ADDITIVE. The previous build's INSERT names no place, so a row it
// writes while a joining successor has already migrated takes the default 0,
// and the workspaces_land_unplaced trigger moves it after every other place
// before the next write. No row rests on 0, so that insert never meets the
// unique index's refusal.
const workspacePlaceDDL = `
ALTER TABLE workspaces ADD COLUMN place INTEGER NOT NULL DEFAULT 0;
WITH RECURSIVE
  keyed AS (
    SELECT w.id, w.parent_id, w.merged_at,
           printf('%s|%s|%d|%s|%s', r.name, r.id,
                  CASE WHEN w.priority IS NULL THEN 99 ELSE w.priority END, w.name, w.id) AS top,
           printf('%d|%s|%s',
                  CASE WHEN w.priority IS NULL THEN 99 ELSE w.priority END, w.name, w.id) AS child
      FROM workspaces w JOIN repositories r ON r.id = w.repo_id
  ),
  walked(id, merged_at, path) AS (
    SELECT id, merged_at, top FROM keyed
     WHERE parent_id IS NULL OR parent_id NOT IN (SELECT id FROM workspaces)
    UNION ALL
    SELECT k.id, k.merged_at, walked.path || char(1) || k.child
      FROM keyed k JOIN walked ON k.parent_id = walked.id
  ),
  ranked AS (
    SELECT id, ROW_NUMBER() OVER (
      ORDER BY merged_at IS NOT NULL, -COALESCE(merged_at, 0), path, id
    ) AS rank FROM walked
  )
UPDATE workspaces SET place = COALESCE(
  (SELECT rank FROM ranked WHERE ranked.id = workspaces.id),
  (SELECT COUNT(*) FROM workspaces) + rowid);
CREATE UNIQUE INDEX workspaces_by_place ON workspaces(place);
CREATE TRIGGER workspaces_land_unplaced AFTER INSERT ON workspaces WHEN NEW.place = 0
BEGIN
  UPDATE workspaces SET place = (SELECT MAX(place) FROM workspaces) + 1 WHERE id = NEW.id;
END;
`

// repositoriesFoldedDDL adds whether a repository's roster section is
// collapsed (frontend.v1.RosterRepoSection.fold). Every existing repository
// is expanded (0), which is how every section drew before the fold was the
// daemon's.
//
// Like the other column-add steps this ALTER cannot reuse the fresh-file DDL:
// the fresh-file table declares the column inline in schema.go.
const repositoriesFoldedDDL = `
ALTER TABLE repositories ADD COLUMN folded INTEGER NOT NULL DEFAULT 0;
`

// mergeQueueSourceDDL adds WHAT a queued merge lands (agentrepl.v1
// MergeWorkspaceSource): its arm, the own-branch arm's keep_open, and the
// other workspace or the branch the arm names. Every existing row is the
// requester's own branch closed on landing (0, 0, NULL, NULL), which is
// exactly right: no build before this one merged anything else. The
// `requested` state it also introduces is a new VALUE of the existing state
// column and needs no DDL.
//
// Like the other column-add steps this ALTER cannot reuse the fresh-file DDL:
// the fresh-file table declares the columns inline in schema.go.
const mergeQueueSourceDDL = `
ALTER TABLE merge_queue ADD COLUMN source_kind INTEGER NOT NULL DEFAULT 0;
ALTER TABLE merge_queue ADD COLUMN source_keep_open INTEGER NOT NULL DEFAULT 0;
ALTER TABLE merge_queue ADD COLUMN source_workspace TEXT;
ALTER TABLE merge_queue ADD COLUMN source_branch TEXT;
`

// heldPromptsActDDL adds a held entry's SESSION ACT (a model or
// permission-mode change queued in order with the prompts around it) and
// whether later prompts were COALESCED into it. Every existing row is a
// prompt (NULL act) and was never coalesced (0), which is exactly right: no
// build before this one held an act durably or coalesced a prompt.
//
// Like the other column-add steps this ALTER cannot reuse the fresh-file DDL:
// the fresh-file table declares the columns inline in schema.go.
const heldPromptsActDDL = `
ALTER TABLE held_prompts ADD COLUMN act_kind TEXT;
ALTER TABLE held_prompts ADD COLUMN act_value TEXT;
ALTER TABLE held_prompts ADD COLUMN coalesced INTEGER NOT NULL DEFAULT 0;
`

// turnResultDDL adds the roster's last TURN RESULT: the turn-end arm the last
// turn resolved to and whether the user has seen it. The roster held both only
// in memory, so every daemon that did not see a workspace's turn end -- a
// successor after a deploy's handover, a restart -- drew every row `ready`,
// FULL, whatever it had been (owner report, 2026-09-29). Every existing row is
// NULL and unread, which reads as "no result stands": the row is drawn from
// its live state until its next turn ends.
//
// Like the other column-add steps this ALTER cannot reuse the fresh-file DDL:
// the fresh-file table declares the columns inline in schema.go.
const turnResultDDL = `
ALTER TABLE workspaces ADD COLUMN result_end TEXT;
ALTER TABLE workspaces ADD COLUMN result_read INTEGER NOT NULL DEFAULT 0;
`

// heldPromptsDeliveryDDL adds how a held prompt asked to be delivered
// (agentrepl.v1 SubmitPromptDelivery, as wsm.Delivery: 0 ordinary, 1
// deferred, 2 now; a later value needs no layout change). Every existing row is 0, the ordinary
// delivery, by the column default -- exactly right: no build before this one
// could hold a prompt any other way.
//
// Like the other column-add steps this ALTER cannot reuse the fresh-file DDL:
// the fresh-file table declares the column inline in schema.go.
const heldPromptsDeliveryDDL = `
ALTER TABLE held_prompts ADD COLUMN delivery INTEGER NOT NULL DEFAULT 0;
`

// acceptedAtDDL adds when the prompt queue ACCEPTED an idempotency claim's
// submission. A claim was once final the instant it was written, BEFORE the
// queue took the submission, so a submission whose queue call hung, errored or
// died with its process left a key that refused every retry as a duplicate of
// a turn that was never delivered -- and the client, told "the earlier
// submission stands", dropped the prompt.
//
// THE BACKFILL STAMPS A CLAIM ONLY ON DURABLE EVIDENCE THE QUEUE TOOK IT: a
// turn row (written on the delivery path) or a held-prompt row (a hold, which
// is never deleted, only tombstoned) under the claimed turn. A claim with
// neither never reached the queue's first durable write, so it stays NULL and
// a retry of it is re-driven, which is exactly the rule this build enforces.
//
// Like the other column-add steps this ALTER cannot reuse the fresh-file DDL:
// the fresh-file table declares the column inline in schema.go.
const acceptedAtDDL = `
ALTER TABLE idempotency_keys ADD COLUMN accepted_at INTEGER;
UPDATE idempotency_keys SET accepted_at = claimed_at
WHERE turn_id IN (SELECT id FROM turns) OR turn_id IN (SELECT turn_id FROM held_prompts);
`

// lastActivityAtDDL adds when a workspace LAST DID REAL WORK — the roster
// when-column's new source, stamped inside the turn writes at the genuine
// activity edge. Every existing row is NULL, which reads exactly as "this
// workspace has never taken a turn": the when-column falls back to the
// creation time for such a row, and the first turn it takes stamps a real
// instant. It is a WORKSPACE fact, not a session one — a registered workspace
// that has never had a session still has a creation time and can still take a
// turn — so it is a workspace column beside last_selected_at and merged_at.
//
// Like the other column-add steps this ALTER cannot reuse the fresh-file DDL:
// the fresh-file table declares the column inline in schema.go. One meaning,
// two spellings that must not drift, which is why both name the same column
// with the same type.
const lastActivityAtDDL = `
ALTER TABLE workspaces ADD COLUMN last_activity_at INTEGER;
`

// spawnedShimPidDDL adds the pid of the shim a daemon SPAWNED for a workspace.
//
// It is a WORKSPACE fact and not a session one, which is the whole reason it
// is a new column rather than a second writer of sessions.shim_pid: a
// registered workspace that has never had a session has NO session row at all,
// and the pid must be durable from the instant of the fork -- long before any
// StartSession could file one. Every existing row is NULL, which reads exactly
// as "no daemon has a spawn outstanding for this workspace", the same thing a
// cleared value means.
const spawnedShimPidDDL = `
ALTER TABLE workspaces ADD COLUMN spawned_shim_pid INTEGER;
`

// spawnedShimStartDDL adds the kernel start stamp of the recorded spawn, so
// the pid beside it names that one process and never whichever process the
// kernel hands the number to after it exits (2026-11-21: a recorded shim pid
// named AppleCredentialManagerDaemon, and the workspace waited on it forever).
// A pid written before this column, or by a build that writes none, has no
// stamp and is read as no spawn (wsm.Workspace.SpawnedShim).
const spawnedShimStartDDL = `
ALTER TABLE workspaces ADD COLUMN spawned_shim_start INTEGER;
`

// sessionsSelectedConfigDirDDL adds the root the USER CHOSE for a workspace.
// Every existing row is stamped ” by the column default, which is exactly
// right: nobody had chosen anything before this build, so every one of them
// keeps following the path routing.
const sessionsSelectedConfigDirDDL = `
ALTER TABLE sessions ADD COLUMN selected_config_dir TEXT NOT NULL DEFAULT '';
`

// creationJobsDropOneShotFinishDDL retires the creation job's recorded ONE-SHOT
// FINISH ACTION. A one-shot no longer has one (owner ruling, 2026-09-12): what
// happens on completion is the repository's own directive, appended to the
// commission and carried out by the agent, so the daemon performs no finish and
// has nothing to record or spend.
//
// Like the layout-5 step this one introduces NO SHAPE, so there is no
// fresh-file DDL for it to reuse — the fresh-file table simply no longer
// declares the column. Dropping it is lossless in the only sense that matters:
// nothing left in this build reads the value, and a recorded finish this build
// would decline to take is worse kept than dropped.

// hostSessionIdentityBackfillDDL heals the DURABLE RESIDUE of a build that
// filed a session row before minting its host identity: the creation path
// recorded the spawn facts the fleet reads at bring-up, and left
// host_session_id empty until a session actually came up. A workspace whose
// bring-up never succeeded kept that row forever, and the host view is
// WITHHELD for a row with no identity — so every compose for that workspace
// recorded the missing-identity ERROR again, for the life of the file.
//
// Minting the identity where the session is created stops new rows from
// arriving in that state; it does nothing for the ones already filed. This
// step is the one-shot catch-up over that backlog: it is summarized ONCE by
// the migration record the open path writes, and anything that arises AFTER
// it is a genuine defect that keeps the compose ERROR.
//
// The id is minted in SQL as sixteen lowercase hex characters, which is
// exactly the shape NewHostSessionID mints (eight random bytes, hex-encoded).
// randomblob is evaluated per row, so no two rows are healed to the same id.
//
// Unlike the layout-4 step this one introduces NO SHAPE, so there is no
// fresh-file DDL for it to reuse: a file created by this build has no session
// rows at all, and every row it later writes goes through PutSession, which
// refuses one with no identity.
const hostSessionIdentityBackfillDDL = `
UPDATE sessions SET host_session_id = lower(hex(randomblob(8)))
WHERE host_session_id IS NULL OR host_session_id = '';
`

const creationJobsDropOneShotFinishDDL = `
ALTER TABLE creation_jobs DROP COLUMN one_shot_finish;
`

// planMigrations answers the steps that carry a file stamped with from up to
// this build's LayoutVersion, and whether such a chain exists at all. A gap in
// the list — a file so old that no step starts where it stands — is NOT a
// migration, and the caller refuses it rather than applying a partial chain.
func planMigrations(from int) ([]migration, bool) {
	if from >= LayoutVersion {
		return nil, false
	}
	want := from + 1
	var plan []migration
	for _, m := range migrations {
		if m.To < want {
			continue
		}
		if m.To != want {
			// A hole in the chain: this build cannot get from `from` to here.
			return nil, false
		}
		plan = append(plan, m)
		want++
		if m.To == LayoutVersion {
			break
		}
	}
	if want != LayoutVersion+1 {
		return nil, false
	}
	return plan, true
}

// ChainKind answers what the steps carrying a file stamped with from up to
// this build's layout mean for the build that wrote it: breaking when any one
// step is, additive otherwise. A CONTRACT STEP NEVER MAKES A CHAIN BREAKING,
// wherever it stands in it: the successor joins on every other step and
// applies the contracts once it serves alone (layoutstamp.go), and the
// incumbent asking may predate the contract kind, so it is never named to
// it. A file no chain reaches is refused with the *LayoutError the open path
// would refuse it with.
func ChainKind(from int) (MigrationKind, error) {
	plan, ok := planMigrations(from)
	if !ok {
		return migrationUnmarked, &LayoutError{File: from, Binary: LayoutVersion,
			Reason: "no migration in this build leads from it to this build's layout"}
	}
	for _, m := range plan {
		if m.Kind != MigrationAdditive && !m.Kind.deferred() {
			return MigrationBreaking, nil
		}
	}
	return MigrationAdditive, nil
}

// joinable splits the steps PENDING on a file into those a joining successor
// applies beside the incumbent and the deferred steps (contracts and
// constraints) it owes until it serves alone, or answers why the file cannot
// be joined: a breaking step.
func joinable(pending []migration) (join, owed []migration, refusal string) {
	for _, m := range pending {
		switch m.Kind {
		case MigrationAdditive:
			join = append(join, m)
		case MigrationContract, MigrationConstraint:
			owed = append(owed, m)
		default:
			return nil, nil, fmt.Sprintf("step %d (%s) is a breaking migration; it cannot run while the incumbent still writes the file", m.To, m.Name)
		}
	}
	return join, owed, ""
}

// onlyContracts reports whether every step of pending is a deferred step (a
// contract or a constraint): what a file a successor joined, and has not yet
// served alone on, owes.
func onlyContracts(pending []migration) bool {
	for _, m := range pending {
		if !m.Kind.deferred() {
			return false
		}
	}
	return true
}

// migrateForward carries an existing file from its stamp up to this build's
// layout, one transaction per step, and records which steps ran.
//
// The file is COPIED ASIDE first, so a migration that fails halfway through a
// step leaves both the original file (rolled back, untouched) and a copy of it
// as it stood before any step ran. Every refusal here names that copy.
func (s *store) migrateForward(ctx context.Context, from layoutStamp) error {
	return s.migrateSteps(ctx, from, from.pending())
}

// migrateSteps applies PLAN, steps pending on a file at FROM, as
// migrateForward says. A file no chain of this build reaches is refused.
func (s *store) migrateSteps(ctx context.Context, from layoutStamp, plan []migration) error {
	const op = "daemon.wsm.open"
	if _, ok := planMigrations(from.Version); !ok {
		refusal := &LayoutError{
			Path:   s.path,
			File:   from.Version,
			Binary: LayoutVersion,
			Reason: "no migration in this build leads from it to this build's layout",
		}
		s.log.Error(op, "refused a state database this build cannot migrate", dlog.Context{
			"path": s.path, "file_layout": from.Version, "binary_layout": LayoutVersion, "error": refusal.Error(),
		})
		return refusal
	}
	backup, err := s.copyAsideBeforeMigrating(ctx, from)
	if err != nil {
		s.log.Error(op, "the state database could not be copied aside before migrating", dlog.Context{
			"path": s.path, "file_layout": from.Version, "additive_through": from.AdditiveThrough, "error": err.Error(),
		})
		return err
	}
	applied := make([]string, 0, len(plan))
	for _, m := range plan {
		if err := s.applyMigration(ctx, m); err != nil {
			refusal := &MigrationError{Path: s.path, From: from.Version, To: m.To, Backup: backup, Err: err}
			s.log.Error(op, "a state database migration was rolled back", dlog.Context{
				"path": s.path, "file_layout": from.Version, "additive_through": from.AdditiveThrough, "step_layout": m.To,
				"migration": m.Name, "backup": backup, "error": refusal.Error(),
			})
			return refusal
		}
		applied = append(applied, fmt.Sprintf("%d:%s", m.To, m.Name))
	}
	s.log.Info(op, "migrated the state database forward", dlog.Context{
		"path": s.path, "file_layout": from.Version, "additive_through": from.AdditiveThrough, "binary_layout": LayoutVersion,
		"migrations": strings.Join(applied, ","), "backup": backup,
	})
	return nil
}

// applyMigration runs one step's DDL and its stamp inside ONE transaction, so
// a step that fails partway leaves the file exactly as it was: a half-applied
// step that still carried the OLD stamp would be re-applied on the next boot,
// and one that carried the NEW stamp would hide missing tables behind a
// stamp that claims they exist. THE STAMP IS READ IN THAT TRANSACTION, and
// the step runs only as the next of its kind on the file as it stands then
// (layoutStamp.after), so a step is never run twice or out of its order.
func (s *store) applyMigration(ctx context.Context, m migration) error {
	tx, err := s.db().BeginTx(ctx, nil)
	if err != nil {
		return fmt.Errorf("wsm: begin migration to layout %d on %q: %w", m.To, s.path, err)
	}
	defer s.endTx(tx, "daemon.wsm.open", dlog.Context{"path": s.path, "step_layout": m.To, "migration": m.Name})
	from, column, err := readLayoutStamp(ctx, tx, s.path)
	if err != nil {
		return err
	}
	to, err := from.after(m)
	if err != nil {
		return fmt.Errorf("wsm: apply migration %q to layout %d in %q: %w", m.Name, m.To, s.path, err)
	}
	if m.DDL != "" {
		if _, err := tx.ExecContext(ctx, m.DDL); err != nil {
			return fmt.Errorf("wsm: apply migration %q to layout %d in %q: %w", m.Name, m.To, s.path, err)
		}
	}
	if m.Rewrite != nil {
		if err := m.Rewrite(ctx, tx, s.log); err != nil {
			return fmt.Errorf("wsm: rewrite rows in migration %q to layout %d in %q: %w", m.Name, m.To, s.path, err)
		}
	}
	if err := stampStep(ctx, tx, s.path, column, from, to, m); err != nil {
		return err
	}
	if err := committed(ctx, tx.Commit()); err != nil {
		return fmt.Errorf("wsm: commit migration to layout %d on %q: %w", m.To, s.path, err)
	}
	return nil
}

// copyAsideBeforeMigrating writes a consistent snapshot of the file as it
// stands, named for the stamp it carries, and answers where it went. A FILE
// THAT OWES CONTRACT STEPS IS NAMED FOR BOTH NUMBERS, so the copy a takeover
// takes before applying them never passes for the copy the join took the
// same day, which was of the file before the join's steps.
//
// `VACUUM INTO` is the copy rather than a byte-for-byte file copy because this
// database runs in WAL mode: the committed state lives across the file AND its
// write-ahead log, so copying the main file alone can produce a snapshot that
// is missing the most recent commits.
//
// A copy from an EARLIER failed attempt stands rather than being overwritten:
// the source is unchanged between attempts (a failed migration rolls back), so
// the standing copy already holds the same content, and the user's file is
// never deleted by a retry.
func (s *store) copyAsideBeforeMigrating(ctx context.Context, from layoutStamp) (string, error) {
	layout := strconv.Itoa(from.Version)
	if from.AdditiveThrough != from.Version {
		layout += "a" + strconv.Itoa(from.AdditiveThrough)
	}
	path := fmt.Sprintf("%s.layout%s.bak-%s", s.path, layout, time.Now().UTC().Format("2006-01-02"))
	switch _, err := os.Stat(path); {
	case err == nil:
		s.log.Warn("daemon.wsm.open", "a pre-migration copy from an earlier attempt already stands", dlog.Context{
			"path": s.path, "backup": path, "file_layout": from.Version, "additive_through": from.AdditiveThrough,
		})
		return path, nil
	case !errors.Is(err, os.ErrNotExist):
		return "", fmt.Errorf("wsm: inspect the pre-migration copy %q: %w", path, err)
	}
	if _, err := s.q(ctx).ExecContext(ctx, `VACUUM INTO `+quoteSQLText(path)); err != nil {
		return "", fmt.Errorf("wsm: copy %q aside as %q before migrating: %w", s.path, path, err)
	}
	return path, nil
}

// quoteSQLText renders a string as a SQL literal. It exists because `VACUUM
// INTO` names its destination in the statement itself and takes no bound
// parameter.
func quoteSQLText(s string) string {
	return "'" + strings.ReplaceAll(s, "'", "''") + "'"
}
