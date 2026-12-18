package wsm

// schemaDDL is the whole layout, created in one transaction on a FRESH file.
// An EXISTING file is never recreated from it: a file stamped with an older
// layout is carried forward by the ordered list in migrate.go, so the user's
// workspace state survives a schema change. Instants are integer unix nanoseconds; a nullable
// instant column is NULL when the fact has not happened.
//
// Two ordering facts shape the foreign keys. A CREATION JOB precedes its
// workspace's registration (a workspace is registered only after its worktree
// is materialized), so creation_jobs carries no reference to workspaces and
// Forget deletes it explicitly. Everything else — sessions, leases, held
// prompts, turns, idempotency claims, the merge ledger, the per-repo merge
// queue, faults, a fork's ported prompts — exists only after registration and cascades with the
// workspace row.
var schemaDDL = `
CREATE TABLE layout (
  id      INTEGER PRIMARY KEY CHECK (id = 1),
  version INTEGER NOT NULL,
  additive_through INTEGER
);

CREATE TABLE repositories (
  id             TEXT PRIMARY KEY,
  dir            TEXT NOT NULL UNIQUE,
  name           TEXT NOT NULL,
  default_branch TEXT NOT NULL,
  -- Whether the repository's roster section is collapsed. See
  -- repositoriesFoldedDDL and SetRepositoryFolded.
  folded         INTEGER NOT NULL DEFAULT 0
);

CREATE TABLE tasks (
  id         TEXT PRIMARY KEY,
  title      TEXT NOT NULL,
  done       INTEGER NOT NULL,
  created_at INTEGER NOT NULL
);

CREATE TABLE workspaces (
  id               TEXT PRIMARY KEY,
  -- A WORKSPACE WHOSE REPOSITORY IS UNREGISTERED IS AN INVARIANT VIOLATION and
  -- must be impossible (owner ruling, 2026-09-13). This reference is where
  -- SQLite holds it; the layout-3 fixture carries the same declaration, so no
  -- migration adds it and no migration may rebuild the table without it. See
  -- repoinvariant.go for the other three layers and the boot-time report.
  repo_id          TEXT NOT NULL REFERENCES repositories(id),
  dir              TEXT NOT NULL UNIQUE,
  name             TEXT NOT NULL,
  branch           TEXT NOT NULL,
  parent_branch    TEXT NOT NULL,
  parent_id        TEXT REFERENCES workspaces(id) ON DELETE SET NULL,
  closed           INTEGER NOT NULL,
  attention        INTEGER NOT NULL,
  priority         INTEGER,
  task_id          TEXT REFERENCES tasks(id) ON DELETE SET NULL,
  is_current       INTEGER NOT NULL,
  last_selected_at INTEGER,
  -- When the workspace LAST DID REAL WORK: the most recent turn start or turn
  -- close, stamped inside the turn writes (PutTurn/CloseTurn) at the genuine
  -- activity edge. NULL until the workspace takes its first turn. It is NOT
  -- the roster when-column's source: that column counts from the last turn
  -- END, which every workspace read derives from turns.closed_at (see
  -- workspaceColumns and resolve/sidebar's when()).
  last_activity_at INTEGER,
  merged_at        INTEGER,
  serving_instance TEXT,
  -- The pid of a shim a daemon SPAWNED for this workspace, written at the
  -- instant the fork returned and cleared when that spawn is stood down. It
  -- is NOT sessions.shim_pid: that one names the shim SERVING A SESSION and
  -- exists only once a session row does, so it says nothing at all about the
  -- window between the fork and the shim's first bound socket -- the window
  -- in which a successor daemon reads "lock free, socket absent" and spawns a
  -- SECOND shim onto one session socket. See spawnedShimPidDDL and
  -- boot.sequence's starting-survivor wait.
  spawned_shim_pid INTEGER,
  created_at       INTEGER NOT NULL,
  -- The roster's last turn result: the turn-end arm the last turn resolved
  -- to (NULL when none stands) and whether the user has seen it. See
  -- turnResultDDL.
  result_end       TEXT,
  result_read      INTEGER NOT NULL DEFAULT 0,
  place            INTEGER NOT NULL DEFAULT 0
);

CREATE UNIQUE INDEX workspaces_one_current ON workspaces(is_current) WHERE is_current = 1;
-- THE place COLUMN IS THE WORKSPACE'S ROSTER PLACE: siblings draw in ascending place, on
-- the sidebar and on the tab bar that walks it. Priority only picks the place a
-- workspace LANDS on (create, re-open); the user's swaps move it after that.
-- This build's insert always states a place of at least 1. An insert that
-- states none (the build before places, still writing during a handover)
-- takes 0, and workspaces_land_unplaced moves it after every other place.
-- One workspace per place, so two siblings can never tie and a swap can never
-- exchange two equal places into a no-op. See workspacePlaceDDL and place.go.
--
-- The comment lives here, not inside the table: SQLite's DROP COLUMN rewrite
-- of a last column preceded by a comment leaves the table text unparsable.
CREATE UNIQUE INDEX workspaces_by_place ON workspaces(place);
CREATE TRIGGER workspaces_land_unplaced AFTER INSERT ON workspaces WHEN NEW.place = 0
BEGIN
  UPDATE workspaces SET place = (SELECT MAX(place) FROM workspaces) + 1 WHERE id = NEW.id;
END;

CREATE TABLE creation_jobs (
  workspace_id           TEXT PRIMARY KEY,
  source_branch          TEXT NOT NULL,
  source_dir             TEXT NOT NULL,
  target_dir             TEXT NOT NULL,
  layout_origin          TEXT NOT NULL,
  actions_before         TEXT NOT NULL,
  actions_after          TEXT NOT NULL,
  base_ref               TEXT NOT NULL,
  materialized           INTEGER NOT NULL,
  one_shot               INTEGER NOT NULL,
  initial_prompt         TEXT NOT NULL,
  consented_ungated_mode TEXT NOT NULL,
  created_at             INTEGER NOT NULL
);

CREATE TABLE sessions (
  workspace_id       TEXT PRIMARY KEY REFERENCES workspaces(id) ON DELETE CASCADE,
  -- The DAEMON-minted session identity the host stream echoes. It is not the
  -- vendor's: sessions rotate under one workspace and Emacs correlates
  -- transcripts, health probes and fault windows against this one.
  host_session_id    TEXT NOT NULL,
  vendor_session_id  TEXT NOT NULL,
  config_dir         TEXT NOT NULL,
  -- The root the USER CHOSE (SelectAccount), '' when nobody chose one and the
  -- path routing decides. Distinct from config_dir, which records where the
  -- session actually came up.
  selected_config_dir TEXT NOT NULL DEFAULT '',
  model              TEXT NOT NULL,
  permission_mode    TEXT NOT NULL,
  started_at         INTEGER NOT NULL,
  last_engagement_at INTEGER NOT NULL,
  shim_pid           INTEGER,
  -- When a keep-alive's restore last brought the session up, NULL when the
  -- bring-up that last recorded it had another cause. See
  -- sessionsKeepaliveRestoredAtDDL.
  keepalive_restored_at INTEGER,
  -- When a bring-up for work last brought the session up, NULL when the
  -- bring-up that last recorded it was not for work. See
  -- sessionsBroughtUpAtDDL.
  work_brought_up_at INTEGER,
  -- When a bring-up the user asked for that runs no turn of its own last
  -- brought the session up. See sessionsBroughtUpAtDDL.
  user_brought_up_at INTEGER,
  terminal_kind      TEXT,
  terminal_detail    TEXT,
  terminal_at        INTEGER
);

CREATE TABLE leases (
  id           TEXT PRIMARY KEY,
  workspace_id TEXT NOT NULL UNIQUE REFERENCES workspaces(id) ON DELETE CASCADE,
  holder       INTEGER NOT NULL,
  policy       INTEGER NOT NULL,
  acquired_at  INTEGER NOT NULL
);

CREATE TABLE held_prompts (
  turn_id                  TEXT PRIMARY KEY,
  workspace_id             TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  said                     BLOB NOT NULL,
  origin                   TEXT NOT NULL,
  target                   TEXT,
  hold_kind                INTEGER,
  hold_schedule_id         TEXT,
  classification_arm       INTEGER,
  classification_reason    TEXT,
  classification_command   INTEGER,
  classification_at        INTEGER,
  -- RETIRED: held prompts no longer carry an acceptance. Every write stores 0
  -- and nothing reads it; it stays only so the build before this one keeps
  -- working across a hand-over, and a later breaking step drops it.
  accepted                 INTEGER NOT NULL,
  tombstone_kind           TEXT,
  tombstone_at             INTEGER,
  queued_at                INTEGER NOT NULL,
  delivery                 INTEGER NOT NULL DEFAULT 0,
  act_kind                 TEXT,
  act_value                TEXT,
  coalesced                INTEGER NOT NULL DEFAULT 0
);

CREATE INDEX held_prompts_by_workspace ON held_prompts(workspace_id);

CREATE TABLE turns (
  id             TEXT PRIMARY KEY,
  workspace_id   TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  text           TEXT NOT NULL,
  origin         TEXT NOT NULL,
  address        TEXT,
  displaced      INTEGER NOT NULL,
  started_at     INTEGER NOT NULL,
  closed_at      INTEGER,
  close_kind     INTEGER
);

CREATE INDEX turns_by_workspace ON turns(workspace_id);

` + portedPromptsDDL + forkLineageDDL + `
CREATE TABLE idempotency_keys (
  workspace_id    TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  idempotency_key TEXT NOT NULL,
  turn_id         TEXT NOT NULL,
  claimed_at      INTEGER NOT NULL,
  -- When the prompt queue ACCEPTED the bound turn's submission (delivered it
  -- or durably held it); NULL while it has not. Only an accepted claim refuses
  -- a retry as a duplicate. See acceptedAtDDL and ClaimIdempotencyKey.
  accepted_at     INTEGER,
  PRIMARY KEY (workspace_id, idempotency_key)
);

CREATE TABLE merge_ledger (
  lease_id     TEXT PRIMARY KEY,
  workspace_id TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  opened_at    INTEGER NOT NULL
);

CREATE INDEX merge_ledger_by_workspace ON merge_ledger(workspace_id);

CREATE TABLE merge_tab_intervals (
  lease_id   TEXT NOT NULL REFERENCES merge_ledger(lease_id) ON DELETE CASCADE,
  round      INTEGER NOT NULL,
  kind       TEXT NOT NULL,
  started_at INTEGER NOT NULL,
  ended_at   INTEGER,
  outcome    TEXT NOT NULL,
  PRIMARY KEY (lease_id, round, kind)
);

CREATE TABLE faults (
  id           TEXT PRIMARY KEY,
  workspace_id TEXT REFERENCES workspaces(id) ON DELETE CASCADE,
  kind         TEXT NOT NULL,
  detail       TEXT NOT NULL,
  evidence     TEXT NOT NULL,
  opened_at    INTEGER NOT NULL,
  resolved_at  INTEGER
);

CREATE TABLE merge_queue_repos (
  repo_key TEXT PRIMARY KEY,
  paused   INTEGER NOT NULL
);

CREATE TABLE merge_queue (
  repo_key         TEXT NOT NULL,
  workspace_id     TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  seq              INTEGER NOT NULL,
  state            INTEGER NOT NULL,
  enqueued_at      INTEGER NOT NULL,
  source_kind      INTEGER NOT NULL DEFAULT 0,
  source_keep_open INTEGER NOT NULL DEFAULT 0,
  source_workspace TEXT,
  source_branch    TEXT,
  PRIMARY KEY (repo_key, workspace_id)
);

CREATE UNIQUE INDEX merge_queue_seq ON merge_queue(repo_key, seq);

CREATE TABLE drain_schedule (
  id       INTEGER PRIMARY KEY CHECK (id = 1),
  reason   TEXT NOT NULL,
  deadline INTEGER NOT NULL,
  set_at   INTEGER NOT NULL
);
` + feedTextScaleDDL + durableFeedRowsDDL + rolledBackTurnsDDL + newsDigestDDL + newsDigestRedisplayDDL + agentReplSessionDDL + newsDigestHistoryDDL + sidebarViewDDL + accountUsageDDL + revealGapsDDL + mergeProgressDDL + maturityFoldsDDL + revealBurstGapsDDL + revealBlockSpeedsDDL + hiddenWorkspacesDDL + mergeWorkspacesDDL + commitCountDDL + mergeQueueFrontDDL + mergeRolloutHoldDDL + owedResumptionsDDL + syncAsyncMergesDDL + viewedWorkspacesDDL + landedDDL + signedInTurnsDDL + hiddenAndDweltAtDDL + compactAfterDDL + asyncLandingDDL + openFoldedDDL + cacheLapseDDL + versionIncrementDDL + owedHandBacksDDL + asyncMergeActionsDDL + closureDDL + statusChangedAtDDL + mergeQueueSubscriptionsDDL + workspaceSummariesDDL + coldReadPaymentsDDL + arrangementDDL + subsectionFoldsDDL + derivationDDL + asyncMergeMakerDDL + workspaceSubscriptionsDDL + selfCloseDDL + standingsDDL + sentByDDL + subsectionSlotsDDL + deployHoldDDL + deployHooksDDL + mergeQueueUntoldNoticesDDL + workspaceUntoldNoticesDDL + principalLinkDDL + mergeQueueBehindDDL + mergeQueueLookupIndexesDDL + openShowsDDL + threadsDDL + agentSubsectionsDDL + lastKeepaliveDDL + reconnectedTurnsDDL + mergeQueuePauseRecordDDL + accountDefaultModelsDDL + workspaceLinksDDL + queuedCreatesDDL + workspaceBookDDL + coldGateDDL + selectionsDDL + cacheColdDDL + linkOwnershipDDL + slackOriginsDDL + queueDrainOwedDDL + remoteControlDDL + pullRequestsDDL + mergeQueueFoldedDDL + walkLandingDDL + persistentWifiLidDimDDL + mergeQueueSlotDDL + lifecycleHooksDDL + githubMergeQueuesDDL + coldGateBacklogDDL + childrenFoldedDDL + workspaceContextUsageDDL + onePullRequestOwnerDDL + queueBypassDDL + ownForkDDL + parkedClockDDL + heldVerdictTurnDDL + parentUpdateDDL + intakeWorkspacesDDL + pageResidencyDDL + heldSentNowDDL + turnSuccessionsDDL + gathersDDL + owedStartWorkDDL + repositoryBlocksDDL + mergeQueueThreeSlotsFreshDDL + mergeQueueWaitsOnDDL + asyncMergeRequestsDDL + offQueueMergesDDL + returnRankDDL + mergeQueuePauserWorkspaceDDL + mediationDDL + mergeQueueConflictsUnslottedDDL + mediationChainDDL + pullReferencesDDL + mergeQueuePausePurposeDDL + mediationRolesDDL + remediationFinishesDDL + retiredColumnsDDL + forkLineageByConversationDDL + owedNukeDDL + owedPlacementNotesDDL + undeployedLandingsDDL + owedRevisionsDDL + owedRenamesDDL + deployEscalationsDDL + remediationGatedHeadDDL + remediationUngatedLandingsDDL + liftedRemoteControlDDL + composerMentionsDDL + keepaliveRunDDL + surfacedWorkDDL + intakeCardsDDL + settledLiveRoundsDDL + deployProblemsDDL + mergeRoundHoldDDL + mediationResumedDDL + mediationEscalationDDL + deployProblemFixesDDL + keepaliveOwingDDL + deployStandingDDL + hiddenWithDDL + mediationFixerTurnDDL + remediationEscalationDDL + deployMediatorsDDL + retiredDeployChecksDDL + unheldSettledRoundsDDL + ignoredRecordsDDL + sectionHeightsDDL + mergeQueueColdGatedDDL + settledRoundsUnheldDDL + pullRequestStatesDDL + settingsVisitDDL + retiredQuietCompactionDDL + mergeQueueResolvedRebaseDDL + mergeQueueClockDDL + sessionContextBankDDL + mergeLandingsDDL + githubWorkflowRunsDDL + workspaceVendorTitlesDDL + userAttentionDDL + arrivalWaitsDDL + spawnedShimStartDDL + mergeProfileGateDDL + testCasesDDL + keepaliveRunSpendDDL + visibilityDDL + logSitesDDL + projectedColdGateDDL + slackThreadsDDL + lastWorkDDL + interactionDDL + retiredResultReadDDL + landingWindowsDDL + productionChecksDDL + finishPlacementsDDL + oneShotsSubsectionDDL + composerSelectionsDDL + deployingMergesDDL + deployingMergeStageDDL + remediationFinishCoveredDDL + slackThreadPollDDL + backloggedDDL + retiredHiddenColumnsDDL + owedMovesDDL + slackReactionSearchedThroughDDL + raceFindingsDDL + closeRequestDDL + retiredSelfCloseDDL + workspaceSummariesLongDDL + productionPauseDDL + closureHowDDL + logSiteMarksDDL + landingEffectsDDL + retiredAsyncMergesDDL + mergeRestoreModelDDL + treeWrapColumnsDDL + mergeLandingsDurationVersionDDL + watcherServiceDDL + workspaceActivitiesDDL + retiredColdGateBacklogDDL + configurationNoticesDDL + forkTranscriptDDL + freshConversationsDDL + parentFollowsDDL + spaceKindsDDL + worktreeOwedFailureDDL + spaceTreeInvariantsDDL + retiredSubsectionStorageDDL + leadsConsolidatedDDL + leadsStragglersDDL + retiredMediatorTablesDDL + copiedLeadOperationsDDL + retiredLeadOperationsDDL + repositoryLeadsRestoredDDL + repositoryLeadStaysOpenDDL + strandedCacheLapsesClearedDDL + keysNarrowedToDDL + shownSectionDDL + mergeQueueMembersDDL + workspacesByParentDDL + finishOutcomeDDL + forgottenNamesDDL + mergeLandingsJudgedDDL + mergeQueueAlreadyLandedDDL + finishDeparentDDL + sidebarTextScaleDDL

// durableFeedRowsDDL is the layout-16 addition: the daemon-synthesized feed
// rows a NEW DAEMON must draw again (a merge's bubble), each with the order key
// it was first drawn at, so a restart or a handover draws it where it stood.
// The row is the encoded frontend.v1.FeedRow as last published. Kept apart for
// the reason forkLineageDDL is: a fresh file and a migrated one share one
// text.
const durableFeedRowsDDL = `
CREATE TABLE durable_feed_rows (
  workspace_id TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  row_id       TEXT NOT NULL,
  plane        INTEGER NOT NULL,
  order_key    TEXT NOT NULL,
  row          BLOB NOT NULL,
  PRIMARY KEY (workspace_id, row_id)
);
`

// feedTextScaleDDL is the layout-10 addition — the single daemon-global feed
// text zoom (frontend.v1.FeedTextScale), persisted so the zoom survives a
// daemon restart. It is a SINGLETON like drain_schedule: the CHECK (id = 1)
// makes "one preference" structural rather than conventional. Kept apart from
// the rest of the schema for the reason forkLineageDDL is: TWO paths write it
// — a fresh file gets it as part of schemaDDL, a layout-9 file gets it from the
// 9 -> 10 migration — so one text keeps a migrated file and a created one from
// drifting into two shapes. An absent row reads as the default scale (1.0).
const feedTextScaleDDL = `
CREATE TABLE feed_text_scale (
  id    INTEGER PRIMARY KEY CHECK (id = 1),
  scale REAL NOT NULL
);
`

// mergeRolloutHoldDDL is the layout-37 addition: the operator's daemon-wide
// HOLD on merge-queue rollouts (UpdateMergeQueue's hold_rollouts). A SINGLETON
// like drain_schedule, and its ROW IS THE HOLD: present means held, since
// held_at; absent means landings tell the deploy as they always did. Durable
// because a hold that a restart or a handover dropped would let the very next
// landing replace the hand-deployed build the hold exists to keep. Kept apart
// for the reason feedTextScaleDDL is: a fresh file and the 36 -> 37 migration
// write the one text.
const mergeRolloutHoldDDL = `
CREATE TABLE merge_rollout_hold (
  id      INTEGER PRIMARY KEY CHECK (id = 1),
  held_at INTEGER NOT NULL
);
`

// portedPromptsDDL is the layout-4 addition. NOTHING READS OR WRITES THE TABLE
// ANY MORE: a fork reads its inherited past from its parent's book
// (forkLineageDDL). It stays in the layout until a breaking step drops it,
// which by the migration contract (migrate.go) follows once no running build
// reads it. Two paths write it: a fresh file as part of schemaDDL, and a
// layout-3 file from the 3 -> 4 migration.
const portedPromptsDDL = `
CREATE TABLE ported_prompts (
  workspace_id TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  turn_id      TEXT NOT NULL,
  ordinal      INTEGER NOT NULL,
  text         TEXT NOT NULL,
  origin       TEXT NOT NULL,
  started_at   INTEGER NOT NULL,
  PRIMARY KEY (workspace_id, turn_id)
);

CREATE INDEX ported_prompts_by_workspace ON ported_prompts(workspace_id, ordinal);
`
