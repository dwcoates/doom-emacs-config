# Spaces stages 3 and 4: one filing verb, and the leads consolidated

Stages 3 and 4 of `docs/PLAN-sidebar-spaces-and-leads.md`. Stage 3 makes a
space addressable by its own name, and makes one verb, `workspace set WS
-parent SPACE`, file, move and adopt a workspace. Stage 4 makes a
repository's lead, which is today's main workspace, take on the production
mediator's checks. It renames the deploy mediator the merge queue lead, and
gives every lead one prescription.

Design mode: autonomous. The coordinator (`container-sidebar-overhaul`)
ruled every case this record rests on, on 2026-12-05.

## Iteration sequence

1. Name resolution: a space addressed by its name (`agentrepl.v1`).
2. Filing: the retarget into a space, and a new subsection (`agentrepl.v1`).
3. The lead's session: its standing, its landing and its auto-compaction
   (`shim.v1`).

4. A create is never into the merge queue's space (`agentrepl.v1`).
5. The leads' rename: every `mediator`/`mediation` message, field and rpc
   (B15), landed on its own as landing C (`agentrepl.v1`, `shim.v1`,
   `repoconfig.v1`).
6. A repository's lead never leaves the Open section (`agentrepl.v1`).

## Core design principles

- **A lead is a normal workspace, and a space is its lead's row (B3, B32).**
  - Consequence: the contract never adds a "space" identity beside the
    workspace's. A space is reached through its lead's
    `workspace.v1.WorkspaceRef`.
  - Not claimed: that a lead is addressed by its stored workspace name. A
    space is named by its space's name. Its lead's stored name may differ,
    as the repository lead's `main (<repository>)` does.
- **A workspace has one parent (B18, B35).**
  - A create is either a child of a workspace, which is told of it, or a
    member of a space, which is quiet. A workspace cannot be both.

## Landed changes

### 1. A space addressed by its name (`agentrepl.v1.LocateWorkspaceNamed.within`)

- What: `agentrepl.v1.LocateWorkspaceNamed` matches a space's name as well as
  a workspace's. A repository's name matches its lead in any repository. A
  subsection's, the merge queue's ("merge queue") and the one-shots' names
  match their leads only in the repository `within` names, case-insensitively.
  A lead of a subsection, the merge queue or the one-shots is never matched
  by its own stored name.
- Why: agents address a lead by its space's name (plan 2b.3, coordinator
  ruling 2). Every repository has a merge queue and a one-shots space, so
  those names mean nothing without a repository.
- Consequences:
  - `within` is a oneof: a repository (`repository`, as a create names it) or
    a workspace whose repository the daemon reads (`repository_of`). The CLI
    names the calling workspace, or for `set -parent` the workspace being
    filed, so scoping a name costs the caller no status read, and a command
    still refuses its own malformed flags before it sends anything. A name matching a space and a workspace is refused as ambiguous,
    naming both, as two workspaces of one name already are.
  - The repository's lead stays stored as `main (<repository>)` (coordinator
    ruling 7: renaming onto a name another workspace holds would fail the
    boot in `workspace.verbs.nameMainWorktree`). It is still matched by that
    stored name, since it is a workspace name like any other.

### 2. Filing is the retarget (`agentrepl.v1.SetWorkspaceParentRequest`)

- What:
  - `child_of` naming a space's lead files the workspace into that space:
    it leaves any family, joins the space's members last, and the lead does
    not follow it, whoever asked (B35, coordinator ruling 5).
  - New arm `into_new_subsection` makes a subsection and files the workspace
    into it in one write.
  - New refusals: `leads_a_space` (a lead is never moved), `merge_queue_space`
    (the merge queue space is joined only by a merge, until stage 6), and
    `subsection_exists`.
- Why: one verb files, moves and adopts (plan 2b.3, rulings 1, 3, 6). Making
  the subsection with its first member makes the pruning race (an agent
  subsection is removed once it holds no open workspace) impossible, rather
  than merely unlikely.
- Consequences:
  - `workspace place`, `-top-level` and `-gather` leave the CLI. The proto
    keeps `top_level`, `agentrepl.v1.ArrangeSidebarRequest.place_workspaces`
    and `.create_agent_subsection` for the sidebar's drags and for the
    previous build's CLI during a rollout.
  - `agentrepl.v1.CreateWorkspaceNewSubsection.gather` is no longer sent by
    the CLI.

### 3. A lead's session (`shim.v1.SessionProfileAgent`)

- What:
  - Standing arm `lead` names the kind of space the workspace leads.
  - Landing arm `lead` takes the one lead prescription (`metaprompt-lead.md`).
  - `auto_compaction` sets whether the vendor compacts a full context on its
    own, and new rpc `shim.v1.SetSessionAutoCompaction` switches it live
    through the SDK's flag settings (`autoCompactEnabled`), the path the
    effort's switch already takes.
- Why: B6 and B7 (one representation, one prescription), and B33 with
  coordinator ruling 9 (the user's prompt to the repository's lead turns its
  auto-compaction off, and resuming its production checks turns it back on).
- Consequences:
  - `main_workspace`, `deploy_mediator` and `production_mediator` are sent
    only by a daemon before the leads. The shim read them as the matching
    lead until landing C retired them (increment 5).
  - `auto_compaction` is optional, and unset means on, so a profile from the
    previous build's daemon is never refused.
  - A lead holding its repository's queue bypass mode still lands as
    `bypassing_queue`, its standing naming it a lead.

### 4. A create is never into the merge queue's space (`agentrepl.v1.CreateWorkspaceError.merge_queue_space`)

- What: a create whose parent is the merge queue's lead is refused with the
  new arm `merge_queue_space`, as the retarget's arm of the same name refuses
  a filing.
- Why: the merge queue space is joined only by a merge (coordinator ruling
  6), and `create -parent SPACE` names a space as `set -parent` does.
- Consequences: a create into any other space's lead is a filing. It lands on
  the primary branch by default, since a lead has no branch, and only the
  lead's own create is followed by it (coordinator ruling 5, B35).

### 5. The leads' rename (B15, coordinator ruling 11)

- What: every message, field and rpc that said mediator or mediation now says
  lead, deploy check or production check:
  - `UpdateProductionMediation*` and `ProductionMediation*` became
    `agentrepl.v1.UpdateProductionCheck*` and `agentrepl.v1.ProductionCheck*`,
    in `endpoint_update_production_check.proto`.
  - `UpdateMergeQueueMediation*` became
    `agentrepl.v1.UpdateMergeQueueDeployCheck*`, beside
    `UpdateMergeQueueNotMergeQueueLead` and `UpdateMergeQueueNoDeployCheckOwed`.
  - `MergeQueueStatusAdvanceMediating*` became
    `agentrepl.v1.MergeQueueStatusAdvanceChecking*`.
  - `CreateWorkspaceRequestedByDeployMediator` became
    `agentrepl.v1.CreateWorkspaceRequestedByMergeQueueLead`, and
    `MergeLandingOtherwisePathDeployMediator` became
    `agentrepl.v1.MergeLandingOtherwisePathMergeQueueLead`.
  - `repoconfig.v1.MediatorAgent` became `repoconfig.v1.LeadAgent`.
- Retired, their tags and names reserved:
  - `agentrepl.v1.CreateWorkspaceError.requested_by_production_mediator`
    (64): nothing raises it since the repository's lead took the checks.
  - `shim.v1.SessionProfileAgentLanding` tags 5 and 6 (`deploy_mediator`,
    `production_mediator`) and `shim.v1.SessionProfileAgentStanding` tag 1
    (`main_workspace`): only a daemon before the leads sent them, and no
    such daemon starts a session on this build's shim.
- Handover safety (coordinator ruling 11):
  - Message renames never cross the wire.
  - Every renamed field keeps its old protojson name through `json_name`,
    since the previous build's Emacs decodes protojson by name.
  - The one path that changed is the rpc, `UpdateProductionMediation` to
    `UpdateProductionCheck`. A CLI of this build calling a daemon of the one
    before gets Unimplemented for the rollout's length, and says so as a
    refusal naming the earlier build (coordinator ruling: accepted).
- Left as they are:
  - `frontend.v1.RosterMergeQueueMediation*` and its `mediation` field, which
    stage 6 deletes with the Merge Queue section.
  - The `agentrepl_deploy_mediator_*` and `agentrepl_deploy_mediation_seconds`
    metric names, so their history stays whole.
  - Stored values: the merge queue lead's workspace name `deploy-mediator`,
    the landing path `deploy_mediator`, the SQL tables and columns, and the
    names of past migrations.
- Consequences: the log operations were renamed too (for example
  `daemon.merge.mediation` to `daemon.merge.deploy_check`). Layout 248 copies
  each ignored record kind to its operation's new name, keeping the old row
  the build being replaced still matches, and contract layout 249 drops the
  old rows once that build has ended. The production checks read the renamed
  sites as new for one span.

### 6. A repository's lead never leaves the Open section (`agentrepl.v1.WorkspaceLeadsRepository`)

- What: one shared refusal, `agentrepl.v1.WorkspaceLeadsRepository`
  (family.proto, empty), carried as `repository_lead` by
  `agentrepl.v1.SetWorkspaceBackloggedError` (7),
  `agentrepl.v1.CloseWorkspaceError` (7), `agentrepl.v1.KillWorkspaceError`
  (6) and `agentrepl.v1.NukeWorkspaceError` (8).
- Why: owner ruling, 2026-12-05: a repository's lead is never backlogged or
  closed. A repository is put away by folding its section.
- Consequences:
  - It sits beside `WorkspaceHasOpenChildren` and `WorkspaceParentNotOpen` as
    a family refusal, so every rpc spells it one way and the daemon maps it in
    one place.
  - The daemon refuses it in the verb, before any turn is interrupted, and in
    the store's write, and layout 250 makes such a row unrepresentable after
    restoring any lead that is backlogged, closed or asked to close.
  - A previous build's Emacs decoding one of these errors refuses the
    unknown arm loudly; the arm is answered only to a backlog, close, kill or
    nuke of a lead, which that build's user could make only during the
    rollout.
