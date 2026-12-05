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

The rename of every `mediator`/`mediation` message and rpc (B15) is a later
landing of its own (C), recorded here when it lands.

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
    only by a daemon before the leads. The shim reads them as the matching
    lead until landing C retires them.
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
