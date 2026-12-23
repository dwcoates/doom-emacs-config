# Production mediator: contract record

The production mediator is a sibling of the deploy mediator. After each deploy it reviews what production logged while the previous version served on its own, and hands what it finds to one-shot children that land at the front of the merge queue. The plan is `docs/investigations/2026-11-23-production-mediator-plan.md`. This record covers the contract the plan needs. It was designed autonomously: the owner gave the requirements and rulings, and asked for no review of the contract's shape.

## Assumptions

- **Objective.** Review production between landings and dispatch fixes for new warnings, errors and regressions, without ever blocking a deploy.
- **Frontend.** None. The production mediator is a hidden workspace like the deploy mediator, and its children are ordinary one-shot children. Nothing new is drawn, so no `frontend.v1` message changes.
- **Systems.**
  - The daemon serves the new rpc and reads the new config.
  - The shim gains one landing arm and one metaprompt.
  - `zettel` gains the `production-mediation` verbs.
- **Non-additive changes.**
  - `zettel.v1.LogSite.key` was a bare string. It becomes `zettel.v1.LogSite.site`, a `zettel.v1.LogSiteKey`, and its old tag is reserved. `zettel.v1.ClientLogRecord.site` stays a string (correction under 3).
  - `zettel.v1.FinishWorkspaceRequest.placement` becomes `optional`.

## Iteration sequence

Autonomous mode uses the default order: concerns first, top-down by containment.

1. Configuration (`repoconfig.v1`).
2. The session's identity (`shim.v1` landing, `conversation.v1` prompt origin).
3. The shared site identity (`zettel.v1.LogSiteKey`).
4. The one-shot's stored finish placement (create and finish).
5. The new rpc, `zettel.v1.UpdateProductionMediation`.

## Landed changes

### 1. Configuration: `ProductionChecks` and `MediatorAgent` (2026-11-23)

- **What.**
  - `repoconfig.v1.LifecycleConfig.production_checks` (tag 14) is new. Its presence turns the checks on, as `deploy_checks` does.
  - `repoconfig.v1.MediatorAgent` holds an optional model string and an optional `conversation.v1.AgentEffortLevel`.
  - Both `repoconfig.v1.DeployChecks.agent` and `repoconfig.v1.ProductionChecks.agent` hold a `repoconfig.v1.MediatorAgent`.
- **Why.** The owner asked for both mediators' models to be configurable, with this repository setting both to `fable`, and ruled that effort is configurable beside the model.
  - This repository now sets both to `opus`, which runs Claude Opus 5.6 (owner request, 2026-12-23).
- **Why the model is a string.**
  - `conversation.v1.AgentModel` is a typed echo token that the daemon mints in served options, and a hand-written YAML file cannot echo a served token.
  - The string matches `zettel.v1.CreateWorkspaceRequest.model`, which is how a person names a model elsewhere.
- **Children are not configured.** The owner ruled that children run on `opus` by default and never follow the mediator's model. So `repoconfig.v1.ProductionChecks` has no field for them.
- **Consequences.**
  - `repoconfig.v1` now imports `conversation/v1/api.proto`. `conversation.v1` is the leaf every package may import.
  - The YAML spells effort as the enum value's name (`AGENT_EFFORT_LEVEL_LOW`), because the daemon decodes the file with protojson.
  - A model the login does not offer fails the mediator's session start loudly. The daemon never falls back to another model.

### 2. The production mediator's session identity (2026-11-23)

- **What.**
  - `shim.v1.SessionProfileAgentLanding.production_mediator` (tag 6) holds the new empty message `shim.v1.SessionProfileAgentLandingProductionMediator`.
  - `conversation.v1.PromptOrigin.PROMPT_ORIGIN_PRODUCTION_MEDIATION` (55, after master took 54 for `PROMPT_ORIGIN_SLACK_THREAD_NOTICE`) is new, with spend cause `AUTOMATED`.
- **Why.** The shim picks the metaprompt from the landing arm. The owner ruled that the production mediator's metaprompt is its own text, so it needs its own arm.
- **Why the spend cause is `AUTOMATED`.** The deploy mediation's cause is `MERGE` because its check holds the queue. The production check holds nothing.

### 3. `zettel.v1.LogSiteKey` (2026-11-23)

- **What.**
  - `zettel/v1/log_site_key.proto` declares `zettel.v1.LogSiteKey { string hex = 1; }`.
  - `zettel.v1.LogSite.site` (tag 10) replaces `key` (tag 1, now reserved).
  - The production messages name sites by it (`zettel.v1.ProductionFinding.sites`, `zettel.v1.UpdateProductionMediationSiteOwned.site`).
- **Why.**
  - The mediator names sites back to the daemon in its findings, and the daemon records which child owns each one. That makes the key a join key.
  - Under the typed-identity rule, a join key is one message that every user of it imports.
- **Correction (2026-11-23): `zettel.v1.ClientLogRecord.site` stays a string.**
  - This entry first moved it to `LogSiteKey site_key = 14` as well. That was wrong.
  - A deploy restarts the sidecar before the daemon hands over, and reloads the webapp beside it. With a changed wire type, the old daemon would refuse every record the new sidecar and webapp forward, for the length of each handover.
  - The root cause was judging the change by the schema alone, without the order in which a deploy replaces the record's producers and its consumer.
  - So the forwarded record keeps its key as a bare string, and its comment says why. It is the one place the key is not `LogSiteKey`. Converting it needs a change that ships the new field beside the old one before it removes the old one.
- **Consequences (implementation).**
  - `daemon/internal/server/listlogsites.go` serves `Site: &LogSiteKey{Hex: …}`.
  - The `zettel logs sites` JSON output now prints `site: {hex}` instead of `key`.
  - Until the main checkout's front door is rebuilt by the deploy, an older `zettel` prints the sites without their key, because it does not know tag 10.

### 4. The stored finish placement (2026-11-23)

- **What.**
  - `zettel.v1.CreateWorkspaceOneShot.finish_placement` (tag 9) is new, an optional `zettel.v1.MergeQueuePlacement`.
  - `zettel.v1.FinishWorkspaceRequest.placement` becomes `optional`.
  - `zettel.v1.FinishWorkspaceError.placement_conflicts_with_stored` (tag 19) is new and carries both placements.
- **Why.** The owner ruled that a child's finish strategy is recorded when it is created, and that a finish naming a conflicting placement is refused. The mediator decides where its children land in line, not the children.
- **Closed question: why this is not a flag on the production rpc alone.** The owner asked for a `-finish front` flag on create. A field on every one-shot serves both the CLI and the mediator's dispatch, which creates its children through the same one-shot path.
- **Consequence.** A finish with no placement remains a validation failure, except when the one-shot stored a placement.

### 5. `zettel.v1.UpdateProductionMediation` (2026-11-23)

- **What.** A new rpc in the agent API section, declared in `endpoint_update_production_mediation.proto`.
  - The request names the mediator, plus an action: `decide` or `fold`.
  - `decide` holds a summary and either `nothing_to_do` or `dispatch`.
  - `dispatch` holds one or more `zettel.v1.ProductionChild`.
    - Each child has an optional name and a work arm: `remediation` or `investigation`.
    - Each child has one or more `zettel.v1.ProductionFinding`, each with a statement, the site keys it covers, and verbatim evidence.
  - `fold` names the child to fold away and the child that survives.
  - The success arms mirror the actions. `dispatched` returns the created children in request order.
  - Refusals:
    - `unknown_workspace`, `workspace_ref_mismatch` and `transferring_away`.
    - `not_production_mediator` and `no_check_owed`.
    - `site_owned`, held by an open child or repeated within the dispatch.
    - `not_foldable`.
    - `child_refused`, which undoes the whole dispatch.
- **Why.**
  - The owner ruled that every child is created in one daemon call, that each child is told its siblings, and that related findings go to one child.
  - The owner ruled that the mediator may fold one child into another when their work converges.
  - The owner ruled that the daemon records site ownership, so no site is worked twice.
- **Closed question: why not reuse `zettel.v1.UpdateMergeQueue.mediation`.** That arm is a decision on a queue hold. The production check holds no queue, and its decision creates workspaces. Reusing it would put approve and escalate beside a dispatch that means something different, and would route a production decision through the queue's refusals.
- **Why a finding's sites may be empty.** A performance regression read from the metrics store has no log site. So evidence is required and sites are not.
- **Consequences.**
  - `zettel.v1.CreateWorkspaceError.requested_by_production_mediator` (tag 64) refuses a direct create by the production mediator, so every child it makes goes through a dispatch and is recorded with its sites.
  - The daemon makes the children of a dispatch one after another, each commissioned with every sibling's name, which the daemon fixes before the first is made. A refusal at any child undoes the ones already made, so a dispatch is all or nothing.
  - Correction (2026-11-23): this entry first said every child is created before any starts. A child's session starts with its create, because its commission is its first prompt, so that claim was wrong. The cause was writing the record before reading how a create starts a session. The guarantee that holds is whole-or-nothing, through the undo.
  - `daemon/internal/server/productionmediation.go` answers Unimplemented until the daemon side is built on this branch. The branch does not land until that is replaced.

## Obviated-declaration sweep

- `zettel.v1.UpdateMergeQueueMediation` and its arms are still the deploy mediator's, so nothing became obviated.
- `CreateWorkspaceRequestedByDeployMediator` still refuses the deploy mediator.
- The sweep found nothing to remove.
