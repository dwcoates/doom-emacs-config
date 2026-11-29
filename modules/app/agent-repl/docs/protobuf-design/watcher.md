# The Watcher service (`watcher.v1`)

The daemon refactor plan (`docs/investigations/2026-11-26-daemon-refactor-plan.md`,
section 5.2, owner-approved) moves every watcher of an outside system out of the
daemon into one auxiliary service, `agent-repl-watcher`: the Slack-thread
follows and the Slack emoji initiator (`internal/slackwatch`), and the GitHub
pull-request, merge-queue and workflow-run follows (`internal/prwatch`). The
service posts on GitHub and Slack itself, keeps its subscription tables in its
own SQLite file, and reaches workspaces only through a host service the daemon
serves to it. The owner directed that the protobufs be designed autonomously
(2026-11-27), under `/agent-repl-extract-service` and the three contracts it
names (`AGENTS.md`, `proto/AGENTS.md`, `services/AGENTS.md`).

## Context (step 1, autonomous assumptions)

- OBJECTIVE: a change to the daemon, a frontend or a core proto never rebuilds,
  retests or redeploys the watchers, and a fault in them never takes the
  daemon down.
- WHAT IS BUILT: the command `daemon/cmd/agent-repl-watcher`, its packages,
  the package `watcher.v1` holding both directions, the daemon's passthrough
  and host service, and the service's wiring (copied from persistent wifi).
- FRONTEND: none. No frontend message changes; the public API stays
  `agentrepl.v1`, served by the daemon, which passes each call through.
- SYSTEMS: the daemon (`internal/server`, `internal/workspace`, `internal/wsm`,
  `cmd/agent-repld`), the new service, the build and deploy scripts, the
  installer manifests, the readiness report, the integration harness.
- NON-ADDITIVE CHANGES: `wsm` stops writing and reading the watcher tables
  through its own handle (it reads them only through the read-only attach);
  the daemon's close no longer deletes subscriptions in its transaction; the
  owned-link subscription is no longer taken in the link's transaction.

## Inventory (procedure step 1)

Measured 2026-11-27 with `go list` over `modules/app/agent-repl/daemon`.

- MOVES: `internal/prwatch` (about 6.9k lines with tests) and
  `internal/slackwatch` (about 3.4k), and from `internal/wsm` the watcher
  tables' code: `slackthreads.go`, `slackreactions.go`, `pullrequests.go`,
  `pullrequeststates.go`, `githubmergequeues.go`, `githubworkflowruns.go`,
  `githubnotices.go`, `githubfailurenotices.go` and the subscription half of
  `pullrequestowner.go` and `followedpullrequests.go` (about 6.5k with tests),
  into `internal/watcherstore`.
- THE MERGE QUEUE AND WORKFLOW RUN FOLLOWS JOIN. They live in `prwatch`
  already, share its GitHub reader (`ghclient`), its poller loops, its
  untold-notice machinery and its failure records, and nothing but the
  agent API reaches them. Leaving them in the daemon would split one poller.
- SHARED LEAVES the service keeps importing, each proto-free (`go list -deps
  ... | grep proto/` empty): `dlog`, `clock`, `ids`, `inflight`, `ghclient`,
  `gnsclient`, `slacklink`, `pullrefs`, `untoldnotice`, `prompts`.
  `slackrefs` and `slackchannels` stay daemon-only (the feed and
  `ListSlackChannels`).
- DROPPED IN THE SERVICE: `intakegate`. It existed so that only the serving
  daemon of a handover polls; one Watcher process polls whatever the daemons do.
- CORE PROTOS IN THE OLD CLOSURE: both packages imported `agentrepl.v1`,
  `conversation.v1` and `workspace.v1` directly and reached 115 daemon
  packages through `merge`, `prompthandler`, `briefprompt`, `prioritywire`,
  `lifecycleconfig` and `wsm`. `prwatch`'s internal model WAS
  `agentrepl.v1`'s pull-request activity messages (226 distinct symbols).
- DAEMON CALLBACKS FOUND (each becomes a host rpc or disappears):
  `prompthandler.Submitter` (every notice), `untoldnotice.Holds.Supersede`,
  `merge.Orchestrator.SetGithubDeployments`, `workspace.Verbs.PullRequestEnded`,
  `workspace.Verbs.RepublishLinks`, `desktopnotify` comment banners,
  `workspace.Verbs.CreateIntake` (a fired reaction), `briefprompt.Meter`
  (the daemon's notice metrics), `lifecycleconfig.Parse` (a pull request's
  gate checks), `rollout.Controller.ServesIntake` (dropped).
- TABLES THE SERVICE READS IN THE DAEMON'S DATABASE (read-only):
  `workspaces` (open, life), `workspace_links` (linked pull requests),
  `pull_request_owners` (new), `workspace_subscriptions` (followed
  workspaces), `repositories` (the reaction initiator's repository).
- TABLES THE DAEMON READS IN THE WATCHER'S FILE (read-only attach):
  `pull_request_states` (the topbar badge), `pull_request_subscriptions`
  (a link's follow standing: held, ended, merged), `slack_thread_subscriptions`
  (a Slack link's "subscribed" badge).
- TIMEOUTS MOVED UNCHANGED: `prwatch.DefaultEvery` (30s cadence),
  `DefaultOwnedEvery` (5s), `slackwatch.StreamWindow` (30s rotation),
  `ThreadPollEvery` (15s), `ghclient` and `gnsclient` call bounds.

## Core design principles

- **The daemon is a passthrough for every watcher feature.** It resolves what
  only it knows (a workspace's id from its ref, a `#123` against the
  worktree's remote, a repository's id) and forwards a resolved request; it
  answers the Watcher's answer, translated one to one.
  - Consequence: every public rpc's daemon-only refusals (unknown subscriber,
    unparsable text, not on GitHub) are answered by the daemon before the
    call; every other answer is the Watcher's.
  - Does not claim: that the daemon stops owning a pull request's OWNERSHIP.
    Who owns a pull request is a fact about workspaces and links, so the
    daemon keeps it (`pull_request_owners`).
- **A request that changes daemon state carries the Watcher's own id.** Each
  host request is keyed by a `WatcherRequestId` the Watcher mints and
  records with the change it is about before it is sent, so a request
  repeated after a restart of either side acts once.

## Landed changes

### 1. Package layout and the mirrored model

- WHAT: `watcher.v1` is one package holding `service.proto` (both
  `WatcherService`, which the daemon calls, and `WatcherHostService`, which
  the daemon serves to the Watcher alone), one `endpoint_<rpc>.proto` per rpc,
  and the shared model files `workspace.proto`, `pull_request.proto`,
  `github_merge_queue.proto`, `github_workflow_run.proto`,
  `slack_thread.proto` and `slack_reactions.proto`.
- The model files RESPELL `agentrepl.v1`'s with the same message names, field
  names and numbers, in `watcher.v1`. `workspace.v1.WorkspaceRef` is
  respelled `watcher.v1.Workspace` with only its id (field 1): the Watcher
  never knows a worktree, and the daemon fills `dir` (field 2) after
  translating. `workspace.v1.RepositoryRef` is likewise `watcher.v1.Repository`.
- WHY: `proto/AGENTS.md` — a service's package imports no core package, and
  the mirrored messages stop a core change at the daemon.
- THE TRANSLATION IS WIRE-LEVEL. Because each mirrored message keeps the
  core message's names and numbers, the daemon translates by marshalling one
  and unmarshalling the other (`internal/watcherpass`), which is one to one by
  construction. A descriptor-parity unit test per translated pair walks both
  descriptors recursively and fails on any field, number, kind, oneof or
  enum value present on one side and not the other, save the named
  exceptions (`WorkspaceRef.dir`, `RepositoryRef.dir`, and the daemon-only
  refusal arms each endpoint lists). A core change therefore fails the
  daemon's test, never silently drops a field.
  - Rejected: hand-written field-by-field translators. They are a second
    author of every mapping, and nothing detects a field one side gains.
- ENUMS: `PullRequestNoticeEvent` and `PullRequestAuthorAssociation` are
  respelled with the same value names and numbers: enum values are scoped to
  their package, so `watcher.v1`'s never collide with `agentrepl.v1`'s.

### 2. `WatcherService` (the daemon calls it)

One rpc per public verb the daemon passes through, each request carrying the
resolved inputs and each response mirroring the public response:

- pull requests: `SubscribePullRequest`, `UnsubscribePullRequest`,
  `ListPullRequestSubscriptions`, `CommentOnPullRequest`;
- merge queues: `SubscribeGithubMergeQueue`, `UnsubscribeGithubMergeQueue`,
  `ListGithubMergeQueueSubscriptions`;
- workflow runs: `SubscribeGithubWorkflowRun`, `UnsubscribeGithubWorkflowRun`,
  `ListGithubWorkflowRunSubscriptions`;
- Slack: `SubscribeSlackThread` (also the subscription a create takes, by its
  origin arm), `UnsubscribeSlackThread`, `SetSlackThreadMode`,
  `ListSlackThreadSubscriptions`, `ReadSlackThread`, `PostToSlackThread`,
  `GetSlackStatus`, `UpdateSlackReactionSettings`;
- `ReconcileFollows`: the daemon's wake after it changes what the derived
  follows read (an owned link stored or dropped, a workspace followed); the
  Watcher reconciles at once instead of at its next owned tick. It carries
  nothing: the reconcile reads the daemon's tables itself, so a lost wake
  only delays it by one tick.
- A subscribe request carries the subscriber's id and the LIFE the daemon
  resolved it at (item 4); the Watcher refuses `subscriber_closed` when that
  life no longer stands in the daemon's table.

### 3. `WatcherHostService` (the daemon serves it to the Watcher alone)

- `SubmitNotice`: a notice's text for a workspace, its kind (pull request,
  merge queue, workflow run, Slack thread), its delivery (ordinary or
  deferred) and the brief it was composed from (for the daemon's notice
  metrics). The daemon submits it with the matching `conversation.v1`
  origin, under the Watcher's request id as the submission's idempotency key,
  which the prompt queue stores in the transaction that queues it. It answers
  the turn, or `workspace_closed` / `unknown_workspace`.
- `SupersedeNotice`: retire a still-untold notice turn a newer one carries
  (`untoldnotice.Holds`). Answers whether it was retired.
- `CreateIntake`: a fired reaction's intake workspace (repository id, name,
  brief name, values). The daemon records the request id in the workspace's
  insert transaction (`service_requests`), so a repeated request answers the
  workspace it already made.
- `ReportPullRequestEnded`: a followed pull request merged or closed. The
  daemon republishes the workspace's links and, for a merge, tells it when
  every pull request it owns has merged (`TellOwnedPullRequestsMerged`), under
  the request id as that notice's idempotency key.
  - The plan's "close a workspace" is this rpc: today no watcher closes a
    workspace itself; closing on merge is the workspace's own act once told.
- `ReportLinksChanged`: workspaces whose links' drawn badges changed.
- `ReportGithubDeployments`: every owned pull request standing in a GitHub
  merge queue, with its place, total and when it joined, after each owned poll.
- `ReportComments`: comments someone other than the user wrote on a followed
  pull request, for the desktop banner.
- `ReadGateChecks`: a lifecycle config's text at a commit, parsed by the
  daemon's one parser (`lifecycleconfig.Parse`) into its gate check names or
  its refusal. The config format is the daemon's; a second parser in the
  Watcher would drift from it.
- Only the state-changing rpcs (`SubmitNotice`, `SupersedeNotice`,
  `CreateIntake`, `ReportPullRequestEnded`) carry a `WatcherRequestId`; the
  reports redraw, and repeating one redraws again.

### 4. Storage, liveness and ownership

- The Watcher's file is `<state dir>/watcher.db`. A fresh file is built at a
  temporary path, given its whole schema, and renamed into place, so the
  daemon's attach never finds a file without its tables.
- The Watcher attaches the daemon's state file read-only (`mode=ro`) as
  `daemon`; `wsm` attaches `watcher.db` read-only as `watcher`, attaching
  again at each read while the file is absent.
- LIFE REPLACES THE CASCADE. `workspaces` gains `life` (add-only), raised in
  the transaction that REOPENS a workspace (see the correction in item 5). Every subscription row records its
  subscriber's life when it was taken, and a row is live only while its
  subscriber is open at that life. A close therefore ends every subscription
  in its own transaction without touching the Watcher's file; a reopen starts
  a new life with none. Dead rows are deleted at the Watcher's boot and at
  each owned tick.
- OWNERSHIP STAYS IN THE DAEMON. `pull_request_owners` (primary key the pull
  request) is written in the link-set transaction, refusing a second open
  owner as before, and deleted in the close transaction. The Watcher derives
  the owned-link subscriptions from it (taking one anchored at its first read,
  promoting a requested one, ending one whose ownership ended), and the
  followed-workspace subscriptions from `workspace_subscriptions` joined to
  it, each reconcile in one transaction of its own file.
- FIRST BOOT IMPORTS. A fresh `watcher.db` copies every row of the daemon's
  old watcher tables (left in place, add-only, no longer written), stamping
  each subscription with its subscriber's current life. The daemon's
  migration backfills `pull_request_owners` from the owned-link rows.

### 5. Corrections and the one core change

- CORRECTION, LIFE IS RAISED AT REOPEN, NOT AT CLOSE (as item 4 first
  said). Root cause of the error: raising it at close leaves the closed
  workspace's current life equal to the one a write made while it was closed
  stamps, so that write would read as live after a reopen. Raised at reopen,
  every row written in a life, whenever, is dead from the reopen on, and a
  row's life can be read from the daemon's table at write time.
- `agentrepl.v1.WorkspaceLinkOwnedFollow` gains `watcher_unreachable` (5),
  `WorkspaceLinkOwnedFollowWatcherUnreachable { detail }`. A link's
  follow-standing arms other than `following` are read from the attach; the
  `following` arm carries the whole subscription, which only the Watcher
  spells, so the daemon asks it, and a Watcher that does not answer is
  published as such rather than drawn as unsubscribed. Only the daemon's
  agent API answers carry it (workspace status, ChangeWorkspaceLinks); no
  frontend draws it.
- The followed-workspace follow is taken once per (follower, pull request)
  and recorded (`followed_pull_request_takes`), because a reconcile that
  read the tables alone would follow again a pull request the follower
  unsubscribed from; the import seeds the record with every pair standing.
- ACCEPTED COST: a `gns` sign-in the Watcher finds refused is not renewed by
  it; the daemon's own `gns` calls still feed the sign-in renewer
  (gnsauth), and the Watcher reads again on its next window.
- ACCEPTED COST: the Watcher's run needs the daemon's migration (layout 230)
  for `workspaces.life`; a Watcher started against an older daemon file
  fails to open its views and the service manager restarts it until the
  daemon migrates (recorded in docs/DEPLOY-MEDIATOR-NOTES.md).
- ACCEPTED COST: the Watcher imports the daemon's former watcher tables once,
  when it first builds its file. A subscription the previous daemon took
  during the deploy that introduces the Watcher, after that import, is not
  carried over; the agent that took it takes it again.

### 6. Deploying the Watcher, and the two core additions it took

- `agentrepl.v1.DeployComponent` gains `DEPLOY_COMPONENT_WATCHER` (11), and
  `frontend.v1.FooterStatusActivityUpdateComponent` gains `watcher` (10,
  `FooterStatusActivityUpdateComponentWatcher {}`): the deploy names the
  Watcher among its components and the footer's update line among what it
  builds and restarts, exactly as each names the persistent-wifi service.
  The webapp draws a component by its arm's name, so it needs nothing more;
  the elisp decoder's vocabulary gains `:watcher`.
- The deploy restarts the Watcher as a held standalone. Its socket holder is
  its own (`socket-holder-watcher`), so the restarter keeps each held
  standalone's holder by its component (`deploy.Restarter.Holders`) rather
  than the one persistent-wifi holder it kept.
- Its definition names the prompts it composes from as `{module}/prompts`, a
  placeholder `bin/requirements.sh` expands to the module directory, since
  a service manager runs it from no checkout.

## Boot recovery

- Every durable effect is recorded before it is made, as before: a notice is
  owed before it is submitted, a post is reserved before it is posted, a
  trigger is marked fired before its intake is asked for.
- The ordinary start reads its own state: owed notices are delivered again
  under their recorded request ids (so a submission the daemon already
  queued answers its turn), reserved posts are reconciled against the
  thread, dead rows are swept, the derived follows are reconciled.
