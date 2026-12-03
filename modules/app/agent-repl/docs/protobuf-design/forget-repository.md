# ForgetRepository

The owner needs agent-repl to stop knowing some repositories entirely: their
registry records, their workspaces' records and everything those own are
deleted, while every file on disk (the repositories, their worktrees, their
branches) is left exactly as it is. Before this change the only repository
verb was RegisterRepository, a repository was known for as long as its main
worktree's workspace was registered, and ForgetWorkspace refused both open
workspaces and a main worktree with siblings, so no path removed a repository
at all.

## Assumptions (autonomous design)

- Objective: one verb that forgets a repository, or every repository under a
  root directory, without touching disk (the owner's request, 2026-12-03).
- What is built: an agentrepl.v1 rpc, its daemon verb, and the
  `agent-repld repository forget` command. No frontend component: the editor
  and the webapp already drop roster rows that stop arriving
  (`agent-repl-roster-reconcile` tears down every tab whose row is gone), so
  nothing new is drawn.
- Systems: the daemon (registry, verb, server, CLI). The editor and webapp
  consume only the roster they already consume.
- Non-additive changes: none to existing messages.
- The shim-store keeps the forgotten workspaces' conversation rows. The owner
  ruled (2026-12-03, answering whether the forget deletes store data) that the
  forget need not delete anything from the store. The daemon's relationship
  with the store stays read-only, as its standing ruling says, and the store
  rows are unreachable once the registry rows go.

## Iteration sequence

Default sequence, walked alone: the transport is the daemon's Connect service;
one rpc, ForgetRepository, in the SIDEBAR section beside RegisterRepository;
the package's `oneof result { success; error; }` convention; then the one
endpoint's shapes.

## Landed changes

### ForgetRepository (endpoint_forget_repository.proto, service.proto)

- WHAT: a new rpc whose request is a oneof of `containing` (a path inside one
  repository, resolved through git exactly as RegisterRepository resolves it)
  and `under` (a directory whose registered repositories are all forgotten).
  The success lists every forgotten repository with the workspace records
  that went with it. The error arms: `not_in_a_repository`,
  `unreadable_path` and `unknown_repository` for the `containing` path,
  `merge_pending`, `transferring_away` and `not_yet_adopted` for a workspace
  of a named repository.
- WHY: the owner left a job, and the work repositories must no longer be
  known to agent-repl, with nothing on disk touched; the root-directory form
  forgets every repository of that job in one request.
- WHY a oneof for the target: the two forms name repositories through
  different authorities (git for a path, the registry for a directory). A
  path plus an `all_under` bool would be a mode-selecting boolean beside the
  data it reinterprets.
- WHY `under` with nothing under it is a success with an empty list: it is a
  legitimate answer to a legitimate question. The `containing` path in an
  unregistered repository is refused (`unknown_repository`), because that
  request named one repository and it does not exist.
- WHY `merge_pending` refuses: a merge driver running or waiting against the
  repository would go on stepping rows that are gone. The registry deletion
  re-checks the same condition inside its transaction
  (`wsm.ForgetRepository`, ErrRepositoryInUse), so a merge queued between the
  check and the deletion still refuses.
- Consequences:
  - Open workspaces and their held prompts are forgotten too; ForgetWorkspace's
    quiet gate does not apply, because the caller discards the whole
    repository.
  - The `under` form judges every refusal for every repository before it
    stands any session down. A failure after that (a registry write failing)
    leaves the repositories not yet deleted fully registered, so the same
    request finishes the job; each repository's deletion is one transaction.
  - A workspace in another repository whose parent is forgotten keeps its
    record; the schema's `parent_id ON DELETE SET NULL` makes it a top-level
    workspace.
  - Store rows (shim-store) are kept, per the owner's ruling above.
  - Implementation: `wsm.ForgetRepository` shares one deletion body with the
    boot's `RetireRepository` (`daemon/internal/wsm/retire.go`
    `deleteRepository`), and both metrics and banner decorators of `wsm.DB`
    observe both deletions.
- Sweep: the change only adds; nothing in the package is obviated.
