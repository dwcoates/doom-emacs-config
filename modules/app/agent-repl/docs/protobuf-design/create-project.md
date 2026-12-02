# CreateProject: a new project from the sidebar

The owner asked for a "new project" plus button at the top right of the
agent-repl sidebar. It opens a form taking the project's name and a
personal/work choice, and Enter asks the daemon to make the project with no
agent and no model call: make the directory, `git init` with an empty first
commit, register the repository the way `SPC j .` registers one (main worktree
opened as a workspace), and land the editor on that workspace.

## Assumptions (autonomous design)

- Objective: one gesture makes a brand-new, registered, selectable project.
- Systems: the daemon (verb, gitclient leaf, server handler, WatchDaemon
  push), the webapp (button, form, refusal sentences), Emacs (the push's
  decoder and the landing).
- Purely additive: no existing message changes shape.
- The work tree is the daemon's own `$MULTI_REPO_ROOT` (the same value the
  account resolver routes by), so a work project's sessions run under the
  work account with no account handling of its own. The personal tree is
  `~/workspace`.

## Iteration sequence

Default sequence, walked in order: transport (an `agentrepl.v1` unary rpc, as
every sidebar gesture is), inventory (one rpc, `CreateProject`, plus one
WatchDaemon push, `DaemonProjectCreated`), the standing success/error outcome
convention, then the one endpoint's shapes.

## Landed changes

### `agentrepl.v1.CreateProject` (endpoint_create_project.proto)

- What: the request carries the typed name and a `kind` oneof of empty
  `personal` / `work` arms. The success carries the `RepositoryRef` and the
  main worktree's `WorkspaceRef`. The error's arms are `invalid_name`,
  `directory_exists`, `multi_repo_root_unset`, `git_failed` (with a nested
  `step` oneof, `init` or `first_commit`, and git's own `detail`), and
  `inside_temporary_directory`.
- Why: the owner listed the four refusals the form must show. The
  temporary-directory refusal is the shared registration's own, so it imports
  `RegisterRepositoryInsideTemporaryDirectory` rather than respelling it.
- Why `kind` is a oneof and not a bool: it selects which tree the name is
  interpreted under, and later per-kind props (a work org, say) land on their
  own arm.
- Why the name rule is one arm with no nested rule oneof: there is one rule
  (ASCII letters, digits, `.`, `_`, `-`, beginning with a letter or digit), so
  the arm alone words the refusal. A blank name is a validation failure, per
  the package convention.
- Consequence: a refusal or failure after the directory was made removes the
  directory, so no answer leaves a half-made project.
- Consequence: the registration's other refusals (`not_a_worktree`,
  `transferring_away`) are not arms here; for a directory the daemon just made
  and initialized they cannot arise short of a race with another process, and
  they answer as a Connect error after the directory is removed.

### `agentrepl.v1.DaemonProjectCreated` (WatchDaemonResponse.project_created = 17)

- What: an Emacs-only event carrying the new main worktree's `WorkspaceRef`.
- Why: the gesture is made in the webapp, but the landing is the editor's
  (`agent-repl-verbs-select-minted`), and the RPC's answer goes to the page.
  The push rides WatchDaemon, as `select_requested` does, because the
  workspace's tab does not exist in Emacs yet.
- Consequence: Emacs snapshots its switch count when the push arrives, so a
  switch the user makes in Emacs after that withdraws the landing; a switch
  made between the click and the push is not seen.
- Consequence: the lander is `agent-repl-verbs--land-on-tab`, because the
  workspace is a repository's main worktree, whose perspective carries the
  daemon's name rather than the directory's basename.

## Sweep

Nothing obviated: the change is purely additive.
