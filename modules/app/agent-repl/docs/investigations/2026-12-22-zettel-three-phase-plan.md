# Zettel: rename, self-contain, extract (2026-12-22)

Status: written, not started. The owner gives the go-ahead for each phase.
This plan replaces the single-cutover plan of 2026-11-22, which was never
tracked.

The `zettel-extraction` workspace does all three phases itself, committing
directly on master (owner ruling, 2026-12-22). The merge queue is paused and
every other workspace is drained before the work begins (owner ruling,
2026-12-03), so nothing else moves master while it runs.

## Goal

Rename agent-repl to Zettel and move it into its own public repository,
`dwcoates/Zettel`, where a fresh clone plus one install command gives a
working app that shares nothing with any other Emacs or Doom on the machine.

- **Zettel Workspace** is what is now agent-repl.
- **Zettel Learn** is what is now called zettel (the chats and knowledge
  graph, `zettel/`, `zettel.v1`).

## Why three phases

Each phase ends with the full suite green on master and a running system.
Only the last one changes repositories.

1. **Rename.** Everything is named Zettel, still in the doom repository.
2. **Self-contain.** Zettel runs on its own Emacs, its own Doom and its own
   state, installed by one command, still in the doom repository.
3. **Extract.** The tree moves to `dwcoates/Zettel`, and the open workspaces
   move with it.

## Owner rulings that stand

- The repository is public (2026-11-22). The doom repository is already
  public and pushed, so carrying its history over publishes nothing new
  (2026-12-03).
- `zettel.v1` becomes `learn.v1` (2026-11-22).
- Elisp prefixes are `zettel-workspace-` and `zettel-learn-`. Shared code uses
  `zettel-` (2026-11-22).
- No aliases for renamed names: skills, commands and `defcustom`s are renamed
  outright (2026-11-22).
- No personal settings ship. Anything personal Zettel needs is asked for by
  the install (2026-11-22).
- No usage-accrued or personal data is tracked. A path is a configurable
  value, never a literal (2026-11-23).
- Open workspaces are moved, not copied (2026-11-23).
- Before the extraction the queue is paused and every workspace is drained
  (2026-12-03).
- State is copied before a swap, never moved, so the old install can be
  started again (2026-12-03).
- The pinned Emacs and the pinned Doom are dependencies the install provides.
  Where they sit on disk is not part of the requirement (2026-12-22).
- Everything Zettel installs or stores lives under one root outside the
  repository (2026-12-22).

## Phase 1: rename

### The name map

The map is one tracked table, and a script applies it. Nothing is renamed by
hand.

| Today | After |
|---|---|
| `zettel/` (the service) | `learn/` |
| `zettel.v1` | `learn.v1` |
| elisp `zettel-` names of the Learn feature | `zettel-learn-` |
| elisp `agent-repl-` | `zettel-workspace-` |
| `agentrepl.v1` (222 proto files) | `zettel.v1` |
| `AGENT_REPL_*` environment variables | `ZETTEL_*` |
| the `agent-repld` command | `zettel` |
| skills `agent-repl-*` | `zettel-*` |
| `.agent-repl/lifecycle.yaml` in every managed repository | `.zettel/lifecycle.yaml` |
| `~/.cache/agent-repl` | `~/.cache/zettel` |
| launchd labels, log file names, the MCP server name, the `agent-repl:meta` markers | the same, under `zettel` |

Protobuf packages that carry no product name (`conversation.v1`, `store.v1`
and the rest) keep their names.

### Order inside the rename

The Learn rename runs first. Today "zettel" means the Learn feature, so
`zettel` → `learn` must finish before `agent-repl` → `zettel`, or the two
meanings collide in one pass. That holds for `zettel.v1` above all: the name
is freed by Learn and then taken by the main contract.

`zettel.v1` is safe to reuse because nothing persists it. It appears only in
the procedure names the daemon calls on the Learn service, and the two are
deployed together.

### Steps

1. Write the map and the script (`scripts/rename/`), with unit tests of the
   transform: each row of the map, the ordering above, and a second run that
   changes nothing.
2. Add a source scan that fails on any tracked file still spelling
   `agent-repl`, `agentrepl`, `AGENT_REPL` or `AgentRepl`, with the map itself
   as the only exemption. Docs are renamed too, so the scan needs no list of
   exceptions.
3. Rename the protobuf packages and regenerate bindings, as a contract change.
4. Run the script over the tree, then fix what a script cannot: prose that
   reads wrong, generated files, and build outputs.
5. Write the one-time state migration, run by the deploy.
   - It copies `~/.cache/agent-repl` to `~/.cache/zettel` and leaves the
     original in place.
   - It rewrites the stored names that are persisted: repository lifecycle
     paths, protobuf type names in stored rows, and the meta markers in
     stored conversations.
   - It removes the old launchd services and installs the renamed ones.
   - Each step has a test, and a failure aborts with nothing half-written.
6. Update the install skill and its manifests in the same change.
7. Commit on master. No other branch exists to carry over, since every
   workspace was drained first.

### What a resumed session sees

A session resumed after the rename has the old command and skill names in its
earlier turns. Its system prompt and its skills are loaded fresh and carry the
new names, and the old names are simply gone. No alias and no instruction
about the old names is added.

### Gate

The full suite, run on master through the daemon's test runner since the
queue is paused, then a deploy with the owner present, because the deploy
stops every service under its old name and starts it under the new one.

## Phase 2: self-contain

### State and paths

- Every runtime path comes from one resolver per language: Go
  `internal/paths`, elisp `zettel-paths.el`, shell `install/lib/paths.sh`, and
  Swift in the launcher.
- A source scan fails on a hardcoded state path or a hardcoded path to the
  doom checkout.
- Everything Zettel installs or stores lives under one root, `ZETTEL_HOME`.
  - It defaults to the platform's application data directory:
    `~/Library/Application Support/Zettel` on macOS, `~/.local/share/zettel`
    on Linux.
  - It holds the Emacs build, the Doom checkout, the store, the events
    database, the metrics, the logs and the caches.
  - The repository folder holds only source, so moving or cloning it again
    loses nothing and rebuilds nothing, and every worktree shares one Emacs
    build.
- A second install on one machine sets `ZETTEL_HOME` to another directory.
  Launchd labels, the Emacs server name and the socket directory carry a hash
  of the root, so two installs cannot collide.
- Socket paths are asserted under the 104-byte macOS limit at startup, and the
  socket directory is short whatever the root is.

### Emacs and Doom

- The install builds zettel-emacs at its pinned revision into `ZETTEL_HOME`.
- The install fetches Doom at a pinned commit into `ZETTEL_HOME`, and
  `DOOMDIR` is a tracked `doom/` directory in the repository.
- Every `package!` in the tracked `doom/packages.el` carries a `:pin`, and a
  scan fails on one that does not. Doom has no lockfile of its own.
- The pins live in one file. `requirements.json` already pins Emacs, so the
  Doom commit joins it there instead of in a second lockfile.
- The launcher starts only that Emacs with only that Doom. It never resolves
  `emacs` from `PATH`, never reads another Emacs or Doom directory, and a
  missing binary is an error naming the install command.
- The personal doom config stops loading the module at the end of this phase.

### Install

- `bin/zettel-install` does everything deterministic and never asks a
  question. `--check` reports one status per requirement: `ok`, `installed`,
  `needs-user`, or `failed` with its cause.
- The `/zettel-install` skill handles what needs a person or judgment, and a
  test asserts every `needs-user` id has a section in the skill.

### What ships

- Work-specific features become optional features configured in the user's
  own untracked config. The tree is audited again at the time, since it has
  changed since the November audit.
- Recorded captures are re-recorded through the anonymizer, real Slack URLs
  in tests become synthetic ones, and personal paths leave the docs.
- A public-content scan fails on a personal path, a real Slack host, a work
  name, or an email address that is not a fixture's.
- The metaprompt is split: the product's harness stays tracked, and the
  owner's personal rules move to untracked user config that the product loads.
- The repository gets the MIT license (owner ruling, 2026-12-22).

### Built here for phase 3

- The `workspace move -repository` verb, with tests.
- A test that a Claude session directory moved to a new folder key resumes.

### Layout

The subsystem directories stay at the top level, with `learn/`, `doom/` and
`install/` beside them. The earlier `workspace/` wrapper is dropped: Learn is
one service among several, so a two-way split no longer describes the tree.

### Gate

The full suite, then a fresh clone installed into a scratch `ZETTEL_HOME` and
launched by a script beside the running install. Naming everything from the
root is what lets the two run at once.

## Phase 3: extract

1. The queue is still paused and every workspace still drained.
2. Run `git filter-repo` to keep the module's directory as the new root,
   along with the repository-level files it needs (the lifecycle file, the git
   hooks, the agent definitions). Check for large blobs before the first push.
3. Push to `dwcoates/Zettel`, and set up its lifecycle file, its merge queue
   and CI on clean macOS and Linux runners.
4. Install from the new clone into a second `ZETTEL_HOME` beside the old
   install, with a copy of the state. Check it, then stop the old install.
   The old root and the old tree stay until the owner confirms.
5. Move each open workspace whose work is Zettel's.
   - Its branch is recreated from Zettel's main branch, since it was drained.
   - Its worktree is created at `<clone>-worktrees/<name>`.
   - Its record moves to the Zettel repository with its name, links, parent
     and summary.
   - Its Claude session directory moves to the new folder key.
   - Workspaces whose work is not Zettel's stay in the doom section.
6. One commit in the doom repository removes the module, its packages and its
   lifecycle steps.
7. The old worktrees are removed once the owner confirms.

## Open questions for the owner

1. **Which Doom settings Zettel ships**, reviewed when the tracked `doom/` is
   written.
