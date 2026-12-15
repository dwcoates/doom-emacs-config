# Creating a workspace: the remaining flags

- `-originator emoji-ack|user-or-workspace` states who is creating the
  workspace, which decides the kind of workspace it is (`lifecycle-stages.md`). The default is `user-or-workspace`. `emoji-ack` is only for
  the daemon's Slack reaction initiator (an `announced` binding,
  `slack bind`), and requires `-slack-thread URL`.
  - `-slack-subscribe listen|respond|interact` (only beside `-slack-thread`)
    subscribes the new workspace to that thread at creation; a subscription
    Slack refuses fails the create (`slack-threads.md`).
  - The daemon never infers the kind: `-slack-thread` alone does not make a
    workspace emoji-ack. It records the thread and stores it as a reference
    link labelled "Originating Slack thread".
- `-one-shot -prompt TEXT` makes a workspace that finishes its commission
  unattended and then runs `workspace finished here`, as the daemon's
  completion directive tells it.
  Without `-one-shot`, `-prompt` is the opening prompt and the workspace stays
  open for the user.
- **CRITICAL: Separate work ALWAYS starts in a created workspace.** Never cut a
  worktree or a branch by hand for it (`git worktree add`, `git checkout -b`,
  `git switch -c`): a hand-cut worktree is one no workspace owns and nothing
  cleans up.
- A create is SYNTHESIS, not investigation. Write what the new workspace must
  do and put the investigation into its prompt: run no tests, crawl no
  threads and read nothing large first. At most one shallow lookup to name
  the work.
- Create ONE workspace unless the user asked for more. A process-style ask
  ("one per failing test") is one workspace whose prompt does the enumerating
  and creates the rest.
- Omit `-name` and the daemon names the workspace from its prompt, in either
  form (standard or `-one-shot`). A name you
  give follows the naming rule in `prompts/workspace-name-rule.md`, the one
  text every brief that asks for a workspace name splices in: at most four
  words and forty characters, lowercase and hyphenated, naming the SUBJECT,
  with no prefix or suffix of your own.
- Give `-priority` or `-model` only when the user named one.
- `-backlogged` creates the workspace BORN BACKLOGGED: its row is inserted in the backlog, so
  no sidebar draws it even for an instant. Use it for a workspace nobody is
  meant to open, such as an intake that works out a request and hands it on.
  `workspace set -backlogged` after the create leaves a window in which the
  workspace is drawn, so a create that wants none uses `-backlogged`.

- `-pre-deploy-prompt TEXT`, `-pre-deploy-script PATH:SECONDS`,
  `-post-deploy-prompt TEXT` and `-post-deploy-script PATH:SECONDS` (each
  repeatable, kept in order) REPLACE the repository's hooks of that stage for
  every deploy of the workspace; a stage given none runs the repository's.
  Give them only when the user asked for that workspace's deploys to differ.
- To hand uncommitted edits to the new workspace, snapshot them with
  `SHA=$(git stash create "<what>")` (which touches neither the working tree
  nor the shared stash stack) and open its prompt with "First, run
  `git stash apply <SHA>`". Always the SHA, never `stash@{N}`, and `apply`,
  never `pop`. Store or tag the SHA if the gap will be long, since `git gc`
  may prune it.
- Afterwards, tell the user each workspace's name and what it was asked to do.
- The workspaces a new one derives from (its parent, and the one it forks) are
  told when it is created, when it lands and when it finishes without landing.
  Nothing needs to be relayed by hand.
- Usage: `agent-repld workspace create -repository here|DIR -relationship
  child|peer [-parent WS] [-lands-into WS|main] [-origin-master]
  [-source-branch BRANCH] -context fresh|fork|subagent|transcript [-fork WS]
  [-subagent ID] [-transcript PATH] [-one-shot [-close-after WS] [-cleanup-source-worktree]
  [-compact-requester-after] [-profile-gate]] ...`.
- `-source-branch BRANCH` cuts the new workspace a NEW branch
  (`git worktree add -b`) at BRANCH's tip as it stands at create time. BRANCH
  is untouched. An unknown branch is refused `unknown_source_branch`.
- `-context subagent -subagent AGENT_ID` forks the context of the session that
  spawned that subagent. It is REFUSED for now, loudly (the shim cannot yet
  fork a subagent's own transcript); an unknown subagent is refused
  `unknown_subagent`. Use `-context fork -fork WS` or `fresh` instead.
- `-context transcript -transcript PATH` forks a transcript file whose
  workspace is gone (`create-context-fork`).
- One-shot landing effects, each only with `-one-shot`:
  - `-close-after WS` finishes WS once the one-shot lands. Refused
    `unknown_close_after` when WS is not open, is another repository's, or is
    the requester.
  - `-cleanup-source-worktree` removes the worktree that had the source branch
    checked out once the one-shot lands; never the main worktree or a
    registered workspace's. Only with `-source-branch`.
  - `-compact-requester-after` sends the requesting workspace `/compact` right
    after the landing's notice. Needs a workspace requester.
  - `-profile-gate` profiles the one-shot's merge test gate.
- `name_reserved` means a name another create in flight is claiming.
- **A LANDING CHILD lands a branch while this workspace stays open**:
  `workspace create -repository here -relationship child -parent here
  -lands-into main -source-branch BRANCH -context fork -fork here -one-shot
  -prompt TEXT`. Its landing reaches the parent as ONE line. Children are
  never hidden: the parent sees each child as a bubble in its feed (name
  clickable, summary, a status-colored border while open), its open children
  in the footer children panel, and its merged or finished children in the
  topbar summary's click menu.
