---
name: agent-repl-merge-queue
description: 'Land work through the agent-repl merge queue, the ONLY way into master in this repository, and control the queue. A merge is one of two kinds. Finishing THIS WORKSPACE (`workspace finished here`) deploys its own branch as its repository''s `.agent-repl/lifecycle.yaml` says (for agent-repl: landed where its landing target says, then the runtime rolled out), in place once the current turn ends, holding the feed, and finishes this workspace as landed once the deploy succeeds, removing its worktree and keeping its branch (a failure leaves it open and is reported back). A LANDING CHILD (`workspace create -relationship child -one-shot -source-branch BRANCH`) lands a NAMED BRANCH (one cut by hand, or any workspace''s, whoever owns it), or this workspace''s own branch while it stays open, in a visible one-shot child cut from that branch while this workspace keeps working, optionally finishing another workspace, removing the branch''s worktree, compacting this workspace or profiling the merge gate once it lands; its landing reaches this workspace as one line. Any merge may go to the FRONT of the queue (a hotfix), and a merge that must run before the one ALREADY RUNNING commandeers its spot. A deploy onto a versioned repository''s main branch (agent-repl''s master) names how it moves the version (minor or patch) and its changelog line. Also reads the queue''s status, prints its plain-text summary for reading on a phone, takes a merge off it, puts a merge that left the queue without landing back in line as itself (requeue), discards one, moves a waiting merge up, down, or to any place in one call (front, back, behind a merge, or an index), pauses, hard-stops or resumes a queue, and subscribes this workspace to a queue''s depletion, pause and resume (following one workspace''s merge is `workspace subscribe`, `/agent-repl-workspaces`). Use whenever work is finished and must reach master or a parent workspace, whenever a tangential fix or an attempt to test on master should land while work goes on, whenever you would otherwise run git merge, commit, cherry-pick or push onto master, whenever a queued merge must be removed or moved, a merge that failed or was evicted must go back in line or be discarded, or the queue paused, hard-stopped, resumed or followed. Holding a repository''s deploys is /agent-repl-runtime''s.'
argument-hint: "here [front] [minor|patch <changelog-line>] | land-child <branch> ... | status | summary [-repository here|DIR|-all] [-window AGE] | dequeue | requeue | discard | move-up | move-down | move | pause [-hard] [-to-land] | resume | subscribe | unsubscribe"
allowed-tools: Bash(~/.claude/skills/agent-repl-merge-queue/agent-repld:*)
---

## What This Skill Does

Every operation is one `agent-repld` command over the serving daemon's RPCs,
run through `~/.claude/skills/agent-repl-merge-queue/agent-repld`. The DAEMON
owns each command's flags and refusals: run `agent-repld workspace` or
`agent-repld merge-queue` with no verb for their usage. This skill says WHEN
and WHY. Nothing merges by hand. What a deploy does once it reaches the front
is its repository's lifecycle config, which `/agent-repl-workspaces` documents.

## 0. Choose the kind of merge

Choose by these rules, in order.

1. The user named one: use it.
2. This workspace's worktree is the repository's MAIN worktree: NEVER merge
   `here`. Land work from it through a landing child of a branch cut for it.
3. This workspace concludes once the merge lands (nothing more is to be done in
   it; work after the landing is lost): finish `here`.
4. Otherwise: a LANDING CHILD. It is the kind for:
   - a tangential or piecemeal fix landed while this workspace keeps working;
   - an implementation attempt landed so this workspace and the user can test
     it on master;
   - a round of an instrumentation loop (step 3e);
   - landing a finished branch of another workspace.
   - A subagent's branch (`-context subagent -subagent AGENT_ID`) is refused
     loudly for now: land it by another route the user names.

Before finishing `here`:

- Every ruling the user gave in this workspace is implemented, and nothing the
  user asked for is unfinished. CRITICAL: if anything is, finish it or STOP and
  surface it. NEVER finish the workspace instead.
- Every change is committed with its tests passing; work left uncommitted when
  the turn ends fails the merge.
- Once the finish stage has run, and before the merge goes in line, this
  workspace's conversation is compacted for remediation and its session
  switched to the latest Sonnet. No flag controls it.
  - Keep-alives while the merge waits, and every test-failure or conflict
    turn the queue hands back, run on that compacted Sonnet context.
  - A merge that ends without landing hands the workspace back on the model
    it ran before, with no second compaction.
  - A deploy remediation's finish, which lands directly, is never compacted.

Before a landing child:

- The branch holds exactly the work to land, committed, with its tests passed.
- Any existing branch may be landed, whichever workspace owns it, open or
  finished; who owns it is never a refusal. To land THIS workspace's own work,
  finish the workspace (`workspace finished here`) unless it must land while
  this workspace keeps working.
- The child works on a NEW branch cut at the branch's tip when it is created;
  the branch itself is left untouched.
- Give `-cleanup-source-worktree` unless the branch's worktree must be kept
  (it removes only the worktree that had the branch checked out, never the
  main worktree or a registered workspace's), and `-close-after WS` when the
  work came from another workspace that is done once it lands.
- `-compact-requester-after` ONLY when the user asked for this workspace to be
  compacted once the landing is told; `-profile-gate` ONLY when the user asked
  for the merge's test gate to be profiled.

Either kind (a landing child's placement and version go on its own
`workspace finished here`):

- `-placement front` only for a merge that must land before the work already
  waiting (a hotfix); `-placement behind=MERGE` to land directly after a named
  merge in line (the name `merge-queue status` lists), taking its front mark;
  otherwise `-placement back`. A name not in line is refused
  (`placement_behind_not_in_line`).
  - A merge placed `behind=MERGE` waits on MERGE: it is not admitted until
    MERGE has left the queue.
  - If MERGE leaves without landing, the merge behind it fails too, naming
    MERGE, and its requester is told.
- `-compact-after`, and the hook flags `-pre-deploy-prompt`,
  `-pre-deploy-script`, `-post-deploy-prompt` and `-post-deploy-script` (which
  replace the repository's hooks of that stage), ONLY when the user asked for
  them on this merge; never copy this workspace's own deploy hooks in.
- The version increment, by these rules, in order:
  1. The merge lands on the main branch of a repository whose lifecycle config
     sets `version_tag` (agent-repl's master): give `-version-part minor` (a
     new capability or a changed behavior, breaking or not) or
     `-version-part patch` (a fix, or nothing a user sees), with
     `-changelog-line` in the voice of a release note.
  2. Any other merge (an unversioned repository, or into a parent workspace):
     neither.
  - CRITICAL: a MAJOR increment is never available; only a human tags it.

## 1. Request it

- Finish this workspace (outcome `landed`, the default; `-outcome delivered` and `abandoned` land nothing and take none of these flags): `workspace finished here -placement back|front
  [-version-part ... -changelog-line ...]`.
- Landing child: `workspace create -repository here -relationship child
  -parent here -lands-into main -source-branch BRANCH -context fork -fork here
  -one-shot -prompt TEXT [-close-after WS] [-cleanup-source-worktree]
  [-compact-requester-after] [-profile-gate]`, the prompt telling the child to
  land itself with `workspace finished here -placement back|front` and, for
  agent-repl's master, `-version-part minor|patch -changelog-line TEXT`.
  - The child is drawn in this workspace's feed as a bubble (its name opens
    it, with its short and long summary, bordered in its status color while
    open) and listed in the footer's children panel while open, then in the
    topbar summary's click menu once merged or finished. A child acknowledged
    merged is finished.
- Refused: report the printed arm verbatim and STOP.

## 2. End the turn

- After finishing `here`: say in one line that the deploy is requested, finish
  the turn's work, and end the turn normally. When it ends, the repository's
  finish-stage hooks run first, before the deploy is put in line
  (`/agent-repl-workspaces`); the deploy starts after them.
  NEVER request it a second time.
- After creating a landing child: say so in one line and carry on with this
  workspace's work. The child lands itself; do NOT wait, poll or check on it.

## 3. Answer the merge's prompts (later turns)

- a. A conflict-resolution prompt: resolve the conflicted files in the worktree
  the prompt names, so the result builds, and `git add` them. CRITICAL: NEVER
  run `git rebase --continue`, `--abort` or `--skip`; the queue continues the
  rebase itself.
- b. A test-failure prompt: remediate as a TARGETED loop over exactly the
  failing cases it hands over: run them with the commands it gives, fix, rerun,
  until every one passes; then commit the fix with its tests and end the turn.
  CRITICAL: NEVER run a whole suite or `bin/test-all.sh` while remediating, and
  NEVER end the turn while a handed-over case still fails. A turn that commits
  nothing fails the merge without another run.
- When a conflict or a failure cannot be repaired correctly, give the merge up
  from that turn: `merge-queue give-up -reason TEXT`, then end the turn saying
  why. The merge leaves the queue at once and no test run starts. CRITICAL:
  NEVER leave a repair broken, unresolved or uncommitted on purpose to make the
  merge fail; that spends a whole test run on a merge that cannot land.
- When a conflict's resolution leaves the target carrying ALL of the branch's
  work under other commits, so the rebase drops every commit of the branch,
  declare it from the resolving turn: `merge-queue already-landed -reason TEXT`.
  The merge then ends as already on the target with nothing to land, instead of
  failing as work lost. A rebase that drops every commit undeclared still fails.
- c. The line "Your child `X` deployed; this is its one update to you.": report
  it in one line, then go to step 3e for a round of an instrumentation loop;
  otherwise STOP. A merge that left without landing stays off the queue with
  its request: requeue it with `merge-queue requeue NAME` (NEVER re-request it,
  NEVER make a new workspace), or end it with `merge-queue discard NAME`. A
  request whose enqueue compaction ended killed, failed or timed out (or whose
  finish stage or turn wait failed) stands off the queue the same way, cause
  `enqueue_failed`, listed by `status` and `summary`, and its workspace is told
  the cause; `requeue` compacts it again before it goes in line. A request is
  never held only for the next boot. A
  report of a landing
  on agent-repl's master arrives once the build carrying it runs; a report that
  the repository's deploy stage is held or the rollout failed means the
  running build does NOT carry it. The line arrives once the child's change is
  deployed: for a merge in agent-repl's own repository only after the merge
  queue lead approves the landing's deploy (it may hold and remediate it first),
  and in any other repository at the landing. If the lead never approves,
  you are told as for a failed deploy ("workspace `X`: deploy failed") instead.
- d. A notice that a subscribed queue depleted, was paused or was resumed: act
  only as far as the work the subscription was taken for calls for; otherwise
  report it in one line and STOP. A paused notice means the queue is held; the
  resumed notice that follows says it runs again. NEVER poll the queue between
  notices. A notice that waited behind your turns lists every change since the
  last one you were told, oldest first, and its queue is the queue as it stands
  when it reaches you. A notice saying the subscription ended is the last;
  subscribe again only if the work you subscribed for still needs it.
- e. A landing report for an instrumentation round: reproduce, read the records
  the round added, and either remediate (landing the fix as the next round) or
  add the records still missing and land them as the next landing child. While a
  round's merge runs, work the next open question; never wait on it.
- f. A report that a deploy HOOK failed (a script that exited non-zero, ran
  past its timeout or could not start, or a prompt hook that did not
  complete): investigate it from the hook's tab and its log, fix the cause,
  and finish again. A failure after the local merge landed keeps the landing.

## 4. Controlling the queue

- `merge-queue status [-repository here|DIR]` reads every queue, or one. Each
  queue's `offQueue` lists the merges that left it without landing, with name,
  branch, kind and cause, and its `size` counts the queue now: `inQueue`
  (running, waiting and out of line together), `running`, `waiting`,
  `outOfLine` and `offQueue`.
- `merge-queue summary [-repository here|DIR|-all] [-window AGE]` prints the
  queue's state as plain text, for the owner to read on a phone while
  remote-controlling a workspace. It is the answer to "how is the queue",
  "what is merging" and "when does mine land" from a phone; relay it as it is
  and do not reformat it.
  - The text is plain: one fact per line with a blank line between every two
    lines, no table, no markdown, no JSON. The daemon composes it
    (`agentrepl.v1.GetMergeQueueSummary`), so it is assembled in one place and
    the command only prints it.
  - It covers the calling workspace's repository unless `-repository DIR`
    names another or `-all` asks for every one. `-window` is the history
    window as an age (`90m`, `36h`, `7d`), `24h` by default.
  - Each line is present only when it applies: whether the queue runs or is
    paused (and who paused it), a standing deploy hold, the waiting merges in
    order with their marks (front-placed, waiting behind another merge, parked
    at a cold gate), the active merge with its time, step, repair rounds and
    the version it will tag, the merge queue lead's state, the window's landed,
    failed and evicted merges with a reason for each failure, the average and
    slowest enqueue to landing, the average test gate, the last landings with
    their version and duration, the merges that left the queue without
    landing and wait to be requeued or discarded, and an ESTIMATE of when the
    last waiting merge lands.
  - The failure and timing figures come from the metrics store
    (`/agent-repl-metrics`), which does not label them by repository: they
    count every repository, and the text says so when it covers one. When the
    store cannot be read, a line says so in their place and the daemon logs
    it at ERROR.
- `merge-queue landings -repository here|DIR -since WHEN [-until WHEN]`
  answers what landed on the repository's main branch in the window, from the
  record the daemon writes at each landing naming its path. WHEN is an age
  (`90m`, `36h`, `7d`), a date (`2026-11-20`, local midnight) or an RFC 3339
  instant; an unset `-until` is now; both edges are inclusive.
  - `throughQueue` lists, with its `count`, the merges the queue landed: a
    finish, a one-shot's, a landing child's.
  - `otherwise` lists, with its `count`, every other landing, each with its
    `path`: `queueBypass`, `mergeQueueLead`, or `direct` (`land-direct.sh` run
    by a caller holding neither role).
  - `land-direct.sh` records each landing it makes itself, with
    `merge-queue record-landing -repository DIR -branch BRANCH -head COMMIT`
    from the caller's worktree. Run it by hand only as the one command the
    script prints when it exits 5, a landing the daemon did not record.
  - CRITICAL: "merged through the queue" is the `throughQueue` list ONLY.
    Report the `otherwise` list separately, and NEVER fold it into the
    queue's count.
  - A `coverage` of `partial` means recording began after the window's start,
    at `recordedSinceMs`: the lists hold only the landings since then. Say so
    in the answer; NEVER count commits on the main branch to fill the gap.
  - NEVER count `merge(<branch>): ...` commits or grep logs to answer how
    many landed.
- `merge-queue dequeue MERGE`, `merge-queue move-up MERGE` and
  `merge-queue move-down MERGE` take a merge off the queue or move it one
  place. MERGE is the name `merge-queue status` lists it under (a landing child's workspace name), or `here` for this workspace's own merge.
- `merge-queue move MERGE|here -placement front|back|behind=MERGE|index=N`
  moves a WAITING merge to any place in its queue in ONE atomic call. CRITICAL:
  use `move` whenever a merge must go more than one place; NEVER loop
  `move-up`/`move-down`.
  - `front` is the head of the waiting line: directly behind the running merge,
    ahead of every other waiting merge INCLUDING earlier front placements; the
    merge becomes a front merge.
  - `back` is behind every waiting merge.
  - `behind=MERGE` is directly behind the merge the queue lists under that name
    (waiting or running; behind the running merge is the same place as front).
    Unlike `-placement behind=` on a request, it sets up no wait on that merge
    landing.
  - `index=N` is the 0-based place among the WAITING merges (the running merge
    is not counted; 0 is the front).
  - The moved merge takes the front mark of its new place (front at the head,
    otherwise the mark of the merge directly ahead), so front merges stay ahead
    of ordinary ones. A merge already on that place answers success and stays.
  - Refusals, each changing nothing: `no_such_queued_merge` (the workspace has
    no WAITING merge: none, running, only requested, or stepped aside for a
    repair), `placement_behind_not_in_line` (`behind=` names no merge in line on
    that queue), `index_out_of_range` (carries `index` and `waiting`; the last
    place is waiting-1).
- A merge's request lives until it lands or is discarded. Any exit short of a
  landing (dequeue, failure, a restart that could not resume it, backlogged at its
  cold gate, the merge ahead not landing) keeps it OFF THE QUEUE with its
  cause, keeping its branch, version part, changelog line, hooks and cleanup
  flags.
- `merge-queue requeue MERGE|here [-placement back|front|behind=MERGE]
  [-model M]` puts the SAME request back in line as itself (same workspace,
  same branch and values). Placement defaults to back.
  - `-model M` makes the merge's session resume on model M in the same step,
    so a cold conversation is read once on it, with no separate SetModel; M
    not in the login's catalog is refused `not_in_catalog`.
  - A merge whose workspace is parked at its cold gate is requeued too: it
    goes in line skipped, and the daemon answers the gate at once by a
    compaction of the whole conversation with Haiku, keeping the prompts held
    at the gate. The merge resumes at its place once the session is up.
  - Refusals: `unknown_merge`, `still_queued`, `branch_gone`,
    `already_landed`, `workspace_finished`, `placement_behind_not_in_line`,
    `not_in_catalog`.
- `merge-queue discard MERGE|here` ends a request off the queue, finishing no
  workspace. No branch is ever deleted. A merge still in line is refused
  `still_queued` (dequeue first).
- `workspace finished` answers at once: the
  queued merge's gate runs the repository's rule suites (`repo-scans`,
  `byte-compile`, `shellcheck`, `ert-rules`, `webapp-rules`) first, and a
  failure reaches the workspace as the gate's fixing attempt. The contract is
  `modules/app/agent-repl/AGENTS.md`, "The merge queue's test gate and
  remediation contract".
- `merge-queue pause -repository here|DIR|all` and `merge-queue resume
  -repository here|DIR|all` suspend or resume a queue. `-repository` is
  required; `all` names every repository's queue.
- `merge-queue pause -hard -repository here|DIR|all` is a HARD STOP: it pauses
  the queue and also interrupts the agent turn of every merge stopped at a
  fixing attempt or a conflict resolution, and of every waiting merge's
  background rebase. A turn at any other step (a deploy-stage prompt)
  is left to finish. A queue already paused is not refused. On resume, each
  interrupted step is prompted again without spending an attempt.
  - CRITICAL: hard-stop ONLY when the user asks to stop the queue's work now.
- `merge-queue pause -to-land -repository here|DIR|all` marks a pause made to land a change: the only
  pause the queue bypass holder's turn end lets through. A pause without it,
  such as one the user asked for, stands until it is resumed explicitly.
- A queue the HOST paused (`by the host` in its hover) stands for a merge
  test gate whose runner could not be built or started: nothing of the branch
  was judged and no fixing attempt was spent. Resume it once the cause named
  is fixed; the merge's gate then runs again from its start.
  - A runner the compiler rejected at the branch's own source is not such a
    fault: it is the branch's failed gate, and goes to a fixing attempt.
- Each queue has two exclusive slots, each held by at most one merge: the
  HEAD (the one merge running the test gate and landing) and FIXING TESTS (one
  merge fixing its failing tests out of line).
  - RESOLVING CONFLICTS takes no slot: every merge whose rebase conflicted
    resolves its conflicts out of line at once, and none waits for another.
- A merge whose next step waits on an agent turn of its own STEPS ASIDE, for
  one of two reasons: its WHOLE test suite finished with any failure (its
  session fixes them), or its rebase onto the target's tip hit conflicts (its
  session resolves them).
  - The head steps aside for either reason; no other member steps aside.
  - A merge fixing tests takes the fixing-tests slot, or waits for it out of
    line, in order, when another merge holds it; a merge resolving conflicts
    starts at once. The next merge in line takes the head at once.
  - A merge waiting for the fixing-tests slot has its brief delivered once it
    holds the slot, not before; nothing is handed its session until the
    holder's return grants it the slot.
  - `merge-queue status` lists it at stage `fixing_tests`,
    `resolving_conflicts` or `awaiting_repair` (the fixing-tests slot awaited,
    and its 1-based place). The sidebar draws "fixing tests", each
    "resolving conflicts", and each "waiting to fix tests", under the head.
  - A waiting merge's background rebase runs git only: a conflict aborts the
    rebase and steps the merge aside to resolve; it runs the resolving
    rebase in its session at once and returns to the line.
  - Once its turn ends it goes back in line at the first waiting place, next
    after the merge being worked on, never evicting it. It then rebases onto
    the tip and reruns its whole suite when it heads the queue.
  - A test step aside spends one of its fixing attempts: a failing suite
    after its last one fails it out. A conflict step aside spends no fixing
    attempt, and if its rebase on return conflicts again it steps aside again.
  - A merge with nobody in line behind it repairs in place, holding the head.
  - It survives a daemon restart.
- `merge-queue subscribe [-repository here|DIR]` has this workspace told, in
  one short line naming the queue, when the queue AS A WHOLE depletes, is
  paused, or is resumed, instead of polling it. It is never told what one
  merge does (put in line, started, stepped, landed, failed, taken off,
  deployed). It ends on `merge-queue unsubscribe`, on the workspace's finish,
  and on its own when a queue in scope depletes, that notice being its last
  (subscribe again to follow the next work).
- To watch ONE workspace's merge land, deploy or be evicted, subscribe to that
  workspace, not the queue: `workspace subscribe WS` (`/agent-repl-workspaces`)
  holds `-events lifecycle` by default, which tells deployed (the change is
  done: in agent-repl's own repository once the merge queue lead approves its
  deploy, after any remediations, and elsewhere when its merge lands; a deploy
  the lead never approved is told as failed, and means the change is NOT
  known to be running), evicted (with the reason),
  finished (its notice says how the work ended: landed, delivered or abandoned) and cold_gated. WS need not have a merge
  in line yet, and each workspace watched takes its own subscription, which
  ends on its terminal notice or on `workspace unsubscribe WS`. Waiting for
  'after X lands' is this, never a queue subscription.
- A repository whose `.agent-repl/lifecycle.yaml` sets `deploy_checks` holds
  its queue's head after every deploy until the deploy is checked.
  - Deploys in a row form a chain. The repository keeps ONE standing merge
    queue lead across every deploy, on Opus at low effort: it checks each
    deploy, fixes what it dispatches to itself in the same turn (finishing on
    its own), and settles an escalation with the user (finishing once they
    agree). It leads the merge queue's space and is named `merge queue` by
    every `agent-repld` verb (its stored name, `deploy-mediator`, no longer
    resolves, and no create or rename may take it). It stays open, warm and in
    sight for good, and the queue's purple label opens it too;
    its conversation is compacted by Haiku the moment three quiet checks
    follow a dispatch or an escalation, never cleared.
  - The sidebar labels the repository in purple: "HOT-LOADING ZETTEL" while
    a build rolls out (a landing's or a landed fix's), "ASSESSING ZETTEL
    HEALTH" while the lead checks it, "FIXING ZETTEL" while the
    lead fixes it or what its gate failed on, "TESTING
    ZETTEL FIXES" while a finished fix runs its gate and lands. A click
    selects the workspace at work.
  - `merge-queue status` answers its advance as `checking`, with its stage
    (`rolling_out`, `assessing` or `fixing`, naming the lead) and
    `remediations_in_a_row`; `paused` wins while the queue
    is also paused.
  - Only the lead decides, from the turn its check's brief started, with
    `merge-queue check approve|escalate -summary TEXT`, or
    `merge-queue check dispatch -summary TEXT` reading the
    problems from standard input as a JSON list of `{"statement", "evidence"}`.
  - The lead also keeps the kinds of log record the checks leave out,
    with `merge-queue check ignore -operation OP [-message TEXT] -why TEXT`
    and `merge-queue check unignore -operation OP [-message TEXT]`; a
    check whose window holds no other warning or error runs no lead turn.
  - The repository's lead, when `production_checks` in
    `.agent-repl/lifecycle.yaml` is on, reviews what production logged between
    landings: it decides each span with `production-check decide -summary TEXT`
    or `production-check dispatch -summary TEXT` (children as JSON on standard
    input) and folds one child into another with
    `production-check fold -folded WS -surviving WS`; both checking leads'
    duties are the one lead prescription, `metaprompt-lead.md`.
  - Any agent starts an on-demand production run with
    `production-check run -repository here|DIR`, as the `run` row of the
    topbar's production-checks chip does: the repository's lead reviews everything the
    log-site tally keeps, proposes one child per issue, and makes what the user
    approves with `production-check dispatch-approved -summary TEXT`
    (children as JSON on standard input), apart from any span and whatever the
    pause. Refusals: `unknown_repository`, `checks_off`.
  - Any agent pauses a repository's production checks with
    `production-check pause -repository here|DIR` and resumes them with
    `production-check resume -repository here|DIR`, as the `auto` row of
    the topbar's production-checks chip does. A pause interrupts the repository's lead,
    drops every undecided span, and refuses its span decisions and folds with
    `paused`; a resume starts the checks again at the first landing after it.
    Refusals: `already_paused`, `not_paused`, `unknown_repository`,
    `checks_off`.
  - Refusals: `not_merge_queue_lead` (not the workspace the check was told to) and
    `no_deploy_check_owed` (a fix is dispatched already). A dispatch is never
    refused for what the deploy holds.
  - An escalated check holds the queue until the escalation's fix deploys and
    is approved, or the user releases it: the sidebar's "release" beside
    "ZETTEL NEEDS YOU", or `merge-queue release-escalation -repository
    here|DIR`, refused `no_escalation_held` when no escalation holds the
    queue. The lead stays open.
  - The lead's `workspace finished` answers `landing_directly`:
    it never joins the queue. Its gate, direct landing and deploy run
    unattended; a failed gate comes back to it as a resumed turn.
- Holding or releasing a repository's deploys is `/agent-repl-runtime`'s.

### Commandeering the running spot

The user wants a merge to run BEFORE the one already running, not merely be
next (owner ruling 2026-10-23). CRITICAL: do this only when the user asked for
it; it discards the running merge's test progress.

1. Put the commandeering merge at the front: a new request uses
   `-placement front`; a waiting one is moved there in one call with
   `merge-queue move MERGE -placement front`.
2. `merge-queue status` and note the running merge's name. Its request is
   kept when it is dequeued; nothing needs recording.
3. `merge-queue dequeue RUNNING`. The commandeering merge starts.
4. Once `merge-queue status` shows the commandeering merge running,
   `merge-queue requeue RUNNING -placement front` puts the displaced merge
   back at the FRONT so it runs right after. Anyone may run it: NEVER prompt
   the workspace, and NEVER re-request the merge.
5. Report which merge was displaced and that it was requeued.

- **CRITICAL: between the dequeue (step 3) and the requeue (step 4), a
  different front placement can slip ahead of the displaced merge.** Nothing
  closes this gap short of a daemon verb that does all of it atomically.

## Notes

- **CRITICAL: Always call the INSTALLED front door,
  `~/.claude/skills/agent-repl-merge-queue/agent-repld`, never a worktree's own
  copy.**
- **CRITICAL: NEVER merge, commit, cherry-pick, rebase, reset or push onto
  master by hand, nor change the queue by hand, nor poll it in place of a
  subscription.** The queue is the only path into master.
- **CRITICAL: On a failed or refused merge, report and stop.** Never retry by
  hand or work around the queue.
  - The one refusal answered in place is `no_layout_facts`: the workspace
    records no merge geometry. Restate its landing target with
    `workspace set WS -lands-into main` (or `-lands-into W`), as the refusal
    says, then finish it again. That records the geometry explicitly, and
    nothing is ever inferred (`/agent-repl-workspaces`, "NO MERGE GEOMETRY").
