<!-- used by: daemon internal/merge/process.go (run.conflict); placeholders: {{conflict_commit}}, {{source_branch}}, {{worktree_dir}}, {{target_branch}}, {{conflicted_files}}, {{after_give_up}} -->
The merge queue is landing {{source_branch}} on {{target_branch}}. It is rebasing {{source_branch}} onto {{target_branch}}'s tip in the worktree {{worktree_dir}}, one commit at a time, and replaying the commit {{conflict_commit}} CONFLICTED in: {{conflicted_files}}.

The rebase is stopped in progress in {{worktree_dir}}. Resolve the conflict there: edit each conflicted file to the right result, then `git add` it. Make the result build and pass as you would leave any commit: when the resolution needs a change in another file to build (a renamed symbol, a changed signature), make that change too and `git add` it. Do NOT run `git rebase --continue`, `--skip` or `--abort`, and do not commit, reset or check out a branch: when your turn ends the queue checks that nothing is still conflicted and continues the rebase itself.

If {{target_branch}} already carries ALL of {{source_branch}}'s work under other commits (the same change landed separately), say so, then make this commit change nothing: restore every file it touches to the rebase's HEAD version (`git restore --source=HEAD --staged --worktree <file>` for each), so the rebase drops it. Declare it before your turn ends, naming where {{target_branch}} carries the work:

`agent-repld merge-queue already-landed -reason "<the commit or change on {{target_branch}} that carries this branch's work>"`

The merge then ends with nothing to land once the rebase keeps none of the branch's commits. Declare it only when the whole branch is already there: a rebase that still keeps a commit after the declaration fails the merge. A branch with only some of its work already there is resolved as usual, keeping what is new.

Never leave a resolution broken, unresolved or half done on purpose to make the merge fail: that spends the queue's test run on a merge that cannot land. If you cannot resolve the conflict correctly, give the merge up instead, then end your turn with a reply saying why:

`agent-repld merge-queue give-up -reason "<why the conflict cannot be resolved here, in a sentence or two>"`

The merge leaves the queue at once, and the rebase is aborted so the branch keeps its base. {{after_give_up}}
