<!-- used by: daemon internal/merge/remediationfinish.go (remediationStepFailed, through resumeRemediation); placeholders: {{main_branch}}, {{step}}, {{why}}, {{landed}}, {{attempt}}, {{max_attempts}} -->
Your finish failed at its {{step}} step, so it did not deploy. Why:

{{why}}

Is your gated commit already on {{main_branch}}? {{landed}}

Bring your branch to {{main_branch}}'s tip (merge or rebase it, resolving every conflict so both sides' intent survives), run only the tests your change touches through `agent-repld test run` (never the whole suite), commit, and finish again: `agent-repld workspace finished here -version-part patch -changelog-line "<what the fix changes>"`. Your finish does not join the merge queue: agent-repl runs the full gate again, then lands your branch directly on {{main_branch}} and deploys it. A branch already merged into {{main_branch}} is not merged again: the landing completes what the failed one left undone (the changelog line, the version tag and the landing's record).

This is fixing attempt {{attempt}} of {{max_attempts}}; past the last, the deploy is escalated to the user.

Never pause, resume, evict or move anything on the merge queue.
