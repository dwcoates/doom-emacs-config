<!-- used by: daemon/internal/workspace/finish.go (TellOwnedPullRequestsMerged, the one notice a workspace gets when the last pull request it owns merges); placeholders: {{pull_requests}} -->
Every pull request this workspace owns has merged: {{pull_requests}}.

Nothing finishes this workspace for you. Once its work is done, finish it with `agent-repld workspace finished here -outcome delivered`; a finish something still blocks stands, and agent-repl finishes the workspace once nothing blocks it.
