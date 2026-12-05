# The Chess.com and Slack feature switches in the Configuration Monitor

The Chess.com-specific and Slack features of agent-repl were always on, so a person without Chess.com access (the owner, since GNS went away) had a GNS credential probe overrunning its bound every few minutes. The owner ruled that each family sits behind one variable, `AGENT_REPL_CHESSCOM` and `AGENT_REPL_SLACK`, off unless `on`, and that meeting a feature that is off, like any missing configuration, puts a short red-bordered item in the workspace's feed offering to set it. The Configuration Monitor already draws that item, so the contract change is two arms of `agentrepl.v1.UnconfiguredFeature`.

## Assumptions (autonomous design)

- Objective: a workspace that meets an off feature is told once, through the existing Configuration Monitor notice, which offers `/agent-repl-install`.
- Frontend: none new. The notice is the existing `PROMPT_ORIGIN_CONFIGURATION_NOTICE` bubble; the feed's chess board keeps its own `FeedChessBoardUnavailable` state for the board's slot.
- Systems: the daemon (reports and describes the arms); Emacs and the webapp do not change shape.
- Non-additive changes: none.

## Iteration sequence

One increment: the two arms and their messages. No transport, endpoint or convention stage applies.

## Landed changes

### `chesscom_features` (9) and `slack_features` (10) on `agentrepl.v1.UnconfiguredFeature`

- WHAT: two arms, each a message carrying `refused`, the reporter's words for what was left undone, as `UnconfiguredMultiRepoRoot` already does.
- WHY: the owner ruled that any missing configuration met by a workspace yields the red-bordered Configuration Monitor item offering to set it; an off feature met by a workspace is such a gap.
- One arm per feature, not one generic "feature off" arm naming the feature: the arm is the feature, which is what a workspace is told once about (`wsm` `configuration_notices.feature` is the arm's key), and each feature's notice names its own variable and setup row. A generic arm would key both features as one gap.
- Consequences: `configmonitor.Describe` gains both arms; every daemon site that meets an off feature while serving a workspace reports the arm in addition to its own outcome (a refused verb, an unavailable board). The obviated-declaration sweep found nothing: the change only adds.
