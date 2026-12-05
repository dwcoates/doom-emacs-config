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

### `tools` (3) on `shim.v1.SessionProfileAgent`

- WHAT: `SessionProfileAgentTools`, REQUIRED on every agent profile, holding one optional field per agent-repl tool; `chess_board` is its first, an empty `SessionProfileAgentToolsChessBoard` whose presence offers `show_chess_board`.
- WHY: with the Chess.com features off, no session may offer the board tool (the owner ruled every Chess.com piece is unbuilt while off). The shim cannot read the daemon's features, and the daemon is the one authority, so it states the tools on the profile it already sends.
- A message per tool rather than a `bool`: the tool is a thing offered, and a later prop of it lands on its own message. The wrapper is required, not optional, so a daemon that forgot to state the tools is refused (as `standing` and `landing` are) instead of read as "no tools".
- Consequences: `daemon/internal/workspace/sessions.go` (the one producer) sets it from the daemon's features; the shim validates it (`service/validate/requests.ts`), carries it on `AgentProfile`, and registers the agent-repl MCP server only when a tool is offered (`sdk/agent-repl-mcp.ts`). Every shim test that builds an agent profile states it. Sweep: nothing obviated.

### `off` (3) on `agentrepl.v1.ListSlackChannelsSuccess.listing`

- WHAT: an empty `ListSlackChannelsOff` arm: the Slack features are off, so the daemon reads no channels.
- WHY: with Slack off the daemon builds no channel directory; answering `listed` with no channels would state a falsehood (that the user is in no channel), and `pending` would promise a read that never comes.
- It is an answer, not a failure, so it sits in the success arm per the outcome convention.
- No Configuration Monitor report: a `#` in the composer is not a request for Slack (it also starts `#<number>` references), so telling the workspace about Slack every time would be noise.
- Consequences: the daemon's off channel source answers it; Emacs's composer completion (`lisp/slack-channel-completion.el`) offers nothing on it, and the wire decoder (`lisp/wire-host.el`) and the fake daemon learn the arm. Sweep: nothing obviated.
