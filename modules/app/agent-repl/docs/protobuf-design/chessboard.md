# Chess board service (`chessboard.v1`)

The chess board feed's backend moves out of the daemon into its own auxiliary service,
`daemon/cmd/agent-repl-chessboard`, per section 5.4 of `docs/investigations/2026-11-26-daemon-refactor-plan.md` and the
procedure `/agent-repl-extract-service`. The design below was settled autonomously (owner direction, 2026-11-27).

## Core design principles

- **Frontends never see this package.** The daemon translates each message one to one into `frontend.v1` and
  `agentrepl.v1`, and holds no chess logic.
  - Consequence: the feed's `frontend.v1.FeedChessBoard`, the square token and the heading are composed by the daemon.
  - Does not claim: that the messages are shaped like `frontend.v1`. They are shaped for the service's own state.
- **The package imports no core package and no other service's package.** Every field is spelled in it.

## Assumptions

- The service never calls the daemon, so no host service is declared. Evidence: the old `chessboard.Deps` held a logger,
  a command runner, the environment, the plugin directory, an HTTP client and a lifetime, and nothing of the daemon's
  state (tier: existing code).
- The service writes and reads no database table. Its only durable state is the widget build on disk.

## Landed changes

### 1. `chessboard.v1.BoardSession` and `BoardState` (`board.proto`)

- WHAT: the board's identity (CEE session id and game id) and its state as a oneof of preparing, unavailable and ready.
- WHY: they mirror the three arms the daemon's `frontend.v1.FeedChessBoard` draws, without its heading and token, which
  are the feed's own.
- Consequences:
  - `cee_web_widget` and `cee_square_events_response` are serialized bytes of cee-webapp's messages. Accepted cost: the
    schema lives in the explanation-engine repository and the widget is the only reader.
  - Reader-facing step and reason lines are composed by the service, so the daemon translates their text and nothing else.

### 2. `GetBoard` and `WatchChanges`

- WHAT: `GetBoard` answers a board's state and starts its resolution. `WatchChanges` streams an `opened` acknowledgement first, then every changed
  board with its whole new state, scoped to its connection.
- WHY: the feed's resolver is synchronous (`Board` answers at once, `View` never starts anything), so the daemon caches the
  latest state of each drawn board and never asks the service for a state it holds.
- Consequences:
  - The `opened` message is a rendezvous: it is sent after the watch is registered, so a caller that asks `GetBoard` for each board it holds after receiving it cannot miss a change. It also makes the stream's headers flush, so the call opens at once.
  - Connection scope is the recovery: when the watch ends, the daemon marks every drawn board unavailable ("the service is
    unreachable"), and when a watch reports `opened` it asks `GetBoard` for every drawn board again. A restarted service holds no
    boards until asked, so no ordering between the two restarts matters.
  - No `ViewBoard` rpc exists: a never-drawn session in the daemon's cache is an invariant violation there.

### 3. `InspectSquare`

- WHAT: request is the board, the game point and the square. Success is cee-webapp's answer, relayed. Errors are
  `session_gone` and `backend_unreachable`, the two causes the agent API already distinguishes.

### 4. `ReadBundleFile`

- WHAT: one file of the widget build by stamp and name, answered as bytes.
- WHY: frontends reach only the daemon, and the webapp imports the widget same-origin from the daemon's `/chess-widget/`
  route. The daemon serves that route by reading the file from the service, so the daemon shares no directory with it.
- Consequences: bundle files are a few hundred kilobytes, well inside one unary message. A stamp other than the current
  build's is `not_served`, the daemon's 404.

### 5. Deploying the chess board service

- `agentrepl.v1.DeployComponent` has `DEPLOY_COMPONENT_CHESSBOARD` (13), so a deploy reports the service as its own
  component, and `frontend.v1.FooterStatusActivityUpdateComponent` gains `chessboard` (12,
  `FooterStatusActivityUpdateComponentChessboard {}`), so the footer's update line names it among what a deploy
  restarts. The webapp draws a component by its arm's name, so it needs nothing more.
  - The arm was missed when the service landed, so the daemon sent a component with no arm set, which the webapp
    refused as undecodable. The footer's arm test (`TestEveryComponentDrawsAnArm`) now walks `deployprogress.All()`,
    the whole vocabulary, rather than a hand-picked list, so the next service's missing arm fails a test.

## Service recovery at boot

- The service holds each board's state in memory only. Its boot reads the widget build already on disk (the checkout's
  `dist/` stamp file against the widget sources' hash) and serves it at once, so bundle URLs a feed row drawn before the
  restart still resolve until a board resolves again.
