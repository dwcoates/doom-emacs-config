# The turn's wait on the vendor's response

The footer read `working · thinking` the moment the shim took a prompt, though
nothing had reached Anthropic's servers yet, and read `working · waiting` only
after 45 seconds of vendor silence. The owner wants `waiting` to stand until
the SDK gives evidence that the servers are working on the request, `thinking`
only after that, and every status indicator to be grey while the footer reads
`submitting` or `waiting` and red only once it reads `thinking` (owner ruling,
2026-11-30). This holds for each request a turn sends, so after each round of
tool calls the footer and the indicators go back to `waiting` and grey until
the next response starts.

## Core design principles

- **Every status indicator tracks the footer's step.** The owner's words: "the
  status indicator should be grey, and it should turn red only after 'thinking'
  is shown in the footer. This should be the same everywhere."
  - Consequence: the footer's color is chosen by step where a step differs from
    its status (`render-colors.json` `footer_steps`), and the roster arm each
    step projects onto takes the same color.
  - It reopens the 2026-11-08 ruling that a silent vendor's workspace is red;
    the blue dot of that ruling stands.
  - It does not claim that the composer gate reads step colors; the gate stays
    on the status arm's color, as `composer_closed_colors` documents.

## Assumptions (autonomous design)

- The evidence that the servers took a request is the first top-level
  `stream_event` whose event is `message_start`. Evidence tier: observed (the
  shim runs with `includePartialMessages`, and the SDK stamps that event with
  `user_message_uuid`). HTTP response headers come earlier, but the SDK does not
  expose them.
- A request goes out when the shim hands the vendor a prompt and again when a
  top-level `user` message carrying a `tool_result` block goes back. Evidence
  tier: declared types plus the CLI's agent loop. The CLI's local preparation
  before the HTTPS request (hooks, gathered context, connection setup) is inside
  the wait; the owner accepted this.
- A request the vendor retries stays awaiting, since a retry sends no response
  event. The owner accepted this.

## Landed changes

### `conversation.v1.SessionUpdate.response_wait` and `SessionContract` revision 3

- WHAT: a standing level, replayed to a late watch, naming its turn and whether
  the turn's current request is awaiting or answered. A new contract revision,
  `SESSION_CONTRACT_RESPONSE_WAIT_LEVEL`, marks a shim that states it.
- WHY: only the shim sees the SDK's `message_start`, and the daemon has to know
  when each request is answered.
- Consequences:
  - The level names its turn, and the footer holds the latest statement whatever
    turn it names, comparing it with the turn in flight when it draws. So the
    order in which the session stream and the turn's own edges arrive cannot
    matter. Before any statement about the turn in flight, the turn is awaiting.
  - That comparison needs the turn's id in the footer. `footer.TurnStarted`
    gained `ID`, and every production site sets it: the prompt queue's
    `deliver.go`, `submit.go`, `join.go`, `acts.go` and `lifecycle.go`; the
    footer's own `OnTurnOpened` and `OnTurnRunningAtAttach`; and the roster's
    `OnTurnRunningAtAttach`.
  - A shim of an earlier revision never states the level, so its turns draw no
    awaiting wait. They draw `thinking` after the ack, as before, until the
    next deploy replaces the shim.
  - A joining prompt starts no wait: it rides the running turn's next request.
  - The keep-alive's turns never move the level.

### `frontend.v1.FooterSubStatusWorkingWaiting.reason`

- WHAT: the `waiting` step says which wait it is: `awaiting_response` or
  `silent`. When both hold, `silent` wins, as the stronger claim.
- WHY: the roster projects the two onto different arms. `silent` keeps its blue
  dot, and `awaiting_response` has none.
- Consequences:
  - The footer's change detection for the roster
    (`footer.wsState.observeSubstatus`) reads the step's own reading through
    `footer.substatusKey`, so a move between the reasons is told to the roster.
  - A `waiting` step with no reason projects onto no roster arm, and is recorded
    at error.

### `frontend.v1.RosterRow.awaiting_response` (83)

- WHAT: a grey roster arm for a request awaiting the vendor's answer. It
  breathes, it is in the working set, its claim is `thinking`, and it is a
  one-shot glyph arm.
- WHY: the sidebar dot and the Emacs tab must be grey for the same step the
  footer draws grey.

### `render-colors.json`

- WHAT:
  - `roster_status` makes `submitting`, `awaiting_response` and
    `vendor_silent` `none`.
  - A new `footer_steps` table makes `working · submitting` and
    `working · waiting` `none`.
  - `one_shot_glyph_arms` gains `awaiting_response`.
- Consequences:
  - The daemon, the webapp and Emacs each assert the new table against the
    schema.
  - The Emacs working ring (`zettel-workspace--working-states`) is the red arms plus
    `zettel-workspace-status-vendor-wait-arms`, so a grey turn is still a turn running.
  - The Emacs tab palette has no row for the three grey arms, so their tabs are
    uncolored.

## Superseded

- `roster-vendor-silent.md`: its red workspace for a silent vendor is replaced
  by grey. The blue dot stands.
