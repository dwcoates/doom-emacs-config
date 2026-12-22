# Replacing a shim under live work: DetachSession and the `attach` source

A shim whose build is stale is replaced today by ending its vendor child, so the
daemon waits until the session has no turn and no detached work. With the vendor
child held by `agent-shim/vendor-holder`, the child can outlive its shim. This
change lets the daemon ask a stale shim to detach, and a fresh shim to attach to
the same running child with the old shim's state.

## Assumptions (derived from the code and the request)

- Objective: a stale shim is replaced without ending its turn or detached work.
- No frontend component. Systems: `agent-shim/claude/shim`, `daemon`, the holder.
- Additive on the wire: one new verb and one new `StartSession` source arm.
- A shim or daemon that predates the verb answers `unimplemented`, and the
  daemon then replaces that shim as it does today.

## Iteration sequence

The `DetachSession` verb, then the `attach` source, then the runtime's carry shape.

## Core design principles

- **The holder stays free of any protocol.** Consequence: every fact the new shim
  needs travels in the carry, never through the holder. It does not claim the
  holder's command line is frozen.
- **A refused detach changes nothing.** Consequence: every refusal is decided
  before the holder is told to detach, and the old shim keeps serving.

## Grounding (claude 2.1.354, SDK 0.3.354, 2026-12-21)

- A second `initialize` succeeds mid-turn and keeps the conversation, its
  system prompt and its warm cache.
- Hooks and in-process MCP servers route to the new client.
- An ask nobody answered is put to the new client again. The SDK skips a request
  it already has in flight, so an ask that is both redelivered and still in the
  pipe is asked once (read in `sdk.mjs`, `handleControlRequest`).
- A cut inside a streamed block loses and repeats nothing.
- 60 seconds with no client loses nothing.
- An in-process MCP call in flight at the cut is NEVER answered. So a detach
  waits until no control request is outstanding in either direction, except an
  ask the gate holds open.

## The converter's state: one carry, taken at the cut

Ruled out: SQLite written per message. A crashed shim closes its socket, which
ends the child, and the bytes it had read are gone, so durable state would buy no
crash recovery and would cost a write per stream delta.

Ruled out: detaching only at a turn boundary. That is the wait this removes.

Chosen: the state is copied once, at the instant of the cut, into one file.

## The cut

1. The transport stops handing the SDK new lines and hands it one BARRIER line of
   the shim's own. When the message loop reads the barrier, every line delivered
   before it has been handled.
2. At that instant the shim checks what cannot be carried (below). If anything
   stands, delivery resumes and the check runs again when something changes, up to
   the request's bound. Then the detach is refused, naming it.
3. If nothing stands, the state is copied in the same tick. The holder is told to
   detach, and the shim reads its socket to EOF. The bytes it never delivered go
   in the carry.
4. If the holder does not end the stream within its bound, the shim reconnects
   and goes on serving, and the detach is refused.

What cannot be carried is work whose other half is a promise inside the old
process: a start, stop, rollback, summary or query replacement in progress, a
keep-alive, a peer message the vendor has not queued, a model or effort change
waiting for the turn's end, a retry chain's timer, and any control request in
flight.

## The carry's shape

The carry is copied with Node's structured serialization, which keeps Maps, Sets,
bigints and shared references. Its type is expanded by the TypeScript compiler
when the shim is built, and the hash of that expansion is the shape. Equal shapes
mean the new build reads exactly what the old one wrote. Unequal shapes refuse
the detach, and the shim is replaced at freeness as today. Protobuf messages are
expanded too, so a change to a message the state holds also refuses.

## Consequences accepted

- A deploy that changes the carried state's shape, or moves the agent SDK,
  replaces shims at freeness for that one deploy.
- The system prompt is the child's, so a carried session keeps the prompt its
  child was started with until that child next ends.
- A stale holder never forces a replacement. It is picked up when its child ends.

## Landed changes

### DetachSession, DescribeCarry, and StartSession's `attach` source (2026-12-21)

- WHAT: `DetachSession` lets go of a running session and answers an opaque
  handle. `DescribeCarry` answers the state shape a build reads. `StartSession`
  gains the `attach` source and the `attach_failed` cause.
- WHY: replacing a stale shim must not wait for the session's work to end.
- The shape is asked of the fresh shim and handed to the old one, so the old
  shim refuses before anything is cut. Comparing at the attach would be too late:
  the old shim is gone by then.
- The two opaque values are typed echo tokens, because the daemon only relays them.
- A failed attach ends the child inside the shim before answering. Two vendor
  children on one conversation are then impossible. The shim then exits, since it
  may have taken part of the state, and the daemon resumes the session on another
  fresh shim. An attach refused because another shim holds the conversation's lock
  is the exception: it answers that, took nothing, and keeps serving.
- A shim that let go, or failed an attach, exits when the caller hangs up, so its
  answer is always read before the process is gone.
- A refusal that can pass (`busy`) is separate from one that cannot
  (`shape_differs`). The daemon asks a busy session again at the next edge of its
  work, and one of another shape only once the workspace is free.

### The daemon's side (2026-12-21)

- The relaunch still asks the unforced `KillSession` first. A free session is
  replaced as before, and only its `live` refusal leads to the carry.
- Only a stale build and a log at its ceiling carry. Every other reason exists to
  start a new vendor process.
- Verbs that need the shim wait from the detach until the session is served or
  known lost, so none is refused by a shim that is letting go.
- A `DetachSession` call that failed is read as a session let go, since only its
  answer may be lost. The old shim is hung up on, killed if it stays, and the
  session is resumed on another shim.
- Once the old shim let go, the steps run to their end though the daemon is
  leaving, each under its own bound.
- A session whose next start routes to another account root is not carried.
