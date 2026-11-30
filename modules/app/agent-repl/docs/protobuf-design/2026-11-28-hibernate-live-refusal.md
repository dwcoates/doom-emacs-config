# Hibernate refuses over live work

The idle sweep asks the shim `Hibernate`, then stands an acked shim down with
an unforced `KillSession`. The shim's ack looked only at the turn in flight
and parked keep-alives. Its `KillSession` refusal also counts live detached
items and vendor work the vendor still owes. So on 2026-11-28T01:39:15Z, in
`link-wrap-indent-fix`, the shim acked `Hibernate` over a live shell and then
refused the `KillSession` sent right after it. The daemon's
`Fleet.KillSession` then stopped the process anyway. The fix makes the ack
the same judgement as the refusal, and makes the daemon honor an unforced
`live` refusal.

## Assumptions (autonomous design)

- Objective: an acked `Hibernate` is one that an unforced `KillSession` sent
  right after it would end.
- Systems: the shim (producer) and the daemon's drain sweep (consumer). No
  frontend is involved.
- Non-additive changes: none. The change adds one arm to `shim.v1.HibernateError`.

## Iteration sequence

There is one increment, the `HibernateError.kind` oneof.

## Landed changes

### `shim.v1.HibernateError.live` (field 4, `conversation.v1.SessionLive`)

- **What:** a third refusal arm, which carries the same `conversation.v1.SessionLive` that
  `shim.v1.KillSessionFailure.live` carries.
- **Why:** the two verbs must give one answer. The arm says what is live, so a
  refusal that the daemon's own records read as free shows which item the
  shim and the daemon disagree on. That disagreement is what happened in production:
  the sidecar had already concluded the shell as LOST, but the shim still held
  it live.
- **Why not reuse `turn_in_flight`:** its name and doc say a turn is in
  flight. Overloading it with detached work would make the name a false
  premise for every reader.
- **Consequences:**
  - The shim's `engine/session.ts` `standDownBlockers()` is now the one judgement
    behind both `hibernate()` and `killSession()`.
  - `drain` `sweep.go` defers a park on the `live` arm at DEBUG, the same as it
    does on `turn_in_flight`.
  - `hibernateRefusal()` names the arm `live`.
  - The integration fake shim (`daemon/integration/fakeshim/server.go`) still
    answers only `turn_in_flight`, which stays valid.

Obviated-declaration sweep: nothing is obviated. The change only adds an arm.
