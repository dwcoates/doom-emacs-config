# Selection rollback

A selection the daemon publishes that Emacs cannot show must not stand: the
sidebar highlighted a workspace Emacs was not showing, and a verb then acted on
the wrong workspace. Emacs needs a way to put the daemon's selection back on
the workspace it shows, without undoing a newer switch.

Assumptions (autonomous design): the objective is the one in
`docs/developer/selection-single-owner.md`; the systems are the daemon and the
Emacs lisp client; the change is purely additive; there is no frontend
component change.

## Landed changes

### `agentrepl.v1.SelectWorkspaceRequest.rollback`

- WHAT: an optional `agentrepl.v1.SelectionRollback` on the select request,
  naming the unshown workspace and a typed cause
  (`agentrepl.v1.SelectionRollbackCause`: no perspective, or the switch
  signalled with its error text).
- WHY: the rollback must be conditional on the unshown workspace still being
  current, or it races a newer switch; the daemon already has that conditional
  select internally (the hide landing's `from`), so the wire only needs to
  name the workspace the condition is on.
- Consequences: the request's `workspace` stays the target, so a daemon from
  before the field selects it unconditionally, which still lands the selection
  where Emacs is (accepted: across a handover the condition is lost for that
  one select). A rollback keeps the selection history. The response is
  unchanged: whether the condition held is the daemon's to log, and the roster
  is the authority Emacs follows either way.
- Why the alternative of a separate rpc lost: a rollback IS a select (same
  lock, same publish, same in-flight queue in Emacs); a second rpc would be a
  second selection path.
- Sweep: nothing obviated.
