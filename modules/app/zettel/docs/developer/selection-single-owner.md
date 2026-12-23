# One owner of the selected workspace

Emacs and the daemon must never disagree about which workspace the user is on
once a switch has settled: the sidebar's highlight, the frame Emacs shows, and
the workspace every "current workspace" verb acts on are one workspace.

## The owner

- The daemon's selection install (`moveSelection`, published as the roster's
  `current`) is the one selection. Emacs carries a selection out; it never
  keeps a current workspace of its own that a settled switch can leave
  different.
- Every switch, whoever starts it (a key, a picker, a sidebar row, an agent, a
  hide or fold landing), ends as a `SelectWorkspace` and reaches the frame
  through one function, `zettel-workspace-roster-move-frame`.

## A selection Emacs cannot show is rolled back

- Chosen: roll back, not "publish only once shown".
- Every move of the frame onto a selected workspace has exactly two outcomes,
  decided at the one move site: the frame shows it, or Emacs sends
  `zettel.v1.SelectWorkspaceRequest` for the workspace it still shows with
  `zettel.v1.SelectWorkspaceRequest.rollback` naming the one it could not
  show. There is no third outcome, so no settled state has the highlight on a
  workspace Emacs is not showing. That is what makes the disagreement
  impossible rather than unlikely: it does not rest on the failure being rare.
- The rollback is conditional in the daemon: it applies only while the unshown
  workspace is still current, under the selection lock, so it can never undo a
  newer switch. It keeps the selection history, since it is not a choice.
- The failure is logged once, at ERROR, in Emacs, with both workspaces' names
  and ids (`elisp.roster.selection-rolled-back`). The daemon records the
  rollback's receipt at INFO with both ids. Roster pushes that still name the
  unshown workspace while the rollback is pending are deferred behind it, so
  they log nothing new.
- Why not "publish only once shown": the roster's `current` is how Emacs learns
  what to show for every selection it did not originate (an agent's select, a
  landing, a workspace whose tab opens only because it is selected). Holding
  the publish back would need a second selection field (requested versus
  shown) on the roster, and every reader of the selection (highlight,
  visibility edges, feed tail, cache lapses) choosing between two selections,
  which is the two-owner state this design removes.
- The rollback is not a fallback: the failure stays loud, nothing is
  re-created, and the selection is put where the user really is.

## One switch entry point in Emacs

- `zettel-workspace-host-request-switch` is the one entry point for every switch
  command. It takes a workspace name or a `workspace.v1.WorkspaceRef`, held tab
  or not, and records one `elisp.host.switch-requested` line carrying
  `held=`. The separate by-ref entry point and its
  `elisp.host.switch-requested-unheld` record are gone.

## The order cycle and walk commands step through

- Not decided here. The recency walk's order belongs to
  `zettel-workspace--recency-ring` and the tab cycle's to the sidebar's drawn rows;
  both reach the daemon through the one entry point above.

## A perspective kill behind the daemon's back is refused

- A tab's perspective is ended only by Zettel's own teardown
  (`zettel-workspace--ws-persp-kill`). Any other kill of a roster-owned workspace's
  perspective (Doom's `+workspace/kill`, `+workspace/kill-session`,
  `persp-kill`, persp-mode's autokill) is refused at persp-mode's kill hook
  with a message naming `SPC j d` (finish) and `SPC j x` (kill the session).
  The refusal is chosen over routing the kill into a finish or kill-session
  question: the lifecycle verbs stay the daemon's, and Emacs does not invent a
  lifecycle decision from a persp key.
- A perspective that is nonetheless missing for a workspace the roster holds a
  tab for is a violated invariant. It is reported at ERROR at the move site and
  the selection is rolled back; the perspective is never silently re-created.
  The roster push that carried the selection still applies whole: the move's
  failure is handled at the move, so one bad row never drops a push.

## Verbs act on the one selection

- Every verb in `verbs.el` that acts on "the current workspace" resolves it
  through `zettel-workspace-roster-selection`: the roster's selection, required to
  be the workspace the frame shows. While a switch is still settling (the two
  differ) the verb is refused with a message, so a verb can never act on a
  workspace other than the one highlighted. A read that only defaults
  something to where the user is (a create's repository) takes the settled
  selection or nothing (`zettel-workspace-roster-selected-workspace`).
- With no daemon roster naming a selection, a verb asks the user to pick a
  workspace rather than guessing one.
