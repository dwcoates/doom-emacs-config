# UpdateMergeQueue answers the roster revision that carries its action

Reordering the merge queue in the sidebar showed the new place numbers only once the daemon had answered and pushed a roster. The new order and its numbers must stand from the instant of the drop.

Designed autonomously (no co-design was asked for).

## Assumptions

- Objective: a dropped merge's new place shows at once and is never replaced by the old one.
- Systems: the daemon (server), the webapp's sidebar, and the editor's codec, whose decoder refuses a field it does not know.
- The change is additive: no field or arm is changed or removed.

## Landed changes

### agentrepl.v1.UpdateMergeQueueSuccess.roster_revision

- WHAT: the success, empty until now, names the revision of a roster that carries the action, with the meaning `agentrepl.v1.ArrangeSidebarSuccess.roster_revision` already has.
- WHY: the answer and the roster push travel on separate streams. With no revision to wait for, the page let its drawing go with the answer, so a page whose push had not arrived drew the old order again.
- EVERY ACTION ANSWERS IT, not only the moves: the daemon has one success for the rpc, and each action republishes the queue before it returns.
- EVIDENCE: in the logs of 2026-12-22 one drop was drawn 893ms later, though the daemon told its roster the new order after 163ms.
- CONSEQUENCE: the page numbers the moved rows itself at the drop. The daemon stays the authority, since letting the hold go redraws the queue from the wire.
- The feed's merge queue tab draws no place numbers and is not drawn from the roster, so it does not read the revision.

## Vetting

Nothing rests on an unverified assumption about an outside system, so there is no vetting register.
