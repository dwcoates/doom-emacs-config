# The footer's activity cell shows one source per status: design record

The footer's activity cell used to rank three tiers of lines: a standing line,
an event drawn for a few seconds, and the account's usage beneath both. In
practice it showed canned text about the daemon's own workings, changed too
often to read, and drew raw error text the user could do nothing with. The
owner settled a replacement over several turns and asked for all of it to be
built at once (2026-12-22). It supersedes `footer-activity-tiers.md`.

Designed autonomously, per the skill's default mode. Each ruling below is
marked with who made it, so the owner can reverse any of the agent's.

## Core principles

- Each status shows exactly one source, and the contract makes any other line
  unrepresentable. Nothing is ranked inside a status.
- Nothing flashes through the cell. An event is in the daemon's log.
- No raw error text, exit code or process output is on the wire. A fault says
  one fixed plain English cause.
- Whatever left the cell is still logged, with the same content, so an agent
  remediating a defect loses nothing.

## Assumptions

- The page is served by the daemon it talks to, so no older page decodes these
  frames. Retired fields need reserving, not keeping.
- `agentrepl.v1.WatchDaemon` already tells every page about a restart and a
  scheduled restart, so the restart line needs no field here.
- The workspace's activity sentence is already stored per workspace by the
  daemon and dropped when the conversation is cleared.

## Rulings

Owner, 2026-12-22:

1. Idle, interrupted, merged and background show the workspace's activity
   sentence, or the account's usage when there is none.
2. Working, permission and question show the account's usage. A response that
   has stalled shows the vendor's silence under working.
3. Waiting shows the wakeup countdown and its reason. The cold gate's token
   cost is not drawn.
4. Merging, updating and finishing show the current step or what blocks it.
5. Fault statuses show one fixed plain English cause.
6. The daemon's restart is a line in this cell, over any status, until the
   restart is over. The yellow banner at the top of the feed is removed.
7. An editor notice covers everything for five seconds, and only a refusal, a
   rejection or a failure is one.

Agent:

8. A deploy's progress is a field of the strip, not of any status, because a
   deploy moves under every status. It is drawn over the status's own line and
   beneath the restart line, since it is the first half of the same event.
9. The compaction's progress is a field of the whole view, not of the cell. The
   cold gate's card has always read it off this stream while its answer is
   carried out; the footer itself no longer draws it.
10. The tokens panel carries the account's usage itself. It used to read it out
    of the strip's cell, which no longer always holds it.
11. Starting, loading, the response update and the cold gate's waiting step
    have no line of their own, so they show the account's usage.
12. The retry line keeps its attempt count and countdown and loses the vendor's
    own words for the failure. The same holds for a failed rebase command.
13. The `turn_failed` status is no longer emitted and stays as it was, apart
    from its cell's type. Retiring it is not this change's business.
14. Every changed cell takes a new field number and reserves the old one, since
    the old number held a message of another shape.
15. "Enduring usage" is renamed to "usage": with the tiers gone the old word
    names nothing.

## Iteration sequence

Shared messages (the sentence, the usage, the cause), then each status's cell,
then the strip's deploy, then the view's compaction progress and the tokens
panel's usage, then the sweep for messages nothing refers to any more.

## Obviated and removed

Every per-status standing-line message, the whole event tier with its expiry
and its window, the push notification, the authentication prompt and the
blocked-on-user line (neither ever had a producer), the dead query line, the
cold gate's cost, and the per-family fault lines the one cause replaces.

## Consequences

- The daemon composes no line that expires, and the page runs no expiry timer
  but the editor notice's own.
- The daemon's warning and error log records no longer feed the footer, so the
  logger's tee that existed only for that is removed.
- The five second window is the page's own number now.
