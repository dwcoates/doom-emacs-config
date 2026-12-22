# Setting the workspace activity

- **ACTIVITY.** `workspace activity WS -text ACTIVITY` sets the one sentence
  saying what WS's last turn did (sends `agentrepl.v1.SetWorkspaceActivity`;
  WS is usually `here`). It is the summary at turn resolution.
  - Write one sentence of two to fifteen words, on one line, with no
    surrounding whitespace, saying what the turn just finished did, in the past
    tense: `Moved the footer's stall detail into its own row.`
  - WS's own footer draws it as its activity line while WS is idle,
    interrupted, merged or in the background. The parent's expanded footer
    shows each child row's name and short summary only. It is read through `workspace status WS`
    (below), so a parent reads what each child's last turn did there.
  - When to set it is the metaprompt's rule ("Workspace activity"): before
    ending every turn whose response is a TLDR tree, never for a short
    plain-prose reply.
  - An activity that is not one such sentence is refused `invalid_activity`
    with the reason: reword and retry.
  - It is durable across daemon restarts, and a /clear drops it. Nothing is
    owed while none stands.
  - `workspace status WS` answers it as `turnActivity` (unset while none
    stands). It is distinct from the status's `standing` activity arm, which is
    the daemon's reading of what the session is doing now.
