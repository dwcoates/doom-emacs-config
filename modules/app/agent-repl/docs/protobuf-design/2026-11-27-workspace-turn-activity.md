# Workspace activity: what the last turn did, drawn in the parent's footer

The owner asked (2026-11-27) for an "activity" update for workspaces that is like the summary (`agentrepl.v1.SetWorkspaceSummary`) but at per-turn resolution: before ending a turn whose response warrants a full tree (never a short plain-prose reply), the workspace's agent gives one short sentence describing that turn through a new `agent-repld` API call, which sets the workspace's activity. A child's activity is drawn on its entry in its parent's expanded footer.

Design mode: autonomous.

## Assumptions

- The "expanded footer entry for the workspace's parent" is the child's row in the parent's ⇄ children panel (`frontend.v1.FooterChildRow`, resolved by `daemon/internal/resolve/footer/children.go` from the children tracker). Evidence tier: code. A closed child has no footer row (it is in the topbar summary's child menu instead), so the activity is drawn only for open children, which is where per-turn news matters.
- One short sentence is validated by the same rule the short summary's sentence check uses (`textline.OneSentence`, two to fifteen words), without the short summary's clause-mark rule: a turn's description is past-tense prose, not a title. Evidence tier: decision.
- The activity is durable like the summary, because the daemon rolls over on every landing and a parent's footer that lost every child's activity at each deploy would be blank most of the time. A /clear drops it, as it drops the summary. Evidence tier: decision.

## Iteration sequence

1. `agentrepl.v1.SetWorkspaceActivity`, request, success and refusals.
2. `agentrepl.v1.WorkspaceStatus.turn_activity`.
3. `frontend.v1.FooterChildRow.activity`.

## Landed changes

### 1. SetWorkspaceActivity

- WHAT: a new unary rpc in the agent API section, beside `SetWorkspaceSummary`, in `endpoint_set_workspace_activity.proto`. The request names the workspace and the activity; the success echoes the activity; the refusals are the usual workspace-addressing arms plus `invalid_activity` carrying the refused text and the reason.
- WHY: the owner wants the agent to state its last turn in one sentence through the agent API, as it states its task through the summary.
- Consequences: the CLI verb `agent-repld workspace activity WS -text S`, the daemon's request-logging server, the fake daemon used by ERT, and the refusal describer all gain the rpc. The daemon's summary keeper (`internal/wssummary`) keeps the activity too, so the activity rides the summary's restore-at-registration and drop-at-/clear paths instead of growing a parallel lifecycle.

### 2. WorkspaceStatus.turn_activity

- WHAT: `WorkspaceStatus.turn_activity` (19), an optional string.
- WHY: an agent reading a child's status (a parent coordinating its children) reads what its last turn did.
- Naming: `activity` alone would collide with the `standing`'s activity arm (`WorkspaceStatusActivity`), which is the daemon's reading of what the session is doing now. The field says `turn_activity` so the two are never confused; the comment says which is which.

### 3. FooterChildRow.activity

- WHAT: `FooterChildRow.activity` (8), an optional `FooterChildRowActivity` element message with the text, drawn beneath the row's columns (tags 5 to 7 are the child row's tokens, runtime and model columns, which landed first).
- WHY: the owner's placement.
- Layout:

```text
+-FooterChildRow---------------------------------------------------------+
| ⇄ [name] · [short summary] │ status │ tokens │ duration │ model │ ▸      |
|   [activity]                                                           |
+------------------------------------------------------------------------+
```

- Consequences: the children tracker carries each workspace's activity beside its summary and hands it on every open child; the webapp's children panel draws the element when set.

## Sweep

No declaration was obviated: every change is additive.

## Retired: FooterChildRow.activity (2026-12-01)

- WHAT: `frontend.v1.FooterChildRow.activity` (8) is retired (`reserved 8; reserved "activity";`) and `frontend.v1.FooterChildRowActivity` is removed. Not breaking: a retired field with `reserved` keeps `frontend.v1`.
- WHY: owner ruling, 2026-12-01. The activity line drawn as a separate full-width grey line under the child row read as detached and was mistaken for belonging to the wrong row. Each child row now shows only its name and short summary, and is one row tall.
- Consequences: nothing draws the activity. The children tracker no longer carries it, and the summary keeper no longer hands it to any view (its restore-at-registration draw and its /clear retraction are gone). The activity is still stored, still dropped at a /clear, and still answered by `agentrepl.v1.WorkspaceStatus.turn_activity`, which is where a parent reads what each child's last turn did.
