# Editor-scoped page reports

The daemon counts the pages Emacs's web views hold from two witnesses: Emacs's
own report of each workspace's page (`ReportPageState`), and each page
document's `WatchPage` stream. It compares the two every minute and records a
disagreement that stands (`daemon/internal/pageheld`). Both witnesses were
keyed by workspace alone, so any editor linked to the daemon could overwrite
another editor's report. At 2026-12-15 20:10:51Z a second Emacs, one built
without xwidgets, subscribed every workspace's host stream and restated
`not_held` for each. That erased the main Emacs's reports while that Emacs's
three page views still stood, and the daemon recorded `view_only`.

The owner ruled (2026-12-15) to keep both witnesses, because the comparison
found three real defects that day (`emacs_only` at 16:12Z, 18:05Z and 19:14Z),
and to tie them to the editor that holds the pages. An editor can then only
report on, or forget, pages it holds itself.

## Assumptions (autonomous design)

- **Objective.** No editor's report can change what the daemon records for
  another editor's pages, by construction.
- **What is built.** An identity each Emacs process mints for itself, carried
  on the three requests that scope page state: the host stream subscribe, the
  page report, and the page document's stream.
- **Frontend presence.** None drawn. The page document only relays the identity
  Emacs handed it in its URL, as it already relays `reload=<n>`.
- **Systems.** proto, daemon (`pageheld`, `server`), webapp (`rpc/context.ts`,
  `main.ts`), and Emacs (`frontend.el` page URL, `host.el` subscribe,
  `page-report.el`, `wire-host.el`).
- **Non-additive changes.** `pageheld.Table`'s mutating methods take the editor.
  The forgetting of Emacs's report moves from "the workspace's last host stream
  ended" to "this editor's last host stream of the workspace ended".

## Iteration sequence

One increment: the editor identity message and its three uses. It is additive
on the wire, so no stage beyond the shapes needed settling.

## Landed changes

### 1. `zettel.v1.EditorInstance` moves to its own file, and three requests name it

**What changed.** `zettel.v1.EditorInstance` already existed, declared in
`endpoint_watch_daemon.proto` for `WatchDaemonEmacs.instance`. It moves
unchanged to `editor_instance.proto`, a shared file, because four requests now
name it. `WatchHostWorkspaceRequest`, `ReportPageStateRequest` and
`WorkspacePageDocument` each gain an optional `editor` field of that type.

**Why reuse it.** It is the same fact: one Emacs process's identity, minted at
startup and stable across reconnects and hot reloads
(`zettel-workspace-editor-instance` in `lisp/rpc.el`). A second message for the same
identity would be a respelling. The first draft of this change declared a new
`EditorInstance` with an `id` field, and protoc refused it as a duplicate. That
is how the existing message was found.

**Why.** An editor's report has to be scoped to the editor that sent it, and the
page document has to name the same editor, so the daemon can compare the two
witnesses editor by editor. The daemon also has to know which editor's host
streams ended. Without that, an editor that exits while another stays linked
would leave its pages recorded as held.

**Why a typed message, not a string.** The identity is a join key across four
requests and two clients. Under the typed-identity rule a bare string would let
any field be mistaken for it.

**Why Emacs mints it.** Only Emacs knows which of its processes it is, and it
already mints this id for `WatchDaemon`. The
daemon cannot tell apart two unary calls from two editors on its own: they
share no connection, and the request id header is free-form text for logs.

**Why the identity is per editor process, not per page view.** The proposal put
to the owner was a per-view id. The design settled on the editor, because
Emacs holds at most one page per workspace (`zettel-workspace--webhost-pages` is
keyed by workspace id). So (editor, workspace) already names exactly one page
view's worth of state. A per-xwidget id would split one page across a
replacement view and the view it replaces (`zettel-workspace--webhost-incoming`),
which would be a new kind of disagreement with no defect behind it. The
property the owner approved still holds: an editor can only report on, or
forget, the pages it holds.

**Consequences.**

- `pageheld.Table` keys both witnesses by (editor, workspace). Its read API
  (`Snapshot`, `Reported`, `Processes`, `ProcessOf`) stays keyed by workspace,
  so the gauge, the sidebar's memory popup, the stall beat and the footprint
  records are unchanged. When two editors each hold one workspace's page,
  `ProcessOf` answers the process of the editor whose id sorts first. That case
  is legitimate but unusual.
- The server forgets an editor's report of a workspace when that editor's last
  `WatchHostWorkspace` stream of the workspace ends, and drops a report from an
  editor with no host stream of the workspace standing. The per-workspace
  participant count that rollout reads is untouched.
- UNSET `editor` is a client from a build before the field. The daemon keys it
  as the unnamed editor, so an old Emacs and its old page documents still match
  each other during a rolling deploy. Accepted cost: two old-build editors
  still share one key until both reload.
- The page URL gains `&editor=<id>`. On the deploy that lands this, every held
  page view's URL changes once, so Emacs re-points each held view once
  (`zettel-workspace--webhost-point`).
- A page document loaded before the deploy keeps its old URL, with no
  `&editor=`, until Emacs reloads it, so its view names the unnamed editor
  while Emacs reports the page under its own editor. The daemon therefore
  compares a view of the unnamed editor by workspace: any editor's report of
  the workspace accounts for it, and it accounts for any editor's report of
  the workspace. A view of a named editor is compared with that editor's
  report alone. Once every page has reloaded onto the editor-scoped URL, no
  unnamed view stands and the looser comparison is never reached.
