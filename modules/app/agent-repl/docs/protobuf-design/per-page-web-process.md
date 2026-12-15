# Per-page web process: the panel relay, the page document, the page process

Each workspace page becomes a web view of its own, in a WebKit web content
process of its own (plan: `plans/per-page-web-process-plan.md`). Three facts
the daemon and the webapp exchanged only inside the one webhost process now
cross process boundaries, so they need a contract: the sidebar's popups drawn
over the shown page, which pages' views stand, and which process each page
runs in.

Designed autonomously (no co-design was asked for).

## Assumptions

- ASSUMPTION: every workspace page and the sidebar attach their WatchPage
  streams to the same daemon (the one on the shared address), so the popup
  relay is daemon-local and never forwarded across a handover. Evidence tier:
  existing code (`server.EndPageStreams` ends every page stream at the
  successor's promotion, so a page reattaches only to the newest daemon).
- ASSUMPTION: the sidebar knows which workspace Emacs shows (it marks that row,
  `agent-repl-sidebar-view-mark-shown`), so it can address the shown page.
  Evidence tier: existing code.
- ASSUMPTION: WebKit reports a view's web content pid (`_webProcessIdentifier`
  on NS), which the zettel-emacs patch exposes as `xwidget-webkit-process-id`.
  Evidence tier: observed (the 2026-12-14 probe read it for four views).

## Iteration sequence

Transport is the existing Connect service and its WatchPage multiplex; then
the three increments, each landed as settled: the page document (the leaf the
held-page count reads), the page process (the leaf the stall beat reads), and
the popup relay.

## Landed changes

### 1. The page document on WatchPage

WHAT: `agentrepl.v1.WatchPageRequest` gains a `document` oneof holding the
existing `webhost` (field 2, unchanged on the wire) and a new `workspace_page`
(`WorkspacePageDocument`, naming the workspace).

WHY: the held-page count's truth was the webhost's census of its frames; with
no host frames, the truth is the page views that stand, and a page's own
stream is the one record that ends with its document.

CONSEQUENCES:
- `optional WebhostPage webhost` became a oneof member, which is
  wire-identical but changes the generated accessors: Go `WatchPageRequest{
  Webhost: ...}` becomes `Document: &WatchPageRequest_Webhost{...}`, and the
  webapp's `webhost` field becomes `document: {case: "webhost", ...}`
  (`webapp/src/host/document.ts`, `webapp/src/rpc/`).
- `daemon/internal/pageheld` compares Emacs's report with the page documents
  whose streams stand, on the daemon's own minute tick, instead of the host
  census's `frames` and `trigger`.

### 2. The page process on ReportPageState

WHAT: `ReportPageStateLoaded` and `ReportPageStateHeld` each gain
`optional PageWebProcess web_process`; `resourcemanager.v1.WebFootprint` gains
`repeated WebFootprintProcess process_footprints` (pid, bytes).

WHY: the stall beat named the largest web content process's footprint, which
said nothing once each page has a process of its own; it now names the beating
page's own process.

CONSEQUENCES:
- Riding the page-state report keeps the pid scoped exactly as the page is: to
  the workspace's host stream. A separate report with a pid-0 "gone" sentinel
  was proposed by `per-page-views` and rejected: absence is the `unloaded` /
  `not_held` arm, and a sentinel would be a second way to say it.
- Emacs sends a `held` restatement whenever a view's pid changes; that is
  counted as nothing, so a pid change never moves a load metric.
- The chrome webhost and sidebar views report no pid: their stall beats state
  the process footprint as unreported.

### 3. The sidebar popup relay

WHAT: `RelaySidebarPopup` (sidebar to the named workspace's page streams) and
`ReplyToSidebarPopup` (page to the sidebar named by an echoed
`SidebarPopupSidebar` token), with two WatchPage subscription arms,
`sidebar_popups` and `sidebar_popup_replies`; the shared shapes live in
`sidebar_popup_relay.proto`.

WHY: owner ruling 5.2.2 (2026-12-14): the shown page draws the sidebar's
panels, relayed sidebar to daemon to page, with no Emacs in the path.

CONSEQUENCES:
- `SidebarPopupShow.markup` is HTML, an accepted cost: it is the sidebar's live
  panel DOM (typed text, folds, a verb in flight), which only the sidebar
  holds; the daemon relays it unread. Modeling the panel instead would make
  every page subscribe the roster and re-implement each panel's live state.
- The free-text `why` of the old BroadcastChannel `dismiss` became a closed
  oneof (`press`, `blur`, `dismiss_key`).
- No page subscribed for the workspace is a domain answer (`no_page`), not an
  error: a held-back cold-gated page draws no panel.

### 4. The page processes on the Resource Manager's host answer

WHAT: `resourcemanager.v1.HostProcessesResponse` gains
`repeated HostPageProcess page_processes` (pid, workspace id).

WHY: the web-content sampler runs in the Resource Manager, which does not hold
the page-state reports; the daemon's host answer is already read once per
sample and already carries the processes only the daemon knows (its own pid,
its Emacs), so the page processes join it and every footprint record names
its page.

CONSEQUENCES:
- The workspace is a bare id string because `resourcemanager.v1` imports no
  core package (proto/AGENTS.md); `GroupFootprint.workspace` already spells it
  the same way.

### 5. The relay targets the shown page, and keeps each sidebar's standing popup

WHAT: `RelaySidebarPopupRequest.workspace` and
`WatchSidebarPopupsRequest.workspace` are retired (reserved);
`SidebarPopupToPage` gains `sidebar` (the envelope names its sidebar on every
change) and `SidebarPopupShow.sidebar` is retired. The two popup streams are
dedicated rpcs too (`WatchSidebarPopups`, `WatchSidebarPopupReplies`), each
also a page-stream arm, and the reply stream names its sidebar in its own
request.

WHY: increment 3 had the sidebar address the shown workspace's page. The
sidebar knows the shown workspace only by id (Emacs's `markShown`), so the
`WorkspaceRef` it sent would have carried an empty dir; and a popup open
across a switch reached the new page only if that page had subscribed before
the sidebar re-posted, a race. A page now holds its popup subscription
exactly while it is shown, and the daemon keeps each sidebar's standing popup
(its last show not yet hidden) and hands it to a page as it subscribes, under
one lock, so no order of the switch and the popup's changes loses the popup.

CORRECTION (kept visible): increment 3's "the sidebar names the page" and its
`no_page` reading ("a held-back page draws no panel") are superseded. Root
cause: the target was designed from what the sidebar was assumed to know
(a full workspace ref) without checking `markShown`'s argument.

CONSEQUENCES:
- Every page shown on one daemon draws every sidebar's popup: two Emacs
  instances on one daemon (only a test arrangement) would each draw the
  other's. Accepted; replies stay scoped by the sidebar token.
- The dedicated rpcs exist because every page-stream arm stands for a rpc
  serving the same body (`server.pageWatchFor`), which the webapp's direct
  test streams (`test/rpc/direct-page-streams.ts`) rely on.
