# Each workspace page in its own web content process

Owner ruling, 2026-12-14. Branch `per-page-web-process`. This file is the
contract the pieces build against; each piece updates it when its shape
settles, and it is removed when the work lands (the code and its headers
then carry the account).

## Why

Every workspace page is an iframe of the one webhost (`webapp/src/host/host.ts`),
so every page shares one WebKit web content process and its main thread. On
2026-12-04 that process held 1.2 GB with ONE page loaded after ~1400 page loads
in four days (`footprint`: 805 MB WebKit malloc, 615-762 MB graphics, most of
both swapped out), above WebKit's conservative memory-pressure line (~1 GB),
so its 30 s relief stalled the shared main thread on every beat
(`daemon.webprocess.stall_beat`, site e14e6f2cec43). With each page in its own
web view, a page's memory ends with its process when the page unloads, so the
shared process can no longer accumulate from page churn. (The per-load
retention itself is a sibling workspace's fix, not this one.)

## What WebKit guarantees (measured 2026-12-14, macOS 26.2 system WebKit)

A standalone `WKWebView` probe (four views in one `NSWindow`):

| view | process | `visibilityState` | rAF/s | 100 ms timer ticks/s |
|---|---|---|---|---|
| shown | own pid | visible | 60 | 10 |
| covered by another view in the window | own pid | visible | 60 | 10 |
| in the window, frame at 10000,10000 | own pid | visible | 60 | 10 |
| in no window | own pid | hidden | 0 | 1 (suspended) |

An empty web content process is 9-11 MB of footprint.

So: one web view per page gives each page its own process, and a page view
stays live (no 0.7-2.6 s wake on switch, the reason the host was built on
2026-10-12) exactly while its view is attached to the frame's window. Emacs's
NS xwidgets already keep a view that was drawn once attached and hidden at
10000,10000 (`nsxwidget_hide_view`), but a page loaded and never drawn has no
view in any window, so it is frozen. WebKit Site Isolation is not shipping and
keys on site (every page is a `localhost`/`127.0.0.1` site), so it is not used.

## Owner rulings

- 5.1: zettel-emacs (`~/src/zettel-emacs`, branch `zettel-30.2`) may be patched
  for the primitives below, with the pin in `requirements.json` moved.
- 5.2.2: the sidebar's hover panels and verb menus are drawn by the shown page
  itself, relayed sidebar -> daemon -> page (a few ms, no Emacs in the path).
- The cold gate's compact submenu grows the gate band's own Emacs window, so
  the feed shrinks while it is open instead of being covered.
- Higher total WebKit memory with many pages loaded is accepted.

## Pieces

### 1. zettel-emacs primitives (`~/src/zettel-emacs`, NS and GTK)

- `(xwidget-webkit-attach-hidden XWIDGET WINDOW)`: give XWIDGET a view in
  WINDOW's frame, bound to WINDOW, hidden (NS: a subview of the frame's view at
  10000,10000; GTK: the equivalent that keeps WebKitGTK treating it visible),
  so the engine runs it as visible before it is ever drawn. A later redisplay
  of XWIDGET in WINDOW reuses that view. Signals an error when XWIDGET is shown
  in another window.
- A script message channel: a page's
  `window.webkit.messageHandlers.agentRepl.postMessage(string)` reaches Emacs
  as an `xwidget-event` of kind `script-message` carrying XWIDGET and the
  string, through the usual `xwidget-webkit-callback` dispatch.
- `(xwidget-webkit-process-id XWIDGET)`: the pid of XWIDGET's web content
  process (NS: `_webProcessIdentifier`; GTK: the web process's pid), nil
  before it has one.
- Each xwidget keeps its own `WKWebViewConfiguration` (so its own process); no
  view is created with a related web view.
- `(featurep 'xwidget-agent-repl-pages)` names the build that has all of it;
  agent-repl's doctor and its startup refuse loudly without it.

### 2. Emacs (`lisp/webhost.el`, `lisp/frontend.el`, `lisp/page-unload.el`, ...)

Built on branch `per-page-views`.

- Each loaded workspace page is its own xwidget at the page's URL, in a
  hidden buffer of its own (`agent-repl--webhost-views`). Emacs owns the
  views as well as the desired state: ensure, show, remove, hold-back,
  reload in place, the handover replacement swap (a shown, drawn page
  stays until its replacement draws, bounded at 30 s), and the webapp
  reload (the shown and mid-adopt pages reload in their views; every
  other page's view ends and the page stays held, deferred, until shown).
- Lanes are gone: they paced page boots on the one shared main thread,
  and each page now has a main thread of its own.
- A page view is attached hidden to the frame's window the moment it is
  created (`xwidget-webkit-attach-hidden`, behind the boundary wrapper
  `agent-repl--frontend-attach-hidden`), and again on every window change
  that left it in no window (`window-configuration-change-hook`). The
  startup's placeholder view that kept the host on screen is gone.
- A workspace's slot buffer displays its page's xwidget once the page has
  drawn (bounded at 10 s, then shown as it is at WARN), and the webhost's
  chrome view until then, so a page still booting never flashes WebKit's
  white sheet.
- Emacs calls a page through `window.agentReplPage.post(MESSAGE)`, queued
  on `window.__agentReplPagePending` until the page connects; a page
  reports through the `script-message` xwidget event. Emacs mirrors drawn,
  selection, held highlight and editing; the copy keys read that mirror
  directly (`agent-repl-webhost-selection`), with no script round trip.
- The webhost survives as the CHROME view, displayed in a workspace's view
  window only while that workspace has no loaded page: it draws the load
  button and the cold gate at its bottom, as the host did. A LOADED page
  docks its own gate (`webapp/src/feed/gate-dock.ts`, at least the slot
  Emacs tells, `gateDock`), under its feed, so the gate's compact submenu
  shrinks the feed rather than covering it (owner ruling). Emacs's window
  layout is unchanged: while a gate stands the input window hides and the
  view window takes its slot. (One xwidget is shown in one window at a
  time, so the plan's gate band in a window of its own beside a load
  button in the feed window could not both stand.)
- Emacs reports each page view's pid on the page report it already sends
  (`agentrepl.v1.ReportPageStateLoaded.web_process`,
  `agentrepl.v1.ReportPageStateHeld.web_process`): a load names it when the
  view has one, and each new pid (a view's first process, a reload's or a
  crash relaunch's) is restated held.
- Startup refuses an Emacs without `xwidget-agent-repl-pages` at once
  (a warning and an ERROR at load, `agent-repl--frontend-check-page-views`),
  every gui open refuses it, and `doom doctor` reports it.

### 3. Webapp (`webapp/src`)

- `host/embed.ts`: a page speaks to Emacs directly (script messages out,
  `window.agentReplPage.post` in). `protocol.ts` keeps its message shapes;
  it drops the messages that fed the host's frames and popup layer
  (`restyleTurn`, `restyled`, `restyleGranted`, `pressed`, `dismissKey`,
  `bubbleOverlay`) and gains `gateDock` and `sidebarOffset`
  (`host/sidebar-offset.ts`, which the relayed panels place by).
- Restyle turns are gone: a hidden page keeps the feed text scale until
  it is shown.
- `host/host.ts` is the chrome view: the shown workspace, held-back pages,
  gate slots, its own daemon, log level, quiet and focus; it posts its
  presses (which Emacs relays to every page as `webhostPressed`) and its
  selection to Emacs.
- `presence.ts` reads "embedded" as running in an Emacs web view.
- The stall probe (`stall-probe.ts`) runs in every document: each workspace
  page records its own process's stalls as `page.stall` on its workspace's
  log (`page-stall-probe.ts`), beside its `page.census`; the webhost documents
  keep `webhost.census` and `webhost.stall`, with no frames. A workspace
  page's WatchPage states `workspace_page` (`rpc/context.ts`). SETTLED.
- The sidebar's panels (`host/sidebar-popups.ts`) are drawn by the shown page
  from the daemon relay (`host/sidebar-popup-relay.ts`): the page holds its
  `sidebar_popups` stream only while it is shown, the sidebar relays every
  change under its own token, and the daemon keeps each sidebar's standing
  popup and hands it to a page as it subscribes, so a popup open across a
  switch reaches the page switched to. The layer's CSS is in `styles.css`.
  SETTLED.
- An unshown page still pauses its animations and skips its body's
  rendering (`unshown-animations.ts`), driven by its own presence.

### 4. Daemon and protos (`proto/`, `daemon/`)

- The panel relay: `RelaySidebarPopup`, `ReplyToSidebarPopup`, and the
  `WatchSidebarPopups` / `WatchSidebarPopupReplies` streams, each also a
  WatchPage arm (`daemon/internal/popuprelay`). SETTLED; the record is
  `docs/protobuf-design/per-page-web-process.md`.
- The page process ids ride `ReportPageState` (`loaded` and `held` carry
  `web_process`), held by `daemon/internal/pageheld` and answered to the
  Resource Manager on `HostProcesses` (`page_processes`):
  `daemon/internal/webfootprint` names each sampled process's page, and
  `daemon/internal/stallbeat` keeps a window per document and names its own
  process's footprint. SETTLED.
- `daemon/internal/pageheld` compares what Emacs holds with the workspace page
  views whose WatchPage stream stands, on its own minute tick
  (`daemon.pageheld.views`). SETTLED.

### 5. Docs

`AGENTS.md`, `docs/`, the headers of every file above, and the
`agent-repl-profile` skill's perf areas say one view per page.

## Measures to report

- Workspace switch latency (`switch` latencies, `agent-repl-metrics`) before
  and after: a tab switch stays in the low tens of ms.
- Web content footprints before and after: per process and summed
  (`agentrepl_process_footprint_bytes{process="webkit_webcontent"}`).
