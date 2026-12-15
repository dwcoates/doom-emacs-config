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

- Each loaded workspace page is its own xwidget at the page's URL. The host's
  `Host` API (`ensure`, `show`, `remove`, `holdBack`, `reload`, lanes,
  the replacement swap on a handover, `retireAll`, `selection`, `editing`,
  `drawn`, `ids`, focus/quiet/log-level fan-out) moves into Emacs, which now
  owns the views as well as the desired state.
- A page view is attached hidden to the feed window the moment it is created
  (`xwidget-webkit-attach-hidden`), so every loaded page is live before its
  first switch. A workspace's slot buffer displays its own page's xwidget; a
  switch displays the target slot in the feed window.
- Emacs calls a page through `window.agentReplPage` (script evaluation into
  that page's view); a page reports through the script message channel. The
  facts Emacs reads back (drawn, selection, editing, highlight, pressed,
  overlay) are mirrored in Emacs from those messages.
- The webhost survives as the CHROME view: it draws the cold gate band in a
  window of its own in the composer's slot, and the load button in the feed
  window for a held-back page. It holds no page.
- Emacs reports each page view's process id to the daemon whenever it changes
  (a new view, a reload's new process, a removal).

### 3. Webapp (`webapp/src`)

- `host/embed.ts`: a page speaks to Emacs directly (script messages out,
  `window.agentReplPage` in) instead of to a parent window. `protocol.ts`'s
  messages keep their shapes; only the transport changes.
- The page census and the stall probe (`host/load-census.ts`,
  `host/stall-heartbeat.ts`) run in every page document, each reporting as its
  own process's document, so the stall beat keeps a window per page process.
- The sidebar's panels (`host/sidebar-popups.ts`) are drawn by the shown page
  from the daemon relay; the sidebar hands them to the daemon instead of a
  `BroadcastChannel`, and pointer enter/leave goes back the same way.
- `host/host.ts` shrinks to the chrome document (gate band, load button).
- An unshown page still pauses its animations and skips its body's rendering
  (`unshown-animations.ts`): a covered view renders at 60 fps otherwise.

### 4. Daemon and protos (`proto/`, `daemon/`)

- The panel relay: the sidebar's show/hide and the page's pointer replies, as
  new arms of the page and sidebar streams (shape per
  `create-or-update-protobufs`).
- The page process ids Emacs reports: `daemon/internal/webfootprint` names
  each sampled process's page, and `daemon/internal/stallbeat` keeps a window
  per page process and names its page and its own footprint (no longer the
  largest process's).
- `daemon/internal/pageheld` compares what Emacs holds with the page views
  that registered, now that no host frame census exists.

### 5. Docs

`AGENTS.md`, `docs/`, the headers of every file above, and the
`agent-repl-profile` skill's perf areas say one view per page.

## Measures to report

- Workspace switch latency (`switch` latencies, `agent-repl-metrics`) before
  and after: a tab switch stays in the low tens of ms.
- Web content footprints before and after: per process and summed
  (`agentrepl_process_footprint_bytes{process="webkit_webcontent"}`).
