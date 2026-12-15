---
name: agent-repl-profile
description: Profile a live agent-repl across every runtime at once — CPU and memory of the daemon, store, sidecar, every shim, Emacs and the webapp's pages and WebKit processes — and rank the user-visible latencies (workspace open, switch, first switch to a never-shown workspace, page load, prompt echo) against how perceptible each is; run the startup assessment; and keep the living list of perf-sensitive areas. Use when the user asks why agent-repl is slow, hot, heavy on memory or battery, wants a profile or a perf assessment, cares about how fast something feels, or invokes /agent-repl-profile.
argument-hint: "<start [--log-level LEVEL]|stop|status|report [--startup RFC3339] [--level LEVEL]|startup-assessment|switch-bench|list> or a plain-English request"
lineage_root: user.dodge.skills.agent-repl-profile
---

# Profile agent-repl

## What This Skill Does

One profiling session covers every runtime, and lands in one directory:
`~/.cache/agent-repl/profiles/<session>/` (`AGENT_REPL_PROFILE_ROOT`
overrides the root). `bin/agent-repl-profile.sh` opens and closes sessions and
reports on them; each runtime profiles itself without a restart.

| Runtime | How it is reached | What it writes |
|---|---|---|
| daemon | SIGWINCH, to the pid in `armed/daemon-<pid>` | `daemon-<pid>.cpu.pprof`, `.heap.pprof` |
| store | SIGWINCH, `armed/store-<pid>` | `store-<pid>.cpu.pprof`, `.heap.pprof` |
| sidecar | SIGWINCH, `armed/sidecar-<pid>` | `sidecar-<pid>.cpu.pprof`, `.heap.pprof` |
| every shim | SIGWINCH, `armed/shim-<pid>` | `shim-<pid>.cpuprofile` (Chrome DevTools), `.heapprofile` |
| Emacs | `emacsclient --eval (agent-repl-profiling-reconcile)`, and the collector's `sample` of its main thread | `emacs-<pid>.mem.elprof` (`M-x profiler-find-profile`), `.mem.txt` (reversed call tree); `emacs-<pid>.cpu.sample` (C frames: garbage collection, redisplay, process output, byte-code; no Lisp function names) |
| webapp pages | injected by Emacs's reconcile through the webview read channel | `webapp-<workspace>.lag.json` (main-thread stalls) |
| every process | the collector's sampler | `samples.jsonl` (CPU-seconds and RSS every 2s, WebKit included) |

A session opened with `--log-level debug` (or `warn`, `error`) also raises
every runtime above to that level for the session: the session's `log-level`
file is read with `active`, the Go runtimes and every shim open a log level
window live, and Emacs opens its own and tells the webhost, which tells every
page (`logLevel`, replayed to a page that says hello later). The window is
`proto/vocab/log-level-window.json`'s: at most five minutes, ended by the stop
or by itself, whichever comes first. Each runtime records the window opening
and closing (`*.profiling.level_opened` / `level_closed`,
`webapp.log.level-window`).

The contract every runtime answers identically is
`proto/vocab/profile-session.json`: the root, the `active` file naming the open
session, the `armed/` markers, the signal, and the 30-minute window after
which every runtime stops by itself.

## Arguments

| Argument | Behaviour |
|---|---|
| `start` | Open a session: `bin/agent-repl-profile.sh start [--interval S] [--log-level debug\|warn\|error]`. |
| `stop` | Close it; every runtime writes its profiles: `bin/agent-repl-profile.sh stop`. |
| `status` | The open session, armed runtimes, stale markers: `bin/agent-repl-profile.sh status`. |
| `report [SESSION] [--startup RFC3339] [--level LEVEL]` | Summarize a session (newest by default) into `<session>/summary.md`, from its logs at `--level` up (info by default), kept beside it in `logs.jsonl`. |
| `startup-assessment` | The startup procedure below. LEAD SESSION ONLY. |
| `switch-bench` | The switch bench below: a slow switch tour and a fast one, at debug, measured phase by phase in one run. LEAD SESSION ONLY, and only with the owner's agreement to that run. |
| `list` | Read or update the perf-sensitive areas below. |

## Steps

1. Prepare.
  - a. Hold merge-queue rollouts for the whole session (`/agent-repl-merge-queue hold-rollouts`, released with `/agent-repl-merge-queue release-rollouts`; being added on a separate branch). A landing would roll out a new build mid-session and replace the processes being profiled.
  - b. Profile at `info` unless the diagnosis needs the debug records themselves. The latency table reads INFO edges only, so a latency that seems to need debug is a finding: find out why the INFO record is missing and fix the logging. Open the session with `--log-level debug` when the records around the edges are the evidence (the switch bench does), and read its report with `--level debug`.
  - c. Check `bin/agent-repl-profile.sh status`. Every runtime you expect should be `armed`. A missing one predates profiling or is not running; a `stale` one is a process that died without removing its marker.

2. Profile.
  - a. `bin/agent-repl-profile.sh start`. Every line of its output says what each runtime did (`signaled`, `skipped ... and why`, `emacs: started <session> pages=N`).
  - b. Have the user do the interaction being measured, or reproduce it. Keep a session to the interaction; minutes, not hours.
  - c. `bin/agent-repl-profile.sh stop`, then give the runtimes a second to write their profiles.
  - d. NEVER LEAVE A SESSION OPEN. A profile costs CPU on a battery. Every runtime stops by itself after 30 minutes, but that is a backstop for a dead collector, not a way to end a session.
  - e. A shim that exits mid-session writes no profile. Close the session before standing a shim down.

3. Read the results: `bin/agent-repl-profile.sh report`.
  - a. **Processes** ranks every process by CPU-seconds with its average and peak RSS, and sums per runtime. This is the battery view. WebKit processes are every app's (`webkit:*`); close Safari for a clean reading.
  - b. **Hottest frames** per runtime: `go tool pprof -top` for the Go runtimes (`go tool pprof -http=: <file>` to explore), self samples and self bytes for the shim (load `.cpuprofile` into Chrome DevTools for a flame chart), Emacs's `sample` leaf frames and its memory reversed call tree, and each page's main-thread stalls.
  - c. **User-visible latency** pairs real INFO log edges per interaction, ranked by how far its p90 is over the budget a user perceives:

    | Interaction | Start edge | End edge | Budget |
    |---|---|---|---|
    | prompt echo | `elisp.input.submit` | webapp `feed.draw-user-prompt` | 100ms |
    | switch to a shown workspace | `elisp.host.editor-switch` | webapp `page.shown-frame`, after `elisp.panels.webview-on-switch` (view `new`) | 100ms |
    | first switch to a never-shown workspace | `elisp.host.editor-switch` | the latest of `elisp.panels.webview-on-switch` (view `first`), webapp `feed.page-placed` and webapp `feed.page-painted` (the frame that painted the rows; builds before it end at the placement) | 100ms |
    | page boot to first feed paint | webapp `main.boot` | webapp `feed.page-placed`, same connection | 300ms |
    | workspace open | `elisp.roster.tab-open` | daemon `daemon.workspace.bring_up` "the session is up" | 300ms |
    | prompt to first response text | `elisp.input.submit` | webapp `feed.draw-text-block` / `feed.draw-response` | 1s (vendor-bound) |

    A short latency on an interaction the user is waiting on matters more than a long one in the background: rank by the ratio, never by raw milliseconds. An interaction the session did not exercise is named as such.
  - d. **Switch to a shown workspace, by phase** splits each such switch at its edges, so a slow switch names its owner:

    | Phase | Ends at |
    |---|---|
    | Emacs, from the key to the page's own view told it is shown (its redisplay, hooks and switch pass) | `elisp.webhost.show`, recorded at the call |
    | the page's view, to the page taking its presence | webapp `page.switched-to` |
    | the page, to its first shown frame | webapp `page.shown-frame` |

    The pass tells the page's view before it records `elisp.panels.switch-activation-won` (whose `waited-ms` is the wait before the pass), and `elisp.panels.webview-on-switch` is recorded on the idle turn after the redisplay, so neither ends a phase.
  - d2. **Switch to a page that is not loaded, by phase** splits each switch whose page was loaded for it (`elisp.panels.webview-on-switch` view `first`, preceded by `elisp.page-unload.loaded` reason `shown`). Its phases between the page's view and the page's first JS come from the browser's own timings, which the page records once at boot (`page.boot-timing`, webapp `src/boot-timing.ts`; its offsets are milliseconds since the page's time origin, which is epoch milliseconds, so the report converts each to the same clock as every other record):

    | Phase | Ends at |
    |---|---|
    | Emacs, from the key to the page's view told to show the page | `elisp.webhost.show` |
    | the page's view, to the page's document request starting | `page.boot-timing` `fetch_start_ms` |
    | the document fetched, to its response end | `page.boot-timing` `response_end_ms` |
    | the page's scripts and styles fetched | `page.boot-timing` `last_resource_end_ms` |
    | the scripts parsed and run, to the page joining Emacs | webapp `page.host-joined` |
    | the page's boot, to `main.boot` | webapp `main.boot` |
    | `main.boot`, to the feed's first page asked for | webapp `feed.open-asked` |
    | the daemon's opening read and the page placed | webapp `feed.page-placed` |
    | the placed page, to the frame that paints its rows | webapp `feed.page-painted` |

    The daemon's share of the opening read is its own record (`daemon.feed.opening_reads`: `read_ms`, `replay_ms`). The sidebar's share of a click is `webapp sidebar.row.select` to `daemon.workspace.select` and `webapp sidebar.selection-painted`.
  - e. **JS heap of a web content process**: what each page holds in the JS heap is read from a heap snapshot in Safari's Web Inspector, which the pinned Emacs allows on every web view (the `emacs` requirement).
    - i. Turn on Safari → Settings → Advanced → "Show features for web developers" once. The user does this; it is Safari's own setting.
    - ii. Open Safari's Develop menu → the Mac's name. Under its Emacs heading is one target per loaded workspace page (each its own web view and web content process), the chrome webhost (`?host=1`, the gate and load button for a page not loaded) and the sidebar (`?sidebar=1`).
    - iii. Pick the target, then Timelines → JavaScript Allocations → the camera button. Each snapshot is a full garbage collection of that one page's process, so it blocks that page for as long as WebKit's memory-pressure relief does.
    - iv. Read the snapshot by Object Graph or by class, compare two snapshots for growth, and export it (`.json`) into the profiling session's directory.
  - f. Write what the session found into the perf-sensitive list (step 6).

4. Startup assessment (`startup-assessment`). LEAD SESSION ONLY: a subagent never launches, quits or drives Emacs.
  - a. Hold rollouts (step 1a). Note the instant, then quit and launch the real Emacs.app the user uses, the way they launch it.
  - b. Let every workspace load; do not touch anything.
  - c. Switch through every workspace in turn, once each (each is a first switch), then once more each (repeat switches).
  - d. `bin/agent-repl-profile.sh report --startup <the launch instant, RFC3339>`: it adds launch to the daemon's first record, each workspace's session up and page painted, launch to every workspace loaded, and every switch with first/repeat marked. A profiling session open across the launch adds the processes and frames.
  - e. All timings come from real log edges. Never time with the harness, a stopwatch or the tool-call clock.

5. Switch bench (`switch-bench`). LEAD SESSION ONLY: a subagent never drives Emacs. It takes over the owner's live editor while it runs, so it runs only when the owner has agreed to that run.
  - a. Hold rollouts (step 1a). The bench does not hold them itself, since a script releasing a hold could release someone else's; it detects a rollout instead (the daemon or Emacs replaced) and fails the run as INVALID.
  - b. `bin/agent-repl-profile.sh switch-bench [--slow N:SECONDS] [--fast N:SECONDS]`. Defaults: slow is 8 switches each way 1.5s apart, a pace where each switch settles; fast is 40 each way 0.25s apart, a held key's pace, where switches overlap and pressure shows. The two together must fit the log level window; the bench refuses tours that would outlast it.
  - c. The bench opens a session at debug, drives each tour through Emacs's own key loop (`(agent-repl-profiling-switch-tour N INTERVAL LABEL)`, answered by `(agent-repl-profiling-switch-tour-state)`), cancels a tour past twice its planned length plus a margin, closes the session, and writes the report from the session's debug logs. Exit 0 is a complete, valid run; it prints the summary's and the logs' paths.
  - d. Read the report's **Switch tour slow** and **Switch tour fast** sections. Each gives keys queued, editor switches, switch passes run and superseded (a pass a later key replaced before it ran), pages told shown and first shown frames, then the tour's own phase table (step 3d), its main-thread stalls (each document's own process's: `page.stall` from a workspace page, `webhost.stall` from the webhost's documents) and its rail draws (`sidebar.roster-draw`). The fast tour's superseded passes and stalls against the slow tour's show where pressure builds.
  - e. One tour on its own, outside a bench: `(agent-repl-profiling-switch-tour N INTERVAL LABEL)` through `/agent-repl-runtime` in an open session; `(agent-repl-profiling-switch-tour-cancel)` stops it early.
  - f. Record the result in the perf-sensitive list (step 6).

6. Keep the perf-sensitive list current.
  - a. WHENEVER AN AREA BELOW COMES UP WITH THE USER, OR THE USER SHOWS A VESTED INTEREST IN HOW FAST SOMETHING IS (or in optimizing it or code like it), add an entry or update the existing one in the same turn. Measurements replace estimates as soon as they exist; keep the old number with its date when it moved.
  - b. Every entry has every field of the standard below; `unknown` is an honest value, a missing field is not.

## Perf-sensitive areas (living list)

**Entry standard.**
- **Area**: the operation, named as the user would.
- **Interaction**: what the user does and sees, start to end.
- **Budget**: the perceptibility budget and why (keystroke 50-100ms, navigation 100ms, open 300ms, background work: seconds).
- **Measured**: the latest number, its date, and its evidence (a report section, log edges, a profile file); `owner-observed` when it is the user's own report.
- **Code paths**: where the time is spent or owned.
- **Contributors**: known causes, measured or suspected (say which).
- **Status / next step**: open, in progress, fixed (with the commit), or ruled out.
- **Flagged by**: who raised it, when, and why it matters to them.

### First switch to a never-shown workspace
- **Interaction**: switch keystroke to that workspace's page painted and interactive.
- **Budget**: 100ms (a navigation the user waits on; a blank page is its worst case).
- **Measured**: 1s+, owner-observed 2026-10-12. The collector's "first switch" row measures it from now on.
- **Code paths**: Emacs webview creation (frontend.el), the page's boot (webapp `main.boot`), the first feed page (daemon OpenFeed, webapp `feed.page-placed`).
- **Contributors**: the page loads every page of feed history instead of the most recent one (owner, suspected); other webapp boot work and daemon-side waits on first load are unmeasured.
- **Status / next step**: open, HIGH PRIORITY. Owner's direction: (1) preload a workspace's page before the user switches to it, scheduled so Emacs never locks up preloading many at once (one at a time, at idle, likely-next first); (2) load only the most recent feed page per workspace, and find any other boot work or daemon waits that block the first paint.
- **Flagged by**: the owner, 2026-10-12, as the switch they feel most.

### Switch to an already-shown workspace
- **Interaction**: switch keystroke to the workspace's view visible.
- **Budget**: 100ms.
- **Measured**: 2026-10-15, from 132 switches' log edges (nearest-event joined, before the phase table existed), switch request to the page's first shown frame: 170ms median, 308ms p90. By phase, medians: Emacs before its switch pass about 88ms (57ms of it Emacs's own redisplay and hooks, `waited-ms`), the webhost to the page told about 37ms, the page to its first frame 58ms (201ms p90).
- **Code paths**: host.el's switch, panels.el's deferred switch pass (it tells the webhost to show the page), the webhost's show, the page's shown handlers.
- **Contributors**: measured: the switch pass waits on Emacs's redisplay before the webhost hears of the switch; main-thread stalls overlap about 20% of switches (web process memory pressure, investigated separately). Suspected: the page's shown handlers (animations resumed, repaint measuring).
- **Measured (2026-10-28)**: from the owner's logs after a deploy, switch request to the page told it is shown, then to its first shown frame: about 80ms median for most workspaces, about 140ms for cold-gated ones, worst 1.2s. Emacs moved the frame in 5-7ms every time; the worst switches landed in a web-process stall (`webhost.stall`, 1354ms at 21:27:09), the owner-observed "switching past cold-gated workspaces is laggy". Earlier figures follow.
- **Status / next step**: open. The stalls are the web view memory entry below, which the status-held pages address (owner ruling, 2026-10-29). Run the switch bench for an exact phase baseline at a settled pace and at a held key's pace, then tell the webhost at the switch itself rather than after Emacs's redisplay.
- **Flagged by**: the owner, 2026-10-12 (workspace switching UX).

### Workspace open
- **Interaction**: opening a workspace (tab) to its session up and usable.
- **Budget**: 300ms.
- **Measured**: test fixture register+open 47ms of daemon wall time at info, 2026-10-12 (scratch profile); the user-visible span is unmeasured.
- **Code paths**: daemon RegisterWorkspace/OpenWorkspace, Fleet.start, the shim spawn, sessionwatcher.Start.
- **Contributors**: a git subprocess on register; the shim's ~70ms start; the sidebar and footer re-render.
- **Status / next step**: open; measure with the collector's "workspace open" row.
- **Flagged by**: the owner, 2026-10-12 ("how quickly workspaces are opened").

### Startup to every workspace loaded
- **Interaction**: launching Emacs.app to every workspace's session up and page painted.
- **Budget**: seconds, but every workspace the user reaches for before it is loaded is a first-switch wait.
- **Measured**: unknown; run the startup assessment (step 4).
- **Code paths**: config.el load, the daemon boot and bring-up, each workspace's session and page.
- **Contributors**: unknown.
- **Status / next step**: open; run the startup assessment with rollouts held.
- **Flagged by**: the owner, 2026-10-12.

### Sidebar re-render per state change
- **Interaction**: every state change of any workspace resent and redrew the whole roster on every page's rail.
- **Budget**: the rail draws a push within one frame (16ms) under a deploy's push rate.
- **Measured (before, 2026-11-16, owner's live logs and a profile session)**: every push was the whole roster, 1,154 rows per render (`daemon.sidebar.unchanged_rows` `drawn: 1154`), 657 of them landed workspaces in Recently Merged. About 30 pushes a minute between deploys, up to 140 a minute during one. In a 3-minute debug window the drivers were 74 `daemon.sidebar.set_merge` (14 for the running merge's steps, the rest 28 queued workspaces each re-stamped whenever the queue moved), 29 `footer_status_changed`, 20 `set_repo_divergence`, 12 `set_selection`. The webapp's `sidebar.roster-draw` took a median 41ms push to next frame (p90 98ms, max 779ms) over about 800 `.row` elements and 8,500 nodes, about 12s of drawing in a deploy minute. Earlier (2026-10-12): 4 debug records per row per render, 26% of a daemon's records in a 58-test sample.
- **Code paths**: daemon/internal/resolve/sidebar (render, mergedSection, merged pages), daemon/internal/server/streams.go (per-subscription stream filtering), webapp/src/sidebar (roster.ts, the merged page loader), lisp/wire-roster.el and lisp/roster.el.
- **Contributors**: measured: the whole roster in every push; every merged row built, sent, decoded and drawn as a stand-in with an observer, even while folded; reflective equality over every merged row each push.
- **Status / next step**: fixed on branch `sidebar-roster-streams` (design: docs/protobuf-design/sidebar-roster-streams.md). The roster is four streams (`frontend.v1.RosterPush`: workspaces, merge queue, recently merged summary, closed), each resent only when it changes; the 2026-11-16 rule that each stream is always whole was reversed on 2026-11-27 for the workspaces stream, whose rows now travel one at a time (docs/protobuf-design/roster-row-changes.md). Merged rows are on no stream, and `agentrepl.v1.ListMergedWorkspaces` pages them ten at a time, loading nothing while the band is folded. A queue move resends only the merge queue stream. Next: re-measure `sidebar.roster-draw` and the push rate per stream across a deploy against the figures above.
- **Flagged by**: found by profiling, 2026-10-12; the rail's lag under load flagged by the owner, 2026-11-16.

### Sidebar animation smoothness under load
- **Interaction**: watching the rail while workspaces work: a working workspace's name breathes, and a reviving one's shimmers; under load both stutter or freeze.
- **Budget**: every frame (16ms); an animation must never wait on the page's main thread.
- **Measured**: 2026-11-16, owner-observed "very unsmooth under load". A roster draw (webapp `sidebar.roster-draw`) takes median 41ms and p90 98ms, and runs up to 140 times a minute during a deploy; garbage collection and style passes add more. Each draw froze the breath and the shimmer, because they animated `color` and `mask-position`, which WebKit computes on the main thread every frame. Not yet measured live: whether the compositor keeps `opacity`/`transform` moving in the Emacs xwidget while the main thread blocks. The probe (a busy loop run through the sidebar page) needs screen capture, which macOS denies both the agent's shell and Emacs.
- **Code paths**: `webapp/src/styles.css` (`ws-pulse`, `ws-pulse-rest`, `ws-revive-shimmer`, `ws-revive-counter`), `webapp/src/sidebar/name-ink.ts` (the name's animated copies), `webapp/src/sidebar/row.ts`, `webapp/src/sidebar/wall-phase.ts` (the wall-clock seek).
- **Contributors**: measured: main-thread properties (`color`, `mask-position`) on looping animations; roster draws, garbage collection and style passes on the sidebar page's main thread.
- **Status / next step**: fixed on branch `sidebar-compositor-animations`: the breath crossfades two copies of the name by `opacity` (`plus-lighter`, so the mix is the old color loop's), and the shimmer's mask rides the name's ink box by `transform` with the text counter-moved. In headless WebKit, frames seeked to the same phases match the old ones within 2/255 for grey and tinted names, and within 24/255 on glyph edges mid-breath for viewed and cold-gated names. Next: grant screen capture and run the busy-loop probe in the xwidget to confirm the compositor keeps both moving.
- **Flagged by**: the owner, 2026-11-16 ("the sidebar's animations become very unsmooth under load").

### Log volume at info
- **Interaction**: none directly; CPU and disk on every record, on battery.
- **Budget**: background.
- **Measured**: in 3h of the owner's use, 2026-10-12: webapp `sidebar.drawn-status` 8,931 records, store `store.rpc.open-agent-session` 7,865, daemon `daemon.feed.row_placed` 6,399 and `row_republished` 5,479.
- **Code paths**: webapp sidebar drawn-status logging, store RPC logging, daemon feed resolver.
- **Contributors**: per-event records at info that are hot-path diagnostics (the logging contract puts those at debug).
- **Status / next step**: open; re-level the hot per-event records to debug where they are hot-path diagnostics.
- **Flagged by**: found by profiling, 2026-10-12.

### Debug-level log volume
- **Interaction**: none; a debug window's cost.
- **Budget**: background.
- **Measured**: at debug, logging was 56% of a daemon's CPU over 30 register+open cycles (1.07s against 0.47s at info), 2026-10-12.
- **Code paths**: daemon/internal/dlog (one write(2) per record, plus the terminal mirror).
- **Contributors**: record count (the sidebar's repeats above); one synchronous write per record.
- **Status / next step**: open; the sidebar fix above cuts most of it.
- **Flagged by**: found by profiling, 2026-10-12.

### Deploy handover freezes Emacs
- **Interaction**: typing while a deploy rolls out; nothing typed reaches the screen until the editor comes back.
- **Budget**: keystroke, 50-100ms.
- **Measured**: 2026-10-25, 5-10s owner-observed. A `sample` of Emacs across a deploy: ~10.5s inside the roster stream's process filter, ~9.8s of it garbage collection on a 145MB heap (gcmh's idle threshold 800KB, `gc-cons-percentage` 0.1). A handover sent 93-131 full-roster pushes over 3.5-17s. One push's decode: 27.6ms and 554K conses interpreted, 2.8ms and 36K byte-compiled; its apply: 8ms and 192K conses, then 3ms and 42K.
- **Code paths**: `lisp/wire-roster.el` (decode), `lisp/roster.el` (apply), `lisp/bytecode.el` (compiles what each load defined), `lisp/stall.el` (`editor_stall`, `editor_input_wait`), `lisp/stall-culprit.el` (each stall's culprit: the `elisp.stall.culprit` record and `agentrepl_editor_stall_culprit_seconds`; each minute's top allocators and collections: `elisp.alloc.minute`).
- **Contributors**: measured: every function ran interpreted after each load (fixed: `bytecode.el` compiles them in place); four walks of every row per push (fixed: one walk); the stall sampler could not see input waiting behind filters (fixed: the `editor_input_wait` latency).
- **Status / next step**: fixed on branch `hotreload-perf`; read `editor_input_wait` (`/agent-repl-metrics`) across the next deploys.
- **Flagged by**: the owner, 2026-10-25 ("emacs hangs for some 5-10 seconds on every deploy").

### Web view memory
- **Interaction**: none directly; while a web content process's footprint stands above WebKit's threshold, a memory-pressure relief (a full garbage collection) runs on its main thread every 30s, a stall on whatever that process draws. Since 2026-12-15 every workspace page is its own web view and process (`lisp/webhost.el`), so a process carries only its own page and an unloaded page's memory ends with its process; until then every page was an iframe of one shared process, which the readings below measured.
- **Budget**: below WebKit's memory-pressure threshold, so no relief ever runs (no `daemon.webprocess.stall_beat`).
- **Measured**: 2026-10-25, 18 pages: footprint 1.34GB (`footprint`): WebKit malloc 849MB, graphics 409MB, JIT code 48MB. `heap -s`: 18,058 16KB blocks (289MB, likely the JS heap), 650MB of untyped allocations in all, and 5,280 live CSS animations (`WebCore::CSSAnimation`, each with a `KeyframeEffect`). The pages hold only 34,104 DOM elements together (`page.census`), so the DOM is not the cost. Every page reports `visibility: visible`, the unshown ones included. Metrics: 0.9 to 2.0GB over 12h, no steady climb (`agentrepl_process_footprint_bytes{process="webkit_webcontent"}`). `stall_beat` 22 of 33 stalls on the beat in 10 minutes. 2026-10-25 13:28, after the webhost reloaded onto 6 pages: the census counts 45 running animations across 7 pages (`pfooter-status-wave` 7 a page, `merge-breathe` up to 7, `pfooter-status-color`, `bubble-wave`, `pulse`), yet `heap` still holds 966 `WebCore::CSSAnimation` and the footprint is 1.13GB in the same 16h-old process. Over 2h the footprint swings 0.8 to 1.75GB with no relation to the page count, so the cost is documents the process keeps after a reload, not the pages in use.
- **Code paths**: webapp host (`host/host.ts` `applyShown`: an unshown frame is only resized and unmarked, and WebKit keeps a hidden frame's layers whether it is `visibility: hidden`, `display: none` or `content-visibility: hidden`, measured 2026-11-30), `webapp/src/styles.css` (`html[data-page-unshown] body`: an unshown page skips its body's rendering, so it drops its own layers, since 2026-11-30), `host/unshown-animations.ts` (pauses, but keeps, an unshown page's animations), each page's feed state.
- **Contributors**: measured: unshown pages stayed rendered, keeping their layers (the graphics share; fixed 2026-11-30, see the 2026-11-30 reading below); thousands of live animations. measured: the one web content process outlives every webhost reload and keeps the earlier documents' memory (966 animation objects against 45 running). Suspected: per-page JS state (feed rows, stores).
- **Measured (2026-10-28)**: 42 pages loaded: footprint 2.3GB, WebKit malloc 1.7GB (1.48GB in 5.4M untyped allocations averaging 272 bytes), graphics 511MB. Running animations are no longer the cost: 20 across all pages, with 7,317 `WebCore::CSSAnimation` retained (about 10MB). `stall_beat`: 21 of 31 stalls on the beat in 10 minutes, 13.6s blocked. The footprint refills within about 30 minutes of a reload (857MB to 1.79GB), about 40MB per live page.
- **Measured (2026-11-16)**: 6 pages of about 2,500 elements each in a 24h-old process: footprint 1.3-1.4GB (peak 2.5GB): JS heap about 500MB (`heap -s`: 31,702 16KB blocks), WebKit malloc 552MB dirty, graphics 430MB (56 `WebKit::RemoteImageBufferSetProxy`, 203 `WebKit::PlatformCALayerRemote`). No document leak: 13 `WebCore::HTMLDocument`, 8 `WebCore::LocalDOMWindow`, 7 `WebCore::LocalFrame`. 9,029 `WebCore::CSSAnimation` retained against about 18 running a page (about 18MB). The host and the sidebar web views are separate web content processes (of 9,857 sidebar stalls only 259 fell within 300ms of a host stall); every genuine beat that day was the host's. `stall_beat` had raised falsely on busy windows (8 of 67 and 8 of 92 stalls, which chance reaches), and now counts each document against its own beat and raises only above chance (`daemon/internal/stallbeat`).
- **Measured (2026-11-17)**: `stall_beat` 9 of 44 stalls on the beat at 13:48, and on the beat at 01:37, 12:35 and 12:45 the same day. At 14:00, with 3 pages reporting a census (about 3,400 elements together) and 4 `WebCore::RenderView`s live, the 44h-old web content process stands at 1.1GB (peak 2.57GB): graphics 631MB, the largest share for the first time (409MB on 2026-10-25, 511MB on 2026-10-28), WebKit malloc 433MB, of which about 343MB is 21,447 16KB blocks (the JS heap). Only 7 `WebCore::HTMLDocument`s are live, so no document is leaked; 1,478 `WebCore::CSSAnimation` (0.5MB) are retained. Page unloading now holds the page count down, but graphics and the JS heap do not shrink with it.
- **Measured (2026-11-30)**: the host process at 1.3-1.6GB, 625MB of it graphics, 6 frames (5 days old); after an Emacs restart, 17 frames held 444 `WebKit::PlatformCALayerRemote`, 133 `WebKit::RemoteImageBufferSetProxy` and 71 `WebCore::RenderLayerBacking`. Hiding an unshown frame by `display: none` or `content-visibility: hidden` in the webhost changed none of those counts. A 2,500-row page's own `body { content-visibility: hidden }` dropped about 43 layers, 30 backing store sets and 22MB of dirty graphics (the same as `body { display: none }`), and its first frame after a show took 48-57ms against 7-15ms. Unshown pages now do that (owner approval, 2026-11-30). Next: read `daemon.webfootprint` and `page.shown-frame` across a day of the owner's use against this day's (switch to the first shown frame: 77ms median, 330ms p90 over 263 switches in the 6h before).
- **Measured (2026-12-04)**: the one shared process held 1.2GB with ONE page loaded after about 1,400 page loads in four days (805MB WebKit malloc, 615-762MB graphics, most of both swapped out), above WebKit's conservative line (about 1GB), so `stall_beat` fired with a single page loaded. That is why each page now has its own process.
- **Status / next step**: per-page processes landed 2026-12-15 (branch `per-page-web-process`); next: read each page process's footprint and `stall_beat` per page across a day of use. A page is held by its workspace's status, with no page loaded ahead of need; the rules are stated in one place, `lisp/page-unload.el`'s commentary, and read there, never restated here. The rail's memory popups (version and Open-row hovers) show the live figures. Still open: what the per-page untyped allocations are, which needs a JS heap snapshot of one page through Web Inspector (step 3e), and what keeps 631MB of graphics for 4 rendered views, which needs WebKit's layer tree (Web Inspector's Layers tab) on the live process.
- **Flagged by**: the owner, 2026-10-25 ("we're using way too much").

### Daemon resident memory
- **Interaction**: none; memory pressure and battery.
- **Budget**: unknown; it looked large for the workload.
- **Measured**: 509MB RSS for the owner's live daemon, 2026-10-12.
- **Code paths**: unknown; take a heap profile with this skill.
- **Contributors**: unknown.
- **Status / next step**: open; profile a session and read `daemon-<pid>.heap.pprof`.
- **Flagged by**: the owner, 2026-10-12 (production memory todo).

### Shim start
- **Interaction**: every shim spawn: opening or reviving a workspace.
- **Budget**: part of workspace open (300ms).
- **Measured**: 70ms wall, 2026-10-12 (17ms compiling the bundle, the rest node built-ins); 108ms before the protobuf registry guard.
- **Code paths**: agent-shim/claude/shim/dist/main.js load.
- **Contributors**: bundle compile; node built-in loads.
- **Status / next step**: little left; NODE_COMPILE_CACHE trims the compile.
- **Flagged by**: found by profiling, 2026-10-12.

### Test runs on the RAM disk
- **Interaction**: none for the user; wall time and CPU of every full test run.
- **Budget**: as fast as the machine allows.
- **Measured**: utility-tier fsync on the run's RAM disk p90 166ms, p99 330ms during a run, against 0.5ms at the default tier, 2026-10-12.
- **Code paths**: testrun/internal/ramdisk (UnitIOTier), bin/background.sh.
- **Contributors**: macOS throttles utility-tier I/O whenever higher-priority I/O hits the same device; the higher-priority writer on the RAM disk is unidentified.
- **Status / next step**: open; identify the writer with root `fs_usage` (owner keeps the utility tier and the RAM disk).
- **Flagged by**: the owner, 2026-10-12.

## Notes

- **CRITICAL: Read the stored metrics first.** `/agent-repl-metrics` says from 30 days of history which version or day a latency or a process's CPU and memory changed; a profile session then finds the code responsible.
- **CRITICAL: Never leave a session open.** Stop it when the interaction is done.
- **CRITICAL: Never start Emacs's CPU profiler (`profiler-start 'cpu`) in the live editor.** Its signals crashed an Emacs hosting WebKit (2026-10-25); the collector's `sample` is Emacs's CPU profile.
- **CRITICAL: Only the lead session runs the startup assessment** or otherwise launches, quits or drives Emacs.
- **IMPORTANT: Profile with rollouts held,** so a landing cannot replace the profiled build mid-session.
- **IMPORTANT: Read latencies only from real log edges** (the table above). Harness overhead, tool-call timing and estimates are never evidence.
- **NOTE: Tests never write into your profiles root.** `bin/background.sh` points a test's runtimes at `$TMPDIR/agent-repl-test-profiles`.
- **NOTE: SIGWINCH, not SIGUSR1/SIGUSR2.** Its default action is to ignore, so an old build is never killed by it; node's SIGUSR1 opens its inspector and the shim's SIGUSR2 is its keep-alive reset.
