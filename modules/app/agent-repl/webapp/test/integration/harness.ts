/**
 * THE HARNESS — the whole app, under jsdom, against a real daemon.
 *
 * It boots the way production boots: the real `index.html` becomes the
 * document, `shellElements` resolves the mount points by id (so a renamed id
 * fails here exactly as it would in the browser), and every component is
 * mounted through its own published signature. Nothing is stubbed between the
 * component and the wire — the transport, the codec, the streams and the
 * refusals are all the app's own.
 *
 * The one substitution is Node's `fetch`: jsdom's window has none, and the
 * transport needs one to reach the fake daemon. That is a capability the
 * environment is missing, not a seam in the app. It is handed an undici agent
 * pinned to that daemon's unix socket, because a loopback port per daemon
 * exhausted the ephemeral range under parallel runs (see fake-daemon.ts).
 *
 * TIME. Fake timers drive every clock, so a "quiet for N s" or a countdown is
 * asserted by advancing time rather than waiting for it. `shouldAdvanceTime`
 * is on because the HTTP round trip to the fake is real I/O that would
 * otherwise never complete; `settle()` is how a test waits for the DOM instead
 * of sleeping.
 */
import { createEditorIngressView } from "../../src/held/editor-ingress.js";
import { createPromptEcho, installPromptEcho } from "../../src/prompt-echo.js";
import { createRevealRelay } from "../../src/lifecycle/reveal-relay.js";
import { clientLogSink } from "../../src/rpc/client-log-sink.js";
import { createPageSeen } from "../../src/page-seen.js";
import { pagePresence } from "../../src/presence.js";
import { TITLE_REVEALED_ATTRIBUTE } from "../../src/feed/title-reveal.js";
import { CONVERSATION_DRAWN_ATTRIBUTE } from "../../src/feed/conversation-drawn.js";
import { realSetImmediate } from "../real-clock";

/** One animation frame of fake time, as `finishTypeOuts` steps it. */
const TYPE_OUT_FRAME_MS = 16;
/** The most frames a title type-out may take: 10 s of fake time. */
const TYPE_OUT_FRAME_CAP = 625;
/** The frames after an applied page before it is marked drawn. */
const CONVERSATION_DRAWN_FRAMES = 2;
import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { transferableAbortController } from "node:util";
import { Agent } from "undici";
import { afterAll, afterEach, beforeAll, vi } from "vitest";
import { frameQueue } from "../frame-queue.js";
import type { FeedId, FeedRow } from "../../../proto/gen/ts/frontend/v1/feed_pb";

import { composerClosedFor } from "../../src/vocab.js";
import { shellElements, type ShellElements } from "../../src/shell";
import { createDaemonTransport } from "../../src/rpc/transport";
import { createAgentReplClient } from "../../src/rpc/client";
import { createAppContext, type AppContext } from "../../src/rpc/context";
import { workspaceRef } from "../../src/rpc/workspace-ref";
import { DEFAULT_TICK_MS, createTicker } from "../../src/clock";
import {
  ForwardingLogger,
  bindLogContext,
  setLogger,
  type ClientLogLevel,
} from "../../src/log";
import { ARM_HEADLINE, createLocalFailures, evidenceRows, type LocalFailures } from "../../src/failure/local";
import { bootFailed, type ClientFailureArm } from "../../src/failure/sink";
import type { FailureKind } from "../../../proto/gen/ts/frontend/v1/failure_pb";
import { mountFeed, type FeedHandle } from "../../src/feed/feed";
import { installProseLinkRouting } from "../../src/link";
import { createRowRenderers } from "../../src/feed/row-renderers";
import { mountFooter, type FooterHandle } from "../../src/footer/footer";
import { createEditorNotices } from "../../src/footer/editor-notice";
import { createWorkspaceMove } from "../../src/footer/moved";
import { createRestartStanding } from "../../src/footer/restart-line";
import { installHoverStamp } from "../../src/feed/hover-stamp";
import { pageFocusLeft } from "../../src/focus-left";
import { mountTopbar } from "../../src/topbar/topbar";
import { mountSidebar } from "../../src/sidebar/sidebar";
import { mountComposer, createComposerGate } from "../../src/composer/composer";
import { drawCommandPanel } from "../../src/panels/panels";
import { forgetOwnTurns } from "../../src/composer/own-turns";
import { mountLoginOverlay, type LoginHandle } from "../../src/login/login";
import type { TerminalFactory } from "../../src/login/terminal";
import { adoptAtBoot, startLifecycle } from "../../src/lifecycle/lifecycle";
import { mountNewsDigest } from "../../src/news-digest/news-digest";
import type { SubmitPromptCommandPanel } from "../../../proto/gen/ts/agentrepl/v1/endpoint_submit_prompt_pb";

import { resetPageState } from "../page-state";
import { createFakeDaemon, FAKE_DAEMON_WEBAPP_BUILD, type FakeDaemon, type FeedKey } from "./fake-daemon";
import { WORKSPACE_ID, WORKSPACE_DIR, feedId, removedRow, turnId } from "./fixtures";
import { quietMarkupOf } from "./quiet-markup";

/** Where the page's clock starts: just after the fixtures' own timestamps. */
export const HARNESS_EPOCH_MS = 10_000;

/**
 * How many drain rounds `settle()` gives the DOM before it calls it a fault.
 *
 * MEASURED, LEFT AS-IS: instrumented across all 13 integration files, the
 * slowest convergence in a healthy run took 24 rounds (in
 * refusals.integration.test.ts). 60 is already a ~2.5x margin over that; the
 * usual "~3x the observed max" rule would put this at 72, which is LOOSER
 * than the current cap, so it stays — never loosen a bound to hit a formula.
 */
const SETTLE_ROUND_CAP = 60;
/** How many consecutive quiet rounds mean the DOM has actually settled. */
const SETTLE_STABLE_ROUNDS = 4;
/** How much markup the non-convergence diagnostic quotes. */
const SETTLE_DIAGNOSTIC_LIMIT = 2000;

/**
 * Every request whose response head has not landed yet, each as a promise
 * that resolves (never rejects) when it does. `settle()` treats a non-empty
 * set as "not settled" and waits on it rather than spinning.
 */
interface InFlight {
  heads: Set<Promise<void>>;
}

interface Handle {
  dispose(): void;
}

/**
 * NODE'S FETCH, TAUGHT TO ACCEPT JSDOM'S AbortSignal.
 *
 * jsdom installs its own `AbortController`/`AbortSignal` over Node's, and
 * undici refuses a signal that is not an instance of its own class
 * ("RequestInit: Expected signal (\"AbortSignal {}\") to be an instance of
 * AbortSignal"). Every stream the app opens carries one, so without this every
 * `Watch*` request threw before it left the page, `watchStream` read that as a
 * transport failure, and the whole app sat behind a `daemon_unreachable` card
 * with no view ever drawn.
 *
 * The bridge is a capability the environment is missing, exactly like `fetch`
 * itself — not a seam in the app. `node:util`'s transferable controller is a
 * genuine Node one, so the app's abort still aborts the real request, and a
 * cancelled watch still closes the socket the fake daemon is holding.
 */
function fetchAcceptingJsdomSignals(
  underlying: typeof globalThis.fetch,
  inFlight: InFlight,
  dispatcher: Agent | undefined,
): typeof globalThis.fetch {
  return (input, init) => {
    const signal = init?.signal;
    const bridged = ((): RequestInit | undefined => {
      // THE DISPATCHER IS WHAT MAKES THE URL REACH ANYTHING. The fake
      // daemon's `baseUrl` is an identity, not an address (`*.invalid`); this
      // agent is pinned to that daemon's unix socket, so every request the app
      // forms against that origin lands on that listener and no ephemeral port
      // is ever consumed.
      // A REAL DAEMON NEEDS NO DISPATCHER. The e2e layer's base url is a
      // reachable loopback origin (the daemon writes it to daemon.addr), so
      // the init is left alone and Node's fetch resolves it itself.
      const routed = (dispatcher === undefined ? { ...init } : { ...init, dispatcher }) as RequestInit;
      if (signal === undefined || signal === null) return routed;
      const bridge = transferableAbortController();
      const abort = (): void => bridge.abort(signal.reason);
      if (signal.aborted) abort();
      else signal.addEventListener("abort", abort, { once: true });
      return { ...routed, signal: bridge.signal };
    })();
    // COUNTED SO `settle()` CANNOT RETURN MID-ROUND-TRIP. A request is in
    // flight until its RESPONSE HEAD lands, which for a standing stream is the
    // accept (the server flushes headers there) rather than the stream's end —
    // so a watch never holds settle open, and a call that has not answered yet
    // always does.
    // The head is also HELD AS A PROMISE, so a settle round that finds a
    // request outstanding can wait for the answer instead of spinning: it
    // resolves (never rejects) the moment the response head lands or the
    // request fails, and leaves the set at the same moment.
    let landed!: () => void;
    const head = new Promise<void>((resolve) => {
      landed = resolve;
    });
    inFlight.heads.add(head);
    const settled = (): void => {
      inFlight.heads.delete(head);
      landed();
    };
    return underlying(input, bridged).then(
      (response) => {
        settled();
        return response;
      },
      (err: unknown) => {
        settled();
        throw err;
      },
    );
  };
}

/**
 * THE MOUNTED APP: every query and control that is about the PAGE.
 *
 * Split out of `Harness` so the identical mount can be driven against a
 * daemon this harness did not start — the real `agent-repld` the Go e2e
 * world spawns (see `e2e/WEBAPP-LAYER-SPEC.md`). Everything a test asserts on
 * lives here; only the three fake-daemon-scripting members `Harness` adds do
 * not, so no existing integration file changes.
 */
export interface MountedApp {
  readonly ctx: AppContext;
  readonly shell: ShellElements;
  readonly feed: FeedHandle;
  readonly footer: FooterHandle;
  readonly login: LoginHandle;
  /** Every command panel the composer has been handed, in order. */
  readonly panels: SubmitPromptCommandPanel[];

  /** Advance microtasks and timers until the DOM stops changing. */
  settle(): Promise<void>;
  /** Advance fake time by `ms` and settle. */
  tick(ms: number): Promise<void>;
  /**
   * Run every title type-out on the page to its end (title-reveal.ts), one
   * animation frame of fake time at a time, and settle. A row a live push
   * drew types its title out; a case about what the title SAYS reads it once
   * it is whole.
   */
  finishTypeOuts(): Promise<void>;
  /**
   * Dispose every mount while LEAVING the daemon up, so a test can observe
   * what the app's own cancellation does to the server's live streams.
   */
  disposeMounts(): Promise<void>;
  /** Dispose every mount, stop every daemon, restore real timers. */
  stop(): Promise<void>;
  /**
   * Install production's log sink NOW, on a harness booted without it.
   *
   * The wiring is main.ts's own, identical to what `clientLog: true` installs;
   * only the moment differs. A case that asserts about a record IT emits wants
   * production's sink but not the boot's own diagnostics, each of which is its
   * own unary round trip to the fake. Booting quiet and installing after keeps
   * unrelated diagnostic traffic out of the assertion entirely.
   *
   * `clientLog: true` still exists for the cases that ARE about the boot's own
   * diagnostics: those need the sink standing before the first mount draws.
   */
  installClientLogSink(): void;

  // --- queries, keyed on the DOM hooks contract (preamble §5) -------------
  $(selector: string): HTMLElement | null;
  $$(selector: string): HTMLElement[];
  /** The element for one feed row, or null when the row is not drawn. */
  row(id: string): HTMLElement | null;
  /** Every drawn feed row, in document order, by their FeedId values. */
  rowIds(container?: HTMLElement): string[];
  /** A feed container: the root feed, or a sub-feed by its bubble's FeedId. */
  feedContainer(id?: string): HTMLElement | null;
  /** Trimmed text of the first match, or undefined when it is not drawn. */
  text(selector: string): string | undefined;
  /** Trimmed text of every match, in document order. */
  texts(selector: string): string[];
  /** Click the first match; throws by selector when nothing matches. */
  click(selector: string): Promise<void>;
  /** Click an element directly (for elements found by a richer query). */
  clickElement(element: HTMLElement): Promise<void>;
  /** The client-local failure arms standing in the page's failure sink. */
  failureArms(): string[];
  /** The refusal arms currently drawn anywhere, with their host selectors. */
  refusalArms(): string[];
}

/** The mounted app plus the fake daemon this harness started for it. */
export interface Harness extends MountedApp {
  /** The daemon the app is talking to. */
  readonly fake: FakeDaemon;
  /** A second daemon, started only by `startSecondDaemon` (the transfer case). */
  secondFake?: FakeDaemon;
  /** Boot a SECOND fake daemon, for the transfer/adopt case. */
  startSecondDaemon(): Promise<FakeDaemon>;
}

/**
 * The webapp build a harness page states when its caller names none.
 *
 * A served page states its build through its built entry tag
 * (`src/webapp-build.ts`), and the lifecycle refuses to open its watch
 * without one. The fake daemon judges no build, so any well-formed entry
 * serves; a real daemon's caller names the entry its daemon serves.
 */
export const HARNESS_WEBAPP_BUILD = FAKE_DAEMON_WEBAPP_BUILD;

/**
 * The body of the real index.html, so the shell under test is the shipped one,
 * stating BUILD the way a built page does.
 */
function installShell(doc: Document, build: string): void {
  // RESOLVED OFF THE PROJECT ROOT, not off `import.meta.url`. Under the jsdom
  // environment the module's own url is an http one (jsdom's document base),
  // and `fileURLToPath` refuses it — vitest runs from `webapp/`, so the shell
  // is found the same way `npm run build` finds it.
  const html = readFileSync(resolve(process.cwd(), "index.html"), "utf8");
  const body = /<body[^>]*>([\s\S]*)<\/body>/i.exec(html);
  if (!body) throw new Error("index.html has no <body>: the harness cannot boot the real shell");
  // Drop the module script tag: the harness mounts components itself rather
  // than letting main.ts boot, so that a test can script the daemon first.
  doc.body.innerHTML = body[1].replace(/<script[\s\S]*?<\/script>/gi, "");
  // THE BUILT ENTRY TAG, in place of the dev one: `npm run build` rewrites
  // `/src/main.ts` to `/assets/index-<hash>.js`, and that tag is the only
  // place a page's build is read from. jsdom neither fetches nor runs it.
  for (const stale of doc.head.querySelectorAll('script[type="module"]')) stale.remove();
  const entry = doc.createElement("script");
  entry.setAttribute("type", "module");
  entry.setAttribute("src", `/assets/index-${build}.js`);
  doc.head.append(entry);
}

/**
 * A TERMINAL FOR JSDOM, the one environment substitution besides `fetch`.
 *
 * xterm.js is a browser bundle: it reads `self` at import time, measures the
 * device pixel ratio through `window.matchMedia`, and paints through a canvas
 * 2d context. jsdom has none of the three, so the real factory throws before
 * the overlay has written a byte — the terminal cannot run here for the same
 * reason `fetch` cannot, and for no reason that lives in the app.
 *
 * So the harness supplies the same `LoginTerminalView` the overlay is written
 * against, backed by the DOM: bytes are appended as text (which is what the
 * suite reads back), a keydown on the host is reported as keystrokes, and
 * `fit()` answers a fixed geometry. Everything the tests actually assert —
 * which rpcs are called, which arms are sent, when the stream is cancelled —
 * is the app's own.
 */
const jsdomTerminalFactory: TerminalFactory = async (host) => {
  const decoder = new TextDecoder();
  const encoder = new TextEncoder();
  const screen = document.createElement("pre");
  screen.className = "login-term-screen";
  host.replaceChildren(screen);
  const listeners: ((data: Uint8Array) => void)[] = [];
  const onKeydown = (event: KeyboardEvent): void => {
    // One key, one report: the pty sees the bytes, never a key name.
    const bytes = encoder.encode(event.key === "Enter" ? "\r" : event.key);
    for (const fn of listeners) fn(bytes);
  };
  host.addEventListener("keydown", onKeydown);
  return {
    write: (data) => {
      screen.textContent = (screen.textContent ?? "") + decoder.decode(data);
    },
    onData: (fn) => {
      listeners.push(fn);
    },
    fit: () => ({ rows: 24, cols: 100 }),
    focus: () => {},
    dispose: () => {
      host.removeEventListener("keydown", onKeydown);
      listeners.length = 0;
      screen.remove();
    },
  };
};

export interface HarnessOptions {
  /** Dev mode: mount the root composer (`&composer=1`). Default false. */
  composer?: boolean;
  /** The workspace the page is addressed to. */
  workspaceId?: string;
  workspaceDir?: string;
  /** The page-delivered `AGENT_REPL_LOG_LEVEL`. */
  logLevel?: ClientLogLevel;
  /** Script the daemon before anything mounts (the cold-open case). */
  arrange?(fake: FakeDaemon): void;
  /**
   * Install PRODUCTION'S OWN LOG SINK: one `ClientLog` call per record, as
   * main.ts wires it (`clientLogSink`, deliberately NOT through `callUnary`,
   * with the identity bound before anything draws).
   *
   * OFF BY DEFAULT, because every mount logs and a suite that is not about
   * logging would then read its own diagnostics back out of the daemon's call
   * log. The console function is a no-op so the suite's output stays clean;
   * the forwarding half is the app's own.
   *
   * Reach for this ONLY when the case is about the boot's own diagnostics. A
   * case that only wants the sink for a record IT emits should boot quiet and
   * call `installClientLogSink()` instead.
   */
  clientLog?: boolean;
  /**
   * The webapp build the page states through its built entry tag. Default
   * `HARNESS_WEBAPP_BUILD`; a real daemon's caller names the build that daemon
   * serves, so the page is judged current.
   */
  webappBuild?: string;
}

/** Where the app's transport points, and how a request gets routed there. */
interface Endpoint {
  /** The transport's base url. */
  readonly baseUrl: string;
  /**
   * A unix socket the base url's origin is really served on, when it is an
   * identity rather than an address (the in-process fake). Absent for a real
   * daemon, whose base url is a reachable loopback origin.
   */
  readonly socketPath?: string;
}

/** The latest failure each client-local arm was filed with, by the page under test. */
const filedFailures = new Map<string, FailureKind>();

/** The page under test's failure sink, once one is mounted. */
let pageFailures: LocalFailures | null = null;

/** The client-local failure arms standing in the mounted page's failure sink. */
export function filedFailureArms(): string[] {
  return [...(pageFailures?.standingArms() ?? [])];
}

/**
 * Everything the page's failure sink recorded for the client-local failure
 * ARM: its sentence and its evidence, as its record carries them.
 */
export function filedFailureText(arm: string): string {
  const kind = filedFailures.get(arm);
  if (kind === undefined) throw new Error(`the page filed no ${arm} failure`);
  const evidence = evidenceRows(kind).map(([label, value]) => `${label}: ${value}`);
  return [ARM_HEADLINE[arm as ClientFailureArm], ...evidence].join("\n");
}

/**
 * Mount the app against a daemon SOMEONE ELSE started.
 *
 * The Go e2e world owns the real quartet's lifecycle and hands its daemon's
 * loopback address to the vitest child that calls this (see
 * `e2e/WEBAPP-LAYER-SPEC.md`). Everything past the endpoint is identical to
 * `startHarness`: the same shell, the same mounts, the same boot order.
 */
export async function startAppAgainst(
  baseUrl: string,
  options: HarnessOptions = {},
): Promise<MountedApp> {
  if (options.arrange !== undefined) {
    throw new Error(
      "startAppAgainst cannot arrange: there is no fake daemon to script, the daemon is real",
    );
  }
  return mountApp({ baseUrl }, options);
}

export async function startHarness(options: HarnessOptions = {}): Promise<Harness> {
  await displaceShared?.();
  const fake = createFakeDaemon();
  const { baseUrl, socketPath } = await fake.start();
  const app = await mountApp({ baseUrl, socketPath }, options, fake);
  const harness: Harness = {
    ...app,
    fake,
    async startSecondDaemon() {
      const second = createFakeDaemon();
      await second.start();
      harness.secondFake = second;
      return second;
    },
    async stop() {
      await app.stop();
      await harness.secondFake?.stop();
    },
  };
  return harness;
}

/**
 * THE BOUND ON ONE FILE'S COLD BOOT, which `bootColdOnce` pays in a
 * `beforeAll`. MEASURED across the full suite: the slowest cold boot at a
 * load average of ~60 was 602ms, and 1800 is ~3x that. Even at loads of
 * 100-300 the slowest seen was 971ms, so a boot that crosses this is hung,
 * not slow.
 */
const COLD_BOOT_TIMEOUT_MS = 1_800;

/**
 * PAY THE FILE'S COLD BOOT BEFORE ITS FIRST TEST, NOT INSIDE IT.
 *
 * Each worker evaluates the app's modules once (the run is un-isolated; see
 * vitest.integration.config.ts), and the FIRST `startHarness` a worker makes
 * is the first time any of
 * that code runs: the shell's parse, the transport and the codecs on the
 * first round trip, every mount's first draw. V8 compiles all of it lazily,
 * on that call. MEASURED with a per-phase probe in `startHarness` (every
 * phase is slower, the first settle most): the first boot in a file took
 * ~90-100ms against ~25ms for every later one on an idle machine, and
 * ~410-600ms against ~110-270ms at a load average of ~60. At the loads the
 * suite failed under, the first boot alone (945ms) crossed the 900ms
 * `testTimeout` before the test had asserted anything. That is why a loaded
 * run failed EXACTLY the first harness-booting test of each file, and why
 * each of those files passed alone.
 *
 * So every file that boots the app calls this once at its top level: it
 * boots and stops one throwaway app (composer on, so the composer's mounts
 * are compiled too) in a `beforeAll` with its OWN bound, and no test body
 * carries the cold start. The test bound then means what it says: one
 * warm test. harness.self.test.ts checks that every file that calls
 * `startHarness` calls this.
 */
export function bootColdOnce(): void {
  beforeAll(async () => {
    // setup.ts installs this per TEST, and a `beforeAll` runs before any of
    // those: without it the first mount's first log line has no logger.
    resetPageState();
    const cold = await startHarness({ composer: true });
    await cold.stop();
  }, COLD_BOOT_TIMEOUT_MS);
}

/**
 * ONE MOUNTED APP PER FILE, EACH CASE ON ITS OWN SLICE OF IT.
 *
 * The app mounted and settled is this suite's canonical process
 * (webapp/AGENTS.md, "Integration cases share one mounted app"): booting it
 * is ~45ms of a case's ~55ms in the gate, so a file whose cases are about
 * what the feed draws mounts it ONCE, in a `beforeAll` (which pays the cold
 * boot `bootColdOnce` pays for a fresh-mount file), and every case takes its
 * own slice through `beginCase`. The page stays bound to the one fixture
 * workspace, as a page is in production.
 *
 * The file's page and clock are reset before each file
 * (test/setup-shared-integration.ts), so the mount lives exactly as long as
 * its file.
 */
export interface SharedMount {
  /**
   * The file's mounted app, with this case's slice begun on first ask. A
   * fresh mount since the last case displaced it (one document holds one
   * page), so it is mounted again here.
   */
  (): Promise<Harness>;
  /** Whether H is this shared mount, which only the file's afterAll stops. */
  owns(h: Harness): boolean;
}

/** A shared mount's options: a fresh mount's, and what each case's end undoes. */
export interface SharedMountOptions extends HarnessOptions {
  /**
   * Undo, through the page's own controls, the page-wide state a case of
   * this file may leave changed (an open footer panel), so the next case
   * starts as on a fresh mount. Runs first at every case's end.
   */
  endCase?: (app: Harness) => Promise<void>;
}

export function sharedMount(options: SharedMountOptions = {}): SharedMount {
  let shared: Harness | undefined;
  let slice: CaseSlice | undefined;
  let phase: TickerPhase | undefined;
  const boot = async (): Promise<Harness> => {
    const app = await startHarness(options);
    await app.fake.awaitStream("watchFeed");
    phase = tickerPhase(app);
    shared = app;
    displaceShared = async () => {
      displaceShared = undefined;
      shared = undefined;
      // The case's slice went with the page: nothing of it is left to end.
      slice = undefined;
      // THE STORAGE IS THE DISPLACING CASE'S: every slice clears its own at
      // its end, so what stands now is what the case arranged for its fresh
      // boot to read, which the shared page's stop must not wipe.
      const arranged = Object.entries<string>({ ...window.localStorage });
      await app.stop();
      for (const [key, value] of arranged) window.localStorage.setItem(key, value);
    };
    return app;
  };
  beforeAll(async () => {
    resetPageState();
    await boot();
  }, COLD_BOOT_TIMEOUT_MS);
  afterEach(async () => {
    await slice?.end();
    slice = undefined;
  });
  afterAll(async () => {
    await displaceShared?.();
  });
  const mount = async (): Promise<Harness> => {
    const app = shared ?? (await boot());
    if (slice === undefined && phase !== undefined) slice = await beginCase(app, phase, options.endCase);
    return app;
  };
  return Object.assign(mount, { owns: (h: Harness) => h === shared });
}

/** The page ticker's beat, as a shared mount's cases start on it. */
interface TickerPhase {
  /** Move to the start of a beat, then put the clock back at the epoch. */
  startCase(): Promise<void>;
}

/**
 * THE TICKER'S BEAT, KEPT FOR A SHARED MOUNT.
 *
 * The page ticker is one interval, started by its first subscriber
 * (src/clock.ts), and every count-up on the page redraws on its beat. A fresh
 * mount's cases start at the beat's start, so a case reading a count-up after
 * `tick(5_000)` reads the fifth beat. A long-lived page's beat is wherever its
 * mount left it, so each case first runs fake time to the next beat, then puts
 * the clock back at the epoch; the fake clock shifts every timer with it, so
 * the next beat is again one interval away, as on a fresh mount.
 */
function tickerPhase(app: Harness): TickerPhase {
  let lastBeat = Date.now();
  app.ctx.ticker.subscribe((nowMs) => {
    lastBeat = nowMs;
  });
  return {
    async startCase() {
      const intoBeat = (Date.now() - lastBeat) % DEFAULT_TICK_MS;
      if (intoBeat > 0) await vi.advanceTimersByTimeAsync(DEFAULT_TICK_MS - intoBeat);
      const shift = HARNESS_EPOCH_MS - Date.now();
      vi.setSystemTime(HARNESS_EPOCH_MS);
      lastBeat += shift;
    },
  };
}

/**
 * Stops the file's shared mount, when one stands, before a fresh mount takes
 * the document: one document holds one page.
 */
let displaceShared: (() => Promise<void>) | undefined;

/** What one case of a shared mount owns, and how its end returns it. */
interface CaseSlice {
  end(): Promise<void>;
}

/**
 * THE CASE'S SLICE: the rows it pushed, its daemon script and calls, the
 * panels it was handed, and a page clock and page state that start where a
 * fresh mount's would. The rows keep the turns the case gave them, so a row
 * still matches the turn the case's own submission minted.
 *
 * - The page clock is put back at the fixtures' epoch, at the same point of
 *   the page ticker's beat a fresh mount starts at (`tickerPhase`), so a
 *   case's relative times and count-ups read as they would on a fresh mount.
 * - The daemon's recorded calls and its script are the case's own: both are
 *   cleared as the case begins, so `fake.calls`, `fake.nextCall` and
 *   `fake.log` answer only what the case caused, and every rpc serves its
 *   default until the case scripts it; and the command panels the composer
 *   was handed (`panels`) start empty.
 * - At its end, every row it pushed is removed through the daemon's own
 *   removal (`FeedRow.removed`, as production retires a row), so the next case
 *   starts on an empty feed and every settle serializes only its own rows; and
 *   the page-local preferences and own-turn claims are cleared, as `stop()`
 *   clears them for a fresh mount.
 */
async function beginCase(
  app: Harness,
  phase: TickerPhase,
  endCase?: (app: Harness) => Promise<void>,
): Promise<CaseSlice> {
  const pushed = new Map<string, { workspace: string; feed: FeedKey; id: string; turn: string }>();
  const pushRow = app.fake.pushRow.bind(app.fake);
  app.fake.pushRow = (workspace: string, feed: FeedKey, row: FeedRow): void => {
    const id = row.id?.value ?? "";
    const key = `${workspace}\u0000${feed}\u0000${id}`;
    if (row.row.case === "removed") pushed.delete(key);
    else pushed.set(key, { workspace, feed, id, turn: row.turn?.value ?? "" });
    pushRow(workspace, feed, row);
  };
  app.fake.clearCalls();
  app.fake.resetScripts();
  app.panels.length = 0;
  await phase.startCase();
  return {
    async end() {
      await endCase?.(app);
      for (const own of pushed.values()) {
        pushRow(own.workspace, own.feed, removedRow({ id: feedId(own.id), turn: turnId(own.turn) }));
      }
      app.fake.pushRow = pushRow;
      await app.settle();
      forgetOwnTurns();
      try {
        window.localStorage.clear();
      } catch {
        // A jsdom without storage is fine: there is then nothing to clear.
      }
    },
  };
}

// pageSerial names each mounted app's page. A page id addresses ONE stream on
// the daemon, and a second stream for one id is refused, so two mounts in one
// file must not share one.
let pageSerial = 0;

async function mountApp(
  endpoint: Endpoint,
  options: HarnessOptions,
  fake?: FakeDaemon,
): Promise<MountedApp> {
  // `settle()` needs a way to hand the event loop back to Node so the
  // loopback round trip to the fake daemon can land; every scheduling
  // primitive on the page is about to become fake. This is NOT a sleep and
  // never waits for a duration: it is a zero-length yield, the only thing
  // that lets real socket I/O make progress between two microtask drains.
  // ON THE `setImmediate` CAPTURED AT MODULE EVALUATION (test/real-clock.ts):
  // taken here it was whatever stood at mount time, and a mount whose boot
  // was refused used to leave its fake clock installed, so the next mount
  // captured a FAKE one that only the clock's own advance ever ran.
  const yieldToIo = (): Promise<void> => new Promise<void>((resolve) => realSetImmediate(() => resolve()));

  // THE CLOCK STARTS WHERE THE FIXTURES LIVE. Every wire timestamp in
  // `fixtures.ts` is a small absolute epoch value (a queue at 3 s, a last
  // progress at 2 s), because a fixture that hard-codes "now" would rot. So
  // the page's clock is put ten seconds after the epoch rather than at the
  // real wall clock, where those same timestamps would read as fifty years
  // ago and every countdown would already have expired.
  // ANIMATION FRAMES ARE FAKED WITH THE REST, so a type-out runs on the same
  // clock as everything else and a case can run one to its end without
  // waiting real time (`finishTypeOuts`).
  vi.useFakeTimers({
    shouldAdvanceTime: true,
    now: HARNESS_EPOCH_MS,
    toFake: [
      "setTimeout",
      "clearTimeout",
      "setImmediate",
      "clearImmediate",
      "setInterval",
      "clearInterval",
      "Date",
      "requestAnimationFrame",
      "cancelAnimationFrame",
    ],
  });

  const { baseUrl, socketPath } = endpoint;
  const dispatcher = socketPath === undefined ? undefined : new Agent({ connect: { socketPath } });
  // `stop()` is idempotent (a test may stop explicitly and the afterEach stops
  // again), and undici throws on a second close, so the close is claimed once.
  let stopped = false;
  let dispatcherClosed = false;
  const closeDispatcher = async (): Promise<void> => {
    if (dispatcher === undefined || dispatcherClosed) return;
    dispatcherClosed = true;
    await dispatcher.close();
  };
  if (fake !== undefined) options.arrange?.(fake);

  installShell(document, options.webappBuild ?? HARNESS_WEBAPP_BUILD);
  const shell = shellElements(document);

  // jsdom's window carries no fetch; Node's global one reaches loopback.
  const inFlight: InFlight = { heads: new Set() };
  const transport = createDaemonTransport(baseUrl, {
    fetch: fetchAcceptingJsdomSignals(globalThis.fetch, inFlight, dispatcher),
  });
  const client = createAgentReplClient(transport);
  const ticker = createTicker();
  // MAIN.TS'S OWN ORDER: the topbar is mounted before any stream.
  const sink = createLocalFailures();
  filedFailures.clear();
  // THE PAGE'S FAILURES ARE READ FROM ITS SINK: each report is remembered by
  // arm, so a case reads what the page recorded rather than a surface.
  const failures: LocalFailures = {
    ...sink,
    report(kind) {
      filedFailures.set(kind.kind.case ?? "", kind);
      sink.report(kind);
    },
  };
  pageFailures = failures;
  const topbar = mountTopbar(shell.topbar, { focusLeft: pageFocusLeft() });
  const composerEnabled = options.composer === true;

  // THE REAL PAGE MUX, on purpose. This harness drives a REAL daemon, so its
  // page attaches `WatchPage` and every watch it mounts rides that one stream —
  // which is the only place in the suites where the multiplexing itself is
  // exercised end to end. Each mounted app takes its own page id, so two
  // harnesses in one file cannot collide on the daemon's page registry.
  const workspace = workspaceRef(options.workspaceId ?? WORKSPACE_ID, options.workspaceDir ?? WORKSPACE_DIR);
  const ctx = createAppContext({
    webappBuild: options.webappBuild ?? HARNESS_WEBAPP_BUILD,
    client,
    workspace,
    ticker,
    failures,
    // MAIN.TS'S OWN SEEN STATE, over the harness's own document.
    seen: createPageSeen(workspace.id, pagePresence()),
    composerEnabled,
    page: `harness-page-${(pageSerial += 1)}`,
  });

  // MAIN.TS'S OWN SINK, in main.ts's own order: the identity is bound and the
  // forwarding logger installed BEFORE the first component draws, so a record
  // emitted during boot travels the same path a record emitted later does.
  let clientLogger: ForwardingLogger | undefined;
  const installClientLogSink = (): void => {
    bindLogContext({
      connection_id: "harness-connection",
      workspace_id: ctx.workspace.id,
      workspace_dir: ctx.workspace.dir,
    });
    clientLogger = new ForwardingLogger(
      clientLogSink(() => client, { case: "workspace", value: ctx.workspace }),
      () => {},
      {},
      options.logLevel ?? "info",
    );
    setLogger(clientLogger);
  };
  if (options.clientLog === true) installClientLogSink();

  const panels: SubmitPromptCommandPanel[] = [];
  const gate = createComposerGate();
  const handles: Handle[] = [failures, topbar];

  /**
   * PRODUCTION'S OWN PANEL SINK (main.ts): the answer to a slash command is
   * DRAWN in the composer's area, replacing whatever panel stood there — a
   * panel answers one submission, not the conversation. The harness keeps the
   * panels it was handed as well, so a test can assert the callback and the
   * drawing separately.
   */
  const showPanel = (panel: SubmitPromptCommandPanel): void => {
    panels.push(panel);
    for (const stale of shell.composer.querySelectorAll(":scope > [data-panel]")) stale.remove();
    shell.composer.append(drawCommandPanel(panel, ctx));
  };

  // PRODUCTION'S OWN BOOT ORDER, and it is load-bearing: adoption comes before
  // any stream (a daemon still finishing its rendezvous refuses every
  // per-workspace rpc), and the lifecycle comes IMMEDIATELY after it, before
  // the first view mounts, so the `transferring_away` move hook is registered
  // before any refusal can carry that arm back.
  // MAIN.TS'S OWN BOOT PATH. A terminal adoption refusal throws
  // `AdoptionFailed`, main mints `boot_failed` from it, and NOTHING more is
  // mounted over a workspace this page could not adopt. The harness mirrors
  // that: it files the same failure, stops the daemon it started (no Harness is returned to
  // stop it later), and lets the throw reach the test.
  /**
   * THE PAGE LEAVES ITS DAEMON, as a closed tab does, and the clock goes back
   * to real. The page goes quiet BEFORE its daemon stops: the page's own
   * stream (`WatchPage`) is no mount's to dispose, so without this it outlives
   * the page, reads the daemon's stop as a transport failure, and reconnects
   * on backoff to a socket that no longer exists, on the next test's clock and
   * into the next test's log. A daemon this mount did not start is the
   * caller's to stop; the fake one it did start is stopped here, and the agent
   * holding its sockets is closed (a run leaves ~1600 of them otherwise).
   */
  const leave = async (): Promise<void> => {
    ctx.quiesce();
    await fake?.stop();
    await closeDispatcher();
    vi.useRealTimers();
  };

  try {
    await adoptAtBoot(ctx);
  } catch (err) {
    // The topbar is LEFT MOUNTED on purpose: its warning chip is the only
    // account of the failed boot a test can read.
    failures.report(bootFailed(err instanceof Error ? err.message : String(err)));
    await leave();
    throw err;
  }
  const newsDigest = mountNewsDigest(shell.newsDigest, ctx, { feedScroll: shell.feedScroll });
  handles.push(newsDigest);
  // MAIN.TS TIMES PROMPT ECHOES; the harness wires the same timing and reports
  // nowhere, since no test here reads the page's latencies.
  const promptEcho = createPromptEcho(() => Date.now(), () => undefined);
  handles.push({ dispose: installPromptEcho(promptEcho) });
  // THE MOVE, which the lifecycle records and the footer draws, as main.ts wires it.
  const workspaceMove = createWorkspaceMove();
  // THE RESTART, which the lifecycle raises and the footer draws, likewise.
  const restart = createRestartStanding();
  handles.push(startLifecycle(ctx, { restart, deployPulseHost: shell.sidebar, newsDigest, reveals: createRevealRelay(), promptEcho, workspaceMove }));

  const feed = mountFeed(shell.feed, ctx, {
    renderers: createRowRenderers(ctx),
    held: { host: shell.holdTray, editorIngress: createEditorIngressView() },
    composerFactory: composerEnabled
      ? (host, bubble) => mountComposer(host, ctx, { feed: bubble, gate, onPanel: showPanel })
      : undefined,
  });
  handles.push(feed);

  const footer = mountFooter(shell.footer, ctx, {
    selectDetachedWork: (id: FeedId) => feed.selectDetachedWork(id),
    presence: pagePresence(),
    editorNotices: createEditorNotices(),
    workspaceMove,
    restart,
  });
  handles.push(footer);
  // A HOVERED RESPONSE'S USAGE IS READ IN THE FOOTER, as main.ts wires it.
  handles.push({ dispose: installHoverStamp(shell.feed, (stamp) => footer.showHoverStamp(stamp), pageFocusLeft()) });
  // PROSE LINKS ROUTE as the boot routes them (main.ts hangs the same one
  // delegated interceptor over the feed's scroll zone).
  const removeProseLinkRouting = installProseLinkRouting(ctx, shell.feedScroll);
  handles.push({ dispose: removeProseLinkRouting });
  // The per-bubble composers close exactly as the boot's gate does: by the
  // footer's color (render-colors.json#composer_closed_colors).
  footer.onStatus((statusCase, substatusCase) =>
    gate.set(composerClosedFor(statusCase, substatusCase) ? "closed" : "open"),
  );

  const login = mountLoginOverlay(shell.loginOverlay, ctx, {
    terminalFactory: jsdomTerminalFactory,
  });
  handles.push(login);
  topbar.watch(ctx, { openLogin: (control) => login.open(control) });
  // THE RAIL DRAWS A PUSH ON ITS NEXT FRAME (sidebar.ts), and this harness
  // fakes the page's frames, so the rail's own are a queue `settle()` runs:
  // a push waiting for its frame is a DOM change that has not happened yet.
  const railFrames = frameQueue();
  handles.push(mountSidebar(shell.sidebar, ctx, { frame: railFrames.frame }));

  if (composerEnabled) {
    shell.composer.hidden = false;
    handles.push(mountComposer(shell.composer, ctx, { gate, onPanel: showPanel }));
  }

  const $ = (selector: string): HTMLElement | null => document.querySelector<HTMLElement>(selector);
  const $$ = (selector: string): HTMLElement[] => [...document.querySelectorAll<HTMLElement>(selector)];

  /**
   * Wait for the DOM to stop changing.
   *
   * A push travels an HTTP stream, a promise chain and possibly a ticker
   * before it becomes DOM, and no single flush covers all three. Settling on
   * "the markup stopped changing across two consecutive drains" waits for the
   * observable thing a test asserts on, and never sleeps a fixed interval.
   */
  /**
   * The markup, with THE CLOCKS MASKED.
   *
   * `shouldAdvanceTime` is on, so real seconds pass while `settle()` drains —
   * and a page holding a ticking row (a permission's "waiting 0s", a tool
   * call's "quiet for N", a cold gate's lapse) rewrites that one string every
   * real second. Under load a drain round can take longer than the gap between
   * two ticks, and a settle that compares raw markup then never sees four quiet
   * rounds in a row and fails a page that is in fact idle.
   *
   * Every such element marks itself `data-ticking` (src/feed/ticking.ts), so
   * their text is blanked in the comparison and nowhere else: a test that
   * asserts a clock moved still reads the live DOM, and any OTHER change — a
   * redraw, a new row, an attribute — still counts as the DOM moving.
   */
  const quietMarkup = (): string => quietMarkupOf(document.body);

  /**
   * A MUTATION OBSERVER IN FRONT OF THE MARKUP DIFF, purely as a fast path.
   *
   * The diff above is the definition of "the DOM moved" and stays the
   * definition — a component that redraws itself wholesale into byte-identical
   * markup (the sidebar, the footer and the tray all do, once a real second,
   * because they hold a relative time) has NOT moved as far as a test is
   * concerned, and only comparing the markup can tell you that.
   *
   * But it is O(the whole page) and it ran on every round of every settle:
   * profiled across the suite that was 6.8ms a round and HALF of all the time
   * the integration tests spent, nearly all of it answering "no" on a page
   * that nothing had touched.
   *
   * A `MutationObserver` answers "did anything touch the page at all" at O(the
   * changes), and when the answer is no the markup CANNOT have changed, so the
   * serialization is skipped and the previous string still stands. The diff
   * runs only on the rounds where something really did mutate. The verdict is
   * identical to the old one on every round; only the cost differs.
   */
  let touched = false;
  const observer = new MutationObserver(() => {
    touched = true;
  });
  observer.observe(document.body, {
    subtree: true,
    childList: true,
    attributes: true,
    characterData: true,
  });
  // NOT pushed onto `handles`: those are disposed by `disposeMounts()`, which
  // then settles to observe what the app's own teardown does. The observer has
  // to still be watching for that, so it is disconnected only by `stop()`.

  let lastMarkup = quietMarkup();
  /** Whether the masked markup differs from the last time this was asked. */
  const markupMoved = (): boolean => {
    // `takeRecords()` drains what the observer has queued but not yet
    // delivered, so a round never misses a change the NEXT round would hear
    // about — and a delivered callback has already set the flag.
    const pending = observer.takeRecords().length > 0;
    if (!touched && !pending) return false;
    touched = false;
    const current = quietMarkup();
    const moved = current !== lastMarkup;
    lastMarkup = current;
    return moved;
  };

  const settle = async (): Promise<void> => {
    let stable = 0;
    for (let round = 0; round < SETTLE_ROUND_CAP; round += 1) {
      await vi.advanceTimersByTimeAsync(0);
      await yieldToIo();
      for (let flush = 0; flush < 5; flush += 1) await Promise.resolve();
      railFrames.drain();
      // AN OUTSTANDING REQUEST IS WAITED FOR, NOT SPUN ON. A round used to
      // cost ~7ms of serialization, which made the round cap a wall-clock
      // allowance of ~400ms as a side effect, and a loopback unary under
      // parallel load always answered inside it. With the observer fast path
      // a quiet round costs ~1ms, sixty of them ~60ms, and a unary that took
      // longer — measured: the ClientLog flush in client-log.integration.test.ts,
      // 3 runs in 6 under a sibling suite's load — exhausted the cap on a page
      // that was merely waiting for its answer. So the round blocks on the
      // first head to land; the cap counts DOM churn, never the network.
      if (inFlight.heads.size > 0) await Promise.race(inFlight.heads);
      // An unanswered request is a change that has not happened YET, so a
      // quiet DOM with one outstanding is not settled — it is early.
      stable = !markupMoved() && inFlight.heads.size === 0 ? stable + 1 : 0;
      if (stable >= SETTLE_STABLE_ROUNDS) return;
    }
    // NON-CONVERGENCE IS A FAULT, NEVER A QUIET RETURN. A settle that gave up
    // silently is how a page that never stopped redrawing became "the element
    // was not drawn" fifty assertions later; throwing here names the real
    // fault at the moment it happens.
    throw new Error(
      `the DOM never stopped changing after ${SETTLE_ROUND_CAP} settle rounds; ` +
        `failure arms: [${harnessFailureArms().join(", ")}]; ` +
        `last markup: ${document.body.innerHTML.slice(0, SETTLE_DIAGNOSTIC_LIMIT)}`,
    );
  };

  const harnessFailureArms = (): string[] => filedFailureArms();

  const harness: MountedApp = {
    ctx,
    shell,
    feed,
    footer,
    login,
    panels,

    settle,
    installClientLogSink,
    async tick(ms) {
      await vi.advanceTimersByTimeAsync(ms);
      await settle();
    },
    async finishTypeOuts() {
      for (let frame = 0; document.querySelector(`[${TITLE_REVEALED_ATTRIBUTE}]`) !== null; frame += 1) {
        // A title types at no less than its pace's minimum, so a bound past
        // any title's length at that speed means the loop has stopped.
        if (frame >= TYPE_OUT_FRAME_CAP) {
          throw new Error(`a title type-out never ended within ${TYPE_OUT_FRAME_CAP} frames`);
        }
        await vi.advanceTimersByTimeAsync(TYPE_OUT_FRAME_MS);
      }
      await settle();
    },
    async disposeMounts() {
      for (const handle of [...handles].reverse()) handle.dispose();
      handles.length = 0;
      await settle();
    },
    async stop() {
      if (stopped) return;
      stopped = true;
      // THE PAGE LEAVES EVEN WHEN ITS TEARDOWN FAILS: the failure still
      // reaches the caller, and the next test still starts on a real clock
      // with no stream of this page left addressing anything.
      try {
        for (const handle of [...handles].reverse()) handle.dispose();
        // Draining clears the logger's timer, and the settle holds the page
        // until every request the teardown made has answered: each ClientLog
        // record, and each `UnsubscribePage` the disposed mounts sent. A
        // request still open when the daemon stops fails, and its failure is
        // reported through whatever logger the NEXT test has installed.
        clientLogger?.flush();
        await settle();
        // Stream cancellation in `leave` can itself log. Detach production's
        // sink only after it is drained so teardown diagnostics cannot address
        // a fake daemon that teardown has already stopped.
        if (clientLogger !== undefined) setLogger(new ForwardingLogger(async () => "accepted", () => {}));
        // A FRESH BROWSER PROFILE PER TEST. The webview-local preferences (R14 —
        // the open footer panel, the sidebar grouping, folds) live in
        // `localStorage`, which jsdom shares across every test in a file. Left
        // behind, one test's click decides what the NEXT test's page opens with,
        // which is a dependency between tests and not a fact about the app.
        // The page's claim on the turns IT submitted dies with the page, the
        // same way it does on a reload (R14: nothing is persisted).
        observer.disconnect();
        forgetOwnTurns();
        try {
          window.localStorage.clear();
        } catch {
          // A jsdom without storage is fine: there is then nothing to clear.
        }
        // The drawn mark is the page's, set once per page: a fresh page per test.
        document.documentElement.removeAttribute(CONVERSATION_DRAWN_ATTRIBUTE);
      } finally {
        await leave();
      }
    },

    $,
    $$,
    row: (id) => $(`[data-feed-row="${id}"]`),
    rowIds: (container) =>
      [...(container ?? document.body).querySelectorAll<HTMLElement>("[data-feed-row]")].map(
        (el) => el.dataset.feedRow ?? "",
      ),
    feedContainer: (id) => $(`[data-feed="${id ?? "root"}"]`),
    text: (selector) => $(selector)?.textContent?.trim(),
    texts: (selector) => $$(selector).map((el) => el.textContent?.trim() ?? ""),
    async click(selector) {
      const element = $(selector);
      if (!element) throw new Error(`nothing to click at ${selector}`);
      element.click();
      await settle();
    },
    async clickElement(element) {
      element.click();
      await settle();
    },
    failureArms: () => filedFailureArms(),
    refusalArms: () => $$(".refusal[data-arm]").map((el) => el.dataset.arm ?? ""),
  };

  await settle();
  // A BOOTED PAGE HAS ITS CONVERSATION ON SCREEN. The opening page is marked
  // drawn two animation frames after it is applied (conversation-drawn.ts),
  // and the frames are faked, so they are run here rather than left to land
  // inside whatever the case does next, where the mark's record would be read
  // as the case's own.
  for (let frame = 0; frame < CONVERSATION_DRAWN_FRAMES; frame += 1) {
    if (document.documentElement.hasAttribute(CONVERSATION_DRAWN_ATTRIBUTE)) break;
    await vi.advanceTimersByTimeAsync(TYPE_OUT_FRAME_MS);
  }
  await settle();
  return harness;
}
