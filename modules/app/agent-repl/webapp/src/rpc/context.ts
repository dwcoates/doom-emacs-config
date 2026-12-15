/**
 * AppContext — the one bag of app-wide capabilities every component mount
 * receives, and the ONLY thing they share.
 *
 * The webapp is a stateless renderer, so there is no store here and no view
 * state: what a component needs from the app is the client to call, the
 * workspace to address, a clock to tick on, and somewhere to report its own
 * machinery failing.
 *
 * THE CLIENT IS FIXED FOR THE LIFE OF THE PAGE. WatchWebWorkspace's
 * `transferred` push does NOT hand this page a new daemon to adopt: a
 * successor on another loopback port is a different ORIGIN, so re-pointing the
 * webview is the HOST's job (it reloads the view at the new address) and this
 * page's job is to stop talking. There is deliberately no way to swap the
 * client here — the machinery for it would be machinery for a handover this
 * end never performs.
 *
 * WHICH IS WHY THE CONTEXT CAN GO QUIET instead. `quiesce()` is that stop,
 * made structural rather than hoped for: `callUnary` refuses locally while it
 * holds, and every registered stream cancels itself through `onQuiesced` with
 * no reconnect. A page that merely stopped drawing would still be firing verbs
 * at a daemon that has handed the workspace away, and every one of them would
 * come back as a refusal the user did nothing to cause.
 *
 * EVERY STREAM REOPEN AND EVERY UNARY CALL ON THE PAGE WAITS BEHIND THE
 * IN-PLACE ADOPTION, except `AdoptWebWorkspace` itself. A successor refuses
 * every per-workspace rpc `not_yet_adopted` until the adoption it holds
 * completes, and at a handover the page's streams end (the incumbent's
 * promotion) and reopen on the shared address, which the successor now
 * answers, while the page's `AdoptWebWorkspace` may still be held there; a
 * unary call the page issues meanwhile (a hidden page's trim, a click) goes
 * to the same successor. The lifecycle holds the adoption latch
 * (`holdForAdoption`) from the move until that call answers
 * (`adoptionSettled`), and every reopen and every unary call (`callUnary`)
 * made while it is held waits on it (`awaitAdopted`) before it sends
 * anything; a unary call made with none held (`isAdopting`) goes out in the
 * same synchronous step. The ordering makes
 * the latch sound: the `transferred` push and the ends of the page's
 * subscriptions ride the page's one stream in order, so the page starts
 * adopting before any subscription of the workspace ends. `AdoptWebWorkspace`
 * is the one unary the latch never holds (`callUnary`'s `isAdoption`), since
 * the latch waits for its answer.
 */
import type { StreamCostMeter } from "../stream-cost.js";
import type { WorkspaceRef } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import type { Ticker } from "../clock.js";
import type { FailureSink } from "../failure/sink.js";
import type { PageSeen } from "../page-seen.js";
import { createListeners } from "../listeners.js";
import { createLogger } from "../log.js";
import type { AgentReplClient } from "./client.js";
import type { DaemonOrigin } from "./daemon-origin.js";
import { startPageStreams, type PageDocumentInit, type PageStreams, type PageStreamContext } from "./page-streams.js";

const log = createLogger("webapp.rpc.context");

/**
 * What talking to the daemon takes, with no workspace in it: the client, the
 * one standing stream, the clock, where failures go, and the quiet switch.
 * The webhost holds one of these for the sidebar it draws, which shows every
 * workspace and owns none; a workspace page's AppContext is one of these plus
 * its workspace.
 */
export interface DaemonContext {
  /** The webapp build this page runs (DaemonContextInit.webappBuild). */
  readonly webappBuild: string;
  /** The daemon client as of NOW; re-read it per call, never cache it. */
  readonly client: AgentReplClient;
  /**
   * The page's ONE standing stream, which every watch on this page rides.
   *
   * A browser holds about six connections per host over HTTP/1.1 and a
   * server-streaming call pins one for its whole life, so a page that opened a
   * stream per view ran out — silently, with the calls past the cap queued
   * forever rather than refused. Nothing here opens a stream of its own any
   * more; see page-streams.ts for what that cost when it did.
   */
  readonly streams: PageStreams;
  /** The shared one-second clock; components subscribe, never setInterval. */
  readonly ticker: Ticker;
  /** Where a component reports its OWN machinery failing. */
  readonly failures: FailureSink;
  /**
   * Stop talking to this daemon. Idempotent, and one-way: nothing lifts it,
   * because nothing on this page can give the workspace a daemon back.
   *
   * Every subsequent `callUnary` refuses locally and every registered stream
   * cancels itself, so nothing this page holds keeps addressing a daemon that
   * has released the workspace. The stream-cost meter's window timer stops
   * with them: with no stream left there is no cost to state, and a timer left
   * running would outlive the page that armed it.
   */
  quiesce(): void;
  /** Whether the page has gone quiet. */
  isQuiesced(): boolean;
  /**
   * Run FN the first time the page goes quiet. Returns its unsubscriber.
   *
   * This is the STREAM REGISTRY's half of quiescing: `watchStream` subscribes
   * each handle here, so "cancel every registered stream" is one call rather
   * than a list every caller has to remember to keep.
   */
  onQuiesced(fn: () => void): () => void;
  /**
   * Run FN every time the daemon this context dials moves. See
   * StreamContext.onDaemonMoved.
   */
  onDaemonMoved(fn: () => void): () => void;
  /**
   * Announce that a stream frame arrived and could be read.
   *
   * THE LINK BEING UP IS A PAGE-WIDE FACT, and only the stream loops can
   * observe it. The lifecycle's restarting notice comes down when the daemon
   * is answering again — from ANY stream, since a bounce takes them all — so
   * the observation is published here rather than on one component's handle.
   */
  notePush(): void;
  /** Run FN on every frame any stream reads. Returns its unsubscriber. */
  onPush(fn: () => void): () => void;
  /**
   * Announce that a stream which had dropped is reading frames again: the link
   * came back. See StreamContext.noteLinkRestored.
   */
  noteLinkRestored(): void;
  /** Run FN every time the link comes back. Returns its unsubscriber. */
  onLinkRestored(fn: () => void): () => void;
  /**
   * A client for the daemon at ADDRESS (`127.0.0.1:<port>`), the one a
   * handover refusal names as serving a workspace (sidebar/handover.ts). Only the web view host's context has it: the host's sidebar
   * shows every workspace, so it acts on each where it is served, while a
   * workspace page dials the daemon that served it for its whole life and is
   * never handed another.
   */
  readonly clientAt?: (address: string) => AgentReplClient;
  /**
   * Record one frame's main-thread cost. See StreamContext.noteStreamCost.
   */
  noteStreamCost(stream: string, ms: number): void;
  /**
   * Mark that an in-place adoption is being answered: every stream reopen
   * waits (`awaitAdopted`) until `adoptionSettled`. A second hold while one
   * stands is the same hold.
   */
  holdForAdoption(): void;
  /**
   * Release the adoption hold, whether the adoption succeeded or failed (a
   * page whose adoption failed goes quiet anyway). A no-op with no hold.
   */
  adoptionSettled(): void;
  /**
   * Whether an in-place adoption is being answered now. Set synchronously at
   * the `transferred` push, so `callUnary` reads it right before sending and
   * waits only when it says yes.
   */
  isAdopting(): boolean;
  /**
   * Resolve at once when no adoption is held, else when it settles or SIGNAL
   * aborts; with no SIGNAL, only when it settles. RPC names the waiting
   * stream or call in the log. See StreamContext.awaitAdopted.
   */
  awaitAdopted(signal: AbortSignal | undefined, rpc?: string): Promise<void>;
}

/** A workspace page's context: the daemon context, plus the workspace it shows. */
export interface AppContext extends DaemonContext {
  /** The workspace every request on this page is addressed to. */
  readonly workspace: WorkspaceRef;
  /**
   * Whether a reader can see this page now (page-seen.ts). Work only a reader
   * would notice, a type-out say, is skipped while it says no.
   */
  readonly seen: PageSeen;
  /**
   * Whether the browser-local dev composer is on (`&composer=1`). Production
   * runs composer-less: the root composer is host-native (Emacs).
   */
  readonly composerEnabled: boolean;
}

/** What a daemon context is built from. */
export interface DaemonContextInit {
  client: AgentReplClient;
  ticker: Ticker;
  failures: FailureSink;
  /**
   * This page's own id, which its one standing stream is registered under.
   *
   * It is the connection id the logs already correlate by: a page and its
   * stream are the same thing to the daemon, and two identities for one page
   * would be two things to line up in a log that already lines one up.
   */
  page: string;
  /**
   * The webapp build this page runs (webapp-build.ts). A daemon that states
   * another on the page's attach (PageAttached.webapp_build) is one this page
   * subscribes nothing from until it is reloaded onto it (page-streams.ts).
   */
  webappBuild: string;
  /**
   * Which document this is, as its page stream states it
   * (WatchPageRequest.document). One of Emacs's own web views sets `webhost`:
   * the webapp build it was loaded from and the host's reload generation, so a
   * deploy that built another reloads it and can tell one that has not
   * reloaded yet from one that ignored the reload. A workspace page's context
   * sets `workspacePage` itself (createAppContext), so the daemon counts the
   * page's view as held for as long as its stream stands.
   */
  document?: PageDocumentInit;
  /**
   * The page's stream, for a test that drives ONE component's watch against a
   * scripted client. Production leaves it unset and gets the real one, opened
   * here; a substitute cannot reach production because nothing but a test
   * passes it.
   */
  streams?: PageStreams;
  /**
   * Where each stream frame's cost is recorded (stream-cost.ts). main.ts
   * passes the page's meter; a test that is not about the cost passes none.
   */
  costs?: StreamCostMeter;
  /**
   * The movable daemon origin the client's transport reads, set by the web
   * view host's and the sidebar page's contexts alone (host/document.ts): its moves reopen every
   * standing stream at the daemon now named. Unset on every workspace page,
   * whose daemon is its own origin for its whole life.
   */
  daemon?: DaemonOrigin;
  /** See DaemonContext.clientAt; set by the web view host's context alone. */
  clientAt?: (address: string) => AgentReplClient;
  /**
   * Whether a reader can see this page now (page-seen.ts): a page whose stream
   * ended while unseen attaches again only once it is seen (page-streams.ts).
   * Unset on the web view host's context, which a reader always sees.
   */
  seen?: PageSeen;
}

/** What a workspace page's context is built from. */
export interface AppContextInit extends DaemonContextInit {
  workspace: WorkspaceRef;
  /**
   * The Emacs process whose web view holds this page, off the page's address
   * (`&editor=`), stated on the page's stream so the daemon counts the view
   * against that editor's own reports. Undefined from an Emacs of a build
   * before it.
   */
  editor?: string;
  /** The page's seen state; main.ts builds it over the page's own document. */
  seen: PageSeen;
  composerEnabled: boolean;
}

/**
 * Build the context main.ts hands to every mount, and OPEN THE PAGE'S ONE
 * STANDING STREAM as part of building it.
 *
 * The stream is opened HERE rather than by the caller because a context without
 * one cannot serve a single view: every watch on this page rides it. Building
 * them together means there is no window in which a mount could find a context
 * whose stream has not been asked for.
 */
export function createAppContext(init: AppContextInit): AppContext {
  return {
    ...createDaemonContext({
      ...init,
      document: {
        case: "workspacePage",
        value: { workspace: init.workspace, ...(init.editor === undefined ? {} : { editor: { value: init.editor } }) },
      },
    }),
    workspace: init.workspace,
    seen: init.seen,
    composerEnabled: init.composerEnabled,
  };
}

/**
 * Build a daemon context, and OPEN ITS ONE STANDING STREAM as part of building
 * it, for the same reason `createAppContext` gives.
 */
export function createDaemonContext(init: DaemonContextInit): DaemonContext {
  let quiesced = false;
  const quietListeners = createListeners();
  const pushListeners = createListeners();
  const restoredListeners = createListeners();
  /** Whether an in-place adoption is being answered (holdForAdoption). */
  let adopting = false;
  const adoptedListeners = createListeners();
  const base = {
    webappBuild: init.webappBuild,
    client: init.client,
    ticker: init.ticker,
    failures: init.failures,
    ...(init.clientAt === undefined ? {} : { clientAt: init.clientAt }),
    quiesce(): void {
      if (quiesced) return;
      quiesced = true;
      // No workspace fields on the record: `bindLogContext` already carries
      // this page's workspace on every line, and restating half of that pair
      // is what the logger's own field validation refuses.
      log.info("the page is going quiet; nothing more will be sent on this client", {
        operation: "rpc.context-quiesce",
      });
      // A listener cancelling its stream unsubscribes itself here.
      quietListeners.notify();
      init.costs?.dispose();
    },
    isQuiesced(): boolean {
      return quiesced;
    },
    notePush(): void {
      pushListeners.notify();
    },
    onPush(fn: () => void): () => void {
      return pushListeners.add(fn);
    },
    noteStreamCost(stream: string, ms: number): void {
      init.costs?.record(stream, ms);
    },
    noteLinkRestored(): void {
      restoredListeners.notify();
    },
    onLinkRestored(fn: () => void): () => void {
      return restoredListeners.add(fn);
    },
    onDaemonMoved(fn: () => void): () => void {
      // A PAGE'S DAEMON IS ITS OWN ORIGIN and never moves; only the web view
      // host's movable origin does.
      return init.daemon?.onMoved(fn) ?? ((): void => undefined);
    },
    holdForAdoption(): void {
      adopting = true;
    },
    isAdopting(): boolean {
      return adopting;
    },
    adoptionSettled(): void {
      if (!adopting) return;
      adopting = false;
      adoptedListeners.notify();
    },
    awaitAdopted(signal: AbortSignal | undefined, rpc?: string): Promise<void> {
      if (!adopting || signal?.aborted === true) return Promise.resolve();
      // The rpc's name rides the record's context as the template's value.
      if (rpc === undefined) {
        log.debug("a call waits for the page's in-place adoption to answer", { operation: "rpc.awaits-adoption" });
      } else {
        log.debug("{rpc} waits for the page's in-place adoption to answer", { operation: "rpc.awaits-adoption" }, { rpc });
      }
      return new Promise<void>((resolve) => {
        const done = (): void => {
          unsubscribe();
          signal?.removeEventListener("abort", done);
          resolve();
        };
        const unsubscribe = adoptedListeners.add(done);
        signal?.addEventListener("abort", done, { once: true });
      });
    },
    onQuiesced(fn: () => void): () => void {
      // A subscriber arriving AFTER the page went quiet is told at once, or a
      // stream opened during the window would stand forever waiting for an
      // event that has already happened.
      if (quiesced) {
        fn();
        return () => undefined;
      }
      return quietListeners.add(fn);
    },
  };
  // The stream subscribes to `onQuiesced` and reports through `failures` off
  // this same object, so it is opened once the rest of the context exists and
  // handed back on the finished one.
  const streams: PageStreams =
    init.streams ?? startPageStreams(base satisfies PageStreamContext, init.page, { document: init.document, seen: init.seen });
  return { ...base, streams };
}
