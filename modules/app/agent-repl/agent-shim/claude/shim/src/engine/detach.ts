/**
 * engine/detach.ts — letting go of a running session, for the shim that
 * replaces this one (shim.v1 DetachSession).
 *
 * THE CUT IS ONE INSTANT, and everything here exists to find it. The child's
 * lines are held behind a barrier line; once the message loop has read the
 * barrier, every message delivered before it is handled. A turn of the event
 * loop later no continuation is midway, so what the session holds then is a
 * whole state. If something in progress cannot be handed over at that instant,
 * delivery resumes and the next instant is tried, until the bound.
 *
 * A REFUSAL CHANGES NOTHING. The state is copied, the record flushed and the
 * child let go in that order, and a step that fails takes back the ones before
 * it. The one exception is a child that ended by itself meanwhile, which the
 * session then learns as it would have.
 *
 * NOTHING IS SERVED BETWEEN THE COPY AND THE OUTCOME ({@link SessionDetach.served}):
 * a verb that changed the session after its state was copied would be lost.
 */
import type { HeldChildControl, HeldChildCut } from "../sdk/held-child.js";
import { bindLog } from "../log.js";
import { settleable, type Settleable } from "./settleable.js";

const LOGGER = bindLog("shim.engine.detach", { component: "shim-engine-detach", operation: "shim.engine.detach" });

/**
 * How long a detach waits for an instant with nothing in progress that cannot
 * be handed over.
 *
 * IT BOUNDS A CHOICE, NOT AN OPERATION: past it the shim answers `busy` and
 * goes on serving, and the daemon asks again. What stands in the way is mostly
 * a hook's or a context reading's round trip, 571ms at the median (session.ts,
 * the context reading), so ten seconds spans many of them and is still well
 * inside the daemon's bound on the call.
 */
export const DETACH_BUSY_BOUND_MS = 10_000;

/** The pause between two looks for such an instant. */
const RECHECK_MS = 25;

/** What the session lets a detach see and do. */
export interface DetachHost {
  /** Why no detach is possible at all, or absence. */
  readonly refuses: () => "no_session" | undefined;
  /** What is in progress that cannot be handed over at this instant, or absence. */
  readonly blocker: () => string | undefined;
  /** The running child, or absence when this session's query has none that can be let go. */
  readonly child: () => HeldChildControl | undefined;
  /** The session's state at this instant, copied. */
  readonly copy: () => Buffer;
  /** Wait until the store has every row produced so far; answers how many it does not have. */
  readonly flush: () => Promise<number>;
  /** Write the copy and the child it belongs to for the next shim; answers where. */
  readonly write: (shape: string, copy: Buffer, cut: HeldChildCut) => string;
  /** The session is another shim's now: hold nothing of it. */
  readonly letGo: () => Promise<void>;
}

/** How a detach went. */
export type DetachOutcome =
  | { readonly kind: "detached"; readonly carryPath: string }
  | { readonly kind: "no_session"; readonly detail: string }
  | { readonly kind: "shape_differs"; readonly detail: string }
  | { readonly kind: "busy"; readonly detail: string }
  | { readonly kind: "handoff_failed"; readonly detail: string };

/** What the child's own control traffic holds open, or absence. An ask the gate holds is carried. */
export function controlBlocker(child: HeldChildControl, openAsks: number): string | undefined {
  const { ours, asks, theirs } = child.outstanding();
  if (ours.length > 0) return `${ours.length} request(s) of the shim's wait for the vendor's answer`;
  if (theirs.length > 0) return `${theirs.length} request(s) of the vendor's (a hook or a tool of the shim's) run in this process`;
  if (asks.length !== openAsks) return `the vendor waits on ${asks.length} ask(s) and the gate holds ${openAsks}`;
  return undefined;
}

/** One session's detach: at most one runs at a time, and at most one ever succeeds. */
export class SessionDetach {
  private running = false;
  /** Set from the copy until the outcome, and for good once the session is let go. */
  private handing: Settleable<void> | undefined;
  private barrier: { readonly token: string; readonly read: () => void } | undefined;
  private gone = false;

  constructor(
    private readonly host: DetachHost,
    private readonly boundMs: number = DETACH_BUSY_BOUND_MS,
  ) {}

  /** What a verb waits for before it touches the session, or absence. It rejects once the session is let go. */
  get served(): Promise<void> | undefined {
    if (this.gone) return Promise.reject(new Error("shim session: the session was handed to another shim"));
    return this.handing?.promise.then(() => this.served);
  }

  /** Resolves once no copied state waits on its outcome. */
  get settled(): Promise<void> {
    return this.handing?.promise ?? Promise.resolve();
  }

  /** Whether the session was let go. */
  get detached(): boolean {
    return this.gone;
  }

  /** The message loop read barrier TOKEN; one an abandoned hold wrote is nobody's. */
  barrierRead(token: string): void {
    if (this.barrier?.token !== token) return;
    this.barrier.read();
    this.barrier = undefined;
  }

  /** Let the session go for a successor that reads shape SUCCESSOR; OWN is what this build writes. */
  async detach(successor: string, own: string | undefined): Promise<DetachOutcome> {
    if (this.host.refuses() !== undefined || this.gone) return { kind: "no_session", detail: "no session is open on this shim" };
    if (own === undefined || own !== successor) {
      LOGGER.info({ own: own ?? "", successor }, "refused to detach: the successor reads another shape of state than this build writes");
      return { kind: "shape_differs", detail: `this shim writes state of shape ${own ?? "none"} and its successor reads ${successor}` };
    }
    if (this.running) return { kind: "busy", detail: "another detach of this session is running" };
    this.running = true;
    try {
      return await this.search(own);
    } finally {
      this.running = false;
    }
  }

  /** Try one instant after another until one can be handed over or the bound passes. */
  private async search(shape: string): Promise<DetachOutcome> {
    const beganMs = performance.now();
    const left = (): number => this.boundMs - (performance.now() - beganMs);
    let tried = 0;
    for (;;) {
      const child = this.host.child();
      if (child === undefined) {
        const detail = "the vendor child is not held outside this shim";
        LOGGER.error({ detail }, "cannot detach: the session's vendor child is not held outside this shim");
        return { kind: "handoff_failed", detail };
      }
      let blocker = this.host.blocker();
      if (blocker === undefined) {
        tried += 1;
        const heldMs = performance.now();
        const copied = await this.copyAtBarrier(child, left());
        if (copied.kind === "copied") {
          return this.handOver(child, shape, copied.state, { tried, searched_ms: Math.round(heldMs - beganMs), held_from_ms: heldMs });
        }
        if (copied.kind === "failed") return { kind: "handoff_failed", detail: copied.detail };
        blocker = copied.blocker;
      }
      if (left() <= 0) {
        LOGGER.info({ blocker, tried, bound_ms: this.boundMs }, "refused to detach: something in progress cannot be handed over");
        return { kind: "busy", detail: blocker };
      }
      await new Promise((resolve) => setTimeout(resolve, RECHECK_MS));
    }
  }

  /** Hold the child's lines, and copy the session once everything delivered before is handled. */
  private async copyAtBarrier(
    child: HeldChildControl,
    boundMs: number,
  ): Promise<
    | { readonly kind: "copied"; readonly state: Buffer }
    | { readonly kind: "blocked"; readonly blocker: string }
    | { readonly kind: "failed"; readonly detail: string }
  > {
    const reached = settleable<boolean>();
    this.barrier = { token: child.hold(), read: () => reached.resolve(true) };
    const timer = setTimeout(() => reached.resolve(false), Math.max(boundMs, RECHECK_MS));
    const read = await reached.promise;
    clearTimeout(timer);
    // THE NEXT TURN OF THE EVENT LOOP starts with no continuation pending, so
    // whatever is not a blocker below is settled, never midway.
    await new Promise((resolve) => setImmediate(resolve));
    const blocker = read ? this.host.blocker() : "the messages the vendor already sent are still being handled";
    if (blocker !== undefined) {
      this.barrier = undefined;
      child.release();
      return { kind: "blocked", blocker };
    }
    try {
      const state = this.host.copy();
      // THE SAME TICK: no verb runs between the copy and this.
      this.handing = settleable();
      return { kind: "copied", state };
    } catch (err) {
      child.release();
      const detail = `the session's state could not be copied: ${err instanceof Error ? err.message : String(err)}`;
      LOGGER.error({ cause: err }, "cannot detach: the session's state could not be copied");
      return { kind: "failed", detail };
    }
  }

  /** The state is copied: flush, cut, write, and let go, or take it all back. */
  private async handOver(
    child: HeldChildControl,
    shape: string,
    state: Buffer,
    search: { readonly tried: number; readonly searched_ms: number; readonly held_from_ms: number },
  ): Promise<DetachOutcome> {
    const { held_from_ms, ...found } = search;
    const steps: Record<string, number> = {};
    let stepMs = held_from_ms;
    const step = (name: string): void => {
      const now = performance.now();
      steps[`${name}_ms`] = Math.round(now - stepMs);
      stepMs = now;
    };
    let carryPath: string;
    step("copy");
    try {
      const unstored = await this.host.flush();
      step("flush");
      if (unstored > 0) throw new Error(`the store does not have ${unstored} row(s) of the session`);
      const cut = await child.cut();
      step("cut");
      try {
        carryPath = this.host.write(shape, state, cut);
      } catch (err) {
        await child.rejoin();
        throw err;
      }
      step("write");
    } catch (err) {
      child.release();
      this.handing?.resolve();
      this.handing = undefined;
      const detail = err instanceof Error ? err.message : String(err);
      LOGGER.error({ cause: err, ...found, ...steps }, "the session could not be let go; this shim took it back and serves on");
      return { kind: "handoff_failed", detail };
    }
    this.gone = true;
    this.handing?.resolve();
    this.handing = undefined;
    await this.host.letGo();
    step("let_go");
    LOGGER.info(
      { ...found, ...steps, held_ms: Math.round(performance.now() - held_from_ms), state_bytes: state.length, carry_path: carryPath },
      "let the session go; its vendor child runs on, held for the next shim",
    );
    return { kind: "detached", carryPath };
  }
}
