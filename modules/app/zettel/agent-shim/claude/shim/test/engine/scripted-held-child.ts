/**
 * A held vendor child a suite drives by hand (sdk/held-child.ts,
 * `HeldChildControl`), for what the engine does with one. The child itself is
 * test/sdk/held-child.test.ts's subject.
 */
import type { HeldChildControl, HeldChildCut, HeldChildRef, OutstandingControl } from "../../src/sdk/held-child.js";

export class ScriptedHeldChild implements HeldChildControl {
  /** What the engine asked of it, in order. */
  readonly asked: ("hold" | "release" | "cut" | "rejoin")[] = [];
  /** The control requests nobody has answered. */
  waiting: OutstandingControl = { ours: [], asks: [], theirs: [] };
  /** Refuse the cut with this. */
  cutFails: Error | undefined;
  private holds = 0;

  constructor(
    readonly ref: HeldChildRef,
    /** Told each barrier's token as the child is held: hand it to the message loop, or keep it. */
    private readonly onBarrier: (token: string) => void,
  ) {}

  hold(): string {
    this.asked.push("hold");
    this.holds += 1;
    const token = `barrier-${this.holds}`;
    // AFTER hold() ANSWERED, as a line written to a stream is read later.
    setImmediate(() => this.onBarrier(token));
    return token;
  }

  release(): void {
    this.asked.push("release");
  }

  outstanding(): OutstandingControl {
    return this.waiting;
  }

  cut(): Promise<HeldChildCut> {
    this.asked.push("cut");
    if (this.cutFails !== undefined) return Promise.reject(this.cutFails);
    return Promise.resolve({ child: this.ref, undelivered: Buffer.from("left") });
  }

  rejoin(): Promise<void> {
    this.asked.push("rejoin");
    return Promise.resolve();
  }
}
