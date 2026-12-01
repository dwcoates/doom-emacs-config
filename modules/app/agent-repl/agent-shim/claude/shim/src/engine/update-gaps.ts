/**
 * engine/update-gaps.ts — how long the vendor SDK is silent between two
 * consecutive messages while a prompt of the shim's runs
 * (proto/vocab/latencies.json `vendor_update_gap`).
 *
 * The footer reads `waiting` once the vendor has been silent past a threshold
 * (daemon footer `DefaultVendorSilence`); the distribution of these gaps, as
 * the daemon publishes it, says where that threshold sits among ordinary ones.
 *
 * A GAP IS COUNTED ONLY WHEN THE VENDOR ALONE CAUSED IT. It starts when a
 * prompt is handed to the vendor and at every vendor message after, and ends
 * at the next message. A gap an ask opened inside is the user's time and is
 * dropped ({@link askOpened}); the end of the turn ends the run of gaps, so
 * idle time between prompts is never a gap. The shim's keep-alive is not a
 * prompt and is never timed.
 */

/** Told one gap, in seconds, on the monotonic clock. */
export type GapObserver = (seconds: number) => void;

export class UpdateGaps {
  /** The monotonic millisecond the vendor was last heard from or handed a prompt; undefined while no prompt runs. */
  private since: number | undefined;
  /** An ask opened since {@link since}: the gap now running includes the user's time. */
  private askSpanned = false;

  constructor(
    private readonly observe: GapObserver,
    private readonly monoMs: () => number,
  ) {}

  /** A prompt was handed to the vendor. Starts a run of gaps unless one is already running. */
  promptSent(): void {
    this.since ??= this.monoMs();
  }

  /** An ask opened: the gap running now waits on the user, so it is not counted. */
  askOpened(): void {
    this.askSpanned = true;
  }

  /** A vendor message arrived while a prompt ran: ends the running gap and starts the next. */
  heard(): void {
    if (this.since === undefined) return;
    const now = this.monoMs();
    if (!this.askSpanned) this.observe(Math.max(0, now - this.since) / 1000);
    this.askSpanned = false;
    this.since = now;
  }

  /** The prompt's turn ended: no gap is running until the next prompt. */
  turnEnded(): void {
    this.since = undefined;
    this.askSpanned = false;
  }
}
