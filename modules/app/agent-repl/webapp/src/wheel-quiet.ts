/**
 * wheel-quiet — THE ONE WAY A PAGE MODULE LEARNS A WHEEL STREAM IS OVER.
 *
 * A wheel stream has no end event: a trackpad's scroll, its momentum tail and a
 * pinch that arrives as `ctrl`+wheel (WebKitGTK, Chromium) all just stop
 * sending. A module that must act once the stream is over (the walk's hold
 * letting go, a pinch committing its scale) counts animation frames with no
 * wheel in them, and calls the stream over once `WHEEL_QUIET_FRAMES` pass in a
 * row.
 *
 * The caller tells the count of every wheel (`wheeled`); the count itself only
 * runs frames. Counted in frames, not milliseconds, so a loaded main thread
 * that delays the frames delays the count with them.
 */
import { nextFrame } from "./frame.js";

/**
 * How many frames in a row must pass with no wheel event before the stream
 * counts as over. WebKit delivers wheel events at most once per rendering
 * update, a trackpad's momentum tail included (one coalesced event per frame
 * while it decays), so the stream's expected gap is ONE frame; three is three
 * times it. Every count reports the longest gap it saw (`longestGapFrames`),
 * which its caller records: the measurement this bound stands on.
 */
export const WHEEL_QUIET_FRAMES = 3;

/** What a count saw by the time the stream went quiet. */
export interface WheelQuietStats {
  /** Frames counted since `start`. */
  readonly framesWaited: number;
  /** The longest run of wheel-less frames a wheel broke: a gap inside the stream. */
  readonly longestGapFrames: number;
}

/** One frame count over a wheel stream. */
export interface WheelQuiet {
  /** A wheel arrived: the current quiet run is broken. */
  wheeled(): void;
  /** Start counting from zero; a wheel already told still breaks the first frame. */
  start(): void;
  /** Stop counting: a frame scheduled by an earlier count runs nothing. */
  cancel(): void;
  /** Forget a wheel told before now. */
  forget(): void;
  /** What the count has seen so far. */
  stats(): WheelQuietStats;
}

/** A count that calls ON_QUIET once the stream is over. FRAME is the frame seam a test runs by hand. */
export function createWheelQuiet(
  onQuiet: (stats: WheelQuietStats) => void,
  frame: (fn: () => void) => void = nextFrame,
): WheelQuiet {
  // Bumped whenever a count must stop, so a frame scheduled by an earlier
  // count runs nothing.
  let generation = 0;
  let wheeled = false;
  let quiet = 0;
  let waited = 0;
  let longestGap = 0;
  const count = (gen: number): void => {
    if (gen !== generation) return;
    waited += 1;
    if (wheeled) {
      // A quiet run a wheel broke is a gap INSIDE the stream: the figure the
      // quiet bound must stay above.
      longestGap = Math.max(longestGap, quiet);
      wheeled = false;
      quiet = 0;
    } else {
      quiet += 1;
    }
    if (quiet >= WHEEL_QUIET_FRAMES) {
      generation += 1;
      onQuiet({ framesWaited: waited, longestGapFrames: longestGap });
      return;
    }
    frame(() => count(gen));
  };
  return {
    wheeled: () => {
      wheeled = true;
    },
    start: () => {
      generation += 1;
      quiet = 0;
      waited = 0;
      longestGap = 0;
      const gen = generation;
      frame(() => count(gen));
    },
    cancel: () => {
      generation += 1;
    },
    forget: () => {
      wheeled = false;
    },
    stats: () => ({ framesWaited: waited, longestGapFrames: longestGap }),
  };
}
