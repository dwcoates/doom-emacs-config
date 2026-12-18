/**
 * frame — THE ONE WAY A PAGE MODULE WAITS FOR THE NEXT ANIMATION FRAME.
 *
 * Every module that takes a frame scheduler as a seam (so a test can run the
 * frame by hand) defaults it to this: FN runs at the next frame, before it
 * paints, and is handed nothing. The frame's timestamp is dropped on purpose,
 * so no caller comes to depend on an argument its test double never passes.
 *
 * A module drawing into a view that may have no frames at all (an iframe's
 * window, a test host) reads `requestAnimationFrame` off that view instead,
 * and owns the case where it is missing (type-out.ts, bubble/body.ts).
 */

/** Run FN at the next animation frame. */
export function nextFrame(fn: () => void): void {
  requestAnimationFrame(() => fn());
}

/**
 * THE ONE WAY A MODULE COALESCES A BURST INTO ONE FRAME: answers an ask that
 * runs FN at the next FRAME, once, however many times it is asked before that
 * frame starts. An ask made while FN runs is the next frame's, so FN always
 * reads the newest state at the frame it runs in.
 */
export function oncePerFrame(frame: (fn: () => void) => void, fn: () => void): () => void {
  let asked = false;
  return () => {
    if (asked) return;
    asked = true;
    frame(() => {
      asked = false;
      fn();
    });
  };
}
