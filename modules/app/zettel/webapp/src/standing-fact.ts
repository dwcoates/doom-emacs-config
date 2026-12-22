/**
 * standing-fact — one fact the page holds for whoever draws it.
 *
 * Something hears a fact (the lifecycle hears a restart, the host hears the
 * editor) and something else draws it, and neither knows the other. What stands
 * between them is always the same three things: the fact as last heard, a way
 * to replace it, and the listeners told that it was. They were written out by
 * hand at every site; this is the one copy.
 *
 * EVERY SET NOTIFIES, whether or not the fact differs: raising the same notice
 * twice is two notices. A holder that skips an unchanged fact says so itself,
 * and each holder keeps its own log record, since only it can say what the fact
 * means.
 */
import { createListeners } from "./listeners.js";

/** A fact of type T, and the listeners told each time it is stated. */
export interface StandingFact<T> {
  /** The fact as last stated, or the initial one. */
  readonly current: () => T;
  /** State FACT, then tell every listener; they read it through `current`. */
  readonly set: (fact: T) => void;
  /** Be told every time the fact is stated; answers the unsubscribe. */
  readonly subscribe: (listener: () => void) => () => void;
}

/** A fact standing at INITIAL until something states another. */
export function createStandingFact<T>(initial: T): StandingFact<T> {
  let standing = initial;
  const listeners = createListeners();
  return {
    current: () => standing,
    set(fact) {
      standing = fact;
      listeners.notify();
    },
    subscribe: (listener) => listeners.add(listener),
  };
}
