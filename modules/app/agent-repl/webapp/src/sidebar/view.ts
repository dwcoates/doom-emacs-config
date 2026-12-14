/**
 * view — the sidebar's VIEW STATE, which is the DAEMON'S (owner rulings,
 * 2026-10-06): "the sidebar must look exactly the same in every workspace's
 * page".
 *
 * Every workspace has its own page, and each page draws the view the roster
 * push carries — a space's fold (`RosterOpenRow.children_fold`, on the
 * space's lead), a band section's fold (`RosterMergedSection.fold`,
 * `RosterBacklogSection.fold`, `RosterOpenSection.fold`) and a band section's
 * height (`RosterBacklogSection.height` and its siblings, `section-resize.ts`)
 * — so a change asked for in one page reaches every page on the same push.
 *
 * THE GESTURE IS INSTANT. A change the user asks for is painted on this page
 * at once and HELD until the wire agrees: a push drawn while the ask is in
 * flight still shows the asked value, so nothing flickers back. The hold ends
 * the moment a push carries the asked value, or when the ask fails — then
 * every copy is repainted from the wire, and the failure is drawn beside the
 * control by the verb runner.
 *
 * A held ask is identified by a TOKEN, so a second gesture on the same piece
 * while the first is in flight owns the hold: the first ask's failure cannot
 * release it.
 *
 * NOT VIEW STATE: a dropdown (a row's menu or detail popover) or a form open
 * mid-gesture is transient to the page that opened it, and never passes
 * through here.
 */
import { FOLDED_CLASS } from "./folded-class.js";
import { createLogger } from "../log.js";

const log = createLogger("webapp.sidebar.view");

/**
 * A piece of view state's value: a fold, collapsed or not; the merge queues,
 * shown or not; or a band section's height, its lines or null while it is
 * fitted.
 */
export type ViewValue = boolean | number | null;

/** Paint one copy of a piece of view state. */
export type ViewPaint<T extends ViewValue> = (value: T) => void;

/** The key a section's fold is held under. */
export function foldViewKey(sectionKey: string): string {
  return `fold:${sectionKey}`;
}

/** The key a band section's height is held under. */
export function heightViewKey(sectionKey: string): string {
  return `height:${sectionKey}`;
}

/** The attribute a section's fold control, its header, carries (`fold.ts`). */
export const FOLD_CONTROL_ATTRIBUTE = "data-section-fold";

/**
 * Say on a section, and on its OWN header, which way it stands.
 *
 * The header carries the state as `[data-section-fold][data-folded]`, so the
 * element that takes the gesture is also the one that reports it. Only the
 * section's own header is painted: the open-workspaces section holds whole
 * sections, whose headers answer their own folds.
 */
export function paintSectionFold(section: HTMLElement, folded: boolean): void {
  section.classList.toggle(FOLDED_CLASS, folded);
  for (const control of [...section.children].filter((child): child is HTMLElement => child.hasAttribute(FOLD_CONTROL_ATTRIBUTE))) {
    paintFoldControl(control, folded);
  }
}

/** One fold control, told which way its section stands. */
export function paintFoldControl(control: HTMLElement, folded: boolean): void {
  control.setAttribute("data-folded", folded ? "true" : "false");
}

/** A piece of the view as it stands: its last wire value, and whether an ask of this page is held. */
export interface ViewStanding {
  wire: ViewValue | undefined;
  asked: boolean;
}

/** What a drawn section reaches of the view: its copies, and the page's asks. */
export interface DrawnView {
  /**
   * The value KEY draws, given what the wire says, and track PAINT as one
   * copy of it (a repository's fold has two copies: its section and its
   * merged group).
   *
   * A held ask the wire now agrees with is released here.
   */
  track<T extends ViewValue>(key: string, wire: T, paint: ViewPaint<T>): T;
  /**
   * What the view stands at for KEY before the next push: the wire value last
   * drawn (undefined when none was), and whether this page's own ask is held.
   */
  standing(key: string): ViewStanding;
  /** Paint an asked value on every copy at once and hold it. Answers its token. */
  ask<T extends ViewValue>(key: string, value: T): number;
  /** The ask under TOKEN failed: release it and repaint from the wire. */
  abandon(key: string, token: number): void;
}

/**
 * The page's view of the daemon-held view state, with its asks in flight.
 *
 * EVERY COPY BELONGS TO A SCOPE (2026-10-15): the copies one drawn section
 * tracks live exactly as long as that section's drawing (`scope.ts`), so a
 * section a push leaves unchanged keeps its copies while a replaced one drops
 * its own. There is no copy outside a scope to drop wholesale.
 */
export interface SidebarView {
  /** `DrawnView.standing`. */
  standing(key: string): ViewStanding;
  /** `DrawnView.ask`. */
  ask<T extends ViewValue>(key: string, value: T): number;
  /** `DrawnView.abandon`. */
  abandon(key: string, token: number): void;
  /**
   * Paint every held ask on every copy again. A push drawn while an ask is in
   * flight draws rows from a wire that does not carry the ask yet, so the
   * roster calls this once it has drawn, and the rows beneath a held fold
   * stand as the gesture painted them.
   */
  repaintHeld(): void;
  /** A scope for the copies one drawn section tracks. */
  scope(): ViewScope;
}

/** The copies one drawn section tracks, dropped together. */
export interface ViewScope {
  /** `DrawnView.track`, the copy belonging to this scope. */
  track<T extends ViewValue>(key: string, wire: T, paint: ViewPaint<T>): T;
  /** Drop every copy this scope tracked. */
  dispose(): void;
}

/** A value asked for and not yet carried by a push. */
interface HeldAsk {
  token: number;
  value: ViewValue;
}

export function createSidebarView(): SidebarView {
  const wire = new Map<string, ViewValue>();
  const held = new Map<string, HeldAsk>();
  const copies = new Map<string, Array<{ scope: number; paint: ViewPaint<ViewValue> }>>();
  let nextToken = 1;
  let nextScope = 1;

  const paintCopies = (key: string, value: ViewValue): void => {
    for (const copy of copies.get(key) ?? []) copy.paint(value);
  };

  const dropScope = (scope: number): void => {
    for (const [key, list] of copies) {
      const kept = list.filter((copy) => copy.scope !== scope);
      if (kept.length === 0) copies.delete(key);
      else copies.set(key, kept);
    }
  };

  const trackIn = <T extends ViewValue>(scope: number, key: string, value: T, paint: ViewPaint<T>): T => {
    wire.set(key, value);
    copies.set(key, [...(copies.get(key) ?? []), { scope, paint: paint as ViewPaint<ViewValue> }]);
    const ask = held.get(key);
    if (ask === undefined) return value;
    if (ask.value === value) {
      held.delete(key);
      log.debug("a roster push carried the view this page asked for", {
        operation: "sidebar.view.reconciled",
        context: { key, value },
      });
      return value;
    }
    return ask.value as T;
  };

  return {
    standing: (key) => ({ wire: wire.get(key), asked: held.has(key) }),
    ask<T extends ViewValue>(key: string, value: T): number {
      const token = nextToken++;
      held.set(key, { token, value });
      paintCopies(key, value);
      return token;
    },
    abandon(key: string, token: number): void {
      if (held.get(key)?.token !== token) return;
      held.delete(key);
      const value = wire.get(key);
      if (value === undefined) {
        // A piece of the view is only reachable by a gesture once a push has
        // drawn it, and drawing it is what records its wire value: an ask on a
        // key never drawn is a caller defect, not a state to paint around.
        log.error("a failed view change names a piece no push ever drew", {
          operation: "sidebar.view.unknown-key",
          context: { key },
        });
        throw new Error(`sidebar view: no wire value is recorded for ${key}`);
      }
      paintCopies(key, value);
    },
    repaintHeld(): void {
      for (const [key, ask] of held) paintCopies(key, ask.value);
    },
    scope(): ViewScope {
      const id = nextScope++;
      return {
        track: (key, value, paint) => trackIn(id, key, value, paint),
        dispose: () => dropScope(id),
      };
    },
  };
}
