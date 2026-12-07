/**
 * THE REAL STYLESHEET, INSTALLED INTO A TEST'S DOCUMENT.
 *
 * WHY A TEST WOULD WANT IT. Almost every drawing test here asserts CLASSES,
 * which is the right unit: the class is what the drawing code decides. But a
 * class only means something if the stylesheet lets it win, and the cascade is
 * decided by the WHOLE file rather than by the rule an author was looking at.
 * A screenshot of the real topbar caught exactly that gap — the context figure
 * carried `.tone-yellow` and was painted grey, because a later single-class
 * rule set `color` on the same element and the earlier tone rule lost. The
 * class assertion passed the whole time.
 *
 * WHAT IT CAN AND CANNOT SAY. jsdom resolves the cascade — selector matching,
 * specificity and source order — so "which declaration wins" is answerable
 * here. It does NOT resolve custom properties, so the winning value comes back
 * as the literal `var(--async)` rather than a color. That is enough, and it is
 * also the honest assertion: the token is the vocabulary the app is written in,
 * and pinning the resolved hex would pin the theme instead of the register.
 *
 * Reading the stylesheet's TEXT (its rules, a keyframes or media block) is a
 * rule over the source, not a drawing test: those readers are
 * `rules/stylesheet-text.ts`.
 */
import stylesheet from "../src/styles.css?raw";

/**
 * Install `src/styles.css` into the current document, and answer a teardown
 * that removes it. Call it inside the test that needs it, never globally: a
 * suite that does not ask about paint should not pay to parse the file.
 */
export function installStylesheet(): () => void {
  const style = document.createElement("style");
  style.textContent = stylesheet;
  document.head.append(style);
  return () => style.remove();
}

/**
 * The declaration the cascade actually hands `property` on `el`, with the real
 * stylesheet installed. Custom properties are returned unresolved, by design.
 */
export function cascadedValue(el: Element, property: string): string {
  return window.getComputedStyle(el).getPropertyValue(property).trim();
}

/**
 * The declaration the cascade hands `property` on an element of CHILD-CLASS
 * placed inside an element of PARENT-CLASS, mounted through `inDocument` so
 * both the pair and the stylesheet come down afterwards.
 */
export function cascadedValueIn(parentClass: string, childClass: string, property: string): string {
  const parent = document.createElement("div");
  parent.className = parentClass;
  const child = document.createElement("span");
  child.className = childClass;
  parent.append(child);
  return inDocument(parent, () => cascadedValue(child, property));
}

/**
 * Run CHECK against DRAWN mounted in the sidebar rail (`#ws-sidebar`) with the
 * real stylesheet installed, and take both down afterwards, even when CHECK
 * throws. Every sidebar paint assertion goes through this, so a test cannot
 * leave a rail or a stylesheet behind for the next one.
 */
export function inRail<T>(drawn: HTMLElement, check: (rail: HTMLElement) => T): T {
  const rail = document.createElement("div");
  rail.id = "ws-sidebar";
  rail.appendChild(drawn);
  return inDocument(rail, check);
}

/**
 * Run CHECK against DRAWN mounted in the document with the real stylesheet
 * installed, and take both down afterwards, even when CHECK throws. Every paint
 * assertion that mounts an element goes through this (the rail's through
 * `inRail`), so none can leave an element or a stylesheet behind for the next.
 */
export function inDocument<T>(drawn: HTMLElement, check: (drawn: HTMLElement) => T): T {
  const teardown = installStylesheet();
  document.body.appendChild(drawn);
  try {
    return check(drawn);
  } finally {
    drawn.remove();
    teardown();
  }
}

/**
 * Parse the stylesheet once into the document, run the cascade over it once,
 * and take it straight down, answering how many rules the parse produced.
 */
function parseOnce(): number {
  const teardown = installStylesheet();
  try {
    cascadedValue(document.documentElement, "color");
    const sheets = document.styleSheets;
    return sheets[sheets.length - 1].cssRules.length;
  } finally {
    teardown();
  }
}

/**
 * THE COLD PARSE IS PAID HERE, ON IMPORT, NEVER INSIDE A CASE. jsdom parses
 * the sheet again on every install (it re-parses a `<style>` on each attach
 * and ignores a sheet's `disabled`, so a parsed sheet cannot be kept across
 * cases), and its CSS parser is cold the first time it reads this file's
 * ~490KB, as is its cascade the first time it matches against it. Measured
 * 2026-12-07 in jsdom 29.1.1 on a quiet host: the first install took 168ms
 * and every later one 23-26ms, the first `getComputedStyle` 35ms and every
 * later one 3-6ms; in a profiled run of
 * test/sidebar/folded-strike.test.ts the first case took 233ms and the rest
 * 23-37ms. Under a loaded host that first case took 1628ms, past the unit
 * suite's 850ms bound. A module's top level runs while vitest collects the
 * file, outside every test's and hook's bound, so the parse every case pays
 * and the cascade every case runs are warm ones. The value is the rule count
 * of that parse.
 */
export const coldParseRules = parseOnce();
