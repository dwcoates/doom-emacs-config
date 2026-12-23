/**
 * THE DOCKED GATE TAKES THE INPUT WINDOW'S HEIGHT, ITS CONTENT CENTERED,
 * IN WEBKIT (owner request, 2026-10-13), AND GROWS ONLY WHILE A TALLER GATE
 * NEEDS IT (owner request, 2026-10-29).
 *
 * While a cold gate stands, its card is moved into `#gate-dock`
 * (src/feed/gate-dock.ts), the slot the hidden Emacs input window had. The
 * card, border included, is the bordered composer's height Emacs told
 * (--gate-dock-height), over one pixel of lift, and grows to
 * fit a taller gate; the card fills it, its title, token and model line and button row each centered on the
 * card's middle, and the spare height split evenly above the title and below
 * the buttons while the gaps between them stay what the undocked card draws.
 * jsdom lays nothing out, so this draws the card in the shape cold-gate.ts
 * draws it, in real headless WebKit over the real stylesheet, and measures.
 *
 * IN THE WEBHOST THE GATE IS THE WEBHOST'S (src/host/gate.ts, owner request
 * 2026-10-29): every case runs again over the webhost's `#webhost-gate`; and
 * a page in the webhost draws no standing gate of its own. A page on its own
 * (a browser tab) has no composer whose slot it could take, so its dock is
 * its card's own height, still growing to fit a taller gate.
 */
import { webkit, type Browser, type Page } from "playwright-core";
import { afterAll, beforeAll, describe, expect, it } from "vitest";
import { DOCK_FIT_ATTRIBUTE, DOCK_HEIGHT_PROPERTY, DOCK_PENDING_MIN_PIXELS, DOCK_STACK_MIN_PIXELS, DOCKED_CARD_CLASS } from "../../src/feed/gate-dock.js";
import { WEBHOST_GATE_ID } from "../../src/host/gate.js";
import { HOST_ROOT_CLASS } from "../../src/host/main.js";
import { pageStylesheet, webhostStylesheet } from "./stylesheets";

/** The bordered composer's height Emacs tells, in px. */
const TOLD_HEIGHT = 160;

/** The standing card, drawn as cold-gate.ts draws it; SUBMENU opens the compact submenu. */
function card(docked: boolean, submenu: boolean): string {
  const choices = ["haiku", "sonnet", "opus", "this session's model"]
    .map((m) => `<label class="cold-gate-choice"><input type="radio" name="m"><span>${m}</span></label>`)
    .join("");
  return `<div class="cold-gate${docked ? ` ${DOCKED_CARD_CLASS}` : ""}" data-state="standing">
    <div class="cold-gate-head"><span class="cold-gate-heading">Cold context</span><span class="cold-gate-since">last request 2h ago</span></div>
    <div class="cold-gate-context">Resuming re-reads <span class="cold-gate-tokens">412k</span> tokens with claude-opus.</div>
    <div class="cold-gate-actions">
      <div class="cold-gate-buttons"><ar-button class="cold-gate-compact">Compact</ar-button><ar-button class="cold-gate-clear">Clear</ar-button><ar-button class="cold-gate-direct">Pay and resume</ar-button></div>
      <div class="cold-gate-submenu"${submenu ? "" : " hidden"}><div class="cold-gate-submenu-label">Summarizer</div><div class="cold-gate-choices list-rows">${choices}</div><div class="cold-gate-submenu-label">Scope</div><div class="cold-gate-choices list-rows">${choices}</div><ar-button class="cold-gate-compact">Compact</ar-button></div>
      <div class="cold-gate-pending" hidden></div>
    </div>
  </div>`;
}

/** One element's box, in px. */
interface Box {
  top: number;
  bottom: number;
  center: number;
}

/** What one drawn card measured. */
interface Drawn {
  dockHeight: number;
  dockScrolls: boolean;
  card: Box & { height: number };
  dockTop: number;
  dockInnerHeight: number;
  head: Box;
  lead: Box;
  buttons: Box;
}

/** Draw CARD in the dock DOCK_ID (or, undocked, in the main column) and measure it. */
async function drawIn(page: Page, dockId: string, docked: boolean, submenu: boolean): Promise<Drawn> {
  return page.evaluate(
    ({ markup, docked, dockId }) => {
      const dock = document.getElementById(dockId)!;
      const inline = document.getElementById("inline")!;
      dock.innerHTML = docked ? markup : "";
      inline.innerHTML = docked ? "" : markup;
      dock.hidden = !docked;
      dock.scrollTop = 0;
      // The box of what the element DRAWS, not of the element: a full-width
      // block is centered on the card whatever its text does.
      const box = (el: Element): { top: number; bottom: number; center: number } => {
        const range = document.createRange();
        range.selectNodeContents(el);
        const r = range.getBoundingClientRect();
        return { top: r.top, bottom: r.bottom, center: (r.left + r.right) / 2 };
      };
      const c = (docked ? dock : inline).querySelector(".cold-gate")!;
      const d = dock.getBoundingClientRect();
      const cs = getComputedStyle(dock);
      return {
        dockHeight: d.height,
        dockScrolls: dock.scrollHeight > dock.clientHeight,
        card: (() => {
          const r = c.getBoundingClientRect();
          return { top: r.top, bottom: r.bottom, center: (r.left + r.right) / 2, height: r.height };
        })(),
        dockTop: d.top,
        // The laid-out height: `clientHeight` rounds to a whole pixel.
        dockInnerHeight: d.height - parseFloat(cs.paddingTop) - parseFloat(cs.paddingBottom),
        head: box(c.querySelector(".cold-gate-head")!),
        lead: box(c.querySelector(".cold-gate-context")!),
        buttons: box(c.querySelector(".cold-gate-buttons")!),
      };
    },
    { markup: card(docked, submenu), docked, dockId },
  );
}

/** Where the gate is docked: the page's own dock, or the webhost's gate. */
interface Dock {
  readonly name: string;
  readonly id: string;
  /** The document the dock is laid out in, the told height set where its owner sets it. */
  readonly html: string;
  /** Whether the webhost's stylesheet applies too. */
  readonly host: boolean;
}

const DOCKS: readonly Dock[] = [
  {
    name: "the webhost's gate",
    id: WEBHOST_GATE_ID,
    html: `<!doctype html><html class="${HOST_ROOT_CLASS}"><head></head><body><div class="webhost-frames"><div id="main-col"><div id="inline"></div></div></div><div id="${WEBHOST_GATE_ID}" style="${DOCK_HEIGHT_PROPERTY}: ${TOLD_HEIGHT}px" hidden></div></body></html>`,
    host: true,
  },
  {
    // A loaded page in Emacs docks its own gate in the slot Emacs told
    // (feed/gate-dock.ts `setGateDockSlot`).
    name: "a page's own dock in Emacs",
    id: "gate-dock",
    html: `<!doctype html><html><head></head><body><div id="main-col"><div id="inline"></div></div><div id="gate-dock" style="${DOCK_HEIGHT_PROPERTY}: ${TOLD_HEIGHT}px" hidden></div></body></html>`,
    host: false,
  },
];

describe.each(DOCKS)("the docked gate in WebKit, in $name", (where) => {
  let browser: Browser;
  let page: Page;
  const draw = (p: Page, docked: boolean, submenu: boolean): Promise<Drawn> => drawIn(p, where.id, docked, submenu);

  beforeAll(async () => {
    const css = where.host ? await webhostStylesheet() : await pageStylesheet();
    browser = await webkit.launch();
    page = await browser.newPage({ viewport: { width: 900, height: 700 } });
    await page.setContent(where.html);
    await page.addStyleTag({ content: css });
  });

  afterAll(async () => {
    await browser.close();
  });

  it("is the input window's height while the gate fits", async () => {
    const got = await draw(page, true, false);
    expect(got.card.height).toBeCloseTo(TOLD_HEIGHT, 1);
  });

  // Composers of 2 to 7 lines at a 15px line, and the edge of each fit.
  it.each(
    [32, 47, DOCK_STACK_MIN_PIXELS, 62, 77, DOCK_PENDING_MIN_PIXELS, 92, 107].flatMap((told) => [
      { told, pending: false },
      { told, pending: true },
    ]),
  )("is exactly a $told px composer, an answer in flight: $pending", async ({ told, pending }) => {
    await draw(page, true, false);
    const fit = told >= DOCK_PENDING_MIN_PIXELS ? null : told < DOCK_STACK_MIN_PIXELS ? "row" : "tight";
    const height = await page.evaluate(
      ({ id, property, attribute, fit, told, pending }) => {
        const dock = document.getElementById(id)!;
        const before = dock.style.getPropertyValue(property);
        dock.style.setProperty(property, `${told}px`);
        if (fit !== null) dock.setAttribute(attribute, fit);
        const line = dock.querySelector<HTMLElement>(".cold-gate-pending")!;
        line.textContent = "compacting";
        line.hidden = !pending;
        const measured = dock.querySelector(".cold-gate")!.getBoundingClientRect().height;
        dock.style.setProperty(property, before);
        dock.removeAttribute(attribute);
        return measured;
      },
      { id: where.id, property: DOCK_HEIGHT_PROPERTY, attribute: DOCK_FIT_ATTRIBUTE, fit, told, pending },
    );
    expect(height).toBeCloseTo(told, 1);
  });

  it("fills the dock with its card", async () => {
    const got = await draw(page, true, false);
    expect(got.card.height).toBeCloseTo(got.dockInnerHeight, 1);
  });

  it("centers the title on the card", async () => {
    const got = await draw(page, true, false);
    expect(got.head.center).toBeCloseTo(got.card.center, 0);
  });

  it("centers the token and model line on the card", async () => {
    const got = await draw(page, true, false);
    expect(got.lead.center).toBeCloseTo(got.card.center, 0);
  });

  it("centers the button row on the card", async () => {
    const got = await draw(page, true, false);
    expect(got.buttons.center).toBeCloseTo(got.card.center, 0);
  });

  it("keeps the button row centered while the compact submenu is open", async () => {
    const got = await draw(page, true, true);
    expect(got.buttons.center).toBeCloseTo(got.card.center, 0);
  });

  it("keeps the undocked card's gaps between title, line and buttons", async () => {
    const docked = await draw(page, true, false);
    const inline = await draw(page, false, false);
    const gaps = (d: Drawn): number[] => [d.lead.top - d.head.bottom, d.buttons.top - d.lead.bottom];
    expect(gaps(docked).map((g) => g.toFixed(1))).toEqual(gaps(inline).map((g) => g.toFixed(1)));
  });

  it("splits the spare height evenly above the title and below the buttons", async () => {
    const docked = await draw(page, true, false);
    const inline = await draw(page, false, false);
    const above = (d: Drawn): number => d.head.top - d.card.top;
    const below = (d: Drawn): number => d.card.bottom - d.buttons.bottom;
    const extraAbove = above(docked) - above(inline);
    const extraBelow = below(docked) - below(inline);
    expect(extraAbove).toBeGreaterThan(0);
    expect(extraAbove).toBeCloseTo(extraBelow, 0);
  });

  it("grows past the input window's height for a taller gate", async () => {
    const got = await draw(page, true, true);
    expect(got.dockHeight).toBeGreaterThan(TOLD_HEIGHT);
  });

  it("fits a taller gate without scrolling", async () => {
    const got = await draw(page, true, true);
    expect(got.dockScrolls).toBe(false);
  });

  it("shows a taller gate's top", async () => {
    const got = await draw(page, true, true);
    expect(got.card.top).toBeCloseTo(got.dockTop, 1);
  });

  it("stands at the input window's height once the submenu closes", async () => {
    await draw(page, true, true);
    const height = await page.evaluate((dockId) => {
      const dock = document.getElementById(dockId)!;
      dock.querySelector<HTMLElement>(".cold-gate-submenu")!.hidden = true;
      return dock.querySelector(".cold-gate")!.getBoundingClientRect().height;
    }, where.id);
    expect(height).toBeCloseTo(TOLD_HEIGHT, 1);
  });
});

describe("a page's own dock in WebKit", () => {
  let browser: Browser;
  let page: Page;

  beforeAll(async () => {
    const css = await pageStylesheet();
    browser = await webkit.launch();
    page = await browser.newPage({ viewport: { width: 900, height: 700 } });
    await page.setContent(
      `<!doctype html><html><head></head><body><div id="main-col"><div id="inline"></div></div><div id="gate-dock" hidden></div></body></html>`,
    );
    await page.addStyleTag({ content: css });
  });

  afterAll(async () => {
    await browser.close();
  });

  it("is its card's own height", async () => {
    const got = await drawIn(page, "gate-dock", true, false);
    expect(got.card.height).toBeCloseTo(got.dockInnerHeight, 1);
  });

  it("grows for a taller gate without scrolling", async () => {
    const short = await drawIn(page, "gate-dock", true, false);
    const tall = await drawIn(page, "gate-dock", true, true);
    expect([tall.dockHeight > short.dockHeight, tall.dockScrolls]).toEqual([true, false]);
  });

  it("shrinks the main column above a gate grown for its submenu, covering none of it", async () => {
    await drawIn(page, "gate-dock", true, true);
    const edges = await page.evaluate(() => ({
      colBottom: document.getElementById("main-col")!.getBoundingClientRect().bottom,
      dockTop: document.getElementById("gate-dock")!.getBoundingClientRect().top,
    }));
    expect(edges.colBottom).toBeLessThanOrEqual(edges.dockTop + 0.5);
  });
});
