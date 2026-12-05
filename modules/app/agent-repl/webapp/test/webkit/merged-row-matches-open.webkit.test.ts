/**
 * A RECENTLY MERGED ROW IS THE STANDARD ROW, IN WEBKIT (owner rulings A1 and
 * A2, 2026-12-04): drawn in the Recently Merged section, a row stands as tall
 * as an open row, its name in the same size and at the same indent, and its
 * duration in the same size. It retires the 2026-11-09 request that a merged
 * row match a waiting merge's line, which A2 supersedes; a waiting merge's
 * clock still reads in its name's size. jsdom lays nothing out, so this draws
 * the lines in the shape the roster draws them over the real stylesheet and
 * measures them.
 */
import { webkit, type Browser, type Page } from "playwright-core";
import { afterAll, beforeAll, describe, expect, it } from "vitest";
import { pageStylesheet } from "./stylesheets";

/** One standard row's line, as `row.ts` draws it. */
const ROW = (name: string): string =>
  `<div class="ws tone-green"><div class="row"><span class="sb-gutter"></span><span class="sb-num"></span><span class="st st-ready tone-green" data-glyph="dot"></span><span class="name">${name}</span><span class="when">3h</span></div></div>`;

const MARKUP = `<nav id="ws-sidebar" style="width:260px">
<div class="repo"><div class="rows">${ROW("open")}</div></div>
<div class="repo merge-queue-section"><div class="rows"><div class="merged-group"><div class="rows sb-merge-queue">
<div class="sb-mq-waiting"><span class="sb-mq-position">1</span><span class="sb-mq-name">behind</span><span class="sb-mq-clock">1m</span></div>
</div></div></div></div>
<div class="repo merged-section"><div class="rows"><div class="merged-group"><div class="rows">${ROW("landed")}</div></div></div></div></nav>`;

interface Drawn {
  height: number;
  nameSize: string;
  nameLeft: number;
  durationSize: string;
}

describe("a recently merged row against an open row in WebKit", () => {
  let browser: Browser;
  let page: Page;
  let open: Drawn;
  let merged: Drawn;
  let waiting: Drawn;

  beforeAll(async () => {
    const css = await pageStylesheet();
    browser = await webkit.launch();
    page = await browser.newPage({ viewport: { width: 400, height: 700 } });
    await page.setContent(`<!doctype html><html><head></head><body></body></html>`);
    await page.addStyleTag({ content: css });
    [open, merged, waiting] = await page.evaluate((markup) => {
      document.body.innerHTML = markup;
      const draw = (line: string, name: string, duration: string): Drawn => {
        const el = document.querySelector(line) as HTMLElement;
        const n = el.querySelector(name) as HTMLElement;
        return {
          height: el.getBoundingClientRect().height,
          nameSize: getComputedStyle(n).fontSize,
          nameLeft: n.getBoundingClientRect().left,
          durationSize: getComputedStyle(el.querySelector(duration) as HTMLElement).fontSize,
        };
      };
      return [
        draw(".repo:not(.merged-section):not(.merge-queue-section) .row", ".name", ".when"),
        draw(".merged-section .row", ".name", ".when"),
        draw(".sb-mq-waiting", ".sb-mq-name", ".sb-mq-clock"),
      ];
    }, MARKUP);
  });

  afterAll(async () => {
    await browser.close();
  });

  it("gives a merged row an open row's height", () => {
    expect(merged.height).toBeCloseTo(open.height, 1);
  });

  it("gives a merged row's name an open row's name size", () => {
    expect(merged.nameSize).toBe(open.nameSize);
  });

  it("starts a merged row's name where an open row's starts", () => {
    expect(merged.nameLeft).toBeCloseTo(open.nameLeft, 1);
  });

  it("draws a merged row's duration in an open row's duration size", () => {
    expect(merged.durationSize).toBe(open.durationSize);
  });

  it("draws a waiting merge's clock in its name's size", () => {
    expect(waiting.durationSize).toBe(waiting.nameSize);
  });
});
