import type { SidebarContext } from "./context.js";

/** Run PAINT now and on every tick of the shared ticker, until the row's section is drawn anew. */
export function tickPaint(sc: SidebarContext, paint: (nowMs: number) => void): void {
  paint(sc.ctx.ticker.now());
  sc.onDispose(sc.ctx.ticker.subscribe(paint));
}
