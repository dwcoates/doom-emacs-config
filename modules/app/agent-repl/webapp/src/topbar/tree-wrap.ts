/**
 * The tree-wrap selector: the column width this workspace's numbered response
 * trees wrap to, the remote-control chip's neighbor.
 *
 * A WORKSPACE FACT THE DAEMON KEEPS (`agentrepl.v1.UpdateTreeWrapColumns`), so
 * a phone-controlled workspace can have its trees drawn for the phone's narrow
 * view while another workspace is read at the desk. The view states the
 * setting in force and the columns the daemon offers; this end offers exactly
 * those, plus automatic, and decides nothing.
 *
 * DRAWING THE SELECTOR STATES THE SETTING TO THE PAGE (`setTreeWrapColumns`):
 * the topbar view is the one place the setting arrives, and the bubble bodies
 * that wrap trees read it from there (src/tree-wrap.ts).
 *
 * A PICK IS ONE RPC, answered like every selector's (`sendPick`): nothing is
 * drawn on success, the selector redraws from the push the change causes, and
 * a refusal is drawn beside the control.
 */
import { createControl, type Control } from "../control.js";
import { UpdateTreeWrapColumnsResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_tree_wrap_columns_pb";
import type { TopbarTreeWrap } from "../../../proto/gen/ts/frontend/v1/topbar_pb";
import { createLogger } from "../log.js";
import type { SentenceTable } from "../rpc/refuse.js";
import { requireCase, requireMessage, unreachableArm } from "../rpc/strict.js";
import { setTreeWrapColumns } from "../tree-wrap.js";
import type { TopbarContext } from "./context.js";
import { sendPick } from "./pick.js";
import { asAnchor } from "./strip.js";

const log = createLogger("webapp.topbar.tree-wrap");

/** The causes only UpdateTreeWrapColumns can answer with. */
export const UPDATE_TREE_WRAP_COLUMNS_CAUSES = {
  invalidColumns: (value: { requested: number; minimum: number; maximum: number }) =>
    `${value.requested} columns is outside what a tree wraps to: choose ${value.minimum} to ${value.maximum}`,
} as unknown as SentenceTable;

/** What a pick asks: a column count, or automatic. */
type Pick = { readonly case: "columns"; readonly columns: number } | { readonly case: "auto" };

/** The setting the view states: its arm's columns, or null for automatic. */
function standingColumns(u: TopbarTreeWrap): number | null {
  const width = requireCase(u.width, "TopbarTreeWrap.width");
  switch (width.case) {
    case "auto":
      return null;
    case "columns":
      return width.value.columns;
    default: {
      const other: { case: string } = width;
      return unreachableArm("TopbarTreeWrap.width", other.case);
    }
  }
}

/** The selector's label: the width in force. */
function labelOf(columns: number | null): string {
  return columns === null ? "wrap: auto" : `wrap: ${columns}`;
}

/** The selector, painted from its width arm, with the daemon's tooltip. */
export function drawTopbarTreeWrap(u: TopbarTreeWrap, tc: TopbarContext): HTMLElement {
  const columns = standingColumns(u);
  setTreeWrapColumns(columns);
  log.debug("drawing the tree-wrap selector", {
    operation: "topbar.tree-wrap",
    context: { columns, options: u.options.length },
  });

  const wrap = document.createElement("div");
  wrap.className = "topbar-tree-wrap";
  wrap.setAttribute("data-mode", columns === null ? "auto" : "columns");
  wrap.title = requireMessage(u.tooltip, "TopbarTreeWrap.tooltip").text;

  const button = createControl();
  button.className = "topbar-tree-wrap-button";
  button.textContent = labelOf(columns);
  wrap.append(button);

  asAnchor(wrap, "tree-wrap");
  const body = (): HTMLElement => drawTreeWrapOptions(u, columns, tc, wrap, button);
  tc.reveals.register("tree-wrap", "tree-wrap", body);
  wrap.addEventListener("click", () => {
    tc.reveals.toggle("tree-wrap", "tree-wrap", body);
  });
  return wrap;
}

/**
 * The reveal: automatic, then the served columns narrowest first. A standing
 * width the daemon does not offer (one set through `agent-repld`) is listed
 * too, so the reader sees the width in force among the rows.
 */
export function drawTreeWrapOptions(
  u: TopbarTreeWrap,
  standing: number | null,
  tc: TopbarContext,
  wrap: HTMLElement,
  button: Control,
): HTMLElement {
  const list = document.createElement("div");
  list.className = "topbar-tree-wrap-options list-rows";
  const offered = u.options.map((o) => o.columns);
  const rows = [...offered];
  if (standing !== null && !offered.includes(standing)) {
    rows.push(standing);
    rows.sort((a, b) => a - b);
  }
  list.append(drawTreeWrapOption({ case: "auto" }, standing === null, tc, wrap, button));
  for (const columns of rows) {
    list.append(drawTreeWrapOption({ case: "columns", columns }, columns === standing, tc, wrap, button));
  }
  return list;
}

/** One offered width. */
function drawTreeWrapOption(
  pick: Pick,
  current: boolean,
  tc: TopbarContext,
  wrap: HTMLElement,
  button: Control,
): HTMLElement {
  const row = createControl();
  row.className = "topbar-tree-wrap-option";
  row.setAttribute("data-tree-wrap-option", pick.case === "auto" ? "auto" : String(pick.columns));
  if (current) row.setAttribute("data-current", "");
  row.textContent = pick.case === "auto" ? "Automatic: the bubble's width" : `${pick.columns} columns`;
  row.addEventListener("click", () => {
    void pickTreeWrap(pick, tc, wrap, button, row);
  });
  return row;
}

/** Send the pick: `set` for a column count, `clear` for automatic. */
export async function pickTreeWrap(
  pick: Pick,
  tc: TopbarContext,
  wrap: HTMLElement,
  button: Control,
  row: Control,
): Promise<void> {
  log.info("the reader picked the tree-wrap width {width}", {
    operation: "topbar.tree-wrap-picked",
    context: {},
  }, { width: pick.case === "auto" ? "auto" : String(pick.columns) });
  await sendPick(
    {
      rpc: "UpdateTreeWrapColumns",
      send: (client) =>
        client.updateTreeWrapColumns({
          workspace: tc.ctx.workspace,
          action:
            pick.case === "auto"
              ? { case: "clear", value: {} }
              : { case: "set", value: { columns: pick.columns } },
        }),
      schema: UpdateTreeWrapColumnsResponseSchema,
      causes: UPDATE_TREE_WRAP_COLUMNS_CAUSES,
      malformedOperation: "topbar.tree-wrap-pick",
      unreadableOperation: "topbar.tree-wrap-malformed-refusal",
    },
    tc,
    wrap,
    button,
    row,
  );
}
