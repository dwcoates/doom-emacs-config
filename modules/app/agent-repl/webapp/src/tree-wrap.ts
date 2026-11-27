/**
 * The workspace's tree-wrap width: the column count its numbered response
 * trees are wrapped to, or none.
 *
 * THE SETTING IS THE DAEMON'S (`agentrepl.v1.UpdateTreeWrapColumns`), per
 * workspace, and arrives on the topbar view (`frontend.v1.TopbarView.tree_wrap`).
 * The page serves ONE workspace, so one module-level value is the page's
 * setting: the topbar states it on every view it draws, and the bubble bodies
 * that wrap trees read it (src/bubble/body.ts) and re-wrap when it moves.
 *
 * NONE MEANS THE BUBBLE'S OWN MEASURED WIDTH, which is how trees wrapped before
 * the setting existed. A width is a CEILING on that measure, never a floor.
 */

/** A listener told the setting moved. */
export type TreeWrapListener = () => void;

let columns: number | null = null;
const listeners = new Set<TreeWrapListener>();

/** The columns trees are wrapped to; null when none is set. */
export function treeWrapColumns(): number | null {
  return columns;
}

/**
 * State the setting the topbar view carries. A value that is not a positive
 * whole number is the daemon's contract broken, and is refused loudly rather
 * than drawn. Listeners run only when the setting actually moved.
 */
export function setTreeWrapColumns(next: number | null): void {
  if (next !== null && !(Number.isInteger(next) && next > 0)) {
    throw new Error(`tree-wrap columns must be a positive whole number or none, got ${String(next)}`);
  }
  if (next === columns) return;
  columns = next;
  for (const listener of [...listeners]) listener();
}

/** Be told whenever the setting moves; answers the function that stops it. */
export function onTreeWrapColumnsChanged(listener: TreeWrapListener): () => void {
  listeners.add(listener);
  return () => {
    listeners.delete(listener);
  };
}
