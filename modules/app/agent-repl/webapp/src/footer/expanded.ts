/**
 * expanded — the section that opens UNDER the strip when a chip or the tokens
 * cell is selected (owner ruling, 2026-09-13). `footer.ts` orders the dock and
 * draws the one divider above this section; nothing here positions itself.
 *
 * EVERY PANEL ARRIVES ON EVERY PUSH, fully resolved, and the SELECTION IS
 * WEBVIEW-LOCAL — the daemon never learns which one is open. That is the whole
 * point of the folded-menu convention: opening a panel costs no round trip, so
 * this module's job is to draw whichever panel the local selection names and
 * nothing else.
 *
 * THE CHIP'S COUNT IS NOT THIS SECTION'S ROW COUNT. The daemon resolves both
 * and ships both; the duplication is information, not something to reconcile,
 * so a panel never counts its rows to label anything and a chip never reads a
 * panel.
 *
 * THE DETACHED-WORK ROWS JUMP; THE REST DO NOT. Agent, shell and monitor rows
 * are detached work, and a merge row is an async merge's bubble; each carries the daemon's `FooterJump`: EITHER the
 * entry's `FeedId` (the click selects it and the feed scrolls to it) OR the
 * reason the daemon cannot name one (the click shows "not on screen" at the
 * row and records why). Exactly one of the two happens on every click — a
 * click that does neither is unrepresentable (see `jump`). Tasks and crons
 * have no bubble at all, so their rows carry no jump.
 *
 * THE PANEL KEEPS ITS OWN SCROLL. It shows at most `EXPANDED_FOOTER_MAX_ROWS`
 * row heights and scrolls past that (the stylesheet's `overflow-y: auto` on
 * the sheet decides, from the drawn height, never from a count of row
 * elements); the scroll is the reader's, so a push redraws
 * the rows INSIDE the section it already drew (`previous`) rather than
 * replacing the section, and nothing here writes a scroll position.
 *
 * CLOCKS TICK HERE TOO: an agent's runtime, a shell's runtime, a monitor's
 * runtime and a cron's next fire are all instants on the wire and durations on
 * screen, animated off the shared ticker.
 */
import { armButtonRole, createControl } from "../control.js";
import { drawFinishChoice } from "../sidebar/verbs.js";
import type { WorkspaceRef } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import type {
  FooterAgentRow,
  FooterAgentRowDescription,
  FooterAgentRowLabel,
  FooterAgentRowModel,
  FooterAgentRowRuntime,
  FooterAgentRowTokens,
  FooterAgentRowWaitingForApi,
  FooterCronRow,
  FooterCronRowNextFire,
  FooterCronRowPrompt,
  FooterCronRowSchedule,
  FooterExpanded,
  FooterExpandedAgents,
  FooterExpandedCrons,
  FooterExpandedChildren,
  FooterExpandedSubscriptions,
  FooterExpandedMonitors,
  FooterExpandedShells,
  FooterExpandedTasks,
  FooterExpandedTokens,
  FooterJump,
  FooterChildRow,
  FooterChildRowModel,
  FooterChildRowRuntime,
  FooterChildRowTokens,
  FooterTokensAgent,
  FooterTokensLineContextGrowth,
  FooterMonitorRow,
  FooterMonitorRowDescription,
  FooterMonitorRowRuntime,
  FooterShellRow,
  FooterShellRowCommand,
  FooterShellRowRuntime,
  FooterTaskRow,
  FooterTaskRowStatus,
  FooterTaskRowSubject,
  FooterTokensLineAlarm,
  FooterTokensLineVerdict,
  FooterWakeupRow,
  FooterWakeupRowReason,
  FooterWakeupRowWakeAt,
} from "../../../proto/gen/ts/frontend/v1/footer_pb";
import type { FeedId } from "../../../proto/gen/ts/frontend/v1/feed_pb";
import { decorativeElement, placeChildren } from "../dom.js";
import { COLUMNS_ROW_CLASS } from "../columns.js";
import { liveElapsedClock } from "../elapsed-clock.js";
import { frameUndecodable } from "../failure/sink.js";
import { stopTicking } from "../feed/ticking.js";
import { createLogger } from "../log.js";
import { jumpToWorkspace, type JumpSite } from "../feed/merge/jump.js";
import { guardMalformed } from "../rpc/guard.js";
import { drawStatusMark, markFacts, statusNameTone } from "../status-mark.js";
import type { AppContext } from "../rpc/context.js";
import { isMalformedView } from "../rpc/malformed.js";
import { msOf, requireCase, requireMessage, unreachableArm } from "../rpc/strict.js";
import { stopControlHasAnswer, type StopControls } from "./stop.js";
import {
  drawLabelledAllowance,
  drawGivesUpCountdown,
  enduringUsage,
  footerCountdownSpan,
  orderedAllowances,
  type FooterActivity,
} from "./activity.js";

const log = createLogger("webapp.footer.expanded");

/** The selectable panels, named by the strip element that opens each. */
export type FooterPanel =
  | "tokens"
  | "agents"
  | "tasks"
  | "shells"
  | "monitors"
  | "crons"
  | "children"
  | "subscriptions";

/** The panels a live-work chip opens: every panel but the tokens cell's. */
export type FooterChipPanel = Exclude<FooterPanel, "tokens">;

/**
 * THE CHIP PANELS IN THEIR ONE PRECEDENCE. The strip draws its chips in this
 * order (`drawFooterLiveWorkChips`), and `shownPanel` falls back along it, so
 * the panel the section shows in place of an emptied one is always the
 * leftmost live chip. It agrees with the daemon's focus order (agents, then
 * shells, then monitors), which it extends with the kinds that never focus.
 */
export const CHIP_PANELS: readonly FooterChipPanel[] = [
  "agents",
  "tasks",
  "shells",
  "monitors",
  "crons",
  "children",
  "subscriptions",
];

/** Every panel name, for the suite and for the persisted-selection check. */
export const FOOTER_PANELS: readonly FooterPanel[] = ["tokens", ...CHIP_PANELS];

/**
 * THE PANELS WHOSE ROWS ARE CHILD ROWS (`drawFooterChildRow`). Their section
 * carries `data-table="child-rows"`, and the stylesheet lays its columns out
 * from that one attribute, never from a panel's name, so a panel drawing
 * child rows cannot miss the child table's columns.
 */
export const CHILD_ROW_PANELS: ReadonlySet<FooterPanel> = new Set<FooterPanel>(["children", "subscriptions"]);

/**
 * How many rows the section shows before it scrolls its own content (owner
 * ruling, 2026-09-23: at most four). The stylesheet reads it from the markup
 * (`--pfooter-sheet-rows`), so the cap has one owner.
 */
export const EXPANDED_FOOTER_MAX_ROWS = 4;

/**
 * THE CLICK OUTCOMES THE FOOTER IS HOLDING, per row, across whole-view pushes.
 *
 * WHY IT IS STATE AND NOT A MARK ON THE ROW. The footer redraws whole on every
 * push, and a live subagent's token count pushes continuously; a notice
 * appended to the row element that was clicked landed on an element the next
 * push had already thrown away, so the reader saw neither a selection nor a
 * notice. The outcome is held HERE, keyed by the row, and every draw paints it
 * — so it is on the glass from the redraw the click itself asks for.
 *
 * It stands while the row's jump still resolves the way it did when clicked,
 * and goes when the row leaves the view, its jump changes, or a later click on
 * it selects.
 */
export interface JumpNotices {
  /** Whether a notice stands for KEY at RESOLUTION. */
  standing(key: string, resolution: string): boolean;
  /** Raise the notice for KEY, clicked at RESOLUTION. */
  raise(key: string, resolution: string): void;
  /** Drop KEY's notice. */
  clear(key: string): void;
  /** Drop every notice whose row is not in PRESENT. */
  prune(present: ReadonlySet<string>): void;
}

/** The mount's one notice register. */
export function createJumpNotices(): JumpNotices {
  const held = new Map<string, string>();
  return {
    standing: (key, resolution) => held.get(key) === resolution,
    raise: (key, resolution) => {
      held.set(key, resolution);
    },
    clear: (key) => {
      held.delete(key);
    },
    prune: (present) => {
      for (const key of [...held.keys()]) if (!present.has(key)) held.delete(key);
    },
  };
}

/** What the panels need: the context to call and click through, and the jump. */
export interface ExpandedDeps {
  ctx: AppContext;
  readonly selectDetachedWork: (id: FeedId) => Promise<boolean>;
  /** The mount's click outcomes, painted on every draw. */
  readonly notices: JumpNotices;
  /** Redraw the footer from its last view, so a click's outcome is drawn. */
  readonly redraw: () => void;
  /**
   * The activity cell the strip is drawing right now.
   *
   * NOT A SECOND RESOLUTION OF IT — the same message, handed across — so the
   * tokens sheet's usage rows and the strip's enduring line can never disagree
   * about a figure. The sheet expands the strip's line; the strip is where it
   * lives.
   */
  readonly activity?: FooterActivity;
  /**
   * The footer's stop controls, built once per mount.
   *
   * HANDED IN RATHER THAN BUILT HERE -- see `StopControls`: the footer redraws
   * whole on every push, and the fan-wide stop's own answer (the COUNT it
   * reached) is the one statement of that number anywhere.
   */
  readonly stops: StopControls;
}

/**
 * Whether PANEL has anything to show in U.
 *
 * THE TOKENS PANEL ALWAYS HAS: its figure lines are required. A chip panel has
 * entries exactly when it carries rows (the ◷ panel's pending wakeup is one),
 * and the agents panel also while its fan-wide stop holds an answer: "stop all"
 * empties the live set, so the push it causes carries no rows, and that push is
 * exactly when the control is carrying its outcome ("stopped 4 agents"), the
 * one statement of that count anywhere (see `stop.ts`, G51). The answer lapses
 * on its own timer, which redraws the footer (`createStopControls`).
 */
export function panelHasEntries(u: FooterExpanded, panel: FooterPanel, stops: StopControls): boolean {
  const path = "FooterExpanded";
  switch (panel) {
    case "tokens":
      requireMessage(u.tokens, `${path}.tokens`);
      return true;
    case "agents":
      return (
        requireMessage(u.agents, `${path}.agents`).rows.length > 0 ||
        stopControlHasAnswer(stops.allAgents)
      );
    case "tasks":
      return requireMessage(u.tasks, `${path}.tasks`).rows.length > 0;
    case "shells":
      return requireMessage(u.shells, `${path}.shells`).rows.length > 0;
    case "monitors":
      return requireMessage(u.monitors, `${path}.monitors`).rows.length > 0;
    case "crons": {
      const crons = requireMessage(u.crons, `${path}.crons`);
      return crons.rows.length > 0 || crons.wakeup !== undefined;
    }
    case "children":
      return requireMessage(u.children, `${path}.children`).rows.length > 0;
    case "subscriptions":
      return requireMessage(u.subscriptions, `${path}.subscriptions`).rows.length > 0;
    default:
      return unreachableArm(`${path}.panel`, panel);
  }
}

/**
 * The panel the section SHOWS for the reader's WANTED one, or null for no
 * section at all.
 *
 * THE SECTION IS NEVER DRAWN EMPTY (owner ruling, 2026-10-20). Closed stays
 * closed. An open section shows the wanted panel while it has entries; once it
 * has none, the section shows the first chip panel in `CHIP_PANELS` that does,
 * and with none at all the section is not expanded. The wanted panel is the
 * reader's (or the daemon's focus) and is not rewritten here, so the section
 * returns to it the moment it has entries again. Resolved from the view on
 * every draw, so every push, every redraw and every remount answers alike.
 */
export function shownPanel(
  u: FooterExpanded,
  wanted: FooterPanel | null,
  stops: StopControls,
): FooterPanel | null {
  if (wanted === null) return null;
  if (panelHasEntries(u, wanted, stops)) return wanted;
  return firstLiveChipPanel(u, stops);
}

/**
 * The panel the reader WANTS on arriving at the workspace: the host showing
 * its page, which is what a switch to it is.
 *
 * A SWITCH LANDS ON AN EXPANDED FOOTER EXACTLY WHEN A CHIP HAS ENTRIES (owner
 * ruling, 2026-10-24). With no chip panel carrying entries the section is
 * collapsed, whatever was wanted before, the tokens sheet included. With one,
 * the section is open: a wanted panel stands (`shownPanel` falls back from an
 * empty one), and a closed section opens on the first chip panel in
 * `CHIP_PANELS` that has entries. Between switches the reader's clicks stand.
 */
export function arrivalPanel(
  u: FooterExpanded,
  wanted: FooterPanel | null,
  stops: StopControls,
): FooterPanel | null {
  const live = firstLiveChipPanel(u, stops);
  if (live === null) return null;
  return wanted ?? live;
}

/**
 * The first chip panel in `CHIP_PANELS` with entries in U, or null when none
 * has any: the one lookup both `shownPanel` and `arrivalPanel` fall back on.
 */
export function firstLiveChipPanel(u: FooterExpanded, stops: StopControls): FooterChipPanel | null {
  return CHIP_PANELS.find((panel) => panelHasEntries(u, panel, stops)) ?? null;
}

/**
 * The panel `shownPanel` resolved, or nothing.
 *
 * A null selection is the ordinary state — the strip stands alone — and is
 * answered with `null` rather than an empty element, so the footer appends
 * nothing at all and the dock keeps exactly the height it had.
 *
 * SHOWN MUST HAVE ENTRIES. The caller resolves it with `shownPanel`, so an
 * empty panel here is this client's own bug, and it throws rather than draw
 * the empty section that rule exists to prevent.
 */
export function drawFooterExpanded(
  u: FooterExpanded,
  shown: FooterPanel | null,
  deps: ExpandedDeps,
  previous: HTMLElement | null = null,
): HTMLElement | null {
  if (shown === null) return null;
  const panel = (name: FooterPanel, content: readonly HTMLElement[]): HTMLElement =>
    drawSection(name, content, previous);
  const path = "FooterExpanded";
  if (!panelHasEntries(u, shown, deps.stops)) {
    log.error("the expanded footer was asked to draw the empty {shown} panel", {
      operation: "footer.expanded.empty-panel",
      context: { panel: shown },
    }, { shown });
    throw new Error(`footer: the ${shown} panel has no entries to draw`);
  }
  log.debug("drawing the expanded footer panel: {shown}", {
    operation: "footer.expanded",
    context: { panel: shown },
  }, { shown });

  switch (shown) {
    case "tokens":
      return panel(shown, [
        ...drawFooterExpandedTokens(requireMessage(u.tokens, `${path}.tokens`), `${path}.tokens`),
        ...drawFooterUsageRows(deps.activity, deps.ctx, "FooterStatus.activity"),
      ]);
    case "agents":
      return panel(
        shown,
        drawFooterExpandedAgents(requireMessage(u.agents, `${path}.agents`), deps, `${path}.agents`),
      );
    case "tasks":
      return panel(
        shown,
        drawFooterExpandedTasks(requireMessage(u.tasks, `${path}.tasks`), `${path}.tasks`),
      );
    case "shells":
      return panel(
        shown,
        drawFooterExpandedShells(requireMessage(u.shells, `${path}.shells`), deps, `${path}.shells`),
      );
    case "monitors":
      return panel(
        shown,
        drawFooterExpandedMonitors(
          requireMessage(u.monitors, `${path}.monitors`),
          deps,
          `${path}.monitors`,
        ),
      );
    case "crons":
      return panel(
        shown,
        drawFooterExpandedCrons(requireMessage(u.crons, `${path}.crons`), deps, `${path}.crons`),
      );
    case "children":
      return panel(
        shown,
        drawFooterExpandedChildren(requireMessage(u.children, `${path}.children`), deps, `${path}.children`),
      );
    case "subscriptions":
      return panel(
        shown,
        drawFooterExpandedSubscriptions(
          requireMessage(u.subscriptions, `${path}.subscriptions`),
          deps,
          `${path}.subscriptions`,
        ),
      );
    default:
      return unreachableArm(`${path}.selection`, shown);
  }
}

/**
 * The section shell: the baseline sheet, carrying its panel's name.
 *
 * THE SAME PANEL'S SECTION IS REUSED. PREVIOUS is the section the last draw
 * returned; when it is this panel's, its rows are replaced INSIDE it, so the
 * section is never detached and its scroll box keeps the reader's position
 * across the push (a detached and re-attached box resets to the top). Whether
 * it scrolls is the stylesheet's call on the drawn height. Every
 * dropped row is stopped first, so no clock outlives its element.
 */
function drawSection(
  name: FooterPanel,
  content: readonly HTMLElement[],
  previous: HTMLElement | null,
): HTMLElement {
  const reuse = previous !== null && previous.getAttribute("data-panel") === name;
  const section = reuse ? previous : document.createElement("div");
  if (!reuse) {
    section.className = "pfooter-sheet footer-expanded list-rows";
    section.setAttribute("data-panel", name);
    if (CHILD_ROW_PANELS.has(name)) section.setAttribute("data-table", "child-rows");
    section.style.setProperty("--pfooter-sheet-rows", String(EXPANDED_FOOTER_MAX_ROWS));
  }
  const kept = new Set<Node>(content);
  for (const child of [...section.children]) {
    if (!kept.has(child)) stopTicking(child);
  }
  placeChildren(section, content);
  return section;
}

// ---- the tokens panel -----------------------------------------------------

/** The figure lines' labels. */
const TOKEN_LINE_LABELS: Readonly<Record<string, string>> = {
  contextGrowth: "context growth",
  contextGrowthSinceCut: "context growth (since cut)",
  input: "input (uncached)",
  cacheRead: "input (cache read)",
  cacheWrite: "input (cache write)",
  output: "output",
  thinking: "thinking",
  firstToken: "first token",
};

/**
 * The turn's token accounting: one line per figure, name dim, value bright.
 *
 * NOT A LIST — these are heterogeneous facts, each its own field — so the
 * lines are drawn by name rather than iterated, and every line message is
 * ALWAYS SET so the panel's shape stays stable while the turn runs. A line with
 * no value yet draws its name and an EMPTY SLOT rather than vanishing, which is
 * what keeps the rows from jumping as figures land.
 *
 * THREE FACTS, IN THIS ORDER: the main agent's context growth (the strip
 * cell's figure), the spend summed across every agent under an "all agents"
 * header, and then — after the turn's alarm and verdict — each agent's own
 * spend under its daemon-composed name. The per-agent entries are the one TRUE
 * LIST here, drawn in the daemon's order.
 */
export function drawFooterExpandedTokens(
  u: FooterExpandedTokens,
  path: string,
): HTMLElement[] {
  const rows: HTMLElement[] = [
    drawFooterTokensLineContextGrowth(requireMessage(u.contextGrowth, `${path}.context_growth`)),
    tokenHeader("all agents"),
    tokenLine("input", requireMessage(u.input, `${path}.input`).value),
    tokenLine("cacheRead", requireMessage(u.cacheRead, `${path}.cache_read`).value),
    tokenLine("cacheWrite", requireMessage(u.cacheWrite, `${path}.cache_write`).value),
    tokenLine("output", requireMessage(u.output, `${path}.output`).value),
    tokenLine("thinking", requireMessage(u.thinking, `${path}.thinking`).value, true),
    tokenLine("firstToken", requireMessage(u.firstToken, `${path}.first_token`).value),
  ];
  if (u.alarm !== undefined) rows.push(drawFooterTokensLineAlarm(u.alarm));
  if (u.verdict !== undefined) {
    rows.push(drawFooterTokensLineVerdict(u.verdict, `${path}.verdict`));
  }
  u.agents.forEach((agent, index) => {
    rows.push(...drawFooterTokensAgent(agent, `${path}.agents[${index}]`));
  });
  return rows;
}

/**
 * The context-growth line. The since-cut marker only renames the line: the
 * figure is the daemon's either way.
 */
export function drawFooterTokensLineContextGrowth(u: FooterTokensLineContextGrowth): HTMLElement {
  const sinceCut = u.sinceCut !== undefined;
  const row = tokenLine(sinceCut ? "contextGrowthSinceCut" : "contextGrowth", u.value);
  if (sinceCut) row.setAttribute("data-since-cut", "");
  return row;
}

/** One agent's share: its name as a header, then its four figure lines. */
export function drawFooterTokensAgent(u: FooterTokensAgent, path: string): HTMLElement[] {
  const header = tokenHeader(u.label);
  header.setAttribute("data-token-agent", u.label);
  return [
    header,
    tokenLine("input", requireMessage(u.input, `${path}.input`).value),
    tokenLine("cacheRead", requireMessage(u.cacheRead, `${path}.cache_read`).value),
    tokenLine("cacheWrite", requireMessage(u.cacheWrite, `${path}.cache_write`).value),
    tokenLine("output", requireMessage(u.output, `${path}.output`).value),
  ].map((row) => {
    row.setAttribute("data-token-agent-row", u.label);
    return row;
  });
}

/** A header naming the figure lines beneath it, so a sum is not read as one agent's. */
function tokenHeader(text: string): HTMLElement {
  const header = document.createElement("div");
  header.className = "footer-panel-header footer-token-header";
  header.setAttribute("data-row", "");
  const title = document.createElement("span");
  title.className = "footer-panel-title";
  title.textContent = text;
  header.appendChild(title);
  return header;
}

/**
 * One figure line. INDENTED is the thinking line, which is a SUBCLASS of
 * output — the indent is what says a reader must not add it to the figure
 * above it.
 */
function tokenLine(name: string, value: string | undefined, indented = false): HTMLElement {
  const row = document.createElement("div");
  row.className = indented ? "footer-token-line footer-token-line-indented" : "footer-token-line";
  row.setAttribute("data-row", "");
  row.setAttribute("data-token-line", name);

  const label = document.createElement("span");
  label.className = "footer-token-name";
  label.textContent = TOKEN_LINE_LABELS[name] ?? name;
  row.appendChild(label);

  const figure = document.createElement("span");
  figure.className = "footer-token-value";
  // An unset figure is an EMPTY SLOT, never a zero: the turn has not reported
  // this number yet, and a zero would claim it reported one.
  figure.textContent = value ?? "";
  if (value === undefined) figure.setAttribute("data-empty-slot", "");
  row.appendChild(figure);
  return row;
}

/** The tripped alarm's composed sentence, verbatim. */
export function drawFooterTokensLineAlarm(u: FooterTokensLineAlarm): HTMLElement {
  const row = document.createElement("div");
  row.className = "footer-token-alarm";
  row.setAttribute("data-row", "");
  row.setAttribute("data-alarm", "");
  row.textContent = u.text;
  return row;
}

/**
 * The verdict line: the badge's arm, with the evidence the badge could not
 * carry. The clean arm has none — it draws its ✓ alone.
 */
export function drawFooterTokensLineVerdict(
  u: FooterTokensLineVerdict,
  path: string,
): HTMLElement {
  const verdict = requireCase(u.verdict, `${path}.verdict`);
  const row = document.createElement("div");
  row.className = `footer-token-verdict arm-${verdict.case}`;
  row.setAttribute("data-row", "");
  row.setAttribute("data-verdict", verdict.case);
  switch (verdict.case) {
    case "complete":
      row.textContent = "✓ reconciled";
      return row;
    case "incomplete":
      row.textContent = `✗ ${verdict.value.text}`;
      return row;
    case "invalid":
      row.textContent = `✗ ${verdict.value.text}`;
      return row;
    default: {
      const other: { case: string } = verdict;
      return unreachableArm(`${path}.verdict`, other.case);
    }
  }
}

// ---- the usage rows, under the tokens panel -------------------------------

/**
 * THE USAGE CONTENT THE STRIP CANNOT FIT, drawn in full.
 *
 * The strip is one line capped at the response bubble's width and its
 * enduring line is routinely wider than that, so an allowance window was in
 * the DOM and never on the glass. It belongs somewhere a reader can reach it,
 * and this sheet -- the one the tokens cell opens, already the sheet about what
 * the account is spending -- is that place.
 *
 * IT IS THE STRIP'S OWN ENDURING USAGE, not a second resolution of it: the
 * same message the strip's cell carries, drawn again without a width to fight.
 * The allowance cells are the strip's own drawing (`drawLabelledAllowance`) in
 * the strip's own order (`orderedAllowances`), so a reader who opens the sheet
 * finds the figures they were reading rather than a rearranged list.
 *
 * THE UNPINNED CELL ONLY. The enduring line is shipped beneath the transient
 * whenever no salient line stands, and not at all while one does; a cell with
 * no usage read yet, or none shipped, draws nothing here, as does an absent
 * activity.
 */
export function drawFooterUsageRows(
  activity: FooterActivity | undefined,
  ctx: AppContext,
  path: string,
): HTMLElement[] {
  if (activity === undefined) return [];
  const usage = enduringUsage(activity, path);
  if (usage === undefined) return [];
  const usagePath = `${path}.unpinned.enduring.usage`;
  const rows: HTMLElement[] = [usageHeader("account usage")];
  for (const allowance of orderedAllowances(usage)) {
    const row = usageRow("allowance");
    row.setAttribute("data-usage-allowance", allowance.label);
    row.appendChild(drawLabelledAllowance(allowance, { ctx }, usagePath));
    rows.push(row);
  }
  return rows;
}

/** The usage block's own header, so its rows are not read as token figures. */
function usageHeader(text: string): HTMLElement {
  const header = document.createElement("div");
  header.className = "footer-panel-header footer-usage-header";
  header.setAttribute("data-row", "");
  const title = document.createElement("span");
  title.className = "footer-panel-title";
  title.textContent = text;
  header.appendChild(title);
  return header;
}

/** One usage row, named by what it says. */
function usageRow(usage: string): HTMLElement {
  const row = document.createElement("div");
  row.className = `footer-usage-row footer-usage-${usage}`;
  row.setAttribute("data-row", "");
  row.setAttribute("data-usage", usage);
  return row;
}

// ---- the agents panel -----------------------------------------------------

/**
 * The live subagents, under a header carrying the fan-wide stop.
 *
 * The header exists for the stop control (a working ruling — see `stop.ts`);
 * the rows beneath it are exactly what that control would end, which is what
 * makes this the panel it belongs in.
 *
 * FIXED COLUMNS (owner request, 2026-10-01). The panel is ONE grid whose rows
 * share its columns (`subgrid`, styles.css): the row's main cell, then tokens,
 * then duration, then the model (owner request, 2026-10-22), then the caret. Every row's tokens and duration therefore
 * share one width, at least wide enough for the largest common value and
 * growing with a longer one, so a clock going from "4m 59s" to "5m" no longer
 * moves the token count. The header holds the "stop all" control alone, on
 * the LEFT (where the "live agents" title was); no column titles are drawn.
 */
export function drawFooterExpandedAgents(
  u: FooterExpandedAgents,
  deps: ExpandedDeps,
  path: string,
): HTMLElement[] {
  const header = agentsHeader(deps.stops.allAgents);
  if (u.rows.length === 0) return [header, emptyRow("no live agents")];
  return [
    header,
    ...u.rows.map((row, index) => drawFooterAgentRow(row, deps, `${path}.rows[${index}]`)),
  ];
}

/**
 * One subagent with work ahead of it: ⚙ · label · description · [its wait for
 * the API] · tokens · clock · model · ▸. The row's STATE is stamped as `data-state`;
 * a running agent draws nothing more, a waiting one its wait.
 */
export function drawFooterAgentRow(
  u: FooterAgentRow,
  deps: ExpandedDeps,
  path: string,
): HTMLElement {
  const row = jumpRow("agents", u.work, u.jump, deps, path);
  const main = rowMain();
  main.appendChild(glyph("agents", "⚙"));
  main.appendChild(drawFooterAgentRowLabel(requireMessage(u.label, `${path}.label`)));
  if (u.description !== undefined) {
    main.appendChild(drawFooterAgentRowDescription(u.description));
  }
  const state = requireCase(u.state, `${path}.state`);
  row.setAttribute("data-state", state.case);
  switch (state.case) {
    case "running":
      break;
    case "waitingForApi":
      main.appendChild(drawFooterAgentRowWaitingForApi(state.value, deps, `${path}.waiting_for_api`));
      break;
    default: {
      const other: { case: string } = state;
      return unreachableArm(`${path}.state`, other.case);
    }
  }
  layFigureColumns(row, main, [], {
    tokens: drawFooterAgentRowTokens(requireMessage(u.tokens, `${path}.tokens`)),
    runtime: drawFooterAgentRowRuntime(requireMessage(u.runtime, `${path}.runtime`), deps, `${path}.runtime`),
    model: drawFooterAgentRowModel(u.model),
  });
  return finishJumpRow(row, main);
}


/**
 * An agent waiting for the API: "waiting for the API · gives up in 24m",
 * the deadline ticking down from the shim's shipped instant through the same
 * countdown the network-resume transient draws.
 */
export function drawFooterAgentRowWaitingForApi(
  u: FooterAgentRowWaitingForApi,
  deps: ExpandedDeps,
  path: string,
): HTMLElement {
  const state = document.createElement("span");
  state.className = "footer-row-state";
  state.appendChild(document.createTextNode("waiting for the API · "));
  state.appendChild(drawGivesUpCountdown(u.givesUpAtMs, deps, `${path}.gives_up_at_ms`));
  return state;
}

/** The subagent's type label, verbatim. */
export function drawFooterAgentRowLabel(u: FooterAgentRowLabel): HTMLElement {
  return rowText("footer-row-label", u.text);
}

/** The commission's description, verbatim; never synthesized when unset. */
export function drawFooterAgentRowDescription(u: FooterAgentRowDescription): HTMLElement {
  return rowText("footer-row-description", u.text);
}

/** The subagent's running token sum, daemon-formatted. */
export function drawFooterAgentRowTokens(u: FooterAgentRowTokens): HTMLElement {
  return tokensCell(u.text);
}

/** The subagent's ticking runtime, from the ORIGINAL start instant. */
export function drawFooterAgentRowRuntime(
  u: FooterAgentRowRuntime,
  deps: ExpandedDeps,
  path: string,
): HTMLElement {
  return runtimeClock(u.startedAtMs, deps, `${path}.started_at_ms`);
}

/**
 * The model the subagent's latest response named, verbatim. The cell is drawn
 * EMPTY while unset — before the subagent has answered once — so the row keeps
 * the grid's cells, and never draws a guessed model.
 */
export function drawFooterAgentRowModel(u: FooterAgentRowModel | undefined): HTMLElement {
  return modelCell(u?.name);
}

// ---- the figure columns: the agents and children panels' shared row shape ----

/**
 * THE FIGURE COLUMNS (owner requests, 2026-10-01, 2026-10-22, 2026-11-27):
 * the agents panel's subagent rows and the children panel's child rows are
 * ONE row shape, laid out here so the two cannot drift. A row is its main
 * cell, then the kind's own LEADING columns (a child's summary), then tokens ·
 * duration · model · caret, the cells the panel's grid takes through
 * `subgrid` (styles.css, "shared column tables").
 */
interface FigureColumns {
  readonly tokens: HTMLElement;
  readonly runtime: HTMLElement;
  readonly model: HTMLElement;
}

/** The attribute every row laid out by `layFigureColumns` carries. */
export const FIGURE_COLUMNS_ATTRIBUTE = "data-figure-columns";

/**
 * Lay ROW out as a figure-columns row: MAIN, each of LEADING, then the
 * figures and TRAILING (the caret unless given). The main cell holds
 * everything before the columns, so the row is exactly the grid's cells
 * whatever optional parts it carries.
 */
export function layFigureColumns(
  row: HTMLElement,
  main: HTMLElement,
  leading: readonly HTMLElement[],
  figures: FigureColumns,
  trailing: HTMLElement = caret(),
): HTMLElement {
  row.classList.add(COLUMNS_ROW_CLASS);
  row.setAttribute(FIGURE_COLUMNS_ATTRIBUTE, "");
  row.appendChild(main);
  for (const cell of leading) row.appendChild(cell);
  row.appendChild(figures.tokens);
  row.appendChild(figures.runtime);
  row.appendChild(figures.model);
  row.appendChild(trailing);
  return row;
}

/**
 * The agents panel's header: the "stop all" control alone. No panel draws
 * column titles (owner request, 2026-12-07): the figures are self-evident.
 */
function agentsHeader(stopAll: HTMLElement): HTMLElement {
  const header = document.createElement("div");
  header.className = "footer-panel-header";
  header.appendChild(stopAll);
  return header;
}

/** A figure-columns row's main cell, empty for the row to fill. */
function rowMain(): HTMLElement {
  const main = document.createElement("span");
  main.className = "footer-row-main";
  return main;
}

/** The tokens cell: the daemon-formatted figure, EMPTY while there is none. */
function tokensCell(text: string | undefined): HTMLElement {
  const tokens = document.createElement("span");
  tokens.className = "footer-row-tokens";
  if (text !== undefined) tokens.textContent = text;
  return tokens;
}

/** The model cell: the model's id verbatim, EMPTY while there is none. */
function modelCell(name: string | undefined): HTMLElement {
  const model = document.createElement("span");
  model.className = "footer-row-model";
  if (name !== undefined) model.textContent = name;
  return model;
}

// ---- the tasks panel ------------------------------------------------------

/**
 * The tracker's checklist. NOT jump targets — a tracker task has no feed
 * bubble — and done and open tasks alike stay listed, because the chip's
 * fraction is this list's summary.
 */
export function drawFooterExpandedTasks(u: FooterExpandedTasks, path: string): HTMLElement[] {
  return u.rows.map((row, index) => drawFooterTaskRow(row, `${path}.rows[${index}]`));
}

/** One task: status glyph · subject (or its active form while running). */
export function drawFooterTaskRow(u: FooterTaskRow, path: string): HTMLElement {
  const row = plainRow("tasks");
  const status = requireMessage(u.status, `${path}.status`);
  const subject = requireMessage(u.subject, `${path}.subject`);
  const state = requireCase(status.status, `${path}.status.status`);
  row.setAttribute("data-task-status", state.case);
  row.appendChild(drawFooterTaskRowStatus(status, `${path}.status`));
  row.appendChild(drawFooterTaskRowSubject(subject, status, `${path}.status`));
  return row;
}

/**
 * The status glyph. THE ARM PICKS THE TREATMENT — a bool checkbox could not
 * hold the running state apart from the pending one, which is why the schema
 * makes it a oneof and why the running glyph breathes rather than sitting still.
 */
export function drawFooterTaskRowStatus(u: FooterTaskRowStatus, path: string): HTMLElement {
  const state = requireCase(u.status, `${path}.status`);
  switch (state.case) {
    case "pending":
      return glyph("pending", "☐");
    case "running": {
      const running = glyph("running", "◐");
      running.classList.add("footer-glyph-running");
      return running;
    }
    case "completed":
      return glyph("completed", "☑");
    default: {
      const other: { case: string } = state;
      return unreachableArm(`${path}.status`, other.case);
    }
  }
}

/**
 * The subject, or the ACTIVE FORM in its place while the task runs.
 *
 * The schema says the phrasing is drawn "in place of the subject while
 * running", so the two are never drawn together: a running task reads
 * "Running the migration…" and not the imperative subject beside it.
 */
export function drawFooterTaskRowSubject(
  u: FooterTaskRowSubject,
  status: FooterTaskRowStatus,
  path: string,
): HTMLElement {
  const state = requireCase(status.status, `${path}.status`);
  const subject = document.createElement("span");
  subject.className = "footer-row-label";
  if (state.case === "running" && state.value.activeForm !== undefined) {
    subject.setAttribute("data-active-form", "");
    subject.textContent = state.value.activeForm.text;
    return subject;
  }
  subject.textContent = u.text;
  return subject;
}

// ---- the shells panel -----------------------------------------------------

/** The live detached shells: $ · command · clock · ▸, each a jump target. */
export function drawFooterExpandedShells(
  u: FooterExpandedShells,
  deps: ExpandedDeps,
  path: string,
): HTMLElement[] {
  return u.rows.map((row, index) => drawFooterShellRow(row, deps, `${path}.rows[${index}]`));
}

/** One live shell's line. No token element: a shell has no token cost. */
export function drawFooterShellRow(
  u: FooterShellRow,
  deps: ExpandedDeps,
  path: string,
): HTMLElement {
  const row = jumpRow("shells", u.work, u.jump, deps, path);
  row.appendChild(glyph("shells", "$"));
  row.appendChild(drawFooterShellRowCommand(requireMessage(u.command, `${path}.command`)));
  row.appendChild(
    rowFigures(
      drawFooterShellRowRuntime(requireMessage(u.runtime, `${path}.runtime`), deps, `${path}.runtime`),
      caret(),
    ),
  );
  return finishJumpRow(row);
}

/** The command line, verbatim — what arrives is what is drawn. */
export function drawFooterShellRowCommand(u: FooterShellRowCommand): HTMLElement {
  return rowText("footer-row-command", u.text);
}

/** The shell's ticking runtime, from the ORIGINAL start instant. */
export function drawFooterShellRowRuntime(
  u: FooterShellRowRuntime,
  deps: ExpandedDeps,
  path: string,
): HTMLElement {
  return runtimeClock(u.startedAtMs, deps, `${path}.started_at_ms`);
}

// ---- the monitors panel ---------------------------------------------------

/**
 * The live monitors. Each is a jump row, exactly as an agent or shell row is:
 * its jump names the Monitor call's tool-call card, which a click centers.
 */
export function drawFooterExpandedMonitors(
  u: FooterExpandedMonitors,
  deps: ExpandedDeps,
  path: string,
): HTMLElement[] {
  return u.rows.map((row, index) => drawFooterMonitorRow(row, deps, `${path}.rows[${index}]`));
}

/** One monitor: ◉ · description · (persistent) · clock. */
export function drawFooterMonitorRow(
  u: FooterMonitorRow,
  deps: ExpandedDeps,
  path: string,
): HTMLElement {
  const row = jumpRow("monitors", u.work, u.jump, deps, path);
  row.appendChild(glyph("monitors", "◉"));
  row.appendChild(
    drawFooterMonitorRowDescription(requireMessage(u.description, `${path}.description`)),
  );
  if (u.persistent !== undefined) row.appendChild(marker("persistent"));
  row.appendChild(
    rowFigures(
      drawFooterMonitorRowRuntime(requireMessage(u.runtime, `${path}.runtime`), deps, `${path}.runtime`),
      caret(),
    ),
  );
  return finishJumpRow(row);
}

/** What is being watched, verbatim. */
export function drawFooterMonitorRowDescription(u: FooterMonitorRowDescription): HTMLElement {
  return rowText("footer-row-description", u.text);
}

/** The monitor's ticking runtime, from the arm instant. */
export function drawFooterMonitorRowRuntime(
  u: FooterMonitorRowRuntime,
  deps: ExpandedDeps,
  path: string,
): HTMLElement {
  return runtimeClock(u.startedAtMs, deps, `${path}.started_at_ms`);
}

// ---- the children panel ---------------------------------------------------

/** Where a child row's jump is recorded and its refusal drawn. */
const CHILD_JUMP: JumpSite = {
  describe: "an open child",
  operation: "footer.children.select",
  refusalClass: "footer-row-refusal",
};

/** What differs between a child's row and a subscription's, which is otherwise the same row. */
interface ChildRowKind {
  readonly jump: JumpSite;
  /** Whether the row's trailing X finishes the workspace: a child's, never a followed workspace's. */
  readonly closable: boolean;
}

const CHILD_ROW_KIND: ChildRowKind = { jump: CHILD_JUMP, closable: true };

/** Where a subscription row's jump is recorded and its refusal drawn. */
const SUBSCRIPTION_JUMP: JumpSite = {
  describe: "a subscribed workspace",
  operation: "footer.subscriptions.select",
  refusalClass: "footer-row-refusal",
};

/** The glyph of the subscriptions chip. */
export const SUBSCRIPTION_GLYPH = "⇉";

const SUBSCRIPTION_ROW_KIND: ChildRowKind = {
  jump: SUBSCRIPTION_JUMP,
  closable: false,
};

/**
 * The workspaces this workspace is SUBSCRIBED to, oldest subscription first:
 * the children panel's very columns and rows (`FooterChildRow`), whose clock
 * ticks from when the subscription began. A click on a row selects the
 * followed workspace.
 */
export function drawFooterExpandedSubscriptions(
  u: FooterExpandedSubscriptions,
  deps: ExpandedDeps,
  path: string,
): HTMLElement[] {
  return [
    ...u.rows.map((row, index) => drawFooterChildRow(row, deps, `${path}.rows[${index}]`, SUBSCRIPTION_ROW_KIND)),
  ];
}

/**
 * The workspace's OPEN children, in the order they were created. A click on
 * a row selects the child (`FooterChildRowSelect`), the same switch its
 * sidebar row makes.
 */
export function drawFooterExpandedChildren(
  u: FooterExpandedChildren,
  deps: ExpandedDeps,
  path: string,
): HTMLElement[] {
  return [
    ...u.rows.map((row, index) => drawFooterChildRow(row, deps, `${path}.rows[${index}]`)),
  ];
}

/**
 * One open child, laid out as a subagent row is (owner request, 2026-11-27):
 * [status icon · name] · summary · tokens · duration · model · ▸. The
 * icon and the name's color are the child's sidebar row's (owner request,
 * 2026-12-02): the one status mark (`drawStatusMark`) and the sidebar's own
 * name ink (`statusNameTone`), drawn from `FooterChildRow.mark`. A followed
 * workspace that has merged or finished has no mark: no icon, and its name in
 * the muted grey. One row tall: the child's turn activity is not drawn
 * here (owner ruling, 2026-12-01), so the summary column is the only words
 * the row carries beside the name.
 */
export function drawFooterChildRow(
  u: FooterChildRow,
  deps: ExpandedDeps,
  path: string,
  kind: ChildRowKind = CHILD_ROW_KIND,
): HTMLElement {
  const target = requireMessage(requireMessage(u.select, `${path}.select`).target, `${path}.select.target`);
  const row = document.createElement("div");
  row.className = "footer-row footer-child-row";
  row.setAttribute("data-child", target.id);
  const main = rowMain();
  const name = rowText("footer-row-label", requireMessage(u.name, `${path}.name`).text);
  if (u.mark === undefined) {
    row.setAttribute("data-settled", "");
  } else {
    const facts = markFacts(u.mark, `${path}.mark`);
    main.appendChild(drawStatusMark(facts.arm, `${path}.mark`, facts.markers));
    const tone = statusNameTone(facts);
    if (tone !== undefined) name.classList.add(tone);
  }
  main.appendChild(name);
  // The icon and name are the row's title, in the main cell on the far left.
  // The summary is a column of its own right of the title, drawn empty while
  // the child has set none so every row keeps the grid's cells.
  const summary = rowText("footer-row-description", u.shortSummary?.text ?? "");
  summary.classList.add("footer-row-summary");
  layFigureColumns(row, main, [summary], {
    tokens: drawFooterChildRowTokens(u.tokens),
    runtime: drawFooterChildRowRuntime(requireMessage(u.runtime, `${path}.runtime`), deps, `${path}.runtime`),
    model: drawFooterChildRowModel(u.model),
  }, kind.closable ? drawFooterChildRowClose(target, deps) : document.createElement("span"));
  row.addEventListener("click", () => {
    void guardMalformed(deps.ctx, kind.jump.operation, jumpToWorkspace(row, deps.ctx, target, kind.jump));
  });
  return row;
}

/**
 * The row's trailing X (owner request, 2026-11-30): finishes the child exactly
 * as the sidebar's Finish verb does, asking the same delivered-or-abandoned
 * choice, and never also selects it.
 */
export function drawFooterChildRowClose(target: WorkspaceRef, deps: ExpandedDeps): HTMLElement {
  // The row's trailing CELL holds the X and, revealed under it, the choice.
  const cell = document.createElement("span");
  cell.className = "footer-row-close";
  const button = createControl();
  button.className = "footer-row-close-x";
  button.textContent = "✕";
  button.title = "Finish this workspace";
  button.setAttribute("aria-label", "Finish this workspace");
  const choice = drawFinishChoice(deps, target, "workspace");
  choice.hidden = true;
  button.addEventListener("click", (event) => {
    event.preventDefault();
    event.stopPropagation();
    choice.hidden = !choice.hidden;
  });
  // A click inside the choice is never the row's jump.
  choice.addEventListener("click", (event) => event.stopPropagation());
  cell.append(button, choice);
  return cell;
}

/**
 * The child's topbar context chip text, verbatim. The cell is drawn EMPTY
 * while unset — before the child's topbar has stated its chip — so the row
 * keeps the grid's cells, and never draws a guessed 0.
 */
export function drawFooterChildRowTokens(u: FooterChildRowTokens | undefined): HTMLElement {
  return tokensCell(u?.text);
}

/** How long the child has been open, ticked from its creation instant. */
export function drawFooterChildRowRuntime(
  u: FooterChildRowRuntime,
  deps: ExpandedDeps,
  path: string,
): HTMLElement {
  return runtimeClock(u.startedAtMs, deps, `${path}.started_at_ms`);
}

/** The child's topbar model button text, verbatim; EMPTY while unset. */
export function drawFooterChildRowModel(u: FooterChildRowModel | undefined): HTMLElement {
  return modelCell(u?.text);
}

// ---- the crons panel ------------------------------------------------------

/** The scheduled jobs. NOT jump targets: a job has no feed bubble. */
export function drawFooterExpandedCrons(
  u: FooterExpandedCrons,
  deps: ExpandedDeps,
  path: string,
): HTMLElement[] {
  const rows = u.rows.map((row, index) => drawFooterCronRow(row, deps, `${path}.rows[${index}]`));
  if (u.wakeup !== undefined) rows.unshift(drawFooterWakeupRow(u.wakeup, deps, `${path}.wakeup`));
  return rows;
}

/** The pending wakeup: ◷ · wakeup · reason · countdown. NOT a jump target. */
export function drawFooterWakeupRow(
  u: FooterWakeupRow,
  deps: ExpandedDeps,
  path: string,
): HTMLElement {
  const row = plainRow("crons");
  row.setAttribute("data-wakeup", "");
  row.appendChild(glyph("crons", "◷"));
  row.appendChild(rowText("footer-row-label", "wakeup"));
  if (u.reason !== undefined) row.appendChild(drawFooterWakeupRowReason(u.reason));
  if (u.wakeAt !== undefined) {
    row.appendChild(rowFigures(drawFooterWakeupRowWakeAt(u.wakeAt, deps, `${path}.wake_at`)));
  }
  return row;
}

/** The agent's reason for the wakeup, verbatim. */
export function drawFooterWakeupRowReason(u: FooterWakeupRowReason): HTMLElement {
  return rowText("footer-row-description", u.text);
}

/** The countdown to the wakeup, ticking from the daemon's instant. */
export function drawFooterWakeupRowWakeAt(
  u: FooterWakeupRowWakeAt,
  deps: ExpandedDeps,
  path: string,
): HTMLElement {
  return countdownClock(u.wakeAtMs, deps, `${path}.wake_at_ms`);
}

/** One job: ◷ · schedule · prompt · countdown · markers. */
export function drawFooterCronRow(
  u: FooterCronRow,
  deps: ExpandedDeps,
  path: string,
): HTMLElement {
  const row = plainRow("crons");
  row.appendChild(glyph("crons", "◷"));
  row.appendChild(drawFooterCronRowSchedule(requireMessage(u.schedule, `${path}.schedule`)));
  row.appendChild(drawFooterCronRowPrompt(requireMessage(u.prompt, `${path}.prompt`)));
  if (u.recurring !== undefined) row.appendChild(marker("recurring"));
  if (u.durable !== undefined) row.appendChild(marker("durable"));
  if (u.nextFire !== undefined) {
    row.appendChild(rowFigures(drawFooterCronRowNextFire(u.nextFire, deps, `${path}.next_fire`)));
  }
  return row;
}

/** The vendor-composed human schedule, verbatim. */
export function drawFooterCronRowSchedule(u: FooterCronRowSchedule): HTMLElement {
  return rowText("footer-row-label", u.text);
}

/** The job's prompt, daemon-truncated; what arrives is what is drawn. */
export function drawFooterCronRowPrompt(u: FooterCronRowPrompt): HTMLElement {
  return rowText("footer-row-description", u.text);
}

/**
 * The countdown to the next fire, ticking. The DAEMON resolved the instant from
 * the cron expression; this end only animates the remaining duration.
 */
export function drawFooterCronRowNextFire(
  u: FooterCronRowNextFire,
  deps: ExpandedDeps,
  path: string,
): HTMLElement {
  return countdownClock(u.fireAtMs, deps, `${path}.fire_at_ms`);
}

// ---- shared row parts -----------------------------------------------------

/** The attribute naming a row's detached work, verbatim. */
export const WORK_ID_ATTRIBUTE = "data-work-id";

/** The attribute naming why a row's entry is unresolved (the reason arm). */
export const JUMP_UNRESOLVED_ATTRIBUTE = "data-jump-unresolved";

/**
 * A detached-work row: a click target whose outcome the daemon's `FooterJump`
 * decides.
 *
 * THE ARM IS READ AT DRAW, not at click: an unset jump, an unset arm or an
 * unset reason is a `MalformedView` here, so a row that could not say where
 * its click lands is never drawn as one that silently does nothing.
 */
function jumpRow(
  panelName: FooterPanel,
  workMsg: FooterJumpRowWork | undefined,
  jumpMsg: FooterJump | undefined,
  deps: ExpandedDeps,
  path: string,
): HTMLElement {
  const work = requireMessage(workMsg, `${path}.work`).value;
  const jump = requireMessage(jumpMsg, `${path}.jump`);
  const target: JumpTarget = requireCase(jump.target, `${path}.jump.target`);
  const resolution = jumpResolutionOf(target, `${path}.jump`);
  const key = `${panelName}:${work}`;
  const row = plainRow(panelName);
  row.classList.add("footer-row-jump");
  row.setAttribute(WORK_ID_ATTRIBUTE, work);
  if (target.case === "entry") row.setAttribute("data-jump", target.value.value);
  else row.setAttribute(JUMP_UNRESOLVED_ATTRIBUTE, resolution);
  armButtonRole(row);
  if (deps.notices.standing(key, resolution)) {
    row.setAttribute("data-unreachable", "true");
    row.setAttribute(NOTICE_PENDING, "");
  }
  row.addEventListener("click", (event: MouseEvent) => {
    event.preventDefault();
    void jump_({ panel: panelName, key, work, target, resolution }, deps);
  });
  return row;
}

/** The attribute a row carries between its draw and its finish when a notice stands. */
const NOTICE_PENDING = "data-notice-pending";

/**
 * Close a jump row: the standing notice, if any, is the row's LAST element, so
 * it reads after the figures exactly as the old in-place note did.
 */
function finishJumpRow(row: HTMLElement, into: HTMLElement = row): HTMLElement {
  if (!row.hasAttribute(NOTICE_PENDING)) return row;
  row.removeAttribute(NOTICE_PENDING);
  const note = document.createElement("span");
  note.className = "footer-row-unreachable";
  note.textContent = "not on screen";
  into.appendChild(note);
  return row;
}

/** The generated work element's shape, whichever row kind carried it. */
interface FooterJumpRowWork {
  readonly value: string;
}

/** The jump arm as the click reads it. */
type JumpTarget = Exclude<FooterJump["target"], { case: undefined }>;

/** A click, with everything its outcome and its record need. */
interface JumpClick {
  readonly panel: FooterPanel;
  readonly key: string;
  readonly work: string;
  readonly target: JumpTarget;
  readonly resolution: string;
}

/** Name a jump for the record and the notice: "entry", or the reason arm. */
function jumpResolutionOf(target: JumpTarget, path: string): string {
  switch (target.case) {
    case "entry":
      return "entry";
    case "unresolved":
      return requireCase(target.value.reason, `${path}.unresolved.reason`).case;
    default: {
      const other: { case: string } = target;
      return unreachableArm(`${path}.target`, other.case);
    }
  }
}

/**
 * ONE CLICK, EXACTLY ONE OUTCOME (owner ruling, 2026-09-23): the entry is
 * selected and the feed scrolls to it, OR the row says "not on screen" and the
 * reason is recorded with the row's work id, kind and feed id. Never neither.
 *
 * - `entry`: the feed's detached-work selection (`selectDetachedWork`, the
 *   `detachedWorkSelected` scroll cause). If it lands, any standing notice for
 *   the row goes. If it does not — the reveal could not bring the entry onto
 *   the page, the answer was unreadable, or the call threw — the notice is
 *   raised: the entry is known and still not on screen.
 * - `unresolved`: the daemon already said it cannot name the entry, so the
 *   notice is raised at once and nothing is asked of the feed.
 *
 * Every failure is surfaced, never swallowed: an unreadable answer is logged
 * at error and filed as `frame_undecodable` (the click guard's treatment), any
 * other throw is logged at error with its cause, and in every case the notice
 * is drawn and the unreachable record written.
 */
async function jump_(click: JumpClick, deps: ExpandedDeps): Promise<void> {
  if (click.target.case === "unresolved") {
    notice(click, deps, click.resolution);
    return;
  }
  const entry = click.target.value;
  let reached = false;
  let failed = false;
  try {
    reached = await deps.selectDetachedWork(entry);
  } catch (err) {
    failed = true;
    if (isMalformedView(err)) {
      log.error("the daemon's answer could not be read: {message}", {
        operation: "footer.expanded.jump-undecodable",
        context: { work_id: click.work, kind: click.panel, feed_id: entry.value, path: err.path, cause: err.detail },
      }, { message: err.message });
      deps.ctx.failures.report(frameUndecodable(err.detail, err.path));
    } else {
      log.error("selecting a footer row's entry failed: {err}", {
        operation: "footer.expanded.jump-failed",
        context: { work_id: click.work, kind: click.panel, feed_id: entry.value, cause: String(err) },
      }, { err: String(err) });
    }
  }
  if (reached) {
    log.debug("a footer detached-work row's entry was selected", {
      operation: "footer.expanded.jump-selected",
      context: { work_id: click.work, kind: click.panel, feed_id: entry.value },
    });
    deps.notices.clear(click.key);
    deps.redraw();
    return;
  }
  notice(click, deps, failed ? "entry_selection_failed" : "entry_not_revealed");
}

/**
 * Raise the row's notice, redraw so it is on the glass NOW, and write the
 * record a remediation reads: which work, which kind, which entry (if the
 * daemon knew one), and why it is not on screen.
 */
function notice(click: JumpClick, deps: ExpandedDeps, reason: string): void {
  deps.notices.raise(click.key, click.resolution);
  const record = {
    operation: "footer.expanded.jump-unreachable",
    context: {
      work_id: click.work,
      kind: click.panel,
      feed_id: click.target.case === "entry" ? click.target.value.value : "unresolved",
      jump: click.resolution,
      reason,
    },
  };
  // Every kind draws an entry now (a monitor's is its call's tool-call card),
  // so every miss — an entry the daemon has not drawn, or one it named that
  // the page could not show — is WARN.
  log.warn("a footer detached-work row's entry is not on screen", record);
  deps.redraw();
}

/** A plain panel row, carrying the shared row hook. */
function plainRow(panelName: FooterPanel): HTMLElement {
  const row = document.createElement("div");
  row.className = `footer-row footer-row-${panelName}`;
  row.setAttribute("data-row", "");
  return row;
}

/**
 * The agents panel's line while its rows are empty: drawn only while the
 * fan-wide stop holds the answer that emptied them (see `panelHasEntries`).
 */
function emptyRow(text: string): HTMLElement {
  const empty = document.createElement("div");
  empty.className = "pfooter-sheet-empty footer-row-empty";
  empty.setAttribute("data-empty", "");
  empty.textContent = text;
  return empty;
}

/** One of a row's text spans: its label, description or command, verbatim. */
export function rowText(className: string, text: string): HTMLElement {
  const span = document.createElement("span");
  span.className = className;
  span.textContent = text;
  return span;
}

/** A named glyph element, so the suite can target the glyph and not the text. */
function glyph(name: string, character: string): HTMLElement {
  const el = decorativeElement("span", "footer-glyph");
  el.setAttribute("data-glyph", name);
  el.textContent = character;
  return el;
}

/** A presence marker whose being drawn is the whole fact. */
function marker(name: string): HTMLElement {
  const el = document.createElement("span");
  el.className = "footer-row-marker";
  el.setAttribute("data-marker", name);
  el.textContent = name;
  return el;
}

/** A ticking elapsed clock from an instant on the wire. */
function runtimeClock(startedAtMs: bigint, deps: ExpandedDeps, path: string): HTMLElement {
  return liveElapsedClock(deps.ctx.ticker, "footer-row-clock", msOf(startedAtMs, path));
}

/** A ticking countdown to an instant on the wire. */
export function countdownClock(atMs: bigint, deps: ExpandedDeps, path: string): HTMLElement {
  return footerCountdownSpan(deps.ctx.ticker, "footer-row-clock", "", msOf(atMs, path));
}

/** A row's figures cell: its clock, and its caret on a jump row, in order. */
export function rowFigures(...children: HTMLElement[]): HTMLElement {
  const figures = document.createElement("span");
  figures.className = "footer-row-figures";
  for (const child of children) figures.appendChild(child);
  return figures;
}

/** The jump affordance's caret. */
function caret(): HTMLElement {
  const el = decorativeElement("span", "footer-row-caret");
  el.textContent = "▸";
  return el;
}
