/**
 * The production-checks chip: one pulse glyph immediately right of the
 * persistent-wifi chip, stating whether the workspace's REPOSITORY'S
 * production checks run or are paused (`agentrepl.v1.UpdateProductionPause`).
 * The daemon sets it only in a repository whose lifecycle config turns
 * production checks on, so the strip draws nothing in its place otherwise.
 *
 * THE SAME LOOK AND FEEL AS THE PERSISTENT-WIFI AND REMOTE-CONTROL CHIPS,
 * ANOTHER SYMBOL. The glyph is always black and the standing arm paints the
 * disc: running → a green disc, paused → a white one. The glyph and its disc
 * are drawn through the topbar's one disc drawing (src/topbar/disc-glyph.ts),
 * and the stylesheet's chip rules name this chip's hooks beside the others'.
 *
 * A CONTROL AS WELL AS A STATUS: clicking the glyph opens the chip's menu,
 * drawn as the topbar's other menus are (the reveal layer, `list-rows`, the
 * shared row rule, the one pick path), with the daemon's two rows
 * (`frontend.v1.TopbarProductionChecksMenu`):
 *   - `auto` sends `UpdateProductionPause` for the repository the chip
 *     carries, `pause` while the row is on and `resume` while it is off. A
 *     click on a row a sibling's click already changed is refused
 *     (`already_paused`, `not_paused`) and stated at the chip.
 *   - `run` sends `RunProductionCheck` for that repository: its production
 *     mediator reviews everything production logged and proposes fixes.
 * Neither draws anything on success: every chip redraws from the push a
 * change causes.
 */
import { createControl, type Control } from "../control.js";
import { RunProductionCheckResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_run_production_check_pb";
import { UpdateProductionPauseResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_production_pause_pb";
import type {
  TopbarProductionChecks,
  TopbarProductionChecksAuto,
  TopbarProductionChecksMenu,
  TopbarProductionChecksOptionDetail,
  TopbarProductionChecksOptionLabel,
  TopbarProductionChecksRun,
} from "../../../proto/gen/ts/frontend/v1/topbar_pb";
import type { RepositoryRef } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { createLogger } from "../log.js";
import type { SentenceTable } from "../rpc/refuse.js";
import { requireCase, requireMessage, unreachableArm } from "../rpc/strict.js";
import type { TopbarContext } from "./context.js";
import { drawDiscGlyph, type DiscGlyph } from "./disc-glyph.js";
import { sendPick } from "./pick.js";
import { asAnchor } from "./strip.js";

const log = createLogger("webapp.topbar.production-checks");

/** The reveal's name, and the anchor the chip carries. */
const PRODUCTION_CHECKS_REVEAL = "production-checks";

/** The hook naming a menu row: `auto` or `run`. */
export const PRODUCTION_CHECKS_OPTION_ATTRIBUTE = "data-production-checks-option";

/**
 * The pulse glyph: a flat line with one heartbeat spike, stroked in the
 * current color on the same 24-unit grid as the wifi glyph. It spans x 3..21
 * and y 4..20, symmetric about (12, 12), inside the disc.
 */
export const PULSE_GLYPH_PATHS: readonly string[] = ["M3 12h4l3-8 4 16 3-8h4"];

/** The pulse glyph on its disc, drawn through the topbar's one disc drawing. */
const PULSE_GLYPH: DiscGlyph = {
  glyphClass: "topbar-production-checks-glyph",
  discClass: "topbar-production-checks-disc",
  paths: PULSE_GLYPH_PATHS,
};

/**
 * The standing arm's attribute value. The standing is REQUIRED on a chip the
 * daemon set, so an unset arm is a malformed view.
 */
function standingArm(u: TopbarProductionChecks): "running" | "paused" {
  const standing = requireCase(u.standing, "TopbarProductionChecks.standing");
  switch (standing.case) {
    case "running":
      return "running";
    case "paused":
      return "paused";
    default: {
      const other: { case: string } = standing;
      return unreachableArm("TopbarProductionChecks.standing", other.case);
    }
  }
}

/** Every cause UpdateProductionPause can answer with. */
const UPDATE_PRODUCTION_PAUSE_CAUSES = {
  alreadyPaused: () => "the production checks are already paused",
  notPaused: () => "the production checks are not paused",
  unknownRepository: () => "the daemon holds no such repository",
  checksOff: () => "this repository turns no production checks on",
} as unknown as SentenceTable;

/** Every cause RunProductionCheck can answer with. */
const RUN_PRODUCTION_CHECK_CAUSES = {
  unknownRepository: () => "the daemon holds no such repository",
  checksOff: () => "this repository turns no production checks on",
} as unknown as SentenceTable;

/**
 * The chip, painted from its standing arm, with the daemon's tooltip, and its
 * click opening the menu of the auto and run rows.
 *
 * THE WRAP CARRIES THE ARM AND IS THE MENU'S ANCHOR, as the queue-bypass
 * chip's is: a refusal is drawn inside the wrap beside the button.
 */
export function drawTopbarProductionChecks(u: TopbarProductionChecks, tc: TopbarContext): HTMLElement {
  const standing = standingArm(u);
  const repository = requireMessage(u.repository, "TopbarProductionChecks.repository");
  const menu = requireMessage(u.menu, "TopbarProductionChecks.menu");
  const chip = document.createElement("span");
  chip.className = "topbar-production-checks";
  chip.setAttribute("data-standing", standing);
  chip.title = requireMessage(u.tooltip, "TopbarProductionChecks.tooltip").text;

  const button = createControl();
  button.className = "topbar-production-checks-button";
  button.setAttribute("aria-label", "choose auto or run for the production checks");
  button.append(drawDiscGlyph(PULSE_GLYPH));
  // The chip is the control; see the model selector for the reasoning.
  asAnchor(chip, PRODUCTION_CHECKS_REVEAL);
  const body = (): HTMLElement => drawProductionChecksMenu(menu, repository, tc, chip, button);
  tc.reveals.register(PRODUCTION_CHECKS_REVEAL, PRODUCTION_CHECKS_REVEAL, body);
  button.addEventListener("click", () => {
    tc.reveals.toggle(PRODUCTION_CHECKS_REVEAL, PRODUCTION_CHECKS_REVEAL, body);
  });
  chip.append(button);

  log.debug("drawing the production-checks chip", {
    operation: "topbar.production-checks",
    context: { standing, repository: repository.dir },
  });
  return chip;
}

/** The reveal: the auto row above the run row, as the daemon serves them. */
export function drawProductionChecksMenu(
  menu: TopbarProductionChecksMenu,
  repository: RepositoryRef,
  tc: TopbarContext,
  chip: HTMLElement,
  button: Control,
): HTMLElement {
  const list = document.createElement("div");
  list.className = "topbar-production-checks-options list-rows";
  list.append(
    drawAutoOption(requireMessage(menu.auto, "TopbarProductionChecksMenu.auto"), repository, tc, chip, button),
    drawRunOption(requireMessage(menu.run, "TopbarProductionChecksMenu.run"), repository, tc, chip, button),
  );
  return list;
}

/** The auto row's arm: whether the automatic checks are on. */
function autoArm(row: TopbarProductionChecksAuto): "on" | "off" {
  const standing = requireCase(row.standing, "TopbarProductionChecksAuto.standing");
  switch (standing.case) {
    case "on":
      return "on";
    case "off":
      return "off";
    default: {
      const other: { case: string } = standing;
      return unreachableArm("TopbarProductionChecksAuto.standing", other.case);
    }
  }
}

/** A menu row's two lines: its label and its detail, both verbatim. */
function drawOptionRow(
  option: "auto" | "run",
  label: TopbarProductionChecksOptionLabel | undefined,
  detail: TopbarProductionChecksOptionDetail | undefined,
  owner: string,
): Control {
  const row = createControl();
  row.className = "topbar-production-checks-option";
  row.setAttribute(PRODUCTION_CHECKS_OPTION_ATTRIBUTE, option);
  const name = document.createElement("span");
  name.className = "topbar-production-checks-option-label";
  name.textContent = requireMessage(label, `${owner}.label`).text;
  const line = document.createElement("span");
  line.className = "topbar-production-checks-option-detail";
  line.textContent = requireMessage(detail, `${owner}.detail`).text;
  row.append(name, line);
  return row;
}

/** The auto row, marked selected while the automatic checks run. */
function drawAutoOption(
  auto: TopbarProductionChecksAuto,
  repository: RepositoryRef,
  tc: TopbarContext,
  chip: HTMLElement,
  button: Control,
): Control {
  const arm = autoArm(auto);
  const row = drawOptionRow("auto", auto.label, auto.detail, "TopbarProductionChecksAuto");
  row.toggleAttribute("data-selected", arm === "on");
  row.addEventListener("click", () => {
    void switchProductionChecks(tc, chip, button, row, repository, arm);
  });
  return row;
}

/** The run row. */
function drawRunOption(
  run: TopbarProductionChecksRun,
  repository: RepositoryRef,
  tc: TopbarContext,
  chip: HTMLElement,
  button: Control,
): Control {
  const row = drawOptionRow("run", run.label, run.detail, "TopbarProductionChecksRun");
  row.addEventListener("click", () => {
    void runProductionCheck(tc, chip, button, row, repository);
  });
  return row;
}

/**
 * Send `UpdateProductionPause` for the chip's repository: `pause` when the
 * auto row was DRAWN on, `resume` when it was off.
 */
async function switchProductionChecks(
  tc: TopbarContext,
  chip: HTMLElement,
  button: Control,
  row: Control,
  repository: RepositoryRef,
  drawn: "on" | "off",
): Promise<void> {
  const action = drawn === "on" ? "pause" : "resume";
  // AT INFO: a person's click that stops or starts the production mediator
  // is exactly the edge someone asks about afterwards.
  log.info("the reader switched the automatic production checks", {
    operation: "topbar.production-checks-switch",
    context: { drawn, action, repository: repository.dir },
  });
  await sendPick(
    {
      rpc: "UpdateProductionPause",
      send: (client) =>
        client.updateProductionPause({
          repository,
          action: action === "pause" ? { case: "pause", value: {} } : { case: "resume", value: {} },
        }),
      schema: UpdateProductionPauseResponseSchema,
      causes: UPDATE_PRODUCTION_PAUSE_CAUSES,
      malformedOperation: "topbar.production-checks-switch",
      unreadableOperation: "topbar.production-checks-malformed-refusal",
    },
    tc,
    chip,
    button,
    row,
  );
}

/** Send `RunProductionCheck` for the chip's repository. */
async function runProductionCheck(
  tc: TopbarContext,
  chip: HTMLElement,
  button: Control,
  row: Control,
  repository: RepositoryRef,
): Promise<void> {
  // AT INFO, as the switch is: a run starts a long mediator turn.
  log.info("the reader started an on-demand production run", {
    operation: "topbar.production-checks-run",
    context: { repository: repository.dir },
  });
  await sendPick(
    {
      rpc: "RunProductionCheck",
      send: (client) => client.runProductionCheck({ repository }),
      schema: RunProductionCheckResponseSchema,
      causes: RUN_PRODUCTION_CHECK_CAUSES,
      malformedOperation: "topbar.production-checks-run",
      unreadableOperation: "topbar.production-checks-malformed-refusal",
    },
    tc,
    chip,
    button,
    row,
  );
}
