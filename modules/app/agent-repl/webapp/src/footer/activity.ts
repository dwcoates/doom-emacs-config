/**
 * activity — the strip's activity cell: the one elastic segment, and the one
 * place the daemon's activity is drawn.
 *
 * EACH STATUS HAS ONE SOURCE (footer.proto, the status family's rules): its
 * arm's `activity` message holds the one thing that status shows, so nothing
 * here ranks a line against another. Idle, interrupted, merged, background and
 * turn failed show the workspace's activity sentence or, with none set, the
 * account's usage; a running or gated turn shows the usage, or how long the
 * vendor has been silent; waiting shows its wakeup; merging its step;
 * finishing what blocks it; and every fault its one plain-English cause.
 *
 * WHAT STANDS OVER THIS LINE IS NOT HERE. A deploy's progress is the strip's
 * own field, drawn in the cell in place of the status's line
 * (`drawFooterDeployActivity`), and the page's own lines (a daemon restart, an
 * editor notice, a hovered bubble, the workspace's move) are the footer's
 * (footer.ts, `pageLine`).
 *
 * COLOUR ON TYPED DATUMS. A statically typed datum inside an activity — a sha,
 * a retry attempt, a count, an allowance percentage — is drawn as its own
 * coloured span (`tones.ts`), because those are the figures a reader tracks
 * across pushes and the composed prose around them is not.
 *
 * TEXT IS NEVER CUT HERE. The grow cell ellipsizes by CSS (`.pfooter-grow`),
 * and this module draws what it was sent, whole.
 *
 * CLOCKS TICK HERE, NOT ON THE WIRE. A wakeup, a give-up deadline and a
 * usage reset count down to their instants, and a line's age counts up from
 * its own — all off the shared ticker, and none of them is ever pushed.
 */
import type {
  FooterActivityCause,
  FooterActivitySettled,
  FooterActivityUsage,
  FooterActivityUsageFigures,
  FooterAllowance,
  FooterMoney,
  FooterMonthlySpend,
  FooterStatusActivityAt,
  FooterStatusActivityGatedCall,
  FooterStatusActivityQuestionLead,
  FooterStatusActivityRetrying,
  FooterStatusActivityUpdate,
  FooterStatusActivityUpdateComponent,
  FooterStatusActivityUpdateNote,
  FooterStatusActivityUpdateWaiting,
  FooterStatusActivityVendorSilence,
  FooterStatusActivityWakeup,
  FooterStatusFinishingActivity,
  FooterStatusMergingActivity,
  FooterStatusMergingLine,
  FooterStatusNetworkFaultActivity,
  FooterStatusVendorFaultActivity,
  FooterStatusVendorFaultCause,
  FooterStatusWaitingActivity,
  FooterStatusWorkingActivity,
  FooterWeeklyAllowance,
  FooterWeeklyModelAllowances,
} from "../../../proto/gen/ts/frontend/v1/footer_pb";
import { formatAge, formatCountdown, formatTickedElapsed } from "../duration.js";
import type { Ticker } from "../clock.js";
import { createLogger } from "../log.js";
import type { AppContext } from "../rpc/context.js";
import {
  msOf,
  requireCase,
  requireMessage,
  unreachableArm,
} from "../rpc/strict.js";
import { lineCell, type DrawnLine } from "./activity-cell.js";
import { footerAgeSpan, footerClockSpan } from "./clock-span.js";
import { drawFooterStatusActivityMergeStep } from "./merge-step.js";
import { statusWords, textLine } from "./parts.js";
import { paceColor, pressurePercentColor } from "../pressure-color.js";
import { MalformedView } from "../rpc/malformed.js";
import { activityDatumClass } from "./tones.js";

const log = createLogger("webapp.footer.activity");

/** What a line needs to draw: the page, for the ticker its figures ride. */
export interface ActivityDeps {
  ctx: AppContext;
}

/** Every status arm's activity message, as one type to walk. */
export type FooterActivity =
  | FooterActivitySettled
  | FooterActivityUsage
  | FooterActivityCause
  | FooterStatusWorkingActivity
  | FooterStatusWaitingActivity
  | FooterStatusMergingActivity
  | FooterStatusVendorFaultActivity
  | FooterStatusNetworkFaultActivity
  | FooterStatusFinishingActivity;

// ---- the cell ---------------------------------------------------------------

/**
 * The activity cell for a status's one source, with the kind of line drawn
 * stamped on it as `data-arm`.
 */
export function drawFooterStatusActivity(
  activity: FooterActivity,
  deps: ActivityDeps,
  path: string,
): HTMLElement {
  const drawn = drawActivity(activity, deps, path);
  log.debug("drawing the activity line: {arm}", {
    operation: "footer.strip.activity",
    context: {},
  }, { arm: drawn.arm });
  return lineCell(drawn, deps.ctx.ticker);
}

/** The activity cell for a deploy's progress, which stands over the status's line. */
export function drawFooterDeployActivity(
  deploy: FooterStatusActivityUpdate,
  deps: ActivityDeps,
  path: string,
): HTMLElement {
  log.debug("drawing the deploy's progress as the activity line", { operation: "footer.strip.deploy", context: {} });
  return lineCell(
    { arm: "deploy", line: drawFooterStatusActivityUpdate(deploy, path), age: null },
    deps.ctx.ticker,
  );
}

/** The one line an activity message draws. */
function drawActivity(activity: FooterActivity, deps: ActivityDeps, path: string): DrawnLine {
  switch (activity.$typeName) {
    case "frontend.v1.FooterActivityUsage":
      return usageLine(activity, deps, path);
    case "frontend.v1.FooterActivitySettled":
      return settledLine(activity, deps, path);
    case "frontend.v1.FooterActivityCause":
      return causeLine(activity, deps, path);
    case "frontend.v1.FooterStatusWorkingActivity":
      return workingLine(activity, deps, path);
    case "frontend.v1.FooterStatusWaitingActivity":
      return waitingLine(activity, deps, path);
    case "frontend.v1.FooterStatusMergingActivity":
      return mergingLine(activity, deps, path);
    case "frontend.v1.FooterStatusVendorFaultActivity":
      return vendorFaultLine(activity, deps, path);
    case "frontend.v1.FooterStatusNetworkFaultActivity":
      return networkFaultLine(activity, deps, path);
    case "frontend.v1.FooterStatusFinishingActivity":
      return finishingLine(activity, deps, path);
    default: {
      const other: { $typeName: string } = activity;
      return unreachableArm(path, other.$typeName);
    }
  }
}

/** The account's usage: always true while it stands, so it carries no age. */
function usageLine(u: FooterActivityUsage, deps: ActivityDeps, path: string): DrawnLine {
  return { arm: "usage", line: drawFooterActivityUsage(u, deps, path), age: null };
}

/**
 * The workspace's own activity sentence, verbatim, or the usage with none set.
 * The sentence says what the last turn did and stands until the next one
 * replaces it, so it carries no age.
 */
function settledLine(u: FooterActivitySettled, deps: ActivityDeps, path: string): DrawnLine {
  const source = requireCase(u.source, `${path}.source`);
  switch (source.case) {
    case "sentence":
      return { arm: source.case, line: textLine("footer-activity-sentence", source.value.text), age: null };
    case "usage":
      return usageLine(source.value, deps, `${path}.usage`);
    default: {
      const other: { case: string } = source;
      return unreachableArm(`${path}.source`, other.case);
    }
  }
}

/** A fault's one plain-English cause, verbatim, and how long it has stood. */
function causeLine(u: FooterActivityCause, deps: ActivityDeps, path: string): DrawnLine {
  return {
    arm: "cause",
    line: textLine("footer-activity-cause", u.text),
    age: drawFooterStatusActivityAt(requireMessage(u.at, `${path}.at`), deps, `${path}.at`),
  };
}

/** A running turn: the usage, or how long the vendor has said nothing. */
function workingLine(u: FooterStatusWorkingActivity, deps: ActivityDeps, path: string): DrawnLine {
  const line = requireCase(u.line, `${path}.line`);
  switch (line.case) {
    case "usage":
      return usageLine(line.value, deps, `${path}.usage`);
    case "vendorSilence":
      // THE VENDOR'S SILENCE IS ITS OWN AGE: the line reads "no API response
      // for 1m 12s", so a trailing "· 1m 12s ago" would say it twice.
      return {
        arm: line.case,
        line: drawFooterStatusActivityVendorSilence(line.value, deps, `${path}.vendor_silence`),
        age: null,
      };
    default: {
      const other: { case: string } = line;
      return unreachableArm(`${path}.line`, other.case);
    }
  }
}

/** What the client says while an interrupt lands. */
export const INTERRUPTING_TEXT = "stopping the current turn…";

/** A parked session: its wakeup, the interrupt landing, or the usage. */
function waitingLine(u: FooterStatusWaitingActivity, deps: ActivityDeps, path: string): DrawnLine {
  const line = requireCase(u.line, `${path}.line`);
  switch (line.case) {
    case "wakeup":
      return { arm: line.case, line: drawFooterStatusActivityWakeup(line.value, deps, `${path}.wakeup`), age: null };
    case "interrupting":
      return { arm: line.case, line: textLine("footer-activity-interrupting", INTERRUPTING_TEXT), age: null };
    case "usage":
      return usageLine(line.value, deps, `${path}.usage`);
    default: {
      const other: { case: string } = line;
      return unreachableArm(`${path}.line`, other.case);
    }
  }
}

/** A merge in flight: its step's own line, or the usage for a step with none. */
function mergingLine(u: FooterStatusMergingActivity, deps: ActivityDeps, path: string): DrawnLine {
  const line = requireCase(u.line, `${path}.line`);
  switch (line.case) {
    case "step": {
      const at = `${path}.step.at`;
      const step = drawMergingStep(line.value, `${path}.step`);
      return { ...step, age: drawFooterStatusActivityAt(requireMessage(line.value.at, at), deps, at) };
    }
    case "usage":
      return usageLine(line.value, deps, `${path}.usage`);
    default: {
      const other: { case: string } = line;
      return unreachableArm(`${path}.line`, other.case);
    }
  }
}

/** The step's line: the step itself, or the ask the merge's own agent waits on. */
function drawMergingStep(u: FooterStatusMergingLine, path: string): Pick<DrawnLine, "arm" | "line"> {
  const line = requireCase(u.line, `${path}.line`);
  switch (line.case) {
    case "mergeStep":
      return { arm: line.case, line: drawFooterStatusActivityMergeStep(line.value, `${path}.merge_step`) };
    case "gatedCall":
      return { arm: line.case, line: drawFooterStatusActivityGatedCall(line.value) };
    case "questionLead":
      return { arm: line.case, line: drawFooterStatusActivityQuestionLead(line.value) };
    default: {
      const other: { case: string } = line;
      return unreachableArm(`${path}.line`, other.case);
    }
  }
}

/** A vendor that cannot serve: why, or the retry in progress. */
function vendorFaultLine(u: FooterStatusVendorFaultActivity, deps: ActivityDeps, path: string): DrawnLine {
  const line = requireCase(u.line, `${path}.line`);
  switch (line.case) {
    case "cause":
      return vendorCauseLine(line.value, deps, `${path}.cause`);
    case "retrying":
      return { arm: line.case, line: drawFooterStatusActivityRetrying(line.value, deps, `${path}.retrying`), age: null };
    default: {
      const other: { case: string } = line;
      return unreachableArm(`${path}.line`, other.case);
    }
  }
}

/**
 * Why the vendor cannot serve. A rate limit or an overload that stated a wait
 * counts down to its end beside the cause, then says the wait is over.
 */
function vendorCauseLine(u: FooterStatusVendorFaultCause, deps: ActivityDeps, path: string): DrawnLine {
  const cause = causeLine(requireMessage(u.cause, `${path}.cause`), deps, `${path}.cause`);
  if (u.retryAt === undefined) return cause;
  const atMs = msOf(u.retryAt.atMs, `${path}.retry_at.at_ms`);
  cause.line.append(
    " · ",
    footerClockSpan(deps.ctx.ticker, "countdown", "footer-turn-retry", (span, nowMs) => {
      const remaining = atMs - nowMs;
      span.toggleAttribute("data-ready", remaining <= 0);
      span.textContent = remaining > 0 ? `retry in ${remainingLabel(remaining)}` : "ready to retry";
    }),
  );
  return cause;
}

/**
 * The unreachable network, then the pending retry when one waits for it: a
 * failed turn agent-repl retries draws no failure in the feed, so this line is
 * where it is accounted for (owner ruling, 2026-11-15).
 */
function networkFaultLine(u: FooterStatusNetworkFaultActivity, deps: ActivityDeps, path: string): DrawnLine {
  const cause = causeLine(requireMessage(u.cause, `${path}.cause`), deps, `${path}.cause`);
  if (u.retry !== undefined) {
    cause.line.append(textLine("footer-activity-network-retry", " · retrying when the network returns"));
  }
  return cause;
}

/** What blocks the workspace's finish, verbatim, and since when. */
function finishingLine(u: FooterStatusFinishingActivity, deps: ActivityDeps, path: string): DrawnLine {
  const blockers = requireMessage(u.blockers, `${path}.blockers`);
  return {
    arm: "blockers",
    line: textLine("footer-activity-blockers", blockers.text),
    age: drawFooterStatusActivityAt(requireMessage(u.at, `${path}.at`), deps, `${path}.at`),
  };
}

// ---- the account's usage ----------------------------------------------------

/** The usage line before anything is known of the account's usage. */
export const USAGE_UNOBSERVED_TEXT = "usage not yet seen for this account";

/**
 * THE ACCOUNT'S USAGE. Its allowances read "weekly 12% · resets in 3d |
 * overage 4% · resets in 2h 5m", and an account billed by its spend reads
 * "$1,993.96 of $12,000 this month".
 *
 * IT IS NEVER EMPTY (owner ruling, 2026-10-06): an account never observed
 * reads "usage not yet seen for this account".
 * The figures ellipsize (in the fixed order of `orderedAllowances`) inside an
 * inline flex box no wider than the cell.
 */
export function drawFooterActivityUsage(
  u: FooterActivityUsage,
  deps: ActivityDeps,
  path: string,
): HTMLElement {
  const line = document.createElement("span");
  line.className = "footer-activity-usage";
  const chosen = requireCase(u.line, `${path}.line`);
  line.setAttribute("data-line", chosen.case);
  switch (chosen.case) {
    case "figures":
      line.append(...drawFooterActivityUsageFigures(chosen.value, deps, `${path}.figures`));
      break;
    case "unobserved":
      line.textContent = USAGE_UNOBSERVED_TEXT;
      break;
    default: {
      const other: { case: string } = chosen;
      return unreachableArm(`${path}.line`, other.case);
    }
  }
  return line;
}

/**
 * The usage line's figures: EVERY window the vendor figured, in the fixed
 * order of `orderedAllowances`.
 *
 * AN ALLOWANCE THE PRODUCER LEFT UNSET IS DRAWN ABSENT, never required: a
 * figure nobody reported is never drawn. The overage window is drawn beside
 * the other two when the vendor reported one, which most accounts never do,
 * and the monthly spend when a plan-usage read stated one.
 *
 * THE STRIP DRAWS THE FIGURES LAST READ, never a "usage unread" caveat (owner
 * ruling of 2026-09-15).
 */
export function drawFooterActivityUsageFigures(
  u: FooterActivityUsageFigures,
  deps: ActivityDeps,
  path: string,
): HTMLElement[] {
  const ordered = orderedAllowances(u);
  if (ordered.length === 0) return [];
  const figures = document.createElement("span");
  figures.className = "footer-rate-figures";
  ordered.forEach((allowance, index) => {
    if (index > 0) figures.append(...drawFooterRateDivider());
    figures.appendChild(drawLabelledAllowance(allowance, deps, path));
  });
  return [figures];
}

/**
 * The gap on EACH side of the usage line's "|": exactly three spaces (owner
 * ruling, 2026-10-02). They are NO-BREAK spaces, which white-space collapsing
 * never folds into one, and they are drawn in the line's own font and color.
 */
export const FOOTER_RATE_SEPARATOR_GAP = "\u00a0".repeat(3);

/**
 * Everything drawn between two allowances on the usage line: the
 * gap, the "|", the gap. The one place the divider is composed, so no caller
 * can space it differently.
 */
export function drawFooterRateDivider(): [string, HTMLElement, string] {
  return [
    FOOTER_RATE_SEPARATOR_GAP,
    drawFooterRateSeparator(),
    FOOTER_RATE_SEPARATOR_GAP,
  ];
}

/**
 * The "|" between two allowances on the usage line, drawn blue
 * (`--footer-rate-separator`) and bold so the figures it divides read as
 * separate windows (owner rulings, 2026-09-30 and 2026-10-02). The gaps around
 * it stay the line's (`drawFooterRateDivider`).
 */
export function drawFooterRateSeparator(): HTMLElement {
  const separator = document.createElement("span");
  separator.className = "footer-rate-separator";
  separator.textContent = "|";
  return separator;
}

/**
 * A footer percentage, "42%": a 0..1 figure on the wire drawn as a whole
 * percent, colored by how full it is (`pressurePercentColor`). Every percentage
 * the footer draws goes through here, so none is ever drawn unpainted.
 */
export function drawFooterPercent(fraction: number): HTMLElement {
  const figure = Math.round(fraction * 100);
  const percent = document.createElement("span");
  percent.className = "footer-percent";
  percent.setAttribute("data-datum", "percent");
  percent.textContent = `${String(figure)}%`;
  paintPressure(percent, fraction);
  return percent;
}

/**
 * Color a footer figure by how full it is: a 0..1 fraction on the wire, as
 * the whole percent it would be drawn, through `pressurePercentColor`. THE ONE
 * GRADIENT PATH for every footer figure that says how full something is.
 */
export function paintPressure(figure: HTMLElement, fraction: number): void {
  figure.style.color = pressurePercentColor(Math.round(fraction * 100));
}

/**
 * One drawable allowance, under the label the strip and the sheet both use:
 * a single window (overage), the weekly element, which carries the per-model
 * weekly windows beside the account-wide one, or the monthly spend.
 */
export type LabelledAllowance =
  | { readonly kind: "single"; readonly label: string; readonly value: FooterAllowance }
  | { readonly kind: "weekly"; readonly label: "weekly"; readonly value: FooterWeeklyAllowance }
  | { readonly kind: "spend"; readonly label: "monthly_spend"; readonly value: FooterMonthlySpend };

/**
 * The windows the producer figured, ALWAYS in the one fixed order weekly,
 * overage, monthly spend (owner ruling, 2026-10-08): which window stands left of the blue
 * "|" and which right never changes. Nothing about a window's figure —
 * newsworthiness, status, a reset — reorders the line; `newsworthy` only
 * emphasizes.
 * The strip and the tokens sheet draw exactly this list, each entry through
 * `drawLabelledAllowance`.
 */
export function orderedAllowances(
  u: FooterActivityUsageFigures,
): LabelledAllowance[] {
  const present: LabelledAllowance[] = [];
  if (u.weekly !== undefined)
    present.push({ kind: "weekly", label: "weekly", value: u.weekly });
  if (u.overage !== undefined)
    present.push({ kind: "single", label: "overage", value: u.overage });
  if (u.monthlySpend !== undefined)
    present.push({ kind: "spend", label: "monthly_spend", value: u.monthlySpend });
  return present;
}

/**
 * One entry of `orderedAllowances`, drawn: the one place the strip and the
 * tokens sheet turn an entry into its cell, so neither can draw an entry the
 * other draws differently. `path` is the usage message's own.
 */
export function drawLabelledAllowance(
  allowance: LabelledAllowance,
  deps: ActivityDeps,
  path: string,
): HTMLElement {
  const at = `${path}.${allowance.label}`;
  switch (allowance.kind) {
    case "single":
      return drawFooterAllowance(allowance.value, allowance.label, deps, at);
    case "weekly":
      return drawFooterWeeklyAllowance(allowance.value, deps, at);
    case "spend":
      return drawFooterMonthlySpend(allowance.value, at);
    default: {
      const other: { kind: string } = allowance;
      return unreachableArm(path, other.kind);
    }
  }
}

/**
 * The space between the spent figure and the words after it: a NO-BREAK
 * space, because the usage line is an inline flex box and an ordinary space
 * leading the text after the figure is collapsed away (the same reason
 * `FOOTER_RATE_SEPARATOR_GAP` is one).
 */
export const MONTHLY_SPEND_GAP = "\u00a0";

/**
 * The account's month-to-date spend: "$1,993.96 of $12,000 this month", or
 * "$1,993.96 this month" with no monthly limit. The vendor states no
 * billing-period reset, so none is drawn and the element never lapses.
 *
 * A CAPPED SPENT FIGURE WEARS THE PERCENT GRADIENT, driven by the daemon's
 * spent / limit (`utilization`) through the one path every footer percentage
 * takes (`paintPressure`); the limit and the words stay the line's color. An
 * uncapped spend has no fullness to paint.
 */
export function drawFooterMonthlySpend(u: FooterMonthlySpend, path: string): HTMLElement {
  const cell = document.createElement("span");
  cell.className = "footer-allowance footer-monthly-spend";
  cell.setAttribute("data-allowance", "monthly_spend");
  const spent = document.createElement("span");
  spent.className = "footer-monthly-spent";
  spent.setAttribute("data-datum", "spent");
  spent.textContent = formatMoney(requireMessage(u.spent, `${path}.spent`), `${path}.spent`);
  const limit = requireCase(u.limit, `${path}.limit`);
  cell.setAttribute("data-limit", limit.case);
  switch (limit.case) {
    case "capped": {
      const cap = formatMoney(requireMessage(limit.value.limit, `${path}.capped.limit`), `${path}.capped.limit`);
      paintPressure(spent, limit.value.utilization);
      cell.append(spent, `${MONTHLY_SPEND_GAP}of ${cap} this month`);
      break;
    }
    case "uncapped":
      cell.append(spent, `${MONTHLY_SPEND_GAP}this month`);
      break;
    default: {
      const other: { case: string } = limit;
      return unreachableArm(`${path}.limit`, other.case);
    }
  }
  return cell;
}

/**
 * An amount of money as the footer draws it: the currency's major unit, with
 * the minor digits only when the amount has any, so 1_200_000 USD cents reads
 * "$12,000" and 199_396 reads "$1,993.96". A currency code the runtime cannot
 * name is refused at PATH, never drawn.
 */
export function formatMoney(m: FooterMoney, path: string): string {
  let digits: number;
  try {
    digits = new Intl.NumberFormat("en-US", { style: "currency", currency: m.currency })
      .resolvedOptions().maximumFractionDigits ?? 0;
  } catch (err) {
    throw new MalformedView(`${path}.currency`, `${JSON.stringify(m.currency)} is not a currency: ${String(err)}`);
  }
  const scale = 10n ** BigInt(digits);
  const whole = m.amountMinor % scale === 0n;
  const amount = Number(m.amountMinor) / Number(scale);
  return new Intl.NumberFormat("en-US", {
    style: "currency",
    currency: m.currency,
    minimumFractionDigits: whole ? 0 : digits,
    maximumFractionDigits: whole ? 0 : digits,
  }).format(amount);
}

// ---- the kinds' lines -------------------------------------------------------

/** The gated call's composed line, verbatim. */
export function drawFooterStatusActivityGatedCall(
  u: FooterStatusActivityGatedCall,
): HTMLElement {
  return textLine("footer-activity-gated-call", u.text);
}

/** The open batch's composed lead, verbatim. */
export function drawFooterStatusActivityQuestionLead(
  u: FooterStatusActivityQuestionLead,
): HTMLElement {
  return textLine("footer-activity-question-lead", u.text);
}

/**
 * A DEPLOY'S PROGRESS: the phase, then what it acts on, then what the deploy
 * left for later on this workspace — "building · shim, webapp, daemon",
 * "waiting · 1 turn, 2 background · shim when idle". A FINISHED deploy is
 * not drawn: the daemon clears the strip's deploy field with it.
 *
 * Every word is an arm NAME, rendered lowercase with spaces by the same rule
 * the status cells follow (footer.proto); the daemon composes no sentence for
 * this line and this end adds only the separators and the count nouns. The
 * counts are the line's typed figures, so they wear the figure colour.
 */
export function drawFooterStatusActivityUpdate(
  u: FooterStatusActivityUpdate,
  path: string,
): HTMLElement {
  const line = document.createElement("span");
  line.className = "footer-activity-update";
  const phase = requireCase(u.phase, `${path}.phase`);
  line.setAttribute("data-phase", phase.case);
  line.appendChild(document.createTextNode(statusWords(phase.case)));
  switch (phase.case) {
    case "building":
      appendComponents(
        line,
        phase.value.components,
        `${path}.building.components`,
      );
      break;
    case "restartingServices":
      appendComponents(
        line,
        phase.value.services,
        `${path}.restarting_services.services`,
      );
      break;
    case "waiting":
      appendWaitingCounts(line, phase.value);
      break;
    case "installing":
    case "handingOver":
      break;
    default: {
      const other: { case: string } = phase;
      return unreachableArm(`${path}.phase`, other.case);
    }
  }
  appendUpdateNotes(line, u.notes, path);
  return line;
}

/**
 * " · shim when idle" — what a deploy left for later on this workspace, by arm
 * name.
 */
function appendUpdateNotes(
  line: HTMLElement,
  notes: readonly FooterStatusActivityUpdateNote[],
  path: string,
): void {
  notes.forEach((note, i) => {
    const arm = requireCase(note.note, `${path}.notes[${i}].note`);
    line.appendChild(document.createTextNode(` · ${statusWords(arm.case)}`));
  });
}

/** " · shim, webapp" — the components a phase acts on, by arm name. */
function appendComponents(
  line: HTMLElement,
  components: FooterStatusActivityUpdateComponent[],
  path: string,
): void {
  if (components.length === 0) return;
  const names = components.map((c, i) =>
    statusWords(requireCase(c.component, `${path}[${i}].component`).case),
  );
  line.appendChild(document.createTextNode(` · ${names.join(", ")}`));
}

/** " · 1 turn, 2 background" — what the workspace's move waits on. */
function appendWaitingCounts(
  line: HTMLElement,
  waiting: FooterStatusActivityUpdateWaiting,
): void {
  const figures: [number, string, string][] = [
    [waiting.turns, "turn", "turns"],
    [waiting.background, "background", "background"],
  ];
  let first = true;
  for (const [count, one, many] of figures) {
    if (count === 0) continue;
    line.appendChild(document.createTextNode(first ? " · " : ", "));
    first = false;
    const figure = document.createElement("span");
    figure.className = activityDatumClass("count");
    figure.setAttribute("data-datum", "count");
    figure.textContent = String(count);
    line.appendChild(figure);
    line.appendChild(document.createTextNode(` ${count === 1 ? one : many}`));
  }
}

/**
 * The vendor call being retried: "attempt 9 of 11 · next try in 12s". The attempt is the request's own count, the first retry its
 * second attempt, and the limit the vendor's own, drawn only when it stated
 * one. It read "retry #2" for the first retry until 2026-10-21: an attempt
 * number under a retry's name.
 *
 * THE NEXT ATTEMPT IS SHIPPED AS AN INSTANT and counts down here on the shared
 * ticker. The line is always a countdown (owner ruling, 2026-10-20): once the
 * instant passes with no newer attempt pushed, it holds at "next try in 0s"
 * rather than counting up how late the vendor is. Agent-repl's own retry
 * reads "retrying now" in its place from the moment it is made, and "waits
 * for the network" while it waits for the network fault to resolve.
 */
export function drawFooterStatusActivityRetrying(
  u: FooterStatusActivityRetrying,
  deps: ActivityDeps,
  path: string,
): HTMLElement {
  const line = document.createElement("span");
  line.className = "footer-activity-retrying";
  line.appendChild(document.createTextNode("attempt "));
  const attempt = document.createElement("span");
  attempt.className = activityDatumClass("attempt");
  attempt.setAttribute("data-datum", "attempt");
  attempt.textContent = String(u.attempt);
  line.appendChild(attempt);
  if (u.maxAttempt !== undefined) {
    line.appendChild(document.createTextNode(` of ${u.maxAttempt}`));
  }
  // THE NEXT-ATTEMPT CLAUSE, as the daemon resolved it. Agent-repl's own retry
  // being made says so, stated where the retry is made (owner ruling,
  // 2026-10-21); one waiting for the network says that instead, since it has
  // no instant to count down to. An unset clause is a vendor that stated no
  // schedule, which draws nothing there.
  switch (u.next.case) {
    case "retryingNow":
      line.appendChild(document.createTextNode(" · retrying now"));
      break;
    case "awaitingNetwork":
      line.appendChild(document.createTextNode(" · waits for the network"));
      break;
    case "nextAttempt":
      line.appendChild(document.createTextNode(" · "));
      line.appendChild(
        drawNextAttempt(u.next.value, deps, `${path}.next_attempt`),
      );
      break;
    case undefined:
      break;
  }
  return line;
}

/**
 * The vendor's silence under the `waiting` step: "no API response for 1m 12s
 * · response not started · last heard: read finished". The silence counts up
 * from `heard_at`, the moment the vendor was last heard from, on
 * the shared ticker. Where the response stands is the arm the daemon set; what
 * was last heard is the daemon's words, drawn verbatim.
 */
export function drawFooterStatusActivityVendorSilence(
  u: FooterStatusActivityVendorSilence,
  deps: ActivityDeps,
  path: string,
): HTMLElement {
  const heardMs = msOf(requireMessage(u.heardAt, `${path}.heard_at`).atMs, `${path}.heard_at.at_ms`);
  const response = requireCase(u.response, `${path}.response`);
  let stage: string;
  switch (response.case) {
    case "notStarted":
      stage = "response not started";
      break;
    case "stalled":
      stage = "response stalled";
      break;
    default: {
      const other: { case: string } = response;
      return unreachableArm(`${path}.response`, other.case);
    }
  }
  const lastHeard = requireMessage(
    response.value.lastHeard,
    `${path}.response.${response.case}.last_heard`,
  );
  const line = document.createElement("span");
  line.className = "footer-activity-vendor-silence";
  line.appendChild(
    footerClockSpan(deps.ctx.ticker, "age", "footer-vendor-silence-for", (span, nowMs) => {
      span.textContent = `no API response for ${formatTickedElapsed(nowMs - heardMs)}`;
    }),
  );
  line.appendChild(document.createTextNode(` · ${stage} · last heard: ${lastHeard.text}`));
  return line;
}

/**
 * "next try in 12s" ticking down to the vendor's promised instant at second
 * resolution, holding at "next try in 0s" once it has passed.
 */
function drawNextAttempt(
  u: FooterStatusActivityAt,
  deps: ActivityDeps,
  path: string,
): HTMLElement {
  return footerCountdownSpan(
    deps.ctx.ticker,
    "footer-next-attempt",
    "next try in ",
    msOf(u.atMs, `${path}.at_ms`),
  );
}

/**
 * The wakeup countdown: "wakes in 4m 12s", plus the agent's reason when it gave
 * one. A FUTURE deadline is shipped and the remaining duration is drawn, so the
 * span ticks down through the shared clock.
 */
export function drawFooterStatusActivityWakeup(
  u: FooterStatusActivityWakeup,
  deps: ActivityDeps,
  path: string,
): HTMLElement {
  const line = document.createElement("span");
  line.className = "footer-activity-wakeup";
  line.appendChild(
    footerCountdownSpan(
      deps.ctx.ticker,
      undefined,
      "wakes in ",
      msOf(u.wakeAtMs, `${path}.wake_at_ms`),
    ),
  );
  if (u.reason !== undefined) {
    line.appendChild(document.createTextNode(` · ${u.reason.text}`));
  }
  return line;
}

/**
 * One allowance: "overage 72% · resets in 1h 5m".
 *
 * `utilization` is 0..1 on the wire and a PERCENTAGE on screen — display
 * formatting of one shipped figure, not a derivation of a second one — and
 * `resets_at_s` is the vendor's own SECONDS, converted once here.
 *
 * ONLY THE PERCENTAGE IS COLORED (owner ruling, 2026-09-30), by how full it
 * is (`drawFooterPercent`); the label and the reset countdown are plain text.
 * The vendor's verdict rides as `data-arm` and its sentence as the title.
 *
 * AN UNSET STATUS IS LEGAL AND MEANS "NO VERDICT YET": the vendor's event
 * stated no status, or the verdict lapsed with its window, so an allowance
 * with no arm draws untitled, and gains the title and the `data-arm` on the
 * push that carries one.
 *
 * A FIGURE IS TRUE ONLY UNTIL ITS RESET (footer.proto `resets_at_s`). The
 * figures are the last ones read, possibly before a daemon restart, so once
 * the clock passes the reset the allowance draws "overage reset since last
 * seen" with NO percentage and no verdict, marked `data-lapsed`, until a newer
 * push carries a fresh figure.
 */
export function drawFooterAllowance(
  u: FooterAllowance,
  label: string,
  deps: ActivityDeps,
  path: string,
): HTMLElement {
  return drawAllowanceCell(u, label, [], false, deps, path);
}

/**
 * The weekly element: "weekly 40% (overall) (12% opus 30% sonnet) · resets
 * in 3d" (owner ruling, 2026-10-23).
 *
 * The account-wide window draws exactly as any allowance does, and is
 * labelled "(overall)" only when the per-model windows stand beside it; with
 * none it reads "weekly 40% · resets in 3d". The per-model windows follow in
 * parentheses, each its own percentage, verdict and lapse
 * (`drawWeeklyModels`); the countdown is the overall window's. With no
 * overall figure the element reads "weekly (12% opus 30% sonnet)", with no
 * countdown.
 *
 * WHEN THE OVERALL WINDOW LAPSES, THE WHOLE ELEMENT DOES: the per-model
 * windows leave with the overall percentage, since a new seven-day window has
 * begun and the next push carries its figures.
 */
export function drawFooterWeeklyAllowance(
  u: FooterWeeklyAllowance,
  deps: ActivityDeps,
  path: string,
): HTMLElement {
  const models =
    u.models === undefined ? null : drawWeeklyModels(u.models, deps, `${path}.models`);
  if (u.overall === undefined) {
    if (models === null) {
      throw new MalformedView(path, "a weekly allowance carries neither an overall nor a per-model window");
    }
    const span = document.createElement("span");
    span.className = "footer-allowance";
    span.setAttribute("data-allowance", "weekly");
    span.append(document.createTextNode("weekly "), models);
    return span;
  }
  const between: Node[] = [];
  if (models !== null) {
    const overallMark = document.createElement("span");
    overallMark.className = "footer-weekly-overall";
    overallMark.textContent = WEEKLY_OVERALL_TEXT;
    between.push(overallMark, document.createTextNode(" "), models);
  }
  return drawAllowanceCell(u.overall, "weekly", between, true, deps, `${path}.overall`);
}

/** What marks the account-wide weekly figure when per-model ones stand beside it. */
export const WEEKLY_OVERALL_TEXT = " (overall)";

/**
 * The per-model weekly windows in parentheses: "(12% opus 30% sonnet)", in
 * the fixed order opus, sonnet. A model window whose reset has passed reads
 * "opus reset" with no percentage and no verdict, on its own clock.
 */
function drawWeeklyModels(
  u: FooterWeeklyModelAllowances,
  deps: ActivityDeps,
  path: string,
): HTMLElement {
  const present: [string, FooterAllowance][] = [];
  if (u.opus !== undefined) present.push(["opus", u.opus]);
  if (u.sonnet !== undefined) present.push(["sonnet", u.sonnet]);
  if (present.length === 0) {
    throw new MalformedView(path, "a weekly models element carries no model window");
  }
  const group = document.createElement("span");
  group.className = "footer-weekly-models";
  group.append("(");
  present.forEach(([model, allowance], index) => {
    if (index > 0) group.append(" ");
    group.appendChild(drawWeeklyModel(allowance, model, deps, `${path}.${model}`));
  });
  group.append(")");
  return group;
}

/** One per-model weekly window: "12% opus", lapsing to "opus reset". */
function drawWeeklyModel(
  u: FooterAllowance,
  model: string,
  deps: ActivityDeps,
  path: string,
): HTMLElement {
  const span = document.createElement("span");
  span.setAttribute("data-weekly-model", model);
  markAllowanceVerdict(span, u, "footer-weekly-model", `weekly ${model}`, path);
  const percent = drawFooterPercent(u.utilization);
  const name = document.createTextNode(` ${model}`);
  span.append(percent, name);
  const resetsAtMs = msOf(u.resetsAtS, `${path}.resets_at_s`) * 1000;
  span.appendChild(
    footerClockSpan(deps.ctx.ticker, "countdown", undefined, (countdown, nowMs) => {
      if (resetsAtMs - nowMs > 0) return;
      if (span.hasAttribute("data-lapsed")) return;
      span.setAttribute("data-lapsed", "true");
      percent.remove();
      name.remove();
      unmarkAllowanceVerdict(span, "footer-weekly-model");
      countdown.textContent = `${model} reset`;
    }),
  );
  return span;
}

/**
 * Mark an allowance's cell with what its figure says beyond the percentage:
 * the vendor's verdict as `data-arm`, its class and its sentence as the
 * title, and newsworthiness. The one place a drawn allowance — a whole cell
 * or a per-model weekly figure — wears its verdict.
 */
function markAllowanceVerdict(
  span: HTMLElement,
  u: FooterAllowance,
  baseClass: string,
  label: string,
  path: string,
): void {
  const status = u.status.case === undefined ? null : u.status;
  span.className = status === null ? baseClass : `${baseClass} arm-${status.case}`;
  if (status !== null) {
    span.setAttribute("data-arm", status.case);
    span.title = allowanceStatusTitle(status, `${path}.status`);
  }
  if (u.newsworthy) span.setAttribute("data-newsworthy", "true");
  if (u.newsworthy) span.classList.add("footer-allowance-newsworthy");
  log.debug(
    "drawing the {label} allowance as {status_text}",
    {
      operation: "footer.strip.allowance",
      context: {
        allowance: label,
        status: status?.case,
        newsworthy: u.newsworthy,
      },
    }, { label, status_text: status?.case ?? "unverdicted" },
  );
}

/** Take back everything `markAllowanceVerdict` put on a cell, for a lapse. */
function unmarkAllowanceVerdict(span: HTMLElement, baseClass: string): void {
  span.className = baseClass;
  span.removeAttribute("data-arm");
  span.removeAttribute("data-newsworthy");
  span.removeAttribute("title");
}

/**
 * One allowance cell: LABEL, the percentage, `between` (the weekly element's
 * "(overall)" and per-model windows, empty for any other), then the reset
 * countdown. Its lapse removes all but the countdown's sentence.
 */
function drawAllowanceCell(
  u: FooterAllowance,
  label: string,
  between: Node[],
  paced: boolean,
  deps: ActivityDeps,
  path: string,
): HTMLElement {
  const span = document.createElement("span");
  span.setAttribute("data-allowance", label);
  markAllowanceVerdict(span, u, "footer-allowance", label, path);

  const labelNode = document.createTextNode(`${label} `);
  const percent = drawFooterPercent(u.utilization);
  span.append(labelNode, percent, ...between);
  const resetsAtMs = msOf(u.resetsAtS, `${path}.resets_at_s`) * 1000;
  if (paced) {
    span.appendChild(
      footerClockSpan(deps.ctx.ticker, "pace", "footer-weekly-pace", (pace, nowMs) => {
        drawWeeklyPace(pace, u.utilization, resetsAtMs - nowMs);
      }),
    );
  }
  span.appendChild(
    footerClockSpan(deps.ctx.ticker, "countdown", undefined, (countdown, nowMs) => {
      const remaining = resetsAtMs - nowMs;
      if (remaining > 0) {
        countdown.textContent = ` · resets in ${formatCountdown(remaining)}`;
        return;
      }
      lapseAllowance(span, [labelNode, percent, ...between]);
      countdown.textContent = `${label} reset since last seen`;
    }),
  );
  return span;
}

/** The usage week's length, the span of the weekly window. */
export const WEEKLY_WINDOW_MS = 7 * 24 * 60 * 60 * 1000;

/**
 * How far the weekly usage runs ahead of an even burn: the share of the
 * allowance used over the share of the usage week elapsed, so a figure at 2
 * sevenths used one seventh into the week reads 2. Null when the window has
 * not begun, or has ended, so no ratio stands.
 */
export function weeklyPace(utilization: number, remainingMs: number): number | null {
  if (remainingMs <= 0 || remainingMs >= WEEKLY_WINDOW_MS) return null;
  return utilization / (1 - remainingMs / WEEKLY_WINDOW_MS);
}

/**
 * Paint the weekly pace into PACE: " · pace 1.25x", the "<number>x" colored
 * by `paceColor`, to two decimals. Empty while no ratio stands, so a lapsed
 * window draws nothing here.
 */
function drawWeeklyPace(pace: HTMLElement, utilization: number, remainingMs: number): void {
  const ratio = weeklyPace(utilization, remainingMs);
  if (ratio === null) {
    pace.replaceChildren();
    return;
  }
  const figure = document.createElement("span");
  figure.className = "footer-weekly-pace-figure";
  figure.textContent = `${ratio.toFixed(2)}x`;
  figure.style.color = paceColor(ratio);
  pace.replaceChildren(document.createTextNode(" · pace "), figure);
}

/**
 * Turn a drawn allowance whose reset has passed into the lapsed one: the
 * percentage and the verdict describe a window that no longer exists, so both
 * leave (with `drawn`, everything drawn before the countdown), and only the
 * reset sentence the countdown draws stays.
 */
function lapseAllowance(span: HTMLElement, drawn: Node[]): void {
  if (span.hasAttribute("data-lapsed")) return;
  span.setAttribute("data-lapsed", "true");
  for (const node of drawn) node.parentNode?.removeChild(node);
  unmarkAllowanceVerdict(span, "footer-allowance");
}

/**
 * What each allowance arm SAYS, as the cell's hover.
 *
 * Exhaustive over the oneof: the arms are the vendor's own vocabulary, now in
 * evidence, and an arm a newer daemon set is refused here rather than drawn as
 * an untitled cell wearing whatever colour the table happened to have.
 */
function allowanceStatusTitle(
  status: NonNullable<FooterAllowance["status"]> & { case: string },
  path: string,
): string {
  switch (status.case) {
    case "allowed":
      return "within the allowance";
    case "allowedWarning":
      return "close to the allowance — the vendor is warning";
    case "rejected":
      return "the allowance is spent — calls are being rejected";
    default: {
      const other: { case: string } = status;
      return unreachableArm(path, other.case);
    }
  }
}

/**
 * The activity's relative age, "· 2m ago", ticking from the shipped instant.
 *
 * An instant is shipped and a duration is drawn — the same convention the turn
 * clock and the countdowns follow, so nothing about how long a line has stood
 * ever depends on push cadence.
 */
export function drawFooterStatusActivityAt(
  u: FooterStatusActivityAt,
  deps: ActivityDeps,
  path: string,
): HTMLElement {
  return footerAgeSpan(deps.ctx.ticker, msOf(u.atMs, `${path}.at_ms`));
}

/**
 * Time REMAINING at second resolution — "4m 12s", "1h 5m".
 *
 * `formatAge` is the second-resolution two-level formatter; a countdown wants
 * exactly that shape, and a deadline already past floors to `0s` rather than
 * counting backwards. `formatCountdown` is the minute-resolution one and is
 * what the rate-limit resets (hours and days out) use instead.
 */
export function remainingLabel(ms: number): string {
  return formatAge(Math.max(0, ms));
}

/**
 * A countdown to ATMS reading LABEL then the time remaining ("next try in
 * 12s"), ticking down on the shared clock and holding at `0s` once the instant
 * passes. Every footer countdown at second resolution is built here, so none
 * of them counts up past its instant.
 */
export function footerCountdownSpan(
  ticker: Ticker,
  className: string | undefined,
  label: string,
  atMs: number,
): HTMLElement {
  return footerClockSpan(ticker, "countdown", className, (span, nowMs) => {
    span.textContent = `${label}${remainingLabel(atMs - nowMs)}`;
  });
}

/**
 * "gives up in 24m", ticking down to the shim's give-up instant at minute
 * resolution — the usage resets' countdown, since the wait runs for minutes.
 * Drawn on the agents panel's waiting row.
 */
export function drawGivesUpCountdown(
  givesUpAtMs: bigint,
  deps: ActivityDeps,
  path: string,
): HTMLElement {
  const deadlineMs = msOf(givesUpAtMs, path);
  return footerClockSpan(
    deps.ctx.ticker,
    "countdown",
    "footer-gives-up",
    (span, nowMs) => {
      span.textContent = `gives up in ${formatCountdown(deadlineMs - nowMs)}`;
    },
  );
}
