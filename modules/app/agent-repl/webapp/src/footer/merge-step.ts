/**
 * merge-step — the line a merge's current step stands on, under the
 * `merging` status.
 *
 * THE ARM IS THE STEP (footer.proto, `FooterStatusActivityMergeStep`), so a
 * line can only stand under the step it narrates, and each arm's words are
 * the daemon's: a prompt's text, a rebase command, a commit subject, a suite's
 * name. This module adds only what footer.proto says each arm is DRAWN as —
 * the suite edge's glyph and the "N files" of a conflict — and never decides
 * anything about the merge.
 *
 * FOOTER TEXT IS FOR A HUMAN USER: every word added here is plain, and no
 * identifier spelling reaches the line.
 *
 * COLOUR ON TYPED DATUMS, as the rest of the activity cell: a count takes the
 * figure colour and a commit the identity colour (`tones.ts`). A suite that
 * passed is drawn in green and one that failed in red, which is how
 * footer.proto draws those two edges.
 */
import type {
  FooterMergeStepConflict,
  FooterMergeStepEnqueued,
  FooterMergeStepFixing,
  FooterMergeStepHook,
  FooterMergeStepPrompt,
  FooterMergeStepRebasing,
  FooterMergeStepSuite,
  FooterStatusActivityMergeStep,
} from "../../../proto/gen/ts/frontend/v1/footer_pb";
import { createLogger } from "../log.js";
import { requireCase, unreachableArm } from "../rpc/strict.js";
import { toneClass } from "../vocab.js";
import { textLine } from "./parts.js";
import { activityDatumClass } from "./tones.js";
import { pluralNoun } from "../count-noun.js";

const log = createLogger("webapp.footer.merge-step");

/** The glyph each suite edge is drawn with. */
export const SUITE_EDGE_GLYPHS = {
  started: "▶",
  passed: "✓",
  failed: "✗",
} as const satisfies Record<string, string>;

/** The merge step's line, by the step it narrates. */
export function drawFooterStatusActivityMergeStep(
  u: FooterStatusActivityMergeStep,
  path: string,
): HTMLElement {
  const step = requireCase(u.step, `${path}.step`);
  log.debug("drawing the merge step line: {case}", {
    operation: "footer.strip.merge-step",
    context: { step: step.case },
  }, { case: step.case });
  const line = drawStep(step, `${path}.step`);
  line.classList.add("footer-activity-merge-step");
  line.setAttribute("data-step", step.case);
  return line;
}

/** One arm's line. */
function drawStep(
  step: FooterStatusActivityMergeStep["step"] & { case: string },
  path: string,
): HTMLElement {
  switch (step.case) {
    case "enqueued":
      return drawMergeStepEnqueued(step.value);
    case "preDeploy":
      return drawMergeStepHook(step.value, `${path}.pre_deploy`);
    case "deploying":
      return drawMergeStepHook(step.value, `${path}.deploying`);
    case "postDeploy":
      return drawMergeStepHook(step.value, `${path}.post_deploy`);
    case "finishing":
      return drawMergeStepHook(step.value, `${path}.finishing`);
    case "rebasing":
      return drawMergeStepRebasing(step.value, `${path}.rebasing`);
    case "conflictResolution":
      return drawMergeStepConflict(step.value);
    case "testing":
      return drawMergeStepSuite(step.value, `${path}.testing`);
    case "fixing":
      return drawMergeStepFixing(step.value);
    case "committing":
      return textLine("footer-merge-step-committing", step.value.subject);
    default: {
      const other: { case: string } = step;
      return unreachableArm(path, other.case);
    }
  }
}

/** The merge ahead in the queue and its step: "fix-reconnect: testing". */
export function drawMergeStepEnqueued(u: FooterMergeStepEnqueued): HTMLElement {
  return textLine("footer-merge-step-enqueued", `${u.workspaceName}: ${u.step}`);
}

/** A running hook's line: a prompt hook's text or a script hook's path, verbatim. */
export function drawMergeStepHook(u: FooterMergeStepHook, path: string): HTMLElement {
  const hook = requireCase(u.hook, `${path}.hook`);
  switch (hook.case) {
    case "prompt":
      return drawMergeStepPrompt(hook.value);
    case "script":
      return textLine("footer-merge-step-script", hook.value.path);
    default: {
      const other: { case: string } = hook;
      return unreachableArm(`${path}.hook`, other.case);
    }
  }
}

/** A prompt hook's text, verbatim. */
export function drawMergeStepPrompt(u: FooterMergeStepPrompt): HTMLElement {
  return textLine("footer-merge-step-prompt", u.text);
}

/**
 * What a failed rebase command says. Its raw error is the merge's own record's
 * and never reaches the footer.
 */
export const REBASE_FAILURE_TEXT = "a rebase command failed";

/**
 * The rebase's line for the current commit: the command running, verbatim, or
 * that one failed. The arm is stamped as `data-line`.
 */
export function drawMergeStepRebasing(u: FooterMergeStepRebasing, path: string): HTMLElement {
  const line = requireCase(u.line, `${path}.line`);
  switch (line.case) {
    case "running":
      return rebasingLine(line.case, line.value.text);
    case "failed":
      return rebasingLine(line.case, REBASE_FAILURE_TEXT);
    default: {
      const other: { case: string } = line;
      return unreachableArm(`${path}.line`, other.case);
    }
  }
}

function rebasingLine(arm: string, text: string): HTMLElement {
  const el = textLine("footer-merge-step-rebasing", text);
  el.setAttribute("data-line", arm);
  return el;
}

/** The conflicting commit and how many files: "fix the reconnect loop: 3 files". */
export function drawMergeStepConflict(u: FooterMergeStepConflict): HTMLElement {
  const line = document.createElement("span");
  line.className = "footer-merge-step-conflict";
  line.appendChild(document.createTextNode(`${u.commitSubject}: `));
  const count = document.createElement("span");
  count.className = activityDatumClass("count");
  count.setAttribute("data-datum", "count");
  count.textContent = String(u.files);
  line.appendChild(count);
  line.appendChild(document.createTextNode(` ${pluralNoun(u.files, "file")}`));
  return line;
}

/**
 * One suite's edge: "▶ name" as it starts, "✓ name" in green as it passes,
 * "✗ name" in red as it fails. The edge is stamped as `data-edge`.
 */
export function drawMergeStepSuite(u: FooterMergeStepSuite, path: string): HTMLElement {
  const edge = requireCase(u.edge, `${path}.edge`);
  const line = document.createElement("span");
  line.className = "footer-merge-step-suite";
  line.setAttribute("data-edge", edge.case);
  switch (edge.case) {
    case "started":
      line.textContent = `${SUITE_EDGE_GLYPHS.started} ${u.name}`;
      return line;
    case "passed":
      line.classList.add(toneClass("green"));
      line.textContent = `${SUITE_EDGE_GLYPHS.passed} ${u.name}`;
      return line;
    case "failed":
      line.classList.add(toneClass("red"));
      line.textContent = `${SUITE_EDGE_GLYPHS.failed} ${u.name}`;
      return line;
    default: {
      const other: { case: string } = edge;
      return unreachableArm(`${path}.edge`, other.case);
    }
  }
}

/** The suites a fixing attempt is repairing, in the gate's order. */
export function drawMergeStepFixing(u: FooterMergeStepFixing): HTMLElement {
  return textLine("footer-merge-step-fixing", u.suites.join(", "));
}

