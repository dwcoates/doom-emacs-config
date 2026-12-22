/**
 * queue-space — THE MERGE QUEUE AS A SPACE (stage 6 of
 * `docs/PLAN-sidebar-spaces-and-leads.md`, rulings A3, A5, A8 to A10, A15,
 * A16, A18): its members are drawn with the one standard row (`row.ts`) under
 * the merge queue lead's header (`space-header.ts`), in the order the daemon
 * sends. What the queue has that no other space has is drawn here, and
 * nothing else:
 *
 *   - on a member's row, its standing (frontend.v1.RosterRow.queue): a
 *     waiting merge's place before its name, the one purple word after an
 *     active one's, and an evicted one's word and re-enqueue control, its
 *     discard in the row's menu;
 *   - on the header, the merge glyph that pauses or resumes the queue, the
 *     paused look, and the head's word while the space is folded;
 *   - a drag of a waiting member, which reorders the real queue (A10), its
 *     places renumbered the instant it is dropped (`renumberWaiting`).
 */
import { create } from "@bufbuild/protobuf";
import type { RepositoryRef, WorkspaceRef } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import {
  UpdateMergeQueueResponseSchema,
  type UpdateMergeQueueMoveTo,
  type UpdateMergeQueueResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_merge_queue_pb";
import { RequeueMergeResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_requeue_merge_pb";
import {
  RosterShownSectionSchema,
  type RosterMergeQueuePauser,
  type RosterRowDetailMergeStage,
  type RosterOpenRowSpaceMergeQueue,
  type RosterOpenRowSpaceMergeQueuePaused,
  type RosterRowQueue,
} from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { createControl, labelledControl, onOwnClick } from "../control.js";
import { formatAge, formatElapsed } from "../duration.js";
import { decorativeElement } from "../dom.js";
import { roundSuffix, STATE_GLYPHS } from "../feed/merge/tab-strip.js";
import { createLogger } from "../log.js";
import { MERGE_GLYPH } from "../merge-glyph.js";
import { moveToAction, waitingMergeDrag } from "../merge-queue-move.js";
import { pressToDrag } from "../drag.js";
import { guardMalformed } from "../rpc/guard.js";
import { MalformedView } from "../rpc/malformed.js";
import { requeueMergeRefusal, updateMergeQueueRefusal } from "../rpc/merge-queue-refusal.js";
import { userRequester } from "../rpc/requester.js";
import { msOf, requireCase, requireMessage, unreachableArm } from "../rpc/strict.js";
import { showSection } from "./section-heading.js";
import { sendHeld, successRevision } from "./arrange.js";
import { selectWorkspace } from "./select-workspace.js";
import type { SidebarContext } from "./context.js";
import { drawSpaceCount } from "./space-count.js";
import { tickPaint } from "./tick-paint.js";
import { isMergeArm, rosterStatusCaseOf, type QueueMemberMark } from "./tones.js";
import { fireVerb } from "./verbs.js";

const log = createLogger("webapp.sidebar.queue-space");

/** The class of the one purple word a queue member draws after its name. */
export const QUEUE_WORD_CLASS = "sb-mq-label";

/** The class of a waiting member's place, drawn before its name. */
export const QUEUE_PLACE_CLASS = "sb-mq-place";

/** The class of an evicted member's re-enqueue control. */
export const QUEUE_REQUEUE_CLASS = "sb-mq-requeue";

/** The attribute a waiting member's row carries, valueless: a press on it drags it among the waiting. */
export const QUEUE_WAITING_ATTRIBUTE = "data-queue-waiting";

/** The attribute the merge queue's space carries while its queue is paused: `pause`, `hard`, or `check`. */
export const QUEUE_PAUSED_ATTRIBUTE = "data-paused";

/** The class of the merge glyph on the queue's header, the control that pauses or resumes it. */
export const QUEUE_GLYPH_CLASS = "sb-mq-glyph";

/** The class of the "last merge D ago" on the queue's header. */
export const QUEUE_LAST_MERGE_CLASS = "sb-mq-last-merge";

/** The class of its duration, the "D" alone, which a click switches from. */
export const QUEUE_LAST_MERGE_AGE_CLASS = "sb-mq-last-merge-age";

/** The requeue control's hover while its merge's workspace stands at its cold gate. */
export const COLD_GATED_REQUEUE_TITLE = "open this workspace to answer its cold gate";

/** What a row's queue standing adds to its line. */
export interface QueueStandingParts {
  /** The place drawn before the name: a waiting merge's, or a GitHub merge queue's. */
  place?: HTMLElement;
  /** The word drawn after the name. */
  word?: HTMLElement;
  /** The re-enqueue control drawn after the word. */
  requeue?: HTMLElement;
  /** The merge the row menu's discard item names: an evicted member's. */
  discard?: WorkspaceRef;
  /** Whether the row is a waiting member, which a press drags. */
  waiting: boolean;
}

/**
 * The attribute a queue word carries, naming the word, so the stylesheet
 * inks a paused queue's head word ("paused") orange and no other.
 */
export const QUEUE_WORD_ATTRIBUTE = "data-queue-word";

/** One queue word, in the queue's label style. */
function drawQueueWord(text: string, path: string): HTMLElement {
  if (text === "" || /\s/.test(text)) throw new Error(`invariant: ${path} is one word, not ${JSON.stringify(text)}`);
  const word = document.createElement("span");
  word.className = QUEUE_WORD_CLASS;
  word.setAttribute(QUEUE_WORD_ATTRIBUTE, text);
  word.textContent = text;
  return word;
}

/** A place drawn before a member's name. */
function drawQueuePlace(text: string, title: string): HTMLElement {
  const place = document.createElement("span");
  place.className = QUEUE_PLACE_CLASS;
  place.textContent = text;
  place.title = title;
  return place;
}

/**
 * The parts of a row's merge queue standing U (at PATH), for the workspace
 * whose row it is, its status STATUS. EVERY arm is drawn; unset is malformed.
 * An evicted merge whose workspace stands at its cold gate is not requeued:
 * the gate would take it off again at once, so its control selects the
 * workspace, as a row's click does, for the gate to be answered.
 */
export function drawRosterRowQueue(u: RosterRowQueue, status: string, sc: SidebarContext, select: (control: HTMLElement) => void, path: string): QueueStandingParts {
  const arm = requireCase(u.standing, `${path}.standing`);
  switch (arm.case) {
    case "waiting": {
      const place = requireMessage(arm.value.place, `${path}.standing.waiting.place`).number;
      return { place: drawQueuePlace(String(place), "its place in the merge queue; drag to move it"), waiting: true };
    }
    case "active":
      return { word: drawQueueWord(requireMessage(arm.value.word, `${path}.standing.active.word`).text, `${path}.standing.active.word`), waiting: false };
    case "evicted": {
      const evictedPath = `${path}.standing.evicted`;
      const merge = requireMessage(requireMessage(arm.value.requeue, `${evictedPath}.requeue`).merge, `${evictedPath}.requeue.merge`);
      const discard = requireMessage(requireMessage(arm.value.discard, `${evictedPath}.discard`).merge, `${evictedPath}.discard.merge`);
      return {
        word: drawQueueWord(requireMessage(arm.value.word, `${evictedPath}.word`).text, `${evictedPath}.word`),
        requeue: drawRequeueControl(merge, status === "coldGate", sc, select),
        discard,
        waiting: false,
      };
    }
    case "github": {
      const place = requireMessage(arm.value.place, `${path}.standing.github.place`);
      return { place: drawQueuePlace(`#${place.place} of ${place.total}`, "its place in its GitHub merge queue"), waiting: false };
    }
    default: {
      const other: { case: string } = arm;
      return unreachableArm(`${path}.standing`, other.case);
    }
  }
}

/**
 * What a row's merge queue standing U (at PATH) makes of its mark: a member's
 * standing, the session status an active one names
 * (frontend.v1.RosterRowQueueSessionStatus) parsed as a roster arm; undefined
 * for a GitHub merge queue's standing, which is no member of a space. A
 * session arm naming a merge's own arm is malformed: it is resolved with no
 * merge.
 */
export function queueMemberMarkOf(u: RosterRowQueue, path: string): QueueMemberMark | undefined {
  const arm = requireCase(u.standing, `${path}.standing`);
  switch (arm.case) {
    case "waiting":
      return { case: "waiting" };
    case "active": {
      const session = arm.value.session;
      if (session === undefined) return { case: "active", session: undefined };
      const sessionPath = `${path}.standing.active.session.arm`;
      const parsed = rosterStatusCaseOf(session.arm, sessionPath);
      if (isMergeArm(parsed)) throw new MalformedView(sessionPath, `'${session.arm}' is a merge's arm, never a session's beneath its merge`);
      return { case: "active", session: parsed };
    }
    case "evicted":
      return { case: "evicted" };
    case "github":
      return undefined;
    default: {
      const other: { case: string } = arm;
      return unreachableArm(`${path}.standing`, other.case);
    }
  }
}

/** An evicted member's re-enqueue control: puts MERGE back in line at the back, or selects it while COLD_GATED. */
function drawRequeueControl(merge: WorkspaceRef, coldGated: boolean, sc: SidebarContext, select: (control: HTMLElement) => void): HTMLElement {
  const control = labelledControl({
    className: QUEUE_REQUEUE_CLASS,
    hook: ["data-verb", "requeue"],
    label: "↻",
    onClick: (control) => {
      if (coldGated) {
        log.info("selecting the workspace of an evicted merge that stands at its cold gate, in place of requeueing it", {
          operation: "sidebar.merge-queue.cold-gate-select",
          context: { workspace: merge.id },
        });
        select(control);
        return;
      }
      log.info("requeueing an evicted merge from the sidebar", { operation: "sidebar.merge-queue.requeue", context: { workspace: merge.id } });
      void fireVerb(control, {
        sc,
        rpc: "RequeueMerge",
        // The webapp acts on the queue for the user alone, and says so.
        call: (client) => client.requeueMerge({ workspace: merge, placement: { place: { case: "back", value: {} } }, requester: userRequester() }),
        schema: RequeueMergeResponseSchema,
        refusalText: requeueMergeRefusal,
      });
    },
  });
  control.title = coldGated ? COLD_GATED_REQUEUE_TITLE : "put this merge back in line, at the back (discard is in the row's menu)";
  // THE ROW'S OWN CLICK SELECTS ITS WORKSPACE; the control's click is its own.
  control.addEventListener("click", (event) => event.stopPropagation());
  return control;
}

/** What a click on the queue's glyph asks of it. */
export type QueueSwitch = "pause" | "resume";

/** Whether PAUSED is the hold of the queue's deploy check alone, which a resume cannot release. */
function heldForDeployCheck(paused: RosterOpenRowSpaceMergeQueuePaused, path: string): boolean {
  return paused.by !== undefined && requireCase(paused.by.asker, `${path}.by.asker`).case === "deployCheck";
}

/** What a click on the glyph of the queue U asks: a running queue, or one held only for its deploy check, is paused; a paused one resumed. */
export function queueSwitchOf(u: RosterOpenRowSpaceMergeQueue, path: string): QueueSwitch {
  const run = requireCase(u.run, `${path}.run`);
  return run.case === "paused" && !heldForDeployCheck(run.value, `${path}.run.paused`) ? "resume" : "pause";
}

/** Who paused the queue, as its hover says it; empty when the daemon recorded no one. */
function pauserWords(by: RosterMergeQueuePauser | undefined, path: string): string {
  if (by === undefined) return "";
  const asker = requireCase(by.asker, `${path}.asker`);
  switch (asker.case) {
    case "user":
      return " by you";
    case "workspace":
      return ` by ${asker.value.name}`;
    case "host":
      return ` by the host, which could not run a test gate: ${asker.value.cause}`;
    case "deployCheck":
      return "";
    default: {
      const other: { case: string } = asker;
      return unreachableArm(`${path}.asker`, other.case);
    }
  }
}

/** The glyph's hover on the queue U at NOW_MS: whether it runs, or how and by whom it was paused, and what a click does. */
export function queueGlyphTitle(u: RosterOpenRowSpaceMergeQueue, nowMs: number, path: string): string {
  const run = requireCase(u.run, `${path}.run`);
  if (run.case === "running") return "Pause the merge queue.";
  const paused = run.value;
  const pausedPath = `${path}.run.paused`;
  const age = paused.pausedAtMs === undefined ? "" : ` ${formatAge(nowMs - msOf(paused.pausedAtMs, `${pausedPath}.paused_at_ms`))} ago`;
  if (heldForDeployCheck(paused, pausedPath)) return `Held for a deploy check${age}; the merge queue lead's approval releases it. Click to pause the queue.`;
  return `${paused.hard ? "Stopped" : "Paused"}${age}${pauserWords(paused.by, `${pausedPath}.by`)}. Click to resume.`;
}

/** The paused attribute's value for the queue U, null while it runs. */
export function queuePausedValue(u: RosterOpenRowSpaceMergeQueue, path: string): string | null {
  const run = requireCase(u.run, `${path}.run`);
  switch (run.case) {
    case "running":
      return null;
    case "paused":
      if (heldForDeployCheck(run.value, `${path}.run.paused`)) return "check";
      return run.value.hard ? "hard" : "pause";
    default: {
      const other: { case: string } = run;
      return unreachableArm(`${path}.run`, other.case);
    }
  }
}

/**
 * Decorate the merge queue space's header, its label LABEL, in its box BOX,
 * with what the queue U (at PATH) carries: the glyph before the label,
 * whose click pauses or resumes the queue and never reaches the header's own
 * click; the paused look on the box; and when the last merge landed after the
 * label, with today's count of merges, whose click shows Recently Merged.
 */
export function decorateQueueHeader(box: HTMLElement, label: HTMLElement, u: RosterOpenRowSpaceMergeQueue, sc: SidebarContext, path: string): void {
  const repository = requireMessage(requireMessage(u.key, `${path}.key`).repository, `${path}.key.repository`);
  const paused = queuePausedValue(u, path);
  if (paused === null) box.removeAttribute(QUEUE_PAUSED_ATTRIBUTE);
  else box.setAttribute(QUEUE_PAUSED_ATTRIBUTE, paused);
  const glyph = createControl();
  glyph.className = QUEUE_GLYPH_CLASS;
  glyph.textContent = MERGE_GLYPH;
  tickPaint(sc, (nowMs) => {
    const title = queueGlyphTitle(u, nowMs, path);
    glyph.title = title;
    glyph.setAttribute("aria-label", title);
  });
  onOwnClick(glyph, () => {
    void switchQueue(glyph, sc, repository, queueSwitchOf(u, path));
  });
  label.before(glyph);
  // THE SPACE'S COUNT of its hidden workspaces stands after its name, folded
  // or not, and none while the queue hides nothing.
  const count = drawSpaceCount(requireMessage(u.count, `${path}.count`).hidden);
  if (count !== null) label.after(count);
  let last: HTMLElement = count ?? label;
  if (u.lastMerge !== undefined) {
    const landedMs = msOf(u.lastMerge.mergedAtMs, `${path}.last_merge.merged_at_ms`);
    const mergesToday = u.lastMerge.mergesToday;
    // The header reads "last merge 5m 30s ago - 3 today".
    const words = document.createElement("span");
    words.className = QUEUE_LAST_MERGE_CLASS;
    const age = document.createElement("span");
    age.className = QUEUE_LAST_MERGE_AGE_CLASS;
    // A CLICK ON THE DURATION ALONE SWITCHES TO THE WORKSPACE WHOSE MERGE
    // LANDED (owner request, 2026-12-22), and never reaches the header's own
    // click (which folds the space). The words around it are the header's.
    const workspace = requireMessage(u.lastMerge.workspace, `${path}.last_merge.workspace`);
    onOwnClick(age, () => {
      void selectWorkspace(age, sc, workspace);
    });
    tickPaint(sc, (nowMs) => {
      age.textContent = formatAge(nowMs - landedMs);
    });
    words.append("last merge ", age, " ago - ", drawMergesToday(mergesToday, sc));
    last.after(words);
    last = words;
  }
  // AN ESCALATED DEPLOY CHECK IS RELEASED FROM THE HEADER, as an evicted
  // member is put back in line from its row.
  if (u.escalation !== undefined) {
    requireMessage(u.escalation.release, `${path}.escalation.release`);
    last.after(drawEscalationRelease(repository, sc));
  }
}

/** The class of the header's "N today", whose click shows Recently Merged. */
export const QUEUE_MERGES_TODAY_CLASS = "sb-mq-merges-today";

/**
 * The header's "N today" for COUNT merges landed today: a click on it shows the
 * Recently Merged section in place of the one shown (owner request,
 * 2026-12-22), and never reaches the header's own click.
 */
function drawMergesToday(count: number, sc: SidebarContext): HTMLElement {
  const today = document.createElement("span");
  today.className = QUEUE_MERGES_TODAY_CLASS;
  today.textContent = `${count} today`;
  onOwnClick(today, () => {
    showSection(sc.ctx, create(RosterShownSectionSchema, { section: { case: "recentlyMerged", value: {} } }), "Recently Merged");
  });
  return today;
}

/** The class of an escalated deploy check's release control on the queue's header. */
export const QUEUE_RELEASE_CLASS = "sb-mq-release";

/**
 * The release of REPOSITORY's escalated deploy check: a click asks the daemon
 * to release it (`UpdateMergeQueueReleaseEscalation`), and never reaches the
 * header's own click.
 */
function drawEscalationRelease(repository: RepositoryRef, sc: SidebarContext): HTMLElement {
  const control = labelledControl({
    className: QUEUE_RELEASE_CLASS,
    hook: ["data-verb", "release-escalation"],
    label: "release",
    onClick: (control) => {
      log.info("releasing an escalated deploy check from the sidebar", {
        operation: "sidebar.merge-queue.release-escalation",
        context: { repository: repository.id },
      });
      void fireVerb(control, {
        sc,
        rpc: "UpdateMergeQueue",
        call: (client) =>
          client.updateMergeQueue({
            action: { case: "releaseEscalation", value: { repository: { id: repository.id, dir: repository.dir } } },
            requester: userRequester(),
          }),
        schema: UpdateMergeQueueResponseSchema,
        refusalText: updateMergeQueueRefusal,
      });
    },
  });
  control.title = "release the escalated deploy check, letting the queue run again";
  control.addEventListener("click", (event) => event.stopPropagation());
  return control;
}

/** Ask the daemon to pause or resume REPOSITORY's queue, as TO says, drawing a refusal at CONTROL. */
function switchQueue(control: HTMLElement, sc: SidebarContext, repository: RepositoryRef, to: QueueSwitch): Promise<boolean> {
  log.info(to === "pause" ? "pausing a merge queue from the sidebar" : "resuming a merge queue from the sidebar", {
    operation: `sidebar.merge-queue.${to}`,
    context: { repository: repository.id },
  });
  const scope = { repository: { id: repository.id, dir: repository.dir } };
  return fireVerb(control, {
    sc,
    rpc: "UpdateMergeQueue",
    call: (client) =>
      client.updateMergeQueue({
        action: to === "pause" ? { case: "pause", value: scope } : { case: "resume", value: scope },
        requester: userRequester(),
      }),
    schema: UpdateMergeQueueResponseSchema,
    refusalText: updateMergeQueueRefusal,
  });
}

/** Each waiting member's row, by the workspace its moves name. */
const waitingRefs = new WeakMap<HTMLElement, WorkspaceRef>();

/** Mark WS, the row of WORKSPACE, as a waiting member, which a press drags. */
export function markWaitingMember(ws: HTMLElement, workspace: WorkspaceRef): void {
  ws.setAttribute(QUEUE_WAITING_ATTRIBUTE, "");
  waitingRefs.set(ws, workspace);
}

/**
 * Number the waiting members' ROWS, in the order they stand in, with the
 * places they already hold. A MOVE ONLY PERMUTES THE WAITING PLACES, so the
 * drop shows the new numbers itself, never waiting for the daemon's answer
 * (measured 2026-12-22: 893ms from a drop to the roster that carried it). The
 * drawing is held meanwhile, and letting go redraws the space from its wire,
 * so a refused move puts the daemon's own numbers back.
 */
export function renumberWaiting(rows: readonly HTMLElement[]): void {
  const places = rows.map((row) => {
    const place = row.querySelector<HTMLElement>(`:scope > .row .${QUEUE_PLACE_CLASS}`);
    if (place === null) throw new Error("invariant: a waiting member's row draws its place");
    return place;
  });
  const numbers = places.map((place) => Number(place.textContent)).sort((a, b) => a - b);
  places.forEach((place, i) => {
    place.textContent = String(numbers[i]);
  });
}

/**
 * Let a press on a waiting member of the merge queue space BOX, whose members
 * stand in BODY, drag it among the waiting members; a drop elsewhere than
 * where it started moves its merge beside the waiting merge it now stands
 * next to (`UpdateMergeQueueMoveTo`). Every other member is no grip. PRESS
 * starts the drag (the webapp's one drag gesture, `drag.ts`), a test's own
 * to see which press it is handed.
 */
export function installQueueDrag(box: HTMLElement, body: HTMLElement, sc: SidebarContext, press: typeof pressToDrag = pressToDrag): void {
  body.addEventListener("pointerdown", (event) => {
    if (event.button !== 0 || !event.isPrimary) return;
    const item = (event.target as Element | null)?.closest<HTMLElement>(`[${QUEUE_WAITING_ATTRIBUTE}]`) ?? null;
    if (item === null || item.parentElement !== body) return;
    const refs = new Map<HTMLElement, WorkspaceRef>();
    for (const child of body.children) {
      const ref = waitingRefs.get(child as HTMLElement);
      if (ref !== undefined) refs.set(child as HTMLElement, ref);
    }
    press(
      sc.arrange,
      waitingMergeDrag({
        kind: "merge",
        item,
        list: body,
        box,
        refs,
        move: (workspace, place) => {
          renumberWaiting([...body.children].filter((child): child is HTMLElement => refs.has(child as HTMLElement)));
          void guardMalformed(sc.ctx, "sidebar.merge-queue.move", moveInLine(sc, workspace, place));
        },
      }),
      event,
    );
  });
}

/**
 * Ask the daemon to move WORKSPACE's waiting merge to PLACE, the drawing held
 * until the roster its answer names (`sendHeld`), so the moved row stands
 * where it was dropped until the push draws the queue in its new order.
 */
function moveInLine(sc: SidebarContext, workspace: WorkspaceRef, place: UpdateMergeQueueMoveTo["place"]): Promise<boolean> {
  log.info("moving a merge in its queue from the sidebar", {
    operation: "sidebar.merge-queue.move",
    context: { workspace: workspace.id, side: place.case, anchor: place.value?.id },
  });
  return sendHeld<UpdateMergeQueueResponse>(sc, sc.arrange.status, {
    rpc: "UpdateMergeQueue",
    call: (client) => client.updateMergeQueue({ action: moveToAction(workspace, place), requester: userRequester() }),
    schema: UpdateMergeQueueResponseSchema,
    refusalText: updateMergeQueueRefusal,
    revision: successRevision,
  });
}

/**
 * A merge's stages as its row's detail panel draws them
 * (frontend.v1.RosterRowDetail.merge_stages): each its state glyph, the merge
 * bubble's own, and its words with its round past the first. A settled stage
 * says how long it ran on hover, and a held one is grey and still.
 */
export function drawMergeStages(stages: readonly RosterRowDetailMergeStage[], path: string): HTMLElement {
  const strip = document.createElement("div");
  strip.className = "sb-mq-stages";
  stages.forEach((u, i) => strip.appendChild(drawMergeStage(u, `${path}[${i}]`)));
  return strip;
}

/** One stage of a merge's strip. */
function drawMergeStage(u: RosterRowDetailMergeStage, path: string): HTMLElement {
  const state = requireCase(u.state, `${path}.state`);
  const el = document.createElement("span");
  el.className = "sb-mq-stage";
  el.setAttribute("data-state", state.case);
  const glyph = decorativeElement("span", "sb-mq-stage-glyph");
  switch (state.case) {
    case "live":
    case "held":
      glyph.textContent = STATE_GLYPHS.live;
      break;
    case "succeeded":
    case "failed":
      glyph.textContent = STATE_GLYPHS[state.case];
      el.title = formatElapsed(msOf(state.value.endedAtMs, `${path}.state.ended_at_ms`) - msOf(state.value.startedAtMs, `${path}.state.started_at_ms`));
      break;
    default: {
      const other: { case: string } = state;
      return unreachableArm(`${path}.state`, other.case);
    }
  }
  const label = requireMessage(u.label, `${path}.label`);
  const words = document.createElement("span");
  words.className = "sb-mq-stage-label";
  words.textContent = `${label.text}${roundSuffix(label.round)}`;
  el.append(glyph, words);
  return el;
}
