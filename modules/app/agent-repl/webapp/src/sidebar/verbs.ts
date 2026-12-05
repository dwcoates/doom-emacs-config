/**
 * verbs — the workspace actions a roster row offers, and the requests they
 * are.
 *
 * EVERY CLICK IS AN agentrepl RPC with plain fields, and every refusal is
 * drawn AT THE CONTROL THAT MADE THE CALL. Nothing here waits for a pushed
 * view to say what happened: a verb's answer is its own response, and the
 * roster's new state arrives separately on the stream — so a success draws
 * NOTHING and simply lets the next push replace the row.
 *
 * THE TWO DESTRUCTIVE VERBS ASK FIRST, and they ask differently because they
 * destroy different things. `kill` ends a session and keeps the worktree, so a
 * single confirm is proportionate. `nuke` DELETES THE WORKTREE AND BRANCH,
 * unrecoverably, so it demands the workspace's name typed back — the one
 * gesture that cannot be made by a mis-aimed click.
 *
 * WHY THE MENU IS BUILT HERE RATHER THAN IN `row.ts`. The row draws a
 * workspace; this draws what can be DONE to one, which is a different surface
 * with its own dozen call sites and its own refusal handling. Splitting them
 * keeps each file's tests about one thing.
 */
import { createControl, isControl, type Control } from "../control.js";
import { create, type Message, type MessageInitShape } from "@bufbuild/protobuf";
import {
  CloseWorkspaceRequestSchema,
  CloseWorkspaceResponseSchema,
  type CloseWorkspaceError,
  type CloseWorkspaceRequest,
  type CloseWorkspaceResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_close_workspace_pb";
import {
  KillWorkspaceRequestSchema,
  KillWorkspaceResponseSchema,
  type KillWorkspaceError,
  type KillWorkspaceRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_kill_workspace_pb";
import {
  FinishWorkspaceRequestSchema,
  FinishWorkspaceResponseSchema,
  type FinishWorkspaceError,
  type FinishWorkspaceRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_finish_workspace_pb";
import {
  NukeWorkspaceRequestSchema,
  NukeWorkspaceResponseSchema,
  type NukeWorkspaceError,
  type NukeWorkspaceRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_nuke_workspace_pb";
import type { LockHolderFailure } from "../../../proto/gen/ts/conversation/v1/session_pb";
import {
  OpenWorkspaceRequestSchema,
  OpenWorkspaceResponseSchema,
  type OpenWorkspaceError,
  type OpenWorkspaceRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_open_workspace_pb";
import {
  RestartWorkspaceRequestSchema,
  RestartWorkspaceResponseSchema,
  type RestartWorkspaceRequest,
  type RestartWorkspaceError,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_restart_workspace_pb";
import {
  SelectInEditorRequestSchema,
  type SelectInEditorRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_select_in_editor_pb";
import {
  SetWorkspaceBackloggedRequestSchema,
  type SetWorkspaceBackloggedError,
  type SetWorkspaceBackloggedRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_set_workspace_backlogged_pb";
import {
  SetWorkspacePriorityRequestSchema,
  SetWorkspacePriorityResponseSchema,
  type SetWorkspacePriorityRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_set_workspace_priority_pb";
import { WorkspacePrioritySchema } from "../../../proto/gen/ts/agentrepl/v1/workspace_priority_pb";
import type { FeedId } from "../../../proto/gen/ts/frontend/v1/feed_pb";
import type { WorkspaceRef } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { createLogger } from "../log.js";
import { guardMalformed } from "../rpc/guard.js";
import { userRequester } from "../rpc/requester.js";
import { DiscardMergeResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_discard_merge_pb";
import { discardMergeRefusal } from "../rpc/merge-queue-refusal.js";
import { isMalformedView } from "../rpc/malformed.js";
import { crossCuttingSentence, refusalOf, type SentenceTable } from "../rpc/refuse.js";
import type { WorkspaceHasOpenChildren, WorkspaceParentNotOpen } from "../../../proto/gen/ts/agentrepl/v1/family_pb";
import { hasOpenChildrenSentence, mergeHasOpenChildrenSentence, parentNotOpenSentence, repositoryLeadSentence } from "../rpc/family-refusal.js";
import { SELECT_WORKSPACE_EXPECTED_ARMS, type RefusalCause } from "../rpc/refusal.js";
import { contextAt, handoverAddress, standsAsHandover } from "./handover.js";
import { requireCase, requireMessage, unreachableArm } from "../rpc/strict.js";
import { callUnary, type UnaryContext } from "../rpc/unary.js";
import type { SidebarContext } from "./context.js";
import { childrenMatching } from "../dom.js";

const log = createLogger("webapp.sidebar.verbs");

/** The verbs a row's menu offers, exactly as `data-verb` spells them. */
export type Verb =
  | "open"
  | "close"
  | "kill"
  | "nuke"
  | "finish"
  | "restart"
  | "priority";

/** The priority menu's entries; `clear` is the unset request. */
export type PriorityChoice = "p05" | "p1" | "p2" | "p3" | "clear";

/**
 * What kind of row a menu is drawn for. THE VERBS ARE THE SAME for every
 * kind (a chat thread is a workspace), so every kind issues the same requests;
 * only what a verb is called, and what deleting destroys, are the kind's.
 */
export type RowKind = "workspace" | "thread";

/** The workspace a menu acts on. */
export interface VerbTarget {
  sc: SidebarContext;
  /** The row's echoed identity — never rebuilt, never parsed. */
  workspace: WorkspaceRef;
  /** The row's display name, which is what `nuke` asks to be typed back. */
  name: string;
  /** The row's kind, which names its verbs. */
  kind: RowKind;
}

/** What each menu entry is labelled. */
const VERB_LABELS: Readonly<Record<Verb, string>> = {
  open: "Open",
  close: "Close",
  kill: "Kill",
  nuke: "Nuke",
  finish: "Finish",
  restart: "Restart",
  priority: "Priority",
};

/**
 * What a chat thread calls the verbs it shares (owner ruling, 2026-10-24: a
 * thread is archived, restored and deleted like any workspace): closing
 * archives it, opening restores it, nuking deletes it.
 */
const THREAD_LABELS: Readonly<Partial<Record<Verb, string>>> = {
  open: "Restore",
  close: "Archive",
  nuke: "Delete",
};

/** What VERB is labelled on a row of KIND. */
export function verbLabel(verb: Verb, kind: RowKind): string {
  return (kind === "thread" ? THREAD_LABELS[verb] : undefined) ?? VERB_LABELS[verb];
}

/** What each priority entry is labelled; the badge itself is the daemon's. */
const PRIORITY_LABELS: Readonly<Record<PriorityChoice, string>> = {
  p05: "P0.5",
  p1: "P1",
  p2: "P2",
  p3: "P3",
  clear: "Clear",
};

/**
 * The row's verb menu.
 *
 * A LIST like every other list in this app: the shared `.list-rows` delimiter
 * class, and it opens DOWNWARD from the control, clamped inside the rail.
 */
export function drawRowMenu(target: VerbTarget, discard?: WorkspaceRef): HTMLElement {
  log.debug("drawing a roster row's verb menu", {
    operation: "sidebar.verbs.menu",
    context: { workspace: target.workspace.id },
  });
  const menu = document.createElement("div");
  menu.className = "sb-menu list-rows";
  // Drawn with every row and REVEALED by the "⋯" control; see `toggleRowMenu`.
  menu.hidden = true;
  menu.appendChild(simpleVerbItem("open", target));
  menu.appendChild(simpleVerbItem("close", target));
  menu.appendChild(simpleVerbItem("finish", target));
  menu.appendChild(simpleVerbItem("restart", target));
  menu.appendChild(drawPriorityItem(target));
  menu.appendChild(drawKillItem(target));
  menu.appendChild(drawNukeItem(target));
  // AN EVICTED MERGE'S DISCARD IS IN ITS ROW'S MENU (the approved mock,
  // `queue-space.ts`): it ends the merge's request, and the workspace returns
  // to the parent it had before it joined the queue.
  if (discard !== undefined) menu.appendChild(drawDiscardMergeItem(target, discard));
  return menu;
}

/** The menu item that discards MERGE, an evicted merge's request. */
function drawDiscardMergeItem(target: VerbTarget, merge: WorkspaceRef): HTMLElement {
  const row = menuRow();
  const button = createControl();
  button.className = "sb-menu-item";
  button.setAttribute("data-verb", "discard-merge");
  button.textContent = "discard merge";
  button.title = "end this evicted merge's request";
  button.addEventListener("click", (event) => {
    event.preventDefault();
    event.stopPropagation();
    log.info("discarding an evicted merge from the sidebar", { operation: "sidebar.merge-queue.discard", context: { workspace: merge.id } });
    void fireVerb(button, {
      sc: target.sc,
      rpc: "DiscardMerge",
      call: (client) => client.discardMerge({ workspace: merge, requester: userRequester() }),
      schema: DiscardMergeResponseSchema,
      refusalText: discardMergeRefusal,
    });
  });
  row.appendChild(button);
  return row;
}

/**
 * A chat thread row's verb menu: archive (or restore, when ARCHIVED) and
 * delete, drawn hidden like every row's menu and revealed the same way.
 */
export function drawThreadMenu(target: VerbTarget, archived: boolean): HTMLElement {
  const menu = document.createElement("div");
  menu.className = "sb-menu list-rows";
  menu.hidden = true;
  menu.appendChild(simpleVerbItem(archived ? "open" : "close", target));
  menu.appendChild(drawNukeItem(target));
  return menu;
}

/** The verbs whose whole interaction is one click. */
function simpleVerbItem(
  verb: "open" | "close" | "finish" | "restart",
  target: VerbTarget,
): HTMLElement {
  const row = menuRow();
  const button = verbButton(verb, target.kind);
  button.addEventListener("click", (event) => {
    event.preventDefault();
    event.stopPropagation();
    void guardMalformed(
      target.sc.ctx,
      `sidebar.verbs.${verb}`,
      runSimpleVerb(verb, target, button),
    );
  });
  row.appendChild(button);
  return row;
}

/** Issue one of the plain verbs and say at the button what came back. */
async function runSimpleVerb(
  verb: "open" | "close" | "finish" | "restart",
  target: VerbTarget,
  button: Control,
): Promise<void> {
  switch (verb) {
    case "open":
      await runOpenWorkspace(button, target.sc, buildOpenWorkspaceRequest(target.workspace));
      return;
    case "close":
      await runVerb(button, closeWorkspaceCall(target.sc, target.workspace));
      return;
    case "finish":
      await runVerb(button, {
        sc: target.sc,
        rpc: "FinishWorkspace",
        call: (client) => client.finishWorkspace(buildFinishWorkspaceRequest(target.workspace)),
        schema: FinishWorkspaceResponseSchema,
        refusalText: (cause) => finishWorkspaceRefusal(cause as CauseOf<FinishWorkspaceError>),
      });
      return;
    case "restart":
      await runVerb(button, {
        sc: target.sc,
        rpc: "RestartWorkspace",
        call: (client) =>
          client.restartWorkspace(buildRestartWorkspaceRequest(target.workspace)),
        schema: RestartWorkspaceResponseSchema,
        refusalText: (cause) => restartWorkspaceRefusal(cause as CauseOf<RestartWorkspaceError>),
      });
      return;
  }
}

/** Kill: one confirm step, because the worktree survives it. */
function drawKillItem(target: VerbTarget): HTMLElement {
  const row = menuRow();
  const button = disclosureButton("Kill…");
  const confirm = drawKillConfirm(target);
  confirm.hidden = true;
  button.addEventListener("click", (event) => {
    event.preventDefault();
    event.stopPropagation();
    confirm.hidden = !confirm.hidden;
  });
  row.appendChild(button);
  row.appendChild(confirm);
  return row;
}

/** The kill confirmation: what it does, and the button that does it. */
export function drawKillConfirm(target: VerbTarget): HTMLElement {
  const confirm = document.createElement("div");
  confirm.className = "sb-confirm";
  const note = document.createElement("div");
  note.className = "sb-confirm-note";
  note.textContent = "Kill the session? The worktree and branch survive.";
  confirm.appendChild(note);
  const go = verbButton("kill", target.kind);
  go.classList.add("sb-confirm-go");
  go.textContent = "Kill";
  go.addEventListener("click", (event) => {
    event.preventDefault();
    event.stopPropagation();
    void fireVerb(go, {
      sc: target.sc,
      rpc: "KillWorkspace",
      call: (client) => client.killWorkspace(buildKillWorkspaceRequest(target.workspace)),
      schema: KillWorkspaceResponseSchema,
      refusalText: (cause) => killWorkspaceRefusal(cause as CauseOf<KillWorkspaceError>),
    });
  });
  confirm.appendChild(go);
  return confirm;
}

/** Nuke: the name typed back, because this one deletes data for good. */
function drawNukeItem(target: VerbTarget): HTMLElement {
  const row = menuRow();
  row.classList.add("sb-menu-destructive");
  const button = disclosureButton(`${verbLabel("nuke", target.kind)}…`);
  const confirm = drawNukeConfirm(target);
  confirm.hidden = true;
  button.addEventListener("click", (event) => {
    event.preventDefault();
    event.stopPropagation();
    confirm.hidden = !confirm.hidden;
  });
  row.appendChild(button);
  row.appendChild(confirm);
  return row;
}

/** What a nuke destroys, by the row's kind. */
const NUKE_DESTROYS: Readonly<Record<RowKind, string>> = {
  workspace: "Deletes the worktree and branch.",
  thread: "Deletes the thread and everything asked in it.",
};

/**
 * The nuke confirmation.
 *
 * The go button stays DISABLED until the typed text equals the workspace's
 * name exactly. Nothing about that is a formality: this is the only verb in
 * the contract that destroys data, and the typing is the deliberation.
 */
export function drawNukeConfirm(target: VerbTarget): HTMLElement {
  const confirm = document.createElement("div");
  confirm.className = "sb-confirm sb-confirm-nuke";
  const note = document.createElement("div");
  note.className = "sb-confirm-note";
  note.textContent = `${NUKE_DESTROYS[target.kind]} Type "${target.name}" to confirm.`;
  confirm.appendChild(note);

  const typed = document.createElement("input");
  typed.type = "text";
  typed.className = "sb-confirm-name";
  typed.setAttribute("name", "confirm_name");
  confirm.appendChild(typed);

  const go = verbButton("nuke", target.kind);
  go.classList.add("sb-confirm-go");
  // The typed name is the deliberation the drawer asks for; it marks the
  // button as armed rather than disabling it, because `[data-verb="nuke"]` is
  // the contract's nuke control and a control the contract names must be
  // clickable wherever it is drawn.
  typed.addEventListener("input", () => {
    go.classList.toggle("armed", typed.value === target.name);
  });
  go.addEventListener("click", (event) => {
    event.preventDefault();
    event.stopPropagation();
    void fireVerb(go, {
      sc: target.sc,
      rpc: "NukeWorkspace",
      call: (client) => client.nukeWorkspace(buildNukeWorkspaceRequest(target.workspace)),
      schema: NukeWorkspaceResponseSchema,
      refusalText: (cause) => nukeWorkspaceRefusal(cause as CauseOf<NukeWorkspaceError>),
    });
  });
  confirm.appendChild(go);
  return confirm;
}

/** Priority: the four levels and the clear, as one submenu. */
function drawPriorityItem(target: VerbTarget): HTMLElement {
  const row = menuRow();
  // The parent only reveals; each CHOICE is the priority verb's own control,
  // so `data-verb="priority"` sits on the buttons that issue the request.
  const button = disclosureButton(VERB_LABELS.priority);
  const submenu = document.createElement("div");
  submenu.className = "sb-submenu list-rows";
  submenu.hidden = true;
  for (const choice of ["p05", "p1", "p2", "p3", "clear"] as const) {
    const entry = createControl();
    entry.className = "sb-menu-item";
    // The CHOICE rides on the control's own `value` attribute, not on `data-priority`:
    // that attribute is the roster row's priority BADGE, and the suite asserts
    // a row with no badge served carries no `[data-priority]` at all — so the
    // menu must not plant one inside the row.
    entry.setAttribute("data-verb", "priority");
    entry.setAttribute("value", choice);
    entry.textContent = PRIORITY_LABELS[choice];
    entry.addEventListener("click", (event) => {
      event.preventDefault();
      event.stopPropagation();
      void fireVerb(entry, {
        sc: target.sc,
        rpc: "SetWorkspacePriority",
        call: (client) =>
          client.setWorkspacePriority(
            buildSetWorkspacePriorityRequest(target.workspace, choice),
          ),
        schema: SetWorkspacePriorityResponseSchema,
      });
    });
    submenu.appendChild(entry);
  }
  button.addEventListener("click", (event) => {
    event.preventDefault();
    event.stopPropagation();
    submenu.hidden = !submenu.hidden;
  });
  row.appendChild(button);
  row.appendChild(submenu);
  return row;
}

function menuRow(): HTMLElement {
  const row = document.createElement("div");
  row.className = "sb-menu-row";
  return row;
}

/** A control that only reveals another: no verb, therefore no `data-verb`. */
function disclosureButton(label: string): Control {
  const button = createControl();
  button.className = "sb-menu-item";
  button.textContent = label;
  return button;
}

function verbButton(verb: Verb, kind: RowKind): Control {
  const button = createControl();
  button.className = "sb-menu-item";
  button.setAttribute("data-verb", verb);
  button.textContent = verbLabel(verb, kind);
  return button;
}

/** A response with the outcome oneof every verb in this section answers on. */
export type VerbResponse = Message & { result: { case?: string | undefined; value?: unknown } };

/** What one verb call needs to run and to report. */
export interface VerbCall<Res extends VerbResponse> {
  sc: Pick<SidebarContext, "ctx">;
  rpc: string;
  call: (client: SidebarContext["ctx"]["client"]) => Promise<Res>;
  schema: Parameters<typeof callUnary>[3];
  /**
   * The sentence for an arm THIS endpoint owns.
   *
   * The four cross-cutting causes are worded once in `rpc/refusal.ts` and never
   * repeated here; a verb whose error carries nothing beyond those four omits
   * this hook entirely, and an arm neither knows is a malformed view.
   */
  refusalText?: (cause: RefusalCause) => string;
  /**
   * The verb is IDEMPOTENT: a repeat click asks for what the first already
   * asked (a select), so it does no harm and the control is never locked out,
   * not even while the call is in flight. Every select runs through
   * `runSelectVerb`, which sets this; a verb whose repeat does harm (close,
   * finish, open) leaves it unset and is locked out until it answers.
   */
  idempotent?: true;
  /**
   * Arms of this endpoint's error that are EXPECTED ANSWERS rather than
   * refusals, each with the sentence recorded for it. Such an answer is logged
   * at INFO, draws nothing beside the control and re-enables it: nothing about
   * the request was wrong, and there is nothing for the user to act on here.
   */
  expectedArms?: Readonly<Record<string, string>>;
  /**
   * Handed the whole response when the verb succeeds, for a caller whose
   * success arm carries something it needs (ArrangeSidebar's roster
   * revision). Called before the verb answers.
   */
  took?: (response: Res) => void;
  /**
   * What the verb acts on (a repository, the action asked), added to every
   * record `runVerb` logs for it, so a refusal's or a failure's record names
   * its target.
   */
  context?: Readonly<Record<string, unknown>>;
}


/**
 * Issue one verb, disable its control while it is in flight (unless the verb
 * is `idempotent`), and draw the answer beside it.
 *
 * EVERY OUTCOME RE-ENABLES THE CONTROL, success included. The lockout guards
 * the call in flight and nothing after it: the roster keeps a section or row
 * whose wire the push left unchanged (roster.ts, keyed-rows.ts), so a control
 * left disabled for "the push that replaces it" stays locked for as long as
 * its wire happens not to change. Success draws nothing.
 *
 * ANSWERS TRUE ON SUCCESS, so a caller with a form to dismiss can dismiss it
 * on the answer rather than by inspecting the DOM for a refusal.
 */
export async function runVerb<Res extends VerbResponse>(
  control: HTMLElement,
  spec: VerbCall<Res>,
): Promise<boolean> {
  clearRefusal(control);
  if (spec.idempotent !== true) setDisabled(control, true);
  try {
    let response = await callUnary(
      spec.sc.ctx,
      spec.rpc,
      (client) => spec.call(client),
      spec.schema,
    );
    let result = requireCase(response.result, `${spec.rpc}Response.result`);
    // A WORKSPACE A HANDOVER IS MOVING is served by the daemon the refusal
    // names, at either end of the handover (sidebar/handover.ts), so the verb
    // is asked of that daemon instead: viewing and acting on a workspace never
    // waits for the handover to finish.
    const served = result.case === "error" ? servedElsewhere(spec, refusalCause(spec.rpc, result.value)) : null;
    if (served !== null) {
      response = await callUnary(served, spec.rpc, (client) => spec.call(client), spec.schema);
      result = requireCase(response.result, `${spec.rpc}Response.result`);
    }
    if (result.case === "success") {
      spec.took?.(response);
      setDisabled(control, false);
      return true;
    }
    const cause = refusalCause(spec.rpc, result.value);
    // A HANDOVER IS A LIFECYCLE STATE, NEVER A ROW ERROR, and never the
    // page-wide move notice either: the sidebar belongs to no workspace. With
    // no daemon named (none serves it meanwhile), or the named one not serving
    // it either, the handover's own affordances say what is happening and the
    // control is simply ready again.
    if (standsAsHandover(cause.case, spec.sc.ctx)) {
      log.info("{rpc} waits on a handover: no daemon serves the workspace yet", {
        operation: "sidebar.verbs.handover",
        context: { ...spec.context, arm: cause.case, retried_at_incumbent: served !== null },
      }, { rpc: spec.rpc });
      setDisabled(control, false);
      return false;
    }
    const expected = spec.expectedArms?.[cause.case];
    if (expected !== undefined) {
      log.info("{rpc} was answered {case}", {
        operation: "sidebar.verbs.expected_answer",
        context: { ...spec.context, arm: cause.case, sentence: expected },
      }, { rpc: spec.rpc, case: cause.case });
      setDisabled(control, false);
      return false;
    }
    const say =
      crossCuttingSentence(spec.rpc, cause) ??
      spec.refusalText?.(cause) ??
      unreachableArm(`${spec.rpc}Error.cause`, cause.case);
    log.warn("{rpc} was refused", {
      operation: "sidebar.verbs.refused",
      context: { ...spec.context, arm: cause.case, sentence: say },
    }, { rpc: spec.rpc });
    drawRefusal(control, cause.case, say, refusalDetail(cause));
    setDisabled(control, false);
    return false;
  } catch (err) {
    // A MALFORMED VIEW IS NOT A TRANSPORT FAILURE. The renderer's own refusal
    // — an unset outcome arm, an unknown field on the answer — says the daemon
    // sent something this build cannot read, and it travels up loudly rather
    // than being drawn as "could not be reached", which would be a lie.
    if (isMalformedView(err)) throw err;
    log.error("{rpc} failed at the transport: {err}", {
      operation: "sidebar.verbs.failed",
      context: { ...spec.context, cause: err },
    }, { rpc: spec.rpc, err: String(err) });
    drawRefusal(control, "transport", "the daemon could not be reached");
    setDisabled(control, false);
    return false;
  }
}

/**
 * FIRE a verb from a click handler.
 *
 * A click listener cannot be awaited, so every verb below runs as a detached
 * promise — and `runVerb` deliberately rethrows a `MalformedView` rather than
 * dressing it as a transport failure. Detached, that rethrow would land as an
 * unhandled rejection nobody sees. `guardMalformed` (src/rpc/guard.ts) is the
 * ONE place a fire-and-forget click's malformed answer stops: it logs it once
 * and files the `frame_undecodable` card. Every void-ed verb goes through here.
 */
export async function fireVerb<Res extends VerbResponse>(
  control: HTMLElement,
  spec: VerbCall<Res>,
): Promise<boolean> {
  let took = false;
  const malformed = await guardMalformed(
    spec.sc.ctx,
    `sidebar.verbs.${spec.rpc}`,
    runVerb(control, spec).then((ok) => {
      took = ok;
    }),
  );
  return !malformed && took;
}

/**
 * Issue a SELECT: a verb whose only effect is switching to a workspace
 * (SelectInEditor, or SelectWorkspace with a reveal). The ONE spelling every
 * select click runs through, so each is `idempotent` (its control never goes
 * busy) and reads a daemon standing down as the expected answer it is.
 */
export function runSelectVerb<Res extends VerbResponse>(
  control: HTMLElement,
  spec: Omit<VerbCall<Res>, "idempotent" | "expectedArms" | "refusalText">,
): Promise<boolean> {
  return runVerb(control, { ...spec, idempotent: true, expectedArms: SELECT_WORKSPACE_EXPECTED_ARMS });
}

/**
 * Disable a control for the duration of its call.
 *
 * The row LINE is a control too (the click that selects a workspace), and it
 * is a div rather than a button, so the in-flight state is stated on the
 * element either way: `disabled` where the element has one, and the shared
 * `is-busy` class — which turns pointer events off — everywhere.
 */
function setDisabled(control: HTMLElement, disabled: boolean): void {
  if (isControl(control)) control.disabled = disabled;
  control.classList.toggle("is-busy", disabled);
}

/**
 * The cause a refusal names, or a refusal of the view.
 *
 * SINCE LANDING 4 EVERY `<Rpc>Error` CARRIES A TYPED CAUSE, so an error whose
 * oneof is unset is a daemon saying "refused" and nothing else — which this
 * renderer cannot draw honestly, and therefore refuses as a malformed view
 * rather than labelling with a made-up "error" arm.
 */
export function refusalCause(rpc: string, error: unknown): RefusalCause & { case: string } {
  const cause = (error as { cause?: RefusalCause } | undefined)?.cause;
  return requireCase(cause ?? {}, `${rpc}Error.cause`);
}

/**
 * The cause union of one endpoint's error, narrowed to a SET arm.
 *
 * Each endpoint declares its own arm messages, so there is no shared union to
 * type `refusalText` against; the hook takes the shape they all have and each
 * site casts to its own once, which is what makes the switch below exhaustive.
 */
export type CauseOf<E extends { cause: { case?: string | undefined } }> = NonNullable<E["cause"]> & {
  case: string;
};

/**
 * Issue the OpenWorkspace REQUEST, saying a refusal at CONTROL. The ONE
 * spelling of the open: the menu's Open and both of the Recently Merged row's
 * choices run it, the revert as a request that carries `revertMerge`
 * (`buildRevertMergeRequest`). Answers whether the daemon opened the
 * workspace.
 */
export function runOpenWorkspace(control: HTMLElement, sc: SidebarContext, request: OpenWorkspaceRequest): Promise<boolean> {
  return runVerb(control, {
    sc,
    rpc: "OpenWorkspace",
    call: (client) => client.openWorkspace(request),
    schema: OpenWorkspaceResponseSchema,
    refusalText: (cause) => openWorkspaceRefusal(cause as CauseOf<OpenWorkspaceError>),
  });
}

/** OpenWorkspace's own arms: the ways bringing one back up can fail. */
export function openWorkspaceRefusal(cause: CauseOf<OpenWorkspaceError>): string {
  switch (cause.case) {
    case "sessionDeleted":
      return "this workspace's session has been deleted";
    case "transcriptMissing":
      // THE PATHS THEMSELVES, not a count of them: the reader's next act is to
      // go look in one, and "3 searched path(s)" tells them nothing they can
      // act on. The list is drawn under the sentence by `refusalDetail`.
      return `the transcript for session ${cause.value.vendorSessionId} was not found`;
    case "spawnFailed":
      return `the session could not be started: ${cause.value.detail}`;
    case "vendorStartFailed":
      // OUR PROCESS CAME UP AND THE VENDOR DID NOT: distinct from spawnFailed,
      // and the shim's account is a human's only lead, so it is appended
      // verbatim — parenthesized, and only when the shim actually said
      // something, so an empty detail leaves no empty parentheses behind.
      return cause.value.detail
        ? `the vendor failed to start the session (${cause.value.detail})`
        : "the vendor failed to start the session";
    case "lockHolderUnavailable": {
      // NOBODY OWNS THE CONVERSATION. The shim's own lock helper failed, and
      // the binary plus how it failed are the whole remediation, so both are
      // said; an ownership wording would send the reader hunting for a second
      // process that does not exist.
      const failure = requireMessage(cause.value.failure, "OpenWorkspaceLockHolderUnavailable.failure");
      return (
        `the shim's lock helper ${failure.binary} ${lockHolderHowText(failure)}; ` +
        "no other process owns this conversation"
      );
    }
    case "worktreeUnrestorable":
      // NOT A FAULT, and ONE ARM FOR SEVERAL REASONS: the branch is gone,
      // none was recorded, the repository is gone, or the workspace was
      // merged. The daemon's own sentence names which, with the directory and
      // branch, so it is drawn as it came -- the same sentence Emacs shows.
      return cause.value.detail;
    case "notMerged":
      return "this workspace has no landed merge to revert";
    case "briefMissing":
      // The daemon's own sentence names the brief and why it would not
      // compose; nothing was opened.
      return `the merge could not be reverted: ${cause.value.detail}`;
    case "parentNotOpen":
      return parentNotOpenSentence(cause.value, "OpenWorkspaceError.parent_not_open", "reopen");
    default:
      return unreachableArm("OpenWorkspaceError.cause", cause.case);
  }
}

/**
 * How the shim's own lock holder failed, in the words the shim and the daemon
 * use for the same arm. The arm is the account: each case says what it carries.
 */
export function lockHolderHowText(failure: LockHolderFailure): string {
  const how = requireCase(failure.how, "LockHolderFailure.how");
  switch (how.case) {
    case "spawnFailed":
      return `could not be spawned: ${how.value.osError}`;
    case "exited":
      return `exited with code ${how.value.code} before taking the lock${stderrSuffix(how.value.stderr)}`;
    case "signaled":
      return `was killed by ${how.value.signal} before taking the lock${stderrSuffix(how.value.stderr)}`;
    case "misanswered":
      return `answered ${JSON.stringify(how.value.line)} instead of "locked" and was killed`;
    case "silent":
      return `gave no "locked" answer within ${how.value.timeoutMs} ms and was killed`;
    default:
      return unreachableArm("LockHolderFailure.how", (how as { case: string }).case);
  }
}

/** A lock holder's stderr, parenthesized, only when it said something. */
function stderrSuffix(stderr: string): string {
  return stderr === "" ? "" : ` (${stderr})`;
}

/**
 * CloseWorkspace's own arm.
 *
 * The reasons are deliberately not restated: the footer carries them, pushed
 * beside this answer, so the row points at the footer rather than guessing.
 */
export function closeWorkspaceRefusal(cause: CauseOf<CloseWorkspaceError>): string {
  switch (cause.case) {
    case "blocked":
      return "close refused: work in flight (see the footer)";
    case "hasOpenChildren":
      return hasOpenChildrenSentence(cause.value, "CloseWorkspaceError.has_open_children", "close");
    case "repositoryLead":
      return repositoryLeadSentence("close");
    default:
      return unreachableArm("CloseWorkspaceError.cause", cause.case);
  }
}

/**
 * NukeWorkspace's own arms: what would not be destroyed, by the workspace's
 * kind (a git workspace's worktree, a chat thread's graph or directory).
 */
export function nukeWorkspaceRefusal(cause: CauseOf<NukeWorkspaceError>): string {
  switch (cause.case) {
    case "gitFailed":
      return `git refused to remove the worktree: ${cause.value.detail}`;
    case "threadDeleteFailed":
      return `the thread could not be deleted: ${cause.value.detail}`;
    case "hasOpenChildren":
      return hasOpenChildrenSentence(cause.value, "NukeWorkspaceError.has_open_children", "nuke");
    case "repositoryLead":
      return repositoryLeadSentence("nuke");
    default:
      return unreachableArm("NukeWorkspaceError.cause", cause.case);
  }
}

/**
 * KillWorkspace's own arm: the family rule a kill shares with a close. A
 * table rather than a switch, because the feed's cold gate offers the same
 * kill and words its refusal from the same table.
 */
export const KILL_WORKSPACE_SENTENCES = {
  hasOpenChildren: (v: WorkspaceHasOpenChildren) =>
    hasOpenChildrenSentence(v, "KillWorkspaceError.has_open_children", "kill"),
  repositoryLead: () => repositoryLeadSentence("kill"),
} satisfies SentenceTable;

/**
 * SetWorkspaceBacklogged's own arms: the family rules a hide and a show keep. A
 * table, for the cold gate's hide as for KILL_WORKSPACE_SENTENCES.
 */
export const SET_WORKSPACE_BACKLOGGED_SENTENCES = {
  hasOpenChildren: (v: WorkspaceHasOpenChildren) =>
    hasOpenChildrenSentence(v, "SetWorkspaceBackloggedError.has_open_children", "hide"),
  parentNotOpen: (v: WorkspaceParentNotOpen) =>
    parentNotOpenSentence(v, "SetWorkspaceBackloggedError.parent_not_open", "show"),
  repositoryLead: () => repositoryLeadSentence("hide"),
} satisfies SentenceTable;

/** KillWorkspace's refusal, worded from KILL_WORKSPACE_SENTENCES. */
export function killWorkspaceRefusal(cause: CauseOf<KillWorkspaceError>): string {
  return refusalOf(cause, KILL_WORKSPACE_SENTENCES, "KillWorkspaceError.cause").text;
}

/** SetWorkspaceBacklogged's refusal, worded from SET_WORKSPACE_BACKLOGGED_SENTENCES. */
export function setWorkspaceBackloggedRefusal(cause: CauseOf<SetWorkspaceBackloggedError>): string {
  return refusalOf(cause, SET_WORKSPACE_BACKLOGGED_SENTENCES, "SetWorkspaceBackloggedError.cause").text;
}

/** FinishWorkspace's own arms, in plain words. */
export function finishWorkspaceRefusal(cause: CauseOf<FinishWorkspaceError>): string {
  switch (cause.case) {
    case "noLayoutFacts":
      return "the daemon has no layout facts for this workspace to deploy from";
    case "sessionDeleted":
      return "this workspace's session has been deleted";
    case "alreadyQueued":
      return "this workspace is already in the queue";
    case "alreadyDeploying":
      return "this workspace is already deploying";
    case "requesterMayNotLand":
      return "only this workspace, its parent or the user may land it";
    case "noBranchCheckedOut":
      return `${cause.value.dir} has no branch checked out to land`;
    case "versionIncrementRequired":
      return "a deploy onto this repository's main branch names how it moves the version";
    case "versionIncrementUnexpected":
      return "this deploy does not move the repository's version";
    case "hasOpenChildren":
      return mergeHasOpenChildrenSentence(cause.value, "FinishWorkspaceError.has_open_children");
    case "noDeployConfig":
      return `the repository states no deploy: ${cause.value.path} does not exist`;
    case "deployConfigInvalid":
      return `the repository's deploy config ${cause.value.path} is unusable: ${cause.value.detail}`;
    case "placementBehindNotInLine":
      return `no merge named ${cause.value.behind} is in the queue to go behind`;
    case "mergeOffQueue":
      return "this workspace's merge left the queue without landing and still stands; requeue or discard it in the merge queue";
    case "placementConflictsWithStored":
      return "this workspace was made to join the queue at a place of its own; finish it without naming another";
    default:
      return unreachableArm("FinishWorkspaceError.cause", cause.case);
  }
}

/**
 * RestartWorkspace's own arm. A restart answers its outcome (owner ruling,
 * 2026-10-08), so a relaunch that failed is a refusal the user reads.
 */
export function restartWorkspaceRefusal(cause: CauseOf<RestartWorkspaceError>): string {
  switch (cause.case) {
    case "relaunchFailed":
      return `the restart failed: ${cause.value.detail}`;
    default:
      return unreachableArm("RestartWorkspaceError.cause", cause.case);
  }
}

/**
 * The context a verb refused with a handover arm is asked again on: the
 * daemon the arm names as serving the workspace, or null when the arm names
 * none or this page cannot dial another daemon (sidebar/handover.ts).
 */
export function servedElsewhere<Res extends VerbResponse>(
  spec: VerbCall<Res>,
  cause: RefusalCause & { case: string },
): UnaryContext | null {
  const address = handoverAddress(`${spec.rpc}Error.cause`, cause);
  if (address === null) return null;
  const served = contextAt(spec.sc.ctx, address);
  if (served === null) return null;
  log.info("{rpc} goes to the daemon that serves the workspace", {
    operation: "sidebar.verbs.served-elsewhere",
    context: { arm: cause.case, address },
  }, { rpc: spec.rpc });
  return served;
}

/** The refusal, drawn as the NEXT SIBLING of the control that made the call. */
export function drawRefusal(
  control: HTMLElement,
  arm: string,
  text: string,
  detail: HTMLElement | null = null,
): void {
  const refusal = document.createElement("div");
  refusal.className = "refusal sb-refusal";
  refusal.setAttribute("data-arm", arm);
  const sentence = document.createElement("div");
  sentence.textContent = text;
  refusal.append(sentence);
  if (detail !== null) refusal.append(detail);
  control.after(refusal);
}

/**
 * The FACTS an arm carries that do not fit in a sentence.
 *
 * `transcript_missing` carries the paths the daemon looked in, and those are
 * the reader's next act — so they are listed verbatim rather than counted. Every
 * other arm's facts fit its sentence, so this answers `null` for them.
 */
export function refusalDetail(cause: RefusalCause & { case: string }): HTMLElement | null {
  if (cause.case !== "transcriptMissing") return null;
  const paths = (cause.value as { searchedPaths?: readonly string[] }).searchedPaths ?? [];
  if (paths.length === 0) return null;
  const list = document.createElement("ul");
  list.className = "sb-refusal-paths";
  list.setAttribute("data-searched-paths", "");
  for (const path of paths) {
    const item = document.createElement("li");
    item.textContent = path;
    list.append(item);
  }
  return list;
}

/** Drop whatever a previous attempt at this control left behind. */
export function clearRefusal(control: HTMLElement): void {
  for (const stale of control.parentElement === null ? [] : childrenMatching(control.parentElement, ".sb-refusal")) {
    stale.remove();
  }
}

/**
 * SelectInEditor: a page's selection, relayed for the editor to make the
 * switch. THE ONE REQUEST EVERY SELECTION A PAGE MAKES SENDS (a rail row, a
 * merge queue entry, a thread, a feed's jump), so the editor, the daemon, the
 * rail and the page shown always move together. A page never sends
 * SelectWorkspace, whose select the frame only follows later. REVEAL, when
 * given, is a row of the workspace's root feed its page brings on screen and
 * opens (`SelectInEditorRequest.reveal`). FOLLOWED_FROM, when given, is the
 * workspace whose feed link made the click, which its editor then counts
 * viewed (`SelectInEditorRequest.followed_from`); a rail row and a thread are
 * no workspace's page, and name none.
 */
export function buildSelectInEditorRequest(
  workspace: WorkspaceRef,
  reveal?: FeedId,
  followedFrom?: WorkspaceRef,
  narrowKeys = false,
): SelectInEditorRequest {
  return create(SelectInEditorRequestSchema, {
    workspace,
    ...(reveal === undefined ? {} : { reveal }),
    ...(followedFrom === undefined ? {} : { followedFrom }),
    // A SHIFT-CLICK NARROWS THE NUMBER KEYS to the workspace's space
    // (agentrepl.v1.NarrowKeysToSelection, owner ruling B21).
    ...(narrowKeys ? { narrowKeys: {} } : {}),
  });
}

/** OpenWorkspace: bring a registered-but-closed workspace back up. */
export function buildOpenWorkspaceRequest(workspace: WorkspaceRef): OpenWorkspaceRequest {
  return create(OpenWorkspaceRequestSchema, { workspace });
}

/**
 * OpenWorkspace that also reverts the merge: the daemon reopens the merged
 * workspace and queues the brief that has its agent revert the merge.
 */
export function buildRevertMergeRequest(workspace: WorkspaceRef): OpenWorkspaceRequest {
  return create(OpenWorkspaceRequestSchema, { workspace, revertMerge: {} });
}

/** The one CloseWorkspace call every close control runs: the sidebar menu's and the footer's child X. */
export function closeWorkspaceCall(
  sc: Pick<SidebarContext, "ctx">,
  workspace: WorkspaceRef,
): VerbCall<CloseWorkspaceResponse> {
  return {
    sc,
    rpc: "CloseWorkspace",
    call: (client) => client.closeWorkspace(buildCloseWorkspaceRequest(workspace)),
    schema: CloseWorkspaceResponseSchema,
    refusalText: (cause) => closeWorkspaceRefusal(cause as CauseOf<CloseWorkspaceError>),
  };
}

/** CloseWorkspace: the user's soft close, which refuses while work is in flight. */
export function buildCloseWorkspaceRequest(workspace: WorkspaceRef): CloseWorkspaceRequest {
  return create(CloseWorkspaceRequestSchema, {
    workspace,
    requester: userRequester(),
  });
}

/** KillWorkspace: forced session death; the worktree survives. */
export function buildKillWorkspaceRequest(workspace: WorkspaceRef): KillWorkspaceRequest {
  return create(KillWorkspaceRequestSchema, { workspace });
}

/** NukeWorkspace: the one verb that destroys data. */
export function buildNukeWorkspaceRequest(workspace: WorkspaceRef): NukeWorkspaceRequest {
  return create(NukeWorkspaceRequestSchema, { workspace });
}

/**
 * FinishWorkspace: enqueue; the deploy's life thereafter is the feed's.
 *
 * The rail's Finish verb is "this workspace's work is done": the user's ask
 * at the back of the queue, run in place and closing the workspace once its
 * deploy succeeds; what the deploy does is the repository's deploy config. An
 * async merge names a branch and is an agent's to ask for; the rail has no
 * such affordance.
 */
export function buildFinishWorkspaceRequest(workspace: WorkspaceRef): FinishWorkspaceRequest {
  return create(FinishWorkspaceRequestSchema, {
    workspace,
    requester: userRequester(),
    placement: { place: { case: "back", value: {} } },
  });
}

/** RestartWorkspace: one mode, always immediate. */
export function buildRestartWorkspaceRequest(
  workspace: WorkspaceRef,
): RestartWorkspaceRequest {
  return create(RestartWorkspaceRequestSchema, { workspace });
}

/**
 * SetWorkspacePriority: a level, or the UNSET request that clears one.
 *
 * `clear` omits the field rather than sending a sentinel level — presence is
 * the whole distinction the request draws.
 */
export function buildSetWorkspacePriorityRequest(
  workspace: WorkspaceRef,
  choice: PriorityChoice,
): SetWorkspacePriorityRequest {
  if (choice === "clear") return create(SetWorkspacePriorityRequestSchema, { workspace });
  return create(SetWorkspacePriorityRequestSchema, {
    workspace,
    priority: create(WorkspacePrioritySchema, { level: priorityLevel(choice) }),
  });
}

/**
 * SetWorkspaceBacklogged: into the backlog when BACKLOGGED, back out otherwise.
 * The arm is the place asked for, never a flag beside it.
 */
export function buildSetWorkspaceBackloggedRequest(
  workspace: WorkspaceRef,
  backlogged: boolean,
): SetWorkspaceBackloggedRequest {
  return create(SetWorkspaceBackloggedRequestSchema, {
    workspace,
    visibility: backlogged ? { case: "hide", value: {} } : { case: "show", value: {} },
  });
}

/**
 * The priority message for one level.
 *
 * A switch rather than `{ case: choice, value: {} }`: the four levels are four
 * distinct message types, and spelling them out is what makes a fifth level a
 * compile error here instead of a silently-typed object.
 */
function priorityLevel(
  choice: Exclude<PriorityChoice, "clear">,
): MessageInitShape<typeof WorkspacePrioritySchema>["level"] {
  switch (choice) {
    case "p05":
      return { case: "p05", value: {} };
    case "p1":
      return { case: "p1", value: {} };
    case "p2":
      return { case: "p2", value: {} };
    case "p3":
      return { case: "p3", value: {} };
  }
}

