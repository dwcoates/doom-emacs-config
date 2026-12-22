// @vitest-environment jsdom
import { createControl, type Control } from "../../src/control.js";
import { describe, expect, it, vi } from "vitest";
import { create } from "@bufbuild/protobuf";
import { captureLogRecords, forwardedRecord, forwardedRecords } from "../log-capture.js";
import { isHandoverArm } from "../../src/sidebar/handover.js";
import { SELECT_WORKSPACE_EXPECTED_ARMS } from "../../src/rpc/refusal.js";
import {
  OpenWorkspaceErrorSchema,
  OpenWorkspaceResponseSchema,
  OpenWorkspaceLockHolderUnavailableSchema,
  OpenWorkspaceVendorStartFailedSchema,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_open_workspace_pb";
import {
  KillWorkspaceErrorSchema,
  KillWorkspaceResponseSchema,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_kill_workspace_pb";
import {
  SetWorkspaceBackloggedErrorSchema,
  SetWorkspaceBackloggedResponseSchema,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_set_workspace_backlogged_pb";
import {
  FinishWorkspaceErrorSchema,
  FinishWorkspaceResponseSchema,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_finish_workspace_pb";
import {
  RestartWorkspaceErrorSchema,
  RestartWorkspaceResponseSchema,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_restart_workspace_pb";
import {
  SelectInEditorErrorSchema,
  SelectInEditorResponseSchema,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_select_in_editor_pb";
import {
  SetWorkspacePriorityErrorSchema,
  SetWorkspacePriorityResponseSchema,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_set_workspace_priority_pb";
import { FeedIdSchema } from "../../../proto/gen/ts/frontend/v1/feed_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { LockHolderFailureSchema } from "../../../proto/gen/ts/conversation/v1/session_pb";
import { MalformedView } from "../../src/rpc/malformed.js";
import {
  buildKillWorkspaceRequest,
  killWorkspaceRefusal,
  setWorkspaceBackloggedRefusal,
  buildFinishWorkspaceRequest,
  buildLandWorkspaceRequest,
  buildOpenWorkspaceRequest,
  buildRevertMergeRequest,
  buildRestartWorkspaceRequest,
  restartWorkspaceRefusal,
  buildSelectInEditorRequest,
  buildSetWorkspacePriorityRequest,
  buildSetWorkspaceBackloggedRequest,
  drawKillConfirm,
  drawFinishChoice,
  drawRowMenu,
  drawThreadMenu,
  verbLabel,
  finishWorkspaceRefusal,
  finishWorkspaceCall,
  lockHolderHowText,
  openWorkspaceRefusal,
  fireVerb,
  runOpenWorkspace,
  refusalCause,
  refusalDetail,
  runSelectVerb,
  runVerb,
} from "../../src/sidebar/verbs.js";
import { oneofArms } from "../arms.js";
import { appContext, sidebarContext } from "./harness.js";

const TARGET_WS = create(WorkspaceRefSchema, { id: "ws-7", dir: "/w/seven" });

function target(impl = {}) {
  const sc = sidebarContext(appContext(impl));
  return { sc, workspace: TARGET_WS, name: "seven", kind: "workspace" as const };
}

/** Click a control and let the verb's promise settle. */
async function click(control: Element): Promise<void> {
  (control as HTMLElement).dispatchEvent(new MouseEvent("click", { bubbles: true }));
  // The verb's own promise chain: let every pending microtask and the
  // transport's task drain before asserting on what it drew.
  await new Promise((resolve) => globalThis.setTimeout(resolve, 0));
}

describe("the requests each verb is", () => {
  it("addresses SelectInEditor with the row's echoed identity", () => {
    expect(buildSelectInEditorRequest(TARGET_WS).workspace).toEqual(TARGET_WS);
  });

  it("asks SelectInEditor to reveal nothing when no row is named", () => {
    expect(buildSelectInEditorRequest(TARGET_WS).reveal).toBeUndefined();
  });

  it("asks SelectInEditor to reveal the row named", () => {
    expect(buildSelectInEditorRequest(TARGET_WS, create(FeedIdSchema, { value: "bubble-1" })).reveal?.value).toBe("bubble-1");
  });

  it("names no workspace SelectInEditor was followed from when none is given", () => {
    expect(buildSelectInEditorRequest(TARGET_WS).followedFrom).toBeUndefined();
  });

  it("names the workspace SelectInEditor was followed from", () => {
    const source = create(WorkspaceRefSchema, { id: "ws-3", dir: "/w/three" });
    expect(buildSelectInEditorRequest(TARGET_WS, undefined, source).followedFrom).toEqual(source);
  });

  it("addresses OpenWorkspace with the row's echoed identity", () => {
    expect(buildOpenWorkspaceRequest(TARGET_WS).workspace).toEqual(TARGET_WS);
  });

  it("asks no revert of an ordinary OpenWorkspace", () => {
    expect(buildOpenWorkspaceRequest(TARGET_WS).revertMerge).toBeUndefined();
  });

  it("addresses the revert's OpenWorkspace with the row's echoed identity", () => {
    expect(buildRevertMergeRequest(TARGET_WS).workspace).toEqual(TARGET_WS);
  });

  it("asks the revert of the merge on the revert's OpenWorkspace", () => {
    expect(buildRevertMergeRequest(TARGET_WS).revertMerge).toBeDefined();
  });

  it("addresses KillWorkspace with the row's echoed identity", () => {
    expect(buildKillWorkspaceRequest(TARGET_WS).workspace).toEqual(TARGET_WS);
  });

  it.each(["delivered", "abandoned"] as const)("addresses the %s FinishWorkspace with the row's echoed identity", (outcome) => {
    expect(buildFinishWorkspaceRequest(TARGET_WS, outcome).workspace).toEqual(TARGET_WS);
  });

  it.each(["delivered", "abandoned"] as const)("asks the %s FinishWorkspace as the user", (outcome) => {
    expect(buildFinishWorkspaceRequest(TARGET_WS, outcome).requester?.asker.case).toBe("user");
  });

  it.each(["delivered", "abandoned"] as const)("sends the %s outcome arm, never standing", (outcome) => {
    const req = buildFinishWorkspaceRequest(TARGET_WS, outcome);
    expect([req.outcome.case, req.outcome.value]).toMatchObject([outcome, { stand: false }]);
  });

  it("addresses the land's FinishWorkspace with the row's echoed identity", () => {
    expect(buildLandWorkspaceRequest(TARGET_WS).workspace).toEqual(TARGET_WS);
  });

  it("asks the land's FinishWorkspace as the user", () => {
    expect(buildLandWorkspaceRequest(TARGET_WS).requester?.asker.case).toBe("user");
  });

  it("sends the land arm at the back of the queue", () => {
    const req = buildLandWorkspaceRequest(TARGET_WS);
    expect([req.outcome.case, req.outcome.case === "land" ? req.outcome.value.placement?.place.case : undefined]).toEqual(["land", "back"]);
  });

  it("echoes the row's workspace on the one-mode restart request", () => {
    expect(buildRestartWorkspaceRequest(TARGET_WS).workspace?.id).toBe("ws-7");
  });

  it.each(["p05", "p1", "p2", "p3"] as const)("sets the %s priority arm", (choice) => {
    expect(buildSetWorkspacePriorityRequest(TARGET_WS, choice).priority?.level.case).toBe(choice);
  });

  it("clears a priority by omitting the field, never by a sentinel level", () => {
    expect(buildSetWorkspacePriorityRequest(TARGET_WS, "clear").priority).toBeUndefined();
  });

  it.each([
    [true, "hide"],
    [false, "show"],
  ] as const)("asks backlogged=%s as the %s arm", (backlogged, arm) => {
    const request = buildSetWorkspaceBackloggedRequest(TARGET_WS, backlogged);
    expect([request.workspace, request.visibility.case]).toEqual([TARGET_WS, arm]);
  });
});

describe("the menu", () => {
  it("offers every verb the sidebar section declares", () => {
    const menu = drawRowMenu(target());
    const verbs = [...menu.querySelectorAll("[data-verb]")].map((el) =>
      el.getAttribute("data-verb"),
    );
    // The verb hook sits on the control that ISSUES the request: the priority
    // menu's five choices are five priority controls, and the two destructive
    // verbs live on their confirmation's go button rather than on the entry
    // that only reveals it.
    expect(verbs).toEqual([
      "open",
      "finish",
      "finish",
      "land",
      "restart",
      "priority",
      "priority",
      "priority",
      "priority",
      "priority",
      "kill",
    ]);
  });

  it("delimits its rows with the one shared list class", () => {
    expect(drawRowMenu(target()).classList.contains("list-rows")).toBe(true);
  });

  it("keeps the priority levels folded until the entry is opened", () => {
    const menu = drawRowMenu(target());
    const submenu = menu.querySelector("[data-verb='priority']")?.parentElement;
    expect((submenu as HTMLElement).hidden).toBe(true);
  });

  it("offers the four levels and the clear", () => {
    const menu = drawRowMenu(target());
    // The choice rides on the button's `value`: `data-priority` inside a row
    // is the row's priority BADGE, and a row served none carries none.
    const levels = [...menu.querySelectorAll<Control>("[data-verb='priority']")].map(
      (el) => el.getAttribute("value"),
    );
    expect(levels).toEqual(["p05", "p1", "p2", "p3", "clear"]);
  });
});

describe("the two verbs that ask first", () => {
  it("asks before killing a session", async () => {
    const t = target();
    const menu = drawRowMenu(t);
    await click(menu.querySelector("[data-verb='kill']") as Element);
    expect(menu.querySelector(".sb-confirm")).not.toBeNull();
  });

  it("draws exactly one confirmation, revealed rather than stacked", async () => {
    const t = target();
    const menu = drawRowMenu(t);
    const entry = (menu.querySelector("[data-verb='kill']") as HTMLElement).closest(
      ".sb-menu-row",
    ) as HTMLElement;
    await click(entry.querySelector(".sb-menu-item") as Element);
    await click(entry.querySelector(".sb-menu-item") as Element);
    expect(entry.querySelectorAll(".sb-confirm").length).toBe(1);
  });

  it("asks how the work ended before finishing a workspace", async () => {
    const menu = drawRowMenu(target());
    const entry = (menu.querySelector("[data-verb='finish']") as HTMLElement).closest(".sb-menu-row") as HTMLElement;
    await click(entry.querySelector(".sb-menu-item") as Element);
    expect((entry.querySelector(".sb-confirm-finish") as HTMLElement).hidden).toBe(false);
  });

  it("offers a delivered and an abandoned finish, and no third choice", () => {
    const t = target();
    const outcomes = [...drawFinishChoice(t.sc, t.workspace, t.kind).querySelectorAll("[data-verb='finish']")].map((el) =>
      el.getAttribute("data-outcome"),
    );
    expect(outcomes).toEqual(["delivered", "abandoned"]);
  });

  it.each(["delivered", "abandoned"] as const)("tells its caller of a %s finish as it is sent", async (outcome) => {
    const t = target();
    const sent = vi.fn<(outcome: string, answered: Promise<boolean>) => void>();
    const choice = drawFinishChoice(t.sc, t.workspace, t.kind, sent);
    await click(choice.querySelector(`[data-outcome="${outcome}"]`) as Element);
    expect(sent.mock.calls).toEqual([[outcome, expect.any(Promise)]]);
  });

  it("says a finish removes the worktree and keeps the branch", () => {
    const t = target();
    const note = drawFinishChoice(t.sc, t.workspace, t.kind).querySelector(".sb-confirm-note");
    expect(note?.textContent).toContain("Its worktree is removed; the branch stays.");
  });

  it("says a kill leaves the workspace open", () => {
    const note = drawKillConfirm(target()).querySelector(".sb-confirm-note");
    expect(note?.textContent).toContain("The workspace stays open.");
  });
});

/**
 * A payload for every arm that carries a fact, so the schema-driven sweep can
 * build a WELL-FORMED refusal for each arm without a per-arm test body.
 */
const CAUSE_FILL: Readonly<Record<string, Record<string, unknown>>> = {
  workspaceRefMismatch: { registryDir: "/w/registry" },
  transferringAway: { address: "127.0.0.1:7777" },
  transcriptMissing: { vendorSessionId: "vs-1", searchedPaths: ["/a", "/b"] },
  spawnFailed: { detail: "exec format error" },
  relaunchFailed: { detail: "the prelaunched shim died" },
  vendorStartFailed: { detail: "the sdk threw before its first message" },
  worktreeUnrestorable: {
    dir: "/w/gone",
    branch: "feature/gone",
    detail: "the workspace's directory /w/gone is gone and its branch feature/gone no longer exists in /w; there is nothing to restore it from",
  },
  lockHolderUnavailable: {
    failure: { binary: "/b/shim-lock", how: { case: "exited", value: { code: 1, stderr: "EACCES" } } },
  },
  uncommittedChanges: { dir: "/w/seven", detail: "M a.go" },
  worktreeRemovalFailed: { dir: "/w/seven", detail: "git worktree remove failed" },
  noDeployConfig: { path: "/r/.agent-repl/deploy.yaml" },
  deployConfigInvalid: { path: "/r/.agent-repl/deploy.yaml", detail: "pre_deploy is required" },
  briefMissing: { detail: "the workspace-merge-revert brief is unreadable" },
  hasOpenChildren: { parent: { id: "p", dir: "/w/parent" }, children: [{ id: "c", dir: "/w/child" }] },
  parentNotOpen: { parent: { id: "p", dir: "/w/parent" }, state: { case: "backlogged", value: {} } },
};

/** One verb, enough to issue it and to enumerate what it can refuse with. */
interface VerbUnderTest {
  rpc: string;
  method: string;
  responseSchema: Parameters<typeof create>[0];
  errorSchema: Parameters<typeof oneofArms>[0];
  call: (t: ReturnType<typeof target>, control: HTMLElement) => Promise<boolean>;
  /** Arms that are expected answers rather than refusals (`VerbCall.expectedArms`). */
  expected?: Readonly<Record<string, string>>;
}

const VERBS: readonly VerbUnderTest[] = [
  {
    rpc: "OpenWorkspace",
    method: "openWorkspace",
    responseSchema: OpenWorkspaceResponseSchema,
    errorSchema: OpenWorkspaceErrorSchema,
    call: (t, control) => runOpenWorkspace(control, t.sc, buildOpenWorkspaceRequest(TARGET_WS)),
  },
  {
    rpc: "KillWorkspace",
    method: "killWorkspace",
    responseSchema: KillWorkspaceResponseSchema,
    errorSchema: KillWorkspaceErrorSchema,
    call: (t, control) =>
      runVerb(control, {
        sc: t.sc,
        rpc: "KillWorkspace",
        call: (client) => client.killWorkspace(buildKillWorkspaceRequest(TARGET_WS)),
        schema: KillWorkspaceResponseSchema,
        refusalText: (cause) => killWorkspaceRefusal(cause as never),
      }),
  },
  {
    rpc: "SetWorkspaceBacklogged",
    method: "setWorkspaceBacklogged",
    responseSchema: SetWorkspaceBackloggedResponseSchema,
    errorSchema: SetWorkspaceBackloggedErrorSchema,
    call: (t, control) =>
      runVerb(control, {
        sc: t.sc,
        rpc: "SetWorkspaceBacklogged",
        call: (client) => client.setWorkspaceBacklogged(buildSetWorkspaceBackloggedRequest(TARGET_WS, true)),
        schema: SetWorkspaceBackloggedResponseSchema,
        refusalText: (cause) => setWorkspaceBackloggedRefusal(cause as never),
      }),
  },
  {
    rpc: "FinishWorkspace",
    method: "finishWorkspace",
    responseSchema: FinishWorkspaceResponseSchema,
    errorSchema: FinishWorkspaceErrorSchema,
    call: (t, control) =>
      runVerb(control, {
        sc: t.sc,
        rpc: "FinishWorkspace",
        call: (client) => client.finishWorkspace(buildLandWorkspaceRequest(TARGET_WS)),
        schema: FinishWorkspaceResponseSchema,
        refusalText: (cause) => finishWorkspaceRefusal(cause as never, "land"),
      }),
  },
  {
    rpc: "FinishWorkspace (delivered)",
    method: "finishWorkspace",
    responseSchema: FinishWorkspaceResponseSchema,
    errorSchema: FinishWorkspaceErrorSchema,
    call: (t, control) => runVerb(control, finishWorkspaceCall(t.sc, TARGET_WS, "delivered")),
  },
  {
    rpc: "RestartWorkspace",
    method: "restartWorkspace",
    responseSchema: RestartWorkspaceResponseSchema,
    errorSchema: RestartWorkspaceErrorSchema,
    call: (t, control) =>
      runVerb(control, {
        sc: t.sc,
        rpc: "RestartWorkspace",
        call: (client) => client.restartWorkspace(buildRestartWorkspaceRequest(TARGET_WS)),
        schema: RestartWorkspaceResponseSchema,
        refusalText: (cause) => restartWorkspaceRefusal(cause as never),
      }),
  },
  {
    rpc: "SetWorkspacePriority",
    method: "setWorkspacePriority",
    responseSchema: SetWorkspacePriorityResponseSchema,
    errorSchema: SetWorkspacePriorityErrorSchema,
    call: (t, control) =>
      runVerb(control, {
        sc: t.sc,
        rpc: "SetWorkspacePriority",
        call: (client) =>
          client.setWorkspacePriority(buildSetWorkspacePriorityRequest(TARGET_WS, "p1")),
        schema: SetWorkspacePriorityResponseSchema,
      }),
  },
  {
    rpc: "SelectInEditor",
    method: "selectInEditor",
    responseSchema: SelectInEditorResponseSchema,
    errorSchema: SelectInEditorErrorSchema,
    call: (t, control) =>
      runSelectVerb(control, {
        sc: t.sc,
        rpc: "SelectInEditor",
        call: (client) => client.selectInEditor(buildSelectInEditorRequest(TARGET_WS)),
        schema: SelectInEditorResponseSchema,
      }),
    expected: SELECT_WORKSPACE_EXPECTED_ARMS,
  },
];

/** Issue VERB against a daemon that refuses with ARM, and answer the element. */
async function refuseWith(verb: VerbUnderTest, arm: string): Promise<Element | null> {
  const t = target({
    [verb.method]: () =>
      create(verb.responseSchema as typeof OpenWorkspaceResponseSchema, {
        result: {
          case: "error",
          value: { cause: { case: arm, value: CAUSE_FILL[arm] ?? {} } },
        },
      } as never),
  });
  const host = document.createElement("div");
  const control = createControl();
  host.appendChild(control);
  await verb.call(t, control);
  return host.querySelector(".refusal[data-arm]");
}

/** The verb under test whose rpc is RPC; the table's order is not relied on. */
function verbNamed(rpc: string): VerbUnderTest {
  const verb = VERBS.find((candidate) => candidate.rpc === rpc);
  if (verb === undefined) throw new Error(`no verb under test is ${rpc}`);
  return verb;
}

describe.each(VERBS.map((verb) => [verb.rpc, verb] as const))(
  "%s's typed refusal",
  (_rpc, verb) => {
    // An expected answer draws no refusal, and neither does a handover, at
    // either end, which is a lifecycle state; both are pinned separately below.
    const arms = oneofArms(verb.errorSchema, "cause").filter(
      (arm) => verb.expected?.[arm] === undefined && !isHandoverArm(arm),
    );

    it.each(arms)("labels the %s arm with its own case name", async (arm) => {
      expect((await refuseWith(verb, arm))?.getAttribute("data-arm")).toBe(arm);
    });

    it.each(arms)("says something about the %s arm", async (arm) => {
      expect((await refuseWith(verb, arm))?.textContent).not.toBe("");
    });
  },
);

describe("an expected answer", () => {
  const select = VERBS.find((verb) => verb.rpc === "SelectInEditor");

  it("draws no refusal for a select a daemon standing down answered", async () => {
    expect(await refuseWith(select!, "standingDown")).toBeNull();
  });

  it("records a select a daemon standing down answered at INFO", async () => {
    const capture = captureLogRecords();
    await refuseWith(select!, "standingDown");
    const record = await forwardedRecord(capture, "sidebar.verbs.expected_answer");
    expect(record.level.case).toBe("info");
  });

  it("re-enables the row a daemon standing down answered", async () => {
    const t = target({
      selectInEditor: () =>
        create(SelectInEditorResponseSchema, {
          result: { case: "error", value: { cause: { case: "standingDown", value: {} } } },
        }),
    });
    const control = createControl();
    await select!.call(t, control);
    expect(control.disabled).toBe(false);
  });
});

type HandoverCause =
  | { case: "notYetAdopted"; value: { address?: string } }
  | { case: "transferringAway"; value: { address: string } };

const selectAnswer = (cause: HandoverCause | null) =>
  create(SelectInEditorResponseSchema, {
    result:
      cause === null
        ? { case: "success", value: { route: { case: "relayed", value: {} } } }
        : { case: "error", value: { cause } },
  });

/** A row target whose daemon refuses with CAUSE, and whose host can dial INCUMBENT. */
function handoverTargetOf(cause: HandoverCause, incumbent: () => ReturnType<typeof selectAnswer>) {
  const dialed: string[] = [];
  const refused = appContext({ selectInEditor: () => selectAnswer(cause) });
  const served = appContext({ selectInEditor: incumbent });
  const ctx = {
    ...refused,
    clientAt: (at: string) => {
      dialed.push(at);
      return served.client;
    },
  };
  return { t: { sc: sidebarContext(ctx), workspace: TARGET_WS, name: "seven", kind: "workspace" as const }, dialed };
}

/** Click the row through TARGET and answer the drawn refusal, if any, and the control. */
async function clickRow(t: ReturnType<typeof handoverTargetOf>["t"]) {
  const host = document.createElement("div");
  const control = createControl();
  host.appendChild(control);
  const done = await runVerb(control, {
    sc: t.sc,
    rpc: "SelectInEditor",
    call: (client) => client.selectInEditor(buildSelectInEditorRequest(TARGET_WS)),
    schema: SelectInEditorResponseSchema,
    expectedArms: SELECT_WORKSPACE_EXPECTED_ARMS,
  });
  return { done, control, refusal: host.querySelector(".refusal") };
}

describe("a workspace a handover has not moved yet", () => {
  /** A row target whose daemon refuses with not_yet_adopted naming ADDRESS, and whose host can dial INCUMBENT. */
  const handoverTarget = (address: string | undefined, incumbent: () => ReturnType<typeof selectAnswer>) =>
    handoverTargetOf({ case: "notYetAdopted", value: address === undefined ? {} : { address } }, incumbent);

  it("asks the daemon the refusal names", async () => {
    const { t, dialed } = handoverTarget("127.0.0.1:6666", () => selectAnswer(null));
    await clickRow(t);
    expect(dialed).toEqual(["127.0.0.1:6666"]);
  });

  it("answers the named daemon's success as the verb's", async () => {
    const { t } = handoverTarget("127.0.0.1:6666", () => selectAnswer(null));
    expect((await clickRow(t)).done).toBe(true);
  });

  it("records where the verb went at INFO", async () => {
    const capture = captureLogRecords();
    const { t } = handoverTarget("127.0.0.1:6666", () => selectAnswer(null));
    await clickRow(t);
    const record = await forwardedRecord(capture, "sidebar.verbs.served-elsewhere");
    expect(record.level.case).toBe("info");
  });

  it("draws nothing under the row when no daemon is named", async () => {
    const { t } = handoverTarget(undefined, () => selectAnswer(null));
    expect((await clickRow(t)).refusal).toBeNull();
  });

  it("dials nothing when no daemon is named", async () => {
    const { t, dialed } = handoverTarget(undefined, () => selectAnswer(null));
    await clickRow(t);
    expect(dialed).toEqual([]);
  });

  it("re-enables the row when no daemon is named", async () => {
    const { t } = handoverTarget(undefined, () => selectAnswer(null));
    expect((await clickRow(t)).control.disabled).toBe(false);
  });

  it("records the handover wait at INFO", async () => {
    const capture = captureLogRecords();
    const { t } = handoverTarget(undefined, () => selectAnswer(null));
    await clickRow(t);
    const record = await forwardedRecord(capture, "sidebar.verbs.handover");
    expect(record.level.case).toBe("info");
  });

  it("asks the named daemon once even when it refuses the same way", async () => {
    const { t, dialed } = handoverTarget("127.0.0.1:6666", () =>
      selectAnswer({ case: "notYetAdopted", value: { address: "127.0.0.1:5555" } }),
    );
    await clickRow(t);
    expect(dialed).toEqual(["127.0.0.1:6666"]);
  });

  it("draws nothing when the named daemon refuses the same way", async () => {
    const { t } = handoverTarget("127.0.0.1:6666", () =>
      selectAnswer({ case: "notYetAdopted", value: { address: "127.0.0.1:5555" } }),
    );
    expect((await clickRow(t)).refusal).toBeNull();
  });

  it("draws nothing on a page that cannot dial another daemon", async () => {
    const t = target({
      selectInEditor: () => selectAnswer({ case: "notYetAdopted", value: { address: "127.0.0.1:6666" } }),
    });
    expect((await clickRow(t)).refusal).toBeNull();
  });
});

describe("a workspace a handover moved to a successor", () => {
  const SUCCESSOR = "127.0.0.1:61176";
  const movedAway = (address = SUCCESSOR): HandoverCause => ({ case: "transferringAway", value: { address } });

  it("asks the successor the refusal names", async () => {
    // Arrange
    const { t, dialed } = handoverTargetOf(movedAway(), () => selectAnswer(null));

    // Act
    await clickRow(t);

    // Assert
    expect(dialed).toEqual([SUCCESSOR]);
  });

  it("answers the successor's success as the verb's", async () => {
    // Arrange
    const { t } = handoverTargetOf(movedAway(), () => selectAnswer(null));

    // Act, Assert
    expect((await clickRow(t)).done).toBe(true);
  });

  it("records where the verb went, with its arm, at INFO", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { t } = handoverTargetOf(movedAway(), () => selectAnswer(null));

    // Act
    await clickRow(t);

    // Assert
    const record = await forwardedRecord(capture, "sidebar.verbs.served-elsewhere");
    expect(record.level.case).toBe("info");
    expect(record.context).toMatchObject({ rpc: "SelectInEditor", arm: "transferringAway", address: SUCCESSOR });
  });

  it("raises no page-wide move and records no refusal", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { t } = handoverTargetOf(movedAway(), () => selectAnswer(null));

    // Act
    await clickRow(t);

    // Assert
    const operations = (await forwardedRecords(capture)).map((record) => record.operation);
    expect(operations).not.toContain("lifecycle.move-unhandled");
    expect(operations).not.toContain("sidebar.verbs.refused");
  });

  it("draws nothing when the successor refuses the same way", async () => {
    // Arrange
    const { t } = handoverTargetOf(movedAway(), () => selectAnswer(movedAway("127.0.0.1:7777")));

    // Act, Assert
    expect((await clickRow(t)).refusal).toBeNull();
  });

  it("asks the successor once when it refuses the same way", async () => {
    // Arrange
    const { t, dialed } = handoverTargetOf(movedAway(), () => selectAnswer(movedAway("127.0.0.1:7777")));

    // Act
    await clickRow(t);

    // Assert
    expect(dialed).toEqual([SUCCESSOR]);
  });

  it("records the handover wait, with its arm, at INFO when the successor refuses the same way", async () => {
    // Arrange
    const capture = captureLogRecords();
    const { t } = handoverTargetOf(movedAway(), () => selectAnswer(movedAway("127.0.0.1:7777")));

    // Act
    await clickRow(t);

    // Assert
    const record = await forwardedRecord(capture, "sidebar.verbs.handover");
    expect(record.level.case).toBe("info");
    expect(record.context).toMatchObject({ arm: "transferringAway", retried_at_incumbent: true });
  });

  it("re-enables the row when the successor refuses the same way", async () => {
    // Arrange
    const { t } = handoverTargetOf(movedAway(), () => selectAnswer(movedAway("127.0.0.1:7777")));

    // Act, Assert
    expect((await clickRow(t)).control.disabled).toBe(false);
  });

  // A WORKSPACE PAGE BELONGS TO THE ONE WORKSPACE: there the arm is the
  // page's terminal move, drawn at the control as the integration suite's
  // 'refused as transferring_away' cases pin, never a quiet state.
  it("draws the move on a page that cannot dial another daemon", async () => {
    // Arrange
    const t = target({ selectInEditor: () => selectAnswer(movedAway()) });

    // Act, Assert
    expect((await clickRow(t)).refusal).not.toBeNull();
  });

  it("throws a malformed view for a transferring_away naming no successor", async () => {
    // Arrange
    const { t } = handoverTargetOf({ case: "transferringAway", value: { address: "" } }, () => selectAnswer(null));

    // Act, Assert
    await expect(clickRow(t)).rejects.toBeInstanceOf(MalformedView);
  });

  it("dials nothing for a transferring_away naming no successor", async () => {
    // Arrange
    const { t, dialed } = handoverTargetOf({ case: "transferringAway", value: { address: "" } }, () => selectAnswer(null));

    // Act
    await clickRow(t).catch(() => undefined);

    // Assert
    expect(dialed).toEqual([]);
  });
});

describe("the cross-cutting causes, worded once", () => {
  it("names the registry's directory on a mismatch", async () => {
    const refusal = await refuseWith(verbNamed("OpenWorkspace"), "workspaceRefMismatch");
    expect(refusal?.textContent).toContain("/w/registry");
  });
});

describe("the per-rpc causes, worded at their own site", () => {
  it("points a blocked finish at the footer, which carries the reasons", async () => {
    const refusal = await refuseWith(verbNamed("FinishWorkspace (delivered)"), "blocked");
    expect(refusal?.textContent).toBe("finish refused: work in flight (see the footer)");
  });

  it("names the directory whose uncommitted changes refuse a delivered finish", async () => {
    const refusal = await refuseWith(verbNamed("FinishWorkspace (delivered)"), "uncommittedChanges");
    expect(refusal?.textContent).toBe("finish refused: /w/seven has uncommitted changes (M a.go); commit them, or finish it as abandoned");
  });

  it("carries the detail of a worktree that could not be removed", async () => {
    const refusal = await refuseWith(verbNamed("FinishWorkspace (delivered)"), "worktreeRemovalFailed");
    expect(refusal?.textContent).toBe("the worktree /w/seven could not be removed: git worktree remove failed");
  });

  it("names a delivered finish's open children as the finish's own refusal", async () => {
    const refusal = await refuseWith(verbNamed("FinishWorkspace (delivered)"), "hasOpenChildren");
    expect(refusal?.textContent).toBe("finish refused: child is still open under this workspace; finish it first");
  });

  it("names a landing's open children as its one-shot merge's refusal", async () => {
    const refusal = await refuseWith(verbNamed("FinishWorkspace"), "hasOpenChildren");
    expect(refusal?.textContent).toBe("parent still has open child workspaces (child); resolve and finish all of them before a one-shot merge");
  });

  it("says a workspace being purged cannot be reopened", async () => {
    const refusal = await refuseWith(verbNamed("OpenWorkspace"), "purging");
    expect(refusal?.textContent).toBe("this workspace is being purged and cannot be reopened");
  });

  it("names the session a missing transcript belongs to", async () => {
    const refusal = await refuseWith(verbNamed("OpenWorkspace"), "transcriptMissing");
    expect(refusal?.textContent).toContain("vs-1");
  });

  it("lists the paths a missing transcript was searched for in", async () => {
    const refusal = await refuseWith(verbNamed("OpenWorkspace"), "transcriptMissing");
    expect([...(refusal?.querySelectorAll("[data-searched-paths] li") ?? [])].map((li) => li.textContent)).toEqual([
      "/a",
      "/b",
    ]);
  });

  it("counts no paths in the sentence, because a count is not actionable", async () => {
    const refusal = await refuseWith(verbNamed("OpenWorkspace"), "transcriptMissing");
    expect(refusal?.textContent).not.toContain("2 searched");
  });

  it("carries the spawn failure's own detail", async () => {
    const refusal = await refuseWith(verbNamed("OpenWorkspace"), "spawnFailed");
    expect(refusal?.textContent).toContain("exec format error");
  });

  it("names the vendor as what failed to start the session", async () => {
    const refusal = await refuseWith(verbNamed("OpenWorkspace"), "vendorStartFailed");
    expect(refusal?.textContent).toContain("the vendor failed to start the session");
  });

  it("appends the shim's own detail to a vendor start failure", async () => {
    const refusal = await refuseWith(verbNamed("OpenWorkspace"), "vendorStartFailed");
    expect(refusal?.textContent).toContain("(the sdk threw before its first message)");
  });

  it("leaves no empty parenthetical when the vendor start failure has no detail", () => {
    // Arrange / Act: the arm worded directly, since the sweep's fill is never empty.
    const text = openWorkspaceRefusal({
      case: "vendorStartFailed",
      value: create(OpenWorkspaceVendorStartFailedSchema, { detail: "" }),
    } as never);
    // Assert
    expect(text).toBe("the vendor failed to start the session");
  });

  it("draws the daemon's own sentence for an unrestorable workspace", async () => {
    const refusal = await refuseWith(verbNamed("OpenWorkspace"), "worktreeUnrestorable");
    expect(refusal?.textContent).toContain(
      "the workspace's directory /w/gone is gone and its branch feature/gone no longer exists in /w; there is nothing to restore it from",
    );
  });

  it("says a revert asked of a workspace with no landed merge", async () => {
    const refusal = await refuseWith(verbNamed("OpenWorkspace"), "notMerged");
    expect(refusal?.textContent).toContain("this workspace has no landed merge to revert");
  });

  it("draws the daemon's own sentence for a revert brief that would not compose", async () => {
    const refusal = await refuseWith(verbNamed("OpenWorkspace"), "briefMissing");
    expect(refusal?.textContent).toContain(
      "the merge could not be reverted: the workspace-merge-revert brief is unreadable",
    );
  });

  it("says the shim's lock helper failed and how, naming the binary", async () => {
    const refusal = await refuseWith(verbNamed("OpenWorkspace"), "lockHolderUnavailable");
    expect(refusal?.textContent).toContain(
      "the shim's lock helper /b/shim-lock exited with code 1 before taking the lock (EACCES)",
    );
  });

  it("refuses a lock_holder_unavailable arm that carries no failure as malformed", () => {
    // Arrange / Act / Assert: the contract says the failure is always set.
    expect(() =>
      openWorkspaceRefusal({
        case: "lockHolderUnavailable",
        value: create(OpenWorkspaceLockHolderUnavailableSchema, {}),
      } as never),
    ).toThrow(MalformedView);
  });

  it.each([
    ["a spawn failure", { case: "spawnFailed", value: { osError: "spawn ENOENT" } }, "could not be spawned: spawn ENOENT"],
    ["an exit with stderr", { case: "exited", value: { code: 1, stderr: "EACCES" } }, "exited with code 1 before taking the lock (EACCES)"],
    ["an exit with no stderr", { case: "exited", value: { code: 2, stderr: "" } }, "exited with code 2 before taking the lock"],
    ["a signal", { case: "signaled", value: { signal: "SIGSEGV", stderr: "" } }, "was killed by SIGSEGV before taking the lock"],
    ["a wrong line", { case: "misanswered", value: { line: "ok" } }, 'answered "ok" instead of "locked" and was killed'],
    ["no answer", { case: "silent", value: { timeoutMs: 5000 } }, 'gave no "locked" answer within 5000 ms and was killed'],
  ])("words %s as the lock helper failing", (_name, how, want) => {
    // Arrange
    const failure = create(LockHolderFailureSchema, { binary: "/b/shim-lock", how } as never);
    // Act / Assert
    expect(lockHolderHowText(failure)).toBe(want);
  });

  it("refuses a LockHolderFailure that states no how as malformed", () => {
    // Arrange
    const failure = create(LockHolderFailureSchema, { binary: "/b/shim-lock" });
    // Act / Assert
    expect(() => lockHolderHowText(failure)).toThrow(MalformedView);
  });

  it("never words an unavailable lock helper as another owner", async () => {
    const refusal = await refuseWith(verbNamed("OpenWorkspace"), "lockHolderUnavailable");
    expect(refusal?.textContent).toContain("no other process owns this conversation");
  });

  it("says a deploy is already queued", async () => {
    const refusal = await refuseWith(verbNamed("FinishWorkspace"), "alreadyQueued");
    expect(refusal?.textContent).toContain("already in the queue");
  });

  it("names the deploy config a repository lacks", async () => {
    const refusal = await refuseWith(verbNamed("FinishWorkspace"), "noDeployConfig");
    expect(refusal?.textContent).toContain("the repository states no deploy");
  });

  it("says why a repository's deploy config is unusable", async () => {
    const refusal = await refuseWith(verbNamed("FinishWorkspace"), "deployConfigInvalid");
    expect(refusal?.textContent).toContain("is unusable");
  });

  it("says a deploy whose merge stands off the queue is requeued or discarded", async () => {
    const refusal = await refuseWith(verbNamed("FinishWorkspace"), "mergeOffQueue");
    expect(refusal?.textContent).toContain("requeue or discard it in the merge queue");
  });
});

describe("a refusal", () => {
  it("renders at the control that made the call", async () => {
    const t = target({
      finishWorkspace: () =>
        create(FinishWorkspaceResponseSchema, {
          result: { case: "error", value: { cause: { case: "blocked", value: {} } } },
        }),
    });
    const menu = drawRowMenu(t);
    document.body.replaceChildren(menu);
    await click(menu.querySelector("[data-verb='finish'][data-outcome='delivered']") as Element);
    const refusal = menu.querySelector(".refusal[data-arm]");
    expect(refusal?.getAttribute("data-arm")).toBe("blocked");
  });

  it("re-enables the control so the user can try again", async () => {
    const t = target({
      finishWorkspace: () =>
        create(FinishWorkspaceResponseSchema, {
          result: { case: "error", value: { cause: { case: "blocked", value: {} } } },
        }),
    });
    const menu = drawRowMenu(t);
    const button = menu.querySelector("[data-verb='finish'][data-outcome='delivered']") as Control;
    await click(button);
    expect(button.disabled).toBe(false);
  });

  it("replaces a previous attempt's refusal rather than stacking one", async () => {
    const t = target({
      finishWorkspace: () =>
        create(FinishWorkspaceResponseSchema, {
          result: { case: "error", value: { cause: { case: "blocked", value: {} } } },
        }),
    });
    const menu = drawRowMenu(t);
    const button = menu.querySelector("[data-verb='finish'][data-outcome='delivered']") as Element;
    await click(button);
    await click(button);
    expect(menu.querySelectorAll(".sb-refusal").length).toBe(1);
  });
});

describe("an error with no cause", () => {
  it("is a malformed view, because every refusal has been typed since landing 4", async () => {
    const t = target({
      openWorkspace: () =>
        create(OpenWorkspaceResponseSchema, { result: { case: "error", value: {} } }),
    });
    const button = createControl();
    await expect(
      runVerb(button, {
        sc: t.sc,
        rpc: "OpenWorkspace",
        call: (client) => client.openWorkspace(buildOpenWorkspaceRequest(TARGET_WS)),
        schema: OpenWorkspaceResponseSchema,
      }),
    ).rejects.toThrow(MalformedView);
  });

  it("is a malformed view for an arm no build knows", async () => {
    const t = target({
      openWorkspace: () =>
        create(OpenWorkspaceResponseSchema, {
          result: { case: "error", value: { cause: { case: "sessionDeleted", value: {} } } },
        }),
    });
    const button = createControl();
    await expect(
      runVerb(button, {
        sc: t.sc,
        rpc: "OpenWorkspace",
        call: (client) => client.openWorkspace(buildOpenWorkspaceRequest(TARGET_WS)),
        schema: OpenWorkspaceResponseSchema,
        // A site whose hook does not know the arm must refuse, never draw blank.
        refusalText: () => undefined as unknown as string,
      }),
    ).rejects.toThrow(MalformedView);
  });
});

describe("fireVerb", () => {
  it("answers true when the verb succeeded", async () => {
    const t = target({
      openWorkspace: () =>
        create(OpenWorkspaceResponseSchema, { result: { case: "success", value: {} } }),
    });
    const button = createControl();
    await expect(
      fireVerb(button, {
        sc: t.sc,
        rpc: "OpenWorkspace",
        call: (client) => client.openWorkspace(buildOpenWorkspaceRequest(TARGET_WS)),
        schema: OpenWorkspaceResponseSchema,
      }),
    ).resolves.toBe(true);
  });

  it("absorbs a malformed answer rather than letting a click's rejection escape", async () => {
    const t = target({
      openWorkspace: () =>
        create(OpenWorkspaceResponseSchema, { result: { case: "error", value: {} } }),
    });
    const button = createControl();
    await expect(
      fireVerb(button, {
        sc: t.sc,
        rpc: "OpenWorkspace",
        call: (client) => client.openWorkspace(buildOpenWorkspaceRequest(TARGET_WS)),
        schema: OpenWorkspaceResponseSchema,
      }),
    ).resolves.toBe(false);
  });
});

describe("a transport failure", () => {
  it("says the daemon could not be reached", async () => {
    const t = target({
      openWorkspace: () => {
        throw new Error("no route");
      },
    });
    const menu = drawRowMenu(t);
    await click(menu.querySelector("[data-verb='open']") as Element);
    const refusal = menu.querySelector(".refusal");
    expect(refusal?.getAttribute("data-arm")).toBe("transport");
  });
});

describe("a verb's stated context", () => {
  /** Run OpenWorkspace answered by OPEN, stating CONTEXT, and answer the record for OPERATION. */
  async function recorded(open: () => ReturnType<typeof create<typeof OpenWorkspaceResponseSchema>>, operation: string) {
    const capture = captureLogRecords();
    await runVerb(createControl(), {
      sc: target({ openWorkspace: open }).sc,
      rpc: "OpenWorkspace",
      call: (client) => client.openWorkspace(buildOpenWorkspaceRequest(TARGET_WS)),
      schema: OpenWorkspaceResponseSchema,
      refusalText: (cause) => openWorkspaceRefusal(cause as never),
      context: { repository: "repo-1", action: "pause" },
    });
    return forwardedRecord(capture, operation);
  }

  it("rides on a refusal's record", async () => {
    const record = await recorded(
      () => create(OpenWorkspaceResponseSchema, { result: { case: "error", value: { cause: { case: "unknownWorkspace", value: {} } } } }),
      "sidebar.verbs.refused",
    );
    expect(record.context).toMatchObject({ rpc: "OpenWorkspace", arm: "unknownWorkspace", repository: "repo-1", action: "pause" });
  });

  it("rides on a transport failure's record", async () => {
    const record = await recorded(() => {
      throw new Error("no route");
    }, "sidebar.verbs.failed");
    expect(record.context).toMatchObject({ rpc: "OpenWorkspace", repository: "repo-1", action: "pause" });
  });
});

describe("a successful verb", () => {
  it("draws nothing, because the roster push carries the new state", async () => {
    const t = target({
      openWorkspace: () =>
        create(OpenWorkspaceResponseSchema, { result: { case: "success", value: {} } }),
    });
    const menu = drawRowMenu(t);
    await click(menu.querySelector("[data-verb='open']") as Element);
    expect(menu.querySelector(".refusal")).toBeNull();
  });

  it("answers true, so a form can dismiss itself on the answer", async () => {
    const t = target({
      openWorkspace: () =>
        create(OpenWorkspaceResponseSchema, { result: { case: "success", value: {} } }),
    });
    const button = createControl();
    const ok = await runVerb(button, {
      sc: t.sc,
      rpc: "OpenWorkspace",
      call: (client) => client.openWorkspace(buildOpenWorkspaceRequest(TARGET_WS)),
      schema: OpenWorkspaceResponseSchema,
    });
    expect(ok).toBe(true);
  });
});

describe("the in-flight lockout", () => {
  const FINISHED = () => create(FinishWorkspaceResponseSchema, { result: { case: "success", value: { outcome: { case: "finished", value: {} } } } });
  const SELECTED = () =>
    create(SelectInEditorResponseSchema, { result: { case: "success", value: { route: { case: "relayed", value: {} } } } });

  /** Start a select of TARGET_WS at CONTROL against IMPL, answering the verb's promise. */
  function select(control: HTMLElement, impl = {}) {
    return runSelectVerb(control, {
      sc: target(impl).sc,
      rpc: "SelectInEditor",
      call: (client) => client.selectInEditor(buildSelectInEditorRequest(TARGET_WS)),
      schema: SelectInEditorResponseSchema,
    });
  }

  it("locks a harmful verb's control out while it is in flight", async () => {
    // Arrange
    const menu = drawRowMenu(target({ finishWorkspace: FINISHED }));
    const button = menu.querySelector("[data-verb='finish'][data-outcome='delivered']") as Control;

    // Act
    const settled = click(button);
    const busy = button.classList.contains("is-busy");
    await settled;

    // Assert
    expect(busy).toBe(true);
  });

  it("re-enables a harmful verb's control once it succeeds", async () => {
    const menu = drawRowMenu(target({ finishWorkspace: FINISHED }));
    const button = menu.querySelector("[data-verb='finish'][data-outcome='delivered']") as Control;
    await click(button);
    expect([button.classList.contains("is-busy"), button.disabled]).toEqual([false, false]);
  });

  it("never locks a select's control out while it is in flight", async () => {
    const control = createControl();
    const done = select(control, { selectInEditor: SELECTED });
    const busy = control.classList.contains("is-busy");
    await done;
    expect(busy).toBe(false);
  });

  it("leaves a select's control clickable once it succeeds", async () => {
    const control = createControl();
    await select(control, { selectInEditor: SELECTED });
    expect([control.classList.contains("is-busy"), control.disabled]).toEqual([false, false]);
  });

  it("draws a select's refusal beside its control", async () => {
    const host = document.createElement("div");
    const control = createControl();
    host.appendChild(control);
    await select(control, {
      selectInEditor: () =>
        create(SelectInEditorResponseSchema, {
          result: { case: "error", value: { cause: { case: "unknownWorkspace", value: {} } } },
        }),
    });
    expect(host.querySelector(".refusal")?.getAttribute("data-arm")).toBe("unknownWorkspace");
  });

  it("records a select's refusal at WARN", async () => {
    const capture = captureLogRecords();
    await select(createControl(), {
      selectInEditor: () =>
        create(SelectInEditorResponseSchema, {
          result: { case: "error", value: { cause: { case: "unknownWorkspace", value: {} } } },
        }),
    });
    const record = await forwardedRecord(capture, "sidebar.verbs.refused");
    expect([record.level.case, record.context?.rpc]).toEqual(["warn", "SelectInEditor"]);
  });
});

describe("a response with no outcome arm", () => {
  it("is a malformed view, never a quiet success", async () => {
    const t = target({
      openWorkspace: () => create(OpenWorkspaceResponseSchema, {}),
    });
    const button = createControl();
    await expect(
      runVerb(button, {
        sc: t.sc,
        rpc: "OpenWorkspace",
        call: (client) => client.openWorkspace(buildOpenWorkspaceRequest(TARGET_WS)),
        schema: OpenWorkspaceResponseSchema,
      }),
    ).rejects.toThrow(MalformedView);
  });
});

describe("the menu's own controls, clicked", () => {
  it("lands through FinishWorkspace's land arm with the row's echoed identity", async () => {
    // Arrange
    let seen: unknown = null;
    const t = target({
      finishWorkspace: (req: unknown) => {
        const asked = req as { workspace?: unknown; outcome: { case?: string } };
        seen = [asked.workspace, asked.outcome.case];
        return create(FinishWorkspaceResponseSchema, { result: { case: "success", value: { outcome: { case: "queued", value: {} } } } });
      },
    });
    const menu = drawRowMenu(t);
    // Act
    await click(menu.querySelector("[data-verb='land']") as Element);
    // Assert
    expect(seen).toEqual([TARGET_WS, "land"]);
  });

  it("draws a land refusal at the land control itself", async () => {
    const t = target({
      finishWorkspace: () =>
        create(FinishWorkspaceResponseSchema, {
          result: { case: "error", value: { cause: { case: "alreadyDeploying", value: {} } } },
        }),
    });
    const menu = drawRowMenu(t);
    const button = menu.querySelector("[data-verb='land']") as HTMLElement;
    await click(button);
    expect(button.nextElementSibling?.textContent).toBe("this workspace is already deploying");
  });

  it.each(["delivered", "abandoned"] as const)("finishes as %s through FinishWorkspace with the row's echoed identity", async (outcome) => {
    // Arrange
    let seen: unknown = null;
    const t = target({
      finishWorkspace: (req: unknown) => {
        const asked = req as { workspace?: unknown; outcome: { case?: string } };
        seen = [asked.workspace, asked.outcome.case];
        return create(FinishWorkspaceResponseSchema, { result: { case: "success", value: { outcome: { case: "finished", value: {} } } } });
      },
    });
    const menu = drawRowMenu(t);
    // Act
    await click(menu.querySelector(`[data-verb='finish'][data-outcome='${outcome}']`) as Element);
    // Assert
    expect(seen).toEqual([TARGET_WS, outcome]);
  });

  it("keeps the finish choice folded until its entry is opened", () => {
    const menu = drawRowMenu(target());
    expect((menu.querySelector(".sb-confirm-finish") as HTMLElement).hidden).toBe(true);
  });

  it("folds the finish choice away again on a second click", async () => {
    const menu = drawRowMenu(target());
    const entry = (menu.querySelector("[data-verb='finish']") as HTMLElement).closest(".sb-menu-row") as HTMLElement;
    const disclosure = entry.querySelector(".sb-menu-item") as Element;
    await click(disclosure);
    await click(disclosure);
    expect((entry.querySelector(".sb-confirm-finish") as HTMLElement).hidden).toBe(true);
  });

  it("restarts from the one restart entry", async () => {
    const t = target({
      restartWorkspace: () =>
        create(RestartWorkspaceResponseSchema, { result: { case: "success", value: {} } }),
    });
    const menu = drawRowMenu(t);
    await click(menu.querySelector("[data-verb='restart']") as Element);
    expect(menu.querySelector(".refusal")).toBeNull();
  });

  it("offers no separate forced restart entry", () => {
    const menu = drawRowMenu(target());
    expect(menu.querySelector("[data-verb='restartForce']")).toBeNull();
  });

  it("draws a restart refusal at the restart control itself", async () => {
    const t = target({
      restartWorkspace: () =>
        create(RestartWorkspaceResponseSchema, {
          result: { case: "error", value: { cause: { case: "relaunchFailed", value: { detail: "the prelaunched shim died" } } } },
        }),
    });
    const menu = drawRowMenu(t);
    const button = menu.querySelector("[data-verb='restart']") as HTMLElement;
    await click(button);
    expect(button.nextElementSibling?.getAttribute("data-arm")).toBe("relaunchFailed");
  });

  it("kills through KillWorkspace with the row's echoed identity", async () => {
    let seen: unknown = null;
    const t = target({
      killWorkspace: (req: unknown) => {
        seen = (req as { workspace?: unknown }).workspace;
        return create(KillWorkspaceResponseSchema, { result: { case: "success", value: {} } });
      },
    });
    const confirm = drawKillConfirm(t);
    await click(confirm.querySelector("[data-verb='kill']") as Element);
    expect(seen).toEqual(TARGET_WS);
  });

  it("reveals the priority levels when their entry is clicked", async () => {
    const menu = drawRowMenu(target());
    const submenu = (menu.querySelector("[data-verb='priority']") as HTMLElement)
      .parentElement as HTMLElement;
    await click(submenu.previousElementSibling as Element);
    expect(submenu.hidden).toBe(false);
  });

  it.each(["p05", "p1", "p2", "p3"] as const)(
    "sends the %s level from its own choice button",
    async (choice) => {
      let level: unknown = null;
      const t = target({
        setWorkspacePriority: (req: unknown) => {
          level = (req as { priority?: { level: { case?: string } } }).priority?.level.case;
          return create(SetWorkspacePriorityResponseSchema, {
            result: { case: "success", value: {} },
          });
        },
      });
      const menu = drawRowMenu(t);
      const entry = [...menu.querySelectorAll<Control>("[data-verb='priority']")].find(
        (el) => el.getAttribute("value") === choice,
      ) as HTMLElement;
      await click(entry);
      expect(level).toBe(choice);
    },
  );

  it("clears the priority by omitting the field from the Clear choice", async () => {
    let priority: unknown = "unset-was-not-read";
    const t = target({
      setWorkspacePriority: (req: unknown) => {
        priority = (req as { priority?: unknown }).priority;
        return create(SetWorkspacePriorityResponseSchema, {
          result: { case: "success", value: {} },
        });
      },
    });
    const menu = drawRowMenu(t);
    const entry = [...menu.querySelectorAll<Control>("[data-verb='priority']")].find(
      (el) => el.getAttribute("value") === "clear",
    ) as HTMLElement;
    await click(entry);
    expect(priority).toBeUndefined();
  });
});

describe("a repository's lead refused out of the open workspaces", () => {
  const LEAD = { case: "repositoryLead", value: {} } as never;
  it.each([
    ["finish", () => finishWorkspaceRefusal(LEAD, "delivered")],
    ["hide", () => setWorkspaceBackloggedRefusal(LEAD)],
  ])("words the %s refusal", (gesture, word) => {
    expect(word()).toBe(
      `${gesture} refused: this is the repository's lead, which always stays open; fold the repository to put it away`,
    );
  });
});

describe("an arm no wording table knows", () => {
  /** Each per-endpoint wording function, with an arm none of them declares. */
  const WORDINGS: ReadonlyArray<readonly [string, (cause: never) => string]> = [
    ["OpenWorkspaceError.cause", openWorkspaceRefusal],
    ["FinishWorkspaceError.cause", (cause: never) => finishWorkspaceRefusal(cause, "delivered")],
  ];

  it.each(WORDINGS)("refuses %s rather than inventing a sentence", (path, word) => {
    expect(() => word({ case: "aFutureArm", value: {} } as never)).toThrow(
      new MalformedView(path, "arm 'aFutureArm' is not one this build can draw"),
    );
  });
});

describe("the cause behind a refusal", () => {
  it("is a malformed view when the error message itself is absent", () => {
    // Arrange / Act / Assert: the `?? {}` side — nothing to require a case of.
    expect(() => refusalCause("OpenWorkspace", undefined)).toThrow(MalformedView);
  });
});

describe("the facts drawn under a refusal sentence", () => {
  it("draws no list for an arm that carries no paths", () => {
    expect(refusalDetail({ case: "spawnFailed", value: { detail: "x" } })).toBeNull();
  });

  it("draws no list when the search-paths field was never set", () => {
    expect(refusalDetail({ case: "transcriptMissing", value: {} })).toBeNull();
  });

  it("draws no empty list when the daemon searched nowhere", () => {
    expect(
      refusalDetail({ case: "transcriptMissing", value: { searchedPaths: [] } }),
    ).toBeNull();
  });
});

describe("the open control, refused", () => {
  it("draws OpenWorkspace's own sentence at the open control itself", async () => {
    const t = target({
      openWorkspace: () =>
        create(OpenWorkspaceResponseSchema, {
          result: { case: "error", value: { cause: { case: "sessionDeleted", value: {} } } },
        }),
    });
    const menu = drawRowMenu(t);
    const button = menu.querySelector("[data-verb='open']") as HTMLElement;
    await click(button);
    expect(button.nextElementSibling?.textContent).toBe(
      "this workspace's session has been deleted",
    );
  });
});

describe("restartWorkspaceRefusal", () => {
  it("says a failed relaunch failed, with the daemon's detail", () => {
    expect(
      restartWorkspaceRefusal({ case: "relaunchFailed", value: { detail: "the prelaunched shim died" } } as never),
    ).toBe("the restart failed: the prelaunched shim died");
  });
});

describe("a chat thread's verbs", () => {
  const thread = () => ({ ...target(), kind: "thread" as const });

  it.each([
    ["open", "Restore"],
    ["finish", "Archive"],
    ["kill", "Kill"],
  ] as const)("calls %s %s", (verb, label) => {
    expect(verbLabel(verb, "thread")).toBe(label);
  });

  it("keeps the workspace names on a workspace row", () => {
    expect((["open", "finish", "land"] as const).map((v) => verbLabel(v, "workspace"))).toEqual(["Open", "Finish", "Land"]);
  });

  it.each([
    [false, ["finish", "finish"]],
    [true, ["open"]],
  ])("offers archived=%s its one standing verb", (archived, verbs) => {
    const menu = drawThreadMenu(thread(), archived);
    expect([[...menu.querySelectorAll("[data-verb]")].map((el) => el.getAttribute("data-verb")), menu.hidden]).toEqual([verbs, true]);
  });

  it("asks how an archived thread ended", () => {
    const t = thread();
    const note = drawFinishChoice(t.sc, t.workspace, t.kind).querySelector(".sb-confirm-note")?.textContent;
    expect(note).toBe("Archive the thread? Was it delivered or abandoned?");
  });
});
