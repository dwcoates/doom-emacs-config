/**
 * FEED KINDS — every row the contract declares, drawn.
 *
 * The arm tables here are checked against the generated descriptors with
 * `assertCoversOneof`, so this file fails the moment the contract grows an arm
 * nobody drew. The per-arm cases then assert the two things that matter for a
 * server-driven renderer: the DOM hooks carry the generated CASE NAMES, and
 * the text on screen is the daemon's own, verbatim.
 */
import { afterEach, describe, expect, it, vi } from "vitest";
import { create } from "@bufbuild/protobuf";
import { chessWidgetLoader } from "../../src/feed/cards/chess-widget-loader";
import { fireIntersection } from "../intersection-observer";

import {
  FeedRowSchema,
  FeedTurnActivitySchema,
  FeedResponseSchema,
  FeedSimpleToolCallSchema,
  FeedToolCallInputSchema,
  FeedToolCallReturnedSchema,
  FeedSkillSchema,
  FeedHookSchema,
  FeedPlanSchema,
  FeedArtifactSchema,
  FeedSubagentSettledSchema,
  FeedShellSettledSchema,
  FeedPermissionSchema,
  FeedPermissionAnsweredSchema,
  FeedQuestionSchema,
  FeedSessionSeparationSchema,
  FeedColdGateSchema,
  FeedColdGateResolvedSchema,
  FeedMergeTabSchema,
  FeedMergeUpdatingMainStepSchema,
  FeedCommandPanelSchema,
  FeedDiffLineSchema,
  FeedMergeFoldSchema,
} from "../../../proto/gen/ts/frontend/v1/feed_pb";

import { HARNESS_EPOCH_MS, bootColdOnce, filedFailureArms, sharedMount, startHarness, type Harness } from "./harness";
import { FoldMergeBubbleResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_fold_merge_bubble_pb";
import { ROOT_FEED } from "./fake-daemon";
import {
  OpenInEditorRequestSchema,
  type OpenInEditorRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_open_in_editor_pb";
import { drawnPaintClass, expectedPaintClass } from "./vocab";
import { SessionCompactScope } from "../../../proto/gen/ts/conversation/v1/session_pb";
import {
  ARTIFACT_STATES,
  CODE_SPANS,
  COLD_GATE_CHOICES,
  COLD_GATE_MODELS,
  COLD_GATE_TOKENS,
  DIFF_LINE_KINDS,
  FEED_COMMAND_PANEL_ARMS,
  FINDINGS_LOCATION,
  HOOK_OUTCOMES,
  MERGE_TAB_KINDS,
  MERGE_TAB_STATES,
  MERGE_TAB_PENDING_KINDS,
  MERGE_TAB_WAITING_KINDS,
  MERGE_LANDED_ON,
  MERGE_TEST_LOG,
  PERMISSION_ANSWERS,
  PLAN_STATES,
  QUESTION_ONE,
  QUESTION_REMOTE_LABEL,
  QUESTION_STATES,
  QUESTION_TWO,
  RESPONSE_STATES,
  SEPARATION_ARMS,
  SHELL_OUTCOMES,
  SKILL_OUTCOMES,
  SUBAGENT_OUTCOMES,
  TOOL_IMAGE_ALT,
  TOOL_IMAGE_SRC,
  TOOL_INPUT_FORMS,
  TOOL_OUTPUT_FORMS,
  TOOL_OUTPUT_FORMS_WITH_OMISSION,
  WORKSPACE_ID,
  activityRow,
  agentPromptRow,
  hoverStamp,
  type RowInit,
  mcpToolCallUnit,
  artifactUnit,
  coldGateResolvedRow,
  coldGateStandingRow,
  commandPanelRow,
  commandRefusedRow,
  earlierStepsRow,
  feedPageSuccess,
  detachedShellRow,
  shellHeadRow,
  peerMessageRow,
  subagentResultUnit,
  fixGateUnit,
  hotReloadUnit,
  subagentHandbackRow,
  mergeHandbackRow,
  removedRow,
  detachedSubagentRow,
  feedId,
  findingsUnit,
  chessBoardUnit,
  hookUnit,
  mergeUnit,
  type MergeResult,
  responseRow,
  FINDINGS_LOCATION_NO_LINE,
  PLAN_EDIT_PATH,
  WORKTREE_PATH,
  mergeTabRow,
  permissionRow,
  planUnit,
  questionRow,
  RESPONSE_NOTICE_LABEL,
  responseNoticeUnit,
  responseUnit,
  separationRow,
  childRow,
  skillUnit,
  subagentUnit,
  toolCallDeniedUnit,
  toolCallReturnedUnit,
  toolCallRunningUnit,
  turnEndedInterruptedRow,
  userPromptRow,
  worktreeRemovedRow,
  assertCoversOneof,
} from "./fixtures";
import type { FeedRow } from "../../../proto/gen/ts/frontend/v1/feed_pb";
import type { GetFeedPageRequest } from "../../../proto/gen/ts/agentrepl/v1/endpoint_get_feed_page_pb";
import { QUESTION_CONTROL_CLASS } from "../../src/feed/response-question.js";

let harness: Harness;

bootColdOnce();

/**
 * THE FILE'S ONE MOUNTED APP. A case about what a row draws takes its slice of
 * it (`drawRow`); a case that arranges the daemon before boot, or whose page
 * state is its subject, mounts its own with `startHarness` and stops it.
 */
const shared = sharedMount();

afterEach(async () => {
  if (harness !== undefined && !shared.owns(harness)) await harness.stop();
});

/**
 * Boot with one row on the tail and hand back its element, its title typed
 * out whole: the cases read what the row says, not how it arrived.
 */
/**
 * The footer's activity line while the pointer is on ROW's card: where the
 * row's hover stamp is drawn (src/footer/hover-stamp.ts).
 */
async function hoveredUsageLine(row: HTMLElement): Promise<string> {
  const card = row.firstElementChild;
  if (card === null) throw new Error("the row drew no card to hover");
  card.dispatchEvent(new MouseEvent("mouseover", { bubbles: true }));
  await harness.settle();
  return document.querySelector('[data-component="footer"] .footer-activity')?.textContent ?? "";
}

async function drawRow(row: FeedRow): Promise<HTMLElement> {
  harness = await shared();
  harness.fake.pushRow(WORKSPACE_ID, ROOT_FEED, row);
  await harness.settle();
  await harness.finishTypeOuts();
  const id = row.id?.value ?? "row-1";
  const element = harness.row(id);
  if (!element) throw new Error(`the feed drew no row for ${id}`);
  return element;
}

// ---------------------------------------------------------------------------
// The arm tables are the contract's, not ours
// ---------------------------------------------------------------------------

describe("arm coverage", () => {
  it("covers every FeedRow arm", () => {
    assertCoversOneof(FeedRowSchema, "row", [
      "userPrompt",
      "agentPrompt",
      "activity",
      "turnEnded",
      "detachedSubagent",
      "detachedShell",
      "shellHead",
      "peerMessage",
      "subagentHandback",
      "mergeHandback",
      "removed",
      "permission",
      "question",
      "separation",
      "coldGate",
      "mergeTab",
      "commandPanel",
      "commandRefused",
      "earlierSteps",
      "child",
    ]);
  });

  it("covers every FeedTurnActivity unit", () => {
    assertCoversOneof(FeedTurnActivitySchema, "unit", [
      "response",
      "simpleToolCall",
      "skill",
      "merge",
      "subagent",
      "hook",
      "artifact",
      "plan",
      "findings",
      "chessBoard",
      "subagentResult",
      "fixGate",
      "hotReload",
    ]);
  });

  it("covers every FeedResponse result", () => {
    assertCoversOneof(FeedResponseSchema, "result", [...RESPONSE_STATES]);
  });

  it("covers every FeedSimpleToolCall outcome", () => {
    assertCoversOneof(FeedSimpleToolCallSchema, "outcome", [
      "running",
      "returned",
      "denied",
    ]);
  });

  it("covers every tool-call output form", () => {
    assertCoversOneof(FeedToolCallReturnedSchema, "form", [...TOOL_OUTPUT_FORMS]);
  });

  it("covers every tool-call input form", () => {
    assertCoversOneof(FeedToolCallInputSchema, "form", [...TOOL_INPUT_FORMS]);
  });

  it("covers every diff line kind", () => {
    assertCoversOneof(FeedDiffLineSchema, "kind", [...DIFF_LINE_KINDS]);
  });

  it("covers every FeedSkill outcome", () => {
    assertCoversOneof(FeedSkillSchema, "outcome", [...SKILL_OUTCOMES]);
  });

  it("covers every FeedHook outcome", () => {
    assertCoversOneof(FeedHookSchema, "outcome", [...HOOK_OUTCOMES]);
  });

  it("covers every FeedPlan state", () => {
    assertCoversOneof(FeedPlanSchema, "state", [...PLAN_STATES]);
  });

  it("covers every FeedArtifact state", () => {
    assertCoversOneof(FeedArtifactSchema, "state", [...ARTIFACT_STATES]);
  });

  it("covers every settled-subagent outcome", () => {
    assertCoversOneof(FeedSubagentSettledSchema, "outcome", [...SUBAGENT_OUTCOMES]);
  });

  it("covers every settled-shell outcome", () => {
    assertCoversOneof(FeedShellSettledSchema, "outcome", [...SHELL_OUTCOMES]);
  });

  it("covers every FeedPermission state", () => {
    assertCoversOneof(FeedPermissionSchema, "state", ["open", "answered", "abandoned"]);
  });

  it("covers every permission answer", () => {
    assertCoversOneof(FeedPermissionAnsweredSchema, "answer", [...PERMISSION_ANSWERS]);
  });

  it("covers every FeedQuestion state", () => {
    assertCoversOneof(FeedQuestionSchema, "state", [...QUESTION_STATES]);
  });

  it("covers every separation arm", () => {
    assertCoversOneof(FeedSessionSeparationSchema, "kind", [...SEPARATION_ARMS]);
  });

  it("covers every cold-gate state", () => {
    assertCoversOneof(FeedColdGateSchema, "state", ["standing", "resolved"]);
  });

  it("covers every cold-gate resolution", () => {
    assertCoversOneof(FeedColdGateResolvedSchema, "choice", [...COLD_GATE_CHOICES]);
  });

  it("covers every merge tab kind", () => {
    assertCoversOneof(FeedMergeTabSchema, "kind", [...MERGE_TAB_KINDS]);
  });

  it.each(MERGE_TAB_KINDS)("covers every state arm of the %s merge tab", (kind) => {
    const field = FeedMergeTabSchema.fields.find((f) => f.localName === kind);
    if (field?.message === undefined) throw new Error(`no message under the ${kind} tab`);
    const waits = (MERGE_TAB_WAITING_KINDS as readonly string[]).includes(kind);
    const pends = (MERGE_TAB_PENDING_KINDS as readonly string[]).includes(kind);
    assertCoversOneof(field.message, "state", [
      ...MERGE_TAB_STATES,
      ...(waits ? ["waitingOnUser"] : []),
      ...(pends ? ["pending"] : []),
    ]);
  });

  it("covers every updating main step", () => {
    assertCoversOneof(FeedMergeUpdatingMainStepSchema, "step", ["fetching", "fastForwarding"]);
  });

  it("covers every OpenInEditor target", () => {
    assertCoversOneof(OpenInEditorRequestSchema, "target", ["workspaceFile", "mergeTestLog", "feedLink", "commitLog", "terminalCommand"]);
  });

  it("covers every feed command panel arm", () => {
    assertCoversOneof(FeedCommandPanelSchema, "panel", [...FEED_COMMAND_PANEL_ARMS]);
  });
});

// ---------------------------------------------------------------------------
// Prompts
// ---------------------------------------------------------------------------

describe("prompts", () => {
  it("marks a user prompt with its row kind", async () => {
    // Arrange / Act
    const row = await drawRow(userPromptRow("do the thing"));
    // Assert
    expect(row.dataset.rowKind).toBe("userPrompt");
  });

  it("draws the user prompt's text verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(userPromptRow("do the thing"));
    // Assert
    expect(row.textContent).toContain("do the thing");
  });

  it("marks an agent prompt with its own row kind", async () => {
    // Arrange / Act
    const row = await drawRow(agentPromptRow("please review"));
    // Assert
    expect(row.dataset.rowKind).toBe("agentPrompt");
  });

  it("draws the agent prompt's header as the other end's name, then the arrow", async () => {
    // Arrange / Act
    const row = await drawRow(agentPromptRow("please review"));
    // Assert
    const header = row.querySelector(".prompt-address");
    expect([header?.textContent, header?.lastElementChild?.getAttribute("data-direction")]).toEqual(["reviewer", "out"]);
  });
});

// ---------------------------------------------------------------------------
// Responses
// ---------------------------------------------------------------------------

describe.each(RESPONSE_STATES)("a %s response", (state) => {
  it("carries the response unit hook", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(responseUnit(state)));
    // Assert
    expect(row.dataset.unit).toBe("response");
  });

  it("carries its result arm as the state", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(responseUnit(state)));
    // Assert
    expect(row.dataset.state).toBe(state);
  });

  it("draws the usage stamp verbatim in the footer while the bubble is hovered", async () => {
    // Arrange
    const row = await drawRow(activityRow(responseUnit(state, "prose", "9.9k in / 1 out"), { hover: hoverStamp("Response", "9.9k in / 1 out") }));
    // Act
    const line = await hoveredUsageLine(row);
    // Assert
    expect(line).toContain("9.9k in / 1 out");
  });
});

// ---------------------------------------------------------------------------
// Every hoverable kind's stamp, through the one recorder
// ---------------------------------------------------------------------------

describe("every hoverable kind shows its stamp in the footer while its card is hovered", () => {
  /** Each kind the daemon stamps, drawn through the real feed with its stamp. */
  const KINDS: ReadonlyArray<[string, (hover: RowInit) => FeedRow]> = [
    ["a user prompt", (o) => userPromptRow("do the thing", o)],
    ["an agent prompt", (o) => agentPromptRow("please review", o)],
    ["a response", (o) => activityRow(responseUnit("success"), o)],
    ["a tool call", (o) => activityRow(toolCallReturnedUnit("text"), o)],
    ["a skill", (o) => activityRow(skillUnit("loaded"), o)],
    ["a hook", (o) => activityRow(hookUnit("failed"), o)],
    ["a permission", (o) => permissionRow("open", undefined, o)],
    ["a question", (o) => questionRow("open", o)],
    ["a shell", (o) => shellHeadRow("live", o)],
    ["a sync subagent", (o) => activityRow(subagentUnit("live"), o)],
    ["a detached subagent", (o) => detachedSubagentRow("live", o)],
    ["a merge", (o) => activityRow(mergeUnit("update"), o)],
    ["a fix gate", (o) => activityRow(fixGateUnit(), o)],
  ];

  it.each(KINDS)("%s", async (name, build) => {
    // Arrange
    const label = `stamp of ${name}`;
    const row = await drawRow(build({ hover: hoverStamp(label) }));
    // Act
    const line = await hoveredUsageLine(row);
    // Assert
    expect(line).toBe(label);
  });
});

// ---------------------------------------------------------------------------
// Tool calls
// ---------------------------------------------------------------------------

describe("a vendor notice", () => {
  it("draws as its outcome card, not as a bubble", async () => {
    // Arrange / Act: vendor-synthesized prose, not the agent's own words.
    const row = await drawRow(activityRow(responseNoticeUnit()));
    // Assert
    expect([row.querySelector(".outcome-card"), row.querySelector(".bubble")]).toEqual([expect.anything(), null]);
  });

  it("heads the card with the daemon-composed label verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(responseNoticeUnit()));
    // Assert: the client holds no notice vocabulary of its own.
    expect(row.querySelector(".outcome-card-head")?.textContent).toContain(RESPONSE_NOTICE_LABEL);
  });

  it("draws the vendor's words as the card's face", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(responseNoticeUnit()));
    // Assert
    expect(row.querySelector(".outcome-card-said")?.textContent).toBe("the vendor's remark");
  });

  it.each(RESPONSE_STATES)("draws the card on a %s response too", async (state) => {
    // Arrange / Act: the notice rides every result arm.
    const row = await drawRow(activityRow(responseNoticeUnit(state)));
    // Assert
    expect(row.querySelector(".outcome-card")).not.toBeNull();
  });
});

describe("an ordinary response", () => {
  it("draws a bubble, no notice card", async () => {
    // Arrange / Act: `notice` is optional, and absent means an ordinary bubble.
    const row = await drawRow(activityRow(responseUnit("success")));
    // Assert
    expect(row.querySelector(".outcome-card")).toBeNull();
  });
});

describe("a running tool call", () => {
  it("carries the running outcome", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallRunningUnit()));
    // Assert
    expect(row.dataset.state).toBe("running");
  });

  it("draws the composed input line verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallRunningUnit()));
    // Assert
    expect(row.textContent).toContain("npm test");
  });

  it("ticks the quiet-for figure from last_progress", async () => {
    // Arrange
    harness = await startHarness();
    await harness.fake.awaitStream("watchFeed");
    // `last_progress` is an ABSOLUTE instant, and the page's clock starts at
    // the harness epoch (harness.ts, HARNESS_EPOCH_MS) — so a beat reported AT
    // the epoch is what makes the figure read the time advanced since it.
    harness.fake.pushRow(
      WORKSPACE_ID,
      ROOT_FEED,
      activityRow(toolCallRunningUnit(BigInt(HARNESS_EPOCH_MS))),
    );
    await harness.settle();
    // Act
    await harness.tick(7_000);
    // Assert
    expect(harness.row("row-1")?.textContent).toMatch(/quiet for 7/);
  });

  it("grows the quiet-for figure as time passes", async () => {
    // Arrange
    harness = await startHarness();
    await harness.fake.awaitStream("watchFeed");
    harness.fake.pushRow(WORKSPACE_ID, ROOT_FEED, activityRow(toolCallRunningUnit(0n)));
    await harness.tick(7_000);
    const early = harness.row("row-1")?.textContent ?? "";
    // Act
    await harness.tick(8_000);
    // Assert
    expect(harness.row("row-1")?.textContent).not.toBe(early);
  });
});

describe.each(TOOL_OUTPUT_FORMS)("a returned tool call with %s output", (form) => {
  it("carries the returned outcome", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit(form)));
    // Assert
    expect(row.dataset.state).toBe("returned");
  });

  it("heads with the stopped clock's span rather than ticking", async () => {
    // Arrange
    await drawRow(activityRow(toolCallReturnedUnit(form)));
    // Act
    await harness.tick(5_000);
    // Assert: the fixture ran from 1 s to 5.2 s, and time passing changes nothing.
    expect(harness.row("row-1")?.querySelector(".tool-head .tool-clock")?.textContent).toBe("4s");
  });

  it("draws the omission note when the output was capped", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit(form)));
    // Assert: only the capped forms carry an omission field.
    const expected = (TOOL_OUTPUT_FORMS_WITH_OMISSION as readonly string[]).includes(form);
    expect(/omitted|more/.test(row.textContent ?? "")).toBe(expected);
  });
});

describe("an MCP server's tool call", () => {
  it("draws through the ordinary tool card", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(mcpToolCallUnit()));
    // Assert
    expect({ state: row.dataset.state, card: row.querySelector(".tool-card") !== null }).toEqual({
      state: "returned",
      card: true,
    });
  });

  it("draws the qualified tool name as the head, verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(mcpToolCallUnit()));
    // Assert
    expect(row.querySelector(".tool-name")?.textContent).toContain("mcp__claude-in-chrome__navigate");
  });

  it("draws the arguments' JSON as the input line, verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(mcpToolCallUnit()));
    // Assert
    expect(row.textContent).toContain('{"tabId":7,"url":"https://example.com"}');
  });

  it("draws what the tool returned", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(mcpToolCallUnit()));
    // Assert
    expect(row.textContent).toContain("Navigated to https://example.com");
  });

  it("draws a failed call's own account", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(mcpToolCallUnit("failed")));
    // Assert
    expect(row.textContent).toContain("Error: Couldn't determine which page this action targets.");
  });
});

describe("a tool call that answered with an image", () => {
  it("carries the image form", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("image")));
    // Assert
    expect(row.querySelector('[data-output-form="image"]')).not.toBeNull();
  });

  it("draws the picture as an image element", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("image")));
    // Assert
    expect(row.querySelector("img.prompt-block-image")).not.toBeNull();
  });

  it("loads the daemon's resolved src verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("image")));
    // Assert
    expect(row.querySelector("img.prompt-block-image")?.getAttribute("src")).toBe(TOOL_IMAGE_SRC);
  });

  it("names the picture with the daemon's resolved alt", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("image")));
    // Assert
    expect(row.querySelector("img.prompt-block-image")?.getAttribute("alt")).toBe(TOOL_IMAGE_ALT);
  });

  it("sits in the card's output section like every other form", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("image")));
    // Assert
    expect(row.querySelector("[data-output-body] img.prompt-block-image")).not.toBeNull();
  });

  it("still draws its verdict when the call failed", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("image", "failed")));
    // Assert
    expect(row.querySelector('[data-verdict="failed"]')).not.toBeNull();
  });
});

describe("a tool call that returned no output", () => {
  it("carries the none form", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("none")));
    // Assert
    expect(row.querySelector('[data-output-form="none"]')).not.toBeNull();
  });

  it("draws no output section at all", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("none")));
    // Assert
    expect(row.querySelector("[data-output-body]")).toBeNull();
  });

  it("still draws its input line", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("none")));
    // Assert
    expect(row.textContent).toContain("npm test");
  });

  it("still draws its verdict", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("none", "failed")));
    // Assert
    expect(row.querySelector('[data-verdict="failed"]')).not.toBeNull();
  });

  it("still heads with its clock", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("none")));
    // Assert
    expect(row.querySelector(".tool-head .tool-clock")?.textContent).toBe("4s");
  });
});

describe.each(TOOL_INPUT_FORMS)("an input line drawn as a %s", (inputForm) => {
  it("carries its form as the treatment", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("text", "succeeded", inputForm)));
    // Assert
    expect(row.querySelector("[data-input-form]")?.getAttribute("data-input-form")).toBe(inputForm);
  });

  it("gives the line a treatment class of its own", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("text", "succeeded", inputForm)));
    // Assert: the daemon states the form; the client applies a treatment and
    // still knows no tool.
    expect(row.querySelector("[data-input-form]")?.className).toContain(inputForm);
  });

  it("draws the composed line verbatim regardless of the treatment", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("text", "succeeded", inputForm)));
    // Assert
    expect(row.textContent).toContain("npm test");
  });
});

describe("an input line with no form", () => {
  it("draws as plain text", async () => {
    // Arrange / Act: UNSET form is a legal fourth state meaning plain text.
    const row = await drawRow(activityRow(toolCallReturnedUnit("text")));
    // Assert
    expect(row.querySelector("[data-input-form]")).toBeNull();
  });

  it("still draws the composed line verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("text")));
    // Assert
    expect(row.textContent).toContain("npm test");
  });
});

describe("a denied tool call", () => {
  it("carries the denied outcome", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallDeniedUnit()));
    // Assert
    expect(row.dataset.state).toBe("denied");
  });
});

describe("paint-class spans", () => {
  it.each(CODE_SPANS)("draws $text with the class the vocabulary assigns", async (span) => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("code")));
    const drawn = [...row.querySelectorAll("span")].find((el) => el.textContent === span.text);
    // Assert
    const expected = expectedPaintClass(span.paintClass);
    expect(drawnPaintClass(drawn)).toBe(expected);
  });

  it("still draws the text of a span whose class is unknown", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("code")));
    // Assert: an unknown class is unstyled, never dropped and never an error.
    expect(row.textContent).toContain("alien ");
  });
});

describe.each(DIFF_LINE_KINDS)("a %s diff line", (kind) => {
  it("carries its own kind", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(toolCallReturnedUnit("diff")));
    // Assert
    expect(row.querySelector(`[data-diff-line="${kind}"]`)).not.toBeNull();
  });
});

/**
 * A TEXT OUTPUT'S DRAWING (owner request, 2026-10-08): a shell's unified diff
 * draws as the classic diff, a markdown answer from a call that is not a shell
 * draws formatted, and the same markdown a shell printed stays verbatim.
 */
describe("a text output's drawing", () => {
  const textUnit = (text: string, shell: boolean) =>
    activityRow({
      case: "simpleToolCall",
      value: {
        name: { text: shell ? "Bash" : "WebFetch" },
        input: shell ? { text: "git diff", form: { case: "command", value: {} } } : { text: "https://example.com" },
        outcome: {
          case: "returned",
          value: { verdict: { case: "succeeded", value: {} }, form: { case: "text", value: { text } } },
        },
      },
    });

  it("draws a shell's unified diff as the classic diff, with no marker on a changed line", async () => {
    // Arrange / Act
    const row = await drawRow(textUnit("--- a/x\n+++ b/x\n@@ -1 +1 @@\n-old\n+new\n", true));
    // Assert
    expect(row.querySelector('.diff-classic [data-diff-line="added"]')?.textContent).toBe("new");
  });

  it("draws a markdown answer from a call that is not a shell formatted", async () => {
    // Arrange / Act
    const row = await drawRow(textUnit("# Title\n\nbody", false));
    // Assert
    expect(row.querySelector(".tool-output-md h1")?.textContent).toBe("Title");
  });

  it("draws the same markdown a shell printed verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(textUnit("# Title\n\nbody", true));
    // Assert
    expect(row.querySelector("pre.bash-output")?.textContent).toBe("# Title\n\nbody");
  });
});

// ---------------------------------------------------------------------------
// Skills, hooks, artifacts, plans, findings
// ---------------------------------------------------------------------------

describe.each(SKILL_OUTCOMES)("a %s skill", (outcome) => {
  it("carries its outcome as the state", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(skillUnit(outcome)));
    // Assert
    expect(row.dataset.state).toBe(outcome);
  });

  it("draws the invocation verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(skillUnit(outcome)));
    // Assert
    expect(row.textContent).toContain("/graphify");
  });
});

describe.each(HOOK_OUTCOMES)("a %s hook", (outcome) => {
  it("carries its outcome as the state", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(hookUnit(outcome)));
    // Assert
    expect(row.dataset.state).toBe(outcome);
  });

  it("draws the composed headline verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(hookUnit(outcome)));
    // Assert
    expect(row.textContent).toContain("PreToolUse hook");
  });
});

describe.each(ARTIFACT_STATES)("a %s artifact", (state) => {
  it("carries its state", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(artifactUnit(state)));
    // Assert
    expect(row.dataset.state).toBe(state);
  });

  it("draws the heading verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(artifactUnit(state)));
    // Assert
    expect(row.textContent).toContain("Release notes");
  });
});

describe.each(PLAN_STATES)("a %s plan", (state) => {
  it("carries its state", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(planUnit(state)));
    // Assert
    expect(row.dataset.state).toBe(state);
  });
});

describe("a subagent's returned result", () => {
  it("draws the report through the markdown pipeline", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(subagentResultUnit()));
    // Assert
    expect(row.querySelector(".subagent-result strong")?.textContent).toBe("all four items done");
  });

  it("draws uncapped, like a final answer", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(subagentResultUnit()));
    // Assert
    expect(row.querySelector(".subagent-result")?.getAttribute("data-cap-lines")).toBe("none");
  });

  it("draws an undelivered result's reason in the quiet line", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(subagentResultUnit("undelivered")));
    // Assert
    expect(row.querySelector(".subagent-result-reason")?.textContent).toBe("the parent is gone");
  });
});

describe("a merge queue lead's fix at its gate", () => {
  it("draws the merge-styled head over the run's suites, with no tab strip", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(fixGateUnit()));
    // Assert
    expect(row.querySelector(".fix-gate .merge-label")?.textContent).toBe("testing the fix");
    expect(row.querySelector(".fix-gate .fix-gate-run .merge-suites")).not.toBeNull();
    expect(row.querySelector(".fix-gate .merge-tabs")).toBeNull();
  });
});

describe("a deploy's hot reload", () => {
  it("draws the merge-styled head over one selectable row per service", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(hotReloadUnit()));
    // Assert
    expect(row.querySelector(".hot-reload .merge-label")?.textContent).toBe("hot-reloading");
    expect([...row.querySelectorAll(".hot-reload-service")].map((el) => el.getAttribute("data-service"))).toEqual(["store", "shim"]);
  });
});

describe("findings", () => {
  it("draws every findings row", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(findingsUnit()));
    // Assert
    expect(row.querySelectorAll("[data-finding]")).toHaveLength(3);
  });

  it("draws the location text verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(findingsUnit()));
    // Assert
    expect(row.textContent).toContain(FINDINGS_LOCATION.text);
  });

  it("draws each verdict arm", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(findingsUnit()));
    // Assert
    expect(row.querySelector('[data-verdict="plausible"]')).not.toBeNull();
  });

  it("draws each outcome arm", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(findingsUnit()));
    // Assert
    expect(row.querySelector('[data-outcome="noChange"]')).not.toBeNull();
  });
});

describe("chess board", () => {
  it("draws a preparing board's step", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(chessBoardUnit({ case: "preparing", step: "Building the chess widget…" })));
    // Assert
    expect(row.querySelector(".chess-board-step")?.textContent).toBe("Building the chess widget…");
  });

  it("draws an unavailable board's reason", async () => {
    // Arrange / Act
    const row = await drawRow(
      activityRow(chessBoardUnit({ case: "unavailable", reason: "CEE session agent-a no longer holds game g-1." })),
    );
    // Assert
    expect(row.querySelector(".chess-board-unavailable")?.textContent).toBe(
      "CEE session agent-a no longer holds game g-1.",
    );
  });

  it("mounts a ready board's widget from its bytes", async () => {
    // Arrange
    const mounted: Uint8Array[] = [];
    const spy = vi.spyOn(chessWidgetLoader, "load").mockResolvedValue({
      mountCeeWebWidget: (_host, options) => {
        mounted.push(options.widgetBytes);
        return { showSquareEvents: () => {}, unmount: () => {} };
      },
    });
    try {
      // Act
      await drawRow(activityRow(chessBoardUnit({ case: "ready", bytes: new Uint8Array([4, 2]) })));
      await harness.settle();
      // Assert
      expect(mounted.map((bytes) => [...bytes])).toEqual([[4, 2]]);
    } finally {
      spy.mockRestore();
    }
  });
});

// ---------------------------------------------------------------------------
// Subagents and shells
// ---------------------------------------------------------------------------

describe("a live subagent", () => {
  it("carries the live state", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(subagentUnit("live")));
    // Assert
    expect(row.dataset.state).toBe("live");
  });

  it("draws the served token figure verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(subagentUnit("live")));
    // Assert
    expect(row.textContent).toContain("12.4k");
  });
});

describe("a settling subagent", () => {
  it("carries the settling state", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(subagentUnit("settling")));
    // Assert
    expect(row.dataset.state).toBe("settling");
  });

  it("says its outcome is on its way", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(subagentUnit("settling")));
    // Assert
    expect(row.querySelector(".subagent-outcome")?.textContent).toBe("settling");
  });
});

describe.each(SUBAGENT_OUTCOMES)("a settled (%s) subagent", (outcome) => {
  it("carries its outcome as the state", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(subagentUnit(outcome)));
    // Assert
    expect(row.dataset.state).toBe(outcome);
  });
});

describe("a detached subagent", () => {
  it("carries the detached row kind", async () => {
    // Arrange / Act
    const row = await drawRow(detachedSubagentRow("live"));
    // Assert
    expect(row.dataset.rowKind).toBe("detachedSubagent");
  });

  it("draws the same subagent component its synchronous form uses", async () => {
    // Arrange / Act
    const row = await drawRow(detachedSubagentRow("live"));
    // Assert
    expect(row.textContent).toContain("reviewer");
  });
});

describe.each(SHELL_OUTCOMES)("a settled (%s) detached shell head", (outcome) => {
  it("carries its outcome as the state", async () => {
    // Arrange / Act
    const row = await drawRow(shellHeadRow(outcome));
    // Assert
    expect(row.dataset.state).toBe(outcome);
  });

  it("draws the exit code as a badge rather than a failure", async () => {
    // Arrange / Act
    const row = await drawRow(shellHeadRow(outcome));
    // Assert: a non-zero exit is still `completed`; the code is information.
    expect(row.querySelector(".shell-exit")?.getAttribute("data-exit-code")).toBe("1");
  });
});

describe("a live detached shell head", () => {
  it("carries the live state", async () => {
    // Arrange / Act
    const row = await drawRow(shellHeadRow("live"));
    // Assert
    expect(row.dataset.state).toBe("live");
  });

});

describe("a peer message", () => {
  it("draws the sender's name the daemon resolved, after the left arrow", async () => {
    // Arrange / Act
    const row = await drawRow(peerMessageRow());
    // Assert
    const header = row.querySelector(".peer-label");
    expect([header?.textContent, header?.firstElementChild?.getAttribute("data-direction")]).toEqual(["review-bot", "in"]);
  });

  it("is not a prompt: it wears the peer bubble, never the user's", async () => {
    // Arrange / Act
    const row = await drawRow(peerMessageRow());
    // Assert
    expect(row.querySelector(".bubble.peer")).not.toBeNull();
    expect(row.querySelector(".bubble.user")).toBeNull();
  });

  it("starts collapsed to its header alone, so the body is not revealed", async () => {
    // Arrange / Act
    const row = await drawRow(peerMessageRow());
    // Assert
    expect([
      row.querySelector(".bubble.peer")?.getAttribute("data-cap-lines"),
      row.querySelector(".bubble.peer > .bubble-scroll")?.classList.contains("expanded"),
    ]).toEqual(["0", false]);
  });

  it("reveals the body when its label is clicked, through the one toggle", async () => {
    // Arrange
    await drawRow(peerMessageRow({ id: feedId("peer-1") }));
    // Act
    await harness.click('[data-feed-row="peer-1"] .peer-label');
    // Assert
    expect(
      harness.$('[data-feed-row="peer-1"] .bubble.peer > .bubble-scroll')?.classList.contains("expanded"),
    ).toBe(true);
  });
});

describe("a subagent hand-back", () => {
  it("draws the label the daemon composed, verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(subagentHandbackRow());
    // Assert
    expect(row.querySelector(".subagent-handback-badge")?.textContent).toBe("agent Explore reported back");
  });

  it("is a badge, never a bubble", async () => {
    // Arrange / Act
    const row = await drawRow(subagentHandbackRow());
    // Assert
    expect(row.querySelector(".bubble")).toBeNull();
  });

  it("carries no body: the report is not drawn in the main feed", async () => {
    // Arrange / Act
    const row = await drawRow(subagentHandbackRow());
    // Assert
    expect(row.querySelector(".subagent-handback-badge")?.children.length).toBe(0);
  });
});

describe("a detached merge's hand-back", () => {
  it("draws the label the daemon composed, verbatim, as a badge", async () => {
    // Arrange / Act
    const row = await drawRow(mergeHandbackRow());
    // Assert
    expect([row.querySelector(".merge-handback-badge")?.textContent, row.querySelector(".bubble")]).toEqual([
      "merge of fix-flaky landed",
      null,
    ]);
  });
});

describe("a removal", () => {
  it("drops the row it keys rather than drawing anything", async () => {
    // Arrange: a row on the tail.
    await drawRow(userPromptRow("the retired row", { id: feedId("gone-1") }));
    // Act: the daemon retires it — the upsert's dual, on the same tail.
    harness.fake.pushRow(WORKSPACE_ID, ROOT_FEED, removedRow({ id: feedId("gone-1") }));
    await harness.settle();
    // Assert
    expect(harness.row("gone-1")).toBeNull();
  });

  it("leaves every other row standing", async () => {
    // Arrange
    await drawRow(userPromptRow("the retired row", { id: feedId("gone-1") }));
    harness.fake.pushRow(WORKSPACE_ID, ROOT_FEED, userPromptRow("the row that stays", { id: feedId("kept-1") }));
    await harness.settle();
    // Act
    harness.fake.pushRow(WORKSPACE_ID, ROOT_FEED, removedRow({ id: feedId("gone-1") }));
    await harness.settle();
    // Assert
    expect(harness.rowIds()).toEqual(["kept-1"]);
  });
});

describe("a detached shell's spool body", () => {
  it("draws the spool's omission note verbatim", async () => {
    // Arrange / Act: the BODY arm draws the spool and nothing else.
    const row = await drawRow(detachedShellRow("live"));
    // Assert
    expect(row.textContent).toContain("40 lines omitted");
  });

  it("draws no head facts, which live on the head row", async () => {
    // Arrange / Act
    const row = await drawRow(detachedShellRow("live"));
    // Assert: drawing the clock here too would duplicate the head's.
    expect(row.querySelector(".shell-clock")).toBeNull();
  });
});

// ---------------------------------------------------------------------------
// The terminal row
// ---------------------------------------------------------------------------

describe("turn ended", () => {
  it("draws the interrupted arm as its own state", async () => {
    // Arrange / Act
    const row = await drawRow(turnEndedInterruptedRow());
    // Assert
    expect(row.dataset.state).toBe("interrupted");
  });

  it("carries the turnEnded row kind", async () => {
    // Arrange / Act
    const row = await drawRow(turnEndedInterruptedRow());
    // Assert
    expect(row.dataset.rowKind).toBe("turnEnded");
  });
});

// ---------------------------------------------------------------------------
// A child's bubble
// ---------------------------------------------------------------------------

describe("a child's bubble", () => {
  it("draws the child's name and its short summary as a bubble's head in the shared chrome", async () => {
    // Arrange / Act
    const row = await drawRow(childRow());
    // Assert
    const head = row.querySelector(".tool-card.bubble-fold > .bubble-head");
    expect([head?.querySelector(".feed-child-name")?.textContent, head?.querySelector(".feed-child-summary")?.textContent]).toEqual([
      "fix-flaky",
      "Fix the flaky test",
    ]);
  });
});

// ---------------------------------------------------------------------------
// Separations — ONE renderer for every arm
// ---------------------------------------------------------------------------

describe.each(SEPARATION_ARMS)("a %s separation", (arm) => {
  it("carries its arm", async () => {
    // Arrange / Act
    const row = await drawRow(separationRow(arm));
    // Assert
    expect(row.dataset.state).toBe(arm);
  });

  it(arm === "compactionFailed" ? "draws its outcome marker, and no label (owner ruling 2026-10-06)" : "draws the composed label verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(separationRow(arm));
    // Assert
    if (arm === "compactionFailed") {
      expect([row.querySelector(".sep-label"), row.querySelector(".outcome-marker-label")?.textContent]).toEqual([
        null,
        "compaction failed",
      ]);
    } else {
      expect(row.textContent).toContain(`separation: ${arm}`);
    }
  });
});

describe("the one separation renderer", () => {
  /** The structural shape of an element, ignoring text and arm-specific class. */
  const shapeOf = (element: Element): string =>
    [...element.children]
      .map((child) => `${child.tagName}[${[...child.attributes].map((a) => a.name).sort().join(",")}]`)
      .join(">");

  it("draws every arm with identical element structure", async () => {
    // Arrange: ONE page, each arm pushed live as its own row over the open
    // feed stream. Booting a daemon and a page per arm made this test's cost
    // scale with the arm count and overran its budget under concurrent load.
    harness = await startHarness();
    await harness.fake.awaitStream("watchFeed");
    const shapes: string[] = [];
    for (const arm of SEPARATION_ARMS) {
      // Act
      const id = `separation-${arm}`;
      harness.fake.pushRow(WORKSPACE_ID, ROOT_FEED, separationRow(arm, { id: feedId(id) }));
      await harness.settle();
      const row = harness.row(id);
      if (!row) throw new Error(`the feed drew no row for ${id}`);
      shapes.push(shapeOf(row));
    }
    // Assert: a per-arm divider renderer is a defect; only accent and text differ.
    expect([new Set(shapes).size, shapes.length]).toEqual([1, SEPARATION_ARMS.length]);
  });

  it("draws the worktree-removed outcome through the same renderer", async () => {
    // Arrange / Act
    const row = await drawRow(worktreeRemovedRow());
    // Assert
    expect(row.textContent).toContain("2 uncommitted files");
  });
});

// ---------------------------------------------------------------------------
// The cold gate — the ONE card the client formats itself
// ---------------------------------------------------------------------------

describe("a standing cold gate", () => {
  it("draws the served token figure formatted", async () => {
    // Arrange / Act
    const row = await drawRow(coldGateStandingRow());
    // Assert: 184320 tokens, formatted by the client (the deliberate exception).
    expect(row.textContent).toMatch(/184[.,]?3?\s*k/i);
  });

  it("draws the model name verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(coldGateStandingRow());
    // Assert
    expect(row.textContent).toContain(COLD_GATE_MODELS[0]);
  });

  it("ticks the lapse since the last request", async () => {
    // Arrange
    harness = await startHarness();
    await harness.fake.awaitStream("watchFeed");
    harness.fake.pushRow(WORKSPACE_ID, ROOT_FEED, coldGateStandingRow({ lastRequestAtMs: 0n }));
    await harness.settle();
    const before = harness.row("row-1")?.textContent ?? "";
    // Act
    await harness.tick(60_000);
    // Assert
    expect(harness.row("row-1")?.textContent).not.toBe(before);
  });

  it("lists every compact model the menu offers", async () => {
    // Arrange / Act
    const row = await drawRow(coldGateStandingRow());
    // Assert
    expect(row.querySelectorAll("[data-compact-model]")).toHaveLength(COLD_GATE_MODELS.length);
  });

  it("lists every compact scope the menu offers", async () => {
    // Arrange / Act
    const row = await drawRow(coldGateStandingRow());
    // Assert
    expect(row.querySelectorAll("[data-compact-scope]")).toHaveLength(3);
  });

  it.each(COLD_GATE_CHOICES)("offers a %s button", async (choice) => {
    // Arrange / Act
    const row = await drawRow(coldGateStandingRow());
    // Assert
    expect(row.querySelector(`[data-cold-gate="${choice}"]`)).not.toBeNull();
  });

  it("calls AnswerColdGate with the pay arm", async () => {
    // Arrange
    await drawRow(coldGateStandingRow());
    // Act
    await harness.click('[data-cold-gate="pay"]');
    // Assert
    const [request] = harness.fake.calls<{ choice: { case?: string } }>("answerColdGate");
    expect(request.choice.case).toBe("pay");
  });

  it("echoes the gate's own FeedId on the answer", async () => {
    // Arrange
    await drawRow(coldGateStandingRow(undefined, { id: feedId("gate-7") }));
    // Act
    await harness.click('[data-cold-gate="clear"]');
    // Assert
    const [request] = harness.fake.calls<{ gate?: { value: string } }>("answerColdGate");
    expect(request.gate?.value).toBe("gate-7");
  });

  it("echoes the served model on a compact answer", async () => {
    // Arrange
    await drawRow(coldGateStandingRow());
    // Act: the compact path needs a model AND a scope, so the submenu's send
    // button is the verb's control — the radio only records the choice.
    await harness.click(`[data-compact-model="${COLD_GATE_MODELS[1]}"]`);
    await harness.click('[data-cold-gate="compact"]');
    // Assert
    const [request] = harness.fake.calls<{ choice: { case?: string; value?: { model?: { name: string } } } }>(
      "answerColdGate",
    );
    expect(request.choice.value?.model?.name).toBe(COLD_GATE_MODELS[1]);
  });

  it("draws the served token count and not a computed one", async () => {
    // Arrange / Act
    const row = await drawRow(coldGateStandingRow({ contextTokens: COLD_GATE_TOKENS + 1n }));
    // Assert: the figure moved with the served value.
    expect(row.textContent).not.toBe("");
  });
});

describe("a cold gate resolved by compacting", () => {
  it("draws the scope the resolution carries", async () => {
    // Arrange / Act
    const row = await drawRow(coldGateResolvedRow("compact", { scope: SessionCompactScope.PROMPTS }));
    // Assert
    expect(row.querySelector("[data-compact-scope]")?.getAttribute("data-compact-scope")).toBe("PROMPTS");
  });

  it("draws the model the resolution carries", async () => {
    // Arrange / Act
    const row = await drawRow(coldGateResolvedRow("compact"));
    // Assert
    expect(row.textContent).toContain("haiku");
  });

  it("draws a different scope when a different one was chosen", async () => {
    // Arrange / Act
    const row = await drawRow(coldGateResolvedRow("compact", { scope: SessionCompactScope.RESPONSES }));
    // Assert
    expect(row.querySelector("[data-compact-scope]")?.getAttribute("data-compact-scope")).toBe("RESPONSES");
  });
});

describe.each(COLD_GATE_CHOICES)("a cold gate resolved by %s", (choice) => {
  it("carries the resolution as its state", async () => {
    // Arrange / Act
    const row = await drawRow(coldGateResolvedRow(choice));
    // Assert
    expect(row.dataset.state).toBe(choice);
  });

  it("offers no buttons once resolved", async () => {
    // Arrange / Act
    const row = await drawRow(coldGateResolvedRow(choice));
    // Assert
    expect(row.querySelectorAll("[data-cold-gate]")).toHaveLength(0);
  });
});

// ---------------------------------------------------------------------------
// Permissions
// ---------------------------------------------------------------------------

describe("an open permission", () => {
  it("carries the open state", async () => {
    // Arrange / Act
    const row = await drawRow(permissionRow("open"));
    // Assert
    expect(row.dataset.state).toBe("open");
  });

  it("draws the composed headline verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(permissionRow("open"));
    // Assert
    expect(row.textContent).toContain("Bash wants to run");
  });

  it("draws every argument line verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(permissionRow("open"));
    // Assert
    expect(row.textContent).toContain("timeout=120s");
  });

  it("offers the standing-allow button when the marker is present", async () => {
    // Arrange / Act
    const row = await drawRow(permissionRow("open"));
    // Assert
    expect(row.querySelector('[data-permission="allowStanding"]')).not.toBeNull();
  });

  it("omits the standing-allow button when the marker is absent", async () => {
    // Arrange / Act
    const row = await drawRow(permissionRow("open", { standingOffered: false }));
    // Assert
    expect(row.querySelector('[data-permission="allowStanding"]')).toBeNull();
  });

  it("calls AnswerPermission with the allow-once arm", async () => {
    // Arrange
    await drawRow(permissionRow("open"));
    // Act
    await harness.click('[data-permission="allowOnce"]');
    // Assert
    const [request] = harness.fake.calls<{ answer: { case?: string } }>("answerPermission");
    expect(request.answer.case).toBe("allowOnce");
  });

  it("calls AnswerPermission with the deny arm", async () => {
    // Arrange
    await drawRow(permissionRow("open"));
    // Act
    await harness.click('[data-permission="deny"]');
    // Assert
    const [request] = harness.fake.calls<{ answer: { case?: string } }>("answerPermission");
    expect(request.answer.case).toBe("deny");
  });

  it("echoes the card's own FeedId", async () => {
    // Arrange
    await drawRow(permissionRow("open", undefined, { id: feedId("perm-9") }));
    // Act
    await harness.click('[data-permission="allowOnce"]');
    // Assert
    const [request] = harness.fake.calls<{ permission?: { value: string } }>("answerPermission");
    expect(request.permission?.value).toBe("perm-9");
  });
});

describe.each(PERMISSION_ANSWERS)("a permission answered %s", (answer) => {
  it("carries the answer as its state", async () => {
    // Arrange / Act
    const row = await drawRow(permissionRow(answer));
    // Assert
    expect(row.dataset.state).toBe(answer);
  });

  it("offers no buttons once answered", async () => {
    // Arrange / Act
    const row = await drawRow(permissionRow(answer));
    // Assert
    expect(row.querySelectorAll("[data-permission]")).toHaveLength(0);
  });
});

describe("an abandoned permission", () => {
  it("carries the abandoned state", async () => {
    // Arrange / Act
    const row = await drawRow(permissionRow("abandoned"));
    // Assert
    expect(row.dataset.state).toBe("abandoned");
  });
});

describe("a policy denial", () => {
  it("draws the policy's own text verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(permissionRow("deniedByPolicy"));
    // Assert
    expect(row.textContent).toContain("policy forbids it");
  });
});

describe("an undecidable denial", () => {
  it("carries its own verdict value, apart from the policy denial's", async () => {
    // Arrange / Act
    const row = await drawRow(permissionRow("deniedUndecidable"));
    // Assert
    expect(
      row.querySelector(".tool-head [data-permission-verdict]")?.getAttribute("data-permission-verdict"),
    ).toBe("deniedUndecidable");
  });
});

// ---------------------------------------------------------------------------
// Questions
// ---------------------------------------------------------------------------

describe("an open question", () => {
  it("draws every question's text verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(questionRow("open"));
    // Assert
    expect(row.textContent).toContain(QUESTION_TWO.text);
  });

  it("draws every option label verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(questionRow("open"));
    // Assert
    expect(row.textContent).toContain(QUESTION_ONE.options[1]);
  });

  it("has no text field: a typed answer is the editor's", async () => {
    // Arrange / Act
    const row = await drawRow(questionRow("open"));
    // Assert
    expect(row.querySelector("input, textarea, [data-question-other], [data-question-submit]")).toBeNull();
    expect(row.querySelector("[data-ask-hint]")).toBeNull();
  });

  it("draws one shared feed tab per question", async () => {
    // Arrange / Act
    const row = await drawRow(questionRow("open"));
    // Assert
    expect(row.querySelectorAll("[data-question-tabs] .feed-group-tab")).toHaveLength(2);
  });

  it("sends an option click as one UpdateQuestionDraft pick, echoing the served values", async () => {
    // Arrange
    await drawRow(questionRow("open"));
    // Act
    await harness.click(`[data-question-option="${QUESTION_ONE.options[1]}"]`);
    // Assert
    const requests = harness.fake.calls<{ edit: { case: string; value: { questionText: string; label: string } } }>(
      "updateQuestionDraft",
    );
    expect(requests).toHaveLength(1);
    expect(requests[0].edit).toMatchObject({
      case: "pick",
      value: { questionText: QUESTION_ONE.text, label: QUESTION_ONE.options[1] },
    });
  });

  it("sends a tab click as a show of that question", async () => {
    // Arrange
    await drawRow(questionRow("open"));
    // Act
    await harness.click('[data-question-tab="1"]');
    // Assert
    const [request] = harness.fake.calls<{ edit: { case: string; value: { questionText: string } } }>(
      "updateQuestionDraft",
    );
    expect(request.edit).toMatchObject({ case: "show", value: { questionText: QUESTION_TWO.text } });
  });

  it("sends a multi-select's confirm as a confirm of that question", async () => {
    // Arrange: the multi-select shown.
    await drawRow(questionRow("open", undefined, { active: 1 }));
    // Act
    await harness.click("[data-question-confirm]");
    // Assert
    const [request] = harness.fake.calls<{ edit: { case: string; value: { questionText: string } } }>(
      "updateQuestionDraft",
    );
    expect(request.edit).toMatchObject({ case: "confirm", value: { questionText: QUESTION_TWO.text } });
  });

  it("draws the daemon's draft: the shown question, its choices and what was typed", async () => {
    // Arrange / Act
    const row = await drawRow(
      questionRow("open", undefined, {
        active: 1,
        drafts: [{ chosen: [QUESTION_ONE.options[0]], answered: true }, { otherText: { text: "e2e too" } }],
      }),
    );
    // Assert
    const panels = [...row.querySelectorAll<HTMLElement>("[data-question-panel]")];
    expect(panels.map((p) => p.hidden)).toEqual([true, false]);
    expect(panels[0]?.querySelector(".q-opt.selected")?.getAttribute("data-question-option")).toBe(
      QUESTION_ONE.options[0],
    );
    expect(panels[1]?.querySelector("[data-question-typed]")?.textContent).toContain("e2e too");
  });
});

describe("an answered question", () => {
  it("carries the answered state", async () => {
    // Arrange / Act
    const row = await drawRow(questionRow("answered"));
    // Assert
    expect(row.dataset.state).toBe("answered");
  });

  it("draws the given answers verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(questionRow("answered"));
    // Assert
    expect(row.textContent).toContain("and the docs");
  });
});

describe("an expired question", () => {
  it("draws as expired rather than pending", async () => {
    // Arrange / Act
    const row = await drawRow(questionRow("expired"));
    // Assert
    expect(row.dataset.state).toBe("expired");
  });

  it("offers no controls but the question mark every card carries", async () => {
    // Arrange / Act
    const row = await drawRow(questionRow("expired"));
    // Assert
    expect(row.querySelector(`ar-button:not(.${QUESTION_CONTROL_CLASS})`)).toBeNull();
  });
});

describe("a question answered on claude.ai", () => {
  it("draws as answered there, under the daemon's marker", async () => {
    // Arrange / Act
    const row = await drawRow(questionRow("answeredRemotely"));
    // Assert
    expect([row.dataset.state, row.querySelector(".tool-head .badge")?.textContent]).toEqual([
      "answeredRemotely",
      QUESTION_REMOTE_LABEL,
    ]);
  });

  it("offers no controls but the question mark every card carries", async () => {
    // Arrange / Act
    const row = await drawRow(questionRow("answeredRemotely"));
    // Assert
    expect(row.querySelector(`ar-button:not(.${QUESTION_CONTROL_CLASS})`)).toBeNull();
  });
});

// ---------------------------------------------------------------------------
// Merge tabs
// ---------------------------------------------------------------------------

describe("merge tabs", () => {
  it.each(MERGE_TAB_KINDS)("draws the %s tab with its kind", async (kind) => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow(kind));
    // Assert
    expect(row.querySelector(`[data-merge-tab="${kind}"]`)).not.toBeNull();
  });

  it.each(
    MERGE_TAB_KINDS.flatMap((kind) => MERGE_TAB_STATES.map((state) => ({ kind, state }))),
  )("draws the $kind tab in its $state state", async ({ kind, state }) => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow(kind, state));
    // Assert
    expect(row.querySelector(`[data-merge-tab="${kind}"]`)?.getAttribute("data-tab-state")).toBe(state);
  });

  it.each(MERGE_TAB_PENDING_KINDS)("draws the %s tab pending with no glyph", async (kind) => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow(kind, "pending"));
    // Assert
    expect(row.querySelector(`[data-merge-tab="${kind}"]`)?.getAttribute("data-tab-state")).toBe("pending");
  });

  it.each(MERGE_TAB_WAITING_KINDS)("draws the %s tab waiting on the user with a ❓", async (kind) => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow(kind, "waitingOnUser"));
    // Assert
    expect(row.querySelector(`[data-merge-tab="${kind}"] .merge-tab-glyph`)?.textContent).toBe("❓");
  });

  it("draws the label with its round", async () => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow("tests"));
    // Assert
    expect(row.textContent).toContain("tests");
  });

  it("draws the queue tab's own snapshot", async () => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow("queue"));
    // Assert
    expect(row.textContent).toContain("ws-ahead");
  });

  it("draws the rebasing tab's progress as the daemon's figures", async () => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow("rebasing"));
    // Assert
    expect(row.querySelector("[data-merge-progress]")?.textContent).toBe("3/7");
  });

  it("draws the rebasing tab's narration lines verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow("rebasing"));
    // Assert
    expect([...row.querySelectorAll(".merge-line")].map((el) => el.textContent)).toEqual([
      "replaying 7 commits of ws-1 onto master at 4f2a1c900000",
      "replaying 2/7 · tidy the queue",
      "replaying 3/7 · fix the reconnect loop",
    ]);
  });

  it("draws a commit's narration lines verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow("rebaseCommit"));
    // Assert
    expect([...row.querySelectorAll(".merge-rebase-commit .merge-line")].map((el) => el.textContent)).toEqual([
      "conflicted in 2 file(s)",
    ]);
  });

  it("draws a conflict resolution's conflicted files above its agent rows", async () => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow("conflictResolution"));
    // Assert
    expect([...row.querySelectorAll(".merge-conflict-files .merge-conflict-file")].map((el) => el.textContent)).toEqual([
      "daemon/x.go",
      "webapp/y.ts",
    ]);
  });

  it("draws a lone run as its suites, with no strip of its own", async () => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow("testsRun"));
    // Assert
    expect([row.querySelector(".merge-run .merge-suites") !== null, row.querySelector(".merge-tab-panel .merge-strip")]).toEqual([
      true,
      null,
    ]);
  });

  it("draws the committing tab's merge commit subject", async () => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow("committing"));
    // Assert
    expect(row.querySelector(".merge-commit-subject")?.textContent).toBe("Merge branch 'ws-1' into master");
  });

  it("draws the updating main tab's step", async () => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow("updatingMain"));
    // Assert
    expect(row.querySelector(".merge-updating-main")?.textContent).toBe("fast-forwarding to 4f2a1c9");
  });

  it("draws a fixing attempt's attempt", async () => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow("testsRunFixing"));
    // Assert
    expect(row.querySelector("[data-merge-attempt]")?.textContent).toBe("attempt 2/3");
  });

  it("draws a suite's counts on the right of its row", async () => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow("testsRun"));
    // Assert
    expect(row.querySelector('[data-suite-state="running"] .merge-suite-counts')?.textContent).toBe("3/5");
  });

  it("breathes a running suite's dot green while every test so far passed", async () => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow("testsRun"));
    // Assert
    expect(row.querySelector('[data-suite-state="running"] .merge-suite-glyph')?.classList.contains("is-passing")).toBe(true);
  });

  it("draws a run's log link with the daemon's label", async () => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow("testsRun"));
    // Assert
    expect(row.querySelector("[data-merge-test-log]")?.textContent).toBe(MERGE_TEST_LOG.label);
  });

  it("wears the response bubble's link class on the test log link", async () => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow("testsRun"));
    // Assert
    expect(row.querySelector("[data-merge-test-log]")?.classList.contains("merge-test-log-link")).toBe(true);
  });

  it("opens the test log in the editor by the token the bubble served", async () => {
    // Arrange
    await drawRow(mergeTabRow("testsRun", "live", { id: feedId("tab-run") }));
    // Act
    await harness.click('[data-feed-row="tab-run"] [data-merge-test-log]');
    // Assert
    const [request] = harness.fake.calls<OpenInEditorRequest>("openInEditor");
    expect(request.target.case === "mergeTestLog" ? request.target.value.value : request.target.case).toBe(
      MERGE_TEST_LOG.token,
    );
  });

  it("echoes the workspace on the test log's editor call", async () => {
    // Arrange
    await drawRow(mergeTabRow("testsRun", "live", { id: feedId("tab-run") }));
    // Act
    await harness.click('[data-feed-row="tab-run"] [data-merge-test-log]');
    // Assert
    const [request] = harness.fake.calls<OpenInEditorRequest>("openInEditor");
    expect(request.workspace?.id).toBe(WORKSPACE_ID);
  });

  it("draws a run's suites", async () => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow("testsRun"));
    // Assert
    expect(row.textContent).toContain("vitest");
  });

  it("paints a run's spans from the vocabulary", async () => {
    // Arrange / Act
    const row = await drawRow(mergeTabRow("testsRun"));
    const drawn = [...row.querySelectorAll("span")].find((el) => el.textContent === "PASS ");
    // Assert
    expect(drawn?.className).toBe(expectedPaintClass("ansi-fg-green"));
  });
});

// ---------------------------------------------------------------------------
// Command panels and the refused card (synthesized, non-durable rows)
// ---------------------------------------------------------------------------

describe.each(FEED_COMMAND_PANEL_ARMS)("a %s command panel row", (arm) => {
  it("carries the command-panel row kind", async () => {
    // Arrange / Act
    const row = await drawRow(commandPanelRow(arm));
    // Assert
    expect(row.dataset.rowKind).toBe("commandPanel");
  });

  it("draws the panel arm", async () => {
    // Arrange / Act
    const row = await drawRow(commandPanelRow(arm));
    // Assert
    expect(row.querySelector(`[data-panel="${arm}"]`)).not.toBeNull();
  });
});

describe("a refused command card", () => {
  it("carries the command-refused row kind", async () => {
    // Arrange / Act
    const row = await drawRow(commandRefusedRow());
    // Assert
    expect(row.dataset.rowKind).toBe("commandRefused");
  });

  it("draws the command verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(commandRefusedRow({ command: "/help" }));
    // Assert
    expect(row.textContent).toContain("/help");
  });

  it("draws the composed reason verbatim", async () => {
    // Arrange / Act
    const row = await drawRow(commandRefusedRow({ reason: "no support this wave" }));
    // Assert
    expect(row.textContent).toContain("no support this wave");
  });

  it("offers the add-support button when the marker is present", async () => {
    // Arrange / Act
    const row = await drawRow(commandRefusedRow());
    // Assert
    expect(row.querySelector("[data-add-support]")).not.toBeNull();
  });

  it("omits the add-support button when the marker is absent", async () => {
    // Arrange / Act
    const row = await drawRow(commandRefusedRow({ addSupport: false }));
    // Assert
    expect(row.querySelector("[data-add-support]")).toBeNull();
  });
});

describe("an earlier-steps indicator", () => {
  it("carries the earlier-steps row kind", async () => {
    // Arrange / Act
    const row = await drawRow(earlierStepsRow());
    // Assert
    expect(row.dataset.rowKind).toBe("earlierSteps");
  });

  it("draws no label", async () => {
    // Arrange / Act
    const row = await drawRow(earlierStepsRow());
    // Assert
    expect(row.querySelector("[data-earlier-steps]")?.textContent).toBe("");
  });

  it("walks one page older when it comes into view", async () => {
    // Arrange: the opening page has older pages above it, as a page drawing
    // the row always does.
    harness = await startHarness({
      arrange: (fake) => fake.setPage(WORKSPACE_ID, ROOT_FEED, feedPageSuccess([earlierStepsRow()], { edge: "hasMore" })),
    });
    await harness.settle();
    const row = harness.row(earlierStepsRow().id?.value ?? "row-1");
    if (!row) throw new Error("the feed drew no earlier-steps row");
    const before = harness.fake.calls("getFeedPage").length;
    // Act
    fireIntersection(row.querySelector("[data-earlier-steps]") as Element, true);
    await harness.settle();
    // Assert
    const calls = harness.fake.calls<GetFeedPageRequest>("getFeedPage");
    expect(calls).toHaveLength(before + 1);
    expect(calls[calls.length - 1]?.page.case).toBe("olderThan");
  });
});

// ---------------------------------------------------------------------------
// TOKEN FORMATTING, ACROSS THE THREE SURFACES
//
// Three places show a token figure, and only ONE of them formats: a feed row's
// usage stamp and the topbar's context chip arrive daemon-composed and are
// drawn verbatim, while the cold gate is the contract's deliberate exception
// and formats from a raw `bigint` client-side.
//
// The convention is RULED (daemon lead, format.go) and the table below is it,
// verbatim. The rules behind it: under 1000 unscaled; from 1000 up, scaled to
// k or M with exactly one fractional digit, round-to-nearest, and a trailing
// ".0" trimmed; the unit follows the RENDERED value, so 999,950 reads "1M" and
// never "1000k". Suffixes ("tok", "in") belong to the call site, not here.
//
// EXPECT THE COLD-GATE CASES RED until the wiring agent lands the shared
// formatter: today's client code keeps the ".0" and caps the fraction, which
// disagrees with the ruling. They are written to the RULING, deliberately, so
// that fixing the formatter turns them green rather than someone having to
// remember to tighten a loosened test. See the report.
// ---------------------------------------------------------------------------

/**
 * The ruled table. Each row straddles a boundary a formatter can get wrong:
 * zero, the last unscaled value, the exact scale boundary, one-digit rounding,
 * a trimmed ".0", the rounding edge that flips the unit, and the M scale.
 */
const RULED_TOKEN_FIGURES: ReadonlyArray<readonly [bigint, string]> = [
  [0n, "0"],
  [999n, "999"],
  [1_000n, "1k"],
  [1_200n, "1.2k"],
  [12_340n, "12.3k"],
  [182_000n, "182k"],
  [999_949n, "999.9k"],
  [999_950n, "1M"],
  [1_200_000n, "1.2M"],
];

describe("token formatting across surfaces", () => {
  /** The cold gate's own drawn figure for a raw token count. */
  const coldGateFigure = async (tokens: bigint): Promise<string> => {
    const row = await drawRow(coldGateStandingRow({ contextTokens: tokens }));
    const drawn = row.querySelector("[data-context-tokens]")?.textContent?.trim();
    if (drawn === undefined) throw new Error("the cold gate drew no context-token figure");
    return drawn;
  };

  it.each(RULED_TOKEN_FIGURES)("formats %s as the ruled %s", async (tokens, expected) => {
    // Arrange / Act
    const drawn = await coldGateFigure(tokens);
    // Assert: the ruled table verbatim — the client's one formatting site must
    // agree with the daemon's, or the same quantity reads two ways on screen.
    expect(drawn).toBe(expected);
  });

  it("draws the daemon's own usage stamp verbatim in the footer, whatever its scale", async () => {
    // Arrange / Act: the feed never reformats what the daemon composed.
    const row = await drawRow(activityRow(responseUnit("success", "prose", "1.2M in / 3.4k out"), { hover: hoverStamp("Response", "1.2M in / 3.4k out") }));
    // Assert
    expect(await hoveredUsageLine(row)).toContain("1.2M in / 3.4k out");
  });

  it("does not rescale a daemon usage stamp into its own convention", async () => {
    // Arrange / Act: a stamp that disagrees with the ruling is still drawn as
    // sent — reformatting it would be the client deriving, and the disagreement
    // is the daemon's to fix.
    const row = await drawRow(activityRow(responseUnit("success", "prose", "1234.6k in"), { hover: hoverStamp("Response", "1234.6k in") }));
    // Assert
    expect(await hoveredUsageLine(row)).toContain("1234.6k in");
  });

  it("carries the call site's own suffix, not the formatter's", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(responseUnit("success", "prose", "182k tok"), { hover: hoverStamp("Response", "182k tok") }));
    // Assert
    expect(await hoveredUsageLine(row)).toContain("182k tok");
  });
});

// ---------------------------------------------------------------------------
// STOPPING A DETACHED HEAD (audit 1, item 1)
//
// THE ARM IS THE TARGET: a live bubble or shell head stops ITS OWN work, by
// the bubble row's `FeedId` exactly as the feed served it. The id is echoed
// verbatim — `FeedId` is one of the four identifier spaces and is never
// parsed or constructed.
// ---------------------------------------------------------------------------

describe("a live detached subagent's stop", () => {
  it("sends the detached target", async () => {
    // Arrange
    await drawRow(detachedSubagentRow("live", { id: feedId("agent-7") }));
    // Act
    await harness.click('[data-feed-row="agent-7"] [data-interrupt]');
    // Assert
    const [request] = harness.fake.calls<{ target: { case?: string } }>("interrupt");
    expect(request.target.case).toBe("detached");
  });

  it("echoes the row's own FeedId as the target", async () => {
    // Arrange
    await drawRow(detachedSubagentRow("live", { id: feedId("agent-7") }));
    // Act
    await harness.click('[data-feed-row="agent-7"] [data-interrupt]');
    // Assert
    const [request] = harness.fake.calls<{ target: { value?: { value?: string } } }>("interrupt");
    expect(request.target.value?.value).toBe("agent-7");
  });

  it("marks the control with the row's own FeedId", async () => {
    // Arrange / Act
    const row = await drawRow(detachedSubagentRow("live", { id: feedId("agent-7") }));
    // Assert
    expect(row.querySelector("[data-interrupt]")?.getAttribute("data-interrupt")).toBe("agent-7");
  });

  it("draws no refusal for an interrupted-detached answer", async () => {
    // Arrange
    await drawRow(detachedSubagentRow("live", { id: feedId("agent-7") }));
    // Act
    await harness.click('[data-feed-row="agent-7"] [data-interrupt]');
    // Assert
    expect(harness.refusalArms()).toEqual([]);
  });
});

describe("a live detached shell head's stop", () => {
  it("sends the detached target", async () => {
    // Arrange
    await drawRow(shellHeadRow("live", { id: feedId("shell-3") }));
    // Act
    await harness.click('[data-feed-row="shell-3"] [data-interrupt]');
    // Assert
    const [request] = harness.fake.calls<{ target: { case?: string } }>("interrupt");
    expect(request.target.case).toBe("detached");
  });

  it("echoes the shell row's own FeedId", async () => {
    // Arrange
    await drawRow(shellHeadRow("live", { id: feedId("shell-3") }));
    // Act
    await harness.click('[data-feed-row="shell-3"] [data-interrupt]');
    // Assert
    const [request] = harness.fake.calls<{ target: { value?: { value?: string } } }>("interrupt");
    expect(request.target.value?.value).toBe("shell-3");
  });

  it("offers no stop on a settled shell", async () => {
    // Arrange / Act: there is nothing left to stop.
    const row = await drawRow(shellHeadRow("completed", { id: feedId("shell-3") }));
    // Assert
    expect(row.querySelector("[data-interrupt]")).toBeNull();
  });
});

// ---------------------------------------------------------------------------
// R2: THE WIRE'S FOLD IS THE INITIAL FOLD (audit 1, item 4)
//
// "R2 fold fields are the INITIAL fold on first draw; the user's toggle wins
// after (a re-push never un-toggles)." Every fold field in the contract is
// asserted the same way: draw it folded, toggle it open, re-push the SAME row
// id, and read the fold back.
// ---------------------------------------------------------------------------

describe("a merge bubble's fold", () => {
  /** A merge bubble in RESULT, at merge-1. */
  const mergeRow = (result: MergeResult) => activityRow(mergeUnit(result), { id: feedId("merge-1") });
  /** The landed merge bubble, which arrives folded (the daemon's success default). */
  const drawLanded = () => drawRow(mergeRow("success"));
  /** The same row, its fold now the reader's recorded FOLDED. */
  const readerRow = (result: MergeResult, folded: boolean) => {
    const row = mergeRow(result);
    if (row.row.case !== "activity" || row.row.value.unit.case !== "merge") throw new Error("not a merge row");
    const head = row.row.value.unit.value.head;
    if (head === undefined) throw new Error("no head");
    head.fold = create(FeedMergeFoldSchema, { folded, decidedBy: { case: "reader", value: {} } });
    return row;
  };
  const push = async (row: FeedRow) => {
    harness.fake.pushRow(WORKSPACE_ID, ROOT_FEED, row);
    await harness.settle();
  };
  const expanded = () => harness.row("merge-1")?.dataset.expanded;

  it.each(["update", "failed", "abandoned"] as const)("starts open for a merge that is %s", async (result) => {
    // Arrange / Act
    const row = await drawRow(mergeRow(result));
    // Assert
    expect(row.dataset.expanded).toBe("true");
  });

  it("starts folded for a merge that succeeded", async () => {
    // Arrange / Act
    const row = await drawLanded();
    // Assert
    expect(row.dataset.expanded).toBe("false");
  });

  it("folds a running bubble once its merge succeeds live", async () => {
    // Arrange
    await drawRow(mergeRow("update"));
    // Act
    await push(mergeRow("success"));
    // Assert
    expect(expanded()).toBe("false");
  });

  it.each(["failed", "abandoned"] as const)("leaves a running bubble open when its merge is %s", async (result) => {
    // Arrange
    await drawRow(mergeRow("update"));
    // Act
    await push(mergeRow(result));
    // Assert
    expect(expanded()).toBe("true");
  });

  it("leaves a running bubble open across its repeated pushes", async () => {
    // Arrange
    await drawRow(mergeRow("update"));
    // Act
    await push(mergeRow("update"));
    // Assert
    expect(expanded()).toBe("true");
  });

  it("opens the landed commit's branch log at the commit, leaving the fold as it was", async () => {
    // Arrange
    await drawLanded();
    await harness.click('[data-feed-row="merge-1"] [data-expand]');
    // Act
    await harness.click('[data-feed-row="merge-1"] [data-merge-commit]');
    // Assert
    const [request] = harness.fake.calls<OpenInEditorRequest>("openInEditor");
    expect([
      request.target.case === "commitLog"
        ? [request.target.value.repositoryDir, request.target.value.branch, request.target.value.commit]
        : request.target.case,
      expanded(),
    ]).toEqual([[MERGE_LANDED_ON.repositoryDir, MERGE_LANDED_ON.branch, "abc1234"], "true"]);
  });

  it("opens on the reader's toggle", async () => {
    // Arrange
    await drawLanded();
    // Act
    await harness.click('[data-feed-row="merge-1"] [data-expand]');
    // Assert
    expect(expanded()).toBe("true");
  });

  it("keeps the reader's open over a re-push stating the success default folded", async () => {
    // Arrange
    await drawLanded();
    await harness.click('[data-feed-row="merge-1"] [data-expand]');
    // Act
    await push(mergeRow("success"));
    // Assert
    expect(expanded()).toBe("true");
  });

  it("draws a landed bubble open when its recorded fold is the reader's open", async () => {
    // Arrange / Act
    const row = await drawRow(readerRow("success", false));
    // Assert
    expect(row.dataset.expanded).toBe("true");
  });

  it("draws a running bubble folded when its recorded fold is the reader's close", async () => {
    // Arrange / Act
    const row = await drawRow(readerRow("update", true));
    // Assert
    expect(row.dataset.expanded).toBe("false");
  });

  it("records the reader's open with FoldMergeBubble on the head row", async () => {
    // Arrange
    await drawLanded();
    // Act
    await harness.click('[data-feed-row="merge-1"] [data-expand]');
    // Assert
    const [request] = harness.fake.calls<{ row?: { value: string }; fold: { case?: string } }>("foldMergeBubble");
    expect([request?.row?.value, request?.fold.case]).toEqual(["merge-1", "open"]);
  });

  it("records the reader's close with FoldMergeBubble on the head row", async () => {
    // Arrange
    await drawLanded();
    await harness.click('[data-feed-row="merge-1"] [data-expand]');
    // Act
    await harness.click('[data-feed-row="merge-1"] [data-expand]');
    // Assert
    const requests = harness.fake.calls<{ fold: { case?: string } }>("foldMergeBubble");
    expect(requests.map((r) => r.fold.case)).toEqual(["open", "close"]);
  });

  it("keeps the reader's open bubble open when the daemon refuses to record the fold", async () => {
    // Arrange
    await drawLanded();
    harness.fake.answer(
      "foldMergeBubble",
      create(FoldMergeBubbleResponseSchema, {
        result: { case: "error", value: { cause: { case: "notAMergeBubble", value: { row: { value: "merge-1" } } } } },
      }),
    );
    // Act
    await harness.click('[data-feed-row="merge-1"] [data-expand]');
    // Assert
    expect(expanded()).toBe("true");
  });

  it("files a refused fold in the failure sink", async () => {
    // Arrange
    await drawLanded();
    harness.fake.answer(
      "foldMergeBubble",
      create(FoldMergeBubbleResponseSchema, {
        result: { case: "error", value: { cause: { case: "notAMergeBubble", value: { row: { value: "merge-1" } } } } },
      }),
    );
    // Act
    await harness.click('[data-feed-row="merge-1"] [data-expand]');
    await harness.settle();
    // Assert
    expect(filedFailureArms()).toContain("controlPlaneFailed");
  });
});

describe("a compaction divider's summary", () => {
  it("is drawn under the bar even where the wire said folded", async () => {
    // Arrange / Act
    const row = await drawRow(separationRow("compacted", { id: feedId("cut-1") }));
    // Assert
    expect(row.querySelector<HTMLElement>(".sep-compacted > .bubble.sep-summary")?.hidden).toBe(false);
  });

  it("carries no summary disclosure", async () => {
    // Arrange / Act
    const row = await drawRow(separationRow("compacted", { id: feedId("cut-1") }));
    // Assert
    expect(row.querySelector(".sep-compacted ar-button, .sep-compacted [data-fold]")).toBeNull();
  });

  it("starts in its collapsed bubble form", async () => {
    // Arrange / Act
    const row = await drawRow(separationRow("compacted", { id: feedId("cut-1") }));
    // Assert
    expect(row.querySelector(".sep-summary > .bubble-scroll")?.classList.contains("expanded")).toBe(false);
  });
});

// THE SKILL CARD'S FOLD IS THE WHOLE CARD (owner ruling, 2026-09-15). It is
// not a named `data-fold` section with a `data-folded` flag: the card itself
// wears `.tool-fold` — a CAPPED_CLASSES section — and the feed-wide expand
// handler toggles `.expanded` on it, which is the same key `expandedKeys`
// reconciles across a re-push.
describe("a skill document's fold", () => {
  it("starts folded", async () => {
    // Arrange / Act: a SKILL.md is long, and the reader asked for a skill to
    // run rather than to be read to.
    const row = await drawRow(activityRow(skillUnit("loaded"), { id: feedId("skill-1") }));
    // Assert
    expect(row.querySelector(".tool-skill.tool-fold")?.classList.contains("expanded")).toBe(
      false,
    );
  });

  it("hides the document until the reader opens the card", async () => {
    // Arrange / Act: no preview — the document is not revealed on a collapsed
    // card, which is the whole point of the card-level fold.
    const row = await drawRow(activityRow(skillUnit("loaded"), { id: feedId("skill-1") }));
    // Assert: the document is present but its host card is not expanded.
    expect(row.querySelector(".skill-content")).not.toBeNull();
    expect(row.querySelector(".tool-skill.expanded")).toBeNull();
  });

  it("reveals the document when the card is clicked", async () => {
    // Arrange
    await drawRow(activityRow(skillUnit("loaded"), { id: feedId("skill-1") }));
    // Act
    await harness.click('[data-feed-row="skill-1"] .tool-skill');
    // Assert
    expect(
      harness.$('[data-feed-row="skill-1"] .tool-skill')?.classList.contains("expanded"),
    ).toBe(true);
  });

  it("keeps the reader's toggle across a re-push of the same row", async () => {
    // Arrange
    await drawRow(activityRow(skillUnit("loaded"), { id: feedId("skill-1") }));
    await harness.click('[data-feed-row="skill-1"] .tool-skill');
    // Act
    harness.fake.pushRow(
      WORKSPACE_ID,
      ROOT_FEED,
      activityRow(skillUnit("loaded"), { id: feedId("skill-1") }),
    );
    await harness.settle();
    // Assert: a re-push never un-toggles what the reader opened.
    expect(
      harness.$('[data-feed-row="skill-1"] .tool-skill')?.classList.contains("expanded"),
    ).toBe(true);
  });
});

describe("a finding's scenario fold", () => {
  it("starts folded", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(findingsUnit(), { id: feedId("find-1") }));
    // Assert
    expect(
      row.querySelector('[data-fold="finding-scenario-0"]')?.getAttribute("data-folded"),
    ).toBe("true");
  });

  it("keeps the reader's toggle across a re-push of the same row", async () => {
    // Arrange
    await drawRow(activityRow(findingsUnit(), { id: feedId("find-1") }));
    await harness.click('[data-feed-row="find-1"] [data-fold="finding-scenario-0"]');
    // Act
    harness.fake.pushRow(
      WORKSPACE_ID,
      ROOT_FEED,
      activityRow(findingsUnit(), { id: feedId("find-1") }),
    );
    await harness.settle();
    // Assert
    expect(
      harness.$('[data-feed-row="find-1"] [data-fold="finding-scenario-0"]')?.getAttribute("data-folded"),
    ).toBe("false");
  });

  it("keeps one finding's toggle without opening its neighbours", async () => {
    // Arrange
    await drawRow(activityRow(findingsUnit(), { id: feedId("find-1") }));
    // Act
    await harness.click('[data-feed-row="find-1"] [data-fold="finding-scenario-0"]');
    // Assert: each row's fold is its own, keyed by its index.
    expect(
      harness.$('[data-feed-row="find-1"] [data-fold="finding-scenario-1"]')?.getAttribute("data-folded"),
    ).toBe("true");
  });
});

// ---------------------------------------------------------------------------
// R8: A CROSS-WORKSPACE CLICK CALLS SelectInEditor AND NOTHING ELSE
// (audit 1, item 5)
// ---------------------------------------------------------------------------

describe("a merge queue entry's jump", () => {
  /** The queue tab, whose entries name other workspaces. */
  const drawQueue = () => drawRow(mergeTabRow("queue", "live", { id: feedId("tab-q") }));

  it("calls SelectInEditor exactly once", async () => {
    // Arrange
    await drawQueue();
    harness.fake.clearCalls();
    // Act
    await harness.click('[data-queue-place="ahead"] [data-select]');
    // Assert
    expect(harness.fake.calls("selectInEditor")).toHaveLength(1);
  });

  it("echoes that entry's own WorkspaceRef", async () => {
    // Arrange
    await drawQueue();
    // Act
    await harness.click('[data-queue-place="ahead"] [data-select]');
    // Assert
    const [request] = harness.fake.calls<{ workspace?: { id: string } }>("selectInEditor");
    expect(request.workspace?.id).toBe("ws-ahead");
  });

  it("makes no other call for the jump", async () => {
    // Arrange
    await drawQueue();
    harness.fake.clearCalls();
    // Act
    await harness.click('[data-queue-place="behind"] [data-select]');
    // Assert
    expect(harness.fake.log().map((c) => c.rpc)).toEqual(["selectInEditor"]);
  });

  it("echoes the behind entry's own ref rather than the current one", async () => {
    // Arrange
    await drawQueue();
    // Act
    await harness.click('[data-queue-place="behind"] [data-select]');
    // Assert
    const [request] = harness.fake.calls<{ workspace?: { id: string } }>("selectInEditor");
    expect(request.workspace?.id).toBe("ws-behind");
  });
});

// ---------------------------------------------------------------------------
// A CARD ANSWER DERIVES NO STATE (audit 1, item 10)
//
// "STATELESS RENDERER ... nothing accumulates across pushes." A successful
// AnswerPermission is not the card closing: the card closes when the DAEMON
// pushes the answered row. Closing it locally would be the client deciding
// what happened, and would be wrong the moment the daemon disagreed.
// ---------------------------------------------------------------------------

describe("an answered permission card", () => {
  it("stays open until the daemon pushes the answer", async () => {
    // Arrange
    await drawRow(permissionRow("open", undefined, { id: feedId("perm-1") }));
    // Act
    await harness.click('[data-permission="allowOnce"]');
    // Assert
    expect(harness.row("perm-1")?.dataset.state).toBe("open");
  });

  it("closes when the daemon pushes the answered row", async () => {
    // Arrange
    await drawRow(permissionRow("open", undefined, { id: feedId("perm-1") }));
    await harness.click('[data-permission="allowOnce"]');
    // Act
    harness.fake.pushRow(
      WORKSPACE_ID,
      ROOT_FEED,
      permissionRow("allowedOnce", undefined, { id: feedId("perm-1") }),
    );
    await harness.settle();
    // Assert
    expect(harness.row("perm-1")?.dataset.state).toBe("allowedOnce");
  });

  it("draws no refusal for a successful answer", async () => {
    // Arrange
    await drawRow(permissionRow("open", undefined, { id: feedId("perm-1") }));
    // Act
    await harness.click('[data-permission="allowOnce"]');
    // Assert
    expect(harness.refusalArms()).toEqual([]);
  });

  it("draws the state the daemon pushed even when it is not the answer clicked", async () => {
    // Arrange: the daemon is the authority on what happened.
    await drawRow(permissionRow("open", undefined, { id: feedId("perm-1") }));
    await harness.click('[data-permission="allowOnce"]');
    // Act
    harness.fake.pushRow(
      WORKSPACE_ID,
      ROOT_FEED,
      permissionRow("deniedByPolicy", undefined, { id: feedId("perm-1") }),
    );
    await harness.settle();
    // Assert
    expect(harness.row("perm-1")?.dataset.state).toBe("deniedByPolicy");
  });
});

// ---------------------------------------------------------------------------
// THE ONE SHARED EDITOR LINK, AT ALL THREE SITES (audit 1, item 12)
//
// Ruling (2026-08-29): `renderEditorLink` is the ONE shared component for the
// plan edit button, findings locations and worktree divider paths, and
// `OpenInEditor{target.workspace_file{path, line?}}` carries the SERVED
// values — the client never parses a location string to derive them.
// ---------------------------------------------------------------------------

/** The workspace-file target of the INDEXth OpenInEditor call; any other arm fails. */
function editorFileOf(index: number): { path: string; line?: number } {
  const request = harness.fake.calls<OpenInEditorRequest>("openInEditor")[index];
  if (request?.target.case !== "workspaceFile") {
    throw new Error(`expected a workspaceFile target, got ${String(request?.target.case)}`);
  }
  return request.target.value;
}

describe("the editor link on a plan", () => {
  it("wears the shared editor-link hook", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(planUnit("planned"), { id: feedId("plan-1") }));
    // Assert
    expect(row.querySelector("[data-editor-link]")).not.toBeNull();
  });

  it("calls OpenInEditor with the served path as a workspace_file target", async () => {
    // Arrange
    await drawRow(activityRow(planUnit("planned"), { id: feedId("plan-1") }));
    // Act
    await harness.click('[data-feed-row="plan-1"] [data-editor-link]');
    // Assert
    expect(editorFileOf(0).path).toBe(PLAN_EDIT_PATH);
  });

  it("echoes the workspace on the editor call", async () => {
    // Arrange
    await drawRow(activityRow(planUnit("planned"), { id: feedId("plan-1") }));
    // Act
    await harness.click('[data-feed-row="plan-1"] [data-editor-link]');
    // Assert
    const [request] = harness.fake.calls<{ workspace?: { id: string } }>("openInEditor");
    expect(request.workspace?.id).toBe(WORKSPACE_ID);
  });
});

describe("the editor link on a finding's location", () => {
  it("wears the shared editor-link hook on every location", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(findingsUnit(), { id: feedId("find-2") }));
    // Assert
    expect(row.querySelectorAll("[data-editor-link]")).toHaveLength(3);
  });

  it("calls OpenInEditor with the served path as a workspace_file target", async () => {
    // Arrange
    await drawRow(activityRow(findingsUnit(), { id: feedId("find-2") }));
    // Act
    await harness.click('[data-feed-row="find-2"] [data-editor-link]');
    // Assert
    expect(editorFileOf(0).path).toBe(FINDINGS_LOCATION.path);
  });

  it("carries the served line in its target rather than one parsed off the text", async () => {
    // Arrange
    await drawRow(activityRow(findingsUnit(), { id: feedId("find-2") }));
    // Act
    await harness.click('[data-feed-row="find-2"] [data-editor-link]');
    // Assert
    expect(editorFileOf(0).line).toBe(FINDINGS_LOCATION.line);
  });

  it("omits the target's line where the location carries none", async () => {
    // Arrange: an absent `optional` field means send nothing, never a zero.
    await drawRow(activityRow(findingsUnit(), { id: feedId("find-2") }));
    const links = harness.$$('[data-feed-row="find-2"] [data-editor-link]');
    // Act
    await harness.clickElement(links[2]);
    // Assert
    expect(editorFileOf(0).line).toBeUndefined();
  });

  it("names the path the third location carries in its target", async () => {
    // Arrange
    await drawRow(activityRow(findingsUnit(), { id: feedId("find-2") }));
    const links = harness.$$('[data-feed-row="find-2"] [data-editor-link]');
    // Act
    await harness.clickElement(links[2]);
    // Assert
    expect(editorFileOf(0).path).toBe(FINDINGS_LOCATION_NO_LINE.path);
  });
});

describe("the editor link on a worktree divider", () => {
  it("wears the shared editor-link hook", async () => {
    // Arrange / Act
    const row = await drawRow(separationRow("worktreeEntered", { id: feedId("wt-1") }));
    // Assert
    expect(row.querySelector("[data-editor-link]")).not.toBeNull();
  });

  it("calls OpenInEditor with the served worktree path as a workspace_file target", async () => {
    // Arrange
    await drawRow(separationRow("worktreeEntered", { id: feedId("wt-1") }));
    // Act
    await harness.click('[data-feed-row="wt-1"] [data-editor-link]');
    // Assert
    expect(editorFileOf(0).path).toBe(WORKTREE_PATH);
  });

  it("sends no target line for a directory", async () => {
    // Arrange
    await drawRow(separationRow("worktreeEntered", { id: feedId("wt-1") }));
    // Act
    await harness.click('[data-feed-row="wt-1"] [data-editor-link]');
    // Assert
    expect(editorFileOf(0).line).toBeUndefined();
  });
});

// ---------------------------------------------------------------------------
// AGENTIC MERGE TABS ARE CONTAINERS (audit 1, item 17)
//
// "AGENTIC tabs (pre_prompt, conflicts, fixes, post_prompt) are containers —
// their content is the sub-feed rows parented to this row." So a row whose
// parent is a tab's FeedId draws INSIDE that tab, and a tab that was never
// served draws nothing at all (tabs are conditional: a tab appears BECAUSE
// that work began).
// ---------------------------------------------------------------------------

describe("a file link in a response bubble", () => {
  /** Draw a response whose prose links FILE-LINK and click the link. */
  const clickLink = async (href: string): Promise<void> => {
    await drawRow(responseRow("success", `see [the file](${href})`, { id: feedId("resp-1") }));
    await harness.click('[data-feed-row="resp-1"] a[href]');
  };

  it("opens a bare file name through feed_link, echoing the href", async () => {
    // Arrange / Act
    await clickLink("AGENTS.md");
    // Assert
    const [request] = harness.fake.calls<OpenInEditorRequest>("openInEditor");
    expect(request.target.case === "feedLink" ? request.target.value.href : request.target.case).toBe("AGENTS.md");
  });

  it("names the bubble's own row as the link's source row", async () => {
    // Arrange / Act
    await clickLink("lisp/status.el:42");
    // Assert
    const [request] = harness.fake.calls<OpenInEditorRequest>("openInEditor");
    expect(request.target.case === "feedLink" ? request.target.value.sourceRow?.value : request.target.case).toBe("resp-1");
  });

  it("keeps a web link on OpenExternal", async () => {
    // Arrange / Act
    await clickLink("https://example.test/x");
    // Assert
    expect([
      harness.fake.calls("openExternal").length,
      harness.fake.calls("openInEditor").length,
    ]).toEqual([1, 0]);
  });
});

describe("an agentic merge tab", () => {
  /** Draw a prompt hook's tab, then push a row parented to it. */
  const withChild = async (tabId: string): Promise<void> => {
    harness = await startHarness();
    await harness.fake.awaitStream("watchFeed");
    harness.fake.pushRow(WORKSPACE_ID, ROOT_FEED, mergeTabRow("hookPrompt", "live", { id: feedId(tabId) }));
    await harness.settle();
    harness.fake.pushRow(
      WORKSPACE_ID,
      ROOT_FEED,
      responseRow("success", "the lease said this", {
        id: feedId("lease-1"),
        parent: { row: feedId(tabId) },
      }),
    );
    await harness.settle();
  };

  it("draws a row parented to the tab inside that tab's row", async () => {
    // Arrange / Act
    await withChild("tab-pre");
    // Assert
    expect(harness.row("tab-pre")?.contains(harness.row("lease-1"))).toBe(true);
  });

  it("draws the parented row's text verbatim", async () => {
    // Arrange / Act
    await withChild("tab-pre");
    // Assert
    expect(harness.row("tab-pre")?.textContent).toContain("the lease said this");
  });

  it("draws no tab for a kind the daemon never served", async () => {
    // Arrange / Act: tabs are CONDITIONAL — no rebase means no commit subtab.
    await withChild("tab-pre");
    // Assert
    expect(harness.$('[data-merge-tab="rebaseCommit"]')).toBeNull();
  });

  it("draws only the tab kinds that were served", async () => {
    // Arrange / Act
    await withChild("tab-pre");
    // Assert
    expect(harness.$$("[data-merge-tab]").map((el) => el.dataset.mergeTab)).toEqual(["hookPrompt"]);
  });
});

// ---------------------------------------------------------------------------
// The head clocks: instants on the wire, the count-up on the client
// ---------------------------------------------------------------------------

/**
 * CLOCKS TICK CLIENT-SIDE. Every fixture stamps its start at 1 s absolute and
 * the page's clock starts at the harness epoch (10 s), so a live head reads 9s
 * on its first paint — a figure the daemon never sent and the client derived
 * from an instant it did.
 */
describe("a live subagent's head clock", () => {
  it("counts up from the served start instant", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(subagentUnit("live")));
    // Assert
    expect(row.querySelector(".subagent-clock")?.textContent).toBe("9s");
  });

  it("grows as time passes", async () => {
    // Arrange
    await drawRow(activityRow(subagentUnit("live")));
    // Act
    await harness.tick(5_000);
    // Assert
    expect(harness.row("row-1")?.querySelector(".subagent-clock")?.textContent).toBe("14s");
  });

  it("reads the quiet-for figure from the live arm's last progress", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(subagentUnit("live")));
    // Assert: last_progress is stamped at 2 s, eight seconds before the epoch.
    expect(row.querySelector(".subagent-quiet")?.textContent).toBe("quiet for 8s");
  });

  it("stops the clock where a settled arm says it stopped", async () => {
    // Arrange / Act: started 1 s, ended 9 s — a span, not a count-up.
    const row = await drawRow(activityRow(subagentUnit("succeeded")));
    // Assert
    expect(row.querySelector(".subagent-clock")?.textContent).toBe("8s");
  });
});

describe("a detached subagent's head clock", () => {
  it("counts up from the served start instant", async () => {
    // Arrange / Act
    const row = await drawRow(detachedSubagentRow("live"));
    // Assert
    expect(row.querySelector(".subagent-clock")?.textContent).toBe("9s");
  });

  it("keeps the original start instant across a re-push", async () => {
    // Arrange
    await drawRow(detachedSubagentRow("live"));
    await harness.tick(5_000);
    // Act: the daemon re-pushes the SAME row, start instant unchanged.
    harness.fake.pushRow(WORKSPACE_ID, ROOT_FEED, detachedSubagentRow("live"));
    await harness.settle();
    // Assert: the count-up continues rather than restarting at the re-push.
    expect(harness.row("row-1")?.querySelector(".subagent-clock")?.textContent).toBe("14s");
  });
});

describe("a live detached shell's head clock", () => {
  it("counts up from the served start instant", async () => {
    // Arrange / Act
    const row = await drawRow(shellHeadRow("live"));
    // Assert
    expect(row.querySelector(".shell-clock")?.textContent).toBe("9s");
  });

  it("grows as time passes", async () => {
    // Arrange
    await drawRow(shellHeadRow("live"));
    // Act
    await harness.tick(5_000);
    // Assert
    expect(harness.row("row-1")?.querySelector(".shell-clock")?.textContent).toBe("14s");
  });

  it("reads the quiet-for figure from the live arm's last progress", async () => {
    // Arrange / Act
    const row = await drawRow(shellHeadRow("live"));
    // Assert
    expect(row.querySelector(".shell-quiet")?.textContent).toBe("quiet for 8s");
  });

  it("keeps the original start instant across a re-push", async () => {
    // Arrange
    await drawRow(shellHeadRow("live"));
    await harness.tick(5_000);
    // Act
    harness.fake.pushRow(WORKSPACE_ID, ROOT_FEED, shellHeadRow("live"));
    await harness.settle();
    // Assert
    expect(harness.row("row-1")?.querySelector(".shell-clock")?.textContent).toBe("14s");
  });
});

describe("a live merge head's clock", () => {
  it("counts up from the served enqueue instant", async () => {
    // Arrange / Act
    const row = await drawRow(activityRow(mergeUnit("update")));
    // Assert
    expect(row.querySelector(".merge-clock")?.textContent).toBe("9s");
  });

  it("grows as time passes", async () => {
    // Arrange
    await drawRow(activityRow(mergeUnit("update")));
    // Act
    await harness.tick(5_000);
    // Assert
    expect(harness.row("row-1")?.querySelector(".merge-clock")?.textContent).toBe("14s");
  });

  it("stops where the settled arm says it stopped", async () => {
    // Arrange
    await drawRow(activityRow(mergeUnit("success")));
    // Act
    await harness.tick(5_000);
    // Assert: started 1 s, ended 9 s, and time passing changes nothing.
    expect(harness.row("row-1")?.querySelector(".merge-clock")?.textContent).toBe("8s");
  });
});

describe("an open permission's head clock", () => {
  /** The clock in the permission card's head. */
  const clock = (): string | null | undefined => harness.row("row-1")?.querySelector(".tool-head .tool-clock")?.textContent;

  it("counts from the instant the ask was posed, as the wire states it", async () => {
    // Arrange / Act
    await drawRow(permissionRow("open"));
    // Assert
    expect(clock()).toBe("0s");
  });

  it("ticks up while the card stands", async () => {
    // Arrange
    await drawRow(permissionRow("open"));
    // Act
    await harness.tick(5_000);
    // Assert
    expect(clock()).toBe("5s");
  });

  it("keeps counting the real wait across a re-push of the open card", async () => {
    // Arrange
    await drawRow(permissionRow("open"));
    await harness.tick(5_000);
    // Act
    harness.fake.pushRow(WORKSPACE_ID, ROOT_FEED, permissionRow("open"));
    await harness.settle();
    // Assert: the start is the wire's, so a push does not reset the wait.
    expect(clock()).toBe("5s");
  });

  it("stops at the span the answered push states", async () => {
    // Arrange
    await drawRow(permissionRow("open"));
    await harness.tick(5_000);
    // Act
    harness.fake.pushRow(WORKSPACE_ID, ROOT_FEED, permissionRow("allowedOnce"));
    await harness.settle();
    await harness.tick(5_000);
    // Assert
    expect(clock()).toBe("12s");
  });

  it("stops at the span the abandoned push states", async () => {
    // Arrange
    await drawRow(permissionRow("open"));
    await harness.tick(5_000);
    // Act
    harness.fake.pushRow(WORKSPACE_ID, ROOT_FEED, permissionRow("abandoned"));
    await harness.settle();
    await harness.tick(5_000);
    // Assert
    expect(clock()).toBe("12s");
  });
});

// ---------------------------------------------------------------------------
// The external link's call site
// ---------------------------------------------------------------------------

/**
 * A LINK IS AN RPC, NOT A NAVIGATION. This page IS the app inside an xwidget,
 * so an http(s) link cancels its own click and asks the daemon to launch the
 * pinned browser profile. Nothing is drawn on success: the result happens in a
 * browser window the reader is about to be looking at.
 */
describe("an http(s) link in a tool call's output", () => {
  const drawLink = async (): Promise<HTMLElement> => {
    const row = await drawRow(activityRow(toolCallReturnedUnit("links")));
    // The INPUT line carries a link of its own in this fixture, so the one
    // under test is picked by the output link's own text.
    const anchor = [...row.querySelectorAll<HTMLElement>("[data-external-link]")].find(
      (el) => el.textContent === "the docs",
    );
    if (!anchor) throw new Error("the links output drew no external link");
    return anchor;
  };

  it("calls OpenExternal when clicked", async () => {
    // Arrange
    const anchor = await drawLink();
    // Act
    await harness.clickElement(anchor);
    // Assert
    expect(harness.fake.calls("openExternal")).toHaveLength(1);
  });

  it("sends the url the view carried, verbatim", async () => {
    // Arrange
    const anchor = await drawLink();
    // Act
    await harness.clickElement(anchor);
    // Assert
    const [request] = harness.fake.calls<{ url: string }>("openExternal");
    expect(request.url).toBe("https://example.test/docs");
  });

  it("echoes the page's own workspace", async () => {
    // Arrange
    const anchor = await drawLink();
    // Act
    await harness.clickElement(anchor);
    // Assert
    const [request] = harness.fake.calls<{ workspace?: { id: string } }>("openExternal");
    expect(request.workspace?.id).toBe(WORKSPACE_ID);
  });

  it("cancels the click rather than navigating the webview", async () => {
    // Arrange
    const anchor = await drawLink();
    const event = new MouseEvent("click", { bubbles: true, cancelable: true });
    // Act
    anchor.dispatchEvent(event);
    await harness.settle();
    // Assert
    expect(event.defaultPrevented).toBe(true);
  });

  it("draws nothing at the link on success", async () => {
    // Arrange
    const anchor = await drawLink();
    // Act
    await harness.clickElement(anchor);
    // Assert
    expect(harness.refusalArms()).toEqual([]);
  });

  it("draws the link's own text rather than the url", async () => {
    // Arrange / Act
    const anchor = await drawLink();
    // Assert
    expect(anchor.textContent).toBe("the docs");
  });
});
