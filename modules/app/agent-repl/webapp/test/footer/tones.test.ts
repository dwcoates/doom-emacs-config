// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import renderColors from "../../../proto/vocab/render-colors.json";
import { FooterStatusSchema } from "../../../proto/gen/ts/frontend/v1/footer_pb";
import { MalformedView } from "../../src/rpc/malformed.js";
import { FOOTER_STATUS_ARMS, FOOTER_STEP_KEYS, protoArmName } from "../../src/vocab.js";
import {
  FOOTER_STATUS_CASES,
  STATUS_ARM_CLASS,
  activityDatumClass,
  statusArmClass,
  stepWithinGrace,
  type ActivityDatum,
} from "../../src/footer/tones.js";

/** Every `FooterStatus.status` arm, read off the generated schema. */
const SCHEMA_ARMS: readonly string[] = (
  FooterStatusSchema.oneofs.find((oneof) => oneof.name === "status")?.fields ?? []
).map((field) => field.localName);

describe("FOOTER_STATUS_CASES: the arm set is the schema's", () => {
  it("names every arm the proto declares", () => {
    expect([...FOOTER_STATUS_CASES].sort()).toEqual([...SCHEMA_ARMS].sort());
  });

  it("names the nineteen arms the contract carries", () => {
    expect([...FOOTER_STATUS_CASES].sort()).toEqual(
      [
        "agentReplFault",
        "background",
        "finishing",
        "degraded",
        "networkFault",
        "vendorFault",
        "idle",
        "interrupted",
        "loading",
        "mergeFailed",
        "merged",
        "merging",
        "permission",
        "question",
        "starting",
        "working",
        "turnFailed",
        "updating",
        "waiting",
      ].sort(),
    );
  });
});

describe("STATUS_ARM_CLASS: asserted row for row against render-colors.json", () => {
  it("has a row for every arm the proto declares", () => {
    expect(Object.keys(STATUS_ARM_CLASS).sort()).toEqual([...SCHEMA_ARMS].sort());
  });

  it("has an arm for every key the vocabulary file declares", () => {
    expect([...FOOTER_STATUS_ARMS].sort()).toEqual(
      SCHEMA_ARMS.map((arm) => protoArmName(arm)).sort(),
    );
  });

  const rows: ReadonlyArray<[string, string]> = Object.entries(
    renderColors.footer_status as Record<string, string>,
  );
  it.each(rows)("paints %s with the file's %s", (armName, color) => {
    const generated = SCHEMA_ARMS.find((arm) => protoArmName(arm) === armName);
    expect(generated).toBeDefined();
    expect(STATUS_ARM_CLASS[generated as string]).toBe(color);
  });
});

describe("statusArmClass", () => {
  it.each([
    ["working", "tone-red"],
    ["waiting", "tone-green"],
    ["idle", "tone-green"],
    ["interrupted", "tone-green"],
    // The footer speaks about ONE session, so a merge holding it is purple —
    // where a merging ROSTER row spends no color and reports itself by glyph.
    ["merging", "tone-purple"],
    // A STOPPED merge is not `merging`: failed or landed, the workspace is
    // back with the user, green (owner ruling, 2026-10-13).
    ["mergeFailed", "tone-green"],
    // A BOOTING SESSION is grey: an expected step, never a fault.
    ["starting", "tone-none"],
    ["turnFailed", "tone-turquoise"],
    ["degraded", "tone-turquoise"],
    ["merged", "tone-green"],
    ["background", "tone-yellow"],
    // blocked is blue, like disconnected and finishing: a blocked session cannot
    // proceed until something outside it changes, which renders the agent
    // unusable — the same claim, and the same color, as the roster's
    // vendor_blocked.
    ["vendorFault", "tone-turquoise"],
    ["agentReplFault", "tone-blue"],
    ["networkFault", "tone-blue"],
    ["finishing", "tone-blue"],
    ["loading", "tone-red"],
  ])("gives %s the class %s", (arm, expected) => {
    expect(statusArmClass(arm)).toBe(expected);
  });

  it("refuses an arm the shared vocabulary has no color for", () => {
    expect(() => statusArmClass("hibernated")).toThrow(MalformedView);
  });

  // EVERY WAIT ON THE VENDOR IS BLUE (owner ruling, 2026-11-30).
  it.each([
    ["working", "submitting", "tone-blue"],
    ["working", "waiting", "tone-blue"],
    ["working", "thinking", "tone-red"],
    ["working", "reading", "tone-red"],
  ])("gives %s · %s the class %s", (arm, step, expected) => {
    expect(statusArmClass(arm, step)).toBe(expected);
  });
});

// THE VENDOR-WAIT GRACE (owner ruling, 2026-12-01): a wait younger than the
// grace draws the working color instead of its blue.
describe("statusArmClass within the vendor-wait grace", () => {
  it.each([
    ["working", "submitting", true, "tone-red"],
    ["working", "waiting", true, "tone-red"],
    ["working", "submitting", false, "tone-blue"],
    ["working", "waiting", false, "tone-blue"],
  ])("gives %s · %s with within_grace %s the class %s", (arm, step, grace, expected) => {
    expect(statusArmClass(arm, step, grace)).toBe(expected);
  });
});

describe("stepWithinGrace", () => {
  const awaiting = (withinGrace: boolean) => ({
    case: "waiting",
    value: { reason: { case: "awaitingResponse", value: { withinGrace } } },
  });
  it.each([
    ["submitting within grace", { case: "submitting", value: { withinGrace: true } }, true],
    ["submitting past grace", { case: "submitting", value: { withinGrace: false } }, false],
    ["an unanswered request within grace", awaiting(true), true],
    ["an unanswered request past grace", awaiting(false), false],
    ["a silent vendor", { case: "waiting", value: { reason: { case: "silent", value: {} } } }, false],
    ["a thinking step", { case: "thinking", value: {} }, false],
    ["no step", undefined, false],
  ])("reads %s", (_name, step, expected) => {
    expect(stepWithinGrace(step)).toBe(expected);
  });
});

describe("FOOTER_STEP_KEYS: every step the vocabulary colors is the schema's", () => {
  it.each(FOOTER_STEP_KEYS.map((key) => [key]))("names a real step: %s", (key) => {
    const [armName, stepName] = key.split("/");
    const arm = FooterStatusSchema.fields.find((field) => field.name === armName);
    const steps = arm?.message?.oneofs.find((oneof) => oneof.name === "substatus")?.fields.map((field) => field.name) ?? [];
    expect(steps).toContain(stepName);
  });
});

describe("activityDatumClass", () => {
  it.each<[ActivityDatum, string]>([
    // A sha NAMES something, so it takes the identity blue.
    ["sha", "tone-blue"],
    // So does the subagent label a transient carries.
    ["agent", "tone-blue"],
    // Everything else is a figure the reader watches move.
    ["attempt", "tone-yellow"],
    ["count", "tone-yellow"],
    ["position", "tone-yellow"],
  ])("gives %s the class %s", (datum, expected) => {
    expect(activityDatumClass(datum)).toBe(expected);
  });
});
