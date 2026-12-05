import { create, type MessageInitShape } from "@bufbuild/protobuf";
import { describe, expect, it } from "vitest";
import {
  autoCompactionFromProto,
  autoCompactionToProto,
  profileFromProto,
  startingAutoCompaction,
} from "../../src/engine/profile.js";
import { shimv1 } from "../../src/proto.js";
import { agentProfile } from "../service/requests.js";

/** An agent profile on the wire with STANDING and LANDING, offering no tools. */
function agentWire(
  standing: MessageInitShape<typeof shimv1.SessionProfileAgentStandingSchema>["kind"],
  landing: MessageInitShape<typeof shimv1.SessionProfileAgentLandingSchema>["landing"],
): shimv1.SessionProfile {
  return create(shimv1.SessionProfileSchema, {
    kind: { case: "agent", value: { standing: { kind: standing }, landing: { landing }, tools: {} } },
  });
}

/** A lead standing on the wire, leading SPACE. */
function leadOf(space: MessageInitShape<typeof shimv1.SessionProfileAgentLeadSchema>["space"]): MessageInitShape<typeof shimv1.SessionProfileAgentStandingSchema>["kind"] {
  return { case: "lead", value: create(shimv1.SessionProfileAgentLeadSchema, { space }) };
}

/** An agent profile on the wire whose auto-compaction is SETTING, or unstated. */
function withAutoCompaction(setting?: MessageInitShape<typeof shimv1.SessionProfileAgentAutoCompactionSchema>["setting"]): shimv1.SessionProfile {
  const wire = agentProfile();
  if (wire.kind.case === "agent" && setting !== undefined) {
    wire.kind.value.autoCompaction = create(shimv1.SessionProfileAgentAutoCompactionSchema, { setting });
  }
  return wire;
}

describe("profileFromProto", () => {
  it.each([
    {
      name: "an agent profile",
      wire: agentProfile(),
      want: { kind: "agent", standing: { kind: "linked_workspace" }, landing: "through_queue", tools: { chessBoard: false } },
    },
    {
      name: "a repository's lead",
      wire: agentWire(leadOf({ case: "repository", value: {} }), { case: "lead", value: {} }),
      want: { kind: "agent", standing: { kind: "lead", space: "repository" }, landing: "lead", tools: { chessBoard: false } },
    },
    {
      name: "the merge queue's lead",
      wire: agentWire(leadOf({ case: "mergeQueue", value: {} }), { case: "lead", value: {} }),
      want: { kind: "agent", standing: { kind: "lead", space: "merge_queue" }, landing: "lead", tools: { chessBoard: false } },
    },
    {
      name: "a subsection's lead",
      wire: agentWire(leadOf({ case: "subsection", value: {} }), { case: "lead", value: {} }),
      want: { kind: "agent", standing: { kind: "lead", space: "subsection" }, landing: "lead", tools: { chessBoard: false } },
    },
    {
      name: "the one-shots' lead",
      wire: agentWire(leadOf({ case: "oneShots", value: {} }), { case: "lead", value: {} }),
      want: { kind: "agent", standing: { kind: "lead", space: "one_shots" }, landing: "lead", tools: { chessBoard: false } },
    },
    {
      name: "a lead holding the queue bypass mode",
      wire: agentWire(leadOf({ case: "repository", value: {} }), { case: "bypassingQueue", value: {} }),
      want: { kind: "agent", standing: { kind: "lead", space: "repository" }, landing: "bypassing_queue", tools: { chessBoard: false } },
    },
    {
      name: "an older daemon's main workspace, as the repository's lead",
      wire: agentWire({ case: "mainWorkspace", value: {} }, { case: "throughQueue", value: {} }),
      want: { kind: "agent", standing: { kind: "lead", space: "repository" }, landing: "through_queue", tools: { chessBoard: false } },
    },
    {
      name: "an older daemon's deploy mediator, as the merge queue's lead whatever its standing",
      wire: agentWire({ case: "linkedWorkspace", value: {} }, { case: "deployMediator", value: {} }),
      want: { kind: "agent", standing: { kind: "lead", space: "merge_queue" }, landing: "lead", tools: { chessBoard: false } },
    },
    {
      name: "an older daemon's production mediator, as the repository's lead whatever its standing",
      wire: agentWire({ case: "mainWorkspace", value: {} }, { case: "productionMediator", value: {} }),
      want: { kind: "agent", standing: { kind: "lead", space: "repository" }, landing: "lead", tools: { chessBoard: false } },
    },
    {
      name: "an agent profile offering the chess board tool",
      wire: create(shimv1.SessionProfileSchema, { kind: { case: "agent", value: { standing: { kind: { case: "linkedWorkspace", value: {} } }, landing: { landing: { case: "throughQueue", value: {} } }, tools: { chessBoard: {} } } } }),
      want: { kind: "agent", standing: { kind: "linked_workspace" }, landing: "through_queue", tools: { chessBoard: true } },
    },
    {
      name: "a chat profile with its prompt",
      wire: create(shimv1.SessionProfileSchema, { kind: { case: "chat", value: { systemPrompt: { text: "Answer." } } } }),
      want: { kind: "chat", systemPrompt: "Answer." },
    },
  ])("translates $name", ({ wire, want }) => {
    // Arrange, Act.
    const got = profileFromProto(wire);

    // Assert.
    expect(got).toEqual(want);
  });

  it.each([
    { name: "an unset profile", wire: undefined },
    { name: "a profile with no arm", wire: create(shimv1.SessionProfileSchema, {}) },
  ])("throws on $name, which validation refuses first", ({ wire }) => {
    // Arrange, Act, Assert.
    expect(() => profileFromProto(wire)).toThrow(/no session profile/);
  });

  it("throws on an agent profile with no standing, which validation refuses first", () => {
    // Arrange
    const wire = create(shimv1.SessionProfileSchema, { kind: { case: "agent", value: {} } });

    // Act, Assert
    expect(() => profileFromProto(wire)).toThrow(/names no workspace standing/);
  });

  it("throws on a lead standing that names no space, which validation refuses first", () => {
    // Arrange
    const wire = agentWire(leadOf({ case: undefined }), { case: "lead", value: {} });

    // Act, Assert
    expect(() => profileFromProto(wire)).toThrow(/lead standing that names no space/);
  });

  it("throws on an agent profile with no landing, which validation refuses first", () => {
    // Arrange
    const wire = agentWire({ case: "linkedWorkspace", value: {} }, { case: undefined });

    // Act, Assert
    expect(() => profileFromProto(wire)).toThrow(/names no landing/);
  });

  it("throws on a lead's landing beside a linked worktree's standing, which validation refuses first", () => {
    // Arrange
    const wire = agentWire({ case: "linkedWorkspace", value: {} }, { case: "lead", value: {} });

    // Act, Assert
    expect(() => profileFromProto(wire)).toThrow(/a lead's landing beside a standing that leads no space/);
  });

  it("throws on an agent profile with no tools, which validation refuses first", () => {
    // Arrange
    const wire = create(shimv1.SessionProfileSchema, {
      kind: { case: "agent", value: { standing: { kind: { case: "linkedWorkspace", value: {} } }, landing: { landing: { case: "throughQueue", value: {} } } } },
    });

    // Act, Assert
    expect(() => profileFromProto(wire)).toThrow(/names no tools/);
  });
});

describe("startingAutoCompaction", () => {
  it.each([
    { name: "an agent profile stating none, as on", wire: withAutoCompaction(), want: "on" },
    { name: "an agent profile stating on", wire: withAutoCompaction({ case: "on", value: {} }), want: "on" },
    { name: "an agent profile stating off", wire: withAutoCompaction({ case: "off", value: {} }), want: "off" },
    {
      name: "a chat profile, as on",
      wire: create(shimv1.SessionProfileSchema, { kind: { case: "chat", value: { systemPrompt: { text: "Answer." } } } }),
      want: "on",
    },
  ])("reads $name", ({ wire, want }) => {
    // Arrange, Act.
    const got = startingAutoCompaction(wire);

    // Assert.
    expect(got).toBe(want);
  });
});

describe("autoCompactionFromProto", () => {
  it("throws on a setting with no arm, which validation refuses first", () => {
    // Arrange
    const setting = create(shimv1.SessionProfileAgentAutoCompactionSchema, {});

    // Act, Assert
    expect(() => autoCompactionFromProto(setting)).toThrow(/no arm set/);
  });
});

describe("autoCompactionToProto", () => {
  it.each(["on", "off"] as const)("round-trips %s through its wire form", (setting) => {
    // Arrange, Act.
    const wire = autoCompactionToProto(setting);

    // Assert.
    expect({ arm: wire.setting.case, back: autoCompactionFromProto(wire) }).toEqual({ arm: setting, back: setting });
  });
});
