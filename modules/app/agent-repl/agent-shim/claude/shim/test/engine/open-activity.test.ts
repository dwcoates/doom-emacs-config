/**
 * test/engine/open-activity.test.ts — the main agent's open items, as a
 * re-announcement states them to an attaching daemon.
 */
import { create } from "@bufbuild/protobuf";
import { describe, expect, it } from "vitest";
import { OpenActivity } from "../../src/engine/open-activity.js";
import { conversationv1 } from "../../src/proto.js";

/** A bash frame of unit ID at ARM. */
function bash(id: string, arm: "start" | "tail" | "success"): conversationv1.AgentActivity {
  const result =
    arm === "start"
      ? { case: "start" as const, value: create(conversationv1.AgentBashStartSchema, {}) }
      : arm === "tail"
        ? { case: "tail" as const, value: create(conversationv1.AgentBashTailSchema, {}) }
        : { case: "success" as const, value: create(conversationv1.AgentBashSuccessSchema, {}) };
  return create(conversationv1.AgentActivitySchema, {
    activityId: { value: id },
    item: { case: "bash", value: create(conversationv1.AgentBashSchema, { result }) },
  });
}

/** What OPEN states for TURN: each item's unit, frame arm and surfacing instant. */
function stated(open: OpenActivity, turn: string | undefined): [string, string | undefined, bigint][] {
  return open.open(turn).map((item) => {
    const value = item.activity?.item.value as { result?: { case?: string } } | undefined;
    return [item.activity?.activityId?.value ?? "", value?.result?.case, item.surfacedAtMs];
  });
}

describe("OpenActivity", () => {
  it.each([
    {
      name: "states a running call as the frame that surfaced it, at its surfacing",
      frames: [bash("u1", "start"), bash("u1", "tail")],
      turn: "t1",
      want: [["u1", "start", 100n]],
    },
    {
      name: "drops a call once it lands",
      frames: [bash("u1", "start"), bash("u1", "success")],
      turn: "t1",
      want: [],
    },
    {
      name: "states several open calls in the order they surfaced",
      frames: [bash("u2", "start"), bash("u1", "start")],
      turn: "t1",
      want: [
        ["u2", "start", 100n],
        ["u1", "start", 100n],
      ],
    },
    {
      name: "states nothing for a turn other than the one its items belong to",
      frames: [bash("u1", "start")],
      turn: "t2",
      want: [],
    },
    {
      name: "states nothing when no turn is in flight",
      frames: [bash("u1", "start")],
      turn: undefined,
      want: [],
    },
  ])("$name", ({ frames, turn, want }) => {
    // Arrange
    const open = new OpenActivity(() => 100);

    // Act
    for (const frame of frames) open.note("t1", frame);

    // Assert
    expect(stated(open, turn)).toEqual(want);
  });

  it("forgets an item a turn never landed once a row of the next turn arrives", () => {
    // Arrange
    const open = new OpenActivity(() => 100);
    open.note("t1", bash("u1", "start"));

    // Act
    open.note("t2", bash("u2", "start"));

    // Assert
    expect([stated(open, "t1"), stated(open, "t2")]).toEqual([[], [["u2", "start", 100n]]]);
  });

  it("opens nothing for a frame produced outside any turn", () => {
    // Arrange
    const open = new OpenActivity(() => 100);

    // Act
    open.note(undefined, bash("u1", "start"));

    // Assert
    expect(stated(open, undefined)).toEqual([]);
  });
});
