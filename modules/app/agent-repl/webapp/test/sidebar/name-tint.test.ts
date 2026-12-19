// @vitest-environment jsdom
import { describe, expect, it } from "vitest";
import { NAME_STEADY_CLASS, NAME_VIEWED_CLASS, applyNameTint, nameTint, tintToneClass, type NameFacts, type NameTint } from "../../src/sidebar/name-tint.js";

/** An idle, unviewed, done row with no sync merge and no background. */
const IDLE: NameFacts = {
  shown: "noTurnRunning",
  arm: "done",
  tone: "tone-green",
  mergeTurn: false,
  viewed: false,
  unreadTurnEnd: undefined,
};

describe("nameTint", () => {
  it.each<{ name: string; facts: Partial<NameFacts>; want: NameTint }>([
    // Idle rows: their tone until viewed.
    { name: "holds an unviewed idle row's name at its tone", facts: {}, want: { kind: "steady" } },
    { name: "greys a viewed idle row's name", facts: { viewed: true }, want: { kind: "viewed" } },
    { name: "holds an unviewed failed turn's name at its tone", facts: { arm: "turnFailed", tone: "tone-turquoise" }, want: { kind: "steady" } },
    { name: "greys a viewed gate's name", facts: { arm: "permission", viewed: true }, want: { kind: "viewed" } },
    { name: "draws a toneless row's name at rest", facts: { arm: "inactive", tone: "tone-none" }, want: { kind: "rest" } },
    { name: "greys a viewed toneless row's name", facts: { arm: "inactive", tone: "tone-none", viewed: true }, want: { kind: "viewed" } },
    // Working rows: red, viewed or not.
    { name: "holds a running turn's name at its tone", facts: { shown: "turnRunning", arm: "thinking", tone: "tone-red" }, want: { kind: "steady" } },
    { name: "holds a viewed running turn's name at its tone", facts: { shown: "turnRunning", arm: "thinking", tone: "tone-red", viewed: true }, want: { kind: "steady" } },
    { name: "holds a viewed compaction's name at its tone", facts: { shown: "turnRunning", arm: "compacting", tone: "tone-red", viewed: true }, want: { kind: "steady" } },
    // The row's own merge: red while active, grey while waiting; the mark stays purple.
    { name: "draws a viewed active merge's name red", facts: { arm: "merging", tone: "tone-purple", viewed: true }, want: { kind: "toned", tone: "tone-red" } },
    { name: "draws an unviewed active merge's name red", facts: { arm: "merging", tone: "tone-purple" }, want: { kind: "toned", tone: "tone-red" } },
    { name: "greys an unviewed waiting merge's name", facts: { arm: "mergeQueued", tone: "tone-purple" }, want: { kind: "viewed" } },
    { name: "greys a viewed waiting merge's name", facts: { arm: "mergeQueued", tone: "tone-purple", viewed: true }, want: { kind: "viewed" } },
    // Sync merges: the active merge's red over any arm but a waiting one.
    { name: "draws a sync merge's name red", facts: { shown: "syncMerging", arm: "merging", tone: "tone-purple" }, want: { kind: "toned", tone: "tone-red" } },
    { name: "draws a sync merge's own turn red", facts: { shown: "syncMerging", arm: "thinking", tone: "tone-red" }, want: { kind: "toned", tone: "tone-red" } },
    { name: "draws a toneless sync merge's name red", facts: { shown: "syncMerging", tone: "tone-none" }, want: { kind: "toned", tone: "tone-red" } },
    { name: "greys a sync merge's name while it waits in the queue", facts: { shown: "syncMerging", arm: "mergeQueued", tone: "tone-purple" }, want: { kind: "viewed" } },
    // A merge's own turn (remediation): the turn's red name over the purple dot.
    { name: "draws a merge's own turn's name red", facts: { shown: "syncMerging", arm: "thinking", tone: "tone-purple", mergeTurn: true }, want: { kind: "toned", tone: "tone-red" } },
    { name: "draws a viewed merge turn's name red", facts: { arm: "thinking", tone: "tone-purple", mergeTurn: true, viewed: true }, want: { kind: "toned", tone: "tone-red" } },
    // Background rows: the unread turn end's color, else rest; viewed grey.
    { name: "draws a background row's done turn end in green", facts: { arm: "idleAsync", tone: "tone-yellow", unreadTurnEnd: "done" }, want: { kind: "toned", tone: "tone-green" } },
    { name: "draws a background row's interrupted turn end in green", facts: { arm: "idleAsync", tone: "tone-yellow", unreadTurnEnd: "interrupted" }, want: { kind: "toned", tone: "tone-green" } },
    { name: "draws a background row's failed turn end in turquoise", facts: { arm: "idleAsync", tone: "tone-yellow", unreadTurnEnd: "turnFailed" }, want: { kind: "toned", tone: "tone-turquoise" } },
    { name: "draws a background row with no unread turn end at rest", facts: { arm: "idleAsync", tone: "tone-yellow" }, want: { kind: "rest" } },
    { name: "greys a viewed background row's name", facts: { arm: "idleAsync", tone: "tone-yellow", viewed: true }, want: { kind: "viewed" } },
  ])("$name", ({ facts, want }) => {
    // Arrange
    const f = { ...IDLE, ...facts };

    // Act
    const got = nameTint(f);

    // Assert
    expect(got).toEqual(want);
  });
});

describe("applyNameTint", () => {
  it.each<{ name: string; tint: NameTint; want: string[] }>([
    { name: "marks a steady name", tint: { kind: "steady" }, want: [NAME_STEADY_CLASS] },
    { name: "marks a toned name steady in its own tone", tint: { kind: "toned", tone: "tone-purple" }, want: [NAME_STEADY_CLASS, "tone-purple"] },
    { name: "marks a viewed name grey", tint: { kind: "viewed" }, want: [NAME_VIEWED_CLASS] },
    { name: "leaves a resting name alone", tint: { kind: "rest" }, want: [] },
  ])("$name", ({ tint, want }) => {
    // Arrange
    const label = document.createElement("span");

    // Act
    applyNameTint(label, tint);

    // Assert
    expect([[...label.classList], label.getAttribute("style")]).toEqual([want, null]);
  });
});

describe("tintToneClass", () => {
  it.each([
    ["a steady tint holds the row's tone", { kind: "steady" } as NameTint, "tone-green"],
    ["a toned tint names its own tone", { kind: "toned", tone: "tone-red" } as NameTint, "tone-red"],
    ["a viewed tint has no tone", { kind: "viewed" } as NameTint, undefined],
    ["a resting tint has no tone", { kind: "rest" } as NameTint, undefined],
  ])("%s", (_name, tint, want) => {
    expect(tintToneClass(tint, "tone-green")).toBe(want);
  });
});
