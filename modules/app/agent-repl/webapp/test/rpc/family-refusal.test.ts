import { create, type MessageInitShape } from "@bufbuild/protobuf";
import { describe, expect, it } from "vitest";
import {
  WorkspaceHasOpenChildrenSchema,
  WorkspaceParentNotOpenSchema,
} from "../../../proto/gen/ts/agentrepl/v1/family_pb";
import {
  hasOpenChildrenSentence,
  mergeHasOpenChildrenSentence,
  parentNotOpenSentence,
  repositoryLeadSentence,
} from "../../src/rpc/family-refusal.js";
import { MalformedView } from "../../src/rpc/malformed.js";

const PARENT = { id: "p1", dir: "/w/doom/parent-ws" };

function openChildren(children: Array<{ id: string; dir: string }>) {
  return create(WorkspaceHasOpenChildrenSchema, { parent: PARENT, children });
}

function parentNotOpen(
  state: MessageInitShape<typeof WorkspaceParentNotOpenSchema>["state"],
) {
  return create(WorkspaceParentNotOpenSchema, { parent: PARENT, state });
}

describe("hasOpenChildrenSentence", () => {
  it.each([
    {
      name: "one child is named and closing it is asked for",
      children: [{ id: "c1", dir: "/w/doom/child-a" }],
      want: "finish refused: child-a is still open under this workspace; finish it first",
    },
    {
      name: "several children are all named",
      children: [
        { id: "c1", dir: "/w/doom/child-a" },
        { id: "c2", dir: "/w/doom/child-b" },
      ],
      want: "finish refused: child-a, child-b are still open under this workspace; finish them first",
    },
    {
      name: "a child with no directory is named by its id",
      children: [{ id: "c1", dir: "" }],
      want: "finish refused: c1 is still open under this workspace; finish it first",
    },
  ])("$name", ({ children, want }) => {
    // Arrange
    const u = openChildren(children);
    // Act
    const said = hasOpenChildrenSentence(
      u,
      "FinishWorkspaceError.has_open_children",
      "finish",
    );
    // Assert
    expect(said).toBe(want);
  });

  it("refuses a refusal that names no child", () => {
    // Arrange
    const u = openChildren([]);
    // Act / Assert
    expect(() =>
      hasOpenChildrenSentence(
        u,
        "FinishWorkspaceError.has_open_children",
        "finish",
      ),
    ).toThrow(MalformedView);
  });

  it("names the workspaces landing into it after its children", () => {
    // Arrange
    const u = create(WorkspaceHasOpenChildrenSchema, {
      parent: PARENT,
      children: [{ id: "c1", dir: "/w/doom/child-a" }],
      landingInto: [{ id: "l1", dir: "/w/doom/lander" }],
    });
    // Act
    const said = hasOpenChildrenSentence(
      u,
      "FinishWorkspaceError.has_open_children",
      "finish",
    );
    // Assert
    expect(said).toBe(
      "finish refused: child-a, lander are still open under or landing into this workspace; finish them first",
    );
  });
});

describe("mergeHasOpenChildrenSentence", () => {
  it("names the workspaces landing into the parent when only they hold it open", () => {
    // Arrange
    const u = create(WorkspaceHasOpenChildrenSchema, {
      parent: PARENT,
      landingInto: [{ id: "l1", dir: "/w/doom/lander" }],
    });
    // Act
    const said = mergeHasOpenChildrenSentence(
      u,
      "MergeWorkspaceError.has_open_children",
    );
    // Assert
    expect(said).toBe(
      "parent-ws still has open workspaces under or landing into it (lander); resolve and finish all of them before a one-shot merge",
    );
  });

  it("names the parent and its children and asks for them to be resolved and finished before a one-shot merge", () => {
    // Arrange
    const u = openChildren([{ id: "c1", dir: "/w/doom/child-a" }]);
    // Act
    const said = mergeHasOpenChildrenSentence(
      u,
      "MergeWorkspaceError.has_open_children",
    );
    // Assert
    expect(said).toBe(
      "parent-ws still has open child workspaces (child-a); resolve and finish all of them before a one-shot merge",
    );
  });

  it("refuses a refusal with no parent", () => {
    // Arrange
    const u = create(WorkspaceHasOpenChildrenSchema, {
      children: [{ id: "c1", dir: "/w/c" }],
    });
    // Act / Assert
    expect(() =>
      mergeHasOpenChildrenSentence(u, "MergeWorkspaceError.has_open_children"),
    ).toThrow(MalformedView);
  });

  it("refuses a refusal that names no child", () => {
    // Arrange
    const u = openChildren([]);
    // Act / Assert
    expect(() =>
      mergeHasOpenChildrenSentence(u, "MergeWorkspaceError.has_open_children"),
    ).toThrow(MalformedView);
  });
});

describe("parentNotOpenSentence", () => {
  it.each([
    {
      name: "a backlogged parent is to be shown first",
      state: { case: "backlogged", value: {} } as const,
      want: "reopen refused: its parent parent-ws is backlogged; show the parent first",
    },
    {
      name: "a finished parent is to be reopened first",
      state: { case: "finished", value: {} } as const,
      want: "reopen refused: its parent parent-ws is finished; reopen the parent first",
    },
    {
      name: "a finishing parent's queued merge is named",
      state: { case: "finishing", value: {} } as const,
      want: "reopen refused: its parent parent-ws finishes once its queued merge lands",
    },
  ])("$name", ({ state, want }) => {
    // Arrange
    const u = parentNotOpen(state);
    // Act
    const said = parentNotOpenSentence(
      u,
      "OpenWorkspaceError.parent_not_open",
      "reopen",
    );
    // Assert
    expect(said).toBe(want);
  });

  it("refuses a refusal whose state is unset", () => {
    // Arrange
    const u = parentNotOpen(undefined);
    // Act / Assert
    expect(() =>
      parentNotOpenSentence(u, "OpenWorkspaceError.parent_not_open", "reopen"),
    ).toThrow(MalformedView);
  });

  it("refuses a refusal with no parent", () => {
    // Arrange
    const u = create(WorkspaceParentNotOpenSchema, {
      state: { case: "backlogged", value: {} },
    });
    // Act / Assert
    expect(() =>
      parentNotOpenSentence(u, "OpenWorkspaceError.parent_not_open", "reopen"),
    ).toThrow(MalformedView);
  });
});

describe("repositoryLeadSentence", () => {
  it("names the refused gesture and says folding the repository puts the lead away", () => {
    expect(repositoryLeadSentence("hide")).toBe(
      "hide refused: this is the repository's lead, which always stays open; fold the repository to put it away",
    );
  });
});
