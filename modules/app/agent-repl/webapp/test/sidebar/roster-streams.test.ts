// @vitest-environment jsdom
/**
 * THE CLIENT'S COPY OF THE ROSTER (src/sidebar/roster-streams.ts): a whole
 * push replaces the copy, a change replaces the streams and the rows it
 * carries and leaves the rest as held, and a change that does not apply to the
 * revision held is a gap the stream is reopened on.
 */
import { afterEach, describe, expect, it } from "vitest";
import { create, equals } from "@bufbuild/protobuf";
import {
  RosterPushChangeSchema,
  RosterPushSchema,
  WorkspaceRosterSchema,
  type RosterRow,
} from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { WatchWorkspaceRosterResponseSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_watch_workspace_roster_pb";
import { resetLoggingForTests } from "../../src/log.js";
import { MalformedView, UnknownPushArm } from "../../src/rpc/malformed.js";
import {
  applyOrReopen,
  carriedStreams,
  changedStreams,
  createRosterIntake,
  rosterPushOf,
  RosterGap,
  type RosterStreams,
} from "../../src/sidebar/roster-streams.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";
import { mergeQueueBand, mergingHead, pushOf, queueGroup, repoSection, roster, row } from "./harness.js";

afterEach(() => {
  resetLoggingForTests();
});

/** Every stream as of revision 1. */
const first = () => roster({ revision: 1n, repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1" })] })] });

/** The names of every member row of STREAMS' first repository's space, in order. */
const namesOf = (streams: RosterStreams): string[] =>
  (streams.workspaces.repository?.spaces[0]?.children ?? []).map((member) => member.row?.name?.text ?? "");

/** A change at REVISION to the push at BASE carrying ROWS and, when given, a new TREE. */
const changeOf = (revision: bigint, base: bigint, rows: RosterRow[], tree?: RosterStreams["workspaces"]) =>
  create(RosterPushSchema, {
    revision,
    ...(tree !== undefined ? { workspaces: tree } : {}),
    rows,
    basis: { case: "change", value: create(RosterPushChangeSchema, { baseRevision: base }) },
  });

/** A first push of two rows, ws-1 named "one" and ws-2 named "two". */
const firstOfTwo = () =>
  roster({ revision: 1n, repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1", name: "one" }), row({ id: "ws-2", name: "two" })] })] });

describe("createRosterIntake", () => {
  it("holds every stream of a whole push, its tree joined with its rows", () => {
    // Arrange
    const intake = createRosterIntake();
    const streams = first();
    // Act
    const held = intake.apply(pushOf(streams));
    // Assert
    expect(equals(WorkspaceRosterSchema, held.workspaces, streams.workspaces)).toBe(true);
    expect([held.mergeQueue === streams.mergeQueue, held.recentlyMerged === streams.recentlyMerged, held.closed === streams.closed]).toEqual([true, true, true]);
  });

  it("replaces a stream a change carries with that change's snapshot", () => {
    // Arrange
    const intake = createRosterIntake();
    intake.apply(pushOf(first()));
    const next = roster({ revision: 2n, mergeQueue: mergeQueueBand([queueGroup({ id: "repo-1", queue: { head: mergingHead("w1") } })]) });
    // Act
    const held = intake.apply(pushOf(next, ["merge_queue"]));
    // Assert
    expect(held.mergeQueue).toBe(next.mergeQueue);
  });

  it("keeps the very snapshot of every stream and the very tree a change leaves out", () => {
    // Arrange
    const intake = createRosterIntake();
    const before = intake.apply(pushOf(first()));
    // Act
    const held = intake.apply(pushOf(roster({ revision: 2n }), ["merge_queue"]));
    // Assert
    expect([held.workspaces === before.workspaces, held.recentlyMerged === before.recentlyMerged, held.closed === before.closed]).toEqual([true, true, true]);
  });

  it("answers the push's revision", () => {
    const intake = createRosterIntake();
    intake.apply(pushOf(first()));
    expect(intake.apply(pushOf(roster({ revision: 9n }), ["closed"], 1n)).revision).toBe(9n);
  });

  it("replaces one row's content from a change carrying that row alone, leaving every other row the very object", () => {
    // Arrange
    const intake = createRosterIntake();
    const before = intake.apply(pushOf(firstOfTwo()));
    // Act
    const held = intake.apply(changeOf(2n, 1n, [row({ id: "ws-2", name: "two renamed" })]));
    // Assert
    expect(namesOf(held)).toEqual(["one", "two renamed"]);
    const entries = (s: RosterStreams) => s.workspaces.repository?.spaces[0]?.children ?? [];
    expect(entries(held)[0]).toBe(entries(before)[0]);
    expect(held.mergeQueue).toBe(before.mergeQueue);
  });

  it("joins a change's new tree with the rows held and the rows it carries", () => {
    // Arrange
    const intake = createRosterIntake();
    intake.apply(pushOf(firstOfTwo()));
    const grown = roster({
      revision: 2n,
      repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-2", name: "two" }), row({ id: "ws-3", name: "three" }), row({ id: "ws-1", name: "one" })] })],
    });
    const wire = pushOf(grown, ["workspaces"], 1n);
    const carriedOnlyNew = create(RosterPushSchema, { ...wire, rows: wire.rows.filter((r) => r.workspace?.workspace?.id === "ws-3") });
    // Act
    const held = intake.apply(carriedOnlyNew);
    // Assert
    expect(namesOf(held)).toEqual(["two", "three", "one"]);
  });

  it("refuses a whole push missing a stream as a malformed view naming what it lacks", () => {
    // Arrange
    const intake = createRosterIntake();
    const whole = create(RosterPushSchema, { ...pushOf(first()), mergeQueue: undefined, recentlyMerged: undefined });
    // Act
    const act = () => intake.apply(whole);
    // Assert
    expect(act).toThrow(
      new MalformedView(
        "WatchWorkspaceRosterResponse.streams",
        "a whole push carries every stream; revision 1 lacks recently_merged",
      ),
    );
  });

  it("applies a whole push that leaves the merge queue stream out, which the next build stops sending", () => {
    // Arrange
    const intake = createRosterIntake();
    const whole = create(RosterPushSchema, { ...pushOf(first()), mergeQueue: undefined });
    // Act
    const held = intake.apply(whole);
    // Assert
    expect([held.mergeQueue, held.revision]).toEqual([undefined, 1n]);
  });

  it("refuses a push that states no basis as a malformed view", () => {
    const intake = createRosterIntake();
    expect(() => intake.apply(create(RosterPushSchema, { revision: 1n }))).toThrow(MalformedView);
  });

  it("refuses a whole push listing a workspace no row carries, keeping nothing", () => {
    // Arrange
    const intake = createRosterIntake();
    const whole = pushOf(firstOfTwo());
    const short = create(RosterPushSchema, { ...whole, rows: whole.rows.filter((one) => one.workspace?.workspace?.id !== "ws-1") });
    // Act
    const act = () => intake.apply(short);
    // Assert
    expect(act).toThrow(MalformedView);
    expect(act).toThrow(/ws-1/);
    expect(intake.latest()).toBeNull();
  });

  it("refuses a change carrying a row its tree does not list, keeping the roster held", () => {
    // Arrange
    const intake = createRosterIntake();
    const before = intake.apply(pushOf(firstOfTwo()));
    // Act
    const act = () => intake.apply(changeOf(2n, 1n, [row({ id: "ws-ghost", name: "ghost" })]));
    // Assert
    expect(act).toThrow(/ws-ghost/);
    expect(intake.latest()).toBe(before);
  });

  it("refuses a change whose new tree lists a workspace no row carries", () => {
    // Arrange
    const intake = createRosterIntake();
    intake.apply(pushOf(firstOfTwo()));
    const grown = roster({ revision: 2n, repos: [repoSection({ id: "repo-1", rows: [row({ id: "ws-1", name: "one" }), row({ id: "ws-9", name: "nine" })] })] });
    const wire = pushOf(grown, ["workspaces"], 1n);
    // Act
    const act = () => intake.apply(create(RosterPushSchema, { ...wire, rows: [] }));
    // Assert
    expect(act).toThrow(/ws-9/);
  });

  it("keeps nothing of a whole push it refused, and takes the next change as a gap", () => {
    const intake = createRosterIntake();
    expect(() => intake.apply(create(RosterPushSchema, { ...pushOf(first()), closed: undefined }))).toThrow(MalformedView);
    expect(intake.latest()).toBeNull();
    expect(() => intake.apply(pushOf(roster({ revision: 2n }), ["merge_queue"], 1n))).toThrow(RosterGap);
  });

  it("takes a change whose base is not the revision held as a gap naming all three revisions", () => {
    // Arrange
    const intake = createRosterIntake();
    intake.apply(pushOf(first()));
    // Act
    const act = () => intake.apply(changeOf(7n, 6n, []));
    // Assert
    expect(act).toThrow(RosterGap);
    expect(act).toThrow("the roster change at revision 7 applies to revision 6, and the roster held is revision 1");
    expect(intake.latest()?.revision).toBe(1n);
  });

  it("takes a change first of a subscription as a gap", () => {
    expect(() => createRosterIntake().apply(changeOf(2n, 1n, []))).toThrow(
      "the roster change at revision 2 applies to revision 1, and the roster held is nothing",
    );
  });

  it("takes the next change after a reset as a gap, so a reopened stream starts whole", () => {
    // Arrange
    const intake = createRosterIntake();
    intake.apply(pushOf(first()));
    // Act
    intake.reset();
    // Assert
    expect(() => intake.apply(changeOf(2n, 1n, []))).toThrow(RosterGap);
  });

  it("logs each push it applies with its basis, the streams it carried and its rows", async () => {
    // Arrange
    const intake = createRosterIntake();
    intake.apply(pushOf(first()));
    const capture = captureLogRecords("debug");
    // Act
    intake.apply(pushOf(roster({ revision: 2n }), ["closed"], 1n));
    // Assert
    const record = await forwardedRecord(capture, "sidebar.roster-push");
    expect(record.context).toMatchObject({ revision: "2", carried: ["closed"], basis: "change", rows: 0 });
  });
});

describe("applyOrReopen", () => {
  it("answers the streams a push applied to and reopens nothing", () => {
    // Arrange
    const intake = createRosterIntake();
    let reopened = 0;
    // Act
    const streams = applyOrReopen(intake, pushOf(first()), () => (reopened += 1));
    // Assert
    expect([streams?.revision, reopened]).toEqual([1n, 0]);
  });

  it("answers null for a gap, files it at error and opens the stream again", async () => {
    // Arrange
    const intake = createRosterIntake();
    intake.apply(pushOf(first()));
    let reopened = 0;
    const capture = captureLogRecords("error");
    // Act
    const streams = applyOrReopen(intake, changeOf(5n, 4n, []), () => (reopened += 1));
    // Assert
    expect([streams, reopened]).toEqual([null, 1]);
    const record = await forwardedRecord(capture, "sidebar.roster-gap");
    expect(record.context).toMatchObject({ revision: "5", base_revision: "4", held_revision: "1" });
  });

  it("lets a malformed push through for the stream pipeline to file", () => {
    const intake = createRosterIntake();
    expect(() => applyOrReopen(intake, create(RosterPushSchema, { revision: 1n }), () => undefined)).toThrow(MalformedView);
  });
});

describe("carriedStreams", () => {
  it.each([
    { name: "names every stream a whole push carries", only: undefined, want: ["workspaces", "merge_queue", "recently_merged", "closed"] },
    { name: "names only the streams a partial push carries", only: ["recently_merged"] as const, want: ["recently_merged"] },
    { name: "names nothing for a push carrying no stream", only: [] as const, want: [] },
  ])("$name", ({ only, want }) => {
    expect(carriedStreams(pushOf(first(), only))).toEqual(want);
  });
});

describe("changedStreams", () => {
  it("names every stream before anything was drawn", () => {
    expect(changedStreams(null, first())).toEqual(["workspaces", "merge_queue", "recently_merged", "closed"]);
  });

  it("names only the streams whose snapshot was replaced", () => {
    const before = first();
    const after = { ...before, revision: 2n, closed: roster().closed };
    expect(changedStreams(before, after)).toEqual(["closed"]);
  });

  it("names a stream replaced by an equal snapshot, since snapshots are compared by identity", () => {
    const before = first();
    expect(changedStreams(before, { ...before, workspaces: first().workspaces })).toEqual(["workspaces"]);
  });
});

describe("rosterPushOf", () => {
  it("answers the push a streams frame carries", () => {
    const push = pushOf(first());
    expect(rosterPushOf(create(WatchWorkspaceRosterResponseSchema, { push: { case: "streams", value: push } }))).toBe(push);
  });

  it("refuses a frame whose push sets no arm as a malformed view", () => {
    expect(() => rosterPushOf(create(WatchWorkspaceRosterResponseSchema, {}))).toThrow(MalformedView);
  });

  it("skips the ending arm as forward-compat skew, never reaching a draw", () => {
    expect(() => rosterPushOf(create(WatchWorkspaceRosterResponseSchema, { push: { case: "ending", value: {} } }))).toThrow(UnknownPushArm);
  });
});
