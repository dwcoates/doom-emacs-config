import { create } from "@bufbuild/protobuf";
import { chmodSync, existsSync, mkdirSync, readdirSync, readFileSync, writeFileSync } from "node:fs";
import path from "node:path";
import { describe, expect, it, vi } from "vitest";

import {
  forkableRecords,
  forkSession,
  importParent,
  recordOfToken,
  removeImport,
  openerPlace,
  resolveUpTo,
  type ForkVendorSession,
  remapForkedCompactBoundaries,
  repairForkedTranscript,
} from "../../src/engine/fork-session.js";
import { createAgentIdentityStore } from "../../src/engine/identity.js";
import { forkFakeSession } from "../../src/fake/fork.js";
import { workspaceLockKey } from "../../src/locks.js";
import { shimv1 } from "../../src/proto.js";
import { logRecordsSince, logSinkMark } from "../log-records.js";
import { testTempDir } from "../temp-dir.js";
import { sequentialIds, writeTranscript } from "../vendor-transcript.js";
import { projectDir, transcriptPath } from "../../src/engine/vendor-paths.js";

const PARENT_ID = "11111111-1111-4111-8111-111111111111";
const PARENT_DIR = "/repo/parent";
const CHILD_DIR = "/repo/child";

function whole(): shimv1.ForkPoint {
  return create(shimv1.ForkPointSchema, { extent: { case: "whole", value: create(shimv1.ForkPointWholeSchema, {}) } });
}

function throughRecord(uuid: string): shimv1.ForkPoint {
  return create(shimv1.ForkPointSchema, {
    extent: {
      case: "throughRecord",
      value: create(shimv1.ForkPointThroughRecordSchema, { record: create(shimv1.ForkRecordTokenSchema, { value: uuid }) }),
    },
  });
}

function beforeRecord(uuid: string): shimv1.ForkPoint {
  return create(shimv1.ForkPointSchema, {
    extent: {
      case: "beforeRecord",
      value: create(shimv1.ForkPointBeforeRecordSchema, { record: create(shimv1.ForkRecordTokenSchema, { value: uuid }) }),
    },
  });
}

/** A parent transcript of three chained records and one unchained metadata line. */
function writeParent(configDir: string): string {
  const lines = [
    { type: "user", uuid: "u1", parentUuid: null, message: { role: "user", content: "hello" } },
    { type: "ai-title", aiTitle: "a title" },
    { type: "assistant", uuid: "a1", parentUuid: "u1", message: { role: "assistant", content: [{ type: "text", text: "hi" }] } },
    { type: "user", uuid: "u2", parentUuid: "a1", message: { role: "user", content: "again" } },
  ];
  return writeTranscript(configDir, PARENT_DIR, PARENT_ID, lines);
}

/** The directories a fork needs, with the parent's book persisted unless asked otherwise. */
async function fixture(options: { book?: boolean } = {}): Promise<{ configDir: string; stateDir: string }> {
  const configDir = testTempDir("fork-config-");
  const stateDir = testTempDir("fork-state-");
  if (options.book !== false) await createAgentIdentityStore(stateDir, workspaceLockKey(PARENT_DIR)).write("book-original");
  return { configDir, stateDir };
}

/** A `queued_command` attachment: the vendor's filing of a send folded in mid-turn. */
function queuedCommand(uuid: string, source: string | undefined): Record<string, unknown> {
  return { type: "attachment", uuid, attachment: { type: "queued_command", commandMode: "prompt", ...(source === undefined ? {} : { source_uuid: source }) } };
}

describe("forkableRecords", () => {
  /** Write `lines` as a transcript and read its forkable records. */
  function read(lines: readonly string[]): ReturnType<typeof forkableRecords> {
    const file = path.join(testTempDir("fork-records-"), "t.jsonl");
    writeFileSync(file, [...lines, ""].join("\n"));
    return forkableRecords(file);
  }

  it("answers the vendor's message records in file order, skipping metadata and torn lines", () => {
    // Arrange, Act
    const records = read([
      JSON.stringify({ type: "user", uuid: "u1" }),
      JSON.stringify({ type: "last-prompt", uuid: "meta" }),
      "{not json",
      JSON.stringify({ type: "progress", uuid: "p1" }),
      JSON.stringify({ type: "attachment", uuid: "" }),
      JSON.stringify({ type: "system", uuid: "s1" }),
    ]);

    // Assert
    expect(records).toEqual([{ uuid: "u1" }, { uuid: "p1" }, { uuid: "s1" }]);
  });

  it.each([
    { name: "a queued command carries the send it files", line: queuedCommand("q1", "send-1"), expected: [{ uuid: "q1", queuedSend: "send-1" }] },
    { name: "a queued command with no source files no send", line: queuedCommand("q1", undefined), expected: [{ uuid: "q1" }] },
    { name: "another attachment files no send", line: { type: "attachment", uuid: "h1", attachment: { type: "hook_success", source_uuid: "send-1" } }, expected: [{ uuid: "h1" }] },
    { name: "a user record files no send of its own", line: { type: "user", uuid: "u1", attachment: { type: "queued_command", source_uuid: "send-1" } }, expected: [{ uuid: "u1" }] },
  ])("$name", ({ line, expected }) => {
    // Arrange, Act
    const records = read([JSON.stringify(line)]);

    // Assert
    expect(records).toEqual(expected);
  });
});

describe("recordOfToken", () => {
  it.each([
    { name: "a send filed as a record of its own is that record", records: [{ uuid: "u1" }, { uuid: "send-1" }], expected: "send-1" },
    { name: "a send folded in mid-turn is its queued command", records: [{ uuid: "u1" }, { uuid: "q1", queuedSend: "send-1" }], expected: "q1" },
    { name: "a repeated queued-command line is still one record", records: [{ uuid: "q1", queuedSend: "send-1" }, { uuid: "a1" }, { uuid: "q1", queuedSend: "send-1" }], expected: "q1" },
    { name: "a send filed nowhere is absent", records: [{ uuid: "u1" }, { uuid: "q1", queuedSend: "send-2" }], expected: undefined },
  ])("$name", ({ records, expected }) => {
    // Act
    const record = recordOfToken(records, "send-1");

    // Assert
    expect(record).toBe(expected);
  });

  it.each([
    { name: "filed both as its own record and as a queued command", records: [{ uuid: "send-1" }, { uuid: "q1", queuedSend: "send-1" }], error: /filed both as a record of its own and as the queued command q1/ },
    { name: "filed as two distinct queued commands", records: [{ uuid: "q1", queuedSend: "send-1" }, { uuid: "q2", queuedSend: "send-1" }], error: /filed as 2 distinct queued commands: q1, q2/ },
  ])("fails hard on a send $name", ({ records, error }) => {
    // Act / Assert
    expect(() => recordOfToken(records, "send-1")).toThrow(error);
  });
});

describe("openerPlace", () => {
  const chain = [{ uuid: "u1" }, { uuid: "a1" }, { uuid: "q1", queuedSend: "send-1" }];
  it.each([
    { name: "an opener the transcript does not hold is absent", token: "missing", expected: { kind: "absent" } },
    { name: "the transcript's first record is first", token: "u1", expected: { kind: "first" } },
    { name: "a later opener follows the record before it", token: "a1", expected: { kind: "after", previous: "u1" } },
    { name: "a send folded in as a queued command follows the record before that command", token: "send-1", expected: { kind: "after", previous: "a1" } },
  ])("$name", ({ token, expected }) => {
    // Act
    const place = openerPlace(chain, token);

    // Assert
    expect(place).toEqual(expected);
  });
});

describe("resolveUpTo", () => {
  const chain = [{ uuid: "u1" }, { uuid: "a1" }, { uuid: "u2" }];
  const folded = [{ uuid: "u1" }, { uuid: "a1" }, { uuid: "q1", queuedSend: "send-1" }, { uuid: "a2" }];
  it.each([
    { name: "whole forks everything", records: chain, point: whole(), expected: { kind: "ok", upTo: undefined } },
    { name: "through a present record ends on it", records: chain, point: throughRecord("a1"), expected: { kind: "ok", upTo: "a1" } },
    { name: "before a present opener ends on the record before it", records: chain, point: beforeRecord("u2"), expected: { kind: "ok", upTo: "a1" } },
    { name: "through a send folded in mid-turn ends on its queued command", records: folded, point: throughRecord("send-1"), expected: { kind: "ok", upTo: "q1" } },
    { name: "before a send folded in mid-turn ends on the record before its queued command", records: folded, point: beforeRecord("send-1"), expected: { kind: "ok", upTo: "a1" } },
  ])("$name", ({ records, point, expected }) => {
    // Act
    const resolved = resolveUpTo(records, point);

    // Assert
    expect(resolved).toEqual(expected);
  });

  it.each([
    { name: "through an absent record", point: throughRecord("missing"), detail: "missing" },
    { name: "before an absent opener", point: beforeRecord("missing"), detail: "missing" },
    { name: "before the very first record", point: beforeRecord("u1"), detail: "no finished turn precedes it" },
  ])("refuses $name", ({ point, detail }) => {
    // Act
    const resolved = resolveUpTo(chain, point);

    // Assert
    expect(resolved.kind).toBe("absent");
    expect(resolved.kind === "absent" ? resolved.detail : "").toContain(detail);
  });

  it("throws on a point with no extent, which the validator never lets through", () => {
    // Act / Assert
    expect(() => resolveUpTo(chain, create(shimv1.ForkPointSchema, {}))).toThrow(/no extent/);
  });
});

describe("forkSession", () => {
  it("forks through the vendor and files the fork under this shim's directory", async () => {
    // Arrange
    const { configDir, stateDir } = await fixture();
    writeParent(configDir);
    const fork: ForkVendorSession = (spec) => Promise.resolve(forkFakeSession(configDir, spec, sequentialIds()));
    const mark = logSinkMark();

    // Act
    const outcome = await forkSession(
      { configDir, stateDir, cwd: CHILD_DIR, forkVendorSession: fork },
      { parentVendorSessionId: PARENT_ID, parentWorkspaceDir: PARENT_DIR, parentAccountRoot: configDir, point: throughRecord("a1") },
    );

    // Assert
    expect(outcome).toEqual({ kind: "forked", vendorSessionId: "id-1", parentBook: "book-original" });
    expect(existsSync(transcriptPath(configDir, CHILD_DIR, "id-1"))).toBe(true);
    expect(existsSync(transcriptPath(configDir, PARENT_DIR, "id-1"))).toBe(false);
    expect(forkRecordsSince(mark)).toMatchObject([
      { level: "info", context: { vendor_session_id: "id-1", up_to: "a1", parent_book: "book-original" } },
    ]);
  });

  it("forks through a send folded in mid-turn, cutting at the queued command the vendor filed it as", async () => {
    // Arrange: the newest concluded turn ended on a mid-turn send, which the
    // vendor filed as a queued command sourcing the send's client uuid (the
    // 2026-10-15 refusal: 7a249645… filed as 05d1e772…).
    const { configDir, stateDir } = await fixture();
    writeTranscript(configDir, PARENT_DIR, PARENT_ID, [
      { type: "user", uuid: "u1", parentUuid: null, message: { role: "user", content: "hello" } },
      { type: "assistant", uuid: "a1", parentUuid: "u1", message: { role: "assistant", content: [{ type: "text", text: "hi" }] } },
      { ...queuedCommand("q1", "send-1"), parentUuid: "a1" },
      { type: "assistant", uuid: "a2", parentUuid: "q1", message: { role: "assistant", content: [{ type: "text", text: "noted" }] } },
    ]);
    const fork = vi.fn<ForkVendorSession>((spec) => Promise.resolve(forkFakeSession(configDir, spec, sequentialIds())));

    // Act
    const outcome = await forkSession(
      { configDir, stateDir, cwd: CHILD_DIR, forkVendorSession: fork },
      { parentVendorSessionId: PARENT_ID, parentWorkspaceDir: PARENT_DIR, parentAccountRoot: configDir, point: throughRecord("send-1") },
    );

    // Assert
    expect(outcome.kind).toBe("forked");
    expect(fork).toHaveBeenCalledWith({ parentSessionId: PARENT_ID, parentDir: PARENT_DIR, upToMessageId: "q1" });
  });

  it("asks the vendor for the whole transcript when the point is whole", async () => {
    // Arrange
    const { configDir, stateDir } = await fixture();
    writeParent(configDir);
    const fork = vi.fn<ForkVendorSession>(() => {
      writeTranscript(configDir, PARENT_DIR, "forked", [{}]);
      return Promise.resolve("forked");
    });

    // Act
    await forkSession(
      { configDir, stateDir, cwd: CHILD_DIR, forkVendorSession: fork },
      { parentVendorSessionId: PARENT_ID, parentWorkspaceDir: PARENT_DIR, parentAccountRoot: configDir, point: whole() },
    );

    // Assert
    expect(fork).toHaveBeenCalledWith({ parentSessionId: PARENT_ID, parentDir: PARENT_DIR });
  });

  it.each([
    {
      name: "no parent transcript under this account root",
      book: true,
      parent: false,
      point: whole(),
      kind: "unknown_session",
      message: "the fork was refused: no parent transcript under the parent's account root",
      detail: "no transcript at",
    },
    {
      name: "the point's record is not in the parent transcript",
      book: true,
      parent: true,
      point: throughRecord("missing"),
      kind: "record_absent",
      message: "the fork was refused: the fork point is not in the parent transcript",
      detail: "missing",
    },
    {
      name: "the parent workspace has no persisted book",
      book: false,
      parent: true,
      point: whole(),
      kind: "parent_book_unknown",
      message: "the fork was refused: the parent workspace has no persisted book identity",
      detail: "no persisted identity for",
    },
  ])("refuses when $name, never asking the vendor", async ({ book, parent, point, kind, message, detail }) => {
    // Arrange
    const { configDir, stateDir } = await fixture({ book });
    if (parent) writeParent(configDir);
    const fork = vi.fn<ForkVendorSession>();
    const mark = logSinkMark();

    // Act
    const outcome = await forkSession(
      { configDir, stateDir, cwd: CHILD_DIR, forkVendorSession: fork },
      { parentVendorSessionId: PARENT_ID, parentWorkspaceDir: PARENT_DIR, parentAccountRoot: configDir, point },
    );

    // Assert
    expect(outcome.kind).toBe(kind);
    expect(fork).not.toHaveBeenCalled();
    const records = forkRecordsSince(mark);
    expect(records).toMatchObject([
      { level: "error", message, context: { parent_vendor_session_id: PARENT_ID, parent_workspace_dir: PARENT_DIR } },
    ]);
    const context = records[0]?.context as { detail?: string; cause?: string } | undefined;
    expect(context?.detail ?? context?.cause).toContain(detail);
  });

  it("answers vendor_failed with the vendor's words when its fork throws", async () => {
    // Arrange
    const { configDir, stateDir } = await fixture();
    writeParent(configDir);
    const fork: ForkVendorSession = () => Promise.reject(new Error("vendor said no"));
    const mark = logSinkMark();

    // Act
    const outcome = await forkSession(
      { configDir, stateDir, cwd: CHILD_DIR, forkVendorSession: fork },
      { parentVendorSessionId: PARENT_ID, parentWorkspaceDir: PARENT_DIR, parentAccountRoot: configDir, point: whole() },
    );

    // Assert
    expect(outcome).toEqual({ kind: "vendor_failed", detail: "vendor said no" });
    expect(forkRecordsSince(mark)).toMatchObject([
      { level: "error", message: "the fork was refused: the vendor's fork failed", context: { cause: "vendor said no" } },
    ]);
  });

  it("fails hard when the vendor answers an id it wrote no transcript for", async () => {
    // Arrange
    const { configDir, stateDir } = await fixture();
    writeParent(configDir);
    const fork: ForkVendorSession = () => Promise.resolve("never-written");

    // Act / Assert
    await expect(
      forkSession(
        { configDir, stateDir, cwd: CHILD_DIR, forkVendorSession: fork },
        { parentVendorSessionId: PARENT_ID, parentWorkspaceDir: PARENT_DIR, parentAccountRoot: configDir, point: whole() },
      ),
    ).rejects.toThrow(/wrote no/);
  });
});

/** Mint ids id-1, id-2, … so a fork's identities are predictable. */

/** The fork's own records since `mark`: the identity store's reads log too. */
function forkRecordsSince(mark: number): ReturnType<typeof logRecordsSince> {
  return logRecordsSince(mark).filter((record) => record.operation === "shim.engine.fork_session");
}

/** A compacted parent: a summary whose boundary preserves the tail a1 -> u2. */
function writeCompactedParent(configDir: string): string {
  const lines = [
    { type: "user", uuid: "u1", parentUuid: null, message: { role: "user", content: "hello" } },
    { type: "assistant", uuid: "a1", parentUuid: "u1", message: { role: "assistant", content: [{ type: "text", text: "hi" }] } },
    {
      type: "system", subtype: "compact_boundary", uuid: "b1", parentUuid: null, logicalParentUuid: "a1",
      compactMetadata: { trigger: "manual", preservedSegment: { headUuid: "a1", anchorUuid: "s1", tailUuid: "u2" }, preservedMessages: ["a1", "u2"] },
    },
    { type: "user", uuid: "s1", parentUuid: "b1", isCompactSummary: true, message: { role: "user", content: "summary" } },
    { type: "user", uuid: "u2", parentUuid: "s1", message: { role: "user", content: "again" } },
  ];
  return writeTranscript(configDir, PARENT_DIR, PARENT_ID, lines);
}

/** A forked boundary line and the records it was forked with. */
function forkedText(metadata: unknown): string {
  return [
    JSON.stringify({ type: "user", uuid: "f-a1", forkedFrom: { sessionId: PARENT_ID, messageUuid: "a1" } }),
    JSON.stringify({ type: "user", uuid: "f-u2", forkedFrom: { sessionId: PARENT_ID, messageUuid: "u2" } }),
    JSON.stringify({ type: "system", subtype: "compact_boundary", uuid: "f-b1", compactMetadata: metadata, forkedFrom: { sessionId: PARENT_ID, messageUuid: "b1" } }),
    "",
  ].join("\n");
}

describe("remapForkedCompactBoundaries", () => {
  it("points a boundary's preserved segment and messages at the forked records", () => {
    // Arrange
    const text = forkedText({ preservedSegment: { headUuid: "a1", tailUuid: "u2" }, preservedMessages: ["a1", "u2"] });

    // Act
    const out = remapForkedCompactBoundaries(text);

    // Assert
    const boundary = JSON.parse(out.text.split("\n")[2]) as { compactMetadata: unknown };
    expect(boundary.compactMetadata).toEqual({ preservedSegment: { headUuid: "f-a1", tailUuid: "f-u2" }, preservedMessages: ["f-a1", "f-u2"] });
    expect(out.remapped).toBe(4);
  });

  it("leaves every other line's bytes as they were", () => {
    // Arrange
    const text = forkedText({ preservedSegment: { headUuid: "a1" } });

    // Act
    const out = remapForkedCompactBoundaries(text);

    // Assert
    expect(out.text.split("\n").slice(0, 2)).toEqual(text.split("\n").slice(0, 2));
    expect(out.text.endsWith("\n")).toBe(true);
  });

  it("leaves a reference that names no forked record", () => {
    // Arrange
    const text = forkedText({ preservedSegment: { headUuid: "gone" }, trigger: "auto" });

    // Act
    const out = remapForkedCompactBoundaries(text);

    // Assert
    expect(out).toEqual({ text, remapped: 0 });
  });

  it("changes nothing in a transcript with no boundary", () => {
    // Arrange
    const text = `${JSON.stringify({ type: "user", uuid: "f-a1", forkedFrom: { sessionId: PARENT_ID, messageUuid: "a1" } })}\n`;

    // Act
    const out = remapForkedCompactBoundaries(text);

    // Assert
    expect(out).toEqual({ text, remapped: 0 });
  });

  it("refuses a transcript line that is not JSON, the vendor's own output gone wrong", () => {
    // Act / Assert
    expect(() => remapForkedCompactBoundaries("{not json\n")).toThrow();
  });
});

describe("repairForkedTranscript", () => {
  it("rewrites the file with the boundary remapped", () => {
    // Arrange
    const file = writeTranscript(testTempDir("fork-repair-"), CHILD_DIR, "forked", []);
    writeFileSync(file, forkedText({ preservedSegment: { headUuid: "a1" } }));

    // Act
    const remapped = repairForkedTranscript(file);

    // Assert
    expect(remapped).toBe(1);
    expect(readFileSync(file, "utf8")).toContain('"headUuid":"f-a1"');
    expect(readdirSync(path.dirname(file))).toEqual([path.basename(file)]);
  });

  it("leaves the file untouched when nothing needs remapping", () => {
    // Arrange
    const file = writeTranscript(testTempDir("fork-repair-"), CHILD_DIR, "forked", []);
    const text = forkedText({ trigger: "auto" });
    writeFileSync(file, text);

    // Act
    const remapped = repairForkedTranscript(file);

    // Assert
    expect(remapped).toBe(0);
    expect(readFileSync(file, "utf8")).toBe(text);
  });
});

describe("forkSession over a compacted parent", () => {
  it("files a fork whose boundary names the forked records, and records how many it remapped", async () => {
    // Arrange
    const { configDir, stateDir } = await fixture();
    writeCompactedParent(configDir);
    const fork: ForkVendorSession = (spec) => Promise.resolve(forkFakeSession(configDir, spec, sequentialIds()));
    const mark = logSinkMark();

    // Act
    const outcome = await forkSession(
      { configDir, stateDir, cwd: CHILD_DIR, forkVendorSession: fork },
      { parentVendorSessionId: PARENT_ID, parentWorkspaceDir: PARENT_DIR, parentAccountRoot: configDir, point: whole() },
    );

    // Assert: every reference names a record of the fork, none the parent's.
    if (outcome.kind !== "forked") throw new Error(`outcome = ${outcome.kind}`);
    const records = readFileSync(transcriptPath(configDir, CHILD_DIR, outcome.vendorSessionId), "utf8")
      .split("\n").filter((line) => line !== "").map((line) => JSON.parse(line) as Record<string, unknown>);
    const uuids = new Set(records.map((record) => record["uuid"]));
    const boundary = records.find((record) => record["subtype"] === "compact_boundary") as { compactMetadata: { preservedSegment: Record<string, string>; preservedMessages: string[] } };
    for (const reference of [...Object.values(boundary.compactMetadata.preservedSegment), ...boundary.compactMetadata.preservedMessages]) {
      expect(uuids.has(reference)).toBe(true);
    }
    expect(forkRecordsSince(mark)).toMatchObject([{ level: "info", context: { boundary_references_remapped: 5 } }]);
  });
});

/** The parent's sibling session directory under `configDir`, holding one subagent transcript. */
function writeParentSessionDir(configDir: string): string {
  const dir = path.join(projectDir(configDir, PARENT_DIR), PARENT_ID, "subagents");
  mkdirSync(dir, { recursive: true });
  writeFileSync(path.join(dir, "agent-x.jsonl"), "{}\n");
  return path.join(projectDir(configDir, PARENT_DIR), PARENT_ID);
}

describe("forkSession across account roots", () => {
  it("imports nothing when the parent is filed under this shim's own root", async () => {
    // Arrange
    const { configDir, stateDir } = await fixture();
    writeParent(configDir);
    const fork = vi.fn<ForkVendorSession>((spec) => Promise.resolve(forkFakeSession(configDir, spec, sequentialIds())));
    const mark = logSinkMark();

    // Act: the same root, spelled with a trailing separator.
    const outcome = await forkSession(
      { configDir, stateDir, cwd: CHILD_DIR, forkVendorSession: fork },
      { parentVendorSessionId: PARENT_ID, parentWorkspaceDir: PARENT_DIR, parentAccountRoot: `${configDir}/`, point: whole() },
    );

    // Assert
    expect(outcome.kind).toBe("forked");
    expect(existsSync(transcriptPath(configDir, PARENT_DIR, PARENT_ID))).toBe(true);
    expect(forkRecordsSince(mark).map((record) => record.message)).toEqual([
      "forked the parent conversation through the vendor and filed it under this workspace",
    ]);
  });

  it("imports the parent and its session directory for the fork, then removes the copy", async () => {
    // Arrange: the parent is filed under another account root.
    const { configDir, stateDir } = await fixture();
    const sourceRoot = testTempDir("fork-source-");
    const source = writeParent(sourceRoot);
    writeParentSessionDir(sourceRoot);
    const copied = transcriptPath(configDir, PARENT_DIR, PARENT_ID);
    const copiedSubagent = path.join(projectDir(configDir, PARENT_DIR), PARENT_ID, "subagents", "agent-x.jsonl");
    const seenAtFork: boolean[] = [];
    const fork: ForkVendorSession = (spec) => {
      seenAtFork.push(existsSync(copied), existsSync(copiedSubagent));
      return Promise.resolve(forkFakeSession(configDir, spec, sequentialIds()));
    };
    const mark = logSinkMark();

    // Act
    const outcome = await forkSession(
      { configDir, stateDir, cwd: CHILD_DIR, forkVendorSession: fork },
      { parentVendorSessionId: PARENT_ID, parentWorkspaceDir: PARENT_DIR, parentAccountRoot: sourceRoot, point: throughRecord("a1") },
    );

    // Assert
    expect(outcome).toEqual({ kind: "forked", vendorSessionId: "id-1", parentBook: "book-original" });
    expect(seenAtFork).toEqual([true, true]);
    expect(existsSync(transcriptPath(configDir, CHILD_DIR, "id-1"))).toBe(true);
    expect(existsSync(projectDir(configDir, PARENT_DIR))).toBe(false);
    expect(existsSync(source)).toBe(true);
    expect(forkRecordsSince(mark)).toMatchObject([
      {
        level: "info",
        message: "imported the parent transcript from its account root into this one for the fork",
        context: { source, destination: copied, parent_account_root: sourceRoot, session_dir_imported: true },
      },
      { level: "info", message: "forked the parent conversation through the vendor and filed it under this workspace" },
      { level: "info", message: "removed the imported parent transcript after the fork", context: { destination: copied } },
    ]);
  });

  it("removes the copy when the vendor's fork of it fails", async () => {
    // Arrange
    const { configDir, stateDir } = await fixture();
    const sourceRoot = testTempDir("fork-source-");
    writeParent(sourceRoot);
    const fork: ForkVendorSession = () => Promise.reject(new Error("vendor said no"));

    // Act
    const outcome = await forkSession(
      { configDir, stateDir, cwd: CHILD_DIR, forkVendorSession: fork },
      { parentVendorSessionId: PARENT_ID, parentWorkspaceDir: PARENT_DIR, parentAccountRoot: sourceRoot, point: whole() },
    );

    // Assert
    expect(outcome).toEqual({ kind: "vendor_failed", detail: "vendor said no" });
    expect(existsSync(projectDir(configDir, PARENT_DIR))).toBe(false);
  });

  it("refuses unknown_session naming the parent's root when the parent is not there", async () => {
    // Arrange: the transcript sits under this shim's root, not the parent's.
    const { configDir, stateDir } = await fixture();
    writeParent(configDir);
    const sourceRoot = testTempDir("fork-source-");
    const fork = vi.fn<ForkVendorSession>();

    // Act
    const outcome = await forkSession(
      { configDir, stateDir, cwd: CHILD_DIR, forkVendorSession: fork },
      { parentVendorSessionId: PARENT_ID, parentWorkspaceDir: PARENT_DIR, parentAccountRoot: sourceRoot, point: whole() },
    );

    // Assert
    expect(outcome).toEqual({ kind: "unknown_session", detail: `no transcript at ${transcriptPath(sourceRoot, PARENT_DIR, PARENT_ID)}` });
    expect(fork).not.toHaveBeenCalled();
  });

  it("refuses import_failed when the destination already holds the parent's transcript, leaving it untouched", async () => {
    // Arrange
    const { configDir, stateDir } = await fixture();
    const sourceRoot = testTempDir("fork-source-");
    const source = writeParent(sourceRoot);
    const destination = writeTranscript(configDir, PARENT_DIR, PARENT_ID, [{ type: "user", uuid: "other" }]);
    const before = readFileSync(destination, "utf8");
    const fork = vi.fn<ForkVendorSession>();
    const mark = logSinkMark();

    // Act
    const outcome = await forkSession(
      { configDir, stateDir, cwd: CHILD_DIR, forkVendorSession: fork },
      { parentVendorSessionId: PARENT_ID, parentWorkspaceDir: PARENT_DIR, parentAccountRoot: sourceRoot, point: whole() },
    );

    // Assert
    expect(outcome).toEqual({ kind: "import_failed", detail: `import ${source} into ${destination}: ${destination} already exists` });
    expect(fork).not.toHaveBeenCalled();
    expect(readFileSync(destination, "utf8")).toBe(before);
    expect(forkRecordsSince(mark)).toMatchObject([
      {
        level: "error",
        message: "the fork was refused: the parent transcript could not be imported into this account root",
        context: { source, destination, cause: `${destination} already exists`, parent_vendor_session_id: PARENT_ID },
      },
    ]);
  });

  it("refuses import_failed when the copy fails part-way, removing what it wrote", async () => {
    // Arrange: a subagent transcript the copy cannot read.
    const { configDir, stateDir } = await fixture();
    const sourceRoot = testTempDir("fork-source-");
    const source = writeParent(sourceRoot);
    const sessionDir = writeParentSessionDir(sourceRoot);
    const unreadable = path.join(sessionDir, "subagents", "agent-x.jsonl");
    chmodSync(unreadable, 0o000);
    const fork = vi.fn<ForkVendorSession>();
    const mark = logSinkMark();

    // Act
    const outcome = await forkSession(
      { configDir, stateDir, cwd: CHILD_DIR, forkVendorSession: fork },
      { parentVendorSessionId: PARENT_ID, parentWorkspaceDir: PARENT_DIR, parentAccountRoot: sourceRoot, point: whole() },
    );
    chmodSync(unreadable, 0o644);

    // Assert
    expect(outcome.kind).toBe("import_failed");
    expect(fork).not.toHaveBeenCalled();
    expect(existsSync(projectDir(configDir, PARENT_DIR))).toBe(false);
    const records = forkRecordsSince(mark);
    expect(records).toMatchObject([
      {
        level: "error",
        context: { source, destination: transcriptPath(configDir, PARENT_DIR, PARENT_ID) },
      },
    ]);
    expect((records[0]?.context as { cause?: string } | undefined)?.cause).toMatch(/EACCES/);
  });
});

describe("importParent", () => {
  it("copies only the transcript when the parent has no session directory", () => {
    // Arrange
    const sourceRoot = testTempDir("fork-source-");
    const destinationRoot = testTempDir("fork-destination-");
    writeParent(sourceRoot);

    // Act
    const outcome = importParent(sourceRoot, destinationRoot, PARENT_DIR, PARENT_ID);

    // Assert
    expect(outcome).toEqual({
      kind: "imported",
      import: { transcript: transcriptPath(destinationRoot, PARENT_DIR, PARENT_ID), createdProjectDir: projectDir(destinationRoot, PARENT_DIR) },
    });
  });

  it("refuses a session directory already at the destination", () => {
    // Arrange
    const sourceRoot = testTempDir("fork-source-");
    const destinationRoot = testTempDir("fork-destination-");
    writeParent(sourceRoot);
    const taken = writeParentSessionDir(destinationRoot);

    // Act
    const outcome = importParent(sourceRoot, destinationRoot, PARENT_DIR, PARENT_ID);

    // Assert
    expect(outcome).toMatchObject({ kind: "failed", cause: `${taken} already exists` });
  });
});

describe("removeImport", () => {
  it("fails hard, logging what it could not remove, when the copy is already gone", () => {
    // Arrange
    const destination = path.join(testTempDir("fork-destination-"), "gone.jsonl");
    const mark = logSinkMark();

    // Act / Assert
    expect(() => removeImport({ transcript: destination }, { parent_vendor_session_id: PARENT_ID })).toThrow(/remove the imported parent transcript/);
    const records = forkRecordsSince(mark);
    expect(records).toMatchObject([
      {
        level: "error",
        message: "the imported parent transcript could not be removed after the fork",
        context: { destination, parent_vendor_session_id: PARENT_ID },
      },
    ]);
    expect((records[0]?.context as { cause?: string } | undefined)?.cause).toMatch(/ENOENT/);
  });
});
