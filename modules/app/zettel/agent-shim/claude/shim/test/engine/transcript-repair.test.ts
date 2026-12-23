import { chmodSync, mkdirSync, readFileSync, statSync, writeFileSync } from "node:fs";
import path from "node:path";
import { describe, expect, it } from "vitest";
import { DENIED_WITHOUT_REASON } from "../../src/engine/deny-result.js";
import { fillEmptyErrorResults, repairEmptyErrorResults } from "../../src/engine/transcript-repair.js";
import { logRecordsSince, logSinkMark } from "../log-records.js";
import { testTempDir } from "../temp-dir.js";

/** A `user` record answering one call, as the vendor files it. */
function resultLine(content: unknown, isError = true, toolUseId = "toolu_1"): string {
  return JSON.stringify({
    type: "user",
    uuid: `u-${toolUseId}`,
    message: { role: "user", content: [{ type: "tool_result", tool_use_id: toolUseId, is_error: isError, content }] },
    toolDenialKind: "permission-rule",
  });
}

/** The api-request-blob copy of a poisoned block: no uuid, spaced oddly on purpose. */
const BLOB =
  '{"type":"api-request-blob", "hash":"h","message":{"role":"user","content":[{"type":"tool_result","tool_use_id":"toolu_1","is_error":true,"content":""}]}}';

function transcript(lines: string[]): string {
  const made = path.join(testTempDir("shim-repair-"), "s.jsonl");
  writeFileSync(made, `${lines.join("\n")}\n`);
  return made;
}

function repairRecords(mark: number): ReturnType<typeof logRecordsSince> {
  return logRecordsSince(mark).filter((record) => record.operation === "shim.engine.repair_transcript");
}

describe("fillEmptyErrorResults", () => {
  it.each([
    ["an empty string", ""],
    ["a blank string", "  "],
    ["an empty block list", []],
    ["a blank text block", [{ type: "text", text: "" }]],
    ["no content at all", undefined],
  ])("fills an errored result holding %s", (_name, content) => {
    const filled = fillEmptyErrorResults(resultLine(content));

    expect([filled.text, filled.changes]).toEqual([resultLine(DENIED_WITHOUT_REASON), [{ line: 1, toolUseId: "toolu_1" }]]);
  });

  it.each([
    ["an errored result with words", resultLine("boom")],
    ["an errored result with an image", resultLine([{ type: "image" }])],
    ["a successful result with no output", resultLine("", false)],
    ["a half-written line", '{"type":"user","mess'],
    ["an api-request-blob copy", BLOB],
  ])("leaves %s byte-identical", (_name, line) => {
    expect(fillEmptyErrorResults(line)).toEqual({ text: line, changes: [] });
  });
});

describe("repairEmptyErrorResults", () => {
  it("rewrites only the poisoned record of a poisoned transcript", () => {
    // Arrange: lines no re-serialization would reproduce, around the poison.
    const before = '{"type":"assistant", "uuid":"a-1"}';
    const file = transcript([before, resultLine(""), BLOB]);

    // Act.
    repairEmptyErrorResults(file, `${file}.backup`);

    // Assert.
    expect(readFileSync(file, "utf8")).toBe(`${[before, resultLine(DENIED_WITHOUT_REASON), BLOB].join("\n")}\n`);
  });

  it("logs what it repaired", () => {
    const file = transcript([resultLine("")]);
    const mark = logSinkMark();

    repairEmptyErrorResults(file, `${file}.backup`);

    expect(repairRecords(mark).map((record) => [record.level, record.context["lines"], record.context["tool_use_ids"]])).toEqual([
      ["info", [1], ["toolu_1"]],
    ]);
  });

  it("carries the conversation's backup with the repair", () => {
    // Arrange.
    const file = transcript([resultLine("")]);
    writeFileSync(`${file}.backup`, readFileSync(file));

    // Act.
    repairEmptyErrorResults(file, `${file}.backup`);

    // Assert.
    expect(readFileSync(`${file}.backup`, "utf8")).toBe(readFileSync(file, "utf8"));
  });

  it("repairs a subagent's transcript beside the conversation's", () => {
    // Arrange.
    const file = transcript([resultLine("done", false)]);
    const sub = path.join(file.slice(0, -".jsonl".length), "subagents", "agent-a.jsonl");
    mkdirSync(path.dirname(sub), { recursive: true });
    writeFileSync(sub, resultLine(""));

    // Act.
    repairEmptyErrorResults(file, `${file}.backup`);

    // Assert.
    expect(readFileSync(sub, "utf8")).toBe(resultLine(DENIED_WITHOUT_REASON));
  });

  it("does not write or log for a clean transcript", () => {
    // Arrange.
    const file = transcript([resultLine("boom"), BLOB]);
    const text = readFileSync(file, "utf8");
    const inode = statSync(file).ino;
    const mark = logSinkMark();

    // Act.
    repairEmptyErrorResults(file, `${file}.backup`);

    // Assert.
    expect([readFileSync(file, "utf8"), statSync(file).ino, repairRecords(mark)]).toEqual([text, inode, []]);
  });

  it("leaves an absent transcript to the resume that refuses it", () => {
    expect(() => repairEmptyErrorResults(path.join(testTempDir("shim-repair-"), "none.jsonl"), "none.backup")).not.toThrow();
  });

  it("fails hard and logs when the repair cannot be written, leaving the transcript as it was", () => {
    // Arrange: a directory no staged file can be created in.
    const file = transcript([resultLine("")]);
    const text = readFileSync(file, "utf8");
    chmodSync(path.dirname(file), 0o500);
    const mark = logSinkMark();

    try {
      // Act, assert.
      expect(() => repairEmptyErrorResults(file, `${file}.backup`)).toThrow(/EACCES/);
      expect([readFileSync(file, "utf8"), repairRecords(mark).map((record) => [record.level, record.context["transcript"]])]).toEqual([
        text,
        [["error", file]],
      ]);
    } finally {
      chmodSync(path.dirname(file), 0o700);
    }
  });
});
