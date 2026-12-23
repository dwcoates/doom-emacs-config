/**
 * engine/transcript-repair.ts — give an errored tool result with no content the
 * words the API requires, before the vendor reads the transcript.
 *
 * THE API REFUSES AN ERRORED `tool_result` WITH EMPTY CONTENT, and the block is
 * in the history, so every later turn of that conversation fails with it. A
 * denial with no typed reason wrote exactly such a block (2026-12-22), and a
 * conversation holding one stays broken until the block is filled in here.
 *
 * ONLY THE POISONED LINES ARE REWRITTEN; every other line keeps its bytes. The
 * `api-request-blob` records hold copies of the same block and are left as they
 * are: they carry no uuid, so a resume's chain never includes them (measured
 * 2026-12-22 against the shipped CLI, resuming a transcript that held one).
 */
import { existsSync, readdirSync } from "node:fs";
import path from "node:path";
import { bindLog } from "../log.js";

import { DENIED_WITHOUT_REASON } from "./deny-result.js";
import { rewriteTranscript, sessionDirOf } from "./transcript-rewrite.js";

const LOGGER = bindLog("shim.engine.transcript-repair", { component: "shim-engine-transcript-repair", operation: "shim.engine.repair_transcript" });

/** One block given its text: the line it sits on (1-based) and the call it answers. */
export interface FilledResult {
  readonly line: number;
  readonly toolUseId: string;
}

/** Content the API reads as empty: none, blank text, or only blank text blocks. */
function isEmptyContent(content: unknown): boolean {
  if (content === undefined || content === null) return true;
  if (typeof content === "string") return content.trim() === "";
  if (!Array.isArray(content)) return false;
  return content.every((block: unknown) => {
    const { type, text } = (block ?? {}) as { type?: unknown; text?: unknown };
    return type === "text" && typeof text === "string" && text.trim() === "";
  });
}

/** The transcript text with every empty errored tool result given its words. */
export function fillEmptyErrorResults(text: string): { text: string; changes: FilledResult[] } {
  const changes: FilledResult[] = [];
  const lines = text.split("\n").map((line, at) => {
    if (line.trim() === "") return line;
    let record: { type?: unknown; message?: { content?: unknown } };
    try {
      record = JSON.parse(line) as typeof record;
    } catch {
      // A half-written line is what a killed CLI leaves; the vendor's own
      // reader skips it, so it holds nothing the API will be sent.
      return line;
    }
    const content = record.message?.content;
    if (record.type !== "user" || !Array.isArray(content)) return line;
    let filled = false;
    for (const block of content as Array<Record<string, unknown>>) {
      if (block["type"] !== "tool_result" || block["is_error"] !== true || !isEmptyContent(block["content"])) continue;
      block["content"] = DENIED_WITHOUT_REASON;
      changes.push({ line: at + 1, toolUseId: String(block["tool_use_id"]) });
      filled = true;
    }
    return filled ? JSON.stringify(record) : line;
  });
  return { text: lines.join("\n"), changes };
}

/**
 * Repair a conversation's transcript and its subagents' (a resume reads theirs
 * too). The caller guarantees no vendor process holds them. `backup` is the
 * conversation's transcript backup, carried with it (subagents' transcripts are
 * never backed up). A transcript that
 * is not there is left to the resume that will refuse it. A file that cannot be
 * rewritten throws: resuming it would only fail every turn.
 */
export function repairEmptyErrorResults(transcript: string, backup: string): void {
  if (!existsSync(transcript)) return;
  const sessionDir = sessionDirOf(transcript);
  const beside = existsSync(sessionDir) ? readdirSync(sessionDir, { recursive: true, encoding: "utf8" }) : [];
  const subagents = beside.filter((name) => name.endsWith(".jsonl")).map((name) => path.join(sessionDir, name));
  for (const file of [transcript, ...subagents]) {
    let filled: FilledResult[];
    try {
      filled = rewriteTranscript(file, file === transcript ? backup : null, fillEmptyErrorResults);
    } catch (err) {
      LOGGER.error(
        { transcript: file, backup: file === transcript ? backup : "", cause: err instanceof Error ? err.message : String(err) },
        "the transcript could not be checked and repaired before its resume",
      );
      throw err;
    }
    if (filled.length === 0) continue;
    LOGGER.info(
      {
        transcript: file,
        repaired: filled.length,
        lines: filled.map((each) => each.line),
        tool_use_ids: filled.map((each) => each.toolUseId),
      },
      "gave errored tool results with empty content the text the API requires",
    );
  }
}
