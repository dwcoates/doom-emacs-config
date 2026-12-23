/**
 * engine/transcript-rewrite.ts — the one way the shim edits a vendor transcript
 * in place, and its backup with it.
 *
 * ATOMIC, AND ONLY WHEN SOMETHING CHANGED: the new text is staged beside the
 * file under the file's own mode and renamed over it, so a reader finds the old
 * transcript or the new one and never a partial one. A caller runs this only
 * while no vendor process holds the transcript, or one could append to the file
 * being replaced.
 *
 * THE BACKUP IS CARRIED. The backup (`backup.ts`) takes newer bytes only while
 * it is a prefix of the transcript, so a rewrite that leaves it behind stops it
 * for good. Every caller therefore names the file's backup, and the rewrite
 * brings it into step:
 *   - a backup that was a prefix of the old text becomes the new text;
 *   - a backup an earlier rewrite left behind, which the same edit turns into a
 *     prefix of the new text, gets that edit;
 *   - a backup that differs any other way is damage the shim did not cause, and
 *     is left as the last good copy for `backup.ts` to warn about.
 * THE BACKUP IS WRITTEN FIRST: a shim that dies between the two writes, or
 * cannot write the backup, leaves the transcript unedited, and the next rewrite
 * edits both.
 */
import { existsSync, readFileSync, renameSync, statSync, writeFileSync } from "node:fs";
import { bindLog } from "../log.js";

const LOGGER = bindLog("shim.engine.transcript-rewrite", { component: "shim-engine-transcript-rewrite", operation: "shim.engine.rewrite_transcript" });

/** An edit of a transcript's text, and what it says it changed. */
export type TranscriptEdit<Change> = (text: string) => { text: string; changes: Change[] };

/**
 * Replace `file`'s text with `edit`'s, and answer what it says it changed.
 * Nothing changed: the file is not written. `backup` is the file's backup, or
 * null for a file that is never backed up; it need not exist yet.
 */
export function rewriteTranscript<Change>(file: string, backup: string | null, edit: TranscriptEdit<Change>): Change[] {
  const original = readFileSync(file);
  const edited = edit(original.toString("utf8"));
  const next = edited.changes.length === 0 ? original : Buffer.from(edited.text);
  if (backup !== null && existsSync(backup)) carryBackup(backup, original, next, edit);
  if (edited.changes.length > 0) replace(file, next);
  return edited.changes;
}

/** Bring `backup` into step with a transcript going from `original` to `next`. */
function carryBackup<Change>(backup: string, original: Buffer, next: Buffer, edit: TranscriptEdit<Change>): void {
  const held = readFileSync(backup);
  if (isPrefix(held, next)) return;
  let carried = next;
  if (!isPrefix(held, original)) {
    const own = edit(held.toString("utf8"));
    carried = Buffer.from(own.text);
    if (own.changes.length === 0 || !isPrefix(carried, next)) return;
  }
  replace(backup, carried);
  LOGGER.info({ backup, was_bytes: held.length, bytes: carried.length }, "rewrote the transcript's backup along with the transcript");
}

function isPrefix(head: Buffer, whole: Buffer): boolean {
  return head.length <= whole.length && whole.subarray(0, head.length).equals(head);
}

/** Stage `bytes` beside `file` under its mode and rename them over it. */
function replace(file: string, bytes: Buffer): void {
  const staged = `${file}.repairing`;
  writeFileSync(staged, bytes, { mode: statSync(file).mode });
  renameSync(staged, file);
}

/** The vendor's per-session directory beside a transcript: its path without `.jsonl`. */
export function sessionDirOf(transcript: string): string {
  return transcript.slice(0, -".jsonl".length);
}
