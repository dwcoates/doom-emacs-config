/**
 * engine/transcript-rewrite.ts — the one way the shim edits a vendor transcript
 * in place.
 *
 * ATOMIC, AND ONLY WHEN SOMETHING CHANGED: the new text is staged beside the
 * file under the file's own mode and renamed over it, so a reader finds the old
 * transcript or the new one and never a partial one. A caller runs this only
 * while no vendor process holds the transcript, or one could append to the file
 * being replaced.
 */
import { readFileSync, renameSync, statSync, writeFileSync } from "node:fs";

/**
 * Replace `file`'s text with `edit`'s, and answer what it says it changed.
 * Nothing changed: the file is not written.
 */
export function rewriteTranscript<Change>(file: string, edit: (text: string) => { text: string; changes: Change[] }): Change[] {
  const edited = edit(readFileSync(file, "utf8"));
  if (edited.changes.length === 0) return [];
  const staged = `${file}.repairing`;
  writeFileSync(staged, edited.text, { mode: statSync(file).mode });
  renameSync(staged, file);
  return edited.changes;
}

/** The vendor's per-session directory beside a transcript: its path without `.jsonl`. */
export function sessionDirOf(transcript: string): string {
  return transcript.slice(0, -".jsonl".length);
}
