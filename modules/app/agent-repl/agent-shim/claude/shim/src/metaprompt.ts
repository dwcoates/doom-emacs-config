/**
 * The metaprompt, as the session's SYSTEM PROMPT.
 *
 * `metaprompt.md` holds the guidelines every agent-repl session must answer
 * under. It used to reach the agent as a read-DIRECTIVE — a sentence in the
 * user turn telling the agent to go read the file — fired periodically by
 * Emacs and re-fired by the daemon after a `/clear` or a resume. That shape
 * cost a tool call per injection, put harness text inside the user's turn, and
 * had to be re-established by hand every time the conversation was cut,
 * because anything living in the conversation dies with it.
 *
 * The system prompt has none of those properties: the SDK re-sends it on every
 * request, so it survives `/clear`, `/compact`, and resume without anyone
 * arming anything, and it never appears in the transcript as something the
 * user said.
 *
 * The file is read from ONE CANONICAL LOCATION — the doom config checkout at
 * `~/.config/doom` — and the session's cwd plays no part in resolving it. It
 * used to be read out of the session's own worktree, so each branch's copy
 * governed the sessions running on it. That is the wrong shape: the guidelines
 * are HARNESS POLICY, not per-project content, so every session in every
 * workspace and every repository answers under the same version-controlled
 * copy, and a feature branch that edits `metaprompt.md` cannot fork the policy
 * for its own sessions before the edit is reviewed and merged.
 */
import { readFileSync } from "node:fs";
import { homedir } from "node:os";
import path from "node:path";
import type { LeadSpace, WorkspaceLanding, WorkspaceStanding } from "./engine/profile.js";

/** The doom config checkout's location, relative to the user's home. */
export const DOOM_CHECKOUT_REL_PATH = ".config/doom";

/**
 * In-repo location of the metaprompt, relative to the doom checkout root.
 *
 * Mirrors the Emacs side (`agent-repl-metaprompt-file` in input.el), which
 * resolves the same file inside the checkout Emacs itself was loaded from.
 */
export const METAPROMPT_REL_PATH = "modules/app/agent-repl/metaprompt.md";

/**
 * In-repo location of each landing's section, relative to the doom checkout
 * root. The core metaprompt holds everything that is not about how work
 * reaches the main branch; each landing file holds the rest for its landing.
 * A lead's landing has no file here: a lead lands nothing, and its rules are
 * the lead prescription (LEAD_PRESCRIPTION_REL_PATH).
 */
export const LANDING_REL_PATHS: Readonly<Record<Exclude<WorkspaceLanding, "lead">, string>> = {
  through_queue: "modules/app/agent-repl/metaprompt-merge-queue.md",
  bypassing_queue: "modules/app/agent-repl/metaprompt-queue-bypass.md",
};

/**
 * In-repo location of THE ONE LEAD PRESCRIPTION, relative to the doom checkout
 * root. Everything before its first marker line (LEAD_SECTION_MARKER) is the
 * part every lead shares; each marker starts its kind's section, which runs to
 * the next marker or the end of the file.
 */
export const LEAD_PRESCRIPTION_REL_PATH = "modules/app/agent-repl/metaprompt-lead.md";

/** A lead prescription's section marker line, naming the kind of space the section is for. */
const LEAD_SECTION_MARKER = /^<!-- lead-section: (.*) -->$/;

/** Every kind of space a lead prescription section may be for. */
const LEAD_SPACES: readonly LeadSpace[] = ["repository", "merge_queue", "subsection", "one_shots"];

/**
 * The text of LANDING's section. Read only when the core metaprompt exists: a
 * checkout that carries the core but not a landing file is broken, and that is
 * an error rather than a session run without its landing rules.
 */
export function readLandingSection(landing: Exclude<WorkspaceLanding, "lead">, home: string = homedir()): string {
  const at = path.join(home, DOOM_CHECKOUT_REL_PATH, LANDING_REL_PATHS[landing]);
  let raw: string;
  try {
    raw = readFileSync(at, "utf8");
  } catch (err) {
    throw new Error(
      `shim: reading the ${landing} landing section at ${at} failed: ${err instanceof Error ? err.message : String(err)}`,
      { cause: err },
    );
  }
  const text = raw.trim();
  if (text === "") throw new Error(`shim: the ${landing} landing section at ${at} is empty`);
  return text;
}

/**
 * The lead prescription for a lead of SPACE: the part every lead shares, then
 * SPACE's own section, each trimmed and joined by a blank line. A kind with no
 * section takes the shared part alone.
 *
 * Read only when the core metaprompt exists, as a landing section is, and
 * failing as one does: a file that is missing, unreadable or blank is a broken
 * checkout, and so is one with no shared part, a marker naming no kind of
 * space, a kind marked twice, or a marked section left empty. Each is an
 * error, never a session run under some other file's rules.
 */
export function readLeadPrescription(space: LeadSpace, home: string = homedir()): string {
  const at = path.join(home, DOOM_CHECKOUT_REL_PATH, LEAD_PRESCRIPTION_REL_PATH);
  let raw: string;
  try {
    raw = readFileSync(at, "utf8");
  } catch (err) {
    throw new Error(
      `shim: reading the lead prescription at ${at} failed: ${err instanceof Error ? err.message : String(err)}`,
      { cause: err },
    );
  }
  if (raw.trim() === "") throw new Error(`shim: the lead prescription at ${at} is empty`);
  const shared: string[] = [];
  const sections = new Map<LeadSpace, string[]>();
  let current = shared;
  for (const line of raw.split("\n")) {
    const marker = LEAD_SECTION_MARKER.exec(line.trimEnd());
    if (marker === null) {
      current.push(line);
      continue;
    }
    const kind = LEAD_SPACES.find((known) => known === marker[1]);
    if (kind === undefined) {
      throw new Error(`shim: the lead prescription at ${at} marks a section for ${JSON.stringify(marker[1])}, which is no kind of space`);
    }
    if (sections.has(kind)) {
      throw new Error(`shim: the lead prescription at ${at} marks the ${kind} section twice`);
    }
    current = [];
    sections.set(kind, current);
  }
  const sharedText = shared.join("\n").trim();
  if (sharedText === "") {
    throw new Error(`shim: the lead prescription at ${at} has no part every lead shares before its first section`);
  }
  const own = sections.get(space);
  if (own === undefined) return sharedText;
  const ownText = own.join("\n").trim();
  if (ownText === "") throw new Error(`shim: the lead prescription at ${at} marks an empty ${space} section`);
  return `${sharedText}\n\n${ownText}`;
}

/**
 * Absolute path of the canonical metaprompt.
 *
 * HOME defaults to the running user's home directory and exists so tests can
 * resolve against a throwaway home instead of the developer's real one.
 */
export function metapromptPath(home: string = homedir()): string {
  return path.join(home, DOOM_CHECKOUT_REL_PATH, METAPROMPT_REL_PATH);
}

/**
 * The canonical metaprompt's text, or `undefined` when this machine carries
 * no doom checkout.
 *
 * ABSENCE IS NORMAL AND SILENT: a machine may run the shim without the doom
 * config checkout present, and a session with no guidelines file simply has no
 * guidelines to impose. Absence is the ONLY tolerated failure — a file that
 * exists but cannot be read is a broken checkout or a permission fault, and
 * the error is rethrown rather than degraded into "no guidelines", which would
 * silently run the session unguided and look identical to the normal case.
 *
 * A blank file is treated as no metaprompt: appending an empty section to the
 * system prompt says nothing and only muddies what the model is handed.
 */
export function readMetaprompt(home: string = homedir()): string | undefined {
  let raw: string;
  try {
    raw = readFileSync(metapromptPath(home), "utf8");
  } catch (err) {
    if ((err as NodeJS.ErrnoException).code === "ENOENT") return undefined;
    throw new Error(
      `shim: reading the metaprompt at ${metapromptPath(home)} failed: ${err instanceof Error ? err.message : String(err)}`,
      { cause: err },
    );
  }
  const text = raw.trim();
  return text === "" ? undefined : text;
}

/** The SDK `systemPrompt` option shape, preset plus optional append. */
interface SystemPromptOption {
  type: "preset";
  preset: "claude_code";
  append?: string;
}

/**
 * The section naming the workspace the session runs in, appended after the
 * metaprompt. It is composed HERE, from the name the daemon states at
 * StartSession (`shim.v1.StartSessionRequest.workspace_name`), and is never
 * part of `metaprompt.md`: the file is one policy every session shares, and
 * the name is this session's own.
 */
export function workspaceSection(workspaceName: string): string {
  return (
    `You are running in an agent-repl IDE workspace, and your workspace's name is \`${workspaceName}\`. ` +
    "The user, other workspaces, and the agent API (`agent-repld workspace ...`) refer to this workspace by that name."
  );
}

/** How a lead's notice names each kind of space: the lead's kind, and the space it leads. */
const LEAD_NOTICE_SPACES: Readonly<Record<LeadSpace, string>> = {
  repository: "its repository's own space, on the repository's main checkout",
  merge_queue: "its repository's merge queue",
  subsection: "a subsection of its repository",
  one_shots: "its repository's one-shots space",
};

/**
 * The section stating how the workspace stands within its repository: the
 * lead of a space, or a linked worktree. Composed from the standing the
 * daemon states at StartSession (`shim.v1.SessionProfileAgent.standing`). A
 * lead's notice only names the space it leads: how a lead works, and how it
 * dispatches work, is the lead prescription (metaprompt-lead.md), which the
 * notice points back at.
 */
export function standingSection(standing: WorkspaceStanding): string {
  switch (standing.kind) {
    case "lead": {
      return (
        `This workspace is a lead: it leads ${LEAD_NOTICE_SPACES[standing.space]}, ` +
        "and the lead prescription above holds its rules."
      );
    }
    case "linked_workspace":
      return (
        "This workspace is not its repository's main workspace: it is a linked worktree on its own branch, " +
        "and it lands its own work."
      );
  }
}

/**
 * The sections that follow the core metaprompt for STANDING and LANDING: the
 * landing's section (none for a lead's landing, which lands nothing), then a
 * lead's prescription for the kind of space it leads.
 */
function landingSections(standing: WorkspaceStanding, landing: WorkspaceLanding, home: string): string[] {
  const sections = landing === "lead" ? [] : [readLandingSection(landing, home)];
  if (standing.kind === "lead") sections.push(readLeadPrescription(standing.space, home));
  return sections;
}

/**
 * The session's `systemPrompt` option: the `claude_code` preset with the
 * metaprompt appended, then the landing's section and a lead's prescription
 * (landingSections), then the section naming WORKSPACENAME, the workspace the
 * session runs in (workspaceSection), then the section stating STANDING
 * (standingSection), which is ALWAYS LAST.
 *
 * The PRESET STAYS. It carries the environment block (cwd, platform, home)
 * that interactive-CLI parity depends on — replacing it with the metaprompt
 * outright would leave the model unable to resolve `~` and inventing paths.
 * The metaprompt is additional guidelines, not a replacement for knowing where
 * it is running.
 */
export function systemPromptOption(
  workspaceName: string,
  standing: WorkspaceStanding,
  landing: WorkspaceLanding,
  home: string = homedir(),
): SystemPromptOption {
  if (workspaceName === "") {
    throw new Error("shim: the system prompt names its workspace, and the workspace name is empty");
  }
  if (landing === "lead" && standing.kind !== "lead") {
    throw new Error("shim: the system prompt was asked for a lead's landing beside a standing that leads no space");
  }
  const metaprompt = readMetaprompt(home);
  // THE STANDING NOTICE MUST STAY THE LAST SECTION APPENDED. Whenever the
  // system prompt is changed -- a section added, moved or reordered, here or
  // anywhere else it is assembled -- standingSection stays at the very end, so
  // the last thing every agent reads before acting is how its workspace
  // stands. metaprompt.test.ts pins it last for every standing.
  // THE LANDING SECTION FOLLOWS THE CORE: the merge-queue rules for a
  // session landing through the queue, the bypass directive for one holding
  // the queue bypass mode, none for a lead's landing. A lead's prescription
  // follows it. No session reads another landing's file.
  const sections = [
    ...(metaprompt !== undefined ? [metaprompt, ...landingSections(standing, landing, home)] : []),
    workspaceSection(workspaceName),
    standingSection(standing),
  ];
  return {
    type: "preset",
    preset: "claude_code",
    append: sections.join("\n\n"),
  };
}
