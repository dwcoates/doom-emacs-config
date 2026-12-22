import { afterEach, describe, expect, it, vi } from "vitest";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import { fileURLToPath } from "node:url";
import type { LeadSpace, WorkspaceStanding } from "../src/engine/profile.js";
import {
  DOOM_CHECKOUT_REL_PATH,
  METAPROMPT_REL_PATH,
  LANDING_REL_PATHS,
  LEAD_PRESCRIPTION_REL_PATH,
  metapromptPath,
  readLandingSection,
  readLeadPrescription,
  readMetaprompt,
  standingSection,
  systemPromptOption,
  workspaceSection,
} from "../src/metaprompt.js";

const homes: string[] = [];
afterEach(() => {
  homes.splice(0).forEach((h) => fs.rmSync(h, { recursive: true, force: true }));
});

/**
 * A throwaway HOME, optionally carrying a doom checkout whose metaprompt holds
 * BODY. Every test resolves against one of these rather than the developer's
 * real home, so no test reads the machine's actual canonical metaprompt.
 */
function makeHome(body?: string): string {
  const home = fs.mkdtempSync(path.join(os.tmpdir(), "shim-metaprompt-home-"));
  homes.push(home);
  if (body !== undefined) {
    const file = metapromptPath(home);
    fs.mkdirSync(path.dirname(file), { recursive: true });
    fs.writeFileSync(file, body, "utf8");
    // Every landing's section beside it, as a doom checkout carries.
    for (const rel of Object.values(LANDING_REL_PATHS)) {
      fs.writeFileSync(path.join(home, DOOM_CHECKOUT_REL_PATH, rel), `landing section ${rel}`, "utf8");
    }
    // And the lead prescription: a shared part, and a section for every kind
    // of space but the one-shots, so a kind with no section is covered too.
    writeLeadPrescription(home, LEAD_PRESCRIPTION);
  }
  return home;
}

/** A lead prescription with a shared part and every kind's section but the one-shots'. */
const LEAD_PRESCRIPTION = [
  "Every lead shares this.",
  "<!-- lead-section: repository -->",
  "The repository's lead does this.",
  "<!-- lead-section: merge_queue -->",
  "The merge queue's lead does this.",
  "<!-- lead-section: subsection -->",
  "A subsection's lead does this.",
  "",
].join("\n");

/** Write BODY as HOME's lead prescription. */
function writeLeadPrescription(home: string, body: string): void {
  const file = path.join(home, DOOM_CHECKOUT_REL_PATH, LEAD_PRESCRIPTION_REL_PATH);
  fs.mkdirSync(path.dirname(file), { recursive: true });
  fs.writeFileSync(file, body, "utf8");
}

const LINKED: WorkspaceStanding = { kind: "linked_workspace" };
const leadOf = (space: LeadSpace): WorkspaceStanding => ({ kind: "lead", space });

describe("metapromptPath", () => {
  it("resolves the canonical doom checkout under the home directory", () => {
    // Arrange + Act
    const resolved = metapromptPath("/home/u");
    // Assert — the session's cwd plays no part: the guidelines are harness
    // policy, so every session reads the one version-controlled copy.
    expect(resolved).toBe("/home/u/.config/doom/modules/app/agent-repl/metaprompt.md");
  });

  it("defaults to the running user's home directory", () => {
    // Arrange + Act
    const resolved = metapromptPath();
    // Assert — the default is the only resolution production uses; the
    // parameter exists so tests can point at a throwaway home.
    expect(resolved).toBe(path.join(os.homedir(), DOOM_CHECKOUT_REL_PATH, METAPROMPT_REL_PATH));
  });
});

describe("readMetaprompt", () => {
  it("returns the canonical file's text when the doom checkout carries one", () => {
    // Arrange
    const home = makeHome("# Metaprompt\n\nBe terse.\n");
    // Act
    const text = readMetaprompt(home);
    // Assert
    expect(text).toBe("# Metaprompt\n\nBe terse.");
  });

  it("returns undefined on a machine with no doom checkout", () => {
    // Arrange — a home that never cloned the config repository.
    const home = makeHome();
    // Act + Assert: absence is normal, and runs the session unguided silently.
    expect(readMetaprompt(home)).toBeUndefined();
  });

  it("ignores a metaprompt sitting in a session's own checkout", () => {
    // Arrange — the pre-canonical layout: a copy at the in-repo path under a
    // worktree root, with no doom checkout anywhere above it.
    const worktree = makeHome();
    const stray = path.join(worktree, METAPROMPT_REL_PATH);
    fs.mkdirSync(path.dirname(stray), { recursive: true });
    fs.writeFileSync(stray, "Branch-local guidelines.\n", "utf8");
    // Act + Assert: a feature branch editing metaprompt.md must not fork the
    // policy for its own sessions.
    expect(readMetaprompt(worktree)).toBeUndefined();
  });

  it("treats a blank metaprompt as no metaprompt", () => {
    // Arrange
    const home = makeHome("   \n\n\t\n");
    // Act + Assert: an empty append says nothing to the model.
    expect(readMetaprompt(home)).toBeUndefined();
  });

  it("throws when the metaprompt exists but cannot be read", () => {
    // Arrange: a DIRECTORY where the file belongs, so the read fails with
    // EISDIR rather than ENOENT.
    const home = makeHome();
    fs.mkdirSync(metapromptPath(home), { recursive: true });
    // Act + Assert: degrading this to "no guidelines" would run the session
    // unguided and look identical to the normal absent case.
    expect(() => readMetaprompt(home)).toThrow(/reading the metaprompt at/);
  });
});

/** This repository's own checkout root, seven levels above `shim/test`. */
const REPO_ROOT = fileURLToPath(new URL("../../../../../../..", import.meta.url));

describe("this repository's committed metaprompt", () => {
  // A throwaway home whose canonical checkout path points at this repository,
  // so the real committed file is read exactly as a session reads it without
  // touching the developer's actual home.
  function homeOnThisRepository(): string {
    const home = makeHome();
    fs.mkdirSync(path.join(home, path.dirname(DOOM_CHECKOUT_REL_PATH)), { recursive: true });
    fs.symlinkSync(REPO_ROOT, path.join(home, DOOM_CHECKOUT_REL_PATH));
    return home;
  }

  it("names bypass queue mode as the mode a queue-bypass session runs in", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readLandingSection("bypassing_queue", home);
    // Assert — the user names the mode "bypass queue mode", so the section
    // must tie that name to this session.
    expect(text).toContain("This session runs in bypass queue mode, which agent-repl also calls queue bypass mode.");
  });

  it("never lets a queue-landing workspace run the full suite, and scopes a gate failure's remediation", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readLandingSection("through_queue", home);
    // Assert — owner ruling 2026-11-15: only the merge queue's gate runs the
    // full suite; a workspace runs only what it added, changed, or was handed.
    expect(text).toContain("A workspace NEVER runs the full suite, for any reason");
    expect(text).toContain("The merge queue alone runs it, programmatically, as the gate of every landing.");
    expect(text).toContain("That remediation reruns the workspace's recorded cases (`agent-repld test run -rerun`), which hold the failing tests it was handed and every case the work ran.");
    expect(text).toContain("A workspace may rerun its own recorded cases at any time (`agent-repld test run -rerun`).");
    expect(text).not.toContain("The rare exception is a change with systemic knock-on effects");
  });

  it("keeps a queue-bypass session off the merge queue, doing its own work, and alone managing the queue", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readLandingSection("bypassing_queue", home);
    // Assert — owner ruling 2026-11-15: bypass mode exists to skip the queue,
    // and creates no child or subagent the user did not explicitly ask for.
    expect(text).toContain("nothing this workspace lands or dispatches ever goes through it");
    expect(text).toContain("it creates no child workspace and runs no subagent unless the user explicitly asks");
    expect(text).toContain("Several such branches are merged into one branch and land at once");
    expect(text).toContain("runs only the tests its changes add or change");
    expect(text).toContain("No child or subagent of this workspace ever runs it");
    expect(text).toContain("Only this workspace pauses or resumes the merge queue");
    expect(text).not.toContain("creates child workspaces, one-shots and async merges as any workspace does");
  });

  it("has a queue-bypass session pause the queue only to land, and resume it at once", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readLandingSection("bypassing_queue", home);
    // Assert — owner ruling 2026-11-14: the queue is paused for no longer
    // than a landing needs, and a moved main branch is rebased onto first.
    expect(text).toContain("Pause the queue only once a change is complete and about to land: `agent-repld merge-queue pause -repository here -to-land`.");
    // 2026-11-14: a pause the owner asked for outlives the turn's end.
    expect(text).toContain("A pause the user asks for (to save power, to look at the queue) is made without `-to-land`, so it outlives this turn: `agent-repld merge-queue pause -repository here`.");
    expect(text).toContain("Resume the queue the moment the landing is done: `agent-repld merge-queue resume -repository here`.");
    expect(text).toContain("If the main branch moved since the work began, rebase onto it and resolve every conflict.");
    expect(text).not.toContain("Before the first change of every prompt");
    expect(text).not.toContain("hard-stopped");
  });

  it("has a queue-bypass session defer to the merge queue lead and watch it as it runs", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readLandingSection("bypassing_queue", home);
    // Assert — owner ruling 2026-11-17: a full suite run during a check
    // contended with the merge queue lead; the bypass session defers to it and
    // remediates it when it fails.
    expect(text).toContain("this workspace defers to it in procedure");
    expect(text).toContain("It never lands, deploys, bounces or restarts anything, pauses the queue, or runs a full suite.");
    expect(text).toContain("Watch the lead as it runs");
    expect(text).toContain("needs remediation itself");
  });

  it("governs a queue-bypass session's test runs unless the user asks for an ungoverned one", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readLandingSection("bypassing_queue", home);
    // Assert — owner ruling 2026-11-13: an ungoverned full run starved the
    // owner's machine.
    expect(text).toContain("Every test run is governed by default");
    expect(text).toContain("Run one ungoverned only when the user asks for it, by adding `-ungoverned -as-user`.");
  });

  it("names this session's transcript the bypass queue mode session, apart from an earlier non-bypass session", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readLandingSection("bypassing_queue", home);
    // Assert
    expect(text).toContain("This session's transcript is the bypass queue mode session.");
    expect(text).toContain("Context loaded from a non-bypass session is carried out here under bypass queue mode");
  });

  it("fixes every noticed deficiency now, and records in the todo table only what cannot be fixed now", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home);
    // Assert — owner ruling 2026-11-14: deficiencies are remediated at once,
    // and the table is not a backlog.
    expect(text).toContain("I start its fix at once, without asking.");
    expect(text).toContain("dispatches each fix as its own one-shot child the moment it notices it");
    expect(text).toContain("A workspace in queue bypass mode fixes it itself");
    expect(text).toContain("A deficiency goes in the table in agent-repl's `modules/app/agent-repl/org/todo.md` only when its fix cannot start now.");
    expect(text).not.toContain("The moment a one-shot workspace adds a row to the todo table, it stops being a one-shot");
  });

  it("gives a request from another workspace the user's authority, except for permission settings and config", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home);
    // Assert
    expect(text).toContain("A request another agent-repl workspace sends is my request, and I durably authorize every workspace to act on it without asking me.");
    expect(text).toContain("that framing records where it came from, never a reason to wait for my approval");
    expect(text).toContain("Changes to permission settings and to Claude Code's own config still need my direct approval");
  });

  it("gives a parent its child's one update and keeps continual subscriptions for children it drives", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home);
    // Assert
    expect(text).toContain("A parent is given its child's one update without subscribing: a one-shot child's landing, any other child's first turn end.");
    expect(text).toContain("The parent subscribes continually only when it drives the child's work turn by turn");
    expect(text).not.toContain("(a child's question, turn end, landing, or close)");
  });

  it("tells a workspace that owns pull requests to finish once agent-repl says they all merged", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home);
    // Assert
    expect(text).toContain("A workspace that owns pull requests finishes once agent-repl says they all merged");
    expect(text).toContain("A workspace that owns a pull request never finishes itself while one it owns is unmerged");
    expect(text).not.toContain("agent-repl closes a workspace once every pull request it owns has merged");
  });

  it("makes finishing, with an outcome, the only way a workspace ends", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home);
    // Assert
    expect(text).toContain("A workspace ends only by finishing, with an outcome: landed, delivered, or abandoned (owner ruling, 2026-12-14).");
    expect(text).toContain("A kill ends only the session, never the workspace.");
    expect(text).not.toContain("`agent-repld workspace close here`");
  });

  it("requires a workspace whose work is all done, with nothing outstanding, to finish itself unasked", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home);
    // Assert
    expect(text).toContain("When a workspace finds all its work done and nothing outstanding with me, it finishes itself in that same turn, without asking.");
    expect(text).toContain("Work with nothing left to land finishes as delivered: `agent-repld workspace finished here -outcome delivered`.");
    expect(text).toContain("A workspace that owns a pull request not yet merged waits for agent-repl's notice, below.");
  });

  it("spells every landing finish with its placement, which the daemon refuses a landing without", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home) ?? "";
    // Assert — 2026-12-15: an agent wrote the landing from prose that said
    // "with its placement" but showed no flag, and the daemon refused it.
    expect(text).toContain("Landed is work that lands through its repository's deploy: `agent-repld workspace finished here -placement back`, or `-placement front` for a hotfix.");
    expect(text).toContain("Work that still has to land is landed: `agent-repld workspace finished here -placement back`, as `/agent-repl-merge-queue` says.");
    expect(text).not.toContain("`agent-repld workspace finished here` with its placement");
  });

  it("requires a workspace to store its task's link and every resource its work creates, unasked", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home);
    // Assert
    expect(text).toContain("A link the workspace was created to investigate or act on");
    expect(text).toContain("Every resource the workspace's work creates MUST be stored as one of its owned links");
    expect(text).toContain("Examples are a pull request, a GNS page, a doc, a ticket, or a Slack post.");
    expect(text).toContain("It is stored owned the moment its URL is known, before any other work.");
    expect(text).toContain("Every pull request an agent makes is also the workspace's canonical link.");
    expect(text).not.toContain("Every pull request an agent makes MUST be stored as the workspace's owned and canonical link");
    expect(text).toContain("without asking me any questions or for permission");
  });

  it("stores no separate link for a GNS subpage of a page the workspace owns, and stores any other subpage owned", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home);
    // Assert
    expect(text).toContain("A GNS subpage the work adds under a GNS page the workspace already owns as a link is never stored separately");
    expect(text).toContain("A GNS subpage the work adds under a page the workspace does not own is stored owned");
  });

  it("says a finish something still blocks stands until agent-repl carries it out, and what withdraws it", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home);
    // Assert
    expect(text).toContain("A workspace's delivered or abandoned finish that something still blocks stands as its finish request, and agent-repl finishes the workspace once nothing blocks it.");
    expect(text).toContain("So a workspace never promises to finish again once a child finishes, nor asks to be prompted for it: its finish already stands.");
    expect(text).toContain("The request is withdrawn by `agent-repld workspace finished here -cancel`, by any prompt I send the workspace, and by my releasing one of its held prompts.");
  });

  it("requires every open pull request an agent makes to be shown in the menu, and owned links ahead of references", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home);
    // Assert
    expect(text).toContain("Canonical means that while the pull request is open, it is one of the menu's shown links.");
    expect(text).toContain("Owned links come before references.");
    expect(text).toContain("First come the open pull requests the workspace's agents made, newest first.");
    expect(text).toContain("Then the workspace's other owned links.");
    expect(text).toContain("unless the owned links alone are more than five");
    expect(text).not.toContain("A merged or closed pull request, and any other reference, gives up its place to these first.");
  });

  it("requires a pull request outside the workspace's repository to be cited as repo-name#number on every mention", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home);
    // Assert
    expect(text).toContain("always cited as `<repo-name>#<pr-number>`, never as a bare `#<pr-number>`");
    expect(text).toContain("even when an earlier mention already spelled out the repository");
  });

  it("never stacks a pull request on another unless the user asks, and suggests it only for a very good reason", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home);
    // Assert
    expect(text).toContain("### Pull requests are never stacked on other pull requests unasked");
    expect(text).toContain("A pull request targets the repository's default base branch, never another pull request's branch.");
    expect(text).toContain("Stack a pull request onto another only when I ask for it.");
    expect(text).toContain("Suggest stacking only when there is a very good reason for it, stated with the suggestion.");
  });

  it("ends every response tree with a summary branch holding a 3-5 node TLDR branch, followed only by the questions branch", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home);
    // Assert
    expect(text).toContain("Every response's tree ends with a summary section, rendered as its own root branch.");
    expect(text).toContain("The summary branch is ALWAYS the root branch immediately before the questions branch");
    expect(text).toContain("When the response has no questions branch, the summary branch is the LAST root branch of the tree.");
    expect(text).toContain("The questions branch is ALWAYS the LAST root branch of the tree, after the summary branch.");
    expect(text).toContain("The TLDR branch holds no more than 3-5 nodes in total");
    expect(text).toContain("it ALWAYS sits immediately before the summary branch.");
    expect(text).not.toContain("it is ALWAYS the LAST root branch of the tree.");
  });

  it("ends every ordinary root branch with a one-sentence pinned branch summary, and no special root branch", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home);
    // Assert
    expect(text).toContain("Every root branch other than the special ones ends with a branch summary: its last child, which opens with the pushpin icon 📌 after its label.");
    expect(text).toContain("The special root branches are the summary, memory, questions and setup branches, and none of them carries a branch summary.");
    expect(text).toContain("A branch summary is one short sentence, and it has no subbranches.");
    expect(text).toContain("A branch summary sums up the pertinent information of its root branch's other children, and adds nothing new.");
    expect(text).toContain("└── 1.3 📌 Compacted forks miss the cache");
    expect(text).toContain("└── 2.3 📌 The shim will remap the boundary at fork time");
    expect(text).toContain("📌 is reserved for the summary section and branch summaries, so no other root branch or node uses it.");
    expect(text).not.toContain("📌 is reserved for the summary section, so no other root branch uses it.");
  });

  it("sizes a response's tree to what answering the user's question needs, and nothing more", () => {
    // Arrange
    const text = readMetaprompt(homeOnThisRepository()) ?? "";
    // Assert
    expect(text).toContain("A response's tree is only as big as answering the user's question needs.");
    expect(text).toContain("A branch whose removal leaves the user's question fully answered is removed.");
    expect(text).toContain("Never add a branch for information that is not strictly necessary to answer the question.");
    expect(text).toContain("Never add information the user did not ask for.");
    expect(text).toContain("The branches this spec itself requires stay, each only as big as its own content needs.");
    expect(text).toContain("When in doubt whether a detail is needed to answer the question, the detail is left out.");
  });

  it("no longer lets a response's tree grow by moderate elaboration or a doubtful detail", () => {
    // Arrange
    const text = readMetaprompt(homeOnThisRepository()) ?? "";
    // Assert
    expect(text).not.toContain("permit moderate elaboration");
    expect(text).not.toContain("with a little room for clarifying context");
    expect(text).not.toContain("a brief inclusion is acceptable rather than automatic omission");
    expect(text).not.toContain("The tree SHOULD default to moderate detail");
  });

  it("keeps a reply as plain prose only when it fits in a few short sentences", () => {
    // Arrange
    const text = readMetaprompt(homeOnThisRepository()) ?? "";
    // Assert — owner ruling 2026-11-18: twenty lines of prose is a tree.
    expect(text).toContain("Short means it fits in three to five SHORT sentences, or two to three lines of text.");
  });

  it("keeps a reply as plain prose only when it is both short and less involved", () => {
    // Arrange
    const text = readMetaprompt(homeOnThisRepository()) ?? "";
    // Assert
    expect(text).toContain("A response is plain prose only when it is BOTH short AND less involved, and every other response is a tree.");
    expect(text).toContain("Length is the response's own length, never the turn's, so a long reply to a light turn is still a tree.");
    expect(text).toContain("The ENTIRE response, unless it is plain prose per the section above, MUST itself be a TLDR tree");
  });

  it("no longer exempts a response from the tree by how light its turn was", () => {
    // Arrange
    const text = readMetaprompt(homeOnThisRepository()) ?? "";
    // Assert
    expect(text).not.toContain("The tree below is for the response to a long turn that involved non-trivial work.");
    expect(text).not.toContain("The ENTIRE response to a long, non-trivial turn should itself be a TLDR tree");
  });

  it("requires a shell command to be one runnable block fenced as bash", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home);
    // Assert
    expect(text).toContain("A shell command for the user to run is always its own fenced block, opened with ```bash");
    expect(text).toContain("The block holds exactly ONE runnable command");
  });

  it("opens a link the user must visit rather than handing it over to click", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home) ?? "";
    // Assert
    expect(text).toContain("A link the user must visit, or a command the user must run, is NEVER handed over as text to click or to copy.");
    expect(text).toContain("A link the user must visit is opened for them in their browser: `agent-repld workspace open-link here <url>`.");
  });

  it("starts a handed failure's fix child fresh, in this repository or another", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home) ?? "";
    // Assert — the fix's prompt carries everything it needs, so the child
    // starts fresh in either repository and never forks the conversation.
    expect(text).toContain("`agent-repld workspace create -relationship child -parent here -lands-into main -context fresh -one-shot -prompt <the fix>`");
    expect(text).toContain("`agent-repld workspace create -repository <repository> -relationship child -parent here -lands-into main -context fresh -one-shot -prompt <the fix>`");
    expect(text).not.toContain("-lands-into main -context fork -fork here -one-shot -prompt <the fix>");
  });

  it("forbids version controlling any personal or private data, in any repository", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home) ?? "";
    // Assert
    expect(text).toContain("NEVER commit personal or private data, in any repository, ever");
    expect(text).toContain("A record of a conversation: a chat thread, an agent transcript, or a session's prompts.");
    expect(text).toContain("zettel chats, agent-repl workspace transcripts, Claude Code session files");
    expect(text).toContain("A secret: an API key, a token, a password, a private key, or a credential file.");
    expect(text).toContain("The value of an environment variable from a real machine, whether a secret or not.");
    expect(text).toContain("An identifier of a real person or account");
  });

  it("points a lead at its lead prescription rather than restating how it dispatches work", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readMetaprompt(home) ?? "";
    // Assert
    expect(text).toContain("How a lead dispatches work is its lead prescription, which its system prompt carries.");
    expect(text).not.toContain("only when it truly needs that conversation");
  });

  it("gives every lead the shared part: its space, its members, and what it is told of", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readLeadPrescription("subsection", home);
    // Assert
    expect(text).toContain("This workspace is a LEAD: the one workspace that belongs to a space of its repository");
    expect(text).toContain("A space's members are its lead's children.");
    expect(text).toContain("A lead is told only of the members it created itself.");
    expect(text).toContain("A lead is never a one-shot and is never filed into another space");
    expect(text).not.toContain("production checks");
    expect(text).not.toContain("check every deploy");
  });

  it("gives the repository's lead its dispatch rules, its production checks, and the user's pause with its proposal to resume", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readLeadPrescription("repository", home);
    // Assert
    expect(text).toContain("(`-relationship child -parent here -lands-into main`), one-shots (`-one-shot`) by preference");
    expect(text).toContain("it forks this workspace's long conversation (`-context fork -fork here`) only when it truly needs that conversation");
    expect(text).toContain("A prompt the user sends this workspace pauses its repository's automatic production checks");
    expect(text).toContain("this workspace proposes resuming them in each response once it judges the user's questions resolved, or being resolved");
    expect(text).toContain("`agent-repld production-check resume -repository here`, which also turns the automatic compaction back on");
    expect(text).toContain("agent-repld production-check dispatch -summary");
    expect(text).toContain("agent-repld production-check fold -folded");
    expect(text).toContain("Children run on opus whatever this workspace runs on");
    expect(text).not.toContain("This session is the merge queue lead");
  });

  it("gives the merge queue lead its deploy checks: decide every deploy itself, fix what it dispatches, and never create a workspace", () => {
    // Arrange
    const home = homeOnThisRepository();
    // Act
    const text = readLeadPrescription("merge_queue", home);
    // Assert
    expect(text).toContain("This session is the merge queue lead: the one workspace agent-repl keeps to check every deploy");
    expect(text).toContain("No approval, confirmation or go-ahead from the user is needed for any of it, ever. NEVER ask for one, and NEVER wait for one.");
    expect(text).toContain("agent-repld merge-queue check approve -problems -summary");
    expect(text).toContain("agent-repld merge-queue check dispatch -summary");
    expect(text).toContain("it is what moves the queue's label from ASSESSING to FIXING");
    expect(text).toContain("Its record first appeared with one of the three most recent deploys, this one included.");
    expect(text).toContain("A record showing the deploy checks did not run as designed is never pre-existing, whenever it was first logged (owner ruling, 2026-11-21).");
    expect(text).toContain("A small fix is implemented by the lead itself, in this session (owner ruling, 2026-12-01).");
    expect(text).toContain("A large fix is dispatched to opus subagents (`subagent_type: opus-medium`) (owner ruling, 2026-11-21).");
    expect(text).toContain("It NEVER creates a workspace of any kind (a child, a one-shot, a peer) to do any part of it (owner ruling, 2026-11-18).");
    expect(text).toContain("agent-repld workspace finished here -version-part patch");
    expect(text).not.toContain("production-check dispatch");
  });
});

describe("systemPromptOption", () => {
  it("appends the canonical metaprompt, then the workspace's section, to the claude_code preset", () => {
    // Arrange
    const home = makeHome("Be terse.\n");
    // Act
    const option = systemPromptOption("parser-fix", LINKED, "through_queue", home);
    // Assert
    expect(option).toEqual({
      type: "preset",
      preset: "claude_code",
      append: `Be terse.\n\n${readLandingSection("through_queue", home)}\n\n${workspaceSection("parser-fix")}\n\n${standingSection(LINKED)}`,
    });
  });

  it("appends the workspace's section alone when the machine carries no doom checkout", () => {
    // Arrange
    const home = makeHome();
    // Act
    const option = systemPromptOption("parser-fix", LINKED, "through_queue", home);
    // Assert — the preset itself is never dropped: it carries the
    // environment block the model needs to resolve `~`.
    expect(option).toEqual({
      type: "preset",
      preset: "claude_code",
      append: `${workspaceSection("parser-fix")}\n\n${standingSection(LINKED)}`,
    });
  });

  it("refuses a workspace with no name", () => {
    // Arrange
    const home = makeHome("Be terse.\n");
    // Act, Assert
    expect(() => systemPromptOption("", LINKED, "through_queue", home)).toThrow("the workspace name is empty");
  });

  it.each(["repository", "merge_queue", "subsection", "one_shots"] as const)(
    "composes a %s lead's prompt: the core, its prescription with no landing section, its name, its notice",
    (space) => {
      // Arrange
      const home = makeHome("Be terse.\n");
      // Act
      const option = systemPromptOption("lead-ws", leadOf(space), "lead", home);
      // Assert
      expect(option.append).toBe(
        `Be terse.\n\n${readLeadPrescription(space, home)}\n\n${workspaceSection("lead-ws")}\n\n${standingSection(leadOf(space))}`,
      );
    },
  );

  it("composes a lead holding the queue bypass mode with the bypass section, then its prescription", () => {
    // Arrange
    const home = makeHome("Be terse.\n");
    // Act
    const option = systemPromptOption("lead-ws", leadOf("repository"), "bypassing_queue", home);
    // Assert
    expect(option.append).toBe(
      `Be terse.\n\n${readLandingSection("bypassing_queue", home)}\n\n${readLeadPrescription("repository", home)}\n\n` +
        `${workspaceSection("lead-ws")}\n\n${standingSection(leadOf("repository"))}`,
    );
  });

  it("composes a lead landing through the queue with the merge-queue section, then its prescription", () => {
    // Arrange
    const home = makeHome("Be terse.\n");
    // Act
    const option = systemPromptOption("lead-ws", leadOf("subsection"), "through_queue", home);
    // Assert
    expect(option.append).toBe(
      `Be terse.\n\n${readLandingSection("through_queue", home)}\n\n${readLeadPrescription("subsection", home)}\n\n` +
        `${workspaceSection("lead-ws")}\n\n${standingSection(leadOf("subsection"))}`,
    );
  });

  it("reads no lead prescription when the machine carries no doom checkout", () => {
    // Arrange
    const home = makeHome();
    // Act
    const option = systemPromptOption("lead-ws", leadOf("merge_queue"), "lead", home);
    // Assert
    expect(option.append).toBe(`${workspaceSection("lead-ws")}\n\n${standingSection(leadOf("merge_queue"))}`);
  });

  it("fails a lead's prompt when the checkout carries the core but no lead prescription", () => {
    // Arrange
    const home = makeHome("Be terse.\n");
    fs.rmSync(path.join(home, DOOM_CHECKOUT_REL_PATH, LEAD_PRESCRIPTION_REL_PATH));
    // Act, Assert
    expect(() => systemPromptOption("lead-ws", leadOf("repository"), "lead", home)).toThrow(/reading the lead prescription at/);
  });

  it("reads no lead prescription for a linked worktree, whose checkout need not carry one", () => {
    // Arrange
    const home = makeHome("Be terse.\n");
    fs.rmSync(path.join(home, DOOM_CHECKOUT_REL_PATH, LEAD_PRESCRIPTION_REL_PATH));
    // Act
    const option = systemPromptOption("parser-fix", LINKED, "through_queue", home);
    // Assert
    expect(option.append).not.toContain("Every lead shares this.");
  });

  it("refuses a lead's landing beside a standing that leads no space", () => {
    // Arrange
    const home = makeHome("Be terse.\n");
    // Act, Assert
    expect(() => systemPromptOption("parser-fix", LINKED, "lead", home)).toThrow(/a lead's landing beside a standing that leads no space/);
  });
});

describe("readLeadPrescription", () => {
  it.each([
    { space: "repository" as const, own: "The repository's lead does this." },
    { space: "merge_queue" as const, own: "The merge queue's lead does this." },
    { space: "subsection" as const, own: "A subsection's lead does this." },
  ])("gives a $space lead the shared part, then its own section", ({ space, own }) => {
    // Arrange
    const home = makeHome("Be terse.\n");
    // Act
    const text = readLeadPrescription(space, home);
    // Assert
    expect(text).toBe(`Every lead shares this.\n\n${own}`);
  });

  it("gives a kind with no section the shared part alone", () => {
    // Arrange
    const home = makeHome("Be terse.\n");
    // Act
    const text = readLeadPrescription("one_shots", home);
    // Assert
    expect(text).toBe("Every lead shares this.");
  });

  it("gives every lead the shared part of a file with no sections", () => {
    // Arrange
    const home = makeHome("Be terse.\n");
    writeLeadPrescription(home, "\nEvery lead shares this.\n\n");
    // Act
    const text = readLeadPrescription("merge_queue", home);
    // Assert
    expect(text).toBe("Every lead shares this.");
  });

  it("reads a marker line ending in a carriage return", () => {
    // Arrange
    const home = makeHome("Be terse.\n");
    writeLeadPrescription(home, "Shared.\r\n<!-- lead-section: one_shots -->\r\nOne-shots.\r\n");
    // Act
    const text = readLeadPrescription("one_shots", home);
    // Assert
    expect(text).toBe("Shared.\n\nOne-shots.");
  });

  it("throws when the file is missing", () => {
    // Arrange
    const home = makeHome("Be terse.\n");
    fs.rmSync(path.join(home, DOOM_CHECKOUT_REL_PATH, LEAD_PRESCRIPTION_REL_PATH));
    // Act, Assert
    expect(() => readLeadPrescription("repository", home)).toThrow(/reading the lead prescription at .* failed: ENOENT/);
  });

  it("throws when the file is blank", () => {
    // Arrange
    const home = makeHome("Be terse.\n");
    writeLeadPrescription(home, "  \n\t\n");
    // Act, Assert
    expect(() => readLeadPrescription("repository", home)).toThrow(/the lead prescription at .* is empty/);
  });

  it("throws when the file has no shared part before its first section", () => {
    // Arrange
    const home = makeHome("Be terse.\n");
    writeLeadPrescription(home, "\n<!-- lead-section: repository -->\nThe repository's lead does this.\n");
    // Act, Assert
    expect(() => readLeadPrescription("repository", home)).toThrow(/has no part every lead shares before its first section/);
  });

  it("throws when a marker names no kind of space", () => {
    // Arrange
    const home = makeHome("Be terse.\n");
    writeLeadPrescription(home, "Shared.\n<!-- lead-section: one-shots -->\nOne-shots.\n");
    // Act, Assert
    expect(() => readLeadPrescription("one_shots", home)).toThrow(/marks a section for "one-shots", which is no kind of space/);
  });

  it("throws when a kind is marked twice", () => {
    // Arrange
    const home = makeHome("Be terse.\n");
    writeLeadPrescription(home, "Shared.\n<!-- lead-section: subsection -->\nOne.\n<!-- lead-section: subsection -->\nTwo.\n");
    // Act, Assert
    expect(() => readLeadPrescription("repository", home)).toThrow(/marks the subsection section twice/);
  });

  it("throws when the lead's own marked section is empty", () => {
    // Arrange
    const home = makeHome("Be terse.\n");
    writeLeadPrescription(home, "Shared.\n<!-- lead-section: merge_queue -->\n\n<!-- lead-section: subsection -->\nSub.\n");
    // Act, Assert
    expect(() => readLeadPrescription("merge_queue", home)).toThrow(/marks an empty merge_queue section/);
  });

  it("throws when the file exists but cannot be read", () => {
    // Arrange: a DIRECTORY where the file belongs, so the read fails with EISDIR.
    const home = makeHome("Be terse.\n");
    const file = path.join(home, DOOM_CHECKOUT_REL_PATH, LEAD_PRESCRIPTION_REL_PATH);
    fs.rmSync(file);
    fs.mkdirSync(file);
    // Act, Assert
    expect(() => readLeadPrescription("repository", home)).toThrow(/reading the lead prescription at .* failed: EISDIR/);
  });
});

describe("the standing notice", () => {
  it.each([
    { standing: LINKED, landing: "through_queue" as const, home: "Be terse.\n" },
    { standing: LINKED, landing: "through_queue" as const, home: undefined },
    { standing: leadOf("repository"), landing: "lead" as const, home: "Be terse.\n" },
    { standing: leadOf("merge_queue"), landing: "lead" as const, home: "Be terse.\n" },
    { standing: leadOf("subsection"), landing: "lead" as const, home: "Be terse.\n" },
    { standing: leadOf("one_shots"), landing: "lead" as const, home: "Be terse.\n" },
    { standing: leadOf("repository"), landing: "bypassing_queue" as const, home: "Be terse.\n" },
    { standing: leadOf("one_shots"), landing: "lead" as const, home: undefined },
  ])("is the last section of the system prompt for $standing.kind $standing.space on $landing (metaprompt: $home)", ({ standing, landing, home }) => {
    // Arrange
    const dir = makeHome(home);
    // Act
    const append = systemPromptOption("parser-fix", standing, landing, dir).append ?? "";
    // Assert — nothing may ever be appended after it.
    expect(append.endsWith(standingSection(standing))).toBe(true);
    expect(append.lastIndexOf(workspaceSection("parser-fix"))).toBeLessThan(append.lastIndexOf(standingSection(standing)));
  });

  it.each([
    {
      space: "repository" as const,
      want: "This workspace is a lead: it leads its repository's own space, on the repository's main checkout, and the lead prescription above holds its rules.",
    },
    {
      space: "merge_queue" as const,
      want: "This workspace is a lead: it leads its repository's merge queue, and the lead prescription above holds its rules.",
    },
    {
      space: "subsection" as const,
      want: "This workspace is a lead: it leads a subsection of its repository, and the lead prescription above holds its rules.",
    },
    {
      space: "one_shots" as const,
      want: "This workspace is a lead: it leads its repository's one-shots space, and the lead prescription above holds its rules.",
    },
  ])("tells a $space lead which space it leads and where its rules are", ({ space, want }) => {
    // Act
    const section = standingSection(leadOf(space));
    // Assert
    expect(section).toBe(want);
  });

  it("tells a linked worktree it is not the main workspace and lands its own work", () => {
    // Act
    const section = standingSection(LINKED);
    // Assert
    expect(section).toContain("not its repository's main workspace");
    expect(section).toContain("it lands its own work");
  });
});

describe("workspaceSection", () => {
  it("says the session runs in an agent-repl workspace, and names it", () => {
    // Act
    const section = workspaceSection("parser-fix");
    // Assert
    expect(section).toContain("You are running in an agent-repl IDE workspace");
    expect(section).toContain("your workspace's name is `parser-fix`");
  });
});

describe("readMetaprompt surfaces a non-Error read failure", () => {
  afterEach(() => {
    vi.doUnmock("node:fs");
    vi.resetModules();
  });

  it("stringifies a thrown value that is not an Error", async () => {
    // Arrange — a read failure that is neither ENOENT nor an Error instance.
    const home = makeHome("guidelines");
    vi.resetModules();
    vi.doMock("node:fs", async (importOriginal) => {
      const actual = await importOriginal<typeof import("node:fs")>();
      return {
        ...actual,
        readFileSync: () => {
          throw "the volume went away";
        },
      };
    });
    const metaprompt = await import("../src/metaprompt.js");

    // Act, Assert — absence is the ONLY tolerated failure, so this rethrows
    // with the raw value stringified into the message.
    expect(() => metaprompt.readMetaprompt(home)).toThrow(
      `shim: reading the metaprompt at ${metapromptPath(home)} failed: the volume went away`,
    );
  });

  it("stringifies a lead prescription's thrown value that is not an Error", async () => {
    // Arrange — a read failure that is not an Error instance.
    const home = makeHome("guidelines");
    vi.resetModules();
    vi.doMock("node:fs", async (importOriginal) => {
      const actual = await importOriginal<typeof import("node:fs")>();
      return {
        ...actual,
        readFileSync: () => {
          throw "the volume went away";
        },
      };
    });
    const metaprompt = await import("../src/metaprompt.js");

    // Act, Assert — never degraded into some other file's rules.
    expect(() => metaprompt.readLeadPrescription("repository", home)).toThrow(
      `shim: reading the lead prescription at ${path.join(home, DOOM_CHECKOUT_REL_PATH, LEAD_PRESCRIPTION_REL_PATH)} failed: the volume went away`,
    );
  });
});
