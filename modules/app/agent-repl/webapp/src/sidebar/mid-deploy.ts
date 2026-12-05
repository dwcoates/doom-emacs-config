/**
 * mid-deploy — THE OPEN SECTION WHILE THE DAEMON SERVING IS THE BUILD BEFORE
 * SPACES, an incumbent still serving mid-deploy (coordinator ruling,
 * 2026-12-05; `docs/protobuf-design/2026-12-05-space-on-the-wire.md`, entry 8).
 *
 * The daemon of the spaces build fills both shapes of the Open section on
 * every push: `frontend.v1.RosterRepositoryView.spaces`, which this build
 * draws, and `sections`, the shape the build before spaces reads. A daemon of
 * that earlier build fills `sections` alone. So a roster whose `sections`
 * lists a repository while `spaces` lists none comes from that incumbent,
 * mid-handover, and the rail says so in place of the Open section's rows,
 * rather than drawing a silently empty section. A roster with neither is a
 * daemon with no repository, drawn as an empty section.
 *
 * `incumbentSections` is THE ONE READER of `sections` in this build
 * (rules/sidebar/mid-deploy.rules.test.ts), and reads it for presence alone:
 * how many repositories it lists, for the record.
 *
 * WHILE IN THE STATE NO SPACE IS FOLDED (`fold.ts`): the `space` arm sent to
 * the incumbent would fold the wrong thing, so a space's fold gesture asks
 * nothing and says so in the log.
 *
 * The state is an expected handover state: its entry and its exit are each
 * recorded once, at INFO, never as a warning.
 */
import type { RosterRepositoryView } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { createLogger } from "../log.js";

const log = createLogger("webapp.sidebar.mid-deploy");

/** The class of the line the Open section draws in place of its rows while in the state. */
export const MID_DEPLOY_CLASS = "sb-open-mid-deploy";

/** The line's text. */
export const MID_DEPLOY_TEXT = "The daemon is mid-deploy: the open workspaces return when the new build takes over.";

/**
 * THE ONE PREDICATE: how many repositories U's `sections` lists when U comes
 * from an incumbent of the build before spaces (`sections` lists one,
 * `spaces` none), or null when it does not.
 */
export function incumbentSections(u: RosterRepositoryView): number | null {
  const sections = u.sections.length;
  return sections > 0 && u.spaces.length === 0 ? sections : null;
}

/** One rail's mid-deploy state, across its pushes. */
export interface MidDeploy {
  /** Whether the roster last drawn came from an incumbent mid-deploy. */
  active(): boolean;
  /**
   * The rail is drawing U: enter or leave the state as it says, recording
   * each change once. Answers whether the state stands.
   */
  drawn(u: RosterRepositoryView): boolean;
}

/** A rail's mid-deploy state, out of it until a roster says otherwise. */
export function createMidDeploy(): MidDeploy {
  let active = false;
  return {
    active: () => active,
    drawn(u) {
      const sections = incumbentSections(u);
      const now = sections !== null;
      if (now === active) return active;
      active = now;
      if (sections !== null) {
        log.info("the daemon serving is the build before spaces, mid-deploy; the Open section waits for the new build", {
          operation: "sidebar.mid-deploy.entered",
          context: { repositories: sections },
        });
      } else {
        log.info("the daemon serving draws spaces again; the Open section is drawn", {
          operation: "sidebar.mid-deploy.left",
          context: { spaces: u.spaces.length },
        });
      }
      return active;
    },
  };
}

/** The line the Open section draws in place of its rows while the daemon is mid-deploy. */
export function drawMidDeployNotice(): HTMLElement {
  const line = document.createElement("div");
  line.className = MID_DEPLOY_CLASS;
  line.textContent = MID_DEPLOY_TEXT;
  return line;
}
