/**
 * mid-deploy — THE OPEN SECTION WHILE THE DAEMON SERVING IS OF AN EARLIER
 * BUILD, an incumbent still serving mid-deploy (coordinator ruling,
 * 2026-12-05; `docs/protobuf-design/2026-12-05-space-on-the-wire.md`, entry 8,
 * and `2026-12-05-section-heading-menu.md`).
 *
 * This build's daemon always sets `frontend.v1.WorkspaceRoster.section_menu`
 * (the section heading's menu, `section-heading.ts`). The daemon of the build
 * before it, the incumbent a deploy of this build hands over from, sets none.
 * So a roster with no `section_menu` comes from that incumbent, mid-handover,
 * and the rail says so in place of the Open section's rows, rather than
 * failing on the missing menu or drawing a silently empty section.
 *
 * `incumbentRoster` is THE ONE READER of the menu's absence
 * (rules/sidebar/mid-deploy.rules.test.ts): every reader of the menu runs only
 * once it has said the roster is this build's.
 *
 * WHILE IN THE STATE the Open section draws its plain heading (no menu) and
 * this line in place of its rows, draws none of the roster's spaces, and no
 * fold is asked (`fold.ts`): the incumbent reads a fold of this build as
 * another fold, or not at all.
 *
 * The state is an expected handover state: its entry and its exit are each
 * recorded once, at INFO, never as a warning.
 */
import type { WorkspaceRoster } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { createLogger } from "../log.js";

const log = createLogger("webapp.sidebar.mid-deploy");

/** The class of the line the Open section draws in place of its rows while in the state. */
export const MID_DEPLOY_CLASS = "sb-open-mid-deploy";

/** The line's text. */
export const MID_DEPLOY_TEXT = "The daemon is mid-deploy: the open workspaces return when the new build takes over.";

/**
 * THE ONE PREDICATE: whether U comes from a daemon of an earlier build, still
 * serving mid-deploy (it sets no `section_menu`).
 */
export function incumbentRoster(u: WorkspaceRoster): boolean {
  return u.sectionMenu === undefined;
}

/** One rail's mid-deploy state, across its pushes. */
export interface MidDeploy {
  /** Whether the roster last drawn came from an incumbent mid-deploy. */
  active(): boolean;
  /**
   * The rail is drawing U: enter or leave the state as it says, recording
   * each change once. Answers whether the state stands.
   */
  drawn(u: WorkspaceRoster): boolean;
}

/** A rail's mid-deploy state, out of it until a roster says otherwise. */
export function createMidDeploy(): MidDeploy {
  let active = false;
  return {
    active: () => active,
    drawn(u) {
      const now = incumbentRoster(u);
      if (now === active) return active;
      active = now;
      const spaces = u.repository?.spaces.length ?? 0;
      if (now) {
        log.info("the daemon serving is of an earlier build, mid-deploy; the Open section waits for the new build", {
          operation: "sidebar.mid-deploy.entered",
          context: { spaces },
        });
      } else {
        log.info("the daemon serving is this build's again; the Open section is drawn", {
          operation: "sidebar.mid-deploy.left",
          context: { spaces },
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
