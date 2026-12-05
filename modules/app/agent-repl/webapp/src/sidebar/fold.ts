/**
 * fold — THE ONE FOLD every daemon-held sidebar fold draws: the gesture that
 * asks for the other fold, and the tracking that paints the wire's fold
 * unless this page's own ask is still in flight (`view.ts`).
 *
 * TWO KINDS OF THING FOLD, through the one gesture (`sectionFold`):
 *
 *   - A SPACE (frontend.v1.RosterOpenRow.children_fold): a repository, a
 *     subsection, the one-shots, the merge queue's space, or a parent
 *     workspace, each folded by naming its lead (`spaceFold`, the
 *     UpdateSidebarView `fold_section.space` arm). A collapsed space's rows
 *     are hidden by their own fold cover (frontend.v1.RosterOpenRow.fold_cover),
 *     their tabs are folded off the Emacs tab bar, and the daemon stands their
 *     sessions down. NO COLLAPSE IS REFUSED: one that covers the selection
 *     selects the space's lead as it folds.
 *   - A BAND SECTION of the rail (Open, Merge Queue, Recently Merged,
 *     Backlog), each by its own arm (`FoldTarget`), whose header is its fold
 *     control (`foldOnClick`).
 *
 * A space is folded by a click on its header or row while its lead is the
 * selection (owner rulings B8 and B9, `docs/PLAN-sidebar-spaces-and-leads.md`);
 * the drawers (`row.ts`, `roster.ts`, `subsections.ts`) apply that click rule
 * and ask the fold through here.
 */
import { FOLDED_CLASS } from "./folded-class.js";
import type { MessageInitShape } from "@bufbuild/protobuf";
import type { SidebarViewFoldSectionSchema } from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_sidebar_view_pb";
import type { RosterOpenRowChildrenFold } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import type { WorkspaceRef } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import type { SidebarContext } from "./context.js";
import { BACKLOG_FOLD_KEY, MERGED_FOLD_KEY, spaceFoldKey } from "./context.js";
import { BACKLOG_SECTION_CLASS, MERGED_SECTION_CLASS } from "./section-classes.js";
import { queryAll } from "../dom.js";
import type { FocusLeft } from "../focus-left.js";
import { createLogger } from "../log.js";
import { requireCase, unreachableArm } from "../rpc/strict.js";
import { changeView } from "./view-change.js";
import { FOLD_CONTROL_ATTRIBUTE, foldViewKey, paintFoldControl, paintSectionFold } from "./view.js";

const log = createLogger("webapp.sidebar.fold");

/**
 * What a fold gesture does, handed the box that folds and the control the
 * gesture landed on.
 */
export type FoldGesture = (section: HTMLElement, control: HTMLElement) => void;

/** Which section or space an UpdateSidebarView fold names. */
export type FoldTarget = MessageInitShape<typeof SidebarViewFoldSectionSchema>["section"];

/**
 * A fold's gesture: the other fold, painted on every copy of the box at once
 * and asked of the daemon, whose push carries it to every page
 * (`view-change.ts`). Selecting a workspace inside a collapsed fold opens
 * nothing: the roster draws that workspace alone inside the fold while it is
 * the selection (`frontend.v1.RosterOpenRow.fold_cover`).
 */
export function sectionFold(sc: SidebarContext, foldKey: string, target: FoldTarget): FoldGesture {
  return (section, control) => {
    const collapse = !section.classList.contains(FOLDED_CLASS);
    // NO SPACE IS FOLDED MID-DEPLOY (`mid-deploy.ts`): the daemon serving is
    // the build before spaces, which reads the `space` arm as another fold.
    if (target?.case === "space" && sc.midDeploy.active()) {
      log.info("the daemon serving is mid-deploy; a space's fold gesture asks nothing", {
        operation: "sidebar.fold.mid-deploy",
        context: { section: foldKey, collapse },
      });
      return;
    }
    // A FOLD THAT ASKS IS RECORDED at info: a collapse hides a space's
    // workspaces and stands down the ones it does not spare, so the daemon's
    // fold record (named by this connection's request id) is matched to the
    // gesture that asked for it.
    log.info(collapse ? "the section's fold gesture asks the daemon to collapse it" : "the section's fold gesture asks the daemon to expand it", {
      operation: "sidebar.fold.asked",
      context: { section: foldKey, collapse },
    });
    void changeView(sc, {
      key: foldViewKey(foldKey),
      value: collapse,
      control,
      change: {
        case: "foldSection",
        value: {
          section: target,
          fold: collapse ? { case: "collapse", value: {} } : { case: "expand", value: {} },
        },
      },
    });
  };
}

/**
 * Fold SECTION as the wire says (WIRE_FOLDED), unless this page's own ask
 * under FOLD_KEY is still in flight, and keep it painted as the ask settles.
 */
export function trackDaemonFold(section: HTMLElement, foldKey: string, wireFolded: boolean, sc: SidebarContext): void {
  const folded = sc.view.track(foldViewKey(foldKey), wireFolded, (value) => paintSectionFold(section, value));
  section.classList.toggle(FOLDED_CLASS, folded);
}

/**
 * Make HEADER the fold control of SECTION: a click on it asks GESTURE for
 * the other fold. THE SIDEBAR DRAWS NO FOLD TRIANGLE (owner request,
 * 2026-10-31): the header itself is what is clicked, and it reports the fold
 * as the control (`[data-section-fold][data-folded]`, `view.ts`). A drag
 * from the header is no click (`drag.ts` swallows the click a drag leaves),
 * so a header that is also a drag grip both folds and drags. A control
 * inside the header stops its own click.
 */
export function foldOnClick(header: HTMLElement, section: HTMLElement, gesture: FoldGesture): void {
  markFoldControl(header, section);
  header.addEventListener("click", () => gesture(section, header));
}

/**
 * Make CONTROL report SECTION's fold as its fold control does
 * (`[data-section-fold][data-folded]`, `view.ts`), without wiring a click: a
 * space's header folds only while its lead is the selection, so its own click
 * rule asks the gesture (`spaceFold`).
 */
export function markFoldControl(control: HTMLElement, section: HTMLElement): void {
  control.setAttribute(FOLD_CONTROL_ATTRIBUTE, "");
  paintFoldControl(control, section.classList.contains(FOLDED_CLASS));
}

/**
 * A section's two-arm fold oneof, as every folding section spells it: the arm
 * IS the fold, each a dedicated empty message.
 */
export type RosterSectionFold =
  | { case: "expanded"; value: unknown }
  | { case: "collapsed"; value: unknown }
  | { case: undefined; value?: undefined };

/** Whether a section is collapsed. EVERY arm is named; unset is malformed. */
export function drawRosterSectionFold(fold: RosterSectionFold, path: string): boolean {
  const arm = requireCase(fold, path);
  switch (arm.case) {
    case "expanded":
      return false;
    case "collapsed":
      return true;
    default: {
      const other: { case: string } = arm;
      return unreachableArm(path, other.case);
    }
  }
}

/**
 * Whether the space fold U at PATH (frontend.v1.RosterOpenRow.children_fold)
 * is collapsed. EVERY arm is named; unset is malformed.
 */
export function drawRosterChildrenFold(u: RosterOpenRowChildrenFold, path: string): boolean {
  return drawRosterSectionFold(u.fold, `${path}.fold`);
}

/** A space's fold as drawn: its page key, and the gesture that asks for its other fold. */
export interface SpaceFold {
  foldKey: string;
  gesture: FoldGesture;
}

/**
 * The fold of the space LEAD leads, drawn on BOX as FOLD (at PATH) says unless
 * this page's own ask is in flight (`trackDaemonFold`), and its gesture, which
 * asks UpdateSidebarView to fold the space by naming its lead
 * (`fold_section.space`). Every kind of space folds through here: a
 * repository, a subsection, the one-shots, the merge queue's space and a
 * parent workspace's children.
 */
export function spaceFold(
  box: HTMLElement,
  sc: SidebarContext,
  lead: WorkspaceRef,
  fold: RosterOpenRowChildrenFold,
  path: string,
): SpaceFold {
  const foldKey = spaceFoldKey(lead.id);
  trackDaemonFold(box, foldKey, drawRosterChildrenFold(fold, path), sc);
  return { foldKey, gesture: sectionFold(sc, foldKey, { case: "space", value: lead }) };
}

/** One section that folds itself when the focus leaves the page. */
export interface FocusFoldedSection {
  /** The class the section is drawn with (`band-fit.ts`). */
  className: string;
  /** The page key its fold is held under (`context.ts`). */
  foldKey: string;
  /** The section UpdateSidebarView folds. */
  target: FoldTarget;
}

/**
 * THE SECTIONS THAT FOLD THEMSELVES WHEN THE FOCUS LEAVES THE PAGE (owner
 * request, 2026-11-01): Recently Merged, as its groups did while they sat in
 * the Deploys section, and the Backlog. Each is a glance at settled or put-away
 * workspaces, opened by a click on its header and folded again once the
 * user is done with the rail.
 */
export const FOCUS_FOLDED_SECTIONS: readonly FocusFoldedSection[] = [
  { className: MERGED_SECTION_CLASS, foldKey: MERGED_FOLD_KEY, target: { case: "recentlyMerged", value: {} } },
  { className: BACKLOG_SECTION_CLASS, foldKey: BACKLOG_FOLD_KEY, target: { case: "backlog", value: {} } },
];

/**
 * Fold every `FOCUS_FOLDED_SECTIONS` section drawn open under HOST whenever
 * FOCUS leaves the page, through the section's own fold gesture
 * (`sectionFold`), so the collapse is painted at once and asked of the
 * daemon as a click on its header would be. A section folded already, or
 * left out of the rail, asks nothing. Answers the uninstall.
 *
 * A drawn section always carries its header as its fold control; one that
 * does not is a broken invariant, logged and thrown.
 */
export function installFocusFold(host: HTMLElement, sc: SidebarContext, focus: FocusLeft): () => void {
  return focus.onLeft((why) => {
    for (const shape of FOCUS_FOLDED_SECTIONS) {
      for (const section of queryAll<HTMLElement>(host, `.sb-pane > .${shape.className}`)) {
        if (section.hidden || section.classList.contains(FOLDED_CLASS)) continue;
        const control = section.querySelector<HTMLElement>(`:scope > [${FOLD_CONTROL_ATTRIBUTE}]`);
        if (control === null) {
          log.error("a section cannot fold itself as the focus leaves: it is drawn without its fold control", {
            operation: "sidebar.fold.focus-left",
            context: { section: shape.foldKey, why },
          });
          throw new Error(`section fold: the ${shape.foldKey} section has no fold control`);
        }
        log.debug("folding a section as the focus left the page", {
          operation: "sidebar.fold.focus-left",
          context: { section: shape.foldKey, why },
        });
        sectionFold(sc, shape.foldKey, shape.target)(section, control);
      }
    }
  });
}
