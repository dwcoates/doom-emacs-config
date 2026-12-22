/**
 * section-heading — THE ONE SECTION HEADING (owner rulings A6, A14 and B25,
 * `docs/PLAN-sidebar-spaces-and-leads.md`, section 4 "Section heading";
 * `docs/protobuf-design/2026-12-05-section-heading-menu.md`).
 *
 * Open, Recently Merged and Backlog are mutually exclusive: the rail draws
 * only the section `WorkspaceRoster.section_menu.shown` names, where the Open
 * section stands, and that section's own header is the heading. Its text is
 * the header as each section draws it (the Open label with its count, the
 * Recently Merged and Backlog headers), wrapped in the rail's one title menu
 * (`title-menu.ts`), so a click on it drops the menu of the three, drawn and
 * behaving as the app switcher's. A pick asks UpdateSidebarView to show that
 * section (`show_section`, echoing the option's token); the daemon holds which
 * section is shown, so every page draws the same one, and nothing here returns
 * the rail to Open on its own (A14). THE HEADING NEVER FOLDS.
 */
import { create } from "@bufbuild/protobuf";
import {
  UpdateSidebarViewRequestSchema,
  UpdateSidebarViewResponseSchema,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_sidebar_view_pb";
import type { RosterSectionMenu, RosterShownSection } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { createLogger } from "../log.js";
import type { DaemonContext } from "../rpc/context.js";
import { sendGesture } from "../rpc/gesture.js";
import { requireCase, requireMessage, unreachableArm } from "../rpc/strict.js";
import { ADD_CONTROL_CLASS } from "./add-control.js";
import type { Dropdowns } from "./dropdowns.js";
import { createTitleMenu, type TitleMenu, type TitleMenuOption } from "./title-menu.js";

const log = createLogger("webapp.sidebar.section-heading");

/** Which of the three sections is shown, by its arm. */
export type ShownSection = "open" | "recentlyMerged" | "backlog";

/** The class the heading's anchor wears beside `sb-title-anchor`. */
export const SECTION_HEADING_CLASS = "sb-section-heading";

/** The attribute the heading's title wears. */
export const SECTION_TITLE_ATTRIBUTE = "data-section-title";

/** The attribute the heading's menu wears. */
export const SECTION_MENU_ATTRIBUTE = "data-section-menu";

/** The attribute each of the menu's options names its section on. */
export const SECTION_OPTION_ATTRIBUTE = "data-section-option";

/** The section U (at PATH) names. EVERY arm is named; a missing or unset one is malformed. */
export function drawRosterShownSection(u: RosterShownSection | undefined, path: string): ShownSection {
  const arm = requireCase(requireMessage(u, path).section, `${path}.section`);
  switch (arm.case) {
    case "open":
    case "recentlyMerged":
    case "backlog":
      return arm.case;
    default: {
      const other: { case: string } = arm;
      return unreachableArm(`${path}.section`, other.case);
    }
  }
}

/** Each drawn section's heading, by the section's box. */
const headings = new WeakMap<HTMLElement, TitleMenu>();

/**
 * Make HEADER, the header of the section box SECTION, its section's heading:
 * every part of it but its controls (an "+") becomes the title of a title
 * menu, standing where those parts stood. The menu's options are drawn by
 * `drawSectionMenu` once the section is placed.
 */
export function makeSectionHeading(section: HTMLElement, header: HTMLElement, dropdowns: Dropdowns): void {
  const heading = createTitleMenu(dropdowns, {
    kind: "section-menu",
    titleAttribute: SECTION_TITLE_ATTRIBUTE,
    menuAttribute: SECTION_MENU_ATTRIBUTE,
    anchorClass: SECTION_HEADING_CLASS,
  });
  const parts = [...header.childNodes].filter((node) => !(node instanceof Element && node.classList.contains(ADD_CONTROL_CLASS)));
  heading.setTitle(...parts);
  header.prepend(heading.anchor);
  headings.set(section, heading);
}

/** The options U (at PATH) draws, each picking its section through PICK. */
export function sectionMenuOptions(
  u: RosterSectionMenu,
  path: string,
  pick: (section: RosterShownSection, label: string) => void,
): TitleMenuOption[] {
  return u.options.map((option, i) => {
    const optionPath = `${path}.options[${i}]`;
    const label = requireMessage(option.label, `${optionPath}.label`).text;
    const section = requireMessage(option.section, `${optionPath}.section`);
    const name = drawRosterShownSection(section, `${optionPath}.section`);
    return { label, shown: option.shown !== undefined, attribute: [SECTION_OPTION_ATTRIBUTE, name], pick: () => pick(section, label) };
  });
}

/** The operation a refused pick is recorded under: the next roster is the answer. */
const PICK_REFUSED = "sidebar.section-menu-refused";

/**
 * Ask the daemon through CTX to show the section SHOWN, named LABEL in the
 * log: the one `show_section` gesture every control that changes the shown
 * section sends.
 */
export function showSection(ctx: DaemonContext, shown: RosterShownSection, label: string): void {
  log.info("showing the {label} section", { operation: "sidebar.show-section", context: { section: shown.section.case } }, { label });
  void sendGesture(
    ctx,
    "UpdateSidebarView",
    PICK_REFUSED,
    (client) => client.updateSidebarView(create(UpdateSidebarViewRequestSchema, { change: { case: "showSection", value: { section: shown } } })),
    UpdateSidebarViewResponseSchema,
  );
}

/**
 * Draw U's options (at PATH) in the menu of SECTION's heading, each pick
 * asking the daemon through CTX to show its section. A section drawn with no
 * heading is a broken invariant.
 */
export function drawSectionMenu(section: HTMLElement, u: RosterSectionMenu, path: string, ctx: DaemonContext): void {
  const heading = headings.get(section);
  if (heading === undefined) throw new Error(`invariant: the section shown is drawn without its heading (${path})`);
  heading.setOptions(
    sectionMenuOptions(u, path, (shown, label) => showSection(ctx, shown, label)),
  );
}
