/**
 * title-menu — THE RAIL'S ONE TITLE MENU: a title with its caret, and the
 * dropdown of options hung under it, each with its check mark on the one
 * shown. Two titles draw it and nothing else does: the rail head's app
 * switcher (Workspaces, Chat; `threads.ts`) and the section heading (Open,
 * Recently Merged, Backlog; `section-heading.ts`, owner ruling A6 of
 * `docs/PLAN-sidebar-spaces-and-leads.md`), so the two look and behave alike.
 *
 * The menu is one of the rail's dropdowns (`dropdowns.ts`): opening it closes
 * any other, and the rail's one dismiss rule closes it.
 */
import { createControl, type Control } from "../control.js";
import type { Dropdowns } from "./dropdowns.js";

/** One option of a title menu. */
export interface TitleMenuOption {
  /** The option's name, drawn verbatim. */
  label: string;
  /** The option is the one shown: drawn with the check mark. */
  shown: boolean;
  /** The data attribute naming the option, and its value. */
  attribute: readonly [name: string, value: string];
  /** What a pick does, once the menu has closed. */
  pick(): void;
}

/** How one title menu is told apart from another. */
export interface TitleMenuSpec {
  /** The dropdown kind the menu registers as (`dropdowns.ts`). */
  kind: string;
  /** The data attribute the title wears. */
  titleAttribute: string;
  /** The data attribute the menu wears. */
  menuAttribute: string;
  /** A class the anchor wears beside `sb-title-anchor`, for a title placed elsewhere than the rail's head. */
  anchorClass?: string;
}

/** A title menu as drawn. */
export interface TitleMenu {
  /** The anchor the title and its menu stand in: the menu hangs from it. */
  anchor: HTMLElement;
  /** The title: the control a click on opens or closes the menu. */
  title: Control;
  /** The menu. */
  menu: HTMLElement;
  /** Draw NODES as the title's text, before its caret. */
  setTitle(...nodes: Node[]): void;
  /** Draw OPTIONS as the menu's, in order. */
  setOptions(options: readonly TitleMenuOption[]): void;
}

/** The class of a title's caret. */
export const TITLE_CARET_CLASS = "sb-title-caret";

/** Create a title menu as SPEC says, its dropdown registered with DROPDOWNS. */
export function createTitleMenu(dropdowns: Dropdowns, spec: TitleMenuSpec): TitleMenu {
  const title = createControl();
  title.className = "sb-title";
  title.setAttribute(spec.titleAttribute, "");
  const caret = document.createElement("span");
  caret.className = TITLE_CARET_CLASS;
  caret.textContent = "▾";
  title.append(caret);
  const menu = document.createElement("div");
  menu.className = "sb-apps-menu";
  menu.setAttribute(spec.menuAttribute, "");
  menu.hidden = true;
  const anchor = document.createElement("span");
  anchor.className = "sb-title-anchor";
  if (spec.anchorClass !== undefined) anchor.classList.add(spec.anchorClass);
  anchor.append(title, menu);

  const close = (): void => {
    menu.hidden = true;
    title.classList.remove("open");
    dropdowns.released(menu);
  };
  title.addEventListener("click", () => {
    if (!menu.hidden) {
      close();
      return;
    }
    menu.hidden = false;
    title.classList.add("open");
    dropdowns.opened({ kind: spec.kind, element: menu, openers: [title], close });
  });

  return {
    anchor,
    title,
    menu,
    setTitle(...nodes) {
      title.replaceChildren(...nodes, caret);
    },
    setOptions(options) {
      menu.replaceChildren(
        ...options.map((option) => {
          const button = createControl();
          button.setAttribute(option.attribute[0], option.attribute[1]);
          const check = document.createElement("span");
          check.className = "sb-app-check";
          check.textContent = option.shown ? "✓" : "";
          const text = document.createElement("span");
          text.textContent = option.label;
          button.append(check, text);
          button.addEventListener("click", () => {
            close();
            option.pick();
          });
          return button;
        }),
      );
    },
  };
}
