// @vitest-environment jsdom
// The rail's one title menu. See src/sidebar/title-menu.ts.
import { afterEach, describe, expect, it } from "vitest";
import { createDropdowns } from "../../src/sidebar/dropdowns.js";
import { createTitleMenu } from "../../src/sidebar/title-menu.js";

/** A title menu titled TEXT, with two options recording their picks. */
function drawn(text = "Name") {
  const picks: string[] = [];
  const menu = createTitleMenu(createDropdowns(), { kind: "test-menu", titleAttribute: "data-t", menuAttribute: "data-m", anchorClass: "extra" });
  const name = document.createElement("span");
  name.textContent = text;
  menu.setTitle(name);
  menu.setOptions([
    { label: "A", shown: true, attribute: ["data-o", "a"], pick: () => picks.push("a") },
    { label: "B", shown: false, attribute: ["data-o", "b"], pick: () => picks.push("b") },
  ]);
  document.body.appendChild(menu.anchor);
  return { menu, picks };
}

afterEach(() => document.body.replaceChildren());

describe("createTitleMenu", () => {
  it("draws the title's text before its caret", () => {
    expect([...drawn().menu.title.children].map((el) => el.className || el.textContent)).toEqual(["Name", "sb-title-caret"]);
  });

  it("draws the anchor with its title and its hidden menu", () => {
    const { menu } = drawn();
    expect([menu.anchor.className, menu.title.hasAttribute("data-t"), menu.menu.hasAttribute("data-m"), menu.menu.hidden]).toEqual([
      "sb-title-anchor extra",
      true,
      true,
      true,
    ]);
  });

  it("checks the option shown and no other", () => {
    expect([...drawn().menu.menu.querySelectorAll(".sb-app-check")].map((c) => c.textContent)).toEqual(["✓", ""]);
  });

  it("opens the menu on a click of the title, and closes it on a second", () => {
    const { menu } = drawn();
    menu.title.click();
    const opened = [menu.menu.hidden, menu.title.classList.contains("open")];
    menu.title.click();
    expect([opened, [menu.menu.hidden, menu.title.classList.contains("open")]]).toEqual([
      [false, true],
      [true, false],
    ]);
  });

  it("runs an option's pick and closes the menu", () => {
    const { menu, picks } = drawn();
    menu.title.click();
    (menu.menu.querySelector('[data-o="b"]') as HTMLElement).click();
    expect([picks, menu.menu.hidden]).toEqual([["b"], true]);
  });

  it("replaces the title's text, keeping its caret", () => {
    const { menu } = drawn();
    const other = document.createElement("b");
    other.textContent = "Other";
    menu.setTitle(other);
    expect(menu.title.textContent).toBe("Other▾");
  });
});
