// @vitest-environment jsdom
import { afterEach, describe, expect, it, vi } from "vitest";
import { ADD_CONTROL_CLASS, drawAddControl } from "../../src/sidebar/add-control.js";

afterEach(() => {
  document.body.replaceChildren();
});

/** A "+" drawn inside a header that records the clicks reaching it. */
function inHeader(ownsClick: boolean) {
  const header = document.createElement("div");
  const reached = vi.fn();
  header.addEventListener("click", reached);
  const onClick = vi.fn();
  const button = drawAddControl({ attribute: ["data-adds", "thing"], title: "new thing", onClick, ownsClick });
  header.appendChild(button);
  document.body.appendChild(header);
  return { button, reached, onClick };
}

describe("drawAddControl", () => {
  it("draws the sidebar's one plus: its class, its glyph, its attribute and its title", () => {
    const { button } = inHeader(true);
    expect([button.className, button.textContent, button.getAttribute("data-adds"), button.title]).toEqual([
      ADD_CONTROL_CLASS,
      "+",
      "thing",
      "new thing",
    ]);
  });

  it("runs its click", () => {
    const { button, onClick } = inHeader(true);
    button.click();
    expect(onClick).toHaveBeenCalledTimes(1);
  });

  it("keeps a click it owns from the header it sits in", () => {
    const { button, reached } = inHeader(true);
    button.click();
    expect(reached).not.toHaveBeenCalled();
  });

  it("lets a click it does not own reach the header", () => {
    const { button, reached } = inHeader(false);
    button.click();
    expect(reached).toHaveBeenCalledTimes(1);
  });
});
