// @vitest-environment jsdom
/** The one control; the proof nothing in src builds a `<button>` itself is rules/control.rules.test.ts. */
import { afterEach, describe, expect, it } from "vitest";
import { CONTROL_SELECTOR, armButtonRole, createControl, isControl, labelledControl, onOwnClick, setControlsDisabled, whileControlsDisabled } from "../src/control.js";
import { captureLogRecords, forwardedRecord } from "./log-capture.js";

afterEach(() => {
  document.body.innerHTML = "";
});

/** A mounted control, counting the clicks that reach its own handler. */
function mounted(): { control: ReturnType<typeof createControl>; clicks: () => number } {
  const control = createControl();
  document.body.append(control);
  let clicks = 0;
  control.addEventListener("click", () => clicks++);
  return { control, clicks: () => clicks };
}

/** Press KEY on EL: its keydown, then its keyup. */
function press(el: HTMLElement, key: string): void {
  el.dispatchEvent(new KeyboardEvent("keydown", { key, bubbles: true, cancelable: true }));
  el.dispatchEvent(new KeyboardEvent("keyup", { key, bubbles: true, cancelable: true }));
}

describe("createControl", () => {
  it("is an ar-button element, never a button", () => {
    expect(createControl().localName).toBe("ar-button");
  });

  it("carries the button role", () => {
    expect(createControl().getAttribute("role")).toBe("button");
  });

  it("is focusable", () => {
    expect(createControl().tabIndex).toBe(0);
  });

  it("starts enabled", () => {
    expect(createControl().disabled).toBe(false);
  });

  it("reflects disabled as aria-disabled", () => {
    // Arrange
    const control = createControl();
    // Act
    control.disabled = true;
    // Assert
    expect(control.getAttribute("aria-disabled")).toBe("true");
  });

  it("leaves the tab order while disabled", () => {
    // Arrange
    const control = createControl();
    // Act
    control.disabled = true;
    // Assert
    expect(control.tabIndex).toBe(-1);
  });

  it("drops aria-disabled and rejoins the tab order when re-enabled", () => {
    // Arrange
    const control = createControl();
    control.disabled = true;
    // Act
    control.disabled = false;
    // Assert
    expect([control.hasAttribute("aria-disabled"), control.tabIndex]).toEqual([false, 0]);
  });

  it("reads disabled off the attribute, so a morphed attribute is the state", () => {
    // Arrange
    const control = createControl();
    // Act
    control.setAttribute("aria-disabled", "true");
    // Assert
    expect(control.disabled).toBe(true);
  });

  it("activates on Enter", () => {
    // Arrange
    const { control, clicks } = mounted();
    // Act
    control.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true, cancelable: true }));
    // Assert
    expect(clicks()).toBe(1);
  });

  it("activates on Space when the key comes up", () => {
    // Arrange
    const { control, clicks } = mounted();
    // Act
    press(control, " ");
    // Assert
    expect(clicks()).toBe(1);
  });

  it("does not activate on Space's keydown alone", () => {
    // Arrange
    const { control, clicks } = mounted();
    // Act
    control.dispatchEvent(new KeyboardEvent("keydown", { key: " ", bubbles: true, cancelable: true }));
    // Assert
    expect(clicks()).toBe(0);
  });

  it("keeps Space from scrolling the page", () => {
    // Arrange
    const { control } = mounted();
    const event = new KeyboardEvent("keydown", { key: " ", bubbles: true, cancelable: true });
    // Act
    control.dispatchEvent(event);
    // Assert
    expect(event.defaultPrevented).toBe(true);
  });

  it("ignores other keys", () => {
    // Arrange
    const { control, clicks } = mounted();
    // Act
    press(control, "a");
    // Assert
    expect(clicks()).toBe(0);
  });

  it("activates on a click while enabled", () => {
    // Arrange
    const { control, clicks } = mounted();
    // Act
    control.click();
    // Assert
    expect(clicks()).toBe(1);
  });

  it("refuses a click while disabled", () => {
    // Arrange
    const { control, clicks } = mounted();
    control.disabled = true;
    // Act
    control.click();
    // Assert
    expect(clicks()).toBe(0);
  });

  it("refuses Enter while disabled", () => {
    // Arrange
    const { control, clicks } = mounted();
    control.disabled = true;
    // Act
    press(control, "Enter");
    // Assert
    expect(clicks()).toBe(0);
  });

  it("keeps a refused click from reaching its ancestors", () => {
    // Arrange
    const { control } = mounted();
    let reached = 0;
    document.body.addEventListener("click", () => reached++);
    control.disabled = true;
    // Act
    control.click();
    // Assert
    expect(reached).toBe(0);
  });

  it("records a refused click at debug", async () => {
    // Arrange
    const capture = captureLogRecords("debug");
    const { control } = mounted();
    control.className = "perm-button";
    control.disabled = true;
    // Act
    control.click();
    // Assert
    const record = await forwardedRecord(capture, "control.click-refused");
    expect([record.level.case, record.context]).toEqual([
      "debug",
      expect.objectContaining({ classes: "perm-button" }),
    ]);
  });
});

describe("armButtonRole", () => {
  /** A plain div, armed, counting the clicks that reach it. */
  function armed(): { el: HTMLElement; clicks: () => number } {
    const el = document.createElement("div");
    armButtonRole(el);
    document.body.append(el);
    let clicks = 0;
    el.addEventListener("click", () => clicks++);
    return { el, clicks: () => clicks };
  }

  it("gives an element the button role", () => {
    expect(armed().el.getAttribute("role")).toBe("button");
  });

  it("makes an element focusable", () => {
    expect(armed().el.tabIndex).toBe(0);
  });

  it("leaves an element already aria-disabled out of the tab order", () => {
    // Arrange
    const el = document.createElement("div");
    el.setAttribute("aria-disabled", "true");
    // Act
    armButtonRole(el);
    // Assert
    expect(el.tabIndex).toBe(-1);
  });

  it("activates an armed element on Enter", () => {
    // Arrange
    const { el, clicks } = armed();
    // Act
    el.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true, cancelable: true }));
    // Assert
    expect(clicks()).toBe(1);
  });

  it("leaves a key pressed on something inside the element to that thing", () => {
    // Arrange
    const { el, clicks } = armed();
    const inner = document.createElement("a");
    el.append(inner);
    // Act
    inner.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true, cancelable: true }));
    // Assert
    expect(clicks()).toBe(0);
  });

  it("refuses a click on an armed element while it is aria-disabled", () => {
    // Arrange
    const { el, clicks } = armed();
    el.setAttribute("aria-disabled", "true");
    // Act
    el.click();
    // Assert
    expect(clicks()).toBe(0);
  });
});

describe("isControl", () => {
  it("recognizes a control", () => {
    expect(isControl(createControl())).toBe(true);
  });

  it("refuses a native button", () => {
    expect(isControl(document.createElement("button"))).toBe(false);
  });

  it("refuses a non-element", () => {
    expect(isControl("ar-button")).toBe(false);
  });
});

describe("the one control", () => {
  it("is what the control selector finds", () => {
    // Arrange
    document.body.append(createControl());
    // Act / Assert
    expect(document.querySelectorAll(CONTROL_SELECTOR)).toHaveLength(1);
  });
});

describe("labelledControl", () => {
  it("is a control wearing the class, hook and label it was given", () => {
    // Act
    const control = labelledControl({ className: "a b", hook: ["data-x", "y"], label: "Go", onClick: () => undefined });
    // Assert
    expect([isControl(control), control.className, control.getAttribute("data-x"), control.textContent]).toEqual([
      true,
      "a b",
      "y",
      "Go",
    ]);
  });

  it("runs its click with itself, its default prevented", () => {
    // Arrange
    const seen: HTMLElement[] = [];
    const control = labelledControl({ className: "a", hook: ["data-x", "y"], label: "Go", onClick: (c) => seen.push(c) });
    document.body.append(control);
    const event = new MouseEvent("click", { bubbles: true, cancelable: true });
    // Act
    control.dispatchEvent(event);
    // Assert
    expect([seen, event.defaultPrevented]).toEqual([[control], true]);
  });

  it("runs no click while disabled", () => {
    // Arrange
    let clicks = 0;
    const control = labelledControl({ className: "a", hook: ["data-x", "y"], label: "Go", onClick: () => clicks++ });
    document.body.append(control);
    control.disabled = true;
    // Act
    control.click();
    // Assert
    expect(clicks).toBe(0);
  });
});

describe("setControlsDisabled", () => {
  /** A root holding two controls, one nested a level down. */
  const root = (): { el: HTMLElement; controls: HTMLElement[] } => {
    const el = document.createElement("div");
    const nested = document.createElement("span");
    const a = createControl();
    const b = createControl();
    nested.append(b);
    el.append(a, nested);
    return { el, controls: [a, b] };
  };

  it("disables every control under the root", () => {
    const { el, controls } = root();
    setControlsDisabled(el, true);
    expect(controls.map((c) => c.getAttribute("aria-disabled"))).toEqual(["true", "true"]);
  });

  it("re-enables every control under the root", () => {
    const { el, controls } = root();
    setControlsDisabled(el, true);
    setControlsDisabled(el, false);
    expect(controls.map((c) => c.getAttribute("aria-disabled"))).toEqual([null, null]);
  });

  it("does nothing for a root already gone", () => {
    expect(() => setControlsDisabled(null, true)).not.toThrow();
  });
});

describe("whileControlsDisabled", () => {
  /** A root holding two controls, and the aria-disabled each wears. */
  const root = (): { el: HTMLElement; states: () => (string | null)[] } => {
    const el = document.createElement("div");
    const controls = [createControl(), createControl()];
    el.append(...controls);
    return { el, states: () => controls.map((c) => c.getAttribute("aria-disabled")) };
  };

  it("disables every control under the root while the call is in flight", async () => {
    // Arrange
    const { el, states } = root();
    let seen: (string | null)[] = [];
    // Act
    await whileControlsDisabled(el, () => {
      seen = states();
      return Promise.resolve();
    });
    // Assert
    expect(seen).toEqual(["true", "true"]);
  });

  it("re-enables every control once the call resolves", async () => {
    // Arrange
    const { el, states } = root();
    // Act
    await whileControlsDisabled(el, () => Promise.resolve());
    // Assert
    expect(states()).toEqual([null, null]);
  });

  it("answers what the call resolved to", async () => {
    // Arrange
    const { el } = root();
    // Act
    const answered = await whileControlsDisabled(el, () => Promise.resolve(42));
    // Assert
    expect(answered).toBe(42);
  });

  it("re-enables every control and rethrows when the call rejects", async () => {
    // Arrange
    const { el, states } = root();
    const cause = new Error("boom");
    // Act
    const thrown = await whileControlsDisabled(el, () => Promise.reject(cause)).catch((err: unknown) => err);
    // Assert
    expect([thrown, states()]).toEqual([cause, [null, null]]);
  });

  it("runs the call for a root already gone", async () => {
    // Arrange
    let ran = false;
    // Act
    await whileControlsDisabled(null, () => {
      ran = true;
      return Promise.resolve();
    });
    // Assert
    expect(ran).toBe(true);
  });
});

describe("onOwnClick", () => {
  /** A child listened on through `onOwnClick`, inside a parent counting its clicks. */
  function clicked(): { acted: Event[]; parentClicks: number; event: MouseEvent } {
    const parent = document.createElement("div");
    const child = document.createElement("span");
    parent.appendChild(child);
    const seen = { acted: [] as Event[], parentClicks: 0, event: new MouseEvent("click", { bubbles: true, cancelable: true }) };
    parent.addEventListener("click", () => seen.parentClicks++);
    onOwnClick(child, (event) => seen.acted.push(event));
    child.dispatchEvent(seen.event);
    return seen;
  }

  it("runs the act with the click", () => {
    // Arrange / Act
    const { acted, event } = clicked();

    // Assert
    expect(acted).toEqual([event]);
  });

  it("keeps the click from the parent", () => {
    // Arrange / Act
    const { parentClicks } = clicked();

    // Assert
    expect(parentClicks).toBe(0);
  });

  it("prevents the default action", () => {
    // Arrange / Act
    const { event } = clicked();

    // Assert
    expect(event.defaultPrevented).toBe(true);
  });

  it("is what every click listener claiming its click goes through", () => {
    // Arrange
    const sources = import.meta.glob<string>("../src/**/*.{ts,tsx}", { query: "?raw", import: "default", eager: true });
    const handRolled = /addEventListener\("click",[^\n]*\{\n\s*\w+\.(?:preventDefault|stopPropagation)\(\);\n\s*\w+\.(?:preventDefault|stopPropagation)\(\);/;

    // Act
    const files = Object.keys(sources).filter((file) => file !== "../src/control.ts" && handRolled.test(sources[file]));

    // Assert
    expect(files).toEqual([]);
  });
});
