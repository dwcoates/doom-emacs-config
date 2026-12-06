// @vitest-environment jsdom
/**
 * THE REPOSITORY GROUPS' FOLDS (owner requests, 2026-10-31 and 2026-11-01):
 * each Recently Merged group open until a click folds it, the click lasting
 * until the user is done with the rail.
 */
import { FOLDED_CLASS } from "../../src/sidebar/folded-class.js";
import { describe, expect, it } from "vitest";
import {
  DEPLOYS_GROUP_CLASS,
  DEPLOYS_REPOSITORY_ATTRIBUTE,
  DEPLOYS_SECTION_ATTRIBUTE,
  createDeploysFold,
  deploysGroupRepository,
  deploysGroupSection,
  foldKeyOf,
  installDeploysFoldReset,
} from "../../src/sidebar/deploys-fold.js";
import { createFocusLeft, type FocusLeftSource } from "../../src/focus-left.js";
import { createPresence } from "../../src/presence.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";

/** A Recently Merged group of REPOSITORY. */
function group(repository: string): HTMLElement {
  const el = document.createElement("div");
  el.className = DEPLOYS_GROUP_CLASS;
  el.setAttribute(DEPLOYS_SECTION_ATTRIBUTE, "recently-merged");
  el.setAttribute(DEPLOYS_REPOSITORY_ATTRIBUTE, repository);
  return el;
}

/** A rail holding GROUPS. */
function rail(...groups: HTMLElement[]): HTMLElement {
  const root = document.createElement("div");
  root.append(...groups);
  return root;
}

/** The page's focus-left signal, fired by hand through its own writer. */
function manualFocus(): FocusLeftSource {
  return createFocusLeft(window, createPresence(document, true));
}

describe("foldKeyOf", () => {
  it("keys a Recently Merged group by its section and repository", () => {
    expect(foldKeyOf(group("r1"))).toBe("recently-merged:r1");
  });
});

describe("createDeploysFold", () => {
  it("paints a Recently Merged group open", () => {
    const g = group("r1");
    createDeploysFold(rail(g), () => undefined).paint(g);
    expect(g.classList.contains(FOLDED_CLASS)).toBe(false);
  });

  it.each([
    { name: "folds a group on the first toggle", toggles: 1, want: true },
    { name: "opens it again on the second toggle", toggles: 2, want: false },
  ])("$name, repainting the group", ({ toggles, want }) => {
    const g = group("r1");
    const folds = createDeploysFold(rail(g), () => undefined);
    for (let i = 0; i < toggles; i += 1) folds.toggle(g);
    expect([folds.folded(g), g.classList.contains(FOLDED_CLASS)]).toEqual([want, want]);
  });

  it("keeps one repository's choice off another's group", () => {
    const folds = createDeploysFold(document, () => undefined);
    folds.toggle(group("r1"));
    expect(folds.folded(group("r2"))).toBe(false);
  });

  it.each([
    { name: "drops every choice on a reset", reset: true, want: false },
    { name: "keeps the choices without one", reset: false, want: true },
  ])("$name", ({ reset, want }) => {
    const g = group("r1");
    const folds = createDeploysFold(rail(g), () => undefined);
    folds.toggle(g);
    if (reset) folds.reset("the focus left");
    expect([folds.folded(g), g.classList.contains(FOLDED_CLASS)]).toEqual([want, want]);
  });

  it("tells its rail to refit on each change, and not on a reset with no choice standing", () => {
    const g = group("r1");
    let refits = 0;
    const folds = createDeploysFold(rail(g), () => (refits += 1));
    folds.reset("nothing to reset");
    folds.toggle(g);
    folds.reset("the focus left");
    expect(refits).toBe(2);
  });

  it("refuses a group that names no repository", () => {
    const folds = createDeploysFold(document, () => undefined);
    const nameless = group("r1");
    nameless.removeAttribute(DEPLOYS_REPOSITORY_ATTRIBUTE);
    expect(() => folds.toggle(nameless)).toThrow(/carries no data-repository/);
  });

  it("refuses a group that names no section", () => {
    const folds = createDeploysFold(document, () => undefined);
    const sectionless = group("r1");
    sectionless.removeAttribute(DEPLOYS_SECTION_ATTRIBUTE);
    expect(() => folds.toggle(sectionless)).toThrow(/carries no data-group-section/);
  });

  it("records a toggle with its group and what caused it, at debug", async () => {
    const capture = captureLogRecords("debug");
    createDeploysFold(document, () => undefined).toggle(group("r1"));
    const record = await forwardedRecord(capture, "sidebar.deploys-fold");
    expect([record.level.case, record.context]).toMatchObject([
      "debug",
      { group: "recently-merged:r1", folded: true, why: "its header was clicked" },
    ]);
  });

  it("records a reset with the groups it let go and why, at debug", async () => {
    const folds = createDeploysFold(document, () => undefined);
    folds.toggle(group("r1"));
    const capture = captureLogRecords("debug");
    folds.reset("the focus left");
    const record = await forwardedRecord(capture, "sidebar.deploys-fold");
    expect(record.context).toMatchObject({ groups: ["recently-merged:r1"], why: "the focus left" });
  });
});

describe("installDeploysFoldReset", () => {
  /** A rail host with an open row, and a Deploys group holding a merged row. */
  function host(): { el: HTMLElement; g: HTMLElement } {
    const el = document.createElement("div");
    el.innerHTML =
      '<div data-roster-row="open"><span class="name">open</span></div>' +
      `<div class="${DEPLOYS_GROUP_CLASS}" ${DEPLOYS_SECTION_ATTRIBUTE}="recently-merged" ${DEPLOYS_REPOSITORY_ATTRIBUTE}="r1">` +
      '<div data-roster-row="merged"><span class="name">merged</span></div></div>' +
      '<div class="sb-empty"></div>';
    document.body.replaceChildren(el);
    return { el, g: el.querySelector<HTMLElement>(`.${DEPLOYS_GROUP_CLASS}`)! };
  }

  it.each([
    { name: "resets on a click on an open row", target: '[data-roster-row="open"] .name', want: false },
    { name: "keeps the choice on a click on a group's merged row", target: '[data-roster-row="merged"] .name', want: true },
    { name: "keeps the choice on a click on no workspace", target: ".sb-empty", want: true },
  ])("$name", ({ target, want }) => {
    // Arrange
    const { el, g } = host();
    const folds = createDeploysFold(el, () => undefined);
    folds.toggle(g);
    installDeploysFoldReset(el, folds, manualFocus());
    // Act
    (el.querySelector(target) as HTMLElement).click();
    // Assert
    expect(folds.folded(g)).toBe(want);
  });

  it("resets when the focus leaves the page", () => {
    const { el, g } = host();
    const focus = manualFocus();
    const folds = createDeploysFold(el, () => undefined);
    folds.toggle(g);
    installDeploysFoldReset(el, folds, focus);
    focus.left("the page lost focus");
    expect(folds.folded(g)).toBe(false);
  });

  it("resets on a click a row's own handler stops, since it listens first", () => {
    const { el, g } = host();
    el.querySelector('[data-roster-row="open"]')!.addEventListener("click", (event) => event.stopPropagation());
    const folds = createDeploysFold(el, () => undefined);
    folds.toggle(g);
    installDeploysFoldReset(el, folds, manualFocus());
    (el.querySelector('[data-roster-row="open"] .name') as HTMLElement).click();
    expect(folds.folded(g)).toBe(false);
  });

  it("hears nothing once uninstalled", () => {
    const { el, g } = host();
    const focus = manualFocus();
    const folds = createDeploysFold(el, () => undefined);
    folds.toggle(g);
    installDeploysFoldReset(el, folds, focus)();
    focus.left("the page lost focus");
    (el.querySelector('[data-roster-row="open"] .name') as HTMLElement).click();
    expect(folds.folded(g)).toBe(true);
  });
});

describe("deploysGroupSection", () => {
  it("answers a Recently Merged group's section", () => {
    expect(deploysGroupSection(group("r1"), "op")).toBe("recently-merged");
  });

  it("refuses and logs a group naming another section under the caller's operation", async () => {
    const g = group("r1");
    g.setAttribute(DEPLOYS_SECTION_ATTRIBUTE, "deploys");
    const capture = captureLogRecords("error");
    expect(() => deploysGroupSection(g, "sidebar.test-op")).toThrow(/^sidebar\.test-op: a repository group carries no data-group-section$/);
    const record = await forwardedRecord(capture, "sidebar.test-op");
    expect(record.context).toMatchObject({ attribute: DEPLOYS_SECTION_ATTRIBUTE, found: "deploys" });
  });
});

describe("deploysGroupRepository", () => {
  it("answers the repository a group names", () => {
    expect(deploysGroupRepository(group("r1"), "op")).toBe("r1");
  });

  it.each([
    { name: "a group naming no repository", value: null },
    { name: "a group naming an empty repository", value: "" },
  ])("refuses $name under the caller's operation", ({ value }) => {
    // Arrange
    const g = group("r1");
    if (value === null) g.removeAttribute(DEPLOYS_REPOSITORY_ATTRIBUTE);
    else g.setAttribute(DEPLOYS_REPOSITORY_ATTRIBUTE, value);
    // Act + Assert
    expect(() => deploysGroupRepository(g, "sidebar.test-op")).toThrow(/^sidebar\.test-op: a repository group carries no data-repository$/);
  });

  it("logs a refusal under the caller's operation with what it found", async () => {
    // Arrange
    const g = group("r1");
    g.setAttribute(DEPLOYS_REPOSITORY_ATTRIBUTE, "");
    const capture = captureLogRecords("error");
    // Act
    expect(() => deploysGroupRepository(g, "sidebar.test-op")).toThrow();
    // Assert
    const record = await forwardedRecord(capture, "sidebar.test-op");
    expect(record.context).toMatchObject({ attribute: DEPLOYS_REPOSITORY_ATTRIBUTE, found: "" });
  });
});
