// @vitest-environment jsdom
// The one fold every daemon-held sidebar fold draws. See src/sidebar/fold.ts.
import { create, type MessageInitShape } from "@bufbuild/protobuf";
import { afterEach, describe, expect, it, vi } from "vitest";
import {
  UpdateSidebarViewResponseSchema,
  type UpdateSidebarViewRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_sidebar_view_pb";
import { RosterOpenRowChildrenFoldSchema } from "../../../proto/gen/ts/frontend/v1/sidebar_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import {
  foldOnClick,
  markFoldControl,
  drawRosterChildrenFold,
  drawRosterSectionFold,
  sectionFold,
  spaceFold,
  trackDaemonFold,
} from "../../src/sidebar/fold.js";
import { spaceFoldKey } from "../../src/sidebar/context.js";
import { foldViewKey } from "../../src/sidebar/view.js";
import { spyLog } from "../log-spy.js";
import { MalformedView } from "../../src/rpc/malformed.js";
import { appContext, sidebarContext } from "./harness.js";

type FoldInit = MessageInitShape<typeof RosterOpenRowChildrenFoldSchema>;

const COLLAPSED: FoldInit = { fold: { case: "collapsed", value: {} } };
const EXPANDED: FoldInit = { fold: { case: "expanded", value: {} } };

const LEAD = create(WorkspaceRefSchema, { id: "lead-1", dir: "/w/lead-1" });

/**
 * A sidebar whose daemon records every UpdateSidebarView and answers success;
 * `first` settles with the first request the daemon receives.
 */
function recording(): { asked: UpdateSidebarViewRequest[]; first: Promise<UpdateSidebarViewRequest>; sc: ReturnType<typeof sidebarContext> } {
  const asked: UpdateSidebarViewRequest[] = [];
  let received: (request: UpdateSidebarViewRequest) => void = () => undefined;
  const first = new Promise<UpdateSidebarViewRequest>((resolve) => (received = resolve));
  const sc = sidebarContext(
    appContext({
      updateSidebarView: (request) => {
        asked.push(request);
        received(request);
        return create(UpdateSidebarViewResponseSchema, { result: { case: "success", value: {} } });
      },
    }),
  );
  return { asked, first, sc };
}

/** The section and fold a fold request names. */
const foldOf = (request: UpdateSidebarViewRequest): unknown[] =>
  request.change.case === "foldSection"
    ? [
        request.change.value.section.case,
        request.change.value.section.case === "space" ? request.change.value.section.value.id : null,
        request.change.value.fold.case,
      ]
    : [request.change.case];

describe("foldOnClick", () => {
  it.each([true, false])("marks the header as the fold control of a section folded %s", (folded) => {
    // Arrange
    const section = document.createElement("div");
    section.classList.toggle("folded", folded);
    const header = document.createElement("div");

    // Act
    foldOnClick(header, section, () => {});

    // Assert
    expect([header.hasAttribute("data-section-fold"), header.getAttribute("data-folded"), header.textContent]).toEqual([
      true,
      String(folded),
      "",
    ]);
  });

  it("hands a click anywhere on the header to the gesture, the header as its control", () => {
    // Arrange
    const section = document.createElement("div");
    const header = document.createElement("div");
    const label = document.createElement("span");
    header.appendChild(label);
    const calls: Array<[HTMLElement, HTMLElement]> = [];
    foldOnClick(header, section, (s, control) => calls.push([s, control]));

    // Act
    label.click();

    // Assert
    expect(calls).toEqual([[section, header]]);
  });

  it("asks nothing for a click a control inside the header stops", () => {
    // Arrange
    const section = document.createElement("div");
    const header = document.createElement("div");
    const control = document.createElement("button");
    control.addEventListener("click", (event) => event.stopPropagation());
    header.appendChild(control);
    let calls = 0;
    foldOnClick(header, section, () => (calls += 1));

    // Act
    control.click();

    // Assert
    expect(calls).toBe(0);
  });
});

describe("markFoldControl", () => {
  it.each([true, false])("marks the control as reporting a box folded %s", (folded) => {
    // Arrange
    const section = document.createElement("div");
    section.classList.toggle("folded", folded);
    const control = document.createElement("div");

    // Act
    markFoldControl(control, section);

    // Assert
    expect([control.hasAttribute("data-section-fold"), control.getAttribute("data-folded")]).toEqual([true, String(folded)]);
  });

  it("wires no click", () => {
    // Arrange
    const control = document.createElement("div");
    const section = document.createElement("div");
    markFoldControl(control, section);

    // Act
    control.click();

    // Assert
    expect(section.classList.contains("folded")).toBe(false);
  });
});

describe("trackDaemonFold", () => {
  it.each([true, false])("folds the section as the wire says (%s)", (wireFolded) => {
    // Arrange
    const section = document.createElement("div");

    // Act
    trackDaemonFold(section, "sub:1", wireFolded, sidebarContext());

    // Assert
    expect(section.classList.contains("folded")).toBe(wireFolded);
  });

  it("logs at info a fold the daemon changed that this page did not ask for", () => {
    // Arrange
    const sc = sidebarContext();
    trackDaemonFold(document.createElement("div"), "sub:1", false, sc);
    const info = spyLog("info");

    // Act
    trackDaemonFold(document.createElement("div"), "sub:1", true, sc);

    // Assert
    expect(info).toHaveBeenCalledWith(
      "a roster push repainted a fold this page did not ask for",
      expect.objectContaining({
        operation: "sidebar.fold.repainted-from-daemon",
        context: { section: "sub:1", previous_fold: false, fold: true },
      }),
    );
  });

  it("logs nothing for the first draw of a fold", () => {
    // Arrange
    const info = spyLog("info");

    // Act
    trackDaemonFold(document.createElement("div"), "sub:1", true, sidebarContext());

    // Assert
    expect(info).not.toHaveBeenCalled();
  });

  it("logs nothing when a push repeats the fold already drawn", () => {
    // Arrange
    const sc = sidebarContext();
    trackDaemonFold(document.createElement("div"), "sub:1", true, sc);
    const info = spyLog("info");

    // Act
    trackDaemonFold(document.createElement("div"), "sub:1", true, sc);

    // Assert
    expect(info).not.toHaveBeenCalled();
  });

  it("logs nothing when the push carries the fold this page asked for", () => {
    // Arrange
    const sc = sidebarContext();
    trackDaemonFold(document.createElement("div"), "sub:1", false, sc);
    sc.view.ask(foldViewKey("sub:1"), true);
    const info = spyLog("info");

    // Act
    trackDaemonFold(document.createElement("div"), "sub:1", true, sc);

    // Assert
    expect(info).not.toHaveBeenCalled();
  });
});

describe("sectionFold", () => {
  afterEach(() => {
    vi.restoreAllMocks();
    document.body.replaceChildren();
  });

  it.each([
    { folded: false, fold: "collapse" },
    { folded: true, fold: "expand" },
  ])("asks for the other fold of a section folded $folded", async ({ folded, fold }) => {
    // Arrange
    const { first, sc } = recording();
    const section = document.createElement("div");
    section.classList.toggle("folded", folded);
    const control = document.createElement("span");
    section.appendChild(control);
    document.body.appendChild(section);

    // Act
    sectionFold(sc, "backlog", { case: "backlog", value: {} })(section, control);

    // Assert
    expect(foldOf(await first)).toEqual(["backlog", null, fold]);
  });

  it("asks a collapse of a section holding the current row, as no collapse is refused", async () => {
    // Arrange
    const { first, sc } = recording();
    const section = document.createElement("div");
    const current = document.createElement("div");
    current.className = "ws current";
    section.appendChild(current);
    document.body.appendChild(section);

    // Act
    sectionFold(sc, spaceFoldKey(LEAD.id), { case: "space", value: LEAD })(section, section);

    // Assert
    expect(foldOf(await first)).toEqual(["space", "lead-1", "collapse"]);
  });

  it.each([
    { folded: false, collapse: true, message: "the section's fold gesture asks the daemon to collapse it" },
    { folded: true, collapse: false, message: "the section's fold gesture asks the daemon to expand it" },
  ])("records at info a gesture asking collapse $collapse", ({ folded, collapse, message }) => {
    // Arrange
    const { sc } = recording();
    const section = document.createElement("div");
    section.classList.toggle("folded", folded);
    const control = document.createElement("span");
    section.appendChild(control);
    document.body.appendChild(section);
    const info = spyLog("info");

    // Act
    sectionFold(sc, "space:lead-1", { case: "space", value: LEAD })(section, control);

    // Assert
    expect(info).toHaveBeenCalledWith(message, { operation: "sidebar.fold.asked", context: { section: "space:lead-1", collapse } });
  });
});

describe("drawRosterSectionFold", () => {
  it.each([
    ["expanded", false],
    ["collapsed", true],
  ] as const)("reads the %s arm as folded=%s", (arm, folded) => {
    expect(drawRosterSectionFold({ case: arm, value: {} }, "fold")).toBe(folded);
  });

  it("refuses an unset fold as a malformed view", () => {
    expect(() => drawRosterSectionFold({ case: undefined }, "fold")).toThrow(MalformedView);
  });
});

describe("drawRosterChildrenFold", () => {
  it.each([
    { name: "collapsed", fold: COLLAPSED, want: true },
    { name: "expanded", fold: EXPANDED, want: false },
  ])("reads $name", ({ fold, want }) => {
    expect(drawRosterChildrenFold(create(RosterOpenRowChildrenFoldSchema, fold), "R.childrenFold")).toBe(want);
  });

  it("refuses an unset fold as a malformed view", () => {
    expect(() => drawRosterChildrenFold(create(RosterOpenRowChildrenFoldSchema, {}), "R.childrenFold")).toThrow(/R\.childrenFold\.fold/);
  });
});

/** A row a fold may cover, which a fold would draw anyway when SPARED. */
function coverableRow(spared: boolean): HTMLElement {
  const row = document.createElement("div");
  row.className = "ws";
  row.toggleAttribute("data-drawn-if-covered", spared);
  return row;
}

describe("spaceFold", () => {
  afterEach(() => document.body.replaceChildren());

  it.each([
    { name: "collapsed", fold: COLLAPSED, folded: true },
    { name: "expanded", fold: EXPANDED, folded: false },
  ])("folds the box as the $name wire says", ({ fold, folded }) => {
    // Arrange
    const box = document.createElement("div");

    // Act
    spaceFold(box, sidebarContext(), LEAD, create(RosterOpenRowChildrenFoldSchema, fold), "R");

    // Assert
    expect(box.classList.contains("folded")).toBe(folded);
  });

  it("holds the fold under the lead's space key", () => {
    expect(spaceFold(document.createElement("div"), sidebarContext(), LEAD, create(RosterOpenRowChildrenFoldSchema, EXPANDED), "R").foldKey).toBe(
      "space:lead-1",
    );
  });

  it.each([
    { name: "expanded", fold: EXPANDED, ask: "collapse" },
    { name: "collapsed", fold: COLLAPSED, ask: "expand" },
  ])("asks the other fold of the $name space by naming its lead", async ({ fold, ask }) => {
    // Arrange
    const { first, sc } = recording();
    const box = document.createElement("div");
    document.body.appendChild(box);
    const drawn = spaceFold(box, sc, LEAD, create(RosterOpenRowChildrenFoldSchema, fold), "R");

    // Act
    drawn.gesture(box, box);

    // Assert
    expect(foldOf(await first)).toEqual(["space", "lead-1", ask]);
  });

  it("paints the collapse at once, before the daemon answers", () => {
    // Arrange
    const { sc } = recording();
    const box = document.createElement("div");
    document.body.appendChild(box);
    const drawn = spaceFold(box, sc, LEAD, create(RosterOpenRowChildrenFoldSchema, EXPANDED), "R");

    // Act
    drawn.gesture(box, box);

    // Assert
    expect([box.classList.contains("folded"), sc.view.track(`fold:${spaceFoldKey("lead-1")}`, false, () => undefined)]).toEqual([true, true]);
  });

  it("keeps the rows the daemon spares drawn through the collapse click and covers the rest", () => {
    // Arrange
    const { sc } = recording();
    const box = document.createElement("div");
    const spared = coverableRow(true);
    const idle = coverableRow(false);
    box.append(spared, idle);
    document.body.appendChild(box);
    const drawn = spaceFold(box, sc, LEAD, create(RosterOpenRowChildrenFoldSchema, EXPANDED), "R");

    // Act
    drawn.gesture(box, box);

    // Assert
    expect([[...spared.classList], [...idle.classList]]).toEqual([
      ["ws", "covered", "surfaced"],
      ["ws", "covered"],
    ]);
  });

  it("uncovers every row at once on the expand click", () => {
    // Arrange
    const { sc } = recording();
    const box = document.createElement("div");
    const spared = coverableRow(true);
    const idle = coverableRow(false);
    box.append(spared, idle);
    document.body.appendChild(box);
    const drawn = spaceFold(box, sc, LEAD, create(RosterOpenRowChildrenFoldSchema, EXPANDED), "R");
    drawn.gesture(box, box);

    // Act
    drawn.gesture(box, box);

    // Assert
    expect([[...spared.classList], [...idle.classList]]).toEqual([["ws"], ["ws"]]);
  });
});
