// @vitest-environment jsdom
//
// The production-checks chip. One test per arm of its standing oneof, the
// unset and unnameable arms, the tooltip, repository and menu it requires,
// the pulse glyph; the menu its click opens, with the auto row that pauses or
// resumes the automatic checks through UpdateProductionPause and the run row
// that starts an on-demand check through RunProductionCheck.
import { createControl, type Control } from "../../src/control.js";
import { describe, expect, it } from "vitest";
import { create, equals } from "@bufbuild/protobuf";
import {
  TopbarProductionChecksAutoSchema,
  TopbarProductionChecksSchema,
  type TopbarProductionChecks,
  type TopbarProductionChecksAuto,
  type TopbarProductionChecksMenu,
} from "../../../proto/gen/ts/frontend/v1/topbar_pb";
import {
  UpdateProductionPauseErrorSchema,
  UpdateProductionPauseResponseSchema,
  type UpdateProductionPauseRequest,
  type UpdateProductionPauseResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_production_pause_pb";
import {
  RunProductionCheckErrorSchema,
  RunProductionCheckResponseSchema,
  type RunProductionCheckRequest,
  type RunProductionCheckResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_run_production_check_pb";
import { RepositoryRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { MalformedView } from "../../src/rpc/malformed.js";
import { DISC_VIEW_BOX } from "../../src/topbar/disc-glyph.js";
import {
  PRODUCTION_CHECKS_OPTION_ATTRIBUTE,
  PULSE_GLYPH_PATHS,
  drawProductionChecksMenu,
  drawTopbarProductionChecks,
} from "../../src/topbar/production-checks.js";
import { oneofArms } from "../arms.js";
import { captureLogRecords, forwardedRecord } from "../log-capture.js";
import { RecordingSink, appContext, openPanel, topbarContext } from "./fixtures.js";

/** The repository every chip carries. */
const REPOSITORY = create(RepositoryRefSchema, { id: "repo-1", dir: "/repos/one" });

/** The auto row, ON or off. */
function autoRow(on: boolean): TopbarProductionChecksAuto {
  return create(TopbarProductionChecksAutoSchema, {
    standing: on ? { case: "on", value: {} } : { case: "off", value: {} },
    label: { text: "auto" },
    detail: { text: on ? "on: click to turn off" : "off: click to turn on" },
  });
}

/** A chip with the given standing arm, the repository, a tooltip and its menu. */
function chip(standing: TopbarProductionChecks["standing"], on = standing.case === "running"): TopbarProductionChecks {
  const base = create(TopbarProductionChecksSchema, {
    repository: REPOSITORY,
    tooltip: { text: "the daemon's words" },
    menu: { run: { label: { text: "run" }, detail: { text: "review everything now" } } },
  });
  return { ...base, menu: { ...base.menu!, auto: autoRow(on) }, standing };
}

const running = { case: "running", value: {} } as TopbarProductionChecks["standing"];
const paused = { case: "paused", value: {} } as TopbarProductionChecks["standing"];

/** Draw the chip over a context whose rpcs nothing scripts. */
const draw = (u: TopbarProductionChecks): HTMLElement => drawTopbarProductionChecks(u, topbarContext().tc);

describe("drawTopbarProductionChecks", () => {
  it("marks running checks for the green disc", () => {
    expect(draw(chip(running)).getAttribute("data-standing")).toBe("running");
  });

  it("marks paused checks for the white disc", () => {
    expect(draw(chip(paused)).getAttribute("data-standing")).toBe("paused");
  });

  it("refuses a chip whose standing is unset", () => {
    expect(() => draw(chip({ case: undefined }))).toThrow(MalformedView);
  });

  it("refuses a standing arm this bundle cannot name", () => {
    expect(() => draw(chip({ case: "half", value: {} } as never))).toThrow(MalformedView);
  });

  it("carries the daemon's tooltip verbatim", () => {
    expect(draw(chip(running)).title).toBe("the daemon's words");
  });

  it("refuses a chip with no tooltip", () => {
    expect(() => draw({ ...chip(running), tooltip: undefined })).toThrow(MalformedView);
  });

  it("refuses a chip with no repository to act on", () => {
    expect(() => draw({ ...chip(running), repository: undefined })).toThrow(MalformedView);
  });

  it("refuses a chip with no menu", () => {
    expect(() => draw({ ...chip(running), menu: undefined })).toThrow(MalformedView);
  });

  it("draws the pulse glyph's paths", () => {
    const paths = draw(chip(running)).querySelectorAll("svg.topbar-production-checks-glyph > path");
    expect([...paths].map((p) => p.getAttribute("d"))).toEqual([...PULSE_GLYPH_PATHS]);
  });

  it("draws its disc inside the glyph's own svg, on the shared disc's viewBox", () => {
    const svg = draw(chip(running)).querySelector("svg.topbar-production-checks-glyph");
    expect([svg?.getAttribute("viewBox"), svg?.querySelector("circle.topbar-production-checks-disc") !== null]).toEqual([DISC_VIEW_BOX, true]);
  });

  it("labels the button with the menu it opens", () => {
    expect(draw(chip(running)).querySelector(".topbar-production-checks-button")?.getAttribute("aria-label")).toBe(
      "choose auto or run for the production checks",
    );
  });
});

/** Settle every microtask and the router transport's own hop. */
const settle = (): Promise<void> => new Promise((resolve) => setTimeout(resolve, 0));

/** What a mounted chip was asked, by rpc. */
interface Sent {
  pause: UpdateProductionPauseRequest[];
  run: RunProductionCheckRequest[];
}

/**
 * Mount U over a context answering UpdateProductionPause with PAUSE and
 * RunProductionCheck with RUN, and open its menu.
 */
function mountAndOpen(
  u: TopbarProductionChecks,
  answers: {
    pause?: (req: UpdateProductionPauseRequest) => UpdateProductionPauseResponse;
    run?: (req: RunProductionCheckRequest) => RunProductionCheckResponse;
  } = {},
  failures = new RecordingSink(),
): { host: HTMLElement; sent: Sent; failures: RecordingSink } {
  const sent: Sent = { pause: [], run: [] };
  const { host, tc } = topbarContext(
    appContext(
      {
        updateProductionPause: (req) => {
          sent.pause.push(req);
          return (answers.pause ?? pauseSuccess)(req);
        },
        runProductionCheck: (req) => {
          sent.run.push(req);
          return (answers.run ?? runSuccess)(req);
        },
      },
      failures,
    ),
  );
  host.append(drawTopbarProductionChecks(u, tc));
  host.querySelector<Control>(".topbar-production-checks-button")!.dispatchEvent(new MouseEvent("click", { bubbles: true }));
  return { host, sent, failures };
}

/** Click the open menu's row named OPTION, and let its answer land. */
async function pick(host: HTMLElement, option: "auto" | "run"): Promise<void> {
  openPanel(host)!
    .querySelector<Control>(`[${PRODUCTION_CHECKS_OPTION_ATTRIBUTE}="${option}"]`)!
    .dispatchEvent(new MouseEvent("click", { bubbles: true }));
  await settle();
}

const pauseSuccess = (): UpdateProductionPauseResponse =>
  create(UpdateProductionPauseResponseSchema, { result: { case: "success", value: { applied: { case: "paused", value: { droppedSpans: 1 } } } } });

const runSuccess = (): RunProductionCheckResponse =>
  create(RunProductionCheckResponseSchema, { result: { case: "success", value: { mediator: { id: "ws-mediator", dir: "/w/m" } } } });

describe("the production-checks chip's menu", () => {
  it("opens on a click, drawing the auto row above the run row and asking nothing", () => {
    const { host, sent } = mountAndOpen(chip(running));
    const rows = [...openPanel(host)!.querySelectorAll(".topbar-production-checks-option")];
    expect([rows.map((row) => row.getAttribute(PRODUCTION_CHECKS_OPTION_ATTRIBUTE)), sent.pause.length + sent.run.length]).toEqual([["auto", "run"], 0]);
  });

  it("draws each row's label and detail verbatim", () => {
    const { host } = mountAndOpen(chip(running));
    const rows = [...openPanel(host)!.querySelectorAll(".topbar-production-checks-option")].map((row) => [
      row.querySelector(".topbar-production-checks-option-label")?.textContent,
      row.querySelector(".topbar-production-checks-option-detail")?.textContent,
    ]);
    expect(rows).toEqual([["auto", "on: click to turn off"], ["run", "review everything now"]]);
  });

  it("delimits its rows with the shared list rule", () => {
    const { host } = mountAndOpen(chip(running));
    expect(openPanel(host)?.querySelector(".topbar-production-checks-options")?.classList.contains("list-rows")).toBe(true);
  });

  it.each([
    [true, true],
    [false, false],
  ])("marks the auto row selected exactly while it is on (on: %s)", (on, selected) => {
    const { host } = mountAndOpen(chip(on ? running : paused));
    expect(openPanel(host)!.querySelector(`[${PRODUCTION_CHECKS_OPTION_ATTRIBUTE}="auto"]`)!.hasAttribute("data-selected")).toBe(selected);
  });

  it("refuses an auto row whose standing is unset", () => {
    const { host, tc } = topbarContext();
    const u = chip(running);
    const menu = { ...u.menu!, auto: { ...u.menu!.auto!, standing: { case: undefined } } } as TopbarProductionChecksMenu;
    expect(() => drawProductionChecksMenu(menu, REPOSITORY, tc, host, createControl())).toThrow(MalformedView);
  });

  it.each(["auto", "run"] as const)("refuses a menu with no %s row", (row) => {
    const { host, tc } = topbarContext();
    const menu = { ...chip(running).menu!, [row]: undefined } as TopbarProductionChecksMenu;
    expect(() => drawProductionChecksMenu(menu, REPOSITORY, tc, host, createControl())).toThrow(MalformedView);
  });

  it("refuses a row with no label", () => {
    const { host, tc } = topbarContext();
    const u = chip(running);
    const menu = { ...u.menu!, run: { ...u.menu!.run!, label: undefined } } as TopbarProductionChecksMenu;
    expect(() => drawProductionChecksMenu(menu, REPOSITORY, tc, host, createControl())).toThrow(MalformedView);
  });
});

describe("the auto row", () => {
  it("pauses the checks while it is on", async () => {
    const { host, sent } = mountAndOpen(chip(running));
    await pick(host, "auto");
    expect(sent.pause.map((req) => req.action.case)).toEqual(["pause"]);
  });

  it("resumes the checks while it is off", async () => {
    const { host, sent } = mountAndOpen(chip(paused));
    await pick(host, "auto");
    expect(sent.pause.map((req) => req.action.case)).toEqual(["resume"]);
  });

  it("sends the repository the chip carries", async () => {
    const { host, sent } = mountAndOpen(chip(running));
    await pick(host, "auto");
    expect(equals(RepositoryRefSchema, sent.pause[0].repository!, REPOSITORY)).toBe(true);
  });

  it("logs the click at info with the standing it showed and the action it sent", async () => {
    const capture = captureLogRecords();
    const { host } = mountAndOpen(chip(running));
    await pick(host, "auto");
    const record = await forwardedRecord(capture, "topbar.production-checks-switch");
    expect([record.level.case, record.context]).toEqual(["info", expect.objectContaining({ drawn: "on", action: "pause" })]);
  });

  it("closes the menu and draws nothing on success, because the new standing arrives on the push", async () => {
    const { host } = mountAndOpen(chip(running));
    await pick(host, "auto");
    expect([openPanel(host), host.querySelector(".refusal")]).toEqual([null, null]);
  });

  const sentences: Readonly<Record<string, string>> = {
    alreadyPaused: "the production checks are already paused",
    notPaused: "the production checks are not paused",
    unknownRepository: "the daemon holds no such repository",
    checksOff: "this repository turns no production checks on",
  };

  for (const arm of oneofArms(UpdateProductionPauseErrorSchema, "cause")) {
    it(`states and words the ${arm} refusal at the chip`, async () => {
      const { host } = mountAndOpen(chip(running), {
        pause: () => create(UpdateProductionPauseResponseSchema, { result: { case: "error", value: { cause: { case: arm, value: {} } as never } } }),
      });
      await pick(host, "auto");
      const refusal = host.querySelector(".topbar-production-checks > .refusal");
      expect([refusal?.getAttribute("data-arm"), refusal?.textContent]).toEqual([arm, sentences[arm]]);
    });
  }

  it("states a transport failure at the chip when the call never reached the daemon", async () => {
    const { host } = mountAndOpen(chip(running), {
      pause: () => {
        throw new Error("no route to the daemon");
      },
    });
    await pick(host, "auto");
    expect(host.querySelector(".refusal")?.getAttribute("data-arm")).toBe("transport");
  });

  it("reports a success naming nothing applied as nothing drawn, since the push redraws the chip", async () => {
    const { host, failures } = mountAndOpen(chip(running), {
      pause: () => create(UpdateProductionPauseResponseSchema, { result: { case: "success", value: {} } }),
    });
    await pick(host, "auto");
    expect([failures.reported.length, host.querySelector(".refusal")]).toEqual([0, null]);
  });

  it("gives the button back once a refusal answered", async () => {
    const { host } = mountAndOpen(chip(running), {
      pause: () => create(UpdateProductionPauseResponseSchema, { result: { case: "error", value: { cause: { case: "notPaused", value: {} } } } }),
    });
    await pick(host, "auto");
    expect(host.querySelector<Control>(".topbar-production-checks-button")!.disabled).toBe(false);
  });
});

describe("the run row", () => {
  it("starts an on-demand check of the chip's repository", async () => {
    const { host, sent } = mountAndOpen(chip(paused));
    await pick(host, "run");
    expect([sent.run.length, sent.pause.length, equals(RepositoryRefSchema, sent.run[0].repository!, REPOSITORY)]).toEqual([1, 0, true]);
  });

  it("logs the click at info with the repository", async () => {
    const capture = captureLogRecords();
    const { host } = mountAndOpen(chip(running));
    await pick(host, "run");
    const record = await forwardedRecord(capture, "topbar.production-checks-run");
    expect([record.level.case, record.context]).toEqual(["info", expect.objectContaining({ repository: "/repos/one" })]);
  });

  it("closes the menu and draws nothing on success", async () => {
    const { host } = mountAndOpen(chip(running));
    await pick(host, "run");
    expect([openPanel(host), host.querySelector(".refusal")]).toEqual([null, null]);
  });

  const sentences: Readonly<Record<string, string>> = {
    unknownRepository: "the daemon holds no such repository",
    checksOff: "this repository turns no production checks on",
  };

  for (const arm of oneofArms(RunProductionCheckErrorSchema, "cause")) {
    it(`states and words the ${arm} refusal at the chip`, async () => {
      const { host } = mountAndOpen(chip(running), {
        run: () => create(RunProductionCheckResponseSchema, { result: { case: "error", value: { cause: { case: arm, value: {} } as never } } }),
      });
      await pick(host, "run");
      const refusal = host.querySelector(".topbar-production-checks > .refusal");
      expect([refusal?.getAttribute("data-arm"), refusal?.textContent]).toEqual([arm, sentences[arm]]);
    });
  }

  it("states a transport failure at the chip when the call never reached the daemon", async () => {
    const { host } = mountAndOpen(chip(running), {
      run: () => {
        throw new Error("no route to the daemon");
      },
    });
    await pick(host, "run");
    expect(host.querySelector(".refusal")?.getAttribute("data-arm")).toBe("transport");
  });
});
