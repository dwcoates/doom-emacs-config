// @vitest-environment jsdom
//
// The tree-wrap selector. One test per arm of its width oneof, the unset and
// unnameable arms, the tooltip, the served options, the page setting it
// states, and the pick that sets or clears the width through
// UpdateTreeWrapColumns for this page's workspace.
import { afterEach, describe, expect, it } from "vitest";
import { create, equals } from "@bufbuild/protobuf";
import { TopbarTreeWrapSchema, type TopbarTreeWrap } from "../../../proto/gen/ts/frontend/v1/topbar_pb";
import {
  UpdateTreeWrapColumnsResponseSchema,
  type UpdateTreeWrapColumnsRequest,
  type UpdateTreeWrapColumnsResponse,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_update_tree_wrap_columns_pb";
import { WorkspaceRefSchema } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { MalformedView } from "../../src/rpc/malformed.js";
import { drawTopbarTreeWrap, UPDATE_TREE_WRAP_COLUMNS_CAUSES } from "../../src/topbar/tree-wrap.js";
import { setTreeWrapColumns, treeWrapColumns } from "../../src/tree-wrap.js";
import { oneofArms } from "../arms.js";
import { WORKSPACE, appContext, topbarContext } from "./fixtures.js";

afterEach(() => setTreeWrapColumns(null));

type Width = TopbarTreeWrap["width"];

/** A selector with the given width arm, the presets 40 and 60, and a tooltip. */
function selector(width: Width, options: number[] = [40, 60]): TopbarTreeWrap {
  return {
    ...create(TopbarTreeWrapSchema, { tooltip: { text: "the daemon's words" }, options: options.map((columns) => ({ columns })) }),
    width,
  };
}

const auto = { case: "auto", value: {} } as Width;
const columns = (n: number): Width => ({ case: "columns", value: { columns: n } }) as Width;

const draw = (u: TopbarTreeWrap): HTMLElement => drawTopbarTreeWrap(u, topbarContext().tc);

describe("drawTopbarTreeWrap", () => {
  it("labels an automatic width", () => {
    expect(draw(selector(auto)).querySelector(".topbar-tree-wrap-button")?.textContent).toBe("wrap: auto");
  });

  it("labels a set width with its columns", () => {
    expect(draw(selector(columns(40))).querySelector(".topbar-tree-wrap-button")?.textContent).toBe("wrap: 40");
  });

  it("marks the arm in force", () => {
    expect([draw(selector(auto)), draw(selector(columns(40)))].map((e) => e.getAttribute("data-mode"))).toEqual(["auto", "columns"]);
  });

  it("states a set width to the page", () => {
    draw(selector(columns(40)));
    expect(treeWrapColumns()).toBe(40);
  });

  it("states an automatic width to the page as none", () => {
    setTreeWrapColumns(40);
    draw(selector(auto));
    expect(treeWrapColumns()).toBeNull();
  });

  it("refuses a selector whose width is unset", () => {
    expect(() => draw(selector({ case: undefined }))).toThrow(MalformedView);
  });

  it("refuses a width arm this bundle cannot name", () => {
    expect(() => draw(selector({ case: "half", value: {} } as never))).toThrow(MalformedView);
  });

  it("refuses a selector with no tooltip", () => {
    expect(() => draw({ ...create(TopbarTreeWrapSchema, {}), width: auto })).toThrow(MalformedView);
  });

  it("carries the daemon's tooltip verbatim", () => {
    expect(draw(selector(auto)).title).toBe("the daemon's words");
  });

  it("names every arm of the width oneof", () => {
    expect(oneofArms(TopbarTreeWrapSchema, "width")).toEqual(["auto", "columns"]);
  });
});

/** Settle every microtask and the router transport's own hop. */
const settle = (): Promise<void> => new Promise((resolve) => setTimeout(resolve, 0));

const success = (): UpdateTreeWrapColumnsResponse =>
  create(UpdateTreeWrapColumnsResponseSchema, { result: { case: "success", value: { standing: { case: "auto", value: {} } } } });

/** Mount the selector over a context whose rpc is ANSWER, open it, and click ROW's option. */
async function pick(
  option: string,
  answer: (req: UpdateTreeWrapColumnsRequest) => UpdateTreeWrapColumnsResponse,
  u: TopbarTreeWrap = selector(auto),
): Promise<{ host: HTMLElement; options: string[] }> {
  const { host, tc } = topbarContext(appContext({ updateTreeWrapColumns: answer }));
  host.append(drawTopbarTreeWrap(u, tc));
  host.querySelector<HTMLElement>(".topbar-tree-wrap")!.click();
  const options = [...document.querySelectorAll<HTMLElement>("[data-tree-wrap-option]")].map((e) => e.getAttribute("data-tree-wrap-option")!);
  document.querySelector<HTMLElement>(`[data-tree-wrap-option="${option}"]`)!.click();
  await settle();
  return { host, options };
}

describe("picking a tree-wrap width", () => {
  it("offers automatic and the served columns, narrowest first", async () => {
    const { options } = await pick("40", () => success());
    expect(options).toEqual(["auto", "40", "60"]);
  });

  it("lists a standing width the daemon does not offer among the rows", async () => {
    const { options } = await pick("auto", () => success(), selector(columns(50)));
    expect(options).toEqual(["auto", "40", "50", "60"]);
  });

  it("sends the set arm with the picked columns", async () => {
    let sent: UpdateTreeWrapColumnsRequest["action"] | undefined;
    await pick("60", (req) => {
      sent = req.action;
      return success();
    });
    expect(sent).toMatchObject({ case: "set", value: { columns: 60 } });
  });

  it("sends the clear arm for automatic", async () => {
    let sent: string | undefined;
    await pick("auto", (req) => {
      sent = req.action.case;
      return success();
    }, selector(columns(40)));
    expect(sent).toBe("clear");
  });

  it("sends this page's workspace ref", async () => {
    let sent: UpdateTreeWrapColumnsRequest["workspace"];
    await pick("40", (req) => {
      sent = req.workspace;
      return success();
    });
    expect(sent !== undefined && equals(WorkspaceRefSchema, sent, WORKSPACE)).toBe(true);
  });

  it("draws nothing on success, because the new width arrives on the push", async () => {
    const { host } = await pick("40", () => success());
    expect(host.querySelector(".refusal")).toBeNull();
  });

  it("draws the daemon's range refusal beside the control", async () => {
    const { host } = await pick("40", () =>
      create(UpdateTreeWrapColumnsResponseSchema, {
        result: { case: "error", value: { cause: { case: "invalidColumns", value: { requested: 5, minimum: 20, maximum: 200 } } } },
      }),
    );
    expect(host.querySelector(".topbar-tree-wrap")?.textContent).toContain("5 columns is outside what a tree wraps to: choose 20 to 200");
  });

  it("draws a transport failure beside the control", async () => {
    const { host } = await pick("40", () => {
      throw new Error("link dropped");
    });
    expect(host.querySelector(".topbar-tree-wrap .refusal")).not.toBeNull();
  });
});

describe("the tree-wrap refusal sentences", () => {
  it("says the range", () => {
    const say = (UPDATE_TREE_WRAP_COLUMNS_CAUSES as unknown as Record<string, (v: unknown) => string>).invalidColumns;
    expect(say({ requested: 5, minimum: 20, maximum: 200 })).toBe("5 columns is outside what a tree wraps to: choose 20 to 200");
  });
});
