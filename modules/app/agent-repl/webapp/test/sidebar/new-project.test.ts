// @vitest-environment jsdom
import { create } from "@bufbuild/protobuf";
import { afterEach, describe, expect, it, vi } from "vitest";
import {
  CreateProjectResponseSchema,
  type CreateProjectError,
  type CreateProjectRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_create_project_pb";
import {
  buildCreateProjectRequest,
  createProjectRefusal,
  drawNewProjectControl,
  PROJECT_KIND_OPTIONS,
} from "../../src/sidebar/new-project.js";
import { appContext, sidebarContext } from "./harness.js";

/** Every context a test opened a popup in, whose popups end with the test. */
const contexts: Array<ReturnType<typeof sidebarContext>> = [];

afterEach(() => {
  for (const sc of contexts.splice(0)) sc.dropdowns.dismissAll("the test ended");
  vi.restoreAllMocks();
  document.body.replaceChildren();
});

/** Let a send's promise settle. */
const settled = () => new Promise((resolve) => globalThis.setTimeout(resolve, 0));

/** A refusal answer carrying CAUSE. */
function refused(cause: CreateProjectError["cause"]) {
  return create(CreateProjectResponseSchema, { result: { case: "error", value: { cause } } });
}

/**
 * The new-project "+" drawn in a container, over a daemon answering ANSWER to
 * CreateProject, recording every request; clicking it opens the popup.
 */
function drawn(answer = create(CreateProjectResponseSchema, { result: { case: "success", value: {} } })) {
  const requests: CreateProjectRequest[] = [];
  const sc = sidebarContext(
    appContext({
      createProject: (req) => {
        requests.push(req);
        return answer;
      },
    }),
  );
  contexts.push(sc);
  const header = document.createElement("div");
  const folded = vi.fn();
  header.addEventListener("click", folded);
  const button = drawNewProjectControl(sc);
  header.appendChild(button);
  document.body.appendChild(header);
  const open = () => {
    button.click();
    const popup = sc.arrange.layer.querySelector("[data-project-popup]") as HTMLElement;
    return {
      popup,
      input: popup.querySelector("[data-project-name]") as HTMLInputElement,
      submit: popup.querySelector("[data-project-submit]") as HTMLElement,
      option: (kind: string) => popup.querySelector(`[data-project-option='${kind}']`) as HTMLInputElement,
    };
  };
  return { sc, button, folded, requests, open };
}

describe("the new-project control", () => {
  it("is a grey sb-add plus, the same control a repository header's plus is", () => {
    const { button } = drawn();
    expect([button.className, button.textContent, button.hasAttribute("data-new-project")]).toEqual(["sb-add", "+", true]);
  });

  it("opens a popup asking the name, with personal chosen", () => {
    const { open } = drawn();
    const { input, option } = open();
    expect([input.value, input.placeholder, option("personal").checked, option("work").checked]).toEqual([
      "",
      "new project name",
      true,
      false,
    ]);
  });

  it("never folds the header it sits in", () => {
    const { open, folded } = drawn();
    open();
    expect(folded).not.toHaveBeenCalled();
  });

  it("asks the daemon for a personal project named as typed when Enter is pressed", async () => {
    const { open, requests } = drawn();
    const { input } = open();
    input.value = "fresh-idea";
    input.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true }));
    await settled();
    expect(requests.map((r) => [r.name, r.kind.case])).toEqual([["fresh-idea", "personal"]]);
  });

  it("asks for a work project when work is chosen", async () => {
    const { open, requests } = drawn();
    const { input, option } = open();
    input.value = "client-app";
    option("work").click();
    input.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true }));
    await settled();
    expect(requests.map((r) => [r.name, r.kind.case])).toEqual([["client-app", "work"]]);
  });

  it("sends on Enter from a focused choice", async () => {
    const { open, requests } = drawn();
    const { input, option } = open();
    input.value = "from-radio";
    option("work").dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true }));
    await settled();
    expect(requests.map((r) => r.name)).toEqual(["from-radio"]);
  });

  it("closes on Escape without asking anything", async () => {
    const { sc, open, requests } = drawn();
    const { popup, input } = open();
    input.dispatchEvent(new KeyboardEvent("keydown", { key: "Escape", bubbles: true }));
    await settled();
    expect([sc.arrange.layer.contains(popup), requests.length]).toEqual([false, 0]);
  });

  it("closes once the daemon made the project", async () => {
    const { sc, open } = drawn();
    const { popup, input, submit } = open();
    input.value = "made";
    submit.click();
    await settled();
    expect(sc.arrange.layer.contains(popup)).toBe(false);
  });

  it.each([
    ["invalidName", { case: "invalidName", value: { name: "../x" } }],
    ["directoryExists", { case: "directoryExists", value: { dir: "/w/taken" } }],
    ["multiRepoRootUnset", { case: "multiRepoRootUnset", value: {} }],
    ["gitFailed", { case: "gitFailed", value: { dir: "/w/x", step: { case: "init", value: {} }, detail: "fatal" } }],
    ["insideTemporaryDirectory", { case: "insideTemporaryDirectory", value: { dir: "/tmp/x", temporaryRoot: "/tmp" } }],
  ] as const)("keeps the popup open and draws the %s refusal in it", async (arm, cause) => {
    const { sc, open } = drawn(refused(cause as never));
    const { popup, input, submit } = open();
    input.value = "refused";
    submit.click();
    await settled();
    expect([sc.arrange.layer.contains(popup), popup.querySelector(`.refusal[data-arm='${arm}']`)?.textContent]).toEqual([
      true,
      createProjectRefusal(cause as never),
    ]);
  });
});

describe("buildCreateProjectRequest", () => {
  it.each(PROJECT_KIND_OPTIONS.map((option) => option.value))("carries the name and the %s kind", (kind) => {
    const request = buildCreateProjectRequest("fresh", kind);
    expect([request.name, request.kind.case]).toEqual(["fresh", kind]);
  });
});

describe("createProjectRefusal", () => {
  it.each([
    [{ case: "invalidName", value: { name: "../x" } }, `"../x" is not a project name: use letters, digits, ".", "_" and "-", starting with a letter or digit`],
    [{ case: "directoryExists", value: { dir: "/w/taken" } }, "/w/taken already exists"],
    [{ case: "multiRepoRootUnset", value: {} }, "a work project is made under $MULTI_REPO_ROOT, and the daemon was started without one"],
    [
      { case: "gitFailed", value: { dir: "/w/x", step: { case: "init", value: {} }, detail: "fatal: no\n" } },
      "git init failed in /w/x: fatal: no",
    ],
    [
      { case: "gitFailed", value: { dir: "/w/x", step: { case: "firstCommit", value: {} }, detail: "Author identity unknown\n" } },
      "git could not make the first commit in /w/x: Author identity unknown",
    ],
    [{ case: "insideTemporaryDirectory", value: { dir: "/tmp/x", temporaryRoot: "/tmp" } }, "/tmp/x lies inside the temporary directory /tmp"],
  ] as const)("words %o", (cause, sentence) => {
    expect(createProjectRefusal(cause as never)).toBe(sentence);
  });

  it("refuses a git failure naming no step", () => {
    expect(() => createProjectRefusal({ case: "gitFailed", value: { dir: "/w/x", detail: "", step: { case: undefined } } } as never)).toThrow();
  });
});
