/**
 * new-project — the "+" at the right of the Open section's header, which
 * makes a NEW project (agentrepl.v1.CreateProject).
 *
 * It opens the sidebar's one name popup (`name-popup.ts`) asking the
 * project's name, which the user types, and whether it is personal or work.
 * Enter asks the daemon, which makes the directory, runs `git init` with an
 * empty first commit and registers the repository with its main worktree
 * open; no agent and no model takes part. A refusal is drawn beside the
 * popup's button and keeps the popup open. On success the popup closes, the
 * roster push draws the new repository, and Emacs lands on its workspace
 * (agentrepl.v1.DaemonProjectCreated): nothing here moves the user.
 */
import { create } from "@bufbuild/protobuf";
import {
  CreateProjectRequestSchema,
  CreateProjectResponseSchema,
  type CreateProjectError,
  type CreateProjectRequest,
} from "../../../proto/gen/ts/agentrepl/v1/endpoint_create_project_pb";
import { createControl, type Control } from "../control.js";
import { createLogger } from "../log.js";
import { requireCase, unreachableArm } from "../rpc/strict.js";
import type { SidebarContext } from "./context.js";
import { openNamePopup } from "./name-popup.js";
import { fireVerb } from "./verbs.js";

const log = createLogger("webapp.sidebar.new-project");

/** Which tree a project is made in: the popup's choice values. */
export type ProjectKind = "personal" | "work";

/** The popup's personal/work choice, personal first and chosen on opening. */
export const PROJECT_KIND_OPTIONS: ReadonlyArray<{ value: ProjectKind; label: string }> = [
  { value: "personal", label: "Personal" },
  { value: "work", label: "Work" },
];

/** CreateProject for NAME of KIND. */
export function buildCreateProjectRequest(name: string, kind: ProjectKind): CreateProjectRequest {
  switch (kind) {
    case "personal":
      return create(CreateProjectRequestSchema, { name, kind: { case: "personal", value: {} } });
    case "work":
      return create(CreateProjectRequestSchema, { name, kind: { case: "work", value: {} } });
    default: {
      const other: string = kind;
      return unreachableArm("ProjectKind", other);
    }
  }
}

/** The sentence a CreateProject refusal is drawn with, one per arm. */
export function createProjectRefusal(cause: NonNullable<CreateProjectError["cause"]> & { case: string }): string {
  switch (cause.case) {
    case "invalidName":
      return `"${cause.value.name}" is not a project name: use letters, digits, ".", "_" and "-", starting with a letter or digit`;
    case "directoryExists":
      return `${cause.value.dir} already exists`;
    case "multiRepoRootUnset":
      return "a work project is made under $MULTI_REPO_ROOT, and the daemon was started without one";
    case "gitFailed": {
      const step = requireCase(cause.value.step, "CreateProjectGitFailed.step");
      switch (step.case) {
        case "init":
          return `git init failed in ${cause.value.dir}: ${cause.value.detail.trim()}`;
        case "firstCommit":
          return `git could not make the first commit in ${cause.value.dir}: ${cause.value.detail.trim()}`;
        default: {
          const other: { case: string } = step;
          return unreachableArm("CreateProjectGitFailed.step", other.case);
        }
      }
    }
    case "insideTemporaryDirectory":
      return `${cause.value.dir} lies inside the temporary directory ${cause.value.temporaryRoot}`;
    default: {
      const other: { case: string } = cause;
      return unreachableArm("CreateProjectError.cause", other.case);
    }
  }
}

/** Ask the daemon for a project NAME of KIND, with CONTROL the element a refusal is drawn beside. */
export function sendCreateProject(sc: SidebarContext, control: HTMLElement, name: string, kind: ProjectKind): Promise<boolean> {
  log.info("asking for a new project", { operation: "sidebar.new-project.send", context: { kind, length: name.length } });
  return fireVerb(control, {
    sc,
    rpc: "CreateProject",
    call: (client) => client.createProject(buildCreateProjectRequest(name, kind)),
    schema: CreateProjectResponseSchema,
    refusalText: (cause) => createProjectRefusal(cause as never),
    context: { kind },
  });
}

/** Whether VALUE is one of the popup's kinds. */
function isProjectKind(value: string | undefined): value is ProjectKind {
  return PROJECT_KIND_OPTIONS.some((option) => option.value === value);
}

/**
 * The "+" in the Open section's header: it opens the new-project popup. The
 * click is the control's own, so it never folds the section.
 */
export function drawNewProjectControl(sc: SidebarContext): Control {
  const button = createControl();
  button.className = "sb-add";
  button.setAttribute("data-new-project", "");
  button.textContent = "+";
  button.title = "new project";
  button.addEventListener("click", (event) => {
    event.preventDefault();
    event.stopPropagation();
    openNamePopup(sc, button, {
      subject: "project",
      placeholder: "new project name",
      value: "",
      submitLabel: "Create",
      choice: { options: PROJECT_KIND_OPTIONS, value: "personal" },
      send: (name, control, choice) => {
        if (!isProjectKind(choice)) throw new Error(`invariant: the project popup sent the choice ${String(choice)}`);
        return sendCreateProject(sc, control, name, choice);
      },
    });
  });
  return button;
}
