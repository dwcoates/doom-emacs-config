import { SelectInEditorResponseSchema, type SelectInEditorResponse } from "../../../proto/gen/ts/agentrepl/v1/endpoint_select_in_editor_pb";
import type { FeedId } from "../../../proto/gen/ts/frontend/v1/feed_pb";
import type { WorkspaceRef } from "../../../proto/gen/ts/workspace/v1/workspace_pb";
import { createLogger } from "../log.js";
import { requireCase, unreachableArm } from "../rpc/strict.js";
import type { SidebarContext } from "./context.js";
import { buildSelectInEditorRequest, runSelectVerb } from "./verbs.js";

const log = createLogger("webapp.sidebar.select-workspace");

/**
 * The rail's select: SelectInEditor, echoed, idempotent, and nothing else. A
 * row's click and a merge queue entry's both run it, the entry's naming the
 * merge's bubble to REVEAL when it has one.
 *
 * THE EDITOR MAKES THE SWITCH, as it makes a key's (owner request,
 * 2026-10-23): the daemon relays the click to Emacs, which moves its frame on
 * the request. A page that asked the daemon to select left the frame to
 * follow the roster push the select provoked, which waited on the daemon
 * re-reading its whole registry, some 350ms where a key took 10. A workspace
 * Emacs holds no tab for is selected by the daemon instead; either way the
 * answer says which party made the switch, recorded here at DEBUG.
 */
export async function selectWorkspace(
  line: HTMLElement,
  sc: SidebarContext,
  workspace: WorkspaceRef,
  reveal?: FeedId,
  narrowKeys = false,
): Promise<void> {
  log.info("selecting a workspace from the rail", {
    operation: "sidebar.row.select",
    context: { workspace: workspace.id, reveal: reveal?.value ?? "none", narrow_keys: narrowKeys },
  });
  // The row LINE is the control: a refusal lands as its next sibling, inside
  // the row's own box, exactly where a menu item's refusal lands.
  await runSelectVerb(line, {
    sc,
    rpc: "SelectInEditor",
    call: (client) => client.selectInEditor(buildSelectInEditorRequest(workspace, reveal, undefined, narrowKeys)),
    schema: SelectInEditorResponseSchema,
    took: (response) => noteSelectRoute(response, workspace),
  });
}

/**
 * Record which party made a row click's switch: the editor the click was
 * relayed to, or the daemon, for a workspace the editor holds no tab for. A
 * success naming neither is a malformed view.
 */
export function noteSelectRoute(response: SelectInEditorResponse, workspace: WorkspaceRef): void {
  const result = requireCase(response.result, "SelectInEditorResponse.result");
  if (result.case !== "success") return;
  const route = requireCase(result.value.route, "SelectInEditorResponse.result.success.route");
  switch (route.case) {
    case "relayed":
    case "selected":
      log.debug("the rail's click was {route_text}", {
        operation: "sidebar.row.select-route",
        context: { workspace: workspace.id, route: route.case },
      }, { route_text: route.case === "relayed" ? "relayed to the editor" : "selected by the daemon" });
      return;
    default: {
      const other: { case: string } = route;
      unreachableArm("SelectInEditorResponse.result.success.route", other.case);
    }
  }
}
