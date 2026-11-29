/**
 * convert/tools/send-user-file.ts — the agent sending the user files through
 * the vendor's own delivery.
 *
 * # The call names files, and its answer is prose
 *
 * `SendUserFile` is called with `{files, caption, status, display}`: the paths
 * to send, the agent's caption, and two literals (`status`, `display`) that are
 * not carried, because a constant is not a fact. The vendor answers with its
 * own sentence naming what it delivered, which is carried verbatim and never
 * parsed. Both settled arms restate the request the start carried, so a
 * settled frame alone draws the card.
 */
import { create } from "@bufbuild/protobuf";
import { bindLog } from "../../log.js";
import { conversationv1 } from "../../proto.js";
import { startedAt } from "../entries.js";
import type { PendingCall, ToolConverter, ToolOutcome } from "../tool-calls.js";
import { arr, failureOf, resultText, settle, str } from "./support.js";

const LOGGER = bindLog("shim.convert.tools.send-user-file", {
  component: "shim-convert-send-user-file",
  operation: "shim.convert.tools.send_user_file",
});

/** The one wrapper every frame of this unit shares. */
function item(result: conversationv1.AgentSendUserFile["result"]): conversationv1.AgentActivity["item"] {
  return {
    case: "sendUserFile",
    value: create(conversationv1.AgentSendUserFileSchema, { result }),
  };
}

/** What the call asked to send: its paths in order, and its caption when it gave one. */
function requestOf(call: PendingCall): conversationv1.AgentSendUserFileRequest {
  const files = (arr(call.input, "files") ?? []).filter((file): file is string => typeof file === "string");
  const caption = str(call.input, "caption");
  return create(conversationv1.AgentSendUserFileRequestSchema, {
    files,
    caption: caption === "" ? undefined : caption,
  });
}

export const sendUserFileConverter: ToolConverter = {
  kind: "send_user_file",
  // AgentSendUserFile declares no progress arm.
  carriesProgress: false,

  start(call) {
    const request = requestOf(call);
    LOGGER.logVerbose({ tool_use_id: call.toolUseId, files: request.files.length }, "the agent sent the user files");
    return item({
      case: "start",
      value: create(conversationv1.AgentSendUserFileStartSchema, {
        request,
        startedAt: startedAt(call.startedAtMs),
      }),
    });
  },

  settle(call: PendingCall, outcome: ToolOutcome) {
    const request = requestOf(call);
    if (outcome.isError) {
      LOGGER.logVerbose({ tool_use_id: call.toolUseId }, "sending the user files failed");
      return item({
        case: "failure",
        value: create(conversationv1.AgentSendUserFileFailureSchema, {
          error: failureOf(call, outcome),
          request,
        }),
      });
    }
    const text = resultText(outcome.content);
    if (text === "") {
      LOGGER.debug(
        { tool_use_id: call.toolUseId },
        "a file delivery returned no text; its answer is left unstated",
      );
    }
    LOGGER.logVerbose({ tool_use_id: call.toolUseId }, "the user's files were delivered");
    return item({
      case: "success",
      value: create(conversationv1.AgentSendUserFileSuccessSchema, {
        request,
        returnedText: text === "" ? undefined : text,
        settledAt: settle(call, outcome),
      }),
    });
  },
};
