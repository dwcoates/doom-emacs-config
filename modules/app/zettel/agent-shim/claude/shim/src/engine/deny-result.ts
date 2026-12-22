/**
 * engine/deny-result.ts — the one builder of a `canUseTool` denial.
 *
 * THE VENDOR WRITES THE DENIAL'S MESSAGE AS THE CALL'S ERRORED TOOL RESULT,
 * and the API refuses an errored result with empty content. That record is in
 * the history, so every later request fails with it: one empty denial breaks
 * the session for good. Every denial therefore passes through here, which
 * `DenialMessage` (sdk/types.ts) makes the only way to build one.
 */
import type { DenialMessage, PermissionResultLike } from "../sdk/types.js";

/** What the model is told when the user refused a call and said nothing more. */
export const DENIED_WITHOUT_REASON = "The user denied this tool call and gave no reason.";

/** The reason, when it says anything: absence and a blank are both none. */
export function givenReason(reason: string | undefined): string | undefined {
  return reason === undefined || reason.trim() === "" ? undefined : reason;
}

/** The denial of a call, carrying `reason` or saying that none was given. */
export function denyResult(reason: string | undefined): Extract<PermissionResultLike, { behavior: "deny" }> {
  return { behavior: "deny", message: (givenReason(reason) ?? DENIED_WITHOUT_REASON) as DenialMessage };
}
