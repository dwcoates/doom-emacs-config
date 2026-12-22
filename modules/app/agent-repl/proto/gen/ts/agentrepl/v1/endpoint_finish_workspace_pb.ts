// endpoint_finish_workspace.proto — FinishWorkspace. SIDEBAR section. THE ONE
// WAY A WORKSPACE ENDS: there is no closed workspace, only a finished one
// (owner ruling, 2026-12-14). The request says HOW the work ended, as its
// outcome:
//
//   - LAND: the daemon runs the repository's DEPLOY on the workspace's own
//     branch, in its own worktree, by its own session: the stages
//     `.agent-repl/lifecycle.yaml` describes (repoconfig.v1.LifecycleConfig),
//     its feed held and its bubble pinned until the deploy ends, and the
//     workspace finished as landed once the deploy succeeds. Success means
//     ENQUEUED; everything after rides the streams.
//   - DELIVERED: the work ended with nothing to land (an answered question, a
//     finished investigation). The workspace finishes once it is quiet.
//   - ABANDONED: the work was given up. The workspace finishes once it is
//     quiet.
//
// WHAT A FINISH LEAVES. The workspace's session is stopped and its linked
// worktree is removed; its branch, its transcripts and its record stay, so
// OpenWorkspace brings it back by checking the branch out again. A zettel chat
// thread has no worktree, so its finish removes nothing. THREE DAYS after it
// finishes the daemon PURGES the workspace on its own: its transcripts, a
// thread's graph and directory, and its record are deleted, and its branch is
// kept. A purged workspace cannot be reopened. No rpc purges.
//
// A REPOSITORY'S LEAD NEVER FINISHES (`repository_lead`): its worktree is the
// repository's main worktree.
//
// A DELIVERED OR ABANDONED FINISH REQUIRES QUIET: no turn in flight, no live
// detached work, and no queued merge. An undelivered held prompt does NOT
// block it: it stays held on the finished workspace. A busy workspace refuses (`blocked`), and the
// refusal MANIFESTS IN THE FOOTER as well, so the user sees why where they look.
// A finish whose arm asks to STAND is never refused for a blocker that clears on
// its own (a blocker above, or open children): it is recorded as the
// workspace's STANDING FINISH REQUEST, durably, and the daemon carries the finish
// out the moment nothing blocks it, re-judging it on every edge that can clear a
// blocker, never by polling. The request is withdrawn by
// WithdrawWorkspaceFinish, by any prompt the user sends the workspace, and by
// the finish itself.
//
// A WORKSPACE FINISHING ITSELF never races the turn that asks: its agent asks
// from inside a running turn, which is not counted as a blocker. When nothing
// else blocks, the finish is accepted as `finishes_when_turn_ends` and carried
// out at the edge where that turn ends. A self-finish always stands.
//
// THE FINISH STAGE RUNS FIRST for a landing. Once the turn that asked has
// ended, the repository's finish-stage hooks for the workspace's kind run in
// the workspace (repoconfig.v1.LifecycleConfig.finish), and only then is the
// deploy put in the queue. A failed finish hook withdraws the deploy before it
// is put in line, and the failure is handed back to the workspace's
// conversation.
//
// WHAT A LANDING DOES IS THE REPOSITORY'S, NEVER THE CALLER'S. The land arm
// names no destination, no tests and no hooks: the daemon reads them from the
// repository's deploy config when the deploy runs. Every one-shot is told to
// land itself this way when its work is done, whatever its repository.
//
// THE REQUEST NAMES NO TARGET. Where a workspace lands was fixed when it was
// created (agentrepl.v1.WorkspaceLandingTarget) or last retargeted
// (agentrepl.v1.SetWorkspaceParent): the primary branch, or the workspace whose
// branch it was cut from. The daemon reads it from the workspace's own record,
// so no request can deploy work anywhere else.
//
// WHO MAY ASK. The workspace itself, the user, its owner (a child's parent), or
// the workspace it lands into. Any other requester is refused
// (`requester_may_not_land`).
//
// A WORKSPACE OTHERS STILL WORK FOR IS NOT FINISHED. While a child of it, or a
// workspace landing into its branch, is open, the finish is refused
// (`has_open_children`) unless it stands: every child is accounted for, landed
// or finished, before its parent's work moves on. A delivered or abandoned
// finish may instead DE-PARENT its open children
// (FinishWorkspaceDelivered.deparent_children): the workspace finishes alone,
// and each open child stays open as an ordinary workspace of its
// repository's own space. A workspace landing into the finished one keeps that
// landing, and its own landing is refused (`parent_not_open`) until it is
// retargeted.
//
// A DEPLOY THAT FAILS NEVER FINISHES THE WORKSPACE: its feed is released and
// the failure is handed back to its conversation
// (conversation.v1.PromptOrigin.PROMPT_ORIGIN_MERGE_HANDBACK), and also to the
// requesting owner's when its owner asked, which is prompted to investigate.
//
// Deploying work that is not a workspace's own branch -- a subagent's branch,
// or one an agent cut by hand -- is a one-shot child cut from that branch
// (agentrepl.v1.CreateWorkspaceOneShot.source_branch), which lands itself.

// @generated by protoc-gen-es v2.14.1 with parameter "target=ts"
// @generated from file agentrepl/v1/endpoint_finish_workspace.proto (package agentrepl.v1, syntax proto3)
/* eslint-disable */

import type { GenFile, GenMessage } from "@bufbuild/protobuf/codegenv2";
import { fileDesc, messageDesc } from "@bufbuild/protobuf/codegenv2";
import type { LifecycleConfigInvalid, LifecycleConfigMissing } from "./lifecycle_config_refusal_pb";
import { file_agentrepl_v1_lifecycle_config_refusal } from "./lifecycle_config_refusal_pb";
import type { WorkspaceHasOpenChildren, WorkspaceLeadsRepository, WorkspaceParentNotOpen } from "./family_pb";
import { file_agentrepl_v1_family } from "./family_pb";
import type { MergeQueueStatusOffQueueCause } from "./merge_queue_status_pb";
import { file_agentrepl_v1_merge_queue_status } from "./merge_queue_status_pb";
import type { MergeWorkspaceVersionIncrement, MergeWorkspaceVersionIncrementRequired, MergeWorkspaceVersionIncrementUnexpected } from "./merge_version_increment_pb";
import { file_agentrepl_v1_merge_version_increment } from "./merge_version_increment_pb";
import type { WorkspaceFinishBlocked, WorkspaceFinishWaits } from "./workspace_finish_pb";
import { file_agentrepl_v1_workspace_finish } from "./workspace_finish_pb";
import type { MergeQueuePlacement, MergeQueuePlacementBehindNotInLine, WorkspaceRequester } from "./workspace_topology_pb";
import { file_agentrepl_v1_workspace_topology } from "./workspace_topology_pb";
import type { WorkspaceRef } from "../../workspace/v1/workspace_pb";
import { file_workspace_v1_workspace } from "../../workspace/v1/workspace_pb";
import type { Message } from "@bufbuild/protobuf";

/**
 * Describes the file agentrepl/v1/endpoint_finish_workspace.proto.
 */
export const file_agentrepl_v1_endpoint_finish_workspace: GenFile = /*@__PURE__*/
  fileDesc("CixhZ2VudHJlcGwvdjEvZW5kcG9pbnRfZmluaXNoX3dvcmtzcGFjZS5wcm90bxIMYWdlbnRyZXBsLnYxIvICChZGaW5pc2hXb3Jrc3BhY2VSZXF1ZXN0Ei0KCXdvcmtzcGFjZRgBIAEoCzIaLndvcmtzcGFjZS52MS5Xb3Jrc3BhY2VSZWYSMwoJcmVxdWVzdGVyGAIgASgLMiAuYWdlbnRyZXBsLnYxLldvcmtzcGFjZVJlcXVlc3RlchIxCgRsYW5kGAYgASgLMiEuYWdlbnRyZXBsLnYxLkZpbmlzaFdvcmtzcGFjZUxhbmRIABI7CglkZWxpdmVyZWQYByABKAsyJi5hZ2VudHJlcGwudjEuRmluaXNoV29ya3NwYWNlRGVsaXZlcmVkSAASOwoJYWJhbmRvbmVkGAggASgLMiYuYWdlbnRyZXBsLnYxLkZpbmlzaFdvcmtzcGFjZUFiYW5kb25lZEgAQgkKB291dGNvbWVKBAgDEARKBAgEEAVKBAgFEAZSEXZlcnNpb25faW5jcmVtZW50UglwbGFjZW1lbnRSDHByb2ZpbGVfZ2F0ZSLYAQoTRmluaXNoV29ya3NwYWNlTGFuZBJMChF2ZXJzaW9uX2luY3JlbWVudBgBIAEoCzIsLmFnZW50cmVwbC52MS5NZXJnZVdvcmtzcGFjZVZlcnNpb25JbmNyZW1lbnRIAIgBARI5CglwbGFjZW1lbnQYAiABKAsyIS5hZ2VudHJlcGwudjEuTWVyZ2VRdWV1ZVBsYWNlbWVudEgBiAEBEhQKDHByb2ZpbGVfZ2F0ZRgDIAEoCEIUChJfdmVyc2lvbl9pbmNyZW1lbnRCDAoKX3BsYWNlbWVudCJEChhGaW5pc2hXb3Jrc3BhY2VEZWxpdmVyZWQSDQoFc3RhbmQYASABKAgSGQoRZGVwYXJlbnRfY2hpbGRyZW4YAiABKAgiRAoYRmluaXNoV29ya3NwYWNlQWJhbmRvbmVkEg0KBXN0YW5kGAEgASgIEhkKEWRlcGFyZW50X2NoaWxkcmVuGAIgASgIIpEBChdGaW5pc2hXb3Jrc3BhY2VSZXNwb25zZRI3CgdzdWNjZXNzGAEgASgLMiQuYWdlbnRyZXBsLnYxLkZpbmlzaFdvcmtzcGFjZVN1Y2Nlc3NIABIzCgVlcnJvchgCIAEoCzIiLmFnZW50cmVwbC52MS5GaW5pc2hXb3Jrc3BhY2VFcnJvckgAQggKBnJlc3VsdCKPAwoWRmluaXNoV29ya3NwYWNlU3VjY2VzcxI8CgZxdWV1ZWQYASABKAsyKi5hZ2VudHJlcGwudjEuRmluaXNoV29ya3NwYWNlU3VjY2Vzc1F1ZXVlZEgAEk8KEGxhbmRpbmdfZGlyZWN0bHkYAiABKAsyMy5hZ2VudHJlcGwudjEuRmluaXNoV29ya3NwYWNlU3VjY2Vzc0xhbmRpbmdEaXJlY3RseUgAEkAKCGZpbmlzaGVkGAMgASgLMiwuYWdlbnRyZXBsLnYxLkZpbmlzaFdvcmtzcGFjZVN1Y2Nlc3NGaW5pc2hlZEgAElsKF2ZpbmlzaGVzX3doZW5fdHVybl9lbmRzGAQgASgLMjguYWdlbnRyZXBsLnYxLkZpbmlzaFdvcmtzcGFjZVN1Y2Nlc3NGaW5pc2hlc1doZW5UdXJuRW5kc0gAEjwKBnN0YW5kcxgFIAEoCzIqLmFnZW50cmVwbC52MS5GaW5pc2hXb3Jrc3BhY2VTdWNjZXNzU3RhbmRzSABCCQoHb3V0Y29tZSIeChxGaW5pc2hXb3Jrc3BhY2VTdWNjZXNzUXVldWVkIicKJUZpbmlzaFdvcmtzcGFjZVN1Y2Nlc3NMYW5kaW5nRGlyZWN0bHkiIAoeRmluaXNoV29ya3NwYWNlU3VjY2Vzc0ZpbmlzaGVkIiwKKkZpbmlzaFdvcmtzcGFjZVN1Y2Nlc3NGaW5pc2hlc1doZW5UdXJuRW5kcyJRChxGaW5pc2hXb3Jrc3BhY2VTdWNjZXNzU3RhbmRzEjEKBXdhaXRzGAEgASgLMiIuYWdlbnRyZXBsLnYxLldvcmtzcGFjZUZpbmlzaFdhaXRzIrwOChRGaW5pc2hXb3Jrc3BhY2VFcnJvchJKChF1bmtub3duX3dvcmtzcGFjZRgBIAEoCzItLmFnZW50cmVwbC52MS5GaW5pc2hXb3Jrc3BhY2VVbmtub3duV29ya3NwYWNlSAASUwoWd29ya3NwYWNlX3JlZl9taXNtYXRjaBgCIAEoCzIxLmFnZW50cmVwbC52MS5GaW5pc2hXb3Jrc3BhY2VXb3Jrc3BhY2VSZWZNaXNtYXRjaEgAEkoKEXRyYW5zZmVycmluZ19hd2F5GAMgASgLMi0uYWdlbnRyZXBsLnYxLkZpbmlzaFdvcmtzcGFjZVRyYW5zZmVycmluZ0F3YXlIABJFCg9ub3RfeWV0X2Fkb3B0ZWQYBCABKAsyKi5hZ2VudHJlcGwudjEuRmluaXNoV29ya3NwYWNlTm90WWV0QWRvcHRlZEgAEkUKD25vX2xheW91dF9mYWN0cxgFIAEoCzIqLmFnZW50cmVwbC52MS5GaW5pc2hXb3Jrc3BhY2VOb0xheW91dEZhY3RzSAASRgoPc2Vzc2lvbl9kZWxldGVkGAYgASgLMisuYWdlbnRyZXBsLnYxLkZpbmlzaFdvcmtzcGFjZVNlc3Npb25EZWxldGVkSAASRAoOYWxyZWFkeV9xdWV1ZWQYByABKAsyKi5hZ2VudHJlcGwudjEuRmluaXNoV29ya3NwYWNlQWxyZWFkeVF1ZXVlZEgAEkoKEWFscmVhZHlfZGVwbG95aW5nGAggASgLMi0uYWdlbnRyZXBsLnYxLkZpbmlzaFdvcmtzcGFjZUFscmVhZHlEZXBsb3lpbmdIABJaChp2ZXJzaW9uX2luY3JlbWVudF9yZXF1aXJlZBgJIAEoCzI0LmFnZW50cmVwbC52MS5NZXJnZVdvcmtzcGFjZVZlcnNpb25JbmNyZW1lbnRSZXF1aXJlZEgAEl4KHHZlcnNpb25faW5jcmVtZW50X3VuZXhwZWN0ZWQYCiABKAsyNi5hZ2VudHJlcGwudjEuTWVyZ2VXb3Jrc3BhY2VWZXJzaW9uSW5jcmVtZW50VW5leHBlY3RlZEgAEkMKEWhhc19vcGVuX2NoaWxkcmVuGAsgASgLMiYuYWdlbnRyZXBsLnYxLldvcmtzcGFjZUhhc09wZW5DaGlsZHJlbkgAElIKFnJlcXVlc3Rlcl9tYXlfbm90X2xhbmQYDSABKAsyMC5hZ2VudHJlcGwudjEuRmluaXNoV29ya3NwYWNlUmVxdWVzdGVyTWF5Tm90TGFuZEgAElAKFW5vX2JyYW5jaF9jaGVja2VkX291dBgOIAEoCzIvLmFnZW50cmVwbC52MS5GaW5pc2hXb3Jrc3BhY2VOb0JyYW5jaENoZWNrZWRPdXRIABJAChBub19kZXBsb3lfY29uZmlnGA8gASgLMiQuYWdlbnRyZXBsLnYxLkxpZmVjeWNsZUNvbmZpZ01pc3NpbmdIABJFChVkZXBsb3lfY29uZmlnX2ludmFsaWQYECABKAsyJC5hZ2VudHJlcGwudjEuTGlmZWN5Y2xlQ29uZmlnSW52YWxpZEgAElgKHHBsYWNlbWVudF9iZWhpbmRfbm90X2luX2xpbmUYESABKAsyMC5hZ2VudHJlcGwudjEuTWVyZ2VRdWV1ZVBsYWNlbWVudEJlaGluZE5vdEluTGluZUgAEkUKD21lcmdlX29mZl9xdWV1ZRgSIAEoCzIqLmFnZW50cmVwbC52MS5GaW5pc2hXb3Jrc3BhY2VNZXJnZU9mZlF1ZXVlSAASZAofcGxhY2VtZW50X2NvbmZsaWN0c193aXRoX3N0b3JlZBgTIAEoCzI5LmFnZW50cmVwbC52MS5GaW5pc2hXb3Jrc3BhY2VQbGFjZW1lbnRDb25mbGljdHNXaXRoU3RvcmVkSAASNwoHYmxvY2tlZBgVIAEoCzIkLmFnZW50cmVwbC52MS5Xb3Jrc3BhY2VGaW5pc2hCbG9ja2VkSAASQQoPcmVwb3NpdG9yeV9sZWFkGBYgASgLMiYuYWdlbnRyZXBsLnYxLldvcmtzcGFjZUxlYWRzUmVwb3NpdG9yeUgAEk4KE3VuY29tbWl0dGVkX2NoYW5nZXMYFyABKAsyLy5hZ2VudHJlcGwudjEuRmluaXNoV29ya3NwYWNlVW5jb21taXR0ZWRDaGFuZ2VzSAASVQoXd29ya3RyZWVfcmVtb3ZhbF9mYWlsZWQYGCABKAsyMi5hZ2VudHJlcGwudjEuRmluaXNoV29ya3NwYWNlV29ya3RyZWVSZW1vdmFsRmFpbGVkSAASPwoPcGFyZW50X25vdF9vcGVuGBkgASgLMiQuYWdlbnRyZXBsLnYxLldvcmtzcGFjZVBhcmVudE5vdE9wZW5IAEIHCgVjYXVzZUoECAwQDUoECBQQFVILb3duZXJfbGFuZHNSEnJ1bGVfY2hlY2tzX2ZhaWxlZCJACiFGaW5pc2hXb3Jrc3BhY2VVbmNvbW1pdHRlZENoYW5nZXMSCwoDZGlyGAEgASgJEg4KBmRldGFpbBgCIAEoCSJDCiRGaW5pc2hXb3Jrc3BhY2VXb3JrdHJlZVJlbW92YWxGYWlsZWQSCwoDZGlyGAEgASgJEg4KBmRldGFpbBgCIAEoCSKWAQorRmluaXNoV29ya3NwYWNlUGxhY2VtZW50Q29uZmxpY3RzV2l0aFN0b3JlZBIxCgZzdG9yZWQYASABKAsyIS5hZ2VudHJlcGwudjEuTWVyZ2VRdWV1ZVBsYWNlbWVudBI0CglyZXF1ZXN0ZWQYAiABKAsyIS5hZ2VudHJlcGwudjEuTWVyZ2VRdWV1ZVBsYWNlbWVudCIhCh9GaW5pc2hXb3Jrc3BhY2VVbmtub3duV29ya3NwYWNlIjsKI0ZpbmlzaFdvcmtzcGFjZVdvcmtzcGFjZVJlZk1pc21hdGNoEhQKDHJlZ2lzdHJ5X2RpchgBIAEoCSIyCh9GaW5pc2hXb3Jrc3BhY2VUcmFuc2ZlcnJpbmdBd2F5Eg8KB2FkZHJlc3MYASABKAkiQAocRmluaXNoV29ya3NwYWNlTm90WWV0QWRvcHRlZBIUCgdhZGRyZXNzGAEgASgJSACIAQFCCgoIX2FkZHJlc3MiHgocRmluaXNoV29ya3NwYWNlTm9MYXlvdXRGYWN0cyIfCh1GaW5pc2hXb3Jrc3BhY2VTZXNzaW9uRGVsZXRlZCIeChxGaW5pc2hXb3Jrc3BhY2VBbHJlYWR5UXVldWVkIiEKH0ZpbmlzaFdvcmtzcGFjZUFscmVhZHlEZXBsb3lpbmciJAoiRmluaXNoV29ya3NwYWNlUmVxdWVzdGVyTWF5Tm90TGFuZCJaChxGaW5pc2hXb3Jrc3BhY2VNZXJnZU9mZlF1ZXVlEjoKBWNhdXNlGAEgASgLMisuYWdlbnRyZXBsLnYxLk1lcmdlUXVldWVTdGF0dXNPZmZRdWV1ZUNhdXNlIjAKIUZpbmlzaFdvcmtzcGFjZU5vQnJhbmNoQ2hlY2tlZE91dBILCgNkaXIYASABKAlCKlooYWdlbnRyZXBsL3Byb3RvL2FnZW50cmVwbC92MTthZ2VudHJlcGx2MWIGcHJvdG8z", [file_agentrepl_v1_lifecycle_config_refusal, file_agentrepl_v1_family, file_agentrepl_v1_merge_queue_status, file_agentrepl_v1_merge_version_increment, file_agentrepl_v1_workspace_finish, file_agentrepl_v1_workspace_topology, file_workspace_v1_workspace]);

/**
 * A request to end a workspace, saying how its work ended.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceRequest
 */
export type FinishWorkspaceRequest = Message<"agentrepl.v1.FinishWorkspaceRequest"> & {
  /**
   * The workspace that ends; for a landing, its own branch is what deploys.
   *
   * @generated from field: workspace.v1.WorkspaceRef workspace = 1;
   */
  workspace?: WorkspaceRef | undefined;

  /**
   * Who asked: the workspace itself, its owner, the workspace it lands into,
   * or the user. Any other workspace is refused (`requester_may_not_land`).
   * REQUIRED.
   *
   * @generated from field: agentrepl.v1.WorkspaceRequester requester = 2;
   */
  requester?: WorkspaceRequester | undefined;

  /**
   * HOW THE WORK ENDED. REQUIRED: a request with no outcome set is invalid.
   * The arm is recorded with the finish (frontend.v1.RosterRowFinish), so a
   * reader learns from the record whether the work landed, was delivered with
   * nothing to land, or was given up.
   *
   * @generated from oneof agentrepl.v1.FinishWorkspaceRequest.outcome
   */
  outcome: {
    /**
     * The work lands: the repository's deploy runs on the branch, and the
     * workspace finishes as landed once it succeeds.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceLand land = 6;
     */
    value: FinishWorkspaceLand;
    case: "land";
  } | {
    /**
     * The work ended with nothing to land. The workspace finishes once quiet.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceDelivered delivered = 7;
     */
    value: FinishWorkspaceDelivered;
    case: "delivered";
  } | {
    /**
     * The work was given up. The workspace finishes once quiet, and its
     * uncommitted changes are removed with its worktree.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceAbandoned abandoned = 8;
     */
    value: FinishWorkspaceAbandoned;
    case: "abandoned";
  } | { case: undefined; value?: undefined };
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceRequest.
 * Use `create(FinishWorkspaceRequestSchema)` to create a new message.
 */
export const FinishWorkspaceRequestSchema: GenMessage<FinishWorkspaceRequest> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 0);

/**
 * A finish that lands the workspace's work through its repository's deploy.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceLand
 */
export type FinishWorkspaceLand = Message<"agentrepl.v1.FinishWorkspaceLand"> & {
  /**
   * How this deploy moves its repository's version, and its changelog line;
   * see merge_version_increment.proto for which deploys must, may, and must
   * not carry one. Applied when the local merge LANDS: the queue reads the
   * highest `MAJOR.MINOR.PATCH` tag reachable from the target's tip as it was
   * before the landing, so deploys reordered in the queue still produce
   * consecutive versions.
   *
   * @generated from field: optional agentrepl.v1.MergeWorkspaceVersionIncrement version_increment = 1;
   */
  versionIncrement?: MergeWorkspaceVersionIncrement | undefined;

  /**
   * Where the deploy joins its queue. A one-shot created with a placement
   * for its finish (CreateWorkspaceOneShot.finish_placement) joins there:
   * UNSET takes the stored one, and a different one is refused
   * (`placement_conflicts_with_stored`). Every other landing through the
   * queue must name one, and is refused as invalid without it. A deploy
   * remediation or escalation's landing never joins the queue
   * (FinishWorkspaceSuccess.landing_directly), so it names none, and one it
   * names is not read.
   *
   * @generated from field: optional agentrepl.v1.MergeQueuePlacement placement = 2;
   */
  placement?: MergeQueuePlacement | undefined;

  /**
   * Profile the deploy's test gate (testrun.v1.TestRunRequest.profile), as
   * CreateWorkspaceOneShot.profile_gate does. Off by default. A landing that
   * lands directly runs no gate, so it is not read there.
   *
   * @generated from field: bool profile_gate = 3;
   */
  profileGate: boolean;
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceLand.
 * Use `create(FinishWorkspaceLandSchema)` to create a new message.
 */
export const FinishWorkspaceLandSchema: GenMessage<FinishWorkspaceLand> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 1);

/**
 * A finish whose work ended with nothing to land: an answered question, a
 * finished investigation, a change already landed by other means.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceDelivered
 */
export type FinishWorkspaceDelivered = Message<"agentrepl.v1.FinishWorkspaceDelivered"> & {
  /**
   * TRUE asks that a finish refused for a blocker that clears on its own
   * stand as the workspace's standing finish request instead
   * (FinishWorkspaceSuccess.stands). FALSE is the one-time finish: such a
   * refusal answers `blocked` or `has_open_children` and nothing stands. The
   * editor's gesture sends FALSE, because the user is answered at once in the
   * footer; `agent-repld workspace finished` sends TRUE. A self-finish stands
   * either way.
   *
   * @generated from field: bool stand = 1;
   */
  stand: boolean;

  /**
   * TRUE finishes the workspace ALONE over its open children: in the same
   * write as the finish, every open child (and every open workspace beneath a
   * finished child) loses its parent and becomes an ordinary workspace of its
   * repository's own space -- no parent, no owner, followed by nobody -- as a
   * peer created there stands. Where each of them lands is NOT changed: a
   * workspace landing into this one keeps that landing target, and its own
   * landing is refused (FinishWorkspaceError.parent_not_open) until it is
   * retargeted (SetWorkspaceParent), so abandoned work is never carried to
   * the main branch unasked. Only an open workspace landing into this one
   * whose merge already stands in its queue (in line, off it, or deploying)
   * still refuses the finish (`has_open_children`, naming it in
   * `landing_into`). FALSE is the finish that holds for its open children
   * (`has_open_children`, or a standing wait). A standing finish records the
   * choice and applies it when it is carried out.
   *
   * @generated from field: bool deparent_children = 2;
   */
  deparentChildren: boolean;
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceDelivered.
 * Use `create(FinishWorkspaceDeliveredSchema)` to create a new message.
 */
export const FinishWorkspaceDeliveredSchema: GenMessage<FinishWorkspaceDelivered> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 2);

/**
 * A finish whose work was given up.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceAbandoned
 */
export type FinishWorkspaceAbandoned = Message<"agentrepl.v1.FinishWorkspaceAbandoned"> & {
  /**
   * As FinishWorkspaceDelivered.stand: TRUE lets a finish refused for a
   * blocker that clears on its own stand as the workspace's standing finish
   * request. A self-finish stands either way.
   *
   * @generated from field: bool stand = 1;
   */
  stand: boolean;

  /**
   * As FinishWorkspaceDelivered.deparent_children: TRUE finishes the
   * workspace alone, its open children re-filed in their repository's own
   * space with no parent, each keeping where it lands.
   *
   * @generated from field: bool deparent_children = 2;
   */
  deparentChildren: boolean;
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceAbandoned.
 * Use `create(FinishWorkspaceAbandonedSchema)` to create a new message.
 */
export const FinishWorkspaceAbandonedSchema: GenMessage<FinishWorkspaceAbandoned> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 3);

/**
 * THE ARM IS THE OUTCOME.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceResponse
 */
export type FinishWorkspaceResponse = Message<"agentrepl.v1.FinishWorkspaceResponse"> & {
  /**
   * @generated from oneof agentrepl.v1.FinishWorkspaceResponse.result
   */
  result: {
    /**
     * @generated from field: agentrepl.v1.FinishWorkspaceSuccess success = 1;
     */
    value: FinishWorkspaceSuccess;
    case: "success";
  } | {
    /**
     * @generated from field: agentrepl.v1.FinishWorkspaceError error = 2;
     */
    value: FinishWorkspaceError;
    case: "error";
  } | { case: undefined; value?: undefined };
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceResponse.
 * Use `create(FinishWorkspaceResponseSchema)` to create a new message.
 */
export const FinishWorkspaceResponseSchema: GenMessage<FinishWorkspaceResponse> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 4);

/**
 * The finish was accepted. THE ARM IS WHEN AND HOW THE WORKSPACE FINISHES;
 * every visible effect arrives on the streams.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceSuccess
 */
export type FinishWorkspaceSuccess = Message<"agentrepl.v1.FinishWorkspaceSuccess"> & {
  /**
   * @generated from oneof agentrepl.v1.FinishWorkspaceSuccess.outcome
   */
  outcome: {
    /**
     * A landing whose deploy joined its repository's merge queue, at the
     * placement asked for. The workspace finishes as landed once it deploys.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceSuccessQueued queued = 1;
     */
    value: FinishWorkspaceSuccessQueued;
    case: "queued";
  } | {
    /**
     * A landing of a deploy remediation workspace
     * (repoconfig.v1.LifecycleConfig.deploy_checks), whose work lands
     * without the queue: the daemon runs the full test gate on its branch,
     * and on a failure resumes this workspace with the failures to fix them
     * and land again; on a pass it lands the branch directly on the main
     * branch and deploys, and the deploy is checked by the chain's intake.
     * Each step is recorded before it runs, so the daemon that serves after
     * the deploy carries on where it stood.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceSuccessLandingDirectly landing_directly = 2;
     */
    value: FinishWorkspaceSuccessLandingDirectly;
    case: "landingDirectly";
  } | {
    /**
     * A delivered or abandoned finish, carried out now: the session is
     * stopped, the worktree removed and the finish recorded.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceSuccessFinished finished = 3;
     */
    value: FinishWorkspaceSuccessFinished;
    case: "finished";
  } | {
    /**
     * A delivered or abandoned self-finish, accepted: the workspace finishes
     * when the turn that asked ends. The caller's turn goes on.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceSuccessFinishesWhenTurnEnds finishes_when_turn_ends = 4;
     */
    value: FinishWorkspaceSuccessFinishesWhenTurnEnds;
    case: "finishesWhenTurnEnds";
  } | {
    /**
     * A delivered or abandoned finish that was blocked, and now stands as the
     * workspace's standing finish request: the daemon finishes the workspace
     * once nothing in `waits` blocks it, unless the request is withdrawn
     * first. Answered only to an arm that asked to stand, or to a
     * self-finish that something other than its asking turn blocks.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceSuccessStands stands = 5;
     */
    value: FinishWorkspaceSuccessStands;
    case: "stands";
  } | { case: undefined; value?: undefined };
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceSuccess.
 * Use `create(FinishWorkspaceSuccessSchema)` to create a new message.
 */
export const FinishWorkspaceSuccessSchema: GenMessage<FinishWorkspaceSuccess> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 5);

/**
 * Queued. No fields: the queue's notices say where it stands.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceSuccessQueued
 */
export type FinishWorkspaceSuccessQueued = Message<"agentrepl.v1.FinishWorkspaceSuccessQueued"> & {
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceSuccessQueued.
 * Use `create(FinishWorkspaceSuccessQueuedSchema)` to create a new message.
 */
export const FinishWorkspaceSuccessQueuedSchema: GenMessage<FinishWorkspaceSuccessQueued> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 6);

/**
 * Landing directly. No fields: the gate's outcome reaches the workspace as
 * a resumed turn on a failure, and the landing and deploy as notices.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceSuccessLandingDirectly
 */
export type FinishWorkspaceSuccessLandingDirectly = Message<"agentrepl.v1.FinishWorkspaceSuccessLandingDirectly"> & {
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceSuccessLandingDirectly.
 * Use `create(FinishWorkspaceSuccessLandingDirectlySchema)` to create a new message.
 */
export const FinishWorkspaceSuccessLandingDirectlySchema: GenMessage<FinishWorkspaceSuccessLandingDirectly> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 7);

/**
 * Finished now. No fields: the roster's new state arrives on its stream.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceSuccessFinished
 */
export type FinishWorkspaceSuccessFinished = Message<"agentrepl.v1.FinishWorkspaceSuccessFinished"> & {
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceSuccessFinished.
 * Use `create(FinishWorkspaceSuccessFinishedSchema)` to create a new message.
 */
export const FinishWorkspaceSuccessFinishedSchema: GenMessage<FinishWorkspaceSuccessFinished> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 8);

/**
 * Finishing when the asking turn ends: the self-finish stands, and its asking
 * turn is the only thing it waits on. No fields.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceSuccessFinishesWhenTurnEnds
 */
export type FinishWorkspaceSuccessFinishesWhenTurnEnds = Message<"agentrepl.v1.FinishWorkspaceSuccessFinishesWhenTurnEnds"> & {
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceSuccessFinishesWhenTurnEnds.
 * Use `create(FinishWorkspaceSuccessFinishesWhenTurnEndsSchema)` to create a new message.
 */
export const FinishWorkspaceSuccessFinishesWhenTurnEndsSchema: GenMessage<FinishWorkspaceSuccessFinishesWhenTurnEnds> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 9);

/**
 * The finish stands, waiting on what blocks it now.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceSuccessStands
 */
export type FinishWorkspaceSuccessStands = Message<"agentrepl.v1.FinishWorkspaceSuccessStands"> & {
  /**
   * What blocked the finish when it was asked, the same evidence a refusal
   * carries. The request is judged again on every edge that can clear any of
   * it, so this is the picture at the ask, not a promise of the order the
   * blockers clear in.
   *
   * @generated from field: agentrepl.v1.WorkspaceFinishWaits waits = 1;
   */
  waits?: WorkspaceFinishWaits | undefined;
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceSuccessStands.
 * Use `create(FinishWorkspaceSuccessStandsSchema)` to create a new message.
 */
export const FinishWorkspaceSuccessStandsSchema: GenMessage<FinishWorkspaceSuccessStands> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 10);

/**
 * @generated from message agentrepl.v1.FinishWorkspaceError
 */
export type FinishWorkspaceError = Message<"agentrepl.v1.FinishWorkspaceError"> & {
  /**
   * @generated from oneof agentrepl.v1.FinishWorkspaceError.cause
   */
  cause: {
    /**
     * The workspace id is not in the daemon's registry.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceUnknownWorkspace unknown_workspace = 1;
     */
    value: FinishWorkspaceUnknownWorkspace;
    case: "unknownWorkspace";
  } | {
    /**
     * The echoed dir disagrees with the registry's dir for this id.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceWorkspaceRefMismatch workspace_ref_mismatch = 2;
     */
    value: FinishWorkspaceWorkspaceRefMismatch;
    case: "workspaceRefMismatch";
  } | {
    /**
     * This daemon released the workspace to a successor; dial `address`.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceTransferringAway transferring_away = 3;
     */
    value: FinishWorkspaceTransferringAway;
    case: "transferringAway";
  } | {
    /**
     * A joining daemon has not finished adopting this workspace yet.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceNotYetAdopted not_yet_adopted = 4;
     */
    value: FinishWorkspaceNotYetAdopted;
    case: "notYetAdopted";
  } | {
    /**
     * The daemon holds no layout facts for this workspace to deploy with,
     * and never infers them. Restating where it lands
     * (SetWorkspaceParentRequest.landing_target) records them.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceNoLayoutFacts no_layout_facts = 5;
     */
    value: FinishWorkspaceNoLayoutFacts;
    case: "noLayoutFacts";
  } | {
    /**
     * The workspace's session has been deleted.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceSessionDeleted session_deleted = 6;
     */
    value: FinishWorkspaceSessionDeleted;
    case: "sessionDeleted";
  } | {
    /**
     * This workspace's deploy is already in the queue.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceAlreadyQueued already_queued = 7;
     */
    value: FinishWorkspaceAlreadyQueued;
    case: "alreadyQueued";
  } | {
    /**
     * This workspace's deploy is already in flight.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceAlreadyDeploying already_deploying = 8;
     */
    value: FinishWorkspaceAlreadyDeploying;
    case: "alreadyDeploying";
  } | {
    /**
     * The deploy lands on a versioned repository's main branch, was asked for
     * by an agent, and carries no version increment. Nothing was recorded; the
     * caller re-sends with one.
     *
     * @generated from field: agentrepl.v1.MergeWorkspaceVersionIncrementRequired version_increment_required = 9;
     */
    value: MergeWorkspaceVersionIncrementRequired;
    case: "versionIncrementRequired";
  } | {
    /**
     * The deploy carries a version increment it may not carry. Nothing was
     * recorded; the caller re-sends without one.
     *
     * @generated from field: agentrepl.v1.MergeWorkspaceVersionIncrementUnexpected version_increment_unexpected = 10;
     */
    value: MergeWorkspaceVersionIncrementUnexpected;
    case: "versionIncrementUnexpected";
  } | {
    /**
     * The workspace has open children, backlogged ones included, and the
     * finish did not ask to stand. Every open child must be landed or
     * finished before the workspace that is their parent finishes.
     *
     * @generated from field: agentrepl.v1.WorkspaceHasOpenChildren has_open_children = 11;
     */
    value: WorkspaceHasOpenChildren;
    case: "hasOpenChildren";
  } | {
    /**
     * The requester is neither the workspace, nor its owner, nor the user.
     * Nothing was recorded.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceRequesterMayNotLand requester_may_not_land = 13;
     */
    value: FinishWorkspaceRequesterMayNotLand;
    case: "requesterMayNotLand";
  } | {
    /**
     * The workspace's worktree has no branch checked out (its HEAD is
     * detached), so there is no branch of its own to deploy. Nothing was
     * recorded.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceNoBranchCheckedOut no_branch_checked_out = 14;
     */
    value: FinishWorkspaceNoBranchCheckedOut;
    case: "noBranchCheckedOut";
  } | {
    /**
     * The repository has no `.agent-repl/lifecycle.yaml`, so nothing says what
     * finishing does there. Nothing was recorded.
     *
     * @generated from field: agentrepl.v1.LifecycleConfigMissing no_deploy_config = 15;
     */
    value: LifecycleConfigMissing;
    case: "noDeployConfig";
  } | {
    /**
     * The repository's `.agent-repl/lifecycle.yaml` could not be read or does
     * not decode as repoconfig.v1.LifecycleConfig. Nothing was recorded.
     *
     * @generated from field: agentrepl.v1.LifecycleConfigInvalid deploy_config_invalid = 16;
     */
    value: LifecycleConfigInvalid;
    case: "deployConfigInvalid";
  } | {
    /**
     * The merge asked to go behind a merge not in its queue. Nothing was
     * recorded.
     *
     * @generated from field: agentrepl.v1.MergeQueuePlacementBehindNotInLine placement_behind_not_in_line = 17;
     */
    value: MergeQueuePlacementBehindNotInLine;
    case: "placementBehindNotInLine";
  } | {
    /**
     * The workspace's merge left its queue without landing and its request
     * still stands: a request ends only by landing or by an explicit
     * discard, so it is put back in line as itself (RequeueMerge,
     * `agent-repld merge-queue requeue`) or discarded (DiscardMerge) first,
     * never asked for a second time. Nothing was recorded.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceMergeOffQueue merge_off_queue = 18;
     */
    value: FinishWorkspaceMergeOffQueue;
    case: "mergeOffQueue";
  } | {
    /**
     * The finish named a placement other than the one stored when the
     * one-shot was created (CreateWorkspaceOneShot.finish_placement).
     * Nothing was recorded.
     *
     * @generated from field: agentrepl.v1.FinishWorkspacePlacementConflictsWithStored placement_conflicts_with_stored = 19;
     */
    value: FinishWorkspacePlacementConflictsWithStored;
    case: "placementConflictsWithStored";
  } | {
    /**
     * A delivered or abandoned finish found work in flight, and did not ask
     * to stand; the footer's finish-blocked state carries the reasons.
     * Nothing was recorded.
     *
     * @generated from field: agentrepl.v1.WorkspaceFinishBlocked blocked = 21;
     */
    value: WorkspaceFinishBlocked;
    case: "blocked";
  } | {
    /**
     * The workspace is its repository's lead, which never finishes. Nothing
     * was recorded.
     *
     * @generated from field: agentrepl.v1.WorkspaceLeadsRepository repository_lead = 22;
     */
    value: WorkspaceLeadsRepository;
    case: "repositoryLead";
  } | {
    /**
     * A delivered finish found uncommitted changes in the worktree, which the
     * finish would remove. Nothing was recorded: the work is committed (or
     * the finish is abandoned) first.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceUncommittedChanges uncommitted_changes = 23;
     */
    value: FinishWorkspaceUncommittedChanges;
    case: "uncommittedChanges";
  } | {
    /**
     * The worktree could not be removed. The session is stopped and the
     * workspace stays open; nothing of the finish was recorded.
     *
     * @generated from field: agentrepl.v1.FinishWorkspaceWorktreeRemovalFailed worktree_removal_failed = 24;
     */
    value: FinishWorkspaceWorktreeRemovalFailed;
    case: "worktreeRemovalFailed";
  } | {
    /**
     * A landing whose target -- the workspace it lands into
     * (WorkspaceLandingTarget.workspace) -- is finished: `parent` names that
     * target and the `finished` arm is set. A finish that de-parented its
     * children leaves such a landing standing on purpose, never moved to the
     * main branch. Nothing was recorded: the workspace is retargeted
     * (SetWorkspaceParent with a landing target) or the target reopened
     * first.
     *
     * @generated from field: agentrepl.v1.WorkspaceParentNotOpen parent_not_open = 25;
     */
    value: WorkspaceParentNotOpen;
    case: "parentNotOpen";
  } | { case: undefined; value?: undefined };
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceError.
 * Use `create(FinishWorkspaceErrorSchema)` to create a new message.
 */
export const FinishWorkspaceErrorSchema: GenMessage<FinishWorkspaceError> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 11);

/**
 * A delivered finish refused for the worktree's uncommitted changes.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceUncommittedChanges
 */
export type FinishWorkspaceUncommittedChanges = Message<"agentrepl.v1.FinishWorkspaceUncommittedChanges"> & {
  /**
   * The worktree holding them.
   *
   * @generated from field: string dir = 1;
   */
  dir: string;

  /**
   * Git's account of what is uncommitted, for a human and for logs; never
   * switched on.
   *
   * @generated from field: string detail = 2;
   */
  detail: string;
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceUncommittedChanges.
 * Use `create(FinishWorkspaceUncommittedChangesSchema)` to create a new message.
 */
export const FinishWorkspaceUncommittedChangesSchema: GenMessage<FinishWorkspaceUncommittedChanges> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 12);

/**
 * The worktree a finish would have removed could not be.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceWorktreeRemovalFailed
 */
export type FinishWorkspaceWorktreeRemovalFailed = Message<"agentrepl.v1.FinishWorkspaceWorktreeRemovalFailed"> & {
  /**
   * The worktree that is still on disk.
   *
   * @generated from field: string dir = 1;
   */
  dir: string;

  /**
   * Git's or the file system's own account of the failure, for a human and
   * for logs; never switched on.
   *
   * @generated from field: string detail = 2;
   */
  detail: string;
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceWorktreeRemovalFailed.
 * Use `create(FinishWorkspaceWorktreeRemovalFailedSchema)` to create a new message.
 */
export const FinishWorkspaceWorktreeRemovalFailedSchema: GenMessage<FinishWorkspaceWorktreeRemovalFailed> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 13);

/**
 * A finish whose placement differs from its one-shot's stored placement.
 *
 * @generated from message agentrepl.v1.FinishWorkspacePlacementConflictsWithStored
 */
export type FinishWorkspacePlacementConflictsWithStored = Message<"agentrepl.v1.FinishWorkspacePlacementConflictsWithStored"> & {
  /**
   * The placement stored at create, where the finish joins when it names
   * none.
   *
   * @generated from field: agentrepl.v1.MergeQueuePlacement stored = 1;
   */
  stored?: MergeQueuePlacement | undefined;

  /**
   * The placement the finish named.
   *
   * @generated from field: agentrepl.v1.MergeQueuePlacement requested = 2;
   */
  requested?: MergeQueuePlacement | undefined;
};

/**
 * Describes the message agentrepl.v1.FinishWorkspacePlacementConflictsWithStored.
 * Use `create(FinishWorkspacePlacementConflictsWithStoredSchema)` to create a new message.
 */
export const FinishWorkspacePlacementConflictsWithStoredSchema: GenMessage<FinishWorkspacePlacementConflictsWithStored> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 14);

/**
 * The id names no workspace the daemon holds.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceUnknownWorkspace
 */
export type FinishWorkspaceUnknownWorkspace = Message<"agentrepl.v1.FinishWorkspaceUnknownWorkspace"> & {
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceUnknownWorkspace.
 * Use `create(FinishWorkspaceUnknownWorkspaceSchema)` to create a new message.
 */
export const FinishWorkspaceUnknownWorkspaceSchema: GenMessage<FinishWorkspaceUnknownWorkspace> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 15);

/**
 * The request's ref disagrees with the registry.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceWorkspaceRefMismatch
 */
export type FinishWorkspaceWorkspaceRefMismatch = Message<"agentrepl.v1.FinishWorkspaceWorkspaceRefMismatch"> & {
  /**
   * The dir the registry holds for this id.
   *
   * @generated from field: string registry_dir = 1;
   */
  registryDir: string;
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceWorkspaceRefMismatch.
 * Use `create(FinishWorkspaceWorkspaceRefMismatchSchema)` to create a new message.
 */
export const FinishWorkspaceWorkspaceRefMismatchSchema: GenMessage<FinishWorkspaceWorkspaceRefMismatch> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 16);

/**
 * The workspace moved to a successor daemon.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceTransferringAway
 */
export type FinishWorkspaceTransferringAway = Message<"agentrepl.v1.FinishWorkspaceTransferringAway"> & {
  /**
   * The successor's `127.0.0.1:<port>`, so a lagging client dials it.
   *
   * @generated from field: string address = 1;
   */
  address: string;
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceTransferringAway.
 * Use `create(FinishWorkspaceTransferringAwaySchema)` to create a new message.
 */
export const FinishWorkspaceTransferringAwaySchema: GenMessage<FinishWorkspaceTransferringAway> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 17);

/**
 * The workspace is still being adopted. Empty: retry once adopted.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceNotYetAdopted
 */
export type FinishWorkspaceNotYetAdopted = Message<"agentrepl.v1.FinishWorkspaceNotYetAdopted"> & {
  /**
   * The `127.0.0.1:<port>` of the daemon that serves this workspace until the
   * joining daemon adopts it: the handover's incumbent. A client views and
   * acts on the workspace there in the meantime, and the incumbent's later
   * `transferred` push re-homes it. UNSET when no live daemon serves the
   * workspace (a takeover after the incumbent died), in which case the client
   * waits for the adoption.
   *
   * @generated from field: optional string address = 1;
   */
  address?: string | undefined;
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceNotYetAdopted.
 * Use `create(FinishWorkspaceNotYetAdoptedSchema)` to create a new message.
 */
export const FinishWorkspaceNotYetAdoptedSchema: GenMessage<FinishWorkspaceNotYetAdopted> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 18);

/**
 * No layout facts are recorded for the workspace. Empty.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceNoLayoutFacts
 */
export type FinishWorkspaceNoLayoutFacts = Message<"agentrepl.v1.FinishWorkspaceNoLayoutFacts"> & {
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceNoLayoutFacts.
 * Use `create(FinishWorkspaceNoLayoutFactsSchema)` to create a new message.
 */
export const FinishWorkspaceNoLayoutFactsSchema: GenMessage<FinishWorkspaceNoLayoutFacts> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 19);

/**
 * The workspace's session is deleted. Empty.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceSessionDeleted
 */
export type FinishWorkspaceSessionDeleted = Message<"agentrepl.v1.FinishWorkspaceSessionDeleted"> & {
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceSessionDeleted.
 * Use `create(FinishWorkspaceSessionDeletedSchema)` to create a new message.
 */
export const FinishWorkspaceSessionDeletedSchema: GenMessage<FinishWorkspaceSessionDeleted> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 20);

/**
 * A deploy of this workspace is already waiting in the queue. Empty.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceAlreadyQueued
 */
export type FinishWorkspaceAlreadyQueued = Message<"agentrepl.v1.FinishWorkspaceAlreadyQueued"> & {
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceAlreadyQueued.
 * Use `create(FinishWorkspaceAlreadyQueuedSchema)` to create a new message.
 */
export const FinishWorkspaceAlreadyQueuedSchema: GenMessage<FinishWorkspaceAlreadyQueued> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 21);

/**
 * A deploy of this workspace is already running. Empty.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceAlreadyDeploying
 */
export type FinishWorkspaceAlreadyDeploying = Message<"agentrepl.v1.FinishWorkspaceAlreadyDeploying"> & {
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceAlreadyDeploying.
 * Use `create(FinishWorkspaceAlreadyDeployingSchema)` to create a new message.
 */
export const FinishWorkspaceAlreadyDeployingSchema: GenMessage<FinishWorkspaceAlreadyDeploying> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 22);

/**
 * The requester may not finish this workspace. Empty: the request's own refs
 * are the identities involved.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceRequesterMayNotLand
 */
export type FinishWorkspaceRequesterMayNotLand = Message<"agentrepl.v1.FinishWorkspaceRequesterMayNotLand"> & {
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceRequesterMayNotLand.
 * Use `create(FinishWorkspaceRequesterMayNotLandSchema)` to create a new message.
 */
export const FinishWorkspaceRequesterMayNotLandSchema: GenMessage<FinishWorkspaceRequesterMayNotLand> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 23);

/**
 * The workspace's merge stands off its queue.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceMergeOffQueue
 */
export type FinishWorkspaceMergeOffQueue = Message<"agentrepl.v1.FinishWorkspaceMergeOffQueue"> & {
  /**
   * Why it left its queue.
   *
   * @generated from field: agentrepl.v1.MergeQueueStatusOffQueueCause cause = 1;
   */
  cause?: MergeQueueStatusOffQueueCause | undefined;
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceMergeOffQueue.
 * Use `create(FinishWorkspaceMergeOffQueueSchema)` to create a new message.
 */
export const FinishWorkspaceMergeOffQueueSchema: GenMessage<FinishWorkspaceMergeOffQueue> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 24);

/**
 * The worktree's HEAD is detached.
 *
 * @generated from message agentrepl.v1.FinishWorkspaceNoBranchCheckedOut
 */
export type FinishWorkspaceNoBranchCheckedOut = Message<"agentrepl.v1.FinishWorkspaceNoBranchCheckedOut"> & {
  /**
   * The worktree with the detached HEAD.
   *
   * @generated from field: string dir = 1;
   */
  dir: string;
};

/**
 * Describes the message agentrepl.v1.FinishWorkspaceNoBranchCheckedOut.
 * Use `create(FinishWorkspaceNoBranchCheckedOutSchema)` to create a new message.
 */
export const FinishWorkspaceNoBranchCheckedOutSchema: GenMessage<FinishWorkspaceNoBranchCheckedOut> = /*@__PURE__*/
  messageDesc(file_agentrepl_v1_endpoint_finish_workspace, 25);

