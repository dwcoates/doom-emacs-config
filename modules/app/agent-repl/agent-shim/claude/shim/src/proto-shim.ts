/**
 * shim.v1 — the service THIS process serves to the daemon. Re-exported as one
 * namespace by `src/proto.ts`; never import a generated file directly.
 *
 * `endpoint_get_session_context_usage_pb.ts` and
 * `endpoint_get_session_diagnostics_pb.ts` are deliberately absent: the two
 * pull verbs were retired (diagnostics and context usage ride WatchSession as
 * SessionUpdate arms) and `service.proto` no longer names them, so the
 * generated files are leftovers of a previous generation, not contract.
 */
export * from "../../../../proto/gen/ts/shim/v1/service_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_detach_foreground_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_fork_session_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_get_fork_point_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/fork_point_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_get_workflow_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_hibernate_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_send_keepalive_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_retry_vendor_error_now_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_network_changed_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/detached_session_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_describe_carry_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_detach_session_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_kill_session_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_kill_turn_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_read_transcripts_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_resolve_peer_delivery_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_resolve_vendor_task_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_revise_response_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_roll_back_session_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_set_session_auto_compaction_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_set_session_effort_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_set_session_model_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_set_session_permission_mode_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_set_session_remote_control_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_start_session_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_start_turn_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_stop_bash_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_stop_workflow_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_summarize_conversation_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_update_agent_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_watch_agent_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_watch_bash_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_watch_session_pb.js";
export * from "../../../../proto/gen/ts/shim/v1/endpoint_watch_workflow_pb.js";
