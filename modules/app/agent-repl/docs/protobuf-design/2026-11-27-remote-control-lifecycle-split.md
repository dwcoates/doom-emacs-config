# Remote-control lifecycle split: removing the parked bridge from shim.v1

The daemon's session lifecycle is split into an ordinary lifecycle and a remote-control lifecycle (owner ruling, 2026-11-27). A parked workspace is one with no shim, and a remote-control workspace needs a live shim for claude.ai to reach it, so a remote-control workspace never parks. The parked-bridge idea (a parked workspace holding a shim for its Remote Control bridge) is removed.

## Assumptions (autonomous mode)

- No new wire message is needed. The workspace's standing (live with remote control on, live with it off, parked) lives in the daemon's state file, which is not a protobuf surface; the existing remote-control mode request and the roster's parked flag are unchanged.
- The automatic compaction a remote-control session takes on a cache lapse reuses the existing resume-with-compaction path (shim.v1.StartSession's resume cold remediation), so no shim rpc is added.

## Landed changes

### Removed shim.v1.HoldParkedBridge

- WHAT: the rpc and its endpoint file (`endpoint_hold_parked_bridge.proto`: request, response, opened, refused and remote-prompt messages) are deleted; bindings regenerated for Go and TypeScript.
- WHY: the only caller held a parked conversation's bridge on an idle vendor process and answered a cold gate's pay for a remote prompt. With a remote-control workspace never parked and never gated, no caller remains.
- CONSEQUENCES: daemon `shimclient`, the fake shim, the TypeScript shim's `parked-bridge` engine and routes, and the daemon's `workspace/parkedbridge.go` lose their users in the same change; tests of them are deleted, not adapted.
