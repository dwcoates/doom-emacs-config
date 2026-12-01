---
name: agent-repl-extract-service
description: 'Load BEFORE moving any part of the agent-repl daemon into an auxiliary service of its own, before choosing which daemon code to extract, and before designing a service''s protos, its database access or its calls back into the daemon. Holds why services are extracted, which code qualifies, the procedure, and points at the codebase contracts every service keeps.'
---

# Extract a service from the daemon (agent-repl)

## Why services are extracted

- The daemon is the program that changes, builds and deploys often. An auxiliary service is meant to rebuild and redeploy rarely, because its API and its code rarely change.
- Each extraction makes the daemon smaller, so daemon builds, deploys and test runs get faster, and a deploy restarts less.
- A service keeps running across a daemon restart or deploy (the persistent-wifi failover keeps working while the daemon redeploys), and a fault in the service's code never takes the daemon down.
- The end goal is hot reloads that are fast and that the user does not notice, and test runs that cover only the code that changed.
- So everything below serves one property: a change to the daemon, to a frontend, or to a core proto never makes a service rebuild, retest or redeploy.

## Which code qualifies

- It talks to the rest of the daemon very little: few importers, few daemon imports, no database transaction shared with daemon code.
- Its code and its API rarely change.
- Its work does not depend on shims or agent turns. The merge queue is the counterexample: its merge workspaces and fix rounds are agent turns, so it stays in the daemon as an in-process module with a small API.
- Measure, never guess:
  - Rank packages by importers and imports with `go list` over `modules/app/agent-repl/daemon`.
  - Read each candidate's package doc.
  - List the tables it reads and writes.
  - `go list -deps ./internal/<pkg> | grep proto/` shows which proto packages a candidate already pulls in, which is the work the extraction must undo.
- Group related mechanisms into one service rather than one service each:
  - One Resource Manager for the process collectors, the storage sweep and the worktree reaper.
  - One Watcher for every watcher of an outside system (Slack threads, pull requests, the Slack emoji initiator).

## The contracts every service keeps

Each is stated in an AGENTS.md. This skill names them and points there.

- Frontends (Emacs, the webapp, the launcher) connect only to the daemon, never to a service: `modules/app/agent-repl/AGENTS.md`, section "Frontends connect only to the daemon; auxiliary services sit behind it".
- Each service has its own isolated proto package, which holds both directions, and never imports a core package: `modules/app/agent-repl/proto/AGENTS.md`, section "An auxiliary service's protos are its own, and import no core package".
- A service's Go dependency closure, its database access, its calls into the daemon, its socket and its recovery: `modules/app/agent-repl/services/AGENTS.md`, section "An auxiliary service is isolated from the daemon".
- Passthrough: for a feature a service owns, the daemon holds no business logic. It exposes the public API in the core protos, translates each message one to one into the service's own respelled messages, and forwards it. The mirrored messages are intentional and are never consolidation candidates for the DRY rule.

## The procedure

1. Inventory: the packages that move, their importers, their daemon imports, the tables they read and write, the API verbs that reach them, and their timeouts.
2. Write the design in `modules/app/agent-repl/docs/protobuf-design/<service>.md`: the service's own API, the host API the daemon serves to it, the public verbs the daemon passes through, the tables it reads or owns, and how it recovers at boot.
3. Land the protos through `/create-or-update-protobufs`, in the service's own package.
4. Move the code into `daemon/cmd/agent-repl-<service>` and its own internal packages. Remove every core proto import from the moved code, rewriting it against the service's own messages. The daemon keeps only the passthrough and its translation.
5. Wire the service the way the persistent-wifi service is wired:
   - its entry under `modules/app/agent-repl/services/`
   - its install requirement in `requirements.json` (through `/agent-repl-install`'s rule that the manifests change with what a machine needs)
   - its own deploy stamp in `bin/lib-deploy-stamp.sh`
   - its build in `bin/build-frontend.sh`
   - the readiness report
   - its logs through the daemon's logging helper
   - its metrics
6. Test: a unit test per translation in the daemon, the service's boot recovery seeded from its own state, and the isolation check passing for the service's closure.
7. Land through `/agent-repl-merge-queue`, and record anything the first deploy needed in `docs/DEPLOY-MEDIATOR-NOTES.md`.
8. Update the daemon refactor plan, `modules/app/agent-repl/docs/investigations/2026-11-26-daemon-refactor-plan.md`, to say the service landed.

## Worked example

- The persistent-wifi service is the example of the wiring in step 5:
  - `daemon/cmd/agent-repl-wifi`
  - `daemon/internal/persistentwifi`
  - `daemon/internal/wifirpc`
  - the record in `docs/protobuf-design/persistent-wifi.md` section 15
  - `daemon/AGENTS.md` section "Persistent wifi is its own service"
- Its closure still imports `agentrepl.v1` through `internal/persistentwifi` and `internal/wifirpc`, which breaks the proto contract. That is being fixed, so copy its wiring and not that import.
- The chess board service is the example whose closure is clean (it imports only its own `chessboard.v1`), and the example of a service with a change watch: `daemon/cmd/agent-repl-chessboard`, `daemon/internal/chessboard`, the daemon's passthrough `daemon/internal/chessboardrpc`, and the record `docs/protobuf-design/chessboard.md`. What every service's command shares is `daemon/internal/servicemain` (listener, build report, metrics logging) and `daemon/internal/h2cserver` (the Connect server over h2c with its drain); a harness starts each over a socket it hands over through `startServiceOnSocket` (`daemon/integration/harness/serviceonsocket.go`).
