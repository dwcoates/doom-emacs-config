# The Login service (`login.v1`)

Record of the extraction of the vendor's login terminal from the daemon into
the Login service, plan section 5.3 of
`docs/investigations/2026-11-26-daemon-refactor-plan.md`. The procedure is
`/agent-repl-extract-service`; the contracts are the repository `AGENTS.md`
("Frontends connect only to the daemon; auxiliary services sit behind it"),
`proto/AGENTS.md` ("An auxiliary service's protos are its own, and import no
core package") and `services/AGENTS.md` ("An auxiliary service is isolated from
the daemon").

## 1. Inventory (2026-11-27)

- What moved: `daemon/internal/login` (the pty manager, its sessions and
  viewers), now `daemon/internal/loginpty`, run by `daemon/cmd/agent-repl-login`.
- Importers before the move: `internal/server` (the four verbs),
  `cmd/agent-repld/graph.go` (the wiring). Its collaborators were injected:
  `ConfigDirFunc` (the daemon's account resolver) and `Observer` (the daemon's
  `agentreplsession.LoginWatch`).
- Core protos in its closure: none (`go list -deps ./internal/login`).
- Database tables read or written: none. The service holds no state of its own.
- Verbs: `OpenLogin`, `SendLoginInput`, `CloseLogin` (unary) and
  `WatchLoginTerminal` (server stream).
- Timeouts: none of its own; its bounds are the stream's cancellation.

## 2. What the service owns and what the daemon keeps

- The service is keyed by account root (`config_dir`) alone. It never sees a
  workspace.
- The daemon keeps the routing from a workspace to its account root
  (`daemon/internal/loginroute`, over the account resolver) and the translation
  of each core message one to one into `login.v1`. It holds no login logic.
- `login.v1` (`proto/src/login/v1/`) imports no core package and no other
  service's package.

## 3. The service's API (`service Login`)

| rpc | request | answer |
| --- | --- | --- |
| `Open` | `config_dir` | `success`, or `spawn_failed{detail}` (the pty did not start, or the vendor guard refused the spawn) |
| `SendInput` | `config_dir`, one of `keystrokes{data}` or `resize{rows, cols}` | `success`, or `no_login_open` |
| `Close` | `config_dir` | `success` (an absent flow is success), or `failed{detail}` |
| `Watch` (server stream) | `config_dir` | `bytes{data}` frames after the scrollback, then `closed` as the last frame; `no_login_open` as the only frame for a root with no flow |
| `WatchFlows` (server stream) | none | the standing (`FlowsStanding.open_config_dirs`) first, then `opened` and `ended` events |

- A request naming no `config_dir`, or a `SendInput` carrying neither input, is
  refused as `InvalidArgument` and recorded at ERROR: the daemon resolves the
  root before it calls, so an empty one is a defect of the caller.
- The daemon's refusals stay the daemon's: `unknown_workspace`,
  `workspace_ref_mismatch`, `transferring_away` and `not_yet_adopted` are
  answered before any call is made.
- A service that cannot be reached answers the daemon's `OpenLogin` as
  `spawn_failed` (its detail naming the failure) and the other verbs as errors,
  recorded once at ERROR by `loginrpc.Client`. No fallback stands in for it.

## 4. There is no host service: the daemon follows the flows

The daemon needs to know when an account root's login flow opens and ends,
because it reads the root's login record at both
(`agentreplsession.LoginWatch`), which is how a login made through agent-repl is
known to have completed without anything parsing the TUI. The first design had
the service call a `LoginHost` service on the daemon, which needs a retry
timer, an event id the daemon stores in a transaction, and a journal so a
service that died tells its flows' endings on its next boot.

`WatchFlows` replaces all of that structurally. It is a stream scoped to the
daemon's connection, and it begins with the roots whose flow is open now.

- The daemon (`loginrpc.Client.FollowFlows`) reconciles each standing with the
  roots it knows open: an unknown open root is an opening, a known root now
  absent is an ending.
- A flow that began or ended while no connection was held is told on the next
  connection. No event is lost, so no id and no journal exist.
- A service restart ends every pty with the service, so the next service's
  standing is empty, and the daemon tells the ending of every flow it knew. That
  is the service's boot recovery: the ordinary start is the recovery, and
  `loginrpc.TestFollowFlowsAfterAServiceRestartTellsTheEndingOfEveryFlowItLost`
  seeds it.
- The socket is held by a socket holder (`socket-holder-login`), so the daemon's
  connect queues while the service restarts. A connection that served and ends
  is reopened at once; one that never served ends the follow with an error.

Within a service run, the opening is delivered before the ending
(`loginrpc.Flows` queues each event for each watcher under the lock the manager
calls it under), and the standing and the watcher's registration happen under
one lock, so no event falls between them.

## 5. What changes for users

- A daemon restart or deploy no longer ends a login in progress: the pty lives
  in the service, and the viewer attaches again (the scrollback replays).
- The service closes every login pty when it stops (a deploy that restarts the
  service ends a login in progress, as a daemon restart did).
- The daemon no longer closes the ptys at its shutdown: it holds none.

## 6. Wiring

- Service entry and socket holder: `daemon/requirements.json`
  (`service-login`, `socket-holder-login`, `com.agentrepl.login`). `PATH` is
  passed through (`env_passthrough`) so `claude` is found.
- Build: `bin/build-frontend.sh login`, the daemon module's command
  `./cmd/agent-repl-login`.
- Deploy stamp: `agent-repl-login` in `bin/lib-deploy-stamp.sh`, its own
  package closure.
- Readiness: `agent-repl-login` in `bin/readiness-report.sh`.
- Deploy: a standalone service (`deploy.Login`, `deploy.ComponentLogin`,
  `DEPLOY_COMPONENT_LOGIN`, footer `login` arm), restarted when stale and
  installed from its requirements entry when missing.
- Logs: its run log is `login.run.log` under the state root's logs, through
  `dlog`; the daemon's records of a call that failed are `login.rpc.client.*`.
- Metrics: program `login`, `agentrepl_login_flows_open`.
- The daemon's flag is `--login-socket` (`$AGENT_REPL_LOGIN_SOCKET`), default
  `~/.cache/agent-repl/sock/login.sock`.
- The service's vendor binary is `--vendor-bin`, then `$AGENT_REPL_CLAUDE_BIN`,
  then `claude`; the vendor guard (`AGENT_REPL_FORBID_VENDOR_CALLS`) refuses
  only the default.

## 7. Isolation check

```text
$ go list -deps ./cmd/agent-repl-login | grep proto/
agentrepl/proto/login/v1
agentrepl/proto/login/v1/loginv1connect
```
