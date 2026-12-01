# The Resource Manager service (`resourcemanager.v1`)

Design record of the Resource Manager, the auxiliary service that holds
agent-repl's resource measures and sweeps outside the daemon. The plan it
carries out is `docs/investigations/2026-11-26-daemon-refactor-plan.md`,
section 5.1; the procedure is `/agent-repl-extract-service`; the contracts
are `AGENTS.md` ("Frontends connect only to the daemon; auxiliary services
sit behind it"), `proto/AGENTS.md` ("An auxiliary service's protos are its
own, and import no core package") and `services/AGENTS.md` ("An auxiliary
service is isolated from the daemon").

## 1. Inventory (2026-11-27)

What moved, and what it touched in the daemon before the move.

| Package | Importers in the daemon | Daemon packages it imported | Core protos in its closure |
| --- | --- | --- | --- |
| `procmetrics` | `cmd/agent-repld` (`run.go`, `graph.go`), `runtimemetrics`, `memorypopup`, `webfootprint`, `startingshim` (Linux) | `clock`, `dlog`, `restarttiming`, `streamslot` | none |
| `webfootprint` | `cmd/agent-repld` (`graph.go`), `stallbeat` | `procmetrics`, `clock`, `dlog` | none |
| `storagesweep` | `cmd/agent-repld` (`storagesweep.go`), `server` (`storage.go`) | `wsm`, `sessionlock`, `sweepguard`, `clock`, `dlog` | `conversation.v1`, `frontend.v1`, `workspace.v1`, `zettel.v1`, `testrun.v1`, `repoconfig.v1`, through `wsm` |
| `worktreereap` | `cmd/agent-repld` (`reaper.go`), `server` (`reap.go`), `workspace` (`open.go`, the preserved refs' prefix) | `wsm`, `gitclient`, `landedbranch`, `sweepguard`, `ids`, `clock`, `dlog` | the same, through `wsm` |

- Tables read: `workspaces` (id, repo_id, dir, name, branch, parent_branch,
  closed, created_at, last_activity_at, last_selected_at, merged_at,
  closure_at, closure_by) and `repositories` (id, dir, name, default_branch).
  Neither sweep writes a daemon table.
- Agent API verbs that reached them: `agentrepl.v1.AgentRepl.PruneStorage`
  and `agentrepl.v1.AgentRepl.ReapWorktrees`, and, inside the daemon, the
  rail's memory popups (`memorypopup`, through `runtimemetrics.Surface.Latest`)
  and the stall beat (`stallbeat`, through `webfootprint.Sampler.Latest`).
- The process collector's restart windows (`procmetrics.Windows`) were
  opened by the daemon's boot, its deploys' service restarts, its session
  starts and its reconnect waves, through `restarttiming.Windows`.
- Two facts only the daemon knows: its own pid (the collector's `Self`), and
  the pid of the Emacs whose `WatchDaemon` stream stands
  (`procmetrics.EmacsProcess`).
- The reaper's live sessions came from the daemon's fleet
  (`fleet.Workspaces`).
- Timeouts: the sweeps run on their own schedules
  (`worktreereap.DefaultStartDelay`/`DefaultEvery`,
  `storagesweep.DefaultStartDelay`/`DefaultEvery`/`DefaultBuildCacheEvery`)
  with their operator knobs; the agent API calls were bounded only by the
  caller.

## 2. The service's own API (`resourcemanager.v1.ResourceManager`)

The daemon is its only caller, over the unix socket a socket holder keeps
(`~/.cache/agent-repl/sock/resources.sock`).

- `Snapshot`: the latest process sample (each group's summed footprint, or
  the listing's failure) and the latest web-content reading. The memory
  popups and the stall beat read it; it is answered from memory.
- `PruneStorage`, `ReapWorktrees`: the sweeps run now, answered with their
  reports. Their messages respell `agentrepl.v1`'s field for field and enum
  for enum, with the same numbers.
- `OpenWindow`, `CloseWindow`: a restart window under an id the daemon
  mints. A repeated open opens one window; a close of a window already
  closed, past its bound or never opened is answered alike. The service
  forgets a window at its bound, which the collector has already closed
  unrecorded.

## 3. The host API the daemon serves (`resourcemanager.v1.ResourceManagerHost`)

- `HostProcesses`: the daemon's own pid and its standing Emacs, mounted on
  the daemon's Connect mux. The service reaches it at the address
  `daemon.addr` advertises, once per process sample, bounded by
  `resourcesrpc.HostBound`.
- No verb changes daemon state, so no request carries an idempotency id.

## 4. The public verbs the daemon passes through

- `agentrepl.v1.AgentRepl.PruneStorage` and
  `agentrepl.v1.AgentRepl.ReapWorktrees`: `internal/server` translates each
  request and answer one to one (`storage.go`, `reap.go`), with a unit test
  per translation and a test holding every enum's names equal at every
  number in both packages. A service the call cannot reach is answered as
  `Unavailable`, recorded by `resourcesclient`; an answer the contract does
  not draw (no result arm, an error with no cause) is refused as `Internal`
  and recorded.
- The memory popups and the stall beat read `Snapshot` through
  `resourcesclient.Processes` and `resourcesclient.Web`, which keep their
  `Latest()` shapes. A service the daemon cannot reach is, for the popups, a
  failed measurement (`memorypopup.ErrMeasurementFailed`), and for the stall
  beat no footprint beside the pages it names.
- Restart windows: `runtimemetrics.Surface.SetWindows` names the client, so
  every caller of `restarttiming.Windows` is unchanged. `OpenWindow` never
  blocks: the open and the close each go out on a goroutine of their own,
  the close waiting for its open, and a failed call is recorded.

## 5. What moved, and how its core protos left

- `wsm` left both sweeps' closures through `internal/wsrecord`, which spells
  again the few fields of `wsm.Workspace` and `wsm.Repository` the sweeps
  judge by (with `Stamps` and `LastTouched`), and reads them read-only. A test
  in `wsrecord` opens a database `wsm` migrated and wrote, and reads it back
  equal, so a column `wsm` renames or drops fails there.
- `workspace.WorktreeParent` left the reaper's closure through
  `internal/worktreedir`, the placement rule both programs read; `workspace`
  keeps its names as that package's.
- The duration knobs' one parse became `internal/durationknob`, shared by
  both commands.
- `procmetrics.EmacsProcess` stayed in the daemon, in `runtimemetrics`: the
  daemon's `WatchDaemon` stream still attaches it, and the host verb reads it.
- The reaper's live sessions are the host's running shims, read from each
  node process's argv (`procmetrics.LiveShims`, the same test the collector
  groups a shim by), so a shim a previous daemon left running counts like any
  other. A process table that cannot be read ends the sweep at ERROR before
  git is touched (`worktreereap.Deps.LiveSessions` answers an error).
- The service classifies itself and every tool it runs (the reaper's git) as
  the `resources` group (`restarttiming.ProcessResources`).

`go list -deps ./cmd/agent-repl-resources | grep proto/` names only
`agentrepl/proto/resourcemanager/v1` and its connect package.

## 6. What the service owns at boot, and how it recovers

- It owns no table and no file of record: its state is its samples, its
  counters and its open windows, all in memory. Its boot is its recovery: it
  starts sampling at once, and the sweeps keep their own cross-process locks
  (`storage-sweep.lock`, `worktree-reap.lock`, in the kernel-lock directory)
  and their own schedules, which start over at every start as they did in
  the daemon.
- A daemon restart or a handover is followed at the next sample, since the
  host verb is asked each sample and the service never holds a pid the daemon
  did not answer for it. The host's reachability is recorded once per change.
- A service restart loses the windows open at that instant (recorded by the
  daemon's client when their close fails) and starts its counters afresh, as
  a daemon restart did before.

## 7. Behavior that changed with the move

- The storage sweep's logs rule now runs in another process than the daemon
  that writes those logs. A workspace log family the daemon still holds open
  is kept as held (`storagesweep.KeepHeldLogs`), where the daemon used to
  release its own descriptors first; the family goes at the first sweep after
  the daemon lets it go (its next restart).
- The process and host series come from the `resources` program
  (`metrics.ProgramResources`) instead of the daemon's. Their names and
  labels are unchanged.

## 8. The deploy component and footer arm (2026-11-27)

- What changed: `agentrepl.v1.DeployComponent` gains
  `DEPLOY_COMPONENT_RESOURCES = 15`, and
  `frontend.v1.FooterStatusActivityUpdateComponent` gains the `resources`
  arm (`FooterStatusActivityUpdateComponentResources`, 14), exactly as the
  persistent-wifi service's component and arm were added. The Watcher, Login,
  chess board and news digest services, which landed first, hold deploy
  components 11 to 14 and footer arms 10 to 13.
- Why: the deploy builds, installs, judges and restarts the Resource Manager
  as a held standalone service (`deploy.Resources`), so its outcome is a
  deploy component like every other service's, and the footer's update line
  names it when it acts on it. Neither arm says anything about the service's
  own API; both are the core vocabulary that names a deployable part.
- Consequences: the elisp deploy decoder's vocabulary
  (`agent-repl-wire-deploy-components`, `lisp/wire-verbs.el`) names the new
  value, as its pinned-vocabulary test requires; the webapp renders the arm
  by its name with no code of its own; the daemon's `deploy.Component.Arm`
  and the footer resolver's `updateComponent` each gained their case.
- Accepted: a deploy that holds back a Resource Manager restart names it on
  the line as "resources", the arm name the client renders.
