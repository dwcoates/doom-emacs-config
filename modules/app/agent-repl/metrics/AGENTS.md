# metrics/

The always-on metrics store: VictoriaMetrics, run by the platform's service
manager (the `service-victoriametrics` entry of `metrics/requirements.json`,
rendered per `services/AGENTS.md`), scraping the daemon, the
store and the sidecar every 15 seconds and keeping 30 days. The plan is
`docs/PLAN-runtime-metrics.md`; the calls made building it are
`docs/METRICS-JUDGEMENT-CALLS.md`. How to query it, add a metric, and when to
offer one: the `agent-repl-metrics` skill (`skills/agent-repl-metrics/`).

Its program is Homebrew's `victoria-metrics` on macOS and, on Linux, the
publisher's release pinned by sha256 in `metrics/requirements.json`
(`install.release`), installed into `~/.local/bin`. A new version is a new pin
for both machines, in one change.

- `scrape.yml` is the scrape config, copied by `bin/requirements.sh` into
  `~/.cache/agent-repl/metrics/scrape.yml`. Its only targets are the files
  each runtime advertises under `~/.cache/agent-repl/metrics/targets/`
  (`agentrepl/logging/metrics`): no runtime has a fixed port.
- `store.json` names the store's import endpoint and the scrape job, copied
  beside `scrape.yml`. Every runtime pushes its final values there when its
  surface closes, so what it recorded after its last scrape is kept (an
  outgoing daemon's handover transfers, judgement call 13). Its port and job
  must match the service entry's `-httpListenAddr` and `scrape.yml`'s `job_name`;
  `daemon/reposcans` fails when they drift.
- `requirements.json` installs VictoriaMetrics (Homebrew) and the service.
- The store answers PromQL on `127.0.0.1:8428`. No test starts it: tests read
  a runtime's `/metrics` directly.

## Where each series comes from

- The test runner (`testrun/internal/testtimes`), pushed through
  `storeimport` when a merge queue gate's run ends:
  `agentrepl_test_seconds{suite, test, outcome, trigger}` and
  `agentrepl_test_suite_seconds{suite, outcome, trigger}`, and every unit's
  `agentrepl_test_unit_{wall_seconds,cpu_seconds,max_rss_bytes,block_reads,block_writes}{suite, unit, outcome, trigger}`.
  Only a gate pushes:
  the daemon names the root and trigger in the gate's environment, and the
  runner removes both before any unit starts.

- Every Go runtime (`agentrepl/logging/metrics`): the Go runtime collector
  and `agentrepl_build_info{program, build}`.
- The daemon only: `agentrepl_deployed_version_info{version}`
  (`daemon/internal/runtimemetrics`).
- The Resource Manager only (program `resources`,
  `daemon/cmd/agent-repl-resources`): `agentrepl_process_*{process, workspace}`,
  `agentrepl_host_*` and the restart windows' series
  (`daemon/internal/procmetrics`), read from the kernel at scrape time.
