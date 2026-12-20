#!/usr/bin/env bash
# Hermetic tests for skills/agent-repl-metrics/run.sh: the metrics store is a
# curl stub answering canned bodies; nothing reaches a real store.

# shellcheck disable=SC2329
# SC2329: the tests are found and run by name (declare -F).

# Tests run only at background priority: re-exec once through bin/background.sh.
[[ -n ${AGENT_REPL_BACKGROUND_PRIORITY:-} ]] || exec "$(dirname "${BASH_SOURCE[0]}")/../../bin/background.sh" bash "${BASH_SOURCE[0]}" "$@"

set -euo pipefail

THIS_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
RUN="$THIS_DIR/run.sh"
TMP="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
trap 'rm -rf "$TMP"' EXIT

# shellcheck source=../../bin/lib-harness-report.sh
. "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)/../../bin/lib-harness-report.sh"

# new_case: a stub dir whose curl answers from $CASE/answers/<key>, the key
# being the request's path with / as _ (a POST query also by its query).
CASE=""
new_case() {
  CASE="$(mktemp -d "$TMP/case.XXXXXX")"
  mkdir -p "$CASE/bin" "$CASE/answers" "$CASE/root/targets"
  cat >"$CASE/bin/curl" <<'STUB'
#!/usr/bin/env bash
url=""; query=""
while [ $# -gt 0 ]; do
  case "$1" in
    --data-urlencode) case "$2" in query=*) query="${2#query=}" ;; esac; shift 2 ;;
    --max-time) shift 2 ;;
    -*) shift ;;
    *) url="$1"; shift ;;
  esac
done
printf '%s\t%s\n' "$url" "$query" >>"$CASE_DIR/requests"
path="${url#*://*/}"
key="$(printf '%s' "$path" | tr '/' '_')"
case "$query" in
  *agentrepl_process_cpu*) key="${key}_cpu" ;;
  *agentrepl_process_footprint*) key="${key}_mem" ;;
  *agentrepl_restart_seconds_count*) key="${key}_counts" ;;
  *agentrepl_restart_seconds_sum*) key="${key}_sums" ;;
  *"histogram_quantile(0.5,"*agentrepl_restart_seconds*) key="${key}_p50" ;;
  *"histogram_quantile(0.9,"*agentrepl_restart_seconds*) key="${key}_p90" ;;
  *"histogram_quantile(0.99,"*agentrepl_restart_seconds*) key="${key}_p99" ;;
  *"histogram_quantile(0.95,"*agentrepl_restart_seconds*) key="${key}_p95" ;;
  *agentrepl_vendor_context_tokens_total*) key="${key}_context" ;;
  *agentrepl_vendor_tokens_total*) key="${key}_tokens" ;;
  *"sum by (workspace, context)"*agentrepl_vendor_calls_total*) key="${key}_peaks" ;;
  *agentrepl_vendor_calls_total*) key="${key}_calls" ;;
  *count_over_time*agentrepl_test_run_seconds*) key="${key}_mergeruns" ;;
  *sum_over_time*agentrepl_test_run_seconds*) key="${key}_mergewall" ;;
  *sum_over_time*agentrepl_test_run_cpu_seconds*) key="${key}_mergecpu" ;;
  *agentrepl_keepalive_run_beats_count*) key="${key}_runs" ;;
  *agentrepl_keepalive_run_beats_sum*) key="${key}_beats" ;;
  *agentrepl_keepalive_run_tokens_total*) key="${key}_runtokens" ;;
esac
if [ -f "$CASE_DIR/answers/$key" ]; then cat "$CASE_DIR/answers/$key"; exit 0; fi
exit 7
STUB
  chmod +x "$CASE/bin/curl"
}

answer() { printf '%s' "$2" >"$CASE/answers/$1"; }

RC=0
OUT=""
run() {
  set +e
  OUT="$(env CASE_DIR="$CASE" PATH="$CASE/bin:/usr/bin:/bin" HOME="$CASE" AGENT_REPL_METRICS_URL=http://store.test:8428 \
    AGENT_REPL_METRICS_ROOT="$CASE/root" bash "$RUN" "$@" 2>&1)"
  RC=$?
  set -e
}

has() { grep -qF -- "$1" <<<"$OUT"; }

TARGETS_UP='{"status":"success","data":{"activeTargets":[{"labels":{"instance":"daemon"},"health":"up","lastScrape":"t","lastError":""}]}}'
TARGETS_DOWN='{"status":"success","data":{"activeTargets":[{"labels":{"instance":"daemon"},"health":"up","lastScrape":"t","lastError":""},{"labels":{"instance":"store"},"health":"down","lastScrape":"t","lastError":"refused"}]}}'
TARGETS_NONE='{"status":"success","data":{"activeTargets":[]}}'

# Two versions, the second slower: hourly p95 samples by version.
BY_VERSION='{"status":"success","data":{"result":[{"metric":{"version":"0.128.0"},"values":[[1760000000,"0.04"],[1760003600,"0.05"]]},{"metric":{"version":"0.129.0"},"values":[[1760007200,"0.3"],[1760010800,"NaN"]]}]}}'

test_status_reports_every_runtime_up() {
  new_case; answer health "OK"; answer api_v1_targets "$TARGETS_UP"
  run --status
  if [ "$RC" -eq 0 ] && has "daemon	up"; then pass "status lists the scraped runtimes, all up"; else fail "status up" "rc=$RC" "$OUT"; fi
}

test_status_names_a_runtime_down() {
  new_case; answer health "OK"; answer api_v1_targets "$TARGETS_DOWN"
  run --status
  if [ "$RC" -eq 3 ] && has "down: store"; then pass "status names a runtime that is down"; else fail "status down" "rc=$RC" "$OUT"; fi
}

test_status_says_when_nothing_is_scraped() {
  new_case; answer health "OK"; answer api_v1_targets "$TARGETS_NONE"
  run --status
  if [ "$RC" -eq 3 ] && has "scrapes no runtime"; then pass "status says when the store scrapes nothing"; else fail "status none" "rc=$RC" "$OUT"; fi
}

test_status_says_when_the_store_does_not_answer() {
  new_case
  run --status
  if [ "$RC" -eq 1 ] && has "does not answer" && has "bin/requirements.sh install"; then pass "status says the store does not answer, and how to set it up"; else fail "status absent" "rc=$RC" "$OUT"; fi
}

test_latency_by_version_lists_versions_oldest_first() {
  new_case; answer api_v1_query_range "$BY_VERSION"
  run --latency-by-version switch_repeat 2
  if [ "$RC" -eq 0 ] && grep -q $'^0.128.0\t.*\t0.05\t2$' <<<"$OUT" && grep -q $'^0.129.0\t.*\t0.3\t1$' <<<"$OUT" \
     && [ "$(grep -n '0.128.0' <<<"$OUT" | cut -d: -f1)" -lt "$(grep -n '0.129.0' <<<"$OUT" | cut -d: -f1)" ]; then
    pass "latency-by-version lists each version's p95, oldest first, skipping empty hours"
  else fail "latency by version" "rc=$RC" "$OUT"; fi
}

test_first_version_over_uses_the_vocabulary_threshold() {
  new_case; answer api_v1_query_range "$BY_VERSION"
  run --first-version-over switch_repeat
  if [ "$RC" -eq 0 ] && grep -q $'^0.129.0\t' <<<"$OUT" && ! has "0.128.0"; then
    pass "first-version-over names the first version past the latency's own threshold"
  else fail "first version over" "rc=$RC" "$OUT"; fi
}

test_first_version_over_says_when_none_went_over() {
  new_case; answer api_v1_query_range "$BY_VERSION"
  run --first-version-over switch_repeat 5
  if [ "$RC" -eq 1 ] && has "went over 5s" && has "0.128.0"; then pass "first-version-over says none went over, and prints the versions seen"; else fail "none over" "rc=$RC" "$OUT"; fi
}

test_first_version_over_refuses_an_unknown_latency() {
  new_case; answer api_v1_query_range "$BY_VERSION"
  run --first-version-over warp_drive
  if [ "$RC" -eq 2 ] && has "names no latency warp_drive"; then pass "first-version-over refuses a latency the vocabulary does not name"; else fail "unknown latency" "rc=$RC" "$OUT"; fi
}

# Two workspaces' spend: w1 read 1M from the cache and wrote 10k at the hour
# tier (100k + 20k = 120k weighted), w2 output 10k (50k weighted).
SPEND_TOKENS='{"status":"success","data":{"result":[
 {"metric":{"workspace":"w1","kind":"cache_read","model":"m"},"value":[1,"1000000"]},
 {"metric":{"workspace":"w1","kind":"cache_write_1h","model":"m"},"value":[1,"10000"]},
 {"metric":{"workspace":"w2","kind":"output","model":"m"},"value":[1,"10000"]}]}}'
SPEND_CALLS='{"status":"success","data":{"result":[{"metric":{"workspace":"w1"},"value":[1,"12"]},{"metric":{"workspace":"w2"},"value":[1,"3"]}]}}'
SPEND_PEAKS='{"status":"success","data":{"result":[{"metric":{"workspace":"w1","context":"300000"},"value":[1,"2"]},{"metric":{"workspace":"w1","context":"800000"},"value":[1,"1"]},{"metric":{"workspace":"w2","context":"+Inf"},"value":[1,"1"]}]}}'

test_spend_ranks_workspaces_by_their_weighted_spend() {
  new_case; answer api_v1_query_tokens "$SPEND_TOKENS"; answer api_v1_query_calls "$SPEND_CALLS"; answer api_v1_query_peaks "$SPEND_PEAKS"
  run --spend 1d workspace
  if [ "$RC" -eq 0 ] && grep -q $'^w1\t120k\t70.6%\t12\t1M\t800k$' <<<"$OUT" && grep -q $'^w2\t50k\t29.4%\t3\t10k\t>1M$' <<<"$OUT" \
     && [ "$(grep -n '^w1' <<<"$OUT" | cut -d: -f1)" -lt "$(grep -n '^w2' <<<"$OUT" | cut -d: -f1)" ]; then
    pass "spend ranks workspaces by weighted spend with share, calls, tokens and peak context"
  else fail "spend by workspace" "rc=$RC" "$OUT"; fi
}

test_spend_weighs_by_the_weights_file() {
  new_case; answer api_v1_query_tokens "$SPEND_TOKENS"
  run --spend 6h kind
  if [ "$RC" -eq 0 ] && grep -q $'^cache_read\t100k\t' <<<"$OUT" && grep -q $'^cache_write_1h\t20k\t' <<<"$OUT" && grep -q $'^output\t50k\t' <<<"$OUT"; then
    pass "spend weighs each kind by spend-weights.json"
  else fail "spend by kind" "rc=$RC" "$OUT"; fi
}

test_spend_narrows_its_series_by_the_selector() {
  new_case; answer api_v1_query_tokens "$SPEND_TOKENS"; answer api_v1_query_calls "$SPEND_CALLS"
  run --spend 1d cold_reason 'cache_outcome="cold_rewrite"'
  if [ "$RC" -eq 0 ] && grep -qF 'agentrepl_vendor_tokens_total{cache_outcome="cold_rewrite"}[1d]' "$CASE/requests" \
     && grep -qF 'agentrepl_vendor_calls_total{cache_outcome="cold_rewrite"}[1d]' "$CASE/requests"; then
    pass "spend narrows every series it reads by the selector"
  else fail "spend selector" "rc=$RC" "$OUT"; fi
}

test_spend_refuses_an_unknown_breakdown() {
  new_case
  run --spend 1d colour
  if [ "$RC" -eq 2 ] && has "cannot break spend down by colour"; then pass "spend refuses a breakdown it does not name"; else fail "spend by colour" "rc=$RC" "$OUT"; fi
}

test_spend_with_no_series_says_so() {
  new_case; answer api_v1_query_tokens '{"status":"success","data":{"result":[]}}'; answer api_v1_query_calls '{"status":"success","data":{"result":[]}}'
  run --spend 1d model
  if [ "$RC" -eq 1 ]; then pass "spend with no series exits 1"; else fail "spend empty" "rc=$RC" "$OUT"; fi
}

test_spend_over_weighs_each_step() {
  new_case; answer api_v1_query_range_tokens '{"status":"success","data":{"result":[{"metric":{"kind":"output","model":"m"},"values":[[1760000000,"10"],[1760003600,"20"]]},{"metric":{"kind":"cache_read","model":"m"},"values":[[1760000000,"1000"]]}]}}'
  run --spend-over 2 1h
  if [ "$RC" -eq 0 ] && grep -q $'\t150$' <<<"$OUT" && grep -q $'\t100$' <<<"$OUT"; then pass "spend-over weighs every step"; else fail "spend over" "rc=$RC" "$OUT"; fi
}

test_keepalive_runs_reads_each_end() {
  new_case
  answer api_v1_query_runs '{"status":"success","data":{"result":[{"metric":{"end":"run_cap"},"value":[1,"2"]},{"metric":{"end":"resumed"},"value":[1,"0"]}]}}'
  answer api_v1_query_beats '{"status":"success","data":{"result":[{"metric":{"end":"run_cap"},"value":[1,"38"]}]}}'
  answer api_v1_query_runtokens '{"status":"success","data":{"result":[{"metric":{"end":"run_cap","kind":"cache_read"},"value":[1,"5000000"]}]}}'
  run --keepalive-runs 1d
  if [ "$RC" -eq 0 ] && grep -q $'^run_cap\t2\t19\t500000$' <<<"$OUT" && ! has "resumed"; then pass "keepalive-runs reads each end's runs, mean length and weighted spend"; else fail "keepalive runs" "rc=$RC" "$OUT"; fi
}

test_a_refused_query_is_a_usage_error() {
  new_case; answer api_v1_query '{"status":"error","error":"parse error at char 3"}'
  run --query 'rate(('
  if [ "$RC" -eq 2 ] && has "refused the query: parse error at char 3"; then pass "a query the store refuses surfaces its error"; else fail "refused query" "rc=$RC" "$OUT"; fi
}

test_a_query_with_no_series_says_so() {
  new_case; answer api_v1_query '{"status":"success","data":{"result":[]}}'
  run --query 'agentrepl_build_info'
  if [ "$RC" -eq 1 ]; then pass "a query matching no series exits 1"; else fail "empty query" "rc=$RC" "$OUT"; fi
}

test_a_query_prints_labels_and_value() {
  new_case; answer api_v1_query '{"status":"success","data":{"result":[{"metric":{"program":"daemon","build":"ab"},"value":[1760000000,"1"]}]}}'
  run --query 'agentrepl_build_info'
  if [ "$RC" -eq 0 ] && has $'program=daemon,build=ab\t1'; then pass "a query prints each series' labels and value"; else fail "query" "rc=$RC" "$OUT"; fi
}

test_process_trend_joins_cpu_and_memory_by_day() {
  new_case
  answer api_v1_query_range_cpu '{"status":"success","data":{"result":[{"metric":{},"values":[[1760054400,"0.25"]]}]}}'
  answer api_v1_query_range_mem '{"status":"success","data":{"result":[{"metric":{},"values":[[1760054400,"734003200"]]}]}}'
  run --process-trend daemon 1
  if [ "$RC" -eq 0 ] && has $'2025-10-10\t0.25\t700'; then pass "process-trend prints each day's CPU cores and footprint in MB"; else fail "trend" "rc=$RC" "$OUT"; fi
}

test_catalog_lists_each_runtime_s_metrics() {
  new_case
  printf '[{"targets":["127.0.0.1:1"],"labels":{"instance":"daemon"}}]' >"$CASE/root/targets/daemon.json"
  answer metrics $'# HELP agentrepl_build_info Always 1.\n# TYPE agentrepl_build_info gauge\n# HELP go_goroutines n\nagentrepl_build_info 1\n'
  run --catalog
  if [ "$RC" -eq 0 ] && has "## daemon" && has $'agentrepl_build_info\tAlways 1.' && ! has "go_goroutines"; then
    pass "catalog lists each runtime's agentrepl metrics with their help"
  else fail "catalog" "rc=$RC" "$OUT"; fi
}

test_catalog_says_when_nothing_advertises() {
  new_case
  run --catalog
  if [ "$RC" -eq 1 ] && has "no runtime advertises"; then pass "catalog says when no runtime advertises a surface"; else fail "catalog empty" "rc=$RC" "$OUT"; fi
}

test_restarts_summarizes_each_restart_phase() {
  new_case
  answer api_v1_query_counts '{"status":"success","data":{"result":[{"metric":{"restart":"deploy","phase":"total","outcome":"ok"},"value":[1,"4"]},{"metric":{"restart":"deploy","phase":"total","outcome":"failed"},"value":[1,"1"]},{"metric":{"restart":"workspace_reconnect","phase":"web","cause":"successor","outcome":"ok"},"value":[1,"12.0001"]},{"metric":{"restart":"workspace_reconnect","phase":"web","cause":"cold","outcome":"ok"},"value":[1,"3"]}]}}'
  answer api_v1_query_sums '{"status":"success","data":{"result":[{"metric":{"restart":"deploy","phase":"total"},"value":[1,"120"]},{"metric":{"restart":"workspace_reconnect","phase":"web","cause":"cold"},"value":[1,"6"]}]}}'
  answer api_v1_query_p50 '{"status":"success","data":{"result":[{"metric":{"restart":"deploy","phase":"total"},"value":[1,"28.123"]},{"metric":{"restart":"workspace_reconnect","phase":"web","cause":"successor"},"value":[1,"NaN"]}]}}'
  answer api_v1_query_p90 '{"status":"success","data":{"result":[{"metric":{"restart":"deploy","phase":"total"},"value":[1,"40"]}]}}'
  answer api_v1_query_p99 '{"status":"success","data":{"result":[{"metric":{"restart":"deploy","phase":"total"},"value":[1,"52.5"]}]}}'
  run --restarts 7
  if [ "$RC" -eq 0 ] && has $'restart\tphase\tcause\tok' && has $'deploy\ttotal\t-\t4\t1\t30\t28.12\t40\t52.5' \
     && has $'workspace_reconnect\tweb\tsuccessor\t12\t0\t-\t-\t-\t-' && has $'workspace_reconnect\tweb\tcold\t3\t0\t2\t-\t-\t-'; then
    pass "restarts prints each restart phase's ok and failed counts, mean, p50, p90 and p99, by cause"
  else fail "restarts" "rc=$RC" "$OUT"; fi
}

test_restarts_omits_a_phase_with_nothing_in_the_window() {
  new_case
  answer api_v1_query_counts '{"status":"success","data":{"result":[{"metric":{"restart":"deploy","phase":"total","outcome":"ok"},"value":[1,"2"]},{"metric":{"restart":"session_start","phase":"slot_wait","cause":"relaunch","outcome":"ok"},"value":[1,"0"]},{"metric":{"restart":"session_start","phase":"slot_wait","cause":"relaunch","outcome":"failed"},"value":[1,"0"]}]}}'
  for k in sums p50 p90 p99; do answer "api_v1_query_$k" '{"status":"success","data":{"result":[]}}'; done
  run --restarts 30m
  if [ "$RC" -eq 0 ] && has $'deploy\ttotal\t-\t2\t0' && ! has 'relaunch'; then
    pass "restarts leaves out a phase that recorded nothing in the window"
  else fail "restarts empty phase" "rc=$RC" "$OUT"; fi
}

test_restarts_with_only_empty_phases_says_none_was_recorded() {
  new_case
  answer api_v1_query_counts '{"status":"success","data":{"result":[{"metric":{"restart":"shim_restart","phase":"run","cause":"build_stale","outcome":"ok"},"value":[1,"0"]}]}}'
  for k in sums p50 p90 p99; do answer "api_v1_query_$k" '{"status":"success","data":{"result":[]}}'; done
  run --restarts 30m
  if [ "$RC" -eq 1 ]; then pass "restarts exits 1 when every phase recorded nothing in the window"; else fail "restarts all empty" "rc=$RC" "$OUT"; fi
}

test_restarts_reads_a_window_of_days_or_a_duration() {
  for window in "7:7d" "30m:30m" "6h:6h" "2d:2d"; do
    new_case
    for k in counts sums p50 p90 p99; do answer "api_v1_query_$k" '{"status":"success","data":{"result":[]}}'; done
    run --restarts "${window%%:*}"
    if grep -qF "agentrepl_restart_seconds_count[${window##*:}]" "$CASE/requests"; then
      pass "restarts ${window%%:*} reads the last ${window##*:}"
    else fail "restarts window ${window%%:*}" "rc=$RC" "$OUT" "$(cat "$CASE/requests" 2>/dev/null)"; fi
  done
}

test_restarts_refuses_a_window_it_cannot_read() {
  for window in 0.5 30s 0m abc; do
    new_case
    run --restarts "$window"
    if [ "$RC" -eq 2 ] && has "whole days or a duration" && [ ! -s "$CASE/requests" ]; then
      pass "restarts refuses the window $window before querying"
    else fail "restarts bad window $window" "rc=$RC" "$OUT"; fi
  done
}

test_restarts_with_none_recorded_says_so() {
  new_case
  for k in counts sums p50 p90 p99; do answer "api_v1_query_$k" '{"status":"success","data":{"result":[]}}'; done
  run --restarts
  if [ "$RC" -eq 1 ]; then pass "restarts exits 1 when no restart was recorded"; else fail "restarts empty" "rc=$RC" "$OUT"; fi
}

test_restart_by_version_reads_the_phase_s_ok_series() {
  new_case; answer api_v1_query_range_p95 "$BY_VERSION"
  run --restart-by-version shim_restart run 2
  if [ "$RC" -eq 0 ] && grep -q $'^0.129.0\t.*\t0.3\t1$' <<<"$OUT" \
     && grep -qF 'agentrepl_restart_seconds_bucket{restart="shim_restart",phase="run",outcome="ok"}' "$CASE/requests"; then
    pass "restart-by-version lists each version's p95 of the phase's ok restarts"
  else fail "restart by version" "rc=$RC" "$OUT" "$(cat "$CASE/requests")"; fi
}

test_restart_by_version_needs_a_restart_and_a_phase() {
  new_case
  run --restart-by-version shim_restart
  if [ "$RC" -eq 2 ] && has "needs a restart and a phase"; then pass "restart-by-version refuses a missing phase"; else fail "restart by version usage" "rc=$RC" "$OUT"; fi
}

test_every_counter_query_counts_a_series_first_sample() {
  new_case
  answer api_v1_query_range "$BY_VERSION"
  answer api_v1_query_range_p95 "$BY_VERSION"
  answer api_v1_query_range_cpu '{"status":"success","data":{"result":[]}}'
  answer api_v1_query_range_mem '{"status":"success","data":{"result":[]}}'
  for k in counts sums p50 p90 p99; do answer "api_v1_query_$k" '{"status":"success","data":{"result":[]}}'; done
  run --latency-by-version switch_repeat 1
  run --restart-by-version deploy total 1
  run --restarts 1
  run --process-trend daemon 1
  if [ -s "$CASE/requests" ] && ! grep -qE '(^|[^_])(rate|increase)\(' "$CASE/requests" && grep -q 'increase_pure(' "$CASE/requests"; then
    pass "every counter query reads its counter with increase_pure, never rate or increase"
  else fail "counter functions" "$(cat "$CASE/requests")"; fi
}

test_a_version_is_joined_on_the_series_own_run() {
  new_case; answer api_v1_query_range "$BY_VERSION"
  run --latency-by-version switch_repeat 1
  if grep -qF 'on(run) group_left(version) agentrepl_deployed_version_info' "$CASE/requests"; then
    pass "a latency is joined to the version of its own process run"
  else fail "version join" "$(cat "$CASE/requests")"; fi
}

test_process_trend_sums_the_group_before_averaging_the_day() {
  new_case
  answer api_v1_query_range_cpu '{"status":"success","data":{"result":[]}}'
  answer api_v1_query_range_mem '{"status":"success","data":{"result":[]}}'
  run --process-trend daemon 1
  if grep -qF 'avg_over_time(sum(agentrepl_process_footprint_bytes{process="daemon"})[1d:5m])' "$CASE/requests" \
     && grep -qF 'avg_over_time((sum(increase_pure(agentrepl_process_cpu_seconds_total{process="daemon"}[5m])) / 300)[1d:5m])' "$CASE/requests"; then
    pass "process-trend sums the group at each instant before averaging the day"
  else fail "trend queries" "$(cat "$CASE/requests")"; fi
}

test_merge_cost_sums_each_entrys_runs_wall_and_cpu_most_cpu_first() {
  new_case
  answer api_v1_query_mergeruns '{"status":"success","data":{"result":[{"metric":{"merge":"L1","workspace":"ws-a"},"value":[1,"3"]},{"metric":{"merge":"L2","workspace":"ws-b"},"value":[1,"1"]}]}}'
  answer api_v1_query_mergewall '{"status":"success","data":{"result":[{"metric":{"merge":"L1","workspace":"ws-a"},"value":[1,"600.04"]},{"metric":{"merge":"L2","workspace":"ws-b"},"value":[1,"90"]}]}}'
  answer api_v1_query_mergecpu '{"status":"success","data":{"result":[{"metric":{"merge":"L1","workspace":"ws-a"},"value":[1,"1200.5"]},{"metric":{"merge":"L2","workspace":"ws-b"},"value":[1,"2000"]}]}}'
  run --merge-cost 7d
  if [ "$RC" -eq 0 ] && grep -q $'^L1\tws-a\t3\t600\t1200.5$' <<<"$OUT" && grep -q $'^L2\tws-b\t1\t90\t2000$' <<<"$OUT" \
     && [ "$(grep -n '^L2' <<<"$OUT" | cut -d: -f1)" -lt "$(grep -n '^L1' <<<"$OUT" | cut -d: -f1)" ]; then
    pass "merge-cost prints each entry's runs, wall and CPU, most CPU first"
  else fail "merge cost" "rc=$RC" "$OUT"; fi
}

test_merge_cost_reads_only_runs_a_merge_labeled() {
  new_case
  for k in mergeruns mergewall mergecpu; do answer "api_v1_query_$k" '{"status":"success","data":{"result":[]}}'; done
  run --merge-cost 1d
  if [ "$RC" -eq 1 ] && grep -qF 'agentrepl_test_run_seconds{merge!=""}[1d]' "$CASE/requests"; then
    pass "merge-cost selects only merge-labeled runs and exits 1 with none"
  else fail "merge cost none" "rc=$RC" "$OUT"; fi
}

test_merge_cost_refuses_a_bad_window() {
  new_case
  run --merge-cost soon
  if [ "$RC" -eq 2 ] && has "the window must be"; then pass "merge-cost refuses a window that is not a duration"; else fail "merge cost window" "rc=$RC" "$OUT"; fi
}

test_an_unknown_verb_prints_usage() {
  new_case
  run --teleport
  if [ "$RC" -eq 1 ] && has "usage:"; then pass "an unknown verb prints usage"; else fail "usage" "rc=$RC" "$OUT"; fi
}

for t in $(declare -F | awk '{print $3}' | grep '^test_'); do
  "$t"
done
harness_finish
