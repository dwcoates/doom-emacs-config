#!/usr/bin/env bash
# Hermetic tests for bin/profile-agent-repl.sh and bin/profile-report.go.

# Tests run only at background priority: re-exec once through bin/background.sh.
[[ -n ${AGENT_REPL_BACKGROUND_PRIORITY:-} ]] || exec "$(dirname "${BASH_SOURCE[0]}")/background.sh" bash "${BASH_SOURCE[0]}" "$@"

set -euo pipefail

THIS_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
SCRIPT="$THIS_DIR/profile-agent-repl.sh"
TMP="$(mktemp -d "${TMPDIR:-/tmp}/tmp.XXXXXXXXXX")"
TMP="$(cd "$TMP" && pwd -P)"
SAMPLERS=()
cleanup() {
    local pid
    for pid in "${SAMPLERS[@]}"; do kill "$pid" 2>/dev/null || true; done
    rm -rf "$TMP"
}
trap cleanup EXIT
# shellcheck source=lib-harness-report.sh
. "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)/lib-harness-report.sh"

# --- stubs: ps answers from a table, kill -WINCH is recorded, emacsclient answers
STUBS="$TMP/stubs"
mkdir -p "$STUBS"
cat >"$STUBS/ps" <<'EOF'
#!/usr/bin/env bash
# ps -o comm= -p PID answers from $STUB_PS_TABLE ("PID COMM" lines);
# ps -A ... answers $STUB_PS_ALL.
if [ "$1" = "-A" ]; then cat "$STUB_PS_ALL"; exit 0; fi
pid="${@: -1}"
awk -v p="$pid" '$1 == p { print $2; found = 1 } END { exit !found }' "$STUB_PS_TABLE"
EOF
cat >"$STUBS/kill" <<'EOF'
#!/usr/bin/env bash
if [ "$1" = "-WINCH" ]; then printf 'WINCH %s\n' "$2" >>"$STUB_LOG"; exit 0; fi
exec /bin/kill "$@"
EOF
cat >"$STUBS/emacsclient" <<'EOF'
#!/usr/bin/env bash
printf 'emacsclient %s\n' "$*" >>"$STUB_LOG"
case "$*" in
    *"(emacs-pid)"*) printf '%s\n' "${STUB_EMACS_PID:-606}" ;;
    *) printf '"%s"\n' "${STUB_EMACS_ANSWER:-started}" ;;
esac
EOF
# sample PID SECONDS INTERVAL -mayDie -file FILE: records its arguments and,
# like macOS sample, writes its report when interrupted.  Perl, not bash: the
# collector starts it in the background of a non-interactive shell, which
# hands it SIGINT ignored, and a bash script cannot trap a signal it inherited
# ignored, while a program (macOS sample included) installs its own handler.
cat >"$STUBS/sample" <<'EOF'
#!/usr/bin/perl
open(my $log, '>>', $ENV{STUB_LOG}) or die; print $log "sample @ARGV\n"; close($log);
my ($file) = map { $ARGV[$_ + 1] } grep { $ARGV[$_] eq '-file' } 0 .. $#ARGV;
$SIG{INT} = sub {
    open(my $out, '>', $file) or die;
    print $out "Sort by top of stack, same collapsed (when >= 5):\n        process_mark_stack  (in Emacs)        7\n";
    close($out);
    exit 0;
};
sleep 3600 while 1;
EOF
chmod +x "$STUBS"/*

# fresh_world -- a profiles root with three markers: a live daemon, a gone
# store and a pid that is some other program.
fresh_world() {
    W="$TMP/$1"
    mkdir -p "$W/root/armed"
    : >"$W/root/armed/daemon-101"
    : >"$W/root/armed/store-202"
    : >"$W/root/armed/sidecar-303"
    printf '101 /x/agent-repld\n303 /bin/zsh\n' >"$W/ps-table"
    # pid, rss, cpu time, args: the columns the sampler asks ps for.
    printf '  101  51200     0:01.50 /Users/someone/.config/doom/modules/app/agent-repl/daemon/bin/agent-repld --serve\n  404  20480     1:02.00 node /x/dist/main.js --listen /s.sock\n  505  10240     0:00.10 /bin/zsh -zsh\n  606  40960     3:00.00 /Applications/Zettel Emacs.app/Contents/MacOS/Emacs\n  707  81920     4:00.00 /System/Library/Frameworks/WebKit.framework/Versions/A/XPCServices/com.apple.WebKit.WebContent.xpc/Contents/MacOS/com.apple.WebKit.WebContent\n' >"$W/ps-all"
    : >"$W/log"
}

collector() {
    env PATH="$STUBS:$PATH" AGENT_REPL_PROFILE_ROOT="$W/root" STUB_PS_TABLE="$W/ps-table" \
        STUB_PS_ALL="$W/ps-all" STUB_LOG="$W/log" bash "$SCRIPT" "$@"
}

remember_sampler() {
    local f
    for f in "$W"/root/*/sampler.pid "$W"/root/*/emacs-sample.pid; do
        [ -e "$f" ] && SAMPLERS+=("$(cat "$f")")
    done
}

# --- start ---------------------------------------------------------------------
fresh_world start
set +e
out="$(collector start --interval 1 2>&1)"
rc=$?
set -e
remember_sampler
session="$(cat "$W/root/active" 2>/dev/null || true)"
if [ "$rc" -eq 0 ] && [ -n "$session" ] && [ -f "$W/root/$session/meta.json" ] && grep -q '"interval_s":1' "$W/root/$session/meta.json"; then
    pass "start opens a session: active names it and its directory holds its meta"
else
    fail "start opens a session: active names it and its directory holds its meta" "rc=$rc out=$out"
fi
if grep -qx 'WINCH 101' "$W/log" && ! grep -q 'WINCH 202\|WINCH 303' "$W/log"; then
    pass "start signals exactly the live runtime whose process matches its marker"
else
    fail "start signals exactly the live runtime whose process matches its marker" "$(cat "$W/log")"
fi
if [ ! -e "$W/root/armed/store-202" ]; then
    pass "start removes the marker of a process that is gone"
else
    fail "start removes the marker of a process that is gone"
fi
if [ ! -e "$W/root/armed/sidecar-303" ] &&
    grep -q 'removed sidecar-303: the process is gone; pid 303 is now zsh' "$W/root/$session/control.log"; then
    pass "start removes a marker whose pid is now another program, and says so"
else
    fail "start removes a marker whose pid is now another program, and says so" "$(cat "$W/root/$session/control.log")"
fi
if grep -q 'agent-repl-profiling-reconcile' "$W/log" && grep -q '^emacs: "started"' "$W/root/$session/control.log"; then
    pass "start asks Emacs to reconcile and records its answer"
else
    fail "start asks Emacs to reconcile and records its answer" "$(cat "$W/log")"
fi
if grep -qx "sample 606 1800 1 -mayDie -file $W/root/$session/emacs-606.cpu.sample" "$W/log" &&
    grep -q '^emacs: sampling the CPU of pid 606$' "$W/root/$session/control.log"; then
    pass "start samples Emacs's CPU from outside, for the contract's window, into the session"
else
    fail "start samples Emacs's CPU from outside, for the contract's window, into the session" "$(cat "$W/log")"
fi
# A poll, because a file's first bytes announce nothing to a shell, but one
# that ends at the sampler's death rather than waiting out its bound.
for _ in $(seq 1 100); do
    [ -s "$W/root/$session/samples.jsonl" ] && break
    if [ -s "$W/root/$session/sampler.pid" ] && ! kill -0 "$(cat "$W/root/$session/sampler.pid")" 2>/dev/null; then
        break
    fi
    sleep 0.05
done
if grep -q '"pid":606,"cpu_s":180.00,"rss_kb":40960,"name":"emacs"' "$W/root/$session/samples.jsonl" &&
    grep -q '"pid":707,"cpu_s":240.00,"rss_kb":81920,"name":"webkit:WebContent"' "$W/root/$session/samples.jsonl"; then
    pass "the sampler records Emacs and the WebKit processes by their executable, not ps's cut-down comm"
else
    fail "the sampler records Emacs and the WebKit processes by their executable, not ps's cut-down comm" "$(cat "$W/root/$session/samples.jsonl" 2>&1)"
fi
if grep -q '"pid":101,"cpu_s":1.50,"rss_kb":51200,"name":"daemon"' "$W/root/$session/samples.jsonl" &&
    grep -q '"pid":404,"cpu_s":62.00,"rss_kb":20480,"name":"shim"' "$W/root/$session/samples.jsonl" &&
    ! grep -q '"pid":505' "$W/root/$session/samples.jsonl"; then
    pass "the sampler records every agent-repl process and nothing else"
else
    fail "the sampler records every agent-repl process and nothing else" "$(cat "$W/root/$session/samples.jsonl" 2>&1)"
fi

# --- start refusals ------------------------------------------------------------
set +e
out="$(collector start 2>&1)"
rc=$?
set -e
if [ "$rc" -ne 0 ] && grep -q 'a session is already open' <<<"$out"; then
    pass "start refuses while a session is open"
else
    fail "start refuses while a session is open" "rc=$rc out=$out"
fi

# --- status --------------------------------------------------------------------
out="$(collector status)"
if grep -q "open session: $session" <<<"$out" && grep -q 'armed: daemon-101 (agent-repld)' <<<"$out"; then
    pass "status names the open session and the armed runtimes"
else
    fail "status names the open session and the armed runtimes" "$out"
fi

# --- stop ----------------------------------------------------------------------
: >"$W/log"
sampler_pid="$(cat "$W/root/$session/sampler.pid")"
out="$(collector stop 2>&1)"
if [ ! -e "$W/root/active" ] && grep -qx 'WINCH 101' "$W/log" && [ -f "$W/root/$session/stopped.json" ]; then
    pass "stop closes the session, signals again and records the stop"
else
    fail "stop closes the session, signals again and records the stop" "$out"
fi
for _ in $(seq 1 100); do
    kill -0 "$sampler_pid" 2>/dev/null || break
    sleep 0.05
done
if ! kill -0 "$sampler_pid" 2>/dev/null; then
    pass "stop ends the sampler"
else
    fail "stop ends the sampler" "pid $sampler_pid is still running"
fi
if grep -q 'process_mark_stack' "$W/root/$session/emacs-606.cpu.sample" 2>/dev/null &&
    grep -q '^emacs: the CPU sample (pid [0-9]*) wrote its report$' "$W/root/$session/control.log" &&
    [ ! -e "$W/root/$session/emacs-sample.pid" ]; then
    pass "stop interrupts Emacs's CPU sample and waits for its report"
else
    fail "stop interrupts Emacs's CPU sample and waits for its report" "$(cat "$W/root/$session/control.log")"
fi

set +e
out="$(collector stop 2>&1)"
rc=$?
set -e
if [ "$rc" -ne 0 ] && grep -q 'no session is open' <<<"$out"; then
    pass "stop with no session open is a loud refusal"
else
    fail "stop with no session open is a loud refusal" "rc=$rc out=$out"
fi

fresh_world bad-interval
set +e
out="$(collector start --interval 0 2>&1)"
rc=$?
set -e
if [ "$rc" -ne 0 ] && [ ! -e "$W/root/active" ]; then
    pass "start refuses an interval that is not a whole positive number of seconds"
else
    fail "start refuses an interval that is not a whole positive number of seconds" "rc=$rc out=$out"
fi

# --- the report ----------------------------------------------------------------
R="$TMP/report"
mkdir -p "$R/sess"
cat >"$R/sess/samples.jsonl" <<'EOF'
{"t":100,"pid":101,"cpu_s":10.00,"rss_kb":102400,"name":"daemon"}
{"t":100,"pid":404,"cpu_s":1.00,"rss_kb":20480,"name":"shim"}
{"t":102,"pid":101,"cpu_s":13.50,"rss_kb":204800,"name":"daemon"}
{"t":102,"pid":404,"cpu_s":1.25,"rss_kb":20480,"name":"shim"}
{"t":102,"pid":606,"cpu_s":0.75,"rss_kb":10240,"name":"shim"}
EOF
cat >"$R/sess/shim-404.cpuprofile" <<'EOF'
{"nodes":[{"callFrame":{"functionName":"hot","url":"file:///x/main.js","lineNumber":9},"hitCount":30},{"callFrame":{"functionName":"cold","url":"file:///x/main.js","lineNumber":19},"hitCount":10}]}
EOF
cat >"$R/sess/shim-404.heapprofile" <<'EOF'
{"head":{"callFrame":{"functionName":"(root)","url":"","lineNumber":-1},"selfSize":0,"children":[{"callFrame":{"functionName":"alloc","url":"file:///x/main.js","lineNumber":4},"selfSize":4096,"children":[]}]}}
EOF
printf 'reversed tree line 1\nline 2\n' >"$R/sess/emacs-9.mem.txt"
printf 'Call graph:\n\nSort by top of stack, same collapsed (when >= 5):\n        process_mark_stack  (in Emacs)        80\n        exec_byte_code  (in Emacs)        20\n\nBinary Images:\n' >"$R/sess/emacs-9.cpu.sample"
printf '{"session":"s","ws":"a","ok":true,"interval_ms":50,"ticks":10,"wall_ms":5000,"stalled_ms":240,"longest_ms":180,"stalls":[[1000,60],[3000,180]]}' >"$R/sess/webapp-a.lag.json"
cat >"$R/logs.jsonl" <<'EOF'
{"timestamp":"2026-10-12T12:00:00.000-04:00","runtime":"daemon","operation":"daemon.cmd.boot","message":"boot","workspace_id":""}
{"timestamp":"2026-10-12T12:00:01.000-04:00","runtime":"emacs","operation":"x","message":"elisp.roster.tab-open: ws=a id=A dir=/a","workspace_id":"A"}
{"timestamp":"2026-10-12T12:00:01.200-04:00","runtime":"daemon","operation":"daemon.workspace.bring_up","message":"the session is up","workspace_id":"A"}
{"timestamp":"2026-10-12T12:00:02.000-04:00","runtime":"webapp","operation":"main.boot","message":"the webapp booted","workspace_id":"A","context":{"connection_id":"c1"}}
{"timestamp":"2026-10-12T12:00:02.450-04:00","runtime":"webapp","operation":"feed.page-placed","message":"placed","workspace_id":"A","context":{"connection_id":"c1"}}
{"timestamp":"2026-10-12T12:00:10.000-04:00","runtime":"emacs","operation":"x","message":"elisp.host.editor-switch ws=b origin=slot count=1","workspace_id":"B"}
{"timestamp":"2026-10-12T12:00:10.080-04:00","runtime":"emacs","operation":"x","message":"elisp.panels.webview-on-switch: ws=b command=nil from-window=nil window=w windows=1 size=1x1 xwidgets=1 view=first selected=nil","workspace_id":"B"}
{"timestamp":"2026-10-12T12:00:11.300-04:00","runtime":"webapp","operation":"feed.page-placed","message":"placed","workspace_id":"B","context":{"connection_id":"c2"}}
{"timestamp":"2026-10-12T12:00:20.000-04:00","runtime":"emacs","operation":"x","message":"elisp.host.editor-switch ws=a origin=cycle count=2","workspace_id":"A"}
{"timestamp":"2026-10-12T12:00:20.025-04:00","runtime":"emacs","operation":"x","message":"elisp.panels.switch-activation-won ws=a generation=2 waited-ms=25","workspace_id":"A"}
{"timestamp":"2026-10-12T12:00:20.035-04:00","runtime":"emacs","operation":"x","message":"elisp.webhost.show ws=a id=s1","workspace_id":"A"}
{"timestamp":"2026-10-12T12:00:20.040-04:00","runtime":"emacs","operation":"x","message":"elisp.panels.webview-on-switch: ws=a command=nil from-window=nil window=w windows=1 size=1x1 xwidgets=1 view=same selected=nil","workspace_id":"A"}
{"timestamp":"2026-10-12T12:00:20.070-04:00","runtime":"webapp","operation":"page.switched-to","message":"switched","workspace_id":"A","context":{"connection_id":"c1"}}
{"timestamp":"2026-10-12T12:00:20.130-04:00","runtime":"webapp","operation":"page.shown-frame","message":"frame","workspace_id":"A","context":{"connection_id":"c1"}}
{"timestamp":"2026-10-12T12:00:25.000-04:00","runtime":"emacs","operation":"x","message":"elisp.host.editor-switch ws=a origin=cycle count=3","workspace_id":"A"}
{"timestamp":"2026-10-12T12:00:25.040-04:00","runtime":"emacs","operation":"x","message":"elisp.panels.webview-on-switch: ws=a command=nil from-window=nil window=w windows=1 size=1x1 xwidgets=1 view=same selected=nil","workspace_id":"A"}
{"timestamp":"2026-10-12T12:00:30.000-04:00","runtime":"emacs","operation":"x","message":"elisp.input.submit ws=a origin=nil key=k blocks=1 selection=nil delivery=nil","workspace_id":"A"}
{"timestamp":"2026-10-12T12:00:30.250-04:00","runtime":"webapp","operation":"feed.draw-user-prompt","message":"drew","workspace_id":"A","context":{"connection_id":"c1"}}
EOF
HELPER="$TMP/profile-report"
go build -o "$HELPER" "$THIS_DIR/profile-report.go"
if out="$(cd "$THIS_DIR" && go test profile-report.go profile-report_test.go 2>&1)"; then
    pass "the report's Go unit tests pass"
else
    fail "the report's Go unit tests pass" "$out"
fi
report="$("$HELPER" --latencies "$THIS_DIR/../proto/vocab/latencies.json" --session "$R/sess" --logs "$R/logs.jsonl" --startup 2026-10-12T15:59:59Z)"

if grep -q '| daemon | 101 | 3.50 | 150 | 200 | 2 |' <<<"$report"; then
    pass "the report gives a process its CPU-seconds and its average and peak RSS"
else
    fail "the report gives a process its CPU-seconds and its average and peak RSS" "$report"
fi
if grep -q '| shim | 606 | 0.75 |' <<<"$report" && grep -q '| shim | 1.00 |' <<<"$report"; then
    pass "a process born during the session is charged all of its CPU, and a runtime's processes sum"
else
    fail "a process born during the session is charged all of its CPU, and a runtime's processes sum" "$report"
fi
if grep -q '75.0%  30  hot main.js:10' <<<"$report" && grep -q '100.0%  4096  alloc main.js:5' <<<"$report"; then
    pass "the report ranks the shim's CPU and heap frames"
else
    fail "the report ranks the shim's CPU and heap frames" "$report"
fi
if grep -q 'main thread stalled 240ms of 5000ms sampled (2 stalls past one frame), longest 180ms' <<<"$report" &&
    grep -q '+3000ms: stalled 180ms' <<<"$report" && ! grep -q '+1000ms: stalled' <<<"$report"; then
    pass "the report summarizes a page's main-thread stalls, listing those past 100ms"
else
    fail "the report summarizes a page's main-thread stalls, listing those past 100ms" "$report"
fi
if grep -q 'reversed tree line 1' <<<"$report"; then
    pass "the report carries Emacs's reversed call tree"
else
    fail "the report carries Emacs's reversed call tree" "$report"
fi
if grep -q '### emacs-9.cpu.sample' <<<"$report" && grep -q 'process_mark_stack  (in Emacs)        80' <<<"$report" &&
    ! grep -q 'Binary Images' <<<"$report"; then
    pass "the report carries the leaf frames of Emacs's CPU sample"
else
    fail "the report carries the leaf frames of Emacs's CPU sample" "$report"
fi
if grep -q '| first switch to a never-shown workspace (keystroke to page painted) | 100ms | 1 | 1300ms | 1300ms | 1300ms | 13.0x |' <<<"$report"; then
    pass "a first switch is measured from the keystroke to the page painted"
else
    fail "a first switch is measured from the keystroke to the page painted" "$report"
fi
if grep -q "| switch to a shown workspace (keystroke to the page's first shown frame) | 100ms | 1 | 130ms |" <<<"$report"; then
    pass "a repeat switch is measured from the keystroke to the page's first shown frame"
else
    fail "a repeat switch is measured from the keystroke to the page's first shown frame" "$report"
fi
if grep -q '| Emacs, from the key to the webhost told to show the page (its redisplay, hooks and switch pass) | 1 | 35ms |' <<<"$report" &&
    grep -q '| the webhost, to the page told it is shown | 1 | 35ms |' <<<"$report" &&
    grep -q '| the page, to its first shown frame | 1 | 60ms |' <<<"$report"; then
    pass "a repeat switch is split into its Emacs, webhost and page phases"
else
    fail "a repeat switch is split into its Emacs, webhost and page phases" "$report"
fi
if grep -q '1 switches left out: an edge of theirs is missing from the logs.' <<<"$report"; then
    pass "a repeat switch missing an edge is left out of the phases, and counted"
else
    fail "a repeat switch missing an edge is left out of the phases, and counted" "$report"
fi
cat >"$R/tour-logs.jsonl" <<'EOF'
{"timestamp":"2026-10-12T12:01:00.000-04:00","runtime":"emacs","operation":"x","message":"profiling.switch-tour-started label=fast count=2 interval=0.25","workspace_id":""}
{"timestamp":"2026-10-12T12:01:00.010-04:00","runtime":"emacs","operation":"x","message":"profiling.switch-tour-key label=fast key=next remaining=1","workspace_id":""}
{"timestamp":"2026-10-12T12:01:00.020-04:00","runtime":"emacs","operation":"x","message":"elisp.host.editor-switch ws=b origin=cycle count=4","workspace_id":"B"}
{"timestamp":"2026-10-12T12:01:00.100-04:00","runtime":"emacs","operation":"x","message":"elisp.panels.switch-activation-superseded ws=b generation=4 newest=5","workspace_id":"B"}
{"timestamp":"2026-10-12T12:01:00.260-04:00","runtime":"emacs","operation":"x","message":"profiling.switch-tour-key label=fast key=next remaining=0","workspace_id":""}
{"timestamp":"2026-10-12T12:01:00.270-04:00","runtime":"emacs","operation":"x","message":"elisp.host.editor-switch ws=a origin=cycle count=5","workspace_id":"A"}
{"timestamp":"2026-10-12T12:01:00.300-04:00","runtime":"emacs","operation":"x","message":"elisp.panels.switch-activation-won ws=a generation=5 waited-ms=30","workspace_id":"A"}
{"timestamp":"2026-10-12T12:01:00.310-04:00","runtime":"emacs","operation":"x","message":"elisp.webhost.show ws=a id=s2","workspace_id":"A"}
{"timestamp":"2026-10-12T12:01:00.320-04:00","runtime":"emacs","operation":"x","message":"elisp.panels.webview-on-switch: ws=a command=nil from-window=nil window=w windows=1 size=1x1 xwidgets=1 view=same selected=nil","workspace_id":"A"}
{"timestamp":"2026-10-12T12:01:00.330-04:00","runtime":"webapp","operation":"webhost.stall","message":"stalled","workspace_id":"","context":{"blocked_ms":120}}
{"timestamp":"2026-10-12T12:01:00.335-04:00","runtime":"webapp","operation":"page.stall","message":"stalled","workspace_id":"A","context":{"blocked_ms":60}}
{"timestamp":"2026-10-12T12:01:00.340-04:00","runtime":"webapp","operation":"sidebar.roster-draw","message":"drew","workspace_id":"","context":{"draw_ms":6}}
{"timestamp":"2026-10-12T12:01:00.350-04:00","runtime":"webapp","operation":"page.switched-to","message":"switched","workspace_id":"A","context":{"connection_id":"c1"}}
{"timestamp":"2026-10-12T12:01:00.400-04:00","runtime":"webapp","operation":"page.shown-frame","message":"frame","workspace_id":"A","context":{"connection_id":"c1"}}
{"timestamp":"2026-10-12T12:01:00.500-04:00","runtime":"emacs","operation":"x","message":"profiling.switch-tour-done label=fast switches=2","workspace_id":""}
{"timestamp":"2026-10-12T12:01:09.000-04:00","runtime":"webapp","operation":"webhost.stall","message":"stalled","workspace_id":"","context":{"blocked_ms":900}}
{"timestamp":"2026-10-12T12:01:10.000-04:00","runtime":"emacs","operation":"x","message":"profiling.switch-tour-started label=slow count=8 interval=1.5","workspace_id":""}
EOF
cat >"$R/overlap-logs.jsonl" <<'EOF'
{"timestamp":"2026-10-12T12:02:00.000-04:00","runtime":"emacs","operation":"x","message":"profiling.switch-tour-started label=slow count=1 interval=1.5","workspace_id":""}
{"timestamp":"2026-10-12T12:02:00.010-04:00","runtime":"emacs","operation":"x","message":"elisp.host.editor-switch ws=b origin=cycle count=1","workspace_id":"B"}
{"timestamp":"2026-10-12T12:02:01.500-04:00","runtime":"emacs","operation":"x","message":"profiling.switch-tour-done label=slow switches=1","workspace_id":""}
{"timestamp":"2026-10-12T12:02:01.800-04:00","runtime":"emacs","operation":"x","message":"profiling.switch-tour-started label=fast count=1 interval=0.25","workspace_id":""}
{"timestamp":"2026-10-12T12:02:01.810-04:00","runtime":"emacs","operation":"x","message":"elisp.host.editor-switch ws=a origin=cycle count=2","workspace_id":"A"}
{"timestamp":"2026-10-12T12:02:02.100-04:00","runtime":"emacs","operation":"x","message":"profiling.switch-tour-done label=fast switches=1","workspace_id":""}
EOF
tour_report="$("$HELPER" --latencies "$THIS_DIR/../proto/vocab/latencies.json" --session "$R/sess" --logs "$R/tour-logs.jsonl" --startup 2026-10-12T15:59:59Z)"
fast="$(sed -n '/^## Switch tour fast/,/^## Switch tour slow/p' <<<"$tour_report")"
if grep -q '^## Switch tour fast (2 each way, 0.25s apart)' <<<"$fast" && grep -q '| 2 | 2 | 1 | 1 | 1 | 1 |' <<<"$fast"; then
    pass "a switch tour's section counts its keys, switches, passes run and superseded, and pages shown"
else
    fail "a switch tour's section counts its keys, switches, passes run and superseded, and pages shown" "$tour_report"
fi
if grep -q 'Records per key: 7 in all (emacs 5, webapp 2).' <<<"$fast"; then
    pass "a switch tour's section gives the records each runtime wrote per key"
else
    fail "a switch tour's section gives the records each runtime wrote per key" "$tour_report"
fi
if grep -q 'Main-thread stalls: 2, 180ms blocked in all, the longest 120ms.' <<<"$fast"; then
    pass "a switch tour's stalls are only those inside its window"
else
    fail "a switch tour's stalls are only those inside its window" "$tour_report"
fi
if grep -q 'Rail draws: 1, script 6ms median, 6ms at most.' <<<"$fast"; then
    pass "a switch tour's section gives its rail draws"
else
    fail "a switch tour's section gives its rail draws" "$tour_report"
fi
if grep -q '| Emacs, from the key to the webhost told to show the page (its redisplay, hooks and switch pass) | 1 | 40ms |' <<<"$fast" &&
    grep -q '| the page, to its first shown frame | 1 | 50ms |' <<<"$fast"; then
    pass "a switch tour's section splits its own switches into phases"
else
    fail "a switch tour's section splits its own switches into phases" "$tour_report"
fi
overlap_report="$("$HELPER" --latencies "$THIS_DIR/../proto/vocab/latencies.json" --session "$R/sess" --logs "$R/overlap-logs.jsonl" --startup 2026-10-12T15:59:59Z)"
overlap_slow="$(sed -n '/^## Switch tour slow/,/^## Switch tour fast/p' <<<"$overlap_report")"
if grep -q '| 0 | 1 | 0 | 0 | 0 | 0 |' <<<"$overlap_slow"; then
    pass "a tour's window ends where the next tour starts, inside its settle margin"
else
    fail "a tour's window ends where the next tour starts, inside its settle margin" "$overlap_report"
fi
if grep -q '^## Switch tour slow' <<<"$tour_report" && grep -q 'The tour never recorded its end' <<<"$tour_report"; then
    pass "a tour that never ended is named and left unsummarized"
else
    fail "a tour that never ended is named and left unsummarized" "$tour_report"
fi
if grep -q '| page boot to first feed paint | 300ms | 1 | 450ms |' <<<"$report" &&
    grep -q '| workspace open (tab opened to session up) | 300ms | 1 | 200ms |' <<<"$report" &&
    grep -q '| prompt echo (submit to the prompt drawn) | 100ms | 1 | 250ms |' <<<"$report"; then
    pass "page boot, workspace open and prompt echo are each paired off their own edges"
else
    fail "page boot, workspace open and prompt echo are each paired off their own edges" "$report"
fi
first_row="$(grep -n 'first switch to a never-shown' <<<"$report" | sed -n 1p | cut -d: -f1)"
echo_row="$(grep -n '| prompt echo' <<<"$report" | sed -n 1p | cut -d: -f1)"
if [ -n "$first_row" ] && [ -n "$echo_row" ] && [ "$first_row" -lt "$echo_row" ]; then
    pass "the latency table puts the interaction furthest over budget first"
else
    fail "the latency table puts the interaction furthest over budget first" "$report"
fi
if grep -q 'Not exercised in this session: prompt to first response text (vendor-bound).' <<<"$report"; then
    pass "an interaction with no edges in the session is named as not exercised"
else
    fail "an interaction with no edges in the session is named as not exercised" "$report"
fi
if grep -q 'Daemon.s first record: +1000ms' <<<"$report" && grep -q 'Every workspace loaded: +12300ms after launch.' <<<"$report" &&
    grep -q '| first | B | 1300ms |' <<<"$report" && grep -q '| repeat | A | 130ms |' <<<"$report"; then
    pass "the startup assessment runs from launch to every workspace loaded, then every switch"
else
    fail "the startup assessment runs from launch to every workspace loaded, then every switch" "$report"
fi

set +e
bad="$("$HELPER" --latencies "$THIS_DIR/../proto/vocab/latencies.json" --session "$R/sess" --logs <(printf 'not json\n') 2>&1)"
rc=$?
set -e
if [ "$rc" -ne 0 ] && grep -q 'logs line 1' <<<"$bad"; then
    pass "a malformed log line fails the report, naming the line"
else
    fail "a malformed log line fails the report, naming the line" "rc=$rc out=$bad"
fi

# --- report through the collector ----------------------------------------------
W="$TMP/collector-report"
mkdir -p "$W/root/20261012T160000Z"
cp "$R/sess/samples.jsonl" "$W/root/20261012T160000Z/"
printf '{"started_at":"2026-10-12T16:00:00Z","interval_s":2}\n' >"$W/root/20261012T160000Z/meta.json"
cat >"$W/logs.sh" <<EOF
#!/usr/bin/env bash
printf '%s\n' "\$*" >"$W/logs-args"
cat "$R/logs.jsonl"
EOF
chmod +x "$W/logs.sh"
out="$(env AGENT_REPL_PROFILE_ROOT="$W/root" AGENT_REPL_PROFILE_LOGS_SH="$W/logs.sh" AGENT_REPL_PROFILE_BUILD_DIR="$TMP/build" bash "$SCRIPT" report)"
if grep -q '# Profile session 20261012T160000Z' <<<"$out" && [ -f "$W/root/20261012T160000Z/summary.md" ] &&
    grep -qx -- '--all --json --level info --since 2026-10-12T16:00:00Z' "$W/logs-args"; then
    pass "report reads the newest session's window at info and keeps the summary beside it"
else
    fail "report reads the newest session's window at info and keeps the summary beside it" "$out $(cat "$W/logs-args" 2>&1)"
fi
env AGENT_REPL_PROFILE_ROOT="$W/root" AGENT_REPL_PROFILE_LOGS_SH="$W/logs.sh" AGENT_REPL_PROFILE_BUILD_DIR="$TMP/build" bash "$SCRIPT" report --level debug >/dev/null
if grep -qx -- '--all --json --level debug --since 2026-10-12T16:00:00Z' "$W/logs-args"; then
    pass "report reads the session's window at the level asked"
else
    fail "report reads the session's window at the level asked" "$(cat "$W/logs-args" 2>&1)"
fi
if out="$(env AGENT_REPL_PROFILE_ROOT="$W/root" AGENT_REPL_PROFILE_LOGS_SH="$W/logs.sh" AGENT_REPL_PROFILE_BUILD_DIR="$TMP/build" bash "$SCRIPT" report --level verbose 2>&1)"; then
    fail "report refuses an unknown level" "$out"
elif grep -q 'report: --level must be debug, info, warn or error, not verbose' <<<"$out"; then
    pass "report refuses an unknown level"
else
    fail "report refuses an unknown level" "$out"
fi

# --- switch-bench ----------------------------------------------------------------
# --- status of stale markers ---------------------------------------------------
fresh_world status-stale
out="$(collector status)"
if grep -q 'stale: store-202 (the process is gone)' <<<"$out" &&
    grep -q 'stale: sidecar-303 (the process is gone; its pid is now zsh)' <<<"$out" &&
    grep -q 'armed: daemon-101 (agent-repld)' <<<"$out"; then
    pass "status names a marker whose pid is now another program as stale, not armed"
else
    fail "status names a marker whose pid is now another program as stale, not armed" "$out"
fi

# A stub Emacs that answers each form the bench sends: whether it has a tour,
# its pid (one per line of $STUB_EMACS_PIDS, the last repeated), the tour's
# acceptance, its state ($STUB_TOUR_STATE, default idle), and the reconcile.
BENCH_STUBS="$TMP/bench-stubs"
mkdir -p "$BENCH_STUBS"
cat >"$BENCH_STUBS/emacsclient" <<'EOF'
#!/usr/bin/env bash
form="${*: -1}"
printf 'emacsclient %s\n' "$form" >>"$STUB_LOG"
case $form in
    *fboundp*switch-tour-state*) printf '%s\n' "${STUB_EMACS_TOUR:-t}" ;;
    *emacs-pid*)
        n=0
        [ ! -f "$STUB_LOG.pids" ] || n="$(wc -l <"$STUB_LOG.pids")"
        printf 'x\n' >>"$STUB_LOG.pids"
        pid="$(sed -n "$((n + 1))p" "$STUB_EMACS_PIDS")"
        [ -n "$pid" ] || pid="$(tail -1 "$STUB_EMACS_PIDS")"
        printf '%s\n' "$pid" ;;
    *switch-tour-state*) printf '"%s"\n' "${STUB_TOUR_STATE:-idle}" ;;
    *switch-tour-cancel*) printf '"cancelled"\n' ;;
    *switch-tour*) printf '"touring"\n' ;;
    *) printf '"started"\n' ;;
esac
EOF
chmod +x "$BENCH_STUBS/emacsclient"

# bench ARGS... -- run switch-bench in a fresh world, its answer in $out and $rc.
bench() {
    fresh_world "bench-$RANDOM"
    [ -z "${BENCH_STALE_DAEMON:-}" ] || : >"$W/root/armed/daemon-$BENCH_STALE_DAEMON"
    printf '999\n' >"$W/pids"
    printf '#!/usr/bin/env bash\nprintf "%%s\\n" "$*" >%q\ncat %q\n' "$W/logs-args" "$R/logs.jsonl" >"$W/logs.sh"
    chmod +x "$W/logs.sh"
    set +e
    out="$(env PATH="$BENCH_STUBS:$STUBS:$PATH" AGENT_REPL_PROFILE_ROOT="$W/root" STUB_PS_TABLE="$W/ps-table" \
        STUB_PS_ALL="$W/ps-all" STUB_LOG="$W/log" STUB_EMACS_PIDS="${BENCH_PIDS:-$W/pids}" \
        AGENT_REPL_PROFILE_LOGS_SH="$W/logs.sh" AGENT_REPL_PROFILE_BUILD_DIR="$TMP/build" \
        AGENT_REPL_PROFILE_TOUR_MARGIN=1 AGENT_REPL_PROFILE_SETTLE=0 bash "$SCRIPT" switch-bench "$@" 2>&1)"
    rc=$?
    set -e
    BENCH_SESSION=""
    local d
    for d in "$W"/root/*/; do
        d="${d%/}"
        [ "${d##*/}" = armed ] || BENCH_SESSION="${d##*/}"
    done
}

bench --slow 2:0.1 --fast 3:0.05
if [ "$rc" -eq 0 ] && grep -q 'switch-tour 2 0.1 "slow"' "$W/log" && grep -q 'switch-tour 3 0.05 "fast"' "$W/log"; then
    pass "switch-bench drives the slow tour, then the fast one, at the paces asked"
else
    fail "switch-bench drives the slow tour, then the fast one, at the paces asked" "rc=$rc out=$out log=$(cat "$W/log")"
fi
if [ "$(cat "$W/root/$BENCH_SESSION/log-level" 2>/dev/null)" = debug ]; then
    pass "switch-bench opens its session at debug"
else
    fail "switch-bench opens its session at debug" "$(ls "$W/root/$BENCH_SESSION" 2>&1)"
fi
if [ ! -e "$W/root/active" ] && [ -f "$W/root/$BENCH_SESSION/summary.md" ] && [ -f "$W/root/$BENCH_SESSION/logs.jsonl" ]; then
    pass "switch-bench closes its session and leaves the report beside the logs it read"
else
    fail "switch-bench closes its session and leaves the report beside the logs it read" "$out"
fi
if grep -q -- '--level debug' "$W/logs-args" 2>/dev/null; then
    pass "switch-bench reports from the session's debug-level logs"
else
    fail "switch-bench reports from the session's debug-level logs" "$(cat "$W/logs-args" 2>&1)"
fi

bench --slow 100:1.5
if [ "$rc" -ne 0 ] && grep -q 'must fit in 240s' <<<"$out" && [ ! -e "$W/root/active" ]; then
    pass "switch-bench refuses tours that would outlast the log level window"
else
    fail "switch-bench refuses tours that would outlast the log level window" "rc=$rc out=$out"
fi

STUB_EMACS_TOUR=nil bench
if [ "$rc" -ne 0 ] && grep -q 'has no switch tour' <<<"$out" && [ ! -e "$W/root/active" ]; then
    pass "switch-bench refuses an Emacs with no switch tour, opening nothing"
else
    fail "switch-bench refuses an Emacs with no switch tour, opening nothing" "rc=$rc out=$out"
fi

# The session's start asks Emacs its pid once for the CPU sample, then the
# bench asks before its tours and after them: the third answer is the rollout.
BENCH_PIDS="$TMP/changed-pids"
printf '999\n999\n1000\n' >"$BENCH_PIDS"
bench --slow 1:0.05 --fast 1:0.05
unset BENCH_PIDS
if [ "$rc" -ne 0 ] && grep -q 'INVALID RUN: a rollout replaced a runtime' <<<"$out" && [ ! -e "$W/root/active" ]; then
    pass "switch-bench fails a run during which a rollout replaced a runtime, and closes its session"
else
    fail "switch-bench fails a run during which a rollout replaced a runtime, and closes its session" "rc=$rc out=$out"
fi

for stale in 77 303; do
    BENCH_STALE_DAEMON=$stale bench --slow 1:0.05 --fast 1:0.05
    if [ "$rc" -eq 0 ] && grep -q '"before":"daemon=101 emacs=999"' "$W/root/$BENCH_SESSION/bench.json"; then
        pass "switch-bench reads only the live daemon, past a stale daemon-$stale marker"
    else
        fail "switch-bench reads only the live daemon, past a stale daemon-$stale marker" "rc=$rc out=$out $(cat "$W/root/$BENCH_SESSION/bench.json" 2>&1)"
    fi
done

STUB_TOUR_STATE="running slow 1" bench --slow 1:0.05 --fast 1:0.05
if [ "$rc" -ne 0 ] && grep -q 'past its deadline; cancelled' <<<"$out" && grep -q 'switch-tour-cancel' "$W/log" && [ ! -e "$W/root/active" ]; then
    pass "switch-bench cancels a tour that overruns its deadline, fails the run and closes its session"
else
    fail "switch-bench cancels a tour that overruns its deadline, fails the run and closes its session" "rc=$rc out=$out"
fi

harness_finish
