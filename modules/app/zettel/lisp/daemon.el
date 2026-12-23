;;; daemon.el --- Emacs owns the daemon's COLD START, and only that -*- lexical-binding: t; -*-

;;; Commentary:

;; EMACS OWNS COLD START.  Auto-start on boot, stale-binary rebuild, the
;; foreign-daemon question, and surfacing a build failure.  EVERYTHING
;; AFTER BOOT is the daemon's own blue-green rollout, which daemon-link.el
;; rides as a client — this file has no restart machinery, no readiness
;; probing, no expected-restart bookkeeping and no process supervision
;; beyond the one spawn.
;;
;; THE COLD-START DECISION, in one sentence: a daemon that ANSWERS is
;; adopted and never killed.
;;
;;   daemon.addr absent            → build, start, wait for the file
;;   daemon.addr names a dead pid  → advertiser dead: ABSENT; leave it, build (no dial)
;;   daemon.addr present, answers  → ADOPT it, healthy or unhealthy alike
;;   daemon.addr present, silent   → a stale file; treat it as absent
;;
;; ONLY A DAEMON WRITES OR REMOVES AN ADVERTISEMENT THAT NAMES A PID.  Emacs
;; judges a dead advertiser's file absent purely by reading it, and leaves
;; it: the booting daemon replaces it under the boot claim.  The boot wait identifies advertisements by pid, so the
;; dead pid's file is never the new daemon's readiness.  The dead-pid arm is
;; what a legacy, pid-less advertisement cannot take: it falls through to the
;; dial, and a refused one is removed (no daemon would ever replace it).
;;
;; UNHEALTHY IS AN ANSWER.  `DaemonHealth' returns a typed verdict, never
;; a transport error, so an unhealthy daemon is a daemon — it is adopted
;; and its faults are surfaced, because starting a second daemon beside a
;; live one is strictly worse than running the one that is there.  Only a
;; TRANSPORT failure proves no daemon is listening.
;;
;; THE ARGV CARRIES THE ACCOUNT ROOTS, AND NOTHING ELSE.  The daemon
;; DETERMINES a workspace's vendor config dir from its path — the main
;; repo under `$MULTI_REPO_ROOT' gets the multi-repo root, everything else
;; the default — and its account resolver REFUSES TO BUILD without the
;; default root, or without the multi-repo root while `$MULTI_REPO_ROOT'
;; names a work directory, so a daemon spawned without them exits 2 before
;; it ever serves.  Emacs states each one set on the spawn, and refuses the
;; launch loudly when a required one is empty rather than letting the child
;; die with only a log line.  `MULTI_REPO_ROOT'
;; is read by the daemon from the ENVIRONMENT, not from a flag, so it is
;; exported the same explicit way the state root is.  Every other path the
;; daemon needs (shim, webapp dist, prompts, vocab) it derives from its own
;; checkout, so none of them belongs here.
;;
;; The state root travels in `ZETTEL_STATE_DIR', which is exported
;; EXPLICITLY on the spawn so the child cannot inherit a different root than
;; the one Emacs resolved.  The listen address is the daemon's own choice,
;; published by writing `daemon.addr' — which is also the readiness signal
;; this file waits on, and a daemon that EXITS before publishing it ends the
;; wait immediately with the tail of its own run log.
;;
;; THE DAEMON IS A RESIDENT SERVICE, AND IT OUTLIVES THIS EMACS.  A
;; daemon spawned as a plain `make-process' child does not: Emacs's own
;; shutdown walks its process list and sends each child a SIGHUP
;; (`kill_buffer_processes'), so quitting the editor took the daemon with
;; it — and with it the whole adopt-on-restart path this file's triage is
;; written around.  Restarting Emacs always respawned, never adopted.
;;
;; So the spawn goes through a DETACHER, `zettel-workspace-daemon--spawn-argv':
;; a `/bin/sh' that sets SIGHUP to ignore, redirects the child's stdout
;; and stderr to `logs/daemon.stdio.log', and then EXECS the daemon.  Two
;; deaths are closed by that, and nothing else changes:
;;
;;   - the exit-time SIGHUP is ignored, because a disposition of SIG_IGN
;;     survives `exec' and Go leaves an initially-ignored signal ignored
;;     (the daemon asks for SIGINT/SIGTERM/SIGQUIT and no others);
;;   - the child's stdout no longer names a pipe whose read end dies with
;;     Emacs, so the first log line written after Emacs exits cannot take
;;     the daemon down with SIGPIPE.
;;
;; It is an `exec', so the pid Emacs holds IS the daemon's: the sentinel,
;; the boot wait's "it exited before publishing an address" branch and
;; `zettel-workspace-daemon--spawned-here-p' all keep working on the real
;; process.  Emacs's own children are already `setsid'-ed by
;; `make-process', so the daemon is in its own session either way.
;;
;; STOPPING IT IS STILL EMACS'S TO DO, and it is unchanged: the stop verb
;; is `UpdateShutdownSchedule{now}' over the link
;; (`zettel-workspace-frontend-daemon-stop'), which asks the daemon to flush and
;; exit itself, and the restart verb sequences that stop ahead of a fresh
;; ensure.  Neither ever signalled the process object, so neither loses
;; anything to the detach.  Only the IMPLICIT death-on-exit is gone.
;;
;; NO SLEEPS AND NO BLOCKING.  The boot wait is a timer poll whose tick is
;; a named function, and the build is an ASYNCHRONOUS `make-process' whose
;; sentinel carries the continuation.  Nothing in this file blocks the
;; main thread, because the frame must paint before any of it runs:
;; `zettel-workspace-daemon-schedule-ensure' defers the whole cold start onto an
;; idle timer, so the command loop reaches its first redisplay first.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'subr-x)

(declare-function zettel-workspace--frontend-link-refused-p "frontend" (operation))
(declare-function zettel-workspace-popup-show "popup" (buffer))
(defvar zettel-workspace-link-daemon-gone-function)
(declare-function zettel-workspace--with-deferred-quit "core")
(declare-function zettel-workspace--deferred-quit-arm-audit "core" (context))
(declare-function zettel-workspace--deferred-quit-hand-off "core" (context))
(declare-function zettel-workspace--logfile-path "core" ())
(declare-function zettel-workspace--global-state-dir "core" ())
(declare-function zettel-workspace--global-state-file "core" (relative))

(declare-function zettel-workspace-connect-open "connect" (address))
(declare-function zettel-workspace-connect-close "connect" (conn))
(declare-function zettel-workspace-connect-read-daemon-addr "connect" ())
(declare-function zettel-workspace-connect-read-daemon-addr-pid "connect" ())
(declare-function zettel-workspace-connect-daemon-addr-file "connect" ())
(declare-function zettel-workspace-rpc-daemon-health "rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-update-shutdown-schedule "rpc" (conn request &rest keys))


(declare-function zettel-workspace-link-connect "daemon-link" ())
(declare-function zettel-workspace-link-primary "daemon-link" ())
(declare-function zettel-workspace-link-up-p "daemon-link" ())
(declare-function zettel-workspace-link-successor "daemon-link" ())
(declare-function zettel-workspace-link-successor-pending-p "daemon-link" ())
(declare-function zettel-workspace-link-teardown "daemon-link" ())
(declare-function zettel-workspace-link-live "daemon-link" ())
(declare-function zettel-workspace-connect-connection-address "connect" (conn))
(defvar zettel-workspace-link-down-planned)

;;;; ---- Paths ----

(defconst zettel-workspace--frontend-root
  (let ((module-dir (file-name-directory (or load-file-name
                                             buffer-file-name
                                             default-directory))))
    (file-name-as-directory (expand-file-name ".." module-dir)))
  "Absolute path to the `modules/app/zettel/' directory.
This file lives in `lisp/', one level below that root, hence the `..'.")

(defconst zettel-workspace--frontend-webapp-dir
  (expand-file-name "webapp/dist" zettel-workspace--frontend-root)
  "The built webapp's static directory.
The daemon serves these assets itself, on its own one origin; this
constant exists for the build-artifact identity frontend.el reads, not
for any flag — no webapp path rides the daemon's argv any more.")

(defconst zettel-workspace--frontend-daemon-buffer "*zettel*"
  "Buffer the detacher's own stdout and stderr are captured into.

THE DAEMON\='S OWN OUTPUT DOES NOT LAND HERE ANY MORE, and it must not: a
buffer is an Emacs pipe, and a pipe whose read end dies with Emacs is a
SIGPIPE waiting for the daemon\='s next line.  The detacher redirects the
exec\='d daemon to `zettel-workspace-daemon--stdio-log-path\=' instead, which is a
file that outlives the editor and is read back by
`zettel-workspace--frontend-stdio-log-tail\='.  What still arrives here is the
detacher\='s own failure to get that far — an unmakeable log directory, an
unexecutable binary.")

(defconst zettel-workspace-daemon-build-buffer "*zettel-workspace-build-frontend*"
  "Capture buffer for the build script; SHOWN to the user on a failure.")

(defun zettel-workspace-daemon--stdio-log-path ()
  "Absolute path the detached daemon\='s stdout and stderr are appended to.

Under the state root\='s `logs/', beside the daemon\='s own run log and
NEVER the same file: the run log is contract JSONL that readers parse a
line at a time, and raw stderr interleaved into it would break every one
of them."
  (zettel-workspace--global-state-file "logs/daemon.stdio.log"))

;;;; ---- Customization ----

(defcustom zettel-workspace-frontend-auto-start t
  "When non-nil, Emacs ensures a daemon at startup.
Set to nil to require `zettel-workspace-frontend-daemon-ensure' by hand."
  :type 'boolean
  :group 'zettel-workspace)

(defcustom zettel-workspace-daemon-build-script
  (expand-file-name "bin/build-frontend.sh" zettel-workspace--frontend-root)
  "The build-if-stale orchestrator run before a daemon is started.
It decides staleness itself; this file never second-guesses it."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-daemon-build-shell "bash"
  "Shell interpreter used to invoke `zettel-workspace-daemon-build-script'."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-daemon-build-status-display-seconds 4.0
  "Seconds the \"stack built in N.Ns\" mode-line status stays up.
A completed build is worth SAYING and not worth keeping: the segment
clears itself after this many seconds so the mode line goes back to
whatever else lives there."
  :type 'number
  :group 'zettel-workspace)

(defcustom zettel-workspace-daemon-startup-idle-seconds 0
  "Idle seconds `zettel-workspace-daemon-schedule-ensure' waits before the ensure.
Zero is not \"immediately\": an idle timer runs only once the command loop
has gone idle, which is AFTER the first redisplay.  That is the whole
point — the frame paints before the stack build is even considered."
  :type 'number
  :group 'zettel-workspace)

(defcustom zettel-workspace-daemon-command
  (list (expand-file-name "daemon/bin/zettel" zettel-workspace--frontend-root))
  "The BASE argv used to start the daemon: the binary and any overrides.
The two account-root flags the daemon requires are appended by
`zettel-workspace-daemon--argv\='; the state root travels in
`ZETTEL_STATE_DIR\=' and the daemon picks and publishes its own listen
address."
  :type '(repeat string)
  :group 'zettel-workspace)

(defcustom zettel-workspace-daemon-default-config-dir
  (expand-file-name (or (getenv "CLAUDE_CONFIG_DIR") "~/.claude"))
  "Vendor config root for every workspace OUTSIDE the multi-repo root.
Passed as `--default-config-dir\='.  REQUIRED BY THE DAEMON: its account
resolver refuses to build without it (\"Roots.Default is required\") and the
process exits 2 before it serves, so an empty value is refused HERE.
`CLAUDE_CONFIG_DIR\=' seeds the default because that is where this Emacs\='
own vendor config lives; the DAEMON never reads that variable — the flag is
the only channel."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-daemon-metrics-root
  (expand-file-name ".cache/zettel/metrics" "~")
  "Root of the daemon\='s always-on metrics surface, or nil for none.
Passed as `--metrics-root\=': the daemon listens on an ephemeral loopback
port and advertises it in `targets/daemon.json\=' under this root, which
the metrics store reads (docs/PLAN-runtime-metrics.md).  A successor the
daemon spawns inherits the flag.  Nil or empty passes no flag, and the
daemon runs with its metrics surface off."
  :type '(choice (const :tag "Off" nil) directory)
  :group 'zettel-workspace)

(defcustom zettel-workspace-chesscom-features
  (equal (getenv "ZETTEL_CHESSCOM") "on")
  "Non-nil when the Chess.com features are on (`ZETTEL_CHESSCOM\=' is `on\=').
Read from the same variable the daemon and the installer read, so the
three agree.  Off, the explanation-engine commands and their keys are
not offered, and the work account has no `~/.claude-chesscom\=' default."
  :type 'boolean
  :group 'zettel-workspace)

(defcustom zettel-workspace-daemon-multi-repo-config-dir
  (let ((dir (getenv "MULTI_REPO_CONFIG_DIR")))
    (cond ((and (stringp dir) (not (string-empty-p dir))) (expand-file-name dir))
          (zettel-workspace-chesscom-features (expand-file-name "~/.claude-chesscom"))))
  "Vendor config root for workspaces UNDER the work root, or nil.
The work root is `zettel-workspace-daemon-multi-repo-root\='.
Passed as `--multi-repo-config-dir\=' when set.  Read from
`MULTI_REPO_CONFIG_DIR\=', the same variable the installer links every
global skill under, so the sessions this root serves have the skills the
installer linked for them; with the Chess.com features on
\(`zettel-workspace-chesscom-features\=') it defaults to `~/.claude-chesscom\='.
REQUIRED BY THE DAEMON only while `zettel-workspace-daemon-multi-repo-root\='
names a work directory: the account is DETERMINED by the workspace path,
so every workspace under it must have an answer.  With no work directory
the machine has one account, the default config dir."
  :type '(choice (const :tag "None" nil) string)
  :group 'zettel-workspace)

(defcustom zettel-workspace-daemon-multi-repo-root
  (let ((root (getenv "MULTI_REPO_ROOT")))
    (and (stringp root) (not (string-empty-p root)) (expand-file-name root)))
  "The tree whose workspaces route to the multi-repo account, or nil.
Exported as `MULTI_REPO_ROOT\=' on the spawn, because the daemon reads it
from the ENVIRONMENT rather than from a flag.  Nil leaves the variable to
whatever the environment already carries, which the daemon reads as \"no
multi-repo root\": every workspace then routes to the default config dir.
It is NOT required — path-under-the-root is the only account rule, and a
root that was never named can contain nothing."
  :type '(choice (const :tag "None" nil) string)
  :group 'zettel-workspace)

(defcustom zettel-workspace-daemon-boot-timeout-seconds 30.0
  "Seconds to wait for a started daemon to publish `daemon.addr'.
A daemon that has not written its address by then has not booted; the
wait fails loudly rather than leaving Emacs pointed at nothing."
  :type 'number
  :group 'zettel-workspace)

(defcustom zettel-workspace-daemon-boot-poll-interval-seconds 0.25
  "Seconds between polls of `daemon.addr' while a started daemon boots."
  :type 'number
  :group 'zettel-workspace)

(defcustom zettel-workspace-daemon-health-timeout-seconds 3.0
  "Seconds the cold-start `DaemonHealth' probe waits for an answer.
Short by design: this call only decides whether ANYONE is listening, and
a daemon that cannot answer it in seconds is indistinguishable from an
address file left behind by a dead one."
  :type 'number
  :group 'zettel-workspace)

;;;; ---- State ----

(defvar zettel-workspace--frontend-daemon-process nil
  "The daemon process THIS Emacs spawned, or nil.
Nil is the ordinary state when the daemon was adopted: Emacs supervises
only what it started, and never kills what it did not.")

(defvar zettel-workspace-daemon--boot-process nil
  "The process whose boot the address wait is currently watching, or nil.
Kept apart from `zettel-workspace--frontend-daemon-process\=', which the sentinel
clears the moment the child dies: the boot wait needs the DEAD process in
hand to report why it never published an address.")

(defvar zettel-workspace-daemon-launch-failure nil
  "Detail of a refused or failed daemon LAUNCH, or nil.
Set when a required account root is empty, and when a spawned daemon exits
before it publishes `daemon.addr\='.  Drawn as
`zettel-workspace-daemon-mode-line-segment\=' and cleared by the next launch that
gets as far as a spawn.")

(defvar zettel-workspace-daemon-build-failure nil
  "The last build failure's detail string, or nil.
Drawn as `zettel-workspace-daemon-mode-line-segment' and cleared by the next
successful build.  There is NO automatic retry — the interactive
`zettel-workspace-frontend-daemon-ensure' is the retry.")

(defvar zettel-workspace-daemon-mode-line-segment nil
  "The `global-mode-string' segment reporting the stack build, or nil.
Three states, in precedence order: a standing failure, a build that is
running right now, and a build that just finished (shown for
`zettel-workspace-daemon-build-status-display-seconds' and then cleared).")
(put 'zettel-workspace-daemon-mode-line-segment 'risky-local-variable t)

(defvar zettel-workspace-daemon--build-state nil
  "`building', `built', or nil — what the status segment is reporting.")

(defvar zettel-workspace-daemon--lifecycle nil
  "Where the daemon bring-up has got to, or nil when nothing is in flight.

`starting' from the spawn until an address is published, `linking' from
the address until the primary link stands, then `adopted' or `ready' for
a moment before it clears.

THE STARTUP COST IS NOT ALLOWED TO BE INVISIBLE.  The segment used to
report the BUILD and nothing else, so everything between the spawn and
link-up -- on a real cold start ten seconds of it, spent waiting out a
stale address -- left the mode line saying nothing at all, which reads
exactly like an editor that has finished starting.")

(defvar zettel-workspace-daemon--lifecycle-timer nil
  "Timer that clears a settled `adopted'/`ready' lifecycle note, or nil.")

(defconst zettel-workspace-daemon--lifecycle-labels
  '((starting . "daemon: starting\u2026")
    (linking  . "daemon: linking\u2026")
    (adopted  . "daemon: adopted")
    (ready    . "daemon: ready"))
  "The mode-line text for each `zettel-workspace-daemon--lifecycle' state.")

(defconst zettel-workspace-daemon--lifecycle-echo-lines
  '((starting . "starting the daemon\u2026")
    (linking  . "connecting to the daemon\u2026")
    (adopted  . "connected to the daemon.")
    (ready    . "connected to the daemon."))
  "The MINIBUFFER line each `zettel-workspace-daemon--lifecycle' state echoes.

THE MODE LINE IS NOT THE ONLY PLACE STARTUP IS REPORTED.  The segment
above says where bring-up has got to, but it says it in a corner of the
frame a user watching a cold start is not necessarily looking at, and it
says nothing at all once the note clears.  So every transition also
echoes exactly one short line, from `zettel-workspace-daemon--set-lifecycle' --
the single chokepoint the state moves through, which is what makes
\"exactly one echo per transition\" structural rather than a convention
each caller has to remember.")

(defconst zettel-workspace-daemon--lifecycle-settled-states '(adopted ready)
  "Lifecycle states that are an OUTCOME, shown briefly and then cleared.")

(defvar zettel-workspace-daemon--build-duration nil
  "Wall seconds the last successful build took, or nil.")

(defvar zettel-workspace-daemon--build-status-timer nil
  "Timer that clears the post-build status segment, or nil.")

(defvar zettel-workspace-daemon--build-in-flight nil
  "Non-nil while a build subprocess is running.
This is the coalescing guard: a second build request while one is under
way joins that build rather than starting a rival one.")

(defvar zettel-workspace-daemon--build-process nil
  "The running build process, or nil.  Kept for introspection only.")

(defvar zettel-workspace-daemon--build-continuations nil
  "Continuations waiting on the running build, oldest first.
Each is called with nil on success, or the failure detail string.")

(defvar zettel-workspace-daemon--build-started nil
  "`float-time' the running build started at, or nil.")

(defvar zettel-workspace-daemon--build-labels nil
  "`(RUNNING-LABEL . DONE-LABEL)' naming what the running build covers.")

(defvar zettel-workspace-daemon--build-target-names nil
  "The TARGETS argument the running build was asked for, for the log.")

(defvar zettel-workspace-daemon--startup-timer nil
  "The idle timer the startup hook scheduled the ensure on, or nil.")

(defvar zettel-workspace-daemon--boot-timer nil
  "The pending `daemon.addr' boot poll timer, or nil.")

(defvar zettel-workspace-daemon--boot-deadline nil
  "Epoch seconds after which the boot wait gives up, or nil.")

(defvar zettel-workspace-daemon--boot-continuation nil
  "The continuation the current boot wait will call, or nil.")

(defvar zettel-workspace-daemon--boot-rejected-pid nil
  "The advertiser this ensure ALREADY judged stale, which the boot wait refuses.
nil rejects nothing; an integer is the advertiser pid whose advertisement
is not the new daemon's; the symbol `pid-less' rejects an advertisement
that names no pid (a legacy file, which no current daemon writes).

The file's appearance is the readiness signal, so a boot wait that starts
with a stale `daemon.addr' still on disk reads it on its first tick and
calls the daemon booted milliseconds after the spawn.  That happened on a
real cold start: `stale-addr 127.0.0.1:58161' and `booted 127.0.0.1:58161'
three milliseconds apart, a link refused on the spot, and ten seconds of
nothing until the daemon we started published its own address.

AN ADVERTISEMENT IS ITS ADVERTISER'S PID, NEVER ITS ADDRESS.  Every daemon
advertises the same shared address (the socket holder's), so the new
daemon's advertisement names the SAME address as the dead one it replaces.
Rejecting by address refused the live daemon's own advertisement until the
boot deadline and logged a boot-timeout ERROR (2026-11-21 20:32); the
rejection is by advertiser pid, so a different pid at the same address is
readiness.  A dead advertiser's file is LEFT on disk for the booting daemon
to record and replace (see `zettel-workspace-daemon--note-dead-advertiser'), so
this rejection is what keeps it from being read as the new daemon.")

(defvar zettel-workspace-daemon--boot-rejection-logged nil
  "Non-nil once this boot wait has recorded reading the rejected advertisement.
The wait polls every tick, so recording each read logged the same line ~55
times in 30 seconds (2026-11-21); once per wait carries the fact.")

(defvar zettel-workspace-daemon--own-address nil
  "The address the daemon THIS Emacs spawned published, or nil.
Kept so its exit can be matched to the link it stood on, and recorded
against the advertisement it left (`zettel-workspace-daemon--forget-own-addr').")

(defvar zettel-workspace-daemon--departure-timer nil
  "The pending poll waiting for a stopped daemon to remove `daemon.addr'.")

(defvar zettel-workspace-daemon--departure-deadline nil
  "`float-time' after which the departure wait gives up.")

(defvar zettel-workspace-daemon--departure-continuation nil
  "The function the departure wait calls once the daemon is gone.")

(defvar zettel-workspace-daemon--ensure-in-flight nil
  "Non-nil while an ensure is between its start and its outcome.
A second ensure while one is under way would spawn a second daemon,
which is the one thing this file exists to prevent.")

;;;; ---- External boundaries ----
;;
;; Every process this file starts goes through one of these.  Each is
;; registered in `zettel-workspace--external-boundary-functions', so a test that
;; reaches one unstubbed fails loudly rather than shelling out.

(defun zettel-workspace--frontend-run-build-script (args on-exit)
  "External-boundary wrapper: run the build shell with ARGS asynchronously.
ARGS is the argument list following the interpreter.  Output — stdout and
stderr alike — is captured into `zettel-workspace-daemon-build-buffer'.
ON-EXIT is called from the process sentinel with the integer exit code
once the process is no longer live.  Returns the process.

ASYNCHRONOUS BY CONTRACT.  Its predecessor was a `call-process', which
froze Emacs for the whole build — including before the very first
redisplay, so a startup after any touched source showed no frame at all
until the stack finished building."
  (make-process ;; ALLOW-EXTERNAL-BOUNDARY
   :name "zettel-workspace-build-frontend"
   :buffer (get-buffer-create zettel-workspace-daemon-build-buffer)
   :command (cons zettel-workspace-daemon-build-shell args)
   :connection-type 'pipe
   :noquery t
   :sentinel
   (lambda (process _event)
     (unless (process-live-p process)
       (funcall on-exit (process-exit-status process))))))

(defun zettel-workspace--frontend-file-mtime (path)
  "External-boundary wrapper: PATH's mtime as a float, or nil when absent."
  (let ((attributes (file-attributes path))) ;; ALLOW-EXTERNAL-BOUNDARY
    (and attributes (float-time (file-attribute-modification-time attributes)))))

(defun zettel-workspace--frontend-source-files (dir regexp)
  "External-boundary wrapper: DIR's source files matching REGEXP, recursively.
REGEXP nil means every file.  `node_modules', `dist' and `bin' are never
descended into: they hold artifacts, not sources, and an artifact newer
than itself would make every tree permanently stale."
  (when (file-directory-p dir) ;; ALLOW-EXTERNAL-BOUNDARY
    (directory-files-recursively
     dir (or regexp "") nil
     (lambda (subdir)
       (not (member (file-name-nondirectory (directory-file-name subdir))
                    '("node_modules" "dist" "bin")))))))

(defun zettel-workspace--frontend-spawn-daemon (argv environment)
  "External-boundary wrapper: spawn ARGV under ENVIRONMENT, return the process.
ENVIRONMENT is a complete `process-environment' value, which is how
`ZETTEL_STATE_DIR' is exported EXPLICITLY rather than inherited."
  (let ((process-environment environment))
    (make-process ;; ALLOW-EXTERNAL-BOUNDARY
     :name "zettel"
     :buffer zettel-workspace--frontend-daemon-buffer
     :command argv
     :noquery t
     :sentinel #'zettel-workspace-daemon--sentinel)))

(defun zettel-workspace--frontend-artifact-exists-p (path)
  "External-boundary wrapper: return non-nil when artifact PATH exists."
  (file-exists-p path)) ; ALLOW-EXTERNAL-BOUNDARY

(defun zettel-workspace--frontend-probe-boot-claim (binary state-dir)
  "External-boundary wrapper: ask BINARY whether STATE-DIR\='s boot claim is held.
Returns whatever `call-process\=' returns: the daemon\='s integer exit status,
or the signal that ended it.  The daemon answers
`zettel-workspace-daemon--claim-free-status\=' for a free claim,
`zettel-workspace-daemon--claim-held-status\=' for a held one, and anything else
for a claim it could not decide."
  (call-process binary nil nil nil ;; ALLOW-EXTERNAL-BOUNDARY
                "-probe-boot-claim" "-state-dir" state-dir))

(defun zettel-workspace--frontend-run-log-tail ()
  "External-boundary wrapper: the last non-blank line of `daemon.run.log\='.
Returns a DESCRIPTION when there is no line to return — an unreadable or
empty run log is itself the diagnosis, and answering nil would hand the
caller a blank where the reason belongs."
  (let ((path (zettel-workspace--global-state-file "logs/daemon.run.log")))
    (if (not (file-readable-p path)) ;; ALLOW-EXTERNAL-BOUNDARY
        (format "<no readable %s>" path)
      (with-temp-buffer
        (insert-file-contents path) ;; ALLOW-EXTERNAL-BOUNDARY
        (goto-char (point-max))
        (skip-chars-backward " \t\n\r")
        (let ((end (point)))
          (forward-line 0)
          (if (= (point) end)
              (format "<%s is empty>" path)
            (buffer-substring-no-properties (point) end)))))))

(defun zettel-workspace--frontend-stdio-log-tail ()
  "External-boundary wrapper: the last non-blank line of the daemon stdio log.

THE OTHER HALF OF THE DIAGNOSIS.  The run log is the daemon\='s own
contract JSONL, so a daemon that died before its logger stood up writes
nothing to it; whatever it did say went to stderr, and since the spawn is
detached that stderr is a FILE rather than the `*zettel*' buffer.
Answers a DESCRIPTION rather than nil for the same reason the run-log
tail does: an absent or empty file is itself part of the answer."
  (let ((path (zettel-workspace-daemon--stdio-log-path)))
    (if (not (file-readable-p path)) ;; ALLOW-EXTERNAL-BOUNDARY
        (format "<no readable %s>" path)
      (with-temp-buffer
        (insert-file-contents path) ;; ALLOW-EXTERNAL-BOUNDARY
        (goto-char (point-max))
        (skip-chars-backward " \t\n\r")
        (let ((end (point)))
          (forward-line 0)
          (if (= (point) end)
              (format "<%s is empty>" path)
            (buffer-substring-no-properties (point) end)))))))

;;;; ---- The mode-line segment ----

(defun zettel-workspace-daemon--workspace-bringup-label ()
  "Return \"workspaces: opening n/m\" while roster tabs are still painting.
Nil once every roster workspace's panel is painted, and nil before there
is a roster at all.

THE COUNT IS READ, NEVER KEPT.  open-progress.el owns the per-workspace
phases and `zettel-workspace-open-progress-opening-workspaces' is its answer to
\"which of these is not painted yet\"; a second tally maintained here
would be a second answer to the same question, and a progress display
whose two answers disagree is worse than none."
  (when (and (fboundp 'zettel-workspace-roster-tab-order)
             (fboundp 'zettel-workspace-open-progress-opening-workspaces))
    (let* ((tabs (zettel-workspace-roster-tab-order))
           (total (length tabs))
           (opening (seq-intersection
                     tabs (zettel-workspace-open-progress-opening-workspaces))))
      (when (and (> total 0) opening)
        (format "workspaces: opening %d/%d" (- total (length opening)) total)))))

(defun zettel-workspace-daemon--clear-lifecycle ()
  "Take a settled lifecycle note down and repaint."
  (setq zettel-workspace-daemon--lifecycle-timer nil
        zettel-workspace-daemon--lifecycle nil)
  (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
                    "elisp.daemon.lifecycle state=cleared")
  (zettel-workspace-daemon--refresh-segment))

(defun zettel-workspace-daemon--set-lifecycle (state)
  "Move the bring-up lifecycle to STATE, record it, and repaint.
A SETTLED state (`adopted', `ready') schedules its own clearing after
`zettel-workspace-daemon-build-status-display-seconds' -- an outcome is worth
saying and not worth keeping -- and any pending clear is cancelled first
so an earlier outcome's timer cannot wipe a later one's note."
  (when (timerp zettel-workspace-daemon--lifecycle-timer)
    (cancel-timer zettel-workspace-daemon--lifecycle-timer))
  (setq zettel-workspace-daemon--lifecycle-timer nil
        zettel-workspace-daemon--lifecycle state)
  (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
                    "elisp.daemon.lifecycle state={state}" :state state)
  (let ((line (cdr (assq state zettel-workspace-daemon--lifecycle-echo-lines))))
    (when line
      (zettel-workspace--phase-echo
       '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
       "{line}" :line line)))
  (when (memq state zettel-workspace-daemon--lifecycle-settled-states)
    (setq zettel-workspace-daemon--lifecycle-timer
          (run-with-timer zettel-workspace-daemon-build-status-display-seconds nil
                          #'zettel-workspace-daemon--clear-lifecycle)))
  (zettel-workspace-daemon--refresh-segment)
  state)

(defun zettel-workspace-daemon-on-link-up (&optional _conn)
  "Settle the bring-up lifecycle once the primary link stands.
Registered on `zettel-workspace-link-up-functions'.  Which outcome it is turns
on the same liveness question the provenance line asks: a daemon this
Emacs started is `ready', one it attached to is `adopted'."
  (zettel-workspace-daemon--set-lifecycle
   (if (zettel-workspace-daemon--spawned-here-p) 'ready 'adopted)))

(defun zettel-workspace-daemon-on-open-progress-change ()
  "Repaint the segment when open-progress.el's state moves.
Registered on `zettel-workspace-open-progress-change-functions', which is
open-progress.el's one publication of its own state.  The startup's
workspace lines are startup.el's, one per step the daemon reports."
  (zettel-workspace-daemon--refresh-segment))

(defun zettel-workspace-daemon--refresh-segment ()
  "Recompute `zettel-workspace-daemon-mode-line-segment' from the bring-up state.
Precedence: a standing failure outranks a running build, which outranks
the daemon's own bring-up lifecycle, which outranks the short-lived
\"just built\" note, which outranks the workspace bring-up count."
  (setq zettel-workspace-daemon-mode-line-segment
        (cond
         (zettel-workspace-daemon-launch-failure "daemon: launch failed")
         (zettel-workspace-daemon-build-failure "daemon: build failed")
         ((eq zettel-workspace-daemon--build-state 'building)
          "building Zettel stack\u2026")
         ((cdr (assq zettel-workspace-daemon--lifecycle
                     zettel-workspace-daemon--lifecycle-labels)))
         ((and (eq zettel-workspace-daemon--build-state 'built)
               zettel-workspace-daemon--build-duration)
          (format "Zettel stack built in %.1fs"
                  zettel-workspace-daemon--build-duration))
         ((zettel-workspace-daemon--workspace-bringup-label))))
  (zettel-workspace--log '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.segment segment={segment}"
                   :segment (prin1-to-string zettel-workspace-daemon-mode-line-segment))
  (force-mode-line-update t)
  ;; THE TAB-BAR CAVEAT (status.el): the tab-bar caches its render by string
  ;; equality, so a segment change that the mode line picks up can still
  ;; leave a tab-bar-hosted `global-mode-string' showing the old text.  Only
  ;; reached when a tab-bar is actually up.
  (when (and (bound-and-true-p tab-bar-mode)
             (fboundp 'zettel-workspace--force-tab-bar-redraw))
    (zettel-workspace--force-tab-bar-redraw))
  zettel-workspace-daemon-mode-line-segment)

(defun zettel-workspace-daemon--clear-build-status ()
  "Take the post-build status note down and repaint."
  (setq zettel-workspace-daemon--build-status-timer nil
        zettel-workspace-daemon--build-state nil
        zettel-workspace-daemon--build-duration nil)
  (zettel-workspace--log '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.build-status-cleared")
  (zettel-workspace-daemon--refresh-segment))

(defun zettel-workspace-daemon--set-build-status (state duration)
  "Report STATE (`building', `built' or nil) with DURATION in the mode line.
A `built' status schedules its own clearing; any pending clear timer is
cancelled first so two builds in a row cannot have the earlier one's
timer wipe the later one's status."
  (when (timerp zettel-workspace-daemon--build-status-timer)
    (cancel-timer zettel-workspace-daemon--build-status-timer))
  (setq zettel-workspace-daemon--build-status-timer nil
        zettel-workspace-daemon--build-state state
        zettel-workspace-daemon--build-duration duration)
  (when (eq state 'built)
    (setq zettel-workspace-daemon--build-status-timer
          (run-with-timer zettel-workspace-daemon-build-status-display-seconds nil
                          #'zettel-workspace-daemon--clear-build-status)))
  (zettel-workspace-daemon--refresh-segment))

(defun zettel-workspace-daemon-install-segment ()
  "Add the build-status segment to `global-mode-string', once."
  (let ((current (if (listp global-mode-string)
                     global-mode-string
                   (list global-mode-string))))
    (if (memq 'zettel-workspace-daemon-mode-line-segment current)
        (zettel-workspace--log '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.segment-already-installed")
      (setq global-mode-string
            (append current (list 'zettel-workspace-daemon-mode-line-segment)))
      (zettel-workspace--log '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.segment-installed"))))

;;;; ---- The build ----

(defconst zettel-workspace-daemon--default-build-targets '("shim" "webapp" "daemon" "lock" "vendor-holder")
  "The targets `bin/build-frontend.sh' builds when given none.
Mirrors the script's own default set; the elisp pre-check has to know
which artifacts a default run would cover in order to decide whether one
is worth starting at all.")

(defconst zettel-workspace-daemon--go-source-regexp "\\(?:\\.go\\|go\\.mod\\|go\\.sum\\)\\'"
  "Which files under a Go module count as its sources.")

(defconst zettel-workspace-daemon--build-target-specs
  (let ((root zettel-workspace--frontend-root)
        (cache-bin (expand-file-name "~/.cache/zettel/bin")))
    (cl-flet ((at (relative) (expand-file-name relative root)))
      (list
       (list "shim"
             :artifact (at "agent-shim/claude/shim/dist/main.js")
             :sources (list (at "agent-shim/claude/shim/src"))
             :files (list (at "agent-shim/claude/shim/package.json")
                          (at "agent-shim/claude/shim/tsconfig.json")
                          (at "agent-shim/claude/shim/build.mjs")))
       (list "webapp"
             :artifact (at "webapp/dist/index.html")
             :sources (list (at "webapp/src"))
             :files (list (at "webapp/package.json")
                          (at "webapp/tsconfig.json")
                          (at "webapp/vite.config.ts")))
       (list "daemon"
             :artifact (at "daemon/bin/zettel")
             :sources (list (at "daemon") (at "agent-shim/logging/go")
                            (at "proto/gen/go") (at "proto/helpers/go"))
             :match zettel-workspace-daemon--go-source-regexp)
       (list "store"
             :artifact (expand-file-name "shim-store" cache-bin)
             :sources (list (at "agent-shim/shim-store") (at "agent-shim/wire")
                            (at "agent-shim/logging/go") (at "proto/gen/go"))
             :match zettel-workspace-daemon--go-source-regexp)
       (list "sidecar"
             :artifact (expand-file-name "shim-claude-sidecar" cache-bin)
             :sources (list (at "agent-shim/claude/shim-sidecar") (at "agent-shim/wire")
                            (at "agent-shim/logging/go") (at "proto/gen/go")
                            (at "proto/helpers/go"))
             :match zettel-workspace-daemon--go-source-regexp)
       ;; The shim spawns this for every kernel claim and refuses to start a
       ;; session without it, which is why it is in the DEFAULT target set
       ;; while the two launchd services are not.  It reads no proto.
       (list "lock"
             :artifact (expand-file-name "shim-lock" cache-bin)
             :sources (list (at "agent-shim/shim-lock") (at "agent-shim/logging/go"))
             :match zettel-workspace-daemon--go-source-regexp)
       ;; The shim holds every vendor child with this one, so it is a default
       ;; target for the same reason.
       (list "vendor-holder"
             :artifact (expand-file-name "vendor-holder" cache-bin)
             :sources (list (at "agent-shim/vendor-holder") (at "agent-shim/logging/go"))
             :match zettel-workspace-daemon--go-source-regexp))))
  "Per-target artifact and source set, mirroring `bin/build-frontend.sh'.

WHY A SECOND COPY OF THE STALENESS QUESTION.  The script owns staleness
and remains the authority INSIDE a build — it still re-decides every
target and skips the fresh ones.  This spec only answers the cheaper
question the script cannot answer without being started: is starting it
worth a subprocess at all?  On a fresh tree the script costs seconds of
`npm'/`go' startup to conclude nothing changed, and Emacs used to pay
that on every boot.")

(defun zettel-workspace-daemon--target-stale-p (spec)
  "Return non-nil when SPEC's artifact is missing or older than its sources."
  (let* ((plist (cdr spec))
         (artifact (plist-get plist :artifact))
         (artifact-mtime (zettel-workspace--frontend-file-mtime artifact)))
    (if (null artifact-mtime)
        t
      (let ((newest 0)
            (sources (append (plist-get plist :files)
                             (apply #'append
                                    (mapcar (lambda (dir)
                                              (zettel-workspace--frontend-source-files
                                               dir (plist-get plist :match)))
                                            (plist-get plist :sources))))))
        (dolist (file sources)
          (let ((mtime (zettel-workspace--frontend-file-mtime file)))
            (when (and mtime (> mtime newest))
              (setq newest mtime))))
        ;; `>=' and not `>': the script uses the same comparison, and a
        ;; source written in the same second as the artifact is a source the
        ;; build may not have seen.
        (>= newest artifact-mtime)))))

(defun zettel-workspace-daemon--stale-targets (targets)
  "Return the subset of TARGETS needing a build; nil for TARGETS's default set.
An UNKNOWN target name is reported stale: a target this spec cannot
reason about must never be silently skipped."
  (seq-filter
   (lambda (name)
     (let ((spec (assoc name zettel-workspace-daemon--build-target-specs)))
       (if (null spec)
           (progn
             (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.build-target-unknown target={target}" :target (prin1-to-string name))
             t)
         (zettel-workspace-daemon--target-stale-p spec))))
   (or targets zettel-workspace-daemon--default-build-targets)))

(defun zettel-workspace-daemon--build-finished (exit-code)
  "Settle the running build with EXIT-CODE and answer every waiting caller."
  (let* ((duration (- (float-time) (or zettel-workspace-daemon--build-started (float-time))))
         (output (with-current-buffer (get-buffer-create zettel-workspace-daemon-build-buffer)
                   (string-trim-right (buffer-string))))
         (labels zettel-workspace-daemon--build-labels)
         (targets zettel-workspace-daemon--build-target-names)
         (continuations (nreverse zettel-workspace-daemon--build-continuations))
         (detail (unless (eq exit-code 0)
                   (format "build failed (exit %s) — see %s"
                           exit-code zettel-workspace-daemon-build-buffer))))
    (setq zettel-workspace-daemon--build-in-flight nil
          zettel-workspace-daemon--build-process nil
          zettel-workspace-daemon--build-continuations nil
          zettel-workspace-daemon--build-started nil
          zettel-workspace-daemon--build-labels nil
          zettel-workspace-daemon--build-target-names nil)
    (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.build script={script} targets={targets} exit={exit} output={output}"
                      :script (prin1-to-string zettel-workspace-daemon-build-script) :targets (prin1-to-string (or targets 'default)) :exit (prin1-to-string exit-code)
                      :output (if (string-empty-p output) "<empty>" output))
    (if detail
        (zettel-workspace-daemon--set-build-status nil nil)
      (zettel-workspace--info
       '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
       "elisp.daemon.built what={what} seconds={seconds}" :what (cdr labels) :seconds (format "%.1f" duration))
      (zettel-workspace--phase-echo
       '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
       "daemon built.")
      (zettel-workspace-daemon--set-build-status 'built duration))
    (dolist (continuation continuations)
      (funcall continuation detail))))

(defun zettel-workspace-daemon--build (targets continuation)
  "Build TARGETS if stale, then call CONTINUATION with nil or a failure detail.
TARGETS is a list of build-script target names, or nil for the script's
own default set (the whole stack).

ASYNCHRONOUS.  CONTINUATION runs from the build process's sentinel, and
SYNCHRONOUSLY on the two paths that start no process at all: a missing
script, and a tree where nothing is stale.

COALESCING.  A request arriving while a build runs joins that build
instead of starting a second one; both continuations settle together.

A failure is SURFACED and not retried: the capture buffer is shown, the
mode-line segment is raised, and the interactive ensure is the retry."
  (let* ((running-label (if targets (string-join targets "/") "the stack"))
         (done-label (if targets (string-join targets "/") "stack")))
    (cond
     ((not (zettel-workspace--frontend-artifact-exists-p zettel-workspace-daemon-build-script))
      (let ((detail (format "build script not found: %s" zettel-workspace-daemon-build-script)))
        (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.build-script-missing script={script}"
                           :script (prin1-to-string zettel-workspace-daemon-build-script))
        (funcall continuation detail)))
     (zettel-workspace-daemon--build-in-flight
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.build-coalesced targets={targets}"
                        :targets (prin1-to-string (or targets 'default)))
      (push continuation zettel-workspace-daemon--build-continuations))
     ((null (zettel-workspace-daemon--stale-targets targets))
      ;; Nothing moved, so nothing is spawned: the script's own check would
      ;; reach the same verdict, after paying a subprocess to do it.
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.build-skipped-fresh targets={targets}"
                        :targets (prin1-to-string (or targets 'default)))
      (funcall continuation nil))
     (t
      (with-current-buffer (get-buffer-create zettel-workspace-daemon-build-buffer)
        (erase-buffer))
      (zettel-workspace--info
       '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
       "elisp.daemon.building what={what}" :what running-label)
      (zettel-workspace--phase-echo
       '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
       "building the daemon\u2026")
      (setq zettel-workspace-daemon--build-in-flight t
            zettel-workspace-daemon--build-continuations (list continuation)
            zettel-workspace-daemon--build-started (float-time)
            zettel-workspace-daemon--build-labels (cons running-label done-label)
            zettel-workspace-daemon--build-target-names targets)
      (zettel-workspace-daemon--set-build-status 'building nil)
      ;; A signal out of the spawn must not leave the in-flight guard raised:
      ;; a stuck guard would coalesce every later build onto a process that
      ;; never existed.  The signal itself is re-raised, never swallowed.
      (let ((process (condition-case err
                         (zettel-workspace--frontend-run-build-script
                          (cons zettel-workspace-daemon-build-script targets)
                          #'zettel-workspace-daemon--build-finished)
                       (error
                        (setq zettel-workspace-daemon--build-in-flight nil
                              zettel-workspace-daemon--build-continuations nil)
                        (zettel-workspace-daemon--set-build-status nil nil)
                        (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.build-spawn-failed error={error}" :error (prin1-to-string err))
                        (signal (car err) (cdr err))))))
        ;; Only when the build is still running: a stub (or a process that
        ;; exited before this returned) may already have settled it.
        (when zettel-workspace-daemon--build-in-flight
          (setq zettel-workspace-daemon--build-process process)))))))

(defun zettel-workspace-daemon--report-build-failure (detail)
  "Surface build failure DETAIL: the buffer, a WARNING, an echo, the segment."
  (setq zettel-workspace-daemon-build-failure detail)
  (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.build-failed detail={detail}" :detail detail)
  (zettel-workspace-popup-show (get-buffer-create zettel-workspace-daemon-build-buffer))
  ;; ONE CALL, NOT A LOG PLUS A BARE `message'.  The echo goes out through
  ;; the module's own logging function in echo mode, so the line the user
  ;; reads is the line the log file carries.  A FAILURE is deliberately not
  ;; behind the minibuffer guard `zettel-workspace--phase-echo' applies to
  ;; progress: a build that did not happen is worth interrupting for.
  ;; THE SLUG IS STATIC: a template whose leading word is the placeholder
  ;; records the formatted detail as its operation (log-site.el, "the slug
  ;; names what the record is about"), so every such failure was its own
  ;; operation (2026-12-14: `zettel.the-daemon-is-crash-looping-...').
  (zettel-workspace--backend-phase
   '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
   "build failure: {detail}" :detail detail)
  (zettel-workspace-daemon--refresh-segment))

(defun zettel-workspace-daemon--report-launch-failure (detail)
  "Surface launch failure DETAIL: an error line, an echo, the segment.
LOUD BY CONTRACT.  The failures this reports — a missing account root, a
daemon that exits before it publishes its address — used to show up only as
a status-2 log line followed by a thirty-second boot timeout, with every
verb afterwards failing on a nil connection."
  (setq zettel-workspace-daemon-launch-failure detail)
  (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.launch-failed detail={detail}" :detail detail)
  ;; Same one-call rule as the build failure above, and loud for the same
  ;; reason: a daemon that never launched is not progress chatter. The slug
  ;; is static for the reason the build failure's is.
  (zettel-workspace--backend-phase
   '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
   "launch failure: {detail}" :detail detail)
  (zettel-workspace-daemon--refresh-segment))

(defun zettel-workspace-daemon--clear-launch-failure ()
  "Clear a recorded launch failure and take its mode-line segment down."
  (when zettel-workspace-daemon-launch-failure
    (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.launch-failure-cleared")
    (setq zettel-workspace-daemon-launch-failure nil)
    (zettel-workspace-daemon--refresh-segment)))

(defun zettel-workspace-daemon--clear-build-failure ()
  "Clear a recorded build failure and take its mode-line segment down."
  (when zettel-workspace-daemon-build-failure
    (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.build-failure-cleared")
    (setq zettel-workspace-daemon-build-failure nil)
    (zettel-workspace-daemon--refresh-segment)))

;;;; ---- The probe ----

(defun zettel-workspace-daemon--probe (address on-answer on-silence)
  "Ask `DaemonHealth' at ADDRESS over a FRESH connection.
ON-ANSWER receives the decoded verdict plist `(:arm :healthy | :unhealthy
:value V)', or nil when the daemon answered with an error arm — ANY
answer proves a daemon is there.  ON-SILENCE receives the transport
failure detail, which is the only evidence that nobody is listening.  The
probe connection is closed on both paths: it exists to ask one question."
  (let ((conn (zettel-workspace-connect-open address)))
    (cl-labels
        ((finish (fn arg)
           (zettel-workspace-connect-close conn)
           (funcall fn arg)))
      (zettel-workspace-rpc-daemon-health
       conn nil
       :timeout zettel-workspace-daemon-health-timeout-seconds
       :on-response
       (lambda (response)
         (pcase (plist-get response :arm)
           (:success (finish on-answer (plist-get response :value)))
           (:error
            ;; A daemon that REFUSES the health question still answered it:
            ;; something is serving on that address, so it is adopted.
            (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.health-error address={address} error={error}"
                              :address (prin1-to-string address) :error (prin1-to-string (plist-get response :value)))
            (finish on-answer nil))
           (arm
            (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.health-unknown-arm address={address} arm={arm}"
                               :address (prin1-to-string address) :arm (prin1-to-string arm))
            (finish on-answer nil))))
       :on-failure
       (lambda (detail) (finish on-silence detail))))))

(defun zettel-workspace-daemon-observe-identity (conn on-answer on-failure)
  "Ask CONN which daemon process serves it.
ON-ANSWER receives `zettel.v1.DaemonIdentity' as a plist, or nil when
the answering daemon predates that response field.  ON-FAILURE receives a
diagnostic when the question could not be answered.  The compatibility nil
is an explicit wire-version fact; callers deciding restart completion must
require the replacement to state a valid identity."
  (unless (and (functionp on-answer) (functionp on-failure))
    (zettel-workspace--fatal '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
                       "elisp.daemon.observe-identity needs callable continuations"))
  (if (null conn)
      (let ((detail "no daemon link is available"))
        (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
                           "elisp.daemon.identity-unavailable reason=no-link")
        (funcall on-failure detail))
    (zettel-workspace--log '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
                     "elisp.daemon.identity-request conn={conn}" :conn (prin1-to-string conn))
    (zettel-workspace-rpc-daemon-health
     conn nil
     :timeout zettel-workspace-daemon-health-timeout-seconds
     :on-response
     (lambda (response)
       (pcase (plist-get response :arm)
         (:success
          (let* ((verdict (plist-get response :value))
                 (identity (plist-get verdict :identity)))
            (if (and identity
                     (or (not (stringp (plist-get identity :instance-id)))
                         (string-empty-p (plist-get identity :instance-id))
                         (not (integerp (plist-get identity :pid)))
                         (<= (plist-get identity :pid) 0)))
                (let ((detail (format "daemon returned an invalid process identity: %S"
                                      identity)))
                  (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
                                     "elisp.daemon.identity-invalid identity={identity}" :identity (prin1-to-string identity))
                  (funcall on-failure detail))
              (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
                                "elisp.daemon.identity-observed instance={instance} pid={pid} build-sha={build_sha} legacy={legacy}"
                                :instance (prin1-to-string (plist-get identity :instance-id))
                                :pid (prin1-to-string (plist-get identity :pid))
                                :build_sha (prin1-to-string (plist-get identity :build-sha))
                                :legacy (if identity "nil" "t"))
              (funcall on-answer identity))))
         (:error
          (let ((detail (format "daemon refused the identity health query: %S"
                                (plist-get response :value))))
            (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
                               "elisp.daemon.identity-refused error={error}"
                               :error (prin1-to-string (plist-get response :value)))
            (funcall on-failure detail)))
         (arm
          (let ((detail (format "daemon returned unknown health arm %S" arm)))
            (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
                               "elisp.daemon.identity-unknown-arm arm={arm}" :arm (prin1-to-string arm))
            (funcall on-failure detail)))))
     :on-failure
     (lambda (detail)
       (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
                          "elisp.daemon.identity-failed detail={detail}" :detail (prin1-to-string detail))
       (funcall on-failure (format "daemon identity query failed: %S" detail))))))

(defun zettel-workspace-daemon--render-health (address faults)
  "Write the adopted daemon at ADDRESS and its FAULTS into the health buffer."
  (with-current-buffer (get-buffer-create "*zettel-workspace-health*")
    (goto-char (point-max))
    (insert (format "\ndaemon %s: UNHEALTHY (%d fault(s))\n" address (length faults)))
    (dolist (fault faults)
      (insert (format "  - %s\n" (plist-get fault :detail))))))

(defun zettel-workspace-daemon--spawned-here-p ()
  "Return non-nil when the daemon THIS Emacs spawned is still running.
Nil is the ordinary answer: Emacs adopts whatever answers, and the one
process it started itself is the only daemon that is its own."
  (and zettel-workspace--frontend-daemon-process
       (process-live-p zettel-workspace--frontend-daemon-process)
       t))

(defun zettel-workspace-daemon--report-provenance (address)
  "Record whose daemon the adopted one at ADDRESS is.
A FOREIGN daemon — one this Emacs did not spawn — is the normal
cold-start outcome and not a fault, but which daemon a session attached
to is the first thing anyone reading the log needs, so it is STATED
rather than inferred from the absence of a start line."
  ;; BOTH bring-up paths pass through here with an address in hand -- the
  ;; adopt path from the probe verdict and the cold start from the boot
  ;; wait -- so this is the one place the lifecycle can learn that an
  ;; address exists without either path having to remember to say so.
  (unless (zettel-workspace-daemon--spawned-here-p)
    (zettel-workspace--phase-echo
     '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
     "found a running daemon."))
  (zettel-workspace-daemon--set-lifecycle 'linking)
  (if (zettel-workspace-daemon--spawned-here-p)
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.own-adopted address={address}" :address (prin1-to-string address))
    (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.foreign-adopted address={address}" :address (prin1-to-string address))))

(defun zettel-workspace-daemon--report-verdict (address verdict)
  "Log the adopted daemon at ADDRESS and surface VERDICT's faults, if any."
  (zettel-workspace-daemon--report-provenance address)
  (pcase (plist-get verdict :arm)
    (:healthy
     (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.adopted address={address} health=healthy" :address (prin1-to-string address)))
    (:unhealthy
     (let ((faults (plist-get (plist-get verdict :value) :faults)))
       (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.adopted-unhealthy address={address} faults={faults}"
                         :address (prin1-to-string address) :faults (length faults))
       (zettel-workspace-daemon--render-health address faults)))
    (_
     (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.adopted address={address} health=unstated" :address (prin1-to-string address)))))

;;;; ---- The boot wait ----

(defun zettel-workspace-daemon--cancel-boot-wait ()
  "Cancel any pending boot poll and forget its continuation."
  (when (timerp zettel-workspace-daemon--boot-timer)
    (cancel-timer zettel-workspace-daemon--boot-timer))
  (setq zettel-workspace-daemon--boot-timer nil
        zettel-workspace-daemon--boot-deadline nil
        zettel-workspace-daemon--boot-process nil
        zettel-workspace-daemon--boot-rejected-pid nil
        zettel-workspace-daemon--boot-rejection-logged nil
        zettel-workspace-daemon--boot-continuation nil))

(defun zettel-workspace-daemon--boot-rejected-p (pid)
  "Return non-nil when an advertisement naming PID is the one this wait refuses.
PID is the advertisement's advertiser pid, nil when it names none."
  (let ((rejected zettel-workspace-daemon--boot-rejected-pid))
    (cond
     ((null rejected) nil)
     ((eq rejected 'pid-less) (null pid))
     (t (eql pid rejected)))))

(defun zettel-workspace-daemon--await-address (on-ready &optional process rejected-pid)
  "Poll `daemon.addr=' until it appears, then call ON-READY with the address.
ON-READY receives nil when the boot timeout elapses first.  A TIMER poll,
never a sleep: the daemon writes its address atomically when it is ready
to serve, so the file='s appearance IS readiness and nothing else has to
be probed.

PROCESS is the daemon THIS Emacs spawned, when there is one.  A process
that EXITS ends the wait at once, with the tail of its run log: a daemon
that died is never going to publish an address, and waiting out the full
timeout to say so buries the reason it died.

REJECTED-PID is the advertiser this ensure already judged stale: its pid,
or `pid-less' for a legacy file that names none.  An advertisement by that
advertiser is never readiness, whatever address it names; one by any other
pid is, even at the same address.  See
`zettel-workspace-daemon--boot-rejected-pid'."
  (zettel-workspace-daemon--cancel-boot-wait)
  (setq zettel-workspace-daemon--boot-deadline
        (+ (float-time) zettel-workspace-daemon-boot-timeout-seconds)
        zettel-workspace-daemon--boot-process process
        zettel-workspace-daemon--boot-rejected-pid rejected-pid
        zettel-workspace-daemon--boot-rejection-logged nil
        zettel-workspace-daemon--boot-continuation on-ready)
  (zettel-workspace-daemon--boot-tick))

(defun zettel-workspace-daemon--boot-tick ()
  "One poll of the boot wait: the timer's whole body.
Named and argument-free so a test drives the wait by calling it, with no
dependence on the scheduler and no sleep anywhere."
  (setq zettel-workspace-daemon--boot-timer nil)
  (let* ((read (condition-case err
                   (zettel-workspace-connect-read-daemon-addr)
                 (error
                  (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.boot-addr-unreadable error={error}" :error (prin1-to-string err))
                  nil)))
         ;; THE ADVERTISER'S PID IS THE IDENTITY, read only when a rejection
         ;; stands.  An unreadable pid cannot be told from the rejected one,
         ;; so it is not readiness this tick (the next tick reads again).
         (pid (and read zettel-workspace-daemon--boot-rejected-pid
                   (condition-case err
                       (list (zettel-workspace-connect-read-daemon-addr-pid))
                     (error
                      (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.boot-addr-pid-unreadable error={error}" :error (prin1-to-string err))
                      :unreadable))))
         (rejected (and read zettel-workspace-daemon--boot-rejected-pid
                        (or (eq pid :unreadable)
                            (zettel-workspace-daemon--boot-rejected-p (car pid)))))
         (address (and (not rejected) read))
         (on-ready zettel-workspace-daemon--boot-continuation)
         (deadline (or zettel-workspace-daemon--boot-deadline 0)))
    (when (and rejected (consp pid) (not zettel-workspace-daemon--boot-rejection-logged))
      (setq zettel-workspace-daemon--boot-rejection-logged t)
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
                        "elisp.daemon.boot-addr-rejected address={address} pid={pid} reason=already-judged-stale"
                        :address (prin1-to-string read) :pid (prin1-to-string (car pid))))
    (cond
     (address
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.booted address={address}" :address (prin1-to-string address))
      (zettel-workspace-daemon--cancel-boot-wait)
      (when on-ready (funcall on-ready address)))
     ((zettel-workspace-daemon--exited-p zettel-workspace-daemon--boot-process)
      (let ((status (process-exit-status zettel-workspace-daemon--boot-process))
            (tail (zettel-workspace--frontend-run-log-tail))
            ;; BOTH TAILS, because the spawn is detached: a daemon that
            ;; died before its own logger stood up wrote nothing to the run
            ;; log, and what it did say went to the stdio log the detacher
            ;; redirects into rather than to a buffer in this Emacs.
            (stdio (zettel-workspace--frontend-stdio-log-tail)))
        (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.boot-exited status={status} run-log={run_log} stdio-log={stdio_log}"
                           :status (prin1-to-string status) :run_log tail :stdio_log stdio)
        (zettel-workspace-daemon--cancel-boot-wait)
        (zettel-workspace-daemon--report-launch-failure
         (format "the daemon exited (status %s) before it published its address: %s"
                 status tail)))
      (when on-ready (funcall on-ready nil)))
     ((>= (float-time) deadline)
      (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.boot-timeout seconds={seconds} file={file}"
                         :seconds (format "%.1f" zettel-workspace-daemon-boot-timeout-seconds)
                         :file (prin1-to-string (zettel-workspace-connect-daemon-addr-file)))
      (zettel-workspace-daemon--cancel-boot-wait)
      (when on-ready (funcall on-ready nil)))
     (t
      (zettel-workspace--log '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.boot-waiting remaining={remaining}"
                       :remaining (format "%.3f" (- deadline (float-time))))
      (setq zettel-workspace-daemon--boot-timer
            (run-with-timer zettel-workspace-daemon-boot-poll-interval-seconds nil
                            #'zettel-workspace-daemon--boot-tick))))))

(defun zettel-workspace-daemon--cancel-departure-wait ()
  "Cancel any pending departure poll and forget its continuation."
  (when (timerp zettel-workspace-daemon--departure-timer)
    (cancel-timer zettel-workspace-daemon--departure-timer))
  (setq zettel-workspace-daemon--departure-timer nil
        zettel-workspace-daemon--departure-deadline nil
        zettel-workspace-daemon--departure-continuation nil))

(defconst zettel-workspace-daemon--claim-free-status 0
  "The probe\='s exit status for a boot claim NOBODY holds.
Mirrors the daemon\='s own `exitSuccess\='.")

(defconst zettel-workspace-daemon--claim-held-status 3
  "The probe\='s exit status for a boot claim a live process holds.
Mirrors the daemon\='s own `exitClaimLost\='.")

(defun zettel-workspace-daemon--boot-claim-state ()
  "Return `free\=', `held\=' or `undecided\=' for this state root\='s boot claim.

THE BOOT CLAIM IS WHAT \"THE PREVIOUS DAEMON IS GONE\" MEANS.  The daemon
withdraws `daemon.addr\=' at the START of its shutdown so a client
forwarding during shutdown finds no address; the claim -- an exclusive
kernel lock on `daemon.lock\=' -- is released only when the process
actually ends.  So the address file going away says nothing about
whether a daemon is still there, and only the claim does.

AN UNDECIDABLE CLAIM IS NOT A FREE ONE.  A probe that could not run, or
that answered anything the daemon does not define, is reported as
`undecided\=' and WARNED about; a caller that treated it as departure
would be doing exactly what this function exists to prevent."
  (let* ((binary (car zettel-workspace-daemon-command))
         (state-dir (directory-file-name (zettel-workspace--global-state-dir)))
         (outcome (condition-case err
                      (cons :status
                            (zettel-workspace--frontend-probe-boot-claim binary state-dir))
                    (error (cons :error err))))
         (status (and (eq (car outcome) :status) (cdr outcome))))
    (cond
     ((eql status zettel-workspace-daemon--claim-free-status) 'free)
     ((eql status zettel-workspace-daemon--claim-held-status) 'held)
     (t
      (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.claim-probe-undecided outcome={outcome} binary={binary} state-dir={state_dir}"
                        :outcome (prin1-to-string outcome) :binary (prin1-to-string binary) :state_dir (prin1-to-string state-dir))
      'undecided))))

(defun zettel-workspace-daemon--await-departure (on-gone)
  "Poll until the stopped daemon releases the BOOT CLAIM, then call ON-GONE.
ON-GONE receives non-nil when the claim came free and nil when the wait
timed out with it still held or undecidable.  A TIMER poll, never a
sleep, and the mirror image of `zettel-workspace-daemon--await-address\='.

IT IS THE CLAIM, NOT `daemon.addr\=', THAT SAYS THE DAEMON IS GONE.  The
address is withdrawn at the start of the daemon\='s shutdown and the claim
is held until its process ends, so a wait keyed on the address reported
departure into a window where the outgoing daemon was still holding the
claim -- and the replacement Emacs then spawned lost the claim to it and
exited, leaving no daemon at all (2026-09-12)."
  (zettel-workspace-daemon--cancel-departure-wait)
  (setq zettel-workspace-daemon--departure-deadline
        (+ (float-time) zettel-workspace-daemon-boot-timeout-seconds)
        zettel-workspace-daemon--departure-continuation on-gone)
  (zettel-workspace-daemon--departure-tick))

(defun zettel-workspace-daemon--departure-tick ()
  "One poll of the departure wait: the timer\='s whole body.
Named and argument-free so a test drives the wait by calling it, with no
dependence on the scheduler and no sleep anywhere.

The DECISION is the boot claim; the address is carried alongside it as
diagnosis only, so a timeout still names the address the departing
daemon left standing."
  (setq zettel-workspace-daemon--departure-timer nil)
  (let ((claim (zettel-workspace-daemon--boot-claim-state))
        (address (condition-case err
                     (zettel-workspace-connect-read-daemon-addr)
                   (error
                    (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.departure-addr-unreadable error={error}" :error (prin1-to-string err))
                    nil)))
        (on-gone zettel-workspace-daemon--departure-continuation)
        (deadline (or zettel-workspace-daemon--departure-deadline 0)))
    (cond
     ((eq claim 'free)
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.departed address={address}" :address (prin1-to-string address))
      (zettel-workspace-daemon--cancel-departure-wait)
      (when on-gone (funcall on-gone t)))
     ((>= (float-time) deadline)
      (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.departure-timeout seconds={seconds} claim={claim} address={address} file={file}"
                        :seconds (format "%.1f" zettel-workspace-daemon-boot-timeout-seconds) :claim (prin1-to-string claim) :address (prin1-to-string address)
                        :file (prin1-to-string (zettel-workspace-connect-daemon-addr-file)))
      (zettel-workspace-daemon--cancel-departure-wait)
      (when on-gone (funcall on-gone nil)))
     (t
      (zettel-workspace--log '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.departure-waiting claim={claim} address={address} remaining={remaining}"
                       :claim (prin1-to-string claim) :address (prin1-to-string address) :remaining (format "%.3f" (- deadline (float-time))))
      (setq zettel-workspace-daemon--departure-timer
            (run-with-timer zettel-workspace-daemon-boot-poll-interval-seconds nil
                            #'zettel-workspace-daemon--departure-tick))))))

;;;; ---- The start ----

(defun zettel-workspace-daemon--sentinel (proc event)
  "Record the daemon PROC's EVENT.  Emacs supervises, it does not restart.
Everything after boot is the daemon's own blue-green rollout, so a daemon
that exits is a fact to record — daemon-link.el's reconnect is what
notices and recovers.

Runs under `zettel-workspace--with-deferred-quit\', which this sentinel had
before the overhaul refactor dropped it.  A `C-g\' between recording the
exit and forgetting the process leaves Emacs believing it owns a live
daemon (and its own address) after that daemon died.  Atomicity is
the whole reason: Emacs already binds `inhibit-quit\' around sentinels,
so the guard adds the record of the deferral and the handing on of the
flag, not the protection itself."
  (unless (process-live-p proc)
    (zettel-workspace--with-deferred-quit "daemon-sentinel"
      (zettel-workspace-daemon--record-exit proc event))))

(defvar zettel-workspace-daemon--exit-requested nil
  "The daemon this editor has asked to shut down, or nil for none.
Set where the request is issued (`zettel-workspace-frontend-daemon-stop\'), which
every restart path goes through, and consumed by
`zettel-workspace-daemon--record-exit\'.

IT NAMES THE PROCESS, NOT MERELY THE FACT.  It holds the process object the
order was given to when this Emacs spawned that daemon, and t when there was
no process object to name (an adopted daemon).  Naming the addressee is what
keeps an order given to one daemon from excusing the departure of its
successor, and it has to be identity rather than a blanket clear on spawn:
`zettel-workspace-daemon--await-departure\' keys on the BOOT CLAIM, which the
kernel releases the instant the old process ends, while Emacs runs that
process\='s sentinel later.  So the restart\='s ensure spawns, and the
predecessor\='s sentinel only then fires.  A clear at the spawn wiped the
order before the exit it excused was ever recorded, and two orderly
restarts (ordered by the deploy script the daemon\='s own Deploy has since
replaced) were logged as unrequested exits at WARN (2026-09-13).  A t is
still cleared on spawn: it names nobody, so it could otherwise excuse the
new daemon.")

(defvar zettel-workspace-daemon--announced-departure nil
  "The daemon process whose link carried its own planned ending, or nil.
Set by `zettel-workspace-daemon-on-link-down' when the daemon THIS Emacs
spawned announced its ending and its link went down planned, and read by
`zettel-workspace-daemon--record-exit': the clean exit that follows is that
announced stand-down arriving.  It names the PROCESS, so it can excuse
that daemon\='s exit and nothing else.")

(defvar zettel-workspace-daemon--handed-over nil
  "The daemon process THIS Emacs spawned whose handover completed, or nil.
Set by `zettel-workspace-daemon-on-link-promote' when the link promotes the
successor off that daemon's connection, and read by
`zettel-workspace-daemon--record-exit'.  The promotion clears the successor slot
BEFORE the outgoing daemon's sentinel runs (measured 2026-10-06: promoted
at .174, exited at .177), so the slot no longer says the exit is the
handover's; this does.  It names the PROCESS, so it excuses that one exit.")

(defvar zettel-workspace-daemon--parked-exit nil
  "A clean, unasked exit whose level waits on the link\='s verdict, or nil.
Shape: `(:proc PROC :status STATUS :event EVENT :address ADDRESS)'.

THE SENTINEL CAN OUTRUN THE ANNOUNCEMENT.  The daemon writes its planned
ending on its `WatchDaemon' stream before it exits, but Emacs reads its
processes in no fixed order, and the exit\='s sentinel routinely runs
first (measured 2026-10-03T13:36:34: the exit at .071, the stream\='s
ending at .076).  An exit of the daemon the link still stands on is
therefore PARKED, and the link\='s down edge -- which that dead daemon\='s
connection is structurally owed, after every byte it wrote -- decides it:
INFO when the ending was announced, WARN when it was not.")

;; Every daemon exit is recorded with the one template
;; "elisp.daemon.exited status={status} event={event} requested={requested}",
;; whatever its level.  One template keeps every exit under a single
;; operation name, so a harvest groups a requested exit with an unrequested
;; one and the LEVEL is what separates them; `requested=' says which this was.

(defun zettel-workspace-daemon--record-exit (proc event)
  "Record PROC's EVENT and release the daemon this Emacs spawned.
The quit-guarded critical section of `zettel-workspace-daemon--sentinel\',
named separately so the guard has a body to wrap and a test can drive the
recording without a process death.

THE LEVEL FOLLOWS WHO ASKED.  A daemon exit is not one fact:

  - AN EXIT THIS EDITOR ASKED FOR is the requested outcome arriving.  Every
    backend restart this editor orders goes through
    `zettel-workspace-frontend-daemon-stop\', and the exit that follows was the
    point of the exercise — recorded at INFO.  (A deploy is the daemon\='s
    own: its Deploy replaces a stale daemon by a blue-green handover, never
    through this stop.)  Warning about it put a `WARNING:\' line in
    *Messages* twice in one morning for two orderly restarts, which is the
    log crying wolf about its own instruction being obeyed.

  - AN EXIT THE DAEMON ANNOUNCED is its own planned stand-down arriving:
    its `WatchDaemon' stream carried the ending (a bounce, an operator\='s
    `UpdateShutdownSchedule{now}' from outside this editor) -- INFO,
    `requested=announced'.  The announcement and the exit reach Emacs in
    no fixed order, so an exit of the daemon the link still stands on is
    PARKED (`zettel-workspace-daemon--parked-exit') until the link\='s down edge
    says which it was.

  - AN EXIT NOBODY ASKED FOR AND NOBODY ANNOUNCED is the daemon leaving on
    its own.  A clean status still means work this editor believed was
    being served has stopped, so it stays a WARN; a non-zero status is the
    daemon reporting its own failure, and that is an ERROR, announced or
    not.

The request is CONSUMED here, so it excuses exactly the one exit it
ordered and the next unrequested departure is heard in full."
  (let* ((status (process-exit-status proc))
         (order zettel-workspace-daemon--exit-requested)
         (requested (or (eq order t) (eq order proc)))
         ;; A HANDOVER IS THE DAEMON'S OWN ANNOUNCED DEPARTURE.  A rolling
         ;; deploy's outgoing daemon announces its successor, transfers every
         ;; workspace and exits -- routinely BEFORE its stream's end promotes
         ;; the successor here.  A clean exit while a successor stands or is
         ;; pending is that planned departure, recorded at INFO; it never
         ;; consumes an order given for some other daemon.
         (handover (and (not requested) (eql status 0)
                        (or (zettel-workspace-link-successor)
                            (zettel-workspace-link-successor-pending-p)
                            (eq zettel-workspace-daemon--handed-over proc))))
         (announced (and (not requested) (not handover) (eql status 0)
                         (eq zettel-workspace-daemon--announced-departure proc)))
         (linked-address (and (not requested) (not handover) (not announced)
                              (eql status 0)
                              (zettel-workspace-daemon--link-address-of proc)))
         (trimmed (string-trim (or event "")))
         (scope '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")))
    ;; CONSUMED ONLY BY ITS OWN ADDRESSEE.  An order standing for some other
    ;; daemon outlives this exit, so the departure it was given for is still
    ;; heard as requested when it arrives.
    (when requested (setq zettel-workspace-daemon--exit-requested nil))
    (when (eq zettel-workspace-daemon--announced-departure proc)
      (setq zettel-workspace-daemon--announced-departure nil))
    (when (eq zettel-workspace-daemon--handed-over proc)
      (setq zettel-workspace-daemon--handed-over nil))
    (let ((requested-as (cond (requested "t") (handover "handover") (announced "announced"))))
      (if (and (not requested-as) linked-address)
          (progn
            ;; A PARKED EXIT SUPERSEDES NONE: one already standing is decided
            ;; now, unannounced, rather than overwritten unheard.
            (zettel-workspace-daemon--flush-parked-exit "superseded")
            (setq zettel-workspace-daemon--parked-exit
                  (list :proc proc :status status :event trimmed :address linked-address))
            (zettel-workspace--log scope "elisp.daemon.exit-awaiting-link status={status} event={event} address={address}"
                             :status (prin1-to-string status) :event trimmed
                             :address (prin1-to-string linked-address)))
        ;; One template for every exit: the LEVEL tells them apart.
        (zettel-workspace--log-at (cond (requested-as 'info) ((eql status 0) 'warn) (t 'error))
                            scope "elisp.daemon.exited status={status} event={event} requested={requested}"
                            :status (prin1-to-string status) :event trimmed
                            :requested (or requested-as "nil")))))
  (when (eq proc zettel-workspace--frontend-daemon-process)
    (zettel-workspace-daemon--forget-own-addr (process-id proc))
    (setq zettel-workspace--frontend-daemon-process nil)))

(defun zettel-workspace-daemon--link-address-of (proc)
  "Return the address the live link stands on when it is PROC\='s, else nil.
Only the daemon this Emacs spawned has an address on record
\=(`zettel-workspace-daemon--own-address'), so only its exit can be matched to
the link that is about to tell how it ended."
  (let ((own zettel-workspace-daemon--own-address)
        (live (zettel-workspace-link-live)))
    (and own live
         (eq proc zettel-workspace--frontend-daemon-process)
         (equal (zettel-workspace-connect-connection-address live) own)
         own)))

(defun zettel-workspace-daemon--flush-parked-exit (why)
  "Record the parked exit, if any, as UNANNOUNCED, and forget it.
WHY names the edge that decided it without the link\='s word.  A parked
exit is never dropped: whatever ends its wait records it."
  (let ((parked zettel-workspace-daemon--parked-exit))
    (when parked
      (setq zettel-workspace-daemon--parked-exit nil)
      (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
                        "elisp.daemon.exited status={status} event={event} requested={requested} decided-by={decided_by}"
                        :status (prin1-to-string (plist-get parked :status))
                        :event (plist-get parked :event) :requested "nil" :decided_by why))))

(defun zettel-workspace-daemon-on-link-down (conn)
  "Decide a daemon exit by how the link on CONN went down.
Registered on `zettel-workspace-link-down-functions'.  A parked exit of the
daemon on CONN is recorded now: INFO when that daemon announced its
ending (`zettel-workspace-link-down-planned'), WARN when it did not.  With no
exit parked, an announced ending of the daemon THIS Emacs spawned is
remembered (`zettel-workspace-daemon--announced-departure'), so the exit its
sentinel reports later is heard as the plan it was."
  (let ((address (zettel-workspace-connect-connection-address conn))
        (parked zettel-workspace-daemon--parked-exit)
        (scope '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")))
    (cond
     ((and parked (equal address (plist-get parked :address)))
      (setq zettel-workspace-daemon--parked-exit nil)
      (zettel-workspace--log-at (if zettel-workspace-link-down-planned 'info 'warn)
                          scope "elisp.daemon.exited status={status} event={event} requested={requested}"
                          :status (prin1-to-string (plist-get parked :status))
                          :event (plist-get parked :event)
                          :requested (if zettel-workspace-link-down-planned "announced" "nil")))
     ((and zettel-workspace-link-down-planned
           zettel-workspace--frontend-daemon-process
           (equal address zettel-workspace-daemon--own-address))
      (setq zettel-workspace-daemon--announced-departure zettel-workspace--frontend-daemon-process)
      (zettel-workspace--log scope "elisp.daemon.departure-announced address={address}" :address (prin1-to-string address))))))

(defun zettel-workspace-daemon-on-link-promote (old _new)
  "Note that the daemon on OLD handed over, when it is the one THIS Emacs spawned.
Registered on `zettel-workspace-link-promote-functions'.  A promotion is the
handover completing: the outgoing daemon transferred everything and ended
its stream, so its exit is the plan.  An exit already PARKED on OLD's
address is decided now, at INFO; otherwise the process is remembered
\(`zettel-workspace-daemon--handed-over') for the sentinel that reports it."
  (let ((address (and old (zettel-workspace-connect-connection-address old)))
        (parked zettel-workspace-daemon--parked-exit)
        (scope '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")))
    (cond
     ((and parked address (equal address (plist-get parked :address)))
      (setq zettel-workspace-daemon--parked-exit nil)
      (zettel-workspace--info scope "elisp.daemon.exited status={status} event={event} requested={requested}"
                        :status (prin1-to-string (plist-get parked :status)) :event (plist-get parked :event) :requested "handover"))
     ((and address zettel-workspace--frontend-daemon-process
           (equal address zettel-workspace-daemon--own-address))
      (setq zettel-workspace-daemon--handed-over zettel-workspace--frontend-daemon-process)
      (zettel-workspace--info scope "elisp.daemon.handed-over address={address}" :address (prin1-to-string address))))))

(defun zettel-workspace-daemon--forget-own-addr (pid)
  "Forget the daemon THIS Emacs spawned, which exited; never remove its file.
PID is that daemon's process id.  A daemon that exits cleanly removes its
own file; one that is killed, or that dies, does not.

THE FILE IS LEFT because only a daemon writes or removes an advertisement
that names a pid.  The next daemon to boot replaces a standing predecessor
advertisement under the boot claim.  So a file naming PID is left, at INFO.
Nothing mistakes it for a live daemon: an advertisement whose pid is dead
is ABSENT to `zettel-workspace-daemon--begin', which spawns and has the boot
wait refuse that pid.

AN ADVERTISEMENT IS ITS ADVERTISER'S PID, NEVER ITS ADDRESS.  Every daemon
advertises the same shared address (the socket holder's), so a successor's
file names the same address as the daemon it replaced; matching on the
address deleted the successor's fresh advertisement when the old daemon
exited, and the successor stood down on its vanished state
\(2026-11-18 22:11).  A file naming another pid, or none, is kept too."
  (let ((own zettel-workspace-daemon--own-address)
        (scope '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")))
    (when own
      (let ((current (condition-case nil
                         (zettel-workspace-connect-read-daemon-addr)
                       (error nil)))
            (advertiser (condition-case nil
                            (zettel-workspace-connect-read-daemon-addr-pid)
                          (error nil))))
        (cond
         ((null current)
          (zettel-workspace--log scope "elisp.daemon.own-addr-already-gone address={address}" :address (prin1-to-string own)))
         ((and (integerp pid) (eql advertiser pid))
          ;; Single ownership: only a daemon removes a pid-naming file;
          ;; the next daemon's boot replaces it under the boot claim.
          (zettel-workspace--info scope
                            "elisp.daemon.own-addr-left address={address} pid={pid} file={file} reason=the-next-boot-replaces-it"
                            :address (prin1-to-string current) :pid (prin1-to-string pid) :file (prin1-to-string (zettel-workspace-connect-daemon-addr-file))))
         (t
          (zettel-workspace--info scope
                            "elisp.daemon.own-addr-kept own={own} own-pid={own_pid} current={current} advertiser-pid={advertiser_pid} reason=another-advertiser"
                            :own (prin1-to-string own) :own_pid (prin1-to-string pid) :current (prin1-to-string current) :advertiser_pid (prin1-to-string advertiser)))))
      (setq zettel-workspace-daemon--own-address nil))))

(defun zettel-workspace-daemon--exited-p (proc)
  "Return non-nil when PROC is a real process that is no longer live.
A NON-PROCESS IS NOT AN EXIT: the spawn wrapper is stubbable, so anything
that is not a process object is a stand-in that has said nothing about
whether a daemon died."
  (and (processp proc) (not (process-live-p proc))))

(defconst zettel-workspace-daemon--required-config-flags
  '(("--default-config-dir" . zettel-workspace-daemon-default-config-dir)
    ("--multi-repo-config-dir" . zettel-workspace-daemon-multi-repo-config-dir))
  "The account-root flags the daemon takes, as (FLAG . VARIABLE).
The default root is non-negotiable, and the work root is required while
`zettel-workspace-daemon-multi-repo-root\=' names a work directory
\(`zettel-workspace-daemon--config-flag-required-p\='): the daemon\='s account
resolver refuses to build without them, and the process exits 2 before
it serves.  A work root that is not required and not set is no flag.")

(defun zettel-workspace-daemon--config-flag-required-p (variable)
  "Non-nil when the account-root flag of VARIABLE must have a value.
The work root is required only while a work directory is named, as the
daemon\='s `account.Roots.Validate\=' requires it."
  (or (not (eq variable 'zettel-workspace-daemon-multi-repo-config-dir))
      (zettel-workspace-daemon--config-value 'zettel-workspace-daemon-multi-repo-root)))

(defun zettel-workspace-daemon--config-value (symbol)
  "SYMBOL\='s config-root value, expanded, or nil when it is empty."
  (let ((value (symbol-value symbol)))
    (and (stringp value)
         (not (string-empty-p (string-trim value)))
         (expand-file-name (string-trim value)))))

(defun zettel-workspace-daemon--missing-config-flags ()
  "The required account-root flags whose value is empty, as strings."
  (delq nil
        (mapcar (lambda (entry)
                  (when (and (zettel-workspace-daemon--config-flag-required-p (cdr entry))
                             (not (zettel-workspace-daemon--config-value (cdr entry))))
                    (format "%s (%s)" (car entry) (cdr entry))))
                zettel-workspace-daemon--required-config-flags)))

(defun zettel-workspace-daemon--argv ()
  "The full spawn argv: `zettel-workspace-daemon-command\=' plus the account roots.
Every path is expanded, because the daemon compares config roots against
resolved workspace paths and a `~\=' the shell never saw would never match.
`--metrics-root\=' follows when `zettel-workspace-daemon-metrics-root\=' is set.
No `--holder\=' is passed: the daemon takes the socket holder its own
requirement declares (daemon/requirements.json), the one source of its
control socket."
  (append zettel-workspace-daemon-command
          (mapcan (lambda (entry)
                    (let ((value (zettel-workspace-daemon--config-value (cdr entry))))
                      (and value (list (car entry) value))))
                  zettel-workspace-daemon--required-config-flags)
          (let ((metrics (zettel-workspace-daemon--config-value 'zettel-workspace-daemon-metrics-root)))
            (and metrics (list "--metrics-root" metrics)))))

(defconst zettel-workspace-daemon--detach-shell "/bin/sh"
  "The shell that detaches the daemon from this Emacs\='s lifetime.
POSIX `sh\=' is the whole requirement — `trap\=', a redirection and `exec\='
— so the system shell is enough and no launcher of our own has to exist
on disk before a cold start can happen.")

(defconst zettel-workspace-daemon--detach-script
  "mkdir -p \"$1\" || exit 1; shift; trap '' HUP; exec \"$@\" >>\"$0\" 2>&1"
  "The detacher, run as `sh -c SCRIPT STDIO-LOG LOG-DIR DAEMON-ARGV...\='.

READ IT IN ORDER, because each clause closes one way the daemon used to
die with the editor:

  `mkdir -p \"$1\"\='  the state root\='s `logs/\=' need not exist yet on a
                    first ever cold start, and a redirection into a
                    missing directory would fail the spawn outright.  A
                    failure here EXITS 1, which the boot wait already
                    reports as \"exited before it published its address\".
  `trap \='\=' HUP\='    sets SIGHUP to SIG_IGN, and that disposition survives
                    the `exec\='.  Emacs SIGHUPs every child from
                    `kill-emacs\='; the daemon now outlives it.
  `exec \"$@\"\='      REPLACES the shell, so the pid Emacs holds is the
                    daemon\='s own — the sentinel, the boot wait\='s exit
                    branch and `zettel-workspace-daemon--spawned-here-p\=' all
                    keep watching the real process.
  `>>\"$0\" 2>&1\='   sends the daemon\='s output to a FILE.  Left on Emacs\='s
                    pipe, the first line written after Emacs exits would
                    reach a closed read end and kill the daemon with
                    SIGPIPE — a detach that only held until the daemon
                    next spoke.

The stdio log rides in `$0\=' and the log directory in `$1\=' rather than
being interpolated into the script text, so no path is ever re-parsed by
the shell.")

(defun zettel-workspace-daemon--spawn-argv ()
  "The argv Emacs actually spawns: the detacher, then the daemon\='s own argv.

`zettel-workspace-daemon--argv\=' remains the DAEMON\='S argv, unprefixed — it is
what the daemon sees in its own `argv\=' after the `exec\=', and every flag
assertion is about that list.  This is the launch wrapper around it."
  (let ((stdio (zettel-workspace-daemon--stdio-log-path)))
    (append (list zettel-workspace-daemon--detach-shell
                  "-c"
                  zettel-workspace-daemon--detach-script
                  stdio
                  (directory-file-name (file-name-directory stdio)))
            (zettel-workspace-daemon--argv))))

(defun zettel-workspace-daemon--environment ()
  "Return the spawn environment, with `ZETTEL_STATE_DIR' set EXPLICITLY.
ONE state root is the cross-system contract; a child that inherited a
different one would be a silent split-brain, so the value Emacs resolved
is stated on the spawn rather than assumed."
  (let* ((root (and (stringp zettel-workspace-daemon-multi-repo-root)
                    (not (string-empty-p zettel-workspace-daemon-multi-repo-root))
                    (expand-file-name zettel-workspace-daemon-multi-repo-root)))
         (base (cl-remove-if
                (lambda (entry)
                  (or (string-prefix-p "ZETTEL_STATE_DIR=" entry)
                      (and root (string-prefix-p "MULTI_REPO_ROOT=" entry))))
                process-environment))
         (env (cons (format "ZETTEL_STATE_DIR=%s"
                            (directory-file-name (zettel-workspace--global-state-dir)))
                    base)))
    ;; THE DAEMON READS THE ROOT FROM THE ENVIRONMENT, not from a flag, so
    ;; a configured root is STATED here the same way the state root is.  An
    ;; unconfigured one leaves the inherited value alone: nil is "Emacs has
    ;; no opinion", not "unset whatever the session had".
    (when root
      (push (format "MULTI_REPO_ROOT=%s" (directory-file-name root)) env))
    ;; EVERY LATER DAEMON TAKES THE USER'S SETTINGS FRESH from the env file
    ;; Doom loads Emacs's environment from, so a setting added after Emacs
    ;; started reaches it through an ordinary deploy (the daemon's userenv).
    ;; What Emacs states itself is named, and the file never overrides it.
    (zettel-workspace-daemon--with-user-env-file
     (cons (format "ZETTEL_EMACS_STATED_ENV=%s"
                   (string-join (append '("ZETTEL_STATE_DIR")
                                        (and root '("MULTI_REPO_ROOT")))
                                ","))
           (cl-remove-if (lambda (entry)
                           (or (string-prefix-p "ZETTEL_EMACS_STATED_ENV=" entry)
                               (string-prefix-p "ZETTEL_USER_ENV_FILE=" entry)))
                         env)))))

(defvar doom-env-file)  ; Doom's `defconst', bound only inside a booted Doom

(defun zettel-workspace-daemon--with-user-env-file (env)
  "ENV with `ZETTEL_USER_ENV_FILE' naming Doom's env file, when there is one.
Outside Doom, or before `doom env' has written the file, there is none, and
every later daemon inherits its predecessor's environment unchanged."
  (let ((file (and (boundp 'doom-env-file) doom-env-file)))
    (if (and (stringp file) (file-readable-p file))
        (cons (format "ZETTEL_USER_ENV_FILE=%s" (expand-file-name file)) env)
      env)))

;;;; ---- A crash loop is said, since no daemon lives to say it ----

;; A DAEMON THAT DIES AT EVERY BOOT CANNOT TELL ANYONE.  Its merge queue lead
;; is one of its own workspaces, so a daemon that panics seconds into each
;; boot never runs it, and its panic stands only in the stdio log (2026-11-21:
;; the daemon crash-looped from 15:22 to 15:35, and nothing said so).  This
;; launcher is the one observer that outlives every attempt: a deploy's
;; handover spawns its successor itself, so every spawn here follows a death
;; or a cold start, and several in a short window are a loop.  It is reported
;; as a launch failure, loudly, with the panic the stdio log ends on; the
;; spawns go on, since each is the recovery.

(defconst zettel-workspace-daemon-crash-loop-spawns 3
  "Spawns inside `zettel-workspace-daemon-crash-loop-window' that are a crash loop.")

(defconst zettel-workspace-daemon-crash-loop-window 120.0
  "Seconds within which `zettel-workspace-daemon-crash-loop-spawns' spawns are a
loop.
A crash-looping daemon died 14 to 18 seconds into each boot (measured
2026-11-21, 15:22 to 15:35): three spawns span about 54 seconds, and this is
about twice that.  A healthy daemon lives for hours between spawns.")

(defvar zettel-workspace-daemon--recent-spawns nil
  "The `float-time' of each spawn inside the crash-loop window, newest first.")

(defun zettel-workspace-daemon--note-spawn (now)
  "Record a spawn at NOW, answering how many fall inside the crash-loop window."
  (setq zettel-workspace-daemon--recent-spawns
        (cons now (seq-filter (lambda (at) (< (- now at) zettel-workspace-daemon-crash-loop-window))
                              zettel-workspace-daemon--recent-spawns)))
  (length zettel-workspace-daemon--recent-spawns))

(defun zettel-workspace--frontend-stdio-log-last-panic ()
  "External-boundary wrapper: the last panic line of the daemon stdio log.
The runtime writes a panic, or a fatal error, to stderr, which is that log,
as a line opening \"panic: \" or \"fatal error: \".  Answers nil when the
log holds none or cannot be read."
  (let ((path (zettel-workspace-daemon--stdio-log-path)))
    (when (file-readable-p path) ;; ALLOW-EXTERNAL-BOUNDARY
      (with-temp-buffer
        (insert-file-contents path) ;; ALLOW-EXTERNAL-BOUNDARY
        (goto-char (point-max))
        (when (re-search-backward "^\\(panic: \\|fatal error: \\).*$" nil t)
          (match-string-no-properties 0))))))

(defun zettel-workspace-daemon--report-crash-loop (spawns)
  "Report the crash loop SPAWNS recent spawns make, naming the last panic."
  (let ((panic (zettel-workspace--frontend-stdio-log-last-panic)))
    (zettel-workspace-daemon--report-launch-failure
     (format "the daemon is crash-looping: %d starts in %d seconds; it last died of: %s"
             spawns (round zettel-workspace-daemon-crash-loop-window)
             (or panic "no panic in its stdio log")))))

(defun zettel-workspace-daemon--start ()
  "Spawn the daemon and return its process, or nil when the binary is absent."
  (let ((binary (car zettel-workspace-daemon-command))
        (missing (zettel-workspace-daemon--missing-config-flags)))
    (cond
     ((not (zettel-workspace--frontend-artifact-exists-p binary))
      (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.binary-missing binary={binary}" :binary (prin1-to-string binary))
      nil)
     ;; REFUSED HERE, LOUDLY.  Spawning without an account root buys a
     ;; status-2 exit, a thirty-second boot timeout, and every verb after it
     ;; failing on a nil connection — the launcher knows the value is missing
     ;; before it spends any of that.
     (missing
      (zettel-workspace-daemon--report-launch-failure
       (format "the daemon needs %s: set it before starting"
               (string-join missing ", ")))
      nil)
     (t
      (zettel-workspace-daemon--clear-launch-failure)
      (let ((spawns (zettel-workspace-daemon--note-spawn (float-time))))
        (when (>= spawns zettel-workspace-daemon-crash-loop-spawns)
          (zettel-workspace-daemon--report-crash-loop spawns)))
      ;; RECORDED HERE, ECHOED BY THE TRANSITION.  The spawn's own line is
      ;; kept for the log, but the minibuffer line for this phase is issued
      ;; once by `zettel-workspace-daemon--set-lifecycle' a few forms below, so
      ;; the user does not read "starting the daemon" twice in a row.
      (zettel-workspace--info
       '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
       "starting the daemon...")
      (let* ((argv (zettel-workspace-daemon--spawn-argv))
             (proc (zettel-workspace--frontend-spawn-daemon
                    argv (zettel-workspace-daemon--environment))))
        ;; A PARKED EXIT WAITS FOR NO DAEMON BUT ITS OWN.  Its link edge
        ;; comes before any reconnect can spawn, so one still standing here
        ;; never got its word, and is recorded now rather than lost.
        (zettel-workspace-daemon--flush-parked-exit "next-spawn")
        (setq zettel-workspace--frontend-daemon-process proc)
        ;; A NEW DAEMON INHERITS NO ORDERS.  An order that names no process
        ;; could otherwise excuse this daemon's unasked-for death, so it is
        ;; spent here.  One that NAMES its addressee is left standing: it can
        ;; only ever match that process, and the predecessor's sentinel
        ;; routinely fires after this spawn.
        (when (eq zettel-workspace-daemon--exit-requested t)
          (setq zettel-workspace-daemon--exit-requested nil))
        (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.started argv={argv} state-dir={state_dir}"
                          :argv (prin1-to-string argv) :state_dir (prin1-to-string (zettel-workspace--global-state-dir)))
        (zettel-workspace-daemon--set-lifecycle 'starting)
        proc)))))

;;;; ---- The entry point ----

(defun zettel-workspace-daemon--settle (on-ready outcome)
  "End the ensure with OUTCOME and hand it to ON-READY."
  (setq zettel-workspace-daemon--ensure-in-flight nil)
  (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.ensure-settled ready={ready}"
                    :ready (if outcome "t" "nil"))
  (when on-ready (funcall on-ready outcome))
  outcome)

(defun zettel-workspace-daemon--advertiser-alive-p (pid)
  "Return non-nil when PID names a process alive on this host.
`process-attributes' answers nil for a pid no process holds and never
signals, so a dead advertiser is detected WITHOUT a dial -- which is the
whole point: a dead advertiser is absent, not a transport fault."
  (and (integerp pid) (> pid 0) (process-attributes pid) t))

(defun zettel-workspace-daemon--note-dead-advertiser (address pid)
  "Record that the advertiser PID of `daemon.addr' is dead; LEAVE the file.
An advertisement whose advertiser is dead is ABSENT, not a transport
failure: Emacs judges that purely by reading it, and the boot proceeds
straight to a spawn with NO dial -- so none of the connect/transport
records a live-but-unreachable daemon would earn ever fires on a plain
cold start after a predecessor died without withdrawing (crash, SIGKILL,
or a restart path that skipped withdraw).

THE FILE IS LEFT because only a daemon writes or removes an advertisement
that names a pid: the booting daemon, holding the boot claim, replaces it
with its own.  The boot wait refuses PID instead (see
`zettel-workspace-daemon--boot-rejected-pid').  ADDRESS is logged for context."
  (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
                    "elisp.daemon.addr-dead-advertiser-left address={address} pid={pid} file={file}"
                    :address (prin1-to-string address) :pid (prin1-to-string pid) :file (prin1-to-string (zettel-workspace-connect-daemon-addr-file))))

(defun zettel-workspace-daemon--retire-stale-addr (address reason)
  "Remove a LEGACY `daemon.addr', naming no pid, whose ADDRESS proved dead.
REASON names which proof retired it, for the record.
A legacy file names no advertiser, so no daemon will ever account for it
or replace it; left on disk while a fresh daemon boots, it is a corpse no
one owns.  An advertisement that names a pid is never removed here: only
a daemon writes or removes those; see
`zettel-workspace-daemon--note-dead-advertiser'."
  (let ((file (zettel-workspace-connect-daemon-addr-file)))
    (when (file-exists-p file)
      (condition-case err
          (progn
            (delete-file file)
            (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
                              "elisp.daemon.stale-addr-removed address={address} reason={reason} file={file}"
                              :address (prin1-to-string address) :reason reason :file (prin1-to-string file)))
        (error
         (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces")
                            "elisp.daemon.stale-addr-remove-failed address={address} reason={reason} file={file} error={error}"
                            :address (prin1-to-string address) :reason reason :file (prin1-to-string file) :error (prin1-to-string err)))))))

(defun zettel-workspace-daemon--build-and-start (on-ready &optional rejected-pid)
  "Build, start a daemon, wait for its address, and link to it.
ON-READY receives the connection, or nil.  The build is asynchronous, so
everything after it lives in the continuation.

REJECTED-PID is the advertiser this ensure already judged stale (its pid,
or `pid-less' for a legacy file); the boot wait refuses that advertiser's
advertisement as the new daemon's readiness, whatever address it names."
  (zettel-workspace-daemon--build
   nil
   (lambda (failure)
     (if failure
         (progn
           (zettel-workspace-daemon--report-build-failure failure)
           (zettel-workspace-daemon--settle on-ready nil))
       (zettel-workspace-daemon--clear-build-failure)
       (let ((proc (zettel-workspace-daemon--start)))
        (if (null proc)
           (zettel-workspace-daemon--settle on-ready nil)
         (zettel-workspace-daemon--await-address
          (lambda (address)
           (if (null address)
               (zettel-workspace-daemon--settle on-ready nil)
             ;; STATE whose daemon this is on the own-spawn path too.  The
             ;; adopt path reports provenance from the probe verdict, but a
             ;; cold start never probes -- and a log that only ever carries
             ;; `foreign-adopted' would say the session attached to someone
             ;; else's daemon every single time it started its own.
             (zettel-workspace-daemon--report-provenance address)
              (setq zettel-workspace-daemon--own-address address)
              (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.linking address={address}" :address (prin1-to-string address))
              (zettel-workspace-daemon--settle on-ready (zettel-workspace-link-connect))))
          proc rejected-pid)))))))

(defun zettel-workspace-daemon--begin (on-ready)
  "Take the cold-start decision for `zettel-workspace-daemon-ensure'.
Separated from the entry point so the in-flight flag's release covers the
WHOLE decision, signals included."
  (let ((address (condition-case err
                     (zettel-workspace-connect-read-daemon-addr)
                   (error
                    (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.addr-unreadable error={error}" :error (prin1-to-string err))
                    nil))))
    (if (null address)
        (progn
          (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.addr-absent")
          (zettel-workspace-daemon--build-and-start on-ready))
      ;; AN ADVERTISEMENT CARRIES ITS ADVERTISER'S PID.  A pid that names no
      ;; live process is a dead advertiser, and a dead advertiser's address
      ;; is ABSENT -- note it at INFO, LEAVE the file for the booting daemon
      ;; to record and replace, and go straight to a spawn, with NO dial, so
      ;; a predecessor that died without withdrawing costs the cold start
      ;; none of the dial-failed / transport-failure records a
      ;; live-but-unreachable daemon rightly earns.  A LEGACY file names no
      ;; pid (nil), and an ALIVE pid is a real daemon: both dial and probe.
      (let ((pid (condition-case err
                     (zettel-workspace-connect-read-daemon-addr-pid)
                   (error
                    (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.addr-pid-unreadable error={error}" :error (prin1-to-string err))
                    nil))))
        (if (and pid (not (zettel-workspace-daemon--advertiser-alive-p pid)))
            (progn
              ;; Regression 2026-11-21: this branch deleted the file, which only
              ;; a daemon may do, and rejected by ADDRESS (refusing the new
              ;; daemon's same-address advertisement until boot-timeout).
              (zettel-workspace-daemon--note-dead-advertiser address pid)
              ;; The dead PID travels with the boot wait: the file still names
              ;; it until the new daemon replaces it, and it is never readiness.
              (zettel-workspace-daemon--build-and-start on-ready pid))
          (zettel-workspace-daemon--probe
           address
           (lambda (verdict)
             (zettel-workspace-daemon--report-verdict address verdict)
             (zettel-workspace-daemon--settle on-ready (zettel-workspace-link-connect)))
           (lambda (detail)
             (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.stale-addr address={address} detail={detail}"
                               :address (prin1-to-string address) :detail (prin1-to-string detail))
             (if pid
                 ;; A LIVE PROCESS'S ADVERTISEMENT IS NOT OURS TO DELETE: only a
                 ;; daemon removes a file that names a pid.  Spawn with that pid
                 ;; refused as readiness; the new daemon either boots or loses
                 ;; the boot claim to it, which is the honest outcome.
                 (zettel-workspace-daemon--build-and-start on-ready pid)
               ;; A LEGACY file names no advertiser, so no daemon will ever
               ;; replace it: it goes FIRST, and a pid-less advertisement is
               ;; refused as readiness in case it somehow survives.
               (zettel-workspace-daemon--retire-stale-addr address "probe-refused")
               (zettel-workspace-daemon--build-and-start on-ready 'pid-less)))))))))

(defun zettel-workspace-daemon-schedule-ensure ()
  "Schedule `zettel-workspace-daemon-ensure' on an idle timer and return the timer.
THE FRAME PAINTS FIRST.  This is what the startup hook registers, and the
whole reason it exists: `emacs-startup-hook' runs BEFORE Doom's UI init
and before the first redisplay, so anything it does synchronously — even
deciding whether a build is needed — happens while there is no frame on
screen.  An idle timer cannot run until the command loop is idle, which
is after that first redisplay."
  (setq zettel-workspace-daemon--startup-timer
        (run-with-idle-timer zettel-workspace-daemon-startup-idle-seconds nil
                             #'zettel-workspace-daemon-ensure))
  (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.ensure-scheduled idle={idle}"
                    :idle zettel-workspace-daemon-startup-idle-seconds)
  zettel-workspace-daemon--startup-timer)

(defun zettel-workspace-daemon-ensure (&optional on-ready)
  "Make sure a daemon is serving, adopting one wherever one answers.
ON-READY receives the primary connection, or nil when no daemon could be
brought up.  The whole decision, in order:

  - a link already stands            => nothing to do
  - `daemon.addr' absent             => build, start, wait, link
  - present and the daemon ANSWERS   => ADOPT it (healthy or not) and link
  - present and NOTHING answers      => a stale file; treat it as absent

Emacs NEVER kills a daemon that answers.  Idempotent, and refuses to run
twice at once: a concurrent ensure is exactly how a second daemon gets
spawned beside a live one.

An Emacs that cannot host the gui ensures nothing, and ON-READY receives
nil (`zettel-workspace--frontend-link-refused-p')."
  (cond
   ((zettel-workspace--frontend-link-refused-p "daemon-ensure")
    (when on-ready (funcall on-ready nil))
    nil)
   ((zettel-workspace-link-up-p)
    (zettel-workspace--log '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.ensure-noop reason=link-up")
    (when on-ready (funcall on-ready (zettel-workspace-link-primary)))
    (zettel-workspace-link-primary))
   (zettel-workspace-daemon--ensure-in-flight
    (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.ensure-already-in-flight")
    nil)
   (t
    (setq zettel-workspace-daemon--ensure-in-flight t)
    ;; A SIGNAL out of the ensure must not leave the in-flight flag raised:
    ;; the flag is what refuses a second ensure, so one stuck at t disables
    ;; cold start for the rest of the session — silently, because every
    ;; later ensure would look like an ordinary concurrent one.  The signal
    ;; itself is re-raised, never swallowed.
    (condition-case err
        (zettel-workspace-daemon--begin on-ready)
      (error
       (setq zettel-workspace-daemon--ensure-in-flight nil)
       (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.ensure-failed error={error}" :error (prin1-to-string err))
       (signal (car err) (cdr err)))))))

;;;; ---- Interactive commands ----

(defun zettel-workspace-frontend-daemon-ensure ()
  "Ensure a daemon is serving; also the retry after a build failure."
  (interactive)
  (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.ensure-command")
  (zettel-workspace-daemon-ensure
   (lambda (conn)
     (message "zettel: %s"
              (if conn "daemon ready" "daemon NOT ready - see the log")))))

(defun zettel-workspace-frontend-daemon-stop (&optional on-done)
  "Ask the daemon to shut down now.  EMACS NEVER KILLS A DAEMON.
The stop is `UpdateShutdownSchedule{now}' with an operator reason naming
this editor — the daemon stops accepting work, flushes its in-flight
writes and exits itself, which is the only shutdown that strands
nothing.

ON-DONE, when given, receives `(:arm :accepted)' once the daemon accepts
the shutdown, or `(:arm :not-restarted :reason STRING)' on a refusal,
missing link, or transport failure; interactive callers leave it out."
  (interactive)
  (let ((conn (zettel-workspace-link-primary)))
    (if (null conn)
        (progn
          (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.stop-skipped reason=no-link")
          (message "zettel: no daemon link to stop")
          (when on-done
            (funcall on-done '(:arm :not-restarted
                               :reason "no daemon link is available")))
          nil)
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.stop")
      ;; RECORDED AT THE REQUEST, not at its acceptance: the daemon may be
      ;; gone before its answer reaches us, and the exit that races the
      ;; acknowledgement is still the exit this editor asked for.
      (setq zettel-workspace-daemon--exit-requested
            (or zettel-workspace--frontend-daemon-process t))
      (zettel-workspace-rpc-update-shutdown-schedule
       conn (list :action
                  (list :arm :now
                        :value (list :reason (list :arm :operator
                                                   :value (list :note "emacs")))))
       :on-response
       (lambda (response)
         (pcase (plist-get response :arm)
           (:success
            (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.stop-accepted")
            (message "zettel: daemon shutting down")
            (when on-done (funcall on-done '(:arm :accepted))))
           (:error
            ;; A REFUSED shutdown is one nobody obeyed, so the request is
            ;; withdrawn and a later departure is heard as unrequested.
            (setq zettel-workspace-daemon--exit-requested nil)
            (let ((detail (format "daemon refused the immediate shutdown: %S"
                                  (plist-get response :value))))
              (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.stop-refused error={error}"
                                 :error (prin1-to-string (plist-get response :value)))
              (when on-done
                (funcall on-done (list :arm :not-restarted :reason detail))))
            (message "zettel: daemon refused the shutdown"))
           (arm
            ;; An answer this editor cannot read is not an acceptance.
            (setq zettel-workspace-daemon--exit-requested nil)
            (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.stop-unknown-arm arm={arm}" :arm (prin1-to-string arm))
            (when on-done
              (funcall on-done
                       (list :arm :not-restarted
                             :reason (format "daemon returned unknown shutdown arm %S" arm)))))))
       :on-failure
       (lambda (detail)
         ;; THE REQUEST NEVER LANDED.  A daemon that goes away after a
         ;; shutdown this editor could not deliver went away on its own, and
         ;; is heard as such.
         (setq zettel-workspace-daemon--exit-requested nil)
         (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.stop-failed detail={detail}" :detail (prin1-to-string detail))
         (message "zettel: could not reach the daemon to stop it")
         (when on-done
           (funcall on-done
                    (list :arm :not-restarted
                          :reason (format "daemon stop request failed: %S" detail))))))
      t)))

(defun zettel-workspace-frontend-daemon-restart ()
  "Stop the daemon and ensure one again.
Emacs's own restart, distinct from the daemon's blue-green rollout: the
daemon is ASKED to exit, the link tears down, and the ensure brings a
fresh one up from a fresh build.

The three steps are SEQUENCED on the stop, not merely written in order.
The stop is an async rpc, so an ensure fired beside it runs while the
departing daemon is still answering -- and an ensure that finds a daemon
ADOPTS it, because Emacs never kills a daemon that answers.  The restart
would then re-adopt the daemon it had just asked to leave, no fresh build
would ever run, and the only visible trace would be a daemon exiting some
moments later with nothing left to reconnect to.  So: the stop's ack,
then the teardown, then the wait for the address to go away, and only
then the ensure.

With no link standing there is nothing to stop, and the restart is just
the ensure."
  (interactive)
  (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.restart")
  (if (null (zettel-workspace-link-primary))
      (progn
        (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.restart-nothing-to-stop reason=no-link")
        (zettel-workspace-daemon-ensure))
    (zettel-workspace-frontend-daemon-stop
     (lambda (outcome)
       (if (not (eq (plist-get outcome :arm) :accepted))
           ;; The daemon refused or never answered; it is still serving.
           ;; Ensuring here would adopt it and report a restart that did
           ;; not happen, so the refusal stands and the link is left alone.
           (progn
             (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.restart-abandoned reason=stop-not-accepted outcome={outcome}"
                                :outcome (prin1-to-string outcome))
             (message "zettel: not restarted: %s" (plist-get outcome :reason)))
         (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.restart-stop-accepted")
         (zettel-workspace-link-teardown)
         (zettel-workspace-daemon--await-departure
          (lambda (gone)
            (if gone
                (progn
                  (zettel-workspace--info '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.restart-ensure gone=t")
                  (zettel-workspace-daemon-ensure))
              (zettel-workspace--error '(:zettel-workspace-central "the resident daemon lifecycle spans workspaces") "elisp.daemon.restart-abandoned reason=departure-timeout gone={gone}" :gone (prin1-to-string gone))
              (message "zettel: not restarted: the accepted daemon stop never completed")))))))))

(add-hook 'zettel-workspace-link-no-daemon-functions #'zettel-workspace-daemon-ensure)
;; THE RECONNECT LOOP ASKS THE BOOT CLAIM whether any daemon lives, so a
;; crashed daemon's leftover `daemon.addr' is not retried forever.
(setq zettel-workspace-link-daemon-gone-function
      (lambda () (eq (zettel-workspace-daemon--boot-claim-state) 'free)))
(add-hook 'zettel-workspace-link-up-functions #'zettel-workspace-daemon-on-link-up)
(add-hook 'zettel-workspace-link-down-functions #'zettel-workspace-daemon-on-link-down)
(add-hook 'zettel-workspace-link-promote-functions #'zettel-workspace-daemon-on-link-promote)
(add-hook 'zettel-workspace-open-progress-change-functions
          #'zettel-workspace-daemon-on-open-progress-change)

(zettel-workspace-daemon-install-segment)

(provide 'daemon)

;;; daemon.el ends here
