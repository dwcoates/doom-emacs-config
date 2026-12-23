;;; test-daemon.el --- ERT tests for Zettel daemon.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-daemon.el -f ert-run-tests-batch-and-exit
;;
;; NOTHING IS BUILT AND NOTHING IS SPAWNED.  The three external
;; boundaries — the build script, the daemon spawn, and the artifact
;; existence probe — are registered in
;; `zettel-workspace--external-boundary-functions', so the harness's guard
;; already fails any test that reaches one unstubbed; every test below
;; stubs all three.  The `DaemonHealth' probe is stubbed at the rpc layer
;; and answers SYNCHRONOUSLY, which is what makes the three-way cold-start
;; triage (answers healthy / answers unhealthy / answers nothing)
;; deterministic.
;;
;; The boot wait is a timer whose tick is a named function; the tests call
;; that function rather than waiting for a scheduler.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Harness ----

(defvar zettel-workspace-test-daemon--address nil
  "What the stubbed `daemon.addr' read answers, or nil for absent.")

(defvar zettel-workspace-test-daemon--build-exit 0
  "Exit code the stubbed build script answers.")

(defvar zettel-workspace-test-daemon--build-runs nil
  "Build-script invocations, newest first: the argv following the shell.")

(defvar zettel-workspace-test-daemon--build-defer nil
  "When non-nil the stubbed build does NOT settle; the test settles it.")

(defvar zettel-workspace-test-daemon--build-exits nil
  "Pending build sentinels, newest first: the ON-EXIT the stub captured.")

(defvar zettel-workspace-test-daemon--mtimes nil
  "Alist of PATH to mtime the stubbed mtime probe answers; absent means missing.")

(defvar zettel-workspace-test-daemon--source-files nil
  "Alist of DIR to the file list the stubbed source scan answers.")

(defvar zettel-workspace-test-daemon--idle-timers nil
  "Captured `run-with-idle-timer' calls, newest first: `(SECONDS . FUNCTION)'.")

(defvar zettel-workspace-test-daemon--spawns nil
  "Daemon spawns, newest first: `(ARGV . ENVIRONMENT)'.")

(defvar zettel-workspace-test-daemon--existing-paths nil
  "Paths the stubbed artifact probe reports as present; t means every path.")

(defvar zettel-workspace-test-daemon--boot-claim 'held
  "What the stubbed boot-claim probe reports.
`free\=', `held\=' or `undecided\=' name the daemon\='s three exit statuses; an
integer is that exit status verbatim, and `error\=' makes the probe itself
signal, which is a binary that could not be run at all.  The default is
`held\=', because the harness\='s default world has a daemon serving.")

(defvar zettel-workspace-test-daemon--boot-claim-probes nil
  "Boot-claim probes, newest first: `(BINARY . STATE-DIR)\='.")

(defun zettel-workspace-test-daemon--claim-status ()
  "The exit status the stubbed boot-claim probe answers."
  (pcase zettel-workspace-test-daemon--boot-claim
    ('free zettel-workspace-daemon--claim-free-status)
    ('held zettel-workspace-daemon--claim-held-status)
    ('undecided 2)
    ((and (pred integerp) status) status)
    (other (error "Unknown stubbed boot-claim answer %S" other))))

(defvar zettel-workspace-test-daemon--health-answer nil
  "What the stubbed DaemonHealth answers; see
`zettel-workspace-test-daemon--answer'.")

(defvar zettel-workspace-test-daemon--shutdown-answer nil
  "What the stubbed UpdateShutdownSchedule answers.")

(defvar zettel-workspace-test-daemon--shutdown-requests nil
  "UpdateShutdownSchedule requests, newest first.")

(defvar zettel-workspace-test-daemon--link-connect-calls 0
  "How many times the stubbed `zettel-workspace-link-connect' ran.")

(defvar zettel-workspace-test-daemon--health-calls 0
  "How many times the stubbed `DaemonHealth' probe ran.
A dead-advertiser cold start dials nothing, so this stays zero -- the
proxy for `no dial' the transport records would otherwise prove.")

(defvar zettel-workspace-test-daemon--link-conn nil
  "What the stubbed `zettel-workspace-link-connect' answers.")

(defvar zettel-workspace-test-daemon--link-live nil
  "What the stubbed `zettel-workspace-link-live' answers: the live link='s
connection, or nil.")

(defvar zettel-workspace-test-daemon--link-up nil
  "What the stubbed `zettel-workspace-link-up-p' answers.")

(defvar zettel-workspace-test-daemon--timers nil
  "Captured `run-with-timer' calls, newest first: `(SECONDS . FUNCTION)'.")

(defvar zettel-workspace-test-daemon--own-pid 4242
  "The pid `process-id' answers for the stand-in daemon process.")

(defvar zettel-workspace-test-daemon--logs nil
  "Captured `(LEVEL . TEXT)' log entries, newest first.")

(defvar zettel-workspace-test-daemon--addr-file nil
  "The throwaway path the stubbed `daemon.addr' resolver answers.
The removal paths touch a REAL file, so every scenario gets its own
under the temp root rather than the session's state dir.")

(defvar zettel-workspace-test-daemon--addr-file-contents nil
  "What the throwaway `daemon.addr' holds, or nil when the file is absent.")

(defvar zettel-workspace-test-daemon--addr-pid nil
  "The pid the stubbed `daemon.addr' pid reader answers, or nil for legacy.")

(defvar zettel-workspace-test-daemon--alive-pids nil
  "Pids the stubbed `process-attributes' reports as live.
The cold-start triage checks the advertiser's liveness before any dial, so
a scenario names which pids are alive rather than depending on the host.")

(defun zettel-workspace-test-daemon--write-addr-file (address)
  "Write ADDRESS into the scenario's throwaway `daemon.addr'."
  (setq zettel-workspace-test-daemon--addr-file-contents address)
  (with-temp-file zettel-workspace-test-daemon--addr-file (insert address "\n")))

(defun zettel-workspace-test-daemon--logged-p (level substring)
  "Return non-nil when a LEVEL entry containing SUBSTRING was recorded."
  (seq-some (lambda (entry)
              (and (eq (car entry) level)
                   (string-search substring (cdr entry))))
            zettel-workspace-test-daemon--logs))

(defun zettel-workspace-test-daemon--answer (answer on-response on-failure)
  "Deliver ANSWER through ON-RESPONSE or ON-FAILURE, synchronously."
  (pcase (car answer)
    (:response (when on-response (funcall on-response (cadr answer))))
    (:failure (when on-failure (funcall on-failure (cadr answer))))))

(defmacro zettel-workspace-test-daemon--with-harness (&rest body)
  "Run BODY with daemon.el's whole world faked and its state reset."
  (declare (indent 0))
  `(let ((zettel-workspace-test-daemon--address nil)
         (zettel-workspace-test-daemon--build-exit 0)
         (zettel-workspace-test-daemon--build-runs nil)
         (zettel-workspace-test-daemon--build-defer nil)
         (zettel-workspace-test-daemon--build-exits nil)
         (zettel-workspace-test-daemon--mtimes nil)
         (zettel-workspace-test-daemon--source-files nil)
         (zettel-workspace-test-daemon--idle-timers nil)
         (zettel-workspace-test-daemon--spawns nil)
         (zettel-workspace-test-daemon--existing-paths t)
         (zettel-workspace-test-daemon--boot-claim 'held)
         (zettel-workspace-test-daemon--boot-claim-probes nil)
         (zettel-workspace-test-daemon--health-answer
          (list :response (list :arm :success
                                :value (list :arm :healthy :value nil))))
         (zettel-workspace-test-daemon--shutdown-answer
          (list :response (list :arm :success :value nil)))
         (zettel-workspace-test-daemon--shutdown-requests nil)
         (zettel-workspace-test-daemon--link-connect-calls 0)
         (zettel-workspace-test-daemon--health-calls 0)
         (zettel-workspace-test-daemon--link-conn 'the-connection)
         (zettel-workspace-test-daemon--link-up nil)
         (zettel-workspace-test-daemon--link-live nil)
         (zettel-workspace-daemon--parked-exit nil)
         (zettel-workspace-daemon--announced-departure nil)
         (zettel-workspace-daemon--handed-over nil)
         (zettel-workspace-link-down-planned nil)
         (zettel-workspace-test-daemon--timers nil)
         (zettel-workspace-test-daemon--logs nil)
         (zettel-workspace--frontend-daemon-process nil)
         (zettel-workspace-daemon--exit-requested nil)
         (zettel-workspace-daemon-build-failure nil)
         ;; A scenario that boots into a timeout or a refused launch SETS
         ;; this, and without the reset it stood for the rest of the run --
         ;; "daemon: launch failed" outranks every other arm, so the next
         ;; scenario's segment assertion read the previous one's failure.
         (zettel-workspace-daemon-launch-failure nil)
         ;; Each scenario's spawns are its own: a batch's spawns read as one
         ;; launcher's would report a crash loop no scenario made.
         (zettel-workspace-daemon--recent-spawns nil)
         (zettel-workspace-daemon-mode-line-segment nil)
         (zettel-workspace-daemon--build-state nil)
         (zettel-workspace-daemon--build-duration nil)
         (zettel-workspace-daemon--build-status-timer nil)
         (zettel-workspace-daemon--build-in-flight nil)
         (zettel-workspace-daemon--build-process nil)
         (zettel-workspace-daemon--build-continuations nil)
         (zettel-workspace-daemon--build-started nil)
         (zettel-workspace-daemon--build-labels nil)
         (zettel-workspace-daemon--build-target-names nil)
         (zettel-workspace-daemon--startup-timer nil)
         (zettel-workspace-daemon--boot-timer nil)
         (zettel-workspace-daemon--boot-deadline nil)
         (zettel-workspace-daemon--boot-continuation nil)
         (zettel-workspace-daemon--boot-rejected-pid nil)
         (zettel-workspace-daemon--boot-rejection-logged nil)
         (zettel-workspace-daemon--own-address nil)
         (zettel-workspace-daemon--lifecycle nil)
         (zettel-workspace-daemon--lifecycle-timer nil)
         (zettel-workspace-daemon--workspace-echo-done nil)
         ;; The segment reads the roster's order and the pending-open set,
         ;; so both are reset per scenario: a tab order left standing by an
         ;; earlier test would put a workspace bring-up note in this one's
         ;; mode line.
         (zettel-workspace-roster--tab-order nil)
         (zettel-workspace--open-progress (make-hash-table :test 'equal))
         (zettel-workspace-test-daemon--addr-file
          (make-temp-file "zettel-workspace-test-daemon-addr-"))
         (zettel-workspace-test-daemon--addr-file-contents nil)
         (zettel-workspace-test-daemon--addr-pid nil)
         (zettel-workspace-test-daemon--alive-pids nil)
         (zettel-workspace-daemon--ensure-in-flight nil))
     (cl-letf (((symbol-function 'zettel-workspace-connect-read-daemon-addr)
                (lambda () zettel-workspace-test-daemon--address))
               ((symbol-function 'zettel-workspace-connect-read-daemon-addr-pid)
                (lambda () zettel-workspace-test-daemon--addr-pid))
               ((symbol-function 'process-id)
                (lambda (_proc) zettel-workspace-test-daemon--own-pid))
               ((symbol-function 'process-attributes)
                (lambda (pid)
                  (when (memq pid zettel-workspace-test-daemon--alive-pids)
                    (list (cons 'state "R")))))
               ((symbol-function 'zettel-workspace-connect-daemon-addr-file)
                (lambda () zettel-workspace-test-daemon--addr-file))
               ((symbol-function 'zettel-workspace--frontend-run-build-script)
                (lambda (args on-exit)
                  (push args zettel-workspace-test-daemon--build-runs)
                  (push on-exit zettel-workspace-test-daemon--build-exits)
                  ;; The default is to settle SYNCHRONOUSLY, which keeps the
                  ;; cold-start scenarios deterministic; a test that cares
                  ;; about the window while a build runs defers instead.
                  (unless zettel-workspace-test-daemon--build-defer
                    (funcall on-exit zettel-workspace-test-daemon--build-exit))
                  'the-build-process))
               ((symbol-function 'zettel-workspace--frontend-file-mtime)
                (lambda (path) (cdr (assoc path zettel-workspace-test-daemon--mtimes))))
               ((symbol-function 'zettel-workspace--frontend-source-files)
                (lambda (dir _regexp)
                  (cdr (assoc dir zettel-workspace-test-daemon--source-files))))
               ((symbol-function 'run-with-idle-timer)
                (lambda (seconds _repeat function &rest _args)
                  (push (cons seconds function) zettel-workspace-test-daemon--idle-timers)
                  (timer-create)))
               ((symbol-function 'zettel-workspace--frontend-spawn-daemon)
                (lambda (argv environment)
                  (push (cons argv environment) zettel-workspace-test-daemon--spawns)
                  'the-daemon-process))
               ((symbol-function 'zettel-workspace--frontend-probe-boot-claim)
                (lambda (binary state-dir)
                  (push (cons binary state-dir)
                        zettel-workspace-test-daemon--boot-claim-probes)
                  (if (eq zettel-workspace-test-daemon--boot-claim 'error)
                      (error "the boot-claim probe could not run")
                    (zettel-workspace-test-daemon--claim-status))))
               ((symbol-function 'zettel-workspace--frontend-artifact-exists-p)
                (lambda (path)
                  (if (eq zettel-workspace-test-daemon--existing-paths t)
                      t
                    (and (member path zettel-workspace-test-daemon--existing-paths) t))))
               ((symbol-function 'zettel-workspace-rpc-daemon-health)
                (lambda (_conn _request &rest keys)
                  (setq zettel-workspace-test-daemon--health-calls
                        (1+ zettel-workspace-test-daemon--health-calls))
                  (zettel-workspace-test-daemon--answer zettel-workspace-test-daemon--health-answer
                                                  (plist-get keys :on-response)
                                                  (plist-get keys :on-failure))))
               ((symbol-function 'zettel-workspace-rpc-update-shutdown-schedule)
                (lambda (_conn request &rest keys)
                  (push request zettel-workspace-test-daemon--shutdown-requests)
                  (zettel-workspace-test-daemon--answer zettel-workspace-test-daemon--shutdown-answer
                                                  (plist-get keys :on-response)
                                                  (plist-get keys :on-failure))))
               ((symbol-function 'zettel-workspace-link-connect)
                (lambda ()
                  (setq zettel-workspace-test-daemon--link-connect-calls
                        (1+ zettel-workspace-test-daemon--link-connect-calls))
                  zettel-workspace-test-daemon--link-conn))
               ((symbol-function 'zettel-workspace-link-up-p)
                (lambda () zettel-workspace-test-daemon--link-up))
               ((symbol-function 'zettel-workspace-link-primary)
                (lambda () zettel-workspace-test-daemon--link-conn))
               ((symbol-function 'zettel-workspace-link-teardown) (lambda () nil))
               ((symbol-function 'zettel-workspace-link-live)
                (lambda () zettel-workspace-test-daemon--link-live))
               ((symbol-function 'run-with-timer)
                (lambda (seconds _repeat function &rest _args)
                  (push (cons seconds function) zettel-workspace-test-daemon--timers)
                  (timer-create)))
               ((symbol-function 'message) (lambda (&rest _) nil))
               ;; `zettel-workspace--backend-phase' and `zettel-workspace--phase-echo' are
               ;; NOT stubbed: they are how the startup phases reach the echo
               ;; area, and the scenarios below assert exactly that.  Both
               ;; end at `zettel-workspace--emit-message', whose `message' is
               ;; stubbed above, so nothing is printed either way.
               ((symbol-function 'zettel-workspace--emit-log)
                (lambda (_ws fmt &rest args)
                  (push (cons :log (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-daemon--logs)))
               ((symbol-function 'zettel-workspace--emit-info)
                (lambda (_ws fmt &rest args)
                  (push (cons :info (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-daemon--logs)))
               ((symbol-function 'zettel-workspace--emit-warn)
                (lambda (_ws fmt &rest args)
                  (push (cons :warn (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-daemon--logs)))
               ((symbol-function 'zettel-workspace--emit-error)
                (lambda (_ws fmt &rest args)
                  (push (cons :error (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-daemon--logs))))
       (unwind-protect
           (zettel-workspace-test--recording-popups ,@body)
         (when (and zettel-workspace-test-daemon--addr-file
                    (file-exists-p zettel-workspace-test-daemon--addr-file))
           (delete-file zettel-workspace-test-daemon--addr-file))))))

;;;; ---- daemon.addr absent: build, start, wait ----

(ert-deftest zettel-workspace-test-daemon-absent-address-runs-the-build-script ()
  "No daemon means build first; the script owns staleness itself."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (equal (car zettel-workspace-test-daemon--build-runs)
                   (list zettel-workspace-daemon-build-script)))))

(ert-deftest zettel-workspace-test-daemon-command-defaults-to-the-module-binary ()
  "The base argv defaults to the module's own `daemon/bin/zettel'.
A wrong default path would point cold start at nothing.  The account-root
flags are NOT part of it: `zettel-workspace-daemon--argv' appends them, so the
binary stays overridable on its own."
  ;; Arrange / Act: the default, independent of any buffer-local override.
  (let ((default (default-value 'zettel-workspace-daemon-command)))
    ;; Assert
    (should (equal default
                   (list (expand-file-name "daemon/bin/zettel"
                                           zettel-workspace--frontend-root))))))

(ert-deftest zettel-workspace-test-daemon-argv-carries-the-default-config-dir ()
  "The argv states `--default-config-dir', expanded.
The daemon's account resolver refuses to build without it and the process
exits 2 before it serves, so an argv missing it never boots at all."
  ;; Arrange
  (let ((zettel-workspace-daemon-command '("/bin/zettel"))
        (zettel-workspace-daemon-default-config-dir "~/.claude")
        (zettel-workspace-daemon-multi-repo-config-dir "~/.claude-chesscom"))
    ;; Act
    (let ((argv (zettel-workspace-daemon--argv)))
      ;; Assert
      (should (equal (cadr (member "--default-config-dir" argv))
                     (expand-file-name "~/.claude"))))))

(ert-deftest zettel-workspace-test-daemon-argv-carries-the-multi-repo-config-dir ()
  "The argv states `--multi-repo-config-dir', expanded.
The resolver requires BOTH roots: the account is determined by the
workspace's path, so every path must have an answer."
  ;; Arrange
  (let ((zettel-workspace-daemon-command '("/bin/zettel"))
        (zettel-workspace-daemon-default-config-dir "~/.claude")
        (zettel-workspace-daemon-multi-repo-config-dir "~/.claude-chesscom"))
    ;; Act
    (let ((argv (zettel-workspace-daemon--argv)))
      ;; Assert
      (should (equal (cadr (member "--multi-repo-config-dir" argv))
                     (expand-file-name "~/.claude-chesscom"))))))

(ert-deftest zettel-workspace-test-daemon-argv-carries-the-metrics-root ()
  "The argv states `--metrics-root', expanded, when a metrics root is set."
  ;; Arrange
  (let ((zettel-workspace-daemon-command '("/bin/zettel"))
        (zettel-workspace-daemon-default-config-dir "/a")
        (zettel-workspace-daemon-multi-repo-config-dir "/b")
        (zettel-workspace-daemon-metrics-root "~/.cache/zettel/metrics"))
    ;; Act
    (let ((argv (zettel-workspace-daemon--argv)))
      ;; Assert
      (should (equal (cadr (member "--metrics-root" argv))
                     (expand-file-name "~/.cache/zettel/metrics"))))))

(ert-deftest zettel-workspace-test-daemon-argv-passes-no-holder ()
  "The argv names no `--holder': the daemon takes its declared holder itself."
  ;; Arrange
  (let ((zettel-workspace-daemon-command '("/bin/zettel"))
        (zettel-workspace-daemon-default-config-dir "/a")
        (zettel-workspace-daemon-multi-repo-config-dir "/b"))
    ;; Act
    (let ((argv (zettel-workspace-daemon--argv)))
      ;; Assert
      (should-not (member "--holder" argv)))))

(ert-deftest zettel-workspace-test-daemon-argv-omits-a-nil-metrics-root ()
  "A nil metrics root passes no flag: the daemon runs with metrics off."
  ;; Arrange
  (let ((zettel-workspace-daemon-command '("/bin/zettel"))
        (zettel-workspace-daemon-default-config-dir "/a")
        (zettel-workspace-daemon-multi-repo-config-dir "/b")
        (zettel-workspace-daemon-metrics-root nil))
    ;; Act
    (let ((argv (zettel-workspace-daemon--argv)))
      ;; Assert
      (should-not (member "--metrics-root" argv)))))

(ert-deftest zettel-workspace-test-daemon-argv-omits-a-blank-metrics-root ()
  "A blank metrics root is no root: it passes no flag rather than an empty path."
  ;; Arrange
  (let ((zettel-workspace-daemon-command '("/bin/zettel"))
        (zettel-workspace-daemon-default-config-dir "/a")
        (zettel-workspace-daemon-multi-repo-config-dir "/b")
        (zettel-workspace-daemon-metrics-root "  "))
    ;; Act
    (let ((argv (zettel-workspace-daemon--argv)))
      ;; Assert
      (should-not (member "--metrics-root" argv)))))

(ert-deftest zettel-workspace-test-daemon-metrics-root-defaults-to-the-cache ()
  "The default metrics root sits beside the services\=' cache."
  ;; Arrange / Act
  (let ((default (default-value 'zettel-workspace-daemon-metrics-root)))
    ;; Assert
    (should (equal default (expand-file-name ".cache/zettel/metrics" "~")))))

(ert-deftest zettel-workspace-test-daemon-argv-keeps-the-binary-first ()
  "The base argv leads: the flags are APPENDED, never interleaved."
  ;; Arrange
  (let ((zettel-workspace-daemon-command '("/bin/zettel"))
        (zettel-workspace-daemon-default-config-dir "/a")
        (zettel-workspace-daemon-multi-repo-config-dir "/b"))
    ;; Act
    (let ((argv (zettel-workspace-daemon--argv)))
      ;; Assert
      (should (equal (car argv) "/bin/zettel")))))

(ert-deftest zettel-workspace-test-daemon-default-config-dir-defaults-to-claude ()
  "The default account root is the vendor's own `~/.claude'."
  ;; Arrange / Act
  (let ((default (default-value 'zettel-workspace-daemon-default-config-dir)))
    ;; Assert
    (should (equal default
                   (expand-file-name (or (getenv "CLAUDE_CONFIG_DIR") "~/.claude"))))))

(defun zettel-workspace-test-daemon--multi-repo-config-dir-default (env)
  "The standard value of `zettel-workspace-daemon-multi-repo-config-dir' under ENV.
ENV is an alist of (VARIABLE . VALUE) the default form reads."
  (let ((process-environment (copy-sequence process-environment)))
    (dolist (pair env) (setenv (car pair) (cdr pair)))
    (let ((zettel-workspace-chesscom-features (equal (getenv "ZETTEL_CHESSCOM") "on")))
      (eval (car (get 'zettel-workspace-daemon-multi-repo-config-dir 'standard-value)) t))))

(ert-deftest zettel-workspace-test-daemon-multi-repo-config-dir-defaults-to-chesscom-while-on ()
  "With the Chess.com features on, the work account root is `~/.claude-chesscom'."
  ;; Act / Assert
  (should (equal (zettel-workspace-test-daemon--multi-repo-config-dir-default
                  '(("MULTI_REPO_CONFIG_DIR" . nil) ("ZETTEL_CHESSCOM" . "on")))
                 (expand-file-name "~/.claude-chesscom"))))

(ert-deftest zettel-workspace-test-daemon-multi-repo-config-dir-has-no-default-while-off ()
  "With the Chess.com features off, no work account root is assumed."
  ;; Act / Assert
  (should (null (zettel-workspace-test-daemon--multi-repo-config-dir-default
                 '(("MULTI_REPO_CONFIG_DIR" . nil) ("ZETTEL_CHESSCOM" . nil))))))

(ert-deftest zettel-workspace-test-daemon-multi-repo-config-dir-is-the-variables-when-set ()
  "`MULTI_REPO_CONFIG_DIR' names the work account root whatever the features."
  ;; Act / Assert
  (should (equal (zettel-workspace-test-daemon--multi-repo-config-dir-default
                  '(("MULTI_REPO_CONFIG_DIR" . "/work/claude") ("ZETTEL_CHESSCOM" . nil)))
                 "/work/claude")))

(ert-deftest zettel-workspace-test-daemon-argv-leaves-out-an-unset-work-root ()
  "With no work root set, the argv states no `--multi-repo-config-dir'."
  ;; Arrange
  (let ((zettel-workspace-daemon-command '("/bin/zettel"))
        (zettel-workspace-daemon-default-config-dir "/a")
        (zettel-workspace-daemon-multi-repo-config-dir nil)
        (zettel-workspace-daemon-metrics-root nil))
    ;; Act
    (let ((argv (zettel-workspace-daemon--argv)))
      ;; Assert
      (should (equal argv '("/bin/zettel" "--default-config-dir" "/a"))))))

(ert-deftest zettel-workspace-test-daemon-environment-states-the-multi-repo-root ()
  "A configured multi-repo root is EXPORTED: the daemon reads it from env.
There is no flag for it, so a root Emacs knows about and does not state is
a root the daemon has never heard of."
  ;; Arrange
  (let ((zettel-workspace-daemon-multi-repo-root "~/workspace"))
    ;; Act
    (let ((env (zettel-workspace-daemon--environment)))
      ;; Assert
      (should (member (format "MULTI_REPO_ROOT=%s"
                              (directory-file-name (expand-file-name "~/workspace")))
                      env)))))

(ert-deftest zettel-workspace-test-daemon-environment-states-one-multi-repo-root ()
  "The stated root REPLACES an inherited one: two would be a split account rule."
  ;; Arrange
  (let* ((zettel-workspace-daemon-multi-repo-root "/roots/mine")
         (process-environment (cons "MULTI_REPO_ROOT=/roots/stale"
                                    process-environment)))
    ;; Act
    (let ((env (zettel-workspace-daemon--environment)))
      ;; Assert
      (should (equal (seq-filter (lambda (entry)
                                   (string-prefix-p "MULTI_REPO_ROOT=" entry))
                                 env)
                     (list "MULTI_REPO_ROOT=/roots/mine"))))))

(ert-deftest zettel-workspace-test-daemon-environment-leaves-an-unset-root-alone ()
  "Nil is \"Emacs has no opinion\", never \"unset what the session carried\"."
  ;; Arrange
  (let* ((zettel-workspace-daemon-multi-repo-root nil)
         (process-environment (cons "MULTI_REPO_ROOT=/roots/inherited"
                                    process-environment)))
    ;; Act
    (let ((env (zettel-workspace-daemon--environment)))
      ;; Assert
      (should (member "MULTI_REPO_ROOT=/roots/inherited" env)))))

(defvar doom-env-file)  ; Doom's `defconst', bound here by each test

(ert-deftest zettel-workspace-test-daemon-environment-names-the-user-env-file ()
  "Doom's env file is named, so every later daemon takes the user's settings from
it."
  ;; Arrange
  (let* ((file (make-temp-file "doom-env"))
         (doom-env-file file))
    (unwind-protect
        ;; Act
        (let ((env (zettel-workspace-daemon--environment)))
          ;; Assert
          (should (member (format "ZETTEL_USER_ENV_FILE=%s" (expand-file-name file)) env)))
      (delete-file file))))

(ert-deftest zettel-workspace-test-daemon-environment-names-no-env-file-when-there-is-none ()
  "With no readable env file, nothing is named and successors inherit."
  ;; Arrange
  (let ((doom-env-file "/no/such/doom/env")
        (process-environment (cons "ZETTEL_USER_ENV_FILE=/stale" process-environment)))
    ;; Act
    (let ((env (zettel-workspace-daemon--environment)))
      ;; Assert
      (should-not (seq-find (lambda (e) (string-prefix-p "ZETTEL_USER_ENV_FILE=" e)) env)))))

(ert-deftest zettel-workspace-test-daemon-environment-names-what-emacs-states ()
  "The variables Emacs states itself are named once, so the env file never
overrides them."
  ;; Arrange
  (let ((zettel-workspace-daemon-multi-repo-root "/roots/mine")
        (process-environment (cons "ZETTEL_EMACS_STATED_ENV=STALE" process-environment)))
    ;; Act
    (let ((env (zettel-workspace-daemon--environment)))
      ;; Assert
      (should (equal (seq-filter (lambda (e) (string-prefix-p "ZETTEL_EMACS_STATED_ENV=" e)) env)
                     (list "ZETTEL_EMACS_STATED_ENV=ZETTEL_STATE_DIR,MULTI_REPO_ROOT"))))))

(ert-deftest zettel-workspace-test-daemon-empty-default-config-dir-refuses-the-launch ()
  "An empty required root REFUSES the spawn instead of buying a status-2 exit."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    (let ((zettel-workspace-daemon-default-config-dir ""))
      ;; Act
      (zettel-workspace-daemon-ensure)
      ;; Assert
      (should (null zettel-workspace-test-daemon--spawns)))))

(ert-deftest zettel-workspace-test-daemon-refused-launch-names-the-missing-flag ()
  "The refusal SAYS which flag has no value, loudly."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    (let ((zettel-workspace-daemon-multi-repo-config-dir "  ")
          (zettel-workspace-daemon-multi-repo-root "/work"))
      ;; Act
      (zettel-workspace-daemon-ensure)
      ;; Assert
      (should (string-match-p "--multi-repo-config-dir"
                              (or zettel-workspace-daemon-launch-failure ""))))))

(ert-deftest zettel-workspace-test-daemon-launch-needs-no-work-root-without-a-work-directory ()
  "With no work directory named, an unset work root refuses nothing."
  ;; Arrange
  (let ((zettel-workspace-daemon-default-config-dir "/a")
        (zettel-workspace-daemon-multi-repo-config-dir nil)
        (zettel-workspace-daemon-multi-repo-root nil))
    ;; Act / Assert
    (should (null (zettel-workspace-daemon--missing-config-flags)))))

(ert-deftest zettel-workspace-test-daemon-refused-launch-raises-the-segment ()
  "A refused launch is drawn in the mode line, not only logged."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    (let ((zettel-workspace-daemon-default-config-dir ""))
      ;; Act
      (zettel-workspace-daemon-ensure)
      ;; Assert
      (should (equal zettel-workspace-daemon-mode-line-segment "daemon: launch failed")))))

(ert-deftest zettel-workspace-test-daemon-early-exit-ends-the-boot-wait ()
  "A daemon that EXITED will never publish an address; the wait ends at once."
  ;; Arrange
  (let ((zettel-workspace-daemon--boot-timer nil)
        (zettel-workspace-daemon--boot-deadline nil)
        (zettel-workspace-daemon--boot-process nil)
        (zettel-workspace-daemon--boot-continuation nil)
        (outcomes nil))
    (cl-letf (((symbol-function 'zettel-workspace-connect-read-daemon-addr) (lambda () nil))
              ((symbol-function 'zettel-workspace-daemon--exited-p) (lambda (proc) (eq proc 'dead)))
              ((symbol-function 'process-exit-status) (lambda (_proc) 2))
              ((symbol-function 'zettel-workspace--frontend-run-log-tail) (lambda () "boom"))
              ((symbol-function 'zettel-workspace--frontend-stdio-log-tail) (lambda () "boom")))
      ;; Act
      (zettel-workspace-daemon--await-address (lambda (address) (push address outcomes)) 'dead)
      ;; Assert
      (should (equal outcomes (list nil))))))

(ert-deftest zettel-workspace-test-daemon-early-exit-surfaces-the-run-log-tail ()
  "The failure carries the run log's last line: WHY it died is the diagnosis."
  ;; Arrange
  (let ((zettel-workspace-daemon--boot-timer nil)
        (zettel-workspace-daemon--boot-deadline nil)
        (zettel-workspace-daemon--boot-process nil)
        (zettel-workspace-daemon--boot-continuation nil)
        (zettel-workspace-daemon-launch-failure nil))
    (cl-letf (((symbol-function 'zettel-workspace-connect-read-daemon-addr) (lambda () nil))
              ((symbol-function 'zettel-workspace-daemon--exited-p) (lambda (proc) (eq proc 'dead)))
              ((symbol-function 'process-exit-status) (lambda (_proc) 2))
              ((symbol-function 'zettel-workspace--frontend-run-log-tail)
               (lambda () "Roots.Default is required"))
              ((symbol-function 'zettel-workspace--frontend-stdio-log-tail)
               (lambda () "exit status 2")))
      ;; Act
      (zettel-workspace-daemon--await-address #'ignore 'dead)
      ;; Assert
      (should (string-match-p "Roots.Default is required"
                              (or zettel-workspace-daemon-launch-failure ""))))))

(ert-deftest zettel-workspace-test-daemon-live-process-keeps-the-boot-wait-polling ()
  "A LIVE daemon that has not published yet is still booting, not dead."
  ;; Arrange
  (let ((zettel-workspace-daemon--boot-timer nil)
        (zettel-workspace-daemon--boot-deadline nil)
        (zettel-workspace-daemon--boot-process nil)
        (zettel-workspace-daemon--boot-continuation nil)
        (zettel-workspace-daemon-launch-failure nil)
        (settled 'none))
    (cl-letf (((symbol-function 'zettel-workspace-connect-read-daemon-addr) (lambda () nil))
              ((symbol-function 'zettel-workspace-daemon--exited-p) (lambda (_proc) nil))
              ((symbol-function 'run-with-timer) (lambda (&rest _) (timer-create))))
      ;; Act
      (zettel-workspace-daemon--await-address (lambda (address) (setq settled address)) 'alive)
      ;; Assert
      (should (eq settled 'none)))))

(ert-deftest zettel-workspace-test-daemon-exited-p-ignores-a-non-process ()
  "A stubbed spawn is not an exit: only a real dead process ends the wait."
  ;; Arrange / Act / Assert
  (should-not (zettel-workspace-daemon--exited-p 'the-daemon-process)))

(ert-deftest zettel-workspace-test-daemon-absent-address-starts-the-daemon ()
  "After a clean build the daemon is started with the detaching spawn argv.
The daemon='s OWN argv is `zettel-workspace-daemon--argv=' and is asserted on
its
own below; what reaches `make-process=' is that list behind the detacher,
because a daemon that dies with this Emacs is not a resident service."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (equal (car (car zettel-workspace-test-daemon--spawns))
                   (zettel-workspace-daemon--spawn-argv)))))

(ert-deftest zettel-workspace-test-daemon-start-exports-the-state-root-explicitly ()
  "ONE state root is the cross-system contract, and it is STATED, not inherited."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (member (format "ZETTEL_STATE_DIR=%s"
                            (directory-file-name (zettel-workspace--global-state-dir)))
                    (cdr (car zettel-workspace-test-daemon--spawns))))))

(ert-deftest zettel-workspace-test-daemon-start-exports-exactly-one-state-root ()
  "An inherited second value would be a silent split-brain."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    (let ((process-environment (cons "ZETTEL_STATE_DIR=/somewhere/stale"
                                     process-environment)))
      ;; Act
      (zettel-workspace-daemon-ensure))
    ;; Assert
    (should (= 1 (seq-count (lambda (entry)
                              (string-prefix-p "ZETTEL_STATE_DIR=" entry))
                            (cdr (car zettel-workspace-test-daemon--spawns)))))))

(ert-deftest zettel-workspace-test-daemon-start-waits-for-the-address ()
  "The daemon's published address IS its readiness; nothing else is probed."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (eq (cdr (car zettel-workspace-test-daemon--timers))
                #'zettel-workspace-daemon--boot-tick))))

(ert-deftest zettel-workspace-test-daemon-boot-tick-links-once-the-address-appears ()
  "An address that appears is what the link is stood on."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    (zettel-workspace-daemon-ensure)
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001")
    ;; Act
    (zettel-workspace-daemon--boot-tick)
    ;; Assert
    (should (= zettel-workspace-test-daemon--link-connect-calls 1))))

(ert-deftest zettel-workspace-test-daemon-cold-start-logs-own-adopted ()
  "A daemon THIS Emacs cold-started is stated as its OWN before linking.
The adopt path reports provenance from the probe verdict; a cold start
never probes, so without this the own-spawn path publishes no provenance
at all and the log cannot say whose daemon the session attached to."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    (zettel-workspace-daemon-ensure)
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace--frontend-daemon-process 'the-daemon-process)
    (cl-letf (((symbol-function 'process-live-p)
               (lambda (object) (eq object 'the-daemon-process))))
      ;; Act
      (zettel-workspace-daemon--boot-tick)
      ;; Assert
      (should (zettel-workspace-test-daemon--logged-p :info "elisp.daemon.own-adopted")))))

(ert-deftest zettel-workspace-test-daemon-cold-start-whose-daemon-died-logs-foreign-adopted ()
  "A cold start whose own child is GONE by the time an address appears is foreign.
The address was published by something this Emacs no longer owns, so the
provenance line must not claim it -- the same liveness question the adopt
path asks."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    (zettel-workspace-daemon-ensure)
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace--frontend-daemon-process nil)
    ;; Act
    (zettel-workspace-daemon--boot-tick)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p :info "elisp.daemon.foreign-adopted"))))

(ert-deftest zettel-workspace-test-daemon-boot-timeout-gives-up-loudly ()
  "A daemon that never publishes an address has not booted."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    (zettel-workspace-daemon-ensure)
    (setq zettel-workspace-daemon--boot-deadline (- (float-time) 1))
    ;; Act
    (zettel-workspace-daemon--boot-tick)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p :error "elisp.daemon.boot-timeout"))))

(ert-deftest zettel-workspace-test-daemon-boot-timeout-settles-the-continuation-with-nil ()
  "A caller must never be left waiting on a callback that will not come."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (let ((outcome :unset))
      (setq zettel-workspace-test-daemon--address nil)
      (zettel-workspace-daemon-ensure (lambda (conn) (setq outcome conn)))
      (setq zettel-workspace-daemon--boot-deadline (- (float-time) 1))
      ;; Act
      (zettel-workspace-daemon--boot-tick)
      ;; Assert
      (should (null outcome)))))

(ert-deftest zettel-workspace-test-daemon-missing-binary-starts-nothing ()
  "A build that produced no binary is not a daemon to start."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil
          zettel-workspace-test-daemon--existing-paths (list zettel-workspace-daemon-build-script))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (null zettel-workspace-test-daemon--spawns))))

;;;; ---- The build failure path ----

(ert-deftest zettel-workspace-test-daemon-build-failure-starts-nothing ()
  "A failed build must never be followed by a start of a stale binary."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil
          zettel-workspace-test-daemon--build-exit 2)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (null zettel-workspace-test-daemon--spawns))))

(ert-deftest zettel-workspace-test-daemon-build-failure-shows-the-capture-buffer ()
  "The build's own output is what diagnoses it, so it is put in front of the user."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil
          zettel-workspace-test-daemon--build-exit 2)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (member zettel-workspace-daemon-build-buffer
                    (mapcar #'buffer-name zettel-workspace-test--popups-shown)))))

(ert-deftest zettel-workspace-test-daemon-build-failure-warns ()
  "A build failure is a WARNING on the durable record."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil
          zettel-workspace-test-daemon--build-exit 2)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p :warn "elisp.daemon.build-failed"))))

(ert-deftest zettel-workspace-test-daemon-build-failure-raises-the-mode-line-segment ()
  "The standing failure is visible without reading a log."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil
          zettel-workspace-test-daemon--build-exit 2)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (equal zettel-workspace-daemon-mode-line-segment "daemon: build failed"))))

(ert-deftest zettel-workspace-test-daemon-build-failure-is-not-retried ()
  "There is NO automatic retry; the interactive ensure is the retry."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil
          zettel-workspace-test-daemon--build-exit 2)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (= (length zettel-workspace-test-daemon--build-runs) 1))))

(ert-deftest zettel-workspace-test-daemon-successful-build-clears-a-standing-failure ()
  "A build that works takes the failure segment down.
The segment then carries the short-lived \"built in N.Ns\" note, which is
the same segment reporting the new state — what must be gone is the
FAILURE, and it is gone from both the state and the text."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil
          zettel-workspace-daemon-build-failure "an earlier failure"
          zettel-workspace-daemon-mode-line-segment "daemon: build failed")
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (null zettel-workspace-daemon-build-failure))
    (should-not (equal zettel-workspace-daemon-mode-line-segment "daemon: build failed"))))

(ert-deftest zettel-workspace-test-daemon-missing-build-script-is-a-failure ()
  "An absent script is the installation being broken, not a run that failed."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil
          zettel-workspace-test-daemon--existing-paths nil)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p
             :error "elisp.daemon.build-script-missing"))))

;;;; ---- An answering daemon is ADOPTED ----

(ert-deftest zettel-workspace-test-daemon-healthy-answer-is-adopted ()
  "A daemon that answers is adopted; nothing is built and nothing is started."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001")
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (null zettel-workspace-test-daemon--spawns))))

(ert-deftest zettel-workspace-test-daemon-healthy-answer-builds-nothing ()
  "Adoption costs no build: the running daemon is the one that serves."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001")
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (null zettel-workspace-test-daemon--build-runs))))

(ert-deftest zettel-workspace-test-daemon-healthy-answer-links ()
  "Adoption means standing the link on the daemon that is already there."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001")
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (= zettel-workspace-test-daemon--link-connect-calls 1))))

(ert-deftest zettel-workspace-test-daemon-foreign-adoption-is-logged-at-info ()
  "Adopting a daemon this Emacs did not spawn is STATED, not inferred."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace--frontend-daemon-process nil)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p :info "elisp.daemon.foreign-adopted"))))

(ert-deftest zettel-workspace-test-daemon-own-daemon-adoption-is-not-called-foreign ()
  "A daemon THIS Emacs spawned is its own, whatever the address file says.
`process-live-p' is the liveness question, and the harness's spawn stub
answers with a symbol rather than a real process — so the answer is
stubbed too, which is the only external thing about this branch."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace--frontend-daemon-process 'the-daemon-process)
    (cl-letf (((symbol-function 'process-live-p)
               (lambda (object) (eq object 'the-daemon-process))))
      ;; Act
      (zettel-workspace-daemon-ensure)
      ;; Assert
      (should-not (zettel-workspace-test-daemon--logged-p
                   :info "elisp.daemon.foreign-adopted")))))

(ert-deftest zettel-workspace-test-daemon-ensure-failure-releases-the-in-flight-flag ()
  "A signal out of the ensure must not leave cold start refusing forever."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    (cl-letf (((symbol-function 'zettel-workspace--frontend-artifact-exists-p)
               (lambda (_path) (error "the build boundary exploded"))))
      ;; Act
      (should-error (zettel-workspace-daemon-ensure))
      ;; Assert
      (should-not zettel-workspace-daemon--ensure-in-flight))))

(ert-deftest zettel-workspace-test-daemon-ensure-failure-is-recorded-at-error ()
  "The signal is re-raised, but it is on the record before it leaves."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    (cl-letf (((symbol-function 'zettel-workspace--frontend-artifact-exists-p)
               (lambda (_path) (error "the build boundary exploded"))))
      ;; Act
      (should-error (zettel-workspace-daemon-ensure))
      ;; Assert
      (should (zettel-workspace-test-daemon--logged-p :error "elisp.daemon.ensure-failed")))))

(ert-deftest zettel-workspace-test-daemon-unhealthy-answer-is-still-adopted ()
  "UNHEALTHY IS AN ANSWER: a daemon that is there is never replaced blindly."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--health-answer
          (list :response (list :arm :success
                                :value (list :arm :unhealthy
                                             :value (list :faults
                                                          (list (list :detail "store unreachable")))))))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (null zettel-workspace-test-daemon--spawns))))

(ert-deftest zettel-workspace-test-daemon-unhealthy-answer-warns ()
  "An adopted daemon's faults are surfaced, not swallowed."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--health-answer
          (list :response (list :arm :success
                                :value (list :arm :unhealthy
                                             :value (list :faults
                                                          (list (list :detail "store unreachable")))))))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p :warn "elisp.daemon.adopted-unhealthy"))))

(ert-deftest zettel-workspace-test-daemon-unhealthy-faults-reach-the-health-buffer ()
  "Each fault's dynamic detail is what a doctor report reads."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--health-answer
          (list :response (list :arm :success
                                :value (list :arm :unhealthy
                                             :value (list :faults
                                                          (list (list :detail "store unreachable")))))))
    (with-current-buffer (get-buffer-create "*zettel-workspace-health*") (erase-buffer))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (string-search "store unreachable"
                           (with-current-buffer "*zettel-workspace-health*" (buffer-string))))))

(ert-deftest zettel-workspace-test-daemon-health-error-arm-still-counts-as-an-answer ()
  "A daemon that REFUSES the health question still proved it is listening."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--health-answer
          (list :response (list :arm :error :value nil)))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (null zettel-workspace-test-daemon--spawns))))

;;;; ---- A stale address file ----

(ert-deftest zettel-workspace-test-daemon-transport-failure-is-a-stale-address ()
  "Only a TRANSPORT failure proves nobody is listening."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--health-answer
          (list :failure (list :kind :transport :message "connection refused")))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p :warn "elisp.daemon.stale-addr"))))

(ert-deftest zettel-workspace-test-daemon-stale-address-is-treated-as-absent ()
  "A file left behind by a dead daemon leads to a build and a start."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--health-answer
          (list :failure (list :kind :transport :message "connection refused")))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should zettel-workspace-test-daemon--spawns)))

(ert-deftest zettel-workspace-test-daemon-stale-address-file-is-removed-before-the-build ()
  "The corpse's `daemon.addr' goes before a fresh daemon is built."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--health-answer
          (list :failure (list :kind :transport :message "connection refused")))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should-not (file-exists-p zettel-workspace-test-daemon--addr-file))))

(ert-deftest zettel-workspace-test-daemon-stale-address-removal-is-recorded ()
  "Removing another process's leftover file is stated, never silent."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--health-answer
          (list :failure (list :kind :transport :message "connection refused")))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p
             :info "elisp.daemon.stale-addr-removed"))))

(ert-deftest zettel-workspace-test-daemon-boot-wait-refuses-the-address-it-judged-stale ()
  "A `daemon.addr' still holding the dead address is not the new daemon booting.
A cold start read the dead 127.0.0.1:58161 back three milliseconds after
the spawn, called the daemon booted, and linked to a refused port."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange: the probe refuses, and the file survives the removal.
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--health-answer
          (list :failure (list :kind :transport :message "connection refused")))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert: the ensure did not settle on the dead address.
    (should (= zettel-workspace-test-daemon--link-connect-calls 0))))

(ert-deftest zettel-workspace-test-daemon-boot-wait-records-the-refused-address ()
  "The refusal is stated so a log reader sees WHY boot kept waiting."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--health-answer
          (list :failure (list :kind :transport :message "connection refused")))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p
             :info "elisp.daemon.boot-addr-rejected"))))

(ert-deftest zettel-workspace-test-daemon-boot-wait-accepts-the-new-daemons-address ()
  "An advertisement NAMING A PID is the daemon we started, and it is accepted.
The refused file was a pid-less legacy one; every current daemon names its
pid, so its advertisement is never the one refused."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--health-answer
          (list :failure (list :kind :transport :message "connection refused")))
    (zettel-workspace-daemon-ensure)
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9002"
          zettel-workspace-test-daemon--addr-pid 5151)
    ;; Act
    (zettel-workspace-daemon--boot-tick)
    ;; Assert
    (should (= zettel-workspace-test-daemon--link-connect-calls 1))))

;;;; ---- An advertisement whose advertiser is dead ----

(ert-deftest zettel-workspace-test-daemon-dead-advertiser-addr-is-noted-at-info ()
  "A pid that names no live process is recorded at INFO as left for the boot."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange: an advertisement whose pid is not among the live pids.
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--addr-pid 4242
          zettel-workspace-test-daemon--alive-pids nil)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p
             :info "elisp.daemon.addr-dead-advertiser-left address=\"127.0.0.1:9001\" pid=4242"))))

(ert-deftest zettel-workspace-test-daemon-dead-advertiser-is-not-dialled ()
  "A dead advertiser's address is absent, so the probe never runs."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--addr-pid 4242
          zettel-workspace-test-daemon--alive-pids nil)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert: no dial means the health probe was never asked.
    (should (= zettel-workspace-test-daemon--health-calls 0))))

(ert-deftest zettel-workspace-test-daemon-dead-advertiser-records-no-transport-warn ()
  "A dead advertiser earns none of the stale-addr transport records."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange: a transport-failing health answer would fire the stale-addr
    ;; warn IF the probe were taken, so its absence proves the probe was not.
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--addr-pid 4242
          zettel-workspace-test-daemon--alive-pids nil
          zettel-workspace-test-daemon--health-answer
          (list :failure (list :kind :transport :message "connection refused")))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should-not (zettel-workspace-test-daemon--logged-p :warn "elisp.daemon.stale-addr"))))

(ert-deftest zettel-workspace-test-daemon-dead-advertiser-file-is-left-for-the-boot ()
  "The dead advertiser's `daemon.addr' stays: it is the booting daemon's evidence.
On 2026-11-21 Emacs deleted it and the new daemon never recorded the panic."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--addr-pid 4242
          zettel-workspace-test-daemon--alive-pids nil)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (file-exists-p zettel-workspace-test-daemon--addr-file))))

(ert-deftest zettel-workspace-test-daemon-dead-advertiser-pid-is-given-to-the-boot-wait ()
  "The boot wait refuses the dead advertiser by its PID."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--addr-pid 4242
          zettel-workspace-test-daemon--alive-pids nil)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (eql zettel-workspace-daemon--boot-rejected-pid 4242))))

(ert-deftest zettel-workspace-test-daemon-dead-advertiser-successor-at-the-same-address-links ()
  "The new daemon advertising the SAME shared address under its own pid is
readiness.
On 2026-11-21 the boot wait rejected by address, refused the live daemon's
advertisement for 30 seconds, and logged a boot-timeout ERROR."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:59704")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:59704"
          zettel-workspace-test-daemon--addr-pid 78035
          zettel-workspace-test-daemon--alive-pids nil)
    (zettel-workspace-daemon-ensure)
    (setq zettel-workspace-test-daemon--addr-pid 14617)
    ;; Act
    (zettel-workspace-daemon--boot-tick)
    ;; Assert
    (should (= zettel-workspace-test-daemon--link-connect-calls 1))))

;;;; ---- The boot wait identifies an advertisement by its pid ----

(defun zettel-workspace-test-daemon--count-logged (level substring)
  "Return how many LEVEL entries containing SUBSTRING were recorded."
  (seq-count (lambda (entry)
               (and (eq (car entry) level)
                    (string-search substring (cdr entry))))
             zettel-workspace-test-daemon--logs))

(ert-deftest zettel-workspace-test-daemon-boot-tick-rejected-pid-is-not-readiness ()
  "A file naming the rejected pid is not the new daemon, at any address."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (let ((settled 'none))
      (setq zettel-workspace-test-daemon--address "127.0.0.1:59704"
            zettel-workspace-test-daemon--addr-pid 4242)
      (zettel-workspace-daemon--await-address (lambda (address) (setq settled address)) nil 4242)
      ;; Act
      (zettel-workspace-daemon--boot-tick)
      ;; Assert
      (should (eq settled 'none)))))

(ert-deftest zettel-workspace-test-daemon-boot-tick-rejection-is-logged-once-per-wait ()
  "Reading the rejected advertisement on every tick records it once, not per tick."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:59704"
          zettel-workspace-test-daemon--addr-pid 4242)
    (zettel-workspace-daemon--await-address #'ignore nil 4242)
    ;; Act
    (zettel-workspace-daemon--boot-tick)
    (zettel-workspace-daemon--boot-tick)
    ;; Assert
    (should (= (zettel-workspace-test-daemon--count-logged
                :info "elisp.daemon.boot-addr-rejected address=\"127.0.0.1:59704\" pid=4242")
               1))))

(ert-deftest zettel-workspace-test-daemon-boot-tick-other-pid-at-the-same-address-is-readiness ()
  "A different pid at the SAME address as the rejected one is the new daemon."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (let ((settled 'none))
      (setq zettel-workspace-test-daemon--address "127.0.0.1:59704"
            zettel-workspace-test-daemon--addr-pid 4242)
      (zettel-workspace-daemon--await-address (lambda (address) (setq settled address)) nil 4242)
      (setq zettel-workspace-test-daemon--addr-pid 5151)
      ;; Act
      (zettel-workspace-daemon--boot-tick)
      ;; Assert
      (should (equal settled "127.0.0.1:59704")))))

(ert-deftest zettel-workspace-test-daemon-boot-tick-without-a-rejection-takes-any-advertisement ()
  "With no rejected pid, the first advertisement read is readiness."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (let ((settled 'none))
      (setq zettel-workspace-test-daemon--address "127.0.0.1:59704"
            zettel-workspace-test-daemon--addr-pid 4242)
      ;; Act: the wait polls once inline.
      (zettel-workspace-daemon--await-address (lambda (address) (setq settled address)) nil nil)
      ;; Assert
      (should (equal settled "127.0.0.1:59704")))))

(ert-deftest zettel-workspace-test-daemon-boot-tick-pid-less-rejection-refuses-a-legacy-file ()
  "A `pid-less' rejection refuses an advertisement that names no pid."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (let ((settled 'none))
      (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
            zettel-workspace-test-daemon--addr-pid nil)
      ;; Act
      (zettel-workspace-daemon--await-address (lambda (address) (setq settled address)) nil 'pid-less)
      ;; Assert
      (should (eq settled 'none)))))

(ert-deftest zettel-workspace-test-daemon-boot-tick-unreadable-pid-is-not-readiness ()
  "A pid read that fails while a rejection stands is not readiness, and it WARNs."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (let ((settled 'none))
      (setq zettel-workspace-test-daemon--address "127.0.0.1:59704")
      (cl-letf (((symbol-function 'zettel-workspace-connect-read-daemon-addr-pid)
                 (lambda () (error "the file vanished mid-read"))))
        ;; Act
        (zettel-workspace-daemon--await-address (lambda (address) (setq settled address)) nil 4242))
      ;; Assert
      (should (eq settled 'none))
      (should (zettel-workspace-test-daemon--logged-p :warn "elisp.daemon.boot-addr-pid-unreadable")))))

;;;; ---- A live advertiser whose probe failed ----

(ert-deftest zettel-workspace-test-daemon-probe-refused-live-advertiser-file-is-kept ()
  "A live process's advertisement is never Emacs's to delete, even when its probe
failed."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--addr-pid 4242
          zettel-workspace-test-daemon--alive-pids '(4242)
          zettel-workspace-test-daemon--health-answer
          (list :failure (list :kind :transport :message "connection refused")))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (file-exists-p zettel-workspace-test-daemon--addr-file))
    (should-not (zettel-workspace-test-daemon--logged-p :info "elisp.daemon.stale-addr-removed"))))

(ert-deftest zettel-workspace-test-daemon-probe-refused-live-advertiser-pid-is-rejected ()
  "The spawn after a failed probe of a live advertiser refuses that pid as
readiness."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--addr-pid 4242
          zettel-workspace-test-daemon--alive-pids '(4242)
          zettel-workspace-test-daemon--health-answer
          (list :failure (list :kind :transport :message "connection refused")))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should zettel-workspace-test-daemon--spawns)
    (should (eql zettel-workspace-daemon--boot-rejected-pid 4242))))

(ert-deftest zettel-workspace-test-daemon-legacy-stale-addr-removal-failure-is-an-error ()
  "A legacy file that cannot be removed is recorded at ERROR, never swallowed."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--addr-pid nil
          zettel-workspace-test-daemon--health-answer
          (list :failure (list :kind :transport :message "connection refused")))
    (cl-letf (((symbol-function 'delete-file)
               (lambda (&rest _) (signal 'file-error '("Removing old name" "permission denied")))))
      ;; Act
      (zettel-workspace-daemon-ensure))
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p :error "elisp.daemon.stale-addr-remove-failed"))))

(ert-deftest zettel-workspace-test-daemon-dead-advertiser-spawns-a-fresh-daemon ()
  "A dead advertiser leads straight to a build and a start."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--addr-pid 4242
          zettel-workspace-test-daemon--alive-pids nil)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should zettel-workspace-test-daemon--spawns)))

(ert-deftest zettel-workspace-test-daemon-alive-advertiser-that-is-unreachable-still-warns ()
  "A LIVE pid whose daemon refuses the connection is a real transport fault."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange: the advertiser is alive, but its daemon answers nothing.
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--addr-pid 4242
          zettel-workspace-test-daemon--alive-pids '(4242)
          zettel-workspace-test-daemon--health-answer
          (list :failure (list :kind :transport :message "connection refused")))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p :warn "elisp.daemon.stale-addr"))))

(ert-deftest zettel-workspace-test-daemon-alive-advertiser-that-answers-is-adopted ()
  "A LIVE pid whose daemon answers is dialled and adopted, never respawned."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--addr-pid 4242
          zettel-workspace-test-daemon--alive-pids '(4242))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert: it dialled, and it did not spawn.
    (should (= zettel-workspace-test-daemon--health-calls 1))
    (should (null zettel-workspace-test-daemon--spawns))))

(ert-deftest zettel-workspace-test-daemon-pid-less-legacy-advertisement-is-dialled ()
  "A LEGACY file names no pid, so the cold start falls through to the dial."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange: no advertised pid, and a daemon that refuses the connection.
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace-test-daemon--addr-pid nil
          zettel-workspace-test-daemon--health-answer
          (list :failure (list :kind :transport :message "connection refused")))
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert: the legacy path dials and then records the stale address.
    (should (= zettel-workspace-test-daemon--health-calls 1))
    (should (zettel-workspace-test-daemon--logged-p :warn "elisp.daemon.stale-addr"))))

(ert-deftest zettel-workspace-test-daemon-advertiser-alive-p-reports-a-live-process ()
  "`process-attributes' answering for a pid means the advertiser is alive."
  (zettel-workspace-test-daemon--with-harness
    (cl-letf (((symbol-function 'process-attributes)
               (lambda (_pid) (list (cons 'state "R")))))
      ;; Arrange, Act, Assert.
      (should (zettel-workspace-daemon--advertiser-alive-p 4242)))))

(ert-deftest zettel-workspace-test-daemon-advertiser-alive-p-reports-a-dead-process ()
  "`process-attributes' answering nil means the advertiser is gone."
  (zettel-workspace-test-daemon--with-harness
    (cl-letf (((symbol-function 'process-attributes) (lambda (_pid) nil)))
      ;; Arrange, Act, Assert.
      (should-not (zettel-workspace-daemon--advertiser-alive-p 4242)))))

(ert-deftest zettel-workspace-test-daemon-advertiser-alive-p-rejects-a-nonpositive-pid ()
  "A non-positive pid is no advertiser at all, never probed for liveness."
  (zettel-workspace-test-daemon--with-harness
    (cl-letf (((symbol-function 'process-attributes)
               (lambda (_pid) (error "process-attributes must not be reached"))))
      ;; Arrange, Act, Assert.
      (should-not (zettel-workspace-daemon--advertiser-alive-p 0)))))

(ert-deftest zettel-workspace-test-daemon-own-daemons-exit-leaves-its-address-file ()
  "A daemon THIS Emacs spawned keeps its pid-naming address file when it dies.
Only a daemon removes an advertisement that names a pid; the next boot
replaces it."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    (zettel-workspace-daemon-ensure)
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001")
    (zettel-workspace-daemon--boot-tick)
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    ;; The file still carries the exited daemon's own pid.
    (setq zettel-workspace--frontend-daemon-process 'the-daemon-process
          zettel-workspace-test-daemon--addr-pid zettel-workspace-test-daemon--own-pid)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'process-exit-status) (lambda (_proc) 1)))
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "killed\n"))
    ;; Assert
    (should (file-exists-p zettel-workspace-test-daemon--addr-file))
    (should-not zettel-workspace-daemon--own-address)))

(ert-deftest zettel-workspace-test-daemon-own-daemons-exit-keeps-a-successors-address ()
  "A file that has moved on belongs to another daemon and is left alone."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    (zettel-workspace-daemon-ensure)
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001")
    (zettel-workspace-daemon--boot-tick)
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9002")
    ;; The successor's file carries the successor's pid.
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9002"
          zettel-workspace-test-daemon--addr-pid 5151
          zettel-workspace--frontend-daemon-process 'the-daemon-process)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'process-exit-status) (lambda (_proc) 0)))
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n"))
    ;; Assert
    (should (file-exists-p zettel-workspace-test-daemon--addr-file))))


;;;; ---- The level of an exit follows who asked for it ----

(ert-deftest zettel-workspace-test-daemon-a-requested-exit-is-recorded-at-info ()
  "The daemon obeying a shutdown this editor asked for is not a warning."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange: the editor asks, and the daemon accepts.
    (zettel-workspace-frontend-daemon-stop)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'process-exit-status) (lambda (_proc) 0)))
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n"))
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p
             :info "elisp.daemon.exited status=0 event=finished requested=t"))))

(ert-deftest zettel-workspace-test-daemon-a-requested-exit-raises-no-warning ()
  "The requested exit is recorded ONCE, and not also at WARN."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-frontend-daemon-stop)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'process-exit-status) (lambda (_proc) 0)))
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n"))
    ;; Assert
    (should-not (zettel-workspace-test-daemon--logged-p :warn "elisp.daemon.exited"))))

(ert-deftest zettel-workspace-test-daemon-an-unrequested-clean-exit-stays-a-warning ()
  "A daemon leaving on its own stopped work this editor believed was served."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange: nothing asked.
    (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'process-exit-status) (lambda (_proc) 0)))
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n"))
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p
             :warn "elisp.daemon.exited status=0 event=finished requested=nil"))))

(ert-deftest zettel-workspace-test-daemon-a-clean-exit-during-a-handover-is-info ()
  "The outgoing daemon of a rolling deploy exits on its own announcement: INFO."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange: a successor stands.
    (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'process-exit-status) (lambda (_proc) 0))
              ((symbol-function 'zettel-workspace-link-successor) (lambda () 'the-successor))
              ((symbol-function 'zettel-workspace-link-successor-pending-p) (lambda () nil)))
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n"))
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p
             :info "elisp.daemon.exited status=0 event=finished requested=handover"))))

(ert-deftest zettel-workspace-test-daemon-a-clean-exit-with-a-successor-pending-is-info ()
  "A successor dialed but not yet accepted is still an announced handover."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange: a successor is pending.
    (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'process-exit-status) (lambda (_proc) 0))
              ((symbol-function 'zettel-workspace-link-successor) (lambda () nil))
              ((symbol-function 'zettel-workspace-link-successor-pending-p) (lambda () t)))
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n"))
    ;; Assert
    (should-not (zettel-workspace-test-daemon--logged-p :warn "elisp.daemon.exited"))))

(ert-deftest zettel-workspace-test-daemon-a-failed-exit-during-a-handover-is-still-an-error ()
  "A non-zero exit is the daemon's own failure even mid-handover."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'process-exit-status) (lambda (_proc) 2))
              ((symbol-function 'zettel-workspace-link-successor) (lambda () 'the-successor))
              ((symbol-function 'zettel-workspace-link-successor-pending-p) (lambda () nil)))
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "exited abnormally with code 2\n"))
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p :error "elisp.daemon.exited status=2"))))

(ert-deftest zettel-workspace-test-daemon-an-unrequested-failed-exit-is-an-error ()
  "A non-zero status is the daemon reporting its own failure."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'process-exit-status) (lambda (_proc) 2)))
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "exited abnormally\n"))
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p
             :error "elisp.daemon.exited status=2 event=exited abnormally requested=nil"))))

;;;; ---- An exit the daemon announced is its planned stand-down ----
;;
;; Regression, 2026-10-03: a bounce asked the daemon to stand down from
;; outside this editor; the daemon announced its ending on its `WatchDaemon'
;; stream and exited, and the exit's sentinel ran BEFORE the stream's ending
;; was read, so `elisp.daemon.exited ... requested=nil' was a WARN.

(defmacro zettel-workspace-test-daemon--with-own-linked-daemon (&rest body)
  "Run BODY with this Emacs's own daemon at 127.0.0.1:9001 serving the link.
`conn' is bound to the link\='s connection."
  (declare (indent 0))
  `(let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
     (setq zettel-workspace--frontend-daemon-process 'the-daemon-process
           zettel-workspace-daemon--own-address "127.0.0.1:9001"
           zettel-workspace-test-daemon--link-live conn)
     (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
               ((symbol-function 'process-exit-status) (lambda (_proc) 0)))
       ,@body)))

(ert-deftest zettel-workspace-test-daemon-an-exit-ahead-of-its-link-edge-writes-no-warning ()
  "The exit of the daemon the link still stands on waits for the link's word."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--with-own-linked-daemon
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n")
      ;; Assert
      (should-not (zettel-workspace-test-daemon--logged-p :warn "elisp.daemon.exited")))))

(ert-deftest zettel-workspace-test-daemon-an-exit-after-its-handover-promoted-is-info ()
  "The successor was promoted off this daemon first; its exit is the handover's."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--with-own-linked-daemon
      ;; Arrange: the promotion, then the link standing on the successor.
      (zettel-workspace-daemon-on-link-promote conn (zettel-workspace-connect-open "127.0.0.1:9002"))
      (setq zettel-workspace-test-daemon--link-live (zettel-workspace-connect-open "127.0.0.1:9002"))
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n")
      ;; Assert
      (should (zettel-workspace-test-daemon--logged-p
               :info "elisp.daemon.exited status=0 event=finished requested=handover")))))

(ert-deftest zettel-workspace-test-daemon-an-exit-after-its-handover-promoted-writes-no-warning ()
  "No WARN for the outgoing daemon of a completed handover."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--with-own-linked-daemon
      ;; Arrange
      (zettel-workspace-daemon-on-link-promote conn (zettel-workspace-connect-open "127.0.0.1:9002"))
      (setq zettel-workspace-test-daemon--link-live (zettel-workspace-connect-open "127.0.0.1:9002"))
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n")
      ;; Assert
      (should-not (zettel-workspace-test-daemon--logged-p :warn "elisp.daemon.exited")))))

(ert-deftest zettel-workspace-test-daemon-a-parked-exit-decided-by-a-promotion-is-info ()
  "An exit parked on the link it stood on is the handover's when that link
promotes."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--with-own-linked-daemon
      ;; Arrange
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n")
      ;; Act
      (zettel-workspace-daemon-on-link-promote conn (zettel-workspace-connect-open "127.0.0.1:9002"))
      ;; Assert
      (should (zettel-workspace-test-daemon--logged-p
               :info "elisp.daemon.exited status=0 event=finished requested=handover")))))

(ert-deftest zettel-workspace-test-daemon-a-promotion-off-another-daemon-excuses-nothing ()
  "A promotion off a daemon this Emacs did not spawn names no process."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--with-own-linked-daemon
      ;; Act
      (zettel-workspace-daemon-on-link-promote (zettel-workspace-connect-open "127.0.0.1:9555")
                                         (zettel-workspace-connect-open "127.0.0.1:9002"))
      ;; Assert
      (should-not zettel-workspace-daemon--handed-over))))

(ert-deftest zettel-workspace-test-daemon-a-parked-exit-whose-link-went-down-planned-is-info ()
  "A parked exit whose link then carried the planned ending is INFO, announced."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--with-own-linked-daemon
      ;; Arrange
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n")
      ;; Act
      (let ((zettel-workspace-link-down-planned t))
        (zettel-workspace-daemon-on-link-down conn))
      ;; Assert
      (should (zettel-workspace-test-daemon--logged-p
               :info "elisp.daemon.exited status=0 event=finished requested=announced")))))

(ert-deftest zettel-workspace-test-daemon-a-parked-exit-whose-link-died-unannounced-is-a-warning ()
  "A parked exit whose link died with no ending is the unasked departure: WARN."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--with-own-linked-daemon
      ;; Arrange
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n")
      ;; Act
      (zettel-workspace-daemon-on-link-down conn)
      ;; Assert
      (should (zettel-workspace-test-daemon--logged-p
               :warn "elisp.daemon.exited status=0 event=finished requested=nil")))))

(ert-deftest zettel-workspace-test-daemon-an-exit-after-a-planned-link-down-is-info ()
  "The link went down planned first; the exit that follows is INFO, announced."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--with-own-linked-daemon
      ;; Arrange
      (let ((zettel-workspace-link-down-planned t))
        (zettel-workspace-daemon-on-link-down conn))
      (setq zettel-workspace-test-daemon--link-live nil)
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n")
      ;; Assert
      (should (zettel-workspace-test-daemon--logged-p
               :info "elisp.daemon.exited status=0 event=finished requested=announced")))))

(ert-deftest zettel-workspace-test-daemon-an-exit-after-an-unannounced-link-down-is-a-warning ()
  "The link died with no ending first; the exit that follows stays a WARN."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--with-own-linked-daemon
      ;; Arrange
      (zettel-workspace-daemon-on-link-down conn)
      (setq zettel-workspace-test-daemon--link-live nil)
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n")
      ;; Assert
      (should (zettel-workspace-test-daemon--logged-p
               :warn "elisp.daemon.exited status=0 event=finished requested=nil")))))

(ert-deftest zettel-workspace-test-daemon-an-announced-exit-with-a-failed-status-is-an-error ()
  "A non-zero status is the daemon's own failure, announced or not."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--with-own-linked-daemon
      ;; Arrange
      (let ((zettel-workspace-link-down-planned t))
        (zettel-workspace-daemon-on-link-down conn))
      (setq zettel-workspace-test-daemon--link-live nil)
      (cl-letf (((symbol-function 'process-exit-status) (lambda (_proc) 2)))
        ;; Act
        (zettel-workspace-daemon--sentinel 'the-daemon-process "exited abnormally\n"))
      ;; Assert
      (should (zettel-workspace-test-daemon--logged-p
               :error "elisp.daemon.exited status=2 event=exited abnormally requested=nil")))))

(ert-deftest zettel-workspace-test-daemon-a-planned-link-down-of-another-daemon-excuses-nothing ()
  "An ending announced on another daemon's link does not excuse this one's exit."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--with-own-linked-daemon
      ;; Arrange
      (let ((zettel-workspace-link-down-planned t))
        (zettel-workspace-daemon-on-link-down (zettel-workspace-connect-open "127.0.0.1:9002")))
      (setq zettel-workspace-test-daemon--link-live nil)
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n")
      ;; Assert
      (should (zettel-workspace-test-daemon--logged-p
               :warn "elisp.daemon.exited status=0 event=finished requested=nil")))))

(ert-deftest zettel-workspace-test-daemon-a-parked-exit-is-recorded-at-the-next-spawn ()
  "A parked exit that never got its link's word is recorded, never dropped."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--with-own-linked-daemon
      ;; Arrange
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n")
      (setq zettel-workspace-test-daemon--link-live nil
            zettel-workspace-test-daemon--address nil)
      ;; Act
      (zettel-workspace-daemon-ensure)
      ;; Assert
      (should (zettel-workspace-test-daemon--logged-p
               :warn "elisp.daemon.exited status=0 event=finished requested=nil decided-by=next-spawn")))))

(ert-deftest zettel-workspace-test-daemon-a-request-excuses-only-the-exit-it-ordered ()
  "The order is CONSUMED, so the next departure is heard in full."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange: one requested exit has already been recorded.
    (zettel-workspace-frontend-daemon-stop)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'process-exit-status) (lambda (_proc) 0)))
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n")
      ;; Act: a second daemon goes away with nothing having asked.
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n"))
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p
             :warn "elisp.daemon.exited status=0 event=finished requested=nil"))))

(ert-deftest zettel-workspace-test-daemon-a-refused-stop-withdraws-the-request ()
  "A shutdown the daemon refused excuses no later departure."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--shutdown-answer
          (list :response (list :arm :error :value nil)))
    (zettel-workspace-frontend-daemon-stop)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'process-exit-status) (lambda (_proc) 0)))
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n"))
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p
             :warn "elisp.daemon.exited status=0 event=finished requested=nil"))))

(ert-deftest zettel-workspace-test-daemon-an-undelivered-stop-withdraws-the-request ()
  "A shutdown that never reached the daemon excuses no later departure."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--shutdown-answer
          (list :failure (list :detail "the link went away")))
    (zettel-workspace-frontend-daemon-stop)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'process-exit-status) (lambda (_proc) 0)))
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "finished\n"))
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p
             :warn "elisp.daemon.exited status=0 event=finished requested=nil"))))

(ert-deftest zettel-workspace-test-daemon-a-new-daemon-inherits-no-shutdown-order ()
  "An order given to a predecessor does not excuse its successor's death."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange: an order stands, and a fresh daemon is then spawned.
    (setq zettel-workspace-daemon--exit-requested t
          zettel-workspace-test-daemon--address nil)
    (zettel-workspace-daemon-ensure)
    ;; Act / Assert
    (should-not zettel-workspace-daemon--exit-requested)))

(ert-deftest zettel-workspace-test-daemon-a-restarts-exit-is-recorded-at-info ()
  "THE 2026-09-13 DEPLOY.  The restart's ensure spawns the successor before
the predecessor's sentinel runs -- the departure wait keys on the boot
claim, which the kernel frees the instant the process ends -- so the order
has to survive the spawn to excuse the exit it was given for."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange: a daemon this Emacs spawned, and a claim already free.
    (setq zettel-workspace--frontend-daemon-process 'the-predecessor-process
          zettel-workspace-test-daemon--boot-claim 'free)
    (cl-letf (((symbol-function 'zettel-workspace--frontend-spawn-daemon)
               (lambda (argv environment)
                 (push (cons argv environment) zettel-workspace-test-daemon--spawns)
                 'the-successor-process))
              ((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'process-exit-status) (lambda (_proc) 0)))
      (zettel-workspace-frontend-daemon-restart)
      ;; Act: the predecessor's sentinel fires after the successor is up.
      (zettel-workspace-daemon--sentinel 'the-predecessor-process "finished\n"))
    ;; Assert: the successor really was spawned first, so the order survived it.
    (should zettel-workspace-test-daemon--spawns)
    (should (zettel-workspace-test-daemon--logged-p
             :info "elisp.daemon.exited status=0 event=finished requested=t"))))

(ert-deftest zettel-workspace-test-daemon-a-refused-restart-withdraws-the-order ()
  "A restart the daemon refused is no order, and its later exit is unasked."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace--frontend-daemon-process 'the-predecessor-process
          zettel-workspace-test-daemon--shutdown-answer
          (list :response (list :arm :error :value nil)))
    (zettel-workspace-frontend-daemon-restart)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'process-exit-status) (lambda (_proc) 0)))
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-predecessor-process "finished\n"))
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p
             :warn "elisp.daemon.exited status=0 event=finished requested=nil"))))

(ert-deftest zettel-workspace-test-daemon-a-foreign-daemons-exit-removes-no-address-file ()
  "Emacs retires only the address of the daemon it started itself."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange: no own address was ever published.
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001"
          zettel-workspace--frontend-daemon-process 'the-daemon-process)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'process-exit-status) (lambda (_proc) 1)))
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "killed\n"))
    ;; Assert
    (should (file-exists-p zettel-workspace-test-daemon--addr-file))))

;;;; ---- The sentinel's quit deferral ----
;;
;; The recording is a critical section: a `C-g' between retiring
;; `daemon.addr' and forgetting the process leaves the address file naming a
;; dead daemon that the next cold start reads back as readiness.

(ert-deftest zettel-workspace-test-daemon-sentinel-defers-a-quit-that-lands-in-it ()
  "A C-g arriving inside the exit recording is held for the command loop."
  (zettel-workspace-test-daemon--with-harness
    (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'zettel-workspace-daemon--record-exit)
               (lambda (&rest _) (setq quit-flag t))))
      ;; Act / Assert
      (should (zettel-workspace-test--quit-deferred-p
                (zettel-workspace-daemon--sentinel 'the-daemon-process "killed\n"))))))

(ert-deftest zettel-workspace-test-daemon-sentinel-records-the-exit-despite-a-pending-quit ()
  "A quit already requested does not stop the exit being recorded.
The exited daemon's own address is forgotten and its file left, at INFO."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    (zettel-workspace-daemon-ensure)
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001")
    (zettel-workspace-daemon--boot-tick)
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:9001")
    ;; The file still carries the exited daemon's own pid.
    (setq zettel-workspace--frontend-daemon-process 'the-daemon-process
          zettel-workspace-test-daemon--addr-pid zettel-workspace-test-daemon--own-pid)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_object) nil))
              ((symbol-function 'process-exit-status) (lambda (_proc) 1)))
      ;; Act
      (zettel-workspace-test--with-pending-quit
        (zettel-workspace-daemon--sentinel 'the-daemon-process "killed\n")))
    ;; Assert
    (should-not zettel-workspace-daemon--own-address)
    (should (zettel-workspace-test-daemon--logged-p
             :info "elisp.daemon.own-addr-left address=\"127.0.0.1:9001\""))))

;;;; ---- Idempotence ----

(ert-deftest zettel-workspace-test-daemon-ensure-with-a-standing-link-does-nothing ()
  "A link that already stands needs no daemon brought up."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--link-up t)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (null zettel-workspace-test-daemon--build-runs))))

(ert-deftest zettel-workspace-test-daemon-ensure-with-a-standing-link-answers-the-connection ()
  "The continuation still receives the connection that is already there."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (let ((outcome :unset))
      (setq zettel-workspace-test-daemon--link-up t)
      ;; Act
      (zettel-workspace-daemon-ensure (lambda (conn) (setq outcome conn)))
      ;; Assert
      (should (eq outcome 'the-connection)))))

(ert-deftest zettel-workspace-test-daemon-ensure-in-an-editor-without-the-gui-builds-nothing ()
  "An Emacs that cannot host the gui never builds or spawns a daemon."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    (let ((zettel-workspace--frontend-missing :xwidget))
      ;; Act
      (zettel-workspace-daemon-ensure)
      ;; Assert
      (should (null zettel-workspace-test-daemon--build-runs))
      (should-not zettel-workspace-daemon--ensure-in-flight))))

(ert-deftest zettel-workspace-test-daemon-ensure-in-an-editor-without-the-gui-answers-nil ()
  "The continuation hears that no daemon was brought up."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (let ((zettel-workspace--frontend-missing :xwidget)
          (outcome :unset))
      ;; Act
      (zettel-workspace-daemon-ensure (lambda (conn) (setq outcome conn)))
      ;; Assert
      (should (null outcome)))))

(ert-deftest zettel-workspace-test-daemon-ensure-in-an-editor-without-the-gui-is-recorded-at-error ()
  "The refused ensure is on the record, naming the capability this Emacs lacks."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (let ((zettel-workspace--frontend-missing :page-views))
      ;; Act
      (zettel-workspace-daemon-ensure)
      ;; Assert
      (should (zettel-workspace-test-daemon--logged-p
               :error "elisp.frontend.link-refused operation=daemon-ensure missing=:page-views")))))

(ert-deftest zettel-workspace-test-daemon-concurrent-ensure-spawns-no-second-daemon ()
  "A concurrent ensure is exactly how a second daemon lands beside a live one."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil
          zettel-workspace-daemon--ensure-in-flight t)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (null zettel-workspace-test-daemon--spawns))))

;;;; ---- Stop and restart ----

(ert-deftest zettel-workspace-test-daemon-stop-asks-for-an-immediate-shutdown ()
  "EMACS NEVER KILLS A DAEMON: the stop is UpdateShutdownSchedule{now}."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange / Act
    (zettel-workspace-frontend-daemon-stop)
    ;; Assert
    (should (eq (plist-get (plist-get (car zettel-workspace-test-daemon--shutdown-requests)
                                      :action)
                           :arm)
                :now))))

(ert-deftest zettel-workspace-test-daemon-stop-names-emacs-as-the-operator ()
  "The drain reason is typed, and its operator note names this editor."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange / Act
    (zettel-workspace-frontend-daemon-stop)
    ;; Assert
    (let* ((action (plist-get (car zettel-workspace-test-daemon--shutdown-requests) :action))
           (reason (plist-get (plist-get action :value) :reason)))
      (should (equal reason '(:arm :operator :value (:note "emacs")))))))

(ert-deftest zettel-workspace-test-daemon-stop-without-a-link-sends-nothing ()
  "There is no daemon to ask when no link stands."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--link-conn nil)
    ;; Act
    (zettel-workspace-frontend-daemon-stop)
    ;; Assert
    (should (null zettel-workspace-test-daemon--shutdown-requests))))

(ert-deftest zettel-workspace-test-daemon-stop-refusal-is-logged-at-error ()
  "A refused shutdown is surfaced, never swallowed."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--shutdown-answer
          (list :response (list :arm :error :value nil)))
    ;; Act
    (zettel-workspace-frontend-daemon-stop)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p :error "elisp.daemon.stop-refused"))))

(ert-deftest zettel-workspace-test-daemon-stop-reports-acceptance-to-its-continuation ()
  "A caller that must sequence on the stop learns whether it landed."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (let ((outcome :unset))
      ;; Act
      (zettel-workspace-frontend-daemon-stop (lambda (value) (setq outcome value)))
      ;; Assert
      (should (equal outcome '(:arm :accepted))))))

(ert-deftest zettel-workspace-test-daemon-stop-transport-failure-reports-the-reason ()
  "A stop that could not be delivered did not happen."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (let ((outcome :unset))
      (setq zettel-workspace-test-daemon--shutdown-answer
            (list :failure (list :kind :transport :message "no route")))
      ;; Act
      (zettel-workspace-frontend-daemon-stop (lambda (value) (setq outcome value)))
      ;; Assert
      (should (eq (plist-get outcome :arm) :not-restarted))
      (should (string-match-p "no route" (plist-get outcome :reason))))))

(ert-deftest zettel-workspace-test-daemon-observe-identity-returns-the-serving-process ()
  "DaemonHealth is the identity boundary used by restart coordination."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange.
    (let ((identity nil))
      (setq zettel-workspace-test-daemon--health-answer
            '(:response
              (:arm :success
               :value (:arm :healthy :value nil
                       :identity (:instance-id "daemon-2" :pid 4242
                                  :build-sha "abc123")))))
      ;; Act.
      (zettel-workspace-daemon-observe-identity
       'the-connection (lambda (value) (setq identity value)) #'ignore)
      ;; Assert.
      (should (equal identity '(:instance-id "daemon-2" :pid 4242
                                             :build-sha "abc123"))))))

(ert-deftest zettel-workspace-test-daemon-observe-identity-rejects-an-invalid-pid ()
  "A malformed identity cannot certify a restarted daemon."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange.
    (let ((failure nil))
      (setq zettel-workspace-test-daemon--health-answer
            '(:response
              (:arm :success
               :value (:arm :healthy :value nil
                       :identity (:instance-id "daemon-2" :pid 0
                                  :build-sha "abc123")))))
      ;; Act.
      (zettel-workspace-daemon-observe-identity
       'the-connection #'ignore (lambda (detail) (setq failure detail)))
      ;; Assert.
      (should (string-match-p "invalid process identity" failure)))))

(ert-deftest zettel-workspace-test-daemon-restart-stops-then-ensures ()
  "Restart is the stop request followed by a fresh ensure."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange: the daemon's process is already gone, so its claim is free.
    (setq zettel-workspace-test-daemon--boot-claim 'free)
    ;; Act
    (zettel-workspace-frontend-daemon-restart)
    ;; Assert
    (should (and zettel-workspace-test-daemon--shutdown-requests
                 zettel-workspace-test-daemon--build-runs))))

(ert-deftest zettel-workspace-test-daemon-restart-does-not-ensure-while-the-daemon-is-still-there ()
  "The ensure half waits: a daemon that still answers would be RE-ADOPTED."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange: the departing daemon still holds the boot claim.
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9999"
          zettel-workspace-test-daemon--boot-claim 'held)
    ;; Act
    (zettel-workspace-frontend-daemon-restart)
    ;; Assert
    (should (null zettel-workspace-test-daemon--build-runs))))

(ert-deftest zettel-workspace-test-daemon-restart-ensures-once-the-claim-is-released ()
  "The BOOT CLAIM's release is the departure, and it releases the ensure."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9999")
    (zettel-workspace-frontend-daemon-restart)
    ;; Act: the daemon's process ends, which frees the claim.
    (setq zettel-workspace-test-daemon--boot-claim 'free
          zettel-workspace-test-daemon--address nil)
    (zettel-workspace-daemon--departure-tick)
    ;; Assert
    (should zettel-workspace-test-daemon--build-runs)))

(ert-deftest zettel-workspace-test-daemon-restart-waits-while-the-claim-outlives-the-address ()
  "THE 2026-09-12 RESTART.  The daemon withdraws `daemon.addr' at the start
of its shutdown and holds the boot claim until its process ends; a
replacement spawned into that window loses the claim and exits, and the
restart destroys the daemon instead of replacing it."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9999")
    (zettel-workspace-frontend-daemon-restart)
    ;; Act: the address is gone but the outgoing daemon is still holding on.
    (setq zettel-workspace-test-daemon--address nil
          zettel-workspace-test-daemon--boot-claim 'held)
    (zettel-workspace-daemon--departure-tick)
    ;; Assert
    (should (null zettel-workspace-test-daemon--build-runs))))

(ert-deftest zettel-workspace-test-daemon-departure-probes-the-state-root-claim ()
  "The claim asked about is THIS Emacs's state root, named on the probe."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-frontend-daemon-restart)
    ;; Act
    (zettel-workspace-daemon--departure-tick)
    ;; Assert
    (should (equal (cdar zettel-workspace-test-daemon--boot-claim-probes)
                   (directory-file-name (zettel-workspace--global-state-dir))))))

(ert-deftest zettel-workspace-test-daemon-departure-does-not-fire-on-an-undecidable-claim ()
  "A claim that could not be decided is NOT a free one."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-frontend-daemon-restart)
    ;; Act
    (setq zettel-workspace-test-daemon--boot-claim 'undecided)
    (zettel-workspace-daemon--departure-tick)
    ;; Assert
    (should (null zettel-workspace-test-daemon--build-runs))))

(ert-deftest zettel-workspace-test-daemon-undecidable-claim-is-warned-about ()
  "The undecidable claim is surfaced, never silently waited out."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-frontend-daemon-restart)
    ;; Act
    (setq zettel-workspace-test-daemon--boot-claim 'undecided)
    (zettel-workspace-daemon--departure-tick)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p
             :warn "elisp.daemon.claim-probe-undecided"))))

(ert-deftest zettel-workspace-test-daemon-unrunnable-claim-probe-is-warned-about ()
  "A probe that could not run at all is the same answer: undecided, warned."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-frontend-daemon-restart)
    ;; Act
    (setq zettel-workspace-test-daemon--boot-claim 'error)
    (zettel-workspace-daemon--departure-tick)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p
             :warn "elisp.daemon.claim-probe-undecided"))))

(ert-deftest zettel-workspace-test-daemon-departure-fires-on-a-free-claim-with-a-stale-address ()
  "A daemon that died without withdrawing has still departed: the claim is
free, and the stale address it left behind is what the boot overwrites."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9999")
    (zettel-workspace-frontend-daemon-restart)
    ;; Act
    (setq zettel-workspace-test-daemon--boot-claim 'free)
    (zettel-workspace-daemon--departure-tick)
    ;; Assert: the departure fired, and what the ensure then makes of the
    ;; stale address is the boot's business, not the departure wait's.
    (should (zettel-workspace-test-daemon--logged-p
             :info "elisp.daemon.restart-ensure"))))

(ert-deftest zettel-workspace-test-daemon-restart-abandoned-when-the-stop-is-refused ()
  "A refused stop leaves the daemon serving, so no ensure may adopt it."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--shutdown-answer
          (list :response (list :arm :error :value nil)))
    ;; Act
    (zettel-workspace-frontend-daemon-restart)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p :error "elisp.daemon.restart-abandoned"))))

(ert-deftest zettel-workspace-test-daemon-restart-refused-stop-runs-no-build ()
  "The other half of an abandoned restart: nothing is built or started."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--shutdown-answer
          (list :response (list :arm :error :value nil)))
    ;; Act
    (zettel-workspace-frontend-daemon-restart)
    ;; Assert
    (should (null zettel-workspace-test-daemon--build-runs))))

(ert-deftest zettel-workspace-test-daemon-restart-without-a-link-just-ensures ()
  "With no link standing there is nothing to stop; the restart is the ensure."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--link-conn nil)
    ;; Act
    (zettel-workspace-frontend-daemon-restart)
    ;; Assert
    (should (and (null zettel-workspace-test-daemon--shutdown-requests)
                 zettel-workspace-test-daemon--build-runs))))

(ert-deftest zettel-workspace-test-daemon-departure-timeout-is-surfaced ()
  "An address that outlives the wait is a WARNING, never a silent pass."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9999")
    (zettel-workspace-frontend-daemon-restart)
    ;; Act: the deadline has passed with the address still published.
    (setq zettel-workspace-daemon--departure-deadline (- (float-time) 1))
    (zettel-workspace-daemon--departure-tick)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p :warn "elisp.daemon.departure-timeout"))))

(ert-deftest zettel-workspace-test-daemon-departure-timeout-does-not-ensure ()
  "A timed-out departure aborts instead of re-adopting the same daemon."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9999")
    (zettel-workspace-frontend-daemon-restart)
    ;; Act
    (setq zettel-workspace-daemon--departure-deadline (- (float-time) 1))
    (zettel-workspace-daemon--departure-tick)
    ;; Assert
    (should (= zettel-workspace-test-daemon--link-connect-calls 0))
    (should (zettel-workspace-test-daemon--logged-p
             :error "elisp.daemon.restart-abandoned"))))

;;;; ---- The sentinel ----

(ert-deftest zettel-workspace-test-daemon-sentinel-forgets-the-dead-process ()
  "Emacs supervises only what it started, and a corpse is not that."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (cl-letf (((symbol-function 'process-live-p) (lambda (_p) nil))
              ((symbol-function 'process-exit-status) (lambda (_p) 1)))
      (setq zettel-workspace--frontend-daemon-process 'the-daemon-process)
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "exited abnormally")
      ;; Assert
      (should (null zettel-workspace--frontend-daemon-process)))))

(ert-deftest zettel-workspace-test-daemon-sentinel-restarts-nothing ()
  "Everything after boot is the daemon's own blue-green; Emacs does not restart it."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (cl-letf (((symbol-function 'process-live-p) (lambda (_p) nil))
              ((symbol-function 'process-exit-status) (lambda (_p) 1)))
      ;; Act
      (zettel-workspace-daemon--sentinel 'the-daemon-process "exited abnormally")
      ;; Assert
      (should (null zettel-workspace-test-daemon--spawns)))))

;;;; ---- The build's target selection ----

(defun zettel-workspace-test-daemon--artifact (target)
  "Return TARGET's artifact path from the build spec."
  (plist-get (cdr (assoc target zettel-workspace-daemon--build-target-specs)) :artifact))

(defun zettel-workspace-test-daemon--mark-fresh (&rest targets)
  "Give each of TARGETS an artifact newer than every source the scan reports."
  (dolist (target (or targets zettel-workspace-daemon--default-build-targets))
    (push (cons (zettel-workspace-test-daemon--artifact target) 100.0)
          zettel-workspace-test-daemon--mtimes)))

(ert-deftest zettel-workspace-test-daemon-build-passes-its-targets-to-the-script ()
  "A targeted build names its targets; the script still owns staleness."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange / Act
    (zettel-workspace-daemon--build '("store" "sidecar") #'ignore)
    ;; Assert
    (should (equal (car zettel-workspace-test-daemon--build-runs)
                   (list zettel-workspace-daemon-build-script "store" "sidecar")))))

(ert-deftest zettel-workspace-test-daemon-build-answers-nil-on-success ()
  "Nil IS success; a detail string IS the failure."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (let ((answers nil))
      ;; Act
      (zettel-workspace-daemon--build nil (lambda (detail) (push detail answers)))
      ;; Assert
      (should (equal answers '(nil))))))

(ert-deftest zettel-workspace-test-daemon-build-answers-a-detail-on-failure ()
  "The failure detail names the exit code and where the output is."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--build-exit 3)
    (let ((answers nil))
      ;; Act
      (zettel-workspace-daemon--build nil (lambda (detail) (push detail answers)))
      ;; Assert
      (should (string-search "exit 3" (car answers))))))

;;;; ---- The elisp staleness pre-check ----

(ert-deftest zettel-workspace-test-daemon-fresh-tree-spawns-no-build ()
  "Nothing stale means no subprocess at all: the script's own startup is the cost."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--mark-fresh)
    ;; Act
    (zettel-workspace-daemon--build nil #'ignore)
    ;; Assert
    (should (null zettel-workspace-test-daemon--build-runs))))

(ert-deftest zettel-workspace-test-daemon-fresh-tree-still-answers-success ()
  "A skipped build is a SUCCEEDED build as far as the caller is concerned."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--mark-fresh)
    (let ((answers 'unset))
      ;; Act
      (zettel-workspace-daemon--build nil (lambda (detail) (setq answers detail)))
      ;; Assert
      (should (null answers)))))

(ert-deftest zettel-workspace-test-daemon-missing-artifact-is-stale ()
  "An artifact that is not there cannot be fresh."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--mark-fresh "shim" "webapp" "lock" "vendor-holder")
    ;; Act / Assert: `daemon' has no artifact mtime, so it alone is stale.
    (should (equal (zettel-workspace-daemon--stale-targets nil) '("daemon")))))

(ert-deftest zettel-workspace-test-daemon-newer-source-is-stale ()
  "A source newer than the artifact is exactly what a rebuild is for."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--mark-fresh)
    (let ((spec (cdr (assoc "webapp" zettel-workspace-daemon--build-target-specs))))
      (push (cons (car (plist-get spec :sources)) '("/webapp/src/app.ts"))
            zettel-workspace-test-daemon--source-files)
      (push (cons "/webapp/src/app.ts" 200.0) zettel-workspace-test-daemon--mtimes))
    ;; Act / Assert
    (should (equal (zettel-workspace-daemon--stale-targets nil) '("webapp")))))

(ert-deftest zettel-workspace-test-daemon-default-build-covers-the-vendor-holder ()
  "A vendor holder that was never built is stale in a default build."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--mark-fresh "shim" "webapp" "daemon" "lock")
    ;; Act / Assert
    (should (equal (zettel-workspace-daemon--stale-targets nil) '("vendor-holder")))))

;; The proto helper module is compiled into both Go readers of the roster, so
;; a change there must make both stale, not only whichever named it.
(ert-deftest zettel-workspace-test-daemon-newer-proto-helper-source-stales-its-readers ()
  "A newer source under proto/helpers/go makes the daemon and the sidecar stale."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--mark-fresh "shim" "webapp" "daemon" "lock" "sidecar")
    (let ((helpers (expand-file-name "proto/helpers/go" zettel-workspace--frontend-root)))
      (push (cons helpers '("/proto/helpers/go/rosterwalk/rosterwalk.go"))
            zettel-workspace-test-daemon--source-files)
      (push (cons "/proto/helpers/go/rosterwalk/rosterwalk.go" 200.0)
            zettel-workspace-test-daemon--mtimes))
    ;; Act / Assert
    (should (equal (zettel-workspace-daemon--stale-targets '("daemon" "sidecar"))
                   '("daemon" "sidecar")))))

(ert-deftest zettel-workspace-test-daemon-stale-tree-spawns-exactly-one-build ()
  "A stale tree spawns the script ONCE, whatever the stale count."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange / Act
    (zettel-workspace-daemon--build nil #'ignore)
    ;; Assert
    (should (= (length zettel-workspace-test-daemon--build-runs) 1))))

(ert-deftest zettel-workspace-test-daemon-unknown-target-is-treated-as-stale ()
  "A target the spec cannot reason about is never silently skipped."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange / Act / Assert
    (should (equal (zettel-workspace-daemon--stale-targets '("no-such-target"))
                   '("no-such-target")))))

;;;; ---- Concurrent builds coalesce ----

(ert-deftest zettel-workspace-test-daemon-second-build-request-spawns-nothing ()
  "A request arriving mid-build joins it; two scripts at once would race."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--build-defer t)
    (zettel-workspace-daemon--build nil #'ignore)
    ;; Act
    (zettel-workspace-daemon--build nil #'ignore)
    ;; Assert
    (should (= (length zettel-workspace-test-daemon--build-runs) 1))))

(ert-deftest zettel-workspace-test-daemon-coalesced-requests-both-settle ()
  "Both callers are answered by the one build they share."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--build-defer t)
    (let ((answers nil))
      (zettel-workspace-daemon--build nil (lambda (d) (push (cons :first d) answers)))
      (zettel-workspace-daemon--build nil (lambda (d) (push (cons :second d) answers)))
      ;; Act
      (funcall (car zettel-workspace-test-daemon--build-exits) 0)
      ;; Assert
      (should (equal answers '((:second . nil) (:first . nil)))))))

;;;; ---- The mode-line status segment ----

(ert-deftest zettel-workspace-test-daemon-segment-says-building-while-the-build-runs ()
  "The user is told WHY the editor is busy, in the mode line and not the echo area."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--build-defer t)
    ;; Act
    (zettel-workspace-daemon--build nil #'ignore)
    ;; Assert
    (should (equal zettel-workspace-daemon-mode-line-segment
                   "building Zettel stack…"))))

(ert-deftest zettel-workspace-test-daemon-segment-reports-the-build-duration ()
  "A finished build says how long it took, for a short while."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--build-defer t)
    (zettel-workspace-daemon--build nil #'ignore)
    (setq zettel-workspace-daemon--build-started (- (float-time) 2.0))
    ;; Act
    (funcall (car zettel-workspace-test-daemon--build-exits) 0)
    ;; Assert
    (should (equal zettel-workspace-daemon-mode-line-segment
                   "Zettel stack built in 2.0s"))))

(ert-deftest zettel-workspace-test-daemon-segment-failure-outranks-the-duration ()
  "A failed build reports the failure, never a duration."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil
          zettel-workspace-test-daemon--build-exit 2)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (equal zettel-workspace-daemon-mode-line-segment "daemon: build failed"))))

(ert-deftest zettel-workspace-test-daemon-built-status-schedules-its-own-clearing ()
  "The \"built\" note is a note, not a permanent fixture."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange / Act
    (zettel-workspace-daemon--build nil #'ignore)
    ;; Assert
    (should (eq (cdr (car zettel-workspace-test-daemon--timers))
                #'zettel-workspace-daemon--clear-build-status))))

(ert-deftest zettel-workspace-test-daemon-clearing-the-status-empties-the-segment ()
  "Once the window passes the mode line goes back to whatever else lives there."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-daemon--build nil #'ignore)
    ;; Act
    (zettel-workspace-daemon--clear-build-status)
    ;; Assert
    (should (null zettel-workspace-daemon-mode-line-segment))))

;;;; ---- The bring-up lifecycle in the mode line ----
;;
;; Everything between the spawn and link-up used to leave the segment empty,
;; which reads exactly like an editor that has finished starting.  On the
;; cold start these tests come from, that silence covered ten seconds.

(ert-deftest zettel-workspace-test-daemon-a-spawn-says-the-daemon-is-starting ()
  "From the spawn until an address exists the mode line says so."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    ;; Act
    (zettel-workspace-daemon-ensure)
    ;; Assert
    (should (equal zettel-workspace-daemon-mode-line-segment "daemon: starting…"))))

(ert-deftest zettel-workspace-test-daemon-a-published-address-says-linking ()
  "An address exists but the link does not yet: that is its own state."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil)
    (zettel-workspace-daemon-ensure)
    (setq zettel-workspace-test-daemon--address "127.0.0.1:9001")
    ;; Act
    (zettel-workspace-daemon--boot-tick)
    ;; Assert
    (should (equal zettel-workspace-daemon-mode-line-segment "daemon: linking…"))))

(ert-deftest zettel-workspace-test-daemon-link-up-on-an-own-daemon-says-ready ()
  "A daemon this Emacs started and linked to is ready."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace--frontend-daemon-process 'the-daemon-process)
    (cl-letf (((symbol-function 'process-live-p)
               (lambda (object) (eq object 'the-daemon-process))))
      ;; Act
      (zettel-workspace-daemon-on-link-up 'the-connection))
    ;; Assert
    (should (equal zettel-workspace-daemon-mode-line-segment "daemon: ready"))))

(ert-deftest zettel-workspace-test-daemon-link-up-on-a-foreign-daemon-says-adopted ()
  "A daemon this Emacs merely attached to is adopted, not started."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace--frontend-daemon-process nil)
    ;; Act
    (zettel-workspace-daemon-on-link-up 'the-connection)
    ;; Assert
    (should (equal zettel-workspace-daemon-mode-line-segment "daemon: adopted"))))

(ert-deftest zettel-workspace-test-daemon-a-settled-lifecycle-clears-itself ()
  "An outcome is worth saying and not worth keeping."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-daemon--set-lifecycle 'ready)
    ;; Act
    (zettel-workspace-daemon--clear-lifecycle)
    ;; Assert
    (should (null zettel-workspace-daemon-mode-line-segment))))

(ert-deftest zettel-workspace-test-daemon-a-settled-lifecycle-schedules-its-own-clear ()
  "`ready' takes itself down after the status display window."
  (zettel-workspace-test-daemon--with-harness
    ;; Act
    (zettel-workspace-daemon--set-lifecycle 'ready)
    ;; Assert
    (should (equal (car (car zettel-workspace-test-daemon--timers))
                   zettel-workspace-daemon-build-status-display-seconds))))

(ert-deftest zettel-workspace-test-daemon-an-in-flight-lifecycle-schedules-no-clear ()
  "`starting' is not an outcome, so nothing takes it down but the next state."
  (zettel-workspace-test-daemon--with-harness
    ;; Act
    (zettel-workspace-daemon--set-lifecycle 'starting)
    ;; Assert
    (should (null zettel-workspace-daemon--lifecycle-timer))))

(ert-deftest zettel-workspace-test-daemon-every-lifecycle-transition-is-recorded ()
  "A transition nobody can read afterwards is not a transition."
  (zettel-workspace-test-daemon--with-harness
    ;; Act
    (zettel-workspace-daemon--set-lifecycle 'linking)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p
             :info "elisp.daemon.lifecycle state=linking"))))

(ert-deftest zettel-workspace-test-daemon-a-build-failure-outranks-the-lifecycle ()
  "A standing failure is what the user has to act on, whatever else is up."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-daemon--set-lifecycle 'starting)
    ;; Act
    (setq zettel-workspace-daemon-build-failure "exit 2")
    (zettel-workspace-daemon--refresh-segment)
    ;; Assert
    (should (equal zettel-workspace-daemon-mode-line-segment "daemon: build failed"))))

(ert-deftest zettel-workspace-test-daemon-a-running-build-outranks-the-lifecycle ()
  "The build is the longest leg, so it keeps the segment while it runs."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-daemon--set-lifecycle 'starting)
    ;; Act
    (zettel-workspace-daemon--set-build-status 'building nil)
    ;; Assert
    (should (equal zettel-workspace-daemon-mode-line-segment
                   "building Zettel stack…"))))

(ert-deftest zettel-workspace-test-daemon-the-lifecycle-outranks-the-just-built-note ()
  "\"built in 1.0s\" must not hide the bring-up that is still going."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-daemon--set-build-status 'built 1.0)
    ;; Act
    (zettel-workspace-daemon--set-lifecycle 'linking)
    ;; Assert
    (should (equal zettel-workspace-daemon-mode-line-segment "daemon: linking…"))))

;;;; ---- The workspace bring-up count ----

(ert-deftest zettel-workspace-test-daemon-opening-workspaces-are-counted-in-the-segment ()
  "While roster tabs are still painting the mode line says how many are up."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-roster--tab-order '("ws-1" "ws-2" "ws-3"))
    (puthash "ws-1" (list :phase :requested) zettel-workspace--open-progress)
    ;; Act
    (zettel-workspace-daemon--refresh-segment)
    ;; Assert
    (should (equal zettel-workspace-daemon-mode-line-segment
                   "workspaces: opening 2/3"))))

(ert-deftest zettel-workspace-test-daemon-a-painted-workspace-leaves-the-count ()
  "A workspace whose webview finished loading is painted, not opening."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-roster--tab-order '("ws-1" "ws-2"))
    (puthash "ws-1" (list :phase :loaded) zettel-workspace--open-progress)
    ;; Act
    (zettel-workspace-daemon--refresh-segment)
    ;; Assert
    (should (null zettel-workspace-daemon-mode-line-segment))))

(ert-deftest zettel-workspace-test-daemon-a-workspace-with-no-tab-is-not-counted ()
  "The denominator is the ROSTER's tabs, so an open elsewhere is not ours."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-roster--tab-order '("ws-1"))
    (puthash "ws-other" (list :phase :requested) zettel-workspace--open-progress)
    ;; Act
    (zettel-workspace-daemon--refresh-segment)
    ;; Assert
    (should (null zettel-workspace-daemon-mode-line-segment))))

(ert-deftest zettel-workspace-test-daemon-an-open-progress-change-repaints-the-segment ()
  "open-progress publishing a change is what moves the count."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-roster--tab-order '("ws-1" "ws-2"))
    (puthash "ws-1" (list :phase :requested) zettel-workspace--open-progress)
    (zettel-workspace-daemon--refresh-segment)
    (remhash "ws-1" zettel-workspace--open-progress)
    ;; Act
    (zettel-workspace-daemon-on-open-progress-change)
    ;; Assert
    (should (null zettel-workspace-daemon-mode-line-segment))))

(ert-deftest zettel-workspace-test-daemon-the-lifecycle-outranks-the-workspace-count ()
  "The daemon has to be up before its workspaces mean anything."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-roster--tab-order '("ws-1" "ws-2"))
    (puthash "ws-1" (list :phase :requested) zettel-workspace--open-progress)
    ;; Act
    (zettel-workspace-daemon--set-lifecycle 'linking)
    ;; Assert
    (should (equal zettel-workspace-daemon-mode-line-segment "daemon: linking…"))))

(ert-deftest zettel-workspace-test-daemon-a-second-build-cancels-the-pending-clear ()
  "The earlier build's clear timer must not wipe the later build's status."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-daemon--build nil #'ignore)
    (let ((cancelled nil))
      (cl-letf (((symbol-function 'cancel-timer)
                 (lambda (timer) (push timer cancelled))))
        ;; Act
        (zettel-workspace-daemon--set-build-status 'building nil))
      ;; Assert
      (should (= (length cancelled) 1)))))

;;;; ---- Startup scheduling ----

(ert-deftest zettel-workspace-test-daemon-startup-schedules-the-ensure-on-an-idle-timer ()
  "THE FRAME PAINTS FIRST: cold start is armed, never run, from the startup hook."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange / Act
    (zettel-workspace-daemon-schedule-ensure)
    ;; Assert
    (should (equal (car zettel-workspace-test-daemon--idle-timers)
                   (cons zettel-workspace-daemon-startup-idle-seconds
                         #'zettel-workspace-daemon-ensure)))))

(ert-deftest zettel-workspace-test-daemon-startup-scheduling-runs-no-build ()
  "Scheduling costs nothing: nothing is probed and nothing is spawned."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange / Act
    (zettel-workspace-daemon-schedule-ensure)
    ;; Assert
    (should (null zettel-workspace-test-daemon--build-runs))))


;;;; ---- The bring-up phases in the MINIBUFFER ----
;;
;; The mode line says where bring-up has got to in a corner of the frame
;; and then clears itself; these assert the other half, the short line the
;; user actually reads while a cold start runs.  Every echo is produced by
;; the module's own logging function in echo mode, so the capture point is
;; `zettel-workspace--emit-message' -- the one chokepoint separating zettel's
;; quiet sink from its loud one -- and a line captured with ECHO nil is a
;; line that was RECORDED but never reached the echo area.

(defvar zettel-workspace-test-daemon--echoes nil
  "Echo-area lines captured during a scenario, oldest first.")

(defmacro zettel-workspace-test-daemon--capturing-echoes (&rest body)
  "Run BODY with every loud `zettel-workspace--emit-message' line captured."
  (declare (indent 0))
  `(let ((zettel-workspace-test-daemon--echoes nil))
     (cl-letf (((symbol-function 'zettel-workspace--emit-message)
                (lambda (text &optional echo)
                  (when echo
                    (setq zettel-workspace-test-daemon--echoes
                          (append zettel-workspace-test-daemon--echoes (list text))))
                  text)))
       ,@body)))

(ert-deftest zettel-workspace-test-daemon-the-starting-phase-echoes-once ()
  "The spawn says so in the minibuffer, and says it exactly once."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--capturing-echoes
      ;; Act
      (zettel-workspace-daemon--set-lifecycle 'starting)
      ;; Assert
      (should (equal zettel-workspace-test-daemon--echoes
                     '("zettel: starting the daemon…"))))))

(ert-deftest zettel-workspace-test-daemon-the-linking-phase-echoes-once ()
  "The wait between an address and a standing link is the invisible leg."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--capturing-echoes
      ;; Act
      (zettel-workspace-daemon--set-lifecycle 'linking)
      ;; Assert
      (should (equal zettel-workspace-test-daemon--echoes
                     '("zettel: connecting to the daemon…"))))))

(ert-deftest zettel-workspace-test-daemon-the-ready-outcome-echoes-once ()
  "A daemon this Emacs started reaching link-up is `ready'."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--capturing-echoes
      ;; Act
      (zettel-workspace-daemon--set-lifecycle 'ready)
      ;; Assert
      (should (equal zettel-workspace-test-daemon--echoes
                     '("zettel: connected to the daemon."))))))

(ert-deftest zettel-workspace-test-daemon-the-adopted-outcome-echoes-once ()
  "A daemon this Emacs attached to is `adopted', and says which it was."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--capturing-echoes
      ;; Act
      (zettel-workspace-daemon--set-lifecycle 'adopted)
      ;; Assert
      (should (equal zettel-workspace-test-daemon--echoes
                     '("zettel: connected to the daemon."))))))

(ert-deftest zettel-workspace-test-daemon-a-phase-while-the-minibuffer-is-busy-is-not-echoed ()
  "The echo area is the user's prompt; progress must not type over it."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--capturing-echoes
      (cl-letf (((symbol-function 'minibuffer-depth) (lambda () 1)))
        ;; Act
        (zettel-workspace-daemon--set-lifecycle 'linking))
      ;; Assert
      (should (null zettel-workspace-test-daemon--echoes)))))

(ert-deftest zettel-workspace-test-daemon-a-phase-while-the-minibuffer-is-busy-is-still-recorded ()
  "Suppressed is not dropped: the transition is still in the log."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--capturing-echoes
      (cl-letf (((symbol-function 'minibuffer-depth) (lambda () 1)))
        ;; Act
        (zettel-workspace-daemon--set-lifecycle 'linking))
      ;; Assert
      (should (zettel-workspace-test-daemon--logged-p
               :info "elisp.daemon.lifecycle state=linking")))))

(ert-deftest zettel-workspace-test-daemon-the-spawn-echoes-the-starting-phase-once ()
  "The spawn records its own line, but the TRANSITION owns the echo."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--capturing-echoes
      ;; Act
      (zettel-workspace-daemon--start)
      ;; Assert
      (should (equal (seq-filter
                      (lambda (line)
                        (string-match-p "starting the daemon" line))
                      zettel-workspace-test-daemon--echoes)
                     '("zettel: starting the daemon…"))))))

(ert-deftest zettel-workspace-test-daemon-a-running-build-echoes-once ()
  "The build is the leg that blocks the frame, so it announces itself."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--existing-paths t
          zettel-workspace-test-daemon--build-defer t)
    (zettel-workspace-test-daemon--capturing-echoes
      ;; Act
      (zettel-workspace-daemon--build nil #'ignore)
      ;; Assert
      (should (equal zettel-workspace-test-daemon--echoes
                     '("zettel: building the daemon…"))))))

(ert-deftest zettel-workspace-test-daemon-a-finished-build-echoes-its-outcome ()
  "A build that finished is worth one line and not worth keeping."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--existing-paths t)
    (zettel-workspace-test-daemon--capturing-echoes
      ;; Act
      (zettel-workspace-daemon--build nil #'ignore)
      ;; Assert
      (should (member "zettel: daemon built." zettel-workspace-test-daemon--echoes)))))

(ert-deftest zettel-workspace-test-daemon-adopting-a-running-daemon-says-it-was-found ()
  "A daemon this Emacs did not start is FOUND, and says so before connecting."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--capturing-echoes
      ;; Act
      (zettel-workspace-daemon--report-provenance "127.0.0.1:9")
      ;; Assert
      (should (equal zettel-workspace-test-daemon--echoes
                     '("zettel: found a running daemon."
                       "zettel: connecting to the daemon…"))))))

(ert-deftest zettel-workspace-test-daemon-a-build-failure-echoes-through-the-log-function ()
  "A failure the user must act on reaches the echo area as a LOGGED line.
The line leads with a static word (`build failure:'), which is what gives
the record one operation instead of its formatted detail."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--capturing-echoes
      ;; Act
      (zettel-workspace-daemon--report-build-failure "build failed (exit 2)")
      ;; Assert
      (should (equal zettel-workspace-test-daemon--echoes
                     '("zettel: build failure: build failed (exit 2)"))))))

(ert-deftest zettel-workspace-test-daemon-a-launch-failure-echoes-through-the-log-function ()
  "Same one-call rule for the daemon that never launched at all."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--capturing-echoes
      ;; Act
      (zettel-workspace-daemon--report-launch-failure "the daemon needs a state root")
      ;; Assert
      (should (equal zettel-workspace-test-daemon--echoes
                     '("zettel: launch failure: the daemon needs a state root"))))))

(ert-deftest zettel-workspace-test-daemon-a-failure-echoes-even-while-the-minibuffer-is-busy ()
  "The guard covers PROGRESS, never a failure: this one is worth interrupting."
  (zettel-workspace-test-daemon--with-harness
    (zettel-workspace-test-daemon--capturing-echoes
      (cl-letf (((symbol-function 'minibuffer-depth) (lambda () 1)))
        ;; Act
        (zettel-workspace-daemon--report-launch-failure "no state root"))
      ;; Assert
      (should (equal zettel-workspace-test-daemon--echoes
                     '("zettel: launch failure: no state root"))))))

;;;; ---- The open-progress feed moves the segment, never a line ----

(ert-deftest zettel-workspace-test-daemon-an-open-progress-change-echoes-nothing ()
  "The startup's workspace lines are startup.el's; this feed only repaints."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-roster--tab-order '("ws-1" "ws-2"))
    (puthash "ws-1" (list :phase :loaded) zettel-workspace--open-progress)
    (zettel-workspace-test-daemon--capturing-echoes
      ;; Act
      (zettel-workspace-daemon-on-open-progress-change)
      ;; Assert
      (should (null zettel-workspace-test-daemon--echoes)))))

;;;; ---- The spawn is DETACHED: the daemon outlives this Emacs ----

(ert-deftest zettel-workspace-test-daemon-spawn-argv-leads-with-the-detaching-shell ()
  "What Emacs spawns is the detacher, never the daemon binary directly.
A plain `make-process' child takes Emacs's exit-time SIGHUP and dies with
the editor, which is what made the adopt-on-restart path unreachable."
  ;; Arrange
  (let ((zettel-workspace-daemon-command '("/bin/zettel"))
        (zettel-workspace-daemon-default-config-dir "/a")
        (zettel-workspace-daemon-multi-repo-config-dir "/b"))
    ;; Act
    (let ((argv (zettel-workspace-daemon--spawn-argv)))
      ;; Assert
      (should (equal (car argv) zettel-workspace-daemon--detach-shell)))))

(ert-deftest zettel-workspace-test-daemon-spawn-argv-ignores-sighup ()
  "SIGHUP is set to ignore BEFORE the exec, so Emacs's exit cannot end it.
An ignored disposition survives `exec', and the daemon asks the kernel
for SIGINT/SIGTERM/SIGQUIT and no others, so it stays ignored."
  ;; Arrange
  (let ((zettel-workspace-daemon-command '("/bin/zettel"))
        (zettel-workspace-daemon-default-config-dir "/a")
        (zettel-workspace-daemon-multi-repo-config-dir "/b"))
    ;; Act
    (let ((argv (zettel-workspace-daemon--spawn-argv)))
      ;; Assert
      (should (string-match-p "trap '' HUP" (nth 2 argv))))))

(ert-deftest zettel-workspace-test-daemon-spawn-argv-execs-the-daemon ()
  "The detacher EXECS, so the pid Emacs holds is the daemon's own.
Without the exec the process object would name a shell that exits at
once, and the boot wait would call every cold start a dead daemon."
  ;; Arrange
  (let ((zettel-workspace-daemon-command '("/bin/zettel"))
        (zettel-workspace-daemon-default-config-dir "/a")
        (zettel-workspace-daemon-multi-repo-config-dir "/b"))
    ;; Act
    (let ((argv (zettel-workspace-daemon--spawn-argv)))
      ;; Assert
      (should (string-match-p "exec \"\\$@\"" (nth 2 argv))))))

(ert-deftest zettel-workspace-test-daemon-spawn-argv-carries-the-daemon-argv-verbatim ()
  "The daemon's own argv rides behind the detacher, unchanged.
It is what the daemon reads as its `argv' after the exec, so every flag
the account resolver requires has to survive the wrapping."
  ;; Arrange
  (let ((zettel-workspace-daemon-command '("/bin/zettel"))
        (zettel-workspace-daemon-default-config-dir "/a")
        (zettel-workspace-daemon-multi-repo-config-dir "/b"))
    ;; Act
    (let* ((argv (zettel-workspace-daemon--spawn-argv))
           (daemon-argv (zettel-workspace-daemon--argv)))
      ;; Assert
      (should (equal (last argv (length daemon-argv)) daemon-argv)))))

(ert-deftest zettel-workspace-test-daemon-spawn-argv-redirects-stdio-to-a-file ()
  "The daemon's output goes to a FILE, not to a pipe that dies with Emacs.
Left on Emacs's pipe, the daemon's first line after the editor exits
would meet a closed read end and take it down with SIGPIPE — a detach
that only held until the daemon next spoke."
  ;; Arrange
  (let ((zettel-workspace-daemon-command '("/bin/zettel"))
        (zettel-workspace-daemon-default-config-dir "/a")
        (zettel-workspace-daemon-multi-repo-config-dir "/b"))
    ;; Act
    (let ((argv (zettel-workspace-daemon--spawn-argv)))
      ;; Assert
      (should (equal (nth 3 argv) (zettel-workspace-daemon--stdio-log-path))))))

(ert-deftest zettel-workspace-test-daemon-spawn-argv-makes-the-log-directory ()
  "A first-ever cold start has no `logs/' yet, and a redirection into a
missing directory would fail the spawn outright."
  ;; Arrange
  (let ((zettel-workspace-daemon-command '("/bin/zettel"))
        (zettel-workspace-daemon-default-config-dir "/a")
        (zettel-workspace-daemon-multi-repo-config-dir "/b"))
    ;; Act
    (let ((argv (zettel-workspace-daemon--spawn-argv)))
      ;; Assert
      (should (equal (nth 4 argv)
                     (directory-file-name
                      (file-name-directory (zettel-workspace-daemon--stdio-log-path))))))))

(ert-deftest zettel-workspace-test-daemon-the-stdio-log-is-not-the-run-log ()
  "Raw stderr never lands in the contract JSONL every reader parses."
  ;; Arrange / Act / Assert
  (should-not (equal (zettel-workspace-daemon--stdio-log-path)
                     (zettel-workspace--global-state-file "logs/daemon.run.log"))))

(ert-deftest zettel-workspace-test-daemon-the-detached-spawn-is-really-detached ()
  "END TO END over the real shell: the wrapper survives a SIGHUP and execs.
Drives `zettel-workspace-daemon--spawn-argv' against a stub `daemon' that
records its own pid and sleeps, then SIGHUPs that pid — the detacher's
whole promise is that the process is still there afterwards."
  ;; Arrange
  (let* ((dir (make-temp-file "zettel-workspace-test-detach-" t))
         (stub (expand-file-name "stub.sh" dir))
         (pidfile (expand-file-name "pid" dir))
         (zettel-workspace-daemon-command (list stub))
         (zettel-workspace-daemon-default-config-dir "/a")
         (zettel-workspace-daemon-multi-repo-config-dir "/b"))
    (unwind-protect
        (progn
          ;; THE PID LANDS BY RENAME, never by a redirect into the watched
          ;; name: `>' creates the file before it writes, so the wait below
          ;; could see it existing and read it EMPTY (pid 0) under load.
          (with-temp-file stub
            (insert "#!/bin/sh\necho $$ > " pidfile ".tmp && mv " pidfile ".tmp " pidfile
                    "\nexec sleep 30\n"))
          (set-file-modes stub #o755)
          ;; Act
          (let ((proc (make-process :name "zettel-workspace-test-detach"
                                    :command (zettel-workspace-daemon--spawn-argv)
                                    :noquery t)))
            (unwind-protect
                (progn
                  ;; A poll, because a file's arrival announces nothing, but
                  ;; one that ends at the stub's death and at a bound.
                  (let ((deadline (+ (float-time) 5)))
                    (while (not (file-exists-p pidfile))
                      (unless (process-live-p proc)
                        (error "The stub exited before it recorded its pid"))
                      (when (> (float-time) deadline)
                        (error "The stub recorded no pid within 5s"))
                      (accept-process-output proc 0.002)))
                  ;; The pid the stub reported must be the process Emacs
                  ;; holds: that is the `exec', not a shell in between.
                  (let ((pid (string-to-number
                              (with-temp-buffer
                                (insert-file-contents pidfile)
                                (string-trim (buffer-string))))))
                    (should (equal pid (process-id proc)))
                    ;; Act: the signal Emacs sends every child on exit, then
                    ;; a SIGTERM that ends the wait.  Pending signals are
                    ;; delivered lowest number first, so a process that did
                    ;; not ignore the SIGHUP dies of it (1) and one that did
                    ;; dies of the SIGTERM (15): its exit is the event, never
                    ;; a window of time.
                    (signal-process pid 'SIGHUP)
                    (signal-process pid 'SIGTERM)
                    (let ((deadline (+ (float-time) 5)))
                      (while (process-live-p proc)
                        (when (> (float-time) deadline)
                          (error "The stub outlived its SIGTERM by 5s"))
                        (accept-process-output proc 0.05)))
                    ;; Assert: the SIGHUP did nothing; the SIGTERM ended it.
                    (should (equal (list (process-status proc) (process-exit-status proc))
                                   '(signal 15)))))
              (zettel-workspace-test--reap-process proc))))
      (delete-directory dir t))))

(ert-deftest zettel-workspace-test-daemon-the-deliberate-stop-still-stops-it ()
  "Detaching costs the stop verb nothing: it was never a signal.
`zettel-workspace-frontend-daemon-stop' asks the daemon to shut itself down
over the link, so the one thing that ends a resident daemon on purpose
works exactly as it did."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange / Act
    (zettel-workspace-frontend-daemon-stop)
    ;; Assert
    (should (equal (plist-get (plist-get (car zettel-workspace-test-daemon--shutdown-requests)
                                         :action)
                              :arm)
                   :now))))

(ert-deftest zettel-workspace-test-daemon-the-deliberate-stop-signals-no-process ()
  "The stop NEVER kills the process object, before or after the detach.
A kill would strand the daemon's in-flight writes, which is exactly what
the shutdown schedule exists to avoid."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (let ((signalled nil))
      (cl-letf (((symbol-function 'signal-process)
                 (lambda (&rest args) (push args signalled) nil))
                ((symbol-function 'delete-process)
                 (lambda (&rest args) (push args signalled) nil)))
        ;; Act
        (zettel-workspace-frontend-daemon-stop))
      ;; Assert
      (should (null signalled)))))

(ert-deftest zettel-workspace-test-daemon-multi-repo-config-dir-defaults-from-its-variable ()
  "The work account's config root is read from MULTI_REPO_CONFIG_DIR, as the
installer reads it."
  ;; Arrange
  (let ((process-environment (cons "MULTI_REPO_CONFIG_DIR=/tmp/work-root" process-environment)))
    ;; Act
    (let ((default (eval (car (get 'zettel-workspace-daemon-multi-repo-config-dir 'standard-value)) t)))
      ;; Assert
      (should (equal default "/tmp/work-root")))))

(ert-deftest zettel-workspace-test-daemon-multi-repo-config-dir-without-its-variable-is-the-work-account-root ()
  "With MULTI_REPO_CONFIG_DIR unset or empty, the root is the work account's
documented one while Chess.com is on."
  (dolist (env '("MULTI_REPO_CONFIG_DIR" "MULTI_REPO_CONFIG_DIR="))
    ;; Arrange
    (let ((process-environment (cons env process-environment))
          (zettel-workspace-chesscom-features t))
      ;; Act
      (let ((default (eval (car (get 'zettel-workspace-daemon-multi-repo-config-dir 'standard-value)) t)))
        ;; Assert
        (should (equal default (expand-file-name "~/.claude-chesscom")))))))

(ert-deftest zettel-workspace-test-daemon-multi-repo-config-dir-without-its-variable-is-nil-while-chesscom-is-off ()
  "With MULTI_REPO_CONFIG_DIR unset and the Chess.com features off, there is no
work account root."
  ;; Arrange
  (let ((process-environment (cons "MULTI_REPO_CONFIG_DIR" process-environment))
        (zettel-workspace-chesscom-features nil))
    ;; Act
    (let ((default (eval (car (get 'zettel-workspace-daemon-multi-repo-config-dir 'standard-value)) t)))
      ;; Assert
      (should (null default)))))

(provide 'test-daemon)

;;; test-daemon.el ends here

;;; The exited daemon's own advertisement, identified by its pid.

(ert-deftest zettel-workspace-test-daemon-own-addr-left-when-it-names-the-exited-pid ()
  "The exited daemon's own file stays: only a daemon removes a pid-naming file.
The next boot replaces it under the boot claim."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:59704")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:59704"
          zettel-workspace-test-daemon--addr-pid 4242
          zettel-workspace-daemon--own-address "127.0.0.1:59704")
    ;; Act
    (zettel-workspace-daemon--forget-own-addr 4242)
    ;; Assert
    (should (file-exists-p zettel-workspace-test-daemon--addr-file))))

(ert-deftest zettel-workspace-test-daemon-own-addr-left-is-recorded-at-info ()
  "Leaving the exited daemon's advertisement is stated at INFO."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:59704")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:59704"
          zettel-workspace-test-daemon--addr-pid 4242
          zettel-workspace-daemon--own-address "127.0.0.1:59704")
    ;; Act
    (zettel-workspace-daemon--forget-own-addr 4242)
    ;; Assert
    (should (zettel-workspace-test-daemon--logged-p
             :info "elisp.daemon.own-addr-left address=\"127.0.0.1:59704\" pid=4242"))))

(ert-deftest zettel-workspace-test-daemon-own-addr-kept-when-a-successor-advertises-the-same-address ()
  "A successor advertising the shared address under its own pid is never retired.
On 2026-11-18 a match on the address alone deleted the successor's file."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:59704")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:59704"
          zettel-workspace-test-daemon--addr-pid 5151
          zettel-workspace-daemon--own-address "127.0.0.1:59704")
    ;; Act
    (zettel-workspace-daemon--forget-own-addr 4242)
    ;; Assert
    (should (file-exists-p zettel-workspace-test-daemon--addr-file))
    (should (zettel-workspace-test-daemon--logged-p :info "elisp.daemon.own-addr-kept"))))

(ert-deftest zettel-workspace-test-daemon-own-addr-kept-when-the-file-names-no-pid ()
  "A file advertising no pid is not guessed to be the exited daemon's."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (zettel-workspace-test-daemon--write-addr-file "127.0.0.1:59704")
    (setq zettel-workspace-test-daemon--address "127.0.0.1:59704"
          zettel-workspace-test-daemon--addr-pid nil
          zettel-workspace-daemon--own-address "127.0.0.1:59704")
    ;; Act
    (zettel-workspace-daemon--forget-own-addr 4242)
    ;; Assert
    (should (file-exists-p zettel-workspace-test-daemon--addr-file))))

(ert-deftest zettel-workspace-test-daemon-own-addr-forgotten-after-the-exit ()
  "The exit forgets the own address whatever it found."
  (zettel-workspace-test-daemon--with-harness
    ;; Arrange
    (setq zettel-workspace-test-daemon--address nil
          zettel-workspace-daemon--own-address "127.0.0.1:59704")
    ;; Act
    (zettel-workspace-daemon--forget-own-addr 4242)
    ;; Assert
    (should-not zettel-workspace-daemon--own-address)
    (should (zettel-workspace-test-daemon--logged-p :log "elisp.daemon.own-addr-already-gone"))))

;;;; ---- A crash loop is said ----

(ert-deftest zettel-workspace-test-daemon-spawns-inside-the-window-are-counted ()
  "Each spawn counts the spawns inside the window; an older one falls out."
  (zettel-workspace-test-daemon--with-harness
    (let ((zettel-workspace-daemon--recent-spawns nil))
      ;; Act
      (let ((first (zettel-workspace-daemon--note-spawn 1000.0))
            (second (zettel-workspace-daemon--note-spawn 1018.0))
            (third (zettel-workspace-daemon--note-spawn (+ 1018.0 zettel-workspace-daemon-crash-loop-window))))
        ;; Assert
        (should (equal (list first second third) '(1 2 1)))))))

(ert-deftest zettel-workspace-test-daemon-a-crash-loop-is-reported-with-the-last-panic ()
  "The third spawn inside the window reports the loop and the panic it ended on."
  (zettel-workspace-test-daemon--with-harness
    (let ((zettel-workspace-daemon--recent-spawns nil)
          (zettel-workspace-daemon-launch-failure nil)
          (stdio (make-temp-file "stdio-log")))
      (unwind-protect
          (progn
            (with-temp-file stdio
              (insert "{\"pid\":1}\npanic: an older death\n{\"pid\":2}\npanic: topbar: never bound\n\ngoroutine 9 [running]:\n"))
            (cl-letf (((symbol-function 'zettel-workspace-daemon--stdio-log-path) (lambda () stdio)))
              ;; Arrange
              (zettel-workspace-daemon--note-spawn 1000.0)
              (zettel-workspace-daemon--note-spawn 1014.0)
              ;; Act
              (zettel-workspace-daemon--report-crash-loop (zettel-workspace-daemon--note-spawn 1032.0))
              ;; Assert
              (should (equal zettel-workspace-daemon-launch-failure
                             "the daemon is crash-looping: 3 starts in 120 seconds; it last died of: panic: topbar: never bound"))))
        (delete-file stdio)))))

(defun zettel-workspace-test-daemon--phase-operation (report detail)
  "Return the operation the echo REPORT records for DETAIL.
REPORT is a failure reporter taking DETAIL; the operation is the one its
`zettel-workspace--backend-phase' record carries."
  (let ((operation nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-backend-phase)
               (lambda (_ws site &rest values)
                 (setq operation (zettel-workspace-log-site-record-operation site values))))
              ((symbol-function 'zettel-workspace-daemon--refresh-segment) #'ignore))
      (funcall report detail))
    operation))

(ert-deftest zettel-workspace-test-daemon-a-launch-failure-echo-records-one-static-operation ()
  "Two launch failures with different details record the same operation."
  (zettel-workspace-test-daemon--with-harness
    (let ((zettel-workspace-daemon-launch-failure nil))
      (should (equal (list (zettel-workspace-test-daemon--phase-operation
                            #'zettel-workspace-daemon--report-launch-failure
                            "the daemon is crash-looping: 3 starts in 120 seconds")
                           (zettel-workspace-test-daemon--phase-operation
                            #'zettel-workspace-daemon--report-launch-failure
                            "the daemon needs a state root"))
                     '("zettel.launch-failure-s" "zettel.launch-failure-s"))))))

(ert-deftest zettel-workspace-test-daemon-a-build-failure-echo-records-one-static-operation ()
  "Two build failures with different details record the same operation."
  (zettel-workspace-test-daemon--with-harness
    (let ((zettel-workspace-daemon-build-failure nil))
      (should (equal (list (zettel-workspace-test-daemon--phase-operation
                            #'zettel-workspace-daemon--report-build-failure "go build: exit 2")
                           (zettel-workspace-test-daemon--phase-operation
                            #'zettel-workspace-daemon--report-build-failure "npm ci failed"))
                     '("zettel.build-failure-s" "zettel.build-failure-s"))))))

(ert-deftest zettel-workspace-test-daemon-a-crash-loop-with-no-panic-says-so ()
  "A log that holds no panic is said, never left blank."
  (zettel-workspace-test-daemon--with-harness
    (let ((zettel-workspace-daemon-launch-failure nil))
      (cl-letf (((symbol-function 'zettel-workspace--frontend-stdio-log-last-panic) (lambda () nil)))
        ;; Act
        (zettel-workspace-daemon--report-crash-loop 3)
        ;; Assert
        (should (string-suffix-p "it last died of: no panic in its stdio log" zettel-workspace-daemon-launch-failure))))))

(ert-deftest zettel-workspace-test-daemon-the-third-quick-spawn-reports-the-crash-loop ()
  "The launcher's own spawns say the loop: the third inside the window reports it."
  (zettel-workspace-test-daemon--with-harness
    (let ((zettel-workspace-daemon--recent-spawns nil)
          (zettel-workspace-daemon-launch-failure nil))
      (cl-letf (((symbol-function 'zettel-workspace--frontend-stdio-log-last-panic) (lambda () "panic: boom")))
        ;; Arrange
        (zettel-workspace-daemon--start)
        (zettel-workspace-daemon--start)
        (should-not zettel-workspace-daemon-launch-failure)
        ;; Act
        (zettel-workspace-daemon--start)
        ;; Assert
        (should (string-match-p "crash-looping: 3 starts.*panic: boom" (or zettel-workspace-daemon-launch-failure "")))
        (should (zettel-workspace-test-daemon--logged-p :error "elisp.daemon.launch-failed detail=the daemon is crash-looping"))))))
