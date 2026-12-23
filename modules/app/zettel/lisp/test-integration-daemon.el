;;; test-integration-daemon.el --- Integration: daemon.el cold start -*- lexical-binding: t; -*-

;;; Commentary:

;; Scenario 14 of elisp-fanout.md §14: EMACS OWNS COLD START of the daemon,
;; and nothing after boot — everything later is the daemon's own blue-green.
;;
;; The four cases the ruling names:
;;   - no daemon.addr        → build, then start, then the link comes up;
;;   - a stale daemon.addr   → treated as ABSENT (an address nothing answers);
;;   - a build failure       → surfaced in a buffer with a WARNING, NO start;
;;   - a daemon that ANSWERS → adopted, with no build and no start, healthy or
;;     unhealthy alike.  Emacs NEVER kills a daemon that answers.
;;
;; The build and daemon commands are stub SHELL SCRIPTS written into the test's
;; own temp dir: cold start's contract is "run this script, then wait for
;; daemon.addr", and a stub that publishes an address exercises exactly that
;; without pulling the real daemon (another system) into the run.  Reaching
;; those boundaries for real is what `zettel-workspace-itest--with-cold-start' is
;; for; it also reaps the poll timer, the spawned daemon and the link a cold
;; start leaves behind, so no scenario inherits another's in-flight boot.

;;; Code:

(require 'ert)
(require 'cl-lib)

(load (expand-file-name "test-integration-helpers.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

;; Production names this suite depends on (daemon.el, §11; daemon-link.el, §6).
(declare-function zettel-workspace-daemon-ensure "daemon")
(declare-function zettel-workspace-daemon--cancel-departure-wait "daemon")
(declare-function zettel-workspace-daemon--departure-tick "daemon")
(declare-function zettel-workspace-frontend-daemon-ensure "daemon")
(declare-function zettel-workspace-link-up-p "daemon-link")
(declare-function zettel-workspace-link-primary "daemon-link")
(defvar zettel-workspace-daemon-build-script)
(defvar zettel-workspace-daemon-command)
(defvar zettel-workspace-daemon-boot-timeout-seconds)
(defvar zettel-workspace-daemon-boot-poll-interval-seconds)
(defvar zettel-workspace-daemon--departure-continuation)
(defvar zettel-workspace-daemon--departure-deadline)
(defvar zettel-workspace-daemon--departure-timer)
(defvar zettel-workspace-daemon-mode-line-segment)
(defvar zettel-workspace-link-up-functions)
(defvar zettel-workspace-link-no-daemon-functions)
(defvar zettel-workspace-link-reconnect-interval-seconds)
(defvar zettel-workspace-link-reconnect-max-interval-seconds)

;;;; ---- Stub scripts ----

(defun zettel-workspace-itest-daemon--write-script (path body)
  "Write an executable shell script at PATH whose body is BODY."
  (with-temp-file path
    (insert "#!/bin/sh\n" body "\n"))
  (set-file-modes path #o755)
  path)

(defmacro zettel-workspace-itest-daemon--with-stubs (dir &rest body)
  "Run BODY with DIR bound to a fresh temp dir holding the stub scripts.
The stubs record their invocations by appending to files in DIR, which
is how a test proves a script ran — or, just as importantly, did not.

THE BOOT POLL IS THE RESOLUTION OF EVERY DEADLINE HERE.  Production
polls for `daemon.addr' every
`zettel-workspace-daemon-boot-poll-interval-seconds' (250ms by default), and
the boot timeout can only be NOTICED on a tick — so a scenario whose
subject is the timeout pays the timeout PLUS up to a quarter second of
granularity, and one whose subject is the successful boot pays a quarter
second to notice an address that was already there.  Nothing being
tested is about the interval's length, and the fake publishes its
address the instant it binds, so the poll runs at 20ms here: the
timeouts the scenarios below set can then be sized by what they are
actually asserting rather than by the tick that has to catch them."
  (declare (indent 1) (debug (symbolp body)))
  `(zettel-workspace-test--with-temp-dir ,dir "zettel-workspace-itest-boot-"
     (let ((zettel-workspace-daemon-boot-poll-interval-seconds 0.02)
           ;; Each scenario's spawns are its own, so no batch of them reads
           ;; as one launcher's crash loop.
           (zettel-workspace-daemon--recent-spawns nil))
       ,@body)))

(defun zettel-workspace-itest-daemon--record-shell (command path)
  "Return shell that runs COMMAND and lands its stdout at PATH ATOMICALLY.

A PLAIN REDIRECT CREATES THE FILE BEFORE THE CONTENT REACHES IT, and every
reader here waits on the file APPEARING and then asserts on its whole
content -- so a reader arriving inside that window sees an empty file or a
prefix of the answer and fails on a mismatch that has nothing to do with
what the scenario is testing.  Writing beside the target and renaming makes
the file's existence and its completeness the same fact, because a rename
within one directory is atomic."
  (format "%s > %s.partial\nmv %s.partial %s" command path path path))

(defun zettel-workspace-itest-daemon--ran-p (dir name)
  "Return non-nil when the stub NAME recorded a run in DIR."
  (file-exists-p (expand-file-name name dir)))

(defmacro zettel-workspace-itest-daemon--with-claim-probe (daemon &rest body)
  "Run BODY with the boot-claim probe answering for DAEMON\='s own process.

THE FAKE DAEMON TAKES NO REAL BOOT CLAIM -- it is not the daemon binary
and never touches `daemon.lock\=' -- so the probe cannot be run for real
against it.  What the claim MEANS is modelled exactly: the real daemon
holds it for the lifetime of its process and the kernel frees it when
that process ends, so the fake\='s own process liveness is the answer."
  (declare (indent 1) (debug (symbolp body)))
  `(cl-letf (((symbol-function 'zettel-workspace--frontend-probe-boot-claim)
              (lambda (_binary _state-dir)
                (if (process-live-p (zettel-workspace-itest-daemon-process ,daemon))
                    zettel-workspace-daemon--claim-held-status
                  zettel-workspace-daemon--claim-free-status))))
     ,@body))

(defun zettel-workspace-itest-daemon--take-departure-tick ()
  "Cancel the scheduled departure tick without discarding its state.
The test can then call `zettel-workspace-daemon--departure-tick' at the exact
boundary it is asserting, without a scheduler race in between."
  (unless (and zettel-workspace-daemon--departure-timer
               (numberp zettel-workspace-daemon--departure-deadline)
               (functionp zettel-workspace-daemon--departure-continuation))
    (error "zettel-workspace-itest: incomplete departure wait timer=%S deadline=%S continuation=%S"
           zettel-workspace-daemon--departure-timer
           zettel-workspace-daemon--departure-deadline
           zettel-workspace-daemon--departure-continuation))
  (let ((deadline zettel-workspace-daemon--departure-deadline)
        (continuation zettel-workspace-daemon--departure-continuation))
    (zettel-workspace-daemon--cancel-departure-wait)
    (setq zettel-workspace-daemon--departure-deadline deadline
          zettel-workspace-daemon--departure-continuation continuation)))

(defun zettel-workspace-itest-daemon--line-count (path)
  "Return the number of lines PATH holds, or 0 when it does not exist yet.
A stub script appends one line per invocation, so this is how a scenario
counts exactly how many times it ran."
  (if (not (file-exists-p path))
      0
    (with-temp-buffer
      (insert-file-contents path)
      (count-lines (point-min) (point-max)))))

;;;; ---- An answering daemon is adopted ----

(ert-deftest zettel-workspace-itest-daemon-answering-daemon-is-adopted ()
  "A daemon that answers DaemonHealth is ADOPTED: no build, no start.
Ruled at kickoff: Emacs adopts any daemon that answers and only builds
and starts one when daemon.addr is absent or answers nothing."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir)
                       (format "touch %sbuild-ran" boot-dir)))
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir)
                       (format "touch %sstart-ran" boot-dir)))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil))
          ;; Act.
          (zettel-workspace-daemon-ensure)
          (zettel-workspace-itest--await-call daemon "DaemonHealth")
          ;; Assert.
          (should-not (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran"))
          (should-not (zettel-workspace-itest-daemon--ran-p boot-dir "start-ran"))
          ;; "adopt it ... `zettel-workspace-link-connect'" — adoption means the
          ;; link actually comes up, not merely that the probe was asked.
          (zettel-workspace-itest--wait-until (lambda () (zettel-workspace-link-up-p))
                                        nil "the link to come up")
          (should (zettel-workspace-link-up-p))
          ;; Adopting means standing the ONE `WatchDaemon' stream this link
          ;; holds, on the daemon that answered — not just answering the
          ;; probe and going no further.
          (zettel-workspace-itest--await-subscriber daemon "daemon")
          (should (zettel-workspace-itest--subscribers daemon "daemon")))))))

(ert-deftest zettel-workspace-itest-daemon-unhealthy-daemon-is-still-adopted ()
  "An UNHEALTHY daemon is still a daemon: adopted, never killed.
UNHEALTHY IS AN ANSWER; only a transport failure means there is no
daemon there."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (let* ((fault '((detail . "store socket unreachable")
                    (wsmReadOnly . ())))
           (response `((success . ((unhealthy . ((faults . [,fault]))))))))
      (zettel-workspace-itest--script daemon "DaemonHealth" response))
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir)
                       (format "touch %sstart-ran" boot-dir)))
               (zettel-workspace-daemon-command (list start))
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil))
          ;; Act.
          (zettel-workspace-daemon-ensure)
          (zettel-workspace-itest--await-call daemon "DaemonHealth")
          ;; Assert.
          (should-not (zettel-workspace-itest-daemon--ran-p boot-dir "start-ran"))
          ;; "adopt it ... `zettel-workspace-link-connect'" — UNHEALTHY IS AN
          ;; ANSWER, so it is adopted the same way a healthy one is: link up,
          ;; `WatchDaemon' standing.
          (zettel-workspace-itest--wait-until (lambda () (zettel-workspace-link-up-p))
                                        nil "the link to come up")
          (should (zettel-workspace-link-up-p))
          (zettel-workspace-itest--await-subscriber daemon "daemon")
          (should (zettel-workspace-itest--subscribers daemon "daemon")))))))

(ert-deftest zettel-workspace-itest-daemon-unhealthy-faults-reach-the-health-buffer ()
  "An adopted-but-unhealthy daemon's faults are surfaced, not swallowed.
The faults carry dynamic detail strings; the user must be able to see
what is wrong with the daemon they just adopted."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (let* ((fault '((detail . "store socket unreachable")
                    (wsmReadOnly . ())))
           (response `((success . ((unhealthy . ((faults . [,fault]))))))))
      (zettel-workspace-itest--script daemon "DaemonHealth" response))
    (zettel-workspace-itest--with-cold-start
      (let ((zettel-workspace-link-up-functions nil)
            (zettel-workspace-link-no-daemon-functions nil))
        ;; Act.
        (zettel-workspace-daemon-ensure)
        (zettel-workspace-itest--await-call daemon "DaemonHealth")
        ;; Assert.
        (zettel-workspace-itest--wait-until
         (lambda () (get-buffer "*zettel-workspace-health*"))
         nil "the health buffer")
        (with-current-buffer "*zettel-workspace-health*"
          (should (string-match-p "store socket unreachable" (buffer-string))))
        ;; "unhealthy faults go to `*zettel-workspace-health*' as a WARNING" — the
        ;; buffer alone is not a warning; the production log must carry the
        ;; unhealthy adoption at `warn' level too.
        (zettel-workspace-itest--await-log daemon "elisp.daemon.adopted-unhealthy" "warn")
        (should (zettel-workspace-itest--logged-p daemon "elisp.daemon.adopted-unhealthy"
                                            "warn"))))))

(ert-deftest zettel-workspace-itest-daemon-foreign-daemon-adoption-is-logged ()
  "Adopting a daemon this Emacs did not spawn is logged at INFO.
It is the normal path, not a fault — but it is worth being able to see in
the log which daemon a session attached to."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--with-cold-start
      (let ((zettel-workspace-link-up-functions nil)
            (zettel-workspace-link-no-daemon-functions nil))
        ;; Act.
        (zettel-workspace-daemon-ensure)
        (zettel-workspace-itest--await-call daemon "DaemonHealth")
        ;; Assert.
        (zettel-workspace-itest--await-log daemon "elisp.daemon.foreign-adopted" "info")
        (should (zettel-workspace-itest--logged-p daemon "elisp.daemon.foreign-adopted"
                                            "info"))))))

;;;; ---- No daemon.addr: build, then start ----

(ert-deftest zettel-workspace-itest-daemon-absent-addr-runs-the-build-script ()
  "With no daemon.addr, cold start runs the build script first.
The build script does its own build-if-stale work; Emacs only invokes
it."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--stop-daemon daemon t)
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir)
                       (format "touch %sbuild-ran" boot-dir)))
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir)
                       (format "touch %sstart-ran" boot-dir)))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               (zettel-workspace-daemon-boot-timeout-seconds 2)
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil))
          ;; Act.
          (zettel-workspace-daemon-ensure)
          ;; Assert.
          (zettel-workspace-itest--wait-until
           (lambda () (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran"))
           nil "the build script to run")
          (should (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran")))))))

(ert-deftest zettel-workspace-itest-daemon-absent-addr-starts-the-daemon-command ()
  "After a successful build, cold start runs the daemon command.
`daemon/bin/zettel' with NO required argv (E3): the state root
travels in the environment, never on the command line."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--stop-daemon daemon t)
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir) "exit 0"))
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir)
                       (format "touch %sstart-ran" boot-dir)))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               (zettel-workspace-daemon-boot-timeout-seconds 2)
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil))
          ;; Act.
          (zettel-workspace-daemon-ensure)
          ;; Assert.
          (zettel-workspace-itest--wait-until
           (lambda () (zettel-workspace-itest-daemon--ran-p boot-dir "start-ran"))
           nil "the daemon command to run")
          (should (zettel-workspace-itest-daemon--ran-p boot-dir "start-ran")))))))

(ert-deftest zettel-workspace-itest-daemon-start-exports-the-state-dir ()
  "The daemon command is started with ZETTEL_STATE_DIR exported.
There is ONE state root and it travels in the environment; a daemon that
inherited a different one would publish its address where nobody looks."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (let ((state-dir (zettel-workspace-itest-daemon-state-dir daemon)))
      (zettel-workspace-itest--stop-daemon daemon t)
      (zettel-workspace-itest--with-cold-start
        (zettel-workspace-itest-daemon--with-stubs boot-dir
          (let* ((build (zettel-workspace-itest-daemon--write-script
                         (expand-file-name "build.sh" boot-dir) "exit 0"))
                 (start (zettel-workspace-itest-daemon--write-script
                         (expand-file-name "start.sh" boot-dir)
                         (zettel-workspace-itest-daemon--record-shell
                          "printf '%s' \"$ZETTEL_STATE_DIR\""
                          (expand-file-name "state-dir" boot-dir))))
                 (zettel-workspace-daemon-build-script build)
                 (zettel-workspace-daemon-command (list start))
                 (zettel-workspace-daemon-boot-timeout-seconds 2)
                 (zettel-workspace-link-up-functions nil)
                 (zettel-workspace-link-no-daemon-functions nil))
            ;; Act.
            (zettel-workspace-daemon-ensure)
            ;; Assert.
            (zettel-workspace-itest--wait-until
             (lambda () (zettel-workspace-itest-daemon--ran-p boot-dir "state-dir"))
             nil "the daemon command to record its state dir")
            (with-temp-buffer
              (insert-file-contents (expand-file-name "state-dir" boot-dir))
              (should (equal (file-name-as-directory
                              (expand-file-name (string-trim (buffer-string))))
                             (file-name-as-directory
                              (expand-file-name state-dir)))))))))))

(ert-deftest zettel-workspace-itest-daemon-links-up-once-the-addr-appears ()
  "Cold start finishes by connecting, once the started daemon publishes.
Waiting is done with a timer against a deadline, never a sleep — the
whole point is that Emacs stays responsive while the daemon boots."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (let ((binary (zettel-workspace-itest--ensure-binary)))
      (zettel-workspace-itest--stop-daemon daemon t)
      (zettel-workspace-itest--with-cold-start
        (zettel-workspace-itest-daemon--with-stubs boot-dir
          (let* ((build (zettel-workspace-itest-daemon--write-script
                         (expand-file-name "build.sh" boot-dir) "exit 0"))
                 ;; The stub daemon IS the fake: `exec' replaces the stub, so
                 ;; the process Emacs spawned and supervises is the fake
                 ;; itself, and it publishes daemon.addr into the one state
                 ;; root exactly as the real daemon does.
                 (start (zettel-workspace-itest-daemon--write-script
                         (expand-file-name "start.sh" boot-dir)
                         (format "exec %s" (shell-quote-argument binary))))
                 (zettel-workspace-daemon-build-script build)
                 (zettel-workspace-daemon-command (list start))
                 (zettel-workspace-daemon-boot-timeout-seconds 10)
                 (zettel-workspace-link-reconnect-interval-seconds 0.05)
                 (zettel-workspace-link-reconnect-max-interval-seconds 0.2)
                 (zettel-workspace-link-up-functions nil)
                 (zettel-workspace-link-no-daemon-functions nil))
            ;; Act.
            (zettel-workspace-daemon-ensure)
            ;; Assert.
            (zettel-workspace-itest--wait-until (lambda () (zettel-workspace-link-up-p))
                                          nil "the link to come up")
            (should (zettel-workspace-link-up-p))
            ;; "INFO `elisp.daemon.foreign-adopted' when this Emacs did NOT
            ;; spawn it" — the negative: THIS Emacs spawned this daemon
            ;; itself (cold start's build-and-start path), so it must never
            ;; be logged as foreign.
            (should-not (zettel-workspace-itest--logged-p daemon "elisp.daemon.foreign-adopted"))))))))

;;;; ---- A stale address ----

(ert-deftest zettel-workspace-itest-daemon-stale-addr-is-treated-as-absent ()
  "An address nothing answers is a STALE FILE: treated as absent, warned.
A transport failure against daemon.addr proves there is no daemon, which
is a different fact from an unhealthy one."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (let ((addr-file (zettel-workspace-itest--addr-file
                      (zettel-workspace-itest-daemon-state-dir daemon))))
      (zettel-workspace-itest--stop-daemon daemon t)
      ;; A leftover address pointing at a port nothing listens on.
      (with-temp-file addr-file (insert "127.0.0.1:1\n"))
      (zettel-workspace-itest--with-cold-start
        (zettel-workspace-itest-daemon--with-stubs boot-dir
          (let* ((build (zettel-workspace-itest-daemon--write-script
                         (expand-file-name "build.sh" boot-dir)
                         (format "touch %sbuild-ran" boot-dir)))
                 (start (zettel-workspace-itest-daemon--write-script
                         (expand-file-name "start.sh" boot-dir)
                         (format "touch %sstart-ran" boot-dir)))
                 (zettel-workspace-daemon-build-script build)
                 (zettel-workspace-daemon-command (list start))
                 (zettel-workspace-daemon-boot-timeout-seconds 2)
                 (zettel-workspace-link-up-functions nil)
                 (zettel-workspace-link-no-daemon-functions nil))
            ;; Act.
            (zettel-workspace-daemon-ensure)
            ;; Assert: the stale file is warned about and the build proceeds.
            (zettel-workspace-itest--wait-until
             (lambda () (zettel-workspace-itest--logged-p daemon "elisp.daemon.stale-addr"
                                                    "warn"))
             nil "the stale-addr warning")
            (zettel-workspace-itest--wait-until
             (lambda () (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran"))
             nil "the build script to run")
            (should (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran"))
            ;; "treated as absent" — absent means the FULL absent sequence,
            ;; build AND start, not merely the build half of it.
            (zettel-workspace-itest--wait-until
             (lambda () (zettel-workspace-itest-daemon--ran-p boot-dir "start-ran"))
             nil "the daemon command to run")
            (should (zettel-workspace-itest-daemon--ran-p boot-dir "start-ran"))))))))

;;;; ---- A boot that never publishes daemon.addr ----

(ert-deftest zettel-workspace-itest-daemon-boot-timeout-surfaces-with-no-link ()
  "A started daemon that never publishes daemon.addr times out, not hangs.
If the boot wait kept polling forever, this test itself would fail on
the harness's own deadline instead of on the small boot timeout the
scenario sets — proving both that the timeout is surfaced and that
nothing here can hang past it."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--stop-daemon daemon t)
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir) "exit 0"))
               ;; Starts and idles WITHOUT ever writing daemon.addr.
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir) "exec sleep 30"))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               ;; "wait for daemon.addr up to
               ;; `zettel-workspace-daemon-boot-timeout-seconds' (30)" — rebound
               ;; small (well under the harness's default wait) so a scenario
               ;; that pins the timeout stays fast.  250ms, not a second:
               ;; what is asserted is that the timeout FIRES and how it is
               ;; surfaced, never how long it was, and the boot poll runs at
               ;; 20ms here, so a quarter second is still an order of
               ;; magnitude above the tick that has to notice it.
               (zettel-workspace-daemon-boot-timeout-seconds 0.25)
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil))
          ;; Act.
          (zettel-workspace-daemon-ensure)
          ;; Assert: the timeout is surfaced in the production log ...
          (zettel-workspace-itest--wait-until
           (lambda () (zettel-workspace-itest--logged-p daemon "elisp.daemon.boot-timeout"))
           4 "the boot timeout to be logged")
          (should (zettel-workspace-itest--logged-p daemon "elisp.daemon.boot-timeout"))
          ;; ... and no link ever comes up from a daemon that never published.
          (should-not (zettel-workspace-link-up-p)))))))

;;;; ---- The default daemon command and no argv ----

(defconst zettel-workspace-itest-daemon--module-root
  (file-name-as-directory
   (expand-file-name ".." (file-name-directory (or load-file-name
                                                   buffer-file-name
                                                   default-directory))))
  "Absolute path to the `modules/app/zettel/' directory.
Captured AT LOAD TIME, the way daemon.el captures its own root: inside an
ERT body `load-file-name' is already nil, so deriving it there would ask
the test to know the path the module derives for itself.")

(ert-deftest zettel-workspace-itest-daemon-command-default-and-account-argv ()
  "`zettel-workspace-daemon-command' defaults to the module's own binary, and the
spawn appends the two account-root flags the daemon REQUIRES.
A wrong default binary path would silently point cold start at nothing; a
spawn without the roots exits 2 before the daemon ever serves."
  ;; Arrange: the default value, independent of any override.  This suite
  ;; file lives in the same `lisp/' directory as daemon.el, so the module
  ;; root is derived the same way daemon.el derives it, without depending
  ;; on the harness's own notion of that path.
  (let* ((expected (expand-file-name "daemon/bin/zettel"
                                     zettel-workspace-itest-daemon--module-root)))
    ;; Assert: "the default the module's `daemon/bin/zettel', no argv".
    (should (equal (default-value 'zettel-workspace-daemon-command) (list expected))))
  ;; Arrange: a cold start whose start stub records its own argument count.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--stop-daemon daemon t)
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir) "exit 0"))
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir)
                       (zettel-workspace-itest-daemon--record-shell
                        "printf '%s\\n' \"$@\""
                        (expand-file-name "argv" boot-dir))))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               (zettel-workspace-daemon-boot-timeout-seconds 2)
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil))
          ;; Act.
          (zettel-workspace-daemon-ensure)
          ;; Assert: the spawn passes exactly the two account-root flags.
          (zettel-workspace-itest--wait-until
           (lambda () (zettel-workspace-itest-daemon--ran-p boot-dir "argv"))
           nil "the daemon command to record its arguments")
          (with-temp-buffer
            (insert-file-contents (expand-file-name "argv" boot-dir))
            (should (equal (split-string (string-trim (buffer-string)) "\n" t)
                           (cdr (zettel-workspace-daemon--argv))))))))))

(ert-deftest zettel-workspace-itest-daemon-the-spawn-receives-the-default-account-root ()
  "The spawned process is handed the default account root, expanded, as the OS saw
it.
The recorded argv is what the spawned process received, so a launcher that
composed the flag and then dropped it fails here."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--stop-daemon daemon t)
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir) "exit 0"))
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir)
                       (zettel-workspace-itest-daemon--record-shell
                        "printf '%s\\n' \"$@\""
                        (expand-file-name "argv" boot-dir))))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               (zettel-workspace-daemon-default-config-dir "~/itest-default-root")
               (zettel-workspace-daemon-multi-repo-config-dir "~/itest-multi-root")
               (zettel-workspace-daemon-boot-timeout-seconds 2)
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil))
          ;; Act.
          (zettel-workspace-daemon-ensure)
          (zettel-workspace-itest--wait-until
           (lambda () (zettel-workspace-itest-daemon--ran-p boot-dir "argv"))
           nil "the daemon command to record its arguments")
          ;; Assert.
          (let ((argv (with-temp-buffer
                        (insert-file-contents (expand-file-name "argv" boot-dir))
                        (split-string (string-trim (buffer-string)) "\n" t))))
            (should (equal (cadr (member "--default-config-dir" argv))
                           (expand-file-name "~/itest-default-root")))))))))

(ert-deftest zettel-workspace-itest-daemon-the-spawn-receives-the-multi-repo-account-root ()
  "The spawned process is handed the multi-repo account root, expanded, as the OS
saw it.
The recorded argv is what the spawned process received, so a launcher that
composed the flag and then dropped it fails here."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--stop-daemon daemon t)
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir) "exit 0"))
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir)
                       (zettel-workspace-itest-daemon--record-shell
                        "printf '%s\\n' \"$@\""
                        (expand-file-name "argv" boot-dir))))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               (zettel-workspace-daemon-default-config-dir "~/itest-default-root")
               (zettel-workspace-daemon-multi-repo-config-dir "~/itest-multi-root")
               (zettel-workspace-daemon-boot-timeout-seconds 2)
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil))
          ;; Act.
          (zettel-workspace-daemon-ensure)
          (zettel-workspace-itest--wait-until
           (lambda () (zettel-workspace-itest-daemon--ran-p boot-dir "argv"))
           nil "the daemon command to record its arguments")
          ;; Assert.
          (let ((argv (with-temp-buffer
                        (insert-file-contents (expand-file-name "argv" boot-dir))
                        (split-string (string-trim (buffer-string)) "\n" t))))
            (should (equal (cadr (member "--multi-repo-config-dir" argv))
                           (expand-file-name "~/itest-multi-root")))))))))

;;;; ---- A build failure ----

(ert-deftest zettel-workspace-itest-daemon-build-failure-does-not-start-a-daemon ()
  "A failed build stops cold start: NO daemon command runs.
Starting a daemon from a build that failed would run a stale or broken
binary and call it success."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--stop-daemon daemon t)
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir)
                       "echo 'compile error: undefined symbol' >&2\nexit 1"))
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir)
                       (format "touch %sstart-ran" boot-dir)))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               (zettel-workspace-daemon-boot-timeout-seconds 2)
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil))
          ;; Act.
          (zettel-workspace-daemon-ensure)
          ;; Assert.
          (zettel-workspace-itest--wait-until
           (lambda () (zettel-workspace-itest--logged-p daemon "elisp.daemon.build-failed"
                                                  "warn"))
           nil "the build-failure warning")
          (should-not (zettel-workspace-itest-daemon--ran-p boot-dir "start-ran")))))))

(ert-deftest zettel-workspace-itest-daemon-build-failure-surfaces-the-output ()
  "A failed build's output is put in a buffer the user can read.
The failure is surfaced, never swallowed: there is no automatic retry, so
the message is the whole recovery path."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--stop-daemon daemon t)
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir)
                       "echo 'compile error: undefined symbol' >&2\nexit 1"))
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir) "exit 0"))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               (zettel-workspace-daemon-boot-timeout-seconds 2)
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil))
          ;; Act.
          (zettel-workspace-daemon-ensure)
          ;; Assert.
          ;; The capture buffer now exists from the moment the build process
          ;; is spawned, so its EXISTENCE no longer means the output landed;
          ;; the output itself is what this waits on.
          (zettel-workspace-itest--wait-until
           (lambda ()
             (let ((buffer (get-buffer "*zettel-workspace-build-frontend*")))
               (and buffer
                    (with-current-buffer buffer
                      (string-match-p "compile error" (buffer-string))))))
           nil "the build output to be captured")
          (with-current-buffer "*zettel-workspace-build-frontend*"
            (should (string-match-p "compile error" (buffer-string)))))))))

(ert-deftest zettel-workspace-itest-daemon-build-failure-segment-and-interactive-retry ()
  "The mode-line names a failed build; only the INTERACTIVE ensure retries.
The failed build must run exactly once from cold start's own ensure —
any more and the \"no automatic retry\" ruling is broken; any less and
`zettel-workspace-frontend-daemon-ensure' would not actually be a retry."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--stop-daemon daemon t)
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((counter (expand-file-name "build-count" boot-dir))
               (build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir)
                       (format "echo run >> %s\nexit 1" counter)))
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir)
                       (format "touch %sstart-ran" boot-dir)))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               (zettel-workspace-daemon-boot-timeout-seconds 2)
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil))
          ;; Act: the automatic cold start.
          (zettel-workspace-daemon-ensure)
          (zettel-workspace-itest--wait-until
           (lambda () (file-exists-p counter))
           nil "the build script to run")
          ;; THE COUNTER IS NOT THE FAILURE.  The script appends its line and
          ;; only THEN exits; the segment is set by the sentinel behind that
          ;; exit, so it is its own fact and has to be waited for as one.
          (zettel-workspace-itest--wait-until
           (lambda () (equal zettel-workspace-daemon-mode-line-segment "daemon: build failed"))
           nil "the build-failure mode-line segment")
          ;; Assert: "the mode-line segment \"daemon: build failed\"" —
          ;; the exact text.
          (should (equal zettel-workspace-daemon-mode-line-segment "daemon: build failed"))
          ;; Assert: "no automatic retry" — exactly one run so far.
          (should (= 1 (zettel-workspace-itest-daemon--line-count counter)))
          ;; Act: "`zettel-workspace-frontend-daemon-ensure' (interactive) retries".
          (zettel-workspace-frontend-daemon-ensure)
          ;; Assert: the retry ran the build a SECOND time.
          (zettel-workspace-itest--wait-until
           (lambda () (= 2 (zettel-workspace-itest-daemon--line-count counter)))
           nil "the interactive retry to run the build a second time")
          (should (= 2 (zettel-workspace-itest-daemon--line-count counter))))))))

;;;; ---- Audit-2 additions (R-SUITE-2) ----
;;
;; Findings 39-42 of docs/overhaul/reports/elisp-suite-audit-2.md.  Kept in
;; their own section so they merge cleanly beside concurrent edits above.

(declare-function zettel-workspace-frontend-daemon-restart "daemon")
(declare-function zettel-workspace-link-connect "daemon-link")
(declare-function zettel-workspace-itest--script "test-integration-helpers")
(defvar zettel-workspace-daemon-build-failure)

;; audit-2 #39
(ert-deftest zettel-workspace-itest-daemon-health-error-arm-is-still-adopted ()
  "A daemon that REFUSES the health question still answered it: adopt it.
elisp.md: \"Emacs adopts any daemon that answers DaemonHealth\".
`DaemonHealthError' declares no arms at all, so `{}' is the legal whole
of a refusal — something is serving on that address, which is the only
question cold start is asking, so the refusal is a WARNING beside the
adoption rather than a reason to build and start a second daemon."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "DaemonHealth" '((error . ())))
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir)
                       (format "touch %sbuild-ran" boot-dir)))
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir)
                       (format "touch %sstart-ran" boot-dir)))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil))
          ;; Act.
          (zettel-workspace-daemon-ensure)
          (zettel-workspace-itest--await-call daemon "DaemonHealth")
          ;; Assert: the refusal is surfaced ...
          (zettel-workspace-itest--await-log daemon "elisp.daemon.health-error" "warn")
          ;; ... nothing was built or started ...
          (should-not (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran"))
          (should-not (zettel-workspace-itest-daemon--ran-p boot-dir "start-ran"))
          ;; ... and the daemon that refused is nonetheless the link's.
          (zettel-workspace-itest--wait-until (lambda () (zettel-workspace-link-up-p))
                                        nil "the link to come up")
          (should (zettel-workspace-link-up-p))
          (zettel-workspace-itest--await-subscriber daemon "daemon")
          (should (zettel-workspace-itest--subscribers daemon "daemon")))))))

;; audit-2 #40
(ert-deftest zettel-workspace-itest-daemon-boot-timeout-is-logged-at-error ()
  "The boot timeout is logged at ERROR, not at some unstated level.
fanout §11 names the surfaced timeout beside the build failure's
\"WARNING, `message'\"; a timeout recorded at `debug' would be invisible
to the remediation loop that reads these runs by level."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--stop-daemon daemon t)
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir) "exit 0"))
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir) "exec sleep 30"))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               ;; 250ms, not a second: what these scenarios assert is that
               ;; the timeout FIRES and how it is surfaced, never how long it
               ;; was -- and the boot poll runs at 20ms here, so a quarter
               ;; second is still an order of magnitude above the tick that
               ;; has to notice it.
               (zettel-workspace-daemon-boot-timeout-seconds 0.25)
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil))
          ;; Act.
          (zettel-workspace-daemon-ensure)
          ;; Assert.
          (zettel-workspace-itest--wait-until
           (lambda () (zettel-workspace-itest--logged-p daemon "elisp.daemon.boot-timeout"
                                                  "error"))
           4 "the boot timeout to be logged at error")
          (should (zettel-workspace-itest--logged-p daemon "elisp.daemon.boot-timeout"
                                              "error")))))))

;; audit-2 #40
(ert-deftest zettel-workspace-itest-daemon-boot-timeout-surfaces-a-message-and-no-build-segment ()
  "A boot timeout is told to the user, and is NOT reported as a build failure.
fanout §11: the timeout is surfaced.  The mode-line segment belongs to
the BUILD state, and this build succeeded — a timeout that painted
\"daemon: build failed\" would send the user to fix a build that is fine."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--stop-daemon daemon t)
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir) "exit 0"))
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir) "exec sleep 30"))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               ;; 250ms for the same reason as its siblings above: the
               ;; subject is the surfaced timeout, not its length.
               (zettel-workspace-daemon-boot-timeout-seconds 0.25)
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil)
               (messages nil))
          (cl-letf (((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (if args (apply #'format fmt args) fmt) messages)
                       nil)))
            ;; Act: the INTERACTIVE ensure, which is what a user reaches.
            (zettel-workspace-frontend-daemon-ensure)
            ;; Assert: the timeout reaches the echo area.
            (zettel-workspace-itest--wait-until
             (lambda () (seq-some (lambda (m) (string-match-p "NOT ready" m)) messages))
             4 "the boot timeout to be surfaced to the user"))
          ;; Assert: and the build state is untouched.  The segment may be
          ;; carrying the short-lived "stack built in N.Ns" note from the
          ;; build that SUCCEEDED — what it must never say is that the build
          ;; failed, which is the misdirection this scenario exists to catch.
          (should (null zettel-workspace-daemon-build-failure))
          (should-not (equal zettel-workspace-daemon-mode-line-segment
                             "daemon: build failed")))))))

;; audit-2 #41
(ert-deftest zettel-workspace-itest-daemon-restart-asks-the-daemon-to-stop-itself ()
  "`zettel-workspace-frontend-daemon-restart' STOPS the daemon by asking it to
exit.
fanout §11; daemon.el: \"EMACS NEVER KILLS A DAEMON.\"  The stop is
`UpdateShutdownSchedule{now}' with an operator reason naming this editor,
which is the only shutdown that strands nothing."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir) "exit 0"))
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir) "exit 0"))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               ;; 250ms, not a second: what these scenarios assert is that
               ;; the timeout FIRES and how it is surfaced, never how long it
               ;; was -- and the boot poll runs at 20ms here, so a quarter
               ;; second is still an order of magnitude above the tick that
               ;; has to notice it.
               (zettel-workspace-daemon-boot-timeout-seconds 0.25)
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil))
          ;; The link must be standing: the stop goes out on the primary.
          (zettel-workspace-daemon-ensure)
          (zettel-workspace-itest--wait-until (lambda () (zettel-workspace-link-up-p))
                                        nil "the link to come up")
          ;; Act.
          (zettel-workspace-frontend-daemon-restart)
          (zettel-workspace-itest--await-call daemon "UpdateShutdownSchedule")
          ;; Assert.
          (let ((body (car (zettel-workspace-itest--call-bodies
                            daemon "UpdateShutdownSchedule"))))
            (should (assq 'now body))
            (should (equal (zettel-workspace-itest--body-field
                            body 'now 'reason 'operator 'note)
                           "emacs"))))))))

;; audit-2 #41
(ert-deftest zettel-workspace-itest-daemon-restart-then-ensures-a-fresh-daemon ()
  "A restart brings a FRESH daemon up once the old one is gone.
fanout §11: the restart is \"stop then ensure\" — \"the daemon is ASKED to
exit, the link tears down, and the ensure brings a fresh one up from a
fresh build.\"  An ensure that ran while the departing daemon still
answered would simply re-adopt the daemon it just asked to leave, and no
fresh build would ever happen."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-daemon--with-claim-probe daemon
      (zettel-workspace-itest--with-cold-start
	(zettel-workspace-itest-daemon--with-stubs boot-dir
          (let* ((build (zettel-workspace-itest-daemon--write-script
			 (expand-file-name "build.sh" boot-dir)
			 (format "touch %sbuild-ran" boot-dir)))
		 (start (zettel-workspace-itest-daemon--write-script
			 (expand-file-name "start.sh" boot-dir)
			 (format "touch %sstart-ran" boot-dir)))
		 (zettel-workspace-daemon-build-script build)
		 (zettel-workspace-daemon-command (list start))
		 (zettel-workspace-daemon-boot-timeout-seconds 2.0)
		 (zettel-workspace-link-up-functions nil)
		 (zettel-workspace-link-no-daemon-functions nil))
            ;; The link must be standing: the stop goes out on the primary,
            ;; and the restart sequences everything else on its ack.
            (zettel-workspace-daemon-ensure)
            (zettel-workspace-itest--wait-until (lambda () (zettel-workspace-link-up-p))
                                          nil "the link to come up")
            ;; Act.
            (zettel-workspace-frontend-daemon-restart)
            (zettel-workspace-itest--await-call daemon "UpdateShutdownSchedule")
            ;; The daemon does what it was asked: it exits, which releases the
            ;; boot claim -- the state a fresh ensure must see.
            ;; The fake honours the ask on its own control endpoint -- it has
            ;; no shutdown scheduler of its own to run down.
            (zettel-workspace-itest--exit daemon)
            ;; THE PROCESS ENDING IS THE DEPARTURE, not the address going away:
            ;; the daemon withdraws `daemon.addr' at the START of its shutdown
            ;; and holds the boot claim until its process ends.
            (zettel-workspace-itest--wait-until
             (lambda () (not (process-live-p
                              (zettel-workspace-itest-daemon-process daemon))))
             nil "the stopped daemon's process to end")
            ;; Assert: the ensure half of the restart built and started one.
            (zettel-workspace-itest--wait-until
             (lambda () (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran"))
             3 "the restart's own ensure to run the build script")
            (should (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran"))
            (zettel-workspace-itest--wait-until
             (lambda () (zettel-workspace-itest-daemon--ran-p boot-dir "start-ran"))
             3 "the restart's own ensure to start a daemon")
            (should (zettel-workspace-itest-daemon--ran-p boot-dir "start-ran"))))))))

;; audit-2 #42
(ert-deftest zettel-workspace-itest-daemon-no-daemon-hook-is-globally-registered ()
  "Cold start hangs off `zettel-workspace-link-no-daemon-functions' at LOAD time.
daemon.el registers `zettel-workspace-daemon-ensure' there, and every other
cold-start test scratch-binds the hook to nil and calls the ensure
directly — so the registration itself is unpinned everywhere else.  Here
`zettel-workspace-link-connect' is the ONLY thing called: the absence of
`daemon.addr' has to reach cold start through production's own wiring."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--stop-daemon daemon t)
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir)
                       (format "touch %sbuild-ran\nexit 0" boot-dir)))
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir)
                       (format "touch %sstart-ran" boot-dir)))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               (zettel-workspace-daemon-boot-timeout-seconds 1.0))
          ;; Assert the wiring exists at all, then drive it.
          (should (memq #'zettel-workspace-daemon-ensure
                        (default-value 'zettel-workspace-link-no-daemon-functions)))
          ;; Act: NO ensure call anywhere here.
          (zettel-workspace-link-connect)
          ;; Assert.
          (zettel-workspace-itest--wait-until
           (lambda () (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran"))
           5 "the no-daemon hook to reach cold start's build script")
          (should (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran")))))))

;;;; ---- Audit-3 additions (R-SUITE-3) ----
;;
;; Findings 12-17 of docs/overhaul/reports/elisp-suite-audit-3.md.  Kept in
;; their own section so they merge cleanly beside concurrent edits above.

(defvar zettel-workspace-connect-unary-timeout-seconds)

;; audit-3 #12
(ert-deftest zettel-workspace-itest-daemon-restart-awaits-departure-before-ensuring ()
  "The restart's departure wait is a GATE, not a race with the ack.
R-RED-MISC: \"stop ack -> teardown -> await the departure -> ensure\".
One departure tick while the fake still answers must show no re-probe and
no ensure at all -- only the tick after it actually exits may run the
build-and-start half of the restart."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-daemon--with-claim-probe daemon
      (zettel-workspace-itest--with-cold-start
	(zettel-workspace-itest-daemon--with-stubs boot-dir
          (let* ((build (zettel-workspace-itest-daemon--write-script
			 (expand-file-name "build.sh" boot-dir)
			 (format "touch %sbuild-ran" boot-dir)))
		 (start (zettel-workspace-itest-daemon--write-script
			 (expand-file-name "start.sh" boot-dir)
			 (format "touch %sstart-ran" boot-dir)))
		 (zettel-workspace-daemon-build-script build)
		 (zettel-workspace-daemon-command (list start))
		 (zettel-workspace-daemon-boot-timeout-seconds 5.0)
		 (zettel-workspace-link-up-functions nil)
		 (zettel-workspace-link-no-daemon-functions nil))
            (zettel-workspace-daemon-ensure)
            (zettel-workspace-itest--wait-until (lambda () (zettel-workspace-link-up-p))
                                          nil "the link to come up")
            (let ((health-calls-before (length (zettel-workspace-itest--calls daemon "DaemonHealth"))))
              ;; Act: restart, but the fake is left running past its ack.
              (zettel-workspace-frontend-daemon-restart)
              (zettel-workspace-itest--await-call daemon "UpdateShutdownSchedule")
              (zettel-workspace-itest--await-log daemon "elisp.daemon.departure-waiting")
              ;; Assert: drive a complete pre-deadline poll while the fake is
              ;; still alive.  The timeout behavior has its own test below; this
              ;; subject fixes the deadline in the future so a host suspend
              ;; cannot select that other branch between two assertions.
              (setq zettel-workspace-daemon--departure-deadline most-positive-fixnum)
              (zettel-workspace-itest-daemon--take-departure-tick)
              (zettel-workspace-daemon--departure-tick)
              (should zettel-workspace-daemon--departure-timer)
              (should (= health-calls-before (length (zettel-workspace-itest--calls daemon "DaemonHealth"))))
              (should-not (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran"))
              (should-not (zettel-workspace-itest-daemon--ran-p boot-dir "start-ran"))
              ;; Act: only now does the fake actually leave.
              (zettel-workspace-itest-daemon--take-departure-tick)
              (zettel-workspace-itest--exit daemon)
              (zettel-workspace-itest--wait-until
               (lambda () (not (process-live-p
				(zettel-workspace-itest-daemon-process daemon))))
               nil "the stopped daemon's process to end")
              ;; Assert: the ensure half proceeds once the claim comes free.
              (zettel-workspace-daemon--departure-tick)
              (zettel-workspace-itest--wait-until
               (lambda () (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran"))
               3 "the restart's own ensure to run the build script")
              (should (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran"))
              (zettel-workspace-itest--wait-until
               (lambda () (zettel-workspace-itest-daemon--ran-p boot-dir "start-ran"))
               3 "the restart's own ensure to start a daemon")
              (should (zettel-workspace-itest-daemon--ran-p boot-dir "start-ran")))))))))

;; audit-3 #12
(ert-deftest zettel-workspace-itest-daemon-restart-departure-timeout-aborts-with-the-still-live-daemon ()
  "A departure wait that times out aborts without adopting the old daemon.
`zettel-workspace-daemon-boot-timeout-seconds' doubles as the departure-wait
deadline (cross-suite note); a daemon that still holds the boot claim
inside it is not gone, so the restart must remain failed rather than
re-linking to the same process and reporting success."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-daemon--with-claim-probe daemon
      (zettel-workspace-itest--with-cold-start
	(zettel-workspace-itest-daemon--with-stubs boot-dir
          (let* ((build (zettel-workspace-itest-daemon--write-script
			 (expand-file-name "build.sh" boot-dir)
			 (format "touch %sbuild-ran" boot-dir)))
		 (start (zettel-workspace-itest-daemon--write-script
			 (expand-file-name "start.sh" boot-dir)
			 (format "touch %sstart-ran" boot-dir)))
		 (zettel-workspace-daemon-build-script build)
		 (zettel-workspace-daemon-command (list start))
		 (zettel-workspace-daemon-boot-timeout-seconds 0.5)
		 (zettel-workspace-link-up-functions nil)
		 (zettel-workspace-link-no-daemon-functions nil)
		 (messages nil))
            (zettel-workspace-daemon-ensure)
            (zettel-workspace-itest--wait-until (lambda () (zettel-workspace-link-up-p))
                                          nil "the link to come up")
            ;; Act: restart, but the fake is NEVER asked to exit -- it answers
            ;; the stop and simply keeps running, exactly like a departure
            ;; that never actually completes.
            (cl-letf (((symbol-function 'message)
                       (lambda (fmt &rest args)
			 (push (if args (apply #'format fmt args) fmt) messages)
			 nil)))
              (zettel-workspace-frontend-daemon-restart)
              (zettel-workspace-itest--await-call daemon "UpdateShutdownSchedule")
              ;; Assert: the wait gives up and preserves a failed restart.
              (zettel-workspace-itest--await-log daemon "elisp.daemon.departure-timeout" "warn")
              (zettel-workspace-itest--await-log daemon "elisp.daemon.restart-abandoned" "error")
              (should (member "zettel: not restarted: the accepted daemon stop never completed"
                              messages)))
            (should-not (zettel-workspace-link-up-p))
            (should-not (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran"))
            (should-not (zettel-workspace-itest-daemon--ran-p boot-dir "start-ran"))
            (should (process-live-p (zettel-workspace-itest-daemon-process daemon)))))))))

;; audit-3 #13
(ert-deftest zettel-workspace-itest-daemon-restart-abandoned-on-stop-refusal ()
  "A `nothingScheduled' refusal of the stop abandons the restart outright.
daemon.el: \"the refusal stands and the link is left alone\" -- ensuring
here would adopt the daemon it just asked to leave and report a restart
that never happened."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "UpdateShutdownSchedule"
                              '((error . ((nothingScheduled . ())))))
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir)
                       (format "touch %sbuild-ran" boot-dir)))
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir)
                       (format "touch %sstart-ran" boot-dir)))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               (zettel-workspace-daemon-boot-timeout-seconds 2.0)
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil)
               (messages nil))
          (zettel-workspace-daemon-ensure)
          (zettel-workspace-itest--wait-until (lambda () (zettel-workspace-link-up-p))
                                        nil "the link to come up")
          (cl-letf (((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (if args (apply #'format fmt args) fmt) messages)
                       nil)))
            ;; Act.
            (zettel-workspace-frontend-daemon-restart)
            (zettel-workspace-itest--await-call daemon "UpdateShutdownSchedule")
            ;; Assert: the refusal and the abandonment are both on the record.
            (zettel-workspace-itest--await-log daemon "elisp.daemon.stop-refused" "error")
            (zettel-workspace-itest--await-log daemon "elisp.daemon.restart-abandoned" "error")
            (zettel-workspace-itest--wait-until
             (lambda () (seq-some (lambda (m) (string-match-p "not restarted: daemon refused" m)) messages))
             3 "the abandonment to be told to the user"))
          ;; Assert: nothing was built or started, the link never came down,
          ;; and the fake is still there to prove nothing killed it.
          (should-not (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran"))
          (should-not (zettel-workspace-itest-daemon--ran-p boot-dir "start-ran"))
          (should (zettel-workspace-link-up-p))
          (should (process-live-p (zettel-workspace-itest-daemon-process daemon))))))))

;; audit-3 #13
(ert-deftest zettel-workspace-itest-daemon-restart-abandoned-on-stop-transport-failure ()
  "An UNREACHABLE stop (a transport failure, not a refused arm) also abandons.
daemon.el treats a transport failure on the stop exactly like a refused
arm: the link is left alone rather than risk re-adopting a daemon that
never actually heard the ask."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--with-cold-start
      (zettel-workspace-itest-daemon--with-stubs boot-dir
        (let* ((build (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "build.sh" boot-dir)
                       (format "touch %sbuild-ran" boot-dir)))
               (start (zettel-workspace-itest-daemon--write-script
                       (expand-file-name "start.sh" boot-dir)
                       (format "touch %sstart-ran" boot-dir)))
               (zettel-workspace-daemon-build-script build)
               (zettel-workspace-daemon-command (list start))
               (zettel-workspace-daemon-boot-timeout-seconds 2.0)
               (zettel-workspace-link-up-functions nil)
               (zettel-workspace-link-no-daemon-functions nil))
          (zettel-workspace-daemon-ensure)
          (zettel-workspace-itest--wait-until (lambda () (zettel-workspace-link-up-p))
                                        nil "the link to come up")
          ;; Arrange: hold the stop's ANSWER open, and shrink the unary
          ;; timeout so the client gives up on it -- a transport failure,
          ;; never a daemon-authored arm.
          (zettel-workspace-itest--gate daemon "UpdateShutdownSchedule")
          (unwind-protect
              (let ((zettel-workspace-connect-unary-timeout-seconds 0.3))
                ;; Act.
                (zettel-workspace-frontend-daemon-restart)
                (zettel-workspace-itest--await-call daemon "UpdateShutdownSchedule")
                ;; Assert: the transport failure, not a refusal, is what is
                ;; logged, and the restart still abandons.
                (zettel-workspace-itest--await-log daemon "elisp.daemon.stop-failed" "error")
                (zettel-workspace-itest--await-log daemon "elisp.daemon.restart-abandoned" "error"))
            (zettel-workspace-itest--release-gate daemon "UpdateShutdownSchedule"))
          ;; Assert: nothing was built or started and the link is untouched.
          (should-not (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran"))
          (should-not (zettel-workspace-itest-daemon--ran-p boot-dir "start-ran"))
          (should (zettel-workspace-link-up-p)))))))

;; audit-3 #14
(ert-deftest zettel-workspace-itest-daemon-restart-with-no-link-is-just-the-ensure ()
  "With no link standing, a restart is nothing but the ensure.
fanout §11; daemon.el: \"nothing to stop\".  No `daemon.addr', no link ->
the restart never sends `UpdateShutdownSchedule' at all, and its whole
effect is cold start's own build-and-start-and-link sequence."
  ;; Arrange: no daemon.addr and no link.
  (zettel-workspace-itest--with-fake-daemon daemon
    (let ((binary (zettel-workspace-itest--ensure-binary))
          (state-dir (zettel-workspace-itest-daemon-state-dir daemon)))
      (zettel-workspace-itest--stop-daemon daemon t)
      (zettel-workspace-itest--with-cold-start
        (zettel-workspace-itest-daemon--with-stubs boot-dir
          (let* ((build (zettel-workspace-itest-daemon--write-script
                         (expand-file-name "build.sh" boot-dir)
                         (format "touch %sbuild-ran" boot-dir)))
                 (start (zettel-workspace-itest-daemon--write-script
                         (expand-file-name "start.sh" boot-dir)
                         (format "exec %s" (shell-quote-argument binary))))
                 (zettel-workspace-daemon-build-script build)
                 (zettel-workspace-daemon-command (list start))
                 (zettel-workspace-daemon-boot-timeout-seconds 10)
                 (zettel-workspace-link-reconnect-interval-seconds 0.05)
                 (zettel-workspace-link-reconnect-max-interval-seconds 0.2)
                 (zettel-workspace-link-up-functions nil)
                 (zettel-workspace-link-no-daemon-functions nil))
            (should-not (zettel-workspace-link-up-p))
            ;; Act.
            (zettel-workspace-frontend-daemon-restart)
            ;; Assert.
            (zettel-workspace-itest--await-log daemon "elisp.daemon.restart-nothing-to-stop" "info")
            (zettel-workspace-itest--wait-until
             (lambda () (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran"))
             nil "the ensure's build script to run")
            (should (zettel-workspace-itest-daemon--ran-p boot-dir "build-ran"))
            (zettel-workspace-itest--wait-until (lambda () (zettel-workspace-link-up-p))
                                          nil "the link to come up")
            (should (zettel-workspace-link-up-p))
            ;; Assert: `UpdateShutdownSchedule' was never sent to the new
            ;; daemon -- there was never anything standing to stop.
            (let* ((address (zettel-workspace-itest--read-addr-file state-dir))
                   (live (zettel-workspace-itest--make-daemon :address address)))
              (should (null (zettel-workspace-itest--calls live "UpdateShutdownSchedule"))))))))))

;; audit-3 #14
(ert-deftest zettel-workspace-itest-daemon-stop-with-no-link-is-skipped-not-signalled ()
  "`zettel-workspace-frontend-daemon-stop' with no link stands never signals.
daemon.el: with `zettel-workspace-link-primary' nil there is nothing to stop --
a WARNING and a message are the whole reaction, and the callback still
runs (with nil) so a caller is never left hanging on one that will not
come."
  ;; Arrange: a fake stands but nothing ever links to it.
  (zettel-workspace-itest--with-fake-daemon daemon
    (should (null (zettel-workspace-link-primary)))
    (let (messages (outcome :unset))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (if args (apply #'format fmt args) fmt) messages)
                   nil)))
        ;; Act.  A raw call, with no `condition-case': an unhandled signal
        ;; here would fail this test on its own, which is the whole proof
        ;; of "no signal".
        (zettel-workspace-frontend-daemon-stop (lambda (value) (setq outcome value)))
        ;; Assert: the callback ran with the explicit non-restart outcome.
        (should (eq (plist-get outcome :arm) :not-restarted))
        (should (equal (plist-get outcome :reason) "no daemon link is available")))
      (should (seq-some (lambda (m) (string-match-p "no daemon link to stop" m)) messages)))
    (should (zettel-workspace-itest--logged-p daemon "elisp.daemon.stop-skipped" "warn"))))

;; audit-3 #15
(ert-deftest zettel-workspace-itest-daemon-concurrent-ensure-is-single-flight ()
  "A second `zettel-workspace-daemon-ensure' while one is in flight is a no-op.
daemon.el `ensure-already-in-flight': a concurrent ensure is exactly how a
second daemon gets spawned beside a live one, so the daemon command must
run exactly once and only one `WatchDaemon' subscriber ever stands."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (let ((binary (zettel-workspace-itest--ensure-binary))
          (state-dir (zettel-workspace-itest-daemon-state-dir daemon)))
      (zettel-workspace-itest--stop-daemon daemon t)
      (zettel-workspace-itest--with-cold-start
        (zettel-workspace-itest-daemon--with-stubs boot-dir
          (let* ((build (zettel-workspace-itest-daemon--write-script
                         (expand-file-name "build.sh" boot-dir) "exit 0"))
                 (counter (expand-file-name "start-count" boot-dir))
                 (start (zettel-workspace-itest-daemon--write-script
                         (expand-file-name "start.sh" boot-dir)
                         (format "echo run >> %s\nexec %s"
                                 counter (shell-quote-argument binary))))
                 (zettel-workspace-daemon-build-script build)
                 (zettel-workspace-daemon-command (list start))
                 (zettel-workspace-daemon-boot-timeout-seconds 10)
                 (zettel-workspace-link-reconnect-interval-seconds 0.05)
                 (zettel-workspace-link-reconnect-max-interval-seconds 0.2)
                 (zettel-workspace-link-up-functions nil)
                 (zettel-workspace-link-no-daemon-functions nil))
            ;; Act: two back-to-back ensures, before the first has settled.
            (zettel-workspace-daemon-ensure)
            (zettel-workspace-daemon-ensure)
            ;; Assert: the second was refused as already in flight.
            (zettel-workspace-itest--await-log daemon "elisp.daemon.ensure-already-in-flight" "info")
            ;; Assert: the daemon command ran exactly once, and exactly one
            ;; `WatchDaemon' subscriber stands on the one daemon that came up.
            (zettel-workspace-itest--wait-until (lambda () (zettel-workspace-link-up-p))
                                          nil "the link to come up")
            (should (= 1 (zettel-workspace-itest-daemon--line-count counter)))
            (let* ((address (zettel-workspace-itest--read-addr-file state-dir))
                   (live (zettel-workspace-itest--make-daemon :address address)))
              (zettel-workspace-itest--await-subscriber live "daemon")
              (should (= 1 (length (zettel-workspace-itest--subscribers live "daemon")))))))))))

;; audit-3 #16
(ert-deftest zettel-workspace-itest-daemon-unhealthy-faults-all-kinds-reach-the-health-buffer ()
  "Every `DaemonFault' KIND, not just `wsmReadOnly', reaches the health buffer.
endpoint_daemon_health.proto declares seven typed kinds; whichever one a
daemon carries, adoption still happens (unhealthy is an answer) and the
fault's dynamic detail still renders -- the kind classifies the fault, it
does not gate whether the user gets to see it."
  (dolist (case
           (list (cons "adoption-window-expired"
                       '(adoptionWindowExpired
                         . ((workspace . ((id . "ws-1") (dir . "/tmp/ws-1"))))))
                 (cons "log-sink-poisoned"
                       '(logSinkPoisoned . ((sink . "emacs.jsonl"))))
                 (cons "successor-spawn-failed"
                       '(successorSpawnFailed . ((detail . "spawn refused: address in use"))))
                 (cons "prompts-dir-missing"
                       '(promptsDirMissing . ((path . "/does/not/exist/prompts"))))
                 (cons "wsm-read-only" '(wsmReadOnly . ()))
                 (cons "deploy-failed"
                       '(deployFailed
                         . ((build . ((step . "webapp") (detail . "tsc: 1 error") (log . "/l"))))))))
    (let* ((label (car case))
           (kind-cell (cdr case))
           (detail (format "audit-3-16 fault detail for %s" label))
           (fault (list (cons 'detail detail) kind-cell))
           (response `((success . ((unhealthy . ((faults . [,fault]))))))))
      ;; Arrange: a fresh fake and cold start per kind.
      (zettel-workspace-itest--with-fake-daemon daemon
        (zettel-workspace-itest--script daemon "DaemonHealth" response)
        (zettel-workspace-itest--with-cold-start
          (let ((zettel-workspace-link-up-functions nil)
                (zettel-workspace-link-no-daemon-functions nil))
            ;; Act.
            (zettel-workspace-daemon-ensure)
            (zettel-workspace-itest--await-call daemon "DaemonHealth")
            ;; Assert: adopted regardless of kind.
            (zettel-workspace-itest--wait-until
             (lambda () (zettel-workspace-link-up-p))
             nil (format "the link to come up for %s" label))
            (should (zettel-workspace-link-up-p))
            ;; Assert: this kind's own detail rendered.
            (zettel-workspace-itest--wait-until
             (lambda () (get-buffer "*zettel-workspace-health*"))
             nil (format "the health buffer for %s" label))
            (with-current-buffer "*zettel-workspace-health*"
              (should (string-match-p (regexp-quote detail) (buffer-string))))))))))

;; audit-3 #17
(ert-deftest zettel-workspace-itest-daemon-own-adoption-is-logged-at-info ()
  "The positive of `elisp.daemon.own-adopted': logged at INFO when THIS
Emacs spawned the daemon it adopts.  Ledger: \"logs own-/foreign-adopted\";
`zettel-workspace-itest-daemon-links-up-once-the-addr-appears' only pins the
negative (never `foreign-adopted'), leaving the positive claim unpinned."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (let ((binary (zettel-workspace-itest--ensure-binary)))
      (zettel-workspace-itest--stop-daemon daemon t)
      (zettel-workspace-itest--with-cold-start
        (zettel-workspace-itest-daemon--with-stubs boot-dir
          (let* ((build (zettel-workspace-itest-daemon--write-script
                         (expand-file-name "build.sh" boot-dir) "exit 0"))
                 (start (zettel-workspace-itest-daemon--write-script
                         (expand-file-name "start.sh" boot-dir)
                         (format "exec %s" (shell-quote-argument binary))))
                 (zettel-workspace-daemon-build-script build)
                 (zettel-workspace-daemon-command (list start))
                 (zettel-workspace-daemon-boot-timeout-seconds 10)
                 (zettel-workspace-link-reconnect-interval-seconds 0.05)
                 (zettel-workspace-link-reconnect-max-interval-seconds 0.2)
                 (zettel-workspace-link-up-functions nil)
                 (zettel-workspace-link-no-daemon-functions nil))
            ;; Act.
            (zettel-workspace-daemon-ensure)
            ;; Assert.
            (zettel-workspace-itest--wait-until (lambda () (zettel-workspace-link-up-p))
                                          nil "the link to come up")
            (zettel-workspace-itest--await-log daemon "elisp.daemon.own-adopted" "info")
            (should (zettel-workspace-itest--logged-p daemon "elisp.daemon.own-adopted" "info"))))))))

(provide 'test-integration-daemon)

;;; test-integration-daemon.el ends here
