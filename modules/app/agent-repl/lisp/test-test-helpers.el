;;; test-test-helpers.el --- ERT tests for test-helpers.el's batch-only contract -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the interactive-session safety gates in test-helpers.el.
;;
;; test-helpers.el is batch-only scaffolding; loaded into a live
;; interactive Emacs it must be an inert, loudly-announced no-op.  Each
;; test here simulates an interactive session by let-binding
;; `noninteractive' to nil and re-loading test-helpers.el (or invoking
;; the guard machinery directly), then asserts that exactly one
;; dangerous side effect stayed un-fired.
;;
;; The re-load is cheap in the interactive-simulated case because the
;; module reload (the expensive part) is itself one of the gated side
;; effects.
;;
;; Run with:
;;   emacs -batch -Q -l ert -l test-test-helpers.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(defconst agent-repl-test-helpers--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing test-helpers.el, for re-load tests.")

(defun agent-repl-test-helpers--reload ()
  "Re-load test-helpers.el under the ambient dynamic environment."
  (load (expand-file-name "test-helpers.el" agent-repl-test-helpers--dir)
        nil t))

(defmacro agent-repl-test-helpers--with-interactive-reload (&rest body)
  "Re-load test-helpers.el with `noninteractive' bound to nil, then run BODY.
Silences the interactive-load `display-warning' so batch output stays
clean; BODY runs after the load with the same bindings still active."
  (declare (indent 0))
  `(let ((noninteractive nil))
     (cl-letf (((symbol-function 'display-warning) (lambda (&rest _args) nil)))
       (agent-repl-test-helpers--reload))
     ,@body))

;;;; ---- Interactive load is inert ----

(ert-deftest agent-repl-test-helpers-merged-answer-without-omitted-is-the-last ()
  "A merged answer with nothing after its rows is the last extent, rows wrapped."
  (should (equal (agent-repl-test--merged-answer 7 '((:id "a")))
                 '(:arm :success
                   :value (:revision (:revision 7)
                           :extent (:arm :last :value (:rows (:rows ((:row (:id "a")))))))))))

(ert-deftest agent-repl-test-helpers-merged-answer-with-omitted-is-more ()
  "A merged answer with rows after it is the more extent, naming how many."
  (should (equal (agent-repl-test--merged-answer 7 '((:id "a")) 4)
                 '(:arm :success
                   :value (:revision (:revision 7)
                           :extent (:arm :more :value (:rows (:rows ((:row (:id "a")))) :omitted 4)))))))

(ert-deftest agent-repl-test-helpers-merged-answers-are-built-by-the-one-helper ()
  "No test file builds a ListMergedWorkspaces success by hand beside the helper."
  (let ((dir agent-repl-test-helpers--dir) (hand-built nil))
    (dolist (file (directory-files dir t "\\`test-.*\\.el\\'"))
      (unless (member (file-name-nondirectory file) '("test-helpers.el" "test-test-helpers.el"))
        (with-temp-buffer
          (insert-file-contents file)
          (when (re-search-forward ":extent (if\\|:extent (list :arm :\\(?:last\\|more\\)" nil t)
            (push (file-name-nondirectory file) hand-built)))))
    (should (equal hand-built nil))))

(ert-deftest agent-repl-test-helpers-interactive-load-skips-guard-install ()
  "Interactive load must not fset boundary wrappers to guards."
  ;; Arrange: plant a marker impl on one registered wrapper.
  (let* ((sym 'agent-repl--frontend-artifact-exists-p)
         (marker (lambda (&rest _args) 'marker-result))
         (saved (symbol-function sym)))
    (unwind-protect
        (progn
          (fset sym marker)
          ;; Act: interactive re-load with install state cleared.
          (let ((agent-repl-test--external-guards-installed nil)
                (agent-repl-test--external-original-functions nil))
            (agent-repl-test-helpers--with-interactive-reload))
          ;; Assert: the marker survived — no guard was installed.
          (should (eq (symbol-function sym) marker)))
      (fset sym saved))))

(ert-deftest agent-repl-test-helpers-interactive-load-preserves-log-to-file ()
  "Interactive load must not disable `agent-repl-log-to-file'."
  ;; Arrange / Act
  (let ((agent-repl-log-to-file t))
    (agent-repl-test-helpers--with-interactive-reload
      ;; Assert
      (should agent-repl-log-to-file))))

(ert-deftest agent-repl-test-helpers-interactive-load-preserves-state-dir-env ()
  "Interactive load must not redirect AGENT_REPL_STATE_DIR."
  ;; Arrange: a sentinel value in a let-bound copy of the environment.
  (let ((process-environment
         (cons "AGENT_REPL_STATE_DIR=/sentinel-state-dir" process-environment)))
    ;; Act
    (agent-repl-test-helpers--with-interactive-reload
      ;; Assert
      (should (equal (getenv "AGENT_REPL_STATE_DIR") "/sentinel-state-dir")))))

(ert-deftest agent-repl-test-helpers-interactive-load-preserves-log-level-env ()
  "Interactive load must not override AGENT_REPL_LOG_LEVEL."
  ;; Arrange: a sentinel value in a let-bound copy of the environment.
  (let ((process-environment
         (cons "AGENT_REPL_LOG_LEVEL=warn" process-environment)))
    ;; Act
    (agent-repl-test-helpers--with-interactive-reload
      ;; Assert
      (should (equal (getenv "AGENT_REPL_LOG_LEVEL") "warn")))))

(ert-deftest agent-repl-test-helpers-batch-log-level-enables-debug-files ()
  "Batch module reloads must retain the harness's debug file threshold."
  ;; Arrange / Act: loading test-helpers.el established the batch environment.
  ;; Assert
  (should (equal (getenv "AGENT_REPL_LOG_LEVEL") "debug"))
  (should (eq (agent-repl--log-level-from-environment) 'debug)))

(ert-deftest agent-repl-test-helpers-batch-log-level-clock-holds-the-arm-instant ()
  "The batch window is read at the instant it was armed, however long the process runs."
  ;; Arrange: the harness armed the window to end 300s after its instant.
  (let ((until (string-to-number (getenv "AGENT_REPL_LOG_LEVEL_UNTIL"))))
    ;; Act / Assert
    (should (= (funcall agent-repl--log-level-clock) (- until 300)))))

(ert-deftest agent-repl-test-helpers-batch-global-log-is-process-isolated ()
  "Each batch process writes load-time records inside its PID-scoped state dir."
  (let ((state-dir (file-name-as-directory (getenv "AGENT_REPL_STATE_DIR"))))
    (should (string-prefix-p state-dir
                             (expand-file-name agent-repl-log-file-name)))
    (should (string-match-p (format "agent-repl-test-state-%d" (emacs-pid))
                            agent-repl-log-file-name))))

(ert-deftest agent-repl-test-helpers-interactive-load-adds-no-merge-advice ()
  "Interactive load must not advise `agent-repl--workspace-merge-async'."
  ;; Arrange: record every advice-add fired during the load.
  (let ((calls nil))
    (cl-letf (((symbol-function 'advice-add)
               (lambda (&rest args) (push args calls))))
      ;; Act
      (agent-repl-test-helpers--with-interactive-reload))
    ;; Assert
    (should-not (assq 'agent-repl--workspace-merge-async calls))))

(ert-deftest agent-repl-test-helpers-interactive-load-adds-no-defer-advice ()
  "Interactive load must not advise `agent-repl--defer-to-main-thread'."
  ;; Arrange
  (let ((calls nil))
    (cl-letf (((symbol-function 'advice-add)
               (lambda (&rest args) (push args calls))))
      ;; Act
      (agent-repl-test-helpers--with-interactive-reload))
    ;; Assert
    (should-not (assq 'agent-repl--defer-to-main-thread calls))))

(ert-deftest agent-repl-test-helpers-interactive-load-skips-module-reload ()
  "Interactive load must not re-load the production module (config.el)."
  ;; Arrange: any module file logging during the load proves a reload.
  (let ((log-calls nil))
    (cl-letf (((symbol-function 'agent-repl--emit-log)
               (lambda (&rest args) (push args log-calls))))
      ;; Act
      (agent-repl-test-helpers--with-interactive-reload))
    ;; Assert
    (should (null log-calls))))

;;;; ---- Background-priority gate ----

(ert-deftest agent-repl-test-helpers-background-gate-refuses-unset-marker ()
  "A batch run with no background-priority marker is refused."
  ;; Arrange / Act / Assert
  (should-error (agent-repl-test--require-background-priority nil t)))

(ert-deftest agent-repl-test-helpers-background-gate-refuses-empty-marker ()
  "A batch run whose marker is the empty string is refused."
  ;; Arrange / Act / Assert
  (should-error (agent-repl-test--require-background-priority "" t)))

(ert-deftest agent-repl-test-helpers-background-gate-names-the-helper ()
  "The refusal tells the reader how to run the suite: through bin/background.sh."
  ;; Arrange / Act
  (let ((err (should-error (agent-repl-test--require-background-priority nil t))))
    ;; Assert
    (should (string-match-p "bin/background\\.sh" (error-message-string err)))))

(ert-deftest agent-repl-test-helpers-background-gate-admits-marked-batch-run ()
  "A batch run carrying the marker bin/background.sh exports is admitted."
  ;; Arrange / Act / Assert
  (should-not (agent-repl-test--require-background-priority "nice-19" t)))

(ert-deftest agent-repl-test-helpers-background-gate-ignores-interactive-load ()
  "An interactive load is already inert, so it is never refused."
  ;; Arrange / Act / Assert
  (should-not (agent-repl-test--require-background-priority nil nil)))

(ert-deftest agent-repl-test-helpers-background-gate-ran-for-this-run ()
  "This very batch run reached its tests only because it carried the marker."
  ;; Arrange / Act
  (let ((marker (getenv "AGENT_REPL_BACKGROUND_PRIORITY")))
    ;; Assert
    (should (and marker (not (string-empty-p marker))))))

(ert-deftest agent-repl-test-helpers-interactive-load-warns ()
  "Interactive load must announce itself via `display-warning'."
  ;; Arrange
  (let ((warnings nil)
        (noninteractive nil))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (type message &rest _) (push (cons type message) warnings))))
      ;; Act
      (agent-repl-test-helpers--reload))
    ;; Assert
    (should (assq 'agent-repl-test warnings))))

(ert-deftest agent-repl-test-helpers-interactive-load-skips-aaa-registration ()
  "Interactive load must not register the AAA sanity ert-deftest."
  ;; Arrange
  (let ((agent-repl-test--AAA-test-registered nil))
    ;; Act
    (agent-repl-test-helpers--with-interactive-reload
      ;; Assert: the registration flag was never flipped.
      (should-not agent-repl-test--AAA-test-registered))))

;;;; ---- Guard machinery behavior per session type ----

(ert-deftest agent-repl-test-helpers-install-guards-refuses-interactive ()
  "`agent-repl-test--install-external-guards' must refuse outside batch."
  ;; Arrange
  (let ((noninteractive nil)
        (agent-repl-test--external-guards-installed nil)
        (agent-repl-test--external-original-functions nil))
    ;; Act / Assert
    (should-error (agent-repl-test--install-external-guards))))

(ert-deftest agent-repl-test-helpers-guard-errors-in-batch ()
  "A guarded wrapper invoked unmocked in batch must signal, as always."
  ;; Arrange: ambient batch session; wrapper carries the installed guard.
  ;; Act / Assert
  (let ((err (should-error
              (agent-repl--frontend-artifact-exists-p "list"))))
    (should (string-match-p "EXTERNAL BOUNDARY UNMOCKED"
                            (error-message-string err)))))

(ert-deftest agent-repl-test-helpers-guard-interactive-passthrough ()
  "A leaked guard invoked interactively must delegate to the original."
  ;; Arrange: fake captured original for one wrapper.
  (let* ((fake (lambda (&rest args) (cons 'fake-result args)))
         (noninteractive nil)
         (agent-repl-test--external-original-functions
          (list (cons 'agent-repl--frontend-artifact-exists-p fake))))
    (cl-letf (((symbol-function 'display-warning) (lambda (&rest _args) nil)))
      ;; Act / Assert
      (should (equal (agent-repl--frontend-artifact-exists-p "list")
                     '(fake-result "list"))))))

(ert-deftest agent-repl-test-helpers-guard-interactive-passthrough-warns ()
  "The interactive passthrough must warn so the leak is visible."
  ;; Arrange
  (let* ((warnings nil)
         (noninteractive nil)
         (agent-repl-test--external-original-functions
          (list (cons 'agent-repl--frontend-artifact-exists-p
                      (lambda (&rest _args) nil)))))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (type message &rest _) (push (cons type message) warnings))))
      ;; Act
      (agent-repl--frontend-artifact-exists-p "list"))
    ;; Assert
    (let ((warning (assq 'agent-repl-test warnings)))
      (should warning)
      (should (string-match-p "agent-repl--frontend-artifact-exists-p" (cdr warning))))))

(ert-deftest agent-repl-test-helpers-guard-interactive-missing-original-errors ()
  "A leaked guard with no captured original must still signal, not return nil."
  ;; Arrange
  (let ((noninteractive nil)
        (agent-repl-test--external-original-functions nil))
    ;; Act / Assert
    (should-error (agent-repl--frontend-artifact-exists-p "list"))))

(ert-deftest agent-repl-test-helpers-reinstall-rearms-a-redefined-wrapper ()
  "Re-installing the guards re-arms a wrapper a production re-load re-`defun'-ed."
  ;; Arrange: simulate a production re-load putting the real impl back.
  (let ((guard (symbol-function 'agent-repl--frontend-artifact-exists-p)))
    (unwind-protect
        (progn
          (fset 'agent-repl--frontend-artifact-exists-p (lambda (&rest _args) 'real-impl))
          ;; Act
          (agent-repl-test--reinstall-external-guards)
          ;; Assert: the guard is back, so the boundary errors instead of running.
          (should-error (agent-repl--frontend-artifact-exists-p "list")))
      (fset 'agent-repl--frontend-artifact-exists-p guard))))

(ert-deftest agent-repl-test-helpers-reinstall-keeps-captured-original-real ()
  "Re-installing leaves the captured original as the REAL impl, not a guard."
  ;; Arrange
  (let ((guard (symbol-function 'agent-repl--frontend-artifact-exists-p))
        (before (cdr (assq 'agent-repl--frontend-artifact-exists-p
                           agent-repl-test--external-original-functions))))
    (unwind-protect
        (progn
          ;; Act
          (agent-repl-test--reinstall-external-guards)
          ;; Assert
          (should (eq before
                      (cdr (assq 'agent-repl--frontend-artifact-exists-p
                                 agent-repl-test--external-original-functions)))))
      (fset 'agent-repl--frontend-artifact-exists-p guard))))

;;;; ---- Generated protocol vocabulary readers ----

(ert-deftest agent-repl-test-helpers-generated-go-text-signals-when-absent ()
  "A missing generated binding signals: silently reading nothing would make
every vocabulary assertion built on it pass vacuously."
  ;; Act / Assert
  (should-error (agent-repl-test--generated-go-text "frontend/v1/nope.pb.go")))

(ert-deftest agent-repl-test-helpers-generated-oneof-arms-reads-a-json-name ()
  "The reader recovers a multi-word arm's lowerCamelCase protojson name."
  ;; Act
  (let ((arms (agent-repl-test--generated-oneof-arms
               "frontend/v1/sidebar.pb.go" "RosterRow")))
    ;; Assert
    (should (member "idleAsync" arms))))

(ert-deftest agent-repl-test-helpers-generated-oneof-arms-reads-a-bare-name ()
  "A single-word arm has no `json=' half, so its `name=' half must be read."
  ;; Act
  (let ((arms (agent-repl-test--generated-oneof-arms
               "frontend/v1/sidebar.pb.go" "RosterRow")))
    ;; Assert
    (should (member "submitting" arms))))

(ert-deftest agent-repl-test-helpers-generated-oneof-arms-are-message-scoped ()
  "Arms are read per message: a sibling message's arm is not reported here."
  ;; Act
  (let ((arms (agent-repl-test--generated-oneof-arms
               "frontend/v1/sidebar.pb.go" "RosterRowWhen")))
    ;; Assert
    (should (member "turnRunning" arms))
    (should-not (member "idleAsync" arms))))

(ert-deftest agent-repl-test-helpers-generated-message-fields-reads-every-field ()
  "The field reader returns tagged fields, optional ones included, and oneof arms."
  ;; Act
  (let ((fields (agent-repl-test--generated-message-fields
                 "agentrepl/v1/persistent_wifi.pb.go" "PersistentWifiState")))
    ;; Assert
    (should (equal (sort fields #'string<)
                   '("acHold" "joined" "lidClosed" "lidOpen" "lidUnwatched" "noLid"
                     "notJoined" "off" "on" "onHotspot" "quiet" "serviceUnreachable")))))

(ert-deftest agent-repl-test-helpers-generated-message-fields-are-message-scoped ()
  "Fields are read per message: a sibling message's field is not reported here."
  ;; Act
  (let ((fields (agent-repl-test--generated-message-fields
                 "agentrepl/v1/persistent_wifi.pb.go" "PersistentWifiQuiet")))
    ;; Assert
    (should (member "frozenApps" fields))
    (should-not (member "acHold" fields))))

(ert-deftest agent-repl-test-helpers-generated-message-fields-signals-an-absent-message ()
  "A message the binding does not hold signals rather than answering no fields."
  ;; Act / Assert
  (should-error (agent-repl-test--generated-message-fields
                 "agentrepl/v1/persistent_wifi.pb.go" "PersistentWifiNope")))

(ert-deftest agent-repl-test-helpers-generated-enum-names-reads-a-value-name ()
  "The enum reader recovers a prefixed value name from the generated bindings."
  ;; Act
  ;; PromptOrigin moved into conversation/v1 so replay resolvers can read
  ;; it; the shim/v1 copy is gone, and this fixture names where it lives.
  (let ((names (agent-repl-test--generated-enum-names
                "conversation/v1/prompt_origin.pb.go" "PROMPT_ORIGIN_")))
    ;; Assert
    (should (member "PROMPT_ORIGIN_USER_SENT" names))))

;;;; ---- the quit-deferral test helpers -----------------------------------

(ert-deftest agent-repl-test-helpers-quit-deferred-p-reports-an-armed-quit ()
  "A quit requested inside the body is reported as still armed."
  ;; Act / Assert
  (should (agent-repl-test--quit-deferred-p
            (setq quit-flag t))))

(ert-deftest agent-repl-test-helpers-quit-deferred-p-reports-no-quit ()
  "A body that never requests a quit is reported as having deferred none."
  ;; Act / Assert
  (should-not (agent-repl-test--quit-deferred-p
                (ignore))))

(ert-deftest agent-repl-test-helpers-quit-deferred-p-runs-body-under-inhibit-quit ()
  "The body runs with quitting inhibited, which is what defers the quit."
  ;; Arrange
  (let (observed)
    ;; Act
    (agent-repl-test--quit-deferred-p (setq observed inhibit-quit))
    ;; Assert
    (should observed)))

(ert-deftest agent-repl-test-helpers-quit-deferred-p-disarms-before-returning ()
  "The captured quit is cleared, so it cannot land on the caller."
  ;; Act
  (agent-repl-test--quit-deferred-p (setq quit-flag t))
  ;; Assert -- reaching here at all means no quit was taken on the way out.
  (should-not quit-flag))

(ert-deftest agent-repl-test-helpers-quit-deferred-p-disarms-past-a-signal ()
  "A body that signals still leaves no armed quit behind for the next test."
  ;; Act
  (ignore-errors
    (agent-repl-test--quit-deferred-p
      (setq quit-flag t)
      (error "boom")))
  ;; Assert
  (should-not quit-flag))

(ert-deftest agent-repl-test-helpers-with-pending-quit-arms-before-the-body ()
  "The body observes the quit as already requested when it starts."
  ;; Arrange
  (let (observed)
    ;; Act
    (agent-repl-test--with-pending-quit (setq observed quit-flag))
    ;; Assert
    (should observed)))

(ert-deftest agent-repl-test-helpers-with-pending-quit-returns-the-body-value ()
  "The body's value is handed back, so the Act can be asserted on directly."
  ;; Act / Assert
  (should (equal (agent-repl-test--with-pending-quit 'settled) 'settled)))

(ert-deftest agent-repl-test-helpers-with-pending-quit-disarms-past-a-signal ()
  "A signalling body leaves no armed quit behind for the next test."
  ;; Act
  (ignore-errors
    (agent-repl-test--with-pending-quit (error "boom")))
  ;; Assert
  (should-not quit-flag))

;;;; ---- the popup-recording test helper --------------------------------

(ert-deftest agent-repl-test-helpers-recording-popups-records-each-buffer ()
  "Every buffer handed to the popup inside the macro is recorded, newest first."
  ;; Arrange
  (with-temp-buffer
    (let ((first (current-buffer)))
      (with-temp-buffer
        (let ((second (current-buffer)))
          ;; Act
          (agent-repl-test--recording-popups
            (agent-repl-popup-show first)
            (agent-repl-popup-show second)
            ;; Assert
            (should (equal agent-repl-test--popups-shown (list second first)))))))))

(ert-deftest agent-repl-test-helpers-recording-popups-answers-a-window ()
  "The recorded popup answers the selected window, as a working popup does."
  (with-temp-buffer
    (agent-repl-test--recording-popups
      (should (eq (agent-repl-popup-show (current-buffer)) (selected-window))))))

(ert-deftest agent-repl-test-helpers-recording-popups-shows-the-buffer ()
  "The window the recorded popup answers shows the buffer it was handed."
  (let ((buffer (generate-new-buffer " *popup-shown*"))
        (before (window-buffer (selected-window))))
    (unwind-protect
        (agent-repl-test--recording-popups
          (should (eq (window-buffer (agent-repl-popup-show buffer)) buffer)))
      (set-window-buffer (selected-window) before)
      (kill-buffer buffer))))

(ert-deftest agent-repl-test-helpers-recording-popups-starts-empty ()
  "Each use starts with nothing recorded, whatever an earlier use saw."
  (with-temp-buffer
    (agent-repl-test--recording-popups (agent-repl-popup-show (current-buffer))))
  (agent-repl-test--recording-popups
    (should (null agent-repl-test--popups-shown))))

;;;; ---- The batch temp root ----

(ert-deftest agent-repl-test-helpers-batch-temp-files-land-in-the-private-root ()
  "In batch, `temporary-file-directory' is this process's private root."
  (should (equal temporary-file-directory
                 (file-name-as-directory agent-repl-test--temp-root))))

(ert-deftest agent-repl-test-helpers-batch-subprocesses-inherit-the-private-root ()
  "In batch, TMPDIR names the same private root, for every child process."
  (should (equal (getenv "TMPDIR") temporary-file-directory)))

(ert-deftest agent-repl-test-helpers-batch-temp-root-is-removed-with-its-contents ()
  "The exit hook removes the root and whatever a test left in it."
  ;; Arrange
  (let* ((root (make-temp-file "temp-root-test-" t))
         (agent-repl-test--temp-root root))
    (make-directory (expand-file-name "left/behind" root) t)
    ;; Act
    (agent-repl-test--delete-temp-root)
    ;; Assert
    (should-not (file-exists-p root))))

(ert-deftest agent-repl-test-helpers-batch-temp-root-removal-failure-is-printed ()
  "A root that cannot be removed is reported on stderr, not swallowed."
  ;; Arrange
  (let* ((root (make-temp-file "temp-root-test-" t))
         (agent-repl-test--temp-root root)
         (printed ""))
    (unwind-protect
        (cl-letf (((symbol-function 'delete-directory)
                   (lambda (&rest _) (signal 'file-error (list "Removing directory" "Permission denied" root))))
                  ((symbol-function 'princ)
                   (lambda (object &optional _stream) (setq printed (concat printed object)))))
          ;; Act
          (agent-repl-test--delete-temp-root))
      (delete-directory root t))
    ;; Assert
    (should (string-match-p "ERROR: could not remove the batch temp root" printed))))

(ert-deftest agent-repl-test-helpers-batch-temp-root-removal-is-hooked-on-exit ()
  "The removal runs when Emacs exits."
  (should (memq #'agent-repl-test--delete-temp-root kill-emacs-hook)))

(ert-deftest agent-repl-test-helpers-batch-temp-root-survives-a-reload ()
  "Re-loading test-helpers.el keeps the one root rather than nesting another."
  ;; Arrange
  (let ((before temporary-file-directory))
    ;; Act
    (load (expand-file-name "test-helpers.el" agent-repl-test-helpers--dir) nil t)
    ;; Assert
    (should (equal temporary-file-directory before))))

;;;; ---- Reaping a subprocess with its children ----

(defun agent-repl-test-helpers--spawn-parent-of-sleep ()
  "Spawn a shell that backgrounds a `sleep' child; return (PROCESS . CHILD-PID)."
  (let* ((buffer (generate-new-buffer " *reap-test*"))
         (process (make-process :name "agent-repl-reap-test" :buffer buffer
                                :command (list "/bin/sh" "-c" "sleep 30 & echo $!; wait")
                                :connection-type 'pipe :noquery t)))
    ;; The child's pid is the shell's output, the event this waits on: it
    ;; ends at the shell's death and at a bound rather than looping forever.
    (let ((deadline (+ (float-time) 5)))
      (while (not (with-current-buffer buffer
                    (string-match-p "[0-9]+\n" (buffer-string))))
        (unless (process-live-p process)
          (error "The shell exited before it printed its child's pid"))
        (when (> (float-time) deadline)
          (error "The shell printed no child pid within 5s"))
        (accept-process-output process 0.05)))
    (cons process (string-to-number (with-current-buffer buffer (buffer-string))))))

(defun agent-repl-test-helpers--pid-gone-p (pid)
  "Return non-nil once PID is no longer a running process.
A zombie awaiting its reaper counts as gone: it holds no fds."
  (let ((attributes (process-attributes pid)))
    (or (null attributes) (equal (alist-get 'state attributes) "Z"))))

(ert-deftest agent-repl-test-helpers-reap-process-kills-the-child-too ()
  "Reaping a live shell takes its backgrounded child with it."
  ;; Arrange
  (let* ((spawned (agent-repl-test-helpers--spawn-parent-of-sleep))
         (process (car spawned))
         (child (cdr spawned))
         (deadline (+ (float-time) 2)))
    (unwind-protect
        (progn
          ;; Act
          (agent-repl-test--reap-process process)
          (while (and (not (agent-repl-test-helpers--pid-gone-p child))
                      (< (float-time) deadline))
            (accept-process-output nil 0.01))
          ;; Assert
          (should-not (process-live-p process))
          (should (agent-repl-test-helpers--pid-gone-p child)))
      (signal-process child 'SIGKILL)
      (kill-buffer (process-buffer process)))))

(ert-deftest agent-repl-test-helpers-reap-process-deletes-a-dead-process ()
  "A process that already exited is deleted without a signal."
  ;; Arrange
  (let ((process (make-process :name "agent-repl-reap-dead" :command '("/usr/bin/true")
                               :connection-type 'pipe :noquery t))
        (signalled nil))
    (while (process-live-p process) (accept-process-output process 0.05))
    (cl-letf (((symbol-function 'signal-process)
               (lambda (&rest args) (push args signalled) 0)))
      ;; Act
      (agent-repl-test--reap-process process))
    ;; Assert
    (should-not signalled)
    (should-not (memq process (process-list)))))

(ert-deftest agent-repl-test-helpers-reap-process-ignores-nil ()
  "No process at all is a no-op."
  ;; Act / Assert
  (should-not (agent-repl-test--reap-process nil)))

(ert-deftest agent-repl-test-helpers-with-temp-dir-binds-a-fresh-directory-name ()
  "The variable names an existing, empty directory, as a directory name."
  (agent-repl-test--with-temp-dir dir "agent-repl-temp-dir-test-"
    ;; Assert
    (should (file-directory-p dir))
    (should (directory-name-p dir))
    (should (string-prefix-p "agent-repl-temp-dir-test-"
                             (file-name-nondirectory (directory-file-name dir))))
    (should-not (directory-files dir nil directory-files-no-dot-files-regexp))))

(ert-deftest agent-repl-test-helpers-with-temp-dir-deletes-it-with-its-contents ()
  "The directory and everything written into it are gone after the body."
  (let (seen)
    ;; Act
    (agent-repl-test--with-temp-dir dir "agent-repl-temp-dir-test-"
      (setq seen dir)
      (make-directory (expand-file-name "a/b" dir) t)
      (with-temp-file (expand-file-name "a/b/f.txt" dir) (insert "x")))
    ;; Assert
    (should-not (file-exists-p seen))))

(ert-deftest agent-repl-test-helpers-with-temp-dir-deletes-it-when-the-body-signals ()
  "A body that signals still leaves no directory behind."
  (let (seen)
    ;; Act
    (should-error
     (agent-repl-test--with-temp-dir dir "agent-repl-temp-dir-test-"
       (setq seen dir)
       (error "Boom")))
    ;; Assert
    (should-not (file-exists-p seen))))

;;;; ---- Source scans ----

(ert-deftest agent-repl-test-helpers-module-sources-leaves-out-every-suite ()
  "`agent-repl-test--module-sources' lists module sources and no `test-*.el'."
  ;; Act
  (let ((names (mapcar #'file-name-nondirectory (agent-repl-test--module-sources))))
    ;; Assert
    (should (member "bytecode.el" names))
    (should-not (cl-some (lambda (n) (string-prefix-p "test-" n)) names))))

(ert-deftest agent-repl-test-helpers-file-forms-reads-every-top-level-form ()
  "`agent-repl-test--file-forms' answers each form as data, comments skipped."
  (agent-repl-test--with-temp-dir dir "agent-repl-file-forms-"
    ;; Arrange
    (let ((file (expand-file-name "probe.el" dir)))
      (with-temp-file file
        (insert ";; a comment (not-a-form)
(defun probe ()
  \"Doc.\" 1)
(defvar probe-v 2)
"))
      ;; Act
      (let ((forms (agent-repl-test--file-forms file)))
        ;; Assert
        (should (equal forms '((defun probe () "Doc." 1) (defvar probe-v 2))))))))

(ert-deftest agent-repl-test-helpers-file-forms-answers-nil-for-an-empty-file ()
  "A file with no forms reads as no forms rather than signaling."
  (agent-repl-test--with-temp-dir dir "agent-repl-file-forms-"
    ;; Arrange
    (let ((file (expand-file-name "empty.el" dir)))
      (with-temp-file file (insert ";; nothing\n"))
      ;; Act / Assert
      (should (equal (agent-repl-test--file-forms file) nil)))))

;;;; ---- agent-repl-test--said ------------------------------------------

(ert-deftest agent-repl-test-helpers-said-drops-an-echoed-record ()
  "A record the logger built is the log's echo, not something the user was told."
  ;; Arrange
  (let ((record (agent-repl--build-log-text nil "elisp.verbs.send op=restart")))
    ;; Act / Assert
    (should-not (agent-repl-test--said (list record)))))

(ert-deftest agent-repl-test-helpers-said-drops-an-echoed-warning ()
  "A warning's level follows the prefix, so its echo is dropped too."
  ;; Arrange
  (let ((record (agent-repl--build-log-text nil "WARNING: elisp.verbs.refused")))
    ;; Act / Assert
    (should-not (agent-repl-test--said (list record)))))

(ert-deftest agent-repl-test-helpers-said-keeps-what-the-user-was-told ()
  "A message the user reads is kept, even one naming agent-repl."
  ;; Act / Assert
  (should (equal (agent-repl-test--said '("agent-repl: remote control on for ws-one"
                                          "[agent-repl] ws-one is already tab 2"))
                 '("agent-repl: remote control on for ws-one"
                   "[agent-repl] ws-one is already tab 2"))))

(ert-deftest agent-repl-test-helpers-said-keeps-the-order ()
  "What the user was told keeps the order it was recorded in."
  ;; Arrange
  (let ((record (agent-repl--build-log-text nil "elisp.verbs.send")))
    ;; Act / Assert
    (should (equal (agent-repl-test--said (list "second" record "first"))
                   '("second" "first")))))

;;;; ---- agent-repl-test--user-said ------------------------------------

(ert-deftest agent-repl-test-helpers-user-said-is-one-text-block ()
  "The fixture is the decoded UserSaid of its text as one text block."
  (should (equal (agent-repl-test--user-said "fix the feed")
                 '(:content (:blocks ((:arm :text :value (:text "fix the feed"))))))))

;;;; ---- agent-repl-test--composer-marked ----

(ert-deftest agent-repl-test-test-helpers-composer-marked-reads-a-tags-words-in-order ()
  "Only TAG's overlays are read, as their text, in buffer order."
  (with-temp-buffer
    ;; Arrange
    (insert "aa bb cc")
    (overlay-put (make-overlay 7 9) 'tag-a t)
    (overlay-put (make-overlay 1 3) 'tag-a t)
    (overlay-put (make-overlay 4 6) 'tag-b t)
    ;; Act / Assert
    (should (equal (agent-repl-test--composer-marked 'tag-a) '("aa" "cc")))))

;;;; ---- agent-repl-test--code-match-lines ----

(defun agent-repl-test-helpers--with-source (text fn)
  "Call FN with a temporary file holding TEXT."
  (let ((file (make-temp-file "code-match" nil ".el" text)))
    (unwind-protect (funcall fn file) (delete-file file))))

(ert-deftest agent-repl-test-code-match-lines-finds-code ()
  "A call in code is found, on its line."
  (agent-repl-test-helpers--with-source
   "(defun a ()\n  (forbidden))\n"
   (lambda (file) (should (equal (agent-repl-test--code-match-lines file "(forbidden)") '(2))))))

(ert-deftest agent-repl-test-code-match-lines-skips-comments-and-strings ()
  "A call named in a comment or a docstring is not code."
  (agent-repl-test-helpers--with-source
   "(defun a ()\n  \"Never (forbidden).\"\n  ;; nor (forbidden)\n  nil)\n"
   (lambda (file) (should-not (agent-repl-test--code-match-lines file "(forbidden)")))))

(provide 'test-test-helpers)

;;; test-test-helpers.el ends here

;;;; ---- The color contract's one path ----

(ert-deftest agent-repl-test-helpers-render-colors-path-names-the-checked-in-contract ()
  "`agent-repl-test--render-colors-path' names a readable render-colors.json."
  ;; Arrange / Act
  (let ((path agent-repl-test--render-colors-path))
    ;; Assert
    (should (equal (file-name-nondirectory path) "render-colors.json"))
    (should (file-readable-p path))))

(ert-deftest agent-repl-test-helpers-record-into-records-formatted-newest-first ()
  "A rung stubbed with the recorder keeps each record's text, newest first."
  ;; Arrange
  (let ((records nil))
    (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into records)))
      ;; Act
      (agent-repl--info "ws-1" "first n={n}" :n 1)
      (agent-repl--info nil "second s={s}" :s "x"))
    ;; Assert
    (should (equal records '("second s=x" "first n=1")))))

(ert-deftest agent-repl-test-helpers-fatal-into-records-then-signals ()
  "The fatal stand-in keeps the record's text, then signals it."
  ;; Arrange
  (let ((records nil))
    (cl-letf (((symbol-function 'agent-repl--emit-fatal) (agent-repl-test--fatal-into records)))
      ;; Act
      (let ((err (should-error (agent-repl--fatal "ws-1" "broken n={n}" :n 1))))
        ;; Assert
        (should (equal (cadr err) "broken n=1"))))
    (should (equal records '("broken n=1")))))

(ert-deftest agent-repl-test-helpers-remapped-backgrounds-reads-newest-first ()
  "The reader returns each :background FACE is remapped to, newest first, stacked ones included."
  (with-temp-buffer
    ;; Arrange
    (face-remap-add-relative 'default :background "#111111")
    (face-remap-add-relative 'default :background "#222222")
    (face-remap-add-relative 'fringe :foreground "#333333")
    ;; Act + Assert
    (should (equal (list (agent-repl-test--remapped-backgrounds 'default)
                         (agent-repl-test--remapped-backgrounds 'fringe)
                         (agent-repl-test--remapped-backgrounds 'header-line))
                   '(("#222222" "#111111") nil nil)))))

(ert-deftest agent-repl-test-helpers-with-clock-answers-its-start ()
  "Inside the settable clock `agent-repl--now' answers the START it was given."
  ;; Act / Assert
  (agent-repl-test--with-clock 100.0
    (should (= (agent-repl--now) 100.0))))

(ert-deftest agent-repl-test-helpers-with-clock-follows-a-step ()
  "Setting `agent-repl-test--clock' moves what `agent-repl--now' answers."
  (agent-repl-test--with-clock 100.0
    ;; Act
    (setq agent-repl-test--clock (+ agent-repl-test--clock 2.5))
    ;; Assert
    (should (= (agent-repl--now) 102.5))))

(ert-deftest agent-repl-test-helpers-with-clock-restores-the-real-clock ()
  "Leaving the settable clock leaves `agent-repl--now' and the clock as they were."
  ;; Arrange
  (let ((before (symbol-function 'agent-repl--now)))
    ;; Act
    (agent-repl-test--with-clock 100.0
      (setq agent-repl-test--clock 200.0))
    ;; Assert
    (should (eq (symbol-function 'agent-repl--now) before))
    (should (= agent-repl-test--clock 0.0))))

(ert-deftest agent-repl-test-helpers-record-leveled-into-records-level-and-text-newest-first ()
  "A rung stubbed with the leveled recorder keeps each record as (LEVEL . TEXT), newest first."
  ;; Arrange
  (let ((records nil))
    (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-leveled-into records 'info))
              ((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-leveled-into records 'error)))
      ;; Act
      (agent-repl--info "ws-1" "first n={n}" :n 1)
      (agent-repl--error nil "second s={s}" :s "x"))
    ;; Assert
    (should (equal records '((error . "second s=x") (info . "first n=1"))))))

;;;; ---- The page-unloading reporter ----

(defun agent-repl-test-helpers--report-through (answer)
  "Report ws1 through a reporter answering ANSWER; answer what it did.
A list: the reporter's return, the reports seen, the outcome, the held."
  (let (seen outcome held)
    (let ((sent (funcall (agent-repl-test--page-unloading-reporter
                          (lambda () answer)
                          (lambda (ws) (push ws seen))
                          (lambda (h) (setq held h)))
                         "ws1"
                         (lambda () (setq outcome 'reported))
                         (lambda () (setq outcome 'not-reported)))))
      (list sent seen outcome (car held)))))

(ert-deftest agent-repl-test-helpers-page-unloading-reporter-answers-success ()
  "A `reported' answer calls the success continuation, and says it was sent."
  ;; Act / Assert
  (should (equal (agent-repl-test-helpers--report-through 'reported) '(t ("ws1") reported nil))))

(ert-deftest agent-repl-test-helpers-page-unloading-reporter-answers-failure ()
  "A `refused' answer calls the failure continuation."
  ;; Act / Assert
  (should (equal (agent-repl-test-helpers--report-through 'refused) '(t ("ws1") not-reported nil))))

(ert-deftest agent-repl-test-helpers-page-unloading-reporter-holds-a-pending-answer ()
  "A `pending' answer calls neither continuation and hands the report over."
  ;; Act / Assert
  (should (equal (agent-repl-test-helpers--report-through 'pending) '(t ("ws1") nil "ws1"))))

(ert-deftest agent-repl-test-helpers-page-unloading-reporter-refuses-an-unknown-answer ()
  "An answer the reporter does not know is an error, never a silent default."
  ;; Act / Assert
  (should-error (agent-repl-test-helpers--report-through 'maybe)))
