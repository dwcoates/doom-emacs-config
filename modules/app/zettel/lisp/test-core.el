;;; test-core.el --- ERT tests for Zettel core.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   emacs -batch -Q -l ert -l test-core.el -f ert-run-tests-batch-and-exit
;;
;; Or interactively:
;;   M-x load-file RET test-core.el RET
;;   M-x ert RET t RET

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Tests: Workspace ID / root resolution ----

;;;; ---- Tests: bounded warning deduplication ----

(ert-deftest zettel-workspace-test-warn-once-emits-first-observation-only ()
  "A repeated causal fingerprint records one identity-complete warning."
  (let ((zettel-workspace--warn-once-fingerprints (make-hash-table :test 'equal))
        (zettel-workspace--warn-once-order nil)
        (warnings nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log-record)
               (lambda (ws _level _verbosity site values &rest keys)
                 (push (list ws (concat (plist-get keys :tag)
                                        (zettel-workspace-log-site-render site values)))
                       warnings))))
      (let ((warn (lambda ()
                    (zettel-workspace--warn-once "ws" "api-message=m payload=abc"
                                           "response warning api_message_id={api_message_id}"
                                           :api_message_id "m"))))
        (should (funcall warn))
        (should-not (funcall warn)))
      (should (equal warnings '(("ws" "WARNING: response warning api_message_id=m")))))))

(ert-deftest zettel-workspace-test-warn-once-fifo-bound-makes-evicted-key-observable ()
  "A full warning cache evicts FIFO state without retaining unbounded entries."
  (let ((zettel-workspace--warn-once-capacity 2)
        (zettel-workspace--warn-once-fingerprints (make-hash-table :test 'equal))
        (zettel-workspace--warn-once-order nil)
        (warnings nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log-record)
               (lambda (_ws _level _verbosity site values &rest keys)
                 (push (concat (plist-get keys :tag)
                               (zettel-workspace-log-site-render site values))
                       warnings))))
      (dolist (fingerprint '("first" "second" "third" "first"))
        (should (zettel-workspace--warn-once "ws" fingerprint "warning={warning}" :warning fingerprint)))
      (should (= (hash-table-count zettel-workspace--warn-once-fingerprints) 2))
      (should (equal (nreverse warnings)
                     '("WARNING: warning=first" "WARNING: warning=second"
                       "WARNING: warning=third" "WARNING: warning=first"))))))

(ert-deftest zettel-workspace-test-warn-once-rejects-empty-causal-fingerprint ()
  "A missing causal identity signals before warning-state mutation."
  (let ((zettel-workspace--warn-once-fingerprints (make-hash-table :test 'equal))
        (zettel-workspace--warn-once-order nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log) (lambda (&rest _) nil)))
      (should-error (zettel-workspace--warn-once "ws" "" "impossible")))
    (should (= (hash-table-count zettel-workspace--warn-once-fingerprints) 0))))

(ert-deftest zettel-workspace-test-workspace-dir-hash-from-project-root ()
  "The workspace dir hash is the first 8 chars of MD5 of the canonical ws-dir."
  (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
            ((symbol-function 'zettel-workspace--ws-dir) (lambda (_ws) "/test/project")))
    (should (equal (zettel-workspace--workspace-dir-hash)
                   (substring (md5 (zettel-workspace--path-canonical "/test/project")) 0 8)))))

;;;; ---- Tests: Buffer naming ----

(ert-deftest zettel-workspace-test-buffer-name-format ()
  "Buffer names should follow *agent-panel-WS* and *agent-panel-input-WS* pattern."
  (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws")))
    (should (equal (zettel-workspace--buffer-name) "*agent-panel-my-ws*"))
    (should (equal (zettel-workspace--buffer-name "-input") "*agent-panel-input-my-ws*"))))

(ert-deftest zettel-workspace-test-buffer-name-default ()
  "Buffer name signals an error when no workspace name is available."
  (cl-letf (((symbol-function '+workspace-current-name) (lambda () nil)))
    (should-error (zettel-workspace--buffer-name) :type 'error)))

(ert-deftest zettel-workspace-test-buffer-name-empty-ws ()
  "Buffer name signals an error when the resolved workspace name is empty."
  (cl-letf (((symbol-function '+workspace-current-name) (lambda () "")))
    (should-error (zettel-workspace--buffer-name) :type 'error))
  (should-error (zettel-workspace--buffer-name nil "") :type 'error))

(ert-deftest zettel-workspace-test-buffer-name-uses-explicit-ws ()
  "Buffer name should prefer the explicit WS argument over the current workspace."
  (cl-letf (((symbol-function '+workspace-current-name) (lambda () "current-ws")))
    (should (equal (zettel-workspace--buffer-name nil "other-ws")
                   "*agent-panel-other-ws*"))))

(ert-deftest zettel-workspace-test-buffer-name-sanitizes-unsafe-chars ()
  "Workspace names with unsafe characters should be sanitized to underscores."
  (should (equal (zettel-workspace--buffer-name nil "feat/login")
                 "*agent-panel-feat_login*"))
  (should (equal (zettel-workspace--buffer-name nil "ws with space")
                 "*agent-panel-ws_with_space*"))
  (should (equal (zettel-workspace--buffer-name "-input" "a*b")
                 "*agent-panel-input-a_b*")))

(ert-deftest zettel-workspace-test-sanitize-ws-name ()
  "sanitize-ws-name keeps alphanumerics, hyphens, and underscores."
  (should (equal (zettel-workspace--sanitize-ws-name "abc-123_xyz") "abc-123_xyz"))
  (should (equal (zettel-workspace--sanitize-ws-name "feat/login") "feat_login"))
  (should (equal (zettel-workspace--sanitize-ws-name "a b*c") "a_b_c"))
  (should-not (zettel-workspace--sanitize-ws-name nil)))

;;;; ---- Tests: Buffer predicates ----

;;;; ---- Tests: agent-view-buffer-name-p (the RENDERING predicate) ----

(ert-deftest zettel-workspace-test-agent-view-name-matches-the-gui-webview ()
  "A gui workspace shows its agent in the webview.
This is the whole point of the predicate: the tab-bar asks \"is the agent
view open\", and answering nil for every gui workspace is what left their
tabs permanently drawn as though the panels were closed."
  (should (zettel-workspace--agent-view-buffer-name-p "*agent-frontend-my-ws*")))

(ert-deftest zettel-workspace-test-agent-view-name-excludes-the-input-panel ()
  "The input panel alone is not a workspace showing its agent."
  (should-not (zettel-workspace--agent-view-buffer-name-p "*agent-panel-input-my-ws*")))

(ert-deftest zettel-workspace-test-agent-view-name-excludes-the-explain-config-popup ()
  "`SPC j h c' mounts a webview too, but it is not any workspace's agent view."
  (should-not (zettel-workspace--agent-view-buffer-name-p "*agent-explain-config*")))

(ert-deftest zettel-workspace-test-agent-view-name-excludes-an-unrelated-buffer ()
  "An ordinary buffer is not an agent view."
  (should-not (zettel-workspace--agent-view-buffer-name-p "*repl-test-non-agent-buf*")))

(ert-deftest zettel-workspace-test-agent-view-name-tolerates-a-non-string ()
  "A `window-state-get' tree can hold a non-string where a buffer name went."
  (should-not (zettel-workspace--agent-view-buffer-name-p nil)))

(ert-deftest zettel-workspace-test-agent-view-buffer-p-reads-the-current-buffer ()
  "The buffer-shaped form defers to the name-shaped one."
  (zettel-workspace-test--with-temp-buffer "*agent-frontend-my-ws*"
    (should (zettel-workspace--agent-view-buffer-p))))

;;;; ---- Tests: Logging ----

(defun zettel-workspace-test--source-format-prefix (form)
  "Return FORM's statically knowable leading format text, or nil."
  (cond
   ((stringp form) form)
   ((and (consp form) (eq (car form) 'concat))
    (let ((parts (cdr form))
          (prefix ""))
      (while (and parts (stringp (car parts)))
        (setq prefix (concat prefix (pop parts))))
      (unless (string-empty-p prefix) prefix)))))

(ert-deftest zettel-workspace-test-log-respects-debug-flag ()
  "When `zettel-debug' is nil, `zettel-workspace--log' should NOT call `message'.
When t, it should call `message'."
  (let ((message-called nil))
    (cl-letf (((symbol-function 'message)
               (lambda (&rest _args) (setq message-called t))))
      ;; debug off: no message
      (let ((zettel-debug nil))
        (zettel-workspace--log nil "test {value}" :value "hello")
        (should-not message-called))
      ;; debug on: message called
      (let ((zettel-debug t))
        (setq message-called nil)
        (zettel-workspace--log nil "test again {value}" :value "hello")
        (should message-called)))))

;;;; ---- Tests: Deferred macro ----

(ert-deftest zettel-workspace-test-deferred-macro ()
  "The deferred macro should create a debouncing lambda."
  (let ((zettel-workspace--sync-timer nil)
        (call-count 0))
    (let ((debounced (zettel-workspace--deferred zettel-workspace--sync-timer
                       (lambda () (cl-incf call-count)))))
      ;; Calling it should set the timer var
      (funcall debounced)
      (should zettel-workspace--sync-timer)
      ;; Cancel it to prevent side effects
      (cancel-timer zettel-workspace--sync-timer)
      (setq zettel-workspace--sync-timer nil))))

;;;; ---- Bug regression tests ----

(ert-deftest zettel-workspace-test-bug10-defvar-declarations ()
  "Bug 10: All key variables should be properly declared."
  (should (boundp 'zettel-workspace--workspaces))
  (should (boundp 'zettel-workspace--sync-timer)))

(ert-deftest zettel-workspace-test-bug11-fullscreen-config-stored-in-plist ()
  "Bug 11: fullscreen-config is per-workspace plist storage, not a global defvar."
  ;; The original test checked (boundp 'zettel-workspace--fullscreen-config), but that
  ;; symbol is never defvar'd.  The real storage is the :fullscreen-config plist
  ;; key accessed via ws-get/ws-put in panels.el.
  (zettel-workspace-test--with-clean-state
    (let ((ws-id "test-fc"))
      (puthash ws-id (list :status nil) zettel-workspace--workspaces)
      (zettel-workspace--ws-put ws-id :fullscreen-config 'some-config)
      (should (equal (zettel-workspace--ws-get ws-id :fullscreen-config) 'some-config)))))

(ert-deftest zettel-workspace-test-package-provide ()
  "Package should provide 'zettel-workspace feature."
  (should (featurep 'zettel-workspace)))

;;;; ---- Tests: cancel-all-timers ----

(ert-deftest zettel-workspace-test-cancel-all-timers-empty-list ()
  "Cancelling timers with an empty list should be a no-op."
  (let ((zettel-workspace--timers nil))
    (zettel-workspace--cancel-all-timers)
    (should (null zettel-workspace--timers))))

(ert-deftest zettel-workspace-test-cancel-all-timers-mix-valid-and-nil ()
  "Cancelling timers with mix of valid timers and nil entries should not error."
  (let* ((timer1 (run-with-timer 9999 nil #'ignore))
         (zettel-workspace--timers (list timer1 nil nil)))
    (zettel-workspace--cancel-all-timers)
    (should (null zettel-workspace--timers))))

(ert-deftest zettel-workspace-test-cancel-all-timers-already-cancelled ()
  "Cancelling already-cancelled timers should not error."
  (let* ((timer1 (run-with-timer 9999 nil #'ignore)))
    (cancel-timer timer1)
    (let ((zettel-workspace--timers (list timer1)))
      (zettel-workspace--cancel-all-timers)
      (should (null zettel-workspace--timers)))))

(ert-deftest zettel-workspace-test-cancel-all-timers-sets-nil ()
  "After cancellation, `zettel-workspace--timers' should be nil."
  (let* ((timer1 (run-with-timer 9999 nil #'ignore))
         (timer2 (run-with-timer 9999 nil #'ignore))
         (zettel-workspace--timers (list timer1 timer2)))
    (zettel-workspace--cancel-all-timers)
    (should (null zettel-workspace--timers))))

(ert-deftest zettel-workspace-test-cancel-all-timers-idempotent ()
  "Calling cancel-all-timers twice should be safe."
  (let* ((timer1 (run-with-timer 9999 nil #'ignore))
         (zettel-workspace--timers (list timer1)))
    (zettel-workspace--cancel-all-timers)
    (should (null zettel-workspace--timers))
    (zettel-workspace--cancel-all-timers)
    (should (null zettel-workspace--timers))))

;;;; ---- Tests: log-format ----

(ert-deftest zettel-workspace-test-log-format-empty-string ()
  "log-format with empty string should still include timestamp and tag."
  (let ((result (zettel-workspace--log-format nil "")))
    (should (string-match-p "\\[zettel\\]" result))
    (should (string-match-p "^[0-9][0-9]:[0-9][0-9]:[0-9][0-9]\\." result))))

(ert-deftest zettel-workspace-test-log-format-with-format-specifiers ()
  "log-format should pass format specifiers through literally, not expand them."
  (let ((result (zettel-workspace--log-format nil "hello %s %d")))
    (should (string-match-p "%s" result))
    (should (string-match-p "%d" result))))

(ert-deftest zettel-workspace-test-log-format-contains-timestamp-and-tag ()
  "log-format output should contain timestamp and [zettel] tag."
  (let ((result (zettel-workspace--log-format nil "test message")))
    (should (string-match-p "^[0-9][0-9]:[0-9][0-9]:[0-9][0-9]\\.[0-9]+" result))
    (should (string-match-p "\\[zettel\\]" result))
    (should (string-match-p "test message$" result))))

;;;; ---- Tests: do-log ----

(ert-deftest zettel-workspace-test-do-log-fmt-no-args ()
  "do-log with fmt and no args should call message with formatted prefix."
  (let ((captured-msg nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (setq captured-msg (apply #'format fmt args)))))
      (zettel-workspace--info nil "simple message")
      (should (string-match-p "\\[zettel\\] simple message" captured-msg)))))

(ert-deftest zettel-workspace-test-do-log-fmt-multiple-args ()
  "do-log with fmt and multiple args should expand them."
  (let ((captured-msg nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (setq captured-msg (apply #'format fmt args)))))
      (zettel-workspace--info nil "hello {value} and {value_2}" :value "world" :value_2 42)
      (should (string-match-p "hello world and 42" captured-msg)))))

(ert-deftest zettel-workspace-test-do-log-nil-args ()
  "do-log with nil args should work like no args."
  (let ((captured-msg nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (setq captured-msg (apply #'format fmt args)))))
      (zettel-workspace--info nil "no args here")
      (should (string-match-p "no args here" captured-msg)))))

(ert-deftest zettel-workspace-test-do-log-message-has-prefix ()
  "do-log should emit message with timestamp prefix."
  (let ((captured-msg nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (setq captured-msg (apply #'format fmt args)))))
      (zettel-workspace--info nil "test")
      (should (string-match-p "^[0-9][0-9]:[0-9][0-9]:[0-9][0-9]\\." captured-msg)))))

(ert-deftest zettel-workspace-test-do-log-error-p-signals-error ()
  "do-log with ERROR-P non-nil should signal `error' instead of calling `message'."
  (let ((message-called nil))
    (cl-letf (((symbol-function 'message)
               (lambda (&rest _) (setq message-called t)))
              ((symbol-function 'zettel-workspace--do-log-to-file) #'ignore))
      (should-error (zettel-workspace--fatal nil "boom {value}" :value "reason") :type 'error)
      (should-not message-called))))

(ert-deftest zettel-workspace-test-do-log-error-p-includes-formatted-body ()
  "do-log with ERROR-P should include FMT expansion in the error's data."
  (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file) #'ignore))
    (condition-case err
        (progn
          (zettel-workspace--fatal nil "thing failed: {failed}" :failed "why")
          (should nil))
      (error
       (should (string-match-p "thing failed: why" (error-message-string err)))))))

(ert-deftest zettel-workspace-test-do-log-error-p-writes-to-file-before-signalling ()
  "do-log with ERROR-P should write to the logfile before the error unwinds
execution."
  (let ((file-write-called nil)
        (zettel-workspace-log-to-file t))
    (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file)
               (lambda (&rest _args) (setq file-write-called t))))
      (ignore-errors
        (zettel-workspace--fatal nil "boom"))
      (should file-write-called))))

;;;; ---- Tests: log ----

(ert-deftest zettel-workspace-test-log-verbose-symbol-still-logs ()
  "`zettel-workspace--log' should log when debug is set to 'verbose (non-nil)."
  (let ((message-called nil))
    (cl-letf (((symbol-function 'message)
               (lambda (&rest _args) (setq message-called t))))
      (let ((zettel-debug 'verbose))
        (zettel-workspace--log nil "test {value}" :value "verbose")
        (should message-called)))))

(ert-deftest zettel-workspace-test-log-multiple-format-args ()
  "`zettel-workspace--log' should correctly expand multiple format arguments."
  (let ((captured-msg nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (setq captured-msg (apply #'format fmt args)))))
      (let ((zettel-debug t))
        (zettel-workspace--log nil "a={a} b={b} c={c}" :a "x" :b 1 :c "z")
        (should (string-match-p "a=x b=1 c=z" captured-msg))))))

(ert-deftest zettel-workspace-test-log-bare-string ()
  "`zettel-workspace--log' with bare string (no format args) should work."
  (let ((captured-msg nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (setq captured-msg (apply #'format fmt args)))))
      (let ((zettel-debug t))
        (zettel-workspace--log nil "bare message")
        (should (string-match-p "bare message" captured-msg))))))

(ert-deftest zettel-workspace-test-log-includes-timestamp ()
  "`zettel-workspace--log' output should include timestamp prefix."
  (let ((captured-msg nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (setq captured-msg (apply #'format fmt args)))))
      (let ((zettel-debug t))
        (zettel-workspace--log nil "ts check")
        (should (string-match-p "^[0-9][0-9]:[0-9][0-9]:[0-9][0-9]\\." captured-msg))))))

;;;; ---- Tests: log-verbose ----

(ert-deftest zettel-workspace-test-log-verbose-nil-no-message ()
  "`zettel-workspace--log-verbose' should not emit to *Messages* when debug is nil."
  (let ((message-called nil))
    (cl-letf (((symbol-function 'message)
               (lambda (&rest _args) (setq message-called t))))
      (let ((zettel-debug nil))
        (zettel-workspace--log-verbose nil "test")
        (should-not message-called)))))

(ert-deftest zettel-workspace-test-log-verbose-t-no-message ()
  "`zettel-workspace--log-verbose' should not emit to *Messages* when debug is t."
  (let ((message-called nil))
    (cl-letf (((symbol-function 'message)
               (lambda (&rest _args) (setq message-called t))))
      (let ((zettel-debug t))
        (zettel-workspace--log-verbose nil "test")
        (should-not message-called)))))

(ert-deftest zettel-workspace-test-log-verbose-verbose-emits-message ()
  "`zettel-workspace--log-verbose' should emit to *Messages* when debug is
`verbose'."
  (let ((message-called nil))
    (cl-letf (((symbol-function 'message)
               (lambda (&rest _args) (setq message-called t))))
      (let ((zettel-debug 'verbose))
        (zettel-workspace--log-verbose nil "test")
        (should message-called)))))

;;;; ---- Tests: workspace-owned live log buffers ----

(ert-deftest zettel-workspace-test-workspace-log-buffer-is-owned-and-attached ()
  "The live log buffer is created through the workspace attachment boundary."
  (let ((buf nil)
        (attached nil)
        (zettel-workspace--workspace-log-buffer-enabled t))
    (unwind-protect
        (cl-letf (((symbol-function 'zettel-workspace--ws-resolve-persp)
                   (lambda (_ws) 'fake-persp))
                  ((symbol-function 'zettel-workspace--ws-add-buffer)
                   (lambda (buffer persp switch)
                     (setq attached (list buffer persp switch)))))
          (setq buf (zettel-workspace--workspace-log-buffer "ws-live-log"))
          (should (equal (buffer-name buf) "*agent-panel-log-ws-live-log*"))
          (should (equal (zettel-workspace--buffer-owner buf) "ws-live-log"))
          (should (equal attached (list buf 'fake-persp nil))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-append-workspace-log-keeps-workspaces-isolated ()
  "Each live log buffer contains its exact lines and no other workspace's lines."
  (let ((first nil)
        (second nil)
        (zettel-workspace--workspace-log-buffer-enabled t))
    (unwind-protect
        (progn
          (zettel-workspace--append-workspace-log "first-log-ws" "first exact line")
          (zettel-workspace--append-workspace-log "second-log-ws" "second exact line")
          (setq first (zettel-workspace--workspace-log-buffer "first-log-ws")
                second (zettel-workspace--workspace-log-buffer "second-log-ws"))
          (should (equal (with-current-buffer first (buffer-string))
                         "first exact line\n"))
          (should (equal (with-current-buffer second (buffer-string))
                         "second exact line\n")))
      (dolist (buf (list first second))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(ert-deftest zettel-workspace-test-log-ladder-routes-workspace-lines-to-live-log-buffer ()
  "Every emitted workspace log-ladder line reaches its live buffer once."
  (zettel-workspace-test--with-clean-state
    (let ((ws "ladder-log-ws")
          (project (make-temp-file "zettel-workspace-live-ladder-" t))
          (buf nil)
          (zettel-debug nil)
          (zettel-workspace-log-to-file nil)
          ;; The ladder's verbose rung is one of the lines this asserts on, so
          ;; the BUFFER threshold is opened to admit it.  Its default excludes
          ;; verbose; that exclusion is the sibling test's subject.
          (zettel-workspace-log-buffer-level 'verbose)
          (zettel-workspace--workspace-log-buffer-enabled nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put ws :project-dir project)
            (let ((zettel-workspace--workspace-log-buffer-enabled t))
              (zettel-workspace--log ws "normal-entry")
              (zettel-workspace--info ws "info-entry")
              (zettel-workspace--warn ws "warn-entry")
              (zettel-workspace--error ws "error-entry")
              ;; Verbose records persist even when terminal visibility is off.
              (zettel-workspace--log-verbose ws "terminal-hidden-verbose-entry")
              (let ((zettel-debug 'verbose))
                (zettel-workspace--log-verbose ws "terminal-visible-verbose-entry")))
            (setq buf (zettel-workspace--workspace-log-buffer ws))
            (let* ((contents (with-current-buffer buf (buffer-string)))
                   (records (mapcar
                             (lambda (line)
                               (json-parse-string line :object-type 'alist))
                             (split-string contents "\n" t)))
                   (messages (mapcar
                              (lambda (record) (alist-get 'message record))
                              records)))
              (should (equal messages
                             '("normal-entry" "info-entry"
                               "WARNING: warn-entry" "ERROR: error-entry"
                               "terminal-hidden-verbose-entry"
                               "terminal-visible-verbose-entry")))))
        (when (buffer-live-p buf)
          (kill-buffer buf))
        (delete-directory project t)))))

;;;; ---- Tests: echo-area (modeline) severity gate ----
;;
;; The invariant under test: the log file and *Messages* are the QUIET sink
;; and take everything; the echo area / modeline is the LOUD sink and is
;; reserved for GENUINE FATAL conditions alone, which reach it by SIGNALLING
;; an `error' (`zettel-workspace--do-log' with ERROR-P), not through the gate
;; below.  EVERY ladder level — `zettel-workspace--warn' and `zettel-workspace--error'
;; alike — emits quietly.
;; `inhibit-message' is what separates the quiet emits — when it is non-nil
;; at the moment `message' runs, the line reaches *Messages* but never the
;; echo area.  So "did this quiet line reach the modeline?" is exactly "was
;; `inhibit-message' nil inside the `message' call?".

(defun zettel-workspace-test--capture-emission (thunk)
  "Run THUNK with `message' stubbed and report what it emitted, and how loudly.
Returns a plist (:text TEXT :echoed BOOL :called BOOL), where :echoed is
non-nil only when `inhibit-message' was nil at `message' time — i.e. only
when the line actually reached the echo area / modeline.  File writes are
suppressed so the suite never touches the real logfile."
  (let ((text nil) (echoed nil) (called nil))
    (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file) #'ignore)
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (setq called t
                       text (apply #'format fmt args)
                       echoed (not inhibit-message)))))
      (funcall thunk))
    (list :text text :echoed echoed :called called)))

(ert-deftest zettel-workspace-test-emit-message-echo-nil-suppresses-echo-area ()
  "`zettel-workspace--emit-message' with ECHO nil binds `inhibit-message'."
  (let ((res (zettel-workspace-test--capture-emission
              (lambda () (zettel-workspace--emit-message "quiet line" nil)))))
    (should-not (plist-get res :echoed))))

(ert-deftest zettel-workspace-test-emit-message-echo-nil-still-reaches-messages ()
  "`zettel-workspace--emit-message' with ECHO nil still calls `message' (so
*Messages* gets it)."
  (let ((res (zettel-workspace-test--capture-emission
              (lambda () (zettel-workspace--emit-message "quiet line" nil)))))
    (should (plist-get res :called))
    (should (equal "quiet line" (plist-get res :text)))))

(ert-deftest zettel-workspace-test-emit-message-echo-t-reaches-echo-area ()
  "`zettel-workspace--emit-message' with ECHO non-nil leaves `inhibit-message'
unbound."
  (let ((res (zettel-workspace-test--capture-emission
              (lambda () (zettel-workspace--emit-message "loud line" t)))))
    (should (plist-get res :echoed))))

(ert-deftest zettel-workspace-test-info-never-reaches-echo-area ()
  "`zettel-workspace--info' is the quiet sink: it must NOT reach the echo area."
  (let ((res (zettel-workspace-test--capture-emission
              (lambda () (zettel-workspace--info nil "background chatter")))))
    (should (plist-get res :called))
    (should-not (plist-get res :echoed))))

(ert-deftest zettel-workspace-test-info-emits-when-debug-off ()
  "`zettel-workspace--info' is ungated by `zettel-debug' — it always records."
  (let* ((zettel-debug nil)
         (res (zettel-workspace-test--capture-emission
               (lambda () (zettel-workspace--info nil "recorded anyway")))))
    (should (plist-get res :called))
    (should (string-match-p "recorded anyway" (plist-get res :text)))))

(ert-deftest zettel-workspace-test-info-writes-to-file ()
  "`zettel-workspace--info' always writes to the logfile."
  (let ((written nil)
        (zettel-workspace-log-to-file t))
    (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file)
               (lambda (text &rest _args) (setq written text)))
              ((symbol-function 'message) #'ignore))
      (zettel-workspace--info nil "on the record")
      (should (string-match-p "on the record" written)))))

(ert-deftest zettel-workspace-test-warn-never-reaches-echo-area ()
  "`zettel-workspace--warn' is now quiet: a non-fatal warning must NOT reach the
modeline."
  (let ((res (zettel-workspace-test--capture-emission
              (lambda () (zettel-workspace--warn nil "something broke")))))
    (should-not (plist-get res :echoed))))

(ert-deftest zettel-workspace-test-warn-still-emits-to-messages ()
  "`zettel-workspace--warn' still emits (into *Messages*) even though it is quiet."
  (let ((res (zettel-workspace-test--capture-emission
              (lambda () (zettel-workspace--warn nil "something broke")))))
    (should (plist-get res :called))
    (should (string-match-p "something broke" (plist-get res :text)))))

(ert-deftest zettel-workspace-test-warn-prepends-severity-tag ()
  "`zettel-workspace--warn' prepends a `WARNING: ' tag so call sites need not."
  (let ((res (zettel-workspace-test--capture-emission
              (lambda () (zettel-workspace--warn nil "disk on fire")))))
    (should (string-match-p "WARNING: disk on fire" (plist-get res :text)))))

(ert-deftest zettel-workspace-test-warn-expands-format-args ()
  "`zettel-workspace--warn' takes &rest ARGS and expands them into FMT."
  (let ((res (zettel-workspace-test--capture-emission
              (lambda () (zettel-workspace--warn nil "failed {value} after {value_2} tries" :value "sync" :value_2 3)))))
    (should (string-match-p "WARNING: failed sync after 3 tries" (plist-get res :text)))))

(ert-deftest zettel-workspace-test-warn-non-string-fmt-preserves-args ()
  "A non-string FMT is a caller bug: `zettel-workspace--warn' must route it to the
existing bug-capture path WITHOUT dropping ARGS on the floor."
  (let ((res (zettel-workspace-test--capture-emission
              (lambda ()
                (cl-letf (((symbol-function 'zettel-workspace--log-format-capture-bug) #'ignore))
                  (zettel-workspace--emit-warn nil 'not-a-string "kept"))))))
    (should (string-match-p "BUG non-site=not-a-string values=(\"kept\")" (plist-get res :text)))))

(ert-deftest zettel-workspace-test-warn-writes-to-file ()
  "`zettel-workspace--warn' always writes to the logfile."
  (let ((written nil)
        (zettel-workspace-log-to-file t))
    (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file)
               (lambda (text &rest _args) (setq written text)))
              ((symbol-function 'message) #'ignore))
      (zettel-workspace--warn nil "wrote this")
      (should (string-match-p "WARNING: wrote this" written)))))

(defun zettel-workspace-test--recorded-log-field (field thunk)
  "Return FIELD of the single JSONL record THUNK writes to the global sink."
  (let ((written nil)
        (zettel-workspace-log-to-file t))
    (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file)
               (lambda (text &rest _args) (setq written text)))
              ((symbol-function 'message) #'ignore))
      (funcall thunk))
    (alist-get (intern field)
               (json-parse-string written :object-type 'alist))))

(ert-deftest zettel-workspace-test-warn-operation-drops-the-severity-tag ()
  "A warned operation is recorded under its BARE slug, not a warning- one.
logging-contract.md reserves `level' for severity and requires
`operation' to be stable, so the same logical operation must not change
name because the warn rung logged it."
  (should (equal (zettel-workspace-test--recorded-log-field
                  "operation"
                  (lambda () (zettel-workspace--warn nil "elisp.daemon.stale-addr")))
                 "zettel.elisp-daemon-stale-addr")))

(ert-deftest zettel-workspace-test-warn-records-the-warn-level ()
  "The severity a warn dropped from `operation' is carried by `level'."
  (should (equal (zettel-workspace-test--recorded-log-field
                  "level"
                  (lambda () (zettel-workspace--warn nil "elisp.daemon.stale-addr")))
                 "warn")))

(ert-deftest zettel-workspace-test-warn-record-keeps-the-displayed-tag ()
  "Dropping the tag from `operation' does not drop it from the message."
  (should (equal (zettel-workspace-test--recorded-log-field
                  "message"
                  (lambda () (zettel-workspace--warn nil "elisp.daemon.stale-addr")))
                 "WARNING: elisp.daemon.stale-addr")))

(ert-deftest zettel-workspace-test-error-operation-drops-the-severity-tag ()
  "An errored operation is recorded under its BARE slug too."
  (should (equal (zettel-workspace-test--recorded-log-field
                  "operation"
                  (lambda () (zettel-workspace--error nil "elisp.rpc.push-invalid")))
                 "zettel.elisp-rpc-push-invalid")))

(ert-deftest zettel-workspace-test-error-records-the-error-level ()
  "The error rung's severity lives in `level', as the contract says."
  (should (equal (zettel-workspace-test--recorded-log-field
                  "level"
                  (lambda () (zettel-workspace--error nil "elisp.rpc.push-invalid")))
                 "error")))

(ert-deftest zettel-workspace-test-error-record-keeps-the-displayed-tag ()
  "The `ERROR: ' tag still reaches the recorded message."
  (should (equal (zettel-workspace-test--recorded-log-field
                  "message"
                  (lambda () (zettel-workspace--error nil "elisp.rpc.push-invalid")))
                 "ERROR: elisp.rpc.push-invalid")))

(ert-deftest zettel-workspace-test-debug-operation-is-unchanged ()
  "The debug rung tags nothing, so its operation is untouched by the fix."
  (should (equal (zettel-workspace-test--recorded-log-field
                  "operation"
                  (lambda () (zettel-workspace--log nil "elisp.daemon.stale-addr")))
                 "zettel.elisp-daemon-stale-addr")))

(ert-deftest zettel-workspace-test-info-operation-is-unchanged ()
  "The info rung tags nothing either."
  (should (equal (zettel-workspace-test--recorded-log-field
                  "operation"
                  (lambda () (zettel-workspace--info nil "elisp.daemon.stale-addr")))
                 "zettel.elisp-daemon-stale-addr")))

(ert-deftest zettel-workspace-test-log-never-reaches-echo-area-when-debug-on ()
  "Turning debug logging on must not turn the modeline into a firehose."
  (let* ((zettel-debug t)
         (res (zettel-workspace-test--capture-emission
               (lambda () (zettel-workspace--log nil "debug chatter")))))
    (should (plist-get res :called))
    (should-not (plist-get res :echoed))))

(ert-deftest zettel-workspace-test-log-verbose-never-reaches-echo-area ()
  "Verbose hot-path chatter must not reach the echo area either."
  (let* ((zettel-debug 'verbose)
         (res (zettel-workspace-test--capture-emission
               (lambda () (zettel-workspace--log-verbose nil "hot path")))))
    (should (plist-get res :called))
    (should-not (plist-get res :echoed))))

(ert-deftest zettel-workspace-test-do-log-non-error-never-reaches-echo-area ()
  "`zettel-workspace--do-log' non-error path is quiet — it must NOT reach the
modeline."
  (let ((res (zettel-workspace-test--capture-emission
              (lambda () (zettel-workspace--info nil "invariant violated")))))
    (should (plist-get res :called))
    (should-not (plist-get res :echoed))))

(ert-deftest zettel-workspace-test-do-log-error-p-bypasses-quiet-gate ()
  "`zettel-workspace--do-log' with ERROR-P signals directly, never routing through
the
quiet `zettel-workspace--emit-message' gate, so a fatal line always reaches the
modeline."
  (let ((emitted nil))
    (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file) #'ignore)
              ((symbol-function 'zettel-workspace--emit-message)
               (lambda (&rest _) (setq emitted t))))
      (should-error (zettel-workspace--fatal nil "fatal boom") :type 'error)
      (should-not emitted))))

(ert-deftest zettel-workspace-test-log-verbose-includes-timestamp ()
  "`zettel-workspace--log-verbose' output should include timestamp prefix."
  (let ((captured-msg nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (setq captured-msg (apply #'format fmt args)))))
      (let ((zettel-debug 'verbose))
        (zettel-workspace--log-verbose nil "ts check")
        (should (string-match-p "^[0-9][0-9]:[0-9][0-9]:[0-9][0-9]\\." captured-msg))))))

;;;; ---- Tests: error ----

(ert-deftest zettel-workspace-test-fatal-signals ()
  "`zettel-workspace--fatal' aborts the caller: it signals, unlike `--error'."
  (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file) #'ignore))
    (should-error (zettel-workspace--fatal nil "bad {value}" :value "thing") :type 'error)))

(ert-deftest zettel-workspace-test-fatal-formats-fmt-and-args ()
  "`zettel-workspace--fatal' expands FMT with ARGS in the signalled message."
  (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file) #'ignore))
    (let ((err (should-error (zettel-workspace--fatal nil "ws={ws} code={code}" :ws "foo" :code 7))))
      (should (string-match-p "ws=foo code=7" (error-message-string err))))))

(ert-deftest zettel-workspace-test-fatal-includes-zettel-tag ()
  "`zettel-workspace--fatal' output includes the [zettel] tag."
  (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file) #'ignore))
    (let ((err (should-error (zettel-workspace--fatal nil "something"))))
      (should (string-match-p "\\[zettel\\] something"
                              (error-message-string err))))))

(ert-deftest zettel-workspace-test-fatal-persists-record-at-level-error ()
  "`zettel-workspace--fatal' records at level \"error\" before it signals."
  (let ((captured nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log-record)
               (lambda (_ws level _verbosity _fmt _args &rest _options)
                 (setq captured level)
                 (error "boom"))))
      (should-error (zettel-workspace--fatal nil "boom"))
      (should (equal captured "error")))))

(ert-deftest zettel-workspace-test-fatal-persists-before-signalling ()
  "The record is written BEFORE the signal, so the failure is never lost."
  (let ((order nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log-record)
               (lambda (&rest _)
                 (push 'persisted order)
                 (error "boom"))))
      (ignore-errors (zettel-workspace--fatal nil "boom"))
      (push 'unwound order))
    (should (equal (nreverse order) '(persisted unwound)))))

(ert-deftest zettel-workspace-test-error-does-not-signal ()
  "`zettel-workspace--error' RECORDS a failure; it never unwinds the caller.
The error rung exists so a branch can log its own failure and still return
one to its caller.  A caller that must abort signals for itself."
  (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file) #'ignore)
            ((symbol-function 'zettel-workspace--emit-message) #'ignore))
    (should (equal (progn (zettel-workspace--error nil "bad {value}" :value "thing") 'returned)
                   'returned))))

(ert-deftest zettel-workspace-test-error-emits-regardless-of-debug ()
  "`zettel-workspace--error' emits with `zettel-debug' nil — it is ungated."
  (let ((zettel-debug nil))
    (let ((res (zettel-workspace-test--capture-emission
                (lambda () (zettel-workspace--error nil "bad {value}" :value "thing")))))
      (should (plist-get res :called)))))

(ert-deftest zettel-workspace-test-error-emits-quietly ()
  "`zettel-workspace--error' stays on the QUIET sink: it never reaches the echo
area."
  (let ((res (zettel-workspace-test--capture-emission
              (lambda () (zettel-workspace--error nil "bad thing")))))
    (should-not (plist-get res :echoed))))

(ert-deftest zettel-workspace-test-error-formats-fmt-and-args ()
  "`zettel-workspace--error' expands FMT with ARGS in the emitted line."
  (let ((res (zettel-workspace-test--capture-emission
              (lambda () (zettel-workspace--error nil "ws={ws} code={code}" :ws "foo" :code 7)))))
    (should (string-match-p "ws=foo code=7" (plist-get res :text)))))

(ert-deftest zettel-workspace-test-error-includes-zettel-tag ()
  "`zettel-workspace--error' output includes the [zettel] tag."
  (let ((res (zettel-workspace-test--capture-emission
              (lambda () (zettel-workspace--error nil "something")))))
    (should (string-match-p "\\[zettel\\] ERROR: something" (plist-get res :text)))))

(ert-deftest zettel-workspace-test-error-prepends-severity-tag ()
  "`zettel-workspace--error' prepends the `ERROR: ' severity tag, as `--warn' does."
  (let ((res (zettel-workspace-test--capture-emission
              (lambda () (zettel-workspace--error nil "boom")))))
    (should (string-match-p "ERROR: boom" (plist-get res :text)))))

(ert-deftest zettel-workspace-test-error-passes-non-string-fmt-through-untouched ()
  "A non-string FMT is handed through rather than `concat'-ed into a type error."
  (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file) #'ignore)
            ((symbol-function 'zettel-workspace--emit-message) #'ignore))
    (should (equal (progn (zettel-workspace--emit-error nil 'not-a-string) 'returned)
                   'returned))))

(ert-deftest zettel-workspace-test-error-persists-record-at-level-error ()
  "The persisted JSONL record carries `level' = \"error\" per logging-contract.md."
  (let ((captured nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-message) #'ignore)
              ((symbol-function 'zettel-workspace--emit-log-record)
               (lambda (_ws level _verbosity _fmt _args &rest _options)
                 (setq captured level))))
      (zettel-workspace--error nil "boom")
      (should (equal captured "error")))))

(ert-deftest zettel-workspace-test-error-persists-record-at-normal-verbosity ()
  "The persisted record is `normal' verbosity, so the durable sink keeps it."
  (let ((captured nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-message) #'ignore)
              ((symbol-function 'zettel-workspace--emit-log-record)
               (lambda (_ws _level verbosity _fmt _args &rest _options)
                 (setq captured verbosity))))
      (zettel-workspace--error nil "boom")
      (should (equal captured "normal")))))

(ert-deftest zettel-workspace-test-error-record-clears-default-file-threshold ()
  "An error record persists under the default `zettel-workspace-log-file-level'."
  (should (zettel-workspace--log-record-persists-p "error" "normal")))

(ert-deftest zettel-workspace-test-error-record-clears-default-buffer-threshold ()
  "An error record displays under the default `zettel-workspace-log-buffer-level'."
  (should (zettel-workspace--log-record-displays-p "error" "normal")))

;;;; ---- Tests: runtime log-verbosity controls ----

(ert-deftest zettel-workspace-test-log-level-environment-accepts-the-shared-vocabulary ()
  "The process switch accepts every contract level inside a window, and defaults to
info."
  (dolist (case '((nil . info)
                  ("debug" . debug)
                  ("info" . info)
                  ("warn" . warn)
                  ("error" . error)))
    ;; Arrange
    (let ((process-environment (copy-sequence process-environment))
          (zettel-workspace--log-level-clock (lambda () 1000000)))
      (setenv "ZETTEL_LOG_LEVEL" (car case))
      (setenv "ZETTEL_LOG_LEVEL_UNTIL" "1000300")
      ;; Act / Assert
      (should (eq (zettel-workspace--log-level-from-environment) (cdr case))))))

(ert-deftest zettel-workspace-test-log-level-environment-rejects-an-unknown-value ()
  "A misspelled process threshold aborts instead of changing log volume."
  ;; Arrange
  (let ((process-environment (copy-sequence process-environment)))
    (setenv "ZETTEL_LOG_LEVEL" "verbose")
    ;; Act / Assert
    (should-error (zettel-workspace--log-level-from-environment) :type 'error)))

(ert-deftest zettel-workspace-test-toggle-debug-turns-visibility-on ()
  "`zettel-workspace-toggle-debug' turns *Messages* visibility on from nil."
  (cl-letf (((symbol-function 'message) #'ignore))
    (let ((zettel-debug nil))
      (zettel-workspace-toggle-debug)
      (should (eq zettel-debug t)))))

(ert-deftest zettel-workspace-test-toggle-debug-turns-visibility-off ()
  "`zettel-workspace-toggle-debug' turns visibility back off from t."
  (cl-letf (((symbol-function 'message) #'ignore))
    (let ((zettel-debug t))
      (zettel-workspace-toggle-debug)
      (should (eq zettel-debug nil)))))

(ert-deftest zettel-workspace-test-toggle-debug-prefix-selects-verbose ()
  "With a prefix argument the toggle selects the verbose rung."
  (cl-letf (((symbol-function 'message) #'ignore))
    (let ((zettel-debug nil))
      (zettel-workspace-toggle-debug t)
      (should (eq zettel-debug 'verbose)))))

(ert-deftest zettel-workspace-test-toggle-debug-prefix-clears-verbose ()
  "With a prefix argument the toggle clears an existing verbose setting."
  (cl-letf (((symbol-function 'message) #'ignore))
    (let ((zettel-debug 'verbose))
      (zettel-workspace-toggle-debug t)
      (should (eq zettel-debug nil)))))

(ert-deftest zettel-workspace-test-toggle-debug-leaves-the-file-level-alone ()
  "The visibility toggle does not touch durable log volume."
  (cl-letf (((symbol-function 'message) #'ignore))
    (let ((zettel-debug nil)
          (zettel-workspace-log-file-level 'debug))
      (zettel-workspace-toggle-debug)
      (should (eq zettel-workspace-log-file-level 'debug)))))

(ert-deftest zettel-workspace-test-toggle-debug-is-interactive ()
  "`zettel-workspace-toggle-debug' is a user-facing command."
  (should (commandp 'zettel-workspace-toggle-debug)))

(ert-deftest zettel-workspace-test-set-log-file-level-sets-the-threshold ()
  "`zettel-workspace-set-log-file-level' sets the durable threshold."
  (cl-letf (((symbol-function 'message) #'ignore))
    (let ((zettel-workspace-log-file-level 'debug))
      (zettel-workspace-set-log-file-level 'warn)
      (should (eq zettel-workspace-log-file-level 'warn)))))

(ert-deftest zettel-workspace-test-set-log-file-level-rejects-an-unknown-level ()
  "An unknown level is refused rather than silently installed."
  (cl-letf (((symbol-function 'message) #'ignore))
    (let ((zettel-workspace-log-file-level 'debug))
      (should-error (zettel-workspace-set-log-file-level 'chatty) :type 'error)
      (should (eq zettel-workspace-log-file-level 'debug)))))

(ert-deftest zettel-workspace-test-set-log-file-level-rejects-verbose-as-a-level ()
  "Verbose is a record class, not a value in the shared level vocabulary."
  (cl-letf (((symbol-function 'message) #'ignore))
    ;; Arrange
    (let ((zettel-workspace-log-file-level 'info))
      ;; Act / Assert
      (should-error (zettel-workspace-set-log-file-level 'verbose) :type 'error)
      (should (eq zettel-workspace-log-file-level 'info)))))

(ert-deftest zettel-workspace-test-set-log-file-level-leaves-debug-visibility-alone ()
  "Changing durable volume does not change *Messages* visibility."
  (cl-letf (((symbol-function 'message) #'ignore))
    (let ((zettel-workspace-log-file-level 'debug)
          (zettel-debug nil))
      (zettel-workspace-set-log-file-level 'error)
      (should (eq zettel-debug nil)))))

(ert-deftest zettel-workspace-test-set-log-file-level-is-interactive ()
  "`zettel-workspace-set-log-file-level' is a user-facing command."
  (should (commandp 'zettel-workspace-set-log-file-level)))

(ert-deftest zettel-workspace-test-toggle-verbose-to-disk-turns-it-on ()
  "The verbose-to-disk toggle lowers the durable threshold to debug."
  (cl-letf (((symbol-function 'message) #'ignore))
    (let ((zettel-workspace-log-file-level 'info))
      (zettel-workspace-toggle-verbose-to-disk)
      (should (eq zettel-workspace-log-file-level 'debug)))))

(ert-deftest zettel-workspace-test-toggle-verbose-to-disk-turns-it-off ()
  "The verbose-to-disk toggle restores info from debug."
  (cl-letf (((symbol-function 'message) #'ignore))
    (let ((zettel-workspace-log-file-level 'debug))
      (zettel-workspace-toggle-verbose-to-disk)
      (should (eq zettel-workspace-log-file-level 'info)))))

(ert-deftest zettel-workspace-test-toggle-verbose-to-disk-from-a-quieter-rung-goes-debug ()
  "From a rung above debug the toggle still enables debug persistence."
  (cl-letf (((symbol-function 'message) #'ignore))
    (let ((zettel-workspace-log-file-level 'warn))
      (zettel-workspace-toggle-verbose-to-disk)
      (should (eq zettel-workspace-log-file-level 'debug)))))

(ert-deftest zettel-workspace-test-toggle-verbose-to-disk-leaves-the-buffer-level-alone ()
  "The verbose-to-disk toggle affects the FILE only, not the log buffers."
  (cl-letf (((symbol-function 'message) #'ignore))
    (let ((zettel-workspace-log-file-level 'debug)
          (zettel-workspace-log-buffer-level 'info))
      (zettel-workspace-toggle-verbose-to-disk)
      (should (eq zettel-workspace-log-buffer-level 'info)))))

(ert-deftest zettel-workspace-test-toggle-verbose-to-disk-is-interactive ()
  "`zettel-workspace-toggle-verbose-to-disk' is a user-facing command."
  (should (commandp 'zettel-workspace-toggle-verbose-to-disk)))

;;;; ---- Tests: state-dir / state-file ----

(ert-deftest zettel-workspace-test-state-dir-uses-env-override ()
  "state-dir honors the ZETTEL_STATE_DIR override when set."
  (let ((process-environment (cons "ZETTEL_STATE_DIR=/tmp/statetest" process-environment)))
    (should (equal (zettel-workspace--global-state-dir)
                   (file-name-as-directory (expand-file-name "/tmp/statetest"))))))

(ert-deftest zettel-workspace-test-state-dir-falls-back-to-claude-emacs ()
  "state-dir falls back to ~/.claude-emacs/ when the override is unset."
  ;; A bare \"ZETTEL_STATE_DIR\" entry (no =) makes getenv return nil.
  (let ((process-environment (cons "ZETTEL_STATE_DIR" process-environment)))
    (should (equal (zettel-workspace--global-state-dir)
                   (file-name-as-directory (expand-file-name "~/.claude-emacs"))))))

(ert-deftest zettel-workspace-test-state-file-joins-under-state-dir ()
  "state-file returns RELATIVE joined under state-dir."
  (let ((process-environment (cons "ZETTEL_STATE_DIR=/tmp/statetest" process-environment)))
    (should (equal (zettel-workspace--global-state-file "x.el")
                   (expand-file-name "/tmp/statetest/x.el")))))

(ert-deftest zettel-workspace-test-state-file-empty-relative-yields-state-dir ()
  "An empty RELATIVE yields the state dir itself (used by the flatten migration)."
  (let ((process-environment (cons "ZETTEL_STATE_DIR=/tmp/statetest" process-environment)))
    (should (equal (zettel-workspace--global-state-file "")
                   (expand-file-name "/tmp/statetest")))))

;;;; ---- Tests: atomic file writes ----

(defmacro zettel-workspace-test--with-atomic-dir (var &rest body)
  "Run BODY with VAR naming a fresh temporary directory, removed afterwards."
  (declare (indent 1))
  `(zettel-workspace-test--with-temp-dir ,var "atomic-write-" ,@body))

(defun zettel-workspace-test--atomic-dir-files (dir)
  "Return every entry of DIR but `.' and `..', hidden ones included."
  (directory-files dir nil directory-files-no-dot-files-regexp))

(ert-deftest zettel-workspace-test-write-file-atomically-writes-and-returns-the-file ()
  "The text lands in FILE, whose absolute path is returned."
  (zettel-workspace-test--with-atomic-dir dir
    ;; Arrange.
    (let ((file (expand-file-name "f.txt" dir)))
      ;; Act.
      (let ((returned (zettel-workspace--write-file-atomically file "body")))
        ;; Assert.
        (should (equal returned file))
        (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string)) "body"))))))

(ert-deftest zettel-workspace-test-write-file-atomically-creates-the-parent-directory ()
  "A missing parent directory is created."
  (zettel-workspace-test--with-atomic-dir dir
    ;; Arrange.
    (let ((file (expand-file-name "a/b/f.txt" dir)))
      ;; Act.
      (zettel-workspace--write-file-atomically file "body")
      ;; Assert.
      (should (file-exists-p file)))))

(ert-deftest zettel-workspace-test-write-file-atomically-replaces-an-existing-file ()
  "An existing FILE is replaced whole."
  (zettel-workspace-test--with-atomic-dir dir
    ;; Arrange.
    (let ((file (expand-file-name "f.txt" dir)))
      (zettel-workspace--write-file-atomically file "a much longer first body")
      ;; Act.
      (zettel-workspace--write-file-atomically file "short")
      ;; Assert.
      (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string)) "short")))))

(ert-deftest zettel-workspace-test-write-file-atomically-leaves-no-temporary ()
  "A successful write leaves FILE alone in its directory."
  (zettel-workspace-test--with-atomic-dir dir
    ;; Act.
    (zettel-workspace--write-file-atomically (expand-file-name "f.txt" dir) "body")
    ;; Assert.
    (should (equal (zettel-workspace-test--atomic-dir-files dir) '("f.txt")))))

(ert-deftest zettel-workspace-test-write-file-atomically-writes-utf-8 ()
  "Non-ASCII text is written as UTF-8 bytes."
  (zettel-workspace-test--with-atomic-dir dir
    ;; Arrange.
    (let ((file (expand-file-name "f.txt" dir)))
      ;; Act.
      (zettel-workspace--write-file-atomically file "caf\u00e9")
      ;; Assert.
      (should (equal (with-temp-buffer
                       (set-buffer-multibyte nil)
                       (insert-file-contents-literally file)
                       (buffer-string))
                     (encode-coding-string "caf\u00e9" 'utf-8))))))

(ert-deftest zettel-workspace-test-write-file-atomically-writes-binary-bytes-as-they-are ()
  "BINARY writes a unibyte string's bytes with no encoding."
  (zettel-workspace-test--with-atomic-dir dir
    ;; Arrange.
    (let ((file (expand-file-name "f.png" dir))
          (bytes (unibyte-string #x89 #x50 #x4e #x47 #x00 #xff #xe9)))
      ;; Act.
      (zettel-workspace--write-file-atomically file bytes t)
      ;; Assert.
      (should (equal (with-temp-buffer
                       (set-buffer-multibyte nil)
                       (insert-file-contents-literally file)
                       (buffer-string))
                     bytes)))))

(ert-deftest zettel-workspace-test-write-file-atomically-failure-keeps-previous-contents ()
  "A write failing before its rename keeps FILE whole, removes the temporary, and
re-signals."
  (zettel-workspace-test--with-atomic-dir dir
    ;; Arrange.
    (let ((file (expand-file-name "f.txt" dir)))
      (zettel-workspace--write-file-atomically file "before")
      (cl-letf (((symbol-function 'rename-file)
                 (lambda (&rest _) (signal 'file-error '("rename refused")))))
        ;; Act.
        (should-error (zettel-workspace--write-file-atomically file "after") :type 'file-error))
      ;; Assert.
      (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string)) "before"))
      (should (equal (zettel-workspace-test--atomic-dir-files dir) '("f.txt"))))))

;;;; ---- Tests: legacy-state migration ----

(ert-deftest zettel-workspace-test-migrate-moves-legacy-when-new-absent ()
  "Migration moves a legacy dir to its new location when new is absent."
  (let* ((tmp (make-temp-file "migtest-" t))
         (legacy (expand-file-name "legacy" tmp))
         (process-environment (cons (format "ZETTEL_STATE_DIR=%s" (expand-file-name "state" tmp))
                                    process-environment))
         (zettel-workspace--legacy-state-migrations (list (cons legacy "emacs"))))
    (unwind-protect
        (progn
          (make-directory legacy t)
          (with-temp-file (expand-file-name "f.el" legacy) (insert "data"))
          (zettel-workspace--migrate-legacy-state)
          (should-not (file-exists-p legacy))
          (should (file-exists-p (zettel-workspace--global-state-file "emacs/f.el"))))
      (delete-directory tmp t))))

(ert-deftest zettel-workspace-test-migrate-skips-when-new-exists ()
  "Migration never overwrites an existing new-location path."
  (let* ((tmp (make-temp-file "migtest2-" t))
         (legacy (expand-file-name "legacy" tmp))
         (process-environment (cons (format "ZETTEL_STATE_DIR=%s" (expand-file-name "state" tmp))
                                    process-environment))
         (zettel-workspace--legacy-state-migrations (list (cons legacy "emacs"))))
    (unwind-protect
        (progn
          (make-directory legacy t)
          (with-temp-file (expand-file-name "old.el" legacy) (insert "old"))
          (make-directory (zettel-workspace--global-state-file "emacs") t)
          (with-temp-file (zettel-workspace--global-state-file "emacs/new.el") (insert "new"))
          (zettel-workspace--migrate-legacy-state)
          (should (file-exists-p (expand-file-name "old.el" legacy)))
          (should-not (file-exists-p (zettel-workspace--global-state-file "emacs/old.el")))
          (should (file-exists-p (zettel-workspace--global-state-file "emacs/new.el"))))
      (delete-directory tmp t))))

(ert-deftest zettel-workspace-test-migrate-noop-when-legacy-absent ()
  "Migration is a no-op when the legacy path does not exist."
  (let* ((tmp (make-temp-file "migtest3-" t))
         (legacy (expand-file-name "nonexistent" tmp))
         (process-environment (cons (format "ZETTEL_STATE_DIR=%s" (expand-file-name "state" tmp))
                                    process-environment))
         (zettel-workspace--legacy-state-migrations (list (cons legacy "emacs"))))
    (unwind-protect
        (progn
          (zettel-workspace--migrate-legacy-state)
          (should-not (file-exists-p (zettel-workspace--global-state-file "emacs"))))
      (delete-directory tmp t))))

;;;; ---- Tests: log-to-file ----

(ert-deftest zettel-workspace-test-default-log-directory-uses-os-temp-root-and-uid ()
  "The default log directory should be UID-qualified under the OS temp root."
  (let* ((tmpdir (make-temp-file "test-log-root-" t))
         (temporary-file-directory (file-name-as-directory tmpdir)))
    (unwind-protect
        (should
         (equal (zettel-workspace--default-log-directory)
                (file-name-as-directory
                 (expand-file-name (format "doom-zettel-%d" (user-uid))
                                   temporary-file-directory))))
      (delete-directory tmpdir t))))

(ert-deftest zettel-workspace-test-default-log-directory-rejects-invalid-temp-root ()
  "The default log resolver should fail loudly without an absolute temp root."
  (dolist (bad-root '(nil "" "relative/tmp"))
    (let ((temporary-file-directory bad-root))
      (should-error (zettel-workspace--default-log-directory) :type 'error))))

(ert-deftest zettel-workspace-test-normalize-log-file-name-redirects-retired-default ()
  "A reload should redirect the retired default without moving its file."
  (should
   (equal (zettel-workspace--normalize-log-file-name
           zettel-workspace--retired-state-log-file-name)
          zettel-workspace--default-log-file-name)))

(ert-deftest zettel-workspace-test-default-log-file-name-is-the-durable-central-sink ()
  "The central sink lives in the state root's `logs/', beside the daemon's
own run log, never in the OS temporary root the system may sweep."
  ;; Arrange / Act / Assert.
  (should (equal zettel-workspace--default-log-file-name
                 (expand-file-name "logs/emacs.central.log"
                                   (zettel-workspace--global-state-dir)))))

(ert-deftest zettel-workspace-test-normalize-log-file-name-redirects-retired-temp-default ()
  "A reload redirects the retired OS-temporary default to the durable sink."
  ;; Arrange / Act / Assert.
  (should
   (equal (zettel-workspace--normalize-log-file-name
           zettel-workspace--retired-temp-log-file-name)
          zettel-workspace--default-log-file-name)))

(ert-deftest zettel-workspace-test-logfile-path-creates-the-state-logs-directory ()
  "The durable central sink's directory is created on demand."
  ;; Arrange.
  (let* ((state (make-temp-file "test-log-state-" t))
         (process-environment (cons (concat zettel-workspace--state-dir-env "=" state)
                                    process-environment))
         (zettel-workspace-log-file-name
          (expand-file-name "logs/emacs.central.log" state)))
    (unwind-protect
        (progn
          ;; Act.
          (zettel-workspace--logfile-path)
          ;; Assert.
          (should (file-directory-p (expand-file-name "logs" state))))
      (delete-directory state t))))

(ert-deftest zettel-workspace-test-logfile-path-rejects-a-symlinked-state-logs-directory ()
  "The state `logs/' holding the central sink is never followed through a symlink."
  ;; Arrange.
  (let* ((state (make-temp-file "test-log-state-" t))
         (process-environment (cons (concat zettel-workspace--state-dir-env "=" state)
                                    process-environment))
         (elsewhere (expand-file-name "elsewhere" state))
         (zettel-workspace-log-file-name
          (expand-file-name "logs/emacs.central.log" state)))
    (unwind-protect
        (progn
          (make-directory elsewhere)
          (make-symbolic-link elsewhere (expand-file-name "logs" state))
          ;; Act / Assert.
          (should-error (zettel-workspace--logfile-path) :type 'error))
      (delete-directory state t))))

(ert-deftest zettel-workspace-test-normalize-log-file-name-preserves-explicit-path ()
  "An explicitly different logfile path should remain untouched."
  (let ((custom "/tmp/zettel-workspace-explicit-test.log"))
    (should (equal (zettel-workspace--normalize-log-file-name custom) custom))))

(ert-deftest zettel-workspace-test-logfile-path-returns-private-temp-path ()
  "`zettel-workspace--logfile-path' should create the private default temp
directory."
  (let* ((tmpdir (make-temp-file "test-log-root-" t))
         (temporary-file-directory (file-name-as-directory tmpdir))
         (expected-dir (zettel-workspace--default-log-directory))
         (zettel-workspace-log-file-name
          (expand-file-name "doom-zettel.log" expected-dir))
         (zettel-workspace--validated-private-log-directories
          (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (should (equal (zettel-workspace--logfile-path)
                         (expand-file-name "doom-zettel.log" expected-dir)))
          (should (file-directory-p expected-dir))
          (should (= (logand (file-modes expected-dir) #o777) #o700))
          (should (gethash expected-dir
                           zettel-workspace--validated-private-log-directories)))
      (delete-directory tmpdir t))))

(ert-deftest zettel-workspace-test-logfile-path-revalidates-recreated-temp-directory ()
  "Deleting the private directory should evict and rebuild its validation."
  (let* ((tmpdir (make-temp-file "test-log-root-" t))
         (temporary-file-directory (file-name-as-directory tmpdir))
         (expected-dir (zettel-workspace--default-log-directory))
         (zettel-workspace-log-file-name
          (expand-file-name "doom-zettel.log" expected-dir))
         (zettel-workspace--validated-private-log-directories
          (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (zettel-workspace--logfile-path)
          (delete-directory expected-dir)
          (should (gethash expected-dir
                           zettel-workspace--validated-private-log-directories))
          (zettel-workspace--logfile-path)
          (should (file-directory-p expected-dir))
          (should (= (logand (file-modes expected-dir) #o777) #o700))
          (should (gethash expected-dir
                           zettel-workspace--validated-private-log-directories)))
      (delete-directory tmpdir t))))

(ert-deftest zettel-workspace-test-logfile-path-rejects-symlinked-temp-directory ()
  "The private temporary log directory must not be a symlink."
  (let* ((tmpdir (make-temp-file "test-log-root-" t))
         (temporary-file-directory (file-name-as-directory tmpdir))
         (target (expand-file-name "target" tmpdir))
         (expected-dir (zettel-workspace--default-log-directory))
         (zettel-workspace-log-file-name
          (expand-file-name "doom-zettel.log" expected-dir))
         (zettel-workspace--validated-private-log-directories
          (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (make-directory target)
          (make-symbolic-link target (directory-file-name expected-dir))
          (should-error (zettel-workspace--logfile-path) :type 'error))
      (delete-directory tmpdir t))))

(ert-deftest zettel-workspace-test-logfile-path-honors-defcustom ()
  "`zettel-workspace--logfile-path' should expand `zettel-workspace-log-file-name'."
  (let* ((tmpdir (make-temp-file "test-logpath-" t))
         (custom-path (expand-file-name "sub/custom.log" tmpdir))
         (zettel-workspace-log-file-name custom-path))
    (unwind-protect
        (should (equal (zettel-workspace--logfile-path) custom-path))
      (delete-directory tmpdir t))))

(ert-deftest zettel-workspace-test-do-log-to-file-writes-when-enabled ()
  "`zettel-workspace--do-log-to-file' should append text to the logfile."
  (let* ((tmpdir (make-temp-file "test-log-" t))
         (logpath (expand-file-name ".zettel.log" tmpdir))
         (zettel-workspace-log-to-file t))
    (unwind-protect
        (cl-letf (((symbol-function 'zettel-workspace--logfile-path) (lambda () logpath)))
          (zettel-workspace--do-log-to-file "first line" "info")
          (zettel-workspace--do-log-to-file "second line" "info")
          (should (= (logand (file-modes logpath) #o777) #o600))
          (let ((contents (with-temp-buffer
                            (insert-file-contents logpath)
                            (buffer-string))))
            (should (string-match-p "first line" contents))
            (should (string-match-p "second line" contents))))
      (delete-directory tmpdir t))))

(ert-deftest zettel-workspace-test-do-log-to-file-skips-when-disabled ()
  "`zettel-workspace--do-log-to-file' should not write when
`zettel-workspace-log-to-file' is nil."
  (let* ((tmpdir (make-temp-file "test-log-" t))
         (logpath (expand-file-name ".zettel.log" tmpdir))
         (zettel-workspace-log-to-file nil))
    (unwind-protect
        (cl-letf (((symbol-function 'zettel-workspace--logfile-path) (lambda () logpath)))
          (zettel-workspace--do-log-to-file "should not appear" "info")
          (should-not (file-exists-p logpath)))
      (delete-directory tmpdir t))))

(ert-deftest zettel-workspace-test-do-log-writes-jsonl-to-global-file ()
  "A nil-WS log record uses the global sink and is valid JSONL."
  (let* ((tmpdir (make-temp-file "test-log-" t))
         (logpath (expand-file-name ".zettel.log" tmpdir))
         (zettel-workspace-log-to-file t)
         (zettel-debug t))
    (unwind-protect
        (cl-letf (((symbol-function 'zettel-workspace--logfile-path) (lambda () logpath))
                  ((symbol-function 'message) (lambda (&rest _args) nil)))
          (zettel-workspace--log nil "hello {value}" :value "world")
          (let ((contents (with-temp-buffer
                            (insert-file-contents logpath)
                            (buffer-string))))
            (let ((record (json-parse-string contents :object-type 'alist)))
              (should (equal (alist-get 'runtime record) "emacs"))
              (should (equal (alist-get 'message record) "hello world"))
              (should (numberp (alist-get 'pid record)))
              (should (equal (alist-get 'verbosity record) "normal")))))
      (delete-directory tmpdir t))))

(ert-deftest zettel-workspace-test-log-record-json-carries-site-template-and-named-values ()
  "A record names its site and template, and holds each named value in context."
  ;; Arrange
  (let* ((message (zettel-workspace--log-msg "elisp.test.opened ws={ws} rows={rows} dir={dir}"
                                       :ws "alpha" :rows 3 :dir (prin1-to-string "/a b")))
         (site (car message)))
    ;; Act
    (let ((record (json-parse-string
                   (zettel-workspace--log-record nil "info" "normal" site (cdr message))
                   :object-type 'alist)))
      ;; Assert
      (should (equal (list (alist-get 'site record)
                           (alist-get 'template record)
                           (alist-get 'message record)
                           (alist-get 'operation record)
                           (alist-get 'context record))
                     (list (zettel-workspace-log-site-key
                            "emacs" "zettel-workspace-test-log-record-json-carries-site-template-and-named-values"
                            "elisp.test.opened ws={ws} rows={rows} dir={dir}")
                           "elisp.test.opened ws={ws} rows={rows} dir={dir}"
                           "elisp.test.opened ws=alpha rows=3 dir=\"/a b\""
                           "zettel.elisp-test-opened-ws-s-rows-s-dir-s"
                           '((ws . "alpha") (rows . 3) (dir . "\"/a b\""))))))))

(ert-deftest zettel-workspace-test-log-record-tag-heads-the-message-not-the-template ()
  "A severity tag heads the message; the template and operation stay the site's."
  ;; Arrange
  (let ((message (zettel-workspace--log-msg "elisp.test.failed n={n}" :n 1)))
    ;; Act
    (let ((record (json-parse-string
                   (zettel-workspace--log-record nil "warn" "normal" (car message) (cdr message)
                                           nil "WARNING: ")
                   :object-type 'alist)))
      ;; Assert
      (should (equal (list (alist-get 'message record) (alist-get 'template record)
                           (alist-get 'operation record))
                     '("WARNING: elisp.test.failed n=1" "elisp.test.failed n={n}"
                       "zettel.elisp-test-failed-n-s"))))))

(ert-deftest zettel-workspace-test-log-operation-normalizes-format-template ()
  "Operation names are stable slugs derived from format templates alone."
  (should (equal (zettel-workspace--log-operation "Started request %s: %d")
                 "zettel.started-request-s-d"))
  (should (equal (zettel-workspace--log-operation "punctuation ///")
                 "zettel.punctuation"))
  (should (equal (zettel-workspace--log-operation "") "zettel.log")))

(ert-deftest zettel-workspace-test-do-log-to-file-signals-write-error ()
  "A sink failure is loud because persistence cannot silently degrade."
  (let ((zettel-workspace-log-to-file t))
    (cl-letf (((symbol-function 'zettel-workspace--logfile-path)
               (lambda () "/nonexistent/dir/impossible.log")))
      (should-error (zettel-workspace--do-log-to-file "test" "info")))))

;;;; ---- Tests: JSONL workspace logging contract ----

;;;; A record is bounded at its writer

(ert-deftest zettel-workspace-test-log-record-within-the-bound-is-written-as-is ()
  "A record within `zettel-workspace-log-record-max-bytes' keeps its level and
text."
  ;; Act
  (let ((record (json-parse-string
                 (let ((message (zettel-workspace--log-msg "elisp.test.small value={value}" :value "v")))
                   (zettel-workspace--log-record nil "info" "normal" (car message) (cdr message)))
                 :object-type 'alist)))
    ;; Assert
    (should (equal (alist-get 'level record) "info"))
    (should (equal (alist-get 'message record) "elisp.test.small value=v"))
    (should-not (alist-get 'oversize_bytes (alist-get 'context record)))))

(ert-deftest zettel-workspace-test-log-record-past-the-bound-is-cut-to-it ()
  "A record past the bound is written within it."
  ;; Arrange
  (let ((zettel-workspace-log-record-max-bytes 16384)
        (big (make-string 100000 ?x)))
    ;; Act
    (let ((line (let ((message (zettel-workspace--log-msg "elisp.test.big body={body}" :body big)))
                  (zettel-workspace--log-record nil "info" "normal" (car message) (cdr message)))))
      ;; Assert
      (should (<= (string-bytes line) zettel-workspace-log-record-max-bytes)))))

(ert-deftest zettel-workspace-test-log-record-past-the-bound-is-an-error-naming-its-size ()
  "A cut record is raised to ERROR and names its full size and operation."
  ;; Arrange
  (let ((zettel-workspace-log-record-max-bytes 16384)
        (big (make-string 100000 ?x)))
    ;; Act
    (let* ((message (zettel-workspace--log-msg "elisp.test.big body={body}" :body big))
           (full (string-bytes (let ((zettel-workspace-log-record-max-bytes most-positive-fixnum))
                                 (zettel-workspace--log-record nil "info" "normal" (car message) (cdr message)))))
           (record (json-parse-string
                    (zettel-workspace--log-record nil "info" "normal" (car message) (cdr message))
                    :object-type 'alist)))
      ;; Assert
      (should (equal (alist-get 'level record) "error"))
      (should (equal (alist-get 'oversize_bytes (alist-get 'context record)) full))
      (should (string-match-p "\\`elisp.test.big body=x+ \\[[0-9]+ more characters not logged\\]\\'"
                              (alist-get 'message record))))))

(ert-deftest zettel-workspace-test-log-record-past-the-bound-cuts-each-named-value ()
  "A cut record keeps an excerpt of each string value its context carries, other
values whole."
  ;; Arrange
  (let* ((zettel-workspace-log-record-max-bytes 16384)
         (message (zettel-workspace--log-msg "elisp.test.big body={body} n={n}"
                                       :body (make-string 100000 ?x) :n 3)))
    ;; Act
    (let ((context (alist-get 'context
                              (json-parse-string
                               (zettel-workspace--log-record nil "info" "normal" (car message) (cdr message))
                               :object-type 'alist))))
      ;; Assert
      (should (equal (alist-get 'body context)
                     (zettel-workspace--log-excerpt (make-string 100000 ?x))))
      (should (equal (alist-get 'n context) 3)))))

(ert-deftest zettel-workspace-test-log-record-cut-still-past-the-bound-signals ()
  "A record its cut cannot bring within the bound is an invariant breach."
  ;; Arrange: a bound below what a record's fixed fields alone take.
  (let ((zettel-workspace-log-record-max-bytes 64))
    ;; Act / Assert
    (let ((message (zettel-workspace--log-msg "elisp.test.big body={body}" :body (make-string 10000 ?x))))
      (should-error (zettel-workspace--log-record nil "info" "normal" (car message) (cdr message))))))

(ert-deftest zettel-workspace-test-log-excerpt-names-what-it-left-out ()
  "An excerpt keeps the head of a long text and names the characters cut."
  ;; Act
  (let ((cut (zettel-workspace--log-excerpt (make-string (+ zettel-workspace--log-oversize-excerpt-chars 10) ?y)))
        (kept (zettel-workspace--log-excerpt "short")))
    ;; Assert
    (should (equal kept "short"))
    (should (string-suffix-p " [10 more characters not logged]" cut))))

(ert-deftest zettel-workspace-test-log-excerpt-cuts-to-a-given-length ()
  "An excerpt cut to an explicit length keeps that many characters."
  ;; Act
  (let ((cut (zettel-workspace--log-excerpt "abcdefghij" 4)))
    ;; Assert
    (should (equal cut "abcd [6 more characters not logged]"))))

(defun zettel-workspace-test--workspace-log-record (ws)
  "Return the LAST JSONL record written to WS's durable Emacs log sink."
  (let ((target (plist-get (zettel-workspace--workspace-log-target-entry ws) :target)))
    (should target)
    (with-temp-buffer
      (insert-file-contents target)
      (goto-char (point-max))
      (skip-chars-backward "\n")
      (json-parse-string
       (buffer-substring (line-beginning-position) (point))
       :object-type 'alist))))

(ert-deftest zettel-workspace-test-log-workspace-record-is-jsonl-and-uses-external-target ()
  "Workspace logging writes the complete Emacs JSONL schema through a symlink."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-workspace-log-" t))
           (ws "json-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put ws :project-dir project)
            (zettel-workspace--ws-put ws :ref (list :id "0123456789abcdef" :dir project))
            (let ((zettel-workspace-log-to-file t))
              (cl-letf (((symbol-function 'message) #'ignore))
                (zettel-workspace--log ws "started request {value}" :value "r-1")))
            (let* ((canonical (expand-file-name ".claude/emacs/emacs.log" project))
                   (target (plist-get (zettel-workspace--workspace-log-target-entry ws) :target))
                   (record (with-temp-buffer
                             (insert-file-contents target)
                             (json-parse-string (buffer-string) :object-type 'alist))))
              (should (equal (file-symlink-p canonical) target))
              (should (string-prefix-p (file-truename temporary-file-directory)
                                       (file-truename target)))
              (dolist (field '("timestamp" "runtime" "pid" "level" "verbosity"
                               "operation" "message" "context" "workspace_dir" "workspace_id"))
                (should (assoc (intern field) record)))
              (should (equal (alist-get 'runtime record) "emacs"))
              (should (equal (alist-get 'message record) "started request r-1"))
              (should (equal (alist-get 'workspace_dir record)
                             (directory-file-name (file-truename project))))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-log-workspace-id-is-the-daemon-minted-id ()
  "After the roster push, `workspace_id' is the id the daemon minted."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-wsid-daemon-" t))
           (ws "daemon-id-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            ;; Arrange: the roster push writes the row's ref, which carries
            ;; the daemon's 16-hex workspace id.
            (zettel-workspace--ws-put ws :project-dir project)
            (zettel-workspace--ws-put ws :ref (list :id "fedcba9876543210" :dir project))
            ;; Act.
            (let ((zettel-workspace-log-to-file t))
              (cl-letf (((symbol-function 'message) #'ignore))
                (zettel-workspace--log ws "elisp.test.daemon-id probe")))
            ;; Assert.
            (let ((record (zettel-workspace-test--workspace-log-record ws)))
              (should (equal (alist-get 'workspace_id record) "fedcba9876543210"))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-log-workspace-id-absent-before-the-roster-push ()
  "Before the roster push the id is unknown, so the field is omitted.
Stamping the directory hash in its place would split one workspace into two
groups in a harvest grouped by `workspace_id'."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-wsid-preroster-" t))
           (ws "pre-roster-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            ;; Arrange: a registered workspace that no roster row has reached.
            (zettel-workspace--ws-put ws :project-dir project)
            ;; Act.
            (let ((zettel-workspace-log-to-file t))
              (cl-letf (((symbol-function 'message) #'ignore))
                (zettel-workspace--log ws "elisp.test.pre-roster probe")))
            ;; Assert.
            (let ((record (zettel-workspace-test--workspace-log-record ws)))
              (should-not (assoc 'workspace_id record))
              (should (equal (alist-get 'workspace_dir record)
                             (directory-file-name (file-truename project))))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-log-workspace-dir-hash-present-before-the-roster-push ()
  "The directory hash is derivable here, so it is stamped with no roster row."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-dirhash-preroster-" t))
           (ws "pre-roster-hash-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            ;; Arrange.
            (zettel-workspace--ws-put ws :project-dir project)
            ;; Act.
            (let ((zettel-workspace-log-to-file t))
              (cl-letf (((symbol-function 'message) #'ignore))
                (zettel-workspace--log ws "elisp.test.dirhash-pre probe")))
            ;; Assert.
            (let ((record (zettel-workspace-test--workspace-log-record ws)))
              (should (equal (alist-get 'workspace_dir_hash
                                        (alist-get 'context record))
                             (substring (md5 (directory-file-name
                                              (file-truename project)))
                                        0 zettel-workspace-workspace-dir-hash-length)))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-log-workspace-dir-hash-present-after-the-roster-push ()
  "The directory hash stays on the record once the daemon id is also known."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-dirhash-postroster-" t))
           (ws "post-roster-hash-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            ;; Arrange.
            (zettel-workspace--ws-put ws :project-dir project)
            (zettel-workspace--ws-put ws :ref (list :id "00112233445566aa" :dir project))
            ;; Act.
            (let ((zettel-workspace-log-to-file t))
              (cl-letf (((symbol-function 'message) #'ignore))
                (zettel-workspace--log ws "elisp.test.dirhash-post probe")))
            ;; Assert.
            (let ((record (zettel-workspace-test--workspace-log-record ws)))
              (should (equal (alist-get 'workspace_dir_hash
                                        (alist-get 'context record))
                             (substring (md5 (directory-file-name
                                              (file-truename project)))
                                        0 zettel-workspace-workspace-dir-hash-length)))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-log-sink-survives-the-roster-push ()
  "The roster push does not rebind the sink: one directory keeps one target.
The durable target is keyed by the DIRECTORY HASH precisely so a workspace's
pre-registration records and the rest of its records land in one file."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-sink-stable-" t))
           (ws "sink-stable-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            ;; Arrange: one record before the roster push.
            (zettel-workspace--ws-put ws :project-dir project)
            (let ((zettel-workspace-log-to-file t))
              (cl-letf (((symbol-function 'message) #'ignore))
                (zettel-workspace--log ws "elisp.test.sink-before probe")))
            (let ((before (plist-get (zettel-workspace--workspace-log-target-entry ws)
                                     :target)))
              ;; Act: the roster push arrives and a second record is written.
              (zettel-workspace--ws-put ws :ref (list :id "aabbccddeeff0011" :dir project))
              (let ((zettel-workspace-log-to-file t))
                (cl-letf (((symbol-function 'message) #'ignore))
                  (zettel-workspace--log ws "elisp.test.sink-after probe")))
              ;; Assert.
              (should (equal (plist-get (zettel-workspace--workspace-log-target-entry ws)
                                        :target)
                             before))
              (with-temp-buffer
                (insert-file-contents before)
                (should (string-match-p "elisp.test.sink-before probe" (buffer-string)))
                (should (string-match-p "elisp.test.sink-after probe" (buffer-string))))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-log-workspace-record-attributes-known-sessions ()
  "Workspace JSONL records expose both known session identifiers."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-identity-log-" t))
           (ws "identity-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put ws :project-dir project)
            (let ((zettel-workspace-log-to-file t))
              (cl-letf (((symbol-function 'message) #'ignore)
                        ((symbol-function 'zettel-workspace-host-session-id)
                         (lambda (_) "agent-session-1"))
                        ((symbol-function 'zettel-workspace-host--live)
                         (lambda (_) '(:vendor-info (:arm :claude :value (:session-id "claude-session-1"))))))
                (zettel-workspace--log ws "identity test")))
            (let* ((target (plist-get (zettel-workspace--workspace-log-target-entry ws) :target))
                   (record (with-temp-buffer
                             (insert-file-contents target)
                             (json-parse-string (buffer-string) :object-type 'alist))))
              (should (equal (alist-get 'zettel_session_id record)
                             "agent-session-1"))
              (should (equal (alist-get 'claude_session_id record) "claude-session-1"))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-log-record-carries-the-edge-request-id ()
  "A request edge's dynamic identity is serialized into its nested records."
  (zettel-workspace-test--with-temp-logfile path
    ;; Arrange
    (cl-letf (((symbol-function 'message) #'ignore))
      ;; Act
      (zettel-workspace--with-log-context
       zettel-workspace--global-log-scope "request-1"
       (lambda () (zettel-workspace--info nil "elisp.roster.push: correlated")))
      ;; Assert
      (let ((record (json-parse-string (zettel-workspace-test--read-file path)
                                       :object-type 'alist)))
        (should (equal (alist-get 'request_id record) "request-1"))))))

(ert-deftest zettel-workspace-test-log-session-identity-does-not-reenter-persistence ()
  "Resolving a session identity while logging produces exactly one record."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-nonrecursive-log-" t))
           (ws "nonrecursive-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal))
           (original-builder (symbol-function 'zettel-workspace--log-record))
           (builder-calls 0))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put ws :project-dir project)
            (zettel-workspace--ws-put ws :active-env :bare-metal)
            (zettel-workspace--ws-put ws :bare-metal
                                (make-zettel-workspace-instantiation :session-id "claude-session-1"))
            (let ((zettel-workspace-log-to-file t))
              (cl-letf (((symbol-function 'zettel-workspace--log-record)
                         (lambda (&rest args)
                           (cl-incf builder-calls)
                           (apply original-builder args))))
                (zettel-workspace--log ws "one record")
                (should (= builder-calls 1)))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-log-workspace-record-omits-missing-session-identities ()
  "An absent durable conversation id is not serialized as a null field."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-missing-identity-" t))
           (ws "missing-identity-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put ws :project-dir project)
            (let ((zettel-workspace-log-to-file t))
              (zettel-workspace--log ws "missing identities"))
            (let* ((target (plist-get (zettel-workspace--workspace-log-target-entry ws) :target))
                   (record (with-temp-buffer
                             (insert-file-contents target)
                             (json-parse-string (buffer-string) :object-type 'alist))))
              (should-not (assoc 'claude_session_id record))
              (should-not (assoc 'zettel_session_id record))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-log-workspace-invalid-session-identity-fails-before-write ()
  "Malformed workspace identity aborts logging without creating a target."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-invalid-identity-" t))
           (ws "invalid-identity-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put ws :project-dir project)
            (let ((zettel-workspace-log-to-file t))
              (cl-letf (((symbol-function 'zettel-workspace-host--live)
                         (lambda (_) '(:vendor-info (:arm :claude :value (:session-id 99))))))
                (should-error (zettel-workspace--log ws "invalid claude identity"))))
            (should-not (zettel-workspace--workspace-log-target-entry ws)))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-log-verbose-persists-with-terminal-visibility-disabled ()
  "Verbose records persist even when verbose terminal visibility is disabled."
  (let* ((dir (make-temp-file "zettel-workspace-verbose-log-" t))
         (path (expand-file-name "global.log" dir))
         (zettel-workspace-log-to-file t)
         (zettel-workspace-log-file-name path)
         (zettel-debug nil)
         ;; Opened so the assertion is about verbosity persisting independently
         ;; of `zettel-debug', not about the durable threshold's gate.
         (zettel-workspace-log-file-level 'debug)
         (message-called nil))
    (unwind-protect
        (cl-letf (((symbol-function 'message) (lambda (&rest _) (setq message-called t))))
          (zettel-workspace--log-verbose nil "timer tick")
          (let ((record (with-temp-buffer
                          (insert-file-contents path)
                          (json-parse-string (buffer-string) :object-type 'alist))))
            (should-not message-called)
            (should (equal (alist-get 'verbosity record) "verbose"))
            (should (equal (alist-get 'message record) "timer tick"))))
      (delete-directory dir t))))

(ert-deftest zettel-workspace-test-log-workspace-without-directory-records-a-central-fallback ()
  "A workspace that owns no sink announces the fallback, not a routing error."
  (zettel-workspace-test--with-clean-state
    (let* ((dir (make-temp-file "zettel-workspace-central-fallback-" t))
           (global (expand-file-name "global.log" dir))
           (zettel-workspace-log-to-file t)
           (zettel-workspace-log-file-name global)
           (zettel-workspace-log-file-level 'debug)
           (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
      (unwind-protect
          (cl-letf (((symbol-function 'display-warning) #'ignore))
            (zettel-workspace--log "missing-ws" "routed centrally")
            (should (file-exists-p global))
            (with-temp-buffer
              (insert-file-contents global)
              (should (string-match-p "log-central-fallback" (buffer-string)))))
        (delete-directory dir t)))))

(ert-deftest zettel-workspace-test-log-workspace-without-directory-records-no-routing-error ()
  "An unavailable directory is an ordinary outcome, never an error flood."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        ;; Act
        (cl-letf (((symbol-function 'display-warning) #'ignore))
          (dotimes (_ 5)
            (zettel-workspace--log "missing-ws" "routed centrally")))
        ;; Assert
        (with-temp-buffer
          (insert-file-contents path)
          (should-not (string-match-p "log-routing-error" (buffer-string))))))))

(ert-deftest zettel-workspace-test-log-workspace-without-directory-announces-the-fallback-once ()
  "The condition belongs to the workspace, so it is announced once."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        ;; Act
        (cl-letf (((symbol-function 'display-warning) #'ignore))
          (dotimes (_ 5)
            (zettel-workspace--log "missing-ws" "routed centrally")))
        ;; Assert
        (should (= 1 (seq-count
                      (lambda (record)
                        (string-match-p "log-central-fallback"
                                        (or (alist-get 'operation record) "")))
                      (zettel-workspace-test--log-records path))))))))


(ert-deftest zettel-workspace-test-workspace-log-replaces-hostile-canonical-symlink ()
  "A workspace-provided symlink is replaced without writing its target."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-hostile-link-" t))
           (foreign (make-temp-file "zettel-workspace-foreign-log-"))
           (canonical (expand-file-name ".claude/emacs/emacs.log" project))
           (ws "hostile-link")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (with-temp-file foreign (insert "foreign content\n"))
            (make-directory (file-name-directory canonical) t)
            (make-symbolic-link foreign canonical)
            (zettel-workspace--ws-put ws :project-dir project)
            (let ((zettel-workspace-log-to-file t))
              (cl-letf (((symbol-function 'message) #'ignore))
                (zettel-workspace--log ws "safe write")))
            (should (equal (with-temp-buffer (insert-file-contents foreign) (buffer-string))
                           "foreign content\n"))
            (should-not (equal (file-symlink-p canonical) foreign)))
        (delete-file foreign)
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-workspace-log-replaces-hostile-regular-file ()
  "A workspace-provided regular file is replaced rather than opened as a sink."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-hostile-file-" t))
           (canonical (expand-file-name ".claude/emacs/emacs.log" project))
           (ws "hostile-file")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (make-directory (file-name-directory canonical) t)
            (with-temp-file canonical (insert "hostile content\n"))
            (zettel-workspace--ws-put ws :project-dir project)
            (let ((zettel-workspace-log-to-file t))
              (cl-letf (((symbol-function 'message) #'ignore))
                (zettel-workspace--log ws "safe write")))
            (should (file-symlink-p canonical)))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-workspace-log-rejects-symlinked-claude-directory ()
  "A `.claude' symlink aborts before any external directory is modified."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-hostile-claude-" t))
           (external (make-temp-file "zettel-workspace-external-claude-" t))
           (ws "hostile-claude")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (make-symbolic-link external (expand-file-name ".claude" project))
            (zettel-workspace--ws-put ws :project-dir project)
            (let ((zettel-workspace-log-to-file t))
              (should-error (zettel-workspace--log ws "must fail")))
            (should-not (file-exists-p (expand-file-name "emacs/emacs.log" external)))
            (should-not (zettel-workspace--workspace-log-target-entry ws)))
        (delete-directory project t)
        (delete-directory external t)))))

(ert-deftest zettel-workspace-test-workspace-log-rejects-symlinked-emacs-directory ()
  "A `.claude/emacs' symlink aborts before any external directory is modified."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-hostile-emacs-" t))
           (external (make-temp-file "zettel-external-emacs-" t))
           (claude (expand-file-name ".claude" project))
           (ws "hostile-emacs")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (make-directory claude)
            (make-symbolic-link external (expand-file-name "emacs" claude))
            (zettel-workspace--ws-put ws :project-dir project)
            (let ((zettel-workspace-log-to-file t))
              (should-error (zettel-workspace--log ws "must fail")))
            (should-not (file-exists-p (expand-file-name "emacs.log" external)))
            (should-not (zettel-workspace--workspace-log-target-entry ws)))
        (delete-directory project t)
        (delete-directory external t)))))

(ert-deftest zettel-workspace-test-workspace-log-unsafe-parent-creates-no-target ()
  "Unsafe workspace components fail before creating an external target file."
  (zettel-workspace-test--with-clean-state
    (let* ((sandbox (make-temp-file "zettel-workspace-unsafe-target-sandbox-" t))
           ;; This assertion inventories every matching target in the temp
           ;; directory, so isolate it from concurrent test-all processes.
           (temporary-file-directory (file-name-as-directory sandbox))
           (project (make-temp-file "zettel-workspace-unsafe-target-" t))
           (external (make-temp-file "zettel-workspace-unsafe-external-" t))
           (ws "unsafe-no-target")
           (before (directory-files temporary-file-directory t "\\`zettel-emacs-"))
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (make-symbolic-link external (expand-file-name ".claude" project))
            (zettel-workspace--ws-put ws :project-dir project)
            (let ((zettel-workspace-log-to-file t))
              (should-error (zettel-workspace--log ws "must fail")))
            (should (equal before (directory-files temporary-file-directory t "\\`zettel-emacs-")))
            (should-not (file-exists-p (expand-file-name "emacs/emacs.log" external))))
        (delete-directory project t)
        (delete-directory external t)
        (delete-directory sandbox t)))))

(ert-deftest zettel-workspace-test-workspace-log-rebinds-to-a-fresh-target ()
  "Rebinding a WS forgets in-memory ownership and creates a fresh target."
  (zettel-workspace-test--with-clean-state
    (let* ((first (make-temp-file "zettel-workspace-first-project-" t))
           (second (make-temp-file "zettel-workspace-second-project-" t))
           (ws "rebound-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put ws :project-dir first)
            (let ((zettel-workspace-log-to-file t))
              (zettel-workspace--log ws "first"))
            (let ((target (plist-get (zettel-workspace--workspace-log-target-entry ws) :target)))
              (zettel-workspace--ws-put ws :project-dir second)
              (should-not (zettel-workspace--workspace-log-target-entry ws))
              (let ((zettel-workspace-log-to-file t))
                (zettel-workspace--log ws "second"))
              (let ((rebound (plist-get (zettel-workspace--workspace-log-target-entry ws) :target)))
                (should-not (equal target rebound))
                (should (file-symlink-p (expand-file-name ".claude/emacs/emacs.log" second))))))
        (delete-directory first t)
        (delete-directory second t)))))

(ert-deftest zettel-workspace-test-workspace-log-cleans-reserved-staging-path-on-link-failure ()
  "A failed staging symlink leaves neither a cache entry nor a staging file."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-staging-failure-" t))
           (ws "staging-failure")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put ws :project-dir project)
            (cl-letf (((symbol-function 'make-symbolic-link)
                       (lambda (&rest _) (error "simulated staging failure"))))
              (let ((zettel-workspace-log-to-file t))
                (should-error (zettel-workspace--log ws "must fail"))))
            (should-not (zettel-workspace--workspace-log-target-entry ws))
            (should-not (directory-files-recursively project "\\.emacs\\.log-link-")))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-workspace-log-rename-failure-cleans-target-and-staging ()
  "A failed atomic install leaves no target or staging artifact behind."
  (zettel-workspace-test--with-clean-state
    (let* ((sandbox (make-temp-file "zettel-workspace-rename-sandbox-" t))
           (temporary-file-directory (file-name-as-directory sandbox))
           (project (make-temp-file "zettel-workspace-rename-failure-" t))
           (ws "rename-failure")
           (before (directory-files temporary-file-directory t "\\`zettel-emacs-"))
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put ws :project-dir project)
            (cl-letf (((symbol-function 'rename-file)
                       (lambda (&rest _) (error "simulated rename failure"))))
              (let ((zettel-workspace-log-to-file t))
                (should-error (zettel-workspace--log ws "must fail"))))
            (should-not (zettel-workspace--workspace-log-target-entry ws))
            (should (equal before (directory-files temporary-file-directory t "\\`zettel-emacs-")))
            (should-not (directory-files-recursively project "\\.emacs\\.log-link-"))
            (should-not (file-exists-p (expand-file-name ".claude/emacs/emacs.log" project))))
        (delete-directory sandbox t)))))

(ert-deftest zettel-workspace-test-log-rotation-failure-is-visible-and-fatal ()
  "A generation-rotation failure emits the sink emergency and signals."
  ;; Arrange
  (let ((emergency nil))
    (zettel-workspace-test--with-temp-logfile path
      (let ((zettel-workspace-log-size-cap-bytes 1))
        (write-region "x" nil path)
        (cl-letf (((symbol-function 'zettel-workspace--log-rotate-generations)
                   (lambda (&rest _) (error "simulated rotation failure")))
                  ((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (setq emergency (apply #'format fmt args)))))
          ;; Act / Assert
          (should-error (zettel-workspace--do-log-to-file "record" "info"))
          (should (string-match-p "LOG SINK FAILURE" emergency)))))))

;;;; ---- Tests: dir-has-git-p ----

(ert-deftest zettel-workspace-test-dir-has-git-p-with-git-dir ()
  "dir-has-git-p should return non-nil for directory with .git subdirectory."
  (let ((tmpdir (make-temp-file "test-git-" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git" tmpdir) t)
          (should (zettel-workspace--dir-has-git-p tmpdir)))
      (delete-directory tmpdir t))))

(ert-deftest zettel-workspace-test-dir-has-git-p-with-git-file ()
  "dir-has-git-p should return non-nil for directory with .git file (worktree)."
  (let ((tmpdir (make-temp-file "test-git-" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name ".git" tmpdir)
            (insert "gitdir: /some/other/path"))
          (should (zettel-workspace--dir-has-git-p tmpdir)))
      (delete-directory tmpdir t))))

(ert-deftest zettel-workspace-test-dir-has-git-p-no-git ()
  "dir-has-git-p should return nil for directory without .git."
  (let ((tmpdir (make-temp-file "test-git-" t)))
    (unwind-protect
        (should-not (zettel-workspace--dir-has-git-p tmpdir))
      (delete-directory tmpdir t))))

(ert-deftest zettel-workspace-test-dir-has-git-p-nonexistent ()
  "dir-has-git-p should return nil for non-existent directory."
  (should-not (zettel-workspace--dir-has-git-p "/nonexistent/path/does/not/exist")))

(ert-deftest zettel-workspace-test-dir-has-git-p-nil ()
  "dir-has-git-p with nil should not error (expand-file-name handles nil)."
  ;; nil becomes default-directory; verify it doesn't crash.
  ;; No ignore-errors: if it signals, ERT correctly fails the test.
  (should (or (zettel-workspace--dir-has-git-p nil) t)))

(ert-deftest zettel-workspace-test-dir-has-git-p-empty-string ()
  "dir-has-git-p with empty string should not error."
  ;; No ignore-errors: if it signals, ERT correctly fails the test.
  (should (or (zettel-workspace--dir-has-git-p "") t)))

;;;; ---- Tests: git-string / git-string-quiet ----
;;
;; Intentionally none for the wrappers themselves.
;; `zettel-workspace--git-string' and `zettel-workspace--git-string-quiet' are
;; the external-boundary wrappers described by AGENTS.md "No External
;; Processes or External State in Tests".  Per that policy they are
;; not tested in isolation — testing them would require either
;; invoking real git (forbidden) or stubbing
;; `zettel-workspace--capture-process-output' (tautological).  Their
;; behavior is covered indirectly by the many callers that stub these
;; wrappers via `cl-letf'.
;;
;; The shared implementation, `zettel-workspace--capture-process-output',
;; IS tested below — it carries the worker-thread safety contract
;; (routes through `zettel-workspace--wait-for-process-exit' instead of
;; `shell-command-to-string') and the silent-on-timeout contract that
;; the quiet variants rely on, both of which are worth pinning.

;;;; ---- Tests: capture-process-output ----

(ert-deftest zettel-workspace-test-capture-process-output-returns-trimmed-buffer ()
  "On clean exit, `--capture-process-output' returns the stdout buffer's
contents with leading/trailing whitespace trimmed."
  (let ((captured-buf nil))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (let ((buf (plist-get args :buffer)))
                   (setq captured-buf buf)
                   (with-current-buffer buf
                     (insert "  trimmed result  \n"))
                   (list :fake-proc buf))))
              ((symbol-function 'set-process-query-on-exit-flag)
               (lambda (&rest _) nil))
              ((symbol-function 'set-process-sentinel)
               (lambda (&rest _) nil))
              ((symbol-function 'zettel-workspace--wait-for-process-exit)
               (lambda (&rest _) 0)))
      (should (equal (zettel-workspace--capture-process-output
                      "git" '("rev-parse" "HEAD"))
                     "trimmed result"))
      (should-not (buffer-live-p captured-buf)))))

(ert-deftest zettel-workspace-test-capture-process-output-returns-empty-on-timeout ()
  "On timeout, `--capture-process-output' returns an empty string.
This is load-bearing for the silent-failure contract of the `--quiet'
wrappers: init-time callers that may run outside a git repository
must not explode when git hangs or doesn't terminate in time."
  (cl-letf (((symbol-function 'make-process)
             (lambda (&rest args)
               (let ((buf (plist-get args :buffer)))
                 (with-current-buffer buf
                   (insert "partial output that should not be returned\n"))
                 (list :fake-proc buf))))
            ((symbol-function 'set-process-query-on-exit-flag)
             (lambda (&rest _) nil))
            ((symbol-function 'set-process-sentinel)
             (lambda (&rest _) nil))
            ((symbol-function 'zettel-workspace--wait-for-process-exit)
             (lambda (&rest _) 'timeout)))
    (should (equal (zettel-workspace--capture-process-output
                    "git" '("rev-parse" "HEAD"))
                   ""))))

(ert-deftest zettel-workspace-test-capture-process-output-logs-on-timeout ()
  "On timeout, `--capture-process-output' emits a log line naming the
stalled program and args so the otherwise-silent \"\" return leaves a
post-mortem breadcrumb."
  (let ((logged nil))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args) (list :fake-proc (plist-get args :buffer))))
              ((symbol-function 'set-process-query-on-exit-flag)
               (lambda (&rest _) nil))
              ((symbol-function 'set-process-sentinel)
               (lambda (&rest _) nil))
              ((symbol-function 'zettel-workspace--wait-for-process-exit)
               (lambda (&rest _) 'timeout))
              ((symbol-function 'zettel-workspace--emit-log)
               (lambda (_ws fmt &rest args)
                 (setq logged (zettel-workspace-log-site-render fmt args)))))
      (zettel-workspace--capture-process-output "git" '("fetch" "origin"))
      (should (string-match-p "TIMEOUT" logged))
      (should (string-match-p "git" logged))
      (should (string-match-p "fetch" logged)))))

;;;; ---- Tests: async-command terminal outcomes ----

(ert-deftest zettel-workspace-test-async-command-calls-callback-after-abnormal-exit ()
  "An abnormal exit is a completed command, not a silently dropped callback."
  (let ((buf nil)
        (callback-result nil)
        (zettel-workspace-log-to-file nil))
    (unwind-protect
        (progn
          (setq buf (generate-new-buffer " *zettel-workspace-test-async-command*"))
          (cl-letf (((symbol-function 'process-live-p) (lambda (_proc) nil))
                  ((symbol-function 'process-buffer) (lambda (_proc) buf))
                  ((symbol-function 'process-exit-status) (lambda (_proc) 1))
                  ((symbol-function 'zettel-workspace--kill-buffer-safely)
                   (lambda (buffer) (kill-buffer buffer))))
            (with-current-buffer buf (insert "network unavailable"))
            (zettel-workspace--async-command-handle-completion
             "failed-pr-poll"
             (lambda (ok output) (setq callback-result (list ok output)))
             'fake-process "exited abnormally with code 1\n"))
          (should (equal callback-result '(nil "network unavailable"))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-async-command-calls-callback-after-clean-exit ()
  "A zero exit hands the callback ok=t and the program's whole output."
  ;; Arrange
  (let ((buf (generate-new-buffer " *zettel-workspace-test-async-command*"))
        (callback-result nil)
        (zettel-workspace-log-to-file nil))
    (unwind-protect
        (cl-letf (((symbol-function 'process-live-p) (lambda (_proc) nil))
                  ((symbol-function 'process-buffer) (lambda (_proc) buf))
                  ((symbol-function 'process-exit-status) (lambda (_proc) 0))
                  ((symbol-function 'zettel-workspace--kill-buffer-safely)
                   (lambda (buffer) (kill-buffer buffer))))
          (with-current-buffer buf (insert "pushed\n"))
          ;; Act
          (zettel-workspace--async-command-handle-completion
           "push" (lambda (ok output) (setq callback-result (list ok output)))
           'fake-process "finished\n")
          ;; Assert
          (should (equal callback-result '(t "pushed\n")))
          (should-not (buffer-live-p buf)))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-async-command-ignores-a-nonterminal-event ()
  "A sentinel event on a live process never reaches the callback."
  ;; Arrange
  (let ((called nil)
        (zettel-workspace-log-to-file nil))
    (cl-letf (((symbol-function 'process-live-p) (lambda (_proc) t)))
      ;; Act
      (zettel-workspace--async-command-handle-completion
       "push" (lambda (&rest _) (setq called t)) 'fake-process "stopped\n"))
    ;; Assert
    (should-not called)))

(ert-deftest zettel-workspace-test-async-command-spawns-the-command-in-dir ()
  "The real wrapper runs COMMAND from DIR and routes its sentinel to completion."
  ;; Arrange: the real wrapper, captured before the harness guarded it.
  (let ((real (cdr (assq 'zettel-workspace--async-command
                         zettel-workspace-test--external-original-functions)))
        (spawned nil)
        (completed nil)
        (zettel-workspace-log-to-file nil))
    (cl-letf (((symbol-function 'start-process)
               (lambda (name buffer &rest command)
                 (setq spawned (list name default-directory command))
                 (kill-buffer buffer)
                 'fake-process))
              ((symbol-function 'set-process-query-on-exit-flag) #'ignore)
              ((symbol-function 'set-process-sentinel)
               (lambda (_proc sentinel) (funcall sentinel 'fake-process "finished\n")))
              ((symbol-function 'zettel-workspace--async-command-handle-completion)
               (lambda (label _cb proc event) (setq completed (list label proc event)))))
      ;; Act
      (funcall real "push" "/tmp/repo" '("/bin/tool" "--flag") #'ignore))
    ;; Assert
    (should (equal spawned '("zettel-push" "/tmp/repo/" ("/bin/tool" "--flag"))))
    (should (equal completed '("push" fake-process "finished\n")))))

(defmacro zettel-workspace-test--async-command-feeding (&rest body)
  "Run BODY against the real `zettel-workspace--async-command' with its process
faked.
Binds `real' to the wrapper, `pty' to `process-connection-type' as the
spawn saw it, and `fed' to what reached the process, oldest first: each
string sent, `(coding DECODE ENCODE)' and `eof'."
  (declare (indent 0))
  `(let ((real (cdr (assq 'zettel-workspace--async-command
                          zettel-workspace-test--external-original-functions)))
         (pty 'unset)
         (fed nil)
         (process-connection-type t)
         (zettel-workspace-log-to-file nil))
     (cl-letf (((symbol-function 'start-process)
                (lambda (_name buffer &rest _command)
                  (setq pty process-connection-type)
                  (kill-buffer buffer)
                  'fake-process))
               ((symbol-function 'set-process-query-on-exit-flag) #'ignore)
               ((symbol-function 'set-process-sentinel) #'ignore)
               ((symbol-function 'set-process-coding-system)
                (lambda (_proc decode encode) (setq fed (append fed (list (list 'coding decode encode))))))
               ((symbol-function 'process-send-string)
                (lambda (_proc string) (setq fed (append fed (list string)))))
               ((symbol-function 'process-send-eof)
                (lambda (_proc) (setq fed (append fed (list 'eof))))))
       ,@body)))

(ert-deftest zettel-workspace-test-async-command-feeds-input-through-a-pipe ()
  "INPUT goes through a pipe as UTF-8, followed by end of file."
  (zettel-workspace-test--async-command-feeding
    ;; Act
    (let ((proc (funcall real "spell" "/tmp" '("/bin/tool") #'ignore "hi\n")))
      ;; Assert
      (should (eq proc 'fake-process))
      (should (eq pty nil))
      (should (equal fed '((coding utf-8 utf-8) "hi\n" eof))))))

(ert-deftest zettel-workspace-test-async-command-without-input-sends-nothing ()
  "With no INPUT the process gets the default connection and nothing is sent."
  (zettel-workspace-test--async-command-feeding
    ;; Act
    (funcall real "push" "/tmp" '("/bin/tool") #'ignore)
    ;; Assert
    (should (eq pty t))
    (should-not fed)))

(ert-deftest zettel-workspace-test-async-gh-runs-through-async-command ()
  "`gh' shares the one async runner, with `gh' prepended to its arguments."
  ;; Arrange: the real `gh' wrapper, captured before the harness guarded it.
  (let ((real (cdr (assq 'zettel-workspace--async-gh
                         zettel-workspace-test--external-original-functions)))
        (ran nil))
    (cl-letf (((symbol-function 'zettel-workspace--async-command)
               (lambda (label dir command callback)
                 (setq ran (list label dir command callback)))))
      ;; Act
      (funcall real "pr-view" "/tmp/repo" '("pr" "view") #'ignore))
    ;; Assert
    (should (equal ran '("pr-view" "/tmp/repo" ("gh" "pr" "view") ignore)))))

(ert-deftest zettel-workspace-test-capture-process-output-uses-make-process-when-suppress-stderr ()
  "When SUPPRESS-STDERR is non-nil, `--capture-process-output' uses
`make-process' with `:stderr' set to a separate buffer so stderr is
discarded — matches the `2>/dev/null' contract the quiet wrappers
depend on."
  (let ((stderr-buf-arg :unset))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (setq stderr-buf-arg (plist-get args :stderr))
                 (list :fake-proc (plist-get args :buffer))))
              ((symbol-function 'set-process-query-on-exit-flag)
               (lambda (&rest _) nil))
              ((symbol-function 'set-process-sentinel)
               (lambda (&rest _) nil))
              ((symbol-function 'zettel-workspace--wait-for-process-exit)
               (lambda (&rest _) 0)))
      (zettel-workspace--capture-process-output "git" '("status") t))
    (should (bufferp stderr-buf-arg))))

(ert-deftest zettel-workspace-test-capture-process-output-merges-stderr-when-no-suppress ()
  "When SUPPRESS-STDERR is nil (default), no separate `:stderr' buffer is
passed, so stderr merges into the stdout buffer (matches
`shell-command-to-string''s default and the existing `--git-string'
contract that includes stderr in the returned text)."
  (let ((stderr-buf-arg :unset))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (setq stderr-buf-arg (plist-get args :stderr))
                 (list :fake-proc (plist-get args :buffer))))
              ((symbol-function 'set-process-query-on-exit-flag)
               (lambda (&rest _) nil))
              ((symbol-function 'set-process-sentinel)
               (lambda (&rest _) nil))
              ((symbol-function 'zettel-workspace--wait-for-process-exit)
               (lambda (&rest _) 0)))
      (zettel-workspace--capture-process-output "git" '("status") nil))
    (should-not stderr-buf-arg)))

(ert-deftest zettel-workspace-test-capture-process-output-spawns-on-pipe-when-no-suppress ()
  "The merged-stderr branch spawns with `:connection-type' `pipe'.
A pty spawn makes `git log' see a terminal and launch its pager, which
hangs until the timeout on every call — the 2026-07-18 freeze trigger."
  (let ((conn-type :unset))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (setq conn-type (plist-get args :connection-type))
                 (list :fake-proc (plist-get args :buffer))))
              ((symbol-function 'set-process-query-on-exit-flag)
               (lambda (&rest _) nil))
              ((symbol-function 'set-process-sentinel)
               (lambda (&rest _) nil))
              ((symbol-function 'zettel-workspace--wait-for-process-exit)
               (lambda (&rest _) 0)))
      (zettel-workspace--capture-process-output "git" '("log" "-1") nil))
    (should (eq conn-type 'pipe))))

(ert-deftest zettel-workspace-test-capture-process-output-spawns-on-pipe-when-suppress ()
  "The suppress-stderr branch spawns with `:connection-type' `pipe' too."
  (let ((conn-type :unset))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (setq conn-type (plist-get args :connection-type))
                 (list :fake-proc (plist-get args :buffer))))
              ((symbol-function 'set-process-query-on-exit-flag)
               (lambda (&rest _) nil))
              ((symbol-function 'set-process-sentinel)
               (lambda (&rest _) nil))
              ((symbol-function 'zettel-workspace--wait-for-process-exit)
               (lambda (&rest _) 0)))
      (zettel-workspace--capture-process-output "git" '("log" "-1") t))
    (should (eq conn-type 'pipe))))

(ert-deftest zettel-workspace-test-capture-process-output-cleanup-uses-safe-buffer-kill ()
  "Buffer cleanup routes through `zettel-workspace--kill-buffer-safely' when it
is bound: on the timeout path the child can still be alive, and a bare
`kill-buffer' on its buffer from the merge worker is the AppKit
off-main teardown deadlock (2026-07-18)."
  (let ((safe-killed nil))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (list :fake-proc (plist-get args :buffer))))
              ((symbol-function 'set-process-query-on-exit-flag)
               (lambda (&rest _) nil))
              ((symbol-function 'set-process-sentinel)
               (lambda (&rest _) nil))
              ((symbol-function 'zettel-workspace--wait-for-process-exit)
               (lambda (&rest _) 'timeout))
              ((symbol-function 'zettel-workspace--kill-buffer-safely)
               (lambda (buf) (push (buffer-name buf) safe-killed)
                 (kill-buffer buf) t)))
      (zettel-workspace--capture-process-output "git" '("log" "-1") nil)
      (should (= 1 (length safe-killed))))))

(ert-deftest zettel-workspace-test-capture-process-output-kills-stderr-buffer ()
  "The temporary stderr buffer (when SUPPRESS-STDERR is non-nil) is killed
before return so we don't accumulate hidden buffers across many git calls."
  (let ((stderr-buf-arg nil))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (setq stderr-buf-arg (plist-get args :stderr))
                 (list :fake-proc (plist-get args :buffer))))
              ((symbol-function 'set-process-query-on-exit-flag)
               (lambda (&rest _) nil))
              ((symbol-function 'set-process-sentinel)
               (lambda (&rest _) nil))
              ((symbol-function 'zettel-workspace--wait-for-process-exit)
               (lambda (&rest _) 0)))
      (zettel-workspace--capture-process-output "git" '("status") t))
    (should stderr-buf-arg)
    (should-not (buffer-live-p stderr-buf-arg))))

(ert-deftest zettel-workspace-test-capture-process-output-installs-noop-sentinel ()
  "`--capture-process-output' installs `#'ignore' as the capture process's
sentinel.  This displaces Emacs's `internal-default-process-sentinel',
whose `Process NAME finished' status insertion into the shared buffer
would otherwise be read back as command output and corrupt the result."
  (let ((sentinel-arg 'unset))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (let ((buf (plist-get args :buffer)))
                   (with-current-buffer buf (insert "clean-output\n"))
                   (list :fake-proc buf))))
              ((symbol-function 'set-process-query-on-exit-flag)
               (lambda (&rest _) nil))
              ((symbol-function 'set-process-sentinel)
               (lambda (_proc sentinel) (setq sentinel-arg sentinel)))
              ((symbol-function 'zettel-workspace--wait-for-process-exit)
               (lambda (&rest _) 0)))
      (should (equal (zettel-workspace--capture-process-output
                      "git" '("rev-parse" "HEAD"))
                     "clean-output"))
      (should (eq sentinel-arg #'ignore)))))

(ert-deftest zettel-workspace-test-capture-process-output-installs-sentinel-before-waiting ()
  "The no-op sentinel is installed BEFORE the wait, not after.  Installing
it after `--wait-for-process-exit' would be useless on the main-thread
path, where the default sentinel fires during the wait's
`accept-process-output' loop."
  (let ((waited nil)
        (installed-before-wait nil))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (let ((buf (plist-get args :buffer)))
                   (with-current-buffer buf (insert "out\n"))
                   (list :fake-proc buf))))
              ((symbol-function 'set-process-query-on-exit-flag)
               (lambda (&rest _) nil))
              ((symbol-function 'set-process-sentinel)
               (lambda (&rest _) (setq installed-before-wait (not waited))))
              ((symbol-function 'zettel-workspace--wait-for-process-exit)
               (lambda (&rest _) (setq waited t) 0)))
      (zettel-workspace--capture-process-output "git" '("rev-parse" "HEAD"))
      (should installed-before-wait))))

;;;; ---- Tests: print-git-branch ----

(ert-deftest zettel-workspace-test-print-git-branch-message ()
  "print-git-branch should include the git branch value in its message."
  ;; Reset the lazy cache so the cl-letf'd boundary wrapper actually fires
  ;; (otherwise a populated `zettel-workspace-git-branch' from a prior session
  ;; or earlier test short-circuits the only call this test exercises).
  (let ((zettel-workspace-git-branch nil)
        (captured-msg nil))
    (cl-letf (((symbol-function 'zettel-workspace--git-string-quiet)
               (lambda (&rest _args) "test-branch"))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (setq captured-msg (apply #'format fmt args)))))
      (zettel-workspace-print-git-branch)
      (should (stringp captured-msg))
      (should (string-match-p (regexp-quote zettel-workspace-git-branch) captured-msg)))))

;;;; ---- Tests: path-canonical ----

(ert-deftest zettel-workspace-test-path-canonical-trailing-slash ()
  "path-canonical should strip trailing slash."
  (let ((result (zettel-workspace--path-canonical "/tmp/foo/")))
    (should-not (string-suffix-p "/" result))))

(ert-deftest zettel-workspace-test-path-canonical-no-trailing-slash ()
  "path-canonical without trailing slash should remain unchanged (modulo truename)."
  (let ((result (zettel-workspace--path-canonical "/tmp")))
    (should-not (string-suffix-p "/" result))))

(ert-deftest zettel-workspace-test-path-canonical-tilde ()
  "path-canonical should expand tilde."
  (let ((result (zettel-workspace--path-canonical "~")))
    (should-not (string-prefix-p "~" result))
    (should (string-prefix-p "/" result))))

(ert-deftest zettel-workspace-test-path-canonical-unbound-cache-asks-the-filesystem ()
  "With no cache bound, every call resolves afresh — no hidden memo."
  ;; Arrange
  (let ((zettel-workspace--path-canonical-cache nil)
        (calls 0))
    (cl-letf (((symbol-function 'file-truename)
               ;; Stubbed rather than wrapped: the real `file-truename'
               ;; recurses on itself, so a counting wrapper would count
               ;; components instead of calls.
               (lambda (p &rest _) (setq calls (1+ calls)) p)))
      ;; Act
      (zettel-workspace--path-canonical "/tmp")
      (zettel-workspace--path-canonical "/tmp")
      ;; Assert
      (should (= calls 2)))))

(ert-deftest zettel-workspace-test-path-canonical-bound-cache-resolves-a-path-once ()
  "A bound cache resolves each distinct path exactly once."
  ;; Arrange
  (let ((zettel-workspace--path-canonical-cache (make-hash-table :test 'equal))
        (calls 0))
    (cl-letf (((symbol-function 'file-truename)
               ;; Stubbed rather than wrapped: the real `file-truename'
               ;; recurses on itself, so a counting wrapper would count
               ;; components instead of calls.
               (lambda (p &rest _) (setq calls (1+ calls)) p)))
      ;; Act
      (zettel-workspace--path-canonical "/tmp")
      (zettel-workspace--path-canonical "/tmp")
      ;; Assert
      (should (= calls 1)))))

(ert-deftest zettel-workspace-test-path-canonical-cache-returns-the-same-answer ()
  "A memoized answer is the answer the uncached call would have given."
  ;; Arrange
  (let ((uncached (let ((zettel-workspace--path-canonical-cache nil))
                    (zettel-workspace--path-canonical "/tmp/foo/")))
        (zettel-workspace--path-canonical-cache (make-hash-table :test 'equal)))
    ;; Act
    (zettel-workspace--path-canonical "/tmp/foo/")
    ;; Assert
    (should (equal uncached (zettel-workspace--path-canonical "/tmp/foo/")))))

(ert-deftest zettel-workspace-test-path-canonical-relative-path ()
  "path-canonical should expand relative paths."
  (let ((result (zettel-workspace--path-canonical ".")))
    (should (string-prefix-p "/" result))))

(ert-deftest zettel-workspace-test-path-canonical-root ()
  "path-canonical for / should return /."
  ;; directory-file-name of "/" is "" on some systems, but file-truename "/" is "/"
  ;; and directory-file-name "/" is "/"; this just verifies no crash.
  (let ((result (zettel-workspace--path-canonical "/")))
    (should (stringp result))))

(ert-deftest zettel-workspace-test-path-canonical-symlink ()
  "path-canonical should resolve symlinks to true path."
  (let ((tmpdir (make-temp-file "test-sym-" t)))
    (unwind-protect
        (let* ((real-dir (expand-file-name "real" tmpdir))
               (link-dir (expand-file-name "link" tmpdir)))
          (make-directory real-dir t)
          (make-symbolic-link real-dir link-dir)
          (let ((result (zettel-workspace--path-canonical link-dir)))
            ;; Should resolve to the real path
            (should (string-match-p "real" result))
            (should-not (string-match-p "link" result))))
      (delete-directory tmpdir t))))

(ert-deftest zettel-workspace-test-path-canonical-empty-string ()
  "path-canonical with empty string should not error."
  (let ((result (zettel-workspace--path-canonical "")))
    (should (stringp result))))

;;;; ---- Tests: workspace-dir-hash ----

(ert-deftest zettel-workspace-test-workspace-dir-hash-nil-when-no-ws-dir ()
  "workspace-dir-hash should return nil when no workspace has a :project-dir."
  (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
            ((symbol-function 'zettel-workspace--ws-dir)
             (lambda (_ws) (error "no dir"))))
    (should-not (zettel-workspace--workspace-dir-hash))))

(ert-deftest zettel-workspace-test-workspace-dir-hash-hash-length ()
  "workspace-dir-hash should return exactly 8 characters."
  (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
            ((symbol-function 'zettel-workspace--ws-dir) (lambda (_ws) "/test/project")))
    (let ((id (zettel-workspace--workspace-dir-hash)))
      (should (= (length id) 8)))))

(ert-deftest zettel-workspace-test-workspace-dir-hash-different-roots ()
  "Two different roots should produce different hashes."
  (let (id1 id2)
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
              ((symbol-function 'zettel-workspace--ws-dir) (lambda (_ws) "/path/one")))
      (setq id1 (zettel-workspace--workspace-dir-hash)))
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws2"))
              ((symbol-function 'zettel-workspace--ws-dir) (lambda (_ws) "/path/two")))
      (setq id2 (zettel-workspace--workspace-dir-hash)))
    (should-not (equal id1 id2))))

(ert-deftest zettel-workspace-test-workspace-dir-hash-deterministic ()
  "Same root should always produce the same hash."
  (let (id1 id2)
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
              ((symbol-function 'zettel-workspace--ws-dir) (lambda (_ws) "/stable/path")))
      (setq id1 (zettel-workspace--workspace-dir-hash))
      (setq id2 (zettel-workspace--workspace-dir-hash)))
    (should (equal id1 id2))))

;;;; ---- Tests: create-buffer ----

(ert-deftest zettel-workspace-test-create-buffer-bare-name ()
  "create-buffer with no suffix produces the bare *agent-panel-WS* name.
No current production caller creates a buffer through this path (the
input buffer, via \"-input\", is the only one that does), but the
capability is still part of the function's contract."
  (let ((buf nil))
    (unwind-protect
        (progn
          (setq buf (zettel-workspace--create-buffer "ws1"))
          (should (buffer-live-p buf))
          (should (equal (buffer-name buf) "*agent-panel-ws1*")))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-create-buffer-input-suffix ()
  "create-buffer with \"-input\" suffix produces the input buffer name."
  (let ((buf nil))
    (unwind-protect
        (progn
          (setq buf (zettel-workspace--create-buffer "ws1" "-input"))
          (should (equal (buffer-name buf) "*agent-panel-input-ws1*")))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-create-buffer-sets-owning-workspace ()
  "create-buffer sets `zettel-workspace--owning-workspace' buffer-locally."
  (let ((buf nil))
    (unwind-protect
        (progn
          (setq buf (zettel-workspace--create-buffer "ws1"))
          (should (equal (buffer-local-value 'zettel-workspace--owning-workspace buf)
                         "ws1")))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-create-buffer-owning-workspace-survives-mode ()
  "`zettel-workspace--owning-workspace' survives `kill-all-local-variables'.
Major-mode activation (vterm-mode, zettel-workspace-input-mode) wipes
buffer-local
bindings; the permanent-local property on this variable is what keeps
ownership intact across that transition."
  (let ((buf nil))
    (unwind-protect
        (progn
          (setq buf (zettel-workspace--create-buffer "ws1"))
          (with-current-buffer buf
            (kill-all-local-variables))
          (should (equal (buffer-local-value 'zettel-workspace--owning-workspace buf)
                         "ws1")))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-create-buffer-attaches-to-persp ()
  "create-buffer adds the buffer to WS's perspective when it exists."
  (let ((buf nil)
        (added nil))
    (unwind-protect
        (cl-letf (((symbol-function 'persp-get-by-name)
                   (lambda (_name) 'fake-persp))
                  ((symbol-function 'persp-add-buffer)
                   (lambda (b persp &rest _)
                     (setq added (list b persp)))))
          (setq buf (zettel-workspace--create-buffer "ws1"))
          (should (equal added (list buf 'fake-persp))))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-create-buffer-skips-persp-when-not-found ()
  "create-buffer does not error when no perspective named WS exists."
  (let ((buf nil)
        (add-called nil))
    (unwind-protect
        (cl-letf (((symbol-function 'persp-get-by-name) (lambda (_name) nil))
                  ((symbol-function 'persp-add-buffer)
                   (lambda (&rest _) (setq add-called t))))
          (setq buf (zettel-workspace--create-buffer "ws1"))
          (should-not add-called))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-create-buffer-errors-when-ws-nil ()
  "create-buffer signals an error when WS is nil and no current workspace."
  (cl-letf (((symbol-function '+workspace-current-name) (lambda () nil)))
    (should-error (zettel-workspace--create-buffer nil) :type 'error)))

(ert-deftest zettel-workspace-test-create-buffer-idempotent ()
  "Calling create-buffer twice with the same args reuses the buffer."
  (let ((first nil))
    (unwind-protect
        (let* ((_ (setq first (zettel-workspace--create-buffer "ws1")))
               (second (zettel-workspace--create-buffer "ws1")))
          (should (eq first second)))
      (when (buffer-live-p first) (kill-buffer first)))))

;;;; ---- Tests: ws-observed-claude-session-id ----
;;
;; Emacs holds NO durable copy of a vendor conversation uuid. It reads the
;; current one off the daemon-pushed `SessionView\=' store, purely to attribute
;; its own log records. The accessor this replaced read a PERSISTED uuid and
;; handed it back as a resume pointer, which made Emacs a second authority on
;; which conversation a workspace owns.

(ert-deftest zettel-workspace-test-observed-session-id-reads-the-pushed-host-frame ()
  "ws-observed-claude-session-id reads the pushed HostWorkspace's vendor arm."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/w")
    (cl-letf (((symbol-function 'zettel-workspace-host--live)
               (lambda (ws) (when (equal ws "ws1")
                              '(:vendor-info (:arm :claude :value (:session-id "cli-uuid-1")))))))
      (should (equal (zettel-workspace--ws-observed-claude-session-id "ws1") "cli-uuid-1")))))

(ert-deftest zettel-workspace-test-observed-session-id-ignores-the-in-memory-instantiation ()
  "An instantiation carrying a uuid is NOT a source for attribution.
Reading it back would be the persisted-pointer path returning by another
name; the daemon-pushed host frame is the only source."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :active-env :bare-metal)
    (zettel-workspace--ws-put "ws1" :bare-metal
                        (make-zettel-workspace-instantiation :session-id "stale-uuid"))
    (cl-letf (((symbol-function 'zettel-workspace-host--live)
               (lambda (_) nil)))
      (should-not (zettel-workspace--ws-observed-claude-session-id "ws1")))))

(ert-deftest zettel-workspace-test-observed-session-id-nil-while-no-vendor-conversation-exists ()
  "The vendor oneof is legally UNSET until a conversation exists."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace-host--live)
               (lambda (_) '(:vendor-info nil))))
      (should-not (zettel-workspace--ws-observed-claude-session-id "ws1")))))

(ert-deftest zettel-workspace-test-observed-session-id-nil-before-the-first-push ()
  "Nil before the first pushed frame is a NORMAL answer, not a failure.
An unattributed log record is accepted by the daemon; a misattributed one is
what gets rejected, so guessing would be strictly worse than saying nothing."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace-host--live)
               (lambda (_) nil)))
      (should-not (zettel-workspace--ws-observed-claude-session-id "ws1")))))

(ert-deftest zettel-workspace-test-observed-session-id-nil-for-an-empty-vendor-id ()
  "An empty vendor id is the vendor naming nothing, not an identity."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace-host--live)
               (lambda (_) '(:vendor-info (:arm :claude :value (:session-id ""))))))
      (should-not (zettel-workspace--ws-observed-claude-session-id "ws1")))))

;;;; ---- Tests: buffer-name edge cases ----

(ert-deftest zettel-workspace-test-buffer-name-empty-suffix ()
  "Buffer name with empty string suffix should work like no suffix."
  (cl-letf (((symbol-function '+workspace-current-name) (lambda () "abcd1234")))
    (should (equal (zettel-workspace--buffer-name "") "*agent-panel-abcd1234*"))))

(ert-deftest zettel-workspace-test-buffer-name-various-suffixes ()
  "Buffer name with various suffix values should include them."
  (cl-letf (((symbol-function '+workspace-current-name) (lambda () "abcd1234")))
    (should (equal (zettel-workspace--buffer-name "-debug") "*agent-panel-debug-abcd1234*"))
    (should (equal (zettel-workspace--buffer-name "-log") "*agent-panel-log-abcd1234*"))))

;;;; ---- Tests: agent-panel-buffer-p ----

(ert-deftest zettel-workspace-test-agent-panel-buffer-p-frontend ()
  "agent-panel-buffer-p should match the gui webview buffer name too.
The predicate widened to cover the two buffers a workspace actually has
now that vterm is gone: the input composer and the webview."
  (zettel-workspace-test--with-temp-buffer "*agent-frontend-abcd1234*"
    (should (zettel-workspace--agent-panel-buffer-p))))

(ert-deftest zettel-workspace-test-agent-panel-buffer-p-input ()
  "agent-panel-buffer-p should match input buffer names."
  (zettel-workspace-test--with-temp-buffer "*agent-panel-input-abcd1234*"
    (should (zettel-workspace--agent-panel-buffer-p))))

(ert-deftest zettel-workspace-test-agent-panel-buffer-p-workspace-log ()
  "The workspace-owned live log buffer is a Zettel buffer."
  (zettel-workspace-test--with-temp-buffer "*agent-panel-log-abcd1234*"
    (should (zettel-workspace--agent-panel-buffer-p))))

(ert-deftest zettel-workspace-test-agent-panel-buffer-p-regular ()
  "agent-panel-buffer-p should not match regular buffer names."
  (zettel-workspace-test--with-temp-buffer "*scratch*"
    (should-not (zettel-workspace--agent-panel-buffer-p))))

(ert-deftest zettel-workspace-test-agent-panel-buffer-p-nil ()
  "agent-panel-buffer-p with nil should use current buffer."
  (zettel-workspace-test--with-temp-buffer "*agent-panel-input-abcd1234*"
    (should (zettel-workspace--agent-panel-buffer-p nil))))

;;;; ---- Tests: non-user-buffer-p ----

(ert-deftest zettel-workspace-test-non-user-buffer-p-agent-panel ()
  "non-user-buffer-p should return non-nil for the agent's own panel buffers."
  (zettel-workspace-test--with-temp-buffer "*agent-frontend-abcd1234*"
    (should (zettel-workspace--non-user-buffer-p (current-buffer)))))

(ert-deftest zettel-workspace-test-non-user-buffer-p-minibuffer ()
  "non-user-buffer-p should return non-nil for minibuffer-like names."
  (zettel-workspace-test--with-temp-buffer " *Minibuf-0*"
    (should (zettel-workspace--non-user-buffer-p (current-buffer)))))

(ert-deftest zettel-workspace-test-non-user-buffer-p-dead-buffer ()
  "non-user-buffer-p should return non-nil for dead/killed buffer."
  (let ((buf (get-buffer-create " *test-dead*")))
    (kill-buffer buf)
    (should (zettel-workspace--non-user-buffer-p buf))))

(ert-deftest zettel-workspace-test-non-user-buffer-p-nil ()
  "non-user-buffer-p should return non-nil for nil input."
  (should (zettel-workspace--non-user-buffer-p nil)))

(ert-deftest zettel-workspace-test-non-user-buffer-p-string-nonexistent ()
  "non-user-buffer-p should return non-nil for string name of non-existent buffer."
  (should (zettel-workspace--non-user-buffer-p "nonexistent-buffer-name-99999")))

(ert-deftest zettel-workspace-test-non-user-buffer-p-string-existing ()
  "non-user-buffer-p should return nil for string name of existing normal buffer."
  (zettel-workspace-test--with-temp-buffer "*normal-test-buf*"
    (should-not (zettel-workspace--non-user-buffer-p "*normal-test-buf*"))))

(ert-deftest zettel-workspace-test-non-user-buffer-p-normal-buffer ()
  "non-user-buffer-p should return nil for a normal live buffer."
  (zettel-workspace-test--with-temp-buffer "*normal-test-buf2*"
    (should-not (zettel-workspace--non-user-buffer-p (current-buffer)))))

;;;; ---- Tests: current-ws-p ----

(ert-deftest zettel-workspace-test-current-ws-p-match ()
  "current-ws-p should return non-nil when WS matches current workspace."
  (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws")))
    (should (zettel-workspace--current-ws-p "my-ws"))))

(ert-deftest zettel-workspace-test-current-ws-p-no-match ()
  "current-ws-p should return nil when WS does not match."
  (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws")))
    (should-not (zettel-workspace--current-ws-p "other-ws"))))

(ert-deftest zettel-workspace-test-current-ws-p-empty-string ()
  "current-ws-p with empty string should not match non-empty workspace."
  (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws")))
    (should-not (zettel-workspace--current-ws-p ""))))

(ert-deftest zettel-workspace-test-current-ws-p-no-current-workspace-is-nil-not-an-error ()
  "No workspace selected answers nil rather than signalling.
`zettel-workspace--ws-current-name' documents nil as legal, and the finish-edge
reactions read this predicate: a signal there would abort the reactions
still queued behind it for that edge."
  (cl-letf (((symbol-function '+workspace-current-name) (lambda () nil)))
    (should-not (zettel-workspace--current-ws-p "my-ws"))))

(ert-deftest zettel-workspace-test-current-ws-p-nil-ws-is-nil-not-an-error ()
  "A nil WS is not the current workspace, and asking is not an error."
  (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws")))
    (should-not (zettel-workspace--current-ws-p nil))))

;;;; ---- Tests: instantiation struct ----

(ert-deftest zettel-workspace-test-instantiation-create ()
  "make-zettel-workspace-instantiation should create a struct."
  (let ((inst (make-zettel-workspace-instantiation)))
    (should (zettel-workspace-instantiation-p inst))))

(ert-deftest zettel-workspace-test-instantiation-default-fields ()
  "Instantiation struct fields should default to nil."
  (let ((inst (make-zettel-workspace-instantiation)))
    (should-not (zettel-workspace-instantiation-session-id inst))
    (should-not (zettel-workspace-instantiation-start-cmd inst))))

(ert-deftest zettel-workspace-test-instantiation-setf ()
  "Instantiation struct fields should be modifiable with setf."
  (let ((inst (make-zettel-workspace-instantiation)))
    (setf (zettel-workspace-instantiation-session-id inst) "sess-123")
    (setf (zettel-workspace-instantiation-start-cmd inst) "claude --resume")
    (should (equal (zettel-workspace-instantiation-session-id inst) "sess-123"))
    (should (equal (zettel-workspace-instantiation-start-cmd inst) "claude --resume"))))

;;;; ---- Tests: defvar/defcustom declarations ----

(ert-deftest zettel-workspace-test-timers-var-bound ()
  "`zettel-workspace--timers' should be bound."
  (should (boundp 'zettel-workspace--timers)))

(ert-deftest zettel-workspace-test-debug-default-nil ()
  "`zettel-debug' should default to nil."
  (should (boundp 'zettel-debug))
  ;; Note: default-value because tests may let-bind it
  (should-not (default-value 'zettel-debug)))

(ert-deftest zettel-workspace-test-input-buffer-re-matches ()
  "`zettel-workspace--input-buffer-re' should match expected input buffer patterns."
  (should (string-match-p zettel-workspace--input-buffer-re "*agent-panel-input-abcd1234*"))
  (should (string-match-p zettel-workspace--input-buffer-re "*agent-panel-input-my-workspace*"))
  (should-not (string-match-p zettel-workspace--input-buffer-re "*agent-panel-abcd1234*"))
  (should-not (string-match-p zettel-workspace--input-buffer-re "*scratch*")))

;;;; ---- Tests: log-format hardening against non-string fmt ----

(ert-deftest zettel-workspace-test-log-format-tolerates-symbol-fmt ()
  "`zettel-workspace--log-format' must not crash when FMT is a symbol.
Regression guard for callers that pass a file-notify action symbol by mistake."
  (let ((zettel-workspace--log-format-bug-captured t)) ; suppress capture side-effect
    (let ((result (zettel-workspace--log-format nil 'stopped)))
      (should (stringp result))
      (should (string-match-p "BUG non-string-fmt=stopped" result)))))

(ert-deftest zettel-workspace-test-log-format-captures-backtrace-once ()
  "Non-string FMT should capture a backtrace into *zettel-workspace-log-bug* only
once."
  (let ((zettel-workspace--log-format-bug-captured nil))
    (unwind-protect
        (progn
          (when (get-buffer "*zettel-workspace-log-bug*")
            (kill-buffer "*zettel-workspace-log-bug*"))
          (zettel-workspace--log-format nil 'stopped)
          (should (get-buffer "*zettel-workspace-log-bug*"))
          (should zettel-workspace--log-format-bug-captured)
          (let ((size (buffer-size (get-buffer "*zettel-workspace-log-bug*"))))
            (zettel-workspace--log-format nil 'changed)
            ;; Second call should NOT add more content.
            (should (= size (buffer-size (get-buffer "*zettel-workspace-log-bug*"))))))
      (when (get-buffer "*zettel-workspace-log-bug*")
        (kill-buffer "*zettel-workspace-log-bug*")))))

(ert-deftest zettel-workspace-test-do-log-survives-percent-in-metadata ()
  "`zettel-workspace--do-log' must not raise arity errors when workspace metadata
contains a literal `%' character.  Regression for \"Not enough arguments for
format string\" seen when running `zettel-workspace-reset-sentinel-watchers'."
  (let ((zettel-debug t))
    (cl-letf (((symbol-function 'zettel-workspace--format-ws-metadata)
               (lambda (_ws) " {dir=/path/with/%s/literal}"))
              ((symbol-function 'message) #'ignore))
      ;; Should complete without signaling a format-string arity error.
      (zettel-workspace--log nil "plain message, no specifiers")
      (zettel-workspace--log nil "one-specifier={one_specifier}" :one_specifier "value")
      ;; Non-string fmt path should also be safe.
      (zettel-workspace--emit-log nil 'stopped)
      (should t))))

;;;; ---- Tests: file-write decoupled from debug gate ----

(defmacro zettel-workspace-test--with-temp-logfile (sym &rest body)
  "Bind a fresh per-test logfile path to SYM and route Zettel writes to it.
The temp file is deleted after BODY runs.  `zettel-workspace-log-to-file' is
forced on inside BODY (test-helpers globally turns it off to keep other
tests pollution-free).  Every retained generation is removed afterwards."
  (declare (indent 1))
  `(let ((,sym (make-temp-file "zettel-workspace-test-log-")))
     (unwind-protect
         (let ((zettel-workspace-log-to-file t)
               (zettel-workspace-log-file-name ,sym)
               (zettel-workspace-log-file-level 'debug))
           ,@body)
       (dolist (file (list ,sym (zettel-workspace--log-warnings-path ,sym)))
         (when (file-exists-p file) (delete-file file))
         (dotimes (index zettel-workspace-log-generation-count)
           (let ((generation (zettel-workspace--log-generation-path file (1+ index))))
             (when (file-exists-p generation)
               (delete-file generation))))))))

(defun zettel-workspace-test--read-file (path)
  "Return PATH's complete contents for logging assertions."
  (with-temp-buffer
    (insert-file-contents path)
    (buffer-string)))

(defun zettel-workspace-test--log-records (path)
  "Return every JSONL record written to the log at PATH, parsed, oldest first.
The log's warnings file holds its warn and error records
\(`zettel-workspace--log-warnings-path'), so both are read, merged by timestamp."
  (sort (mapcar (lambda (line) (json-parse-string line :object-type 'alist))
                (mapcan (lambda (file)
                          (and (file-exists-p file)
                               (split-string (zettel-workspace-test--read-file file) "\n" t)))
                        (list path (zettel-workspace--log-warnings-path path))))
        (lambda (a b) (string< (or (alist-get 'timestamp a) "")
                               (or (alist-get 'timestamp b) "")))))

(defun zettel-workspace-test--log-record-for (path operation)
  "Return the first record in PATH whose `operation' contains OPERATION."
  (seq-find (lambda (record)
              (string-match-p operation (or (alist-get 'operation record) "")))
            (zettel-workspace-test--log-records path)))

(ert-deftest zettel-workspace-test-log-always-writes-file-when-debug-off ()
  "`zettel-workspace--log' must write to file even when `zettel-debug' is nil.
This is the core decoupling guarantee — the file is the canonical
record; `zettel-debug' now only gates the *Messages* emit."
  (zettel-workspace-test--with-temp-logfile path
    (cl-letf (((symbol-function 'message) #'ignore))
      (let ((zettel-debug nil))
        (zettel-workspace--log nil "debug-off line")
        (should (file-exists-p path))
        (with-temp-buffer
          (insert-file-contents path)
          (should (string-match-p "debug-off line" (buffer-string))))))))

(ert-deftest zettel-workspace-test-log-still-suppresses-message-when-debug-off ()
  "`zettel-workspace--log' must NOT call `message' when `zettel-debug' is nil."
  (zettel-workspace-test--with-temp-logfile path
    (let ((message-called nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (&rest _) (setq message-called t))))
        (let ((zettel-debug nil))
          (zettel-workspace--log nil "test")
          (should-not message-called))))))

(ert-deftest zettel-workspace-test-log-verbose-persists-when-debug-off ()
  "`zettel-workspace--log-verbose' persists even when terminal visibility is off.
The durable THRESHOLD is opened here so the subject under test is the
decoupling from `zettel-debug' alone; `zettel-workspace-log-file-level' is
the separate knob that decides whether this rung is written at all."
  (zettel-workspace-test--with-temp-logfile path
    (cl-letf (((symbol-function 'message) #'ignore))
      (let ((zettel-debug nil)
            (zettel-workspace-log-file-level 'debug))
        (zettel-workspace--log-verbose nil "verbose-line")
        (should (> (nth 7 (file-attributes path)) 0))))))

(ert-deftest zettel-workspace-test-log-verbose-persists-when-debug-t ()
  "`zettel-workspace--log-verbose' persists when normal debug visibility is on.
See the sibling test: the durable threshold is opened so this asserts the
decoupling from `zettel-debug' rather than the threshold's own gate."
  (zettel-workspace-test--with-temp-logfile path
    (cl-letf (((symbol-function 'message) #'ignore))
      (let ((zettel-debug t)
            (zettel-workspace-log-file-level 'debug))
        (zettel-workspace--log-verbose nil "verbose-line")
        (should (> (nth 7 (file-attributes path)) 0))))))

(ert-deftest zettel-workspace-test-log-verbose-writes-file-when-debug-verbose ()
  "`zettel-workspace--log-verbose' writes to file when debug is `verbose'.
The durable threshold is opened alongside it: both knobs must be at
verbose for this rung to reach the file, and this test is about the
second one not blocking the first."
  (zettel-workspace-test--with-temp-logfile path
    (cl-letf (((symbol-function 'message) #'ignore))
      (let ((zettel-debug 'verbose)
            (zettel-workspace-log-file-level 'debug))
        (zettel-workspace--log-verbose nil "verbose-line")
        (should (file-exists-p path))
        (with-temp-buffer
          (insert-file-contents path)
          (should (string-match-p "verbose-line" (buffer-string))))))))

(ert-deftest zettel-workspace-test-log-verbose-still-suppresses-message-when-debug-t ()
  "`zettel-workspace--log-verbose' must NOT call `message' when debug is t (only
verbose).
Regression guard: the file-write decoupling must not collapse the
verbose-vs-standard distinction at the message-emit layer."
  (zettel-workspace-test--with-temp-logfile path
    (let ((message-called nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (&rest _) (setq message-called t))))
        (let ((zettel-debug t))
          (zettel-workspace--log-verbose nil "test")
          (should-not message-called))))))

(ert-deftest zettel-workspace-test-log-no-file-write-when-log-to-file-nil ()
  "`zettel-workspace--log' must not touch the disk when
`zettel-workspace-log-to-file' is nil.
The master kill-switch overrides the always-on file-write decoupling."
  (let ((path (make-temp-file "zettel-workspace-test-log-")))
    (unwind-protect
        (let ((zettel-workspace-log-to-file nil)
              (zettel-workspace-log-file-name path)
              (initial-size (nth 7 (file-attributes path))))
          (cl-letf (((symbol-function 'message) #'ignore))
            (let ((zettel-debug nil))
              (zettel-workspace--log nil "should-not-land"))
            (should (= initial-size (nth 7 (file-attributes path))))))
      (when (file-exists-p path) (delete-file path)))))

;;;; ---- Tests: size-capped generations ----

(ert-deftest zettel-workspace-test-log-write-rotates-before-crossing-cap ()
  "The record crossing the cap starts a fresh active generation whole."
  ;; Arrange
  (zettel-workspace-test--with-temp-logfile path
    (let ((zettel-workspace-log-size-cap-bytes 8))
      (write-region "1234567" nil path)
      ;; Act
      (zettel-workspace--do-log-to-file "new" "info")
      ;; Assert
      (should (equal (zettel-workspace-test--read-file path) "new\n"))
      (should (equal (zettel-workspace-test--read-file (concat path ".1")) "1234567")))))

(ert-deftest zettel-workspace-test-log-generations-retain-five-newest ()
  "Generation shifting retains `.1' through `.5' and deletes the oldest."
  ;; Arrange
  (zettel-workspace-test--with-temp-logfile path
    (let ((zettel-workspace-log-generation-count 5))
      (write-region "active" nil path)
      (dotimes (index 5)
        (write-region (format "generation-%d" (1+ index)) nil
                      (zettel-workspace--log-generation-path path (1+ index))))
      ;; Act
      (zettel-workspace--log-rotate-generations path)
      ;; Assert
      (should (equal (zettel-workspace-test--read-file (concat path ".1")) "active"))
      (should (equal (zettel-workspace-test--read-file (concat path ".5")) "generation-4"))
      (should-not (file-exists-p (concat path ".6"))))))

(ert-deftest zettel-workspace-test-log-write-keeps-an-oversize-record-whole ()
  "One record larger than the cap remains whole in the active file."
  ;; Arrange / Act
  (zettel-workspace-test--with-temp-logfile path
    (delete-file path)
    (let ((zettel-workspace-log-size-cap-bytes 4))
      (zettel-workspace--do-log-to-file "oversize" "info")
      ;; Assert
      (should (equal (zettel-workspace-test--read-file path) "oversize\n"))
      (should-not (file-exists-p (concat path ".1"))))))

;;;; ---- Tests: buffer-owner accessor ----

(ert-deftest zettel-workspace-test-core-buffer-owner-returns-owner ()
  "buffer-owner returns the buffer-local owning workspace."
  (let ((buf (get-buffer-create "*bo-owned*")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (setq-local zettel-workspace--owning-workspace "owner-ws"))
          (should (equal "owner-ws" (zettel-workspace--buffer-owner buf))))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-core-buffer-owner-nil-when-unset ()
  "buffer-owner returns nil for a buffer with no owner set."
  (let ((buf (get-buffer-create "*bo-unset*")))
    (unwind-protect
        (should-not (zettel-workspace--buffer-owner buf))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-core-buffer-owner-nil-when-dead ()
  "buffer-owner returns nil for a dead buffer instead of erroring."
  (let ((buf (get-buffer-create "*bo-dead*")))
    (with-current-buffer buf
      (setq-local zettel-workspace--owning-workspace "owner-ws"))
    (kill-buffer buf)
    (should-not (zettel-workspace--buffer-owner buf))))

(ert-deftest zettel-workspace-test-core-buffer-owner-nil-when-nil-buffer ()
  "buffer-owner returns nil for a nil buffer argument."
  (should-not (zettel-workspace--buffer-owner nil)))

;;;; ---- Tests: foreign-owned-buffer-p ----

(ert-deftest zettel-workspace-test-core-foreign-owned-buffer-p/foreign-owner ()
  "foreign-owned-buffer-p is non-nil for a buffer owned by another workspace."
  (let ((buf (get-buffer-create "*fo-foreign*")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (setq-local zettel-workspace--owning-workspace "other-ws"))
          (should (zettel-workspace--foreign-owned-buffer-p buf "this-ws")))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-core-foreign-owned-buffer-p/same-owner ()
  "foreign-owned-buffer-p is nil for a buffer owned by the same workspace."
  (let ((buf (get-buffer-create "*fo-own*")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (setq-local zettel-workspace--owning-workspace "this-ws"))
          (should-not (zettel-workspace--foreign-owned-buffer-p buf "this-ws")))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-core-foreign-owned-buffer-p/no-owner ()
  "foreign-owned-buffer-p is nil for an unowned buffer (e.g. magit/file)."
  (let ((buf (get-buffer-create "*fo-unowned*")))
    (unwind-protect
        (should-not (zettel-workspace--foreign-owned-buffer-p buf "this-ws"))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-core-foreign-owned-buffer-p/dead-buffer ()
  "foreign-owned-buffer-p is nil for a dead buffer."
  (let ((buf (get-buffer-create "*fo-dead*")))
    (with-current-buffer buf
      (setq-local zettel-workspace--owning-workspace "other-ws"))
    (kill-buffer buf)
    (should-not (zettel-workspace--foreign-owned-buffer-p buf "this-ws"))))

;;;; ---- Tests: workspace-name prefix ----

(ert-deftest zettel-workspace-test-workspace-prefix-env-set ()
  "workspace-prefix falls back to the legacy CLAUDE_WORKSPACE_PREFIX."
  (cl-letf (((symbol-function 'getenv)
             (lambda (k) (and (equal k "CLAUDE_WORKSPACE_PREFIX") "ABC"))))
    (should (equal (zettel-workspace--workspace-prefix) "ABC"))))

(ert-deftest zettel-workspace-test-workspace-prefix-new-env-set ()
  "workspace-prefix returns the AGENT_WORKSPACE_PREFIX value when set."
  (cl-letf (((symbol-function 'getenv)
             (lambda (k) (and (equal k "AGENT_WORKSPACE_PREFIX") "AWP"))))
    (should (equal (zettel-workspace--workspace-prefix) "AWP"))))

(ert-deftest zettel-workspace-test-workspace-prefix-new-env-wins-over-legacy ()
  "workspace-prefix prefers AGENT_WORKSPACE_PREFIX over the legacy var."
  (cl-letf (((symbol-function 'getenv)
             (lambda (k) (cond ((equal k "AGENT_WORKSPACE_PREFIX") "AWP")
                               ((equal k "CLAUDE_WORKSPACE_PREFIX") "ABC")))))
    (should (equal (zettel-workspace--workspace-prefix) "AWP"))))

(ert-deftest zettel-workspace-test-workspace-prefix-empty-new-env-falls-back ()
  "workspace-prefix treats an empty AGENT_WORKSPACE_PREFIX as unset."
  (cl-letf (((symbol-function 'getenv)
             (lambda (k) (cond ((equal k "AGENT_WORKSPACE_PREFIX") "")
                               ((equal k "CLAUDE_WORKSPACE_PREFIX") "ABC")))))
    (should (equal (zettel-workspace--workspace-prefix) "ABC"))))

(ert-deftest zettel-workspace-test-workspace-prefix-env-unset ()
  "workspace-prefix returns the empty string when the env var is unset."
  (cl-letf (((symbol-function 'getenv) (lambda (_) nil)))
    (should (equal (zettel-workspace--workspace-prefix) ""))))

;;;; ---- Tests: Buffer background color (moved from overlay.el) ----

(ert-deftest zettel-workspace-test-set-buffer-background-remaps-default-and-fringe ()
  "set-buffer-background remaps both the default and fringe faces."
  (zettel-workspace-test--with-temp-buffer " *test-bg*"
    (let ((remapped-faces nil))
      (cl-letf (((symbol-function 'face-remap-add-relative)
                 (lambda (face &rest props)
                   (push (list face props) remapped-faces))))
        (zettel-workspace--set-buffer-background "#1e1e1e")
        (should (= (length remapped-faces) 2))
        (should (assq 'default remapped-faces))
        (should (assq 'fringe remapped-faces))))))

(ert-deftest zettel-workspace-test-set-buffer-background-applies-passed-color ()
  "set-buffer-background passes its COLOR argument through as the :background."
  (zettel-workspace-test--with-temp-buffer " *test-bg-hex*"
    (let ((hex-used nil))
      (cl-letf (((symbol-function 'face-remap-add-relative)
                 (lambda (_face &rest props)
                   (setq hex-used (plist-get props :background)))))
        (zettel-workspace--set-buffer-background "#0f0f0f")
        (should (equal hex-used "#0f0f0f"))))))

(ert-deftest zettel-workspace-test-set-buffer-background-different-colors-differ ()
  "Different colors passed to set-buffer-background produce different :background
values."
  (let (hex-a hex-b)
    (zettel-workspace-test--with-temp-buffer " *test-bg-diff-a*"
      (cl-letf (((symbol-function 'face-remap-add-relative)
                 (lambda (_face &rest props)
                   (setq hex-a (plist-get props :background)))))
        (zettel-workspace--set-buffer-background "#0f0f0f")))
    (zettel-workspace-test--with-temp-buffer " *test-bg-diff-b*"
      (cl-letf (((symbol-function 'face-remap-add-relative)
                 (lambda (_face &rest props)
                   (setq hex-b (plist-get props :background)))))
        (zettel-workspace--set-buffer-background "#1e1e1e")))
    (should-not (equal hex-a hex-b))))

(ert-deftest zettel-workspace-test-set-buffer-background-returns-removable-cookies ()
  "set-buffer-background returns the cookies that take both remappings back."
  (zettel-workspace-test--with-temp-buffer " *test-bg-cookies*"
    ;; Act
    (let ((cookies (zettel-workspace--set-buffer-background "#1e1e1e")))
      (mapc #'face-remap-remove-relative cookies)
      ;; Assert
      (should (= (length cookies) 2))
      (should-not (assq 'default face-remapping-alist))
      (should-not (assq 'fringe face-remapping-alist)))))

;;;; ---- Tests: swapping a buffer's ground ----

(defmacro zettel-workspace-test-ground-swap--with-buffer (&rest body)
  "Run BODY in a fresh buffer, `logs' collecting every canonical log line."
  (declare (indent 0))
  `(let ((logs nil))
     (cl-letf (((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logs)))
       (zettel-workspace-test--with-temp-buffer " *test-ground-swap*" ,@body))))

(ert-deftest zettel-workspace-test-ground-swap-first-paint-records-color-and-cookies ()
  "A buffer never painted is painted, and its record holds the color and PAINT's
cookies."
  (zettel-workspace-test-ground-swap--with-buffer
    ;; Act
    (let ((painted (zettel-workspace--ground-swap 'scope "elisp.test.paint" nil "#123456"
                                            #'zettel-workspace--set-buffer-background)))
      ;; Assert
      (should (equal (car painted) "#123456"))
      (should (= (length (cdr painted)) 2))
      (should (equal (zettel-workspace-test--remapped-backgrounds 'default) '("#123456"))))))

(ert-deftest zettel-workspace-test-ground-swap-same-color-keeps-the-record ()
  "A repaint in the color already worn returns the same record, calls no PAINT and
logs nothing."
  (zettel-workspace-test-ground-swap--with-buffer
    ;; Arrange
    (let ((painted (zettel-workspace--ground-swap 'scope "elisp.test.paint" nil "#123456"
                                            #'zettel-workspace--set-buffer-background))
          (calls 0))
      (setq logs nil)
      ;; Act
      (let ((again (zettel-workspace--ground-swap 'scope "elisp.test.paint" painted "#123456"
                                            (lambda (_color) (cl-incf calls) nil))))
        ;; Assert
        (should (eq again painted))
        (should (= calls 0))
        (should-not logs)))))

(ert-deftest zettel-workspace-test-ground-swap-new-color-never-stacks ()
  "A repaint in a new color takes the old remaps back, so only the new color's
remain."
  (zettel-workspace-test-ground-swap--with-buffer
    ;; Arrange
    (let ((painted (zettel-workspace--ground-swap 'scope "elisp.test.paint" nil "#123456"
                                            #'zettel-workspace--set-buffer-background)))
      ;; Act
      (setq painted (zettel-workspace--ground-swap 'scope "elisp.test.paint" painted "#abcdef"
                                             #'zettel-workspace--set-buffer-background))
      (zettel-workspace--ground-swap 'scope "elisp.test.paint" painted "#0a0a0a"
                               #'zettel-workspace--set-buffer-background)
      ;; Assert
      (should (equal (list (zettel-workspace-test--remapped-backgrounds 'default)
                           (zettel-workspace-test--remapped-backgrounds 'fringe))
                     '(("#0a0a0a") ("#0a0a0a")))))))

(ert-deftest zettel-workspace-test-ground-swap-takes-the-old-back-before-painting ()
  "PAINT runs only once the old remaps are gone, so it never sees them."
  (zettel-workspace-test-ground-swap--with-buffer
    ;; Arrange
    (let ((painted (zettel-workspace--ground-swap 'scope "elisp.test.paint" nil "#123456"
                                            #'zettel-workspace--set-buffer-background))
          (seen 'unset))
      ;; Act
      (zettel-workspace--ground-swap 'scope "elisp.test.paint" painted "#abcdef"
                               (lambda (_color)
                                 (setq seen (zettel-workspace-test--remapped-backgrounds 'default))
                                 nil))
      ;; Assert
      (should (null seen)))))

(ert-deftest zettel-workspace-test-ground-swap-logs-event-buffer-and-colors ()
  "A paint is recorded under EVENT with the buffer, the new color and the one it
replaced."
  (zettel-workspace-test-ground-swap--with-buffer
    ;; Arrange
    (let ((painted (zettel-workspace--ground-swap 'scope "elisp.test.paint" nil "#123456"
                                            #'zettel-workspace--set-buffer-background)))
      (setq logs nil)
      ;; Act
      (zettel-workspace--ground-swap 'scope "elisp.test.paint" painted "#abcdef"
                               #'zettel-workspace--set-buffer-background)
      ;; Assert
      (should (equal logs
                     '("elisp.test.paint buffer= *test-ground-swap* color=#abcdef from=\"#123456\""))))))

(ert-deftest zettel-workspace-test-ground-swap-every-ground-painter-shares-it ()
  "The composer and the minibuffer each paint through the one swap, under their own
record."
  ;; Arrange
  (let ((events nil))
    (cl-letf (((symbol-function 'zettel-workspace--ground-swap)
               (lambda (_scope event _painted color _paint)
                 (push event events)
                 (cons color nil))))
      (with-temp-buffer
        ;; Act
        (zettel-workspace--input-paint)
        (zettel-workspace-minibuffer-ground-paint)
        ;; Assert
        (should (equal (list zettel-workspace--input-painted zettel-workspace--minibuffer-ground-painted)
                       (list (list (zettel-workspace--input-fill-color))
                             (list zettel-workspace-input-background))))))
    (should (equal (reverse events) '("elisp.input.paint" "elisp.minibuffer-ground.paint")))))

;;;; ---- Tests: harness-injected (meta) prompt spans ----

(ert-deftest zettel-workspace-test-meta-wrap-brackets-the-text ()
  "`zettel-workspace--meta-wrap' brackets TEXT with the open/close markers."
  (should (equal (zettel-workspace--meta-wrap "injected")
                 (concat zettel-workspace--meta-open "injected" zettel-workspace--meta-close))))

(ert-deftest zettel-workspace-test-meta-wrap-keeps-the-text-verbatim ()
  "The wrapped span still carries its text intact — the agent reads it."
  (should (string-match-p (regexp-quote "read the file at /x/metaprompt.md")
                          (zettel-workspace--meta-wrap "read the file at /x/metaprompt.md"))))

(ert-deftest zettel-workspace-test-meta-markers-are-html-comments ()
  "Both markers are inert HTML comments, so no renderer treats them as content."
  (should (string-prefix-p "<!--" zettel-workspace--meta-open))
  (should (string-suffix-p "-->" zettel-workspace--meta-open))
  (should (string-prefix-p "<!--" zettel-workspace--meta-close))
  (should (string-suffix-p "-->" zettel-workspace--meta-close)))

;;;; ---- Tests: kill-cause attribution ----

(ert-deftest zettel-workspace-test-kill-cause-str-unbound-is-loud-bug-marker ()
  "An unbound kill-cause renders as a self-documenting BUG marker, so an
unattributed teardown is visible in the log rather than silently blank."
  (let ((zettel-workspace--kill-cause nil))
    (should (equal (zettel-workspace--kill-cause-str)
                   "unattributed(BUG: bind zettel-workspace--kill-cause)"))))

(ert-deftest zettel-workspace-test-kill-cause-str-returns-bound-cause ()
  "A let-bound kill-cause is returned verbatim for the log line."
  (let ((zettel-workspace--kill-cause "interactive kill command (test)"))
    (should (equal (zettel-workspace--kill-cause-str)
                   "interactive kill command (test)"))))

;;;; ---- Tests: assert-main-thread ----

(ert-deftest zettel-workspace-test-assert-main-thread-passes-on-main ()
  "assert-main-thread is a nil-returning no-op on the main thread."
  (should-not (zettel-workspace--assert-main-thread "op-x")))

(ert-deftest zettel-workspace-test-assert-main-thread-signals-off-main ()
  "assert-main-thread signals on a worker thread, naming the operation."
  ;; Arrange — capture the outcome of a genuine non-main-thread call.
  (let ((outcome nil))
    ;; Act.
    (thread-join
     (make-thread
      (lambda ()
        (setq outcome
              (condition-case err
                  (zettel-workspace--assert-main-thread "op-x")
                (error (error-message-string err)))))))
    ;; Assert — the guard fired and the message names the operation.
    (should (stringp outcome))
    (should (string-match-p "REFUSING op-x off the main thread" outcome))))

;;;; ---- Tests: log-sink routability ----

(ert-deftest zettel-workspace-test-log-routable-rejects-nil-workspace ()
  "nil is the ladder's global-sink value, never a routable workspace."
  (zettel-workspace-test--with-clean-state
    (should-not (zettel-workspace--ws-log-routable-p nil))))

(ert-deftest zettel-workspace-test-log-routable-rejects-unregistered-name ()
  "A name absent from the workspace hash owns no durable sink."
  (zettel-workspace-test--with-clean-state
    (should-not (zettel-workspace--ws-log-routable-p "never-registered"))))

(ert-deftest zettel-workspace-test-log-routable-rejects-persp-placeholder ()
  "A registered entry without `:project-dir' is a placeholder, not a sink."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "none" :repl-state :inactive)
    (should-not (zettel-workspace--ws-log-routable-p "none"))))

(ert-deftest zettel-workspace-test-log-dir-truename-walks-the-path-once ()
  "A directory's canonical spelling is resolved once, not on every record."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((dir (make-temp-file "zettel-workspace-log-dir" t))
          (walks 0)
          (after-first nil))
      (unwind-protect
          ;; `file-truename' recurses through its own symbol, so one
          ;; resolution counts several calls; what is pinned is that later
          ;; lookups add none.
          (cl-letf* ((real (symbol-function 'file-truename))
                     ((symbol-function 'file-truename)
                      (lambda (&rest args) (cl-incf walks) (apply real args))))
            (zettel-workspace--log-dir-truename dir)
            (setq after-first walks)
            ;; Act
            (zettel-workspace--log-dir-truename dir)
            (zettel-workspace--log-dir-truename dir)
            ;; Assert
            (should (> after-first 0))
            (should (= walks after-first)))
        (delete-directory dir)))))

(ert-deftest zettel-workspace-test-log-dir-truename-forgets-a-directory-that-vanished ()
  "A remembered directory that has since gone answers nil, not its old spelling."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((dir (make-temp-file "zettel-workspace-log-dir" t)))
      (should (zettel-workspace--log-dir-truename dir))
      ;; Act
      (delete-directory dir)
      ;; Assert
      (should-not (zettel-workspace--log-dir-truename dir)))))

(ert-deftest zettel-workspace-test-log-dir-truename-routes-a-recreated-directory-again ()
  "A directory that vanished and came back is answered again."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((dir (make-temp-file "zettel-workspace-log-dir" t)))
      (unwind-protect
          (progn
            (zettel-workspace--log-dir-truename dir)
            (delete-directory dir)
            (zettel-workspace--log-dir-truename dir)
            ;; Act
            (make-directory dir)
            ;; Assert
            (should (zettel-workspace--log-dir-truename dir)))
        (delete-directory dir)))))

(ert-deftest zettel-workspace-test-log-dir-truename-is-canonical ()
  "The remembered spelling is the directory's canonical one, without a trailing
slash."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((dir (make-temp-file "zettel-workspace-log-dir" t)))
      (unwind-protect
          ;; Act / Assert
          (should (equal (zettel-workspace--log-dir-truename (file-name-as-directory dir))
                         (directory-file-name (file-truename dir))))
        (delete-directory dir)))))

(ert-deftest zettel-workspace-test-log-dir-truename-does-not-remember-a-missing-directory ()
  "A directory that does not exist yet is asked again, so it routes once it
appears."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let* ((parent (make-temp-file "zettel-workspace-log-dir" t))
           (dir (expand-file-name "later" parent)))
      (unwind-protect
          (progn
            (should-not (zettel-workspace--log-dir-truename dir))
            ;; Act
            (make-directory dir)
            ;; Assert
            (should (zettel-workspace--log-dir-truename dir)))
        (delete-directory parent t)))))

(ert-deftest zettel-workspace-test-log-routable-rejects-vanished-project-dir ()
  "A registered `:project-dir' that no longer exists owns no sink."
  (zettel-workspace-test--with-clean-state
    (let ((project (make-temp-file "zettel-workspace-routable-gone-" t)))
      (zettel-workspace--ws-put "gone-ws" :project-dir project)
      (delete-directory project t)
      (should-not (zettel-workspace--ws-log-routable-p "gone-ws")))))

(ert-deftest zettel-workspace-test-log-routable-rejects-a-project-dir-that-vanished-after-routing ()
  "A workspace that routed once and whose directory then went owns no sink."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((project (make-temp-file "zettel-workspace-routable-went-" t)))
      (zettel-workspace--ws-put "went-ws" :project-dir project)
      (should (zettel-workspace--ws-log-routable-p "went-ws"))
      ;; Act
      (delete-directory project t)
      ;; Assert
      (should-not (zettel-workspace--ws-log-routable-p "went-ws")))))

(ert-deftest zettel-workspace-test-log-routable-accepts-registered-workspace ()
  "A registered workspace with an existing project directory owns a sink."
  (zettel-workspace-test--with-clean-state
    (let ((project (make-temp-file "zettel-workspace-routable-ok-" t)))
      (unwind-protect
          (should (zettel-workspace--ws-log-routable-p
                   (progn (zettel-workspace--ws-put "real-ws" :project-dir project)
                          "real-ws")))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-log-routable-refusal-matches-identity-signal ()
  "A non-nil ws the predicate refuses is one the identity resolver signals on.
Pins the two against drift: the predicate exists so callers can avoid
violating the invariant, which only holds while they agree."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "placeholder-ws" :repl-state :inactive)
    (should-not (zettel-workspace--ws-log-routable-p "placeholder-ws"))
    (should-error (zettel-workspace--workspace-log-identity "placeholder-ws"))))

(ert-deftest zettel-workspace-test-log-routable-acceptance-matches-identity-success ()
  "A ws the predicate accepts never makes the identity resolver signal."
  (zettel-workspace-test--with-clean-state
    (let ((project (make-temp-file "zettel-workspace-routable-agree-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "agree-ws" :project-dir project)
            (should (zettel-workspace--ws-log-routable-p "agree-ws"))
            (should (plist-get (zettel-workspace--workspace-log-identity "agree-ws")
                               :workspace-dir-hash)))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-log-from-persp-placeholder-reaches-global-sink ()
  "A log line emitted while a persp placeholder is current must not signal.
Regression for the boot failure: `zettel-workspace--ws-current-name' answers
persp-mode's \"none\" outside any workspace, and routing that name into the
ladder made a debug line abort `doom-init-ui-hook'."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "none"))
                ((symbol-function 'message) #'ignore))
        (zettel-workspace--log (zettel-workspace--ws-current-log-name) "placeholder probe")
        (with-temp-buffer
          (insert-file-contents path)
          (should (string-match-p "placeholder probe" (buffer-string))))))))

(ert-deftest zettel-workspace-test-frame-lifecycle-formats-have-central-reasons ()
  "Workspace-free frame lifecycle records have documented central ownership."
  ;; Arrange.
  (let ((cases
         '(("before-persp-deactivate: entry ws=nil cache=nil"
            . "perspective deactivation can precede workspace selection")
           ("on-window-change"
            . "frame-wide window reconciliation can run without an agent workspace")
           ("sync-panels: entry windows=1"
            . "frame-wide orphan-panel reconciliation spans workspaces")
           ("elisp.notes.popup-predicate: buffer=\"notes\" file=nil match=nil"
            . "popup classification is process-wide"))))
    ;; Act / Assert.
    (dolist (case cases)
      (should (equal (zettel-workspace--central-log-reason (car case))
                     (cdr case))))))

;;;; ---- Tests: unroutable workspaces fail loudly ----

(ert-deftest zettel-workspace-test-context-log-scope-resolves-the-buffer-owner ()
  "A context-scoped site inherits its owning composer or panel workspace."
  ;; Arrange
  (let ((zettel-workspace--log-context-workspace nil)
        (zettel-workspace-log-to-file t))
    (with-temp-buffer
      (setq-local zettel-workspace--owning-workspace "buffer-ws")
      (cl-letf (((symbol-function 'zettel-workspace--ws-log-routable-p)
                 (lambda (ws) (equal ws "buffer-ws"))))
        ;; Act / Assert
        (should (equal (zettel-workspace--capture-log-scope
                        '(:zettel-workspace-context "transport can be process-wide"))
                       "buffer-ws"))))))

(ert-deftest zettel-workspace-test-context-log-scope-resolves-the-current-workspace ()
  "A context-scoped site outside an owned buffer inherits the active workspace."
  ;; Arrange
  (let ((zettel-workspace--log-context-workspace nil)
        (zettel-workspace-log-to-file t)
        (zettel-workspace--owning-workspace nil))
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-log-name)
               (lambda () "current-ws"))
              ((symbol-function 'zettel-workspace--ws-log-routable-p)
               (lambda (ws) (equal ws "current-ws"))))
      ;; Act / Assert
      (should (equal (zettel-workspace--capture-log-scope
                      '(:zettel-workspace-context "transport can be process-wide"))
                     "current-ws")))))

(ert-deftest zettel-workspace-test-explicit-log-workspace-wins-over-the-buffer-owner ()
  "An explicit workspace is never replaced by the current buffer's owner."
  ;; Arrange
  (let ((zettel-workspace--log-context-workspace nil)
        (zettel-workspace-log-to-file t))
    (with-temp-buffer
      (setq-local zettel-workspace--owning-workspace "buffer-ws")
      (cl-letf (((symbol-function 'zettel-workspace--ws-log-routable-p)
                 (lambda (ws) (member ws '("explicit-ws" "buffer-ws")))))
        ;; Act / Assert
        (should (equal (zettel-workspace--capture-log-scope "explicit-ws")
                       "explicit-ws"))))))

(ert-deftest zettel-workspace-test-explicit-central-log-scope-uses-the-global-sink ()
  "A reasoned central marker routes globally even from a workspace buffer."
  ;; Arrange
  (let ((zettel-workspace-log-to-file t)
        (sink-workspace :unset))
    (with-temp-buffer
      (setq-local zettel-workspace--owning-workspace "buffer-ws")
      (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file)
                 (lambda (_record _level ws) (setq sink-workspace ws)))
                ((symbol-function 'message) #'ignore))
        ;; Act
        (zettel-workspace--info
         '(:zettel-workspace-central "daemon lifecycle spans workspaces")
         "central event")
        ;; Assert
        (should (null sink-workspace))))))

(ert-deftest zettel-workspace-test-deleted-worktree-does-not-abort-its-caller ()
  "A workspace whose sink vanished must not take its logging caller down."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((project (make-temp-file "zettel-workspace-vanished-" t))
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        (zettel-workspace--ws-put "vanished-ws" :project-dir project)
        (delete-directory project t)
        (cl-letf (((symbol-function 'display-warning) #'ignore))
          ;; Act / Assert: a returned record, not a signal.
          (should (zettel-workspace--log "vanished-ws" "line after the worktree went away")))))))

(defmacro zettel-workspace-test--with-dir-vanishing-after-routing (ws &rest body)
  "Run BODY with WS registered at a directory removed right after routing.
The directory exists when `zettel-workspace--resolve-log-workspace' routes the
record and is gone before the record is stamped or written, as a worktree
another process removes is."
  (declare (indent 1))
  `(let ((project (make-temp-file "zettel-workspace-vanish-mid-record-" t))
         (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
     (zettel-workspace--ws-put ,ws :project-dir project)
     (should (zettel-workspace--ws-log-routable-p ,ws))
     (cl-letf* ((real-resolve (symbol-function 'zettel-workspace--resolve-log-workspace))
                ((symbol-function 'zettel-workspace--resolve-log-workspace)
                 (lambda (&rest args)
                   (prog1 (apply real-resolve args)
                     (when (file-directory-p project)
                       (delete-directory project t)))))
                ((symbol-function 'display-warning) #'ignore))
       ,@body)))

(ert-deftest zettel-workspace-test-a-directory-vanishing-mid-record-does-not-signal ()
  "A worktree removed between routing and writing never signals into the caller."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (zettel-workspace-test--with-dir-vanishing-after-routing "mid-record-ws"
        ;; Act / Assert: a returned record, not a signal.
        (should (zettel-workspace--info "mid-record-ws" "elisp.test.mid-record payload"))))))

(ert-deftest zettel-workspace-test-a-directory-vanishing-mid-record-lands-the-original-centrally ()
  "The record a vanished worktree could not host is written centrally, naming its
workspace."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (zettel-workspace-test--with-dir-vanishing-after-routing "mid-record-ws"
        ;; Act
        (zettel-workspace--info "mid-record-ws" "elisp.test.mid-record payload"))
      ;; Assert
      (let ((record (zettel-workspace-test--log-record-for path "elisp-test-mid-record")))
        (should (equal (alist-get 'unroutable_workspace record) "mid-record-ws"))))))

(ert-deftest zettel-workspace-test-a-directory-vanishing-mid-record-announces-the-fallback ()
  "The vanish is announced once, as any other central fallback is."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (zettel-workspace-test--with-dir-vanishing-after-routing "mid-record-ws"
        ;; Act
        (zettel-workspace--info "mid-record-ws" "elisp.test.mid-record payload"))
      ;; Assert
      (let ((record (zettel-workspace-test--log-record-for path "log-central-fallback")))
        (should (equal (alist-get 'unroutable_workspace record) "mid-record-ws"))))))

(defmacro zettel-workspace-test--with-tree-departing-under-a-standing-root (ws &rest body)
  "Run BODY with WS registered at a root whose `.claude' goes as its link is
re-made.
The root still stands, as it does for the whole of a removal that deletes
it last; the `.claude/emacs' directory the link needs is missing."
  (declare (indent 1))
  `(let ((project (make-temp-file "zettel-workspace-departing-tree-" t))
         (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
     (unwind-protect
         (progn
           (zettel-workspace--ws-put ,ws :project-dir project)
           (cl-letf (((symbol-function 'zettel-workspace--workspace-emacs-log-target)
                      (lambda (_ws)
                        (signal 'file-missing
                                (list "Creating directory" "No such file or directory"
                                      (expand-file-name ".claude/emacs" project)))))
                     ((symbol-function 'display-warning) #'ignore))
             ,@body))
       (delete-directory project t))))

(ert-deftest zettel-workspace-test-a-tree-departing-under-a-standing-root-does-not-signal ()
  "A removal under way, its root still standing, never signals into the logging
caller."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (zettel-workspace-test--with-tree-departing-under-a-standing-root "departing-ws"
        ;; Act / Assert: a returned record, not a signal.
        (should (zettel-workspace--info "departing-ws" "elisp.test.departing payload"))))))

(ert-deftest zettel-workspace-test-a-tree-departing-under-a-standing-root-lands-the-record-centrally ()
  "The record a departing tree could not host is written centrally, naming its
workspace."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (zettel-workspace-test--with-tree-departing-under-a-standing-root "departing-ws"
        ;; Act
        (zettel-workspace--info "departing-ws" "elisp.test.departing payload"))
      ;; Assert
      (let ((record (zettel-workspace-test--log-record-for path "elisp-test-departing")))
        (should (equal (alist-get 'unroutable_workspace record) "departing-ws"))))))

(ert-deftest zettel-workspace-test-a-tree-departing-under-a-standing-root-announces-the-fallback ()
  "The fallback names the missing path, as any other central fallback names its
reason."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (zettel-workspace-test--with-tree-departing-under-a-standing-root "departing-ws"
        ;; Act
        (zettel-workspace--info "departing-ws" "elisp.test.departing payload"))
      ;; Assert
      (let ((record (zettel-workspace-test--log-record-for path "log-central-fallback")))
        (should (equal (alist-get 'unroutable_workspace record) "departing-ws"))
        (should (string-search ".claude/emacs" (alist-get 'message record)))))))

(ert-deftest zettel-workspace-test-log-tree-departing-is-a-missing-path-below-the-root ()
  "A missing path below the workspace's root is a departing tree."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace--ws-put "tree-ws" :project-dir "/tmp/zettel-workspace-tree-root")
    ;; Act / Assert
    (should (zettel-workspace--log-tree-departing-p
             "tree-ws" '(file-missing "Creating directory" "No such file or directory"
                     "/tmp/zettel-workspace-tree-root/.claude/emacs")))))

(ert-deftest zettel-workspace-test-log-tree-departing-is-not-a-missing-path-elsewhere ()
  "A missing path outside the workspace's tree is not."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace--ws-put "tree-ws" :project-dir "/tmp/zettel-workspace-tree-root")
    ;; Act / Assert
    (should-not (zettel-workspace--log-tree-departing-p
             "tree-ws" '(file-missing "Opening output file" "No such file or directory"
                     "/tmp/zettel-workspace-elsewhere/emacs.log")))))

(ert-deftest zettel-workspace-test-log-tree-departing-is-not-a-sibling-sharing-the-roots-prefix ()
  "A sibling whose name merely starts with the root's is not inside it."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace--ws-put "tree-ws" :project-dir "/tmp/zettel-workspace-tree-root")
    ;; Act / Assert
    (should-not (zettel-workspace--log-tree-departing-p
             "tree-ws" '(file-missing "Creating directory" "No such file or directory"
                     "/tmp/zettel-workspace-tree-root-sibling/.claude")))))

(ert-deftest zettel-workspace-test-log-tree-departing-is-not-another-file-error ()
  "Only a missing path is a departure; a refused one is not."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace--ws-put "tree-ws" :project-dir "/tmp/zettel-workspace-tree-root")
    ;; Act / Assert
    (should-not (zettel-workspace--log-tree-departing-p
             "tree-ws" '(file-error "Creating directory" "Permission denied"
                     "/tmp/zettel-workspace-tree-root/.claude/emacs")))))

(ert-deftest zettel-workspace-test-a-missing-path-outside-the-tree-while-routable-is-signalled ()
  "A `file-missing' naming no path of the workspace's tree is not rerouted."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      ;; Arrange
      (let ((project (make-temp-file "zettel-workspace-missing-elsewhere-" t)))
        (unwind-protect
            (progn
              (zettel-workspace--ws-put "elsewhere-ws" :project-dir project)
              (cl-letf (((symbol-function 'zettel-workspace--workspace-emacs-log-target)
                         (lambda (_ws)
                           (signal 'file-missing
                                   (list "Opening output file" "No such file or directory"
                                         "/tmp/zettel-workspace-runtime-target/emacs.log")))))
                ;; Act / Assert
                (should-error (zettel-workspace--info "elsewhere-ws" "elisp.test.elsewhere payload")
                              :type 'file-missing)))
          (delete-directory project t))))))

(ert-deftest zettel-workspace-test-a-sink-failure-while-still-routable-is-signalled ()
  "A write failure for a workspace that still owns its sink is not rerouted."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      ;; Arrange
      (let ((project (make-temp-file "zettel-workspace-sink-broken-" t)))
        (unwind-protect
            (progn
              (zettel-workspace--ws-put "sink-broken-ws" :project-dir project)
              (cl-letf (((symbol-function 'zettel-workspace--workspace-emacs-log-target)
                         (lambda (_ws) (error "simulated sink failure"))))
                ;; Act / Assert
                (should-error (zettel-workspace--info "sink-broken-ws" "elisp.test.broken payload"))))
          (delete-directory project t))))))

(ert-deftest zettel-workspace-test-deleted-worktree-records-the-central-fallback-at-info ()
  "A REGISTERED directory that is gone is announced at INFO, unconfirmed.
Only the daemon saying the workspace is still open makes it a WARN, and
`zettel-workspace-stale-sink-confirm' records that itself (owner ruling,
2026-11-16)."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      ;; Arrange
      (let ((project (make-temp-file "zettel-workspace-vanished-record-" t))
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        (zettel-workspace--ws-put "vanished-record-ws" :project-dir project)
        (delete-directory project t)
        (cl-letf (((symbol-function 'zettel-workspace-stale-sink-confirm) #'ignore))
          ;; Act
          (zettel-workspace--log "vanished-record-ws" "line after the worktree went away"))
        ;; Assert
        (let ((record (zettel-workspace-test--log-record-for path "log-central-fallback")))
          (should (equal (alist-get 'level record) "info")))))))

(ert-deftest zettel-workspace-test-no-durable-home-records-the-central-fallback-at-info ()
  "A workspace with no durable home of its own is ordinary, announced at INFO."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      ;; Arrange
      (let ((zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        (cl-letf (((symbol-function 'display-warning) #'ignore))
          ;; Act
          (zettel-workspace--log "unregistered-record-ws" "line from a homeless workspace"))
        ;; Assert
        (let ((record (zettel-workspace-test--log-record-for path "log-central-fallback")))
          (should (equal (alist-get 'level record) "info")))))))

(ert-deftest zettel-workspace-test-stale-registration-is-classified-apart ()
  "A registered directory that is GONE classifies as a stale registry row."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((project (make-temp-file "zettel-workspace-class-stale-" t)))
      (zettel-workspace--ws-put "class-stale-ws" :project-dir project)
      (delete-directory project t)
      ;; Act / Assert
      (should (eq (zettel-workspace--central-log-fallback-class "class-stale-ws")
                  'stale-registration)))))

(defmacro zettel-workspace-test--with-gone-workspace (ws &rest body)
  "Run BODY with WS registered at a directory that is already gone."
  (declare (indent 1))
  `(let ((project (make-temp-file "zettel-workspace-class-gone-" t)))
     (zettel-workspace--ws-put ,ws :project-dir project)
     (delete-directory project t)
     ,@body))

(ert-deftest zettel-workspace-test-a-gone-directory-of-a-merging-row-is-a-merge-departure ()
  "A worktree gone while the roster says a merge is taking it is the merge's work."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-gone-workspace "class-merging-ws"
      (cl-letf (((symbol-function 'zettel-workspace-roster-row-for-ws)
                 (lambda (_ws) (list :status (list :arm :merging :value nil)))))
        ;; Act / Assert
        (should (eq (zettel-workspace--central-log-fallback-class "class-merging-ws")
                    'merge-departure))))))

(ert-deftest zettel-workspace-test-a-gone-directory-of-a-merged-row-is-a-merge-departure ()
  "A worktree gone after the roster said the merge landed is the merge's work."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-gone-workspace "class-merged-ws"
      (cl-letf (((symbol-function 'zettel-workspace-roster-row-for-ws)
                 (lambda (_ws) (list :status (list :arm :merged :value nil)))))
        ;; Act / Assert
        (should (eq (zettel-workspace--central-log-fallback-class "class-merged-ws")
                    'merge-departure))))))

(ert-deftest zettel-workspace-test-a-gone-directory-of-a-landed-row-is-a-merge-departure ()
  "A worktree gone after the merge landed is the merge='s, whatever the status
says.
2026-11-14: the landing='s session stand-down moved the row to `:inactive'
while it stayed open for the deploy, and its records warned stale-registration."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-gone-workspace "class-landed-ws"
      (cl-letf (((symbol-function 'zettel-workspace-roster-row-for-ws)
                 (lambda (_ws) (list :status (list :arm :inactive :value nil)
                                     :finished (list :finished nil)
                                     :when (list :arm :merged :value (list :at-ms 1000))))))
        ;; Act / Assert
        (should (eq (zettel-workspace--central-log-fallback-class "class-landed-ws")
                    'merge-departure))))))

(ert-deftest zettel-workspace-test-a-landed-row-detaches-the-workspace-sink ()
  "A workspace whose merge landed is detached: its sink touches nothing in the
tree."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace-roster-row-for-ws)
               (lambda (_ws) (list :status (list :arm :inactive :value nil)
                                   :finished (list :finished nil)
                                   :when (list :arm :merged :value (list :at-ms 1000))))))
      ;; Act / Assert
      (should (zettel-workspace--log-workspace-detached-p "class-landed-ws")))))

(ert-deftest zettel-workspace-test-a-fallback-names-the-operation-that-met-it ()
  "The fallback record names the operation and level of the record that fell back."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        (zettel-workspace-test--with-gone-workspace "class-caller-ws"
          (cl-letf (((symbol-function 'display-warning) #'ignore))
            ;; Act
            (zettel-workspace--info "class-caller-ws" "elisp.test.caller-site ws={ws}" :ws "class-caller-ws")))
        ;; Assert
        (let ((record (zettel-workspace-test--log-record-for path "log-central-fallback")))
          (should (string-search "operation=zettel.elisp-test-caller-site-ws-s level=info written=t"
                                 (alist-get 'message record))))))))

(ert-deftest zettel-workspace-test-a-fallback-says-when-the-record-that-met-it-is-dropped ()
  "A fallback met by a record the file level drops says it was not written."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        (zettel-workspace-test--with-gone-workspace "class-dropped-ws"
          (cl-letf (((symbol-function 'display-warning) #'ignore))
            (let ((zettel-workspace-log-file-level 'info))
              ;; Act
              (zettel-workspace--log "class-dropped-ws" "elisp.test.dropped-site"))))
        ;; Assert
        (let ((record (zettel-workspace-test--log-record-for path "log-central-fallback")))
          (should (string-search "operation=zettel.elisp-test-dropped-site level=debug written=nil"
                                 (alist-get 'message record))))))))

(ert-deftest zettel-workspace-test-a-gone-directory-of-a-closed-row-is-a-merge-departure ()
  "A worktree gone with a row the daemon closed is that departure finishing."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-gone-workspace "class-closed-ws"
      (cl-letf (((symbol-function 'zettel-workspace-roster-row-for-ws)
                 (lambda (_ws) (list :status (list :arm :ready :value nil)
                                     :finished (list :finished t)))))
        ;; Act / Assert
        (should (eq (zettel-workspace--central-log-fallback-class "class-closed-ws")
                    'merge-departure))))))

(ert-deftest zettel-workspace-test-a-gone-directory-under-a-merging-composer-is-a-merge-departure ()
  "The workspace's own host composer saying merging is the same report."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-gone-workspace "class-composer-ws"
      (cl-letf (((symbol-function 'zettel-workspace-roster-row-for-ws) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace-host--live-composer-arm)
                 (lambda (_ws) :merging)))
        ;; Act / Assert
        (should (eq (zettel-workspace--central-log-fallback-class "class-composer-ws")
                    'merge-departure))))))

(ert-deftest zettel-workspace-test-a-gone-directory-of-an-idle-open-row-is-still-stale ()
  "No merge reported, row open: the missing directory is still a stale registry
row."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-gone-workspace "class-idle-ws"
      (cl-letf (((symbol-function 'zettel-workspace-roster-row-for-ws)
                 (lambda (_ws) (list :status (list :arm :ready :value nil)
                                     :finished (list :finished nil))))
                ((symbol-function 'zettel-workspace-host--live-composer-arm)
                 (lambda (_ws) :open)))
        ;; Act / Assert
        (should (eq (zettel-workspace--central-log-fallback-class "class-idle-ws")
                    'stale-registration))))))

(ert-deftest zettel-workspace-test-a-merge-departure-fallback-is-info-without-a-popup ()
  "The merge's own removal is announced at INFO, and raises no popup."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal))
            (popups 0))
        (zettel-workspace-test--with-gone-workspace "class-merge-info-ws"
          (cl-letf (((symbol-function 'zettel-workspace-roster-row-for-ws)
                     (lambda (_ws) (list :status (list :arm :merging :value nil))))
                    ((symbol-function 'display-warning)
                     (lambda (&rest _) (cl-incf popups))))
            ;; Act
            (zettel-workspace--log "class-merge-info-ws" "line after the merge removed the worktree")))
        ;; Assert
        (let ((record (zettel-workspace-test--log-record-for path "log-central-fallback")))
          (should (equal (list (alist-get 'level record) popups) '("info" 0))))))))

(ert-deftest zettel-workspace-test-unregistered-workspace-is-classified-as-homeless ()
  "A name with no registration at all owns no durable home, and that is all."
  (zettel-workspace-test--with-clean-state
    ;; Arrange / Act / Assert
    (should (eq (zettel-workspace--central-log-fallback-class "class-unregistered-ws")
                'no-durable-home))))

(ert-deftest zettel-workspace-test-present-directory-is-classified-as-homeless ()
  "A registered directory that still EXISTS is never a stale registry row."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((project (make-temp-file "zettel-workspace-class-present-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "class-present-ws" :project-dir project)
            ;; Act / Assert
            (should (eq (zettel-workspace--central-log-fallback-class "class-present-ws")
                        'no-durable-home)))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-ordered-departure-is-classified-apart ()
  "A directory that went because the editor asked is not a stale registry row."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((project (make-temp-file "zettel-workspace-class-departing-" t))
          (zettel-workspace--departed-log-workspaces (make-hash-table :test #'equal)))
      (zettel-workspace--ws-put "class-departing-ws" :project-dir project)
      (delete-directory project t)
      (zettel-workspace--log-note-workspace-departing "class-departing-ws")
      ;; Act / Assert
      (should (eq (zettel-workspace--central-log-fallback-class "class-departing-ws")
                  'ordered-departure)))))

(ert-deftest zettel-workspace-test-ordered-departure-records-the-central-fallback-at-info ()
  "The trailing records of a departure the editor ordered are ordinary."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      ;; Arrange
      (let ((project (make-temp-file "zettel-workspace-departing-record-" t))
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal))
            (zettel-workspace--departed-log-workspaces (make-hash-table :test #'equal)))
        (zettel-workspace--ws-put "departing-record-ws" :project-dir project)
        (delete-directory project t)
        (zettel-workspace--log-note-workspace-departing "departing-record-ws")
        (cl-letf (((symbol-function 'display-warning) #'ignore))
          ;; Act
          (zettel-workspace--log "departing-record-ws" "line from a departing workspace"))
        ;; Assert
        (let ((record (zettel-workspace-test--log-record-for path "log-central-fallback")))
          (should (equal (alist-get 'level record) "info")))))))

(ert-deftest zettel-workspace-test-ordered-departure-raises-no-popup ()
  "No workspace the user already asked to destroy interrupts them about it."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      ;; Arrange
      (let ((project (make-temp-file "zettel-workspace-departing-popup-" t))
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal))
            (zettel-workspace--departed-log-workspaces (make-hash-table :test #'equal))
            (warned nil))
        (zettel-workspace--ws-put "departing-popup-ws" :project-dir project)
        (delete-directory project t)
        (zettel-workspace--log-note-workspace-departing "departing-popup-ws")
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (&rest _) (setq warned t))))
          ;; Act
          (zettel-workspace--log "departing-popup-ws" "line from a departing workspace"))
        ;; Assert
        (should-not warned)))))

(ert-deftest zettel-workspace-test-a-refused-departure-is-not-an-excuse ()
  "A destructive verb the daemon refused withdraws the order it recorded."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((project (make-temp-file "zettel-workspace-class-refused-" t))
          (zettel-workspace--departed-log-workspaces (make-hash-table :test #'equal)))
      (zettel-workspace--ws-put "class-refused-ws" :project-dir project)
      (delete-directory project t)
      (zettel-workspace--log-note-workspace-departing "class-refused-ws")
      ;; Act
      (zettel-workspace--log-forget-workspace-departure "class-refused-ws")
      ;; Assert
      (should (eq (zettel-workspace--central-log-fallback-class "class-refused-ws")
                  'stale-registration)))))

(ert-deftest zettel-workspace-test-registering-a-directory-forgets-an-earlier-departure ()
  "A name is reusable, and the new tenant inherits none of the old one's exit."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((first (make-temp-file "zettel-workspace-class-reused-first-" t))
          (second (make-temp-file "zettel-workspace-class-reused-second-" t))
          (zettel-workspace--departed-log-workspaces (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "class-reused-ws" :project-dir first)
            (delete-directory first t)
            (zettel-workspace--log-note-workspace-departing "class-reused-ws")
            ;; Act: a workspace arrives under the same name, then loses its own
            ;; directory with nothing having asked for it to go.
            (zettel-workspace--ws-put "class-reused-ws" :project-dir second)
            (delete-directory second t)
            ;; Assert
            (should (eq (zettel-workspace--central-log-fallback-class "class-reused-ws")
                        'stale-registration)))
        (when (file-directory-p second) (delete-directory second t))))))

(ert-deftest zettel-workspace-test-registering-a-directory-forgets-the-spent-claim ()
  "The one announcement a name is owed is owed again to its next tenant."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((project (make-temp-file "zettel-workspace-claim-reused-" t))
          (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal))
          (zettel-workspace--departed-log-workspaces (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (puthash "claim-reused-ws" t zettel-workspace--unroutable-log-workspaces)
            ;; Act
            (zettel-workspace--ws-put "claim-reused-ws" :project-dir project)
            ;; Assert
            (should (zettel-workspace--claim-central-log-fallback "claim-reused-ws")))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-deleted-worktree-fallback-names-the-workspace ()
  "The announcement says WHICH workspace lost its sink."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((project (make-temp-file "zettel-workspace-vanished-named-" t))
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        (zettel-workspace--ws-put "vanished-named-ws" :project-dir project)
        (delete-directory project t)
        (cl-letf (((symbol-function 'display-warning) #'ignore))
          ;; Act
          (zettel-workspace--log "vanished-named-ws" "line after the worktree went away"))
        ;; Assert
        (let ((record (zettel-workspace-test--log-record-for path "log-central-fallback")))
          (should (equal (alist-get 'unroutable_workspace record)
                         "vanished-named-ws")))))))

(ert-deftest zettel-workspace-test-unroutable-workspace-original-reaches-the-global-sink ()
  "The workspace-owned record lands centrally rather than being dropped."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        (cl-letf (((symbol-function 'display-warning) #'ignore))
          ;; Act
          (zettel-workspace--log "no-such-ws" "owned payload"))
        ;; Assert
        (with-temp-buffer
          (insert-file-contents path)
          (should (string-match-p "owned payload" (buffer-string))))))))

(ert-deftest zettel-workspace-test-unroutable-workspace-original-names-the-workspace ()
  "The rerouted original still says which workspace it is about."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        (cl-letf (((symbol-function 'display-warning) #'ignore))
          ;; Act
          (zettel-workspace--log "no-such-ws" "elisp.test.marked payload"))
        ;; Assert
        (let ((record (zettel-workspace-test--log-record-for path "elisp-test-marked")))
          (should (equal (alist-get 'unroutable_workspace record) "no-such-ws")))))))

(ert-deftest zettel-workspace-test-unroutable-workspace-original-claims-no-sink-identity ()
  "The rerouted original is central, so it carries no workspace identity."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        (cl-letf (((symbol-function 'display-warning) #'ignore))
          ;; Act
          (zettel-workspace--log "no-such-ws" "elisp.test.identity payload"))
        ;; Assert
        (let ((record (zettel-workspace-test--log-record-for path "elisp-test-identity")))
          (should-not (alist-get 'workspace_id record)))))))

(ert-deftest zettel-workspace-test-unroutable-workspace-record-names-the-operation ()
  "The routing-error record identifies the logger site that failed."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      ;; Arrange
      (let ((zettel-workspace--log-context-workspace nil)
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        (cl-letf (((symbol-function 'zettel-workspace--buffer-owner) (lambda (_buffer) nil))
                  ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil))
                  ((symbol-function 'display-warning) #'ignore))
          ;; Act
          (zettel-workspace--log nil "elisp.test.unattributed value={value}" :value "x"))
        ;; Assert
        (let ((record (zettel-workspace-test--log-record-for path "log-routing-error")))
          (should (string-match-p
                   "original-operation=zettel.elisp-test-unattributed-value-s"
                   (alist-get 'message record))))))))

(ert-deftest zettel-workspace-test-central-fallback-keeps-the-request-id ()
  "The announcement remains correlated to the request edge that exposed it."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      ;; Arrange
      (let ((zettel-workspace--log-context-request-id "request-1")
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        (cl-letf (((symbol-function 'display-warning) #'ignore))
          ;; Act
          (zettel-workspace--log "no-such-ws" "owned event"))
        ;; Assert
        (let ((record (zettel-workspace-test--log-record-for path "log-central-fallback")))
          (should (equal (alist-get 'request_id record) "request-1")))))))

(ert-deftest zettel-workspace-test-unattributed-record-still-records-the-routing-error ()
  "A record naming NO workspace is missing attribution, and still says so.
No directory can supply what the call site never named, so this fact keeps
its ERROR while an unavailable directory does not."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      ;; Arrange
      (let ((zettel-workspace--log-context-workspace nil)
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        (cl-letf (((symbol-function 'zettel-workspace--buffer-owner) (lambda (_buffer) nil))
                  ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil))
                  ((symbol-function 'display-warning) #'ignore))
          ;; Act
          (zettel-workspace--log nil "elisp.test.unattributed-still-errors"))
        ;; Assert
        (let ((record (zettel-workspace-test--log-record-for path "log-routing-error")))
          (should (equal (alist-get 'level record) "error")))))))

(ert-deftest zettel-workspace-test-stale-registration-asks-the-daemon-with-its-directory ()
  "A registered directory that is GONE is asked of the daemon, never popped up
here."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      ;; Arrange
      (let ((project (make-temp-file "zettel-workspace-stale-asked-" t))
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal))
            (asked nil)
            (warnings 0))
        (zettel-workspace--ws-put "stale-asked-ws" :project-dir project)
        (delete-directory project t)
        (cl-letf (((symbol-function 'zettel-workspace-stale-sink-confirm)
                   (lambda (ws dir) (push (list ws dir) asked)))
                  ((symbol-function 'display-warning)
                   (lambda (&rest _) (cl-incf warnings))))
          ;; Act
          (zettel-workspace--log "stale-asked-ws" "probe"))
        ;; Assert
        (should (equal asked (list (list "stale-asked-ws" project))))
        (should (= warnings 0))))))

(ert-deftest zettel-workspace-test-stale-registration-asks-the-daemon-only-once ()
  "Repeated records about one stale row are each recorded, and asked about once."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      ;; Arrange
      (let ((project (make-temp-file "zettel-workspace-stale-once-" t))
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal))
            (asks 0))
        (zettel-workspace--ws-put "stale-once-ws" :project-dir project)
        (delete-directory project t)
        (cl-letf (((symbol-function 'zettel-workspace-stale-sink-confirm)
                   (lambda (&rest _) (cl-incf asks))))
          ;; Act
          (dotimes (_ 5)
            (zettel-workspace--log "stale-once-ws" "repeated probe")))
        ;; Assert
        (should (= asks 1))))))

(ert-deftest zettel-workspace-test-unregistered-workspace-raises-no-user-warning ()
  "A name that owns no registration at all must not interrupt the user."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      ;; Arrange
      (let ((zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal))
            (warnings 0))
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (&rest _) (cl-incf warnings))))
          ;; Act
          (zettel-workspace--log "no-such-ws" "probe"))
        ;; Assert
        (should (= warnings 0))))))

(ert-deftest zettel-workspace-test-present-directory-without-a-sink-raises-no-warning ()
  "A registered directory that still exists is ordinary, popup or not."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      ;; Arrange
      (let ((project (make-temp-file "zettel-workspace-present-nosink-" t))
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal))
            (warnings 0))
        (unwind-protect
            (progn
              (zettel-workspace--ws-put "present-nosink-ws" :project-dir project)
              (cl-letf (((symbol-function 'zettel-workspace--ws-dir-hash-cached)
                         (lambda (_ws) nil))
                        ((symbol-function 'display-warning)
                         (lambda (&rest _) (cl-incf warnings))))
                ;; Act
                (zettel-workspace--log "present-nosink-ws" "probe"))
              ;; Assert
              (should (= warnings 0)))
          (delete-directory project t))))))

(ert-deftest zettel-workspace-test-routable-workspace-still-uses-its-own-target ()
  "The hard routing invariant does not disturb a routable workspace."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-still-routed-" t))
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "routed-ws" :project-dir project)
            (let ((zettel-workspace-log-to-file t))
              (cl-letf (((symbol-function 'message) #'ignore))
                (zettel-workspace--log "routed-ws" "owned line")))
            (should (plist-get (zettel-workspace--workspace-log-target-entry "routed-ws")
                               :target)))
        (delete-directory project t)))))

;;;; ---- Tests: pseudo-perspectives are classified, not warned about ----
;;
;; persp-mode's own perspectives are not Zettel workspaces, so a record
;; attributed to one is routed globally by `zettel-workspace--log-sink-workspace'
;; without a warning.  Screening at the router (rather than at each producer)
;; is what stops an unscreened producer from putting the warning back.

(ert-deftest zettel-workspace-test-pseudo-workspace-record-emits-no-warning ()
  "Doom's startup perspective owns no sink and that is not an anomaly."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((+workspaces-main "main")
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        ;; Act
        (cl-letf (((symbol-function 'message) #'ignore))
          (zettel-workspace--log "main" "startup perspective probe"))
        ;; Assert
        (with-temp-buffer
          (insert-file-contents path)
          (should-not (string-match-p "unroutable log workspace" (buffer-string))))))))

(ert-deftest zettel-workspace-test-persp-nil-name-record-emits-no-warning ()
  "persp-mode's nil perspective is the other built-in and warns no more than main."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((persp-nil-name "none")
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        ;; Act
        (cl-letf (((symbol-function 'message) #'ignore))
          (zettel-workspace--log "none" "nil perspective probe"))
        ;; Assert
        (with-temp-buffer
          (insert-file-contents path)
          (should-not (string-match-p "unroutable log workspace" (buffer-string))))))))

(ert-deftest zettel-workspace-test-pseudo-workspace-record-reaches-global-sink ()
  "Demoting the attribution must not drop the record."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((+workspaces-main "main")
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        ;; Act
        (cl-letf (((symbol-function 'message) #'ignore))
          (zettel-workspace--log "main" "still recorded globally"))
        ;; Assert
        (with-temp-buffer
          (insert-file-contents path)
          (should (string-match-p "still recorded globally" (buffer-string))))))))

(ert-deftest zettel-workspace-test-pseudo-workspace-name-is-preserved-on-the-record ()
  "The routed record still says which perspective it was about."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((+workspaces-main "main")
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        ;; Act
        (cl-letf (((symbol-function 'message) #'ignore))
          (zettel-workspace--log "main" "named probe"))
        ;; Assert
        (with-temp-buffer
          (insert-file-contents path)
          (should (string-match-p "\"pseudo_workspace\":\"main\"" (buffer-string))))))))

(ert-deftest zettel-workspace-test-pseudo-workspace-record-carries-no-workspace-identity ()
  "A globally-routed pseudo record must not claim a workspace sink identity."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((+workspaces-main "main")
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        ;; Act
        (cl-letf (((symbol-function 'message) #'ignore))
          (zettel-workspace--log "main" "identity probe"))
        ;; Assert
        (with-temp-buffer
          (insert-file-contents path)
          (should-not (string-match-p "workspace_id" (buffer-string))))))))

(ert-deftest zettel-workspace-test-pseudo-name-owns-no-sink-even-when-registered ()
  "A persp built-in never owns a sink, whatever got registered under its name.

THIS REVERSES A PRIOR RULE, deliberately.  The test that stood here asserted
`the pseudo screen never outranks a real registration of the same name', and
that rule is what let the defect through: on 2026-08-11 the live registry
held `main' -> \".../marcos-pr-remediation/\" and
`none' -> \".../slack-cee-ceac-integration-shj/\", so both built-ins were
routable and 60 of 60 `recovery-slo:' records in each of those two
workspaces' durable logs named the perspective instead of the workspace.
The reversal costs nothing real: persp-mode owns \"none\" and Doom owns
\"main\", so a Zettel workspace cannot hold either name without
colliding with the perspective itself."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-real-main-" t))
           (+workspaces-main "main")
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (puthash "main" (list :project-dir project)
                     zettel-workspace--workspaces)
            ;; Act / Assert
            (should-not (zettel-workspace--ws-log-routable-p "main"))
            (should-not (zettel-workspace--log-sink-workspace "main")))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-pseudo-name-cannot-shadow-a-real-workspace-sink ()
  "A registered pseudo sharing a real workspace's dir never wins its sink.
The shadowing this pins is the one that was measured: the reverse lookup in
`zettel-workspace--log-canonical-workspace' walks the registry for a dir match,
and
with the pseudo routable it could return the perspective for a path that
belongs to a workspace."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-shadowed-" t))
           (+workspaces-main "main"))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "real-ws" :project-dir project)
            (puthash "main" (list :project-dir (file-name-as-directory project))
                     zettel-workspace--workspaces)
            ;; Act
            (let ((resolved (zettel-workspace--log-canonical-workspace project)))
              ;; Assert
              (should (equal "real-ws" resolved))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-log-identity-resolver-still-signals-when-called-directly ()
  "The invariant itself is unchanged; only the ladder screens before calling it.
Keeping this coverage means a direct caller that skips the screen is still
caught loudly."
  (zettel-workspace-test--with-clean-state
    (should-error (zettel-workspace--workspace-log-identity "never-registered"))))

;;;; ---- Tests: the log sink does not instrument itself ----

(ert-deftest zettel-workspace-test-workspace-scoped-record-emits-no-buffer-name-record ()
  "Writing one workspace-scoped record must not produce a second record.
`zettel-workspace--append-workspace-log' documents that it does not instrument
its
own buffer resolution, but the buffer is NAMED by
`zettel-workspace--buffer-name',
which logged — so every workspace-scoped line emitted a `buffer-name:' line
too.  In production that doubling put `buffer-name: suffix=-log' third in the
log at 71,425 records."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((project (make-temp-file "zettel-workspace-no-amplify-" t))
            (zettel-workspace--workspace-log-buffer-enabled t)
            (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
        (unwind-protect
            (progn
              (zettel-workspace--ws-put "amp-ws" :project-dir project)
              (cl-letf (((symbol-function 'message) #'ignore))
                (zettel-workspace--log "amp-ws" "single line"))
              (with-temp-buffer
                (insert-file-contents path)
                (should (= 0 (cl-count-if
                              (lambda (l) (string-match-p "buffer-name: suffix=-log" l))
                              (split-string (buffer-string) "\n" t))))))
          (delete-directory project t))))))

(ert-deftest zettel-workspace-test-buffer-name-still-logs-for-ordinary-callers ()
  "Silencing the sink's own path must not silence genuine callers."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      ;; `zettel-workspace--buffer-name' reports on the verbose rung, so the durable
      ;; threshold is opened: the subject is the sink's self-silencing, not the
      ;; level gate.
      (let ((zettel-workspace-log-file-level 'debug)
            (project (make-temp-file "zettel-workspace-still-logs-" t)))
        (unwind-protect
            (progn
              (zettel-workspace--ws-put "named-ws" :project-dir project)
              (cl-letf (((symbol-function 'message) #'ignore))
                (zettel-workspace--buffer-name "-view" "named-ws"))
              (let ((workspace-path
                     (plist-get (zettel-workspace--workspace-log-target-entry "named-ws")
                                :target)))
                (with-temp-buffer
                  (insert-file-contents workspace-path)
                  (should (string-match-p "buffer-name: suffix=-view"
                                          (buffer-string))))))
          (delete-directory project t))))))

;;;; ---- Tests: keyed timer registry ----

(defmacro zettel-workspace-test--with-timer-registry (&rest body)
  "Run BODY against fresh, isolated timer registries.
Any timer BODY armed is cancelled on the way out, so no real timer
survives into the rest of the batch run."
  (declare (indent 0))
  `(let ((zettel-workspace--timers nil)
         (zettel-workspace--keyed-timers nil))
     (unwind-protect (progn ,@body)
       (zettel-workspace--cancel-all-timers))))

(defun zettel-workspace-test--armed-timer ()
  "Return a genuinely scheduled timer that will not fire during the run."
  (run-with-timer 3600 nil #'ignore))

(defvar zettel-workspace-test--fake-heartbeat-arm-count 0
  "Number of times `zettel-workspace-test--arm-fake-heartbeat' has been called.")

(defun zettel-workspace-test--arm-fake-heartbeat ()
  "Arm a stand-in heartbeat under `:test-heartbeat', counting the call."
  (setq zettel-workspace-test--fake-heartbeat-arm-count
        (1+ zettel-workspace-test--fake-heartbeat-arm-count))
  (zettel-workspace--register-timer :test-heartbeat (zettel-workspace-test--armed-timer)))

(defun zettel-workspace-test--arm-fn-that-arms-nothing ()
  "Stand in for an arm function that runs but leaves its key un-armed."
  nil)

(ert-deftest zettel-workspace-test-register-timer-replaces-rather-than-stacks ()
  "Re-arming a key cancels the prior timer instead of stacking a duplicate."
  ;; Arrange
  (zettel-workspace-test--with-timer-registry
    (let ((first (zettel-workspace--register-timer :test-key (zettel-workspace-test--armed-timer))))
      ;; Act
      (let ((second (zettel-workspace--register-timer :test-key (zettel-workspace-test--armed-timer))))
        ;; Assert
        (should (equal 1 (length zettel-workspace--timers)))
        (should (equal 1 (length zettel-workspace--keyed-timers)))
        (should (eq second (cdr (assq :test-key zettel-workspace--keyed-timers))))
        (should-not (memq first timer-list))))))

(ert-deftest zettel-workspace-test-cancel-all-then-one-arm-per-key-yields-one-each ()
  "Cancel-all followed by a single arm per key leaves exactly one timer per key."
  ;; Arrange
  (zettel-workspace-test--with-timer-registry
    (zettel-workspace--register-timer :key-a (zettel-workspace-test--armed-timer))
    (zettel-workspace--register-timer :key-b (zettel-workspace-test--armed-timer))
    (zettel-workspace--cancel-all-timers)
    ;; Act
    (zettel-workspace--register-timer :key-a (zettel-workspace-test--armed-timer))
    (zettel-workspace--register-timer :key-b (zettel-workspace-test--armed-timer))
    ;; Assert
    (should (equal 2 (length zettel-workspace--timers)))
    (should (equal 2 (length zettel-workspace--keyed-timers)))
    (should (zettel-workspace--timer-armed-p :key-a))
    (should (zettel-workspace--timer-armed-p :key-b))))

(ert-deftest zettel-workspace-test-cancel-all-timers-clears-the-keyed-registry ()
  "Cancel-all empties the keyed registry, not just the flat timer list."
  ;; Arrange
  (zettel-workspace-test--with-timer-registry
    (zettel-workspace--register-timer :test-key (zettel-workspace-test--armed-timer))
    ;; Act
    (zettel-workspace--cancel-all-timers)
    ;; Assert
    (should (null zettel-workspace--keyed-timers))))

(ert-deftest zettel-workspace-test-cancel-timer-key-deregisters-only-that-key ()
  "Cancelling one key leaves every other key's timer armed."
  ;; Arrange
  (zettel-workspace-test--with-timer-registry
    (zettel-workspace--register-timer :key-a (zettel-workspace-test--armed-timer))
    (zettel-workspace--register-timer :key-b (zettel-workspace-test--armed-timer))
    ;; Act
    (should (zettel-workspace--cancel-timer-key :key-a))
    ;; Assert
    (should-not (zettel-workspace--timer-armed-p :key-a))
    (should (zettel-workspace--timer-armed-p :key-b))))

(ert-deftest zettel-workspace-test-register-timer-signals-on-a-non-timer ()
  "A caller handing something that is not a timer is a bug and must signal."
  ;; Arrange
  (zettel-workspace-test--with-timer-registry
    ;; Act / Assert
    (should-error (zettel-workspace--register-timer :test-key "not-a-timer") :type 'error)
    (should (null zettel-workspace--keyed-timers))))

(ert-deftest zettel-workspace-test-register-timer-signals-on-a-nil-key ()
  "A nil KEY would make the registry unaddressable, so it must signal."
  ;; Arrange
  (zettel-workspace-test--with-timer-registry
    (let ((timer (zettel-workspace-test--armed-timer)))
      (unwind-protect
          ;; Act / Assert
          (should-error (zettel-workspace--register-timer nil timer) :type 'error)
        (cancel-timer timer)))))

;;;; ---- Tests: heartbeat assertion ----

(ert-deftest zettel-workspace-test-assert-heartbeat-rearms-a-stranded-key ()
  "A key with no live timer is re-armed through its owner's arm function."
  ;; Arrange
  (zettel-workspace-test--with-timer-registry
    (let ((zettel-workspace--required-timer-keys
           '((:test-heartbeat . zettel-workspace-test--arm-fake-heartbeat)))
          (zettel-workspace-test--fake-heartbeat-arm-count 0))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn) (lambda (&rest _) nil))
                ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil)))
        ;; Act
        (let ((result (zettel-workspace--assert-heartbeat-armed)))
          ;; Assert
          (should (equal '(:test-heartbeat) (plist-get result :rearmed)))
          (should (equal 1 zettel-workspace-test--fake-heartbeat-arm-count))
          (should (zettel-workspace--timer-armed-p :test-heartbeat)))))))


(ert-deftest zettel-workspace-test-assert-heartbeat-leaves-a-key-the-quiet-state-paused ()
  "A key the lid-closed quiet state paused is reported paused, not re-armed."
  ;; Arrange
  (zettel-workspace-test--with-timer-registry
    (let ((zettel-workspace--required-timer-keys
           '((:test-heartbeat . zettel-workspace-test--arm-fake-heartbeat)))
          (zettel-workspace--quiet-paused-timer-keys '(:test-heartbeat))
          (zettel-workspace-test--fake-heartbeat-arm-count 0))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn) (lambda (&rest _) nil))
                ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil)))
        ;; Act
        (let ((result (zettel-workspace--assert-heartbeat-armed)))
          ;; Assert
          (should (equal '(:test-heartbeat) (plist-get result :paused)))
          (should (null (plist-get result :rearmed)))
          (should (equal 0 zettel-workspace-test--fake-heartbeat-arm-count)))))))

(ert-deftest zettel-workspace-test-assert-heartbeat-records-the-stranded-key-at-info ()
  "The strand is still recorded naming the key, at info rather than warn."
  ;; Arrange
  (zettel-workspace-test--with-timer-registry
    (let ((infos nil)
          (zettel-workspace--required-timer-keys
           '((:test-heartbeat . zettel-workspace-test--arm-fake-heartbeat)))
          (zettel-workspace-test--fake-heartbeat-arm-count 0))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn) (lambda (&rest _) nil))
                ((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into infos)))
        ;; Act
        (zettel-workspace--assert-heartbeat-armed)
        ;; Assert
        (should (cl-some (lambda (i)
                           (string-match-p
                            "key=:test-heartbeat outcome=stranded arm-fn=zettel-workspace-test--arm-fake-heartbeat action=re-arming"
                            i))
                         infos))))))

(ert-deftest zettel-workspace-test-assert-heartbeat-records-the-rearm-at-info ()
  "A strand that heals reports `outcome=rearmed' at info, naming the key."
  ;; Arrange
  (zettel-workspace-test--with-timer-registry
    (let ((infos nil)
          (zettel-workspace--required-timer-keys
           '((:test-heartbeat . zettel-workspace-test--arm-fake-heartbeat)))
          (zettel-workspace-test--fake-heartbeat-arm-count 0))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn) (lambda (&rest _) nil))
                ((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into infos)))
        ;; Act
        (zettel-workspace--assert-heartbeat-armed)
        ;; Assert
        (should (cl-some (lambda (i)
                           (string-match-p
                            "key=:test-heartbeat outcome=rearmed arm-fn=zettel-workspace-test--arm-fake-heartbeat"
                            i))
                         infos))))))

(ert-deftest zettel-workspace-test-assert-heartbeat-does-not-warn-on-a-healed-strand ()
  "Strand-then-rearm is self-healing, so it must raise no WARNING at all."
  ;; Arrange
  (zettel-workspace-test--with-timer-registry
    (let ((warnings nil)
          (zettel-workspace--required-timer-keys
           '((:test-heartbeat . zettel-workspace-test--arm-fake-heartbeat)))
          (zettel-workspace-test--fake-heartbeat-arm-count 0))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warnings))
                ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace--assert-heartbeat-armed)
        ;; Assert
        (should (null warnings))))))

(ert-deftest zettel-workspace-test-assert-heartbeat-warns-when-the-rearm-fails ()
  "A key still un-armed after its arm function ran is a persisted fault: warn."
  ;; Arrange
  (zettel-workspace-test--with-timer-registry
    (let ((warnings nil)
          (zettel-workspace--required-timer-keys
           '((:test-heartbeat . zettel-workspace-test--arm-fn-that-arms-nothing))))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warnings))
                ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil)))
        ;; Act
        (let ((result (zettel-workspace--assert-heartbeat-armed)))
          ;; Assert
          (should (equal '(:test-heartbeat) (plist-get result :failed)))
          (should (cl-some (lambda (w)
                             (string-match-p "key=:test-heartbeat outcome=rearm-failed" w))
                           warnings)))))))

(ert-deftest zettel-workspace-test-assert-heartbeat-warns-on-an-unloaded-owner ()
  "An owner that cannot re-arm at all is a persisted fault: warn."
  ;; Arrange
  (zettel-workspace-test--with-timer-registry
    (let ((warnings nil)
          (zettel-workspace--required-timer-keys
           '((:test-heartbeat . zettel-workspace-test--arm-fn-that-does-not-exist))))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warnings))
                ((symbol-function 'zettel-workspace--emit-info) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace--assert-heartbeat-armed)
        ;; Assert
        (should (cl-some (lambda (w)
                           (string-match-p
                            "key=:test-heartbeat outcome=unavailable arm-fn=zettel-workspace-test--arm-fn-that-does-not-exist reason=owner-not-loaded"
                            w))
                         warnings))))))

(ert-deftest zettel-workspace-test-assert-heartbeat-is-quiet-when-all-armed ()
  "An already-armed contract produces no warning and no re-arm."
  ;; Arrange
  (zettel-workspace-test--with-timer-registry
    (let ((warnings nil)
          (zettel-workspace--required-timer-keys
           '((:test-heartbeat . zettel-workspace-test--arm-fake-heartbeat)))
          (zettel-workspace-test--fake-heartbeat-arm-count 0))
      (zettel-workspace--register-timer :test-heartbeat (zettel-workspace-test--armed-timer))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warnings)))
        ;; Act
        (let ((result (zettel-workspace--assert-heartbeat-armed)))
          ;; Assert
          (should (equal '(:test-heartbeat) (plist-get result :armed)))
          (should (null (plist-get result :rearmed)))
          (should (equal 0 zettel-workspace-test--fake-heartbeat-arm-count))
          (should (null warnings)))))))

(ert-deftest zettel-workspace-test-assert-heartbeat-reports-an-unloaded-owner ()
  "A key whose owner file is not loaded is reported, never silently passed."
  ;; Arrange
  (zettel-workspace-test--with-timer-registry
    (let ((zettel-workspace--required-timer-keys
           '((:test-heartbeat . zettel-workspace-test--arm-fn-that-does-not-exist))))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn) (lambda (&rest _) nil)))
        ;; Act
        (let ((result (zettel-workspace--assert-heartbeat-armed)))
          ;; Assert
          (should (equal '(:test-heartbeat) (plist-get result :unavailable))))))))

(ert-deftest zettel-workspace-test-heartbeat-assertion-defers-on-a-cold-load ()
  "A cold load (owners not yet defined) defers instead of erroring or stranding."
  ;; Arrange — this is exactly core.el's own load-time state in a fresh
  ;; batch process: core.el is evaluated before status.el and autosave.el
  ;; define the arm functions.
  (zettel-workspace-test--with-timer-registry
    (let ((zettel-workspace--required-timer-keys
           '((:test-heartbeat . zettel-workspace-test--arm-fn-that-does-not-exist)))
          (zettel-workspace--heartbeat-assert-deferral-timer nil)
          (scheduled nil))
      (cl-letf (((symbol-function 'run-with-idle-timer)
                 (lambda (&rest _) (setq scheduled t) (timer-create))))
        ;; Act
        (let ((outcome (zettel-workspace--assert-heartbeat-armed-when-owners-load)))
          ;; Assert
          (should (eq outcome :deferred))
          (should scheduled)
          (should (timerp zettel-workspace--heartbeat-assert-deferral-timer)))))))

(ert-deftest zettel-workspace-test-heartbeat-assertion-runs-immediately-when-owners-exist ()
  "With every arm function defined the check runs inline rather than deferring."
  ;; Arrange — a bare core.el hot-load into a RUNNING Emacs looks like this.
  (zettel-workspace-test--with-timer-registry
    (let ((zettel-workspace--required-timer-keys
           '((:test-heartbeat . zettel-workspace-test--arm-fake-heartbeat)))
          (zettel-workspace-test--fake-heartbeat-arm-count 0)
          (zettel-workspace--heartbeat-assert-deferral-timer nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn) (lambda (&rest _) nil)))
        ;; Act
        (let ((outcome (zettel-workspace--assert-heartbeat-armed-when-owners-load)))
          ;; Assert
          (should (eq :checked (car outcome)))
          (should (equal '(:test-heartbeat) (plist-get (cdr outcome) :rearmed)))
          (should (null zettel-workspace--heartbeat-assert-deferral-timer)))))))

(ert-deftest zettel-workspace-test-core-input-buffer-name-carries-the-title ()
  "The title rides after the identity segment, inside the name form."
  (should (equal (zettel-workspace--input-buffer-name "ws-1" "Refactor the codec")
                 "*agent-panel-input-ws-1 Refactor the codec*")))

(ert-deftest zettel-workspace-test-core-input-buffer-name-without-a-title-is-canonical ()
  "The row-name fallback adds nothing, so the name stays the bare one."
  (should (equal (zettel-workspace--input-buffer-name "ws-1" "ws-1")
                 "*agent-panel-input-ws-1*")))

(ert-deftest zettel-workspace-test-core-input-buffer-name-drops-asterisks-from-the-title ()
  "The asterisk is the name form's own delimiter and cannot ride a title."
  (should (equal (zettel-workspace--input-buffer-name "ws-1" "a*b")
                 "*agent-panel-input-ws-1 ab*")))

(ert-deftest zettel-workspace-test-core-titled-input-buffer-name-still-matches ()
  "A titled composer must still match the input buffer regexp."
  (should (string-match-p zettel-workspace--input-buffer-re
                          "*agent-panel-input-ws-1 Refactor the codec*")))


;;;; ---- Tests: the agent INPUT buffer name predicate ----
;;
;; The companion of the view predicate: together they are the two panels
;; the tab bar's full-vs-partial extent asks about (owner ruling 5).

(ert-deftest zettel-workspace-test-agent-input-buffer-name-p-matches-the-composer ()
  "An input composer buffer name is recognized."
  ;; Arrange / Act / Assert
  (should (zettel-workspace--agent-input-buffer-name-p "*agent-panel-input-my-ws*")))

(ert-deftest zettel-workspace-test-agent-input-buffer-name-p-matches-a-titled-composer ()
  "A composer whose name carries the daemon's display title is recognized."
  ;; Arrange / Act / Assert
  (should (zettel-workspace--agent-input-buffer-name-p
           "*agent-panel-input-my-ws Fix the tab bar*")))

(ert-deftest zettel-workspace-test-agent-input-buffer-name-p-rejects-the-webview ()
  "The webapp panel is not the input window."
  ;; Arrange / Act / Assert
  (should-not (zettel-workspace--agent-input-buffer-name-p "*agent-frontend-my-ws*")))

(ert-deftest zettel-workspace-test-agent-input-buffer-name-p-rejects-a-plain-buffer ()
  "An ordinary buffer name is not an input composer."
  ;; Arrange / Act / Assert
  (should-not (zettel-workspace--agent-input-buffer-name-p "*scratch*")))

(ert-deftest zettel-workspace-test-agent-input-buffer-name-p-rejects-a-non-string ()
  "A non-string name answers nil rather than signalling."
  ;; Arrange / Act / Assert
  (should-not (zettel-workspace--agent-input-buffer-name-p nil)))

(ert-deftest zettel-workspace-test-agent-input-buffer-p-is-the-buffer-shaped-form ()
  "The buffer-shaped form reads the buffer's own name."
  ;; Arrange
  (let ((buf (generate-new-buffer "*agent-panel-input-bufform*")))
    (unwind-protect
        ;; Act / Assert
        (should (zettel-workspace--agent-input-buffer-p buf))
      (kill-buffer buf))))

;;;; ---- Tests: keymaps a reload rebuilds ----

(ert-deftest zettel-workspace-test-defface-defines-the-face-with-its-spec ()
  "`zettel-workspace-defface' defines the face, with SPEC as its default spec."
  ;; Act
  (let ((face (zettel-workspace-defface 'zettel-workspace-test-defface-a
                '((t :foreground "#010203"))
                "A test face.")))
    ;; Assert
    (should (eq face 'zettel-workspace-test-defface-a))
    (should (facep 'zettel-workspace-test-defface-a))
    (should (equal (face-default-spec 'zettel-workspace-test-defface-a)
                   '((t :foreground "#010203"))))))

(ert-deftest zettel-workspace-test-defface-a-second-load-re-specs-the-face ()
  "A second definition with a new spec replaces the first, unlike `defface'."
  ;; Arrange
  (zettel-workspace-defface 'zettel-workspace-test-defface-b '((t :foreground "#000001")) "A test face.")
  ;; Act
  (zettel-workspace-defface 'zettel-workspace-test-defface-b '((t :foreground "#000002")) "A test face.")
  ;; Assert
  (should (equal (face-default-spec 'zettel-workspace-test-defface-b)
                 '((t :foreground "#000002")))))

(ert-deftest zettel-workspace-test-refill-keymap-keeps-the-keymap-object ()
  "The refilled map is the SAME object, so holders of it see the new chords."
  ;; Arrange
  (let* ((map (make-sparse-keymap))
         (held map))
    ;; Act
    (zettel-workspace-refill-keymap map (lambda (m) (define-key m (kbd "M-0") 'ignore)))
    ;; Assert
    (should (eq (lookup-key held (kbd "M-0")) 'ignore))))

(ert-deftest zettel-workspace-test-refill-keymap-adds-a-chord-an-earlier-fill-lacked ()
  "A chord the source gained since the first load is live after the refill."
  ;; Arrange
  (let ((map (make-sparse-keymap)))
    (zettel-workspace-refill-keymap map (lambda (m) (define-key m (kbd "M-1") 'ignore)))
    ;; Act
    (zettel-workspace-refill-keymap map (lambda (m)
                                    (define-key m (kbd "M-1") 'ignore)
                                    (define-key m (kbd "M-0") 'ding)))
    ;; Assert
    (should (eq (lookup-key map (kbd "M-0")) 'ding))))

(ert-deftest zettel-workspace-test-refill-keymap-drops-a-chord-the-source-removed ()
  "A chord the source no longer binds does not linger from an earlier load."
  ;; Arrange
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "M-9") 'ignore)
    ;; Act
    (zettel-workspace-refill-keymap map #'ignore)
    ;; Assert
    (should-not (lookup-key map (kbd "M-9")))))

(ert-deftest zettel-workspace-test-refill-keymap-keeps-the-parent ()
  "The map's parent survives the refill, as `define-derived-mode' set it."
  ;; Arrange
  (let ((parent (make-sparse-keymap))
        (map (make-sparse-keymap)))
    (set-keymap-parent map parent)
    ;; Act
    (zettel-workspace-refill-keymap map #'ignore)
    ;; Assert
    (should (eq (keymap-parent map) parent))))

(ert-deftest zettel-workspace-test-refill-keymap-returns-the-map ()
  "The refill answers the map it filled."
  (let ((map (make-sparse-keymap)))
    (should (eq (zettel-workspace-refill-keymap map #'ignore) map))))

(ert-deftest zettel-workspace-test-refill-keymap-rejects-a-non-keymap ()
  "A non-keymap is an invariant violation and fails hard, calling no fill."
  ;; Arrange
  (let ((called nil))
    ;; Act / Assert
    (should-error (zettel-workspace-refill-keymap '(not-a-keymap) (lambda (_) (setq called t))))
    (should-not called)))

;;;; ---- Tests: decisions recorded when they change ----

(defmacro zettel-workspace-test-core--recording-debug (var &rest body)
  "Run BODY with every DEBUG record's text collected into VAR, newest first."
  (declare (indent 1))
  `(let ((,var nil))
     (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                (zettel-workspace-test--record-into ,var)))
       ,@body)))

(ert-deftest zettel-workspace-test-core-a-first-decision-is-recorded ()
  "A decision made for the first time under its key is recorded."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-core--recording-debug logged
      ;; Act
      (zettel-workspace--log-decision '(tab a) :ready nil "decided {value}" :value "ready")
      ;; Assert
      (should (equal logged '("decided ready"))))))

(ert-deftest zettel-workspace-test-core-a-repeated-decision-is-not-recorded ()
  "The same decision again under its key is no change."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-core--recording-debug logged
      ;; One call site, decided twice.
      (let ((decide (lambda (decision)
                      (zettel-workspace--log-decision '(tab a) decision nil "decided {value}"
                                                :value (substring (symbol-name decision) 1)))))
        (funcall decide :ready)
        ;; Act
        (funcall decide :ready))
      ;; Assert
      (should (equal logged '("decided ready"))))))

(ert-deftest zettel-workspace-test-core-a-changed-decision-is-recorded ()
  "A decision that comes out differently is recorded."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-core--recording-debug logged
      (let ((decide (lambda (decision)
                      (zettel-workspace--log-decision '(tab a) decision nil "decided {value}"
                                                :value (substring (symbol-name decision) 1)))))
        (funcall decide :ready)
        ;; Act
        (funcall decide :thinking))
      ;; Assert
      (should (equal logged '("decided thinking" "decided ready"))))))

(ert-deftest zettel-workspace-test-core-decisions-under-different-keys-are-separate ()
  "One key's decision never silences another's."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-core--recording-debug logged
      (zettel-workspace--log-decision '(tab a) :ready nil "a {value}" :value "ready")
      ;; Act
      (zettel-workspace--log-decision '(tab b) :ready nil "b {value}" :value "ready")
      ;; Assert
      (should (equal logged '("b ready" "a ready"))))))

(ert-deftest zettel-workspace-test-core-a-recorded-decision-answers-t ()
  "The helper answers whether it wrote the record."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-core--recording-debug _logged
      ;; Act / Assert
      (let ((decide (lambda () (zettel-workspace--log-decision '(tab a) :ready nil "x"))))
        (should (eq t (funcall decide)))
        (should-not (funcall decide))))))

;;;; ---- Tests: cancelling a keyed timer ----

(ert-deftest zettel-workspace-test-core-a-cancel-with-nothing-to-cancel-records-nothing ()
  "Making sure a key holds no timer is not an event."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--keyed-timers nil))
      (zettel-workspace-test-core--recording-debug logged
        ;; Act
        (zettel-workspace--cancel-timer-key 'nothing-here)
        ;; Assert
        (should (null logged))))))

(ert-deftest zettel-workspace-test-core-a-cancel-that-cancels-is-recorded ()
  "A timer actually cancelled is recorded."
  (zettel-workspace-test--with-clean-state
    (let* ((timer (timer-create))
           (zettel-workspace--keyed-timers (list (cons 'k timer)))
           (zettel-workspace--timers (list timer)))
      (zettel-workspace-test-core--recording-debug logged
        ;; Act
        (zettel-workspace--cancel-timer-key 'k)
        ;; Assert
        (should (equal logged '("cancel-timer-key: key=k cancelled=t keyed-count=0")))))))

(provide 'test-core)

;;; test-core.el ends here

;;;; ---- Tests: durable log level threshold ----
;;
;; The knob exists because `zettel-debug' governs *Messages* only: the
;; verbose rung was reaching the file unconditionally, and nothing short of
;; the all-or-nothing kill-switch would stop it.  One edge per test.

(defmacro zettel-workspace-test--with-captured-file-writes (level &rest body)
  "Run BODY with `zettel-workspace-log-file-level' at LEVEL, collecting file
writes."
  (declare (indent 2))
  `(let ((writes 0)
         (zettel-workspace-log-to-file t)
         (zettel-workspace-log-file-level ,level))
     (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file)
                (lambda (&rest _args) (setq writes (1+ writes)))))
       ,@body)
     writes))

(ert-deftest zettel-workspace-test-log-file-level-info-drops-verbose ()
  "The info threshold drops debug-level verbose records."
  ;; Arrange / Act
  (let ((writes (zettel-workspace-test--with-captured-file-writes 'info
                  (zettel-workspace--log-verbose nil "chatter {value}" :value "x"))))
    ;; Assert
    (should (= writes 0))))

(ert-deftest zettel-workspace-test-log-file-level-debug-keeps-debug ()
  "The debug threshold records ordinary debug lines."
  ;; Arrange / Act
  (let ((writes (zettel-workspace-test--with-captured-file-writes 'debug
                  (zettel-workspace--log nil "ordinary {value}" :value "x"))))
    ;; Assert
    (should (= writes 1))))

(ert-deftest zettel-workspace-test-log-file-level-debug-persists-verbose ()
  "Verbose records persist with every other debug record."
  ;; Arrange / Act
  (let ((writes (zettel-workspace-test--with-captured-file-writes 'debug
                  (zettel-workspace--log-verbose nil "chatter {value}" :value "x"))))
    ;; Assert
    (should (= writes 1))))

(ert-deftest zettel-workspace-test-log-file-level-warn-drops-info ()
  "A warn threshold drops the info rung beneath it."
  ;; Arrange / Act
  (let ((writes (zettel-workspace-test--with-captured-file-writes 'warn
                  (zettel-workspace--info nil "notice {value}" :value "x"))))
    ;; Assert
    (should (= writes 0))))

(ert-deftest zettel-workspace-test-log-file-level-never-drops-errors ()
  "The most severe threshold still records errors."
  ;; Arrange / Act
  (let ((writes (zettel-workspace-test--with-captured-file-writes 'error
                  (ignore-errors (zettel-workspace--fatal nil "boom")))))
    ;; Assert
    (should (= writes 1))))

(ert-deftest zettel-workspace-test-log-file-level-rejects-an-unknown-record-level ()
  "An unrecognized record level fails instead of acquiring an implicit rank."
  ;; Arrange / Act / Assert
  (should-error
   (zettel-workspace--log-record-persists-p "no-such-level" "normal") :type 'error))

(ert-deftest zettel-workspace-test-log-file-level-verbose-follows-its-carried-level ()
  "Durable filtering uses level and never drops a debug verbose record."
  (let ((zettel-workspace-log-file-level 'debug))
    (should (zettel-workspace--log-record-persists-p "debug" "verbose"))))

(ert-deftest zettel-workspace-test-log-file-level-leaves-messages-visibility-alone ()
  "The durable threshold does not change what reaches *Messages*."
  ;; Arrange
  (let ((messaged nil)
        (zettel-workspace-log-to-file t)
        (zettel-workspace-log-file-level 'error)
        (zettel-debug 'verbose))
    (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file) #'ignore)
              ((symbol-function 'message)
               (lambda (&rest _args) (setq messaged t))))
      ;; Act — the record is far below the durable threshold.
      (zettel-workspace--log-verbose nil "chatter {value}" :value "x")
      ;; Assert — visibility is the other knob's business, and it still fired.
      (should messaged))))

;;;; ---- Tests: workspace log BUFFER threshold ----
;;
;; The buffers are read live by a human while debugging; the file is a forensic
;; record nobody reads top to bottom.  They are gated separately so a quiet
;; buffer never costs a complete file.

(defmacro zettel-workspace-test--with-log-buffer (ws &rest body)
  "Run BODY with WS's live log buffer enabled, returning its contents."
  (declare (indent 1))
  `(zettel-workspace-test--with-clean-state
     (let ((project (make-temp-file "zettel-workspace-buffer-level-" t))
           (buf nil))
       (unwind-protect
           (let ((zettel-workspace-log-to-file nil)
                 (zettel-debug nil))
             (zettel-workspace--ws-put ,ws :project-dir project)
             (let ((zettel-workspace--workspace-log-buffer-enabled t))
               ,@body)
             (setq buf (zettel-workspace--workspace-log-buffer ,ws))
             (with-current-buffer buf (buffer-string)))
         (when (buffer-live-p buf) (kill-buffer buf))
         (delete-directory project t)))))

(ert-deftest zettel-workspace-test-log-buffer-level-drops-verbose-by-default ()
  "Hot-path chatter stays out of the buffer a human is reading."
  ;; Arrange / Act
  (let ((contents (zettel-workspace-test--with-log-buffer "buf-level-ws"
                    (zettel-workspace--log-verbose "buf-level-ws" "chatter"))))
    ;; Assert
    (should (equal contents ""))))

(ert-deftest zettel-workspace-test-log-buffer-level-drops-ordinary-debug-by-default ()
  "The buffers are stricter than the file: they are for what went WRONG."
  ;; Arrange / Act
  (let ((contents (zettel-workspace-test--with-log-buffer "buf-level-ws"
                    (zettel-workspace--log "buf-level-ws" "ordinary"))))
    ;; Assert
    (should (equal contents ""))))

(ert-deftest zettel-workspace-test-log-buffer-level-keeps-warnings-by-default ()
  "A warning is exactly what the default threshold exists to surface."
  ;; Arrange / Act
  (let ((contents (zettel-workspace-test--with-log-buffer "buf-level-ws"
                    (zettel-workspace--warn "buf-level-ws" "something wrong"))))
    ;; Assert
    (should (string-match-p "something wrong" contents))))

(ert-deftest zettel-workspace-test-log-buffer-level-debug-follows-ordinary-activity ()
  "Lowering the buffer threshold puts the ordinary lines back."
  ;; Arrange / Act
  (let ((contents (let ((zettel-workspace-log-buffer-level 'debug))
                    (zettel-workspace-test--with-log-buffer "buf-level-ws"
                      (zettel-workspace--log "buf-level-ws" "ordinary")))))
    ;; Assert
    (should (string-match-p "ordinary" contents))))

(ert-deftest zettel-workspace-test-log-buffer-level-verbose-admits-chatter ()
  "Opening the buffer threshold puts the chatter back."
  ;; Arrange / Act
  (let ((contents (let ((zettel-workspace-log-buffer-level 'verbose))
                    (zettel-workspace-test--with-log-buffer "buf-level-ws"
                      (zettel-workspace--log-verbose "buf-level-ws" "chatter")))))
    ;; Assert
    (should (string-match-p "chatter" contents))))

(ert-deftest zettel-workspace-test-log-buffer-level-independent-of-the-file-level ()
  "A quiet buffer does not cost a complete file."
  ;; Arrange — the file admits a rung the buffer does not.
  (let ((writes 0)
        (zettel-workspace-log-to-file t)
        (zettel-workspace-log-file-level 'debug)
        (zettel-workspace-log-buffer-level 'warn))
    (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file)
               (lambda (&rest _args) (setq writes (1+ writes)))))
      ;; Act
      (zettel-workspace--log nil "ordinary")
      ;; Assert — the file recorded it even though no buffer would show it.
      (should (= writes 1)))))

;;;; ---- Tests: backend-initiation phase surfacing ----
;;
;; The backend-initiation ladder (artifact builds, launchd kickstarts, the
;; daemon spawn and the runtime bounce) is the ONE background flow allowed to
;; reach the echo area, and `zettel-workspace--backend-phase' is its only door.  A
;; regression here is invisible by construction: the user sees nothing at all
;; while a synchronous build blocks the frame.

(ert-deftest zettel-workspace-test-backend-output-tail-names-an-empty-capture ()
  "An empty capture is reported as empty rather than as an absent field."
  ;; Arrange / Act
  (let ((tail (zettel-workspace--backend-output-tail "")))
    ;; Assert
    (should (equal tail "<no output>"))))

(ert-deftest zettel-workspace-test-backend-output-tail-keeps-only-the-last-lines ()
  "Only the trailing nonblank lines survive into the echo fragment."
  ;; Arrange
  (let ((output (mapconcat #'number-to-string (number-sequence 1 20) "\n")))
    ;; Act
    (let ((tail (zettel-workspace--backend-output-tail output 3)))
      ;; Assert
      (should (equal tail "18 / 19 / 20")))))

(ert-deftest zettel-workspace-test-backend-output-tail-truncates-an-overlong-line ()
  "A single enormous line is truncated so one echo line cannot be flooded."
  ;; Arrange
  (let ((output (make-string 2000 ?x)))
    ;; Act
    (let ((tail (zettel-workspace--backend-output-tail output)))
      ;; Assert
      (should (= (length tail) (1+ zettel-workspace--backend-output-tail-limit)))
      (should (string-prefix-p "…" tail)))))

(ert-deftest zettel-workspace-test-backend-output-tail-suffix-keeps-a-short-string-whole ()
  "A capture already inside the scan bound is passed through untouched."
  ;; Arrange
  (let ((output "one\ntwo\n"))
    ;; Act
    (let ((suffix (zettel-workspace--backend-output-tail-suffix output)))
      ;; Assert
      (should (eq suffix output)))))

(ert-deftest zettel-workspace-test-backend-output-tail-suffix-bounds-a-huge-string ()
  "An oversized capture is cut down to exactly the scan bound."
  ;; Arrange
  (let ((output (make-string (* 4 zettel-workspace--backend-output-tail-scan-limit) ?x)))
    ;; Act
    (let ((suffix (zettel-workspace--backend-output-tail-suffix output)))
      ;; Assert
      (should (= (length suffix) zettel-workspace--backend-output-tail-scan-limit)))))

(ert-deftest zettel-workspace-test-backend-output-tail-matches-its-bounded-suffix ()
  "A multi-megabyte multiline capture yields the same tail as its suffix.
The bound is what keeps the helper off the quadratic `split-string' path
that froze Emacs; this pins the equivalence the bound relies on."
  ;; Arrange — multibyte content, since char-to-byte indexing is the cost.
  (let* ((filler (mapconcat (lambda (i) (format "récord %d ————" i))
                            (number-sequence 1 120000) "\n"))
         (output (concat filler "\nlast-one\nlast-two")))
    (should (> (length output) (* 2 1024 1024)))
    ;; Act
    (let ((tail (zettel-workspace--backend-output-tail output))
          (suffix-tail (zettel-workspace--backend-output-tail
                        (zettel-workspace--backend-output-tail-suffix output))))
      ;; Assert
      (should (equal tail suffix-tail)))))

(ert-deftest zettel-workspace-test-backend-output-tail-keeps-the-final-lines-of-a-huge-capture ()
  "The trailing lines of a multi-megabyte capture still reach the echo tail."
  ;; Arrange
  (let ((output (concat (make-string (* 3 1024 1024) ?x) "\nfinal-line")))
    ;; Act
    (let ((tail (zettel-workspace--backend-output-tail output 1)))
      ;; Assert
      (should (equal tail "final-line")))))

(ert-deftest zettel-workspace-test-backend-phase-persists-a-structured-record ()
  "A phase transition reaches the durable sink at the info rung."
  ;; Arrange
  (let (records)
    (cl-letf (((symbol-function 'zettel-workspace--emit-log-record)
               (lambda (ws level verbosity site values &rest _options)
                 (push (list ws level verbosity (zettel-workspace-log-site-template site) values)
                       records)))
              ((symbol-function 'zettel-workspace--emit-message) #'ignore))
      ;; Act
      (zettel-workspace--backend-phase nil "daemon up (pid {pid})" :pid 41)
      ;; Assert
      (should (equal (car records)
                     (list nil "info" "normal" "daemon up (pid {pid})" '(41)))))))

(ert-deftest zettel-workspace-test-backend-phase-reaches-the-echo-area ()
  "A phase transition is echoed loudly, not filed quietly like other chatter."
  ;; Arrange
  (let (emitted)
    (cl-letf (((symbol-function 'zettel-workspace--do-log-to-file) #'ignore)
              ((symbol-function 'zettel-workspace--emit-message)
               (lambda (text &optional echo) (setq emitted (cons text echo)))))
      ;; Act
      (zettel-workspace--backend-phase nil "daemon up (pid {pid})" :pid 41)
      ;; Assert
      (should (equal emitted (cons "zettel: daemon up (pid 41)" t))))))

;;;; ---- Tests: registration does not bypass sink ownership ----

(ert-deftest zettel-workspace-test-preregistration-record-fails-routing ()
  "A declared creation window cannot reroute a workspace-owned record.
The record is still written -- centrally, stamped with the unroutable
name -- but it never claims the unregistered workspace as its sink."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((zettel-workspace--log-preregistration-workspace "being-created")
            (zettel-workspace--log-context-workspace nil)
            (zettel-workspace--workspace-log-buffer-enabled t)
            (sinks nil))
        (cl-letf (((symbol-function 'display-warning) #'ignore)
                  ((symbol-function 'zettel-workspace--do-log-to-file)
                   (lambda (_record _level ws) (push ws sinks))))
          ;; Act
          (zettel-workspace--log "being-created" "creation prologue probe"))
        ;; Assert
        (should (equal sinks '(nil nil)))))))

;;;; ---- Tests: user-facing minibuffer copy ----
;;
;; The policy these cover: the echo area carries ONE short sentence, the log
;; carries that sentence AND the verbose counterpart, and no raw daemon error
;; chain ever reaches the minibuffer.

(ert-deftest zettel-workspace-test-user-message-echoes-prefixed-user-copy ()
  "`zettel-workspace--user-message' echoes the user copy under the module prefix."
  ;; Arrange
  (let ((echoed nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-message)
               (lambda (text &optional _echo) (setq echoed text)))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore))
      ;; Act
      (zettel-workspace--user-message nil "prompt refused — %s" '("queued for a merge"))
      ;; Assert
      (should (equal echoed
                     "zettel: prompt refused — queued for a merge")))))

(ert-deftest zettel-workspace-test-user-message-reaches-the-echo-area ()
  "The user line is the LOUD sink: it is emitted with ECHO non-nil."
  ;; Arrange
  (let ((echo-flag 'unset))
    (cl-letf (((symbol-function 'zettel-workspace--emit-message)
               (lambda (_text &optional echo) (setq echo-flag echo)))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore))
      ;; Act
      (zettel-workspace--user-message nil "something happened" nil)
      ;; Assert
      (should echo-flag))))

(ert-deftest zettel-workspace-test-user-message-does-not-double-prefix ()
  "Copy that already carries the prefix is echoed unchanged."
  ;; Arrange
  (let ((echoed nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-message)
               (lambda (text &optional _echo) (setq echoed text)))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore))
      ;; Act
      (zettel-workspace--user-message nil "zettel: already prefixed" nil)
      ;; Assert
      (should (equal echoed "zettel: already prefixed")))))

(ert-deftest zettel-workspace-test-user-message-files-both-lines-globally ()
  "A nil-workspace call files the user line AND the detail to the global sink."
  ;; Arrange
  (let* ((tmpdir (make-temp-file "zettel-workspace-user-message-" t))
         (logpath (expand-file-name ".zettel.log" tmpdir))
         (zettel-workspace-log-to-file t))
    (unwind-protect
        (cl-letf (((symbol-function 'zettel-workspace--logfile-path) (lambda () logpath))
                  ((symbol-function 'zettel-workspace--emit-message) #'ignore))
          ;; Act
          (zettel-workspace--user-message nil "prompt refused — queued for a merge" nil
                                    :detail "ssm: invariant failed state=RENDER_STATE_MERGE_QUEUED")
          ;; Assert
          (let ((contents (with-temp-buffer
                            (insert-file-contents logpath)
                            (buffer-string))))
            (should (string-match-p "prompt refused — queued for a merge" contents))
            (should (string-match-p "RENDER_STATE_MERGE_QUEUED" contents))))
      (delete-directory tmpdir t))))

(ert-deftest zettel-workspace-test-user-message-files-both-lines-for-a-workspace ()
  "A workspace-scoped call files both lines through that workspace's own sink."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let* ((project (make-temp-file "zettel-workspace-user-message-ws-" t))
           (ws "user-copy-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put ws :project-dir project)
            ;; Act
            (let ((zettel-workspace-log-to-file t))
              (cl-letf (((symbol-function 'zettel-workspace--emit-message) #'ignore))
                (zettel-workspace--user-message ws "prompt refused — queued for a merge" nil
                                          :detail "state=RENDER_STATE_MERGE_QUEUED turn_active=true")))
            ;; Assert
            (let* ((target (plist-get (zettel-workspace--workspace-log-target-entry ws) :target))
                   (contents (with-temp-buffer
                               (insert-file-contents target)
                               (buffer-string))))
              (should (string-match-p "prompt refused — queued for a merge" contents))
              (should (string-match-p "state=RENDER_STATE_MERGE_QUEUED turn_active=true"
                                      contents))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-user-message-nil-detail-files-only-the-user-line ()
  "With no DETAIL there is no second record to write."
  ;; Arrange
  (let ((logged nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-message) #'ignore)
              ((symbol-function 'zettel-workspace--emit-log)
               (lambda (ws fmt &rest args) (push (list ws (zettel-workspace-log-site-render fmt args)) logged))))
      ;; Act
      (zettel-workspace--user-message "ws" "nothing verbose here" nil)
      ;; Assert
      (should (equal logged '(("ws" "user-message: zettel: nothing verbose here")))))))

(ert-deftest zettel-workspace-test-user-message-empty-detail-files-only-the-user-line ()
  "An empty DETAIL string is treated as no detail, not as a blank record."
  ;; Arrange
  (let ((logged nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-message) #'ignore)
              ((symbol-function 'zettel-workspace--emit-log)
               (zettel-workspace-test--record-into logged)))
      ;; Act
      (zettel-workspace--user-message nil "terse" nil :detail "")
      ;; Assert
      (should (= 1 (length logged))))))

(ert-deftest zettel-workspace-test-user-message-non-string-format-is-captured-not-signalled ()
  "A caller bug is captured the way the logging ladder captures it, not signalled."
  ;; Arrange
  (let ((captured nil)
        (echoed nil))
    (cl-letf (((symbol-function 'zettel-workspace--log-format-capture-bug)
               (lambda (fmt) (setq captured fmt)))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore)
              ((symbol-function 'zettel-workspace--emit-message)
               (lambda (text &optional _echo) (setq echoed text))))
      ;; Act
      (zettel-workspace--user-message nil '(not a string) nil)
      ;; Assert
      (should (equal captured '(not a string)))
      (should (string-prefix-p "zettel: " echoed)))))

;;;; ---- Tests: daemon-error translation ----

(ert-deftest zettel-workspace-test-user-copy-translates-a-merge-queued-refusal ()
  "The observed merge-queued nack becomes the queued-for-a-merge sentence."
  ;; Arrange
  (let ((raw (concat "session-controller: synchronous state publication failed before "
                     "submitting for workspace \"/tmp/ws\" session \"s_ea\" request \"fe-79\": "
                     "ssm: synchronous prompt state invariant failed for workspace \"/tmp/ws\" "
                     "session \"s_ea\" request \"fe-79\": "
                     "state=RENDER_STATE_MERGE_QUEUED turn_active=true")))
    ;; Act
    (let ((copy (zettel-workspace--user-copy-for-error raw "prompt")))
      ;; Assert
      (should (equal copy
                     (concat "prompt refused — this workspace is queued for a merge; "
                             "wait for the merge to finish or interrupt it"))))))

(ert-deftest zettel-workspace-test-user-copy-never-quotes-the-raw-chain ()
  "The translated sentence carries none of the raw chain's evidence."
  ;; Arrange
  (let ((raw "ssm: invariant failed for workspace \"/tmp/ws\": state=RENDER_STATE_MERGE_QUEUED"))
    ;; Act
    (let ((copy (zettel-workspace--user-copy-for-error raw "prompt")))
      ;; Assert
      (should-not (string-match-p "RENDER_STATE" copy))
      (should-not (string-match-p "ssm:" copy)))))

(ert-deftest zettel-workspace-test-user-copy-translates-a-merge-lease-refusal ()
  "A merge-lease refusal says a merge run owns the session."
  ;; Arrange
  (let ((raw (concat "session-controller: the workspace's session is held by a merge "
                     "exclusivity lease and cannot be hibernated: workspace \"/tmp/ws\"")))
    ;; Act
    (let ((copy (zettel-workspace--user-copy-for-error raw "hibernate")))
      ;; Assert
      (should (equal copy
                     (concat "hibernate refused — a merge run owns this session; "
                             "wait for the merge to finish or interrupt it"))))))

(ert-deftest zettel-workspace-test-user-copy-translates-a-not-live-refusal ()
  "A workspace with no live session gets the not-live sentence."
  ;; Act
  (let ((copy (zettel-workspace--user-copy-for-error
               "shimclient: request nacked: workspace \"doom\" has no live session to drive"
               "prompt")))
    ;; Assert
    (should (equal copy
                   "prompt refused — this workspace is not live; start or wake it first"))))

(ert-deftest zettel-workspace-test-user-copy-translates-a-reconnect-supersession ()
  "A superseded reconnect promises a resync rather than reporting a fault."
  ;; Act
  (let ((copy (zettel-workspace--user-copy-for-error
               "session-controller: command superseded by the current workspace generation"
               "reconnect")))
    ;; Assert
    (should (equal copy
                   (concat "reconnect superseded — a newer connection owns this "
                           "workspace; the view will resync")))))

(ert-deftest zettel-workspace-test-user-copy-translates-a-missing-transcript-refusal ()
  "A resume target with no transcript names the transcript, not the daemon."
  ;; Act
  (let ((copy (zettel-workspace--user-copy-for-error
               "createSession: resume target s_1 has no transcript" "resume")))
    ;; Assert
    (should (equal copy
                   (concat "resume refused — the conversation being resumed has no "
                           "transcript on disk")))))

(ert-deftest zettel-workspace-test-user-copy-falls-back-to-the-generic-sentence ()
  "An unrecognized error names the verb and points at the log."
  ;; Act
  (let ((copy (zettel-workspace--user-copy-for-error
               "shimclient: dial unix /tmp/x.sock: connect: connection refused"
               "hibernate")))
    ;; Assert
    (should (equal copy "hibernate failed — see the workspace log for detail"))))

(ert-deftest zettel-workspace-test-user-copy-generic-sentence-omits-the-raw-chain ()
  "The generic sentence never quotes the error it could not classify."
  ;; Arrange
  (let ((raw "shimclient: dial unix /tmp/x.sock: connect: connection refused"))
    ;; Act
    (let ((copy (zettel-workspace--user-copy-for-error raw "hibernate")))
      ;; Assert
      (should-not (string-match-p "shimclient" copy)))))

(ert-deftest zettel-workspace-test-user-copy-degrades-a-missing-verb ()
  "A nil VERB yields a whole sentence rather than one with a hole in it."
  ;; Act
  (let ((copy (zettel-workspace--user-copy-for-error "unclassifiable" nil)))
    ;; Assert
    (should (equal copy "the command failed — see the workspace log for detail"))))

(ert-deftest zettel-workspace-test-user-copy-classifies-nil-error-text-generically ()
  "A refusal with no error text at all still produces the generic sentence."
  ;; Act
  (let ((copy (zettel-workspace--user-copy-for-error nil "prompt")))
    ;; Assert
    (should (equal copy "prompt failed — see the workspace log for detail"))))

(ert-deftest zettel-workspace-test-user-copy-matches-case-insensitively ()
  "Pattern matching does not depend on the daemon's capitalization."
  ;; Act
  (let ((copy (zettel-workspace--user-copy-for-error "Workspace has NO LIVE SESSION" "prompt")))
    ;; Assert
    (should (equal copy
                   "prompt refused — this workspace is not live; start or wake it first"))))

;;;; ---- Tests: one-shot settle latch ----
;;
;; The latch is what makes an asynchronous operation's settle atomic with
;; respect to `C-g'.  Each test below pins one half of that: exactly one
;; claimant, no timer outliving the operation, and the whole claim running
;; with quit held off.

(ert-deftest zettel-workspace-test-latch-claim-succeeds-once ()
  "Exactly one caller may claim a latch."
  ;; Arrange
  (let ((latch (zettel-workspace--make-latch)))
    ;; Act / Assert
    (should (zettel-workspace--latch-claim latch))
    (should-not (zettel-workspace--latch-claim latch))))

(ert-deftest zettel-workspace-test-latch-claim-cancels-held-timers ()
  "Claiming a latch cancels every timer it holds.
A deadline surviving its own operation is exactly the stranded timer the
heartbeat assertion reports."
  ;; Arrange
  (let* ((latch (zettel-workspace--make-latch))
         (timer (run-with-timer 3600 nil #'ignore)))
    (zettel-workspace--latch-set-timer latch 'deadline timer)
    (should (memq timer timer-list))
    ;; Act
    (zettel-workspace--latch-claim latch)
    ;; Assert
    (should-not (memq timer timer-list))))

(ert-deftest zettel-workspace-test-latch-claim-runs-cleanup-once ()
  "The winning claim runs CLEANUP; later claims run nothing."
  ;; Arrange
  (let* ((runs 0)
         (latch (zettel-workspace--make-latch (lambda () (setq runs (1+ runs))))))
    ;; Act
    (zettel-workspace--latch-claim latch)
    (zettel-workspace--latch-claim latch)
    ;; Assert
    (should (equal runs 1))))

(ert-deftest zettel-workspace-test-latch-claim-inhibits-quit-across-cleanup ()
  "CLEANUP runs with quit inhibited, so a `C-g' cannot split the settle."
  ;; Arrange
  (let (observed)
    (let ((latch (zettel-workspace--make-latch (lambda () (setq observed inhibit-quit)))))
      ;; Act
      (zettel-workspace--latch-claim latch))
    ;; Assert
    (should observed)))

(ert-deftest zettel-workspace-test-latch-set-timer-replaces-same-key ()
  "Re-arming a key cancels its predecessor rather than accumulating beside it.
The create's 20Hz view poll re-arms every tick, so a list would grow one
entry per tick for the whole bring-up."
  ;; Arrange
  (let* ((latch (zettel-workspace--make-latch))
         (first (run-with-timer 3600 nil #'ignore))
         (second (run-with-timer 3600 nil #'ignore)))
    (zettel-workspace--latch-set-timer latch 'poll first)
    ;; Act
    (zettel-workspace--latch-set-timer latch 'poll second)
    ;; Assert
    (should-not (memq first timer-list))
    (should (memq second timer-list))
    (should (equal (length (zettel-workspace--latch-timers latch)) 1))
    ;; Cleanup
    (zettel-workspace--latch-claim latch)))

(ert-deftest zettel-workspace-test-latch-set-timer-drops-a-late-timer ()
  "A timer armed after the settle is cancelled instead of recorded."
  ;; Arrange
  (let* ((latch (zettel-workspace--make-latch))
         (late (run-with-timer 3600 nil #'ignore)))
    (zettel-workspace--latch-claim latch)
    ;; Act
    (should-not (zettel-workspace--latch-set-timer latch 'poll late))
    ;; Assert
    (should-not (memq late timer-list))
    (should-not (zettel-workspace--latch-timers latch))))

(ert-deftest zettel-workspace-test-latch-set-timer-rejects-a-non-latch ()
  "A non-latch first argument is a programming error, not a coped-with case."
  (should-error (zettel-workspace--latch-set-timer 'not-a-latch 'poll nil)))

(ert-deftest zettel-workspace-test-latch-claim-rejects-a-non-latch ()
  "Claiming something that is not a latch signals."
  (should-error (zettel-workspace--latch-claim 'not-a-latch)))
;;;; ---- Tests: deferred quit around asynchronous critical sections ----

(ert-deftest zettel-workspace-test-deferred-quit-inhibits-quitting-inside-the-body ()
  "The guarded body observes `inhibit-quit' bound, so a C-g cannot land in it."
  ;; Arrange
  (let ((observed 'unset))
    ;; Act
    (zettel-workspace--with-deferred-quit "test"
      (setq observed inhibit-quit))
    ;; Assert
    (should (eq observed t))))

(ert-deftest zettel-workspace-test-deferred-quit-returns-the-body-value ()
  "The guard is transparent to the body's value."
  ;; Act
  (let ((value (zettel-workspace--with-deferred-quit "test" 41 (1+ 41))))
    ;; Assert
    (should (equal value 42))))

(ert-deftest zettel-workspace-test-deferred-quit-re-arms-a-quit-for-the-command-loop ()
  "A C-g raised inside the body survives in `quit-flag' after the guard exits."
  ;; Act / Assert -- the helper makes the observation the command loop would.
  (should (zettel-workspace-test--quit-deferred-p
            (zettel-workspace--with-deferred-quit "test"
              ;; What Emacs itself does when C-g arrives under `inhibit-quit'.
              (setq quit-flag t)))))

(ert-deftest zettel-workspace-test-deferred-quit-records-the-deferral ()
  "A deferred quit is explainable from the canonical log alone."
  ;; Arrange
  (let ((logged nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log)
               (zettel-workspace-test--record-into logged)))
      ;; Act
      (zettel-workspace-test--quit-deferred-p
        (zettel-workspace--with-deferred-quit "uds-filter"
          (setq quit-flag t))))
    ;; Assert
    (should (seq-find (lambda (line)
                        (and (string-match-p "deferred-quit" line)
                             (string-match-p "uds-filter" line)))
                      logged))))

(ert-deftest zettel-workspace-test-deferred-quit-stays-silent-without-a-quit ()
  "No quit means no deferral record — the guard is quiet on the ordinary path."
  ;; Arrange
  (let ((quit-flag nil)
        (logged nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log)
               (zettel-workspace-test--record-into logged)))
      ;; Act
      (zettel-workspace--with-deferred-quit "uds-filter" t))
    ;; Assert
    (should-not (seq-find (lambda (line) (string-match-p "deferred-quit" line))
                          logged))))

(ert-deftest zettel-workspace-test-deferred-quit-propagates-an-error-from-the-body ()
  "The guard defers quits only; a signalled error still reaches the caller."
  ;; Act / Assert
  (should-error (zettel-workspace--with-deferred-quit "test"
                  (error "boom"))
                :type 'error))

;;;; ---- Tests: a deferred quit is AUDITED, and NEVER taken down ----------
;;
;; Arming `quit-flag' IS the deferral, whole.  The failure these cover is the
;; 2026-09-13 one: a zero-delay timer that cleared the flag and then tried to
;; abort the standing minibuffer itself, whose `abort-minibuffers' signalled
;; `Not in a minibuffer' from the timer's own current buffer and whose error
;; `timer-event-handler' reduced to a message.  The quit was dropped.  The
;; invariant is that nothing armed out of a guarded section may write the
;; flag at all.

(ert-deftest zettel-workspace-test-deferred-quit-arms-an-audit-for-the-command-loop ()
  "A quit deferred out of a guarded section arms an audit naming it."
  ;; Arrange
  (let ((armed nil))
    (cl-letf (((symbol-function 'zettel-workspace--deferred-quit-arm-audit)
               (lambda (context) (push context armed))))
      ;; Act
      (zettel-workspace-test--quit-deferred-p
        (zettel-workspace--with-deferred-quit "uds-filter"
          (setq quit-flag t))))
    ;; Assert
    (should (equal armed '("uds-filter")))))

(ert-deftest zettel-workspace-test-deferred-quit-arms-no-audit-without-a-quit ()
  "No quit means no audit -- the guard is inert on the ordinary path."
  ;; Arrange
  (let ((quit-flag nil)
        (armed nil))
    (cl-letf (((symbol-function 'zettel-workspace--deferred-quit-arm-audit)
               (lambda (context) (push context armed))))
      ;; Act
      (zettel-workspace--with-deferred-quit "uds-filter" t))
    ;; Assert
    (should-not armed)))

(ert-deftest zettel-workspace-test-deferred-quit-audit-is-armed-on-a-zero-delay-timer ()
  "The audit goes through a timer: the first Lisp context after the section."
  ;; Arrange
  (let ((scheduled nil))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (delay repeat function &rest args)
                 (setq scheduled (list delay repeat function args)))))
      ;; Act
      (zettel-workspace--deferred-quit-arm-audit "uds-filter")
      ;; Assert
      (should (equal scheduled
                     (list 0 nil #'zettel-workspace--deferred-quit-audit
                           '("uds-filter")))))))

(ert-deftest zettel-workspace-test-deferred-quit-audit-leaves-an-armed-quit-armed ()
  "THE INVARIANT: a quit still owed when the audit runs is still owed after."
  ;; Act / Assert -- the shared recipe stands in for the C-g already pressed.
  (should (eq t (zettel-workspace-test--with-pending-quit
                  (zettel-workspace--deferred-quit-audit "webview-precreate-drain")
                  quit-flag))))

(ert-deftest zettel-workspace-test-deferred-quit-audit-leaves-an-unarmed-flag-down ()
  "A quit already honoured before the audit is not re-armed by it."
  ;; Arrange
  (let ((quit-flag nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log) #'ignore))
      ;; Act
      (zettel-workspace--deferred-quit-audit "webview-precreate-drain"))
    ;; Assert
    (should-not quit-flag)))

(ert-deftest zettel-workspace-test-deferred-quit-audit-records-a-quit-still-owed ()
  "A still-armed quit is explainable from the canonical log alone."
  ;; Arrange
  (let ((logged nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log)
               (zettel-workspace-test--record-into logged)))
      ;; Act
      (zettel-workspace-test--with-pending-quit
        (zettel-workspace--deferred-quit-audit "webview-precreate-drain")))
    ;; Assert
    (should (seq-find (lambda (line)
                        (string-match-p "still armed for the command loop" line))
                      logged))))

(ert-deftest zettel-workspace-test-deferred-quit-audit-records-a-quit-already-honoured ()
  "An unarmed flag at audit time is recorded as honoured, not as silence."
  ;; Arrange
  (let ((quit-flag nil)
        (logged nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log)
               (zettel-workspace-test--record-into logged)))
      ;; Act
      (zettel-workspace--deferred-quit-audit "webview-precreate-drain"))
    ;; Assert
    (should (seq-find (lambda (line)
                        (string-match-p "honoured before the audit ran" line))
                      logged))))

(ert-deftest zettel-workspace-test-deferred-quit-requeue-clears-the-flag ()
  "A prompt standing means the flag comes DOWN -- the quit is now an event."
  ;; Arrange
  (let ((unread-command-events nil))
    (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () 'window))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore))
      ;; Act / Assert -- nil is "no quit left armed" from the shared recipe.
      (should-not (zettel-workspace-test--quit-deferred-p
                    (zettel-workspace--with-deferred-quit "webview-precreate-drain"
                      (setq quit-flag t)))))))

(ert-deftest zettel-workspace-test-deferred-quit-requeue-queues-the-quit-character ()
  "The quit goes back into the input stream as the key the user pressed."
  ;; Arrange
  (let ((unread-command-events nil))
    (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () 'window))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore))
      ;; Act
      (zettel-workspace-test--quit-deferred-p
        (zettel-workspace--with-deferred-quit "webview-precreate-drain"
          (setq quit-flag t))))
    ;; Assert
    (should (equal unread-command-events (list ?\C-g)))))

(ert-deftest zettel-workspace-test-deferred-quit-requeue-uses-the-terminals-quit-char ()
  "A user who moved their quit character gets THAT key back, not `C-g'."
  ;; Arrange
  (let ((unread-command-events nil))
    (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () 'window))
              ((symbol-function 'current-input-mode)
               (lambda () (list nil nil nil ?\C-x)))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore))
      ;; Act
      (zettel-workspace-test--quit-deferred-p
        (zettel-workspace--with-deferred-quit "webview-precreate-drain"
          (setq quit-flag t))))
    ;; Assert
    (should (equal unread-command-events (list ?\C-x)))))

(ert-deftest zettel-workspace-test-deferred-quit-requeue-records-the-requeue ()
  "Which hand-off was taken is answerable from the canonical log alone."
  ;; Arrange
  (let ((unread-command-events nil)
        (logged nil))
    (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () 'window))
              ((symbol-function 'zettel-workspace--emit-log)
               (zettel-workspace-test--record-into logged)))
      ;; Act
      (zettel-workspace-test--quit-deferred-p
        (zettel-workspace--with-deferred-quit "webview-precreate-drain"
          (setq quit-flag t))))
    ;; Assert
    (should (seq-find (lambda (line) (string-match-p "requeued the quit" line))
                      logged))))

(ert-deftest zettel-workspace-test-deferred-quit-no-minibuffer-keeps-the-flag-armed ()
  "With no prompt standing the command loop is the right taker, so nothing moves."
  ;; Arrange
  (let ((unread-command-events nil))
    (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () nil))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore))
      ;; Act / Assert
      (should (zettel-workspace-test--quit-deferred-p
                (zettel-workspace--with-deferred-quit "uds-filter"
                  (setq quit-flag t)))))))

(ert-deftest zettel-workspace-test-deferred-quit-no-minibuffer-queues-nothing ()
  "A `C-g' aimed at no prompt has no keymap to be requeued into."
  ;; Arrange
  (let ((unread-command-events nil))
    (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () nil))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore))
      ;; Act
      (zettel-workspace-test--quit-deferred-p
        (zettel-workspace--with-deferred-quit "uds-filter"
          (setq quit-flag t))))
    ;; Assert
    (should-not unread-command-events)))

(ert-deftest zettel-workspace-test-deferred-quit-without-a-quit-queues-nothing ()
  "No quit means nothing is put back -- the guard is inert on the ordinary path."
  ;; Arrange
  (let ((quit-flag nil)
        (unread-command-events nil))
    (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () 'window))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore))
      ;; Act
      (zettel-workspace--with-deferred-quit "webview-precreate-drain" t))
    ;; Assert
    (should-not unread-command-events)))

(ert-deftest zettel-workspace-test-deferred-quit-audit-requeues-a-prompt-raised-since ()
  "A prompt that went up between the section and the timer still gets the key."
  ;; Arrange -- the flag survived the section because no prompt stood then.
  (let ((unread-command-events nil))
    (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () 'window))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore))
      ;; Act
      (zettel-workspace-test--with-pending-quit
        (zettel-workspace--deferred-quit-audit "webview-precreate-drain")))
    ;; Assert
    (should (equal unread-command-events (list ?\C-g)))))

(ert-deftest zettel-workspace-test-deferred-quit-audit-does-not-escape-as-an-error ()
  "From a timer the audit must not signal: `timer-event-handler' eats errors."
  ;; Arrange -- exactly how a timer runs it: current buffer is NOT a minibuffer.
  (let ((raised nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log) #'ignore))
      ;; Act
      (setq raised (zettel-workspace-test--with-pending-quit
                     (condition-case err
                         (progn (save-current-buffer
                                  (zettel-workspace--deferred-quit-audit "uds-filter"))
                                nil)
                       (error err)))))
    ;; Assert
    (should-not raised)))

;;;; ---- Tests: a workspace's directory is canonicalized to its registry key ----

(ert-deftest zettel-workspace-test-log-workspace-dir-routes-to-its-registered-name ()
  "A record naming a live workspace by its DIRECTORY routes to that workspace.
Regression: a caller holding the worktree path rather than the workspace
name made a live, registered workspace look unroutable."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((project (make-temp-file "zettel-workspace-dirkey-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "dirkey-ws" :project-dir project)
            ;; Act / Assert
            (should (equal "dirkey-ws" (zettel-workspace--log-sink-workspace project))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-log-workspace-dir-does-not-warn-as-unroutable ()
  "Routing by directory must not emit the unroutable-workspace warning."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((project (make-temp-file "zettel-workspace-dirkey-quiet-" t))
            (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        (unwind-protect
            (progn
              (zettel-workspace--ws-put "dirkey-quiet-ws" :project-dir project)
              ;; Act
              (cl-letf (((symbol-function 'message) #'ignore))
                (zettel-workspace--log project "probe by directory"))
              ;; Assert
              (with-temp-buffer
                (insert-file-contents path)
                (should-not (string-match-p "unroutable log workspace"
                                            (buffer-string)))))
          (delete-directory project t))))))

(ert-deftest zettel-workspace-test-log-workspace-dir-with-trailing-slash-resolves ()
  "The registry key is reached through the shared path canonicalizer.
A trailing slash is the same directory, so it must resolve to the same
workspace name rather than to a second, unroutable spelling."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((project (make-temp-file "zettel-workspace-dirkey-slash-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "dirkey-slash-ws" :project-dir project)
            ;; Act / Assert
            (should (equal "dirkey-slash-ws"
                           (zettel-workspace--log-sink-workspace
                            (file-name-as-directory project)))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-unknown-directory-is-still-not-adopted-as-a-sink ()
  "Canonicalization must not accept a genuinely unknown directory.
It owns no sink, so its records go centrally under its own name rather than
into some other workspace's log."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (let ((zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
        ;; Act
        (cl-letf (((symbol-function 'display-warning) #'ignore))
          (zettel-workspace--log "/no/such/worktree/anywhere" "probe"))
        ;; Assert
        (let ((record (zettel-workspace-test--log-record-for path "log-central-fallback")))
          (should (equal (alist-get 'unroutable_workspace record)
                         "/no/such/worktree/anywhere")))))))

(ert-deftest zettel-workspace-test-tombstoned-workspace-dir-is-not-adopted ()
  "A dead workspace's preserved directory must not claim the record.
`zettel-workspace--ws-log-routable-p' is the gate, so an entry whose worktree is
gone cannot silently swallow a directory-spelled record."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((project (make-temp-file "zettel-workspace-dirkey-tomb-" t)))
      (zettel-workspace--ws-put "dirkey-tomb-ws" :project-dir project)
      (delete-directory project t)
      ;; Act / Assert
      (should-error (zettel-workspace--log-sink-workspace project)))))

;;;; ---- Tests: one directory owns one durable target and one canonical link ----
;;
;; The registry used to be keyed by workspace NAME, so two names resolving to
;; one directory each installed their own external target and each overwrote
;; the other's `emacs.log' symlink.  The loser then wrote, forever, to a temp
;; file nothing on disk pointed at.  Measured 2026-08-11: `main' and
;; `marcos-pr-remediation' held two different targets for the same
;; `:project-dir' and the same `workspace_id', the link pointed at the
;; pseudo's, and a day of the real workspace's records were invisible in the
;; file every reader opens.

(ert-deftest zettel-workspace-test-two-names-for-one-directory-share-one-target ()
  "A second name for the same directory adopts the target already installed."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-one-target-" t))
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "name-a" :project-dir project)
            (puthash "name-b" (gethash "name-a" zettel-workspace--workspaces)
                     zettel-workspace--workspaces)
            ;; Act
            (let ((first (zettel-workspace--workspace-emacs-log-target "name-a"))
                  (second (zettel-workspace--workspace-emacs-log-target "name-b")))
              ;; Assert
              (should (equal first second))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-one-directory-installs-exactly-one-registry-entry ()
  "Two names for one directory must not produce two registry entries.
Two entries is what let one of them own the symlink while the other wrote to
an orphan."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-one-entry-" t))
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "name-a" :project-dir project)
            (puthash "name-b" (gethash "name-a" zettel-workspace--workspaces)
                     zettel-workspace--workspaces)
            ;; Act
            (zettel-workspace--workspace-emacs-log-target "name-a")
            (zettel-workspace--workspace-emacs-log-target "name-b")
            ;; Assert
            (should (= 1 (hash-table-count zettel-workspace--workspace-log-targets))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-second-name-does-not-repoint-the-canonical-link ()
  "The canonical `emacs.log' link keeps pointing at the one shared target."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-one-link-" t))
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "name-a" :project-dir project)
            (puthash "name-b" (gethash "name-a" zettel-workspace--workspaces)
                     zettel-workspace--workspaces)
            (let ((first (zettel-workspace--workspace-emacs-log-target "name-a")))
              ;; Act
              (zettel-workspace--workspace-emacs-log-target "name-b")
              ;; Assert
              (should (equal first
                             (file-symlink-p
                              (zettel-workspace--workspace-emacs-log-path project))))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-reuse-repoints-a-stolen-canonical-link ()
  "A reuse of the owned target re-establishes a canonical link that was stolen.
Another runtime registering the same directory replaces the symlink; the
registry keeps returning the owned target, so every record written after
the theft would land in a file no reader opens."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-stolen-link-" t))
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (let (target interloper canonical)
            (zettel-workspace--ws-put "ws" :project-dir project)
            (setq target (zettel-workspace--workspace-emacs-log-target "ws")
                  canonical (zettel-workspace--workspace-emacs-log-path project)
                  interloper (make-temp-file "zettel-workspace-interloper-" nil ".log"))
            (make-symbolic-link interloper canonical t)
            ;; Act
            (zettel-workspace--workspace-emacs-log-target "ws")
            ;; Assert
            (should (equal target (file-symlink-p canonical)))
            (delete-file interloper))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-reuse-reopens-a-target-removed-from-disk ()
  "A target an external actor deleted is reopened, never an error.
The registry still names it, so a reuse that raised would fail every push
that logs; the next call mints a fresh target, relinks it, and queues one
sink-opened record whose origin says the target was reopened."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-vanished-target-" t))
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal))
           (zettel-workspace--pending-sink-opened nil))
      (unwind-protect
          (cl-letf (((symbol-function 'run-with-idle-timer) #'ignore))
            (let (first second)
              (zettel-workspace--ws-put "ws" :project-dir project)
              (setq first (zettel-workspace--workspace-emacs-log-target "ws"))
              (setq zettel-workspace--pending-sink-opened nil)
              (delete-file first)
              ;; Act
              (setq second (zettel-workspace--workspace-emacs-log-target "ws"))
              ;; Assert
              (should (not (equal first second)))
              (should (file-regular-p second))
              (should (equal second (file-symlink-p
                                     (zettel-workspace--workspace-emacs-log-path project))))
              (should (equal second (zettel-workspace--workspace-emacs-log-target "ws")))
              (should (= 1 (length zettel-workspace--pending-sink-opened)))
              (should (equal "reopened_after_target_removed"
                             (plist-get (car zettel-workspace--pending-sink-opened) :origin)))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-reuse-restores-a-deleted-canonical-link ()
  "A reuse of the owned target re-creates a canonical link that was removed."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-deleted-link-" t))
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (let (target canonical)
            (zettel-workspace--ws-put "ws" :project-dir project)
            (setq target (zettel-workspace--workspace-emacs-log-target "ws")
                  canonical (zettel-workspace--workspace-emacs-log-path project))
            (delete-file canonical)
            ;; Act
            (zettel-workspace--workspace-emacs-log-target "ws")
            ;; Assert
            (should (equal target (file-symlink-p canonical))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-reuse-keeps-an-intact-canonical-link-untouched ()
  "A reuse leaves an already-correct canonical link exactly as it stands."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-intact-link-" t))
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (let (target canonical attrs)
            (zettel-workspace--ws-put "ws" :project-dir project)
            (setq target (zettel-workspace--workspace-emacs-log-target "ws")
                  canonical (zettel-workspace--workspace-emacs-log-path project)
                  attrs (file-attributes canonical))
            ;; Act
            (zettel-workspace--workspace-emacs-log-target "ws")
            ;; Assert
            (should (equal target (file-symlink-p canonical)))
            (should (equal (file-attribute-inode-number attrs)
                           (file-attribute-inode-number
                            (file-attributes canonical)))))
        (delete-directory project t)))))

;;;; ---- A departing workspace's sink is detached from its worktree ----

(ert-deftest zettel-workspace-test-a-workspace-this-editor-ordered-away-is-detached ()
  "An ordered departure detaches the workspace's sink."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (zettel-workspace--log-note-workspace-departing "ws")
    (unwind-protect
        ;; Act / Assert
        (should (zettel-workspace--log-workspace-detached-p "ws"))
      (zettel-workspace--log-forget-workspace-departure "ws"))))

(ert-deftest zettel-workspace-test-a-workspace-a-merge-is-taking-is-detached ()
  "A merge the daemon reported taking the workspace detaches its sink."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--log-workspace-merge-departing-p)
               (lambda (ws) (equal ws "ws"))))
      ;; Act / Assert
      (should (zettel-workspace--log-workspace-detached-p "ws")))))

(ert-deftest zettel-workspace-test-a-workspace-nothing-is-taking-is-attached ()
  "A workspace with no departure ordered or merge under way is not detached."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--log-workspace-merge-departing-p) #'ignore))
      ;; Act / Assert
      (should-not (zettel-workspace--log-workspace-detached-p "ws")))))

(ert-deftest zettel-workspace-test-a-detached-workspace-reuse-leaves-a-deleted-link-deleted ()
  "A merge's removal deleting the link is not undone by the next record."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-dir project "zettel-workspace-detached-reuse-"
      (let ((zettel-workspace--workspace-log-targets (make-hash-table :test #'equal))
            (merging nil))
        (cl-letf (((symbol-function 'zettel-workspace--log-workspace-merge-departing-p)
                   (lambda (_ws) merging)))
          ;; Arrange
          (zettel-workspace--ws-put "ws" :project-dir project)
          (let ((target (zettel-workspace--workspace-emacs-log-target "ws"))
                (canonical (zettel-workspace--workspace-emacs-log-path project)))
            (setq merging t)
            (delete-file canonical)
            ;; Act
            (let ((answered (zettel-workspace--workspace-emacs-log-target "ws")))
              ;; Assert
              (should (equal answered target))
              (should-not (file-symlink-p canonical)))))))))

(ert-deftest zettel-workspace-test-a-detached-workspace-first-sink-writes-nothing-in-the-worktree ()
  "A detached workspace's first record mints a target and creates no `.claude'
tree."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-dir project "zettel-workspace-detached-first-"
      (let ((zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
        (cl-letf (((symbol-function 'zettel-workspace--log-workspace-merge-departing-p) #'always))
          ;; Arrange
          (zettel-workspace--ws-put "ws" :project-dir project)
          ;; Act
          (let ((target (zettel-workspace--workspace-emacs-log-target "ws")))
            (unwind-protect
                ;; Assert
                (progn
                  (should-not (file-exists-p (expand-file-name ".claude" project)))
                  (should (file-regular-p target))
                  (should (zettel-workspace--emacs-log-owned-target-p target)))
              (delete-file target))))))))

(ert-deftest zettel-workspace-test-a-detached-workspace-first-sink-joins-the-standing-target ()
  "A detached workspace's first record appends to the target its link already
names."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-dir project "zettel-workspace-detached-standing-"
      (let ((zettel-workspace--workspace-log-targets (make-hash-table :test #'equal))
            (merging nil))
        (cl-letf (((symbol-function 'zettel-workspace--log-workspace-merge-departing-p)
                   (lambda (_ws) merging)))
          ;; Arrange
          (zettel-workspace--ws-put "ws" :project-dir project)
          (let ((standing (zettel-workspace--workspace-emacs-log-target "ws")))
            (clrhash zettel-workspace--workspace-log-targets)
            (setq merging t)
            ;; Act / Assert
            (should (equal (zettel-workspace--workspace-emacs-log-target "ws") standing))))))))

(ert-deftest zettel-workspace-test-log-link-current-p-rejects-a-plain-file ()
  "A canonical path that is a regular file is not a current link."
  ;; Arrange
  (let ((plain (make-temp-file "zettel-workspace-plain-canonical-" nil ".log")))
    (unwind-protect
        ;; Act / Assert
        (should-not (zettel-workspace--workspace-log-link-current-p plain plain))
      (delete-file plain))))

(ert-deftest zettel-workspace-test-a-different-directory-gets-its-own-target ()
  "The sharing is scoped to one identity; two directories stay independent."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let* ((one (make-temp-file "zettel-workspace-dir-one-" t))
           (two (make-temp-file "zettel-workspace-dir-two-" t))
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws-one" :project-dir one)
            (zettel-workspace--ws-put "ws-two" :project-dir two)
            ;; Act
            (let ((a (zettel-workspace--workspace-emacs-log-target "ws-one"))
                  (b (zettel-workspace--workspace-emacs-log-target "ws-two")))
              ;; Assert
              (should-not (equal a b))))
        (delete-directory one t)
        (delete-directory two t)))))

(ert-deftest zettel-workspace-test-target-key-separates-identities-that-concatenate ()
  "The key's NUL join makes two identities unable to collide by concatenation."
  ;; Arrange / Act
  (let ((a (zettel-workspace--workspace-log-target-key
            (list :workspace-dir-hash "ab" :project-dir "/c")))
        (b (zettel-workspace--workspace-log-target-key
            (list :workspace-dir-hash "a" :project-dir "b/c"))))
    ;; Assert
    (should-not (equal a b))))

(ert-deftest zettel-workspace-test-target-key-changes-when-the-dir-hash-rebinds ()
  "A different workspace at the same path is a different sink."
  ;; Arrange / Act
  (let ((a (zettel-workspace--workspace-log-target-key
            (list :workspace-dir-hash "one" :project-dir "/p")))
        (b (zettel-workspace--workspace-log-target-key
            (list :workspace-dir-hash "two" :project-dir "/p"))))
    ;; Assert
    (should-not (equal a b))))

(ert-deftest zettel-workspace-test-target-entry-is-nil-for-a-name-owning-no-sink ()
  "The name-shaped accessor answers nil rather than reaching a signalling resolver."
  ;; Arrange / Act / Assert
  (zettel-workspace-test--with-clean-state
    (should-not (zettel-workspace--workspace-log-target-entry "never-registered"))))

;;;; ---- Tests: wait-for-process-exit ----
;;
;; `zettel-workspace--capture-process-output' — the shared implementation behind
;; every `zettel-workspace--git-*' / `--gh-*' wrapper — calls
;; `zettel-workspace--wait-for-process-exit'.  That definition was deleted as
;; collateral when worktree.el was slimmed, leaving every real capture path
;; signalling `void-function'; the whole suite stayed green because every
;; capture test stubs the wait.  The first test below pins the definition's
;; existence so the seam cannot silently reopen.
;;
;; No real process is spawned anywhere here: the process primitives are
;; stubbed, per AGENTS.md "No External Processes or External State in Tests".

(ert-deftest zettel-workspace-test-wait-for-process-exit-is-defined ()
  "`zettel-workspace--wait-for-process-exit' exists for its production callers."
  ;; Arrange / Act / Assert
  (should (fboundp 'zettel-workspace--wait-for-process-exit)))

(ert-deftest zettel-workspace-test-wait-for-process-exit-dispatches-to-main-on-main-thread ()
  "On the main thread the wait routes to the `accept-process-output' path."
  ;; Arrange
  (let ((routed nil))
    (cl-letf (((symbol-function 'zettel-workspace--wait-for-process-exit--main)
               (lambda (&rest _) (setq routed 'main) 0))
              ((symbol-function 'zettel-workspace--wait-for-process-exit--worker)
               (lambda (&rest _) (setq routed 'worker) 0)))
      ;; Act
      (zettel-workspace--wait-for-process-exit nil 1 nil nil)
      ;; Assert
      (should (eq routed 'main)))))

(ert-deftest zettel-workspace-test-wait-for-process-exit-dispatches-to-worker-off-main-thread ()
  "Off the main thread the wait routes to the condition-variable path."
  ;; Arrange
  (let ((routed nil))
    (cl-letf (((symbol-function 'current-thread) (lambda () 'some-worker))
              ((symbol-function 'zettel-workspace--wait-for-process-exit--main)
               (lambda (&rest _) (setq routed 'main) 0))
              ((symbol-function 'zettel-workspace--wait-for-process-exit--worker)
               (lambda (&rest _) (setq routed 'worker) 0)))
      ;; Act
      (zettel-workspace--wait-for-process-exit nil 1 nil nil)
      ;; Assert
      (should (eq routed 'worker)))))

(ert-deftest zettel-workspace-test-wait-for-process-exit-main-returns-exit-status ()
  "A process already exited yields its exit status, not `timeout'."
  ;; Arrange
  (cl-letf (((symbol-function 'process-live-p) (lambda (_) nil))
            ((symbol-function 'process-exit-status) (lambda (_) 7)))
    ;; Act / Assert
    (should (equal (zettel-workspace--wait-for-process-exit--main 'proc 1 nil nil) 7))))

(ert-deftest zettel-workspace-test-wait-for-process-exit-main-returns-timeout-past-deadline ()
  "A process still live past the deadline yields the symbol `timeout'."
  ;; Arrange
  (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
            ((symbol-function 'accept-process-output) (lambda (&rest _) nil))
            ((symbol-function 'zettel-workspace--kill-process-safely) (lambda (_) t)))
    ;; Act / Assert — a zero-second budget is already expired on first check
    (should (eq (zettel-workspace--wait-for-process-exit--main 'proc 0 nil nil)
                'timeout))))

(ert-deftest zettel-workspace-test-wait-for-process-exit-main-kills-the-process-on-timeout ()
  "The timeout path tears the overrunning process down."
  ;; Arrange
  (let ((killed nil))
    (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
              ((symbol-function 'accept-process-output) (lambda (&rest _) nil))
              ((symbol-function 'zettel-workspace--kill-process-safely)
               (lambda (p) (setq killed p) t)))
      ;; Act
      (zettel-workspace--wait-for-process-exit--main 'proc 0 nil nil)
      ;; Assert
      (should (eq killed 'proc)))))

;;;; ---- Tests: thread-safe process teardown ----

(ert-deftest zettel-workspace-test-kill-process-safely-deletes-on-the-main-thread ()
  "On the main thread the live process is deleted directly."
  ;; Arrange
  (let ((deleted nil))
    (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
              ((symbol-function 'delete-process) (lambda (p) (setq deleted p))))
      ;; Act
      (should (zettel-workspace--kill-process-safely 'proc))
      ;; Assert
      (should (eq deleted 'proc)))))

(ert-deftest zettel-workspace-test-kill-process-safely-is-a-no-op-for-a-dead-process ()
  "A process that is no longer live is not deleted again."
  ;; Arrange
  (let ((deleted nil))
    (cl-letf (((symbol-function 'process-live-p) (lambda (_) nil))
              ((symbol-function 'delete-process) (lambda (p) (setq deleted p))))
      ;; Act
      (should-not (zettel-workspace--kill-process-safely 'proc))
      ;; Assert
      (should-not deleted))))

(ert-deftest zettel-workspace-test-kill-process-safely-defers-off-the-main-thread ()
  "Off the main thread the delete is handed to the main thread, not run here."
  ;; Arrange
  (let ((deleted nil)
        (deferred nil))
    (cl-letf (((symbol-function 'current-thread) (lambda () 'some-worker))
              ((symbol-function 'process-live-p) (lambda (_) t))
              ((symbol-function 'process-name) (lambda (_) "proc"))
              ((symbol-function 'delete-process) (lambda (p) (setq deleted p)))
              ((symbol-function 'zettel-workspace--defer-to-main-thread)
               (lambda (thunk) (setq deferred thunk))))
      ;; Act
      (should (zettel-workspace--kill-process-safely 'proc))
      ;; Assert
      (should (functionp deferred))
      (should-not deleted))))

(ert-deftest zettel-workspace-test-defer-to-main-thread-schedules-on-the-timer-queue ()
  "The deferral hands the thunk to `run-at-time' rather than calling it.
The harness overrides `zettel-workspace--defer-to-main-thread' to run its thunk
synchronously (see test-helpers.el), so this test lifts every advice off
the symbol for its duration to reach the production body underneath, and
restores them afterwards."
  ;; Arrange
  (let ((scheduled nil)
        (called nil)
        (advices nil))
    (advice-mapc (lambda (fn props) (push (cons fn props) advices))
                 'zettel-workspace--defer-to-main-thread)
    (dolist (entry advices)
      (advice-remove 'zettel-workspace--defer-to-main-thread (car entry)))
    (unwind-protect
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (secs repeat thunk)
                     (setq scheduled (list secs repeat thunk)))))
          ;; Act
          (zettel-workspace--defer-to-main-thread (lambda () (setq called t))))
      (dolist (entry (reverse advices))
        (advice-add 'zettel-workspace--defer-to-main-thread :override (car entry)
                    (cdr entry))))
    ;; Assert
    (should (equal (list (nth 0 scheduled) (nth 1 scheduled)) '(0 nil)))
    (should-not called)))

(ert-deftest zettel-workspace-test-workspace-log-joins-the-standing-target ()
  "A second runtime appends to the target the canonical link already names."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let* ((project (make-temp-file "zettel-workspace-standing-project-" t))
           (ws "standing-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal))
           (first nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put ws :project-dir project)
            (let ((zettel-workspace-log-to-file t))
              (zettel-workspace--log ws "first instance"))
            (setq first (plist-get (zettel-workspace--workspace-log-target-entry ws) :target))
            ;; Act: a fresh runtime's registry knows nothing.
            (let ((zettel-workspace--workspace-log-targets (make-hash-table :test #'equal))
                  (zettel-workspace-log-to-file t))
              (zettel-workspace--log ws "second instance")
              ;; Assert
              (should (equal (plist-get (zettel-workspace--workspace-log-target-entry ws) :target)
                             first))
              (should (equal (file-symlink-p
                              (expand-file-name ".claude/emacs/emacs.log" project))
                             first))
              (should (string-match-p
                       "second instance"
                       (with-temp-buffer (insert-file-contents first) (buffer-string))))))
        (when (and first (file-exists-p first)) (delete-file first))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-workspace-log-mints-under-the-state-logs-directory ()
  "A minted target lives in ~/.claude-emacs/logs and carries the workspace
identity."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let* ((project (make-temp-file "zettel-workspace-mint-project-" t))
           (ws "mint-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          ;; Act
          (progn
            (zettel-workspace--ws-put ws :project-dir project)
            (let ((zettel-workspace-log-to-file t))
              (zettel-workspace--log ws "mint"))
            ;; Assert
            (let ((target (plist-get (zettel-workspace--workspace-log-target-entry ws) :target)))
              (should (equal (directory-file-name (file-name-directory target))
                             (directory-file-name (zettel-workspace--emacs-log-target-directory))))
              (should (string-prefix-p
                       (format "zettel-%s-emacs-"
                               (zettel-workspace--ws-dir-hash-cached ws))
                       (file-name-nondirectory target)))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-workspace-log-mints-past-an-over-cap-standing-target ()
  "A standing target at the cap is rotated and a fresh target is minted."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let* ((project (make-temp-file "zettel-workspace-overcap-project-" t))
           (ws "overcap-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace-log-size-cap-bytes 64)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal))
           (first nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put ws :project-dir project)
            (let ((zettel-workspace-log-to-file t))
              (zettel-workspace--log ws "first instance"))
            (setq first (plist-get (zettel-workspace--workspace-log-target-entry ws) :target))
            (write-region (make-string 200 ?x) nil first nil 'silent)
            ;; Act
            (let ((zettel-workspace--workspace-log-targets (make-hash-table :test #'equal))
                  (zettel-workspace-log-to-file t))
              (zettel-workspace--log ws "second instance")
              ;; Assert
              (let ((second (plist-get (zettel-workspace--workspace-log-target-entry ws) :target)))
                (should-not (equal second first))
                (should (equal (file-symlink-p
                                (expand-file-name ".claude/emacs/emacs.log" project))
                               second))
                (should (file-regular-p first)))))
        (when (and first (file-exists-p first)) (delete-file first))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-workspace-log-remints-past-a-dangling-link ()
  "A canonical link naming a deleted target is displaced, never followed."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let* ((project (make-temp-file "zettel-workspace-dangling-project-" t))
           (ws "dangling-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal))
           (first nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put ws :project-dir project)
            (let ((zettel-workspace-log-to-file t))
              (zettel-workspace--log ws "first instance"))
            (setq first (plist-get (zettel-workspace--workspace-log-target-entry ws) :target))
            (delete-file first)
            ;; Act
            (let ((zettel-workspace--workspace-log-targets (make-hash-table :test #'equal))
                  (zettel-workspace-log-to-file t))
              (zettel-workspace--log ws "second instance")
              ;; Assert
              (should-not (equal (plist-get (zettel-workspace--workspace-log-target-entry ws) :target)
                                 first))))
        (when (and first (file-exists-p first)) (delete-file first))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-workspace-log-standing-target-accepts-a-legacy-temp-target ()
  "A target an older instance minted into the temporary root is joined, not
renamed."
  ;; Arrange
  (let* ((project (make-temp-file "zettel-workspace-legacy-project-" t))
         (canonical (expand-file-name ".claude/emacs/emacs.log" project))
         (legacy (make-temp-file zettel-workspace--emacs-log-target-prefix nil ".log")))
    (unwind-protect
        (progn
          (make-directory (file-name-directory canonical) t)
          (make-symbolic-link legacy canonical)
          ;; Act / Assert
          (should (equal (zettel-workspace--emacs-log-standing-target canonical) legacy)))
      (delete-file legacy)
      (delete-directory project t))))

(ert-deftest zettel-workspace-test-workspace-log-standing-target-refuses-a-foreign-target ()
  "A link naming a file outside this module's naming is not joined."
  ;; Arrange
  (let* ((project (make-temp-file "zettel-workspace-foreign-project-" t))
         (canonical (expand-file-name ".claude/emacs/emacs.log" project))
         (foreign (make-temp-file "somebody-elses-" nil ".log")))
    (unwind-protect
        (progn
          (make-directory (file-name-directory canonical) t)
          (make-symbolic-link foreign canonical)
          ;; Act / Assert
          (should-not (zettel-workspace--emacs-log-standing-target canonical)))
      (delete-file foreign)
      (delete-directory project t))))

;;;; ---- Tests: log retention sweep ----

(defmacro zettel-workspace-test--with-sweep-dir (dir &rest body)
  "Run BODY with DIR bound to a fresh directory the sweep is pointed at."
  (declare (indent 1))
  `(zettel-workspace-test--with-clean-state
     (zettel-workspace-test--with-temp-dir ,dir "zettel-workspace-sweep-" ,@body)))

(defun zettel-workspace-test--sweep-file (dir name &optional age-seconds)
  "Write NAME in DIR, last written AGE-SECONDS ago (default: now); return its path."
  (let ((path (expand-file-name name dir)))
    (write-region "x" nil path nil 'silent)
    (when age-seconds
      (set-file-times path (time-subtract (current-time) age-seconds)))
    path))

(defun zettel-workspace-test--expired-age ()
  "Seconds one hour past `zettel-workspace-log-retention-seconds'."
  (+ zettel-workspace-log-retention-seconds 3600))

(ert-deftest zettel-workspace-test-log-sweep-deletes-an-expired-legacy-temp-target ()
  "A target minted into the temporary root and past the retention is deleted."
  (zettel-workspace-test--with-sweep-dir dir
    ;; Arrange
    (let ((path (zettel-workspace-test--sweep-file dir "zettel-emacs-old.log" (zettel-workspace-test--expired-age))))
      ;; Act
      (zettel-workspace--sweep-expired-log-files (list dir))
      ;; Assert
      (should-not (file-exists-p path)))))

(ert-deftest zettel-workspace-test-log-sweep-deletes-an-expired-durable-target ()
  "A durable workspace target past the retention is deleted."
  (zettel-workspace-test--with-sweep-dir dir
    ;; Arrange
    (let ((path (zettel-workspace-test--sweep-file dir "zettel-0054899b8c24410e-emacs-9A8fUl.log"
                                             (zettel-workspace-test--expired-age))))
      ;; Act
      (zettel-workspace--sweep-expired-log-files (list dir))
      ;; Assert
      (should-not (file-exists-p path)))))

(ert-deftest zettel-workspace-test-log-sweep-deletes-an-expired-target-this-runtime-names ()
  "Being named by a sink no longer keeps a target past the retention."
  (zettel-workspace-test--with-sweep-dir dir
    ;; Arrange
    (let* ((path (zettel-workspace-test--sweep-file dir "zettel-emacs-named.log" (zettel-workspace-test--expired-age)))
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (puthash "key" (list :target path) zettel-workspace--workspace-log-targets)
      ;; Act
      (zettel-workspace--sweep-expired-log-files (list dir))
      ;; Assert
      (should-not (file-exists-p path)))))

(ert-deftest zettel-workspace-test-log-sweep-keeps-a-file-inside-the-retention ()
  "A file written inside the retention is kept."
  (zettel-workspace-test--with-sweep-dir dir
    ;; Arrange
    (let ((path (zettel-workspace-test--sweep-file dir "zettel-emacs-young.log")))
      ;; Act
      (let ((result (zettel-workspace--sweep-expired-log-files (list dir))))
        ;; Assert
        (should (file-exists-p path))
        (should (equal (plist-get result :kept-young) 1))))))

(ert-deftest zettel-workspace-test-log-sweep-never-touches-a-daemon-target ()
  "The daemon's targets share the durable directory and are the daemon's to age."
  (zettel-workspace-test--with-sweep-dir dir
    ;; Arrange
    (let ((path (zettel-workspace-test--sweep-file dir "zettel-0054899b8c24410e-daemon-1.log"
                                             (zettel-workspace-test--expired-age))))
      ;; Act
      (zettel-workspace--sweep-expired-log-files (list dir))
      ;; Assert
      (should (file-exists-p path)))))

(ert-deftest zettel-workspace-test-log-sweep-never-touches-an-unrelated-file ()
  "A file whose name Emacs never mints is left alone however old."
  (zettel-workspace-test--with-sweep-dir dir
    ;; Arrange
    (let ((path (zettel-workspace-test--sweep-file dir "somebody-elses.log" (zettel-workspace-test--expired-age))))
      ;; Act
      (zettel-workspace--sweep-expired-log-files (list dir))
      ;; Assert
      (should (file-exists-p path)))))

(ert-deftest zettel-workspace-test-log-sweep-never-deletes-a-symlink ()
  "A symlink with an owned name is not a log file and is kept."
  (zettel-workspace-test--with-sweep-dir dir
    ;; Arrange
    (let ((link (expand-file-name "zettel-emacs-link.log" dir)))
      (make-symbolic-link (expand-file-name "nowhere" dir) link)
      ;; Act
      (zettel-workspace--sweep-expired-log-files (list dir))
      ;; Assert
      (should (file-symlink-p link)))))

(ert-deftest zettel-workspace-test-log-sweep-is-bounded-per-tick ()
  "One sweep tick deletes at most `zettel-workspace-log-sweep-max-files' files."
  (zettel-workspace-test--with-sweep-dir dir
    ;; Arrange
    (let ((zettel-workspace-log-sweep-max-files 2))
      (dotimes (i 5)
        (zettel-workspace-test--sweep-file dir (format "zettel-emacs-%d.log" i) (zettel-workspace-test--expired-age)))
      ;; Act
      (let ((result (zettel-workspace--sweep-expired-log-files (list dir))))
        ;; Assert
        (should (equal (plist-get result :deleted) 2))
        (should (equal (plist-get result :remaining) 3))
        (should (equal (length (directory-files dir nil "\\.log\\'")) 3))))))

(ert-deftest zettel-workspace-test-log-sweep-records-a-failed-delete ()
  "A file that cannot be deleted is counted and recorded with its path and cause."
  (zettel-workspace-test--with-sweep-dir dir
    ;; Arrange
    (let ((path (zettel-workspace-test--sweep-file dir "zettel-emacs-stuck.log" (zettel-workspace-test--expired-age)))
          (warnings nil))
      (cl-letf (((symbol-function 'delete-file)
                 (lambda (&rest _) (signal 'file-error (list "Removing old name" "permission denied"))))
                ((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warnings)))
        ;; Act
        (let ((result (zettel-workspace--sweep-expired-log-files (list dir))))
          ;; Assert
          (should (equal (plist-get result :failed) 1))
          (should (file-exists-p path))
          (should (equal (length warnings) 1))
          (should (string-match-p "elisp.core.log-sweep-delete-failed: path=.*stuck\\.log" (car warnings)))
          (should (string-match-p "permission denied" (car warnings))))))))

(ert-deftest zettel-workspace-test-log-sweep-deletes-an-expired-central-generation ()
  "A central sink generation past the retention is deleted, under the sink's own
name."
  (zettel-workspace-test--with-sweep-dir dir
    ;; Arrange
    (let* ((zettel-workspace-log-file-name (expand-file-name "my-central.log" dir))
           (path (zettel-workspace-test--sweep-file dir "my-central.log.1" (zettel-workspace-test--expired-age))))
      ;; Act
      (zettel-workspace--sweep-expired-log-files (list dir))
      ;; Assert
      (should-not (file-exists-p path)))))

(ert-deftest zettel-workspace-test-log-sweep-arms-an-idle-sweep-and-an-hourly-one ()
  "Scheduling arms the startup idle sweep and the repeating sweep."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((zettel-workspace--log-sweep-timer nil)
          (idle nil) (repeating nil))
      (cl-letf (((symbol-function 'run-with-idle-timer)
                 (lambda (secs repeat fn) (push (list secs repeat fn) idle) 'idle-timer))
                ((symbol-function 'run-with-timer)
                 (lambda (secs repeat fn) (push (list secs repeat fn) repeating) (timer-create))))
        ;; Act
        (zettel-workspace-schedule-log-retention-sweep)
        ;; Assert
        (should (equal idle (list (list zettel-workspace-log-sweep-idle-seconds nil
                                        #'zettel-workspace--sweep-expired-log-files))))
        (should (equal repeating (list (list zettel-workspace-log-sweep-interval-seconds
                                             zettel-workspace-log-sweep-interval-seconds
                                             #'zettel-workspace--sweep-expired-log-files))))))))

(ert-deftest zettel-workspace-test-log-sweep-rescheduling-cancels-the-earlier-timer ()
  "A second scheduling cancels the repeating timer the first armed."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((zettel-workspace--log-sweep-timer nil)
          (cancelled nil))
      (cl-letf (((symbol-function 'run-with-idle-timer) (lambda (&rest _) 'idle-timer))
                ((symbol-function 'run-with-timer) (lambda (&rest _) (timer-create)))
                ((symbol-function 'cancel-timer) (lambda (timer) (push timer cancelled))))
        (let ((first (zettel-workspace-schedule-log-retention-sweep)))
          ;; Act
          (zettel-workspace-schedule-log-retention-sweep)
          ;; Assert
          (should (equal cancelled (list first))))))))

(defmacro zettel-workspace-test--with-roster-dirs (dirs &rest body)
  "Run BODY with the last roster push naming exactly DIRS, closed or not."
  (declare (indent 1))
  `(let ((zettel-workspace-roster-view '(:pushed t)))
     (cl-letf (((symbol-function 'zettel-workspace-roster-walk)
                (lambda (_roster)
                  (mapcar (lambda (dir) (list :row (list :workspace (list :workspace (list :dir dir)))))
                          ,dirs))))
       ,@body)))

(defun zettel-workspace-test--plant-emacs-log-link (workspace target)
  "Plant WORKSPACE's canonical `emacs.log' link naming TARGET."
  (let ((canonical (zettel-workspace--workspace-emacs-log-path workspace)))
    (make-directory (file-name-directory canonical) t)
    (make-symbolic-link target canonical)
    canonical))

(ert-deftest zettel-workspace-test-a-dangling-owned-log-link-is-retired ()
  "A roster workspace's link naming a removed target of ours is removed."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let* ((workspace (make-temp-file "zettel-workspace-dangling-ws-" t))
           (gone (expand-file-name "zettel-emacs-gone.log" temporary-file-directory))
           (zettel-workspace--dangling-log-links-checked (make-hash-table :test #'equal)))
      (unwind-protect
          (zettel-workspace-test--with-roster-dirs (list workspace)
            (let ((canonical (zettel-workspace-test--plant-emacs-log-link workspace gone)))
              ;; Act
              (zettel-workspace--retire-dangling-emacs-log-links nil)
              ;; Assert
              (should-not (file-symlink-p canonical))))
        (delete-directory workspace t)))))

(ert-deftest zettel-workspace-test-a-live-log-link-is-kept ()
  "A link whose target exists is left exactly as it is."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let* ((workspace (make-temp-file "zettel-workspace-live-ws-" t))
           (target (make-temp-file "zettel-workspace-emacs-live-" nil ".log"))
           (zettel-workspace--dangling-log-links-checked (make-hash-table :test #'equal)))
      (unwind-protect
          (zettel-workspace-test--with-roster-dirs (list workspace)
            (let ((canonical (zettel-workspace-test--plant-emacs-log-link workspace target)))
              ;; Act
              (zettel-workspace--retire-dangling-emacs-log-links nil)
              ;; Assert
              (should (equal (file-symlink-p canonical) target))))
        (delete-file target)
        (delete-directory workspace t)))))

(ert-deftest zettel-workspace-test-a-dangling-foreign-log-link-is-kept ()
  "A link naming a file this module could not have minted is the workspace's."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let* ((workspace (make-temp-file "zettel-workspace-foreign-ws-" t))
           (foreign (expand-file-name "somebody-elses-gone.log" temporary-file-directory))
           (zettel-workspace--dangling-log-links-checked (make-hash-table :test #'equal)))
      (unwind-protect
          (zettel-workspace-test--with-roster-dirs (list workspace)
            (let ((canonical (zettel-workspace-test--plant-emacs-log-link workspace foreign)))
              ;; Act
              (zettel-workspace--retire-dangling-emacs-log-links nil)
              ;; Assert
              (should (equal (file-symlink-p canonical) foreign))))
        (delete-directory workspace t)))))

;;; The merged workspaces' links: their directories are on the merged pages

(defun zettel-workspace-test--merged-page (dirs)
  "Return a decoded ListMergedWorkspaces success whose rows live in DIRS.
It is the last page, of merged set 3."
  (zettel-workspace-test--merged-answer
   3 (mapcar (lambda (dir) (list :workspace (list :workspace (list :id dir :dir dir))))
             dirs)))

(defmacro zettel-workspace-test--with-merged-pages (answers &rest body)
  "Run BODY with the async merged-page verb answering ANSWERS, page by call.
Each is a response for `:on-response', or `(:failure D)' for `:on-failure'.
`asked' counts the pages asked for."
  (declare (indent 1))
  `(let ((answers ,answers) (asked 0))
     (cl-letf (((symbol-function 'zettel-workspace-rpc-list-merged-workspaces)
                (cl-function
                 (lambda (_conn _request &key on-response on-failure _timeout)
                   (cl-incf asked)
                   (let ((answer (pop answers)))
                     (if (eq (car answer) :failure)
                         (funcall on-failure (cadr answer))
                       (funcall on-response answer)))))))
       ,@body)))

(defun zettel-workspace-test--merged-roster (token)
  "A roster view whose Recently Merged summary names merged set TOKEN."
  (list :recently-merged (list :merged-revision (list :revision token))))

(ert-deftest zettel-workspace-test-merged-workspace-dirs-are-every-merged-pages-dirs ()
  "Every merged page is read in one request, and every row's directory handed over
in order."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-merged-pages
        (list (zettel-workspace-test--merged-page '("/m/1" "/m/2" "/m/3")))
      (let ((got nil) (zettel-workspace-roster-view nil))
        ;; Act
        (zettel-workspace--merged-workspace-dirs 'conn (lambda (dirs) (setq got dirs)) #'ignore)
        ;; Assert
        (should (equal (list got asked) '(("/m/1" "/m/2" "/m/3") 1)))))))

(ert-deftest zettel-workspace-test-a-dangling-merged-log-link-is-retired ()
  "A merged workspace, in no stream, still has its dangling link retired."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let* ((workspace (make-temp-file "zettel-workspace-merged-ws-" t))
           (gone (expand-file-name "zettel-emacs-gone.log" temporary-file-directory))
           (zettel-workspace--dangling-log-links-checked (make-hash-table :test #'equal))
           (zettel-workspace--merged-log-links-token nil)
           (zettel-workspace-roster--stream-conn 'conn))
      (unwind-protect
          (zettel-workspace-test--with-roster-dirs nil
            (zettel-workspace-test--with-merged-pages (list (zettel-workspace-test--merged-page (list workspace)))
              (let ((canonical (zettel-workspace-test--plant-emacs-log-link workspace gone)))
                ;; Act
                (zettel-workspace--retire-dangling-emacs-log-links (zettel-workspace-test--merged-roster 3))
                ;; Assert
                (should-not (file-symlink-p canonical)))))
        (delete-directory workspace t)))))

(ert-deftest zettel-workspace-test-merged-log-links-are-read-once-per-merged-set ()
  "A push naming the merged set already read asks for no merged page."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--dangling-log-links-checked (make-hash-table :test #'equal))
          (zettel-workspace--merged-log-links-token nil)
          (zettel-workspace-roster--stream-conn 'conn))
      (zettel-workspace-test--with-roster-dirs nil
        (zettel-workspace-test--with-merged-pages (list (zettel-workspace-test--merged-page nil)
                                                  (zettel-workspace-test--merged-page nil))
          ;; Act
          (zettel-workspace--retire-dangling-emacs-log-links (zettel-workspace-test--merged-roster 3))
          (zettel-workspace--retire-dangling-emacs-log-links (zettel-workspace-test--merged-roster 3))
          ;; Assert
          (should (= asked 1)))))))

(ert-deftest zettel-workspace-test-merged-log-links-are-read-again-when-the-set-changes ()
  "A push naming another merged set reads its pages."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--dangling-log-links-checked (make-hash-table :test #'equal))
          (zettel-workspace--merged-log-links-token nil)
          (zettel-workspace-roster--stream-conn 'conn))
      (zettel-workspace-test--with-roster-dirs nil
        (zettel-workspace-test--with-merged-pages (list (zettel-workspace-test--merged-page nil)
                                                  (zettel-workspace-test--merged-page nil))
          ;; Act
          (zettel-workspace--retire-dangling-emacs-log-links (zettel-workspace-test--merged-roster 3))
          (zettel-workspace--retire-dangling-emacs-log-links (zettel-workspace-test--merged-roster 4))
          ;; Assert
          (should (= asked 2)))))))

(ert-deftest zettel-workspace-test-a-failed-merged-read-is-surfaced-and-asked-again ()
  "A merged page that fails is recorded at ERROR, and the next push asks again."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--dangling-log-links-checked (make-hash-table :test #'equal))
          (zettel-workspace--merged-log-links-token nil)
          (zettel-workspace-roster--stream-conn 'conn)
          (errors nil)
          (infos nil))
      (zettel-workspace-test--with-roster-dirs nil
        (zettel-workspace-test--with-merged-pages
            (list '(:arm :error :value (:cause (:arm :not-ready :value nil)))
                  (zettel-workspace-test--merged-page nil))
          (cl-letf (((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into errors))
                    ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into infos)))
            ;; Act
            (zettel-workspace--retire-dangling-emacs-log-links (zettel-workspace-test--merged-roster 3))
            (let ((token-after-failure zettel-workspace--merged-log-links-token))
              (zettel-workspace--retire-dangling-emacs-log-links (zettel-workspace-test--merged-roster 3))
              ;; Assert
              (should (equal (list errors token-after-failure asked
                                   (seq-filter (lambda (line) (string-prefix-p "elisp.core.merged-log-dirs-retry" line))
                                               infos))
                             '(("elisp.roster.merged-page-failed: page=0 cause=error-arm :not-ready")
                               nil 2
                               ("elisp.core.merged-log-dirs-retry-next-push: token=3 failure=(0 \"error-arm :not-ready\")")))))))))))

(ert-deftest zettel-workspace-test-merged-log-links-ask-nothing-without-a-roster-connection ()
  "With no connection under the roster nothing is asked, and the next push asks."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--dangling-log-links-checked (make-hash-table :test #'equal))
          (zettel-workspace--merged-log-links-token nil)
          (zettel-workspace-roster--stream-conn nil))
      (zettel-workspace-test--with-roster-dirs nil
        (zettel-workspace-test--with-merged-pages nil
          ;; Act
          (zettel-workspace--retire-dangling-emacs-log-links (zettel-workspace-test--merged-roster 3))
          ;; Assert
          (should (equal (list asked zettel-workspace--merged-log-links-token) '(0 nil))))))))

;;;; ---- Tests: the one PATH lookup ----

(ert-deftest zettel-workspace-test-core-executable-find-is-a-registered-boundary ()
  "The shared PATH lookup is registered, so the harness guards every caller."
  ;; Arrange / Act / Assert
  (should (memq 'zettel-workspace--executable-find zettel-workspace--external-boundary-functions)))

(ert-deftest zettel-workspace-test-core-executable-find-answers-the-path-lookup ()
  "The shared PATH lookup answers exactly what `executable-find' answers."
  ;; Arrange: the real wrapper, captured before the harness guarded it.
  (let ((real (cdr (assq 'zettel-workspace--executable-find
                         zettel-workspace-test--external-original-functions)))
        (asked nil))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (program &rest _) (setq asked program) "/opt/bin/tool")))
      ;; Act
      (let ((answer (funcall real "tool")))
        ;; Assert
        (should (equal asked "tool"))
        (should (equal answer "/opt/bin/tool"))))))

;;;; ---- Tests: a record nobody will read costs nearly nothing ----
;;
;; A dropped debug record (below `zettel-workspace-log-file-level', no message) is
;; returned from before routing or building when its scope is certainly
;; central; one naming a workspace is still routed and its identity checked.

(defmacro zettel-workspace-test--with-dropped-debug (&rest body)
  "Run BODY with the durable sink on at `info', so a debug record is dropped."
  (declare (indent 0))
  `(zettel-workspace-test--with-clean-state
     (zettel-workspace-test--with-temp-logfile path
       (let ((zettel-workspace-log-file-level 'info)
             (zettel-debug nil)
             (zettel-workspace--log-context-workspace nil)
             (zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)))
         (ignore path)
         ,@body))))

(defun zettel-workspace-test--refuse (name)
  "Return a function that fails the test when NAME is called."
  (lambda (&rest _) (error "%s must not be called for a dropped central record" name)))

(ert-deftest zettel-workspace-test-dropped-central-record-is-neither-routed-nor-built ()
  "A dropped debug record with a certainly central scope routes and builds nothing."
  (dolist (scope (list '(:zettel-workspace-central "central by declaration")
                       zettel-workspace--global-log-scope
                       '(:zettel-workspace-context "no context supplies a workspace")))
    (zettel-workspace-test--with-dropped-debug
      ;; Arrange
      (cl-letf (((symbol-function 'zettel-workspace--buffer-owner) (lambda (_buffer) nil))
                ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil))
                ((symbol-function 'zettel-workspace--resolve-log-workspace)
                 (zettel-workspace-test--refuse "routing"))
                ((symbol-function 'zettel-workspace--log-record)
                 (zettel-workspace-test--refuse "the record builder"))
                ((symbol-function 'zettel-workspace--build-log-text)
                 (zettel-workspace-test--refuse "the display text")))
        ;; Act / Assert
        (should-not (zettel-workspace--log scope "elisp.test.dropped-central x={x}" :x 1))))))

(ert-deftest zettel-workspace-test-dropped-context-record-in-a-workspace-is-routed ()
  "A context marker that resolves to a workspace is routed, not short-circuited."
  (zettel-workspace-test--with-dropped-debug
    ;; Arrange
    (let ((routed nil)
          (real-resolve (symbol-function 'zettel-workspace--resolve-log-workspace)))
      (cl-letf (((symbol-function 'zettel-workspace--buffer-owner) (lambda (_buffer) "ctx-ws"))
                ((symbol-function 'zettel-workspace--resolve-log-workspace)
                 (lambda (ws fmt) (setq routed t) (funcall real-resolve ws fmt)))
                ((symbol-function 'display-warning) #'ignore))
        ;; Act
        (zettel-workspace--log '(:zettel-workspace-context "fallback reason") "elisp.test.ctx")
        ;; Assert
        (should routed)))))

(ert-deftest zettel-workspace-test-dropped-unattributed-record-still-records-the-routing-error ()
  "A dropped record naming NO workspace keeps its ERROR routing record."
  (zettel-workspace-test--with-dropped-debug
    ;; Arrange
    (cl-letf (((symbol-function 'zettel-workspace--buffer-owner) (lambda (_buffer) nil))
              ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil))
              ((symbol-function 'display-warning) #'ignore))
      ;; Act
      (zettel-workspace--log nil "elisp.test.dropped-unattributed")
      ;; Assert
      (let ((record (zettel-workspace-test--log-record-for path "log-routing-error")))
        (should (equal (alist-get 'level record) "error"))))))

(ert-deftest zettel-workspace-test-dropped-record-of-a-sinkless-workspace-announces-the-fallback ()
  "A dropped record naming a workspace with no sink still announces the fallback."
  (zettel-workspace-test--with-dropped-debug
    ;; Arrange
    (cl-letf (((symbol-function 'display-warning) #'ignore))
      ;; Act
      (zettel-workspace--log "missing-ws" "elisp.test.dropped-sinkless")
      ;; Assert
      (should (zettel-workspace-test--log-record-for path "log-central-fallback")))))

(ert-deftest zettel-workspace-test-dropped-workspace-record-is-not-built ()
  "A dropped record of a routable workspace is routed but never serialized."
  (zettel-workspace-test--with-dropped-debug
    ;; Arrange
    (let ((project (make-temp-file "zettel-workspace-dropped-ws-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "dropped-ws" :project-dir project)
            (cl-letf (((symbol-function 'zettel-workspace--log-record)
                       (zettel-workspace-test--refuse "the record builder")))
              ;; Act / Assert
              (should-not (zettel-workspace--log "dropped-ws" "elisp.test.dropped-ws"))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-dropped-workspace-record-still-checks-its-format ()
  "A format its arguments do not satisfy signals for a dropped record, as when
built."
  (zettel-workspace-test--with-dropped-debug
    ;; Arrange
    (let ((project (make-temp-file "zettel-workspace-dropped-format-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "dropped-format" :project-dir project)
            ;; Act / Assert
            (should-error (zettel-workspace--emit-log
                           "dropped-format"
                           (car (zettel-workspace--log-msg "elisp.test.bad-format n={n}" :n 1)))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-dropped-workspace-record-still-checks-its-session-identity ()
  "An invalid session id signals for a dropped record exactly as when built."
  (zettel-workspace-test--with-dropped-debug
    ;; Arrange
    (let ((project (make-temp-file "zettel-workspace-dropped-identity-" t)))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "dropped-identity" :project-dir project)
            (cl-letf (((symbol-function 'zettel-workspace--ws-observed-claude-session-id)
                       (lambda (_ws) 42)))
              ;; Act / Assert
              (should-error (zettel-workspace--log "dropped-identity" "elisp.test.bad-session"))))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-dropped-record-still-checks-the-request-id ()
  "An invalid bound request id signals for a dropped workspace record."
  (zettel-workspace-test--with-dropped-debug
    ;; Arrange
    (let ((project (make-temp-file "zettel-workspace-dropped-request-" t))
          (zettel-workspace--log-context-request-id ""))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "dropped-request" :project-dir project)
            ;; Act / Assert
            (should-error (zettel-workspace--log "dropped-request" "elisp.test.bad-request")))
        (delete-directory project t)))))

(ert-deftest zettel-workspace-test-log-dir-confirmed-within-a-record-is-reused ()
  "A directory confirmed once while a record is emitted is not asked again."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let* ((project (make-temp-file "zettel-workspace-confirmed-" t))
           (zettel-workspace--log-dir-confirmed (list :confirmed))
           (first (zettel-workspace--log-dir-truename project)))
      (delete-directory project t)
      ;; Act / Assert
      (should (equal (zettel-workspace--log-dir-truename project) first)))))

(ert-deftest zettel-workspace-test-log-dir-outside-a-record-is-asked-every-time ()
  "Outside a record the directory's existence is confirmed on every call."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((project (make-temp-file "zettel-workspace-unconfirmed-" t))
          (zettel-workspace--log-dir-confirmed nil))
      (zettel-workspace--log-dir-truename project)
      (delete-directory project t)
      ;; Act / Assert
      (should-not (zettel-workspace--log-dir-truename project)))))

(ert-deftest zettel-workspace-test-shown-central-debug-record-is-still-built ()
  "Debug visibility shows the record, so the fast path is not taken."
  (zettel-workspace-test--with-dropped-debug
    ;; Arrange
    (let ((shown nil)
          (zettel-debug t))
      (cl-letf (((symbol-function 'message)
                 (lambda (_fmt text) (setq shown text))))
        ;; Act
        (zettel-workspace--log '(:zettel-workspace-central "shown") "elisp.test.shown x={x}" :x 7)
        ;; Assert
        (should (string-match-p "elisp.test.shown x=7" shown))))))

(ert-deftest zettel-workspace-test-persisted-central-debug-record-is-still-written ()
  "A central debug record the threshold admits is written as before."
  (zettel-workspace-test--with-dropped-debug
    ;; Arrange
    (let ((zettel-workspace-log-file-level 'debug))
      ;; Act
      (zettel-workspace--log '(:zettel-workspace-central "persisted") "elisp.test.persisted-central")
      ;; Assert
      (should (zettel-workspace-test--log-record-for path "persisted-central")))))

;;;; ---- Tests: the shared vocabulary reader ----

(defmacro zettel-workspace-test-core--with-vocab (json &rest body)
  "Run BODY with `zettel-workspace--vocab-dir' a temp dir holding t.json = JSON."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "zettel-workspace-vocab" t))
          (zettel-workspace--vocab-dir (file-name-as-directory dir)))
     (unwind-protect
         (progn
           (with-temp-file (expand-file-name "t.json" dir) (insert ,json))
           ,@body)
       (delete-directory dir t))))

(ert-deftest zettel-workspace-test-core-vocab-read-answers-a-nested-member ()
  "Each key names one member deeper."
  ;; Arrange
  (zettel-workspace-test-core--with-vocab "{\"a\": {\"b\": 7}}"
    ;; Act / Assert
    (should (= (zettel-workspace-vocab-read "t.json" "a" "b") 7))))

(ert-deftest zettel-workspace-test-core-vocab-read-signals-a-missing-member ()
  "A member the file lacks is a broken contract."
  ;; Arrange
  (zettel-workspace-test-core--with-vocab "{\"a\": {}}"
    ;; Act
    (let ((err (should-error (zettel-workspace-vocab-read "t.json" "a" "b"))))
      ;; Assert
      (should (equal (cadr err) "zettel: t.json has no member (\"a\" \"b\")")))))

(ert-deftest zettel-workspace-test-core-vocab-read-signals-a-member-of-no-object ()
  "A key below a value that is no object signals."
  ;; Arrange
  (zettel-workspace-test-core--with-vocab "{\"a\": 3}"
    ;; Act
    (let ((err (should-error (zettel-workspace-vocab-read "t.json" "a" "b"))))
      ;; Assert
      (should (equal (cadr err) "zettel: t.json at (\"a\") is no object")))))

(ert-deftest zettel-workspace-test-core-vocab-read-reads-the-checked-in-files ()
  "The real vocabulary directory resolves beside the module."
  (should (natnump (zettel-workspace-vocab-read "image-thumbnail.json" "height_px"))))

;;;; ---- Tests: a durable level other than info is a window ----

(defvar zettel-workspace-test--level-window-fixture-path
  (expand-file-name "../proto/vocab/log-level-window.json"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The level window fixture, resolved at load beside this file.")

(defun zettel-workspace-test--read-level-window-fixture ()
  "Return the level window fixture as a plist."
  (with-temp-buffer
    (insert-file-contents zettel-workspace-test--level-window-fixture-path)
    (json-parse-buffer :object-type 'plist :array-type 'list :null-object nil)))

(ert-deftest zettel-workspace-test-log-level-window-lasts-the-fixture-window ()
  "The window's length is the cross-language contract's."
  ;; Arrange / Act / Assert
  (should (= zettel-workspace--log-level-window-seconds
             (plist-get (zettel-workspace-test--read-level-window-fixture) :window_seconds))))

(ert-deftest zettel-workspace-test-log-level-window-answers-every-fixture-case ()
  "Each case of proto/vocab/log-level-window.json is answered as Go and TypeScript
answer it."
  (dolist (case (plist-get (zettel-workspace-test--read-level-window-fixture) :cases))
    ;; Arrange
    (let ((select (lambda ()
                    (zettel-workspace--log-level-window (plist-get case :level)
                                                  (plist-get case :until)
                                                  (plist-get case :now)))))
      ;; Act / Assert
      (if (equal (plist-get case :outcome) "refused")
          (should-error (funcall select))
        (let ((selection (funcall select)))
          (should (equal (list (plist-get case :name)
                               (symbol-name (plist-get selection :outcome))
                               (symbol-name (plist-get selection :level))
                               (plist-get selection :until))
                         (list (plist-get case :name)
                               (plist-get case :outcome)
                               (plist-get case :effective)
                               (plist-get case :until_effective)))))))))

(defmacro zettel-workspace-test--with-level-window (clock &rest body)
  "Run BODY at debug until Unix second 1000300, on the settable CLOCK cell."
  (declare (indent 1))
  `(let* ((,clock (list 1000000))
          (zettel-workspace--log-level-clock (lambda () (car ,clock)))
          (zettel-workspace-log-file-level 'debug)
          (zettel-workspace--log-level-expires-at 1000300))
     ,@body))

(ert-deftest zettel-workspace-test-log-level-window-admits-debug-before-it-ends ()
  "Inside its window the debug level stands."
  (zettel-workspace-test--with-level-window clock
    ;; Arrange
    (setcar clock 1000299)
    ;; Act / Assert
    (should (zettel-workspace--log-record-persists-p "debug" "normal"))))

(ert-deftest zettel-workspace-test-log-level-window-reverts-to-info-at-its-end ()
  "At its end the window reverts the level to info."
  (zettel-workspace-test--with-level-window clock
    (cl-letf (((symbol-function 'zettel-workspace--emit-info) #'ignore))
      ;; Arrange
      (setcar clock 1000300)
      ;; Act
      (let ((persisted (zettel-workspace--log-record-persists-p "debug" "normal")))
        ;; Assert
        (should-not persisted)
        (should (eq zettel-workspace-log-file-level 'info))
        (should-not zettel-workspace--log-level-expires-at)))))

(ert-deftest zettel-workspace-test-log-level-window-end-is-recorded-once-at-info ()
  "The revert is one info record, whatever follows it."
  (zettel-workspace-test--with-level-window clock
    ;; Arrange
    (let ((recorded nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (lambda (_ws site &rest _) (push (zettel-workspace-log-site-template site) recorded))))
        (setcar clock 1000400)
        ;; Act
        (zettel-workspace--log-record-persists-p "debug" "normal")
        (zettel-workspace--log-record-persists-p "info" "normal"))
      ;; Assert
      (should (= (length recorded) 1))
      (should (string-match-p "elisp.core.log-level-window: .* reverted to info" (car recorded))))))

(ert-deftest zettel-workspace-test-log-level-without-a-window-never-ends ()
  "A level set without a window (a direct `setq') is not ended by the clock."
  ;; Arrange
  (let ((zettel-workspace-log-file-level 'debug)
        (zettel-workspace--log-level-expires-at nil)
        (zettel-workspace--log-level-clock (lambda () 9999999999)))
    ;; Act / Assert
    (should (zettel-workspace--log-record-persists-p "debug" "normal"))))

(ert-deftest zettel-workspace-test-set-log-file-level-debug-opens-a-window ()
  "Setting debug interactively opens the longest window from now."
  (cl-letf (((symbol-function 'message) #'ignore)
            ((symbol-function 'zettel-workspace--emit-info) #'ignore))
    ;; Arrange
    (let ((zettel-workspace-log-file-level 'info)
          (zettel-workspace--log-level-expires-at nil)
          (zettel-workspace--log-level-clock (lambda () 1000000)))
      ;; Act
      (zettel-workspace-set-log-file-level 'debug)
      ;; Assert
      (should (= zettel-workspace--log-level-expires-at 1000300)))))

(ert-deftest zettel-workspace-test-set-log-file-level-info-closes-the-window ()
  "Setting info interactively leaves no window behind."
  (cl-letf (((symbol-function 'message) #'ignore)
            ((symbol-function 'zettel-workspace--emit-info) #'ignore))
    ;; Arrange
    (let ((zettel-workspace-log-file-level 'debug)
          (zettel-workspace--log-level-expires-at 1000300)
          (zettel-workspace--log-level-clock (lambda () 1000000)))
      ;; Act
      (zettel-workspace-set-log-file-level 'info)
      ;; Assert
      (should-not zettel-workspace--log-level-expires-at))))

(ert-deftest zettel-workspace-test-toggle-verbose-to-disk-on-opens-a-window ()
  "Turning the verbose rung on is a debug window like any other."
  (cl-letf (((symbol-function 'message) #'ignore)
            ((symbol-function 'zettel-workspace--emit-info) #'ignore))
    ;; Arrange
    (let ((zettel-workspace-log-file-level 'info)
          (zettel-workspace--log-level-expires-at nil)
          (zettel-workspace--log-level-clock (lambda () 1000000)))
      ;; Act
      (zettel-workspace-toggle-verbose-to-disk)
      ;; Assert
      (should (= zettel-workspace--log-level-expires-at 1000300)))))

(ert-deftest zettel-workspace-test-log-level-ignored-leftover-is-noted-at-info ()
  "A level asked for without a window is said at info, once."
  ;; Arrange
  (let ((noted nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-info)
               (zettel-workspace-test--record-into noted)))
      ;; Act
      (zettel-workspace--note-log-level-selection
       (zettel-workspace--log-level-window "debug" nil 1000000)))
    ;; Assert
    (should (equal (length noted) 1))
    (should (string-match-p "outcome=no_expiry" (car noted)))))

(ert-deftest zettel-workspace-test-log-level-honored-window-is-not-noted ()
  "A level started where it was asked to is not noted."
  ;; Arrange
  (let ((noted nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-info)
               (lambda (&rest args) (push args noted))))
      ;; Act
      (zettel-workspace--note-log-level-selection
       (zettel-workspace--log-level-window "debug" "1000300" 1000000)))
    ;; Assert
    (should-not noted)))

(ert-deftest zettel-workspace-test-log-level-window-end-lands-in-the-durable-sink ()
  "The revert is written through the one logging function, at info."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-logfile path
      (zettel-workspace-test--with-level-window clock
        (cl-letf (((symbol-function 'message) #'ignore))
          ;; Arrange
          (setcar clock 1000300)
          ;; Act
          (zettel-workspace--log '(:zettel-workspace-central "test") "elisp.test.after-window")
          ;; Assert
          (let ((records (zettel-workspace-test--log-records path)))
            (should (equal (mapcar (lambda (r) (alist-get 'level r)) records) '("info")))
            (should (string-match-p "reverted to info"
                                    (alist-get 'message (car records))))))))))

;;;; ---- Tests: a count of something ----

(ert-deftest zettel-workspace-test-core-count-noun-of-one-is-singular ()
  "Exactly one takes the singular."
  ;; Arrange, Act, Assert.
  (should (equal (zettel-workspace-count-noun 1 "agent") "1 agent")))

(ert-deftest zettel-workspace-test-core-count-noun-of-many-adds-s ()
  "More than one takes the noun with an s."
  ;; Arrange, Act, Assert.
  (should (equal (zettel-workspace-count-noun 3 "agent") "3 agents")))

(ert-deftest zettel-workspace-test-core-count-noun-of-zero-is-plural ()
  "Zero takes the plural, never the singular."
  ;; Arrange, Act, Assert.
  (should (equal (zettel-workspace-count-noun 0 "agent") "0 agents")))

(ert-deftest zettel-workspace-test-core-count-noun-takes-an-irregular-plural ()
  "A noun whose plural is no added s names it."
  ;; Arrange, Act, Assert.
  (should (equal (zettel-workspace-count-noun 2 "shell or agent" "shells and agents") "2 shells and agents")))

(ert-deftest zettel-workspace-test-core-plural-noun-without-the-count ()
  "The noun alone follows the same rule."
  ;; Arrange, Act, Assert.
  (should (equal (list (zettel-workspace-plural-noun 1 "update") (zettel-workspace-plural-noun 2 "update"))
                 '("update" "updates"))))

;;;; ---- Tests: how long ago ----

(ert-deftest zettel-workspace-test-core-annotation-column-is-gap-past-the-widest-name ()
  "The column is GAP past the widest name."
  (should (= (zettel-workspace-annotation-column '("ab" "abcd" "a") 2) 6)))

(ert-deftest zettel-workspace-test-core-annotation-column-measures-display-width ()
  "A wide character counts its display width, not its length."
  (should (= (zettel-workspace-annotation-column '("日本") 1) 5)))

(ert-deftest zettel-workspace-test-core-annotation-column-measures-an-image-in-pixels ()
  "A name drawn after an image is as wide as the image draws, not its characters."
  (cl-letf (((symbol-function 'string-pixel-width) (lambda (&rest _) 40))
            ((symbol-function 'frame-char-width) (lambda (&rest _) 10)))
    (should (= (zettel-workspace-annotation-column (list (propertize "P1" 'display "img")) 1) 5))))

(ert-deftest zettel-workspace-test-core-display-width-of-plain-text-is-its-string-width ()
  "Plain text measures by `string-width', wide glyphs included."
  (should (= (zettel-workspace-display-width "日本a") 5)))

(ert-deftest zettel-workspace-test-core-display-width-of-an-image-is-its-pixels-in-columns ()
  "A string carrying a `display' image measures its pixels in columns."
  (cl-letf (((symbol-function 'string-pixel-width) (lambda (&rest _) 40))
            ((symbol-function 'frame-char-width) (lambda (&rest _) 10)))
    (should (= (zettel-workspace-display-width (propertize " " 'display "img")) 4))))

(ert-deftest zettel-workspace-test-core-display-width-rounds-pixels-up ()
  "A pixel width short of a whole column rounds UP, never under-reserving."
  (cl-letf (((symbol-function 'string-pixel-width) (lambda (&rest _) 41))
            ((symbol-function 'frame-char-width) (lambda (&rest _) 10)))
    (should (= (zettel-workspace-display-width (propertize " " 'display "img")) 5))))

(ert-deftest zettel-workspace-test-core-annotation-column-of-no-names-is-the-gap ()
  "No names, and the column is the gap alone."
  (should (= (zettel-workspace-annotation-column nil 4) 4)))

(ert-deftest zettel-workspace-test-core-format-age-reads-seconds ()
  "A span under a minute reads in seconds."
  ;; Arrange, Act, Assert.
  (should (equal (zettel-workspace-format-age 1000 31000) "30s ago")))

(ert-deftest zettel-workspace-test-core-format-age-reads-minutes ()
  "A span under an hour reads in whole minutes."
  ;; Arrange, Act, Assert.
  (should (equal (zettel-workspace-format-age 0 (* 1000 659)) "10m ago")))

(ert-deftest zettel-workspace-test-core-format-age-reads-hours ()
  "A span under a day reads in whole hours."
  ;; Arrange, Act, Assert.
  (should (equal (zettel-workspace-format-age 0 (* 1000 7200)) "2h ago")))

(ert-deftest zettel-workspace-test-core-format-age-reads-days ()
  "A span of a day or more reads in whole days."
  ;; Arrange, Act, Assert.
  (should (equal (zettel-workspace-format-age 0 (* 1000 86400 3)) "3d ago")))

(ert-deftest zettel-workspace-test-core-format-age-at-the-minute-boundary ()
  "Sixty seconds is the first minute, not sixty seconds."
  ;; Arrange, Act, Assert.
  (should (equal (zettel-workspace-format-age 0 60000) "1m ago")))

(ert-deftest zettel-workspace-test-core-format-age-of-a-future-instant-is-none ()
  "An instant a moment past now reads as no time at all, never negative."
  ;; Arrange, Act, Assert.
  (should (equal (zettel-workspace-format-age 5000 1000) "0s ago")))


;;;; ---- The wall clock in Unix milliseconds ----

(ert-deftest zettel-workspace-test-core-now-reads-the-wall-clock-in-seconds ()
  "The measurement clock is the wall clock's float seconds."
  (cl-letf (((symbol-function 'float-time) (lambda (&optional _) 1700000000.25)))
    (should (equal (zettel-workspace--now) 1700000000.25))))

(ert-deftest zettel-workspace-test-core-now-unix-ms-reads-the-wall-clock-in-milliseconds ()
  "The instant is the wall clock's seconds times 1000, truncated to an integer."
  (cl-letf (((symbol-function 'float-time) (lambda (&optional _) 1700000000.1239)))
    (should (equal (zettel-workspace--now-unix-ms) 1700000000123))))

;;;; ---- Serialized reports ----

;;;; ---- Daemon-wide reports to the newest daemon ----

(ert-deftest zettel-workspace-test-core-send-to-newest-hands-the-newest-link-to-send ()
  "A report runs SEND with the newest daemon's connection."
  (let ((serial (zettel-workspace-serial-create))
        (got nil))
    (cl-letf (((symbol-function 'zettel-workspace-link-newest) (lambda () 'newest)))
      (zettel-workspace-serial-send-to-newest serial #'ignore 'scope "x.report"
                                        (lambda (conn _done) (setq got conn))))
    (should (eq got 'newest))))

(ert-deftest zettel-workspace-test-core-send-to-newest-with-no-link-records-the-skip ()
  "With no daemon the report sends nothing and records why."
  (let ((serial (zettel-workspace-serial-create))
        (sent nil)
        (records nil))
    (cl-letf (((symbol-function 'zettel-workspace-link-newest) #'ignore)
              ((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-leveled-into records 'debug)))
      (zettel-workspace-serial-send-to-newest serial #'ignore 'scope "x.report" (lambda (&rest _) (setq sent t))))
    (should-not sent)
    (should (equal records '((debug . "elisp.x.report skipped reason=no-link"))))))

(ert-deftest zettel-workspace-test-core-send-to-newest-in-flight-records-the-debt ()
  "A report while one is in flight is owed, and recorded as owed."
  (let ((serial (zettel-workspace-serial-create))
        (sent 0)
        (records nil))
    (cl-letf (((symbol-function 'zettel-workspace-link-newest) (lambda () 'newest))
              ((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-leveled-into records 'debug)))
      (zettel-workspace-serial-send-to-newest serial #'ignore 'scope "x.report" (lambda (&rest _) (cl-incf sent)))
      (zettel-workspace-serial-send-to-newest serial #'ignore 'scope "x.report" (lambda (&rest _) (cl-incf sent))))
    (should (= sent 1))
    (should (zettel-workspace-serial-owed serial))
    (should (equal records '((debug . "elisp.x.report owed reason=in-flight"))))))

(ert-deftest zettel-workspace-test-core-daemon-wide-reports-share-one-dispatch ()
  "Every daemon-wide report dispatches through
`zettel-workspace-serial-send-to-newest'.
A reporter that read the newest link itself would drift from the others."
  (dolist (fn '(zettel-workspace--focus-report zettel-workspace--recency-reach-report))
    (should (string-match-p "zettel-workspace-serial-send-to-newest" (format "%S" (symbol-function fn))))
    (should-not (string-match-p "(zettel-workspace-link-newest)" (format "%S" (symbol-function fn))))))

(ert-deftest zettel-workspace-test-core-serial-sends-when-nothing-is-in-flight ()
  "With nothing in flight the send runs at once."
  (let ((serial (zettel-workspace-serial-create))
        (sent 0))
    (should (eq (zettel-workspace-serial-send serial #'ignore (lambda (_done) (cl-incf sent))) :sent))
    (should (and (= sent 1) (zettel-workspace-serial-in-flight serial)))))

(ert-deftest zettel-workspace-test-core-serial-owes-a-send-made-while-one-is-in-flight ()
  "A send while one is in flight runs nothing and is owed."
  (let ((serial (zettel-workspace-serial-create))
        (sent 0))
    (zettel-workspace-serial-send serial #'ignore (lambda (_done) (cl-incf sent)))
    (should (eq (zettel-workspace-serial-send serial #'ignore (lambda (_done) (cl-incf sent))) :owed))
    (should (and (= sent 1) (zettel-workspace-serial-owed serial)))))

(ert-deftest zettel-workspace-test-core-serial-done-runs-the-owed-report-once ()
  "Ending a call that owed reports runs the report once, and clears the debt."
  (let ((serial (zettel-workspace-serial-create))
        (done nil)
        (reported 0))
    (zettel-workspace-serial-send serial (lambda () (cl-incf reported)) (lambda (d) (setq done d)))
    (zettel-workspace-serial-send serial #'ignore #'ignore)
    (zettel-workspace-serial-send serial #'ignore #'ignore)
    ;; Act
    (funcall done)
    ;; Assert
    (should (equal (list reported (zettel-workspace-serial-in-flight serial) (zettel-workspace-serial-owed serial))
                   '(1 nil nil)))))

(ert-deftest zettel-workspace-test-core-serial-done-without-a-debt-runs-nothing ()
  "Ending a call that owed nothing runs no report."
  (let ((serial (zettel-workspace-serial-create))
        (done nil)
        (reported 0))
    (zettel-workspace-serial-send serial (lambda () (cl-incf reported)) (lambda (d) (setq done d)))
    (funcall done)
    (should (and (= reported 0) (not (zettel-workspace-serial-in-flight serial))))))

(ert-deftest zettel-workspace-test-core-serial-done-reruns-the-report-it-was-handed ()
  "The report run after the call is the one the owed send was made with."
  (let ((serial (zettel-workspace-serial-create))
        (done nil)
        (reported nil))
    (zettel-workspace-serial-send serial (lambda () (push 'first reported)) (lambda (d) (setq done d)))
    (zettel-workspace-serial-send serial (lambda () (push 'second reported)) #'ignore)
    (funcall done)
    (should (equal reported '(first)))))

(ert-deftest zettel-workspace-test-core-serial-queue-sends-when-its-line-is-empty ()
  "A send under a key with nothing in flight runs at once."
  (let ((lines (make-hash-table :test 'equal))
        (sent 0))
    (should (eq (zettel-workspace-serial-queue-send lines "a" (lambda (_done) (cl-incf sent))) :sent))
    (should (= sent 1))))

(ert-deftest zettel-workspace-test-core-serial-queue-holds-a-send-behind-the-one-in-flight ()
  "A send under a key with a send in flight waits, running nothing."
  (let ((lines (make-hash-table :test 'equal))
        (sent nil))
    (zettel-workspace-serial-queue-send lines "a" (lambda (_done) (push 'first sent)))
    (should (eq (zettel-workspace-serial-queue-send lines "a" (lambda (_done) (push 'second sent))) :queued))
    (should (equal sent '(first)))))

(ert-deftest zettel-workspace-test-core-serial-queue-done-runs-every-waiting-send-in-order ()
  "Each send's end runs the next waiting send, oldest first, none coalesced."
  (let ((lines (make-hash-table :test 'equal))
        (dones nil)
        (sent nil))
    (dolist (name '(first second third))
      (zettel-workspace-serial-queue-send lines "a" (lambda (done) (push name sent) (setq dones (append dones (list done))))))
    ;; Act
    (funcall (pop dones))
    (funcall (pop dones))
    ;; Assert
    (should (equal (reverse sent) '(first second third)))))

(ert-deftest zettel-workspace-test-core-serial-queue-last-done-empties-the-line ()
  "Once the last send under a key ends, the key holds no line."
  (let ((lines (make-hash-table :test 'equal))
        (done nil))
    (zettel-workspace-serial-queue-send lines "a" (lambda (d) (setq done d)))
    (funcall done)
    (should (zerop (hash-table-count lines)))))

(ert-deftest zettel-workspace-test-core-serial-queue-keys-never-wait-on-each-other ()
  "A send in flight under one key holds back no send under another."
  (let ((lines (make-hash-table :test 'equal))
        (sent 0))
    (zettel-workspace-serial-queue-send lines "a" #'ignore)
    (should (eq (zettel-workspace-serial-queue-send lines "b" (lambda (_done) (cl-incf sent))) :sent))
    (should (= sent 1))))

(ert-deftest zettel-workspace-test-core-serial-queue-a-synchronous-done-runs-the-next ()
  "A send that ends before it returns (a call skipped at once) still runs the next."
  (let ((lines (make-hash-table :test 'equal))
        (dones nil)
        (sent nil))
    (zettel-workspace-serial-queue-send lines "a" (lambda (done) (push 'first sent) (push done dones)))
    (zettel-workspace-serial-queue-send lines "a" (lambda (done) (push 'second sent) (funcall done)))
    (zettel-workspace-serial-queue-send lines "a" (lambda (_done) (push 'third sent)))
    ;; Act
    (funcall (pop dones))
    ;; Assert
    (should (equal (reverse sent) '(first second third)))))

(ert-deftest zettel-workspace-test-core-every-event-report-goes-through-the-queue ()
  "The page reports run through `zettel-workspace-serial-queue-send'.
A reporter that kept its own line would drift from the queue's order."
  (should (string-match-p "zettel-workspace-serial-queue-send"
                          (format "%S" (symbol-function 'zettel-workspace-page-report--send)))))

;;;; ---- Tests: completion reads that tune ivy ----

(defvar zettel-workspace-test-core--ivy-alist nil
  "Stands in for one of ivy's per-caller alists, which batch tests never load.")

(ert-deftest zettel-workspace-test-core-completing-read-under-ivy-heads-the-alist ()
  "Under ivy the entry is the alist's `t' entry, ahead of ivy's, for the read."
  ;; Arrange
  (let ((zettel-workspace-test-core--ivy-alist '((t . ivy-own)))
        (seen nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest args)
                 (setq seen (cons args zettel-workspace-test-core--ivy-alist))
                 "one")))
      ;; Act
      (should (equal (zettel-workspace--completing-read-under-ivy
                      'zettel-workspace-test-core--ivy-alist 'mine "p: " 'table)
                     "one"))
      ;; Assert
      (should (equal (car seen) '("p: " table nil t)))
      (should (equal (cdr seen) '((t . mine) (t . ivy-own)))))))

(ert-deftest zettel-workspace-test-core-completing-read-under-ivy-restores-the-alist ()
  "The entry is gone once the read returns."
  ;; Arrange
  (let ((zettel-workspace-test-core--ivy-alist '((t . ivy-own))))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "one")))
      ;; Act
      (zettel-workspace--completing-read-under-ivy 'zettel-workspace-test-core--ivy-alist 'mine "p: " 'table))
    ;; Assert
    (should (equal zettel-workspace-test-core--ivy-alist '((t . ivy-own))))))

(ert-deftest zettel-workspace-test-core-completing-read-under-ivy-without-ivy ()
  "An alist ivy has not defined is a plain read that leaves it unbound."
  ;; Arrange
  (let ((alist (make-symbol "ivy-undefined-alist"))
        (args nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest a) (setq args a) "one")))
      ;; Act
      (should (equal (zettel-workspace--completing-read-under-ivy alist 'mine "p: " 'table) "one"))
      ;; Assert
      (should (equal args '("p: " table nil t)))
      (should-not (boundp alist)))))

;;;; ---- Tests: warn and error records live in their own file ----

(defvar zettel-workspace-test--warnings-sink-fixture-path
  (expand-file-name "../proto/vocab/log-warnings-sink.json"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The warnings-sink fixture, resolved at load beside this file.")

(defun zettel-workspace-test--read-warnings-sink-fixture ()
  "Return the warnings-sink fixture as a plist."
  (with-temp-buffer
    (insert-file-contents zettel-workspace-test--warnings-sink-fixture-path)
    (json-parse-buffer :object-type 'plist :array-type 'list :null-object nil)))

(ert-deftest zettel-workspace-test-log-warnings-level-routes-every-fixture-level ()
  "Each level of proto/vocab/log-warnings-sink.json is routed as Go and TypeScript
route it."
  ;; Arrange
  (let ((fixture (zettel-workspace-test--read-warnings-sink-fixture)))
    ;; Act / Assert
    (dolist (level (plist-get fixture :warnings_levels))
      (should (zettel-workspace--log-warnings-level-p level)))
    (dolist (level (plist-get fixture :log_levels))
      (should-not (zettel-workspace--log-warnings-level-p level)))))

(ert-deftest zettel-workspace-test-log-warnings-level-refuses-an-unknown-level ()
  "An unknown level is a call-site bug, never a guess."
  ;; Arrange / Act / Assert
  (should-error (zettel-workspace--log-warnings-level-p "fatal")))

(ert-deftest zettel-workspace-test-log-warnings-path-names-every-fixture-path ()
  "Each path of proto/vocab/log-warnings-sink.json names its warnings file."
  (dolist (case (plist-get (zettel-workspace-test--read-warnings-sink-fixture) :paths))
    ;; Arrange / Act / Assert
    (should (equal (zettel-workspace--log-warnings-path (plist-get case :path))
                   (plist-get case :warnings)))))

(ert-deftest zettel-workspace-test-do-log-to-file-writes-a-warning-only-to-the-warnings-file ()
  "A warn or error record goes to the central sink's warnings file alone."
  ;; Arrange
  (zettel-workspace-test--with-temp-logfile path
    ;; Act
    (zettel-workspace--do-log-to-file "an info record" "info")
    (zettel-workspace--do-log-to-file "a warning" "warn")
    (zettel-workspace--do-log-to-file "an error" "error")
    ;; Assert
    (should (equal (zettel-workspace-test--read-file path) "an info record\n"))
    (should (equal (zettel-workspace-test--read-file (zettel-workspace--log-warnings-path path))
                   "a warning\nan error\n"))))

(ert-deftest zettel-workspace-test-emacs-log-file-re-matches-the-central-warnings-file ()
  "The retention sweep ages the central sink's warnings file as its own."
  ;; Arrange
  (let ((zettel-workspace-log-file-name "/state/logs/emacs.central.log"))
    ;; Act
    (let ((re (zettel-workspace--emacs-log-file-re)))
      ;; Assert
      (should (string-match-p re "emacs.central.warn.log"))
      (should (string-match-p re "emacs.central.warn.log.2"))
      (should (string-match-p re "zettel-0123456789abcdef-emacs-Ab12Cd.warn.log"))
      (should-not (string-match-p re "zettel-0123456789abcdef-daemon-1.warn.log")))))

(ert-deftest zettel-workspace-test-log-workspace-warning-lands-in-the-linked-warnings-file ()
  "A workspace's warning goes to its target's warnings file, which `emacs.warn.log'
names."
  (zettel-workspace-test--with-clean-state
    (let* ((project (make-temp-file "zettel-workspace-workspace-warn-" t))
           (ws "warn-ws")
           (zettel-workspace-log-to-file nil)
           (zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)))
      (unwind-protect
          (progn
            ;; Arrange
            (zettel-workspace--ws-put ws :project-dir project)
            (zettel-workspace--ws-put ws :ref (list :id "0123456789abcdef" :dir project))
            ;; Act
            (let ((zettel-workspace-log-to-file t))
              (cl-letf (((symbol-function 'message) #'ignore))
                (zettel-workspace--log ws "an ordinary record")
                (zettel-workspace--warn ws "elisp.test.warning: a warning")))
            ;; Assert
            (let* ((target (plist-get (zettel-workspace--workspace-log-target-entry ws) :target))
                   (warnings (zettel-workspace--log-warnings-path target)))
              (should (equal (file-symlink-p (expand-file-name ".claude/emacs/emacs.warn.log" project))
                             warnings))
              (should (string-match-p "a warning" (zettel-workspace-test--read-file warnings)))
              (should-not (string-match-p "a warning" (zettel-workspace-test--read-file target)))
              (should (string-match-p "an ordinary record" (zettel-workspace-test--read-file target)))))
        (delete-directory project t)))))

(defun zettel-workspace-test-core--flush-sink-opened (routable)
  "Flush one pending sink-open record whose workspace is ROUTABLE or not.
Answer every (LEVEL SCOPE FORMAT) the flush logged."
  (let ((zettel-workspace--pending-sink-opened
         (list (list :ws "ws-a" :target "/logs/a.log" :origin 'minted
                     :id-scheme "daemon_minted_workspace_id")))
        (logged nil))
    (cl-letf (((symbol-function 'zettel-workspace--ws-log-routable-p) (lambda (_ws) routable))
              ((symbol-function 'zettel-workspace--emit-info)
               (lambda (scope site &rest _)
                 (push (list 'info scope (zettel-workspace-log-site-template site)) logged)))
              ((symbol-function 'zettel-workspace--emit-warn)
               (lambda (scope site &rest _)
                 (push (list 'warn scope (zettel-workspace-log-site-template site)) logged))))
      (zettel-workspace--flush-sink-opened-records))
    (nreverse logged)))

(ert-deftest zettel-workspace-test-sink-opened-is-recorded-in-its-workspace ()
  "A sink open whose workspace is still routable is recorded in that workspace."
  (let ((logged (zettel-workspace-test-core--flush-sink-opened t)))
    (should (equal (mapcar (lambda (l) (list (nth 0 l) (nth 1 l))) logged)
                   '((info "ws-a"))))))

(ert-deftest zettel-workspace-test-sink-opened-after-its-workspace-ended-is-central-info ()
  "A sink open whose workspace ended before the record is central and INFO, never
WARN."
  (let ((logged (zettel-workspace-test-core--flush-sink-opened nil)))
    (should (equal (length logged) 1))
    (should (eq (nth 0 (car logged)) 'info))
    (should (eq (car (nth 1 (car logged))) :zettel-workspace-central))
    (should (string-prefix-p "elisp.core.sink-opened-after-workspace-ended:" (nth 2 (car logged))))))

;;;; ---- A name's glyph ----

(ert-deftest zettel-workspace-test-core-name-glyph-height-is-the-ratio-of-the-fonts ()
  "The height is the text font's line height over the emoji font's."
  (cl-letf (((symbol-function 'internal-char-font)
             (lambda (_pos ch) (list (if (eq ch ?a) 'text 'emoji))))
            ((symbol-function 'fontp) (lambda (_f &optional _k) t))
            ((symbol-function 'query-font)
             (lambda (f) (if (eq f 'text) [n f 13 13 12 3 0 0 nil] [n f 13 13 16 5 0 0 nil]))))
    (should (equal (zettel-workspace-name-glyph-height "👍") (/ 15.0 21)))))

(ert-deftest zettel-workspace-test-core-name-glyph-height-is-nil-without-fonts ()
  "A frame that draws no fonts (batch, a terminal) answers nil."
  (cl-letf (((symbol-function 'internal-char-font) (lambda (_pos _ch) nil)))
    (should-not (zettel-workspace-name-glyph-height "👍"))))

;;;; ---- Recording a timer callback's error ----

(ert-deftest zettel-workspace-test-core-call-recording-error-answers-the-value ()
  "A body that returns answers its value and records nothing."
  (let ((errors nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into errors)))
      ;; Act / Assert
      (should (eq (zettel-workspace--call-recording-error "ws1" "elisp.test.op" (lambda () 'done))
                  'done))
      (should-not errors))))

(ert-deftest zettel-workspace-test-core-call-recording-error-re-signals ()
  "A body's error is signalled again unchanged."
  (cl-letf (((symbol-function 'zettel-workspace--emit-error) #'ignore))
    ;; Act / Assert
    (should (equal (should-error (zettel-workspace--call-recording-error
                                  "ws1" "elisp.test.op"
                                  (lambda () (error "Attempt to delete main window"))))
                   '(error "Attempt to delete main window")))))

(ert-deftest zettel-workspace-test-core-call-recording-error-records-the-cause ()
  "A body's error is recorded at ERROR with its operation, workspace and cause."
  (let ((errors nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into errors)))
      ;; Act
      (ignore-errors
        (zettel-workspace--call-recording-error "ws1" "elisp.test.op"
                                          (lambda () (error "Boom"))))
      ;; Assert
      (should (equal errors '("elisp.test.op-failed ws=ws1 cause=(error \"Boom\")"))))))


;;;; ---- Killing a buffer without a query ----

(ert-deftest zettel-workspace-test-core-kill-buffer-unasked-runs-no-query-from-a-caller-with-its-own-list ()
  "A caller buffer with a local query list kills a target whose local list ends in
t without any query running."
  (let* ((queried nil)
         (global-query (lambda () (setq queried t) nil))
         (target (generate-new-buffer " *kill-unasked-target*"))
         (caller (generate-new-buffer " *kill-unasked-caller*")))
    (unwind-protect
        (progn
          ;; Arrange
          (add-hook 'kill-buffer-query-functions global-query)
          (with-current-buffer target
            (add-hook 'kill-buffer-query-functions (lambda () t) nil t))
          (with-current-buffer caller
            (add-hook 'kill-buffer-query-functions (lambda () t) nil t)
            ;; Act
            (should (zettel-workspace--kill-buffer-unasked target)))
          ;; Assert
          (should-not (buffer-live-p target))
          (should-not queried))
      (remove-hook 'kill-buffer-query-functions global-query)
      (when (buffer-live-p target) (let ((kill-buffer-query-functions nil)) (kill-buffer target)))
      (kill-buffer caller))))

(ert-deftest zettel-workspace-test-core-kill-buffer-unasked-answers-a-dead-buffer-dead ()
  "A buffer already dead is answered dead, with nothing killed."
  (let ((buf (generate-new-buffer " *kill-unasked-dead*")))
    ;; Arrange
    (kill-buffer buf)
    ;; Act / Assert
    (should (zettel-workspace--kill-buffer-unasked buf))))

(ert-deftest zettel-workspace-test-core-kill-buffer-unasked-answers-a-surviving-buffer-alive ()
  "A buffer a `kill-buffer-hook' keeps alive is answered nil, so the caller can
record it."
  (let ((buf (generate-new-buffer " *kill-unasked-survivor*")))
    (unwind-protect
        (progn
          ;; Arrange
          (with-current-buffer buf
            (add-hook 'kill-buffer-hook (lambda () (error "Kept")) nil t))
          ;; Act / Assert
          (should-error (zettel-workspace--kill-buffer-unasked buf))
          (should (buffer-live-p buf)))
      (with-current-buffer buf (setq-local kill-buffer-hook nil))
      (kill-buffer buf))))
