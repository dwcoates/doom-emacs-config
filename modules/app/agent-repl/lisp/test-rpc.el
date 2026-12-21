;;; test-rpc.el --- ERT tests for agent-repl rpc.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   AGENT_REPL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-rpc.el -f ert-run-tests-batch-and-exit
;;
;; rpc.el is a seam and is tested as one: BOTH of its neighbours are stubbed.
;; The transport (`agent-repl-connect-unary' / `-unary-sync' / `-stream') is
;; replaced so nothing is spawned — connect.el's own suite owns that
;; behavior — and the codec (`agent-repl-wire-encode-*' /
;; `agent-repl-wire-decode-*') is replaced because it is written
;; concurrently in another worktree.  What is asserted here is exactly what
;; rpc.el owns: that each rpc names the right method, pairs the right
;; encoder with the right decoder, hands the decoded answer to the right
;; callback, and keeps a stream alive across an undecodable push.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;; wire-common.el owns this error; it is being written concurrently, so
;; define it here when it has not landed yet.  The tests below need a
;; codec-shaped failure to raise, and the codec's failure IS this symbol.
(unless (get 'agent-repl-wire-error 'error-conditions)
  (define-error 'agent-repl-wire-error "agent-repl wire codec failure"))

;;;; ---- Harness ----

(defvar agent-repl-test-rpc--logs nil
  "List of `(LEVEL . TEXT)' entries, newest first, captured from the ladder.")

(defun agent-repl-test-rpc--record-log (level site values)
  "Push a `(LEVEL . TEXT)' entry rendered from SITE and VALUES onto the log capture."
  (push (cons level (agent-repl-log-site-render site values))
        agent-repl-test-rpc--logs))

(defun agent-repl-test-rpc--logs-matching (level regexp)
  "Return every captured LEVEL entry whose text matches REGEXP."
  (seq-filter (lambda (entry)
                (and (eq (car entry) level)
                     (string-match-p regexp (cdr entry))))
              agent-repl-test-rpc--logs))

(defmacro agent-repl-test-rpc--with-logs (&rest body)
  "Run BODY with the logging ladder captured instead of exercised.
`agent-repl--error' is stubbed because it signals in production, which
would abort the very branch a test is asserting."
  (declare (indent 0))
  `(let ((agent-repl-test-rpc--logs nil))
     (cl-letf (((symbol-function 'agent-repl--emit-log)
                (lambda (_ws fmt &rest args) (agent-repl-test-rpc--record-log 'debug fmt args)))
               ((symbol-function 'agent-repl--emit-info)
                (lambda (_ws fmt &rest args) (agent-repl-test-rpc--record-log 'info fmt args)))
               ((symbol-function 'agent-repl--emit-warn)
                (lambda (_ws fmt &rest args) (agent-repl-test-rpc--record-log 'warn fmt args)))
               ((symbol-function 'agent-repl--emit-error)
                (lambda (_ws fmt &rest args) (agent-repl-test-rpc--record-log 'error fmt args))))
       ,@body)))

(defconst agent-repl-test-rpc--verbs
  '(("RegisterWorkspace" agent-repl-rpc-register-workspace
     agent-repl-wire-encode-register-workspace-request
     agent-repl-wire-decode-register-workspace-response)
    ("RegisterWorkspaces" agent-repl-rpc-register-workspaces
     agent-repl-wire-encode-register-workspaces-request
     agent-repl-wire-decode-register-workspaces-response)
    ("SelectWorkspace" agent-repl-rpc-select-workspace
     agent-repl-wire-encode-select-workspace-request
     agent-repl-wire-decode-select-workspace-response)
    ("ReportUserInteraction" agent-repl-rpc-report-user-interaction
     agent-repl-wire-encode-report-user-interaction-request
     agent-repl-wire-decode-report-user-interaction-response)
    ("AdoptHostWorkspace" agent-repl-rpc-adopt-host-workspace
     agent-repl-wire-encode-adopt-host-workspace-request
     agent-repl-wire-decode-adopt-host-workspace-response)
    ("CreateWorkspace" agent-repl-rpc-create-workspace
     agent-repl-wire-encode-create-workspace-request
     agent-repl-wire-decode-create-workspace-response)
    ("RegisterRepository" agent-repl-rpc-register-repository
     agent-repl-wire-encode-register-repository-request
     agent-repl-wire-decode-register-repository-response)
    ("ForgetRepository" agent-repl-rpc-forget-repository
     agent-repl-wire-encode-forget-repository-request
     agent-repl-wire-decode-forget-repository-response)
    ("OpenWorkspace" agent-repl-rpc-open-workspace
     agent-repl-wire-encode-open-workspace-request
     agent-repl-wire-decode-open-workspace-response)
    ("KillWorkspace" agent-repl-rpc-kill-workspace
     agent-repl-wire-encode-kill-workspace-request
     agent-repl-wire-decode-kill-workspace-response)
    ("FinishWorkspace" agent-repl-rpc-finish-workspace
     agent-repl-wire-encode-finish-workspace-request
     agent-repl-wire-decode-finish-workspace-response)
    ("RestartWorkspace" agent-repl-rpc-restart-workspace
     agent-repl-wire-encode-restart-workspace-request
     agent-repl-wire-decode-restart-workspace-response)
    ("Interrupt" agent-repl-rpc-interrupt
     agent-repl-wire-encode-interrupt-request
     agent-repl-wire-decode-interrupt-response)
    ("SetWorkspacePriority" agent-repl-rpc-set-workspace-priority
     agent-repl-wire-encode-set-workspace-priority-request
     agent-repl-wire-decode-set-workspace-priority-response)
    ("ValidateWorkspaceName" agent-repl-rpc-validate-workspace-name
     agent-repl-wire-encode-validate-workspace-name-request
     agent-repl-wire-decode-validate-workspace-name-response)
    ("ListCreationModels" agent-repl-rpc-list-creation-models
     agent-repl-wire-encode-list-creation-models-request
     agent-repl-wire-decode-list-creation-models-response)
    ("ListMergedWorkspaces" agent-repl-rpc-list-merged-workspaces
     agent-repl-wire-encode-list-merged-workspaces-request
     agent-repl-wire-decode-list-merged-workspaces-response)
    ("SetWorkspaceBacklogged" agent-repl-rpc-set-workspace-backlogged
     agent-repl-wire-encode-set-workspace-backlogged-request
     agent-repl-wire-decode-set-workspace-backlogged-response)
    ("UpdateRemoteControlMode" agent-repl-rpc-update-remote-control-mode
     agent-repl-wire-encode-update-remote-control-mode-request
     agent-repl-wire-decode-update-remote-control-mode-response)
    ("SwapWorkspaces" agent-repl-rpc-swap-workspaces
     agent-repl-wire-encode-swap-workspaces-request
     agent-repl-wire-decode-swap-workspaces-response)
    ("MoveWorkspace" agent-repl-rpc-move-workspace
     agent-repl-wire-encode-move-workspace-request
     agent-repl-wire-decode-move-workspace-response)
    ("ReportLatencies" agent-repl-rpc-report-latencies
     agent-repl-wire-encode-report-latencies-request
     agent-repl-wire-decode-report-latencies-response)
    ("ReportVendorSpend" agent-repl-rpc-report-vendor-spend
     agent-repl-wire-encode-report-vendor-spend-request
     agent-repl-wire-decode-report-vendor-spend-response)
    ("SubmitPrompt" agent-repl-rpc-submit-prompt
     agent-repl-wire-encode-submit-prompt-request
     agent-repl-wire-decode-submit-prompt-response)
    ("EditHeldPrompt" agent-repl-rpc-edit-held-prompt
     agent-repl-wire-encode-edit-held-prompt-request
     agent-repl-wire-decode-edit-held-prompt-response)
    ("SelectFeedRow" agent-repl-rpc-select-feed-row
     agent-repl-wire-encode-select-feed-row-request
     agent-repl-wire-decode-select-feed-row-response)
    ("UpdateQuestionDraft" agent-repl-rpc-update-question-draft
     agent-repl-wire-encode-update-question-draft-request
     agent-repl-wire-decode-update-question-draft-response)
    ("AnswerPermission" agent-repl-rpc-answer-permission
     agent-repl-wire-encode-answer-permission-request
     agent-repl-wire-decode-answer-permission-response)
    ("PlanRollback" agent-repl-rpc-plan-rollback
     agent-repl-wire-encode-plan-rollback-request
     agent-repl-wire-decode-plan-rollback-response)
    ("ListRollbackPrompts" agent-repl-rpc-list-rollback-prompts
     agent-repl-wire-encode-list-rollback-prompts-request
     agent-repl-wire-decode-list-rollback-prompts-response)
    ("RollBack" agent-repl-rpc-roll-back
     agent-repl-wire-encode-roll-back-request
     agent-repl-wire-decode-roll-back-response)
    ("AdjustFeedTextScale" agent-repl-rpc-adjust-feed-text-scale
     agent-repl-wire-encode-adjust-feed-text-scale-request
     agent-repl-wire-decode-adjust-feed-text-scale-response)
    ("Deploy" agent-repl-rpc-deploy
     agent-repl-wire-encode-deploy-request
     agent-repl-wire-decode-deploy-response)
    ("UpdateShutdownSchedule" agent-repl-rpc-update-shutdown-schedule
     agent-repl-wire-encode-update-shutdown-schedule-request
     agent-repl-wire-decode-update-shutdown-schedule-response)
    ("UpdateMergeQueue" agent-repl-rpc-update-merge-queue
     agent-repl-wire-encode-update-merge-queue-request
     agent-repl-wire-decode-update-merge-queue-response)
    ("DaemonHealth" agent-repl-rpc-daemon-health
     agent-repl-wire-encode-daemon-health-request
     agent-repl-wire-decode-daemon-health-response)
    ("SessionHealth" agent-repl-rpc-session-health
     agent-repl-wire-encode-session-health-request
     agent-repl-wire-decode-session-health-response)
    ("ListSlashCommands" agent-repl-rpc-list-slash-commands
     agent-repl-wire-encode-list-slash-commands-request
     agent-repl-wire-decode-list-slash-commands-response)
    ("ListSlackChannels" agent-repl-rpc-list-slack-channels
     agent-repl-wire-encode-list-slack-channels-request
     agent-repl-wire-decode-list-slack-channels-response)
    ("ReportComposerSelection" agent-repl-rpc-report-composer-selection
     agent-repl-wire-encode-report-composer-selection-request
     agent-repl-wire-decode-report-composer-selection-response))
  "Table of `(METHOD ASYNC-FN ENCODER DECODER)' for every unary rpc Emacs calls.
This IS the surface `rpc.el' owes the rest of the elisp side; a verb
missing here or there is a broken seam.")

(defconst agent-repl-test-rpc--streams
  '(("WatchHostWorkspace" agent-repl-rpc-watch-host-workspace
     agent-repl-wire-encode-watch-host-workspace-request
     agent-repl-wire-decode-watch-host-workspace-response)
    ("WatchDaemon" agent-repl-rpc-watch-daemon
     agent-repl-wire-encode-watch-daemon-request
     agent-repl-wire-decode-watch-daemon-response)
    ("WatchWorkspaceRoster" agent-repl-rpc-watch-workspace-roster
     agent-repl-wire-encode-watch-workspace-roster-request
     agent-repl-wire-decode-watch-workspace-roster-response))
  "Table of `(METHOD FN ENCODER DECODER)' for every server-streaming rpc.")

(defun agent-repl-test-rpc--sync-name (fn)
  "Return the `-sync' variant symbol of async rpc function FN."
  (intern (concat (symbol-name fn) "-sync")))

;;;; ---- Tests: the surface ----

(ert-deftest agent-repl-test-rpc-defines-every-unary-verb ()
  "Every unary rpc Emacs calls has its async function."
  ;; Arrange
  (let ((missing nil))
    ;; Act
    (dolist (row agent-repl-test-rpc--verbs)
      (unless (fboundp (nth 1 row)) (push (nth 1 row) missing)))
    ;; Assert
    (should (null missing))))

(ert-deftest agent-repl-test-rpc-defines-every-sync-variant ()
  "Every unary rpc also has the blocking variant tests and the doctor use."
  ;; Arrange
  (let ((missing nil))
    ;; Act
    (dolist (row agent-repl-test-rpc--verbs)
      (let ((sync (agent-repl-test-rpc--sync-name (nth 1 row))))
        (unless (fboundp sync) (push sync missing))))
    ;; Assert
    (should (null missing))))

(ert-deftest agent-repl-test-rpc-defines-every-stream ()
  "Every server-streaming rpc Emacs subscribes to has its function."
  ;; Arrange
  (let ((missing nil))
    ;; Act
    (dolist (row agent-repl-test-rpc--streams)
      (unless (fboundp (nth 1 row)) (push (nth 1 row) missing)))
    ;; Assert
    (should (null missing))))

(ert-deftest agent-repl-test-rpc-serialize-records-one-encode ()
  "Serializing a request is one top-level encode, recorded once."
  ;; Arrange
  (let (formats)
    (cl-letf (((symbol-function 'agent-repl--emit-log)
               (lambda (_ws fmt &rest _args) (push (agent-repl-log-site-template fmt) formats))))
      ;; Act
      (agent-repl-rpc--serialize #'agent-repl-wire-encode-turn-id '(:value "t")))
    ;; Assert
    (should (equal formats
                   '("elisp.wire.encoded message={message} messages={messages} codec={codec}")))))

(ert-deftest agent-repl-test-rpc-stream-push-records-one-decode ()
  "A decoded stream push is one top-level decode, recorded once."
  ;; Arrange
  (let (formats on-message)
    (cl-letf (((symbol-function 'agent-repl--capture-log-scope)
               (lambda (_scope) "stream-ws"))
              ((symbol-function 'agent-repl--emit-info) #'ignore)
              ((symbol-function 'agent-repl--emit-log)
               (lambda (_ws fmt &rest _args) (push (agent-repl-log-site-template fmt) formats)))
              ((symbol-function 'agent-repl-connect-stream)
               (lambda (_conn _method _json on-push &rest _)
                 (setq on-message on-push))))
      (agent-repl-rpc--stream 'conn "M" #'identity #'agent-repl-wire-decode-turn-id
                              nil #'ignore nil)
      (setq formats nil)
      ;; Act
      (funcall on-message '((value . "t"))))
    ;; Assert
    (should (equal formats
                   '("elisp.wire.decoded message={message} messages={messages} codec={codec}")))))

;;;; ---- Tests: method naming and codec pairing ----

(ert-deftest agent-repl-test-rpc-unary-callback-keeps-the-captured-log-workspace ()
  "A delayed unary answer logs against the scope captured at request send."
  ;; Arrange
  (let (transport-response logged-workspaces)
    (cl-letf (((symbol-function 'agent-repl--capture-log-scope)
               (lambda (_scope) "request-ws"))
              ;; Only the exchange's own records: the codec's one
              ;; `elisp.wire.*' record per top-level call is the codec's.
              ((symbol-function 'agent-repl--emit-log)
               (lambda (ws fmt &rest _args)
                 (when (string-prefix-p "elisp.rpc." (agent-repl-log-site-template fmt))
                   (push ws logged-workspaces))))
              ((symbol-function 'agent-repl-connect-unary)
               (lambda (_conn _method _json &rest keys)
                 (setq transport-response (plist-get keys :on-response))))
              ((symbol-function 'agent-repl-wire-encode-register-workspace-request)
               (lambda (_request) '((dir . "/workspace"))))
              ((symbol-function 'agent-repl-wire-decode-register-workspace-response)
               (lambda (_response) '(:arm :success :value nil))))
      ;; Act
      (agent-repl-rpc-register-workspace 'conn '(:dir "/workspace"))
      (funcall transport-response '((success . nil)))
      ;; Assert
      (should (equal logged-workspaces '("request-ws" "request-ws"))))))

(ert-deftest agent-repl-test-rpc-each-verb-sends-its-own-method-name ()
  "Each unary function targets the rpc it is named for, and no other."
  ;; Arrange
  (let ((observed nil))
    (agent-repl-test-rpc--with-logs
      (dolist (row agent-repl-test-rpc--verbs)
        (cl-destructuring-bind (method fn encoder decoder) row
          (cl-letf (((symbol-function 'agent-repl-connect-unary)
                     (lambda (_conn sent-method _json &rest _keys)
                       (push (cons method sent-method) observed)))
                    ((symbol-function encoder) (lambda (_request) nil))
                    ((symbol-function decoder) (lambda (_alist) nil)))
            ;; Act
            (funcall fn nil nil)))))
    ;; Assert
    (should (cl-every (lambda (pair) (equal (car pair) (cdr pair))) observed))
    (should (= (length observed) (length agent-repl-test-rpc--verbs)))))

(ert-deftest agent-repl-test-rpc-each-verb-uses-its-own-encoder ()
  "Each unary function serializes through the codec function for ITS request."
  ;; Arrange
  (let ((bodies nil))
    (agent-repl-test-rpc--with-logs
      (dolist (row agent-repl-test-rpc--verbs)
        (cl-destructuring-bind (method fn encoder decoder) row
          (cl-letf (((symbol-function 'agent-repl-connect-unary)
                     (lambda (_conn _method json &rest _keys) (push json bodies)))
                    ((symbol-function encoder)
                     (lambda (_request) (list (cons 'encodedBy method))))
                    ((symbol-function decoder) (lambda (_alist) nil)))
            ;; Act
            (funcall fn nil nil)))))
    ;; Assert
    (should (equal (nreverse bodies)
                   (mapcar (lambda (row) (format "{\"encodedBy\":\"%s\"}" (car row)))
                           agent-repl-test-rpc--verbs)))))

(ert-deftest agent-repl-test-rpc-each-verb-uses-its-own-decoder ()
  "Each unary function decodes the answer through the codec function for ITS response."
  ;; Arrange
  (let ((decoded nil))
    (agent-repl-test-rpc--with-logs
      (dolist (row agent-repl-test-rpc--verbs)
        (cl-destructuring-bind (method fn encoder decoder) row
          (cl-letf (((symbol-function 'agent-repl-connect-unary)
                     (lambda (_conn _method _json &rest keys)
                       (funcall (plist-get keys :on-response) '((success . nil)))))
                    ((symbol-function encoder) (lambda (_request) nil))
                    ((symbol-function decoder)
                     (lambda (_alist) (list :arm :success :value method))))
            ;; Act
            (funcall fn nil nil
                     :on-response (lambda (plist) (push (plist-get plist :value) decoded)))))))
    ;; Assert
    (should (equal (nreverse decoded) (mapcar #'car agent-repl-test-rpc--verbs)))))

(ert-deftest agent-repl-test-rpc-each-stream-sends-its-own-method-name ()
  "Each stream function subscribes to the rpc it is named for."
  ;; Arrange
  (let ((observed nil))
    (agent-repl-test-rpc--with-logs
      (dolist (row agent-repl-test-rpc--streams)
        (cl-destructuring-bind (method fn encoder decoder) row
          (cl-letf (((symbol-function 'agent-repl-connect-stream)
                     (lambda (_conn sent-method _json _on-push _on-close &optional _on-open)
                       (push (cons method sent-method) observed)))
                    ((symbol-function encoder) (lambda (_request) nil))
                    ((symbol-function decoder) (lambda (_alist) nil)))
            ;; Act
            (if (eq fn 'agent-repl-rpc-watch-host-workspace)
                (funcall fn nil '(:id "w1" :dir "/w") #'ignore #'ignore)
              (funcall fn nil #'ignore #'ignore))))))
    ;; Assert
    (should (cl-every (lambda (pair) (equal (car pair) (cdr pair))) observed))
    (should (= (length observed) (length agent-repl-test-rpc--streams)))))

;;;; ---- Tests: unary answer routing ----

(ert-deftest agent-repl-test-rpc-hands-the-decoded-response-to-on-response ()
  "A decoded success arm reaches ON-RESPONSE verbatim."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((answer nil))
      (cl-letf (((symbol-function 'agent-repl-connect-unary)
                 (lambda (_conn _method _json &rest keys)
                   (funcall (plist-get keys :on-response) '((success . ((workspace . nil)))))))
                ((symbol-function 'agent-repl-wire-encode-register-workspace-request)
                 (lambda (_r) nil))
                ((symbol-function 'agent-repl-wire-decode-register-workspace-response)
                 (lambda (_a) '(:arm :success :value (:workspace (:id "w1" :dir "/w"))))))
        ;; Act
        (agent-repl-rpc-register-workspace nil '(:dir "/w")
                                           :on-response (lambda (p) (setq answer p))))
      ;; Assert
      (should (equal answer '(:arm :success :value (:workspace (:id "w1" :dir "/w"))))))))

(ert-deftest agent-repl-test-rpc-hands-a-daemon-error-arm-to-on-response ()
  "A daemon-authored error ARM is an ANSWER, and never reaches ON-FAILURE."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((response nil)
          (failure nil))
      (cl-letf (((symbol-function 'agent-repl-connect-unary)
                 (lambda (_conn _method _json &rest keys)
                   (funcall (plist-get keys :on-response) '((error . nil)))))
                ((symbol-function 'agent-repl-wire-encode-finish-workspace-request)
                 (lambda (_r) nil))
                ((symbol-function 'agent-repl-wire-decode-finish-workspace-response)
                 (lambda (_a) '(:arm :error :value (:arm :blocked :value nil)))))
        ;; Act
        (agent-repl-rpc-finish-workspace nil '(:workspace (:id "w1"))
                                         :on-response (lambda (p) (setq response p))
                                         :on-failure (lambda (d) (setq failure d))))
      ;; Assert
      (should (eq (plist-get response :arm) :error))
      (should (null failure)))))

(ert-deftest agent-repl-test-rpc-hands-a-transport-failure-to-on-failure ()
  "A transport failure reaches ON-FAILURE unchanged and never ON-RESPONSE."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((detail '(:kind :transport :code nil :status nil :message "no daemon"))
          (response nil)
          (failure nil))
      (cl-letf (((symbol-function 'agent-repl-connect-unary)
                 (lambda (_conn _method _json &rest keys)
                   (funcall (plist-get keys :on-failure) detail)))
                ((symbol-function 'agent-repl-wire-encode-daemon-health-request)
                 (lambda (_r) nil))
                ((symbol-function 'agent-repl-wire-decode-daemon-health-response)
                 (lambda (_a) nil)))
        ;; Act
        (agent-repl-rpc-daemon-health nil nil
                                      :on-response (lambda (p) (setq response p))
                                      :on-failure (lambda (d) (setq failure d))))
      ;; Assert
      (should (equal failure detail))
      (should (null response)))))

(ert-deftest agent-repl-test-rpc-logs-a-transport-failure-at-warning ()
  "A transport failure is recorded at WARNING with the method named."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (cl-letf (((symbol-function 'agent-repl-connect-unary)
               (lambda (_conn _method _json &rest keys)
                 (funcall (plist-get keys :on-failure) '(:kind :transport :message "x"))))
              ((symbol-function 'agent-repl-wire-encode-daemon-health-request) (lambda (_r) nil))
              ((symbol-function 'agent-repl-wire-decode-daemon-health-response) (lambda (_a) nil)))
      ;; Act
      (agent-repl-rpc-daemon-health nil nil :on-failure #'ignore))
    ;; Assert
    (should (agent-repl-test-rpc--logs-matching 'warn "elisp\\.rpc\\.transport-failure"))))

(ert-deftest agent-repl-test-rpc-reports-an-undecodable-response-as-a-failure ()
  "A response the codec refuses becomes a failure, so no caller waits forever."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((failure nil)
          (response nil))
      (cl-letf (((symbol-function 'agent-repl-connect-unary)
                 (lambda (_conn _method _json &rest keys)
                   (funcall (plist-get keys :on-response) '((bogus . 1)))))
                ((symbol-function 'agent-repl-wire-encode-daemon-health-request) (lambda (_r) nil))
                ((symbol-function 'agent-repl-wire-decode-daemon-health-response)
                 (lambda (_a) (signal 'agent-repl-wire-error
                                      (list "DaemonHealthResponse" 'bogus 'unknown-field)))))
        ;; Act
        (agent-repl-rpc-daemon-health nil nil
                                      :on-response (lambda (p) (setq response p))
                                      :on-failure (lambda (d) (setq failure d))))
      ;; Assert
      (should (eq (plist-get failure :kind) :malformed))
      (should (null response)))))

(ert-deftest agent-repl-test-rpc-logs-an-undecodable-response-at-error ()
  "The undecodable-response branch reaches the ERROR rung with the raw body."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (cl-letf (((symbol-function 'agent-repl-connect-unary)
               (lambda (_conn _method _json &rest keys)
                 (funcall (plist-get keys :on-response) '((bogus . 1)))))
              ((symbol-function 'agent-repl-wire-encode-daemon-health-request) (lambda (_r) nil))
              ((symbol-function 'agent-repl-wire-decode-daemon-health-response)
               (lambda (_a) (signal 'agent-repl-wire-error (list "R" 'bogus 'unknown-field)))))
      ;; Act
      (agent-repl-rpc-daemon-health nil nil :on-failure #'ignore))
    ;; Assert
    (should (agent-repl-test-rpc--logs-matching 'error "elisp\\.rpc\\.response-invalid"))
    (should (agent-repl-test-rpc--logs-matching 'error "bogus"))))

(ert-deftest agent-repl-test-rpc-a-signalling-on-response-is-no-undecodable-response ()
  "An ON-RESPONSE that signals is not recorded as `response-invalid' and runs no ON-FAILURE."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((failure nil))
      (cl-letf (((symbol-function 'agent-repl-connect-unary)
                 (lambda (_conn _method _json &rest keys)
                   (funcall (plist-get keys :on-response) '((success . nil)))))
                ((symbol-function 'agent-repl-wire-encode-daemon-health-request) (lambda (_r) nil))
                ((symbol-function 'agent-repl-wire-decode-daemon-health-response)
                 (lambda (_a) '(:arm :success :value nil))))
        ;; Act
        (should-error
         (agent-repl-rpc-daemon-health nil nil
                                       :on-response (lambda (_p) (error "no tab"))
                                       :on-failure (lambda (d) (setq failure d)))))
      ;; Assert
      (should (null failure))
      (should-not (agent-repl-test-rpc--logs-matching 'error "elisp\\.rpc\\.response-invalid")))))

;;;; ---- Tests: an undecodable response's body ----

(ert-deftest agent-repl-test-rpc-an-undecodable-response-records-a-bounded-body ()
  "An undecodable roster-sized response is recorded with only its body's head."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((body (list (cons 'roster (make-string 100000 ?x)))))
      (cl-letf (((symbol-function 'agent-repl-connect-unary)
                 (lambda (_conn _method _json &rest keys)
                   (funcall (plist-get keys :on-response) body)))
                ((symbol-function 'agent-repl-wire-encode-daemon-health-request) (lambda (_r) nil))
                ((symbol-function 'agent-repl-wire-decode-daemon-health-response)
                 (lambda (_a) (signal 'agent-repl-wire-error (list "R" 'bogus 'unknown-field)))))
        ;; Act
        (agent-repl-rpc-daemon-health nil nil :on-failure #'ignore))
      ;; Assert
      (let ((entries (agent-repl-test-rpc--logs-matching 'error "elisp\\.rpc\\.response-invalid")))
        (should (= 1 (length entries)))
        (should (string-match-p "more characters not logged" (cdr (car entries))))
        (should (< (length (cdr (car entries))) (+ agent-repl-rpc--logged-body-chars 1000)))))))

;;;; ---- Tests: the sync variants ----

(ert-deftest agent-repl-test-rpc-sync-returns-the-decoded-response ()
  "The blocking variant answers the decoded response plist."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (cl-letf (((symbol-function 'agent-repl-connect-unary-sync)
               (lambda (_conn _method _json &optional _timeout) '((success . nil))))
              ((symbol-function 'agent-repl-wire-encode-daemon-health-request) (lambda (_r) nil))
              ((symbol-function 'agent-repl-wire-decode-daemon-health-response)
               (lambda (_a) '(:arm :success :value (:verdict :healthy)))))
      ;; Act / Assert
      (should (equal (agent-repl-rpc-daemon-health-sync nil nil)
                     '(:arm :success :value (:verdict :healthy)))))))

(ert-deftest agent-repl-test-rpc-sync-propagates-a-transport-signal ()
  "A transport failure surfaces in the synchronous caller's own stack."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (cl-letf (((symbol-function 'agent-repl-connect-unary-sync)
               (lambda (_conn _method _json &optional _timeout)
                 (signal 'agent-repl-connect-error (list '(:kind :transport)))))
              ((symbol-function 'agent-repl-wire-encode-daemon-health-request) (lambda (_r) nil))
              ((symbol-function 'agent-repl-wire-decode-daemon-health-response) (lambda (_a) nil)))
      ;; Act / Assert
      (should-error (agent-repl-rpc-daemon-health-sync nil nil)
                    :type 'agent-repl-connect-error))))

(ert-deftest agent-repl-test-rpc-sync-forwards-the-caller-timeout ()
  "The blocking variant hands its TIMEOUT through to the transport."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((seen :unset))
      (cl-letf (((symbol-function 'agent-repl-connect-unary-sync)
                 (lambda (_conn _method _json &optional timeout)
                   (setq seen timeout)
                   '((success . nil))))
                ((symbol-function 'agent-repl-wire-encode-daemon-health-request) (lambda (_r) nil))
                ((symbol-function 'agent-repl-wire-decode-daemon-health-response) (lambda (_a) nil)))
        ;; Act
        (agent-repl-rpc-daemon-health-sync nil nil 3))
      ;; Assert
      (should (= seen 3)))))

;;;; ---- Tests: streams ----

(ert-deftest agent-repl-test-rpc-watch-host-workspace-echoes-the-ref-verbatim ()
  "The subscription request carries the ref exactly as it was handed over."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((ref '(:id "opaque-id" :dir "/some/where"))
          (encoded nil))
      (cl-letf (((symbol-function 'agent-repl-connect-stream)
                 (lambda (_conn _method _json _on-push _on-close &optional _on-open) nil))
                ((symbol-function 'agent-repl-wire-encode-watch-host-workspace-request)
                 (lambda (request) (setq encoded request) nil))
                ((symbol-function 'agent-repl-wire-decode-watch-host-workspace-response)
                 (lambda (_a) nil))
                ((symbol-function 'agent-repl-editor-instance) (lambda () "emacs-1")))
        ;; Act
        (agent-repl-rpc-watch-host-workspace nil ref #'ignore #'ignore))
      ;; Assert
      (should (equal encoded (list :workspace ref :editor "emacs-1")))
      (should (eq (plist-get encoded :workspace) ref)))))

(ert-deftest agent-repl-test-rpc-roster-stream-sends-an-empty-request ()
  "The roster subscription carries no request fields at all."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((requests nil))
      (cl-letf (((symbol-function 'agent-repl-connect-stream)
                 (lambda (_conn _method _json _on-push _on-close &optional _on-open) nil))
                ((symbol-function 'agent-repl-wire-encode-watch-workspace-roster-request)
                 (lambda (request) (push request requests) nil))
                ((symbol-function 'agent-repl-wire-decode-watch-workspace-roster-response)
                 (lambda (_a) nil)))
        ;; Act
        (agent-repl-rpc-watch-workspace-roster nil #'ignore #'ignore))
      ;; Assert
      (should (equal requests '(nil))))))

(ert-deftest agent-repl-test-rpc-daemon-stream-names-emacs-its-elisp-build-and-focus ()
  "Every WatchDaemon Emacs opens names it as `emacs' with its elisp, focus and pid."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((requests nil))
      (cl-letf (((symbol-function 'agent-repl-connect-stream)
                 (lambda (_conn _method _json _on-push _on-close &optional _on-open) nil))
                ((symbol-function 'agent-repl-elisp-build) (lambda () "b-test"))
                ((symbol-function 'agent-repl-editor-instance) (lambda () "emacs-1"))
                ((symbol-function 'agent-repl--emacs-focused-p) (lambda (&optional _ws) t))
                ((symbol-function 'agent-repl-wire-encode-watch-daemon-request)
                 (lambda (request) (push request requests) nil))
                ((symbol-function 'agent-repl-wire-decode-watch-daemon-response)
                 (lambda (_a) nil)))
        ;; Act
        (agent-repl-rpc-watch-daemon nil #'ignore #'ignore))
      ;; Assert
      (should (equal requests
                     `((:client (:arm :emacs :value (:elisp-build "b-test"
                                                     :focus (:arm :focused)
                                                     :instance "emacs-1"
                                                     :pid ,(emacs-pid))))))))))

(ert-deftest agent-repl-test-rpc-daemon-stream-sends-the-build-and-focus-on-the-wire ()
  "The encoded WatchDaemon body carries `elispBuild' and `focus' under `emacs'."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((sent nil))
      (cl-letf (((symbol-function 'agent-repl-connect-stream)
                 (lambda (_conn _method json _on-push _on-close &optional _on-open)
                   (setq sent json) nil))
                ((symbol-function 'agent-repl--emacs-focused-p) (lambda (&optional _ws) nil))
                ((symbol-function 'agent-repl-editor-instance) (lambda () "emacs-1"))
                ((symbol-function 'agent-repl-elisp-build) (lambda () "b-test")))
        ;; Act
        (agent-repl-rpc-watch-daemon nil #'ignore #'ignore))
      ;; Assert
      (should (equal sent (format "{\"emacs\":{\"elispBuild\":\"b-test\",\"focus\":{\"unfocused\":{}},\"instance\":{\"value\":\"emacs-1\"},\"process\":{\"pid\":%d}}}" (emacs-pid)))))))

(ert-deftest agent-repl-test-rpc-editor-instance-is-stable-within-a-process ()
  "The instance is the same on every call: a reconnect carries it unchanged."
  ;; Act / Assert
  (should (equal (agent-repl-editor-instance) (agent-repl-editor-instance))))

(ert-deftest agent-repl-test-rpc-editor-instance-names-the-process ()
  "The instance names this process, so another Emacs process differs."
  ;; Act / Assert
  (should (string-prefix-p (format "emacs-%d-" (emacs-pid)) (agent-repl-editor-instance))))

(ert-deftest agent-repl-test-rpc-editor-instance-differs-for-a-later-start ()
  "A process that began at another instant is another Emacs."
  ;; Arrange
  (let ((first (agent-repl-editor-instance)))
    ;; Act
    (let ((before-init-time (time-add before-init-time 1)))
      ;; Assert
      (should-not (equal first (agent-repl-editor-instance))))))

(ert-deftest agent-repl-test-rpc-report-editor-focus-sends-the-focus ()
  "ReportEditorFocus is a unary call carrying the focus arm on the wire."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((sent nil))
      (cl-letf (((symbol-function 'agent-repl-connect-unary)
                 (lambda (_conn method json &rest _keys) (setq sent (cons method json)) nil)))
        ;; Act
        (agent-repl-rpc-report-editor-focus nil '(:focus (:arm :focused))))
      ;; Assert
      (should (equal sent '("ReportEditorFocus" . "{\"focus\":{\"focused\":{}}}"))))))

(ert-deftest agent-repl-test-rpc-daemon-stream-without-a-build-never-opens ()
  "An Emacs with no elisp build to report fails loudly and opens nothing."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((opened nil)
          (agent-repl--elisp-module-builds nil))
      (cl-letf (((symbol-function 'agent-repl-connect-stream)
                 (lambda (&rest _args) (setq opened t) nil)))
        ;; Act / Assert
        (should-error (agent-repl-rpc-watch-daemon nil #'ignore #'ignore))
        (should-not opened)))))

(ert-deftest agent-repl-test-rpc-hands-the-decoded-push-to-on-push ()
  "Each push reaches ON-PUSH decoded, never as raw JSON."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((transport-push nil)
          (seen nil))
      (cl-letf (((symbol-function 'agent-repl-connect-stream)
                 (lambda (_conn _method _json on-push _on-close &optional _on-open)
                   (setq transport-push on-push) nil))
                ((symbol-function 'agent-repl-wire-encode-watch-daemon-request) (lambda (_r) nil))
                ((symbol-function 'agent-repl-wire-decode-watch-daemon-response)
                 (lambda (alist) (list :arm :drain-scheduled :value (alist-get 'atMs alist)))))
        (agent-repl-rpc-watch-daemon nil (lambda (p) (push p seen)) #'ignore)
        ;; Act
        (funcall transport-push '((atMs . 17))))
      ;; Assert
      (should (equal seen '((:arm :drain-scheduled :value 17)))))))

(ert-deftest agent-repl-test-rpc-drops-an-undecodable-push ()
  "A push the codec refuses is dropped; the next sound push still arrives."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((transport-push nil)
          (seen nil))
      (cl-letf (((symbol-function 'agent-repl-connect-stream)
                 (lambda (_conn _method _json on-push _on-close &optional _on-open)
                   (setq transport-push on-push) nil))
                ((symbol-function 'agent-repl-wire-encode-watch-daemon-request) (lambda (_r) nil))
                ((symbol-function 'agent-repl-wire-decode-watch-daemon-response)
                 (lambda (alist)
                   (if (alist-get 'bogus alist)
                       (signal 'agent-repl-wire-error
                               (list "WatchDaemonResponse" 'bogus 'unknown-field))
                     (list :arm :drain-cancelled :value nil)))))
        (agent-repl-rpc-watch-daemon nil (lambda (p) (push p seen)) #'ignore)
        ;; Act
        (funcall transport-push '((bogus . 1)))
        (funcall transport-push '((drainCancelled . nil))))
      ;; Assert
      (should (equal seen '((:arm :drain-cancelled :value nil)))))))

(ert-deftest agent-repl-test-rpc-logs-an-undecodable-push-at-error ()
  "A dropped push is recorded at ERROR as `elisp.rpc.push-invalid' with its JSON."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((transport-push nil))
      (cl-letf (((symbol-function 'agent-repl-connect-stream)
                 (lambda (_conn _method _json on-push _on-close &optional _on-open)
                   (setq transport-push on-push) nil))
                ((symbol-function 'agent-repl-wire-encode-watch-daemon-request) (lambda (_r) nil))
                ((symbol-function 'agent-repl-wire-decode-watch-daemon-response)
                 (lambda (_a) (signal 'agent-repl-wire-error (list "R" 'bogus 'unknown-field)))))
        (agent-repl-rpc-watch-daemon nil #'ignore #'ignore)
        ;; Act
        (funcall transport-push '((bogus . 1))))
      ;; Assert
      (should (agent-repl-test-rpc--logs-matching 'error "elisp\\.rpc\\.push-invalid"))
      (should (agent-repl-test-rpc--logs-matching 'error "bogus")))))

(ert-deftest agent-repl-test-rpc-a-signalling-on-push-is-no-invalid-push ()
  "An ON-PUSH that signals is not recorded as `push-invalid': its signal is the transport's to contain."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((transport-push nil))
      (cl-letf (((symbol-function 'agent-repl-connect-stream)
                 (lambda (_conn _method _json on-push _on-close &optional _on-open)
                   (setq transport-push on-push) nil))
                ((symbol-function 'agent-repl-wire-encode-watch-daemon-request) (lambda (_r) nil))
                ((symbol-function 'agent-repl-wire-decode-watch-daemon-response)
                 (lambda (_a) (list :arm :drain-cancelled :value nil))))
        (agent-repl-rpc-watch-daemon nil (lambda (_p) (error "no tab")) #'ignore)
        ;; Act
        (should-error (funcall transport-push '((drainCancelled . nil)))))
      ;; Assert
      (should-not (agent-repl-test-rpc--logs-matching 'error "elisp\\.rpc\\.push-invalid")))))

;;;; ---- Tests: the one decode guard ----

(ert-deftest agent-repl-test-rpc-decode-answers-the-message-in-a-list ()
  "A decoded message comes back as the one element of a list."
  ;; Act / Assert
  (should (equal (agent-repl-rpc--decode (lambda (_a) '(:arm :x)) '((x . 1)) #'ignore)
                 '((:arm :x)))))

(ert-deftest agent-repl-test-rpc-decode-keeps-a-nil-message-apart-from-a-refusal ()
  "A message that decodes to nil is still a message."
  ;; Act / Assert
  (should (equal (agent-repl-rpc--decode (lambda (_a) nil) nil #'ignore) '(nil))))

(ert-deftest agent-repl-test-rpc-decode-hands-a-refusal-to-on-invalid ()
  "A codec that signals answers nil and hands its error to ON-INVALID."
  ;; Arrange
  (let ((seen nil))
    ;; Act
    (let ((answer (agent-repl-rpc--decode
                   (lambda (_a) (signal 'agent-repl-wire-error (list "R" 'bogus 'unknown-field)))
                   '((bogus . 1))
                   (lambda (err) (setq seen err)))))
      ;; Assert
      (should (null answer))
      (should (eq (car seen) 'agent-repl-wire-error)))))

(ert-deftest agent-repl-test-rpc-every-handover-decodes-through-the-one-guard ()
  "The stream and the unary answer both decode through `agent-repl-rpc--decode'."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((guarded 0) transport-push)
      (cl-letf (((symbol-function 'agent-repl-rpc--decode)
                 (lambda (_d _a _on-invalid) (cl-incf guarded) '((:arm :x))))
                ((symbol-function 'agent-repl-connect-unary)
                 (lambda (_conn _method _json &rest keys)
                   (funcall (plist-get keys :on-response) nil)))
                ((symbol-function 'agent-repl-connect-stream)
                 (lambda (_conn _method _json on-push _on-close &optional _on-open)
                   (setq transport-push on-push) nil))
                ((symbol-function 'agent-repl-wire-encode-daemon-health-request) (lambda (_r) nil))
                ((symbol-function 'agent-repl-wire-encode-watch-daemon-request) (lambda (_r) nil)))
        ;; Act
        (agent-repl-rpc-daemon-health nil nil :on-response #'ignore)
        (agent-repl-rpc-watch-daemon nil #'ignore #'ignore)
        (funcall transport-push nil))
      ;; Assert
      (should (= guarded 2)))))

(ert-deftest agent-repl-test-rpc-logged-body-carries-a-short-body-whole ()
  "A body within the bound is printed whole."
  ;; Act / Assert
  (should (equal (agent-repl-rpc--logged-body '((bogus . 1))) "((bogus . 1))")))

(ert-deftest agent-repl-test-rpc-logged-body-carries-a-body-at-the-bound-whole ()
  "A body exactly as long as the bound is printed whole."
  ;; Arrange: a string prints with its two quotes.
  (let ((body (make-string (- agent-repl-rpc--logged-body-chars 2) ?x)))
    ;; Act / Assert
    (should (equal (agent-repl-rpc--logged-body body) (prin1-to-string body)))))

(ert-deftest agent-repl-test-rpc-logged-body-cuts-a-long-body-and-says-how-much ()
  "A body past the bound is cut there and names the characters left out."
  ;; Arrange
  (let* ((body (make-string (+ agent-repl-rpc--logged-body-chars 500) ?x))
         ;; Act
         (logged (agent-repl-rpc--logged-body body)))
    ;; Assert
    (should (string-prefix-p (substring (prin1-to-string body) 0 agent-repl-rpc--logged-body-chars)
                             logged))
    (should (string-suffix-p " [502 more characters not logged]" logged))
    (should (< (length logged) (+ agent-repl-rpc--logged-body-chars 60)))))

(ert-deftest agent-repl-test-rpc-logs-an-undecodable-push-with-a-bounded-body ()
  "A dropped push far past the bound is recorded with only the head of its JSON."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((transport-push nil)
          (huge (list (cons 'bogus (make-string 200000 ?x)))))
      (cl-letf (((symbol-function 'agent-repl-connect-stream)
                 (lambda (_conn _method _json on-push _on-close &optional _on-open)
                   (setq transport-push on-push) nil))
                ((symbol-function 'agent-repl-wire-encode-watch-daemon-request) (lambda (_r) nil))
                ((symbol-function 'agent-repl-wire-decode-watch-daemon-response)
                 (lambda (_a) (signal 'agent-repl-wire-error (list "R" 'bogus 'unknown-field)))))
        (agent-repl-rpc-watch-daemon nil #'ignore #'ignore)
        ;; Act
        (funcall transport-push huge))
      ;; Assert
      (let ((records (agent-repl-test-rpc--logs-matching 'error "elisp\\.rpc\\.push-invalid")))
        (should (= (length records) 1))
        (should (< (length (cdr (car records))) (+ agent-repl-rpc--logged-body-chars 1000)))
        (should (string-match-p "more characters not logged" (cdr (car records))))))))

(ert-deftest agent-repl-test-rpc-passes-the-close-vocabulary-through ()
  "ON-CLOSE receives connect.el's vocabulary unchanged: cancelled, ended, error."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((transport-close nil)
          (seen nil))
      (cl-letf (((symbol-function 'agent-repl-connect-stream)
                 (lambda (_conn _method _json _on-push on-close &optional _on-open)
                   (setq transport-close on-close) nil))
                ((symbol-function 'agent-repl-wire-encode-watch-daemon-request) (lambda (_r) nil))
                ((symbol-function 'agent-repl-wire-decode-watch-daemon-response) (lambda (_a) nil)))
        (agent-repl-rpc-watch-daemon nil #'ignore (lambda (o) (push o seen)))
        ;; Act
        (dolist (outcome '((:cancelled) (:ended) (:error (:kind :transport))))
          (funcall transport-close outcome)))
      ;; Assert
      (should (equal (nreverse seen)
                     '((:cancelled) (:ended) (:error (:kind :transport))))))))


;;;; ---- Tests: stream acceptance pass-through ----

(ert-deftest agent-repl-test-rpc-every-stream-passes-on-open-to-the-transport ()
  "ON-OPEN carries no message, so every watcher hands it straight through."
  ;; Arrange
  (let ((accepted nil))
    (agent-repl-test-rpc--with-logs
      (dolist (row agent-repl-test-rpc--streams)
        (cl-destructuring-bind (method fn encoder decoder) row
          (let ((transport-open nil))
            (cl-letf (((symbol-function 'agent-repl-connect-stream)
                       (lambda (_conn _method _json _on-push _on-close &optional on-open)
                         (setq transport-open on-open)))
                      ((symbol-function encoder) (lambda (_request) nil))
                      ((symbol-function decoder) (lambda (_alist) nil)))
              (if (eq fn 'agent-repl-rpc-watch-host-workspace)
                  (funcall fn nil '(:id "w1" :dir "/w") #'ignore #'ignore
                           (lambda () (push method accepted)))
                (funcall fn nil #'ignore #'ignore
                         (lambda () (push method accepted))))
              ;; Act
              (should transport-open)
              (funcall transport-open))))))
    ;; Assert
    (should (equal (sort accepted #'string<)
                   (sort (mapcar #'car agent-repl-test-rpc--streams) #'string<)))))

(ert-deftest agent-repl-test-rpc-omitted-on-open-reaches-the-transport-as-nil ()
  "A caller that wants no acceptance callback must not get a wrapper for one."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((transport-open :unset))
      (cl-letf (((symbol-function 'agent-repl-connect-stream)
                 (lambda (_conn _method _json _on-push _on-close &optional on-open)
                   (setq transport-open on-open)))
                ((symbol-function 'agent-repl-wire-encode-watch-daemon-request)
                 (lambda (_r) nil))
                ((symbol-function 'agent-repl-wire-decode-watch-daemon-response)
                 (lambda (_a) nil)))
        ;; Act
        (agent-repl-rpc-watch-daemon nil #'ignore #'ignore))
      ;; Assert
      (should (null transport-open)))))

(ert-deftest agent-repl-test-rpc-logs-the-acceptance ()
  "An accepted subscription is on the record before its consumer reacts."
  ;; Arrange
  (agent-repl-test-rpc--with-logs
    (let ((transport-open nil))
      (cl-letf (((symbol-function 'agent-repl-connect-stream)
                 (lambda (_conn _method _json _on-push _on-close &optional on-open)
                   (setq transport-open on-open)))
                ((symbol-function 'agent-repl-wire-encode-watch-daemon-request)
                 (lambda (_r) nil))
                ((symbol-function 'agent-repl-wire-decode-watch-daemon-response)
                 (lambda (_a) nil)))
        (agent-repl-rpc-watch-daemon nil #'ignore #'ignore #'ignore)
        ;; Act
        (funcall transport-open))
      ;; Assert
      (should (agent-repl-test-rpc--logs-matching
               'info "elisp\\.rpc\\.stream-accepted method=\"WatchDaemon\"")))))

(provide 'test-rpc)

;;; test-rpc.el ends here

;;;; ---- Tests: the call gate ----

(ert-deftest agent-repl-test-rpc-every-unary-verb-passes-the-call-gate ()
  "Every async unary verb hands its call to host.el's gate, naming its method and request."
  ;; Arrange
  (let ((gated nil) (sent nil))
    (agent-repl-test-rpc--with-logs
      (dolist (row agent-repl-test-rpc--verbs)
        (cl-destructuring-bind (method fn encoder decoder) row
          (cl-letf (((symbol-function 'agent-repl-host-gate-call)
                     (lambda (_conn gated-method request _send _fail)
                       (push (cons method (list gated-method request)) gated)))
                    ((symbol-function 'agent-repl-connect-unary)
                     (lambda (&rest _) (push method sent)))
                    ((symbol-function encoder) (lambda (_request) nil))
                    ((symbol-function decoder) (lambda (_alist) nil)))
            ;; Act
            (funcall fn 'conn (list :workspace (list :id method)))))))
    ;; Assert
    (should (null sent))
    (should (= (length gated) (length agent-repl-test-rpc--verbs)))
    (should (cl-every (lambda (entry)
                        (and (equal (car entry) (nth 1 entry))
                             (equal (plist-get (plist-get (nth 2 entry) :workspace) :id) (car entry))))
                      gated))))

(ert-deftest agent-repl-test-rpc-a-call-is-sent-on-the-connection-the-gate-names ()
  "The gate may send a held call on another daemon; the transport gets that one."
  ;; Arrange
  (let ((transport-conn nil))
    (agent-repl-test-rpc--with-logs
      (cl-letf (((symbol-function 'agent-repl-host-gate-call)
                 (lambda (_conn _method _request send _fail) (funcall send 'named-conn)))
                ((symbol-function 'agent-repl-connect-unary)
                 (lambda (conn &rest _) (setq transport-conn conn)))
                ((symbol-function 'agent-repl-wire-encode-report-user-interaction-request)
                 (lambda (_request) nil)))
        ;; Act
        (agent-repl-rpc-report-user-interaction 'asked-conn '(:workspace (:id "w")))))
    ;; Assert
    (should (eq transport-conn 'named-conn))))

(ert-deftest agent-repl-test-rpc-a-call-the-gate-fails-answers-on-failure ()
  "A held call the gate cannot send reaches the caller's ON-FAILURE, recorded."
  ;; Arrange
  (let ((failed nil))
    (agent-repl-test-rpc--with-logs
      (cl-letf (((symbol-function 'agent-repl-host-gate-call)
                 (lambda (_conn _method _request _send fail)
                   (funcall fail (list :kind :transport :message "no daemon"))))
                ((symbol-function 'agent-repl-connect-unary)
                 (lambda (&rest _) (error "the transport must not be reached")))
                ((symbol-function 'agent-repl-wire-encode-report-user-interaction-request)
                 (lambda (_request) nil)))
        ;; Act
        (agent-repl-rpc-report-user-interaction 'conn '(:workspace (:id "w"))
                                              :on-failure (lambda (detail) (setq failed detail))))
      ;; Assert
      (should (equal failed (list :kind :transport :message "no daemon")))
      (should (agent-repl-test-rpc--logs-matching 'warn "elisp.rpc.transport-failure")))))
