;;; test-rpc.el --- ERT tests for Zettel rpc.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-rpc.el -f ert-run-tests-batch-and-exit
;;
;; rpc.el is a seam and is tested as one: BOTH of its neighbours are stubbed.
;; The transport (`zettel-workspace-connect-unary' / `-unary-sync' / `-stream') is
;; replaced so nothing is spawned — connect.el's own suite owns that
;; behavior — and the codec (`zettel-workspace-wire-encode-*' /
;; `zettel-workspace-wire-decode-*') is replaced because it is written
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
(unless (get 'zettel-workspace-wire-error 'error-conditions)
  (define-error 'zettel-workspace-wire-error "Zettel wire codec failure"))

;;;; ---- Harness ----

(defvar zettel-workspace-test-rpc--logs nil
  "List of `(LEVEL . TEXT)' entries, newest first, captured from the ladder.")

(defun zettel-workspace-test-rpc--record-log (level site values)
  "Push a `(LEVEL . TEXT)' entry rendered from SITE and VALUES onto the log
capture."
  (push (cons level (zettel-workspace-log-site-render site values))
        zettel-workspace-test-rpc--logs))

(defun zettel-workspace-test-rpc--logs-matching (level regexp)
  "Return every captured LEVEL entry whose text matches REGEXP."
  (seq-filter (lambda (entry)
                (and (eq (car entry) level)
                     (string-match-p regexp (cdr entry))))
              zettel-workspace-test-rpc--logs))

(defmacro zettel-workspace-test-rpc--with-logs (&rest body)
  "Run BODY with the logging ladder captured instead of exercised.
`zettel-workspace--error' is stubbed because it signals in production, which
would abort the very branch a test is asserting."
  (declare (indent 0))
  `(let ((zettel-workspace-test-rpc--logs nil))
     (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                (lambda (_ws fmt &rest args) (zettel-workspace-test-rpc--record-log 'debug fmt args)))
               ((symbol-function 'zettel-workspace--emit-info)
                (lambda (_ws fmt &rest args) (zettel-workspace-test-rpc--record-log 'info fmt args)))
               ((symbol-function 'zettel-workspace--emit-warn)
                (lambda (_ws fmt &rest args) (zettel-workspace-test-rpc--record-log 'warn fmt args)))
               ((symbol-function 'zettel-workspace--emit-error)
                (lambda (_ws fmt &rest args) (zettel-workspace-test-rpc--record-log 'error fmt args))))
       ,@body)))

(defconst zettel-workspace-test-rpc--verbs
  '(("RegisterWorkspace" zettel-workspace-rpc-register-workspace
     zettel-workspace-wire-encode-register-workspace-request
     zettel-workspace-wire-decode-register-workspace-response)
    ("RegisterWorkspaces" zettel-workspace-rpc-register-workspaces
     zettel-workspace-wire-encode-register-workspaces-request
     zettel-workspace-wire-decode-register-workspaces-response)
    ("SelectWorkspace" zettel-workspace-rpc-select-workspace
     zettel-workspace-wire-encode-select-workspace-request
     zettel-workspace-wire-decode-select-workspace-response)
    ("ReportUserInteraction" zettel-workspace-rpc-report-user-interaction
     zettel-workspace-wire-encode-report-user-interaction-request
     zettel-workspace-wire-decode-report-user-interaction-response)
    ("AdoptHostWorkspace" zettel-workspace-rpc-adopt-host-workspace
     zettel-workspace-wire-encode-adopt-host-workspace-request
     zettel-workspace-wire-decode-adopt-host-workspace-response)
    ("CreateWorkspace" zettel-workspace-rpc-create-workspace
     zettel-workspace-wire-encode-create-workspace-request
     zettel-workspace-wire-decode-create-workspace-response)
    ("RegisterRepository" zettel-workspace-rpc-register-repository
     zettel-workspace-wire-encode-register-repository-request
     zettel-workspace-wire-decode-register-repository-response)
    ("ForgetRepository" zettel-workspace-rpc-forget-repository
     zettel-workspace-wire-encode-forget-repository-request
     zettel-workspace-wire-decode-forget-repository-response)
    ("OpenWorkspace" zettel-workspace-rpc-open-workspace
     zettel-workspace-wire-encode-open-workspace-request
     zettel-workspace-wire-decode-open-workspace-response)
    ("KillWorkspace" zettel-workspace-rpc-kill-workspace
     zettel-workspace-wire-encode-kill-workspace-request
     zettel-workspace-wire-decode-kill-workspace-response)
    ("FinishWorkspace" zettel-workspace-rpc-finish-workspace
     zettel-workspace-wire-encode-finish-workspace-request
     zettel-workspace-wire-decode-finish-workspace-response)
    ("RestartWorkspace" zettel-workspace-rpc-restart-workspace
     zettel-workspace-wire-encode-restart-workspace-request
     zettel-workspace-wire-decode-restart-workspace-response)
    ("Interrupt" zettel-workspace-rpc-interrupt
     zettel-workspace-wire-encode-interrupt-request
     zettel-workspace-wire-decode-interrupt-response)
    ("SetWorkspacePriority" zettel-workspace-rpc-set-workspace-priority
     zettel-workspace-wire-encode-set-workspace-priority-request
     zettel-workspace-wire-decode-set-workspace-priority-response)
    ("ValidateWorkspaceName" zettel-workspace-rpc-validate-workspace-name
     zettel-workspace-wire-encode-validate-workspace-name-request
     zettel-workspace-wire-decode-validate-workspace-name-response)
    ("ListCreationModels" zettel-workspace-rpc-list-creation-models
     zettel-workspace-wire-encode-list-creation-models-request
     zettel-workspace-wire-decode-list-creation-models-response)
    ("ListMergedWorkspaces" zettel-workspace-rpc-list-merged-workspaces
     zettel-workspace-wire-encode-list-merged-workspaces-request
     zettel-workspace-wire-decode-list-merged-workspaces-response)
    ("SetWorkspaceBacklogged" zettel-workspace-rpc-set-workspace-backlogged
     zettel-workspace-wire-encode-set-workspace-backlogged-request
     zettel-workspace-wire-decode-set-workspace-backlogged-response)
    ("UpdateRemoteControlMode" zettel-workspace-rpc-update-remote-control-mode
     zettel-workspace-wire-encode-update-remote-control-mode-request
     zettel-workspace-wire-decode-update-remote-control-mode-response)
    ("SwapWorkspaces" zettel-workspace-rpc-swap-workspaces
     zettel-workspace-wire-encode-swap-workspaces-request
     zettel-workspace-wire-decode-swap-workspaces-response)
    ("MoveWorkspace" zettel-workspace-rpc-move-workspace
     zettel-workspace-wire-encode-move-workspace-request
     zettel-workspace-wire-decode-move-workspace-response)
    ("ReportLatencies" zettel-workspace-rpc-report-latencies
     zettel-workspace-wire-encode-report-latencies-request
     zettel-workspace-wire-decode-report-latencies-response)
    ("ReportVendorSpend" zettel-workspace-rpc-report-vendor-spend
     zettel-workspace-wire-encode-report-vendor-spend-request
     zettel-workspace-wire-decode-report-vendor-spend-response)
    ("SubmitPrompt" zettel-workspace-rpc-submit-prompt
     zettel-workspace-wire-encode-submit-prompt-request
     zettel-workspace-wire-decode-submit-prompt-response)
    ("EditHeldPrompt" zettel-workspace-rpc-edit-held-prompt
     zettel-workspace-wire-encode-edit-held-prompt-request
     zettel-workspace-wire-decode-edit-held-prompt-response)
    ("SelectFeedRow" zettel-workspace-rpc-select-feed-row
     zettel-workspace-wire-encode-select-feed-row-request
     zettel-workspace-wire-decode-select-feed-row-response)
    ("UpdateQuestionDraft" zettel-workspace-rpc-update-question-draft
     zettel-workspace-wire-encode-update-question-draft-request
     zettel-workspace-wire-decode-update-question-draft-response)
    ("AnswerPermission" zettel-workspace-rpc-answer-permission
     zettel-workspace-wire-encode-answer-permission-request
     zettel-workspace-wire-decode-answer-permission-response)
    ("PlanRollback" zettel-workspace-rpc-plan-rollback
     zettel-workspace-wire-encode-plan-rollback-request
     zettel-workspace-wire-decode-plan-rollback-response)
    ("ListRollbackPrompts" zettel-workspace-rpc-list-rollback-prompts
     zettel-workspace-wire-encode-list-rollback-prompts-request
     zettel-workspace-wire-decode-list-rollback-prompts-response)
    ("RollBack" zettel-workspace-rpc-roll-back
     zettel-workspace-wire-encode-roll-back-request
     zettel-workspace-wire-decode-roll-back-response)
    ("AdjustFeedTextScale" zettel-workspace-rpc-adjust-feed-text-scale
     zettel-workspace-wire-encode-adjust-feed-text-scale-request
     zettel-workspace-wire-decode-adjust-feed-text-scale-response)
    ("Deploy" zettel-workspace-rpc-deploy
     zettel-workspace-wire-encode-deploy-request
     zettel-workspace-wire-decode-deploy-response)
    ("UpdateShutdownSchedule" zettel-workspace-rpc-update-shutdown-schedule
     zettel-workspace-wire-encode-update-shutdown-schedule-request
     zettel-workspace-wire-decode-update-shutdown-schedule-response)
    ("UpdateMergeQueue" zettel-workspace-rpc-update-merge-queue
     zettel-workspace-wire-encode-update-merge-queue-request
     zettel-workspace-wire-decode-update-merge-queue-response)
    ("DaemonHealth" zettel-workspace-rpc-daemon-health
     zettel-workspace-wire-encode-daemon-health-request
     zettel-workspace-wire-decode-daemon-health-response)
    ("SessionHealth" zettel-workspace-rpc-session-health
     zettel-workspace-wire-encode-session-health-request
     zettel-workspace-wire-decode-session-health-response)
    ("ListSlashCommands" zettel-workspace-rpc-list-slash-commands
     zettel-workspace-wire-encode-list-slash-commands-request
     zettel-workspace-wire-decode-list-slash-commands-response)
    ("ListSlackChannels" zettel-workspace-rpc-list-slack-channels
     zettel-workspace-wire-encode-list-slack-channels-request
     zettel-workspace-wire-decode-list-slack-channels-response)
    ("ReportComposerSelection" zettel-workspace-rpc-report-composer-selection
     zettel-workspace-wire-encode-report-composer-selection-request
     zettel-workspace-wire-decode-report-composer-selection-response))
  "Table of `(METHOD ASYNC-FN ENCODER DECODER)' for every unary rpc Emacs calls.
This IS the surface `rpc.el' owes the rest of the elisp side; a verb
missing here or there is a broken seam.")

(defconst zettel-workspace-test-rpc--streams
  '(("WatchHostWorkspace" zettel-workspace-rpc-watch-host-workspace
     zettel-workspace-wire-encode-watch-host-workspace-request
     zettel-workspace-wire-decode-watch-host-workspace-response)
    ("WatchDaemon" zettel-workspace-rpc-watch-daemon
     zettel-workspace-wire-encode-watch-daemon-request
     zettel-workspace-wire-decode-watch-daemon-response)
    ("WatchWorkspaceRoster" zettel-workspace-rpc-watch-workspace-roster
     zettel-workspace-wire-encode-watch-workspace-roster-request
     zettel-workspace-wire-decode-watch-workspace-roster-response))
  "Table of `(METHOD FN ENCODER DECODER)' for every server-streaming rpc.")

(defun zettel-workspace-test-rpc--sync-name (fn)
  "Return the `-sync' variant symbol of async rpc function FN."
  (intern (concat (symbol-name fn) "-sync")))

;;;; ---- Tests: the surface ----

(ert-deftest zettel-workspace-test-rpc-defines-every-unary-verb ()
  "Every unary rpc Emacs calls has its async function."
  ;; Arrange
  (let ((missing nil))
    ;; Act
    (dolist (row zettel-workspace-test-rpc--verbs)
      (unless (fboundp (nth 1 row)) (push (nth 1 row) missing)))
    ;; Assert
    (should (null missing))))

(ert-deftest zettel-workspace-test-rpc-defines-every-sync-variant ()
  "Every unary rpc also has the blocking variant tests and the doctor use."
  ;; Arrange
  (let ((missing nil))
    ;; Act
    (dolist (row zettel-workspace-test-rpc--verbs)
      (let ((sync (zettel-workspace-test-rpc--sync-name (nth 1 row))))
        (unless (fboundp sync) (push sync missing))))
    ;; Assert
    (should (null missing))))

(ert-deftest zettel-workspace-test-rpc-defines-every-stream ()
  "Every server-streaming rpc Emacs subscribes to has its function."
  ;; Arrange
  (let ((missing nil))
    ;; Act
    (dolist (row zettel-workspace-test-rpc--streams)
      (unless (fboundp (nth 1 row)) (push (nth 1 row) missing)))
    ;; Assert
    (should (null missing))))

(ert-deftest zettel-workspace-test-rpc-serialize-records-one-encode ()
  "Serializing a request is one top-level encode, recorded once."
  ;; Arrange
  (let (formats)
    (cl-letf (((symbol-function 'zettel-workspace--emit-log)
               (lambda (_ws fmt &rest _args) (push (zettel-workspace-log-site-template fmt) formats))))
      ;; Act
      (zettel-workspace-rpc--serialize #'zettel-workspace-wire-encode-turn-id '(:value "t")))
    ;; Assert
    (should (equal formats
                   '("elisp.wire.encoded message={message} messages={messages} codec={codec}")))))

(ert-deftest zettel-workspace-test-rpc-stream-push-records-one-decode ()
  "A decoded stream push is one top-level decode, recorded once."
  ;; Arrange
  (let (formats on-message)
    (cl-letf (((symbol-function 'zettel-workspace--capture-log-scope)
               (lambda (_scope) "stream-ws"))
              ((symbol-function 'zettel-workspace--emit-info) #'ignore)
              ((symbol-function 'zettel-workspace--emit-log)
               (lambda (_ws fmt &rest _args) (push (zettel-workspace-log-site-template fmt) formats)))
              ((symbol-function 'zettel-workspace-connect-stream)
               (lambda (_conn _method _json on-push &rest _)
                 (setq on-message on-push))))
      (zettel-workspace-rpc--stream 'conn "M" #'identity #'zettel-workspace-wire-decode-turn-id
                              nil #'ignore nil)
      (setq formats nil)
      ;; Act
      (funcall on-message '((value . "t"))))
    ;; Assert
    (should (equal formats
                   '("elisp.wire.decoded message={message} messages={messages} codec={codec}")))))

;;;; ---- Tests: method naming and codec pairing ----

(ert-deftest zettel-workspace-test-rpc-unary-callback-keeps-the-captured-log-workspace ()
  "A delayed unary answer logs against the scope captured at request send."
  ;; Arrange
  (let (transport-response logged-workspaces)
    (cl-letf (((symbol-function 'zettel-workspace--capture-log-scope)
               (lambda (_scope) "request-ws"))
              ;; Only the exchange's own records: the codec's one
              ;; `elisp.wire.*' record per top-level call is the codec's.
              ((symbol-function 'zettel-workspace--emit-log)
               (lambda (ws fmt &rest _args)
                 (when (string-prefix-p "elisp.rpc." (zettel-workspace-log-site-template fmt))
                   (push ws logged-workspaces))))
              ((symbol-function 'zettel-workspace-connect-unary)
               (lambda (_conn _method _json &rest keys)
                 (setq transport-response (plist-get keys :on-response))))
              ((symbol-function 'zettel-workspace-wire-encode-register-workspace-request)
               (lambda (_request) '((dir . "/workspace"))))
              ((symbol-function 'zettel-workspace-wire-decode-register-workspace-response)
               (lambda (_response) '(:arm :success :value nil))))
      ;; Act
      (zettel-workspace-rpc-register-workspace 'conn '(:dir "/workspace"))
      (funcall transport-response '((success . nil)))
      ;; Assert
      (should (equal logged-workspaces '("request-ws" "request-ws"))))))

(ert-deftest zettel-workspace-test-rpc-each-verb-sends-its-own-method-name ()
  "Each unary function targets the rpc it is named for, and no other."
  ;; Arrange
  (let ((observed nil))
    (zettel-workspace-test-rpc--with-logs
      (dolist (row zettel-workspace-test-rpc--verbs)
        (cl-destructuring-bind (method fn encoder decoder) row
          (cl-letf (((symbol-function 'zettel-workspace-connect-unary)
                     (lambda (_conn sent-method _json &rest _keys)
                       (push (cons method sent-method) observed)))
                    ((symbol-function encoder) (lambda (_request) nil))
                    ((symbol-function decoder) (lambda (_alist) nil)))
            ;; Act
            (funcall fn nil nil)))))
    ;; Assert
    (should (cl-every (lambda (pair) (equal (car pair) (cdr pair))) observed))
    (should (= (length observed) (length zettel-workspace-test-rpc--verbs)))))

(ert-deftest zettel-workspace-test-rpc-each-verb-uses-its-own-encoder ()
  "Each unary function serializes through the codec function for ITS request."
  ;; Arrange
  (let ((bodies nil))
    (zettel-workspace-test-rpc--with-logs
      (dolist (row zettel-workspace-test-rpc--verbs)
        (cl-destructuring-bind (method fn encoder decoder) row
          (cl-letf (((symbol-function 'zettel-workspace-connect-unary)
                     (lambda (_conn _method json &rest _keys) (push json bodies)))
                    ((symbol-function encoder)
                     (lambda (_request) (list (cons 'encodedBy method))))
                    ((symbol-function decoder) (lambda (_alist) nil)))
            ;; Act
            (funcall fn nil nil)))))
    ;; Assert
    (should (equal (nreverse bodies)
                   (mapcar (lambda (row) (format "{\"encodedBy\":\"%s\"}" (car row)))
                           zettel-workspace-test-rpc--verbs)))))

(ert-deftest zettel-workspace-test-rpc-each-verb-uses-its-own-decoder ()
  "Each unary function decodes the answer through the codec function for ITS
response."
  ;; Arrange
  (let ((decoded nil))
    (zettel-workspace-test-rpc--with-logs
      (dolist (row zettel-workspace-test-rpc--verbs)
        (cl-destructuring-bind (method fn encoder decoder) row
          (cl-letf (((symbol-function 'zettel-workspace-connect-unary)
                     (lambda (_conn _method _json &rest keys)
                       (funcall (plist-get keys :on-response) '((success . nil)))))
                    ((symbol-function encoder) (lambda (_request) nil))
                    ((symbol-function decoder)
                     (lambda (_alist) (list :arm :success :value method))))
            ;; Act
            (funcall fn nil nil
                     :on-response (lambda (plist) (push (plist-get plist :value) decoded)))))))
    ;; Assert
    (should (equal (nreverse decoded) (mapcar #'car zettel-workspace-test-rpc--verbs)))))

(ert-deftest zettel-workspace-test-rpc-each-stream-sends-its-own-method-name ()
  "Each stream function subscribes to the rpc it is named for."
  ;; Arrange
  (let ((observed nil))
    (zettel-workspace-test-rpc--with-logs
      (dolist (row zettel-workspace-test-rpc--streams)
        (cl-destructuring-bind (method fn encoder decoder) row
          (cl-letf (((symbol-function 'zettel-workspace-connect-stream)
                     (lambda (_conn sent-method _json _on-push _on-close &optional _on-open)
                       (push (cons method sent-method) observed)))
                    ((symbol-function encoder) (lambda (_request) nil))
                    ((symbol-function decoder) (lambda (_alist) nil)))
            ;; Act
            (if (eq fn 'zettel-workspace-rpc-watch-host-workspace)
                (funcall fn nil '(:id "w1" :dir "/w") #'ignore #'ignore)
              (funcall fn nil #'ignore #'ignore))))))
    ;; Assert
    (should (cl-every (lambda (pair) (equal (car pair) (cdr pair))) observed))
    (should (= (length observed) (length zettel-workspace-test-rpc--streams)))))

;;;; ---- Tests: unary answer routing ----

(ert-deftest zettel-workspace-test-rpc-hands-the-decoded-response-to-on-response ()
  "A decoded success arm reaches ON-RESPONSE verbatim."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((answer nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-unary)
                 (lambda (_conn _method _json &rest keys)
                   (funcall (plist-get keys :on-response) '((success . ((workspace . nil)))))))
                ((symbol-function 'zettel-workspace-wire-encode-register-workspace-request)
                 (lambda (_r) nil))
                ((symbol-function 'zettel-workspace-wire-decode-register-workspace-response)
                 (lambda (_a) '(:arm :success :value (:workspace (:id "w1" :dir "/w"))))))
        ;; Act
        (zettel-workspace-rpc-register-workspace nil '(:dir "/w")
                                           :on-response (lambda (p) (setq answer p))))
      ;; Assert
      (should (equal answer '(:arm :success :value (:workspace (:id "w1" :dir "/w"))))))))

(ert-deftest zettel-workspace-test-rpc-hands-a-daemon-error-arm-to-on-response ()
  "A daemon-authored error ARM is an ANSWER, and never reaches ON-FAILURE."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((response nil)
          (failure nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-unary)
                 (lambda (_conn _method _json &rest keys)
                   (funcall (plist-get keys :on-response) '((error . nil)))))
                ((symbol-function 'zettel-workspace-wire-encode-finish-workspace-request)
                 (lambda (_r) nil))
                ((symbol-function 'zettel-workspace-wire-decode-finish-workspace-response)
                 (lambda (_a) '(:arm :error :value (:arm :blocked :value nil)))))
        ;; Act
        (zettel-workspace-rpc-finish-workspace nil '(:workspace (:id "w1"))
                                         :on-response (lambda (p) (setq response p))
                                         :on-failure (lambda (d) (setq failure d))))
      ;; Assert
      (should (eq (plist-get response :arm) :error))
      (should (null failure)))))

(ert-deftest zettel-workspace-test-rpc-hands-a-transport-failure-to-on-failure ()
  "A transport failure reaches ON-FAILURE unchanged and never ON-RESPONSE."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((detail '(:kind :transport :code nil :status nil :message "no daemon"))
          (response nil)
          (failure nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-unary)
                 (lambda (_conn _method _json &rest keys)
                   (funcall (plist-get keys :on-failure) detail)))
                ((symbol-function 'zettel-workspace-wire-encode-daemon-health-request)
                 (lambda (_r) nil))
                ((symbol-function 'zettel-workspace-wire-decode-daemon-health-response)
                 (lambda (_a) nil)))
        ;; Act
        (zettel-workspace-rpc-daemon-health nil nil
                                      :on-response (lambda (p) (setq response p))
                                      :on-failure (lambda (d) (setq failure d))))
      ;; Assert
      (should (equal failure detail))
      (should (null response)))))

(ert-deftest zettel-workspace-test-rpc-logs-a-transport-failure-at-warning ()
  "A transport failure is recorded at WARNING with the method named."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (cl-letf (((symbol-function 'zettel-workspace-connect-unary)
               (lambda (_conn _method _json &rest keys)
                 (funcall (plist-get keys :on-failure) '(:kind :transport :message "x"))))
              ((symbol-function 'zettel-workspace-wire-encode-daemon-health-request) (lambda (_r) nil))
              ((symbol-function 'zettel-workspace-wire-decode-daemon-health-response) (lambda (_a) nil)))
      ;; Act
      (zettel-workspace-rpc-daemon-health nil nil :on-failure #'ignore))
    ;; Assert
    (should (zettel-workspace-test-rpc--logs-matching 'warn "elisp\\.rpc\\.transport-failure"))))

(ert-deftest zettel-workspace-test-rpc-reports-an-undecodable-response-as-a-failure ()
  "A response the codec refuses becomes a failure, so no caller waits forever."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((failure nil)
          (response nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-unary)
                 (lambda (_conn _method _json &rest keys)
                   (funcall (plist-get keys :on-response) '((bogus . 1)))))
                ((symbol-function 'zettel-workspace-wire-encode-daemon-health-request) (lambda (_r) nil))
                ((symbol-function 'zettel-workspace-wire-decode-daemon-health-response)
                 (lambda (_a) (signal 'zettel-workspace-wire-error
                                      (list "DaemonHealthResponse" 'bogus 'unknown-field)))))
        ;; Act
        (zettel-workspace-rpc-daemon-health nil nil
                                      :on-response (lambda (p) (setq response p))
                                      :on-failure (lambda (d) (setq failure d))))
      ;; Assert
      (should (eq (plist-get failure :kind) :malformed))
      (should (null response)))))

(ert-deftest zettel-workspace-test-rpc-logs-an-undecodable-response-at-error ()
  "The undecodable-response branch reaches the ERROR rung with the raw body."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (cl-letf (((symbol-function 'zettel-workspace-connect-unary)
               (lambda (_conn _method _json &rest keys)
                 (funcall (plist-get keys :on-response) '((bogus . 1)))))
              ((symbol-function 'zettel-workspace-wire-encode-daemon-health-request) (lambda (_r) nil))
              ((symbol-function 'zettel-workspace-wire-decode-daemon-health-response)
               (lambda (_a) (signal 'zettel-workspace-wire-error (list "R" 'bogus 'unknown-field)))))
      ;; Act
      (zettel-workspace-rpc-daemon-health nil nil :on-failure #'ignore))
    ;; Assert
    (should (zettel-workspace-test-rpc--logs-matching 'error "elisp\\.rpc\\.response-invalid"))
    (should (zettel-workspace-test-rpc--logs-matching 'error "bogus"))))

(ert-deftest zettel-workspace-test-rpc-a-signalling-on-response-is-no-undecodable-response ()
  "An ON-RESPONSE that signals is not recorded as `response-invalid' and runs no
ON-FAILURE."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((failure nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-unary)
                 (lambda (_conn _method _json &rest keys)
                   (funcall (plist-get keys :on-response) '((success . nil)))))
                ((symbol-function 'zettel-workspace-wire-encode-daemon-health-request) (lambda (_r) nil))
                ((symbol-function 'zettel-workspace-wire-decode-daemon-health-response)
                 (lambda (_a) '(:arm :success :value nil))))
        ;; Act
        (should-error
         (zettel-workspace-rpc-daemon-health nil nil
                                       :on-response (lambda (_p) (error "no tab"))
                                       :on-failure (lambda (d) (setq failure d)))))
      ;; Assert
      (should (null failure))
      (should-not (zettel-workspace-test-rpc--logs-matching 'error "elisp\\.rpc\\.response-invalid")))))

;;;; ---- Tests: an undecodable response's body ----

(ert-deftest zettel-workspace-test-rpc-an-undecodable-response-records-a-bounded-body ()
  "An undecodable roster-sized response is recorded with only its body's head."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((body (list (cons 'roster (make-string 100000 ?x)))))
      (cl-letf (((symbol-function 'zettel-workspace-connect-unary)
                 (lambda (_conn _method _json &rest keys)
                   (funcall (plist-get keys :on-response) body)))
                ((symbol-function 'zettel-workspace-wire-encode-daemon-health-request) (lambda (_r) nil))
                ((symbol-function 'zettel-workspace-wire-decode-daemon-health-response)
                 (lambda (_a) (signal 'zettel-workspace-wire-error (list "R" 'bogus 'unknown-field)))))
        ;; Act
        (zettel-workspace-rpc-daemon-health nil nil :on-failure #'ignore))
      ;; Assert
      (let ((entries (zettel-workspace-test-rpc--logs-matching 'error "elisp\\.rpc\\.response-invalid")))
        (should (= 1 (length entries)))
        (should (string-match-p "more characters not logged" (cdr (car entries))))
        (should (< (length (cdr (car entries))) (+ zettel-workspace-rpc--logged-body-chars 1000)))))))

;;;; ---- Tests: the sync variants ----

(ert-deftest zettel-workspace-test-rpc-sync-returns-the-decoded-response ()
  "The blocking variant answers the decoded response plist."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (cl-letf (((symbol-function 'zettel-workspace-connect-unary-sync)
               (lambda (_conn _method _json &optional _timeout) '((success . nil))))
              ((symbol-function 'zettel-workspace-wire-encode-daemon-health-request) (lambda (_r) nil))
              ((symbol-function 'zettel-workspace-wire-decode-daemon-health-response)
               (lambda (_a) '(:arm :success :value (:verdict :healthy)))))
      ;; Act / Assert
      (should (equal (zettel-workspace-rpc-daemon-health-sync nil nil)
                     '(:arm :success :value (:verdict :healthy)))))))

(ert-deftest zettel-workspace-test-rpc-sync-propagates-a-transport-signal ()
  "A transport failure surfaces in the synchronous caller's own stack."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (cl-letf (((symbol-function 'zettel-workspace-connect-unary-sync)
               (lambda (_conn _method _json &optional _timeout)
                 (signal 'zettel-workspace-connect-error (list '(:kind :transport)))))
              ((symbol-function 'zettel-workspace-wire-encode-daemon-health-request) (lambda (_r) nil))
              ((symbol-function 'zettel-workspace-wire-decode-daemon-health-response) (lambda (_a) nil)))
      ;; Act / Assert
      (should-error (zettel-workspace-rpc-daemon-health-sync nil nil)
                    :type 'zettel-workspace-connect-error))))

(ert-deftest zettel-workspace-test-rpc-sync-forwards-the-caller-timeout ()
  "The blocking variant hands its TIMEOUT through to the transport."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((seen :unset))
      (cl-letf (((symbol-function 'zettel-workspace-connect-unary-sync)
                 (lambda (_conn _method _json &optional timeout)
                   (setq seen timeout)
                   '((success . nil))))
                ((symbol-function 'zettel-workspace-wire-encode-daemon-health-request) (lambda (_r) nil))
                ((symbol-function 'zettel-workspace-wire-decode-daemon-health-response) (lambda (_a) nil)))
        ;; Act
        (zettel-workspace-rpc-daemon-health-sync nil nil 3))
      ;; Assert
      (should (= seen 3)))))

;;;; ---- Tests: streams ----

(ert-deftest zettel-workspace-test-rpc-watch-host-workspace-echoes-the-ref-verbatim ()
  "The subscription request carries the ref exactly as it was handed over."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((ref '(:id "opaque-id" :dir "/some/where"))
          (encoded nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-stream)
                 (lambda (_conn _method _json _on-push _on-close &optional _on-open) nil))
                ((symbol-function 'zettel-workspace-wire-encode-watch-host-workspace-request)
                 (lambda (request) (setq encoded request) nil))
                ((symbol-function 'zettel-workspace-wire-decode-watch-host-workspace-response)
                 (lambda (_a) nil))
                ((symbol-function 'zettel-workspace-editor-instance) (lambda () "emacs-1")))
        ;; Act
        (zettel-workspace-rpc-watch-host-workspace nil ref #'ignore #'ignore))
      ;; Assert
      (should (equal encoded (list :workspace ref :editor "emacs-1")))
      (should (eq (plist-get encoded :workspace) ref)))))

(ert-deftest zettel-workspace-test-rpc-roster-stream-sends-an-empty-request ()
  "The roster subscription carries no request fields at all."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((requests nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-stream)
                 (lambda (_conn _method _json _on-push _on-close &optional _on-open) nil))
                ((symbol-function 'zettel-workspace-wire-encode-watch-workspace-roster-request)
                 (lambda (request) (push request requests) nil))
                ((symbol-function 'zettel-workspace-wire-decode-watch-workspace-roster-response)
                 (lambda (_a) nil)))
        ;; Act
        (zettel-workspace-rpc-watch-workspace-roster nil #'ignore #'ignore))
      ;; Assert
      (should (equal requests '(nil))))))

(ert-deftest zettel-workspace-test-rpc-daemon-stream-names-emacs-its-elisp-build-and-focus ()
  "Every WatchDaemon Emacs opens names it as `emacs' with its elisp, focus and pid."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((requests nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-stream)
                 (lambda (_conn _method _json _on-push _on-close &optional _on-open) nil))
                ((symbol-function 'zettel-workspace-elisp-build) (lambda () "b-test"))
                ((symbol-function 'zettel-workspace-editor-instance) (lambda () "emacs-1"))
                ((symbol-function 'zettel-workspace--emacs-focused-p) (lambda (&optional _ws) t))
                ((symbol-function 'zettel-workspace-wire-encode-watch-daemon-request)
                 (lambda (request) (push request requests) nil))
                ((symbol-function 'zettel-workspace-wire-decode-watch-daemon-response)
                 (lambda (_a) nil)))
        ;; Act
        (zettel-workspace-rpc-watch-daemon nil #'ignore #'ignore))
      ;; Assert
      (should (equal requests
                     `((:client (:arm :emacs :value (:elisp-build "b-test"
                                                     :focus (:arm :focused)
                                                     :instance "emacs-1"
                                                     :pid ,(emacs-pid))))))))))

(ert-deftest zettel-workspace-test-rpc-daemon-stream-sends-the-build-and-focus-on-the-wire ()
  "The encoded WatchDaemon body carries `elispBuild' and `focus' under `emacs'."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((sent nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-stream)
                 (lambda (_conn _method json _on-push _on-close &optional _on-open)
                   (setq sent json) nil))
                ((symbol-function 'zettel-workspace--emacs-focused-p) (lambda (&optional _ws) nil))
                ((symbol-function 'zettel-workspace-editor-instance) (lambda () "emacs-1"))
                ((symbol-function 'zettel-workspace-elisp-build) (lambda () "b-test")))
        ;; Act
        (zettel-workspace-rpc-watch-daemon nil #'ignore #'ignore))
      ;; Assert
      (should (equal sent (format "{\"emacs\":{\"elispBuild\":\"b-test\",\"focus\":{\"unfocused\":{}},\"instance\":{\"value\":\"emacs-1\"},\"process\":{\"pid\":%d}}}" (emacs-pid)))))))

(ert-deftest zettel-workspace-test-rpc-editor-instance-is-stable-within-a-process ()
  "The instance is the same on every call: a reconnect carries it unchanged."
  ;; Act / Assert
  (should (equal (zettel-workspace-editor-instance) (zettel-workspace-editor-instance))))

(ert-deftest zettel-workspace-test-rpc-editor-instance-names-the-process ()
  "The instance names this process, so another Emacs process differs."
  ;; Act / Assert
  (should (string-prefix-p (format "emacs-%d-" (emacs-pid)) (zettel-workspace-editor-instance))))

(ert-deftest zettel-workspace-test-rpc-editor-instance-differs-for-a-later-start ()
  "A process that began at another instant is another Emacs."
  ;; Arrange
  (let ((first (zettel-workspace-editor-instance)))
    ;; Act
    (let ((before-init-time (time-add before-init-time 1)))
      ;; Assert
      (should-not (equal first (zettel-workspace-editor-instance))))))

(ert-deftest zettel-workspace-test-rpc-report-editor-focus-sends-the-focus ()
  "ReportEditorFocus is a unary call carrying the focus arm on the wire."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((sent nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-unary)
                 (lambda (_conn method json &rest _keys) (setq sent (cons method json)) nil)))
        ;; Act
        (zettel-workspace-rpc-report-editor-focus nil '(:focus (:arm :focused))))
      ;; Assert
      (should (equal sent '("ReportEditorFocus" . "{\"focus\":{\"focused\":{}}}"))))))

(ert-deftest zettel-workspace-test-rpc-daemon-stream-without-a-build-never-opens ()
  "An Emacs with no elisp build to report fails loudly and opens nothing."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((opened nil)
          (zettel-workspace--elisp-module-builds nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-stream)
                 (lambda (&rest _args) (setq opened t) nil)))
        ;; Act / Assert
        (should-error (zettel-workspace-rpc-watch-daemon nil #'ignore #'ignore))
        (should-not opened)))))

(ert-deftest zettel-workspace-test-rpc-hands-the-decoded-push-to-on-push ()
  "Each push reaches ON-PUSH decoded, never as raw JSON."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((transport-push nil)
          (seen nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-stream)
                 (lambda (_conn _method _json on-push _on-close &optional _on-open)
                   (setq transport-push on-push) nil))
                ((symbol-function 'zettel-workspace-wire-encode-watch-daemon-request) (lambda (_r) nil))
                ((symbol-function 'zettel-workspace-wire-decode-watch-daemon-response)
                 (lambda (alist) (list :arm :drain-scheduled :value (alist-get 'atMs alist)))))
        (zettel-workspace-rpc-watch-daemon nil (lambda (p) (push p seen)) #'ignore)
        ;; Act
        (funcall transport-push '((atMs . 17))))
      ;; Assert
      (should (equal seen '((:arm :drain-scheduled :value 17)))))))

(ert-deftest zettel-workspace-test-rpc-drops-an-undecodable-push ()
  "A push the codec refuses is dropped; the next sound push still arrives."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((transport-push nil)
          (seen nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-stream)
                 (lambda (_conn _method _json on-push _on-close &optional _on-open)
                   (setq transport-push on-push) nil))
                ((symbol-function 'zettel-workspace-wire-encode-watch-daemon-request) (lambda (_r) nil))
                ((symbol-function 'zettel-workspace-wire-decode-watch-daemon-response)
                 (lambda (alist)
                   (if (alist-get 'bogus alist)
                       (signal 'zettel-workspace-wire-error
                               (list "WatchDaemonResponse" 'bogus 'unknown-field))
                     (list :arm :drain-cancelled :value nil)))))
        (zettel-workspace-rpc-watch-daemon nil (lambda (p) (push p seen)) #'ignore)
        ;; Act
        (funcall transport-push '((bogus . 1)))
        (funcall transport-push '((drainCancelled . nil))))
      ;; Assert
      (should (equal seen '((:arm :drain-cancelled :value nil)))))))

(ert-deftest zettel-workspace-test-rpc-logs-an-undecodable-push-at-error ()
  "A dropped push is recorded at ERROR as `elisp.rpc.push-invalid' with its JSON."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((transport-push nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-stream)
                 (lambda (_conn _method _json on-push _on-close &optional _on-open)
                   (setq transport-push on-push) nil))
                ((symbol-function 'zettel-workspace-wire-encode-watch-daemon-request) (lambda (_r) nil))
                ((symbol-function 'zettel-workspace-wire-decode-watch-daemon-response)
                 (lambda (_a) (signal 'zettel-workspace-wire-error (list "R" 'bogus 'unknown-field)))))
        (zettel-workspace-rpc-watch-daemon nil #'ignore #'ignore)
        ;; Act
        (funcall transport-push '((bogus . 1))))
      ;; Assert
      (should (zettel-workspace-test-rpc--logs-matching 'error "elisp\\.rpc\\.push-invalid"))
      (should (zettel-workspace-test-rpc--logs-matching 'error "bogus")))))

(ert-deftest zettel-workspace-test-rpc-a-signalling-on-push-is-no-invalid-push ()
  "An ON-PUSH that signals is not recorded as `push-invalid': its signal is the
transport's to contain."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((transport-push nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-stream)
                 (lambda (_conn _method _json on-push _on-close &optional _on-open)
                   (setq transport-push on-push) nil))
                ((symbol-function 'zettel-workspace-wire-encode-watch-daemon-request) (lambda (_r) nil))
                ((symbol-function 'zettel-workspace-wire-decode-watch-daemon-response)
                 (lambda (_a) (list :arm :drain-cancelled :value nil))))
        (zettel-workspace-rpc-watch-daemon nil (lambda (_p) (error "no tab")) #'ignore)
        ;; Act
        (should-error (funcall transport-push '((drainCancelled . nil)))))
      ;; Assert
      (should-not (zettel-workspace-test-rpc--logs-matching 'error "elisp\\.rpc\\.push-invalid")))))

;;;; ---- Tests: the one decode guard ----

(ert-deftest zettel-workspace-test-rpc-decode-answers-the-message-in-a-list ()
  "A decoded message comes back as the one element of a list."
  ;; Act / Assert
  (should (equal (zettel-workspace-rpc--decode (lambda (_a) '(:arm :x)) '((x . 1)) #'ignore)
                 '((:arm :x)))))

(ert-deftest zettel-workspace-test-rpc-decode-keeps-a-nil-message-apart-from-a-refusal ()
  "A message that decodes to nil is still a message."
  ;; Act / Assert
  (should (equal (zettel-workspace-rpc--decode (lambda (_a) nil) nil #'ignore) '(nil))))

(ert-deftest zettel-workspace-test-rpc-decode-hands-a-refusal-to-on-invalid ()
  "A codec that signals answers nil and hands its error to ON-INVALID."
  ;; Arrange
  (let ((seen nil))
    ;; Act
    (let ((answer (zettel-workspace-rpc--decode
                   (lambda (_a) (signal 'zettel-workspace-wire-error (list "R" 'bogus 'unknown-field)))
                   '((bogus . 1))
                   (lambda (err) (setq seen err)))))
      ;; Assert
      (should (null answer))
      (should (eq (car seen) 'zettel-workspace-wire-error)))))

(ert-deftest zettel-workspace-test-rpc-every-handover-decodes-through-the-one-guard ()
  "The stream and the unary answer both decode through
`zettel-workspace-rpc--decode'."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((guarded 0) transport-push)
      (cl-letf (((symbol-function 'zettel-workspace-rpc--decode)
                 (lambda (_d _a _on-invalid) (cl-incf guarded) '((:arm :x))))
                ((symbol-function 'zettel-workspace-connect-unary)
                 (lambda (_conn _method _json &rest keys)
                   (funcall (plist-get keys :on-response) nil)))
                ((symbol-function 'zettel-workspace-connect-stream)
                 (lambda (_conn _method _json on-push _on-close &optional _on-open)
                   (setq transport-push on-push) nil))
                ((symbol-function 'zettel-workspace-wire-encode-daemon-health-request) (lambda (_r) nil))
                ((symbol-function 'zettel-workspace-wire-encode-watch-daemon-request) (lambda (_r) nil)))
        ;; Act
        (zettel-workspace-rpc-daemon-health nil nil :on-response #'ignore)
        (zettel-workspace-rpc-watch-daemon nil #'ignore #'ignore)
        (funcall transport-push nil))
      ;; Assert
      (should (= guarded 2)))))

(ert-deftest zettel-workspace-test-rpc-logged-body-carries-a-short-body-whole ()
  "A body within the bound is printed whole."
  ;; Act / Assert
  (should (equal (zettel-workspace-rpc--logged-body '((bogus . 1))) "((bogus . 1))")))

(ert-deftest zettel-workspace-test-rpc-logged-body-carries-a-body-at-the-bound-whole ()
  "A body exactly as long as the bound is printed whole."
  ;; Arrange: a string prints with its two quotes.
  (let ((body (make-string (- zettel-workspace-rpc--logged-body-chars 2) ?x)))
    ;; Act / Assert
    (should (equal (zettel-workspace-rpc--logged-body body) (prin1-to-string body)))))

(ert-deftest zettel-workspace-test-rpc-logged-body-cuts-a-long-body-and-says-how-much ()
  "A body past the bound is cut there and names the characters left out."
  ;; Arrange
  (let* ((body (make-string (+ zettel-workspace-rpc--logged-body-chars 500) ?x))
         ;; Act
         (logged (zettel-workspace-rpc--logged-body body)))
    ;; Assert
    (should (string-prefix-p (substring (prin1-to-string body) 0 zettel-workspace-rpc--logged-body-chars)
                             logged))
    (should (string-suffix-p " [502 more characters not logged]" logged))
    (should (< (length logged) (+ zettel-workspace-rpc--logged-body-chars 60)))))

(ert-deftest zettel-workspace-test-rpc-logs-an-undecodable-push-with-a-bounded-body ()
  "A dropped push far past the bound is recorded with only the head of its JSON."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((transport-push nil)
          (huge (list (cons 'bogus (make-string 200000 ?x)))))
      (cl-letf (((symbol-function 'zettel-workspace-connect-stream)
                 (lambda (_conn _method _json on-push _on-close &optional _on-open)
                   (setq transport-push on-push) nil))
                ((symbol-function 'zettel-workspace-wire-encode-watch-daemon-request) (lambda (_r) nil))
                ((symbol-function 'zettel-workspace-wire-decode-watch-daemon-response)
                 (lambda (_a) (signal 'zettel-workspace-wire-error (list "R" 'bogus 'unknown-field)))))
        (zettel-workspace-rpc-watch-daemon nil #'ignore #'ignore)
        ;; Act
        (funcall transport-push huge))
      ;; Assert
      (let ((records (zettel-workspace-test-rpc--logs-matching 'error "elisp\\.rpc\\.push-invalid")))
        (should (= (length records) 1))
        (should (< (length (cdr (car records))) (+ zettel-workspace-rpc--logged-body-chars 1000)))
        (should (string-match-p "more characters not logged" (cdr (car records))))))))

(ert-deftest zettel-workspace-test-rpc-passes-the-close-vocabulary-through ()
  "ON-CLOSE receives connect.el's vocabulary unchanged: cancelled, ended, error."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((transport-close nil)
          (seen nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-stream)
                 (lambda (_conn _method _json _on-push on-close &optional _on-open)
                   (setq transport-close on-close) nil))
                ((symbol-function 'zettel-workspace-wire-encode-watch-daemon-request) (lambda (_r) nil))
                ((symbol-function 'zettel-workspace-wire-decode-watch-daemon-response) (lambda (_a) nil)))
        (zettel-workspace-rpc-watch-daemon nil #'ignore (lambda (o) (push o seen)))
        ;; Act
        (dolist (outcome '((:cancelled) (:ended) (:error (:kind :transport))))
          (funcall transport-close outcome)))
      ;; Assert
      (should (equal (nreverse seen)
                     '((:cancelled) (:ended) (:error (:kind :transport))))))))


;;;; ---- Tests: stream acceptance pass-through ----

(ert-deftest zettel-workspace-test-rpc-every-stream-passes-on-open-to-the-transport ()
  "ON-OPEN carries no message, so every watcher hands it straight through."
  ;; Arrange
  (let ((accepted nil))
    (zettel-workspace-test-rpc--with-logs
      (dolist (row zettel-workspace-test-rpc--streams)
        (cl-destructuring-bind (method fn encoder decoder) row
          (let ((transport-open nil))
            (cl-letf (((symbol-function 'zettel-workspace-connect-stream)
                       (lambda (_conn _method _json _on-push _on-close &optional on-open)
                         (setq transport-open on-open)))
                      ((symbol-function encoder) (lambda (_request) nil))
                      ((symbol-function decoder) (lambda (_alist) nil)))
              (if (eq fn 'zettel-workspace-rpc-watch-host-workspace)
                  (funcall fn nil '(:id "w1" :dir "/w") #'ignore #'ignore
                           (lambda () (push method accepted)))
                (funcall fn nil #'ignore #'ignore
                         (lambda () (push method accepted))))
              ;; Act
              (should transport-open)
              (funcall transport-open))))))
    ;; Assert
    (should (equal (sort accepted #'string<)
                   (sort (mapcar #'car zettel-workspace-test-rpc--streams) #'string<)))))

(ert-deftest zettel-workspace-test-rpc-omitted-on-open-reaches-the-transport-as-nil ()
  "A caller that wants no acceptance callback must not get a wrapper for one."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((transport-open :unset))
      (cl-letf (((symbol-function 'zettel-workspace-connect-stream)
                 (lambda (_conn _method _json _on-push _on-close &optional on-open)
                   (setq transport-open on-open)))
                ((symbol-function 'zettel-workspace-wire-encode-watch-daemon-request)
                 (lambda (_r) nil))
                ((symbol-function 'zettel-workspace-wire-decode-watch-daemon-response)
                 (lambda (_a) nil)))
        ;; Act
        (zettel-workspace-rpc-watch-daemon nil #'ignore #'ignore))
      ;; Assert
      (should (null transport-open)))))

(ert-deftest zettel-workspace-test-rpc-logs-the-acceptance ()
  "An accepted subscription is on the record before its consumer reacts."
  ;; Arrange
  (zettel-workspace-test-rpc--with-logs
    (let ((transport-open nil))
      (cl-letf (((symbol-function 'zettel-workspace-connect-stream)
                 (lambda (_conn _method _json _on-push _on-close &optional on-open)
                   (setq transport-open on-open)))
                ((symbol-function 'zettel-workspace-wire-encode-watch-daemon-request)
                 (lambda (_r) nil))
                ((symbol-function 'zettel-workspace-wire-decode-watch-daemon-response)
                 (lambda (_a) nil)))
        (zettel-workspace-rpc-watch-daemon nil #'ignore #'ignore #'ignore)
        ;; Act
        (funcall transport-open))
      ;; Assert
      (should (zettel-workspace-test-rpc--logs-matching
               'info "elisp\\.rpc\\.stream-accepted method=\"WatchDaemon\"")))))

(provide 'test-rpc)

;;; test-rpc.el ends here

;;;; ---- Tests: the call gate ----

(ert-deftest zettel-workspace-test-rpc-every-unary-verb-passes-the-call-gate ()
  "Every async unary verb hands its call to host.el's gate, naming its method and
request."
  ;; Arrange
  (let ((gated nil) (sent nil))
    (zettel-workspace-test-rpc--with-logs
      (dolist (row zettel-workspace-test-rpc--verbs)
        (cl-destructuring-bind (method fn encoder decoder) row
          (cl-letf (((symbol-function 'zettel-workspace-host-gate-call)
                     (lambda (_conn gated-method request _send _fail)
                       (push (cons method (list gated-method request)) gated)))
                    ((symbol-function 'zettel-workspace-connect-unary)
                     (lambda (&rest _) (push method sent)))
                    ((symbol-function encoder) (lambda (_request) nil))
                    ((symbol-function decoder) (lambda (_alist) nil)))
            ;; Act
            (funcall fn 'conn (list :workspace (list :id method)))))))
    ;; Assert
    (should (null sent))
    (should (= (length gated) (length zettel-workspace-test-rpc--verbs)))
    (should (cl-every (lambda (entry)
                        (and (equal (car entry) (nth 1 entry))
                             (equal (plist-get (plist-get (nth 2 entry) :workspace) :id) (car entry))))
                      gated))))

(ert-deftest zettel-workspace-test-rpc-a-call-is-sent-on-the-connection-the-gate-names ()
  "The gate may send a held call on another daemon; the transport gets that one."
  ;; Arrange
  (let ((transport-conn nil))
    (zettel-workspace-test-rpc--with-logs
      (cl-letf (((symbol-function 'zettel-workspace-host-gate-call)
                 (lambda (_conn _method _request send _fail) (funcall send 'named-conn)))
                ((symbol-function 'zettel-workspace-connect-unary)
                 (lambda (conn &rest _) (setq transport-conn conn)))
                ((symbol-function 'zettel-workspace-wire-encode-report-user-interaction-request)
                 (lambda (_request) nil)))
        ;; Act
        (zettel-workspace-rpc-report-user-interaction 'asked-conn '(:workspace (:id "w")))))
    ;; Assert
    (should (eq transport-conn 'named-conn))))

(ert-deftest zettel-workspace-test-rpc-a-call-the-gate-fails-answers-on-failure ()
  "A held call the gate cannot send reaches the caller's ON-FAILURE, recorded."
  ;; Arrange
  (let ((failed nil))
    (zettel-workspace-test-rpc--with-logs
      (cl-letf (((symbol-function 'zettel-workspace-host-gate-call)
                 (lambda (_conn _method _request _send fail)
                   (funcall fail (list :kind :transport :message "no daemon"))))
                ((symbol-function 'zettel-workspace-connect-unary)
                 (lambda (&rest _) (error "the transport must not be reached")))
                ((symbol-function 'zettel-workspace-wire-encode-report-user-interaction-request)
                 (lambda (_request) nil)))
        ;; Act
        (zettel-workspace-rpc-report-user-interaction 'conn '(:workspace (:id "w"))
                                              :on-failure (lambda (detail) (setq failed detail))))
      ;; Assert
      (should (equal failed (list :kind :transport :message "no daemon")))
      (should (zettel-workspace-test-rpc--logs-matching 'warn "elisp.rpc.transport-failure")))))
