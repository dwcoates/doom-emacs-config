;;; test-host.el --- ERT tests for agent-repl host.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   AGENT_REPL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-host.el -f ert-run-tests-batch-and-exit
;;
;; The rpc layer is stubbed with functions that invoke their callbacks
;; SYNCHRONOUSLY, so every arm — success, daemon-authored error, transport
;; failure — is exercised deterministically with no process anywhere.  The
;; surfaces host.el calls in other modules (`agent-repl--notification-activate',
;; `agent-repl-frontend-reload-webview', `agent-repl-popup-open') are
;; recorded here rather than invoked for real.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Fixtures ----

(defun agent-repl-test-host--ref (&optional id dir)
  "Return a decoded `WorkspaceRef' plist, echoed verbatim by production."
  (list :id (or id "ws-id-1") :dir (or dir "/tmp/agent-repl-test/ws-1")))

(defun agent-repl-test-host--live (&rest overrides)
  "Return a `HostWorkspace' with a LIVE session, with OVERRIDES on the live arm."
  (let ((live (list :generation (list :value "gen-1")
                    :shim-attached t
                    :vendor-info (list :arm :claude
                                       :value (list :session-id "vendor-1"
                                                    :config-dir "/tmp/cfg"))
                    :backfill (list :arm :done :value nil)
                    :composer (list :arm :open :value nil)
                    :faults nil)))
    (while overrides
      (setq live (plist-put live (pop overrides) (pop overrides))))
    (list :session (list :arm :existing
                         :value (list :id (list :value "session-1")
                                      :standing (list :arm :live :value live)))
          :naming (list :slug nil :title nil))))

(defun agent-repl-test-host--composer (arm)
  "Return a `HostWorkspace' whose live composer oneof is ARM."
  (agent-repl-test-host--live :composer (list :arm arm :value nil)))

(defun agent-repl-test-host--terminal (&optional rehydratable)
  "Return a `HostWorkspace' whose session standing is terminal."
  (list :session (list :arm :existing
                       :value (list :id (list :value "session-1")
                                    :standing (list :arm :terminal
                                                    :value (list :rehydratable
                                                                 (and rehydratable t)))))
        :naming (list :slug nil :title nil)))

(defun agent-repl-test-host--none ()
  "Return a `HostWorkspace' that has never had a session."
  (list :session (list :arm :none :value nil)
        :naming (list :slug nil :title nil)))

;;;; ---- Harness ----

(defvar agent-repl-test-host--streams nil
  "Stubbed host streams, newest first: `(:conn C :ref R :on-push F :on-close F)'.")

(defvar agent-repl-test-host--cancelled nil
  "Stream records cancelled through the transport, newest first.")

(defvar agent-repl-test-host--calls nil
  "Recorded rpc calls, newest first: `(METHOD CONN REQUEST)'.")

(defvar agent-repl-test-host--page-states nil
  "Recorded ReportPageState restatements, newest first: `(METHOD CONN REQUEST)'.")

(defvar agent-repl-test-host--register-answer nil
  "What the stubbed RegisterWorkspace answers; see the harness.")

(defvar agent-repl-test-host--adopt-answer nil
  "What the stubbed AdoptHostWorkspace answers; see the harness.")

(defvar agent-repl-test-host--register-all-answer nil
  "What the stubbed RegisterWorkspaces answers, or nil to derive it.
Nil derives each dir\='s outcome from `agent-repl-test-host--register-answer'
\(`agent-repl-test-host--batch-answer'), so a test steers a lone walk and a
batched one the same way.")

(defun agent-repl-test-host--batch-answer (request)
  "The RegisterWorkspaces answer REQUEST gets, derived from the lone answer.
A success registers every dir with its ref, a refusal refuses every dir,
and a transport failure or a held call is the batch\='s own."
  (or agent-repl-test-host--register-all-answer
      (let ((answer agent-repl-test-host--register-answer))
        (if (not (eq (car answer) :response))
            answer
          (let ((single (cadr answer)))
            (list :response
                  (list :outcomes
                        (mapcar (lambda (dir)
                                  (list :dir dir
                                        :outcome
                                        (pcase (plist-get single :arm)
                                          (:success (list :arm :registered
                                                          :value (plist-get single :value)))
                                          (:error (list :arm :refused
                                                        :value (plist-get single :value)))
                                          (arm (list :arm arm :value nil)))))
                                (plist-get request :dirs)))))))))

(defun agent-repl-test-host--registered-dirs (conn)
  "Every dir registered on CONN, lone or batched, oldest first."
  (apply #'append
         (mapcar (lambda (call)
                   (pcase (car call)
                     ("RegisterWorkspace" (list (plist-get (nth 2 call) :dir)))
                     ("RegisterWorkspaces" (plist-get (nth 2 call) :dirs))))
                 (reverse (cl-remove-if-not (lambda (call) (eq (nth 1 call) conn))
                                            agent-repl-test-host--calls)))))

(defvar agent-repl-test-host--evaluation-answer nil
  "What the stubbed AnswerEditorEvaluation answers; see the harness.")

(defvar agent-repl-test-host--select-answer nil
  "What the stubbed SelectWorkspace answers; see the harness.")

(defvar agent-repl-test-host--interaction-answer nil
  "What the stubbed ReportUserInteraction answers; see the harness.")

(defvar agent-repl-test-host--interaction-standing nil
  "Whether the stubbed roster says an interaction would tell the daemon nothing.")

(defvar agent-repl-test-host--unloading-answer nil
  "What the stubbed ReportPageUnloading answers; see the harness.")

(defvar agent-repl-test-host--page-state-answer nil
  "What the stubbed ReportPageState answers; see the harness.")

(defvar agent-repl-test-host--effects nil
  "W2-B surface calls, newest first: `(NAME . ARGS)'.")

(defvar agent-repl-test-host--current-ws nil
  "What the stubbed `agent-repl--ws-current-name' answers.")

(defvar agent-repl-test-host--logs nil
  "Captured `(LEVEL . TEXT)' log entries, newest first.")

(defvar agent-repl-test-host--successor nil
  "What the stubbed `agent-repl-link-successor' answers.")

(defvar agent-repl-test-host--successor-pending nil
  "What the stubbed `agent-repl-link-successor-pending-p' answers.
Non-nil models the real window the outgoing daemon\='s `transferred'
push routinely lands in: the successor was announced and dialed, but its
`WatchDaemon' has not been accepted yet, so
`agent-repl-link-successor' still answers nil.")

(defvar agent-repl-test-host--walk nil
  "Steps of the adoption walk, newest first: :adopt :reload :cancel :subscribe.")

(defvar agent-repl-test-host--dialled nil
  "Addresses handed to the stubbed dial, newest first.")

(defvar agent-repl-test-host--timers nil
  "Timers this harness intercepted, newest first: (DELAY FN . ARGS).

NO SCHEDULED WORK ESCAPES A SCENARIO.  Two of host.el\='s handover paths
answer a refusal or a transport failure by SCHEDULING the retry rather
than issuing it (`agent-repl-host--on-refused\=',
`agent-repl-host--adopt-onto\='), and a real `run-at-time\=' from a batch
scenario outlives it: the timer fires during whatever LATER test is
inside an `accept-process-output\=', and re-walks an adopt against
globals that scenario has rebound.  Measured: with the adopt\='s transport
failure retrying for real, the full `test-agent-repl.el\=' run failed
`agent-repl-itest-host-fault-kind-name-reaches-the-health-buffer\=' about
one run in three, at an assertion rather than a bound and in 14ms, while
the host suite alone passed every time.  So the harness records the
schedule instead of arming it, and a test that wants the retry walked
calls it itself.")

(defvar agent-repl-test-host--link-up t
  "What the stubbed `agent-repl-link-up-p' answers: an up link by default.")

(defvar agent-repl-test-host--live nil
  "What the stubbed `agent-repl-link-live' answers: the live daemon, or nil.")

(defvar agent-repl-test-host--promotions 0
  "What the stubbed `agent-repl-link-promotions' answers: the promotion epoch.")

(defvar agent-repl-test-host--ending nil
  "The connection the stubbed `agent-repl-link-ending-p' answers as ending, or nil.")

(defvar agent-repl-test-host--dial-accepts t
  "When non-nil the stubbed dial is ACCEPTED at once and answers a conn.
Nil models the real gate: the dial stands but is not accepted yet, so
`agent-repl-link-successor' keeps answering nil.")

(defun agent-repl-test-host--logged-p (level substring)
  "Return non-nil when a LEVEL entry containing SUBSTRING was recorded."
  (seq-some (lambda (entry)
              (and (eq (car entry) level)
                   (string-search substring (cdr entry))))
            agent-repl-test-host--logs))

(defun agent-repl-test-host--answer (answer on-response on-failure)
  "Deliver ANSWER through ON-RESPONSE or ON-FAILURE, synchronously.
ANSWER is `(:response PLIST)' or `(:failure DETAIL)' — the two facts a
unary rpc can produce, which the contract never collapses into one."
  (pcase (car answer)
    (:response (when on-response (funcall on-response (cadr answer))))
    (:failure (when on-failure (funcall on-failure (cadr answer))))
    ;; HELD: the call stays unanswered until the test answers it, in the
    ;; order it chooses (`agent-repl-test-host--answer-held').
    (:held (setq agent-repl-test-host--held
                 (append agent-repl-test-host--held
                         (list (cons on-response on-failure)))))))

(defvar agent-repl-test-host--held nil
  "Unanswered calls under a `(:held)' answer, oldest first, as (ON-RESPONSE . ON-FAILURE).")

(defvar agent-repl-test-host--reapplied 0
  "How many times host.el asked roster.el to re-apply `current'.")

(defun agent-repl-test-host--answer-held (response)
  "Answer the OLDEST held call with RESPONSE (a response plist)."
  (let ((call (pop agent-repl-test-host--held)))
    (funcall (car call) response)))

(defun agent-repl-test-host--select-requests ()
  "The request plists of every SelectWorkspace sent, oldest first."
  (mapcar (lambda (call) (nth 2 call))
          (reverse (cl-remove-if-not (lambda (call) (equal (car call) "SelectWorkspace"))
                                     agent-repl-test-host--calls))))

(defun agent-repl-test-host--select-instants ()
  "The switch instants SelectWorkspace was sent with, oldest first."
  (mapcar (lambda (request) (plist-get request :switch-started-at-ms))
          (agent-repl-test-host--select-requests)))

(defun agent-repl-test-host--selected-ids ()
  "The ref ids SelectWorkspace was sent for, oldest first."
  (mapcar (lambda (request) (plist-get (plist-get request :workspace) :id))
          (agent-repl-test-host--select-requests)))

(defmacro agent-repl-test-host--with-harness (&rest body)
  "Run BODY with host.el's whole world faked and its state reset."
  (declare (indent 0))
  `(let ((agent-repl-host--by-name (make-hash-table :test 'equal))
         (agent-repl-host--select-in-flight nil)
         (agent-repl-host--pending-stream nil)
         (agent-repl-host--select-queued nil)
         (agent-repl-host--confirming nil)
         (agent-repl--recency-walk-landing nil)
         (agent-repl--recency-walk-origin nil)
         (agent-repl-host-last-request nil)
         (agent-repl-host--editor-switches 0)
         (agent-repl-host-automatic-switch nil)
         (agent-repl-roster-following nil)
         (agent-repl-roster-landing-under-selection nil)
         (agent-repl-roster--stream nil)
         (agent-repl-test-host--held nil)
         (agent-repl-test-host--reapplied 0)
         (agent-repl-host-last-selected-id nil)
         (agent-repl-host-reselect-pending nil)
         (agent-repl--eager-open-in-progress nil)
         (agent-repl-host-update-functions nil)
         (agent-repl-test-host--streams nil)
         (agent-repl-test-host--cancelled nil)
         (agent-repl-test-host--calls nil)
         (agent-repl-test-host--page-states nil)
         (agent-repl-test-host--effects nil)
         (agent-repl-test-host--logs nil)
         (agent-repl-test-host--current-ws nil)
         (agent-repl-test-host--successor nil)
         (agent-repl-test-host--successor-pending nil)
         (agent-repl-test-host--walk nil)
         (agent-repl-test-host--dialled nil)
         (agent-repl-test-host--timers nil)
         (agent-repl-test-host--dial-accepts t)
         (agent-repl-test-host--live nil)
         (agent-repl-test-host--link-up t)
         (agent-repl-test-host--ending nil)
         (agent-repl-test-host--promotions 0)
         (agent-repl-link-down-planned nil)
         (agent-repl-host--reattach-tokens 0)
         (agent-repl-link-handover-functions nil)
         (agent-repl-test-host--register-answer
          (list :response (list :arm :success
                                :value (list :workspace (agent-repl-test-host--ref)))))
         (agent-repl-test-host--register-all-answer nil)
         (agent-repl-test-host--select-answer
          (list :response (list :arm :success :value (list :roster-revision 0))))
         (agent-repl-test-host--interaction-answer
          (list :response (list :arm :success :value nil)))
         (agent-repl-test-host--interaction-standing nil)
         (agent-repl-test-host--unloading-answer
          (list :response (list :arm :success :value nil)))
         (agent-repl-test-host--page-state-answer
          (list :response (list :arm :success :value nil)))
         (agent-repl-test-host--adopt-answer
          (list :response (list :arm :success :value nil)))
         (agent-repl-test-host--evaluation-answer
          (list :response (list :arm :success :value nil))))
     (cl-letf (((symbol-function 'agent-repl-link-up-p)
                (lambda () agent-repl-test-host--link-up))
               ((symbol-function 'agent-repl-rpc-register-workspace)
                (lambda (conn request &rest keys)
                  (push (list "RegisterWorkspace" conn request) agent-repl-test-host--calls)
                  (agent-repl-test-host--answer agent-repl-test-host--register-answer
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure))))
               ((symbol-function 'agent-repl-rpc-register-workspaces)
                (lambda (conn request &rest keys)
                  (push (list "RegisterWorkspaces" conn request keys) agent-repl-test-host--calls)
                  (agent-repl-test-host--answer (agent-repl-test-host--batch-answer request)
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure))))
               ((symbol-function 'agent-repl-rpc-select-workspace)
                (lambda (conn request &rest keys)
                  (push (list "SelectWorkspace" conn request) agent-repl-test-host--calls)
                  (agent-repl-test-host--answer agent-repl-test-host--select-answer
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure))))
               ((symbol-function 'agent-repl-rpc-report-user-interaction)
                (lambda (conn request &rest keys)
                  (push (list "ReportUserInteraction" conn request) agent-repl-test-host--calls)
                  (agent-repl-test-host--answer agent-repl-test-host--interaction-answer
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure))))
               ((symbol-function 'agent-repl-roster-interaction-standing-p)
                (lambda (_ws) agent-repl-test-host--interaction-standing))
               ;; THE PAGE STATE IS RESTATED ON EVERY SUBSCRIBE (page-report.el):
               ;; the daemon answers it, and the restatements are kept apart
               ;; from the calls the host's own verbs make.
               ((symbol-function 'agent-repl-rpc-report-page-state)
                (lambda (conn request &rest keys)
                  (push (list "ReportPageState" conn request) agent-repl-test-host--page-states)
                  (funcall (plist-get keys :on-response) '(:arm :success :value nil))))
               ((symbol-function 'agent-repl-rpc-report-page-unloading)
                (lambda (conn request &rest keys)
                  (push (list "ReportPageUnloading" conn request) agent-repl-test-host--calls)
                  (agent-repl-test-host--answer agent-repl-test-host--unloading-answer
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure))))
               ((symbol-function 'agent-repl-rpc-report-page-state)
                (lambda (conn request &rest keys)
                  (push (list "ReportPageState" conn request) agent-repl-test-host--calls)
                  (agent-repl-test-host--answer agent-repl-test-host--page-state-answer
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure))))
               ((symbol-function 'agent-repl-rpc-adopt-host-workspace)
                (lambda (conn request &rest keys)
                  (push (list "AdoptHostWorkspace" conn request) agent-repl-test-host--calls)
                  (push :adopt agent-repl-test-host--walk)
                  (agent-repl-test-host--answer agent-repl-test-host--adopt-answer
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure))))
               ((symbol-function 'agent-repl-rpc-answer-editor-evaluation)
                (lambda (conn request &rest keys)
                  (push (list "AnswerEditorEvaluation" conn request) agent-repl-test-host--calls)
                  (agent-repl-test-host--answer agent-repl-test-host--evaluation-answer
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure))))
               ((symbol-function 'agent-repl-rpc-watch-host-workspace)
                (lambda (conn ref on-push on-close &optional on-open)
                  (push :subscribe agent-repl-test-host--walk)
                  (let ((record (list :conn conn :ref ref
                                      :on-push on-push :on-close on-close
                                      :on-open on-open)))
                    (push record agent-repl-test-host--streams)
                    record)))
               ((symbol-function 'agent-repl-connect-stream-cancel)
                (lambda (stream)
                  (push stream agent-repl-test-host--cancelled)
                  (push :cancel agent-repl-test-host--walk)))
               ((symbol-function 'run-at-time)
                (lambda (delay _repeat fn &rest args)
                  (push (cons delay (cons fn args)) agent-repl-test-host--timers)))
               ((symbol-function 'agent-repl-link-successor)
                (lambda () agent-repl-test-host--successor))
               ((symbol-function 'agent-repl-link-successor-pending-p)
                (lambda () agent-repl-test-host--successor-pending))
               ;; ONE SHARED ADDRESS: the primary link reaches the daemon a
               ;; handover adopts onto, which these tests stand up as
               ;; `agent-repl-test-host--successor'.
               ((symbol-function 'agent-repl-link-primary)
                (lambda () (or agent-repl-test-host--successor agent-repl-test-host--live)))
               ((symbol-function 'agent-repl-link-live)
                (lambda () agent-repl-test-host--live))
               ((symbol-function 'agent-repl-link-promotions)
                (lambda () agent-repl-test-host--promotions))
               ((symbol-function 'agent-repl-link-ending-p)
                (lambda (conn) (and conn (eq conn agent-repl-test-host--ending))))
               ((symbol-function 'agent-repl-link-dial-successor)
                (lambda (address)
                  (push address agent-repl-test-host--dialled)
                  (when agent-repl-test-host--dial-accepts
                    (setq agent-repl-test-host--successor
                          (agent-repl-connect-open address)))
                  agent-repl-test-host--successor))
               ((symbol-function 'agent-repl--ws-put) (lambda (&rest _) nil))
               ((symbol-function 'agent-repl--ws-current-name)
                (lambda () agent-repl-test-host--current-ws))
               ((symbol-function 'agent-repl--notification-activate)
                (lambda (ws) (push (cons :activate ws) agent-repl-test-host--effects)))
               ((symbol-function 'agent-repl-input-focus-for-reply)
                (lambda (ws) (push (cons :focus-for-reply ws) agent-repl-test-host--effects)))
               ((symbol-function 'agent-repl-input-text-highlighted)
                (lambda (ws) (push (cons :text-highlighted ws) agent-repl-test-host--effects)))
               ((symbol-function 'agent-repl-input-compose-entry)
                (lambda (ws label) (push (list :compose-entry ws label) agent-repl-test-host--effects)))
               ((symbol-function 'agent-repl-input-response-question)
                (lambda (ws change) (push (list :response-question ws change) agent-repl-test-host--effects)))
               ((symbol-function 'agent-repl-roster-apply-current)
                (lambda () (cl-incf agent-repl-test-host--reapplied)))
               ((symbol-function 'agent-repl-frontend-reload-webapp)
                (lambda (ws build) (push (list :reload-webapp ws build) agent-repl-test-host--effects)))
               ((symbol-function 'agent-repl-frontend-reload-webview)
                (lambda (ws)
                  ;; The conn is captured AS THE RELOAD SEES IT: frontend.el
                  ;; derives the page URL from it, so the order is the fact
                  ;; under test, not an incidental detail.
                  (push (cons :reload-conn (agent-repl-host-conn ws))
                        agent-repl-test-host--effects)
                  (push (cons :reload ws) agent-repl-test-host--effects)
                  (push :reload agent-repl-test-host--walk)))
               ((symbol-function 'agent-repl-popup-open)
                (lambda (path &optional line)
                  (push (list :popup path line) agent-repl-test-host--effects)))
               ((symbol-function 'agent-repl--emit-log)
                (lambda (_ws fmt &rest args)
                  (push (cons :log (agent-repl-log-site-render fmt args)) agent-repl-test-host--logs)))
               ((symbol-function 'agent-repl--emit-info)
                (lambda (_ws fmt &rest args)
                  (push (cons :info (agent-repl-log-site-render fmt args)) agent-repl-test-host--logs)))
               ((symbol-function 'agent-repl--emit-warn)
                (lambda (_ws fmt &rest args)
                  (push (cons :warn (agent-repl-log-site-render fmt args)) agent-repl-test-host--logs)))
               ((symbol-function 'agent-repl--emit-error)
                (lambda (_ws fmt &rest args)
                  (push (cons :error (agent-repl-log-site-render fmt args)) agent-repl-test-host--logs))))
       ,@body)))

(defun agent-repl-test-host--subscribe (ws &optional conn ref)
  "Subscribe WS on CONN with REF and return the stubbed stream record."
  (agent-repl-host-subscribe (or conn (agent-repl-connect-open "127.0.0.1:9001"))
                             ws (or ref (agent-repl-test-host--ref))))

(defun agent-repl-test-host--push (ws push)
  "Deliver PUSH to WS's stubbed host stream."
  (funcall (plist-get (agent-repl-host-stream ws) :on-push) push))

;;;; ---- Register ----

(ert-deftest agent-repl-test-host-register-sends-the-dir ()
  "The host hands the daemon a PATH; the daemon mints the identity."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      ;; Act
      (agent-repl-host-register conn "/tmp/agent-repl-test/ws-1" #'ignore)
      ;; Assert
      (should (equal (nth 2 (car agent-repl-test-host--calls))
                     '(:dir "/tmp/agent-repl-test/ws-1"))))))

(ert-deftest agent-repl-test-host-register-hands-the-minted-ref-to-the-continuation ()
  "The success arm's `workspace' IS the identity everything later echoes."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001"))
          received)
      ;; Act
      (agent-repl-host-register conn "/tmp/ws" (lambda (ref) (setq received ref)))
      ;; Assert
      (should (equal received (agent-repl-test-host--ref))))))

(ert-deftest agent-repl-test-host-register-error-arm-answers-nil ()
  "A daemon-authored refusal is an ERROR and answers no ref."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001"))
          (received :unset))
      (setq agent-repl-test-host--register-answer
            (list :response (list :arm :error :value nil)))
      ;; Act
      (agent-repl-host-register conn "/tmp/ws" (lambda (ref) (setq received ref)))
      ;; Assert
      (should (null received)))))

(ert-deftest agent-repl-test-host-register-error-arm-is-logged-at-error ()
  "A refusal is never swallowed."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (setq agent-repl-test-host--register-answer
            (list :response (list :arm :error :value nil)))
      ;; Act
      (agent-repl-host-register conn "/tmp/ws" #'ignore)
      ;; Assert
      (should (agent-repl-test-host--logged-p :error "elisp.host.register-refused")))))

(ert-deftest agent-repl-test-host-register-refusal-goes-to-its-owner ()
  "A caller that owns refusals is handed the decoded error, not a nil ref."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001"))
          (refusal '(:cause (:arm :not-a-worktree :value nil)))
          (done :unset)
          received)
      (setq agent-repl-test-host--register-answer
            (list :response (list :arm :error :value refusal)))
      ;; Act
      (agent-repl-host-register conn "/tmp/ws" (lambda (ref) (setq done ref)) nil
                                (lambda (value) (setq received value)))
      ;; Assert
      (should (equal received refusal))
      (should (eq done :unset)))))

(ert-deftest agent-repl-test-host-register-owned-refusal-is-an-answer-at-info ()
  "A refusal its caller reports is an answer: INFO, never ERROR."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (setq agent-repl-test-host--register-answer
            (list :response (list :arm :error :value nil)))
      ;; Act
      (agent-repl-host-register conn "/tmp/ws" #'ignore nil #'ignore)
      ;; Assert
      (should (agent-repl-test-host--logged-p :info "elisp.host.register-refused"))
      (should-not (agent-repl-test-host--logged-p :error "elisp.host.register-refused")))))

(ert-deftest agent-repl-test-host-register-transport-failure-answers-nil ()
  "A transport failure and a daemon error arm are different facts, same outcome."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001"))
          (received :unset))
      (setq agent-repl-test-host--register-answer
            (list :failure (list :kind :transport :message "no route")))
      ;; Act
      (agent-repl-host-register conn "/tmp/ws" (lambda (ref) (setq received ref)))
      ;; Assert
      (should (null received)))))

;;;; ---- Select ----

(ert-deftest agent-repl-test-host-select-echoes-the-ref ()
  "SelectWorkspace carries the daemon-minted ref, never a path."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--calls nil)
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should (equal (nth 2 (car agent-repl-test-host--calls))
                   (list :workspace (agent-repl-test-host--ref))))))

(ert-deftest agent-repl-test-host-select-records-the-last-selected-id ()
  "roster.el compares a daemon-originated `current' change against this."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should (equal agent-repl-host-last-selected-id "ws-id-1"))))

(ert-deftest agent-repl-test-host-select-without-a-ref-sends-nothing ()
  "An unregistered workspace has no identity to select."
  (agent-repl-test-host--with-harness
    ;; Arrange / Act
    (agent-repl-host-select "ws-unknown")
    ;; Assert
    (should (null agent-repl-test-host--calls))))

(ert-deftest agent-repl-test-host-a-background-activation-selects-nothing ()
  "A transiently activated BACKGROUND workspace is not a tab switch.
`agent-repl--call-in-background-workspace' makes a background workspace's
perspective active for the length of a mount; reporting that as a
SelectWorkspace told the daemon the user had chosen a workspace they
never looked at, and the roster push carrying that stamp took the frame
off the one they were standing in."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--current-ws "ws-1"
          agent-repl-test-host--calls nil)
    ;; Act
    (let ((agent-repl--eager-open-in-progress t))
      (agent-repl-host--on-workspace-activated))
    ;; Assert
    (should (null agent-repl-test-host--calls))))

(ert-deftest agent-repl-test-host-an-ordinary-activation-still-selects ()
  "A switch Emacs made on its own is still told to the daemon."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--current-ws "ws-1"
          agent-repl-test-host--calls nil)
    ;; Act
    (let ((agent-repl--eager-open-in-progress nil))
      (agent-repl-host--on-workspace-activated))
    ;; Assert
    (should (equal (car (car agent-repl-test-host--calls)) "SelectWorkspace"))))

(ert-deftest agent-repl-test-host-attaching-inside-a-background-activation-selects-nothing ()
  "The attach's own selection asks the same question and needs the same answer.
`--ws-current-name' answers the perspective active right now, which
during a background mount is the BACKGROUND workspace's."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (let ((agent-repl--eager-open-in-progress t))
      (agent-repl-test-host--subscribe "ws-1"))
    ;; Assert
    (should (null (seq-find (lambda (call) (equal (car call) "SelectWorkspace"))
                            agent-repl-test-host--calls)))))

(ert-deftest agent-repl-test-host-attaching-a-ref-selects-the-current-workspace ()
  "A newly registered workspace activates its perspective BEFORE the daemon
mints its ref, so the activation hook skips for want of one.  Attaching
the ref is when that condition stops holding, and the selection the hook
could not make is made then -- without it the daemon never stamps
`current' and no sidebar row is ever drawn as the selected one."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (agent-repl-test-host--subscribe "ws-1")
    ;; Assert
    (let ((call (assoc "SelectWorkspace" agent-repl-test-host--calls)))
      (should call)
      (should (equal (nth 2 call) (list :workspace (agent-repl-test-host--ref)))))))

(ert-deftest agent-repl-test-host-attaching-a-ref-selects-nothing-in-the-background ()
  "A workspace registered while the user stands somewhere else is NOT the
selection.  Selecting it would move the daemon\='s `current' to a workspace
nobody switched to, and would clear an attention marker the user has not
looked at."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--current-ws "ws-elsewhere")
    ;; Act
    (agent-repl-test-host--subscribe "ws-1")
    ;; Assert
    (should (null (assoc "SelectWorkspace" agent-repl-test-host--calls)))))

;;;; ---- The user's interaction ----

(defun agent-repl-test-host--interactions ()
  "The request of every ReportUserInteraction sent, oldest first."
  (mapcar (lambda (call) (nth 2 call))
          (reverse (cl-remove-if-not (lambda (call) (equal (car call) "ReportUserInteraction"))
                                     agent-repl-test-host--calls))))

;;;; ---- The ref's one writer ----

(defmacro agent-repl-test-host--recording-ws-puts (puts &rest body)
  "Run BODY with every `agent-repl--ws-put' pushed onto PUTS as (WS KEY VALUE)."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'agent-repl--ws-put)
              (lambda (ws key value) (push (list ws key value) ,puts))))
     ,@body))

(ert-deftest agent-repl-test-host-take-ref-writes-the-workspace-plist ()
  "The workspace plist's copy of the ref is written."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((puts nil)
          (ref (agent-repl-test-host--ref "id-1" "/tmp/new")))
      (agent-repl-host--put "ws-1" :ref (agent-repl-test-host--ref "id-1" "/tmp/old"))
      (agent-repl-test-host--recording-ws-puts puts
        ;; Act
        (agent-repl-host-take-ref "ws-1" ref))
      ;; Assert
      (should (member (list "ws-1" :ref ref) puts)))))

(ert-deftest agent-repl-test-host-take-ref-writes-the-host-entry ()
  "A workspace with a host entry answers the new ref from `agent-repl-host-ref'."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((ref (agent-repl-test-host--ref "id-1" "/tmp/new")))
      (agent-repl-host--put "ws-1" :ref (agent-repl-test-host--ref "id-1" "/tmp/old"))
      ;; Act
      (agent-repl-host-take-ref "ws-1" ref)
      ;; Assert
      (should (equal (agent-repl-host-ref "ws-1") ref)))))

(ert-deftest agent-repl-test-host-take-ref-without-an-entry-writes-the-plist ()
  "A workspace with no host entry still gets the ref on its plist."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((puts nil)
          (ref (agent-repl-test-host--ref "id-1" "/tmp/new")))
      (agent-repl-test-host--recording-ws-puts puts
        ;; Act
        (agent-repl-host-take-ref "ws-1" ref))
      ;; Assert
      (should (member (list "ws-1" :ref ref) puts)))))

(ert-deftest agent-repl-test-host-take-ref-without-an-entry-creates-none ()
  "No host entry is conjured: `agent-repl-host-ref' stays nil."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((ref (agent-repl-test-host--ref "id-1" "/tmp/new")))
      ;; Act
      (agent-repl-host-take-ref "ws-1" ref)
      ;; Assert
      (should (null (agent-repl-host-ref "ws-1")))
      (should (null (agent-repl-host--entry "ws-1"))))))

(ert-deftest agent-repl-test-host-take-ref-records-a-changed-dir-at-info ()
  "An entry whose ref moves to another directory is recorded with both directories."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-host--put "ws-1" :ref (agent-repl-test-host--ref "id-1" "/tmp/old"))
    ;; Act
    (agent-repl-host-take-ref "ws-1" (agent-repl-test-host--ref "id-1" "/tmp/new"))
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :info "elisp.host.ref-taken ws=ws-1 id=\"id-1\" dir=\"/tmp/new\" was-dir=\"/tmp/old\""))))

(ert-deftest agent-repl-test-host-take-ref-records-nothing-for-the-same-ref ()
  "Re-taking the ref an entry already holds records nothing."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-host--put "ws-1" :ref (agent-repl-test-host--ref "id-1" "/tmp/same"))
    ;; Act
    (agent-repl-host-take-ref "ws-1" (agent-repl-test-host--ref "id-1" "/tmp/same"))
    ;; Assert
    (should-not (agent-repl-test-host--logged-p :info "elisp.host.ref-taken"))))

;; Two writers of the ref once diverged: a rename's move reached the
;; workspace plist and not the host entry, and an adopt echoed the stale
;; ref (2026-11-25).  A future third writer fails here.
(ert-deftest agent-repl-test-host-interaction-echoes-the-ref-and-the-kind ()
  "ReportUserInteraction carries the daemon-minted ref and the kind it was handed."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--calls nil)
    ;; Act
    (agent-repl-host-report-interaction "ws-1" :composer-typed)
    ;; Assert
    (should (equal (agent-repl-test-host--interactions)
                   (list (list :workspace (agent-repl-test-host--ref) :interaction :composer-typed))))))

(ert-deftest agent-repl-test-host-draft-left-is-sent-though-the-roster-states-the-interaction ()
  "A departure with a draft is sent whatever the roster already says of interactions."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--calls nil
          agent-repl-test-host--interaction-standing t)
    ;; Act
    (agent-repl-host-report-draft-left "ws-1")
    ;; Assert
    (should (equal (agent-repl-test-host--interactions)
                   (list (list :workspace (agent-repl-test-host--ref) :interaction :left-with-draft))))))

(ert-deftest agent-repl-test-host-draft-left-is-sent-while-another-report-is-in-flight ()
  "A typed report in flight does not swallow the departure that follows it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--calls nil
          agent-repl-test-host--interaction-answer '(:held))
    (agent-repl-host-report-interaction "ws-1" :composer-typed)
    ;; Act
    (agent-repl-host-report-draft-left "ws-1")
    ;; Assert
    (should (equal (mapcar (lambda (request) (plist-get request :interaction))
                           (agent-repl-test-host--interactions))
                   '(:composer-typed :left-with-draft)))))

(ert-deftest agent-repl-test-host-draft-left-leaves-the-in-flight-mark-alone ()
  "The departure sets no in-flight mark, so typing reports again right after it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--interaction-answer '(:held))
    ;; Act
    (agent-repl-host-report-draft-left "ws-1")
    ;; Assert
    (should-not (plist-get (agent-repl-host--entry "ws-1") :interaction-in-flight))))

(ert-deftest agent-repl-test-host-draft-left-refusal-is-logged-at-error ()
  "A refused departure report is surfaced at ERROR."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--interaction-answer
          (list :response (list :arm :error :value nil)))
    ;; Act
    (agent-repl-host-report-draft-left "ws-1")
    ;; Assert
    (should (agent-repl-test-host--logged-p :error "elisp.host.interaction-refused"))))

(ert-deftest agent-repl-test-host-departure-with-a-draft-reports-it ()
  "Leaving the current workspace with text in its composer reports the draft."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--calls nil
          agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (cl-letf (((symbol-function 'agent-repl--input-has-draft-p) (lambda (_ws) t)))
      (agent-repl-host--report-draft-on-departure))
    ;; Assert
    (should (equal (mapcar (lambda (request) (plist-get request :interaction))
                           (agent-repl-test-host--interactions))
                   '(:left-with-draft)))))

(ert-deftest agent-repl-test-host-departure-without-a-draft-reports-nothing ()
  "Leaving a workspace whose composer holds no text tells the daemon nothing."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--calls nil
          agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (cl-letf (((symbol-function 'agent-repl--input-has-draft-p) (lambda (_ws) nil)))
      (agent-repl-host--report-draft-on-departure))
    ;; Assert
    (should-not (agent-repl-test-host--interactions))))

(ert-deftest agent-repl-test-host-departure-during-an-eager-open-reports-nothing ()
  "A transient background activation is no departure, whatever the composer holds."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--calls nil
          agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (let ((agent-repl--eager-open-in-progress t))
      (cl-letf (((symbol-function 'agent-repl--input-has-draft-p) (lambda (_ws) t)))
        (agent-repl-host--report-draft-on-departure)))
    ;; Assert
    (should-not (agent-repl-test-host--interactions))))

(ert-deftest agent-repl-test-host-departure-from-no-workspace-reports-nothing ()
  "A perspective that is no agent-repl workspace has no draft to leave."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--calls nil
          agent-repl-test-host--current-ws nil)
    ;; Act
    (cl-letf (((symbol-function 'agent-repl--input-has-draft-p) (lambda (_ws) t)))
      (agent-repl-host--report-draft-on-departure))
    ;; Assert
    (should-not (agent-repl-test-host--interactions))))

(ert-deftest agent-repl-test-host-interaction-the-roster-already-states-is-not-sent ()
  "A viewed workspace that is already the newest tells the daemon nothing new."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--calls nil
          agent-repl-test-host--interaction-standing t)
    ;; Act
    (agent-repl-host-report-interaction "ws-1" :composer-typed)
    ;; Assert
    (should-not (agent-repl-test-host--interactions))))

(ert-deftest agent-repl-test-host-interaction-in-flight-drops-the-next ()
  "One report is in flight per workspace: another meanwhile is the same news."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--calls nil
          agent-repl-test-host--interaction-answer '(:held))
    (agent-repl-host-report-interaction "ws-1" :composer-typed)
    ;; Act
    (agent-repl-host-report-interaction "ws-1" :feed-navigated)
    ;; Assert
    (should (= (length (agent-repl-test-host--interactions)) 1))))

(ert-deftest agent-repl-test-host-interaction-answer-frees-the-next-report ()
  "Once the report in flight is answered, the next interaction is sent."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--calls nil
          agent-repl-test-host--interaction-answer '(:held))
    (agent-repl-host-report-interaction "ws-1" :composer-typed)
    (agent-repl-test-host--answer-held (list :arm :success :value nil))
    ;; Act
    (agent-repl-host-report-interaction "ws-1" :feed-navigated)
    ;; Assert
    (should (= (length (agent-repl-test-host--interactions)) 2))))

(ert-deftest agent-repl-test-host-interaction-refusal-is-logged-and-frees-the-next-report ()
  "A refused report is surfaced at ERROR, and the next report is sent, not held forever."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--calls nil
          agent-repl-test-host--interaction-answer
          (list :response (list :arm :error :value nil)))
    (agent-repl-host-report-interaction "ws-1" :composer-typed)
    ;; Act
    (agent-repl-host-report-interaction "ws-1" :composer-typed)
    ;; Assert
    (should (agent-repl-test-host--logged-p :error "elisp.host.interaction-refused"))
    (should (= (length (agent-repl-test-host--interactions)) 2))))

(ert-deftest agent-repl-test-host-interaction-transport-failure-is-logged-at-error ()
  "A report that never lands is recorded; there is no local state to undo."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--interaction-answer
          (list :failure (list :kind :transport :message "no route")))
    ;; Act
    (agent-repl-host-report-interaction "ws-1" :composer-typed)
    ;; Assert
    (should (agent-repl-test-host--logged-p :error "elisp.host.interaction-failed"))
    (should-not (plist-get (agent-repl-host--entry "ws-1") :interaction-in-flight))))

(ert-deftest agent-repl-test-host-interaction-without-a-ref-sends-nothing ()
  "An unregistered workspace has no row to view, and holds nothing back."
  (agent-repl-test-host--with-harness
    ;; Act
    (agent-repl-host-report-interaction "ws-unknown" :composer-typed)
    ;; Assert
    (should (null agent-repl-test-host--calls))
    (should (null (plist-get (agent-repl-host--entry "ws-unknown") :interaction-in-flight)))))

(ert-deftest agent-repl-test-host-interaction-with-the-walks-landing-ends-the-walk ()
  "The user acting on the workspace a recency walk stands on stops the walk there."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl--recency-walk-landing "ws-1"
          agent-repl--recency-walk-origin "ws-2")
    ;; Act
    (agent-repl-host-report-interaction "ws-1" :composer-typed)
    ;; Assert
    (should-not agent-repl--recency-walk-landing)
    (should-not agent-repl--recency-walk-origin)))

;;;; ---- The workspace-subject verbs' one sender ----

(ert-deftest agent-repl-test-host-subject-verb-skip-records-its-reason ()
  "A workspace with no ref is not sent, records why, and runs ON-NOT-SENT."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let (not-sent)
      ;; Act
      (let ((sent (agent-repl-host--send-subject-verb
                   "ws-unknown" "some-verb" #'agent-repl-rpc-report-page-unloading
                   #'ignore (lambda () (setq not-sent t)))))
        ;; Assert
        (should (equal (list sent not-sent) '(nil t)))
        (should (null agent-repl-test-host--calls))))))

(ert-deftest agent-repl-test-host-subject-verb-success-runs-on-success-alone ()
  "A success answer runs ON-SUCCESS and never ON-NOT-SENT."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (let (ran)
      ;; Act
      (agent-repl-host--send-subject-verb
       "ws-1" "some-verb" #'agent-repl-rpc-report-page-unloading
       (lambda () (push 'success ran)) (lambda () (push 'not-sent ran)))
      ;; Assert
      (should (equal ran '(success))))))

(ert-deftest agent-repl-test-host-every-subject-verb-shares-the-one-sender ()
  "ReportUserInteraction and ReportPageUnloading both send through the one sender.
A hand-rolled copy of either would not be recorded here."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let (ops)
      (cl-letf (((symbol-function 'agent-repl-host--send-subject-verb)
                 (lambda (_ws op &rest _) (push op ops) t)))
        ;; Act
        (agent-repl-host-report-interaction "ws-1" :composer-typed)
        (agent-repl-host-report-page-unloading "ws-1" #'ignore #'ignore))
      ;; Assert
      (should (equal (reverse ops) '("interaction" "page-unloading"))))))

;;;; ---- Report page unloading ----

(defun agent-repl-test-host--report-unloading (ws)
  "Report WS\='s page unloading; answer which callback ran: `reported' or `kept'."
  (let (outcome)
    (agent-repl-host-report-page-unloading
     ws (lambda () (setq outcome 'reported)) (lambda () (setq outcome 'kept)))
    outcome))

(ert-deftest agent-repl-test-host-page-unloading-echoes-the-ref ()
  "ReportPageUnloading carries the daemon-minted ref, and success lets the unload run."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--calls nil)
    ;; Act
    (let ((outcome (agent-repl-test-host--report-unloading "ws-1")))
      ;; Assert
      (should (eq outcome 'reported))
      (should (equal (car agent-repl-test-host--calls)
                     (list "ReportPageUnloading"
                           (nth 1 (car agent-repl-test-host--calls))
                           (list :workspace (agent-repl-test-host--ref))))))))

(ert-deftest agent-repl-test-host-page-unloading-without-a-ref-keeps-the-page ()
  "An unregistered workspace is not reported, and its page stays loaded."
  (agent-repl-test-host--with-harness
    ;; Arrange / Act
    (let ((outcome (agent-repl-test-host--report-unloading "ws-unknown")))
      ;; Assert
      (should (eq outcome 'kept))
      (should (null agent-repl-test-host--calls)))))

(ert-deftest agent-repl-test-host-page-unloading-refusal-keeps-the-page ()
  "A refused report is surfaced, never swallowed, and keeps the page loaded."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--unloading-answer
          (list :response (list :arm :error :value nil)))
    ;; Act
    (let ((outcome (agent-repl-test-host--report-unloading "ws-1")))
      ;; Assert
      (should (eq outcome 'kept))
      (should (agent-repl-test-host--logged-p :error "elisp.host.page-unloading-refused")))))

(ert-deftest agent-repl-test-host-page-unloading-transport-failure-keeps-the-page ()
  "A report that never lands is recorded at ERROR and keeps the page loaded."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--unloading-answer
          (list :failure (list :kind :transport :message "no route")))
    ;; Act
    (let ((outcome (agent-repl-test-host--report-unloading "ws-1")))
      ;; Assert
      (should (eq outcome 'kept))
      (should (agent-repl-test-host--logged-p :error "elisp.host.page-unloading-failed")))))

(ert-deftest agent-repl-test-host-page-unloading-unknown-arm-keeps-the-page ()
  "An arm the verb does not know is an ERROR and keeps the page loaded."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--unloading-answer
          (list :response (list :arm :mystery :value nil)))
    ;; Act
    (let ((outcome (agent-repl-test-host--report-unloading "ws-1")))
      ;; Assert
      (should (eq outcome 'kept))
      (should (agent-repl-test-host--logged-p :error "elisp.host.page-unloading-unknown-arm")))))

(defun agent-repl-test-host--standing-down-answer ()
  "The daemon's answer to a select while it is standing down."
  (list :response (list :arm :error
                        :value (list :cause (list :arm :standing-down :value nil)))))

(ert-deftest agent-repl-test-host-select-standing-down-is-logged-at-info ()
  "A leaving daemon's answer is an expected one, recorded at INFO."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--select-answer (agent-repl-test-host--standing-down-answer))
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.select-standing-down id=\"ws-id-1\""))))

(ert-deftest agent-repl-test-host-select-standing-down-reports-no-refusal ()
  "No ERROR is recorded for a select a leaving daemon answered."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--select-answer (agent-repl-test-host--standing-down-answer))
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should-not (cl-find-if (lambda (entry) (eq (car entry) :error))
                            agent-repl-test-host--logs))))

(ert-deftest agent-repl-test-host-select-standing-down-records-the-selection ()
  "The leaving daemon stamped the selection, so Emacs records it as its own."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--select-answer (agent-repl-test-host--standing-down-answer))
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should (equal agent-repl-host-last-selected-id "ws-id-1"))))

(ert-deftest agent-repl-test-host-select-standing-down-settles-as-standing-down ()
  "The caller holding state on the selection hears the leaving daemon's answer."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--select-answer (agent-repl-test-host--standing-down-answer))
    (let ((outcome nil))
      ;; Act
      (agent-repl-host-select "ws-1" (lambda (o) (setq outcome o)))
      ;; Assert
      (should (eq outcome :standing-down)))))

(ert-deftest agent-repl-test-host-select-refusal-is-logged-at-error ()
  "A refused selection is surfaced, never swallowed."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--select-answer
          (list :response (list :arm :error :value nil)))
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should (agent-repl-test-host--logged-p :error "elisp.host.select-refused"))))

(ert-deftest agent-repl-test-host-select-refusal-does-not-record-the-id ()
  "A refusal is the daemon saying it stamped nothing as `current'."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--select-answer
          (list :response (list :arm :error
                                :value (list :cause (list :arm :unknown-workspace
                                                          :value nil)))))
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should (null agent-repl-host-last-selected-id))))

(ert-deftest agent-repl-test-host-select-transport-failure-records-the-selection-to-reassert ()
  "Nobody answering leaves the user's choice standing, even with the link
still up as the failure lands: the next link-up re-asserts it, so the
order of the failure and the link-down edge decides nothing (2026-10-07)."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--select-answer
          (list :failure (list :kind :transport :message "no route")))
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should (equal agent-repl-host-last-selected-id "ws-id-1"))))

(ert-deftest agent-repl-test-host-select-transport-failure-with-the-link-up-is-logged-at-error ()
  "With the link up, a select nobody answered is the error it is."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--select-answer
          (list :failure (list :kind :transport :message "no route")))
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should (agent-repl-test-host--logged-p :error "elisp.host.select-failed id=\"ws-id-1\""))))

(defun agent-repl-test-host--select-failing-as-the-daemon-goes ()
  "Arrange a select whose daemon goes away under it: the link is down as
the transport failure lands."
  (agent-repl-test-host--subscribe "ws-1")
  (setq agent-repl-test-host--link-up nil)
  (setq agent-repl-test-host--select-answer
        (list :failure (list :kind :http :code "unavailable" :status 503
                             :message "the daemon is shutting down"))))

(ert-deftest agent-repl-test-host-select-failing-as-the-daemon-goes-records-the-selection ()
  "The user's choice is carried to the next daemon, as a standing-down
answer's is: the link-up re-asserts it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--select-failing-as-the-daemon-goes)
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should (equal agent-repl-host-last-selected-id "ws-id-1"))))

(ert-deftest agent-repl-test-host-select-failing-as-the-daemon-goes-settles-as-standing-down ()
  "Its caller hears the same outcome a leaving daemon's answer gives."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--select-failing-as-the-daemon-goes)
    (let ((outcome nil))
      ;; Act
      (agent-repl-host-select "ws-1" (lambda (o) (setq outcome o)))
      ;; Assert
      (should (eq outcome :standing-down)))))

(ert-deftest agent-repl-test-host-select-failing-as-the-daemon-goes-is-logged-at-info ()
  "An expected loss, recorded at INFO with the failure's detail, and no ERROR."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--select-failing-as-the-daemon-goes)
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.select-daemon-gone id=\"ws-id-1\""))
    (should-not (cl-find-if (lambda (entry) (eq (car entry) :error))
                            agent-repl-test-host--logs))))

(defun agent-repl-test-host--drop-every-connection ()
  "Leave every subscribed workspace with no connection, as a link-down does."
  (maphash (lambda (ws _) (agent-repl-host--put ws :conn nil)) agent-repl-host--by-name))

(ert-deftest agent-repl-test-host-select-with-no-connection-records-the-selection ()
  "A select with no daemon to send it to is still the user's: the next
link-up re-asserts it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--drop-every-connection)
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should (equal agent-repl-host-last-selected-id "ws-id-1"))))

(ert-deftest agent-repl-test-host-select-with-no-connection-sends-nothing ()
  "No SelectWorkspace goes out with no connection to carry it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--drop-every-connection)
    (setq agent-repl-test-host--calls nil)
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should (null (agent-repl-test-host--selected-ids)))))

(ert-deftest agent-repl-test-host-select-with-no-connection-settles-as-standing-down ()
  "Its caller is settled as a leaving daemon's answer settles it, so a
re-assertion waiting on it lets go."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--drop-every-connection)
    (let ((outcome nil))
      ;; Act
      (agent-repl-host-select "ws-1" (lambda (o) (setq outcome o)))
      ;; Assert
      (should (eq outcome :standing-down)))))

(ert-deftest agent-repl-test-host-select-with-no-connection-is-logged-at-info ()
  "An expected deferral, recorded at INFO with the id, and no WARN."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--drop-every-connection)
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :info "elisp.host.select-deferred id=\"ws-id-1\" reason=no-connection reassert=next-link-up"))
    (should-not (cl-find-if (lambda (entry) (eq (car entry) :warn))
                            agent-repl-test-host--logs))))

(ert-deftest agent-repl-test-host-a-queued-selection-outlives-the-link-going-down ()
  "The user's newest choice is the one re-asserted: a selection queued
behind one a leaving daemon answers is recorded once the queue drains onto
a dead link, not lost to the older one (2026-10-14)."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-host-select "ws-1")
    (agent-repl-host-select "ws-2")
    (agent-repl-test-host--drop-every-connection)
    ;; Act
    (agent-repl-test-host--answer-held (plist-get (agent-repl-test-host--standing-down-answer) :response))
    ;; Assert
    (should (equal agent-repl-host-last-selected-id "ws-id-2"))))

;;;; ---- Select: one at a time, the last press wins ----

(defconst agent-repl-test-host--success '(:arm :success :value (:roster-revision 0))
  "A SelectWorkspace success answer.")

(defun agent-repl-test-host--subscribe-three ()
  "Subscribe ws-1, ws-2 and ws-3, each with its own ref id."
  (dolist (n '(1 2 3))
    (agent-repl-test-host--subscribe
     (format "ws-%d" n) nil
     (agent-repl-test-host--ref (format "ws-id-%d" n) (format "/tmp/ws-%d" n))))
  (setq agent-repl-test-host--calls nil
        agent-repl-test-host--select-answer '(:held)))

(ert-deftest agent-repl-test-host-rapid-requests-send-only-the-first-at-once ()
  "Three presses before any answer put ONE SelectWorkspace on the wire."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    ;; Act
    (agent-repl-host-request-switch "ws-1" 'cycle)
    (agent-repl-host-request-switch "ws-2" 'cycle)
    (agent-repl-host-request-switch "ws-3" 'cycle)
    ;; Assert
    (should (equal (agent-repl-test-host--selected-ids) '("ws-id-1")))))

(ert-deftest agent-repl-test-host-rapid-requests-end-on-the-last-press ()
  "Rapid presses reach the daemon in order and the LAST press is the last
selection sent; a press already passed over is never sent at all."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-host-request-switch "ws-1" 'cycle)
    (agent-repl-host-request-switch "ws-2" 'cycle)
    (agent-repl-host-request-switch "ws-3" 'cycle)
    ;; Act
    (agent-repl-test-host--answer-held agent-repl-test-host--success)
    (agent-repl-test-host--answer-held agent-repl-test-host--success)
    ;; Assert
    (should (equal (agent-repl-test-host--selected-ids) '("ws-id-1" "ws-id-3")))))

(ert-deftest agent-repl-test-host-a-replaced-queued-selection-settles-superseded ()
  "The caller of a selection replaced before it was sent is told so."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((outcome nil))
      (agent-repl-test-host--subscribe-three)
      (agent-repl-host-select "ws-1")
      (agent-repl-host-select "ws-2" (lambda (o) (setq outcome o)))
      ;; Act
      (agent-repl-host-select "ws-3")
      ;; Assert
      (should (eq outcome :superseded)))))

(ert-deftest agent-repl-test-host-pending-selection-is-the-newest-queued ()
  "With one in flight and one queued, the queued one is the newest request."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    ;; Act
    (agent-repl-host-select "ws-1")
    (agent-repl-host-select "ws-2")
    ;; Assert
    (should (equal (agent-repl-host-pending-selection) "ws-2"))))

(ert-deftest agent-repl-test-host-streamed-workspaces-are-those-whose-stream-stands ()
  "Only the workspaces whose host stream stands are streamed."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-host--put "alpha" :stream 'stream-alpha)
    (agent-repl-host--put "beta" :ref '(:id "id-beta"))
    (agent-repl-host--put "gamma" :stream nil)
    ;; Act / Assert
    (should (equal (agent-repl-host-streamed-workspaces) '("alpha")))))

(ert-deftest agent-repl-test-host-no-workspace-is-streamed-with-none-held ()
  "With no workspace held, none is streamed."
  (agent-repl-test-host--with-harness
    ;; Act / Assert
    (should-not (agent-repl-host-streamed-workspaces))))

(ert-deftest agent-repl-test-host-a-selection-is-tagged-with-the-standing-roster-stream ()
  "Every request records the roster stream it was made on."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (setq agent-repl-roster--stream 'stream-1)
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should (eq agent-repl-host--pending-stream 'stream-1))))

(ert-deftest agent-repl-test-host-a-queued-selection-is-tagged-with-its-own-stream ()
  "A request queued on a later stream than the one in flight names the later
stream, since the queued one is the pending selection."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (setq agent-repl-roster--stream 'stream-1)
    (agent-repl-host-select "ws-1")
    (setq agent-repl-roster--stream 'stream-2)
    ;; Act
    (agent-repl-host-select "ws-2")
    ;; Assert
    (should (eq agent-repl-host--pending-stream 'stream-2))))

(ert-deftest agent-repl-test-host-a-pending-selection-on-its-own-stream-is-answered ()
  "The pending selection is the standing stream's when it was made on it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (setq agent-repl-roster--stream 'stream-1)
    (agent-repl-host-select "ws-1")
    ;; Act
    (let ((ref (agent-repl-host-pending-selection-ref-on 'stream-1)))
      ;; Assert
      (should (equal ref (agent-repl-host-ref "ws-1"))))))

(ert-deftest agent-repl-test-host-a-pending-selection-outlives-no-stream ()
  "A selection made on a stream since replaced is not that stream's."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (setq agent-repl-roster--stream 'stream-1)
    (agent-repl-host-select "ws-1")
    ;; Act
    (let ((ref (agent-repl-host-pending-selection-ref-on 'stream-2)))
      ;; Assert
      (should (null ref)))))

(ert-deftest agent-repl-test-host-no-stream-holds-a-pending-selection ()
  "With no roster stream standing, nothing pending defers anything."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-host-select "ws-1")
    ;; Act
    (let ((ref (agent-repl-host-pending-selection-ref-on nil)))
      ;; Assert
      (should (null ref)))))

(ert-deftest agent-repl-test-host-pending-selection-is-the-one-in-flight ()
  "With nothing queued, the selection in flight is the pending one."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should (equal (agent-repl-host-pending-selection) "ws-1"))))

(ert-deftest agent-repl-test-host-pending-selection-clears-once-the-answered-roster-is-held ()
  "Once every selection is answered AND the roster carrying it is held,
nothing is pending; between the two the answered one still is."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-host-select "ws-1")
    (agent-repl-test-host--answer-held agent-repl-test-host--success)
    (should (equal (agent-repl-host-pending-selection) "ws-1"))
    ;; Act
    (agent-repl-host-release-confirmed 0)
    ;; Assert
    (should (null (agent-repl-host-pending-selection)))))

(ert-deftest agent-repl-test-host-the-last-answer-re-applies-the-roster ()
  "When nothing is left pending the roster's `current' is judged again,
so a push deferred behind the request is obeyed: the last push wins."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-host-select "ws-1")
    ;; Act
    (agent-repl-test-host--answer-held agent-repl-test-host--success)
    ;; Assert
    (should (= agent-repl-test-host--reapplied 1))))

(ert-deftest agent-repl-test-host-an-answer-with-a-queued-selection-does-not-re-apply ()
  "While a queued selection is still to be sent, nothing is re-applied yet."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-host-select "ws-1")
    (agent-repl-host-select "ws-2")
    ;; Act
    (agent-repl-test-host--answer-held agent-repl-test-host--success)
    ;; Assert
    (should (= agent-repl-test-host--reapplied 0))))

(ert-deftest agent-repl-test-host-a-refused-selection-re-applies-the-roster ()
  "A refusal stamped nothing, so the frame must follow whatever the roster
says now rather than wait for a push that will never come."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-host-select "ws-1")
    ;; Act
    (agent-repl-test-host--answer-held '(:arm :error :value nil))
    ;; Assert
    (should (= agent-repl-test-host--reapplied 1))))

(ert-deftest agent-repl-test-host-a-failed-selection-releases-the-slot ()
  "A transport failure answers the call too, so the next one is sent."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (setq agent-repl-test-host--select-answer
          (list :failure (list :kind :transport :message "no route")))
    (agent-repl-host-select "ws-1")
    ;; Act
    (agent-repl-host-select "ws-2")
    ;; Assert
    (should (equal (agent-repl-test-host--selected-ids) '("ws-id-1" "ws-id-2")))))

(ert-deftest agent-repl-test-host-an-unsent-selection-releases-the-slot ()
  "A call that signals before going out leaves no selection in flight."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (cl-letf (((symbol-function 'agent-repl-rpc-select-workspace)
               (lambda (&rest _) (error "socket refused"))))
      ;; Act
      (ignore-errors (agent-repl-host-select "ws-1")))
    ;; Assert
    (should (null agent-repl-host--select-in-flight))))

(ert-deftest agent-repl-test-host-an-unsent-selection-signals ()
  "The error of a call that never went out reaches the caller."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (cl-letf (((symbol-function 'agent-repl-rpc-select-workspace)
               (lambda (&rest _) (error "socket refused"))))
      ;; Act / Assert
      (should-error (agent-repl-host-select "ws-1")))))

;;;; ---- Request a switch ----

(defun agent-repl-test-host--selected-keeps ()
  "The `:keep-selection-history' of each SelectWorkspace sent, oldest first."
  (mapcar (lambda (request) (plist-get request :keep-selection-history))
          (agent-repl-test-host--select-requests)))

(ert-deftest agent-repl-test-host-select-requests-are-oldest-first-and-selects-only ()
  "The shared reader keeps only SelectWorkspace calls, in the order sent."
  ;; Arrange
  (let ((agent-repl-test-host--calls
         (list (list "SelectWorkspace" nil '(:workspace (:id "b")))
               (list "ReportUserInteraction" nil '(:workspace (:id "x")))
               (list "SelectWorkspace" nil '(:workspace (:id "a"))))))
    ;; Act / Assert
    (should (equal (agent-repl-test-host--select-requests)
                   '((:workspace (:id "a")) (:workspace (:id "b")))))
    (should (equal (agent-repl-test-host--selected-ids) '("a" "b")))))

(ert-deftest agent-repl-test-host-a-recency-walk-request-keeps-the-selection-history ()
  "A `recency-walk' step asks the daemon to leave the last-selected instant."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    ;; Act
    (agent-repl-host-request-switch "ws-2" 'recency-walk)
    ;; Assert
    (should (equal (agent-repl-test-host--selected-keeps) '(t)))))

(ert-deftest agent-repl-test-host-a-chosen-request-records-the-selection-history ()
  "Every other trigger is a choice, so the daemon stamps the instant."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    ;; Act
    (agent-repl-host-request-switch "ws-2" 'cycle)
    ;; Assert
    (should (equal (agent-repl-test-host--selected-keeps) '(nil)))))

(ert-deftest agent-repl-test-host-a-recency-walk-request-marks-its-landing ()
  "The walk's target is marked before the frame moves, so its activation is no visit."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (let ((seen :unset))
      (cl-letf (((symbol-function 'agent-repl-host--move-on-request)
                 (lambda (_ws _shown) (setq seen agent-repl--recency-walk-landing))))
        ;; Act
        (agent-repl-host-request-switch "ws-2" 'recency-walk))
      ;; Assert
      (should (equal seen "ws-2"))
      (should (equal agent-repl--recency-walk-landing "ws-2")))))

(ert-deftest agent-repl-test-host-a-chosen-request-ends-the-walk ()
  "Any other trigger clears the walk's landing mark."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (setq agent-repl--recency-walk-landing "ws-1")
    ;; Act
    (agent-repl-host-request-switch "ws-2" 'slot)
    ;; Assert
    (should-not agent-repl--recency-walk-landing)))

(ert-deftest agent-repl-test-host-a-walks-first-step-records-its-origin ()
  "The walk's first step records the workspace shown as the walk's origin."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (setq agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (agent-repl-host-request-switch "ws-2" 'recency-walk)
    ;; Assert
    (should (equal agent-repl--recency-walk-origin "ws-1"))))

(ert-deftest agent-repl-test-host-a-walk-step-keeps-the-origin ()
  "A further walk step moves the landing on and keeps the walk's origin."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (setq agent-repl--recency-walk-landing "ws-2"
          agent-repl--recency-walk-origin "ws-3")
    ;; Act
    (agent-repl-host-request-switch "ws-1" 'recency-walk)
    ;; Assert
    (should (equal agent-repl--recency-walk-origin "ws-3"))
    (should (equal agent-repl--recency-walk-landing "ws-1"))))

(ert-deftest agent-repl-test-host-a-chosen-request-clears-the-walks-origin ()
  "A choice ends the walk, its origin with its landing."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (setq agent-repl--recency-walk-landing "ws-1"
          agent-repl--recency-walk-origin "ws-3")
    ;; Act
    (agent-repl-host-request-switch "ws-2" 'slot)
    ;; Assert
    (should-not agent-repl--recency-walk-origin)))

(ert-deftest agent-repl-test-host-a-queued-walk-step-keeps-the-history-when-sent ()
  "A walk step queued behind one in flight is sent with its own keep flag."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-host-request-switch "ws-1" 'cycle)
    (agent-repl-host-request-switch "ws-3" 'recency-walk)
    ;; Act
    (agent-repl-test-host--answer-held agent-repl-test-host--success)
    ;; Assert
    (should (equal (agent-repl-test-host--selected-ids) '("ws-id-1" "ws-id-3")))
    (should (equal (agent-repl-test-host--selected-keeps) '(nil t)))))

(ert-deftest agent-repl-test-host-select-records-its-keep-flag ()
  "The send record names whether the select keeps the history."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (setq agent-repl-test-host--logs nil)
    ;; Act
    (agent-repl-host-select "ws-2" nil t)
    ;; Assert
    (should (cl-some (lambda (line) (string-match-p "elisp.host.select id=.*ws-id-2.* keep-history=t" line))
                     (mapcar (lambda (l) (if (stringp l) l (format "%S" l))) agent-repl-test-host--logs)))))


(ert-deftest agent-repl-test-host-a-request-sends-select-workspace ()
  "A switch request is a SelectWorkspace for the workspace's ref."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    ;; Act
    (agent-repl-host-request-switch "ws-2" 'slot)
    ;; Assert
    (should (equal (agent-repl-test-host--selected-ids) '("ws-id-2")))))

(ert-deftest agent-repl-test-host-a-request-is-remembered-for-the-follow-record ()
  "The newest request names its workspace, for the follow's latency field."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    ;; Act
    (agent-repl-host-request-switch "ws-2" 'slot)
    ;; Assert
    (should (equal (car agent-repl-host-last-request) "ws-2"))))

(ert-deftest agent-repl-test-host-a-request-is-recorded-at-info ()
  "The user's request is durable, naming its target and its trigger."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (setq agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (agent-repl-host-request-switch "ws-2" 'slot)
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :info "elisp.host.switch-requested ws=ws-2 id=ws-id-2 held=t trigger=slot shown=ws-1 pending=none"))))

(ert-deftest agent-repl-test-host-a-request-moves-no-frame ()
  "A request never switches the frame itself."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((switched nil))
      (agent-repl-test-host--subscribe-three)
      (cl-letf (((symbol-function 'agent-repl--ws-switch)
                 (lambda (ws &rest _) (setq switched ws))))
        ;; Act
        (agent-repl-host-request-switch "ws-2" 'slot))
      ;; Assert
      (should (null switched)))))

(ert-deftest agent-repl-test-host-a-request-without-a-ref-warns ()
  "A switch the user asked for that cannot be sent is reported, not dropped."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (cl-letf (((symbol-function 'message) (lambda (&rest _) nil)))
      ;; Act
      (agent-repl-host-request-switch "ws-unknown" 'slot))
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :warn "elisp.host.switch-request-unsent ws=ws-unknown trigger=slot reason=no-ref"))))

(ert-deftest agent-repl-test-host-a-request-without-a-connection-warns ()
  "No daemon connection is reported, not dropped."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-host--put "ws-2" :conn nil)
    (cl-letf (((symbol-function 'message) (lambda (&rest _) nil)))
      ;; Act
      (agent-repl-host-request-switch "ws-2" 'slot))
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :warn "elisp.host.switch-request-unsent ws=ws-2 trigger=slot reason=no-connection"))))

(ert-deftest agent-repl-test-host-a-request-that-cannot-be-sent-tells-the-user ()
  "The echo area says why the switch went nowhere."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((said nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        ;; Act
        (agent-repl-host-request-switch "ws-unknown" 'slot))
      ;; Assert
      (should (string-match-p "Cannot switch to ws-unknown" said)))))

(ert-deftest agent-repl-test-host-an-activation-following-the-roster-selects-nothing ()
  "The roster moved the frame, so the daemon already holds the selection;
an echo would race a newer request and take the frame back."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--current-ws "ws-1"
          agent-repl-test-host--calls nil)
    ;; Act
    (let ((agent-repl-roster-following t))
      (agent-repl-host--on-workspace-activated))
    ;; Assert
    (should (null agent-repl-test-host--calls))))

(ert-deftest agent-repl-test-host-a-teardown-landing-under-the-rosters-selection-selects-nothing ()
  "The roster's walk landed the frame while the daemon selects another
workspace: telling the daemon about the landing would replace the user's
selection with it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--current-ws "ws-1"
          agent-repl-test-host--calls nil)
    ;; Act
    (let ((agent-repl-roster-landing-under-selection "c8d3"))
      (agent-repl-host--on-workspace-activated))
    ;; Assert
    (should (null agent-repl-test-host--calls))))

(ert-deftest agent-repl-test-host-a-skipped-teardown-landing-is-recorded-at-info ()
  "The skipped selection is said, naming the selection it left standing."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (let ((agent-repl-roster-landing-under-selection "c8d3"))
      (agent-repl-host--on-workspace-activated))
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :info "elisp.host.select-skipped ws=ws-1 reason=teardown-landing selection=c8d3"))))

(ert-deftest agent-repl-test-host-a-local-activation-is-recorded-at-info ()
  "A switch Emacs made on its own is told to the daemon, and recorded."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (let ((this-command 'some-command))
      (agent-repl-host--on-workspace-activated))
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :info "elisp.host.select-local-activation ws=ws-1 command=some-command"))))

;;;; ---- Counting the switches the user makes in Emacs ----

(ert-deftest agent-repl-test-host-a-switch-request-is-counted ()
  "A switch the user asked for in Emacs is counted."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-request-switch "ws-1" 'cycle)
    ;; Assert
    (should (= (agent-repl-host-editor-switch-count) 1))))

(ert-deftest agent-repl-test-host-a-switch-request-is-counted-even-unsent ()
  "A request that could not be sent is still the user's move in Emacs."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (cl-letf (((symbol-function 'message) #'ignore))
      ;; Act
      (agent-repl-host-request-switch "ws-unknown" 'slot))
    ;; Assert
    (should (= (agent-repl-host-editor-switch-count) 1))))

(ert-deftest agent-repl-test-host-a-counted-switch-notes-its-instant-for-the-page ()
  "A counted switch notes its start with the webhost, for the page to measure."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (let ((noted nil))
      (cl-letf (((symbol-function 'agent-repl-webhost-note-switch)
                 (lambda (ws) (push ws noted) 1700000000123)))
        ;; Act
        (agent-repl-host-request-switch "ws-1" 'picker))
      ;; Assert
      (should (equal noted '("ws-1"))))))

(ert-deftest agent-repl-test-host-a-counted-switch-sends-its-instant-with-the-select ()
  "The instant noted for the page rides the switch's SelectWorkspace too."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (cl-letf (((symbol-function 'agent-repl-webhost-note-switch)
               (lambda (_ws) 1700000000123)))
      ;; Act
      (agent-repl-host-request-switch "ws-1" 'picker))
    ;; Assert
    (should (equal (agent-repl-test-host--select-instants)
                   '(1700000000123)))))

(ert-deftest agent-repl-test-host-the-startup-selection-sends-no-instant ()
  "The startup's own selection began with no keystroke, so it carries none."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-request-switch "ws-1" 'startup)
    ;; Assert
    (let ((requests (agent-repl-test-host--select-requests)))
      (should (= (length requests) 1))
      (should-not (plist-member (car requests) :switch-started-at-ms)))))

;;;; ---- A selection of a workspace this editor does not hold ----

(defconst agent-repl-test-host--unheld-ref '(:id "ws-id-folded" :dir "/tmp/folded")
  "The ref of a workspace the roster does not mark visible: no host entry here.")

(defun agent-repl-test-host--stand-primary ()
  "Stand the primary link an unheld workspace's selection is sent on; answer it."
  (setq agent-repl-test-host--live (agent-repl-connect-open "127.0.0.1:9011")))

(ert-deftest agent-repl-test-host-held-name-answers-a-subscribed-workspace ()
  "A workspace with a host entry is held, found by its ref id."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    ;; Act / Assert
    (should (equal (agent-repl-host--held-name "ws-id-2") "ws-2"))))

(ert-deftest agent-repl-test-host-held-name-is-nil-for-an-unheld-workspace ()
  "A workspace with no host entry is not held here."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    ;; Act / Assert
    (should-not (agent-repl-host--held-name "ws-id-folded"))))

(ert-deftest agent-repl-test-host-an-unheld-selection-is-pending-by-its-ref ()
  "A selection of an unheld workspace is pending: by ref, with no name here."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--stand-primary)
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    ;; Act
    (agent-repl-host-select-ref agent-repl-test-host--unheld-ref)
    ;; Assert
    (should (equal (agent-repl-host-pending-selection-ref) agent-repl-test-host--unheld-ref))
    (should-not (agent-repl-host-pending-selection))))

(ert-deftest agent-repl-test-host-an-unheld-selection-is-sent-on-the-primary-link ()
  "A workspace with no host entry is selected on the primary link."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--stand-primary)
    ;; Act
    (agent-repl-host-select-ref agent-repl-test-host--unheld-ref)
    ;; Assert
    (let ((call (cl-find "SelectWorkspace" agent-repl-test-host--calls :key #'car :test #'equal)))
      (should (eq (nth 1 call) agent-repl-test-host--live))
      (should (equal (plist-get (nth 2 call) :workspace) agent-repl-test-host--unheld-ref)))))

(ert-deftest agent-repl-test-host-a-rollback-selects-the-shown-workspace-conditionally ()
  "A rollback selects the shown workspace, keeps the history, and names the unshown one."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    ;; Act
    (agent-repl-host-roll-back-selection "ws-1" (agent-repl-host-ref "ws-2") '(:arm :no-perspective))
    ;; Assert
    (let ((request (nth 2 (cl-find "SelectWorkspace" agent-repl-test-host--calls :key #'car :test #'equal))))
      (should (equal (plist-get (plist-get request :workspace) :id) "ws-id-1"))
      (should (plist-get request :keep-selection-history))
      (should (equal (plist-get request :rollback)
                     (list :unshown (agent-repl-host-ref "ws-2") :cause '(:arm :no-perspective)))))))

(ert-deftest agent-repl-test-host-a-rollback-waits-behind-the-select-in-flight ()
  "A rollback is one more select in the one queue, sent after the one in flight."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-host-select "ws-2")
    ;; Act
    (agent-repl-host-roll-back-selection "ws-1" (agent-repl-host-ref "ws-2") '(:arm :no-perspective))
    ;; Assert
    (should (equal (agent-repl-test-host--selected-ids) '("ws-id-2")))
    (should (plist-get (nth 5 agent-repl-host--select-queued) :unshown))))

(ert-deftest agent-repl-test-host-an-unheld-selection-queues-behind-a-held-one ()
  "One queue orders every selection, held or not: an unheld one waits its turn."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--stand-primary)
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-host-select "ws-1")
    ;; Act
    (agent-repl-host-select-ref agent-repl-test-host--unheld-ref)
    ;; Assert
    (should (equal (agent-repl-test-host--selected-ids) '("ws-id-1")))
    (should (equal (car agent-repl-host--select-queued) agent-repl-test-host--unheld-ref))))

(ert-deftest agent-repl-test-host-request-switch-by-ref-of-a-held-workspace-moves-by-name ()
  "A held workspace's ref takes the held path: one record, `held=t'."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (setq agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (agent-repl-host-request-switch (agent-repl-host-ref "ws-2") 'picker)
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :info "elisp.host.switch-requested ws=ws-2 id=ws-id-2 held=t trigger=picker"))))

(ert-deftest agent-repl-test-host-request-switch-by-ref-of-an-unheld-workspace-selects-it ()
  "An unheld workspace is selected by its ref, and the frame is not moved here."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--stand-primary)
    ;; Arrange
    (setq agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (agent-repl-host-request-switch agent-repl-test-host--unheld-ref 'notification)
    ;; Assert
    (should (equal (agent-repl-test-host--selected-ids) '("ws-id-folded")))
    (should-not agent-repl-host-last-request)))

(ert-deftest agent-repl-test-host-request-switch-by-name-of-an-unheld-workspace-selects-its-ref ()
  "A switch by name to a workspace a fold hides selects it by the roster's ref."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--stand-primary)
    ;; Arrange
    (setq agent-repl-test-host--current-ws "ws-1")
    (cl-letf (((symbol-function 'agent-repl-roster-open-entry-named)
               (lambda (name) (and (equal name "folded")
                                   (list :name "folded" :ref agent-repl-test-host--unheld-ref)))))
      ;; Act
      (agent-repl-host-request-switch "folded" 'picker))
    ;; Assert
    (should (equal (agent-repl-test-host--selected-ids) '("ws-id-folded")))))

(ert-deftest agent-repl-test-host-a-walk-step-to-an-unheld-workspace-keeps-the-walk ()
  "A recency-walk step to an unheld workspace keeps the history and records where it lands."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--stand-primary)
    ;; Arrange
    (setq agent-repl-test-host--current-ws "ws-1")
    (let ((agent-repl--recency-walk-origin nil)
          (agent-repl--recency-walk-landing nil))
      (cl-letf (((symbol-function 'agent-repl-roster-open-entry-named)
                 (lambda (name) (and (equal name "folded")
                                     (list :name "folded" :ref agent-repl-test-host--unheld-ref)))))
        ;; Act
        (agent-repl-host-request-switch "folded" 'recency-walk))
      ;; Assert
      (should (equal (list agent-repl--recency-walk-origin agent-repl--recency-walk-landing)
                     '("ws-1" "folded")))
      (should (plist-get (car (agent-repl-test-host--select-requests)) :keep-selection-history)))))

(ert-deftest agent-repl-test-host-a-switch-by-name-the-roster-does-not-list-is-unsent ()
  "A name neither held nor listed open is refused loudly, as before."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--stand-primary)
    ;; Arrange
    (cl-letf (((symbol-function 'agent-repl-roster-open-entry-named) (lambda (_name) nil)))
      ;; Act
      (should-not (agent-repl-host-request-switch "nowhere" 'picker)))
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :warn "elisp.host.switch-request-unsent ws=nowhere trigger=picker reason=no-ref"))
    (should-not (agent-repl-test-host--selected-ids))))

(ert-deftest agent-repl-test-host-an-unheld-selection-the-daemon-refuses-is-reported ()
  "A refused selection of an unheld workspace is told: at ERROR and in the echo area."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--stand-primary)
    ;; Arrange
    (setq agent-repl-test-host--select-answer
          (list :response (list :arm :error :value (list :cause (list :arm :unknown-workspace :value nil)))))
    (let ((echoed nil))
      (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) echoed))))
        ;; Act
        (agent-repl-host-select-ref agent-repl-test-host--unheld-ref)
        ;; Assert
        (should (agent-repl-test-host--logged-p
                 :error "elisp.host.select-unheld-refused id=\"ws-id-folded\" arm=:unknown-workspace"))
        (should (seq-some (lambda (line) (string-search "did not happen" line)) echoed))))))

(ert-deftest agent-repl-test-host-an-unheld-selection-a-handover-refuses-is-info ()
  "A handover refusing an unheld selection is the daemon leaving, recorded at INFO."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--stand-primary)
    ;; Arrange
    (setq agent-repl-test-host--select-answer
          (list :response (list :arm :error
                                :value (list :cause (list :arm :transferring-away
                                                          :value (list :address "127.0.0.1:9100"))))))
    (cl-letf (((symbol-function 'message) #'ignore))
      ;; Act
      (agent-repl-host-select-ref agent-repl-test-host--unheld-ref)
      ;; Assert
      (should (agent-repl-test-host--logged-p
               :info "elisp.host.select-unheld-handover id=\"ws-id-folded\" arm=:transferring-away"))
      (should-not (agent-repl-test-host--logged-p :error "select-unheld")))))

(ert-deftest agent-repl-test-host-selected-dir-of-an-unheld-pending-selection-is-its-refs ()
  "A pending selection of an unheld workspace names its own dir."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-host--select-in-flight agent-repl-test-host--unheld-ref)
    ;; Act / Assert
    (should (equal (agent-repl-host--selected-dir) "/tmp/folded"))))

(ert-deftest agent-repl-test-host-a-queued-select-keeps-its-instant ()
  "A select waiting behind the one in flight is sent with its own instant."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (setq agent-repl-host--select-in-flight (agent-repl-host-ref "ws-1"))
    (agent-repl-host-select "ws-2" nil nil 1700000000456)
    ;; Act
    (agent-repl-host--select-settled (agent-repl-host-ref "ws-1") #'ignore)
    ;; Assert
    (should (equal (agent-repl-test-host--select-instants)
                   '(1700000000456)))))

(ert-deftest agent-repl-test-host-an-activation-sends-its-instant-with-the-select ()
  "A switch Emacs made on the user's behalf carries its noted instant."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--current-ws "ws-1"
          agent-repl-test-host--calls nil)
    (cl-letf (((symbol-function 'agent-repl-webhost-note-switch)
               (lambda (_ws) 1700000000789)))
      ;; Act
      (let ((agent-repl--eager-open-in-progress nil))
        (agent-repl-host--on-workspace-activated)))
    ;; Assert
    (should (equal (agent-repl-test-host--select-instants)
                   '(1700000000789)))))

(ert-deftest agent-repl-test-host-the-startup-selection-notes-no-switch ()
  "The startup's own selection is no switch the user made, so nothing is noted."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (let ((noted nil))
      (cl-letf (((symbol-function 'agent-repl-webhost-note-switch)
                 (lambda (ws) (push ws noted) 1700000000123)))
        ;; Act
        (agent-repl-host-request-switch "ws-1" 'startup))
      ;; Assert
      (should-not noted))))

(ert-deftest agent-repl-test-host-the-startup-selection-is-not-counted ()
  "The startup selecting its first tab is Emacs's own, not the user's."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-request-switch "ws-1" 'startup)
    ;; Assert
    (should (= (agent-repl-host-editor-switch-count) 0))))

(ert-deftest agent-repl-test-host-a-counted-switch-is-recorded-at-info ()
  "Every counted switch is in the log with its origin and the new count."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-request-switch "ws-1" 'picker)
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :info "elisp.host.editor-switch ws=ws-1 origin=picker count=1"))))

(ert-deftest agent-repl-test-host-a-local-activation-is-counted ()
  "A perspective activation an Emacs command made is the user's switch."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (agent-repl-host--on-workspace-activated)
    ;; Assert
    (should (= (agent-repl-host-editor-switch-count) 1))))

(ert-deftest agent-repl-test-host-an-activation-onto-a-plain-perspective-is-counted ()
  "Switching to a perspective that is no workspace still moves the user."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--current-ws "main")
    ;; Act
    (agent-repl-host--on-workspace-activated)
    ;; Assert
    (should (= (agent-repl-host-editor-switch-count) 1))))

(ert-deftest agent-repl-test-host-an-activation-following-the-roster-is-not-counted ()
  "A follow of the roster is a sidebar's or an agent's switch, never Emacs's."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (let ((agent-repl-roster-following t))
      (agent-repl-host--on-workspace-activated))
    ;; Assert
    (should (= (agent-repl-host-editor-switch-count) 0))))

(ert-deftest agent-repl-test-host-a-background-activation-is-not-counted ()
  "A transient background activation moves the user nowhere."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (let ((agent-repl--eager-open-in-progress t))
      (agent-repl-host--on-workspace-activated))
    ;; Assert
    (should (= (agent-repl-host-editor-switch-count) 0))))

(ert-deftest agent-repl-test-host-an-automatic-activation-is-not-counted ()
  "A move Emacs made on its own account is not the user's switch."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (let ((agent-repl-host-automatic-switch t))
      (agent-repl-host--on-workspace-activated))
    ;; Assert
    (should (= (agent-repl-host-editor-switch-count) 0))))

(ert-deftest agent-repl-test-host-an-automatic-activation-still-selects ()
  "Not counting an automatic move does not keep it from the daemon."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--current-ws "ws-1"
          agent-repl-test-host--calls nil)
    ;; Act
    (let ((agent-repl-host-automatic-switch t))
      (agent-repl-host--on-workspace-activated))
    ;; Assert
    (should (equal (car (car agent-repl-test-host--calls)) "SelectWorkspace"))))

(ert-deftest agent-repl-test-host-an-uncounted-automatic-activation-is-recorded ()
  "An activation left uncounted says why."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (let ((agent-repl-host-automatic-switch t))
      (agent-repl-host--on-workspace-activated))
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :log "elisp.host.editor-switch-uncounted ws=ws-1 reason=automatic"))))

(ert-deftest agent-repl-test-host-select-transferring-away-goes-to-the-handover ()
  "The refusal is where a lagging client learns the workspace moved."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--select-answer
          (list :response
                (list :arm :error
                      :value (list :cause (list :arm :transferring-away
                                                :value (list :address "127.0.0.1:9100"))))))
    (let ((seen nil))
      (cl-letf (((symbol-function 'agent-repl-host-handle-refusal)
                 (lambda (_ws arm) (setq seen arm))))
        ;; Act
        (agent-repl-host-select "ws-1")
        ;; Assert
        (should (eq (plist-get seen :arm) :transferring-away))))))

(ert-deftest agent-repl-test-host-select-transferring-away-is-not-an-error ()
  "A handover is news about where the workspace went, not a failed verb."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--select-answer
          (list :response
                (list :arm :error
                      :value (list :cause (list :arm :transferring-away
                                                :value (list :address "127.0.0.1:9100"))))))
    (cl-letf (((symbol-function 'agent-repl-host-handle-refusal) #'ignore))
      ;; Act
      (agent-repl-host-select "ws-1")
      ;; Assert
      (should-not (agent-repl-test-host--logged-p :error "elisp.host.select-refused")))))

(ert-deftest agent-repl-test-host-select-non-handover-refusal-stays-an-error ()
  "Every arm that is not a handover is still a refusal of the verb."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--select-answer
          (list :response
                (list :arm :error
                      :value (list :cause (list :arm :workspace-ref-mismatch
                                                :value (list :registry-dir "/x"))))))
    ;; Act
    (agent-repl-host-select "ws-1")
    ;; Assert
    (should (agent-repl-test-host--logged-p :error "elisp.host.select-refused"))))

;;;; ---- Subscribe ----

(ert-deftest agent-repl-test-host-subscribe-echoes-the-ref-on-the-stream ()
  "One subscription per open workspace, addressed by the minted identity."
  (agent-repl-test-host--with-harness
    ;; Arrange / Act
    (let ((stream (agent-repl-test-host--subscribe "ws-1")))
      ;; Assert
      (should (equal (plist-get stream :ref) (agent-repl-test-host--ref))))))

(ert-deftest agent-repl-test-host-subscribe-records-the-owning-connection ()
  "The conn that serves a workspace is what its verbs are sent over."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      ;; Act
      (agent-repl-test-host--subscribe "ws-1" conn)
      ;; Assert
      (should (eq (agent-repl-host-conn "ws-1") conn)))))

(ert-deftest agent-repl-test-host-subscribe-stores-the-ref-on-the-workspace-plist ()
  "The ref is readable from workspace.el's plist too, never rebuilt from a path."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let (put)
      (cl-letf (((symbol-function 'agent-repl--ws-put)
                 (lambda (ws key val) (push (list ws key val) put))))
        ;; Act
        (agent-repl-test-host--subscribe "ws-1"))
      ;; Assert
      (should (member (list "ws-1" :ref (agent-repl-test-host--ref)) put)))))

(ert-deftest agent-repl-test-host-unsubscribe-cancels-the-stream ()
  "Cancelling IS the graceful close; no CloseXConnection verb exists."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((stream (agent-repl-test-host--subscribe "ws-1")))
      ;; Act
      (agent-repl-host-unsubscribe "ws-1")
      ;; Assert
      (should (equal agent-repl-test-host--cancelled (list stream))))))

(ert-deftest agent-repl-test-host-unsubscribe-is-idempotent ()
  "A workspace with no standing stream is already unsubscribed."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-host-unsubscribe "ws-1")
    ;; Act
    (agent-repl-host-unsubscribe "ws-1")
    ;; Assert
    (should (= (length agent-repl-test-host--cancelled) 1))))

(ert-deftest agent-repl-test-host-producer-close-without-cancel-is-an-error ()
  "A standing stream the producer drops is a transport failure."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((stream (agent-repl-test-host--subscribe "ws-1")))
      ;; Act
      (funcall (plist-get stream :on-close) '(:ended))
      ;; Assert
      (should (agent-repl-test-host--logged-p :error "elisp.host.stream-lost")))))

;;;; ---- The composer gate ----

(ert-deftest agent-repl-test-host-gate-without-a-push-is-unknown ()
  "No host push yet is `:unknown' — and it still sends."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act / Assert
    (should (eq (agent-repl-host-composer-gate "ws-1") :unknown))))

(ert-deftest agent-repl-test-host-gate-open-arm ()
  "The resolved composer arm IS the gate."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--composer :open)))
    ;; Act / Assert
    (should (eq (agent-repl-host-composer-gate "ws-1") :open))))

(ert-deftest agent-repl-test-host-gate-merging-arm ()
  "A merge lease owns the session, so the composer is closed."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--composer :merging)))
    ;; Act / Assert
    (should (eq (agent-repl-host-composer-gate "ws-1") :merging))))

(ert-deftest agent-repl-test-host-gate-draining-arm ()
  "A scheduled shutdown closes the composer."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--composer :draining)))
    ;; Act / Assert
    (should (eq (agent-repl-host-composer-gate "ws-1") :draining))))

(ert-deftest agent-repl-test-host-gate-restarting-arm ()
  "A graceful RestartWorkspace closes the composer."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--composer :restarting)))
    ;; Act / Assert
    (should (eq (agent-repl-host-composer-gate "ws-1") :restarting))))

(ert-deftest agent-repl-test-host-gate-retired-merge-parked-arm-is-an-error ()
  "The retired `:merge-parked' arm is outside the vocabulary: a breach.
A merge never parks (merge-landing.md, Landed change 1), so the gate
answers `:unknown' and records the breach rather than opening."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--composer :merge-parked)))
    ;; Act
    (let ((gate (agent-repl-host-composer-gate "ws-1")))
      ;; Assert
      (should (eq gate :unknown))
      (should (agent-repl-test-host--logged-p
               :error "elisp.host.gate-unknown-composer-arm")))))

(ert-deftest agent-repl-test-host-gate-no-session-arm ()
  "A workspace that never had a session is `:no-session' — and still sends."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--none)))
    ;; Act / Assert
    (should (eq (agent-repl-host-composer-gate "ws-1") :no-session))))

(ert-deftest agent-repl-test-host-gate-terminal-standing ()
  "A terminal standing is blocked by its own nature; the daemon revives."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--terminal t)))
    ;; Act / Assert
    (should (eq (agent-repl-host-composer-gate "ws-1") :terminal))))

(ert-deftest agent-repl-test-host-gate-unknown-composer-arm-is-an-error ()
  "An arm outside the fixed vocabulary is a contract breach."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--composer :teleported)))
    ;; Act
    (agent-repl-host-composer-gate "ws-1")
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :error "elisp.host.gate-unknown-composer-arm"))))

(ert-deftest agent-repl-test-host-restart-hold-closes-the-gate-before-any-push ()
  "The requested forced restart closes the gate the daemon still calls open."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--composer :open)))
    ;; Act
    (agent-repl-host-take-restart-hold "ws-1")
    ;; Assert
    (should (eq (agent-repl-host-composer-gate "ws-1") :restarting))))

(ert-deftest agent-repl-test-host-restart-hold-survives-a-stale-open-push ()
  "A push from the DYING generation cannot reopen a gate the restart shut."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--composer :open)))
    (agent-repl-host-take-restart-hold "ws-1")
    ;; Act
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--composer :open)))
    ;; Assert
    (should (eq (agent-repl-host-composer-gate "ws-1") :restarting))))

(ert-deftest agent-repl-test-host-restart-hold-ends-when-the-daemon-says-restarting ()
  "The daemon publishing `restarting' takes the fact back off the hold."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--composer :open)))
    (agent-repl-host-take-restart-hold "ws-1")
    ;; Act
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--composer :restarting)))
    ;; Assert
    (should (null (plist-get (agent-repl-host--entry "ws-1") :restart-hold)))))

(ert-deftest agent-repl-test-host-restart-hold-ends-when-the-generation-rolls ()
  "The relaunched shim reporting a new generation reopens the composer."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--composer :open)))
    (agent-repl-host-take-restart-hold "ws-1")
    ;; Act
    (agent-repl-test-host--push
     "ws-1" (list :arm :host
                  :value (agent-repl-test-host--live
                          :generation (list :value "gen-2"))))
    ;; Assert
    (should (eq (agent-repl-host-composer-gate "ws-1") :open))))

(ert-deftest agent-repl-test-host-restart-hold-ends-when-the-stream-is-lost ()
  "No push can settle the hold once the standing stream drops, so it ends."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((stream (agent-repl-test-host--subscribe "ws-1")))
      (agent-repl-test-host--push
       "ws-1" (list :arm :host :value (agent-repl-test-host--composer :open)))
      (agent-repl-host-take-restart-hold "ws-1")
      ;; Act
      (funcall (plist-get stream :on-close) '(:ended))
      ;; Assert
      (should (eq (agent-repl-host-composer-gate "ws-1") :open)))))

(ert-deftest agent-repl-test-host-parked-session-still-gates-open ()
  "`shim_attached' false has NO treatment: parked is invisible by design."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host
                  :value (agent-repl-test-host--live :shim-attached :false)))
    ;; Act / Assert
    (should (eq (agent-repl-host-composer-gate "ws-1") :open))))

;;;; ---- Naming, backfill, faults ----

(ert-deftest agent-repl-test-host-display-title-prefers-the-title ()
  "Precedence, fixed: title beats slug beats the roster row name."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host
                  :value (plist-put (agent-repl-test-host--live)
                                    :naming (list :slug "fix-reconnect"
                                                  :title "Fix the flaky reconnect"))))
    ;; Act / Assert
    (should (equal (agent-repl-host-display-title "ws-1") "Fix the flaky reconnect"))))

(ert-deftest agent-repl-test-host-display-title-falls-back-to-the-slug ()
  "An undelivered vendor title leaves the daemon-derived slug."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host
                  :value (plist-put (agent-repl-test-host--live)
                                    :naming (list :slug "fix-reconnect" :title nil))))
    ;; Act / Assert
    (should (equal (agent-repl-host-display-title "ws-1") "fix-reconnect"))))

(ert-deftest agent-repl-test-host-display-title-falls-back-to-the-row-name ()
  "Both naming fields unset is the ordinary early state, not a failure."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--live)))
    ;; Act / Assert
    (should (equal (agent-repl-host-display-title "ws-1") "ws-1"))))

(ert-deftest agent-repl-test-host-backfill-reports-the-arm ()
  "The never-blue signal is read as its arm keyword."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host
                  :value (agent-repl-test-host--live
                          :backfill (list :arm :pending :value nil))))
    ;; Act / Assert
    (should (eq (agent-repl-host-backfill "ws-1") :pending))))

(ert-deftest agent-repl-test-host-backfill-is-nil-without-a-live-session ()
  "Backfill lives on the LIVE arm and nowhere else."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--terminal nil)))
    ;; Act / Assert
    (should (null (agent-repl-host-backfill "ws-1")))))

(ert-deftest agent-repl-test-host-faults-are-read-off-the-live-arm ()
  "Standing faults are generation-scoped and live with the live session."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((faults (list (list :detail "shim restarted twice" :opened-at-ms 1))))
      (agent-repl-test-host--subscribe "ws-1")
      (agent-repl-test-host--push
       "ws-1" (list :arm :host
                    :value (agent-repl-test-host--live :faults faults)))
      ;; Act / Assert
      (should (equal (agent-repl-host-faults "ws-1") faults)))))

(ert-deftest agent-repl-test-host-session-id-is-read-off-the-existing-arm ()
  "The logging accessor returns the daemon-minted session echo token."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--live)))
    ;; Act / Assert
    (should (equal (agent-repl-host-session-id "ws-1") "session-1"))))

(ert-deftest agent-repl-test-host-session-id-is-nil-without-a-session ()
  "A workspace with no session has no agent-repl session identifier."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--none)))
    ;; Act / Assert
    (should (null (agent-repl-host-session-id "ws-1")))))

(ert-deftest agent-repl-test-host-session-id-is-nil-before-the-first-push ()
  "The ordinary pre-push state carries no session identifier."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act / Assert
    (should (null (agent-repl-host-session-id "ws-1")))))

(ert-deftest agent-repl-test-host-vendor-session-id-is-read-off-the-claude-arm ()
  "The durable id is the vendor conversation's, not the daemon's echo token."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--live)))
    ;; Act / Assert
    (should (equal (agent-repl-host-vendor-session-id "ws-1") "vendor-1"))))

(ert-deftest agent-repl-test-host-vendor-session-id-is-nil-while-the-oneof-is-unset ()
  "No vendor conversation yet is the ordinary early state, not a failure."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host
                  :value (agent-repl-test-host--live :vendor-info nil)))
    ;; Act / Assert
    (should (null (agent-repl-host-vendor-session-id "ws-1")))))

(ert-deftest agent-repl-test-host-vendor-session-id-is-nil-without-a-live-session ()
  "`vendor_info' lives on the LIVE arm and nowhere else."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--terminal t)))
    ;; Act / Assert
    (should (null (agent-repl-host-vendor-session-id "ws-1")))))

(ert-deftest agent-repl-test-host-a-push-that-names-the-vendor-conversation-is-recorded-at-info ()
  "The moment Emacs learns the durable id is visible in the logs."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host
                  :value (agent-repl-test-host--live :vendor-info nil)))
    (setq agent-repl-test-host--logs nil)
    ;; Act
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--live)))
    ;; Assert
    (should (member '(:info . "elisp.host.vendor-session ws=ws-1 from=nil to=\"vendor-1\"")
                    agent-repl-test-host--logs))))

(ert-deftest agent-repl-test-host-a-push-that-keeps-the-vendor-conversation-records-no-change ()
  "An unchanged vendor id is not a change and writes no record."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--live)))
    (setq agent-repl-test-host--logs nil)
    ;; Act
    (agent-repl-test-host--push
     "ws-1" (list :arm :host :value (agent-repl-test-host--live)))
    ;; Assert
    (should-not (cl-find-if (lambda (entry)
                              (string-prefix-p "elisp.host.vendor-session" (cdr entry)))
                            agent-repl-test-host--logs))))

;;;; ---- The composer mentions ----

(ert-deftest agent-repl-test-host-mentions-are-nil-before-the-first-push ()
  "A workspace whose host watch pushed no mentions has mentioned nothing."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act / Assert
    (should-not (agent-repl-host-mentions "ws-1" 'command))
    (should-not (agent-repl-host-mentions "ws-1" 'workspace))))

(ert-deftest agent-repl-test-host-mentions-push-is-read-back-by-kind ()
  "The pushed record is answered by kind, newest first, as pushed."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push
     "ws-1" (list :arm :mentions :value '(:commands ("b" "a") :workspaces ("alpha"))))
    ;; Assert
    (should (equal (agent-repl-host-mentions "ws-1" 'command) '("b" "a")))
    (should (equal (agent-repl-host-mentions "ws-1" 'workspace) '("alpha")))))

(ert-deftest agent-repl-test-host-mentions-push-whole-replaces-the-record ()
  "A later push replaces the record whole."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :mentions :value '(:commands ("a") :workspaces ("alpha"))))
    ;; Act
    (agent-repl-test-host--push
     "ws-1" (list :arm :mentions :value '(:commands ("b" "a") :workspaces nil)))
    ;; Assert
    (should (equal (agent-repl-host-mentions "ws-1" 'command) '("b" "a")))
    (should-not (agent-repl-host-mentions "ws-1" 'workspace))))

(ert-deftest agent-repl-test-host-mentions-push-is-logged ()
  "The push is recorded with how many names of each kind it carried."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push
     "ws-1" (list :arm :mentions :value '(:commands ("b" "a") :workspaces ("alpha"))))
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :log "elisp.host.mentions ws=ws-1 commands=2 workspaces=1"))))

(ert-deftest agent-repl-test-host-mentions-of-an-unknown-kind-is-an-error ()
  "Asking for a kind no record holds is a defect, refused loudly."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act / Assert
    (should-error (agent-repl-host-mentions "ws-1" 'skill))))

;;;; ---- The composer selections ----

(ert-deftest agent-repl-test-host-composer-selections-are-nil-before-the-first-push ()
  "Before any host watch pushed the record, nothing was taken."
  (agent-repl-test-host--with-harness
    ;; Act / Assert
    (should-not (agent-repl-host-composer-selections 'command))
    (should-not (agent-repl-host-composer-selections 'workspace))
    (should-not (agent-repl-host-composer-selections 'channel))))

(ert-deftest agent-repl-test-host-composer-selections-push-is-read-back-by-kind ()
  "The pushed record is answered by kind, newest first, as pushed."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push
     "ws-1" (list :arm :composer-selections
                  :value '(:commands ("compact" "autocompact") :workspaces ("alpha") :channels ("eng"))))
    ;; Assert
    (should (equal (agent-repl-host-composer-selections 'command) '("compact" "autocompact")))
    (should (equal (agent-repl-host-composer-selections 'workspace) '("alpha")))
    (should (equal (agent-repl-host-composer-selections 'channel) '("eng")))))

(ert-deftest agent-repl-test-host-composer-selections-are-one-record-for-every-workspace ()
  "The record is the user's: a push on one workspace's watch orders every composer."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--subscribe "ws-2")
    (agent-repl-test-host--push
     "ws-1" (list :arm :composer-selections :value '(:commands ("a"))))
    ;; Act
    (agent-repl-test-host--push
     "ws-2" (list :arm :composer-selections :value '(:commands ("b" "a"))))
    ;; Assert
    (should (equal (agent-repl-host-composer-selections 'command) '("b" "a")))))

(ert-deftest agent-repl-test-host-composer-selections-push-is-logged ()
  "The push is recorded with how many names of each kind it carried."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push
     "ws-1" (list :arm :composer-selections :value '(:commands ("b" "a") :channels ("eng"))))
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :log "elisp.host.composer-selections ws=ws-1 commands=2 workspaces=0 channels=1"))))

(ert-deftest agent-repl-test-host-composer-selections-of-an-unknown-kind-is-an-error ()
  "Asking for a kind the record does not hold is a defect, refused loudly."
  (agent-repl-test-host--with-harness
    ;; Act / Assert
    (should-error (agent-repl-host-composer-selections 'skill))))

;;;; ---- The mention targets ----

(defconst agent-repl-test-host--targets
  '((:name "beta" :workspace (:id "b" :dir "/w/b") :repository "doom")
    (:name "alpha" :workspace (:id "a" :dir "/w/a") :repository nil))
  "Two decoded mention targets, as the host watch's push carries them.")

(ert-deftest agent-repl-test-host-mention-targets-are-nil-before-the-first-push ()
  "A workspace whose host watch pushed no targets completes no name."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act / Assert
    (should-not (agent-repl-host-mention-targets "ws-1"))))

(ert-deftest agent-repl-test-host-mention-targets-push-is-read-back ()
  "The pushed targets are answered as pushed, in order."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push
     "ws-1" (list :arm :mention-targets :value agent-repl-test-host--targets))
    ;; Assert
    (should (equal (agent-repl-host-mention-targets "ws-1") agent-repl-test-host--targets))))

(ert-deftest agent-repl-test-host-mention-targets-push-whole-replaces-the-set ()
  "A later push replaces the set whole, an empty one included."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push
     "ws-1" (list :arm :mention-targets :value agent-repl-test-host--targets))
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :mention-targets :value nil))
    ;; Assert
    (should-not (agent-repl-host-mention-targets "ws-1"))))

(ert-deftest agent-repl-test-host-mention-targets-push-runs-the-hook-with-the-workspace ()
  "The push runs `agent-repl-host-mention-targets-functions' with its workspace, once recorded."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (let* ((seen nil)
           (agent-repl-host-mention-targets-functions
            (list (lambda (ws) (push (list ws (agent-repl-host-mention-targets ws)) seen)))))
      ;; Act
      (agent-repl-test-host--push
       "ws-1" (list :arm :mention-targets :value agent-repl-test-host--targets))
      ;; Assert
      (should (equal seen (list (list "ws-1" agent-repl-test-host--targets)))))))

(ert-deftest agent-repl-test-host-mention-targets-push-is-logged ()
  "The push is recorded with how many targets it carried."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push
     "ws-1" (list :arm :mention-targets :value agent-repl-test-host--targets))
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :log "elisp.host.mention-targets ws=ws-1 targets=2"))))

(ert-deftest agent-repl-test-host-a-push-after-the-workspace-is-forgotten-is-dropped ()
  "A frame that arrives after `agent-repl-host-forget' re-creates nothing."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((stream (agent-repl-test-host--subscribe "ws-1")))
      (agent-repl-host-forget "ws-1")
      ;; Act
      (funcall (plist-get stream :on-push)
               (list :arm :host :value (agent-repl-test-host--live)))
      ;; Assert
      (should-not (agent-repl-host--entry "ws-1")))))

(ert-deftest agent-repl-test-host-a-push-after-the-workspace-is-forgotten-is-recorded ()
  "The dropped frame is said at INFO, naming why."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((stream (agent-repl-test-host--subscribe "ws-1")))
      (agent-repl-host-forget "ws-1")
      ;; Act
      (funcall (plist-get stream :on-push)
               (list :arm :host :value (agent-repl-test-host--live)))
      ;; Assert
      (should (agent-repl-test-host--logged-p
               :info "elisp.host.push-dropped ws=ws-1 arm=:host reason=forgotten")))))

(ert-deftest agent-repl-test-host-a-push-on-a-replaced-stream-is-dropped ()
  "A frame from a stream that no longer stands for WS does not touch its state."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((old (agent-repl-test-host--subscribe "ws-1")))
      (agent-repl-test-host--subscribe "ws-1")
      ;; Act
      (funcall (plist-get old :on-push)
               (list :arm :host :value (agent-repl-test-host--live)))
      ;; Assert
      (should-not (agent-repl-host-state "ws-1")))))

(ert-deftest agent-repl-test-host-a-second-subscribe-cancels-the-standing-stream ()
  "No workspace ever holds two streams: the standing one is cancelled first."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((old (agent-repl-test-host--subscribe "ws-1")))
      ;; Act
      (agent-repl-test-host--subscribe "ws-1")
      ;; Assert
      (should (memq old agent-repl-test-host--cancelled)))))

(ert-deftest agent-repl-test-host-state-push-runs-the-update-hook ()
  "Every host push is whole-replace, and consumers hear about it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((seen nil)
          (host (agent-repl-test-host--live)))
      (add-hook 'agent-repl-host-update-functions
                (lambda (ws state) (setq seen (list ws state))))
      (agent-repl-test-host--subscribe "ws-1")
      ;; Act
      (agent-repl-test-host--push "ws-1" (list :arm :host :value host))
      ;; Assert
      (should (equal seen (list "ws-1" host))))))

(ert-deftest agent-repl-test-host-naming-title-renames-the-input-buffer ()
  "Titles NAME THE BUFFERS: the composer's own name carries the title."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((buffer (generate-new-buffer " *test-host-input*")))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-repl--ws-get)
                     (lambda (_ws key) (and (eq key :input-buffer) buffer))))
            (agent-repl-test-host--subscribe "ws-1")
            ;; Act
            (agent-repl-test-host--push
             "ws-1" (list :arm :host
                          :value (plist-put (agent-repl-test-host--live)
                                            :naming (list :slug "slug-1"
                                                          :title "Refactor the codec"))))
            ;; Assert
            (should (string-match-p (regexp-quote "Refactor the codec")
                                    (buffer-name buffer))))
        (kill-buffer buffer)))))

(ert-deftest agent-repl-test-host-naming-slug-names-the-input-buffer ()
  "With no vendor title the daemon-derived slug is what the buffer shows."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((buffer (generate-new-buffer " *test-host-input*")))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-repl--ws-get)
                     (lambda (_ws key) (and (eq key :input-buffer) buffer))))
            (agent-repl-test-host--subscribe "ws-1")
            ;; Act
            (agent-repl-test-host--push
             "ws-1" (list :arm :host
                          :value (plist-put (agent-repl-test-host--live)
                                            :naming (list :slug "slug-1" :title nil))))
            ;; Assert
            (should (string-match-p (regexp-quote "slug-1") (buffer-name buffer))))
        (kill-buffer buffer)))))

(ert-deftest agent-repl-test-host-renamed-input-buffer-is-still-an-agent-panel ()
  "A titled composer must stay an agent panel to every name predicate."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((buffer (generate-new-buffer " *test-host-input*")))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-repl--ws-get)
                     (lambda (_ws key) (and (eq key :input-buffer) buffer))))
            (agent-repl-test-host--subscribe "ws-1")
            ;; Act
            (agent-repl-test-host--push
             "ws-1" (list :arm :host
                          :value (plist-put (agent-repl-test-host--live)
                                            :naming (list :slug nil
                                                          :title "Refactor the codec"))))
            ;; Assert
            (should (agent-repl--agent-panel-buffer-p buffer)))
        (kill-buffer buffer)))))

(ert-deftest agent-repl-test-host-renamed-input-buffer-keeps-its-identity-segment ()
  "The workspace is still recoverable from the titled name."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((buffer (generate-new-buffer " *test-host-input*")))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-repl--ws-get)
                     (lambda (_ws key) (and (eq key :input-buffer) buffer))))
            (agent-repl-test-host--subscribe "ws-1")
            ;; Act
            (agent-repl-test-host--push
             "ws-1" (list :arm :host
                          :value (plist-put (agent-repl-test-host--live)
                                            :naming (list :slug nil
                                                          :title "Refactor the codec"))))
            ;; Assert
            (should (equal (agent-repl--extract-panel-id (buffer-name buffer)) "ws-1")))
        (kill-buffer buffer)))))

(ert-deftest agent-repl-test-host-naming-without-a-title-or-slug-leaves-the-name-bare ()
  "Un-derived naming is the ordinary early state, not a title to write down."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((buffer (generate-new-buffer " *test-host-input*")))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-repl--ws-get)
                     (lambda (_ws key) (and (eq key :input-buffer) buffer))))
            (agent-repl-test-host--subscribe "ws-1")
            ;; Act
            (agent-repl-test-host--push
             "ws-1" (list :arm :host :value (agent-repl-test-host--live)))
            ;; Assert
            (should (equal (buffer-name buffer) "*agent-panel-input-ws-1*")))
        (kill-buffer buffer)))))

;;;; ---- Routing a verb's handover refusal ----

(ert-deftest agent-repl-test-host-route-handover-routes-transferring-away ()
  "A `transferring_away' refusal goes to the handover walk."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let (handed)
      (cl-letf (((symbol-function 'agent-repl-host-handle-refusal)
                 (lambda (ws arm) (push (list ws arm) handed))))
        ;; Act
        (agent-repl-host-route-handover
         "ws-1" '(:arm :transferring-away :value (:address "127.0.0.1:9")) "elisp.x.verb-handover"))
      ;; Assert
      (should (equal handed '(("ws-1" (:arm :transferring-away :value (:address "127.0.0.1:9")))))))))

(ert-deftest agent-repl-test-host-route-handover-routes-not-yet-adopted ()
  "A `not_yet_adopted' refusal goes to the handover walk."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let (handed)
      (cl-letf (((symbol-function 'agent-repl-host-handle-refusal)
                 (lambda (_ws arm) (push (plist-get arm :arm) handed))))
        ;; Act
        (agent-repl-host-route-handover "ws-1" '(:arm :not-yet-adopted :value nil) "elisp.x.v"))
      ;; Assert
      (should (equal handed '(:not-yet-adopted))))))

(ert-deftest agent-repl-test-host-route-handover-answers-t-when-routed ()
  "A routed handover answers non-nil, so the caller reports nothing more."
  (agent-repl-test-host--with-harness
    (cl-letf (((symbol-function 'agent-repl-host-handle-refusal) #'ignore))
      ;; Act / Assert
      (should (agent-repl-host-route-handover "ws-1" '(:arm :not-yet-adopted :value nil) "elisp.x.v")))))

(ert-deftest agent-repl-test-host-route-handover-leaves-other-arms ()
  "Any other arm is the caller's: nil, and nothing is handed over."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let (handed answer)
      (cl-letf (((symbol-function 'agent-repl-host-handle-refusal)
                 (lambda (&rest args) (push args handed))))
        ;; Act
        (setq answer (agent-repl-host-route-handover "ws-1" '(:arm :plan-stale :value nil) "elisp.x.v")))
      ;; Assert
      (should (equal (list answer handed) '(nil nil))))))

(ert-deftest agent-repl-test-host-route-handover-logs-under-the-slug ()
  "A routed handover is logged at INFO under the caller's slug."
  (agent-repl-test-host--with-harness
    (cl-letf (((symbol-function 'agent-repl-host-handle-refusal) #'ignore))
      ;; Act
      (agent-repl-host-route-handover "ws-1" '(:arm :not-yet-adopted :value nil)
                                      "elisp.input.rollback-plan-handover-refusal"))
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :info "elisp.input.rollback-plan-handover-refusal ws=ws-1 arm=:not-yet-adopted"))))

;;;; ---- The feed selection ----

(ert-deftest agent-repl-test-host-selection-push-records-the-kind ()
  "A `selection' push records the kind of row the feed has selected."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :selection :value '(:kind :prompt)))
    ;; Assert
    (should (eq (agent-repl-host-selection "ws-1") :prompt))))

(ert-deftest agent-repl-test-host-selection-push-tells-the-composer ()
  "Every `selection' push reaches the composer, which follows it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (let (told)
      (cl-letf (((symbol-function 'agent-repl--input-selection-changed)
                 (lambda (ws) (push ws told))))
        ;; Act
        (agent-repl-test-host--push "ws-1" (list :arm :selection :value '(:kind :none))))
      ;; Assert
      (should (equal told '("ws-1"))))))

(ert-deftest agent-repl-test-host-selection-push-replaces-the-kind ()
  "A later `selection' push replaces the kind in force."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push "ws-1" (list :arm :selection :value '(:kind :response)))
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :selection :value '(:kind :none)))
    ;; Assert
    (should (eq (agent-repl-host-selection "ws-1") :none))))

(ert-deftest agent-repl-test-host-selection-is-nil-before-any-push ()
  "Before any `selection' push the kind is nil: nothing is selected."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act / Assert
    (should (null (agent-repl-host-selection "ws-1")))))

(ert-deftest agent-repl-test-host-selection-push-is-logged ()
  "The selection reaching Emacs leaves an INFO record naming the kind."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :selection :value '(:kind :response)))
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.selection ws=ws-1 kind=:response"))))

;;;; ---- The notification click ----

(ert-deftest agent-repl-test-host-notification-click-activates-the-workspace-it-names ()
  "A `notification_clicked' push activates the workspace it names, by its ref."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-notification-clicked (agent-repl-test-host--ref))
    ;; Assert
    (should (equal (car agent-repl-test-host--effects) (cons :activate (agent-repl-test-host--ref))))))

(ert-deftest agent-repl-test-host-notification-click-is-logged ()
  "The click reaching Emacs leaves an INFO record naming the workspace."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-notification-clicked (agent-repl-test-host--ref))
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.notification-clicked id=ws-id-1"))))

;;;; ---- The load button ----

(ert-deftest agent-repl-test-host-load-page-requested-loads-the-page ()
  "A `load_page_requested' push asks for the page of the workspace its stream carries."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (let ((asked nil))
      (cl-letf (((symbol-function 'agent-repl-page-unload-load-requested)
                 (lambda (ws) (push ws asked))))
        ;; Act
        (agent-repl-test-host--push "ws-2" (list :arm :load-page-requested :value nil)))
      ;; Assert
      (should (equal asked '("ws-2"))))))

(ert-deftest agent-repl-test-host-load-page-requested-is-logged ()
  "The click reaching Emacs leaves an INFO record naming the workspace."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (cl-letf (((symbol-function 'agent-repl-page-unload-load-requested) #'ignore))
      ;; Act
      (agent-repl-test-host--push "ws-2" (list :arm :load-page-requested :value nil)))
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.load-page-requested ws=ws-2"))))

;;;; ---- The rail's row click ----

(ert-deftest agent-repl-test-host-select-requested-sends-select-workspace ()
  "A `select_requested' push requests the switch to the workspace it names."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    ;; Act
    (agent-repl-host-select-requested (agent-repl-test-host--ref "ws-id-2" "/tmp/ws-2"))
    ;; Assert
    (should (equal (agent-repl-test-host--selected-ids) '("ws-id-2")))))

(ert-deftest agent-repl-test-host-select-requested-for-an-unheld-workspace-selects-it-by-ref ()
  "A rail click on a workspace this editor does not hold selects it by its ref."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--stand-primary)
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    ;; Act
    (agent-repl-host-select-requested (agent-repl-test-host--ref "ws-id-folded" "/tmp/folded"))
    ;; Assert
    (should (equal (agent-repl-test-host--selected-ids) '("ws-id-folded")))
    (should (agent-repl-test-host--logged-p
             :info "elisp.host.switch-requested ws=none id=ws-id-folded held=nil trigger=sidebar"))))

(ert-deftest agent-repl-test-host-select-requested-is-a-sidebar-switch-request ()
  "The click takes the key's own path, recorded with the `sidebar' trigger."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (setq agent-repl-test-host--current-ws "ws-1")
    ;; Act
    (agent-repl-host-select-requested (agent-repl-test-host--ref "ws-id-2" "/tmp/ws-2"))
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :info "elisp.host.switch-requested ws=ws-2 id=ws-id-2 held=t trigger=sidebar shown=ws-1 pending=none"))))

(ert-deftest agent-repl-test-host-select-requested-is-counted ()
  "A sidebar row's click is the user's switch, counted as a key's is."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-select-requested (agent-repl-test-host--ref))
    ;; Assert
    (should (= (agent-repl-host-editor-switch-count) 1))))

(ert-deftest agent-repl-test-host-an-unheld-workspaces-click-is-counted ()
  "A click on a workspace this editor does not hold is counted as the user's switch too."
  (agent-repl-test-host--with-harness
    ;; Act
    (agent-repl-host-select-requested (agent-repl-test-host--ref "ws-id-folded" "/tmp/folded"))
    ;; Assert
    (should (= (agent-repl-host-editor-switch-count) 1))))

(ert-deftest agent-repl-test-host-select-requested-is-logged ()
  "The click reaching Emacs leaves an INFO record naming the workspace."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-select-requested (agent-repl-test-host--ref))
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.select-requested id=ws-id-1"))))

(ert-deftest agent-repl-test-host-select-requested-with-narrow-keys-sends-them-on-the-select ()
  "A shift-click's push sends its select carrying the narrowing ask."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    ;; Act
    (agent-repl-host-select-requested (agent-repl-test-host--ref "ws-id-2" "/tmp/ws-2") t)
    ;; Assert
    (should (equal (mapcar (lambda (request) (plist-get request :narrow-keys))
                           (agent-repl-test-host--select-requests))
                   '(t)))))

(ert-deftest agent-repl-test-host-select-requested-without-narrow-keys-sends-a-plain-select ()
  "A plain click's select carries no narrowing ask."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    ;; Act
    (agent-repl-host-select-requested (agent-repl-test-host--ref "ws-id-2" "/tmp/ws-2"))
    ;; Assert
    (should-not (plist-member (car (agent-repl-test-host--select-requests)) :narrow-keys))))

(ert-deftest agent-repl-test-host-select-requested-with-narrow-keys-for-an-unheld-workspace-sends-them ()
  "A shift-click on a workspace this editor does not hold selects it by ref, carrying the ask."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--stand-primary)
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    ;; Act
    (agent-repl-host-select-requested (agent-repl-test-host--ref "ws-id-folded" "/tmp/folded") t)
    ;; Assert
    (should (equal (mapcar (lambda (request) (list (plist-get (plist-get request :workspace) :id)
                                                   (plist-get request :narrow-keys)))
                           (agent-repl-test-host--select-requests))
                   '(("ws-id-folded" t))))))

(ert-deftest agent-repl-test-host-select-requested-logs-its-narrow-keys ()
  "The shift-click reaching Emacs is recorded with its narrowing ask."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-select-requested (agent-repl-test-host--ref) t)
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.select-requested id=ws-id-1 narrow-keys=t"))))

(ert-deftest agent-repl-test-host-a-queued-select-keeps-its-narrow-keys ()
  "A shift-click's select waiting behind the one in flight is sent with its ask."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (setq agent-repl-host--select-in-flight (agent-repl-host-ref "ws-1"))
    (agent-repl-host-select "ws-2" nil nil nil t)
    ;; Act
    (agent-repl-host--select-settled (agent-repl-host-ref "ws-1") #'ignore)
    ;; Assert
    (should (equal (mapcar (lambda (request) (plist-get request :narrow-keys))
                           (agent-repl-test-host--select-requests))
                   '(t)))))

;;;; ---- The final-response click ----

(ert-deftest agent-repl-test-host-final-response-click-focuses-this-workspaces-composer ()
  "A `final_response_clicked' push focuses the composer of the workspace its stream carries."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :final-response-clicked :value nil))
    ;; Assert
    (should (equal (car agent-repl-test-host--effects) '(:focus-for-reply . "ws-1")))))

(ert-deftest agent-repl-test-host-final-response-click-is-logged ()
  "The click reaching Emacs leaves an INFO record naming the workspace."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :final-response-clicked :value nil))
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.final-response-clicked ws=ws-1"))))

(ert-deftest agent-repl-test-host-final-response-click-leaves-the-draft-in-place ()
  "A final response's click sets nothing aside: only a highlight does."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :final-response-clicked :value nil))
    ;; Assert
    (should-not (assq :text-highlighted agent-repl-test-host--effects))))

;;;; ---- The chat highlight ----

(ert-deftest agent-repl-test-host-chat-highlight-focuses-this-threads-composer ()
  "A `chat_text_highlighted' push focuses the composer of the thread its stream carries."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :chat-text-highlighted :value nil))
    ;; Assert
    (should (equal (car agent-repl-test-host--effects) '(:focus-for-reply . "ws-1")))))

(ert-deftest agent-repl-test-host-chat-highlight-is-logged ()
  "The highlight reaching Emacs leaves an INFO record naming the thread."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :chat-text-highlighted :value nil))
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.chat-text-highlighted ws=ws-1"))))

(ert-deftest agent-repl-test-host-chat-highlight-sets-the-draft-aside-before-focusing ()
  "A chat highlight sets the composer's draft aside, then focuses the composer."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :chat-text-highlighted :value nil))
    ;; Assert
    (should (equal (seq-take agent-repl-test-host--effects 2)
                   '((:focus-for-reply . "ws-1") (:text-highlighted . "ws-1"))))))

;;;; ---- The response highlight ----

(ert-deftest agent-repl-test-host-response-highlight-focuses-this-workspaces-composer ()
  "A `response_text_highlighted' push focuses the composer of the workspace its stream carries."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :response-text-highlighted :value nil))
    ;; Assert
    (should (equal (car agent-repl-test-host--effects) '(:focus-for-reply . "ws-1")))))

(ert-deftest agent-repl-test-host-response-highlight-is-logged ()
  "The response highlight reaching Emacs leaves an INFO record naming the workspace."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :response-text-highlighted :value nil))
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.response-text-highlighted ws=ws-1"))))

(ert-deftest agent-repl-test-host-response-highlight-sets-the-draft-aside-before-focusing ()
  "A response highlight sets the composer's draft aside, then focuses the composer."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :response-text-highlighted :value nil))
    ;; Assert
    (should (equal (seq-take agent-repl-test-host--effects 2)
                   '((:focus-for-reply . "ws-1") (:text-highlighted . "ws-1"))))))

(ert-deftest agent-repl-test-host-both-reply-picks-share-one-handler ()
  "A final response's click and both highlights go through one handler."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (let (picked)
      (cl-letf (((symbol-function 'agent-repl-host--reply-target-picked)
                 (lambda (ws event) (push (cons ws event) picked))))
        ;; Act
        (agent-repl-test-host--push "ws-1" (list :arm :final-response-clicked :value nil))
        (agent-repl-test-host--push "ws-1" (list :arm :chat-text-highlighted :value nil))
        (agent-repl-test-host--push "ws-1" (list :arm :response-text-highlighted :value nil)))
      ;; Assert
      (should (equal (nreverse picked)
                     '(("ws-1" . "final-response-clicked") ("ws-1" . "chat-text-highlighted")
                       ("ws-1" . "response-text-highlighted")))))))

;;;; ---- The branch click ----

(ert-deftest agent-repl-test-host-compose-entry-opens-an-entry-in-this-workspaces-composer ()
  "A `compose_entry' push opens an entry in the composer of its stream's workspace."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :compose-entry :value '(:label "3.1")))
    ;; Assert
    (should (equal (car agent-repl-test-host--effects) '(:compose-entry "ws-1" "3.1")))))

(ert-deftest agent-repl-test-host-compose-entry-is-logged ()
  "The branch click reaching Emacs leaves an INFO record naming the label."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :compose-entry :value '(:label "3.1")))
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.compose-entry ws=ws-1 label=3.1"))))

;;;; ---- The question about a response ----

(ert-deftest agent-repl-test-host-response-question-reaches-this-workspaces-composer ()
  "A `response_question' push hands its transition to its stream's composer."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :response-question :value '(:arm :withdrawn :value nil)))
    ;; Assert
    (should (equal (car agent-repl-test-host--effects) '(:response-question "ws-1" :withdrawn)))))

(ert-deftest agent-repl-test-host-response-question-is-logged ()
  "The question's change reaching Emacs leaves an INFO record naming it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :response-question :value '(:arm :asked :value nil)))
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.response-question ws=ws-1 change=:asked"))))

;;;; ---- The handover ----

(ert-deftest agent-repl-test-host-transferred-adopts-on-the-successor ()
  "The adopt goes to the NEW daemon, echoing the same ref."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((successor (agent-repl-connect-open "127.0.0.1:9100")))
      (setq agent-repl-test-host--successor successor)
      (agent-repl-test-host--subscribe "ws-1")
      (setq agent-repl-test-host--calls nil)
      ;; Act
      (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Assert
      (should (equal (car agent-repl-test-host--calls)
                     (list "AdoptHostWorkspace" successor
                           (list :workspace (agent-repl-test-host--ref))))))))

(ert-deftest agent-repl-test-host-transferred-touches-no-page ()
  "A handover never reloads or drops a page, shown or held: the page moves itself."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100"))
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--effects nil)
    (cl-letf (((symbol-function 'agent-repl-webhost-shown-p) (lambda (_ws) t))
              ((symbol-function 'agent-repl-webhost-has-page-p) (lambda (_ws) t))
              ((symbol-function 'agent-repl-webhost-remove)
               (lambda (ws &optional unloading)
                 (push (list :removed ws unloading) agent-repl-test-host--effects))))
      ;; Act
      (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil)))
    ;; Assert
    (should-not (assq :removed agent-repl-test-host--effects))
    (should-not (assq :reload agent-repl-test-host--effects))))
(ert-deftest agent-repl-test-host-transferred-cancels-the-old-stream-after-adopting ()
  "Order is the contract's: adopt, THEN cancel, then re-subscribe."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100"))
    (let ((old (agent-repl-test-host--subscribe "ws-1")))
      ;; Act
      (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Assert
      (should (equal agent-repl-test-host--cancelled (list old))))))

(ert-deftest agent-repl-test-host-transferred-resubscribes-on-the-successor ()
  "The workspace's stream moves to the daemon that now owns it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((successor (agent-repl-connect-open "127.0.0.1:9100")))
      (setq agent-repl-test-host--successor successor)
      (agent-repl-test-host--subscribe "ws-1")
      ;; Act
      (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Assert
      (should (eq (agent-repl-host-conn "ws-1") successor)))))

(ert-deftest agent-repl-test-host-transferred-on-a-shared-address-adopts-on-the-primary ()
  "On one shared address the adopt goes out on the primary link at once.
The daemon that accepts it forwards it to the successor, so no successor
link is waited on, whichever push came first."
  (agent-repl-test-host--with-harness
    ;; Arrange: no successor link stands, and the daemons share one address.
    (let ((primary (agent-repl-connect-open "127.0.0.1:9001")))
      (cl-letf (((symbol-function 'agent-repl-link-primary) (lambda () primary))
)
        (agent-repl-test-host--subscribe "ws-1")
        ;; Act
        (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
        ;; Assert
        (let ((adopt (seq-find (lambda (call) (equal (car call) "AdoptHostWorkspace"))
                               agent-repl-test-host--calls)))
          (should adopt)
          (should (eq (nth 1 adopt) primary)))
        (should (agent-repl-test-host--logged-p :info "elisp.host.transferred ws=ws-1 adopting=t"))))))

(ert-deftest agent-repl-test-host-transferred-prefers-a-standing-successor-over-the-wait ()
  "An accepted successor is adopted onto AT ONCE; the wait is only for the pending case."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
          agent-repl-test-host--successor-pending t)
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.transferred ws=ws-1"))))

(ert-deftest agent-repl-test-host-adopt-error-arm-keeps-the-old-stream ()
  "A refused adoption leaves the old daemon serving the workspace."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
          agent-repl-test-host--adopt-answer
          (list :response (list :arm :error :value nil)))
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
    ;; Assert
    (should (null agent-repl-test-host--cancelled))))

(ert-deftest agent-repl-test-host-adopt-error-arm-is-logged-at-error ()
  "A refused adoption is surfaced, never swallowed."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
          agent-repl-test-host--adopt-answer
          (list :response (list :arm :error :value nil)))
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
    ;; Assert
    (should (agent-repl-test-host--logged-p :error "elisp.host.adopt-refused"))))

(ert-deftest agent-repl-test-host-adopt-transport-failure-retries-off-a-timer ()
  "THE DEFECT: a lost adopt cost the outgoing daemon its whole adoption window.
The adopt rides a 10s unary timeout while the rendezvous it joins ends
only when every participant has called, so a loaded box expires this call
on a handover that is merely still waiting — and with no retry the
workspace was adopted by nobody, the outgoing daemon sat out its 30s
window, and the promotion Emacs makes on the primary stream's close came
far too late."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
          agent-repl-test-host--adopt-answer
          (list :failure (list :kind :timeout :message "no answer")))
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
    ;; Assert
    (should (eq (nth 1 (car agent-repl-test-host--timers))
                #'agent-repl-host--adopt-call))))

(defmacro agent-repl-test-host--with-failing-adopt (detail &rest body)
  "Run BODY after `ws-1''s adopt onto a standing successor failed with DETAIL.
`successor' and `old' are bound to the successor and the daemon WS came from."
  (declare (indent 1))
  `(progn
     (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
           agent-repl-test-host--adopt-answer (list :failure ,detail))
     (agent-repl-test-host--subscribe "ws-1")
     (let ((successor agent-repl-test-host--successor)
           (old (agent-repl-host--recorded-conn "ws-1")))
       (ignore successor old)
       (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
       ,@body)))

(defun agent-repl-test-host--run-retry ()
  "Run the newest scheduled timer, as its delay elapsing would."
  (let ((retry (pop agent-repl-test-host--timers)))
    (apply (nth 1 retry) (nthcdr 2 retry))))

(ert-deftest agent-repl-test-host-adopt-retry-reloads-nothing ()
  "A retried adopt re-issues the call alone: the page already stands on the successor."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-failing-adopt (list :kind :timeout :message "no answer")
      ;; Arrange
      (setq agent-repl-test-host--walk nil)
      ;; Act
      (agent-repl-test-host--run-retry)
      ;; Assert
      (should (equal agent-repl-test-host--walk '(:adopt))))))

(ert-deftest agent-repl-test-host-adopt-retry-keeps-the-workspace-on-the-successor ()
  "Between attempts the workspace and its page stay on the successor."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-failing-adopt (list :kind :timeout :message "no answer")
      ;; Assert
      (should (eq (agent-repl-host--recorded-conn "ws-1") successor))
      (should-not (agent-repl-test-host--logged-p :info "elisp.host.restored")))))

(ert-deftest agent-repl-test-host-adopt-retry-stops-on-an-unreached-successor ()
  "A dial no daemon answered ends the retry: nobody listens to adopt onto."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-failing-adopt
        (list :kind :transport :message "Connection refused" :unreached t)
      ;; Assert
      (should (null agent-repl-test-host--timers))
      (should (eq (agent-repl-host--recorded-conn "ws-1") old))
      (should (agent-repl-test-host--logged-p
               :error "elisp.host.adopt-failed ws=ws-1 detail=(:kind :transport :message \"Connection refused\" :unreached t) retrying=nil stopped=unreached")))))

(ert-deftest agent-repl-test-host-adopt-retry-stops-on-a-closed-successor ()
  "A successor whose connection is closed ends the retry."
  (agent-repl-test-host--with-harness
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
          agent-repl-test-host--adopt-answer
          (list :failure (list :kind :timeout :message "no answer")))
    (agent-repl-test-host--subscribe "ws-1")
    (cl-letf (((symbol-function 'agent-repl-rpc-adopt-host-workspace)
               (lambda (conn _request &rest keys)
                 (setf (agent-repl-connect-connection-alive-p conn) nil)
                 (agent-repl-test-host--answer agent-repl-test-host--adopt-answer
                                               (plist-get keys :on-response)
                                               (plist-get keys :on-failure)))))
      ;; Act
      (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Assert
      (should (null agent-repl-test-host--timers))
      (should (agent-repl-test-host--logged-p :error "retrying=nil stopped=closed")))))

(ert-deftest agent-repl-test-host-adopt-retry-ending-restores-the-conn-and-reloads-no-page ()
  "Across a retried attempt and the stop, the connection goes back and no page reloads."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-failing-adopt (list :kind :timeout :message "no answer")
      ;; Arrange
      (setq agent-repl-test-host--adopt-answer
            (list :failure (list :kind :transport :message "refused" :unreached t)))
      ;; Act
      (agent-repl-test-host--run-retry)
      ;; Assert
      (should (= 0 (cl-count :reload agent-repl-test-host--walk)))
      (should (eq (agent-repl-host--recorded-conn "ws-1") old)))))

(ert-deftest agent-repl-test-host-adopt-call-waits-out-the-adoptions-own-bound ()
  "The adopt waits `agent-repl-host-adopt-timeout-seconds', not the unary default."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100"))
    (agent-repl-test-host--subscribe "ws-1")
    (let ((timeout :unset))
      (cl-letf (((symbol-function 'agent-repl-rpc-adopt-host-workspace)
                 (lambda (&rest args) (setq timeout (plist-get (cddr args) :timeout)))))
        ;; Act
        (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
        ;; Assert
        (should (equal timeout agent-repl-host-adopt-timeout-seconds))
        (should (> agent-repl-host-adopt-timeout-seconds
                   agent-repl-connect-unary-timeout-seconds))))))

(ert-deftest agent-repl-test-host-adopt-call-runs-in-the-workspaces-log-context ()
  "The adopt's transport records land in the adopting workspace's own log."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100"))
    (agent-repl-test-host--subscribe "ws-1")
    (let ((context :unset))
      (cl-letf (((symbol-function 'agent-repl-rpc-adopt-host-workspace)
                 (lambda (&rest _) (setq context agent-repl--log-context-workspace))))
        ;; Act
        (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
        ;; Assert
        (should (equal context "ws-1"))))))

(ert-deftest agent-repl-test-host-adopt-transport-failure-does-not-retry-a-gone-successor ()
  "A successor that is no longer standing has nothing left to adopt onto.
The promotion clears the successor slot, so a retry armed against it
would adopt onto a connection the link has let go of."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
          agent-repl-test-host--adopt-answer
          (list :failure (list :kind :transport :message "no route")))
    (agent-repl-test-host--subscribe "ws-1")
    (cl-letf (((symbol-function 'agent-repl-rpc-adopt-host-workspace)
               (lambda (_conn _request &rest keys)
                 ;; The successor is let go of BEFORE the answer lands, which
                 ;; is the order a promotion makes.
                 (setq agent-repl-test-host--successor nil)
                 (agent-repl-test-host--answer agent-repl-test-host--adopt-answer
                                               (plist-get keys :on-response)
                                               (plist-get keys :on-failure)))))
      ;; Act
      (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Assert
      (should (null agent-repl-test-host--timers)))))

(ert-deftest agent-repl-test-host-transfer-withdrawn-mid-adopt-puts-the-workspace-back ()
  "THE DEFECT: an Emacs never told re-adopted on the successor every 10s.
The outgoing daemon took the workspace back, so the connection the walk
moved to the successor goes back to the daemon that serves it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
          agent-repl-test-host--adopt-answer (list :held))
    (agent-repl-test-host--subscribe "ws-1")
    (let ((kept (agent-repl-host--recorded-conn "ws-1")))
      (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Act
      (agent-repl-test-host--push "ws-1" (list :arm :transfer-withdrawn :value nil))
      ;; Assert
      (should (eq (agent-repl-host--recorded-conn "ws-1") kept)))))

(ert-deftest agent-repl-test-host-transfer-withdrawn-mid-adopt-reloads-no-page ()
  "The connection goes back to the daemon that kept the workspace; the page is left alone."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
          agent-repl-test-host--adopt-answer (list :held))
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
    (setq agent-repl-test-host--walk nil)
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :transfer-withdrawn :value nil))
    ;; Assert
    (should-not (memq :reload agent-repl-test-host--walk))))
(ert-deftest agent-repl-test-host-transfer-withdrawn-ends-the-scheduled-adopt-retry ()
  "A retry armed by a failed adopt finds its walk ended and adopts nothing."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
          agent-repl-test-host--adopt-answer
          (list :failure (list :kind :timeout :message "no answer")))
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
    (let ((retry (car agent-repl-test-host--timers)))
      (agent-repl-test-host--push "ws-1" (list :arm :transfer-withdrawn :value nil))
      (setq agent-repl-test-host--calls nil)
      ;; Act
      (apply (nth 1 retry) (nthcdr 2 retry))
      ;; Assert
      (should (null (assoc "AdoptHostWorkspace" agent-repl-test-host--calls))))))

(ert-deftest agent-repl-test-host-transfer-withdrawn-with-no-adopt-is-logged-at-info ()
  "A withdrawal with nothing in flight is ordinary, so it is INFO."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :transfer-withdrawn :value nil))
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.transfer-withdrawn ws=ws-1 adopt=none"))))

(defmacro agent-repl-test-host--with-adopt-failing-across-promotion (&rest body)
  "Run BODY with every adopt failing after the primary link is promoted.
On one shared address the adopt goes out on the primary link, and the
promotion replaces that link with the redial the next daemon accepted
BEFORE the answer lands, which is the order a promotion makes."
  (declare (indent 0))
  `(let* ((primary (agent-repl-connect-open "127.0.0.1:9001"))
          (promoted (agent-repl-connect-open "127.0.0.1:9100"))
          (agent-repl--workspaces (make-hash-table :test #'equal)))
     (puthash "ws-1" '(:project-dir "/tmp/ws-1") agent-repl--workspaces)
     (setq agent-repl-test-host--adopt-answer
           (list :failure (list :kind :timeout :message "no answer")))
     (agent-repl-test-host--subscribe "ws-1" primary)
     (cl-letf (((symbol-function 'agent-repl-link-primary) (lambda () primary))
               ((symbol-function 'agent-repl-rpc-adopt-host-workspace)
                (lambda (_conn _request &rest keys)
                  (setq primary promoted)
                  (agent-repl-test-host--answer agent-repl-test-host--adopt-answer
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure)))))
       ,@body)))
(ert-deftest agent-repl-test-host-adopt-failure-after-promotion-registers-on-the-promoted-daemon ()
  "An adopt in flight across the promotion registers the workspace on the promoted daemon."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-adopt-failing-across-promotion
      ;; Act
      (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Assert
      (should (equal (agent-repl-connect-connection-address
                      (nth 1 (assoc "RegisterWorkspace" agent-repl-test-host--calls)))
                     "127.0.0.1:9100")))))

(ert-deftest agent-repl-test-host-adopt-failure-after-promotion-leaves-no-old-connection ()
  "A workspace whose adopt failed across the promotion is not left on the old daemon."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-adopt-failing-across-promotion
      ;; Act
      (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Assert
      (should (equal (agent-repl-connect-connection-address (agent-repl-host-conn "ws-1"))
                     "127.0.0.1:9100")))))

(ert-deftest agent-repl-test-host-adopt-failure-after-promotion-is-logged-at-error ()
  "The failed adopt is still surfaced at ERROR when the workspace registers instead."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-adopt-failing-across-promotion
      ;; Act
      (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Assert
      (should (agent-repl-test-host--logged-p :error "elisp.host.adopt-failed ws=ws-1")))))

(ert-deftest agent-repl-test-host-adopt-transport-failure-keeps-the-old-stream ()
  "A successor that cannot be reached is not a reason to strand a workspace."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
          agent-repl-test-host--adopt-answer
          (list :failure (list :kind :transport :message "no route")))
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
    ;; Assert
    (should (null agent-repl-test-host--cancelled))))

;;;; ---- The two relayed acts ----

(ert-deftest agent-repl-test-host-reload-webapp-reloads-that-workspace ()
  "A reload push reloads against the SAME daemon, handing on the build it names."
  (dolist (build '("Web2" nil))
    (agent-repl-test-host--with-harness
      ;; Arrange
      (agent-repl-test-host--subscribe "ws-1")
      ;; Act
      (agent-repl-test-host--push "ws-1" (list :arm :reload-webapp
                                               :value (list :webapp-build build)))
      ;; Assert
      (should (equal (assq :reload-webapp agent-repl-test-host--effects)
                     (list :reload-webapp "ws-1" build))))))

(ert-deftest agent-repl-test-host-open-in-editor-passes-the-line ()
  "The 1-indexed line rides through to the one shared popup subroutine."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push
     "ws-1" (list :arm :open-in-editor
                  :value (list :path "/tmp/plan.md" :line 42)))
    ;; Assert
    (should (equal (car agent-repl-test-host--effects)
                   (list :popup "/tmp/plan.md" 42)))))

(ert-deftest agent-repl-test-host-open-in-editor-without-a-line-passes-nil ()
  "An UNSET line means the file's top (or a directory) — absence, not zero."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push
     "ws-1" (list :arm :open-in-editor
                  :value (list :path "/tmp/findings" :line nil)))
    ;; Assert
    (should (equal (car agent-repl-test-host--effects)
                   (list :popup "/tmp/findings" nil)))))

(ert-deftest agent-repl-test-host-open-commit-log-opens-the-branch-log ()
  "The commit click opens its branch's log at the commit, and is logged."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (let ((opened nil))
      (cl-letf (((symbol-function 'agent-repl-magit-log-commit)
                 (lambda (&rest args) (setq opened args))))
        ;; Act
        (agent-repl-test-host--push
         "ws-1" (list :arm :open-commit-log
                      :value (list :repository-dir "/repo" :branch "master" :commit "abc123")))
        ;; Assert
        (should (equal opened '("ws-1" "/repo" "master" "abc123")))
        (should (agent-repl-test-host--logged-p :info "elisp.host.open-commit-log"))))))

(ert-deftest agent-repl-test-host-run-in-terminal-runs-the-command ()
  "The run click hands its command to the terminal popup, for its workspace."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (let ((ran nil))
      (cl-letf (((symbol-function 'agent-repl-terminal-run)
                 (lambda (&rest args) (setq ran args))))
        ;; Act
        (agent-repl-test-host--push "ws-1" (list :arm :run-in-terminal :value (list :command "ls -la")))
        ;; Assert
        (should (equal ran '("ws-1" "ls -la")))))))

;;;; ---- The evaluation push ----

(defun agent-repl-test-host--evaluation-call ()
  "Answer the request of the one AnswerEditorEvaluation call made."
  (let ((calls (cl-remove-if-not (lambda (call) (equal (car call) "AnswerEditorEvaluation"))
                                 agent-repl-test-host--calls)))
    (should (= (length calls) 1))
    (nth 2 (car calls))))

(defun agent-repl-test-host--evaluate (ref text &optional conn)
  "Hand the evaluation of TEXT for REF, token `t-1', to the daemon stream's handler.
CONN is the connection the daemon stream stood on, a fresh one by default."
  (agent-repl-host-evaluate
   (or conn (agent-repl-connect-open "127.0.0.1:9001"))
   (list :workspace ref :token '(:value "t-1") :text text)))

(ert-deftest agent-repl-test-host-evaluate-answers-with-the-token-and-the-outcome ()
  "An evaluation is answered naming its workspace, with its token unchanged."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--evaluate (agent-repl-test-host--ref) "(+ 1 2)")
    ;; Assert
    (let ((request (agent-repl-test-host--evaluation-call)))
      (should (equal (plist-get request :workspace) (agent-repl-test-host--ref)))
      (should (equal (plist-get request :token) '(:value "t-1")))
      (should (equal (plist-get (plist-get request :outcome) :outcome)
                     '(:arm :value :value (:printed "3" :readable t)))))))

(ert-deftest agent-repl-test-host-evaluate-answers-on-the-connection-that-pushed-it ()
  "The answer goes to the daemon whose daemon stream pushed the evaluation."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9007")))
      (agent-repl-test-host--subscribe "ws-1")
      ;; Act
      (agent-repl-test-host--evaluate (agent-repl-test-host--ref) "1" conn)
      ;; Assert
      (should (eq (nth 1 (car (cl-remove-if-not
                               (lambda (call) (equal (car call) "AnswerEditorEvaluation"))
                               agent-repl-test-host--calls)))
                  conn)))))

(ert-deftest agent-repl-test-host-evaluate-runs-in-a-held-workspaces-composer ()
  "A held workspace's live composer is the buffer current while the text is evaluated."
  (agent-repl-test-host--with-harness
    (with-temp-buffer
      (rename-buffer "agent-repl-test-host-composer" t)
      (let ((composer (current-buffer)))
        (with-temp-buffer
          (cl-letf (((symbol-function 'agent-repl--ws-get)
                     (lambda (_ws key) (and (eq key :input-buffer) composer))))
            ;; Arrange
            (agent-repl-test-host--subscribe "ws-1")
            ;; Act
            (agent-repl-test-host--evaluate (agent-repl-test-host--ref) "(buffer-name)")
            ;; Assert
            (should (equal (plist-get (plist-get (plist-get (plist-get (agent-repl-test-host--evaluation-call)
                                                                       :outcome)
                                                            :outcome)
                                                 :value)
                                      :printed)
                           (prin1-to-string (buffer-name composer))))
            (should (agent-repl-test-host--logged-p
                     :info (format "buffer=%S outcome=:value" (buffer-name composer))))))))))

(ert-deftest agent-repl-test-host-evaluate-for-an-unheld-workspace-runs-in-its-directory ()
  "A workspace this editor does not hold evaluates in the editor's own buffer, at its dir.
Never in whatever buffer the user happens to be in."
  (agent-repl-test-host--with-harness
    (let ((dir (file-name-as-directory temporary-file-directory)))
      (with-temp-buffer
        (let ((user-buffer (current-buffer)))
          ;; Act
          (agent-repl-test-host--evaluate (agent-repl-test-host--ref "ws-id-folded" dir)
                                          "(list (buffer-name) default-directory)")
          ;; Assert
          (let ((printed (plist-get (plist-get (plist-get (plist-get (agent-repl-test-host--evaluation-call)
                                                                     :outcome)
                                                          :outcome)
                                               :value)
                                    :printed)))
            (should (equal printed (prin1-to-string (list " *agent-repl-evaluation*" dir))))
            (should-not (string-match-p (regexp-quote (buffer-name user-buffer)) printed))))))))

(ert-deftest agent-repl-test-host-evaluate-answers-a-read-error ()
  "Text that does not read is answered, never dropped."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--evaluate (agent-repl-test-host--ref) "(+ 1")
    ;; Assert
    (should (eq (plist-get (plist-get (plist-get (agent-repl-test-host--evaluation-call) :outcome)
                                      :outcome)
                           :arm)
                :read-error))))

(ert-deftest agent-repl-test-host-evaluate-refused-answer-is-an-error ()
  "A refused answer is recorded at ERROR with the token and the cause."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--evaluation-answer
          (list :response (list :arm :error
                                :value (list :cause (list :arm :unknown-token :value nil)))))
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--evaluate (agent-repl-test-host--ref) "1")
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :error "elisp.host.evaluation-answer-refused id=ws-id-1 token=t-1 cause=:unknown-token"))))

(ert-deftest agent-repl-test-host-evaluate-failed-answer-is-an-error ()
  "An answer the transport could not deliver is recorded at ERROR."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--evaluation-answer
          (list :failure (list :detail "connection refused")))
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--evaluate (agent-repl-test-host--ref) "1")
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :error "elisp.host.evaluation-answer-failed id=ws-id-1 token=t-1"))))

(ert-deftest agent-repl-test-host-unknown-push-arm-is-an-error ()
  "An arm nobody knows is a contract breach, never a silent drop."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :teleported :value nil))
    ;; Assert
    (should (agent-repl-test-host--logged-p :error "elisp.host.unknown-push"))))

;;;; ---- Link lifecycle ----

(ert-deftest agent-repl-test-host-link-up-registers-every-live-workspace ()
  "Re-registration after a reconnect is the NORMAL path, idempotent by dir."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (cl-letf (((symbol-function 'agent-repl--live-ws-names) (lambda () '("ws-1")))
                ((symbol-function 'agent-repl--ws-get) (lambda (&rest _) "/tmp/ws-1")))
        ;; Act
        (agent-repl-host-on-link-up conn))
      ;; Assert
      (should (member "/tmp/ws-1" (agent-repl-test-host--registered-dirs conn))))))

(ert-deftest agent-repl-test-host-link-up-does-not-warn-about-a-pseudo-perspective ()
  "persp-mode's own `none' is not a workspace, so skipping it is not a fault.
It warned `link-up-skipped ws=none reason=no-dir' on every single
link-up, which teaches a reader to ignore the warnings that matter.  The
filter now lives in `agent-repl--live-ws-names', so this drives the REAL
registry rather than a stub: a pseudo perspective cannot reach the walk."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001"))
          (persp-nil-name "none")
          (agent-repl--workspaces (make-hash-table :test #'equal)))
      (puthash "none" '(:repl-state :inactive) agent-repl--workspaces)
      (puthash "ws-1" '(:project-dir "/tmp/ws-1") agent-repl--workspaces)
      ;; Act
      (agent-repl-host-on-link-up conn)
      ;; Assert
      (should-not (agent-repl-test-host--logged-p
                   :warn "elisp.host.link-up-skipped")))))

(ert-deftest agent-repl-test-host-link-up-still-registers-the-real-workspace ()
  "Filtering the pseudo names must not cost the workspace beside them."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001"))
          (persp-nil-name "none")
          (agent-repl--workspaces (make-hash-table :test #'equal)))
      (puthash "none" '(:repl-state :inactive) agent-repl--workspaces)
      (puthash "ws-1" '(:project-dir "/tmp/ws-1") agent-repl--workspaces)
      ;; Act
      (agent-repl-host-on-link-up conn)
      ;; Assert
      (should (member "/tmp/ws-1" (agent-repl-test-host--registered-dirs conn))))))

(ert-deftest agent-repl-test-host-link-up-still-warns-about-a-real-workspace-with-no-dir ()
  "A REAL workspace missing its directory is an anomaly and keeps warning."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001"))
          (persp-nil-name "none"))
      (cl-letf (((symbol-function 'agent-repl--live-ws-names)
                 (lambda () '("none" "ws-1")))
                ((symbol-function 'agent-repl--ws-get) (lambda (&rest _) nil)))
        ;; Act
        (agent-repl-host-on-link-up conn))
      ;; Assert
      (should (agent-repl-test-host--logged-p
               :warn "elisp.host.link-up-skipped ws=ws-1")))))

(ert-deftest agent-repl-test-host-link-up-subscribes-after-registering ()
  "Register then subscribe: the subscription is addressed by the minted ref."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (cl-letf (((symbol-function 'agent-repl--live-ws-names) (lambda () '("ws-1")))
                ((symbol-function 'agent-repl--ws-get) (lambda (&rest _) "/tmp/ws-1")))
        ;; Act
        (agent-repl-host-on-link-up conn))
      ;; Assert
      (should (equal (plist-get (agent-repl-host-stream "ws-1") :ref)
                     (agent-repl-test-host--ref))))))

(ert-deftest agent-repl-test-host-link-up-reloads-no-page ()
  "Every daemon serves one shared address, so a relaunch leaves the page to reopen its own streams."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (cl-letf (((symbol-function 'agent-repl--live-ws-names) (lambda () '("ws-1")))
                ((symbol-function 'agent-repl--ws-get) (lambda (&rest _) "/tmp/ws-1")))
        ;; Act
        (agent-repl-host-on-link-up conn))
      ;; Assert
      (should-not (assq :reload agent-repl-test-host--effects))
      (should (agent-repl-test-host--logged-p
               :info "elisp.host.link-up-registered ws=ws-1 address=\"127.0.0.1:9001\"")))))
(ert-deftest agent-repl-test-host-link-up-register-failure-repoints-nothing ()
  "A workspace the new daemon would not register is not re-pointed at it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (setq agent-repl-test-host--register-answer
            (list :response (list :arm :error :value (list :message "no"))))
      (cl-letf (((symbol-function 'agent-repl--live-ws-names) (lambda () '("ws-1")))
                ((symbol-function 'agent-repl--ws-get) (lambda (&rest _) "/tmp/ws-1")))
        ;; Act
        (agent-repl-host-on-link-up conn))
      ;; Assert
      (should (null (assq :reload agent-repl-test-host--effects))))))

(ert-deftest agent-repl-test-host-link-up-skips-a-workspace-with-no-dir ()
  "A workspace with no directory has nothing to register."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001"))
          (logged-workspace nil))
      (cl-letf (((symbol-function 'agent-repl--live-ws-names) (lambda () '("ws-1")))
                ((symbol-function 'agent-repl--ws-get) (lambda (&rest _) nil))
                ((symbol-function 'agent-repl--emit-warn)
                 (lambda (ws &rest _args) (setq logged-workspace ws))))
        ;; Act
        (agent-repl-host-on-link-up conn))
      ;; Assert
      (should (null agent-repl-test-host--calls))
      (should (agent-repl--central-log-scope-reason logged-workspace)))))

(ert-deftest agent-repl-test-host-link-up-reselects-the-dir-the-user-stood-in ()
  "Emacs owns the user's selection across a daemon restart.
A relaunched daemon stamps `current' on whichever workspace re-registered
first — here ws-2, walked first — so Emacs says again what the user
chose, addressed by the DIR, since the ids were re-minted."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (setq agent-repl-host-last-selected-id "id-before-the-outage"
            agent-repl-test-host--current-ws "ws-1")
      (cl-letf (((symbol-function 'agent-repl--live-ws-names)
                 (lambda () '("ws-2" "ws-1")))
                ((symbol-function 'agent-repl--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'agent-repl--ws-by-ref-id)
                 (lambda (id) (and (equal id "id-before-the-outage") "ws-1")))
                ((symbol-function 'agent-repl--ws-switch) (lambda (&rest _) nil)))
        ;; Act
        (agent-repl-host-on-link-up conn))
      ;; Assert
      (should (agent-repl-test-host--logged-p
               :info "elisp.host.link-up-reselect ws=ws-1")))))

(ert-deftest agent-repl-test-host-link-up-reasserts-a-selection-a-leaving-daemon-answered ()
  "A select the leaving daemon answered `standing_down' is asked of the next one."
  (agent-repl-test-host--with-harness
    ;; Arrange: the frame shows ws-2; the user's select of ws-1 reached a
    ;; daemon that was standing down.
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--current-ws "ws-2"
          agent-repl-test-host--select-answer (agent-repl-test-host--standing-down-answer))
    (agent-repl-host-select "ws-1")
    (setq agent-repl-test-host--select-answer
          (list :response (list :arm :success :value (list :roster-revision 0))))
    (let ((conn (agent-repl-connect-open "127.0.0.1:9002")))
      (cl-letf (((symbol-function 'agent-repl--live-ws-names)
                 (lambda () '("ws-2" "ws-1")))
                ((symbol-function 'agent-repl--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'agent-repl--ws-by-ref-id)
                 (lambda (id) (and (equal id "ws-id-1") "ws-1")))
                ((symbol-function 'agent-repl--ws-switch) (lambda (&rest _) nil)))
        ;; Act: the next daemon's link comes up.
        (agent-repl-host-on-link-up conn)))
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :info "elisp.host.link-up-reselect ws=ws-1"))))

(ert-deftest agent-repl-test-host-link-up-reasserts-a-selection-still-in-flight ()
  "A select still unanswered when the link comes up is the one re-asserted.
Its failure can land after the link-up, so the id recorded before it
names the workspace the user already left."
  (agent-repl-test-host--with-harness
    ;; Arrange: ws-2's select was acknowledged; the user's select of ws-1
    ;; is still in flight as the next daemon's link comes up.
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (setq agent-repl-host-last-selected-id "ws-id-2"
            agent-repl-host--select-in-flight '(:id "ws-id-1" :dir "/tmp/ws-1")
            agent-repl-test-host--current-ws "ws-1")
      (cl-letf (((symbol-function 'agent-repl--live-ws-names)
                 (lambda () '("ws-2" "ws-1")))
                ((symbol-function 'agent-repl--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'agent-repl--ws-by-ref-id)
                 (lambda (id) (and (equal id "ws-id-2") "ws-2")))
                ((symbol-function 'agent-repl--ws-switch) (lambda (&rest _) nil)))
        ;; Act
        (agent-repl-host-on-link-up conn))
      ;; Assert
      (should (agent-repl-test-host--logged-p
               :info "elisp.host.link-up-reselect ws=ws-1")))))

(ert-deftest agent-repl-test-host-selected-dir-prefers-a-queued-selection ()
  "A selection queued behind the one in flight is the user's newest choice."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-host-last-selected-id "ws-id-1"
          agent-repl-host--select-in-flight '(:id "ws-id-2" :dir "/tmp/ws-2")
          agent-repl-host--select-queued (list '(:id "ws-id-3" :dir "/tmp/ws-3")))
    (cl-letf (((symbol-function 'agent-repl--ws-get)
               (lambda (ws _key) (concat "/tmp/" ws)))
              ((symbol-function 'agent-repl--ws-by-ref-id)
               (lambda (_id) "ws-1")))
      ;; Act / Assert
      (should (equal (agent-repl-host--selected-dir) "/tmp/ws-3")))))

(ert-deftest agent-repl-test-host-selected-dir-reads-the-recorded-id-with-nothing-pending ()
  "With no selection pending, the id Emacs last recorded decides."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-host-last-selected-id "ws-id-1"
          agent-repl-test-host--current-ws "ws-2")
    (cl-letf (((symbol-function 'agent-repl--ws-get)
               (lambda (ws _key) (concat "/tmp/" ws)))
              ((symbol-function 'agent-repl--ws-by-ref-id)
               (lambda (id) (and (equal id "ws-id-1") "ws-1"))))
      ;; Act / Assert
      (should (equal (agent-repl-host--selected-dir) "/tmp/ws-1")))))

(ert-deftest agent-repl-test-host-link-up-reselect-waits-for-every-registration ()
  "The re-assertion comes AFTER the last workspace re-registered.
Asserting it earlier would let the workspaces still registering behind it
stamp `current' again and undo the user's selection."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (setq agent-repl-host-last-selected-id "id-before-the-outage"
            agent-repl-test-host--current-ws "ws-1")
      (cl-letf (((symbol-function 'agent-repl--live-ws-names)
                 (lambda () '("ws-1" "ws-2")))
                ((symbol-function 'agent-repl--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'agent-repl--ws-by-ref-id)
                 (lambda (id) (and (equal id "id-before-the-outage") "ws-1")))
                ((symbol-function 'agent-repl--ws-switch) (lambda (&rest _) nil)))
        ;; Act
        (agent-repl-host-on-link-up conn))
      ;; Assert
      (let ((entries (mapcar #'cdr (reverse agent-repl-test-host--logs))))
        (should (< (seq-position entries "elisp.host.link-up-registered ws=ws-2 address=\"127.0.0.1:9001\"")
                   (seq-position entries "elisp.host.link-up-reselect ws=ws-1 dir=\"/tmp/ws-1\"")))))))

(ert-deftest agent-repl-test-host-link-up-reselect-holds-the-frame-until-acknowledged ()
  "The suppression roster.el reads is released on the re-select's ack.
A suppression that outlived its re-select would deafen Emacs to the
user's next sidebar click."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (setq agent-repl-host-last-selected-id "id-before-the-outage"
            agent-repl-test-host--current-ws "ws-1")
      (cl-letf (((symbol-function 'agent-repl--live-ws-names) (lambda () '("ws-1")))
                ((symbol-function 'agent-repl--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'agent-repl--ws-by-ref-id)
                 (lambda (id) (and (equal id "id-before-the-outage") "ws-1")))
                ((symbol-function 'agent-repl--ws-switch) (lambda (&rest _) nil)))
        ;; Act
        (agent-repl-host-on-link-up conn))
      ;; Assert
      (should (null agent-repl-host-reselect-pending)))))

(ert-deftest agent-repl-test-host-link-up-reselect-releases-the-frame-on-a-refusal ()
  "A refused re-select still releases the frame, and says so."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (setq agent-repl-host-last-selected-id "id-before-the-outage"
            agent-repl-test-host--current-ws "ws-1"
            agent-repl-test-host--select-answer
            (list :response (list :arm :error :value (list :message "no"))))
      (cl-letf (((symbol-function 'agent-repl--live-ws-names) (lambda () '("ws-1")))
                ((symbol-function 'agent-repl--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'agent-repl--ws-by-ref-id)
                 (lambda (id) (and (equal id "id-before-the-outage") "ws-1")))
                ((symbol-function 'agent-repl--ws-switch) (lambda (&rest _) nil)))
        ;; Act
        (agent-repl-host-on-link-up conn))
      ;; Assert
      (should (null agent-repl-host-reselect-pending)))))

(ert-deftest agent-repl-test-host-link-up-reselect-brings-the-frame-to-the-selection ()
  "The frame follows the user's own selection, not the walk order."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001"))
          (switched nil))
      (setq agent-repl-host-last-selected-id "id-before-the-outage"
            agent-repl-test-host--current-ws "ws-2")
      (cl-letf (((symbol-function 'agent-repl--live-ws-names)
                 (lambda () '("ws-2" "ws-1")))
                ((symbol-function 'agent-repl--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'agent-repl--ws-by-ref-id)
                 (lambda (id) (and (equal id "id-before-the-outage") "ws-1")))
                ((symbol-function 'agent-repl--ws-switch)
                 (lambda (ws &rest _) (push ws switched))))
        ;; Act
        (agent-repl-host-on-link-up conn))
      ;; Assert
      (should (equal switched '("ws-1"))))))

(ert-deftest agent-repl-test-host-link-up-reselect-moves-the-frame-as-an-automatic-switch ()
  "Restoring the user's own selection is not a new switch by the user."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001"))
          (automatic nil))
      (setq agent-repl-host-last-selected-id "id-before-the-outage"
            agent-repl-test-host--current-ws "ws-2")
      (cl-letf (((symbol-function 'agent-repl--live-ws-names)
                 (lambda () '("ws-2" "ws-1")))
                ((symbol-function 'agent-repl--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'agent-repl--ws-by-ref-id)
                 (lambda (id) (and (equal id "id-before-the-outage") "ws-1")))
                ((symbol-function 'agent-repl--ws-switch)
                 (lambda (&rest _) (setq automatic agent-repl-host-automatic-switch))))
        ;; Act
        (agent-repl-host-on-link-up conn))
      ;; Assert
      (should automatic))))

(ert-deftest agent-repl-test-host-link-up-reselect-reports-a-workspace-that-did-not-come-back ()
  "A selection whose workspace the new daemon refused is reported, not moved.
The frame stays on the live workspace it is already standing on rather
than being handed an arbitrary substitute."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001"))
          (switched nil))
      (setq agent-repl-host-last-selected-id "id-before-the-outage"
            agent-repl-test-host--current-ws "ws-2"
            agent-repl-test-host--register-answer
            (list :response (list :arm :error :value (list :message "gone"))))
      (cl-letf (((symbol-function 'agent-repl--live-ws-names)
                 (lambda () '("ws-2" "ws-1")))
                ((symbol-function 'agent-repl--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'agent-repl--ws-by-ref-id)
                 (lambda (id) (and (equal id "id-before-the-outage") "ws-1")))
                ((symbol-function 'agent-repl--ws-switch)
                 (lambda (ws &rest _) (push ws switched))))
        ;; Act
        (agent-repl-host-on-link-up conn))
      ;; Assert
      (should (agent-repl-test-host--logged-p :warn "elisp.host.link-up-reselect-lost"))
      (should (null switched)))))

(ert-deftest agent-repl-test-host-link-up-with-no-selection-reselects-nothing ()
  "A session that never selected anything has nothing to re-assert."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (cl-letf (((symbol-function 'agent-repl--live-ws-names) (lambda () '("ws-1")))
                ((symbol-function 'agent-repl--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'agent-repl--ws-by-ref-id) (lambda (_id) nil))
                ((symbol-function 'agent-repl--ws-switch) (lambda (&rest _) nil)))
        ;; Act
        (agent-repl-host-on-link-up conn))
      ;; Assert
      (should (agent-repl-test-host--logged-p
               :log "elisp.host.link-up-reselect-skipped")))))

(ert-deftest agent-repl-test-host-link-down-drops-the-stream ()
  "A dead connection carries no subscription."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (agent-repl-test-host--subscribe "ws-1" conn)
      ;; Act
      (agent-repl-host-on-link-down conn)
      ;; Assert
      (should (null (agent-repl-host-stream "ws-1"))))))

(ert-deftest agent-repl-test-host-planned-link-down-is-recorded-at-info ()
  "A link the daemon announced the end of goes down at INFO."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (agent-repl-test-host--subscribe "ws-1" conn)
      ;; Act
      (let ((agent-repl-link-down-planned t))
        (agent-repl-host-on-link-down conn))
      ;; Assert
      (should (agent-repl-test-host--logged-p
               :info "elisp.host.link-down workspaces=1 planned=t")))))

(ert-deftest agent-repl-test-host-planned-link-down-writes-no-warning ()
  "A planned link-down never writes the WARNING of a lost link."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (agent-repl-test-host--subscribe "ws-1" conn)
      ;; Act
      (let ((agent-repl-link-down-planned t))
        (agent-repl-host-on-link-down conn))
      ;; Assert
      (should-not (agent-repl-test-host--logged-p :warn "elisp.host.link-down")))))

(ert-deftest agent-repl-test-host-unannounced-link-down-is-a-warning ()
  "A link that died with no word from its daemon stays a WARNING."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (agent-repl-test-host--subscribe "ws-1" conn)
      ;; Act
      (agent-repl-host-on-link-down conn)
      ;; Assert
      (should (agent-repl-test-host--logged-p
               :warn "elisp.host.link-down workspaces=1 planned=nil")))))

(ert-deftest agent-repl-test-host-link-down-keeps-the-last-state ()
  "The pushed state is the newest fact Emacs has; an outage must not blank it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (agent-repl-test-host--subscribe "ws-1" conn)
      (agent-repl-test-host--push
       "ws-1" (list :arm :host :value (agent-repl-test-host--composer :open)))
      ;; Act
      (agent-repl-host-on-link-down conn)
      ;; Assert
      (should (eq (agent-repl-host-composer-gate "ws-1") :open)))))

(ert-deftest agent-repl-test-host-link-down-leaves-other-connections-alone ()
  "Only the streams the dead connection carried are dropped."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((dead (agent-repl-connect-open "127.0.0.1:9001"))
          (other (agent-repl-connect-open "127.0.0.1:9002")))
      (agent-repl-test-host--subscribe "ws-1" dead)
      (agent-repl-test-host--subscribe "ws-2" other)
      ;; Act
      (agent-repl-host-on-link-down dead)
      ;; Assert
      (should (agent-repl-host-stream "ws-2")))))

(ert-deftest agent-repl-test-host-forget-drops-the-workspace-entirely ()
  "Tearing a tab down is a VIEW act; the entry goes with it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-forget "ws-1")
    ;; Assert
    (should (null (agent-repl-host-ref "ws-1")))))


;;;; ---- Handover refusals answered by a per-workspace rpc ----

(ert-deftest agent-repl-test-host-transferring-away-adopts-on-the-named-daemon ()
  "A verb's `transferring_away' is the same fact as a `transferred' push."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((successor (agent-repl-connect-open "127.0.0.1:9100")))
      (setq agent-repl-test-host--successor successor)
      (agent-repl-test-host--subscribe "ws-1")
      ;; Act
      (agent-repl-host-handle-refusal
       "ws-1" '(:arm :transferring-away :value (:address "127.0.0.1:9100")))
      ;; Assert
      (should (equal (car agent-repl-test-host--calls)
                     (list "AdoptHostWorkspace" successor
                           (list :workspace (agent-repl-test-host--ref))))))))

(ert-deftest agent-repl-test-host-transferring-away-resubscribes-on-the-successor ()
  "The adopt is followed by cancel-then-subscribe, the one contract order."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100"))
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-handle-refusal
     "ws-1" '(:arm :transferring-away :value (:address "127.0.0.1:9100")))
    ;; Assert
    (should (eq (plist-get (car agent-repl-test-host--streams) :conn)
                agent-repl-test-host--successor))))

(ert-deftest agent-repl-test-host-transferring-away-does-not-redial-the-standing-successor ()
  "A successor already standing at the named address is dialed again by nobody."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100"))
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-handle-refusal
     "ws-1" '(:arm :transferring-away :value (:address "127.0.0.1:9100")))
    ;; Assert
    (should (null agent-repl-test-host--dialled))))

(ert-deftest agent-repl-test-host-transferring-away-without-an-address-is-an-error ()
  "The address is the whole content of the arm; without it nothing can act."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-handle-refusal "ws-1" '(:arm :transferring-away :value nil))
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :error "elisp.host.transferring-away-without-address"))))

(ert-deftest agent-repl-test-host-transferring-away-with-a-blank-address-is-an-error ()
  "`address' is a plain string, so the daemon's zero value is the empty one."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-handle-refusal "ws-1" '(:arm :transferring-away :value (:address "")))
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :error "elisp.host.transferring-away-without-address"))))

(ert-deftest agent-repl-test-host-transferring-away-with-a-blank-address-dials-nothing ()
  "Dialing the empty address would be inventing a daemon."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-handle-refusal "ws-1" '(:arm :transferring-away :value (:address "")))
    ;; Assert
    (should (null agent-repl-test-host--dialled))))

(ert-deftest agent-repl-test-host-adopt-transferring-away-goes-to-the-handover ()
  "AdoptHostWorkspace is a per-workspace rpc and carries the handover arms too."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
          agent-repl-test-host--adopt-answer
          (list :response
                (list :arm :error
                      :value (list :cause (list :arm :transferring-away
                                                :value (list :address "127.0.0.1:9200"))))))
    (agent-repl-test-host--subscribe "ws-1")
    (let ((seen nil))
      (cl-letf (((symbol-function 'agent-repl-host-handle-refusal)
                 (lambda (_ws arm) (setq seen arm))))
        ;; Act
        (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
        ;; Assert
        (should (equal (plist-get seen :value) (list :address "127.0.0.1:9200")))))))

(ert-deftest agent-repl-test-host-adopt-not-yet-adopted-is-not-an-error ()
  "The successor is still finishing its takeover; nothing has failed."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
          agent-repl-test-host--adopt-answer
          (list :response
                (list :arm :error
                      :value (list :cause (list :arm :not-yet-adopted :value nil)))))
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
    ;; Assert
    (should-not (agent-repl-test-host--logged-p :error "elisp.host.adopt-refused"))))

(ert-deftest agent-repl-test-host-adopt-not-yet-adopted-retries-off-a-timer ()
  "The retry is SCHEDULED: re-adopting from inside the answer would spin."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
          agent-repl-test-host--adopt-answer
          (list :response
                (list :arm :error
                      :value (list :cause (list :arm :not-yet-adopted :value nil)))))
    (agent-repl-test-host--subscribe "ws-1")
    (let ((scheduled nil))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (delay _repeat fn &rest args)
                   (setq scheduled (cons delay (cons fn args))))))
        ;; Act
        (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
        ;; Assert
        (should (eq (nth 1 scheduled) #'agent-repl-host-handle-refusal))))))

(ert-deftest agent-repl-test-host-adopt-transfer-deferred-is-info-not-an-error ()
  "The incumbent took the workspace back; that is news, not a failure."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
          agent-repl-test-host--adopt-answer
          (list :response
                (list :arm :error
                      :value (list :cause (list :arm :transfer-deferred :value nil)))))
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
    ;; Assert
    (should-not (agent-repl-test-host--logged-p :error "elisp.host.adopt-refused"))
    (should (agent-repl-test-host--logged-p :info "elisp.host.adopt-transfer-deferred"))))

(ert-deftest agent-repl-test-host-adopt-transfer-deferred-schedules-no-retry ()
  "Nothing changes until the incumbent's next `transferred' push, so no
retry is scheduled: retrying flipped the webview between the daemons."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
          agent-repl-test-host--adopt-answer
          (list :response
                (list :arm :error
                      :value (list :cause (list :arm :transfer-deferred :value nil)))))
    (agent-repl-test-host--subscribe "ws-1")
    (let ((scheduled nil))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (delay _repeat fn &rest args)
                   (push (cons delay (cons fn args)) scheduled))))
        ;; Act
        (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
        ;; Assert
        (should-not scheduled)))))

(ert-deftest agent-repl-test-host-not-yet-adopted-is-info-not-an-error ()
  "The successor simply has not taken the workspace over yet."
  (agent-repl-test-host--with-harness
    (setq agent-repl-test-host--live (agent-repl-connect-open "127.0.0.1:9001"))
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-handle-refusal "ws-1" '(:arm :not-yet-adopted :value nil))
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.not-yet-adopted"))))

(ert-deftest agent-repl-test-host-not-yet-adopted-retries-on-the-standing-successor ()
  "With the successor already accepted the adopt is simply walked again."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((successor (agent-repl-connect-open "127.0.0.1:9100")))
      (setq agent-repl-test-host--successor successor)
      (agent-repl-test-host--subscribe "ws-1")
      ;; Act
      (agent-repl-host-handle-refusal "ws-1" '(:arm :not-yet-adopted :value nil))
      ;; Assert
      (should (equal (car agent-repl-test-host--calls)
                     (list "AdoptHostWorkspace" successor
                           (list :workspace (agent-repl-test-host--ref))))))))

(defconst agent-repl-test-host--served-elsewhere
  '(:arm :not-yet-adopted :value (:address "127.0.0.1:6666"))
  "A `not_yet_adopted' naming the daemon that serves the workspace meanwhile.")

(defmacro agent-repl-test-host--with-serving-conns (&rest body)
  "Run BODY with no connection kept for a serving daemon yet."
  (declare (indent 0))
  `(let ((agent-repl-link--serving-conns (make-hash-table :test #'equal)))
     ,@body))

(ert-deftest agent-repl-test-host-a-refusal-naming-a-daemon-is-routed-at-once ()
  "A `not_yet_adopted' naming the serving daemon is not put off to a timer."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-serving-conns
      (let ((scheduled nil) (handled nil))
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (&rest args) (push args scheduled)))
                  ((symbol-function 'agent-repl-host-handle-refusal)
                   (lambda (ws arm) (push (list ws arm) handled))))
          ;; Act
          (agent-repl-host--on-refused "ws-1" "open"
                                       (list :cause agent-repl-test-host--served-elsewhere))
          ;; Assert
          (should (equal (list scheduled handled)
                         (list nil (list (list "ws-1" agent-repl-test-host--served-elsewhere))))))))))

(ert-deftest agent-repl-test-host-a-select-refused-naming-a-daemon-is-marked-to-send-again ()
  "A selection a handover refused is marked to be sent again where it is served."
  (agent-repl-test-host--with-harness
    (let ((agent-repl-host--reselect-on-reattach nil))
      (cl-letf (((symbol-function 'agent-repl-host-handle-refusal) #'ignore))
        ;; Act
        (agent-repl-host--on-refused "ws-1" "select"
                                     (list :cause agent-repl-test-host--served-elsewhere))
        ;; Assert
        (should (equal agent-repl-host--reselect-on-reattach "ws-1"))))))

(ert-deftest agent-repl-test-host-a-reattach-sends-the-refused-selection-again ()
  "The reattach of the workspace whose selection was refused selects it again."
  (agent-repl-test-host--with-harness
    (let ((agent-repl-host--reselect-on-reattach "ws-1") (selected nil))
      (cl-letf (((symbol-function 'agent-repl-host-select)
                 (lambda (ws &rest _) (push ws selected))))
        ;; Act
        (agent-repl-host--reselect-after-reattach "ws-1")
        ;; Assert
        (should (equal (list selected agent-repl-host--reselect-on-reattach) '(("ws-1") nil)))))))

(ert-deftest agent-repl-test-host-another-workspaces-reattach-sends-no-selection ()
  "Only the workspace whose selection was refused is selected again."
  (agent-repl-test-host--with-harness
    (let ((agent-repl-host--reselect-on-reattach "ws-1") (selected nil))
      (cl-letf (((symbol-function 'agent-repl-host-select)
                 (lambda (ws &rest _) (push ws selected))))
        ;; Act
        (agent-repl-host--reselect-after-reattach "ws-2")
        ;; Assert
        (should (equal (list selected agent-repl-host--reselect-on-reattach) '(nil "ws-1")))))))

(ert-deftest agent-repl-test-host-a-select-refused-by-the-daemon-already-serving-is-not-sent-again ()
  "A selection refused by the very daemon named is not sent again, or it loops."
  (agent-repl-test-host--with-harness
    (setq agent-repl-test-host--live (agent-repl-connect-open "127.0.0.1:9001"))
    (agent-repl-test-host--with-serving-conns
      (let ((agent-repl-host--reselect-on-reattach "ws-1"))
        ;; Arrange
        (agent-repl-test-host--subscribe "ws-1" (agent-repl-connect-open "127.0.0.1:6666"))
        ;; Act
        (agent-repl-host-handle-refusal "ws-1" agent-repl-test-host--served-elsewhere)
        ;; Assert
        (should (null agent-repl-host--reselect-on-reattach))))))

(defun agent-repl-test-host--unknown-workspace-answer (forget)
  "Send ws-1's page-state report, answered `unknown_workspace'.
FORGET non-nil forgets ws-1 while the call is in flight, as the teardown
a daemon drop causes does.  Answers t when ON-NOT-SENT was called."
  (agent-repl-test-host--subscribe "ws-1")
  (let ((not-sent nil))
    (agent-repl-host--send-subject-verb
     "ws-1" "page-state"
     (lambda (_conn _request &rest keys)
       (when forget (agent-repl-host-forget "ws-1"))
       (funcall (plist-get keys :on-response)
                '(:arm :error :value (:cause (:arm :unknown-workspace :value nil)))))
     #'ignore (lambda () (setq not-sent t)))
    not-sent))

(ert-deftest agent-repl-test-host-unknown-workspace-after-forget-is-info ()
  "A call the daemon answers `unknown_workspace' after WS was forgotten is news, not an error."
  (agent-repl-test-host--with-harness
    ;; Arrange / Act
    (agent-repl-test-host--unknown-workspace-answer t)
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.page-state-after-forget ws=ws-1"))
    (should-not (agent-repl-test-host--logged-p :error "elisp.host.page-state-refused"))))

(ert-deftest agent-repl-test-host-unknown-workspace-after-forget-still-ends-the-call ()
  "The forgotten workspace's call still ends: ON-NOT-SENT runs, so a serial queue moves on."
  (agent-repl-test-host--with-harness
    ;; Arrange / Act
    (let ((not-sent (agent-repl-test-host--unknown-workspace-answer t)))
      ;; Assert
      (should not-sent))))

(ert-deftest agent-repl-test-host-unknown-workspace-while-held-is-an-error ()
  "An `unknown_workspace' for a workspace this editor still holds is a refusal at ERROR."
  (agent-repl-test-host--with-harness
    ;; Arrange / Act
    (agent-repl-test-host--unknown-workspace-answer nil)
    ;; Assert
    (should (agent-repl-test-host--logged-p :error "elisp.host.page-state-refused ws=ws-1"))
    (should-not (agent-repl-test-host--logged-p :info "page-state-after-forget"))))

(ert-deftest agent-repl-test-host-another-arm-after-forget-is-an-error ()
  "Only `unknown_workspace' is the forget's news: another arm after a forget stays an error."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-host-forget "ws-1")
    ;; Act
    (agent-repl-host--on-refused "ws-1" "page-state" '(:cause (:arm :workspace-ref-mismatch :value nil)))
    ;; Assert
    (should (agent-repl-test-host--logged-p :error "elisp.host.page-state-refused ws=ws-1"))))

(ert-deftest agent-repl-test-host-unknown-refusal-arm-is-an-error ()
  "An arm that is not a handover refusal is a contract breach."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-handle-refusal "ws-1" '(:arm :budget-exceeded :value nil))
    ;; Assert
    (should (agent-repl-test-host--logged-p :error "elisp.host.unknown-refusal-arm"))))

;;;; ---- The handover leaves the page alone ----

(ert-deftest agent-repl-test-host-adoption-walks-adopt-cancel-subscribe ()
  "THE ORDER IS THE CONTRACT: adopt, then cancel, then subscribe, and no reload.
The page is the rendezvous\='s other participant, and it adopts itself in
place on its own transfer notice, so the host\='s adopt waits on no reload."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100"))
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--walk nil)
    ;; Act
    (agent-repl-test-host--push "ws-1" '(:arm :transferred :value nil))
    ;; Assert
    (should (equal (reverse agent-repl-test-host--walk)
                   '(:adopt :cancel :subscribe)))))
(ert-deftest agent-repl-test-host-adoption-reloads-no-page ()
  "An adoption navigates no page."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100"))
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" '(:arm :transferred :value nil))
    ;; Assert
    (should (= 0 (length (seq-filter (lambda (e) (eq (car-safe e) :reload))
                                     agent-repl-test-host--effects))))))

(ert-deftest agent-repl-test-host-failed-adopt-puts-the-conn-back-on-the-old-daemon ()
  "A TRANSPORT failure that ends the walk puts the connection back, and reloads no page."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((old (agent-repl-connect-open "127.0.0.1:9001")))
      (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
            agent-repl-test-host--adopt-answer
            (list :failure (list :kind :transport :message "AdoptHostWorkspace: no HTTP response"
                                 :unreached t)))
      (agent-repl-test-host--subscribe "ws-1" old)
      ;; Act
      (agent-repl-test-host--push "ws-1" '(:arm :transferred :value nil))
      ;; Assert
      (should (eq (agent-repl-host-conn "ws-1") old))
      (should-not (assq :reload agent-repl-test-host--effects)))))

(ert-deftest agent-repl-test-host-refused-adopt-leaves-the-conn-on-the-old-daemon ()
  "Moving `:conn' on a refusal would point the page at a daemon that said no."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((old (agent-repl-connect-open "127.0.0.1:9001")))
      (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100")
            agent-repl-test-host--adopt-answer
            (list :response (list :arm :error :value (list :message "no"))))
      (agent-repl-test-host--subscribe "ws-1" old)
      ;; Act
      (agent-repl-test-host--push "ws-1" '(:arm :transferred :value nil))
      ;; Assert
      (should (eq (agent-repl-host-conn "ws-1") old)))))

(ert-deftest agent-repl-test-host-transferring-away-reloads-no-page ()
  "The refusal path is the same walk, so it reloads no page either."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100"))
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-handle-refusal
     "ws-1" '(:arm :transferring-away :value (:address "127.0.0.1:9100")))
    ;; Assert
    (should (= 0 (length (seq-filter (lambda (e) (eq (car-safe e) :reload))
                                     agent-repl-test-host--effects))))))

(ert-deftest agent-repl-test-host-transferred-adopts-the-recorded-successor ()
  "A `transferred' push adopts onto the link\='s RECORDED successor.
`HostWorkspaceTransferred' is EMPTY on the wire, so the push names no
daemon: the successor is the one `shutdown_announced{address}' already
made the link dial and accept.  Nothing is dialed here."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((successor (agent-repl-connect-open "127.0.0.1:9100")))
      (setq agent-repl-test-host--successor successor)
      (agent-repl-test-host--subscribe "ws-1")
      ;; Act
      (agent-repl-test-host--push "ws-1" '(:arm :transferred :value nil))
      ;; Assert
      (should (eq (nth 1 (assoc "AdoptHostWorkspace" agent-repl-test-host--calls))
                  successor)))))

(ert-deftest agent-repl-test-host-transferred-dials-nobody ()
  "The `transferred' push dials NO daemon of its own.
The message is empty, so there is no address to dial toward: a dial here
could only be invented, and the link already holds the accepted successor."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100"))
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" '(:arm :transferred :value nil))
    ;; Assert
    (should (null agent-repl-test-host--dialled))))

;;;; ---- Subscription acceptance ----

(ert-deftest agent-repl-test-host-subscribe-alone-is-not-subscribed ()
  "A spawn is not an acceptance: nothing may claim the watch stands yet."
  (agent-repl-test-host--with-harness
    ;; Arrange / Act
    (agent-repl-test-host--subscribe "ws-1")
    ;; Assert
    (should (null (agent-repl-test-host--logged-p :info "elisp.host.subscribed")))))

(ert-deftest agent-repl-test-host-acceptance-logs-subscribed ()
  "The daemon accepting the watch is what puts `subscribed' on the record."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((record (agent-repl-test-host--subscribe "ws-1")))
      ;; Act
      (funcall (plist-get record :on-open))
      ;; Assert
      (should (agent-repl-test-host--logged-p :info "elisp.host.subscribed")))))

(ert-deftest agent-repl-test-host-acceptance-names-the-method ()
  "The subscribed record says WHICH subscription was accepted."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((record (agent-repl-test-host--subscribe "ws-1")))
      ;; Act
      (funcall (plist-get record :on-open))
      ;; Assert
      (should (agent-repl-test-host--logged-p :info "method=\"WatchHostWorkspace\"")))))

(ert-deftest agent-repl-test-host-acceptance-sends-the-page-restatement ()
  "The acceptance's restatement reaches the daemon as a ReportPageState."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((record (agent-repl-test-host--subscribe "ws-1")))
      ;; Act
      (funcall (plist-get record :on-open))
      ;; Assert
      (should (equal (mapcar #'car agent-repl-test-host--page-states) '("ReportPageState")))
      (should (equal (plist-get (nth 2 (car agent-repl-test-host--page-states)) :report)
                     '(:arm :not-held :value nil))))))

(ert-deftest agent-repl-test-host-acceptance-restates-the-page ()
  "The daemon accepting the watch is when the workspace's page state is restated."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((record (agent-repl-test-host--subscribe "ws-1"))
          (restated nil))
      (cl-letf (((symbol-function 'agent-repl-page-report-restate)
                 (lambda (ws) (push ws restated))))
        ;; Act
        (funcall (plist-get record :on-open))
        ;; Assert
        (should (equal restated '("ws-1")))))))

(ert-deftest agent-repl-test-host-a-subject-verb-carries-its-extra-fields ()
  "A subject verb's extra plist rides the request beside the ref."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (let ((sent nil))
      ;; Act
      (agent-repl-host--send-subject-verb
       "ws-1" "page-state"
       (lambda (_conn request &rest _keys) (setq sent request))
       #'ignore #'ignore '(:report (:arm :not-held :value nil)))
      ;; Assert
      (should (equal (plist-get sent :report) '(:arm :not-held :value nil)))
      (should (plist-get sent :workspace)))))

;;;; ---- Teardown ----

(ert-deftest agent-repl-test-host-a-tombstoned-workspace-is-forgotten ()
  "The tombstone hook drops WS's host entry: nothing answers for it after."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (run-hook-with-args 'agent-repl-ws-del-hook "ws-1")
    ;; Assert
    (should (null (gethash "ws-1" agent-repl-host--by-name)))))

(ert-deftest agent-repl-test-host-a-tombstoned-workspace-s-stream-is-cancelled ()
  "Forgetting WS cancels its standing host stream."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (run-hook-with-args 'agent-repl-ws-del-hook "ws-1")
    ;; Assert
    (should (equal (length agent-repl-test-host--cancelled) 1))))

(ert-deftest agent-repl-test-host-a-promotion-re-registers-no-torn-down-workspace ()
  "A workspace torn down before a promotion is not walked onto the successor.
MEASURED 2026-09-29: two nuked workspaces were re-registered on a deploy's
promotion and refused with `not-a-worktree'."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((old (agent-repl-connect-open "127.0.0.1:9001"))
          (new (agent-repl-connect-open "127.0.0.1:9002")))
      (agent-repl-test-host--subscribe "ws-1" old)
      (run-hook-with-args 'agent-repl-ws-del-hook "ws-1")
      (setq agent-repl-test-host--calls nil)
      ;; Act
      (agent-repl-host-on-link-promote old new)
      ;; Assert
      (should-not (agent-repl-test-host--registered-dirs new)))))

;;;; ---- Rename ----

(ert-deftest agent-repl-test-host-rename-re-keys-the-entry ()
  "A renamed workspace answers under the NEW name."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-rename "ws-1" "ws-2")
    ;; Assert
    (should (equal (agent-repl-host-ref "ws-2") (agent-repl-test-host--ref)))))

(ert-deftest agent-repl-test-host-rename-drops-the-old-name ()
  "The old key is gone, so nothing keeps answering for a name that ended."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-rename "ws-1" "ws-2")
    ;; Assert
    (should (null (agent-repl-host-ref "ws-1")))))

(ert-deftest agent-repl-test-host-rename-carries-the-stream ()
  "The standing stream moves with the name; a teardown by NEW cancels it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-rename "ws-1" "ws-2")
    (agent-repl-host-unsubscribe "ws-2")
    ;; Assert
    (should (equal (length agent-repl-test-host--cancelled) 1))))

(ert-deftest agent-repl-test-host-rename-carries-the-conn ()
  "The owning connection moves with the name."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
      (agent-repl-test-host--subscribe "ws-1" conn)
      ;; Act
      (agent-repl-host-rename "ws-1" "ws-2")
      ;; Assert
      (should (eq (agent-repl-host-conn "ws-2") conn)))))

(ert-deftest agent-repl-test-host-a-push-after-a-rename-updates-the-new-name ()
  "The stream's own pushes reach the NEW name's gate, not a dead key's."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-host-rename "ws-1" "ws-2")
    ;; Act
    (agent-repl-host--handle-push
     "ws-2" (list :arm :host :value (agent-repl-test-host--composer :merging)))
    ;; Assert
    (should (eq (agent-repl-host-composer-gate "ws-2") :merging))))

(ert-deftest agent-repl-test-host-a-stream-callback-after-a-rename-resolves-the-new-name ()
  "The STREAM'S OWN push, not a hand-named one, must reach the NEW name's gate.
The stream outlives the rename, so a callback closed over the
subscribe-time name would keep updating the old key and the renamed tab's
gate would never advance again.  The ref id is the tab identity, so the
name is resolved from it at call time."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-host-rename "ws-1" "ws-2")
    (let ((agent-repl--workspaces (make-hash-table :test 'equal)))
      (puthash "ws-2" (list :ref (agent-repl-test-host--ref)) agent-repl--workspaces)
      ;; Act
      (agent-repl-test-host--push
       "ws-2" (list :arm :host :value (agent-repl-test-host--composer :merging)))
      ;; Assert
      (should (eq (agent-repl-host-composer-gate "ws-2") :merging)))))

(ert-deftest agent-repl-test-host-a-stream-callback-after-a-rename-leaves-the-old-name ()
  "The old name is left with nothing: the push landed on ONE gate, not two.
`:unknown' is the answer for a name that holds no host state at all, so
this is the assertion that the push did not resurrect the dead key."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-host-rename "ws-1" "ws-2")
    (let ((agent-repl--workspaces (make-hash-table :test 'equal)))
      (puthash "ws-2" (list :ref (agent-repl-test-host--ref)) agent-repl--workspaces)
      ;; Act
      (agent-repl-test-host--push
       "ws-2" (list :arm :host :value (agent-repl-test-host--composer :merging)))
      ;; Assert
      (should (eq (agent-repl-host-composer-gate "ws-1") :unknown)))))

(ert-deftest agent-repl-test-host-a-stream-callback-falls-back-when-the-id-is-gone ()
  "A ref id that no longer resolves falls back to the subscribe-time name.
A closed or tombstoned workspace has no live entry to find, and the name
the subscription was opened under is then the best the record has -- the
callback must still run rather than resolve to nil."
  (agent-repl-test-host--with-harness
    ;; Arrange: no live workspace carries this ref id.
    (agent-repl-test-host--subscribe "ws-1")
    (let ((agent-repl--workspaces (make-hash-table :test 'equal)))
      ;; Act
      (agent-repl-test-host--push
       "ws-1" (list :arm :host :value (agent-repl-test-host--composer :merging)))
      ;; Assert
      (should (eq (agent-repl-host-composer-gate "ws-1") :merging)))))

(ert-deftest agent-repl-test-host-rename-logs-the-move ()
  "Every branch records; the move is INFO with both names."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-host-rename "ws-1" "ws-2")
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.renamed"))))

(ert-deftest agent-repl-test-host-rename-of-an-unknown-workspace-is-a-noop ()
  "A rename before the first subscribe has nothing to move and is not a failure."
  (agent-repl-test-host--with-harness
    ;; Arrange / Act
    (let ((moved (agent-repl-host-rename "ws-1" "ws-2")))
      ;; Assert
      (should (null moved)))))

(ert-deftest agent-repl-test-host-rename-onto-an-occupied-name-is-refused ()
  "Two workspaces must never share one entry: the target is refused loudly."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--subscribe "ws-2" nil (agent-repl-test-host--ref "ws-id-2"))
    ;; Act
    (agent-repl-host-rename "ws-1" "ws-2")
    ;; Assert
    (should (agent-repl-test-host--logged-p :error "elisp.host.rename-target-occupied"))))

(ert-deftest agent-repl-test-host-a-refused-rename-leaves-both-entries ()
  "A refused rename moves nothing: the old name still answers."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (agent-repl-test-host--subscribe "ws-2" nil (agent-repl-test-host--ref "ws-id-2"))
    ;; Act
    (agent-repl-host-rename "ws-1" "ws-2")
    ;; Assert
    (should (equal (plist-get (agent-repl-host-ref "ws-1") :id) "ws-id-1"))))

;;;; ---- A workspace's link follows the live daemon ----
;;
;; Regression, 2026-09-27: a daemon exited without transferring a workspace,
;; Emacs's link was promoted onto its successor, and the workspace kept its
;; dead connection -- every SelectWorkspace and ReportUserInteraction went to
;; the dead address and its webview stayed blank on the dead origin.

(defmacro agent-repl-test-host--with-dir (&rest body)
  "Run BODY with every workspace's project dir answering /tmp/ws-1."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'agent-repl--ws-get)
              (lambda (_ws key) (and (eq key :project-dir) "/tmp/ws-1"))))
     ,@body))

(defun agent-repl-test-host--lose (ws)
  "Drop WS's standing host stream the way a daemon's exit does."
  (funcall (plist-get (agent-repl-host-stream ws) :on-close)
           (list :error (list :kind :no-end-frame
                              :message "WatchHostWorkspace: producer closed without an end frame"))))

(defun agent-repl-test-host--calls-to (method conn)
  "Return the recorded METHOD calls sent on CONN."
  (seq-filter (lambda (call) (and (equal (car call) method) (eq (nth 1 call) conn)))
              agent-repl-test-host--calls))

;;;; ---- A planned ending: the daemon's last frame says the end is expected ----

(defun agent-repl-test-host--end-planned (ws)
  "Deliver the planned ending on WS's host stream, then its clean end."
  (let ((stream (agent-repl-host-stream ws)))
    (funcall (plist-get stream :on-push) '(:arm :ending :value nil))
    (funcall (plist-get stream :on-close) '(:ended))))

(ert-deftest agent-repl-test-host-ending-push-is-recorded-at-info ()
  "The planned-ending frame itself is on the record, at INFO."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--push "ws-1" '(:arm :ending :value nil))
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.stream-ending ws=ws-1"))))

(ert-deftest agent-repl-test-host-planned-end-is-recorded-at-info ()
  "A clean end after the planned ending is INFO, never the ERROR of a loss."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (agent-repl-test-host--subscribe "ws-1")
      ;; Act
      (agent-repl-test-host--end-planned "ws-1")
      ;; Assert
      (should (agent-repl-test-host--logged-p :info "elisp.host.stream-ended-planned ws=ws-1")))))

(ert-deftest agent-repl-test-host-planned-end-writes-no-stream-lost ()
  "A planned end never writes the stream-lost ERROR."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (agent-repl-test-host--subscribe "ws-1")
      ;; Act
      (agent-repl-test-host--end-planned "ws-1")
      ;; Assert
      (should-not (agent-repl-test-host--logged-p :error "elisp.host.stream-lost")))))

(ert-deftest agent-repl-test-host-planned-end-reattaches-on-the-live-daemon ()
  "A planned end takes the single reattach walk, with trigger planned-ending."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((old (agent-repl-connect-open "127.0.0.1:61043"))
            (live (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1" old)
        (setq agent-repl-test-host--live live)
        ;; Act
        (agent-repl-test-host--end-planned "ws-1")
        ;; Assert
        (should (agent-repl-test-host--logged-p
                 :info "elisp.host.reattached ws=ws-1 address=\"127.0.0.1:58175\" trigger=planned-ending"))))))

(ert-deftest agent-repl-test-host-clean-end-without-ending-is-still-lost ()
  "A clean end the daemon did NOT announce stays the stream-lost ERROR."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (agent-repl-test-host--subscribe "ws-1")
      ;; Act
      (funcall (plist-get (agent-repl-host-stream "ws-1") :on-close) '(:ended))
      ;; Assert
      (should (agent-repl-test-host--logged-p :error "elisp.host.stream-lost ws=ws-1")))))

(ert-deftest agent-repl-test-host-error-after-ending-is-still-lost ()
  "A transport error after the ending is a loss: only a CLEAN end is planned."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (agent-repl-test-host--subscribe "ws-1")
      (agent-repl-test-host--push "ws-1" '(:arm :ending :value nil))
      ;; Act
      (agent-repl-test-host--lose "ws-1")
      ;; Assert
      (should (agent-repl-test-host--logged-p :error "elisp.host.stream-lost ws=ws-1")))))

(ert-deftest agent-repl-test-host-ending-on-an-old-stream-does-not-plan-the-new-one ()
  "The ending marks only the stream that carried it, never its replacement."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((old (agent-repl-test-host--subscribe "ws-1")))
        (funcall (plist-get old :on-push) '(:arm :ending :value nil))
        (agent-repl-test-host--subscribe "ws-1")
        ;; Act
        (funcall (plist-get (agent-repl-host-stream "ws-1") :on-close) '(:ended))
        ;; Assert
        (should (agent-repl-test-host--logged-p :error "elisp.host.stream-lost ws=ws-1"))))))

(defun agent-repl-test-host--refuse-transferred (ws)
  "Close WS's host stream the way an incumbent refuses a transferred workspace."
  (funcall (plist-get (agent-repl-host-stream ws) :on-close)
           (list :error (list :kind :http :code "failed_precondition" :status nil
                              :message (concat "WatchHostWorkspace closed the stream: transferring_away: "
                                               "workspace \"0123456789abcdef\" has been handed to a successor daemon")))))

(ert-deftest agent-repl-test-host-stream-refused-transferred-adopts-on-the-successor ()
  "A stream refused `transferring_away' adopts onto the successor.
2026-10-26: taken for a loss, it waited on a promotion the incumbent never
made, and a fresh Emacs drew every workspace severed."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((successor (agent-repl-connect-open "127.0.0.1:9100")))
      (setq agent-repl-test-host--successor successor)
      (agent-repl-test-host--subscribe "ws-1")
      (setq agent-repl-test-host--calls nil)
      ;; Act
      (agent-repl-test-host--refuse-transferred "ws-1")
      ;; Assert
      (should (equal (car agent-repl-test-host--calls)
                     (list "AdoptHostWorkspace" successor
                           (list :workspace (agent-repl-test-host--ref))))))))

(ert-deftest agent-repl-test-host-stream-refused-transferred-resubscribes-on-the-successor ()
  "The refused workspace's stream moves to the daemon that serves it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((successor (agent-repl-connect-open "127.0.0.1:9100")))
      (setq agent-repl-test-host--successor successor)
      (agent-repl-test-host--subscribe "ws-1")
      ;; Act
      (agent-repl-test-host--refuse-transferred "ws-1")
      ;; Assert
      (should (eq (agent-repl-host-conn "ws-1") successor)))))

(ert-deftest agent-repl-test-host-stream-refused-transferred-is-not-a-loss ()
  "The refusal is the contract's answer, recorded at INFO, never stream-lost."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100"))
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act
    (agent-repl-test-host--refuse-transferred "ws-1")
    ;; Assert
    (should (agent-repl-test-host--logged-p :info "elisp.host.stream-refused-transferred ws=ws-1"))
    (should-not (agent-repl-test-host--logged-p :error "elisp.host.stream-lost"))))

(ert-deftest agent-repl-test-host-other-failed-precondition-close-is-still-lost ()
  "Only the two handover arms are a handover; another refusal stays a loss."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (agent-repl-test-host--subscribe "ws-1")
      ;; Act
      (funcall (plist-get (agent-repl-host-stream "ws-1") :on-close)
               (list :error (list :kind :http :code "failed_precondition" :status nil
                                  :message "WatchHostWorkspace closed the stream: closing: workspace \"0123456789abcdef\" is closing")))
      ;; Assert
      (should (agent-repl-test-host--logged-p :error "elisp.host.stream-lost ws=ws-1")))))

(defun agent-repl-test-host--refuse-not-yet-adopted (ws)
  "Close WS's host stream the way a daemon refuses a workspace it has not adopted."
  (funcall (plist-get (agent-repl-host-stream ws) :on-close)
           (list :error (list :kind :http :code "failed_precondition" :status nil
                              :message (concat "WatchHostWorkspace closed the stream: not_yet_adopted: "
                                               "workspace \"0123456789abcdef\" has not been adopted by this daemon yet")))))

(ert-deftest agent-repl-test-host-stream-refused-not-yet-adopted-adopts-on-the-primary ()
  "A stream refused not-yet-adopted adopts on the primary link, which forwards it.
On one shared address the daemon it reaches is the one adopting WS."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((primary (agent-repl-connect-open "127.0.0.1:9001")))
        (setq agent-repl-test-host--live primary)
        (agent-repl-test-host--subscribe "ws-1" primary)
        (setq agent-repl-test-host--calls nil)
        ;; Act
        (agent-repl-test-host--refuse-not-yet-adopted "ws-1")
        ;; Assert
        (let ((adopt (assoc "AdoptHostWorkspace" agent-repl-test-host--calls)))
          (should adopt)
          (should (eq (nth 1 adopt) primary)))))))

(ert-deftest agent-repl-test-host-stream-refused-not-yet-adopted-is-not-a-loss ()
  "A not-yet-adopted refusal is recorded at INFO, never stream-lost."
  (agent-repl-test-host--with-harness
    (setq agent-repl-test-host--live (agent-repl-connect-open "127.0.0.1:9001"))
    (agent-repl-test-host--with-dir
      ;; Arrange
      (agent-repl-test-host--subscribe "ws-1")
      ;; Act
      (agent-repl-test-host--refuse-not-yet-adopted "ws-1")
      ;; Assert
      (should (agent-repl-test-host--logged-p :info "elisp.host.stream-refused-not-yet-adopted ws=ws-1"))
      (should-not (agent-repl-test-host--logged-p :error "elisp.host.stream-lost")))))

(ert-deftest agent-repl-test-host-stream-refused-not-yet-adopted-adopts-on-a-standing-successor ()
  "With a successor standing, the refused workspace adopts onto it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((successor (agent-repl-connect-open "127.0.0.1:9100")))
      (setq agent-repl-test-host--successor successor)
      (agent-repl-test-host--subscribe "ws-1")
      (setq agent-repl-test-host--calls nil)
      ;; Act
      (agent-repl-test-host--refuse-not-yet-adopted "ws-1")
      ;; Assert
      (should (equal (car agent-repl-test-host--calls)
                     (list "AdoptHostWorkspace" successor
                           (list :workspace (agent-repl-test-host--ref))))))))

;; A REFUSED STREAM THAT NAMES ITS DAEMON (`agent-repl-connect-refusal-address')
;; is followed there, as a unary refusal's `address' is.

(defun agent-repl-test-host--refuse-naming (ws arm address)
  "Close WS's host stream refused ARM, its end frame naming ADDRESS."
  (funcall (plist-get (agent-repl-host-stream ws) :on-close)
           (list :error (list :kind :http :code "failed_precondition" :status nil
                              :message (format "WatchHostWorkspace closed the stream: %s: elsewhere" arm)
                              :address address))))

(ert-deftest agent-repl-test-host-stream-refused-not-yet-adopted-records-the-serving-daemon ()
  "The refusal is recorded at INFO naming the daemon that serves the workspace."
  (agent-repl-test-host--with-harness
    (setq agent-repl-test-host--live (agent-repl-connect-open "127.0.0.1:9001"))
    (agent-repl-test-host--with-serving-conns
      (agent-repl-test-host--with-dir
        ;; Arrange
        (agent-repl-test-host--subscribe "ws-1")
        ;; Act
        (agent-repl-test-host--refuse-naming "ws-1" "not_yet_adopted" "127.0.0.1:6666")
        ;; Assert
        (should (agent-repl-test-host--logged-p
                 :info "elisp.host.stream-refused-not-yet-adopted ws=ws-1 serving=\"127.0.0.1:6666\""))))))

(ert-deftest agent-repl-test-host-stream-lost-registers-on-the-live-daemon ()
  "A lost stream re-registers the workspace on the daemon the link now names."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((dead (agent-repl-connect-open "127.0.0.1:61043"))
            (live (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1" dead)
        (setq agent-repl-test-host--live live
              agent-repl-test-host--calls nil)
        ;; Act
        (agent-repl-test-host--lose "ws-1")
        ;; Assert
        (should (equal (agent-repl-test-host--calls-to "RegisterWorkspace" live)
                       (list (list "RegisterWorkspace" live '(:dir "/tmp/ws-1")))))))))

(ert-deftest agent-repl-test-host-stream-lost-resubscribes-on-the-live-daemon ()
  "The workspace's stream and connection move to the live daemon."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((dead (agent-repl-connect-open "127.0.0.1:61043"))
            (live (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1" dead)
        (setq agent-repl-test-host--live live)
        ;; Act
        (agent-repl-test-host--lose "ws-1")
        ;; Assert
        (should (eq (plist-get (agent-repl-host-stream "ws-1") :conn) live))))))

(ert-deftest agent-repl-test-host-stream-lost-reloads-no-page ()
  "The page reopens its own streams at the shared address, so nothing reloads it."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((dead (agent-repl-connect-open "127.0.0.1:61043"))
            (live (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1" dead)
        (setq agent-repl-test-host--live live)
        ;; Act
        (agent-repl-test-host--lose "ws-1")
        ;; Assert
        (should-not (assq :reload agent-repl-test-host--effects))))))

(ert-deftest agent-repl-test-host-stream-lost-records-the-reattach-at-info ()
  "The loss is ERROR already; the reattach that answers it is INFO."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((dead (agent-repl-connect-open "127.0.0.1:61043"))
            (live (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1" dead)
        (setq agent-repl-test-host--live live)
        ;; Act
        (agent-repl-test-host--lose "ws-1")
        ;; Assert
        (should (agent-repl-test-host--logged-p
                 :info "elisp.host.reattached ws=ws-1 address=\"127.0.0.1:58175\" trigger=stream-lost"))))))

(ert-deftest agent-repl-test-host-stream-lost-with-no-link-sends-nothing ()
  "With no daemon reachable nothing is dialed and nothing polls."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (agent-repl-test-host--subscribe "ws-1")
      (setq agent-repl-test-host--calls nil)
      ;; Act
      (agent-repl-test-host--lose "ws-1")
      ;; Assert
      (should (and (null agent-repl-test-host--calls)
                   (null agent-repl-test-host--timers))))))

(ert-deftest agent-repl-test-host-stream-lost-with-no-link-records-the-wait ()
  "The wait for the link is on the record, at INFO."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (agent-repl-test-host--subscribe "ws-1")
      ;; Act
      (agent-repl-test-host--lose "ws-1")
      ;; Assert
      (should (agent-repl-test-host--logged-p
               :info "elisp.host.reattach-awaiting-link ws=ws-1 trigger=stream-lost")))))

(ert-deftest agent-repl-test-host-stream-lost-with-no-link-reattaches-on-link-up ()
  "The link-up edge is what re-attaches a workspace no daemon could take."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((live (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1")
        (agent-repl-test-host--lose "ws-1")
        (cl-letf (((symbol-function 'agent-repl--live-ws-names) (lambda () '("ws-1"))))
          ;; Act
          (agent-repl-host-on-link-up live))
        ;; Assert
        (should (eq (plist-get (agent-repl-host-stream "ws-1") :conn) live))))))

(ert-deftest agent-repl-test-host-stream-lost-on-a-daemon-handing-over-waits-for-the-promotion ()
  "The daemon that lost the stream is leaving: its successor's promotion re-attaches.
Registering on a daemon that is handing over would only fail."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((leaving (agent-repl-connect-open "127.0.0.1:61043")))
        (agent-repl-test-host--subscribe "ws-1" leaving)
        (setq agent-repl-test-host--live leaving
              agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:58175")
              agent-repl-test-host--calls nil)
        ;; Act
        (agent-repl-test-host--lose "ws-1")
        ;; Assert
        (should (and (null agent-repl-test-host--calls)
                     (agent-repl-test-host--logged-p
                      :info "elisp.host.reattach-awaiting-promotion ws=ws-1")))))))

;; Regression, 2026-10-03: a bounce's announced stand-down ended every
;; workspace's host stream before the link's own stream, and each workspace
;; was registered on the daemon that had just said it was leaving.

(ert-deftest agent-repl-test-host-planned-end-on-the-departing-live-daemon-registers-nothing ()
  "A planned end while the link still names the departing daemon calls nothing."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((leaving (agent-repl-connect-open "127.0.0.1:61043")))
        (agent-repl-test-host--subscribe "ws-1" leaving)
        (setq agent-repl-test-host--live leaving
              agent-repl-test-host--calls nil)
        ;; Act
        (agent-repl-test-host--end-planned "ws-1")
        ;; Assert
        (should (null (agent-repl-test-host--calls-to "RegisterWorkspace" leaving)))))))

(ert-deftest agent-repl-test-host-planned-end-on-the-departing-live-daemon-records-the-wait ()
  "The wait for the link edge is on the record, at INFO."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((leaving (agent-repl-connect-open "127.0.0.1:61043")))
        (agent-repl-test-host--subscribe "ws-1" leaving)
        (setq agent-repl-test-host--live leaving)
        ;; Act
        (agent-repl-test-host--end-planned "ws-1")
        ;; Assert
        (should (agent-repl-test-host--logged-p
                 :info "elisp.host.reattach-awaiting-link-edge ws=ws-1 trigger=planned-ending"))))))

(ert-deftest agent-repl-test-host-planned-end-on-the-departing-live-daemon-reattaches-on-link-up ()
  "The link-up edge onto the next daemon re-attaches the waiting workspace."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((leaving (agent-repl-connect-open "127.0.0.1:61043"))
            (next (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1" leaving)
        (setq agent-repl-test-host--live leaving)
        (agent-repl-test-host--end-planned "ws-1")
        (setq agent-repl-test-host--live next)
        (cl-letf (((symbol-function 'agent-repl--live-ws-names) (lambda () '("ws-1"))))
          ;; Act
          (agent-repl-host-on-link-up next))
        ;; Assert
        (should (eq (plist-get (agent-repl-host-stream "ws-1") :conn) next))))))

(ert-deftest agent-repl-test-host-stream-lost-on-a-live-daemon-that-announced-its-ending-waits ()
  "A loss on a daemon whose link carried the ending waits for the link edge too."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((leaving (agent-repl-connect-open "127.0.0.1:61043")))
        (agent-repl-test-host--subscribe "ws-1" leaving)
        (setq agent-repl-test-host--live leaving
              agent-repl-test-host--ending leaving
              agent-repl-test-host--calls nil)
        ;; Act
        (agent-repl-test-host--lose "ws-1")
        ;; Assert
        (should (null (agent-repl-test-host--calls-to "RegisterWorkspace" leaving)))))))

(ert-deftest agent-repl-test-host-stream-lost-on-a-live-daemon-that-said-nothing-still-registers ()
  "A loss on a live daemon that announced no ending is walked onto it at once."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((live (agent-repl-connect-open "127.0.0.1:61043")))
        (agent-repl-test-host--subscribe "ws-1" live)
        (setq agent-repl-test-host--live live
              agent-repl-test-host--calls nil)
        ;; Act
        (agent-repl-test-host--lose "ws-1")
        ;; Assert
        (should (agent-repl-test-host--calls-to "RegisterWorkspace" live))))))

(ert-deftest agent-repl-test-host-stale-stream-close-keeps-the-standing-stream ()
  "A close of a stream the workspace already left does not drop the one standing."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let* ((old (agent-repl-test-host--subscribe "ws-1"))
             (standing (agent-repl-test-host--subscribe
                        "ws-1" (agent-repl-connect-open "127.0.0.1:58175"))))
        ;; Act
        (funcall (plist-get old :on-close) '(:ended))
        ;; Assert
        (should (eq (agent-repl-host-stream "ws-1") standing))))))

(ert-deftest agent-repl-test-host-call-on-a-dead-connection-goes-to-the-live-daemon ()
  "A call whose connection is closed goes to the daemon that serves Emacs now."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((dead (agent-repl-connect-open "127.0.0.1:61043"))
            (live (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1" dead)
        (agent-repl-connect-close dead)
        (setq agent-repl-test-host--live live
              agent-repl-test-host--calls nil)
        ;; Act
        (agent-repl-host-select "ws-1")
        ;; Assert
        (should (agent-repl-test-host--calls-to "SelectWorkspace" live))))))

(ert-deftest agent-repl-test-host-call-on-a-dead-connection-never-reaches-the-dead-address ()
  "Nothing more is sent to an address whose connection is known dead."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((dead (agent-repl-connect-open "127.0.0.1:61043"))
            (live (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1" dead)
        (agent-repl-connect-close dead)
        (setq agent-repl-test-host--live live
              agent-repl-test-host--calls nil)
        ;; Act
        (agent-repl-host-report-interaction "ws-1" :composer-typed)
        ;; Assert
        (should (null (seq-filter (lambda (call) (eq (nth 1 call) dead))
                                  agent-repl-test-host--calls)))))))

(ert-deftest agent-repl-test-host-call-on-a-dead-connection-reattaches-the-workspace ()
  "Finding the connection dead re-attaches the workspace, stream and all."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((dead (agent-repl-connect-open "127.0.0.1:61043"))
            (live (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1" dead)
        (agent-repl-connect-close dead)
        (setq agent-repl-test-host--live live)
        ;; Act
        (agent-repl-host-select "ws-1")
        ;; Assert
        (should (agent-repl-test-host--logged-p
                 :info "elisp.host.reattached ws=ws-1 address=\"127.0.0.1:58175\" trigger=dead-connection"))))))

(ert-deftest agent-repl-test-host-call-on-a-dead-connection-with-no-link-sends-nothing ()
  "With no daemon reachable the call has no connection and is not sent."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((dead (agent-repl-connect-open "127.0.0.1:61043")))
        (agent-repl-test-host--subscribe "ws-1" dead)
        (agent-repl-connect-close dead)
        (setq agent-repl-test-host--calls nil)
        ;; Act
        (agent-repl-host-select "ws-1")
        ;; Assert
        (should (null agent-repl-test-host--calls))))))

(ert-deftest agent-repl-test-host-promotion-reattaches-a-workspace-left-on-the-old-daemon ()
  "A workspace the old daemon never transferred is walked onto the successor."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((old (agent-repl-connect-open "127.0.0.1:61043"))
            (new (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1" old)
        ;; Act
        (agent-repl-host-on-link-promote old new)
        ;; Assert
        (should (eq (plist-get (agent-repl-host-stream "ws-1") :conn) new))))))

(ert-deftest agent-repl-test-host-promotion-reattaches-a-detached-workspace ()
  "A workspace that lost its daemon while waiting for the promotion is walked too."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((old (agent-repl-connect-open "127.0.0.1:61043"))
            (new (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1" (agent-repl-connect-open "127.0.0.1:50000"))
        (agent-repl-test-host--lose "ws-1")
        ;; Act
        (agent-repl-host-on-link-promote old new)
        ;; Assert
        (should (eq (plist-get (agent-repl-host-stream "ws-1") :conn) new))))))

(ert-deftest agent-repl-test-host-promotion-leaves-an-adopted-workspace-alone ()
  "A workspace already adopted onto the successor has nothing to rebuild."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((old (agent-repl-connect-open "127.0.0.1:61043"))
            (new (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1" new)
        (setq agent-repl-test-host--calls nil)
        ;; Act
        (agent-repl-host-on-link-promote old new)
        ;; Assert
        (should (null agent-repl-test-host--calls))))))

(ert-deftest agent-repl-test-host-promotion-is-on-the-promote-hook ()
  "The promotion edge reaches host.el through daemon-link's promote seam."
  ;; Arrange / Act / Assert
  (should (memq #'agent-repl-host-on-link-promote
                (default-value 'agent-repl-link-promote-functions))))

(ert-deftest agent-repl-test-host-transfer-notice-and-stream-loss-share-one-reattach-path ()
  "The transfer notice and a lost stream walk the SAME function, by claim."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((successor (agent-repl-connect-open "127.0.0.1:9100"))
          (walks nil))
      (agent-repl-test-host--subscribe "ws-1")
      (setq agent-repl-test-host--successor successor
            agent-repl-test-host--live successor)
      (cl-letf (((symbol-function 'agent-repl-host--reattach)
                 (lambda (_ws _new claim trigger &rest _)
                   (push (list claim trigger) walks))))
        ;; Act
        (agent-repl-test-host--push "ws-1" '(:arm :transferred :value nil))
        (setq agent-repl-test-host--successor nil)
        (agent-repl-test-host--lose "ws-1"))
      ;; Assert
      (should (equal (reverse walks)
                     '((:adopt "transferred") (:register "stream-lost")))))))

(ert-deftest agent-repl-test-host-superseded-reattach-answer-is-dropped ()
  "A walk's late answer never moves the workspace back behind a newer walk."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((first (agent-repl-connect-open "127.0.0.1:61043"))
            (second (agent-repl-connect-open "127.0.0.1:58175"))
            (answers nil)
            (success (list :arm :success
                           :value (list :workspace (agent-repl-test-host--ref)))))
        (cl-letf (((symbol-function 'agent-repl-rpc-register-workspace)
                   (lambda (_conn _request &rest keys)
                     (push (plist-get keys :on-response) answers))))
          (agent-repl-host--reattach "ws-1" first :register "stream-lost")
          (agent-repl-host--reattach "ws-1" second :register "promotion"))
        ;; Act
        (funcall (car answers) success)
        (funcall (cadr answers) success)
        ;; Assert
        (should (eq (agent-repl-host--recorded-conn "ws-1") second))))))

(ert-deftest agent-repl-test-host-reattach-register-refusal-leaves-the-workspace-detached ()
  "A daemon that will not register the workspace leaves it for the next edge."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((dead (agent-repl-connect-open "127.0.0.1:61043"))
            (live (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1" dead)
        (setq agent-repl-test-host--live live
              agent-repl-test-host--register-answer
              (list :response (list :arm :error :value (list :message "no"))))
        ;; Act
        (agent-repl-test-host--lose "ws-1")
        ;; Assert
        (should (and (plist-get (agent-repl-host--entry "ws-1") :detached)
                     (agent-repl-test-host--logged-p
                      :error "elisp.host.stream-lost-register-failed ws=ws-1")))))))

(ert-deftest agent-repl-test-host-reattach-runs-the-reattached-hook ()
  "The end of the walk tells the consumers that held work for the workspace."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((live (agent-repl-connect-open "127.0.0.1:58175"))
            (told nil))
        (agent-repl-test-host--subscribe "ws-1")
        (setq agent-repl-test-host--live live)
        (let ((agent-repl-host-reattached-functions
               (list (lambda (ws) (push ws told)))))
          ;; Act
          (agent-repl-test-host--lose "ws-1"))
        ;; Assert
        (should (equal told '("ws-1")))))))

;; Regression, 2026-10-22: a handover's adopt had already moved the
;; workspace onto the successor when the old daemon's stream ended planned,
;; and the ending registered it back on the daemon that was leaving.

(ert-deftest agent-repl-test-host-adopting-p-answers-by-the-walk-in-flight ()
  "Only an adopt walk still waiting on its answer counts as adopting."
  (dolist (case '((:adopt . t) (:register . nil) (nil . nil)))
    (agent-repl-test-host--with-harness
      (cl-letf (((symbol-function 'agent-repl-host--adopt-onto) #'ignore)
                ((symbol-function 'agent-repl-host--register-onto) #'ignore))
        ;; Arrange
        (let ((successor (agent-repl-connect-open "127.0.0.1:58175")))
          (when (car case)
            (agent-repl-host--reattach "ws-1" successor (car case) "transferred"))
          ;; Act / Assert
          (should (eq (cdr case) (and (agent-repl-host-adopting-p "ws-1") t))))))))

(ert-deftest agent-repl-test-host-adopting-p-ends-with-the-reattach ()
  "A finished reattach leaves the workspace adopting no longer."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((leaving (agent-repl-connect-open "127.0.0.1:61043"))
            (successor (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1" leaving)
        (cl-letf (((symbol-function 'agent-repl-host--adopt-onto) #'ignore))
          (agent-repl-host--reattach "ws-1" successor :adopt "transferred"))
        ;; Act
        (agent-repl-host--reattached "ws-1" successor (agent-repl-host-ref "ws-1") "transferred")
        ;; Assert
        (should-not (agent-repl-host-adopting-p "ws-1"))))))

;; Which pages an attached successor's rendezvous awaits: those of the
;; workspaces not yet adopted onto it (2026-11-10: every page was held
;; while any successor was attached).

(ert-deftest agent-repl-test-host-handover-awaits-no-page-without-a-successor ()
  "With no successor attached no rendezvous awaits any page."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    ;; Act / Assert
    (should-not (agent-repl-host-handover-awaits-page-p "ws-1"))))

(ert-deftest agent-repl-test-host-handover-awaits-the-page-of-a-workspace-on-the-incumbent ()
  "A workspace still standing on the outgoing daemon has its page awaited."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1" (agent-repl-connect-open "127.0.0.1:61043"))
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:58175"))
    ;; Act / Assert
    (should (agent-repl-host-handover-awaits-page-p "ws-1"))))

(ert-deftest agent-repl-test-host-handover-awaits-the-page-of-an-adopt-in-flight ()
  "A workspace whose adopt onto the successor is unanswered has its page awaited."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((successor (agent-repl-connect-open "127.0.0.1:58175")))
      (agent-repl-test-host--subscribe "ws-1" (agent-repl-connect-open "127.0.0.1:61043"))
      (setq agent-repl-test-host--successor successor)
      (agent-repl-host--put "ws-1" :conn successor)
      (cl-letf (((symbol-function 'agent-repl-host--adopt-onto) #'ignore))
        (agent-repl-host--reattach "ws-1" successor :adopt "transferred"))
      ;; Act / Assert
      (should (agent-repl-host-handover-awaits-page-p "ws-1")))))

(ert-deftest agent-repl-test-host-handover-awaits-the-page-of-an-adopt-pending-acceptance ()
  "A transfer waiting for the successor\='s acceptance has its page awaited."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((successor (agent-repl-connect-open "127.0.0.1:58175")))
      (agent-repl-test-host--subscribe "ws-1" successor)
      (setq agent-repl-test-host--successor successor)
      (agent-repl-host--put "ws-1" :adopt-pending t)
      ;; Act / Assert
      (should (agent-repl-host-handover-awaits-page-p "ws-1")))))

(ert-deftest agent-repl-test-host-handover-awaits-no-page-of-an-adopted-workspace ()
  "A workspace adopted onto the successor has had its rendezvous."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((successor (agent-repl-connect-open "127.0.0.1:58175")))
      (agent-repl-test-host--subscribe "ws-1" successor)
      (setq agent-repl-test-host--successor successor)
      ;; Act / Assert
      (should-not (agent-repl-host-handover-awaits-page-p "ws-1")))))

(ert-deftest agent-repl-test-host-planned-end-during-an-adopt-registers-nothing ()
  "A planned end while an adopt onto the successor is in flight calls nothing."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((leaving (agent-repl-connect-open "127.0.0.1:61043"))
            (successor (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1" leaving)
        (setq agent-repl-test-host--live leaving
              agent-repl-test-host--successor successor)
        (agent-repl-host--put "ws-1" :conn successor)
        (agent-repl-host--put "ws-1" :reattach (list :token 'adopt :conn successor :trigger "transferred"))
        (setq agent-repl-test-host--calls nil)
        ;; Act
        (agent-repl-test-host--end-planned "ws-1")
        ;; Assert
        (should (null (agent-repl-test-host--calls-to "RegisterWorkspace" leaving)))))))

(ert-deftest agent-repl-test-host-planned-end-during-an-adopt-records-the-walk-in-flight ()
  "The ending is answered by the walk already in flight, on the record."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((leaving (agent-repl-connect-open "127.0.0.1:61043"))
            (successor (agent-repl-connect-open "127.0.0.1:58175")))
        (agent-repl-test-host--subscribe "ws-1" leaving)
        (setq agent-repl-test-host--live leaving
              agent-repl-test-host--successor successor)
        (agent-repl-host--put "ws-1" :conn successor)
        (agent-repl-host--put "ws-1" :reattach (list :token 'adopt :conn successor :trigger "transferred"))
        ;; Act
        (agent-repl-test-host--end-planned "ws-1")
        ;; Assert
        (should (agent-repl-test-host--logged-p
                 :log "elisp.host.reattach-in-flight ws=ws-1 trigger=planned-ending"))))))

(ert-deftest agent-repl-test-host-reattach-in-flight-is-not-walked-twice ()
  "A second loss found while a walk onto the live daemon is in flight sends nothing."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((dead (agent-repl-connect-open "127.0.0.1:61043"))
            (live (agent-repl-connect-open "127.0.0.1:58175"))
            (registers 0))
        (agent-repl-test-host--subscribe "ws-1" dead)
        (agent-repl-connect-close dead)
        (setq agent-repl-test-host--live live)
        (cl-letf (((symbol-function 'agent-repl-rpc-register-workspace)
                   (lambda (&rest _) (setq registers (1+ registers)))))
          ;; Act
          (agent-repl-host-select "ws-1")
          (agent-repl-host-report-interaction "ws-1" :composer-typed))
        ;; Assert
        (should (= registers 1))))))

;;;; ---- Downtime of the viewed workspace across a daemon change ----

(defmacro agent-repl-test-host--with-downtime-calls (now &rest body)
  "Run BODY with the clock at NOW ms and every reported latency in `reported', newest first.
The webhost answers the instant the clock reads when the walk begins."
  (declare (indent 1))
  `(let ((reported nil)
         (clock ,now))
     (cl-letf (((symbol-function 'agent-repl-webhost-downtime-start)
                (lambda (_ws) clock))
               ((symbol-function 'agent-repl--now-unix-ms) (lambda () clock))
               ((symbol-function 'agent-repl-latency-report-editor)
                (lambda (kind seconds) (push (list kind seconds) reported))))
       ,@body)))

(defun agent-repl-test-host--walk-downtime (ws)
  "The downtime start WS\='s walk in flight carries, or nil."
  (plist-get (plist-get (agent-repl-host--entry ws) :reattach) :downtime-ms))

(ert-deftest agent-repl-test-host-a-walk-of-a-workspace-that-stood-on-a-daemon-carries-its-downtime-start ()
  "THE START OF `viewed_downtime': a workspace with a recorded daemon begins a walk."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-downtime-calls 1000
      ;; Arrange
      (agent-repl-test-host--subscribe "ws-1")
      ;; Act
      (agent-repl-host--begin-walk "ws-1" (agent-repl-connect-open "127.0.0.1:9100") :register "test")
      ;; Assert
      (should (= 1000 (agent-repl-test-host--walk-downtime "ws-1"))))))

(ert-deftest agent-repl-test-host-a-first-attachment-carries-no-downtime-start ()
  "A workspace with no recorded daemon was never served, so its first walk is no outage."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-downtime-calls 1000
      ;; Act
      (agent-repl-host--begin-walk "ws-1" (agent-repl-connect-open "127.0.0.1:9100") :register "link-up")
      ;; Assert
      (should (null (agent-repl-test-host--walk-downtime "ws-1"))))))

(ert-deftest agent-repl-test-host-a-newer-walk-of-one-outage-keeps-the-first-start ()
  "The outage's first instant stands when a second walk supersedes the first."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-downtime-calls 1000
      ;; Arrange
      (agent-repl-test-host--subscribe "ws-1")
      (agent-repl-host--begin-walk "ws-1" (agent-repl-connect-open "127.0.0.1:9100") :register "first")
      (setq clock 1450)
      ;; Act
      (agent-repl-host--begin-walk "ws-1" (agent-repl-connect-open "127.0.0.1:9101") :register "second")
      ;; Assert
      (should (= 1000 (agent-repl-test-host--walk-downtime "ws-1"))))))

(ert-deftest agent-repl-test-host-a-walk-gives-its-start-up-once ()
  "A load takes the start, and a second load of the same walk finds none."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-downtime-calls 1000
      ;; Arrange
      (agent-repl-test-host--subscribe "ws-1")
      (agent-repl-host--begin-walk "ws-1" (agent-repl-connect-open "127.0.0.1:9100") :register "test")
      ;; Act
      (let ((first (agent-repl-host-take-downtime "ws-1"))
            (second (agent-repl-host-take-downtime "ws-1")))
        ;; Assert
        (should (= 1000 first))
        (should (null second))))))

(ert-deftest agent-repl-test-host-a-stale-start-of-an-ended-walk-never-reaches-a-later-load ()
  "A walk that ended with no landing takes its start with it: a later load finds nothing."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-downtime-calls 1000
      ;; Arrange
      (agent-repl-test-host--subscribe "ws-1")
      (agent-repl-host--begin-walk "ws-1" (agent-repl-connect-open "127.0.0.1:9100") :register "dead-connection")
      (agent-repl-host--put "ws-1" :reattach nil)
      (setq clock 5000000)
      ;; Act
      (let ((taken (agent-repl-host-take-downtime "ws-1")))
        ;; Assert
        (should (null taken))
        (should (null reported))))))

(ert-deftest agent-repl-test-host-a-register-walk-that-lands-with-no-load-measures-its-own-outage ()
  "THE SECOND END: the stream came back with the page kept, so Emacs measures it."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      (agent-repl-test-host--with-downtime-calls 1000
        ;; Arrange
        (agent-repl-test-host--subscribe "ws-1" (agent-repl-connect-open "127.0.0.1:61043"))
        (setq agent-repl-test-host--live (agent-repl-connect-open "127.0.0.1:58175"))
        (cl-letf (((symbol-function 'agent-repl-host--reattached)
                   (lambda (&rest _) (setq clock 1400))))
          ;; Act
          (agent-repl-test-host--end-planned "ws-1"))
        ;; Assert
        (should (equal reported '((:viewed-reattach 0.4))))
        (should (agent-repl-test-host--logged-p
                 :info "elisp.host.downtime-measured ws=ws-1"))))))

(ert-deftest agent-repl-test-host-an-adopt-whose-landing-loads-the-page-leaves-the-measure-to-the-page ()
  "THE FIRST END: a load during the landing takes the start, so Emacs reports nothing."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-downtime-calls 1000
      ;; Arrange
      (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100"))
      (agent-repl-test-host--subscribe "ws-1")
      (let ((taken nil))
        (cl-letf (((symbol-value 'agent-repl-host-reattached-functions)
                   (list (lambda (ws) (setq taken (agent-repl-host-take-downtime ws))))))
          ;; Act
          (agent-repl-test-host--push "ws-1" '(:arm :transferred :value nil)))
        ;; Assert
        (should (= 1000 taken))
        (should (null reported))))))

(ert-deftest agent-repl-test-host-an-adopt-that-lands-with-no-load-measures-its-outage ()
  "An adopt landing whose reattach loads no page is measured by Emacs."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-downtime-calls 1000
      ;; Arrange
      (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100"))
      (agent-repl-test-host--subscribe "ws-1")
      (cl-letf (((symbol-function 'agent-repl-host--reattached)
                 (lambda (&rest _) (setq clock 13200))))
        ;; Act
        (agent-repl-test-host--push "ws-1" '(:arm :transferred :value nil)))
      ;; Assert
      (should (equal reported '((:viewed-reattach 12.2)))))))

(ert-deftest agent-repl-test-host-a-register-walk-that-fails-reports-nothing-and-leaves-no-start ()
  "A refused registration is logged at ERROR, and its start dies with its walk."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      (agent-repl-test-host--with-downtime-calls 1000
        ;; Arrange
        (agent-repl-test-host--subscribe "ws-1" (agent-repl-connect-open "127.0.0.1:61043"))
        (setq agent-repl-test-host--live (agent-repl-connect-open "127.0.0.1:58175")
              agent-repl-test-host--register-answer
              (list :response (list :arm :error :value (list :message "no"))))
        ;; Act
        (agent-repl-test-host--lose "ws-1")
        ;; Assert
        (should (null reported))
        (should (null (agent-repl-test-host--walk-downtime "ws-1")))
        (should (agent-repl-test-host--logged-p
                 :error "elisp.host.stream-lost-register-failed ws=ws-1"))))))

(provide 'test-host)

;;; test-host.el ends here

;;;; ---- agent-repl-host-conn-or-primary ----

(ert-deftest agent-repl-test-host-conn-or-primary-prefers-the-workspace-conn ()
  "A workspace with its own serving connection is addressed on it."
  (cl-letf (((symbol-function 'agent-repl-host-conn) (lambda (_ws) 'ws-conn))
            ((symbol-function 'agent-repl-link-primary) (lambda () 'primary)))
    (should (eq (agent-repl-host-conn-or-primary "ws-1") 'ws-conn))))

(ert-deftest agent-repl-test-host-conn-or-primary-falls-to-the-primary-link ()
  "A workspace with no serving connection yet is addressed on the primary link."
  (cl-letf (((symbol-function 'agent-repl-host-conn) (lambda (_ws) nil))
            ((symbol-function 'agent-repl-link-primary) (lambda () 'primary)))
    (should (eq (agent-repl-host-conn-or-primary "ws-1") 'primary))))

(ert-deftest agent-repl-test-host-conn-or-primary-addresses-no-workspace-on-the-primary ()
  "A nil workspace never asks for a workspace connection."
  (cl-letf (((symbol-function 'agent-repl-host-conn)
             (lambda (ws) (error "asked for the connection of %S" ws)))
            ((symbol-function 'agent-repl-link-primary) (lambda () 'primary)))
    (should (eq (agent-repl-host-conn-or-primary nil) 'primary))))

(ert-deftest agent-repl-test-host-conn-or-primary-is-nil-with-no-link ()
  "Nil when neither a workspace connection nor a primary link stands."
  (cl-letf (((symbol-function 'agent-repl-host-conn) (lambda (_ws) nil))
            ((symbol-function 'agent-repl-link-primary) (lambda () nil)))
    (should-not (agent-repl-host-conn-or-primary "ws-1"))))

;;;; ---- A switch request moves the frame at once ----

(defmacro agent-repl-test-host--moving (shown tabbed &rest body)
  "Run BODY with SHOWN on screen, the workspaces in TABBED having tabs, and
every frame move recorded in `moved'."
  (declare (indent 2))
  `(let ((moved nil))
     (cl-letf (((symbol-function 'agent-repl--ws-current-name) (lambda () ,shown))
               ((symbol-function 'agent-repl-open-tabs-holds-p) (lambda (_id) nil))
               ((symbol-function 'agent-repl--ws-by-ref-id)
                (lambda (id) (cl-find-if (lambda (ws) (equal (format "ws-id-%s" (substring ws 3)) id)) ,tabbed)))
               ((symbol-function 'agent-repl-roster-move-frame) (lambda (ws) (push ws moved)))
               ((symbol-function 'agent-repl-webhost-has-page-p) (lambda (_ws) t))
               ((symbol-function 'agent-repl-webhost-show) (lambda (ws) (push (list :shown ws) moved)))
               ((symbol-function 'agent-repl--frontend-fit-webviews) (lambda (&rest _) (push :fitted moved))))
       ,@body)))

(ert-deftest agent-repl-test-host-a-switch-request-moves-the-frame-at-once ()
  "The frame moves on the request, before the daemon answers: the roster's
follow came some 50ms later (2026-10-15 switch-bench)."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-test-host--moving "ws-1" '("ws-1" "ws-2")
      ;; Act
      (agent-repl-host-request-switch "ws-2" 'cycle)
      ;; Assert: the frame moves, the webview takes the size its window now
      ;; has, and only then is the page shown, so WebKit paints it once at
      ;; that size (2026-10-16: the page painted at the old height first).
      (should (equal (reverse moved) '("ws-2" :fitted (:shown "ws-2"))))
      (should (equal (agent-repl-test-host--selected-ids) '("ws-id-2"))))))

(ert-deftest agent-repl-test-host-a-switch-request-the-frame-cannot-show-shows-no-page ()
  "A move the roster's move site could not make shows no page and fits nothing:
the move site already rolled the selection back."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-test-host--moving "ws-1" '("ws-1" "ws-2")
      (cl-letf (((symbol-function 'agent-repl-roster-move-frame) (lambda (_ws) nil)))
        ;; Act
        (agent-repl-host-request-switch "ws-2" 'cycle)
        ;; Assert
        (should-not moved)
        (should (agent-repl-test-host--logged-p
                 :info "elisp.host.move-on-request ws=ws-2 decision=unshowable from=ws-1"))))))

(ert-deftest agent-repl-test-host-a-switch-request-with-no-page-moves-the-frame-alone ()
  "A workspace whose page the host does not hold yet moves the frame; the
switch pass shows its page once it is made."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-test-host--moving "ws-1" '("ws-1" "ws-2")
      (cl-letf (((symbol-function 'agent-repl-webhost-has-page-p) (lambda (_ws) nil)))
        ;; Act
        (agent-repl-host-request-switch "ws-2" 'cycle)
        ;; Assert
        (should (equal (reverse moved) '("ws-2" :fitted)))
        (should (agent-repl-test-host--logged-p
                 :info "elisp.host.move-on-request ws=ws-2 decision=moved from=ws-1 page=none"))))))

(ert-deftest agent-repl-test-host-a-moved-request-records-its-timing-and-collections ()
  "The moved record carries the time since the request, the move's own time,
and the collections the move ran, so a slow switch names what spent it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-test-host--moving "ws-1" '("ws-1" "ws-2")
      (cl-letf (((symbol-function 'agent-repl-roster-move-frame)
                 (lambda (ws) (push ws moved) (garbage-collect))))
        ;; Act
        (agent-repl-host-request-switch "ws-2" 'cycle)
        ;; Assert
        (should (seq-some
                 (lambda (entry)
                   (and (eq (car entry) :info)
                        (string-match
                         "decision=moved from=ws-1 page=shown since-request-ms=\\([0-9]+\\) move-ms=\\([0-9]+\\) gcs=\\([0-9]+\\) gc-ms=[0-9]+\\'"
                         (cdr entry))
                        (>= (string-to-number (match-string 1 (cdr entry)))
                            (string-to-number (match-string 2 (cdr entry))))
                        (>= (string-to-number (match-string 3 (cdr entry))) 1)))
                 agent-repl-test-host--logs))))))

(ert-deftest agent-repl-test-host-a-switch-request-moves-on-every-press ()
  "Every press moves the frame, though only the first select is on the wire."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-test-host--moving "ws-1" '("ws-1" "ws-2" "ws-3")
      ;; Act
      (agent-repl-host-request-switch "ws-2" 'cycle)
      (agent-repl-host-request-switch "ws-3" 'cycle)
      ;; Assert
      (should (equal (reverse moved) '("ws-2" :fitted (:shown "ws-2") "ws-3" :fitted (:shown "ws-3")))))))

(ert-deftest agent-repl-test-host-a-switch-request-to-a-workspace-with-no-tab-moves-nothing ()
  "A workspace with no tab yet is landed on by the roster's follow once its
tab opens, never here."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-test-host--moving "ws-1" '("ws-1")
      ;; Act
      (agent-repl-host-request-switch "ws-2" 'cycle)
      ;; Assert
      (should (null moved))
      (should (agent-repl-test-host--logged-p
               :info "elisp.host.move-on-request ws=ws-2 decision=no-tab-yet")))))

(ert-deftest agent-repl-test-host-a-switch-request-to-the-shown-workspace-moves-nothing ()
  "Asking for the workspace on screen moves nothing."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-test-host--moving "ws-2" '("ws-1" "ws-2")
      ;; Act
      (agent-repl-host-request-switch "ws-2" 'cycle)
      ;; Assert
      (should (null moved)))))


;;;; ---- An answered selection awaits the roster that carries it ----

(ert-deftest agent-repl-test-host-an-answered-selection-stays-pending-until-its-roster ()
  "The answer names the roster revision the selection is in; until Emacs
holds that roster the selection stays pending, so a roster from before it
is deferred rather than followed back (2026-10-16)."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe-three)
    (agent-repl-host-select "ws-2")
    ;; Act
    (agent-repl-test-host--answer-held '(:arm :success :value (:roster-revision 7)))
    ;; Assert
    (should (equal agent-repl-host--confirming (cons (agent-repl-host-ref "ws-2") 7)))
    (should (equal (agent-repl-host-pending-selection) "ws-2"))))

(ert-deftest agent-repl-test-host-release-confirmed-waits-for-the-revision ()
  "A roster before the answered revision keeps the selection pending; one
at it or after releases it."
  (dolist (case '((6 . ((:id "ws-id-2" :dir "/tmp/ws-2") . 7)) (7 . nil) (9 . nil)))
    (agent-repl-test-host--with-harness
      ;; Arrange
      (setq agent-repl-host--confirming (cons '(:id "ws-id-2" :dir "/tmp/ws-2") 7))
      ;; Act
      (agent-repl-host-release-confirmed (car case))
      ;; Assert
      (should (equal agent-repl-host--confirming (cdr case))))))

(ert-deftest agent-repl-test-host-forget-confirming-ends-the-wait-and-says-why ()
  "A closed roster stream ends the wait: the next daemon's revisions start
afresh."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-host--confirming (cons '(:id "ws-id-2" :dir "/tmp/ws-2") 7))
    ;; Act
    (agent-repl-host-forget-confirming "the roster stream closed")
    ;; Assert
    (should (null agent-repl-host--confirming))
    (should (agent-repl-test-host--logged-p
             :info "elisp.host.select-unconfirmed id=ws-id-2 awaited=7 reason=the roster stream closed"))))

(ert-deftest agent-repl-test-host-standing-ask-is-read-off-the-push ()
  "The standing ask is the last push's `ask', nil when none stands."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (let ((ask '(:row (:value "row-p") :kind (:arm :permission :value (:standing-offered nil)))))
      (agent-repl-test-host--push
       "ws-1" (list :arm :host :value (append (agent-repl-test-host--live) (list :ask ask))))
      ;; Act / Assert
      (should (equal (agent-repl-host-standing-ask "ws-1") ask)))
    (agent-repl-test-host--push "ws-1" (list :arm :host :value (agent-repl-test-host--live)))
    (should-not (agent-repl-host-standing-ask "ws-1"))))

(ert-deftest agent-repl-test-host-standing-ask-is-nil-before-any-push ()
  "Before the first push no ask is known to stand."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--subscribe "ws-1")
    (should-not (agent-repl-host-standing-ask "ws-1"))))

;; A re-registration onto the incumbent that FAILS after the successor was
;; promoted: the promotion edge has already run, so the walk goes at once
;; onto the live daemon (2026-11-06, `main (explanation-engine)' severed 20
;; minutes, then by a `not_yet_adopted' re-registration; that refusal now
;; adopts instead, and every walk that registers, a lost stream's here,
;; keeps the rule).

(defmacro agent-repl-test-host--with-incumbent-register-held (&rest body)
  "Run BODY after WS ws-1\='s re-registration on the incumbent is sent, unanswered.
The incumbent is the primary link when the refusal arrives, as it is when a
walk begins.  Binds `live', the connection to the daemon serving Emacs after
the walk began, which BODY makes the stubbed links answer."
  (declare (indent 0))
  `(agent-repl-test-host--with-harness
     (agent-repl-test-host--with-serving-conns
       (agent-repl-test-host--with-dir
         (let ((live (agent-repl-connect-open "127.0.0.1:9100")))
           (agent-repl-test-host--subscribe "ws-1")
           (setq agent-repl-test-host--live (agent-repl-connect-open "127.0.0.1:9000"))
           (setq agent-repl-test-host--register-answer '(:held))
           (agent-repl-host--reattach "ws-1" agent-repl-test-host--live :register "stream-lost")
           (setq agent-repl-test-host--register-answer
                 (list :response (list :arm :success
                                       :value (list :workspace (agent-repl-test-host--ref)))))
           ,@body)))))

(defun agent-repl-test-host--fail-held-register ()
  "Fail the oldest held call in transport."
  (let ((call (pop agent-repl-test-host--held)))
    (funcall (cdr call) (list :kind :transport :message "connection refused"))))

(ert-deftest agent-repl-test-host-register-failed-after-a-promotion-walks-onto-the-live-daemon ()
  "A walk that failed after a promotion passed registers at once on the live daemon."
  (agent-repl-test-host--with-incumbent-register-held
    ;; Arrange
    (setq agent-repl-test-host--live live
          agent-repl-test-host--promotions 1)
    ;; Act
    (agent-repl-test-host--fail-held-register)
    ;; Assert
    (should (eq live (agent-repl-host-conn "ws-1")))))

(ert-deftest agent-repl-test-host-register-failed-after-a-promotion-leaves-nothing-detached ()
  "The walk onto the live daemon finishes, so the workspace is no longer detached."
  (agent-repl-test-host--with-incumbent-register-held
    ;; Arrange
    (setq agent-repl-test-host--live live
          agent-repl-test-host--promotions 1)
    ;; Act
    (agent-repl-test-host--fail-held-register)
    ;; Assert
    (should-not (agent-repl-host-detached-p "ws-1"))))

(ert-deftest agent-repl-test-host-register-failed-after-a-promotion-is-recorded ()
  "The immediate walk is recorded with the epochs it read."
  (agent-repl-test-host--with-incumbent-register-held
    ;; Arrange
    (setq agent-repl-test-host--live live
          agent-repl-test-host--promotions 1)
    ;; Act
    (agent-repl-test-host--fail-held-register)
    ;; Assert
    (should (agent-repl-test-host--logged-p
             :info "elisp.host.reattach-after-promotion ws=ws-1 trigger=stream-lost promotions=0..1"))))

(ert-deftest agent-repl-test-host-register-failed-with-no-promotion-only-arms-the-edges ()
  "A walk that failed with no promotion since it began waits for its edges."
  (agent-repl-test-host--with-incumbent-register-held
    ;; Arrange
    (setq agent-repl-test-host--live live
          agent-repl-test-host--calls nil)
    ;; Act
    (agent-repl-test-host--fail-held-register)
    ;; Assert
    (should (null (agent-repl-test-host--calls-to "RegisterWorkspace" live)))
    (should (agent-repl-test-host--logged-p
             :info "elisp.host.reattach-armed ws=ws-1 trigger=stream-lost edges=link-up,promotion,select"))))

(ert-deftest agent-repl-test-host-register-failed-after-a-promotion-with-no-link-awaits-it ()
  "With no live daemon after the promotion, the walk waits for the link-up edge."
  (agent-repl-test-host--with-incumbent-register-held
    ;; Arrange
    (setq agent-repl-test-host--live nil
          agent-repl-test-host--promotions 1)
    ;; Act
    (agent-repl-test-host--fail-held-register)
    ;; Assert
    (should (agent-repl-host-detached-p "ws-1"))
    (should (agent-repl-test-host--logged-p
             :info "elisp.host.reattach-awaiting-link ws=ws-1 trigger=promotion-passed"))))

(ert-deftest agent-repl-test-host-a-walk-without-a-promotion-epoch-fails-hard ()
  "A walk recorded with no promotion epoch is an invariant breach."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((fatals nil))
      (cl-letf (((symbol-function 'agent-repl--emit-fatal) (agent-repl-test--fatal-into fatals)))
        ;; Act
        (should-error (agent-repl-host--promoted-since-p "ws-1" (list :token 1)))
        ;; Assert
        (should (string-search "elisp.host.walk-without-promotion-epoch ws=ws-1" (car fatals)))))))

;;;; ---- The batched link-edge walk, and a detached workspace's armed walk ----

(defmacro agent-repl-test-host--with-dirs (names &rest body)
  "Run BODY with NAMES the live workspaces, each WS\\='s dir /tmp/WS."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'agent-repl--live-ws-names) (lambda () ,names))
             ((symbol-function 'agent-repl--ws-get)
              (lambda (ws key) (and (eq key :project-dir) (concat "/tmp/" ws)))))
     ,@body))

(defun agent-repl-test-host--batch-of (conn)
  "Every RegisterWorkspaces call recorded on CONN, oldest first."
  (reverse (agent-repl-test-host--calls-to "RegisterWorkspaces" conn)))

(ert-deftest agent-repl-test-host-link-up-registers-every-workspace-in-one-call ()
  "Link-up re-announces every workspace in ONE RegisterWorkspaces, never N.
2026-11-03: N concurrent RegisterWorkspace calls raced a booting daemon\\='s
one state-database connection and timed out."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dirs '("ws-1" "ws-2")
      ;; Arrange
      (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
        ;; Act
        (agent-repl-host-on-link-up conn)
        ;; Assert
        (should (equal (mapcar (lambda (call) (nth 2 call)) (agent-repl-test-host--batch-of conn))
                       '((:dirs ("/tmp/ws-1" "/tmp/ws-2")))))
        (should-not (agent-repl-test-host--calls-to "RegisterWorkspace" conn))))))

(ert-deftest agent-repl-test-host-link-up-batch-arms-no-unary-timer ()
  "The batch waits on the daemon\\='s answer, never on a budget it would outgrow."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dirs '("ws-1")
      ;; Arrange
      (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
        ;; Act
        (agent-repl-host-on-link-up conn)
        ;; Assert
        (should (eq :none (plist-get (nth 3 (car (agent-repl-test-host--batch-of conn)))
                                     :timeout)))))))

(ert-deftest agent-repl-test-host-link-up-batch-attaches-each-workspace ()
  "Each workspace a batch registered is subscribed on the daemon that came up."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dirs '("ws-1" "ws-2")
      ;; Arrange
      (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
        ;; Act
        (agent-repl-host-on-link-up conn)
        ;; Assert
        (should (eq conn (agent-repl-host-conn "ws-1")))
        (should (eq conn (agent-repl-host-conn "ws-2")))))))

(ert-deftest agent-repl-test-host-link-up-batch-reasserts-the-selection-once ()
  "The selection is re-asserted once, after every outcome of the batch."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dirs '("ws-1" "ws-2")
      ;; Arrange
      (let ((conn (agent-repl-connect-open "127.0.0.1:9001"))
            (reasserted 0))
        (cl-letf (((symbol-function 'agent-repl-host--reassert-selection)
                   (lambda (_dir) (cl-incf reasserted))))
          ;; Act
          (agent-repl-host-on-link-up conn))
        ;; Assert
        (should (= reasserted 1))))))

(ert-deftest agent-repl-test-host-link-up-batch-failure-leaves-every-walk-armed ()
  "A batch that failed in transport leaves each workspace detached and armed.
2026-11-03: a failed walk cleared itself and left nothing armed, and seven
workspaces stayed severed."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dirs '("ws-1" "ws-2")
      ;; Arrange
      (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
        (setq agent-repl-test-host--register-answer
              (list :failure (list :kind :transport :message "reset")))
        ;; Act
        (agent-repl-host-on-link-up conn)
        ;; Assert
        (should (agent-repl-host-detached-p "ws-1"))
        (should (agent-repl-host-detached-p "ws-2"))
        (should (agent-repl-test-host--logged-p
                 :error "elisp.host.register-all-failed dirs=2"))
        (should (agent-repl-test-host--logged-p
                 :info "elisp.host.reattach-armed ws=ws-1 trigger=link-up edges=link-up,promotion,select"))))))

(ert-deftest agent-repl-test-host-link-up-batch-refusal-costs-only-its-own-workspace ()
  "One dir refused in a batch arms its own walk and attaches the rest."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dirs '("ws-1" "ws-2")
      ;; Arrange
      (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
        (setq agent-repl-test-host--register-all-answer
              (list :response
                    (list :outcomes
                          (list (list :dir "/tmp/ws-1"
                                      :outcome (list :arm :refused
                                                     :value '(:cause (:arm :not-a-worktree :value nil))))
                                (list :dir "/tmp/ws-2"
                                      :outcome (list :arm :registered
                                                     :value (list :workspace (agent-repl-test-host--ref "id-2" "/tmp/ws-2"))))))))
        ;; Act
        (agent-repl-host-on-link-up conn)
        ;; Assert
        (should (agent-repl-host-detached-p "ws-1"))
        (should (agent-repl-test-host--logged-p :error "elisp.host.register-refused dir=\"/tmp/ws-1\""))
        (should (eq conn (agent-repl-host-conn "ws-2")))
        (should-not (agent-repl-host-detached-p "ws-2"))))))

(ert-deftest agent-repl-test-host-link-up-batch-failed-dir-is-recorded-with-its-cause ()
  "A dir the daemon could not register is recorded at ERROR with its cause."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dirs '("ws-1")
      ;; Arrange
      (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
        (setq agent-repl-test-host--register-all-answer
              (list :response
                    (list :outcomes
                          (list (list :dir "/tmp/ws-1"
                                      :outcome (list :arm :failed :value '(:cause "git broke")))))))
        ;; Act
        (agent-repl-host-on-link-up conn)
        ;; Assert
        (should (agent-repl-test-host--logged-p
                 :error "elisp.host.register-failed dir=\"/tmp/ws-1\" detail=\"git broke\""))
        (should (agent-repl-host-detached-p "ws-1"))))))

(ert-deftest agent-repl-test-host-link-up-batch-unpaired-answer-fails-hard ()
  "An answer whose outcomes do not pair with the dirs is a broken contract."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dirs '("ws-1" "ws-2")
      ;; Arrange
      (let ((conn (agent-repl-connect-open "127.0.0.1:9001"))
            fatals)
        (setq agent-repl-test-host--register-all-answer
              (list :response (list :outcomes (list (list :dir "/tmp/ws-1"
                                                          :outcome (list :arm :failed :value nil))))))
        (cl-letf (((symbol-function 'agent-repl--emit-fatal) (agent-repl-test--fatal-into fatals)))
          ;; Act / Assert
          (should-error (agent-repl-host-on-link-up conn)))
        (should (string-match-p "elisp.host.register-all-unpaired" (car fatals)))))))

(ert-deftest agent-repl-test-host-a-failed-link-up-walk-is-walked-again-at-promotion ()
  "A workspace a failed link-up left detached is walked onto the next promotion."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dirs '("ws-1")
      ;; Arrange
      (let ((up (agent-repl-connect-open "127.0.0.1:9001"))
            (next (agent-repl-connect-open "127.0.0.1:9002")))
        (setq agent-repl-test-host--register-answer
              (list :failure (list :kind :transport :message "reset")))
        (agent-repl-host-on-link-up up)
        (setq agent-repl-test-host--register-answer
              (list :response (list :arm :success :value (list :workspace (agent-repl-test-host--ref)))))
        ;; Act
        (agent-repl-host-on-link-promote up next)
        ;; Assert
        (should (equal (agent-repl-test-host--registered-dirs next) '("/tmp/ws-1")))
        (should (eq next (agent-repl-host-conn "ws-1")))))))

(ert-deftest agent-repl-test-host-selecting-a-detached-workspace-walks-it-onto-the-live-daemon ()
  "Selecting a detached workspace starts its walk onto the live daemon."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dirs '("ws-1")
      ;; Arrange
      (let ((up (agent-repl-connect-open "127.0.0.1:9001"))
            (live (agent-repl-connect-open "127.0.0.1:9002")))
        (setq agent-repl-test-host--register-answer
              (list :failure (list :kind :transport :message "reset")))
        (agent-repl-host-on-link-up up)
        (agent-repl-host--put "ws-1" :ref (agent-repl-test-host--ref))
        (setq agent-repl-test-host--register-answer
              (list :response (list :arm :success :value (list :workspace (agent-repl-test-host--ref))))
              agent-repl-test-host--live live
              agent-repl-test-host--calls nil)
        ;; Act
        (agent-repl-host-select "ws-1")
        ;; Assert
        (should (equal (agent-repl-test-host--calls-to "RegisterWorkspace" live)
                       (list (list "RegisterWorkspace" live '(:dir "/tmp/ws-1")))))
        (should-not (agent-repl-host-detached-p "ws-1"))))))

(ert-deftest agent-repl-test-host-selecting-a-detached-workspace-with-a-walk-in-flight-adds-none ()
  "A selection while the walk onto the live daemon is in flight starts no second."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dirs '("ws-1")
      ;; Arrange
      (let ((live (agent-repl-connect-open "127.0.0.1:9002")))
        (setq agent-repl-test-host--register-answer '(:held)
              agent-repl-test-host--live live)
        (agent-repl-host-on-link-up live)
        (agent-repl-host--put "ws-1" :detached t)
        (agent-repl-host--put "ws-1" :ref (agent-repl-test-host--ref))
        (setq agent-repl-test-host--calls nil)
        ;; Act
        (agent-repl-host-select "ws-1")
        ;; Assert
        (should-not (agent-repl-test-host--registered-dirs live))
        (should (agent-repl-test-host--logged-p :log "elisp.host.reattach-in-flight ws=ws-1 trigger=select"))))))

(ert-deftest agent-repl-test-host-selecting-an-attached-workspace-walks-nothing ()
  "A selection of a workspace its daemon serves registers nothing."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((conn (agent-repl-connect-open "127.0.0.1:9001")))
        (agent-repl-test-host--subscribe "ws-1" conn)
        (setq agent-repl-test-host--live conn
              agent-repl-test-host--calls nil)
        ;; Act
        (agent-repl-host-select "ws-1")
        ;; Assert
        (should-not (agent-repl-test-host--registered-dirs conn))))))

(ert-deftest agent-repl-test-host-page-conn-is-the-own-connection-while-attached ()
  "An attached workspace\\='s page loads from the daemon that serves it."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((own (agent-repl-connect-open "127.0.0.1:9001")))
      (agent-repl-test-host--subscribe "ws-1" own)
      (setq agent-repl-test-host--live (agent-repl-connect-open "127.0.0.1:9002"))
      ;; Act / Assert
      (should (eq own (agent-repl-host-page-conn "ws-1"))))))

(ert-deftest agent-repl-test-host-page-conn-of-a-detached-workspace-is-the-live-link ()
  "A detached workspace with no connection loads its page from the live link."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((live (agent-repl-connect-open "127.0.0.1:9002")))
      (agent-repl-host--put "ws-1" :ref (agent-repl-test-host--ref))
      (agent-repl-host--put "ws-1" :detached t)
      (setq agent-repl-test-host--live live)
      ;; Act / Assert
      (should (eq live (agent-repl-host-page-conn "ws-1")))
      (should (agent-repl-test-host--logged-p
               :info "elisp.host.page-conn-from-live-link ws=ws-1 address=\"127.0.0.1:9002\" walk=none")))))

(ert-deftest agent-repl-test-host-page-conn-of-a-detached-workspace-is-nil-with-no-link ()
  "With no link standing there is no daemon to load a page from."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-host--put "ws-1" :ref (agent-repl-test-host--ref))
    (agent-repl-host--put "ws-1" :detached t)
    (setq agent-repl-test-host--live nil)
    ;; Act / Assert
    (should-not (agent-repl-host-page-conn "ws-1"))))

(ert-deftest agent-repl-test-host-page-conn-of-an-attached-workspace-without-a-connection-is-nil ()
  "A workspace that is not detached never borrows the live link."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-host--put "ws-1" :ref (agent-repl-test-host--ref))
    (setq agent-repl-test-host--live (agent-repl-connect-open "127.0.0.1:9002"))
    ;; Act / Assert
    (should-not (agent-repl-host-page-conn "ws-1"))))

(ert-deftest agent-repl-test-host-switching-to-a-detached-workspace-walks-it-onto-the-live-daemon ()
  "A switch to a detached workspace walks it onto the live daemon.
2026-11-03: the switch selected the workspace and started no walk.  The
walk reloads no page: the page reopens its own streams at the shared
address."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dirs '("ws-1")
      ;; Arrange
      (let ((live (agent-repl-connect-open "127.0.0.1:9002")))
        (agent-repl-host--put "ws-1" :ref (agent-repl-test-host--ref))
        (agent-repl-host--put "ws-1" :detached t)
        (setq agent-repl-test-host--live live
              agent-repl-test-host--current-ws "ws-1")
        (cl-letf (((symbol-function 'agent-repl-link-primary) (lambda () live)))
          ;; Act
          (agent-repl-host-request-switch "ws-1" 'cycle))
        ;; Assert
        (should (equal (agent-repl-test-host--registered-dirs live) '("/tmp/ws-1")))
        (should-not (assq :reload agent-repl-test-host--effects))))))

;;;; ---- The one record of a registration's fate ----

(ert-deftest agent-repl-test-host-record-registration-answers-a-registered-ref ()
  "A registered dir is recorded at INFO with its id, and its ref answered."
  (agent-repl-test-host--with-harness
    ;; Act
    (let ((ref (agent-repl-host--record-registration
                nil "/w" :registered '(:workspace (:id "ws-7" :dir "/w")))))
      ;; Assert
      (should (equal ref '(:id "ws-7" :dir "/w")))
      (should (agent-repl-test-host--logged-p :info "elisp.host.registered dir=\"/w\" id=\"ws-7\"")))))

(ert-deftest agent-repl-test-host-record-registration-records-a-refusal-and-answers-nil ()
  "A refused dir is recorded at ERROR with the refusal, and answers no ref."
  (agent-repl-test-host--with-harness
    ;; Act / Assert
    (should-not (agent-repl-host--record-registration nil "/w" :refused '(:cause (:arm :not-a-worktree))))
    (should (agent-repl-test-host--logged-p :error "elisp.host.register-refused dir=\"/w\" error="))))

(ert-deftest agent-repl-test-host-record-registration-records-a-failure-and-answers-nil ()
  "A dir whose registration broke is recorded at ERROR with what broke."
  (agent-repl-test-host--with-harness
    ;; Act / Assert
    (should-not (agent-repl-host--record-registration nil "/w" :failed "git broke"))
    (should (agent-repl-test-host--logged-p :error "elisp.host.register-failed dir=\"/w\" detail=\"git broke\""))))

(ert-deftest agent-repl-test-host-record-registration-fails-hard-on-an-unknown-arm ()
  "An arm the recorder does not know is a caller bug."
  (agent-repl-test-host--with-harness
    (let (fatals)
      (cl-letf (((symbol-function 'agent-repl--emit-fatal) (agent-repl-test--fatal-into fatals)))
        ;; Act / Assert
        (should-error (agent-repl-host--record-registration nil "/w" :teleported nil))
        (should (string-match-p "record-registration-unknown-arm" (car fatals)))))))

;; A REGISTRATION REFUSED `transferring_away' IS HANDOVER NEWS: the daemon
;; named the successor it handed the workspace to, so the walk goes on to it.

(defconst agent-repl-test-host--register-handed-away
  (list :response (list :arm :error
                        :value '(:cause (:arm :transferring-away :value (:address "127.0.0.1:9100")))))
  "A RegisterWorkspace answer refusing a workspace handed to 127.0.0.1:9100.")

(defmacro agent-repl-test-host--registering-at-the-incumbent (&rest body)
  "Run BODY with ws-1 standing on an incumbent that refuses its registration.
The incumbent answers `transferring_away' naming 127.0.0.1:9100.
INCUMBENT is bound to its connection."
  (declare (indent 0))
  `(agent-repl-test-host--with-harness
     (agent-repl-test-host--with-dirs '("ws-1")
       (let ((incumbent (agent-repl-connect-open "127.0.0.1:9001")))
         (agent-repl-test-host--subscribe "ws-1" incumbent)
         (setq agent-repl-test-host--register-answer agent-repl-test-host--register-handed-away
               agent-repl-test-host--calls nil)
         ,@body))))

(ert-deftest agent-repl-test-host-record-registration-routes-a-workspace-handed-away ()
  "A workspace's registration refused transferring_away is recorded at INFO
and handed to the handover walk, never recorded as a refusal."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let (routed)
      (cl-letf (((symbol-function 'agent-repl-host-handle-refusal)
                 (lambda (ws arm) (push (list ws arm) routed))))
        ;; Act
        (should-not (agent-repl-host--record-registration
                     "ws-1" "/w" :refused
                     '(:cause (:arm :transferring-away :value (:address "127.0.0.1:9100")))
                     "ws-1")))
      ;; Assert
      (should (equal routed '(("ws-1" (:arm :transferring-away :value (:address "127.0.0.1:9100"))))))
      (should (agent-repl-test-host--logged-p
               :info "elisp.host.register-transferring-away dir=\"/w\" fields=(:address \"127.0.0.1:9100\")"))
      (should-not (agent-repl-test-host--logged-p :error "elisp.host.register-refused")))))

(ert-deftest agent-repl-test-host-record-registration-of-no-workspace-handed-away-is-a-refusal ()
  "A dir registered before any workspace exists has no walk to route, so its
transferring_away is recorded at ERROR like any refusal."
  (agent-repl-test-host--with-harness
    ;; Act
    (agent-repl-host--record-registration
     nil "/w" :refused '(:cause (:arm :transferring-away :value (:address "127.0.0.1:9100"))))
    ;; Assert
    (should (agent-repl-test-host--logged-p :error "elisp.host.register-refused dir=\"/w\""))))

(ert-deftest agent-repl-test-host-register-walk-refused-transferring-away-adopts-on-the-successor ()
  "THE DEFECT: an incumbent that handed the workspace on answered its
registration success, and Emacs stayed on it.  Refused, the walk adopts
the workspace on the successor the refusal names."
  (agent-repl-test-host--registering-at-the-incumbent
    ;; Arrange
    (let ((successor (agent-repl-connect-open "127.0.0.1:9100")))
      (setq agent-repl-test-host--successor successor)
      ;; Act
      (agent-repl-host--reattach "ws-1" incumbent :register "not-yet-adopted")
      ;; Assert
      (should (equal (assoc "AdoptHostWorkspace" agent-repl-test-host--calls)
                     (list "AdoptHostWorkspace" successor
                           (list :workspace (agent-repl-test-host--ref))))))))

(ert-deftest agent-repl-test-host-register-walk-refused-transferring-away-records-no-failure ()
  "The superseded register walk ends without a register-failed ERROR."
  (agent-repl-test-host--registering-at-the-incumbent
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100"))
    ;; Act
    (agent-repl-host--reattach "ws-1" incumbent :register "not-yet-adopted")
    ;; Assert
    (should-not (seq-some (lambda (entry) (eq (car entry) :error)) agent-repl-test-host--logs))
    (should (agent-repl-test-host--logged-p :info "elisp.host.register-transferring-away"))))

(ert-deftest agent-repl-test-host-batched-walk-refused-transferring-away-adopts-on-the-successor ()
  "Each dir of a batch refused transferring_away walks on to the successor,
with no register-failed ERROR."
  (agent-repl-test-host--registering-at-the-incumbent
    ;; Arrange
    (let ((successor (agent-repl-connect-open "127.0.0.1:9100")))
      (setq agent-repl-test-host--successor successor)
      ;; Act
      (agent-repl-host--reattach-all '("ws-1") incumbent "link-up")
      ;; Assert
      (should (equal (assoc "AdoptHostWorkspace" agent-repl-test-host--calls)
                     (list "AdoptHostWorkspace" successor
                           (list :workspace (agent-repl-test-host--ref)))))
      (should-not (seq-some (lambda (entry) (eq (car entry) :error)) agent-repl-test-host--logs)))))

(ert-deftest agent-repl-test-host-lone-and-batched-registrations-share-one-record ()
  "A lone register and a batch record a failed dir through the one recorder."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dirs '("ws-1")
      ;; Arrange
      (let ((conn (agent-repl-connect-open "127.0.0.1:9001"))
            recorded)
        (setq agent-repl-test-host--register-answer
              (list :failure "boom")
              agent-repl-test-host--register-all-answer
              (list :response (list :outcomes (list (list :dir "/tmp/ws-1"
                                                          :outcome (list :arm :failed :value '(:cause "boom")))))))
        (cl-letf (((symbol-function 'agent-repl-host--record-registration)
                   (lambda (_scope dir arm value) (push (list dir arm value) recorded) nil)))
          ;; Act
          (agent-repl-host-register conn "/tmp/ws-1" #'ignore)
          (agent-repl-host-on-link-up conn))
        ;; Assert
        (should (equal recorded '(("/tmp/ws-1" :failed "boom") ("/tmp/ws-1" :failed "boom"))))))))

;;;; ---- The call gate: a workspace's calls wait for its adopt's answer ----

(defvar agent-repl-test-host--gated nil
  "Calls the gate sent or failed, oldest first: (METHOD :sent CONN) or (METHOD :failed DETAIL).")

(defun agent-repl-test-host--gate (conn method &optional ws-ref send)
  "Pass METHOD's call naming WS-REF (the harness's ref by default) on CONN through the gate.
SEND, when given, replaces the recording send."
  (agent-repl-host-gate-call
   conn method (list :workspace (or ws-ref (agent-repl-test-host--ref)))
   (or send
       (lambda (target)
         (setq agent-repl-test-host--gated
               (append agent-repl-test-host--gated (list (list method :sent target))))))
   (lambda (detail)
     (setq agent-repl-test-host--gated
           (append agent-repl-test-host--gated (list (list method :failed detail)))))))

(defmacro agent-repl-test-host--mid-adopt (&rest body)
  "Run BODY with ws-1 transferred to a successor whose adopt is unanswered.
OLD and SUCCESSOR are bound to the two daemons\\=' connections."
  (declare (indent 0))
  `(agent-repl-test-host--with-harness
     (let ((agent-repl-test-host--gated nil)
           (successor (agent-repl-connect-open "127.0.0.1:9100"))
           (old (agent-repl-connect-open "127.0.0.1:9001")))
       (setq agent-repl-test-host--successor successor
             agent-repl-test-host--adopt-answer (list :held))
       (agent-repl-test-host--subscribe "ws-1" old)
       (agent-repl-test-host--push "ws-1" (list :arm :transferred :value nil))
       ,@body)))

(defun agent-repl-test-host--answer-adopt-failure (detail)
  "Answer the OLDEST held call, the adopt, with the transport failure DETAIL."
  (let ((call (pop agent-repl-test-host--held)))
    (funcall (cdr call) detail)))

(ert-deftest agent-repl-test-host-call-gate-holds-a-call-while-its-adopt-is-unanswered ()
  "THE DEFECT: calls about a workspace reached the successor before its adopt was answered.
The 2026-11-13 14:42 deploy lost ReportPageUnloading,
ReportUserInteraction and SelectWorkspace that way, each refused
`not_yet_adopted'."
  (agent-repl-test-host--mid-adopt
    ;; Act
    (agent-repl-test-host--gate successor "ReportUserInteraction")
    ;; Assert
    (should (null agent-repl-test-host--gated))
    (should (agent-repl-test-host--logged-p :info "elisp.host.call-held ws=ws-1 method=ReportUserInteraction held=1"))))

(ert-deftest agent-repl-test-host-call-gate-holds-without-waiting ()
  "A held call returns at once and blocks on nothing, so the editor keeps working."
  (agent-repl-test-host--mid-adopt
    ;; Arrange
    (let ((waited nil))
      (cl-letf (((symbol-function 'accept-process-output)
                 (lambda (&rest _) (push :accept-process-output waited) nil))
                ((symbol-function 'sleep-for)
                 (lambda (&rest _) (push :sleep-for waited) nil))
                ((symbol-function 'sit-for)
                 (lambda (&rest _) (push :sit-for waited) t)))
        ;; Act
        (agent-repl-test-host--gate successor "SelectWorkspace")
        (agent-repl-test-host--gate successor "SelectWorkspace"))
      ;; Assert
      (should (null waited))
      (should (= 2 (length (plist-get (agent-repl-host--entry "ws-1") :held-calls)))))))

(ert-deftest agent-repl-test-host-call-gate-sends-held-calls-in-order-on-the-adopt-reply ()
  "The adopt's success sends every held call, oldest first, to the successor."
  (agent-repl-test-host--mid-adopt
    ;; Arrange
    (agent-repl-test-host--gate successor "SelectWorkspace")
    (agent-repl-test-host--gate successor "ReportPageUnloading")
    (agent-repl-test-host--gate successor "SelectWorkspace")
    ;; Act
    (agent-repl-test-host--answer-held (list :arm :success :value nil))
    ;; Assert
    (should (equal agent-repl-test-host--gated
                   (list (list "SelectWorkspace" :sent successor)
                         (list "ReportPageUnloading" :sent successor)
                         (list "SelectWorkspace" :sent successor))))
    (should (agent-repl-test-host--logged-p :info "elisp.host.held-calls-sent ws=ws-1 count=3 outcome=adopted"))))

(ert-deftest agent-repl-test-host-call-gate-sends-held-calls-after-a-failed-adopt ()
  "An adopt that fails or times out still sends the held calls, at the daemon WS is put back on."
  (agent-repl-test-host--mid-adopt
    ;; Arrange
    (agent-repl-test-host--gate successor "ReportUserInteraction")
    ;; Act
    (agent-repl-test-host--answer-adopt-failure (list :kind :timeout :message "no answer"))
    ;; Assert
    (should (equal agent-repl-test-host--gated (list (list "ReportUserInteraction" :sent old))))
    (should (agent-repl-test-host--logged-p :error "elisp.host.adopt-failed ws=ws-1"))
    (should (agent-repl-test-host--logged-p :info "elisp.host.held-calls-sent ws=ws-1 count=1 outcome=failed"))
    (should (null (plist-get (agent-repl-host--entry "ws-1") :held-calls)))))

(ert-deftest agent-repl-test-host-call-gate-sends-held-calls-after-a-refused-adopt ()
  "A refused adopt sends the held calls to the daemon that still serves WS."
  (agent-repl-test-host--mid-adopt
    ;; Arrange
    (agent-repl-test-host--gate successor "SelectWorkspace")
    ;; Act
    (agent-repl-test-host--answer-held (list :arm :error :value nil))
    ;; Assert
    (should (equal agent-repl-test-host--gated (list (list "SelectWorkspace" :sent old))))
    (should (agent-repl-test-host--logged-p :info "elisp.host.held-calls-sent ws=ws-1 count=1 outcome=refused"))))

(ert-deftest agent-repl-test-host-call-gate-sends-at-once-for-a-workspace-not-mid-adopt ()
  "With no adopt outstanding, a call goes out at once on the connection it names."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (let ((agent-repl-test-host--gated nil)
          (conn (agent-repl-connect-open "127.0.0.1:9001")))
      (agent-repl-test-host--subscribe "ws-1" conn)
      ;; Act
      (agent-repl-test-host--gate conn "ReportUserInteraction")
      ;; Assert
      (should (equal agent-repl-test-host--gated (list (list "ReportUserInteraction" :sent conn)))))))

(ert-deftest agent-repl-test-host-call-gate-sends-at-once-a-call-to-another-daemon ()
  "Only a call addressed to the daemon the adopt is on is held."
  (agent-repl-test-host--mid-adopt
    ;; Act
    (agent-repl-test-host--gate old "ReportUserInteraction")
    ;; Assert
    (should (equal agent-repl-test-host--gated (list (list "ReportUserInteraction" :sent old))))))

(ert-deftest agent-repl-test-host-call-gate-sends-at-once-a-call-about-another-workspace ()
  "A call naming a workspace that is not mid-adopt goes out at once."
  (agent-repl-test-host--mid-adopt
    ;; Act
    (agent-repl-test-host--gate successor "ReportUserInteraction"
                                (agent-repl-test-host--ref "id-2" "/tmp/ws-2"))
    ;; Assert
    (should (equal agent-repl-test-host--gated (list (list "ReportUserInteraction" :sent successor))))))

(ert-deftest agent-repl-test-host-call-gate-never-holds-the-adopt-itself ()
  "The adopt is what ends the hold, so it is never held behind it."
  (agent-repl-test-host--mid-adopt
    ;; Act
    (agent-repl-test-host--gate successor "AdoptHostWorkspace")
    ;; Assert
    (should (equal agent-repl-test-host--gated (list (list "AdoptHostWorkspace" :sent successor))))))

(ert-deftest agent-repl-test-host-call-gate-fails-a-held-call-with-no-daemon-to-go-to ()
  "A held call that finds no connection answers its own ON-FAILURE, at ERROR."
  (agent-repl-test-host--mid-adopt
    ;; Arrange
    (agent-repl-test-host--gate successor "ReportUserInteraction")
    (cl-letf (((symbol-function 'agent-repl-host-conn-or-primary) (lambda (_ws) nil)))
      ;; Act
      (agent-repl-test-host--answer-held (list :arm :success :value nil)))
    ;; Assert
    (should (equal (mapcar #'cadr agent-repl-test-host--gated) '(:failed)))
    (should (eq (plist-get (nth 2 (car agent-repl-test-host--gated)) :kind) :transport))
    (should (agent-repl-test-host--logged-p
             :error "elisp.host.held-call-unsent ws=ws-1 method=ReportUserInteraction outcome=adopted reason=no-connection"))))

(ert-deftest agent-repl-test-host-call-gate-fails-a-held-call-whose-send-signals-and-sends-the-rest ()
  "A held send that signals a transport error fails that call alone."
  (agent-repl-test-host--mid-adopt
    ;; Arrange
    (agent-repl-test-host--gate successor "SelectWorkspace" nil
                                (lambda (_target)
                                  (signal 'agent-repl-connect-error
                                          (list (list :kind :transport :message "closed")))))
    (agent-repl-test-host--gate successor "ReportUserInteraction")
    ;; Act
    (agent-repl-test-host--answer-held (list :arm :success :value nil))
    ;; Assert
    (should (equal agent-repl-test-host--gated
                   (list (list "SelectWorkspace" :failed (list :kind :transport :message "closed"))
                         (list "ReportUserInteraction" :sent successor))))
    (should (agent-repl-test-host--logged-p :error "elisp.host.held-call-unsent ws=ws-1 method=SelectWorkspace"))))

(ert-deftest agent-repl-test-host-call-gate-sends-held-calls-when-a-register-walk-supersedes-the-adopt ()
  "A newer walk that is not an adopt drops the adopt's answer, so the hold ends with it."
  (agent-repl-test-host--mid-adopt
    ;; Arrange
    (agent-repl-test-host--gate successor "ReportUserInteraction")
    ;; Act
    (agent-repl-host--begin-walk "ws-1" successor :register "test")
    ;; Assert
    (should (equal agent-repl-test-host--gated (list (list "ReportUserInteraction" :sent successor))))
    (should (agent-repl-test-host--logged-p :info "elisp.host.held-calls-sent ws=ws-1 count=1 outcome=superseded"))))

(ert-deftest agent-repl-test-host-call-gate-keeps-holding-across-a-newer-adopt-onto-the-same-daemon ()
  "A retried adopt onto the same successor keeps the calls held for its answer."
  (agent-repl-test-host--mid-adopt
    ;; Arrange
    (agent-repl-test-host--gate successor "ReportUserInteraction")
    ;; Act
    (agent-repl-host--begin-walk "ws-1" successor :adopt "test")
    ;; Assert
    (should (null agent-repl-test-host--gated))))

(ert-deftest agent-repl-test-host-call-gate-sends-held-calls-when-the-transfer-is-withdrawn ()
  "A withdrawn transfer puts WS back, and its held calls go there."
  (agent-repl-test-host--mid-adopt
    ;; Arrange
    (agent-repl-test-host--gate successor "ReportUserInteraction")
    ;; Act
    (agent-repl-test-host--push "ws-1" (list :arm :transfer-withdrawn :value nil))
    ;; Assert
    (should (equal agent-repl-test-host--gated (list (list "ReportUserInteraction" :sent old))))))

(ert-deftest agent-repl-test-host-call-gate-sends-held-calls-before-the-workspace-is-forgotten ()
  "A held call is the user's, and is never dropped with its workspace."
  (agent-repl-test-host--mid-adopt
    ;; Arrange
    (agent-repl-test-host--gate successor "ReportUserInteraction")
    ;; Act
    (agent-repl-host-forget "ws-1")
    ;; Assert
    (should (equal (mapcar #'car agent-repl-test-host--gated) '("ReportUserInteraction")))
    (should (agent-repl-test-host--logged-p :info "elisp.host.held-calls-sent ws=ws-1 count=1 outcome=forgotten"))))

;;;; ---- A handover walks a workspace ONCE, onto the connection that stays ----
;;
;; Every daemon of a handover serves one shared address, so an adopt goes
;; out on the primary link, the OUTGOING daemon's connection.  2026-11-22:
;; each deploy then walked the viewed workspace three times (the adopt, the
;; promotion's register walk, and a later dead-connection walk).

(defmacro agent-repl-test-host--with-retiring-primary (&rest body)
  "Run BODY with `old' the live primary, `new' the promotion's connection, ws-1 on `old'."
  (declare (indent 0))
  `(agent-repl-test-host--with-harness
     (agent-repl-test-host--with-dir
       (let ((old (agent-repl-connect-open "127.0.0.1:59704"))
             (new (agent-repl-connect-open "127.0.0.1:59704")))
         (setq agent-repl-test-host--live old)
         (agent-repl-test-host--subscribe "ws-1" old)
         ,@body))))

(defun agent-repl-test-host--adopt-on-retiring (ws)
  "Deliver WS's `transferred' push, which adopts WS on the primary."
  (agent-repl-test-host--push ws '(:arm :transferred :value nil)))

(ert-deftest agent-repl-test-host-handover-adopt-leaves-the-stream-on-the-retiring-primary ()
  "An adopt answered on the outgoing primary moves no stream."
  (agent-repl-test-host--with-retiring-primary
    ;; Arrange
    (setq agent-repl-test-host--walk nil)
    ;; Act
    (agent-repl-test-host--adopt-on-retiring "ws-1")
    ;; Assert
    (should (equal (reverse agent-repl-test-host--walk) '(:adopt)))
    (should (eq (plist-get (agent-repl-host-stream "ws-1") :conn) old))))

(ert-deftest agent-repl-test-host-handover-adopt-settles-the-walk-and-logs-the-deferral ()
  "The adopt ends its walk, and the deferral names the connection's identity."
  (agent-repl-test-host--with-retiring-primary
    ;; Act
    (agent-repl-test-host--adopt-on-retiring "ws-1")
    ;; Assert
    (should-not (agent-repl-host-adopting-p "ws-1"))
    (should-not (agent-repl-host-detached-p "ws-1"))
    (should (agent-repl-test-host--logged-p
             :info (format "elisp.host.stream-move-deferred ws=ws-1 conn=%s address=\"127.0.0.1:59704\""
                           (agent-repl-host--conn-id old))))))

(ert-deftest agent-repl-test-host-handover-promotion-moves-the-adopted-stream-once ()
  "The promotion's one move puts the stream and the recorded connection on the successor."
  (agent-repl-test-host--with-retiring-primary
    ;; Arrange
    (agent-repl-test-host--adopt-on-retiring "ws-1")
    (setq agent-repl-test-host--walk nil)
    ;; Act
    (agent-repl-host-on-link-promote old new)
    ;; Assert
    (should (equal (reverse agent-repl-test-host--walk) '(:cancel :subscribe)))
    (should (eq (agent-repl-host--recorded-conn "ws-1") new))
    (should (eq (plist-get (agent-repl-host-stream "ws-1") :conn) new))
    (should (agent-repl-test-host--logged-p
             :info (format "elisp.host.stream-moved ws=ws-1 from=%s conn=%s address=\"127.0.0.1:59704\""
                           (agent-repl-host--conn-id old) (agent-repl-host--conn-id new))))))

(ert-deftest agent-repl-test-host-handover-promotion-runs-no-promotion-walk-for-an-adopted-workspace ()
  "No registration and no `promotion' reattach follows an adopt that already moved WS."
  (agent-repl-test-host--with-retiring-primary
    ;; Arrange
    (agent-repl-test-host--adopt-on-retiring "ws-1")
    (setq agent-repl-test-host--calls nil)
    ;; Act
    (agent-repl-host-on-link-promote old new)
    ;; Assert
    (should-not (agent-repl-test-host--registered-dirs new))
    (should-not (agent-repl-test-host--calls-to "RegisterWorkspaces" new))
    (should-not (agent-repl-test-host--logged-p :info "trigger=promotion"))
    (should (agent-repl-test-host--logged-p :info "elisp.host.link-promote left-behind=0 moved=1"))))

(ert-deftest agent-repl-test-host-handover-predecessor-exit-causes-no-dead-connection-walk ()
  "After the promotion closes the old connection WS resolves its connection with no walk."
  (agent-repl-test-host--with-retiring-primary
    ;; Arrange
    (agent-repl-test-host--adopt-on-retiring "ws-1")
    (agent-repl-host-on-link-promote old new)
    (setq agent-repl-test-host--live new
          agent-repl-test-host--logs nil)
    ;; Act
    (agent-repl-connect-close old)
    (let ((resolved (agent-repl-host-conn "ws-1")))
      ;; Assert
      (should (eq resolved new)))
    (should-not (agent-repl-test-host--logged-p :info "elisp.host.dead-connection"))
    (should-not (agent-repl-test-host--logged-p :info "elisp.host.reattach "))))

(ert-deftest agent-repl-test-host-handover-old-stream-ending-before-the-promotion-starts-no-walk ()
  "The outgoing daemon's exit ends WS's stream; the promotion, not a walk of its own, moves it."
  (agent-repl-test-host--with-retiring-primary
    ;; Arrange
    (agent-repl-test-host--adopt-on-retiring "ws-1")
    (setq agent-repl-test-host--logs nil
          agent-repl-test-host--calls nil)
    ;; Act
    (agent-repl-test-host--lose "ws-1")
    ;; Assert
    (should-not (agent-repl-host-detached-p "ws-1"))
    (should-not (agent-repl-test-host--logged-p :info "elisp.host.reattach "))
    (should (agent-repl-test-host--logged-p :info "elisp.host.stream-ended-awaiting-promotion ws=ws-1"))
    ;; Act
    (agent-repl-host-on-link-promote old new)
    ;; Assert
    (should (eq (plist-get (agent-repl-host-stream "ws-1") :conn) new))
    (should-not (agent-repl-test-host--registered-dirs new))))

(ert-deftest agent-repl-test-host-handover-adopt-onto-the-successor-moves-the-stream-at-once ()
  "An adopt on a connection that is not retiring moves the stream as it always did."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (setq agent-repl-test-host--successor (agent-repl-connect-open "127.0.0.1:9100"))
    (agent-repl-test-host--subscribe "ws-1")
    (setq agent-repl-test-host--walk nil)
    ;; Act
    (agent-repl-test-host--adopt-on-retiring "ws-1")
    ;; Assert
    (should (equal (reverse agent-repl-test-host--walk) '(:adopt :cancel :subscribe)))
    (should (eq (plist-get (agent-repl-host-stream "ws-1") :conn) agent-repl-test-host--successor))
    (should-not (plist-get (agent-repl-host--entry "ws-1") :stream-due))))

(ert-deftest agent-repl-test-host-handover-link-down-forgets-the-owed-move ()
  "A link that goes down before any promotion leaves no move owed."
  (agent-repl-test-host--with-retiring-primary
    ;; Arrange
    (agent-repl-test-host--adopt-on-retiring "ws-1")
    ;; Act
    (agent-repl-host-on-link-down old)
    ;; Assert
    (should-not (plist-get (agent-repl-host--entry "ws-1") :stream-due))
    (should-not (agent-repl-host--recorded-conn "ws-1"))))

(ert-deftest agent-repl-test-host-handover-a-move-owed-off-the-old-connection-fails-hard ()
  "A move owed for a workspace recorded elsewhere than on OLD is an invariant breach."
  (agent-repl-test-host--with-retiring-primary
    ;; Arrange
    (agent-repl-test-host--adopt-on-retiring "ws-1")
    (agent-repl-host--put "ws-1" :conn new)
    (let ((fatals nil))
      (cl-letf (((symbol-function 'agent-repl--emit-fatal) (agent-repl-test--fatal-into fatals)))
        ;; Act
        (should-error (agent-repl-host--move-due-streams old new))
        ;; Assert
        (should (string-search "elisp.host.stream-due-off-old ws=ws-1" (car fatals)))))))

(ert-deftest agent-repl-test-host-dead-connection-check-logs-the-recorded-connection ()
  "The dead-connection walk's trigger names the recorded connection and the live one."
  (agent-repl-test-host--with-harness
    (agent-repl-test-host--with-dir
      ;; Arrange
      (let ((dead (agent-repl-connect-open "127.0.0.1:59704"))
            (live (agent-repl-connect-open "127.0.0.1:59704")))
        (agent-repl-test-host--subscribe "ws-1" dead)
        (setq agent-repl-test-host--live live)
        (agent-repl-connect-close dead)
        ;; Act
        (agent-repl-host-conn "ws-1")
        ;; Assert
        (should (agent-repl-test-host--logged-p
                 :info (format "elisp.host.dead-connection ws=ws-1 recorded=%s address=\"127.0.0.1:59704\" live=%s"
                               (agent-repl-host--conn-id dead) (agent-repl-host--conn-id live))))))))

;; Regression, deploy 2026-12-06T01:58:56Z: a workspace torn down while its
;; held ReportPageState was in flight had that call answered `not_yet_adopted'
;; after the forget, and the refusal's walk wrote a host entry with no ref and
;; failed at the adopt (`elisp.host.adopt-without-ref').

(ert-deftest agent-repl-test-host-a-handover-refusal-after-the-forget-walks-nothing ()
  "A handover refusal for a forgotten workspace is recorded and dropped."
  (dolist (arm (list (list :arm :not-yet-adopted)
                     (list :arm :transferring-away :value (list :address "127.0.0.1:9100"))))
    (agent-repl-test-host--with-harness
      ;; Arrange
      (agent-repl-test-host--subscribe "ws-1")
      (agent-repl-host-forget "ws-1")
      (let ((calls (length agent-repl-test-host--calls)))
        ;; Act
        (agent-repl-host-handle-refusal "ws-1" arm)
        ;; Assert
        (should (agent-repl-test-host--logged-p :info "elisp.host.refusal-after-forget ws=ws-1"))
        (should-not (agent-repl-test-host--logged-p :error "adopt-without-ref"))
        (should-not (agent-repl-host--entry "ws-1"))
        (should (= calls (length agent-repl-test-host--calls)))))))

(ert-deftest agent-repl-test-host-a-handover-refusal-for-a-viewed-workspace-still-walks ()
  "The forget check leaves a viewed workspace's refusal walking its adopt."
  (agent-repl-test-host--with-harness
    ;; Arrange
    (agent-repl-test-host--subscribe "ws-1")
    (let ((walked nil))
      (cl-letf (((symbol-function 'agent-repl-host--reattach)
                 (lambda (ws _new claim trigger &optional _on-settled)
                   (setq walked (list ws claim trigger)))))
        ;; Act
        (agent-repl-host-handle-refusal "ws-1" (list :arm :not-yet-adopted))
        ;; Assert
        (should (equal walked '("ws-1" :adopt "not-yet-adopted")))
        (should-not (agent-repl-test-host--logged-p :info "refusal-after-forget"))))))
