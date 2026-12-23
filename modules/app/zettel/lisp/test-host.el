;;; test-host.el --- ERT tests for Zettel host.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-host.el -f ert-run-tests-batch-and-exit
;;
;; The rpc layer is stubbed with functions that invoke their callbacks
;; SYNCHRONOUSLY, so every arm — success, daemon-authored error, transport
;; failure — is exercised deterministically with no process anywhere.  The
;; surfaces host.el calls in other modules (`zettel-workspace--notification-activate',
;; `zettel-workspace-frontend-reload-webview', `zettel-workspace-popup-open') are
;; recorded here rather than invoked for real.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Fixtures ----

(defun zettel-workspace-test-host--ref (&optional id dir)
  "Return a decoded `WorkspaceRef' plist, echoed verbatim by production."
  (list :id (or id "ws-id-1") :dir (or dir "/tmp/zettel-workspace-test/ws-1")))

(defun zettel-workspace-test-host--live (&rest overrides)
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

(defun zettel-workspace-test-host--composer (arm)
  "Return a `HostWorkspace' whose live composer oneof is ARM."
  (zettel-workspace-test-host--live :composer (list :arm arm :value nil)))

(defun zettel-workspace-test-host--terminal (&optional rehydratable)
  "Return a `HostWorkspace' whose session standing is terminal."
  (list :session (list :arm :existing
                       :value (list :id (list :value "session-1")
                                    :standing (list :arm :terminal
                                                    :value (list :rehydratable
                                                                 (and rehydratable t)))))
        :naming (list :slug nil :title nil)))

(defun zettel-workspace-test-host--none ()
  "Return a `HostWorkspace' that has never had a session."
  (list :session (list :arm :none :value nil)
        :naming (list :slug nil :title nil)))

;;;; ---- Harness ----

(defvar zettel-workspace-test-host--streams nil
  "Stubbed host streams, newest first: `(:conn C :ref R :on-push F :on-close F)'.")

(defvar zettel-workspace-test-host--cancelled nil
  "Stream records cancelled through the transport, newest first.")

(defvar zettel-workspace-test-host--calls nil
  "Recorded rpc calls, newest first: `(METHOD CONN REQUEST)'.")

(defvar zettel-workspace-test-host--page-states nil
  "Recorded ReportPageState restatements, newest first: `(METHOD CONN REQUEST)'.")

(defvar zettel-workspace-test-host--register-answer nil
  "What the stubbed RegisterWorkspace answers; see the harness.")

(defvar zettel-workspace-test-host--adopt-answer nil
  "What the stubbed AdoptHostWorkspace answers; see the harness.")

(defvar zettel-workspace-test-host--register-all-answer nil
  "What the stubbed RegisterWorkspaces answers, or nil to derive it.
Nil derives each dir='s outcome from
`zettel-workspace-test-host--register-answer'
(`zettel-workspace-test-host--batch-answer'), so a test steers a lone walk and a
batched one the same way.")

(defun zettel-workspace-test-host--batch-answer (request)
  "The RegisterWorkspaces answer REQUEST gets, derived from the lone answer.
A success registers every dir with its ref, a refusal refuses every dir,
and a transport failure or a held call is the batch\='s own."
  (or zettel-workspace-test-host--register-all-answer
      (let ((answer zettel-workspace-test-host--register-answer))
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

(defun zettel-workspace-test-host--registered-dirs (conn)
  "Every dir registered on CONN, lone or batched, oldest first."
  (apply #'append
         (mapcar (lambda (call)
                   (pcase (car call)
                     ("RegisterWorkspace" (list (plist-get (nth 2 call) :dir)))
                     ("RegisterWorkspaces" (plist-get (nth 2 call) :dirs))))
                 (reverse (cl-remove-if-not (lambda (call) (eq (nth 1 call) conn))
                                            zettel-workspace-test-host--calls)))))

(defvar zettel-workspace-test-host--evaluation-answer nil
  "What the stubbed AnswerEditorEvaluation answers; see the harness.")

(defvar zettel-workspace-test-host--select-answer nil
  "What the stubbed SelectWorkspace answers; see the harness.")

(defvar zettel-workspace-test-host--interaction-answer nil
  "What the stubbed ReportUserInteraction answers; see the harness.")

(defvar zettel-workspace-test-host--interaction-standing nil
  "Whether the stubbed roster says an interaction would tell the daemon nothing.")

(defvar zettel-workspace-test-host--unloading-answer nil
  "What the stubbed ReportPageUnloading answers; see the harness.")

(defvar zettel-workspace-test-host--page-state-answer nil
  "What the stubbed ReportPageState answers; see the harness.")

(defvar zettel-workspace-test-host--effects nil
  "W2-B surface calls, newest first: `(NAME . ARGS)'.")

(defvar zettel-workspace-test-host--current-ws nil
  "What the stubbed `zettel-workspace--ws-current-name' answers.")

(defvar zettel-workspace-test-host--logs nil
  "Captured `(LEVEL . TEXT)' log entries, newest first.")

(defvar zettel-workspace-test-host--successor nil
  "What the stubbed `zettel-workspace-link-successor' answers.")

(defvar zettel-workspace-test-host--successor-pending nil
  "What the stubbed `zettel-workspace-link-successor-pending-p' answers.
Non-nil models the real window the outgoing daemon\='s `transferred'
push routinely lands in: the successor was announced and dialed, but its
`WatchDaemon' has not been accepted yet, so
`zettel-workspace-link-successor' still answers nil.")

(defvar zettel-workspace-test-host--walk nil
  "Steps of the adoption walk, newest first: :adopt :reload :cancel :subscribe.")

(defvar zettel-workspace-test-host--dialled nil
  "Addresses handed to the stubbed dial, newest first.")

(defvar zettel-workspace-test-host--timers nil
  "Timers this harness intercepted, newest first: (DELAY FN . ARGS).

NO SCHEDULED WORK ESCAPES A SCENARIO.  Two of host.el\='s handover paths
answer a refusal or a transport failure by SCHEDULING the retry rather
than issuing it (`zettel-workspace-host--on-refused\=',
`zettel-workspace-host--adopt-onto\='), and a real `run-at-time\=' from a batch
scenario outlives it: the timer fires during whatever LATER test is
inside an `accept-process-output\=', and re-walks an adopt against
globals that scenario has rebound.  Measured: with the adopt\='s transport
failure retrying for real, the full `test-zettel.el\=' run failed
`zettel-workspace-itest-host-fault-kind-name-reaches-the-health-buffer\=' about
one run in three, at an assertion rather than a bound and in 14ms, while
the host suite alone passed every time.  So the harness records the
schedule instead of arming it, and a test that wants the retry walked
calls it itself.")

(defvar zettel-workspace-test-host--link-up t
  "What the stubbed `zettel-workspace-link-up-p' answers: an up link by default.")

(defvar zettel-workspace-test-host--live nil
  "What the stubbed `zettel-workspace-link-live' answers: the live daemon, or nil.")

(defvar zettel-workspace-test-host--promotions 0
  "What the stubbed `zettel-workspace-link-promotions' answers: the promotion
epoch.")

(defvar zettel-workspace-test-host--ending nil
  "The connection the stubbed `zettel-workspace-link-ending-p' answers as ending,
or nil.")

(defvar zettel-workspace-test-host--dial-accepts t
  "When non-nil the stubbed dial is ACCEPTED at once and answers a conn.
Nil models the real gate: the dial stands but is not accepted yet, so
`zettel-workspace-link-successor' keeps answering nil.")

(defun zettel-workspace-test-host--logged-p (level substring)
  "Return non-nil when a LEVEL entry containing SUBSTRING was recorded."
  (seq-some (lambda (entry)
              (and (eq (car entry) level)
                   (string-search substring (cdr entry))))
            zettel-workspace-test-host--logs))

(defun zettel-workspace-test-host--answer (answer on-response on-failure)
  "Deliver ANSWER through ON-RESPONSE or ON-FAILURE, synchronously.
ANSWER is `(:response PLIST)' or `(:failure DETAIL)' — the two facts a
unary rpc can produce, which the contract never collapses into one."
  (pcase (car answer)
    (:response (when on-response (funcall on-response (cadr answer))))
    (:failure (when on-failure (funcall on-failure (cadr answer))))
    ;; HELD: the call stays unanswered until the test answers it, in the
    ;; order it chooses (`zettel-workspace-test-host--answer-held').
    (:held (setq zettel-workspace-test-host--held
                 (append zettel-workspace-test-host--held
                         (list (cons on-response on-failure)))))))

(defvar zettel-workspace-test-host--held nil
  "Unanswered calls under a `(:held)' answer, oldest first, as (ON-RESPONSE .
ON-FAILURE).")

(defvar zettel-workspace-test-host--reapplied 0
  "How many times host.el asked roster.el to re-apply `current'.")

(defun zettel-workspace-test-host--answer-held (response)
  "Answer the OLDEST held call with RESPONSE (a response plist)."
  (let ((call (pop zettel-workspace-test-host--held)))
    (funcall (car call) response)))

(defun zettel-workspace-test-host--select-requests ()
  "The request plists of every SelectWorkspace sent, oldest first."
  (mapcar (lambda (call) (nth 2 call))
          (reverse (cl-remove-if-not (lambda (call) (equal (car call) "SelectWorkspace"))
                                     zettel-workspace-test-host--calls))))

(defun zettel-workspace-test-host--select-instants ()
  "The switch instants SelectWorkspace was sent with, oldest first."
  (mapcar (lambda (request) (plist-get request :switch-started-at-ms))
          (zettel-workspace-test-host--select-requests)))

(defun zettel-workspace-test-host--selected-ids ()
  "The ref ids SelectWorkspace was sent for, oldest first."
  (mapcar (lambda (request) (plist-get (plist-get request :workspace) :id))
          (zettel-workspace-test-host--select-requests)))

(defmacro zettel-workspace-test-host--with-harness (&rest body)
  "Run BODY with host.el's whole world faked and its state reset."
  (declare (indent 0))
  `(let ((zettel-workspace-host--by-name (make-hash-table :test 'equal))
         (zettel-workspace-host--select-in-flight nil)
         (zettel-workspace-host--pending-stream nil)
         (zettel-workspace-host--select-queued nil)
         (zettel-workspace-host--confirming nil)
         (zettel-workspace--recency-walk-landing nil)
         (zettel-workspace--recency-walk-origin nil)
         (zettel-workspace-host-last-request nil)
         (zettel-workspace-host--editor-switches 0)
         (zettel-workspace-host-automatic-switch nil)
         (zettel-workspace-roster-following nil)
         (zettel-workspace-roster-landing-under-selection nil)
         (zettel-workspace-roster--stream nil)
         (zettel-workspace-test-host--held nil)
         (zettel-workspace-test-host--reapplied 0)
         (zettel-workspace-host-last-selected-id nil)
         (zettel-workspace-host-reselect-pending nil)
         (zettel-workspace--eager-open-in-progress nil)
         (zettel-workspace-host-update-functions nil)
         (zettel-workspace-test-host--streams nil)
         (zettel-workspace-test-host--cancelled nil)
         (zettel-workspace-test-host--calls nil)
         (zettel-workspace-test-host--page-states nil)
         (zettel-workspace-test-host--effects nil)
         (zettel-workspace-test-host--logs nil)
         (zettel-workspace-test-host--current-ws nil)
         (zettel-workspace-test-host--successor nil)
         (zettel-workspace-test-host--successor-pending nil)
         (zettel-workspace-test-host--walk nil)
         (zettel-workspace-test-host--dialled nil)
         (zettel-workspace-test-host--timers nil)
         (zettel-workspace-test-host--dial-accepts t)
         (zettel-workspace-test-host--live nil)
         (zettel-workspace-test-host--link-up t)
         (zettel-workspace-test-host--ending nil)
         (zettel-workspace-test-host--promotions 0)
         (zettel-workspace-link-down-planned nil)
         (zettel-workspace-host--reattach-tokens 0)
         (zettel-workspace-link-handover-functions nil)
         (zettel-workspace-test-host--register-answer
          (list :response (list :arm :success
                                :value (list :workspace (zettel-workspace-test-host--ref)))))
         (zettel-workspace-test-host--register-all-answer nil)
         (zettel-workspace-test-host--select-answer
          (list :response (list :arm :success :value (list :roster-revision 0))))
         (zettel-workspace-test-host--interaction-answer
          (list :response (list :arm :success :value nil)))
         (zettel-workspace-test-host--interaction-standing nil)
         (zettel-workspace-test-host--unloading-answer
          (list :response (list :arm :success :value nil)))
         (zettel-workspace-test-host--page-state-answer
          (list :response (list :arm :success :value nil)))
         (zettel-workspace-test-host--adopt-answer
          (list :response (list :arm :success :value nil)))
         (zettel-workspace-test-host--evaluation-answer
          (list :response (list :arm :success :value nil))))
     (cl-letf (((symbol-function 'zettel-workspace-link-up-p)
                (lambda () zettel-workspace-test-host--link-up))
               ((symbol-function 'zettel-workspace-rpc-register-workspace)
                (lambda (conn request &rest keys)
                  (push (list "RegisterWorkspace" conn request) zettel-workspace-test-host--calls)
                  (zettel-workspace-test-host--answer zettel-workspace-test-host--register-answer
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure))))
               ((symbol-function 'zettel-workspace-rpc-register-workspaces)
                (lambda (conn request &rest keys)
                  (push (list "RegisterWorkspaces" conn request keys) zettel-workspace-test-host--calls)
                  (zettel-workspace-test-host--answer (zettel-workspace-test-host--batch-answer request)
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure))))
               ((symbol-function 'zettel-workspace-rpc-select-workspace)
                (lambda (conn request &rest keys)
                  (push (list "SelectWorkspace" conn request) zettel-workspace-test-host--calls)
                  (zettel-workspace-test-host--answer zettel-workspace-test-host--select-answer
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure))))
               ((symbol-function 'zettel-workspace-rpc-report-user-interaction)
                (lambda (conn request &rest keys)
                  (push (list "ReportUserInteraction" conn request) zettel-workspace-test-host--calls)
                  (zettel-workspace-test-host--answer zettel-workspace-test-host--interaction-answer
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure))))
               ((symbol-function 'zettel-workspace-roster-interaction-standing-p)
                (lambda (_ws) zettel-workspace-test-host--interaction-standing))
               ;; THE PAGE STATE IS RESTATED ON EVERY SUBSCRIBE (page-report.el):
               ;; the daemon answers it, and the restatements are kept apart
               ;; from the calls the host's own verbs make.
               ((symbol-function 'zettel-workspace-rpc-report-page-state)
                (lambda (conn request &rest keys)
                  (push (list "ReportPageState" conn request) zettel-workspace-test-host--page-states)
                  (funcall (plist-get keys :on-response) '(:arm :success :value nil))))
               ((symbol-function 'zettel-workspace-rpc-report-page-unloading)
                (lambda (conn request &rest keys)
                  (push (list "ReportPageUnloading" conn request) zettel-workspace-test-host--calls)
                  (zettel-workspace-test-host--answer zettel-workspace-test-host--unloading-answer
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure))))
               ((symbol-function 'zettel-workspace-rpc-report-page-state)
                (lambda (conn request &rest keys)
                  (push (list "ReportPageState" conn request) zettel-workspace-test-host--calls)
                  (zettel-workspace-test-host--answer zettel-workspace-test-host--page-state-answer
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure))))
               ((symbol-function 'zettel-workspace-rpc-adopt-host-workspace)
                (lambda (conn request &rest keys)
                  (push (list "AdoptHostWorkspace" conn request) zettel-workspace-test-host--calls)
                  (push :adopt zettel-workspace-test-host--walk)
                  (zettel-workspace-test-host--answer zettel-workspace-test-host--adopt-answer
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure))))
               ((symbol-function 'zettel-workspace-rpc-answer-editor-evaluation)
                (lambda (conn request &rest keys)
                  (push (list "AnswerEditorEvaluation" conn request) zettel-workspace-test-host--calls)
                  (zettel-workspace-test-host--answer zettel-workspace-test-host--evaluation-answer
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure))))
               ((symbol-function 'zettel-workspace-rpc-watch-host-workspace)
                (lambda (conn ref on-push on-close &optional on-open)
                  (push :subscribe zettel-workspace-test-host--walk)
                  (let ((record (list :conn conn :ref ref
                                      :on-push on-push :on-close on-close
                                      :on-open on-open)))
                    (push record zettel-workspace-test-host--streams)
                    record)))
               ((symbol-function 'zettel-workspace-connect-stream-cancel)
                (lambda (stream)
                  (push stream zettel-workspace-test-host--cancelled)
                  (push :cancel zettel-workspace-test-host--walk)))
               ((symbol-function 'run-at-time)
                (lambda (delay _repeat fn &rest args)
                  (push (cons delay (cons fn args)) zettel-workspace-test-host--timers)))
               ((symbol-function 'zettel-workspace-link-successor)
                (lambda () zettel-workspace-test-host--successor))
               ((symbol-function 'zettel-workspace-link-successor-pending-p)
                (lambda () zettel-workspace-test-host--successor-pending))
               ;; ONE SHARED ADDRESS: the primary link reaches the daemon a
               ;; handover adopts onto, which these tests stand up as
               ;; `zettel-workspace-test-host--successor'.
               ((symbol-function 'zettel-workspace-link-primary)
                (lambda () (or zettel-workspace-test-host--successor zettel-workspace-test-host--live)))
               ((symbol-function 'zettel-workspace-link-live)
                (lambda () zettel-workspace-test-host--live))
               ((symbol-function 'zettel-workspace-link-promotions)
                (lambda () zettel-workspace-test-host--promotions))
               ((symbol-function 'zettel-workspace-link-ending-p)
                (lambda (conn) (and conn (eq conn zettel-workspace-test-host--ending))))
               ((symbol-function 'zettel-workspace-link-dial-successor)
                (lambda (address)
                  (push address zettel-workspace-test-host--dialled)
                  (when zettel-workspace-test-host--dial-accepts
                    (setq zettel-workspace-test-host--successor
                          (zettel-workspace-connect-open address)))
                  zettel-workspace-test-host--successor))
               ((symbol-function 'zettel-workspace--ws-put) (lambda (&rest _) nil))
               ((symbol-function 'zettel-workspace--ws-current-name)
                (lambda () zettel-workspace-test-host--current-ws))
               ((symbol-function 'zettel-workspace--notification-activate)
                (lambda (ws) (push (cons :activate ws) zettel-workspace-test-host--effects)))
               ((symbol-function 'zettel-workspace-input-focus-for-reply)
                (lambda (ws) (push (cons :focus-for-reply ws) zettel-workspace-test-host--effects)))
               ((symbol-function 'zettel-workspace-input-text-highlighted)
                (lambda (ws) (push (cons :text-highlighted ws) zettel-workspace-test-host--effects)))
               ((symbol-function 'zettel-workspace-input-compose-entry)
                (lambda (ws label) (push (list :compose-entry ws label) zettel-workspace-test-host--effects)))
               ((symbol-function 'zettel-workspace-input-response-question)
                (lambda (ws change) (push (list :response-question ws change) zettel-workspace-test-host--effects)))
               ((symbol-function 'zettel-workspace-roster-apply-current)
                (lambda () (cl-incf zettel-workspace-test-host--reapplied)))
               ((symbol-function 'zettel-workspace-frontend-reload-webapp)
                (lambda (ws build) (push (list :reload-webapp ws build) zettel-workspace-test-host--effects)))
               ((symbol-function 'zettel-workspace-frontend-reload-webview)
                (lambda (ws)
                  ;; The conn is captured AS THE RELOAD SEES IT: frontend.el
                  ;; derives the page URL from it, so the order is the fact
                  ;; under test, not an incidental detail.
                  (push (cons :reload-conn (zettel-workspace-host-conn ws))
                        zettel-workspace-test-host--effects)
                  (push (cons :reload ws) zettel-workspace-test-host--effects)
                  (push :reload zettel-workspace-test-host--walk)))
               ((symbol-function 'zettel-workspace-popup-open)
                (lambda (path &optional line)
                  (push (list :popup path line) zettel-workspace-test-host--effects)))
               ((symbol-function 'zettel-workspace--emit-log)
                (lambda (_ws fmt &rest args)
                  (push (cons :log (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-host--logs)))
               ((symbol-function 'zettel-workspace--emit-info)
                (lambda (_ws fmt &rest args)
                  (push (cons :info (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-host--logs)))
               ((symbol-function 'zettel-workspace--emit-warn)
                (lambda (_ws fmt &rest args)
                  (push (cons :warn (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-host--logs)))
               ((symbol-function 'zettel-workspace--emit-error)
                (lambda (_ws fmt &rest args)
                  (push (cons :error (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-host--logs))))
       ,@body)))

(defun zettel-workspace-test-host--subscribe (ws &optional conn ref)
  "Subscribe WS on CONN with REF and return the stubbed stream record."
  (zettel-workspace-host-subscribe (or conn (zettel-workspace-connect-open "127.0.0.1:9001"))
                             ws (or ref (zettel-workspace-test-host--ref))))

(defun zettel-workspace-test-host--push (ws push)
  "Deliver PUSH to WS's stubbed host stream."
  (funcall (plist-get (zettel-workspace-host-stream ws) :on-push) push))

;;;; ---- Register ----

(ert-deftest zettel-workspace-test-host-register-sends-the-dir ()
  "The host hands the daemon a PATH; the daemon mints the identity."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-host-register conn "/tmp/zettel-workspace-test/ws-1" #'ignore)
      ;; Assert
      (should (equal (nth 2 (car zettel-workspace-test-host--calls))
                     '(:dir "/tmp/zettel-workspace-test/ws-1"))))))

(ert-deftest zettel-workspace-test-host-register-hands-the-minted-ref-to-the-continuation ()
  "The success arm's `workspace' IS the identity everything later echoes."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001"))
          received)
      ;; Act
      (zettel-workspace-host-register conn "/tmp/ws" (lambda (ref) (setq received ref)))
      ;; Assert
      (should (equal received (zettel-workspace-test-host--ref))))))

(ert-deftest zettel-workspace-test-host-register-error-arm-answers-nil ()
  "A daemon-authored refusal is an ERROR and answers no ref."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001"))
          (received :unset))
      (setq zettel-workspace-test-host--register-answer
            (list :response (list :arm :error :value nil)))
      ;; Act
      (zettel-workspace-host-register conn "/tmp/ws" (lambda (ref) (setq received ref)))
      ;; Assert
      (should (null received)))))

(ert-deftest zettel-workspace-test-host-register-error-arm-is-logged-at-error ()
  "A refusal is never swallowed."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (setq zettel-workspace-test-host--register-answer
            (list :response (list :arm :error :value nil)))
      ;; Act
      (zettel-workspace-host-register conn "/tmp/ws" #'ignore)
      ;; Assert
      (should (zettel-workspace-test-host--logged-p :error "elisp.host.register-refused")))))

(ert-deftest zettel-workspace-test-host-register-refusal-goes-to-its-owner ()
  "A caller that owns refusals is handed the decoded error, not a nil ref."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001"))
          (refusal '(:cause (:arm :not-a-worktree :value nil)))
          (done :unset)
          received)
      (setq zettel-workspace-test-host--register-answer
            (list :response (list :arm :error :value refusal)))
      ;; Act
      (zettel-workspace-host-register conn "/tmp/ws" (lambda (ref) (setq done ref)) nil
                                (lambda (value) (setq received value)))
      ;; Assert
      (should (equal received refusal))
      (should (eq done :unset)))))

(ert-deftest zettel-workspace-test-host-register-owned-refusal-is-an-answer-at-info ()
  "A refusal its caller reports is an answer: INFO, never ERROR."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (setq zettel-workspace-test-host--register-answer
            (list :response (list :arm :error :value nil)))
      ;; Act
      (zettel-workspace-host-register conn "/tmp/ws" #'ignore nil #'ignore)
      ;; Assert
      (should (zettel-workspace-test-host--logged-p :info "elisp.host.register-refused"))
      (should-not (zettel-workspace-test-host--logged-p :error "elisp.host.register-refused")))))

(ert-deftest zettel-workspace-test-host-register-transport-failure-answers-nil ()
  "A transport failure and a daemon error arm are different facts, same outcome."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001"))
          (received :unset))
      (setq zettel-workspace-test-host--register-answer
            (list :failure (list :kind :transport :message "no route")))
      ;; Act
      (zettel-workspace-host-register conn "/tmp/ws" (lambda (ref) (setq received ref)))
      ;; Assert
      (should (null received)))))

;;;; ---- Select ----

(ert-deftest zettel-workspace-test-host-select-echoes-the-ref ()
  "SelectWorkspace carries the daemon-minted ref, never a path."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--calls nil)
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should (equal (nth 2 (car zettel-workspace-test-host--calls))
                   (list :workspace (zettel-workspace-test-host--ref))))))

(ert-deftest zettel-workspace-test-host-select-records-the-last-selected-id ()
  "roster.el compares a daemon-originated `current' change against this."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should (equal zettel-workspace-host-last-selected-id "ws-id-1"))))

(ert-deftest zettel-workspace-test-host-select-without-a-ref-sends-nothing ()
  "An unregistered workspace has no identity to select."
  (zettel-workspace-test-host--with-harness
    ;; Arrange / Act
    (zettel-workspace-host-select "ws-unknown")
    ;; Assert
    (should (null zettel-workspace-test-host--calls))))

(ert-deftest zettel-workspace-test-host-a-background-activation-selects-nothing ()
  "A transiently activated BACKGROUND workspace is not a tab switch.
`zettel-workspace--call-in-background-workspace' makes a background workspace's
perspective active for the length of a mount; reporting that as a
SelectWorkspace told the daemon the user had chosen a workspace they
never looked at, and the roster push carrying that stamp took the frame
off the one they were standing in."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--current-ws "ws-1"
          zettel-workspace-test-host--calls nil)
    ;; Act
    (let ((zettel-workspace--eager-open-in-progress t))
      (zettel-workspace-host--on-workspace-activated))
    ;; Assert
    (should (null zettel-workspace-test-host--calls))))

(ert-deftest zettel-workspace-test-host-an-ordinary-activation-still-selects ()
  "A switch Emacs made on its own is still told to the daemon."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--current-ws "ws-1"
          zettel-workspace-test-host--calls nil)
    ;; Act
    (let ((zettel-workspace--eager-open-in-progress nil))
      (zettel-workspace-host--on-workspace-activated))
    ;; Assert
    (should (equal (car (car zettel-workspace-test-host--calls)) "SelectWorkspace"))))

(ert-deftest zettel-workspace-test-host-attaching-inside-a-background-activation-selects-nothing ()
  "The attach's own selection asks the same question and needs the same answer.
`--ws-current-name' answers the perspective active right now, which
during a background mount is the BACKGROUND workspace's."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (let ((zettel-workspace--eager-open-in-progress t))
      (zettel-workspace-test-host--subscribe "ws-1"))
    ;; Assert
    (should (null (seq-find (lambda (call) (equal (car call) "SelectWorkspace"))
                            zettel-workspace-test-host--calls)))))

(ert-deftest zettel-workspace-test-host-attaching-a-ref-selects-the-current-workspace ()
  "A newly registered workspace activates its perspective BEFORE the daemon
mints its ref, so the activation hook skips for want of one.  Attaching
the ref is when that condition stops holding, and the selection the hook
could not make is made then -- without it the daemon never stamps
`current' and no sidebar row is ever drawn as the selected one."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Assert
    (let ((call (assoc "SelectWorkspace" zettel-workspace-test-host--calls)))
      (should call)
      (should (equal (nth 2 call) (list :workspace (zettel-workspace-test-host--ref)))))))

(ert-deftest zettel-workspace-test-host-attaching-a-ref-selects-nothing-in-the-background ()
  "A workspace registered while the user stands somewhere else is NOT the
selection.  Selecting it would move the daemon\='s `current' to a workspace
nobody switched to, and would clear an attention marker the user has not
looked at."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--current-ws "ws-elsewhere")
    ;; Act
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Assert
    (should (null (assoc "SelectWorkspace" zettel-workspace-test-host--calls)))))

;;;; ---- The user's interaction ----

(defun zettel-workspace-test-host--interactions ()
  "The request of every ReportUserInteraction sent, oldest first."
  (mapcar (lambda (call) (nth 2 call))
          (reverse (cl-remove-if-not (lambda (call) (equal (car call) "ReportUserInteraction"))
                                     zettel-workspace-test-host--calls))))

;;;; ---- The ref's one writer ----

(defmacro zettel-workspace-test-host--recording-ws-puts (puts &rest body)
  "Run BODY with every `zettel-workspace--ws-put' pushed onto PUTS as (WS KEY
VALUE)."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace--ws-put)
              (lambda (ws key value) (push (list ws key value) ,puts))))
     ,@body))

(ert-deftest zettel-workspace-test-host-take-ref-writes-the-workspace-plist ()
  "The workspace plist's copy of the ref is written."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((puts nil)
          (ref (zettel-workspace-test-host--ref "id-1" "/tmp/new")))
      (zettel-workspace-host--put "ws-1" :ref (zettel-workspace-test-host--ref "id-1" "/tmp/old"))
      (zettel-workspace-test-host--recording-ws-puts puts
        ;; Act
        (zettel-workspace-host-take-ref "ws-1" ref))
      ;; Assert
      (should (member (list "ws-1" :ref ref) puts)))))

(ert-deftest zettel-workspace-test-host-take-ref-writes-the-host-entry ()
  "A workspace with a host entry answers the new ref from
`zettel-workspace-host-ref'."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((ref (zettel-workspace-test-host--ref "id-1" "/tmp/new")))
      (zettel-workspace-host--put "ws-1" :ref (zettel-workspace-test-host--ref "id-1" "/tmp/old"))
      ;; Act
      (zettel-workspace-host-take-ref "ws-1" ref)
      ;; Assert
      (should (equal (zettel-workspace-host-ref "ws-1") ref)))))

(ert-deftest zettel-workspace-test-host-take-ref-without-an-entry-writes-the-plist ()
  "A workspace with no host entry still gets the ref on its plist."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((puts nil)
          (ref (zettel-workspace-test-host--ref "id-1" "/tmp/new")))
      (zettel-workspace-test-host--recording-ws-puts puts
        ;; Act
        (zettel-workspace-host-take-ref "ws-1" ref))
      ;; Assert
      (should (member (list "ws-1" :ref ref) puts)))))

(ert-deftest zettel-workspace-test-host-take-ref-without-an-entry-creates-none ()
  "No host entry is conjured: `zettel-workspace-host-ref' stays nil."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((ref (zettel-workspace-test-host--ref "id-1" "/tmp/new")))
      ;; Act
      (zettel-workspace-host-take-ref "ws-1" ref)
      ;; Assert
      (should (null (zettel-workspace-host-ref "ws-1")))
      (should (null (zettel-workspace-host--entry "ws-1"))))))

(ert-deftest zettel-workspace-test-host-take-ref-records-a-changed-dir-at-info ()
  "An entry whose ref moves to another directory is recorded with both directories."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-host--put "ws-1" :ref (zettel-workspace-test-host--ref "id-1" "/tmp/old"))
    ;; Act
    (zettel-workspace-host-take-ref "ws-1" (zettel-workspace-test-host--ref "id-1" "/tmp/new"))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :info "elisp.host.ref-taken ws=ws-1 id=\"id-1\" dir=\"/tmp/new\" was-dir=\"/tmp/old\""))))

(ert-deftest zettel-workspace-test-host-take-ref-records-nothing-for-the-same-ref ()
  "Re-taking the ref an entry already holds records nothing."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-host--put "ws-1" :ref (zettel-workspace-test-host--ref "id-1" "/tmp/same"))
    ;; Act
    (zettel-workspace-host-take-ref "ws-1" (zettel-workspace-test-host--ref "id-1" "/tmp/same"))
    ;; Assert
    (should-not (zettel-workspace-test-host--logged-p :info "elisp.host.ref-taken"))))

;; Two writers of the ref once diverged: a rename's move reached the
;; workspace plist and not the host entry, and an adopt echoed the stale
;; ref (2026-11-25).  A future third writer fails here.
(ert-deftest zettel-workspace-test-host-interaction-echoes-the-ref-and-the-kind ()
  "ReportUserInteraction carries the daemon-minted ref and the kind it was handed."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--calls nil)
    ;; Act
    (zettel-workspace-host-report-interaction "ws-1" :composer-typed)
    ;; Assert
    (should (equal (zettel-workspace-test-host--interactions)
                   (list (list :workspace (zettel-workspace-test-host--ref) :interaction :composer-typed))))))

(ert-deftest zettel-workspace-test-host-draft-left-is-sent-though-the-roster-states-the-interaction ()
  "A departure with a draft is sent whatever the roster already says of
interactions."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--calls nil
          zettel-workspace-test-host--interaction-standing t)
    ;; Act
    (zettel-workspace-host-report-draft-left "ws-1")
    ;; Assert
    (should (equal (zettel-workspace-test-host--interactions)
                   (list (list :workspace (zettel-workspace-test-host--ref) :interaction :left-with-draft))))))

(ert-deftest zettel-workspace-test-host-draft-left-is-sent-while-another-report-is-in-flight ()
  "A typed report in flight does not swallow the departure that follows it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--calls nil
          zettel-workspace-test-host--interaction-answer '(:held))
    (zettel-workspace-host-report-interaction "ws-1" :composer-typed)
    ;; Act
    (zettel-workspace-host-report-draft-left "ws-1")
    ;; Assert
    (should (equal (mapcar (lambda (request) (plist-get request :interaction))
                           (zettel-workspace-test-host--interactions))
                   '(:composer-typed :left-with-draft)))))

(ert-deftest zettel-workspace-test-host-draft-left-leaves-the-in-flight-mark-alone ()
  "The departure sets no in-flight mark, so typing reports again right after it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--interaction-answer '(:held))
    ;; Act
    (zettel-workspace-host-report-draft-left "ws-1")
    ;; Assert
    (should-not (plist-get (zettel-workspace-host--entry "ws-1") :interaction-in-flight))))

(ert-deftest zettel-workspace-test-host-draft-left-refusal-is-logged-at-error ()
  "A refused departure report is surfaced at ERROR."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--interaction-answer
          (list :response (list :arm :error :value nil)))
    ;; Act
    (zettel-workspace-host-report-draft-left "ws-1")
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.interaction-refused"))))

(ert-deftest zettel-workspace-test-host-departure-with-a-draft-reports-it ()
  "Leaving the current workspace with text in its composer reports the draft."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--calls nil
          zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (cl-letf (((symbol-function 'zettel-workspace--input-has-draft-p) (lambda (_ws) t)))
      (zettel-workspace-host--report-draft-on-departure))
    ;; Assert
    (should (equal (mapcar (lambda (request) (plist-get request :interaction))
                           (zettel-workspace-test-host--interactions))
                   '(:left-with-draft)))))

(ert-deftest zettel-workspace-test-host-departure-without-a-draft-reports-nothing ()
  "Leaving a workspace whose composer holds no text tells the daemon nothing."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--calls nil
          zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (cl-letf (((symbol-function 'zettel-workspace--input-has-draft-p) (lambda (_ws) nil)))
      (zettel-workspace-host--report-draft-on-departure))
    ;; Assert
    (should-not (zettel-workspace-test-host--interactions))))

(ert-deftest zettel-workspace-test-host-departure-during-an-eager-open-reports-nothing ()
  "A transient background activation is no departure, whatever the composer holds."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--calls nil
          zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (let ((zettel-workspace--eager-open-in-progress t))
      (cl-letf (((symbol-function 'zettel-workspace--input-has-draft-p) (lambda (_ws) t)))
        (zettel-workspace-host--report-draft-on-departure)))
    ;; Assert
    (should-not (zettel-workspace-test-host--interactions))))

(ert-deftest zettel-workspace-test-host-departure-from-no-workspace-reports-nothing ()
  "A perspective that is no Zettel workspace has no draft to leave."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--calls nil
          zettel-workspace-test-host--current-ws nil)
    ;; Act
    (cl-letf (((symbol-function 'zettel-workspace--input-has-draft-p) (lambda (_ws) t)))
      (zettel-workspace-host--report-draft-on-departure))
    ;; Assert
    (should-not (zettel-workspace-test-host--interactions))))

(ert-deftest zettel-workspace-test-host-interaction-the-roster-already-states-is-not-sent ()
  "A viewed workspace that is already the newest tells the daemon nothing new."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--calls nil
          zettel-workspace-test-host--interaction-standing t)
    ;; Act
    (zettel-workspace-host-report-interaction "ws-1" :composer-typed)
    ;; Assert
    (should-not (zettel-workspace-test-host--interactions))))

(ert-deftest zettel-workspace-test-host-interaction-in-flight-drops-the-next ()
  "One report is in flight per workspace: another meanwhile is the same news."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--calls nil
          zettel-workspace-test-host--interaction-answer '(:held))
    (zettel-workspace-host-report-interaction "ws-1" :composer-typed)
    ;; Act
    (zettel-workspace-host-report-interaction "ws-1" :feed-navigated)
    ;; Assert
    (should (= (length (zettel-workspace-test-host--interactions)) 1))))

(ert-deftest zettel-workspace-test-host-interaction-answer-frees-the-next-report ()
  "Once the report in flight is answered, the next interaction is sent."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--calls nil
          zettel-workspace-test-host--interaction-answer '(:held))
    (zettel-workspace-host-report-interaction "ws-1" :composer-typed)
    (zettel-workspace-test-host--answer-held (list :arm :success :value nil))
    ;; Act
    (zettel-workspace-host-report-interaction "ws-1" :feed-navigated)
    ;; Assert
    (should (= (length (zettel-workspace-test-host--interactions)) 2))))

(ert-deftest zettel-workspace-test-host-interaction-refusal-is-logged-and-frees-the-next-report ()
  "A refused report is surfaced at ERROR, and the next report is sent, not held
forever."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--calls nil
          zettel-workspace-test-host--interaction-answer
          (list :response (list :arm :error :value nil)))
    (zettel-workspace-host-report-interaction "ws-1" :composer-typed)
    ;; Act
    (zettel-workspace-host-report-interaction "ws-1" :composer-typed)
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.interaction-refused"))
    (should (= (length (zettel-workspace-test-host--interactions)) 2))))

(ert-deftest zettel-workspace-test-host-interaction-transport-failure-is-logged-at-error ()
  "A report that never lands is recorded; there is no local state to undo."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--interaction-answer
          (list :failure (list :kind :transport :message "no route")))
    ;; Act
    (zettel-workspace-host-report-interaction "ws-1" :composer-typed)
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.interaction-failed"))
    (should-not (plist-get (zettel-workspace-host--entry "ws-1") :interaction-in-flight))))

(ert-deftest zettel-workspace-test-host-interaction-without-a-ref-sends-nothing ()
  "An unregistered workspace has no row to view, and holds nothing back."
  (zettel-workspace-test-host--with-harness
    ;; Act
    (zettel-workspace-host-report-interaction "ws-unknown" :composer-typed)
    ;; Assert
    (should (null zettel-workspace-test-host--calls))
    (should (null (plist-get (zettel-workspace-host--entry "ws-unknown") :interaction-in-flight)))))

(ert-deftest zettel-workspace-test-host-interaction-with-the-walks-landing-ends-the-walk ()
  "The user acting on the workspace a recency walk stands on stops the walk there."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace--recency-walk-landing "ws-1"
          zettel-workspace--recency-walk-origin "ws-2")
    ;; Act
    (zettel-workspace-host-report-interaction "ws-1" :composer-typed)
    ;; Assert
    (should-not zettel-workspace--recency-walk-landing)
    (should-not zettel-workspace--recency-walk-origin)))

;;;; ---- The workspace-subject verbs' one sender ----

(ert-deftest zettel-workspace-test-host-subject-verb-skip-records-its-reason ()
  "A workspace with no ref is not sent, records why, and runs ON-NOT-SENT."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let (not-sent)
      ;; Act
      (let ((sent (zettel-workspace-host--send-subject-verb
                   "ws-unknown" "some-verb" #'zettel-workspace-rpc-report-page-unloading
                   #'ignore (lambda () (setq not-sent t)))))
        ;; Assert
        (should (equal (list sent not-sent) '(nil t)))
        (should (null zettel-workspace-test-host--calls))))))

(ert-deftest zettel-workspace-test-host-subject-verb-success-runs-on-success-alone ()
  "A success answer runs ON-SUCCESS and never ON-NOT-SENT."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (let (ran)
      ;; Act
      (zettel-workspace-host--send-subject-verb
       "ws-1" "some-verb" #'zettel-workspace-rpc-report-page-unloading
       (lambda () (push 'success ran)) (lambda () (push 'not-sent ran)))
      ;; Assert
      (should (equal ran '(success))))))

(ert-deftest zettel-workspace-test-host-every-subject-verb-shares-the-one-sender ()
  "ReportUserInteraction and ReportPageUnloading both send through the one sender.
A hand-rolled copy of either would not be recorded here."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let (ops)
      (cl-letf (((symbol-function 'zettel-workspace-host--send-subject-verb)
                 (lambda (_ws op &rest _) (push op ops) t)))
        ;; Act
        (zettel-workspace-host-report-interaction "ws-1" :composer-typed)
        (zettel-workspace-host-report-page-unloading "ws-1" #'ignore #'ignore))
      ;; Assert
      (should (equal (reverse ops) '("interaction" "page-unloading"))))))

;;;; ---- Report page unloading ----

(defun zettel-workspace-test-host--report-unloading (ws)
  "Report WS\='s page unloading; answer which callback ran: `reported' or `kept'."
  (let (outcome)
    (zettel-workspace-host-report-page-unloading
     ws (lambda () (setq outcome 'reported)) (lambda () (setq outcome 'kept)))
    outcome))

(ert-deftest zettel-workspace-test-host-page-unloading-echoes-the-ref ()
  "ReportPageUnloading carries the daemon-minted ref, and success lets the unload
run."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--calls nil)
    ;; Act
    (let ((outcome (zettel-workspace-test-host--report-unloading "ws-1")))
      ;; Assert
      (should (eq outcome 'reported))
      (should (equal (car zettel-workspace-test-host--calls)
                     (list "ReportPageUnloading"
                           (nth 1 (car zettel-workspace-test-host--calls))
                           (list :workspace (zettel-workspace-test-host--ref))))))))

(ert-deftest zettel-workspace-test-host-page-unloading-without-a-ref-keeps-the-page ()
  "An unregistered workspace is not reported, and its page stays loaded."
  (zettel-workspace-test-host--with-harness
    ;; Arrange / Act
    (let ((outcome (zettel-workspace-test-host--report-unloading "ws-unknown")))
      ;; Assert
      (should (eq outcome 'kept))
      (should (null zettel-workspace-test-host--calls)))))

(ert-deftest zettel-workspace-test-host-page-unloading-refusal-keeps-the-page ()
  "A refused report is surfaced, never swallowed, and keeps the page loaded."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--unloading-answer
          (list :response (list :arm :error :value nil)))
    ;; Act
    (let ((outcome (zettel-workspace-test-host--report-unloading "ws-1")))
      ;; Assert
      (should (eq outcome 'kept))
      (should (zettel-workspace-test-host--logged-p :error "elisp.host.page-unloading-refused")))))

(ert-deftest zettel-workspace-test-host-page-unloading-transport-failure-keeps-the-page ()
  "A report that never lands is recorded at ERROR and keeps the page loaded."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--unloading-answer
          (list :failure (list :kind :transport :message "no route")))
    ;; Act
    (let ((outcome (zettel-workspace-test-host--report-unloading "ws-1")))
      ;; Assert
      (should (eq outcome 'kept))
      (should (zettel-workspace-test-host--logged-p :error "elisp.host.page-unloading-failed")))))

(ert-deftest zettel-workspace-test-host-page-unloading-unknown-arm-keeps-the-page ()
  "An arm the verb does not know is an ERROR and keeps the page loaded."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--unloading-answer
          (list :response (list :arm :mystery :value nil)))
    ;; Act
    (let ((outcome (zettel-workspace-test-host--report-unloading "ws-1")))
      ;; Assert
      (should (eq outcome 'kept))
      (should (zettel-workspace-test-host--logged-p :error "elisp.host.page-unloading-unknown-arm")))))

(defun zettel-workspace-test-host--standing-down-answer ()
  "The daemon's answer to a select while it is standing down."
  (list :response (list :arm :error
                        :value (list :cause (list :arm :standing-down :value nil)))))

(ert-deftest zettel-workspace-test-host-select-standing-down-is-logged-at-info ()
  "A leaving daemon's answer is an expected one, recorded at INFO."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--select-answer (zettel-workspace-test-host--standing-down-answer))
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.select-standing-down id=\"ws-id-1\""))))

(ert-deftest zettel-workspace-test-host-select-standing-down-reports-no-refusal ()
  "No ERROR is recorded for a select a leaving daemon answered."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--select-answer (zettel-workspace-test-host--standing-down-answer))
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should-not (cl-find-if (lambda (entry) (eq (car entry) :error))
                            zettel-workspace-test-host--logs))))

(ert-deftest zettel-workspace-test-host-select-standing-down-records-the-selection ()
  "The leaving daemon stamped the selection, so Emacs records it as its own."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--select-answer (zettel-workspace-test-host--standing-down-answer))
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should (equal zettel-workspace-host-last-selected-id "ws-id-1"))))

(ert-deftest zettel-workspace-test-host-select-standing-down-settles-as-standing-down ()
  "The caller holding state on the selection hears the leaving daemon's answer."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--select-answer (zettel-workspace-test-host--standing-down-answer))
    (let ((outcome nil))
      ;; Act
      (zettel-workspace-host-select "ws-1" (lambda (o) (setq outcome o)))
      ;; Assert
      (should (eq outcome :standing-down)))))

(ert-deftest zettel-workspace-test-host-select-refusal-is-logged-at-error ()
  "A refused selection is surfaced, never swallowed."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--select-answer
          (list :response (list :arm :error :value nil)))
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.select-refused"))))

(ert-deftest zettel-workspace-test-host-select-refusal-does-not-record-the-id ()
  "A refusal is the daemon saying it stamped nothing as `current'."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--select-answer
          (list :response (list :arm :error
                                :value (list :cause (list :arm :unknown-workspace
                                                          :value nil)))))
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should (null zettel-workspace-host-last-selected-id))))

(ert-deftest zettel-workspace-test-host-select-transport-failure-records-the-selection-to-reassert ()
  "Nobody answering leaves the user's choice standing, even with the link
still up as the failure lands: the next link-up re-asserts it, so the
order of the failure and the link-down edge decides nothing (2026-10-07)."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--select-answer
          (list :failure (list :kind :transport :message "no route")))
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should (equal zettel-workspace-host-last-selected-id "ws-id-1"))))

(ert-deftest zettel-workspace-test-host-select-transport-failure-with-the-link-up-is-logged-at-error ()
  "With the link up, a select nobody answered is the error it is."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--select-answer
          (list :failure (list :kind :transport :message "no route")))
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.select-failed id=\"ws-id-1\""))))

(defun zettel-workspace-test-host--select-failing-as-the-daemon-goes ()
  "Arrange a select whose daemon goes away under it: the link is down as
the transport failure lands."
  (zettel-workspace-test-host--subscribe "ws-1")
  (setq zettel-workspace-test-host--link-up nil)
  (setq zettel-workspace-test-host--select-answer
        (list :failure (list :kind :http :code "unavailable" :status 503
                             :message "the daemon is shutting down"))))

(ert-deftest zettel-workspace-test-host-select-failing-as-the-daemon-goes-records-the-selection ()
  "The user's choice is carried to the next daemon, as a standing-down
answer's is: the link-up re-asserts it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--select-failing-as-the-daemon-goes)
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should (equal zettel-workspace-host-last-selected-id "ws-id-1"))))

(ert-deftest zettel-workspace-test-host-select-failing-as-the-daemon-goes-settles-as-standing-down ()
  "Its caller hears the same outcome a leaving daemon's answer gives."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--select-failing-as-the-daemon-goes)
    (let ((outcome nil))
      ;; Act
      (zettel-workspace-host-select "ws-1" (lambda (o) (setq outcome o)))
      ;; Assert
      (should (eq outcome :standing-down)))))

(ert-deftest zettel-workspace-test-host-select-failing-as-the-daemon-goes-is-logged-at-info ()
  "An expected loss, recorded at INFO with the failure's detail, and no ERROR."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--select-failing-as-the-daemon-goes)
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.select-daemon-gone id=\"ws-id-1\""))
    (should-not (cl-find-if (lambda (entry) (eq (car entry) :error))
                            zettel-workspace-test-host--logs))))

(defun zettel-workspace-test-host--drop-every-connection ()
  "Leave every subscribed workspace with no connection, as a link-down does."
  (maphash (lambda (ws _) (zettel-workspace-host--put ws :conn nil)) zettel-workspace-host--by-name))

(ert-deftest zettel-workspace-test-host-select-with-no-connection-records-the-selection ()
  "A select with no daemon to send it to is still the user's: the next
link-up re-asserts it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--drop-every-connection)
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should (equal zettel-workspace-host-last-selected-id "ws-id-1"))))

(ert-deftest zettel-workspace-test-host-select-with-no-connection-sends-nothing ()
  "No SelectWorkspace goes out with no connection to carry it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--drop-every-connection)
    (setq zettel-workspace-test-host--calls nil)
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should (null (zettel-workspace-test-host--selected-ids)))))

(ert-deftest zettel-workspace-test-host-select-with-no-connection-settles-as-standing-down ()
  "Its caller is settled as a leaving daemon's answer settles it, so a
re-assertion waiting on it lets go."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--drop-every-connection)
    (let ((outcome nil))
      ;; Act
      (zettel-workspace-host-select "ws-1" (lambda (o) (setq outcome o)))
      ;; Assert
      (should (eq outcome :standing-down)))))

(ert-deftest zettel-workspace-test-host-select-with-no-connection-is-logged-at-info ()
  "An expected deferral, recorded at INFO with the id, and no WARN."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--drop-every-connection)
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :info "elisp.host.select-deferred id=\"ws-id-1\" reason=no-connection reassert=next-link-up"))
    (should-not (cl-find-if (lambda (entry) (eq (car entry) :warn))
                            zettel-workspace-test-host--logs))))

(ert-deftest zettel-workspace-test-host-a-queued-selection-outlives-the-link-going-down ()
  "The user's newest choice is the one re-asserted: a selection queued
behind one a leaving daemon answers is recorded once the queue drains onto
a dead link, not lost to the older one (2026-10-14)."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-host-select "ws-1")
    (zettel-workspace-host-select "ws-2")
    (zettel-workspace-test-host--drop-every-connection)
    ;; Act
    (zettel-workspace-test-host--answer-held (plist-get (zettel-workspace-test-host--standing-down-answer) :response))
    ;; Assert
    (should (equal zettel-workspace-host-last-selected-id "ws-id-2"))))

;;;; ---- Select: one at a time, the last press wins ----

(defconst zettel-workspace-test-host--success '(:arm :success :value (:roster-revision 0))
  "A SelectWorkspace success answer.")

(defun zettel-workspace-test-host--subscribe-three ()
  "Subscribe ws-1, ws-2 and ws-3, each with its own ref id."
  (dolist (n '(1 2 3))
    (zettel-workspace-test-host--subscribe
     (format "ws-%d" n) nil
     (zettel-workspace-test-host--ref (format "ws-id-%d" n) (format "/tmp/ws-%d" n))))
  (setq zettel-workspace-test-host--calls nil
        zettel-workspace-test-host--select-answer '(:held)))

(ert-deftest zettel-workspace-test-host-rapid-requests-send-only-the-first-at-once ()
  "Three presses before any answer put ONE SelectWorkspace on the wire."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    ;; Act
    (zettel-workspace-host-request-switch "ws-1" 'cycle)
    (zettel-workspace-host-request-switch "ws-2" 'cycle)
    (zettel-workspace-host-request-switch "ws-3" 'cycle)
    ;; Assert
    (should (equal (zettel-workspace-test-host--selected-ids) '("ws-id-1")))))

(ert-deftest zettel-workspace-test-host-rapid-requests-end-on-the-last-press ()
  "Rapid presses reach the daemon in order and the LAST press is the last
selection sent; a press already passed over is never sent at all."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-host-request-switch "ws-1" 'cycle)
    (zettel-workspace-host-request-switch "ws-2" 'cycle)
    (zettel-workspace-host-request-switch "ws-3" 'cycle)
    ;; Act
    (zettel-workspace-test-host--answer-held zettel-workspace-test-host--success)
    (zettel-workspace-test-host--answer-held zettel-workspace-test-host--success)
    ;; Assert
    (should (equal (zettel-workspace-test-host--selected-ids) '("ws-id-1" "ws-id-3")))))

(ert-deftest zettel-workspace-test-host-a-replaced-queued-selection-settles-superseded ()
  "The caller of a selection replaced before it was sent is told so."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((outcome nil))
      (zettel-workspace-test-host--subscribe-three)
      (zettel-workspace-host-select "ws-1")
      (zettel-workspace-host-select "ws-2" (lambda (o) (setq outcome o)))
      ;; Act
      (zettel-workspace-host-select "ws-3")
      ;; Assert
      (should (eq outcome :superseded)))))

(ert-deftest zettel-workspace-test-host-pending-selection-is-the-newest-queued ()
  "With one in flight and one queued, the queued one is the newest request."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    ;; Act
    (zettel-workspace-host-select "ws-1")
    (zettel-workspace-host-select "ws-2")
    ;; Assert
    (should (equal (zettel-workspace-host-pending-selection) "ws-2"))))

(ert-deftest zettel-workspace-test-host-streamed-workspaces-are-those-whose-stream-stands ()
  "Only the workspaces whose host stream stands are streamed."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-host--put "alpha" :stream 'stream-alpha)
    (zettel-workspace-host--put "beta" :ref '(:id "id-beta"))
    (zettel-workspace-host--put "gamma" :stream nil)
    ;; Act / Assert
    (should (equal (zettel-workspace-host-streamed-workspaces) '("alpha")))))

(ert-deftest zettel-workspace-test-host-no-workspace-is-streamed-with-none-held ()
  "With no workspace held, none is streamed."
  (zettel-workspace-test-host--with-harness
    ;; Act / Assert
    (should-not (zettel-workspace-host-streamed-workspaces))))

(ert-deftest zettel-workspace-test-host-a-selection-is-tagged-with-the-standing-roster-stream ()
  "Every request records the roster stream it was made on."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (setq zettel-workspace-roster--stream 'stream-1)
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should (eq zettel-workspace-host--pending-stream 'stream-1))))

(ert-deftest zettel-workspace-test-host-a-queued-selection-is-tagged-with-its-own-stream ()
  "A request queued on a later stream than the one in flight names the later
stream, since the queued one is the pending selection."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (setq zettel-workspace-roster--stream 'stream-1)
    (zettel-workspace-host-select "ws-1")
    (setq zettel-workspace-roster--stream 'stream-2)
    ;; Act
    (zettel-workspace-host-select "ws-2")
    ;; Assert
    (should (eq zettel-workspace-host--pending-stream 'stream-2))))

(ert-deftest zettel-workspace-test-host-a-pending-selection-on-its-own-stream-is-answered ()
  "The pending selection is the standing stream's when it was made on it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (setq zettel-workspace-roster--stream 'stream-1)
    (zettel-workspace-host-select "ws-1")
    ;; Act
    (let ((ref (zettel-workspace-host-pending-selection-ref-on 'stream-1)))
      ;; Assert
      (should (equal ref (zettel-workspace-host-ref "ws-1"))))))

(ert-deftest zettel-workspace-test-host-a-pending-selection-outlives-no-stream ()
  "A selection made on a stream since replaced is not that stream's."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (setq zettel-workspace-roster--stream 'stream-1)
    (zettel-workspace-host-select "ws-1")
    ;; Act
    (let ((ref (zettel-workspace-host-pending-selection-ref-on 'stream-2)))
      ;; Assert
      (should (null ref)))))

(ert-deftest zettel-workspace-test-host-no-stream-holds-a-pending-selection ()
  "With no roster stream standing, nothing pending defers anything."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-host-select "ws-1")
    ;; Act
    (let ((ref (zettel-workspace-host-pending-selection-ref-on nil)))
      ;; Assert
      (should (null ref)))))

(ert-deftest zettel-workspace-test-host-pending-selection-is-the-one-in-flight ()
  "With nothing queued, the selection in flight is the pending one."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should (equal (zettel-workspace-host-pending-selection) "ws-1"))))

(ert-deftest zettel-workspace-test-host-pending-selection-clears-once-the-answered-roster-is-held ()
  "Once every selection is answered AND the roster carrying it is held,
nothing is pending; between the two the answered one still is."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-host-select "ws-1")
    (zettel-workspace-test-host--answer-held zettel-workspace-test-host--success)
    (should (equal (zettel-workspace-host-pending-selection) "ws-1"))
    ;; Act
    (zettel-workspace-host-release-confirmed 0)
    ;; Assert
    (should (null (zettel-workspace-host-pending-selection)))))

(ert-deftest zettel-workspace-test-host-the-last-answer-re-applies-the-roster ()
  "When nothing is left pending the roster's `current' is judged again,
so a push deferred behind the request is obeyed: the last push wins."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-host-select "ws-1")
    ;; Act
    (zettel-workspace-test-host--answer-held zettel-workspace-test-host--success)
    ;; Assert
    (should (= zettel-workspace-test-host--reapplied 1))))

(ert-deftest zettel-workspace-test-host-an-answer-with-a-queued-selection-does-not-re-apply ()
  "While a queued selection is still to be sent, nothing is re-applied yet."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-host-select "ws-1")
    (zettel-workspace-host-select "ws-2")
    ;; Act
    (zettel-workspace-test-host--answer-held zettel-workspace-test-host--success)
    ;; Assert
    (should (= zettel-workspace-test-host--reapplied 0))))

(ert-deftest zettel-workspace-test-host-a-refused-selection-re-applies-the-roster ()
  "A refusal stamped nothing, so the frame must follow whatever the roster
says now rather than wait for a push that will never come."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-host-select "ws-1")
    ;; Act
    (zettel-workspace-test-host--answer-held '(:arm :error :value nil))
    ;; Assert
    (should (= zettel-workspace-test-host--reapplied 1))))

(ert-deftest zettel-workspace-test-host-a-failed-selection-releases-the-slot ()
  "A transport failure answers the call too, so the next one is sent."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (setq zettel-workspace-test-host--select-answer
          (list :failure (list :kind :transport :message "no route")))
    (zettel-workspace-host-select "ws-1")
    ;; Act
    (zettel-workspace-host-select "ws-2")
    ;; Assert
    (should (equal (zettel-workspace-test-host--selected-ids) '("ws-id-1" "ws-id-2")))))

(ert-deftest zettel-workspace-test-host-an-unsent-selection-releases-the-slot ()
  "A call that signals before going out leaves no selection in flight."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (cl-letf (((symbol-function 'zettel-workspace-rpc-select-workspace)
               (lambda (&rest _) (error "socket refused"))))
      ;; Act
      (ignore-errors (zettel-workspace-host-select "ws-1")))
    ;; Assert
    (should (null zettel-workspace-host--select-in-flight))))

(ert-deftest zettel-workspace-test-host-an-unsent-selection-signals ()
  "The error of a call that never went out reaches the caller."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (cl-letf (((symbol-function 'zettel-workspace-rpc-select-workspace)
               (lambda (&rest _) (error "socket refused"))))
      ;; Act / Assert
      (should-error (zettel-workspace-host-select "ws-1")))))

;;;; ---- Request a switch ----

(defun zettel-workspace-test-host--selected-keeps ()
  "The `:keep-selection-history' of each SelectWorkspace sent, oldest first."
  (mapcar (lambda (request) (plist-get request :keep-selection-history))
          (zettel-workspace-test-host--select-requests)))

(ert-deftest zettel-workspace-test-host-select-requests-are-oldest-first-and-selects-only ()
  "The shared reader keeps only SelectWorkspace calls, in the order sent."
  ;; Arrange
  (let ((zettel-workspace-test-host--calls
         (list (list "SelectWorkspace" nil '(:workspace (:id "b")))
               (list "ReportUserInteraction" nil '(:workspace (:id "x")))
               (list "SelectWorkspace" nil '(:workspace (:id "a"))))))
    ;; Act / Assert
    (should (equal (zettel-workspace-test-host--select-requests)
                   '((:workspace (:id "a")) (:workspace (:id "b")))))
    (should (equal (zettel-workspace-test-host--selected-ids) '("a" "b")))))

(ert-deftest zettel-workspace-test-host-a-recency-walk-request-keeps-the-selection-history ()
  "A `recency-walk' step asks the daemon to leave the last-selected instant."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    ;; Act
    (zettel-workspace-host-request-switch "ws-2" 'recency-walk)
    ;; Assert
    (should (equal (zettel-workspace-test-host--selected-keeps) '(t)))))

(ert-deftest zettel-workspace-test-host-a-chosen-request-records-the-selection-history ()
  "Every other trigger is a choice, so the daemon stamps the instant."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    ;; Act
    (zettel-workspace-host-request-switch "ws-2" 'cycle)
    ;; Assert
    (should (equal (zettel-workspace-test-host--selected-keeps) '(nil)))))

(ert-deftest zettel-workspace-test-host-a-recency-walk-request-marks-its-landing ()
  "The walk's target is marked before the frame moves, so its activation is no
visit."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (let ((seen :unset))
      (cl-letf (((symbol-function 'zettel-workspace-host--move-on-request)
                 (lambda (_ws _shown) (setq seen zettel-workspace--recency-walk-landing))))
        ;; Act
        (zettel-workspace-host-request-switch "ws-2" 'recency-walk))
      ;; Assert
      (should (equal seen "ws-2"))
      (should (equal zettel-workspace--recency-walk-landing "ws-2")))))

(ert-deftest zettel-workspace-test-host-a-chosen-request-ends-the-walk ()
  "Any other trigger clears the walk's landing mark."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (setq zettel-workspace--recency-walk-landing "ws-1")
    ;; Act
    (zettel-workspace-host-request-switch "ws-2" 'slot)
    ;; Assert
    (should-not zettel-workspace--recency-walk-landing)))

(ert-deftest zettel-workspace-test-host-a-walks-first-step-records-its-origin ()
  "The walk's first step records the workspace shown as the walk's origin."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (setq zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (zettel-workspace-host-request-switch "ws-2" 'recency-walk)
    ;; Assert
    (should (equal zettel-workspace--recency-walk-origin "ws-1"))))

(ert-deftest zettel-workspace-test-host-a-walk-step-keeps-the-origin ()
  "A further walk step moves the landing on and keeps the walk's origin."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (setq zettel-workspace--recency-walk-landing "ws-2"
          zettel-workspace--recency-walk-origin "ws-3")
    ;; Act
    (zettel-workspace-host-request-switch "ws-1" 'recency-walk)
    ;; Assert
    (should (equal zettel-workspace--recency-walk-origin "ws-3"))
    (should (equal zettel-workspace--recency-walk-landing "ws-1"))))

(ert-deftest zettel-workspace-test-host-a-chosen-request-clears-the-walks-origin ()
  "A choice ends the walk, its origin with its landing."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (setq zettel-workspace--recency-walk-landing "ws-1"
          zettel-workspace--recency-walk-origin "ws-3")
    ;; Act
    (zettel-workspace-host-request-switch "ws-2" 'slot)
    ;; Assert
    (should-not zettel-workspace--recency-walk-origin)))

(ert-deftest zettel-workspace-test-host-a-queued-walk-step-keeps-the-history-when-sent ()
  "A walk step queued behind one in flight is sent with its own keep flag."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-host-request-switch "ws-1" 'cycle)
    (zettel-workspace-host-request-switch "ws-3" 'recency-walk)
    ;; Act
    (zettel-workspace-test-host--answer-held zettel-workspace-test-host--success)
    ;; Assert
    (should (equal (zettel-workspace-test-host--selected-ids) '("ws-id-1" "ws-id-3")))
    (should (equal (zettel-workspace-test-host--selected-keeps) '(nil t)))))

(ert-deftest zettel-workspace-test-host-select-records-its-keep-flag ()
  "The send record names whether the select keeps the history."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (setq zettel-workspace-test-host--logs nil)
    ;; Act
    (zettel-workspace-host-select "ws-2" nil t)
    ;; Assert
    (should (cl-some (lambda (line) (string-match-p "elisp.host.select id=.*ws-id-2.* keep-history=t" line))
                     (mapcar (lambda (l) (if (stringp l) l (format "%S" l))) zettel-workspace-test-host--logs)))))


(ert-deftest zettel-workspace-test-host-a-request-sends-select-workspace ()
  "A switch request is a SelectWorkspace for the workspace's ref."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    ;; Act
    (zettel-workspace-host-request-switch "ws-2" 'slot)
    ;; Assert
    (should (equal (zettel-workspace-test-host--selected-ids) '("ws-id-2")))))

(ert-deftest zettel-workspace-test-host-a-request-is-remembered-for-the-follow-record ()
  "The newest request names its workspace, for the follow's latency field."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    ;; Act
    (zettel-workspace-host-request-switch "ws-2" 'slot)
    ;; Assert
    (should (equal (car zettel-workspace-host-last-request) "ws-2"))))

(ert-deftest zettel-workspace-test-host-a-request-is-recorded-at-info ()
  "The user's request is durable, naming its target and its trigger."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (setq zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (zettel-workspace-host-request-switch "ws-2" 'slot)
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :info "elisp.host.switch-requested ws=ws-2 id=ws-id-2 held=t trigger=slot shown=ws-1 pending=none"))))

(ert-deftest zettel-workspace-test-host-a-request-moves-no-frame ()
  "A request never switches the frame itself."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((switched nil))
      (zettel-workspace-test-host--subscribe-three)
      (cl-letf (((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (ws &rest _) (setq switched ws))))
        ;; Act
        (zettel-workspace-host-request-switch "ws-2" 'slot))
      ;; Assert
      (should (null switched)))))

(ert-deftest zettel-workspace-test-host-a-request-without-a-ref-warns ()
  "A switch the user asked for that cannot be sent is reported, not dropped."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (cl-letf (((symbol-function 'message) (lambda (&rest _) nil)))
      ;; Act
      (zettel-workspace-host-request-switch "ws-unknown" 'slot))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :warn "elisp.host.switch-request-unsent ws=ws-unknown trigger=slot reason=no-ref"))))

(ert-deftest zettel-workspace-test-host-a-request-without-a-connection-warns ()
  "No daemon connection is reported, not dropped."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-host--put "ws-2" :conn nil)
    (cl-letf (((symbol-function 'message) (lambda (&rest _) nil)))
      ;; Act
      (zettel-workspace-host-request-switch "ws-2" 'slot))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :warn "elisp.host.switch-request-unsent ws=ws-2 trigger=slot reason=no-connection"))))

(ert-deftest zettel-workspace-test-host-a-request-that-cannot-be-sent-tells-the-user ()
  "The echo area says why the switch went nowhere."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((said nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        ;; Act
        (zettel-workspace-host-request-switch "ws-unknown" 'slot))
      ;; Assert
      (should (string-match-p "Cannot switch to ws-unknown" said)))))

(ert-deftest zettel-workspace-test-host-an-activation-following-the-roster-selects-nothing ()
  "The roster moved the frame, so the daemon already holds the selection;
an echo would race a newer request and take the frame back."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--current-ws "ws-1"
          zettel-workspace-test-host--calls nil)
    ;; Act
    (let ((zettel-workspace-roster-following t))
      (zettel-workspace-host--on-workspace-activated))
    ;; Assert
    (should (null zettel-workspace-test-host--calls))))

(ert-deftest zettel-workspace-test-host-a-teardown-landing-under-the-rosters-selection-selects-nothing ()
  "The roster's walk landed the frame while the daemon selects another
workspace: telling the daemon about the landing would replace the user's
selection with it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--current-ws "ws-1"
          zettel-workspace-test-host--calls nil)
    ;; Act
    (let ((zettel-workspace-roster-landing-under-selection "c8d3"))
      (zettel-workspace-host--on-workspace-activated))
    ;; Assert
    (should (null zettel-workspace-test-host--calls))))

(ert-deftest zettel-workspace-test-host-a-skipped-teardown-landing-is-recorded-at-info ()
  "The skipped selection is said, naming the selection it left standing."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (let ((zettel-workspace-roster-landing-under-selection "c8d3"))
      (zettel-workspace-host--on-workspace-activated))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :info "elisp.host.select-skipped ws=ws-1 reason=teardown-landing selection=c8d3"))))

(ert-deftest zettel-workspace-test-host-a-local-activation-is-recorded-at-info ()
  "A switch Emacs made on its own is told to the daemon, and recorded."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (let ((this-command 'some-command))
      (zettel-workspace-host--on-workspace-activated))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :info "elisp.host.select-local-activation ws=ws-1 command=some-command"))))

;;;; ---- Counting the switches the user makes in Emacs ----

(ert-deftest zettel-workspace-test-host-a-switch-request-is-counted ()
  "A switch the user asked for in Emacs is counted."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-request-switch "ws-1" 'cycle)
    ;; Assert
    (should (= (zettel-workspace-host-editor-switch-count) 1))))

(ert-deftest zettel-workspace-test-host-a-switch-request-is-counted-even-unsent ()
  "A request that could not be sent is still the user's move in Emacs."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (cl-letf (((symbol-function 'message) #'ignore))
      ;; Act
      (zettel-workspace-host-request-switch "ws-unknown" 'slot))
    ;; Assert
    (should (= (zettel-workspace-host-editor-switch-count) 1))))

(ert-deftest zettel-workspace-test-host-a-counted-switch-notes-its-instant-for-the-page ()
  "A counted switch notes its start with the webhost, for the page to measure."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (let ((noted nil))
      (cl-letf (((symbol-function 'zettel-workspace-webhost-note-switch)
                 (lambda (ws) (push ws noted) 1700000000123)))
        ;; Act
        (zettel-workspace-host-request-switch "ws-1" 'picker))
      ;; Assert
      (should (equal noted '("ws-1"))))))

(ert-deftest zettel-workspace-test-host-a-counted-switch-sends-its-instant-with-the-select ()
  "The instant noted for the page rides the switch's SelectWorkspace too."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (cl-letf (((symbol-function 'zettel-workspace-webhost-note-switch)
               (lambda (_ws) 1700000000123)))
      ;; Act
      (zettel-workspace-host-request-switch "ws-1" 'picker))
    ;; Assert
    (should (equal (zettel-workspace-test-host--select-instants)
                   '(1700000000123)))))

(ert-deftest zettel-workspace-test-host-the-startup-selection-sends-no-instant ()
  "The startup's own selection began with no keystroke, so it carries none."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-request-switch "ws-1" 'startup)
    ;; Assert
    (let ((requests (zettel-workspace-test-host--select-requests)))
      (should (= (length requests) 1))
      (should-not (plist-member (car requests) :switch-started-at-ms)))))

;;;; ---- A selection of a workspace this editor does not hold ----

(defconst zettel-workspace-test-host--unheld-ref '(:id "ws-id-folded" :dir "/tmp/folded")
  "The ref of a workspace the roster does not mark visible: no host entry here.")

(defun zettel-workspace-test-host--stand-primary ()
  "Stand the primary link an unheld workspace's selection is sent on; answer it."
  (setq zettel-workspace-test-host--live (zettel-workspace-connect-open "127.0.0.1:9011")))

(ert-deftest zettel-workspace-test-host-held-name-answers-a-subscribed-workspace ()
  "A workspace with a host entry is held, found by its ref id."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    ;; Act / Assert
    (should (equal (zettel-workspace-host--held-name "ws-id-2") "ws-2"))))

(ert-deftest zettel-workspace-test-host-held-name-is-nil-for-an-unheld-workspace ()
  "A workspace with no host entry is not held here."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    ;; Act / Assert
    (should-not (zettel-workspace-host--held-name "ws-id-folded"))))

(ert-deftest zettel-workspace-test-host-an-unheld-selection-is-pending-by-its-ref ()
  "A selection of an unheld workspace is pending: by ref, with no name here."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--stand-primary)
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    ;; Act
    (zettel-workspace-host-select-ref zettel-workspace-test-host--unheld-ref)
    ;; Assert
    (should (equal (zettel-workspace-host-pending-selection-ref) zettel-workspace-test-host--unheld-ref))
    (should-not (zettel-workspace-host-pending-selection))))

(ert-deftest zettel-workspace-test-host-an-unheld-selection-is-sent-on-the-primary-link ()
  "A workspace with no host entry is selected on the primary link."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--stand-primary)
    ;; Act
    (zettel-workspace-host-select-ref zettel-workspace-test-host--unheld-ref)
    ;; Assert
    (let ((call (cl-find "SelectWorkspace" zettel-workspace-test-host--calls :key #'car :test #'equal)))
      (should (eq (nth 1 call) zettel-workspace-test-host--live))
      (should (equal (plist-get (nth 2 call) :workspace) zettel-workspace-test-host--unheld-ref)))))

(ert-deftest zettel-workspace-test-host-a-rollback-selects-the-shown-workspace-conditionally ()
  "A rollback selects the shown workspace, keeps the history, and names the unshown
one."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    ;; Act
    (zettel-workspace-host-roll-back-selection "ws-1" (zettel-workspace-host-ref "ws-2") '(:arm :no-perspective))
    ;; Assert
    (let ((request (nth 2 (cl-find "SelectWorkspace" zettel-workspace-test-host--calls :key #'car :test #'equal))))
      (should (equal (plist-get (plist-get request :workspace) :id) "ws-id-1"))
      (should (plist-get request :keep-selection-history))
      (should (equal (plist-get request :rollback)
                     (list :unshown (zettel-workspace-host-ref "ws-2") :cause '(:arm :no-perspective)))))))

(ert-deftest zettel-workspace-test-host-a-rollback-waits-behind-the-select-in-flight ()
  "A rollback is one more select in the one queue, sent after the one in flight."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-host-select "ws-2")
    ;; Act
    (zettel-workspace-host-roll-back-selection "ws-1" (zettel-workspace-host-ref "ws-2") '(:arm :no-perspective))
    ;; Assert
    (should (equal (zettel-workspace-test-host--selected-ids) '("ws-id-2")))
    (should (plist-get (nth 5 zettel-workspace-host--select-queued) :unshown))))

(ert-deftest zettel-workspace-test-host-an-unheld-selection-queues-behind-a-held-one ()
  "One queue orders every selection, held or not: an unheld one waits its turn."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--stand-primary)
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-host-select "ws-1")
    ;; Act
    (zettel-workspace-host-select-ref zettel-workspace-test-host--unheld-ref)
    ;; Assert
    (should (equal (zettel-workspace-test-host--selected-ids) '("ws-id-1")))
    (should (equal (car zettel-workspace-host--select-queued) zettel-workspace-test-host--unheld-ref))))

(ert-deftest zettel-workspace-test-host-request-switch-by-ref-of-a-held-workspace-moves-by-name ()
  "A held workspace's ref takes the held path: one record, `held=t'."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (setq zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (zettel-workspace-host-request-switch (zettel-workspace-host-ref "ws-2") 'picker)
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :info "elisp.host.switch-requested ws=ws-2 id=ws-id-2 held=t trigger=picker"))))

(ert-deftest zettel-workspace-test-host-request-switch-by-ref-of-an-unheld-workspace-selects-it ()
  "An unheld workspace is selected by its ref, and the frame is not moved here."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--stand-primary)
    ;; Arrange
    (setq zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (zettel-workspace-host-request-switch zettel-workspace-test-host--unheld-ref 'notification)
    ;; Assert
    (should (equal (zettel-workspace-test-host--selected-ids) '("ws-id-folded")))
    (should-not zettel-workspace-host-last-request)))

(ert-deftest zettel-workspace-test-host-request-switch-by-name-of-an-unheld-workspace-selects-its-ref ()
  "A switch by name to a workspace a fold hides selects it by the roster's ref."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--stand-primary)
    ;; Arrange
    (setq zettel-workspace-test-host--current-ws "ws-1")
    (cl-letf (((symbol-function 'zettel-workspace-roster-open-entry-named)
               (lambda (name) (and (equal name "folded")
                                   (list :name "folded" :ref zettel-workspace-test-host--unheld-ref)))))
      ;; Act
      (zettel-workspace-host-request-switch "folded" 'picker))
    ;; Assert
    (should (equal (zettel-workspace-test-host--selected-ids) '("ws-id-folded")))))

(ert-deftest zettel-workspace-test-host-a-walk-step-to-an-unheld-workspace-keeps-the-walk ()
  "A recency-walk step to an unheld workspace keeps the history and records where
it lands."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--stand-primary)
    ;; Arrange
    (setq zettel-workspace-test-host--current-ws "ws-1")
    (let ((zettel-workspace--recency-walk-origin nil)
          (zettel-workspace--recency-walk-landing nil))
      (cl-letf (((symbol-function 'zettel-workspace-roster-open-entry-named)
                 (lambda (name) (and (equal name "folded")
                                     (list :name "folded" :ref zettel-workspace-test-host--unheld-ref)))))
        ;; Act
        (zettel-workspace-host-request-switch "folded" 'recency-walk))
      ;; Assert
      (should (equal (list zettel-workspace--recency-walk-origin zettel-workspace--recency-walk-landing)
                     '("ws-1" "folded")))
      (should (plist-get (car (zettel-workspace-test-host--select-requests)) :keep-selection-history)))))

(ert-deftest zettel-workspace-test-host-a-switch-by-name-the-roster-does-not-list-is-unsent ()
  "A name neither held nor listed open is refused loudly, as before."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--stand-primary)
    ;; Arrange
    (cl-letf (((symbol-function 'zettel-workspace-roster-open-entry-named) (lambda (_name) nil)))
      ;; Act
      (should-not (zettel-workspace-host-request-switch "nowhere" 'picker)))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :warn "elisp.host.switch-request-unsent ws=nowhere trigger=picker reason=no-ref"))
    (should-not (zettel-workspace-test-host--selected-ids))))

(ert-deftest zettel-workspace-test-host-an-unheld-selection-the-daemon-refuses-is-reported ()
  "A refused selection of an unheld workspace is told: at ERROR and in the echo
area."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--stand-primary)
    ;; Arrange
    (setq zettel-workspace-test-host--select-answer
          (list :response (list :arm :error :value (list :cause (list :arm :unknown-workspace :value nil)))))
    (let ((echoed nil))
      (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) echoed))))
        ;; Act
        (zettel-workspace-host-select-ref zettel-workspace-test-host--unheld-ref)
        ;; Assert
        (should (zettel-workspace-test-host--logged-p
                 :error "elisp.host.select-unheld-refused id=\"ws-id-folded\" arm=:unknown-workspace"))
        (should (seq-some (lambda (line) (string-search "did not happen" line)) echoed))))))

(ert-deftest zettel-workspace-test-host-an-unheld-selection-a-handover-refuses-is-info ()
  "A handover refusing an unheld selection is the daemon leaving, recorded at INFO."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--stand-primary)
    ;; Arrange
    (setq zettel-workspace-test-host--select-answer
          (list :response (list :arm :error
                                :value (list :cause (list :arm :transferring-away
                                                          :value (list :address "127.0.0.1:9100"))))))
    (cl-letf (((symbol-function 'message) #'ignore))
      ;; Act
      (zettel-workspace-host-select-ref zettel-workspace-test-host--unheld-ref)
      ;; Assert
      (should (zettel-workspace-test-host--logged-p
               :info "elisp.host.select-unheld-handover id=\"ws-id-folded\" arm=:transferring-away"))
      (should-not (zettel-workspace-test-host--logged-p :error "select-unheld")))))

(ert-deftest zettel-workspace-test-host-selected-dir-of-an-unheld-pending-selection-is-its-refs ()
  "A pending selection of an unheld workspace names its own dir."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-host--select-in-flight zettel-workspace-test-host--unheld-ref)
    ;; Act / Assert
    (should (equal (zettel-workspace-host--selected-dir) "/tmp/folded"))))

(ert-deftest zettel-workspace-test-host-a-queued-select-keeps-its-instant ()
  "A select waiting behind the one in flight is sent with its own instant."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (setq zettel-workspace-host--select-in-flight (zettel-workspace-host-ref "ws-1"))
    (zettel-workspace-host-select "ws-2" nil nil 1700000000456)
    ;; Act
    (zettel-workspace-host--select-settled (zettel-workspace-host-ref "ws-1") #'ignore)
    ;; Assert
    (should (equal (zettel-workspace-test-host--select-instants)
                   '(1700000000456)))))

(ert-deftest zettel-workspace-test-host-an-activation-sends-its-instant-with-the-select ()
  "A switch Emacs made on the user's behalf carries its noted instant."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--current-ws "ws-1"
          zettel-workspace-test-host--calls nil)
    (cl-letf (((symbol-function 'zettel-workspace-webhost-note-switch)
               (lambda (_ws) 1700000000789)))
      ;; Act
      (let ((zettel-workspace--eager-open-in-progress nil))
        (zettel-workspace-host--on-workspace-activated)))
    ;; Assert
    (should (equal (zettel-workspace-test-host--select-instants)
                   '(1700000000789)))))

(ert-deftest zettel-workspace-test-host-the-startup-selection-notes-no-switch ()
  "The startup's own selection is no switch the user made, so nothing is noted."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (let ((noted nil))
      (cl-letf (((symbol-function 'zettel-workspace-webhost-note-switch)
                 (lambda (ws) (push ws noted) 1700000000123)))
        ;; Act
        (zettel-workspace-host-request-switch "ws-1" 'startup))
      ;; Assert
      (should-not noted))))

(ert-deftest zettel-workspace-test-host-the-startup-selection-is-not-counted ()
  "The startup selecting its first tab is Emacs's own, not the user's."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-request-switch "ws-1" 'startup)
    ;; Assert
    (should (= (zettel-workspace-host-editor-switch-count) 0))))

(ert-deftest zettel-workspace-test-host-a-counted-switch-is-recorded-at-info ()
  "Every counted switch is in the log with its origin and the new count."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-request-switch "ws-1" 'picker)
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :info "elisp.host.editor-switch ws=ws-1 origin=picker count=1"))))

(ert-deftest zettel-workspace-test-host-a-local-activation-is-counted ()
  "A perspective activation an Emacs command made is the user's switch."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (zettel-workspace-host--on-workspace-activated)
    ;; Assert
    (should (= (zettel-workspace-host-editor-switch-count) 1))))

(ert-deftest zettel-workspace-test-host-an-activation-onto-a-plain-perspective-is-counted ()
  "Switching to a perspective that is no workspace still moves the user."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--current-ws "main")
    ;; Act
    (zettel-workspace-host--on-workspace-activated)
    ;; Assert
    (should (= (zettel-workspace-host-editor-switch-count) 1))))

(ert-deftest zettel-workspace-test-host-an-activation-following-the-roster-is-not-counted ()
  "A follow of the roster is a sidebar's or an agent's switch, never Emacs's."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (let ((zettel-workspace-roster-following t))
      (zettel-workspace-host--on-workspace-activated))
    ;; Assert
    (should (= (zettel-workspace-host-editor-switch-count) 0))))

(ert-deftest zettel-workspace-test-host-a-background-activation-is-not-counted ()
  "A transient background activation moves the user nowhere."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (let ((zettel-workspace--eager-open-in-progress t))
      (zettel-workspace-host--on-workspace-activated))
    ;; Assert
    (should (= (zettel-workspace-host-editor-switch-count) 0))))

(ert-deftest zettel-workspace-test-host-an-automatic-activation-is-not-counted ()
  "A move Emacs made on its own account is not the user's switch."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (let ((zettel-workspace-host-automatic-switch t))
      (zettel-workspace-host--on-workspace-activated))
    ;; Assert
    (should (= (zettel-workspace-host-editor-switch-count) 0))))

(ert-deftest zettel-workspace-test-host-an-automatic-activation-still-selects ()
  "Not counting an automatic move does not keep it from the daemon."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--current-ws "ws-1"
          zettel-workspace-test-host--calls nil)
    ;; Act
    (let ((zettel-workspace-host-automatic-switch t))
      (zettel-workspace-host--on-workspace-activated))
    ;; Assert
    (should (equal (car (car zettel-workspace-test-host--calls)) "SelectWorkspace"))))

(ert-deftest zettel-workspace-test-host-an-uncounted-automatic-activation-is-recorded ()
  "An activation left uncounted says why."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (let ((zettel-workspace-host-automatic-switch t))
      (zettel-workspace-host--on-workspace-activated))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :log "elisp.host.editor-switch-uncounted ws=ws-1 reason=automatic"))))

(ert-deftest zettel-workspace-test-host-select-transferring-away-goes-to-the-handover ()
  "The refusal is where a lagging client learns the workspace moved."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--select-answer
          (list :response
                (list :arm :error
                      :value (list :cause (list :arm :transferring-away
                                                :value (list :address "127.0.0.1:9100"))))))
    (let ((seen nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-handle-refusal)
                 (lambda (_ws arm) (setq seen arm))))
        ;; Act
        (zettel-workspace-host-select "ws-1")
        ;; Assert
        (should (eq (plist-get seen :arm) :transferring-away))))))

(ert-deftest zettel-workspace-test-host-select-transferring-away-is-not-an-error ()
  "A handover is news about where the workspace went, not a failed verb."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--select-answer
          (list :response
                (list :arm :error
                      :value (list :cause (list :arm :transferring-away
                                                :value (list :address "127.0.0.1:9100"))))))
    (cl-letf (((symbol-function 'zettel-workspace-host-handle-refusal) #'ignore))
      ;; Act
      (zettel-workspace-host-select "ws-1")
      ;; Assert
      (should-not (zettel-workspace-test-host--logged-p :error "elisp.host.select-refused")))))

(ert-deftest zettel-workspace-test-host-select-non-handover-refusal-stays-an-error ()
  "Every arm that is not a handover is still a refusal of the verb."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--select-answer
          (list :response
                (list :arm :error
                      :value (list :cause (list :arm :workspace-ref-mismatch
                                                :value (list :registry-dir "/x"))))))
    ;; Act
    (zettel-workspace-host-select "ws-1")
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.select-refused"))))

;;;; ---- Subscribe ----

(ert-deftest zettel-workspace-test-host-subscribe-echoes-the-ref-on-the-stream ()
  "One subscription per open workspace, addressed by the minted identity."
  (zettel-workspace-test-host--with-harness
    ;; Arrange / Act
    (let ((stream (zettel-workspace-test-host--subscribe "ws-1")))
      ;; Assert
      (should (equal (plist-get stream :ref) (zettel-workspace-test-host--ref))))))

(ert-deftest zettel-workspace-test-host-subscribe-records-the-owning-connection ()
  "The conn that serves a workspace is what its verbs are sent over."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-host--subscribe "ws-1" conn)
      ;; Assert
      (should (eq (zettel-workspace-host-conn "ws-1") conn)))))

(ert-deftest zettel-workspace-test-host-subscribe-stores-the-ref-on-the-workspace-plist ()
  "The ref is readable from workspace.el's plist too, never rebuilt from a path."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let (put)
      (cl-letf (((symbol-function 'zettel-workspace--ws-put)
                 (lambda (ws key val) (push (list ws key val) put))))
        ;; Act
        (zettel-workspace-test-host--subscribe "ws-1"))
      ;; Assert
      (should (member (list "ws-1" :ref (zettel-workspace-test-host--ref)) put)))))

(ert-deftest zettel-workspace-test-host-unsubscribe-cancels-the-stream ()
  "Cancelling IS the graceful close; no CloseXConnection verb exists."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((stream (zettel-workspace-test-host--subscribe "ws-1")))
      ;; Act
      (zettel-workspace-host-unsubscribe "ws-1")
      ;; Assert
      (should (equal zettel-workspace-test-host--cancelled (list stream))))))

(ert-deftest zettel-workspace-test-host-unsubscribe-is-idempotent ()
  "A workspace with no standing stream is already unsubscribed."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-host-unsubscribe "ws-1")
    ;; Act
    (zettel-workspace-host-unsubscribe "ws-1")
    ;; Assert
    (should (= (length zettel-workspace-test-host--cancelled) 1))))

(ert-deftest zettel-workspace-test-host-producer-close-without-cancel-is-an-error ()
  "A standing stream the producer drops is a transport failure."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((stream (zettel-workspace-test-host--subscribe "ws-1")))
      ;; Act
      (funcall (plist-get stream :on-close) '(:ended))
      ;; Assert
      (should (zettel-workspace-test-host--logged-p :error "elisp.host.stream-lost")))))

;;;; ---- The composer gate ----

(ert-deftest zettel-workspace-test-host-gate-without-a-push-is-unknown ()
  "No host push yet is `:unknown' — and it still sends."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act / Assert
    (should (eq (zettel-workspace-host-composer-gate "ws-1") :unknown))))

(ert-deftest zettel-workspace-test-host-gate-open-arm ()
  "The resolved composer arm IS the gate."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--composer :open)))
    ;; Act / Assert
    (should (eq (zettel-workspace-host-composer-gate "ws-1") :open))))

(ert-deftest zettel-workspace-test-host-gate-merging-arm ()
  "A merge lease owns the session, so the composer is closed."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--composer :merging)))
    ;; Act / Assert
    (should (eq (zettel-workspace-host-composer-gate "ws-1") :merging))))

(ert-deftest zettel-workspace-test-host-gate-draining-arm ()
  "A scheduled shutdown closes the composer."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--composer :draining)))
    ;; Act / Assert
    (should (eq (zettel-workspace-host-composer-gate "ws-1") :draining))))

(ert-deftest zettel-workspace-test-host-gate-restarting-arm ()
  "A graceful RestartWorkspace closes the composer."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--composer :restarting)))
    ;; Act / Assert
    (should (eq (zettel-workspace-host-composer-gate "ws-1") :restarting))))

(ert-deftest zettel-workspace-test-host-gate-retired-merge-parked-arm-is-an-error ()
  "The retired `:merge-parked' arm is outside the vocabulary: a breach.
A merge never parks (merge-landing.md, Landed change 1), so the gate
answers `:unknown' and records the breach rather than opening."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--composer :merge-parked)))
    ;; Act
    (let ((gate (zettel-workspace-host-composer-gate "ws-1")))
      ;; Assert
      (should (eq gate :unknown))
      (should (zettel-workspace-test-host--logged-p
               :error "elisp.host.gate-unknown-composer-arm")))))

(ert-deftest zettel-workspace-test-host-gate-no-session-arm ()
  "A workspace that never had a session is `:no-session' — and still sends."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--none)))
    ;; Act / Assert
    (should (eq (zettel-workspace-host-composer-gate "ws-1") :no-session))))

(ert-deftest zettel-workspace-test-host-gate-terminal-standing ()
  "A terminal standing is blocked by its own nature; the daemon revives."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--terminal t)))
    ;; Act / Assert
    (should (eq (zettel-workspace-host-composer-gate "ws-1") :terminal))))

(ert-deftest zettel-workspace-test-host-gate-unknown-composer-arm-is-an-error ()
  "An arm outside the fixed vocabulary is a contract breach."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--composer :teleported)))
    ;; Act
    (zettel-workspace-host-composer-gate "ws-1")
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :error "elisp.host.gate-unknown-composer-arm"))))

(ert-deftest zettel-workspace-test-host-restart-hold-closes-the-gate-before-any-push ()
  "The requested forced restart closes the gate the daemon still calls open."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--composer :open)))
    ;; Act
    (zettel-workspace-host-take-restart-hold "ws-1")
    ;; Assert
    (should (eq (zettel-workspace-host-composer-gate "ws-1") :restarting))))

(ert-deftest zettel-workspace-test-host-restart-hold-survives-a-stale-open-push ()
  "A push from the DYING generation cannot reopen a gate the restart shut."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--composer :open)))
    (zettel-workspace-host-take-restart-hold "ws-1")
    ;; Act
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--composer :open)))
    ;; Assert
    (should (eq (zettel-workspace-host-composer-gate "ws-1") :restarting))))

(ert-deftest zettel-workspace-test-host-restart-hold-ends-when-the-daemon-says-restarting ()
  "The daemon publishing `restarting' takes the fact back off the hold."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--composer :open)))
    (zettel-workspace-host-take-restart-hold "ws-1")
    ;; Act
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--composer :restarting)))
    ;; Assert
    (should (null (plist-get (zettel-workspace-host--entry "ws-1") :restart-hold)))))

(ert-deftest zettel-workspace-test-host-restart-hold-ends-when-the-generation-rolls ()
  "The relaunched shim reporting a new generation reopens the composer."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--composer :open)))
    (zettel-workspace-host-take-restart-hold "ws-1")
    ;; Act
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host
                  :value (zettel-workspace-test-host--live
                          :generation (list :value "gen-2"))))
    ;; Assert
    (should (eq (zettel-workspace-host-composer-gate "ws-1") :open))))

(ert-deftest zettel-workspace-test-host-restart-hold-ends-when-the-stream-is-lost ()
  "No push can settle the hold once the standing stream drops, so it ends."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((stream (zettel-workspace-test-host--subscribe "ws-1")))
      (zettel-workspace-test-host--push
       "ws-1" (list :arm :host :value (zettel-workspace-test-host--composer :open)))
      (zettel-workspace-host-take-restart-hold "ws-1")
      ;; Act
      (funcall (plist-get stream :on-close) '(:ended))
      ;; Assert
      (should (eq (zettel-workspace-host-composer-gate "ws-1") :open)))))

(ert-deftest zettel-workspace-test-host-parked-session-still-gates-open ()
  "`shim_attached' false has NO treatment: parked is invisible by design."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host
                  :value (zettel-workspace-test-host--live :shim-attached :false)))
    ;; Act / Assert
    (should (eq (zettel-workspace-host-composer-gate "ws-1") :open))))

;;;; ---- Naming, backfill, faults ----

(ert-deftest zettel-workspace-test-host-display-title-prefers-the-title ()
  "Precedence, fixed: title beats slug beats the roster row name."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host
                  :value (plist-put (zettel-workspace-test-host--live)
                                    :naming (list :slug "fix-reconnect"
                                                  :title "Fix the flaky reconnect"))))
    ;; Act / Assert
    (should (equal (zettel-workspace-host-display-title "ws-1") "Fix the flaky reconnect"))))

(ert-deftest zettel-workspace-test-host-display-title-falls-back-to-the-slug ()
  "An undelivered vendor title leaves the daemon-derived slug."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host
                  :value (plist-put (zettel-workspace-test-host--live)
                                    :naming (list :slug "fix-reconnect" :title nil))))
    ;; Act / Assert
    (should (equal (zettel-workspace-host-display-title "ws-1") "fix-reconnect"))))

(ert-deftest zettel-workspace-test-host-display-title-falls-back-to-the-row-name ()
  "Both naming fields unset is the ordinary early state, not a failure."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--live)))
    ;; Act / Assert
    (should (equal (zettel-workspace-host-display-title "ws-1") "ws-1"))))

(ert-deftest zettel-workspace-test-host-backfill-reports-the-arm ()
  "The never-blue signal is read as its arm keyword."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host
                  :value (zettel-workspace-test-host--live
                          :backfill (list :arm :pending :value nil))))
    ;; Act / Assert
    (should (eq (zettel-workspace-host-backfill "ws-1") :pending))))

(ert-deftest zettel-workspace-test-host-backfill-is-nil-without-a-live-session ()
  "Backfill lives on the LIVE arm and nowhere else."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--terminal nil)))
    ;; Act / Assert
    (should (null (zettel-workspace-host-backfill "ws-1")))))

(ert-deftest zettel-workspace-test-host-faults-are-read-off-the-live-arm ()
  "Standing faults are generation-scoped and live with the live session."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((faults (list (list :detail "shim restarted twice" :opened-at-ms 1))))
      (zettel-workspace-test-host--subscribe "ws-1")
      (zettel-workspace-test-host--push
       "ws-1" (list :arm :host
                    :value (zettel-workspace-test-host--live :faults faults)))
      ;; Act / Assert
      (should (equal (zettel-workspace-host-faults "ws-1") faults)))))

(ert-deftest zettel-workspace-test-host-session-id-is-read-off-the-existing-arm ()
  "The logging accessor returns the daemon-minted session echo token."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--live)))
    ;; Act / Assert
    (should (equal (zettel-workspace-host-session-id "ws-1") "session-1"))))

(ert-deftest zettel-workspace-test-host-session-id-is-nil-without-a-session ()
  "A workspace with no session has no Zettel session identifier."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--none)))
    ;; Act / Assert
    (should (null (zettel-workspace-host-session-id "ws-1")))))

(ert-deftest zettel-workspace-test-host-session-id-is-nil-before-the-first-push ()
  "The ordinary pre-push state carries no session identifier."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act / Assert
    (should (null (zettel-workspace-host-session-id "ws-1")))))

(ert-deftest zettel-workspace-test-host-vendor-session-id-is-read-off-the-claude-arm ()
  "The durable id is the vendor conversation's, not the daemon's echo token."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--live)))
    ;; Act / Assert
    (should (equal (zettel-workspace-host-vendor-session-id "ws-1") "vendor-1"))))

(ert-deftest zettel-workspace-test-host-vendor-session-id-is-nil-while-the-oneof-is-unset ()
  "No vendor conversation yet is the ordinary early state, not a failure."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host
                  :value (zettel-workspace-test-host--live :vendor-info nil)))
    ;; Act / Assert
    (should (null (zettel-workspace-host-vendor-session-id "ws-1")))))

(ert-deftest zettel-workspace-test-host-vendor-session-id-is-nil-without-a-live-session ()
  "`vendor_info' lives on the LIVE arm and nowhere else."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--terminal t)))
    ;; Act / Assert
    (should (null (zettel-workspace-host-vendor-session-id "ws-1")))))

(ert-deftest zettel-workspace-test-host-a-push-that-names-the-vendor-conversation-is-recorded-at-info ()
  "The moment Emacs learns the durable id is visible in the logs."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host
                  :value (zettel-workspace-test-host--live :vendor-info nil)))
    (setq zettel-workspace-test-host--logs nil)
    ;; Act
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--live)))
    ;; Assert
    (should (member '(:info . "elisp.host.vendor-session ws=ws-1 from=nil to=\"vendor-1\"")
                    zettel-workspace-test-host--logs))))

(ert-deftest zettel-workspace-test-host-a-push-that-keeps-the-vendor-conversation-records-no-change ()
  "An unchanged vendor id is not a change and writes no record."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--live)))
    (setq zettel-workspace-test-host--logs nil)
    ;; Act
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :host :value (zettel-workspace-test-host--live)))
    ;; Assert
    (should-not (cl-find-if (lambda (entry)
                              (string-prefix-p "elisp.host.vendor-session" (cdr entry)))
                            zettel-workspace-test-host--logs))))

;;;; ---- The composer mentions ----

(ert-deftest zettel-workspace-test-host-mentions-are-nil-before-the-first-push ()
  "A workspace whose host watch pushed no mentions has mentioned nothing."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act / Assert
    (should-not (zettel-workspace-host-mentions "ws-1" 'command))
    (should-not (zettel-workspace-host-mentions "ws-1" 'workspace))))

(ert-deftest zettel-workspace-test-host-mentions-push-is-read-back-by-kind ()
  "The pushed record is answered by kind, newest first, as pushed."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :mentions :value '(:commands ("b" "a") :workspaces ("alpha"))))
    ;; Assert
    (should (equal (zettel-workspace-host-mentions "ws-1" 'command) '("b" "a")))
    (should (equal (zettel-workspace-host-mentions "ws-1" 'workspace) '("alpha")))))

(ert-deftest zettel-workspace-test-host-mentions-push-whole-replaces-the-record ()
  "A later push replaces the record whole."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :mentions :value '(:commands ("a") :workspaces ("alpha"))))
    ;; Act
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :mentions :value '(:commands ("b" "a") :workspaces nil)))
    ;; Assert
    (should (equal (zettel-workspace-host-mentions "ws-1" 'command) '("b" "a")))
    (should-not (zettel-workspace-host-mentions "ws-1" 'workspace))))

(ert-deftest zettel-workspace-test-host-mentions-push-is-logged ()
  "The push is recorded with how many names of each kind it carried."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :mentions :value '(:commands ("b" "a") :workspaces ("alpha"))))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :log "elisp.host.mentions ws=ws-1 commands=2 workspaces=1"))))

(ert-deftest zettel-workspace-test-host-mentions-of-an-unknown-kind-is-an-error ()
  "Asking for a kind no record holds is a defect, refused loudly."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act / Assert
    (should-error (zettel-workspace-host-mentions "ws-1" 'skill))))

;;;; ---- The composer selections ----

(ert-deftest zettel-workspace-test-host-composer-selections-are-nil-before-the-first-push ()
  "Before any host watch pushed the record, nothing was taken."
  (zettel-workspace-test-host--with-harness
    ;; Act / Assert
    (should-not (zettel-workspace-host-composer-selections 'command))
    (should-not (zettel-workspace-host-composer-selections 'workspace))
    (should-not (zettel-workspace-host-composer-selections 'channel))))

(ert-deftest zettel-workspace-test-host-composer-selections-push-is-read-back-by-kind ()
  "The pushed record is answered by kind, newest first, as pushed."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :composer-selections
                  :value '(:commands ("compact" "autocompact") :workspaces ("alpha") :channels ("eng"))))
    ;; Assert
    (should (equal (zettel-workspace-host-composer-selections 'command) '("compact" "autocompact")))
    (should (equal (zettel-workspace-host-composer-selections 'workspace) '("alpha")))
    (should (equal (zettel-workspace-host-composer-selections 'channel) '("eng")))))

(ert-deftest zettel-workspace-test-host-composer-selections-are-one-record-for-every-workspace ()
  "The record is the user's: a push on one workspace's watch orders every composer."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--subscribe "ws-2")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :composer-selections :value '(:commands ("a"))))
    ;; Act
    (zettel-workspace-test-host--push
     "ws-2" (list :arm :composer-selections :value '(:commands ("b" "a"))))
    ;; Assert
    (should (equal (zettel-workspace-host-composer-selections 'command) '("b" "a")))))

(ert-deftest zettel-workspace-test-host-composer-selections-push-is-logged ()
  "The push is recorded with how many names of each kind it carried."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :composer-selections :value '(:commands ("b" "a") :channels ("eng"))))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :log "elisp.host.composer-selections ws=ws-1 commands=2 workspaces=0 channels=1"))))

(ert-deftest zettel-workspace-test-host-composer-selections-of-an-unknown-kind-is-an-error ()
  "Asking for a kind the record does not hold is a defect, refused loudly."
  (zettel-workspace-test-host--with-harness
    ;; Act / Assert
    (should-error (zettel-workspace-host-composer-selections 'skill))))

;;;; ---- The mention targets ----

(defconst zettel-workspace-test-host--targets
  '((:name "beta" :workspace (:id "b" :dir "/w/b") :repository "doom")
    (:name "alpha" :workspace (:id "a" :dir "/w/a") :repository nil))
  "Two decoded mention targets, as the host watch's push carries them.")

(ert-deftest zettel-workspace-test-host-mention-targets-are-nil-before-the-first-push ()
  "A workspace whose host watch pushed no targets completes no name."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act / Assert
    (should-not (zettel-workspace-host-mention-targets "ws-1"))))

(ert-deftest zettel-workspace-test-host-mention-targets-push-is-read-back ()
  "The pushed targets are answered as pushed, in order."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :mention-targets :value zettel-workspace-test-host--targets))
    ;; Assert
    (should (equal (zettel-workspace-host-mention-targets "ws-1") zettel-workspace-test-host--targets))))

(ert-deftest zettel-workspace-test-host-mention-targets-push-whole-replaces-the-set ()
  "A later push replaces the set whole, an empty one included."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :mention-targets :value zettel-workspace-test-host--targets))
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :mention-targets :value nil))
    ;; Assert
    (should-not (zettel-workspace-host-mention-targets "ws-1"))))

(ert-deftest zettel-workspace-test-host-mention-targets-push-runs-the-hook-with-the-workspace ()
  "The push runs `zettel-workspace-host-mention-targets-functions' with its
workspace, once recorded."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (let* ((seen nil)
           (zettel-workspace-host-mention-targets-functions
            (list (lambda (ws) (push (list ws (zettel-workspace-host-mention-targets ws)) seen)))))
      ;; Act
      (zettel-workspace-test-host--push
       "ws-1" (list :arm :mention-targets :value zettel-workspace-test-host--targets))
      ;; Assert
      (should (equal seen (list (list "ws-1" zettel-workspace-test-host--targets)))))))

(ert-deftest zettel-workspace-test-host-mention-targets-push-is-logged ()
  "The push is recorded with how many targets it carried."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :mention-targets :value zettel-workspace-test-host--targets))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :log "elisp.host.mention-targets ws=ws-1 targets=2"))))

(ert-deftest zettel-workspace-test-host-a-push-after-the-workspace-is-forgotten-is-dropped ()
  "A frame that arrives after `zettel-workspace-host-forget' re-creates nothing."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((stream (zettel-workspace-test-host--subscribe "ws-1")))
      (zettel-workspace-host-forget "ws-1")
      ;; Act
      (funcall (plist-get stream :on-push)
               (list :arm :host :value (zettel-workspace-test-host--live)))
      ;; Assert
      (should-not (zettel-workspace-host--entry "ws-1")))))

(ert-deftest zettel-workspace-test-host-a-push-after-the-workspace-is-forgotten-is-recorded ()
  "The dropped frame is said at INFO, naming why."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((stream (zettel-workspace-test-host--subscribe "ws-1")))
      (zettel-workspace-host-forget "ws-1")
      ;; Act
      (funcall (plist-get stream :on-push)
               (list :arm :host :value (zettel-workspace-test-host--live)))
      ;; Assert
      (should (zettel-workspace-test-host--logged-p
               :info "elisp.host.push-dropped ws=ws-1 arm=:host reason=forgotten")))))

(ert-deftest zettel-workspace-test-host-a-push-on-a-replaced-stream-is-dropped ()
  "A frame from a stream that no longer stands for WS does not touch its state."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((old (zettel-workspace-test-host--subscribe "ws-1")))
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Act
      (funcall (plist-get old :on-push)
               (list :arm :host :value (zettel-workspace-test-host--live)))
      ;; Assert
      (should-not (zettel-workspace-host-state "ws-1")))))

(ert-deftest zettel-workspace-test-host-a-second-subscribe-cancels-the-standing-stream ()
  "No workspace ever holds two streams: the standing one is cancelled first."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((old (zettel-workspace-test-host--subscribe "ws-1")))
      ;; Act
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Assert
      (should (memq old zettel-workspace-test-host--cancelled)))))

(ert-deftest zettel-workspace-test-host-state-push-runs-the-update-hook ()
  "Every host push is whole-replace, and consumers hear about it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((seen nil)
          (host (zettel-workspace-test-host--live)))
      (add-hook 'zettel-workspace-host-update-functions
                (lambda (ws state) (setq seen (list ws state))))
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Act
      (zettel-workspace-test-host--push "ws-1" (list :arm :host :value host))
      ;; Assert
      (should (equal seen (list "ws-1" host))))))

(ert-deftest zettel-workspace-test-host-naming-title-renames-the-input-buffer ()
  "Titles NAME THE BUFFERS: the composer's own name carries the title."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((buffer (generate-new-buffer " *test-host-input*")))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--ws-get)
                     (lambda (_ws key) (and (eq key :input-buffer) buffer))))
            (zettel-workspace-test-host--subscribe "ws-1")
            ;; Act
            (zettel-workspace-test-host--push
             "ws-1" (list :arm :host
                          :value (plist-put (zettel-workspace-test-host--live)
                                            :naming (list :slug "slug-1"
                                                          :title "Refactor the codec"))))
            ;; Assert
            (should (string-match-p (regexp-quote "Refactor the codec")
                                    (buffer-name buffer))))
        (kill-buffer buffer)))))

(ert-deftest zettel-workspace-test-host-naming-slug-names-the-input-buffer ()
  "With no vendor title the daemon-derived slug is what the buffer shows."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((buffer (generate-new-buffer " *test-host-input*")))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--ws-get)
                     (lambda (_ws key) (and (eq key :input-buffer) buffer))))
            (zettel-workspace-test-host--subscribe "ws-1")
            ;; Act
            (zettel-workspace-test-host--push
             "ws-1" (list :arm :host
                          :value (plist-put (zettel-workspace-test-host--live)
                                            :naming (list :slug "slug-1" :title nil))))
            ;; Assert
            (should (string-match-p (regexp-quote "slug-1") (buffer-name buffer))))
        (kill-buffer buffer)))))

(ert-deftest zettel-workspace-test-host-renamed-input-buffer-is-still-an-agent-panel ()
  "A titled composer must stay an agent panel to every name predicate."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((buffer (generate-new-buffer " *test-host-input*")))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--ws-get)
                     (lambda (_ws key) (and (eq key :input-buffer) buffer))))
            (zettel-workspace-test-host--subscribe "ws-1")
            ;; Act
            (zettel-workspace-test-host--push
             "ws-1" (list :arm :host
                          :value (plist-put (zettel-workspace-test-host--live)
                                            :naming (list :slug nil
                                                          :title "Refactor the codec"))))
            ;; Assert
            (should (zettel-workspace--agent-panel-buffer-p buffer)))
        (kill-buffer buffer)))))

(ert-deftest zettel-workspace-test-host-renamed-input-buffer-keeps-its-identity-segment ()
  "The workspace is still recoverable from the titled name."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((buffer (generate-new-buffer " *test-host-input*")))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--ws-get)
                     (lambda (_ws key) (and (eq key :input-buffer) buffer))))
            (zettel-workspace-test-host--subscribe "ws-1")
            ;; Act
            (zettel-workspace-test-host--push
             "ws-1" (list :arm :host
                          :value (plist-put (zettel-workspace-test-host--live)
                                            :naming (list :slug nil
                                                          :title "Refactor the codec"))))
            ;; Assert
            (should (equal (zettel-workspace--extract-panel-id (buffer-name buffer)) "ws-1")))
        (kill-buffer buffer)))))

(ert-deftest zettel-workspace-test-host-naming-without-a-title-or-slug-leaves-the-name-bare ()
  "Un-derived naming is the ordinary early state, not a title to write down."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((buffer (generate-new-buffer " *test-host-input*")))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--ws-get)
                     (lambda (_ws key) (and (eq key :input-buffer) buffer))))
            (zettel-workspace-test-host--subscribe "ws-1")
            ;; Act
            (zettel-workspace-test-host--push
             "ws-1" (list :arm :host :value (zettel-workspace-test-host--live)))
            ;; Assert
            (should (equal (buffer-name buffer) "*agent-panel-input-ws-1*")))
        (kill-buffer buffer)))))

;;;; ---- Routing a verb's handover refusal ----

(ert-deftest zettel-workspace-test-host-route-handover-routes-transferring-away ()
  "A `transferring_away' refusal goes to the handover walk."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let (handed)
      (cl-letf (((symbol-function 'zettel-workspace-host-handle-refusal)
                 (lambda (ws arm) (push (list ws arm) handed))))
        ;; Act
        (zettel-workspace-host-route-handover
         "ws-1" '(:arm :transferring-away :value (:address "127.0.0.1:9")) "elisp.x.verb-handover"))
      ;; Assert
      (should (equal handed '(("ws-1" (:arm :transferring-away :value (:address "127.0.0.1:9")))))))))

(ert-deftest zettel-workspace-test-host-route-handover-routes-not-yet-adopted ()
  "A `not_yet_adopted' refusal goes to the handover walk."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let (handed)
      (cl-letf (((symbol-function 'zettel-workspace-host-handle-refusal)
                 (lambda (_ws arm) (push (plist-get arm :arm) handed))))
        ;; Act
        (zettel-workspace-host-route-handover "ws-1" '(:arm :not-yet-adopted :value nil) "elisp.x.v"))
      ;; Assert
      (should (equal handed '(:not-yet-adopted))))))

(ert-deftest zettel-workspace-test-host-route-handover-answers-t-when-routed ()
  "A routed handover answers non-nil, so the caller reports nothing more."
  (zettel-workspace-test-host--with-harness
    (cl-letf (((symbol-function 'zettel-workspace-host-handle-refusal) #'ignore))
      ;; Act / Assert
      (should (zettel-workspace-host-route-handover "ws-1" '(:arm :not-yet-adopted :value nil) "elisp.x.v")))))

(ert-deftest zettel-workspace-test-host-route-handover-leaves-other-arms ()
  "Any other arm is the caller's: nil, and nothing is handed over."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let (handed answer)
      (cl-letf (((symbol-function 'zettel-workspace-host-handle-refusal)
                 (lambda (&rest args) (push args handed))))
        ;; Act
        (setq answer (zettel-workspace-host-route-handover "ws-1" '(:arm :plan-stale :value nil) "elisp.x.v")))
      ;; Assert
      (should (equal (list answer handed) '(nil nil))))))

(ert-deftest zettel-workspace-test-host-route-handover-logs-under-the-slug ()
  "A routed handover is logged at INFO under the caller's slug."
  (zettel-workspace-test-host--with-harness
    (cl-letf (((symbol-function 'zettel-workspace-host-handle-refusal) #'ignore))
      ;; Act
      (zettel-workspace-host-route-handover "ws-1" '(:arm :not-yet-adopted :value nil)
                                      "elisp.input.rollback-plan-handover-refusal"))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :info "elisp.input.rollback-plan-handover-refusal ws=ws-1 arm=:not-yet-adopted"))))

;;;; ---- The feed selection ----

(ert-deftest zettel-workspace-test-host-selection-push-records-the-kind ()
  "A `selection' push records the kind of row the feed has selected."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :selection :value '(:kind :prompt)))
    ;; Assert
    (should (eq (zettel-workspace-host-selection "ws-1") :prompt))))

(ert-deftest zettel-workspace-test-host-selection-push-tells-the-composer ()
  "Every `selection' push reaches the composer, which follows it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (let (told)
      (cl-letf (((symbol-function 'zettel-workspace--input-selection-changed)
                 (lambda (ws) (push ws told))))
        ;; Act
        (zettel-workspace-test-host--push "ws-1" (list :arm :selection :value '(:kind :none))))
      ;; Assert
      (should (equal told '("ws-1"))))))

(ert-deftest zettel-workspace-test-host-selection-push-replaces-the-kind ()
  "A later `selection' push replaces the kind in force."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push "ws-1" (list :arm :selection :value '(:kind :response)))
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :selection :value '(:kind :none)))
    ;; Assert
    (should (eq (zettel-workspace-host-selection "ws-1") :none))))

(ert-deftest zettel-workspace-test-host-selection-is-nil-before-any-push ()
  "Before any `selection' push the kind is nil: nothing is selected."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act / Assert
    (should (null (zettel-workspace-host-selection "ws-1")))))

(ert-deftest zettel-workspace-test-host-selection-push-is-logged ()
  "The selection reaching Emacs leaves an INFO record naming the kind."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :selection :value '(:kind :response)))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.selection ws=ws-1 kind=:response"))))

;;;; ---- The notification click ----

(ert-deftest zettel-workspace-test-host-notification-click-activates-the-workspace-it-names ()
  "A `notification_clicked' push activates the workspace it names, by its ref."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-notification-clicked (zettel-workspace-test-host--ref))
    ;; Assert
    (should (equal (car zettel-workspace-test-host--effects) (cons :activate (zettel-workspace-test-host--ref))))))

(ert-deftest zettel-workspace-test-host-notification-click-is-logged ()
  "The click reaching Emacs leaves an INFO record naming the workspace."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-notification-clicked (zettel-workspace-test-host--ref))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.notification-clicked id=ws-id-1"))))

;;;; ---- The load button ----

(ert-deftest zettel-workspace-test-host-load-page-requested-loads-the-page ()
  "A `load_page_requested' push asks for the page of the workspace its stream
carries."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (let ((asked nil))
      (cl-letf (((symbol-function 'zettel-workspace-page-unload-load-requested)
                 (lambda (ws) (push ws asked))))
        ;; Act
        (zettel-workspace-test-host--push "ws-2" (list :arm :load-page-requested :value nil)))
      ;; Assert
      (should (equal asked '("ws-2"))))))

(ert-deftest zettel-workspace-test-host-load-page-requested-is-logged ()
  "The click reaching Emacs leaves an INFO record naming the workspace."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (cl-letf (((symbol-function 'zettel-workspace-page-unload-load-requested) #'ignore))
      ;; Act
      (zettel-workspace-test-host--push "ws-2" (list :arm :load-page-requested :value nil)))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.load-page-requested ws=ws-2"))))

;;;; ---- The rail's row click ----

(ert-deftest zettel-workspace-test-host-select-requested-sends-select-workspace ()
  "A `select_requested' push requests the switch to the workspace it names."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    ;; Act
    (zettel-workspace-host-select-requested (zettel-workspace-test-host--ref "ws-id-2" "/tmp/ws-2"))
    ;; Assert
    (should (equal (zettel-workspace-test-host--selected-ids) '("ws-id-2")))))

(ert-deftest zettel-workspace-test-host-select-requested-for-an-unheld-workspace-selects-it-by-ref ()
  "A rail click on a workspace this editor does not hold selects it by its ref."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--stand-primary)
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    ;; Act
    (zettel-workspace-host-select-requested (zettel-workspace-test-host--ref "ws-id-folded" "/tmp/folded"))
    ;; Assert
    (should (equal (zettel-workspace-test-host--selected-ids) '("ws-id-folded")))
    (should (zettel-workspace-test-host--logged-p
             :info "elisp.host.switch-requested ws=none id=ws-id-folded held=nil trigger=sidebar"))))

(ert-deftest zettel-workspace-test-host-select-requested-is-a-sidebar-switch-request ()
  "The click takes the key's own path, recorded with the `sidebar' trigger."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (setq zettel-workspace-test-host--current-ws "ws-1")
    ;; Act
    (zettel-workspace-host-select-requested (zettel-workspace-test-host--ref "ws-id-2" "/tmp/ws-2"))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :info "elisp.host.switch-requested ws=ws-2 id=ws-id-2 held=t trigger=sidebar shown=ws-1 pending=none"))))

(ert-deftest zettel-workspace-test-host-select-requested-is-counted ()
  "A sidebar row's click is the user's switch, counted as a key's is."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-select-requested (zettel-workspace-test-host--ref))
    ;; Assert
    (should (= (zettel-workspace-host-editor-switch-count) 1))))

(ert-deftest zettel-workspace-test-host-an-unheld-workspaces-click-is-counted ()
  "A click on a workspace this editor does not hold is counted as the user's switch
too."
  (zettel-workspace-test-host--with-harness
    ;; Act
    (zettel-workspace-host-select-requested (zettel-workspace-test-host--ref "ws-id-folded" "/tmp/folded"))
    ;; Assert
    (should (= (zettel-workspace-host-editor-switch-count) 1))))

(ert-deftest zettel-workspace-test-host-select-requested-is-logged ()
  "The click reaching Emacs leaves an INFO record naming the workspace."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-select-requested (zettel-workspace-test-host--ref))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.select-requested id=ws-id-1"))))

(ert-deftest zettel-workspace-test-host-select-requested-with-narrow-keys-sends-them-on-the-select ()
  "A shift-click's push sends its select carrying the narrowing ask."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    ;; Act
    (zettel-workspace-host-select-requested (zettel-workspace-test-host--ref "ws-id-2" "/tmp/ws-2") t)
    ;; Assert
    (should (equal (mapcar (lambda (request) (plist-get request :narrow-keys))
                           (zettel-workspace-test-host--select-requests))
                   '(t)))))

(ert-deftest zettel-workspace-test-host-select-requested-without-narrow-keys-sends-a-plain-select ()
  "A plain click's select carries no narrowing ask."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    ;; Act
    (zettel-workspace-host-select-requested (zettel-workspace-test-host--ref "ws-id-2" "/tmp/ws-2"))
    ;; Assert
    (should-not (plist-member (car (zettel-workspace-test-host--select-requests)) :narrow-keys))))

(ert-deftest zettel-workspace-test-host-select-requested-with-narrow-keys-for-an-unheld-workspace-sends-them ()
  "A shift-click on a workspace this editor does not hold selects it by ref,
carrying the ask."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--stand-primary)
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    ;; Act
    (zettel-workspace-host-select-requested (zettel-workspace-test-host--ref "ws-id-folded" "/tmp/folded") t)
    ;; Assert
    (should (equal (mapcar (lambda (request) (list (plist-get (plist-get request :workspace) :id)
                                                   (plist-get request :narrow-keys)))
                           (zettel-workspace-test-host--select-requests))
                   '(("ws-id-folded" t))))))

(ert-deftest zettel-workspace-test-host-select-requested-logs-its-narrow-keys ()
  "The shift-click reaching Emacs is recorded with its narrowing ask."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-select-requested (zettel-workspace-test-host--ref) t)
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.select-requested id=ws-id-1 narrow-keys=t"))))

(ert-deftest zettel-workspace-test-host-a-queued-select-keeps-its-narrow-keys ()
  "A shift-click's select waiting behind the one in flight is sent with its ask."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (setq zettel-workspace-host--select-in-flight (zettel-workspace-host-ref "ws-1"))
    (zettel-workspace-host-select "ws-2" nil nil nil t)
    ;; Act
    (zettel-workspace-host--select-settled (zettel-workspace-host-ref "ws-1") #'ignore)
    ;; Assert
    (should (equal (mapcar (lambda (request) (plist-get request :narrow-keys))
                           (zettel-workspace-test-host--select-requests))
                   '(t)))))

;;;; ---- The final-response click ----

(ert-deftest zettel-workspace-test-host-final-response-click-focuses-this-workspaces-composer ()
  "A `final_response_clicked' push focuses the composer of the workspace its stream
carries."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :final-response-clicked :value nil))
    ;; Assert
    (should (equal (car zettel-workspace-test-host--effects) '(:focus-for-reply . "ws-1")))))

(ert-deftest zettel-workspace-test-host-final-response-click-is-logged ()
  "The click reaching Emacs leaves an INFO record naming the workspace."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :final-response-clicked :value nil))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.final-response-clicked ws=ws-1"))))

(ert-deftest zettel-workspace-test-host-final-response-click-leaves-the-draft-in-place ()
  "A final response's click sets nothing aside: only a highlight does."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :final-response-clicked :value nil))
    ;; Assert
    (should-not (assq :text-highlighted zettel-workspace-test-host--effects))))

;;;; ---- The chat highlight ----

(ert-deftest zettel-workspace-test-host-chat-highlight-focuses-this-threads-composer ()
  "A `chat_text_highlighted' push focuses the composer of the thread its stream
carries."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :chat-text-highlighted :value nil))
    ;; Assert
    (should (equal (car zettel-workspace-test-host--effects) '(:focus-for-reply . "ws-1")))))

(ert-deftest zettel-workspace-test-host-chat-highlight-is-logged ()
  "The highlight reaching Emacs leaves an INFO record naming the thread."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :chat-text-highlighted :value nil))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.chat-text-highlighted ws=ws-1"))))

(ert-deftest zettel-workspace-test-host-chat-highlight-sets-the-draft-aside-before-focusing ()
  "A chat highlight sets the composer's draft aside, then focuses the composer."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :chat-text-highlighted :value nil))
    ;; Assert
    (should (equal (seq-take zettel-workspace-test-host--effects 2)
                   '((:focus-for-reply . "ws-1") (:text-highlighted . "ws-1"))))))

;;;; ---- The response highlight ----

(ert-deftest zettel-workspace-test-host-response-highlight-focuses-this-workspaces-composer ()
  "A `response_text_highlighted' push focuses the composer of the workspace its
stream carries."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :response-text-highlighted :value nil))
    ;; Assert
    (should (equal (car zettel-workspace-test-host--effects) '(:focus-for-reply . "ws-1")))))

(ert-deftest zettel-workspace-test-host-response-highlight-is-logged ()
  "The response highlight reaching Emacs leaves an INFO record naming the
workspace."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :response-text-highlighted :value nil))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.response-text-highlighted ws=ws-1"))))

(ert-deftest zettel-workspace-test-host-response-highlight-sets-the-draft-aside-before-focusing ()
  "A response highlight sets the composer's draft aside, then focuses the composer."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :response-text-highlighted :value nil))
    ;; Assert
    (should (equal (seq-take zettel-workspace-test-host--effects 2)
                   '((:focus-for-reply . "ws-1") (:text-highlighted . "ws-1"))))))

(ert-deftest zettel-workspace-test-host-both-reply-picks-share-one-handler ()
  "A final response's click and both highlights go through one handler."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (let (picked)
      (cl-letf (((symbol-function 'zettel-workspace-host--reply-target-picked)
                 (lambda (ws event) (push (cons ws event) picked))))
        ;; Act
        (zettel-workspace-test-host--push "ws-1" (list :arm :final-response-clicked :value nil))
        (zettel-workspace-test-host--push "ws-1" (list :arm :chat-text-highlighted :value nil))
        (zettel-workspace-test-host--push "ws-1" (list :arm :response-text-highlighted :value nil)))
      ;; Assert
      (should (equal (nreverse picked)
                     '(("ws-1" . "final-response-clicked") ("ws-1" . "chat-text-highlighted")
                       ("ws-1" . "response-text-highlighted")))))))

;;;; ---- The branch click ----

(ert-deftest zettel-workspace-test-host-compose-entry-opens-an-entry-in-this-workspaces-composer ()
  "A `compose_entry' push opens an entry in the composer of its stream's workspace."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :compose-entry :value '(:label "3.1")))
    ;; Assert
    (should (equal (car zettel-workspace-test-host--effects) '(:compose-entry "ws-1" "3.1")))))

(ert-deftest zettel-workspace-test-host-compose-entry-is-logged ()
  "The branch click reaching Emacs leaves an INFO record naming the label."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :compose-entry :value '(:label "3.1")))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.compose-entry ws=ws-1 label=3.1"))))

;;;; ---- The question about a response ----

(ert-deftest zettel-workspace-test-host-response-question-reaches-this-workspaces-composer ()
  "A `response_question' push hands its transition to its stream's composer."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :response-question :value '(:arm :withdrawn :value nil)))
    ;; Assert
    (should (equal (car zettel-workspace-test-host--effects) '(:response-question "ws-1" :withdrawn)))))

(ert-deftest zettel-workspace-test-host-response-question-is-logged ()
  "The question's change reaching Emacs leaves an INFO record naming it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :response-question :value '(:arm :asked :value nil)))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.response-question ws=ws-1 change=:asked"))))

;;;; ---- The handover ----

(ert-deftest zettel-workspace-test-host-transferred-adopts-on-the-successor ()
  "The adopt goes to the NEW daemon, echoing the same ref."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-connect-open "127.0.0.1:9100")))
      (setq zettel-workspace-test-host--successor successor)
      (zettel-workspace-test-host--subscribe "ws-1")
      (setq zettel-workspace-test-host--calls nil)
      ;; Act
      (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Assert
      (should (equal (car zettel-workspace-test-host--calls)
                     (list "AdoptHostWorkspace" successor
                           (list :workspace (zettel-workspace-test-host--ref))))))))

(ert-deftest zettel-workspace-test-host-transferred-touches-no-page ()
  "A handover never reloads or drops a page, shown or held: the page moves itself."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100"))
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--effects nil)
    (cl-letf (((symbol-function 'zettel-workspace-webhost-shown-p) (lambda (_ws) t))
              ((symbol-function 'zettel-workspace-webhost-has-page-p) (lambda (_ws) t))
              ((symbol-function 'zettel-workspace-webhost-remove)
               (lambda (ws &optional unloading)
                 (push (list :removed ws unloading) zettel-workspace-test-host--effects))))
      ;; Act
      (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil)))
    ;; Assert
    (should-not (assq :removed zettel-workspace-test-host--effects))
    (should-not (assq :reload zettel-workspace-test-host--effects))))
(ert-deftest zettel-workspace-test-host-transferred-cancels-the-old-stream-after-adopting ()
  "Order is the contract's: adopt, THEN cancel, then re-subscribe."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100"))
    (let ((old (zettel-workspace-test-host--subscribe "ws-1")))
      ;; Act
      (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Assert
      (should (equal zettel-workspace-test-host--cancelled (list old))))))

(ert-deftest zettel-workspace-test-host-transferred-resubscribes-on-the-successor ()
  "The workspace's stream moves to the daemon that now owns it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-connect-open "127.0.0.1:9100")))
      (setq zettel-workspace-test-host--successor successor)
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Act
      (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Assert
      (should (eq (zettel-workspace-host-conn "ws-1") successor)))))

(ert-deftest zettel-workspace-test-host-transferred-on-a-shared-address-adopts-on-the-primary ()
  "On one shared address the adopt goes out on the primary link at once.
The daemon that accepts it forwards it to the successor, so no successor
link is waited on, whichever push came first."
  (zettel-workspace-test-host--with-harness
    ;; Arrange: no successor link stands, and the daemons share one address.
    (let ((primary (zettel-workspace-connect-open "127.0.0.1:9001")))
      (cl-letf (((symbol-function 'zettel-workspace-link-primary) (lambda () primary))
)
        (zettel-workspace-test-host--subscribe "ws-1")
        ;; Act
        (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
        ;; Assert
        (let ((adopt (seq-find (lambda (call) (equal (car call) "AdoptHostWorkspace"))
                               zettel-workspace-test-host--calls)))
          (should adopt)
          (should (eq (nth 1 adopt) primary)))
        (should (zettel-workspace-test-host--logged-p :info "elisp.host.transferred ws=ws-1 adopting=t"))))))

(ert-deftest zettel-workspace-test-host-transferred-prefers-a-standing-successor-over-the-wait ()
  "An accepted successor is adopted onto AT ONCE; the wait is only for the pending
case."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
          zettel-workspace-test-host--successor-pending t)
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.transferred ws=ws-1"))))

(ert-deftest zettel-workspace-test-host-adopt-error-arm-keeps-the-old-stream ()
  "A refused adoption leaves the old daemon serving the workspace."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
          zettel-workspace-test-host--adopt-answer
          (list :response (list :arm :error :value nil)))
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
    ;; Assert
    (should (null zettel-workspace-test-host--cancelled))))

(ert-deftest zettel-workspace-test-host-adopt-error-arm-is-logged-at-error ()
  "A refused adoption is surfaced, never swallowed."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
          zettel-workspace-test-host--adopt-answer
          (list :response (list :arm :error :value nil)))
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.adopt-refused"))))

(ert-deftest zettel-workspace-test-host-adopt-transport-failure-retries-off-a-timer ()
  "THE DEFECT: a lost adopt cost the outgoing daemon its whole adoption window.
The adopt rides a 10s unary timeout while the rendezvous it joins ends
only when every participant has called, so a loaded box expires this call
on a handover that is merely still waiting — and with no retry the
workspace was adopted by nobody, the outgoing daemon sat out its 30s
window, and the promotion Emacs makes on the primary stream's close came
far too late."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
          zettel-workspace-test-host--adopt-answer
          (list :failure (list :kind :timeout :message "no answer")))
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
    ;; Assert
    (should (eq (nth 1 (car zettel-workspace-test-host--timers))
                #'zettel-workspace-host--adopt-call))))

(defmacro zettel-workspace-test-host--with-failing-adopt (detail &rest body)
  "Run BODY after `ws-1''s adopt onto a standing successor failed with DETAIL.
`successor' and `old' are bound to the successor and the daemon WS came from."
  (declare (indent 1))
  `(progn
     (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
           zettel-workspace-test-host--adopt-answer (list :failure ,detail))
     (zettel-workspace-test-host--subscribe "ws-1")
     (let ((successor zettel-workspace-test-host--successor)
           (old (zettel-workspace-host--recorded-conn "ws-1")))
       (ignore successor old)
       (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
       ,@body)))

(defun zettel-workspace-test-host--run-retry ()
  "Run the newest scheduled timer, as its delay elapsing would."
  (let ((retry (pop zettel-workspace-test-host--timers)))
    (apply (nth 1 retry) (nthcdr 2 retry))))

(ert-deftest zettel-workspace-test-host-adopt-retry-reloads-nothing ()
  "A retried adopt re-issues the call alone: the page already stands on the
successor."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-failing-adopt (list :kind :timeout :message "no answer")
      ;; Arrange
      (setq zettel-workspace-test-host--walk nil)
      ;; Act
      (zettel-workspace-test-host--run-retry)
      ;; Assert
      (should (equal zettel-workspace-test-host--walk '(:adopt))))))

(ert-deftest zettel-workspace-test-host-adopt-retry-keeps-the-workspace-on-the-successor ()
  "Between attempts the workspace and its page stay on the successor."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-failing-adopt (list :kind :timeout :message "no answer")
      ;; Assert
      (should (eq (zettel-workspace-host--recorded-conn "ws-1") successor))
      (should-not (zettel-workspace-test-host--logged-p :info "elisp.host.restored")))))

(ert-deftest zettel-workspace-test-host-adopt-retry-stops-on-an-unreached-successor ()
  "A dial no daemon answered ends the retry: nobody listens to adopt onto."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-failing-adopt
        (list :kind :transport :message "Connection refused" :unreached t)
      ;; Assert
      (should (null zettel-workspace-test-host--timers))
      (should (eq (zettel-workspace-host--recorded-conn "ws-1") old))
      (should (zettel-workspace-test-host--logged-p
               :error "elisp.host.adopt-failed ws=ws-1 detail=(:kind :transport :message \"Connection refused\" :unreached t) retrying=nil stopped=unreached")))))

(ert-deftest zettel-workspace-test-host-adopt-retry-stops-on-a-closed-successor ()
  "A successor whose connection is closed ends the retry."
  (zettel-workspace-test-host--with-harness
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
          zettel-workspace-test-host--adopt-answer
          (list :failure (list :kind :timeout :message "no answer")))
    (zettel-workspace-test-host--subscribe "ws-1")
    (cl-letf (((symbol-function 'zettel-workspace-rpc-adopt-host-workspace)
               (lambda (conn _request &rest keys)
                 (setf (zettel-workspace-connect-connection-alive-p conn) nil)
                 (zettel-workspace-test-host--answer zettel-workspace-test-host--adopt-answer
                                               (plist-get keys :on-response)
                                               (plist-get keys :on-failure)))))
      ;; Act
      (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Assert
      (should (null zettel-workspace-test-host--timers))
      (should (zettel-workspace-test-host--logged-p :error "retrying=nil stopped=closed")))))

(ert-deftest zettel-workspace-test-host-adopt-retry-ending-restores-the-conn-and-reloads-no-page ()
  "Across a retried attempt and the stop, the connection goes back and no page
reloads."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-failing-adopt (list :kind :timeout :message "no answer")
      ;; Arrange
      (setq zettel-workspace-test-host--adopt-answer
            (list :failure (list :kind :transport :message "refused" :unreached t)))
      ;; Act
      (zettel-workspace-test-host--run-retry)
      ;; Assert
      (should (= 0 (cl-count :reload zettel-workspace-test-host--walk)))
      (should (eq (zettel-workspace-host--recorded-conn "ws-1") old)))))

(ert-deftest zettel-workspace-test-host-adopt-call-waits-out-the-adoptions-own-bound ()
  "The adopt waits `zettel-workspace-host-adopt-timeout-seconds', not the unary
default."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100"))
    (zettel-workspace-test-host--subscribe "ws-1")
    (let ((timeout :unset))
      (cl-letf (((symbol-function 'zettel-workspace-rpc-adopt-host-workspace)
                 (lambda (&rest args) (setq timeout (plist-get (cddr args) :timeout)))))
        ;; Act
        (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
        ;; Assert
        (should (equal timeout zettel-workspace-host-adopt-timeout-seconds))
        (should (> zettel-workspace-host-adopt-timeout-seconds
                   zettel-workspace-connect-unary-timeout-seconds))))))

(ert-deftest zettel-workspace-test-host-adopt-call-runs-in-the-workspaces-log-context ()
  "The adopt's transport records land in the adopting workspace's own log."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100"))
    (zettel-workspace-test-host--subscribe "ws-1")
    (let ((context :unset))
      (cl-letf (((symbol-function 'zettel-workspace-rpc-adopt-host-workspace)
                 (lambda (&rest _) (setq context zettel-workspace--log-context-workspace))))
        ;; Act
        (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
        ;; Assert
        (should (equal context "ws-1"))))))

(ert-deftest zettel-workspace-test-host-adopt-transport-failure-does-not-retry-a-gone-successor ()
  "A successor that is no longer standing has nothing left to adopt onto.
The promotion clears the successor slot, so a retry armed against it
would adopt onto a connection the link has let go of."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
          zettel-workspace-test-host--adopt-answer
          (list :failure (list :kind :transport :message "no route")))
    (zettel-workspace-test-host--subscribe "ws-1")
    (cl-letf (((symbol-function 'zettel-workspace-rpc-adopt-host-workspace)
               (lambda (_conn _request &rest keys)
                 ;; The successor is let go of BEFORE the answer lands, which
                 ;; is the order a promotion makes.
                 (setq zettel-workspace-test-host--successor nil)
                 (zettel-workspace-test-host--answer zettel-workspace-test-host--adopt-answer
                                               (plist-get keys :on-response)
                                               (plist-get keys :on-failure)))))
      ;; Act
      (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Assert
      (should (null zettel-workspace-test-host--timers)))))

(ert-deftest zettel-workspace-test-host-transfer-withdrawn-mid-adopt-puts-the-workspace-back ()
  "THE DEFECT: an Emacs never told re-adopted on the successor every 10s.
The outgoing daemon took the workspace back, so the connection the walk
moved to the successor goes back to the daemon that serves it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
          zettel-workspace-test-host--adopt-answer (list :held))
    (zettel-workspace-test-host--subscribe "ws-1")
    (let ((kept (zettel-workspace-host--recorded-conn "ws-1")))
      (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Act
      (zettel-workspace-test-host--push "ws-1" (list :arm :transfer-withdrawn :value nil))
      ;; Assert
      (should (eq (zettel-workspace-host--recorded-conn "ws-1") kept)))))

(ert-deftest zettel-workspace-test-host-transfer-withdrawn-mid-adopt-reloads-no-page ()
  "The connection goes back to the daemon that kept the workspace; the page is left
alone."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
          zettel-workspace-test-host--adopt-answer (list :held))
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
    (setq zettel-workspace-test-host--walk nil)
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :transfer-withdrawn :value nil))
    ;; Assert
    (should-not (memq :reload zettel-workspace-test-host--walk))))
(ert-deftest zettel-workspace-test-host-transfer-withdrawn-ends-the-scheduled-adopt-retry ()
  "A retry armed by a failed adopt finds its walk ended and adopts nothing."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
          zettel-workspace-test-host--adopt-answer
          (list :failure (list :kind :timeout :message "no answer")))
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
    (let ((retry (car zettel-workspace-test-host--timers)))
      (zettel-workspace-test-host--push "ws-1" (list :arm :transfer-withdrawn :value nil))
      (setq zettel-workspace-test-host--calls nil)
      ;; Act
      (apply (nth 1 retry) (nthcdr 2 retry))
      ;; Assert
      (should (null (assoc "AdoptHostWorkspace" zettel-workspace-test-host--calls))))))

(ert-deftest zettel-workspace-test-host-transfer-withdrawn-with-no-adopt-is-logged-at-info ()
  "A withdrawal with nothing in flight is ordinary, so it is INFO."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :transfer-withdrawn :value nil))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.transfer-withdrawn ws=ws-1 adopt=none"))))

(defmacro zettel-workspace-test-host--with-adopt-failing-across-promotion (&rest body)
  "Run BODY with every adopt failing after the primary link is promoted.
On one shared address the adopt goes out on the primary link, and the
promotion replaces that link with the redial the next daemon accepted
BEFORE the answer lands, which is the order a promotion makes."
  (declare (indent 0))
  `(let* ((primary (zettel-workspace-connect-open "127.0.0.1:9001"))
          (promoted (zettel-workspace-connect-open "127.0.0.1:9100"))
          (zettel-workspace--workspaces (make-hash-table :test #'equal)))
     (puthash "ws-1" '(:project-dir "/tmp/ws-1") zettel-workspace--workspaces)
     (setq zettel-workspace-test-host--adopt-answer
           (list :failure (list :kind :timeout :message "no answer")))
     (zettel-workspace-test-host--subscribe "ws-1" primary)
     (cl-letf (((symbol-function 'zettel-workspace-link-primary) (lambda () primary))
               ((symbol-function 'zettel-workspace-rpc-adopt-host-workspace)
                (lambda (_conn _request &rest keys)
                  (setq primary promoted)
                  (zettel-workspace-test-host--answer zettel-workspace-test-host--adopt-answer
                                                (plist-get keys :on-response)
                                                (plist-get keys :on-failure)))))
       ,@body)))
(ert-deftest zettel-workspace-test-host-adopt-failure-after-promotion-registers-on-the-promoted-daemon ()
  "An adopt in flight across the promotion registers the workspace on the promoted
daemon."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-adopt-failing-across-promotion
      ;; Act
      (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Assert
      (should (equal (zettel-workspace-connect-connection-address
                      (nth 1 (assoc "RegisterWorkspace" zettel-workspace-test-host--calls)))
                     "127.0.0.1:9100")))))

(ert-deftest zettel-workspace-test-host-adopt-failure-after-promotion-leaves-no-old-connection ()
  "A workspace whose adopt failed across the promotion is not left on the old
daemon."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-adopt-failing-across-promotion
      ;; Act
      (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Assert
      (should (equal (zettel-workspace-connect-connection-address (zettel-workspace-host-conn "ws-1"))
                     "127.0.0.1:9100")))))

(ert-deftest zettel-workspace-test-host-adopt-failure-after-promotion-is-logged-at-error ()
  "The failed adopt is still surfaced at ERROR when the workspace registers
instead."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-adopt-failing-across-promotion
      ;; Act
      (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
      ;; Assert
      (should (zettel-workspace-test-host--logged-p :error "elisp.host.adopt-failed ws=ws-1")))))

(ert-deftest zettel-workspace-test-host-adopt-transport-failure-keeps-the-old-stream ()
  "A successor that cannot be reached is not a reason to strand a workspace."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
          zettel-workspace-test-host--adopt-answer
          (list :failure (list :kind :transport :message "no route")))
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
    ;; Assert
    (should (null zettel-workspace-test-host--cancelled))))

;;;; ---- The two relayed acts ----

(ert-deftest zettel-workspace-test-host-reload-webapp-reloads-that-workspace ()
  "A reload push reloads against the SAME daemon, handing on the build it names."
  (dolist (build '("Web2" nil))
    (zettel-workspace-test-host--with-harness
      ;; Arrange
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Act
      (zettel-workspace-test-host--push "ws-1" (list :arm :reload-webapp
                                               :value (list :webapp-build build)))
      ;; Assert
      (should (equal (assq :reload-webapp zettel-workspace-test-host--effects)
                     (list :reload-webapp "ws-1" build))))))

(ert-deftest zettel-workspace-test-host-open-in-editor-passes-the-line ()
  "The 1-indexed line rides through to the one shared popup subroutine."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :open-in-editor
                  :value (list :path "/tmp/plan.md" :line 42)))
    ;; Assert
    (should (equal (car zettel-workspace-test-host--effects)
                   (list :popup "/tmp/plan.md" 42)))))

(ert-deftest zettel-workspace-test-host-open-in-editor-without-a-line-passes-nil ()
  "An UNSET line means the file's top (or a directory) — absence, not zero."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push
     "ws-1" (list :arm :open-in-editor
                  :value (list :path "/tmp/findings" :line nil)))
    ;; Assert
    (should (equal (car zettel-workspace-test-host--effects)
                   (list :popup "/tmp/findings" nil)))))

(ert-deftest zettel-workspace-test-host-open-commit-log-opens-the-branch-log ()
  "The commit click opens its branch's log at the commit, and is logged."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (let ((opened nil))
      (cl-letf (((symbol-function 'zettel-workspace-magit-log-commit)
                 (lambda (&rest args) (setq opened args))))
        ;; Act
        (zettel-workspace-test-host--push
         "ws-1" (list :arm :open-commit-log
                      :value (list :repository-dir "/repo" :branch "master" :commit "abc123")))
        ;; Assert
        (should (equal opened '("ws-1" "/repo" "master" "abc123")))
        (should (zettel-workspace-test-host--logged-p :info "elisp.host.open-commit-log"))))))

(ert-deftest zettel-workspace-test-host-run-in-terminal-runs-the-command ()
  "The run click hands its command to the terminal popup, for its workspace."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (let ((ran nil))
      (cl-letf (((symbol-function 'zettel-workspace-terminal-run)
                 (lambda (&rest args) (setq ran args))))
        ;; Act
        (zettel-workspace-test-host--push "ws-1" (list :arm :run-in-terminal :value (list :command "ls -la")))
        ;; Assert
        (should (equal ran '("ws-1" "ls -la")))))))

;;;; ---- The evaluation push ----

(defun zettel-workspace-test-host--evaluation-call ()
  "Answer the request of the one AnswerEditorEvaluation call made."
  (let ((calls (cl-remove-if-not (lambda (call) (equal (car call) "AnswerEditorEvaluation"))
                                 zettel-workspace-test-host--calls)))
    (should (= (length calls) 1))
    (nth 2 (car calls))))

(defun zettel-workspace-test-host--evaluate (ref text &optional conn)
  "Hand the evaluation of TEXT for REF, token `t-1', to the daemon stream's
handler.
CONN is the connection the daemon stream stood on, a fresh one by default."
  (zettel-workspace-host-evaluate
   (or conn (zettel-workspace-connect-open "127.0.0.1:9001"))
   (list :workspace ref :token '(:value "t-1") :text text)))

(ert-deftest zettel-workspace-test-host-evaluate-answers-with-the-token-and-the-outcome ()
  "An evaluation is answered naming its workspace, with its token unchanged."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--evaluate (zettel-workspace-test-host--ref) "(+ 1 2)")
    ;; Assert
    (let ((request (zettel-workspace-test-host--evaluation-call)))
      (should (equal (plist-get request :workspace) (zettel-workspace-test-host--ref)))
      (should (equal (plist-get request :token) '(:value "t-1")))
      (should (equal (plist-get (plist-get request :outcome) :outcome)
                     '(:arm :value :value (:printed "3" :readable t)))))))

(ert-deftest zettel-workspace-test-host-evaluate-answers-on-the-connection-that-pushed-it ()
  "The answer goes to the daemon whose daemon stream pushed the evaluation."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9007")))
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Act
      (zettel-workspace-test-host--evaluate (zettel-workspace-test-host--ref) "1" conn)
      ;; Assert
      (should (eq (nth 1 (car (cl-remove-if-not
                               (lambda (call) (equal (car call) "AnswerEditorEvaluation"))
                               zettel-workspace-test-host--calls)))
                  conn)))))

(ert-deftest zettel-workspace-test-host-evaluate-runs-in-a-held-workspaces-composer ()
  "A held workspace's live composer is the buffer current while the text is
evaluated."
  (zettel-workspace-test-host--with-harness
    (with-temp-buffer
      (rename-buffer "zettel-workspace-test-host-composer" t)
      (let ((composer (current-buffer)))
        (with-temp-buffer
          (cl-letf (((symbol-function 'zettel-workspace--ws-get)
                     (lambda (_ws key) (and (eq key :input-buffer) composer))))
            ;; Arrange
            (zettel-workspace-test-host--subscribe "ws-1")
            ;; Act
            (zettel-workspace-test-host--evaluate (zettel-workspace-test-host--ref) "(buffer-name)")
            ;; Assert
            (should (equal (plist-get (plist-get (plist-get (plist-get (zettel-workspace-test-host--evaluation-call)
                                                                       :outcome)
                                                            :outcome)
                                                 :value)
                                      :printed)
                           (prin1-to-string (buffer-name composer))))
            (should (zettel-workspace-test-host--logged-p
                     :info (format "buffer=%S outcome=:value" (buffer-name composer))))))))))

(ert-deftest zettel-workspace-test-host-evaluate-for-an-unheld-workspace-runs-in-its-directory ()
  "A workspace this editor does not hold evaluates in the editor's own buffer, at
its dir.
Never in whatever buffer the user happens to be in."
  (zettel-workspace-test-host--with-harness
    (let ((dir (file-name-as-directory temporary-file-directory)))
      (with-temp-buffer
        (let ((user-buffer (current-buffer)))
          ;; Act
          (zettel-workspace-test-host--evaluate (zettel-workspace-test-host--ref "ws-id-folded" dir)
                                          "(list (buffer-name) default-directory)")
          ;; Assert
          (let ((printed (plist-get (plist-get (plist-get (plist-get (zettel-workspace-test-host--evaluation-call)
                                                                     :outcome)
                                                          :outcome)
                                               :value)
                                    :printed)))
            (should (equal printed (prin1-to-string (list " *zettel-workspace-evaluation*" dir))))
            (should-not (string-match-p (regexp-quote (buffer-name user-buffer)) printed))))))))

(ert-deftest zettel-workspace-test-host-evaluate-answers-a-read-error ()
  "Text that does not read is answered, never dropped."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--evaluate (zettel-workspace-test-host--ref) "(+ 1")
    ;; Assert
    (should (eq (plist-get (plist-get (plist-get (zettel-workspace-test-host--evaluation-call) :outcome)
                                      :outcome)
                           :arm)
                :read-error))))

(ert-deftest zettel-workspace-test-host-evaluate-refused-answer-is-an-error ()
  "A refused answer is recorded at ERROR with the token and the cause."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--evaluation-answer
          (list :response (list :arm :error
                                :value (list :cause (list :arm :unknown-token :value nil)))))
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--evaluate (zettel-workspace-test-host--ref) "1")
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :error "elisp.host.evaluation-answer-refused id=ws-id-1 token=t-1 cause=:unknown-token"))))

(ert-deftest zettel-workspace-test-host-evaluate-failed-answer-is-an-error ()
  "An answer the transport could not deliver is recorded at ERROR."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--evaluation-answer
          (list :failure (list :detail "connection refused")))
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--evaluate (zettel-workspace-test-host--ref) "1")
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :error "elisp.host.evaluation-answer-failed id=ws-id-1 token=t-1"))))

(ert-deftest zettel-workspace-test-host-unknown-push-arm-is-an-error ()
  "An arm nobody knows is a contract breach, never a silent drop."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :teleported :value nil))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.unknown-push"))))

;;;; ---- Link lifecycle ----

(ert-deftest zettel-workspace-test-host-link-up-registers-every-live-workspace ()
  "Re-registration after a reconnect is the NORMAL path, idempotent by dir."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("ws-1")))
                ((symbol-function 'zettel-workspace--ws-get) (lambda (&rest _) "/tmp/ws-1")))
        ;; Act
        (zettel-workspace-host-on-link-up conn))
      ;; Assert
      (should (member "/tmp/ws-1" (zettel-workspace-test-host--registered-dirs conn))))))

(ert-deftest zettel-workspace-test-host-link-up-does-not-warn-about-a-pseudo-perspective ()
  "persp-mode's own `none' is not a workspace, so skipping it is not a fault.
It warned `link-up-skipped ws=none reason=no-dir' on every single
link-up, which teaches a reader to ignore the warnings that matter.  The
filter now lives in `zettel-workspace--live-ws-names', so this drives the REAL
registry rather than a stub: a pseudo perspective cannot reach the walk."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001"))
          (persp-nil-name "none")
          (zettel-workspace--workspaces (make-hash-table :test #'equal)))
      (puthash "none" '(:repl-state :inactive) zettel-workspace--workspaces)
      (puthash "ws-1" '(:project-dir "/tmp/ws-1") zettel-workspace--workspaces)
      ;; Act
      (zettel-workspace-host-on-link-up conn)
      ;; Assert
      (should-not (zettel-workspace-test-host--logged-p
                   :warn "elisp.host.link-up-skipped")))))

(ert-deftest zettel-workspace-test-host-link-up-still-registers-the-real-workspace ()
  "Filtering the pseudo names must not cost the workspace beside them."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001"))
          (persp-nil-name "none")
          (zettel-workspace--workspaces (make-hash-table :test #'equal)))
      (puthash "none" '(:repl-state :inactive) zettel-workspace--workspaces)
      (puthash "ws-1" '(:project-dir "/tmp/ws-1") zettel-workspace--workspaces)
      ;; Act
      (zettel-workspace-host-on-link-up conn)
      ;; Assert
      (should (member "/tmp/ws-1" (zettel-workspace-test-host--registered-dirs conn))))))

(ert-deftest zettel-workspace-test-host-link-up-still-warns-about-a-real-workspace-with-no-dir ()
  "A REAL workspace missing its directory is an anomaly and keeps warning."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001"))
          (persp-nil-name "none"))
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names)
                 (lambda () '("none" "ws-1")))
                ((symbol-function 'zettel-workspace--ws-get) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace-host-on-link-up conn))
      ;; Assert
      (should (zettel-workspace-test-host--logged-p
               :warn "elisp.host.link-up-skipped ws=ws-1")))))

(ert-deftest zettel-workspace-test-host-link-up-subscribes-after-registering ()
  "Register then subscribe: the subscription is addressed by the minted ref."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("ws-1")))
                ((symbol-function 'zettel-workspace--ws-get) (lambda (&rest _) "/tmp/ws-1")))
        ;; Act
        (zettel-workspace-host-on-link-up conn))
      ;; Assert
      (should (equal (plist-get (zettel-workspace-host-stream "ws-1") :ref)
                     (zettel-workspace-test-host--ref))))))

(ert-deftest zettel-workspace-test-host-link-up-reloads-no-page ()
  "Every daemon serves one shared address, so a relaunch leaves the page to reopen
its own streams."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("ws-1")))
                ((symbol-function 'zettel-workspace--ws-get) (lambda (&rest _) "/tmp/ws-1")))
        ;; Act
        (zettel-workspace-host-on-link-up conn))
      ;; Assert
      (should-not (assq :reload zettel-workspace-test-host--effects))
      (should (zettel-workspace-test-host--logged-p
               :info "elisp.host.link-up-registered ws=ws-1 address=\"127.0.0.1:9001\"")))))
(ert-deftest zettel-workspace-test-host-link-up-register-failure-repoints-nothing ()
  "A workspace the new daemon would not register is not re-pointed at it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (setq zettel-workspace-test-host--register-answer
            (list :response (list :arm :error :value (list :message "no"))))
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("ws-1")))
                ((symbol-function 'zettel-workspace--ws-get) (lambda (&rest _) "/tmp/ws-1")))
        ;; Act
        (zettel-workspace-host-on-link-up conn))
      ;; Assert
      (should (null (assq :reload zettel-workspace-test-host--effects))))))

(ert-deftest zettel-workspace-test-host-link-up-skips-a-workspace-with-no-dir ()
  "A workspace with no directory has nothing to register."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001"))
          (logged-workspace nil))
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("ws-1")))
                ((symbol-function 'zettel-workspace--ws-get) (lambda (&rest _) nil))
                ((symbol-function 'zettel-workspace--emit-warn)
                 (lambda (ws &rest _args) (setq logged-workspace ws))))
        ;; Act
        (zettel-workspace-host-on-link-up conn))
      ;; Assert
      (should (null zettel-workspace-test-host--calls))
      (should (zettel-workspace--central-log-scope-reason logged-workspace)))))

(ert-deftest zettel-workspace-test-host-link-up-reselects-the-dir-the-user-stood-in ()
  "Emacs owns the user's selection across a daemon restart.
A relaunched daemon stamps `current' on whichever workspace re-registered
first — here ws-2, walked first — so Emacs says again what the user
chose, addressed by the DIR, since the ids were re-minted."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (setq zettel-workspace-host-last-selected-id "id-before-the-outage"
            zettel-workspace-test-host--current-ws "ws-1")
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names)
                 (lambda () '("ws-2" "ws-1")))
                ((symbol-function 'zettel-workspace--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'zettel-workspace--ws-by-ref-id)
                 (lambda (id) (and (equal id "id-before-the-outage") "ws-1")))
                ((symbol-function 'zettel-workspace--ws-switch) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace-host-on-link-up conn))
      ;; Assert
      (should (zettel-workspace-test-host--logged-p
               :info "elisp.host.link-up-reselect ws=ws-1")))))

(ert-deftest zettel-workspace-test-host-link-up-reasserts-a-selection-a-leaving-daemon-answered ()
  "A select the leaving daemon answered `standing_down' is asked of the next one."
  (zettel-workspace-test-host--with-harness
    ;; Arrange: the frame shows ws-2; the user's select of ws-1 reached a
    ;; daemon that was standing down.
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--current-ws "ws-2"
          zettel-workspace-test-host--select-answer (zettel-workspace-test-host--standing-down-answer))
    (zettel-workspace-host-select "ws-1")
    (setq zettel-workspace-test-host--select-answer
          (list :response (list :arm :success :value (list :roster-revision 0))))
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9002")))
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names)
                 (lambda () '("ws-2" "ws-1")))
                ((symbol-function 'zettel-workspace--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'zettel-workspace--ws-by-ref-id)
                 (lambda (id) (and (equal id "ws-id-1") "ws-1")))
                ((symbol-function 'zettel-workspace--ws-switch) (lambda (&rest _) nil)))
        ;; Act: the next daemon's link comes up.
        (zettel-workspace-host-on-link-up conn)))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :info "elisp.host.link-up-reselect ws=ws-1"))))

(ert-deftest zettel-workspace-test-host-link-up-reasserts-a-selection-still-in-flight ()
  "A select still unanswered when the link comes up is the one re-asserted.
Its failure can land after the link-up, so the id recorded before it
names the workspace the user already left."
  (zettel-workspace-test-host--with-harness
    ;; Arrange: ws-2's select was acknowledged; the user's select of ws-1
    ;; is still in flight as the next daemon's link comes up.
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (setq zettel-workspace-host-last-selected-id "ws-id-2"
            zettel-workspace-host--select-in-flight '(:id "ws-id-1" :dir "/tmp/ws-1")
            zettel-workspace-test-host--current-ws "ws-1")
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names)
                 (lambda () '("ws-2" "ws-1")))
                ((symbol-function 'zettel-workspace--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'zettel-workspace--ws-by-ref-id)
                 (lambda (id) (and (equal id "ws-id-2") "ws-2")))
                ((symbol-function 'zettel-workspace--ws-switch) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace-host-on-link-up conn))
      ;; Assert
      (should (zettel-workspace-test-host--logged-p
               :info "elisp.host.link-up-reselect ws=ws-1")))))

(ert-deftest zettel-workspace-test-host-selected-dir-prefers-a-queued-selection ()
  "A selection queued behind the one in flight is the user's newest choice."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-host-last-selected-id "ws-id-1"
          zettel-workspace-host--select-in-flight '(:id "ws-id-2" :dir "/tmp/ws-2")
          zettel-workspace-host--select-queued (list '(:id "ws-id-3" :dir "/tmp/ws-3")))
    (cl-letf (((symbol-function 'zettel-workspace--ws-get)
               (lambda (ws _key) (concat "/tmp/" ws)))
              ((symbol-function 'zettel-workspace--ws-by-ref-id)
               (lambda (_id) "ws-1")))
      ;; Act / Assert
      (should (equal (zettel-workspace-host--selected-dir) "/tmp/ws-3")))))

(ert-deftest zettel-workspace-test-host-selected-dir-reads-the-recorded-id-with-nothing-pending ()
  "With no selection pending, the id Emacs last recorded decides."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-host-last-selected-id "ws-id-1"
          zettel-workspace-test-host--current-ws "ws-2")
    (cl-letf (((symbol-function 'zettel-workspace--ws-get)
               (lambda (ws _key) (concat "/tmp/" ws)))
              ((symbol-function 'zettel-workspace--ws-by-ref-id)
               (lambda (id) (and (equal id "ws-id-1") "ws-1"))))
      ;; Act / Assert
      (should (equal (zettel-workspace-host--selected-dir) "/tmp/ws-1")))))

(ert-deftest zettel-workspace-test-host-link-up-reselect-waits-for-every-registration ()
  "The re-assertion comes AFTER the last workspace re-registered.
Asserting it earlier would let the workspaces still registering behind it
stamp `current' again and undo the user's selection."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (setq zettel-workspace-host-last-selected-id "id-before-the-outage"
            zettel-workspace-test-host--current-ws "ws-1")
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names)
                 (lambda () '("ws-1" "ws-2")))
                ((symbol-function 'zettel-workspace--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'zettel-workspace--ws-by-ref-id)
                 (lambda (id) (and (equal id "id-before-the-outage") "ws-1")))
                ((symbol-function 'zettel-workspace--ws-switch) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace-host-on-link-up conn))
      ;; Assert
      (let ((entries (mapcar #'cdr (reverse zettel-workspace-test-host--logs))))
        (should (< (seq-position entries "elisp.host.link-up-registered ws=ws-2 address=\"127.0.0.1:9001\"")
                   (seq-position entries "elisp.host.link-up-reselect ws=ws-1 dir=\"/tmp/ws-1\"")))))))

(ert-deftest zettel-workspace-test-host-link-up-reselect-holds-the-frame-until-acknowledged ()
  "The suppression roster.el reads is released on the re-select's ack.
A suppression that outlived its re-select would deafen Emacs to the
user's next sidebar click."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (setq zettel-workspace-host-last-selected-id "id-before-the-outage"
            zettel-workspace-test-host--current-ws "ws-1")
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("ws-1")))
                ((symbol-function 'zettel-workspace--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'zettel-workspace--ws-by-ref-id)
                 (lambda (id) (and (equal id "id-before-the-outage") "ws-1")))
                ((symbol-function 'zettel-workspace--ws-switch) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace-host-on-link-up conn))
      ;; Assert
      (should (null zettel-workspace-host-reselect-pending)))))

(ert-deftest zettel-workspace-test-host-link-up-reselect-releases-the-frame-on-a-refusal ()
  "A refused re-select still releases the frame, and says so."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (setq zettel-workspace-host-last-selected-id "id-before-the-outage"
            zettel-workspace-test-host--current-ws "ws-1"
            zettel-workspace-test-host--select-answer
            (list :response (list :arm :error :value (list :message "no"))))
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("ws-1")))
                ((symbol-function 'zettel-workspace--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'zettel-workspace--ws-by-ref-id)
                 (lambda (id) (and (equal id "id-before-the-outage") "ws-1")))
                ((symbol-function 'zettel-workspace--ws-switch) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace-host-on-link-up conn))
      ;; Assert
      (should (null zettel-workspace-host-reselect-pending)))))

(ert-deftest zettel-workspace-test-host-link-up-reselect-brings-the-frame-to-the-selection ()
  "The frame follows the user's own selection, not the walk order."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001"))
          (switched nil))
      (setq zettel-workspace-host-last-selected-id "id-before-the-outage"
            zettel-workspace-test-host--current-ws "ws-2")
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names)
                 (lambda () '("ws-2" "ws-1")))
                ((symbol-function 'zettel-workspace--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'zettel-workspace--ws-by-ref-id)
                 (lambda (id) (and (equal id "id-before-the-outage") "ws-1")))
                ((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (ws &rest _) (push ws switched))))
        ;; Act
        (zettel-workspace-host-on-link-up conn))
      ;; Assert
      (should (equal switched '("ws-1"))))))

(ert-deftest zettel-workspace-test-host-link-up-reselect-moves-the-frame-as-an-automatic-switch ()
  "Restoring the user's own selection is not a new switch by the user."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001"))
          (automatic nil))
      (setq zettel-workspace-host-last-selected-id "id-before-the-outage"
            zettel-workspace-test-host--current-ws "ws-2")
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names)
                 (lambda () '("ws-2" "ws-1")))
                ((symbol-function 'zettel-workspace--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'zettel-workspace--ws-by-ref-id)
                 (lambda (id) (and (equal id "id-before-the-outage") "ws-1")))
                ((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (&rest _) (setq automatic zettel-workspace-host-automatic-switch))))
        ;; Act
        (zettel-workspace-host-on-link-up conn))
      ;; Assert
      (should automatic))))

(ert-deftest zettel-workspace-test-host-link-up-reselect-reports-a-workspace-that-did-not-come-back ()
  "A selection whose workspace the new daemon refused is reported, not moved.
The frame stays on the live workspace it is already standing on rather
than being handed an arbitrary substitute."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001"))
          (switched nil))
      (setq zettel-workspace-host-last-selected-id "id-before-the-outage"
            zettel-workspace-test-host--current-ws "ws-2"
            zettel-workspace-test-host--register-answer
            (list :response (list :arm :error :value (list :message "gone"))))
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names)
                 (lambda () '("ws-2" "ws-1")))
                ((symbol-function 'zettel-workspace--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'zettel-workspace--ws-by-ref-id)
                 (lambda (id) (and (equal id "id-before-the-outage") "ws-1")))
                ((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (ws &rest _) (push ws switched))))
        ;; Act
        (zettel-workspace-host-on-link-up conn))
      ;; Assert
      (should (zettel-workspace-test-host--logged-p :warn "elisp.host.link-up-reselect-lost"))
      (should (null switched)))))

(ert-deftest zettel-workspace-test-host-link-up-with-no-selection-reselects-nothing ()
  "A session that never selected anything has nothing to re-assert."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("ws-1")))
                ((symbol-function 'zettel-workspace--ws-get)
                 (lambda (ws _key) (concat "/tmp/" ws)))
                ((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil))
                ((symbol-function 'zettel-workspace--ws-switch) (lambda (&rest _) nil)))
        ;; Act
        (zettel-workspace-host-on-link-up conn))
      ;; Assert
      (should (zettel-workspace-test-host--logged-p
               :log "elisp.host.link-up-reselect-skipped")))))

(ert-deftest zettel-workspace-test-host-link-down-drops-the-stream ()
  "A dead connection carries no subscription."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (zettel-workspace-test-host--subscribe "ws-1" conn)
      ;; Act
      (zettel-workspace-host-on-link-down conn)
      ;; Assert
      (should (null (zettel-workspace-host-stream "ws-1"))))))

(ert-deftest zettel-workspace-test-host-link-down-leaves-the-page-the-next-link ()
  "A workspace whose link went down loads its page from the next link that
stands, before its own registration there lands (2026-12-23)."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((dead (zettel-workspace-connect-open "127.0.0.1:9001"))
          (next (zettel-workspace-connect-open "127.0.0.1:9002")))
      (zettel-workspace-test-host--subscribe "ws-1" dead)
      ;; Act
      (zettel-workspace-host-on-link-down dead)
      (setq zettel-workspace-test-host--live next)
      ;; Assert
      (should (eq next (zettel-workspace-host-page-conn "ws-1"))))))

(ert-deftest zettel-workspace-test-host-link-down-detaches-only-what-it-carried ()
  "A workspace on another connection is not detached by this one going down."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((dead (zettel-workspace-connect-open "127.0.0.1:9001"))
          (other (zettel-workspace-connect-open "127.0.0.1:9002")))
      (zettel-workspace-test-host--subscribe "ws-1" dead)
      (zettel-workspace-test-host--subscribe "ws-2" other)
      ;; Act
      (zettel-workspace-host-on-link-down dead)
      ;; Assert
      (should (zettel-workspace-host-detached-p "ws-1"))
      (should-not (zettel-workspace-host-detached-p "ws-2")))))

(ert-deftest zettel-workspace-test-host-planned-link-down-is-recorded-at-info ()
  "A link the daemon announced the end of goes down at INFO."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (zettel-workspace-test-host--subscribe "ws-1" conn)
      ;; Act
      (let ((zettel-workspace-link-down-planned t))
        (zettel-workspace-host-on-link-down conn))
      ;; Assert
      (should (zettel-workspace-test-host--logged-p
               :info "elisp.host.link-down workspaces=1 planned=t")))))

(ert-deftest zettel-workspace-test-host-planned-link-down-writes-no-warning ()
  "A planned link-down never writes the WARNING of a lost link."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (zettel-workspace-test-host--subscribe "ws-1" conn)
      ;; Act
      (let ((zettel-workspace-link-down-planned t))
        (zettel-workspace-host-on-link-down conn))
      ;; Assert
      (should-not (zettel-workspace-test-host--logged-p :warn "elisp.host.link-down")))))

(ert-deftest zettel-workspace-test-host-unannounced-link-down-is-a-warning ()
  "A link that died with no word from its daemon stays a WARNING."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (zettel-workspace-test-host--subscribe "ws-1" conn)
      ;; Act
      (zettel-workspace-host-on-link-down conn)
      ;; Assert
      (should (zettel-workspace-test-host--logged-p
               :warn "elisp.host.link-down workspaces=1 planned=nil")))))

(ert-deftest zettel-workspace-test-host-link-down-keeps-the-last-state ()
  "The pushed state is the newest fact Emacs has; an outage must not blank it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (zettel-workspace-test-host--subscribe "ws-1" conn)
      (zettel-workspace-test-host--push
       "ws-1" (list :arm :host :value (zettel-workspace-test-host--composer :open)))
      ;; Act
      (zettel-workspace-host-on-link-down conn)
      ;; Assert
      (should (eq (zettel-workspace-host-composer-gate "ws-1") :open)))))

(ert-deftest zettel-workspace-test-host-link-down-leaves-other-connections-alone ()
  "Only the streams the dead connection carried are dropped."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((dead (zettel-workspace-connect-open "127.0.0.1:9001"))
          (other (zettel-workspace-connect-open "127.0.0.1:9002")))
      (zettel-workspace-test-host--subscribe "ws-1" dead)
      (zettel-workspace-test-host--subscribe "ws-2" other)
      ;; Act
      (zettel-workspace-host-on-link-down dead)
      ;; Assert
      (should (zettel-workspace-host-stream "ws-2")))))

(ert-deftest zettel-workspace-test-host-forget-drops-the-workspace-entirely ()
  "Tearing a tab down is a VIEW act; the entry goes with it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-forget "ws-1")
    ;; Assert
    (should (null (zettel-workspace-host-ref "ws-1")))))


;;;; ---- Handover refusals answered by a per-workspace rpc ----

(ert-deftest zettel-workspace-test-host-transferring-away-adopts-on-the-named-daemon ()
  "A verb's `transferring_away' is the same fact as a `transferred' push."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-connect-open "127.0.0.1:9100")))
      (setq zettel-workspace-test-host--successor successor)
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Act
      (zettel-workspace-host-handle-refusal
       "ws-1" '(:arm :transferring-away :value (:address "127.0.0.1:9100")))
      ;; Assert
      (should (equal (car zettel-workspace-test-host--calls)
                     (list "AdoptHostWorkspace" successor
                           (list :workspace (zettel-workspace-test-host--ref))))))))

(ert-deftest zettel-workspace-test-host-transferring-away-resubscribes-on-the-successor ()
  "The adopt is followed by cancel-then-subscribe, the one contract order."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100"))
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-handle-refusal
     "ws-1" '(:arm :transferring-away :value (:address "127.0.0.1:9100")))
    ;; Assert
    (should (eq (plist-get (car zettel-workspace-test-host--streams) :conn)
                zettel-workspace-test-host--successor))))

(ert-deftest zettel-workspace-test-host-transferring-away-does-not-redial-the-standing-successor ()
  "A successor already standing at the named address is dialed again by nobody."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100"))
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-handle-refusal
     "ws-1" '(:arm :transferring-away :value (:address "127.0.0.1:9100")))
    ;; Assert
    (should (null zettel-workspace-test-host--dialled))))

(ert-deftest zettel-workspace-test-host-transferring-away-without-an-address-is-an-error ()
  "The address is the whole content of the arm; without it nothing can act."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-handle-refusal "ws-1" '(:arm :transferring-away :value nil))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :error "elisp.host.transferring-away-without-address"))))

(ert-deftest zettel-workspace-test-host-transferring-away-with-a-blank-address-is-an-error ()
  "`address' is a plain string, so the daemon's zero value is the empty one."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-handle-refusal "ws-1" '(:arm :transferring-away :value (:address "")))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :error "elisp.host.transferring-away-without-address"))))

(ert-deftest zettel-workspace-test-host-transferring-away-with-a-blank-address-dials-nothing ()
  "Dialing the empty address would be inventing a daemon."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-handle-refusal "ws-1" '(:arm :transferring-away :value (:address "")))
    ;; Assert
    (should (null zettel-workspace-test-host--dialled))))

(ert-deftest zettel-workspace-test-host-adopt-transferring-away-goes-to-the-handover ()
  "AdoptHostWorkspace is a per-workspace rpc and carries the handover arms too."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
          zettel-workspace-test-host--adopt-answer
          (list :response
                (list :arm :error
                      :value (list :cause (list :arm :transferring-away
                                                :value (list :address "127.0.0.1:9200"))))))
    (zettel-workspace-test-host--subscribe "ws-1")
    (let ((seen nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-handle-refusal)
                 (lambda (_ws arm) (setq seen arm))))
        ;; Act
        (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
        ;; Assert
        (should (equal (plist-get seen :value) (list :address "127.0.0.1:9200")))))))

(ert-deftest zettel-workspace-test-host-adopt-not-yet-adopted-is-not-an-error ()
  "The successor is still finishing its takeover; nothing has failed."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
          zettel-workspace-test-host--adopt-answer
          (list :response
                (list :arm :error
                      :value (list :cause (list :arm :not-yet-adopted :value nil)))))
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
    ;; Assert
    (should-not (zettel-workspace-test-host--logged-p :error "elisp.host.adopt-refused"))))

(ert-deftest zettel-workspace-test-host-adopt-not-yet-adopted-retries-off-a-timer ()
  "The retry is SCHEDULED: re-adopting from inside the answer would spin."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
          zettel-workspace-test-host--adopt-answer
          (list :response
                (list :arm :error
                      :value (list :cause (list :arm :not-yet-adopted :value nil)))))
    (zettel-workspace-test-host--subscribe "ws-1")
    (let ((scheduled nil))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (delay _repeat fn &rest args)
                   (setq scheduled (cons delay (cons fn args))))))
        ;; Act
        (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
        ;; Assert
        (should (eq (nth 1 scheduled) #'zettel-workspace-host-handle-refusal))))))

(ert-deftest zettel-workspace-test-host-adopt-transfer-deferred-is-info-not-an-error ()
  "The incumbent took the workspace back; that is news, not a failure."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
          zettel-workspace-test-host--adopt-answer
          (list :response
                (list :arm :error
                      :value (list :cause (list :arm :transfer-deferred :value nil)))))
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
    ;; Assert
    (should-not (zettel-workspace-test-host--logged-p :error "elisp.host.adopt-refused"))
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.adopt-transfer-deferred"))))

(ert-deftest zettel-workspace-test-host-adopt-transfer-deferred-schedules-no-retry ()
  "Nothing changes until the incumbent's next `transferred' push, so no
retry is scheduled: retrying flipped the webview between the daemons."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
          zettel-workspace-test-host--adopt-answer
          (list :response
                (list :arm :error
                      :value (list :cause (list :arm :transfer-deferred :value nil)))))
    (zettel-workspace-test-host--subscribe "ws-1")
    (let ((scheduled nil))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (delay _repeat fn &rest args)
                   (push (cons delay (cons fn args)) scheduled))))
        ;; Act
        (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
        ;; Assert
        (should-not scheduled)))))

(ert-deftest zettel-workspace-test-host-not-yet-adopted-is-info-not-an-error ()
  "The successor simply has not taken the workspace over yet."
  (zettel-workspace-test-host--with-harness
    (setq zettel-workspace-test-host--live (zettel-workspace-connect-open "127.0.0.1:9001"))
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-handle-refusal "ws-1" '(:arm :not-yet-adopted :value nil))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.not-yet-adopted"))))

(ert-deftest zettel-workspace-test-host-not-yet-adopted-retries-on-the-standing-successor ()
  "With the successor already accepted the adopt is simply walked again."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-connect-open "127.0.0.1:9100")))
      (setq zettel-workspace-test-host--successor successor)
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Act
      (zettel-workspace-host-handle-refusal "ws-1" '(:arm :not-yet-adopted :value nil))
      ;; Assert
      (should (equal (car zettel-workspace-test-host--calls)
                     (list "AdoptHostWorkspace" successor
                           (list :workspace (zettel-workspace-test-host--ref))))))))

(defconst zettel-workspace-test-host--served-elsewhere
  '(:arm :not-yet-adopted :value (:address "127.0.0.1:6666"))
  "A `not_yet_adopted' naming the daemon that serves the workspace meanwhile.")

(defmacro zettel-workspace-test-host--with-serving-conns (&rest body)
  "Run BODY with no connection kept for a serving daemon yet."
  (declare (indent 0))
  `(let ((zettel-workspace-link--serving-conns (make-hash-table :test #'equal)))
     ,@body))

(ert-deftest zettel-workspace-test-host-a-refusal-naming-a-daemon-is-routed-at-once ()
  "A `not_yet_adopted' naming the serving daemon is not put off to a timer."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-serving-conns
      (let ((scheduled nil) (handled nil))
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (&rest args) (push args scheduled)))
                  ((symbol-function 'zettel-workspace-host-handle-refusal)
                   (lambda (ws arm) (push (list ws arm) handled))))
          ;; Act
          (zettel-workspace-host--on-refused "ws-1" "open"
                                       (list :cause zettel-workspace-test-host--served-elsewhere))
          ;; Assert
          (should (equal (list scheduled handled)
                         (list nil (list (list "ws-1" zettel-workspace-test-host--served-elsewhere))))))))))

(ert-deftest zettel-workspace-test-host-a-select-refused-naming-a-daemon-is-marked-to-send-again ()
  "A selection a handover refused is marked to be sent again where it is served."
  (zettel-workspace-test-host--with-harness
    (let ((zettel-workspace-host--reselect-on-reattach nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-handle-refusal) #'ignore))
        ;; Act
        (zettel-workspace-host--on-refused "ws-1" "select"
                                     (list :cause zettel-workspace-test-host--served-elsewhere))
        ;; Assert
        (should (equal zettel-workspace-host--reselect-on-reattach "ws-1"))))))

(ert-deftest zettel-workspace-test-host-a-reattach-sends-the-refused-selection-again ()
  "The reattach of the workspace whose selection was refused selects it again."
  (zettel-workspace-test-host--with-harness
    (let ((zettel-workspace-host--reselect-on-reattach "ws-1") (selected nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-select)
                 (lambda (ws &rest _) (push ws selected))))
        ;; Act
        (zettel-workspace-host--reselect-after-reattach "ws-1")
        ;; Assert
        (should (equal (list selected zettel-workspace-host--reselect-on-reattach) '(("ws-1") nil)))))))

(ert-deftest zettel-workspace-test-host-another-workspaces-reattach-sends-no-selection ()
  "Only the workspace whose selection was refused is selected again."
  (zettel-workspace-test-host--with-harness
    (let ((zettel-workspace-host--reselect-on-reattach "ws-1") (selected nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-select)
                 (lambda (ws &rest _) (push ws selected))))
        ;; Act
        (zettel-workspace-host--reselect-after-reattach "ws-2")
        ;; Assert
        (should (equal (list selected zettel-workspace-host--reselect-on-reattach) '(nil "ws-1")))))))

(ert-deftest zettel-workspace-test-host-a-select-refused-by-the-daemon-already-serving-is-not-sent-again ()
  "A selection refused by the very daemon named is not sent again, or it loops."
  (zettel-workspace-test-host--with-harness
    (setq zettel-workspace-test-host--live (zettel-workspace-connect-open "127.0.0.1:9001"))
    (zettel-workspace-test-host--with-serving-conns
      (let ((zettel-workspace-host--reselect-on-reattach "ws-1"))
        ;; Arrange
        (zettel-workspace-test-host--subscribe "ws-1" (zettel-workspace-connect-open "127.0.0.1:6666"))
        ;; Act
        (zettel-workspace-host-handle-refusal "ws-1" zettel-workspace-test-host--served-elsewhere)
        ;; Assert
        (should (null zettel-workspace-host--reselect-on-reattach))))))

(defun zettel-workspace-test-host--unknown-workspace-answer (forget)
  "Send ws-1's page-state report, answered `unknown_workspace'.
FORGET non-nil forgets ws-1 while the call is in flight, as the teardown
a daemon drop causes does.  Answers t when ON-NOT-SENT was called."
  (zettel-workspace-test-host--subscribe "ws-1")
  (let ((not-sent nil))
    (zettel-workspace-host--send-subject-verb
     "ws-1" "page-state"
     (lambda (_conn _request &rest keys)
       (when forget (zettel-workspace-host-forget "ws-1"))
       (funcall (plist-get keys :on-response)
                '(:arm :error :value (:cause (:arm :unknown-workspace :value nil)))))
     #'ignore (lambda () (setq not-sent t)))
    not-sent))

(ert-deftest zettel-workspace-test-host-unknown-workspace-after-forget-is-info ()
  "A call the daemon answers `unknown_workspace' after WS was forgotten is news,
not an error."
  (zettel-workspace-test-host--with-harness
    ;; Arrange / Act
    (zettel-workspace-test-host--unknown-workspace-answer t)
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.page-state-after-forget ws=ws-1"))
    (should-not (zettel-workspace-test-host--logged-p :error "elisp.host.page-state-refused"))))

(ert-deftest zettel-workspace-test-host-unknown-workspace-after-forget-still-ends-the-call ()
  "The forgotten workspace's call still ends: ON-NOT-SENT runs, so a serial queue
moves on."
  (zettel-workspace-test-host--with-harness
    ;; Arrange / Act
    (let ((not-sent (zettel-workspace-test-host--unknown-workspace-answer t)))
      ;; Assert
      (should not-sent))))

(ert-deftest zettel-workspace-test-host-unknown-workspace-while-held-is-an-error ()
  "An `unknown_workspace' for a workspace this editor still holds is a refusal at
ERROR."
  (zettel-workspace-test-host--with-harness
    ;; Arrange / Act
    (zettel-workspace-test-host--unknown-workspace-answer nil)
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.page-state-refused ws=ws-1"))
    (should-not (zettel-workspace-test-host--logged-p :info "page-state-after-forget"))))

(ert-deftest zettel-workspace-test-host-another-arm-after-forget-is-an-error ()
  "Only `unknown_workspace' is the forget's news: another arm after a forget stays
an error."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-host-forget "ws-1")
    ;; Act
    (zettel-workspace-host--on-refused "ws-1" "page-state" '(:cause (:arm :workspace-ref-mismatch :value nil)))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.page-state-refused ws=ws-1"))))

(ert-deftest zettel-workspace-test-host-unknown-refusal-arm-is-an-error ()
  "An arm that is not a handover refusal is a contract breach."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-handle-refusal "ws-1" '(:arm :budget-exceeded :value nil))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.unknown-refusal-arm"))))

;;;; ---- The handover leaves the page alone ----

(ert-deftest zettel-workspace-test-host-adoption-walks-adopt-cancel-subscribe ()
  "THE ORDER IS THE CONTRACT: adopt, then cancel, then subscribe, and no reload.
The page is the rendezvous\='s other participant, and it adopts itself in
place on its own transfer notice, so the host\='s adopt waits on no reload."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100"))
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--walk nil)
    ;; Act
    (zettel-workspace-test-host--push "ws-1" '(:arm :transferred :value nil))
    ;; Assert
    (should (equal (reverse zettel-workspace-test-host--walk)
                   '(:adopt :cancel :subscribe)))))
(ert-deftest zettel-workspace-test-host-adoption-reloads-no-page ()
  "An adoption navigates no page."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100"))
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" '(:arm :transferred :value nil))
    ;; Assert
    (should (= 0 (length (seq-filter (lambda (e) (eq (car-safe e) :reload))
                                     zettel-workspace-test-host--effects))))))

(ert-deftest zettel-workspace-test-host-failed-adopt-puts-the-conn-back-on-the-old-daemon ()
  "A TRANSPORT failure that ends the walk puts the connection back, and reloads no
page."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((old (zettel-workspace-connect-open "127.0.0.1:9001")))
      (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
            zettel-workspace-test-host--adopt-answer
            (list :failure (list :kind :transport :message "AdoptHostWorkspace: no HTTP response"
                                 :unreached t)))
      (zettel-workspace-test-host--subscribe "ws-1" old)
      ;; Act
      (zettel-workspace-test-host--push "ws-1" '(:arm :transferred :value nil))
      ;; Assert
      (should (eq (zettel-workspace-host-conn "ws-1") old))
      (should-not (assq :reload zettel-workspace-test-host--effects)))))

(ert-deftest zettel-workspace-test-host-refused-adopt-leaves-the-conn-on-the-old-daemon ()
  "Moving `:conn' on a refusal would point the page at a daemon that said no."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((old (zettel-workspace-connect-open "127.0.0.1:9001")))
      (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100")
            zettel-workspace-test-host--adopt-answer
            (list :response (list :arm :error :value (list :message "no"))))
      (zettel-workspace-test-host--subscribe "ws-1" old)
      ;; Act
      (zettel-workspace-test-host--push "ws-1" '(:arm :transferred :value nil))
      ;; Assert
      (should (eq (zettel-workspace-host-conn "ws-1") old)))))

(ert-deftest zettel-workspace-test-host-transferring-away-reloads-no-page ()
  "The refusal path is the same walk, so it reloads no page either."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100"))
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-handle-refusal
     "ws-1" '(:arm :transferring-away :value (:address "127.0.0.1:9100")))
    ;; Assert
    (should (= 0 (length (seq-filter (lambda (e) (eq (car-safe e) :reload))
                                     zettel-workspace-test-host--effects))))))

(ert-deftest zettel-workspace-test-host-transferred-adopts-the-recorded-successor ()
  "A `transferred' push adopts onto the link\='s RECORDED successor.
`HostWorkspaceTransferred' is EMPTY on the wire, so the push names no
daemon: the successor is the one `shutdown_announced{address}' already
made the link dial and accept.  Nothing is dialed here."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-connect-open "127.0.0.1:9100")))
      (setq zettel-workspace-test-host--successor successor)
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Act
      (zettel-workspace-test-host--push "ws-1" '(:arm :transferred :value nil))
      ;; Assert
      (should (eq (nth 1 (assoc "AdoptHostWorkspace" zettel-workspace-test-host--calls))
                  successor)))))

(ert-deftest zettel-workspace-test-host-transferred-dials-nobody ()
  "The `transferred' push dials NO daemon of its own.
The message is empty, so there is no address to dial toward: a dial here
could only be invented, and the link already holds the accepted successor."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100"))
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" '(:arm :transferred :value nil))
    ;; Assert
    (should (null zettel-workspace-test-host--dialled))))

;;;; ---- Subscription acceptance ----

(ert-deftest zettel-workspace-test-host-subscribe-alone-is-not-subscribed ()
  "A spawn is not an acceptance: nothing may claim the watch stands yet."
  (zettel-workspace-test-host--with-harness
    ;; Arrange / Act
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Assert
    (should (null (zettel-workspace-test-host--logged-p :info "elisp.host.subscribed")))))

(ert-deftest zettel-workspace-test-host-acceptance-logs-subscribed ()
  "The daemon accepting the watch is what puts `subscribed' on the record."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((record (zettel-workspace-test-host--subscribe "ws-1")))
      ;; Act
      (funcall (plist-get record :on-open))
      ;; Assert
      (should (zettel-workspace-test-host--logged-p :info "elisp.host.subscribed")))))

(ert-deftest zettel-workspace-test-host-acceptance-names-the-method ()
  "The subscribed record says WHICH subscription was accepted."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((record (zettel-workspace-test-host--subscribe "ws-1")))
      ;; Act
      (funcall (plist-get record :on-open))
      ;; Assert
      (should (zettel-workspace-test-host--logged-p :info "method=\"WatchHostWorkspace\"")))))

(ert-deftest zettel-workspace-test-host-acceptance-sends-the-page-restatement ()
  "The acceptance's restatement reaches the daemon as a ReportPageState."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((record (zettel-workspace-test-host--subscribe "ws-1")))
      ;; Act
      (funcall (plist-get record :on-open))
      ;; Assert
      (should (equal (mapcar #'car zettel-workspace-test-host--page-states) '("ReportPageState")))
      (should (equal (plist-get (nth 2 (car zettel-workspace-test-host--page-states)) :report)
                     '(:arm :not-held :value nil))))))

(ert-deftest zettel-workspace-test-host-acceptance-restates-the-page ()
  "The daemon accepting the watch is when the workspace's page state is restated."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((record (zettel-workspace-test-host--subscribe "ws-1"))
          (restated nil))
      (cl-letf (((symbol-function 'zettel-workspace-page-report-restate)
                 (lambda (ws) (push ws restated))))
        ;; Act
        (funcall (plist-get record :on-open))
        ;; Assert
        (should (equal restated '("ws-1")))))))

(ert-deftest zettel-workspace-test-host-a-subject-verb-carries-its-extra-fields ()
  "A subject verb's extra plist rides the request beside the ref."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (let ((sent nil))
      ;; Act
      (zettel-workspace-host--send-subject-verb
       "ws-1" "page-state"
       (lambda (_conn request &rest _keys) (setq sent request))
       #'ignore #'ignore '(:report (:arm :not-held :value nil)))
      ;; Assert
      (should (equal (plist-get sent :report) '(:arm :not-held :value nil)))
      (should (plist-get sent :workspace)))))

;;;; ---- Teardown ----

(ert-deftest zettel-workspace-test-host-a-tombstoned-workspace-is-forgotten ()
  "The tombstone hook drops WS's host entry: nothing answers for it after."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (run-hook-with-args 'zettel-workspace-ws-del-hook "ws-1")
    ;; Assert
    (should (null (gethash "ws-1" zettel-workspace-host--by-name)))))

(ert-deftest zettel-workspace-test-host-a-tombstoned-workspace-s-stream-is-cancelled ()
  "Forgetting WS cancels its standing host stream."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (run-hook-with-args 'zettel-workspace-ws-del-hook "ws-1")
    ;; Assert
    (should (equal (length zettel-workspace-test-host--cancelled) 1))))

(ert-deftest zettel-workspace-test-host-a-promotion-re-registers-no-torn-down-workspace ()
  "A workspace torn down before a promotion is not walked onto the successor.
MEASURED 2026-09-29: two nuked workspaces were re-registered on a deploy's
promotion and refused with `not-a-worktree'."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((old (zettel-workspace-connect-open "127.0.0.1:9001"))
          (new (zettel-workspace-connect-open "127.0.0.1:9002")))
      (zettel-workspace-test-host--subscribe "ws-1" old)
      (run-hook-with-args 'zettel-workspace-ws-del-hook "ws-1")
      (setq zettel-workspace-test-host--calls nil)
      ;; Act
      (zettel-workspace-host-on-link-promote old new)
      ;; Assert
      (should-not (zettel-workspace-test-host--registered-dirs new)))))

;;;; ---- Rename ----

(ert-deftest zettel-workspace-test-host-rename-re-keys-the-entry ()
  "A renamed workspace answers under the NEW name."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-rename "ws-1" "ws-2")
    ;; Assert
    (should (equal (zettel-workspace-host-ref "ws-2") (zettel-workspace-test-host--ref)))))

(ert-deftest zettel-workspace-test-host-rename-drops-the-old-name ()
  "The old key is gone, so nothing keeps answering for a name that ended."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-rename "ws-1" "ws-2")
    ;; Assert
    (should (null (zettel-workspace-host-ref "ws-1")))))

(ert-deftest zettel-workspace-test-host-rename-carries-the-stream ()
  "The standing stream moves with the name; a teardown by NEW cancels it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-rename "ws-1" "ws-2")
    (zettel-workspace-host-unsubscribe "ws-2")
    ;; Assert
    (should (equal (length zettel-workspace-test-host--cancelled) 1))))

(ert-deftest zettel-workspace-test-host-rename-carries-the-conn ()
  "The owning connection moves with the name."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (zettel-workspace-test-host--subscribe "ws-1" conn)
      ;; Act
      (zettel-workspace-host-rename "ws-1" "ws-2")
      ;; Assert
      (should (eq (zettel-workspace-host-conn "ws-2") conn)))))

(ert-deftest zettel-workspace-test-host-a-push-after-a-rename-updates-the-new-name ()
  "The stream's own pushes reach the NEW name's gate, not a dead key's."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-host-rename "ws-1" "ws-2")
    ;; Act
    (zettel-workspace-host--handle-push
     "ws-2" (list :arm :host :value (zettel-workspace-test-host--composer :merging)))
    ;; Assert
    (should (eq (zettel-workspace-host-composer-gate "ws-2") :merging))))

(ert-deftest zettel-workspace-test-host-a-stream-callback-after-a-rename-resolves-the-new-name ()
  "The STREAM'S OWN push, not a hand-named one, must reach the NEW name's gate.
The stream outlives the rename, so a callback closed over the
subscribe-time name would keep updating the old key and the renamed tab's
gate would never advance again.  The ref id is the tab identity, so the
name is resolved from it at call time."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-host-rename "ws-1" "ws-2")
    (let ((zettel-workspace--workspaces (make-hash-table :test 'equal)))
      (puthash "ws-2" (list :ref (zettel-workspace-test-host--ref)) zettel-workspace--workspaces)
      ;; Act
      (zettel-workspace-test-host--push
       "ws-2" (list :arm :host :value (zettel-workspace-test-host--composer :merging)))
      ;; Assert
      (should (eq (zettel-workspace-host-composer-gate "ws-2") :merging)))))

(ert-deftest zettel-workspace-test-host-a-stream-callback-after-a-rename-leaves-the-old-name ()
  "The old name is left with nothing: the push landed on ONE gate, not two.
`:unknown' is the answer for a name that holds no host state at all, so
this is the assertion that the push did not resurrect the dead key."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-host-rename "ws-1" "ws-2")
    (let ((zettel-workspace--workspaces (make-hash-table :test 'equal)))
      (puthash "ws-2" (list :ref (zettel-workspace-test-host--ref)) zettel-workspace--workspaces)
      ;; Act
      (zettel-workspace-test-host--push
       "ws-2" (list :arm :host :value (zettel-workspace-test-host--composer :merging)))
      ;; Assert
      (should (eq (zettel-workspace-host-composer-gate "ws-1") :unknown)))))

(ert-deftest zettel-workspace-test-host-a-stream-callback-falls-back-when-the-id-is-gone ()
  "A ref id that no longer resolves falls back to the subscribe-time name.
A closed or tombstoned workspace has no live entry to find, and the name
the subscription was opened under is then the best the record has -- the
callback must still run rather than resolve to nil."
  (zettel-workspace-test-host--with-harness
    ;; Arrange: no live workspace carries this ref id.
    (zettel-workspace-test-host--subscribe "ws-1")
    (let ((zettel-workspace--workspaces (make-hash-table :test 'equal)))
      ;; Act
      (zettel-workspace-test-host--push
       "ws-1" (list :arm :host :value (zettel-workspace-test-host--composer :merging)))
      ;; Assert
      (should (eq (zettel-workspace-host-composer-gate "ws-1") :merging)))))

(ert-deftest zettel-workspace-test-host-rename-logs-the-move ()
  "Every branch records; the move is INFO with both names."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-host-rename "ws-1" "ws-2")
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.renamed"))))

(ert-deftest zettel-workspace-test-host-rename-of-an-unknown-workspace-is-a-noop ()
  "A rename before the first subscribe has nothing to move and is not a failure."
  (zettel-workspace-test-host--with-harness
    ;; Arrange / Act
    (let ((moved (zettel-workspace-host-rename "ws-1" "ws-2")))
      ;; Assert
      (should (null moved)))))

(ert-deftest zettel-workspace-test-host-rename-onto-an-occupied-name-is-refused ()
  "Two workspaces must never share one entry: the target is refused loudly."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--subscribe "ws-2" nil (zettel-workspace-test-host--ref "ws-id-2"))
    ;; Act
    (zettel-workspace-host-rename "ws-1" "ws-2")
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.rename-target-occupied"))))

(ert-deftest zettel-workspace-test-host-a-refused-rename-leaves-both-entries ()
  "A refused rename moves nothing: the old name still answers."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (zettel-workspace-test-host--subscribe "ws-2" nil (zettel-workspace-test-host--ref "ws-id-2"))
    ;; Act
    (zettel-workspace-host-rename "ws-1" "ws-2")
    ;; Assert
    (should (equal (plist-get (zettel-workspace-host-ref "ws-1") :id) "ws-id-1"))))

;;;; ---- A workspace's link follows the live daemon ----
;;
;; Regression, 2026-09-27: a daemon exited without transferring a workspace,
;; Emacs's link was promoted onto its successor, and the workspace kept its
;; dead connection -- every SelectWorkspace and ReportUserInteraction went to
;; the dead address and its webview stayed blank on the dead origin.

(defmacro zettel-workspace-test-host--with-dir (&rest body)
  "Run BODY with every workspace's project dir answering /tmp/ws-1."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'zettel-workspace--ws-get)
              (lambda (_ws key) (and (eq key :project-dir) "/tmp/ws-1"))))
     ,@body))

(defun zettel-workspace-test-host--lose (ws)
  "Drop WS's standing host stream the way a daemon's exit does."
  (funcall (plist-get (zettel-workspace-host-stream ws) :on-close)
           (list :error (list :kind :no-end-frame
                              :message "WatchHostWorkspace: producer closed without an end frame"))))

(defun zettel-workspace-test-host--calls-to (method conn)
  "Return the recorded METHOD calls sent on CONN."
  (seq-filter (lambda (call) (and (equal (car call) method) (eq (nth 1 call) conn)))
              zettel-workspace-test-host--calls))

;;;; ---- A planned ending: the daemon's last frame says the end is expected ----

(defun zettel-workspace-test-host--end-planned (ws)
  "Deliver the planned ending on WS's host stream, then its clean end."
  (let ((stream (zettel-workspace-host-stream ws)))
    (funcall (plist-get stream :on-push) '(:arm :ending :value nil))
    (funcall (plist-get stream :on-close) '(:ended))))

(ert-deftest zettel-workspace-test-host-ending-push-is-recorded-at-info ()
  "The planned-ending frame itself is on the record, at INFO."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" '(:arm :ending :value nil))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.stream-ending ws=ws-1"))))

(ert-deftest zettel-workspace-test-host-planned-end-is-recorded-at-info ()
  "A clean end after the planned ending is INFO, never the ERROR of a loss."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Act
      (zettel-workspace-test-host--end-planned "ws-1")
      ;; Assert
      (should (zettel-workspace-test-host--logged-p :info "elisp.host.stream-ended-planned ws=ws-1")))))

(ert-deftest zettel-workspace-test-host-planned-end-writes-no-stream-lost ()
  "A planned end never writes the stream-lost ERROR."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Act
      (zettel-workspace-test-host--end-planned "ws-1")
      ;; Assert
      (should-not (zettel-workspace-test-host--logged-p :error "elisp.host.stream-lost")))))

(ert-deftest zettel-workspace-test-host-planned-end-reattaches-on-the-live-daemon ()
  "A planned end takes the single reattach walk, with trigger planned-ending."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((old (zettel-workspace-connect-open "127.0.0.1:61043"))
            (live (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1" old)
        (setq zettel-workspace-test-host--live live)
        ;; Act
        (zettel-workspace-test-host--end-planned "ws-1")
        ;; Assert
        (should (zettel-workspace-test-host--logged-p
                 :info "elisp.host.reattached ws=ws-1 address=\"127.0.0.1:58175\" trigger=planned-ending"))))))

(ert-deftest zettel-workspace-test-host-clean-end-without-ending-is-still-lost ()
  "A clean end the daemon did NOT announce stays the stream-lost ERROR."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Act
      (funcall (plist-get (zettel-workspace-host-stream "ws-1") :on-close) '(:ended))
      ;; Assert
      (should (zettel-workspace-test-host--logged-p :error "elisp.host.stream-lost ws=ws-1")))))

(ert-deftest zettel-workspace-test-host-error-after-ending-is-still-lost ()
  "A transport error after the ending is a loss: only a CLEAN end is planned."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (zettel-workspace-test-host--subscribe "ws-1")
      (zettel-workspace-test-host--push "ws-1" '(:arm :ending :value nil))
      ;; Act
      (zettel-workspace-test-host--lose "ws-1")
      ;; Assert
      (should (zettel-workspace-test-host--logged-p :error "elisp.host.stream-lost ws=ws-1")))))

(ert-deftest zettel-workspace-test-host-ending-on-an-old-stream-does-not-plan-the-new-one ()
  "The ending marks only the stream that carried it, never its replacement."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((old (zettel-workspace-test-host--subscribe "ws-1")))
        (funcall (plist-get old :on-push) '(:arm :ending :value nil))
        (zettel-workspace-test-host--subscribe "ws-1")
        ;; Act
        (funcall (plist-get (zettel-workspace-host-stream "ws-1") :on-close) '(:ended))
        ;; Assert
        (should (zettel-workspace-test-host--logged-p :error "elisp.host.stream-lost ws=ws-1"))))))

(defun zettel-workspace-test-host--refuse-transferred (ws)
  "Close WS's host stream the way an incumbent refuses a transferred workspace."
  (funcall (plist-get (zettel-workspace-host-stream ws) :on-close)
           (list :error (list :kind :http :code "failed_precondition" :status nil
                              :message (concat "WatchHostWorkspace closed the stream: transferring_away: "
                                               "workspace \"0123456789abcdef\" has been handed to a successor daemon")))))

(ert-deftest zettel-workspace-test-host-stream-refused-transferred-adopts-on-the-successor ()
  "A stream refused `transferring_away' adopts onto the successor.
2026-10-26: taken for a loss, it waited on a promotion the incumbent never
made, and a fresh Emacs drew every workspace severed."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-connect-open "127.0.0.1:9100")))
      (setq zettel-workspace-test-host--successor successor)
      (zettel-workspace-test-host--subscribe "ws-1")
      (setq zettel-workspace-test-host--calls nil)
      ;; Act
      (zettel-workspace-test-host--refuse-transferred "ws-1")
      ;; Assert
      (should (equal (car zettel-workspace-test-host--calls)
                     (list "AdoptHostWorkspace" successor
                           (list :workspace (zettel-workspace-test-host--ref))))))))

(ert-deftest zettel-workspace-test-host-stream-refused-transferred-resubscribes-on-the-successor ()
  "The refused workspace's stream moves to the daemon that serves it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-connect-open "127.0.0.1:9100")))
      (setq zettel-workspace-test-host--successor successor)
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Act
      (zettel-workspace-test-host--refuse-transferred "ws-1")
      ;; Assert
      (should (eq (zettel-workspace-host-conn "ws-1") successor)))))

(ert-deftest zettel-workspace-test-host-stream-refused-transferred-is-not-a-loss ()
  "The refusal is the contract's answer, recorded at INFO, never stream-lost."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100"))
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act
    (zettel-workspace-test-host--refuse-transferred "ws-1")
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.stream-refused-transferred ws=ws-1"))
    (should-not (zettel-workspace-test-host--logged-p :error "elisp.host.stream-lost"))))

(ert-deftest zettel-workspace-test-host-other-failed-precondition-close-is-still-lost ()
  "Only the two handover arms are a handover; another refusal stays a loss."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Act
      (funcall (plist-get (zettel-workspace-host-stream "ws-1") :on-close)
               (list :error (list :kind :http :code "failed_precondition" :status nil
                                  :message "WatchHostWorkspace closed the stream: closing: workspace \"0123456789abcdef\" is closing")))
      ;; Assert
      (should (zettel-workspace-test-host--logged-p :error "elisp.host.stream-lost ws=ws-1")))))

(defun zettel-workspace-test-host--refuse-not-yet-adopted (ws)
  "Close WS's host stream the way a daemon refuses a workspace it has not adopted."
  (funcall (plist-get (zettel-workspace-host-stream ws) :on-close)
           (list :error (list :kind :http :code "failed_precondition" :status nil
                              :message (concat "WatchHostWorkspace closed the stream: not_yet_adopted: "
                                               "workspace \"0123456789abcdef\" has not been adopted by this daemon yet")))))

(ert-deftest zettel-workspace-test-host-stream-refused-not-yet-adopted-adopts-on-the-primary ()
  "A stream refused not-yet-adopted adopts on the primary link, which forwards it.
On one shared address the daemon it reaches is the one adopting WS."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((primary (zettel-workspace-connect-open "127.0.0.1:9001")))
        (setq zettel-workspace-test-host--live primary)
        (zettel-workspace-test-host--subscribe "ws-1" primary)
        (setq zettel-workspace-test-host--calls nil)
        ;; Act
        (zettel-workspace-test-host--refuse-not-yet-adopted "ws-1")
        ;; Assert
        (let ((adopt (assoc "AdoptHostWorkspace" zettel-workspace-test-host--calls)))
          (should adopt)
          (should (eq (nth 1 adopt) primary)))))))

(ert-deftest zettel-workspace-test-host-stream-refused-not-yet-adopted-is-not-a-loss ()
  "A not-yet-adopted refusal is recorded at INFO, never stream-lost."
  (zettel-workspace-test-host--with-harness
    (setq zettel-workspace-test-host--live (zettel-workspace-connect-open "127.0.0.1:9001"))
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Act
      (zettel-workspace-test-host--refuse-not-yet-adopted "ws-1")
      ;; Assert
      (should (zettel-workspace-test-host--logged-p :info "elisp.host.stream-refused-not-yet-adopted ws=ws-1"))
      (should-not (zettel-workspace-test-host--logged-p :error "elisp.host.stream-lost")))))

(ert-deftest zettel-workspace-test-host-stream-refused-not-yet-adopted-adopts-on-a-standing-successor ()
  "With a successor standing, the refused workspace adopts onto it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-connect-open "127.0.0.1:9100")))
      (setq zettel-workspace-test-host--successor successor)
      (zettel-workspace-test-host--subscribe "ws-1")
      (setq zettel-workspace-test-host--calls nil)
      ;; Act
      (zettel-workspace-test-host--refuse-not-yet-adopted "ws-1")
      ;; Assert
      (should (equal (car zettel-workspace-test-host--calls)
                     (list "AdoptHostWorkspace" successor
                           (list :workspace (zettel-workspace-test-host--ref))))))))

;; A REFUSED STREAM THAT NAMES ITS DAEMON (`zettel-workspace-connect-refusal-address')
;; is followed there, as a unary refusal's `address' is.

(defun zettel-workspace-test-host--refuse-naming (ws arm address)
  "Close WS's host stream refused ARM, its end frame naming ADDRESS."
  (funcall (plist-get (zettel-workspace-host-stream ws) :on-close)
           (list :error (list :kind :http :code "failed_precondition" :status nil
                              :message (format "WatchHostWorkspace closed the stream: %s: elsewhere" arm)
                              :address address))))

(ert-deftest zettel-workspace-test-host-stream-refused-not-yet-adopted-records-the-serving-daemon ()
  "The refusal is recorded at INFO naming the daemon that serves the workspace."
  (zettel-workspace-test-host--with-harness
    (setq zettel-workspace-test-host--live (zettel-workspace-connect-open "127.0.0.1:9001"))
    (zettel-workspace-test-host--with-serving-conns
      (zettel-workspace-test-host--with-dir
        ;; Arrange
        (zettel-workspace-test-host--subscribe "ws-1")
        ;; Act
        (zettel-workspace-test-host--refuse-naming "ws-1" "not_yet_adopted" "127.0.0.1:6666")
        ;; Assert
        (should (zettel-workspace-test-host--logged-p
                 :info "elisp.host.stream-refused-not-yet-adopted ws=ws-1 serving=\"127.0.0.1:6666\""))))))

(ert-deftest zettel-workspace-test-host-stream-lost-registers-on-the-live-daemon ()
  "A lost stream re-registers the workspace on the daemon the link now names."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((dead (zettel-workspace-connect-open "127.0.0.1:61043"))
            (live (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1" dead)
        (setq zettel-workspace-test-host--live live
              zettel-workspace-test-host--calls nil)
        ;; Act
        (zettel-workspace-test-host--lose "ws-1")
        ;; Assert
        (should (equal (zettel-workspace-test-host--calls-to "RegisterWorkspace" live)
                       (list (list "RegisterWorkspace" live '(:dir "/tmp/ws-1")))))))))

(ert-deftest zettel-workspace-test-host-stream-lost-resubscribes-on-the-live-daemon ()
  "The workspace's stream and connection move to the live daemon."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((dead (zettel-workspace-connect-open "127.0.0.1:61043"))
            (live (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1" dead)
        (setq zettel-workspace-test-host--live live)
        ;; Act
        (zettel-workspace-test-host--lose "ws-1")
        ;; Assert
        (should (eq (plist-get (zettel-workspace-host-stream "ws-1") :conn) live))))))

(ert-deftest zettel-workspace-test-host-stream-lost-reloads-no-page ()
  "The page reopens its own streams at the shared address, so nothing reloads it."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((dead (zettel-workspace-connect-open "127.0.0.1:61043"))
            (live (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1" dead)
        (setq zettel-workspace-test-host--live live)
        ;; Act
        (zettel-workspace-test-host--lose "ws-1")
        ;; Assert
        (should-not (assq :reload zettel-workspace-test-host--effects))))))

(ert-deftest zettel-workspace-test-host-stream-lost-records-the-reattach-at-info ()
  "The loss is ERROR already; the reattach that answers it is INFO."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((dead (zettel-workspace-connect-open "127.0.0.1:61043"))
            (live (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1" dead)
        (setq zettel-workspace-test-host--live live)
        ;; Act
        (zettel-workspace-test-host--lose "ws-1")
        ;; Assert
        (should (zettel-workspace-test-host--logged-p
                 :info "elisp.host.reattached ws=ws-1 address=\"127.0.0.1:58175\" trigger=stream-lost"))))))

(ert-deftest zettel-workspace-test-host-stream-lost-with-no-link-sends-nothing ()
  "With no daemon reachable nothing is dialed and nothing polls."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (zettel-workspace-test-host--subscribe "ws-1")
      (setq zettel-workspace-test-host--calls nil)
      ;; Act
      (zettel-workspace-test-host--lose "ws-1")
      ;; Assert
      (should (and (null zettel-workspace-test-host--calls)
                   (null zettel-workspace-test-host--timers))))))

(ert-deftest zettel-workspace-test-host-stream-lost-with-no-link-records-the-wait ()
  "The wait for the link is on the record, at INFO."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Act
      (zettel-workspace-test-host--lose "ws-1")
      ;; Assert
      (should (zettel-workspace-test-host--logged-p
               :info "elisp.host.reattach-awaiting-link ws=ws-1 trigger=stream-lost")))))

(ert-deftest zettel-workspace-test-host-stream-lost-with-no-link-reattaches-on-link-up ()
  "The link-up edge is what re-attaches a workspace no daemon could take."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((live (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1")
        (zettel-workspace-test-host--lose "ws-1")
        (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("ws-1"))))
          ;; Act
          (zettel-workspace-host-on-link-up live))
        ;; Assert
        (should (eq (plist-get (zettel-workspace-host-stream "ws-1") :conn) live))))))

(ert-deftest zettel-workspace-test-host-stream-lost-on-a-daemon-handing-over-waits-for-the-promotion ()
  "The daemon that lost the stream is leaving: its successor's promotion
re-attaches.
Registering on a daemon that is handing over would only fail."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((leaving (zettel-workspace-connect-open "127.0.0.1:61043")))
        (zettel-workspace-test-host--subscribe "ws-1" leaving)
        (setq zettel-workspace-test-host--live leaving
              zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:58175")
              zettel-workspace-test-host--calls nil)
        ;; Act
        (zettel-workspace-test-host--lose "ws-1")
        ;; Assert
        (should (and (null zettel-workspace-test-host--calls)
                     (zettel-workspace-test-host--logged-p
                      :info "elisp.host.reattach-awaiting-promotion ws=ws-1")))))))

;; Regression, 2026-10-03: a bounce's announced stand-down ended every
;; workspace's host stream before the link's own stream, and each workspace
;; was registered on the daemon that had just said it was leaving.

(ert-deftest zettel-workspace-test-host-planned-end-on-the-departing-live-daemon-registers-nothing ()
  "A planned end while the link still names the departing daemon calls nothing."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((leaving (zettel-workspace-connect-open "127.0.0.1:61043")))
        (zettel-workspace-test-host--subscribe "ws-1" leaving)
        (setq zettel-workspace-test-host--live leaving
              zettel-workspace-test-host--calls nil)
        ;; Act
        (zettel-workspace-test-host--end-planned "ws-1")
        ;; Assert
        (should (null (zettel-workspace-test-host--calls-to "RegisterWorkspace" leaving)))))))

(ert-deftest zettel-workspace-test-host-planned-end-on-the-departing-live-daemon-records-the-wait ()
  "The wait for the link edge is on the record, at INFO."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((leaving (zettel-workspace-connect-open "127.0.0.1:61043")))
        (zettel-workspace-test-host--subscribe "ws-1" leaving)
        (setq zettel-workspace-test-host--live leaving)
        ;; Act
        (zettel-workspace-test-host--end-planned "ws-1")
        ;; Assert
        (should (zettel-workspace-test-host--logged-p
                 :info "elisp.host.reattach-awaiting-link-edge ws=ws-1 trigger=planned-ending"))))))

(ert-deftest zettel-workspace-test-host-planned-end-on-the-departing-live-daemon-reattaches-on-link-up ()
  "The link-up edge onto the next daemon re-attaches the waiting workspace."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((leaving (zettel-workspace-connect-open "127.0.0.1:61043"))
            (next (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1" leaving)
        (setq zettel-workspace-test-host--live leaving)
        (zettel-workspace-test-host--end-planned "ws-1")
        (setq zettel-workspace-test-host--live next)
        (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("ws-1"))))
          ;; Act
          (zettel-workspace-host-on-link-up next))
        ;; Assert
        (should (eq (plist-get (zettel-workspace-host-stream "ws-1") :conn) next))))))

(ert-deftest zettel-workspace-test-host-stream-lost-on-a-live-daemon-that-announced-its-ending-waits ()
  "A loss on a daemon whose link carried the ending waits for the link edge too."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((leaving (zettel-workspace-connect-open "127.0.0.1:61043")))
        (zettel-workspace-test-host--subscribe "ws-1" leaving)
        (setq zettel-workspace-test-host--live leaving
              zettel-workspace-test-host--ending leaving
              zettel-workspace-test-host--calls nil)
        ;; Act
        (zettel-workspace-test-host--lose "ws-1")
        ;; Assert
        (should (null (zettel-workspace-test-host--calls-to "RegisterWorkspace" leaving)))))))

(ert-deftest zettel-workspace-test-host-stream-lost-on-a-live-daemon-that-said-nothing-still-registers ()
  "A loss on a live daemon that announced no ending is walked onto it at once."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((live (zettel-workspace-connect-open "127.0.0.1:61043")))
        (zettel-workspace-test-host--subscribe "ws-1" live)
        (setq zettel-workspace-test-host--live live
              zettel-workspace-test-host--calls nil)
        ;; Act
        (zettel-workspace-test-host--lose "ws-1")
        ;; Assert
        (should (zettel-workspace-test-host--calls-to "RegisterWorkspace" live))))))

(ert-deftest zettel-workspace-test-host-stale-stream-close-keeps-the-standing-stream ()
  "A close of a stream the workspace already left does not drop the one standing."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let* ((old (zettel-workspace-test-host--subscribe "ws-1"))
             (standing (zettel-workspace-test-host--subscribe
                        "ws-1" (zettel-workspace-connect-open "127.0.0.1:58175"))))
        ;; Act
        (funcall (plist-get old :on-close) '(:ended))
        ;; Assert
        (should (eq (zettel-workspace-host-stream "ws-1") standing))))))

(ert-deftest zettel-workspace-test-host-call-on-a-dead-connection-goes-to-the-live-daemon ()
  "A call whose connection is closed goes to the daemon that serves Emacs now."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((dead (zettel-workspace-connect-open "127.0.0.1:61043"))
            (live (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1" dead)
        (zettel-workspace-connect-close dead)
        (setq zettel-workspace-test-host--live live
              zettel-workspace-test-host--calls nil)
        ;; Act
        (zettel-workspace-host-select "ws-1")
        ;; Assert
        (should (zettel-workspace-test-host--calls-to "SelectWorkspace" live))))))

(ert-deftest zettel-workspace-test-host-call-on-a-dead-connection-never-reaches-the-dead-address ()
  "Nothing more is sent to an address whose connection is known dead."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((dead (zettel-workspace-connect-open "127.0.0.1:61043"))
            (live (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1" dead)
        (zettel-workspace-connect-close dead)
        (setq zettel-workspace-test-host--live live
              zettel-workspace-test-host--calls nil)
        ;; Act
        (zettel-workspace-host-report-interaction "ws-1" :composer-typed)
        ;; Assert
        (should (null (seq-filter (lambda (call) (eq (nth 1 call) dead))
                                  zettel-workspace-test-host--calls)))))))

(ert-deftest zettel-workspace-test-host-call-on-a-dead-connection-reattaches-the-workspace ()
  "Finding the connection dead re-attaches the workspace, stream and all."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((dead (zettel-workspace-connect-open "127.0.0.1:61043"))
            (live (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1" dead)
        (zettel-workspace-connect-close dead)
        (setq zettel-workspace-test-host--live live)
        ;; Act
        (zettel-workspace-host-select "ws-1")
        ;; Assert
        (should (zettel-workspace-test-host--logged-p
                 :info "elisp.host.reattached ws=ws-1 address=\"127.0.0.1:58175\" trigger=dead-connection"))))))

(ert-deftest zettel-workspace-test-host-call-on-a-dead-connection-with-no-link-sends-nothing ()
  "With no daemon reachable the call has no connection and is not sent."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((dead (zettel-workspace-connect-open "127.0.0.1:61043")))
        (zettel-workspace-test-host--subscribe "ws-1" dead)
        (zettel-workspace-connect-close dead)
        (setq zettel-workspace-test-host--calls nil)
        ;; Act
        (zettel-workspace-host-select "ws-1")
        ;; Assert
        (should (null zettel-workspace-test-host--calls))))))

(ert-deftest zettel-workspace-test-host-promotion-reattaches-a-workspace-left-on-the-old-daemon ()
  "A workspace the old daemon never transferred is walked onto the successor."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((old (zettel-workspace-connect-open "127.0.0.1:61043"))
            (new (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1" old)
        ;; Act
        (zettel-workspace-host-on-link-promote old new)
        ;; Assert
        (should (eq (plist-get (zettel-workspace-host-stream "ws-1") :conn) new))))))

(ert-deftest zettel-workspace-test-host-promotion-reattaches-a-detached-workspace ()
  "A workspace that lost its daemon while waiting for the promotion is walked too."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((old (zettel-workspace-connect-open "127.0.0.1:61043"))
            (new (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1" (zettel-workspace-connect-open "127.0.0.1:50000"))
        (zettel-workspace-test-host--lose "ws-1")
        ;; Act
        (zettel-workspace-host-on-link-promote old new)
        ;; Assert
        (should (eq (plist-get (zettel-workspace-host-stream "ws-1") :conn) new))))))

(ert-deftest zettel-workspace-test-host-promotion-leaves-an-adopted-workspace-alone ()
  "A workspace already adopted onto the successor has nothing to rebuild."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((old (zettel-workspace-connect-open "127.0.0.1:61043"))
            (new (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1" new)
        (setq zettel-workspace-test-host--calls nil)
        ;; Act
        (zettel-workspace-host-on-link-promote old new)
        ;; Assert
        (should (null zettel-workspace-test-host--calls))))))

(ert-deftest zettel-workspace-test-host-promotion-is-on-the-promote-hook ()
  "The promotion edge reaches host.el through daemon-link's promote seam."
  ;; Arrange / Act / Assert
  (should (memq #'zettel-workspace-host-on-link-promote
                (default-value 'zettel-workspace-link-promote-functions))))

(ert-deftest zettel-workspace-test-host-transfer-notice-and-stream-loss-share-one-reattach-path ()
  "The transfer notice and a lost stream walk the SAME function, by claim."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-connect-open "127.0.0.1:9100"))
          (walks nil))
      (zettel-workspace-test-host--subscribe "ws-1")
      (setq zettel-workspace-test-host--successor successor
            zettel-workspace-test-host--live successor)
      (cl-letf (((symbol-function 'zettel-workspace-host--reattach)
                 (lambda (_ws _new claim trigger &rest _)
                   (push (list claim trigger) walks))))
        ;; Act
        (zettel-workspace-test-host--push "ws-1" '(:arm :transferred :value nil))
        (setq zettel-workspace-test-host--successor nil)
        (zettel-workspace-test-host--lose "ws-1"))
      ;; Assert
      (should (equal (reverse walks)
                     '((:adopt "transferred") (:register "stream-lost")))))))

(ert-deftest zettel-workspace-test-host-superseded-reattach-answer-is-dropped ()
  "A walk's late answer never moves the workspace back behind a newer walk."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((first (zettel-workspace-connect-open "127.0.0.1:61043"))
            (second (zettel-workspace-connect-open "127.0.0.1:58175"))
            (answers nil)
            (success (list :arm :success
                           :value (list :workspace (zettel-workspace-test-host--ref)))))
        (cl-letf (((symbol-function 'zettel-workspace-rpc-register-workspace)
                   (lambda (_conn _request &rest keys)
                     (push (plist-get keys :on-response) answers))))
          (zettel-workspace-host--reattach "ws-1" first :register "stream-lost")
          (zettel-workspace-host--reattach "ws-1" second :register "promotion"))
        ;; Act
        (funcall (car answers) success)
        (funcall (cadr answers) success)
        ;; Assert
        (should (eq (zettel-workspace-host--recorded-conn "ws-1") second))))))

(ert-deftest zettel-workspace-test-host-reattach-register-refusal-leaves-the-workspace-detached ()
  "A daemon that will not register the workspace leaves it for the next edge."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((dead (zettel-workspace-connect-open "127.0.0.1:61043"))
            (live (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1" dead)
        (setq zettel-workspace-test-host--live live
              zettel-workspace-test-host--register-answer
              (list :response (list :arm :error :value (list :message "no"))))
        ;; Act
        (zettel-workspace-test-host--lose "ws-1")
        ;; Assert
        (should (and (plist-get (zettel-workspace-host--entry "ws-1") :detached)
                     (zettel-workspace-test-host--logged-p
                      :error "elisp.host.stream-lost-register-failed ws=ws-1")))))))

(ert-deftest zettel-workspace-test-host-reattach-runs-the-reattached-hook ()
  "The end of the walk tells the consumers that held work for the workspace."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((live (zettel-workspace-connect-open "127.0.0.1:58175"))
            (told nil))
        (zettel-workspace-test-host--subscribe "ws-1")
        (setq zettel-workspace-test-host--live live)
        (let ((zettel-workspace-host-reattached-functions
               (list (lambda (ws) (push ws told)))))
          ;; Act
          (zettel-workspace-test-host--lose "ws-1"))
        ;; Assert
        (should (equal told '("ws-1")))))))

;; Regression, 2026-10-22: a handover's adopt had already moved the
;; workspace onto the successor when the old daemon's stream ended planned,
;; and the ending registered it back on the daemon that was leaving.

(ert-deftest zettel-workspace-test-host-adopting-p-answers-by-the-walk-in-flight ()
  "Only an adopt walk still waiting on its answer counts as adopting."
  (dolist (case '((:adopt . t) (:register . nil) (nil . nil)))
    (zettel-workspace-test-host--with-harness
      (cl-letf (((symbol-function 'zettel-workspace-host--adopt-onto) #'ignore)
                ((symbol-function 'zettel-workspace-host--register-onto) #'ignore))
        ;; Arrange
        (let ((successor (zettel-workspace-connect-open "127.0.0.1:58175")))
          (when (car case)
            (zettel-workspace-host--reattach "ws-1" successor (car case) "transferred"))
          ;; Act / Assert
          (should (eq (cdr case) (and (zettel-workspace-host-adopting-p "ws-1") t))))))))

(ert-deftest zettel-workspace-test-host-adopting-p-ends-with-the-reattach ()
  "A finished reattach leaves the workspace adopting no longer."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((leaving (zettel-workspace-connect-open "127.0.0.1:61043"))
            (successor (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1" leaving)
        (cl-letf (((symbol-function 'zettel-workspace-host--adopt-onto) #'ignore))
          (zettel-workspace-host--reattach "ws-1" successor :adopt "transferred"))
        ;; Act
        (zettel-workspace-host--reattached "ws-1" successor (zettel-workspace-host-ref "ws-1") "transferred")
        ;; Assert
        (should-not (zettel-workspace-host-adopting-p "ws-1"))))))

;; Which pages an attached successor's rendezvous awaits: those of the
;; workspaces not yet adopted onto it (2026-11-10: every page was held
;; while any successor was attached).

(ert-deftest zettel-workspace-test-host-handover-awaits-no-page-without-a-successor ()
  "With no successor attached no rendezvous awaits any page."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    ;; Act / Assert
    (should-not (zettel-workspace-host-handover-awaits-page-p "ws-1"))))

(ert-deftest zettel-workspace-test-host-handover-awaits-the-page-of-a-workspace-on-the-incumbent ()
  "A workspace still standing on the outgoing daemon has its page awaited."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1" (zettel-workspace-connect-open "127.0.0.1:61043"))
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:58175"))
    ;; Act / Assert
    (should (zettel-workspace-host-handover-awaits-page-p "ws-1"))))

(ert-deftest zettel-workspace-test-host-handover-awaits-the-page-of-an-adopt-in-flight ()
  "A workspace whose adopt onto the successor is unanswered has its page awaited."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-connect-open "127.0.0.1:58175")))
      (zettel-workspace-test-host--subscribe "ws-1" (zettel-workspace-connect-open "127.0.0.1:61043"))
      (setq zettel-workspace-test-host--successor successor)
      (zettel-workspace-host--put "ws-1" :conn successor)
      (cl-letf (((symbol-function 'zettel-workspace-host--adopt-onto) #'ignore))
        (zettel-workspace-host--reattach "ws-1" successor :adopt "transferred"))
      ;; Act / Assert
      (should (zettel-workspace-host-handover-awaits-page-p "ws-1")))))

(ert-deftest zettel-workspace-test-host-handover-awaits-the-page-of-an-adopt-pending-acceptance ()
  "A transfer waiting for the successor\='s acceptance has its page awaited."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-connect-open "127.0.0.1:58175")))
      (zettel-workspace-test-host--subscribe "ws-1" successor)
      (setq zettel-workspace-test-host--successor successor)
      (zettel-workspace-host--put "ws-1" :adopt-pending t)
      ;; Act / Assert
      (should (zettel-workspace-host-handover-awaits-page-p "ws-1")))))

(ert-deftest zettel-workspace-test-host-handover-awaits-no-page-of-an-adopted-workspace ()
  "A workspace adopted onto the successor has had its rendezvous."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-connect-open "127.0.0.1:58175")))
      (zettel-workspace-test-host--subscribe "ws-1" successor)
      (setq zettel-workspace-test-host--successor successor)
      ;; Act / Assert
      (should-not (zettel-workspace-host-handover-awaits-page-p "ws-1")))))

(ert-deftest zettel-workspace-test-host-planned-end-during-an-adopt-registers-nothing ()
  "A planned end while an adopt onto the successor is in flight calls nothing."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((leaving (zettel-workspace-connect-open "127.0.0.1:61043"))
            (successor (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1" leaving)
        (setq zettel-workspace-test-host--live leaving
              zettel-workspace-test-host--successor successor)
        (zettel-workspace-host--put "ws-1" :conn successor)
        (zettel-workspace-host--put "ws-1" :reattach (list :token 'adopt :conn successor :trigger "transferred"))
        (setq zettel-workspace-test-host--calls nil)
        ;; Act
        (zettel-workspace-test-host--end-planned "ws-1")
        ;; Assert
        (should (null (zettel-workspace-test-host--calls-to "RegisterWorkspace" leaving)))))))

(ert-deftest zettel-workspace-test-host-planned-end-during-an-adopt-records-the-walk-in-flight ()
  "The ending is answered by the walk already in flight, on the record."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((leaving (zettel-workspace-connect-open "127.0.0.1:61043"))
            (successor (zettel-workspace-connect-open "127.0.0.1:58175")))
        (zettel-workspace-test-host--subscribe "ws-1" leaving)
        (setq zettel-workspace-test-host--live leaving
              zettel-workspace-test-host--successor successor)
        (zettel-workspace-host--put "ws-1" :conn successor)
        (zettel-workspace-host--put "ws-1" :reattach (list :token 'adopt :conn successor :trigger "transferred"))
        ;; Act
        (zettel-workspace-test-host--end-planned "ws-1")
        ;; Assert
        (should (zettel-workspace-test-host--logged-p
                 :log "elisp.host.reattach-in-flight ws=ws-1 trigger=planned-ending"))))))

(ert-deftest zettel-workspace-test-host-reattach-in-flight-is-not-walked-twice ()
  "A second loss found while a walk onto the live daemon is in flight sends
nothing."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((dead (zettel-workspace-connect-open "127.0.0.1:61043"))
            (live (zettel-workspace-connect-open "127.0.0.1:58175"))
            (registers 0))
        (zettel-workspace-test-host--subscribe "ws-1" dead)
        (zettel-workspace-connect-close dead)
        (setq zettel-workspace-test-host--live live)
        (cl-letf (((symbol-function 'zettel-workspace-rpc-register-workspace)
                   (lambda (&rest _) (setq registers (1+ registers)))))
          ;; Act
          (zettel-workspace-host-select "ws-1")
          (zettel-workspace-host-report-interaction "ws-1" :composer-typed))
        ;; Assert
        (should (= registers 1))))))

;;;; ---- Downtime of the viewed workspace across a daemon change ----

(defmacro zettel-workspace-test-host--with-downtime-calls (now &rest body)
  "Run BODY with the clock at NOW ms and every reported latency in `reported',
newest first.
The webhost answers the instant the clock reads when the walk begins."
  (declare (indent 1))
  `(let ((reported nil)
         (clock ,now))
     (cl-letf (((symbol-function 'zettel-workspace-webhost-downtime-start)
                (lambda (_ws) clock))
               ((symbol-function 'zettel-workspace--now-unix-ms) (lambda () clock))
               ((symbol-function 'zettel-workspace-latency-report-editor)
                (lambda (kind seconds) (push (list kind seconds) reported))))
       ,@body)))

(defun zettel-workspace-test-host--walk-downtime (ws)
  "The downtime start WS\='s walk in flight carries, or nil."
  (plist-get (plist-get (zettel-workspace-host--entry ws) :reattach) :downtime-ms))

(ert-deftest zettel-workspace-test-host-a-walk-of-a-workspace-that-stood-on-a-daemon-carries-its-downtime-start ()
  "THE START OF `viewed_downtime': a workspace with a recorded daemon begins a
walk."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-downtime-calls 1000
      ;; Arrange
      (zettel-workspace-test-host--subscribe "ws-1")
      ;; Act
      (zettel-workspace-host--begin-walk "ws-1" (zettel-workspace-connect-open "127.0.0.1:9100") :register "test")
      ;; Assert
      (should (= 1000 (zettel-workspace-test-host--walk-downtime "ws-1"))))))

(ert-deftest zettel-workspace-test-host-a-first-attachment-carries-no-downtime-start ()
  "A workspace with no recorded daemon was never served, so its first walk is no
outage."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-downtime-calls 1000
      ;; Act
      (zettel-workspace-host--begin-walk "ws-1" (zettel-workspace-connect-open "127.0.0.1:9100") :register "link-up")
      ;; Assert
      (should (null (zettel-workspace-test-host--walk-downtime "ws-1"))))))

(ert-deftest zettel-workspace-test-host-a-newer-walk-of-one-outage-keeps-the-first-start ()
  "The outage's first instant stands when a second walk supersedes the first."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-downtime-calls 1000
      ;; Arrange
      (zettel-workspace-test-host--subscribe "ws-1")
      (zettel-workspace-host--begin-walk "ws-1" (zettel-workspace-connect-open "127.0.0.1:9100") :register "first")
      (setq clock 1450)
      ;; Act
      (zettel-workspace-host--begin-walk "ws-1" (zettel-workspace-connect-open "127.0.0.1:9101") :register "second")
      ;; Assert
      (should (= 1000 (zettel-workspace-test-host--walk-downtime "ws-1"))))))

(ert-deftest zettel-workspace-test-host-a-walk-gives-its-start-up-once ()
  "A load takes the start, and a second load of the same walk finds none."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-downtime-calls 1000
      ;; Arrange
      (zettel-workspace-test-host--subscribe "ws-1")
      (zettel-workspace-host--begin-walk "ws-1" (zettel-workspace-connect-open "127.0.0.1:9100") :register "test")
      ;; Act
      (let ((first (zettel-workspace-host-take-downtime "ws-1"))
            (second (zettel-workspace-host-take-downtime "ws-1")))
        ;; Assert
        (should (= 1000 first))
        (should (null second))))))

(ert-deftest zettel-workspace-test-host-a-stale-start-of-an-ended-walk-never-reaches-a-later-load ()
  "A walk that ended with no landing takes its start with it: a later load finds
nothing."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-downtime-calls 1000
      ;; Arrange
      (zettel-workspace-test-host--subscribe "ws-1")
      (zettel-workspace-host--begin-walk "ws-1" (zettel-workspace-connect-open "127.0.0.1:9100") :register "dead-connection")
      (zettel-workspace-host--put "ws-1" :reattach nil)
      (setq clock 5000000)
      ;; Act
      (let ((taken (zettel-workspace-host-take-downtime "ws-1")))
        ;; Assert
        (should (null taken))
        (should (null reported))))))

(ert-deftest zettel-workspace-test-host-a-register-walk-that-lands-with-no-load-measures-its-own-outage ()
  "THE SECOND END: the stream came back with the page kept, so Emacs measures it."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      (zettel-workspace-test-host--with-downtime-calls 1000
        ;; Arrange
        (zettel-workspace-test-host--subscribe "ws-1" (zettel-workspace-connect-open "127.0.0.1:61043"))
        (setq zettel-workspace-test-host--live (zettel-workspace-connect-open "127.0.0.1:58175"))
        (cl-letf (((symbol-function 'zettel-workspace-host--reattached)
                   (lambda (&rest _) (setq clock 1400))))
          ;; Act
          (zettel-workspace-test-host--end-planned "ws-1"))
        ;; Assert
        (should (equal reported '((:viewed-reattach 0.4))))
        (should (zettel-workspace-test-host--logged-p
                 :info "elisp.host.downtime-measured ws=ws-1"))))))

(ert-deftest zettel-workspace-test-host-an-adopt-whose-landing-loads-the-page-leaves-the-measure-to-the-page ()
  "THE FIRST END: a load during the landing takes the start, so Emacs reports
nothing."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-downtime-calls 1000
      ;; Arrange
      (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100"))
      (zettel-workspace-test-host--subscribe "ws-1")
      (let ((taken nil))
        (cl-letf (((symbol-value 'zettel-workspace-host-reattached-functions)
                   (list (lambda (ws) (setq taken (zettel-workspace-host-take-downtime ws))))))
          ;; Act
          (zettel-workspace-test-host--push "ws-1" '(:arm :transferred :value nil)))
        ;; Assert
        (should (= 1000 taken))
        (should (null reported))))))

(ert-deftest zettel-workspace-test-host-an-adopt-that-lands-with-no-load-measures-its-outage ()
  "An adopt landing whose reattach loads no page is measured by Emacs."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-downtime-calls 1000
      ;; Arrange
      (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100"))
      (zettel-workspace-test-host--subscribe "ws-1")
      (cl-letf (((symbol-function 'zettel-workspace-host--reattached)
                 (lambda (&rest _) (setq clock 13200))))
        ;; Act
        (zettel-workspace-test-host--push "ws-1" '(:arm :transferred :value nil)))
      ;; Assert
      (should (equal reported '((:viewed-reattach 12.2)))))))

(ert-deftest zettel-workspace-test-host-a-register-walk-that-fails-reports-nothing-and-leaves-no-start ()
  "A refused registration is logged at ERROR, and its start dies with its walk."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      (zettel-workspace-test-host--with-downtime-calls 1000
        ;; Arrange
        (zettel-workspace-test-host--subscribe "ws-1" (zettel-workspace-connect-open "127.0.0.1:61043"))
        (setq zettel-workspace-test-host--live (zettel-workspace-connect-open "127.0.0.1:58175")
              zettel-workspace-test-host--register-answer
              (list :response (list :arm :error :value (list :message "no"))))
        ;; Act
        (zettel-workspace-test-host--lose "ws-1")
        ;; Assert
        (should (null reported))
        (should (null (zettel-workspace-test-host--walk-downtime "ws-1")))
        (should (zettel-workspace-test-host--logged-p
                 :error "elisp.host.stream-lost-register-failed ws=ws-1"))))))

(provide 'test-host)

;;; test-host.el ends here

;;;; ---- zettel-workspace-host-conn-or-primary ----

(ert-deftest zettel-workspace-test-host-conn-or-primary-prefers-the-workspace-conn ()
  "A workspace with its own serving connection is addressed on it."
  (cl-letf (((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) 'ws-conn))
            ((symbol-function 'zettel-workspace-link-primary) (lambda () 'primary)))
    (should (eq (zettel-workspace-host-conn-or-primary "ws-1") 'ws-conn))))

(ert-deftest zettel-workspace-test-host-conn-or-primary-falls-to-the-primary-link ()
  "A workspace with no serving connection yet is addressed on the primary link."
  (cl-letf (((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) nil))
            ((symbol-function 'zettel-workspace-link-primary) (lambda () 'primary)))
    (should (eq (zettel-workspace-host-conn-or-primary "ws-1") 'primary))))

(ert-deftest zettel-workspace-test-host-conn-or-primary-addresses-no-workspace-on-the-primary ()
  "A nil workspace never asks for a workspace connection."
  (cl-letf (((symbol-function 'zettel-workspace-host-conn)
             (lambda (ws) (error "asked for the connection of %S" ws)))
            ((symbol-function 'zettel-workspace-link-primary) (lambda () 'primary)))
    (should (eq (zettel-workspace-host-conn-or-primary nil) 'primary))))

(ert-deftest zettel-workspace-test-host-conn-or-primary-is-nil-with-no-link ()
  "Nil when neither a workspace connection nor a primary link stands."
  (cl-letf (((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) nil))
            ((symbol-function 'zettel-workspace-link-primary) (lambda () nil)))
    (should-not (zettel-workspace-host-conn-or-primary "ws-1"))))

;;;; ---- A switch request moves the frame at once ----

(defmacro zettel-workspace-test-host--moving (shown tabbed &rest body)
  "Run BODY with SHOWN on screen, the workspaces in TABBED having tabs, and
every frame move recorded in `moved'."
  (declare (indent 2))
  `(let ((moved nil))
     (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () ,shown))
               ((symbol-function 'zettel-workspace-open-tabs-holds-p) (lambda (_id) nil))
               ((symbol-function 'zettel-workspace--ws-by-ref-id)
                (lambda (id) (cl-find-if (lambda (ws) (equal (format "ws-id-%s" (substring ws 3)) id)) ,tabbed)))
               ((symbol-function 'zettel-workspace-roster-move-frame) (lambda (ws) (push ws moved)))
               ((symbol-function 'zettel-workspace-webhost-has-page-p) (lambda (_ws) t))
               ((symbol-function 'zettel-workspace-webhost-show) (lambda (ws) (push (list :shown ws) moved)))
               ((symbol-function 'zettel-workspace--frontend-fit-webviews) (lambda (&rest _) (push :fitted moved))))
       ,@body)))

(ert-deftest zettel-workspace-test-host-a-switch-request-moves-the-frame-at-once ()
  "The frame moves on the request, before the daemon answers: the roster's
follow came some 50ms later (2026-10-15 switch-bench)."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-test-host--moving "ws-1" '("ws-1" "ws-2")
      ;; Act
      (zettel-workspace-host-request-switch "ws-2" 'cycle)
      ;; Assert: the frame moves, the webview takes the size its window now
      ;; has, and only then is the page shown, so WebKit paints it once at
      ;; that size (2026-10-16: the page painted at the old height first).
      (should (equal (reverse moved) '("ws-2" :fitted (:shown "ws-2"))))
      (should (equal (zettel-workspace-test-host--selected-ids) '("ws-id-2"))))))

(ert-deftest zettel-workspace-test-host-a-switch-request-the-frame-cannot-show-shows-no-page ()
  "A move the roster's move site could not make shows no page and fits nothing:
the move site already rolled the selection back."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-test-host--moving "ws-1" '("ws-1" "ws-2")
      (cl-letf (((symbol-function 'zettel-workspace-roster-move-frame) (lambda (_ws) nil)))
        ;; Act
        (zettel-workspace-host-request-switch "ws-2" 'cycle)
        ;; Assert
        (should-not moved)
        (should (zettel-workspace-test-host--logged-p
                 :info "elisp.host.move-on-request ws=ws-2 decision=unshowable from=ws-1"))))))

(ert-deftest zettel-workspace-test-host-a-switch-request-with-no-page-moves-the-frame-alone ()
  "A workspace whose page the host does not hold yet moves the frame; the
switch pass shows its page once it is made."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-test-host--moving "ws-1" '("ws-1" "ws-2")
      (cl-letf (((symbol-function 'zettel-workspace-webhost-has-page-p) (lambda (_ws) nil)))
        ;; Act
        (zettel-workspace-host-request-switch "ws-2" 'cycle)
        ;; Assert
        (should (equal (reverse moved) '("ws-2" :fitted)))
        (should (zettel-workspace-test-host--logged-p
                 :info "elisp.host.move-on-request ws=ws-2 decision=moved from=ws-1 page=none"))))))

(ert-deftest zettel-workspace-test-host-a-moved-request-records-its-timing-and-collections ()
  "The moved record carries the time since the request, the move's own time,
and the collections the move ran, so a slow switch names what spent it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-test-host--moving "ws-1" '("ws-1" "ws-2")
      (cl-letf (((symbol-function 'zettel-workspace-roster-move-frame)
                 (lambda (ws) (push ws moved) (garbage-collect))))
        ;; Act
        (zettel-workspace-host-request-switch "ws-2" 'cycle)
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
                 zettel-workspace-test-host--logs))))))

(ert-deftest zettel-workspace-test-host-a-switch-request-moves-on-every-press ()
  "Every press moves the frame, though only the first select is on the wire."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-test-host--moving "ws-1" '("ws-1" "ws-2" "ws-3")
      ;; Act
      (zettel-workspace-host-request-switch "ws-2" 'cycle)
      (zettel-workspace-host-request-switch "ws-3" 'cycle)
      ;; Assert
      (should (equal (reverse moved) '("ws-2" :fitted (:shown "ws-2") "ws-3" :fitted (:shown "ws-3")))))))

(ert-deftest zettel-workspace-test-host-a-switch-request-to-a-workspace-with-no-tab-moves-nothing ()
  "A workspace with no tab yet is landed on by the roster's follow once its
tab opens, never here."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-test-host--moving "ws-1" '("ws-1")
      ;; Act
      (zettel-workspace-host-request-switch "ws-2" 'cycle)
      ;; Assert
      (should (null moved))
      (should (zettel-workspace-test-host--logged-p
               :info "elisp.host.move-on-request ws=ws-2 decision=no-tab-yet")))))

(ert-deftest zettel-workspace-test-host-a-switch-request-to-the-shown-workspace-moves-nothing ()
  "Asking for the workspace on screen moves nothing."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-test-host--moving "ws-2" '("ws-1" "ws-2")
      ;; Act
      (zettel-workspace-host-request-switch "ws-2" 'cycle)
      ;; Assert
      (should (null moved)))))


;;;; ---- An answered selection awaits the roster that carries it ----

(ert-deftest zettel-workspace-test-host-an-answered-selection-stays-pending-until-its-roster ()
  "The answer names the roster revision the selection is in; until Emacs
holds that roster the selection stays pending, so a roster from before it
is deferred rather than followed back (2026-10-16)."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe-three)
    (zettel-workspace-host-select "ws-2")
    ;; Act
    (zettel-workspace-test-host--answer-held '(:arm :success :value (:roster-revision 7)))
    ;; Assert
    (should (equal zettel-workspace-host--confirming (cons (zettel-workspace-host-ref "ws-2") 7)))
    (should (equal (zettel-workspace-host-pending-selection) "ws-2"))))

(ert-deftest zettel-workspace-test-host-release-confirmed-waits-for-the-revision ()
  "A roster before the answered revision keeps the selection pending; one
at it or after releases it."
  (dolist (case '((6 . ((:id "ws-id-2" :dir "/tmp/ws-2") . 7)) (7 . nil) (9 . nil)))
    (zettel-workspace-test-host--with-harness
      ;; Arrange
      (setq zettel-workspace-host--confirming (cons '(:id "ws-id-2" :dir "/tmp/ws-2") 7))
      ;; Act
      (zettel-workspace-host-release-confirmed (car case))
      ;; Assert
      (should (equal zettel-workspace-host--confirming (cdr case))))))

(ert-deftest zettel-workspace-test-host-forget-confirming-ends-the-wait-and-says-why ()
  "A closed roster stream ends the wait: the next daemon's revisions start
afresh."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-host--confirming (cons '(:id "ws-id-2" :dir "/tmp/ws-2") 7))
    ;; Act
    (zettel-workspace-host-forget-confirming "the roster stream closed")
    ;; Assert
    (should (null zettel-workspace-host--confirming))
    (should (zettel-workspace-test-host--logged-p
             :info "elisp.host.select-unconfirmed id=ws-id-2 awaited=7 reason=the roster stream closed"))))

(ert-deftest zettel-workspace-test-host-standing-ask-is-read-off-the-push ()
  "The standing ask is the last push's `ask', nil when none stands."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (let ((ask '(:row (:value "row-p") :kind (:arm :permission :value (:standing-offered nil)))))
      (zettel-workspace-test-host--push
       "ws-1" (list :arm :host :value (append (zettel-workspace-test-host--live) (list :ask ask))))
      ;; Act / Assert
      (should (equal (zettel-workspace-host-standing-ask "ws-1") ask)))
    (zettel-workspace-test-host--push "ws-1" (list :arm :host :value (zettel-workspace-test-host--live)))
    (should-not (zettel-workspace-host-standing-ask "ws-1"))))

(ert-deftest zettel-workspace-test-host-standing-ask-is-nil-before-any-push ()
  "Before the first push no ask is known to stand."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--subscribe "ws-1")
    (should-not (zettel-workspace-host-standing-ask "ws-1"))))

;; A re-registration onto the incumbent that FAILS after the successor was
;; promoted: the promotion edge has already run, so the walk goes at once
;; onto the live daemon (2026-11-06, `main (explanation-engine)' severed 20
;; minutes, then by a `not_yet_adopted' re-registration; that refusal now
;; adopts instead, and every walk that registers, a lost stream's here,
;; keeps the rule).

(defmacro zettel-workspace-test-host--with-incumbent-register-held (&rest body)
  "Run BODY after WS ws-1\='s re-registration on the incumbent is sent, unanswered.
The incumbent is the primary link when the refusal arrives, as it is when a
walk begins.  Binds `live', the connection to the daemon serving Emacs after
the walk began, which BODY makes the stubbed links answer."
  (declare (indent 0))
  `(zettel-workspace-test-host--with-harness
     (zettel-workspace-test-host--with-serving-conns
       (zettel-workspace-test-host--with-dir
         (let ((live (zettel-workspace-connect-open "127.0.0.1:9100")))
           (zettel-workspace-test-host--subscribe "ws-1")
           (setq zettel-workspace-test-host--live (zettel-workspace-connect-open "127.0.0.1:9000"))
           (setq zettel-workspace-test-host--register-answer '(:held))
           (zettel-workspace-host--reattach "ws-1" zettel-workspace-test-host--live :register "stream-lost")
           (setq zettel-workspace-test-host--register-answer
                 (list :response (list :arm :success
                                       :value (list :workspace (zettel-workspace-test-host--ref)))))
           ,@body)))))

(defun zettel-workspace-test-host--fail-held-register ()
  "Fail the oldest held call in transport."
  (let ((call (pop zettel-workspace-test-host--held)))
    (funcall (cdr call) (list :kind :transport :message "connection refused"))))

(ert-deftest zettel-workspace-test-host-register-failed-after-a-promotion-walks-onto-the-live-daemon ()
  "A walk that failed after a promotion passed registers at once on the live
daemon."
  (zettel-workspace-test-host--with-incumbent-register-held
    ;; Arrange
    (setq zettel-workspace-test-host--live live
          zettel-workspace-test-host--promotions 1)
    ;; Act
    (zettel-workspace-test-host--fail-held-register)
    ;; Assert
    (should (eq live (zettel-workspace-host-conn "ws-1")))))

(ert-deftest zettel-workspace-test-host-register-failed-after-a-promotion-leaves-nothing-detached ()
  "The walk onto the live daemon finishes, so the workspace is no longer detached."
  (zettel-workspace-test-host--with-incumbent-register-held
    ;; Arrange
    (setq zettel-workspace-test-host--live live
          zettel-workspace-test-host--promotions 1)
    ;; Act
    (zettel-workspace-test-host--fail-held-register)
    ;; Assert
    (should-not (zettel-workspace-host-detached-p "ws-1"))))

(ert-deftest zettel-workspace-test-host-register-failed-after-a-promotion-is-recorded ()
  "The immediate walk is recorded with the epochs it read."
  (zettel-workspace-test-host--with-incumbent-register-held
    ;; Arrange
    (setq zettel-workspace-test-host--live live
          zettel-workspace-test-host--promotions 1)
    ;; Act
    (zettel-workspace-test-host--fail-held-register)
    ;; Assert
    (should (zettel-workspace-test-host--logged-p
             :info "elisp.host.reattach-after-promotion ws=ws-1 trigger=stream-lost promotions=0..1"))))

(ert-deftest zettel-workspace-test-host-register-failed-with-no-promotion-only-arms-the-edges ()
  "A walk that failed with no promotion since it began waits for its edges."
  (zettel-workspace-test-host--with-incumbent-register-held
    ;; Arrange
    (setq zettel-workspace-test-host--live live
          zettel-workspace-test-host--calls nil)
    ;; Act
    (zettel-workspace-test-host--fail-held-register)
    ;; Assert
    (should (null (zettel-workspace-test-host--calls-to "RegisterWorkspace" live)))
    (should (zettel-workspace-test-host--logged-p
             :info "elisp.host.reattach-armed ws=ws-1 trigger=stream-lost edges=link-up,promotion,select"))))

(ert-deftest zettel-workspace-test-host-register-failed-after-a-promotion-with-no-link-awaits-it ()
  "With no live daemon after the promotion, the walk waits for the link-up edge."
  (zettel-workspace-test-host--with-incumbent-register-held
    ;; Arrange
    (setq zettel-workspace-test-host--live nil
          zettel-workspace-test-host--promotions 1)
    ;; Act
    (zettel-workspace-test-host--fail-held-register)
    ;; Assert
    (should (zettel-workspace-host-detached-p "ws-1"))
    (should (zettel-workspace-test-host--logged-p
             :info "elisp.host.reattach-awaiting-link ws=ws-1 trigger=promotion-passed"))))

(ert-deftest zettel-workspace-test-host-a-walk-without-a-promotion-epoch-fails-hard ()
  "A walk recorded with no promotion epoch is an invariant breach."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((fatals nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-fatal) (zettel-workspace-test--fatal-into fatals)))
        ;; Act
        (should-error (zettel-workspace-host--promoted-since-p "ws-1" (list :token 1)))
        ;; Assert
        (should (string-search "elisp.host.walk-without-promotion-epoch ws=ws-1" (car fatals)))))))

;;;; ---- The batched link-edge walk, and a detached workspace's armed walk ----

(defmacro zettel-workspace-test-host--with-dirs (names &rest body)
  "Run BODY with NAMES the live workspaces, each WS\\='s dir /tmp/WS."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () ,names))
             ((symbol-function 'zettel-workspace--ws-get)
              (lambda (ws key) (and (eq key :project-dir) (concat "/tmp/" ws)))))
     ,@body))

(defun zettel-workspace-test-host--batch-of (conn)
  "Every RegisterWorkspaces call recorded on CONN, oldest first."
  (reverse (zettel-workspace-test-host--calls-to "RegisterWorkspaces" conn)))

(ert-deftest zettel-workspace-test-host-link-up-registers-every-workspace-in-one-call ()
  "Link-up re-announces every workspace in ONE RegisterWorkspaces, never N.
2026-11-03: N concurrent RegisterWorkspace calls raced a booting daemon\\='s
one state-database connection and timed out."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dirs '("ws-1" "ws-2")
      ;; Arrange
      (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
        ;; Act
        (zettel-workspace-host-on-link-up conn)
        ;; Assert
        (should (equal (mapcar (lambda (call) (nth 2 call)) (zettel-workspace-test-host--batch-of conn))
                       '((:dirs ("/tmp/ws-1" "/tmp/ws-2")))))
        (should-not (zettel-workspace-test-host--calls-to "RegisterWorkspace" conn))))))

(ert-deftest zettel-workspace-test-host-link-up-batch-arms-no-unary-timer ()
  "The batch waits on the daemon\\='s answer, never on a budget it would outgrow."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dirs '("ws-1")
      ;; Arrange
      (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
        ;; Act
        (zettel-workspace-host-on-link-up conn)
        ;; Assert
        (should (eq :none (plist-get (nth 3 (car (zettel-workspace-test-host--batch-of conn)))
                                     :timeout)))))))

(ert-deftest zettel-workspace-test-host-link-up-batch-attaches-each-workspace ()
  "Each workspace a batch registered is subscribed on the daemon that came up."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dirs '("ws-1" "ws-2")
      ;; Arrange
      (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
        ;; Act
        (zettel-workspace-host-on-link-up conn)
        ;; Assert
        (should (eq conn (zettel-workspace-host-conn "ws-1")))
        (should (eq conn (zettel-workspace-host-conn "ws-2")))))))

(ert-deftest zettel-workspace-test-host-link-up-batch-reasserts-the-selection-once ()
  "The selection is re-asserted once, after every outcome of the batch."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dirs '("ws-1" "ws-2")
      ;; Arrange
      (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001"))
            (reasserted 0))
        (cl-letf (((symbol-function 'zettel-workspace-host--reassert-selection)
                   (lambda (_dir) (cl-incf reasserted))))
          ;; Act
          (zettel-workspace-host-on-link-up conn))
        ;; Assert
        (should (= reasserted 1))))))

(ert-deftest zettel-workspace-test-host-link-up-batch-failure-leaves-every-walk-armed ()
  "A batch that failed in transport leaves each workspace detached and armed.
2026-11-03: a failed walk cleared itself and left nothing armed, and seven
workspaces stayed severed."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dirs '("ws-1" "ws-2")
      ;; Arrange
      (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
        (setq zettel-workspace-test-host--register-answer
              (list :failure (list :kind :transport :message "reset")))
        ;; Act
        (zettel-workspace-host-on-link-up conn)
        ;; Assert
        (should (zettel-workspace-host-detached-p "ws-1"))
        (should (zettel-workspace-host-detached-p "ws-2"))
        (should (zettel-workspace-test-host--logged-p
                 :error "elisp.host.register-all-failed dirs=2"))
        (should (zettel-workspace-test-host--logged-p
                 :info "elisp.host.reattach-armed ws=ws-1 trigger=link-up edges=link-up,promotion,select"))))))

(ert-deftest zettel-workspace-test-host-link-up-batch-refusal-costs-only-its-own-workspace ()
  "One dir refused in a batch arms its own walk and attaches the rest."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dirs '("ws-1" "ws-2")
      ;; Arrange
      (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
        (setq zettel-workspace-test-host--register-all-answer
              (list :response
                    (list :outcomes
                          (list (list :dir "/tmp/ws-1"
                                      :outcome (list :arm :refused
                                                     :value '(:cause (:arm :not-a-worktree :value nil))))
                                (list :dir "/tmp/ws-2"
                                      :outcome (list :arm :registered
                                                     :value (list :workspace (zettel-workspace-test-host--ref "id-2" "/tmp/ws-2"))))))))
        ;; Act
        (zettel-workspace-host-on-link-up conn)
        ;; Assert
        (should (zettel-workspace-host-detached-p "ws-1"))
        (should (zettel-workspace-test-host--logged-p :error "elisp.host.register-refused dir=\"/tmp/ws-1\""))
        (should (eq conn (zettel-workspace-host-conn "ws-2")))
        (should-not (zettel-workspace-host-detached-p "ws-2"))))))

(ert-deftest zettel-workspace-test-host-link-up-batch-failed-dir-is-recorded-with-its-cause ()
  "A dir the daemon could not register is recorded at ERROR with its cause."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dirs '("ws-1")
      ;; Arrange
      (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
        (setq zettel-workspace-test-host--register-all-answer
              (list :response
                    (list :outcomes
                          (list (list :dir "/tmp/ws-1"
                                      :outcome (list :arm :failed :value '(:cause "git broke")))))))
        ;; Act
        (zettel-workspace-host-on-link-up conn)
        ;; Assert
        (should (zettel-workspace-test-host--logged-p
                 :error "elisp.host.register-failed dir=\"/tmp/ws-1\" detail=\"git broke\""))
        (should (zettel-workspace-host-detached-p "ws-1"))))))

(ert-deftest zettel-workspace-test-host-link-up-batch-unpaired-answer-fails-hard ()
  "An answer whose outcomes do not pair with the dirs is a broken contract."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dirs '("ws-1" "ws-2")
      ;; Arrange
      (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001"))
            fatals)
        (setq zettel-workspace-test-host--register-all-answer
              (list :response (list :outcomes (list (list :dir "/tmp/ws-1"
                                                          :outcome (list :arm :failed :value nil))))))
        (cl-letf (((symbol-function 'zettel-workspace--emit-fatal) (zettel-workspace-test--fatal-into fatals)))
          ;; Act / Assert
          (should-error (zettel-workspace-host-on-link-up conn)))
        (should (string-match-p "elisp.host.register-all-unpaired" (car fatals)))))))

(ert-deftest zettel-workspace-test-host-a-failed-link-up-walk-is-walked-again-at-promotion ()
  "A workspace a failed link-up left detached is walked onto the next promotion."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dirs '("ws-1")
      ;; Arrange
      (let ((up (zettel-workspace-connect-open "127.0.0.1:9001"))
            (next (zettel-workspace-connect-open "127.0.0.1:9002")))
        (setq zettel-workspace-test-host--register-answer
              (list :failure (list :kind :transport :message "reset")))
        (zettel-workspace-host-on-link-up up)
        (setq zettel-workspace-test-host--register-answer
              (list :response (list :arm :success :value (list :workspace (zettel-workspace-test-host--ref)))))
        ;; Act
        (zettel-workspace-host-on-link-promote up next)
        ;; Assert
        (should (equal (zettel-workspace-test-host--registered-dirs next) '("/tmp/ws-1")))
        (should (eq next (zettel-workspace-host-conn "ws-1")))))))

(ert-deftest zettel-workspace-test-host-selecting-a-detached-workspace-walks-it-onto-the-live-daemon ()
  "Selecting a detached workspace starts its walk onto the live daemon."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dirs '("ws-1")
      ;; Arrange
      (let ((up (zettel-workspace-connect-open "127.0.0.1:9001"))
            (live (zettel-workspace-connect-open "127.0.0.1:9002")))
        (setq zettel-workspace-test-host--register-answer
              (list :failure (list :kind :transport :message "reset")))
        (zettel-workspace-host-on-link-up up)
        (zettel-workspace-host--put "ws-1" :ref (zettel-workspace-test-host--ref))
        (setq zettel-workspace-test-host--register-answer
              (list :response (list :arm :success :value (list :workspace (zettel-workspace-test-host--ref))))
              zettel-workspace-test-host--live live
              zettel-workspace-test-host--calls nil)
        ;; Act
        (zettel-workspace-host-select "ws-1")
        ;; Assert
        (should (equal (zettel-workspace-test-host--calls-to "RegisterWorkspace" live)
                       (list (list "RegisterWorkspace" live '(:dir "/tmp/ws-1")))))
        (should-not (zettel-workspace-host-detached-p "ws-1"))))))

(ert-deftest zettel-workspace-test-host-selecting-a-detached-workspace-with-a-walk-in-flight-adds-none ()
  "A selection while the walk onto the live daemon is in flight starts no second."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dirs '("ws-1")
      ;; Arrange
      (let ((live (zettel-workspace-connect-open "127.0.0.1:9002")))
        (setq zettel-workspace-test-host--register-answer '(:held)
              zettel-workspace-test-host--live live)
        (zettel-workspace-host-on-link-up live)
        (zettel-workspace-host--put "ws-1" :detached t)
        (zettel-workspace-host--put "ws-1" :ref (zettel-workspace-test-host--ref))
        (setq zettel-workspace-test-host--calls nil)
        ;; Act
        (zettel-workspace-host-select "ws-1")
        ;; Assert
        (should-not (zettel-workspace-test-host--registered-dirs live))
        (should (zettel-workspace-test-host--logged-p :log "elisp.host.reattach-in-flight ws=ws-1 trigger=select"))))))

(ert-deftest zettel-workspace-test-host-selecting-an-attached-workspace-walks-nothing ()
  "A selection of a workspace its daemon serves registers nothing."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
        (zettel-workspace-test-host--subscribe "ws-1" conn)
        (setq zettel-workspace-test-host--live conn
              zettel-workspace-test-host--calls nil)
        ;; Act
        (zettel-workspace-host-select "ws-1")
        ;; Assert
        (should-not (zettel-workspace-test-host--registered-dirs conn))))))

(ert-deftest zettel-workspace-test-host-page-conn-is-the-own-connection-while-attached ()
  "An attached workspace\\='s page loads from the daemon that serves it."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((own (zettel-workspace-connect-open "127.0.0.1:9001")))
      (zettel-workspace-test-host--subscribe "ws-1" own)
      (setq zettel-workspace-test-host--live (zettel-workspace-connect-open "127.0.0.1:9002"))
      ;; Act / Assert
      (should (eq own (zettel-workspace-host-page-conn "ws-1"))))))

(ert-deftest zettel-workspace-test-host-page-conn-of-a-detached-workspace-is-the-live-link ()
  "A detached workspace with no connection loads its page from the live link."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((live (zettel-workspace-connect-open "127.0.0.1:9002")))
      (zettel-workspace-host--put "ws-1" :ref (zettel-workspace-test-host--ref))
      (zettel-workspace-host--put "ws-1" :detached t)
      (setq zettel-workspace-test-host--live live)
      ;; Act / Assert
      (should (eq live (zettel-workspace-host-page-conn "ws-1")))
      (should (zettel-workspace-test-host--logged-p
               :info "elisp.host.page-conn-from-live-link ws=ws-1 address=\"127.0.0.1:9002\" walk=none")))))

(ert-deftest zettel-workspace-test-host-page-conn-of-a-detached-workspace-is-nil-with-no-link ()
  "With no link standing there is no daemon to load a page from."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-host--put "ws-1" :ref (zettel-workspace-test-host--ref))
    (zettel-workspace-host--put "ws-1" :detached t)
    (setq zettel-workspace-test-host--live nil)
    ;; Act / Assert
    (should-not (zettel-workspace-host-page-conn "ws-1"))))

(ert-deftest zettel-workspace-test-host-page-conn-of-an-attached-workspace-without-a-connection-is-nil ()
  "A workspace that is not detached never borrows the live link."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-host--put "ws-1" :ref (zettel-workspace-test-host--ref))
    (setq zettel-workspace-test-host--live (zettel-workspace-connect-open "127.0.0.1:9002"))
    ;; Act / Assert
    (should-not (zettel-workspace-host-page-conn "ws-1"))))

(ert-deftest zettel-workspace-test-host-switching-to-a-detached-workspace-walks-it-onto-the-live-daemon ()
  "A switch to a detached workspace walks it onto the live daemon.
2026-11-03: the switch selected the workspace and started no walk.  The
walk reloads no page: the page reopens its own streams at the shared
address."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dirs '("ws-1")
      ;; Arrange
      (let ((live (zettel-workspace-connect-open "127.0.0.1:9002")))
        (zettel-workspace-host--put "ws-1" :ref (zettel-workspace-test-host--ref))
        (zettel-workspace-host--put "ws-1" :detached t)
        (setq zettel-workspace-test-host--live live
              zettel-workspace-test-host--current-ws "ws-1")
        (cl-letf (((symbol-function 'zettel-workspace-link-primary) (lambda () live)))
          ;; Act
          (zettel-workspace-host-request-switch "ws-1" 'cycle))
        ;; Assert
        (should (equal (zettel-workspace-test-host--registered-dirs live) '("/tmp/ws-1")))
        (should-not (assq :reload zettel-workspace-test-host--effects))))))

;;;; ---- The one record of a registration's fate ----

(ert-deftest zettel-workspace-test-host-record-registration-answers-a-registered-ref ()
  "A registered dir is recorded at INFO with its id, and its ref answered."
  (zettel-workspace-test-host--with-harness
    ;; Act
    (let ((ref (zettel-workspace-host--record-registration
                nil "/w" :registered '(:workspace (:id "ws-7" :dir "/w")))))
      ;; Assert
      (should (equal ref '(:id "ws-7" :dir "/w")))
      (should (zettel-workspace-test-host--logged-p :info "elisp.host.registered dir=\"/w\" id=\"ws-7\"")))))

(ert-deftest zettel-workspace-test-host-record-registration-records-a-refusal-and-answers-nil ()
  "A refused dir is recorded at ERROR with the refusal, and answers no ref."
  (zettel-workspace-test-host--with-harness
    ;; Act / Assert
    (should-not (zettel-workspace-host--record-registration nil "/w" :refused '(:cause (:arm :not-a-worktree))))
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.register-refused dir=\"/w\" error="))))

(ert-deftest zettel-workspace-test-host-record-registration-records-a-failure-and-answers-nil ()
  "A dir whose registration broke is recorded at ERROR with what broke."
  (zettel-workspace-test-host--with-harness
    ;; Act / Assert
    (should-not (zettel-workspace-host--record-registration nil "/w" :failed "git broke"))
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.register-failed dir=\"/w\" detail=\"git broke\""))))

(ert-deftest zettel-workspace-test-host-record-registration-fails-hard-on-an-unknown-arm ()
  "An arm the recorder does not know is a caller bug."
  (zettel-workspace-test-host--with-harness
    (let (fatals)
      (cl-letf (((symbol-function 'zettel-workspace--emit-fatal) (zettel-workspace-test--fatal-into fatals)))
        ;; Act / Assert
        (should-error (zettel-workspace-host--record-registration nil "/w" :teleported nil))
        (should (string-match-p "record-registration-unknown-arm" (car fatals)))))))

;; A REGISTRATION REFUSED `transferring_away' IS HANDOVER NEWS: the daemon
;; named the successor it handed the workspace to, so the walk goes on to it.

(defconst zettel-workspace-test-host--register-handed-away
  (list :response (list :arm :error
                        :value '(:cause (:arm :transferring-away :value (:address "127.0.0.1:9100")))))
  "A RegisterWorkspace answer refusing a workspace handed to 127.0.0.1:9100.")

(defmacro zettel-workspace-test-host--registering-at-the-incumbent (&rest body)
  "Run BODY with ws-1 standing on an incumbent that refuses its registration.
The incumbent answers `transferring_away' naming 127.0.0.1:9100.
INCUMBENT is bound to its connection."
  (declare (indent 0))
  `(zettel-workspace-test-host--with-harness
     (zettel-workspace-test-host--with-dirs '("ws-1")
       (let ((incumbent (zettel-workspace-connect-open "127.0.0.1:9001")))
         (zettel-workspace-test-host--subscribe "ws-1" incumbent)
         (setq zettel-workspace-test-host--register-answer zettel-workspace-test-host--register-handed-away
               zettel-workspace-test-host--calls nil)
         ,@body))))

(ert-deftest zettel-workspace-test-host-record-registration-routes-a-workspace-handed-away ()
  "A workspace's registration refused transferring_away is recorded at INFO
and handed to the handover walk, never recorded as a refusal."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let (routed)
      (cl-letf (((symbol-function 'zettel-workspace-host-handle-refusal)
                 (lambda (ws arm) (push (list ws arm) routed))))
        ;; Act
        (should-not (zettel-workspace-host--record-registration
                     "ws-1" "/w" :refused
                     '(:cause (:arm :transferring-away :value (:address "127.0.0.1:9100")))
                     "ws-1")))
      ;; Assert
      (should (equal routed '(("ws-1" (:arm :transferring-away :value (:address "127.0.0.1:9100"))))))
      (should (zettel-workspace-test-host--logged-p
               :info "elisp.host.register-transferring-away dir=\"/w\" fields=(:address \"127.0.0.1:9100\")"))
      (should-not (zettel-workspace-test-host--logged-p :error "elisp.host.register-refused")))))

(ert-deftest zettel-workspace-test-host-record-registration-of-no-workspace-handed-away-is-a-refusal ()
  "A dir registered before any workspace exists has no walk to route, so its
transferring_away is recorded at ERROR like any refusal."
  (zettel-workspace-test-host--with-harness
    ;; Act
    (zettel-workspace-host--record-registration
     nil "/w" :refused '(:cause (:arm :transferring-away :value (:address "127.0.0.1:9100"))))
    ;; Assert
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.register-refused dir=\"/w\""))))

(ert-deftest zettel-workspace-test-host-register-walk-refused-transferring-away-adopts-on-the-successor ()
  "THE DEFECT: an incumbent that handed the workspace on answered its
registration success, and Emacs stayed on it.  Refused, the walk adopts
the workspace on the successor the refusal names."
  (zettel-workspace-test-host--registering-at-the-incumbent
    ;; Arrange
    (let ((successor (zettel-workspace-connect-open "127.0.0.1:9100")))
      (setq zettel-workspace-test-host--successor successor)
      ;; Act
      (zettel-workspace-host--reattach "ws-1" incumbent :register "not-yet-adopted")
      ;; Assert
      (should (equal (assoc "AdoptHostWorkspace" zettel-workspace-test-host--calls)
                     (list "AdoptHostWorkspace" successor
                           (list :workspace (zettel-workspace-test-host--ref))))))))

(ert-deftest zettel-workspace-test-host-register-walk-refused-transferring-away-records-no-failure ()
  "The superseded register walk ends without a register-failed ERROR."
  (zettel-workspace-test-host--registering-at-the-incumbent
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100"))
    ;; Act
    (zettel-workspace-host--reattach "ws-1" incumbent :register "not-yet-adopted")
    ;; Assert
    (should-not (seq-some (lambda (entry) (eq (car entry) :error)) zettel-workspace-test-host--logs))
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.register-transferring-away"))))

(ert-deftest zettel-workspace-test-host-batched-walk-refused-transferring-away-adopts-on-the-successor ()
  "Each dir of a batch refused transferring_away walks on to the successor,
with no register-failed ERROR."
  (zettel-workspace-test-host--registering-at-the-incumbent
    ;; Arrange
    (let ((successor (zettel-workspace-connect-open "127.0.0.1:9100")))
      (setq zettel-workspace-test-host--successor successor)
      ;; Act
      (zettel-workspace-host--reattach-all '("ws-1") incumbent "link-up")
      ;; Assert
      (should (equal (assoc "AdoptHostWorkspace" zettel-workspace-test-host--calls)
                     (list "AdoptHostWorkspace" successor
                           (list :workspace (zettel-workspace-test-host--ref)))))
      (should-not (seq-some (lambda (entry) (eq (car entry) :error)) zettel-workspace-test-host--logs)))))

(ert-deftest zettel-workspace-test-host-lone-and-batched-registrations-share-one-record ()
  "A lone register and a batch record a failed dir through the one recorder."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dirs '("ws-1")
      ;; Arrange
      (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001"))
            recorded)
        (setq zettel-workspace-test-host--register-answer
              (list :failure "boom")
              zettel-workspace-test-host--register-all-answer
              (list :response (list :outcomes (list (list :dir "/tmp/ws-1"
                                                          :outcome (list :arm :failed :value '(:cause "boom")))))))
        (cl-letf (((symbol-function 'zettel-workspace-host--record-registration)
                   (lambda (_scope dir arm value) (push (list dir arm value) recorded) nil)))
          ;; Act
          (zettel-workspace-host-register conn "/tmp/ws-1" #'ignore)
          (zettel-workspace-host-on-link-up conn))
        ;; Assert
        (should (equal recorded '(("/tmp/ws-1" :failed "boom") ("/tmp/ws-1" :failed "boom"))))))))

;;;; ---- The call gate: a workspace's calls wait for its adopt's answer ----

(defvar zettel-workspace-test-host--gated nil
  "Calls the gate sent or failed, oldest first: (METHOD :sent CONN) or (METHOD
:failed DETAIL).")

(defun zettel-workspace-test-host--gate (conn method &optional ws-ref send)
  "Pass METHOD's call naming WS-REF (the harness's ref by default) on CONN through
the gate.
SEND, when given, replaces the recording send."
  (zettel-workspace-host-gate-call
   conn method (list :workspace (or ws-ref (zettel-workspace-test-host--ref)))
   (or send
       (lambda (target)
         (setq zettel-workspace-test-host--gated
               (append zettel-workspace-test-host--gated (list (list method :sent target))))))
   (lambda (detail)
     (setq zettel-workspace-test-host--gated
           (append zettel-workspace-test-host--gated (list (list method :failed detail)))))))

(defmacro zettel-workspace-test-host--mid-adopt (&rest body)
  "Run BODY with ws-1 transferred to a successor whose adopt is unanswered.
OLD and SUCCESSOR are bound to the two daemons\\=' connections."
  (declare (indent 0))
  `(zettel-workspace-test-host--with-harness
     (let ((zettel-workspace-test-host--gated nil)
           (successor (zettel-workspace-connect-open "127.0.0.1:9100"))
           (old (zettel-workspace-connect-open "127.0.0.1:9001")))
       (setq zettel-workspace-test-host--successor successor
             zettel-workspace-test-host--adopt-answer (list :held))
       (zettel-workspace-test-host--subscribe "ws-1" old)
       (zettel-workspace-test-host--push "ws-1" (list :arm :transferred :value nil))
       ,@body)))

(defun zettel-workspace-test-host--answer-adopt-failure (detail)
  "Answer the OLDEST held call, the adopt, with the transport failure DETAIL."
  (let ((call (pop zettel-workspace-test-host--held)))
    (funcall (cdr call) detail)))

(ert-deftest zettel-workspace-test-host-call-gate-holds-a-call-while-its-adopt-is-unanswered ()
  "THE DEFECT: calls about a workspace reached the successor before its adopt was
answered.
The 2026-11-13 14:42 deploy lost ReportPageUnloading,
ReportUserInteraction and SelectWorkspace that way, each refused
`not_yet_adopted'."
  (zettel-workspace-test-host--mid-adopt
    ;; Act
    (zettel-workspace-test-host--gate successor "ReportUserInteraction")
    ;; Assert
    (should (null zettel-workspace-test-host--gated))
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.call-held ws=ws-1 method=ReportUserInteraction held=1"))))

(ert-deftest zettel-workspace-test-host-call-gate-holds-without-waiting ()
  "A held call returns at once and blocks on nothing, so the editor keeps working."
  (zettel-workspace-test-host--mid-adopt
    ;; Arrange
    (let ((waited nil))
      (cl-letf (((symbol-function 'accept-process-output)
                 (lambda (&rest _) (push :accept-process-output waited) nil))
                ((symbol-function 'sleep-for)
                 (lambda (&rest _) (push :sleep-for waited) nil))
                ((symbol-function 'sit-for)
                 (lambda (&rest _) (push :sit-for waited) t)))
        ;; Act
        (zettel-workspace-test-host--gate successor "SelectWorkspace")
        (zettel-workspace-test-host--gate successor "SelectWorkspace"))
      ;; Assert
      (should (null waited))
      (should (= 2 (length (plist-get (zettel-workspace-host--entry "ws-1") :held-calls)))))))

(ert-deftest zettel-workspace-test-host-call-gate-sends-held-calls-in-order-on-the-adopt-reply ()
  "The adopt's success sends every held call, oldest first, to the successor."
  (zettel-workspace-test-host--mid-adopt
    ;; Arrange
    (zettel-workspace-test-host--gate successor "SelectWorkspace")
    (zettel-workspace-test-host--gate successor "ReportPageUnloading")
    (zettel-workspace-test-host--gate successor "SelectWorkspace")
    ;; Act
    (zettel-workspace-test-host--answer-held (list :arm :success :value nil))
    ;; Assert
    (should (equal zettel-workspace-test-host--gated
                   (list (list "SelectWorkspace" :sent successor)
                         (list "ReportPageUnloading" :sent successor)
                         (list "SelectWorkspace" :sent successor))))
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.held-calls-sent ws=ws-1 count=3 outcome=adopted"))))

(ert-deftest zettel-workspace-test-host-call-gate-sends-held-calls-after-a-failed-adopt ()
  "An adopt that fails or times out still sends the held calls, at the daemon WS is
put back on."
  (zettel-workspace-test-host--mid-adopt
    ;; Arrange
    (zettel-workspace-test-host--gate successor "ReportUserInteraction")
    ;; Act
    (zettel-workspace-test-host--answer-adopt-failure (list :kind :timeout :message "no answer"))
    ;; Assert
    (should (equal zettel-workspace-test-host--gated (list (list "ReportUserInteraction" :sent old))))
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.adopt-failed ws=ws-1"))
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.held-calls-sent ws=ws-1 count=1 outcome=failed"))
    (should (null (plist-get (zettel-workspace-host--entry "ws-1") :held-calls)))))

(ert-deftest zettel-workspace-test-host-call-gate-sends-held-calls-after-a-refused-adopt ()
  "A refused adopt sends the held calls to the daemon that still serves WS."
  (zettel-workspace-test-host--mid-adopt
    ;; Arrange
    (zettel-workspace-test-host--gate successor "SelectWorkspace")
    ;; Act
    (zettel-workspace-test-host--answer-held (list :arm :error :value nil))
    ;; Assert
    (should (equal zettel-workspace-test-host--gated (list (list "SelectWorkspace" :sent old))))
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.held-calls-sent ws=ws-1 count=1 outcome=refused"))))

(ert-deftest zettel-workspace-test-host-call-gate-sends-at-once-for-a-workspace-not-mid-adopt ()
  "With no adopt outstanding, a call goes out at once on the connection it names."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (let ((zettel-workspace-test-host--gated nil)
          (conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (zettel-workspace-test-host--subscribe "ws-1" conn)
      ;; Act
      (zettel-workspace-test-host--gate conn "ReportUserInteraction")
      ;; Assert
      (should (equal zettel-workspace-test-host--gated (list (list "ReportUserInteraction" :sent conn)))))))

(ert-deftest zettel-workspace-test-host-call-gate-sends-at-once-a-call-to-another-daemon ()
  "Only a call addressed to the daemon the adopt is on is held."
  (zettel-workspace-test-host--mid-adopt
    ;; Act
    (zettel-workspace-test-host--gate old "ReportUserInteraction")
    ;; Assert
    (should (equal zettel-workspace-test-host--gated (list (list "ReportUserInteraction" :sent old))))))

(ert-deftest zettel-workspace-test-host-call-gate-sends-at-once-a-call-about-another-workspace ()
  "A call naming a workspace that is not mid-adopt goes out at once."
  (zettel-workspace-test-host--mid-adopt
    ;; Act
    (zettel-workspace-test-host--gate successor "ReportUserInteraction"
                                (zettel-workspace-test-host--ref "id-2" "/tmp/ws-2"))
    ;; Assert
    (should (equal zettel-workspace-test-host--gated (list (list "ReportUserInteraction" :sent successor))))))

(ert-deftest zettel-workspace-test-host-call-gate-never-holds-the-adopt-itself ()
  "The adopt is what ends the hold, so it is never held behind it."
  (zettel-workspace-test-host--mid-adopt
    ;; Act
    (zettel-workspace-test-host--gate successor "AdoptHostWorkspace")
    ;; Assert
    (should (equal zettel-workspace-test-host--gated (list (list "AdoptHostWorkspace" :sent successor))))))

(ert-deftest zettel-workspace-test-host-call-gate-fails-a-held-call-with-no-daemon-to-go-to ()
  "A held call that finds no connection answers its own ON-FAILURE, at ERROR."
  (zettel-workspace-test-host--mid-adopt
    ;; Arrange
    (zettel-workspace-test-host--gate successor "ReportUserInteraction")
    (cl-letf (((symbol-function 'zettel-workspace-host-conn-or-primary) (lambda (_ws) nil)))
      ;; Act
      (zettel-workspace-test-host--answer-held (list :arm :success :value nil)))
    ;; Assert
    (should (equal (mapcar #'cadr zettel-workspace-test-host--gated) '(:failed)))
    (should (eq (plist-get (nth 2 (car zettel-workspace-test-host--gated)) :kind) :transport))
    (should (zettel-workspace-test-host--logged-p
             :error "elisp.host.held-call-unsent ws=ws-1 method=ReportUserInteraction outcome=adopted reason=no-connection"))))

(ert-deftest zettel-workspace-test-host-call-gate-fails-a-held-call-whose-send-signals-and-sends-the-rest ()
  "A held send that signals a transport error fails that call alone."
  (zettel-workspace-test-host--mid-adopt
    ;; Arrange
    (zettel-workspace-test-host--gate successor "SelectWorkspace" nil
                                (lambda (_target)
                                  (signal 'zettel-workspace-connect-error
                                          (list (list :kind :transport :message "closed")))))
    (zettel-workspace-test-host--gate successor "ReportUserInteraction")
    ;; Act
    (zettel-workspace-test-host--answer-held (list :arm :success :value nil))
    ;; Assert
    (should (equal zettel-workspace-test-host--gated
                   (list (list "SelectWorkspace" :failed (list :kind :transport :message "closed"))
                         (list "ReportUserInteraction" :sent successor))))
    (should (zettel-workspace-test-host--logged-p :error "elisp.host.held-call-unsent ws=ws-1 method=SelectWorkspace"))))

(ert-deftest zettel-workspace-test-host-call-gate-sends-held-calls-when-a-register-walk-supersedes-the-adopt ()
  "A newer walk that is not an adopt drops the adopt's answer, so the hold ends
with it."
  (zettel-workspace-test-host--mid-adopt
    ;; Arrange
    (zettel-workspace-test-host--gate successor "ReportUserInteraction")
    ;; Act
    (zettel-workspace-host--begin-walk "ws-1" successor :register "test")
    ;; Assert
    (should (equal zettel-workspace-test-host--gated (list (list "ReportUserInteraction" :sent successor))))
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.held-calls-sent ws=ws-1 count=1 outcome=superseded"))))

(ert-deftest zettel-workspace-test-host-call-gate-keeps-holding-across-a-newer-adopt-onto-the-same-daemon ()
  "A retried adopt onto the same successor keeps the calls held for its answer."
  (zettel-workspace-test-host--mid-adopt
    ;; Arrange
    (zettel-workspace-test-host--gate successor "ReportUserInteraction")
    ;; Act
    (zettel-workspace-host--begin-walk "ws-1" successor :adopt "test")
    ;; Assert
    (should (null zettel-workspace-test-host--gated))))

(ert-deftest zettel-workspace-test-host-call-gate-sends-held-calls-when-the-transfer-is-withdrawn ()
  "A withdrawn transfer puts WS back, and its held calls go there."
  (zettel-workspace-test-host--mid-adopt
    ;; Arrange
    (zettel-workspace-test-host--gate successor "ReportUserInteraction")
    ;; Act
    (zettel-workspace-test-host--push "ws-1" (list :arm :transfer-withdrawn :value nil))
    ;; Assert
    (should (equal zettel-workspace-test-host--gated (list (list "ReportUserInteraction" :sent old))))))

(ert-deftest zettel-workspace-test-host-call-gate-sends-held-calls-before-the-workspace-is-forgotten ()
  "A held call is the user's, and is never dropped with its workspace."
  (zettel-workspace-test-host--mid-adopt
    ;; Arrange
    (zettel-workspace-test-host--gate successor "ReportUserInteraction")
    ;; Act
    (zettel-workspace-host-forget "ws-1")
    ;; Assert
    (should (equal (mapcar #'car zettel-workspace-test-host--gated) '("ReportUserInteraction")))
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.held-calls-sent ws=ws-1 count=1 outcome=forgotten"))))

;;;; ---- A handover walks a workspace ONCE, onto the connection that stays ----
;;
;; Every daemon of a handover serves one shared address, so an adopt goes
;; out on the primary link, the OUTGOING daemon's connection.  2026-11-22:
;; each deploy then walked the viewed workspace three times (the adopt, the
;; promotion's register walk, and a later dead-connection walk).

(defmacro zettel-workspace-test-host--with-retiring-primary (&rest body)
  "Run BODY with `old' the live primary, `new' the promotion's connection, ws-1 on
`old'."
  (declare (indent 0))
  `(zettel-workspace-test-host--with-harness
     (zettel-workspace-test-host--with-dir
       (let ((old (zettel-workspace-connect-open "127.0.0.1:59704"))
             (new (zettel-workspace-connect-open "127.0.0.1:59704")))
         (setq zettel-workspace-test-host--live old)
         (zettel-workspace-test-host--subscribe "ws-1" old)
         ,@body))))

(defun zettel-workspace-test-host--adopt-on-retiring (ws)
  "Deliver WS's `transferred' push, which adopts WS on the primary."
  (zettel-workspace-test-host--push ws '(:arm :transferred :value nil)))

(ert-deftest zettel-workspace-test-host-handover-adopt-leaves-the-stream-on-the-retiring-primary ()
  "An adopt answered on the outgoing primary moves no stream."
  (zettel-workspace-test-host--with-retiring-primary
    ;; Arrange
    (setq zettel-workspace-test-host--walk nil)
    ;; Act
    (zettel-workspace-test-host--adopt-on-retiring "ws-1")
    ;; Assert
    (should (equal (reverse zettel-workspace-test-host--walk) '(:adopt)))
    (should (eq (plist-get (zettel-workspace-host-stream "ws-1") :conn) old))))

(ert-deftest zettel-workspace-test-host-handover-adopt-settles-the-walk-and-logs-the-deferral ()
  "The adopt ends its walk, and the deferral names the connection's identity."
  (zettel-workspace-test-host--with-retiring-primary
    ;; Act
    (zettel-workspace-test-host--adopt-on-retiring "ws-1")
    ;; Assert
    (should-not (zettel-workspace-host-adopting-p "ws-1"))
    (should-not (zettel-workspace-host-detached-p "ws-1"))
    (should (zettel-workspace-test-host--logged-p
             :info (format "elisp.host.stream-move-deferred ws=ws-1 conn=%s address=\"127.0.0.1:59704\""
                           (zettel-workspace-host--conn-id old))))))

(ert-deftest zettel-workspace-test-host-handover-promotion-moves-the-adopted-stream-once ()
  "The promotion's one move puts the stream and the recorded connection on the
successor."
  (zettel-workspace-test-host--with-retiring-primary
    ;; Arrange
    (zettel-workspace-test-host--adopt-on-retiring "ws-1")
    (setq zettel-workspace-test-host--walk nil)
    ;; Act
    (zettel-workspace-host-on-link-promote old new)
    ;; Assert
    (should (equal (reverse zettel-workspace-test-host--walk) '(:cancel :subscribe)))
    (should (eq (zettel-workspace-host--recorded-conn "ws-1") new))
    (should (eq (plist-get (zettel-workspace-host-stream "ws-1") :conn) new))
    (should (zettel-workspace-test-host--logged-p
             :info (format "elisp.host.stream-moved ws=ws-1 from=%s conn=%s address=\"127.0.0.1:59704\""
                           (zettel-workspace-host--conn-id old) (zettel-workspace-host--conn-id new))))))

(ert-deftest zettel-workspace-test-host-handover-promotion-runs-no-promotion-walk-for-an-adopted-workspace ()
  "No registration and no `promotion' reattach follows an adopt that already moved
WS."
  (zettel-workspace-test-host--with-retiring-primary
    ;; Arrange
    (zettel-workspace-test-host--adopt-on-retiring "ws-1")
    (setq zettel-workspace-test-host--calls nil)
    ;; Act
    (zettel-workspace-host-on-link-promote old new)
    ;; Assert
    (should-not (zettel-workspace-test-host--registered-dirs new))
    (should-not (zettel-workspace-test-host--calls-to "RegisterWorkspaces" new))
    (should-not (zettel-workspace-test-host--logged-p :info "trigger=promotion"))
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.link-promote left-behind=0 moved=1"))))

(ert-deftest zettel-workspace-test-host-handover-predecessor-exit-causes-no-dead-connection-walk ()
  "After the promotion closes the old connection WS resolves its connection with no
walk."
  (zettel-workspace-test-host--with-retiring-primary
    ;; Arrange
    (zettel-workspace-test-host--adopt-on-retiring "ws-1")
    (zettel-workspace-host-on-link-promote old new)
    (setq zettel-workspace-test-host--live new
          zettel-workspace-test-host--logs nil)
    ;; Act
    (zettel-workspace-connect-close old)
    (let ((resolved (zettel-workspace-host-conn "ws-1")))
      ;; Assert
      (should (eq resolved new)))
    (should-not (zettel-workspace-test-host--logged-p :info "elisp.host.dead-connection"))
    (should-not (zettel-workspace-test-host--logged-p :info "elisp.host.reattach "))))

(ert-deftest zettel-workspace-test-host-handover-old-stream-ending-before-the-promotion-starts-no-walk ()
  "The outgoing daemon's exit ends WS's stream; the promotion, not a walk of its
own, moves it."
  (zettel-workspace-test-host--with-retiring-primary
    ;; Arrange
    (zettel-workspace-test-host--adopt-on-retiring "ws-1")
    (setq zettel-workspace-test-host--logs nil
          zettel-workspace-test-host--calls nil)
    ;; Act
    (zettel-workspace-test-host--lose "ws-1")
    ;; Assert
    (should-not (zettel-workspace-host-detached-p "ws-1"))
    (should-not (zettel-workspace-test-host--logged-p :info "elisp.host.reattach "))
    (should (zettel-workspace-test-host--logged-p :info "elisp.host.stream-ended-awaiting-promotion ws=ws-1"))
    ;; Act
    (zettel-workspace-host-on-link-promote old new)
    ;; Assert
    (should (eq (plist-get (zettel-workspace-host-stream "ws-1") :conn) new))
    (should-not (zettel-workspace-test-host--registered-dirs new))))

(ert-deftest zettel-workspace-test-host-handover-adopt-onto-the-successor-moves-the-stream-at-once ()
  "An adopt on a connection that is not retiring moves the stream as it always did."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (setq zettel-workspace-test-host--successor (zettel-workspace-connect-open "127.0.0.1:9100"))
    (zettel-workspace-test-host--subscribe "ws-1")
    (setq zettel-workspace-test-host--walk nil)
    ;; Act
    (zettel-workspace-test-host--adopt-on-retiring "ws-1")
    ;; Assert
    (should (equal (reverse zettel-workspace-test-host--walk) '(:adopt :cancel :subscribe)))
    (should (eq (plist-get (zettel-workspace-host-stream "ws-1") :conn) zettel-workspace-test-host--successor))
    (should-not (plist-get (zettel-workspace-host--entry "ws-1") :stream-due))))

(ert-deftest zettel-workspace-test-host-handover-link-down-forgets-the-owed-move ()
  "A link that goes down before any promotion leaves no move owed."
  (zettel-workspace-test-host--with-retiring-primary
    ;; Arrange
    (zettel-workspace-test-host--adopt-on-retiring "ws-1")
    ;; Act
    (zettel-workspace-host-on-link-down old)
    ;; Assert
    (should-not (plist-get (zettel-workspace-host--entry "ws-1") :stream-due))
    (should-not (zettel-workspace-host--recorded-conn "ws-1"))))

(ert-deftest zettel-workspace-test-host-handover-a-move-owed-off-the-old-connection-fails-hard ()
  "A move owed for a workspace recorded elsewhere than on OLD is an invariant
breach."
  (zettel-workspace-test-host--with-retiring-primary
    ;; Arrange
    (zettel-workspace-test-host--adopt-on-retiring "ws-1")
    (zettel-workspace-host--put "ws-1" :conn new)
    (let ((fatals nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-fatal) (zettel-workspace-test--fatal-into fatals)))
        ;; Act
        (should-error (zettel-workspace-host--move-due-streams old new))
        ;; Assert
        (should (string-search "elisp.host.stream-due-off-old ws=ws-1" (car fatals)))))))

(ert-deftest zettel-workspace-test-host-dead-connection-check-logs-the-recorded-connection ()
  "The dead-connection walk's trigger names the recorded connection and the live
one."
  (zettel-workspace-test-host--with-harness
    (zettel-workspace-test-host--with-dir
      ;; Arrange
      (let ((dead (zettel-workspace-connect-open "127.0.0.1:59704"))
            (live (zettel-workspace-connect-open "127.0.0.1:59704")))
        (zettel-workspace-test-host--subscribe "ws-1" dead)
        (setq zettel-workspace-test-host--live live)
        (zettel-workspace-connect-close dead)
        ;; Act
        (zettel-workspace-host-conn "ws-1")
        ;; Assert
        (should (zettel-workspace-test-host--logged-p
                 :info (format "elisp.host.dead-connection ws=ws-1 recorded=%s address=\"127.0.0.1:59704\" live=%s"
                               (zettel-workspace-host--conn-id dead) (zettel-workspace-host--conn-id live))))))))

;; Regression, deploy 2026-12-06T01:58:56Z: a workspace torn down while its
;; held ReportPageState was in flight had that call answered `not_yet_adopted'
;; after the forget, and the refusal's walk wrote a host entry with no ref and
;; failed at the adopt (`elisp.host.adopt-without-ref').

(ert-deftest zettel-workspace-test-host-a-handover-refusal-after-the-forget-walks-nothing ()
  "A handover refusal for a forgotten workspace is recorded and dropped."
  (dolist (arm (list (list :arm :not-yet-adopted)
                     (list :arm :transferring-away :value (list :address "127.0.0.1:9100"))))
    (zettel-workspace-test-host--with-harness
      ;; Arrange
      (zettel-workspace-test-host--subscribe "ws-1")
      (zettel-workspace-host-forget "ws-1")
      (let ((calls (length zettel-workspace-test-host--calls)))
        ;; Act
        (zettel-workspace-host-handle-refusal "ws-1" arm)
        ;; Assert
        (should (zettel-workspace-test-host--logged-p :info "elisp.host.refusal-after-forget ws=ws-1"))
        (should-not (zettel-workspace-test-host--logged-p :error "adopt-without-ref"))
        (should-not (zettel-workspace-host--entry "ws-1"))
        (should (= calls (length zettel-workspace-test-host--calls)))))))

(ert-deftest zettel-workspace-test-host-a-handover-refusal-for-a-viewed-workspace-still-walks ()
  "The forget check leaves a viewed workspace's refusal walking its adopt."
  (zettel-workspace-test-host--with-harness
    ;; Arrange
    (zettel-workspace-test-host--subscribe "ws-1")
    (let ((walked nil))
      (cl-letf (((symbol-function 'zettel-workspace-host--reattach)
                 (lambda (ws _new claim trigger &optional _on-settled)
                   (setq walked (list ws claim trigger)))))
        ;; Act
        (zettel-workspace-host-handle-refusal "ws-1" (list :arm :not-yet-adopted))
        ;; Assert
        (should (equal walked '("ws-1" :adopt "not-yet-adopted")))
        (should-not (zettel-workspace-test-host--logged-p :info "refusal-after-forget"))))))
