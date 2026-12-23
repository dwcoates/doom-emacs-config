;;; rpc.el --- one function per zettel.v1 rpc Emacs calls -*- lexical-binding: t; -*-

;;; Commentary:

;; The seam between the codec (`wire-*.el', which turns elisp plists into
;; protojson alists and back) and the transport (`connect.el', which moves
;; JSON strings over Connect).  There is exactly ONE function here per rpc
;; Emacs calls, and it does exactly three things: encode the request,
;; hand it to the transport, decode the answer.  No policy, no retries, no
;; state — those belong to `daemon-link.el', `host.el', `roster.el' and
;; `verbs.el', which call this file.
;;
;; ONE GATE STANDS BETWEEN AN ASYNC UNARY CALL AND THE TRANSPORT: host.el's
;; `zettel-workspace-host-gate-call', which holds a call about a workspace whose
;; adopt onto the call's daemon is unanswered until that answer.  The
;; policy is host.el's; this file only routes every async unary through it,
;; so no call site can skip it.  A `-sync' call is never held: it blocks
;; its caller by contract, and a hold would block it on the adopt.
;;
;; SHAPE OF EVERY UNARY VERB.  `(zettel-workspace-rpc-<method-kebab> CONN REQUEST
;; &key on-response on-failure)' plus a `-sync' variant for tests and the
;; doctor.  REQUEST is the decoded request plist; ON-RESPONSE receives the
;; DECODED response plist, which for every verb in this contract is the
;; response oneof `(:arm :success :value ...)' / `(:arm :error :value
;; ...)'.  ON-FAILURE receives a transport failure plist from connect.el —
;; a TRANSPORT failure and a daemon-authored ERROR ARM are different facts
;; and never collapse into one another.
;;
;; SHAPE OF EVERY STREAM.  `(zettel-workspace-rpc-watch-... CONN [REF] ON-PUSH
;; ON-CLOSE)'.  ON-PUSH receives the decoded push plist.  A push that fails
;; to decode (`zettel-workspace-wire-error') is logged at ERROR with the raw JSON
;; in the context and DROPPED; the stream continues, because one malformed
;; push must not cost the subscription.  ON-CLOSE is connect.el's
;; vocabulary verbatim: `(:cancelled)', `(:ended)', `(:error DETAIL)'.
;;
;; REFS ARE ECHO TOKENS.  A `WorkspaceRef' plist `(:id ... :dir ...)' is
;; obtained from RegisterWorkspace's success or from the roster and echoed
;; verbatim; nothing here ever builds one from a path.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)

(declare-function zettel-workspace-wire-call "wire-common" (direction codec value))
(declare-function zettel-workspace--log-excerpt "core" (text &optional chars))
(declare-function zettel-workspace--capture-log-scope "core" (scope))

(declare-function zettel-workspace-connect-unary "connect"
                  (conn method json-string &rest keys))
(declare-function zettel-workspace-host-gate-call "host" (conn method request send fail))
(declare-function zettel-workspace-connect-unary-sync "connect"
                  (conn method json-string &optional timeout))
(declare-function zettel-workspace-connect-stream "connect"
                  (conn method json-string on-push on-close &optional on-open))

;; The codec.  Defined in wire-*.el; named, never implemented, here.
(declare-function zettel-workspace-wire-encode-register-workspace-request "wire-host" (request))
(declare-function zettel-workspace-wire-encode-register-workspaces-request "wire-host" (request))
(declare-function zettel-workspace-wire-encode-retry-vendor-error-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-retry-vendor-error-response "wire-verbs" (json))
(declare-function zettel-workspace-wire-encode-send-backlogged-keepalives-request "wire-verbs" (&optional request))
(declare-function zettel-workspace-wire-decode-send-backlogged-keepalives-response "wire-verbs" (json))
(declare-function zettel-workspace-wire-encode-update-persistent-wifi-mode-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-encode-report-unconfigured-feature-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-report-unconfigured-feature-response "wire-verbs" (json))
(declare-function zettel-workspace-wire-decode-update-persistent-wifi-mode-response "wire-verbs" (json))
(declare-function zettel-workspace-wire-encode-update-remote-control-mode-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-update-remote-control-mode-response "wire-verbs" (json))
(declare-function zettel-workspace-wire-decode-register-workspace-response "wire-host" (alist))
(declare-function zettel-workspace-wire-decode-register-workspaces-response "wire-host" (alist))
(declare-function zettel-workspace-wire-encode-create-thread-request "wire-chat" (request))
(declare-function zettel-workspace-wire-decode-create-thread-response "wire-chat" (alist))
(declare-function zettel-workspace-wire-encode-select-workspace-request "wire-host" (request))
(declare-function zettel-workspace-wire-decode-select-workspace-response "wire-host" (alist))
(declare-function zettel-workspace-wire-encode-report-user-interaction-request "wire-host" (request))
(declare-function zettel-workspace-wire-decode-report-user-interaction-response "wire-host" (alist))
(declare-function zettel-workspace-wire-encode-report-page-unloading-request "wire-host" (request))
(declare-function zettel-workspace-wire-encode-report-page-state-request "wire-host" (request))
(declare-function zettel-workspace-wire-decode-report-page-state-response "wire-host" (alist))
(declare-function zettel-workspace-wire-decode-report-page-unloading-response "wire-host" (alist))
(declare-function zettel-workspace-wire-encode-adopt-host-workspace-request "wire-host" (request))
(declare-function zettel-workspace-wire-decode-adopt-host-workspace-response "wire-host" (alist))
(declare-function zettel-workspace-wire-encode-watch-host-workspace-request "wire-host" (request))
(declare-function zettel-workspace-wire-decode-watch-host-workspace-response "wire-host" (alist))
(declare-function zettel-workspace-wire-encode-watch-daemon-request "wire-host" (request))
(declare-function zettel-workspace-wire-encode-answer-editor-evaluation-request "wire-host" (request))
(declare-function zettel-workspace-wire-decode-answer-editor-evaluation-response "wire-host" (alist))
(declare-function zettel-workspace-wire-encode-report-editor-focus-request "wire-host" (request))
(declare-function zettel-workspace-wire-encode-report-recency-reach-request "wire-host" (value))
(declare-function zettel-workspace-wire-encode-report-composer-entries-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-report-composer-entries-response "wire-verbs" (json))
(declare-function zettel-workspace-wire-encode-find-entry-neighbor-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-find-entry-neighbor-response "wire-verbs" (json))
(declare-function zettel-workspace-wire-encode-report-latencies-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-encode-get-workspace-status-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-get-workspace-status-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-decode-report-latencies-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-report-vendor-spend-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-report-vendor-spend-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-decode-report-editor-focus-response "wire-host" (alist))
(declare-function zettel-workspace-wire-decode-report-recency-reach-response "wire-host" (value))
(declare-function zettel-workspace-wire-editor-focus "wire-host" (focused))
(declare-function zettel-workspace--emacs-focused-p "notifications" (&optional ws))
(declare-function zettel-workspace-wire-decode-watch-daemon-response "wire-host" (alist))
(declare-function zettel-workspace-wire-encode-open-tabs-request "wire-host" (request))
(declare-function zettel-workspace-wire-decode-open-tabs-response "wire-host" (alist))
(declare-function zettel-workspace-wire-encode-watch-workspace-roster-request "wire-roster" (request))
(declare-function zettel-workspace-wire-decode-watch-workspace-roster-response "wire-roster" (alist))
(declare-function zettel-workspace-wire-encode-list-merged-workspaces-request "wire-roster" (request))
(declare-function zettel-workspace-wire-decode-list-merged-workspaces-response "wire-roster" (alist))
(declare-function zettel-workspace-wire-encode-create-workspace-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-create-workspace-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-validate-workspace-name-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-validate-workspace-name-response "wire-verbs" (json))
(declare-function zettel-workspace-wire-encode-list-creation-models-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-list-creation-models-response "wire-verbs" (json))
(declare-function zettel-workspace-wire-encode-register-repository-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-register-repository-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-open-workspace-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-encode-list-workspace-transcripts-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-list-workspace-transcripts-response "wire-verbs" (json))
(declare-function zettel-workspace-wire-encode-bind-workspace-session-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-bind-workspace-session-response "wire-verbs" (json))
(declare-function zettel-workspace-wire-decode-open-workspace-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-kill-workspace-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-kill-workspace-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-finish-workspace-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-finish-workspace-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-forget-repository-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-forget-repository-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-restart-workspace-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-restart-workspace-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-set-workspace-priority-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-encode-set-workspace-backlogged-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-set-workspace-backlogged-response "wire-verbs" (json))
(declare-function zettel-workspace-wire-encode-update-sidebar-view-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-update-sidebar-view-response "wire-verbs" (json))
(declare-function zettel-workspace-wire-decode-set-workspace-priority-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-swap-workspaces-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-swap-workspaces-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-move-workspace-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-move-workspace-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-submit-prompt-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-submit-prompt-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-select-feed-row-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-encode-edit-held-prompt-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-edit-held-prompt-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-update-held-prompt-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-update-held-prompt-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-decode-select-feed-row-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-open-feed-image-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-open-feed-image-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-update-question-draft-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-update-question-draft-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-answer-permission-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-answer-permission-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-plan-rollback-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-plan-rollback-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-roll-back-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-roll-back-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-list-rollback-prompts-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-list-rollback-prompts-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-adjust-feed-text-scale-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-adjust-feed-text-scale-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-interrupt-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-interrupt-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-deploy-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-deploy-response "wire-verbs" (alist))
(declare-function zettel-workspace-elisp-build "elisp-build" ())
(declare-function zettel-workspace-wire-encode-update-shutdown-schedule-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-update-shutdown-schedule-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-update-merge-queue-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-update-merge-queue-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-daemon-health-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-decode-daemon-health-response "wire-verbs" (alist))
(declare-function zettel-workspace-wire-encode-session-health-request "wire-verbs" (request))
(declare-function zettel-workspace-wire-encode-list-slash-commands-request "wire-host" (request))
(declare-function zettel-workspace-wire-decode-list-slash-commands-response "wire-host" (alist))
(declare-function zettel-workspace-wire-encode-report-composer-selection-request "wire-host" (request))
(declare-function zettel-workspace-wire-decode-report-composer-selection-response "wire-host" (alist))
(declare-function zettel-workspace-wire-encode-list-slack-channels-request "wire-host" (&optional request))
(declare-function zettel-workspace-wire-decode-list-slack-channels-response "wire-host" (alist))
(declare-function zettel-workspace-wire-decode-session-health-response "wire-verbs" (alist))

;;;; ---- The two generic paths ----

(defun zettel-workspace-rpc--serialize (encoder request)
  "Return the protojson text of REQUEST as produced by ENCODER.
ENCODER is the codec's base encode function for the request message; it
answers the alist that `json-serialize' turns into the wire body.  An
incomplete request never leaves this function — the encoder refuses it
first, which is the whole point of encoding before spawning anything."
  (json-serialize (zettel-workspace-wire-call 'encode encoder request)))

(cl-defun zettel-workspace-rpc--unary (conn method encoder decoder request
                                      &key on-response on-failure timeout)
  "Send REQUEST to METHOD on CONN and decode the answer.
ENCODER and DECODER are the codec's base functions for METHOD's request
and response messages.  ON-RESPONSE receives the decoded response plist;
ON-FAILURE receives a transport failure plist.  A response that arrives
but will not DECODE is a contract breach, not a transport failure: it is
logged at ERROR and reported through ON-FAILURE so the caller is never
left waiting on a callback that will not come."
  (let ((json (zettel-workspace-rpc--serialize encoder request))
        (log-scope
         (zettel-workspace--capture-log-scope
          '(:zettel-workspace-context "an unscoped RPC exchange is process-wide"))))
    ;; THE CALL GATE (host.el): a call about a workspace whose adopt onto
    ;; CONN is unanswered is held until that answer, every other call is
    ;; sent now.  So a call is sent here, at the gate's word, on the
    ;; connection the gate names.
    (let ((fail (lambda (detail)
                  (zettel-workspace--warn log-scope "elisp.rpc.transport-failure method={method} detail={detail}" :method (prin1-to-string method) :detail (prin1-to-string detail))
                  (when on-failure (funcall on-failure detail)))))
      (zettel-workspace-host-gate-call
       conn method request
       (lambda (target)
         (zettel-workspace--log log-scope "elisp.rpc.send method={method}" :method (prin1-to-string method))
         (zettel-workspace-rpc--send-unary target method json decoder log-scope
                                     on-response on-failure fail timeout))
       fail))))

;; ONLY THE CODEC'S REFUSAL MAKES A MESSAGE INVALID.  The handler a decoded
;; message is handed to runs outside the decode's guard: a handler that
;; signals (a frame follow onto a workspace with no tab, 2026-12-15) was
;; recorded as `push-invalid' and `response-invalid', every push and every
;; SelectWorkspace answer "undecodable" while the codec had accepted each
;; one, and the unary answer's ON-FAILURE then ran after its ON-RESPONSE.
;; A handler's own signal is the transport's to contain and record
;; (connect.el: `push-handler-error', `response-handler-error').

(defun zettel-workspace-rpc--decode (decoder alist on-invalid)
  "Decode ALIST with DECODER, answering a one-element list of the message.
A codec that signals is a refusal: ON-INVALID is called with the error
and the answer is nil.  The list form keeps a message that decodes to
nil apart from a refusal.  Nothing but the decode runs under the guard,
so the caller hands the message on outside it."
  (condition-case err
      (list (zettel-workspace-wire-call 'decode decoder alist))
    (error
     (funcall on-invalid err)
     nil)))

(defun zettel-workspace-rpc--send-unary (conn method json decoder log-scope
                                        on-response on-failure fail timeout)
  "Send the serialized JSON to METHOD on CONN and decode the answer with DECODER.
The transport half of `zettel-workspace-rpc--unary', run when the call gate
sends
the call.  LOG-SCOPE is the scope captured when the call was made;
ON-RESPONSE, ON-FAILURE and TIMEOUT are `zettel-workspace-rpc--unary='s, and
FAIL is its transport-failure path, which records the failure and answers
ON-FAILURE."
  (zettel-workspace-connect-unary
   conn method json
   :timeout timeout
   :on-response
   (lambda (alist)
     (when-let ((decoded
                 (zettel-workspace-rpc--decode
                  decoder alist
                  (lambda (err)
                    (zettel-workspace--error log-scope "elisp.rpc.response-invalid method={method} error={error} body={body}"
                                       :method (prin1-to-string method) :error (prin1-to-string err)
                                       :body (zettel-workspace-rpc--logged-body alist))
                    (when on-failure
                      (funcall on-failure
                               (list :kind :malformed :code nil :status 200
                                     :message (format "%s: undecodable response (%S)" method err))))))))
       (zettel-workspace--log log-scope "elisp.rpc.answer method={method} arm={arm}"
                        :method (prin1-to-string method) :arm (prin1-to-string (plist-get (car decoded) :arm)))
       (when on-response (funcall on-response (car decoded)))))
   :on-failure fail))

(defun zettel-workspace-rpc--unary-sync (conn method encoder decoder request &optional timeout)
  "Blocking form of `zettel-workspace-rpc--unary'; returns the decoded response.
Signals `zettel-workspace-connect-error' on a transport failure and whatever the
codec signals on an undecodable response — a synchronous caller wants the
failure in its own stack, not in a callback."
  (let ((json (zettel-workspace-rpc--serialize encoder request))
        (log-scope
         (zettel-workspace--capture-log-scope
          '(:zettel-workspace-context "an unscoped RPC exchange is process-wide"))))
    (zettel-workspace--log log-scope "elisp.rpc.send-sync method={method}" :method (prin1-to-string method))
    (let ((decoded (zettel-workspace-wire-call
                     'decode decoder
                     (zettel-workspace-connect-unary-sync conn method json timeout))))
      (zettel-workspace--log log-scope "elisp.rpc.answer-sync method={method} arm={arm}"
                       :method (prin1-to-string method) :arm (prin1-to-string (plist-get decoded :arm)))
      decoded)))

(defconst zettel-workspace-rpc--logged-body-chars 4000
  "How many characters of a dropped push's JSON its ERROR record carries.
The breach itself names the message, field and reason; the body is there
to show where in the push the field sat.  Written whole, a roster push is
about 2 MB: on 2026-11-20 Emacs refused 179 of them, the warnings files
grew by 363 MB, and the daemon's read of that deploy check's window
outlived its 3 s bound.")

(defun zettel-workspace-rpc--logged-body (alist)
  "Return ALIST printed for a dropped push's record, as a string.
A body longer than `zettel-workspace-rpc--logged-body-chars' is cut there and
ends by saying how many characters were left out
(`zettel-workspace--log-excerpt',
every record's one cut)."
  (zettel-workspace--log-excerpt (prin1-to-string alist) zettel-workspace-rpc--logged-body-chars))

(defun zettel-workspace-rpc--stream (conn method encoder decoder request on-push on-close
                                    &optional on-open)
  "Open server-streaming METHOD on CONN and decode each push.
A push that fails to decode (`zettel-workspace-rpc--decode') is logged at ERROR
\(`elisp.rpc.push-invalid') with the head of its JSON
\(`zettel-workspace-rpc--logged-body') and DROPPED —
the subscription survives, because the daemon is the authority and the
next push may well be sound.
An ON-PUSH that itself signals is contained by connect.el at the filter
boundary, which likewise keeps the stream open.
ON-OPEN, when given, is handed through UNTOUCHED: it is the transport's
acceptance instant (the HTTP 200 header block), which carries no message
and so needs no codec."
  (let ((json (zettel-workspace-rpc--serialize encoder request))
        (log-scope
         (zettel-workspace--capture-log-scope
          '(:zettel-workspace-context "an unscoped RPC exchange is process-wide"))))
    (zettel-workspace--info log-scope "elisp.rpc.stream-open method={method}" :method (prin1-to-string method))
    (zettel-workspace-connect-stream
     conn method json
     (lambda (alist)
       (when-let ((decoded
                   (zettel-workspace-rpc--decode
                    decoder alist
                    (lambda (err)
                      (zettel-workspace--error log-scope "elisp.rpc.push-invalid method={method} error={error} body={body}"
                                         :method (prin1-to-string method) :error (prin1-to-string err) :body (prin1-to-string (zettel-workspace-rpc--logged-body alist)))))))
         (funcall on-push (car decoded))))
     (lambda (outcome)
       (zettel-workspace--info log-scope "elisp.rpc.stream-close method={method} outcome={outcome}" :method (prin1-to-string method) :outcome (prin1-to-string (car outcome)))
       (when on-close (funcall on-close outcome)))
     (when on-open
       (lambda ()
         (zettel-workspace--info log-scope "elisp.rpc.stream-accepted method={method}" :method (prin1-to-string method))
         (funcall on-open))))))

;;;; ---- Unary verbs ----
;;
;; One pair (async, sync) per rpc.  The bodies are deliberately uniform:
;; the only per-rpc facts are the method name and the two codec functions,
;; and keeping them uniform is what makes a wrong pairing visible.

(defmacro zettel-workspace-rpc--defverb (name method encoder decoder docstring)
  "Define the async and `-sync' functions for rpc METHOD as NAME.
ENCODER and DECODER name the codec's base functions.  DOCSTRING describes
the rpc; the two generated functions extend it with their own contract."
  (declare (indent 1) (doc-string 5))
  (let ((sync-name (intern (concat (symbol-name name) "-sync"))))
    `(progn
       (cl-defun ,name (conn request &key on-response on-failure timeout)
         ,(concat docstring "

CONN is the connection, REQUEST the decoded request plist.  ON-RESPONSE
receives the decoded response plist (`:arm' `:success' or `:error');
ON-FAILURE receives a transport failure plist.  TIMEOUT overrides
`zettel-workspace-connect-unary-timeout-seconds'.")
         (zettel-workspace-rpc--unary conn ,method #',encoder #',decoder request
                                :on-response on-response
                                :on-failure on-failure
                                :timeout timeout))
       (defun ,sync-name (conn request &optional timeout)
         ,(concat docstring "

Blocking form: returns the decoded response plist, or signals
`zettel-workspace-connect-error' on a transport failure.")
         (zettel-workspace-rpc--unary-sync conn ,method #',encoder #',decoder request timeout)))))

(zettel-workspace-rpc--defverb zettel-workspace-rpc-register-workspace
  "RegisterWorkspace"
  zettel-workspace-wire-encode-register-workspace-request
  zettel-workspace-wire-decode-register-workspace-response
  "Hand the daemon a directory and receive the workspace identity it mints.
Idempotent by dir: re-registering after a reconnect or a daemon restart
reconciles to the same ref and answers one success.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-register-workspaces
  "RegisterWorkspaces"
  zettel-workspace-wire-encode-register-workspaces-request
  zettel-workspace-wire-decode-register-workspaces-response
  "Re-announce every directory Emacs holds in one call, one outcome per dir.
The daemon registers them one after another, each as RegisterWorkspace
would, and republishes the roster once: the link edges\=' walk, which as
one RegisterWorkspace per workspace raced a booting daemon\='s one state
database connection.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-select-workspace
  "SelectWorkspace"
  zettel-workspace-wire-encode-select-workspace-request
  zettel-workspace-wire-decode-select-workspace-response
  "Tell the daemon which workspace the user switched to.
The daemon stamps `current', records last-selected and clears the
workspace's attention marker; the roster stream reflects it.  Idempotent —
re-selecting the current workspace succeeds.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-answer-editor-evaluation
  "AnswerEditorEvaluation"
  zettel-workspace-wire-encode-answer-editor-evaluation-request
  zettel-workspace-wire-decode-answer-editor-evaluation-response
  "Answer an evaluation the daemon pushed on the host stream, by its token.
A late answer still succeeds: whether a caller still waited is the
daemon\='s to know.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-create-thread
  "CreateThread"
  zettel-workspace-wire-encode-create-thread-request
  zettel-workspace-wire-decode-create-thread-response
  "Start a learn chat thread from its first question.
The daemon names the thread after the question, brings its session up and
submits the question; the thread arrives through the roster push.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-report-recency-reach
  "ReportRecencyReach"
  zettel-workspace-wire-encode-report-recency-reach-request
  zettel-workspace-wire-decode-report-recency-reach-response
  "Tell the daemon how few presses of the recency walk reach each nearby tab.
The report replaces the daemon's whole reach, which the sidebar draws as
its open rows' gutters.  It belongs to Emacs's WatchDaemon stream: with
none standing it is refused, and the stream that comes back is reported
to again.  Idempotent.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-report-editor-focus
  "ReportEditorFocus"
  zettel-workspace-wire-encode-report-editor-focus-request
  zettel-workspace-wire-decode-report-editor-focus-response
  "Tell the daemon Emacs gained or lost desktop focus.
The daemon decides every desktop banner on the latest focus: a focused
Emacs gets none.  A report that is a focus GAIN claims the newest banner
the daemon held, in the same call: the success's `claim' arm is `banner'
naming its workspace, which Emacs selects, `nothing_held', or `no_gain'
for any other report.  The claim CONSUMES, so each banner steers one
return to Emacs at most.  The focus belongs to this Emacs's WatchDaemon
stream, so a report with no stream standing is refused (`no_emacs_stream')
and the next stream states its focus itself.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-report-latencies
  "ReportLatencies"
  zettel-workspace-wire-encode-report-latencies-request
  zettel-workspace-wire-decode-report-latencies-response
  "Report the editor's startup milestones to the daemon's metrics.
Every success arm acknowledges the batch; a refusal is a defect the same
batch would only repeat.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-report-vendor-spend
  "ReportVendorSpend"
  zettel-workspace-wire-encode-report-vendor-spend-request
  zettel-workspace-wire-decode-report-vendor-spend-response
  "Report the vendor calls of a headless run Emacs made to the daemon's
spend metrics.  A report is sent once; one a daemon restart loses is lost,
never sent twice.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-get-workspace-status
  "GetWorkspaceStatus"
  zettel-workspace-wire-encode-get-workspace-status-request
  zettel-workspace-wire-decode-get-workspace-status-response
  "Ask the daemon for a workspace's status, open or finished.
Emacs reads only its standing: whether the workspace is still open.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-report-user-interaction
  "ReportUserInteraction"
  zettel-workspace-wire-encode-report-user-interaction-request
  zettel-workspace-wire-decode-report-user-interaction-response
  "Tell the daemon the user interacted with this workspace.
The one input the daemon draws viewed and recency from: its roster row goes
PARTIAL on the status it stands on until that status changes, and its
interaction instant orders the recency walk.  Idempotent.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-report-page-unloading
  "ReportPageUnloading"
  zettel-workspace-wire-encode-report-page-unloading-request
  zettel-workspace-wire-decode-report-page-unloading-response
  "Tell the daemon Emacs is about to unload this workspace's page on purpose.
The daemon then awaits the page's web hop instead of drawing its closing
stream as a broken link, so an unloaded page never changes the
workspace's status.  Emacs unloads only once this answers success.
Idempotent.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-report-page-state
  "ReportPageState"
  zettel-workspace-wire-encode-report-page-state-request
  zettel-workspace-wire-decode-report-page-state-response
  "Tell the daemon whether the web view holds this workspace's page, and why.
A load or an unload is counted once; a restatement of what stands is
counted never.  The daemon's page metrics and the sidebar's loaded-page
count read it.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-adopt-host-workspace
  "AdoptHostWorkspace"
  zettel-workspace-wire-encode-adopt-host-workspace-request
  zettel-workspace-wire-decode-adopt-host-workspace-response
  "Claim a released workspace on a SUCCESSOR daemon during a handover.
Called on the NEW connection after the old daemon's host stream pushed
`transferred'; the old stream is cancelled only once this succeeds.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-create-workspace
  "CreateWorkspace"
  zettel-workspace-wire-encode-create-workspace-request
  zettel-workspace-wire-decode-create-workspace-response
  "Ask the daemon to create a workspace.
Emacs holds no creation machinery: the request carries the facts and the
resulting workspace arrives through the roster stream, not through this
answer.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-validate-workspace-name
  "ValidateWorkspaceName"
  zettel-workspace-wire-encode-validate-workspace-name-request
  zettel-workspace-wire-decode-validate-workspace-name-response
  "Ask the daemon whether a supplied workspace name keeps its naming rule.
A read: the success\='s verdict is `legal\=' or the create\='s own
`invalid_name\=' shape, so the rule lives in the daemon alone.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-list-creation-models
  "ListCreationModels"
  zettel-workspace-wire-encode-list-creation-models-request
  zettel-workspace-wire-decode-list-creation-models-response
  "Ask the daemon which models a create in a repository may name.
A read: the success names the creating login and its catalog, or says the
login has none yet.  CreateWorkspace refuses any other model.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-register-repository
  "RegisterRepository"
  zettel-workspace-wire-encode-register-repository-request
  zettel-workspace-wire-decode-register-repository-response
  "Hand the daemon ANY path inside a repository and receive the repository
identity it resolves and mints.
Idempotent by the resolved main-worktree dir: re-registering answers one
success carrying the same ref, with `already-known' set.  A repository
registered this way has NO workspace; it appears on the roster as an empty
section, and every later create can name it.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-forget-repository
  "ForgetRepository"
  zettel-workspace-wire-encode-forget-repository-request
  zettel-workspace-wire-decode-forget-repository-response
  "Make the daemon stop knowing the repository holding a path.
Every workspace of the repository is stood down and its record deleted;
no file, worktree or branch is touched.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-open-workspace
  "OpenWorkspace"
  zettel-workspace-wire-encode-open-workspace-request
  zettel-workspace-wire-decode-open-workspace-response
  "Re-open a finished workspace, named by the ref of its finished roster row.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-list-workspace-transcripts
  "ListWorkspaceTranscripts"
  zettel-workspace-wire-encode-list-workspace-transcripts-request
  zettel-workspace-wire-decode-list-workspace-transcripts-response
  "Ask for every vendor conversation filed under a workspace's own directory.
PULL, NOT PUSH: the answer is a list a person reads once while choosing,
and it costs nothing to ask -- the shim reads the transcripts\' own lines,
starting no query and making no model call.  An EMPTY list is a success.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-bind-workspace-session
  "BindWorkspaceSession"
  zettel-workspace-wire-encode-bind-workspace-session-request
  zettel-workspace-wire-decode-bind-workspace-session-response
  "Point a workspace at a different vendor conversation in its own directory.
IT IS A SESSION SWAP: the daemon ends the current session and starts one
on the named conversation through the ORDINARY resume, so a cold
conversation comes up parked at its cold gate.  The id is an ECHO of a
value `ListWorkspaceTranscripts\' served; a client never invents one.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-kill-workspace
  "KillWorkspace"
  zettel-workspace-wire-encode-kill-workspace-request
  zettel-workspace-wire-decode-kill-workspace-response
  "Kill a workspace's session by force.  The workspace stays open.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-finish-workspace
  "FinishWorkspace"
  zettel-workspace-wire-encode-finish-workspace-request
  zettel-workspace-wire-decode-finish-workspace-response
  "End a workspace: land it (enqueue its deploy), or finish it now.
A finish now is delivered or abandoned.  Emacs holds no deploy state
whatsoever.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-restart-workspace
  "RestartWorkspace"
  zettel-workspace-wire-encode-restart-workspace-request
  zettel-workspace-wire-decode-restart-workspace-response
  "Restart a workspace's session, optionally forcing through a live turn.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-set-workspace-priority
  "SetWorkspacePriority"
  zettel-workspace-wire-encode-set-workspace-priority-request
  zettel-workspace-wire-decode-set-workspace-priority-response
  "Set or clear a workspace's priority.
Clearing is the ABSENCE of the priority field, never a sentinel value.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-retry-vendor-error
  "RetryVendorError"
  zettel-workspace-wire-encode-retry-vendor-error-request
  zettel-workspace-wire-decode-retry-vendor-error-response
  "Ask the workspace's shim for its scheduled vendor-error retry now.
RET in an empty composer sends it: nothing goes out as content, and the
shim's own continue prompt is the retry.  The answer's arm is what the
shim judged: retried, nothing scheduled, busy or ended.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-send-backlogged-keepalives
  "SendBackloggedKeepalives"
  zettel-workspace-wire-encode-send-backlogged-keepalives-request
  zettel-workspace-wire-decode-send-backlogged-keepalives-response
  "Send one keep-alive to every backlogged workspace's session.
Daemon-scoped: nothing names a workspace.  Each cadence stays held; the
keep-alive's answer moves each cache's lapse later, which reaches the
backlog's countdown on the roster stream.  The success reports
each backlogged workspace's outcome; only an unreadable registry is an error.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-set-workspace-backlogged
  "SetWorkspaceBacklogged"
  zettel-workspace-wire-encode-set-workspace-backlogged-request
  zettel-workspace-wire-decode-set-workspace-backlogged-response
  "Move a workspace into the sidebar's backlog, or back out of it.
A backlogged workspace keeps its session and its tab; the roster push that
follows takes its tab off the bar's drawing, numbering and navigation.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-list-merged-workspaces
  "ListMergedWorkspaces"
  zettel-workspace-wire-encode-list-merged-workspaces-request
  zettel-workspace-wire-decode-list-merged-workspaces-response
  "Fetch one page of merged workspaces\=' rows, ten to a page.
A merged workspace is in no roster stream, so its row is paged here; the
answer names the merged set it was resolved from.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-update-sidebar-view
  "UpdateSidebarView"
  zettel-workspace-wire-encode-update-sidebar-view-request
  zettel-workspace-wire-decode-update-sidebar-view-response
  "Fold or unfold one of the sidebar's sections.
The fold is the daemon's view state, so every page draws it; the roster
push that follows carries it.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-swap-workspaces
  "SwapWorkspaces"
  zettel-workspace-wire-encode-swap-workspaces-request
  zettel-workspace-wire-decode-swap-workspaces-response
  "Exchange two workspaces' places in the registry order.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-move-workspace
  "MoveWorkspace"
  zettel-workspace-wire-encode-move-workspace-request
  zettel-workspace-wire-decode-move-workspace-response
  "Move one workspace onto another's tab, the tabs between shifting over.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-submit-prompt
  "SubmitPrompt"
  zettel-workspace-wire-encode-submit-prompt-request
  zettel-workspace-wire-decode-submit-prompt-response
  "Submit the composer's prompt to a workspace's session.
The request carries the `UserSaid' content, an idempotency key and the
REQUIRED origin naming the send site.  There is no precondition: the
daemon starts or revives the session implicitly and answers with its own
refusal arms when it will not run the prompt.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-edit-held-prompt
  "EditHeldPrompt"
  zettel-workspace-wire-encode-edit-held-prompt-request
  zettel-workspace-wire-decode-edit-held-prompt-response
  "Commit or cancel the edit of a held prompt this composer is editing.
The request names the held prompt by the TurnId the host view's standing
edit carried, and its `action' arm is the step: `commit' replaces the
prompt's content whole (it keeps its queue place and is reclassified),
`cancel' ends the edit with the content unchanged.  The begin is the
webapp tray card's own; the resulting state arrives on the host stream.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-update-held-prompt
  "UpdateHeldPrompt"
  zettel-workspace-wire-encode-update-held-prompt-request
  zettel-workspace-wire-decode-update-held-prompt-response
  "Release (\"Send now\") or drop a held prompt, named by its TurnId.
The request's `action' arm is the action: `release' delivers the prompt at
once, `drop' discards it.  The held section's new state arrives on the feed.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-update-question-draft
  "UpdateQuestionDraft"
  zettel-workspace-wire-encode-update-question-draft-request
  zettel-workspace-wire-decode-update-question-draft-response
  "Click one option of, or confirm, a standing question card.
The request names the card by the row the host view's standing ask
carried and the shown question by its served text; a `pick' names the
option by its served label.  The card's new state arrives on the feed.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-answer-permission
  "AnswerPermission"
  zettel-workspace-wire-encode-answer-permission-request
  zettel-workspace-wire-decode-answer-permission-response
  "Press one button of a standing consent card.
The request names the card by the row the host view's standing ask
carried; the answer is allow once, allow with standing, or deny with no
reason.  The card's new state arrives on the feed.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-report-composer-entries
  "ReportComposerEntries"
  zettel-workspace-wire-encode-report-composer-entries-request
  zettel-workspace-wire-decode-report-composer-entries-response
  "Report the entry labels a workspace's composer holds, and the one point is on.
The daemon answers with state: the node point's entry answers on the
feed's watch, and the labels answering nothing on the host view.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-find-entry-neighbor
  "FindEntryNeighbor"
  zettel-workspace-wire-encode-find-entry-neighbor-request
  zettel-workspace-wire-decode-find-entry-neighbor-response
  "Ask which label a line opened beside an entry line answers.
The daemon finds the entry's next or previous node in the tree it targets.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-select-feed-row
  "SelectFeedRow"
  zettel-workspace-wire-encode-select-feed-row-request
  zettel-workspace-wire-decode-select-feed-row-response
  "Move or clear a workspace's feed selection.
The request carries the workspace ref and a MOVE: a step through the final
responses or through the prompts a rollback can reach (each `:older' or
`:newer'), or a clear.  The daemon owns the ordered rows and the selection,
so it computes where a step lands (from no selection `:older' starts at
the newest row and `:newer' at the oldest; `:older' wraps past the oldest,
and `:newer' past the newest ends the selection at the feed's tail),
pushes the result to the webapp and to the host watch, and acks the
outcome here.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-open-feed-image
  "OpenFeedImage"
  zettel-workspace-wire-encode-open-feed-image-request
  zettel-workspace-wire-decode-open-feed-image-response
  "Open one image large over a workspace's feed.
The request carries the workspace ref and the image: from Emacs, the
composer's ImageBlock.  The daemon holds the workspace's overlay and pushes
it to the webapp on the root feed's watch; the ack is empty.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-plan-rollback
  "PlanRollback"
  zettel-workspace-wire-encode-plan-rollback-request
  zettel-workspace-wire-decode-plan-rollback-response
  "Say what a rollback of a workspace's conversation would do.
The request carries the workspace ref and whether files are restored too;
the daemon answers a plan (its opaque token, the target prompt, the files
choice and every side effect) for the user to confirm, or that there is
nothing to roll back.  Planning changes nothing.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-list-rollback-prompts
  "ListRollbackPrompts"
  zettel-workspace-wire-encode-list-rollback-prompts-request
  zettel-workspace-wire-decode-list-rollback-prompts-response
  "List the prompts a rollback of a workspace's conversation can reach.
The request carries the workspace ref; the daemon answers them newest
first, each with its row (handed back to PlanRollback to name it), its
whole text, when it was sent, and how full the context was just before it
\(the count and its fill of the topbar chip's window).  Listing changes
nothing.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-roll-back
  "RollBack"
  zettel-workspace-wire-encode-roll-back-request
  zettel-workspace-wire-decode-roll-back-response
  "Perform a rollback plan the user confirmed.
The request echoes the plan's token verbatim; the daemon refuses a plan
that no longer describes what would happen.  On success it answers the
prompt rolled back, for the composer to hold again.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-adjust-feed-text-scale
  "AdjustFeedTextScale"
  zettel-workspace-wire-encode-adjust-feed-text-scale-request
  zettel-workspace-wire-decode-adjust-feed-text-scale-response
  "Nudge the feed text zoom one small step up or down.
The request carries only a DIRECTION (`:increase' or `:decrease'): the
scale is a single daemon-global preference, so there is no workspace ref
and no error arms.  The daemon applies a fixed small step, clamps the
result, persists it, and pushes it to every open feed's watch; the
response carries the clamped `:scale' now in force for the caller to
echo.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-interrupt
  "Interrupt"
  zettel-workspace-wire-encode-interrupt-request
  zettel-workspace-wire-decode-interrupt-response
  "Stop running work in a workspace: the one \"stop that\" verb.
THE ARM IS THE TARGET -- `turn' interrupts the running vendor query,
`all_agents' the fan-wide stop -- and the response's ARM IS THE OUTCOME.
`nothing_running' is a SUCCESS arm (the session was already quiet), while
the refusal arms live in the error oneof; a turn stop with live detached
agents is refused once as `confirm_required' and answered by re-sending
with `confirm_agents' set.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-update-shutdown-schedule
  "UpdateShutdownSchedule"
  zettel-workspace-wire-encode-update-shutdown-schedule-request
  zettel-workspace-wire-decode-update-shutdown-schedule-response
  "Schedule, cancel or immediately trigger the daemon's shutdown.
This is how Emacs stops a daemon; Emacs never kills a daemon that answers.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-update-persistent-wifi-mode
  "UpdatePersistentWifiMode"
  zettel-workspace-wire-encode-update-persistent-wifi-mode-request
  zettel-workspace-wire-decode-update-persistent-wifi-mode-response
  "Turn the machine's persistent wifi mode (lid-closed operation) on, off or over.
Daemon-scoped: nothing names a workspace.  A toggle is resolved by the
daemon from the mode it reads under its own lock.  Only a refused power
step is an error; the hotspot and display steps report how they went
inside the success.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-report-unconfigured-feature
  "ReportUnconfiguredFeature"
  zettel-workspace-wire-encode-report-unconfigured-feature-request
  zettel-workspace-wire-decode-report-unconfigured-feature-response
  "Say a workspace met a feature the user has not configured.
The daemon's Configuration Monitor tells that workspace once per feature:
a red-bordered notice in its feed that its agent reads too.  The success
is empty; the four handover arms are its refusals.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-update-remote-control-mode
  "UpdateRemoteControlMode"
  zettel-workspace-wire-encode-update-remote-control-mode-request
  zettel-workspace-wire-decode-update-remote-control-mode-response
  "Turn a workspace's remote control on, off or over.
Remote control makes the workspace's session reachable from claude.ai.
The mode is the daemon's, persisted per workspace; a toggle is resolved by
the daemon from the mode it reads at that moment.  The success carries the
mode the request left; `vendor_refused' is an error arm although the mode
is still recorded as asked.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-deploy
  "Deploy"
  zettel-workspace-wire-encode-deploy-request
  zettel-workspace-wire-decode-deploy-response
  "Ask the daemon to put the checkout's current source into service.
The daemon builds every component, decides what is out of date by content
hash and restarts or reloads exactly that.  An unforced deploy ENDS NO
TURN; `:force' does not wait for in-flight work.  The answer is the
deploy's DECISIONS, one outcome per component, not its completion.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-update-merge-queue
  "UpdateMergeQueue"
  zettel-workspace-wire-encode-update-merge-queue-request
  zettel-workspace-wire-decode-update-merge-queue-response
  "Pause, resume or evict an entry from the daemon's merge queue.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-daemon-health
  "DaemonHealth"
  zettel-workspace-wire-encode-daemon-health-request
  zettel-workspace-wire-decode-daemon-health-response
  "Ask the daemon for its own health verdict and standing faults.
ANY answer — healthy or unhealthy — proves a daemon is there; only a
transport failure means there is not one.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-session-health
  "SessionHealth"
  zettel-workspace-wire-encode-session-health-request
  zettel-workspace-wire-decode-session-health-response
  "Ask the daemon for one workspace session's health verdict and faults.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-list-slash-commands
  "ListSlashCommands"
  zettel-workspace-wire-encode-list-slash-commands-request
  zettel-workspace-wire-decode-list-slash-commands-response
  "Ask the daemon for every slash command one workspace's runtime answers.
The answer is the catalog the workspace's session last stated, or
`unstated' when none has been: the composer's completion source.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-report-composer-selection
  "ReportComposerSelection"
  zettel-workspace-wire-encode-report-composer-selection-request
  zettel-workspace-wire-decode-report-composer-selection-response
  "Tell the daemon the reader just took a candidate from a composer's completion.
The daemon records it as the newest of its kind and pushes the restated
record on every host stream: the order every composer's completions
follow.")

(zettel-workspace-rpc--defverb zettel-workspace-rpc-list-slack-channels
  "ListSlackChannels"
  zettel-workspace-wire-encode-list-slack-channels-request
  zettel-workspace-wire-decode-list-slack-channels-response
  "Ask the daemon for every Slack channel the user is a member of.
The answer is the list the daemon last read, `pending' while its first
read runs, or the error arm when no read has succeeded: the composer's
`#' completion source.")

;;;; ---- Streams ----

(defun zettel-workspace-rpc-watch-host-workspace (conn ref on-push on-close &optional on-open)
  "Subscribe to the host view of the workspace named by REF on CONN.
REF is the decoded `WorkspaceRef' plist `(:id ... :dir ...)', echoed
verbatim from registration or the roster and never built from a path.  The
request names this Emacs (`zettel-workspace-editor-instance'), because the
daemon
scopes what this editor reports of the workspace's page to this editor's
own host streams of it; it is built HERE, so no host stream Emacs opens can
go without it.  The daemon sends a snapshot first, then whole-replaces per
push.  ON-PUSH
receives the decoded push plist (the `host' / `notification' /
`transferred' / `reload_webapp' / `open_in_editor' oneof).  Cancelling the
returned stream IS the graceful unsubscribe.  ON-OPEN, when given, runs
once the subscription is ACCEPTED (the HTTP 200 header block), before any
push."
  (zettel-workspace-rpc--stream
   conn "WatchHostWorkspace"
   #'zettel-workspace-wire-encode-watch-host-workspace-request
   #'zettel-workspace-wire-decode-watch-host-workspace-response
   (list :workspace ref :editor (zettel-workspace-editor-instance))
   on-push on-close on-open))

(defun zettel-workspace-rpc-watch-daemon (conn on-push on-close &optional on-open)
  "Subscribe to CONN's daemon-scoped host stream.
Carries the graceful-shutdown announcement, the drain schedule and a
deploy's elisp reload, and nothing workspace-scoped.  The request names
this client as EMACS and states the elisp it has loaded
\(`zettel-workspace-elisp-build'), because every process reports its build when
it connects; it is built HERE, so no WatchDaemon Emacs opens can go without
it.  The request also states whether Emacs is focused right now
\(`zettel-workspace--emacs-focused-p'), because the daemon decides every desktop
banner on that focus from the stream's first instant; later changes go by
`zettel-workspace-rpc-report-editor-focus'.  ON-PUSH receives the decoded push
plist; ON-OPEN, when given, runs once the stream is ACCEPTED — which is
what the link keys its up hooks on, since a healthy daemon may send no
daemon-scoped push for hours."
  (zettel-workspace-rpc--stream
   conn "WatchDaemon"
   #'zettel-workspace-wire-encode-watch-daemon-request
   #'zettel-workspace-wire-decode-watch-daemon-response
   (list :client (list :arm :emacs
                       :value (list :elisp-build (zettel-workspace-elisp-build)
                                    :focus (zettel-workspace-wire-editor-focus
                                            (zettel-workspace--emacs-focused-p))
                                    :instance (zettel-workspace-editor-instance)
                                    :pid (emacs-pid))))
   on-push on-close on-open))

(defun zettel-workspace-rpc-open-tabs (conn workspaces on-push on-close)
  "Ask CONN's daemon to open WORKSPACES, a list of OpenTabsWorkspace plists.
Each is `(:workspace REF :page ONEOF)', REF echoed from the roster and the
page arm `:loading' or `:none'.  ON-PUSH receives each decoded frame (the
`step' / `opened' / `finished' oneof); the stream ends after `finished'.
ON-CLOSE receives the transport's outcome, as `zettel-workspace-connect-stream'
documents."
  (zettel-workspace-rpc--stream
   conn "OpenTabs"
   #'zettel-workspace-wire-encode-open-tabs-request
   #'zettel-workspace-wire-decode-open-tabs-response
   (list :workspaces workspaces)
   on-push on-close))

(defun zettel-workspace-editor-instance ()
  "Return THIS Emacs process's identity, as `WatchDaemonEmacs.instance' states it.
Every request that names its editor names this one value: the host
streams, the page reports, and each page's own stream, through its URL
\(`zettel-workspace-frontend-webview-url').
Minted from the process id and the instant the process began
\(`before-init-time'), so it is the same on every WatchDaemon this Emacs
opens -- a reconnect, a daemon restart, a hot reload of this file -- and
different after a full Emacs restart.  Opaque to the daemon, which only
compares it."
  (format "emacs-%d-%s" (emacs-pid)
          (format-time-string "%s.%N" (or before-init-time
                                          (error "zettel: before-init-time is unset")))))

(defun zettel-workspace-rpc-watch-workspace-roster (conn on-push on-close &optional on-open)
  "Subscribe to the whole workspace roster on CONN.
The roster is the one source of Emacs's tabs and their paint; the request
message is empty and each push is the whole view.  ON-PUSH receives the
decoded roster push plist; ON-OPEN, when given, runs once the stream is
ACCEPTED."
  (zettel-workspace-rpc--stream
   conn "WatchWorkspaceRoster"
   #'zettel-workspace-wire-encode-watch-workspace-roster-request
   #'zettel-workspace-wire-decode-watch-workspace-roster-response
   nil
   on-push on-close on-open))

(provide 'rpc)

;;; rpc.el ends here
