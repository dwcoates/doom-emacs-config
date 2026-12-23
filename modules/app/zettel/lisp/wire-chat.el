;;; wire-chat.el --- the chat verbs' codec -*- lexical-binding: t; -*-

;;; Commentary:

;; The codec of the two chat verbs Emacs sends: CreateThread (`SPC TAB t')
;; and the daemon's push asking for a new thread's prompt
;; (`DaemonNewThreadRequested', decoded in wire-host.el's WatchDaemon arm
;; list).  The rest of the chat (the view, its gestures) is the webapp's.

;;; Code:

(require 'cl-lib)

(declare-function zettel-workspace-wire--fail "wire-common" (message-name field reason))
(declare-function zettel-workspace-wire--encoded "wire-common" (message-name value))
(declare-function zettel-workspace-wire--object "wire-common" (message-name value))
(declare-function zettel-workspace-wire--check-keys "wire-common" (message-name object keys))
(declare-function zettel-workspace-wire--decoded "wire-common" (message-name value))
(declare-function zettel-workspace-wire--decode-empty "wire-common" (message-name value))
(declare-function zettel-workspace-wire--decode-message "wire-common" (message-name field object decoder))
(declare-function zettel-workspace-wire--decode-string "wire-common" (message-name field object))
(declare-function zettel-workspace-wire--decode-oneof "wire-common" (message-name oneof object arms &optional unset-legal))
(declare-function zettel-workspace-wire-decode-workspace-ref "wire-common" (value))

;;;; ---- CreateThread ----

(defun zettel-workspace-wire-encode-create-thread-request (value)
  "Encode the CreateThreadRequest plist VALUE `(:question TEXT)'.
TEXT is the thread's first question, as typed; a blank one is refused here,
before the send: a thread starts from a question."
  (let ((text (plist-get value :question)))
    (unless (and (stringp text) (not (string-empty-p (string-trim text))))
      (zettel-workspace-wire--fail "CreateThreadRequest" 'question "a thread starts from a question"))
    (zettel-workspace-wire--encoded
     "CreateThreadRequest"
     (list (cons 'question (list (cons 'text text)))))))

(defun zettel-workspace-wire-decode-create-thread-success (value)
  "Decode VALUE as `CreateThreadSuccess', a plist `(:thread REF)'."
  (let ((object (zettel-workspace-wire--object "CreateThreadSuccess" value)))
    (zettel-workspace-wire--check-keys "CreateThreadSuccess" object '(thread))
    (zettel-workspace-wire--decoded
     "CreateThreadSuccess"
     (list :thread (zettel-workspace-wire--decode-message
                    "CreateThreadSuccess" 'thread object #'zettel-workspace-wire-decode-workspace-ref)))))

(defun zettel-workspace-wire-decode-create-thread-creation-failed (value)
  "Decode VALUE as `CreateThreadCreationFailed', a plist `(:detail TEXT)'."
  (let ((object (zettel-workspace-wire--object "CreateThreadCreationFailed" value)))
    (zettel-workspace-wire--check-keys "CreateThreadCreationFailed" object '(detail))
    (zettel-workspace-wire--decoded
     "CreateThreadCreationFailed"
     (list :detail (zettel-workspace-wire--decode-string "CreateThreadCreationFailed" 'detail object)))))

(defun zettel-workspace-wire-decode-create-thread-error (value)
  "Decode VALUE as `CreateThreadError', a plist `(:cause ONEOF)'."
  (let ((object (zettel-workspace-wire--object "CreateThreadError" value)))
    (zettel-workspace-wire--check-keys "CreateThreadError" object '(creationFailed))
    (zettel-workspace-wire--decoded
     "CreateThreadError"
     (list :cause (zettel-workspace-wire--decode-oneof
                   "CreateThreadError" 'cause object
                   '((creationFailed :creation-failed zettel-workspace-wire-decode-create-thread-creation-failed)))))))

(defun zettel-workspace-wire-decode-create-thread-response (value)
  "Decode VALUE as `CreateThreadResponse'.  THE ARM IS THE OUTCOME."
  (let ((object (zettel-workspace-wire--object "CreateThreadResponse" value)))
    (zettel-workspace-wire--check-keys "CreateThreadResponse" object '(success error))
    (zettel-workspace-wire--decoded
     "CreateThreadResponse"
     (zettel-workspace-wire--decode-oneof
      "CreateThreadResponse" 'result object
      '((success :success zettel-workspace-wire-decode-create-thread-success)
        (error :error zettel-workspace-wire-decode-create-thread-error))))))

;;;; ---- The daemon's new-thread push ----

(defun zettel-workspace-wire-decode-daemon-new-thread-requested (value)
  "Decode VALUE as the empty `DaemonNewThreadRequested'.
The sidebar's new-thread button was clicked: open the new-thread prompt."
  (zettel-workspace-wire--decode-empty "DaemonNewThreadRequested" value))

(provide 'wire-chat)

;;; wire-chat.el ends here
