;;; threads.el --- learn chat threads from Emacs -*- lexical-binding: t; -*-

;;; Commentary:

;; A LEARN CHAT THREAD is a chat whose questions and answers land in the
;; knowledge graph (docs/knowledge-graph/PLAN.md).  To the daemon it is a
;; kind of workspace, so Emacs opens one as it opens any workspace -- a
;; perspective, its page, its composer -- from the roster's thread section
;; (roster.el), but never draws it on the tab bar and never cycles to it.
;; Emacs's composer is the chat's input; the webapp draws the chat.
;;
;; WHAT THIS FILE OWNS, the three ways to a thread (owner ruling, 2026-10-24):
;;
;;   `SPC TAB t'  a new thread, from a question read in the minibuffer, as a
;;                one-shot's commission is read;
;;   `SPC TAB T'  the thread last asked a question;
;;   `SPC TAB .'  a thread picked by name.
;;
;; `SPC SPC' (`zettel-workspace-switch-sidebar-app', commands.el) reaches the
;; thread viewed last, or this file's new-thread prompt when none is fresh.
;; `SPC C-SPC' (`zettel-workspace-thread-send-background') asks that same thread a
;; question without leaving the workspace the frame is on.
;;
;; and the daemon's push asking for the new-thread prompt, which the
;; sidebar's new-thread button sends (`DaemonNewThreadRequested').
;;
;; A NEW THREAD OPENS (owner ruling, 2026-10-24: "on Enter the new thread
;; opens in the webapp"), unlike a new workspace: the daemon selects it, and
;; the roster's `current' moves the frame onto it once its workspace is open.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'subr-x)

(declare-function zettel-workspace-host-request-switch "host" (target trigger &optional name narrow-keys))
(declare-function zettel-workspace--global-state-file "core" (relative))
(declare-function zettel-workspace--open-requested-prompt "workspace" (scope label key command))
(declare-function zettel-workspace-verbs--read-required-prompt "verbs" (prompt-text refusal &optional history-file))
(declare-function zettel-workspace--send "input" (origin &optional prompt ws force-metaprompt))
(declare-function zettel-workspace--sidebar-app-last-thread "commands" ())
(declare-function zettel-workspace-link-primary "daemon-link" ())
(declare-function zettel-workspace-rpc-create-thread "rpc" (conn request &rest keys))
(declare-function zettel-workspace-roster-threads "roster" (&optional roster))
(defvar zettel-workspace-roster-view)
(defvar zettel-workspace-roster-update-functions)

(defconst zettel-workspace-threads--log-scope
  '(:zettel-workspace-central "a thread is created and picked from no workspace of its own")
  "The central log scope every thread command records under.")

(defconst zettel-workspace-threads--history-basename "thread-question-history.el"
  "The file, under the global state directory, holding new threads' questions.")

(defun zettel-workspace-threads--history-file ()
  "Return the file the new-thread prompt keeps its history in."
  (zettel-workspace--global-state-file zettel-workspace-threads--history-basename))

;;;; ---- A new thread ----

(defun zettel-workspace-thread-new ()
  "Start a learn chat thread from a question read in the minibuffer.
Bound to `SPC TAB t\='.  The daemon names the thread after the question,
brings its session up, asks the question and selects the thread, which the
frame follows once its workspace is open."
  (interactive)
  (let ((question (zettel-workspace-verbs--read-required-prompt
                   "New thread: " "a thread starts from a question"
                   (zettel-workspace-threads--history-file))))
    (zettel-workspace-threads--create question)))

(defun zettel-workspace-threads--create (question)
  "Ask the daemon to start a thread from QUESTION."
  (let ((conn (zettel-workspace-link-primary)))
    (unless conn
      (zettel-workspace--warn zettel-workspace-threads--log-scope "elisp.threads.create-unsent reason=no-daemon")
      (user-error "zettel: no daemon is connected to start the thread"))
    (zettel-workspace--info zettel-workspace-threads--log-scope "elisp.threads.create chars={chars}" :chars (length question))
    (message "[zettel] Starting a thread…")
    (zettel-workspace-rpc-create-thread
     conn (list :question question)
     :on-response #'zettel-workspace-threads--created
     :on-failure
     (lambda (failure)
       (zettel-workspace--error zettel-workspace-threads--log-scope "elisp.threads.create-failed failure={failure}" :failure (prin1-to-string failure))
       (message "[zettel] The thread was not started: the daemon could not be reached")))))

(defun zettel-workspace-threads--created (response)
  "Report the CreateThread RESPONSE."
  (pcase (plist-get response :arm)
    (:success
     (let* ((ref (plist-get (plist-get response :value) :thread))
            (name (file-name-nondirectory (directory-file-name (plist-get ref :dir)))))
       (zettel-workspace--info zettel-workspace-threads--log-scope "elisp.threads.created id={id} name={name}"
                         :id (plist-get ref :id) :name name)
       (message "[zettel] Thread %s started" name)))
    (:error
     (let* ((cause (plist-get (plist-get response :value) :cause))
            (detail (plist-get (plist-get cause :value) :detail)))
       (zettel-workspace--warn zettel-workspace-threads--log-scope "elisp.threads.create-refused arm={arm} detail={detail}"
                         :arm (prin1-to-string (plist-get cause :arm)) :detail detail)
       (message "[zettel] The thread was not started: %s" detail)))
    (arm
     (zettel-workspace--error zettel-workspace-threads--log-scope "elisp.threads.create-unknown-arm arm={arm}" :arm (prin1-to-string arm))
     (message "[zettel] The daemon answered the new thread with %S" arm))))

(defun zettel-workspace-thread-requested ()
  "Open the new-thread prompt the daemon asked for (the sidebar's button).
Called from the daemon link's process filter, so the prompt is opened from
a timer, and held while another minibuffer is open."
  (zettel-workspace--open-requested-prompt
   zettel-workspace-threads--log-scope "new-thread prompt" 'new-thread
   #'zettel-workspace-thread-new))

;;;; ---- A question to the last thread, in the background ----

(defun zettel-workspace-thread-send-background ()
  "Ask the thread viewed last a question, staying where the frame is.
Bound to `SPC C-SPC'.  Like `SPC SPC' (`zettel-workspace-switch-sidebar-app') it
targets the open thread viewed most recently, but it only submits the
question read in the minibuffer: the frame is never switched to the thread.
With no open thread the press is refused before the question is read."
  (interactive)
  (let ((thread (zettel-workspace--sidebar-app-last-thread)))
    (unless thread
      (zettel-workspace--warn zettel-workspace-threads--log-scope "elisp.threads.background-send-refused reason=no-thread")
      (user-error "zettel: there is no thread yet; SPC TAB t starts one"))
    (let ((question (zettel-workspace-verbs--read-required-prompt
                     (format "Ask %s: " thread) "a question to a thread must not be blank"
                     (zettel-workspace-threads--history-file))))
      (zettel-workspace--info zettel-workspace-threads--log-scope
                        "elisp.threads.background-send thread={thread} chars={chars}" :thread thread :chars (length question))
      (zettel-workspace--send :command-thread-background question thread)
      (message "[zettel] Asked %s" thread))))

;;;; ---- Opening a thread ----

(defun zettel-workspace-threads--open (row trigger)
  "Switch to the workspace of the thread ROW, recording TRIGGER.
A thread is visible only while it is the selection
\(frontend.v1.RosterRowVisibility), so the one asked for usually has no
workspace here yet: the switch is requested by its ref, and the roster
push that marks it selected opens it
\(`zettel-workspace-host-request-switch')."
  (zettel-workspace--info zettel-workspace-threads--log-scope "elisp.threads.open id={id} name={name} trigger={trigger}"
                    :id (plist-get (plist-get row :thread) :id) :name (plist-get row :name) :trigger trigger)
  (zettel-workspace-host-request-switch (plist-get row :thread) trigger))

(defun zettel-workspace-thread-recent ()
  "Open the thread last asked a question (`SPC TAB T\=')."
  (interactive)
  (let ((rows (zettel-workspace-roster-threads)))
    (unless rows
      (user-error "zettel: there is no thread yet; SPC TAB t starts one"))
    (zettel-workspace-threads--open (car rows) 'thread-recent)))

;;;; ---- Opening Chats from outside Emacs (Gippity.app) ----

;; GIPPITY.APP OPENS A FILE (bin/install-gippity.sh): `open -a Emacs` on the
;; launch file, lisp/open-chats.zettel-workspace-chats, whose name matches the
;; regexp below. macOS holds that open until Emacs takes it, running or
;; still starting, so no launch is lost to a server that is not up yet; the
;; file's major mode opens the most recent thread, at once or, before the
;; first roster, on its arrival.

(defconst zettel-workspace-threads-launch-file-regexp "\\.zettel-workspace-chats\\'"
  "The file names whose opening is a launch of Chats from outside Emacs.")

(defvar zettel-workspace-threads--recent-owed nil
  "Non-nil while a launch waits for the first roster to open its thread.")

(defun zettel-workspace-threads--open-recent-launched ()
  "Open the most recent thread for a launch; say so when there is none."
  (let ((rows (zettel-workspace-roster-threads)))
    (if rows
        (zettel-workspace-threads--open (car rows) 'launch)
      (zettel-workspace--info zettel-workspace-threads--log-scope "elisp.threads.launch-no-thread")
      (message "[zettel] There is no thread yet; SPC TAB t starts one"))))

(defun zettel-workspace-thread-recent-when-ready ()
  "Open the most recent thread now, or once the daemon's first roster arrives."
  (if zettel-workspace-roster-view
      (zettel-workspace-threads--open-recent-launched)
    (setq zettel-workspace-threads--recent-owed t)
    (zettel-workspace--info zettel-workspace-threads--log-scope "elisp.threads.launch-deferred")))

(defun zettel-workspace-threads--launch-on-roster (&rest _)
  "Open the thread a launch owes, once, with the first roster."
  (when zettel-workspace-threads--recent-owed
    (setq zettel-workspace-threads--recent-owed nil)
    (zettel-workspace-threads--open-recent-launched)))

(add-hook 'zettel-workspace-roster-update-functions #'zettel-workspace-threads--launch-on-roster)

(defun zettel-workspace-threads-launch-mode ()
  "The mode of a launch file: drop its buffer, then open the most recent thread.
Both run once `find-file' has finished with the buffer, which a mode
function cannot kill from inside it."
  (let ((buffer (current-buffer)))
    (zettel-workspace--info zettel-workspace-threads--log-scope "elisp.threads.launched file={file}" :file buffer-file-name)
    (run-at-time 0 nil (lambda ()
                         (when (buffer-live-p buffer) (kill-buffer buffer))
                         (zettel-workspace-thread-recent-when-ready)))))

(add-to-list 'auto-mode-alist (cons zettel-workspace-threads-launch-file-regexp #'zettel-workspace-threads-launch-mode))
(with-eval-after-load 'recentf
  (defvar recentf-exclude)
  (add-to-list 'recentf-exclude zettel-workspace-threads-launch-file-regexp))

(defun zettel-workspace-thread-pick ()
  "Open a thread picked by name (`SPC TAB .\='), the most recent first."
  (interactive)
  (let ((rows (zettel-workspace-roster-threads)))
    (unless rows
      (user-error "zettel: there is no thread yet; SPC TAB t starts one"))
    (let* ((names (mapcar (lambda (row) (plist-get row :name)) rows))
           (picked (completing-read "Thread: " (lambda (string pred action)
                                                 (if (eq action 'metadata)
                                                     '(metadata (display-sort-function . identity))
                                                   (complete-with-action action names string pred)))
                                    nil t)))
      (zettel-workspace-threads--open
       (cl-find picked rows :key (lambda (row) (plist-get row :name)) :test #'equal)
       'thread-picker))))

(provide 'threads)

;;; threads.el ends here
