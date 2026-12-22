;;; stale-sink.el --- confirm a sinkless workspace with the daemon -*- lexical-binding: t; -*-

;;; Commentary:

;; A REGISTERED WORKSPACE WHOSE DIRECTORY IS GONE is a stale registration
;; only when the daemon still holds it open.  The daemon removes a landed or
;; closed workspace's worktree itself, and its roster push saying so can come
;; after Emacs's own trailing records for that workspace: read alone, every
;; landing looked like a registry row that outlived its worktree, and the
;; user was shown a warning for an ordinary departure (owner ruling,
;; 2026-11-16).  So the log router routes the record centrally, at INFO, and
;; asks here; this module asks the daemon (`GetWorkspaceStatus') and warns,
;; with the popup, only when the daemon answers that the workspace is open.
;;
;; The ask waits for the link: a workspace met before Emacs has a daemon (a
;; startup) is asked once the link is up (`zettel-workspace-link-up-functions').

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)

(declare-function zettel-workspace--ws-get "core" (ws key))
(declare-function zettel-workspace-link-live "daemon-link" ())
(declare-function zettel-workspace-rpc-get-workspace-status "rpc" (conn request &rest keys))
(defvar zettel-workspace--global-log-scope)
(defvar zettel-workspace-link-up-functions)

(defvar zettel-workspace-stale-sink--waiting nil
  "Workspaces met with no link standing, as (WS . DIR), newest first.
Each is asked once the link is up.")

(defun zettel-workspace-stale-sink-confirm (ws dir)
  "Ask the daemon whether WS, registered at DIR, which is gone, is still open.
Asked now when a link stands, else once the link is up."
  (let ((conn (zettel-workspace-link-live)))
    (if conn
        (zettel-workspace-stale-sink--ask conn ws dir)
      (zettel-workspace--info zettel-workspace--global-log-scope
                       "elisp.stale-sink.waiting workspace={workspace} registered-dir={registered_dir}; no daemon to ask yet, so it is asked once the link is up"
                       :workspace (prin1-to-string ws) :registered_dir dir)
      (push (cons ws dir) zettel-workspace-stale-sink--waiting))))

(defun zettel-workspace-stale-sink-flush (conn)
  "Ask CONN's daemon of every workspace met before the link was up."
  (let ((waiting (reverse zettel-workspace-stale-sink--waiting)))
    (setq zettel-workspace-stale-sink--waiting nil)
    (dolist (entry waiting)
      (zettel-workspace-stale-sink--ask conn (car entry) (cdr entry)))))

(defun zettel-workspace-stale-sink--ask (conn ws dir)
  "Ask CONN's daemon for WS's status, WS registered at DIR."
  (let ((ref (zettel-workspace--ws-get ws :ref)))
    (if (not (and (plist-get ref :id) (plist-get ref :dir)))
        ;; NO REF, NO ASK: the daemon names a workspace by the ref it minted,
        ;; and a workspace Emacs holds no ref for was never one the daemon
        ;; told it of.
        (zettel-workspace--info zettel-workspace--global-log-scope
                         "elisp.stale-sink.no-ref workspace={workspace} registered-dir={registered_dir}; the daemon never named this workspace, so it is not asked and nothing is warned"
                         :workspace (prin1-to-string ws) :registered_dir dir)
      (zettel-workspace-rpc-get-workspace-status
       conn (list :workspace ref)
       :on-response (lambda (response) (zettel-workspace-stale-sink--answered ws dir response))
       :on-failure (lambda (detail) (zettel-workspace-stale-sink--failed ws dir detail))))))

(defun zettel-workspace-stale-sink--answered (ws dir response)
  "Act on the daemon's RESPONSE about WS, registered at DIR."
  (pcase (plist-get response :arm)
    (:success
     (let ((standing (plist-get (plist-get (plist-get response :value) :status) :standing)))
       (if (eq (plist-get standing :arm) :open)
           (zettel-workspace-stale-sink--warn ws dir)
         (zettel-workspace--info zettel-workspace--global-log-scope
                          "elisp.stale-sink.departed workspace={workspace} registered-dir={registered_dir}; the daemon says it is closed, so its gone directory is its departure"
                          :workspace (prin1-to-string ws) :registered_dir dir))))
    (:error
     (pcase (plist-get (plist-get response :value) :arm)
       (:unknown-workspace
        (zettel-workspace--info zettel-workspace--global-log-scope
                         "elisp.stale-sink.departed workspace={workspace} registered-dir={registered_dir}; the daemon no longer knows it, so its gone directory is its departure"
                         :workspace (prin1-to-string ws) :registered_dir dir))
       ;; THE DAEMON HOLDS IT AT ANOTHER DIRECTORY: a rename moved the
       ;; workspace there, so the registered directory is gone because it
       ;; moved.  The roster push that follows carries the new ref and moves
       ;; the tab (`zettel-workspace--ws-move-dir'); nothing here touches the
       ;; workspace's state.
       (:workspace-ref-mismatch
        (zettel-workspace--info zettel-workspace--global-log-scope
                         "elisp.stale-sink.moved workspace={workspace} registered-dir={registered_dir} registry-dir={registry_dir}; the daemon holds it at another directory, so its gone directory is its move and the roster follows it"
                         :workspace (prin1-to-string ws) :registered_dir dir
                         :registry_dir (plist-get (plist-get (plist-get response :value) :value) :registry-dir)))
       (arm
        (zettel-workspace--error zettel-workspace--global-log-scope
                         "elisp.stale-sink.refused workspace={workspace} registered-dir={registered_dir} arm={arm}; the daemon refused the status ask, so the gone directory is unexplained"
                         :workspace (prin1-to-string ws) :registered_dir dir :arm (prin1-to-string arm)))))))

(defun zettel-workspace-stale-sink--failed (ws dir detail)
  "Record that the status ask about WS, registered at DIR, failed with DETAIL."
  (zettel-workspace--error zettel-workspace--global-log-scope
                   "elisp.stale-sink.ask-failed workspace={workspace} registered-dir={registered_dir} detail={detail}; the gone directory is unexplained"
                   :workspace (prin1-to-string ws) :registered_dir dir :detail (prin1-to-string detail)))

(defun zettel-workspace-stale-sink--warn (ws dir)
  "Warn that WS is open but its registered DIR is gone."
  (zettel-workspace--warn zettel-workspace--global-log-scope
                   "elisp.stale-sink.open-without-directory workspace={workspace} registered-dir={registered_dir}; the daemon says it is open, but its directory is gone"
                   :workspace (prin1-to-string ws) :registered_dir dir)
  (display-warning
   'zettel-workspace
   (format "workspace %S is open, but its directory %s is gone; its records are written centrally"
           ws dir)
   :warning))

(add-hook 'zettel-workspace-link-up-functions #'zettel-workspace-stale-sink-flush)

(provide 'zettel-workspace-stale-sink)
;;; stale-sink.el ends here
