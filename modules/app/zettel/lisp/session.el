;;; session.el --- the finish-edge reactions and the model preferences -*- lexical-binding: t; -*-

;;; Commentary:

;; WHAT IS LEFT OF SESSIONS IN EMACS: nothing.  The DAEMON owns the session
;; lifecycle whole — which account a workspace runs against, which model,
;; which permission mode, whether the conversation is fresh or resumed, how
;; the vendor process is spawned, when it dies and when it comes back.  None
;; of that is expressible from here any more: session facts travel only in
;; the daemon's own StartSession, and Emacs never assembles a command line.
;;
;; So the command assembly, the config-dir and permission-flag computation,
;; the display-state save/load, the session-id bookkeeping and the local
;; liveness predicates are all gone with the machinery that produced them.
;;
;; TWO THINGS REMAIN HERE, and they are here because they are genuinely
;; Emacs's:
;;
;; 1. THE FINISH-EDGE REACTION'S HELPER.  The finish edge itself is the
;;    roster row's RUNNING -> SETTLED transition (roster.el owns it and runs
;;    `zettel-workspace-roster-finish-functions'), and the magit refresh needs
;;    knowledge only this process has: which magit buffers are looking at
;;    the workspace's worktree.  The desktop banner a turn end earns is the
;;    daemon's (it posts every banner, decided on Emacs's reported focus).
;;
;; 2. THE MODEL PREFERENCES.  Emacs still has an opinion about which model a
;;    workspace it CREATES should run under, and it travels on the wire as a
;;    field of CreateWorkspace rather than as a flag on a command line.  The
;;    preference is a user setting, so it lives in Emacs; the enforcement is
;;    the daemon's.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(declare-function zettel-workspace--path-canonical "core" (path))
(declare-function magit-refresh "ext:magit" ())

;;;; ---- Model preferences ------------------------------------------------
;;
;; WHICH MODEL a workspace runs under is a CreateWorkspace field now, not a
;; `--model' flag: the daemon starts the session and Emacs supplies the
;; model the user picks in verbs.el's model picker, which offers only the
;; creating login's own models (ListCreationModels).

;;;; ---- The magit refresh ------------------------------------------------

(defun zettel-workspace--refresh-magit-status-for-dir (dir &optional ws)
  "Refresh any magit-status buffer whose `default-directory' canonicalizes to DIR.

REACTION (2) OF THE FINISH EDGE.  The turn ended, so the worktree the
user has a status buffer open on has probably changed underneath it, and
only this process knows which buffers those are.

WS is used for the log context only; a directory-keyed caller passes
nil.  No-op when DIR is nil or nothing is looking at it."
  (if-let* ((canonical (and dir (zettel-workspace--path-canonical dir))))
      (let ((refreshed 0))
        (dolist (buf (buffer-list))
          (when (and (buffer-live-p buf)
                     (with-current-buffer buf
                       (and (eq major-mode 'magit-status-mode)
                            (equal (zettel-workspace--path-canonical default-directory)
                                   canonical))))
            (zettel-workspace--log ws "elisp.session.magit-refresh: dir={dir} buffer={buffer}"
                             :dir canonical :buffer (buffer-name buf))
            (with-current-buffer buf (magit-refresh))
            (setq refreshed (1+ refreshed))))
        (zettel-workspace--log ws "elisp.session.magit-refresh: complete dir={dir} refreshed={refreshed}"
                         :dir canonical :refreshed refreshed))
    (zettel-workspace--log ws "elisp.session.magit-refresh: skipped dir={dir} reason=no-directory" :dir (prin1-to-string dir))))

(provide 'zettel-workspace-session)
;;; session.el ends here
