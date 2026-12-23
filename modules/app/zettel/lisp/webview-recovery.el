;;; webview-recovery.el --- every workspace's slot, made ahead of the look -*- lexical-binding: t; -*-

;;; Commentary:

;; SLOTS ARE MADE AHEAD OF THE LOOK.  Every eligible workspace gets its
;; webview slot the moment it is buildable -- on the link-up, on every roster
;; push, when its tab is created -- and its page, a web view of its own
;; (webhost.el), only when the page is wanted: on screen, or working
;; (page-unload.el, owner ruling 2026-10-29).  Any other slot's page loads at
;; its show.  A slot is a buffer and a page is one view to make, so every
;; owed slot is made in one immediate pass; nothing is staggered or queued.
;;
;; A PAGE IS MADE REGARDLESS OF FOCUS (owner ruling, 2026-10-12): a page
;; is loaded when its workspace is asked open, whether or not Emacs is the
;; focused app.  A WITHHELD workspace (backlogged, or in a collapsed repository
;; section) is owed no page: it runs nothing (open-tabs.el).

;; THE STALE-WEBVIEW SWEEP IS GONE, and so is every script it drove.  A
;; rebuilt webapp reaches every page through the daemon's own
;; `reload_webapp' push (frontend.el reloads the views), and a daemon handover
;; re-points a page as a side effect.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)


(require 'cl-lib)

(declare-function zettel-workspace--panels-mount-awaited-view "panels" (ws))
(declare-function zettel-workspace--with-deferred-quit "zettel-workspace-core")
(declare-function zettel-workspace--live-ws-names "zettel-workspace-workspace" ())
(declare-function zettel-workspace--frontend-precreate-refusal "zettel-workspace-frontend" (ws))

(defvar zettel-workspace-link-up-functions)
(defvar zettel-workspace-roster-update-functions)

(defconst zettel-workspace--webview-precreate-central
  '(:zettel-workspace-central "webview recovery spans workspaces")
  "The log scope of a pre-creation record.")

(defun zettel-workspace--webview-precreate-needed-p (ws)
  "Return non-nil when WS is owed a webview slot and page and has none.
Answered by `zettel-workspace--frontend-precreate-refusal' -- the SAME
eligibility the mount itself applies -- so a pass can never make a page the
mount would refuse, nor skip one it would accept."
  (null (zettel-workspace--frontend-precreate-refusal ws)))

(defun zettel-workspace--webview-precreate-missing ()
  "Return every live workspace owed a webview slot and page it does not have."
  (cl-remove-if-not #'zettel-workspace--webview-precreate-needed-p
                    (zettel-workspace--live-ws-names)))

(defun zettel-workspace--webview-precreate-pass ()
  "Make every owed workspace's slot and page now; return how many were made.
The body of `zettel-workspace-webview-precreate-all'.  A workspace whose mount
signals is warned about and the pass goes on: one workspace's failure must
not cost the rest their pages."
  (let ((made 0))
    (dolist (ws (zettel-workspace--webview-precreate-missing))
      (condition-case err
          (progn
            ;; The workspace the user stands on may have declined its
            ;; panel restore for want of exactly this view.
            (zettel-workspace--panels-mount-awaited-view ws)
            (setq made (1+ made))
            (zettel-workspace--info zettel-workspace--webview-precreate-central
                              "elisp.webview-recovery.precreate-created ws={ws}" :ws ws))
        (error (zettel-workspace--warn ws "webview-precreate: ws={ws} outcome=failed err={err}"
                                 :ws ws :err (prin1-to-string err)))))
    made))

(defun zettel-workspace-webview-precreate-all ()
  "Make every live workspace's owed slot and page, returning how many were made.

A PASS IS A CRITICAL SECTION FOR QUITS.  A pass can run at the same
instant a keypress arrives; a `C-g' landing here
found Emacs BUSY rather than waiting in `read_char', so it could only arm
`quit-flag', which a checkpoint inside the pass then took inside a standing
minibuffer's own recursive edit.  So the pass runs under
`zettel-workspace--with-deferred-quit', which holds the quit off and LEAVES IT
ARMED for Emacs's own input wait to turn into the `C-g' the read aborts on."
  (let ((made (zettel-workspace--with-deferred-quit "webview-precreate-pass"
                (zettel-workspace--webview-precreate-pass))))
    (when (> made 0)
      (zettel-workspace--info zettel-workspace--webview-precreate-central
                        "elisp.webview-recovery.precreate-all: made={made}" :made made))
    made))

(defun zettel-workspace--webview-precreate-on-link-up (&optional _conn)
  "Make the pages the link-up made buildable.
Registered on `zettel-workspace-link-up-functions': before the link is up there
is no daemon address to build a URL from, and this edge is the first
moment every open workspace is buildable."
  (zettel-workspace-webview-precreate-all))

(add-hook 'zettel-workspace-link-up-functions #'zettel-workspace--webview-precreate-on-link-up)

(defun zettel-workspace--webview-precreate-on-roster-update (&optional _roster)
  "Make the pages a roster push made buildable.
Registered on `zettel-workspace-roster-update-functions'.  A COLD start has no
workspaces registered at link-up -- their `WorkspaceRef's arrive on the
first roster push, and until then every workspace refuses with `:no-ref'
-- so this edge is the first moment a cold workspace is buildable.  A
workspace that already has its page is not owed one, so running on both
hooks makes nothing twice."
  (zettel-workspace-webview-precreate-all))

(add-hook 'zettel-workspace-roster-update-functions #'zettel-workspace--webview-precreate-on-roster-update)

(provide 'webview-recovery)
;;; webview-recovery.el ends here
