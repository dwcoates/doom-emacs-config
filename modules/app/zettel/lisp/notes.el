;;; notes.el --- Per-workspace org notes -*- lexical-binding: t; -*-

;;; Commentary:

;; Org notes stay EMACS-LOCAL (docs/overhaul/elisp.md, "Removals ruled
;; 2026-08-29": tasks move to the wire, org NOTES files do not).  This file
;; is what survives of tasks.el: the notes file itself, keyed now by the
;; WORKSPACE it belongs to rather than by a task id, since the task model is
;; gone and a workspace is the only local thing left to hang notes on.
;;
;; One file per workspace, `<state dir>/notes/<workspace name>.org', seeded
;; with an org title header on first open.  The buffer gets a buffer-local
;; `kill-buffer-hook' that saves it when modified, so dismissing the popup
;; persists the notes however it closes.
;;
;; OPENER: the shared popup subroutine `zettel-workspace-popup-open' (popup.el),
;; the one place Emacs puts an Zettel popup on screen.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'subr-x)

(declare-function zettel-workspace--global-state-file "core" (relative))
(declare-function zettel-workspace--ws-current-name "workspace" ())
(declare-function zettel-workspace--save-buffer-if-modified "autosave" (buf &optional ws aggregate-p))
(declare-function zettel-workspace-popup-open "popup" (path &optional line))
(defvar zettel-workspace--global-log-scope)

;;;; ---- On-disk locations -----------------------------------------------

(defun zettel-workspace--notes-dir ()
  "Absolute path (trailing slash) of the org notes directory.
Same convention tasks.el used for its per-task notes: a single
subdirectory of the global state root, resolved through core.el's
`zettel-workspace--global-state-file' so the `ZETTEL_STATE_DIR' override
governs it like every other piece of Emacs-local state."
  (let ((dir (file-name-as-directory (zettel-workspace--global-state-file "notes"))))
    (zettel-workspace--log '(:zettel-workspace-central "the notes directory is shared storage") "elisp.notes.dir: dir={dir}" :dir dir)
    dir))

(defun zettel-workspace--notes-file (workspace)
  "Absolute path of WORKSPACE's org notes file.
Signals when WORKSPACE is not a nonempty string: a notes file with no
workspace to name it would collide with every other workspace's, so the
missing name is surfaced rather than defaulted."
  (unless (and (stringp workspace) (not (string-empty-p workspace)))
    (zettel-workspace--error '(:zettel-workspace-central "the rejected notes request names no workspace")
                       "elisp.notes.file: rejected workspace={workspace} reason=not-a-nonempty-string"
                       :workspace (prin1-to-string workspace))
    (error "zettel-workspace--notes-file: workspace must be a nonempty string, got %S" workspace))
  (let ((file (expand-file-name (format "%s.org" workspace) (zettel-workspace--notes-dir))))
    (zettel-workspace--log workspace "elisp.notes.file: workspace={workspace} file={file}" :workspace workspace :file file)
    file))

;;;; ---- Seeding ---------------------------------------------------------

(defun zettel-workspace--notes-ensure (workspace)
  "Ensure WORKSPACE's org notes file exists, seeded with a title header.
Returns the file path.  Idempotent: an existing file is left untouched."
  (let ((file (zettel-workspace--notes-file workspace))
        (created nil))
    (unless (file-exists-p file)
      (zettel-workspace--log workspace "elisp.notes.ensure: create workspace={workspace} file={file}" :workspace workspace :file file)
      (make-directory (file-name-directory file) t)
      (with-temp-file file
        (insert (format "#+TITLE: %s\n#+CREATED: %s\n\n"
                        workspace (format-time-string "%Y-%m-%d %H:%M"))))
      (setq created t))
    (zettel-workspace--log workspace "elisp.notes.ensure: ready workspace={workspace} file={file} outcome={outcome}"
                     :workspace workspace :file file :outcome (if created 'created 'existing))
    file))

;;;; ---- Opening ---------------------------------------------------------

(defun zettel-workspace--notes-install-save-on-kill (buf workspace)
  "Install a buffer-local save-on-kill hook on BUF owned by WORKSPACE.
The notes popup is dismissed far more often than it is explicitly saved,
so the save rides the kill rather than the user's memory."
  (with-current-buffer buf
    (add-hook 'kill-buffer-hook
              (lambda ()
                (zettel-workspace--save-buffer-if-modified (current-buffer) workspace))
              nil t))
  (zettel-workspace--log workspace
                   "elisp.notes.save-on-kill: installed workspace={workspace} buffer={buffer}"
                   :workspace workspace :buffer (buffer-name buf))
  buf)

;;;###autoload
(defun zettel-workspace-notes-open ()
  "Open the current workspace's org notes file.
Seeds the file on first open and installs the save-on-kill hook, then
visits it.  Signals when there is no current workspace: notes are keyed
by workspace and there is nothing to key them by."
  (interactive)
  (let ((workspace (zettel-workspace--ws-current-name)))
    (unless (and (stringp workspace) (not (string-empty-p workspace)))
      (zettel-workspace--error '(:zettel-workspace-central "the notes command has no current workspace")
                         "elisp.notes.open: rejected reason=no-current-workspace workspace={workspace}"
                         :workspace (prin1-to-string workspace))
      (user-error "zettel: no current workspace to open notes for"))
    (zettel-workspace--log workspace "elisp.notes.open: begin workspace={workspace}" :workspace workspace)
    (let ((file (zettel-workspace--notes-ensure workspace)))
      ;; The ONE shared popup subroutine (popup.el).  Every Zettel popup
      ;; goes through it, and a local `find-file' here would be the
      ;; divergence that rule forbids.
      (zettel-workspace-popup-open file)
      (zettel-workspace--notes-install-save-on-kill (get-file-buffer file) workspace)
      (zettel-workspace--info workspace "elisp.notes.open: opened workspace={workspace} file={file}" :workspace workspace :file file)
      (current-buffer))))

(provide 'zettel-workspace-notes)
;;; notes.el ends here
