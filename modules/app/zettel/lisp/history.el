;;; history.el --- input history and session state persistence -*- lexical-binding: t; -*-

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)

;; Cross-file forward declarations.  These sources load in the dependency
;; order config.el establishes and resolve each other's calls at call time,
;; so the declarations below exist for the byte-compiler alone.
(declare-function zettel-workspace--write-file-atomically "core" (file text))
(declare-function zettel-workspace--buffer-owner "core")
(declare-function zettel-workspace--ws-current-log-name "workspace")
(declare-function zettel-workspace--ws-current-name "workspace")
(declare-function zettel-workspace--ws-dir "status")
(declare-function zettel-workspace--ws-get "workspace")
(declare-function zettel-workspace--ws-put "workspace")
(declare-function zettel-workspace-instantiation-p "workspace")
(declare-function zettel-workspace-instantiation-session-id "workspace")
(declare-function zettel-workspace--input-buffer "input" (ws))

;; `zettel-workspace--input-history' and `zettel-workspace--history-discard-entry' are
;; buffer-local and declared with `defvar-local' further down, beside the
;; history commands that own them.  The state save/restore pair above those
;; commands reads and writes them, so the special declarations have to
;; precede them.
(defvar zettel-workspace--input-history)
(defvar zettel-workspace--history-discard-entry)

;;;; Constants

(defconst zettel-workspace--environment-keys '(:bare-metal)
  "List of per-workspace environment keys.
Each workspace has one `zettel-workspace-instantiation' struct per environment.

The `:sandbox' environment was retired: it never actually sandboxed
anything (`zettel-workspace--build-start-cmd' always returned a hardcoded
`:sandboxed-p nil'), so it was a label rather than a container.  The
Docker-sandbox feature it named has since been removed from this repo
outright; `:sandbox' survives ONLY as the migration in
`zettel-workspace--migrate-saved-state', which still has to rewrite saved
state written before the retirement.  The axis is kept — rather than
collapsed away — because it is still the seam a real containerized
environment would land on.")

;; These are defconsts (not defcustoms) so they update on every load — a
;; defcustom does NOT reset already-bound values, which leaves a running
;; Emacs writing to stale paths after a path-rename refactor.  They're
;; layout conventions, not user-tuning knobs; users wanting custom paths
;; can `setq' after load.

(defconst zettel-workspace-emacs-data-subdir ".claude/emacs"
  "Per-project subdirectory (relative to project root) for Zettel data.
Files inside use plain (non-hidden) names since the parent directory
is already hidden via `.claude/'.  Auto-created on first write.")

(defconst zettel-workspace-history-filename "history.el"
  "Name of the per-project input history file (under
`zettel-workspace-emacs-data-subdir').")

(defconst zettel-workspace-state-filename "state.el"
  "Name of the per-project session state file (under
`zettel-workspace-emacs-data-subdir').")

(defconst zettel-workspace--legacy-history-filename ".zettel-workspace-history"
  "Pre-relocation history filename at project root.
Read-only fallback: when no file exists at the new location but a
legacy file exists at the project root, the reader uses it.  The
writer never targets this path — first save naturally migrates
to the new location.")

(defconst zettel-workspace--legacy-state-filename ".zettel-workspace-state"
  "Pre-relocation state filename at project root.
Same fallback semantics as `zettel-workspace--legacy-history-filename'.")

;;;; Error handling

(defvar zettel-workspace--global-log-scope)

(defmacro zettel-workspace--with-error-logging (label &rest body)
  "Execute BODY, logging any error with LABEL prefix.
Catches errors and displays a user-visible warning via
`zettel-workspace--warn', then logs the full error via `zettel-workspace--log'."
  (declare (indent 1) (debug (stringp body)))
  `(condition-case err
       (progn ,@body)
     (error
      (zettel-workspace--log-labelled-error ,label err)
      nil)))

(defun zettel-workspace--log-labelled-error (label err)
  "Record ERR, caught by `zettel-workspace--with-error-logging' under LABEL.
A function, not part of the macro's expansion, so its two records are two
sites of their own wherever the macro is used."
  (zettel-workspace--warn '(:zettel-workspace-central "state loading precedes workspace restoration")
                    "{label} error: {error}" :label label :error (prin1-to-string err))
  (zettel-workspace--log '(:zettel-workspace-central "state loading precedes workspace restoration")
                   "{label} error detail: {error}" :label label
                   :error (prin1-to-string err)))

;;;; File I/O helpers

(defun zettel-workspace--read-sexp-file (file)
  "Read and return the first sexp from FILE."
  (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "read-sexp-file: file={file}" :file file)
  (with-temp-buffer
    (insert-file-contents file)
    (let ((data (read (current-buffer))))
      (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "read-sexp-file: complete file={file} value-type={value_type}" :file file :value_type (type-of data))
      data)))

(defun zettel-workspace--write-sexp-file (file data)
  "Write DATA as a sexp to FILE, ATOMICALLY.
Creates FILE's parent directory if missing so the relocated `.claude/emacs/'
data dir is auto-provisioned on first save.

The write goes through `zettel-workspace--write-file-atomically', so FILE holds
either its previous contents or DATA in full and never a torn write: a
crash mid-save cannot leave a file that no longer reads.  The text is
UTF-8, so a non-ASCII string never asks which coding to use.  A failed
write is recorded with the file and its cause, and re-signalled."
  (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "write-sexp-file: file={file}" :file file)
  (condition-case err
      (zettel-workspace--write-file-atomically
       file (let ((print-length nil)
                  (print-level nil))
              (prin1-to-string data)))
    (error
     (zettel-workspace--error '(:zettel-workspace-central "saved workspace state spans workspaces")
                        "write-sexp-file: failed file={file} value-type={value_type} cause={cause}"
                        :file file :value_type (type-of data) :cause (prin1-to-string err))
     (signal (car err) (cdr err))))
  (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "write-sexp-file: complete file={file} value-type={value_type}" :file file :value_type (type-of data)))

(defun zettel-workspace--read-sexp-file-if-exists (file)
  "Read and return the first sexp from FILE, or nil if FILE does not exist."
  (if (file-exists-p file)
      (zettel-workspace--read-sexp-file file)
    (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "read-sexp-file-if-exists: file not found file={file}" :file file)
    nil))

;;;; Instantiation serialization

(defun zettel-workspace--instantiation-to-plist (inst)
  "Serialize instantiation INST to a plist for persistence.
Returns nil when INST is nil.

THE VENDOR SESSION UUID IS DELIBERATELY NOT PERSISTED, and this is the one
thing this function exists to keep true.  It used to write `:session-id='
here, which made state.el a durable pointer at a conversation — a second
authority on a question the daemon answers exactly, and a weaker one, since
Emacs held one remembered string while the daemon holds the registry, the
checkpoints, and the transcripts on disk.

That copy is what failed.  `zettel-workspace--state-save=' takes the live plist
value unconditionally for this key (unlike `:created-at=' and its
neighbours, which fall back to the previously-persisted value), so the
moment a live session reported no uuid, a good persisted one was
overwritten with nil — and the next open silently began a FRESH
conversation on top of an intact transcript.

Emacs now sends an INTENT (`zettel-workspace--frontend-after-create-session='
and its
RESUME-MODE) and never a pointer, so there is nothing here to go stale.
An empty plist is retained rather than the key removed because the
instantiation is still the per-environment slot; it simply carries nothing
durable.  See `test-history.el='s state-file invariant test."
  (if inst
      nil
    (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "instantiation-to-plist: inst is nil, returning nil")
    nil))

;;;; State migration

(defun zettel-workspace--migrate-saved-state (saved)
  "Return the SAVED state plist with retired values migrated forward.
Returns SAVED untouched when it is nil or carries neither retired value.
Never mutates SAVED.

Two persisted values were retired, and each one HARD-ERRORS on hydration
if it survives into the current schema:

`:active-env :sandbox' — the environment axis collapsed to `:bare-metal'
alone (`zettel-workspace--environment-keys'), so a saved `:sandbox' fails
`zettel-workspace--validate-ws-env'.  The `:sandbox' instantiation is still
PROMOTED into `:bare-metal' rather than dropped, so the shape a hydration
sees matches the current schema exactly.

The promotion used to carry real weight: a workspace's claude session id
lived in that instantiation, and relabeling without promoting would have
stranded every sandbox-era conversation on a nil id.  Instantiations no
longer persist anything (see `zettel-workspace--instantiation-to-plist='), so
the
promotion is now purely about the shape.  It is kept rather than
simplified away because a saved `:sandbox=' still has to stop being one —
deleting it would strand every conversation saved before the retirement,
even though the Docker-sandbox feature itself is entirely gone.

`:frontend vterm' — the vterm frontend is no longer registered, and
`zettel-workspace-frontend-get' signals on an unregistered name.  Dropping the
key (and its `:frontend-explicit' marker) lets the workspace re-resolve
through `zettel-workspace-default-frontend'."
  (if (null saved)
      (progn
        (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "migrate-saved-state: saved=nil outcome=unchanged")
        saved)
    (let ((out (copy-sequence saved))
          (sandbox-p (eq (plist-get saved :active-env) :sandbox))
          (vterm-p (eq (plist-get saved :frontend) 'vterm)))
      (when (eq (plist-get out :active-env) :sandbox)
        (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "migrate-saved-state: :active-env :sandbox -> :bare-metal")
        (setq out (plist-put out :bare-metal (plist-get out :sandbox)))
        (setq out (plist-put out :active-env :bare-metal)))
      (when (eq (plist-get out :frontend) 'vterm)
        (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "migrate-saved-state: dropping retired :frontend vterm")
        (setq out (plist-put out :frontend nil))
        (setq out (plist-put out :frontend-explicit nil)))
      (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "migrate-saved-state: complete sandbox-migrated={sandbox_migrated} frontend-migrated={frontend_migrated}" :sandbox_migrated sandbox-p :frontend_migrated vterm-p)
      out)))

;;;; Persistence file paths

(defun zettel-workspace--data-dir (root)
  "Return the absolute path to the Zettel data directory under ROOT.
Used by writers to compose the destination path; readers use the
`-for-read' resolvers below to also consider the legacy project-root
locations."
  (if root
      (let ((dir (expand-file-name zettel-workspace-emacs-data-subdir root)))
        (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "data-dir: root={root} dir={dir}" :root root :dir dir)
        dir)
    (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "data-dir: root=nil outcome=nil")
    nil))

(defun zettel-workspace--history-file (root)
  "Return the writer path for the history file under ROOT.
This is always the new location (`<root>/<emacs-data-subdir>/<history>'),
never the legacy file at the project root.  Use
`zettel-workspace--history-file-for-read' when reading."
  (if root
      (let ((file (expand-file-name zettel-workspace-history-filename
                                    (zettel-workspace--data-dir root))))
        (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "history-file: root={root} file={file}" :root root :file file)
        file)
    (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "history-file: root=nil outcome=nil")
    nil))

(defun zettel-workspace--state-file (root)
  "Return the writer path for the state file under ROOT, or nil if ROOT is nil.
Always the new location; use `zettel-workspace--state-file-for-read' for
reads (which falls back to the legacy project-root path)."
  (if root
      (let ((file (expand-file-name zettel-workspace-state-filename
                                    (zettel-workspace--data-dir root))))
        (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "state-file: root={root} file={file}" :root root :file file)
        file)
    (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "state-file: root=nil outcome=nil")
    nil))

(defun zettel-workspace--history-file-for-read (root)
  "Return the read path for the history file under ROOT.
Prefers the new location; falls back to the legacy project-root path
when the new file does not exist (so existing on-disk histories keep
working through the relocation transition)."
  (if root
      (let ((new (zettel-workspace--history-file root))
            (legacy (expand-file-name zettel-workspace--legacy-history-filename root)))
        (cond
         ((file-exists-p new)
          (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "history-file-for-read: root={root} source=new file={file}" :root root :file new)
          new)
         ((file-exists-p legacy)
          (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "history-file-for-read: root={root} source=legacy file={file}" :root root :file legacy)
          legacy)
         (t
          (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "history-file-for-read: root={root} source=new-missing file={file}" :root root :file new)
          new)))
    (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "history-file-for-read: root=nil outcome=nil")
    nil))

(defun zettel-workspace--state-file-for-read (root)
  "Return the read path for the state file under ROOT.
Same fallback semantics as `zettel-workspace--history-file-for-read'."
  (if root
      (let ((new (zettel-workspace--state-file root))
            (legacy (expand-file-name zettel-workspace--legacy-state-filename root)))
        (cond
         ((file-exists-p new)
          (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "state-file-for-read: root={root} source=new file={file}" :root root :file new)
          new)
         ((file-exists-p legacy)
          (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "state-file-for-read: root={root} source=legacy file={file}" :root root :file legacy)
          legacy)
         (t
          (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "state-file-for-read: root={root} source=new-missing file={file}" :root root :file new)
          new)))
    (zettel-workspace--log '(:zettel-workspace-central "saved workspace state spans workspaces") "state-file-for-read: root=nil outcome=nil")
    nil))

;;;; History persistence

;; AN UNSENT ENTRY is the one `zettel-workspace-discard-input' (or the shutdown
;; save, which saves the same way) recorded at the HEAD of the history ring,
;; with nothing sent or recorded after it.  In memory it is
;; `zettel-workspace--history-discard-entry' being the very string at the head.
;; On disk the head carries the text property `zettel-workspace-unsent', so the
;; file stays the plain list of strings every reader already takes and the
;; provenance travels on the entry it describes.  Only the head can be
;; unsent: the discard marker names one entry, and any later push buries it.

(defun zettel-workspace--history-head-unsent-p (history discard-entry)
  "Return non-nil when HISTORY's head is DISCARD-ENTRY, the unsent discard."
  (and (consp history) discard-entry (eq (car history) discard-entry)))

(defun zettel-workspace--history-mark-unsent-head (history)
  "Return HISTORY with its head carrying `zettel-workspace-unsent', for the file.
HISTORY itself is left untouched."
  (cons (propertize (car history) 'zettel-workspace-unsent t) (cdr history)))

(defun zettel-workspace--history-unsent-marked-p (data)
  "Return non-nil when the history DATA read from disk has an unsent head."
  (and (consp data)
       (stringp (car data))
       (> (length (car data)) 0)
       (get-text-property 0 'zettel-workspace-unsent (car data))
       t))

(defun zettel-workspace--history-unsent-head ()
  "Return the current composer's unsent history head, or nil."
  (and (zettel-workspace--history-head-unsent-p
        zettel-workspace--input-history zettel-workspace--history-discard-entry)
       (car zettel-workspace--input-history)))

(defun zettel-workspace--ws-live-input-buffer (ws)
  "Return the live input buffer for workspace WS, or nil.
WS defaults to the current workspace name."
  (let* ((ws (or ws (zettel-workspace--ws-current-name)))
         (buf (and ws (zettel-workspace--input-buffer ws))))
    (if buf
        (progn
          (zettel-workspace--log ws "ws-live-input-buffer: live ws={ws} buffer={buffer}" :ws ws :buffer (buffer-name buf))
          buf)
      (zettel-workspace--log ws "ws-live-input-buffer: no live input buffer ws={ws} recorded={recorded}"
                       :ws ws :recorded (and ws (zettel-workspace--ws-get ws :input-buffer)))
      nil)))

(defun zettel-workspace--history-save (&optional ws)
  "Write input history to disk for workspace WS.
Resolves the project root via `zettel-workspace--ws-dir' so the location
follows the workspace record rather than whatever buffer is current.
WS defaults to the current workspace name."
  (let ((ws (or ws (zettel-workspace--ws-current-name))))
    (zettel-workspace--log ws "history-save: begin ws={ws}" :ws ws)
    (if-let ((buf (zettel-workspace--ws-live-input-buffer ws)))
        (let* ((root (zettel-workspace--ws-dir ws))
               (history (buffer-local-value 'zettel-workspace--input-history buf))
               (file (when root (zettel-workspace--history-file root))))
          (cond
           ((null root)
            (zettel-workspace--log ws "history-save: missing project-dir ws={ws} history-count={history_count}" :ws ws :history_count (length history))
            (error "zettel: history-save requires :project-dir for workspace %s" ws))
           (history
            (let ((unsent (zettel-workspace--history-head-unsent-p
                           history (buffer-local-value 'zettel-workspace--history-discard-entry buf))))
              (zettel-workspace--log ws "history-save: writing ws={ws} file={file} history-count={history_count} unsent-head={unsent_head}"
                               :ws ws :file file :history_count (length history) :unsent_head unsent)
              (zettel-workspace--write-sexp-file
               file (if unsent (zettel-workspace--history-mark-unsent-head history) history))
              (zettel-workspace--log ws "history-save: write complete ws={ws} file={file} history-count={history_count}" :ws ws :file file :history_count (length history))))
           (t
            (zettel-workspace--log ws "history-save: no history to save ws={ws} file={file}" :ws ws :file file))))
      (zettel-workspace--log ws "history-save: no live input buffer ws={ws}" :ws ws))))

(defun zettel-workspace--history-restore (ws)
  "Load input history from disk into the current buffer for workspace WS.
Resolves the history file location via `zettel-workspace--ws-dir', preferring
the new `<root>/.claude/emacs/' location and falling back to the legacy
project-root path when only the legacy file exists."
  (zettel-workspace--log ws "history-restore: begin ws={ws}" :ws ws)
  (let* ((root (condition-case err
                   (zettel-workspace--ws-dir ws)
                 (error
                  (zettel-workspace--log ws "history-restore: project-dir resolution failed ws={ws} err={err}" :ws ws :err (prin1-to-string err))
                  (signal (car err) (cdr err)))))
         (data (when root
                 (zettel-workspace--read-sexp-file-if-exists
                  (zettel-workspace--history-file-for-read root)))))
    (if data
        (let ((unsent (zettel-workspace--history-unsent-marked-p data)))
          (setq zettel-workspace--input-history
                (if unsent
                    (cons (substring-no-properties (car data)) (cdr data))
                  data))
          (setq zettel-workspace--history-discard-entry
                (and unsent (car zettel-workspace--input-history)))
          (zettel-workspace--log ws "history-restore: loaded ws={ws} root={root} history-count={history_count} unsent-head={unsent_head}"
                           :ws ws :root root :history_count (length data) :unsent_head unsent))
      (zettel-workspace--log ws "history-restore: no data found ws={ws} root={root} history-unchanged=t" :ws ws :root root))))

;;;; Session state persistence

(defun zettel-workspace--collect-env-state (ws)
  "Return a plist of serialized instantiation state for each environment in WS.
Iterates over `zettel-workspace--environment-keys', converting each
environment's instantiation struct to a plist."
  (zettel-workspace--log ws "collect-env-state: ws={ws} keys={keys}" :ws ws :keys (prin1-to-string zettel-workspace--environment-keys))
  (cl-loop for key in zettel-workspace--environment-keys
           nconc (list key (zettel-workspace--instantiation-to-plist
                            (zettel-workspace--ws-get ws key)))))

(defun zettel-workspace--state-save (ws)
  "Persist session state for workspace WS to disk.
Written to the per-project data dir (`<root>/.claude/emacs/state.el');
the input history goes alongside as `history.el'.

This is a PER-PROJECT write and nothing more.  It once also rewrote a
local workspace roster snapshot; that subsystem was retired when the
daemon became the source of which workspaces exist, and the roster is
now durable on the daemon's side rather than in a file Emacs mints.

`:created-at' is set once — preferring the value already on the ws plist,
then the value persisted in the existing on-disk state file, then
`current-time' as a final fallback — so the first state-save for a
project stamps a creation date that subsequent saves preserve.
`:last-killed-at' is written through unchanged when set on the ws plist
\(kill flows populate it before calling state-save), and falls back to
the previously-persisted value to avoid clobbering on stray saves that
do not represent a kill.

`:last-viewed-at' records when the workspace was last switched to; it is
stamped on the persp-activated chokepoint and, like `:last-killed-at',
prefers the live plist value then the previously-persisted one so a
stray save never clobbers it.  The project picker sorts on this key.

`:model' records the model the USER ASKED FOR — the workspace-generation
alias, or whatever a model-picking variant like `SPC j C-o' supplied — and
never the model a live session happens to be running.
the daemon's own pushed views restore it, so the re-booted session
launches under the same request.

A SAVE NEVER BRINGS A WORKSPACE'S DIRECTORY BACK INTO EXISTENCE.  The
write goes through `zettel-workspace--write-sexp-file', which creates the
state file's parent WITH ITS PARENTS so a first save can provision
`.claude/emacs/' — and that same `t' will happily re-make the project
root itself.  A nuke removes the worktree, and Emacs's own teardown then
saves state for the workspace it is tearing down: on 2026-09-12 that
re-made `<root>/.claude/emacs/' four milliseconds after the daemon had
destroyed the worktree (`daemon.workspace.nuke nuked the workspace'),
and realtest 5 reported the two files Emacs had just minted as an
orphaned working tree the delete had left behind.  A workspace whose
root is gone is gone: there is nowhere to persist it to, the save is
refused, and the refusal is recorded rather than passed over.  The log
ladder needs no matching guard — `zettel-workspace--ws-log-routable-p' already
requires the directory to exist, so once nothing re-creates it the
workspace's records route centrally on their own."
  (let* ((root (zettel-workspace--ws-get ws :project-dir))
         (file (zettel-workspace--state-file root)))
    (zettel-workspace--log ws "state-save ws={ws} file={file}" :ws ws :file file)
    (cond
     ((null file)
      (zettel-workspace--log ws "state-save: no :project-dir for ws={ws}, skipping" :ws ws))
     ((not (file-directory-p root))
      (zettel-workspace--info
       '(:zettel-workspace-central "a workspace with no directory owns no durable sink")
       "elisp.history.state-save: skipped ws={ws} reason=root-gone root={root}" :ws ws :root root))
     (t
      (let* ((existing (when (file-exists-p file)
                         (condition-case err
                             (zettel-workspace--read-sexp-file file)
                           (error
                            (zettel-workspace--log ws "state-save: existing-state read failed ws={ws} file={file} err={err}" :ws ws :file file :err (prin1-to-string err))
                            (signal (car err) (cdr err))))))
             (created-at (or (zettel-workspace--ws-get ws :created-at)
                             (plist-get existing :created-at)
                             (current-time)))
             (last-killed-at (or (zettel-workspace--ws-get ws :last-killed-at)
                                 (plist-get existing :last-killed-at)))
             ;; When this workspace was last switched to / navigated to.
             ;; Stamped on the persp-activated chokepoint
             ;; (`zettel-workspace--record-workspace-history'); prefer the live
             ;; plist value, fall back to the previously-persisted one so a
             ;; stray save that predates any view does not clobber it.  The
             ;; project picker sorts most-recently-viewed first on this key.
             (last-viewed-at (or (zettel-workspace--ws-get ws :last-viewed-at)
                                 (plist-get existing :last-viewed-at)))
             ;; The model the USER ASKED FOR, and only that: the
             ;; workspace-generation alias, or whatever a model-picking
             ;; variant like `SPC j C-o' supplied.  The daemon's pushed views
             ;; restores it onto `:model' so `zettel-workspace--build-start-cmd' passes
             ;; `--model' when re-booting the session.
             ;;
             ;; NEVER INFERRED FROM A LIVE SESSION.  This used to resolve the
             ;; session's CURRENT model by scraping the workspace's session
             ;; jsonl, so a mid-session switch overwrote the user's request and
             ;; then relaunched under the scraped value forever after.  Which
             ;; model a running session drifted onto is the daemon's business,
             ;; and Emacs asking the transcript was a second, weaker answer to a
             ;; question it should not have been asking at all.
             (model (zettel-workspace--ws-get ws :model)))
        (zettel-workspace--log ws "state-save: inputs ws={ws} existing-file={existing_file} existing-state={existing_state} created-at-source={created_at_source} last-killed-at-present={last_killed_at_present} last-viewed-at-present={last_viewed_at_present} model={model}"
                         :ws ws :existing_file (file-exists-p file) :existing_state (not (null existing))
                         :created_at_source (cond ((zettel-workspace--ws-get ws :created-at) :workspace)
                               ((plist-get existing :created-at) :persisted)
                               (t :current-time))
                         :last_killed_at_present (not (null last-killed-at)) :last_viewed_at_present (not (null last-viewed-at))
                         :model (prin1-to-string model))
        (zettel-workspace--ws-put ws :created-at created-at)
        (when last-killed-at
          (zettel-workspace--ws-put ws :last-killed-at last-killed-at))
        (when last-viewed-at
          (zettel-workspace--ws-put ws :last-viewed-at last-viewed-at))
        (let ((state (append `(:project-dir ,root
                                :created-at ,created-at
                                :last-killed-at ,last-killed-at
                                :last-viewed-at ,last-viewed-at
                                :model ,model
                                :active-env ,(zettel-workspace--ws-get ws :active-env)
                                :priority ,(zettel-workspace--ws-get ws :priority)
                                :source-ws-dir ,(zettel-workspace--ws-get ws :source-ws-dir)
                                :repl-state ,(zettel-workspace--ws-get ws :repl-state)
                                :backend ,(zettel-workspace--ws-get ws :backend)
                                :backend-session-stash ,(zettel-workspace--ws-get ws :backend-session-stash)
                                :frontend ,(zettel-workspace--ws-get ws :frontend)
                                :frontend-explicit ,(zettel-workspace--ws-get ws :frontend-explicit)
                                :fork-session-id ,(zettel-workspace--ws-get ws :fork-session-id)
                                :last-prompt-summary ,(zettel-workspace--ws-get ws :last-prompt-summary)
                                :last-prompt-summary-at ,(zettel-workspace--ws-get ws :last-prompt-summary-at)
                                :last-prompt-time ,(zettel-workspace--ws-get ws :last-prompt-time)
                                :worktree-p ,(zettel-workspace--ws-get ws :worktree-p)
                                :merge-completed ,(zettel-workspace--ws-get ws :merge-completed)
                                :merge-completed-at ,(zettel-workspace--ws-get ws :merge-completed-at)
                                :merge-failed ,(zettel-workspace--ws-get ws :merge-failed))
                             (zettel-workspace--collect-env-state ws))))
          (zettel-workspace--with-error-logging "state-save"
            (zettel-workspace--write-sexp-file file state)
            (zettel-workspace--log ws "state-save: write complete ws={ws} file={file}" :ws ws :file file))))))))

(defun zettel-workspace--validate-ws-env (ws)
  "Validate that workspace WS has well-formed environment state.
Signals an error with a descriptive message when validation fails."
  (let ((active-env (zettel-workspace--ws-get ws :active-env)))
    (unless (memq active-env zettel-workspace--environment-keys)
      (zettel-workspace--log ws "validate-ws-env: invalid active-env ws={ws} active-env={active_env} allowed={allowed}" :ws ws :active_env (prin1-to-string active-env) :allowed (prin1-to-string zettel-workspace--environment-keys))
      (error "zettel: ws %s has invalid :active-env %S (expected one of %S)"
             ws active-env zettel-workspace--environment-keys))
    (dolist (key zettel-workspace--environment-keys)
      (let ((inst (zettel-workspace--ws-get ws key)))
        (unless (zettel-workspace-instantiation-p inst)
          (zettel-workspace--log ws "validate-ws-env: invalid instantiation ws={ws} env={env} value-type={value_type}" :ws ws :env key :value_type (type-of inst))
          (error "zettel: ws %s missing instantiation struct for %s (got %S)"
                 ws key inst))
        (let ((sid (zettel-workspace-instantiation-session-id inst)))
          (unless (or (null sid) (stringp sid))
            (zettel-workspace--log ws "validate-ws-env: invalid session-id ws={ws} env={env} session-id-type={session_id_type}" :ws ws :env key :session_id_type (type-of sid))
            (error "zettel: ws %s env %s has invalid session-id %S (expected string or nil)"
                   ws key sid))))))
  (zettel-workspace--log ws "validate-ws-env: ws={ws} passed" :ws ws))

;;;; Input history

(defvar-local zettel-workspace--input-history nil
  "List of previous inputs, most recent first.")

(defvar-local zettel-workspace--history-index -1
  "Current position in history. -1 means not browsing.")

(defvar-local zettel-workspace--history-stash nil
  "Stashed in-progress text saved when history browsing begins.")

(defvar-local zettel-workspace--history-navigating nil
  "Non-nil while history navigation is replacing buffer text.")

(defun zettel-workspace--history-push (&optional text)
  "Save TEXT (or current buffer text) to history.
Skips empty strings and duplicates of the most recent entry."
  (let ((text (string-trim (or text (buffer-string))))
        (ws (zettel-workspace--buffer-owner (current-buffer))))
    (cond
     ((string-empty-p text)
      (zettel-workspace--log ws "history-push: skipped empty input ws={ws} history-count={history_count}" :ws ws :history_count (length zettel-workspace--input-history)))
     ((and (equal text (car zettel-workspace--input-history))
           (zettel-workspace--history-head-unsent-p
            zettel-workspace--input-history zettel-workspace--history-discard-entry))
      ;; The words a discard kept are being recorded as sent now: the head
      ;; stays, but it is no longer unsent, so it is never put back in the
      ;; composer after a restart.
      (setq zettel-workspace--history-discard-entry nil)
      (zettel-workspace--log ws "history-push: the unsent discard at the head is now recorded ws={ws} input-chars={input_chars} history-count={history_count}" :ws ws :input_chars (length text) :history_count (length zettel-workspace--input-history)))
     ((equal text (car zettel-workspace--input-history))
      (zettel-workspace--log ws "history-push: skipped duplicate input ws={ws} input-chars={input_chars} history-count={history_count}" :ws ws :input_chars (length text) :history_count (length zettel-workspace--input-history)))
     (t
      (push text zettel-workspace--input-history)
      (zettel-workspace--log ws "history-push: recorded input ws={ws} input-chars={input_chars} history-count={history_count}" :ws ws :input_chars (length text) :history_count (length zettel-workspace--input-history))))))

(defvar-local zettel-workspace--history-discard-entry nil
  "The history item the discard command added, as that very string object, or nil.
Provenance for `zettel-workspace--history-push-discard': only an item the
discard
added is ever replaced, and it is recognized by identity, so a sent prompt
that happens to read the same is never mistaken for one.")

(defun zettel-workspace--history-push-discard ()
  "Save the buffer's text to history as a DISCARD does.
When the MOST RECENT history item was added by a discard and is a strict
substring of the text being discarded now, that item is REPLACED by the
new text (the new discard extends the earlier one); otherwise the text is
pushed as `zettel-workspace--history-push' does."
  (let ((text (string-trim (buffer-string)))
        (ws (zettel-workspace--buffer-owner (current-buffer)))
        (previous (car zettel-workspace--input-history)))
    (if (and previous
             (eq previous zettel-workspace--history-discard-entry)
             (not (equal previous text))
             (string-search previous text))
        (progn
          (setcar zettel-workspace--input-history text)
          (setq zettel-workspace--history-discard-entry (car zettel-workspace--input-history))
          (zettel-workspace--log ws "history-push-discard: replaced the previous discard ws={ws} input-chars={input_chars} history-count={history_count}" :ws ws :input_chars (length text) :history_count (length zettel-workspace--input-history)))
      (let ((count (length zettel-workspace--input-history)))
        (zettel-workspace--history-push text)
        (when (> (length zettel-workspace--input-history) count)
          (setq zettel-workspace--history-discard-entry (car zettel-workspace--input-history)))))))

;; THE PROMPT A WORKSPACE WAS CREATED WITH IS IN ITS HISTORY, whoever created
;; it: the editor's own create, another workspace through the agent API, a
;; Slack message.  None of those prompts passes through the composer, so the
;; daemon states it on the host view (`HostWorkspace.initial_prompt', the
;; creator's own words) and the composer records it here, at the OLDEST end of
;; the ring, because it was the first prompt the workspace was given.  It is
;; recorded when the ring does not already hold it, so the restatement on
;; every host push and on every composer birth records it exactly once.

(declare-function zettel-workspace--input-said-parts "input" (said))
(declare-function zettel-workspace--input-parts-text "input" (parts))
(defvar zettel-workspace-host-update-functions)

(defun zettel-workspace--history-record-initial-prompt (ws said)
  "Record SAID, WS's initial prompt, as the oldest entry of its composer's history.
SAID is the decoded `UserSaid' the host view carries, or nil when WS was
created without one.  Persists the ring when it records.  Returns
`recorded', `present', `none' or `no-composer'."
  (let ((buf (zettel-workspace--input-buffer ws))
        (text (and said
                   (string-trim
                    (zettel-workspace--input-parts-text
                     (plist-get (zettel-workspace--input-said-parts said) :parts))))))
    (cond
     ((or (null text) (string-empty-p text))
      (zettel-workspace--log-verbose ws "elisp.history.initial-prompt ws={ws} outcome=none" :ws ws)
      'none)
     ((null buf)
      (zettel-workspace--log-verbose ws "elisp.history.initial-prompt ws={ws} outcome=no-composer" :ws ws)
      'no-composer)
     ((member text (buffer-local-value 'zettel-workspace--input-history buf))
      (zettel-workspace--log-verbose ws "elisp.history.initial-prompt ws={ws} outcome=present" :ws ws)
      'present)
     (t
      (let ((before (buffer-local-value 'zettel-workspace--input-history buf)))
        (with-current-buffer buf
          (setq zettel-workspace--input-history (append before (list text))))
        ;; A ring that could not be persisted is put back as it was, so the
        ;; next restatement tries the record again rather than finding it
        ;; present in memory alone.
        (condition-case err
            (zettel-workspace--history-save ws)
          (error
           (with-current-buffer buf
             (setq zettel-workspace--input-history before))
           (zettel-workspace--error ws "elisp.history.initial-prompt ws={ws} outcome=save-failed input-chars={input_chars} history-count={history_count} err={err}"
                              :ws ws :input_chars (length text) :history_count (length before) :err (prin1-to-string err))
           (signal (car err) (cdr err)))))
      (zettel-workspace--info ws "elisp.history.initial-prompt ws={ws} outcome=recorded input-chars={input_chars} history-count={history_count}"
                        :ws ws :input_chars (length text)
                        :history_count (length (buffer-local-value 'zettel-workspace--input-history buf)))
      'recorded))))

(defun zettel-workspace--history-on-host-update (ws host)
  "Record the initial prompt HOST states for WS in its composer's history.
Registered on `zettel-workspace-host-update-functions'."
  (zettel-workspace--history-record-initial-prompt ws (plist-get host :initial-prompt)))

(add-hook 'zettel-workspace-host-update-functions #'zettel-workspace--history-on-host-update)

(defun zettel-workspace--history-reset ()
  "Reset history browsing index to the default (not browsing) state."
  (zettel-workspace--log-verbose (zettel-workspace--buffer-owner (current-buffer))
                           "history-reset: index={index} -> -1" :index zettel-workspace--history-index)
  (setq zettel-workspace--history-index -1))

(defun zettel-workspace--history-replace-buffer-text (text)
  "Erase the current buffer and insert TEXT.
Binds `zettel-workspace--history-navigating' to suppress `history-on-change'."
  (let ((zettel-workspace--history-navigating t))
    (erase-buffer)
    (insert text)))

(defun zettel-workspace--history-show-entry (index)
  "Display the history entry at INDEX, or the stash when INDEX is negative.
Updates `zettel-workspace--history-index' and replaces the buffer contents."
  (zettel-workspace--log (zettel-workspace--buffer-owner (current-buffer))
                   "history-show-entry: index={index} history-count={history_count} source={source}"
                   :index index :history_count (length zettel-workspace--input-history) :source (if (< index 0) :stash :history))
  (setq zettel-workspace--history-index index)
  (zettel-workspace--history-replace-buffer-text
   (if (< index 0)
       (or zettel-workspace--history-stash "")
     (nth index zettel-workspace--input-history))))

(defun zettel-workspace--history-prev ()
  "Navigate to the previous (older) history entry."
  (interactive)
  (let ((ws (zettel-workspace--buffer-owner (current-buffer)))
        (history-count (length zettel-workspace--input-history)))
    (cond
     ((zerop history-count)
      (zettel-workspace--log ws "history-prev: no-op empty-history ws={ws} index={index}" :ws ws :index zettel-workspace--history-index))
     ((>= (1+ zettel-workspace--history-index) history-count)
      (zettel-workspace--log ws "history-prev: no-op oldest-entry ws={ws} index={index} history-count={history_count}" :ws ws :index zettel-workspace--history-index :history_count history-count))
     (t
      (let ((next-index (1+ zettel-workspace--history-index)))
        (when (= zettel-workspace--history-index -1)
          (setq zettel-workspace--history-stash (buffer-string))
          (zettel-workspace--log ws "history-prev: stashed draft ws={ws} draft-chars={draft_chars}" :ws ws :draft_chars (length zettel-workspace--history-stash)))
        (zettel-workspace--log ws "history-prev: showing ws={ws} from-index={from_index} to-index={to_index} history-count={history_count}" :ws ws :from_index zettel-workspace--history-index :to_index next-index :history_count history-count)
        (zettel-workspace--history-show-entry next-index))))))

(defun zettel-workspace--history-next ()
  "Navigate to the next (newer) history entry, or restore stashed text."
  (interactive)
  (let ((ws (zettel-workspace--buffer-owner (current-buffer))))
    (if (>= zettel-workspace--history-index 0)
        (let ((next-index (1- zettel-workspace--history-index)))
          (zettel-workspace--log ws "history-next: showing ws={ws} from-index={from_index} to-index={to_index} history-count={history_count}" :ws ws :from_index zettel-workspace--history-index :to_index next-index :history_count (length zettel-workspace--input-history))
          (zettel-workspace--history-show-entry next-index))
      (zettel-workspace--log ws "history-next: no-op at-draft ws={ws} history-count={history_count}" :ws ws :history_count (length zettel-workspace--input-history)))))

(defun zettel-workspace--history-on-change (&rest _)
  "Reset history browsing when the user edits the buffer directly."
  (let* ((ws (zettel-workspace--buffer-owner (current-buffer)))
         (index zettel-workspace--history-index)
         (reset-p (and (not zettel-workspace--history-navigating) (>= index 0))))
    (when reset-p
      (zettel-workspace--log ws "history-on-change resetting from index={index}" :index index)
      (zettel-workspace--history-reset))
    ;; This hook runs for every user edit, so skipped branches remain verbose.
    (zettel-workspace--log-verbose ws "history-on-change: navigating={navigating} index={index} reset={reset}" :navigating zettel-workspace--history-navigating :index index :reset reset-p)))

;;;; History search (completing-read)

(defun zettel-workspace--history-format-candidate (entry index)
  "Return a single-line label for ENTRY at INDEX.
Collapses internal newlines to a visible glyph so multi-line inputs stay
on one line in the completing-read frame.  The INDEX prefix keeps
otherwise-identical entries unique candidates."
  (let ((collapsed (replace-regexp-in-string "[\n\r]+" " ⏎ " entry)))
    (format "%4d  %s" index collapsed)))

(defun zettel-workspace--history-search-candidates ()
  "Return an alist of (LABEL . INDEX) candidates for the current buffer's history.
Index is the position into `zettel-workspace--input-history' (0 = most recent)."
  (let ((candidates (cl-loop for entry in zettel-workspace--input-history
                             for i from 0
                             collect (cons (zettel-workspace--history-format-candidate entry i) i))))
    (zettel-workspace--log-verbose (zettel-workspace--ws-current-log-name) "history-search-candidates: history-count={history_count} candidate-count={candidate_count}" :history_count (length zettel-workspace--input-history) :candidate_count (length candidates))
    candidates))

(defun zettel-workspace-history-search ()
  "Search the input buffer's history via `completing-read'.
Picks any entry (not just adjacent ones) and replaces the buffer with
the selection.  Stashes the in-progress text on first navigation so
`history-next' past the newest entry restores it, matching the
arrow-key navigation flow.  No-op (with a message) when history is
empty."
  (interactive)
  (zettel-workspace--log (zettel-workspace--ws-current-log-name) "history-search: entries={entries}"
                    :entries (length zettel-workspace--input-history))
  (if (null zettel-workspace--input-history)
      (progn
        (zettel-workspace--log (zettel-workspace--ws-current-log-name) "history-search: no-op empty-history")
        (message "[zettel] input history is empty"))
    (let* ((candidates (zettel-workspace--history-search-candidates))
           (choice (condition-case err
                       (completing-read "Claude history: " (mapcar #'car candidates) nil t)
                     (quit
                      (zettel-workspace--log (zettel-workspace--ws-current-log-name) "history-search: cancelled entries={entries}" :entries (length candidates))
                      (signal (car err) (cdr err)))))
           (index (cdr (assoc choice candidates))))
      (unless index
        (zettel-workspace--log (zettel-workspace--ws-current-log-name) "history-search: invalid selection candidate-count={candidate_count}" :candidate_count (length candidates))
        (error "zettel: history search selection was not a candidate"))
      (when (= zettel-workspace--history-index -1)
        (setq zettel-workspace--history-stash (buffer-string))
        (zettel-workspace--log (zettel-workspace--ws-current-log-name) "history-search: stashed draft draft-chars={draft_chars}" :draft_chars (length zettel-workspace--history-stash)))
      (zettel-workspace--log (zettel-workspace--ws-current-log-name) "history-search: selected index={index} candidate-count={candidate_count}" :index index :candidate_count (length candidates))
      (zettel-workspace--history-show-entry index))))
