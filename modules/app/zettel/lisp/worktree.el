;;; worktree.el --- the editor-local remnants of worktree handling -*- lexical-binding: t; -*-

;;; Commentary:

;; WHAT IS LEFT, AND WHY SO LITTLE.  Workspace creation, naming, branch and
;; worktree management, finish and the whole merge machinery are the
;; DAEMON's now: `CreateWorkspace' names and creates everything,
;; `KillWorkspace' / `FinishWorkspace' own the rest, and `verbs.el' is the thin wrapper that calls them.  Emacs
;; runs no `git worktree add', names no branch, preflights no collision and
;; holds no merge state.
;;
;; This file therefore keeps only what has NO wire successor and is
;; deliberately blessed as editor-local:
;;
;;   THE EVAL HELPERS -- `zettel-workspace--eval-code-string' and its formatter,
;;   reached over `emacsclient' by the /zettel-runtime skill.  Debugging
;;   the editor depends on being able to evaluate inside it, and no rpc
;;   replaces that.
;;
;;   THE BRANCH READERS -- `zettel-workspace--workspace-branch' and
;;   `zettel-workspace--git-branch-of-dir', which answer "what branch is this
;;   worktree on" for local display.  Read-only, and never an identity: a
;;   workspace's name is not its branch name.
;;
;;   THE ASYNC GIT BOUNDARY -- `zettel-workspace--async-git', the one wrapper the
;;   surviving `git fetch origin' before a rebase prompt goes through, and
;;   an external boundary registered in core.el.
;;
;;   THE WORKSPACE-DIRECTORY REVERSE LOOKUP and the two buffer helpers
;;   panels.el and core.el call into.
;;
;; Everything else that used to live here -- every creation flavor, the
;; headless name-generation spawn, the one-shot suffix composition, the
;; gns-sockets close round-trip, the per-workspace clipboard, the PGN board,
;; the profiler dump, the main-thread heartbeat, the merge detection and
;; cherry-pick machinery, and the JSON inbox command handlers -- is deleted
;; rather than adapted: each was a workaround for a contract that no longer
;; exists.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

;; Cross-file forward declarations.  These sources load in the dependency
;; order config.el establishes and resolve each other's calls at call time,
;; so the declarations below exist for the byte-compiler alone.
(declare-function zettel-workspace--with-deferred-quit "core")
(declare-function zettel-workspace--deferred-quit-arm-audit "zettel-workspace-core" (context))
(declare-function zettel-workspace--deferred-quit-hand-off "zettel-workspace-core" (context))

(require 'cl-lib)
(require 'subr-x)

(declare-function zettel-workspace--kill-buffer-unasked "core" (buf))
(declare-function zettel-workspace--git-string "zettel-workspace-core" (&rest args))
(declare-function zettel-workspace--path-canonical "zettel-workspace-core" (path))
(declare-function zettel-workspace--ws-get "zettel-workspace-workspace" (ws key))
(declare-function zettel-workspace--ws-add-buffer "zettel-workspace-workspace" (buf persp &optional no-display))
(declare-function zettel-workspace--ws-remove-buffer "zettel-workspace-workspace" (buffer))
(declare-function zettel-workspace--ws-resolve-persp "zettel-workspace-workspace" (ws))
(declare-function zettel-workspace--ws-current-log-name "zettel-workspace-workspace" ())
(declare-function zettel-workspace--live-ws-names "zettel-workspace-workspace" ())

;;;; ---- Initial buffers and the dashboard --------------------------------
;;
;; Both are editor-local presentation, called by panels.el when a workspace
;; opens; neither has anything to do with creating a worktree.

(defcustom zettel-workspace-workspace-initial-buffers nil
  "Alist mapping repo path patterns to files opened when a workspace opens.
Each entry is (PATTERN . FILES) where PATTERN is a regexp matched against
the worktree path with `string-match-p', and FILES is a list of paths
relative to the worktree root.  Files are added to the workspace's
perspective without being displayed.  A missing file is logged and does
not abort anything -- the configuration naming it may simply be for a
sibling repo."
  :type '(alist :key-type regexp :value-type (repeat string))
  :group 'zettel-workspace)

(defun zettel-workspace--open-initial-buffers (ws path)
  "Open the configured initial buffers for workspace WS rooted at PATH."
  (zettel-workspace--log ws "elisp.worktree.initial-buffers ws={ws} path={path}" :ws ws :path path)
  (if-let ((persp (zettel-workspace--ws-resolve-persp ws)))
      (let ((matched nil))
        (dolist (entry zettel-workspace-workspace-initial-buffers)
          (when (string-match-p (car entry) path)
            (setq matched t)
            (dolist (relpath (cdr entry))
              (let ((fullpath (expand-file-name relpath path)))
                (if (file-exists-p fullpath)
                    (progn
                      (zettel-workspace--log ws "elisp.worktree.initial-buffer-open file={file}" :file fullpath)
                      (zettel-workspace--ws-add-buffer (find-file-noselect fullpath) persp t))
                  (zettel-workspace--log ws "elisp.worktree.initial-buffer-missing file={file}" :file fullpath))))))
        (unless matched
          (zettel-workspace--log ws "elisp.worktree.initial-buffers-unmatched path={path}" :path path)))
    (zettel-workspace--log ws "elisp.worktree.initial-buffers-no-persp ws={ws} path={path}" :ws ws :path path)))

(defun zettel-workspace--remove-doom-dashboard ()
  "Remove the Doom dashboard buffer from the current workspace.
Called after `magit-status' opens so magit is the sole main buffer in a
new workspace, rather than the splash screen lingering in the buffer
list."
  (when (boundp '+doom-dashboard-buffer-name)
    (when-let ((dash (get-buffer +doom-dashboard-buffer-name)))
      (zettel-workspace--log (zettel-workspace--ws-current-log-name)
                       "elisp.worktree.remove-dashboard buffer={buffer}" :buffer (buffer-name dash))
      (ignore-errors (zettel-workspace--ws-remove-buffer dash)))))

;;;; ---- Thread-safe buffer teardown --------------------------------------

(defun zettel-workspace--kill-buffer-safely (buf)
  "Kill BUF, tolerating a buffer already dead or never created.
Called from core.el's own teardown paths as well as from the async-git
settle below, which is why it lives at this layer rather than inside
either caller.

DETACHES BUF's PROCESS FIRST, and that detachment is the whole point.
`kill-buffer' runs `kill_buffer_processes', which `delete-process's every
process owning BUF, which delivers a NEW terminal status to that
process's SENTINEL — from inside the kill.  A sentinel that reaches this
helper (every one of ours does: the async-git settle, the async-command
completion, the prompt-summary settle) therefore re-enters itself, kills
the same still-live buffer again, and recurses until Emacs is wedged with
no Lisp error and no log line, because the recursion happens BEFORE the
sentinel's own logging.  That is the `SPC .' hang: an unbounded
Fkill_buffer -> Fdelete_process -> exec_sentinel -> Fkill_buffer stack.

Clearing the sentinel and the filter makes that recursion UNREPRESENTABLE
rather than merely guarded against: the re-delivered status has nowhere
to go, for every caller of this helper at once, so no individual sentinel
has to remember to defend itself.  The query flag is cleared for the same
reason the detachment happens — the kill must not stop to ask."
  (when (and buf (buffer-live-p buf))
    (when-let ((proc (get-buffer-process buf)))
      (set-process-query-on-exit-flag proc nil)
      (set-process-sentinel proc #'ignore)
      (set-process-filter proc #'ignore))
    (zettel-workspace--kill-buffer-unasked buf)))

;;;; ---- The async git boundary -------------------------------------------

(defun zettel-workspace--async-git-settle (proc)
  "Collect PROC's result, kill its buffer and deliver it to the callback.
The quit-inhibited critical section of `zettel-workspace--async-git-sentinel',
named separately so the guard has a body to wrap and tests can drive a
settle directly."
  (let ((ok (zerop (process-exit-status proc)))
        (output (with-current-buffer (process-buffer proc)
                  (string-trim (buffer-string))))
        (callback (process-get proc 'zettel-workspace-callback))
        (log-ws (process-get proc 'zettel-workspace-log-workspace)))
    (unless log-ws
      (zettel-workspace--error
       '(:zettel-workspace-central "a malformed async git process has no captured workspace")
       "elisp.worktree.async-git-missing-log-scope proc={proc}"
       :proc (process-name proc))
      (error "zettel async git process %S has no log workspace"
             (process-name proc)))
    (zettel-workspace--log log-ws "elisp.worktree.async-git-settle proc={proc} status={status} exit={exit}"
                     :proc (process-name proc) :status (process-status proc) :exit (process-exit-status proc))
    (zettel-workspace--kill-buffer-safely (process-buffer proc))
    (funcall callback ok output)))

(defun zettel-workspace--async-git-sentinel (proc _event)
  "Process sentinel for `zettel-workspace--async-git'.

Runs under `zettel-workspace--with-deferred-quit'.  A `C-g' between reading the
output out of the process buffer, killing that buffer and invoking the
callback would leak the buffer and drop the only delivery of the git
result its caller is waiting on.  The quit is deferred to the command
loop instead -- deferred, never swallowed."
  (when (memq (process-status proc) '(exit signal))
    (zettel-workspace--with-deferred-quit "async-git-sentinel"
      (zettel-workspace--async-git-settle proc))))

(defun zettel-workspace--async-git (label git-root args callback)
  "Run git -C GIT-ROOT with ARGS asynchronously.
LABEL names the process and temp buffer.  CALLBACK is called with
\(SUCCESS-P OUTPUT) when the process exits.  This IS the
external-boundary wrapper -- tests mock it via `cl-letf' (see
`zettel-workspace--external-boundary-functions' in core.el)."
  (let* ((workspace (zettel-workspace--ws-name-for-dir git-root))
         (log-ws (if workspace
                     workspace
                   '(:zettel-workspace-central
                     "a git directory outside the roster has no workspace")))
         (buf (generate-new-buffer (format " *zettel-%s*" label))))
    (zettel-workspace--log log-ws "elisp.worktree.async-git label={label} git-root={git_root} args={args}"
                     :label label :git_root git-root :args (prin1-to-string args))
    (let ((proc (apply #'start-process ;; ALLOW-EXTERNAL-BOUNDARY
                       (format "zettel-%s" label)
                       buf
                       "git" "-C" git-root
                       args)))
      (process-put proc 'zettel-workspace-callback callback)
      (process-put proc 'zettel-workspace-log-workspace log-ws)
      (set-process-sentinel proc #'zettel-workspace--async-git-sentinel))))

;;;; ---- Branch readers ----------------------------------------------------
;;
;; READ-ONLY, and never an identity.  A workspace's name is not its branch
;; name (persp "fix-login" may sit on branch "ABC/fix-login"), and the
;; roster row's detail lines are the daemon's own account of the branch --
;; these exist for local display and for the print-branch commands.

(defun zettel-workspace--git-branch-of-dir (dir)
  "Return the abbreviated git branch checked out in DIR, or nil.
Thin wrapper over `git -C DIR rev-parse --abbrev-ref HEAD' that filters
the empty, `fatal' and detached-`HEAD' degenerate outputs down to nil."
  (when (and dir (file-directory-p dir))
    (let ((branch (zettel-workspace--git-string
                   "-C" dir "rev-parse" "--abbrev-ref" "HEAD")))
      (and branch
           (not (string-empty-p branch))
           (not (string-prefix-p "fatal" branch))
           (not (string= branch "HEAD"))
           branch))))

(defun zettel-workspace--workspace-branch (ws)
  "Return the git branch checked out in workspace WS's worktree, or nil.
A detached HEAD answers with the SHA instead: the caller asked what this
worktree is on, and \"HEAD\" would not answer it."
  (when-let* ((path (zettel-workspace--ws-get ws :project-dir))
              (branch (zettel-workspace--git-string
                       "-C" path "rev-parse" "--abbrev-ref" "HEAD"))
              (valid (not (or (string-empty-p branch)
                              (string-prefix-p "fatal" branch)))))
    (zettel-workspace--log ws "elisp.worktree.branch ws={ws} path={path} branch={branch}" :ws ws :path path :branch branch)
    (if (string= branch "HEAD")
        (let ((sha (zettel-workspace--git-string "-C" path "rev-parse" "HEAD")))
          (zettel-workspace--log ws "elisp.worktree.branch-detached ws={ws} sha={sha}" :ws ws :sha sha)
          sha)
      branch)))

;;;; ---- Workspace directory reverse lookup --------------------------------

(defun zettel-workspace--ws-name-for-dir (dir)
  "Return the LIVE workspace name whose `:project-dir' canonicalizes to DIR.
Reverse lookup over the workspace hash; first match wins, because
canonical paths are unique per live workspace by construction.
Tombstoned entries are skipped so a killed workspace's preserved
`:project-dir' cannot shadow a live workspace at the same path."
  (if (not dir)
      (progn
        (zettel-workspace--log '(:zettel-workspace-central "the lookup input names no workspace")
                         "elisp.worktree.ws-name-for-dir dir=nil result=nil")
        nil)
    (let* ((canon (zettel-workspace--path-canonical dir))
           (live-names (zettel-workspace--live-ws-names))
           (result
            (cl-find-if
             (lambda (ws)
               (let ((wd (zettel-workspace--ws-get ws :project-dir)))
                 (and wd (string= (zettel-workspace--path-canonical wd) canon))))
             live-names)))
      (zettel-workspace--log result
                       "elisp.worktree.ws-name-for-dir dir={dir} canonical={canonical} live-count={live_count} result={result}"
                       :dir dir :canonical canon :live_count (length live-names) :result (or result "nil"))
      result)))

(provide 'worktree)

;;; worktree.el ends here
