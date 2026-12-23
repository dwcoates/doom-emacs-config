;;; magit.el --- magit integration for Zettel + user magit commands -*- lexical-binding: t; -*-

;;; Commentary:

;; All magit-related Zettel wiring lives here.  Previously split across
;; the top-level doomdir config.el; moved here so it reloads with the module
;; (see AGENTS.md — no Zettel code in the doomdir config.el).

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

;; magit is an external package and is not installable under `emacs -Q', so
;; its functions and special variables are declared here for the
;; byte-compiler.  The `defvar's matter beyond silencing a warning:
;; `zettel-workspace--magit-status-same-window' let-binds
;; `magit-display-buffer-function' to force same-window display, and without
;; the special declaration that binding compiles LEXICALLY and never reaches
;; `magit-status'.
(declare-function magit--insert-log "magit-log")
(declare-function magit-add-section-hook "magit-section")
(declare-function magit-diff-visit-file "magit-diff")
(declare-function magit-diff-visit-file-other-window "magit-diff")
(declare-function magit-diff-visit-worktree-file "magit-diff")
(declare-function magit-insert-heading "magit-section")
(declare-function magit-log-arguments "magit-log" (&optional mode))
(declare-function magit-log-goto-commit-section "magit-log" (rev))
(declare-function magit-log-setup-buffer "magit-log" (revs args files &optional locked focus))
(declare-function magit-section-update-highlight "magit-section" (&optional force))
(declare-function magit-insert-unpushed-to-upstream-or-recent "magit-status")
(declare-function magit-refresh "magit-mode")
(declare-function magit-restore-window-configuration "magit-mode" (&optional kill-buffer))
(declare-function +magit/quit-all "ext:autoload")
(declare-function magit-status-setup-buffer "magit-status")
(defvar magit-diff-visit-previous-blob)
(defvar magit-display-buffer-function)
(defvar magit-file-section-map)
(defvar magit-hunk-section-map)
(defvar magit-no-confirm)
(defvar magit-previous-window-configuration)
(defvar magit-section-initial-visibility-alist)

;; Cross-file forward declarations.  These sources load in the dependency
;; order config.el establishes and resolve each other's calls at call time,
;; so the declarations below exist for the byte-compiler alone.
(declare-function zettel-workspace--close-buffer-window "panels")
(declare-function zettel-workspace--gh-string-quiet "core")
(declare-function zettel-workspace--git-string "core")
(declare-function zettel-workspace--git-string-quiet "core")
(declare-function zettel-workspace--hide-panels "panels")
(declare-function zettel-workspace--main-worktree-for-dir "workspace")
(declare-function zettel-workspace--panels-visible-p "panels")
(declare-function zettel-workspace-popup-show "popup" (buffer))
(declare-function zettel-workspace--ws-current-name "workspace")
(declare-function zettel-workspace--ws-dir "status")
(declare-function zettel-workspace--ws-get "workspace")

(declare-function magit-commit-at-point "magit-git")

(defcustom zettel-workspace-magit-no-confirm-extras '(abort-revert abort-rebase abort-merge)
  "Extra actions to add to `magit-no-confirm'."
  :type '(repeat symbol)
  :group 'zettel-workspace)

(defcustom zettel-workspace-magit-github-ssh-prefix-regexp "^git@github.com:"
  "Regexp matching the SSH prefix in git remote URLs."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-magit-github-base-url "https://github.com/"
  "Base URL for GitHub, used when converting SSH remote URLs to HTTPS.
Carries the trailing slash `zettel-workspace-magit-github-ssh-prefix-regexp'
consumes along with the SSH prefix's colon — without it, substituting
this in place of \"git@github.com:\" would glue the owner/repo path
directly onto \"github.com\" with no separator at all."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-magit-github-org-regexp "github\\.com/\\([^/]+/[^/]+\\)"
  "Regexp to extract the repository from a GitHub remote URL.
Must contain one capture group for the repository as `<owner>/<repo>\=',
which `zettel-workspace-magit-github-commit-url-format\=' is filled with.  It
matches any owner, so no account is assumed."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-magit-github-commit-url-format "https://github.com/%s/commit/%s"
  "Format string for GitHub commit URLs.
First %s is the repository as `<owner>/<repo>\=', second %s is the commit SHA."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-magit-merge-base-ref nil
  "Base ref the magit-status merge-base section computes against, or nil.
When nil, the merge-base is computed against the repository's main
branch as returned by `magit-main-branch' (typically `master'), so a
workspace forked off `master' shows the commit it forked from.  When a
non-empty string, that ref is used verbatim (e.g. \"origin/master\").
The section is inserted by `zettel-workspace--magit-insert-merge-base' and
shows the single commit where the current branch diverged from the
base ref."
  :type '(choice (const :tag "Repository main branch" nil)
                 (string :tag "Explicit ref"))
  :group 'zettel-workspace)

;;;; --- magit settings and keybindings ---------------------------------------

;;;; --- magit-status merge-base section --------------------------------------

(declare-function magit-main-branch "magit-git")

(defun zettel-workspace--magit-merge-base-ref ()
  "Return the ref to compute HEAD's merge-base against, or nil.
Returns `zettel-workspace-magit-merge-base-ref' when it is a non-empty
string; otherwise the repository's main branch via `magit-main-branch'
\(nil when the repository has no recognizable main branch)."
  (let ((ws (zettel-workspace--ws-current-name)))
    (if (and (stringp zettel-workspace-magit-merge-base-ref)
             (not (string-empty-p zettel-workspace-magit-merge-base-ref)))
        (progn
          (zettel-workspace--log-verbose ws "magit-merge-base-ref: ws={ws} branch=explicit base={base}"
                                    :ws ws :base zettel-workspace-magit-merge-base-ref)
          zettel-workspace-magit-merge-base-ref)
      (let ((base (magit-main-branch)))
        (zettel-workspace--log-verbose ws "magit-merge-base-ref: ws={ws} branch=main-branch configured={configured} base={base}"
                                  :ws ws :configured (prin1-to-string zettel-workspace-magit-merge-base-ref) :base base)
        base))))

(defun zettel-workspace--magit-merge-base-commit ()
  "Return (BASE . SHA) for HEAD's merge-base with BASE, or nil.
BASE is `zettel-workspace--magit-merge-base-ref'; SHA is the merge-base
commit of HEAD and BASE — the point where the current branch diverged
from BASE.  Returns nil when no base ref resolves, when BASE names the
branch HEAD is already on (a branch's merge-base with itself is not
worth showing), or when git yields no usable merge-base.  Git reads
route through `zettel-workspace--git-string-quiet' so tests mock that wrapper
rather than shelling out (see AGENTS.md)."
  (let* ((ws (zettel-workspace--ws-current-name))
         (base (zettel-workspace--magit-merge-base-ref)))
    (if (not base)
        (progn
          (zettel-workspace--log-verbose ws "magit-merge-base-commit: ws={ws} branch=no-base no-section" :ws ws)
          nil)
      (let ((head-branch (zettel-workspace--git-string-quiet
                          "rev-parse" "--abbrev-ref" "HEAD")))
        (if (equal base head-branch)
            (progn
              (zettel-workspace--log-verbose ws "magit-merge-base-commit: ws={ws} branch=on-base base={base} head={head} no-section"
                                        :ws ws :base base :head head-branch)
              nil)
          (let ((sha (zettel-workspace--git-string-quiet "merge-base" "HEAD" base)))
            (if (and (stringp sha)
                     (not (string-empty-p sha))
                     (not (string-prefix-p "fatal" sha)))
                (progn
                  (zettel-workspace--log-verbose ws "magit-merge-base-commit: ws={ws} branch=resolved base={base} head={head} sha={sha}"
                                            :ws ws :base base :head head-branch :sha sha)
                  (cons base sha))
              (zettel-workspace--log-verbose ws "magit-merge-base-commit: ws={ws} branch=invalid-sha base={base} head={head} sha={sha} no-section"
                                        :ws ws :base base :head head-branch :sha (prin1-to-string sha))
              nil)))))))

(defun zettel-workspace--magit-insert-merge-base ()
  "Insert a magit-status section showing HEAD's merge-base with the base ref.
The base ref is resolved by `zettel-workspace--magit-merge-base-ref' and the
section shows the single fork-point commit (where the current branch
diverged from the base) as a navigable `commit' section, so RET on it
runs `magit-show-commit'.  Inserts nothing when
`zettel-workspace--magit-merge-base-commit' returns nil.  Registered on
`magit-status-sections-hook' after the unpushed/recent-commits section."
  (let ((ws (zettel-workspace--ws-current-name)))
    (if-let* ((pair (zettel-workspace--magit-merge-base-commit))
              (base (car pair))
              (sha (cdr pair)))
        (progn
          (zettel-workspace--log-verbose ws "magit-insert-merge-base: ws={ws} branch=insert base={base} sha={sha}"
                                    :ws ws :base base :sha sha)
          (magit-insert-section (commit sha)
            (magit-insert-heading
              (format (propertize "Merge base with %s"
                                  'font-lock-face 'magit-section-heading)
                      base))
            (magit--insert-log nil sha '("-1"))))
      (zettel-workspace--log-verbose ws "magit-insert-merge-base: ws={ws} branch=no-merge-base no-op" :ws ws))))

(after! magit
  (setq magit-no-confirm (append magit-no-confirm zettel-workspace-magit-no-confirm-extras)
        magit-diff-visit-previous-blob nil)

  ;; Unfold these sections by default in magit-status
  (setq magit-section-initial-visibility-alist
        '((unpushed . show)
          (stashes  . show)
          (untracked . show)))

  ;; Show the current branch's merge-base with the base ref (the fork
  ;; point) as a status section, just after the unpushed/recent commits.
  (magit-add-section-hook 'magit-status-sections-hook
                          #'zettel-workspace--magit-insert-merge-base
                          #'magit-insert-unpushed-to-upstream-or-recent
                          t)

  (map! :map (magit-unstaged-section-map magit-staged-section-map magit-untracked-section-map magit-mode-map)
        :desc "Jump to recent commits"
        "g r"
        #'magit-jump-to-unpushed-to-upstream))

;; Section map bindings must be done after magit-diff loads.
(after! magit-diff
  (define-key magit-file-section-map [return] #'magit-diff-visit-worktree-file)
  (define-key magit-file-section-map [C-return] #'magit-diff-visit-file)
  (define-key magit-hunk-section-map [return] #'magit-diff-visit-worktree-file)
  (define-key magit-hunk-section-map [C-return] #'magit-diff-visit-file))

;;;; --- GitHub URL helpers for magit commits -------------------------------

(defun zettel-workspace-magit-open-commit-in-github ()
  "Open the current commit in GitHub browser.
Routes git reads through `zettel-workspace--git-string' so the function
is mockable per AGENTS.md."
  (interactive)
  (let* ((ws (zettel-workspace--ws-current-name))
         (default-directory (zettel-workspace--ws-dir ws))
         (commit-sha (zettel-workspace--git-string "rev-parse" "HEAD"))
         (remote-url (zettel-workspace--git-string "config" "--get" "remote.origin.url"))
         (cleaned-url (replace-regexp-in-string zettel-workspace-magit-github-ssh-prefix-regexp zettel-workspace-magit-github-base-url
                                                (replace-regexp-in-string "\\.git$" "" remote-url)))
         (repo-name (progn
                      (if (string-match zettel-workspace-magit-github-org-regexp cleaned-url)
                          (match-string 1 cleaned-url)
                        (zettel-workspace--log ws "magit-open-commit: ws={ws} branch=invalid-remote dir={dir} remote={remote} cleaned={cleaned} regexp={regexp} commit={commit}"
                                          :ws ws :dir default-directory :remote remote-url :cleaned cleaned-url
                                          :regexp zettel-workspace-magit-github-org-regexp :commit commit-sha)
                        (error "Remote URL '%s' does not match expected pattern" cleaned-url))))
         (github-url (format zettel-workspace-magit-github-commit-url-format repo-name commit-sha)))
    (zettel-workspace--log ws "magit-open-commit: ws={ws} branch=browse dir={dir} remote={remote} repo={repo} commit={commit} url={url}"
                      :ws ws :dir default-directory :remote remote-url :repo repo-name :commit commit-sha :url github-url)
    (browse-url github-url)
    (zettel-workspace--log ws "magit-open-commit: ws={ws} branch=opened url={url}" :ws ws :url github-url)))

(defun zettel-workspace-magit-copy-commit-link ()
  "Copy GitHub link for commit at point in magit buffer.
Routes git reads through `zettel-workspace--git-string' so the function
is mockable per AGENTS.md."
  (interactive)
  (let* ((ws (zettel-workspace--ws-current-name))
         (commit-sha (magit-commit-at-point))
         (default-directory (zettel-workspace--ws-dir ws))
         (remote-url (zettel-workspace--git-string "config" "--get" "remote.origin.url"))
         (cleaned-url (replace-regexp-in-string zettel-workspace-magit-github-ssh-prefix-regexp zettel-workspace-magit-github-base-url
                                                (replace-regexp-in-string "\\.git$" "" remote-url)))
         (repo-name (progn
                      (if (string-match zettel-workspace-magit-github-org-regexp cleaned-url)
                          (match-string 1 cleaned-url)
                        (zettel-workspace--log ws "magit-copy-commit-link: ws={ws} branch=invalid-remote dir={dir} remote={remote} cleaned={cleaned} regexp={regexp} commit={commit}"
                                          :ws ws :dir default-directory :remote remote-url :cleaned cleaned-url
                                          :regexp zettel-workspace-magit-github-org-regexp :commit commit-sha)
                        (error "Remote URL '%s' does not match expected pattern" cleaned-url))))
         (github-url (format zettel-workspace-magit-github-commit-url-format repo-name commit-sha)))
    (zettel-workspace--log ws "magit-copy-commit-link: ws={ws} branch=copy dir={dir} remote={remote} repo={repo} commit={commit} url={url}"
                      :ws ws :dir default-directory :remote remote-url :repo repo-name :commit commit-sha :url github-url)
    (kill-new github-url)
    (zettel-workspace--log ws "magit-copy-commit-link: ws={ws} branch=copied url={url}" :ws ws :url github-url)
    (message "GitHub commit link copied to clipboard: %s" github-url)))

;;;; --- GitHub PR resolution via gh CLI ------------------------------------

(defun zettel-workspace--gh-pr-url-for-branch (project-dir branch)
  "Return the GitHub PR URL for BRANCH in PROJECT-DIR, or nil if none.
Resolves via `gh pr view BRANCH --json url --jq .url' run from
PROJECT-DIR.  Routes through `zettel-workspace--gh-string-quiet' (the
external boundary for the GitHub CLI) so tests mock that wrapper
rather than invoking real `gh' (see AGENTS.md \"No External
Processes or External State in Tests\")."
  (let* ((ws (zettel-workspace--ws-current-name))
         (default-directory (file-name-as-directory project-dir))
         (output (zettel-workspace--gh-string-quiet
                  "pr" "view" branch "--json" "url" "--jq" ".url"))
         (url-p (string-prefix-p "http" output)))
    (zettel-workspace--log ws "gh-pr-url-for-branch: ws={ws} project-dir={project_dir} branch={branch} output={output} branch-result={branch_result}"
                      :ws ws :project_dir project-dir :branch branch :output (prin1-to-string output) :branch_result (if url-p "url" "no-url"))
    (and url-p output)))

(defun zettel-workspace-open-workspace-pr-in-browser ()
  "Open the GitHub PR for the current workspace's branch in the browser.
Resolves the PR URL via `gh' against the workspace's project directory
\(see `zettel-workspace--ws-dir'), not the buffer's `magit-toplevel' — so this
works correctly from any buffer in the workspace.  Errors when no PR is
associated with the current branch.  Routes git reads through
`zettel-workspace--git-string' so the function is mockable per AGENTS.md."
  (interactive)
  (let* ((ws (zettel-workspace--ws-current-name))
         (project-dir (zettel-workspace--ws-dir ws))
         (default-directory (file-name-as-directory project-dir))
         (branch (zettel-workspace--git-string "rev-parse" "--abbrev-ref" "HEAD"))
         (pr-url (zettel-workspace--gh-pr-url-for-branch project-dir branch)))
    (unless pr-url
      (zettel-workspace--log ws "open-workspace-pr: ws={ws} branch=no-pr project-dir={project_dir} git-branch={git_branch}"
                        :ws ws :project_dir project-dir :git_branch branch)
      (user-error "No PR found for branch '%s' in workspace '%s'" branch ws))
    (zettel-workspace--log ws "open-workspace-pr: ws={ws} branch=browse project-dir={project_dir} git-branch={git_branch} url={url}"
                      :ws ws :project_dir project-dir :git_branch branch :url pr-url)
    (browse-url pr-url)
    (zettel-workspace--log ws "open-workspace-pr: ws={ws} branch=opened url={url}" :ws ws :url pr-url)
    (message "Opened PR: %s" pr-url)))

;;;; --- magit-status-workspace ---------------------------------------------

(defun zettel-workspace--magit-display-buffer-same-window (buffer)
  "Display BUFFER in the selected window.
Used as a let-bound override for `magit-display-buffer-function' so
the top-level `magit-status' call from `zettel-workspace-magit-status-workspace'
replaces the current buffer rather than splitting or popping up a
new window.  Returns the window magit should select."
  (let ((ws (zettel-workspace--ws-current-name)))
    (zettel-workspace--log-verbose ws "magit-display-buffer-same-window: ws={ws} buffer={buffer} selected-window={selected_window}"
                              :ws ws :buffer (prin1-to-string buffer) :selected_window (prin1-to-string (selected-window)))
    (display-buffer buffer '(display-buffer-same-window))))

(defun zettel-workspace--magit-displaying (display-fn open-fn)
  "Call OPEN-FN with magit loaded and DISPLAY-FN showing its buffers.
Every magit buffer Zettel opens at a place of its own choosing goes
through here: magit is required (NOERROR) FIRST, and only then is
`magit-display-buffer-function' let-bound to DISPLAY-FN around OPEN-FN.
OPEN-FN receives the `require' result, for its caller's log record.

THE ORDER IS THE POINT.  When magit has not loaded yet,
`magit-display-buffer-function' is not yet special, so a `let' of it
binds LEXICALLY, and the magit entry point inside then autoloads magit,
whose own `defvar' signals (\"Defining as dynamic an already lexical
var\") and aborts magit's load halfway (see
`zettel-workspace--magit-status-same-window').  The require is quiet because
the magit entry point OPEN-FN calls still signals loudly when magit is
genuinely unavailable.  Returns OPEN-FN's value."
  (let ((require-result (require 'magit nil t)))
    (let ((magit-display-buffer-function display-fn))
      (funcall open-fn require-result))))

(defun zettel-workspace--magit-status-same-window (dir)
  "Open `magit-status' for DIR, forcing same-window display.
Binds `magit-display-buffer-function' to
`zettel-workspace--magit-display-buffer-same-window' so the status buffer
replaces the selected window's buffer rather than splitting.

This is the canonical door every workspace-bring-up path opens magit
through (restore via `+workspaces-switch-project-function', worktree
create via `zettel-workspace--drain-pending-magit').  Without the same-window
binding, Doom's
`+magit-display-buffer-fn' routes a `magit-status-mode' buffer through
`+magit--display-buffer-in-direction' (a SPLIT) whenever the selected
window already shows a DIFFERENT repo's `magit-status' buffer — so a
workspace opening its magit while the prior workspace's magit is still
current lands TWO status windows side by side, the double-magit-windows
bug.

Magit MUST be loaded before the `let' below.  When magit has not
loaded yet, `magit-display-buffer-function' is not yet special, so the
`let' binds it LEXICALLY — and the `magit-status' call inside then
autoloads magit, whose own `defvar' of the variable signals
\(\"Defining as dynamic an already lexical var\") and aborts magit's
load halfway.  That was the first-restored-workspace bug: every fresh
session's first workspace came up with no magit (Doom splash instead)
and its snapshot-load await burned the full ready-watchdog timeout.

The `require' is NOERROR on purpose: when magit is genuinely
unavailable the `magit-status-setup-buffer' call below is the canonical
entry point and still signals loudly, so no failure is swallowed — the
quiet require only exists to get magit's `defvar' evaluated before the
`let'.  (In the batch test harness magit is not installable at all;
test-helpers.el declares the variable special instead.)

IT IS `magit-status-setup-buffer', NOT `magit-status', AND THAT IS A
FIX, NOT A STYLE CHOICE.  magit marks `magit-status' `interactive-only'
and names `magit-status-setup-buffer' as the entry point Lisp callers
are to use, because `magit-status' carries the INTERACTIVE fallback: it
re-derives the toplevel, compares it to DIR with `file-equal-p', and on
a mismatch ASKS \\=`y-or-n-p' whether to create a repository there.

That question is unanswerable here and the comparison behind it is
racy.  `file-equal-p' does not compare device and inode; it stats each
path separately and compares the WHOLE `file-attributes' list, mtime,
ctime and size included (files.el, which already documents the same
fragility for Haiku's atime).  Every workspace bring-up opens magit on
a directory the daemon's registration is concurrently writing into
— `.claude/emacs/' lands in the project root — so a write landing
BETWEEN those two stats makes one identical path compare unequal to
itself.  Measured in the e2e Emacs layer at roughly one bring-up in
sixteen: magit then asked \"<dir> is a repository.  Create another in
<dir>? \" of the same directory twice, nothing could answer, the reader
entered a recursive edit and Emacs stopped answering its server socket
entirely — a permanent stall whose only witness was a native backtrace
(e2e/EMACS-LAYER-SPEC.md, removed with that layer on 2026-11-13).

`magit-status-setup-buffer' has no prompt in it, so the question cannot
be asked at all; a directory that is genuinely not a repository signals
loudly from magit's own refresh instead, which is what this module
wants anyway."
  (let ((ws (zettel-workspace--ws-current-name)))
    (zettel-workspace--magit-displaying
     #'zettel-workspace--magit-display-buffer-same-window
     (lambda (require-result)
       (zettel-workspace--log ws "magit-status-same-window: ws={ws} dir={dir} require-result={require_result} magit-loaded={magit_loaded} selected-window={selected_window}"
                         :ws ws :dir dir :require_result (prin1-to-string require-result) :magit_loaded (featurep 'magit) :selected_window (prin1-to-string (selected-window)))
       (magit-status-setup-buffer (file-name-as-directory (expand-file-name dir)))
       (zettel-workspace--log ws "magit-status-same-window: ws={ws} branch=opened dir={dir} selected-window={selected_window}"
                         :ws ws :dir dir :selected_window (prin1-to-string (selected-window)))))))

(defun zettel-workspace-magit-log-commit (ws dir branch commit)
  "Open BRANCH's log in the repository at DIR with point on COMMIT, for WS.
The click on a landed merge's commit in the merge bubble's head
\(`zettel.v1' WatchHostWorkspace's `open_commit_log' arm).  The log
opens in the ONE shared Zettel popup (`zettel-workspace-popup-show'), where
`q' closes it, with the log arguments magit would use itself.

A COMMIT THE LOG DOES NOT SHOW is an old landing beyond the log's commit
limit: the log stays open at its top and the echo area says so.  Returns
the log buffer."
  (zettel-workspace--magit-displaying
   #'zettel-workspace-popup-show
   (lambda (_require-result)
     (let* ((default-directory (file-name-as-directory (expand-file-name dir)))
            (arguments (magit-log-arguments))
            (buffer (magit-log-setup-buffer (list branch) (car arguments) (cadr arguments))))
       (with-current-buffer buffer
         (if (magit-log-goto-commit-section commit)
             (progn
               (magit-section-update-highlight)
               (when-let ((window (get-buffer-window buffer)))
                 (set-window-point window (point)))
               (zettel-workspace--info ws "elisp.magit.log-commit ws={ws} dir={dir} branch={branch} commit={commit} branch=shown"
                                 :ws ws :dir dir :branch branch :commit commit))
           (zettel-workspace--info ws "elisp.magit.log-commit ws={ws} dir={dir} branch={branch} commit={commit} branch=not-in-log"
                             :ws ws :dir dir :branch branch :commit commit)
           (message "zettel: %s is not among the commits %s's log shows" commit branch)))
       buffer))))

(defun zettel-workspace--magit-status-workspace-open (target-fn)
  "Open magit-status for the workspace in the SELECTED window, at TARGET-FN's dir.
The shared body of `zettel-workspace-magit-status-workspace' (`SPC g g') and
`zettel-workspace-magit-status-main-worktree' (`SPC g G').  TARGET-FN is
called with the workspace name and the workspace's directory and
returns the directory magit opens; it may signal to refuse, and it runs
before anything in the frame or the workspace state is touched, so a
refusal leaves both exactly as they were.

Always replaces the current buffer with the target's magit-status
— no splits, no window reuse — regardless of the prior layout or
Zettel panel state.  Forces same-window display by let-binding
`magit-display-buffer-function' for this call only, so other magit
buffers (diffs, logs, etc.) keep their normal display behavior.

If the selected window is a side window, first pops to the frame's
main window so magit replaces the main buffer rather than failing on
the dedicated side window.

When the current workspace is tracked by Zettel, the workspace's
directory is its `:project-dir'.  When the workspace is NOT tracked by
zettel (e.g., the main \"doom\" workspace, or a workspace whose
entry has been killed), the workspace's directory is
`default-directory' so magit still opens, and no workspace state is
written.

When the Claude panels are visible (they always fill the frame —
fullscreen is the sole display format), closes the input window and
un-dedicates the webview window before opening magit so that
`display-buffer-same-window' can replace the webview window cleanly
instead of splitting it.

The workspace's `:fullscreen-config' (the layout under the panels) is
KEPT: `q' on the status buffer (`zettel-workspace-magit-status-quit') brings
the panels back, and their later close restores that layout again.
While magit holds the frame no close path runs, and a mount before `q'
replaces the configuration (`zettel-workspace--save-pre-panel-layout')."
  (let* ((ws (zettel-workspace--ws-current-name))
         (tracked-error nil)
         (tracked-dir (condition-case err
                          (zettel-workspace--ws-dir ws)
                        (error
                         (setq tracked-error err)
                         nil)))
         (ws-dir (or tracked-dir default-directory))
         (dir (funcall target-fn ws ws-dir)))
    (when (window-parameter (selected-window) 'window-side)
      (zettel-workspace--log ws "magit-status-workspace: ws={ws} branch=side-window selected={selected} main={main}"
                        :ws ws :selected (prin1-to-string (selected-window)) :main (prin1-to-string (window-main-window)))
      (select-window (window-main-window)))
    (zettel-workspace--log ws "magit-status-workspace: same-window ws-dir={ws_dir} dir={dir} tracked={tracked} tracked-error={tracked_error} selected-window={selected_window}"
                      :ws_dir ws-dir :dir dir :tracked (if tracked-dir "yes" "no") :tracked_error (prin1-to-string tracked-error) :selected_window (prin1-to-string (selected-window)))
    (when tracked-dir
      ;; When the panels are visible, close the input window and un-dedicate
      ;; the webview window so magit can replace the webview window via
      ;; same-window display without splitting it (the webview window is
      ;; dedicated, which blocks same-window).
      (if (zettel-workspace--panels-visible-p)
        (let ((input-buf (zettel-workspace--ws-get ws :input-buffer))
              (webview-buf (zettel-workspace--ws-get ws :frontend-buffer)))
          (zettel-workspace--log ws "magit-status-workspace: ws={ws} branch=panels-visible input={input} frontend={frontend}"
                            :ws ws :input (prin1-to-string input-buf) :frontend (prin1-to-string webview-buf))
          (when input-buf
            (zettel-workspace--close-buffer-window input-buf))
          (when webview-buf
            (if-let ((webview-win (get-buffer-window webview-buf)))
                (progn
                  (zettel-workspace--log ws "magit-status-workspace: ws={ws} branch=select-frontend-window frontend={frontend} window={window}"
                                    :ws ws :frontend (prin1-to-string webview-buf) :window (prin1-to-string webview-win))
                  (set-window-dedicated-p webview-win nil)
                  (select-window webview-win))
              (zettel-workspace--log ws "magit-status-workspace: ws={ws} branch=no-frontend-window frontend={frontend}"
                                :ws ws :frontend (prin1-to-string webview-buf)))))
        (zettel-workspace--log ws "magit-status-workspace: ws={ws} branch=panels-hidden" :ws ws)))
    (zettel-workspace--magit-status-same-window dir)
    (zettel-workspace--log ws "magit-status-workspace: ws={ws} branch=complete dir={dir} tracked={tracked}"
                      :ws ws :dir dir :tracked (if tracked-dir "yes" "no"))))

(defun zettel-workspace-magit-status-workspace ()
  "Open magit-status for the workspace's own worktree in the SELECTED window.
See `zettel-workspace--magit-status-workspace-open' for the window and panel
handling."
  (interactive)
  (zettel-workspace--magit-status-workspace-open (lambda (_ws ws-dir) ws-dir)))

(defun zettel-workspace--magit-main-worktree-target (ws ws-dir)
  "Return the main worktree of the repository holding WS-DIR, for WS.
Refuses with a `user-error' when WS-DIR is in no git repository, after
recording the failure through `zettel-workspace--error'."
  (or (zettel-workspace--main-worktree-for-dir ws-dir)
      (progn
        (zettel-workspace--error ws "magit-status-main-worktree: ws={ws} ws-dir={ws_dir} cause=not-a-git-repository"
                           :ws ws :ws_dir ws-dir)
        (user-error "zettel: %s is in no git repository" ws-dir))))

(defun zettel-workspace-magit-status-main-worktree ()
  "Open magit-status for the repository's MAIN worktree in the SELECTED window.
Like `zettel-workspace-magit-status-workspace' (`SPC g g'), but opens the main
checkout of the repository the workspace's worktree belongs to rather
than the workspace's own worktree.  See
`zettel-workspace--magit-status-workspace-open' for the window and panel
handling."
  (interactive)
  (zettel-workspace--magit-status-workspace-open #'zettel-workspace--magit-main-worktree-target))

;;;; --- q on magit-status: leave magit, restore the windows it replaced ----

(defun zettel-workspace--magit-status-quit-branch (saved)
  "Name what `zettel-workspace-magit-status-quit' does with SAVED, for its log
record.
SAVED is the status buffer's `magit-previous-window-configuration'.
`magit-restore-window-configuration' only restores a configuration of
the selected frame, so one from another frame is named apart."
  (cond ((null saved) "no-saved-windows")
        ((eq (window-configuration-frame saved) (selected-frame)) "restore-windows")
        (t "other-frame")))

(defun zettel-workspace-magit-status-quit ()
  "Close magit for this repository and restore the windows magit-status replaced.
`q' on every magit-status buffer.  Doom's `+magit/quit' (still `q' on
every other magit buffer) quits the window with
`magit-mode-quit-window', which in a single-window frame only switches
it to a previous buffer.  Where the status buffer replaced the agent
panels, the only buffers that switch may pick are other magit buffers:
the panels are skipped by `zettel-workspace--prev-buffer-skip-agent-panel'
and other workspaces' buffers by the perspective's frame predicate.  So
`q' alternated between the status and log buffers, and `+magit/quit'
never saw the last magit window go.

This command leaves magit instead:

1. `magit-restore-window-configuration' buries the status buffer and
   puts back the configuration magit saved when it displayed it
   (`magit-save-window-configuration', on
   `magit-pre-display-buffer-hook').  When the status buffer replaced
   the panels, that configuration shows the webview alone, and
   `zettel-workspace-window--ensure-layout' rebuilds the two-panel layout.
2. `+magit/quit-all' kills every magit buffer of the repository, run
   from the status buffer so the repository is the status buffer's.

With no saved configuration (the status buffer was shown without
`magit-display-buffer', e.g. by `switch-to-buffer'), step 1 only buries
it, and step 2 still closes magit, so `q' never lands on another magit
buffer."
  (interactive)
  (let ((ws (zettel-workspace--ws-current-name))
        (status (current-buffer)))
    (unless (derived-mode-p 'magit-status-mode)
      (zettel-workspace--error ws "elisp.magit.status-quit ws={ws} buffer={buffer} mode={mode} cause=not-a-magit-status-buffer"
                         :ws ws :buffer (buffer-name status) :mode (prin1-to-string major-mode))
      (user-error "zettel: %s is not a magit-status buffer" (buffer-name status)))
    (zettel-workspace--info ws "elisp.magit.status-quit ws={ws} buffer={buffer} dir={dir} branch={branch}"
                      :ws ws :buffer (buffer-name status) :dir default-directory
                      :branch (zettel-workspace--magit-status-quit-branch
                       magit-previous-window-configuration))
    (magit-restore-window-configuration)
    (with-current-buffer status
      (+magit/quit-all))))

;;;; --- Hide Claude panels before magit-status RET actions -----------------

(defcustom zettel-workspace-magit-hide-panels-advised-fns
  '(magit-visit-thing
    magit-diff-visit-file
    magit-diff-visit-worktree-file
    magit-show-commit
    magit-show-refs
    magit-show-refs-current
    magit-show-refs-head
    magit-show-refs-other
    magit-stash-show
    magit-visit-work)
  "Magit commands that should hide Claude panels before running.
The advice only fires when the command is invoked from a buffer whose
`major-mode' is `magit-status-mode', so triggering the same commands
from a magit-diff/log buffer does not disturb panels."
  :type '(repeat symbol)
  :group 'zettel-workspace)

(defun zettel-workspace--magit-hide-panels-before-action (&rest _)
  "Hide Zettel panels before a magit-status RET action opens a new buffer.
No-op unless the caller's buffer is in `magit-status-mode' and both
panels are currently visible.  Routes through `zettel-workspace--hide-panels'
so `:repl-state'/`:agent-state' are left untouched — the panels simply
become hidden, matching the behavior of other non-user-initiated close
paths (see `zettel-workspace--on-simple-close' for the user-initiated close)."
  (let* ((ws (zettel-workspace--ws-current-name))
         (in-status (eq major-mode 'magit-status-mode))
         (panels-visible (and in-status (zettel-workspace--panels-visible-p))))
    (zettel-workspace--log ws "magit-hide-panels-before-action: ws={ws} mode={mode} in-status={in_status} panels-visible={panels_visible} branch={branch}"
                      :ws ws :mode (prin1-to-string major-mode) :in_status in-status :panels_visible panels-visible
                      :branch (if panels-visible "hide" "no-op"))
    (when panels-visible
      (zettel-workspace--hide-panels))))

(dolist (fn zettel-workspace-magit-hide-panels-advised-fns)
  (advice-add fn :before #'zettel-workspace--magit-hide-panels-before-action))

;;;; --- Keybindings --------------------------------------------------------

(map! :leader
      :desc "Magit status for workspace"     "g g" #'zettel-workspace-magit-status-workspace
      :desc "Magit status for main worktree" "g G" #'zettel-workspace-magit-status-main-worktree
      :desc "Open commit in GitHub"          "g O" #'zettel-workspace-magit-open-commit-in-github)

(map! :leader
      (:prefix "j"
       :desc "Open workspace PR in browser" "P" #'zettel-workspace-open-workspace-pr-in-browser))

(map! :map magit-status-mode-map
      "g c" #'zettel-workspace-magit-copy-commit-link
      "g C" #'zettel-workspace-magit-open-commit-in-github
      "q"   #'zettel-workspace-magit-status-quit
      :nv "q" #'zettel-workspace-magit-status-quit)

(map! :map (magit-status-mode-map magit-diff-section-base-map magit-diff-section-map)
      "C-<return>" #'magit-diff-visit-file-other-window)

;;; magit.el ends here
