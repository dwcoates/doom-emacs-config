;;; commands.el --- canned prompts and editor-local conveniences -*- lexical-binding: t; -*-

;;; Commentary:

;; TWO KINDS OF THING LIVE HERE, and nothing else.
;;
;; THE CANNED PROMPT FAMILIES (explain / diff / PR / rebase / tests / lint /
;; quality / coverage).  Each composes prompt TEXT and hands it to the
;; composer pipeline (`zettel-workspace--send') under its own `PromptOrigin'.
;; They are legitimate because PROMPT COMPOSITION IS FREE: composing text
;; before submission is not rewriting what was submitted, and what is
;; submitted is what is drawn.  Every family is generated from one macro
;; over one scope table, so a new scope is a table row rather than five
;; hand-written commands.
;;
;; THE EDITOR-LOCAL CONVENIENCES: file-reference formatting and copying,
;; opening code through the ONE shared popup subroutine, the most-recent-file
;; cache, and workspace navigation.
;;
;; WHAT IS GONE, and why none of it was adapted.  The workspace snapshot
;; (save / load / archive / restore / tombstones), the rich revival picker
;; and `--establish-workspace': THE DAEMON IS THE SOURCE of which
;; workspaces exist, and Emacs opens tabs from the roster stream on connect.
;; A durable Emacs-side roster could only ever disagree with it.  Client
;; tab ORDERING and HIDING (push/pull tab, priority reseating): tabs follow
;; roster order strictly, priority included, and the resolver does the
;; ordering.  The switch-to-N chords are NOT in that category and are back:
;; a numeral that names a SLOT OF THE DRAWN BAR reads the given order
;; instead of authoring one.  The interrupt family: the CLEAN TURN STOP is
;; back on `C-c C-k' (`zettel-workspace-interrupt-turn', verbs.el) against the
;; `Interrupt' verb's `turn' target, restored by owner order; the fan-wide
;; and detached-work stops remain the footer's, whose `all_agents' and
;; FeedId targets need feed vocabulary this client does not hold.  Finish,
;; land and kill: `verbs.el' owns them as thin wrappers now.  The per-workspace
;; clipboard: dead with the host command loop that populated it.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

;; `magit-section' objects are EIEIO instances; `eieio-oref' reads their
;; slots.
(require 'eieio)

(require 'cl-lib)
(require 'subr-x)

(declare-function zettel-workspace-status-tab-state "status" (ws))
(declare-function zettel-workspace--now-unix-ms "zettel-workspace-core" ())
(declare-function zettel-workspace-annotation-column "zettel-workspace-core" (names gap))
(defvar zettel-workspace--color-merging-purple)
(declare-function zettel-workspace--path-canonical "zettel-workspace-core" (path))
(declare-function zettel-workspace--ws-current-name "zettel-workspace-workspace" ())
(declare-function zettel-workspace--ws-current-log-name "zettel-workspace-workspace" ())
(declare-function zettel-workspace--ws-log-name "zettel-workspace-workspace" (ws))
(declare-function zettel-workspace--ws-log-scope "zettel-workspace-workspace" (ws))
(declare-function zettel-workspace--ws-get "zettel-workspace-workspace" (ws key))
(declare-function zettel-workspace--ws-put "zettel-workspace-workspace" (ws key value))
(declare-function zettel-workspace--ws-known-p "zettel-workspace-workspace" (ws))
(declare-function zettel-workspace--ws-dir "zettel-workspace-status" (ws))
(declare-function zettel-workspace--live-ws-names "zettel-workspace-workspace" ())
(declare-function zettel-workspace--ws-switch-project "zettel-workspace-workspace" (project))
(declare-function zettel-workspace--ws-register-project "zettel-workspace-workspace" (dir))
(declare-function zettel-workspace--ws-resolve-persp "zettel-workspace-workspace" (ws))
(declare-function zettel-workspace--ws-add-buffer "zettel-workspace-workspace" (buf persp &optional no-display))
(declare-function zettel-workspace--ws-by-ref-id "zettel-workspace-workspace" (id))
(declare-function zettel-workspace--ws-name-for-dir "zettel-workspace-worktree" (dir))
(declare-function zettel-workspace--arm-landing-panels "zettel-workspace-workspace" (target))
(declare-function zettel-workspace--panels-note-arrival-reason "zettel-workspace-panels"
                  (id reason))
(declare-function zettel-workspace--async-git "zettel-workspace-worktree" (label root args callback))
(declare-function zettel-workspace--async-command "zettel-workspace-core" (label dir command callback &optional input))
;; `zettel-workspace--config-file' is defined by config.el at the module root,
;; which is the loader rather than a lisp/ source.
(defvar zettel-workspace--config-file)
(declare-function zettel-workspace--send "zettel-workspace-input" (origin &optional prompt ws force))
(declare-function zettel-workspace--read-input-buffer "zettel-workspace-input" (ws))
(declare-function zettel-workspace-popup-open "zettel-workspace-popup" (path &optional line))
(declare-function zettel-workspace-host-register "zettel-workspace-host" (conn dir on-done &optional workspace on-refused))
(declare-function zettel-workspace-verbs-register-refusal-sentence "verbs" (dir value))
(declare-function zettel-workspace-host-request-switch "host" (target trigger &optional name narrow-keys))
(declare-function zettel-workspace-host-pending-selection "host" ())
(declare-function zettel-workspace-link-primary "zettel-workspace-daemon-link" ())
(declare-function zettel-workspace-verbs-select-minted "zettel-workspace-verbs"
                  (ref dispatched-at &optional lander))
(declare-function zettel-workspace-host-editor-switch-count "host" ())
(declare-function zettel-workspace-verbs--land-on-tab "zettel-workspace-verbs" (ref why ws))
(declare-function zettel-workspace-verb-set-backlogged "verbs" (ws backlogged))
(declare-function zettel-workspace--completing-read-under-ivy "core" (alist entry prompt table))
(declare-function zettel-workspace-verb-open "zettel-workspace-verbs" (ref))
(declare-function zettel-workspace-verb-swap "zettel-workspace-verbs" (ws target))
(declare-function zettel-workspace-verb-move "zettel-workspace-verbs" (ws target))
(declare-function zettel-workspace-workspace-progress-report "mutation-progress" (kind phase &rest details))
(declare-function zettel-workspace-verbs--all-rows "zettel-workspace-verbs" (&optional roster))
(declare-function zettel-workspace-roster-thread-p "zettel-workspace-roster" (ws))
(declare-function zettel-workspace-roster-space-name "zettel-workspace-roster" (open))
(declare-function zettel-workspace-roster-space-repository "zettel-workspace-roster" (lead))
(declare-function zettel-workspace-roster-tab-order "zettel-workspace-roster" ())
(declare-function zettel-workspace-roster-drawn-rows "zettel-workspace-roster" (&optional roster with-folded))
(declare-function zettel-workspace-roster-drawn-tab-order "zettel-workspace-roster" ())
(declare-function zettel-workspace-roster-family-of "zettel-workspace-roster" (name &optional roster))
(declare-function zettel-workspace-roster-numbered-tab "zettel-workspace-roster" (number))
(declare-function zettel-workspace-roster-tab-number-of "zettel-workspace-roster" (name))
(declare-function zettel-workspace-roster-selection-recency-order "zettel-workspace-roster" (names &optional instant-fn))
(declare-function zettel-workspace-roster-selectable-entries "zettel-workspace-roster" (conn merged-pages))
(declare-function zettel-workspace-roster-unmerged-entries "zettel-workspace-roster" ())
(declare-function zettel-workspace-roster-row-instant-ms "zettel-workspace-roster" (row field))
(declare-function zettel-workspace-roster-threads "zettel-workspace-roster" (&optional roster))
(declare-function zettel-workspace-roster-thread-row-ws "zettel-workspace-roster" (row))
(declare-function zettel-workspace-roster-last-interacted-ms "roster" (ws))
(declare-function zettel-workspace-verb-show-ref "verbs" (ref))
(declare-function zettel-workspace-roster-shown-app "zettel-workspace-roster" (&optional roster))
(declare-function zettel-workspace-roster-shown-section "zettel-workspace-roster" (&optional roster))
(declare-function zettel-workspace-roster-section-key-target "zettel-workspace-roster"
                  (section number &optional roster))
(declare-function zettel-workspace-roster-section-last-key-number "zettel-workspace-roster"
                  (section &optional roster))
(declare-function zettel-workspace-thread-new "threads" ())
(declare-function zettel-workspace-roster-last-finished-name "zettel-workspace-roster" (names))
(declare-function zettel-workspace-roster-last-turn-ended-ms "zettel-workspace-roster" (ws))
(declare-function zettel-workspace-roster-last-started-name "zettel-workspace-roster" (names))
(declare-function zettel-workspace-roster-last-turn-started-ms "zettel-workspace-roster" (ws))
(declare-function zettel-workspace-roster-row-ref "zettel-workspace-roster" (row))
(declare-function zettel-workspace-roster-row-finished-p "zettel-workspace-roster" (row))
(declare-function zettel-workspace-roster-row-name "zettel-workspace-roster" (row))
(declare-function zettel-workspace-roster-row-name-prefix "zettel-workspace-roster" (row))
(declare-function zettel-workspace-roster-row-repository-name "zettel-workspace-roster" (row))
(declare-function zettel-workspace-name-prefix-string "zettel-workspace-status" (prefix &optional height frame))
(declare-function zettel-workspace-verbs--roster-or-view "zettel-workspace-verbs" (roster))
(declare-function zettel-workspace-roster-walk "zettel-workspace-roster" (roster))
(declare-function zettel-workspace-roster-ws-repository "zettel-workspace-roster" (ws))
(declare-function zettel-workspace-roster-merged-entries-sync "zettel-workspace-roster"
                  (conn &optional max-pages))
(declare-function zettel-workspace-verbs--conn "zettel-workspace-verbs" (&optional ws))
(defvar zettel-workspace-roster-merged-page-size)
(declare-function zettel-workspace-roster-repository-of "zettel-workspace-roster" (id &optional roster))
(declare-function zettel-workspace-roster-ws-repository-lead "zettel-workspace-roster" (ws))
(declare-function zettel-workspace-roster-row-status "zettel-workspace-roster" (row))
(declare-function zettel-workspace-roster-row-instant-ms "zettel-workspace-roster" (row field))
(declare-function zettel-workspace-roster-row-merged-at "zettel-workspace-roster" (row))
(declare-function zettel-workspace-roster-row-finished-by-user-at "zettel-workspace-roster" (row))
(declare-function zettel-workspace-roster-row-finished-at "zettel-workspace-roster" (row))
(declare-function zettel-workspace-roster-row-finished-by "zettel-workspace-roster" (row))
(declare-function zettel-workspace-roster-row-commit-count "zettel-workspace-roster" (row))
(declare-function zettel-workspace-roster-row-summary "zettel-workspace-roster" (row))
(declare-function zettel-workspace-status-roster-mark "zettel-workspace-status" (arm &optional glyph))
(declare-function zettel-workspace-status--glyph-char "zettel-workspace-status" (name))
(declare-function zettel-workspace-format-age "core" (at-ms now-ms))
(declare-function magit-current-section "magit-section" ())
(declare-function magit-file-at-point "magit-git" (&optional expand assert))
(declare-function magit-toplevel "magit-git" (&optional directory))
(declare-function magit-section-match "magit-section" (condition &optional section))

;;;; ---- Canned prompt texts ----------------------------------------------

(defcustom zettel-workspace-branch-diff-spec
  "changes in current branch (git diff $(git merge-base HEAD origin/master))"
  "Change-spec string used for branch-level diff analysis commands."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-explain-diff-prompt
  "please explain the changes"
  "Prompt sent to the agent by explain-diff commands."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-update-pr-diff-prompt
  "please update the PR description"
  "Prompt sent to the agent by update-pr-diff commands."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-update-pr-prompt
  "please update the PR description for the PR corresponding to our branch"
  "Prompt sent to the agent by `zettel-workspace-update-pr'."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-rebase-onto-origin-master-prompt
  "please rebase the current branch onto origin/master (I already ran `git fetch origin` for you), resolving any conflicts as appropriate"
  "Prompt sent to the agent by `zettel-workspace-rebase-onto-origin-master'."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-create-or-update-pr-base-flags
  '("commit" "--patch" "--self-certified" "--add-to-merge-queue" "--rebase")
  "Default flag list for the /create-or-update-pr slash command.
`zettel-workspace-create-or-update-pr' joins these into the prompt, dropping
any flag whose exclusion symbol appears in its EXCLUDED argument.
The list never holds `--wait-for-merge': the workspace learns the
merge from the daemon's follow of its owned pull request link, and a
skill's background wait would outlive the merge and hold it open."
  :type '(repeat string)
  :group 'zettel-workspace)

(defcustom zettel-workspace-run-tests-prompt
  "please run tests, and summarize the issues found and probable causes"
  "Prompt sent to the agent by run-tests commands."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-run-lint-prompt
  "please run lint, and address any issues found"
  "Prompt sent to the agent by run-lint commands."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-run-all-prompt
  "please run lint and tests, and address any issues found for both"
  "Prompt sent to the agent by run-all commands."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-test-quality-prompt
  "please analyze tests to ensure they are following AAA standards for testing. Please be sure to confine your analysis to the specified context (branch, HEAD, uncommitted changes, etc). They should be employing DRY principle for refactoring as well (extract repeated code into helpers, use builder pattern to facilitate test DSL). We should only be testing one thing per test (can extract tests into subtests to ensure this). Ensure that tests are correctly grouped into subtests, and that very similar/redundant suites are merged. We should not be using ANY timing logic in tests. If there is any timing logic found, surface it. It is FINE for potentially hanging tests to become unblocked with ERROR after some amount of time -- we are only concerned with not attempting to ballpark synchronization via time. We should be careful to NOT reduce the production code path coverage of our refactors -- for example, we should avoid removing asserts in the effort to 'only test one thing', and instead prefer adding a new subtest. Please spin up ONE AGENT PER TEST FILE!"
  "Prompt sent to the agent by test-quality commands."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-test-coverage-prompt
  "Please be sure to confine your analysis to the specified context (branch, HEAD, uncommitted changes, etc). <<IF AND ONLY IF YOU JUST PRODUCED A LIST OF EDGE CASES>>: write up a plan for producing a unit test that covers each and every one of the edge cases you just enumerated. Each test should cover *precisely* one edge case. Each test file should be worked on by a separate agent. <<IF AND ONLY IF YOU DID NOT -- I REPEAT, NOT -- JUST PRODUCE A LIST OF EDGE CASES IN YOUR LAST RESPONSE MESSAGE>>: please enumerate each and every edge cases introduced or modified by each and every function added or modified."
  "Prompt sent to the agent by test-coverage commands."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-diff-analysis-message-template "for the %s, %s"
  "Format string for diff analysis messages.
First %s is the change-spec, second %s is the prompt."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-explain-prompt-template "please explain %s"
  "Format string for the explain command prompt.
%s is replaced with the context reference (file:line or file:range)."
  :type 'string
  :group 'zettel-workspace)

;;;; ---- The one send site every canned prompt uses ------------------------

(defun zettel-workspace--send-to-agent (text origin)
  "Submit TEXT to the current workspace's agent under ORIGIN.
Goes through the composer pipeline like every other send, so TEXT is
gated, wrapped into a `UserSaid' and submitted with an idempotency key
and this call site's own origin -- a canned prompt is not a privileged
path, it is a prompt whose words the editor happened to compose."
  (let ((ws (zettel-workspace--ws-current-name)))
    (zettel-workspace--log ws "elisp.commands.send-to-agent len={len} origin={origin}" :len (length text) :origin (prin1-to-string origin))
    (zettel-workspace--send origin text ws)))

;;;; ---- File reference helpers --------------------------------------------

(defun zettel-workspace--buffer-relative-path ()
  "Return the current buffer's file path relative to the workspace root."
  (let ((file (buffer-file-name))
        (ws (zettel-workspace--ws-current-name)))
    (unless file
      (zettel-workspace--log ws "elisp.commands.relative-path-refused buffer={buffer}" :buffer (buffer-name))
      (user-error "Buffer %s is not visiting a file" (buffer-name)))
    (let ((rel (file-relative-name (zettel-workspace--path-canonical file)
                                   (zettel-workspace--ws-dir ws))))
      (zettel-workspace--log ws "elisp.commands.relative-path path={path}" :path rel)
      rel)))

(defun zettel-workspace--format-file-ref ()
  "Return a file:line or file:startline-endline reference string.
With an active region: file:startline-endline, and the mark is
deactivated.  Without one: file:line."
  (let ((rel (zettel-workspace--buffer-relative-path)))
    (if (use-region-p)
        (let ((start-line (line-number-at-pos (region-beginning)))
              (end-line (line-number-at-pos (region-end))))
          (deactivate-mark)
          (zettel-workspace--log (zettel-workspace--ws-current-log-name)
                           "elisp.commands.file-ref branch=region start={start} end={end}"
                           :start start-line :end end-line)
          (format "%s:%d-%d" rel start-line end-line))
      (zettel-workspace--log (zettel-workspace--ws-current-log-name)
                       "elisp.commands.file-ref branch=single-line line={line}"
                       :line (line-number-at-pos (point)))
      (format "%s:%d" rel (line-number-at-pos (point))))))

(eval-when-compile
  ;; Register magit-hunk-section's `to-range' slot name with eieio so the
  ;; `eieio-oref' below compiles warning-free without magit on the
  ;; compile-time load path.  Compile-time only; defines nothing at runtime.
  (cl-defstruct (zettel-workspace--magit-hunk-slot-shim) to-range))

(defun zettel-workspace--format-magit-hunk-ref ()
  "Format a file reference for the current magit hunk context.
Returns \"file:startline-endline\" from the hunk's to-range."
  (let* ((section (magit-current-section))
         (file (magit-file-at-point))
         (range (eieio-oref section 'to-range))
         (start (car range))
         (len (cadr range))
         (end (+ start len -1))
         (rel (file-relative-name
               (zettel-workspace--path-canonical (expand-file-name file (magit-toplevel)))
               (zettel-workspace--ws-dir (zettel-workspace--ws-current-name))))
         (ref (format "%s:%d-%d" rel start end)))
    (zettel-workspace--log (zettel-workspace--ws-current-log-name)
                     "elisp.commands.magit-hunk-ref ref={ref}" :ref ref)
    ref))

(defun zettel-workspace--context-reference ()
  "Return a context-appropriate file reference string.
In a magit hunk: that hunk's file:startline-endline.  Otherwise
`zettel-workspace--format-file-ref', which handles region and point alike."
  (if (and (derived-mode-p 'magit-diff-mode 'magit-status-mode 'magit-revision-mode)
           (magit-section-match 'hunk))
      (progn
        (zettel-workspace--log (zettel-workspace--ws-current-log-name)
                         "elisp.commands.context-ref branch=magit-hunk")
        (zettel-workspace--format-magit-hunk-ref))
    (zettel-workspace--log (zettel-workspace--ws-current-log-name)
                     "elisp.commands.context-ref branch=standard")
    (zettel-workspace--format-file-ref)))

;;;; ---- Opening code ------------------------------------------------------

(defun zettel-workspace-link-code (file start-line &optional _end-line workspace)
  "Open FILE at START-LINE through the ONE shared editor popup.
Entry point for the /zettel-runtime skill.  Everything about HOW the
file is shown -- the window the shared popup takes, dired for a
directory -- belongs to `zettel-workspace-popup-open' and is deliberately not
re-decided here: divergence between the call sites of that subroutine is
a defect, so this site has no display logic of its own.

When WORKSPACE is given the buffer is also registered into that
workspace's perspective, so it is owned by the right perspective rather
than leaking into whichever one happened to be current."
  (let* ((path (expand-file-name file))
         (buf (zettel-workspace-popup-open path start-line))
         (ws (or workspace (zettel-workspace--ws-current-name))))
    (when (and workspace buf)
      (when-let ((persp (zettel-workspace--ws-resolve-persp workspace)))
        (zettel-workspace--ws-add-buffer buf persp nil)))
    (zettel-workspace--log ws "elisp.commands.link-code file={file} line={line} workspace={workspace}"
                     :file path :line start-line :workspace (and workspace t))
    buf))

;;;; ---- Diff analysis families --------------------------------------------

(defun zettel-workspace--send-diff-analysis (change-spec prompt)
  "Submit a diff analysis request.
CHANGE-SPEC describes which changes; PROMPT is the analysis instruction."
  (let ((msg (format zettel-workspace-diff-analysis-message-template change-spec prompt)))
    (zettel-workspace--log (zettel-workspace--ws-current-log-name)
                     "elisp.commands.diff-analysis scope={scope}" :scope change-spec)
    (zettel-workspace--send-to-agent msg :command-diff-analysis)))

;; The scope tables and the two helpers below are read by
;; `zettel-workspace--define-diff-commands' AT MACROEXPANSION TIME, so
;; byte-compiling this file requires them at compile time as well as at
;; load time.
(eval-and-compile
  (defconst zettel-workspace--diff-scopes
    '((worktree    . "unstaged changes (git diff)")
      (staged      . "staged changes (git diff --cached)")
      (uncommitted . "uncommitted changes (git diff HEAD)")
      (head        . "last commit (git show HEAD)")
      (branch      . :use-branch-diff-spec))
    "Alist mapping scope names to their change-spec strings.
  The special value `:use-branch-diff-spec' means use
  `zettel-workspace-branch-diff-spec'.")

  (defconst zettel-workspace--diff-scope-labels
    '((worktree    . "unstaged changes")
      (staged      . "staged changes")
      (uncommitted . "all uncommitted changes")
      (head        . "the last commit")
      (branch      . "all changes in the current branch"))
    "Alist mapping scope symbols to human-readable docstring labels.")

  (defconst zettel-workspace--update-pr-diff-scopes
    '((worktree    . "UNSTAGED changes (git diff). Do not consider staged changes or committed changes.")
      (staged      . "STAGED changes (git diff --cached). Do not consider unstaged changes or committed changes.")
      (uncommitted . "All UNCOMMITTED changes (git diff HEAD). Consider BOTH staged and unstaged changes. Do not consider committed changes.")
      (head        . "last commit (git show HEAD)."))
    "Scope overrides for the update-pr-diff family.
  More explicit than the standard scopes.  The `branch' scope is omitted
  and falls through to the default.")

  (defun zettel-workspace--resolve-change-spec (scope default-spec scope-overrides)
    "Resolve the change-spec form for SCOPE.
  DEFAULT-SPEC is the value from `zettel-workspace--diff-scopes'.
  SCOPE-OVERRIDES, when non-nil, names an alist taking precedence.
  Returns a string literal or the symbol `zettel-workspace-branch-diff-spec'."
    ;; Runs at macroexpansion time, where a standalone byte-compile has not
    ;; loaded core.el -- hence the `fboundp' gates on the logger.
    (let ((override (and scope-overrides (cdr (assq scope (eval scope-overrides))))))
      (cond
       (override
        (when (fboundp 'zettel-workspace--emit-log-record)
          (zettel-workspace--log '(:zettel-workspace-central "project setup and command generation precede workspace ownership") "elisp.commands.change-spec branch=override scope={scope}" :scope scope))
        override)
       ((eq default-spec :use-branch-diff-spec)
        (when (fboundp 'zettel-workspace--emit-log-record)
          (zettel-workspace--log '(:zettel-workspace-central "project setup and command generation precede workspace ownership") "elisp.commands.change-spec branch=branch-spec scope={scope}" :scope scope))
        'zettel-workspace-branch-diff-spec)
       (t
        (when (fboundp 'zettel-workspace--emit-log-record)
          (zettel-workspace--log '(:zettel-workspace-central "project setup and command generation precede workspace ownership") "elisp.commands.change-spec branch=default scope={scope}" :scope scope))
        default-spec))))

  (defun zettel-workspace--diff-command-form (scope-entry family doc-verb prompt-var scope-overrides)
    "Build one `defun' form for a diff-analysis command."
    (let* ((scope (car scope-entry))
           (doc-scope (cdr (assq scope zettel-workspace--diff-scope-labels)))
           (fn-name (intern (format "zettel-workspace-%s-%s" family scope)))
           (change-spec-form (zettel-workspace--resolve-change-spec
                              scope (cdr scope-entry) scope-overrides)))
      `(defun ,fn-name ()
         ,(format "%s %s." doc-verb doc-scope)
         (interactive)
         (zettel-workspace--send-diff-analysis ,change-spec-form ,prompt-var)))))

(defmacro zettel-workspace--define-diff-commands (family doc-verb prompt-var &optional scope-overrides)
  "Define one diff-analysis command per scope for FAMILY.

Each generated command is named `zettel-workspace-FAMILY-SCOPE' for SCOPE in
worktree, staged, uncommitted, head and branch.  DOC-VERB is used in
docstrings.  PROMPT-VAR names the prompt variable to pass.
SCOPE-OVERRIDES, when non-nil, names an alist replacing the default
change-spec for specific scopes."
  (declare (indent 2))
  `(progn
     ,@(cl-loop for scope-entry in zettel-workspace--diff-scopes
                collect (zettel-workspace--diff-command-form
                         scope-entry family doc-verb prompt-var scope-overrides))))

(zettel-workspace--define-diff-commands explain-diff "Explain"
  zettel-workspace-explain-diff-prompt)

(zettel-workspace--define-diff-commands update-pr-diff "Update the PR description for"
  zettel-workspace-update-pr-diff-prompt
  zettel-workspace--update-pr-diff-scopes)

(zettel-workspace--define-diff-commands run-tests "Run tests for"
  zettel-workspace-run-tests-prompt)

(zettel-workspace--define-diff-commands run-lint "Run lint for"
  zettel-workspace-run-lint-prompt)

(zettel-workspace--define-diff-commands run-all "Run lint and tests for"
  zettel-workspace-run-all-prompt)

(zettel-workspace--define-diff-commands test-quality "Analyze test quality for"
  zettel-workspace-test-quality-prompt)

(zettel-workspace--define-diff-commands test-coverage "Analyze test coverage for"
  zettel-workspace-test-coverage-prompt)

;;;; ---- Explain -----------------------------------------------------------

(defun zettel-workspace-explain ()
  "Ask the agent to explain the current context.
In a magit hunk: the hunk's file path and line range.  With an active
region: the file path and line range.  Otherwise: file path and line."
  (interactive)
  (let* ((ref (zettel-workspace--context-reference))
         (msg (format zettel-workspace-explain-prompt-template ref)))
    (zettel-workspace--log (zettel-workspace--ws-current-log-name) "elisp.commands.explain ref={ref}" :ref ref)
    (zettel-workspace--send-to-agent msg :command-explain-context)))

(defun zettel-workspace-explain-prompt ()
  "Prompt for a message about the current context, pre-filled with its reference."
  (interactive)
  (let* ((ref (zettel-workspace--context-reference))
         (msg (read-string "Send to the agent: " ref)))
    (if (and msg (not (string-empty-p msg)))
        (progn
          (zettel-workspace--log (zettel-workspace--ws-current-log-name)
                           "elisp.commands.explain-prompt len={len}" :len (length msg))
          (zettel-workspace--send-to-agent msg :command-explain-prompt))
      (zettel-workspace--log (zettel-workspace--ws-current-log-name)
                       "elisp.commands.explain-prompt-empty -- nothing sent"))))

;;;; ---- PR and rebase -----------------------------------------------------

(defun zettel-workspace-update-pr ()
  "Ask the agent to update the PR description for the current branch."
  (interactive)
  (zettel-workspace--log (zettel-workspace--ws-current-log-name) "elisp.commands.update-pr")
  (zettel-workspace--send-to-agent zettel-workspace-update-pr-prompt :command-update-pr))

(defun zettel-workspace--rebase-onto-origin-master-callback (ws ok output)
  "Process the `git fetch origin' result and ask the agent to rebase.
On failure the agent dispatch is SKIPPED and the git error is surfaced:
rebasing against a stale `origin/master' would silently do the wrong
thing, which is worse than not rebasing."
  (zettel-workspace--log ws "elisp.commands.rebase-fetch ok={ok} output={output}" :ok ok :output output)
  (if ok
      (progn
        (zettel-workspace--info ws "elisp.commands.rebase-fetch-complete ws={ws}" :ws ws)
        (zettel-workspace--send-to-agent zettel-workspace-rebase-onto-origin-master-prompt
                                   :command-rebase))
    (zettel-workspace--warn ws "elisp.commands.rebase-fetch-failed ws={ws} output={output}" :ws ws :output output)))

(defun zettel-workspace-rebase-onto-origin-master ()
  "Fetch origin, then ask the agent to rebase onto origin/master."
  (interactive)
  (let* ((ws (zettel-workspace--ws-current-name))
         (project-dir (zettel-workspace--ws-dir ws)))
    (zettel-workspace--info ws "elisp.commands.rebase-fetch-start ws={ws} dir={dir}" :ws ws :dir project-dir)
    (zettel-workspace--async-git
     "rebase-fetch" project-dir '("fetch" "origin")
     (lambda (ok output)
       (zettel-workspace--rebase-onto-origin-master-callback ws ok output)))))

;;;; ---- Release push --------------------------------------------------------
;;
;; Every push of master is a release: `bin/push-release.sh' tags master's tip
;; release-<version> and pushes both in one atomic push, which is the only
;; push the repository's pre-push hook accepts.  It pushes the repository
;; this module is loaded from, whichever workspace is shown.

(defconst zettel-workspace--push-release-log-scope
  '(:zettel-workspace-central "a release push is of the module's repository, not a workspace")
  "The log scope of a release push.")

(defun zettel-workspace--push-release-callback (ok output)
  "Report the release push's outcome: OK non-nil on success, OUTPUT its text.
The last line of OUTPUT is the script's own verdict, so it is what the
echo area shows either way.  A script killed before it printed has none."
  (let ((verdict (or (car (last (split-string output "\n" t)))
                     "the script printed nothing")))
    (if ok
        (progn
          (zettel-workspace--info zettel-workspace--push-release-log-scope
                            "elisp.commands.push-release-complete output={output}" :output (prin1-to-string output))
          (message "zettel: %s" verdict))
      (zettel-workspace--error zettel-workspace--push-release-log-scope
                         "elisp.commands.push-release-failed output={output}" :output (prin1-to-string output))
      (message "zettel: release push failed: %s" verdict))))

(defun zettel-workspace-push-release ()
  "Push master to origin as a release, with `bin/push-release.sh'."
  (interactive)
  (let* ((dir (file-name-directory zettel-workspace--config-file))
         (script (expand-file-name "bin/push-release.sh" dir)))
    (zettel-workspace--info zettel-workspace--push-release-log-scope
                      "elisp.commands.push-release-start script={script}" :script script)
    (message "zettel: pushing master to origin as a release...")
    (zettel-workspace--async-command "push-release" dir (list script)
                               #'zettel-workspace--push-release-callback)))

(defun zettel-workspace--exclusion-symbol-to-flag (sym &optional ws)
  "Convert exclusion SYM to the corresponding flag.
E.g. \\='no-self-certified becomes \"--self-certified\"."
  (let ((name (symbol-name sym)))
    (unless (string-prefix-p "no-" name)
      (zettel-workspace--log ws "elisp.commands.exclusion-invalid sym={sym}" :sym (prin1-to-string sym))
      (error "zettel: exclusion symbol must start with `no-': %S" sym))
    (let ((flag (concat "--" (substring name 3))))
      (zettel-workspace--log ws "elisp.commands.exclusion sym={sym} flag={flag}" :sym (prin1-to-string sym) :flag flag)
      flag)))

(defun zettel-workspace--build-create-or-update-pr-prompt (excluded &optional ws)
  "Build the /create-or-update-pr prompt, omitting flags for EXCLUDED.
EXCLUDED is a list of `no-FLAG' symbols.  Each must name a flag actually
in `zettel-workspace-create-or-update-pr-base-flags', or this errors: an
exclusion that matches nothing is a typo that would otherwise silently
send the flag it meant to drop."
  (let ((excluded-flags
         (mapcar (lambda (sym)
                   (let ((flag (zettel-workspace--exclusion-symbol-to-flag sym ws)))
                     (unless (member flag zettel-workspace-create-or-update-pr-base-flags)
                       (zettel-workspace--log ws "elisp.commands.exclusion-unknown sym={sym} flag={flag}"
                                        :sym (prin1-to-string sym) :flag flag)
                       (error "zettel: %S excludes %s, not in base flags" sym flag))
                     flag))
                 excluded)))
    (let ((prompt (string-join
                   (cons "/create-or-update-pr"
                         (cl-remove-if (lambda (f) (member f excluded-flags))
                                       zettel-workspace-create-or-update-pr-base-flags))
                   " ")))
      (zettel-workspace--log ws "elisp.commands.pr-prompt excluded={excluded} prompt={prompt}" :excluded (prin1-to-string excluded) :prompt prompt)
      prompt)))

(defun zettel-workspace-create-or-update-pr (&optional excluded)
  "Send /create-or-update-pr, with any EXCLUDED flags dropped.
The composer's current text, when non-empty, is prepended as a prefix;
the composer is then left to the send pipeline, which clears it only once
the daemon accepts the submission."
  (interactive)
  (let* ((ws (zettel-workspace--ws-current-name))
         (base (zettel-workspace--build-create-or-update-pr-prompt excluded ws))
         (raw-prefix (zettel-workspace--read-input-buffer ws))
         (prefix (and raw-prefix (string-trim-right raw-prefix)))
         (has-prefix (and prefix (not (string-empty-p prefix))))
         (prompt (if has-prefix (concat prefix " " base) base)))
    (zettel-workspace--log ws "elisp.commands.create-or-update-pr prefix-len={prefix_len}"
                     :prefix_len (length (or prefix "")))
    (zettel-workspace--send-to-agent prompt :command-create-or-update-pr)))

(defun zettel-workspace-create-or-update-pr-no-self-certified ()
  "Send /create-or-update-pr without --self-certified."
  (interactive)
  (zettel-workspace-create-or-update-pr '(no-self-certified)))

(defun zettel-workspace-create-or-update-pr-paste (&optional excluded)
  "Insert the /create-or-update-pr prompt at point instead of sending it.
Wrapped in backticks for inline-code rendering.  No workspace state is
touched and the agent is not contacted."
  (interactive)
  (let* ((ws (zettel-workspace--ws-current-name))
         (prompt (zettel-workspace--build-create-or-update-pr-prompt excluded ws)))
    (zettel-workspace--log ws "elisp.commands.pr-paste prompt={prompt}" :prompt prompt)
    (insert "`" prompt "`")))

(defun zettel-workspace-create-or-update-pr-no-self-certified-paste ()
  "Insert the /create-or-update-pr prompt (no --self-certified) at point."
  (interactive)
  (zettel-workspace-create-or-update-pr-paste '(no-self-certified)))

;;;; ---- Copying -----------------------------------------------------------

(defun zettel-workspace-copy-reference ()
  "Copy the current file and line reference to the clipboard."
  (interactive)
  (let ((ref (zettel-workspace--format-file-ref)))
    (kill-new ref)
    (zettel-workspace--log (zettel-workspace--ws-current-log-name)
                     "elisp.commands.copy-reference ref={ref}" :ref ref)
    (message "Copied: %s" ref)))

(defun zettel-workspace-copy-workspace-name ()
  "Copy the current workspace's name to the kill ring and system clipboard."
  (interactive)
  (let ((ws (zettel-workspace--ws-current-name)))
    (unless ws
      (user-error "No current workspace to copy the name of"))
    (kill-new ws)
    (zettel-workspace--log ws "elisp.commands.copy-workspace-name ws={ws}" :ws ws)
    (message "Copied workspace name: %s" ws)))

;;;; ---- The most-recent-file cache ---------------------------------------

(defvar recentf-list)
(defvar zettel-workspace-ws-state-icon-default)
(defvar zettel-workspace-status-dot-glyph)
(defvar zettel-workspace-status-color-table)
(defvar zettel-workspace-status-vendor-wait-arms)

(defun zettel-workspace--record-last-file-visit ()
  "Cache the visited file as `:last-file' on the current workspace.
Called from `find-file-hook'; a no-op when the buffer has no file, when
there is no registered current workspace, or when the file is outside the
workspace's directory.  Keeps the cache fresh at zero per-switch cost so
`zettel-workspace--most-recent-project-file' can answer from a plist lookup
instead of a linear scan."
  (when-let* ((file buffer-file-name)
              (ws (zettel-workspace--ws-current-name))
              ((zettel-workspace--ws-known-p ws))
              (project-dir (ignore-errors (zettel-workspace--ws-dir ws)))
              ((file-in-directory-p file project-dir)))
    (zettel-workspace--ws-put ws :last-file file)))

(add-hook 'find-file-hook #'zettel-workspace--record-last-file-visit)

(defun zettel-workspace--most-recent-project-file (project-root)
  "Return the most-recently-accessed file under PROJECT-ROOT, or nil.
Uses `file-in-directory-p' rather than `string-prefix-p': the latter
would mis-match `/p/foo' against a file under `/p/foo-bar/' because the
prefix is not terminated at a separator.

Prefers the `:last-file' plist cache, falling back to scanning
`recentf-list'.  Callers must still verify the path exists -- both
sources lag filesystem deletions."
  (when project-root
    (or
     (when-let* ((ws (zettel-workspace--ws-name-for-dir project-root))
                 (cached (zettel-workspace--ws-get ws :last-file))
                 ((file-exists-p cached)))
       cached)
     (seq-find (lambda (file)
                 (and (file-exists-p file)
                      (file-in-directory-p file project-root)))
               (bound-and-true-p recentf-list)))))

;;;; ---- Onboarding a directory -------------------------------------------

(defun zettel-workspace-add-project-workspace (&optional dir)
  "Onboard DIR as a workspace (`SPC TAB p').
REGISTER is one of Emacs's only two workspace verbs: it hands the daemon
a directory and the daemon MINTS the identity, normalizing whatever
spelling of the path Emacs happened to have.  Idempotent by dir, so
onboarding a directory twice reconciles to the same ref.

This is the one RegisterWorkspace site besides the link-up re-register:
everything else about the workspace -- its parentage, branch, repo,
naming and status -- the daemon derives and pushes.

REGISTERING A WORKSPACE COMES UP ON ITS PANEL EXACTLY LIKE CREATING ONE.
The switch waits for the answer, because the answer is when the workspace
EXISTS: switching on the way out of this function switched to a directory
the daemon had not accepted yet, so `zettel-workspace-switch-to-project\' found
no workspace at it, armed no landing panels, and Doom\'s empty-project
fallback put MAGIT STATUS in the main area instead of the new
workspace\'s own panel.  The minted ref is handed to
`zettel-workspace-verbs-select-minted\' -- the same landing
`CreateWorkspaceSuccess\' takes -- so the two verbs stand on a workspace
they just made through ONE mechanism.  A register the daemon REFUSED
moves the user nowhere: there is no workspace to come up on."
  (interactive (list (read-directory-name "Add project directory: " nil nil t)))
  (let ((canonical (file-name-as-directory (expand-file-name dir)))
        ;; The gesture's moment: a switch in Emacs after it withdraws the landing.
        (dispatched-at (zettel-workspace-host-editor-switch-count)))
    (unless (file-directory-p canonical)
      (user-error "zettel: %s is not a directory" canonical))
    (zettel-workspace--info '(:zettel-workspace-central "project setup and command generation precede workspace ownership") "elisp.commands.add-project dir={dir}" :dir canonical)
    (zettel-workspace--ws-register-project canonical)
    ;; THE GESTURE LEAVES A MARK IMMEDIATELY, like every other way of putting
    ;; a workspace on the roster: the register round-trips to the daemon, and
    ;; a directory that takes a moment to accept used to look like a keypress
    ;; that went nowhere.
    (zettel-workspace-workspace-progress-report :register :requested canonical)
    (zettel-workspace-host-register
     (zettel-workspace-link-primary) canonical
     (lambda (ref)
       (if ref
           (progn
             (zettel-workspace--info '(:zettel-workspace-central "project setup and command generation precede workspace ownership") "elisp.commands.add-project-registered dir={dir} id={id}"
                               :dir canonical :id (plist-get ref :id))
             ;; A REGISTERED DIRECTORY COMES UP ON ITS PANELS like every
             ;; other way of opening a workspace (owner ruling,
             ;; 2026-09-13, item 6); the roster row is where that happens,
             ;; so the reason is left for it here.
             (zettel-workspace--panels-note-arrival-reason
              (plist-get ref :id) "registered")
             (zettel-workspace-workspace-progress-report :register :completed canonical)
             (zettel-workspace-verbs-select-minted ref dispatched-at))
         ;; A REGISTER THAT DID NOT LAND IS SAID OUT LOUD.  It only ever
         ;; reached the log before, so a refused or unanswered register was
         ;; indistinguishable from one that worked and simply did not move
         ;; the user -- the exact ambiguity this whole ladder is against.
         (zettel-workspace--warn '(:zettel-workspace-central "project setup and command generation precede workspace ownership") "elisp.commands.add-project-not-registered dir={dir}"
                           :dir canonical)
         (zettel-workspace-workspace-progress-report
          :register :failed (format "the daemon did not register %s" canonical))))
     nil
     ;; A REFUSAL IS THE DAEMON'S ANSWER, and it is said in its own words: a
     ;; temporary folder, or a directory that is not a git worktree, names
     ;; the directory and why (owner ruling, 2026-10-06).
     (lambda (refusal)
       (zettel-workspace-workspace-progress-report
        :register :failed (zettel-workspace-verbs-register-refusal-sentence canonical refusal))))))

;;;; ---- Workspace navigation ---------------------------------------------

(defun zettel-workspace--switch-project-arm-panels (project)
  "Arm the workspace at PROJECT so this switch lands on ITS OWN panel.

A WORKSPACE YOU ARE ABOUT TO STAND ON MUST SHOW ITSELF.  The gui
frontend pre-creates a workspace's page without displaying it
\(`zettel-workspace--gui-boot'), so the view arrives only when the
`:pending-show-panels' drain shows it on arrival
\(`zettel-workspace--drain-pending-show-panels').  Nothing armed that flag on
this path, so `SPC TAB n' -- which stands on the workspace it just made
by switching projectile to the minted worktree -- landed the user on an
EMPTY frame: no webview, no composer, only the tab bar to say the
workspace existed at all.

The flag is armed BEFORE the switch, so the panel arrives through
the persp activation hook's own drain rather than through a second show
mechanism.

NOTHING IS ARMED WHEN THE TARGET IS ALREADY CURRENT: no perspective
activates, so no drain is coming, and a flag left standing would re-show
panels the user had dismissed the NEXT time they came back.  A directory
that is not a workspace arms nothing either -- there is no panel to show."
  (let ((ws (zettel-workspace--ws-name-for-dir project))
        (current (ignore-errors (zettel-workspace--ws-current-name))))
    (cond
     ((null ws)
      (zettel-workspace--log (zettel-workspace--ws-current-log-name)
                       "switch-project-arm-panels: path={path} branch=not-a-workspace" :path project))
     ((equal ws current)
      (zettel-workspace--log ws "switch-project-arm-panels: ws={ws} branch=already-current" :ws ws))
     (t
      (zettel-workspace--arm-landing-panels ws)))))

(defconst zettel-workspace--switch-state-labels
  '((:open . "")
    (:finished . "finished")
    (:not-here . "not open here"))
  "The state column's word for each state a switcher candidate can be in.

A FINISHED WORKSPACE IS STILL A WORKSPACE YOU CAN SWITCH TO, so it is
offered -- but picking it costs a daemon round trip, its worktree
checked out again and a session revival, which picking an open one does
not.  The user is owed that difference before they press RET, and text
is the whole of how it is said: no face, no styling, nothing the column
could disagree with when the
row's real state changes underneath it.  A backlogged or merged row says
so in its place instead (`zettel-workspace--switch-state-label'), and the word
\"merged\" takes the merge purple every other surface paints a merge in.")

(defconst zettel-workspace--switch-recent-limit 25
  "How many workspaces of each RECENT kind `SPC p p' offers.
The most recently MERGED and the ones the USER most recently finished,
this many of each (owner request, 2026-10-14): enough to reach
yesterday's work, few enough that the list stays a list of what is
current.  `SPC p P' offers every known workspace regardless.")

(defconst zettel-workspace--switch-finished-window-ms (* 3 24 60 60 1000)
  "How long `SPC p p' offers a workspace after it finished, in ms.
Three days whoever finished it (owner request, 2026-11-17), so a workspace an
agent or the daemon finished is reachable while it is still recent work.
A workspace a merge finished is offered for
`zettel-workspace--switch-merged-window-ms' instead.")

(defconst zettel-workspace--switch-merged-window-ms (* 24 60 60 1000)
  "How long `SPC p p' offers a workspace after a merge finished it, in ms.
One day (owner request, 2026-11-17).")

(defconst zettel-workspace--switch-backlogged-glyph "◌"
  "The mark a BACKLOGGED workspace draws in the switcher in place of its dot.
A dotted ring: the workspace is there but kept out of sight.  It is inked
with the row's status color, so the switcher still says what the sidebar
says about the workspace's status.")

(defconst zettel-workspace--switch-repository-glyph "◆"
  "The mark a REPOSITORY'S LEAD draws in the switcher in place of its dot.
The lead is offered as its repository (owner ruling B3): under its
space's name, this mark beside it.  Drawn the way the backlogged mark is
\(`zettel-workspace--switch-backlogged-glyph'), inked with the row's status
color, so the switcher still says the workspace's status.")

(defun zettel-workspace--switch-space-kind (entry)
  "Return the kind arm of the space ENTRY's workspace leads, or nil.
`:repository', `:subsection', `:one-shots' or `:merge-queue', read off the
open row's space decoration (`frontend.v1.RosterOpenRow.space'); nil for a
workspace that leads no space."
  (plist-get (plist-get (plist-get entry :space) :kind) :arm))

(defun zettel-workspace--switch-entry-name (row space ref id)
  "Return the name the switcher offers ROW under.
A row that leads a SPACE is offered under the space's name, never its own
(owner ruling B3: a lead is its space to the user); every other row under
its own name, else REF's directory, else ID."
  (or (and space (zettel-workspace-roster-space-name (list :space space)))
      (zettel-workspace-roster-row-name row)
      (plist-get ref :dir)
      id))

(defun zettel-workspace--switch-merged-pages (all)
  "Return how many merged pages the switcher reads: nil (every page) when ALL.
`SPC p p' offers the `zettel-workspace--switch-recent-limit' most recently
merged, so it reads just the pages that hold them; `SPC p P' offers every
known workspace, so it reads every page until the last."
  (unless all
    (ceiling zettel-workspace--switch-recent-limit zettel-workspace-roster-merged-page-size)))

(defun zettel-workspace--switch-candidates (&optional all)
  "Return every KNOWN workspace the `SPC p p' switcher can land on.
THE SWITCHER IS NOT LIMITED TO VISIBLE WORKSPACES: it is the way to
select one that is not visible (one a fold hides, a backlogged one) or
not even open (a finished or merged one).  Selecting it gives it its
allocations while it is selected (webapp/src/sidebar/AGENTS.md).
With ALL non-nil, every merged workspace is among them; otherwise only
the merged pages `SPC p p' can offer from
(`zettel-workspace--switch-merged-pages').

THE DAEMON'S ROSTER IS THE SOURCE OF WHAT EXISTS, so it is the source
here (owner ruling, 2026-09-20).  The switcher used to complete over
`zettel-workspace--live-ws-names' -- an entry in Emacs's own registry with no
`:killed-at' tombstone -- which is the set of workspaces that happen to
have a PERSPECTIVE IN THIS EMACS right now.  Three kinds of workspace
are real and were unreachable through it: one that was finished,
one the daemon knows that this Emacs has not reconciled yet (a
just-registered repo whose landing is still pending), and one with no
local perspective yet for any other reason.

A MERGED WORKSPACE IS IN NO ROSTER STREAM: its entries come from the
merged pages (`zettel-workspace-roster-merged-entries-sync'), most recently
merged first, after the streams=' walk.  A page that cannot be read is
signalled, never offered as an empty list of merges.

Each entry is a plist:

  :name   what the roster calls the row, or the workspace name
  :dir    the workspace directory, used only to break a name collision
  :ref    the daemon-minted `WorkspaceRef', the only openable identity
  :ws     the local workspace name when one is standing, else nil
  :state  `:open' (a tab is here), `:finished' (the roster says finished) or
          `:not-here' (the daemon knows it, this Emacs has no tab)
  :row    the roster row, nil for a live local workspace with none yet
  :section  the roster section the row sits in (`:repository',
          `:backlog', `:finished' (`zettel-workspace-roster-walk') or `:merged'
          (a merged page), nil without a row
  :space  the space the row's workspace leads, nil for every other row:
          a lead is offered under its space's name
          (`zettel-workspace--switch-entry-name')

A LIVE LOCAL WORKSPACE THE ROSTER DOES NOT CARRY IS STILL OFFERED: the
roster push and the registry are reconciled asynchronously, and the
switcher must never drop a workspace the user is standing in because a
push is in flight.  Pseudo perspectives stay out -- `main' and `none'
are persp-mode's, not workspaces -- and `zettel-workspace--live-ws-names'
excludes them at its source."
  (let ((entries nil)
        (claimed nil))
    (dolist (walked (append (zettel-workspace-roster-walk
                             (zettel-workspace-verbs--roster-or-view nil))
                            (zettel-workspace-roster-merged-entries-sync
                             (zettel-workspace-verbs--conn)
                             (zettel-workspace--switch-merged-pages all))))
      (let* ((row (plist-get walked :row))
             (ref (zettel-workspace-roster-row-ref row))
             (id (plist-get ref :id)))
        (when id
          (let ((ws (zettel-workspace--ws-by-ref-id id)))
            (when ws (push ws claimed))
            (push (list :name (zettel-workspace--switch-entry-name
                               row (plist-get walked :space) ref id)
                        :dir (plist-get ref :dir)
                        :ref ref
                        :ws ws
                        :state (cond (ws :open)
                                     ((zettel-workspace-roster-row-finished-p row) :finished)
                                     (t :not-here))
                        :row row
                        :section (plist-get walked :section)
                        :space (plist-get walked :space))
                  entries)))))
    (dolist (ws (zettel-workspace--live-ws-names))
      ;; A learn chat thread's workspace (`chat/ID') is live here but is no
      ;; project: the thread commands reach it, never this switcher.
      (unless (or (member ws claimed) (zettel-workspace-roster-thread-p ws))
        (push (list :name ws
                    :dir (zettel-workspace--ws-get ws :project-dir)
                    :ref (zettel-workspace--ws-get ws :ref)
                    :ws ws
                    :state :open
                    :row nil
                    :section nil)
              entries)))
    (nreverse entries)))

(defun zettel-workspace--switch-display-alist (entries)
  "Return ENTRIES as an alist of (DISPLAY . ENTRY), in order.

A DISPLAY STRING MUST BE UNIQUE, because `completing-read' answers with
one and nothing else: NAMES COLLIDE ACROSS REPOS, and two rows sharing a
name would make the second unreachable -- `assoc' would hand back the
first every time.  A colliding name is qualified by its directory, which
is the one thing that cannot collide; a name that is already unique is
left alone rather than qualified for the sake of uniformity.  Everything
else a line shows rides beside the string, in its affixes
(`zettel-workspace--switch-affixation'), so it never makes two names differ.

THE REPOSITORY AND THE SUMMARY ARE SEARCHABLE: a workspace's repository
and summary ride in its string, invisible
(`zettel-workspace--switch-candidate'),
so the input narrows by name, repository and summary alike while each is
drawn in its own column."
  (let ((counts (make-hash-table :test 'equal)))
    (dolist (entry entries)
      (let ((name (plist-get entry :name)))
        (puthash name (1+ (gethash name counts 0)) counts)))
    (mapcar
     (lambda (entry)
       (let* ((name (plist-get entry :name))
              (dir (plist-get entry :dir))
              (base (if (and (> (gethash name counts 0) 1) dir)
                        (format "%s [%s]" name dir)
                      name)))
         (cons (zettel-workspace--switch-candidate base entry) entry)))
     entries)))

(defun zettel-workspace--switch-candidate (base entry)
  "Return ENTRY's candidate string, displayed as BASE.
ENTRY's repository (`zettel-workspace-roster-row-repository-name') and summary
\(`zettel-workspace-roster-row-summary') follow BASE as INVISIBLE text, in that
order, so completion matches against them while the line draws each in
its own column (`zettel-workspace--switch-repository',
`zettel-workspace--switch-summary').  A workspace stating neither is BASE
alone.  Neither ever makes two strings differ that BASE did not: BASE
is already unique."
  (let* ((row (plist-get entry :row))
         (hidden (mapconcat (lambda (text) (concat " " text))
                            (delq nil (list (zettel-workspace-roster-row-repository-name row)
                                            (zettel-workspace-roster-row-summary row)))
                            "")))
    (concat base (propertize hidden 'invisible t))))

(defun zettel-workspace--switch-visible-name (candidate)
  "Return the part of CANDIDATE a line draws as the name.
Everything up to the invisible repository and summary
`zettel-workspace--switch-candidate' appends, or the whole of CANDIDATE when
it carries neither."
  (substring candidate 0 (or (text-property-any 0 (length candidate) 'invisible t candidate)
                             (length candidate))))


(defun zettel-workspace--switch-entry-invariant-failed (operation entry missing)
  "Fail hard: switcher ENTRY lacks MISSING, which OPERATION ranks by.
Records the violation through the canonical error log at the central
sink, naming OPERATION, the entry and what it lacks, then signals.
The one way a switcher ranking reports an entry that breaks its
invariant."
  (zettel-workspace--error '(:zettel-workspace-central "the workspace switcher reads the whole roster")
                     "elisp.commands.{operation}: name={name} has no {missing}"
                     :operation operation :name (plist-get entry :name) :missing missing)
  (error "zettel: switcher entry %s has no %s" (plist-get entry :name) missing))

(defun zettel-workspace--switch-most-recent (entries instant)
  "Return the `zettel-workspace--switch-recent-limit' ENTRIES latest by INSTANT.
INSTANT answers an entry's epoch-ms instant; newest first.  Every entry
handed here states one -- a merged row states when it landed, and a
user-finished row when it finished, by construction of the lists -- so
an entry without one is a violated invariant and fails hard."
  (dolist (entry entries)
    (unless (funcall instant entry)
      (zettel-workspace--switch-entry-invariant-failed
       "switch-most-recent" entry "instant to rank by")))
    (seq-take (sort (copy-sequence entries)
                    (lambda (a b) (> (funcall instant a) (funcall instant b))))
              zettel-workspace--switch-recent-limit))

(defun zettel-workspace--switch-selected-ms (entry)
  "Return ENTRY's selection recency, epoch ms, for the switcher to rank by.
The daemon's `RosterRowLastSelected': when the workspace was last made the
current one, by ANY means (`SPC p p', `M-<number>', a sidebar click).  A
live local workspace no roster push carries yet is being registered right
now, so nothing has been selected more recently: it ranks as
`most-positive-fixnum'.  A workspace never selected states no instant
\(the field is optional on the wire) and ranks as 0, below every selected
one."
  (let ((row (plist-get entry :row)))
    (if (null row)
        most-positive-fixnum
      (or (zettel-workspace-roster-row-instant-ms row :last-selected) 0))))

(defun zettel-workspace--switch-by-recency (entries)
  "Return ENTRIES most recently selected first
(`zettel-workspace--switch-selected-ms').
THE SWITCHER'S ONE ORDER (owner request, 2026-11-11): the workspace
selected most recently, by any means, is at the top, whichever section it
sits in.  Ties, such as workspaces never selected, keep ENTRIES' own
order: `sort' is stable."
  (sort (copy-sequence entries)
        (lambda (a b) (> (zettel-workspace--switch-selected-ms a)
                         (zettel-workspace--switch-selected-ms b)))))

(defun zettel-workspace--switch-finished-recently-p (row now-ms)
  "Return non-nil when ROW finished recently enough for `SPC p p' at NOW-MS.
A merged row, or one a merge finished, within
`zettel-workspace--switch-merged-window-ms' of its merge or finish; any other
finished row within
`zettel-workspace--switch-finished-window-ms' of its finish.  A finish that
predates the daemon's record states no instant, and is never recent."
  (let ((merged-at (zettel-workspace-roster-row-merged-at row)))
    (if merged-at
        (< (- now-ms merged-at) zettel-workspace--switch-merged-window-ms)
      (let ((finished-at (zettel-workspace-roster-row-finished-at row)))
        (and finished-at
             (< (- now-ms finished-at)
                (if (eq (zettel-workspace-roster-row-finished-by row) :merge)
                    zettel-workspace--switch-merged-window-ms
                  zettel-workspace--switch-finished-window-ms)))))))

(defun zettel-workspace--switch-curated (entries now-ms)
  "Return the ENTRIES `SPC p p' offers, read at NOW-MS.

THE WORKSPACES THAT ARE CURRENT, AND THE RECENT ONES (owner request,
2026-10-14): every open workspace, every backlogged one, every one finished
recently (`zettel-workspace--switch-finished-recently-p': three days after any
finish, one after a merge, owner request 2026-11-17), and beyond those the
`zettel-workspace--switch-recent-limit' most recently MERGED, and as many of the
ones the USER most recently finished -- by their own gesture, which the
daemon's finish record says (`RosterRowFinish').  An older workspace the
daemon, an agent or a merge finished is left to `SPC p P', and so is one
whose finish predates that record: nothing says when it finished.

A live local workspace with no roster row yet is open by construction --
a tab is standing for it here -- and is never dropped.

The order they are offered in is `zettel-workspace--switch-by-recency''s,
applied
by the caller."
  (let (open backlogged recent merged finished)
    (dolist (entry entries)
      (let ((row (plist-get entry :row)))
        (pcase (plist-get entry :section)
          (:backlog (push entry backlogged))
          (:merged (if (zettel-workspace--switch-finished-recently-p row now-ms)
                       (push entry recent)
                     (push entry merged)))
          (_ (cond
              ((or (null row) (not (zettel-workspace-roster-row-finished-p row)))
               (push entry open))
              ((zettel-workspace--switch-finished-recently-p row now-ms)
               (push entry recent))
              ((zettel-workspace-roster-row-finished-by-user-at row)
               (push entry finished)))))))
    (append (nreverse open)
            (nreverse backlogged)
            (nreverse recent)
            (zettel-workspace--switch-most-recent
             (nreverse merged)
             (lambda (entry) (zettel-workspace-roster-row-merged-at (plist-get entry :row))))
            (zettel-workspace--switch-most-recent
             (nreverse finished)
             (lambda (entry) (zettel-workspace-roster-row-finished-by-user-at (plist-get entry :row)))))))

(defun zettel-workspace--switch-repository-main (alist ws)
  "Return ALIST's display name for WS's repository's main workspace, or nil.
ALIST is `zettel-workspace--switch-display-alist''s.  THE MAIN WORKSPACE IS THE
REPOSITORY'S LEAD, the entry whose space is that repository's
\(`frontend.v1.RosterOpenRowSpaceRepository.key'), read off the space
decoration and never off a directory; the repository is the roster space
holding WS (`zettel-workspace-roster-ws-repository').  Nil when WS is no
workspace (a persp-mode placeholder), when no roster space holds it yet,
or when ALIST does not offer that repository's lead."
  (let ((repository (zettel-workspace-roster-ws-repository ws)))
    (and repository
         (car (seq-find (lambda (cell)
                          (let ((entry (cdr cell)))
                            (and (eq (zettel-workspace--switch-space-kind entry) :repository)
                                 (equal (zettel-workspace-roster-space-repository (cdr cell))
                                        repository))))
                        alist)))))

(defconst zettel-workspace--switch-ranked-logged 17
  "How many of a read's top ranked candidates `zettel-workspace--switch-rank' logs.
Doom's ivy window draws 17 lines (`ivy-height'), so the logged top is
what the reader saw.")

(defun zettel-workspace--switch-hoist-main (candidates main)
  "Return CANDIDATES with MAIN first when it is among them, else as given.
THE CURRENT REPOSITORY'S MAIN WORKSPACE TOPS THE MATCHES (owner request,
2026-10-30): typing \"main\" matches every repository's main workspace,
and the one wanted is almost always the current repository's.  Every
other candidate keeps its order."
  (if (and main (member main candidates))
      (cons (car (member main candidates)) (remove main candidates))
    candidates))

(defun zettel-workspace--switch-name-holds-substring-p (input name)
  "Return non-nil when visible NAME holds INPUT as a substring.
The default completion UI's styles all match at least a substring, so a
substring is what tells a name match there from a repository or summary
match.  Case folds as `completion-ignore-case' says."
  (let ((case-fold-search completion-ignore-case))
    (string-match-p (regexp-quote input) name)))

(defun zettel-workspace--switch-name-holds-words-p (input name)
  "Return non-nil when visible NAME matches every word of ivy's INPUT.
Ivy's default matcher (`ivy--regex-plus') reads INPUT's space-separated
words as regexps that must all match, everything after a \"!\" as words
that must not, and folds case unless INPUT holds an upper-case letter
\(`ivy-case-fold-search' `auto').  Only the words that must match decide
a name match."
  (let ((case-fold-search (let ((case-fold-search nil))
                            (not (string-match-p "[[:upper:]]" input)))))
    (seq-every-p (lambda (word) (string-match-p word name))
                 (split-string (car (split-string input "!")) " " t))))

(defun zettel-workspace--switch-rank (candidates input main name-matches-p)
  "Return CANDIDATES, narrowed by INPUT, in the switcher's ranked order.
A CANDIDATE WHOSE VISIBLE NAME MATCHES INPUT RANKS ABOVE ONE THAT
MATCHES ONLY THROUGH ITS INVISIBLE REPOSITORY OR SUMMARY TEXT
\(`zettel-workspace--switch-candidate'): typing a repository's name matches
every one of its workspaces, and the one wanted is the one named so
\(owner report, 2026-11-30: \"doom\" buried `main (doom)' among 120
matches).  NAME-MATCHES-P, called with INPUT and a visible name
\(`zettel-workspace--switch-visible-name'), matches the way the reading UI's
completion style does.  Within each group the order stays: MAIN first
\(`zettel-workspace--switch-hoist-main'), then recency.  An empty INPUT
leaves CANDIDATES as given.

The ONE ranking both sort paths share (`zettel-workspace--switch-table',
`zettel-workspace--switch-ivy-sort'), so the two UIs cannot drift.  Each
ranking logs the read's narrowed top candidates at debug."
  (if (string-empty-p input)
      candidates
    (let (named other)
      (dolist (candidate (zettel-workspace--switch-hoist-main candidates main))
        (if (funcall name-matches-p input (zettel-workspace--switch-visible-name candidate))
            (push candidate named)
          (push candidate other)))
      (let ((ranked (nconc (nreverse named) (nreverse other))))
        (zettel-workspace--log (zettel-workspace--ws-current-log-name)
                         "elisp.commands.switch-ranked input={input} matches={matches} name_matches={name_matches} main={main} top={top}"
                         :input input :matches (length ranked)
                         :name_matches (- (length ranked) (length other)) :main main
                         :top (mapconcat #'zettel-workspace--switch-visible-name
                                         (seq-take ranked zettel-workspace--switch-ranked-logged)
                                         ", "))
        ranked))))

;;;; ---- The switcher's columns ---------------------------------------------

(defun zettel-workspace--switch-mark (entry)
  "Return the mark ENTRY's line opens with: its status as the sidebar shows it.
A finished or merged workspace is the sidebar's grey dot; a backlogged one
draws `zettel-workspace--switch-backlogged-glyph' in its status color, a
repository's lead `zettel-workspace--switch-repository-glyph'; every other
row draws the sidebar's own mark for its status arm
\(`zettel-workspace-status-roster-mark').  A live local workspace no roster push
carries yet has no status to show, and draws the default glyph, grey."
  (let ((row (plist-get entry :row)))
    (cond
     ((null row)
      (propertize zettel-workspace-ws-state-icon-default 'face 'shadow))
     ((or (eq (plist-get entry :section) :merged)
          (zettel-workspace-roster-row-finished-p row))
      (propertize (zettel-workspace-status--glyph-char zettel-workspace-status-dot-glyph)
                  'face 'shadow))
     ((eq (plist-get entry :section) :backlog)
      (zettel-workspace-status-roster-mark (zettel-workspace-roster-row-status row)
                                     zettel-workspace--switch-backlogged-glyph))
     ((eq (zettel-workspace--switch-space-kind entry) :repository)
      (zettel-workspace-status-roster-mark (zettel-workspace-roster-row-status row)
                                     zettel-workspace--switch-repository-glyph))
     (t
      (zettel-workspace-status-roster-mark (zettel-workspace-roster-row-status row))))))

(defun zettel-workspace--switch-state-label (entry)
  "Return the state column's word for ENTRY.
Where the workspace sits outranks how it would open: a backlogged or merged
workspace says so, and every other says `zettel-workspace--switch-state-labels'.
\"merged\" is drawn in `zettel-workspace--color-merging-purple', the one color
every surface paints a merge in."
  (pcase (plist-get entry :section)
    (:backlog "backlogged")
    (:merged (propertize "merged" 'face
                         (list :foreground zettel-workspace--color-merging-purple)))
    (_ (alist-get (plist-get entry :state) zettel-workspace--switch-state-labels ""))))

(defun zettel-workspace--switch-turn-age (entry now-ms)
  "Return how long ago ENTRY's last turn ended, read at NOW-MS.
The daemon's durable instant (`RosterRowLastTurnEnded'), drawn in the
one age format (`zettel-workspace-format-age').  A workspace none of whose
turns has ended says so rather than showing an age."
  (let ((at (zettel-workspace-roster-row-instant-ms (plist-get entry :row) :last-turn-ended)))
    (if at (zettel-workspace-format-age at now-ms) "no turn yet")))

(defun zettel-workspace--switch-commits (entry)
  "Return the commit column for ENTRY: its branch's commits past the merge-base.
Empty when the daemon states no count; zero is a real count and says so."
  (let ((count (zettel-workspace-roster-row-commit-count (plist-get entry :row))))
    (cond ((null count) "")
          ((= count 1) "1 commit")
          (t (format "%d commits" count)))))

(defun zettel-workspace--switch-summary (entry)
  "Return the summary column for ENTRY: its summary, purple, or empty.
The workspace's generated summary, the text the topbar draws over its
name, in `zettel-workspace--color-merging-purple' -- the tool title's purple
the topbar draws it in (render-colors.json)."
  (let ((summary (zettel-workspace-roster-row-summary (plist-get entry :row))))
    (if summary
        (propertize summary 'face (list :foreground zettel-workspace--color-merging-purple))
      "")))

(defun zettel-workspace--switch-repository (entry)
  "Return the repository column for ENTRY: its repository's name, or empty.
The name its repository section is headed with
\(`zettel-workspace-roster-row-repository-name'); empty for a row stating none
and for a live local workspace no roster push carries yet."
  (or (zettel-workspace-roster-row-repository-name (plist-get entry :row)) ""))

(defun zettel-workspace--switch-affixation (alist now-ms)
  "Return the `affixation-function' for the switcher over ALIST, read at NOW-MS.
ALIST is `zettel-workspace--switch-display-alist''s.  Each line is its status
mark, the name, and five columns aligned past the longest name: its
repository (`zettel-workspace--switch-repository', padded to the widest one
offered), the state, how long ago its last turn ended, how many commits
its branch holds past its merge-base, and its summary
(`zettel-workspace--switch-summary').
The name is the candidate's visible part
(`zettel-workspace--switch-visible-name'),
after the marks the daemon puts before it
(`zettel-workspace--switch-name-prefix'),
which ride the affixation's prefix so the candidate stays the name alone;
the columns align past the widest prefix and name together.  The columns
take `completions-annotations' beneath any face a column states itself,
so the merged label and the summary keep their purple
(`zettel-workspace--switch-state-label')."
  (let* ((names (mapcar (lambda (cell)
                          (concat (zettel-workspace--switch-name-prefix (cdr cell))
                                  (zettel-workspace--switch-visible-name (car cell))))
                        alist))
         (column (zettel-workspace-annotation-column names 4))
         (repository-width (apply #'max 0 (mapcar (lambda (cell)
                                                    (string-width
                                                     (zettel-workspace--switch-repository (cdr cell))))
                                                  alist))))
    (lambda (candidates)
      (mapcar
       (lambda (candidate)
         (let ((entry (cdr (assoc candidate alist))))
           (list candidate
                 (concat (zettel-workspace--switch-mark entry) " "
                         (zettel-workspace--switch-name-prefix entry))
                 (concat (propertize " " 'display `(space :align-to ,column))
                         (let ((columns (format (format "%%-%ds %%-14s %%-12s %%-11s %%s"
                                                        repository-width)
                                                (zettel-workspace--switch-repository entry)
                                                (zettel-workspace--switch-state-label entry)
                                                (zettel-workspace--switch-turn-age entry now-ms)
                                                (zettel-workspace--switch-commits entry)
                                                (zettel-workspace--switch-summary entry))))
                           (add-face-text-property 0 (length columns)
                                                   'completions-annotations t columns)
                           columns)))))
       candidates))))

(defun zettel-workspace--switch-name-prefix (entry)
  "Return the marks drawn before ENTRY's name and the space after them.
The roster row's name prefix (`zettel-workspace-roster-row-name-prefix': the
priority icon first), drawn by `zettel-workspace-name-prefix-string' at the
name's own line height; \"\" when the name wears none.  A live local
workspace no push carries yet has no row, so it wears none."
  (let ((prefix (zettel-workspace-roster-row-name-prefix (plist-get entry :row))))
    (if prefix (concat (zettel-workspace-name-prefix-string prefix) " ") "")))

(defun zettel-workspace--switch-table (alist now-ms &optional main)
  "Return the completion table offering ALIST's names with their columns.
A function table, because that is how a table states its
`affixation-function' (`zettel-workspace--switch-affixation').  ALIST's order is
the order offered (`zettel-workspace--switch-by-recency'), so the table also
states its own sort functions: a completion UI that sorts on its own
would otherwise undo it.

The display sort ranks the matches (`zettel-workspace--switch-rank'): name
matches first, MAIN, the current repository's main workspace
\(`zettel-workspace--switch-repository-main'), first within its group.  The
sort sees only the matches, so it ranks by the input the metadata request
carries (`completion-metadata' passes the field's input), matching it as
a substring (`zettel-workspace--switch-name-holds-substring-p'); an empty input
keeps the recency order."
  (let ((names (mapcar #'car alist))
        (affixation (zettel-workspace--switch-affixation alist now-ms)))
    (lambda (string predicate action)
      (if (eq action 'metadata)
          `(metadata (affixation-function . ,affixation)
                     (display-sort-function
                      . ,(lambda (candidates)
                           (zettel-workspace--switch-rank
                            candidates string main
                            #'zettel-workspace--switch-name-holds-substring-p)))
                     (cycle-sort-function . identity))
        (complete-with-action action names string predicate)))))

(defvar ivy-last)

(defun zettel-workspace--switch-forget-highlight (input)
  "Make ivy's next index pick the first row when INPUT is not empty.
`ivy--recompute-index' keeps the previously highlighted candidate
selected whenever it still matches, ahead of the caller's index function,
so a candidate matching only through hidden text stayed highlighted
beneath the best-ranked row.  It runs right after the sorter, which calls
this, and reads the highlighted candidate from the `current' slot of
`ivy-last'; clearing the slot sends it to its default, row 0.  The slot is
rewritten from the index when the display updates.  An empty INPUT keeps
ivy's preselect, and a read with no ivy running has nothing to clear."
  (when (and (not (string-empty-p input)) (bound-and-true-p ivy-last))
    (setf (cl-struct-slot-value (intern "ivy-state") 'current ivy-last) nil)))

(defun zettel-workspace--switch-ivy-sort (main)
  "Return the `ivy-sort-matches-functions-alist' sorter ranking by MAIN.
Ivy ignores a table's `display-sort-function' and re-sorts the matches
after every change of input with this sorter, which also sees the input.
It ranks as the table does (`zettel-workspace--switch-rank'), matching names
by ivy's words (`zettel-workspace--switch-name-holds-words-p')."
  (lambda (input candidates)
    (zettel-workspace--switch-forget-highlight input)
    (zettel-workspace--switch-rank candidates input main
                             #'zettel-workspace--switch-name-holds-words-p)))

(defun zettel-workspace--switch-read (prompt table main)
  "Read a workspace name from TABLE at PROMPT, MAIN topping the matches.
Under ivy the sorter is `zettel-workspace--switch-ivy-sort' for the read
\(`zettel-workspace--completing-read-under-ivy'); every other UI reads TABLE's
own display sort (`zettel-workspace--switch-table')."
  (zettel-workspace--completing-read-under-ivy
   'ivy-sort-matches-functions-alist (zettel-workspace--switch-ivy-sort main) prompt table))

(defun zettel-workspace--switch-to-known-workspace (&optional all)
  "Pick a workspace and stand on it, opening it first if it is not here.

WHICH WORKSPACES ARE OFFERED: the current and recent ones
(`zettel-workspace--switch-curated'), or with ALL non-nil every known one --
either way most recently selected first (`zettel-workspace--switch-by-recency').
Each line shows the workspace's status mark and its columns
(`zettel-workspace--switch-affixation').

A BACKLOGGED WORKSPACE LEAVES THE BACKLOG: choosing it shows it again
(`zettel-workspace-verb-set-backlogged'), which lands on it once the daemon
accepts.

AN OPEN WORKSPACE IS A SWITCH REQUEST and nothing more: the daemon is
asked to select it (`zettel-workspace-host-request-switch') and the frame
follows the roster.

ANYTHING ELSE GOES THROUGH `OpenWorkspace', which is the ONE path that
reopens a workspace -- the same verb `zettel-workspace-open-workspace' runs,
with the same minibuffer progress reporting, so a revival that takes a
shim spawn and a vendor resume says every stage it reaches.  There is
deliberately no second open path here: a switcher that opened workspaces
its own way would be a second mechanism to disagree with the first.

THE LANDING IS BY IDENTITY, not by directory.  The tab is not here yet --
it arrives on the roster push that the open provokes -- so the landing is
registered with `zettel-workspace-verbs-select-minted' and fires when the tab
does.  `zettel-workspace-verbs--land-on-tab' is the lander because the
workspace's perspective carries the DAEMON's name, which need not be its
directory's basename; landing by directory would let Doom mint a
perspective of its own and re-point the workspace being left.

A CANDIDATE WITH NO REF CANNOT BE OPENED and says so: the ref is
daemon-minted and there is no spelling of it Emacs could construct."
  (let* ((now-ms (zettel-workspace--now-unix-ms))
         (known (zettel-workspace--switch-candidates all))
         (candidates (zettel-workspace--switch-display-alist
                      (zettel-workspace--switch-by-recency
                       (if all known (zettel-workspace--switch-curated known now-ms))))))
    (unless candidates
      (user-error "zettel: no known workspaces"))
    (let* ((current (zettel-workspace--ws-current-name))
           (main (zettel-workspace--switch-repository-main candidates current))
           (_ (zettel-workspace--log (zettel-workspace--ws-current-log-name)
                               "elisp.commands.switch-repository-main current={current} main={main}"
                               :current current :main main))
           (choice (zettel-workspace--switch-read (if all "Switch to any workspace: "
                                              "Switch to workspace: ")
                                            (zettel-workspace--switch-table
                                             candidates now-ms main)
                                            main))
           (entry (cdr (assoc choice candidates)))
           (ws (plist-get entry :ws))
           (ref (plist-get entry :ref)))
      (cond
       ((and ws (eq (plist-get entry :section) :backlog))
        (zettel-workspace--info ws "elisp.commands.switch-unhides ws={ws}" :ws ws)
        (zettel-workspace-verb-set-backlogged ws nil))
       (ws
        (zettel-workspace--info ws "elisp.commands.switch-chosen ws={ws} all={all}" :ws ws :all (and all t))
        (zettel-workspace-host-request-switch ws 'picker))
       ;; A BACKLOGGED OR FOLDED WORKSPACE THIS EDITOR DOES NOT HOLD is open, so
       ;; it is not reopened: a backlogged one is shown (as a held one is), a
       ;; folded one is selected and drawn inside its fold while it stays
       ;; the selection (owner ruling, 2026-11-21).
       ((and ref (eq (plist-get entry :section) :backlog))
        (zettel-workspace--info (zettel-workspace--ws-current-log-name)
                          "elisp.commands.switch-unhides-unheld name={name} id={id}"
                          :name (plist-get entry :name) :id (plist-get ref :id))
        (zettel-workspace-verb-show-ref ref))
       ((and ref (eq (plist-get entry :section) :repository))
        (zettel-workspace--info (zettel-workspace--ws-current-log-name)
                          "elisp.commands.switch-selects-unheld name={name} id={id}"
                          :name (plist-get entry :name) :id (plist-get ref :id))
        (zettel-workspace-host-request-switch ref 'picker))
       (ref
        (zettel-workspace--info (zettel-workspace--ws-current-log-name)
                          "elisp.commands.switch-opens-absent name={name} id={id}"
                          :name (plist-get entry :name) :id (plist-get ref :id))
        (let ((dispatched-at (zettel-workspace-host-editor-switch-count)))
          (zettel-workspace-verb-open ref)
          (zettel-workspace-verbs-select-minted
           ref dispatched-at #'zettel-workspace-verbs--land-on-tab)))
       (t
        (zettel-workspace--warn (zettel-workspace--ws-current-log-name)
                          "elisp.commands.switch-no-ref name={name}" :name (prin1-to-string choice))
        (user-error "zettel: %s has no daemon identity to open" choice))))))

(defun zettel-workspace-switch-to-project (&optional project)
  "Switch to a current or recent workspace, or to PROJECT.

With no argument, completes over the open and backlogged workspaces, the
most recently merged and the ones the user most recently finished -- the
daemon's roster is the source of what exists -- most recently selected
first, and stands on the chosen one, opening it first when it is finished
or has no tab here.  See
`zettel-workspace--switch-to-known-workspace';
`zettel-workspace-switch-to-any-workspace'
offers every known workspace.

With PROJECT (a project root path), switches to that project and opens
its most recently accessed file.  Both steps are deferred onto one timer
so the perspective switch completes and Emacs redraws before any
blocking I/O fires, and so they run in order rather than racing across
two timers."
  (interactive)
  (if project
      (let* ((target (zettel-workspace--ws-name-for-dir project))
             ;; A non-workspace project switch is editor-local and may begin
             ;; before any workspace exists; a known target is always explicit.
             (scope (if target target
                      '(:zettel-workspace-context "plain project switch has no workspace target"))))
        (zettel-workspace--log scope
                         "elisp.commands.switch-to-project path={path}" :path project)
        (zettel-workspace--switch-project-arm-panels project)
        (zettel-workspace--ws-switch-project project)
        (run-at-time
         0 nil
         (lambda ()
           (let ((recent-file (zettel-workspace--most-recent-project-file project)))
             (if (and recent-file (file-exists-p recent-file))
                 (progn
                   (zettel-workspace--log scope "elisp.commands.switch-open-recent file={file}"
                                    :file recent-file)
                   (find-file recent-file))
               (zettel-workspace--log scope
                                "elisp.commands.switch-no-recent project={project}" :project project))))))
    (zettel-workspace--switch-to-known-workspace)))

(defun zettel-workspace-switch-to-any-workspace ()
  "Switch to ANY known workspace, opening it first when it is not here.
Every workspace the daemon's roster carries, finished and merged ones
however old, beside every live local one: what `SPC p p' offers when the
work wanted is no longer current or recent.  See
`zettel-workspace--switch-to-known-workspace'."
  (interactive)
  (zettel-workspace--switch-to-known-workspace t))

(defvar zettel-workspace--opened-recent-cycle nil
  "Workspaces already visited by `zettel-workspace-open-most-recent-workspace'.
Reset when the cycle exhausts, so repeated presses walk the whole roster
rather than sticking on the second-most-recent workspace.")

(defun zettel-workspace--roster-open-names ()
  "Return the open rows' workspace names, in roster walk order.
A row whose workspace Emacs has not opened yet names none, so it is left out."
  (let (names)
    (dolist (row (zettel-workspace-verbs--all-rows))
      (unless (zettel-workspace-roster-row-finished-p row)
        (let* ((ref (zettel-workspace-roster-row-ref row))
               (ws (and ref (zettel-workspace--ws-by-ref-id (plist-get ref :id)))))
          (when ws (push ws names)))))
    (nreverse names)))

(defun zettel-workspace--open-thread-names ()
  "Return the open chat threads' workspace names, the last interacted with first.
A thread whose workspace Emacs has not opened yet names none, so it is left out."
  (delq nil (mapcar #'zettel-workspace-roster-thread-row-ws (zettel-workspace-roster-threads))))

(defun zettel-workspace--roster-recent-names ()
  "Return open workspace names, most recently selected first.
The open rows of the roster (`zettel-workspace--roster-open-names'), ordered by
the ONE selection-recency order
(`zettel-workspace-roster-selection-recency-order'):
this session's switches, then the daemon's durable last-selected instant,
then never-selected rows in roster order -- the same order a close lands by.
Chat threads are not among them."
  (zettel-workspace-roster-selection-recency-order (zettel-workspace--roster-open-names)))

(defun zettel-workspace--recent-workspace-and-thread-names (&optional entries)
  "Return every selectable workspace and open chat thread name, newest first.
ENTRIES default to `zettel-workspace--recency-entries': the workspaces of EVERY
section (Open, Backlog, Recently Merged), as the recency walk reads them,
with the open threads (`zettel-workspace--open-thread-names') among the
candidates, ordered by the same selection-recency order.  A thread's
activation feeds this session's history as a workspace's does, so a thread
looked at last leads.  A thread carries no durable last-selected instant,
so one this session never selected follows every workspace that has one."
  (let ((entries (or entries (zettel-workspace--recency-entries))))
    (zettel-workspace-roster-selection-recency-order
     (append (mapcar (lambda (entry) (plist-get entry :name)) entries)
             (zettel-workspace--open-thread-names))
     (zettel-workspace--recency-instant-fn entries))))

(defun zettel-workspace-open-most-recent-workspace ()
  "Switch to the most recently selected workspace not yet visited this cycle.
Each call lands on a different workspace, walking the roster's
when-column order; when every candidate has been visited the cycle
resets."
  (interactive)
  (let* ((current (zettel-workspace--ws-current-name))
         (ordered (zettel-workspace--roster-recent-names))
         (candidates (cl-remove-if
                      (lambda (name)
                        (or (equal name current)
                            (member name zettel-workspace--opened-recent-cycle)))
                      ordered))
         (target (car candidates)))
    (if target
        (progn
          (push target zettel-workspace--opened-recent-cycle)
          (zettel-workspace--info (zettel-workspace--ws-log-scope current)
                            "elisp.commands.open-most-recent target={target}" :target target)
          (zettel-workspace-host-request-switch target 'most-recent))
      (setq zettel-workspace--opened-recent-cycle nil)
      (zettel-workspace--info (zettel-workspace--ws-log-scope current)
                        "elisp.commands.open-most-recent-cycle-reset")
      (message "All workspaces visited -- cycle reset"))))

(defun zettel-workspace--gesture-log-ws (shown gesture)
  "Return the log target of a navigation GESTURE made from SHOWN.
SHOWN's own log name, or, standing on a placeholder (a startup before its
first tab opened), an explicit context naming GESTURE, because a
placeholder names no workspace sink.  The one target every navigation
gesture logs under."
  (or (zettel-workspace--ws-log-name shown)
      (list :zettel-workspace-context
            (format "a %s from a placeholder names no workspace" gesture))))

(defun zettel-workspace--jump-log-ws (shown)
  "Return the log target of a jump made from SHOWN.
The target every recency jump logs under (`zettel-workspace--gesture-log-ws')."
  (zettel-workspace--gesture-log-ws shown "jump"))

(defun zettel-workspace-switch-to-previous-workspace ()
  "Switch to the workspace OR chat thread selected before the one shown.
HOWEVER it was selected: the order is the ONE selection-recency order
over the workspaces of every section (the Backlog and Recently Merged
included, requested by ref) and open threads alike
\(`zettel-workspace--recent-workspace-and-thread-names'), which every
perspective activation feeds, so a tab click, a numeral, a picker, a
thread command or a close's landing all count.  The switch itself is an
activation, so pressing again comes back: the command toggles between the
two most recent, a thread being one of them when it was looked at last.
The selection-history walk (`zettel-workspace-switch-older') skips merged
workspaces; this jump does not.

No other open workspace or thread is a reported, logged no-op.  The
target is REQUESTED of the daemon, never switched to here."
  (interactive)
  (let* ((shown (zettel-workspace--ws-current-name))
         (log-ws (zettel-workspace--jump-log-ws shown))
         (entries (zettel-workspace--recency-entries))
         (target (car (remove shown (zettel-workspace--recent-workspace-and-thread-names entries)))))
    (if (null target)
        (progn
          (zettel-workspace--info log-ws "elisp.commands.previous-none from={from}" :from shown)
          (message "[zettel] No previous workspace or thread to switch to"))
      (zettel-workspace--info log-ws "elisp.commands.previous from={from} target={target}" :from shown :target target)
      (zettel-workspace--request-switch-by-entries target 'previous entries))))

;;;; ---- SPC SPC : the other sidebar app ----------------------------------

(defconst zettel-workspace-sidebar-app-thread-fresh-seconds 3600
  "How recently a chat thread must have been viewed for `SPC SPC' to return to it.
A thread last viewed longer ago than this is a finished conversation, so
`zettel-workspace-switch-sidebar-app' asks for a new thread instead.")

(defun zettel-workspace--thread-viewed-within-p (ws now seconds)
  "Return non-nil when the workspace WS was on screen within SECONDS of NOW.
Reads `:last-viewed-at', which every recorded visit stamps on arrival and
on departure (`zettel-workspace--record-workspace-history',
`zettel-workspace--stamp-workspace-departure'), so a thread read for an hour and
left a minute ago counts as viewed a minute ago.  Never viewed is nil."
  (let ((at (zettel-workspace--ws-get ws :last-viewed-at)))
    (and at (<= (float-time (time-subtract now at)) seconds))))

(defun zettel-workspace--sidebar-app-last-thread ()
  "Return the open chat thread viewed most recently, or nil.
The open threads (`zettel-workspace--open-thread-names') in the ONE
selection-recency order (`zettel-workspace-roster-selection-recency-order')."
  (car (zettel-workspace-roster-selection-recency-order (zettel-workspace--open-thread-names))))

(defun zettel-workspace-switch-sidebar-app ()
  "Switch to the sidebar app the rail is NOT showing (`SPC SPC').
Which app the rail shows is the roster's (`zettel-workspace-roster-shown-app'):

- Workspaces shown: go to the chat thread viewed last
  (`zettel-workspace--sidebar-app-last-thread').  With no open thread, or none
  viewed within `zettel-workspace-sidebar-app-thread-fresh-seconds', read a new
  thread's question instead, as `SPC TAB t' does
(`zettel-workspace-thread-new').
- Chat shown: go to the workspace selected last
  (`zettel-workspace--roster-recent-names', which holds no thread).  None is a
  reported, logged no-op.

Before any roster has arrived the rail shows no app, and the press is a
reported, logged no-op.  A target is REQUESTED of the daemon, never
switched to here."
  (interactive)
  (let* ((shown (zettel-workspace--ws-current-name))
         (log-ws (zettel-workspace--jump-log-ws shown))
         (app (zettel-workspace-roster-shown-app)))
    (pcase app
      ('nil
       (zettel-workspace--info log-ws "elisp.commands.sidebar-app-none from={from} reason=no-roster" :from shown)
       (message "[zettel] The sidebar shows no app yet to switch from"))
      (:chat
       (let ((target (car (remove shown (zettel-workspace--roster-recent-names)))))
         (if (null target)
             (progn
               (zettel-workspace--info log-ws "elisp.commands.sidebar-app-none from={from} app=chat reason=no-workspace" :from shown)
               (message "[zettel] No workspace to switch to"))
           (zettel-workspace--info log-ws "elisp.commands.sidebar-app from={from} app=chat target={target}" :from shown :target target)
           (zettel-workspace-host-request-switch target 'sidebar-app))))
      (:workspaces
       (let ((thread (zettel-workspace--sidebar-app-last-thread)))
         (if (and thread
                  (zettel-workspace--thread-viewed-within-p
                   thread (current-time) zettel-workspace-sidebar-app-thread-fresh-seconds))
             (progn
               (zettel-workspace--info log-ws "elisp.commands.sidebar-app from={from} app=workspaces target={target}"
                                 :from shown :target thread)
               (zettel-workspace-host-request-switch thread 'sidebar-app))
           (zettel-workspace--info log-ws "elisp.commands.sidebar-app-new-thread from={from} last-thread={last_thread} reason={reason}"
                             :from shown :last_thread (or thread "none") :reason (if thread "stale" "no-thread"))
           (call-interactively #'zettel-workspace-thread-new))))
      ;; The wire decoder answers only the two arms, so a third is a bug.
      (_
       (zettel-workspace--error log-ws "elisp.commands.sidebar-app-unknown from={from} app={app}" :from shown :app (prin1-to-string app))
       (error "zettel: the roster shows an unknown sidebar app %S" app)))))

(defun zettel-workspace--jump-to-ranked-workspace (rank-fn instant-fn slug none-message)
  "Request the switch to the drawn tab RANK-FN picks, standing elsewhere.
The ONE body of the turn-recency jumps.  RANK-FN answers the best of the
drawn tabs (`zettel-workspace--drawn-tab-names') less the workspace shown: the
change the user is answering is the one the bar showed them, and switching
to where they stand is no switch.  INSTANT-FN reads the ranking instant of
the target for the record.  SLUG names the gesture in its records
\(`elisp.commands.SLUG', `elisp.commands.SLUG-none') and is the switch
request's trigger.  No candidate is a reported, logged no-op saying
NONE-MESSAGE.  The target is REQUESTED of the daemon, never switched to here."
  (let* ((shown (zettel-workspace--ws-current-name))
         (log-ws (zettel-workspace--jump-log-ws shown))
         (names (remove shown (zettel-workspace--drawn-tab-names)))
         (target (funcall rank-fn names)))
    (if (null target)
        (progn
          (zettel-workspace--info log-ws "elisp.commands.{slug}-none from={from} candidates={candidates}" :slug slug
                            :from shown :candidates (length names))
          (message "[zettel] %s" none-message))
      (zettel-workspace--info log-ws "elisp.commands.{slug} from={from} target={target} instant-ms={instant_ms}" :slug slug
                        :from shown :target target :instant_ms (funcall instant-fn target))
      (zettel-workspace-host-request-switch target (intern slug)))))

(defun zettel-workspace-switch-to-last-finished-workspace ()
  "Switch to the workspace that most recently FINISHED its turn.
FINISHED means its tab went from working (red) to done (green), and it
is still done: `zettel-workspace-roster-last-finished-name' ranks by the
daemon's durable turn-end instant, so a finish that landed while Emacs
was down or reconnecting counts as surely as one it watched.  Bound to
`M-)\='.  See `zettel-workspace--jump-to-ranked-workspace' for the candidates."
  (interactive)
  (zettel-workspace--jump-to-ranked-workspace
   #'zettel-workspace-roster-last-finished-name #'zettel-workspace-roster-last-turn-ended-ms
   "last-finished" "No other workspace has finished"))

(defun zettel-workspace-switch-to-last-started-workspace ()
  "Switch to the workspace whose turn most recently STARTED.
`zettel-workspace-roster-last-started-name' ranks by the daemon's turn-start
instant, running or closed, so a turn that began while Emacs was down
counts as surely as one it watched.  Bound to `M-0\='.  See
`zettel-workspace--jump-to-ranked-workspace' for the candidates."
  (interactive)
  (zettel-workspace--jump-to-ranked-workspace
   #'zettel-workspace-roster-last-started-name #'zettel-workspace-roster-last-turn-started-ms
   "last-started" "No other workspace has started a turn"))

(defun zettel-workspace--same-repository-names (ws names)
  "Return the ones of NAMES in WS's repository, in NAMES' order.
A workspace's repository is its roster section's key
\(`zettel-workspace-roster-ws-repository'), compared by its daemon-minted id.
Nil when WS names no repository: a placeholder or a workspace no section
holds yet shares a repository with nothing."
  (let ((id (plist-get (zettel-workspace-roster-ws-repository ws) :id)))
    (and id
         (seq-filter (lambda (name)
                       (equal (plist-get (zettel-workspace-roster-ws-repository name) :id) id))
                     names))))

(defun zettel-workspace-switch-to-last-started-repository-workspace ()
  "Switch to the workspace of THIS repository whose turn most recently STARTED.
`zettel-workspace-switch-to-last-started-workspace' over only the workspaces
sharing the shown one's repository (`zettel-workspace--same-repository-names').
Bound to `M-s-0\='.  See `zettel-workspace--jump-to-ranked-workspace' for the
candidates."
  (interactive)
  (let ((shown (zettel-workspace--ws-current-name)))
    (zettel-workspace--jump-to-ranked-workspace
     (lambda (names)
       (zettel-workspace-roster-last-started-name (zettel-workspace--same-repository-names shown names)))
     #'zettel-workspace-roster-last-turn-started-ms
     "last-started-in-repository" "No other workspace in this repository has started a turn")))

(defun zettel-workspace-switch-to-repository-lead ()
  "Switch to the lead workspace of the shown workspace's repository.
Bound to `SPC TAB l'.  The lead is read off the roster's space
decoration (`zettel-workspace-roster-ws-repository-lead'), and the switch is
REQUESTED of the daemon, never made here.  Standing on the lead, or on a
workspace no space holds, is a reported, logged no-op."
  (interactive)
  (let* ((shown (zettel-workspace--ws-current-name))
         (log-ws (zettel-workspace--jump-log-ws shown))
         (lead (zettel-workspace-roster-ws-repository-lead shown)))
    (cond
     ((null lead)
      (zettel-workspace--info log-ws "elisp.commands.repository-lead-none from={from}" :from shown)
      (message "[zettel] No repository lead to switch to"))
     ((equal (plist-get lead :id) (plist-get (zettel-workspace--ws-get shown :ref) :id))
      (zettel-workspace--info log-ws "elisp.commands.repository-lead-here from={from}" :from shown)
      (message "[zettel] Already on the repository's lead"))
     (t
      (zettel-workspace--info log-ws "elisp.commands.repository-lead from={from} target={target}"
                        :from shown :target (plist-get lead :id))
      (zettel-workspace-host-request-switch lead 'repository-lead)))))

(defun zettel-workspace--drawn-tab-names ()
  "Return the workspace names the tab bar DRAWS, in the order it draws them.

THE DRAWN ORDER IS NAVIGATION'S ONLY ORDER.  `zettel-workspace-roster-tab-order'
is the tab bar's own order (roster.el sets it from the daemon resolver's
walk, in stored place order), so left/right walk the PICTURE THE USER IS
LOOKING AT by construction rather than agreeing with it by coincidence.
The numeral chords name a tab by the daemon's number instead
\(`zettel-workspace--numbered-tab'), and ask this list only whether it is drawn.

This replaced `zettel-workspace--live-ws-names' at every navigation site, and
the difference was the whole defect: that list is the registry hash's key
order, which is neither the drawn order nor even a stable one, and it
carries persp-mode's own pseudo perspectives -- `none' and Doom's `main'
\(`zettel-workspace--pseudo-workspace-name-p') -- which own no workspace at all.
Cycling over it therefore went the wrong way relative to the bar, and off
one end it switched to a splash screen with no tab highlighted or signaled
an error trying to reach `none'.  A pseudo perspective can never appear in
the roster's tab order, so it can never be a navigation target.

A TAB OF A COLLAPSED REPOSITORY IS NOT DRAWN, so it is not here either,
and the daemon gives it no number."
  (and (fboundp 'zettel-workspace-roster-drawn-tab-order)
       (zettel-workspace-roster-drawn-tab-order)))

(defun zettel-workspace--ring-walk (all drawn current step)
  "Return the DRAWN tabs one revolution of ALL meets from CURRENT, in order.
ALL is every tab in walk order and DRAWN its drawn subset.  The walk
starts at CURRENT's place in ALL and moves STEP (1 or -1) at a time,
wrapping, until it is back at CURRENT, so a current workspace whose tab
is hidden (its repository was collapsed) still meets its drawn
neighbours, and every hidden tab on the way is passed over.  The Kth
tab of the answer is where K presses of a step land, and CURRENT, when
drawn, is the last.  Nil when CURRENT has no tab or nothing is drawn.
THE ONE STEPPING of every ring walk: the chords' landing
\(`zettel-workspace--cycle-target') and the gutter's presses
\(`zettel-workspace--recency-reach') both read it."
  (let ((index (cl-position current all :test #'equal))
        (count (length all)))
    (when (and index drawn)
      (cl-loop for k from 1 to count
               for tab = (nth (mod (+ index (* k step)) count) all)
               when (member tab drawn) collect tab))))

(defun zettel-workspace--cycle-target (all drawn current n)
  "Return the DRAWN tab N steps from CURRENT along ALL, or nil.
The Nth tab the walk meets (`zettel-workspace--ring-walk'), wrapping past the
end of a revolution.  Nil when CURRENT has no tab or nothing is drawn."
  (let ((met (zettel-workspace--ring-walk all drawn current (if (< n 0) -1 1))))
    (cond
     ((zerop n) (and drawn (member current all) current))
     ((null met) nil)
     (t (nth (mod (1- (abs n)) (length met)) met)))))

(defun zettel-workspace--step-workspace (n ring-fn op trigger)
  "Request the DRAWN tab N steps from the current workspace along a ring.
RING-FN is called with the workspace the step starts from and answers
every tab in the ring's order (`zettel-workspace--cycle-target''s ALL); the
drawn
tabs are the ones the step may land on, so a tab a collapsed section folds
is passed over, as the numerals pass it over (owner request, 2026-11-17).
The request itself is `zettel-workspace--step-workspace-to''s, with OP and
TRIGGER."
  (zettel-workspace--step-workspace-to
   n (lambda (current names)
       (zettel-workspace--cycle-target (funcall ring-fn current) names current n))
   op trigger))

(defun zettel-workspace--step-workspace-to (n target-fn op trigger &optional ref-fn)
  "Request the DRAWN tab TARGET-FN picks for a step of N from here.
TARGET-FN is called with the workspace the step starts from and the drawn
tab names, and answers the tab to land on or nil.  N is only recorded.
OP names the gesture's records \(`elisp.commands.OP',
`elisp.commands.OP-no-position') and TRIGGER is the switch request's
\(`zettel-workspace-host-request-switch').

THE STEP STARTS FROM THE MOST RECENT REQUEST while one is unanswered
\(`zettel-workspace-host-pending-selection'), not from the tab shown: the frame
moves only when the roster says so, and a key pressed twice before it does
must land two steps over, not one.  The target is REQUESTED, never
switched to here.

REF-FN, when given, maps the target's name to its `WorkspaceRef' (nil for a
name it does not know), and the request goes by that ref
\(`zettel-workspace-host-request-switch'), which holds a held workspace by
name and selects an unheld one through the daemon.

A bar with no tabs, and a start TARGET-FN finds no tab from (a pseudo
perspective, or a workspace whose tab the roster has torn down), are
LOGGED NO-OPS: there is no slot to count from, and inventing one would
land the user somewhere the picture never offered.

THE RECORD IS `info', NOT `debug'.  A step is an action a PERSON took, and
the durable threshold is `info' by default, so on the debug rung every switch
the user made left nothing on disk: realtest 4 drove four real chords, every
one switched correctly, and not one could be read back afterwards.  A routine
action is never promoted to `warn' to make it easier to find -- the realtest
harvest fails a run on every warning."
  (let* ((names (zettel-workspace--drawn-tab-names))
         (shown (zettel-workspace--ws-current-name))
         (current (or (zettel-workspace-host-pending-selection) shown))
         (log-ws (zettel-workspace--gesture-log-ws shown op))
         (target (funcall target-fn current names)))
    (if (null target)
        (zettel-workspace--info log-ws "elisp.commands.{op}-no-position n={n} tabs={tabs} from={from}" :op op
                          :n n :tabs (length names) :from current)
      (zettel-workspace--info log-ws "elisp.commands.{op} n={n} from={from} target={target}" :op op
                        :n n :from current :target target)
      (let ((ref (and ref-fn (funcall ref-fn target))))
        (if ref
            (zettel-workspace-host-request-switch ref trigger target)
          (zettel-workspace-host-request-switch target trigger))))))

(defun zettel-workspace--drawn-row-ref (rows)
  "Return a function mapping a name to its ref among the drawn ROWS, or nil."
  (lambda (name)
    (plist-get (seq-find (lambda (row) (equal (plist-get row :name) name)) rows) :ref)))

(defun zettel-workspace--workspace-cycle (n)
  "Switch N places from the current workspace along the sidebar's DRAWN rows.
Wraps at both ends.  THE RING IS `zettel-workspace-roster-drawn-rows': the rows
the sidebar draws in the shown section, in drawn order, derived from the
roster the daemon pushes and not from the tabs this editor holds, so a row
with no tab (a child the daemon does not show) is a stop like any other.
Rows a collapsed space folds away are passed over but still place a walk
standing on one.  A step to such a row selects it through the daemon
\(`zettel-workspace-host-request-switch').  The number keys stay the
daemon's tab numbers: the sidebar draws a tabless row with no number, so
no key names it."
  (let* ((rows (and (fboundp 'zettel-workspace-roster-drawn-rows) (zettel-workspace-roster-drawn-rows)))
         (all (and (fboundp 'zettel-workspace-roster-drawn-rows) (zettel-workspace-roster-drawn-rows nil t)))
         (names (mapcar (lambda (row) (plist-get row :name)) rows))
         (all-names (mapcar (lambda (row) (plist-get row :name)) all)))
    (zettel-workspace--step-workspace-to
     n (lambda (current _drawn) (zettel-workspace--cycle-target all-names names current n))
     "cycle" 'cycle (zettel-workspace--drawn-row-ref all))))

(defun zettel-workspace-switch-left ()
  "Switch to the tab LEFT of the current one on the tab bar, wrapping."
  (interactive)
  (zettel-workspace--workspace-cycle -1))

(defun zettel-workspace-switch-right ()
  "Switch to the tab RIGHT of the current one on the tab bar, wrapping."
  (interactive)
  (zettel-workspace--workspace-cycle 1))

;; `M-s-{' and `M-s-}' walk the sidebar's FAMILY rather than the bar: the
;; previous or next AUNT (a sibling of the current workspace's parent), and
;; the previous or next sibling when there is no aunt that way.  Neither
;; wraps: past the last aunt the walk falls back to the siblings, and past
;; the last sibling it is a logged no-op.

(defun zettel-workspace--adjacent-drawn (name group drawn n)
  "Return the first DRAWN name after NAME in GROUP, going the way N points.
Before NAME when N is negative.  Never wraps: nil past GROUP's end, or
when NAME is not in GROUP."
  (let ((tail (member name (if (< n 0) (reverse group) group))))
    (seq-find (lambda (each) (member each drawn)) (cdr tail))))

(defun zettel-workspace--aunt-target (current drawn n)
  "Return the DRAWN tab an aunt step the way N points lands on from CURRENT.
CURRENT's parent's adjacent sibling, else CURRENT's own adjacent sibling,
else nil (`zettel-workspace-roster-family-of',
`zettel-workspace--adjacent-drawn')."
  (let* ((family (and current (zettel-workspace-roster-family-of current)))
         (parent (plist-get family :parent)))
    (or (and parent (zettel-workspace--adjacent-drawn parent (plist-get family :aunts) drawn n))
        (zettel-workspace--adjacent-drawn current (plist-get family :siblings) drawn n))))

(defun zettel-workspace--aunt-walk (n)
  "Step to the aunt the way N points, else the sibling
(`zettel-workspace--aunt-target')."
  (zettel-workspace--step-workspace-to
   n (lambda (current names) (zettel-workspace--aunt-target current names n))
   "aunt-walk" 'cycle))

(defun zettel-workspace-switch-aunt-previous ()
  "Switch to the parent's previous sibling, else this one's previous sibling."
  (interactive)
  (zettel-workspace--aunt-walk -1))

(defun zettel-workspace-switch-aunt-next ()
  "Switch to the parent's next sibling, else this one's next sibling."
  (interactive)
  (zettel-workspace--aunt-walk 1))

(defconst zettel-workspace--working-states
  (append (mapcar #'car (seq-filter (lambda (row) (equal (cdr row) "red"))
                                    zettel-workspace-status-color-table))
          (copy-sequence zettel-workspace-status-vendor-wait-arms))
  "Roster status arms of a turn running in the workspace.
The arms that paint a tab red, read off `zettel-workspace-status-color-table\='
rather than restated, so an arm the shared vocabulary paints red joins the
working ring by itself, and the turn\='s waits on the vendor
\(`zettel-workspace-status-vendor-wait-arms\='), which are blue.")

(defconst zettel-workspace--recently-prompted-seconds 900
  "How long a workspace stays in the working ring after a composer send.")

(defun zettel-workspace--recently-prompted-p (name)
  "Non-nil when the user sent NAME a prompt from the composer within the window.
`:composer-prompted-at' is stamped by `zettel-workspace--send' on a from-buffer
send."
  (let ((at (zettel-workspace--ws-get name :composer-prompted-at)))
    (and at (< (- (float-time) at) zettel-workspace--recently-prompted-seconds))))

(defun zettel-workspace--working-ring (current)
  "Return the tab order narrowed to the active tabs, and CURRENT.
Active is either WORKING (a roster status arm in
`zettel-workspace--working-states',
the arms the bar paints red) or RECENTLY PROMPTED (the user sent it a prompt
from the composer within `zettel-workspace--recently-prompted-seconds'). 
CURRENT
stays in the ring even when neither holds, so the step still has a place to
start from."
  (cl-remove-if-not
   (lambda (name)
     (or (equal name current)
         (memq (zettel-workspace-status-tab-state name) zettel-workspace--working-states)
         (zettel-workspace--recently-prompted-p name)))
   (and (fboundp 'zettel-workspace-roster-tab-order) (zettel-workspace-roster-tab-order))))

(defun zettel-workspace-switch-working-left ()
  "Switch to the working or recently prompted tab LEFT of this one, wrapping."
  (interactive)
  (zettel-workspace--step-workspace -1 #'zettel-workspace--working-ring "working-cycle" 'cycle))

(defun zettel-workspace-switch-working-right ()
  "Switch to the working or recently prompted tab RIGHT of this one, wrapping."
  (interactive)
  (zettel-workspace--step-workspace 1 #'zettel-workspace--working-ring "working-cycle" 'cycle))

;; The jump's merged read is bounded as the switcher's is.
(defun zettel-workspace--recency-entries ()
  "Return every selectable workspace's entry, whatever its section.
`zettel-workspace-roster-selectable-entries' over the daemon connection, the
merged pages bounded as `SPC p p' bounds them
\(`zettel-workspace--switch-merged-pages')."
  (zettel-workspace-roster-selectable-entries (zettel-workspace-verbs--conn)
                                        (zettel-workspace--switch-merged-pages nil)))

(defun zettel-workspace--recency-ring (current &optional entries)
  "Return the workspaces the walk steps over, most recently interacted first.
The ONE recency order (`zettel-workspace-roster-selection-recency-order') over
every workspace that is neither merged nor closed
\(`zettel-workspace-roster-unmerged-entries', which ENTRIES default to): the Open
section and the Backlog, the ones a fold hides and this editor holds no tab
for included.  `s-[' and `s-]' reach a workspace that is not visible (owner
ruling, 2026-11-24), which a step selects and so draws, and which returns to
not visible once the walk moves on.  Merged and closed workspaces are exempt
\(owner ruling, 2026-12-21).  CURRENT joins the ring when it is not among
them, a merged one included, so it still has a place to step from."
  (let* ((entries (or entries (zettel-workspace-roster-unmerged-entries)))
         (names (mapcar (lambda (entry) (plist-get entry :name)) entries)))
    (zettel-workspace-roster-selection-recency-order
     (if (or (null current) (member current names))
         names
       (append names (list current)))
     (zettel-workspace--recency-instant-fn entries))))

(defun zettel-workspace--recency-instant-fn (entries)
  "Return a reader of a name's interaction instant over ENTRIES' own rows.
A name with no entry (CURRENT, not yet listed) reads as
`zettel-workspace-roster-last-interacted-ms' does."
  (let ((rows (make-hash-table :test 'equal)))
    (dolist (entry entries)
      (puthash (plist-get entry :name) (plist-get entry :row) rows))
    (lambda (name)
      (let ((row (gethash name rows)))
        (if row
            (zettel-workspace-roster-row-instant-ms row :last-interacted)
          (zettel-workspace-roster-last-interacted-ms name))))))

(defun zettel-workspace--entries-ref-fn (entries)
  "Return a function mapping a name to its ref in ENTRIES, or nil.
Nil for a name no entry carries and for an Open workspace, which is
requested by name (`zettel-workspace-host-request-switch' resolves a
fold-hidden one itself); every other section's workspace has no open
entry, so it is requested by its ref."
  (lambda (name)
    (let ((entry (seq-find (lambda (e) (equal (plist-get e :name) name)) entries)))
      (and entry (not (eq (plist-get entry :section) :repository))
           (plist-get entry :ref)))))

(defun zettel-workspace--request-switch-by-entries (name trigger entries)
  "Request the switch to NAME by TRIGGER, by ref when ENTRIES need one."
  (let ((ref (funcall (zettel-workspace--entries-ref-fn entries) name)))
    (if ref
        (zettel-workspace-host-request-switch ref trigger name)
      (zettel-workspace-host-request-switch name trigger))))

(defun zettel-workspace--recency-walk (n)
  "Switch N places along the interaction history, positive being older.
`s-[' and `s-]' walk the recency order (`zettel-workspace--recency-ring'),
wrapping at both ends, and land on ANY workspace of it, Open or Backlog,
not only a drawn tab: a step to a workspace this editor holds no
tab for selects it through the daemon by its ref
\(`zettel-workspace-host-request-switch'), and the sidebar's section follows
the selection.

A STEP IS NOT AN INTERACTION.  The switch is requested with the
`recency-walk' trigger, so it stamps no interaction instant, and the walk\='s
origin leads the order while it runs (`zettel-workspace--recency-walk-origin').
The order therefore holds still under the walk, and the current
workspace's place in it IS the walk's position: `s-[' pressed again lands
one older, and `s-]' comes back toward the most recent, with no cursor to
keep."
  (let ((entries (zettel-workspace-roster-unmerged-entries)))
    (zettel-workspace--step-workspace-to
     n (lambda (current _drawn)
         ;; A ring holding only CURRENT has nowhere to walk: a step that would
         ;; land where it starts is no step.
         (let* ((ring (zettel-workspace--recency-ring current entries))
                (target (zettel-workspace--cycle-target ring ring current n)))
           (unless (equal target current) target)))
     "recency-walk" 'recency-walk
     (zettel-workspace--entries-ref-fn entries))))

(defun zettel-workspace-switch-older ()
  "Switch to the workspace viewed before the current one, without recording a view.
Pressed again, goes one further back in the selection history."
  (interactive)
  (zettel-workspace--recency-walk 1))

(defun zettel-workspace-switch-newer ()
  "Switch to the workspace viewed after the current one, without recording a view.
Walks back toward the most recently viewed workspace."
  (interactive)
  (zettel-workspace--recency-walk -1))

(defun zettel-workspace--numbered-tab (n drawn)
  "Return (NAME . DRAWN-P) for the tab the daemon numbers N, or nil.
DRAWN is the drawn tab order; DRAWN-P is non-nil when NAME is on it.
THE DAEMON NUMBERS EVERY TAB and the sidebar paints the same number, so
a slot is the daemon's number, never a count of the tabs Emacs draws: a
tab still held for its open (open-tabs.el) keeps its number, and every
tab after it keeps the number the sidebar shows (2026-10-26: a held
`charm-inference-sf17' was 7 in the sidebar while `M-7' counted it out
and landed on the sidebar's 8)."
  (let ((name (zettel-workspace-roster-numbered-tab n)))
    (and name (cons name (and (member name drawn) t)))))

(defun zettel-workspace--last-drawn-tab-number (drawn)
  "Return the daemon's number of the last NUMBERED tab in DRAWN, or nil.
While the number keys are narrowed to a space, the drawn tabs outside it
carry no number (ruling B24) and no slot reaches them, so the last slot is
the last tab that has one.  Nil when DRAWN is empty or numbers none."
  (seq-some #'zettel-workspace-roster-tab-number-of (reverse drawn)))

(defun zettel-workspace--select-section-key (n section log-ws)
  "Select the row of the shown SECTION that the number keys number N.
SECTION is `:backlog' or `:recently-merged'
(`zettel-workspace-roster-shown-section'):
WHILE EITHER IS SHOWN THE KEYS NUMBER ITS ROWS (B25), and every open tab is
unnumbered, still on the bar (B24).  The press does what a click on the
row does (`frontend.v1.RosterRowClick'), and every one of those ends by
selecting the workspace: `:select' switches to it by its ref, which
reaches a workspace this editor does not hold
(`zettel-workspace-host-request-switch'); `:show' shows a backlogged one
again and lands on it (`zettel-workspace-verb-show-ref'); `:reopen' reopens a
finished or merged one and lands on its tab, as the switcher does.  A
merged workspace='s reopen is the plain one: reverting its merge is a
choice the rail offers, never a key press.  A number no row carries is a
REPORTED no-op, as a press past the bar='s end is.  LOG-WS is the record='s
workspace."
  (let* ((target (zettel-workspace-roster-section-key-target section n))
         (ref (plist-get target :ref))
         (click (plist-get target :click)))
    (cond
     ((null target)
      (let ((last (zettel-workspace-roster-section-last-key-number section)))
        (zettel-workspace--info log-ws
                          "elisp.commands.switch-to-workspace-out-of-range n={n} last={last} section={section}"
                          :n n :last (prin1-to-string last) :section section)
        (message "[zettel] No workspace %d in %s -- its last is %S"
                 n (zettel-workspace--section-name section) last)))
     ((eq click :select)
      (zettel-workspace--info log-ws "elisp.commands.switch-to-workspace-section-select n={n} section={section} id={id} click={click}"
                        :n n :section section :id (plist-get ref :id) :click click)
      (zettel-workspace-host-request-switch ref 'slot))
     ((eq click :show)
      (zettel-workspace--info log-ws "elisp.commands.switch-to-workspace-section-show n={n} section={section} id={id} click={click}"
                        :n n :section section :id (plist-get ref :id) :click click)
      (zettel-workspace-verb-show-ref ref))
     ((eq click :reopen)
      (zettel-workspace--info log-ws "elisp.commands.switch-to-workspace-section-reopen n={n} section={section} id={id} click={click}"
                        :n n :section section :id (plist-get ref :id) :click click)
      (let ((dispatched-at (zettel-workspace-host-editor-switch-count)))
        (zettel-workspace-verb-open ref)
        (zettel-workspace-verbs-select-minted ref dispatched-at #'zettel-workspace-verbs--land-on-tab)))
     (t
      (zettel-workspace--error log-ws "elisp.commands.switch-to-workspace-unknown-click n={n} section={section} id={id} click={click}"
                         :n n :section section :id (plist-get ref :id) :click (prin1-to-string click))
      (error "zettel: %s row %d carries an unknown click arm %S" section n click)))))

(defun zettel-workspace--section-name (section)
  "Return SECTION\='s name as the heading\='s menu draws it."
  (pcase section
    (:backlog "the Backlog")
    (:recently-merged "Recently Merged")
    (_ (error "zettel: section %S has no name" section))))

(defun zettel-workspace-switch-to-workspace (&optional n)
  "Switch to the workspace in the Nth slot of the tab bar, counting from 1.

N is the DAEMON'S TAB NUMBER (`zettel-workspace--numbered-tab'), the number the
bar and the sidebar both paint, which is why this exists at all: Doom's
`+workspace/switch-to-N' indexes persp-mode's perspective list, whose
slot 0 is Doom's own `main', so `M-1' landed on the splash screen and
every numeral was off by one against the bar.  A tab still opening is
NOT SELECTABLE, as its sidebar row is not: the press is a reported no-op.

Called interactively with no prefix argument, completes over the
DRAWN TABS (`zettel-workspace--drawn-tab-names') and switches to the chosen one,
the same set the walking chords reach.  A folded or backlogged workspace has no
tab here (frontend.v1.RosterRowVisibility); `SPC p p' reaches it.

An empty bar and a slot the bar does not draw are REPORTED no-ops rather
than errors: the numerals are a glance-and-press gesture, and a press
past the end of the bar is a miss, not a fault.

WHILE THE BACKLOG OR RECENTLY MERGED IS THE SECTION SHOWN
(`zettel-workspace-roster-shown-section'), N selects that section='s row the
daemon numbers N instead (`zettel-workspace--select-section-key', B25); the bar
is unchanged, its tabs unnumbered.

Every outcome records at `info' for the reason
`zettel-workspace--workspace-cycle'
gives: the numerals are a user action, and an action nobody can read back
afterwards is a logging defect."
  (interactive "P")
  (let* ((names (zettel-workspace--drawn-tab-names))
         (log-ws (zettel-workspace--ws-current-log-name))
         (index (and n (prefix-numeric-value n)))
         (section (zettel-workspace-roster-shown-section))
         (tab (and index (zettel-workspace--numbered-tab index names))))
    (cond
     ((and index (memq section '(:backlog :recently-merged)))
      (zettel-workspace--select-section-key index section log-ws))
     ((null names)
      (zettel-workspace--info log-ws "elisp.commands.switch-to-workspace-no-tabs n={n}" :n (prin1-to-string n))
      (message "[zettel] No workspace tabs on the bar"))
     ((null index)
      (let ((choice (completing-read "Switch to workspace: " names nil t)))
        (zettel-workspace--info log-ws "elisp.commands.switch-to-workspace-chosen ws={ws}" :ws choice)
        (zettel-workspace-host-request-switch choice 'picker)))
     ((null tab)
      (let ((last (zettel-workspace--last-drawn-tab-number names)))
        (zettel-workspace--info log-ws
                          "elisp.commands.switch-to-workspace-out-of-range n={n} last={last}"
                          :n index :last (prin1-to-string last))
        (message "[zettel] No workspace tab %d -- the bar's last is %S" index last)))
     ((not (cdr tab))
      (zettel-workspace--info log-ws "elisp.commands.switch-to-workspace-opening n={n} target={target}"
                        :n index :target (car tab))
      (message "[zettel] Tab %d (%s) is still opening" index (car tab)))
     (t
      (zettel-workspace--info log-ws "elisp.commands.switch-to-workspace n={n} target={target}"
                        :n index :target (car tab))
      (zettel-workspace-host-request-switch (car tab) 'slot)))))

(defun zettel-workspace--tab-slot (char)
  "Return the tab slot the digit CHAR names: `1'..`9' are slots 1-9 and
`0' is slot 10, the digit row's own order."
  (if (eq char ?0) 10 (- char ?0)))

(defun zettel-workspace--read-tab-slot (prompt)
  "Read ONE digit after PROMPT and return the tab slot it names.
`read-char-choice' returns on the keystroke itself, so the digit needs no
RET to send, and any other key is refused in place."
  (zettel-workspace--tab-slot
   (read-char-choice (concat prompt " (1-9, 0 = 10): ")
                     (number-sequence ?0 ?9))))

(defun zettel-workspace--act-on-tab-slot (slot op verb)
  "Ask VERB to act on the current workspace and tab SLOT's workspace.
SLOT is the daemon's tab number (`zettel-workspace--numbered-tab'), exactly as
the numeral chords read it, so the digit names the tab the user is
looking at, in the bar and the sidebar alike.  A tab still opening is
acted on too: the verb moves the daemon's arrangement, not a drawn tab.  OP
is the gesture's word (\"swap\", \"move\"), naming its log records and its
messages; VERB is called with the current workspace and the tab's.

A current workspace with no tab, a slot past the end of the bar, and the
current workspace's own slot are REPORTED no-ops, recorded at `info' like
every other navigation gesture."
  (let* ((names (zettel-workspace--drawn-tab-names))
         (current (zettel-workspace--ws-current-name))
         (log-ws (zettel-workspace--gesture-log-ws current op))
         (target (car (zettel-workspace--numbered-tab slot names))))
    (cond
     ((not (member current names))
      (zettel-workspace--info log-ws "elisp.commands.{op}-no-tab current={current} slot={slot}" :op op :current current :slot slot)
      (message "[zettel] The current workspace has no tab to %s" op))
     ((null target)
      (let ((last (zettel-workspace--last-drawn-tab-number names)))
        (zettel-workspace--info log-ws "elisp.commands.{op}-out-of-range slot={slot} last={last}" :op op
                          :slot slot :last (prin1-to-string last))
        (message "[zettel] No workspace tab %d -- the bar's last is %S" slot last)))
     ((equal target current)
      (zettel-workspace--info log-ws "elisp.commands.{op}-own-slot slot={slot} ws={ws}" :op op :slot slot :ws current)
      (message "[zettel] %s is already tab %d" current slot))
     (t
      (zettel-workspace--info log-ws "elisp.commands.{op} slot={slot} ws={ws} target={target}" :op op
                        :slot slot :ws current :target target)
      (funcall verb current target)))))

(defun zettel-workspace-workspace-swap (slot)
  "Swap the current workspace's place in the registry order with tab SLOT's.
Interactively SLOT is read as one digit, `0' naming slot 10, and counts
the drawn tabs (`zettel-workspace--act-on-tab-slot').  The current workspace
ends up as that tab, the workspace that was there takes the current
workspace's old tab, and every other tab stays where it was.

The daemon owns the registry order, so the swap is REQUESTED of it
\(`zettel-workspace-verb-swap') and the bar redraws from the next roster push.
The sidebar follows the same order within each of its lists."
  (interactive (list (zettel-workspace--read-tab-slot "Swap with tab")))
  (zettel-workspace--act-on-tab-slot slot "swap" #'zettel-workspace-verb-swap))

(defun zettel-workspace-workspace-move (slot)
  "Move the current workspace onto tab SLOT, the tabs between shifting over.
Interactively SLOT is read as one digit, `0' naming slot 10, and counts
the drawn tabs (`zettel-workspace--act-on-tab-slot').  Moving right shifts the
tabs it passes left and moving left shifts them right, so the current
workspace takes the pressed tab's number; it carries its own children
with it.

The tab must be a sibling's in the sidebar's arrangement: another top-level
workspace of the same repository, or another child of the same parent.  A
top-level workspace also joins that tab's subsection.  The daemon owns the
arrangement, so the move is REQUESTED of it (`zettel-workspace-verb-move') and
the bar redraws from the next roster push."
  (interactive (list (zettel-workspace--read-tab-slot "Move onto tab")))
  (zettel-workspace--act-on-tab-slot slot "move" #'zettel-workspace-verb-move))

(eval-and-compile
  ;; The count is needed at EXPANSION time by the macro below and at RUN time
  ;; by the keymap `keybindings.el' builds from it, and one number has to
  ;; serve both or a tenth command appears with no chord on it.
  (defconst zettel-workspace-switch-numeral-count 9
    "How many workspace SLOT chords the module owns: `M-1\=' .. `M-9\='.
`M-0\=' is the module's too, but it names no slot: it is
`zettel-workspace-switch-to-last-workspace\=', the tab at the end of the bar."))

(defun zettel-workspace--last-tab-slot ()
  "The daemon's number of the LAST tab on the drawn bar, never below 1.
An empty bar still answers 1, so the switch reports its own no-tabs miss.
WHILE THE BACKLOG OR RECENTLY MERGED IS SHOWN the keys number that
section\='s rows (B25), so the last slot is its last numbered row's."
  (let ((section (zettel-workspace-roster-shown-section)))
    (or (if (memq section '(:backlog :recently-merged))
            (zettel-workspace-roster-section-last-key-number section)
          (zettel-workspace--last-drawn-tab-number (zettel-workspace--drawn-tab-names)))
        1)))

(defun zettel-workspace-switch-to-last-workspace ()
  "Switch to the LAST tab on the drawn bar, however many it draws.
Bound to `M-s-)\=' and `s-0\=' in place of Doom's `+workspace/switch-to-final\=',
which indexes persp-mode's perspective list rather than the bar."
  (interactive)
  (zettel-workspace-switch-to-workspace (zettel-workspace--last-tab-slot)))

(defmacro zettel-workspace--define-switch-numerals ()
  "Define `zettel-workspace-switch-to-workspace-1' .. `-9'.

Each is a NAMED command rather than a closure in a keymap so that
`C-h k' says what the chord does, a test can assert the chord resolves to
it, and the keymap stays data.

THE LAST CHORD IS THE ODD ONE.  `M-9' means \"the ninth tab, or the LAST
tab when the bar draws fewer than nine\", so the chord at the end of the
row always lands on the workspace at the end of the bar.  Chords 1-8 are
exact slots and report a miss."
  (cons
   'progn
   (cl-loop
    for n from 1 to zettel-workspace-switch-numeral-count
    collect
    `(defun ,(intern (format "zettel-workspace-switch-to-workspace-%d" n)) ()
       ,(if (= n zettel-workspace-switch-numeral-count)
            (format "Switch to tab %d on the bar, or the LAST when it draws fewer." n)
          (format "Switch to tab %d on the bar, counting from the left." n))
       (interactive)
       (zettel-workspace-switch-to-workspace
        ,(if (= n zettel-workspace-switch-numeral-count)
             `(min ,n (zettel-workspace--last-tab-slot))
           n))))))

(zettel-workspace--define-switch-numerals)

(provide 'commands)

;;; commands.el ends here
