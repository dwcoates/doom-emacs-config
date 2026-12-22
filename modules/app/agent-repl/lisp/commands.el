;;; commands.el --- canned prompts and editor-local conveniences -*- lexical-binding: t; -*-

;;; Commentary:

;; TWO KINDS OF THING LIVE HERE, and nothing else.
;;
;; THE CANNED PROMPT FAMILIES (explain / diff / PR / rebase / tests / lint /
;; quality / coverage).  Each composes prompt TEXT and hands it to the
;; composer pipeline (`agent-repl--send') under its own `PromptOrigin'.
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
;; back on `C-c C-k' (`agent-repl-interrupt-turn', verbs.el) against the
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

(declare-function agent-repl-status-tab-state "status" (ws))
(declare-function agent-repl--now-unix-ms "agent-repl-core" ())
(declare-function agent-repl-annotation-column "agent-repl-core" (names gap))
(defvar agent-repl--color-merging-purple)
(declare-function agent-repl--path-canonical "agent-repl-core" (path))
(declare-function agent-repl--ws-current-name "agent-repl-workspace" ())
(declare-function agent-repl--ws-current-log-name "agent-repl-workspace" ())
(declare-function agent-repl--ws-log-name "agent-repl-workspace" (ws))
(declare-function agent-repl--ws-log-scope "agent-repl-workspace" (ws))
(declare-function agent-repl--ws-get "agent-repl-workspace" (ws key))
(declare-function agent-repl--ws-put "agent-repl-workspace" (ws key value))
(declare-function agent-repl--ws-known-p "agent-repl-workspace" (ws))
(declare-function agent-repl--ws-dir "agent-repl-status" (ws))
(declare-function agent-repl--live-ws-names "agent-repl-workspace" ())
(declare-function agent-repl--ws-switch-project "agent-repl-workspace" (project))
(declare-function agent-repl--ws-register-project "agent-repl-workspace" (dir))
(declare-function agent-repl--ws-resolve-persp "agent-repl-workspace" (ws))
(declare-function agent-repl--ws-add-buffer "agent-repl-workspace" (buf persp &optional no-display))
(declare-function agent-repl--ws-by-ref-id "agent-repl-workspace" (id))
(declare-function agent-repl--ws-name-for-dir "agent-repl-worktree" (dir))
(declare-function agent-repl--arm-landing-panels "agent-repl-workspace" (target))
(declare-function agent-repl--panels-note-arrival-reason "agent-repl-panels"
                  (id reason))
(declare-function agent-repl--async-git "agent-repl-worktree" (label root args callback))
(declare-function agent-repl--async-command "agent-repl-core" (label dir command callback &optional input))
;; `agent-repl--config-file' is defined by config.el at the module root,
;; which is the loader rather than a lisp/ source.
(defvar agent-repl--config-file)
(declare-function agent-repl--send "agent-repl-input" (origin &optional prompt ws force))
(declare-function agent-repl--read-input-buffer "agent-repl-input" (ws))
(declare-function agent-repl-popup-open "agent-repl-popup" (path &optional line))
(declare-function agent-repl-host-register "agent-repl-host" (conn dir on-done &optional workspace on-refused))
(declare-function agent-repl-verbs-register-refusal-sentence "verbs" (dir value))
(declare-function agent-repl-host-request-switch "host" (target trigger &optional name narrow-keys))
(declare-function agent-repl-host-pending-selection "host" ())
(declare-function agent-repl-link-primary "agent-repl-daemon-link" ())
(declare-function agent-repl-verbs-select-minted "agent-repl-verbs"
                  (ref dispatched-at &optional lander))
(declare-function agent-repl-host-editor-switch-count "host" ())
(declare-function agent-repl-verbs--land-on-tab "agent-repl-verbs" (ref why ws))
(declare-function agent-repl-verb-set-backlogged "verbs" (ws backlogged))
(declare-function agent-repl--completing-read-under-ivy "core" (alist entry prompt table))
(declare-function agent-repl-verb-open "agent-repl-verbs" (ref))
(declare-function agent-repl-verb-swap "agent-repl-verbs" (ws target))
(declare-function agent-repl-verb-move "agent-repl-verbs" (ws target))
(declare-function agent-repl-workspace-progress-report "mutation-progress" (kind phase &rest details))
(declare-function agent-repl-verbs--all-rows "agent-repl-verbs" (&optional roster))
(declare-function agent-repl-roster-thread-p "agent-repl-roster" (ws))
(declare-function agent-repl-roster-space-name "agent-repl-roster" (open))
(declare-function agent-repl-roster-space-repository "agent-repl-roster" (lead))
(declare-function agent-repl-roster-tab-order "agent-repl-roster" ())
(declare-function agent-repl-roster-drawn-rows "agent-repl-roster" (&optional roster with-folded))
(declare-function agent-repl-roster-drawn-tab-order "agent-repl-roster" ())
(declare-function agent-repl-roster-family-of "agent-repl-roster" (name &optional roster))
(declare-function agent-repl-roster-numbered-tab "agent-repl-roster" (number))
(declare-function agent-repl-roster-tab-number-of "agent-repl-roster" (name))
(declare-function agent-repl-roster-selection-recency-order "agent-repl-roster" (names &optional instant-fn))
(declare-function agent-repl-roster-selectable-entries "agent-repl-roster" (conn merged-pages))
(declare-function agent-repl-roster-unmerged-entries "agent-repl-roster" ())
(declare-function agent-repl-roster-row-instant-ms "agent-repl-roster" (row field))
(declare-function agent-repl-roster-threads "agent-repl-roster" (&optional roster))
(declare-function agent-repl-roster-thread-row-ws "agent-repl-roster" (row))
(declare-function agent-repl-roster-last-interacted-ms "roster" (ws))
(declare-function agent-repl-verb-show-ref "verbs" (ref))
(declare-function agent-repl-roster-shown-app "agent-repl-roster" (&optional roster))
(declare-function agent-repl-roster-shown-section "agent-repl-roster" (&optional roster))
(declare-function agent-repl-roster-section-key-target "agent-repl-roster"
                  (section number &optional roster))
(declare-function agent-repl-roster-section-last-key-number "agent-repl-roster"
                  (section &optional roster))
(declare-function agent-repl-thread-new "threads" ())
(declare-function agent-repl-roster-last-finished-name "agent-repl-roster" (names))
(declare-function agent-repl-roster-last-turn-ended-ms "agent-repl-roster" (ws))
(declare-function agent-repl-roster-last-started-name "agent-repl-roster" (names))
(declare-function agent-repl-roster-last-turn-started-ms "agent-repl-roster" (ws))
(declare-function agent-repl-roster-row-ref "agent-repl-roster" (row))
(declare-function agent-repl-roster-row-finished-p "agent-repl-roster" (row))
(declare-function agent-repl-roster-row-name "agent-repl-roster" (row))
(declare-function agent-repl-roster-row-name-prefix "agent-repl-roster" (row))
(declare-function agent-repl-roster-row-repository-name "agent-repl-roster" (row))
(declare-function agent-repl-name-prefix-string "agent-repl-status" (prefix &optional height frame))
(declare-function agent-repl-verbs--roster-or-view "agent-repl-verbs" (roster))
(declare-function agent-repl-roster-walk "agent-repl-roster" (roster))
(declare-function agent-repl-roster-ws-repository "agent-repl-roster" (ws))
(declare-function agent-repl-roster-merged-entries-sync "agent-repl-roster"
                  (conn &optional max-pages))
(declare-function agent-repl-verbs--conn "agent-repl-verbs" (&optional ws))
(defvar agent-repl-roster-merged-page-size)
(declare-function agent-repl-roster-repository-of "agent-repl-roster" (id &optional roster))
(declare-function agent-repl-roster-ws-repository-lead "agent-repl-roster" (ws))
(declare-function agent-repl-roster-row-status "agent-repl-roster" (row))
(declare-function agent-repl-roster-row-instant-ms "agent-repl-roster" (row field))
(declare-function agent-repl-roster-row-merged-at "agent-repl-roster" (row))
(declare-function agent-repl-roster-row-finished-by-user-at "agent-repl-roster" (row))
(declare-function agent-repl-roster-row-finished-at "agent-repl-roster" (row))
(declare-function agent-repl-roster-row-finished-by "agent-repl-roster" (row))
(declare-function agent-repl-roster-row-commit-count "agent-repl-roster" (row))
(declare-function agent-repl-roster-row-summary "agent-repl-roster" (row))
(declare-function agent-repl-status-roster-mark "agent-repl-status" (arm &optional glyph))
(declare-function agent-repl-status--glyph-char "agent-repl-status" (name))
(declare-function agent-repl-format-age "core" (at-ms now-ms))
(declare-function magit-current-section "magit-section" ())
(declare-function magit-file-at-point "magit-git" (&optional expand assert))
(declare-function magit-toplevel "magit-git" (&optional directory))
(declare-function magit-section-match "magit-section" (condition &optional section))

;;;; ---- Canned prompt texts ----------------------------------------------

(defcustom agent-repl-branch-diff-spec
  "changes in current branch (git diff $(git merge-base HEAD origin/master))"
  "Change-spec string used for branch-level diff analysis commands."
  :type 'string
  :group 'agent-repl)

(defcustom agent-repl-explain-diff-prompt
  "please explain the changes"
  "Prompt sent to the agent by explain-diff commands."
  :type 'string
  :group 'agent-repl)

(defcustom agent-repl-update-pr-diff-prompt
  "please update the PR description"
  "Prompt sent to the agent by update-pr-diff commands."
  :type 'string
  :group 'agent-repl)

(defcustom agent-repl-update-pr-prompt
  "please update the PR description for the PR corresponding to our branch"
  "Prompt sent to the agent by `agent-repl-update-pr'."
  :type 'string
  :group 'agent-repl)

(defcustom agent-repl-rebase-onto-origin-master-prompt
  "please rebase the current branch onto origin/master (I already ran `git fetch origin` for you), resolving any conflicts as appropriate"
  "Prompt sent to the agent by `agent-repl-rebase-onto-origin-master'."
  :type 'string
  :group 'agent-repl)

(defcustom agent-repl-create-or-update-pr-base-flags
  '("commit" "--patch" "--self-certified" "--add-to-merge-queue" "--rebase")
  "Default flag list for the /create-or-update-pr slash command.
`agent-repl-create-or-update-pr' joins these into the prompt, dropping
any flag whose exclusion symbol appears in its EXCLUDED argument.
The list never holds `--wait-for-merge': the workspace learns the
merge from the daemon's follow of its owned pull request link, and a
skill's background wait would outlive the merge and hold it open."
  :type '(repeat string)
  :group 'agent-repl)

(defcustom agent-repl-run-tests-prompt
  "please run tests, and summarize the issues found and probable causes"
  "Prompt sent to the agent by run-tests commands."
  :type 'string
  :group 'agent-repl)

(defcustom agent-repl-run-lint-prompt
  "please run lint, and address any issues found"
  "Prompt sent to the agent by run-lint commands."
  :type 'string
  :group 'agent-repl)

(defcustom agent-repl-run-all-prompt
  "please run lint and tests, and address any issues found for both"
  "Prompt sent to the agent by run-all commands."
  :type 'string
  :group 'agent-repl)

(defcustom agent-repl-test-quality-prompt
  "please analyze tests to ensure they are following AAA standards for testing. Please be sure to confine your analysis to the specified context (branch, HEAD, uncommitted changes, etc). They should be employing DRY principle for refactoring as well (extract repeated code into helpers, use builder pattern to facilitate test DSL). We should only be testing one thing per test (can extract tests into subtests to ensure this). Ensure that tests are correctly grouped into subtests, and that very similar/redundant suites are merged. We should not be using ANY timing logic in tests. If there is any timing logic found, surface it. It is FINE for potentially hanging tests to become unblocked with ERROR after some amount of time -- we are only concerned with not attempting to ballpark synchronization via time. We should be careful to NOT reduce the production code path coverage of our refactors -- for example, we should avoid removing asserts in the effort to 'only test one thing', and instead prefer adding a new subtest. Please spin up ONE AGENT PER TEST FILE!"
  "Prompt sent to the agent by test-quality commands."
  :type 'string
  :group 'agent-repl)

(defcustom agent-repl-test-coverage-prompt
  "Please be sure to confine your analysis to the specified context (branch, HEAD, uncommitted changes, etc). <<IF AND ONLY IF YOU JUST PRODUCED A LIST OF EDGE CASES>>: write up a plan for producing a unit test that covers each and every one of the edge cases you just enumerated. Each test should cover *precisely* one edge case. Each test file should be worked on by a separate agent. <<IF AND ONLY IF YOU DID NOT -- I REPEAT, NOT -- JUST PRODUCE A LIST OF EDGE CASES IN YOUR LAST RESPONSE MESSAGE>>: please enumerate each and every edge cases introduced or modified by each and every function added or modified."
  "Prompt sent to the agent by test-coverage commands."
  :type 'string
  :group 'agent-repl)

(defcustom agent-repl-diff-analysis-message-template "for the %s, %s"
  "Format string for diff analysis messages.
First %s is the change-spec, second %s is the prompt."
  :type 'string
  :group 'agent-repl)

(defcustom agent-repl-explain-prompt-template "please explain %s"
  "Format string for the explain command prompt.
%s is replaced with the context reference (file:line or file:range)."
  :type 'string
  :group 'agent-repl)

;;;; ---- The one send site every canned prompt uses ------------------------

(defun agent-repl--send-to-agent (text origin)
  "Submit TEXT to the current workspace's agent under ORIGIN.
Goes through the composer pipeline like every other send, so TEXT is
gated, wrapped into a `UserSaid' and submitted with an idempotency key
and this call site's own origin -- a canned prompt is not a privileged
path, it is a prompt whose words the editor happened to compose."
  (let ((ws (agent-repl--ws-current-name)))
    (agent-repl--log ws "elisp.commands.send-to-agent len={len} origin={origin}" :len (length text) :origin (prin1-to-string origin))
    (agent-repl--send origin text ws)))

;;;; ---- File reference helpers --------------------------------------------

(defun agent-repl--buffer-relative-path ()
  "Return the current buffer's file path relative to the workspace root."
  (let ((file (buffer-file-name))
        (ws (agent-repl--ws-current-name)))
    (unless file
      (agent-repl--log ws "elisp.commands.relative-path-refused buffer={buffer}" :buffer (buffer-name))
      (user-error "Buffer %s is not visiting a file" (buffer-name)))
    (let ((rel (file-relative-name (agent-repl--path-canonical file)
                                   (agent-repl--ws-dir ws))))
      (agent-repl--log ws "elisp.commands.relative-path path={path}" :path rel)
      rel)))

(defun agent-repl--format-file-ref ()
  "Return a file:line or file:startline-endline reference string.
With an active region: file:startline-endline, and the mark is
deactivated.  Without one: file:line."
  (let ((rel (agent-repl--buffer-relative-path)))
    (if (use-region-p)
        (let ((start-line (line-number-at-pos (region-beginning)))
              (end-line (line-number-at-pos (region-end))))
          (deactivate-mark)
          (agent-repl--log (agent-repl--ws-current-log-name)
                           "elisp.commands.file-ref branch=region start={start} end={end}"
                           :start start-line :end end-line)
          (format "%s:%d-%d" rel start-line end-line))
      (agent-repl--log (agent-repl--ws-current-log-name)
                       "elisp.commands.file-ref branch=single-line line={line}"
                       :line (line-number-at-pos (point)))
      (format "%s:%d" rel (line-number-at-pos (point))))))

(eval-when-compile
  ;; Register magit-hunk-section's `to-range' slot name with eieio so the
  ;; `eieio-oref' below compiles warning-free without magit on the
  ;; compile-time load path.  Compile-time only; defines nothing at runtime.
  (cl-defstruct (agent-repl--magit-hunk-slot-shim) to-range))

(defun agent-repl--format-magit-hunk-ref ()
  "Format a file reference for the current magit hunk context.
Returns \"file:startline-endline\" from the hunk's to-range."
  (let* ((section (magit-current-section))
         (file (magit-file-at-point))
         (range (eieio-oref section 'to-range))
         (start (car range))
         (len (cadr range))
         (end (+ start len -1))
         (rel (file-relative-name
               (agent-repl--path-canonical (expand-file-name file (magit-toplevel)))
               (agent-repl--ws-dir (agent-repl--ws-current-name))))
         (ref (format "%s:%d-%d" rel start end)))
    (agent-repl--log (agent-repl--ws-current-log-name)
                     "elisp.commands.magit-hunk-ref ref={ref}" :ref ref)
    ref))

(defun agent-repl--context-reference ()
  "Return a context-appropriate file reference string.
In a magit hunk: that hunk's file:startline-endline.  Otherwise
`agent-repl--format-file-ref', which handles region and point alike."
  (if (and (derived-mode-p 'magit-diff-mode 'magit-status-mode 'magit-revision-mode)
           (magit-section-match 'hunk))
      (progn
        (agent-repl--log (agent-repl--ws-current-log-name)
                         "elisp.commands.context-ref branch=magit-hunk")
        (agent-repl--format-magit-hunk-ref))
    (agent-repl--log (agent-repl--ws-current-log-name)
                     "elisp.commands.context-ref branch=standard")
    (agent-repl--format-file-ref)))

;;;; ---- Opening code ------------------------------------------------------

(defun agent-repl-link-code (file start-line &optional _end-line workspace)
  "Open FILE at START-LINE through the ONE shared editor popup.
Entry point for the /agent-repl-runtime skill.  Everything about HOW the
file is shown -- the window the shared popup takes, dired for a
directory -- belongs to `agent-repl-popup-open' and is deliberately not
re-decided here: divergence between the call sites of that subroutine is
a defect, so this site has no display logic of its own.

When WORKSPACE is given the buffer is also registered into that
workspace's perspective, so it is owned by the right perspective rather
than leaking into whichever one happened to be current."
  (let* ((path (expand-file-name file))
         (buf (agent-repl-popup-open path start-line))
         (ws (or workspace (agent-repl--ws-current-name))))
    (when (and workspace buf)
      (when-let ((persp (agent-repl--ws-resolve-persp workspace)))
        (agent-repl--ws-add-buffer buf persp nil)))
    (agent-repl--log ws "elisp.commands.link-code file={file} line={line} workspace={workspace}"
                     :file path :line start-line :workspace (and workspace t))
    buf))

;;;; ---- Diff analysis families --------------------------------------------

(defun agent-repl--send-diff-analysis (change-spec prompt)
  "Submit a diff analysis request.
CHANGE-SPEC describes which changes; PROMPT is the analysis instruction."
  (let ((msg (format agent-repl-diff-analysis-message-template change-spec prompt)))
    (agent-repl--log (agent-repl--ws-current-log-name)
                     "elisp.commands.diff-analysis scope={scope}" :scope change-spec)
    (agent-repl--send-to-agent msg :command-diff-analysis)))

;; The scope tables and the two helpers below are read by
;; `agent-repl--define-diff-commands' AT MACROEXPANSION TIME, so
;; byte-compiling this file requires them at compile time as well as at
;; load time.
(eval-and-compile
  (defconst agent-repl--diff-scopes
    '((worktree    . "unstaged changes (git diff)")
      (staged      . "staged changes (git diff --cached)")
      (uncommitted . "uncommitted changes (git diff HEAD)")
      (head        . "last commit (git show HEAD)")
      (branch      . :use-branch-diff-spec))
    "Alist mapping scope names to their change-spec strings.
  The special value `:use-branch-diff-spec' means use
  `agent-repl-branch-diff-spec'.")

  (defconst agent-repl--diff-scope-labels
    '((worktree    . "unstaged changes")
      (staged      . "staged changes")
      (uncommitted . "all uncommitted changes")
      (head        . "the last commit")
      (branch      . "all changes in the current branch"))
    "Alist mapping scope symbols to human-readable docstring labels.")

  (defconst agent-repl--update-pr-diff-scopes
    '((worktree    . "UNSTAGED changes (git diff). Do not consider staged changes or committed changes.")
      (staged      . "STAGED changes (git diff --cached). Do not consider unstaged changes or committed changes.")
      (uncommitted . "All UNCOMMITTED changes (git diff HEAD). Consider BOTH staged and unstaged changes. Do not consider committed changes.")
      (head        . "last commit (git show HEAD)."))
    "Scope overrides for the update-pr-diff family.
  More explicit than the standard scopes.  The `branch' scope is omitted
  and falls through to the default.")

  (defun agent-repl--resolve-change-spec (scope default-spec scope-overrides)
    "Resolve the change-spec form for SCOPE.
  DEFAULT-SPEC is the value from `agent-repl--diff-scopes'.
  SCOPE-OVERRIDES, when non-nil, names an alist taking precedence.
  Returns a string literal or the symbol `agent-repl-branch-diff-spec'."
    ;; Runs at macroexpansion time, where a standalone byte-compile has not
    ;; loaded core.el -- hence the `fboundp' gates on the logger.
    (let ((override (and scope-overrides (cdr (assq scope (eval scope-overrides))))))
      (cond
       (override
        (when (fboundp 'agent-repl--emit-log-record)
          (agent-repl--log '(:agent-repl-central "project setup and command generation precede workspace ownership") "elisp.commands.change-spec branch=override scope={scope}" :scope scope))
        override)
       ((eq default-spec :use-branch-diff-spec)
        (when (fboundp 'agent-repl--emit-log-record)
          (agent-repl--log '(:agent-repl-central "project setup and command generation precede workspace ownership") "elisp.commands.change-spec branch=branch-spec scope={scope}" :scope scope))
        'agent-repl-branch-diff-spec)
       (t
        (when (fboundp 'agent-repl--emit-log-record)
          (agent-repl--log '(:agent-repl-central "project setup and command generation precede workspace ownership") "elisp.commands.change-spec branch=default scope={scope}" :scope scope))
        default-spec))))

  (defun agent-repl--diff-command-form (scope-entry family doc-verb prompt-var scope-overrides)
    "Build one `defun' form for a diff-analysis command."
    (let* ((scope (car scope-entry))
           (doc-scope (cdr (assq scope agent-repl--diff-scope-labels)))
           (fn-name (intern (format "agent-repl-%s-%s" family scope)))
           (change-spec-form (agent-repl--resolve-change-spec
                              scope (cdr scope-entry) scope-overrides)))
      `(defun ,fn-name ()
         ,(format "%s %s." doc-verb doc-scope)
         (interactive)
         (agent-repl--send-diff-analysis ,change-spec-form ,prompt-var)))))

(defmacro agent-repl--define-diff-commands (family doc-verb prompt-var &optional scope-overrides)
  "Define one diff-analysis command per scope for FAMILY.

Each generated command is named `agent-repl-FAMILY-SCOPE' for SCOPE in
worktree, staged, uncommitted, head and branch.  DOC-VERB is used in
docstrings.  PROMPT-VAR names the prompt variable to pass.
SCOPE-OVERRIDES, when non-nil, names an alist replacing the default
change-spec for specific scopes."
  (declare (indent 2))
  `(progn
     ,@(cl-loop for scope-entry in agent-repl--diff-scopes
                collect (agent-repl--diff-command-form
                         scope-entry family doc-verb prompt-var scope-overrides))))

(agent-repl--define-diff-commands explain-diff "Explain"
  agent-repl-explain-diff-prompt)

(agent-repl--define-diff-commands update-pr-diff "Update the PR description for"
  agent-repl-update-pr-diff-prompt
  agent-repl--update-pr-diff-scopes)

(agent-repl--define-diff-commands run-tests "Run tests for"
  agent-repl-run-tests-prompt)

(agent-repl--define-diff-commands run-lint "Run lint for"
  agent-repl-run-lint-prompt)

(agent-repl--define-diff-commands run-all "Run lint and tests for"
  agent-repl-run-all-prompt)

(agent-repl--define-diff-commands test-quality "Analyze test quality for"
  agent-repl-test-quality-prompt)

(agent-repl--define-diff-commands test-coverage "Analyze test coverage for"
  agent-repl-test-coverage-prompt)

;;;; ---- Explain -----------------------------------------------------------

(defun agent-repl-explain ()
  "Ask the agent to explain the current context.
In a magit hunk: the hunk's file path and line range.  With an active
region: the file path and line range.  Otherwise: file path and line."
  (interactive)
  (let* ((ref (agent-repl--context-reference))
         (msg (format agent-repl-explain-prompt-template ref)))
    (agent-repl--log (agent-repl--ws-current-log-name) "elisp.commands.explain ref={ref}" :ref ref)
    (agent-repl--send-to-agent msg :command-explain-context)))

(defun agent-repl-explain-prompt ()
  "Prompt for a message about the current context, pre-filled with its reference."
  (interactive)
  (let* ((ref (agent-repl--context-reference))
         (msg (read-string "Send to the agent: " ref)))
    (if (and msg (not (string-empty-p msg)))
        (progn
          (agent-repl--log (agent-repl--ws-current-log-name)
                           "elisp.commands.explain-prompt len={len}" :len (length msg))
          (agent-repl--send-to-agent msg :command-explain-prompt))
      (agent-repl--log (agent-repl--ws-current-log-name)
                       "elisp.commands.explain-prompt-empty -- nothing sent"))))

;;;; ---- PR and rebase -----------------------------------------------------

(defun agent-repl-update-pr ()
  "Ask the agent to update the PR description for the current branch."
  (interactive)
  (agent-repl--log (agent-repl--ws-current-log-name) "elisp.commands.update-pr")
  (agent-repl--send-to-agent agent-repl-update-pr-prompt :command-update-pr))

(defun agent-repl--rebase-onto-origin-master-callback (ws ok output)
  "Process the `git fetch origin' result and ask the agent to rebase.
On failure the agent dispatch is SKIPPED and the git error is surfaced:
rebasing against a stale `origin/master' would silently do the wrong
thing, which is worse than not rebasing."
  (agent-repl--log ws "elisp.commands.rebase-fetch ok={ok} output={output}" :ok ok :output output)
  (if ok
      (progn
        (agent-repl--info ws "elisp.commands.rebase-fetch-complete ws={ws}" :ws ws)
        (agent-repl--send-to-agent agent-repl-rebase-onto-origin-master-prompt
                                   :command-rebase))
    (agent-repl--warn ws "elisp.commands.rebase-fetch-failed ws={ws} output={output}" :ws ws :output output)))

(defun agent-repl-rebase-onto-origin-master ()
  "Fetch origin, then ask the agent to rebase onto origin/master."
  (interactive)
  (let* ((ws (agent-repl--ws-current-name))
         (project-dir (agent-repl--ws-dir ws)))
    (agent-repl--info ws "elisp.commands.rebase-fetch-start ws={ws} dir={dir}" :ws ws :dir project-dir)
    (agent-repl--async-git
     "rebase-fetch" project-dir '("fetch" "origin")
     (lambda (ok output)
       (agent-repl--rebase-onto-origin-master-callback ws ok output)))))

;;;; ---- Release push --------------------------------------------------------
;;
;; Every push of master is a release: `bin/push-release.sh' tags master's tip
;; release-<version> and pushes both in one atomic push, which is the only
;; push the repository's pre-push hook accepts.  It pushes the repository
;; this module is loaded from, whichever workspace is shown.

(defconst agent-repl--push-release-log-scope
  '(:agent-repl-central "a release push is of the module's repository, not a workspace")
  "The log scope of a release push.")

(defun agent-repl--push-release-callback (ok output)
  "Report the release push's outcome: OK non-nil on success, OUTPUT its text.
The last line of OUTPUT is the script's own verdict, so it is what the
echo area shows either way.  A script killed before it printed has none."
  (let ((verdict (or (car (last (split-string output "\n" t)))
                     "the script printed nothing")))
    (if ok
        (progn
          (agent-repl--info agent-repl--push-release-log-scope
                            "elisp.commands.push-release-complete output={output}" :output (prin1-to-string output))
          (message "agent-repl: %s" verdict))
      (agent-repl--error agent-repl--push-release-log-scope
                         "elisp.commands.push-release-failed output={output}" :output (prin1-to-string output))
      (message "agent-repl: release push failed: %s" verdict))))

(defun agent-repl-push-release ()
  "Push master to origin as a release, with `bin/push-release.sh'."
  (interactive)
  (let* ((dir (file-name-directory agent-repl--config-file))
         (script (expand-file-name "bin/push-release.sh" dir)))
    (agent-repl--info agent-repl--push-release-log-scope
                      "elisp.commands.push-release-start script={script}" :script script)
    (message "agent-repl: pushing master to origin as a release...")
    (agent-repl--async-command "push-release" dir (list script)
                               #'agent-repl--push-release-callback)))

(defun agent-repl--exclusion-symbol-to-flag (sym &optional ws)
  "Convert exclusion SYM to the corresponding flag.
E.g. \\='no-self-certified becomes \"--self-certified\"."
  (let ((name (symbol-name sym)))
    (unless (string-prefix-p "no-" name)
      (agent-repl--log ws "elisp.commands.exclusion-invalid sym={sym}" :sym (prin1-to-string sym))
      (error "agent-repl: exclusion symbol must start with `no-': %S" sym))
    (let ((flag (concat "--" (substring name 3))))
      (agent-repl--log ws "elisp.commands.exclusion sym={sym} flag={flag}" :sym (prin1-to-string sym) :flag flag)
      flag)))

(defun agent-repl--build-create-or-update-pr-prompt (excluded &optional ws)
  "Build the /create-or-update-pr prompt, omitting flags for EXCLUDED.
EXCLUDED is a list of `no-FLAG' symbols.  Each must name a flag actually
in `agent-repl-create-or-update-pr-base-flags', or this errors: an
exclusion that matches nothing is a typo that would otherwise silently
send the flag it meant to drop."
  (let ((excluded-flags
         (mapcar (lambda (sym)
                   (let ((flag (agent-repl--exclusion-symbol-to-flag sym ws)))
                     (unless (member flag agent-repl-create-or-update-pr-base-flags)
                       (agent-repl--log ws "elisp.commands.exclusion-unknown sym={sym} flag={flag}"
                                        :sym (prin1-to-string sym) :flag flag)
                       (error "agent-repl: %S excludes %s, not in base flags" sym flag))
                     flag))
                 excluded)))
    (let ((prompt (string-join
                   (cons "/create-or-update-pr"
                         (cl-remove-if (lambda (f) (member f excluded-flags))
                                       agent-repl-create-or-update-pr-base-flags))
                   " ")))
      (agent-repl--log ws "elisp.commands.pr-prompt excluded={excluded} prompt={prompt}" :excluded (prin1-to-string excluded) :prompt prompt)
      prompt)))

(defun agent-repl-create-or-update-pr (&optional excluded)
  "Send /create-or-update-pr, with any EXCLUDED flags dropped.
The composer's current text, when non-empty, is prepended as a prefix;
the composer is then left to the send pipeline, which clears it only once
the daemon accepts the submission."
  (interactive)
  (let* ((ws (agent-repl--ws-current-name))
         (base (agent-repl--build-create-or-update-pr-prompt excluded ws))
         (raw-prefix (agent-repl--read-input-buffer ws))
         (prefix (and raw-prefix (string-trim-right raw-prefix)))
         (has-prefix (and prefix (not (string-empty-p prefix))))
         (prompt (if has-prefix (concat prefix " " base) base)))
    (agent-repl--log ws "elisp.commands.create-or-update-pr prefix-len={prefix_len}"
                     :prefix_len (length (or prefix "")))
    (agent-repl--send-to-agent prompt :command-create-or-update-pr)))

(defun agent-repl-create-or-update-pr-no-self-certified ()
  "Send /create-or-update-pr without --self-certified."
  (interactive)
  (agent-repl-create-or-update-pr '(no-self-certified)))

(defun agent-repl-create-or-update-pr-paste (&optional excluded)
  "Insert the /create-or-update-pr prompt at point instead of sending it.
Wrapped in backticks for inline-code rendering.  No workspace state is
touched and the agent is not contacted."
  (interactive)
  (let* ((ws (agent-repl--ws-current-name))
         (prompt (agent-repl--build-create-or-update-pr-prompt excluded ws)))
    (agent-repl--log ws "elisp.commands.pr-paste prompt={prompt}" :prompt prompt)
    (insert "`" prompt "`")))

(defun agent-repl-create-or-update-pr-no-self-certified-paste ()
  "Insert the /create-or-update-pr prompt (no --self-certified) at point."
  (interactive)
  (agent-repl-create-or-update-pr-paste '(no-self-certified)))

;;;; ---- Copying -----------------------------------------------------------

(defun agent-repl-copy-reference ()
  "Copy the current file and line reference to the clipboard."
  (interactive)
  (let ((ref (agent-repl--format-file-ref)))
    (kill-new ref)
    (agent-repl--log (agent-repl--ws-current-log-name)
                     "elisp.commands.copy-reference ref={ref}" :ref ref)
    (message "Copied: %s" ref)))

(defun agent-repl-copy-workspace-name ()
  "Copy the current workspace's name to the kill ring and system clipboard."
  (interactive)
  (let ((ws (agent-repl--ws-current-name)))
    (unless ws
      (user-error "No current workspace to copy the name of"))
    (kill-new ws)
    (agent-repl--log ws "elisp.commands.copy-workspace-name ws={ws}" :ws ws)
    (message "Copied workspace name: %s" ws)))

;;;; ---- The most-recent-file cache ---------------------------------------

(defvar recentf-list)
(defvar agent-repl-ws-state-icon-default)
(defvar agent-repl-status-dot-glyph)
(defvar agent-repl-status-color-table)
(defvar agent-repl-status-vendor-wait-arms)

(defun agent-repl--record-last-file-visit ()
  "Cache the visited file as `:last-file' on the current workspace.
Called from `find-file-hook'; a no-op when the buffer has no file, when
there is no registered current workspace, or when the file is outside the
workspace's directory.  Keeps the cache fresh at zero per-switch cost so
`agent-repl--most-recent-project-file' can answer from a plist lookup
instead of a linear scan."
  (when-let* ((file buffer-file-name)
              (ws (agent-repl--ws-current-name))
              ((agent-repl--ws-known-p ws))
              (project-dir (ignore-errors (agent-repl--ws-dir ws)))
              ((file-in-directory-p file project-dir)))
    (agent-repl--ws-put ws :last-file file)))

(add-hook 'find-file-hook #'agent-repl--record-last-file-visit)

(defun agent-repl--most-recent-project-file (project-root)
  "Return the most-recently-accessed file under PROJECT-ROOT, or nil.
Uses `file-in-directory-p' rather than `string-prefix-p': the latter
would mis-match `/p/foo' against a file under `/p/foo-bar/' because the
prefix is not terminated at a separator.

Prefers the `:last-file' plist cache, falling back to scanning
`recentf-list'.  Callers must still verify the path exists -- both
sources lag filesystem deletions."
  (when project-root
    (or
     (when-let* ((ws (agent-repl--ws-name-for-dir project-root))
                 (cached (agent-repl--ws-get ws :last-file))
                 ((file-exists-p cached)))
       cached)
     (seq-find (lambda (file)
                 (and (file-exists-p file)
                      (file-in-directory-p file project-root)))
               (bound-and-true-p recentf-list)))))

;;;; ---- Onboarding a directory -------------------------------------------

(defun agent-repl-add-project-workspace (&optional dir)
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
the daemon had not accepted yet, so `agent-repl-switch-to-project\' found
no workspace at it, armed no landing panels, and Doom\'s empty-project
fallback put MAGIT STATUS in the main area instead of the new
workspace\'s own panel.  The minted ref is handed to
`agent-repl-verbs-select-minted\' -- the same landing
`CreateWorkspaceSuccess\' takes -- so the two verbs stand on a workspace
they just made through ONE mechanism.  A register the daemon REFUSED
moves the user nowhere: there is no workspace to come up on."
  (interactive (list (read-directory-name "Add project directory: " nil nil t)))
  (let ((canonical (file-name-as-directory (expand-file-name dir)))
        ;; The gesture's moment: a switch in Emacs after it withdraws the landing.
        (dispatched-at (agent-repl-host-editor-switch-count)))
    (unless (file-directory-p canonical)
      (user-error "agent-repl: %s is not a directory" canonical))
    (agent-repl--info '(:agent-repl-central "project setup and command generation precede workspace ownership") "elisp.commands.add-project dir={dir}" :dir canonical)
    (agent-repl--ws-register-project canonical)
    ;; THE GESTURE LEAVES A MARK IMMEDIATELY, like every other way of putting
    ;; a workspace on the roster: the register round-trips to the daemon, and
    ;; a directory that takes a moment to accept used to look like a keypress
    ;; that went nowhere.
    (agent-repl-workspace-progress-report :register :requested canonical)
    (agent-repl-host-register
     (agent-repl-link-primary) canonical
     (lambda (ref)
       (if ref
           (progn
             (agent-repl--info '(:agent-repl-central "project setup and command generation precede workspace ownership") "elisp.commands.add-project-registered dir={dir} id={id}"
                               :dir canonical :id (plist-get ref :id))
             ;; A REGISTERED DIRECTORY COMES UP ON ITS PANELS like every
             ;; other way of opening a workspace (owner ruling,
             ;; 2026-09-13, item 6); the roster row is where that happens,
             ;; so the reason is left for it here.
             (agent-repl--panels-note-arrival-reason
              (plist-get ref :id) "registered")
             (agent-repl-workspace-progress-report :register :completed canonical)
             (agent-repl-verbs-select-minted ref dispatched-at))
         ;; A REGISTER THAT DID NOT LAND IS SAID OUT LOUD.  It only ever
         ;; reached the log before, so a refused or unanswered register was
         ;; indistinguishable from one that worked and simply did not move
         ;; the user -- the exact ambiguity this whole ladder is against.
         (agent-repl--warn '(:agent-repl-central "project setup and command generation precede workspace ownership") "elisp.commands.add-project-not-registered dir={dir}"
                           :dir canonical)
         (agent-repl-workspace-progress-report
          :register :failed (format "the daemon did not register %s" canonical))))
     nil
     ;; A REFUSAL IS THE DAEMON'S ANSWER, and it is said in its own words: a
     ;; temporary folder, or a directory that is not a git worktree, names
     ;; the directory and why (owner ruling, 2026-10-06).
     (lambda (refusal)
       (agent-repl-workspace-progress-report
        :register :failed (agent-repl-verbs-register-refusal-sentence canonical refusal))))))

;;;; ---- Workspace navigation ---------------------------------------------

(defun agent-repl--switch-project-arm-panels (project)
  "Arm the workspace at PROJECT so this switch lands on ITS OWN panel.

A WORKSPACE YOU ARE ABOUT TO STAND ON MUST SHOW ITSELF.  The gui
frontend pre-creates a workspace's page without displaying it
\(`agent-repl--gui-boot'), so the view arrives only when the
`:pending-show-panels' drain shows it on arrival
\(`agent-repl--drain-pending-show-panels').  Nothing armed that flag on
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
  (let ((ws (agent-repl--ws-name-for-dir project))
        (current (ignore-errors (agent-repl--ws-current-name))))
    (cond
     ((null ws)
      (agent-repl--log (agent-repl--ws-current-log-name)
                       "switch-project-arm-panels: path={path} branch=not-a-workspace" :path project))
     ((equal ws current)
      (agent-repl--log ws "switch-project-arm-panels: ws={ws} branch=already-current" :ws ws))
     (t
      (agent-repl--arm-landing-panels ws)))))

(defconst agent-repl--switch-state-labels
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
so in its place instead (`agent-repl--switch-state-label'), and the word
\"merged\" takes the merge purple every other surface paints a merge in.")

(defconst agent-repl--switch-recent-limit 25
  "How many workspaces of each RECENT kind `SPC p p' offers.
The most recently MERGED and the ones the USER most recently finished,
this many of each (owner request, 2026-10-14): enough to reach
yesterday's work, few enough that the list stays a list of what is
current.  `SPC p P' offers every known workspace regardless.")

(defconst agent-repl--switch-finished-window-ms (* 3 24 60 60 1000)
  "How long `SPC p p' offers a workspace after it finished, in ms.
Three days whoever finished it (owner request, 2026-11-17), so a workspace an
agent or the daemon finished is reachable while it is still recent work.
A workspace a merge finished is offered for
`agent-repl--switch-merged-window-ms' instead.")

(defconst agent-repl--switch-merged-window-ms (* 24 60 60 1000)
  "How long `SPC p p' offers a workspace after a merge finished it, in ms.
One day (owner request, 2026-11-17).")

(defconst agent-repl--switch-backlogged-glyph "◌"
  "The mark a BACKLOGGED workspace draws in the switcher in place of its dot.
A dotted ring: the workspace is there but kept out of sight.  It is inked
with the row's status color, so the switcher still says what the sidebar
says about the workspace's status.")

(defconst agent-repl--switch-repository-glyph "◆"
  "The mark a REPOSITORY'S LEAD draws in the switcher in place of its dot.
The lead is offered as its repository (owner ruling B3): under its
space's name, this mark beside it.  Drawn the way the backlogged mark is
\(`agent-repl--switch-backlogged-glyph'), inked with the row's status
color, so the switcher still says the workspace's status.")

(defun agent-repl--switch-space-kind (entry)
  "Return the kind arm of the space ENTRY's workspace leads, or nil.
`:repository', `:subsection', `:one-shots' or `:merge-queue', read off the
open row's space decoration (`frontend.v1.RosterOpenRow.space'); nil for a
workspace that leads no space."
  (plist-get (plist-get (plist-get entry :space) :kind) :arm))

(defun agent-repl--switch-entry-name (row space ref id)
  "Return the name the switcher offers ROW under.
A row that leads a SPACE is offered under the space's name, never its own
(owner ruling B3: a lead is its space to the user); every other row under
its own name, else REF's directory, else ID."
  (or (and space (agent-repl-roster-space-name (list :space space)))
      (agent-repl-roster-row-name row)
      (plist-get ref :dir)
      id))

(defun agent-repl--switch-merged-pages (all)
  "Return how many merged pages the switcher reads: nil (every page) when ALL.
`SPC p p' offers the `agent-repl--switch-recent-limit' most recently
merged, so it reads just the pages that hold them; `SPC p P' offers every
known workspace, so it reads every page until the last."
  (unless all
    (ceiling agent-repl--switch-recent-limit agent-repl-roster-merged-page-size)))

(defun agent-repl--switch-candidates (&optional all)
  "Return every KNOWN workspace the `SPC p p' switcher can land on.
THE SWITCHER IS NOT LIMITED TO VISIBLE WORKSPACES: it is the way to
select one that is not visible (one a fold hides, a backlogged one) or
not even open (a finished or merged one).  Selecting it gives it its
allocations while it is selected (webapp/src/sidebar/AGENTS.md).
With ALL non-nil, every merged workspace is among them; otherwise only
the merged pages `SPC p p' can offer from (`agent-repl--switch-merged-pages').

THE DAEMON'S ROSTER IS THE SOURCE OF WHAT EXISTS, so it is the source
here (owner ruling, 2026-09-20).  The switcher used to complete over
`agent-repl--live-ws-names' -- an entry in Emacs's own registry with no
`:killed-at' tombstone -- which is the set of workspaces that happen to
have a PERSPECTIVE IN THIS EMACS right now.  Three kinds of workspace
are real and were unreachable through it: one that was finished,
one the daemon knows that this Emacs has not reconciled yet (a
just-registered repo whose landing is still pending), and one with no
local perspective yet for any other reason.

A MERGED WORKSPACE IS IN NO ROSTER STREAM: its entries come from the
merged pages (`agent-repl-roster-merged-entries-sync'), most recently
merged first, after the streams\=' walk.  A page that cannot be read is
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
          `:backlog', `:finished' (`agent-repl-roster-walk') or `:merged'
          (a merged page), nil without a row
  :space  the space the row's workspace leads, nil for every other row:
          a lead is offered under its space's name
          (`agent-repl--switch-entry-name')

A LIVE LOCAL WORKSPACE THE ROSTER DOES NOT CARRY IS STILL OFFERED: the
roster push and the registry are reconciled asynchronously, and the
switcher must never drop a workspace the user is standing in because a
push is in flight.  Pseudo perspectives stay out -- `main' and `none'
are persp-mode's, not workspaces -- and `agent-repl--live-ws-names'
excludes them at its source."
  (let ((entries nil)
        (claimed nil))
    (dolist (walked (append (agent-repl-roster-walk
                             (agent-repl-verbs--roster-or-view nil))
                            (agent-repl-roster-merged-entries-sync
                             (agent-repl-verbs--conn)
                             (agent-repl--switch-merged-pages all))))
      (let* ((row (plist-get walked :row))
             (ref (agent-repl-roster-row-ref row))
             (id (plist-get ref :id)))
        (when id
          (let ((ws (agent-repl--ws-by-ref-id id)))
            (when ws (push ws claimed))
            (push (list :name (agent-repl--switch-entry-name
                               row (plist-get walked :space) ref id)
                        :dir (plist-get ref :dir)
                        :ref ref
                        :ws ws
                        :state (cond (ws :open)
                                     ((agent-repl-roster-row-finished-p row) :finished)
                                     (t :not-here))
                        :row row
                        :section (plist-get walked :section)
                        :space (plist-get walked :space))
                  entries)))))
    (dolist (ws (agent-repl--live-ws-names))
      ;; A zettel chat thread's workspace (`chat/ID') is live here but is no
      ;; project: the thread commands reach it, never this switcher.
      (unless (or (member ws claimed) (agent-repl-roster-thread-p ws))
        (push (list :name ws
                    :dir (agent-repl--ws-get ws :project-dir)
                    :ref (agent-repl--ws-get ws :ref)
                    :ws ws
                    :state :open
                    :row nil
                    :section nil)
              entries)))
    (nreverse entries)))

(defun agent-repl--switch-display-alist (entries)
  "Return ENTRIES as an alist of (DISPLAY . ENTRY), in order.

A DISPLAY STRING MUST BE UNIQUE, because `completing-read' answers with
one and nothing else: NAMES COLLIDE ACROSS REPOS, and two rows sharing a
name would make the second unreachable -- `assoc' would hand back the
first every time.  A colliding name is qualified by its directory, which
is the one thing that cannot collide; a name that is already unique is
left alone rather than qualified for the sake of uniformity.  Everything
else a line shows rides beside the string, in its affixes
\(`agent-repl--switch-affixation'), so it never makes two names differ.

THE REPOSITORY AND THE SUMMARY ARE SEARCHABLE: a workspace's repository
and summary ride in its string, invisible (`agent-repl--switch-candidate'),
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
         (cons (agent-repl--switch-candidate base entry) entry)))
     entries)))

(defun agent-repl--switch-candidate (base entry)
  "Return ENTRY's candidate string, displayed as BASE.
ENTRY's repository (`agent-repl-roster-row-repository-name') and summary
\(`agent-repl-roster-row-summary') follow BASE as INVISIBLE text, in that
order, so completion matches against them while the line draws each in
its own column (`agent-repl--switch-repository',
`agent-repl--switch-summary').  A workspace stating neither is BASE
alone.  Neither ever makes two strings differ that BASE did not: BASE
is already unique."
  (let* ((row (plist-get entry :row))
         (hidden (mapconcat (lambda (text) (concat " " text))
                            (delq nil (list (agent-repl-roster-row-repository-name row)
                                            (agent-repl-roster-row-summary row)))
                            "")))
    (concat base (propertize hidden 'invisible t))))

(defun agent-repl--switch-visible-name (candidate)
  "Return the part of CANDIDATE a line draws as the name.
Everything up to the invisible repository and summary
`agent-repl--switch-candidate' appends, or the whole of CANDIDATE when
it carries neither."
  (substring candidate 0 (or (text-property-any 0 (length candidate) 'invisible t candidate)
                             (length candidate))))


(defun agent-repl--switch-entry-invariant-failed (operation entry missing)
  "Fail hard: switcher ENTRY lacks MISSING, which OPERATION ranks by.
Records the violation through the canonical error log at the central
sink, naming OPERATION, the entry and what it lacks, then signals.
The one way a switcher ranking reports an entry that breaks its
invariant."
  (agent-repl--error '(:agent-repl-central "the workspace switcher reads the whole roster")
                     "elisp.commands.{operation}: name={name} has no {missing}"
                     :operation operation :name (plist-get entry :name) :missing missing)
  (error "agent-repl: switcher entry %s has no %s" (plist-get entry :name) missing))

(defun agent-repl--switch-most-recent (entries instant)
  "Return the `agent-repl--switch-recent-limit' ENTRIES latest by INSTANT.
INSTANT answers an entry's epoch-ms instant; newest first.  Every entry
handed here states one -- a merged row states when it landed, and a
user-finished row when it finished, by construction of the lists -- so
an entry without one is a violated invariant and fails hard."
  (dolist (entry entries)
    (unless (funcall instant entry)
      (agent-repl--switch-entry-invariant-failed
       "switch-most-recent" entry "instant to rank by")))
    (seq-take (sort (copy-sequence entries)
                    (lambda (a b) (> (funcall instant a) (funcall instant b))))
              agent-repl--switch-recent-limit))

(defun agent-repl--switch-selected-ms (entry)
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
      (or (agent-repl-roster-row-instant-ms row :last-selected) 0))))

(defun agent-repl--switch-by-recency (entries)
  "Return ENTRIES most recently selected first (`agent-repl--switch-selected-ms').
THE SWITCHER'S ONE ORDER (owner request, 2026-11-11): the workspace
selected most recently, by any means, is at the top, whichever section it
sits in.  Ties, such as workspaces never selected, keep ENTRIES' own
order: `sort' is stable."
  (sort (copy-sequence entries)
        (lambda (a b) (> (agent-repl--switch-selected-ms a)
                         (agent-repl--switch-selected-ms b)))))

(defun agent-repl--switch-finished-recently-p (row now-ms)
  "Return non-nil when ROW finished recently enough for `SPC p p' at NOW-MS.
A merged row, or one a merge finished, within
`agent-repl--switch-merged-window-ms' of its merge or finish; any other
finished row within
`agent-repl--switch-finished-window-ms' of its finish.  A finish that
predates the daemon's record states no instant, and is never recent."
  (let ((merged-at (agent-repl-roster-row-merged-at row)))
    (if merged-at
        (< (- now-ms merged-at) agent-repl--switch-merged-window-ms)
      (let ((finished-at (agent-repl-roster-row-finished-at row)))
        (and finished-at
             (< (- now-ms finished-at)
                (if (eq (agent-repl-roster-row-finished-by row) :merge)
                    agent-repl--switch-merged-window-ms
                  agent-repl--switch-finished-window-ms)))))))

(defun agent-repl--switch-curated (entries now-ms)
  "Return the ENTRIES `SPC p p' offers, read at NOW-MS.

THE WORKSPACES THAT ARE CURRENT, AND THE RECENT ONES (owner request,
2026-10-14): every open workspace, every backlogged one, every one finished
recently (`agent-repl--switch-finished-recently-p': three days after any
finish, one after a merge, owner request 2026-11-17), and beyond those the
`agent-repl--switch-recent-limit' most recently MERGED, and as many of the
ones the USER most recently finished -- by their own gesture, which the
daemon's finish record says (`RosterRowFinish').  An older workspace the
daemon, an agent or a merge finished is left to `SPC p P', and so is one
whose finish predates that record: nothing says when it finished.

A live local workspace with no roster row yet is open by construction --
a tab is standing for it here -- and is never dropped.

The order they are offered in is `agent-repl--switch-by-recency''s, applied
by the caller."
  (let (open backlogged recent merged finished)
    (dolist (entry entries)
      (let ((row (plist-get entry :row)))
        (pcase (plist-get entry :section)
          (:backlog (push entry backlogged))
          (:merged (if (agent-repl--switch-finished-recently-p row now-ms)
                       (push entry recent)
                     (push entry merged)))
          (_ (cond
              ((or (null row) (not (agent-repl-roster-row-finished-p row)))
               (push entry open))
              ((agent-repl--switch-finished-recently-p row now-ms)
               (push entry recent))
              ((agent-repl-roster-row-finished-by-user-at row)
               (push entry finished)))))))
    (append (nreverse open)
            (nreverse backlogged)
            (nreverse recent)
            (agent-repl--switch-most-recent
             (nreverse merged)
             (lambda (entry) (agent-repl-roster-row-merged-at (plist-get entry :row))))
            (agent-repl--switch-most-recent
             (nreverse finished)
             (lambda (entry) (agent-repl-roster-row-finished-by-user-at (plist-get entry :row)))))))

(defun agent-repl--switch-repository-main (alist ws)
  "Return ALIST's display name for WS's repository's main workspace, or nil.
ALIST is `agent-repl--switch-display-alist''s.  THE MAIN WORKSPACE IS THE
REPOSITORY'S LEAD, the entry whose space is that repository's
\(`frontend.v1.RosterOpenRowSpaceRepository.key'), read off the space
decoration and never off a directory; the repository is the roster space
holding WS (`agent-repl-roster-ws-repository').  Nil when WS is no
workspace (a persp-mode placeholder), when no roster space holds it yet,
or when ALIST does not offer that repository's lead."
  (let ((repository (agent-repl-roster-ws-repository ws)))
    (and repository
         (car (seq-find (lambda (cell)
                          (let ((entry (cdr cell)))
                            (and (eq (agent-repl--switch-space-kind entry) :repository)
                                 (equal (agent-repl-roster-space-repository (cdr cell))
                                        repository))))
                        alist)))))

(defconst agent-repl--switch-ranked-logged 17
  "How many of a read's top ranked candidates `agent-repl--switch-rank' logs.
Doom's ivy window draws 17 lines (`ivy-height'), so the logged top is
what the reader saw.")

(defun agent-repl--switch-hoist-main (candidates main)
  "Return CANDIDATES with MAIN first when it is among them, else as given.
THE CURRENT REPOSITORY'S MAIN WORKSPACE TOPS THE MATCHES (owner request,
2026-10-30): typing \"main\" matches every repository's main workspace,
and the one wanted is almost always the current repository's.  Every
other candidate keeps its order."
  (if (and main (member main candidates))
      (cons (car (member main candidates)) (remove main candidates))
    candidates))

(defun agent-repl--switch-name-holds-substring-p (input name)
  "Return non-nil when visible NAME holds INPUT as a substring.
The default completion UI's styles all match at least a substring, so a
substring is what tells a name match there from a repository or summary
match.  Case folds as `completion-ignore-case' says."
  (let ((case-fold-search completion-ignore-case))
    (string-match-p (regexp-quote input) name)))

(defun agent-repl--switch-name-holds-words-p (input name)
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

(defun agent-repl--switch-rank (candidates input main name-matches-p)
  "Return CANDIDATES, narrowed by INPUT, in the switcher's ranked order.
A CANDIDATE WHOSE VISIBLE NAME MATCHES INPUT RANKS ABOVE ONE THAT
MATCHES ONLY THROUGH ITS INVISIBLE REPOSITORY OR SUMMARY TEXT
\(`agent-repl--switch-candidate'): typing a repository's name matches
every one of its workspaces, and the one wanted is the one named so
\(owner report, 2026-11-30: \"doom\" buried `main (doom)' among 120
matches).  NAME-MATCHES-P, called with INPUT and a visible name
\(`agent-repl--switch-visible-name'), matches the way the reading UI's
completion style does.  Within each group the order stays: MAIN first
\(`agent-repl--switch-hoist-main'), then recency.  An empty INPUT
leaves CANDIDATES as given.

The ONE ranking both sort paths share (`agent-repl--switch-table',
`agent-repl--switch-ivy-sort'), so the two UIs cannot drift.  Each
ranking logs the read's narrowed top candidates at debug."
  (if (string-empty-p input)
      candidates
    (let (named other)
      (dolist (candidate (agent-repl--switch-hoist-main candidates main))
        (if (funcall name-matches-p input (agent-repl--switch-visible-name candidate))
            (push candidate named)
          (push candidate other)))
      (let ((ranked (nconc (nreverse named) (nreverse other))))
        (agent-repl--log (agent-repl--ws-current-log-name)
                         "elisp.commands.switch-ranked input={input} matches={matches} name_matches={name_matches} main={main} top={top}"
                         :input input :matches (length ranked)
                         :name_matches (- (length ranked) (length other)) :main main
                         :top (mapconcat #'agent-repl--switch-visible-name
                                         (seq-take ranked agent-repl--switch-ranked-logged)
                                         ", "))
        ranked))))

;;;; ---- The switcher's columns ---------------------------------------------

(defun agent-repl--switch-mark (entry)
  "Return the mark ENTRY's line opens with: its status as the sidebar shows it.
A finished or merged workspace is the sidebar's grey dot; a backlogged one
draws `agent-repl--switch-backlogged-glyph' in its status color, a
repository's lead `agent-repl--switch-repository-glyph'; every other
row draws the sidebar's own mark for its status arm
\(`agent-repl-status-roster-mark').  A live local workspace no roster push
carries yet has no status to show, and draws the default glyph, grey."
  (let ((row (plist-get entry :row)))
    (cond
     ((null row)
      (propertize agent-repl-ws-state-icon-default 'face 'shadow))
     ((or (eq (plist-get entry :section) :merged)
          (agent-repl-roster-row-finished-p row))
      (propertize (agent-repl-status--glyph-char agent-repl-status-dot-glyph)
                  'face 'shadow))
     ((eq (plist-get entry :section) :backlog)
      (agent-repl-status-roster-mark (agent-repl-roster-row-status row)
                                     agent-repl--switch-backlogged-glyph))
     ((eq (agent-repl--switch-space-kind entry) :repository)
      (agent-repl-status-roster-mark (agent-repl-roster-row-status row)
                                     agent-repl--switch-repository-glyph))
     (t
      (agent-repl-status-roster-mark (agent-repl-roster-row-status row))))))

(defun agent-repl--switch-state-label (entry)
  "Return the state column's word for ENTRY.
Where the workspace sits outranks how it would open: a backlogged or merged
workspace says so, and every other says `agent-repl--switch-state-labels'.
\"merged\" is drawn in `agent-repl--color-merging-purple', the one color
every surface paints a merge in."
  (pcase (plist-get entry :section)
    (:backlog "backlogged")
    (:merged (propertize "merged" 'face
                         (list :foreground agent-repl--color-merging-purple)))
    (_ (alist-get (plist-get entry :state) agent-repl--switch-state-labels ""))))

(defun agent-repl--switch-turn-age (entry now-ms)
  "Return how long ago ENTRY's last turn ended, read at NOW-MS.
The daemon's durable instant (`RosterRowLastTurnEnded'), drawn in the
one age format (`agent-repl-format-age').  A workspace none of whose
turns has ended says so rather than showing an age."
  (let ((at (agent-repl-roster-row-instant-ms (plist-get entry :row) :last-turn-ended)))
    (if at (agent-repl-format-age at now-ms) "no turn yet")))

(defun agent-repl--switch-commits (entry)
  "Return the commit column for ENTRY: its branch's commits past the merge-base.
Empty when the daemon states no count; zero is a real count and says so."
  (let ((count (agent-repl-roster-row-commit-count (plist-get entry :row))))
    (cond ((null count) "")
          ((= count 1) "1 commit")
          (t (format "%d commits" count)))))

(defun agent-repl--switch-summary (entry)
  "Return the summary column for ENTRY: its summary, purple, or empty.
The workspace's generated summary, the text the topbar draws over its
name, in `agent-repl--color-merging-purple' -- the tool title's purple
the topbar draws it in (render-colors.json)."
  (let ((summary (agent-repl-roster-row-summary (plist-get entry :row))))
    (if summary
        (propertize summary 'face (list :foreground agent-repl--color-merging-purple))
      "")))

(defun agent-repl--switch-repository (entry)
  "Return the repository column for ENTRY: its repository's name, or empty.
The name its repository section is headed with
\(`agent-repl-roster-row-repository-name'); empty for a row stating none
and for a live local workspace no roster push carries yet."
  (or (agent-repl-roster-row-repository-name (plist-get entry :row)) ""))

(defun agent-repl--switch-affixation (alist now-ms)
  "Return the `affixation-function' for the switcher over ALIST, read at NOW-MS.
ALIST is `agent-repl--switch-display-alist''s.  Each line is its status
mark, the name, and five columns aligned past the longest name: its
repository (`agent-repl--switch-repository', padded to the widest one
offered), the state, how long ago its last turn ended, how many commits
its branch holds past its merge-base, and its summary
\(`agent-repl--switch-summary').
The name is the candidate's visible part (`agent-repl--switch-visible-name'),
after the marks the daemon puts before it (`agent-repl--switch-name-prefix'),
which ride the affixation's prefix so the candidate stays the name alone;
the columns align past the widest prefix and name together.  The columns
take `completions-annotations' beneath any face a column states itself,
so the merged label and the summary keep their purple
\(`agent-repl--switch-state-label')."
  (let* ((names (mapcar (lambda (cell)
                          (concat (agent-repl--switch-name-prefix (cdr cell))
                                  (agent-repl--switch-visible-name (car cell))))
                        alist))
         (column (agent-repl-annotation-column names 4))
         (repository-width (apply #'max 0 (mapcar (lambda (cell)
                                                    (string-width
                                                     (agent-repl--switch-repository (cdr cell))))
                                                  alist))))
    (lambda (candidates)
      (mapcar
       (lambda (candidate)
         (let ((entry (cdr (assoc candidate alist))))
           (list candidate
                 (concat (agent-repl--switch-mark entry) " "
                         (agent-repl--switch-name-prefix entry))
                 (concat (propertize " " 'display `(space :align-to ,column))
                         (let ((columns (format (format "%%-%ds %%-14s %%-12s %%-11s %%s"
                                                        repository-width)
                                                (agent-repl--switch-repository entry)
                                                (agent-repl--switch-state-label entry)
                                                (agent-repl--switch-turn-age entry now-ms)
                                                (agent-repl--switch-commits entry)
                                                (agent-repl--switch-summary entry))))
                           (add-face-text-property 0 (length columns)
                                                   'completions-annotations t columns)
                           columns)))))
       candidates))))

(defun agent-repl--switch-name-prefix (entry)
  "Return the marks drawn before ENTRY's name and the space after them.
The roster row's name prefix (`agent-repl-roster-row-name-prefix': the
priority icon first), drawn by `agent-repl-name-prefix-string' at the
name's own line height; \"\" when the name wears none.  A live local
workspace no push carries yet has no row, so it wears none."
  (let ((prefix (agent-repl-roster-row-name-prefix (plist-get entry :row))))
    (if prefix (concat (agent-repl-name-prefix-string prefix) " ") "")))

(defun agent-repl--switch-table (alist now-ms &optional main)
  "Return the completion table offering ALIST's names with their columns.
A function table, because that is how a table states its
`affixation-function' (`agent-repl--switch-affixation').  ALIST's order is
the order offered (`agent-repl--switch-by-recency'), so the table also
states its own sort functions: a completion UI that sorts on its own
would otherwise undo it.

The display sort ranks the matches (`agent-repl--switch-rank'): name
matches first, MAIN, the current repository's main workspace
\(`agent-repl--switch-repository-main'), first within its group.  The
sort sees only the matches, so it ranks by the input the metadata request
carries (`completion-metadata' passes the field's input), matching it as
a substring (`agent-repl--switch-name-holds-substring-p'); an empty input
keeps the recency order."
  (let ((names (mapcar #'car alist))
        (affixation (agent-repl--switch-affixation alist now-ms)))
    (lambda (string predicate action)
      (if (eq action 'metadata)
          `(metadata (affixation-function . ,affixation)
                     (display-sort-function
                      . ,(lambda (candidates)
                           (agent-repl--switch-rank
                            candidates string main
                            #'agent-repl--switch-name-holds-substring-p)))
                     (cycle-sort-function . identity))
        (complete-with-action action names string predicate)))))

(defvar ivy-last)

(defun agent-repl--switch-forget-highlight (input)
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

(defun agent-repl--switch-ivy-sort (main)
  "Return the `ivy-sort-matches-functions-alist' sorter ranking by MAIN.
Ivy ignores a table's `display-sort-function' and re-sorts the matches
after every change of input with this sorter, which also sees the input.
It ranks as the table does (`agent-repl--switch-rank'), matching names
by ivy's words (`agent-repl--switch-name-holds-words-p')."
  (lambda (input candidates)
    (agent-repl--switch-forget-highlight input)
    (agent-repl--switch-rank candidates input main
                             #'agent-repl--switch-name-holds-words-p)))

(defun agent-repl--switch-read (prompt table main)
  "Read a workspace name from TABLE at PROMPT, MAIN topping the matches.
Under ivy the sorter is `agent-repl--switch-ivy-sort' for the read
\(`agent-repl--completing-read-under-ivy'); every other UI reads TABLE's
own display sort (`agent-repl--switch-table')."
  (agent-repl--completing-read-under-ivy
   'ivy-sort-matches-functions-alist (agent-repl--switch-ivy-sort main) prompt table))

(defun agent-repl--switch-to-known-workspace (&optional all)
  "Pick a workspace and stand on it, opening it first if it is not here.

WHICH WORKSPACES ARE OFFERED: the current and recent ones
\(`agent-repl--switch-curated'), or with ALL non-nil every known one --
either way most recently selected first (`agent-repl--switch-by-recency').
Each line shows the workspace's status mark and its columns
\(`agent-repl--switch-affixation').

A BACKLOGGED WORKSPACE LEAVES THE BACKLOG: choosing it shows it again
\(`agent-repl-verb-set-backlogged'), which lands on it once the daemon accepts.

AN OPEN WORKSPACE IS A SWITCH REQUEST and nothing more: the daemon is
asked to select it (`agent-repl-host-request-switch') and the frame
follows the roster.

ANYTHING ELSE GOES THROUGH `OpenWorkspace', which is the ONE path that
reopens a workspace -- the same verb `agent-repl-open-workspace' runs,
with the same minibuffer progress reporting, so a revival that takes a
shim spawn and a vendor resume says every stage it reaches.  There is
deliberately no second open path here: a switcher that opened workspaces
its own way would be a second mechanism to disagree with the first.

THE LANDING IS BY IDENTITY, not by directory.  The tab is not here yet --
it arrives on the roster push that the open provokes -- so the landing is
registered with `agent-repl-verbs-select-minted' and fires when the tab
does.  `agent-repl-verbs--land-on-tab' is the lander because the
workspace's perspective carries the DAEMON's name, which need not be its
directory's basename; landing by directory would let Doom mint a
perspective of its own and re-point the workspace being left.

A CANDIDATE WITH NO REF CANNOT BE OPENED and says so: the ref is
daemon-minted and there is no spelling of it Emacs could construct."
  (let* ((now-ms (agent-repl--now-unix-ms))
         (known (agent-repl--switch-candidates all))
         (candidates (agent-repl--switch-display-alist
                      (agent-repl--switch-by-recency
                       (if all known (agent-repl--switch-curated known now-ms))))))
    (unless candidates
      (user-error "agent-repl: no known workspaces"))
    (let* ((current (agent-repl--ws-current-name))
           (main (agent-repl--switch-repository-main candidates current))
           (_ (agent-repl--log (agent-repl--ws-current-log-name)
                               "elisp.commands.switch-repository-main current={current} main={main}"
                               :current current :main main))
           (choice (agent-repl--switch-read (if all "Switch to any workspace: "
                                              "Switch to workspace: ")
                                            (agent-repl--switch-table
                                             candidates now-ms main)
                                            main))
           (entry (cdr (assoc choice candidates)))
           (ws (plist-get entry :ws))
           (ref (plist-get entry :ref)))
      (cond
       ((and ws (eq (plist-get entry :section) :backlog))
        (agent-repl--info ws "elisp.commands.switch-unhides ws={ws}" :ws ws)
        (agent-repl-verb-set-backlogged ws nil))
       (ws
        (agent-repl--info ws "elisp.commands.switch-chosen ws={ws} all={all}" :ws ws :all (and all t))
        (agent-repl-host-request-switch ws 'picker))
       ;; A BACKLOGGED OR FOLDED WORKSPACE THIS EDITOR DOES NOT HOLD is open, so
       ;; it is not reopened: a backlogged one is shown (as a held one is), a
       ;; folded one is selected and drawn inside its fold while it stays
       ;; the selection (owner ruling, 2026-11-21).
       ((and ref (eq (plist-get entry :section) :backlog))
        (agent-repl--info (agent-repl--ws-current-log-name)
                          "elisp.commands.switch-unhides-unheld name={name} id={id}"
                          :name (plist-get entry :name) :id (plist-get ref :id))
        (agent-repl-verb-show-ref ref))
       ((and ref (eq (plist-get entry :section) :repository))
        (agent-repl--info (agent-repl--ws-current-log-name)
                          "elisp.commands.switch-selects-unheld name={name} id={id}"
                          :name (plist-get entry :name) :id (plist-get ref :id))
        (agent-repl-host-request-switch ref 'picker))
       (ref
        (agent-repl--info (agent-repl--ws-current-log-name)
                          "elisp.commands.switch-opens-absent name={name} id={id}"
                          :name (plist-get entry :name) :id (plist-get ref :id))
        (let ((dispatched-at (agent-repl-host-editor-switch-count)))
          (agent-repl-verb-open ref)
          (agent-repl-verbs-select-minted
           ref dispatched-at #'agent-repl-verbs--land-on-tab)))
       (t
        (agent-repl--warn (agent-repl--ws-current-log-name)
                          "elisp.commands.switch-no-ref name={name}" :name (prin1-to-string choice))
        (user-error "agent-repl: %s has no daemon identity to open" choice))))))

(defun agent-repl-switch-to-project (&optional project)
  "Switch to a current or recent workspace, or to PROJECT.

With no argument, completes over the open and backlogged workspaces, the
most recently merged and the ones the user most recently finished -- the
daemon's roster is the source of what exists -- most recently selected
first, and stands on the chosen one, opening it first when it is finished
or has no tab here.  See
`agent-repl--switch-to-known-workspace'; `agent-repl-switch-to-any-workspace'
offers every known workspace.

With PROJECT (a project root path), switches to that project and opens
its most recently accessed file.  Both steps are deferred onto one timer
so the perspective switch completes and Emacs redraws before any
blocking I/O fires, and so they run in order rather than racing across
two timers."
  (interactive)
  (if project
      (let* ((target (agent-repl--ws-name-for-dir project))
             ;; A non-workspace project switch is editor-local and may begin
             ;; before any workspace exists; a known target is always explicit.
             (scope (if target target
                      '(:agent-repl-context "plain project switch has no workspace target"))))
        (agent-repl--log scope
                         "elisp.commands.switch-to-project path={path}" :path project)
        (agent-repl--switch-project-arm-panels project)
        (agent-repl--ws-switch-project project)
        (run-at-time
         0 nil
         (lambda ()
           (let ((recent-file (agent-repl--most-recent-project-file project)))
             (if (and recent-file (file-exists-p recent-file))
                 (progn
                   (agent-repl--log scope "elisp.commands.switch-open-recent file={file}"
                                    :file recent-file)
                   (find-file recent-file))
               (agent-repl--log scope
                                "elisp.commands.switch-no-recent project={project}" :project project))))))
    (agent-repl--switch-to-known-workspace)))

(defun agent-repl-switch-to-any-workspace ()
  "Switch to ANY known workspace, opening it first when it is not here.
Every workspace the daemon's roster carries, finished and merged ones
however old, beside every live local one: what `SPC p p' offers when the
work wanted is no longer current or recent.  See
`agent-repl--switch-to-known-workspace'."
  (interactive)
  (agent-repl--switch-to-known-workspace t))

(defvar agent-repl--opened-recent-cycle nil
  "Workspaces already visited by `agent-repl-open-most-recent-workspace'.
Reset when the cycle exhausts, so repeated presses walk the whole roster
rather than sticking on the second-most-recent workspace.")

(defun agent-repl--roster-open-names ()
  "Return the open rows' workspace names, in roster walk order.
A row whose workspace Emacs has not opened yet names none, so it is left out."
  (let (names)
    (dolist (row (agent-repl-verbs--all-rows))
      (unless (agent-repl-roster-row-finished-p row)
        (let* ((ref (agent-repl-roster-row-ref row))
               (ws (and ref (agent-repl--ws-by-ref-id (plist-get ref :id)))))
          (when ws (push ws names)))))
    (nreverse names)))

(defun agent-repl--open-thread-names ()
  "Return the open chat threads' workspace names, the last interacted with first.
A thread whose workspace Emacs has not opened yet names none, so it is left out."
  (delq nil (mapcar #'agent-repl-roster-thread-row-ws (agent-repl-roster-threads))))

(defun agent-repl--roster-recent-names ()
  "Return open workspace names, most recently selected first.
The open rows of the roster (`agent-repl--roster-open-names'), ordered by
the ONE selection-recency order (`agent-repl-roster-selection-recency-order'):
this session's switches, then the daemon's durable last-selected instant,
then never-selected rows in roster order -- the same order a close lands by.
Chat threads are not among them."
  (agent-repl-roster-selection-recency-order (agent-repl--roster-open-names)))

(defun agent-repl--recent-workspace-and-thread-names (&optional entries)
  "Return every selectable workspace and open chat thread name, newest first.
ENTRIES default to `agent-repl--recency-entries': the workspaces of EVERY
section (Open, Backlog, Recently Merged), as the recency walk reads them,
with the open threads (`agent-repl--open-thread-names') among the
candidates, ordered by the same selection-recency order.  A thread's
activation feeds this session's history as a workspace's does, so a thread
looked at last leads.  A thread carries no durable last-selected instant,
so one this session never selected follows every workspace that has one."
  (let ((entries (or entries (agent-repl--recency-entries))))
    (agent-repl-roster-selection-recency-order
     (append (mapcar (lambda (entry) (plist-get entry :name)) entries)
             (agent-repl--open-thread-names))
     (agent-repl--recency-instant-fn entries))))

(defun agent-repl-open-most-recent-workspace ()
  "Switch to the most recently selected workspace not yet visited this cycle.
Each call lands on a different workspace, walking the roster's
when-column order; when every candidate has been visited the cycle
resets."
  (interactive)
  (let* ((current (agent-repl--ws-current-name))
         (ordered (agent-repl--roster-recent-names))
         (candidates (cl-remove-if
                      (lambda (name)
                        (or (equal name current)
                            (member name agent-repl--opened-recent-cycle)))
                      ordered))
         (target (car candidates)))
    (if target
        (progn
          (push target agent-repl--opened-recent-cycle)
          (agent-repl--info (agent-repl--ws-log-scope current)
                            "elisp.commands.open-most-recent target={target}" :target target)
          (agent-repl-host-request-switch target 'most-recent))
      (setq agent-repl--opened-recent-cycle nil)
      (agent-repl--info (agent-repl--ws-log-scope current)
                        "elisp.commands.open-most-recent-cycle-reset")
      (message "All workspaces visited -- cycle reset"))))

(defun agent-repl--gesture-log-ws (shown gesture)
  "Return the log target of a navigation GESTURE made from SHOWN.
SHOWN's own log name, or, standing on a placeholder (a startup before its
first tab opened), an explicit context naming GESTURE, because a
placeholder names no workspace sink.  The one target every navigation
gesture logs under."
  (or (agent-repl--ws-log-name shown)
      (list :agent-repl-context
            (format "a %s from a placeholder names no workspace" gesture))))

(defun agent-repl--jump-log-ws (shown)
  "Return the log target of a jump made from SHOWN.
The target every recency jump logs under (`agent-repl--gesture-log-ws')."
  (agent-repl--gesture-log-ws shown "jump"))

(defun agent-repl-switch-to-previous-workspace ()
  "Switch to the workspace OR chat thread selected before the one shown.
HOWEVER it was selected: the order is the ONE selection-recency order
over the workspaces of every section (the Backlog and Recently Merged
included, requested by ref) and open threads alike
\(`agent-repl--recent-workspace-and-thread-names'), which every
perspective activation feeds, so a tab click, a numeral, a picker, a
thread command or a close's landing all count.  The switch itself is an
activation, so pressing again comes back: the command toggles between the
two most recent, a thread being one of them when it was looked at last.
The selection-history walk (`agent-repl-switch-older') skips merged
workspaces; this jump does not.

No other open workspace or thread is a reported, logged no-op.  The
target is REQUESTED of the daemon, never switched to here."
  (interactive)
  (let* ((shown (agent-repl--ws-current-name))
         (log-ws (agent-repl--jump-log-ws shown))
         (entries (agent-repl--recency-entries))
         (target (car (remove shown (agent-repl--recent-workspace-and-thread-names entries)))))
    (if (null target)
        (progn
          (agent-repl--info log-ws "elisp.commands.previous-none from={from}" :from shown)
          (message "[agent-repl] No previous workspace or thread to switch to"))
      (agent-repl--info log-ws "elisp.commands.previous from={from} target={target}" :from shown :target target)
      (agent-repl--request-switch-by-entries target 'previous entries))))

;;;; ---- SPC SPC : the other sidebar app ----------------------------------

(defconst agent-repl-sidebar-app-thread-fresh-seconds 3600
  "How recently a chat thread must have been viewed for `SPC SPC' to return to it.
A thread last viewed longer ago than this is a finished conversation, so
`agent-repl-switch-sidebar-app' asks for a new thread instead.")

(defun agent-repl--thread-viewed-within-p (ws now seconds)
  "Return non-nil when the workspace WS was on screen within SECONDS of NOW.
Reads `:last-viewed-at', which every recorded visit stamps on arrival and
on departure (`agent-repl--record-workspace-history',
`agent-repl--stamp-workspace-departure'), so a thread read for an hour and
left a minute ago counts as viewed a minute ago.  Never viewed is nil."
  (let ((at (agent-repl--ws-get ws :last-viewed-at)))
    (and at (<= (float-time (time-subtract now at)) seconds))))

(defun agent-repl--sidebar-app-last-thread ()
  "Return the open chat thread viewed most recently, or nil.
The open threads (`agent-repl--open-thread-names') in the ONE
selection-recency order (`agent-repl-roster-selection-recency-order')."
  (car (agent-repl-roster-selection-recency-order (agent-repl--open-thread-names))))

(defun agent-repl-switch-sidebar-app ()
  "Switch to the sidebar app the rail is NOT showing (`SPC SPC').
Which app the rail shows is the roster's (`agent-repl-roster-shown-app'):

- Workspaces shown: go to the chat thread viewed last
  \(`agent-repl--sidebar-app-last-thread').  With no open thread, or none
  viewed within `agent-repl-sidebar-app-thread-fresh-seconds', read a new
  thread's question instead, as `SPC TAB t' does (`agent-repl-thread-new').
- Chat shown: go to the workspace selected last
  \(`agent-repl--roster-recent-names', which holds no thread).  None is a
  reported, logged no-op.

Before any roster has arrived the rail shows no app, and the press is a
reported, logged no-op.  A target is REQUESTED of the daemon, never
switched to here."
  (interactive)
  (let* ((shown (agent-repl--ws-current-name))
         (log-ws (agent-repl--jump-log-ws shown))
         (app (agent-repl-roster-shown-app)))
    (pcase app
      ('nil
       (agent-repl--info log-ws "elisp.commands.sidebar-app-none from={from} reason=no-roster" :from shown)
       (message "[agent-repl] The sidebar shows no app yet to switch from"))
      (:chat
       (let ((target (car (remove shown (agent-repl--roster-recent-names)))))
         (if (null target)
             (progn
               (agent-repl--info log-ws "elisp.commands.sidebar-app-none from={from} app=chat reason=no-workspace" :from shown)
               (message "[agent-repl] No workspace to switch to"))
           (agent-repl--info log-ws "elisp.commands.sidebar-app from={from} app=chat target={target}" :from shown :target target)
           (agent-repl-host-request-switch target 'sidebar-app))))
      (:workspaces
       (let ((thread (agent-repl--sidebar-app-last-thread)))
         (if (and thread
                  (agent-repl--thread-viewed-within-p
                   thread (current-time) agent-repl-sidebar-app-thread-fresh-seconds))
             (progn
               (agent-repl--info log-ws "elisp.commands.sidebar-app from={from} app=workspaces target={target}"
                                 :from shown :target thread)
               (agent-repl-host-request-switch thread 'sidebar-app))
           (agent-repl--info log-ws "elisp.commands.sidebar-app-new-thread from={from} last-thread={last_thread} reason={reason}"
                             :from shown :last_thread (or thread "none") :reason (if thread "stale" "no-thread"))
           (call-interactively #'agent-repl-thread-new))))
      ;; The wire decoder answers only the two arms, so a third is a bug.
      (_
       (agent-repl--error log-ws "elisp.commands.sidebar-app-unknown from={from} app={app}" :from shown :app (prin1-to-string app))
       (error "agent-repl: the roster shows an unknown sidebar app %S" app)))))

(defun agent-repl--jump-to-ranked-workspace (rank-fn instant-fn slug none-message)
  "Request the switch to the drawn tab RANK-FN picks, standing elsewhere.
The ONE body of the turn-recency jumps.  RANK-FN answers the best of the
drawn tabs (`agent-repl--drawn-tab-names') less the workspace shown: the
change the user is answering is the one the bar showed them, and switching
to where they stand is no switch.  INSTANT-FN reads the ranking instant of
the target for the record.  SLUG names the gesture in its records
\(`elisp.commands.SLUG', `elisp.commands.SLUG-none') and is the switch
request's trigger.  No candidate is a reported, logged no-op saying
NONE-MESSAGE.  The target is REQUESTED of the daemon, never switched to here."
  (let* ((shown (agent-repl--ws-current-name))
         (log-ws (agent-repl--jump-log-ws shown))
         (names (remove shown (agent-repl--drawn-tab-names)))
         (target (funcall rank-fn names)))
    (if (null target)
        (progn
          (agent-repl--info log-ws "elisp.commands.{slug}-none from={from} candidates={candidates}" :slug slug
                            :from shown :candidates (length names))
          (message "[agent-repl] %s" none-message))
      (agent-repl--info log-ws "elisp.commands.{slug} from={from} target={target} instant-ms={instant_ms}" :slug slug
                        :from shown :target target :instant_ms (funcall instant-fn target))
      (agent-repl-host-request-switch target (intern slug)))))

(defun agent-repl-switch-to-last-finished-workspace ()
  "Switch to the workspace that most recently FINISHED its turn.
FINISHED means its tab went from working (red) to done (green), and it
is still done: `agent-repl-roster-last-finished-name' ranks by the
daemon's durable turn-end instant, so a finish that landed while Emacs
was down or reconnecting counts as surely as one it watched.  Bound to
`M-)\='.  See `agent-repl--jump-to-ranked-workspace' for the candidates."
  (interactive)
  (agent-repl--jump-to-ranked-workspace
   #'agent-repl-roster-last-finished-name #'agent-repl-roster-last-turn-ended-ms
   "last-finished" "No other workspace has finished"))

(defun agent-repl-switch-to-last-started-workspace ()
  "Switch to the workspace whose turn most recently STARTED.
`agent-repl-roster-last-started-name' ranks by the daemon's turn-start
instant, running or closed, so a turn that began while Emacs was down
counts as surely as one it watched.  Bound to `M-0\='.  See
`agent-repl--jump-to-ranked-workspace' for the candidates."
  (interactive)
  (agent-repl--jump-to-ranked-workspace
   #'agent-repl-roster-last-started-name #'agent-repl-roster-last-turn-started-ms
   "last-started" "No other workspace has started a turn"))

(defun agent-repl--same-repository-names (ws names)
  "Return the ones of NAMES in WS's repository, in NAMES' order.
A workspace's repository is its roster section's key
\(`agent-repl-roster-ws-repository'), compared by its daemon-minted id.
Nil when WS names no repository: a placeholder or a workspace no section
holds yet shares a repository with nothing."
  (let ((id (plist-get (agent-repl-roster-ws-repository ws) :id)))
    (and id
         (seq-filter (lambda (name)
                       (equal (plist-get (agent-repl-roster-ws-repository name) :id) id))
                     names))))

(defun agent-repl-switch-to-last-started-repository-workspace ()
  "Switch to the workspace of THIS repository whose turn most recently STARTED.
`agent-repl-switch-to-last-started-workspace' over only the workspaces
sharing the shown one's repository (`agent-repl--same-repository-names').
Bound to `M-s-0\='.  See `agent-repl--jump-to-ranked-workspace' for the
candidates."
  (interactive)
  (let ((shown (agent-repl--ws-current-name)))
    (agent-repl--jump-to-ranked-workspace
     (lambda (names)
       (agent-repl-roster-last-started-name (agent-repl--same-repository-names shown names)))
     #'agent-repl-roster-last-turn-started-ms
     "last-started-in-repository" "No other workspace in this repository has started a turn")))

(defun agent-repl-switch-to-repository-lead ()
  "Switch to the lead workspace of the shown workspace's repository.
Bound to `SPC TAB l'.  The lead is read off the roster's space
decoration (`agent-repl-roster-ws-repository-lead'), and the switch is
REQUESTED of the daemon, never made here.  Standing on the lead, or on a
workspace no space holds, is a reported, logged no-op."
  (interactive)
  (let* ((shown (agent-repl--ws-current-name))
         (log-ws (agent-repl--jump-log-ws shown))
         (lead (agent-repl-roster-ws-repository-lead shown)))
    (cond
     ((null lead)
      (agent-repl--info log-ws "elisp.commands.repository-lead-none from={from}" :from shown)
      (message "[agent-repl] No repository lead to switch to"))
     ((equal (plist-get lead :id) (plist-get (agent-repl--ws-get shown :ref) :id))
      (agent-repl--info log-ws "elisp.commands.repository-lead-here from={from}" :from shown)
      (message "[agent-repl] Already on the repository's lead"))
     (t
      (agent-repl--info log-ws "elisp.commands.repository-lead from={from} target={target}"
                        :from shown :target (plist-get lead :id))
      (agent-repl-host-request-switch lead 'repository-lead)))))

(defun agent-repl--drawn-tab-names ()
  "Return the workspace names the tab bar DRAWS, in the order it draws them.

THE DRAWN ORDER IS NAVIGATION'S ONLY ORDER.  `agent-repl-roster-tab-order'
is the tab bar's own order (roster.el sets it from the daemon resolver's
walk, in stored place order), so left/right walk the PICTURE THE USER IS
LOOKING AT by construction rather than agreeing with it by coincidence.
The numeral chords name a tab by the daemon's number instead
\(`agent-repl--numbered-tab'), and ask this list only whether it is drawn.

This replaced `agent-repl--live-ws-names' at every navigation site, and
the difference was the whole defect: that list is the registry hash's key
order, which is neither the drawn order nor even a stable one, and it
carries persp-mode's own pseudo perspectives -- `none' and Doom's `main'
\(`agent-repl--pseudo-workspace-name-p') -- which own no workspace at all.
Cycling over it therefore went the wrong way relative to the bar, and off
one end it switched to a splash screen with no tab highlighted or signaled
an error trying to reach `none'.  A pseudo perspective can never appear in
the roster's tab order, so it can never be a navigation target.

A TAB OF A COLLAPSED REPOSITORY IS NOT DRAWN, so it is not here either,
and the daemon gives it no number."
  (and (fboundp 'agent-repl-roster-drawn-tab-order)
       (agent-repl-roster-drawn-tab-order)))

(defun agent-repl--ring-walk (all drawn current step)
  "Return the DRAWN tabs one revolution of ALL meets from CURRENT, in order.
ALL is every tab in walk order and DRAWN its drawn subset.  The walk
starts at CURRENT's place in ALL and moves STEP (1 or -1) at a time,
wrapping, until it is back at CURRENT, so a current workspace whose tab
is hidden (its repository was collapsed) still meets its drawn
neighbours, and every hidden tab on the way is passed over.  The Kth
tab of the answer is where K presses of a step land, and CURRENT, when
drawn, is the last.  Nil when CURRENT has no tab or nothing is drawn.
THE ONE STEPPING of every ring walk: the chords' landing
\(`agent-repl--cycle-target') and the gutter's presses
\(`agent-repl--recency-reach') both read it."
  (let ((index (cl-position current all :test #'equal))
        (count (length all)))
    (when (and index drawn)
      (cl-loop for k from 1 to count
               for tab = (nth (mod (+ index (* k step)) count) all)
               when (member tab drawn) collect tab))))

(defun agent-repl--cycle-target (all drawn current n)
  "Return the DRAWN tab N steps from CURRENT along ALL, or nil.
The Nth tab the walk meets (`agent-repl--ring-walk'), wrapping past the
end of a revolution.  Nil when CURRENT has no tab or nothing is drawn."
  (let ((met (agent-repl--ring-walk all drawn current (if (< n 0) -1 1))))
    (cond
     ((zerop n) (and drawn (member current all) current))
     ((null met) nil)
     (t (nth (mod (1- (abs n)) (length met)) met)))))

(defun agent-repl--step-workspace (n ring-fn op trigger)
  "Request the DRAWN tab N steps from the current workspace along a ring.
RING-FN is called with the workspace the step starts from and answers
every tab in the ring's order (`agent-repl--cycle-target''s ALL); the drawn
tabs are the ones the step may land on, so a tab a collapsed section folds
is passed over, as the numerals pass it over (owner request, 2026-11-17).
The request itself is `agent-repl--step-workspace-to''s, with OP and TRIGGER."
  (agent-repl--step-workspace-to
   n (lambda (current names)
       (agent-repl--cycle-target (funcall ring-fn current) names current n))
   op trigger))

(defun agent-repl--step-workspace-to (n target-fn op trigger &optional ref-fn)
  "Request the DRAWN tab TARGET-FN picks for a step of N from here.
TARGET-FN is called with the workspace the step starts from and the drawn
tab names, and answers the tab to land on or nil.  N is only recorded.
OP names the gesture's records \(`elisp.commands.OP',
`elisp.commands.OP-no-position') and TRIGGER is the switch request's
\(`agent-repl-host-request-switch').

THE STEP STARTS FROM THE MOST RECENT REQUEST while one is unanswered
\(`agent-repl-host-pending-selection'), not from the tab shown: the frame
moves only when the roster says so, and a key pressed twice before it does
must land two steps over, not one.  The target is REQUESTED, never
switched to here.

REF-FN, when given, maps the target's name to its `WorkspaceRef' (nil for a
name it does not know), and the request goes by that ref
\(`agent-repl-host-request-switch'), which holds a held workspace by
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
  (let* ((names (agent-repl--drawn-tab-names))
         (shown (agent-repl--ws-current-name))
         (current (or (agent-repl-host-pending-selection) shown))
         (log-ws (agent-repl--gesture-log-ws shown op))
         (target (funcall target-fn current names)))
    (if (null target)
        (agent-repl--info log-ws "elisp.commands.{op}-no-position n={n} tabs={tabs} from={from}" :op op
                          :n n :tabs (length names) :from current)
      (agent-repl--info log-ws "elisp.commands.{op} n={n} from={from} target={target}" :op op
                        :n n :from current :target target)
      (let ((ref (and ref-fn (funcall ref-fn target))))
        (if ref
            (agent-repl-host-request-switch ref trigger target)
          (agent-repl-host-request-switch target trigger))))))

(defun agent-repl--drawn-row-ref (rows)
  "Return a function mapping a name to its ref among the drawn ROWS, or nil."
  (lambda (name)
    (plist-get (seq-find (lambda (row) (equal (plist-get row :name) name)) rows) :ref)))

(defun agent-repl--workspace-cycle (n)
  "Switch N places from the current workspace along the sidebar's DRAWN rows.
Wraps at both ends.  THE RING IS `agent-repl-roster-drawn-rows': the rows
the sidebar draws in the shown section, in drawn order, derived from the
roster the daemon pushes and not from the tabs this editor holds, so a row
with no tab (a child the daemon does not show) is a stop like any other.
Rows a collapsed space folds away are passed over but still place a walk
standing on one.  A step to such a row selects it through the daemon
\(`agent-repl-host-request-switch').  The number keys stay the
daemon's tab numbers: the sidebar draws a tabless row with no number, so
no key names it."
  (let* ((rows (and (fboundp 'agent-repl-roster-drawn-rows) (agent-repl-roster-drawn-rows)))
         (all (and (fboundp 'agent-repl-roster-drawn-rows) (agent-repl-roster-drawn-rows nil t)))
         (names (mapcar (lambda (row) (plist-get row :name)) rows))
         (all-names (mapcar (lambda (row) (plist-get row :name)) all)))
    (agent-repl--step-workspace-to
     n (lambda (current _drawn) (agent-repl--cycle-target all-names names current n))
     "cycle" 'cycle (agent-repl--drawn-row-ref all))))

(defun agent-repl-switch-left ()
  "Switch to the tab LEFT of the current one on the tab bar, wrapping."
  (interactive)
  (agent-repl--workspace-cycle -1))

(defun agent-repl-switch-right ()
  "Switch to the tab RIGHT of the current one on the tab bar, wrapping."
  (interactive)
  (agent-repl--workspace-cycle 1))

;; `M-s-{' and `M-s-}' walk the sidebar's FAMILY rather than the bar: the
;; previous or next AUNT (a sibling of the current workspace's parent), and
;; the previous or next sibling when there is no aunt that way.  Neither
;; wraps: past the last aunt the walk falls back to the siblings, and past
;; the last sibling it is a logged no-op.

(defun agent-repl--adjacent-drawn (name group drawn n)
  "Return the first DRAWN name after NAME in GROUP, going the way N points.
Before NAME when N is negative.  Never wraps: nil past GROUP's end, or
when NAME is not in GROUP."
  (let ((tail (member name (if (< n 0) (reverse group) group))))
    (seq-find (lambda (each) (member each drawn)) (cdr tail))))

(defun agent-repl--aunt-target (current drawn n)
  "Return the DRAWN tab an aunt step the way N points lands on from CURRENT.
CURRENT's parent's adjacent sibling, else CURRENT's own adjacent sibling,
else nil (`agent-repl-roster-family-of', `agent-repl--adjacent-drawn')."
  (let* ((family (and current (agent-repl-roster-family-of current)))
         (parent (plist-get family :parent)))
    (or (and parent (agent-repl--adjacent-drawn parent (plist-get family :aunts) drawn n))
        (agent-repl--adjacent-drawn current (plist-get family :siblings) drawn n))))

(defun agent-repl--aunt-walk (n)
  "Step to the aunt the way N points, else the sibling (`agent-repl--aunt-target')."
  (agent-repl--step-workspace-to
   n (lambda (current names) (agent-repl--aunt-target current names n))
   "aunt-walk" 'cycle))

(defun agent-repl-switch-aunt-previous ()
  "Switch to the parent's previous sibling, else this one's previous sibling."
  (interactive)
  (agent-repl--aunt-walk -1))

(defun agent-repl-switch-aunt-next ()
  "Switch to the parent's next sibling, else this one's next sibling."
  (interactive)
  (agent-repl--aunt-walk 1))

(defconst agent-repl--working-states
  (append (mapcar #'car (seq-filter (lambda (row) (equal (cdr row) "red"))
                                    agent-repl-status-color-table))
          (copy-sequence agent-repl-status-vendor-wait-arms))
  "Roster status arms of a turn running in the workspace.
The arms that paint a tab red, read off `agent-repl-status-color-table\='
rather than restated, so an arm the shared vocabulary paints red joins the
working ring by itself, and the turn\='s waits on the vendor
\(`agent-repl-status-vendor-wait-arms\='), which are blue.")

(defconst agent-repl--recently-prompted-seconds 900
  "How long a workspace stays in the working ring after a composer send.")

(defun agent-repl--recently-prompted-p (name)
  "Non-nil when the user sent NAME a prompt from the composer within the window.
`:composer-prompted-at' is stamped by `agent-repl--send' on a from-buffer send."
  (let ((at (agent-repl--ws-get name :composer-prompted-at)))
    (and at (< (- (float-time) at) agent-repl--recently-prompted-seconds))))

(defun agent-repl--working-ring (current)
  "Return the tab order narrowed to the active tabs, and CURRENT.
Active is either WORKING (a roster status arm in `agent-repl--working-states',
the arms the bar paints red) or RECENTLY PROMPTED (the user sent it a prompt
from the composer within `agent-repl--recently-prompted-seconds').  CURRENT
stays in the ring even when neither holds, so the step still has a place to
start from."
  (cl-remove-if-not
   (lambda (name)
     (or (equal name current)
         (memq (agent-repl-status-tab-state name) agent-repl--working-states)
         (agent-repl--recently-prompted-p name)))
   (and (fboundp 'agent-repl-roster-tab-order) (agent-repl-roster-tab-order))))

(defun agent-repl-switch-working-left ()
  "Switch to the working or recently prompted tab LEFT of this one, wrapping."
  (interactive)
  (agent-repl--step-workspace -1 #'agent-repl--working-ring "working-cycle" 'cycle))

(defun agent-repl-switch-working-right ()
  "Switch to the working or recently prompted tab RIGHT of this one, wrapping."
  (interactive)
  (agent-repl--step-workspace 1 #'agent-repl--working-ring "working-cycle" 'cycle))

;; The jump's merged read is bounded as the switcher's is.
(defun agent-repl--recency-entries ()
  "Return every selectable workspace's entry, whatever its section.
`agent-repl-roster-selectable-entries' over the daemon connection, the
merged pages bounded as `SPC p p' bounds them
\(`agent-repl--switch-merged-pages')."
  (agent-repl-roster-selectable-entries (agent-repl-verbs--conn)
                                        (agent-repl--switch-merged-pages nil)))

(defun agent-repl--recency-ring (current &optional entries)
  "Return the workspaces the walk steps over, most recently interacted first.
The ONE recency order (`agent-repl-roster-selection-recency-order') over
every workspace that is neither merged nor closed
\(`agent-repl-roster-unmerged-entries', which ENTRIES default to): the Open
section and the Backlog, the ones a fold hides and this editor holds no tab
for included.  `s-[' and `s-]' reach a workspace that is not visible (owner
ruling, 2026-11-24), which a step selects and so draws, and which returns to
not visible once the walk moves on.  Merged and closed workspaces are exempt
\(owner ruling, 2026-12-21).  CURRENT joins the ring when it is not among
them, a merged one included, so it still has a place to step from."
  (let* ((entries (or entries (agent-repl-roster-unmerged-entries)))
         (names (mapcar (lambda (entry) (plist-get entry :name)) entries)))
    (agent-repl-roster-selection-recency-order
     (if (or (null current) (member current names))
         names
       (append names (list current)))
     (agent-repl--recency-instant-fn entries))))

(defun agent-repl--recency-instant-fn (entries)
  "Return a reader of a name's interaction instant over ENTRIES' own rows.
A name with no entry (CURRENT, not yet listed) reads as
`agent-repl-roster-last-interacted-ms' does."
  (let ((rows (make-hash-table :test 'equal)))
    (dolist (entry entries)
      (puthash (plist-get entry :name) (plist-get entry :row) rows))
    (lambda (name)
      (let ((row (gethash name rows)))
        (if row
            (agent-repl-roster-row-instant-ms row :last-interacted)
          (agent-repl-roster-last-interacted-ms name))))))

(defun agent-repl--entries-ref-fn (entries)
  "Return a function mapping a name to its ref in ENTRIES, or nil.
Nil for a name no entry carries and for an Open workspace, which is
requested by name (`agent-repl-host-request-switch' resolves a
fold-hidden one itself); every other section's workspace has no open
entry, so it is requested by its ref."
  (lambda (name)
    (let ((entry (seq-find (lambda (e) (equal (plist-get e :name) name)) entries)))
      (and entry (not (eq (plist-get entry :section) :repository))
           (plist-get entry :ref)))))

(defun agent-repl--request-switch-by-entries (name trigger entries)
  "Request the switch to NAME by TRIGGER, by ref when ENTRIES need one."
  (let ((ref (funcall (agent-repl--entries-ref-fn entries) name)))
    (if ref
        (agent-repl-host-request-switch ref trigger name)
      (agent-repl-host-request-switch name trigger))))

(defun agent-repl--recency-walk (n)
  "Switch N places along the interaction history, positive being older.
`s-[' and `s-]' walk the recency order (`agent-repl--recency-ring'),
wrapping at both ends, and land on ANY workspace of it, Open or Backlog,
not only a drawn tab: a step to a workspace this editor holds no
tab for selects it through the daemon by its ref
\(`agent-repl-host-request-switch'), and the sidebar's section follows
the selection.

A STEP IS NOT AN INTERACTION.  The switch is requested with the
`recency-walk' trigger, so it stamps no interaction instant, and the walk\='s
origin leads the order while it runs (`agent-repl--recency-walk-origin').
The order therefore holds still under the walk, and the current
workspace's place in it IS the walk's position: `s-[' pressed again lands
one older, and `s-]' comes back toward the most recent, with no cursor to
keep."
  (let ((entries (agent-repl-roster-unmerged-entries)))
    (agent-repl--step-workspace-to
     n (lambda (current _drawn)
         ;; A ring holding only CURRENT has nowhere to walk: a step that would
         ;; land where it starts is no step.
         (let* ((ring (agent-repl--recency-ring current entries))
                (target (agent-repl--cycle-target ring ring current n)))
           (unless (equal target current) target)))
     "recency-walk" 'recency-walk
     (agent-repl--entries-ref-fn entries))))

(defun agent-repl-switch-older ()
  "Switch to the workspace viewed before the current one, without recording a view.
Pressed again, goes one further back in the selection history."
  (interactive)
  (agent-repl--recency-walk 1))

(defun agent-repl-switch-newer ()
  "Switch to the workspace viewed after the current one, without recording a view.
Walks back toward the most recently viewed workspace."
  (interactive)
  (agent-repl--recency-walk -1))

(defun agent-repl--numbered-tab (n drawn)
  "Return (NAME . DRAWN-P) for the tab the daemon numbers N, or nil.
DRAWN is the drawn tab order; DRAWN-P is non-nil when NAME is on it.
THE DAEMON NUMBERS EVERY TAB and the sidebar paints the same number, so
a slot is the daemon's number, never a count of the tabs Emacs draws: a
tab still held for its open (open-tabs.el) keeps its number, and every
tab after it keeps the number the sidebar shows (2026-10-26: a held
`charm-inference-sf17' was 7 in the sidebar while `M-7' counted it out
and landed on the sidebar's 8)."
  (let ((name (agent-repl-roster-numbered-tab n)))
    (and name (cons name (and (member name drawn) t)))))

(defun agent-repl--last-drawn-tab-number (drawn)
  "Return the daemon's number of the last NUMBERED tab in DRAWN, or nil.
While the number keys are narrowed to a space, the drawn tabs outside it
carry no number (ruling B24) and no slot reaches them, so the last slot is
the last tab that has one.  Nil when DRAWN is empty or numbers none."
  (seq-some #'agent-repl-roster-tab-number-of (reverse drawn)))

(defun agent-repl--select-section-key (n section log-ws)
  "Select the row of the shown SECTION that the number keys number N.
SECTION is `:backlog' or `:recently-merged' (`agent-repl-roster-shown-section'):
WHILE EITHER IS SHOWN THE KEYS NUMBER ITS ROWS (B25), and every open tab is
unnumbered, still on the bar (B24).  The press does what a click on the
row does (`frontend.v1.RosterRowClick'), and every one of those ends by
selecting the workspace: `:select' switches to it by its ref, which
reaches a workspace this editor does not hold
\(`agent-repl-host-request-switch'); `:show' shows a backlogged one
again and lands on it (`agent-repl-verb-show-ref'); `:reopen' reopens a
finished or merged one and lands on its tab, as the switcher does.  A
merged workspace\='s reopen is the plain one: reverting its merge is a
choice the rail offers, never a key press.  A number no row carries is a
REPORTED no-op, as a press past the bar\='s end is.  LOG-WS is the record\='s
workspace."
  (let* ((target (agent-repl-roster-section-key-target section n))
         (ref (plist-get target :ref))
         (click (plist-get target :click)))
    (cond
     ((null target)
      (let ((last (agent-repl-roster-section-last-key-number section)))
        (agent-repl--info log-ws
                          "elisp.commands.switch-to-workspace-out-of-range n={n} last={last} section={section}"
                          :n n :last (prin1-to-string last) :section section)
        (message "[agent-repl] No workspace %d in %s -- its last is %S"
                 n (agent-repl--section-name section) last)))
     ((eq click :select)
      (agent-repl--info log-ws "elisp.commands.switch-to-workspace-section-select n={n} section={section} id={id} click={click}"
                        :n n :section section :id (plist-get ref :id) :click click)
      (agent-repl-host-request-switch ref 'slot))
     ((eq click :show)
      (agent-repl--info log-ws "elisp.commands.switch-to-workspace-section-show n={n} section={section} id={id} click={click}"
                        :n n :section section :id (plist-get ref :id) :click click)
      (agent-repl-verb-show-ref ref))
     ((eq click :reopen)
      (agent-repl--info log-ws "elisp.commands.switch-to-workspace-section-reopen n={n} section={section} id={id} click={click}"
                        :n n :section section :id (plist-get ref :id) :click click)
      (let ((dispatched-at (agent-repl-host-editor-switch-count)))
        (agent-repl-verb-open ref)
        (agent-repl-verbs-select-minted ref dispatched-at #'agent-repl-verbs--land-on-tab)))
     (t
      (agent-repl--error log-ws "elisp.commands.switch-to-workspace-unknown-click n={n} section={section} id={id} click={click}"
                         :n n :section section :id (plist-get ref :id) :click (prin1-to-string click))
      (error "agent-repl: %s row %d carries an unknown click arm %S" section n click)))))

(defun agent-repl--section-name (section)
  "Return SECTION\='s name as the heading\='s menu draws it."
  (pcase section
    (:backlog "the Backlog")
    (:recently-merged "Recently Merged")
    (_ (error "agent-repl: section %S has no name" section))))

(defun agent-repl-switch-to-workspace (&optional n)
  "Switch to the workspace in the Nth slot of the tab bar, counting from 1.

N is the DAEMON'S TAB NUMBER (`agent-repl--numbered-tab'), the number the
bar and the sidebar both paint, which is why this exists at all: Doom's
`+workspace/switch-to-N' indexes persp-mode's perspective list, whose
slot 0 is Doom's own `main', so `M-1' landed on the splash screen and
every numeral was off by one against the bar.  A tab still opening is
NOT SELECTABLE, as its sidebar row is not: the press is a reported no-op.

Called interactively with no prefix argument, completes over the
DRAWN TABS (`agent-repl--drawn-tab-names') and switches to the chosen one,
the same set the walking chords reach.  A folded or backlogged workspace has no
tab here (frontend.v1.RosterRowVisibility); `SPC p p' reaches it.

An empty bar and a slot the bar does not draw are REPORTED no-ops rather
than errors: the numerals are a glance-and-press gesture, and a press
past the end of the bar is a miss, not a fault.

WHILE THE BACKLOG OR RECENTLY MERGED IS THE SECTION SHOWN
\(`agent-repl-roster-shown-section'), N selects that section\='s row the
daemon numbers N instead (`agent-repl--select-section-key', B25); the bar
is unchanged, its tabs unnumbered.

Every outcome records at `info' for the reason `agent-repl--workspace-cycle'
gives: the numerals are a user action, and an action nobody can read back
afterwards is a logging defect."
  (interactive "P")
  (let* ((names (agent-repl--drawn-tab-names))
         (log-ws (agent-repl--ws-current-log-name))
         (index (and n (prefix-numeric-value n)))
         (section (agent-repl-roster-shown-section))
         (tab (and index (agent-repl--numbered-tab index names))))
    (cond
     ((and index (memq section '(:backlog :recently-merged)))
      (agent-repl--select-section-key index section log-ws))
     ((null names)
      (agent-repl--info log-ws "elisp.commands.switch-to-workspace-no-tabs n={n}" :n (prin1-to-string n))
      (message "[agent-repl] No workspace tabs on the bar"))
     ((null index)
      (let ((choice (completing-read "Switch to workspace: " names nil t)))
        (agent-repl--info log-ws "elisp.commands.switch-to-workspace-chosen ws={ws}" :ws choice)
        (agent-repl-host-request-switch choice 'picker)))
     ((null tab)
      (let ((last (agent-repl--last-drawn-tab-number names)))
        (agent-repl--info log-ws
                          "elisp.commands.switch-to-workspace-out-of-range n={n} last={last}"
                          :n index :last (prin1-to-string last))
        (message "[agent-repl] No workspace tab %d -- the bar's last is %S" index last)))
     ((not (cdr tab))
      (agent-repl--info log-ws "elisp.commands.switch-to-workspace-opening n={n} target={target}"
                        :n index :target (car tab))
      (message "[agent-repl] Tab %d (%s) is still opening" index (car tab)))
     (t
      (agent-repl--info log-ws "elisp.commands.switch-to-workspace n={n} target={target}"
                        :n index :target (car tab))
      (agent-repl-host-request-switch (car tab) 'slot)))))

(defun agent-repl--tab-slot (char)
  "Return the tab slot the digit CHAR names: `1'..`9' are slots 1-9 and
`0' is slot 10, the digit row's own order."
  (if (eq char ?0) 10 (- char ?0)))

(defun agent-repl--read-tab-slot (prompt)
  "Read ONE digit after PROMPT and return the tab slot it names.
`read-char-choice' returns on the keystroke itself, so the digit needs no
RET to send, and any other key is refused in place."
  (agent-repl--tab-slot
   (read-char-choice (concat prompt " (1-9, 0 = 10): ")
                     (number-sequence ?0 ?9))))

(defun agent-repl--act-on-tab-slot (slot op verb)
  "Ask VERB to act on the current workspace and tab SLOT's workspace.
SLOT is the daemon's tab number (`agent-repl--numbered-tab'), exactly as
the numeral chords read it, so the digit names the tab the user is
looking at, in the bar and the sidebar alike.  A tab still opening is
acted on too: the verb moves the daemon's arrangement, not a drawn tab.  OP
is the gesture's word (\"swap\", \"move\"), naming its log records and its
messages; VERB is called with the current workspace and the tab's.

A current workspace with no tab, a slot past the end of the bar, and the
current workspace's own slot are REPORTED no-ops, recorded at `info' like
every other navigation gesture."
  (let* ((names (agent-repl--drawn-tab-names))
         (current (agent-repl--ws-current-name))
         (log-ws (agent-repl--gesture-log-ws current op))
         (target (car (agent-repl--numbered-tab slot names))))
    (cond
     ((not (member current names))
      (agent-repl--info log-ws "elisp.commands.{op}-no-tab current={current} slot={slot}" :op op :current current :slot slot)
      (message "[agent-repl] The current workspace has no tab to %s" op))
     ((null target)
      (let ((last (agent-repl--last-drawn-tab-number names)))
        (agent-repl--info log-ws "elisp.commands.{op}-out-of-range slot={slot} last={last}" :op op
                          :slot slot :last (prin1-to-string last))
        (message "[agent-repl] No workspace tab %d -- the bar's last is %S" slot last)))
     ((equal target current)
      (agent-repl--info log-ws "elisp.commands.{op}-own-slot slot={slot} ws={ws}" :op op :slot slot :ws current)
      (message "[agent-repl] %s is already tab %d" current slot))
     (t
      (agent-repl--info log-ws "elisp.commands.{op} slot={slot} ws={ws} target={target}" :op op
                        :slot slot :ws current :target target)
      (funcall verb current target)))))

(defun agent-repl-workspace-swap (slot)
  "Swap the current workspace's place in the registry order with tab SLOT's.
Interactively SLOT is read as one digit, `0' naming slot 10, and counts
the drawn tabs (`agent-repl--act-on-tab-slot').  The current workspace
ends up as that tab, the workspace that was there takes the current
workspace's old tab, and every other tab stays where it was.

The daemon owns the registry order, so the swap is REQUESTED of it
\(`agent-repl-verb-swap') and the bar redraws from the next roster push.
The sidebar follows the same order within each of its lists."
  (interactive (list (agent-repl--read-tab-slot "Swap with tab")))
  (agent-repl--act-on-tab-slot slot "swap" #'agent-repl-verb-swap))

(defun agent-repl-workspace-move (slot)
  "Move the current workspace onto tab SLOT, the tabs between shifting over.
Interactively SLOT is read as one digit, `0' naming slot 10, and counts
the drawn tabs (`agent-repl--act-on-tab-slot').  Moving right shifts the
tabs it passes left and moving left shifts them right, so the current
workspace takes the pressed tab's number; it carries its own children
with it.

The tab must be a sibling's in the sidebar's arrangement: another top-level
workspace of the same repository, or another child of the same parent.  A
top-level workspace also joins that tab's subsection.  The daemon owns the
arrangement, so the move is REQUESTED of it (`agent-repl-verb-move') and
the bar redraws from the next roster push."
  (interactive (list (agent-repl--read-tab-slot "Move onto tab")))
  (agent-repl--act-on-tab-slot slot "move" #'agent-repl-verb-move))

(eval-and-compile
  ;; The count is needed at EXPANSION time by the macro below and at RUN time
  ;; by the keymap `keybindings.el' builds from it, and one number has to
  ;; serve both or a tenth command appears with no chord on it.
  (defconst agent-repl-switch-numeral-count 9
    "How many workspace SLOT chords the module owns: `M-1\=' .. `M-9\='.
`M-0\=' is the module's too, but it names no slot: it is
`agent-repl-switch-to-last-workspace\=', the tab at the end of the bar."))

(defun agent-repl--last-tab-slot ()
  "The daemon's number of the LAST tab on the drawn bar, never below 1.
An empty bar still answers 1, so the switch reports its own no-tabs miss.
WHILE THE BACKLOG OR RECENTLY MERGED IS SHOWN the keys number that
section\='s rows (B25), so the last slot is its last numbered row's."
  (let ((section (agent-repl-roster-shown-section)))
    (or (if (memq section '(:backlog :recently-merged))
            (agent-repl-roster-section-last-key-number section)
          (agent-repl--last-drawn-tab-number (agent-repl--drawn-tab-names)))
        1)))

(defun agent-repl-switch-to-last-workspace ()
  "Switch to the LAST tab on the drawn bar, however many it draws.
Bound to `M-s-)\=' and `s-0\=' in place of Doom's `+workspace/switch-to-final\=',
which indexes persp-mode's perspective list rather than the bar."
  (interactive)
  (agent-repl-switch-to-workspace (agent-repl--last-tab-slot)))

(defmacro agent-repl--define-switch-numerals ()
  "Define `agent-repl-switch-to-workspace-1' .. `-9'.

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
    for n from 1 to agent-repl-switch-numeral-count
    collect
    `(defun ,(intern (format "agent-repl-switch-to-workspace-%d" n)) ()
       ,(if (= n agent-repl-switch-numeral-count)
            (format "Switch to tab %d on the bar, or the LAST when it draws fewer." n)
          (format "Switch to tab %d on the bar, counting from the left." n))
       (interactive)
       (agent-repl-switch-to-workspace
        ,(if (= n agent-repl-switch-numeral-count)
             `(min ,n (agent-repl--last-tab-slot))
           n))))))

(agent-repl--define-switch-numerals)

(provide 'commands)

;;; commands.el ends here
