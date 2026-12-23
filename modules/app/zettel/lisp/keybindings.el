;;; keybindings.el --- keybindings -*- lexical-binding: t; -*-

;;; Commentary:

;; The leader-map bindings for every surviving Zettel command, plus the
;; two small helpers that only exist to serve a binding.
;;
;; Composer-local keys (RET and its send variants, history motion, the
;; discard chord) are NOT here: they live in `input.el' beside the commands
;; they run, in `zettel-workspace-input-mode-map'.

;; `map!' comes from Doom.  Byte-compiled outside a Doom session
;; (emacs -batch -Q) the macro is undefined, so the compiler treats each
;; `(map! ...)' body as a function-call form — and the dotted
;; `(:prefix ("j" . "claude"))' pair is not a valid form, which aborts
;; the compile.  Provide an expansion-time no-op for that case only; a
;; real Doom session (and any Doom-driven compile) has the genuine
;; macro, so this guard is inert there.
(eval-when-compile
  (unless (fboundp 'map!)
    (defmacro map! (&rest _args) nil)))

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(defvar zettel-workspace-chesscom-features)

;; `zettel-workspace--config-file' is defined by config.el at the module root,
;; which is the loader rather than a lisp/ source.
(defvar zettel-workspace--config-file)

;; `commands.el' owns `zettel-workspace-switch-numeral-count', and `config.el'
;; loads that file before this one; the declaration exists so this file
;; byte-compiles on its own.
(defvar zettel-workspace-switch-numeral-count)

;; Cross-file forward declarations.  These sources load in the dependency
;; order config.el establishes and resolve each other's calls at call time,
;; so the declarations below exist for the byte-compiler alone.
(declare-function zettel-workspace--live-ws-names "workspace")
(declare-function zettel-workspace-refill-keymap "core" (map fill))
(declare-function zettel-workspace--ws-current-log-name "workspace")
(declare-function zettel-workspace--ws-current-name "workspace")
(declare-function zettel-workspace--ws-get "workspace")

;;;; ---- Helpers a binding needs -----------------------------------------

(defun zettel-workspace--read-known-workspace (prompt)
  "Prompt for a registered workspace with PROMPT.
Defaults to the current workspace when it is registered, so RET picks the
obvious target.  Filters out tombstoned entries via
`zettel-workspace--live-ws-names': a killed workspace's identity record
survives in the hash for `--ws-dir' callers, but must not surface in an
interactive picker."
  (let* ((known (zettel-workspace--live-ws-names))
         (current (zettel-workspace--ws-current-name))
         (default (and current (member current known) current)))
    (unless known
      (zettel-workspace--log current "elisp.keybindings.read-workspace-none prompt={prompt}" :prompt (prin1-to-string prompt))
      (user-error "No Zettel workspaces registered"))
    (let ((selected (completing-read prompt known nil t nil nil default)))
      (zettel-workspace--log selected "elisp.keybindings.read-workspace selected={selected} known={known}"
                       :selected (prin1-to-string selected) :known (length known))
      selected)))

;; SPC b R -- revert the buffer from disk then eval it as Elisp (fast
;; config reload).
(defun zettel-workspace-revert-and-eval-buffer ()
  "Revert the current buffer from disk, then evaluate it as Elisp."
  (interactive)
  (zettel-workspace--log (zettel-workspace--ws-current-log-name)
                   "elisp.keybindings.revert-and-eval buffer={buffer}" :buffer (buffer-name))
  (revert-buffer :ignore-auto :noconfirm)
  (eval-buffer))

(defun zettel-workspace--reload-config-file ()
  "Return the config.el path to reload for the current workspace.
Prefers `<project-dir>/modules/app/zettel/config.el' when it exists,
so reloading inside a doom-config worktree picks up THAT worktree's
checkout rather than the root copy the module was originally loaded from.
Falls back to the original load path for workspaces that do not vendor
the module."
  (let* ((ws (zettel-workspace--ws-current-name))
         (proj (and ws (zettel-workspace--ws-get ws :project-dir)))
         (candidate (and proj (expand-file-name "modules/app/zettel/config.el" proj))))
    (if (and candidate (file-exists-p candidate))
        candidate
      zettel-workspace--config-file)))

(defun zettel-workspace-reload-config ()
  "Reload the Zettel module config for the current workspace."
  (interactive)
  (let ((file (zettel-workspace--reload-config-file)))
    (zettel-workspace--log (zettel-workspace--ws-current-log-name)
                     "elisp.keybindings.reload-config file={file}" :file file)
    (load-file file)
    (message "[zettel] Reloaded %s" file)))

;;;; ---- Window and panel ------------------------------------------------

(map! :leader :prefix "w" :n "f" #'zettel-workspace-fullscreen-and-focus)

;;;; ---- SPC o : session control -----------------------------------------

(map! :leader
      :desc "Zettel (simple)" "o c" #'zettel-workspace-simple
      :desc "Zettel (deprio)" "o C" #'zettel-workspace
      ;; SPC o C-c is RestartWorkspace and nothing else: the DAEMON owns
      ;; everything the restart entails.  It is always immediate -- there is
      ;; no graceful mode and no prefix argument -- and bounces the
      ;; workspace's shim (session resumed) and webapp page.
      :desc "Restart workspace (shim + page)" "o C-c" #'zettel-workspace-restart-workspace
      :desc "Toggle fullscreen mode (no sidebar, tab bar shown)" "o f" #'zettel-workspace-toggle-fullscreen-mode
      :desc "Claude input" "o v" #'zettel-workspace-focus-input
      :desc "Copy file reference" "o r" #'zettel-workspace-copy-reference
      :desc "Reload webview (rebuilt bundle)" "o l" #'zettel-workspace-frontend-reload-webview
      ;; SPC o L sits on the shifted twin of the reload because the two are
      ;; the same act with different reasons: `o l' remounts a page that is
      ;; where it should be but running an old bundle, `o L' remounts one
      ;; that navigated somewhere else entirely and has no way back.
      :desc "Rescue webview (navigated away)" "o L" #'zettel-workspace-frontend-rescue-webview)

;;;; ---- SPC p : projects -------------------------------------------------

(map! :leader
      (:prefix "p"
       :desc "Switch to workspace" "p" #'zettel-workspace-switch-to-project
       :desc "Switch to any workspace" "P" #'zettel-workspace-switch-to-any-workspace))

;;;; ---- SPC SPC : the other sidebar app -----------------------------------

;; Replaces Doom's `SPC SPC' (find a file in the project): from Workspaces
;; to the chat thread viewed last, from Chat to the workspace selected last.
(map! :leader
      :desc "Switch to the other sidebar app (Workspaces / Chat)" "SPC" #'zettel-workspace-switch-sidebar-app
      :desc "Ask the last thread a question, staying here" "C-SPC" #'zettel-workspace-thread-send-background)

;;;; ---- SPC TAB : workspaces ---------------------------------------------

;; THE MOUSECAT KEYS: `SPC TAB N' and `SPC TAB O' create in the mousecat checkout.
(map! :leader
      (:prefix "TAB"
       :desc "New workspace in mousecat (prompt)" "N" #'zettel-workspace-create-workspace-mousecat
       :desc "New one-shot in mousecat" "O" #'zettel-workspace-create-mousecat-oneshot))

;; THE EXPLANATION-ENGINE KEY is the Chess.com features': bound only while
;; they are on (`zettel-workspace-chesscom-features', daemon.el, loaded first), so
;; a machine without them has no key that can only refuse.
(map! :leader
      :when zettel-workspace-chesscom-features
      (:prefix "TAB"
       :desc "New one-shot in explanation-engine (pick model)" "C-S-o" #'zettel-workspace-create-explanation-engine-oneshot-with-model))

(map! :leader
      (:prefix "TAB"
       :desc "New workspace in a picked repository (prompt and model)" "C-n" #'zettel-workspace-create-workspace-in-repository
       :desc "New workspace in doom (prompt)" "n" #'zettel-workspace-create-workspace
       :desc "Child fork (merges back here)" "c" #'zettel-workspace-fork-workspace
       :desc "Child fork, named (no prompt)" "C" #'zettel-workspace-fork-workspace-static
       :desc "Fork into primary branch" "f" #'zettel-workspace-fork-workspace-into-primary
       :desc "Fork into primary branch, named (no prompt)" "F" #'zettel-workspace-fork-workspace-into-primary-static
       :desc "New one-shot workspace" "o" #'zettel-workspace-create-oneshot
       :desc "New one-shot workspace (pick model)" "C-o" #'zettel-workspace-create-oneshot-with-model
       :desc "New one-shot fixing the current workspace" "M-o" #'zettel-workspace-create-oneshot-for-current-workspace
       :desc "Re-open a finished workspace" "C-r" #'zettel-workspace-open-workspace
       ;; The twins of `SPC j d' and `SPC j x', taking Doom's own
       ;; `+workspace/delete' and `+workspace/kill-session' keys.
       :desc "Finish workspace (delivered or abandoned)" "d" #'zettel-workspace-finish-workspace
       :desc "Kill workspace session (forced; workspace stays open)" "x" #'zettel-workspace-kill-workspace
       :desc "Hide current workspace (off the tab bar)" "h" #'zettel-workspace-hide-workspace
       :desc "Show a backlogged workspace and switch to it" "H" #'zettel-workspace-show-backlogged-workspace
       :desc "Land workspace (deploys, finishes once deployed)" "M" #'zettel-workspace-land-workspace
       :desc "Open most recent workspace" "R" #'zettel-workspace-open-most-recent-workspace
       :desc "Switch to the previously selected workspace or thread" "TAB" #'zettel-workspace-switch-to-previous-workspace
       :desc "Switch to the workspace that most recently finished" "g" #'zettel-workspace-switch-to-last-finished-workspace
       :desc "Switch to this repository's lead workspace" "l" #'zettel-workspace-switch-to-repository-lead
       :desc "Finish workspace, or stop tracking the repository on its lead" "d" #'zettel-workspace-finish-workspace
       :desc "Add project from directory" "p" #'zettel-workspace-add-project-workspace
       :desc "Move workspace onto tab (digit, 0 = 10)" "P" #'zettel-workspace-workspace-move
       ;; Chat threads (threads.el): never on the tab bar, so reached here.
       :desc "New chat thread" "t" #'zettel-workspace-thread-new
       :desc "Open the most recent chat thread" "T" #'zettel-workspace-thread-recent
       :desc "Open a chat thread by name" "." #'zettel-workspace-thread-pick))

;; Tabs follow ROSTER ORDER strictly (the resolver orders them, priority
;; included), so these two are navigation over a given order and never a
;; reordering of it.  The push/pull-tab chords are gone with client-authored
;; ordering; the numerals below are not, because a numeral names a SLOT OF
;; THE DRAWN BAR.
(map! "s-{" #'zettel-workspace-switch-left
      "s-}" #'zettel-workspace-switch-right)

;; The same steps narrowed to the WORKING tabs (those a turn is running in).
(map! "M-s-[" #'zettel-workspace-switch-working-left
      "M-s-]" #'zettel-workspace-switch-working-right)

;; The sidebar's family: the previous / next aunt, else sibling.
(map! "M-s-{" #'zettel-workspace-switch-aunt-previous
      "M-s-}" #'zettel-workspace-switch-aunt-next)

;; The same steps over the SELECTION HISTORY rather than the bar: `s-[' goes
;; to the workspace viewed before, and again to the one before that; `s-]'
;; walks back toward the most recent.  A step records no view, so the
;; history holds still under the walk.
(map! "s-[" #'zettel-workspace-switch-older
      "s-]" #'zettel-workspace-switch-newer)

;;;; ---- M-1 .. M-9 : the tab-bar numerals --------------------------------

;; ONE SOURCE OF TRUTH FOR NAVIGATION: THE DRAWN TAB ORDER.  Doom binds
;; `M-1' .. `M-0' (and, on macOS, `s-1' .. `s-0' -- Command-digit) to
;; `+workspace/switch-to-N', which indexes PERSP-MODE'S
;; perspective list -- Doom's own `main' at slot 0, persp-mode's `none'
;; among them -- so `M-1' landed on the splash screen with no tab
;; highlighted and `M-2' on the FIRST tab.  Every chord here names the tab
;; the DAEMON numbers N (`zettel-workspace--numbered-tab'), the number the bar and
;; the sidebar both paint, so the numerals, the picture and the sidebar
;; cannot disagree.  `s-0' and `M-s-)' are ours
;; too: they run `zettel-workspace-switch-to-last-workspace', the tab at the END of
;; the drawn bar, where Doom's `+workspace/switch-to-final' took persp-mode's
;; last.  `M-0' jumps to the workspace that most recently STARTED a turn,
;; `M-s-0' to the one of the shown workspace's repository that did, and
;; `M-)' to the one that most recently ENDED one.
;;
;; WHY A KEYMAP OF OUR OWN, and not a later `map!' over Doom's.  Doom's
;; numerals are `:g' bindings, i.e. `global-map' entries, and beating a
;; `global-map' entry by rebinding it is a LOAD-ORDER RACE: whoever writes
;; the cell last wins, and a module reload, a Doom upgrade or a `doom sync'
;; reordering can hand it back.  A minor-mode keymap is consulted BEFORE
;; `global-map' whatever order the two were installed in, so the shadowing
;; is structural instead of probabilistic.  It is also the reason the chords
;; are observable in batch: this map is plain data, where `map!' is a no-op
;; stub outside a Doom session.
;;
;; BOTH MODIFIERS, AND AN EVIL INTERCEPT MAP.  Doom binds the Command-digit
;; chords with `:n', i.e. in `evil-normal-state-map', and an evil state map
;; outranks every minor-mode map.  So Command-2 pressed in a normal-state
;; buffer (the webview) ran Doom's `+workspace/switch-to-1' and landed on
;; persp-mode's SECOND perspective -- a different workspace from the bar's
;; second tab whenever the two lists disagree -- while Command-{ and
;; Command-} walked the bar correctly.  The map therefore carries both
;; modifiers and is marked an evil INTERCEPT map for every state, which evil
;; consults before any state map.  The mark is keymap DATA (the
;; `[intercept-state]' entry `evil-make-intercept-map' writes), set when the
;; map is built, so it holds whether evil loads before this module or after.

(defconst zettel-workspace-switch-numeral-modifiers '("M" "s")
  "The modifiers the tab-bar slot chords ride: Meta (Option) and Super (Command).")

(defun zettel-workspace--fill-workspace-numerals-map (map)
  "Bind the tab-bar chords and Doom-navigation remaps into MAP."
  (dolist (modifier zettel-workspace-switch-numeral-modifiers)
    (dotimes (i zettel-workspace-switch-numeral-count)
      (let ((n (1+ i)))
        (define-key map (kbd (format "%s-%d" modifier n))
                    (intern (format "zettel-workspace-switch-to-workspace-%d" n)))))
    (define-key map (kbd (format "%s-0" modifier)) 'zettel-workspace-switch-to-last-workspace))
  ;; `M-0' and `M-)' are the turn-recency jumps; the end of the bar is
  ;; `M-s-)'.  Command-0 keeps the end of the bar.
  (define-key map (kbd "M-0") 'zettel-workspace-switch-to-last-started-workspace)
  (define-key map (kbd "M-)") 'zettel-workspace-switch-to-last-finished-workspace)
  ;; `M-s-0' is `M-0' within the shown workspace's repository.
  (define-key map (kbd "M-s-0") 'zettel-workspace-switch-to-last-started-repository-workspace)
  (define-key map (kbd "M-s-)") 'zettel-workspace-switch-to-last-workspace)
  ;; DOOM'S OWN WORKSPACE NAVIGATION IS REMAPPED, wherever it is bound
  ;; (`SPC TAB [', `SPC TAB ]', `SPC TAB 1'..`9'): those commands switch the
  ;; frame locally over persp-mode's list, and every switch trigger must
  ;; instead REQUEST the switch of the daemon and walk the drawn bar.
  ;; Doom's `+workspace/switch-to-N' is 0-based, the slot chords 1-based.
  (define-key map [remap +workspace/switch-left] 'zettel-workspace-switch-left)
  (define-key map [remap +workspace/switch-right] 'zettel-workspace-switch-right)
  (dotimes (i zettel-workspace-switch-numeral-count)
    (define-key map (vector 'remap (intern (format "+workspace/switch-to-%d" i)))
                (intern (format "zettel-workspace-switch-to-workspace-%d" (1+ i)))))
  (define-key map [remap +workspace/switch-to-final] 'zettel-workspace-switch-to-last-workspace)
  ;; `SPC TAB `' is Doom's `+workspace/other', the previous perspective in
  ;; persp-mode's own history; it agrees with `SPC TAB TAB' instead.
  (define-key map [remap +workspace/other] 'zettel-workspace-switch-to-previous-workspace)
  ;; `evil-make-intercept-map' with no STATE, written as the data it writes.
  (define-key map [intercept-state] 'all))

;; Refilled on EVERY load (`zettel-workspace-refill-keymap'), so a hot reload
;; rebuilds the live map: built inside the `defvar', the `M-0' chord added
;; after Emacs started never reached it.
(defvar zettel-workspace-workspace-numerals-mode-map (make-sparse-keymap)
  "Keymap carrying `M-0\=' .. `M-9\=' and `s-0\=' .. `s-9\=', the bar chords.
`M-1\=' .. `M-9\=' are slots, `M-0\=', `M-s-0\=' and `M-)\=' the turn-recency jumps,
`M-s-)\=' the last tab on the bar.
Built from `zettel-workspace-switch-numeral-count', the modifiers in
`zettel-workspace-switch-numeral-modifiers' and the commands `commands.el\='
generates from the same number, so a chord with no command behind it --
or a command with no chord -- cannot be spelled.  An evil intercept map
for every state; see the commentary above.")

(zettel-workspace-refill-keymap zettel-workspace-workspace-numerals-mode-map
                          #'zettel-workspace--fill-workspace-numerals-map)

(define-minor-mode zettel-workspace-workspace-numerals-mode
  "Make `M-0\=' .. `M-9\=' and `s-0\=' .. `s-9\=' switch to a DRAWN TAB.
The slot is one of the tab bar as drawn.  Global, and enabled by this
module\='s own load, because the chords are about the tab bar rather than
about any one buffer.  Its keymap shadows Doom\='s `global-map\=' numerals
structurally; see the commentary above."
  :global t
  :lighter nil
  :group 'zettel-workspace
  :keymap zettel-workspace-workspace-numerals-mode-map)

(zettel-workspace-workspace-numerals-mode 1)

;;;; ---- SPC j : tell the agent to do a predefined thing -------------------

(map! :leader
      (:prefix ("j" . "claude")
       :desc "Enqueue input as deferred prompt"    "RET" #'zettel-workspace-queue-deferred-prompt
       :desc "Finish workspace (delivered or abandoned)" "d" #'zettel-workspace-finish-workspace
       :desc "Update GitHub PR description"        "r"   #'zettel-workspace-update-pr
       :desc "Rebase branch onto origin/master"    "b"   #'zettel-workspace-rebase-onto-origin-master
       :desc "Push master as a release"            "C-<return>" #'zettel-workspace-push-release
       :desc "Toggle debug logging"                "D"   #'zettel-workspace-toggle-debug
       :desc "Set durable log level"               "L"   #'zettel-workspace-set-log-file-level
       :desc "Toggle verbose to disk"              "V"   #'zettel-workspace-toggle-verbose-to-disk
       :desc "Kill workspace session (forced; workspace stays open)" "x" #'zettel-workspace-kill-workspace
       :desc "Set/clear workspace priority"       "p"   #'zettel-workspace-set-priority
       :desc "Workspace notes"                    "n"   #'zettel-workspace-notes-open
       :desc "Keep-alive to every backlogged workspace" "R"  #'zettel-workspace-send-backlogged-keepalives
       :desc "Reload Zettel config"            "C-r" #'zettel-workspace-reload-config
       :desc "Register repository from file"       "."   #'zettel-workspace-register-repository
       :desc "Bind workspace to a conversation"    "c"   #'zettel-workspace-bind-conversation
       :desc "Toggle persistent wifi mode"         "w"   #'zettel-workspace-persistent-wifi-mode-toggle
       :desc "Toggle remote control (claude.ai)"   "C"   #'zettel-workspace-remote-control-toggle
       (:prefix ("h" . "help")
        :desc "Copy workspace name" "y" #'zettel-workspace-copy-workspace-name)
       (:prefix ("e" . "explain")
        :desc "line/region/hunk (prompt)" "e" #'zettel-workspace-explain-prompt
        :desc "line/region/hunk (canned)" "E" #'zettel-workspace-explain
        (:prefix ("d" . "diff")
         :desc "worktree"    "w" #'zettel-workspace-explain-diff-worktree
         :desc "staged"      "s" #'zettel-workspace-explain-diff-staged
         :desc "uncommitted" "u" #'zettel-workspace-explain-diff-uncommitted
         :desc "HEAD"        "h" #'zettel-workspace-explain-diff-head
         :desc "branch"      "b" #'zettel-workspace-explain-diff-branch))
       (:prefix ("s" "Send predefined input to Claude")
        :desc "create PR (no --self-certified)"        "p"     #'zettel-workspace-create-or-update-pr-no-self-certified
        :desc "create PR"                              "P"     #'zettel-workspace-create-or-update-pr
        :desc "paste: create PR (no --self-certified)"  "C-p"   #'zettel-workspace-create-or-update-pr-no-self-certified-paste
        :desc "paste: create PR"                        "C-S-p" #'zettel-workspace-create-or-update-pr-paste)
       ;; DAEMON ADMIN.  Not host-natured at all -- Emacs is merely today's
       ;; caller for the daemon's own drain and merge-queue controls.
       (:prefix ("a" . "daemon admin")
        :desc "Daemon health"          "h" #'zettel-workspace-daemon-health
        :desc "Session health"         "H" #'zettel-workspace-session-health
        :desc "Schedule drain + exit"  "s" #'zettel-workspace-daemon-shutdown-schedule
        :desc "Cancel scheduled drain" "c" #'zettel-workspace-daemon-shutdown-cancel
        :desc "Shut down now"          "!" #'zettel-workspace-daemon-shutdown-now
        (:prefix ("q" . "merge queue")
         :desc "Pause"  "p" #'zettel-workspace-merge-queue-pause
         :desc "Resume" "r" #'zettel-workspace-merge-queue-resume
         :desc "Evict this workspace" "e" #'zettel-workspace-merge-queue-evict))
       (:prefix ("t" . "tests")
        (:prefix ("r" . "run")
         (:prefix ("t" . "tests")
          :desc "worktree"    "w" #'zettel-workspace-run-tests-worktree
          :desc "staged"      "s" #'zettel-workspace-run-tests-staged
          :desc "uncommitted" "u" #'zettel-workspace-run-tests-uncommitted
          :desc "HEAD"        "h" #'zettel-workspace-run-tests-head
          :desc "branch"      "b" #'zettel-workspace-run-tests-branch)
         (:prefix ("l" . "lint")
          :desc "worktree"    "w" #'zettel-workspace-run-lint-worktree
          :desc "staged"      "s" #'zettel-workspace-run-lint-staged
          :desc "uncommitted" "u" #'zettel-workspace-run-lint-uncommitted
          :desc "HEAD"        "h" #'zettel-workspace-run-lint-head
          :desc "branch"      "b" #'zettel-workspace-run-lint-branch)
         (:prefix ("a" . "all")
          :desc "worktree"    "w" #'zettel-workspace-run-all-worktree
          :desc "staged"      "s" #'zettel-workspace-run-all-staged
          :desc "uncommitted" "u" #'zettel-workspace-run-all-uncommitted
          :desc "HEAD"        "h" #'zettel-workspace-run-all-head
          :desc "branch"      "b" #'zettel-workspace-run-all-branch))
        (:prefix ("a" . "analyze")
         (:prefix ("q" . "quality")
          :desc "worktree"    "w" #'zettel-workspace-test-quality-worktree
          :desc "staged"      "s" #'zettel-workspace-test-quality-staged
          :desc "uncommitted" "u" #'zettel-workspace-test-quality-uncommitted
          :desc "HEAD"        "h" #'zettel-workspace-test-quality-head
          :desc "branch"      "b" #'zettel-workspace-test-quality-branch)
         (:prefix ("c" . "coverage")
          :desc "worktree"    "w" #'zettel-workspace-test-coverage-worktree
          :desc "staged"      "s" #'zettel-workspace-test-coverage-staged
          :desc "uncommitted" "u" #'zettel-workspace-test-coverage-uncommitted
          :desc "HEAD"        "h" #'zettel-workspace-test-coverage-head
          :desc "branch"      "b" #'zettel-workspace-test-coverage-branch)))))

(map! :leader "b R" #'zettel-workspace-revert-and-eval-buffer)
(map! :leader "m e B" #'zettel-workspace-revert-and-eval-buffer)

;; NO `+workspace/kill' ADVICE.  It used to tear an agent session down
;; before the perspective went away, because Emacs owned the session.  It
;; does not: FinishWorkspace ends a workspace, KillWorkspace is the forced
;; death of its session alone, and both are the daemon's.  An advice
;; that killed a session behind the user's persp-kill would now be Emacs
;; inventing a lifecycle decision the contract gives it no say in.

(provide 'keybindings)

;;; keybindings.el ends here
