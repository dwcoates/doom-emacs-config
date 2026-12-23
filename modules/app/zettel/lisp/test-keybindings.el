;;; test-keybindings.el --- ERT tests for Zettel keybindings.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-keybindings.el -f ert-run-tests-batch-and-exit
;;
;; `map!' is a no-op stub under `emacs -Q' (test-helpers.el), so the BINDINGS
;; themselves are not observable here and are not what this file asserts.
;; What it asserts is the half that is: every command a binding names is
;; DEFINED, and every command the overhaul retired is NOT -- a binding
;; pointing at a deleted command is dead on the first keypress, and that is
;; exactly the breakage this suite exists to catch.
;;
;; The two helpers that exist only to serve a binding are tested directly.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- The restart binding says what it does ----

(defconst zettel-workspace-test-keybindings--file
  (expand-file-name "keybindings.el" (file-name-directory
                                      (or load-file-name buffer-file-name)))
  "The keybindings.el under test, resolved at load time.")

(defun zettel-workspace-test-keybindings--source ()
  "Return keybindings.el's text; `map!' is a stub, so the source is what is
observable."
  (with-temp-buffer
    (insert-file-contents zettel-workspace-test-keybindings--file)
    (buffer-string)))

(ert-deftest zettel-workspace-test-keybindings-restart-description-names-shim-and-page ()
  "`SPC o C-c' is described as restarting the shim and the page."
  (should (string-match-p
           (regexp-quote "\"Restart workspace (shim + page)\" \"o C-c\"")
           (zettel-workspace-test-keybindings--source))))

(ert-deftest zettel-workspace-test-keybindings-restart-description-has-no-force-prefix ()
  "There is no forced restart, so no description offers `C-u' for one."
  (should-not (string-match-p (regexp-quote "C-u = force")
                              (zettel-workspace-test-keybindings--source))))

;;;; ---- Every bound command is defined ----

(ert-deftest zettel-workspace-test-keybindings-workspace-verbs-are-defined ()
  "The SPC j / SPC TAB workspace verbs all exist."
  (dolist (cmd '(zettel-workspace-finish-workspace
                 zettel-workspace-land-workspace
                 zettel-workspace-kill-workspace
                 zettel-workspace-open-workspace
                 zettel-workspace-restart-workspace
                 zettel-workspace-create-workspace
                 zettel-workspace-create-workspace-mousecat
                 zettel-workspace-create-workspace-in-repository
                 zettel-workspace-fork-workspace-into-primary
                 zettel-workspace-fork-workspace-into-primary-static
                 zettel-workspace-fork-workspace
                 zettel-workspace-fork-workspace-static
                 zettel-workspace-register-repository
                 zettel-workspace-set-priority
                 zettel-workspace-hide-workspace
                 zettel-workspace-show-backlogged-workspace
                 zettel-workspace-send-backlogged-keepalives))
    (should (commandp cmd))))

(ert-deftest zettel-workspace-test-keybindings-spc-j-R-sends-the-backlogged-keepalives ()
  "`SPC j R' sends a keep-alive to every backlogged workspace."
  (should (string-match-p
           (regexp-quote "\"R\"  #'zettel-workspace-send-backlogged-keepalives")
           (zettel-workspace-test-keybindings--source))))

(ert-deftest zettel-workspace-test-keybindings-spc-j-p-sets-the-priority ()
  "`SPC j p' sets or clears the current workspace's priority."
  (should (string-match-p
           (regexp-quote "\"p\"   #'zettel-workspace-set-priority")
           (zettel-workspace-test-keybindings--source))))

(ert-deftest zettel-workspace-test-keybindings-spc-j-m-is-gone ()
  "The priority moved off `SPC j m p', and nothing else lived under `SPC j m'."
  (should-not (string-match-p (regexp-quote "(\"m\" . \"modify workspace\")")
                              (zettel-workspace-test-keybindings--source))))

(ert-deftest zettel-workspace-test-keybindings-spc-j-C-toggles-remote-control ()
  "`SPC j C' turns the current workspace's remote control over."
  (should (string-match-p
           (regexp-quote "\"C\"   #'zettel-workspace-remote-control-toggle")
           (zettel-workspace-test-keybindings--source))))

(ert-deftest zettel-workspace-test-keybindings-spc-j-C-r-reloads-the-config ()
  "`SPC j C-r' reloads the Zettel config, `SPC j R' being the keep-alives."
  (should (string-match-p
           (regexp-quote "\"C-r\" #'zettel-workspace-reload-config")
           (zettel-workspace-test-keybindings--source))))

(ert-deftest zettel-workspace-test-keybindings-spc-j-C-return-pushes-a-release ()
  "`SPC j C-RET' pushes master as a release, bound as the GUI's `C-<return>'.
`C-RET' would read as `C-m', which no GUI Control+Return ever sends."
  (should (string-match-p
           (regexp-quote "\"C-<return>\" #'zettel-workspace-push-release")
           (zettel-workspace-test-keybindings--source))))

(ert-deftest zettel-workspace-test-keybindings-spc-spc-switches-the-sidebar-app ()
  "`SPC SPC' switches to the sidebar app the rail is not showing."
  (should (string-match-p
           (regexp-quote "\"SPC\" #'zettel-workspace-switch-sidebar-app")
           (zettel-workspace-test-keybindings--source))))

(ert-deftest zettel-workspace-test-keybindings-spc-c-spc-asks-the-last-thread-in-the-background ()
  "`SPC C-SPC' asks the last thread a question without switching to it."
  (should (string-match-p
           (regexp-quote "\"C-SPC\" #'zettel-workspace-thread-send-background")
           (zettel-workspace-test-keybindings--source))))

(ert-deftest zettel-workspace-test-keybindings-thread-send-background-is-defined ()
  "The background thread send the binding names is an interactive command."
  (should (commandp 'zettel-workspace-thread-send-background)))

(ert-deftest zettel-workspace-test-keybindings-sidebar-app-switch-is-defined ()
  "The sidebar-app switch the binding names is an interactive command."
  (should (commandp 'zettel-workspace-switch-sidebar-app)))

(ert-deftest zettel-workspace-test-keybindings-push-release-is-defined ()
  "The release push the binding names is an interactive command."
  (should (commandp 'zettel-workspace-push-release)))

(ert-deftest zettel-workspace-test-keybindings-admin-verbs-are-defined ()
  "The SPC j a daemon-admin commands all exist."
  (dolist (cmd '(zettel-workspace-daemon-health
                 zettel-workspace-session-health
                 zettel-workspace-daemon-shutdown-schedule
                 zettel-workspace-daemon-shutdown-cancel
                 zettel-workspace-daemon-shutdown-now
                 zettel-workspace-merge-queue-pause
                 zettel-workspace-merge-queue-resume
                 zettel-workspace-merge-queue-evict
                 zettel-workspace-persistent-wifi-mode-toggle))
    (should (commandp cmd))))

(ert-deftest zettel-workspace-test-keybindings-oneshot-command-is-defined ()
  "The ONE one-shot command exists: there is no finish to choose between."
  (should (commandp 'zettel-workspace-create-oneshot)))

(ert-deftest zettel-workspace-test-keybindings-oneshot-for-current-workspace-command-is-defined ()
  "The SPC TAB M-o one-shot about the current workspace exists."
  (should (commandp 'zettel-workspace-create-oneshot-for-current-workspace)))

(ert-deftest zettel-workspace-test-keybindings-oneshot-with-model-commands-are-defined ()
  "The SPC TAB C-o and SPC TAB C-S-o model-picking one-shots exist."
  (should (commandp 'zettel-workspace-create-oneshot-with-model))
  (should (commandp 'zettel-workspace-create-explanation-engine-oneshot-with-model)))

(ert-deftest zettel-workspace-test-keybindings-mousecat-oneshot-command-is-defined ()
  "The SPC TAB O one-shot in the mousecat repository exists."
  (should (commandp 'zettel-workspace-create-mousecat-oneshot)))

(ert-deftest zettel-workspace-test-keybindings-help-workspace-is-gone ()
  "The SPC o h help workspace died with the /zettel-help skill."
  (should-not (fboundp 'zettel-workspace-create-help-workspace))
  (should-not (boundp 'zettel-workspace-help-preamble)))

(ert-deftest zettel-workspace-test-keybindings-oneshot-finish-commands-are-gone ()
  "The per-finish one-shot commands died with the finish choice."
  (dolist (cmd '(zettel-workspace-create-oneshot-self-merge
                 zettel-workspace-create-oneshot-open-pr
                 zettel-workspace-create-oneshot-open-pr-reviewed))
    (should-not (fboundp cmd))))

(ert-deftest zettel-workspace-test-keybindings-canned-prompt-commands-are-defined ()
  "The SPC j prompt families all exist."
  (dolist (cmd '(zettel-workspace-explain
                 zettel-workspace-explain-prompt
                 zettel-workspace-update-pr
                 zettel-workspace-rebase-onto-origin-master
                 zettel-workspace-create-or-update-pr
                 zettel-workspace-create-or-update-pr-no-self-certified
                 zettel-workspace-create-or-update-pr-paste
                 zettel-workspace-create-or-update-pr-no-self-certified-paste))
    (should (commandp cmd))))

(ert-deftest zettel-workspace-test-keybindings-diff-scope-commands-are-defined ()
  "Every diff-family scope bound under SPC j exists."
  (dolist (family '("explain-diff" "run-tests" "run-lint" "run-all"
                    "test-quality" "test-coverage"))
    (dolist (scope '("worktree" "staged" "uncommitted" "head" "branch"))
      (should (commandp (intern (format "zettel-workspace-%s-%s" family scope)))))))

(ert-deftest zettel-workspace-test-keybindings-navigation-commands-are-defined ()
  "The navigation and utility commands bound outside SPC j exist."
  (dolist (cmd '(zettel-workspace-switch-to-project
                 zettel-workspace-switch-to-any-workspace
                 zettel-workspace-add-project-workspace
                 zettel-workspace-open-most-recent-workspace
                 zettel-workspace-switch-left
                 zettel-workspace-switch-right
                 zettel-workspace-switch-older
                 zettel-workspace-switch-newer
                 zettel-workspace-switch-to-workspace
                 zettel-workspace-copy-reference
                 zettel-workspace-copy-workspace-name
                 zettel-workspace-revert-and-eval-buffer
                 zettel-workspace-reload-config))
    (should (commandp cmd))))

(ert-deftest zettel-workspace-test-keybindings-recency-walk-chords-are-bound ()
  "`s-[' walks to the workspace viewed before, `s-]' back toward the most recent."
  (should (string-match-p
           (regexp-quote "(map! \"s-[\" #'zettel-workspace-switch-older\n      \"s-]\" #'zettel-workspace-switch-newer)")
           (zettel-workspace-test-keybindings--source))))

(ert-deftest zettel-workspace-test-keybindings-aunt-walk-chords-are-bound ()
  "`M-s-{' walks to the previous aunt, `M-s-}' to the next, each else the sibling."
  (should (string-match-p
           (regexp-quote "(map! \"M-s-{\" #'zettel-workspace-switch-aunt-previous\n      \"M-s-}\" #'zettel-workspace-switch-aunt-next)")
           (zettel-workspace-test-keybindings--source))))

(ert-deftest zettel-workspace-test-keybindings-composer-commands-are-defined ()
  "The composer-local commands input.el binds exist."
  (dolist (cmd '(zettel-workspace-send
                 zettel-workspace-send-with-postfix
                 zettel-workspace-send-with-prefix
                 zettel-workspace-discard-input
                 zettel-workspace-queue-deferred-prompt))
    (should (commandp cmd))))

;;;; ---- Doom's workspace navigation is remapped to the request path ----

(ert-deftest zettel-workspace-test-keybindings-doom-switch-left-is-remapped ()
  "Doom's `+workspace/switch-left' runs the drawn-bar request instead."
  (should (eq (lookup-key zettel-workspace-workspace-numerals-mode-map
                          [remap +workspace/switch-left])
              'zettel-workspace-switch-left)))

(ert-deftest zettel-workspace-test-keybindings-doom-switch-right-is-remapped ()
  "Doom's `+workspace/switch-right' runs the drawn-bar request instead."
  (should (eq (lookup-key zettel-workspace-workspace-numerals-mode-map
                          [remap +workspace/switch-right])
              'zettel-workspace-switch-right)))

(ert-deftest zettel-workspace-test-keybindings-doom-switch-to-n-is-remapped-one-based ()
  "Doom's 0-based `+workspace/switch-to-N' runs slot N+1 of the drawn bar."
  (should (eq (lookup-key zettel-workspace-workspace-numerals-mode-map
                          [remap +workspace/switch-to-0])
              'zettel-workspace-switch-to-workspace-1)))

;;;; ---- The turn-recency chords and the end of the bar ----

(ert-deftest zettel-workspace-test-keybindings-meta-0-jumps-to-the-last-started ()
  "`M-0' jumps to the workspace that most recently started a turn."
  (should (eq (lookup-key zettel-workspace-workspace-numerals-mode-map (kbd "M-0"))
              'zettel-workspace-switch-to-last-started-workspace)))

(ert-deftest zettel-workspace-test-keybindings-meta-super-0-jumps-to-the-repositorys-last-started ()
  "`M-s-0' jumps to the workspace of this repository that most recently started a
turn."
  (should (eq (lookup-key zettel-workspace-workspace-numerals-mode-map (kbd "M-s-0"))
              'zettel-workspace-switch-to-last-started-repository-workspace)))

(ert-deftest zettel-workspace-test-keybindings-meta-close-paren-jumps-to-the-last-finished ()
  "`M-)' jumps to the workspace that most recently ended a turn."
  (should (eq (lookup-key zettel-workspace-workspace-numerals-mode-map (kbd "M-)"))
              'zettel-workspace-switch-to-last-finished-workspace)))

(ert-deftest zettel-workspace-test-keybindings-meta-super-close-paren-is-the-end-of-the-bar ()
  "`M-s-)' switches to the last tab on the bar, what `M-0' used to do."
  (should (eq (lookup-key zettel-workspace-workspace-numerals-mode-map (kbd "M-s-)"))
              'zettel-workspace-switch-to-last-workspace)))

(ert-deftest zettel-workspace-test-keybindings-super-0-stays-the-end-of-the-bar ()
  "`s-0' keeps the end of the bar."
  (should (eq (lookup-key zettel-workspace-workspace-numerals-mode-map (kbd "s-0"))
              'zettel-workspace-switch-to-last-workspace)))

;;;; ---- Every retired command is gone ----

(ert-deftest zettel-workspace-test-keybindings-retired-commands-are-gone ()
  "No binding may name a command the overhaul retired.
A binding pointing at a deleted command is dead on the first keypress,
so the absence is asserted rather than assumed."
  (dolist (cmd '(zettel-workspace-rename-workspace
                 zettel-workspace-hibernate-workspace
                 zettel-workspace-explain-config
                 zettel-workspace-workspace-pull-to-front
                 zettel-workspace-workspace-switch-to-0
                 zettel-workspace-workspace-switch-to-final
                 zettel-workspace-interrupt
                 zettel-workspace-paste-clipboard
                 zettel-workspace-kill-all-workspaces
                 zettel-workspace-create-doom-oneshot-workspace
                 zettel-workspace-create-worktree-workspace
                 zettel-workspace-workspace-merge-current-into-source
                 zettel-workspace-output-next-prompt
                 ;; The kind-specific feed selection steps gave way to the
                 ;; one turn-boundary walk (`M-s-j' / `M-s-k').
                 zettel-workspace-response-select-prev
                 zettel-workspace-response-select-next
                 zettel-workspace-prompt-select-prev
                 zettel-workspace-prompt-select-next
                 zettel-workspace-sidebar-nav-next
                 ;; The jump-chord INSTALLER died with client-authored
                 ;; ordering and stays dead: the numerals are a keymap of
                 ;; data now, not a function that rewrites Doom's bindings.
                 zettel-workspace--install-workspace-jump-overrides))
    (should-not (fboundp cmd))))

(ert-deftest zettel-workspace-test-keybindings-priority-helpers-are-gone ()
  "The local priority picker moved into verbs.el with the verb it serves."
  (dolist (sym '(zettel-workspace--read-priority
                 zettel-workspace--decorate-priority-candidate
                 zettel-workspace--priority-remove-label))
    (should-not (or (fboundp sym) (boundp sym)))))

(ert-deftest zettel-workspace-test-keybindings-installs-no-kill-advice ()
  "The `+workspace/kill' advice is gone.
It used to tear an agent session down before the perspective went away,
because Emacs owned the session. It does not: FinishWorkspace ends a
workspace and KillWorkspace is the forced death of its session alone,
both the daemon's. An advice killing a session behind a
persp-kill would be Emacs inventing a lifecycle decision the contract
gives it no say in."
  (should-not (fboundp 'zettel-workspace--kill-before-workspace-delete)))

(ert-deftest zettel-workspace-test-keybindings-numerals-name-the-drawn-tab-commands ()
  "Every numeral chord resolves to the command for its OWN tab slot.
Unlike the rest of this file the numerals are plain keymap data rather
than a `map!' form, so the binding itself is observable here -- which is
half of why they live on a keymap of the module's own."
  (dotimes (i zettel-workspace-switch-numeral-count)
    (let ((n (1+ i)))
      (should (eq (lookup-key zettel-workspace-workspace-numerals-mode-map
                              (kbd (format "M-%d" n)))
                  (intern (format "zettel-workspace-switch-to-workspace-%d" n))))
      (should (commandp (intern (format "zettel-workspace-switch-to-workspace-%d" n)))))))

(ert-deftest zettel-workspace-test-keybindings-numerals-command-digits-name-the-same-commands ()
  "Command-digit (`s-N\=') runs the SAME slot command as Option-digit (`M-N\=').
On macOS the Command key is Super; Doom binds `s-1\=' .. `s-9\=' to its
persp-indexed switch, so an unclaimed Command-digit landed on the wrong
workspace while Command-{ / Command-} walked the bar correctly."
  (dotimes (i zettel-workspace-switch-numeral-count)
    (let ((n (1+ i)))
      (should (eq (lookup-key zettel-workspace-workspace-numerals-mode-map (kbd (format "s-%d" n)))
                  (lookup-key zettel-workspace-workspace-numerals-mode-map (kbd (format "M-%d" n))))))))

(ert-deftest zettel-workspace-test-keybindings-numerals-are-an-evil-intercept-map ()
  "The numerals map is an evil INTERCEPT map for every state.
Doom binds Command-digit in `evil-normal-state-map\=', which outranks any
minor-mode map; only an intercept map is consulted before evil's state
maps.  The mark is the `[intercept-state]\=' entry `evil-make-intercept-map\='
writes, with `all\=' for every state."
  (should (eq (lookup-key zettel-workspace-workspace-numerals-mode-map [intercept-state]) 'all)))

(ert-deftest zettel-workspace-test-keybindings-numerals-shadow-dooms-own ()
  "A numeral reaches OUR command even with Doom's binding in `global-map'.
Doom binds `M-1' .. `M-0' to `+workspace/switch-to-N', which indexes
persp-mode's perspective list rather than the drawn tab bar. The
shadowing has to be structural: the mode's keymap is consulted before
`global-map' whatever order the two were installed in."
  (let ((saved (current-global-map)))
    (unwind-protect
        (progn
          (use-global-map (copy-keymap saved))
          (define-key (current-global-map) (kbd "M-2") '+workspace/switch-to-1)
          (zettel-workspace-workspace-numerals-mode 1)
          (should (eq (key-binding (kbd "M-2")) 'zettel-workspace-switch-to-workspace-2)))
      (use-global-map saved))))

(defconst zettel-workspace-test-keybindings--source
  (expand-file-name "keybindings.el"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The keybindings source the leader bindings are read off.")

(defun zettel-workspace-test-keybindings--leader-prefix-binding (prefix key)
  "Return the command keybindings.el binds to SPC PREFIX KEY, or nil.
`map!' is a no-op stub under `emacs -Q', so the binding is read off the
SOURCE: every top-level `(map! :leader (:prefix PREFIX ...))' form is
walked for KEY followed by its #\\='COMMAND."
  (let (found)
    (with-temp-buffer
      (insert-file-contents zettel-workspace-test-keybindings--source)
      (goto-char (point-min))
      (condition-case nil
          (while (not found)
            (let ((form (read (current-buffer))))
              (when (and (eq (car-safe form) 'map!) (eq (cadr form) :leader))
                (dolist (group (cddr form))
                  (when (and (consp group) (eq (car group) :prefix)
                             (equal (cadr group) prefix))
                    (let ((tail (member key (cddr group))))
                      (when (and tail (eq (car-safe (cadr tail)) 'function))
                        (setq found (cadr (cadr tail))))))))))
        (end-of-file nil)))
    found))

(ert-deftest zettel-workspace-test-keybindings-spc-p-p-switches-among-current-workspaces ()
  "`SPC p p\=' offers the current and recent workspaces."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "p" "p")
              'zettel-workspace-switch-to-project)))

(ert-deftest zettel-workspace-test-keybindings-spc-p-upper-p-switches-among-every-workspace ()
  "`SPC p P\=' offers every known workspace."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "p" "P")
              'zettel-workspace-switch-to-any-workspace)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-f-forks-into-the-primary-branch ()
  "`SPC TAB f\=' forks the conversation into a top-level workspace."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "f")
              'zettel-workspace-fork-workspace-into-primary)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-f-upper-is-the-named-fork-into-the-primary-branch ()
  "`SPC TAB F\=' is `SPC TAB f\=' asking for a name instead of a prompt."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "F")
              'zettel-workspace-fork-workspace-into-primary-static)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-c-is-the-child-fork ()
  "`SPC TAB c\=' is the child fork, which merges back into the current workspace."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "c")
              'zettel-workspace-fork-workspace)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-c-upper-is-the-named-child-fork ()
  "`SPC TAB C\=' is the child fork asking for a name instead of a prompt."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "C")
              'zettel-workspace-fork-workspace-static)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-upper-o-is-the-mousecat-oneshot ()
  "`SPC TAB O\=' makes a one-shot in the mousecat repository."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "O")
              'zettel-workspace-create-mousecat-oneshot)))

(ert-deftest zettel-workspace-test-keybindings-explanation-engine-keys-are-bound-only-while-chesscom-is-on ()
  "The explanation-engine keys sit in one `map!' gated on
`zettel-workspace-chesscom-features'."
  (let (gated)
    (dolist (form (zettel-workspace-test--file-forms zettel-workspace-test-keybindings--file))
      (when (eq (car-safe form) 'map!)
        (let ((keys (flatten-tree form)))
          (dolist (cmd '(zettel-workspace-create-explanation-engine-oneshot-with-model))
            (when (memq cmd keys)
              (push (cons cmd (equal (seq-take (cdr (member :when form)) 1)
                                     '(zettel-workspace-chesscom-features)))
                    gated))))))
    (should (= (length gated) 1))
    (should (seq-every-p #'cdr gated))))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-ctrl-o-is-the-oneshot-picking-a-model ()
  "`SPC TAB C-o\=' is `SPC TAB o\=' asking for the model."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "C-o")
              'zettel-workspace-create-oneshot-with-model)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-ctrl-shift-o-is-the-explanation-engine-oneshot-picking-a-model ()
  "`SPC TAB C-S-o\=' is the explanation-engine one-shot asking for the model."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "C-S-o")
              'zettel-workspace-create-explanation-engine-oneshot-with-model)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-meta-o-is-the-oneshot-fixing-the-current-workspace ()
  "`SPC TAB M-o=' makes a one-shot about the current workspace, moved off `SPC TAB
C-o='."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "M-o")
              'zettel-workspace-create-oneshot-for-current-workspace)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-c-r-reopens-a-finished-workspace ()
  "`SPC TAB C-r\=' re-opens a finished workspace, moved off `SPC TAB O\='."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "C-r")
              'zettel-workspace-open-workspace)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-c-r-is-described-as-reopening-a-finished-workspace ()
  "`SPC TAB C-r\=' is described as re-opening a FINISHED workspace."
  (should (string-match-p
           (regexp-quote "\"Re-open a finished workspace\" \"C-r\"")
           (zettel-workspace-test-keybindings--source))))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-m-lands-the-workspace ()
  "`SPC TAB M\=' lands the workspace: its deploy, finishing it once deployed."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "M")
              'zettel-workspace-land-workspace)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-m-is-described-as-a-landing ()
  "`SPC TAB M\=' says it deploys and finishes once deployed."
  (should (string-match-p
           (regexp-quote "\"Land workspace (deploys, finishes once deployed)\" \"M\"")
           (zettel-workspace-test-keybindings--source))))

(ert-deftest zettel-workspace-test-keybindings-spc-j-d-finishes-the-workspace ()
  "`SPC j d\=' finishes the workspace, delivered or abandoned."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding '("j" . "claude") "d")
              'zettel-workspace-finish-workspace)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-d-finishes-or-forgets-the-repository ()
  "`SPC TAB d\=' is the finish command, which forgets the repository on its lead."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "d")
              'zettel-workspace-finish-workspace)))

(ert-deftest zettel-workspace-test-keybindings-spc-j-d-is-described-as-a-finish ()
  "`SPC j d\=' says the finish is delivered or abandoned."
  (should (string-match-p
           (regexp-quote "\"Finish workspace (delivered or abandoned)\" \"d\"")
           (zettel-workspace-test-keybindings--source))))

(ert-deftest zettel-workspace-test-keybindings-spc-j-x-kills-the-session ()
  "`SPC j x\=' kills the workspace\='s session."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding '("j" . "claude") "x")
              'zettel-workspace-kill-workspace)))

(ert-deftest zettel-workspace-test-keybindings-spc-j-x-says-the-workspace-stays-open ()
  "`SPC j x\=' says the kill is forced and the workspace stays open."
  (should (string-match-p
           (regexp-quote "\"Kill workspace session (forced; workspace stays open)\" \"x\"")
           (zettel-workspace-test-keybindings--source))))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-d-finishes-the-workspace ()
  "`SPC TAB d\=' finishes the workspace, as `SPC j d\=' does."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "d")
              'zettel-workspace-finish-workspace)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-x-kills-the-session ()
  "`SPC TAB x\=' kills the workspace\='s session, as `SPC j x\=' does."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "x")
              'zettel-workspace-kill-workspace)))

(ert-deftest zettel-workspace-test-keybindings-spc-j-capital-x-is-unbound ()
  "`SPC j X\=' bound the nuke, which is gone with no replacement."
  (should-not (zettel-workspace-test-keybindings--leader-prefix-binding '("j" . "claude") "X")))

(ert-deftest zettel-workspace-test-keybindings-close-and-nuke-commands-are-gone ()
  "The close and the nuke left the contract; their commands left with them."
  (dolist (cmd '(zettel-workspace-close-workspace zettel-workspace-nuke-workspace))
    (should-not (fboundp cmd))))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-h-hides-the-workspace ()
  "`SPC TAB h=' hides the current workspace: off the tab bar, into the sidebar's
backlog."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "h")
              'zettel-workspace-hide-workspace)))

;; `SPC TAB p' is add-project; the swap has no key.
(ert-deftest zettel-workspace-test-keybindings-spc-tab-p-is-add-project ()
  "`SPC TAB p\=' onboards a directory as a workspace."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "p")
              'zettel-workspace-add-project-workspace)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-n-creates-in-doom ()
  "`SPC TAB n\=' creates a workspace in doom from a prompt."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "n")
              'zettel-workspace-create-workspace)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-shift-n-creates-in-mousecat ()
  "`SPC TAB N\=' creates a workspace in mousecat from a prompt."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "N")
              'zettel-workspace-create-workspace-mousecat)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-ctrl-n-creates-in-a-picked-repository ()
  "`SPC TAB C-n\=' creates a workspace in a picked repository with a model."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "C-n")
              'zettel-workspace-create-workspace-in-repository)))

(ert-deftest zettel-workspace-test-keybindings-the-swap-has-no-key ()
  "`zettel-workspace-workspace-swap\=' is no longer bound under `SPC TAB p\='."
  (should-not (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "p")
                  'zettel-workspace-workspace-swap)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-shift-p-is-the-move ()
  "`SPC TAB P=' moves the current workspace onto a drawn tab, the tabs between
shifting over."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "P")
              'zettel-workspace-workspace-move)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-shift-h-shows-a-backlogged-workspace ()
  "`SPC TAB H\=' picks a backlogged workspace, shows it again and switches to it."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "H")
              'zettel-workspace-show-backlogged-workspace)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-tab-switches-to-the-previous ()
  "`SPC TAB TAB=' goes back to the workspace or thread selected before the one
shown."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "TAB")
              'zettel-workspace-switch-to-previous-workspace)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-g-switches-to-the-last-finished ()
  "`SPC TAB g=' jumps to the workspace that most recently went from working to
done."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "g")
              'zettel-workspace-switch-to-last-finished-workspace)))

(ert-deftest zettel-workspace-test-keybindings-spc-tab-l-switches-to-the-repository-lead ()
  "`SPC TAB l\=' jumps to the lead workspace of the shown workspace's repository."
  (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" "l")
              'zettel-workspace-switch-to-repository-lead)))

(ert-deftest zettel-workspace-test-keybindings-doom-other-workspace-is-the-previous ()
  "Doom's `+workspace/other\=' (`SPC TAB `\=') agrees with `SPC TAB TAB\='."
  (should (eq (lookup-key zettel-workspace-workspace-numerals-mode-map [remap +workspace/other])
              'zettel-workspace-switch-to-previous-workspace)))

(ert-deftest zettel-workspace-test-keybindings-m-s-close-paren-switches-to-the-last-tab ()
  "`M-s-)' runs the last-tab command, not Doom's persp-indexed final switch."
  (should (eq (lookup-key zettel-workspace-workspace-numerals-mode-map (kbd "M-s-)"))
              'zettel-workspace-switch-to-last-workspace)))

(ert-deftest zettel-workspace-test-keybindings-s-0-matches-m-s-close-paren ()
  "Command-0 (`s-0\=') runs the SAME command as `M-s-)\='."
  (should (eq (lookup-key zettel-workspace-workspace-numerals-mode-map (kbd "s-0"))
              (lookup-key zettel-workspace-workspace-numerals-mode-map (kbd "M-s-)")))))

(ert-deftest zettel-workspace-test-keybindings-doom-switch-to-final-is-remapped ()
  "Doom's `+workspace/switch-to-final\=', wherever bound, runs the last-tab command."
  (should (eq (lookup-key zettel-workspace-workspace-numerals-mode-map
                          [remap +workspace/switch-to-final])
              'zettel-workspace-switch-to-last-workspace)))

(ert-deftest zettel-workspace-test-keybindings-m-s-close-paren-shadows-dooms-own ()
  "`M-s-)' reaches OUR command even with Doom's final switch in `global-map'."
  (let ((saved (current-global-map)))
    (unwind-protect
        (progn
          (use-global-map (copy-keymap saved))
          (define-key (current-global-map) (kbd "M-s-)") '+workspace/switch-to-final)
          (zettel-workspace-workspace-numerals-mode 1)
          (should (eq (key-binding (kbd "M-s-)")) 'zettel-workspace-switch-to-last-workspace)))
      (use-global-map saved))))

(ert-deftest zettel-workspace-test-keybindings-reload-rebuilds-the-live-numerals-map ()
  "Reloading keybindings.el puts `M-s-)' back on the SAME live keymap object.
A map built inside its `defvar' kept the first load's chords forever, so
`M-s-)', added after Emacs started, never reached the running map."
  ;; Arrange
  (let ((live zettel-workspace-workspace-numerals-mode-map))
    (define-key live (kbd "M-s-)") nil)
    ;; Act
    (load zettel-workspace-test-keybindings--file nil t)
    ;; Assert
    (should (eq zettel-workspace-workspace-numerals-mode-map live))
    (should (eq (lookup-key live (kbd "M-s-)")) 'zettel-workspace-switch-to-last-workspace))))

;;;; ---- The helpers a binding needs ----

(ert-deftest zettel-workspace-test-keybindings-read-known-workspace-defaults-to-current ()
  "RET picks the obvious target: the workspace the user is in."
  (let ((seen-default nil))
    (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("a" "b")))
              ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "b"))
              ((symbol-function 'completing-read)
               (lambda (_p _c &optional _pr _rm _ii _h default)
                 (setq seen-default default) "b")))
      (should (equal (zettel-workspace--read-known-workspace "Pick: ") "b"))
      (should (equal seen-default "b")))))

(ert-deftest zettel-workspace-test-keybindings-read-known-workspace-omits-a-tombstone ()
  "A killed workspace must not surface in an interactive picker."
  (let ((offered nil))
    (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("live")))
              ((symbol-function 'zettel-workspace--ws-current-name) (lambda () nil))
              ((symbol-function 'completing-read)
               (lambda (_p candidates &rest _) (setq offered candidates) "live")))
      (zettel-workspace--read-known-workspace "Pick: ")
      (should (equal offered '("live"))))))

(ert-deftest zettel-workspace-test-keybindings-read-known-workspace-refuses-with-none ()
  "With nothing registered there is nothing to pick."
  (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () nil))
            ((symbol-function 'zettel-workspace--ws-current-name) (lambda () nil)))
    (should-error (zettel-workspace--read-known-workspace "Pick: ") :type 'user-error)))

(ert-deftest zettel-workspace-test-keybindings-reload-prefers-the-worktree-config ()
  "Reloading inside a worktree picks up THAT worktree's checkout."
  (zettel-workspace-test--with-clean-state
    (let* ((root (make-temp-file "zettel-workspace-reload" t))
           (config (expand-file-name "modules/app/zettel/config.el" root)))
      (unwind-protect
          (progn
            (make-directory (file-name-directory config) t)
            (with-temp-file config (insert ";; worktree copy"))
            (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws1")))
              (zettel-workspace--ws-put "ws1" :project-dir root)
              (should (equal (zettel-workspace--reload-config-file) config))))
        (delete-directory root t)))))

(ert-deftest zettel-workspace-test-keybindings-reload-falls-back-to-the-load-path ()
  "A project that does not vendor the module reloads the original copy."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--config-file "/tmp/original/config.el"))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws1")))
        (zettel-workspace--ws-put "ws1" :project-dir "/tmp/no-module-here")
        (should (equal (zettel-workspace--reload-config-file) "/tmp/original/config.el"))))))

(ert-deftest zettel-workspace-test-keybindings-revert-and-eval-reverts-then-evals ()
  "The fast config reload reverts from disk BEFORE evaluating."
  (let ((order nil))
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil))
              ((symbol-function 'revert-buffer) (lambda (&rest _) (push 'revert order)))
              ((symbol-function 'eval-buffer) (lambda (&rest _) (push 'eval order))))
      (with-temp-buffer (zettel-workspace-revert-and-eval-buffer))
      (should (equal (reverse order) '(revert eval))))))

(provide 'test-keybindings)

;;; test-keybindings.el ends here

;;;; ---- Chat threads ----

(ert-deftest zettel-workspace-test-keybindings-spc-tab-chat-threads ()
  "`SPC TAB t\=', `T\=' and `.\=' start, reopen and pick a chat thread."
  (dolist (case '(("t" . zettel-workspace-thread-new)
                  ("T" . zettel-workspace-thread-recent)
                  ("." . zettel-workspace-thread-pick)))
    (should (eq (zettel-workspace-test-keybindings--leader-prefix-binding "TAB" (car case))
                (cdr case)))))
