;;; input-help.el --- Zettel's key and feature help popups -*- lexical-binding: t; -*-

;;; Commentary:

;; THE COMPOSER DRAWS NO HEADER LINE (owner request, 2026-10-31): its
;; Settings and Help buttons are gone, and both stay reachable from the
;; splash, which lists Help and carries the Settings button.
;; `zettel-workspace-input-help' asks for a topic of zettel's help, grouped
;; (Composer, Feed, Workspaces, ...), and opens the shared Zettel popup
;; (popup.el) listing that topic's keys and the features that go with them.
;; The topics cover every binding Zettel sets, not only the composer's.
;;
;; THE KEYS SHOWN ARE READ FROM THE LIVE KEYMAPS, never written down here.
;; A topic names COMMANDS; the popup asks the composer's mode map (with its
;; Evil state maps), the global maps a `[remap ...]' entry defers to, and
;; Doom's leader map which keys run each one.  A rebinding therefore shows
;; up in the popup by construction.  A topic command no map binds is a
;; broken table and is fatal, and test-input-help.el pins both directions:
;; every topic command is bound, and every composer binding is in a topic.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'seq)

(declare-function zettel-workspace-popup-show "popup" (buffer))
(declare-function zettel-workspace-defface "core" (face spec doc &rest args))
(declare-function zettel-workspace-refill-keymap "core" (map fill))
(declare-function zettel-workspace-settings "settings" ())
(defvar zettel-workspace-input-mode-map)
(defvar evil-normal-state-map)
(defvar evil-insert-state-map)
(defvar doom-leader-map)
(defvar doom-leader-key)

(defconst zettel-workspace-input-help--log-scope
  '(:zettel-workspace-central "the composer's help is one fixed table, not workspace-scoped")
  "The log scope every composer-help record is filed under.")

(defconst zettel-workspace-input-help-topics
  '(;; ---- Composer ----
    (:id writing
     :group "Composer"
     :title "Writing prompts"
     :keymaps (zettel-workspace-input-mode-map)
     :bindings ((newline "Insert a newline instead of sending.")
                (zettel-workspace-discard-input "Save the composer to history, then clear it."))
     :features ("A word starting with / completes against the workspace's commands, and a known one turns purple."
                "A word that begins an open workspace's name completes to that name."
                "Only TAB takes a completion: RET closes the completion popup and sends, and C-SPC closes it and does what C-SPC does in the composer."))
    (:id sending
     :group "Composer"
     :title "Sending prompts"
     :keymaps (zettel-workspace-input-mode-map)
     :bindings ((zettel-workspace-send "Send the composer's contents.")
                (zettel-workspace-input-control-return
                 "Send now, past the held prompts and never classified. From an empty composer, send the latest held prompt now, or confirm a standing multi-select's ticks.")
                (zettel-workspace-send-update-response
                 "Update the response the composer's entries answer, as if their branches were highlighted and RET pressed.")
                (zettel-workspace-send-with-prefix "Send with the send prefix prepended."
                                             :variables (zettel-workspace-send-prefix))
                (zettel-workspace-queue-deferred-prompt "Defer the prompt until the current turn ends.")
                (zettel-workspace-interrupt-turn "Interrupt the running turn."))
     :features ("Prompts sent while the daemon is away wait, counted in the mode line, and go out once it is back."))
    (:id editing
     :group "Composer"
     :title "Edit sent prompts"
     :keymaps (zettel-workspace-input-mode-map zettel-workspace-input-selection-mode-map)
     :bindings ((zettel-workspace-turn-boundary-select-next "Select the next (newer) prompt or final response.")
                (zettel-workspace-turn-boundary-select-prev "Select the previous (older) prompt or final response.")
                (zettel-workspace-input-selection-return
                 "On a selected prompt, roll back to it: an empty composer gets the prompt back to edit, words in the composer resend it edited. On a selected response, reply quoting it.")
                (zettel-workspace-rollback-keep-files "Roll back to before the selected prompt, keeping files.")
                (zettel-workspace-input-selection-escape "Clear the feed selection."))
     :features ("With no prompt selected, a rollback cancels the latest prompt."
                "A rollback acts at once, with no question, and keeps files."))
    (:id history
     :group "Composer"
     :title "Prompt history"
     :keymaps (zettel-workspace-input-mode-map)
     :bindings ((zettel-workspace--history-prev "Show the previous (older) history entry.")
                (zettel-workspace--history-next "Show the next (newer) history entry.")
                (zettel-workspace-history-search "Search the whole history and pick an entry."))
     :features ("Every sent prompt is saved to the workspace's history, which survives restarts."
                "Walking past the newest entry restores the draft you were typing."))
    (:id images
     :group "Composer"
     :title "Images"
     :keymaps (zettel-workspace-input-mode-map zettel-workspace--image-marker-map)
     :bindings ((zettel-workspace-attach-clipboard-image "Attach the clipboard's image, even when text rides beside it.")
                (zettel-workspace-input-yank "Paste the clipboard's image, or yank as usual.")
                (zettel-workspace-input-evil-paste-after "Evil's p: the clipboard's image, or paste after.")
                (zettel-workspace-input-evil-paste-before "Evil's P: the clipboard's image, or paste before.")
                (zettel-workspace-input-open-image-at-mouse "Open the clicked image large over the feed."))
     :features ("An image is one character of the prompt: delete, kill or yank it like text."))
    (:id answering
     :group "Composer"
     :title "Answering cards"
     :keymaps (zettel-workspace-input-mode-map)
     :bindings ((zettel-workspace-input-digit "Pick the standing card's numbered choice.")
                (zettel-workspace-input-control-return "Confirm a multi-select's ticked choices.")
                (zettel-workspace-input-insert-escape "Close a standing news digest and leave insert mode."))
     :features ("A digit answers only in an empty composer; anywhere else it is typed as usual."
                "On a multi-select a digit toggles its choice's tick instead of answering."))
    ;; ---- Feed ----
    (:id feed
     :group "Feed"
     :title "Reading the feed"
     :keymaps (zettel-workspace-frontend-webview-mode-map zettel-workspace-input-mode-map
               zettel-workspace-frontend-composer-copy-mode-map)
     :bindings ((zettel-workspace-frontend-copy-selection "Copy the feed's highlighted text.")
                (zettel-workspace-frontend-copy-held "From the composer, copy the words held purple in a response.")
                (zettel-workspace-feed-text-scale-increase "Make the feed's text larger.")
                (zettel-workspace-feed-text-scale-decrease "Make the feed's text smaller.")
                (zettel-workspace-frontend-reload-webview "Reload the feed's page, after a rebuilt bundle.")
                (zettel-workspace-frontend-rescue-webview "Bring a page that navigated away back to the feed."))
     :features ("The zoom changes the feed's text only, never Emacs's own font, and is saved by the daemon."
                "A final response's question mark makes the next prompt a question about it, answered in a new child workspace; click it again to get your draft back."
                "The bubble search keys work while a bubble is selected (Edit sent prompts)."))
    ;; ---- Workspaces ----
    (:id switching
     :group "Workspaces"
     :title "Switching workspaces"
     :keymaps (zettel-workspace-workspace-numerals-mode-map)
     :bindings (((zettel-workspace-switch-to-workspace-1 zettel-workspace-switch-to-workspace-2
                  zettel-workspace-switch-to-workspace-3 zettel-workspace-switch-to-workspace-4
                  zettel-workspace-switch-to-workspace-5 zettel-workspace-switch-to-workspace-6
                  zettel-workspace-switch-to-workspace-7 zettel-workspace-switch-to-workspace-8
                  zettel-workspace-switch-to-workspace-9)
                 "Switch to tab 1 to 9 on the bar, counting from the left; 9 is the last when there are fewer.")
                (zettel-workspace-switch-to-last-workspace "Switch to the last tab on the bar.")
                (zettel-workspace-switch-left "Switch to the tab on the left, wrapping.")
                (zettel-workspace-switch-right "Switch to the tab on the right, wrapping.")
                (zettel-workspace-switch-older "Go back to the workspace viewed before this one.")
                (zettel-workspace-switch-newer "Go forward to the workspace viewed after this one.")
                (zettel-workspace-switch-aunt-previous "Go to the previous sibling of this workspace's parent, else this workspace's previous sibling.")
                (zettel-workspace-switch-aunt-next "Go to the next sibling of this workspace's parent, else this workspace's next sibling.")
                (zettel-workspace-switch-working-left "Go to the previous workspace that is working or was prompted in the last 15 minutes.")
                (zettel-workspace-switch-working-right "Go to the next workspace that is working or was prompted in the last 15 minutes.")
                (zettel-workspace-switch-to-previous-workspace "Switch to the workspace or chat thread selected before this one.")
                (zettel-workspace-switch-to-repository-lead "Switch to the lead workspace of this workspace's repository.")
                (zettel-workspace-switch-sidebar-app "Switch between the last workspace and the last chat thread; a new thread when none was viewed in the last hour.")
                (zettel-workspace-switch-to-last-finished-workspace "Switch to the workspace that most recently finished its turn.")
                (zettel-workspace-switch-to-last-started-workspace "Switch to the workspace that most recently started a turn.")
                (zettel-workspace-switch-to-last-started-repository-workspace "Switch to the workspace of this repository that most recently started a turn.")
                (zettel-workspace-open-most-recent-workspace "Switch to the most recently selected workspace not yet visited this cycle.")
                (zettel-workspace-switch-to-project "Switch to a current or recent workspace, or to a project.")
                (zettel-workspace-switch-to-any-workspace "Switch to any known workspace, opening it first when needed.")))
    (:id creating
     :group "Workspaces"
     :title "Creating workspaces"
     :bindings ((zettel-workspace-create-workspace "New workspace in doom, from a prompt.")
                (zettel-workspace-create-workspace-mousecat "New workspace in mousecat, from a prompt.")
                (zettel-workspace-create-workspace-in-repository "New workspace in a picked repository, from a prompt and a model.")
                (zettel-workspace-create-oneshot "New one-shot workspace, from a commission.")
                (zettel-workspace-create-oneshot-with-model "New one-shot workspace, from a commission and a model.")
                (zettel-workspace-create-oneshot-for-current-workspace "New one-shot that fixes something wrong with this workspace.")
                (zettel-workspace-create-mousecat-oneshot "New one-shot in the mousecat repository.")
                (zettel-workspace-create-explanation-engine-oneshot-with-model "New one-shot in the explanation-engine repository, with a model.")
                (zettel-workspace-fork-workspace "Fork this conversation into a child workspace that merges back here.")
                (zettel-workspace-fork-workspace-static "Fork into a named child workspace, with no prompt.")
                (zettel-workspace-fork-workspace-into-primary "Fork this conversation into a workspace off the main branch.")
                (zettel-workspace-fork-workspace-into-primary-static "Fork into a named workspace off the main branch, with no prompt.")
                (zettel-workspace-add-project-workspace "Add a project from a directory.")
                (zettel-workspace-register-repository "Register the repository a picked file is inside.")
                (zettel-workspace-open-workspace "Re-open a finished workspace.")))
    (:id managing
     :group "Workspaces"
     :title "Managing workspaces"
     :bindings ((zettel-workspace-land-workspace "Land this workspace: deploy its work, and finish it once deployed.")
                (zettel-workspace-hide-workspace "Hide this workspace from the tab bar.")
                (zettel-workspace-show-backlogged-workspace "Show a backlogged workspace again and switch to it.")
                (zettel-workspace-workspace-move "Move this workspace onto the tab at a digit (0 is 10).")
                (zettel-workspace-set-priority "Set or clear this workspace's priority.")
                (zettel-workspace-bind-conversation "Point this workspace at another of its conversations.")
                (zettel-workspace-restart-workspace "Restart this workspace's session and page.")
                (zettel-workspace-finish-workspace "Finish this workspace, its work delivered or abandoned.")
                (zettel-workspace-kill-workspace "Kill this workspace's session by force; the workspace stays open.")
                (zettel-workspace-copy-workspace-name "Copy this workspace's name.")
                (zettel-workspace-notes-open "Open this workspace's notes.")))
    (:id threads
     :group "Workspaces"
     :title "Chat threads"
     :bindings ((zettel-workspace-thread-new "New chat thread, from its first question.")
                (zettel-workspace-thread-recent "Open the chat thread last interacted with.")
                (zettel-workspace-thread-send-background "Ask the chat thread last interacted with a question, without switching to it.")
                (zettel-workspace-thread-pick "Open a chat thread picked by name.")))
    (:id panels
     :group "Workspaces"
     :title "Panels and windows"
     :keymaps (evil-motion-state-map zettel-workspace-popup-mode-map zettel-workspace-open-progress-mode-map)
     :bindings ((zettel-workspace "Hide the agent panels and lower the workspace's priority.")
                (zettel-workspace-simple "Show or hide the agent panels.")
                (zettel-workspace-focus-input "Focus the composer, or go back to the feed from it.")
                (zettel-workspace-fullscreen-and-focus "Focus the composer, or maximize a window that is not an agent's.")
                (zettel-workspace-toggle-fullscreen-mode "Hide the sidebar and show the tab bar, or bring the sidebar back.")
                (zettel-workspace-copy-reference "Copy the current file and line as a reference.")
                (zettel-workspace-popup-quit "Close a Zettel popup, like this one.")
                (quit-window "Close the workspace-opening progress buffer.")))
    ;; ---- Agent commands ----
    (:id explain
     :group "Agent commands"
     :title "Explain"
     :bindings ((zettel-workspace-explain "Explain the current line, region or hunk.")
                (zettel-workspace-explain-prompt "Ask about the current line, region or hunk, with your own words.")
                (zettel-workspace-explain-diff-branch "Explain the branch's changes.")
                (zettel-workspace-explain-diff-head "Explain the last commit.")
                (zettel-workspace-explain-diff-staged "Explain the staged changes.")
                (zettel-workspace-explain-diff-uncommitted "Explain all uncommitted changes.")
                (zettel-workspace-explain-diff-worktree "Explain the unstaged changes.")))
    (:id tests
     :group "Agent commands"
     :title "Tests and lint"
     :bindings ((zettel-workspace-run-tests-branch "Run tests for the branch's changes.")
                (zettel-workspace-run-tests-head "Run tests for the last commit.")
                (zettel-workspace-run-tests-staged "Run tests for the staged changes.")
                (zettel-workspace-run-tests-uncommitted "Run tests for all uncommitted changes.")
                (zettel-workspace-run-tests-worktree "Run tests for the unstaged changes.")
                (zettel-workspace-run-lint-branch "Run lint for the branch's changes.")
                (zettel-workspace-run-lint-head "Run lint for the last commit.")
                (zettel-workspace-run-lint-staged "Run lint for the staged changes.")
                (zettel-workspace-run-lint-uncommitted "Run lint for all uncommitted changes.")
                (zettel-workspace-run-lint-worktree "Run lint for the unstaged changes.")
                (zettel-workspace-run-all-branch "Run lint and tests for the branch's changes.")
                (zettel-workspace-run-all-head "Run lint and tests for the last commit.")
                (zettel-workspace-run-all-staged "Run lint and tests for the staged changes.")
                (zettel-workspace-run-all-uncommitted "Run lint and tests for all uncommitted changes.")
                (zettel-workspace-run-all-worktree "Run lint and tests for the unstaged changes.")
                (zettel-workspace-test-coverage-branch "Analyze test coverage of the branch's changes.")
                (zettel-workspace-test-coverage-head "Analyze test coverage of the last commit.")
                (zettel-workspace-test-coverage-staged "Analyze test coverage of the staged changes.")
                (zettel-workspace-test-coverage-uncommitted "Analyze test coverage of all uncommitted changes.")
                (zettel-workspace-test-coverage-worktree "Analyze test coverage of the unstaged changes.")
                (zettel-workspace-test-quality-branch "Analyze test quality of the branch's changes.")
                (zettel-workspace-test-quality-head "Analyze test quality of the last commit.")
                (zettel-workspace-test-quality-staged "Analyze test quality of the staged changes.")
                (zettel-workspace-test-quality-uncommitted "Analyze test quality of all uncommitted changes.")
                (zettel-workspace-test-quality-worktree "Analyze test quality of the unstaged changes.")))
    (:id prs
     :group "Agent commands"
     :title "Pull requests and releases"
     :bindings ((zettel-workspace-rebase-onto-origin-master "Fetch, then ask the agent to rebase onto origin/master.")
                (zettel-workspace-create-or-update-pr "Ask the agent to create or update the PR.")
                (zettel-workspace-create-or-update-pr-no-self-certified "Ask the agent to create or update the PR, without self-certifying.")
                (zettel-workspace-create-or-update-pr-paste "Insert the create-or-update-PR prompt instead of sending it.")
                (zettel-workspace-create-or-update-pr-no-self-certified-paste
                 "Insert the create-or-update-PR prompt, without self-certifying, instead of sending it.")
                (zettel-workspace-update-pr "Ask the agent to update the PR's description.")
                (zettel-workspace-open-workspace-pr-in-browser "Open this workspace's PR in the browser.")
                (zettel-workspace-push-release "Push master to origin as a release.")))
    ;; ---- Git ----
    (:id magit
     :group "Git"
     :title "Magit"
     :requires (magit magit-diff)
     :keymaps (magit-status-mode-map magit-mode-map magit-file-section-map magit-hunk-section-map
               magit-diff-section-map)
     :bindings ((zettel-workspace-magit-status-workspace "Open magit for this workspace's worktree.")
                (zettel-workspace-magit-status-main-worktree "Open magit for the repository's main worktree.")
                (zettel-workspace-magit-status-quit "Close magit and restore the windows it replaced.")
                (zettel-workspace-magit-open-commit-in-github "Open the commit at point on GitHub.")
                (zettel-workspace-magit-copy-commit-link "Copy a GitHub link to the commit at point.")
                (magit-jump-to-unpushed-to-upstream "Jump to the recent commits.")
                (magit-diff-visit-worktree-file "Visit the file at point, in the worktree.")
                (magit-diff-visit-file "Visit the file at point, at its revision.")
                (magit-diff-visit-file-other-window "Visit the file at point in another window.")))
    ;; ---- Daemon ----
    (:id merge-queue
     :group "Daemon"
     :title "Merge queue"
     :bindings ((zettel-workspace-merge-queue-evict "Take this workspace's merge off the queue.")
                (zettel-workspace-merge-queue-pause "Pause this repository's queue.")
                (zettel-workspace-merge-queue-resume "Resume this repository's queue.")))
    (:id daemon
     :group "Daemon"
     :title "Daemon and health"
     :bindings ((zettel-workspace-daemon-health "Show the daemon's health.")
                (zettel-workspace-session-health "Show this workspace's session health.")
                (zettel-workspace-daemon-shutdown-schedule "Schedule the daemon to drain and exit.")
                (zettel-workspace-daemon-shutdown-cancel "Cancel a scheduled drain.")
                (zettel-workspace-daemon-shutdown-now "Stop the daemon now.")
                (zettel-workspace-send-backlogged-keepalives "Send a keep-alive to every backlogged workspace.")
                (zettel-workspace-persistent-wifi-mode-toggle "Turn persistent wifi mode, for lid-closed operation, on or off.")
                (zettel-workspace-remote-control-toggle "Turn this workspace's remote control, its session reachable from claude.ai, on or off.")))
    (:id config
     :group "Daemon"
     :title "Logging and config"
     :bindings ((zettel-workspace-set-log-file-level "Set the log file's level.")
                (zettel-workspace-toggle-debug "Show or hide debug logging in *Messages*.")
                (zettel-workspace-toggle-verbose-to-disk "Write verbose logging to the log file, or stop.")
                (zettel-workspace-reload-config "Reload Zettel's config.")
                (zettel-workspace-revert-and-eval-buffer "Revert this buffer from disk, then evaluate it as Elisp.")))
    ;; ---- Settings ----
    (:id settings
     :group "Settings"
     :title "Settings page"
     :keymaps (zettel-workspace-settings-mode-map)
     :bindings ((zettel-workspace-settings-toggle-section "Open or shut the section at point.")
                (zettel-workspace-settings-refresh "Draw the page again, reading every key afresh.")
                (zettel-workspace-popup-quit "Close the page."))
     :features ("Click a key to change or remove it, and + to add one; a key is any sequence of keys, ended by ESC."
                "A changed command shows changed, and reset puts its keys back."
                "Changes are saved in settings.eld, in `zettel-directory', and laid over the defaults at every start.")))
  "Every topic of Zettel's help, in menu order.
Each is a plist: `:id' (a symbol), `:group' (the menu's submenu),
`:title' (the menu item's label and the popup's heading), `:keymaps' (the
keymap variables its keys are read from beside the global and leader
maps, by default none), `:requires' (features loaded before they are
read), `:bindings' and `:features'.  A binding is
\(COMMAND DESCRIPTION [:variables (VARIABLE ...)]), COMMAND one command or
a list of commands sharing one row: its keys are read from the live
keymaps when the popup opens, and each VARIABLE whose value shapes what
COMMAND does is shown with its current value.  `:features' are lines
describing what goes with those keys.

Every binding Zettel sets is in a topic, or in
`zettel-workspace-input-help-unlisted-commands': test-input-help.el scans every
binding form of the module and every one of its keymaps.")

(defconst zettel-workspace-input-help-unlisted-commands
  '((zettel-workspace-input-company-return . "RET in the completion popup, described under Writing prompts")
    (zettel-workspace-input-company-control-space . "C-SPC in the completion popup, described under Writing prompts")
    (company-complete-selection . "TAB in the completion popup, described under Writing prompts")
    (isearch-backward . "C-r in a creation prompt's minibuffer, not the composer, described in USER-GUIDE.md")
    (zettel-workspace-prompt-attach-clipboard-image . "C-c C-i in a creation prompt's minibuffer, not the composer, described in USER-GUIDE.md")
    (zettel-workspace-prompt-yank . "Yank in a creation prompt's minibuffer, not the composer, described in USER-GUIDE.md")
    (zettel-workspace-prompt-evil-paste-after . "Evil's p in a creation prompt's minibuffer, not the composer, described in USER-GUIDE.md")
    (zettel-workspace-prompt-evil-paste-before . "Evil's P in a creation prompt's minibuffer, not the composer, described in USER-GUIDE.md")
    (zettel-workspace-verbs-name-minibuffer-exit . "RET in a creation's name minibuffer, not the composer, which checks the name with the daemon before it closes"))
  "Commands Zettel binds that no help topic lists, each with why.")

(defconst zettel-workspace-input-help-button-background "#202020"
  "A help button's fill: a little darker than the sidebar's selected row.
The webapp fills the selected workspace row with `--row-highlight-tint', 69%
of the dark `--card' over `--sidebar-base', plus 4.4% white (#303030); a button
sits between
that and the bar's ground, so it reads as a quieter cousin of the
selection.  test-input-help.el checks it stays between the two, and
webapp/test/styles.test.ts pins the selected row's color.")

(zettel-workspace-defface 'zettel-workspace-input-help-button
  `((t :foreground "#8b8e91" :background ,zettel-workspace-input-help-button-background
       :weight normal :box (:line-width (2 . -1) :style released-button)))
  "Face of one raised button on the splash and the Settings page.
Filled a step above the ground, with grey ink so it stays quieter than the
surrounding text.")

(zettel-workspace-defface 'zettel-workspace-input-help-title
  '((t :inherit bold :height 1.3))
  "Face of a composer help popup's title.")

(zettel-workspace-defface 'zettel-workspace-input-help-section
  '((t :inherit shadow :weight bold))
  "Face of a section heading (Keys, Good to know) in a composer help popup.")

(zettel-workspace-defface 'zettel-workspace-input-help-annotation
  '((t :inherit shadow :slant italic))
  "Face of the Evil state a key in a composer help popup is bound in.")

(zettel-workspace-defface 'zettel-workspace-input-help-variable
  '((t :inherit (shadow button)))
  "Face of a variable named in a composer help popup; clicking describes it.")

;;;; ---- The topic menu -------------------------------------------------

(defun zettel-workspace--input-help-groups ()
  "Return the topics' groups, each (GROUP TOPIC ...), in table order."
  (let (groups)
    (dolist (topic zettel-workspace-input-help-topics)
      (let ((group (assoc (plist-get topic :group) groups)))
        (if group
            (setcdr group (append (cdr group) (list topic)))
          (push (list (plist-get topic :group) topic) groups))))
    (nreverse groups)))

;;;; ---- Finding a command's keys ---------------------------------------

(defun zettel-workspace--input-help-binding-context (topic)
  "Return the live keymaps TOPIC's popup reads keys from.
`:maps' are TOPIC's `:keymaps' as (VARIABLE . MAP) pairs (an Evil state
map rides inside each), loaded first through its `:requires'; `:global'
the (STATE VARIABLE . MAP) triples a `[remap ...]' entry resolves
through, and that are searched themselves (STATE nil for any state);
`:leader' Doom's leader map, and `:leader-key' the key that opens it.
Each map travels with its variable, so a key found in it can be named,
saved and changed (settings.el).  A keymap variable still unbound once
its topic's features are loaded is a broken table, and is fatal."
  (dolist (feature (plist-get topic :requires))
    (require feature))
  (list :maps (mapcar (lambda (variable)
                        (unless (and (boundp variable) (keymapp (symbol-value variable)))
                          (zettel-workspace--fatal zettel-workspace-input-help--log-scope
                                             "elisp.input-help.context: unbound keymap={keymap} topic={topic}"
                                             :keymap variable :topic (plist-get topic :id)))
                        (cons variable (symbol-value variable)))
                      (plist-get topic :keymaps))
        :global (list (cons "insert" (cons 'evil-insert-state-map evil-insert-state-map))
                      (cons "normal" (cons 'evil-normal-state-map evil-normal-state-map))
                      (cons nil (cons 'global-map global-map)))
        :leader doom-leader-map
        :leader-key doom-leader-key))

(defun zettel-workspace--input-help-canonical-key (description)
  "Return DESCRIPTION, a `key-description', with each key under one name.
`<return>' and `<tab>' are the function keys Emacs reads RET and TAB as
in a graphical frame, so a map binding both shows each once, as RET and
TAB."
  (replace-regexp-in-string
   "<\\(return\\|tab\\)>"
   (lambda (match) (if (equal match "<return>") "RET" "TAB"))
   description t t))

(defun zettel-workspace--input-help-state-key (key)
  "Split KEY, a key vector from the composer's map, into (STATE . REST).
Evil keeps a mode map's state bindings under a `normal-state' (and so on)
prefix event, so STATE is that state's name, or nil for a plain binding."
  (let ((first (aref key 0)))
    (if (and (symbolp first)
             (string-match "\\`\\(.+\\)-state\\'" (symbol-name first)))
        (cons (match-string 1 (symbol-name first)) (seq-subseq key 1))
      (cons nil key))))

(defun zettel-workspace--input-help-key-sources (command context)
  "Return where COMMAND's keys in CONTEXT come from, one plist per key.
Each is (:description D :state S :keymap VARIABLE :vector V): D the key
as shown, S the Evil state it is bound in (nil for any), and VARIABLE and
V the keymap variable and the key vector in it whose binding puts it
there, so `(define-key (symbol-value VARIABLE) V nil)' takes it away.
Each map of `:maps' is searched, a `[remap X]' entry standing for X's
keys in the global maps (its V is the remap entry, which every one of
those keys shares); then the global maps, less the keys a map of
`:maps' gives another command (`zettel-workspace--input-help-shadowed-p'), and
the leader."
  ;; Every search names its keymap in a list: given one keymap alone,
  ;; `where-is-internal' searches the global map too, which put Emacs's own
  ;; global keys under every map, the leader's included.
  (let (found)
    (cl-flet ((add (description state variable vector)
                (push (list :description description :state state
                            :keymap variable :vector vector)
                      found)))
      (pcase-dolist (`(,variable . ,map) (plist-get context :maps))
        (dolist (key (where-is-internal command (list map) nil t t))
          (if (eq (aref key 0) 'remap)
              (pcase-dolist (`(,state ,_ . ,global) (plist-get context :global))
                (dolist (target (where-is-internal (aref key 1) (list global) nil t))
                  (add (zettel-workspace--input-help-canonical-key (key-description target))
                       state variable key)))
            (pcase-let ((`(,state . ,rest) (zettel-workspace--input-help-state-key key)))
              (add (zettel-workspace--input-help-canonical-key (key-description rest))
                   state variable key)))))
      (pcase-dolist (`(,state ,variable . ,global) (plist-get context :global))
        (dolist (key (where-is-internal command (list global) nil t t))
          (unless (or (eq (aref key 0) 'remap)
                      (zettel-workspace--input-help-shadowed-p key state command context))
            (add (zettel-workspace--input-help-canonical-key (key-description key))
                 state variable key))))
      (dolist (key (where-is-internal command (list (plist-get context :leader)) nil t))
        (add (concat (plist-get context :leader-key) " "
                     (zettel-workspace--input-help-canonical-key (key-description key)))
             nil 'doom-leader-map key)))
    (nreverse found)))

(defun zettel-workspace--input-help-shadowed-p (key state command context)
  "Non-nil when a map of CONTEXT's `:maps' binds KEY to other than COMMAND.
A global key reaches the topic only where its own maps leave it free: the
composer's RET sends, so the global RET that runs `newline' is not
`newline''s key there.  KEY is read plainly and under STATE's Evil prefix,
both command and insert mode's when STATE is nil."
  (seq-some
   (pcase-lambda (`(,_ . ,map))
     (seq-some (lambda (vector)
                 (let ((binding (lookup-key map vector)))
                   (and binding (not (numberp binding)) (not (keymapp binding))
                        (not (eq binding command)))))
               (cons key (mapcar (lambda (each) (vconcat (vector (intern (concat each "-state"))) key))
                                 (if state (list state) '("normal" "insert"))))))
   (plist-get context :maps)))

(defun zettel-workspace--input-help-group-sources (sources)
  "Return SOURCES grouped by key, as (DESCRIPTION . SOURCES) pairs.
Shortest key first, then alphabetically: a keymap's own order is the
reverse of its definitions, which says nothing to a reader.  Shared by
the help popup and the Settings page (settings.el), so a key reads as
one key wherever it is bound."
  (let (groups)
    (dolist (source sources)
      (let ((group (assoc (plist-get source :description) groups)))
        (if group
            (setcdr group (append (cdr group) (list source)))
          (push (list (plist-get source :description) source) groups))))
    (sort groups (lambda (a b)
                   (let ((x (car a)) (y (car b)))
                     (or (< (length x) (length y))
                         (and (= (length x) (length y)) (string< x y))))))))

(defun zettel-workspace--input-help-group-label (sources)
  "Return the state annotation for one key's SOURCES, or nil for none."
  (zettel-workspace--input-help-state-label
   (mapcar (lambda (source) (plist-get source :state)) sources)))

(defun zettel-workspace--input-help-state-label (states)
  "Return the annotation for a key bound in STATES, or nil for none.
STATES holds nil when the key is bound in any state.  A key reachable in
both command and insert mode needs no annotation."
  (unless (or (memq nil states)
              (and (member "normal" states) (member "insert" states)))
    (mapconcat (lambda (state)
                 (pcase state
                   ("normal" "command mode")
                   ("insert" "insert mode")
                   (_ (concat state " mode"))))
               (sort (delete-dups (copy-sequence states)) #'string<)
               ", ")))

(defun zettel-workspace--input-help-digit-key (key)
  "Return KEY as (PREFIX . DIGIT) when it ends in a lone digit, else nil.
The digit stands alone, or follows a modifier's dash or a space, so M-3
and SPC TAB 3 are digit keys and F13 is not."
  (when (string-match "\\`\\(\\(?:.*[- ]\\)?\\)\\([0-9]\\)\\'" key)
    (cons (match-string 1 key) (string-to-number (match-string 2 key)))))

(defun zettel-workspace--input-help-collapse-digits (keys)
  "Return KEYS with each run of consecutive digit keys as one range key.
KEYS are (KEY . ANNOTATION) pairs.  A run is keys sharing a prefix and an
annotation whose digits climb by one, so M-1 M-2 ... M-9 reads as
\"M-1 … M-9\"; a run of two or more is collapsed."
  (let (out run)
    (cl-flet ((flush ()
                (when run
                  (pcase-let ((`(,prefix ,first ,last ,annotation) run))
                    (push (cons (if (= first last)
                                    (format "%s%d" prefix first)
                                  (format "%s%d … %s%d" prefix first prefix last))
                                annotation)
                          out))
                  (setq run nil))))
      (dolist (key keys)
        (let ((digit (zettel-workspace--input-help-digit-key (car key))))
          (cond ((and digit run
                      (equal (car digit) (nth 0 run))
                      (equal (cdr key) (nth 3 run))
                      (= (cdr digit) (1+ (nth 2 run))))
                 (setf (nth 2 run) (cdr digit)))
                (digit
                 (flush)
                 (setq run (list (car digit) (cdr digit) (cdr digit) (cdr key))))
                (t
                 (flush)
                 (push key out)))))
      (flush))
    (nreverse out)))

(defun zettel-workspace--input-help-keys (command context)
  "Return the keys that run COMMAND in CONTEXT, as (KEY . ANNOTATION) pairs.
COMMAND is one command or a list of commands sharing a row; each must be
bound.
Shortest first, then alphabetically: a keymap's own order is the reverse
of its definitions, which says nothing to a reader.  A key bound in
several states is one pair, annotated with its states
(`zettel-workspace--input-help-state-label', nil for none), and
a run of digits is one range (`zettel-workspace--input-help-collapse-digits').
A command no map binds is a broken help table, and is fatal."
  (zettel-workspace--input-help-collapse-digits
   (mapcar (lambda (group)
             (cons (car group) (zettel-workspace--input-help-group-label (cdr group))))
           (zettel-workspace--input-help-group-sources
            (mapcan (lambda (one)
                      (or (zettel-workspace--input-help-key-sources one context)
                          (zettel-workspace--fatal zettel-workspace-input-help--log-scope
                                             "elisp.input-help.keys: unbound command={command}" :command one)))
                    (if (listp command) (copy-sequence command) (list command)))))))

;;;; ---- The popup ------------------------------------------------------

(defun zettel-workspace--input-help-topic (key value)
  "Return the help topic whose KEY (`:id' or `:title') is VALUE.
No such topic is fatal."
  (or (seq-find (lambda (topic) (equal (plist-get topic key) value)) zettel-workspace-input-help-topics)
      (zettel-workspace--fatal zettel-workspace-input-help--log-scope
                         "elisp.input-help.topic: unknown {key}={value} known={known}"
                         :key key :value (prin1-to-string value) :known (prin1-to-string (mapcar (lambda (topic) (plist-get topic key))
                                           zettel-workspace-input-help-topics)))))

(defconst zettel-workspace-input-help--key-column-max 24
  "The widest key cell a popup row keeps beside its description.
A wider cell puts its description on the next line, at the same column.")

(defun zettel-workspace--input-help-key-cell (keys)
  "Return KEYS, (KEY . ANNOTATION) pairs, as one row's keycaps."
  (mapconcat (lambda (key)
               (concat (propertize (car key) 'face 'help-key-binding)
                       (and (cdr key)
                            (concat " " (propertize (cdr key) 'face 'zettel-workspace-input-help-annotation)))))
             keys "  "))

(defun zettel-workspace--input-help-rows (topic context)
  "Return TOPIC's rows as (CELL DESCRIPTION VARIABLES), keys read from CONTEXT.
Every key and variable is resolved here, before any buffer is touched: a
command no map binds, or a variable that is not bound, is fatal."
  (mapcar (lambda (binding)
            (pcase-let ((`(,command ,description . ,props) binding))
              (let ((variables (plist-get props :variables)))
                (dolist (variable variables)
                  (unless (boundp variable)
                    (zettel-workspace--fatal zettel-workspace-input-help--log-scope
                                       "elisp.input-help.rows: unbound variable={variable} command={command}"
                                       :variable variable :command command)))
                (list (zettel-workspace--input-help-key-cell
                       (zettel-workspace--input-help-keys command context))
                      description variables))))
          (plist-get topic :bindings)))

(defun zettel-workspace--input-help-variable-value (variable)
  "Return VARIABLE's current value as shown: printed, newlines escaped.
Shared by the help popup and the Settings page (settings.el)."
  (let ((print-escape-newlines t))
    (propertize (prin1-to-string (symbol-value variable)) 'face 'font-lock-string-face)))

(defun zettel-workspace--input-help-variable-line (variable)
  "Return VARIABLE's line: its name, a button that describes it, and its value."
  (concat (make-text-button (symbol-name variable) nil
                            'face 'zettel-workspace-input-help-variable
                            'action (lambda (_) (describe-variable variable))
                            'help-echo (concat "mouse-1: describe " (symbol-name variable)))
          ": "
          (zettel-workspace--input-help-variable-value variable)))

(defun zettel-workspace--input-help-insert-row (cell description lines column)
  "Insert a row: CELL, then DESCRIPTION and each of LINES at COLUMN.
The text wraps back to COLUMN, and a CELL too wide for COLUMN
puts DESCRIPTION on the next line.  Shared by the help popup and the
Settings page (settings.el), so their rows are laid out alike."
  (let ((start (point))
        (align `(space :align-to ,column)))
    (insert "  " cell)
    (when (> (+ 2 (string-width cell)) (- column 2))
      (insert "\n"))
    (insert (propertize " " 'display align) description "\n")
    (dolist (line lines)
      (insert (propertize " " 'display align) line "\n"))
    (put-text-property start (point) 'wrap-prefix align)))

(defun zettel-workspace--input-help-key-column (cells)
  "Return the description column for rows whose key cells are CELLS."
  (+ 2 (min zettel-workspace-input-help--key-column-max
            (apply #'max 0 (mapcar #'string-width cells)))
     3))

(defun zettel-workspace--input-help-insert (topic rows)
  "Insert TOPIC's help, with its resolved ROWS, at point."
  (let ((column (zettel-workspace--input-help-key-column (mapcar #'car rows)))
        (features (plist-get topic :features)))
    (insert (propertize (plist-get topic :title) 'face 'zettel-workspace-input-help-title) "\n")
    (when rows
      (insert "\n" (propertize "Keys" 'face 'zettel-workspace-input-help-section) "\n")
      (pcase-dolist (`(,cell ,description ,variables) rows)
        (zettel-workspace--input-help-insert-row
         cell description (mapcar #'zettel-workspace--input-help-variable-line variables) column)))
    (when features
      (insert "\n" (propertize "Good to know" 'face 'zettel-workspace-input-help-section) "\n")
      (dolist (line features)
        (let ((start (point)))
          (insert "  • " line "\n")
          (put-text-property start (point) 'wrap-prefix "    "))))))

(defun zettel-workspace--input-help-buffer (topic context)
  "Return TOPIC's help buffer, filled from CONTEXT and read-only.
Its lines wrap at word boundaries, each under its own column."
  (let* ((rows (zettel-workspace--input-help-rows topic context))
         (buf (get-buffer-create (format "*zettel help: %s*" (plist-get topic :title)))))
    (with-current-buffer buf
      (special-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (zettel-workspace--input-help-insert topic rows))
      (setq-local truncate-lines nil)
      (setq-local line-spacing 0.2)
      (visual-line-mode 1)
      (goto-char (point-min)))
    buf))

(defun zettel-workspace-input-help-show (id)
  "Show help topic ID's keys and features in the shared Zettel popup."
  (let* ((topic (zettel-workspace--input-help-topic :id id))
         (buf (zettel-workspace--input-help-buffer topic (zettel-workspace--input-help-binding-context topic))))
    (zettel-workspace--log zettel-workspace-input-help--log-scope "elisp.input-help.show: id={id} buffer={buffer}"
                     :id id :buffer (buffer-name buf))
    (zettel-workspace-popup-show buf)))

(defun zettel-workspace--input-help-choice (topic)
  "Return TOPIC's name in `zettel-workspace-input-help''s completion: GROUP: TITLE."
  (concat (plist-get topic :group) ": " (plist-get topic :title)))

(defun zettel-workspace-input-help (choice)
  "Show the help topic CHOICE names, read with completion as GROUP: TITLE."
  (interactive
   (list (completing-read "Zettel help: "
                          (mapcar #'zettel-workspace--input-help-choice zettel-workspace-input-help-topics)
                          nil t)))
  (zettel-workspace-input-help-show
   (plist-get (or (seq-find (lambda (topic) (equal (zettel-workspace--input-help-choice topic) choice))
                            zettel-workspace-input-help-topics)
                  (zettel-workspace--fatal zettel-workspace-input-help--log-scope
                                     "elisp.input-help: unknown choice={choice}" :choice (prin1-to-string choice)))
              :id)))

(provide 'input-help)

;;; input-help.el ends here
