;;; input.el --- the host-native composer -*- lexical-binding: t; -*-

;;; Commentary:

;; THE COMPOSER IS HOST-NATIVE.  The webapp runs composer-less; this buffer
;; is where a prompt is written, decorated, gated and submitted, and
;; `zettel-workspace--send' is the one pipeline every send site in the module
;; goes through.
;;
;; THE PIPELINE, in order:
;;
;;   raw text        the user's own words, kept verbatim for history and
;;                   for the posthook scan
;;   prepare-input   host-side COMPOSITION (`zettel-workspace--prepare-input'):
;;                   the metaprompt read-directive prepended inside the
;;                   sentinel markers, the /wor source tag, the prefix and
;;                   postfix send variants.  Composition before submission
;;                   is free; "verbatim" forbids REWRITING what was
;;                   submitted, not composing it.
;;   the gate        `zettel-workspace-host-composer-gate' resolves the LIVE
;;                   arm's composer oneof into one keyword and this file
;;                   draws the FIXED treatment per arm (see
;;                   `zettel-workspace--input-gate-refusals').
;;   UserSaid        the composer's contents IN ORDER: each run of words
;;                   one TextBlock, each pasted image one
;;                   ImageBlock{path, media_type} in its place among them
;;                   (`zettel-workspace--input-said').  The buffer IS the
;;                   composition: an image is one marker character in the
;;                   text (`clipboard-image.el'), never a list kept beside it.
;;   SubmitPrompt    `(:said SAID :idempotency-key UUID :origin ORIGIN
;;                   :workspace REF)'.  All four are required; the origin
;;                   names THIS send site and the workspace ref is the
;;                   daemon-minted echo token, never built from a path.
;;
;; THE ANSWER FORKS AND NOT EVERY FORK IS A FAILURE:
;;
;;   success `turn'            a turn was minted -- clear the input, push
;;                             history, run the posthooks
;;   success `command_panel' / `command_refused' / `command_acted'
;;                             answered, nothing to await -- the webapp
;;                             draws the panel or the refusal card, so
;;                             Emacs logs it and clears the input
;;   success `ask_answered'    the send was a STANDING ASK's typed answer
;;                             (a question's active question, or a
;;                             permission denied with it as the reason);
;;                             no turn, so it is handled like a command
;;                             answer: logged, input cleared
;;   success `response_revising' words of a final response were
;;                             highlighted in the feed as it was sent, so
;;                             it revises that response instead of minting
;;                             a turn: logged, input cleared
;;   error `ask_not_standing'  the ask settled before the typed answer
;;                             reached it: refused, the text is KEPT
;;   error `ask_session_ended' the session that posed the ask is gone, so
;;                             the daemon settled it abandoned: refused,
;;                             the text is KEPT
;;   error `merging'           refused: the text is KEPT so the user can
;;                             resubmit once the merge resolves
;;   transport failure         the daemon never answered: the prompt is
;;                             written to the durable held-prompt ingress
;;                             (`held-ingress.el'), which the daemon
;;                             ingests into its held queue once it serves
;;
;; PROMPT ORIGINS ARE A CLOSED VOCABULARY and every value has exactly ONE
;; production send site, so a stored turn traces back to the exact editor
;; situation that caused it.  `zettel-workspace--input-origins' is the list this
;; file accepts; anything else is refused before a request is built.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'color)

(declare-function zettel-workspace--ws-put "workspace" (ws key val))
(declare-function zettel-workspace-host-report-interaction "host" (ws kind))
(defvar zettel-workspace--prompt-queue-drain-origin)
(declare-function zettel-workspace-webhost-composer-used "webhost" ())
(declare-function zettel-workspace-webhost-dismiss-overlays "webhost" (ws))
(declare-function zettel-workspace-webhost-show-editor-notice "webhost" (ws text))
(declare-function zettel-workspace-prompt-entries-opening "prompt-entries" (label))
(declare-function zettel-workspace-prompt-entries-report-now "prompt-entries" ())
(declare-function zettel-workspace--frontend-webview-buffer-name "frontend" (ws))
(declare-function evil-normal-state "evil-states" (&optional arg))
(declare-function evil-declare-abort-repeat "evil-common" (command))
(declare-function zettel-workspace--now-unix-ms "zettel-workspace-core" ())
(declare-function zettel-workspace--user-message "zettel-workspace-core" (ws fmt args &key detail))
(declare-function zettel-workspace-count-noun "zettel-workspace-core" (n one &optional many))
(declare-function zettel-workspace-refill-keymap "core" (map fill))
(declare-function zettel-workspace--buffer-owner "zettel-workspace-core" (buf))
(declare-function zettel-workspace--with-log-context "zettel-workspace-core"
                  (workspace request-id function))
(declare-function zettel-workspace--register-timer "zettel-workspace-core" (key timer))
(declare-function zettel-workspace--cancel-timer-key "zettel-workspace-core" (key))
(defvar zettel-workspace--log-context-request-id)
(defvar zettel-workspace--log-context-workspace)
(defvar zettel-workspace--global-log-scope)
(declare-function zettel-workspace--meta-wrap "zettel-workspace-core" (text))
(declare-function zettel-workspace--set-buffer-background "zettel-workspace-core" (color))
(declare-function zettel-workspace--ground-swap "zettel-workspace-core" (scope event painted color paint))
(declare-function zettel-workspace--ws-current-name "zettel-workspace-workspace" ())
(declare-function zettel-workspace--ws-current-log-name "zettel-workspace-workspace" ())
(declare-function zettel-workspace--ws-get "zettel-workspace-workspace" (ws key))
(declare-function zettel-workspace--history-push "zettel-workspace-history" (&optional text))
(declare-function zettel-workspace--history-push-discard "zettel-workspace-history" ())
(declare-function zettel-workspace--history-reset "zettel-workspace-history" ())
(declare-function zettel-workspace--history-save "zettel-workspace-history" (ws))
(declare-function zettel-workspace--history-on-change "zettel-workspace-history" (&rest args))
(declare-function zettel-workspace--history-prev "zettel-workspace-history" ())
(declare-function zettel-workspace--history-next "zettel-workspace-history" ())
(declare-function zettel-workspace-history-search "zettel-workspace-history" ())
(declare-function zettel-workspace--history-unsent-head "zettel-workspace-history" ())
(declare-function zettel-workspace--ws-registered-names "zettel-workspace-workspace" ())
;; The history ring's own buffer-local state, declared here because the
;; refusal restore puts it back to its pre-submit value (see
;; `zettel-workspace--input-restore').
(defvar zettel-workspace--input-history)
(defvar zettel-workspace--history-index)
(defvar zettel-workspace--history-navigating)
(defvar zettel-workspace--history-discard-entry)
(declare-function zettel-workspace--on-simple-close "zettel-workspace-panels" (&optional ws))
(declare-function zettel-workspace-host-ref "zettel-workspace-host" (ws))
(declare-function zettel-workspace-verb-retry-vendor-error "verbs" (ws))
(declare-function zettel-workspace-host-conn-or-primary "zettel-workspace-host" (ws))
(declare-function zettel-workspace-command-completion-at-point "command-completion" ())
(declare-function zettel-workspace--command-completion-on-change "command-completion" (beg end len))
(declare-function zettel-workspace--workspace-completion-on-change "workspace-completion" (beg end len))
(declare-function zettel-workspace-workspace-completion-at-point "workspace-completion" ())
(declare-function zettel-workspace-slack-channel-completion-at-point "slack-channel-completion" ())
(declare-function zettel-workspace--slack-channel-completion-on-change "slack-channel-completion" (beg end len))
(declare-function zettel-workspace-host-composer-gate "zettel-workspace-host" (ws))
(declare-function zettel-workspace-host-standing-ask "zettel-workspace-host" (ws))
(declare-function zettel-workspace-rpc-update-question-draft "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-answer-permission "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-host-selection "zettel-workspace-host" (ws))
(declare-function zettel-workspace-link-primary "zettel-workspace-daemon-link" ())
(declare-function zettel-workspace-rpc-submit-prompt "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-update-held-prompt "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-verbs--send "verbs" (rpc conn request &rest keys))
(declare-function zettel-workspace-verbs--conn "verbs" (&optional ws))
(declare-function zettel-workspace-rpc-select-feed-row "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-open-feed-image "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-plan-rollback-sync "zettel-workspace-rpc" (conn request &optional timeout))
(declare-function zettel-workspace-rpc-roll-back "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-rpc-list-rollback-prompts-sync "zettel-workspace-rpc" (conn request &optional timeout))
(declare-function zettel-workspace--format-summary-relative-time "zettel-workspace-prompt-summary" (sent-at &optional now))
(declare-function zettel-workspace-input-attach-image "clipboard-image" (path media-type))
(declare-function zettel-workspace-held-edit-active-p "held-edit" (ws))
(declare-function zettel-workspace-held-edit-commit "held-edit" (ws said snapshot))
(declare-function zettel-workspace-held-edit-cancel "held-edit" (ws))
(declare-function zettel-workspace-rpc-adjust-feed-text-scale "zettel-workspace-rpc" (conn request &rest keys))
(declare-function zettel-workspace-host-handle-refusal "zettel-workspace-host" (ws arm-plist))
(declare-function zettel-workspace-host-route-handover "zettel-workspace-host" (ws arm slug))
(declare-function zettel-workspace-interrupt-turn "zettel-workspace-verbs" (&optional ws))
(declare-function zettel-workspace-held-ingress-write "held-ingress" (ws said origin key &optional delivery))
(declare-function zettel-workspace--kickoff-prompt-summary "zettel-workspace-prompt-summary" (ws raw))
(declare-function evil-insert-state "evil" (&optional arg))
(declare-function zettel-workspace-window--panel-window "window" (kind &optional ws frame))
(declare-function evil-define-key* "evil-core" (state keymap key def &rest bindings))
(declare-function zettel-workspace-bind-feed-zoom-keys "core" (map))
(declare-function evil-normalize-keymaps "evil-core" (&optional state))
(declare-function evil-ex-search-forward "evil-commands" (&optional count))
(declare-function evil-ex-search-backward "evil-commands" (&optional count))
(declare-function zettel-workspace-popup-show "popup" (buffer))
(declare-function zettel-workspace-dividers-fix-fringes "dividers" (buf width))

;;;; ---- Metaprompt on-demand re-read -----------------------------------

;; THE METAPROMPT IS THE SESSION'S SYSTEM PROMPT, and nothing here injects
;; it.  The shim reads `metaprompt.md' out of the canonical doom checkout
;; and hands it to the SDK as a preset append, so the guidelines are
;; re-sent with every request and survive `/clear', `/compact' and resume
;; without anyone re-establishing them.  What remains here is the MANUAL
;; re-read: `zettel-workspace-send-with-metaprompt' and
;; `zettel-workspace--fire-metaprompt-read'.  Neither fires on its own.

(defvar zettel-workspace-metaprompt-file
  (expand-file-name "../metaprompt.md"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Absolute path to the canonical metaprompt source file in this repository.
The .md data file lives as plain text at the module root, one level above
this file's own `lisp/' directory, edited and version-controlled
alongside the code, and is read at session spawn by the shim.  It is
ALSO the path the on-demand read-directive names.  Captured at file-load
time because `load-file-name' is only bound during load.")

(defcustom zettel-workspace-command-prefix
  (with-temp-buffer
    (insert-file-contents zettel-workspace-metaprompt-file)
    (buffer-string))
  "Canonical metaprompt content, loaded from `zettel-workspace-metaprompt-file'.
Nil disables the on-demand re-read entirely."
  :type '(choice (const :tag "Disabled" nil) string)
  :group 'zettel-workspace)

(defcustom zettel-workspace-command-prefix-template
  "Please re-read the Zettel metaprompt at %s and follow it for this request."
  "Format string for the on-demand metaprompt read-directive.
%s is replaced with the metaprompt path the workspace should read."
  :type 'string
  :group 'zettel-workspace)

(defvar zettel-workspace--command-prefix
  (format zettel-workspace-command-prefix-template zettel-workspace-metaprompt-file)
  "The read-directive for the canonical metaprompt path.
Pre-formatted once so the common case costs no formatting.")

(defcustom zettel-workspace-send-postfix "\n what do you think? do NOT code, just analyze."
  "String appended to input when sending via `zettel-workspace-send-with-postfix'."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-send-prefix "just answer, dont take action: "
  "String prepended to input when sending via `zettel-workspace-send-with-prefix'."
  :type 'string
  :group 'zettel-workspace)

;;;; ---- The input buffer ------------------------------------------------

;; THE GROUND HAS ONE OWNER: its `:set'.  Every surface that wears it (each
;; composer and its border, every minibuffer and echo area, a hidden frame's
;; dividers and edge) registers a painter on
;; `zettel-workspace-input-background-painters', and every change made through
;; Custom (`setopt', `customize-set-variable', a reload applying a changed
;; default, `custom-reevaluate-setting') runs them all.  Each painter swaps
;; its own previous remap out, so a repaint never stacks on the last.

(defconst zettel-workspace--input-ground-log-scope
  '(:zettel-workspace-central "the ground is one color for every workspace")
  "The central log scope the ground's change record is written under.")

(defvar zettel-workspace-input-background-painters nil
  "Functions that repaint every surface wearing
`zettel-workspace-input-background'.
Each is called with no arguments after the ground changes, the new value
already in force.  Each owner file adds its painter at load.")

(defun zettel-workspace--input-background-set (symbol value)
  "Set SYMBOL, the ground, to VALUE and repaint every surface wearing it.
The `:set' of `zettel-workspace-input-background', so it is the one place a
change of the ground takes effect."
  (zettel-workspace--info zettel-workspace--input-ground-log-scope
                    "elisp.input.ground-set symbol={symbol} color={color} from={from} painters={painters}"
                    :symbol symbol :color value :from (prin1-to-string (and (boundp symbol) (default-value symbol)))
                    :painters (prin1-to-string zettel-workspace-input-background-painters))
  (set-default symbol value)
  (run-hooks 'zettel-workspace-input-background-painters))

(defcustom zettel-workspace-input-background "#1a1713"
  "The input buffer's background, a #rrggbb hex string.
The webapp's dark `--sidebar-ground' (webapp/src/styles.css), the one
ground the sidebar, the footer and the composer share: the input window
is the host-native composer, so it wears that color too (owner request,
2026-11-02).  The token is `color-mix(in srgb, #1d1a16 88%, #000000)',
which WebKit paints as #1a1713 (warmed by owner ruling, 2026-12-19).
Changed through Custom, every surface wearing it is repainted
\=(`zettel-workspace--input-background-set').  The first definition paints
nothing: each surface paints itself as it is made."
  :type 'string
  :initialize #'custom-initialize-default
  :set #'zettel-workspace--input-background-set
  :group 'zettel-workspace)

;;;; ---- The composer's border ----------------------------------------------
;;
;; THE COMPOSER WEARS A THIN BORDER (owner request, 2026-11-02): one pixel,
;; a little lighter than its ground, between it and the feed above, the
;; sidebar to its left and the minibuffer below.  The lines between windows
;; are frame-level faces painted the ground (dividers.el), so no divider
;; can be lighter around the composer alone.  The composer draws the border
;; inside its own window instead: its header line and mode line are each a
;; one-pixel row of the border's color, and both its fringes are one pixel
;; wide and painted it.  The text is held off the left fringe by a stretch
;; of ground, so it sits where the eight-pixel fringe used to put it.

(defconst zettel-workspace--input-border-log-scope
  '(:zettel-workspace-central "a composer's border is drawn before it belongs to a workspace")
  "The central log scope the composer's border record is written under.")

(defconst zettel-workspace-input-border-lift 0.05
  "How far the composer's border is mixed from its ground toward white, 0..1.
The border's color is derived from `zettel-workspace-input-background' alone, so
retuning the ground moves the border with it.")

(defconst zettel-workspace-input-border-width 1
  "The border's width in pixels: each fringe's width, each line's height.")

(defconst zettel-workspace-input-text-inset 8
  "The pixels between the composer's left edge and its text, border included.")

(defconst zettel-workspace-input-fill-lift 0.03
  "How far the composer's own fill is mixed from the ground toward white, 0..1.
Only the composer's text area wears it, so it reads a little lighter than
the sidebar, the footer and the mode line, which keep the ground itself.")

(defun zettel-workspace--input-lifted-ground (lift)
  "Return `zettel-workspace-input-background' mixed LIFT of the way toward white.
The result is a #rrggbb hex string, mixed channel by channel as the
webapp's srgb `color-mix' would.  A ground that is not a #rrggbb string
breaks the defcustom's contract and signals an error."
  (let ((ground zettel-workspace-input-background))
    (unless (and (stringp ground) (string-match-p "\\`#[0-9a-fA-F]\\{6\\}\\'" ground))
      (error "zettel: input background %S is not a #rrggbb hex string" ground))
    (apply #'format "#%02x%02x%02x"
           (mapcar (lambda (start)
                     (let ((channel (string-to-number (substring ground start (+ start 2)) 16)))
                       (round (+ (* (- 1 lift) channel) (* lift 255)))))
                   '(1 3 5)))))

(defun zettel-workspace--input-border-color ()
  "Return the composer's border color, a #rrggbb hex string.
The ground lifted `zettel-workspace-input-border-lift' of the way toward white."
  (zettel-workspace--input-lifted-ground zettel-workspace-input-border-lift))

(defun zettel-workspace--input-fill-color ()
  "Return the composer's text-area color, a #rrggbb hex string.
The ground lifted `zettel-workspace-input-fill-lift' of the way toward white."
  (zettel-workspace--input-lifted-ground zettel-workspace-input-fill-lift))

(defun zettel-workspace--input-border-line ()
  "Return the composer's border line: one row as wide as the selected window.
Its header line and mode line each show it, and redisplay evaluates it
with the composer's window selected, so it spans that window exactly."
  (propertize " "
              'face (list :background (zettel-workspace--input-border-color))
              'display `(space :width (,(window-pixel-width))
                               :height (,zettel-workspace-input-border-width))))

(defconst zettel-workspace--input-border-line-format
  '(:eval (zettel-workspace--input-border-line))
  "The composer's header line and mode line: its border's top and bottom rows.")

(defun zettel-workspace--input-draw-border ()
  "Draw the composer's border in the current buffer.
Its header and mode lines become the border's top and bottom rows, its
fringes the border's sides, held at `zettel-workspace-input-border-width'
through every window change (`zettel-workspace-dividers-fix-fringes'), and
its text is inset by a stretch of ground on every screen line."
  (let ((color (zettel-workspace--input-border-color))
        (inset (propertize " " 'display
                           `(space :width (,(- zettel-workspace-input-text-inset
                                               zettel-workspace-input-border-width))))))
    (zettel-workspace--log zettel-workspace--input-border-log-scope
                     "elisp.input.border buffer={buffer} color={color} width={width}"
                     :buffer (buffer-name) :color color :width zettel-workspace-input-border-width)
    (setq-local header-line-format zettel-workspace--input-border-line-format
                mode-line-format zettel-workspace--input-border-line-format
                line-prefix inset
                wrap-prefix inset)
    (zettel-workspace--input-paint)
    (zettel-workspace-dividers-fix-fringes (current-buffer) zettel-workspace-input-border-width)))

(defvar-local zettel-workspace--input-painted nil
  "The (GROUND . COOKIES) this composer was painted with, or nil.")

(defun zettel-workspace--input-paint-remaps (_ground)
  "Remap the current buffer to the composer's fill, with its border's fringes.
The default and fringe wear the fill (`zettel-workspace--input-fill-color'),
a little lighter than the ground, then the fringe, the border's sides,
wears the border color over it.  Returns the three remaps' cookies.
The ground is `zettel-workspace-input-background', which the fill derives from."
  (append (zettel-workspace--set-buffer-background (zettel-workspace--input-fill-color))
          (list (face-remap-add-relative 'fringe :background (zettel-workspace--input-border-color)))))

(defun zettel-workspace--input-paint ()
  "Paint the current composer its ground and its border's sides.
A composer already painted the fill the ground now derives is left as it
is; one painted another fill, from a changed ground OR a changed
derivation after a reload, has those remaps taken back first
(`zettel-workspace--ground-swap')."
  (setq zettel-workspace--input-painted
        (zettel-workspace--ground-swap zettel-workspace--input-ground-log-scope
                                 "elisp.input.paint"
                                 zettel-workspace--input-painted
                                 (zettel-workspace--input-fill-color)
                                 #'zettel-workspace--input-paint-remaps)))

(defun zettel-workspace--input-composers ()
  "Return every live composer buffer."
  (seq-filter (lambda (buf) (eq (buffer-local-value 'major-mode buf) 'zettel-workspace-input-mode))
              (buffer-list)))

(defun zettel-workspace--input-paint-all ()
  "Paint every composer buffer the current ground.
The border's top and bottom rows derive their color at redisplay, so
the repaint reaches them with the fringes."
  (dolist (buf (zettel-workspace--input-composers))
    (with-current-buffer buf
      (zettel-workspace--input-paint))))

(defun zettel-workspace--input-draw-border-all ()
  "Draw every composer's border as this load's code draws it.
A composer keeps what the code it was made under drew (a reload never
runs its mode again), so one made before the border was drawn has
none.  Each is drawn again: its lines, fringes and inset set anew,
its remaps swapped (`zettel-workspace--input-paint')."
  (dolist (buf (zettel-workspace--input-composers))
    (with-current-buffer buf
      (zettel-workspace--input-draw-border))))

(add-hook 'zettel-workspace-input-background-painters #'zettel-workspace--input-paint-all)

(defvar-local zettel-workspace-input-waiting nil
  "The composer's held-prompt waiting line, or nil.
\"N prompts waiting for the daemon\" while prompts this workspace's
composer could not hand to a live daemon sit in the durable ingress
(`held-ingress.el'), which is the only writer.  It is the count's RECORD,
re-read to decide whether the line changed.  No view draws it: the page
draws the held prompts themselves.")

(defun zettel-workspace--input-waiting (ws)
  "Return WS's composer's waiting line, or nil (also with no composer)."
  (let ((buf (zettel-workspace--input-buffer ws)))
    (and buf (buffer-local-value 'zettel-workspace-input-waiting buf))))

(defun zettel-workspace--input-set-waiting (ws text)
  "Set WS's composer waiting line to TEXT (nil clears it).
The page is told nothing: a held prompt is no failure, and an editor
notice says only a refusal or a failure (`zettel-workspace--input-notify')."
  (let ((buf (zettel-workspace--input-buffer ws)))
    (zettel-workspace--info ws "elisp.input.waiting ws={ws} text={text} buffer={buffer}" :ws ws :text (prin1-to-string text) :buffer (and buf t))
    (when buf
      (with-current-buffer buf
        (setq zettel-workspace-input-waiting text)))))

(define-derived-mode zettel-workspace-input-mode fundamental-mode "Agent Input"
  "Major mode for the host-native composer buffer."
  ;; THE COMPOSER HAS NO MODE LINE (owner ruling, 2026-10-31).  What it said
  ;; of a refusal or a failure is an editor notice the page's footer draws
  ;; (`zettel-workspace--input-notify'), and the line it took is the composer's.
  ;; NOR A HEADER LINE (owner request, 2026-10-31): the Settings and Help
  ;; buttons that filled it are reachable from the splash.  Both rows are
  ;; now one pixel of the composer's border, and show nothing else.
  ;; Buffer-local, so no other window loses its lines.
  (zettel-workspace--input-draw-border)
  ;; Widen the fill column so wrapped prose and `fill-paragraph' reflow to
  ;; 150 columns rather than the 70-column default.
  (setq-local fill-column 150)
  ;; Soft-wrap long input lines at word boundaries.  With
  ;; `evil-respect-visual-line-mode' set in init.el, `visual-line-mode' also
  ;; moves Evil's `j'/`k'/`0'/`$' by screen line, `gj'/`gk' by logical line.
  ;; The composer's normal-state `<up>'/`<down>' history keys still win over
  ;; Doom's motion-state screen-line `[up]'/`[down]', since evil consults
  ;; normal-state maps before motion-state ones.
  (visual-line-mode 1)
  ;; Intentionally unlogged: `after-change-functions' runs per keystroke, so
  ;; logging it would overwhelm the durable input/send lifecycle diagnostics.
  (add-hook 'after-change-functions #'zettel-workspace--history-on-change nil t)
  ;; AN EDIT THE USER MAKES IS THEIR INTERACTION WITH THE WORKSPACE
  ;; (`zettel-workspace--input-typed-on-change'); per keystroke, so unlogged here.
  (add-hook 'after-change-functions #'zettel-workspace--input-typed-on-change nil t)
  ;; A WORD STARTING WITH `/' completes against the workspace's runtime,
  ;; and a known one is marked purple (command-completion.el).
  (add-hook 'completion-at-point-functions #'zettel-workspace-command-completion-at-point nil t)
  (add-hook 'after-change-functions #'zettel-workspace--command-completion-on-change nil t)
  ;; A WORD STARTING WITH `#' completes against the user's Slack channels,
  ;; and a known one is marked purple (slack-channel-completion.el).
  (add-hook 'completion-at-point-functions #'zettel-workspace-slack-channel-completion-at-point nil t)
  (add-hook 'after-change-functions #'zettel-workspace--slack-channel-completion-on-change nil t)
  ;; A WORD THAT BEGINS AN OPEN WORKSPACE'S NAME completes to it, and a
  ;; whole one is marked purple like a known command (workspace-completion.el).
  (add-hook 'completion-at-point-functions #'zettel-workspace-workspace-completion-at-point nil t)
  (add-hook 'after-change-functions #'zettel-workspace--workspace-completion-on-change nil t)
  ;; Only `TAB' takes a company completion (`zettel-workspace--input-use-company-map').
  (add-hook 'company-mode-hook #'zettel-workspace--input-use-company-map nil t)
  ;; A KEY OR A CLICK IN THE COMPOSER CLOSES every popup the pointer raised
  ;; in the sidebar or a page (`zettel-workspace-webhost-composer-used').
  (add-hook 'post-command-hook #'zettel-workspace-webhost-composer-used nil t)
  ;; EVERY `RET' IN THE COMPOSER CLOSES the overlays over the feed
  ;; (`zettel-workspace--input-return-dismisses').
  (add-hook 'pre-command-hook #'zettel-workspace--input-return-dismisses nil t)
)

(defun zettel-workspace--input-typed-on-change (&rest _)
  "Report the composer edit just made as the user\='s interaction with it.
An edit made for a command the user ran (`this-command' non-nil) is the
user typing into the workspace\='s composer: a key, a paste, a history
recall, an undo.  Text the editor inserts by itself (a restored draft, a
held prompt put back, an answer the daemon pushed) runs under no command,
and reports nothing.  `zettel-workspace-host-report-interaction' sends only what
the roster does not already say, so a run of keys costs one report."
  (when this-command
    (when-let* ((ws (zettel-workspace--buffer-owner (current-buffer))))
      (zettel-workspace-host-report-interaction ws :composer-typed))))

(defun zettel-workspace--input-buffer (ws)
  "Return WS's live input buffer, or nil."
  (let ((buf (zettel-workspace--ws-get ws :input-buffer)))
    (and buf (buffer-live-p buf) buf)))

(defun zettel-workspace--input-has-draft-p (ws)
  "Return non-nil when WS's composer holds text beyond whitespace."
  (when-let* ((buf (zettel-workspace--input-buffer ws)))
    (with-current-buffer buf
      (not (string-blank-p (buffer-string))))))

(defun zettel-workspace--input-save-to-history (ws &optional discard)
  "Save the current composer's contents to WS's prompt history.
DISCARD non-nil saves as the discard does
(`zettel-workspace--history-push-discard').
THE ONE SAVE a composer makes before its contents are replaced, shared by
the discard (`zettel-workspace-discard-input') and a rollback's refill
(`zettel-workspace--input-rollback-done'): push the text (a blank or repeated
one is skipped), stop any history browsing, and persist the ring."
  (if discard (zettel-workspace--history-push-discard) (zettel-workspace--history-push))
  (zettel-workspace--history-reset)
  (zettel-workspace--history-save ws))

;;;; ---- Filling the composer from what a person said -------------------

(defun zettel-workspace--input-said-parts (said)
  "Return SAID's blocks as composer PARTS, and what cannot be one.
The answer is the plist (:parts LIST :dropped N).  PARTS are in SAID's
order (see `zettel-workspace--input-parts'): each text block its words, two
adjacent text blocks joined by a newline, and each image by host PATH
the plist `(:path :media-type)'.  An image by URL, or any other block,
cannot be put into the composer, and is counted in N instead."
  (let ((parts nil)
        (dropped 0)
        (after-text nil))
    (dolist (block (plist-get (plist-get said :content) :blocks))
      (pcase (plist-get block :arm)
        (:text
         (let ((text (plist-get (plist-get block :value) :text)))
           (if after-text
               (setcar parts (concat (car parts) "\n" text))
             (push text parts))
           (setq after-text t)))
        (:image
         (let* ((image (plist-get block :value))
                (location (plist-get image :location)))
           (if (eq (plist-get location :arm) :path)
               (progn
                 (push (list :path (plist-get (plist-get location :value) :path)
                             :media-type (plist-get image :media-type))
                       parts)
                 (setq after-text nil))
             (cl-incf dropped))))
        (_ (cl-incf dropped))))
    (list :parts (nreverse parts) :dropped dropped)))

(defun zettel-workspace--input-fill-said (ws buf said parts)
  "Replace composer BUF's contents with SAID's PARTS, for WS.
PARTS come from `zettel-workspace--input-said-parts': each string is inserted
as words and each image is attached in its place, as a pasted one is."
  (with-current-buffer buf
    (let ((zettel-workspace--history-navigating t))
      (erase-buffer)
      (dolist (part parts)
        (if (stringp part)
            (insert part)
          (zettel-workspace-input-attach-image (plist-get part :path)
                                         (plist-get part :media-type))))
      (goto-char (point-max))
      (zettel-workspace--log ws "elisp.input.filled ws={ws} turn-blocks={turn_blocks} parts={parts}"
                       :ws ws :turn_blocks (length (plist-get (plist-get said :content) :blocks))
                       :parts (length parts)))))

(defun zettel-workspace-discard-input ()
  "Save current input to history, clear the buffer, and enter insert state.
When the most recent history item is one an earlier discard added and is a
substring of this input, it is replaced by this input instead of a new item
being pushed.  While the composer is editing a held prompt this is also the
edit's CANCEL: the held prompt keeps its content and the queue resumes
\(`zettel-workspace-held-edit-cancel')."
  (interactive)
  (let ((ws (zettel-workspace--ws-current-name))
        (input-len (buffer-size)))
    (zettel-workspace--log ws "elisp.input.discard ws={ws} input-len={input_len}" :ws ws :input_len input-len)
    (when (zettel-workspace-held-edit-active-p ws)
      (zettel-workspace-held-edit-cancel ws))
    (zettel-workspace--input-save-to-history ws t)
    (erase-buffer)
    (when (fboundp 'evil-insert-state) (evil-insert-state))))

;;;; ---- Unsent input across an Emacs restart ----------------------------

;; WHAT A COMPOSER HELD WHEN IT DIED IS THERE WHEN IT COMES BACK.  At
;; shutdown every workspace's non-empty composer is saved to its history
;; exactly as `zettel-workspace-discard-input' saves it
;; (`zettel-workspace--input-save-to-history' with DISCARD), which leaves that text
;; as the UNSENT head of the ring (history.el), and so is the composer of a
;; workspace the editor closes because the roster stopped marking it held
;; (`zettel-workspace-roster--tear-down-tab').  When the composer is born again its
;; unsent head is put back in it.  Nothing is sent either way.

(defun zettel-workspace--input-save-unsent (ws)
  "Save WS's composer contents as the discard does, when there are any.
Run as the composer dies: at Emacs's shutdown, and when the editor closes
the workspace.
Returns `saved', `empty' or `no-composer'."
  (let ((buf (zettel-workspace--input-buffer ws)))
    (cond
     ((null buf)
      (zettel-workspace--log-verbose ws "elisp.input.save-unsent ws={ws} outcome=no-composer" :ws ws)
      'no-composer)
     ((string-empty-p (string-trim (with-current-buffer buf (buffer-string))))
      (zettel-workspace--log ws "elisp.input.save-unsent ws={ws} outcome=empty" :ws ws)
      'empty)
     (t
      (with-current-buffer buf
        (zettel-workspace--input-save-to-history ws t))
      (zettel-workspace--info ws "elisp.input.save-unsent ws={ws} outcome=saved input-len={input_len}"
                        :ws ws :input_len (buffer-size buf))
      'saved))))

(defun zettel-workspace-input-save-all-on-shutdown ()
  "Save every workspace's non-empty composer to its history, for `kill-emacs-hook'.
One workspace's failure is recorded at error and does not stop the others
or the shutdown."
  (dolist (ws (zettel-workspace--ws-registered-names))
    (condition-case err
        (zettel-workspace--input-save-unsent ws)
      (error
       (zettel-workspace--error ws "elisp.input.shutdown-save-failed ws={ws} err={err}" :ws ws :err (prin1-to-string err))))))

(defun zettel-workspace--input-restore-unsent (ws)
  "Put WS's unsent history head into its composer, never over standing text.
Run once the composer's history is restored.  Returns `restored',
`occupied', `none' or `no-composer'."
  (let ((buf (zettel-workspace--input-buffer ws)))
    (if (null buf)
        (progn
          (zettel-workspace--warn ws "elisp.input.restore-unsent ws={ws} outcome=no-composer" :ws ws)
          'no-composer)
      (with-current-buffer buf
        (let ((unsent (zettel-workspace--history-unsent-head)))
          (cond
           ((null unsent)
            (zettel-workspace--log ws "elisp.input.restore-unsent ws={ws} outcome=none" :ws ws)
            'none)
           ((> (buffer-size) 0)
            (zettel-workspace--info ws "elisp.input.restore-unsent ws={ws} outcome=occupied standing-len={standing_len} unsent-len={unsent_len}"
                              :ws ws :standing_len (buffer-size) :unsent_len (length unsent))
            'occupied)
           (t
            (let ((zettel-workspace--history-navigating t))
              (insert unsent))
            (zettel-workspace-prompt-entries-report-now)
            (zettel-workspace--info ws "elisp.input.restore-unsent ws={ws} outcome=restored input-len={input_len}"
                              :ws ws :input_len (length unsent))
            'restored)))))))

;;;; ---- The composer notice ---------------------------------------------
;;
;; THE NOTICE IS THE PAGE'S TO DRAW.  The composer has no mode line, so a
;; notice is handed to the workspace's page through its web view, and its
;; footer draws it over its activity line for five seconds
;; (webapp/src/footer/editor-notice.ts).  It travels through Emacs, never the
;; daemon, because most notices are raised exactly when the daemon cannot be
;; reached.  Emacs keeps no copy and runs no timer: the page lets it lapse.
;;
;; A NOTICE SAYS A REFUSAL, A REJECTION OR A FAILURE, never that something
;; went as asked (owner ruling, 2026-12-22): it covers what the footer was
;; saying.  What went as asked is recorded in the log alone.

(defun zettel-workspace--input-notify (ws text)
  "Hand TEXT to WS's page as an editor notice, drawn for five seconds.
TEXT says a refusal, a rejection or a failure, and nothing else.
Recorded at INFO with whether the host took it: a workspace with no page in
the host yet has nowhere to draw it."
  (if (zettel-workspace-webhost-show-editor-notice ws text)
      (zettel-workspace--info ws "elisp.input.notice ws={ws} text={text} outcome=sent" :ws ws :text (prin1-to-string text))
    (zettel-workspace--info ws "elisp.input.notice ws={ws} text={text} outcome=no-page" :ws ws :text (prin1-to-string text))))

(defun zettel-workspace--input-flash (ws text)
  "Show TEXT as WS\='s composer notice, in its page\='s footer."
  (zettel-workspace--input-notify ws text))

;;;; ---- Images in the composer ------------------------------------------

(defconst zettel-workspace--input-image-marker-property 'zettel-workspace-image-marker
  "Text property naming one composer character as an attached IMAGE.
Its value is the plist `(:path ABSOLUTE-PATH :media-type MIME)'.
`clipboard-image.el' inserts one such character per image, drawn as the
image itself, and `zettel-workspace--input-parts' reads each one back as an
image in its place among the words -- so the image is SENT as its own
`ImageBlock' and never as words.  A marker riding the words would leave
the agent reading a filename it was never meant to see.

THE BUFFER IS THE ONLY RECORD.  There is no attachment list kept beside
the text: deleting the character detaches the image, killing and yanking
it moves the image, and the order the user composed is the order the
characters stand in.  A list kept beside the text could disagree with it.

Declared here, in the file that loads first and does the reading, so one
name serves both sides.")

(defun zettel-workspace--input-parts ()
  "Return the current composer's contents as ordered PARTS.
See `zettel-workspace--input-string-parts', which reads the buffer's text."
  (zettel-workspace--input-string-parts (buffer-string)))

(defun zettel-workspace--input-string-parts (text)
  "Return TEXT, a string carrying image markers, as ordered PARTS.
Each part is a string of words or an image plist `(:path :media-type)',
in TEXT\='s order; adjacent words form one string.  EVERY marker character
is its own image, even when two neighbors carry the same plist (a yanked
copy of an image shares its original's).  The ONE reader of image
markers: the composer's buffer and a creation prompt's minibuffer text
\=(`zettel-workspace-verbs--said') are both read here."
  (let ((pos 0)
        (end (length text))
        (parts nil))
    (while (< pos end)
      (let ((image (get-text-property pos zettel-workspace--input-image-marker-property text))
            (next (next-single-property-change
                   pos zettel-workspace--input-image-marker-property text end)))
        (if image
            (dotimes (_ (- next pos)) (push image parts))
          (push (substring-no-properties text pos next) parts))
        (setq pos next)))
    (nreverse parts)))

(defun zettel-workspace--input-parts-text (parts)
  "Return the words of PARTS, every image left out."
  (apply #'concat (seq-filter #'stringp parts)))

(defun zettel-workspace--input-parts-images (parts)
  "Return the images of PARTS, in order."
  (seq-remove #'stringp parts))

(defun zettel-workspace--input-image-present-p (path)
  "Return non-nil when the image file at PATH still exists.
The ONE existence check an image in the composer is judged by -- how it
is drawn (`zettel-workspace--image-decorate') and whether it may be sent
\(`zettel-workspace--input-refuse-missing-images') -- so the two never disagree."
  (file-exists-p path))

(defun zettel-workspace--input-refuse-missing-images (ws parts)
  "Refuse to send PARTS for WS when an image among them has no file any more.
An image whose worktree was deleted is drawn as no longer available, and
sending it would only have the vendor refuse the whole turn; so the send
stops HERE, before the composer is touched, naming each missing file.
Recorded at info -- a deleted worktree is the user's own act -- and
signalled as a `user-error'."
  (let ((missing (seq-remove #'zettel-workspace--input-image-present-p
                             (mapcar (lambda (image) (plist-get image :path))
                                     (zettel-workspace--input-parts-images parts)))))
    (when missing
      (zettel-workspace--info ws "elisp.input.send-refused-missing-images ws={ws} paths={paths}" :ws ws :paths (prin1-to-string missing))
      (user-error "zettel: %s no longer available (%s); delete %s to send"
                  (if (cdr missing) "these images are" "this image is")
                  (mapconcat #'file-name-nondirectory missing ", ")
                  (if (cdr missing) "them" "it")))))

(defun zettel-workspace-input-attachments (&optional ws)
  "Return the images in a composer, in order.
With WS, reads WS's composer; without it, THIS buffer.  Read from the
buffer's own text, because the text is the only record of them."
  (zettel-workspace--input-parts-images
   (if ws (zettel-workspace--read-input-parts ws) (zettel-workspace--input-parts))))

;;;; ---- Feed selection (reply to a response, roll back to a prompt) -------
;;
;; The feed's SELECTION, command-mode side.  In the composer, `M-s-j'/`M-s-k'
;; (normal and insert state) step through the turn boundaries: the prompts a
;; rollback can reach and the final responses, walked together in feed
;; order.  A selected final response is what the next prompt sent replies to,
;; and a selected prompt is what the rollback keys roll back to;
;; escape-twice clears it.  The DAEMON owns the selection per workspace: it knows the ordered
;; rows, so it COMPUTES where a step lands (from no selection an older step
;; starts at the newest row and a newer one at the oldest; older wraps past
;; the oldest, and newer past the newest ends the selection, returning the
;; feed to its tail, so the next newer rolls round to the oldest), pushes the result to the webapp and to
;; the host watch, and applies its own selection when a prompt is sent.
;; Emacs sends only the MOVE, and reads which KIND of row is selected off the
;; host watch (`zettel-workspace-host-selection') for the escape state machine.
;; A click in the webview selects too, and any landed bubble can be selected
;; that way (the `:bubble' kind); the host watch reports every change the
;; same way, whoever made it.  While anything is selected,
;; `zettel-workspace-input-selection-mode' stands: `RET' rolls back to a selected
;; prompt, or sends the composer as a reply to any other selected bubble
;; (`zettel-workspace-input-selection-return').  Every other key, the composer's
;; own searches included, keeps its ordinary meaning.

(defconst zettel-workspace--input-selection-escape-warning
  "selection: press escape again to clear the selection"
  "The minibuffer WARNING shown on the FIRST command-mode escape.
No y/n confirmation -- a plain warning that a SECOND consecutive escape
clears the selection, so the user reads it before anything is cleared.")

(defconst zettel-workspace--input-selection-flash-prefixes
  '((:turn-boundary . "selection")
    (:clear . "selection"))
  "The composer-flash prefix each `SelectFeedRow' move speaks under.")

(defconst zettel-workspace--input-selection-nothing-selectable-flashes
  '((:turn-boundary . "selection: no prompt or final response to select"))
  "The composer flash when a step finds no row of its kind to select.")

(defun zettel-workspace--input-selection-active-p (ws)
  "Return non-nil when WS's feed has a row selected, as the host watch said."
  (memq (zettel-workspace-host-selection ws) '(:response :prompt :bubble)))

(defvar zettel-workspace-input-selection-mode-map (make-sparse-keymap)
  "Keymap of `zettel-workspace-input-selection-mode'.
`RET' in every state.")

(defun zettel-workspace--input-fill-selection-map (map)
  "Bind MAP's plain `RET', which emacs state reads.
The evil states read the auxiliary maps
`zettel-workspace--input-selection-bind-keys'
fills, which outrank the composer's own `RET'."
  (define-key map (kbd "RET") #'zettel-workspace-input-selection-return))

;; Refilled on every load, BEFORE the evil binder below, so a reload drops a
;; removed binding and the evil auxiliary maps are rebuilt on top.
(zettel-workspace-refill-keymap zettel-workspace-input-selection-mode-map
                          #'zettel-workspace--input-fill-selection-map)

(define-minor-mode zettel-workspace-input-selection-mode
  "The composer's behavior while a feed row is selected.
`RET' acts on the selected row (`zettel-workspace-input-selection-return').
Turned on and off by `zettel-workspace--input-selection-changed'
alone, so it stands exactly while the daemon's selection does."
  :keymap zettel-workspace-input-selection-mode-map)

(defun zettel-workspace--input-selection-bind-keys ()
  "Bind the selection mode's `RET' in its Evil auxiliary maps.
Normal and insert state."
  (evil-define-key* '(normal insert) zettel-workspace-input-selection-mode-map
    (kbd "RET") #'zettel-workspace-input-selection-return))

(defun zettel-workspace-input-selection-return ()
  "Act on the selected bubble with `RET'.
A selected prompt a rollback can reach is rolled back to, keeping files.
With the composer empty that is exactly `C-c C-RET': the composer holds
the rolled-back prompt again.  With words in the composer the prompt is
RESENT in the same call with those words whole
\(`zettel-workspace--input-resend').  Any other selected bubble (a final
response in particular) is replied to: the composer is sent, and the
daemon quotes the selected bubble ahead of it."
  (interactive)
  (let* ((ws (zettel-workspace--ws-current-name))
         (kind (zettel-workspace-host-selection ws))
         (resend (and (eq kind :prompt) (zettel-workspace--input-resend ws))))
    (zettel-workspace--info ws "elisp.input.selection-return ws={ws} kind={kind} resend={resend}"
                      :ws ws :kind (prin1-to-string kind) :resend (prin1-to-string (and resend (plist-get (plist-get resend :edit) :arm))))
    (cond
     (resend (zettel-workspace--input-rollback ws :keep-files nil resend))
     ((eq kind :prompt) (zettel-workspace-rollback-keep-files))
     (t (zettel-workspace-send)))))

;;;; ---- Resending a selected prompt, and answering a response's branch ----
;;
;; `RET' on a selected prompt rolls back to it and resends it with the
;; composer's words, in the rollback's own call (RollBackRequest.resend).
;; A click on a prompt's entry in the webview never reaches the composer
;; (owner ruling, 2026-10-24): it reveals the response node the entry
;; answers, which is the webview's alone.

(defun zettel-workspace-input-compose-entry (ws label)
  "Open a blank entry answering LABEL at the end of WS's composer.
Called when the reader clicked a response's branch in the webview (the
host watch's `compose_entry'): the entry opens on a line of its own after
whatever the composer holds, with `LABEL - ' (`zettel-workspace-prompt-entries-
opening'), and the keyboard goes to the composer in insert state with
point right after it.  A workspace with no composer has nothing to open
an entry in: recorded, and nothing changes."
  (let ((buf (zettel-workspace--input-buffer ws)))
    (if (null buf)
        (zettel-workspace--warn ws "elisp.input.compose-entry-no-composer ws={ws} label={label}" :ws ws :label label)
      (with-current-buffer buf
        (goto-char (point-max))
        (unless (bolp) (insert "\n"))
        (insert (zettel-workspace-prompt-entries-opening label)))
      (zettel-workspace--info ws "elisp.input.compose-entry ws={ws} label={label}" :ws ws :label label)
      (let ((win (zettel-workspace-input-focus-for-reply ws)))
        (when win
          (set-window-point win (with-current-buffer buf (point-max))))))))

(defun zettel-workspace--input-resend (ws)
  "Return what WS's composer resends in a rollback's place, or nil when empty.
A plist (:raw RAW :said SAID :key KEY :origin :user-sent :edit EDIT): the
composer's words RAW (as a send prepares them, SAID), a fresh idempotency
KEY, and EDIT, the whole SAID.  Nil when the composer holds nothing to
send, so `RET' only rolls back."
  (let* ((parts (zettel-workspace--read-input-parts ws))
         (raw (zettel-workspace--input-parts-text parts))
         (images (zettel-workspace--input-parts-images parts)))
    (unless (and (string-empty-p (string-trim raw)) (null images))
      (zettel-workspace--input-refuse-missing-images ws parts)
      (let ((said (zettel-workspace--input-said (zettel-workspace--prepare-input-parts ws parts nil))))
        (list :raw raw :said said :key (zettel-workspace--uuid) :origin :user-sent
              :edit (list :arm :whole :value (list :said said)))))))

(with-eval-after-load 'evil
  (zettel-workspace--input-selection-bind-keys))

(defun zettel-workspace--input-selection-changed (ws)
  "Follow WS's selection as the host watch last pushed it.
Turns `zettel-workspace-input-selection-mode' on or off in WS's composer.
A workspace with no composer has nothing to follow."
  (let ((buf (zettel-workspace--input-buffer ws))
        (active (zettel-workspace--input-selection-active-p ws)))
    (zettel-workspace--log ws "elisp.input.selection-changed ws={ws} active={active} composer={composer}"
                     :ws ws :active (and active t) :composer (and buf t))
    (when buf
      (with-current-buffer buf
        (zettel-workspace-input-selection-mode (if active 1 -1))
        (when (fboundp 'evil-normalize-keymaps) (evil-normalize-keymaps))))))

(defun zettel-workspace-input-focus-for-reply (ws)
  "Select WS's composer window in insert state, to type a reply.
Called when the reader's click in the webview selected a final response
\(the host watch's `final_response_clicked').  Only a composer already on
the selected frame is focused: a gated workspace has none, and mounting
panels from a click would move the layout, so either is recorded and left
alone.  Returns the composer window when it took the keyboard, else nil."
  (let ((win (zettel-workspace-window--panel-window :input ws)))
    (if (not win)
        (progn
          (zettel-workspace--info ws "elisp.input.focus-for-reply ws={ws} outcome=no-composer-window" :ws ws)
          nil)
      (select-window win)
      (with-current-buffer (window-buffer win)
        (when (fboundp 'evil-insert-state) (evil-insert-state)))
      (zettel-workspace--info ws "elisp.input.focus-for-reply ws={ws} outcome=focused window={window}" :ws ws :window (prin1-to-string win))
      win)))

;;;; ---- A highlight in a response sets the draft aside ----
;;
;; WORDS HIGHLIGHTED IN A RESPONSE make the next prompt about them, so the
;; composer is cleared for that prompt: what it held is saved to history as
;; the discard saves it (`zettel-workspace--input-set-aside') and kept here.  The
;; next composer send the daemon accepts puts it back
;; (`zettel-workspace--input-accepted'), and the history item the set-aside added
;; is taken out of the ring, since the draft is in the composer again.  A
;; highlight while a draft is already set aside leaves the composer alone:
;; what it holds is the reply being written to the highlight.

(defvar-local zettel-workspace--input-highlight-draft nil
  "The draft a highlight set aside, as `zettel-workspace--input-set-aside' answered
it.
Nil when no draft is set aside.")

(defun zettel-workspace-input-text-highlighted (ws)
  "Set WS's composer draft aside: the reader highlighted words in a response.
A workspace with no composer has nothing to set aside, and a draft already
set aside is kept (see the commentary above).  Every outcome is recorded
at INFO."
  (let ((buf (zettel-workspace--input-buffer ws)))
    (cond
     ((null buf)
      (zettel-workspace--info ws "elisp.input.text-highlighted ws={ws} outcome=no-composer" :ws ws))
     ((buffer-local-value 'zettel-workspace--input-highlight-draft buf)
      (zettel-workspace--info ws "elisp.input.text-highlighted ws={ws} outcome=draft-already-aside" :ws ws))
     (t
      (with-current-buffer buf
        (setq zettel-workspace--input-highlight-draft (zettel-workspace--input-set-aside ws))
        (zettel-workspace--info ws "elisp.input.text-highlighted ws={ws} outcome={outcome} draft-len={draft_len} entry={entry}"
                          :ws ws :outcome (if zettel-workspace--input-highlight-draft 'set-aside 'empty)
                          :draft_len (length (plist-get zettel-workspace--input-highlight-draft :text))
                          :entry (and (plist-get zettel-workspace--input-highlight-draft :entry) t)))))))

(defun zettel-workspace--input-restore-highlight-draft (ws)
  "Put WS's draft a highlight set aside back in its composer, after a send.
Run when the daemon accepts a prompt sent from the composer.  The history
item the set-aside added is removed from the ring and the ring persisted.
A composer the reader has typed into since the send keeps its words: the
draft is let go, still in history.  Answers `restored', `composer-busy',
or nil when nothing was set aside or WS has no composer."
  (let* ((buf (zettel-workspace--input-buffer ws))
         (draft (and buf (buffer-local-value 'zettel-workspace--input-highlight-draft buf))))
    (when draft
      (with-current-buffer buf
        (setq zettel-workspace--input-highlight-draft nil)
        (if (not (string-empty-p (buffer-string)))
            (progn
              (zettel-workspace--info ws "elisp.input.highlight-draft ws={ws} outcome=composer-busy composer-len={composer_len}"
                                :ws ws :composer_len (buffer-size))
              'composer-busy)
          (insert (plist-get draft :text))
          (dolist (win (get-buffer-window-list buf nil t))
            (set-window-point win (point-max)))
          (zettel-workspace-prompt-entries-report-now)
          (let ((entry (plist-get draft :entry)))
            (when entry
              (setq zettel-workspace--input-history (delq entry zettel-workspace--input-history))
              (when (eq zettel-workspace--history-discard-entry entry)
                (setq zettel-workspace--history-discard-entry nil))
              (zettel-workspace--history-reset)
              (zettel-workspace--history-save ws))
            (zettel-workspace--info ws "elisp.input.highlight-draft ws={ws} outcome=restored draft-len={draft_len} entry-removed={entry_removed}"
                              :ws ws :draft_len (buffer-size) :entry_removed (and entry t)))
          'restored)))))

;;;; ---- A question about a final response ----
;;
;; A FINAL RESPONSE'S QUESTION-MARK CONTROL in the webview toggles the
;; daemon's question about it (AskAboutResponse).  The daemon holds the
;; question, and a prompt sent while it stands is sent to the home
;; repository's main workspace (SubmitPromptQuestionSent).  The composer
;; follows each transition the host stream pushes
;; (HostWorkspaceResponseQuestion):
;;
;;   asked      the draft is saved to history (as the discard saves it, so
;;              the up arrow brings it back), set aside, and cleared;
;;   moved      the question moved to another response: nothing changes;
;;   withdrawn  what the composer holds is saved to history and the draft
;;              set aside is put back;
;;   taken      a sent prompt took the question: the draft set aside is let
;;              go (it is already in history) and the composer is untouched.
;;
;; The keyboard goes to the composer, in insert state, on every transition
;; but `taken'.  The composer's copy of whether a question stands is used for
;; ONE thing only: registering for the fork's create progress before a send
;; (`zettel-workspace--input-submit'), so the create's stages are shown.  Where the
;; prompt goes is the daemon's call alone.

(defvar-local zettel-workspace--input-question-standing nil
  "Non-nil while the daemon holds a question about a final response, as pushed.")

(defvar-local zettel-workspace--input-question-draft nil
  "The composer contents the standing question set aside, nil when none were.
Kept with its text properties, so an image in the draft comes back too.")

(defun zettel-workspace--input-question-standing-p (ws)
  "Non-nil while WS's composer knows a question about a final response stands."
  (let ((buf (zettel-workspace--input-buffer ws)))
    (and buf (buffer-local-value 'zettel-workspace--input-question-standing buf))))

(defun zettel-workspace--input-set-aside (ws)
  "Set the current composer's contents aside for WS, and answer what was set.
THE ONE SET-ASIDE a composer makes when something else takes it over: the
contents are saved to WS's history as the discard saves them
\(`zettel-workspace--input-save-to-history' with DISCARD, so the up arrow brings
them back) and erased.  Answers nil over a blank composer, else the plist
\(:text TEXT :entry ENTRY): TEXT is the contents with their text
properties, so an image comes back too, and ENTRY is the very history item
the save added, or nil when it added none (the words were already the
ring's head)."
  (let ((draft (unless (string-blank-p (buffer-string)) (buffer-string))))
    (zettel-workspace--input-save-to-history ws t)
    (erase-buffer)
    (when draft
      (list :text draft
            :entry (and (eq (car zettel-workspace--input-history) zettel-workspace--history-discard-entry)
                        (car zettel-workspace--input-history))))))

(defun zettel-workspace-input-response-question (ws change)
  "Follow CHANGE of WS's question about a final response in its composer.
CHANGE is the host push's arm: `:asked', `:moved', `:withdrawn' or `:taken'
\(see the commentary above).  A workspace with no composer has nothing to
follow: recorded, and nothing changes.  An arm this function does not know
is a broken decoder, and is fatal."
  (unless (memq change '(:asked :moved :withdrawn :taken))
    (zettel-workspace--fatal ws "elisp.input.response-question-unknown-change ws={ws} change={change}" :ws ws :change (prin1-to-string change)))
  (let ((buf (zettel-workspace--input-buffer ws)))
    (if (null buf)
        (zettel-workspace--warn ws "elisp.input.response-question-no-composer ws={ws} change={change}" :ws ws :change (prin1-to-string change))
      (with-current-buffer buf
        (pcase change
          (:asked
           (setq zettel-workspace--input-question-draft
                 (plist-get (zettel-workspace--input-set-aside ws) :text)
                 zettel-workspace--input-question-standing t))
          (:moved
           (setq zettel-workspace--input-question-standing t))
          (:withdrawn
           (let ((draft zettel-workspace--input-question-draft))
             (zettel-workspace--input-save-to-history ws t)
             (erase-buffer)
             (when draft
               (insert draft))
             (setq zettel-workspace--input-question-draft nil
                   zettel-workspace--input-question-standing nil)))
          (:taken
           (setq zettel-workspace--input-question-draft nil
                 zettel-workspace--input-question-standing nil))))
      (zettel-workspace--info ws "elisp.input.response-question ws={ws} change={change} composer-len={composer_len}"
                        :ws ws :change (prin1-to-string change) :composer_len (with-current-buffer buf (buffer-size)))
      (unless (eq change :taken)
        (let ((win (zettel-workspace-input-focus-for-reply ws)))
          (when win
            (set-window-point win (with-current-buffer buf (point-max)))))))))

(defun zettel-workspace--input-endpoints (ws op prefix detail-name detail)
  "Return WS's (REF . CONN) for the composer verb OP, or nil after saying why.
With no daemon-minted ref, or no connection, nothing can be sent: the miss
is logged at WARN as `elisp.input.OP-no-ref' / `-no-conn' carrying DETAIL
under DETAIL-NAME, and the composer flashes under PREFIX.  THE ONE GUARD
every composer verb sends behind."
  (let ((ref (zettel-workspace-host-ref ws))
        (conn (zettel-workspace-host-conn-or-primary ws)))
    (cond
     ((null ref)
      (zettel-workspace--warn ws "elisp.input.{op}-no-ref ws={ws} {detail_name}={detail}"
                        :op op :ws ws :detail_name detail-name
                        :detail (prin1-to-string detail))
      (zettel-workspace--input-flash ws (format "%s: workspace not ready" prefix))
      nil)
     ((null conn)
      (zettel-workspace--warn ws "elisp.input.{op}-no-conn ws={ws} {detail_name}={detail}"
                        :op op :ws ws :detail_name detail-name
                        :detail (prin1-to-string detail))
      (zettel-workspace--input-flash ws (format "%s: no daemon connection" prefix))
      nil)
     (t (cons ref conn)))))

(defun zettel-workspace--input-report-refusal (ws slug cause flash level record)
  "Report a composer verb's refusal CAUSE for WS and flash FLASH.
A handover arm is routed to host.el's handover walk under
`SLUG-handover-refusal' (logged at INFO there) instead of logged as a
refusal; any other is logged at LEVEL (`info' for an ordinary answer,
`warn' otherwise) as RECORD, a log message the caller words
\(`zettel-workspace--log-msg'), so its site is the caller's.  The flash stands
either way, because the verb did not happen.  THE ONE REFUSAL REPORT
every composer verb shares."
  (unless (zettel-workspace-host-route-handover ws cause (concat slug "-handover-refusal"))
    (apply #'zettel-workspace--emit-at level ws record))
  (zettel-workspace--input-flash ws flash))

(cl-defun zettel-workspace--input-call (ws &key op prefix detail-name detail rpc request
                                      on-success on-refused)
  "Send the composer verb OP for WS through RPC and report how it went.
THE ONE SHAPE every asynchronous composer verb call takes, so each answers
alike:
- no daemon-minted ref, or no connection: nothing is sent
  (`zettel-workspace--input-endpoints');
- otherwise RPC is called with REQUEST (a function of the ref answering
  the request plist), logged at INFO;
- a success hands its value to ON-SUCCESS;
- a refusal is reported (`zettel-workspace--input-report-refusal') at WARN with
  the text ON-REFUSED answers for its cause, flashed under PREFIX;
- an answer arm the composer does not know is an ERROR;
- a transport failure is logged at WARN and flashed.
Every record is the operation `elisp.input.OP...' and carries DETAIL
under DETAIL-NAME, so a log line names what was asked."
  (when-let* ((endpoints (zettel-workspace--input-endpoints ws op prefix detail-name detail)))
    (let ((slug (concat "elisp.input." op)))
      (zettel-workspace--info ws "elisp.input.{op} ws={ws} {detail_name}={detail}"
                        :op op :ws ws :detail_name detail-name
                        :detail (prin1-to-string detail))
      (funcall
       rpc (cdr endpoints) (funcall request (car endpoints))
       :on-response
       (lambda (response)
         (pcase (plist-get response :arm)
           (:success (funcall on-success (plist-get response :value)))
           (:error
            (let ((cause (plist-get (plist-get response :value) :cause)))
              (zettel-workspace--input-report-refusal
               ws slug cause (format "%s: %s" prefix (funcall on-refused cause)) 'warn
               (zettel-workspace--log-msg
                "elisp.input.{op}-refused ws={ws} {detail_name}={detail} cause={cause}"
                :op op :ws ws :detail_name detail-name
                :detail (prin1-to-string detail) :cause (prin1-to-string cause)))))
           (other
            (zettel-workspace--error ws "elisp.input.{op}-unknown-arm ws={ws} arm={arm}"
                               :op op :ws ws :arm (prin1-to-string other)))))
       :on-failure
       (lambda (failure)
         (zettel-workspace--warn ws "elisp.input.{op}-failure ws={ws} {detail_name}={detail} detail={failure}"
                           :op op :ws ws :detail_name detail-name
                           :detail (prin1-to-string detail)
                           :failure (prin1-to-string failure))
         (zettel-workspace--input-flash ws (format "%s: the daemon did not answer" prefix)))))))

(defun zettel-workspace--input-open-feed-image (ws image)
  "Ask the daemon to open IMAGE large over WS's feed, and report how it went.
IMAGE is a composer image (:path :media-type).  The daemon holds the
workspace's overlay and pushes it to the webapp, which draws it over the
feed's rows (`OpenFeedImage'); THE ONE SEND of a composer image click (see
`zettel-workspace--input-call')."
  (let ((path (plist-get image :path)))
    (zettel-workspace--input-call
     ws :op "open-feed-image"
     :prefix "image"
     :detail-name "path" :detail path
     :rpc #'zettel-workspace-rpc-open-feed-image
     :request (lambda (ref)
                (list :workspace ref
                      :image (list :arm :composer
                                   :value (list :image (plist-get (zettel-workspace--input-image-block image)
                                                                  :value)))))
     :on-success
     (lambda (_value)
       (zettel-workspace--info ws "elisp.input.open-feed-image-answered ws={ws} path={path}" :ws ws :path path))
     :on-refused
     (lambda (cause)
       (pcase (plist-get cause :arm)
         (:unservable (format "cannot be shown (%s)" (plist-get (plist-get cause :value) :detail)))
         (_ "not shown"))))))

(defun zettel-workspace--input-select-feed-row (ws move)
  "Send the `SelectFeedRow' MOVE for WS and report how it went.
MOVE is (:arm ARM :value V): ARM `:turn-boundary' with V
\(:direction `:older'/`:newer'), or `:clear' with V nil.  THE ONE SEND of
every composer selection move, so each answers alike (see
`zettel-workspace--input-call'): the outcome is the daemon's, and its push on
the host watch is what changes Emacs's state; a step that finds nothing of
its kind says so."
  (let ((arm (plist-get move :arm)))
    (zettel-workspace--input-call
     ws :op "select-feed-row"
     :prefix (cdr (assq arm zettel-workspace--input-selection-flash-prefixes))
     :detail-name "move" :detail move
     :rpc #'zettel-workspace-rpc-select-feed-row
     :request (lambda (ref) (list :workspace ref :move move))
     :on-success
     (lambda (value)
       (let ((outcome (plist-get value :outcome)))
         (zettel-workspace--info ws "elisp.input.select-feed-row-answered ws={ws} move={move} outcome={outcome}"
                           :ws ws :move (prin1-to-string move) :outcome (prin1-to-string (plist-get outcome :arm)))
         ;; A step that lands on NOTHING means there is no row of its kind:
         ;; say so rather than leave the gesture silent.
         (when (eq (plist-get outcome :arm) :nothing-selectable)
           (zettel-workspace--input-flash
            ws (cdr (assq arm zettel-workspace--input-selection-nothing-selectable-flashes))))))
     :on-refused (lambda (_cause) "selection refused"))))

(defun zettel-workspace--input-select-step (direction)
  "Step the current workspace's selection through the turn boundaries.
DIRECTION is `:older' or `:newer'.  The step is the user moving through
the workspace\='s feed with the editor\='s keys, so it is reported as
their interaction with it (`zettel-workspace-host-report-interaction')."
  (let ((ws (zettel-workspace--ws-current-name)))
    (zettel-workspace-host-report-interaction ws :feed-navigated)
    (zettel-workspace--input-select-feed-row
     ws (list :arm :turn-boundary :value (list :direction direction)))))

(defun zettel-workspace-turn-boundary-select-prev ()
  "Select the PREVIOUS (older) prompt or final response, moving up the feed.
The walk covers the prompts a rollback can reach and the final responses
together, in feed order.  From no selection it starts at the newest; past
the oldest it wraps to the newest -- the daemon owns the order and
computes the row, Emacs sends the step."
  (interactive)
  (zettel-workspace--input-select-step :older))

(defun zettel-workspace-turn-boundary-select-next ()
  "Select the NEXT (newer) prompt or final response, moving down the feed.
From no selection it starts at the oldest; past the newest it ends the
selection and the feed returns to its tail, so the next step rolls round
to the oldest."
  (interactive)
  (zettel-workspace--input-select-step :newer))

;;;; ---- Rollback (`C-c C-RET' / `C-c M-RET') -----------------------------
;;
;; ROLLING THE CONVERSATION BACK to just before a prompt: the selected one,
;; or the latest (which cancels it).  The DAEMON plans it (PlanRollback):
;; Emacs hands the plan's opaque token straight back (RollBack) with no
;; question asked.  On success the composer's contents go to its history
;; and the composer holds the rolled-back prompt again.  Files are always
;; kept: a rollback only rolls the conversation back.

(defconst zettel-workspace--input-rollback-refusals
  '((:unknown-workspace warn "the daemon does not know this workspace")
    (:workspace-ref-mismatch warn "the daemon holds this workspace under another directory")
    (:transferring-away info "the workspace is moving to another daemon; press the key again")
    (:not-yet-adopted info "the daemon is still taking this workspace over; press the key again")
    (:plan-stale info "the conversation changed; press the key again")
    (:no-session info "there is no running session to roll back")
    (:prompt-not-reachable info "that prompt can no longer be rolled back to; press the key again")
    (:prompt-not-recorded warn "the conversation holds no record of that prompt")
    (:unseen-prompt info "a later prompt the feed never showed would be dropped")
    (:files-not-restorable info "files can't be restored to that prompt"))
  "Each rollback refusal arm of the daemon: (ARM LEVEL WORDS).
The arms are those of PlanRollback, RollBack and ListRollbackPrompts.
WORDS are the arm in plain words.  LEVEL is what its log record is
written at.  An arm that answers the reader's request with the
conversation's own state (a plan gone stale, an unseen prompt, a file
checkpoint the vendor lacks) is an ORDINARY ANSWER, at `info', as the
daemon and the shim record it: the reader is told by the flash.  An arm
that says the editor and the daemon disagree about the workspace, or the
shim lost a prompt the feed drew, is a `warn'.")

(defun zettel-workspace--input-rollback-refusal-level (cause)
  "Return the log level of the refusal CAUSE, `(:arm ARM :value V)'.
An arm the table does not know is a `warn': the composer was answered
with something it cannot explain (`zettel-workspace--input-rollback-refusals')."
  (or (nth 1 (assq (plist-get cause :arm) zettel-workspace--input-rollback-refusals))
      'warn))

(defun zettel-workspace--input-rollback-refusal-text (cause)
  "Return the composer flash for the refusal CAUSE, `(:arm ARM :value V)'.
A vendor refusal carries the vendor's own words, which are appended."
  (let* ((arm (plist-get cause :arm))
         (said (or (nth 2 (assq arm zettel-workspace--input-rollback-refusals))
                   (format "refused (%S)" arm)))
         (vendor (plist-get (plist-get cause :value) :vendor-message)))
    (if (and vendor (not (string-empty-p vendor)))
        (format "rollback: %s: %s" said vendor)
      (format "rollback: %s" said))))

(defun zettel-workspace--input-rollback-refused (ws verb cause)
  "Log and flash WS's VERB (`plan', `roll-back' or `list') refusal CAUSE.
A handover arm is routed to host.el's handover walk (logged at INFO there)
instead of logged as a refusal; any other is logged at its arm's level
\(`zettel-workspace--input-rollback-refusal-level').  The flash stands either
way, because the rollback did not happen."
  (zettel-workspace--input-report-refusal
   ws (format "elisp.input.rollback-%s" verb) cause
   (zettel-workspace--input-rollback-refusal-text cause)
   (zettel-workspace--input-rollback-refusal-level cause)
   (zettel-workspace--log-msg "elisp.input.rollback-refused ws={ws} verb={verb} cause={cause}"
                        :ws ws :verb verb :cause (prin1-to-string cause))))

(defun zettel-workspace--input-rollback-failed (ws verb detail)
  "Log and flash WS's VERB transport failure DETAIL."
  (zettel-workspace--warn ws "elisp.input.rollback-failure ws={ws} verb={verb} detail={detail}" :ws ws :verb verb :detail (prin1-to-string detail))
  (zettel-workspace--input-flash ws "rollback: the daemon did not answer"))

(defun zettel-workspace--input-rollback-done (ws success &optional resend snapshot)
  "Finish WS's rollback from its RollBack SUCCESS.
With a RESEND the composer's words went out in the prompt's place: its
submission's answer is read as a send's is (`zettel-workspace--input-resent'),
SNAPSHOT restoring the composer if it was refused.  Without one the
composer is refilled with the rolled-back prompt
(`zettel-workspace--input-refilled')."
  (if resend
      (zettel-workspace--input-resent ws success resend snapshot)
    (zettel-workspace--input-refilled ws success)))

(defun zettel-workspace--input-resent (ws success resend snapshot)
  "Read the resend's submission on WS's RollBack SUCCESS, as a send's answer.
RESEND is what was sent; SNAPSHOT the composer as it stood before it was
cleared.  A success that carries no submission is a contract breach: the
request carried a resend, so the answer must."
  (let ((answer (plist-get success :resend))
        (raw (plist-get resend :raw))
        (origin (plist-get resend :origin)))
    (zettel-workspace--info ws "elisp.input.rollback-resent ws={ws} key={key} arm={arm}"
                      :ws ws :key (plist-get resend :key) :arm (prin1-to-string (plist-get answer :arm)))
    (pcase (plist-get answer :arm)
      (:success
       (zettel-workspace--input-on-success ws raw origin (plist-get answer :value) t)
       (message "rollback: done, the prompt was sent again"))
      (:error
       (zettel-workspace--input-on-error ws (plist-get resend :said) origin raw (plist-get answer :value)
                                   (plist-get resend :key) snapshot))
      (other
       (zettel-workspace--input-restore ws snapshot)
       (zettel-workspace--error ws "elisp.input.rollback-resend-unanswered ws={ws} key={key} arm={arm}"
                          :ws ws :key (plist-get resend :key) :arm (prin1-to-string other))))))

(defun zettel-workspace--input-refilled (ws success)
  "Refill WS's composer from the RollBack SUCCESS and say it is done.
The composer's contents go to its history first, as a discard saves them;
then it holds the rolled-back prompt's words and path images, in their
order.  An image by URL (or a block the composer cannot hold) is dropped:
logged at WARN and flashed, never silently lost."
  (let* ((said (plist-get success :prompt))
         (filled (zettel-workspace--input-said-parts said))
         (parts (plist-get filled :parts))
         (dropped (plist-get filled :dropped))
         (buf (zettel-workspace--input-buffer ws)))
    (if (null buf)
        (zettel-workspace--warn ws "elisp.input.rollback-no-composer ws={ws}" :ws ws)
      (with-current-buffer buf
        (zettel-workspace--input-save-to-history ws))
      (zettel-workspace--input-fill-said ws buf said parts))
    (when (> dropped 0)
      (zettel-workspace--warn ws "elisp.input.rollback-attachments-dropped ws={ws} count={count}" :ws ws :count dropped)
      (zettel-workspace--input-flash
       ws (format "rollback: %s could not be attached and %s dropped"
                  (zettel-workspace-count-noun dropped "image" "images")
                  (if (= dropped 1) "was" "were"))))
    (zettel-workspace--info ws "elisp.input.rollback-done ws={ws} images={images} dropped={dropped}"
                      :ws ws :images (length (zettel-workspace--input-parts-images parts)) :dropped dropped)
    (message "rollback: done")))

(defun zettel-workspace--input-rollback-perform (ws conn ref token &optional resend)
  "Send RollBack for WS on CONN with the plan TOKEN, echoed verbatim.
RESEND rides the request when given.  Its words left the composer: the
composer is cleared as every send clears it
\(`zettel-workspace--input-optimistic-clear'), and restored when the rollback
is refused or fails, since nothing was sent."
  (let ((snapshot (when resend (zettel-workspace--input-optimistic-clear ws (plist-get resend :raw)))))
    (zettel-workspace-rpc-roll-back
     conn (append (list :workspace ref :token token)
                  (when resend
                    (list :resend (list :idempotency-key (plist-get resend :key)
                                        :origin (plist-get resend :origin)
                                        :edit (plist-get resend :edit)))))
     :on-response
     (lambda (response)
       (pcase (plist-get response :arm)
         (:success (zettel-workspace--input-rollback-done ws (plist-get response :value) resend snapshot))
         (:error
          (zettel-workspace--input-restore ws snapshot)
          (zettel-workspace--input-rollback-refused
           ws "roll-back" (plist-get (plist-get response :value) :cause)))
         (other (zettel-workspace--error ws "elisp.input.rollback-unknown-arm ws={ws} verb=roll-back arm={arm}"
                                   :ws ws :arm (prin1-to-string other)))))
     :on-failure
     (lambda (detail)
       (zettel-workspace--input-restore ws snapshot)
       (zettel-workspace--input-rollback-failed ws "roll-back" detail)))))

(defun zettel-workspace--input-rollback-endpoints (ws context)
  "Return WS's (REF . CONN) for a rollback rpc, or nil after saying why not.
CONTEXT is the request's own fields, logged when the workspace is not
ready or no daemon connection stands; the composer flashes either way.
The one guard every rollback rpc sends behind
(`zettel-workspace--input-endpoints')."
  (zettel-workspace--input-endpoints ws "rollback" "rollback" "context" context))

(defun zettel-workspace--input-rollback (ws files &optional prompt resend)
  "Plan a rollback of WS's conversation and perform it at once.
FILES is `:keep-files'.  PROMPT, a FeedId plist as
ListRollbackPrompts served it, names the prompt to roll back to; nil
plans the selected prompt, else the latest.  RESEND, as
`zettel-workspace--input-resend' builds it, is sent in the rolled-back prompt's
place in the same call; nil only rolls back.  The plan is asked for
synchronously and its token handed straight back: nothing is asked."
  (when-let* ((endpoints (zettel-workspace--input-rollback-endpoints
                          ws (list :files files :prompt prompt))))
    (let ((ref (car endpoints))
          (conn (cdr endpoints)))
      (zettel-workspace--info ws "elisp.input.rollback-plan ws={ws} files={files} prompt={prompt}"
                        :ws ws :files (prin1-to-string files) :prompt (prin1-to-string (plist-get prompt :value)))
      (let ((response
             (condition-case err
                 (zettel-workspace-rpc-plan-rollback-sync
                  conn (append (list :workspace ref :files (list :arm files :value nil))
                               (when prompt (list :prompt prompt))))
               (zettel-workspace-connect-error
                (zettel-workspace--input-rollback-failed ws "plan" (cdr err))
                nil))))
        (when response
          (pcase (plist-get response :arm)
            (:success
             (let ((outcome (plist-get (plist-get response :value) :outcome)))
               (pcase (plist-get outcome :arm)
                 (:nothing-to-roll-back
                  (zettel-workspace--info ws "elisp.input.rollback-nothing ws={ws}" :ws ws)
                  (zettel-workspace--input-flash ws "rollback: no prompt to roll back to"))
                 (:plan
                  (let ((plan (plist-get outcome :value)))
                    (zettel-workspace--info ws "elisp.input.rollback-performing ws={ws} resend={resend}"
                                      :ws ws :resend (prin1-to-string (and resend (plist-get (plist-get resend :edit) :arm))))
                    (zettel-workspace--input-rollback-perform ws conn ref (plist-get plan :token) resend)))
                 (other
                  (zettel-workspace--error ws "elisp.input.rollback-unknown-outcome ws={ws} outcome={outcome}"
                                     :ws ws :outcome (prin1-to-string other))))))
            (:error (zettel-workspace--input-rollback-refused
                     ws "plan" (plist-get (plist-get response :value) :cause)))
            (other (zettel-workspace--error ws "elisp.input.rollback-unknown-arm ws={ws} verb=plan arm={arm}"
                                      :ws ws :arm (prin1-to-string other)))))))))

;;;; ---- The stop key's second press (`C-c C-k' with nothing running) -----
;;
;; A turn stop that finds nothing running is the stop key pressed AGAIN: the
;; daemon's `nothing_running' answer carries what rolling the latest prompt
;; back offers.  With nothing after the prompt in the feed, the prompt is
;; rolled back AT ONCE, with no confirmation: nothing a reader has seen is
;; dropped, and the daemon minted the plan's token itself, refusing it as
;; stale if a bubble lands first.  With a response bubble or a card after
;; it, the reader picks which prompt to roll back to from a completion list,
;; newest first, and the pick is rolled back to at once.

(defun zettel-workspace--input-rollback-offer (ws offer)
  "Act on the stop key's rollback OFFER for WS, `(:arm ARM :value V)'.
ARM `:immediate' rolls the latest prompt back with V's token, at once;
`:choose' opens the picker.  A quit in the picker or its confirmation is
the reader cancelling the rollback: it is recorded and said, never raised."
  (condition-case nil
      (zettel-workspace--input-rollback-offer-arm ws offer)
    (quit
     (zettel-workspace--user-message
      ws "rollback cancelled" nil
      :detail (format "elisp.input.rollback-dismissed ws=%s arm=%S" ws (plist-get offer :arm))))))

(defun zettel-workspace--input-rollback-offer-arm (ws offer)
  "Act on OFFER's arm for WS (`zettel-workspace--input-rollback-offer')."
  (pcase (plist-get offer :arm)
    (:immediate
     (when-let* ((endpoints (zettel-workspace--input-rollback-endpoints ws (list :offer :immediate))))
       (zettel-workspace--info ws "elisp.input.rollback-immediate ws={ws}" :ws ws)
       (zettel-workspace--input-rollback-perform
        ws (cdr endpoints) (car endpoints) (plist-get (plist-get offer :value) :token))))
    (:choose
     (zettel-workspace--info ws "elisp.input.rollback-choose ws={ws}" :ws ws)
     (zettel-workspace--input-rollback-choose ws))
    (other
     (zettel-workspace--error ws "elisp.input.rollback-unknown-offer ws={ws} offer={offer}" :ws ws :offer (prin1-to-string other)))))

(defun zettel-workspace--input-rollback-tokens-text (tokens)
  "Return TOKENS, a context size, as the picker's short column text.
nil (no figure stands) is a dash, never a zero."
  (cond
   ((null tokens) "-")
   ((< tokens 1000) (format "%d" tokens))
   ((< tokens 1000000) (format "%dk" (round tokens 1000.0)))
   (t (format "%.1fM" (/ tokens 1000000.0)))))

(defconst zettel-workspace--input-pressure-percent-stops
  '((15 . 140) (30 . 60) (50 . 30) (100 . 0))
  "Where a pressure percentage's hues sit, as (PERCENT . HUE) stops.
The webapp's `PRESSURE_PERCENT_STOPS' (webapp/src/pressure-color.ts), the
rule the topbar's context chip is colored by: green below 15, yellow at
30, orange at 50, red at 100.  The two tables are one rule
and change together.")

(defun zettel-workspace--input-pressure-hue (percent)
  "Return the hue PERCENT (0..100) takes on the pressure stops.
Below the first stop it is the first stop's hue, at or past the last the
last's; between two stops it runs linearly, and two stops at one percent
are a hard step to the later one.  The webapp's `hueAt'
\(webapp/src/percent-gradient.ts), stop for stop."
  (let ((stops zettel-workspace--input-pressure-percent-stops))
    (if (< percent (caar stops))
        (cdar stops)
      (or (cl-loop for (from to) on stops
                   while to
                   when (and (<= (car from) percent) (< percent (car to)))
                   return (+ (cdr from)
                             (/ (* (- (cdr to) (cdr from)) (- percent (car from)))
                                (float (- (car to) (car from))))))
          (cdr (car (last stops)))))))

(defun zettel-workspace--input-window-fill-color (fill)
  "Return FILL's color as a hex string: how the topbar's context chip colors it.
FILL (0..1) is taken as the whole percent the chip draws, its hue read off
the pressure stops at the chip's saturation and lightness (80%, 45%).  A
fill outside [0, 1] breaks the daemon's contract and signals an error."
  (unless (and (numberp fill) (<= 0.0 fill 1.0))
    (error "zettel: window fill %S is outside [0, 1]" fill))
  (let ((hue (round (zettel-workspace--input-pressure-hue (round (* fill 100))))))
    (apply #'color-rgb-to-hex
           (append (color-hsl-to-rgb (/ hue 360.0) 0.8 0.45) '(2)))))

(defun zettel-workspace--input-rollback-row (index sent tokens text)
  "Return one picker row of the four column cells INDEX, SENT, TOKENS, TEXT.
Every cell is a string, its faces kept.  The header and every prompt's
line are laid out by this one row, so the column names sit over their
columns."
  (format "%2s  %-12s  %6s  %s" index sent tokens text))

(defconst zettel-workspace--input-rollback-header
  (propertize (zettel-workspace--input-rollback-row "#" "Sent" "Tokens" "Prompt")
              'face '(:inherit shadow :weight bold))
  "The picker's column names, over `zettel-workspace--input-rollback-row''s
columns.")

(defun zettel-workspace--input-rollback-candidate (index entry now)
  "Return the picker line for ENTRY, the INDEXth prompt (1 is the newest).
Columns: the index (keeping lines distinct), time since the prompt was
sent (as of NOW, a float time), the context size before it, and the
prompt's whole text folded onto the one line, never cut.  The index and
the time are dimmed and the text is plain; the context size alone wears
the color the topbar's context chip would give it, and a prompt with no
figure leaves that cell uncolored too."
  (let ((sent (plist-get entry :sent-at-ms))
        (fill (plist-get entry :window-fill))
        (tokens (zettel-workspace--input-rollback-tokens-text (plist-get entry :context-tokens))))
    (zettel-workspace--input-rollback-row
     (propertize (number-to-string index) 'face 'shadow)
     (propertize (or (and sent (zettel-workspace--format-summary-relative-time (/ sent 1000.0) now)) "-")
                 'face 'shadow)
     (if fill
         (propertize tokens 'face (list :foreground (zettel-workspace--input-window-fill-color fill)))
       tokens)
     (string-join (split-string (plist-get entry :text)) " "))))

(defun zettel-workspace--input-rollback-ivy-format (format)
  "Return an ivy candidate formatter drawing the column names over FORMAT's lines.
FORMAT is the formatter ivy would otherwise draw the candidates with."
  (lambda (candidates)
    (concat zettel-workspace--input-rollback-header "\n" (funcall format candidates))))

(defun zettel-workspace--input-rollback-read-entry (entries)
  "Read one of ENTRIES (newest first) with `completing-read'; return it.
The list keeps the daemon's order, newest at the top, whatever sorting the
completion backend would otherwise apply.  Under ivy the column names head
the list (`zettel-workspace--input-rollback-ivy-format')."
  (defvar ivy-format-functions-alist)
  (let* ((now (float-time))
         (index 0)
         (lines (mapcar (lambda (entry)
                          (cons (zettel-workspace--input-rollback-candidate (cl-incf index) entry now)
                                entry))
                        entries))
         (table (lambda (string predicate action)
                  (if (eq action 'metadata)
                      '(metadata (display-sort-function . identity)
                                 (cycle-sort-function . identity))
                    (complete-with-action action (mapcar #'car lines) string predicate))))
         (choice (zettel-workspace--completing-read-under-ivy
                  'ivy-format-functions-alist
                  (and (boundp 'ivy-format-functions-alist)
                       (zettel-workspace--input-rollback-ivy-format
                        (alist-get t ivy-format-functions-alist)))
                  "Rollback to before prompt: " table)))
    (cdr (assoc choice lines))))

(defun zettel-workspace--input-rollback-choose (ws)
  "List the prompts a rollback of WS can reach, read one, and roll back to it.
The list is asked for synchronously, so the pick is read in the command
loop of the key that asked for it; the rollback is then planned by naming
the pick and performed at once."
  (when-let* ((endpoints (zettel-workspace--input-rollback-endpoints ws (list :offer :choose))))
    (let ((response
           (condition-case err
               (zettel-workspace-rpc-list-rollback-prompts-sync (cdr endpoints) (list :workspace (car endpoints)))
             (zettel-workspace-connect-error
              (zettel-workspace--input-rollback-failed ws "list" (cdr err))
              nil))))
      (when response
        (pcase (plist-get response :arm)
          (:success
           (let ((entries (plist-get (plist-get response :value) :prompts)))
             (zettel-workspace--info ws "elisp.input.rollback-listed ws={ws} prompts={prompts}" :ws ws :prompts (length entries))
             (if (null entries)
                 (zettel-workspace--input-flash ws "rollback: no prompt to roll back to")
               (let ((entry (zettel-workspace--input-rollback-read-entry entries)))
                 (zettel-workspace--info ws "elisp.input.rollback-chosen ws={ws} prompt={prompt}"
                                   :ws ws :prompt (prin1-to-string (plist-get (plist-get entry :prompt) :value)))
                 (zettel-workspace--input-rollback ws :keep-files (plist-get entry :prompt))))))
          (:error (zettel-workspace--input-rollback-refused
                   ws "list" (plist-get (plist-get response :value) :cause)))
          (other (zettel-workspace--error ws "elisp.input.rollback-unknown-arm ws={ws} verb=list arm={arm}"
                                    :ws ws :arm (prin1-to-string other))))))))

(defun zettel-workspace-rollback-keep-files ()
  "Roll the conversation back to before the selected prompt, keeping files.
With no prompt selected, cancel the latest prompt.  Asks nothing."
  (interactive)
  (zettel-workspace--input-rollback (zettel-workspace--ws-current-name) :keep-files))


;; FEED TEXT ZOOM (`C-+' or `C-=' / `C--').  The daemon owns and persists a single
;; global feed text scale; Emacs only sends a DIRECTION per keypress and the
;; daemon applies a fixed small step, clamps it, and pushes the result to the
;; webapp.  These commands NEVER touch Emacs's own font or `text-scale' — they
;; only nudge the webapp feed — which is why they replace Doom's global
;; `C-+'/`C--' text-scale bindings in the composer rather than wrapping them.
;; They are PLAIN commands with no debounce: holding the key down lets Emacs
;; key auto-repeat re-invoke the command, which is exactly the continuous
;; fine-adjustment the feature wants.

(defun zettel-workspace--feed-text-scale-adjust (direction)
  "Send an AdjustFeedTextScale nudge in DIRECTION (`:increase' or `:decrease').
The feed text zoom is daemon-global, so the request carries no workspace
ref; the current workspace only supplies the daemon connection and the
log scope.  A missing connection is surfaced through the log rather than
silently dropped."
  (let* ((ws (zettel-workspace--ws-current-name))
         (conn (zettel-workspace-host-conn-or-primary ws)))
    (if (null conn)
        (zettel-workspace--warn ws "elisp.input.feed-text-scale-no-conn dir={dir}" :dir (prin1-to-string direction))
      (zettel-workspace--info ws "elisp.input.feed-text-scale dir={dir}" :dir (prin1-to-string direction))
      (zettel-workspace-rpc-adjust-feed-text-scale
       conn (list :direction direction)
       :on-response
       (lambda (response)
         (zettel-workspace--info ws "elisp.input.feed-text-scaled dir={dir} scale={scale}"
                           :dir (prin1-to-string direction) :scale (plist-get response :scale)))
       :on-failure
       (lambda (detail)
         (zettel-workspace--warn ws "elisp.input.feed-text-scale-failure dir={dir} detail={detail}"
                           :dir (prin1-to-string direction) :detail (prin1-to-string detail)))))))

(defun zettel-workspace-feed-text-scale-increase ()
  "Zoom the webapp FEED text IN one small step (daemon-owned, persisted).
Bound to `C-+' and `C-=' in the composer, overriding Doom's text-scale
bindings there.  It NEVER changes Emacs's own font — only the webapp feed
text — and holding the key auto-repeats the nudge for fine adjustment."
  (interactive)
  (zettel-workspace--feed-text-scale-adjust :increase))

(defun zettel-workspace-feed-text-scale-decrease ()
  "Zoom the webapp FEED text OUT one small step (daemon-owned, persisted).
Bound to `C--' in the composer, overriding Doom's global text-scale
binding there.  It NEVER changes Emacs's own font — only the webapp feed
text — and holding the key auto-repeats the nudge for fine adjustment."
  (interactive)
  (zettel-workspace--feed-text-scale-adjust :decrease))

(defvar zettel-workspace--input-overlays-dismissed nil
  "The workspace and key sequence the last dismissal asked for: (WS KEYS).
KEYS is `num-input-keys' when it asked, so a second ask for WS within the
same command (a `RET' asks before it runs, and the send it runs asks
again) finds the page already asked
(`zettel-workspace--input-dismiss-overlays').")

(defun zettel-workspace--input-dismiss-overlays (ws)
  "Ask WS's page to close every overlay over its feed, as escape there would.
ESCAPE IN THE COMPOSER CLOSES THE DIGEST TOO (owner request, 2026-10-03):
the page closes it on its own escape, but the composer usually holds the
keyboard, so the key never reaches the page.  SO DOES SENDING A PROMPT
(owner request, 2026-10-06; `zettel-workspace--input-submit'), AND SO DOES
EVERY `RET' (owner request, 2026-11-27;
`zettel-workspace--input-return-dismisses').  The page closes the digest, an
image opened large, a bubble expanded and every popup over its feed
\(webapp/src/overlay/dismiss.ts).  Fire-and-forget (webhost.el); a page
with none standing does nothing, and records that it had none.  Within one
command it asks each page once (`zettel-workspace--input-overlays-dismissed')."
  (when ws
    (let ((asked (list ws num-input-keys)))
      (unless (and this-command (equal asked zettel-workspace--input-overlays-dismissed))
        (setq zettel-workspace--input-overlays-dismissed asked)
        (zettel-workspace-webhost-dismiss-overlays ws)))))

(defun zettel-workspace--input-return-key-p (event)
  "Whether EVENT is a plain `RET', in either of its spellings."
  (memq event '(13 return)))

(defun zettel-workspace--input-return-dismisses ()
  "Close the overlays over the feed for a `RET' about to run in the composer.
EVERY `RET' CLOSES THEM (owner request, 2026-11-27), whatever it then does:
a send, an empty composer's retry, a selected row's action, a newline.
The composer's buffer-local `pre-command-hook' entry."
  (when (zettel-workspace--input-return-key-p last-command-event)
    (zettel-workspace--input-dismiss-overlays (zettel-workspace--ws-current-name))))

(defun zettel-workspace-input-insert-escape ()
  "Insert-state escape in the composer: close a standing news digest, then
leave insert state exactly as escape always has."
  (interactive)
  (zettel-workspace--input-dismiss-overlays (zettel-workspace--ws-current-name))
  (evil-normal-state))

(defun zettel-workspace--input-escape-default ()
  "Run escape's ORDINARY meaning in the composer.
Called only when NO feed selection is active, so this
command never STEALS escape when there is nothing to clear.  `doom/escape'
is the full Doom escape (it runs `doom-escape-hook', which is where evil's
force-normal-state lives, and falls back to `keyboard-quit'); it is used
when present and `keyboard-quit' otherwise."
  (if (fboundp 'doom/escape)
      (call-interactively 'doom/escape)
    (keyboard-quit)))

(defun zettel-workspace--input-selection-clear (ws)
  "Send `SelectFeedRow' CLEAR for WS.
The daemon ends the selection and pushes it: the webapp returns to the
feed bottom and the host watch tells Emacs nothing is selected."
  (zettel-workspace--info ws "elisp.input.selection-clear ws={ws}" :ws ws)
  (zettel-workspace--input-select-feed-row ws (list :arm :clear :value nil)))

(defun zettel-workspace-input-selection-escape ()
  "Command-mode escape for the feed selection.
WITH NO SELECTION active, escape keeps its ordinary meaning
(`zettel-workspace--input-escape-default') -- this command never breaks escape
when there is nothing to clear.  WITH a selection active it takes TWO
CONSECUTIVE escapes to clear:

  1st escape  -> a minibuffer WARNING that another escape will clear it.
  2nd escape  -> send CLEAR.

CONSECUTIVE is read off `last-command': after this command runs, the
command loop sets `last-command' to it, so a second escape with no other
key in between sees `last-command' equal to this command and clears; ANY
other command-mode key in between runs as a different `last-command' and
re-arms the warning instead.  That is the whole two-consecutive-escapes
state machine -- there is no separate counter to fall out of sync."
  (interactive)
  (let ((ws (zettel-workspace--ws-current-name)))
    (zettel-workspace--input-dismiss-overlays ws)
    (if (not (zettel-workspace--input-selection-active-p ws))
        (zettel-workspace--input-escape-default)
      (if (eq last-command 'zettel-workspace-input-selection-escape)
          (zettel-workspace--input-selection-clear ws)
        ;; A USER'S ACT, NOT A FAULT: the first escape over a selection is
        ;; the armed half of a deliberate two-key clear, so its record is
        ;; INFO (once per keypress, and it must survive the info threshold).
        (zettel-workspace--info ws "elisp.input.selection-escape-armed ws={ws}" :ws ws)
        (message "%s" zettel-workspace--input-selection-escape-warning)))))

;;;; ---- Input preparation and the metaprompt ----------------------------

(defcustom zettel-workspace-metaprompt-exempt-strings
  '("/clear" "/usage" "/login" "/logout")
  "Inputs that should never have the metaprompt prepended.
Compared exactly against the trimmed input.  Largely redundant with the
general slash-command rule, and retained for any future NON-slash
exemption and as an explicit record of intent."
  :type '(repeat string)
  :group 'zettel-workspace)

(defconst zettel-workspace--slash-command-name-chars "A-Za-z0-9_:-"
  "Character class of a slash-command NAME run, after the leading slash.")

(defconst zettel-workspace--slash-command-regexp
  (concat "\\`/[" zettel-workspace--slash-command-name-chars "]+\\(?:[[:space:]]\\|\\'\\)")
  "Matches an input that IS a slash-command invocation.
Anchored at the very start, so a Unix path in the middle of a sentence is
not one; the name run must be terminated by whitespace or end of input, so
`/Users/foo' (a path) does not match either.")

(defun zettel-workspace--slash-command-p (raw)
  "Return non-nil if RAW is a slash-command invocation.
See `zettel-workspace--slash-command-regexp' for exactly what counts."
  (string-match-p zettel-workspace--slash-command-regexp raw))

(defun zettel-workspace--skip-metaprompt-p (raw &optional ws)
  "Return non-nil if RAW input should never have the metaprompt prepended.
Skips any slash command, every entry of
`zettel-workspace-metaprompt-exempt-strings', and bare numerals, ignoring
trailing whitespace.  The slash-command clause is the load-bearing one:
the metaprompt is a harness directive meant for free-form work, and a
slash command runs a skill or built-in that owns its own behavior."
  (let* ((trimmed (string-trim-right raw))
         (slash-command-p (not (null (zettel-workspace--slash-command-p trimmed))))
         (exempt-p (not (null (member trimmed zettel-workspace-metaprompt-exempt-strings))))
         (numeral-p (not (null (string-match-p "^[0-9]+$" trimmed))))
         (result (or slash-command-p exempt-p numeral-p)))
    (zettel-workspace--log-verbose ws
                             "elisp.input.skip-metaprompt raw-len={raw_len} slash-command={slash_command} exempt={exempt} numeral={numeral} result={result}"
                             :raw_len (length raw) :slash_command slash-command-p :exempt exempt-p :numeral numeral-p :result result)
    result))

(defvar zettel-workspace-send-posthooks nil
  "Alist of (PATTERN . FUNCTION) posthooks run after input is ACCEPTED.
PATTERN is a string or regexp matched against the raw input (trimmed).
FUNCTION is called with (WS RAW).  They run on the minted-turn arm only:
a refused submission caused nothing to post-process.

EMPTY BY DEFAULT, deliberately.  The one posthook that used to live here
marked the tab finished after a `/clear\', and the tab\'s state is now the
ROSTER ROW\'S STATUS ARM -- the daemon pushes it, Emacs paints it, and a
client-side guess about when a turn ended is exactly the derivation the
overhaul removed.  The hook stays as the extension point it always was.")

(defun zettel-workspace--run-send-posthooks (ws raw)
  "Run posthooks matching RAW input for workspace WS."
  (let ((trimmed (string-trim-right raw))
        (matched-count 0))
    (dolist (hook zettel-workspace-send-posthooks)
      (when (string-match-p (car hook) trimmed)
        (cl-incf matched-count)
        (zettel-workspace--log ws "elisp.input.posthook-matched pattern={pattern}" :pattern (car hook))
        (funcall (cdr hook) ws raw)))
    (zettel-workspace--log ws "elisp.input.posthook-scan raw-len={raw_len} hook-count={hook_count} matched-count={matched_count}"
                     :raw_len (length raw) :hook_count (length zettel-workspace-send-posthooks) :matched_count matched-count)))

(defun zettel-workspace--should-prepend-metaprompt-p (raw force &optional ws)
  "Return non-nil if the read-directive should be prepended to RAW.
FORCE is the caller's explicit request for it -- nothing else prepends,
because the guidelines reach the agent as the session's system prompt
rather than as anything injected into a prompt."
  (let* ((enabled-p (and zettel-workspace-command-prefix t))
         (force-p (and force t))
         ;; Preserve short-circuiting: a disabled system or an unforced
         ;; send must not evaluate the exemption check.
         (skip-p (and enabled-p force-p (zettel-workspace--skip-metaprompt-p raw ws) t))
         (result (and enabled-p force-p (not skip-p) t)))
    (zettel-workspace--log-verbose ws
                             "elisp.input.should-prepend enabled={enabled} prompt-len={prompt_len} force={force} skip={skip} result={result}"
                             :enabled enabled-p :prompt_len (length raw) :force force-p :skip skip-p :result result)
    result))

(defun zettel-workspace--metaprompt-file-for (ws)
  "Metaprompt path the read-directive should point WS at.
`zettel-workspace-metaprompt-file' is fixed at load time to the checkout Emacs
loaded this file from -- the main worktree -- so a WS running in a
DIFFERENT worktree of the same repo would be told to read (and thereby be
primed to edit against) that OTHER tree rather than its own.  When WS's
own `:project-dir' carries the metaprompt at the in-repo path, return
that copy; otherwise fall back to the canonical file."
  (let* ((root (zettel-workspace--ws-get ws :project-dir))
         (in-ws (and root
                     (expand-file-name "modules/app/zettel/metaprompt.md" root)))
         (worktree-copy-p (and in-ws (file-exists-p in-ws))))
    (zettel-workspace--log ws "elisp.input.metaprompt-file root-present={root_present} worktree-copy={worktree_copy}"
                     :root_present (not (null root)) :worktree_copy (not (null worktree-copy-p)))
    (if worktree-copy-p in-ws zettel-workspace-metaprompt-file)))

(defun zettel-workspace--command-prefix-for (ws)
  "Read-directive string for WS, pointing at WS's own metaprompt copy."
  (let ((file (zettel-workspace--metaprompt-file-for ws)))
    (zettel-workspace--log ws "elisp.input.command-prefix selected={selected}"
                     :selected (if (equal file zettel-workspace-metaprompt-file) "canonical" "workspace"))
    (if (equal file zettel-workspace-metaprompt-file)
        zettel-workspace--command-prefix
      (format zettel-workspace-command-prefix-template file))))

(defun zettel-workspace--input-prefix (ws raw &optional force-metaprompt)
  "Return the text WS's submission of RAW is prefixed with, or \"\".
PROMPT COMPOSITION IS FREE: everything this function does happens BEFORE
submission, and what is submitted is what is drawn.  The read-directive
is the prefix ONLY when FORCE-METAPROMPT is non-nil, bracketed as a
harness-injected span (`zettel-workspace--meta-wrap') so the daemon strips it
from the DRAWN row while the agent still receives it verbatim.  The
agent API finds the asking workspace from the agent's working directory,
so a prompt carries no workspace tag of its own.  THE ONE FRAMING both
`zettel-workspace--prepare-input' (words) and
`zettel-workspace--prepare-input-parts'
(words and images) apply."
  (let ((prepend-p (zettel-workspace--should-prepend-metaprompt-p raw force-metaprompt ws)))
    (zettel-workspace--log ws "elisp.input.prepare raw-len={raw_len} force={force} prepend={prepend}"
                     :raw_len (length raw) :force force-metaprompt :prepend prepend-p)
    (if prepend-p
        (concat (zettel-workspace--meta-wrap (zettel-workspace--command-prefix-for ws)) "\n\n")
      "")))

(defun zettel-workspace--prepare-input (ws raw &optional force-metaprompt)
  "Compose the text WS actually submits from RAW.
RAW behind `zettel-workspace--input-prefix'."
  (concat (zettel-workspace--input-prefix ws raw force-metaprompt) raw))

(defun zettel-workspace--prepare-input-parts (ws parts &optional force-metaprompt)
  "Compose the PARTS WS actually submits from the composed PARTS.
PARTS are words and images (`zettel-workspace--input-parts'); the prefix of
their words (`zettel-workspace--input-prefix') is put before the first part,
so the images keep their places among the words."
  (cons (zettel-workspace--input-prefix ws (zettel-workspace--input-parts-text parts) force-metaprompt)
        parts))

;;;; ---- Identity --------------------------------------------------------

(defun zettel-workspace--uuid ()
  "Return a fresh RFC 4122 version 4 UUID string.
The submission's idempotency key: the daemon refuses duplicates by it, so
a retried request is not a second turn.  Built from `random', whose seed
Emacs takes from the system entropy source at startup -- good enough for
a key whose only job is to be different from the last one."
  (let ((bytes (make-vector 16 0)))
    (dotimes (i 16) (aset bytes i (random 256)))
    ;; Version 4 in the high nibble of byte 6, variant 10x in byte 8.
    (aset bytes 6 (logior #x40 (logand (aref bytes 6) #x0f)))
    (aset bytes 8 (logior #x80 (logand (aref bytes 8) #x3f)))
    (apply #'format
           "%02x%02x%02x%02x-%02x%02x-%02x%02x-%02x%02x-%02x%02x%02x%02x%02x%02x"
           (append bytes nil))))

;;;; ---- The gate --------------------------------------------------------

(defconst zettel-workspace--input-gate-refusals
  '((:merging . "composer closed: a merge owns this session")
    (:draining . "composer closed: daemon draining")
    (:restarting . "composer closed: restarting"))
  "The composer gate arms that REFUSE, and the message each one draws.
Fixed treatments per arm, never a composed sentence: the resolved arm IS
the gate.  Every other arm sends -- `:open', `:no-session', `:terminal'
and `:unknown' plainly, because
SubmitPrompt has no precondition and the daemon starts or revives the
session implicitly -- EXCEPT when that session is parked at its COLD
GATE.  A cold gate is a precondition SubmitPrompt does not satisfy: the
shim is up and serving, and it takes no prompt until the user answers the
gate in the panel (clear / compact / resume).  The daemon refuses such a
submission with `SubmitPromptError''s own `cold_gate' arm, which
`zettel-workspace--input-on-error' draws; the gate still SENDS rather than
guessing, because the daemon is the authority on that standing and
answers by name.")

(defun zettel-workspace--input-check-gate (ws)
  "Apply the composer gate's fixed treatment for WS; return the gate keyword.
Signals `user-error' with the arm's own message on a refusing arm, so a
refusal aborts the pipeline before the input buffer is touched and the
user keeps every word they wrote."
  (let* ((gate (zettel-workspace-host-composer-gate ws))
         (refusal (cdr (assq gate zettel-workspace--input-gate-refusals))))
    (cond
     (refusal
      (zettel-workspace--warn ws "elisp.input.gate-refused ws={ws} gate={gate}" :ws ws :gate (prin1-to-string gate))
      (user-error "%s" refusal))
     ((eq gate :unknown)
      ;; No host push has arrived yet.  The daemon is the authority and
      ;; answers with its own refusal arms, so this SENDS rather than
      ;; guessing a state Emacs does not hold.
      (zettel-workspace--info ws "elisp.input.gate-unknown-sends ws={ws}" :ws ws)
      gate)
     (t
      (zettel-workspace--log ws "elisp.input.gate-open ws={ws} gate={gate}" :ws ws :gate (prin1-to-string gate))
      gate))))

;;;; ---- The submission --------------------------------------------------

(defconst zettel-workspace--input-origins
  '(:user-sent
    :user-sent-and-hide
    :user-sent-with-metaprompt
    :user-sent-with-postfix
    :user-sent-with-prefix
    :metaprompt-read
    :command-diff-analysis
    :command-explain-context
    :command-explain-prompt
    :command-update-pr
    :command-rebase
    :command-create-or-update-pr
    :deferred-prompt
    :command-thread-background
    :command-terminal-output)
  "Every `PromptOrigin' an Emacs send site may choose.
Each value has EXACTLY ONE production send site, which is what makes a
stored turn traceable back to the editor situation that caused it.  The
enum carries further values for other producers (the webapp, the daemon's
own merge submits); Emacs never spells those, so they are absent here and
naming one is refused before a request is built.")

(defun zettel-workspace--input-text-block (text)
  "Return the `UserContentBlock' text arm for TEXT."
  (list :arm :text :value (list :text text)))

(defun zettel-workspace--input-image-block (image)
  "Return the `UserContentBlock' image arm for IMAGE, a `(:path :media-type)'.
The image travels by REFERENCE: an `ImageBlockPath' naming a file on this
host, because the daemon and the shim read it from the same filesystem
Emacs wrote it to."
  (list :arm :image
        :value (list :location (list :arm :path
                                     :value (list :path (plist-get image :path)))
                     :media-type (plist-get image :media-type))))

(defun zettel-workspace--input-said (parts)
  "Build the `UserSaid' for PARTS, words and images in composed order.
PARTS are strings and image plists (`zettel-workspace--input-parts').  Blocks
travel in the order the person composed them: adjacent strings are one
`TextBlock', and each image is one `ImageBlock' in its place.  Words that
are only whitespace contribute no block at all -- an image-only
submission is a legitimate thing to say, and a blank `TextBlock' would
be a sentinel for one (the vendor refuses it, too)."
  (let ((blocks nil)
        (words nil))
    (cl-flet ((flush ()
                (let ((text (apply #'concat (nreverse words))))
                  (setq words nil)
                  (unless (string-blank-p text)
                    (push (zettel-workspace--input-text-block text) blocks)))))
      (dolist (part parts)
        (if (stringp part)
            (push part words)
          (flush)
          (push (zettel-workspace--input-image-block part) blocks)))
      (flush))
    (list :content (list :blocks (nreverse blocks)))))

(defun zettel-workspace--input-optimistic-clear (ws raw)
  "Clear WS's composer and record RAW the instant a from-buffer prompt is sent.
Owner ruling: when the user submits from the composer (hits return), Emacs
ALWAYS clears the input window and records the prompt IMMEDIATELY, whether
or not the daemon ever acks.  So this runs AT DISPATCH, before the wire
call, never in an ack callback: a missing, slow, failed or erroring ack no
longer leaves the composer full.

Nothing is lost by clearing early.  RAW is pushed onto the input history
ring here, so the user can recall it with history-prev even on a refusal
that is not queued.  And a transport failure writes the full said to the
durable held-prompt ingress (see `zettel-workspace--input-on-failure'), which is
independent of the composer.  Between the ring and the ingress, the erased
draft is always recoverable.

The images go with the text, because they ARE text: each is a marker
character the erase removes.  The ring records the composer's contents
as they stood, images included, so recalling the entry brings them back.
The ring is persisted once here.

RETURNS A SNAPSHOT of everything this erased -- the composer's text (its
images among it) and point, and the history ring and browse index as they
stood BEFORE the push, with the unsent-discard marker the push may clear.
`zettel-workspace--input-restore' puts it all back when
the daemon REFUSES the submission, so a refused prompt is never in
history and never costs the user their words or images.  (Regression watch: the
optimistic clear landed without a restore arm, and six composer
integration scenarios read an empty composer after a refusal.)"
  (let ((buf (zettel-workspace--input-buffer ws))
        (snapshot nil))
    (when buf
      (with-current-buffer buf
        (setq snapshot (list :buffer buf
                             :text (buffer-string)
                             :point (point)
                             :history zettel-workspace--input-history
                             :history-index zettel-workspace--history-index
                             :discard-entry zettel-workspace--history-discard-entry))
        (zettel-workspace--history-push (buffer-string))
        (zettel-workspace--history-reset)
        (erase-buffer)))
    (zettel-workspace--history-save ws)
    (zettel-workspace--info ws "elisp.input.optimistic-clear ws={ws} raw-len={raw_len} buffer={buffer} composer-held-text={held}"
                      :ws ws :raw_len (length raw) :buffer (and buf t)
                      :held (and snapshot (not (string-empty-p (plist-get snapshot :text)))))
    snapshot))

(defun zettel-workspace--input-restore (ws snapshot)
  "Put WS's composer back exactly as SNAPSHOT found it, after a REFUSAL.
A refusal is the daemon saying the prompt did NOT land, so every trace of
the optimistic clear is undone: the text and point return (the images
with it, since each is a character of it), and the history ring and
browse index go back to their pre-push values -- a refused prompt is
never in history.  The ring is re-persisted so the un-push survives a
restart.

SNAPSHOT is nil for any submission that was never taken from the composer
(a canned command, a metaprompt read, a queue re-drive), and then this is
a no-op: those left the user's own draft alone and there is nothing to
restore.  A composer buffer that has since been killed is likewise
nothing to restore into."
  (let ((buf (plist-get snapshot :buffer)))
    (cond
     ((null snapshot)
      (zettel-workspace--log-verbose ws "elisp.input.restore-skipped ws={ws} reason=no-snapshot" :ws ws))
     ((not (buffer-live-p buf))
      (zettel-workspace--log ws "elisp.input.restore-skipped ws={ws} reason=buffer-dead" :ws ws))
     (t
      (with-current-buffer buf
        (let ((zettel-workspace--history-navigating t)
              (text (plist-get snapshot :text)))
          (erase-buffer)
          (insert text)
          (goto-char (min (plist-get snapshot :point) (point-max)))
          (zettel-workspace-prompt-entries-report-now))
        (setq zettel-workspace--input-history (plist-get snapshot :history))
        (setq zettel-workspace--history-index (plist-get snapshot :history-index))
        (setq zettel-workspace--history-discard-entry (plist-get snapshot :discard-entry)))
      (zettel-workspace--history-save ws)
      (zettel-workspace--log ws "elisp.input.restored ws={ws} text-len={text_len} images={images}"
                       :ws ws :text_len (length (plist-get snapshot :text))
                       :images (length (zettel-workspace-input-attachments ws)))))))

(defun zettel-workspace--input-accepted (ws raw arm &optional from-buffer)
  "Finish an ACCEPTED submission for WS: keep the record, clear what was sent.
ARM names which accepted arm answered, for the log.  Applies to every
success arm: a minted turn, a resolved command panel, a
recognized-but-unsupported command and a session-acting command the
daemon acted on are all answers, and none of them leaves the sent text
owed a resend.

FROM-BUFFER says the submitted text WAS the composer\='s contents.  When
it is, THIS FUNCTION DOES NOT touch the composer or the history ring:
`zettel-workspace--input-optimistic-clear' already erased the composer (its
images with it), pushed it to history, reset the position and saved the
ring at dispatch time (owner ruling: a from-buffer
submit clears and records on return regardless of the ack).  Re-doing any
of it here would double-push history or error on the already-empty
composer, so the accept path for a from-buffer submission only logs and
puts back a draft a highlight set aside
\(`zettel-workspace--input-restore-highlight-draft').

For a NON-from-buffer accept -- a canned command send
(`zettel-workspace-update-pr\=' and every other explicit-TEXT site), a
metaprompt read, a queue re-drive -- the composer is left alone: those
compose their own words and erasing an unrelated half-written draft the
user never submitted would destroy work the daemon was never told about
(ruling on audit-3 #51, which protected an UNRELATED draft; it never
reached the from-buffer path, which now clears optimistically instead).
RAW is still pushed onto the ring -- a canned prompt WAS sent -- but the
history POSITION is left where it was, because a surviving draft keeps its
navigation state.  The draft's images stay in it too: a caller-composed
prompt never carried them."
  (if from-buffer
      (progn
        (zettel-workspace--log ws "elisp.input.accepted ws={ws} arm={arm} raw-len={raw_len} from-buffer=t (optimistic clear already applied at dispatch)"
                         :ws ws :arm (prin1-to-string arm) :raw_len (length raw))
        (zettel-workspace--input-restore-highlight-draft ws))
    (let ((buf (zettel-workspace--input-buffer ws)))
      (when buf
        (with-current-buffer buf
          (zettel-workspace--history-push raw)))
      (zettel-workspace--history-save ws)
      (zettel-workspace--log ws "elisp.input.accepted ws={ws} arm={arm} raw-len={raw_len} buffer={buffer} from-buffer=nil"
                       :ws ws :arm (prin1-to-string arm) :raw_len (length raw) :buffer (and buf t)))))

(defun zettel-workspace--input-on-success (ws raw origin success &optional from-buffer)
  "Handle a `SubmitPromptSuccess' for WS.  ORIGIN and RAW name the send.
SUCCESS is the decoded outcome oneof.  FROM-BUFFER says RAW came from the
composer, which is the only thing that entitles an acceptance to erase
it."
  (pcase (plist-get success :arm)
    (:turn
     (zettel-workspace--info ws "elisp.input.turn-minted ws={ws} origin={origin} turn={turn}"
                       :ws ws :origin (prin1-to-string origin) :turn (prin1-to-string (plist-get (plist-get success :value) :turn)))
     (zettel-workspace--input-accepted ws raw :turn from-buffer)
     (when from-buffer
       (zettel-workspace--input-remember-sent-turn ws (plist-get (plist-get success :value) :turn)))
     (zettel-workspace--run-send-posthooks ws raw))
    ((and (or :command-panel :command-refused :command-acted) arm)
     ;; Answered, nothing to await.  The webapp draws the panel or the
     ;; refusal card; Emacs's whole reaction is to stop waiting.
     (zettel-workspace--info ws "elisp.input.command-answered ws={ws} origin={origin} arm={arm} value={value}"
                       :ws ws :origin (prin1-to-string origin) :arm (prin1-to-string arm) :value (prin1-to-string (plist-get success :value)))
     (zettel-workspace--input-accepted ws raw arm from-buffer))
    (:ask-answered
     ;; The send answered the ask standing on the feed: no turn was
     ;; minted, so nothing is awaited and no send posthook runs.  The
     ;; card's re-push in the webapp is the visible effect.
     (zettel-workspace--info ws "elisp.input.ask-answered ws={ws} origin={origin} raw-len={raw_len}"
                       :ws ws :origin (prin1-to-string origin) :raw_len (length raw))
     (zettel-workspace--input-accepted ws raw :ask-answered from-buffer))
    (:response-revising
     ;; The send asked about words highlighted in a final response: the
     ;; daemon revises that response in place and mints no turn, so
     ;; nothing is awaited and no send posthook runs.  The bubble's
     ;; redraw in the webapp is the visible effect.
     (zettel-workspace--info ws "elisp.input.response-revising ws={ws} origin={origin} row={row} raw-len={raw_len}"
                       :ws ws :origin (prin1-to-string origin)
                       :row (prin1-to-string (plist-get (plist-get (plist-get success :value) :row) :value))
                       :raw_len (length raw))
     (zettel-workspace--input-accepted ws raw :response-revising from-buffer))
    (:question-sent
     ;; The send was the question about a card: the daemon handed it,
     ;; quoting the card, to an ephemeral intake workspace it created for
     ;; the question, which acknowledges this workspace in its own time.
     ;; Nothing is awaited here.
     (let* ((value (plist-get success :value))
            (recipient (plist-get value :recipient)))
       (zettel-workspace--info ws "elisp.input.question-sent ws={ws} origin={origin} row={row} recipient={recipient} raw-len={raw_len}"
                         :ws ws :origin (prin1-to-string origin) :row (prin1-to-string (plist-get (plist-get value :row) :value))
                         :recipient (prin1-to-string recipient) :raw_len (length raw))
       (message "[zettel] Asked %s…" recipient))
     (zettel-workspace--input-accepted ws raw :question-sent from-buffer))
    (arm
     (zettel-workspace--error ws "elisp.input.unknown-success-arm ws={ws} arm={arm}" :ws ws :arm (prin1-to-string arm)))))

(defconst zettel-workspace--input-handover-arms '(:transferring-away :not-yet-adopted)
  "Refusal arms that are HANDOVER SIGNALS rather than user-facing failures.
The same two arms verbs.el routes, for the same reason: the fanout makes
the handover ordering enforced BY REFUSAL on EVERY per-workspace rpc, and
SubmitPrompt is one.  A lagging client self-heals from the refusal, so
telling the user their submission was refused would be reporting a fault
during the one rollout that is supposed to be invisible.")

(defun zettel-workspace--input-on-handover-refusal (ws said origin raw arm key &optional delivery)
  "Route ARM, a handover refusal of WS's submission, and HOLD the prompt.
Two acts, both required.  host.el walks the handover -- the redial, the
adopt, the webview -- because the refusal is the same fact its own pushes
carry.  The prompt itself is written to the durable held-prompt ingress
under THIS attempt\='s KEY: it was refused, not consumed, so re-driving
it is a RETRY of this submission and must go back out under the same key
for the daemon to recognize a duplicate.  The daemon that owns the
workspace once the handover ends ingests it.

The composer KEEPS its text: nothing here says the prompt landed, and the
user is left able to see exactly what they wrote.  DELIVERY is the
attempt's own `SubmitPromptDelivery' keyword (nil for the ordinary one),
held with it so the re-drive asks for the same delivery."
  (zettel-workspace--info ws "elisp.input.handover-refusal ws={ws} origin={origin} arm={arm} key={key} delivery={delivery}"
                    :ws ws :origin (prin1-to-string origin) :arm (prin1-to-string (plist-get arm :arm)) :key key :delivery (prin1-to-string delivery))
  (zettel-workspace-host-handle-refusal ws arm)
  (zettel-workspace--input-hold ws said origin raw key delivery))

(defconst zettel-workspace--input-deferred-held-arms '(:merging :cold-gate :no-session)
  "Refusal arms a DEFERRED submission is HELD through rather than refused by.
Each is a standing condition the daemon answers \='not now\=' for -- a merge
in flight, a cold gate the user answers in the panel, a session the daemon
is bringing up -- and a deferral already asked for \='later\='.  So the
prompt goes to the durable held-prompt ingress under its own key and
delivery, whose retry holds it until the condition clears, instead of
being drawn as a refusal the user must resubmit (owner ruling, 2026-09-28:
a cold gate and a merge still hold deferred prompts).")

(defun zettel-workspace--input-on-deferred-refusal (ws said origin raw arm key)
  "Hold WS's DEFERRED submission, which the daemon answered ARM, on disk.
ARM is one of `zettel-workspace--input-deferred-held-arms'.  It is an ANSWER
about a standing condition, not a fault, so it is recorded at INFO; the
prompt is written to the held-prompt ingress under KEY with its deferred
delivery, and the daemon's ingress re-drives it until the condition
clears."
  (zettel-workspace--info ws "elisp.input.deferred-held ws={ws} origin={origin} arm={arm} key={key}"
                    :ws ws :origin (prin1-to-string origin) :arm (prin1-to-string arm) :key key)
  (zettel-workspace--input-hold ws said origin raw key :deferred))

(defconst zettel-workspace--input-bubble-refusal-labels
  '((:not-deliverable . "no route to that agent")
    (:agent-busy . "that agent's own turn is running"))
  "The user-facing sentence for each SubmitPromptBubbleRefused kind.
The two kinds are the same user act meeting the same answer, so they are
drawn alike -- only the sentence differs.")

(defun zettel-workspace--input-on-bubble-refusal (ws origin refused)
  "Draw REFUSED, the shim\='s refusal of WS\='s bubble-addressed prompt.
ORIGIN is the submission\='s own.  REFUSED is the decoded
`SubmitPromptBubbleRefused\=' (`:detail\=' `:kind\=').  An unknown kind is a
contract breach the codec already refuses, so reaching one here is
recorded at ERROR rather than drawn as a plain refusal."
  (let* ((kind (plist-get (plist-get refused :kind) :arm))
         (detail (plist-get refused :detail))
         (label (cdr (assq kind zettel-workspace--input-bubble-refusal-labels))))
    (if (null label)
        (progn
          (zettel-workspace--error ws "elisp.input.bubble-refused-unknown-kind ws={ws} kind={kind}" :ws ws :kind (prin1-to-string kind))
          (message "zettel: the prompt was refused for this agent (%S)" kind))
      (zettel-workspace--warn ws "elisp.input.bubble-refused ws={ws} origin={origin} kind={kind} detail={detail}"
                        :ws ws :origin (prin1-to-string origin) :kind (prin1-to-string kind) :detail detail)
      (zettel-workspace--input-flash ws (format "refused: %s" label))
      (message "zettel: refused -- %s%s" label
               (if (string-empty-p detail) "" (format " (%s)" detail))))))

(defconst zettel-workspace--input-cold-gate-flash
  "cold gate: answer it in the panel (clear / compact / resume)"
  "The composer flash for `SubmitPromptError''s `cold_gate' arm.
A SESSION EXISTS -- the shim is up, which is exactly why the gate could
be raised -- and it takes no prompt until the gate is answered, which
happens in the panel and nowhere else.  So the sentence names the place
the answer is given rather than reporting a broken session.")

(defconst zettel-workspace--input-ask-not-standing-flash
  "the ask was already answered; nothing was sent"
  "The composer flash for `SubmitPromptError''s `ask_not_standing' arm.
The send was a standing ask's typed answer and the ask settled before it
arrived, so it reached nobody and the text stays in the composer.")

(defconst zettel-workspace--input-ask-session-ended-flash
  "the question's session ended before it was answered; nothing was sent"
  "The composer flash for `SubmitPromptError''s `ask_session_ended' arm.
The send was a standing ask's typed answer, and the session that posed the
ask no longer holds it: the daemon settled the card abandoned, so the
answer reached nobody and the text stays in the composer.  The next send
is an ordinary prompt.")

(defconst zettel-workspace--input-thread-awaiting-first-answer-flash
  "the thread's first answer is still coming; send this once it lands"
  "The composer flash for `SubmitPromptError''s `thread_awaiting_first_answer'.
A chat thread's first question is still being answered, so there is no
answer yet to ask another question of.  Nothing was sent and the text
stays in the composer, to be sent once the answer lands.")

(defconst zettel-workspace--input-no-session-flash
  "no session, and the daemon could not start one; nothing was sent"
  "The composer flash for `SubmitPromptError''s `no_session' arm.
A workspace whose session is merely down -- hibernated, or never
started -- is NOT this arm: the daemon holds the prompt or act and starts
the session for it, and the composer is answered with the hold.  This arm
is a workspace with no session that the daemon could not bring back, so
the sentence says exactly that: nothing was sent, and nothing is being
started.  The text stays in the composer.  It used to read \"no session;
the daemon is starting it\", which on 2026-11-09 was false for a
/compact sent to a hibernated workspace.")

(defconst zettel-workspace--input-update-response-flash "response not updated"
  "The flash and echo of a refused update of a response (`M-s-RET').")

(defun zettel-workspace--input-refusal-detail (reason)
  "The daemon's `detail' sentence a refusal REASON carries, or \"\".
REASON is a decoded `SubmitPromptError' reason, (:arm ARM :value VALUE).
The one reading of the arms that carry the daemon's own account (the cold
gate, a refused model, no session), so no arm reads it differently."
  (or (plist-get (plist-get reason :value) :detail) ""))

(defun zettel-workspace--input-say-refusal (ws flash &optional detail)
  "Tell the user about a refused submission of WS: FLASH in the composer,
and FLASH in the echo area followed by \=` (DETAIL)\=' when DETAIL is a
non-empty string.  DETAIL is the daemon's own account, echoed verbatim and
never switched on.  The one way a refusal arm with a fixed sentence says
itself, so no arm words its echo differently from its flash."
  (zettel-workspace--input-flash ws flash)
  (message "zettel: %s%s" flash
           (if (or (null detail) (string-empty-p detail)) "" (format " (%s)" detail))))

(defun zettel-workspace--input-on-error (ws said origin raw error key &optional snapshot delivery)
  "Handle a `SubmitPromptError' for WS.
EVERY arm here is the daemon saying the prompt did NOT land, so the FIRST
thing this does is hand SNAPSHOT to `zettel-workspace--input-restore=': a
from-buffer submission gets its text (images and all), its point and its
history ring back exactly as they were before the optimistic clear, and
the refused prompt is never left in history.  SNAPSHOT is nil for a
canned/metaprompt/re-drive send, which cleared nothing to begin with.
Wherever a docstring below says \"the text stays where it is\" it means
this arm adds no further erase: the restore above has already put the
composer back.
ERROR is the decoded error message.  Its `merging' arm means the prompt
arrived after a merge began and would be orphaned, so the user resubmits
once the merge resolves.  Its two HANDOVER arms are not failures at all
and are routed to host.el.  Its `duplicate_submission' arm says the key
was already accepted, so the earlier submission stands and nothing is
resent.  Its `bubble_refused' arm is the SHIM's refusal of a
bubble-addressed prompt, relayed by kind and drawn to the user without
being queued.  Its `cold_gate' arm says a session EXISTS and is parked on
the user's remediation choice, and its `no_session' arm says there is no
session at all; both are answered elsewhere -- the panel and the daemon's
own bring-up -- so both are drawn and neither is queued.  Every other arm
is a refusal this composer
has no treatment for: it is recorded at ERROR naming the arm and drawn to
the user, and the text stays where it is.

SAID, RAW and KEY are the submission='s own, carried so a handover
refusal can re-drive the very prompt that was refused.  DELIVERY is its
`SubmitPromptDelivery' keyword: a DEFERRED submission is HELD through the
arms in `zettel-workspace--input-deferred-held-arms' rather than refused by
them."
  (zettel-workspace--input-restore ws snapshot)
  (let* ((reason (plist-get error :reason))
         (arm (plist-get reason :arm)))
    (if (and (eq delivery :deferred) (memq arm zettel-workspace--input-deferred-held-arms))
        (zettel-workspace--input-on-deferred-refusal ws said origin raw arm key)
      (pcase arm
        (:merging
         (zettel-workspace--warn ws "elisp.input.refused-merging ws={ws} origin={origin}" :ws ws :origin (prin1-to-string origin))
         (zettel-workspace--input-flash ws "refused: merge in flight")
         (message "zettel: refused -- a merge is in flight for this workspace"))
        (:duplicate-submission
         ;; The key was already accepted for this workspace, so the earlier
         ;; submission stands.  Nothing landed twice and nothing is owed a
         ;; resend: this is an ANSWER about identity, not a transport
         ;; failure, so the prompt is NOT queued.  The text and its
         ;; images stay put so the user can see what they wrote.
         (zettel-workspace--warn ws "elisp.input.duplicate-submission ws={ws} origin={origin} arm={arm} key={key}"
                           :ws ws :origin (prin1-to-string origin) :arm (prin1-to-string arm) :key key)
         (message "zettel: this submission's key was already accepted; the earlier submission stands"))
        (:cold-gate
         ;; The session is PARKED AT ITS COLD GATE.  It exists and is
         ;; serving; it simply takes no prompt until the user answers the
         ;; gate in the panel, so this is an ANSWER about a standing the
         ;; user resolves, not a fault and not an outage: it is recorded at
         ;; WARN, the prompt is NOT queued (a re-drive would meet the same
         ;; gate), and the text stays where it is.  The gate's own `detail'
         ;; -- the same sentence the gate card and the footer carry -- is
         ;; echoed verbatim; it is never switched on.
         (let ((detail (zettel-workspace--input-refusal-detail reason)))
           (zettel-workspace--warn ws "elisp.input.refused-cold-gate ws={ws} origin={origin} arm={arm} detail={detail}"
                             :ws ws :origin (prin1-to-string origin) :arm (prin1-to-string arm) :detail detail)
           (zettel-workspace--input-say-refusal ws zettel-workspace--input-cold-gate-flash detail)))
        ((or :model-not-in-catalog :model-refused)
         ;; A `/model' ACT WAS REFUSED: the model is not in this session's
         ;; catalog, or the vendor refused the change.  The act was not
         ;; applied and the session runs on as before.  This is an ANSWER,
         ;; never an outage -- before the arm existed the refusal left the
         ;; daemon as a bare 400 and this composer HELD the prompt as if the
         ;; daemon were unreachable, so nothing ran and nothing said why.
         ;; Recorded at INFO (a refusal the user asked for, not a defect),
         ;; not queued (a re-drive meets the same refusal), and the refusal's
         ;; own sentence is shown verbatim.
         (let ((detail (zettel-workspace--input-refusal-detail reason)))
           (zettel-workspace--info ws "elisp.input.refused-model ws={ws} origin={origin} arm={arm} detail={detail}"
                             :ws ws :origin (prin1-to-string origin) :arm (prin1-to-string arm) :detail detail)
           (zettel-workspace--input-flash ws "model change refused")
           (message "zettel: model change refused%s"
                    (if (string-empty-p detail) "" (format " -- %s" detail)))))
        (:ask-not-standing
         ;; The send was routed as a standing ask's TYPED ANSWER and the ask
         ;; settled first.  The text was meant as that answer, so it was not
         ;; delivered as a prompt instead; it is an answer about a standing
         ;; that moved on, recorded at INFO, not queued (a re-drive would
         ;; reach the session as a prompt the user never meant), and the
         ;; text stays so the user decides what to do with it.
         (zettel-workspace--info ws "elisp.input.refused-ask-not-standing ws={ws} origin={origin} arm={arm}" :ws ws :origin (prin1-to-string origin) :arm (prin1-to-string arm))
         (zettel-workspace--input-say-refusal ws zettel-workspace--input-ask-not-standing-flash))
        (:update-response-refused
         ;; `M-s-RET' ASKED TO UPDATE A RESPONSE FROM THE PROMPT'S ENTRIES and
         ;; they name no one response (none answered, a label no response
         ;; holds, two responses, a prompt selected).  An ANSWER, recorded at
         ;; INFO and not queued: a re-drive would meet the same refusal, and
         ;; the text is restored so the entries can be corrected.  The
         ;; daemon's `detail' says which, echoed verbatim.
         (let ((detail (zettel-workspace--input-refusal-detail reason)))
           (zettel-workspace--info ws "elisp.input.refused-update-response ws={ws} origin={origin} arm={arm} detail={detail}"
                             :ws ws :origin (prin1-to-string origin) :arm (prin1-to-string arm) :detail detail)
           (zettel-workspace--input-say-refusal ws zettel-workspace--input-update-response-flash detail)))
        (:ask-session-ended
         ;; The send was routed as a standing ask's TYPED ANSWER and the
         ;; session that posed the ask is gone: the daemon settled the card
         ;; abandoned.  An answer about a dead ask, recorded at INFO and not
         ;; queued; the text stays, and the next send is an ordinary prompt.
         (zettel-workspace--info ws "elisp.input.refused-ask-session-ended ws={ws} origin={origin} arm={arm}" :ws ws :origin (prin1-to-string origin) :arm (prin1-to-string arm))
         (zettel-workspace--input-say-refusal ws zettel-workspace--input-ask-session-ended-flash))
        (:thread-awaiting-first-answer
         ;; A CHAT THREAD'S FIRST QUESTION IS STILL BEING ANSWERED: there is
         ;; no answer yet for this one to be asked of.  An ordinary answer,
         ;; recorded at INFO and not queued (a re-drive would meet the same
         ;; refusal until the answer lands); the text stays in the composer.
         (zettel-workspace--info ws "elisp.input.refused-thread-awaiting-first-answer ws={ws} origin={origin} arm={arm}" :ws ws :origin (prin1-to-string origin) :arm (prin1-to-string arm))
         (zettel-workspace--input-say-refusal ws zettel-workspace--input-thread-awaiting-first-answer-flash))
        (:no-session
         ;; The workspace has NO SESSION AND THE DAEMON COULD NOT BRING ONE
         ;; BACK (a session that is merely down is held and revived, never
         ;; refused).  Like the cold gate this is an answer rather than a
         ;; transport failure, but a genuine refusal, so it is recorded at
         ;; WARN and the prompt is not queued; the text stays so the user can
         ;; resubmit once a session is up.  The daemon's `detail' says why
         ;; it could not, echoed verbatim; it is never switched on.
         (let ((detail (zettel-workspace--input-refusal-detail reason)))
           (zettel-workspace--warn ws "elisp.input.refused-no-session ws={ws} origin={origin} arm={arm} detail={detail}"
                             :ws ws :origin (prin1-to-string origin) :arm (prin1-to-string arm) :detail detail)
           (zettel-workspace--input-say-refusal ws zettel-workspace--input-no-session-flash detail)))
        (:bubble-refused
         ;; The SHIM refused a bubble-addressed prompt and the daemon relayed
         ;; the refusal BY KIND.  Both kinds are the same answer to the user
         ;; ("not this agent, not now"), so both are drawn alike and neither
         ;; is queued: a re-drive would meet the same refusal.  The shim's
         ;; `detail' is echoed verbatim for the human and for the log; it is
         ;; never switched on.
         (zettel-workspace--input-on-bubble-refusal ws origin (plist-get reason :value)))
        ((pred (lambda (a) (memq a zettel-workspace--input-handover-arms)))
         (zettel-workspace--input-on-handover-refusal ws said origin raw reason key delivery))
        (_
         (zettel-workspace--error ws "elisp.input.unknown-error-arm ws={ws} arm={arm}" :ws ws :arm (prin1-to-string arm))
         (message "zettel: submission refused (%S)" arm))))))

(defun zettel-workspace--input-on-update-response-failure (ws origin raw detail key)
  "Handle a TRANSPORT failure of WS's update of a response.
An update is a request about the response as it stands NOW, so it is never
written to the held-prompt ingress: a re-drive after a restart would revise
a response the person may have moved on from, or be sent as the ordinary
prompt it is not.  The words stay in the input history (RAW), and the
person is told, so they send the update again once the daemon answers."
  (zettel-workspace--error ws "elisp.input.update-response-transport-failure ws={ws} origin={origin} key={key} detail={detail}"
                     :ws ws :origin (prin1-to-string origin) :key key :detail (prin1-to-string detail))
  (zettel-workspace--input-flash ws "update failed -- send it again")
  (message "zettel: the daemon did not answer the update; it was not held (input history keeps: %s)" raw))

(defun zettel-workspace--input-on-failure (ws said origin raw detail key &optional delivery)
  "Handle a TRANSPORT failure for WS's submission.
The daemon never answered, so nothing is known about whether the prompt
landed.  The full SAID is written to the durable held-prompt ingress
(`zettel-workspace--input-hold'), which the daemon ingests once it serves --
the entry is independent of the composer, so a from-buffer submission
that was optimistically cleared at dispatch loses nothing: its words ride
the ingress AND sit in the history ring.  This path adds no erase and no
restore of the composer.

KEY is THIS attempt\='s idempotency key and rides into the entry: the
re-drive is a RETRY of this submission, not a second turn, so the daemon
answers an attempt that did land as a duplicate and delivers it once.
DELIVERY rides with it, so a deferred prompt is re-driven deferred."
  (if (eq delivery :update-response)
      (zettel-workspace--input-on-update-response-failure ws origin raw detail key)
    (zettel-workspace--error ws "elisp.input.transport-failure ws={ws} origin={origin} key={key} detail={detail}"
                       :ws ws :origin (prin1-to-string origin) :key key :detail (prin1-to-string detail))
    (when (zettel-workspace--input-hold ws said origin raw key delivery)
      (zettel-workspace--input-flash ws "send failed -- held until the daemon is back")
      (message "zettel: the daemon did not answer; the prompt is held"))))

(defun zettel-workspace--input-hold (ws said origin raw key &optional delivery)
  "Hold SAID for WS in the durable ingress under ORIGIN, KEY and DELIVERY.
DELIVERY is the attempt's `SubmitPromptDelivery' keyword, nil for the
ordinary delivery.
THE ONE PATH a prompt the daemon did not take goes down: it is written to
disk (`zettel-workspace-held-ingress-write'), where it survives a restart of
Emacs, the daemon and the shim, and the daemon ingests it into its own
held queue once it serves.  Emacs keeps no copy in memory.  Returns the
entry's path, or nil when it could not be written -- then the failure is
an ERROR record and a message naming RAW, which the history ring also
still holds, so the words are never lost silently."
  (condition-case err
      (zettel-workspace-held-ingress-write ws said origin key delivery)
    (error
     (zettel-workspace--error ws "elisp.input.hold-failed ws={ws} origin={origin} key={key} cause={cause}"
                        :ws ws :origin (prin1-to-string origin) :key key :cause (prin1-to-string err))
     (message "zettel: the prompt could not be saved for the daemon (%s); it is in the input history: %s"
              (error-message-string err) raw)
     nil)))

(cl-defun zettel-workspace--input-submit (ws said origin raw &optional key from-buffer snapshot delivery)
  "Submit SAID to WS with ORIGIN; RAW is the user's own text for the record.
Resolves the workspace ref and the connection, mints the idempotency key,
and dispatches the answer arms.  Returns the idempotency key.

KEY re-uses an earlier attempt\='s idempotency key instead of minting a
fresh one, because a re-drive is a RETRY and not a second turn.

FROM-BUFFER says RAW was read out of the composer, and rides all the way
to the acceptance because only a composer-sourced submission may erase
the composer.  A canned command, a metaprompt read and a queue re-drive
all compose their own text and leave the user\='s draft alone.

DELIVERY is the `SubmitPromptDelivery' keyword the submission asks for
(`:deferred' for `SPC j RET', `:now' for `C-RET', `:update-response' for
`M-s-RET'), nil for the ordinary delivery.  It rides the
request and every path that holds the prompt on disk.

The ref is REQUIRED on every submit: it names WHICH workspace the
submission belongs to, and it is the daemon-minted echo token, never a
value Emacs constructs from a path."
  (let ((ref (zettel-workspace-host-ref ws))
        (conn (zettel-workspace-host-conn-or-primary ws))
        (first-attempt (null key))
        (key (or key (zettel-workspace--uuid))))
    (zettel-workspace--with-log-context
     ws key
     (lambda ()
       ;; SENDING CLOSES A STANDING NEWS DIGEST (owner request, 2026-10-06):
       ;; the user has moved on to the conversation.  Only the first attempt
       ;; closes it -- a retry re-drives a send the user made earlier.
       (when first-attempt
         (zettel-workspace--input-dismiss-overlays ws))
       (unless ref
         (zettel-workspace--fatal ws "elisp.input.submit-no-ref ws={ws} origin={origin}" :ws ws :origin (prin1-to-string origin)))
       (unless conn
         (zettel-workspace--warn ws "elisp.input.submit-no-conn ws={ws} origin={origin}" :ws ws :origin (prin1-to-string origin))
         (zettel-workspace--input-on-failure
          ws said origin raw (list :kind :transport :message "no daemon connection") key delivery)
         (cl-return-from zettel-workspace--input-submit key))
       (zettel-workspace--info ws "elisp.input.submit ws={ws} origin={origin} key={key} blocks={blocks} selection={selection} delivery={delivery}"
                         :ws ws :origin (prin1-to-string origin) :key key :blocks (length (plist-get (plist-get said :content) :blocks))
                         :selection (prin1-to-string (zettel-workspace-host-selection ws)) :delivery (prin1-to-string delivery))
       (zettel-workspace-rpc-submit-prompt
        conn
        ;; No reply target rides the request: the daemon applies its own
        ;; selection to the prompt and ends it, pushing the result.
        (append (list :said said :idempotency-key key
                      :origin origin :workspace ref)
                (when delivery (list :delivery delivery))
                ;; THE PERSON'S SEND IS TIMED TO ITS ECHO on the page
                ;; (webapp/src/prompt-echo.ts); a retry's wait is not.
                (when first-attempt
                  (list :submitted-at-unix-ms (zettel-workspace--now-unix-ms))))
        :on-response
        (lambda (response)
          (zettel-workspace--with-log-context
           ws key
           (lambda ()
             (pcase (plist-get response :arm)
               (:success (zettel-workspace--input-on-success
                          ws raw origin (plist-get response :value) from-buffer))
               (:error (zettel-workspace--input-on-error
                        ws said origin raw (plist-get response :value) key snapshot delivery))
               (arm
                (zettel-workspace--error ws "elisp.input.unknown-response-arm ws={ws} arm={arm}"
                                   :ws ws :arm (prin1-to-string arm)))))))
        :on-failure
        (lambda (detail)
          (zettel-workspace--with-log-context
           ws key
           (lambda ()
             (zettel-workspace--input-on-failure ws said origin raw detail key delivery)))))
       key))))

;;;; ---- The send pipeline ------------------------------------------------

(defun zettel-workspace--read-input-parts (ws)
  "Return WS's composer contents as ordered PARTS, or nil with no composer.
The one place every send site reads the composer through: words and
images in the order they stand (`zettel-workspace--input-parts')."
  (let ((buf (zettel-workspace--input-buffer ws)))
    (if buf
        (with-current-buffer buf
          (let ((parts (zettel-workspace--input-parts)))
            (zettel-workspace--log-verbose ws "elisp.input.read ws={ws} parts={parts} images={images}"
                                     :ws ws :parts (length parts)
                                     :images (length (zettel-workspace--input-parts-images parts)))
            parts))
      (zettel-workspace--log-verbose ws "elisp.input.read-no-buffer ws={ws}" :ws ws)
      nil)))

(defun zettel-workspace--read-input-buffer (ws)
  "Return the WORDS of WS's input buffer, or nil with no composer.
The images among them are NOT part of that text: a caller that reads the
draft as words (a command prefix, a seeded prompt) gets the words."
  (when (zettel-workspace--input-buffer ws)
    (zettel-workspace--input-parts-text (zettel-workspace--read-input-parts ws))))

(defun zettel-workspace--send (origin &optional prompt ws force-metaprompt delivery)
  "Submit PROMPT (or the input buffer's contents) to workspace WS.
ORIGIN is this send site's own `PromptOrigin' keyword and is REQUIRED --
it rides the wire and the daemon persists it onto the turn's durable
record.  When PROMPT is nil the text comes from the input buffer, and
that from-buffer submission is cleared OPTIMISTICALLY -- the composer is
erased and the prompt recorded the instant the user hits return, before
the wire call and regardless of whether the daemon ever acks (owner
ruling; the history ring and the held-prompt ingress are what keep the erased
draft recoverable, so nothing is lost).  When PROMPT is supplied the text
was composed by the caller (a canned command, a metaprompt, a queue
re-drive), and the user's own draft is left untouched -- those sites
record their prompt on the ack instead.  When WS is nil the current
workspace is used.  FORCE-METAPROMPT prepends the on-demand
read-directive.  DELIVERY is the `SubmitPromptDelivery' keyword the
submission asks for (`:now' for `C-RET'), nil for the ordinary one.

While the composer is editing a held prompt, a from-buffer send COMMITS
the edit instead (`zettel-workspace-held-edit-commit') and returns nil.

An EMPTY from-buffer send asks the workspace's shim for its scheduled
vendor-error retry now (`zettel-workspace-verb-retry-vendor-error'); nothing is
sent as content.

Returns the submission's idempotency key, or nil when nothing was sent."
  (interactive (list :user-sent))
  (unless (memq origin zettel-workspace--input-origins)
    (zettel-workspace--fatal ws "elisp.input.invalid-origin origin={origin}" :origin (prin1-to-string origin)))
  (let ((ws (or ws (zettel-workspace--ws-current-name))))
    (unless ws
      (zettel-workspace--fatal '(:zettel-workspace-central "the record reports that no workspace exists") "elisp.input.no-workspace origin={origin} prompt-supplied={prompt_supplied}"
                         :origin (prin1-to-string origin) :prompt_supplied (not (null prompt))))
    (zettel-workspace--info ws "elisp.input.send ws={ws} origin={origin} force-metaprompt={force_metaprompt} from-buffer={from_buffer} delivery={delivery} this-command={this_command} last-input-event={last_input_event} kbd-macro={kbd_macro} evil-recording-repeat={evil_recording_repeat} evil-repeat-info-len={evil_repeat_info_len}"
                      :ws ws :origin (prin1-to-string origin) :force_metaprompt force-metaprompt :from_buffer (null prompt) :delivery (prin1-to-string delivery)
                      :this_command (prin1-to-string this-command)
                      :last_input_event (key-description (vector last-input-event))
                      :kbd_macro (and executing-kbd-macro t)
                      :evil_recording_repeat (prin1-to-string (bound-and-true-p evil-recording-repeat))
                      :evil_repeat_info_len (length (bound-and-true-p evil-repeat-info)))
    (zettel-workspace--input-check-gate ws)
    (let* ((parts (if prompt (list prompt) (zettel-workspace--read-input-parts ws)))
           (raw (zettel-workspace--input-parts-text parts))
           (images (zettel-workspace--input-parts-images parts))
           (empty-p (and (string-empty-p (string-trim raw)) (null images))))
      (if empty-p
          (progn
            (zettel-workspace--info ws "elisp.input.send-empty ws={ws} origin={origin} -- nothing to send"
                              :ws ws :origin (prin1-to-string origin))
            ;; RET IN AN EMPTY COMPOSER RETRIES A FAILED TURN NOW (owner
            ;; ruling, 2026-10-20): the shim makes its scheduled retry at
            ;; once, with nothing sent as content.  With no retry scheduled
            ;; the shim answers so and nothing happens, as before.
            (when (null prompt)
              (zettel-workspace-verb-retry-vendor-error ws))
            nil)
        (zettel-workspace--input-refuse-missing-images ws parts)
        (let* ((from-buffer (null prompt))
               (said (zettel-workspace--input-said
                      (zettel-workspace--prepare-input-parts ws parts force-metaprompt))))
          ;; A HELD-PROMPT EDIT TURNS THE COMPOSER'S SEND INTO ITS COMMIT:
          ;; the words replace the held prompt's content rather than going
          ;; out as a new prompt.  The composer is cleared and the words
          ;; recorded exactly as a send clears and records them.
          (if (and from-buffer (zettel-workspace-held-edit-active-p ws))
              (progn
                (zettel-workspace--info ws "elisp.input.send-commits-held-edit ws={ws} origin={origin}" :ws ws :origin (prin1-to-string origin))
                (zettel-workspace-held-edit-commit
                 ws said (zettel-workspace--input-optimistic-clear ws raw))
                nil)
            (when from-buffer
              (zettel-workspace--ws-put ws :composer-prompted-at (float-time)))
            ;; A PROMPT THE USER SENDS IS THEIR INTERACTION WITH THE
            ;; WORKSPACE (`zettel-workspace-host-report-interaction').  A queue
            ;; drain is the editor sending a prompt written earlier, not the
            ;; user writing to the workspace now, so it reports nothing.
            (unless (eq origin zettel-workspace--prompt-queue-drain-origin)
              (zettel-workspace-host-report-interaction ws :composer-typed))
            (zettel-workspace--kickoff-prompt-summary ws raw)
            ;; `(null prompt)' is the one fact that says the words came out
            ;; of the composer.  A from-buffer submission clears the composer
            ;; and records RAW HERE, at dispatch, so a missing or failed ack
            ;; can never leave the composer full (owner ruling).  `said' was
            ;; already built above, images and all, so the clear costs the
            ;; submission nothing.
            (let ((snapshot (when from-buffer
                              (zettel-workspace--input-optimistic-clear ws raw))))
              (zettel-workspace--input-submit ws said origin raw nil from-buffer snapshot delivery))))))))

;;;; ---- The send sites --------------------------------------------------
;;
;; ONE production site per origin, no exceptions: the vocabulary is closed
;; and durable precisely so a stored turn names the editor situation that
;; produced it.

(defun zettel-workspace-send (&optional ws)
  "Submit WS's composer contents (`PROMPT_ORIGIN_USER_SENT').
WS defaults to the current workspace."
  (interactive)
  (zettel-workspace--send :user-sent nil ws))

(defun zettel-workspace-send-and-hide ()
  "Submit the composer's contents and hide both panels."
  (interactive)
  (zettel-workspace--log (zettel-workspace--ws-current-log-name) "elisp.input.send-and-hide")
  (zettel-workspace--send :user-sent-and-hide)
  (zettel-workspace--on-simple-close))

(defun zettel-workspace-send-with-metaprompt ()
  "Submit with the metaprompt read-directive prepended.
The deliberate on-demand re-read: an ordinary send carries no directive,
because the metaprompt is already the session's system prompt."
  (interactive)
  (zettel-workspace--log (zettel-workspace--ws-current-log-name) "elisp.input.send-with-metaprompt")
  (zettel-workspace--send :user-sent-with-metaprompt nil nil t))

(defun zettel-workspace--fire-metaprompt-read (ws)
  "Submit the metaprompt read-directive to WS as a standalone message.
The programmatic half of the on-demand re-read, for callers that want the
agent to go re-read the file without any user prompt riding along.
NOTHING CALLS THIS AUTOMATICALLY.  The directive is meta-wrapped so the
daemon strips it from the drawn row; RAW is empty because no user text
sits behind a harness re-read."
  (if (not zettel-workspace-command-prefix)
      (zettel-workspace--log ws "elisp.input.metaprompt-read-disabled ws={ws}" :ws ws)
    (zettel-workspace--log ws "elisp.input.metaprompt-read ws={ws}" :ws ws)
    (zettel-workspace--input-check-gate ws)
    (zettel-workspace--input-submit
     ws
     (zettel-workspace--input-said (list (zettel-workspace--meta-wrap (zettel-workspace--command-prefix-for ws))))
     :metaprompt-read "")))

(defun zettel-workspace--append-to-input-buffer (text)
  "Append TEXT to the end of the current workspace's input buffer."
  (let* ((ws (zettel-workspace--ws-current-name))
         (buf (zettel-workspace--input-buffer ws)))
    (zettel-workspace--log ws "elisp.input.append len={len} buffer={buffer}" :len (length text) :buffer (and buf t))
    (if buf
        (with-current-buffer buf
          (goto-char (point-max))
          (insert text))
      (zettel-workspace--warn ws "elisp.input.append-no-buffer ws={ws} -- text not appended" :ws ws))))

(defun zettel-workspace-send-with-postfix ()
  "Append `zettel-workspace-send-postfix' to the composer, then submit."
  (interactive)
  (zettel-workspace--log (zettel-workspace--ws-current-log-name) "elisp.input.send-with-postfix")
  (zettel-workspace--append-to-input-buffer zettel-workspace-send-postfix)
  (zettel-workspace--send :user-sent-with-postfix))

(defun zettel-workspace--prepend-to-input-buffer (text)
  "Prepend TEXT to the start of the current workspace's input buffer."
  (let* ((ws (zettel-workspace--ws-current-name))
         (buf (zettel-workspace--input-buffer ws)))
    (zettel-workspace--log ws "elisp.input.prepend len={len} buffer={buffer}" :len (length text) :buffer (and buf t))
    (if buf
        (with-current-buffer buf
          (goto-char (point-min))
          (insert text))
      (zettel-workspace--warn ws "elisp.input.prepend-no-buffer ws={ws} -- text not prepended" :ws ws))))

(defun zettel-workspace-send-with-prefix ()
  "Prepend `zettel-workspace-send-prefix' to the composer, then submit."
  (interactive)
  (zettel-workspace--log (zettel-workspace--ws-current-log-name) "elisp.input.send-with-prefix")
  (zettel-workspace--prepend-to-input-buffer zettel-workspace-send-prefix)
  (zettel-workspace--send :user-sent-with-prefix))

;;;; ---- Numbered answers (a lone digit, `C-RET' on a multi-select) ------
;;
;; A STANDING CARD IS ANSWERED BY NUMBER.  While a question or permission
;; card stands on the root feed (the host view's `HostAsk'), a digit typed
;; into an EMPTY composer -- nothing before it but whitespace -- that names
;; one of the card's numbered choices is a click on that choice, sent at
;; once with no `RET'.  On a single-select question it answers the shown
;; question; on a multi-select it toggles the option's tick, and `C-RET'
;; with the composer still empty confirms the ticks; on a permission it
;; presses the button.  Anything else -- a digit after other text, a digit
;; no choice carries, no card standing -- is typed as usual.
;;
;; THE ANSWER IS THE CARD'S OWN VERB, naming the card's row:
;; `UpdateQuestionDraft' (pick, confirm) and `AnswerPermission', exactly as
;; the webapp's clicks send them.  A card that settled before the answer
;; arrived is refused as not standing and the composer says so; the answer
;; can never land on another card.

(defconst zettel-workspace--input-numbered-answer-prefix "answer"
  "The composer-flash prefix a numbered answer speaks under.")

(defun zettel-workspace--input-permission-buttons (permission)
  "Return PERMISSION's buttons in drawn order, each an `AnswerPermission' arm.
The order is `zettel.v1.HostAskPermission''s: allow once, always allow
when the vendor offered a standing form, deny."
  (append '(:allow-once)
          (when (plist-get permission :standing-offered) '(:allow-standing))
          '(:deny)))

(defun zettel-workspace--input-ask-choices (ask)
  "Return ASK's numbered choices in order; choice N is the Nth element.
Each choice is the answer plist `zettel-workspace--input-answer-choice' sends:
`(:verb :pick :row ROW :question-text TEXT :label LABEL)' for a question's
option, `(:verb :permission :row ROW :answer ARM)' for a permission's
button."
  (let ((row (plist-get ask :row))
        (kind (plist-get ask :kind)))
    (pcase (plist-get kind :arm)
      (:question
       (let* ((question (plist-get kind :value))
              (text (plist-get question :question-text)))
         (mapcar (lambda (option)
                   (list :verb :pick :row row :question-text text
                         :label (plist-get option :label)))
                 (plist-get (plist-get (plist-get question :selection) :value) :options))))
      (:permission
       (mapcar (lambda (answer) (list :verb :permission :row row :answer answer))
               (zettel-workspace--input-permission-buttons (plist-get kind :value))))
      (arm (error "zettel: a standing ask of kind %S has no choices" arm)))))

(defun zettel-workspace--input-composer-blank-p ()
  "Return non-nil when the current composer holds nothing but whitespace."
  (string-blank-p (buffer-substring-no-properties (point-min) (point-max))))

(defun zettel-workspace--input-numbered-choice (ws char)
  "Return the choice CHAR names on WS's standing ask, or nil.
CHAR names a choice when it is a digit 1-9, the current composer holds
nothing but whitespace, an ask stands, and the ask offers that many
choices."
  (let ((ask (zettel-workspace-host-standing-ask ws)))
    (when (and ask
               (characterp char) (<= ?1 char ?9)
               (zettel-workspace--input-composer-blank-p))
      (nth (- char ?1) (zettel-workspace--input-ask-choices ask)))))

(defun zettel-workspace--input-confirm-choice (ws)
  "Return the confirm `C-RET' sends for WS's standing ask, or nil.
Only a multi-select question is confirmed, and only from an empty
composer: with text in it `C-RET' sends that text now."
  (let* ((ask (zettel-workspace-host-standing-ask ws))
         (kind (plist-get ask :kind))
         (question (plist-get kind :value)))
    (when (and (eq (plist-get kind :arm) :question)
               (eq (plist-get (plist-get question :selection) :arm) :multi-select)
               (zettel-workspace--input-composer-blank-p))
      (list :verb :confirm :row (plist-get ask :row)
            :question-text (plist-get question :question-text)))))

(defun zettel-workspace--input-answer-refusal-text (cause)
  "Return the composer flash for a numbered answer's refusal CAUSE."
  (pcase (plist-get cause :arm)
    (:ask-not-standing "the card was already answered")
    (:ask-session-ended zettel-workspace--input-ask-session-ended-flash)
    (:unserved-value "the card no longer offers that choice")
    (:no-standing-offer "the card offers no always allow")
    (:no-session "the workspace has no session")
    (_ "answer refused")))

(defun zettel-workspace--input-answer-choice (ws choice)
  "Send CHOICE, a numbered answer to WS's standing card, on the card's verb.
CHOICE is a plist `zettel-workspace--input-ask-choices' or
`zettel-workspace--input-confirm-choice' built.  The card's new state arrives on
the feed; the success says nothing more."
  (let ((row (plist-get choice :row)))
    (pcase-let ((`(,op ,rpc ,request)
                 (pcase (plist-get choice :verb)
                   (:pick
                    (list "answer-question" #'zettel-workspace-rpc-update-question-draft
                          (lambda (ref)
                            (list :workspace ref :question row
                                  :edit (list :arm :pick
                                              :value (list :question-text (plist-get choice :question-text)
                                                           :label (plist-get choice :label)))))))
                   (:confirm
                    (list "answer-question" #'zettel-workspace-rpc-update-question-draft
                          (lambda (ref)
                            (list :workspace ref :question row
                                  :edit (list :arm :confirm
                                              :value (list :question-text (plist-get choice :question-text)))))))
                   (:permission
                    (list "answer-permission" #'zettel-workspace-rpc-answer-permission
                          (lambda (ref)
                            (list :workspace ref :permission row :answer (plist-get choice :answer)))))
                   (verb (error "zettel: a numbered answer of verb %S has no rpc" verb)))))
      (zettel-workspace--input-call
       ws :op op :prefix zettel-workspace--input-numbered-answer-prefix
       :detail-name "choice" :detail choice
       :rpc rpc :request request
       :on-success (lambda (_value)
                     (zettel-workspace--info ws "elisp.input.{op}-answered ws={ws} choice={choice}" :op op :ws ws :choice (prin1-to-string choice)))
       :on-refused #'zettel-workspace--input-answer-refusal-text))))

(defun zettel-workspace-input-digit ()
  "Answer the standing card with the typed digit's choice, or type the digit.
A digit typed into an empty composer that names one of the standing
card's numbered choices sends that choice at once; any other digit is
inserted as `self-insert-command' would."
  (interactive)
  (let* ((ws (zettel-workspace--ws-current-name))
         (choice (zettel-workspace--input-numbered-choice ws last-command-event)))
    (if choice
        (zettel-workspace--input-answer-choice ws choice)
      (setq this-command #'self-insert-command)
      (call-interactively #'self-insert-command))))

(defvar zettel-workspace--input-last-sent-turns (make-hash-table :test #'equal)
  "Map a workspace name to the TurnId of its composer's latest accepted send.
A plist as `zettel-workspace-wire-decode-turn-id' decodes it.  Only a send read
out of the composer is recorded, so `C-RET' releases the prompt the person
typed and never one a canned command or a queue re-drive composed.")

(defun zettel-workspace--input-remember-sent-turn (ws turn)
  "Record TURN as the latest turn WS's composer sent."
  (puthash ws turn zettel-workspace--input-last-sent-turns))

(defun zettel-workspace--input-release-refusal-text (value)
  "Return the echo-area text for the refusal VALUE of a held prompt's release."
  (pcase (plist-get (plist-get value :cause) :arm)
    (:no-such-hold "that prompt is no longer held")
    (:already-delivered "that prompt was already delivered")
    (:being-delivered "that prompt is being delivered right now")
    (:release-refused
     (zettel-workspace--input-release-refused-text
      (plist-get (plist-get (plist-get value :cause) :value) :cause)))
    (arm (format "refused (%s)" arm))))

(defun zettel-workspace--input-release-refused-text (cause)
  "Return the echo-area text for a release refused for CAUSE.
CAUSE is the decoded UpdateHeldPromptReleaseRefused cause, (:arm ARM ...).
Each cause says why and what happens next, never one sentence for all."
  (pcase (plist-get cause :arm)
    (:being-edited "that prompt is open in the editor; finish or cancel the edit, then send it")
    (:behind-edit "a prompt ahead of that one is being edited; it goes in order once the edit ends")
    (:cold-gate "the session is parked at its cold gate; answer the gate to decide when that prompt goes")
    (:session-refused "the session refused that prompt into the running turn; it goes when that turn ends")
    (arm
     (zettel-workspace--error '(:zettel-workspace-central "wording a refusal's cause, which names no workspace")
                        "elisp.input.release-refused-unknown-cause cause={cause}" :cause (prin1-to-string arm))
     (error "zettel: a release refused for an unknown cause %S" arm))))

;; `C-RET' IS "SEND NOW" (owner request, 2026-11-19): with words in the
;; composer they go past every held prompt, never classified
;; (`SUBMIT_PROMPT_DELIVERY_NOW'), exactly as an empty composer's `C-RET'
;; sends its latest held prompt now.

(defun zettel-workspace-send-held-now ()
  "Send now the composer's most recently sent held prompt.
The composer is never read, cleared or altered: text standing in it stays
where it is and is not sent.  The daemon answers `already delivered' or
`no such hold' when the prompt is no longer held, said in the echo area."
  (interactive)
  (let* ((ws (zettel-workspace--ws-current-name))
         (turn (gethash ws zettel-workspace--input-last-sent-turns)))
    (if (null turn)
        (progn
          (zettel-workspace--info ws "elisp.input.send-held-now ws={ws} outcome=nothing-sent" :ws ws)
          (message "zettel: no prompt sent from this composer to send now"))
      (zettel-workspace--info ws "elisp.input.send-held-now ws={ws} turn={turn}" :ws ws :turn (plist-get turn :value))
      (zettel-workspace-verbs--send
       #'zettel-workspace-rpc-update-held-prompt (zettel-workspace-verbs--conn ws)
       (list :workspace (zettel-workspace-host-ref ws) :turn turn
             :action '(:arm :release :value nil))
       :ws ws :op "release-held-prompt"
       :on-success
       (lambda (_)
         (zettel-workspace--info ws "elisp.input.send-held-now-acked ws={ws} turn={turn}"
                           :ws ws :turn (plist-get turn :value)))
       :on-error
       (lambda (value)
         (unless (memq (plist-get (plist-get value :cause) :arm) zettel-workspace--input-handover-arms)
           (zettel-workspace--info ws "elisp.input.send-held-now-refused ws={ws} turn={turn} cause={cause}"
                             :ws ws :turn (plist-get turn :value) :cause (prin1-to-string (plist-get value :cause)))
           (message "zettel: send now: %s" (zettel-workspace--input-release-refusal-text value))
           t))))))

(defun zettel-workspace-send-now (&optional ws)
  "Submit WS's composer contents now, past every held prompt.
The words are sent as `RET' sends them (`PROMPT_ORIGIN_USER_SENT'), asking
for the `:now' delivery: the daemon never classifies them, and whatever
would hold them, they go as a held prompt released by
`zettel-workspace-send-held-now' goes.  WS defaults to the current workspace."
  (interactive)
  (zettel-workspace--send :user-sent nil ws nil :now))

(defun zettel-workspace-send-update-response (&optional ws)
  "Update the response WS's composer entries answer, instead of sending a turn.
The composer's entries (`3.1.2 - my answer') name branches of a response, and
the prompt revises that response exactly as if those branches were
highlighted in the feed and the prompt sent with `RET': the daemon rewrites
the response's bubble in place and mints no turn.  A prompt whose entries
name no one response is refused, with the daemon's reason said, and the
words are restored.  WS defaults to the current workspace."
  (interactive)
  (zettel-workspace--send :user-sent nil ws nil :update-response))

(defun zettel-workspace-input-control-return ()
  "Confirm a standing multi-select, else send now.
`C-RET' finalizes the ticks a multi-select question was given by number,
from an empty composer.  Otherwise, with words in the composer, they are
sent now, past every held prompt and never classified
\=(`zettel-workspace-send-now'); from an empty composer, the latest held prompt
is sent now (`zettel-workspace-send-held-now')."
  (interactive)
  (let* ((ws (zettel-workspace--ws-current-name))
         (confirm (zettel-workspace--input-confirm-choice ws)))
    (cond
     (confirm (zettel-workspace--input-answer-choice ws confirm))
     ((zettel-workspace--input-composer-blank-p) (zettel-workspace-send-held-now))
     (t (zettel-workspace-send-now ws)))))

;;;; ---- Keybindings -----------------------------------------------------

(map! :map zettel-workspace-input-mode-map
      :ni "RET"       #'zettel-workspace-send
      :ni "S-RET"     #'newline
      :ni "C-RET"     #'zettel-workspace-input-control-return
      :ni "M-s-<return>" #'zettel-workspace-send-update-response
      ;; Deferred-prompt enqueue lives on `SPC j RET' in the leader map
      ;; (keybindings.el) so it is reachable from any context with one
      ;; canonical chord.  Prefix-send stays reachable on macOS via
      ;; `S-s-RET' caught by the `[remap +default/newline-above]' entry.
      [remap +default/newline-below] #'zettel-workspace-input-control-return
      [remap +default/newline-above] #'zettel-workspace-send-with-prefix
      :ni "C-c C-c"   #'zettel-workspace-discard-input
      :n  "<up>"      #'zettel-workspace--history-prev
      :n  "<down>"    #'zettel-workspace--history-next
      ;; The selection's escape is COMMAND MODE ONLY (`:n' = evil normal
      ;; state), scoped to THIS composer's mode map like the history walk
      ;; above -- never global, so `<escape>' is only intercepted here.  The
      ;; escape command itself no-ops back to the ordinary escape when no
      ;; selection is active (see `zettel-workspace-input-selection-escape').  The
      ;; turn-boundary steps (`M-s-j'/`M-s-k') are bound below, in both states.
      :n  "<escape>"  #'zettel-workspace-input-selection-escape
      :i  "<escape>"  #'zettel-workspace-input-insert-escape
      ;; Prompt-history search sits on `C-M-r', not the `C-r' its shell
      ;; reflex would suggest: `C-r' is vacated for the output feed's
      ;; incremental search, whose isearch reflex wants it.
      :ni "C-M-r"     #'zettel-workspace-history-search)

;; `C-c C-k' interrupts the running turn -- the chord that used to do it
;; before the overhaul, restored against today's `Interrupt' verb.  It is
;; bound with `define-key' rather than through the `map!' form above so the
;; binding is OBSERVABLE under `emacs -Q' (where `map!' is a no-op stub) and
;; the keybinding suite can assert it, mirroring the numerals map.  A
;; `C-c'-prefixed chord is not shadowed by any evil state map, so a binding
;; on the mode map is live in both normal and insert state exactly as the
;; old `:ni' entry was.
(define-key zettel-workspace-input-mode-map (kbd "C-c C-k") #'zettel-workspace-interrupt-turn)

;; SEND AND NEWLINE IN EMACS STATE.  The `:ni' entries in the `map!' form above
;; live in evil's normal and insert auxiliary maps only, so in evil's emacs
;; state (and in a session without evil) `RET' fell through to the global
;; `newline', and the only chord that sent was `C-RET', which sends now
;; (`zettel-workspace-input-control-return').  The plain mode map is what emacs state reads;
;; in normal and insert state the evil auxiliary maps still outrank it, so
;; these change nothing there.
(define-key zettel-workspace-input-mode-map (kbd "RET") #'zettel-workspace-send)
(define-key zettel-workspace-input-mode-map (kbd "S-RET") #'newline)
(define-key zettel-workspace-input-mode-map (kbd "C-<return>") #'zettel-workspace-input-control-return)
(define-key zettel-workspace-input-mode-map (kbd "M-s-<return>") #'zettel-workspace-send-update-response)

;; ONLY `TAB' TAKES A COMPLETION.  Company's active map binds `RET' to
;; `company-complete-selection' and Doom binds `C-SPC' there to
;; `company-complete-common', and company's keymap outranks every evil and
;; mode map while its popup is up, so `RET' completed the selected candidate
;; instead of sending and `C-SPC' completed instead of opening the next
;; response tree entry.  The composer gives itself a buffer-local
;; `company-active-map' whose parent is the global one (so every other
;; company key, and any later rebinding of one, still applies): there `RET'
;; and `C-SPC' close the popup and do what they do in the composer, and
;; `TAB' inserts the selected candidate.  The map is installed from the
;; composer's own `company-mode-hook', since company loads lazily and is
;; switched on in a buffer only after its major mode is set up.
(defvar company-active-map)
(declare-function company-abort "company" ())
(declare-function company-complete-selection "company" ())
(declare-function zettel-workspace--completing-read-under-ivy "core" (alist entry prompt table))

(defun zettel-workspace--input-company-run-composer-key (key)
  "Close company's popup, then run the composer's own binding of KEY.
THE ONE SHAPE of every composer key that company's popup would otherwise
take.  The binding is looked up under KEY itself, never under the keys
that invoked the command: in a graphical frame the Return key is the
`<return>' event, which company's map binds directly, and only key reading
translates it to `RET' -- so the composer, which binds `RET', has nothing
under `<return>'."
  (company-abort)
  (let ((cmd (key-binding key)))
    (cl-assert (commandp cmd) nil
               "composer %s resolves to no command after company-abort: %S"
               (key-description key) cmd)
    (setq this-command cmd)
    (call-interactively cmd)))

(defun zettel-workspace-input-company-return ()
  "Close company's popup, then run the composer's own `RET' binding."
  (interactive)
  (zettel-workspace--input-company-run-composer-key (kbd "RET")))

(defun zettel-workspace-input-company-control-space ()
  "Close company's popup, then run the composer's own `C-SPC' binding.
On a response tree entry line that opens or advances the entry
\(`zettel-workspace-prompt-entries-advance-or-open-sibling')."
  (interactive)
  (zettel-workspace--input-company-run-composer-key (kbd "C-SPC")))

(defun zettel-workspace--input-company-map (parent)
  "Return the composer's company active map, inheriting from PARENT."
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map parent)
    (dolist (key (list (kbd "RET") [return]))
      (define-key map key #'zettel-workspace-input-company-return))
    (define-key map (kbd "C-SPC") #'zettel-workspace-input-company-control-space)
    (dolist (key (list (kbd "TAB") [tab]))
      (define-key map key #'company-complete-selection))
    map))

(defun zettel-workspace--input-use-company-map ()
  "Give this composer its own `company-active-map'."
  (unless (local-variable-p 'company-active-map)
    (setq-local company-active-map
                (zettel-workspace--input-company-map (default-value 'company-active-map)))))

;; NUMBERED ANSWERS.  The digits 1-9 are bound on the plain mode map, which
;; insert and emacs state read; in normal state evil's motion map binds them
;; to `digit-argument' and outranks it, so a count prefix is untouched.  `0'
;; names no choice and stays an ordinary key.
(dolist (digit (number-sequence ?1 ?9))
  (define-key zettel-workspace-input-mode-map (string digit) #'zettel-workspace-input-digit))

;; FEED TEXT ZOOM.  Bound with `define-key' rather than through the `map!' form
;; above for the same reasons `C-c C-k' is: the binding is OBSERVABLE under
;; `emacs -Q' (where `map!' is a no-op stub) so the keybinding suite can assert
;; it, and it lives in EVERY evil state (`zettel-workspace-bind-feed-zoom-keys') so
;; the zoom works while typing.  These SHADOW Doom's `C-+'/`C--' bindings inside
;; the composer and the webview (frontend.el binds the same chords there),
;; which is the intended override -- the Zettel commands send the daemon
;; RPC and never change Emacs's own font.
(zettel-workspace-bind-feed-zoom-keys zettel-workspace-input-mode-map)
(with-eval-after-load 'evil
  (zettel-workspace-bind-feed-zoom-keys zettel-workspace-input-mode-map))

;; TURN-BOUNDARY SELECTION (`M-s-j' down / `M-s-k' up): step through the
;; prompts a rollback can reach and the final responses, together, in feed
;; order.  Bound with `define-key' for the same reasons as the zoom: the
;; binding is OBSERVABLE under `emacs -Q', and it lives in BOTH evil states,
;; since no evil state map binds the chord to shadow the mode map.
(define-key zettel-workspace-input-mode-map (kbd "M-s-j") #'zettel-workspace-turn-boundary-select-next)
(define-key zettel-workspace-input-mode-map (kbd "M-s-k") #'zettel-workspace-turn-boundary-select-prev)

;; ROLLBACK (`C-c C-RET' keeps files, `C-c M-RET' restores them).  Bound with
;; `define-key' like `C-c C-k': a `C-c'-prefixed chord is not shadowed by any
;; evil state map, so it is live in both states, and the binding is
;; observable under `emacs -Q'.  `RET' and `C-c C-k' keep their meanings.
(define-key zettel-workspace-input-mode-map (kbd "C-c C-<return>") #'zettel-workspace-rollback-keep-files)

;; A load (and a reload) finds the composers already made, each drawn by the
;; code it was made under, so each is drawn as this load's code draws it.
(zettel-workspace--input-draw-border-all)

;; A COMPOSER SEND IS NEVER REPEATABLE.  Evil records a whole insert session,
;; the `RET' that sends included, as one change, so `.' would clear the
;; composer, retype the prompt and send it again (the 2026-12-03 incident
;; that sent one prompt eleven times).  Every command in this list aborts the
;; repeat recording, so no repeat holds a send.  A new command that reaches
;; `zettel-workspace--send' joins the list, and a test fails until it does.
(defconst zettel-workspace--input-send-commands
  '(zettel-workspace--send
    zettel-workspace-send
    zettel-workspace-send-and-hide
    zettel-workspace-send-with-metaprompt
    zettel-workspace-send-with-postfix
    zettel-workspace-send-with-prefix
    zettel-workspace-send-now
    zettel-workspace-send-update-response
    zettel-workspace-input-control-return
    zettel-workspace-input-selection-return
    zettel-workspace-input-company-return)
  "The interactive commands that submit a composer prompt.")

(defun zettel-workspace--input-declare-send-commands-abort-repeat ()
  "Make every command of `zettel-workspace--input-send-commands' abort evil repeat."
  (mapc #'evil-declare-abort-repeat zettel-workspace--input-send-commands))

(with-eval-after-load 'evil
  (zettel-workspace--input-declare-send-commands-abort-repeat))

(provide 'input)

;;; input.el ends here
