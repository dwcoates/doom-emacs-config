(map! :map general-override-mode-map
      "C-S-h" #'evil-window-left
      "C-S-l" #'evil-window-right)

;; `:config default' with `evil +everywhere' binds `C-k' to `previous-line' in
;; every plain minibuffer map (both the base map and its insert-state aux map),
;; so `C-k' at a one-line prompt only reports "Beginning of buffer".  Give it
;; back its Emacs meaning, `kill-line': kill to the end of the line.  The completion UIs (`ivy-minibuffer-map' and friends)
;; are left alone, since there `C-k' moves through the candidate list.  This
;; module loads after `:config default', so these bindings win.
(defvar +dwc/minibuffer-kill-line-maps
  '(minibuffer-local-map
    minibuffer-local-ns-map
    minibuffer-local-completion-map
    minibuffer-local-must-match-map
    minibuffer-local-isearch-map
    read-expression-map)
  "Plain minibuffer keymaps where `C-k' kills to the end of the line.")

(defun +dwc/bind-minibuffer-kill-line ()
  "Bind `C-k' to `kill-line' in `+dwc/minibuffer-kill-line-maps'.
Binds the base keymaps, and their evil insert-state aux maps once evil
is loaded."
  (dolist (map-symbol +dwc/minibuffer-kill-line-maps)
    (unless (keymapp (symbol-value map-symbol))
      (error "Minibuffer keymap %s is not a keymap" map-symbol))
    (define-key (symbol-value map-symbol) (kbd "C-k") #'kill-line))
  (with-eval-after-load 'evil
    (dolist (map-symbol +dwc/minibuffer-kill-line-maps)
      (evil-define-key* 'insert (symbol-value map-symbol)
        (kbd "C-k") #'kill-line))))

(+dwc/bind-minibuffer-kill-line)

;; Emacs binds `mouse-1' in `minibuffer-inactive-mode-map' to
;; `view-echo-area-messages', so clicking the idle minibuffer expands it to show
;; the *Messages* buffer.  A click there should do nothing.
(define-key minibuffer-inactive-mode-map [mouse-1] #'ignore)

;; Doom routes `ds', `cs' and friends through `evil-embrace', which hands a
;; delimiter to evil-surround only when it is in
;; `evil-embrace-evil-surround-keys' and otherwise looks it up in embrace's
;; own pair list.  The backtick is in neither, so `ds`' fails with "No such
;; a pair found".  Handing it to evil-surround lets evil's own backtick text
;; objects (`a`' and `i`') find the pair, as they do for quotes.
(defun +dwc/evil-surround-handle-backtick ()
  "Add the backtick to the default `evil-embrace-evil-surround-keys' once.
Changes the default value, since the current buffer may hold a local
copy of the list, and mode hooks copy the default into new buffers."
  (unless (memq ?` (default-value 'evil-embrace-evil-surround-keys))
    (setq-default evil-embrace-evil-surround-keys
                  (cons ?` (default-value 'evil-embrace-evil-surround-keys)))))

(with-eval-after-load 'evil-embrace
  (+dwc/evil-surround-handle-backtick))

(defconst +dwc/vterm-popup-rule
  '("\\.*doom:vterm\\.*"
    :actions (zettel-workspace-sibling-popup-display-fn)
    :size 0.2 :side bottom :select t :quit nil :ttl nil)
  "Arguments for `set-popup-rule!' placing the vterm popup at the bottom.
`:actions' is the zettel sibling-popup display function, which opens
the popup under the composer, never under the sidebar, when the agent
panels are open.")

(defun +dwc/vterm-toggle (arg)
  "Toggle the project vterm popup, ready to type when it opens.
Passes ARG to `+vterm/toggle'.  A sole vterm window is un-fullscreened
first.  When the toggle shows the popup, point moves to the terminal's
cursor and evil enters insert state, since a re-shown popup otherwise
keeps whatever state (usually normal) it was left in.  Returns the
vterm buffer, as `+vterm/toggle' does."
  (interactive "P")
  (when (and (string-search "vterm" (buffer-name))
             (= (length (window-list)) 1))
    (+dwc/toggle-window-fullscreen))
  (let ((buffer (+vterm/toggle arg)))
    (when (eq (window-buffer (selected-window)) buffer)
      (with-current-buffer buffer
        (vterm-reset-cursor-point)
        (evil-insert-state)))
    buffer))

(map! :leader :desc "Toggle vterm popup" "o t" #'+dwc/vterm-toggle)
