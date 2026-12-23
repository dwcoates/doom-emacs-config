;;; settings.el --- the Settings page: every key binding, editable -*- lexical-binding: t; -*-

;;; Commentary:

;; THE SETTINGS PAGE LISTS EVERY KEY BINDING ZETTEL SETS, AND CHANGES THEM.
;; Its sections are the help's topics (`zettel-workspace-input-help-topics'), so the
;; help and the page read one registry and cannot disagree.  A section folds
;; open and shut; in it, each command's row shows its keys as buttons:
;; clicking a key changes or removes it, `+' adds a key, and a changed row
;; can be reset.  A key is entered as any sequence of keys, ended by ESC.
;; The variables that shape a binding (the send prefix and postfix) are
;; shown with their values, and can be edited there too.
;;
;; EDITS ARE A LAYER OVER THE DEFAULTS, NEVER EDITS TO THEM.  Each edit is
;; one override, saved in `zettel-workspace-settings-file':
;;
;;   (:keymap VARIABLE :key KEY :command COMMAND :was DEFAULT)
;;
;; KEY in VARIABLE's keymap runs COMMAND (nil: unbound) where by default it
;; ran DEFAULT (nil: nothing).  Every load of this file applies the whole
;; layer after every other module has bound its keys, so a reload or a
;; deploy rebuilds the defaults and then lays the edits back over them by
;; construction.  An override for a keymap not loaded yet (magit's) waits
;; on `after-load-functions' until it is.  Resetting an override binds KEY
;; back to DEFAULT and drops it.
;;
;; WHERE AN ADDED KEY IS BOUND follows its section: a section with its own
;; keymaps binds into the first, in every mode, command mode or insert mode
;; as asked; a section without binds a key starting with the leader into
;; Doom's leader map, and any other key globally.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)
(require 'home)

(require 'cl-lib)
(require 'seq)

(declare-function zettel-workspace--write-file-atomically "core" (file text &optional binary))
(declare-function zettel-workspace-defface "core" (face spec doc &rest args))
(declare-function zettel-workspace-refill-keymap "core" (map fill))
(declare-function evil-define-key* "evil-core" (state keymap key def &rest bindings))
(declare-function zettel-workspace-popup-show "popup" (buffer))
(declare-function zettel-workspace-popup-quit "popup" ())
(declare-function zettel-workspace--set-buffer-background "core" (color))
(declare-function zettel-workspace--input-help-binding-context "input-help" (topic))
(declare-function zettel-workspace--input-help-key-sources "input-help" (command context))
(declare-function zettel-workspace--input-help-insert-row "input-help" (cell description lines column))
(declare-function zettel-workspace--input-help-key-column "input-help" (cells))
(declare-function zettel-workspace--input-help-groups "input-help" ())
(declare-function zettel-workspace--input-help-group-sources "input-help" (sources))
(declare-function zettel-workspace--input-help-group-label "input-help" (sources))
(declare-function zettel-workspace--input-help-variable-value "input-help" (variable))
(declare-function zettel-workspace--input-help-topic "input-help" (key value))
(defvar zettel-workspace-input-help-topics)
(defvar doom-leader-key)

(defconst zettel-workspace-settings--log-scope
  '(:zettel-workspace-central "the settings are one per Emacs, not per workspace")
  "The log scope every settings record is filed under.")

(defcustom zettel-directory (file-name-as-directory (zettel-home "library"))
  "The directory LEARN keeps its user data in."
  :type 'directory
  :group 'zettel-workspace)

(defun zettel-workspace-settings-file ()
  "Return the file the Settings page saves its edits in."
  (expand-file-name "settings.eld" zettel-directory))

;;;; ---- The saved settings ---------------------------------------------

(defvar zettel-workspace-settings-overrides nil
  "The key binding overrides in force, oldest first.
Each is (:keymap VARIABLE :key KEY :command COMMAND :was DEFAULT).")

(defvar zettel-workspace-settings-variables nil
  "The variable values the Settings page set, as (VARIABLE . VALUE).")

(defun zettel-workspace-settings--valid-override-p (override)
  "Return non-nil when OVERRIDE has the saved shape."
  (and (symbolp (plist-get override :keymap))
       (plist-get override :keymap)
       (stringp (plist-get override :key))
       (symbolp (plist-get override :command))
       (symbolp (plist-get override :was))))

(defun zettel-workspace-settings--read ()
  "Return the saved settings as (:keybindings OVERRIDES :variables ALIST).
A missing file is no settings yet.  A file that does not read as that
shape is fatal: a broken settings file is surfaced, never ignored."
  (let ((file (zettel-workspace-settings-file)))
    (if (not (file-exists-p file))
        (list :keybindings nil :variables nil)
      (let ((data (condition-case err
                      (with-temp-buffer
                        (insert-file-contents file)
                        (read (current-buffer)))
                    (error
                     (zettel-workspace--fatal zettel-workspace-settings--log-scope
                                        "elisp.settings.read: unreadable file={file} cause={cause}"
                                        :file file :cause (prin1-to-string err))))))
        (unless (and (listp data)
                     (listp (plist-get data :keybindings))
                     (cl-every #'zettel-workspace-settings--valid-override-p (plist-get data :keybindings))
                     (listp (plist-get data :variables))
                     (cl-every (lambda (pair) (and (consp pair) (symbolp (car pair))))
                               (plist-get data :variables)))
          (zettel-workspace--fatal zettel-workspace-settings--log-scope
                             "elisp.settings.read: malformed file={file} data={data}" :file file :data (prin1-to-string data)))
        data))))

(defun zettel-workspace-settings--save ()
  "Write the overrides and variables in force to `zettel-workspace-settings-file'."
  (let ((file (zettel-workspace-settings-file)))
    (make-directory (file-name-directory file) t)
    (zettel-workspace--write-file-atomically
     file
     (concat ";; LEARN settings, written by the Settings page.  -*- lisp-data -*-\n"
             (pp-to-string (list :keybindings zettel-workspace-settings-overrides
                                 :variables zettel-workspace-settings-variables))))
    (zettel-workspace--log zettel-workspace-settings--log-scope
                     "elisp.settings.save: file={file} overrides={overrides} variables={variables}"
                     :file file :overrides (length zettel-workspace-settings-overrides)
                     :variables (length zettel-workspace-settings-variables))))

;;;; ---- Applying the layer ---------------------------------------------

(defvar zettel-workspace-settings--pending nil
  "Overrides whose keymap is not loaded yet, waiting on a later load.")

(defun zettel-workspace-settings--bind (variable key command)
  "Bind KEY, a `key-description', to COMMAND in VARIABLE's keymap."
  (define-key (symbol-value variable) (kbd key) command))

(defun zettel-workspace-settings--apply (override)
  "Apply OVERRIDE now, or return nil when its keymap is not loaded yet."
  (let ((variable (plist-get override :keymap)))
    (when (and (boundp variable) (keymapp (symbol-value variable)))
      (zettel-workspace-settings--bind variable (plist-get override :key) (plist-get override :command))
      t)))

(defun zettel-workspace-settings--apply-pending (&rest _)
  "Apply every waiting override whose keymap has loaded since."
  (setq zettel-workspace-settings--pending
        (seq-remove #'zettel-workspace-settings--apply zettel-workspace-settings--pending))
  (unless zettel-workspace-settings--pending
    (remove-hook 'after-load-functions #'zettel-workspace-settings--apply-pending)))

(defun zettel-workspace-settings-apply ()
  "Read the saved settings and lay them over the defaults.
Returns the number of overrides applied now; the rest wait for their
keymap's load (`zettel-workspace-settings--apply-pending')."
  (let ((data (zettel-workspace-settings--read)))
    (setq zettel-workspace-settings-overrides (plist-get data :keybindings)
          zettel-workspace-settings-variables (plist-get data :variables))
    (pcase-dolist (`(,variable . ,value) zettel-workspace-settings-variables)
      (set-default variable value))
    (setq zettel-workspace-settings--pending
          (seq-remove #'zettel-workspace-settings--apply zettel-workspace-settings-overrides))
    (when zettel-workspace-settings--pending
      (add-hook 'after-load-functions #'zettel-workspace-settings--apply-pending))
    (zettel-workspace--log zettel-workspace-settings--log-scope
                     "elisp.settings.apply: overrides={overrides} pending={pending} variables={variables}"
                     :overrides (length zettel-workspace-settings-overrides) :pending (length zettel-workspace-settings--pending)
                     :variables (length zettel-workspace-settings-variables))
    (- (length zettel-workspace-settings-overrides) (length zettel-workspace-settings--pending))))

;;;; ---- Changing the layer ---------------------------------------------

(defun zettel-workspace-settings--find (variable key)
  "Return the override of KEY in VARIABLE's keymap, or nil."
  (seq-find (lambda (override)
              (and (eq (plist-get override :keymap) variable)
                   (equal (plist-get override :key) key)))
            zettel-workspace-settings-overrides))

(defun zettel-workspace-settings--set-key (variable key command)
  "Make KEY in VARIABLE's keymap run COMMAND (nil unbinds it), and save.
An earlier override of the same key keeps its DEFAULT, so a reset always
goes back to the module's own binding; a key set back to its default
drops its override."
  (let* ((earlier (zettel-workspace-settings--find variable key))
         (was (if earlier
                  (plist-get earlier :was)
                (let ((binding (lookup-key (symbol-value variable) (kbd key))))
                  (and (symbolp binding) binding)))))
    (setq zettel-workspace-settings-overrides (delq earlier zettel-workspace-settings-overrides))
    (unless (eq command was)
      (setq zettel-workspace-settings-overrides
            (append zettel-workspace-settings-overrides
                    (list (list :keymap variable :key key :command command :was was)))))
    (zettel-workspace-settings--bind variable key command)
    (zettel-workspace--log zettel-workspace-settings--log-scope
                     "elisp.settings.set-key: keymap={keymap} key={key} command={command} was={was}"
                     :keymap variable :key (prin1-to-string key) :command command :was was)
    (zettel-workspace-settings--save)))

(defun zettel-workspace-settings--reset (overrides)
  "Bind each of OVERRIDES's keys back to its default, drop them, and save."
  (dolist (override overrides)
    (zettel-workspace-settings--bind (plist-get override :keymap) (plist-get override :key)
                               (plist-get override :was))
    (setq zettel-workspace-settings-overrides (delq override zettel-workspace-settings-overrides)))
  (zettel-workspace--log zettel-workspace-settings--log-scope "elisp.settings.reset: overrides={overrides}"
                   :overrides (length overrides))
  (zettel-workspace-settings--save))

(defun zettel-workspace-settings--overrides-of (commands)
  "Return the overrides that bind, or unbound, any of COMMANDS."
  (seq-filter (lambda (override)
                (or (memq (plist-get override :command) commands)
                    (memq (plist-get override :was) commands)))
              zettel-workspace-settings-overrides))

(defun zettel-workspace-settings--set-variable (variable value)
  "Set VARIABLE to VALUE, and save it with the settings."
  (set-default variable value)
  (setf (alist-get variable zettel-workspace-settings-variables) value)
  (zettel-workspace--log zettel-workspace-settings--log-scope "elisp.settings.set-variable: variable={variable} value={value}"
                   :variable variable :value (prin1-to-string value))
  (zettel-workspace-settings--save))

;;;; ---- Entering a key -------------------------------------------------

(defun zettel-workspace-settings-read-keys (prompt)
  "Read keys until ESC and return them as a vector, PROMPT naming the edit.
ESC with no key entered is no key, and a `user-error'."
  (let (keys)
    (catch 'done
      (while t
        (let ((event (read-key (format "%s: %s  (ESC to finish)" prompt
                                       (key-description (vconcat (reverse keys)))))))
          (if (memq event '(27 escape))
              (throw 'done nil)
            (push event keys)))))
    (unless keys
      (user-error "No key entered"))
    (vconcat (nreverse keys))))

(defconst zettel-workspace-settings--modes
  '(("every mode" . nil) ("command mode" . "normal") ("insert mode" . "insert"))
  "The modes a key added to a section's own keymap can be bound in.")

(defun zettel-workspace-settings--target (topic keys)
  "Return (VARIABLE . KEY) where adding KEYS for TOPIC binds them.
KEY is a `key-description' in VARIABLE's keymap: TOPIC's first keymap in
the mode asked for; with no keymaps of its own, Doom's leader map for a
sequence starting with the leader, the global map for any other."
  (let ((keymaps (plist-get topic :keymaps))
        (leader (vconcat (kbd doom-leader-key))))
    (cond
     (keymaps
      (let ((state (cdr (assoc (completing-read "Bind it in: " zettel-workspace-settings--modes nil t)
                               zettel-workspace-settings--modes))))
        (cons (car keymaps)
              (key-description (if state
                                   (vconcat (vector (intern (concat state "-state"))) keys)
                                 keys)))))
     ((and (> (length keys) (length leader))
           (equal (seq-subseq keys 0 (length leader)) leader))
      (cons 'doom-leader-map (key-description (seq-subseq keys (length leader)))))
     (t (cons 'global-map (key-description keys))))))

(defun zettel-workspace-settings--check-free (variable key command)
  "Make sure KEY in VARIABLE's keymap can be given to COMMAND.
A key that runs another command is taken over only when the user says
so; one that is a prefix of other keys, or extends a key that is not a
prefix, cannot be bound at all.  Each refusal is a `user-error'."
  (let* ((map (symbol-value variable))
         (vector (kbd key))
         (binding (lookup-key map vector)))
    ;; A number is how many leading keys bind something that is not a
    ;; keymap: nothing (the prefix is simply free), or a command.
    (when (numberp binding)
      (let ((prefix (lookup-key map (seq-take vector binding))))
        (when prefix
          (user-error "%s starts with a key that is not a prefix" key))
        (setq binding nil)))
    (cond
          ((keymapp binding)
           (user-error "%s is a prefix of other keys" key))
          ((and binding (not (eq binding command))
                (not (y-or-n-p (format "%s runs %s.  Give it to %s? " key binding command))))
           (user-error "%s keeps running %s" key binding)))))

;;;; ---- The page -------------------------------------------------------

(defvar-local zettel-workspace-settings--open nil
  "The ids of the sections this page shows open.")

(defun zettel-workspace-settings--keycap (command group topic)
  "Return GROUP's key as a keycap button that changes or removes it for COMMAND.
GROUP is (DESCRIPTION . SOURCES): one key, bound in every one of SOURCES
\(`zettel-workspace--input-help-group-sources'), so the button acts on all."
  (concat (make-text-button (concat " " (car group) " ") nil
                            'face 'zettel-workspace-settings-keycap
                            'mouse-face 'zettel-workspace-settings-hover
                            'help-echo "mouse-1, RET: change or remove this key"
                            'action (lambda (_) (zettel-workspace-settings-edit-key topic command group)))
          (let ((label (zettel-workspace--input-help-group-label (cdr group))))
            (and label (propertize (concat " " label) 'face 'zettel-workspace-settings-muted)))))

(defun zettel-workspace-settings--button (label echo action &optional face)
  "Return a button labeled LABEL, explained by ECHO, that runs ACTION.
FACE is its face, the raised settings button by default."
  (make-text-button label nil 'face (or face 'zettel-workspace-settings-button)
                    'mouse-face 'zettel-workspace-settings-hover 'help-echo echo
                    'action (lambda (_) (funcall action))))

(defun zettel-workspace-settings--cell (topic command context)
  "Return COMMAND's row cell: the add button, then its keys as keycaps.
The add button comes first, so every row's sits in one column."
  (concat (zettel-workspace-settings--button "+" (format "Add a key for %s" command)
                                       (lambda () (zettel-workspace-settings-add-key topic command))
                                       'zettel-workspace-settings-add)
          "  "
          (mapconcat (lambda (group) (zettel-workspace-settings--keycap command group topic))
                     (zettel-workspace--input-help-group-sources
                      (zettel-workspace--input-help-key-sources command context))
                     " ")))

(defun zettel-workspace-settings--variable-line (variable)
  "Return VARIABLE's line: its name and value, then a button to edit it."
  (concat (propertize (concat "↳ " (symbol-name variable)) 'face 'zettel-workspace-settings-muted)
          "  " (zettel-workspace--input-help-variable-value variable)
          "  " (zettel-workspace-settings--button "edit" (concat "Edit " (symbol-name variable))
                                            (lambda () (zettel-workspace-settings-edit-variable variable))
                                            'zettel-workspace-settings-link)))

(defun zettel-workspace-settings--changed-note (changed)
  "Return the note a row with the CHANGED overrides carries, a reset button in it."
  (concat "  " (propertize "● changed" 'face 'zettel-workspace-settings-changed) "  "
          (zettel-workspace-settings--button "reset" "Put this command's keys back"
                                       (lambda () (zettel-workspace-settings--reset changed)
                                         (zettel-workspace-settings--redraw))
                                       'zettel-workspace-settings-link)))

(defun zettel-workspace-settings--rows (topic context)
  "Return TOPIC's rows as (CELL DESCRIPTION LINES), one per command.
A binding naming several commands is a row per command, described by the
command's own first docstring line."
  (mapcan (lambda (binding)
            (pcase-let ((`(,command ,description . ,props) binding))
              (mapcar (lambda (one)
                        (let ((changed (zettel-workspace-settings--overrides-of (list one))))
                          (list (zettel-workspace-settings--cell topic one context)
                                (concat (propertize (if (listp command)
                                                        (car (split-string (documentation one) "\n"))
                                                      description)
                                                    'face 'zettel-workspace-settings-text)
                                        (and changed (zettel-workspace-settings--changed-note changed)))
                                (mapcar #'zettel-workspace-settings--variable-line
                                        (plist-get props :variables)))))
                      (if (listp command) command (list command)))))
          (plist-get topic :bindings)))

(defun zettel-workspace-settings--commands (topic)
  "Return every command TOPIC's rows name."
  (mapcan (lambda (binding)
            (let ((command (car binding)))
              (if (listp command) (copy-sequence command) (list command))))
          (plist-get topic :bindings)))

(defun zettel-workspace-settings--heading (topic open)
  "Return TOPIC's section heading band, a button folding it, OPEN or shut.
The command count sits at the band's right edge."
  (let* ((commands (zettel-workspace-settings--commands topic))
         (changed (length (zettel-workspace-settings--overrides-of commands)))
         (face (if open 'zettel-workspace-settings-section-open 'zettel-workspace-settings-section))
         (count (format "%d %s%s  " (length commands)
                        (if (= 1 (length commands)) "command" "commands")
                        (if (> changed 0) (format " · %d changed" changed) ""))))
    (concat (make-text-button (concat "  " (if open "▾" "▸") "  " (plist-get topic :title)) nil
                              'face face
                              'mouse-face 'zettel-workspace-settings-hover
                              'zettel-workspace-settings-topic (plist-get topic :id)
                              'help-echo "mouse-1, RET, TAB: open or shut"
                              'action (lambda (_) (zettel-workspace-settings-toggle (plist-get topic :id))))
            (propertize " " 'face face 'display `(space :align-to (- right ,(1+ (string-width count)))))
            (propertize count 'face (list (if (> changed 0) 'zettel-workspace-settings-changed
                                            'zettel-workspace-settings-muted)
                                          face))
            (propertize "\n" 'face face))))

(defun zettel-workspace-settings--insert (contexts)
  "Insert the page, each open section's keys read from CONTEXTS.
CONTEXTS maps a topic id to its binding context."
  (insert "\n  " (propertize "Settings" 'face 'zettel-workspace-settings-title) "\n"
          "  " (propertize (format "Every key LEARN binds, by feature · saved in %s"
                                   (abbreviate-file-name (zettel-workspace-settings-file)))
                           'face 'zettel-workspace-settings-muted)
          "\n\n  "
          (zettel-workspace-settings--button "  Reset all  " "Put every key and value back"
                                       (lambda ()
                                         (zettel-workspace-settings--reset (copy-sequence zettel-workspace-settings-overrides))
                                         (zettel-workspace-settings--redraw)))
          "   "
          (propertize "+ adds a key  ·  click a key to change or remove it  ·  TAB folds  ·  q closes"
                      'face 'zettel-workspace-settings-muted)
          "\n")
  (pcase-dolist (`(,group . ,topics) (zettel-workspace--input-help-groups))
    (insert "\n  " (propertize (upcase group) 'face 'zettel-workspace-settings-group) "\n"
            (propertize " " 'face 'zettel-workspace-settings-rule 'display '(space :align-to right))
            "\n")
    (dolist (topic topics)
      (let ((open (memq (plist-get topic :id) zettel-workspace-settings--open)))
        (insert (zettel-workspace-settings--heading topic open))
        (when open
          (let* ((rows (zettel-workspace-settings--rows topic (alist-get (plist-get topic :id) contexts)))
                 (column (+ 2 (zettel-workspace--input-help-key-column (mapcar #'car rows)))))
            (insert "\n")
            (pcase-dolist (`(,cell ,description ,lines) rows)
              (insert "  ")
              (zettel-workspace--input-help-insert-row cell description lines column))
            (insert "\n")))))))

(defun zettel-workspace-settings--contexts (open)
  "Return each of the OPEN topic ids with its binding context."
  (mapcar (lambda (id)
            (cons id (zettel-workspace--input-help-binding-context (zettel-workspace--input-help-topic :id id))))
          open))

(defun zettel-workspace-settings--buffer ()
  "Return the Settings page's buffer, creating it in its mode."
  (or (get-buffer "*learn settings*")
      (with-current-buffer (get-buffer-create "*learn settings*")
        (zettel-workspace-settings-mode)
        (current-buffer))))

(defun zettel-workspace-settings--redraw ()
  "Draw the Settings page again, keeping point on the same line."
  (with-current-buffer (zettel-workspace-settings--buffer)
    (let ((line (line-number-at-pos))
          (contexts (zettel-workspace-settings--contexts zettel-workspace-settings--open))
          (inhibit-read-only t))
      (erase-buffer)
      (zettel-workspace-settings--insert contexts)
      (goto-char (point-min))
      (forward-line (1- line)))))

;;;; ---- Commands -------------------------------------------------------

(defun zettel-workspace-settings ()
  "Show the Settings page: every key binding, editable."
  (interactive)
  (zettel-workspace-settings--redraw)
  (zettel-workspace--log zettel-workspace-settings--log-scope "elisp.settings.show: open={open}"
                   :open (prin1-to-string (buffer-local-value 'zettel-workspace-settings--open (zettel-workspace-settings--buffer))))
  (zettel-workspace-popup-show (zettel-workspace-settings--buffer)))

(defun zettel-workspace-settings-toggle (id)
  "Open section ID of the Settings page, or shut it if open."
  (with-current-buffer (zettel-workspace-settings--buffer)
    (setq zettel-workspace-settings--open
          (if (memq id zettel-workspace-settings--open)
              (delq id zettel-workspace-settings--open)
            (cons id zettel-workspace-settings--open))))
  (zettel-workspace-settings--redraw))

(defun zettel-workspace-settings-toggle-section ()
  "Open or shut the section whose heading point is on."
  (interactive)
  (let ((id (get-text-property (point) 'zettel-workspace-settings-topic)))
    (unless id
      (user-error "Not on a section heading"))
    (zettel-workspace-settings-toggle id)))

(defun zettel-workspace-settings-add-key (topic command)
  "Read a key and bind it to COMMAND, where TOPIC's section binds."
  (let* ((keys (zettel-workspace-settings-read-keys (format "New key for %s" command)))
         (target (zettel-workspace-settings--target topic keys)))
    (zettel-workspace-settings--check-free (car target) (cdr target) command)
    (zettel-workspace-settings--set-key (car target) (cdr target) command)
    (zettel-workspace-settings--redraw)))

(defun zettel-workspace-settings--unbind-group (group)
  "Unbind GROUP's key everywhere it is bound, each place once."
  (dolist (place (delete-dups (mapcar (lambda (source)
                                        (cons (plist-get source :keymap)
                                              (key-description (plist-get source :vector))))
                                      (cdr group))))
    (zettel-workspace-settings--set-key (car place) (cdr place) nil)))

(defun zettel-workspace-settings-edit-key (topic command group)
  "Change or remove GROUP's key for COMMAND, as the user chooses.
GROUP is (DESCRIPTION . SOURCES), and the edit takes the key away from
every one of SOURCES."
  (pcase (car (read-multiple-choice
               (format "%s runs %s" (car group) command)
               '((?c "change" "Enter a new key in its place")
                 (?r "remove" "Take this key away")
                 (?q "quit" "Leave it as it is"))))
    (?c (let ((keys (zettel-workspace-settings-read-keys (format "New key for %s" command))))
          (let ((target (zettel-workspace-settings--target topic keys)))
            (zettel-workspace-settings--check-free (car target) (cdr target) command)
            (zettel-workspace-settings--unbind-group group)
            (zettel-workspace-settings--set-key (car target) (cdr target) command))))
    (?r (zettel-workspace-settings--unbind-group group)))
  (zettel-workspace-settings--redraw))

(defun zettel-workspace-settings-edit-variable (variable)
  "Read a new value for VARIABLE, a string, and save it."
  (zettel-workspace-settings--set-variable
   variable (read-string (format "%s: " variable) (symbol-value variable)))
  (zettel-workspace-settings--redraw))

;;;; ---- The mode -------------------------------------------------------

(defconst zettel-workspace-settings--colors
  '((ground . "#1d1a16") (band . "#262626") (card . "#2c2c2c") (border . "#2a2a2a")
    (keycap-edge . "#3a3a38") (text . "#f1efe9") (muted . "#898782") (accent . "#6498da"))
  "The page's colors, the webapp's dark theme's own (webapp/src/styles.css).
`ground' is the sidebar's base `--sidebar-base', `band' its selected row's tint,
`card' `--card', `border' `--border', `text' `--fg', `muted' `--muted' and
`accent' `--selected-entry'; `keycap-edge' sits between `border' and
`muted', so a keycap's edge reads on a `card' fill.  Pinned on both sides:
test-settings.el here, webapp/test/styles.test.ts there.")

(defun zettel-workspace-settings--color (name)
  "Return the page color NAME from `zettel-workspace-settings--colors'."
  (or (alist-get name zettel-workspace-settings--colors)
      (zettel-workspace--fatal zettel-workspace-settings--log-scope "elisp.settings.color: unknown name={name}" :name name)))

(zettel-workspace-defface 'zettel-workspace-settings-text
  `((t :foreground ,(zettel-workspace-settings--color 'text)))
  "Face of the Settings page's ordinary text.")

(zettel-workspace-defface 'zettel-workspace-settings-muted
  `((t :foreground ,(zettel-workspace-settings--color 'muted)))
  "Face of the Settings page's quieter text: notes, counts, variable names.")

(zettel-workspace-defface 'zettel-workspace-settings-title
  `((t :foreground ,(zettel-workspace-settings--color 'text) :weight bold :height 1.6))
  "Face of the Settings page's title.")

(zettel-workspace-defface 'zettel-workspace-settings-group
  `((t :foreground ,(zettel-workspace-settings--color 'muted) :weight bold :height 0.85))
  "Face of a group's label, upper case as the webapp's sidebar heads are.")

(zettel-workspace-defface 'zettel-workspace-settings-rule
  `((t :underline (:color ,(zettel-workspace-settings--color 'border))))
  "Face of the thin rule under a group's label.")

(zettel-workspace-defface 'zettel-workspace-settings-section
  `((t :foreground ,(zettel-workspace-settings--color 'text)
       :background ,(zettel-workspace-settings--color 'band) :extend t))
  "Face of a shut section's heading band.")

(zettel-workspace-defface 'zettel-workspace-settings-section-open
  `((t :foreground ,(zettel-workspace-settings--color 'text) :weight bold
       :background ,(zettel-workspace-settings--color 'card) :extend t))
  "Face of an open section's heading band, lifted to the webapp's card.")

(zettel-workspace-defface 'zettel-workspace-settings-keycap
  `((t :foreground ,(zettel-workspace-settings--color 'text)
       :background ,(zettel-workspace-settings--color 'card)
       :box (:line-width (1 . -1) :color ,(zettel-workspace-settings--color 'keycap-edge))))
  "Face of a key on the Settings page: a keycap on the webapp's card.")

(zettel-workspace-defface 'zettel-workspace-settings-add
  `((t :foreground ,(zettel-workspace-settings--color 'muted) :weight bold))
  "Face of a row's add button, quiet until pointed at.")

(zettel-workspace-defface 'zettel-workspace-settings-link
  `((t :foreground ,(zettel-workspace-settings--color 'accent) :underline t))
  "Face of a small text action (edit, reset), in the webapp's accent.")

(zettel-workspace-defface 'zettel-workspace-settings-changed
  `((t :foreground ,(zettel-workspace-settings--color 'accent)))
  "Face of a changed command's mark and its section's count.")

(zettel-workspace-defface 'zettel-workspace-settings-hover
  `((t :foreground ,(zettel-workspace-settings--color 'accent)
       :background ,(zettel-workspace-settings--color 'border)))
  "Face of whatever on the page the mouse points at.")

(zettel-workspace-defface 'zettel-workspace-settings-button
  '((t :inherit zettel-workspace-input-help-button))
  "Face of a raised button on the Settings page.")

(defun zettel-workspace-settings-refresh ()
  "Draw the Settings page again, reading every key afresh."
  (interactive)
  (zettel-workspace-settings--redraw))

(defvar zettel-workspace-settings-mode-map (make-sparse-keymap)
  "Keymap of `zettel-workspace-settings-mode'.")

(defun zettel-workspace-settings--fill-map (map)
  "Bind the Settings page's keys in MAP, in every Evil state too.
TAB folds the section at point, g draws the page again, and q or ESC
closes it."
  (dolist (binding '(("TAB" . zettel-workspace-settings-toggle-section)
                     ("g" . zettel-workspace-settings-refresh)
                     ("q" . zettel-workspace-popup-quit)
                     ("<escape>" . zettel-workspace-popup-quit)))
    (define-key map (kbd (car binding)) (cdr binding))
    (when (fboundp 'evil-define-key*)
      (evil-define-key* '(normal motion) map (kbd (car binding)) (cdr binding)))))

(zettel-workspace-refill-keymap zettel-workspace-settings-mode-map #'zettel-workspace-settings--fill-map)
(with-eval-after-load 'evil
  (zettel-workspace-settings--fill-map zettel-workspace-settings-mode-map))

(defun zettel-workspace-settings--close-when-left (window)
  "Close the Settings page's WINDOW once another window is selected.
Run from the page's `window-selection-change-functions', so clicking away
closes the page as q and ESC do.  The minibuffer is not away: entering a
key, picking a mode or answering a question reads there, and the page
stays for the answer."
  (let ((selected (selected-window)))
    (unless (or (eq selected window)
                (not (window-live-p window))
                (minibufferp (window-buffer selected)))
      (zettel-workspace--log zettel-workspace-settings--log-scope
                       "elisp.settings.close-when-left: window={window} selected={selected}" :window (prin1-to-string window) :selected (prin1-to-string selected))
      (delete-window window))))

(define-derived-mode zettel-workspace-settings-mode special-mode "Settings"
  "Major mode of the Settings page, on the webapp sidebar's dark ground.
Selecting any other window closes it
(`zettel-workspace-settings--close-when-left')."
  (zettel-workspace--set-buffer-background (zettel-workspace-settings--color 'ground))
  (face-remap-add-relative 'default :foreground (zettel-workspace-settings--color 'text))
  (setq-local truncate-lines nil)
  (setq-local line-spacing 0.2)
  (visual-line-mode 1)
  (add-hook 'window-selection-change-functions #'zettel-workspace-settings--close-when-left nil t))

(zettel-workspace-settings-apply)

(provide 'settings)

;;; settings.el ends here
