;;; test-input-help.el --- ERT tests for Zettel input-help.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-input-help.el -f ert-run-tests-batch-and-exit
;;
;; input-help.el is the composer's header line of help buttons.  These tests
;; pin the buttons, how a command's keys are read out of the keymaps (plain,
;; Evil state, `[remap ...]' and leader bindings), the popup's text and
;; display, the click and keyboard entry points, every fatal branch, and the
;; topic table against the composer's real bindings in both directions.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Local harness ----

;; The live context's maps, special here so a test can `let'-bind them.
(defvar evil-normal-state-map)
(defvar evil-insert-state-map)
(defvar doom-leader-map)
(defvar doom-leader-key)

(defvar zettel-workspace-test-input-help--fatals nil
  "Messages handed to `zettel-workspace--fatal' during a test, newest first.")

(defmacro zettel-workspace-test-input-help--capturing-fatals (&rest body)
  "Run BODY with every `zettel-workspace--fatal' recorded, then signalled as it is."
  (declare (indent 0))
  `(let ((zettel-workspace-test-input-help--fatals nil))
     (cl-letf (((symbol-function 'zettel-workspace--emit-fatal)
                (zettel-workspace-test--fatal-into zettel-workspace-test-input-help--fatals)))
       ,@body)))

(defun zettel-workspace-test-input-help--context (&rest bindings)
  "Return a binding context built from BINDINGS.
BINDINGS is a plist: `:composer' (the topic's own map), `:insert',
`:normal', `:global' and `:leader', each a list of (KEY-VECTOR . COMMAND)
for that map.  A `:composer' KEY-VECTOR may start with an Evil
`STATE-state' event."
  (cl-flet ((map-of (pairs)
              (let ((map (make-sparse-keymap)))
                (pcase-dolist (`(,key . ,command) pairs)
                  (define-key map key command))
                map)))
    (list :maps (list (cons 'composer-map (map-of (plist-get bindings :composer))))
          :global (list (cons "insert" (cons 'insert-map (map-of (plist-get bindings :insert))))
                        (cons "normal" (cons 'normal-map (map-of (plist-get bindings :normal))))
                        (cons nil (cons 'global-map (map-of (plist-get bindings :global)))))
          :leader (map-of (plist-get bindings :leader))
          :leader-key "SPC")))

(defun zettel-workspace-test-input-help--quoted-commands (form)
  "Return every symbol FORM quotes with `#''."
  (let (found)
    (cl-labels ((walk (x)
                  (cond ((and (eq (car-safe x) 'function) (symbolp (cadr x)))
                         (push (cadr x) found))
                        ((consp x)
                         (walk (car x))
                         (walk (cdr x))))))
      (walk form))
    found))

;;;; ---- The button colors ----

(defun zettel-workspace-test-input-help--rgb (hex)
  "Return HEX, a #rrggbb string, as a list of three channel integers."
  (mapcar (lambda (i) (string-to-number (substring hex i (+ i 2)) 16)) '(1 3 5)))

(ert-deftest zettel-workspace-test-input-help-button-is-darker-than-the-selected-row ()
  "A button's fill sits between the composer's ground and the selected-row tint.
The sidebar's selected row is #303030 in the dark theme, pinned by
webapp/test/styles.test.ts."
  (let ((button (zettel-workspace-test-input-help--rgb zettel-workspace-input-help-button-background)))
    (should (cl-every #'< button (zettel-workspace-test-input-help--rgb "#303030")))
    (should (cl-every #'> button (zettel-workspace-test-input-help--rgb zettel-workspace-input-background)))))

;;;; ---- The button face ----

(ert-deftest zettel-workspace-test-input-help-button-face-takes-its-color ()
  "The button face is filled with `zettel-workspace-input-help-button-background'."
  (should (equal (face-attribute 'zettel-workspace-input-help-button :background)
                 zettel-workspace-input-help-button-background)))

;;;; ---- Finding a command's keys ----

(ert-deftest zettel-workspace-test-input-help-state-key-plain ()
  "A plain key has no state."
  (should (equal (zettel-workspace--input-help-state-key [?\C-c ?\C-c]) (cons nil [?\C-c ?\C-c]))))

(ert-deftest zettel-workspace-test-input-help-state-key-evil-state ()
  "A key under Evil's `normal-state' prefix is a normal-state key."
  (should (equal (zettel-workspace--input-help-state-key [normal-state up]) (cons "normal" [up]))))

(ert-deftest zettel-workspace-test-input-help-state-label-cases ()
  "Which states a key is bound in decides its annotation."
  (pcase-dolist (`(,states ,want)
                 '(((nil) nil)
                   (("normal" nil) nil)
                   (("normal" "insert") nil)
                   (("normal") "command mode")
                   (("insert") "insert mode")
                   (("visual" "normal") "command mode, visual mode")))
    (should (equal (zettel-workspace--input-help-state-label states) want))))

(ert-deftest zettel-workspace-test-input-help-keys-plain-binding ()
  "A plain composer binding is its key, unannotated."
  (should (equal (zettel-workspace--input-help-keys
                  'cmd (zettel-workspace-test-input-help--context :composer `((,(kbd "C-c C-c") . cmd))))
                 '(("C-c C-c")))))

(ert-deftest zettel-workspace-test-input-help-keys-state-binding-is-annotated ()
  "A command-mode-only binding is annotated with its state."
  (should (equal (zettel-workspace--input-help-keys
                  'cmd (zettel-workspace-test-input-help--context :composer '(([normal-state up] . cmd))))
                 '(("<up>" . "command mode")))))

(ert-deftest zettel-workspace-test-input-help-keys-one-key-in-several-states-is-one-label ()
  "A key bound plainly and in both states is listed once, unannotated."
  (should (equal (zettel-workspace--input-help-keys
                  'cmd (zettel-workspace-test-input-help--context
                        :composer `((,(kbd "RET") . cmd)
                                    (,(vconcat [normal-state] (kbd "RET")) . cmd)
                                    (,(vconcat [insert-state] (kbd "RET")) . cmd))))
                 '(("RET")))))

(ert-deftest zettel-workspace-test-input-help-keys-remap-resolves-through-global-maps ()
  "A `[remap X]' entry shows the keys X is bound to, with their state."
  (should (equal (zettel-workspace--input-help-keys
                  'cmd (zettel-workspace-test-input-help--context
                        :composer '(([remap target] . cmd))
                        :insert '(([S-s-return] . target))))
                 '(("S-s-RET" . "insert mode")))))

(ert-deftest zettel-workspace-test-input-help-keys-leader-binding-is-prefixed ()
  "A leader binding is shown after the leader key."
  (should (equal (zettel-workspace--input-help-keys
                  'cmd (zettel-workspace-test-input-help--context :leader `((,(kbd "j RET") . cmd))))
                 '(("SPC j RET")))))

(ert-deftest zettel-workspace-test-input-help-keys-unbound-command-is-fatal ()
  "A command no map binds signals, and the record names it."
  (zettel-workspace-test-input-help--capturing-fatals
    (should-error (zettel-workspace--input-help-keys 'nowhere (zettel-workspace-test-input-help--context)))
    (should (equal zettel-workspace-test-input-help--fatals
                   '("elisp.input-help.keys: unbound command=nowhere")))))

(ert-deftest zettel-workspace-test-input-help-binding-context-reads-the-live-maps ()
  "The live context is the topic's keymaps, Evil's state maps and Doom's leader."
  (let ((evil-insert-state-map (make-sparse-keymap))
        (evil-normal-state-map (make-sparse-keymap))
        (doom-leader-map (make-sparse-keymap))
        (doom-leader-key "SPC"))
    (let ((context (zettel-workspace--input-help-binding-context
                    '(:id x :keymaps (zettel-workspace-input-mode-map zettel-workspace-input-selection-mode-map)))))
      (should (equal (plist-get context :maps)
                     (list (cons 'zettel-workspace-input-mode-map zettel-workspace-input-mode-map)
                           (cons 'zettel-workspace-input-selection-mode-map zettel-workspace-input-selection-mode-map))))
      (should (equal (plist-get context :global)
                     (list (cons "insert" (cons 'evil-insert-state-map evil-insert-state-map))
                           (cons "normal" (cons 'evil-normal-state-map evil-normal-state-map))
                           (cons nil (cons 'global-map global-map)))))
      (should (eq (plist-get context :leader) doom-leader-map))
      (should (equal (plist-get context :leader-key) "SPC")))))

(ert-deftest zettel-workspace-test-input-help-binding-context-loads-the-topic-requires ()
  "A topic's `:requires' are loaded before its keymaps are read."
  (let ((evil-insert-state-map (make-sparse-keymap))
        (evil-normal-state-map (make-sparse-keymap))
        (doom-leader-map (make-sparse-keymap))
        (doom-leader-key "SPC")
        required)
    (cl-letf (((symbol-function 'require) (lambda (feature &rest _) (push feature required))))
      (zettel-workspace--input-help-binding-context '(:id x :requires (alpha beta))))
    (should (equal required '(beta alpha)))))

(ert-deftest zettel-workspace-test-input-help-binding-context-unbound-keymap-is-fatal ()
  "A topic keymap still unbound once loaded signals, naming it and the topic."
  (let ((evil-insert-state-map (make-sparse-keymap))
        (evil-normal-state-map (make-sparse-keymap))
        (doom-leader-map (make-sparse-keymap))
        (doom-leader-key "SPC"))
    (zettel-workspace-test-input-help--capturing-fatals
      (should-error (zettel-workspace--input-help-binding-context
                     '(:id x :keymaps (zettel-workspace-test-input-help--no-such-map))))
      (should (equal zettel-workspace-test-input-help--fatals
                     '("elisp.input-help.context: unbound keymap=zettel-workspace-test-input-help--no-such-map topic=x"))))))

(ert-deftest zettel-workspace-test-input-help-keys-include-global-bindings ()
  "A command bound in a global map shows that key."
  (should (equal (zettel-workspace--input-help-keys
                  'cmd (zettel-workspace-test-input-help--context :global `((,(kbd "s-[") . cmd))))
                 '(("s-[")))))

(ert-deftest zettel-workspace-test-input-help-keys-of-a-command-list-are-one-row ()
  "A row of several commands lists every one's keys."
  (should (equal (zettel-workspace--input-help-keys
                  '(a b) (zettel-workspace-test-input-help--context
                          :composer `((,(kbd "M-1") . a) (,(kbd "M-2") . b))))
                 '(("M-1 … M-2")))))

(ert-deftest zettel-workspace-test-input-help-keys-unbound-command-in-a-list-is-fatal ()
  "One unbound command in a row's list signals, naming it."
  (zettel-workspace-test-input-help--capturing-fatals
    (should-error (zettel-workspace--input-help-keys
                   '(a nowhere) (zettel-workspace-test-input-help--context
                                 :composer `((,(kbd "M-1") . a)))))
    (should (equal zettel-workspace-test-input-help--fatals
                   '("elisp.input-help.keys: unbound command=nowhere")))))

(ert-deftest zettel-workspace-test-input-help-key-sources-name-each-keys-map-and-vector ()
  "Each key names the keymap variable and vector that bind it.
Compared in description order: a keymap's own order says nothing."
  (should (equal (sort (zettel-workspace--input-help-key-sources
                  'cmd (zettel-workspace-test-input-help--context
                        :composer `((,(kbd "C-c C-c") . cmd) ([normal-state up] . cmd))
                        :leader `((,(kbd "j RET") . cmd))))
                       (lambda (x y) (string< (plist-get x :description) (plist-get y :description))))
                 `((:description "<up>" :state "normal" :keymap composer-map :vector [normal-state up])
                   (:description "C-c C-c" :state nil :keymap composer-map :vector ,(vconcat (kbd "C-c C-c")))
                   (:description "SPC j RET" :state nil :keymap doom-leader-map :vector ,(vconcat (kbd "j RET")))))))

(ert-deftest zettel-workspace-test-input-help-key-sources-name-a-remap-by-its-entry ()
  "A key reached through `[remap X]' names the remap entry, which it shares."
  (should (equal (zettel-workspace--input-help-key-sources
                  'cmd (zettel-workspace-test-input-help--context
                        :composer '(([remap target] . cmd))
                        :insert '(([S-s-return] . target))))
                 '((:description "S-s-RET" :state "insert" :keymap composer-map :vector [remap target])))))

(ert-deftest zettel-workspace-test-input-help-key-sources-name-a-global-map ()
  "A key bound in a global map names that map's variable."
  (should (equal (zettel-workspace--input-help-key-sources
                  'cmd (zettel-workspace-test-input-help--context :normal `((,(kbd "s-[") . cmd))))
                 `((:description "s-[" :state "normal" :keymap normal-map :vector ,(vconcat (kbd "s-[")))))))

(ert-deftest zettel-workspace-test-input-help-key-sources-skip-a-shadowed-global-key ()
  "A global key the topic's own map gives another command is not this command's
key."
  (should-not (zettel-workspace--input-help-key-sources
               'newline (zettel-workspace-test-input-help--context
                         :composer `((,(kbd "RET") . send))
                         :insert `((,(kbd "RET") . newline))))))

(ert-deftest zettel-workspace-test-input-help-key-sources-keep-a-free-global-key ()
  "A global key the topic's own maps leave free is shown."
  (should (equal (mapcar (lambda (source) (plist-get source :description))
                         (zettel-workspace--input-help-key-sources
                          'cmd (zettel-workspace-test-input-help--context
                                :composer `((,(kbd "C-c x") . other))
                                :global `((,(kbd "s-[") . cmd)))))
                 '("s-["))))

(ert-deftest zettel-workspace-test-input-help-shadowed-p-cases ()
  "A key is shadowed only by a binding to another command, plainly or in its state."
  (let ((context (zettel-workspace-test-input-help--context
                  :composer `((,(kbd "RET") . send) ([normal-state ?x] . other)
                              (,(kbd "C-c y") . cmd)))))
    (pcase-dolist (`(,key ,state ,want)
                   `((,(kbd "RET") "insert" t)
                     ([?x] "normal" t)
                     ([?x] "insert" nil)
                     ([?x] nil t)
                     (,(kbd "C-c y") nil nil)
                     (,(kbd "C-c z") nil nil)))
      (should (eq (and (zettel-workspace--input-help-shadowed-p key state 'cmd context) t) want)))))

(ert-deftest zettel-workspace-test-input-help-group-sources-one-group-per-key ()
  "Sources of one key are one group, keys shortest first."
  (should (equal (zettel-workspace--input-help-group-sources
                  '((:description "C-c a" :state nil) (:description "RET" :state "normal")
                    (:description "RET" :state "insert")))
                 '(("RET" (:description "RET" :state "normal") (:description "RET" :state "insert"))
                   ("C-c a" (:description "C-c a" :state nil))))))

(ert-deftest zettel-workspace-test-input-help-group-label-is-the-state-label ()
  "A group's label is the state label of its sources' states."
  (should (equal (zettel-workspace--input-help-group-label '((:state "normal"))) "command mode"))
  (should-not (zettel-workspace--input-help-group-label '((:state "normal") (:state "insert")))))

(ert-deftest zettel-workspace-test-input-help-key-sources-search-only-the-named-maps ()
  "A key Emacs's own global map binds is never reported under another map."
  (let ((global (current-global-map)))
    (should (eq (lookup-key global (kbd "C-f")) #'forward-char))
    (should-not (zettel-workspace--input-help-key-sources 'forward-char (zettel-workspace-test-input-help--context)))))

(ert-deftest zettel-workspace-test-input-help-canonical-key-cases ()
  "RET and TAB read the same whichever event names them."
  (pcase-dolist (`(,description ,want)
                 '(("<return>" "RET") ("C-<return>" "C-RET") ("S-s-<return>" "S-s-RET")
                   ("<tab>" "TAB") ("C-c <tab>" "C-c TAB") ("RET" "RET") ("<escape>" "<escape>")))
    (should (equal (zettel-workspace--input-help-canonical-key description) want))))

(ert-deftest zettel-workspace-test-input-help-keys-show-return-and-RET-once ()
  "A command bound to both C-RET and C-<return> shows one C-RET."
  (should (equal (zettel-workspace--input-help-keys
                  'cmd (zettel-workspace-test-input-help--context
                        :composer `((,(kbd "C-RET") . cmd) ([C-return] . cmd))))
                 '(("C-RET")))))

;;;; ---- Topics and their text ----

(ert-deftest zettel-workspace-test-input-help-topic-by-id-and-title ()
  "A topic is found by its id or by its title."
  (should (eq (plist-get (zettel-workspace--input-help-topic :id 'history) :id) 'history))
  (should (eq (plist-get (zettel-workspace--input-help-topic :title "Prompt history") :id) 'history)))

(ert-deftest zettel-workspace-test-input-help-topic-unknown-is-fatal ()
  "An unknown topic signals, and the record names it and the known ids."
  (zettel-workspace-test-input-help--capturing-fatals
    (should-error (zettel-workspace--input-help-topic :id 'nope))
    (should (string-match-p "unknown :id=nope known=(writing sending "
                            (car zettel-workspace-test-input-help--fatals)))))

(ert-deftest zettel-workspace-test-input-help-keys-shortest-first-then-alphabetical ()
  "A command's keys are listed shortest first, then alphabetically."
  (should (equal (zettel-workspace--input-help-keys
                  'cmd (zettel-workspace-test-input-help--context
                        :composer `((,(kbd "C-c C-k") . cmd) (,(kbd "RET") . cmd) (,(kbd "C-c C-a") . cmd))))
                 '(("RET") ("C-c C-a") ("C-c C-k")))))

(ert-deftest zettel-workspace-test-input-help-keys-collapse-a-digit-run ()
  "Bindings 1 through 9 read as one range key."
  (should (equal (zettel-workspace--input-help-keys
                  'cmd (zettel-workspace-test-input-help--context
                        :composer (mapcar (lambda (d) (cons (string d) 'cmd)) "123456789")))
                 '(("1 … 9")))))

(ert-deftest zettel-workspace-test-input-help-collapse-digits-cases ()
  "Only consecutive digits sharing an annotation join one range."
  (pcase-dolist (`(,keys ,want)
                 '(((("1") ("2") ("3")) (("1 … 3")))
                   ((("M-1") ("M-2") ("s-1") ("s-2")) (("M-1 … M-2") ("s-1 … s-2")))
                   ((("SPC TAB 1") ("SPC TAB 2")) (("SPC TAB 1 … SPC TAB 2")))
                   ((("F1") ("F2")) (("F1") ("F2")))
                   ((("1") ("3")) (("1") ("3")))
                   ((("1") ("2" . "insert mode")) (("1") ("2" . "insert mode")))
                   ((("RET") ("1") ("2")) (("RET") ("1 … 2")))
                   ((("C-1") ("C-2")) (("C-1 … C-2")))))
    (should (equal (zettel-workspace--input-help-collapse-digits keys) want))))

(ert-deftest zettel-workspace-test-input-help-key-cell-is-keycaps-with-annotations ()
  "A cell is each key as a keycap, followed by its dim annotation."
  (let ((cell (zettel-workspace--input-help-key-cell '(("RET") ("<up>" . "command mode")))))
    (should (equal (substring-no-properties cell) "RET  <up> command mode"))
    (should (eq (get-text-property 0 'face cell) 'help-key-binding))
    (should (eq (get-text-property 5 'face cell) 'help-key-binding))
    (should (eq (get-text-property 10 'face cell) 'zettel-workspace-input-help-annotation))))

(ert-deftest zettel-workspace-test-input-help-variable-line-shows-the-current-value ()
  "A variable's line is its name, then its value printed with escaped newlines."
  (let ((zettel-workspace-send-postfix "\n be brief"))
    (should (equal (substring-no-properties
                    (zettel-workspace--input-help-variable-line 'zettel-workspace-send-postfix))
                   "zettel-workspace-send-postfix: \"\\n be brief\""))))

(ert-deftest zettel-workspace-test-input-help-variable-value-escapes-newlines ()
  "A value is printed with its newlines escaped, in the string face."
  (let* ((zettel-workspace-send-postfix "\n be brief")
         (value (zettel-workspace--input-help-variable-value 'zettel-workspace-send-postfix)))
    (should (equal (substring-no-properties value) "\"\\n be brief\""))
    (should (eq (get-text-property 0 'face value) 'font-lock-string-face))))

(ert-deftest zettel-workspace-test-input-help-variable-value-is-shared-by-help-and-settings ()
  "The help and the Settings page show a variable's value the same way."
  (let* ((zettel-workspace-send-prefix "p: ")
         (value (zettel-workspace--input-help-variable-value 'zettel-workspace-send-prefix)))
    (dolist (line (list (zettel-workspace--input-help-variable-line 'zettel-workspace-send-prefix)
                        (zettel-workspace-settings--variable-line 'zettel-workspace-send-prefix)))
      (should (string-search value (substring-no-properties line))))))

(ert-deftest zettel-workspace-test-input-help-variable-line-name-describes-the-variable ()
  "Pushing the variable's name describes it."
  (let ((line (zettel-workspace--input-help-variable-line 'zettel-workspace-send-prefix))
        described)
    (cl-letf (((symbol-function 'describe-variable) (lambda (v) (push v described))))
      (with-temp-buffer
        (insert line)
        (push-button 1)))
    (should (equal described '(zettel-workspace-send-prefix)))))

(ert-deftest zettel-workspace-test-input-help-rows-resolve-keys-and-variables ()
  "A row is the binding's keycap cell, description and variables."
  (should (equal (mapcar (lambda (row) (cons (substring-no-properties (car row)) (cdr row)))
                         (zettel-workspace--input-help-rows
                          '(:bindings ((a "Does a." :variables (zettel-workspace-send-prefix))))
                          (zettel-workspace-test-input-help--context :composer `((,(kbd "RET") . a)))))
                 '(("RET" "Does a." (zettel-workspace-send-prefix))))))

(ert-deftest zettel-workspace-test-input-help-rows-unbound-variable-is-fatal ()
  "A topic naming an unbound variable signals, naming it and its command."
  (zettel-workspace-test-input-help--capturing-fatals
    (should-error (zettel-workspace--input-help-rows
                   '(:bindings ((a "Does a." :variables (zettel-workspace-test-input-help--nowhere))))
                   (zettel-workspace-test-input-help--context :composer `((,(kbd "RET") . a)))))
    (should (equal zettel-workspace-test-input-help--fatals
                   '("elisp.input-help.rows: unbound variable=zettel-workspace-test-input-help--nowhere command=a")))))

(defun zettel-workspace-test-input-help--inserted (topic context)
  "Return TOPIC's help as inserted into a fresh buffer from CONTEXT."
  (with-temp-buffer
    (zettel-workspace--input-help-insert topic (zettel-workspace--input-help-rows topic context))
    (buffer-string)))

(ert-deftest zettel-workspace-test-input-help-insert-lays-out-title-keys-and-features ()
  "The help is the title, a Keys section of rows, then a Good to know section."
  (should (equal (substring-no-properties
                  (zettel-workspace-test-input-help--inserted
                   '(:title "T" :bindings ((a "Does a.") (b "Does b.")) :features ("F."))
                   (zettel-workspace-test-input-help--context
                    :composer `((,(kbd "C-c C-k") . a) (,(kbd "RET") . b)))))
                 "T\n\nKeys\n  C-c C-k Does a.\n  RET Does b.\n\nGood to know\n  • F.\n")))

(ert-deftest zettel-workspace-test-input-help-insert-aligns-descriptions-to-one-column ()
  "Every description starts at, and wraps back to, the widest key cell plus
padding."
  (let* ((text (zettel-workspace-test-input-help--inserted
                '(:title "T" :bindings ((a "Does a.") (b "Does b.")) :features ())
                (zettel-workspace-test-input-help--context
                 :composer `((,(kbd "C-c C-k") . a) (,(kbd "RET") . b)))))
         (gap (string-search " Does b." text)))
    (should (equal (get-text-property gap 'display text) '(space :align-to 12)))
    (should (equal (get-text-property gap 'wrap-prefix text) '(space :align-to 12)))))

(ert-deftest zettel-workspace-test-input-help-insert-puts-a-wide-cell-description-below ()
  "A key cell wider than the column cap puts its description on the next line."
  (let ((text (substring-no-properties
               (zettel-workspace-test-input-help--inserted
                '(:title "T" :bindings ((a "Does a.")) :features ())
                (zettel-workspace-test-input-help--context
                 :composer `((,(kbd "C-c C-a") . a) (,(kbd "C-c C-b") . a) (,(kbd "C-c C-d") . a)
                             (,(kbd "C-c C-e") . a)))))))
    (should (string-match-p "C-c C-[a-e]\n Does a\\.\n" text))))

(ert-deftest zettel-workspace-test-input-help-insert-shows-each-variable-under-its-row ()
  "A row's variables follow its description, each with its current value."
  (let ((zettel-workspace-send-prefix "be brief: "))
    (should (string-match-p
             "  RET Send\\.\n zettel-workspace-send-prefix: \"be brief: \"\n"
             (substring-no-properties
              (zettel-workspace-test-input-help--inserted
               '(:title "T" :bindings ((a "Send." :variables (zettel-workspace-send-prefix))) :features ())
               (zettel-workspace-test-input-help--context :composer `((,(kbd "RET") . a)))))))))

(ert-deftest zettel-workspace-test-input-help-insert-without-bindings-is-features-only ()
  "A topic with no bindings has no Keys section."
  (should (equal (substring-no-properties
                  (zettel-workspace-test-input-help--inserted '(:title "T" :bindings () :features ("F."))
                                                        (zettel-workspace-test-input-help--context)))
                 "T\n\nGood to know\n  • F.\n")))

(ert-deftest zettel-workspace-test-input-help-insert-wraps-features-under-their-text ()
  "A feature line wraps back under its text, past the bullet."
  (let ((text (zettel-workspace-test-input-help--inserted '(:title "T" :bindings () :features ("F."))
                                                    (zettel-workspace-test-input-help--context))))
    (should (equal (get-text-property (string-search "F." text) 'wrap-prefix text) "    "))))

;;;; ---- Showing a topic ----

(ert-deftest zettel-workspace-test-input-help-show-pops-a-read-only-topic-buffer ()
  "Showing a topic hands its filled, read-only buffer to the shared popup."
  (let ((context (zettel-workspace-test-input-help--context
                  :leader `((,(kbd "j a q e") . zettel-workspace-merge-queue-evict)
                            (,(kbd "j a q p") . zettel-workspace-merge-queue-pause)
                            (,(kbd "j a q r") . zettel-workspace-merge-queue-resume))))
        logged)
    (zettel-workspace-test--recording-popups
      (cl-letf (((symbol-function 'zettel-workspace--input-help-binding-context) (lambda (_topic) context))
                ((symbol-function 'zettel-workspace--emit-log)
                 (zettel-workspace-test--record-into logged)))
        (zettel-workspace-input-help-show 'merge-queue))
      (let ((buf (car zettel-workspace-test--popups-shown)))
        (unwind-protect
            (progn
              (should (equal (buffer-name buf) "*zettel help: Merge queue*"))
              (with-current-buffer buf
                (should buffer-read-only)
                (should visual-line-mode)
                (should-not truncate-lines)
                (should (string-match-p "SPC j a q e Take this workspace's merge off the queue" (buffer-string))))
              (should (member "elisp.input-help.show: id=merge-queue buffer=*zettel help: Merge queue*"
                              logged)))
          (kill-buffer buf))))))

(ert-deftest zettel-workspace-test-input-help-show-unknown-topic-shows-nothing ()
  "An unknown topic signals before any buffer is made or shown."
  (zettel-workspace-test-input-help--capturing-fatals
    (zettel-workspace-test--recording-popups
      (let ((before (buffer-list)))
        (should-error (zettel-workspace-input-help-show 'nope))
        (should-not zettel-workspace-test--popups-shown)
        (should (equal (buffer-list) before))))))

(ert-deftest zettel-workspace-test-input-help-show-unbound-command-shows-nothing ()
  "A topic command no map binds signals before its buffer is made or shown."
  (zettel-workspace-test-input-help--capturing-fatals
    (zettel-workspace-test--recording-popups
      (cl-letf (((symbol-function 'zettel-workspace--input-help-binding-context)
                 (lambda (_topic) (zettel-workspace-test-input-help--context))))
        (let ((before (buffer-list)))
          (should-error (zettel-workspace-input-help-show 'merge-queue))
          (should-not zettel-workspace-test--popups-shown)
          (should (equal (buffer-list) before)))))))

(ert-deftest zettel-workspace-test-input-help-groups-keep-table-order ()
  "Topics are grouped by `:group', groups and topics in table order."
  (should (equal (mapcar (lambda (group)
                           (cons (car group) (mapcar (lambda (topic) (plist-get topic :id)) (cdr group))))
                         (let ((zettel-workspace-input-help-topics
                                '((:id a :group "G1") (:id b :group "G2") (:id c :group "G1"))))
                           (zettel-workspace--input-help-groups)))
                 '(("G1" a c) ("G2" b)))))

(ert-deftest zettel-workspace-test-input-help-command-shows-the-chosen-topic ()
  "`zettel-workspace-input-help' shows the topic it is given as GROUP: TITLE."
  (let (shown)
    (cl-letf (((symbol-function 'zettel-workspace-input-help-show) (lambda (id) (push id shown))))
      (zettel-workspace-input-help "Composer: Images"))
    (should (equal shown '(images)))))

(ert-deftest zettel-workspace-test-input-help-command-unknown-choice-is-fatal ()
  "A choice naming no topic signals and shows nothing."
  (let (shown)
    (zettel-workspace-test-input-help--capturing-fatals
      (cl-letf (((symbol-function 'zettel-workspace-input-help-show) (lambda (id) (push id shown))))
        (should-error (zettel-workspace-input-help "Nowhere: Nothing")))
      (should (equal zettel-workspace-test-input-help--fatals
                     '("elisp.input-help: unknown choice=\"Nowhere: Nothing\""))))
    (should-not shown)))

;;;; ---- The table against the composer's real bindings ----

(ert-deftest zettel-workspace-test-input-help-every-topic-variable-is-bound ()
  "Every variable a topic shows the value of is bound."
  (dolist (topic zettel-workspace-input-help-topics)
    (dolist (binding (plist-get topic :bindings))
      (dolist (variable (plist-get (cddr binding) :variables))
        (should (boundp variable))))))

(ert-deftest zettel-workspace-test-input-help-every-topic-command-is-a-command ()
  "Every command a topic names is an interactive command.
Topics needing a package batch Emacs lacks (magit) are left out."
  (dolist (command (zettel-workspace-test-input-help--topic-commands t))
    (should (commandp command))))

(ert-deftest zettel-workspace-test-input-help-no-command-is-both-listed-and-unlisted ()
  "A command is in a topic or unlisted, never both."
  (dolist (entry zettel-workspace-input-help-unlisted-commands)
    (should-not (memq (car entry) (zettel-workspace-test-input-help--topic-commands)))))

(ert-deftest zettel-workspace-test-input-help-every-topic-has-a-group-and-title ()
  "Every topic names its menu group and its title."
  (dolist (topic zettel-workspace-input-help-topics)
    (should (stringp (plist-get topic :group)))
    (should (stringp (plist-get topic :title)))))

(ert-deftest zettel-workspace-test-input-help-topic-ids-are-unique ()
  "No two topics share an id."
  (let ((ids (mapcar (lambda (topic) (plist-get topic :id)) zettel-workspace-input-help-topics)))
    (should (equal ids (delete-dups (copy-sequence ids))))))

(provide 'test-input-help)

;;; test-input-help.el ends here
