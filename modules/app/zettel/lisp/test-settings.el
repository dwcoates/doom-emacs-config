;;; test-settings.el --- ERT tests for Zettel settings.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-settings.el -f ert-run-tests-batch-and-exit
;;
;; settings.el is the Settings page.  These tests pin the saved file (its
;; reading, every refusal, its writing), laying the overrides over the
;; defaults (now, and once a keymap loads), setting and resetting a key,
;; entering a key up to ESC, where an added key is bound and what it may
;; take over, the page's sections and rows, and every command the page runs.
;; Every file lands in a private temporary LEARN directory.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;; The live context's maps, special here so a test can `let'-bind them.
(defvar evil-normal-state-map)
(defvar evil-insert-state-map)
(defvar doom-leader-map)
(defvar doom-leader-key)

(defvar zettel-workspace-test-settings--map nil
  "The keymap the settings tests bind into.")

(defvar zettel-workspace-test-settings--fatals nil
  "Messages handed to `zettel-workspace--fatal' during a test, newest first.")

(defun zettel-workspace-test-settings--a () "Command a." (interactive))
(defun zettel-workspace-test-settings--b () "Command b." (interactive))

(defconst zettel-workspace-test-settings--topic
  '(:id t1 :group "G" :title "Topic one"
    :keymaps (zettel-workspace-test-settings--map)
    :bindings ((zettel-workspace-test-settings--a "Does a.")
               (zettel-workspace-test-settings--b "Does b." :variables (zettel-workspace-send-prefix))))
  "A topic with its own keymap.")

(defmacro zettel-workspace-test-settings--with (&rest body)
  "Run BODY in a fresh LEARN directory, with fresh keymaps and no overrides."
  (declare (indent 0))
  `(let* ((zettel-directory (file-name-as-directory (make-temp-file "learn" t)))
          (zettel-workspace-settings-overrides nil)
          (zettel-workspace-settings-variables nil)
          (zettel-workspace-settings--pending nil)
          (zettel-workspace-test-settings--map (make-sparse-keymap))
          (evil-normal-state-map (make-sparse-keymap))
          (evil-insert-state-map (make-sparse-keymap))
          (doom-leader-map (make-sparse-keymap))
          (doom-leader-key "SPC")
          (global-map (make-sparse-keymap))
          (zettel-workspace-send-prefix "prefix: ")
          (zettel-workspace-input-help-topics (list zettel-workspace-test-settings--topic))
          (zettel-workspace-test-settings--fatals nil))
     (cl-letf (((symbol-function 'zettel-workspace--emit-fatal)
                (zettel-workspace-test--fatal-into zettel-workspace-test-settings--fatals)))
       (unwind-protect (progn ,@body)
         (remove-hook 'after-load-functions #'zettel-workspace-settings--apply-pending)
         (delete-directory zettel-directory t)))))

(defun zettel-workspace-test-settings--write (text)
  "Write TEXT as the settings file."
  (make-directory zettel-directory t)
  (with-temp-file (zettel-workspace-settings-file) (insert text)))

(defun zettel-workspace-test-settings--keys (&rest events)
  "Return a `read-key' stand-in answering EVENTS in turn."
  (lambda (&rest _) (pop events)))

;;;; ---- The saved settings ----

(ert-deftest zettel-workspace-test-settings-file-is-in-the-zettel-directory ()
  "The settings file is settings.eld in the LEARN directory."
  (let ((zettel-directory "/z/"))
    (should (equal (zettel-workspace-settings-file) "/z/settings.eld"))))

(ert-deftest zettel-workspace-test-settings-read-a-missing-file-is-no-settings ()
  "With no file yet there are no overrides and no variables."
  (zettel-workspace-test-settings--with
    (should (equal (zettel-workspace-settings--read) '(:keybindings nil :variables nil)))))

(ert-deftest zettel-workspace-test-settings-read-a-saved-file ()
  "A saved file reads back as it was written."
  (zettel-workspace-test-settings--with
    (zettel-workspace-test-settings--write
     "(:keybindings ((:keymap m :key \"C-c x\" :command c :was nil)) :variables ((v . \"x\")))")
    (should (equal (zettel-workspace-settings--read)
                   '(:keybindings ((:keymap m :key "C-c x" :command c :was nil))
                     :variables ((v . "x")))))))

(ert-deftest zettel-workspace-test-settings-read-an-unreadable-file-is-fatal ()
  "A file that does not read signals, naming the file and the cause."
  (zettel-workspace-test-settings--with
    (zettel-workspace-test-settings--write "(((")
    (should-error (zettel-workspace-settings--read))
    (should (string-match-p "elisp.settings.read: unreadable file=.*settings.eld cause=(end-of-file)"
                            (car zettel-workspace-test-settings--fatals)))))

(ert-deftest zettel-workspace-test-settings-read-a-malformed-file-is-fatal ()
  "A file of the wrong shape signals, naming the file and what it held."
  (zettel-workspace-test-settings--with
    (zettel-workspace-test-settings--write "(:keybindings ((:keymap m :key 3)))")
    (should-error (zettel-workspace-settings--read))
    (should (string-match-p "elisp.settings.read: malformed file=.*settings.eld data="
                            (car zettel-workspace-test-settings--fatals)))))

(ert-deftest zettel-workspace-test-settings-save-writes-what-read-reads ()
  "Saving writes the overrides and variables in force, readable back."
  (zettel-workspace-test-settings--with
    (let ((zettel-workspace-settings-overrides '((:keymap m :key "a" :command c :was nil)))
          (zettel-workspace-settings-variables '((v . 1))))
      (zettel-workspace-settings--save)
      (should (equal (zettel-workspace-settings--read)
                     '(:keybindings ((:keymap m :key "a" :command c :was nil)) :variables ((v . 1))))))))

(ert-deftest zettel-workspace-test-settings-save-logs-what-it-wrote ()
  "Saving records the file and how much it holds."
  (let (logged)
    (zettel-workspace-test-settings--with
      (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                 (zettel-workspace-test--record-into logged)))
        (zettel-workspace-settings--save)))
    (should (string-match-p "elisp.settings.save: file=.*settings.eld overrides=0 variables=0" (car logged)))))

;;;; ---- Applying the layer ----

(ert-deftest zettel-workspace-test-settings-apply-binds-each-override ()
  "Applying binds every saved override in its keymap, and counts them."
  (zettel-workspace-test-settings--with
    (zettel-workspace-test-settings--write
     "(:keybindings ((:keymap zettel-workspace-test-settings--map :key \"C-c x\" :command zettel-workspace-test-settings--a :was nil)) :variables nil)")
    (should (= (zettel-workspace-settings-apply) 1))
    (should (eq (lookup-key zettel-workspace-test-settings--map (kbd "C-c x")) #'zettel-workspace-test-settings--a))))

(ert-deftest zettel-workspace-test-settings-apply-sets-each-variable ()
  "Applying sets every saved variable."
  (zettel-workspace-test-settings--with
    (zettel-workspace-test-settings--write "(:keybindings nil :variables ((zettel-workspace-send-prefix . \"saved: \")))")
    (zettel-workspace-settings-apply)
    (should (equal zettel-workspace-send-prefix "saved: "))))

(ert-deftest zettel-workspace-test-settings-apply-waits-for-an-unloaded-keymap ()
  "An override whose keymap is not loaded waits, and applies once it is."
  (zettel-workspace-test-settings--with
    (zettel-workspace-test-settings--write
     "(:keybindings ((:keymap zettel-workspace-test-settings--later :key \"a\" :command zettel-workspace-test-settings--a :was nil)) :variables nil)")
    (should (= (zettel-workspace-settings-apply) 0))
    (should (memq #'zettel-workspace-settings--apply-pending after-load-functions))
    (defvar zettel-workspace-test-settings--later (make-sparse-keymap))
    (zettel-workspace-settings--apply-pending "some-file.el")
    (should (eq (lookup-key zettel-workspace-test-settings--later "a") #'zettel-workspace-test-settings--a))
    (should-not zettel-workspace-settings--pending)
    (should-not (memq #'zettel-workspace-settings--apply-pending after-load-functions))))

;;;; ---- Changing the layer ----

(ert-deftest zettel-workspace-test-settings-set-key-records-the-default ()
  "Setting a key binds it, remembers what it ran, and saves."
  (zettel-workspace-test-settings--with
    (define-key zettel-workspace-test-settings--map (kbd "C-c x") #'zettel-workspace-test-settings--b)
    (zettel-workspace-settings--set-key 'zettel-workspace-test-settings--map "C-c x" #'zettel-workspace-test-settings--a)
    (should (eq (lookup-key zettel-workspace-test-settings--map (kbd "C-c x")) #'zettel-workspace-test-settings--a))
    (should (equal zettel-workspace-settings-overrides
                   '((:keymap zettel-workspace-test-settings--map :key "C-c x"
                      :command zettel-workspace-test-settings--a :was zettel-workspace-test-settings--b))))
    (should (equal (plist-get (zettel-workspace-settings--read) :keybindings) zettel-workspace-settings-overrides))))

(ert-deftest zettel-workspace-test-settings-set-key-again-keeps-the-first-default ()
  "A key set twice still resets to the module's own binding."
  (zettel-workspace-test-settings--with
    (define-key zettel-workspace-test-settings--map (kbd "C-c x") #'zettel-workspace-test-settings--b)
    (zettel-workspace-settings--set-key 'zettel-workspace-test-settings--map "C-c x" #'zettel-workspace-test-settings--a)
    (zettel-workspace-settings--set-key 'zettel-workspace-test-settings--map "C-c x" nil)
    (should (equal zettel-workspace-settings-overrides
                   '((:keymap zettel-workspace-test-settings--map :key "C-c x"
                      :command nil :was zettel-workspace-test-settings--b))))))

(ert-deftest zettel-workspace-test-settings-set-key-back-to-default-drops-the-override ()
  "A key set back to what it ran by default leaves no override."
  (zettel-workspace-test-settings--with
    (define-key zettel-workspace-test-settings--map (kbd "C-c x") #'zettel-workspace-test-settings--b)
    (zettel-workspace-settings--set-key 'zettel-workspace-test-settings--map "C-c x" nil)
    (zettel-workspace-settings--set-key 'zettel-workspace-test-settings--map "C-c x" #'zettel-workspace-test-settings--b)
    (should-not zettel-workspace-settings-overrides)
    (should (eq (lookup-key zettel-workspace-test-settings--map (kbd "C-c x")) #'zettel-workspace-test-settings--b))))

(ert-deftest zettel-workspace-test-settings-reset-binds-the-default-back ()
  "Resetting binds each key back to its default, drops it, and saves."
  (zettel-workspace-test-settings--with
    (define-key zettel-workspace-test-settings--map (kbd "C-c x") #'zettel-workspace-test-settings--b)
    (zettel-workspace-settings--set-key 'zettel-workspace-test-settings--map "C-c x" #'zettel-workspace-test-settings--a)
    (zettel-workspace-settings--reset (copy-sequence zettel-workspace-settings-overrides))
    (should (eq (lookup-key zettel-workspace-test-settings--map (kbd "C-c x")) #'zettel-workspace-test-settings--b))
    (should-not zettel-workspace-settings-overrides)
    (should-not (plist-get (zettel-workspace-settings--read) :keybindings))))

(ert-deftest zettel-workspace-test-settings-overrides-of-matches-command-or-default ()
  "A command's overrides are those that bind it, or took a key from it."
  (let ((zettel-workspace-settings-overrides
         '((:keymap m :key "a" :command x :was nil)
           (:keymap m :key "b" :command nil :was x)
           (:keymap m :key "c" :command y :was nil))))
    (should (equal (mapcar (lambda (o) (plist-get o :key)) (zettel-workspace-settings--overrides-of '(x)))
                   '("a" "b")))))

(ert-deftest zettel-workspace-test-settings-set-variable-sets-and-saves ()
  "Setting a variable sets it and saves it with the settings."
  (zettel-workspace-test-settings--with
    (zettel-workspace-settings--set-variable 'zettel-workspace-send-prefix "new: ")
    (should (equal zettel-workspace-send-prefix "new: "))
    (should (equal (plist-get (zettel-workspace-settings--read) :variables) '((zettel-workspace-send-prefix . "new: "))))))

;;;; ---- Entering a key ----

(ert-deftest zettel-workspace-test-settings-read-keys-until-escape ()
  "Keys are read until ESC, which is not one of them."
  (cl-letf (((symbol-function 'read-key) (zettel-workspace-test-settings--keys ?\C-c ?x 'escape)))
    (should (equal (zettel-workspace-settings-read-keys "New key") [?\C-c ?x]))))

(ert-deftest zettel-workspace-test-settings-read-keys-takes-a-terminal-escape ()
  "ESC read as the character 27 ends the keys too."
  (cl-letf (((symbol-function 'read-key) (zettel-workspace-test-settings--keys ?a 27)))
    (should (equal (zettel-workspace-settings-read-keys "New key") [?a]))))

(ert-deftest zettel-workspace-test-settings-read-keys-with-none-is-a-user-error ()
  "ESC before any key is no key."
  (cl-letf (((symbol-function 'read-key) (zettel-workspace-test-settings--keys 'escape)))
    (should (equal (cadr (should-error (zettel-workspace-settings-read-keys "New key") :type 'user-error))
                   "No key entered"))))

(ert-deftest zettel-workspace-test-settings-target-in-command-mode ()
  "A section's own keymap takes a command-mode key under Evil's state prefix."
  (zettel-workspace-test-settings--with
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "command mode")))
      (should (equal (zettel-workspace-settings--target zettel-workspace-test-settings--topic [?\C-c ?x])
                     '(zettel-workspace-test-settings--map . "<normal-state> C-c x"))))))

(ert-deftest zettel-workspace-test-settings-target-in-every-mode ()
  "A key for every mode is a plain binding in the section's keymap."
  (zettel-workspace-test-settings--with
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "every mode")))
      (should (equal (zettel-workspace-settings--target zettel-workspace-test-settings--topic [?\C-c ?x])
                     '(zettel-workspace-test-settings--map . "C-c x"))))))

(ert-deftest zettel-workspace-test-settings-target-leader-key ()
  "A section without keymaps binds a leader sequence into the leader map."
  (zettel-workspace-test-settings--with
    (should (equal (zettel-workspace-settings--target '(:id x) [?\s ?j ?z])
                   '(doom-leader-map . "j z")))))

(ert-deftest zettel-workspace-test-settings-target-global-key ()
  "A section without keymaps binds any other sequence globally."
  (zettel-workspace-test-settings--with
    (should (equal (zettel-workspace-settings--target '(:id x) [?\C-c ?z])
                   '(global-map . "C-c z")))))

(ert-deftest zettel-workspace-test-settings-check-free-a-free-key ()
  "A key that runs nothing can be taken."
  (zettel-workspace-test-settings--with
    (should-not (zettel-workspace-settings--check-free 'zettel-workspace-test-settings--map "C-c x" 'c))))

(ert-deftest zettel-workspace-test-settings-check-free-under-a-free-prefix ()
  "A key under a prefix that binds nothing yet can be taken."
  (zettel-workspace-test-settings--with
    (should-not (zettel-workspace-settings--check-free 'zettel-workspace-test-settings--map "C-c x y" 'c))))

(ert-deftest zettel-workspace-test-settings-check-free-takes-over-when-told ()
  "A key running another command is taken when the user agrees."
  (zettel-workspace-test-settings--with
    (define-key zettel-workspace-test-settings--map (kbd "C-c x") #'zettel-workspace-test-settings--b)
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
      (should-not (zettel-workspace-settings--check-free 'zettel-workspace-test-settings--map "C-c x"
                                                   #'zettel-workspace-test-settings--a)))))

(ert-deftest zettel-workspace-test-settings-check-free-keeps-it-when-refused ()
  "A key running another command stays when the user declines."
  (zettel-workspace-test-settings--with
    (define-key zettel-workspace-test-settings--map (kbd "C-c x") #'zettel-workspace-test-settings--b)
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
      (should (equal (cadr (should-error (zettel-workspace-settings--check-free
                                          'zettel-workspace-test-settings--map "C-c x" #'zettel-workspace-test-settings--a)
                                         :type 'user-error))
                     "C-c x keeps running zettel-workspace-test-settings--b")))))

(ert-deftest zettel-workspace-test-settings-check-free-refuses-a-prefix ()
  "A key that is a prefix of other keys cannot be bound."
  (zettel-workspace-test-settings--with
    (define-key zettel-workspace-test-settings--map (kbd "C-c x y") #'zettel-workspace-test-settings--b)
    (should (equal (cadr (should-error (zettel-workspace-settings--check-free 'zettel-workspace-test-settings--map "C-c x" 'c)
                                       :type 'user-error))
                   "C-c x is a prefix of other keys"))))

(ert-deftest zettel-workspace-test-settings-check-free-refuses-extending-a-key ()
  "A key that extends a key bound to a command cannot be bound."
  (zettel-workspace-test-settings--with
    (define-key zettel-workspace-test-settings--map (kbd "C-c x") #'zettel-workspace-test-settings--b)
    (should (equal (cadr (should-error (zettel-workspace-settings--check-free 'zettel-workspace-test-settings--map "C-c x y" 'c)
                                       :type 'user-error))
                   "C-c x y starts with a key that is not a prefix"))))

;;;; ---- The page ----

(defun zettel-workspace-test-settings--page ()
  "Draw the page and return its text."
  (zettel-workspace-settings--redraw)
  (with-current-buffer (zettel-workspace-settings--buffer)
    (buffer-substring-no-properties (point-min) (point-max))))

(defmacro zettel-workspace-test-settings--with-page (&rest body)
  "Run BODY in `zettel-workspace-test-settings--with', the page's buffer fresh."
  (declare (indent 0))
  `(zettel-workspace-test-settings--with
     (unwind-protect (progn ,@body)
       (when (get-buffer "*learn settings*") (kill-buffer "*learn settings*")))))

(ert-deftest zettel-workspace-test-settings-page-shows-groups-and-shut-sections ()
  "The page shows each group, and each section shut with its count."
  (zettel-workspace-test-settings--with-page
    (let ((page (zettel-workspace-test-settings--page)))
      (should (string-match-p "^  Settings\n" page))
      (should (string-match-p "\n  G\n \n  ▸  Topic one 2 commands  \n" page))
      (should-not (string-match-p "Does a\\." page)))))

(ert-deftest zettel-workspace-test-settings-page-open-section-shows-rows ()
  "An open section shows each command's keys, its add button and its variables."
  (zettel-workspace-test-settings--with-page
    (define-key zettel-workspace-test-settings--map (kbd "C-c a") #'zettel-workspace-test-settings--a)
    (define-key zettel-workspace-test-settings--map (kbd "C-c b") #'zettel-workspace-test-settings--b)
    (zettel-workspace-settings-toggle 't1)
    (let ((page (zettel-workspace-test-settings--page)))
      (should (string-match-p "▾  Topic one" page))
      (should (string-match-p "  \\+   C-c a  Does a\\." page))
      (should (string-match-p "↳ zettel-workspace-send-prefix  \"prefix: \"  edit" page)))))

(ert-deftest zettel-workspace-test-settings-page-marks-a-changed-command ()
  "A changed command shows changed and a reset button; its section counts it."
  (zettel-workspace-test-settings--with-page
    (define-key zettel-workspace-test-settings--map (kbd "C-c a") #'zettel-workspace-test-settings--a)
    (zettel-workspace-settings--set-key 'zettel-workspace-test-settings--map "C-c z" #'zettel-workspace-test-settings--a)
    (zettel-workspace-settings-toggle 't1)
    (let ((page (zettel-workspace-test-settings--page)))
      (should (string-match-p "2 commands · 1 changed" page))
      (should (string-match-p "Does a\\.  ● changed  reset" page)))))

(ert-deftest zettel-workspace-test-settings-toggle-opens-then-shuts ()
  "Toggling a section opens it, and toggling again shuts it."
  (zettel-workspace-test-settings--with-page
    (define-key zettel-workspace-test-settings--map (kbd "C-c a") #'zettel-workspace-test-settings--a)
    (define-key zettel-workspace-test-settings--map (kbd "C-c b") #'zettel-workspace-test-settings--b)
    (zettel-workspace-settings-toggle 't1)
    (should (string-match-p "Does a\\." (zettel-workspace-test-settings--page)))
    (zettel-workspace-settings-toggle 't1)
    (should-not (string-match-p "Does a\\." (zettel-workspace-test-settings--page)))))

(ert-deftest zettel-workspace-test-settings-toggle-section-off-a-heading-is-a-user-error ()
  "TAB away from a section heading says so."
  (zettel-workspace-test-settings--with-page
    (with-current-buffer (zettel-workspace-settings--buffer)
      (zettel-workspace-settings--redraw)
      (goto-char (point-min))
      (should (equal (cadr (should-error (zettel-workspace-settings-toggle-section) :type 'user-error))
                     "Not on a section heading")))))

(ert-deftest zettel-workspace-test-settings-toggle-section-on-a-heading-opens-it ()
  "TAB on a section heading opens it."
  (zettel-workspace-test-settings--with-page
    (with-current-buffer (zettel-workspace-settings--buffer)
      (zettel-workspace-settings--redraw)
      (goto-char (point-min))
      (search-forward "Topic one")
      (goto-char (match-beginning 0))
      (zettel-workspace-settings-toggle-section)
      (should (memq 't1 zettel-workspace-settings--open)))))

(ert-deftest zettel-workspace-test-settings-show-pops-the-page ()
  "The Settings command hands the page to the shared popup."
  (zettel-workspace-test-settings--with-page
    (zettel-workspace-test--recording-popups
      (zettel-workspace-settings)
      (should (equal (mapcar #'buffer-name zettel-workspace-test--popups-shown) '("*learn settings*"))))))

(ert-deftest zettel-workspace-test-settings-keycap-names-its-mode-as-the-help-does ()
  "A keycap's mode note is the help's own state label, so the two read alike."
  (dolist (state '(nil "normal" "insert"))
    (let ((keycap (substring-no-properties
                   (zettel-workspace-settings--keycap 'c (list "K" (list :description "K" :state state)) '(:id x))))
          (label (zettel-workspace--input-help-state-label (list state))))
      (should (equal keycap (if label (concat " K  " label) " K "))))))

(ert-deftest zettel-workspace-test-settings-page-shows-one-keycap-per-key ()
  "A key bound in several modes is one keycap, unannotated when in both."
  (zettel-workspace-test-settings--with-page
    (define-key zettel-workspace-test-settings--map (kbd "C-c a") #'zettel-workspace-test-settings--a)
    (define-key zettel-workspace-test-settings--map (vconcat [normal-state] (kbd "C-c a")) #'zettel-workspace-test-settings--a)
    (define-key zettel-workspace-test-settings--map (vconcat [insert-state] (kbd "C-c a")) #'zettel-workspace-test-settings--a)
    (define-key zettel-workspace-test-settings--map (kbd "C-c b") #'zettel-workspace-test-settings--b)
    (zettel-workspace-settings-toggle 't1)
    (let ((page (zettel-workspace-test-settings--page)))
      (should (string-match-p "  \\+   C-c a  Does a\\." page)))))

(ert-deftest zettel-workspace-test-settings-edit-key-remove-takes-it-from-every-place ()
  "Removing a key bound in several modes unbinds it in each of them."
  (zettel-workspace-test-settings--with-page
    (define-key zettel-workspace-test-settings--map (kbd "C-c a") #'zettel-workspace-test-settings--a)
    (define-key zettel-workspace-test-settings--map (vconcat [normal-state] (kbd "C-c a")) #'zettel-workspace-test-settings--a)
    (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?r "remove"))))
      (zettel-workspace-settings-edit-key
       zettel-workspace-test-settings--topic #'zettel-workspace-test-settings--a
       (list "C-c a"
             (list :description "C-c a" :keymap 'zettel-workspace-test-settings--map :vector (kbd "C-c a"))
             (list :description "C-c a" :state "normal" :keymap 'zettel-workspace-test-settings--map
                   :vector (vconcat [normal-state] (kbd "C-c a"))))))
    (should-not (lookup-key zettel-workspace-test-settings--map (kbd "C-c a")))
    (should-not (lookup-key zettel-workspace-test-settings--map (vconcat [normal-state] (kbd "C-c a"))))
    (should (= (length zettel-workspace-settings-overrides) 2))))

(ert-deftest zettel-workspace-test-settings-add-button-leads-every-row ()
  "Every row starts with its add button, so the buttons share one column."
  (zettel-workspace-test-settings--with-page
    (define-key zettel-workspace-test-settings--map (kbd "C-c a") #'zettel-workspace-test-settings--a)
    (define-key zettel-workspace-test-settings--map (kbd "C-c long b") #'zettel-workspace-test-settings--b)
    (zettel-workspace-settings-toggle 't1)
    (let ((columns nil))
      (with-current-buffer (zettel-workspace-settings--buffer)
        (goto-char (point-min))
        (while (re-search-forward "^ *\\+ " nil t)
          (push (- (match-end 0) 2 (line-beginning-position)) columns)))
      (should (= (length columns) 2))
      (should (apply #'= columns)))))

(ert-deftest zettel-workspace-test-settings-page-wears-the-webapp-ground ()
  "The page's ground and text are the webapp's dark sidebar and ink."
  (zettel-workspace-test-settings--with-page
    (with-current-buffer (zettel-workspace-settings--buffer)
      (should (member '(:background "#1d1a16") (cdr (assq 'default face-remapping-alist))))
      (should (member '(:foreground "#f1efe9") (cdr (assq 'default face-remapping-alist)))))))

(ert-deftest zettel-workspace-test-settings-colors-are-the-webapp-tokens ()
  "The page's colors are the webapp dark theme's, pinned by styles.test.ts too."
  (should (equal zettel-workspace-settings--colors
                 '((ground . "#1d1a16") (band . "#262626") (card . "#2c2c2c") (border . "#2a2a2a")
                   (keycap-edge . "#3a3a38") (text . "#f1efe9") (muted . "#898782") (accent . "#6498da")))))

(ert-deftest zettel-workspace-test-settings-color-unknown-name-is-fatal ()
  "Asking for a color the page does not have signals, naming it."
  (zettel-workspace-test-settings--with
    (should-error (zettel-workspace-settings--color 'nope))
    (should (equal zettel-workspace-test-settings--fatals '("elisp.settings.color: unknown name=nope")))))

(ert-deftest zettel-workspace-test-settings-open-heading-is-a-lifted-band ()
  "An open section's heading wears the card band, a shut one the quieter band."
  (should (eq (get-text-property 0 'face (zettel-workspace-settings--heading zettel-workspace-test-settings--topic t))
              'zettel-workspace-settings-section-open))
  (should (eq (get-text-property 0 'face (zettel-workspace-settings--heading zettel-workspace-test-settings--topic nil))
              'zettel-workspace-settings-section)))

;;;; ---- The page's commands ----

(ert-deftest zettel-workspace-test-settings-add-key-binds-and-saves ()
  "Adding a key binds the entered keys where the section binds, and saves."
  (zettel-workspace-test-settings--with-page
    (cl-letf (((symbol-function 'read-key) (zettel-workspace-test-settings--keys ?\C-c ?q 'escape))
              ((symbol-function 'completing-read) (lambda (&rest _) "every mode")))
      (zettel-workspace-settings-add-key zettel-workspace-test-settings--topic #'zettel-workspace-test-settings--a))
    (should (eq (lookup-key zettel-workspace-test-settings--map (kbd "C-c q")) #'zettel-workspace-test-settings--a))
    (should (equal (plist-get (zettel-workspace-settings--read) :keybindings)
                   '((:keymap zettel-workspace-test-settings--map :key "C-c q"
                      :command zettel-workspace-test-settings--a :was nil))))))

(ert-deftest zettel-workspace-test-settings-edit-key-remove ()
  "Removing a key unbinds it where it was bound."
  (zettel-workspace-test-settings--with-page
    (define-key zettel-workspace-test-settings--map (kbd "C-c a") #'zettel-workspace-test-settings--a)
    (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?r "remove"))))
      (zettel-workspace-settings-edit-key zettel-workspace-test-settings--topic #'zettel-workspace-test-settings--a
                                    (list "C-c a" (list :description "C-c a" :keymap 'zettel-workspace-test-settings--map
                                                         :vector (kbd "C-c a")))))
    (should-not (lookup-key zettel-workspace-test-settings--map (kbd "C-c a")))
    (should (equal zettel-workspace-settings-overrides
                   '((:keymap zettel-workspace-test-settings--map :key "C-c a"
                      :command nil :was zettel-workspace-test-settings--a))))))

(ert-deftest zettel-workspace-test-settings-edit-key-change ()
  "Changing a key unbinds the old one and binds the entered one."
  (zettel-workspace-test-settings--with-page
    (define-key zettel-workspace-test-settings--map (kbd "C-c a") #'zettel-workspace-test-settings--a)
    (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?c "change")))
              ((symbol-function 'read-key) (zettel-workspace-test-settings--keys ?\C-c ?n 'escape))
              ((symbol-function 'completing-read) (lambda (&rest _) "every mode")))
      (zettel-workspace-settings-edit-key zettel-workspace-test-settings--topic #'zettel-workspace-test-settings--a
                                    (list "C-c a" (list :description "C-c a" :keymap 'zettel-workspace-test-settings--map
                                                         :vector (kbd "C-c a")))))
    (should-not (lookup-key zettel-workspace-test-settings--map (kbd "C-c a")))
    (should (eq (lookup-key zettel-workspace-test-settings--map (kbd "C-c n")) #'zettel-workspace-test-settings--a))))

(ert-deftest zettel-workspace-test-settings-edit-key-change-refused-changes-nothing ()
  "A change whose new key is refused leaves the old key as it was."
  (zettel-workspace-test-settings--with-page
    (define-key zettel-workspace-test-settings--map (kbd "C-c a") #'zettel-workspace-test-settings--a)
    (define-key zettel-workspace-test-settings--map (kbd "C-c b") #'zettel-workspace-test-settings--b)
    (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?c "change")))
              ((symbol-function 'read-key) (zettel-workspace-test-settings--keys ?\C-c ?b 'escape))
              ((symbol-function 'completing-read) (lambda (&rest _) "every mode"))
              ((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
      (should-error (zettel-workspace-settings-edit-key
                     zettel-workspace-test-settings--topic #'zettel-workspace-test-settings--a
                     (list "C-c a" (list :description "C-c a" :keymap 'zettel-workspace-test-settings--map
                                         :vector (kbd "C-c a"))))
                    :type 'user-error))
    (should (eq (lookup-key zettel-workspace-test-settings--map (kbd "C-c a")) #'zettel-workspace-test-settings--a))
    (should-not zettel-workspace-settings-overrides)))

(ert-deftest zettel-workspace-test-settings-edit-variable-reads-and-saves ()
  "Editing a variable reads its new value and saves it."
  (zettel-workspace-test-settings--with-page
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "typed: ")))
      (zettel-workspace-settings-edit-variable 'zettel-workspace-send-prefix))
    (should (equal zettel-workspace-send-prefix "typed: "))
    (should (equal (plist-get (zettel-workspace-settings--read) :variables) '((zettel-workspace-send-prefix . "typed: "))))))

;;;; ---- The mode ----

(ert-deftest zettel-workspace-test-settings-mode-map-binds-tab-and-g ()
  "TAB folds the section at point and g draws the page again."
  (should (eq (lookup-key zettel-workspace-settings-mode-map (kbd "TAB")) #'zettel-workspace-settings-toggle-section))
  (should (eq (lookup-key zettel-workspace-settings-mode-map (kbd "g")) #'zettel-workspace-settings-refresh)))

(ert-deftest zettel-workspace-test-settings-mode-closes-when-left ()
  "The page's mode watches its window's selection, to close when it is left."
  (with-temp-buffer
    (zettel-workspace-settings-mode)
    (should (memq #'zettel-workspace-settings--close-when-left window-selection-change-functions))))

(defmacro zettel-workspace-test-settings--leaving (selected-buffer &rest body)
  "Run BODY with another live window selected, showing SELECTED-BUFFER.
`delete-window' is recorded into `deleted' rather than performed."
  (declare (indent 1))
  `(let ((deleted nil)
         (buffer ,selected-buffer))
     (cl-letf (((symbol-function 'delete-window) (lambda (w) (push w deleted)))
               ((symbol-function 'window-live-p) (lambda (_w) t))
               ((symbol-function 'window-buffer) (lambda (_w) buffer)))
       ,@body)))

(ert-deftest zettel-workspace-test-settings-close-when-left-closes-on-another-window ()
  "Selecting another window closes the page's window, and logs it."
  (let (logged)
    (with-temp-buffer
      (zettel-workspace-test-settings--leaving (current-buffer)
        (cl-letf (((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logged)))
          (zettel-workspace-settings--close-when-left 'settings-window))
        (should (equal deleted '(settings-window)))))
    (should (string-match-p "elisp.settings.close-when-left: window=settings-window" (car logged)))))

(ert-deftest zettel-workspace-test-settings-close-when-left-stays-for-the-minibuffer ()
  "Selecting the minibuffer, to answer the page, keeps it open."
  (zettel-workspace-test-settings--leaving (window-buffer (minibuffer-window))
    (zettel-workspace-settings--close-when-left 'settings-window)
    (should-not deleted)))

(ert-deftest zettel-workspace-test-settings-close-when-left-stays-while-selected ()
  "The page's own window being selected keeps it open."
  (let (deleted)
    (cl-letf (((symbol-function 'delete-window) (lambda (w) (push w deleted))))
      (zettel-workspace-settings--close-when-left (selected-window)))
    (should-not deleted)))

(ert-deftest zettel-workspace-test-settings-mode-map-closes-on-q-and-escape ()
  "q and ESC close the Settings popup."
  (should (eq (lookup-key zettel-workspace-settings-mode-map (kbd "q")) #'zettel-workspace-popup-quit))
  (should (eq (lookup-key zettel-workspace-settings-mode-map (kbd "<escape>")) #'zettel-workspace-popup-quit)))

(provide 'test-settings)

;;; test-settings.el ends here
