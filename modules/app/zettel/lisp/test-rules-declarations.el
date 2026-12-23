;;; test-rules-declarations.el --- every declare-function names something real -*- lexical-binding: t; -*-

;;; Commentary:

;; A `declare-function' is a PROMISE to the byte compiler: this symbol is
;; defined somewhere the compiler cannot see, so do not warn about the call.
;; The compiler takes the promise at face value and never checks it, which
;; makes a broken promise invisible to `bin/byte-compile.sh' — the gate that
;; would otherwise catch a call to a symbol nothing defines.
;;
;; That is not hypothetical here.  79faac1c7 deleted `frontend-client.el' and
;; left five declares behind naming its functions, three of them wired into
;; the gui frontend registry.  Each was a void function at the moment a user
;; reached it, and the whole module byte-compiled clean throughout.
;;
;; So this suite audits the promises.  It scans EVERY `lisp/*.el' file for
;; `declare-function' forms and, for those naming one of OUR OWN symbols,
;; requires the symbol to be defined once the module is loaded.  Declares for
;; third-party and built-in functions (`xwidget-get', `evil-define-key*',
;; `magit-toplevel') are out of scope on purpose: they are promises about
;; packages that legitimately are not in this tree, and a batch Emacs has no
;; standing to adjudicate them.
;;
;; Run with:
;;   emacs -batch -Q -l ert -l test-rules-declarations.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

(require 'cl-lib)
(require 'subr-x)
(require 'seq)

(defconst zettel-workspace-test-declarations--optional
  '(zettel-workspace--sidebar-push)
  "Our own symbols a source may declare WITHOUT this tree defining them.

Exactly one kind of entry belongs here: a declare for an OPTIONAL
integration whose module is not part of this tree, where every call site
guards on `fboundp\=' and has a defined behavior for the absent case.
`zettel-workspace--sidebar-push\=' is that: sidebar.el is not in `lisp/\=', and
`zettel-workspace--ws-repaint-sidebar\=' logs \"sidebar not loaded\" and returns
rather than calling it.

An entry here is a claim about a guard, so adding one means pointing at
the guard.  A declare that is merely stale is a defect, not an entry.")

(defconst zettel-workspace-test-declarations--own-prefixes '("zettel")
  "Prefixes marking a symbol this tree is responsible for defining.
Everything else a `declare-function' names belongs to Emacs itself or to a
package the module depends on, and is not this suite's business.")

(defun zettel-workspace-test-declarations--own-symbol-p (symbol)
  "Non-nil when SYMBOL is one this tree is responsible for defining."
  (let ((name (symbol-name symbol)))
    (cl-some (lambda (prefix) (string-prefix-p prefix name))
             zettel-workspace-test-declarations--own-prefixes)))

(defun zettel-workspace-test-declarations--in-file (file)
  "Return `(SYMBOL . FILE)' for every `declare-function' form in FILE.
Suites are out of scope (`zettel-workspace-test--module-sources'), and not for
convenience: a suite declares its own batch-only helpers
(`zettel-workspace-itest--script' lives in test-integration-helpers.el, which
only
the integration suites load), so `fboundp' under THIS suite='s load would
call a perfectly-good declare broken.  A source, by contrast, is loaded in
full by test-helpers.el, which is what makes `fboundp' the whole answer."
  (let ((found nil))
    (dolist (form (zettel-workspace-test--file-forms file))
      (when (and (consp form) (eq (car form) 'declare-function)
                 (symbolp (cadr form)))
        (push (cons (cadr form) (file-name-nondirectory file)) found)))
    (nreverse found)))

(defun zettel-workspace-test-declarations--all ()
  "Return `(SYMBOL . FILE)' for every `declare-function' in `lisp/'."
  (mapcan #'zettel-workspace-test-declarations--in-file
          (zettel-workspace-test--module-sources)))

(ert-deftest zettel-workspace-test-declarations-scan-finds-the-declares ()
  "The scan reads real forms out of the tree, so an empty result is a bug.
Every other assertion here is a `should-not' over the scan's output: a
scan that silently found nothing would pass them all while auditing
nothing at all."
  ;; Act
  (let ((declares (zettel-workspace-test-declarations--all)))
    ;; Assert
    (should (> (length declares) 50))))

(ert-deftest zettel-workspace-test-declarations-name-defined-functions ()
  "No `declare-function' promises a symbol of ours that nothing defines.
The byte compiler takes every such promise on trust, so a declare left
behind by a deleted file compiles clean and dies at the call site.  The
module is fully loaded by `test-helpers.el', so `fboundp' is the whole
answer for our own symbols."
  ;; Arrange
  (let ((broken nil))
    ;; Act
    (pcase-dolist (`(,symbol . ,file) (zettel-workspace-test-declarations--all))
      (when (and (zettel-workspace-test-declarations--own-symbol-p symbol)
                 (not (memq symbol zettel-workspace-test-declarations--optional))
                 (not (fboundp symbol)))
        (push (format "%s (declared in %s)" symbol file) broken)))
    ;; Assert
    (should (equal (nreverse broken) nil))))

(ert-deftest zettel-workspace-test-declarations-exemptions-are-still-declared ()
  "Every exemption still names a declare that exists, so the list cannot rot.
An exemption outliving its `declare-function' is a standing permission for
a symbol nobody mentions any more — the audit would keep honoring it long
after the reason for it went away."
  ;; Arrange
  (let ((declared (mapcar #'car (zettel-workspace-test-declarations--all)))
        (stale nil))
    ;; Act
    (dolist (symbol zettel-workspace-test-declarations--optional)
      (unless (memq symbol declared)
        (push symbol stale)))
    ;; Assert
    (should (equal (nreverse stale) nil))))

;;;; ---- A composer send is never repeatable by evil's `.' ----

(defconst zettel-workspace-test-declarations--input-file
  (expand-file-name "input.el" (file-name-directory (or load-file-name buffer-file-name)))
  "The path of input.el, fixed when this suite loads.")

(defun zettel-workspace-test-declarations--send-source-defuns ()
  "Return every top-level `defun' form of input.el."
  (let ((file zettel-workspace-test-declarations--input-file))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (let (forms form)
        (condition-case nil
            (while (setq form (read (current-buffer)))
              (when (eq (car-safe form) 'defun) (push form forms)))
          (end-of-file nil))
        (nreverse forms)))))

(defun zettel-workspace-test-declarations--send-mentions-p (form symbols)
  "Return non-nil when FORM mentions any symbol of SYMBOLS."
  (cond ((symbolp form) (memq form symbols))
        ((consp form) (or (zettel-workspace-test-declarations--send-mentions-p (car form) symbols)
                          (zettel-workspace-test-declarations--send-mentions-p (cdr form) symbols)))))

(defun zettel-workspace-test-declarations--send-reaching-commands ()
  "Return the interactive defuns of input.el that reach `zettel-workspace--send'."
  (let ((reaching '(zettel-workspace--send))
        (defuns (zettel-workspace-test-declarations--send-source-defuns))
        (grew t))
    (while grew
      (setq grew nil)
      (dolist (form defuns)
        (unless (memq (cadr form) reaching)
          (when (zettel-workspace-test-declarations--send-mentions-p (nthcdr 3 form) reaching)
            (push (cadr form) reaching)
            (setq grew t)))))
    (seq-filter
     (lambda (name)
       (let ((form (seq-find (lambda (f) (eq (cadr f) name)) defuns)))
         (and form (assq 'interactive (nthcdr 3 form)))))
     reaching)))

(ert-deftest zettel-workspace-test-declarations-every-send-reaching-command-is-declared ()
  "Every interactive command reaching `zettel-workspace--send' is in the
abort-repeat list."
  (let ((reaching (zettel-workspace-test-declarations--send-reaching-commands)))
    (should reaching)
    (dolist (cmd reaching)
      (should (memq cmd zettel-workspace--input-send-commands)))))


(provide 'test-rules-declarations)

;;; test-rules-declarations.el ends here

