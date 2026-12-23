;;; test-reflow-docstrings.el --- tests for reflow-docstrings.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Usage: emacs -batch -Q -l reflow-docstrings.el -l test-reflow-docstrings.el \
;;              -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'reflow-docstrings)

(defun test-reflow--buffer (source)
  "Answer SOURCE after its docstrings are rewrapped, and how many changed."
  (with-temp-buffer
    (insert source)
    (emacs-lisp-mode)
    (let ((changed (zettel-rename-reflow-buffer)))
      (cons (buffer-string) changed))))

(ert-deftest reflow-line-within-the-limit-stays ()
  "A line at the limit is left whole."
  (should (equal (zettel-rename-reflow-line "aaa bbb" 7) '("aaa bbb"))))

(ert-deftest reflow-line-breaks-at-the-last-space-inside-the-limit ()
  "A line past the limit breaks at the last space the limit allows."
  (should (equal (zettel-rename-reflow-line "aaa bbb ccc" 8) '("aaa bbb" "ccc"))))

(ert-deftest reflow-line-with-no-space-stays-whole ()
  "A line with nowhere to break is answered as it was."
  (should (equal (zettel-rename-reflow-line "aaaaaaaaaa" 4) '("aaaaaaaaaa"))))

(ert-deftest reflow-buffer-rewraps-a-wide-docstring ()
  "A docstring line past 80 columns is broken, and counted."
  (let* ((word (make-string 45 ?a))
         (out (test-reflow--buffer (format "(defun f ()\n  \"%s %s.\"\n  nil)\n" word word))))
    (should (equal out (cons (format "(defun f ()\n  \"%s\n%s.\"\n  nil)\n" word word) 1)))))

(ert-deftest reflow-buffer-leaves-a-narrow-docstring-byte-for-byte ()
  "A docstring within the limit keeps its own escapes and line breaks."
  (let ((source "(defvar v nil\n  \"Says \\\"hi\\\" \\\\=`x'.\n\n  Indented.\")\n"))
    (should (equal (test-reflow--buffer source) (cons source 0)))))

(ert-deftest reflow-buffer-leaves-a-wide-string-that-is-no-docstring ()
  "A long value of a variable is no docstring, so it is left alone."
  (let ((source (format "(defvar v \"%s %s\")\n" (make-string 60 ?a) (make-string 60 ?b))))
    (should (equal (test-reflow--buffer source) (cons source 0)))))

(ert-deftest reflow-buffer-keeps-the-escapes-of-a-rewrapped-docstring ()
  "Quotes and backslashes survive a rewrap."
  (let* ((word (make-string 70 ?a))
         (out (car (test-reflow--buffer (format "(defun f ()\n  \"%s \\\"b\\\" and \\\\=`c'.\"\n  nil)\n" word)))))
    (should (equal (documentation (eval (car (read-from-string out)) t) t)
                   (format "%s \"b\" and\n\\=`c'." word)))))

(ert-deftest reflow-files-writes-only-a-changed-file ()
  "A file with nothing to rewrap is not written."
  (let ((file (make-temp-file "reflow" nil ".el" "(defvar v nil \"Short.\")\n")))
    (unwind-protect
        (progn
          (set-file-times file 0)
          (let ((command-line-args-left (list file))) (zettel-rename-reflow-files))
          (should (equal (float-time (file-attribute-modification-time (file-attributes file))) 0.0)))
      (delete-file file))))

(provide 'test-reflow-docstrings)
;;; test-reflow-docstrings.el ends here
