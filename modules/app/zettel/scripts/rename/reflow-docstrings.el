;;; reflow-docstrings.el --- rewrap docstring lines the rename made too wide -*- lexical-binding: t; -*-

;;; Commentary:

;; The rename lengthens every elisp name (`agent-repl-' to
;; `zettel-workspace-'), which pushes some docstring lines past the byte
;; compiler's 80 columns.  This rewraps those lines, and only those: a
;; docstring with no line over the limit is left byte for byte as it was.
;;
;; Usage: emacs -batch -Q -l reflow-docstrings.el -f zettel-rename-reflow-files FILE...
;;
;; A line is broken at its last space at or before the limit.  A line with no
;; such space is left as it is and named on stderr.

;;; Code:

(defconst zettel-rename-reflow-limit 80
  "The widest a docstring line may be, the byte compiler's own limit.")

(defconst zettel-rename-reflow--doc-index
  '((defun . 3) (defmacro . 3) (defsubst . 3) (cl-defun . 3) (cl-defmacro . 3)
    (cl-defsubst . 3) (ert-deftest . 3) (define-inline . 3) (cl-defgeneric . 3)
    (defvar . 3) (defconst . 3) (defcustom . 3) (defvar-local . 3)
    (defface . 3) (defgroup . 3) (define-minor-mode . 2)
    (define-globalized-minor-mode . nil) (define-derived-mode . 4)
    (define-error . nil))
  "Where each defining form holds its docstring, as an element index.")

(defun zettel-rename-reflow-line (line limit)
  "Break LINE into lines no wider than LIMIT, at spaces.
Answer the list of lines.  A stretch with no space to break at stays whole."
  (let ((lines nil))
    (while (> (string-width line) limit)
      (let ((at (let ((i (min limit (1- (length line)))) (found nil))
                  (while (and (> i 0) (not found))
                    (if (eq (aref line i) ?\s) (setq found i) (setq i (1- i))))
                  found)))
        (if (null at)
            (progn (push line lines) (setq line ""))
          (push (substring line 0 at) lines)
          (setq line (string-trim-left (substring line at))))))
    (unless (and (string-empty-p line) lines) (push line lines))
    (nreverse lines)))

(defun zettel-rename-reflow-text (text limit)
  "Rewrap every line of TEXT wider than LIMIT.  Answer the new text."
  (mapconcat (lambda (line)
               (if (> (string-width line) limit)
                   (string-join (zettel-rename-reflow-line line limit) "\n")
                 line))
             (split-string text "\n") "\n"))

(defun zettel-rename-reflow--print (text)
  "Answer TEXT as elisp source for a string, its newlines kept literal."
  (concat "\"" (replace-regexp-in-string "[\\\\\"]" (lambda (c) (concat "\\" c)) text t t) "\""))

(defun zettel-rename-reflow--docstring-bounds ()
  "Answer the bounds of the docstring of the top-level form at point, or nil.
Point is at the form's opening parenthesis."
  (save-excursion
    (let* ((start (point))
           (head (progn (forward-char 1) (ignore-errors (read (current-buffer)))))
           (index (alist-get head zettel-rename-reflow--doc-index)))
      (when index
        (goto-char (1+ start))
        (condition-case nil
            (progn
              (forward-sexp index)
              (skip-chars-forward " \t\n")
              (when (eq (char-after) ?\")
                (let ((from (point)))
                  (forward-sexp 1)
                  (cons from (point)))))
          (scan-error nil))))))

(defun zettel-rename-reflow-buffer ()
  "Rewrap the too-wide docstring lines of the current buffer.
Answer how many docstrings changed."
  (let ((changed 0))
    (goto-char (point-min))
    (while (re-search-forward "^(" nil t)
      (goto-char (match-beginning 0))
      (let ((bounds (zettel-rename-reflow--docstring-bounds))
            (form-start (point)))
        (when bounds
          (let* ((source (buffer-substring-no-properties (car bounds) (cdr bounds)))
                 (text (car (read-from-string source)))
                 (rewrapped (zettel-rename-reflow-text text zettel-rename-reflow-limit)))
            (unless (string= text rewrapped)
              (goto-char (car bounds))
              (delete-region (car bounds) (cdr bounds))
              (insert (zettel-rename-reflow--print rewrapped))
              (setq changed (1+ changed)))
            (dolist (line (split-string rewrapped "\n"))
              (when (> (string-width line) zettel-rename-reflow-limit)
                (message "reflow-docstrings: %s: a docstring line has no space to break at: %s"
                         (or buffer-file-name "buffer") line)))))
        (goto-char form-start)
        (condition-case nil (forward-sexp 1) (scan-error (forward-line 1)))))
    changed))

(defun zettel-rename-reflow-files ()
  "Rewrap the docstrings of every file named on the command line."
  (let ((total 0))
    (dolist (file command-line-args-left)
      (with-temp-buffer
        (insert-file-contents file)
        (emacs-lisp-mode)
        (setq buffer-file-name file)
        (let ((changed (zettel-rename-reflow-buffer)))
          (setq buffer-file-name nil)
          (when (> changed 0)
            (setq total (+ total changed))
            (let ((coding-system-for-write 'utf-8-unix))
              (write-region (point-min) (point-max) file nil 'silent))))))
    (setq command-line-args-left nil)
    (message "reflow-docstrings: %d docstrings rewrapped" total)))

(provide 'reflow-docstrings)
;;; reflow-docstrings.el ends here
