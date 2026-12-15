;;; test-kill-ring-picker.el --- ERT tests for kill-ring-picker.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   AGENT_REPL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-kill-ring-picker.el -f ert-run-tests-batch-and-exit
;;
;; The completion read is stubbed per test (`completing-read' answers a
;; scripted candidate), so no case waits on a minibuffer.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

(defvar agent-repl-test-kill--errors nil "Error records, oldest first.")
(defvar agent-repl-test-kill--tables nil "Tables `completing-read' was handed.")

(defun agent-repl-test-kill--image (path)
  "Return a one-character kill carrying an image record for PATH."
  (agent-repl--image-marker path "image/png"))

(defmacro agent-repl-test-kill--with (kills choose &rest body)
  "Run BODY in a composer with `kill-ring' KILLS, picking the candidate CHOOSE.
CHOOSE is a function of the candidate list answering the pick."
  (declare (indent 2))
  `(let* ((kill-ring ,kills)
          (agent-repl-test-kill--errors nil)
          (agent-repl-test-kill--tables nil)
          (buf (generate-new-buffer " *agent-repl-test-kill*")))
     (unwind-protect
         (with-current-buffer buf
           (setq-local agent-repl--owning-workspace "ws-one")
           (agent-repl-input-mode)
           (cl-letf (((symbol-function 'agent-repl--emit-error)
                      (lambda (_ws fmt &rest args)
                        (setq agent-repl-test-kill--errors
                              (append agent-repl-test-kill--errors
                                      (list (agent-repl-log-site-render fmt args))))))
                     ((symbol-function 'display-images-p) (lambda (&rest _) nil))
                     ((symbol-function 'agent-repl--input-image-present-p)
                      (lambda (path) (not (string-match-p "gone" path))))
                     ((symbol-function 'completing-read)
                      (lambda (_prompt table &rest _)
                        (push table agent-repl-test-kill--tables)
                        (funcall ,choose (all-completions "" table)))))
             ,@body))
       (kill-buffer buf))))

;;;; ---- The entries ----

(ert-deftest agent-repl-kill-ring-entries-are-newest-first ()
  (agent-repl-test-kill--with '("new" "old") #'car
    (should (equal (mapcar (lambda (e) (plist-get e :candidate))
                           (agent-repl--kill-ring-entries))
                   '("new" "old")))))

(ert-deftest agent-repl-kill-ring-entries-are-capped-at-the-limit ()
  (let ((agent-repl-kill-ring-limit 50))
    (agent-repl-test-kill--with (mapcar #'number-to-string (number-sequence 1 80)) #'car
      (let ((entries (agent-repl--kill-ring-entries)))
        (should (= 50 (length entries)))
        (should (equal "50" (plist-get (car (last entries)) :candidate)))))))

(ert-deftest agent-repl-kill-ring-entries-skip-non-strings ()
  (agent-repl-test-kill--with (list 'oops "kept") #'car
    (should (equal '("kept") (mapcar (lambda (e) (plist-get e :candidate))
                                     (agent-repl--kill-ring-entries))))))

(ert-deftest agent-repl-kill-ring-entries-tell-equal-lines-apart ()
  (agent-repl-test-kill--with '("same" "same" "same") #'car
    (should (equal '("same" "same (2)" "same (3)")
                   (mapcar (lambda (e) (plist-get e :candidate))
                           (agent-repl--kill-ring-entries))))))

;;;; ---- The one-line text ----

(ert-deftest agent-repl-kill-ring-line-collapses-whitespace ()
  (should (equal "a b c" (agent-repl--kill-ring-line "  a\n\n b\t c \n"))))

(ert-deftest agent-repl-kill-ring-line-names-blank-text ()
  (should (equal "[blank]" (agent-repl--kill-ring-line " \n\t"))))

(ert-deftest agent-repl-kill-ring-line-cuts-a-long-kill-with-an-ellipsis ()
  (let ((line (agent-repl--kill-ring-line (make-string 200 ?x))))
    (should (= agent-repl--kill-ring-text-width (string-width line)))
    (should (string-suffix-p "…" line))))

(ert-deftest agent-repl-kill-ring-line-keeps-a-line-at-the-width-whole ()
  (let ((text (make-string agent-repl--kill-ring-text-width ?x)))
    (should (equal text (agent-repl--kill-ring-line text)))))

(ert-deftest agent-repl-kill-ring-line-names-an-image ()
  (let ((kill (concat "see " (agent-repl-test-kill--image "/tmp/a.png") " here")))
    (should (equal "see [image] here" (agent-repl--kill-ring-line kill)))))

;;;; ---- Images ----

(ert-deftest agent-repl-kill-ring-images-reads-every-marker-in-order ()
  (let ((kill (concat (agent-repl-test-kill--image "/tmp/a.png") "x"
                      (agent-repl-test-kill--image "/tmp/b.png"))))
    (should (equal '("/tmp/a.png" "/tmp/b.png")
                   (mapcar (lambda (i) (plist-get i :path))
                           (agent-repl--kill-ring-images kill))))))

(ert-deftest agent-repl-kill-ring-images-is-empty-for-plain-text ()
  (should (null (agent-repl--kill-ring-images "plain"))))

(ert-deftest agent-repl-kill-ring-prefix-is-blank-for-text ()
  (agent-repl-test-kill--with '("t") #'car
    (should (equal "  " (agent-repl--kill-ring-prefix (car (agent-repl--kill-ring-entries)))))))

(ert-deftest agent-repl-kill-ring-prefix-is-a-text-high-thumbnail-for-an-image ()
  (agent-repl-test-kill--with (list (agent-repl-test-kill--image "/tmp/a.png")) #'car
    (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
              ((symbol-function 'frame-char-height) (lambda (&rest _) 17))
              ((symbol-function 'create-image)
               (lambda (&rest args) (cons 'fake-image args))))
      (let* ((prefix (agent-repl--kill-ring-prefix (car (agent-repl--kill-ring-entries))))
             (image (get-text-property 0 'display prefix)))
        (should (eq 'fake-image (car image)))
        (should (equal "/tmp/a.png" (cadr image)))
        (should (= 17 (plist-get (nthcdr 4 image) :height)))))))

(ert-deftest agent-repl-kill-ring-prefix-marks-a-missing-image-file ()
  (agent-repl-test-kill--with (list (agent-repl-test-kill--image "/tmp/gone.png")) #'car
    (should (string-prefix-p agent-repl--kill-ring-missing-mark
                             (agent-repl--kill-ring-prefix (car (agent-repl--kill-ring-entries)))))))

(ert-deftest agent-repl-kill-ring-prefix-is-blank-where-images-cannot-draw ()
  (agent-repl-test-kill--with (list (agent-repl-test-kill--image "/tmp/a.png")) #'car
    (should (equal "  " (agent-repl--kill-ring-prefix (car (agent-repl--kill-ring-entries)))))))

;;;; ---- The table ----

(ert-deftest agent-repl-kill-ring-table-states-affixation-and-keeps-order ()
  (agent-repl-test-kill--with '("b" "a") #'car
    (let* ((table (agent-repl--kill-ring-table (agent-repl--kill-ring-entries)))
           (metadata (funcall table "" nil 'metadata)))
      (should (functionp (cdr (assq 'affixation-function (cdr metadata)))))
      (should (eq 'identity (cdr (assq 'display-sort-function (cdr metadata)))))
      (should (equal '("b" "a") (all-completions "" table))))))

(ert-deftest agent-repl-kill-ring-affixation-annotates-with-the-size ()
  (agent-repl-test-kill--with '("one\ntwo") #'car
    (let* ((entries (agent-repl--kill-ring-entries))
           (row (car (funcall (agent-repl--kill-ring-affixation entries) '("one two")))))
      (should (equal "one two" (car row)))
      (should (string-match-p "2 lines, 7 chars" (nth 2 row))))))

;;;; ---- Pasting ----

(ert-deftest agent-repl-kill-ring-paste-inserts-the-chosen-kill-at-point ()
  (agent-repl-test-kill--with '("new" "old") (lambda (c) (car (last c)))
    (agent-repl-kill-ring-paste)
    (should (equal "old" (buffer-string)))))

(ert-deftest agent-repl-kill-ring-paste-brings-an-image-back-as-an-image ()
  (agent-repl-test-kill--with (list (agent-repl-test-kill--image "/tmp/a.png")) #'car
    (agent-repl-kill-ring-paste)
    (should (equal '("/tmp/a.png")
                   (mapcar (lambda (i) (plist-get i :path))
                           (agent-repl--kill-ring-images (buffer-string)))))))

(ert-deftest agent-repl-kill-ring-paste-leaves-the-kill-ring-unchanged ()
  (agent-repl-test-kill--with '("a" "b") #'car
    (agent-repl-kill-ring-paste)
    (should (equal '("a" "b") kill-ring))))

(ert-deftest agent-repl-kill-ring-paste-on-an-empty-ring-is-a-logged-user-error ()
  (agent-repl-test-kill--with nil #'car
    (should-error (agent-repl-kill-ring-paste) :type 'user-error)
    (should (null agent-repl-test-kill--tables))
    (should (equal "" (buffer-string)))
    (should (= 1 (length agent-repl-test-kill--errors)))
    (should (string-match-p "kill ring is empty ws=ws-one"
                            (car agent-repl-test-kill--errors)))))

(ert-deftest agent-repl-kill-ring-paste-quit-leaves-the-buffer-alone ()
  (agent-repl-test-kill--with '("a") (lambda (_) (signal 'quit nil))
    (should (eq 'quit (condition-case err (agent-repl-kill-ring-paste) (quit (car err)))))
    (should (equal "" (buffer-string)))))

(ert-deftest agent-repl-kill-ring-paste-leaves-m-p-and-m-capital-p-unassigned ()
  (dolist (key '("M-p" "M-P"))
    (should-not (eq 'agent-repl-kill-ring-paste
                    (lookup-key agent-repl-input-mode-map (kbd key))))))

(provide 'test-kill-ring-picker)

;;; test-kill-ring-picker.el ends here
