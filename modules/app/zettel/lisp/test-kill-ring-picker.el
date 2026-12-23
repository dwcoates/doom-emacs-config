;;; test-kill-ring-picker.el --- ERT tests for kill-ring-picker.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-kill-ring-picker.el -f ert-run-tests-batch-and-exit
;;
;; The completion read is stubbed per test (`completing-read' answers a
;; scripted candidate), so no case waits on a minibuffer.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

(defvar zettel-workspace-test-kill--errors nil "Error records, oldest first.")
(defvar zettel-workspace-test-kill--tables nil "Tables `completing-read' was handed.")

(defun zettel-workspace-test-kill--image (path)
  "Return a one-character kill carrying an image record for PATH."
  (zettel-workspace--image-marker path "image/png"))

(defmacro zettel-workspace-test-kill--with (kills choose &rest body)
  "Run BODY in a composer with `kill-ring' KILLS, picking the candidate CHOOSE.
CHOOSE is a function of the candidate list answering the pick."
  (declare (indent 2))
  `(let* ((kill-ring ,kills)
          (zettel-workspace-test-kill--errors nil)
          (zettel-workspace-test-kill--tables nil)
          (buf (generate-new-buffer " *zettel-workspace-test-kill*")))
     (unwind-protect
         (with-current-buffer buf
           (setq-local zettel-workspace--owning-workspace "ws-one")
           (zettel-workspace-input-mode)
           (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                      (lambda (_ws fmt &rest args)
                        (setq zettel-workspace-test-kill--errors
                              (append zettel-workspace-test-kill--errors
                                      (list (zettel-workspace-log-site-render fmt args))))))
                     ((symbol-function 'display-images-p) (lambda (&rest _) nil))
                     ((symbol-function 'zettel-workspace--input-image-present-p)
                      (lambda (path) (not (string-match-p "gone" path))))
                     ((symbol-function 'completing-read)
                      (lambda (_prompt table &rest _)
                        (push table zettel-workspace-test-kill--tables)
                        (funcall ,choose (all-completions "" table)))))
             ,@body))
       (kill-buffer buf))))

;;;; ---- The entries ----

(ert-deftest zettel-workspace-kill-ring-entries-are-newest-first ()
  (zettel-workspace-test-kill--with '("new" "old") #'car
    (should (equal (mapcar (lambda (e) (plist-get e :candidate))
                           (zettel-workspace--kill-ring-entries))
                   '("new" "old")))))

(ert-deftest zettel-workspace-kill-ring-entries-are-capped-at-the-limit ()
  (let ((zettel-workspace-kill-ring-limit 50))
    (zettel-workspace-test-kill--with (mapcar #'number-to-string (number-sequence 1 80)) #'car
      (let ((entries (zettel-workspace--kill-ring-entries)))
        (should (= 50 (length entries)))
        (should (equal "50" (plist-get (car (last entries)) :candidate)))))))

(ert-deftest zettel-workspace-kill-ring-entries-skip-non-strings ()
  (zettel-workspace-test-kill--with (list 'oops "kept") #'car
    (should (equal '("kept") (mapcar (lambda (e) (plist-get e :candidate))
                                     (zettel-workspace--kill-ring-entries))))))

(ert-deftest zettel-workspace-kill-ring-entries-tell-equal-lines-apart ()
  (zettel-workspace-test-kill--with '("same" "same" "same") #'car
    (should (equal '("same" "same (2)" "same (3)")
                   (mapcar (lambda (e) (plist-get e :candidate))
                           (zettel-workspace--kill-ring-entries))))))

;;;; ---- The one-line text ----

(ert-deftest zettel-workspace-kill-ring-line-collapses-whitespace ()
  (should (equal "a b c" (zettel-workspace--kill-ring-line "  a\n\n b\t c \n"))))

(ert-deftest zettel-workspace-kill-ring-line-names-blank-text ()
  (should (equal "[blank]" (zettel-workspace--kill-ring-line " \n\t"))))

(ert-deftest zettel-workspace-kill-ring-line-cuts-a-long-kill-with-an-ellipsis ()
  (let ((line (zettel-workspace--kill-ring-line (make-string 200 ?x))))
    (should (= zettel-workspace--kill-ring-text-width (string-width line)))
    (should (string-suffix-p "…" line))))

(ert-deftest zettel-workspace-kill-ring-line-keeps-a-line-at-the-width-whole ()
  (let ((text (make-string zettel-workspace--kill-ring-text-width ?x)))
    (should (equal text (zettel-workspace--kill-ring-line text)))))

(ert-deftest zettel-workspace-kill-ring-line-names-an-image ()
  (let ((kill (concat "see " (zettel-workspace-test-kill--image "/tmp/a.png") " here")))
    (should (equal "see [image] here" (zettel-workspace--kill-ring-line kill)))))

;;;; ---- Images ----

(ert-deftest zettel-workspace-kill-ring-images-reads-every-marker-in-order ()
  (let ((kill (concat (zettel-workspace-test-kill--image "/tmp/a.png") "x"
                      (zettel-workspace-test-kill--image "/tmp/b.png"))))
    (should (equal '("/tmp/a.png" "/tmp/b.png")
                   (mapcar (lambda (i) (plist-get i :path))
                           (zettel-workspace--kill-ring-images kill))))))

(ert-deftest zettel-workspace-kill-ring-images-is-empty-for-plain-text ()
  (should (null (zettel-workspace--kill-ring-images "plain"))))

(ert-deftest zettel-workspace-kill-ring-prefix-is-blank-for-text ()
  (zettel-workspace-test-kill--with '("t") #'car
    (should (equal "  " (zettel-workspace--kill-ring-prefix (car (zettel-workspace--kill-ring-entries)))))))

(ert-deftest zettel-workspace-kill-ring-prefix-is-a-text-high-thumbnail-for-an-image ()
  (zettel-workspace-test-kill--with (list (zettel-workspace-test-kill--image "/tmp/a.png")) #'car
    (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
              ((symbol-function 'frame-char-height) (lambda (&rest _) 17))
              ((symbol-function 'create-image)
               (lambda (&rest args) (cons 'fake-image args))))
      (let* ((prefix (zettel-workspace--kill-ring-prefix (car (zettel-workspace--kill-ring-entries))))
             (image (get-text-property 0 'display prefix)))
        (should (eq 'fake-image (car image)))
        (should (equal "/tmp/a.png" (cadr image)))
        (should (= 17 (plist-get (nthcdr 4 image) :height)))))))

(ert-deftest zettel-workspace-kill-ring-prefix-marks-a-missing-image-file ()
  (zettel-workspace-test-kill--with (list (zettel-workspace-test-kill--image "/tmp/gone.png")) #'car
    (should (string-prefix-p zettel-workspace--kill-ring-missing-mark
                             (zettel-workspace--kill-ring-prefix (car (zettel-workspace--kill-ring-entries)))))))

(ert-deftest zettel-workspace-kill-ring-prefix-is-blank-where-images-cannot-draw ()
  (zettel-workspace-test-kill--with (list (zettel-workspace-test-kill--image "/tmp/a.png")) #'car
    (should (equal "  " (zettel-workspace--kill-ring-prefix (car (zettel-workspace--kill-ring-entries)))))))

;;;; ---- The table ----

(ert-deftest zettel-workspace-kill-ring-table-states-affixation-and-keeps-order ()
  (zettel-workspace-test-kill--with '("b" "a") #'car
    (let* ((table (zettel-workspace--kill-ring-table (zettel-workspace--kill-ring-entries)))
           (metadata (funcall table "" nil 'metadata)))
      (should (functionp (cdr (assq 'affixation-function (cdr metadata)))))
      (should (eq 'identity (cdr (assq 'display-sort-function (cdr metadata)))))
      (should (equal '("b" "a") (all-completions "" table))))))

(ert-deftest zettel-workspace-kill-ring-affixation-annotates-with-the-size ()
  (zettel-workspace-test-kill--with '("one\ntwo") #'car
    (let* ((entries (zettel-workspace--kill-ring-entries))
           (row (car (funcall (zettel-workspace--kill-ring-affixation entries) '("one two")))))
      (should (equal "one two" (car row)))
      (should (string-match-p "2 lines, 7 chars" (nth 2 row))))))

;;;; ---- Pasting ----

(ert-deftest zettel-workspace-kill-ring-paste-inserts-the-chosen-kill-at-point ()
  (zettel-workspace-test-kill--with '("new" "old") (lambda (c) (car (last c)))
    (zettel-workspace-kill-ring-paste)
    (should (equal "old" (buffer-string)))))

(ert-deftest zettel-workspace-kill-ring-paste-brings-an-image-back-as-an-image ()
  (zettel-workspace-test-kill--with (list (zettel-workspace-test-kill--image "/tmp/a.png")) #'car
    (zettel-workspace-kill-ring-paste)
    (should (equal '("/tmp/a.png")
                   (mapcar (lambda (i) (plist-get i :path))
                           (zettel-workspace--kill-ring-images (buffer-string)))))))

(ert-deftest zettel-workspace-kill-ring-paste-leaves-the-kill-ring-unchanged ()
  (zettel-workspace-test-kill--with '("a" "b") #'car
    (zettel-workspace-kill-ring-paste)
    (should (equal '("a" "b") kill-ring))))

(ert-deftest zettel-workspace-kill-ring-paste-on-an-empty-ring-is-a-logged-user-error ()
  (zettel-workspace-test-kill--with nil #'car
    (should-error (zettel-workspace-kill-ring-paste) :type 'user-error)
    (should (null zettel-workspace-test-kill--tables))
    (should (equal "" (buffer-string)))
    (should (= 1 (length zettel-workspace-test-kill--errors)))
    (should (string-match-p "kill ring is empty ws=ws-one"
                            (car zettel-workspace-test-kill--errors)))))

(ert-deftest zettel-workspace-kill-ring-paste-quit-leaves-the-buffer-alone ()
  (zettel-workspace-test-kill--with '("a") (lambda (_) (signal 'quit nil))
    (should (eq 'quit (condition-case err (zettel-workspace-kill-ring-paste) (quit (car err)))))
    (should (equal "" (buffer-string)))))

(ert-deftest zettel-workspace-kill-ring-paste-leaves-m-p-and-m-capital-p-unassigned ()
  (dolist (key '("M-p" "M-P"))
    (should-not (eq 'zettel-workspace-kill-ring-paste
                    (lookup-key zettel-workspace-input-mode-map (kbd key))))))

(provide 'test-kill-ring-picker)

;;; test-kill-ring-picker.el ends here
