;;; test-window-sizes.el --- ERT tests for window-sizes.el -*- lexical-binding: t; -*-

;;; Commentary:

;; The stored sizes of the sidebar and the composer: reading and writing the
;; record, what counts as the user's resize, and the two consumers
;; (`zettel-workspace--sidebar-view-width', `zettel-workspace-window--input-height').
;;
;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-window-sizes.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(require 'cl-lib)

(defmacro zettel-workspace-test-ws--with-fresh-record (&rest body)
  "Run BODY with an unread record, no pending write, and errors collected.
Binds `records' to every emitted record, as (LEVEL . TEXT), newest first."
  (declare (indent 0))
  `(zettel-workspace-test--with-clean-state
     (let ((zettel-workspace-window-sizes--table nil)
           (zettel-workspace-window-sizes--write-timer nil)
           (records nil))
       (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                  (zettel-workspace-test--record-leveled-into records 'info))
                 ((symbol-function 'zettel-workspace--emit-error)
                  (zettel-workspace-test--record-leveled-into records 'error)))
         (when (file-exists-p (zettel-workspace-window-sizes--file))
           (delete-file (zettel-workspace-window-sizes--file)))
         ,@body))))

(defmacro zettel-workspace-test-ws--with-window (win &rest body)
  "Run BODY with WIN bound to a window in a side by side pair."
  (declare (indent 1))
  `(let ((wconf (current-window-configuration)))
     (unwind-protect
         (progn (delete-other-windows)
                (let ((,win (split-window nil nil 'right)))
                  ,@body))
       (set-window-configuration wconf))))

;;;; ---- The record ----

(ert-deftest zettel-workspace-window-sizes-test-get-is-nil-with-no-file ()
  (zettel-workspace-test-ws--with-fresh-record
    (should-not (zettel-workspace-window-sizes-get 'sidebar))))

(ert-deftest zettel-workspace-window-sizes-test-record-then-get ()
  (zettel-workspace-test-ws--with-fresh-record
    (should (zettel-workspace-window-sizes-record 'sidebar 0.3))
    (should (= 0.3 (zettel-workspace-window-sizes-get 'sidebar)))))

(ert-deftest zettel-workspace-window-sizes-test-recording-the-same-fraction-changes-nothing ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-window-sizes-record 'input 0.2)
    (should-not (zettel-workspace-window-sizes-record 'input 0.2))))

(ert-deftest zettel-workspace-window-sizes-test-record-keeps-the-other-kind ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-window-sizes-record 'sidebar 0.3)
    (zettel-workspace-window-sizes-record 'input 0.2)
    (should (= 0.3 (zettel-workspace-window-sizes-get 'sidebar)))
    (should (= 0.2 (zettel-workspace-window-sizes-get 'input)))))

(ert-deftest zettel-workspace-window-sizes-test-written-record-survives-a-restart ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-window-sizes-record 'sidebar 0.31)
    (zettel-workspace-window-sizes--write)
    ;; A restart: nothing in memory, the file is read.
    (setq zettel-workspace-window-sizes--table nil)
    (should (= 0.31 (zettel-workspace-window-sizes-get 'sidebar)))))

(ert-deftest zettel-workspace-window-sizes-test-write-clears-the-pending-timer ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-window-sizes-record 'sidebar 0.3)
    (should (timerp zettel-workspace-window-sizes--write-timer))
    (zettel-workspace-window-sizes--write)
    (should-not zettel-workspace-window-sizes--write-timer)))

(ert-deftest zettel-workspace-window-sizes-test-unreadable-file-is-logged-and-ignored ()
  (zettel-workspace-test-ws--with-fresh-record
    (make-directory (file-name-directory (zettel-workspace-window-sizes--file)) t)
    (with-temp-file (zettel-workspace-window-sizes--file) (insert "(unbalanced"))
    (should-not (zettel-workspace-window-sizes-get 'sidebar))
    (should (cl-some (lambda (r) (and (eq (car r) 'error)
                                      (string-search "elisp.window-sizes.read-failed" (cdr r))
                                      (string-search (zettel-workspace-window-sizes--file) (cdr r))))
                     records))))

(ert-deftest zettel-workspace-window-sizes-test-unwritable-file-is-logged ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-window-sizes-record 'sidebar 0.3)
    (cl-letf (((symbol-function 'rename-file)
               (lambda (&rest _) (error "disk full"))))
      (zettel-workspace-window-sizes--write))
    (should (cl-some (lambda (r) (and (eq (car r) 'error)
                                      (string-search "elisp.window-sizes.write-failed" (cdr r))
                                      (string-search "disk full" (cdr r))))
                     records))))

;;;; ---- What counts as the user's resize ----

(ert-deftest zettel-workspace-window-sizes-test-first-sighting-records-nothing ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-window win
      (zettel-workspace-window-sizes--observe-window 'sidebar win)
      (should-not (zettel-workspace-window-sizes-get 'sidebar)))))

(ert-deftest zettel-workspace-window-sizes-test-resize-with-the-frame-unchanged-is-recorded ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-window win
      (zettel-workspace-window-sizes--observe-window 'sidebar win)
      (window-resize win -3 t)
      (zettel-workspace-window-sizes--observe-window 'sidebar win)
      (should (< (abs (- (/ (float (window-total-width win)) (frame-width))
                         (zettel-workspace-window-sizes-get 'sidebar)))
                 1e-6)))))

(ert-deftest zettel-workspace-window-sizes-test-unchanged-size-records-nothing ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-window win
      (zettel-workspace-window-sizes--observe-window 'sidebar win)
      (zettel-workspace-window-sizes--observe-window 'sidebar win)
      (should-not (zettel-workspace-window-sizes-get 'sidebar)))))

(ert-deftest zettel-workspace-window-sizes-test-resize-with-the-frame-changed-is-not-recorded ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-window win
      (zettel-workspace-window-sizes--observe-window 'sidebar win)
      (window-resize win -3 t)
      ;; The frame's width moved in the same change: not the user's choice.
      (cl-letf (((symbol-function 'frame-width) (lambda (&rest _) 999)))
        (zettel-workspace-window-sizes--observe-window 'sidebar win))
      (should-not (zettel-workspace-window-sizes-get 'sidebar)))))

(ert-deftest zettel-workspace-window-sizes-test-noted-size-is-not-recorded ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-window win
      (zettel-workspace-window-sizes--observe-window 'sidebar win)
      (window-resize win -3 t)
      (zettel-workspace-window-sizes-note 'sidebar win)
      (zettel-workspace-window-sizes--observe-window 'sidebar win)
      (should-not (zettel-workspace-window-sizes-get 'sidebar)))))

(defmacro zettel-workspace-test-ws--with-composer (win lines &rest body)
  "Run BODY with WIN a composer window of LINES whole text lines below the view."
  (declare (indent 2))
  `(let ((wconf (current-window-configuration)))
     (unwind-protect
         (progn (delete-other-windows)
                (let ((,win (split-window nil -8 'below)))
                  (zettel-workspace-window--apply-height ,win ,lines)
                  ,@body))
       (set-frame-parameter nil zettel-workspace-window--input-height-parameter nil)
       (set-window-configuration wconf))))

(ert-deftest zettel-workspace-window-sizes-test-input-resize-is-its-text-lines-over-the-root-height ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-composer win 5
      (zettel-workspace-window-sizes--observe-window 'input win)
      (window-resize win 2 nil)
      (zettel-workspace-window-sizes--observe-window 'input win)
      (should (< (abs (- (/ 7.0 (window-total-height (frame-root-window)))
                         (zettel-workspace-window-sizes-get 'input)))
                 1e-6)))))

(ert-deftest zettel-workspace-window-sizes-test-a-stored-composer-resize-reads-back-as-its-lines ()
  "What the user sized is what every composer then derives: no border's worth of
drift."
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-composer win 5
      (zettel-workspace-window-sizes--observe-window 'input win)
      (window-resize win 2 nil)
      (zettel-workspace-window-sizes--observe-window 'input win)
      (should (= 7 (zettel-workspace-window--input-height))))))

(ert-deftest zettel-workspace-window-sizes-test-a-composer-resize-within-one-line-count-is-seen ()
  "A drag that leaves the window's line count alone is still the user's."
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-composer win 5
      (zettel-workspace-window-sizes--observe-window 'input win)
      (let ((lines (window-total-height win)))
        (window-resize win 1 nil)
        (cl-letf* ((total (symbol-function 'window-total-height))
                   ((symbol-function 'window-total-height)
                    (lambda (&optional w r) (if (eq w win) lines (funcall total w r)))))
          (zettel-workspace-window-sizes--observe-window 'input win))
        (should (zettel-workspace-window-sizes-get 'input))))))

(ert-deftest zettel-workspace-window-sizes-test-observing-a-resize-settles-the-frame-after-storing-it ()
  "The composer and the gates are put on the height the same resize just stored."
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-composer win 5
      (zettel-workspace-window-sizes--observe-window 'input win)
      (window-resize win 2 nil)
      (let ((settled nil))
        (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-window) #'ignore)
                  ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws"))
                  ((symbol-function 'zettel-workspace-window--panel-window) (lambda (&rest _) win))
                  ((symbol-function 'zettel-workspace-window-settle-input-height)
                   (lambda (frame) (push (cons frame (zettel-workspace-window-sizes-get 'input)) settled))))
          (zettel-workspace-window-sizes-observe (selected-frame)))
        (should (equal (mapcar #'car settled) (list (selected-frame))))
        (should (cdar settled))))))

(ert-deftest zettel-workspace-window-sizes-test-observer-is-on-the-size-change-hook ()
  (should (memq #'zettel-workspace-window-sizes-observe window-size-change-functions)))

;;;; ---- The consumers ----

(ert-deftest zettel-workspace-window-sizes-test-sidebar-width-defaults-with-nothing-stored ()
  (zettel-workspace-test-ws--with-fresh-record
    (should (= (max window-min-width
                    (round (* zettel-workspace-sidebar-view-width-fraction (frame-width))))
               (zettel-workspace--sidebar-view-width (selected-frame))))))

(ert-deftest zettel-workspace-window-sizes-test-sidebar-width-uses-the-stored-fraction ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-window-sizes-record 'sidebar 0.4)
    (should (= (max window-min-width (round (* 0.4 (frame-width))))
               (zettel-workspace--sidebar-view-width (selected-frame))))))

(defmacro zettel-workspace-test-ws--with-standing-sidebar (current &rest body)
  "Run BODY with a stubbed sidebar window CURRENT columns wide.
Binds `resizes' to each (DELTA) asked and `noted' to each kind noted."
  (declare (indent 1))
  `(let ((width ,current) (resizes nil) (noted nil))
     (cl-letf (((symbol-function 'window-total-width) (lambda (&rest _) width))
               ((symbol-function 'window-frame) (lambda (&rest _) (selected-frame)))
               ((symbol-function 'window-resize)
                (lambda (_win delta &rest _) (push delta resizes) (cl-incf width delta)))
               ((symbol-function 'window-preserve-size) #'ignore)
               ((symbol-function 'zettel-workspace-window-sizes-note)
                (lambda (kind _win) (push kind noted))))
       ,@body)))

(ert-deftest zettel-workspace-window-sizes-test-standing-sidebar-is-put-back-to-the-shared-width ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-window-sizes-record 'sidebar 0.4)
    (let ((want (max window-min-width (round (* 0.4 (frame-width))))))
      (zettel-workspace-test-ws--with-standing-sidebar (+ want 7)
        (zettel-workspace--sidebar-view-apply-width 'win)
        (should (equal resizes '(-7)))
        (should (= width want))
        (should (equal noted '(sidebar)))))))

(ert-deftest zettel-workspace-window-sizes-test-standing-sidebar-at-the-shared-width-is-left-alone ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-window-sizes-record 'sidebar 0.4)
    (let ((want (max window-min-width (round (* 0.4 (frame-width))))))
      (zettel-workspace-test-ws--with-standing-sidebar want
        (zettel-workspace--sidebar-view-apply-width 'win)
        (should-not resizes)
        (should-not noted)))))

(ert-deftest zettel-workspace-window-sizes-test-input-height-uses-the-stored-fraction ()
  (zettel-workspace-test-ws--with-fresh-record
    (let ((wconf (current-window-configuration)))
      (unwind-protect
          (progn
            (delete-other-windows)
            (set-frame-parameter nil zettel-workspace-window--input-height-parameter nil)
            (zettel-workspace-window-sizes-record 'input 0.5)
            (should (= (max zettel-workspace-window--input-height-minimum
                            (round (* 0.5 (window-total-height (frame-root-window)))))
                       (zettel-workspace-window--input-height))))
        (set-frame-parameter nil zettel-workspace-window--input-height-parameter nil)
        (set-window-configuration wconf)))))

(ert-deftest zettel-workspace-window-sizes-test-input-height-cache-is-dropped-when-the-fraction-changes ()
  (zettel-workspace-test-ws--with-fresh-record
    (let ((wconf (current-window-configuration)))
      (unwind-protect
          (progn
            (delete-other-windows)
            (set-frame-parameter nil zettel-workspace-window--input-height-parameter nil)
            (zettel-workspace-window-sizes-record 'input 0.3)
            (let ((first (zettel-workspace-window--input-height)))
              (zettel-workspace-window-sizes-record 'input 0.6)
              (should (> (zettel-workspace-window--input-height) first))))
        (set-frame-parameter nil zettel-workspace-window--input-height-parameter nil)
        (set-window-configuration wconf)))))

(provide 'test-window-sizes)

;;; test-window-sizes.el ends here
