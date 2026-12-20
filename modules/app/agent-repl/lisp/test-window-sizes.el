;;; test-window-sizes.el --- ERT tests for window-sizes.el -*- lexical-binding: t; -*-

;;; Commentary:

;; The stored sizes of the sidebar and the composer: reading and writing the
;; record, what counts as the user's resize, and the two consumers
;; (`agent-repl--sidebar-view-width', `agent-repl-window--input-height').
;;
;; Run with:
;;   AGENT_REPL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-window-sizes.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(require 'cl-lib)

(defmacro agent-repl-test-ws--with-fresh-record (&rest body)
  "Run BODY with an unread record, no pending write, and errors collected.
Binds `records' to every emitted record, as (LEVEL . TEXT), newest first."
  (declare (indent 0))
  `(agent-repl-test--with-clean-state
     (let ((agent-repl-window-sizes--table nil)
           (agent-repl-window-sizes--write-timer nil)
           (records nil))
       (cl-letf (((symbol-function 'agent-repl--emit-info)
                  (agent-repl-test--record-leveled-into records 'info))
                 ((symbol-function 'agent-repl--emit-error)
                  (agent-repl-test--record-leveled-into records 'error)))
         (when (file-exists-p (agent-repl-window-sizes--file))
           (delete-file (agent-repl-window-sizes--file)))
         ,@body))))

(defmacro agent-repl-test-ws--with-window (win &rest body)
  "Run BODY with WIN bound to a window in a side by side pair."
  (declare (indent 1))
  `(let ((wconf (current-window-configuration)))
     (unwind-protect
         (progn (delete-other-windows)
                (let ((,win (split-window nil nil 'right)))
                  ,@body))
       (set-window-configuration wconf))))

;;;; ---- The record ----

(ert-deftest agent-repl-window-sizes-test-get-is-nil-with-no-file ()
  (agent-repl-test-ws--with-fresh-record
    (should-not (agent-repl-window-sizes-get 'sidebar))))

(ert-deftest agent-repl-window-sizes-test-record-then-get ()
  (agent-repl-test-ws--with-fresh-record
    (should (agent-repl-window-sizes-record 'sidebar 0.3))
    (should (= 0.3 (agent-repl-window-sizes-get 'sidebar)))))

(ert-deftest agent-repl-window-sizes-test-recording-the-same-fraction-changes-nothing ()
  (agent-repl-test-ws--with-fresh-record
    (agent-repl-window-sizes-record 'input 0.2)
    (should-not (agent-repl-window-sizes-record 'input 0.2))))

(ert-deftest agent-repl-window-sizes-test-record-keeps-the-other-kind ()
  (agent-repl-test-ws--with-fresh-record
    (agent-repl-window-sizes-record 'sidebar 0.3)
    (agent-repl-window-sizes-record 'input 0.2)
    (should (= 0.3 (agent-repl-window-sizes-get 'sidebar)))
    (should (= 0.2 (agent-repl-window-sizes-get 'input)))))

(ert-deftest agent-repl-window-sizes-test-written-record-survives-a-restart ()
  (agent-repl-test-ws--with-fresh-record
    (agent-repl-window-sizes-record 'sidebar 0.31)
    (agent-repl-window-sizes--write)
    ;; A restart: nothing in memory, the file is read.
    (setq agent-repl-window-sizes--table nil)
    (should (= 0.31 (agent-repl-window-sizes-get 'sidebar)))))

(ert-deftest agent-repl-window-sizes-test-write-clears-the-pending-timer ()
  (agent-repl-test-ws--with-fresh-record
    (agent-repl-window-sizes-record 'sidebar 0.3)
    (should (timerp agent-repl-window-sizes--write-timer))
    (agent-repl-window-sizes--write)
    (should-not agent-repl-window-sizes--write-timer)))

(ert-deftest agent-repl-window-sizes-test-unreadable-file-is-logged-and-ignored ()
  (agent-repl-test-ws--with-fresh-record
    (make-directory (file-name-directory (agent-repl-window-sizes--file)) t)
    (with-temp-file (agent-repl-window-sizes--file) (insert "(unbalanced"))
    (should-not (agent-repl-window-sizes-get 'sidebar))
    (should (cl-some (lambda (r) (and (eq (car r) 'error)
                                      (string-search "elisp.window-sizes.read-failed" (cdr r))
                                      (string-search (agent-repl-window-sizes--file) (cdr r))))
                     records))))

(ert-deftest agent-repl-window-sizes-test-unwritable-file-is-logged ()
  (agent-repl-test-ws--with-fresh-record
    (agent-repl-window-sizes-record 'sidebar 0.3)
    (cl-letf (((symbol-function 'rename-file)
               (lambda (&rest _) (error "disk full"))))
      (agent-repl-window-sizes--write))
    (should (cl-some (lambda (r) (and (eq (car r) 'error)
                                      (string-search "elisp.window-sizes.write-failed" (cdr r))
                                      (string-search "disk full" (cdr r))))
                     records))))

;;;; ---- What counts as the user's resize ----

(ert-deftest agent-repl-window-sizes-test-first-sighting-records-nothing ()
  (agent-repl-test-ws--with-fresh-record
    (agent-repl-test-ws--with-window win
      (agent-repl-window-sizes--observe-window 'sidebar win)
      (should-not (agent-repl-window-sizes-get 'sidebar)))))

(ert-deftest agent-repl-window-sizes-test-resize-with-the-frame-unchanged-is-recorded ()
  (agent-repl-test-ws--with-fresh-record
    (agent-repl-test-ws--with-window win
      (agent-repl-window-sizes--observe-window 'sidebar win)
      (window-resize win -3 t)
      (agent-repl-window-sizes--observe-window 'sidebar win)
      (should (< (abs (- (/ (float (window-total-width win)) (frame-width))
                         (agent-repl-window-sizes-get 'sidebar)))
                 1e-6)))))

(ert-deftest agent-repl-window-sizes-test-unchanged-size-records-nothing ()
  (agent-repl-test-ws--with-fresh-record
    (agent-repl-test-ws--with-window win
      (agent-repl-window-sizes--observe-window 'sidebar win)
      (agent-repl-window-sizes--observe-window 'sidebar win)
      (should-not (agent-repl-window-sizes-get 'sidebar)))))

(ert-deftest agent-repl-window-sizes-test-resize-with-the-frame-changed-is-not-recorded ()
  (agent-repl-test-ws--with-fresh-record
    (agent-repl-test-ws--with-window win
      (agent-repl-window-sizes--observe-window 'sidebar win)
      (window-resize win -3 t)
      ;; The frame's width moved in the same change: not the user's choice.
      (cl-letf (((symbol-function 'frame-width) (lambda (&rest _) 999)))
        (agent-repl-window-sizes--observe-window 'sidebar win))
      (should-not (agent-repl-window-sizes-get 'sidebar)))))

(ert-deftest agent-repl-window-sizes-test-noted-size-is-not-recorded ()
  (agent-repl-test-ws--with-fresh-record
    (agent-repl-test-ws--with-window win
      (agent-repl-window-sizes--observe-window 'sidebar win)
      (window-resize win -3 t)
      (agent-repl-window-sizes-note 'sidebar win)
      (agent-repl-window-sizes--observe-window 'sidebar win)
      (should-not (agent-repl-window-sizes-get 'sidebar)))))

(ert-deftest agent-repl-window-sizes-test-input-resize-is-a-fraction-of-the-root-height ()
  (agent-repl-test-ws--with-fresh-record
    (let ((wconf (current-window-configuration)))
      (unwind-protect
          (progn
            (delete-other-windows)
            (let ((win (split-window nil -6 'below)))
              (agent-repl-window-sizes--observe-window 'input win)
              (window-resize win 2 nil)
              (agent-repl-window-sizes--observe-window 'input win)
              (should (< (abs (- (/ (float (window-total-height win))
                                    (window-total-height (frame-root-window)))
                                 (agent-repl-window-sizes-get 'input)))
                         1e-6))))
        (set-window-configuration wconf)))))

(ert-deftest agent-repl-window-sizes-test-observer-is-on-the-size-change-hook ()
  (should (memq #'agent-repl-window-sizes-observe window-size-change-functions)))

;;;; ---- The consumers ----

(ert-deftest agent-repl-window-sizes-test-sidebar-width-defaults-with-nothing-stored ()
  (agent-repl-test-ws--with-fresh-record
    (should (= (max window-min-width
                    (round (* agent-repl-sidebar-view-width-fraction (frame-width))))
               (agent-repl--sidebar-view-width (selected-frame))))))

(ert-deftest agent-repl-window-sizes-test-sidebar-width-uses-the-stored-fraction ()
  (agent-repl-test-ws--with-fresh-record
    (agent-repl-window-sizes-record 'sidebar 0.4)
    (should (= (max window-min-width (round (* 0.4 (frame-width))))
               (agent-repl--sidebar-view-width (selected-frame))))))

(defmacro agent-repl-test-ws--with-standing-sidebar (current &rest body)
  "Run BODY with a stubbed sidebar window CURRENT columns wide.
Binds `resizes' to each (DELTA) asked and `noted' to each kind noted."
  (declare (indent 1))
  `(let ((width ,current) (resizes nil) (noted nil))
     (cl-letf (((symbol-function 'window-total-width) (lambda (&rest _) width))
               ((symbol-function 'window-frame) (lambda (&rest _) (selected-frame)))
               ((symbol-function 'window-resize)
                (lambda (_win delta &rest _) (push delta resizes) (cl-incf width delta)))
               ((symbol-function 'window-preserve-size) #'ignore)
               ((symbol-function 'agent-repl-window-sizes-note)
                (lambda (kind _win) (push kind noted))))
       ,@body)))

(ert-deftest agent-repl-window-sizes-test-standing-sidebar-is-put-back-to-the-shared-width ()
  (agent-repl-test-ws--with-fresh-record
    (agent-repl-window-sizes-record 'sidebar 0.4)
    (let ((want (max window-min-width (round (* 0.4 (frame-width))))))
      (agent-repl-test-ws--with-standing-sidebar (+ want 7)
        (agent-repl--sidebar-view-apply-width 'win)
        (should (equal resizes '(-7)))
        (should (= width want))
        (should (equal noted '(sidebar)))))))

(ert-deftest agent-repl-window-sizes-test-standing-sidebar-at-the-shared-width-is-left-alone ()
  (agent-repl-test-ws--with-fresh-record
    (agent-repl-window-sizes-record 'sidebar 0.4)
    (let ((want (max window-min-width (round (* 0.4 (frame-width))))))
      (agent-repl-test-ws--with-standing-sidebar want
        (agent-repl--sidebar-view-apply-width 'win)
        (should-not resizes)
        (should-not noted)))))

(ert-deftest agent-repl-window-sizes-test-input-height-uses-the-stored-fraction ()
  (agent-repl-test-ws--with-fresh-record
    (let ((wconf (current-window-configuration)))
      (unwind-protect
          (progn
            (delete-other-windows)
            (set-frame-parameter nil agent-repl-window--input-height-parameter nil)
            (agent-repl-window-sizes-record 'input 0.5)
            (should (= (max agent-repl-window--input-height-minimum
                            (round (* 0.5 (window-total-height (frame-root-window)))))
                       (agent-repl-window--input-height))))
        (set-frame-parameter nil agent-repl-window--input-height-parameter nil)
        (set-window-configuration wconf)))))

(ert-deftest agent-repl-window-sizes-test-input-height-cache-is-dropped-when-the-fraction-changes ()
  (agent-repl-test-ws--with-fresh-record
    (let ((wconf (current-window-configuration)))
      (unwind-protect
          (progn
            (delete-other-windows)
            (set-frame-parameter nil agent-repl-window--input-height-parameter nil)
            (agent-repl-window-sizes-record 'input 0.3)
            (let ((first (agent-repl-window--input-height)))
              (agent-repl-window-sizes-record 'input 0.6)
              (should (> (agent-repl-window--input-height) first))))
        (set-frame-parameter nil agent-repl-window--input-height-parameter nil)
        (set-window-configuration wconf)))))

(provide 'test-window-sizes)

;;; test-window-sizes.el ends here
