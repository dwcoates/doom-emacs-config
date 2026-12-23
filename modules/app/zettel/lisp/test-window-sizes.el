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

(defmacro zettel-workspace-test-ws--with-panels (sidebar input &rest body)
  "Run BODY with SIDEBAR and INPUT standing as the sidebar's and composer's windows.
Either may be nil.  A SIDEBAR is made a left side window by its parameter."
  (declare (indent 2))
  `(let ((sidebar-win ,sidebar) (input-win ,input))
     (when sidebar-win (set-window-parameter sidebar-win 'window-side 'left))
     (unwind-protect
         (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-window) (lambda (&rest _) sidebar-win))
                   ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws"))
                   ((symbol-function 'zettel-workspace-window--panel-window)
                    (lambda (kind &rest _) (and (eq kind :input) input-win)))
                   ((symbol-function 'zettel-workspace-window-sync-gate-height) #'ignore))
           ,@body))
       ;; Emacs refuses to leave a side window alone on the frame, so the
       ;; mark goes before the frame is put back.
       (when sidebar-win (set-window-parameter sidebar-win 'window-side nil))))

(defun zettel-workspace-test-ws--stored-width-p (win)
  "Non-nil when the stored sidebar fraction is WIN's width."
  (< (abs (- (/ (float (window-total-width win)) (frame-width))
             (zettel-workspace-window-sizes-get 'sidebar)))
     1e-6))

(ert-deftest zettel-workspace-window-sizes-test-an-enlarged-sidebar-is-stored ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-window win
      (zettel-workspace-test-ws--with-panels win nil
        (with-selected-window win (enlarge-window 3 t))
        (should (zettel-workspace-test-ws--stored-width-p win))))))

(ert-deftest zettel-workspace-window-sizes-test-a-shrunk-sidebar-is-stored ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-window win
      (zettel-workspace-test-ws--with-panels win nil
        (with-selected-window win (shrink-window 3 t))
        (should (zettel-workspace-test-ws--stored-width-p win))))))

(ert-deftest zettel-workspace-window-sizes-test-a-dragged-sidebar-divider-is-stored ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-window win
      (let ((left (window-left win)))
        (zettel-workspace-test-ws--with-panels left nil
          (adjust-window-trailing-edge left 3 t)
          (should (zettel-workspace-test-ws--stored-width-p left)))))))

(ert-deftest zettel-workspace-window-sizes-test-a-programs-resize-is-not-stored ()
  "A layout change nobody asked for is never the user's size."
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-window win
      (zettel-workspace-test-ws--with-panels win nil
        (window-resize win 3 t)
        (zettel-workspace-window-sizes-observe)
        (should-not (zettel-workspace-window-sizes-get 'sidebar))))))

(ert-deftest zettel-workspace-window-sizes-test-a-resize-that-changes-no-panel-stores-nothing ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-window win
      (zettel-workspace-test-ws--with-panels win nil
        (zettel-workspace-window-sizes--around-user-resize #'ignore)
        (should-not (zettel-workspace-window-sizes-get 'sidebar))))))

(ert-deftest zettel-workspace-window-sizes-test-a-resize-that-moves-the-frames-extent-is-not-stored ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-window win
      (zettel-workspace-test-ws--with-panels win nil
        (let ((extent (frame-width)))
          (cl-letf (((symbol-function 'frame-width) (lambda (&rest _) extent)))
            (zettel-workspace-window-sizes--around-user-resize
             (lambda () (window-resize win 3 t) (setq extent 999)))))
        (should-not (zettel-workspace-window-sizes-get 'sidebar))))))

(ert-deftest zettel-workspace-window-sizes-test-a-window-the-resize-deleted-stores-nothing ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-window win
      (zettel-workspace-test-ws--with-panels win nil
        (zettel-workspace-window-sizes--around-user-resize (lambda () (delete-window win)))
        (should-not (zettel-workspace-window-sizes-get 'sidebar))))))

(ert-deftest zettel-workspace-window-sizes-test-a-user-resize-answers-what-the-resizer-answers ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-panels nil nil
      (should (equal (zettel-workspace-window-sizes--around-user-resize #'list 1 2) '(1 2))))))

(ert-deftest zettel-workspace-window-sizes-test-the-sidebars-buffer-in-an-ordinary-window-is-not-sized ()
  "A broken layout can show the sidebar's buffer in the main area."
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-window win
      (zettel-workspace-test-ws--with-panels win nil
        (set-window-parameter win 'window-side nil)
        (should-not (zettel-workspace-window-sizes--windows (selected-frame)))))))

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
      (zettel-workspace-test-ws--with-panels nil win
        (with-selected-window win (enlarge-window 2))
        (should (< (abs (- (/ 7.0 (window-total-height (frame-root-window)))
                           (zettel-workspace-window-sizes-get 'input)))
                   1e-6))))))

(ert-deftest zettel-workspace-window-sizes-test-a-stored-composer-resize-reads-back-as-its-lines ()
  "What the user sized is what every composer then derives: no border's worth of
drift."
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-composer win 5
      (zettel-workspace-test-ws--with-panels nil win
        (with-selected-window win (enlarge-window 2))
        (should (= 7 (zettel-workspace-window--input-height)))))))

(ert-deftest zettel-workspace-window-sizes-test-a-composer-resize-within-one-line-count-is-seen ()
  "A drag that leaves the window's line count alone is still the user's."
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-composer win 5
      (zettel-workspace-test-ws--with-panels nil win
        (let ((lines (window-total-height win)))
          (cl-letf* ((total (symbol-function 'window-total-height))
                     ((symbol-function 'window-total-height)
                      (lambda (&optional w r) (if (eq w win) lines (funcall total w r)))))
            (zettel-workspace-window-sizes--around-user-resize
             (lambda () (window-resize win 1 nil)))))
        (should (zettel-workspace-window-sizes-get 'input))))))

;;;; ---- One size for every workspace ----

(ert-deftest zettel-workspace-window-sizes-test-a-workspace-restored-at-another-width-takes-the-shared-one ()
  "A sidebar resized in one workspace is that size in the next one shown."
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-window win
      (zettel-workspace-test-ws--with-panels win nil
        (let ((other-workspace (current-window-configuration)))
          (with-selected-window win (shrink-window 5 t))
          (let ((chosen (window-total-width win)))
            (set-window-configuration other-workspace)
            (should (/= chosen (window-total-width win)))
            (zettel-workspace-window-sizes-observe)
            (should (= chosen (window-total-width win)))))))))

(ert-deftest zettel-workspace-window-sizes-test-a-workspace-restored-at-another-height-takes-the-shared-one ()
  "A composer resized in one workspace is that size in the next one shown."
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-test-ws--with-composer win 5
      (zettel-workspace-test-ws--with-panels nil win
        (let ((other-workspace (current-window-configuration)))
          (with-selected-window win (enlarge-window 2))
          (set-window-configuration other-workspace)
          (should (= 5 (zettel-workspace-window--input-body-lines win)))
          (zettel-workspace-window-sizes-observe)
          (should (= 7 (zettel-workspace-window--input-body-lines win))))))))

(ert-deftest zettel-workspace-window-sizes-test-a-user-resize-is-advised-on-every-resizer ()
  (dolist (resizer '(adjust-window-trailing-edge enlarge-window shrink-window))
    (should (advice-member-p #'zettel-workspace-window-sizes--around-user-resize resizer))))

(ert-deftest zettel-workspace-window-sizes-test-observer-is-on-the-buffer-change-hook ()
  (should (memq #'zettel-workspace-window-sizes-observe window-buffer-change-functions)))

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
Binds `resizes' to each DELTA asked.  The frame has `room' for a change of
that many columns, any number by default."
  (declare (indent 1))
  `(let ((width ,current) (resizes nil) (room 1000))
     (cl-letf (((symbol-function 'window-total-width) (lambda (&rest _) width))
               ((symbol-function 'window-frame) (lambda (&rest _) (selected-frame)))
               ((symbol-function 'window-resize)
                (lambda (_win delta &rest _) (push delta resizes) (cl-incf width delta)))
               ((symbol-function 'window-resizable)
                (lambda (_win delta &rest _) (max (- room) (min room delta))))
               ((symbol-function 'window-preserve-size) #'ignore))
       ,@body)))

(ert-deftest zettel-workspace-window-sizes-test-standing-sidebar-is-put-back-to-the-shared-width ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-window-sizes-record 'sidebar 0.4)
    (let ((want (max window-min-width (round (* 0.4 (frame-width))))))
      (zettel-workspace-test-ws--with-standing-sidebar (+ want 7)
        (zettel-workspace--sidebar-view-apply-width 'win)
        (should (equal resizes '(-7)))
        (should (= width want))))))

(ert-deftest zettel-workspace-window-sizes-test-a-frame-with-no-room-gives-the-sidebar-what-fits ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-window-sizes-record 'sidebar 0.4)
    (let ((want (max window-min-width (round (* 0.4 (frame-width))))))
      (zettel-workspace-test-ws--with-standing-sidebar (- want 7)
        (setq room 3)
        (zettel-workspace--sidebar-view-apply-width 'win)
        (should (equal resizes '(3)))))))

(ert-deftest zettel-workspace-window-sizes-test-standing-sidebar-at-the-shared-width-is-left-alone ()
  (zettel-workspace-test-ws--with-fresh-record
    (zettel-workspace-window-sizes-record 'sidebar 0.4)
    (let ((want (max window-min-width (round (* 0.4 (frame-width))))))
      (zettel-workspace-test-ws--with-standing-sidebar want
        (zettel-workspace--sidebar-view-apply-width 'win)
        (should-not resizes)))))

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
