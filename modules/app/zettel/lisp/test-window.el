;;; test-window.el --- ERT tests for window.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the centralized window-management helpers in window.el.
;;
;; Run with:
;;   emacs -batch -Q -l ert -l test-window.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Helpers ----

(defmacro zettel-workspace-window-test--with-temp-frame (&rest body)
  "Run BODY in an isolated single-frame setup with a fresh frame root.
Splits the selected frame's root window to a known starting state
\(one window) before BODY, then restores the prior configuration."
  (declare (indent 0))
  `(let ((wconf (current-window-configuration)))
     (unwind-protect
         (progn (delete-other-windows) ,@body)
       (set-window-configuration wconf))))

;;;; ---- Side-window predicate ----

(ert-deftest zettel-workspace-window-test-side-window-p-nil-for-main-window ()
  "`--side-window-p' returns nil for a normal (non-side) window."
  (zettel-workspace-window-test--with-temp-frame
    (should-not (zettel-workspace-window--side-window-p (selected-window)))))

(ert-deftest zettel-workspace-window-test-side-window-p-t-for-side-window ()
  "`--side-window-p' returns non-nil for a `display-buffer-in-side-window'
created window — the parameter `window-side' must be the discriminator."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((buf (generate-new-buffer " *test-side*"))
           (win (display-buffer-in-side-window
                 buf '((side . left) (slot . 0)))))
      (unwind-protect
          (progn
            (should (window-live-p win))
            (should (zettel-workspace-window--side-window-p win)))
        (when (window-live-p win) (delete-window win))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-window-test-side-window-p-nil-for-dead-window ()
  "`--side-window-p' is nil for a dead window — guards against calls
against a stale window reference after teardown."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((buf (generate-new-buffer " *test-side-dead*"))
           (win (display-buffer-in-side-window
                 buf '((side . left) (slot . 0)))))
      (delete-window win)
      (kill-buffer buf)
      (should-not (zettel-workspace-window--side-window-p win)))))

;;;; ---- Panel finders ----

(ert-deftest zettel-workspace-window-test-panel-buffer-view-returns-ws-buffer ()
  "`--panel-buffer :view WS' returns the buffer stored under `:frontend-buffer'
in WS's workspace plist."
  (zettel-workspace-test--with-clean-state
    (let ((buf (generate-new-buffer " *test-panel-view*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :frontend-buffer buf)
            (should (eq (zettel-workspace-window--panel-buffer :view "ws") buf)))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-window-test-panel-buffer-input-returns-ws-buffer ()
  "`--panel-buffer :input WS' returns the buffer stored under `:input-buffer'
in WS's workspace plist."
  (zettel-workspace-test--with-clean-state
    (let ((buf (generate-new-buffer " *test-panel-input*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :input-buffer buf)
            (should (eq (zettel-workspace-window--panel-buffer :input "ws") buf)))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-window-test-panel-buffer-unknown-kind-errors ()
  "`--panel-buffer' on an unknown KIND signals an error — typos surface
at call time."
  (should-error (zettel-workspace-window--panel-buffer :bogus "ws")
                :type 'error))

(ert-deftest zettel-workspace-window-test-panel-window-returns-displaying-window ()
  "`--panel-window' returns the live window displaying the panel buffer."
  (zettel-workspace-test--with-clean-state
    (let* ((buf (generate-new-buffer " *test-panel-win-view*"))
           (wconf (current-window-configuration)))
      (unwind-protect
          (progn
            (delete-other-windows)
            (zettel-workspace--ws-put "ws" :frontend-buffer buf)
            (let ((win (display-buffer buf)))
              (should (eq (zettel-workspace-window--panel-window :view "ws") win))))
        (set-window-configuration wconf)
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-window-test-panel-window-nil-when-buffer-not-shown ()
  "`--panel-window' returns nil when the panel buffer exists but is not
displayed in any window."
  (zettel-workspace-test--with-clean-state
    (let ((buf (generate-new-buffer " *test-panel-win-hidden*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :frontend-buffer buf)
            (should-not (zettel-workspace-window--panel-window :view "ws")))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-window-test-panel-window-nil-when-buffer-killed ()
  "`--panel-window' returns nil when the workspace plist holds a stale
buffer reference (killed buffer) — defensive for races against
teardown that nils plist entries after killing buffers."
  (zettel-workspace-test--with-clean-state
    (let ((buf (generate-new-buffer " *test-panel-win-killed*")))
      (zettel-workspace--ws-put "ws" :frontend-buffer buf)
      (kill-buffer buf)
      (should-not (zettel-workspace-window--panel-window :view "ws")))))

;;;; ---- Hardening ----

(ert-deftest zettel-workspace-window-test-harden-dedicate-sets-dedicated ()
  "`--harden :dedicate t' marks the window as dedicated."
  (zettel-workspace-window-test--with-temp-frame
    (let ((win (selected-window)))
      (set-window-dedicated-p win nil)
      (zettel-workspace-window--harden win :dedicate t)
      (should (window-dedicated-p win)))))

(ert-deftest zettel-workspace-window-test-harden-no-keys-is-noop ()
  "`--harden' with no recipe keys mutates nothing — invariants from
prior calls survive a recipe-free invocation."
  (zettel-workspace-window-test--with-temp-frame
    (let ((win (selected-window)))
      (set-window-dedicated-p win nil)
      (set-window-parameter win 'window-size-fixed nil)
      (set-window-parameter win 'no-delete-other-windows nil)
      (zettel-workspace-window--harden win)
      (should-not (window-dedicated-p win))
      (should-not (window-parameter win 'window-size-fixed))
      (should-not (window-parameter win 'no-delete-other-windows)))))

(ert-deftest zettel-workspace-window-test-harden-size-fix-sets-parameter ()
  "`--harden :size-fix VALUE' writes `window-size-fixed' to VALUE.
This is the window-parameter form (not the buffer-local variable) so
the lock is per-window even when the same buffer is displayed
elsewhere."
  (zettel-workspace-window-test--with-temp-frame
    (let ((win (selected-window)))
      (set-window-parameter win 'window-size-fixed nil)
      (zettel-workspace-window--harden win :size-fix 'width)
      (should (eq (window-parameter win 'window-size-fixed) 'width))
      (zettel-workspace-window--harden win :size-fix 'height)
      (should (eq (window-parameter win 'window-size-fixed) 'height)))))

(ert-deftest zettel-workspace-window-test-harden-delete-protect-sets-parameter ()
  "`--harden :delete-protect t' sets `no-delete-other-windows'."
  (zettel-workspace-window-test--with-temp-frame
    (let ((win (selected-window)))
      (set-window-parameter win 'no-delete-other-windows nil)
      (zettel-workspace-window--harden win :delete-protect t)
      (should (window-parameter win 'no-delete-other-windows)))))

(ert-deftest zettel-workspace-window-test-harden-no-other-window-sets-parameter ()
  "`--harden :no-other-window t' sets the `no-other-window' parameter
so keyboard `other-window' navigation skips this window."
  (zettel-workspace-window-test--with-temp-frame
    (let ((win (selected-window)))
      (set-window-parameter win 'no-other-window nil)
      (zettel-workspace-window--harden win :no-other-window t)
      (should (window-parameter win 'no-other-window)))))

(ert-deftest zettel-workspace-window-test-harden-fringes-integer-sets-both ()
  "`--harden :fringes N' sets both left and right fringes to N px."
  (zettel-workspace-window-test--with-temp-frame
    (let ((win (selected-window)))
      (zettel-workspace-window--harden win :fringes 0)
      (let ((f (window-fringes win)))
        ;; `window-fringes' returns (LEFT-WIDTH RIGHT-WIDTH OUTSIDE-MARGINS).
        (should (= (nth 0 f) 0))
        (should (= (nth 1 f) 0))))))

(ert-deftest zettel-workspace-window-test-harden-fringes-cons-passes-l-and-r ()
  "`--harden :fringes (L . R)' calls `set-window-fringes' with L and R as
the left/right widths.  Asserted via call interception because batch
frames may round/quantize the actual stored values."
  (zettel-workspace-window-test--with-temp-frame
    (let ((win (selected-window))
          (recorded nil))
      (cl-letf (((symbol-function 'set-window-fringes)
                 (lambda (w l r outside) (setq recorded (list w l r outside)))))
        (zettel-workspace-window--harden win :fringes (cons 3 7)))
      (should (equal recorded (list win 3 7 nil))))))

(ert-deftest zettel-workspace-window-test-harden-dead-window-no-error ()
  "`--harden' on a dead window is a silent no-op — defensive for callers
who race against a teardown."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((main (selected-window))
           (extra (split-window main)))
      (delete-window extra)
      ;; Each branch should be guarded; no error.
      (zettel-workspace-window--harden
       extra :dedicate t :size-fix 'width :delete-protect t
       :no-other-window t :preserve-size 'height :fringes 0)
      (should-not (window-live-p extra)))))

;;;; ---- Subset deletion ----

(ert-deftest zettel-workspace-window-test-delete-where-deletes-matching ()
  "`--delete-where' deletes windows whose PREDICATE returns non-nil."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((main (selected-window))
           (extra (split-window main)))
      ;; Predicate: every window EXCEPT the originally selected one.
      (zettel-workspace-window--delete-where
       (lambda (w) (not (eq w main)))
       :caller "test" :predicate-name "every window but main")
      (should (window-live-p main))
      (should-not (window-live-p extra)))))

(ert-deftest zettel-workspace-window-test-delete-where-skips-side-windows-by-default ()
  "`--delete-where' preserves side windows by default — this is the
side-window-aware default that stops layout-clearing commands from
trampling frame-level side-window UI elements.

Uses explicit `split-window' (not `display-buffer-pop-up-window'),
which is unreliable under `emacs -batch -Q' where window-sizing
heuristics may refuse to split."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((main  (selected-window))
           (extra (split-window main))
           (side-buf (generate-new-buffer " *test-side*"))
           (side (display-buffer-in-side-window
                  side-buf '((side . left) (slot . 0)))))
      (unwind-protect
          (progn
            (should (window-live-p extra))
            (should (window-live-p side))
            ;; Use a deterministic predicate that targets both the
            ;; deletable main (`extra') AND the side window — the side
            ;; default must still preserve `side' even though the
            ;; predicate would otherwise match it.  An all-matching
            ;; predicate is iteration-order-dependent (one of the two
            ;; main windows would be undeletable as the last main) so
            ;; we target specifically.
            (zettel-workspace-window--delete-where
             (lambda (w) (or (eq w extra) (eq w side)))
             :caller "test" :predicate-name "extra or side")
            (should-not (window-live-p extra))
            (should (window-live-p side)))
        (when (window-live-p side) (delete-window side))
        (kill-buffer side-buf)))))

(ert-deftest zettel-workspace-window-test-delete-where-can-include-side-windows ()
  "`--delete-where' with `:skip-side-windows nil' DOES delete side
windows when the caller explicitly opts in (e.g. a fullscreen toggle
that genuinely wants a single-panel frame)."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((side-buf (generate-new-buffer " *test-side-opt-in*"))
           (side (display-buffer-in-side-window
                  side-buf '((side . right) (slot . 0)))))
      (unwind-protect
          (progn
            (should (window-live-p side))
            (zettel-workspace-window--delete-where
             (lambda (w) (eq w side))
             :skip-side-windows nil
             :caller "test" :predicate-name "side")
            (should-not (window-live-p side)))
        (when (window-live-p side) (delete-window side))
        (kill-buffer side-buf)))))

(ert-deftest zettel-workspace-window-test-delete-where-never-deletes-minibuffer ()
  "`--delete-where' never deletes a minibuffer window, even when PREDICATE
matches it.  The minibuffer appears in `window-list' while a minibuffer is
active (as during the `SPC p p' picker) and `delete-window' always refuses
it — so the sweep must skip it categorically rather than attempt and warn."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((main (selected-window))
           (extra (split-window main)))
      ;; Treat EXTRA as the minibuffer window; PREDICATE matches ONLY it.
      (cl-letf (((symbol-function 'window-minibuffer-p)
                 (lambda (&optional w) (eq w extra))))
        (let ((deleted (zettel-workspace-window--delete-where (lambda (w) (eq w extra))
                                                        :caller "test" :predicate-name "extra")))
          (should (window-live-p extra))   ; excluded, not deleted
          (should-not deleted))))))         ; nothing swept

(ert-deftest zettel-workspace-window-test-delete-where-returns-deleted-list ()
  "`--delete-where' returns the list of windows it actually deleted —
caller can verify the sweep was non-empty."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((main (selected-window))
           (extra (split-window main))
           (deleted
            (zettel-workspace-window--delete-where
             (lambda (w) (eq w extra))
             :caller "test" :predicate-name "extra")))
      (should (equal deleted (list extra)))
      (should-not (window-live-p extra)))))

(ert-deftest zettel-workspace-window-test-delete-where-empty-predicate-no-op ()
  "`--delete-where' with a never-matching predicate deletes nothing
and returns an empty list."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((main (selected-window))
           (extra (split-window main))
           (deleted
            (zettel-workspace-window--delete-where (lambda (_w) nil)
                                             :caller "test" :predicate-name "nothing")))
      (should (null deleted))
      (should (window-live-p main))
      (should (window-live-p extra)))))

;;;; ---- Delete by buffer ----

(ert-deftest zettel-workspace-window-test-delete-buffer-windows-deletes-window ()
  "`--delete-buffer-windows' deletes the window showing BUF."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((buf  (generate-new-buffer " *test-target*"))
           (main (selected-window))
           (extra (split-window main)))
      (set-window-buffer extra buf)
      (unwind-protect
          (progn
            (zettel-workspace-window--delete-buffer-windows buf)
            (should-not (window-live-p extra))
            (should (window-live-p main)))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-window-test-delete-buffer-windows-deletes-side-window ()
  "`--delete-buffer-windows' deletes a side window targeting BUF —
targeting a specific buffer bypasses the side-window skip that
`--delete-where' applies by default."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((buf  (generate-new-buffer " *test-side-target*"))
           (side (display-buffer-in-side-window
                  buf '((side . left) (slot . 0)))))
      (unwind-protect
          (progn
            (should (window-live-p side))
            (should (zettel-workspace-window--side-window-p side))
            (zettel-workspace-window--delete-buffer-windows buf)
            (should-not (window-live-p side)))
        (when (window-live-p side) (delete-window side))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-window-test-delete-buffer-windows-nil-buf-noop ()
  "`--delete-buffer-windows' with a nil buffer is a no-op."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((main (selected-window))
           (extra (split-window main))
           (deleted (zettel-workspace-window--delete-buffer-windows nil)))
      (should (null deleted))
      (should (window-live-p main))
      (should (window-live-p extra)))))

(ert-deftest zettel-workspace-window-test-delete-buffer-windows-killed-buf-noop ()
  "`--delete-buffer-windows' on a killed buffer is a no-op (returns
nil) — defensive for callers passing stale buffer references."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((buf (generate-new-buffer " *test-killed*"))
           (main (selected-window))
           (extra (split-window main)))
      (kill-buffer buf)
      (let ((deleted (zettel-workspace-window--delete-buffer-windows buf)))
        (should (null deleted))
        (should (window-live-p main))
        (should (window-live-p extra))))))

(ert-deftest zettel-workspace-window-test-delete-buffer-windows-returns-deleted ()
  "`--delete-buffer-windows' returns the list of windows it deleted."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((buf  (generate-new-buffer " *test-return*"))
           (main (selected-window))
           (extra (split-window main)))
      (set-window-buffer extra buf)
      (unwind-protect
          (let ((deleted (zettel-workspace-window--delete-buffer-windows buf)))
            (should (equal deleted (list extra))))
        (kill-buffer buf)))))

;;;; ---- Benign-undeletable-error predicate ----

(ert-deftest zettel-workspace-window-test-benign-undeletable-main-window ()
  "Recognizes the main-window-of-frame error as benign."
  (should (zettel-workspace-window--benign-undeletable-error-p
           '(error "Attempt to delete main window of frame #<frame foo>"))))

(ert-deftest zettel-workspace-window-test-benign-undeletable-sole-side ()
  "Recognizes the sole-side-window error as benign."
  (should (zettel-workspace-window--benign-undeletable-error-p
           '(error "Attempt to delete sole side window of frame #<frame foo>"))))

(ert-deftest zettel-workspace-window-test-benign-undeletable-sole-ordinary ()
  "Recognizes the sole-ordinary-window error as benign."
  (should (zettel-workspace-window--benign-undeletable-error-p
           '(error "Attempt to delete sole ordinary window of frame #<frame foo>"))))

(ert-deftest zettel-workspace-window-test-benign-undeletable-unrelated-error ()
  "Unrelated errors are NOT classified as benign — they still surface."
  (should-not (zettel-workspace-window--benign-undeletable-error-p
               '(error "Some other failure"))))

(ert-deftest zettel-workspace-window-test-benign-undeletable-non-error-form ()
  "Non-error structures don't crash the predicate."
  (should-not (zettel-workspace-window--benign-undeletable-error-p nil))
  (should-not (zettel-workspace-window--benign-undeletable-error-p '(user-error "Nope"))))

;;;; ---- Restorable predicate (--panels-restorable-p) ----

(ert-deftest zettel-workspace-window-test-panels-restorable-p-live-view ()
  "A live view buffer makes the workspace's panels restorable."
  (zettel-workspace-test--with-clean-state
    (let ((buf (generate-new-buffer " *restorable-view*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :frontend-buffer buf)
            (should (zettel-workspace-window--panels-restorable-p "ws")))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-window-test-panels-restorable-p-nil-when-view-dead ()
  "A dead view buffer makes the workspace's panels non-restorable."
  (zettel-workspace-test--with-clean-state
    (let ((buf (generate-new-buffer " *restorable-view-dead*")))
      (zettel-workspace--ws-put "ws" :frontend-buffer buf)
      (kill-buffer buf)
      (should-not (zettel-workspace-window--panels-restorable-p "ws")))))

(ert-deftest zettel-workspace-window-test-panels-restorable-p-screens-placeholder-log ()
  "restorable-p emits no unroutable record for a persp placeholder ws.
The panels-open default now consults this for whatever perspective a
switch activated, including persp-mode built-ins that own no sink."
  (zettel-workspace-test--with-clean-state
    (let ((raw nil))
      (cl-letf (((symbol-function (quote zettel-workspace--log-verbose))
                 (lambda (ws &rest _)
                   (when (and (stringp ws)
                              (not (zettel-workspace--ws-log-routable-p ws))
                              (not (zettel-workspace--central-log-scope-reason ws))
                              (not (zettel-workspace--context-log-scope-reason ws)))
                     (push ws raw)))))
        (zettel-workspace-window--panels-restorable-p "main")
        (should-not raw)))))

(ert-deftest zettel-workspace-window-test-panels-restorable-p-nil-when-view-missing ()
  "A workspace with no view buffer recorded is non-restorable."
  (zettel-workspace-test--with-clean-state
    (should-not (zettel-workspace-window--panels-restorable-p "ws"))))

(ert-deftest zettel-workspace-window-test-panels-restorable-p-ignores-dead-input ()
  "A dead input buffer does not gate restorability — the mount path
recreates it (`zettel-workspace--ensure-input-buffer')."
  (zettel-workspace-test--with-clean-state
    (let ((view-buf (generate-new-buffer " *restorable-view-2*"))
          (input-buf (generate-new-buffer " *restorable-input*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws" :frontend-buffer view-buf)
            (zettel-workspace--ws-put "ws" :input-buffer input-buf)
            (kill-buffer input-buf)
            (should (zettel-workspace-window--panels-restorable-p "ws")))
        (when (buffer-live-p view-buf) (kill-buffer view-buf))))))

;;;; ---- Layout reconciliation (--ensure-layout) ----

(cl-defun zettel-workspace-window-test--run-ensure-layout
    (&key show-view show-input (current-ws "cur") kill-view eager
          in-progress setup after gate (sidebar t) sidebar-shown input-lines)
  "Drive `zettel-workspace-window--ensure-layout' over a real window layout.
Registers a view and an input buffer for workspace \"cur\", displays
the view buffer when SHOW-VIEW and the input buffer when SHOW-INPUT
(in a split below when both), kills the view buffer when KILL-VIEW,
binds the eager-open / repair-in-progress guards to EAGER /
IN-PROGRESS, reports CURRENT-WS as the active workspace, and stubs the
frontend show dispatch.  SETUP, when non-nil, is a thunk run after the
layout is built (for fixtures like a side window or another
workspace's panel); AFTER, when non-nil, is a thunk run after the
reconcile while the layout is still live (for window-liveness
assertions the temp-frame restore would otherwise destroy).  GATE, when
non-nil, is the gate the host view states for \"cur\".  SIDEBAR says
whether the sidebar's window stands (it does unless nil), and
SIDEBAR-SHOWN, a thunk, is called with each connection the sidebar was
shown on.  INPUT-LINES is the composer height the frame derives
(`zettel-workspace-window--input-height'), the input window's own body lines
when nil.
Returns the list of workspaces a repair was dispatched for."
  (let ((view-buf (generate-new-buffer " *elt-view*"))
        (input-buf (generate-new-buffer " *elt-input*"))
        (dispatched '()))
    (unwind-protect
        (zettel-workspace-test--with-clean-state
          (zettel-workspace-window-test--with-temp-frame
            (zettel-workspace--ws-put "cur" :frontend-buffer view-buf)
            (zettel-workspace--ws-put "cur" :input-buffer input-buf)
            (when show-view
              (set-window-buffer (selected-window) view-buf))
            (when show-input
              (set-window-buffer (if show-view
                                     (split-window (selected-window))
                                   (selected-window))
                                 input-buf))
            (when kill-view (kill-buffer view-buf))
            (when setup (funcall setup))
            (cl-letf (((symbol-function '+workspace-current-name)
                       (lambda () current-ws))
                      ((symbol-function 'zettel-workspace-host-state)
                       (lambda (ws) (and gate (equal ws "cur") (list :gate gate))))
                      ((symbol-function 'zettel-workspace--frontend-dispatch-show)
                       (lambda (ws) (push ws dispatched)))
                      ((symbol-function 'zettel-workspace-sidebar-view-window)
                       (lambda (&optional _frame) (and sidebar 'sidebar-window)))
                      ((symbol-function 'zettel-workspace-window--input-height)
                       (lambda (&rest _)
                         (or input-lines
                             (let ((win (get-buffer-window input-buf)))
                               (and win (zettel-workspace-window--input-body-lines win))))))
                      ((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) 'conn))
                      ((symbol-function 'zettel-workspace-sidebar-view-show)
                       (lambda () (when sidebar-shown (funcall sidebar-shown)))))
              (let ((zettel-workspace--eager-open-in-progress eager)
                    (zettel-workspace-window--ensure-layout-in-progress in-progress))
                (zettel-workspace-window--ensure-layout)))
            (when after (funcall after))
            (nreverse dispatched)))
      (when (buffer-live-p view-buf) (kill-buffer view-buf))
      (when (buffer-live-p input-buf) (kill-buffer input-buf)))))

(ert-deftest zettel-workspace-window-test-ensure-layout-restores-input-when-view-only ()
  "View window present without its input partner → a repair is
dispatched through the workspace's frontend (the input panel comes back)."
  (should (equal (zettel-workspace-window-test--run-ensure-layout :show-view t)
                 '("cur"))))

(ert-deftest zettel-workspace-window-test-ensure-layout-restores-view-when-input-only ()
  "Input window present without its view partner (view buffer live) → a
repair is dispatched through the workspace's frontend (the view comes back)."
  (should (equal (zettel-workspace-window-test--run-ensure-layout :show-input t)
                 '("cur"))))

(ert-deftest zettel-workspace-window-test-ensure-layout-noop-when-both-present ()
  "Both panel windows present → the layout already conforms and no
repair is dispatched."
  (should-not (zettel-workspace-window-test--run-ensure-layout
               :show-view t :show-input t)))

;; THE COMPOSER'S HEIGHT IS RE-ASSERTED at every reconcile: a frame change
;; after the mount (the tab bar's line appearing for a chat thread) must not
;; leave one workspace's composer taller than another's.

(ert-deftest zettel-workspace-window-test-ensure-layout-resizes-a-drifted-composer-to-the-derived-height ()
  "A composer whose height drifted from the frame's derived height is resized to
it."
  (let ((heights nil))
    (zettel-workspace-window-test--run-ensure-layout
     :show-view t :show-input t :input-lines 3
     :after (lambda ()
              (push (zettel-workspace-window--input-body-lines (get-buffer-window " *elt-input*"))
                    heights)))
    (should (equal heights '(3)))))

(ert-deftest zettel-workspace-window-test-ensure-layout-leaves-an-exact-composer-alone ()
  "A composer already at the derived height is not resized."
  (let ((before nil) (after nil))
    (zettel-workspace-window-test--run-ensure-layout
     :show-view t :show-input t
     :setup (lambda ()
              (setq before (window-pixel-height (get-buffer-window " *elt-input*"))))
     :after (lambda ()
              (setq after (window-pixel-height (get-buffer-window " *elt-input*")))))
    (should (= after before))))

(ert-deftest zettel-workspace-window-test-ensure-input-height-answers-nil-when-the-frame-refuses ()
  "A resize that leaves the height unchanged answers nil, so no reconcile loops on
it."
  (zettel-workspace-window-test--with-temp-frame
    (let ((win (split-window)))
      (cl-letf (((symbol-function 'zettel-workspace-window--input-height) (lambda (&rest _) 1))
                ((symbol-function 'zettel-workspace-window--apply-height)
                 (lambda (w &rest _) (window-total-height w))))
        (should-not (zettel-workspace-window--ensure-input-height "cur" win))))))

(ert-deftest zettel-workspace-window-test-ensure-input-height-answers-non-nil-when-it-resized ()
  "A resize that moves the height answers non-nil."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((win (split-window))
           (target (1+ (zettel-workspace-window--input-body-lines win))))
      (cl-letf (((symbol-function 'zettel-workspace-window--input-height) (lambda (&rest _) target)))
        (should (zettel-workspace-window--ensure-input-height "cur" win))))))

;; A POPUP STANDS IN FOR THE VIEW (popup.el): the lone composer it leaves is
;; the popup's layout, not a view gone missing.

(ert-deftest zettel-workspace-window-test-ensure-layout-noop-when-a-popup-stands-in-for-the-view ()
  "A popup in the view's window beside the composer → no repair is dispatched."
  (let ((popup (generate-new-buffer " *elt-popup*")))
    (unwind-protect
        (should-not (zettel-workspace-window-test--run-ensure-layout
                     :show-view t :show-input t
                     :setup (lambda ()
                              (cl-letf (((symbol-function 'zettel-workspace--ws-current-name)
                                         (lambda () nil)))
                                (zettel-workspace-popup-show popup)))))
      (when (buffer-live-p popup)
        (with-current-buffer popup (setq zettel-workspace-popup--stand-in nil))
        (kill-buffer popup)))))

(defmacro zettel-workspace-window-test--with-line-height (height &rest body)
  "Run BODY with the composer's text line reading HEIGHT pixels."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace-window--input-line-pixels) (lambda (&optional _f) ,height)))
     ,@body))

(defmacro zettel-workspace-window-test--with-hand-composer (&rest body)
  "Run BODY with `win' a program-sized, input-mode composer of 6 lines.
`window-min-height' is 1 so a test may resize the composer as far down as
it needs."
  (declare (indent 0))
  `(zettel-workspace-window-test--with-temp-frame
     (zettel-workspace-window-test--with-fresh-height-cache
       (let ((buf (generate-new-buffer " *elt-hand*"))
             (window-min-height 1))
         (unwind-protect
             (let ((win (split-window nil -6 'below)))
               (with-current-buffer buf (zettel-workspace-input-mode))
               (set-window-buffer win buf)
               (set-frame-parameter nil zettel-workspace-window--input-height-parameter
                                    (cons (cons (frame-height) nil) 6))
               (zettel-workspace-window--apply-height win 6 "ws")
               ,@body)
           (kill-buffer buf))))))

(ert-deftest zettel-workspace-window-test-the-grow-to-fit-feature-is-gone ()
  "Neither the fit entry points nor the growth ceiling exist."
  (dolist (sym '(zettel-workspace-window-fit-input
                 zettel-workspace-window--input-content-lines
                 zettel-workspace-window--input-target-height
                 zettel-workspace--input-fit-on-change))
    (should-not (fboundp sym)))
  (should-not (boundp 'zettel-workspace-input-max-height-factor)))

(ert-deftest zettel-workspace-window-test-apply-height-re-preserves-a-preserved-height ()
  "A resize of a window whose height is preserved preserves the new height."
  (zettel-workspace-window-test--with-temp-frame
    (let ((win (split-window nil -4 'below)))
      (window-preserve-size win nil t)
      (zettel-workspace-window--apply-height win 6 "ws")
      (should (= (window-body-height win t) (window-preserved-size win nil))))))

(ert-deftest zettel-workspace-window-test-apply-height-leaves-an-unpreserved-height-unpreserved ()
  "A resize of a window with no preserved height preserves none."
  (zettel-workspace-window-test--with-temp-frame
    (let ((win (split-window nil -4 'below)))
      (zettel-workspace-window--apply-height win 6 "ws")
      (should-not (window-preserved-size win nil)))))

;; THE SIDEBAR STANDS WITH THE PANELS (sidebar-view.el).

(ert-deftest zettel-workspace-window-test-ensure-layout-shows-a-missing-sidebar-beside-the-panels ()
  "Both panels on screen without the sidebar's window → the sidebar is shown."
  (let ((shown nil))
    (zettel-workspace-window-test--run-ensure-layout
     :show-view t :show-input t :sidebar nil
     :sidebar-shown (lambda () (push 'shown shown)))
    (should (equal shown '(shown)))))

(ert-deftest zettel-workspace-window-test-ensure-layout-shows-a-missing-sidebar-beside-a-gated-view ()
  "A gated view standing alone without the sidebar's window → the sidebar is shown."
  (let ((shown nil))
    (zettel-workspace-window-test--run-ensure-layout
     :show-view t :sidebar nil :gate '(:arm :cold-gate :value nil)
     :sidebar-shown (lambda () (push 'shown shown)))
    (should (equal shown '(shown)))))

(ert-deftest zettel-workspace-window-test-ensure-layout-leaves-a-standing-sidebar-alone ()
  "Panels and sidebar all on screen → the sidebar is not shown again."
  (let ((shown nil))
    (zettel-workspace-window-test--run-ensure-layout
     :show-view t :show-input t
     :sidebar-shown (lambda () (push 'shown shown)))
    (should-not shown)))

(ert-deftest zettel-workspace-window-test-ensure-layout-shows-no-sidebar-without-panels ()
  "No panels on screen (a hidden workspace) → the sidebar is not shown."
  (let ((shown nil))
    (zettel-workspace-window-test--run-ensure-layout
     :sidebar nil
     :sidebar-shown (lambda () (push 'shown shown)))
    (should-not shown)))

(ert-deftest zettel-workspace-window-test-ensure-layout-noop-when-neither-present ()
  "Neither panel window present (hidden/closed workspace) → no repair;
a deliberately hidden workspace is never resurrected."
  (should-not (zettel-workspace-window-test--run-ensure-layout)))

(ert-deftest zettel-workspace-window-test-ensure-layout-leaves-side-window-untouched ()
  "A side window beside a view-only drift is not disturbed: the
repair dispatches and the side window survives the reconcile."
  (let ((side-buf (generate-new-buffer " *elt-side*"))
        (side-win nil))
    (unwind-protect
        (should (equal
                 (zettel-workspace-window-test--run-ensure-layout
                  :show-view t
                  :setup (lambda ()
                           (setq side-win
                                 (display-buffer-in-side-window
                                  side-buf '((side . left) (slot . 0)))))
                  :after (lambda ()
                           (should (window-live-p side-win))))
                 '("cur")))
      (kill-buffer side-buf))))

(ert-deftest zettel-workspace-window-test-ensure-layout-ignores-other-workspace-panels ()
  "Another workspace's half-present panel never triggers a repair —
reconciliation is scoped to the current workspace's own pair."
  (let ((other-buf (generate-new-buffer " *elt-other-input*")))
    (unwind-protect
        (should-not
         (zettel-workspace-window-test--run-ensure-layout
          :setup (lambda ()
                   (zettel-workspace--ws-put "other" :input-buffer other-buf)
                   (set-window-buffer (selected-window) other-buf))))
      (kill-buffer other-buf))))

(ert-deftest zettel-workspace-window-test-ensure-layout-noop-without-workspace ()
  "No current workspace → no repair even when a drift is on the frame."
  (should-not (zettel-workspace-window-test--run-ensure-layout
               :show-view t :current-ws nil)))

(ert-deftest zettel-workspace-window-test-ensure-layout-noop-during-eager-open ()
  "An eager-open build in flight suppresses the reconcile — the mount
lays the panels out itself and a repair would fight it."
  (should-not (zettel-workspace-window-test--run-ensure-layout
               :show-view t :eager t)))

(ert-deftest zettel-workspace-window-test-ensure-layout-noop-when-repair-in-flight ()
  "A repair already dispatching suppresses a nested reconcile pass."
  (should-not (zettel-workspace-window-test--run-ensure-layout
               :show-view t :in-progress t)))

(ert-deftest zettel-workspace-window-test-ensure-layout-skips-dead-view-buffer ()
  "Input window present but the view buffer dead → no repair; remounting
a view would mean creating a webview/session from a window-change hook."
  (should-not (zettel-workspace-window-test--run-ensure-layout
               :show-input t :kill-view t)))

;;;; ---- delete-where: benign-error suppression ----

(ert-deftest zettel-workspace-window-test-delete-where-skips-main-window-quietly ()
  "Regression for `SPC w f' in Zettel: when iteration reaches a
window that has collapsed to the sole main-area window, `delete-window'
errors with 'Attempt to delete main window of frame', and the old
code dumped that into *Messages* via `message'.  After the fix, the
sweep swallows the structural error and produces no `[zettel]
window--delete-where: could not delete' message."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((side-buf (generate-new-buffer " *test-side*"))
           (main-buf (generate-new-buffer " *test-main*"))
           (side-win (display-buffer-in-side-window
                      side-buf '((side . left) (slot . 0)))))
      (set-window-buffer (selected-window) main-buf)
      (unwind-protect
          (let* ((captured nil)
                 (orig-message (symbol-function 'message)))
            (cl-letf (((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (let ((s (apply #'format fmt args)))
                           (when (string-match-p "could not delete" s)
                             (push s captured))
                           (apply orig-message fmt args)))))
              ;; Sweep targets `main-buf' — it's the only main-area window
              ;; with the side window present, so `delete-window' refuses
              ;; it as the frame's main window.  We want the sweep to
              ;; recognize that and stay silent.
              (zettel-workspace-window--delete-where
               (lambda (win) (eq (window-buffer win) main-buf))
               :caller "test" :predicate-name "main-buf")
              (should-not captured)))
        (when (window-live-p side-win) (delete-window side-win))
        (kill-buffer side-buf)
        (kill-buffer main-buf)))))

(ert-deftest zettel-workspace-window-test-delete-where-still-logs-unrelated-errors ()
  "Sanity: non-structural errors from `delete-window' still get logged.
Stubs `delete-window' to throw an unrelated error so we exercise the
non-benign branch without needing a window state that produces one
naturally."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((other-buf (generate-new-buffer " *test-other*"))
           (other-win (split-window (selected-window))))
      (set-window-buffer other-win other-buf)
      (unwind-protect
          (let ((captured nil)
                (orig-message (symbol-function 'message)))
            (cl-letf (((symbol-function 'delete-window)
                       (lambda (&rest _) (error "Synthetic unrelated failure")))
                      ((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (let ((s (apply #'format fmt args)))
                           (when (string-match-p "could not delete" s)
                             (push s captured))
                           (apply orig-message fmt args)))))
              (zettel-workspace-window--delete-where
               (lambda (win) (eq win other-win))
               :caller "test" :predicate-name "other-win")
              (should captured)))
        (when (window-live-p other-win)
          (ignore-errors (delete-window other-win)))
        (kill-buffer other-buf)))))

;;;; ---- delete-where: every record names its sweep ----

(ert-deftest zettel-workspace-window-test-delete-where-unnamed-sweep-fails-hard ()
  "A sweep that does not name its caller and predicate is refused."
  (zettel-workspace-window-test--with-temp-frame
    (let ((fatals nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-fatal) (zettel-workspace-test--fatal-into fatals)))
        ;; Act
        (should-error (zettel-workspace-window--delete-where (lambda (_w) nil)))
        ;; Assert
        (should (string-search "window--delete-where: unnamed sweep caller=nil predicate=nil"
                               (car fatals)))))))

(ert-deftest zettel-workspace-window-test-delete-where-failure-names-caller-predicate-and-buffer ()
  "A failed delete is warned naming the sweep, its predicate and the window='s
buffer.
2026-10-26: \"Deletion failed\" on an `*agent-frontend-...*' window named
neither the caller nor the predicate."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((other-buf (generate-new-buffer " *test-named-sweep*"))
           (other-win (split-window (selected-window)))
           (warns nil))
      (set-window-buffer other-win other-buf)
      (unwind-protect
          (cl-letf (((symbol-function 'delete-window)
                     (lambda (&rest _) (error "Deletion failed")))
                    ((symbol-function 'zettel-workspace--emit-warn)
                     (zettel-workspace-test--record-into warns)))
            ;; Act
            (zettel-workspace-window--delete-where
             (lambda (win) (eq win other-win))
             :caller "sync-panels" :predicate-name "orphaned panel")
            ;; Assert
            (should (seq-some
                     (lambda (text)
                       (string-search
                        "could not delete caller=sync-panels predicate=orphaned panel"
                        text))
                     warns))
            (should (seq-some (lambda (text) (string-search "buffer= *test-named-sweep*" text))
                              warns)))
        (when (window-live-p other-win)
          (ignore-errors (delete-window other-win)))
        (kill-buffer other-buf)))))

(ert-deftest zettel-workspace-window-test-delete-where-begin-names-caller-and-predicate ()
  "The sweep\='s first record names who asked and what it matches."
  (zettel-workspace-window-test--with-temp-frame
    (let ((logs nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                 (zettel-workspace-test--record-into logs)))
        ;; Act
        (zettel-workspace-window--delete-where (lambda (_w) nil)
                                         :caller "clear-main-area-for-panels"
                                         :predicate-name "every window but the selected one"))
      ;; Assert
      (should (seq-some
               (lambda (text)
                 (string-search
                  "begin caller=clear-main-area-for-panels predicate=every window but the selected one"
                  text))
               logs)))))

;;;; ---- Panel-finder log routing ----

(ert-deftest zettel-workspace-test-window-panel-window-placeholder-logs-globally ()
  "Asking about a persp PLACEHOLDER's panel asks for the central sink explicitly.
The workspace-switch path queries this finder for whatever perspective
persp-mode activated, and \"main\"/\"none\" own no durable log sink.  A bare
nil scope would leave the record to the ambient log context, and outside
one that is a routing error."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((logged 'no-record))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log-verbose)
                 (lambda (ws &rest _)
                   (when (eq logged 'no-record) (setq logged ws)))))
        ;; Act
        (zettel-workspace-window--panel-window :input "main"))
      ;; Assert
      (should (eq logged zettel-workspace--global-log-scope)))))

(defmacro zettel-workspace-window-test--capturing-log-outside-context (current-ws records unroutable &rest body)
  "Run BODY through the real logging ladder outside every log context.
The current perspective reads as CURRENT-WS, no request or buffer owns the
record, and durable writes persist at debug.  Each written record's text is
pushed onto RECORDS and each workspace the ladder could not route onto
UNROUTABLE, both oldest first once BODY returns.  RECORDS and UNROUTABLE
are the caller's own variables, so they hold the captures afterwards."
  (declare (indent 3))
  `(let ((zettel-workspace--log-context-workspace nil)
         (zettel-workspace-log-to-file t)
         (zettel-workspace-log-file-level 'debug))
     (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () ,current-ws))
               ((symbol-function 'zettel-workspace--buffer-owner) (lambda (_buffer) nil))
               ((symbol-function 'zettel-workspace--do-log-to-file)
                (lambda (text &rest _args) (push text ,records)))
               ((symbol-function 'zettel-workspace--note-unroutable-log-workspace)
                (lambda (ws) (push ws ,unroutable))))
       (setq ,records nil
             ,unroutable nil)
       ,@body
       (setq ,records (nreverse ,records)
             ,unroutable (nreverse ,unroutable)))))

(defun zettel-workspace-window-test--record-matching (records regexp)
  "Return the first record text in RECORDS whose content matches REGEXP."
  (seq-find (lambda (text) (string-match-p regexp text)) records))

(ert-deftest zettel-workspace-test-window-panel-window-without-workspace-raises-no-routing-error ()
  "With no workspace current at all, the finder's records route centrally.
Before the fix the finder's scope was nil, and outside a log context nil
has nowhere to go, so the ladder raised `log-routing-error'."
  (zettel-workspace-test--with-clean-state
    (let (records unroutable)
      ;; Arrange / Act
      (zettel-workspace-window-test--capturing-log-outside-context nil records unroutable
        (should-not (zettel-workspace-window--panel-window :view)))
      ;; Assert
      (should-not unroutable)
      (should-not (zettel-workspace-window-test--record-matching records "log-routing-error")))))

(ert-deftest zettel-workspace-test-window-panel-window-without-workspace-records-the-lookup ()
  "With no workspace current, the finder's own record still reaches the log."
  (zettel-workspace-test--with-clean-state
    (let (records unroutable)
      ;; Arrange / Act
      (zettel-workspace-window-test--capturing-log-outside-context nil records unroutable
        (zettel-workspace-window--panel-window :view))
      ;; Assert
      (should (zettel-workspace-window-test--record-matching
               records "window--panel-window: ws=nil kind=:view buffer=nil")))))

(ert-deftest zettel-workspace-test-window-panel-buffer-without-workspace-raises-no-routing-error ()
  "`--panel-buffer' with no workspace current answers nil and routes centrally."
  (zettel-workspace-test--with-clean-state
    (let (records unroutable)
      ;; Arrange / Act
      (zettel-workspace-window-test--capturing-log-outside-context nil records unroutable
        (should-not (zettel-workspace-window--panel-buffer :input)))
      ;; Assert
      (should-not unroutable)
      (should (zettel-workspace-window-test--record-matching
               records "window--panel-buffer: ws=nil kind=:input key=:input-buffer"))
      (should-not (zettel-workspace-window-test--record-matching records "log-routing-error")))))

(ert-deftest zettel-workspace-test-window-panel-window-main-outside-context-raises-no-routing-error ()
  "The startup shape: \"main\" is current and no log context is bound.
This is the sidebar's offset (`zettel-workspace-sidebar-view-tell-offset') on
`window-size-change-functions', asking for the view window right after
startup activated persp-mode's \"main\" (2026-11-02)."
  (zettel-workspace-test--with-clean-state
    (let (records unroutable)
      ;; Arrange / Act
      (zettel-workspace-window-test--capturing-log-outside-context "main" records unroutable
        (should-not (zettel-workspace-window--panel-window :view)))
      ;; Assert
      (should-not unroutable)
      (should-not (zettel-workspace-window-test--record-matching records "log-routing-error")))))

(ert-deftest zettel-workspace-test-window-panel-window-main-outside-context-records-the-lookup ()
  "The startup shape's finder records name \"main\" in their text."
  (zettel-workspace-test--with-clean-state
    (let (records unroutable)
      ;; Arrange / Act
      (zettel-workspace-window-test--capturing-log-outside-context "main" records unroutable
        (zettel-workspace-window--panel-window :view))
      ;; Assert
      (should (zettel-workspace-window-test--record-matching
               records "window--panel-buffer: ws=main kind=:view key=:frontend-buffer"))
      (should (zettel-workspace-window-test--record-matching
               records "window--panel-window: ws=main kind=:view")))))

(ert-deftest zettel-workspace-test-window-panel-window-routable-ws-keeps-attribution ()
  "Asking about a REAL workspace's panel keeps the record attributed to it."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((project (make-temp-file "zettel-workspace-panel-route-" t))
          (logged 'no-record))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws1" :project-dir project)
            (cl-letf (((symbol-function 'zettel-workspace--emit-log-verbose)
                       (lambda (ws &rest _)
                         (when (eq logged 'no-record) (setq logged ws)))))
              ;; Act
              (zettel-workspace-window--panel-window :input "ws1")))
        (delete-directory project t))
      ;; Assert
      (should (equal logged "ws1")))))

;;;; ---- Saving and restoring a layout ----

(ert-deftest zettel-workspace-test-window-restore-configuration-clears-a-side-gained-after-the-save ()
  "A window that became a side window after the save comes back a plain window.
The 2026-11-02 shape: the frame was saved as one window, the sidebar then
took that window object, and the restore kept its `window-side'."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-window-test--with-temp-frame
      ;; Arrange
      (let* ((win (selected-window))
             (config (zettel-workspace-window--save-configuration)))
        (set-window-parameter win 'window-side 'left)
        (set-window-parameter win 'no-other-window t)
        ;; Act
        (zettel-workspace-window--restore-configuration config "ws")
        ;; Assert
        (should-not (window-parameter win 'window-side))
        (should-not (window-parameter win 'no-other-window))))))

(ert-deftest zettel-workspace-test-window-restore-configuration-puts-back-a-saved-parameter ()
  "A layout parameter the save recorded is restored to its saved value."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-window-test--with-temp-frame
      ;; Arrange
      (let ((win (selected-window)))
        (unwind-protect
            (progn
              (set-window-parameter win 'no-other-window t)
              (let ((config (zettel-workspace-window--save-configuration)))
                (set-window-parameter win 'no-other-window nil)
                ;; Act
                (zettel-workspace-window--restore-configuration config "ws"))
              ;; Assert
              (should (eq (window-parameter win 'no-other-window) t)))
          (set-window-parameter win 'no-other-window nil))))))

(ert-deftest zettel-workspace-test-window-restore-configuration-restores-the-saved-windows ()
  "The restore puts the saved window tree back."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-window-test--with-temp-frame
      ;; Arrange
      (let ((config (zettel-workspace-window--save-configuration)))
        (split-window)
        ;; Act
        (zettel-workspace-window--restore-configuration config "ws")
        ;; Assert
        (should (= (length (window-list nil 'nomini)) 1))))))

(ert-deftest zettel-workspace-test-window-restore-configuration-leaves-the-mini-window-alone ()
  "The restore leaves the mini-window showing what it shows now.
The 2026-11-24 shape: a layout saved while a minibuffer was active put
that empty minibuffer back in the mini-window after it had exited."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-window-test--with-temp-frame
      ;; Arrange
      (let* ((mini (minibuffer-window))
             (before (window-buffer mini))
             (saved-with (get-buffer-create " *zettel-workspace-test-saved-mini*"))
             (now-shown (get-buffer-create " *zettel-workspace-test-current-mini*")))
        (unwind-protect
            (progn
              (set-window-buffer mini saved-with)
              (let ((config (zettel-workspace-window--save-configuration)))
                (set-window-buffer mini now-shown)
                ;; Act
                (zettel-workspace-window--restore-configuration config "ws"))
              ;; Assert
              (should (eq (window-buffer mini) now-shown)))
          (set-window-buffer mini before)
          (kill-buffer saved-with)
          (kill-buffer now-shown))))))

(ert-deftest zettel-workspace-test-window-restore-configuration-records-the-restore ()
  "The restore is recorded through the canonical logger, centrally for \"main\"."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-window-test--with-temp-frame
      ;; Arrange
      (let ((config (zettel-workspace-window--save-configuration))
            (records nil))
        (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                   (lambda (ws fmt &rest args) (push (list ws (zettel-workspace-log-site-render fmt args)) records))))
          ;; Act
          (zettel-workspace-window--restore-configuration config "main"))
        ;; Assert
        (should (seq-find (lambda (record)
                            (and (eq (car record) zettel-workspace--global-log-scope)
                                 (string-match-p "window--restore-configuration: .* windows=1 "
                                                 (cadr record))))
                          records))))))

(ert-deftest zettel-workspace-test-window-with-layout-parameters-makes-each-persistent ()
  "Inside the binding every layout parameter is persistent."
  (let ((inside (zettel-workspace-window--with-layout-parameters
                 (lambda () window-persistent-parameters))))
    (dolist (param zettel-workspace-window--layout-parameters)
      (should (cdr (assq param inside))))))

(ert-deftest zettel-workspace-test-window-with-layout-parameters-leaves-the-global-alone ()
  "The binding does not outlive its call."
  (let ((before window-persistent-parameters))
    (zettel-workspace-window--with-layout-parameters #'ignore)
    (should (equal window-persistent-parameters before))))

;;; test-window.el ends here

;;;; ---- Deletion, or its structural substitute ----

(ert-deftest zettel-workspace-window-test-delete-or-neutralize-deletes-a-deletable-window ()
  "A window that can be deleted is deleted, and reports `deleted'."
  (zettel-workspace-window-test--with-temp-frame
    (let* ((buf (generate-new-buffer " *test-neutralize-a*"))
           (main (selected-window))
           (extra (split-window main)))
      (set-window-buffer extra buf)
      (unwind-protect
          (progn
            ;; Act
            (should (eq (zettel-workspace-window--delete-or-neutralize extra) 'deleted))
            ;; Assert
            (should-not (window-live-p extra))
            (should (window-live-p main)))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-window-test-delete-or-neutralize-switches-the-sole-window ()
  "The frame's sole window is switched to the fallback, never deleted."
  (zettel-workspace-window-test--with-temp-frame
    (let ((buf (generate-new-buffer " *test-neutralize-sole*"))
          (fallback (generate-new-buffer " *test-neutralize-fallback*"))
          (sole (selected-window)))
      (unwind-protect
          (progn
            (set-window-buffer sole buf)
            ;; Act
            (should (eq (zettel-workspace-window--delete-or-neutralize sole fallback)
                        'neutralized))
            ;; Assert — the window survives and no longer shows the retired buffer.
            (should (window-live-p sole))
            (should (eq (window-buffer sole) fallback)))
        (kill-buffer buf)
        (kill-buffer fallback)))))

(ert-deftest zettel-workspace-window-test-delete-or-neutralize-undedicates-a-strong-dedication ()
  "A STRONGLY dedicated sole window is un-dedicated so the switch can land."
  (zettel-workspace-window-test--with-temp-frame
    (let ((buf (generate-new-buffer " *test-neutralize-dedicated*"))
          (fallback (generate-new-buffer " *test-neutralize-fallback2*"))
          (sole (selected-window)))
      (unwind-protect
          (progn
            (set-window-buffer sole buf)
            (set-window-dedicated-p sole t)
            ;; Act
            (zettel-workspace-window--delete-or-neutralize sole fallback)
            ;; Assert
            (should-not (window-dedicated-p sole))
            (should (eq (window-buffer sole) fallback)))
        (kill-buffer buf)
        (kill-buffer fallback)))))

(ert-deftest zettel-workspace-window-test-delete-or-neutralize-signals-without-a-fallback ()
  "An undeletable window with no fallback buffer fails loudly, never silently."
  (zettel-workspace-window-test--with-temp-frame
    (let ((buf (generate-new-buffer " *test-neutralize-nofallback*"))
          (sole (selected-window)))
      (unwind-protect
          (cl-letf (((symbol-function 'doom-fallback-buffer) (lambda () nil)))
            (set-window-buffer sole buf)
            ;; Act / Assert
            (should-error (zettel-workspace-window--delete-or-neutralize sole)
                          :type 'error))
        (kill-buffer buf)))))

;;;; ---- Deletability and unhardening ----

(ert-deftest zettel-workspace-window-test-deletable-p-one-of-two-main-windows ()
  "One of two main-area windows can be deleted."
  (zettel-workspace-window-test--with-temp-frame
    ;; Arrange
    (let ((extra (split-window (selected-window))))
      ;; Act / Assert
      (should (zettel-workspace-window--deletable-p extra)))))

(ert-deftest zettel-workspace-window-test-deletable-p-sole-window ()
  "The frame's sole window cannot be deleted."
  (zettel-workspace-window-test--with-temp-frame
    ;; Act / Assert
    (should-not (zettel-workspace-window--deletable-p (selected-window)))))

(ert-deftest zettel-workspace-window-test-deletable-p-main-window-beside-side-window ()
  "The sole main-area window beside a side window cannot be deleted.
The sidebar is such a side window, so the frame is not `one-window-p',
yet `delete-window' refuses the main window (\"Attempt to delete main
window\") -- the case that aborted a switch's activation (2026-11-20)."
  (zettel-workspace-window-test--with-temp-frame
    ;; Arrange
    (let* ((main (selected-window))
           (side-buf (generate-new-buffer " *test-deletable-side*"))
           (side (display-buffer-in-side-window side-buf '((side . left) (slot . 0)))))
      (unwind-protect
          (progn
            (should (window-live-p side))
            (should-not (one-window-p))
            ;; Act / Assert
            (should-not (zettel-workspace-window--deletable-p main))
            (should-error (delete-window main)))
        (when (window-live-p side) (delete-window side))
        (kill-buffer side-buf)))))

(ert-deftest zettel-workspace-window-test-unharden-lifts-every-lock ()
  "Unhardening a window hardened by the full recipe leaves it plain."
  (zettel-workspace-window-test--with-temp-frame
    ;; Arrange
    (let ((win (split-window (selected-window))))
      (zettel-workspace-window--harden win :dedicate t :size-fix 'height
                                 :delete-protect t :preserve-size t
                                 :no-other-window t)
      ;; Act
      (zettel-workspace-window--unharden win)
      ;; Assert
      (should-not (window-dedicated-p win))
      (should-not (window-parameter win 'window-size-fixed))
      (should-not (window-parameter win 'no-delete-other-windows))
      (should-not (window-parameter win 'no-other-window))
      (should-not (window-preserved-size win t))
      (should-not (window-preserved-size win nil)))))

(ert-deftest zettel-workspace-window-test-unharden-ignores-a-dead-window ()
  "Unhardening a deleted window does nothing and does not signal."
  (zettel-workspace-window-test--with-temp-frame
    ;; Arrange
    (let ((win (split-window (selected-window))))
      (delete-window win)
      ;; Act / Assert
      (should-not (zettel-workspace-window--unharden win)))))

(ert-deftest zettel-workspace-window-test-delete-or-neutralize-asks-the-shared-helpers ()
  "The teardown asks `--unharden' and `--deletable-p', never its own recipe.
A hand-rolled check beside the helpers is how `one-window-p' came to be
asked in their place."
  (zettel-workspace-window-test--with-temp-frame
    ;; Arrange
    (let ((extra (split-window (selected-window)))
          (unhardened nil)
          (asked nil))
      (cl-letf* ((real-unharden (symbol-function 'zettel-workspace-window--unharden))
                 (real-deletable (symbol-function 'zettel-workspace-window--deletable-p))
                 ((symbol-function 'zettel-workspace-window--unharden)
                  (lambda (win) (push win unhardened) (funcall real-unharden win)))
                 ((symbol-function 'zettel-workspace-window--deletable-p)
                  (lambda (win) (push win asked) (funcall real-deletable win))))
        ;; Act
        (zettel-workspace-window--delete-or-neutralize extra))
      ;; Assert
      (should (equal unhardened (list extra)))
      (should (equal asked (list extra))))))

(ert-deftest zettel-workspace-window-test-delete-buffer-windows-switches-the-sole-window ()
  "Closing a panel that owns the frame's only window switches it, never errors."
  (zettel-workspace-window-test--with-temp-frame
    (let ((buf (generate-new-buffer " *test-sole-panel*"))
          (fallback (generate-new-buffer " *test-sole-fallback*"))
          (sole (selected-window))
          (warned nil))
      (unwind-protect
          (cl-letf (((symbol-function 'doom-fallback-buffer) (lambda () fallback))
                    ((symbol-function 'zettel-workspace--emit-warn)
                     (zettel-workspace-test--record-into warned)))
            (set-window-buffer sole buf)
            ;; Act
            (zettel-workspace-window--delete-buffer-windows buf)
            ;; Assert — no "Attempt to delete ... sole ordinary window" warning,
            ;; and the retired buffer is off screen all the same.
            (should (window-live-p sole))
            (should-not (eq (window-buffer sole) buf))
            (should-not warned))
        (kill-buffer buf)
        (kill-buffer fallback)))))

(ert-deftest zettel-workspace-window-test-delete-buffer-windows-omits-a-neutralized-window ()
  "The returned list names windows actually DELETED, not ones left standing."
  (zettel-workspace-window-test--with-temp-frame
    (let ((buf (generate-new-buffer " *test-sole-return*"))
          (fallback (generate-new-buffer " *test-sole-return-fallback*"))
          (sole (selected-window)))
      (unwind-protect
          (cl-letf (((symbol-function 'doom-fallback-buffer) (lambda () fallback)))
            (set-window-buffer sole buf)
            ;; Act / Assert
            (should-not (zettel-workspace-window--delete-buffer-windows buf)))
        (kill-buffer buf)
        (kill-buffer fallback)))))

;;;; ---- The composer's fixed height ----
;;
;; The defect these cover: the composer used to be split out at a
;; fraction of whatever window the mount happened to be splitting, so
;; its height moved with the frame's state at that instant — different
;; per workspace, and different for one workspace across a remount.

(defmacro zettel-workspace-window-test--with-fresh-height-cache (&rest body)
  "Run BODY with the frame's cached composer height cleared and restored."
  (declare (indent 0))
  `(let ((saved (frame-parameter nil zettel-workspace-window--input-height-parameter)))
     (unwind-protect
         (progn
           (set-frame-parameter nil zettel-workspace-window--input-height-parameter nil)
           ,@body)
       (set-frame-parameter nil zettel-workspace-window--input-height-parameter saved))))

(defmacro zettel-workspace-window-test--capturing-debug (&rest body)
  "Run BODY capturing the debug rung into `zettel-workspace-window-test--debug'."
  (declare (indent 0))
  `(let ((zettel-workspace-window-test--debug nil))
     (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                (zettel-workspace-test--record-into zettel-workspace-window-test--debug)))
       ,@body)))

(defvar zettel-workspace-window-test--debug nil
  "Debug records the stubbed rung received during a capture.")

(defconst zettel-workspace-window-test--unfloored-fraction 0.9
  "A composer fraction tall enough that the batch frame clears the floor.
The batch frame is short, so the default fraction plus the default
offset lands on `zettel-workspace-window--input-height-minimum', which would
hide the offset arithmetic the cases below assert.")

(defun zettel-workspace-window-test--unfloored-height ()
  "The composer height the fraction and offset alone give the selected frame."
  (+ (round (* zettel-workspace-input-height-fraction
               (window-total-height (frame-root-window))))
     zettel-workspace-input-height-line-offset))

(ert-deftest zettel-workspace-window-test-unfloored-fraction-clears-the-floor ()
  "The shared fraction leaves the batch frame's height above the floor."
  (zettel-workspace-window-test--with-temp-frame
    (let ((zettel-workspace-input-height-fraction zettel-workspace-window-test--unfloored-fraction))
      (should (> (zettel-workspace-window-test--unfloored-height)
                 zettel-workspace-window--input-height-minimum)))))

(ert-deftest zettel-workspace-window-test-input-height-is-the-declared-fraction-of-the-main-area ()
  "The composer height is the declared fraction of the main area plus the offset."
  (zettel-workspace-window-test--with-temp-frame
    (zettel-workspace-window-test--with-fresh-height-cache
      ;; Act
      (let* ((zettel-workspace-input-height-fraction zettel-workspace-window-test--unfloored-fraction)
             (lines (zettel-workspace-window--input-height)))
        ;; Assert
        (should (= lines
                   (zettel-workspace-window-test--unfloored-height)))))))

(ert-deftest zettel-workspace-window-test-input-height-default-offset-is-zero ()
  "By default the composer is exactly the fraction of the main area.
The fraction is raised so the batch frame's short height leaves the
offset clear of the floor (`zettel-workspace-window--input-height-minimum')."
  (zettel-workspace-window-test--with-temp-frame
    (zettel-workspace-window-test--with-fresh-height-cache
      ;; Arrange
      (let* ((zettel-workspace-input-height-fraction zettel-workspace-window-test--unfloored-fraction)
             (unadjusted (let ((zettel-workspace-input-height-line-offset 0))
                          (zettel-workspace-window--input-height))))
        (set-frame-parameter nil zettel-workspace-window--input-height-parameter nil)
        ;; Act
        (let ((lines (zettel-workspace-window--input-height)))
          ;; Assert
          (should (= lines unadjusted)))))))

(ert-deftest zettel-workspace-window-test-input-height-minimum-is-two-body-lines ()
  "The floor is two lines, every one of them body: the composer has no mode line."
  (should (= zettel-workspace-window--input-height-minimum 2)))

(ert-deftest zettel-workspace-window-test-input-height-ignores-the-window-being-split ()
  "A smaller host window does not shrink the composer's height.
The old mount measured the window it was splitting, which is why a
workspace mounted while the frame carried something else came out short."
  (zettel-workspace-window-test--with-temp-frame
    (zettel-workspace-window-test--with-fresh-height-cache
      ;; Arrange — the full-frame answer, then a frame split in half.
      (let ((full (zettel-workspace-window--input-height)))
        (set-frame-parameter nil zettel-workspace-window--input-height-parameter nil)
        (split-window)
        ;; Act
        (let ((halved (zettel-workspace-window--input-height)))
          ;; Assert
          (should (= halved full)))))))

(ert-deftest zettel-workspace-window-test-input-height-reuses-the-frame-cache ()
  "A second ask returns the cached line count, not a fresh derivation."
  (zettel-workspace-window-test--with-temp-frame
    (zettel-workspace-window-test--with-fresh-height-cache
      ;; Arrange
      (let ((first (zettel-workspace-window--input-height)))
        ;; Act — a changed fraction must not move an already-derived frame.
        (let* ((zettel-workspace-input-height-fraction
                (* 2 zettel-workspace-input-height-fraction))
               (second (zettel-workspace-window--input-height)))
          ;; Assert
          (should (= second first)))))))

(ert-deftest zettel-workspace-window-test-input-height-rederives-on-a-frame-geometry-change ()
  "A frame whose text height changed re-derives instead of reusing the cache."
  (zettel-workspace-window-test--with-temp-frame
    (zettel-workspace-window-test--with-fresh-height-cache
      ;; Arrange — a cache recorded against a geometry this frame no longer has.
      (set-frame-parameter nil zettel-workspace-window--input-height-parameter
                           (cons (+ 1000 (frame-height)) 99))
      ;; Act
      (let* ((zettel-workspace-input-height-fraction zettel-workspace-window-test--unfloored-fraction)
             (lines (zettel-workspace-window--input-height)))
        ;; Assert
        (should (= lines
                   (zettel-workspace-window-test--unfloored-height)))))))

(ert-deftest zettel-workspace-window-test-input-height-floors-at-the-minimum ()
  "A fraction too small to leave a usable composer is floored, not honored."
  (zettel-workspace-window-test--with-temp-frame
    (zettel-workspace-window-test--with-fresh-height-cache
      ;; Arrange / Act
      (let* ((zettel-workspace-input-height-fraction 0.001)
             (lines (zettel-workspace-window--input-height)))
        ;; Assert
        (should (= lines zettel-workspace-window--input-height-minimum))))))

(ert-deftest zettel-workspace-window-test-input-height-records-the-derivation ()
  "The derivation is on the record: an unexplained height is a logging defect."
  (zettel-workspace-window-test--with-temp-frame
    (zettel-workspace-window-test--with-fresh-height-cache
      ;; Act
      (zettel-workspace-window-test--capturing-debug
        (zettel-workspace-window--input-height)
        ;; Assert
        (should (cl-find-if
                 (lambda (m)
                   (string-prefix-p "window--input-height: source=computed" m))
                 zettel-workspace-window-test--debug))))))

(ert-deftest zettel-workspace-window-test-input-height-records-a-cache-hit ()
  "A reused height says so, so a run can tell derivation from reuse."
  (zettel-workspace-window-test--with-temp-frame
    (zettel-workspace-window-test--with-fresh-height-cache
      ;; Arrange
      (zettel-workspace-window--input-height)
      ;; Act
      (zettel-workspace-window-test--capturing-debug
        (zettel-workspace-window--input-height)
        ;; Assert
        (should (cl-find-if
                 (lambda (m)
                   (string-prefix-p "window--input-height: source=frame-cache" m))
                 zettel-workspace-window-test--debug))))))

(ert-deftest zettel-workspace-window-test-apply-height-resizes-to-the-target ()
  "A window granted fewer lines than asked for is resized to the target."
  (zettel-workspace-window-test--with-temp-frame
    ;; Arrange
    (let ((win (split-window nil -4 'below)))
      ;; Act
      (zettel-workspace-window--apply-height win 6 nil)
      ;; Assert
      (should (= (zettel-workspace-window--input-body-lines win) 6)))))

(ert-deftest zettel-workspace-window-test-apply-height-returns-the-real-height ()
  "The return value is the height the window HAS, never the one requested."
  (zettel-workspace-window-test--with-temp-frame
    ;; Arrange — a target the frame cannot possibly grant.
    (let ((win (split-window nil -4 'below)))
      ;; Act
      (let ((actual (zettel-workspace-window--apply-height win 10000 nil)))
        ;; Assert
        (should (= actual (zettel-workspace-window--input-body-lines win)))
        (should (< actual 10000))))))

(ert-deftest zettel-workspace-window-test-apply-height-records-a-refused-resize ()
  "A resize the frame refuses is recorded with the error it refused with."
  (zettel-workspace-window-test--with-temp-frame
    ;; Arrange
    (let ((win (split-window nil -4 'below)))
      ;; Act
      (zettel-workspace-window-test--capturing-debug
        (zettel-workspace-window--apply-height win 10000 nil)
        ;; Assert
        (should (cl-find-if
                 (lambda (m)
                   (string-prefix-p "window--apply-height: outcome=refused" m))
                 zettel-workspace-window-test--debug))))))

(ert-deftest zettel-workspace-window-test-apply-height-errors-on-a-dead-window ()
  "A dead window is a caller bug and surfaces as one, not as a silent no-op."
  (zettel-workspace-window-test--with-temp-frame
    ;; Arrange
    (let ((win (split-window nil -4 'below)))
      (delete-window win)
      ;; Act / Assert
      (should-error (zettel-workspace-window--apply-height win 6 nil)))))

;;;; --- The gate hides the input window --------------------------------------

(ert-deftest zettel-workspace-window-test-a-standing-gate-hides-the-input ()
  "A gate in the host view hides the workspace's input window."
  (cl-letf (((symbol-function 'zettel-workspace-host-state)
             (lambda (_ws) '(:gate (:arm :cold-gate :value nil)))))
    ;; Act / Assert
    (should (zettel-workspace-input-hidden-p "ws"))))

(ert-deftest zettel-workspace-window-test-no-gate-hides-nothing ()
  "Without a gate the input window stands."
  (cl-letf (((symbol-function 'zettel-workspace-host-state) (lambda (_ws) '(:gate nil))))
    ;; Act / Assert
    (should-not (zettel-workspace-input-hidden-p "ws"))))

(ert-deftest zettel-workspace-window-test-an-unnamed-gate-hides-the-input ()
  "A gate this build has no arm for is still a gate."
  (cl-letf (((symbol-function 'zettel-workspace-host-state)
             (lambda (_ws) '(:gate (:arm nil :value nil)))))
    ;; Act / Assert
    (should (zettel-workspace-input-hidden-p "ws"))))

(ert-deftest zettel-workspace-window-test-a-gate-going-up-remounts-without-the-input ()
  "Both windows on screen when a gate stands: the layout is remounted, so
the input window goes and the webview grows into its space."
  (should (equal (zettel-workspace-window-test--run-ensure-layout
                  :show-view t :show-input t :gate '(:arm :cold-gate :value nil))
                 '("cur"))))

(ert-deftest zettel-workspace-window-test-the-view-alone-conforms-under-a-gate ()
  "The view alone is the whole layout while a gate stands: no repair."
  (should-not (zettel-workspace-window-test--run-ensure-layout
               :show-view t :gate '(:arm :cold-gate :value nil))))

(ert-deftest zettel-workspace-window-test-a-cleared-gate-restores-the-input ()
  "With the gate gone the lone view is half a pair, and the input returns."
  (should (equal (zettel-workspace-window-test--run-ensure-layout :show-view t)
                 '("cur"))))

(ert-deftest zettel-workspace-window-test-a-gate-never-resurrects-hidden-panels ()
  "A gate on a workspace whose panels are closed lays nothing out."
  (should-not (zettel-workspace-window-test--run-ensure-layout
               :gate '(:arm :cold-gate :value nil))))

(defmacro zettel-workspace-window-test--with-gate-edges (current &rest body)
  "Run BODY with CURRENT as the workspace on screen and the reconcile recorded.
`reconciled' counts the layout reconciles; `said' holds the INFO records;
`told' holds (WS . RECONCILES-SO-FAR) for each settling of a gate's admission."
  (declare (indent 1))
  `(zettel-workspace-test--with-clean-state
     (let ((zettel-workspace-window--gates-applied (make-hash-table :test 'equal))
           (reconciled 0)
           (said nil)
           (told nil))
       (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () ,current))
                 ((symbol-function 'zettel-workspace-window-sync-gate-admission)
                  (lambda (ws) (push (cons ws reconciled) told)))
                 ((symbol-function 'zettel-workspace-window--ensure-layout)
                  (lambda () (cl-incf reconciled)))
                 ((symbol-function 'zettel-workspace--emit-info)
                  (zettel-workspace-test--record-into said)))
         ,@body))))

(ert-deftest zettel-workspace-window-test-a-gate-standing-up-on-screen-reconciles ()
  "The gate standing on the workspace on screen re-lays it out at once."
  (zettel-workspace-window-test--with-gate-edges "a"
    ;; Act
    (zettel-workspace-window-on-host-update "a" '(:gate (:arm :cold-gate :value nil)))
    ;; Assert
    (should (= reconciled 1))
    (should (equal said '("elisp.gate.standing ws=a kind=:cold-gate")))))

(ert-deftest zettel-workspace-window-test-a-gate-clearing-on-screen-reconciles ()
  "The gate going away re-lays the workspace on screen out at once."
  (zettel-workspace-window-test--with-gate-edges "a"
    ;; Arrange
    (zettel-workspace-window-on-host-update "a" '(:gate (:arm :cold-gate :value nil)))
    (setq reconciled 0 said nil)
    ;; Act
    (zettel-workspace-window-on-host-update "a" '(:gate nil))
    ;; Assert
    (should (= reconciled 1))
    (should (equal said '("elisp.gate.cleared ws=a kind=:cold-gate")))))

(ert-deftest zettel-workspace-window-test-a-gate-on-another-workspace-waits-for-its-show ()
  "A gate edge on a workspace not on screen lays nothing out now; its
next show reads the gate (`zettel-workspace--frontend-display-webview')."
  (zettel-workspace-window-test--with-gate-edges "a"
    ;; Act
    (zettel-workspace-window-on-host-update "b" '(:gate (:arm :cold-gate :value nil)))
    ;; Assert
    (should (= reconciled 0))))

(ert-deftest zettel-workspace-window-test-a-host-update-that-moves-no-gate-changes-nothing ()
  "A host push whose gate did not move (any other row or fact) is no edge."
  (zettel-workspace-window-test--with-gate-edges "a"
    ;; Arrange
    (zettel-workspace-window-on-host-update "a" '(:gate (:arm :cold-gate :value nil)))
    (setq reconciled 0 said nil)
    ;; Act
    (zettel-workspace-window-on-host-update "a" '(:gate (:arm :cold-gate :value nil) :naming (:slug "x")))
    ;; Assert
    (should (= reconciled 0))
    (should (null said))))

(ert-deftest zettel-workspace-window-test-a-gate-standing-up-is-admitted-after-the-composer-left ()
  "The gate is settled only once the reconcile took the composer off screen."
  (zettel-workspace-window-test--with-gate-edges "a"
    ;; Act
    (zettel-workspace-window-on-host-update "a" '(:gate (:arm :cold-gate :value nil)))
    ;; Assert
    (should (equal told '(("a" . 1))))))

(ert-deftest zettel-workspace-window-test-a-gate-clearing-is-withdrawn-before-the-composer-is-back ()
  "The gate is settled before the reconcile lays the composer out."
  (zettel-workspace-window-test--with-gate-edges "a"
    ;; Arrange
    (zettel-workspace-window-on-host-update "a" '(:gate (:arm :cold-gate :value nil)))
    (setq told nil reconciled 0)
    ;; Act
    (zettel-workspace-window-on-host-update "a" '(:gate nil))
    ;; Assert
    (should (equal told '(("a" . 0))))))

(ert-deftest zettel-workspace-window-test-a-gate-on-another-workspace-is-settled-too ()
  "A gate edge off screen settles that workspace's admission without a layout."
  (zettel-workspace-window-test--with-gate-edges "a"
    ;; Act
    (zettel-workspace-window-on-host-update "b" '(:gate (:arm :cold-gate :value nil)))
    ;; Assert
    (should (equal told '(("b" . 0))))))

(ert-deftest zettel-workspace-window-test-the-composer-box-is-its-lines-and-its-border ()
  "The bordered composer is its text lines plus the border's two rows."
  (zettel-workspace-window-test--with-line-height 20
    (should (= (+ 180 (* 2 zettel-workspace-input-border-width))
               (zettel-workspace-window--input-box-pixels 9)))))

(ert-deftest zettel-workspace-window-test-a-composer-buffer-shows-every-counted-border-row ()
  "The border rows counted into the height are the ones a composer draws."
  (with-temp-buffer
    (zettel-workspace-input-mode)
    (should (= zettel-workspace-window--input-border-rows
               (cl-count-if #'identity (list header-line-format mode-line-format))))))

(defmacro zettel-workspace-window-test--with-told-heights (&rest body)
  "Run BODY with `told' holding every gate height handed to the host, newest first."
  (declare (indent 0))
  `(zettel-workspace-test--with-clean-state
     (let ((told nil))
       (cl-letf (((symbol-function 'zettel-workspace-webhost-set-gate-height)
                  (lambda (pixels) (push pixels told))))
         ,@body))))

(ert-deftest zettel-workspace-window-test-the-gate-is-the-composers-bordered-box ()
  "The gate's height is the live composer window's, without the divider below it."
  (zettel-workspace-window-test--with-hand-composer
    (zettel-workspace-window-test--with-told-heights
      ;; Act
      (zettel-workspace-window-sync-gate-height)
      ;; Assert
      (should (equal told (list (- (window-pixel-height win)
                                   (window-bottom-divider-width win))))))))

(ert-deftest zettel-workspace-window-test-the-gate-height-ignores-an-unsettled-composer ()
  "A composer window off the one height never lends the gate its own."
  (zettel-workspace-window-test--with-hand-composer
    (zettel-workspace-window-test--with-told-heights
      (window-resize win 3)
      (zettel-workspace-window-sync-gate-height)
      (should (equal told (list (zettel-workspace-window--input-box-pixels 6)))))))

(defmacro zettel-workspace-window-test--with-settling (panels &rest body)
  "Run BODY with `win' the hand composer and PANELS the plist of panels on screen.
PANELS maps `:input' and `:view' to a window."
  (declare (indent 1))
  `(zettel-workspace-window-test--with-hand-composer
     (zettel-workspace-window-test--with-told-heights
       (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws"))
                 ((symbol-function 'zettel-workspace-window--panel-window)
                  (lambda (kind &optional _ws _frame) (plist-get ,panels kind))))
         ,@body))))

(ert-deftest zettel-workspace-window-test-settling-snaps-the-composer-to-the-one-height ()
  "A composer left off the one height is put back on it."
  (zettel-workspace-window-test--with-settling (list :input win)
    (window-resize win 3)
    (zettel-workspace-window-settle-input-height (selected-frame))
    (should (= 6 (zettel-workspace-window--input-body-lines win)))))

(ert-deftest zettel-workspace-window-test-settling-tells-the-gates-the-height ()
  "A settled composer's height is told to every gate."
  (zettel-workspace-window-test--with-settling (list :input win)
    (zettel-workspace-window-settle-input-height (selected-frame))
    (should (equal told (list (zettel-workspace-window--input-box-pixels 6))))))

(ert-deftest zettel-workspace-window-test-settling-under-a-gate-tells-the-height ()
  "With the view alone on screen, a gate standing, a frame resize still reaches it."
  (zettel-workspace-window-test--with-settling (list :view (selected-window))
    (zettel-workspace-window-settle-input-height (selected-frame))
    (should (equal told (list (zettel-workspace-window--input-box-pixels 6))))))

(ert-deftest zettel-workspace-window-test-settling-a-frame-without-panels-tells-nothing ()
  "A frame showing no panel says nothing about the composer's height."
  (zettel-workspace-window-test--with-settling nil
    (zettel-workspace-window-settle-input-height (selected-frame))
    (should-not told)))

(ert-deftest zettel-workspace-window-test-settling-waits-for-an-open-minibuffer ()
  "An open minibuffer takes its room from the panels, so nothing is settled."
  (zettel-workspace-window-test--with-settling (list :input win)
    (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () (selected-window))))
      (zettel-workspace-window-settle-input-height (selected-frame))
      (should-not told))))

(cl-defun zettel-workspace-window-test--gate-admission (&key gate composer)
  "What settling \"ws\"'s admission tells the webhost, in order.
GATE is whether a gate stands on it, COMPOSER whether a window shows its
composer."
  (zettel-workspace-test--with-clean-state
    (let ((told nil))
      (cl-letf (((symbol-function 'zettel-workspace-input-hidden-p) (lambda (_ws) gate))
                ((symbol-function 'zettel-workspace-window--panel-window)
                 (lambda (kind _ws frame)
                   (and (eq kind :input) (eq frame t) composer (selected-window))))
                ((symbol-function 'zettel-workspace-window-sync-gate-height)
                 (lambda (&rest _) (push 'height told)))
                ((symbol-function 'zettel-workspace-webhost-set-gate-admitted)
                 (lambda (ws admitted) (push (list ws admitted) told))))
        (zettel-workspace-window-sync-gate-admission "ws")
        (nreverse told)))))

(ert-deftest zettel-workspace-window-test-a-gate-with-no-composer-is-admitted ()
  "The composer off screen for a standing gate admits it, its height told first."
  (should (equal (zettel-workspace-window-test--gate-admission :gate t :composer nil)
                 '(height ("ws" t)))))

(ert-deftest zettel-workspace-window-test-a-gate-beside-a-composer-is-withdrawn ()
  "A composer on screen withdraws the gate, though the gate stands."
  (should (equal (zettel-workspace-window-test--gate-admission :gate t :composer t)
                 '(("ws" nil)))))

(ert-deftest zettel-workspace-window-test-no-gate-standing-is-withdrawn ()
  "With no gate standing nothing may be drawn, composer on screen or not."
  (dolist (composer '(t nil))
    (should (equal (zettel-workspace-window-test--gate-admission :gate nil :composer composer)
                   '(("ws" nil))))))

(ert-deftest zettel-workspace-window-test-every-displayed-buffer-change-settles-the-shown-gate ()
  "Whatever changes the windows, redisplay settles the shown workspace's gate."
  (zettel-workspace-test--with-clean-state
    (let ((settled nil))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws"))
                ((symbol-function 'zettel-workspace-window-sync-gate-admission)
                 (lambda (ws) (push ws settled))))
        ;; Act
        (zettel-workspace-window-sync-shown-gate (selected-frame))
        ;; Assert
        (should (equal settled '("ws")))
        (should (memq 'zettel-workspace-window-sync-shown-gate
                      (default-value 'window-buffer-change-functions)))))))

;;;; ---- Focus when the panels stand alone ----

(cl-defun zettel-workspace-window-test--run-focus-input
    (&key (show-input t) (current-ws "cur") foreign side-foreign
          select-view-after-close (calls 1))
  "Drive `zettel-workspace-window-focus-input-when-panels-alone' over a real
layout.
Shows workspace \"cur\"'s view panel with its input panel split below
(the input omitted when SHOW-INPUT is nil, the shape of a standing gate)
and selects the view window.  When FOREIGN, a third ordinary window is
split off first and the focus function runs once while it stands; when
SIDE-FOREIGN, that third window is a right side window instead (the
shape of a Doom file popup).  The foreign window is then deleted and the
view selected again, and the focus function runs CALLS times, with the
view re-selected between calls when SELECT-VIEW-AFTER-CLOSE.  Returns a
plist: :results (each call's return value), :before (the call made while
the foreign window stood), :selected (`:input', `:view' or `:other'), and
:logs (every `zettel-workspace--log' record as a formatted string)."
  (let ((view-buf (generate-new-buffer " *fi-view*"))
        (input-buf (generate-new-buffer " *fi-input*"))
        (other-buf (generate-new-buffer " *fi-other*"))
        (logs '()))
    (unwind-protect
        (zettel-workspace-test--with-clean-state
          (zettel-workspace-window-test--with-temp-frame
            (set-frame-parameter nil 'zettel-workspace-window--foreign-windows-seen nil)
            (zettel-workspace--ws-put "cur" :frontend-buffer view-buf)
            (zettel-workspace--ws-put "cur" :input-buffer input-buf)
            (let ((view-win (selected-window)))
              (set-window-buffer view-win view-buf)
              (when show-input
                (set-window-buffer (split-window view-win) input-buf))
              (cl-letf (((symbol-function '+workspace-current-name)
                         (lambda () current-ws))
                        ((symbol-function 'zettel-workspace--emit-log)
                         (zettel-workspace-test--record-into logs)))
                (let* ((other-win
                        (cond (foreign (split-window view-win nil 'right))
                              (side-foreign
                               (display-buffer-in-side-window
                                other-buf '((side . right))))))
                       (before
                        (when other-win
                          (when foreign (set-window-buffer other-win other-buf))
                          (select-window other-win)
                          (prog1 (zettel-workspace-window-focus-input-when-panels-alone)
                            (delete-window other-win)
                            (select-window view-win))))
                       (results
                        (cl-loop repeat calls
                                 collect (prog1 (zettel-workspace-window-focus-input-when-panels-alone)
                                           (when select-view-after-close
                                             (select-window view-win)))))
                       (selected (selected-window)))
                  (list :results results
                        :before before
                        :selected (cond ((eq (window-buffer selected) input-buf) :input)
                                        ((eq selected view-win) :view)
                                        (t :other))
                        :logs (nreverse logs)))))))
      (dolist (buf (list view-buf input-buf other-buf))
        (when (buffer-live-p buf) (kill-buffer buf)))
      (set-frame-parameter nil 'zettel-workspace-window--foreign-windows-seen nil))))

(ert-deftest zettel-workspace-window-test-foreign-windows-leave-out-the-sidebar ()
  "The sidebar's own side window stands with the panels and is never foreign."
  (let ((view-buf (generate-new-buffer " *fw-view*"))
        (input-buf (generate-new-buffer " *fw-input*"))
        (side-buf (generate-new-buffer " *fw-sidebar*")))
    (unwind-protect
        (zettel-workspace-test--with-clean-state
          (zettel-workspace-window-test--with-temp-frame
            (zettel-workspace--ws-put "cur" :frontend-buffer view-buf)
            (zettel-workspace--ws-put "cur" :input-buffer input-buf)
            (set-window-buffer (selected-window) view-buf)
            (set-window-buffer (split-window (selected-window)) input-buf)
            (let ((side-win (display-buffer-in-side-window side-buf '((side . left) (slot . -1)))))
              (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-window-p)
                         (lambda (win) (eq win side-win))))
                ;; Act / Assert
                (should-not (zettel-workspace-window--foreign-windows "cur"))))))
      (dolist (buf (list view-buf input-buf side-buf))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest zettel-workspace-window-test-focus-input-selects-input-after-window-closes ()
  "Closing the last non-panel window selects the input window."
  ;; Arrange / Act
  (let ((run (zettel-workspace-window-test--run-focus-input :foreign t)))
    ;; Assert
    (should (eq (plist-get run :selected) :input))
    (should (windowp (car (plist-get run :results))))))

(ert-deftest zettel-workspace-window-test-focus-input-selects-input-after-popup-closes ()
  "Closing a side-window popup (a feed link's file popup) selects the input."
  ;; Arrange / Act
  (let ((run (zettel-workspace-window-test--run-focus-input :side-foreign t)))
    ;; Assert
    (should (eq (plist-get run :selected) :input))))

(ert-deftest zettel-workspace-window-test-focus-input-noop-while-foreign-window-stands ()
  "While a non-panel window stands, focus is left where it is."
  ;; Arrange / Act
  (let ((run (zettel-workspace-window-test--run-focus-input :foreign t)))
    ;; Assert
    (should-not (plist-get run :before))))

(ert-deftest zettel-workspace-window-test-focus-input-noop-when-panels-alone-all-along ()
  "A layout that was panels-only all along keeps the view selected."
  ;; Arrange / Act
  (let ((run (zettel-workspace-window-test--run-focus-input)))
    ;; Assert
    (should (equal (plist-get run :results) '(nil)))
    (should (eq (plist-get run :selected) :view))))

(ert-deftest zettel-workspace-window-test-focus-input-edge-fires-once ()
  "After the edge moves focus, re-selecting the view is not undone."
  ;; Arrange / Act
  (let ((run (zettel-workspace-window-test--run-focus-input
              :foreign t :calls 2 :select-view-after-close t)))
    ;; Assert
    (should (windowp (nth 0 (plist-get run :results))))
    (should-not (nth 1 (plist-get run :results)))
    (should (eq (plist-get run :selected) :view))))

(ert-deftest zettel-workspace-window-test-focus-input-noop-without-input-window ()
  "Panels alone without an input window (a standing gate) select nothing."
  ;; Arrange / Act
  (let ((run (zettel-workspace-window-test--run-focus-input :foreign t :show-input nil)))
    ;; Assert
    (should (equal (plist-get run :results) '(nil)))
    (should (eq (plist-get run :selected) :view))
    (should (cl-some (lambda (line) (string-match-p "no input window" line))
                     (plist-get run :logs)))))

(ert-deftest zettel-workspace-window-test-focus-input-noop-without-workspace ()
  "No current workspace means nothing to focus."
  ;; Arrange / Act
  (let ((run (zettel-workspace-window-test--run-focus-input :foreign t :current-ws nil)))
    ;; Assert
    (should (equal (plist-get run :results) '(nil)))
    (should (eq (plist-get run :selected) :view))))

(ert-deftest zettel-workspace-window-test-focus-input-logs-the-move ()
  "Moving focus is recorded with the workspace and both windows."
  ;; Arrange / Act
  (let ((run (zettel-workspace-window-test--run-focus-input :foreign t)))
    ;; Assert
    (should (cl-some (lambda (line)
                       (string-match-p
                        "window--focus-input: ws=cur panels alone .* selecting input window=#<window .* from=#<window"
                        line))
                     (plist-get run :logs)))))

;; THE COMPOSER'S BODY IS A WHOLE NUMBER OF TEXT LINES, so Emacs never
;; scrolls its first line out of view to show the cursor on a partial one.

(ert-deftest zettel-workspace-window-test-derived-height-is-whole-lines ()
  "A composer given 3 lines at a 4-pixel line has a body of exactly 12 pixels."
  (zettel-workspace-window-test--with-hand-composer
    (zettel-workspace-window-test--with-line-height 4
      (should (= 3 (zettel-workspace-window--apply-height win 3 "ws")))
      (should (= 12 (- (window-pixel-height win)
                       (zettel-workspace-window--input-chrome-pixels win)))))))

(ert-deftest zettel-workspace-window-test-stored-size-is-applied-as-whole-lines ()
  "A stored hand-resize fraction reconciles to a body of whole lines at a 4-pixel
line."
  (zettel-workspace-window-test--with-hand-composer
    (zettel-workspace-window-test--with-line-height 4
      (let* ((base (window-total-height (frame-root-window)))
             (fraction (/ 3.0 base)))
        (cl-letf (((symbol-function 'zettel-workspace-window-sizes-get)
                   (lambda (_kind) fraction)))
          (should (zettel-workspace-window--ensure-input-height "ws" win))
          (should (= 3 (zettel-workspace-window--input-body-lines win)))
          (should (= 12 (- (window-pixel-height win)
                           (zettel-workspace-window--input-chrome-pixels win)))))))))

(ert-deftest zettel-workspace-window-test-body-stays-whole-lines-after-a-reconcile ()
  "A reconcile of a composer off its whole-line height snaps its body to the cache."
  (zettel-workspace-window-test--with-hand-composer
    (zettel-workspace-window-test--with-line-height 4
      (set-frame-parameter nil zettel-workspace-window--input-height-parameter
                           (cons (cons (frame-height) nil) 3))
      (should (zettel-workspace-window--ensure-input-height "ws" win))
      (should (= 0 (mod (- (window-pixel-height win)
                           (zettel-workspace-window--input-chrome-pixels win))
                        4)))
      (should-not (zettel-workspace-window--ensure-input-height "ws" win)))))
