;;; test-panels.el --- ERT tests for panels.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for panel/window management and entry point functions.
;;
;; Run with:
;;   emacs -batch -Q -l ert -l test-panels.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;; persp-mode's hook, bound dynamically by the snapshot-count tests that
;; drive its deactivation protocol; persp-mode itself is not loaded here.
(defvar persp-before-deactivate-functions)

;;;; ---- Tests: Input panel height ----

(ert-deftest zettel-workspace-test-panels-input-height-fraction-default ()
  "The composer defaults to the owner's resized 0.105882 of the frame's main area."
  (should (= (default-value 'zettel-workspace-input-height-fraction) 0.105882)))

(ert-deftest zettel-workspace-test-panels-input-height-line-offset-default ()
  "The composer's default fraction is already the owner's size, so no offset
applies."
  (should (= (default-value 'zettel-workspace-input-height-line-offset) 0)))

(ert-deftest zettel-workspace-test-panels-sidebar-width-fraction-default ()
  "The sidebar defaults to the owner's resized 0.177165 of the frame's width."
  (require 'sidebar-view)
  (should (= (default-value 'zettel-workspace-sidebar-view-width-fraction) 0.177165)))

;;;; ---- Tests: Panel visibility predicates ----

(ert-deftest zettel-workspace-test-panels-input-visible-p-with-visible-buffer ()
  "input-visible-p returns non-nil when the input buffer is in a window."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-buffer "*test-input*"
      (zettel-workspace--ws-put "test-ws" :input-buffer (current-buffer))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'get-buffer-window)
                 (lambda (_buf &rest _) (selected-window))))
        ;; Mock get-buffer-window: batch mode has no real display
        (should (zettel-workspace--input-visible-p))))))

(ert-deftest zettel-workspace-test-panels-input-visible-p-no-buffer ()
  "input-visible-p returns nil when no input buffer is set."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
      (should-not (zettel-workspace--input-visible-p)))))

(ert-deftest zettel-workspace-test-panels-input-visible-p-dead-buffer ()
  "input-visible-p returns nil when the input buffer has been killed."
  (zettel-workspace-test--with-clean-state
    (let ((buf (get-buffer-create "*test-dead-input*")))
      (zettel-workspace--ws-put "test-ws" :input-buffer buf)
      (kill-buffer buf)
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
        (should-not (zettel-workspace--input-visible-p))))))

(ert-deftest zettel-workspace-test-panels-view-visible-p-no-buffer ()
  "view-visible-p returns nil when no frontend (webview) buffer is set."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
      (should-not (zettel-workspace--view-visible-p)))))

(ert-deftest zettel-workspace-test-panels-panels-visible-p-both-nil ()
  "panels-visible-p returns nil when neither panel exists."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
      (should-not (zettel-workspace--panels-visible-p)))))

;;;; ---- Tests: Safe buffer name ----

(ert-deftest zettel-workspace-test-panels-safe-buffer-name-nil ()
  "safe-buffer-name returns nil for nil input."
  (should-not (zettel-workspace--safe-buffer-name nil)))

(ert-deftest zettel-workspace-test-panels-safe-buffer-name-live-buffer ()
  "safe-buffer-name returns the name for a live buffer."
  (zettel-workspace-test--with-temp-buffer "*safe-name-test*"
    (should (equal (zettel-workspace--safe-buffer-name (current-buffer))
                   "*safe-name-test*"))))

;;;; ---- Tests: Extract panel hex ----

(ert-deftest zettel-workspace-test-panels-extract-id-from-frontend-buffer ()
  "extract-panel-id returns workspace identifier from a frontend webview buffer
name."
  (should (equal (zettel-workspace--extract-panel-id "*agent-frontend-abcd1234*")
                 "abcd1234"))
  (should (equal (zettel-workspace--extract-panel-id "*agent-frontend-my-workspace*")
                 "my-workspace")))

(ert-deftest zettel-workspace-test-panels-extract-id-from-input ()
  "extract-panel-id returns workspace identifier from an input buffer name."
  (should (equal (zettel-workspace--extract-panel-id "*agent-panel-input-abcd1234*")
                 "abcd1234"))
  (should (equal (zettel-workspace--extract-panel-id "*agent-panel-input-my-workspace*")
                 "my-workspace")))

(ert-deftest zettel-workspace-test-panels-extract-id-non-agent ()
  "extract-panel-id returns nil for non-agent buffer names."
  (should-not (zettel-workspace--extract-panel-id "*scratch*"))
  (should-not (zettel-workspace--extract-panel-id "*Messages*"))
  (should-not (zettel-workspace--extract-panel-id "config.el")))

(ert-deftest zettel-workspace-test-panels-extract-id-from-titled-input ()
  "The identity segment ends at the space that introduces the display title."
  (should (equal (zettel-workspace--extract-panel-id
                  "*agent-panel-input-my-workspace Refactor the codec*")
                 "my-workspace")))

(ert-deftest zettel-workspace-test-panels-titled-input-buffer-is-an-agent-panel ()
  "A titled composer is still an agent panel to the name predicates."
  (should (zettel-workspace--agent-panel-buffer-p
           (get-buffer-create "*agent-panel-input-my-workspace Refactor the codec*"))))

(ert-deftest zettel-workspace-test-panels-partner-of-frontend-finds-the-titled-input ()
  "The partner input buffer's name is READ off the live buffer, not rebuilt."
  (zettel-workspace-test--with-temp-buffer "*agent-panel-input-abcd1234 A title*"
    (should (equal (zettel-workspace--partner-buffer-name "*agent-frontend-abcd1234*" "abcd1234")
                   "*agent-panel-input-abcd1234 A title*"))))

;;;; ---- Tests: Partner buffer name ----

(ert-deftest zettel-workspace-test-panels-partner-of-frontend-buffer ()
  "partner-buffer-name of a frontend webview buffer is the input buffer."
  (should (equal (zettel-workspace--partner-buffer-name "*agent-frontend-abcd1234*" "abcd1234")
                 "*agent-panel-input-abcd1234*")))

(ert-deftest zettel-workspace-test-panels-partner-of-input ()
  "partner-buffer-name of an input buffer is the frontend webview buffer."
  (should (equal (zettel-workspace--partner-buffer-name "*agent-panel-input-abcd1234*" "abcd1234")
                 "*agent-frontend-abcd1234*")))

;;;; ---- Tests: Orphaned panel detection (migrated) ----

(ert-deftest zettel-workspace-test-panels-orphaned-frontend-buffer-p ()
  "A frontend (webview) buffer whose input partner is not visible is orphaned."
  (zettel-workspace-test--with-clean-state
    ;; Mock: not one-window-p, no partner window visible
    (cl-letf (((symbol-function 'one-window-p) (lambda () nil))
              ((symbol-function 'get-buffer-window) (lambda (_buf) nil))
              ((symbol-function 'get-buffer) (lambda (_name) nil)))
      ;; Frontend buffer with no visible input partner is orphaned
      (should (zettel-workspace--orphaned-panel-p "*agent-frontend-abcd1234*"))
      ;; Non-agent buffers are never orphaned
      (should-not (zettel-workspace--orphaned-panel-p "*some-other*")))))

(ert-deftest zettel-workspace-test-panels-orphaned-input-p ()
  "An input buffer whose frontend partner is not visible is orphaned (no loading
placeholder)."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'one-window-p) (lambda () nil))
              ((symbol-function 'get-buffer-window) (lambda (_buf) nil))
              ((symbol-function 'get-buffer) (lambda (_name) nil)))
      ;; Input with no visible frontend partner and no loading placeholder is orphaned
      (should (zettel-workspace--orphaned-panel-p "*agent-panel-input-abcd1234*"))
      ;; Non-agent buffers are never orphaned
      (should-not (zettel-workspace--orphaned-panel-p "*scratch*")))))

(ert-deftest zettel-workspace-test-panels-orphaned-frontend-buffer-one-window ()
  "When one-window-p returns t, no panel is considered orphaned."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'one-window-p) (lambda () t)))
      (should-not (zettel-workspace--orphaned-panel-p "*agent-frontend-abcd1234*")))))

(ert-deftest zettel-workspace-test-panels-orphaned-input-with-loading ()
  "When loading placeholder buffer exists, input panel is not orphaned."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'one-window-p) (lambda () nil))
              ((symbol-function 'get-buffer-window) (lambda (_buf) nil))
              ((symbol-function 'get-buffer) (lambda (name)
                                               (when (equal name " *agent-loading*")
                                                 'fake-buffer))))
      (should-not (zettel-workspace--orphaned-panel-p "*agent-panel-input-abcd1234*")))))

(ert-deftest zettel-workspace-test-panels-orphaned-frontend-buffer-partner-visible ()
  "A frontend buffer whose input partner IS visible is not orphaned."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'one-window-p) (lambda () nil))
              ((symbol-function 'get-buffer-window)
               (lambda (buf)
                 ;; The input partner window is visible
                 (when (equal buf "*agent-panel-input-abcd1234*")
                   'fake-window))))
      (should-not (zettel-workspace--orphaned-panel-p "*agent-frontend-abcd1234*")))))

(ert-deftest zettel-workspace-test-panels-orphaned-input-partner-visible ()
  "An input buffer whose frontend (webview) partner IS visible is not orphaned."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'one-window-p) (lambda () nil))
              ((symbol-function 'get-buffer-window)
               (lambda (buf)
                 ;; The frontend partner window is visible
                 (when (equal buf "*agent-frontend-abcd1234*")
                   'fake-window)))
              ((symbol-function 'get-buffer) (lambda (_name) nil)))
      (should-not (zettel-workspace--orphaned-panel-p "*agent-panel-input-abcd1234*")))))

;;;; ---- Tests: own-panel-p ----

(ert-deftest zettel-workspace-test-panels-own-panel-p-current-ws ()
  "own-panel-p is non-nil for a panel buffer of the current workspace."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "cur")))
      (should (zettel-workspace--own-panel-p "*agent-panel-input-cur*"))
      (should (zettel-workspace--own-panel-p "*agent-frontend-cur*")))))

(ert-deftest zettel-workspace-test-panels-own-panel-p-other-ws ()
  "own-panel-p is nil for a panel buffer of a different workspace."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "cur")))
      (should-not (zettel-workspace--own-panel-p "*agent-panel-input-other*")))))

(ert-deftest zettel-workspace-test-panels-own-panel-p-non-panel ()
  "own-panel-p is nil for a non-panel buffer name."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "cur")))
      (should-not (zettel-workspace--own-panel-p "*scratch*")))))

(ert-deftest zettel-workspace-test-panels-own-panel-p-sanitized-name ()
  "own-panel-p sanitizes the current name before matching the embedded id."
  ;; Panel buffer names embed the sanitized ws name (\"my ws\" -> \"my_ws\"),
  ;; so a raw current name carrying unsafe chars must still match.
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my ws")))
      (should (zettel-workspace--own-panel-p "*agent-panel-input-my_ws*")))))

;;;; ---- Tests: sweepable-panel-p ----

(ert-deftest zettel-workspace-test-panels-sweepable-current-ws-not-sweepable ()
  "sweepable-panel-p is nil for the current workspace's own orphaned panel."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "cur"))
              ((symbol-function 'one-window-p) (lambda () nil))
              ((symbol-function 'get-buffer-window) (lambda (_buf) nil))
              ((symbol-function 'get-buffer) (lambda (_name) nil)))
      ;; orphaned-panel-p reports this input panel orphaned (no visible
      ;; partner), but it belongs to the current ws, so the sweep must
      ;; leave it alone.
      (should (zettel-workspace--orphaned-panel-p "*agent-panel-input-cur*"))
      (should-not (zettel-workspace--sweepable-panel-p "*agent-panel-input-cur*")))))

(ert-deftest zettel-workspace-test-panels-sweepable-other-ws-sweepable ()
  "sweepable-panel-p is non-nil for another workspace's orphaned panel."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "cur"))
              ((symbol-function 'one-window-p) (lambda () nil))
              ((symbol-function 'get-buffer-window) (lambda (_buf) nil))
              ((symbol-function 'get-buffer) (lambda (_name) nil)))
      (should (zettel-workspace--sweepable-panel-p "*agent-panel-input-other*")))))

(ert-deftest zettel-workspace-test-panels-sweepable-non-orphan-not-sweepable ()
  "sweepable-panel-p is nil when the panel is not orphaned."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "cur"))
              ((symbol-function 'one-window-p) (lambda () nil))
              ;; Partner webview window visible -> input panel not orphaned.
              ((symbol-function 'get-buffer-window)
               (lambda (buf) (when (equal buf "*agent-frontend-other*") 'fake-window)))
              ((symbol-function 'get-buffer) (lambda (_name) nil)))
      (should-not (zettel-workspace--sweepable-panel-p "*agent-panel-input-other*")))))

;;;; ---- Tests: sync-panels ----

(defun zettel-workspace-test--run-sync-panels (current-ws window-buffers)
  "Drive `zettel-workspace--sync-panels' over a mocked window layout.
CURRENT-WS is returned by `+workspace-current-name'.  WINDOW-BUFFERS is
an alist of (WINDOW-SYMBOL . BUFFER-NAME).  Builds the layout with real,
in-memory Emacs windows so native-compiled window primitives are never
rebound through `cl-letf' (which can trigger trampoline compilation before
the test subject runs).  Returns the labels of windows actually deleted."
  (let ((created '()))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (let ((first t)
                (window-labels '()))
            (dolist (cell window-buffers)
              (let* ((name (cdr cell))
                     (existing (get-buffer name))
                     (buf (get-buffer-create name))
                     (win (if first
                              (selected-window)
                            (split-window (selected-window)))))
                (unless existing
                  (push buf created))
                (setq first nil)
                (set-window-buffer win buf)
                (push (cons win (car cell)) window-labels)))
            (cl-letf (((symbol-function '+workspace-current-name)
                       (lambda () current-ws)))
              (zettel-workspace--sync-panels)
              (cl-loop for (win . label) in window-labels
                       unless (window-live-p win)
                       collect label))))
      (dolist (buf created)
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest zettel-workspace-test-panels-sync-keeps-current-input-when-webview-absent ()
  "sync-panels does NOT sweep the current ws input panel mid-split.
Models the regression with the input window present before its webview
partner is observable, so the current workspace's input looks orphaned
but must survive."
  (zettel-workspace-test--with-clean-state
    (should-not
     (zettel-workspace-test--run-sync-panels
      "cur"
      '((win-input . "*agent-panel-input-cur*")
        (win-control . "*agent-sync-control-cur*"))))))

(ert-deftest zettel-workspace-test-panels-sync-sweeps-orphaned-other-ws-panel ()
  "sync-panels sweeps a genuinely orphaned panel from another workspace."
  (zettel-workspace-test--with-clean-state
    (should (equal
             (zettel-workspace-test--run-sync-panels
              "cur"
              '((win-keep . "*agent-sync-control-other*")
                ;; A foreign frontend has no input partner.  Using the
                ;; frontend side keeps the predicate independent of the
                ;; global loading-placeholder buffer used by other tests.
                (win-other . "*agent-frontend-other*")))
             '(win-other)))))

(ert-deftest zettel-workspace-test-panels-sync-leaves-settled-layout-intact ()
  "sync-panels leaves a settled current ws two-window layout untouched."
  (zettel-workspace-test--with-clean-state
    (should-not
     (zettel-workspace-test--run-sync-panels
      "cur"
      '((win-input . "*agent-panel-input-cur*")
        (win-webview . "*agent-frontend-cur*"))))))

;;;; ---- Tests: on-window-change ----

(ert-deftest zettel-workspace-test-panels-on-window-change-reconciles-after-sync ()
  "on-window-change sweeps other workspaces' orphans first, then
reconciles the current workspace's own layout."
  (zettel-workspace-test--with-clean-state
    (let ((calls '()))
      (cl-letf (((symbol-function 'zettel-workspace--sync-panels)
                 (lambda () (push 'sync calls)))
                ((symbol-function 'zettel-workspace-window--ensure-layout)
                 (lambda () (push 'ensure calls)))
                ((symbol-function 'zettel-workspace-window-focus-input-when-panels-alone)
                 (lambda () (push 'focus calls))))
        (zettel-workspace--on-window-change))
      (should (equal (nreverse calls) '(sync ensure focus))))))

(ert-deftest zettel-workspace-test-panels-on-window-change-defers-while-minibuffer-active ()
  "on-window-change skips layout reconciliation while a minibuffer is
active (e.g. the `SPC p p' picker): reconciling then would churn windows
under the open picker and sweep the undeletable minibuffer window.  The
minibuffer's eventual close re-fires the hook to reconcile the settled
layout."
  (zettel-workspace-test--with-clean-state
    (let ((calls '()))
      (cl-letf (((symbol-function 'active-minibuffer-window)
                 (lambda () 'a-minibuffer-window))
                ((symbol-function 'zettel-workspace--sync-panels)
                 (lambda () (push 'sync calls)))
                ((symbol-function 'zettel-workspace-window--ensure-layout)
                 (lambda () (push 'ensure calls)))
                ((symbol-function 'zettel-workspace-window-focus-input-when-panels-alone)
                 (lambda () (push 'focus calls))))
        (zettel-workspace--on-window-change))
      (should-not calls))))

(ert-deftest zettel-workspace-test-panels-on-window-change-binds-central-scope-without-workspace ()
  "A frame-wide window callback gives every nested record a central scope."
  (zettel-workspace-test--with-clean-state
    ;; Arrange.
    (let ((captured 'unset))
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil))
                ((symbol-function 'zettel-workspace--with-log-context)
                 (lambda (workspace _request-id function)
                   (setq captured workspace)
                   (funcall function)))
                ((symbol-function 'zettel-workspace--sync-panels) #'ignore)
                ((symbol-function 'zettel-workspace-window--ensure-layout) #'ignore)
                ((symbol-function 'zettel-workspace-window-focus-input-when-panels-alone) #'ignore))
        ;; Act.
        (zettel-workspace--on-window-change))
      ;; Assert.
      (should (eq captured zettel-workspace--global-log-scope)))))

;; A window-change pass whose reconcile signals is recorded in the log and
;; signals still: its timer would otherwise leave only a *Messages* line.

(ert-deftest zettel-workspace-test-panels-on-window-change-records-a-failed-reconcile ()
  "A reconcile that signals is recorded at ERROR under the pass's scope."
  (zettel-workspace-test--with-clean-state
    (let ((errors nil))
      (cl-letf (((symbol-function 'zettel-workspace--sync-panels) #'ignore)
                ((symbol-function 'zettel-workspace-window--ensure-layout)
                 (lambda () (error "Attempt to delete main window")))
                ((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into errors)))
        ;; Act
        (ignore-errors (zettel-workspace--on-window-change)))
      ;; Assert
      (should (seq-some (lambda (text)
                          (string-prefix-p "elisp.panels.on-window-change-failed ws=" text))
                        errors))
      (should (seq-some (lambda (text) (string-search "Attempt to delete main window" text))
                        errors)))))

(ert-deftest zettel-workspace-test-panels-on-window-change-re-signals-a-failed-reconcile ()
  "A reconcile that signals still signals out of the pass."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--sync-panels) #'ignore)
              ((symbol-function 'zettel-workspace-window--ensure-layout)
               (lambda () (error "Attempt to delete main window")))
              ((symbol-function 'zettel-workspace--emit-error) #'ignore))
      ;; Act / Assert
      (should-error (zettel-workspace--on-window-change)))))

;;;; ---- Tests: Defcustom defaults ----

;;;; ---- Tests: drain-pending-show-panels ----

(ert-deftest zettel-workspace-test-panels-drain-pending-when-set-and-ready ()
  "drain-pending-show-panels dispatches through WS's frontend and clears the flag."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "test-ws" :pending-show-panels t)
    (let ((shown nil))
      (cl-letf (((symbol-function 'zettel-workspace--frontend-dispatch-show)
                 (lambda (ws) (setq shown ws))))
        (zettel-workspace--drain-pending-show-panels "test-ws")
        (should (equal shown "test-ws"))
        (should-not (zettel-workspace--ws-get "test-ws" :pending-show-panels))))))

(ert-deftest zettel-workspace-test-panels-drain-pending-shows-gui-frontend ()
  "drain-pending-show-panels shows a GUI workspace through the gui show capability."
  (zettel-workspace-test--with-clean-state
    ;; Arrange — a generated gui workspace: session booted headlessly, view
    ;; deferred to the first switch, which is where this drain runs.
    (zettel-workspace--ws-put "test-ws" :frontend 'gui)
    (zettel-workspace--ws-put "test-ws" :pending-show-panels t)
    (let ((shown nil))
      (cl-letf (((symbol-function 'zettel-workspace--gui-show)
                 (lambda (ws) (setq shown ws))))
        ;; Act
        (zettel-workspace--drain-pending-show-panels "test-ws")
        ;; Assert
        (should (equal shown "test-ws"))
        (should-not (zettel-workspace--ws-get "test-ws" :pending-show-panels))))))

(ert-deftest zettel-workspace-test-panels-drain-pending-when-not-set ()
  "drain-pending-show-panels does nothing when flag is nil."
  (zettel-workspace-test--with-clean-state
    (let ((called nil))
      (cl-letf (((symbol-function 'zettel-workspace--frontend-dispatch-show)
                 (lambda (_ws) (setq called t))))
        (zettel-workspace--drain-pending-show-panels "test-ws")
        (should-not called)))))

;;;; ---- Tests: drain-pending-magit ----

(ert-deftest zettel-workspace-test-panels-drain-pending-magit-when-set ()
  "drain-pending-magit opens magit on :project-dir and clears the flag."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "test-ws" :pending-magit t)
    (zettel-workspace--ws-put "test-ws" :project-dir "/tmp/my-worktree")
    (let ((magit-path nil)
          (dash-called nil))
      (cl-letf (((symbol-function 'magit-status-setup-buffer)
                 (lambda (path) (setq magit-path path)))
                ((symbol-function 'zettel-workspace--remove-doom-dashboard)
                 (lambda () (setq dash-called t))))
        (zettel-workspace--drain-pending-magit "test-ws")
        (should (equal magit-path "/tmp/my-worktree/"))
        (should dash-called)
        (should-not (zettel-workspace--ws-get "test-ws" :pending-magit))))))

(ert-deftest zettel-workspace-test-panels-drain-pending-magit-when-not-set ()
  "drain-pending-magit does nothing when :pending-magit flag is nil."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "test-ws" :project-dir "/tmp/my-worktree")
    (let ((magit-called nil)
          (dash-called nil))
      (cl-letf (((symbol-function 'magit-status-setup-buffer)
                 (lambda (&rest _) (setq magit-called t)))
                ((symbol-function 'zettel-workspace--remove-doom-dashboard)
                 (lambda () (setq dash-called t))))
        (zettel-workspace--drain-pending-magit "test-ws")
        (should-not magit-called)
        (should-not dash-called)))))

(ert-deftest zettel-workspace-test-panels-drain-pending-magit-only-once ()
  "drain-pending-magit is one-shot: a second activation does not reopen magit."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "test-ws" :pending-magit t)
    (zettel-workspace--ws-put "test-ws" :project-dir "/tmp/my-worktree")
    (let ((magit-call-count 0))
      (cl-letf (((symbol-function 'magit-status-setup-buffer)
                 (lambda (&rest _) (cl-incf magit-call-count)))
                ((symbol-function 'zettel-workspace--remove-doom-dashboard) #'ignore))
        (zettel-workspace--drain-pending-magit "test-ws")
        (zettel-workspace--drain-pending-magit "test-ws")
        (should (equal magit-call-count 1))))))

(ert-deftest zettel-workspace-test-panels-drain-pending-magit-windowless-when-panels-pending ()
  "drain-pending-magit leaves the window tree untouched when panels are pending.
The panels drain (which runs after this one) opens the fullscreen
layout as the sole main-area display, so the magit buffer must be
created without a window."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "test-ws" :pending-magit t)
    (zettel-workspace--ws-put "test-ws" :pending-show-panels t)
    (zettel-workspace--ws-put "test-ws" :project-dir "/tmp/my-worktree")
    (let ((windows-before (length (window-list))))
      (cl-letf (((symbol-function 'magit-status-setup-buffer)
                 (lambda (_path) (split-window)))
                ((symbol-function 'zettel-workspace--remove-doom-dashboard) #'ignore))
        (zettel-workspace--drain-pending-magit "test-ws")
        (should (equal (length (window-list)) windows-before))))))

(ert-deftest zettel-workspace-test-panels-drain-pending-magit-displays-without-panels-pending ()
  "drain-pending-magit still displays magit when no panel show is pending.
The no-agent `SPC TAB n' path has no fullscreen panels coming, so magit
remains the workspace's visible main buffer."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "test-ws" :pending-magit t)
    (zettel-workspace--ws-put "test-ws" :project-dir "/tmp/my-worktree")
    (let ((windows-before (length (window-list))))
      (unwind-protect
          (cl-letf (((symbol-function 'magit-status-setup-buffer)
                     (lambda (_path) (split-window)))
                    ((symbol-function 'zettel-workspace--remove-doom-dashboard) #'ignore))
            (zettel-workspace--drain-pending-magit "test-ws")
            (should (equal (length (window-list)) (1+ windows-before))))
        (delete-other-windows)))))

(ert-deftest zettel-workspace-test-panels-drain-pending-magit-no-project-dir ()
  "drain-pending-magit clears the flag but skips magit-status when :project-dir is
missing.
Defensive: :project-dir is always written by setup-worktree-session before
finalize returns, so this path shouldn't occur in practice — but a missing
path must not error."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "test-ws" :pending-magit t)
    (let ((magit-called nil))
      (cl-letf (((symbol-function 'magit-status-setup-buffer)
                 (lambda (&rest _) (setq magit-called t)))
                ((symbol-function 'zettel-workspace--remove-doom-dashboard) #'ignore))
        (zettel-workspace--drain-pending-magit "test-ws")
        (should-not magit-called)
        (should-not (zettel-workspace--ws-get "test-ws" :pending-magit))))))

;;;; ---- Tests: drain-pending-initial-buffers ----

(ert-deftest zettel-workspace-test-panels-drain-pending-initial-buffers-when-set ()
  "drain-pending-initial-buffers calls open-initial-buffers with WS and
:project-dir, clears the flag."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "test-ws" :pending-initial-buffers t)
    (zettel-workspace--ws-put "test-ws" :project-dir "/tmp/my-worktree")
    (let ((call-args nil))
      (cl-letf (((symbol-function 'zettel-workspace--open-initial-buffers)
                 (lambda (ws path) (setq call-args (list ws path)))))
        (zettel-workspace--drain-pending-initial-buffers "test-ws")
        (should (equal call-args '("test-ws" "/tmp/my-worktree")))
        (should-not (zettel-workspace--ws-get "test-ws" :pending-initial-buffers))))))

(ert-deftest zettel-workspace-test-panels-drain-pending-initial-buffers-when-not-set ()
  "drain-pending-initial-buffers does nothing when :pending-initial-buffers is nil."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "test-ws" :project-dir "/tmp/my-worktree")
    (let ((open-called nil))
      (cl-letf (((symbol-function 'zettel-workspace--open-initial-buffers)
                 (lambda (&rest _) (setq open-called t))))
        (zettel-workspace--drain-pending-initial-buffers "test-ws")
        (should-not open-called)))))

(ert-deftest zettel-workspace-test-panels-drain-pending-initial-buffers-only-once ()
  "drain-pending-initial-buffers is one-shot: a second activation does not re-open."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "test-ws" :pending-initial-buffers t)
    (zettel-workspace--ws-put "test-ws" :project-dir "/tmp/my-worktree")
    (let ((call-count 0))
      (cl-letf (((symbol-function 'zettel-workspace--open-initial-buffers)
                 (lambda (&rest _) (cl-incf call-count))))
        (zettel-workspace--drain-pending-initial-buffers "test-ws")
        (zettel-workspace--drain-pending-initial-buffers "test-ws")
        (should (equal call-count 1))))))

(ert-deftest zettel-workspace-test-panels-drain-pending-initial-buffers-no-project-dir ()
  "drain-pending-initial-buffers clears the flag but skips the call when
:project-dir is missing.
Defensive: :project-dir is always written by setup-worktree-session before
finalize returns, so this path shouldn't occur in practice — but a missing
path must not error."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "test-ws" :pending-initial-buffers t)
    (let ((open-called nil))
      (cl-letf (((symbol-function 'zettel-workspace--open-initial-buffers)
                 (lambda (&rest _) (setq open-called t))))
        (zettel-workspace--drain-pending-initial-buffers "test-ws")
        (should-not open-called)
        (should-not (zettel-workspace--ws-get "test-ws" :pending-initial-buffers))))))

;;;; ---- Tests: close-buffer-window ----

(ert-deftest zettel-workspace-test-panels-close-buffer-window-no-window ()
  "close-buffer-window silently does nothing when buffer has no window."
  (zettel-workspace-test--with-temp-buffer "*close-test*"
    ;; Buffer exists but is not displayed in any window (beyond selected)
    ;; This should not error
    (zettel-workspace--close-buffer-window (get-buffer "*not-a-buffer*"))))

;;;; ---- Tests: close-buffer-windows ----

(ert-deftest zettel-workspace-test-panels-close-buffer-windows-nil-args ()
  "close-buffer-windows handles nil buffers gracefully."
  (zettel-workspace-test--with-clean-state
    ;; Should not error with nil arguments
    (zettel-workspace--close-buffer-windows nil nil)))

(ert-deftest zettel-workspace-test-panels-close-buffer-windows-dead-buffer ()
  "close-buffer-windows skips dead buffers."
  (zettel-workspace-test--with-clean-state
    (let ((buf (get-buffer-create "*dead-buf-test*")))
      (kill-buffer buf)
      ;; Should not error with a dead buffer
      (zettel-workspace--close-buffer-windows buf))))

;;;; ---- Tests: sigkill-if-alive ----

(ert-deftest zettel-workspace-test-panels-sigkill-if-alive-dead-process ()
  "sigkill-if-alive does nothing for a dead (nil) process."
  ;; Should not error when process is nil / not live
  (zettel-workspace--sigkill-if-alive nil))

;;;; ---- Tests: non-agent-panel-window-p ----

;;;; ---- Tests: a gui close is a real close ----
;;
;; The bug these close: the gui branch of `--toggle' called the frontend's
;; hide capability directly, so a gui workspace put its view away with NONE
;; of the bookkeeping a close carries — no `:repl-state', so the sidebar
;; still read it as live, and on `SPC o C' no deprio and no session kill
;; either.

(ert-deftest zettel-workspace-test-panels-gui-close-tears-down-the-webview ()
  "A gui close puts the WEBVIEW away, never the vterm panels it does not have."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "test-ws" :frontend 'gui)
    (let ((hidden-ws 'unset) (vterm-hide-called 0))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'zettel-workspace--frontend-dispatch-hide)
                 (lambda (ws) (setq hidden-ws ws)))
                ((symbol-function 'zettel-workspace--hide-panels)
                 (lambda () (cl-incf vterm-hide-called))))
        (zettel-workspace--on-simple-close)
        (should (equal hidden-ws "test-ws"))
        (should (= 0 vterm-hide-called))))))

(ert-deftest zettel-workspace-test-panels-vterm-close-still-tears-down-its-panels ()
  "A vterm close is unchanged: it never routes through the frontend hide."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "test-ws" :frontend 'vterm)
    (zettel-workspace--ws-put "test-ws" :fullscreen-config 'saved-config)
    (let ((dispatched 0) (hide-called 0))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'set-window-configuration) #'ignore)
                ((symbol-function 'zettel-workspace--frontend-dispatch-hide)
                 (lambda (_ws) (cl-incf dispatched)))
                ((symbol-function 'zettel-workspace--hide-panels)
                 (lambda () (cl-incf hide-called))))
        (zettel-workspace--on-simple-close)
        (should (= 0 dispatched))
        (should (= 1 hide-called))))))

(ert-deftest zettel-workspace-test-panels-on-simple-close-with-explicit-ws ()
  "on-simple-close accepts an explicit WS argument and closes THAT workspace's
view."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((closed nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ignored"))
                ((symbol-function 'zettel-workspace--hide-panels) (lambda () nil))
                ((symbol-function 'zettel-workspace--close-view)
                 (lambda (ws _teardown) (setq closed ws))))
        ;; Act
        (zettel-workspace--on-simple-close "specific-ws")
        ;; Assert
        (should (equal closed "specific-ws"))))))

(ert-deftest zettel-workspace-test-panels-on-simple-close-writes-no-lifecycle-state ()
  "The plain close writes no state either."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
              ((symbol-function 'zettel-workspace--hide-panels) (lambda () nil))
              ((symbol-function 'zettel-workspace--frontend-dispatch-hide) #'ignore))
      ;; Act
      (zettel-workspace--on-simple-close "test-ws")
      ;; Assert
      (should-not (zettel-workspace--ws-get "test-ws" :repl-state)))))

(ert-deftest zettel-workspace-test-panels-on-simple-close-nil-ws-still-hides ()
  "on-simple-close with nil workspace hides panels but skips bookkeeping."
  (zettel-workspace-test--with-clean-state
    (let ((hide-called nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () nil))
                ((symbol-function 'zettel-workspace--hide-panels)
                 (lambda () (setq hide-called t))))
        (zettel-workspace--on-simple-close)
        (should hide-called)))))

;;;; ---- Tests: on-simple-close (no-deprio variant) ----

(ert-deftest zettel-workspace-test-panels-on-simple-close-hides-panels ()
  "on-simple-close calls hide-panels when a saved layout is restored.
The workspace declares `:frontend vterm': the teardown is dispatched
through the workspace's own frontend now, so a workspace that never says
which one it is resolves to the gui default and tears down a webview
instead — which is exactly the point of the dispatch."
  (zettel-workspace-test--with-clean-state
    (let ((hide-called 0))
      (zettel-workspace--ws-put "test-ws" :frontend 'vterm)
      (zettel-workspace--ws-put "test-ws" :fullscreen-config 'saved-config)
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'set-window-configuration) #'ignore)
                ((symbol-function 'zettel-workspace--hide-panels)
                 (lambda () (cl-incf hide-called))))
        (zettel-workspace--on-simple-close)
        (should (= 1 hide-called))))))

(ert-deftest zettel-workspace-test-panels-no-close-reorders-the-tabs ()
  "Closing the panels leaves the tab order alone: only the daemon orders tabs."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-roster--tab-order '("a" "test-ws" "b")))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'zettel-workspace--hide-panels) (lambda () nil))
                ((symbol-function 'zettel-workspace--frontend-dispatch-hide) #'ignore))
        ;; Act
        (zettel-workspace--on-simple-close)
        ;; Assert
        (should (equal zettel-workspace-roster--tab-order '("a" "test-ws" "b")))))))

(ert-deftest zettel-workspace-test-panels-the-tab-reorder-is-gone ()
  "`SPC o C' no longer pushes a tab to the back: the reorder is not defined."
  (should-not (fboundp 'zettel-workspace-workspace-push-to-back))
  (should-not (fboundp 'zettel-workspace--save-tab-index))
  (should-not (fboundp 'zettel-workspace--on-close)))

(ert-deftest zettel-workspace-test-panels-on-simple-close-exits-fullscreen-before-hide ()
  "on-simple-close restores the pre-fullscreen layout before hiding panels.
The restore must run BEFORE hide-panels so hide-panels deletes the panels
from the restored splitscreen layout rather than from the full-frame one."
  (zettel-workspace-test--with-clean-state
    (let ((order '()))
      (zettel-workspace--ws-put "test-ws" :frontend 'vterm)
      (zettel-workspace--ws-put "test-ws" :fullscreen-config 'saved-config)
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'set-window-configuration)
                 (lambda (_cfg &rest _) (push 'restore order)))
                ((symbol-function 'zettel-workspace--hide-panels)
                 (lambda () (push 'hide order))))
        (zettel-workspace--on-simple-close)
        (should (equal order '(hide restore)))))))

(ert-deftest zettel-workspace-test-panels-on-simple-close-clears-fullscreen-config ()
  "on-simple-close clears :fullscreen-config when exiting fullscreen."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "test-ws" :fullscreen-config 'saved-config)
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
              ((symbol-function 'set-window-configuration) #'ignore)
              ((symbol-function 'zettel-workspace--hide-panels) #'ignore))
      (zettel-workspace--on-simple-close)
      (should-not (zettel-workspace--ws-get "test-ws" :fullscreen-config)))))

(ert-deftest zettel-workspace-test-panels-on-simple-close-no-restore-without-config ()
  "on-simple-close does NOT call set-window-configuration when not fullscreen."
  (zettel-workspace-test--with-clean-state
    (let ((restore-called 0))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'set-window-configuration)
                 (lambda (_cfg &rest _) (cl-incf restore-called))))
        ;; No :fullscreen-config set on test-ws.
        (zettel-workspace--on-simple-close)
        (should (= 0 restore-called))))))

(ert-deftest zettel-workspace-test-panels-on-simple-close-fullscreen-leaves-work-window ()
  "on-simple-close on a fullscreen ws removes panels and leaves the work window.
End-to-end with real windows: a fullscreen layout (only the two panels)
plus a saved splitscreen config restores to work+panels, then hides the
panels, leaving just the work window — the `SPC o c' goes-away contract."
  (zettel-workspace-test--with-clean-state
    (let ((wconf (current-window-configuration))
          (work-buf (generate-new-buffer "*fsclose-work*"))
          (frontend-buf (generate-new-buffer "*agent-frontend-fsclose*"))
          (input-buf (generate-new-buffer "*agent-panel-input-fsclose*")))
      (zettel-workspace--ws-put "test-ws" :frontend 'vterm)
      (unwind-protect
          (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
            (delete-other-windows)
            (let* ((work-win (selected-window))
                   (view-win (split-window work-win nil 'right))
                   (input-win (split-window view-win nil 'below)))
              (set-window-buffer work-win work-buf)
              (set-window-buffer view-win frontend-buf)
              (set-window-buffer input-win input-buf)
              (zettel-workspace--ws-put "test-ws" :frontend-buffer frontend-buf)
              (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
              ;; Capture the splitscreen layout as the pre-fullscreen config.
              (zettel-workspace--ws-put "test-ws" :fullscreen-config
                                   (current-window-configuration))
              ;; Enter fullscreen: delete the work window, leaving only panels.
              (delete-window work-win)
              (should-not (window-live-p work-win))
              ;; SPC o c.
              (zettel-workspace--on-simple-close)
              ;; Panels are gone.
              (should-not (get-buffer-window frontend-buf))
              (should-not (get-buffer-window input-buf))
              ;; The work window's buffer is back onscreen.
              (should (get-buffer-window work-buf))
              ;; Fullscreen config was cleared.
              (should-not (zettel-workspace--ws-get "test-ws" :fullscreen-config))))
        (set-window-configuration wconf)
        (kill-buffer work-buf)
        (kill-buffer frontend-buf)
        (kill-buffer input-buf)))))

;;;; ---- Tests: restore-fullscreen-config ----

(ert-deftest zettel-workspace-test-panels-restore-fullscreen-config-restores-and-clears ()
  "restore-fullscreen-config restores the saved config and clears the flag."
  (zettel-workspace-test--with-clean-state
    (let ((restored nil))
      (zettel-workspace--ws-put "test-ws" :fullscreen-config 'saved-config)
      (cl-letf (((symbol-function 'set-window-configuration)
                 (lambda (cfg &rest _) (setq restored cfg))))
        (should (zettel-workspace--restore-fullscreen-config "test-ws"))
        (should (eq restored 'saved-config))
        (should-not (zettel-workspace--ws-get "test-ws" :fullscreen-config))))))

(ert-deftest zettel-workspace-test-panels-restore-fullscreen-config-noop-without-config ()
  "restore-fullscreen-config returns nil and does nothing with no saved config."
  (zettel-workspace-test--with-clean-state
    (let ((restore-called 0))
      (cl-letf (((symbol-function 'set-window-configuration)
                 (lambda (_cfg &rest _) (cl-incf restore-called))))
        (should-not (zettel-workspace--restore-fullscreen-config "test-ws"))
        (should (= 0 restore-called))))))

(ert-deftest zettel-workspace-test-panels-restore-fullscreen-config-drops-a-stale-config ()
  "A `delete-other-windows' over the panels leaves NO stale fullscreen config.
The composer is delete-protected, so the sweep takes the webview window
and leaves the composer standing alone.  The landing-era
`:fullscreen-config' recorded for that mount now describes a frame that
is gone, so the close drops it (returning nil, no restore) instead of
putting the landing back over whatever the user does next."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((view-buf  (get-buffer-create "*agent-frontend-stale01*"))
          (input-buf (get-buffer-create "*agent-panel-input-stale01*"))
          (restored  nil))
      (unwind-protect
          (progn
            (delete-other-windows)
            (set-window-buffer (selected-window) view-buf)
            (let ((input-win (split-window (selected-window) nil 'below)))
              (set-window-buffer input-win input-buf)
              (zettel-workspace-window--harden input-win :delete-protect t)
              (zettel-workspace--ws-put "test-ws" :frontend-buffer view-buf)
              (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
              (zettel-workspace--ws-put "test-ws" :fullscreen-config
                                  (current-window-configuration))
              (select-window input-win)
              ;; Act — the ordinary binding, pressed from the composer,
              ;; and then the user builds a window of their own on the
              ;; frame the half-torn mount left behind.
              (delete-other-windows)
              (should-not (get-buffer-window view-buf))
              (set-window-buffer (split-window (selected-window) nil 'above)
                                 (get-buffer-create "*stale-user-work*"))
              (cl-letf (((symbol-function 'set-window-configuration)
                         (lambda (cfg &rest _) (setq restored cfg))))
                ;; Assert
                (should-not (zettel-workspace--restore-fullscreen-config "test-ws"))
                (should-not restored)
                (should-not (zettel-workspace--ws-get "test-ws" :fullscreen-config)))))
        (mapc (lambda (b) (when (buffer-live-p b) (kill-buffer b)))
              (list view-buf input-buf (get-buffer "*stale-user-work*")))
        (delete-other-windows)))))

(ert-deftest zettel-workspace-test-panels-restore-fullscreen-config-keeps-a-covered-frame ()
  "A frame holding only the mount's REMAINS keeps its saved config.
The window-change reconciler repairs exactly this state
\(`zettel-workspace-window--ensure-layout'): the composer survived alone and
nothing else has taken the frame, so the layout underneath is still the
one the configuration was recorded from and the close must restore it."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((view-buf  (get-buffer-create "*agent-frontend-covered1*"))
          (input-buf (get-buffer-create "*agent-panel-input-covered1*"))
          (restored  nil))
      (unwind-protect
          (progn
            (delete-other-windows)
            (set-window-buffer (selected-window) view-buf)
            (let ((input-win (split-window (selected-window) nil 'below)))
              (set-window-buffer input-win input-buf)
              (zettel-workspace-window--harden input-win :delete-protect t)
              (zettel-workspace--ws-put "test-ws" :frontend-buffer view-buf)
              (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
              (zettel-workspace--ws-put "test-ws" :fullscreen-config 'saved-config)
              (select-window input-win)
              ;; Act — the composer is left alone, and nothing else
              ;; comes onto the frame.
              (delete-other-windows)
              (should-not (get-buffer-window view-buf))
              (cl-letf (((symbol-function 'set-window-configuration)
                         (lambda (cfg &rest _) (setq restored cfg))))
                ;; Assert
                (should (zettel-workspace--restore-fullscreen-config "test-ws"))
                (should (eq restored 'saved-config)))))
        (mapc (lambda (b) (when (buffer-live-p b) (kill-buffer b)))
              (list view-buf input-buf))
        (delete-other-windows)))))

(ert-deftest zettel-workspace-test-panels-delete-other-windows-spares-the-composer ()
  "The composer's delete protection is unchanged by the staleness rule.
`delete-other-windows' invoked from the webview window must still leave
the hardened composer window alive — that protection is what the
`:fullscreen-config' staleness rule reads, and it is not relaxed."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((view-buf  (get-buffer-create "*agent-frontend-protect1*"))
          (input-buf (get-buffer-create "*agent-panel-input-protect1*")))
      (unwind-protect
          (progn
            (delete-other-windows)
            (set-window-buffer (selected-window) view-buf)
            (let ((input-win (split-window (selected-window) nil 'below)))
              (set-window-buffer input-win input-buf)
              (zettel-workspace-window--harden input-win :delete-protect t)
              (select-window (get-buffer-window view-buf))
              ;; Act
              (delete-other-windows)
              ;; Assert
              (should (window-live-p input-win))
              (should (eq (window-buffer input-win) input-buf))))
        (mapc (lambda (b) (when (buffer-live-p b) (kill-buffer b)))
              (list view-buf input-buf))
        (delete-other-windows)))))

(ert-deftest zettel-workspace-test-panels-restore-fullscreen-config-noop-on-nil-ws ()
  "restore-fullscreen-config returns nil when WS is nil."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'set-window-configuration)
               (lambda (_cfg &rest _) (error "should not restore"))))
      (should-not (zettel-workspace--restore-fullscreen-config nil)))))

;;;; ---- Tests: simple-hide-and-preserve-status ----

(ert-deftest zettel-workspace-test-panels-simple-hide-routes-through-on-simple-close ()
  "simple-hide-and-preserve-status delegates to on-simple-close."
  (zettel-workspace-test--with-clean-state
    (let ((received-ws nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'zettel-workspace--on-simple-close)
                 (lambda (&optional ws) (setq received-ws ws))))
        (zettel-workspace--simple-hide-and-preserve-status)
        (should (equal received-ws "test-ws"))))))

(ert-deftest zettel-workspace-test-panels-simple-hide-no-workspace-errors ()
  "simple-hide-and-preserve-status errors when no workspace is active."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () nil)))
      (should-error (zettel-workspace--simple-hide-and-preserve-status)))))

;;;; ---- Tests: zettel-workspace-simple toggle ----

(ert-deftest zettel-workspace-test-panels-zettel-simple-uses-simple-hide ()
  "zettel-workspace-simple dispatches the visible-view case to simple-hide.
The webview must be both live and displayed for `zettel-workspace--toggle' to
reach the close branch (no `:always-close', so the running/open branches
are the alternative if the view isn't visible)."
  (zettel-workspace-test--with-clean-state
    (let ((frontend-buf (generate-new-buffer "*agent-frontend-test-ws*"))
          (simple-called 0)
          (full-called 0))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :frontend-buffer frontend-buf)
            (switch-to-buffer frontend-buf)
            (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                      ((symbol-function 'use-region-p) (lambda () nil))
                      ((symbol-function 'zettel-workspace--simple-hide-and-preserve-status)
                       (lambda () (cl-incf simple-called)))
                      ((symbol-function 'zettel-workspace--hide-and-preserve-status)
                       (lambda () (cl-incf full-called))))
              (zettel-workspace-simple)
              (should (= 1 simple-called))
              (should (= 0 full-called))))
        (kill-buffer frontend-buf)))))

(ert-deftest zettel-workspace-test-panels-zettel-uses-full-hide ()
  "zettel (deprio variant) dispatches the visible-view case to hide-and-preserve."
  (zettel-workspace-test--with-clean-state
    (let ((frontend-buf (generate-new-buffer "*agent-frontend-test-ws*"))
          (simple-called 0)
          (full-called 0))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :frontend-buffer frontend-buf)
            (switch-to-buffer frontend-buf)
            (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                      ((symbol-function 'use-region-p) (lambda () nil))
                      ((symbol-function 'zettel-workspace--simple-hide-and-preserve-status)
                       (lambda () (cl-incf simple-called)))
                      ((symbol-function 'zettel-workspace--hide-and-preserve-status)
                       (lambda () (cl-incf full-called))))
              (zettel-workspace)
              (should (= 0 simple-called))
              (should (= 1 full-called))))
        (kill-buffer frontend-buf)))))

;;;; ---- Tests: hide-and-preserve-status ----

(ert-deftest zettel-workspace-test-panels-hide-and-preserve-no-workspace-errors ()
  "hide-and-preserve-status errors when no workspace is active."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () nil)))
      (should-error (zettel-workspace--hide-and-preserve-status)))))

(ert-deftest zettel-workspace-test-panels-hide-and-preserve-routes-through-on-simple-close ()
  "hide-and-preserve-status puts the view away through the one close."
  (zettel-workspace-test--with-clean-state
    (let ((on-close-ws nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'zettel-workspace--on-simple-close)
                 (lambda (&optional ws) (setq on-close-ws ws)))
                ((symbol-function 'zettel-workspace--ws-frontend)
               (lambda (_ws) (zettel-workspace-frontend-create
                              :name 'probe :open-fn #'ignore
                              :kill-fn #'ignore :running-p-fn #'ignore
                              :supported-backends '(claude)))))
        (zettel-workspace--hide-and-preserve-status)
        (should (equal on-close-ws "test-ws"))))))

;;;; ---- Tests: deferred macro ----

(ert-deftest zettel-workspace-test-panels-deferred-debounces ()
  "The deferred macro cancels a pending timer and schedules a new one."
  (zettel-workspace-test--with-clean-state
    (let ((test-timer nil)
          (call-count 0))
      (let ((debounced (zettel-workspace--deferred test-timer
                         (lambda () (cl-incf call-count)))))
        ;; Call twice rapidly; the first timer should be cancelled
        (funcall debounced)
        (should test-timer)
        (let ((first-timer test-timer))
          (funcall debounced)
          ;; Timer variable should have been replaced
          (should test-timer)
          ;; The first timer should have been cancelled
          (when first-timer
            (cancel-timer first-timer)))
        ;; Clean up
        (when test-timer
          (cancel-timer test-timer))))))

;;;; ---- Tests: Entry point (Zettel) dispatch ----

(ert-deftest zettel-workspace-test-panels-entry-point-always-close-hides-unconditionally ()
  "zettel (SPC o C, always-close) always routes straight to the close
path without ever consulting the frontend's running/open capabilities —
pressing it hides the workspace whether or not an agent session exists."
  (zettel-workspace-test--with-clean-state
    (let ((opened nil) (hidden nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'use-region-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--gui-open) (lambda (&rest _) (setq opened t)))
                ((symbol-function 'zettel-workspace--hide-and-preserve-status)
                 (lambda () (setq hidden t))))
        (zettel-workspace)
        (should hidden)
        (should-not opened)))))

(ert-deftest zettel-workspace-test-panels-entry-point-selection-sends ()
  "Zettel sends selected text to the agent when region is active.
Selection-handling stays orthogonal to the always-close hide path."
  (zettel-workspace-test--with-clean-state
    (let ((sent-text nil) (hidden nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'use-region-p) (lambda () t))
                ((symbol-function 'region-beginning) (lambda () 1))
                ((symbol-function 'region-end) (lambda () 12))
                ((symbol-function 'buffer-substring-no-properties)
                 (lambda (_beg _end) "hello world"))
                ((symbol-function 'deactivate-mark) (lambda () nil))
                ((symbol-function 'zettel-workspace--hide-and-preserve-status)
                 (lambda () (setq hidden t)))
                ((symbol-function 'zettel-workspace--send-to-agent)
                 (lambda (text origin)
                   (should (equal origin :user-sent))
                   (setq sent-text text))))
        (zettel-workspace)
        (should (equal sent-text "hello world"))
        (should-not hidden)))))

(ert-deftest zettel-workspace-test-panels-selection-origin-is-in-the-closed-vocabulary ()
  "`zettel-workspace--send' refuses an origin Emacs never spells, so this site's
must be one.
The old string named a `PromptOrigin' that does not exist, which would
have been fatal at the first region send."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((origin nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'use-region-p) (lambda () t))
                ((symbol-function 'region-beginning) (lambda () 1))
                ((symbol-function 'region-end) (lambda () 12))
                ((symbol-function 'buffer-substring-no-properties)
                 (lambda (_beg _end) "hello world"))
                ((symbol-function 'deactivate-mark) (lambda () nil))
                ((symbol-function 'zettel-workspace--send-to-agent)
                 (lambda (_text o) (setq origin o))))
        ;; Act
        (zettel-workspace))
      ;; Assert
      (should (memq origin zettel-workspace--input-origins)))))

(ert-deftest zettel-workspace-test-panels-entry-point-simple-not-running-initializes ()
  "zettel-workspace-simple (SPC o c) keeps its non-always-close dispatch: when
nothing is running, it opens the agent through the workspace's frontend
\(in contrast to SPC o C, which always hides)."
  (zettel-workspace-test--with-clean-state
    (let ((opened nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'use-region-p) (lambda () nil))
                ((symbol-function 'zettel-workspace-host-ref)
                 (lambda (_ws) '(:id "ws-1" :dir "/w/1")))
                ((symbol-function 'zettel-workspace-host-stream) (lambda (_ws) t))
                ((symbol-function 'zettel-workspace--open-progress-show)
                 (lambda (_ws buf) buf))
                ((symbol-function 'zettel-workspace--ws-frontend)
                 (lambda (_ws)
                   (zettel-workspace-frontend-create
                    :name 'probe
                    :open-fn (lambda (ws) (setq opened ws))
                    :kill-fn #'ignore
                    :running-p-fn (lambda (_ws) nil)
                    :supported-backends '(claude)))))
        (zettel-workspace-simple)
        (should (equal opened "test-ws"))))))

(ert-deftest zettel-workspace-test-panels-entry-point-simple-hidden-shows ()
  "zettel-workspace-simple (SPC o c) keeps its non-always-close dispatch: when
the session is running but its view isn't visible, it shows the view
through the workspace's frontend (in contrast to SPC o C, which always
hides)."
  (zettel-workspace-test--with-clean-state
    (let ((shown nil))
      ;; No :frontend-buffer set on test-ws, so the view is not visible.
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'use-region-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--ws-frontend)
                 (lambda (_ws)
                   (zettel-workspace-frontend-create
                    :name 'probe
                    :open-fn #'ignore :kill-fn #'ignore
                    :running-p-fn (lambda (_ws) t)
                    :show-fn (lambda (ws) (setq shown ws))
                    :supported-backends '(claude)))))
        (zettel-workspace-simple)
        (should (equal shown "test-ws"))))))

;;;; ---- Tests: entry-point open feedback ----

(defmacro zettel-workspace-test--with-probe-frontend (running-p open-fn show-fn &rest body)
  "Run BODY with `zettel-workspace-simple' dispatching into a probe frontend.
RUNNING-P is the frontend's `running-p-fn' verdict, and OPEN-FN and
SHOW-FN its open and show capabilities.  The workspace is \"test-ws\",
with a ref and a host stream so the open path reaches its mount;
placeholder display is stubbed because these tests are about the
DISPATCH, not the frame layout.  The one scaffold every entry-point
open test shares."
  (declare (indent 3))
  `(zettel-workspace-test--with-clean-state
     (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
               ((symbol-function 'use-region-p) (lambda () nil))
               ;; The open path ensures the workspace's host subscription
               ;; before mounting; a ref is what makes one possible.
               ((symbol-function 'zettel-workspace-host-ref)
                (lambda (_ws) '(:id "ws-1" :dir "/w/1")))
               ((symbol-function 'zettel-workspace-host-stream) (lambda (_ws) t))
               ((symbol-function 'zettel-workspace--open-progress-show)
                (lambda (_ws buf) buf))
               ((symbol-function 'zettel-workspace--ws-frontend)
                (lambda (_ws)
                  (zettel-workspace-frontend-create
                   :name 'probe
                   :open-fn ,open-fn
                   :kill-fn #'ignore
                   :running-p-fn (lambda (_ws) ,running-p)
                   :show-fn ,show-fn
                   :supported-backends '(claude)))))
       ,@body)))

(defmacro zettel-workspace-test--with-open-toggle (running-p &rest body)
  "Run BODY with `zettel-workspace-simple' dispatching into recorded probes.
RUNNING-P is the frontend's `running-p-fn' verdict.  The recorded
dispatches land in `opened' and `shown'.

Both capabilities answer `:pending', the contract the real gui frontend
keeps: establishment is asynchronous and its outcome — including the
placeholder's teardown — arrives from a continuation."
  (declare (indent 1))
  `(let ((opened nil) (shown nil))
     (zettel-workspace-test--with-probe-frontend ,running-p
         (lambda (ws) (setq opened ws) :pending)
         (lambda (ws) (setq shown ws) :pending)
       ,@body)))

(ert-deftest zettel-workspace-test-panels-synchronous-open-settles-the-placeholder ()
  "A frontend that opens inside the call leaves no placeholder to escalate."
  ;; Arrange
  ;; No `:pending': this capability finished here.
  (zettel-workspace-test--with-probe-frontend nil (lambda (_ws) t) #'ignore
    ;; Act
    (zettel-workspace-simple)
    ;; Assert
    (should-not (zettel-workspace--open-progress-active-p "test-ws"))))

(defmacro zettel-workspace-test--with-refusing-frontend (running-p &rest body)
  "Run BODY with `zettel-workspace-simple' dispatching into a frontend that
refuses.
RUNNING-P is the frontend's `running-p-fn' verdict.  Both capabilities
signal the `user-error' an Emacs without xwidget-webkit answers, and the
warn record of the placeholder's failure lands in `warned'."
  (declare (indent 1))
  `(let ((warned nil))
     (zettel-workspace-test--with-probe-frontend ,running-p
         (lambda (_ws) (user-error "no xwidget-webkit support"))
         (lambda (_ws) (user-error "no xwidget-webkit support"))
       (cl-letf (((symbol-function 'zettel-workspace--emit-warn) (zettel-workspace-test--record-into warned)))
         ,@body))))

(ert-deftest zettel-workspace-test-panels-probe-frontend-is-the-scaffold-every-open-test-shares ()
  "Every entry-point open test builds its frontend through the one scaffold."
  ;; Arrange
  (let ((toggle (macroexpand-1 '(zettel-workspace-test--with-open-toggle nil body)))
        (refusing (macroexpand-1 '(zettel-workspace-test--with-refusing-frontend nil body))))
    ;; Assert
    (should (eq (car (nth 2 toggle)) 'zettel-workspace-test--with-probe-frontend))
    (should (eq (car (nth 2 refusing)) 'zettel-workspace-test--with-probe-frontend))))

(ert-deftest zettel-workspace-test-panels-probe-frontend-dispatches-into-the-given-open ()
  "The scaffold's frontend opens through the OPEN-FN it was handed."
  ;; Arrange
  (let ((opened nil))
    (zettel-workspace-test--with-probe-frontend nil (lambda (ws) (setq opened ws) :pending) #'ignore
      ;; Act
      (zettel-workspace-simple)
      ;; Assert
      (should (equal opened "test-ws")))))

(ert-deftest zettel-workspace-test-panels-probe-frontend-shows-through-the-given-show ()
  "A running workspace's scaffold frontend shows through the SHOW-FN it was handed."
  ;; Arrange
  (let ((shown nil))
    (zettel-workspace-test--with-probe-frontend t #'ignore (lambda (ws) (setq shown ws) :pending)
      ;; Act
      (zettel-workspace-simple)
      ;; Assert
      (should (equal shown "test-ws")))))

(ert-deftest zettel-workspace-test-panels-a-refused-open-re-signals ()
  "The open's signal still reaches its caller, which records the failed row."
  ;; Arrange
  (zettel-workspace-test--with-refusing-frontend nil
    ;; Act / Assert
    (should-error (zettel-workspace-simple) :type 'user-error)))

(ert-deftest zettel-workspace-test-panels-a-refused-open-fails-its-placeholder-at-once ()
  "A refused open resolves its placeholder to a failure naming the refusal."
  ;; Arrange
  (zettel-workspace-test--with-refusing-frontend nil
    ;; Act
    (ignore-errors (zettel-workspace-simple))
    ;; Assert
    (let ((entry (zettel-workspace--open-progress-entry "test-ws")))
      (should (eq (plist-get entry :phase) :failed))
      (should (equal (plist-get entry :detail) "no xwidget-webkit support")))))

(ert-deftest zettel-workspace-test-panels-a-refused-open-cancels-the-escalation ()
  "A refused open leaves no timer to report a stall over the failure."
  ;; Arrange
  (zettel-workspace-test--with-refusing-frontend nil
    ;; Act
    (ignore-errors (zettel-workspace-simple))
    ;; Assert
    (should-not (plist-get (zettel-workspace--open-progress-entry "test-ws") :timer))))

(ert-deftest zettel-workspace-test-panels-a-refused-open-is-recorded ()
  "The placeholder's failure reaches the canonical log with the refusal."
  ;; Arrange
  (zettel-workspace-test--with-refusing-frontend nil
    ;; Act
    (ignore-errors (zettel-workspace-simple))
    ;; Assert
    (should (seq-some (lambda (line)
                        (string-search "open-progress: FAILED detail=no xwidget-webkit support" line))
                      warned))))

(ert-deftest zettel-workspace-test-panels-a-refused-show-fails-its-placeholder-at-once ()
  "A running workspace whose show refuses fails its placeholder too."
  ;; Arrange
  (zettel-workspace-test--with-refusing-frontend t
    ;; Act
    (should-error (zettel-workspace-simple) :type 'user-error)
    ;; Assert
    (should (eq (plist-get (zettel-workspace--open-progress-entry "test-ws") :phase) :failed))))

(ert-deftest zettel-workspace-test-panels-open-raises-a-placeholder ()
  "SPC o c on a stopped workspace leaves a visible placeholder behind."
  ;; Arrange / Act
  (zettel-workspace-test--with-open-toggle nil
    (zettel-workspace-simple)
    ;; Assert
    (should (zettel-workspace--open-progress-active-p "test-ws"))))

(ert-deftest zettel-workspace-test-panels-show-raises-a-placeholder ()
  "SPC o c on a running-but-hidden workspace also marks the wait."
  ;; Arrange / Act
  (zettel-workspace-test--with-open-toggle t
    (zettel-workspace-simple)
    ;; Assert
    (should (zettel-workspace--open-progress-active-p "test-ws"))))

(ert-deftest zettel-workspace-test-panels-second-open-dispatches-nothing ()
  "A second SPC o c while an open is pending does not re-dispatch it."
  ;; Arrange
  (zettel-workspace-test--with-open-toggle nil
    (zettel-workspace-simple)
    (setq opened nil)
    ;; Act
    (zettel-workspace-simple)
    ;; Assert
    (should-not opened)))

(ert-deftest zettel-workspace-test-panels-second-open-does-not-stack-a-placeholder ()
  "A second SPC o c while an open is pending reuses the standing placeholder."
  ;; Arrange
  (zettel-workspace-test--with-open-toggle nil
    (zettel-workspace-simple)
    (let ((buf (plist-get (zettel-workspace--open-progress-entry "test-ws") :buffer)))
      ;; Act
      (zettel-workspace-simple)
      ;; Assert
      (should (eq buf (plist-get (zettel-workspace--open-progress-entry "test-ws")
                                 :buffer))))))

(ert-deftest zettel-workspace-test-panels-resolved-open-dispatches-again ()
  "Once the pending open has resolved, SPC o c dispatches a fresh one."
  ;; Arrange
  (zettel-workspace-test--with-open-toggle nil
    (zettel-workspace-simple)
    (zettel-workspace--open-progress-finish "test-ws")
    (setq opened nil)
    ;; Act
    (zettel-workspace-simple)
    ;; Assert
    (should (equal opened "test-ws"))))

;;;; ---- Tests: ws-buffer-visible-p with live but undisplayed buffer ----

(ert-deftest zettel-workspace-test-panels-ws-buffer-visible-p-live-not-displayed ()
  "ws-buffer-visible-p returns nil when the buffer is live but not in any window."
  (zettel-workspace-test--with-clean-state
    (let ((buf (get-buffer-create "*undisplayed-test*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :input-buffer buf)
            (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
              ;; Display a different buffer in the selected window
              (switch-to-buffer (get-buffer-create "*other-buf*"))
              (should-not (zettel-workspace--ws-buffer-visible-p :input-buffer))))
        (when (buffer-live-p buf) (kill-buffer buf))
        (when (get-buffer "*other-buf*") (kill-buffer "*other-buf*"))))))

;;;; ---- Tests: view-visible-p with visible and dead buffer ----

(ert-deftest zettel-workspace-test-panels-view-visible-p-with-visible-buffer ()
  "view-visible-p returns non-nil when the frontend buffer is displayed in a
window."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-buffer "*test-frontend*"
      (zettel-workspace--ws-put "test-ws" :frontend-buffer (current-buffer))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'get-buffer-window)
                 (lambda (_buf &rest _) (selected-window))))
        ;; Mock get-buffer-window: batch mode has no real display
        (should (zettel-workspace--view-visible-p))))))

(ert-deftest zettel-workspace-test-panels-view-visible-p-dead-buffer ()
  "view-visible-p returns nil when the frontend buffer has been killed."
  (zettel-workspace-test--with-clean-state
    (let ((buf (get-buffer-create "*test-dead-frontend*")))
      (zettel-workspace--ws-put "test-ws" :frontend-buffer buf)
      (kill-buffer buf)
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
        (should-not (zettel-workspace--view-visible-p))))))

;;;; ---- Tests: panels-visible-p multi-window cases ----

(ert-deftest zettel-workspace-test-panels-panels-visible-p-only-input ()
  "panels-visible-p returns nil when only the input panel is visible."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-buffer "*test-input-only*"
      (let ((input-buf (current-buffer)))
        (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
        ;; No :frontend-buffer set
        (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                  ((symbol-function 'get-buffer-window)
                   (lambda (buf &rest _) (and (eq buf input-buf) (selected-window)))))
          (should-not (zettel-workspace--panels-visible-p)))))))

(ert-deftest zettel-workspace-test-panels-panels-visible-p-only-view ()
  "panels-visible-p returns nil when only the agent view is visible."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-buffer "*test-view-only*"
      (let ((frontend-buf (current-buffer)))
        (zettel-workspace--ws-put "test-ws" :frontend-buffer frontend-buf)
        ;; No :input-buffer set
        (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                  ((symbol-function 'get-buffer-window)
                   (lambda (buf &rest _) (and (eq buf frontend-buf) (selected-window)))))
          (should-not (zettel-workspace--panels-visible-p)))))))

(ert-deftest zettel-workspace-test-panels-panels-visible-p-view-alone-under-a-gate ()
  "While a gate hides the input, the view alone is the whole layout."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-buffer "*test-view-gated*"
      (let ((frontend-buf (current-buffer)))
        (zettel-workspace--ws-put "test-ws" :frontend-buffer frontend-buf)
        (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                  ((symbol-function 'zettel-workspace-host-state)
                   (lambda (_ws) '(:gate (:arm :cold-gate :value nil))))
                  ((symbol-function 'get-buffer-window)
                   (lambda (buf &rest _) (and (eq buf frontend-buf) (selected-window)))))
          (should (zettel-workspace--panels-visible-p)))))))

(ert-deftest zettel-workspace-test-panels-panels-visible-p-both-visible ()
  "panels-visible-p returns t when both the input panel and the agent view
are displayed in windows."
  (zettel-workspace-test--with-clean-state
    (let ((frontend-buf (get-buffer-create "*test-both-frontend*"))
          (input-buf (get-buffer-create "*test-both-input*"))
          (new-win nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :frontend-buffer frontend-buf)
            (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
            (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
              ;; Show the agent view in current window
              (switch-to-buffer frontend-buf)
              ;; Split and show input in new window
              (setq new-win (split-window))
              (set-window-buffer new-win input-buf)
              (should (zettel-workspace--panels-visible-p))))
        (when (and new-win (window-live-p new-win))
          (delete-window new-win))
        (when (buffer-live-p frontend-buf) (kill-buffer frontend-buf))
        (when (buffer-live-p input-buf) (kill-buffer input-buf))))))

;;;; ---- Tests: safe-buffer-name dead buffer ----

(ert-deftest zettel-workspace-test-panels-safe-buffer-name-dead-buffer ()
  "safe-buffer-name returns nil for a killed buffer."
  (let ((buf (get-buffer-create "*dead-safe-name*")))
    (kill-buffer buf)
    ;; buffer-name on a dead buffer returns nil in Emacs
    (should-not (zettel-workspace--safe-buffer-name buf))))

;;;; ---- Tests: close-buffer-window edge cases ----

(ert-deftest zettel-workspace-test-panels-close-buffer-window-nil ()
  "close-buffer-window does nothing when passed nil."
  ;; when-let guards nil -- should not error
  (zettel-workspace--close-buffer-window nil))

(ert-deftest zettel-workspace-test-panels-close-buffer-window-successful-delete ()
  "close-buffer-window deletes the window displaying the buffer."
  (let ((buf (get-buffer-create "*close-win-test*"))
        (new-win nil))
    (unwind-protect
        (progn
          (setq new-win (split-window))
          (set-window-buffer new-win buf)
          (should (get-buffer-window buf))
          (zettel-workspace--close-buffer-window buf)
          (should-not (get-buffer-window buf)))
      (when (and new-win (window-live-p new-win))
        (ignore-errors (delete-window new-win)))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-panels-close-buffer-window-last-window ()
  "close-buffer-window handles error when trying to delete the last window."
  ;; In batch mode, the selected window is the only window.
  ;; Display the buffer in the only window, then try to close it.
  ;; ignore-errors in the implementation should prevent error.
  (zettel-workspace-test--with-temp-buffer "*last-win-test*"
    (switch-to-buffer (current-buffer))
    ;; This should not error -- ignore-errors catches the "last window" error
    (zettel-workspace--close-buffer-window (current-buffer))))

;;;; ---- Tests: close-buffer-windows edge cases ----

(ert-deftest zettel-workspace-test-panels-close-buffer-windows-mix-live-and-nil ()
  "close-buffer-windows handles a mix of live and nil buffers."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-temp-buffer "*mix-live*"
      ;; Pass a mix of live buffer and nil -- should not error
      (zettel-workspace--close-buffer-windows (current-buffer) nil))))

(ert-deftest zettel-workspace-test-panels-close-buffer-windows-visible-window ()
  "close-buffer-windows closes a window displaying a buffer."
  (zettel-workspace-test--with-clean-state
    (let ((buf (get-buffer-create "*close-wins-visible*"))
          (new-win nil))
      (unwind-protect
          (progn
            (setq new-win (split-window))
            (set-window-buffer new-win buf)
            (should (get-buffer-window buf))
            (zettel-workspace--close-buffer-windows buf)
            (should-not (get-buffer-window buf)))
        (when (and new-win (window-live-p new-win))
          (ignore-errors (delete-window new-win)))
        (when (buffer-live-p buf) (kill-buffer buf))))))

;;;; ---- Tests: ensure-input-buffer ----

(ert-deftest zettel-workspace-test-panels-ensure-input-buffer-returns-live ()
  "ensure-input-buffer returns the recorded :input-buffer when it is live."
  (zettel-workspace-test--with-clean-state
    (let ((input-buf (get-buffer-create "*agent-panel-input-test-ws*")))
      (unwind-protect
          (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
            (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
            (should (eq (zettel-workspace--ensure-input-buffer "test-ws") input-buf)))
        (when (buffer-live-p input-buf) (kill-buffer input-buf))))))

(ert-deftest zettel-workspace-test-panels-ensure-input-buffer-adopts-named ()
  "ensure-input-buffer adopts the live canonically-named buffer when the
recorded :input-buffer is dead, and records it back on the plist."
  (zettel-workspace-test--with-clean-state
    (let ((dead (get-buffer-create "*stale-input*"))
          (named (get-buffer-create "*agent-panel-input-test-ws*")))
      (unwind-protect
          (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
            (zettel-workspace--ws-put "test-ws" :input-buffer dead)
            (kill-buffer dead)
            (let ((result (zettel-workspace--ensure-input-buffer "test-ws")))
              (should (eq result named))
              (should (eq (zettel-workspace--ws-get "test-ws" :input-buffer) named))))
        (when (buffer-live-p named) (kill-buffer named))))))

(ert-deftest zettel-workspace-test-panels-ensure-input-buffer-recreates-when-absent ()
  "ensure-input-buffer creates a fresh, live input buffer when neither the
recorded :input-buffer nor the canonically-named buffer is live."
  (zettel-workspace-test--with-clean-state
    (unwind-protect
        (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
          (zettel-workspace--ws-put "test-ws" :input-buffer nil)
          (zettel-workspace--ws-put "test-ws" :project-dir temporary-file-directory)
          (let ((result (zettel-workspace--ensure-input-buffer "test-ws")))
            (should (buffer-live-p result))
            (should (eq result (zettel-workspace--ws-get "test-ws" :input-buffer)))
            (should (string= (buffer-name result) "*agent-panel-input-test-ws*"))))
      (when-let ((b (get-buffer "*agent-panel-input-test-ws*")))
        (kill-buffer b)))))

(ert-deftest zettel-workspace-test-panels-ensure-input-buffer-aligns-default-directory ()
  "ensure-input-buffer realigns the input buffer's `default-directory' to
the workspace :project-dir, even when the buffer was created against a
foreign directory."
  (zettel-workspace-test--with-clean-state
    (let ((input-buf (get-buffer-create "*agent-panel-input-test-ws*")))
      (unwind-protect
          (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
            (with-current-buffer input-buf
              (setq default-directory "/some/foreign/repo/"))
            (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
            (zettel-workspace--ws-put "test-ws" :project-dir "/home/user/project")
            (let ((result (zettel-workspace--ensure-input-buffer "test-ws")))
              (should (equal (buffer-local-value 'default-directory result)
                             "/home/user/project/"))))
        (when (buffer-live-p input-buf) (kill-buffer input-buf))))))


;;;; ---- Tests: focus-input jump-back branch ----

(ert-deftest zettel-workspace-test-panels-focus-input-jump-back-selects-webview ()
  "focus-input from the composer jumps back to the workspace's webview window."
  (zettel-workspace-test--with-clean-state
    (let ((input-buf (get-buffer-create "*focus-input-jump-back-input*"))
          (webview-buf (get-buffer-create "*focus-input-jump-back-webview*"))
          (input-win nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
            (zettel-workspace--ws-put "test-ws" :frontend-buffer webview-buf)
            ;; The panels are STACKED: the webview above, the composer
            ;; below, which is the layout the jump-back has to move in.
            (delete-other-windows)
            (set-window-buffer (selected-window) webview-buf)
            (setq input-win (split-window nil nil 'below))
            (set-window-buffer input-win input-buf)
            (select-window input-win)
            (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
              (with-current-buffer input-buf
                (zettel-workspace-focus-input))
              (should (eq (window-buffer (selected-window)) webview-buf))))
        (when (and input-win (window-live-p input-win))
          (ignore-errors (delete-window input-win)))
        (when (buffer-live-p input-buf) (kill-buffer input-buf))
        (when (buffer-live-p webview-buf) (kill-buffer webview-buf))))))

(ert-deftest zettel-workspace-test-panels-focus-input-jump-back-without-webview-window ()
  "focus-input from the composer does not signal when no webview window exists."
  (zettel-workspace-test--with-clean-state
    (let ((input-buf (get-buffer-create "*focus-input-jump-back-alone-input*"))
          (webview-buf (get-buffer-create "*focus-input-jump-back-alone-webview*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
            (zettel-workspace--ws-put "test-ws" :frontend-buffer webview-buf)
            ;; The composer alone on the frame is exactly the state that
            ;; used to raise "No window left from selected window".
            (delete-other-windows)
            (set-window-buffer (selected-window) input-buf)
            (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
              (with-current-buffer input-buf
                (zettel-workspace-focus-input))
              ;; Nowhere to go, so the composer keeps the selection.
              (should (eq (window-buffer (selected-window)) input-buf))))
        (when (buffer-live-p input-buf) (kill-buffer input-buf))
        (when (buffer-live-p webview-buf) (kill-buffer webview-buf))))))

;;;; ---- Tests: webview-window ----

(ert-deftest zettel-workspace-test-panels-webview-window-finds-the-shown-webview ()
  "The lookup answers the window showing the workspace's webview."
  (zettel-workspace-test--with-clean-state
    (let ((webview-buf (get-buffer-create "*webview-window-shown*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :frontend-buffer webview-buf)
            (delete-other-windows)
            (set-window-buffer (selected-window) webview-buf)
            (should (eq (zettel-workspace--webview-window "test-ws") (selected-window))))
        (when (buffer-live-p webview-buf) (kill-buffer webview-buf))))))

(ert-deftest zettel-workspace-test-panels-webview-window-nil-when-not-shown ()
  "A live webview no window shows answers nil."
  (zettel-workspace-test--with-clean-state
    (let ((webview-buf (get-buffer-create "*webview-window-hidden*"))
          (other-buf (get-buffer-create "*webview-window-other*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :frontend-buffer webview-buf)
            (delete-other-windows)
            (set-window-buffer (selected-window) other-buf)
            (should-not (zettel-workspace--webview-window "test-ws")))
        (when (buffer-live-p webview-buf) (kill-buffer webview-buf))
        (when (buffer-live-p other-buf) (kill-buffer other-buf))))))

(ert-deftest zettel-workspace-test-panels-webview-window-nil-without-a-live-webview ()
  "A workspace whose webview buffer is dead or unset answers nil."
  (zettel-workspace-test--with-clean-state
    (let ((webview-buf (get-buffer-create "*webview-window-dead*")))
      (zettel-workspace--ws-put "test-ws" :frontend-buffer webview-buf)
      (kill-buffer webview-buf)
      (should-not (zettel-workspace--webview-window "test-ws"))
      (should-not (zettel-workspace--webview-window "no-such-ws")))))

;;;; ---- Tests: focus-input show-or-focus branch ----

(ert-deftest zettel-workspace-test-panels-focus-input-selects-window ()
  "focus-input selects the input window in the running/visible branch."
  (zettel-workspace-test--with-clean-state
    (let ((buf (get-buffer-create "*focus-input-cmd-win*"))
          (new-win nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :input-buffer buf)
            (setq new-win (split-window))
            (set-window-buffer new-win buf)
            (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                      ((symbol-function 'zettel-workspace--agent-running-p) (lambda () t))
                      ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () t)))
              (zettel-workspace-focus-input)
              (should (eq (window-buffer (selected-window)) buf))))
        (when (and new-win (window-live-p new-win))
          (ignore-errors (delete-window new-win)))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest zettel-workspace-test-panels-focus-input-no-insert-state ()
  "focus-input does NOT enter evil insert state when focusing the input window."
  (zettel-workspace-test--with-clean-state
    (let ((buf (get-buffer-create "*focus-input-cmd-no-insert*"))
          (new-win nil)
          (insert-called nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :input-buffer buf)
            (setq new-win (split-window))
            (set-window-buffer new-win buf)
            (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                      ((symbol-function 'zettel-workspace--agent-running-p) (lambda () t))
                      ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () t))
                      ((symbol-function 'evil-insert-state)
                       (lambda (&rest _) (setq insert-called t))))
              (zettel-workspace-focus-input)
              (should-not insert-called)))
        (when (and new-win (window-live-p new-win))
          (ignore-errors (delete-window new-win)))
        (when (buffer-live-p buf) (kill-buffer buf))))))

;;;; ---- Tests: on-workspace-switch ws nil ----

(ert-deftest zettel-workspace-test-panels-on-workspace-switch-nil-ws ()
  "on-workspace-switch does not error when workspace is nil."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () nil))
              ((symbol-function 'zettel-workspace--update-all-workspace-states-now) (lambda () nil))
              ((symbol-function 'zettel-workspace--drain-pending-magit) (lambda (_ws) nil))
              ((symbol-function 'zettel-workspace--drain-pending-initial-buffers) (lambda (_ws) nil))
              ((symbol-function 'zettel-workspace--drain-pending-show-panels) (lambda (_ws) nil))
              ((symbol-function 'zettel-workspace--maybe-autoselect-input) (lambda (_ws) nil)))
      ;; Should not error -- the when guard skips a nil workspace
      (zettel-workspace--on-workspace-switch))))

(ert-deftest zettel-workspace-test-panels-on-workspace-switch-stamps-no-ack ()
  "Switching to a :done workspace records no viewed-acknowledgment.
The stamp existed only to start the removed decay's dwell countdown."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :agent-state :done)
    (should (null (zettel-workspace--ws-get "ws1" :done-acked-at)))))

(ert-deftest zettel-workspace-test-panels-clear-done-ack-helper-is-gone ()
  "The switch-away dwell reset went with the decay it paced."
  (should-not (fboundp 'zettel-workspace--clear-done-ack-on-switch-away)))

(ert-deftest zettel-workspace-test-panels-on-workspace-switch-explicit-ws-overrides-current ()
  "An explicit WS argument propagates to every per-ws side effect,
overriding `(+workspace-current-name)' at call time.  This is how
`--after-persp-activated' delivers the just-switched-to ws name to
the deferred call so back-to-back switches don't collapse onto the
latest one."
  (zettel-workspace-test--with-clean-state
    (let ((received-ws nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "racing-current"))
                ((symbol-function 'zettel-workspace--update-all-workspace-states-now) (lambda () nil))
                ((symbol-function 'zettel-workspace--drain-pending-magit)
                 (lambda (ws) (push (cons :magit ws) received-ws)))
                ((symbol-function 'zettel-workspace--drain-pending-initial-buffers)
                 (lambda (ws) (push (cons :init-bufs ws) received-ws)))
                ((symbol-function 'zettel-workspace--drain-pending-show-panels)
                 (lambda (ws) (push (cons :show-panels ws) received-ws)))
                ((symbol-function 'zettel-workspace--maybe-autoselect-input)
                 (lambda (ws) (push (cons :autoselect ws) received-ws))))
        (zettel-workspace--on-workspace-switch "captured-ws")
        ;; Every per-ws helper got "captured-ws", not "racing-current".
        (should (cl-every (lambda (e) (equal (cdr e) "captured-ws"))
                          received-ws))))))

;;;; ---- Tests: on-workspace-switch flashes the switched-to tab ----

(defmacro zettel-workspace-test-panels--with-switch-pass (log-name flashed &rest body)
  "Run BODY with the switch pass's side effects stubbed.
LOG-NAME answers `zettel-workspace--ws-log-name'; every workspace the pass
flashes is pushed onto FLASHED."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'zettel-workspace--ws-log-name) (lambda (_ws) ,log-name))
             ((symbol-function 'zettel-workspace--ensure-own-panels-on-persp-switch) #'ignore)
             ((symbol-function 'zettel-workspace--force-tab-bar-redraw) #'ignore)
             ((symbol-function 'zettel-workspace--drain-pending-magit) #'ignore)
             ((symbol-function 'zettel-workspace--drain-pending-initial-buffers) #'ignore)
             ((symbol-function 'zettel-workspace--drain-pending-show-panels) #'ignore)
             ((symbol-function 'zettel-workspace--maybe-autoselect-input) #'ignore)
             ((symbol-function 'zettel-workspace-status-flash-switched-tab)
              (lambda (ws) (push ws ,flashed))))
     ,@body))

(ert-deftest zettel-workspace-test-panels-on-workspace-switch-flashes-the-switched-to-tab ()
  "The switch pass flashes the tab of the workspace switched TO."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((flashed nil))
      (zettel-workspace-test-panels--with-switch-pass "to-ws" flashed
        ;; Act
        (zettel-workspace--on-workspace-switch "to-ws"))
      ;; Assert
      (should (equal flashed '("to-ws"))))))

(ert-deftest zettel-workspace-test-panels-on-workspace-switch-flashes-no-placeholder ()
  "A persp placeholder has no tab-bar entry, so nothing is flashed."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((flashed nil))
      (zettel-workspace-test-panels--with-switch-pass nil flashed
        ;; Act
        (zettel-workspace--on-workspace-switch "main"))
      ;; Assert
      (should-not flashed))))

;;;; ---- Tests: after-persp-activated eager-open suppression ----

(ert-deftest zettel-workspace-test-panels-after-persp-activated-schedules-switch ()
  "after-persp-activated schedules --on-workspace-switch for the active ws
when no eager-open is in progress."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (let ((scheduled nil)
          (zettel-workspace--eager-open-in-progress nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
                ((symbol-function 'run-at-time)
                 (lambda (_secs _rep fn &rest args) (setq scheduled (cons fn args)))))
        (zettel-workspace--after-persp-activated)
        (should (eq (car scheduled) #'zettel-workspace--run-switch-activation))
        (should (equal (cdr scheduled)
                       (list "ws1" zettel-workspace--switch-activation-generation)))))))

(ert-deftest zettel-workspace-test-panels-after-persp-activated-suppressed-during-eager-open ()
  "after-persp-activated does NOT schedule --on-workspace-switch while
`zettel-workspace--eager-open-in-progress' is set: the eager-open transient
switch builds panels synchronously, and a deferred pass firing after
focus returns to the caller would reclaim the caller's frame with the
background workspace's panels."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (let ((scheduled nil)
          (zettel-workspace--eager-open-in-progress t))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
                ((symbol-function 'run-at-time)
                 (lambda (&rest _) (setq scheduled t))))
        (zettel-workspace--after-persp-activated)
        (should-not scheduled)))))

(ert-deftest zettel-workspace-test-panels-after-persp-activated-skips-foreign-perspective ()
  "A perspective Zettel never registered (a stale leftover from a
prior session's saved perspective list, restored by persp-mode at boot)
does not schedule `--on-workspace-switch' at all.  This is the source
fix for the boot-time `unroutable log workspace' warning: the deferred
switch never fires for a name that will never own a sink, instead of
firing and then warning about the fact."
  (zettel-workspace-test--with-clean-state
    (let ((scheduled nil)
          (zettel-workspace--eager-open-in-progress nil))
      (cl-letf (((symbol-function '+workspace-current-name)
                 (lambda () "zettel-workspace-stale-restored-ws"))
                ((symbol-function 'run-at-time)
                 (lambda (&rest _) (setq scheduled t))))
        (zettel-workspace--after-persp-activated)
        (should-not scheduled)))))

(ert-deftest zettel-workspace-test-panels-after-persp-activated-schedules-for-preregistering-ws ()
  "A workspace mid-creation (its own registration window still open) still
schedules the switch: it is not foreign, merely not committed yet."
  (zettel-workspace-test--with-clean-state
    (let ((scheduled nil)
          (zettel-workspace--eager-open-in-progress nil)
          (zettel-workspace--log-preregistration-workspace "being-created"))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "being-created"))
                ((symbol-function 'run-at-time)
                 (lambda (_secs _rep fn &rest args) (setq scheduled (cons fn args)))))
        (zettel-workspace--after-persp-activated)
        (should (eq (car scheduled) #'zettel-workspace--run-switch-activation))))))

;;;; ---- Tests: switch activation generations ----

(defmacro zettel-workspace-test--with-switch-activations (&rest body)
  "Run BODY with fresh switch-activation state and a recording timer queue.
`run-at-time' records `(FN . ARGS)' onto `scheduled' (newest first) and
answers a real but never-armed timer, so cancellation is observable;
`zettel-workspace--on-workspace-switch' records the workspaces it ran for onto
`ran'."
  (declare (indent 0) (debug t))
  `(let ((zettel-workspace--switch-activation-generation 0)
         (zettel-workspace--switch-activation-timer nil)
         (zettel-workspace--eager-open-in-progress nil)
         (scheduled nil)
         (cancelled nil)
         (ran nil))
     (cl-letf (((symbol-function 'run-at-time)
                (lambda (_secs _rep fn &rest args)
                  (push (cons fn args) scheduled)
                  (timer-create)))
               ((symbol-function 'cancel-timer)
                (lambda (timer) (push timer cancelled)))
               ((symbol-function 'zettel-workspace--on-workspace-switch)
                (lambda (&optional ws) (push ws ran))))
       ,@body)))

(defun zettel-workspace-test--fire-scheduled (entry)
  "Run the scheduled ENTRY `(FN . ARGS)' as its timer would."
  (apply (car entry) (cdr entry)))

(ert-deftest zettel-workspace-test-panels-switch-activation-newest-runs ()
  "The pass carrying the newest generation runs the switch for its workspace."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-switch-activations
      ;; Arrange.
      (zettel-workspace--schedule-switch-activation "ws-b")
      ;; Act.
      (zettel-workspace-test--fire-scheduled (car scheduled))
      ;; Assert.
      (should (equal ran '("ws-b"))))))

(ert-deftest zettel-workspace-test-panels-switch-activation-records-a-failed-switch ()
  "A switch pass that signals is recorded at ERROR naming its workspace."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-switch-activations
      (let ((errors nil))
        (cl-letf (((symbol-function 'zettel-workspace--on-workspace-switch)
                   (lambda (&optional _ws) (error "Attempt to delete main window")))
                  ((symbol-function 'zettel-workspace--ws-log-scope) #'identity)
                  ((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into errors)))
          ;; Arrange
          (zettel-workspace--schedule-switch-activation "ws-b")
          ;; Act
          (ignore-errors (zettel-workspace-test--fire-scheduled (car scheduled))))
        ;; Assert
        (should (equal errors
                       '("elisp.panels.switch-activation-failed ws=ws-b cause=(error \"Attempt to delete main window\")")))))))

(ert-deftest zettel-workspace-test-panels-switch-activation-re-signals-a-failed-switch ()
  "A switch pass that signals still signals out of its timer callback."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-switch-activations
      (cl-letf (((symbol-function 'zettel-workspace--on-workspace-switch)
                 (lambda (&optional _ws) (error "Attempt to delete main window")))
                ((symbol-function 'zettel-workspace--emit-error) #'ignore))
        ;; Arrange
        (zettel-workspace--schedule-switch-activation "ws-b")
        ;; Act / Assert
        (should-error (zettel-workspace-test--fire-scheduled (car scheduled)))))))

(ert-deftest zettel-workspace-test-panels-timer-entry-points-record-through-the-shared-helper ()
  "The switch pass and the window-change pass both run through the one helper.
A timer entry point with its own handler beside the helper would drift."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-switch-activations
      (let ((operations nil))
        (cl-letf (((symbol-function 'zettel-workspace--call-recording-error)
                   (lambda (_ws operation fn) (push operation operations) (funcall fn)))
                  ((symbol-function 'zettel-workspace--sync-panels) #'ignore)
                  ((symbol-function 'zettel-workspace-window--ensure-layout) #'ignore)
                  ((symbol-function 'zettel-workspace-window-focus-input-when-panels-alone) #'ignore))
          ;; Act
          (zettel-workspace--schedule-switch-activation "ws-b")
          (zettel-workspace-test--fire-scheduled (car scheduled))
          (zettel-workspace--on-window-change))
        ;; Assert
        (should (equal (nreverse operations)
                       '("elisp.panels.switch-activation" "elisp.panels.on-window-change")))))))

(ert-deftest zettel-workspace-test-panels-switch-activation-superseded-does-nothing ()
  "A pass a later activation superseded runs nothing, even if its timer fires.
This is the stale zero-delay activation that repainted and focused the
PRIOR workspace under CPU load: the A-to-B pass firing after the user
had already gone on to C."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-switch-activations
      ;; Arrange.
      (zettel-workspace--schedule-switch-activation "ws-b")
      (zettel-workspace--schedule-switch-activation "ws-c")
      (let ((stale (cadr scheduled)))
        ;; Act.
        (zettel-workspace-test--fire-scheduled stale))
      ;; Assert.
      (should (null ran)))))

(ert-deftest zettel-workspace-test-panels-switch-activation-superseded-is-logged ()
  "A superseded pass records its generation and the newest at INFO."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-switch-activations
      ;; Arrange.
      (let ((records nil))
        (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                   (zettel-workspace-test--record-into records)))
          (zettel-workspace--schedule-switch-activation "ws-b")
          (zettel-workspace--schedule-switch-activation "ws-c")
          ;; Act.
          (zettel-workspace-test--fire-scheduled (cadr scheduled)))
        ;; Assert.
        (should (member "elisp.panels.switch-activation-superseded ws=ws-b generation=1 newest=2"
                        records))))))

(ert-deftest zettel-workspace-test-panels-switch-activation-winner-is-logged ()
  "The pass that runs records the generation that won at INFO."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-switch-activations
      ;; Arrange.
      (let ((records nil))
        (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                   (zettel-workspace-test--record-into records)))
          (zettel-workspace--schedule-switch-activation "ws-b")
          (zettel-workspace--schedule-switch-activation "ws-c")
          ;; Act.
          (zettel-workspace-test--fire-scheduled (car scheduled)))
        ;; Assert.
        (should (seq-some (lambda (r) (string-prefix-p "elisp.panels.switch-activation-won ws=ws-c generation=2 " r))
                          records))))))

(ert-deftest zettel-workspace-test-panels-switch-activation-records-its-wait ()
  "The pass records how long it waited after being scheduled."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-switch-activations
      ;; Arrange.
      (let ((records nil)
            (now 100.0))
        (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                   (zettel-workspace-test--record-into records))
                  ((symbol-function 'float-time) (lambda (&optional _) now)))
          (zettel-workspace--schedule-switch-activation "ws-b")
          (setq now 100.27)
          ;; Act.
          (zettel-workspace-test--fire-scheduled (car scheduled)))
        ;; Assert.
        (should (member "elisp.panels.switch-activation-won ws=ws-b generation=1 waited-ms=270" records))))))

(ert-deftest zettel-workspace-test-panels-switch-activation-cancels-the-pending-timer ()
  "Scheduling a newer pass cancels the pending one's timer."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-switch-activations
      ;; Arrange.
      (zettel-workspace--schedule-switch-activation "ws-b")
      (let ((pending zettel-workspace--switch-activation-timer))
        ;; Act.
        (zettel-workspace--schedule-switch-activation "ws-c")
        ;; Assert.
        (should (equal cancelled (list pending)))))))

(ert-deftest zettel-workspace-test-panels-switch-activation-clears-timer-when-run ()
  "The winning pass forgets its timer, so nothing cancels a fired timer later."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-switch-activations
      ;; Arrange.
      (zettel-workspace--schedule-switch-activation "ws-b")
      ;; Act.
      (zettel-workspace-test--fire-scheduled (car scheduled))
      ;; Assert.
      (should (null zettel-workspace--switch-activation-timer)))))

(ert-deftest zettel-workspace-test-panels-switch-activation-foreign-activation-supersedes ()
  "Activating a foreign perspective supersedes the pending pass.
The user left the workspace that pass is for, so it must not run."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-switch-activations
      ;; Arrange.
      (zettel-workspace--ws-put "ws-b" :project-dir "/tmp/ws-b")
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws-b")))
        (zettel-workspace--after-persp-activated))
      (cl-letf (((symbol-function '+workspace-current-name)
                 (lambda () "zettel-workspace-stale-restored-ws")))
        (zettel-workspace--after-persp-activated))
      ;; Act.
      (zettel-workspace-test--fire-scheduled (car scheduled))
      ;; Assert.
      (should (null ran)))))

(ert-deftest zettel-workspace-test-panels-switch-activation-eager-open-does-not-supersede ()
  "An eager-open's transient activation leaves the pending pass the newest.
The eager-open switches back to the caller's workspace, which is the one
the pending pass is for, so superseding it would leave that workspace's
switch never run."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-switch-activations
      ;; Arrange.
      (zettel-workspace--ws-put "ws-b" :project-dir "/tmp/ws-b")
      (zettel-workspace--ws-put "ws-bg" :project-dir "/tmp/ws-bg")
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws-b")))
        (zettel-workspace--after-persp-activated))
      (let ((zettel-workspace--eager-open-in-progress t))
        (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws-bg")))
          (zettel-workspace--after-persp-activated)))
      ;; Act.
      (zettel-workspace-test--fire-scheduled (car scheduled))
      ;; Assert.
      (should (equal ran '("ws-b"))))))

;;;; ---- Tests: foreign-perspective-p ----

(ert-deftest zettel-workspace-test-panels-foreign-perspective-p-true-for-unregistered-name ()
  "A name with no hash entry at all, not mid-creation, is foreign."
  (zettel-workspace-test--with-clean-state
    (should (zettel-workspace--foreign-perspective-p "never-seen-ws"))))

(ert-deftest zettel-workspace-test-panels-foreign-perspective-p-false-for-known-ws ()
  "A workspace with any hash entry — live or tombstoned — is not foreign."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "known-ws" :project-dir "/tmp/known-ws")
    (should-not (zettel-workspace--foreign-perspective-p "known-ws"))))

(ert-deftest zettel-workspace-test-panels-foreign-perspective-p-false-for-preregistering-ws ()
  "A workspace inside its own declared creation window is not foreign."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--log-preregistration-workspace "being-created"))
      (should-not (zettel-workspace--foreign-perspective-p "being-created")))))

(ert-deftest zettel-workspace-test-panels-foreign-perspective-p-false-for-pseudo-workspace ()
  "persp-mode's own placeholder perspectives are not foreign — they are
classified separately and never reach this predicate as an anomaly."
  (zettel-workspace-test--with-clean-state
    (let ((persp-nil-name "none"))
      (should-not (zettel-workspace--foreign-perspective-p "none")))))

(ert-deftest zettel-workspace-test-panels-foreign-perspective-p-false-for-nil ()
  "nil is not a perspective name at all."
  (zettel-workspace-test--with-clean-state
    (should-not (zettel-workspace--foreign-perspective-p nil))))

;;;; ---- Tests: maybe-autoselect-input ----

(ert-deftest zettel-workspace-test-panels-maybe-autoselect-input-selects-visible-input ()
  "maybe-autoselect-input selects the input window when it is visible."
  (zettel-workspace-test--with-clean-state
    (let ((input-buf (get-buffer-create "*autoselect-input*"))
          (new-win nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
            (setq new-win (split-window))
            (set-window-buffer new-win input-buf)
            ;; Ensure we start on the other window
            (select-window (car (window-list)))
            (should-not (eq (window-buffer (selected-window)) input-buf))
            (let ((zettel-workspace-autoselect-input-on-workspace-switch t))
              (zettel-workspace--maybe-autoselect-input "test-ws")
              (should (eq (window-buffer (selected-window)) input-buf))))
        (when (and new-win (window-live-p new-win))
          (ignore-errors (delete-window new-win)))
        (when (buffer-live-p input-buf) (kill-buffer input-buf))))))

(defmacro zettel-workspace-test-panels--with-visible-input (input-hidden &rest body)
  "Run BODY with test-ws's input buffer shown in a second window.
INPUT-HIDDEN is what the gate predicate `zettel-workspace-input-hidden-p'
answers.  BODY runs with the other window selected; `input-buf' is bound."
  (declare (indent 1))
  `(zettel-workspace-test--with-clean-state
     (let ((input-buf (get-buffer-create "*autoselect-gated*"))
           (new-win nil))
       (unwind-protect
           (cl-letf (((symbol-function 'zettel-workspace-input-hidden-p)
                      (lambda (_ws) ,input-hidden)))
             (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
             (setq new-win (split-window))
             (set-window-buffer new-win input-buf)
             (select-window (car (window-list)))
             (let ((zettel-workspace-autoselect-input-on-workspace-switch t))
               ,@body))
         (when (and new-win (window-live-p new-win))
           (ignore-errors (delete-window new-win)))
         (when (buffer-live-p input-buf) (kill-buffer input-buf))))))

(ert-deftest zettel-workspace-test-panels-maybe-autoselect-input-noop-when-a-gate-hides-the-input ()
  "A gate hiding the input window leaves the landing in the webview."
  (zettel-workspace-test-panels--with-visible-input t
    (let ((orig-win (selected-window)))
      ;; Act
      (zettel-workspace--maybe-autoselect-input "test-ws")
      ;; Assert
      (should (eq (selected-window) orig-win)))))

(ert-deftest zettel-workspace-test-panels-maybe-autoselect-input-selects-when-no-gate-hides-it ()
  "With the gate predicate answering nil the input window is selected."
  (zettel-workspace-test-panels--with-visible-input nil
    ;; Act
    (zettel-workspace--maybe-autoselect-input "test-ws")
    ;; Assert
    (should (eq (window-buffer (selected-window)) input-buf))))

(ert-deftest zettel-workspace-test-panels-maybe-autoselect-input-records-the-gate ()
  "The gated landing is recorded at INFO."
  (zettel-workspace-test-panels--with-visible-input t
    (let ((infos nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into infos)))
        ;; Act
        (zettel-workspace--maybe-autoselect-input "test-ws"))
      ;; Assert
      (should (member "maybe-autoselect-input: ws=test-ws branch=input-hidden" infos)))))

(ert-deftest zettel-workspace-test-panels-maybe-autoselect-input-scopes-a-sinkless-workspace-to-itself ()
  "A workspace owning no log sink is recorded under its own name, never nil.
The roster\='s follow calls in with no log context, so a nil scope met no
request, buffer or current-workspace scope and was a routing error."
  (zettel-workspace-test-panels--with-visible-input t
    (let ((scopes nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (lambda (scope &rest _) (push scope scopes))))
        ;; Act
        (zettel-workspace--maybe-autoselect-input "test-ws"))
      ;; Assert
      (should (equal scopes '("test-ws"))))))

(ert-deftest zettel-workspace-test-panels-maybe-autoselect-input-noop-when-disabled ()
  "maybe-autoselect-input does nothing when the defcustom is nil."
  (zettel-workspace-test--with-clean-state
    (let ((input-buf (get-buffer-create "*autoselect-disabled*"))
          (new-win nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
            (setq new-win (split-window))
            (set-window-buffer new-win input-buf)
            (let ((orig-win (selected-window))
                  (zettel-workspace-autoselect-input-on-workspace-switch nil))
              (zettel-workspace--maybe-autoselect-input "test-ws")
              ;; Window should not have changed
              (should (eq (selected-window) orig-win))))
        (when (and new-win (window-live-p new-win))
          (ignore-errors (delete-window new-win)))
        (when (buffer-live-p input-buf) (kill-buffer input-buf))))))

(ert-deftest zettel-workspace-test-panels-maybe-autoselect-input-noop-no-buffer ()
  "maybe-autoselect-input does nothing when no input buffer exists."
  (zettel-workspace-test--with-clean-state
    (let ((orig-win (selected-window))
          (zettel-workspace-autoselect-input-on-workspace-switch t))
      (zettel-workspace--maybe-autoselect-input "test-ws")
      (should (eq (selected-window) orig-win)))))

(ert-deftest zettel-workspace-test-panels-maybe-autoselect-input-noop-not-visible ()
  "maybe-autoselect-input does nothing when input buffer is not in any window."
  (zettel-workspace-test--with-clean-state
    (let ((input-buf (get-buffer-create "*autoselect-hidden*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
            ;; Display a different buffer so input-buf has no window
            (switch-to-buffer (get-buffer-create "*other-auto*"))
            (let ((orig-win (selected-window))
                  (zettel-workspace-autoselect-input-on-workspace-switch t))
              (zettel-workspace--maybe-autoselect-input "test-ws")
              (should (eq (selected-window) orig-win))))
        (when (buffer-live-p input-buf) (kill-buffer input-buf))
        (when (get-buffer "*other-auto*") (kill-buffer "*other-auto*"))))))

(ert-deftest zettel-workspace-test-panels-maybe-autoselect-input-noop-dead-buffer ()
  "maybe-autoselect-input does nothing when input buffer has been killed."
  (zettel-workspace-test--with-clean-state
    (let ((input-buf (get-buffer-create "*autoselect-dead*")))
      (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
      (kill-buffer input-buf)
      (let ((orig-win (selected-window))
            (zettel-workspace-autoselect-input-on-workspace-switch t))
        (zettel-workspace--maybe-autoselect-input "test-ws")
        (should (eq (selected-window) orig-win))))))

;;;; ---- Tests: non-agent-panel-window-p with agent buffers ----

(ert-deftest zettel-workspace-test-panels-redirect-non-agent-noop ()
  "redirect-from-agent-before-save is a no-op when selected window is non-agent."
  (zettel-workspace-test--with-clean-state
    ;; Selected window shows a regular buffer -- the outer when clause fails
    (let ((orig-win (selected-window)))
      (zettel-workspace--redirect-from-agent-before-save)
      ;; Selected window should not change
      (should (eq (selected-window) orig-win)))))

;;;; ---- Tests: hide-panels edge cases ----

(ert-deftest zettel-workspace-test-panels-hide-panels-both-exist ()
  "hide-panels calls close-buffer-windows with both buffers."
  (zettel-workspace-test--with-clean-state
    (let ((closed-bufs nil))
      (zettel-workspace-test--with-temp-buffer "*hide-frontend*"
        (let ((frontend-buf (current-buffer)))
          (zettel-workspace-test--with-temp-buffer "*hide-input*"
            (let ((input-buf (current-buffer)))
              (zettel-workspace--ws-put "test-ws" :frontend-buffer frontend-buf)
              (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
              (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                        ((symbol-function 'zettel-workspace--close-buffer-windows)
                         (lambda (&rest bufs) (setq closed-bufs bufs))))
                (zettel-workspace--hide-panels)
                (should (equal closed-bufs (list input-buf frontend-buf)))))))))))

(ert-deftest zettel-workspace-test-panels-hide-panels-neither-exists ()
  "hide-panels does not error when neither buffer exists."
  (zettel-workspace-test--with-clean-state
    (let ((closed-bufs nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'zettel-workspace--close-buffer-windows)
                 (lambda (&rest bufs) (setq closed-bufs bufs))))
        (zettel-workspace--hide-panels)
        ;; Both should be nil
        (should (equal closed-bufs (list nil nil)))))))

;;;; ---- Tests: sync-panels no orphans ----

(ert-deftest zettel-workspace-test-panels-sync-panels-no-orphans ()
  "sync-panels does not delete any windows when there are no orphans."
  (zettel-workspace-test--with-clean-state
    (let ((deleted nil))
      (cl-letf (((symbol-function 'zettel-workspace--orphaned-panel-p) (lambda (_) nil))
                ((symbol-function 'delete-window) (lambda (w) (push w deleted))))
        (zettel-workspace--sync-panels)
        (should-not deleted)))))

;;;; ---- Tests: on-window-change sync-panels error ----

(ert-deftest zettel-workspace-test-panels-on-window-change-sync-error ()
  "on-window-change propagates errors from sync-panels (no error swallowing)."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--sync-panels)
               (lambda () (error "sync failed")))
              ((symbol-function 'zettel-workspace--update-hide-overlay) #'ignore))
      (should-error (zettel-workspace--on-window-change) :type 'error))))

;;;; ---- Tests: initialize-input-buffer ----

(ert-deftest zettel-workspace-test-initialize-input-buffer-fresh ()
  "initialize-input-buffer enables zettel-workspace-input-mode and restores history
on a fresh buffer."
  (zettel-workspace-test--with-clean-state
    (let ((buf (generate-new-buffer " *init-input-fresh*"))
          (mode-called nil)
          (history-called nil))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--create-buffer)
                     (lambda (_ws &optional _s) buf))
                    ((symbol-function 'zettel-workspace-input-mode)
                     (lambda () (setq mode-called t)))
                    ((symbol-function 'zettel-workspace--history-restore)
                     (lambda (_ws) (setq history-called t))))
            (zettel-workspace--ws-put "test-ws" :project-dir temporary-file-directory)
            (zettel-workspace--initialize-input-buffer "test-ws")
            (should mode-called)
            (should history-called)
            (should (eq (zettel-workspace--ws-get "test-ws" :input-buffer) buf)))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest zettel-workspace-test-initialize-input-buffer-spellchecks-before-filling ()
  "initialize-input-buffer turns spellchecking on for WS after the mode and before
history fills it."
  (zettel-workspace-test--with-clean-state
    (let ((buf (generate-new-buffer " *init-input-spell*"))
          (calls nil))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--create-buffer)
                     (lambda (_ws &optional _s) buf))
                    ((symbol-function 'zettel-workspace-input-mode)
                     (lambda () (push 'mode calls)))
                    ((symbol-function 'zettel-workspace-spell-enable)
                     (lambda (ws) (push (list 'spell ws (current-buffer)) calls)))
                    ((symbol-function 'zettel-workspace--history-restore)
                     (lambda (_ws) (push 'history calls))))
            (zettel-workspace--ws-put "test-ws" :project-dir temporary-file-directory)
            (zettel-workspace--initialize-input-buffer "test-ws")
            (should (equal (reverse calls) (list 'mode (list 'spell "test-ws" buf) 'history))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest zettel-workspace-test-initialize-input-buffer-draws-the-held-prompt-waiting-line ()
  "A composer born after an Emacs restart re-reads the held-prompt ingress."
  (zettel-workspace-test--with-clean-state
    (let ((buf (generate-new-buffer " *init-input-waiting*"))
          (refreshed nil))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--create-buffer)
                     (lambda (_ws &optional _s) buf))
                    ((symbol-function 'zettel-workspace-input-mode) #'ignore)
                    ((symbol-function 'zettel-workspace--history-restore) #'ignore)
                    ((symbol-function 'zettel-workspace-held-ingress-refresh)
                     (lambda (ws) (push ws refreshed))))
            ;; Arrange
            (zettel-workspace--ws-put "test-ws" :project-dir temporary-file-directory)
            ;; Act
            (zettel-workspace--initialize-input-buffer "test-ws")
            ;; Assert
            (should (equal refreshed '("test-ws"))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest zettel-workspace-test-initialize-input-buffer-restores-unsent-input-after-history ()
  "A composer born after a restart gets its unsent input, once history is read."
  (zettel-workspace-test--with-clean-state
    (let ((buf (generate-new-buffer " *init-input-unsent*"))
          (calls nil))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--create-buffer)
                     (lambda (_ws &optional _s) buf))
                    ((symbol-function 'zettel-workspace-input-mode) #'ignore)
                    ((symbol-function 'zettel-workspace--history-restore)
                     (lambda (ws) (push (list :history ws) calls)))
                    ((symbol-function 'zettel-workspace--input-restore-unsent)
                     (lambda (ws) (push (list :unsent ws) calls)))
                    ((symbol-function 'zettel-workspace-held-ingress-refresh) #'ignore))
            ;; Arrange
            (zettel-workspace--ws-put "test-ws" :project-dir temporary-file-directory)
            ;; Act
            (zettel-workspace--initialize-input-buffer "test-ws")
            ;; Assert
            (should (equal (nreverse calls) '((:history "test-ws") (:unsent "test-ws")))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest zettel-workspace-test-initialize-input-buffer-records-an-already-pushed-initial-prompt ()
  "A composer born after the host view stated the initial prompt records it, after
history is read."
  (zettel-workspace-test--with-clean-state
    (let ((buf (generate-new-buffer " *init-input-initial*"))
          (said '(:content (:blocks ((:arm :text :value (:text "fix the feed"))))))
          (calls nil))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--create-buffer)
                     (lambda (_ws &optional _s) buf))
                    ((symbol-function 'zettel-workspace-input-mode) #'ignore)
                    ((symbol-function 'zettel-workspace-host-state)
                     (lambda (_ws) (list :initial-prompt said)))
                    ((symbol-function 'zettel-workspace--history-restore)
                     (lambda (ws) (push (list :history ws) calls)))
                    ((symbol-function 'zettel-workspace--history-record-initial-prompt)
                     (lambda (ws s) (push (list :initial ws s) calls)))
                    ((symbol-function 'zettel-workspace--input-restore-unsent) #'ignore)
                    ((symbol-function 'zettel-workspace-held-ingress-refresh) #'ignore))
            ;; Arrange
            (zettel-workspace--ws-put "test-ws" :project-dir temporary-file-directory)
            ;; Act
            (zettel-workspace--initialize-input-buffer "test-ws")
            ;; Assert
            (should (equal (nreverse calls)
                           (list '(:history "test-ws") (list :initial "test-ws" said)))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest zettel-workspace-test-initialize-input-buffer-carries-an-already-pushed-title ()
  "A title the daemon pushed BEFORE the composer existed still names it.
`zettel-workspace-host--apply-naming' runs on a push, so a buffer born after
the last one would otherwise wear the bare canonical name forever."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-host--by-name (make-hash-table :test 'equal))
          (buf (generate-new-buffer "*agent-panel-input-test-ws*")))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--create-buffer)
                     (lambda (_ws &optional _s) buf))
                    ((symbol-function 'zettel-workspace-input-mode) #'ignore)
                    ((symbol-function 'zettel-workspace--history-restore) #'ignore))
            ;; Arrange
            (zettel-workspace--ws-put "test-ws" :project-dir temporary-file-directory)
            (zettel-workspace-host--put "test-ws" :host (list :naming (list :title "the title")))
            ;; Act
            (zettel-workspace--initialize-input-buffer "test-ws")
            ;; Assert
            (should (equal (buffer-name buf) "*agent-panel-input-test-ws the title*")))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest zettel-workspace-test-initialize-input-buffer-without-a-title-is-canonical ()
  "No naming pushed yet is the ordinary early state, not a failure."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-host--by-name (make-hash-table :test 'equal))
          (buf (generate-new-buffer "*agent-panel-input-test-ws*")))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--create-buffer)
                     (lambda (_ws &optional _s) buf))
                    ((symbol-function 'zettel-workspace-input-mode) #'ignore)
                    ((symbol-function 'zettel-workspace--history-restore) #'ignore))
            ;; Arrange
            (zettel-workspace--ws-put "test-ws" :project-dir temporary-file-directory)
            ;; Act
            (zettel-workspace--initialize-input-buffer "test-ws")
            ;; Assert
            (should (equal (buffer-name buf) "*agent-panel-input-test-ws*")))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest zettel-workspace-test-initialize-input-buffer-already-initialized ()
  "initialize-input-buffer errors when the buffer is already in
zettel-workspace-input-mode."
  (zettel-workspace-test--with-clean-state
    (let ((buf (generate-new-buffer " *init-input-already*")))
      (unwind-protect
          (progn
            (with-current-buffer buf
              (setq major-mode 'zettel-workspace-input-mode))
            (cl-letf (((symbol-function 'zettel-workspace--create-buffer)
                       (lambda (_ws &optional _s) buf)))
              (zettel-workspace--ws-put "test-ws" :project-dir temporary-file-directory)
              (should-error (zettel-workspace--initialize-input-buffer "test-ws"))))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest zettel-workspace-test-initialize-input-buffer-requires-project-dir-before-mutation ()
  "Input creation fails before it records a composer without :project-dir."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
      (should-error (zettel-workspace--initialize-input-buffer "test-ws") :type 'error)
      (should-not (zettel-workspace--ws-get "test-ws" :input-buffer))
      (should-not (get-buffer "*agent-panel-input-test-ws*")))))

(ert-deftest zettel-workspace-test-panels-spc-o-C-kills-session ()
  "hide-and-preserve-status (SPC o C) kills through the frontend registry.
SPC o C means done-with-this-session; the plain SPC o c close only
puts the view away."
  (zettel-workspace-test--with-clean-state
    (let ((killed nil)
          (closed nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
                ((symbol-function 'zettel-workspace--on-simple-close)
                 (lambda (_ws) (setq closed t)))
                ((symbol-function 'zettel-workspace--ws-frontend)
                 (lambda (_ws) (zettel-workspace-frontend-create
                                :name 'probe
                                :open-fn #'ignore
                                :kill-fn (lambda (_ws) (setq killed t))
                                :running-p-fn #'ignore
                                :supported-backends '(claude)))))
        (zettel-workspace--hide-and-preserve-status)
        (should closed)
        (should killed)))))

(ert-deftest zettel-workspace-test-panels-on-simple-close-never-kills ()
  "The close itself must NOT kill: send-and-hide hides sessions that
keep running."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :project-dir "/tmp/ws1")
    (zettel-workspace--ws-put "ws1" :frontend 'vterm)
    (let ((killed nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
                ((symbol-function 'zettel-workspace--hide-panels) (lambda () nil))
                ((symbol-function 'zettel-workspace--ws-frontend)
                 (lambda (_ws) (zettel-workspace-frontend-create
                                :name 'probe :open-fn #'ignore
                                :kill-fn (lambda (_ws) (setq killed t))
                                :running-p-fn #'ignore
                                :supported-backends '(claude)))))
        (zettel-workspace--on-simple-close "ws1")
        (should-not killed)))))

;;;; ---- Tests: kill-workspace-buffers ----

(ert-deftest zettel-workspace-test-panels-kill-workspace-buffers/persp-mode-off ()
  "kill-workspace-buffers is a no-op when persp-mode is not active."
  (let ((persp-mode nil)
        (buf (get-buffer-create "*kwb-persp-off*")))
    (unwind-protect
        (progn
          (zettel-workspace--kill-workspace-buffers "some-ws")
          ;; Buffer survives because persp-mode is off.
          (should (buffer-live-p buf)))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-panels-kill-workspace-buffers/no-persp-for-ws ()
  "kill-workspace-buffers is a no-op when the persp does not exist."
  (let ((persp-mode t)
        (buf (get-buffer-create "*kwb-no-persp*")))
    (unwind-protect
        (cl-letf (((symbol-function 'persp-get-by-name) (lambda (_ws) nil)))
          (zettel-workspace--kill-workspace-buffers "ghost-ws")
          (should (buffer-live-p buf)))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-panels-kill-workspace-buffers/symbol-persp-skipped ()
  "kill-workspace-buffers skips when persp-get-by-name returns the persp-not-persp
keyword.
persp-mode returns the :nil keyword (persp-not-persp) when the perspective
does not exist — --ws-resolve-persp normalizes it to nil so the buffers
loop is skipped entirely."
  (let ((persp-mode t)
        (buf (get-buffer-create "*kwb-symbol-persp*"))
        (persp-buffers-called nil))
    (unwind-protect
        (cl-letf (((symbol-function 'persp-get-by-name) (lambda (_ws) :nil))
                  ((symbol-function 'persp-buffers)
                   (lambda (_p) (setq persp-buffers-called t) nil)))
          (zettel-workspace--kill-workspace-buffers "sym-ws")
          (should-not persp-buffers-called)
          (should (buffer-live-p buf)))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-panels-kill-workspace-buffers/kills-all-live-buffers ()
  "kill-workspace-buffers kills every live buffer returned by persp-buffers."
  (let ((persp-mode t)
        (b1 (get-buffer-create "*kwb-live-1*"))
        (b2 (get-buffer-create "*kwb-live-2*"))
        (b3 (get-buffer-create "*kwb-live-3*")))
    (unwind-protect
        (cl-letf (((symbol-function 'persp-get-by-name) (lambda (_ws) (list 'persp)))
                  ((symbol-function 'persp-buffers) (lambda (_p) (list b1 b2 b3))))
          (zettel-workspace--kill-workspace-buffers "live-ws")
          (should-not (buffer-live-p b1))
          (should-not (buffer-live-p b2))
          (should-not (buffer-live-p b3)))
      (dolist (b (list b1 b2 b3))
        (when (buffer-live-p b) (kill-buffer b))))))

(ert-deftest zettel-workspace-test-panels-kill-workspace-buffers/skips-dead-and-nil ()
  "kill-workspace-buffers tolerates dead and nil entries in the buffer list."
  (let ((persp-mode t)
        (live (get-buffer-create "*kwb-mixed-live*"))
        (dead (get-buffer-create "*kwb-mixed-dead*")))
    (kill-buffer dead)
    (unwind-protect
        (cl-letf (((symbol-function 'persp-get-by-name) (lambda (_ws) (list 'persp)))
                  ((symbol-function 'persp-buffers) (lambda (_p) (list nil dead live))))
          ;; Should not error despite nil / dead entries.
          (zettel-workspace--kill-workspace-buffers "mixed-ws")
          (should-not (buffer-live-p live)))
      (when (buffer-live-p live) (kill-buffer live)))))

(ert-deftest zettel-workspace-test-panels-kill-workspace-buffers/spares-a-buffer-the-landing-persp-holds ()
  "An unowned buffer another live persp also holds -- the landing workspace's
among them -- survives the teardown."
  ;; Arrange
  (let ((persp-mode t)
        (shared (get-buffer-create "*kwb-shared*")))
    (unwind-protect
        (cl-letf (((symbol-function 'persp-get-by-name) (lambda (_ws) (list 'persp)))
                  ((symbol-function 'persp-buffers) (lambda (_p) (list shared)))
                  ((symbol-function 'persp-other-persps-with-buffer-except-nil)
                   (lambda (&rest _) (list 'keeper-persp))))
          ;; Act
          (zettel-workspace--kill-workspace-buffers "live-ws")
          ;; Assert
          (should (buffer-live-p shared)))
      (when (buffer-live-p shared) (kill-buffer shared)))))

(ert-deftest zettel-workspace-test-panels-kill-workspace-buffers/spares-foreign-owned ()
  "kill-workspace-buffers does NOT kill a buffer owned by a different workspace.
Regression guard: persp-mode can drift another workspace's live agent panel
into this persp, and nuking it would wipe that workspace's running session."
  (let ((persp-mode t)
        (foreign (get-buffer-create "*agent-panel-other-ws*")))
    (with-current-buffer foreign
      (setq-local zettel-workspace--owning-workspace "other-ws"))
    (unwind-protect
        (cl-letf (((symbol-function 'persp-get-by-name) (lambda (_ws) (list 'persp)))
                  ((symbol-function 'persp-buffers) (lambda (_p) (list foreign))))
          (zettel-workspace--kill-workspace-buffers "this-ws")
          (should (buffer-live-p foreign)))
      (when (buffer-live-p foreign) (kill-buffer foreign)))))

(ert-deftest zettel-workspace-test-panels-kill-workspace-buffers/kills-own-owned ()
  "kill-workspace-buffers kills a buffer owned by the workspace being killed."
  (let ((persp-mode t)
        (own (get-buffer-create "*agent-panel-this-ws*")))
    (with-current-buffer own
      (setq-local zettel-workspace--owning-workspace "this-ws"))
    (unwind-protect
        (cl-letf (((symbol-function 'persp-get-by-name) (lambda (_ws) (list 'persp)))
                  ((symbol-function 'persp-buffers) (lambda (_p) (list own))))
          (zettel-workspace--kill-workspace-buffers "this-ws")
          (should-not (buffer-live-p own)))
      (when (buffer-live-p own) (kill-buffer own)))))

(ert-deftest zettel-workspace-test-panels-kill-workspace-buffers/kills-attached-process ()
  "kill-workspace-buffers cleans up a mocked process attached to a buffer."
  (let* ((persp-mode t)
         (buf (get-buffer-create "*kwb-proc*"))
         (proc 'kwb-fake-proc)
         (deleted-procs nil)
         (query-flags nil)
         (scheduled-procs nil))
    (unwind-protect
        (cl-letf (((symbol-function 'persp-get-by-name) (lambda (_ws) (list 'persp)))
                  ((symbol-function 'persp-buffers) (lambda (_p) (list buf)))
                  ((symbol-function 'get-buffer-process)
                   (lambda (candidate) (and (eq candidate buf) proc)))
                  ((symbol-function 'process-name)
                   (lambda (candidate)
                     (if (eq candidate proc)
                         "kwb-fake-proc"
                       (error "Unexpected process double: %S" candidate))))
                  ((symbol-function 'delete-process)
                   (lambda (p) (push p deleted-procs)))
                  ((symbol-function 'set-process-query-on-exit-flag)
                   (lambda (p flag) (push (cons p flag) query-flags)))
                  ((symbol-function 'zettel-workspace--schedule-sigkill)
                   (lambda (p) (push p scheduled-procs))))
          (zettel-workspace--kill-workspace-buffers "proc-ws")
          (should (equal deleted-procs (list proc)))
          (should (equal query-flags (list (cons proc nil))))
          (should (equal scheduled-procs (list proc)))
          (should-not (buffer-live-p buf)))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-panels-kill-workspace-buffers/kills-modified-buffer-without-prompt ()
  "kill-workspace-buffers kills a modified file-visiting buffer without prompting."
  (let* ((persp-mode t)
         (buf (get-buffer-create "*kwb-modified*")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (insert "unsaved work")
            (set-buffer-modified-p t))
          ;; If kill-buffer-query-functions were consulted this would block
          ;; interactively; in batch mode an unbound y-or-n-p would error.
          (cl-letf (((symbol-function 'persp-get-by-name) (lambda (_ws) (list 'persp)))
                    ((symbol-function 'persp-buffers) (lambda (_p) (list buf))))
            (zettel-workspace--kill-workspace-buffers "modified-ws"))
          (should-not (buffer-live-p buf)))
      (when (buffer-live-p buf)
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-panels-kill-workspace-buffers/continues-after-error ()
  "kill-workspace-buffers keeps killing remaining buffers when one errors."
  (let ((persp-mode t)
        (b1 (get-buffer-create "*kwb-err-1*"))
        (b2 (get-buffer-create "*kwb-err-2*"))
        (b3 (get-buffer-create "*kwb-err-3*"))
        (original-kill-buffer (symbol-function 'kill-buffer)))
    (unwind-protect
        (cl-letf (((symbol-function 'persp-get-by-name) (lambda (_ws) (list 'persp)))
                  ((symbol-function 'persp-buffers) (lambda (_p) (list b1 b2 b3)))
                  ((symbol-function 'kill-buffer)
                   (lambda (b)
                     (if (eq b b2)
                         (error "simulated kill failure")
                       (funcall original-kill-buffer b)))))
          (zettel-workspace--kill-workspace-buffers "err-ws")
          ;; b1 killed normally, b2 errored (still live), b3 killed after the error.
          (should-not (buffer-live-p b1))
          (should (buffer-live-p b2))
          (should-not (buffer-live-p b3)))
      (dolist (b (list b1 b2 b3))
        (when (buffer-live-p b) (kill-buffer b))))))

;;;; ---- Tests: schedule-sigkill ----

(ert-deftest zettel-workspace-test-panels-schedule-sigkill-schedules-timer ()
  "schedule-sigkill schedules a timer to call sigkill-if-alive."
  (zettel-workspace-test--with-clean-state
    (let ((scheduled-fn nil)
          (scheduled-delay nil))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (delay _repeat fn &rest _args)
                   (setq scheduled-delay delay)
                   (setq scheduled-fn fn))))
        (zettel-workspace--schedule-sigkill 'fake-proc)
        (should (= scheduled-delay 0.5))
        (should (eq scheduled-fn #'zettel-workspace--sigkill-if-alive))))))

;;;; ---- Tests: sigkill-if-alive with live process ----

(ert-deftest zettel-workspace-test-panels-sigkill-if-alive-live-process ()
  "sigkill-if-alive sends SIGKILL to a live process."
  (let ((signaled nil))
    (cl-letf (((symbol-function 'process-live-p) (lambda (_proc) t))
              ((symbol-function 'signal-process)
               (lambda (proc sig) (setq signaled (list proc sig)))))
      (zettel-workspace--sigkill-if-alive 'fake-proc)
      (should (equal signaled '(fake-proc SIGKILL))))))

;;;; ---- Tests: zettel-workspace-restart ----

(ert-deftest zettel-workspace-test-panels-restart-dispatches-through-frontend ()
  "zettel-workspace-restart is frontend-blind: it dispatches through whatever
restart-fn the workspace's frontend registers."
  (zettel-workspace-test--with-clean-state
    (let ((restarted nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'zettel-workspace--ws-frontend)
                 (lambda (_ws)
                   (zettel-workspace-frontend-create
                    :name 'probe :open-fn #'ignore :kill-fn #'ignore
                    :running-p-fn #'ignore
                    :restart-fn (lambda (ws) (setq restarted ws))
                    :supported-backends '(claude)))))
        (zettel-workspace-restart)
        (should (equal restarted "test-ws"))))))

;;;; ---- Tests: zettel-workspace-kill no workspace ----

(ert-deftest zettel-workspace-test-panels-kill-no-workspace ()
  "zettel-workspace-kill errors when no active workspace."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () nil)))
      (should-error (zettel-workspace-kill)))))

(ert-deftest zettel-workspace-test-panels-kill-dispatches-through-frontend ()
  "zettel-workspace-kill is frontend-blind: it dispatches through whatever kill-fn
the workspace's frontend registers, which is what actually resets the
state axes."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :frontend-buffer nil)
    (let ((killed-ws nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
                ((symbol-function 'zettel-workspace--ws-frontend)
                 (lambda (_ws)
                   (zettel-workspace-frontend-create
                    :name 'probe :open-fn #'ignore
                    :kill-fn (lambda (ws)
                               (setq killed-ws ws)
                               (zettel-workspace--ws-put ws :agent-state nil)
                               (zettel-workspace--ws-put ws :repl-state nil))
                    :running-p-fn #'ignore
                    :supported-backends '(claude)))))
        (zettel-workspace-kill)
        (should (equal killed-ws "ws1"))
        (should-not (zettel-workspace--ws-get "ws1" :agent-state))
        (should-not (zettel-workspace--ws-get "ws1" :repl-state))))))

;;;; ---- Tests: redirect-from-agent-before-save with agent window ----

(ert-deftest zettel-workspace-test-panels-redirect-claude-to-other-window ()
  "redirect-from-agent-before-save selects a non-agent window when current is the
agent."
  (zettel-workspace-test--with-clean-state
    (let ((agent-buf (get-buffer-create "*agent-frontend-abcd1234*"))
          (regular-buf (get-buffer-create "*regular-buf*"))
          (new-win nil))
      (unwind-protect
          (progn
            (switch-to-buffer agent-buf)
            (setq new-win (split-window))
            (set-window-buffer new-win regular-buf)
            (zettel-workspace--redirect-from-agent-before-save)
            ;; Should have redirected to the window showing regular-buf
            (should (eq (window-buffer (selected-window)) regular-buf)))
        (when (and new-win (window-live-p new-win))
          (ignore-errors (delete-window new-win)))
        (switch-to-buffer "*scratch*")
        (when (buffer-live-p agent-buf) (kill-buffer agent-buf))
        (when (buffer-live-p regular-buf) (kill-buffer regular-buf))))))

;;;; ---- Tests: redirect-from-agent-before-save fullscreen case ----

(ert-deftest zettel-workspace-test-panels-redirect-claude-only-window ()
  "redirect-from-agent-before-save skips redirect when the agent is the only
window."
  (zettel-workspace-test--with-clean-state
    (let ((agent-buf (get-buffer-create "*agent-frontend-abcd1234*")))
      (unwind-protect
          (progn
            (delete-other-windows)
            (switch-to-buffer agent-buf)
            ;; Only one window shows the agent -- cl-find-if returns nil since
            ;; the only window is also an agent window
            (zettel-workspace--redirect-from-agent-before-save)
            ;; Should still be on the same agent buffer (no redirect target)
            (should (eq (window-buffer (selected-window)) agent-buf)))
        (switch-to-buffer "*scratch*")
        (when (buffer-live-p agent-buf) (kill-buffer agent-buf))))))

;;;; ---- Tests: redirect-from-agent-before-save side/dedicated windows ----

(ert-deftest zettel-workspace-test-panels-redirect-from-side-window ()
  "Redirect fires when selected window is a side window.

Regression: a side window selected at persp save time would otherwise be
restored as the selected window, causing `+workspace/kill's fallback
`switch-to-buffer' to split a new window for the doom splash buffer."
  (zettel-workspace-test--with-clean-state
    (delete-other-windows)
    (let* ((regular-buf (get-buffer-create "*regular-buf*"))
           (side-buf    (get-buffer-create "*side-buf*"))
           (main-win    (selected-window))
           (side-win    nil))
      (unwind-protect
          (progn
            (set-window-buffer main-win regular-buf)
            (setq side-win
                  (display-buffer-in-side-window side-buf '((side . right))))
            (should (window-live-p side-win))
            (select-window side-win)
            (zettel-workspace--redirect-from-agent-before-save)
            (should (eq (selected-window) main-win))
            (should (eq (window-buffer (selected-window)) regular-buf)))
        (when (and side-win (window-live-p side-win))
          (ignore-errors (delete-window side-win)))
        (set-window-buffer (selected-window) "*scratch*")
        (when (buffer-live-p regular-buf) (kill-buffer regular-buf))
        (when (buffer-live-p side-buf) (kill-buffer side-buf))))))

(ert-deftest zettel-workspace-test-panels-redirect-from-dedicated-window ()
  "Redirect fires when selected window is dedicated.

Dedicated windows cause `switch-to-buffer' to fall back to pop-up
behavior and split, which is what produced the spurious splash buffer
window after a kill."
  (zettel-workspace-test--with-clean-state
    (let* ((regular-buf (get-buffer-create "*regular-buf*"))
           (dedicated-buf (get-buffer-create "*dedicated-buf*"))
           (main-win (selected-window))
           (extra-win nil))
      (unwind-protect
          (progn
            (set-window-buffer main-win regular-buf)
            (setq extra-win (split-window))
            (set-window-buffer extra-win dedicated-buf)
            (set-window-dedicated-p extra-win t)
            (select-window extra-win)
            (zettel-workspace--redirect-from-agent-before-save)
            (should (eq (selected-window) main-win))
            (should (eq (window-buffer (selected-window)) regular-buf)))
        (when (and extra-win (window-live-p extra-win))
          (set-window-dedicated-p extra-win nil)
          (ignore-errors (delete-window extra-win)))
        (set-window-buffer (selected-window) "*scratch*")
        (when (buffer-live-p regular-buf) (kill-buffer regular-buf))
        (when (buffer-live-p dedicated-buf) (kill-buffer dedicated-buf))))))

(ert-deftest zettel-workspace-test-panels-redirect-skips-side-window-as-target ()
  "Redirect target must skip side windows even when selected is an agent panel.

Regression: the previous predicate `non-agent-panel-window-p' returned
t for a non-agent side window, so `cl-find-if' could pick the side
window as the redirect destination — defeating the purpose of the
redirect."
  (zettel-workspace-test--with-clean-state
    (delete-other-windows)
    (let* ((agent-buf (get-buffer-create "*agent-frontend-abcd1234*"))
           (regular-buf (get-buffer-create "*regular-buf*"))
           (side-buf    (get-buffer-create "*side-buf*"))
           (agent-win (selected-window))
           (regular-win nil)
           (side-win nil))
      (unwind-protect
          (progn
            (set-window-buffer agent-win agent-buf)
            (setq regular-win (split-window agent-win nil 'below))
            (set-window-buffer regular-win regular-buf)
            (setq side-win
                  (display-buffer-in-side-window side-buf '((side . right))))
            (should (window-live-p side-win))
            (select-window agent-win)
            (zettel-workspace--redirect-from-agent-before-save)
            (should (eq (selected-window) regular-win))
            (should (eq (window-buffer (selected-window)) regular-buf)))
        (when (and side-win (window-live-p side-win))
          (ignore-errors (delete-window side-win)))
        (when (and regular-win (window-live-p regular-win))
          (ignore-errors (delete-window regular-win)))
        (set-window-buffer (selected-window) "*scratch*")
        (when (buffer-live-p agent-buf) (kill-buffer agent-buf))
        (when (buffer-live-p regular-buf) (kill-buffer regular-buf))
        (when (buffer-live-p side-buf) (kill-buffer side-buf))))))

(ert-deftest zettel-workspace-test-panels-redirect-skips-dedicated-as-target ()
  "Redirect target must skip dedicated windows."
  (zettel-workspace-test--with-clean-state
    (delete-other-windows)
    (let* ((agent-buf (get-buffer-create "*agent-frontend-abcd1234*"))
           (regular-buf (get-buffer-create "*regular-buf*"))
           (ded-buf (get-buffer-create "*ded-buf*"))
           (agent-win (selected-window))
           (regular-win nil)
           (ded-win nil))
      (unwind-protect
          (progn
            (set-window-buffer agent-win agent-buf)
            (setq ded-win (split-window agent-win nil 'right))
            (set-window-buffer ded-win ded-buf)
            (set-window-dedicated-p ded-win t)
            (setq regular-win (split-window agent-win nil 'below))
            (set-window-buffer regular-win regular-buf)
            (select-window agent-win)
            (zettel-workspace--redirect-from-agent-before-save)
            (should (eq (selected-window) regular-win))
            (should (eq (window-buffer (selected-window)) regular-buf)))
        (when (and ded-win (window-live-p ded-win))
          (set-window-dedicated-p ded-win nil)
          (ignore-errors (delete-window ded-win)))
        (when (and regular-win (window-live-p regular-win))
          (ignore-errors (delete-window regular-win)))
        (set-window-buffer (selected-window) "*scratch*")
        (when (buffer-live-p agent-buf) (kill-buffer agent-buf))
        (when (buffer-live-p regular-buf) (kill-buffer regular-buf))
        (when (buffer-live-p ded-buf) (kill-buffer ded-buf))))))

;;;; ---- Tests: save-target-window-p ----

(ert-deftest zettel-workspace-test-panels-save-target-window-p-regular ()
  "save-target-window-p returns non-nil for a plain window."
  (zettel-workspace-test--with-clean-state
    (should (zettel-workspace--save-target-window-p (selected-window)))))

(ert-deftest zettel-workspace-test-panels-save-target-window-p-agent-panel ()
  "save-target-window-p returns nil for a window showing an agent panel."
  (zettel-workspace-test--with-clean-state
    (let ((agent-buf (get-buffer-create "*agent-frontend-abcd1234*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) agent-buf)
            (should-not (zettel-workspace--save-target-window-p (selected-window))))
        (set-window-buffer (selected-window) "*scratch*")
        (when (buffer-live-p agent-buf) (kill-buffer agent-buf))))))

(ert-deftest zettel-workspace-test-panels-save-target-window-p-side-window ()
  "save-target-window-p returns nil for a side window."
  (zettel-workspace-test--with-clean-state
    (delete-other-windows)
    (let* ((side-buf (get-buffer-create "*side-buf*"))
           (side-win (display-buffer-in-side-window side-buf '((side . right)))))
      (unwind-protect
          (should-not (zettel-workspace--save-target-window-p side-win))
        (when (and side-win (window-live-p side-win))
          (ignore-errors (delete-window side-win)))
        (when (buffer-live-p side-buf) (kill-buffer side-buf))))))

(ert-deftest zettel-workspace-test-panels-save-target-window-p-dedicated ()
  "save-target-window-p returns nil for a dedicated window."
  (zettel-workspace-test--with-clean-state
    (delete-other-windows)
    (let ((extra (split-window)))
      (unwind-protect
          (progn
            (set-window-dedicated-p extra t)
            (should-not (zettel-workspace--save-target-window-p extra)))
        (when (window-live-p extra)
          (set-window-dedicated-p extra nil)
          (ignore-errors (delete-window extra)))))))

;;;; ---- Tests: fullscreen-and-focus ----

(ert-deftest zettel-workspace-test-panels-fullscreen-and-focus-claude-branch-does-not-maximize ()
  "fullscreen-and-focus in an agent buffer only focuses input, never maximizes.
The agent panels already fill the frame (fullscreen is the sole
display format), so the agent branch must NOT touch the non-agent
maximize state (`zettel-workspace--window-fullscreen-config') nor sweep
windows."
  (zettel-workspace-test--with-clean-state
    (let ((sweep-called nil)
          (zettel-workspace--window-fullscreen-config nil)
          (agent-buf (get-buffer-create "*agent-frontend-abcd1234*")))
      (unwind-protect
          (progn
            (switch-to-buffer agent-buf)
            (cl-letf (((symbol-function 'zettel-workspace-window--delete-where)
                       (lambda (&rest _) (setq sweep-called t) nil))
                      ((symbol-function '+workspace-current-name) (lambda () "test-ws")))
              (zettel-workspace-fullscreen-and-focus)
              (should-not sweep-called)
              (should-not zettel-workspace--window-fullscreen-config)))
        (switch-to-buffer "*scratch*")
        (when (buffer-live-p agent-buf) (kill-buffer agent-buf))))))

(ert-deftest zettel-workspace-test-panels-fullscreen-and-focus-toggles-a-work-window ()
  "The non-agent fullscreen toggle still maximizes and then restores.
Nothing about the `:fullscreen-config' staleness rule touches
`zettel-workspace--window-fullscreen-config', the toggle's OWN saved layout:
one press leaves a single work window, the next brings the other window
back."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((work-buf  (get-buffer-create "*fullscreen-toggle-work*"))
          (other-buf (get-buffer-create "*fullscreen-toggle-other*"))
          (zettel-workspace--window-fullscreen-config nil))
      (unwind-protect
          (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws")))
            (delete-other-windows)
            (set-window-buffer (selected-window) work-buf)
            (set-window-buffer (split-window-right) other-buf)
            (select-window (get-buffer-window work-buf))
            ;; Act — maximize.
            (zettel-workspace-fullscreen-and-focus)
            ;; Assert — only the work window is left, and the layout is held.
            (should-not (get-buffer-window other-buf))
            (should (get-buffer-window work-buf))
            (should zettel-workspace--window-fullscreen-config)
            ;; Act — toggle back.
            (zettel-workspace-fullscreen-and-focus)
            ;; Assert — the second window returns and the hold is released.
            (should (get-buffer-window other-buf))
            (should (get-buffer-window work-buf))
            (should-not zettel-workspace--window-fullscreen-config))
        (mapc (lambda (b) (when (buffer-live-p b) (kill-buffer b)))
              (list work-buf other-buf))
        (delete-other-windows)))))

(ert-deftest zettel-workspace-test-panels-fullscreen-and-focus-selects-input ()
  "fullscreen-and-focus selects the input window after toggling when in an agent
buffer."
  (zettel-workspace-test--with-clean-state
    (let ((input-buf (get-buffer-create "*agent-panel-input-abcd1234*"))
          (agent-buf (get-buffer-create "*agent-frontend-abcd1234*"))
          (new-win nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
            (switch-to-buffer agent-buf)
            (setq new-win (split-window))
            (set-window-buffer new-win input-buf)
            (cl-letf (
                      ((symbol-function '+workspace-current-name) (lambda () "test-ws")))
              (zettel-workspace-fullscreen-and-focus)
              (should (eq (window-buffer (selected-window)) input-buf))))
        (when (and new-win (window-live-p new-win))
          (ignore-errors (delete-window new-win)))
        (switch-to-buffer "*scratch*")
        (when (buffer-live-p input-buf) (kill-buffer input-buf))
        (when (buffer-live-p agent-buf) (kill-buffer agent-buf))))))

(ert-deftest zettel-workspace-test-panels-fullscreen-and-focus-no-insert-state ()
  "fullscreen-and-focus does NOT enter evil insert state after focusing input."
  (zettel-workspace-test--with-clean-state
    (let ((input-buf (get-buffer-create "*agent-panel-input-abcd1234*"))
          (agent-buf (get-buffer-create "*agent-frontend-abcd1234*"))
          (new-win nil)
          (insert-called nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
            (switch-to-buffer agent-buf)
            (setq new-win (split-window))
            (set-window-buffer new-win input-buf)
            (cl-letf (
                      ((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                      ((symbol-function 'evil-insert-state)
                       (lambda (&rest _) (setq insert-called t))))
              (zettel-workspace-fullscreen-and-focus)
              (should-not insert-called)))
        (when (and new-win (window-live-p new-win))
          (ignore-errors (delete-window new-win)))
        (switch-to-buffer "*scratch*")
        (when (buffer-live-p input-buf) (kill-buffer input-buf))
        (when (buffer-live-p agent-buf) (kill-buffer agent-buf))))))

(ert-deftest zettel-workspace-test-panels-fullscreen-and-focus-no-input-window ()
  "fullscreen-and-focus does not error when in an agent buffer but input has no
window."
  (zettel-workspace-test--with-clean-state
    (let ((input-buf (get-buffer-create "*test-fs-no-win*"))
          (agent-buf (get-buffer-create "*agent-frontend-abcd1234*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
            (switch-to-buffer agent-buf)
            (cl-letf (
                      ((symbol-function '+workspace-current-name) (lambda () "test-ws")))
              ;; Input buffer exists but is not displayed — should not error
              (zettel-workspace-fullscreen-and-focus)
              (should-not (eq (window-buffer (selected-window)) input-buf))))
        (switch-to-buffer "*scratch*")
        (when (buffer-live-p input-buf) (kill-buffer input-buf))
        (when (buffer-live-p agent-buf) (kill-buffer agent-buf))))))

(ert-deftest zettel-workspace-test-panels-fullscreen-and-focus-no-input-buffer ()
  "fullscreen-and-focus does not error when in an agent buffer but no input buffer
is set."
  (zettel-workspace-test--with-clean-state
    (let ((agent-buf (get-buffer-create "*agent-frontend-abcd1234*")))
      (unwind-protect
          (progn
            (switch-to-buffer agent-buf)
            (cl-letf (
                      ((symbol-function '+workspace-current-name) (lambda () "test-ws")))
              ;; No input buffer at all — should not error
              (zettel-workspace-fullscreen-and-focus)))
        (switch-to-buffer "*scratch*")
        (when (buffer-live-p agent-buf) (kill-buffer agent-buf))))))

(ert-deftest zettel-workspace-test-panels-fullscreen-and-focus-non-agent-maximizes ()
  "fullscreen-and-focus saves config and sweeps other windows when not in an agent
buffer."
  (zettel-workspace-test--with-clean-state
    (let ((sweep-called nil)
          (zettel-workspace--window-fullscreen-config nil))
      (switch-to-buffer (get-buffer-create "*other*"))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace-window--delete-where)
                     (lambda (&rest _) (setq sweep-called t) nil)))
            (zettel-workspace-fullscreen-and-focus)
            (should sweep-called)
            (should zettel-workspace--window-fullscreen-config))
        (setq zettel-workspace--window-fullscreen-config nil)
        (when (get-buffer "*other*") (kill-buffer "*other*"))))))

(ert-deftest zettel-workspace-test-panels-fullscreen-and-focus-non-agent-preserves-side-window ()
  "fullscreen-and-focus does NOT delete side windows when maximizing a non-agent
buffer."
  (zettel-workspace-test--with-clean-state
    (let* ((other-buf (get-buffer-create "*other-fs*"))
           (side-buf (get-buffer-create "*agent-side-fs*"))
           (zettel-workspace--window-fullscreen-config nil)
           (predicate-captured nil)
           (skip-captured nil))
      (switch-to-buffer other-buf)
      (unwind-protect
          (let ((fake-side-win (split-window-right)))
            (set-window-buffer fake-side-win side-buf)
            (set-window-parameter fake-side-win 'window-side 'left)
            (cl-letf (((symbol-function 'zettel-workspace-window--delete-where)
                       (lambda (pred &rest args)
                         (setq predicate-captured pred
                               skip-captured (plist-get args :skip-side-windows))
                         nil)))
              (zettel-workspace-fullscreen-and-focus)
              ;; The sweep must skip side windows by default (side window survives).
              (should (or (null skip-captured) (eq skip-captured t)))
              ;; Predicate keeps the selected (non-side) window and would
              ;; target the side window if side-windows were not skipped.
              (should (functionp predicate-captured))
              (should-not (funcall predicate-captured (selected-window)))
              (should (funcall predicate-captured fake-side-win))))
        (setq zettel-workspace--window-fullscreen-config nil)
        (when (buffer-live-p side-buf) (kill-buffer side-buf))
        (when (buffer-live-p other-buf) (kill-buffer other-buf))))))

(ert-deftest zettel-workspace-test-panels-fullscreen-and-focus-non-agent-real-side-window-survives ()
  "End-to-end: maximizing a non-agent buffer leaves a real side window alive."
  (zettel-workspace-test--with-clean-state
    (let* ((other-buf (get-buffer-create "*other-fs-real*"))
           (extra-buf (get-buffer-create "*extra-fs-real*"))
           (side-buf (get-buffer-create "*agent-side-fs-real*"))
           (zettel-workspace--window-fullscreen-config nil))
      (switch-to-buffer other-buf)
      (unwind-protect
          (let* ((extra-win (split-window-below))
                 (side-win (display-buffer-in-side-window
                            side-buf
                            '((side . left) (slot . 0)))))
            (set-window-buffer extra-win extra-buf)
            (should (window-live-p side-win))
            (zettel-workspace-fullscreen-and-focus)
            ;; The side window is still alive after fullscreen.
            (should (window-live-p side-win))
            ;; Extra non-side window was swept.
            (should-not (window-live-p extra-win)))
        (setq zettel-workspace--window-fullscreen-config nil)
        (dolist (buf (list side-buf extra-buf other-buf))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

(ert-deftest zettel-workspace-test-panels-fullscreen-and-focus-non-agent-restores ()
  "fullscreen-and-focus restores saved config on second press when not in an agent
buffer."
  (zettel-workspace-test--with-clean-state
    (let* ((restore-called nil)
           (fake-config (list 'fake-window-config))
           (zettel-workspace--window-fullscreen-config fake-config))
      (switch-to-buffer (get-buffer-create "*other*"))
      (unwind-protect
          (cl-letf (((symbol-function 'set-window-configuration)
                     (lambda (cfg &rest _) (when (eq cfg fake-config) (setq restore-called t)))))
            (zettel-workspace-fullscreen-and-focus)
            (should restore-called)
            (should-not zettel-workspace--window-fullscreen-config))
        (setq zettel-workspace--window-fullscreen-config nil)
        (when (get-buffer "*other*") (kill-buffer "*other*"))))))

;;;; ---- Tests: --first-live-leaf ----

(ert-deftest zettel-workspace-test-panels-first-live-leaf-nil ()
  "`zettel-workspace--first-live-leaf' returns nil for nil input."
  (should-not (zettel-workspace--first-live-leaf nil)))

(ert-deftest zettel-workspace-test-panels-first-live-leaf-on-leaf ()
  "`zettel-workspace--first-live-leaf' returns WIN when WIN is already a live leaf."
  (zettel-workspace-test--with-clean-state
    (let ((leaf (selected-window)))
      (should (eq (zettel-workspace--first-live-leaf leaf) leaf)))))

(ert-deftest zettel-workspace-test-panels-first-live-leaf-descends-container ()
  "`zettel-workspace--first-live-leaf' descends an internal container window
to find a live leaf.  Real-world trigger: `window-main-window' returns
an internal container when the main area has been split."
  (zettel-workspace-test--with-clean-state
    (let ((main-buf (get-buffer-create "*fs-leaf-main*"))
          (extra-buf (get-buffer-create "*fs-leaf-extra*"))
          (side-buf (get-buffer-create "*fs-leaf-side*")))
      (unwind-protect
          (progn
            (switch-to-buffer main-buf)
            (let* ((main-win (selected-window))
                   (extra-win (split-window-below)))
              (set-window-buffer extra-win extra-buf)
              (display-buffer-in-side-window side-buf '((side . left) (slot . 0)))
              (let* ((root (window-main-window))
                     (leaf (zettel-workspace--first-live-leaf root)))
                (should-not (window-live-p root))
                (should (window-live-p leaf))
                (should (memq leaf (list main-win extra-win))))))
        (dolist (buf (list side-buf extra-buf main-buf))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

;;;; ---- Tests: --fullscreen-leave-side-window ----

(ert-deftest zettel-workspace-test-panels-fullscreen-leave-side-window-noop-on-main ()
  "`zettel-workspace--fullscreen-leave-side-window' does NOT change selection
when the selected window is already a non-side main-area window."
  (zettel-workspace-test--with-clean-state
    (let ((other-buf (get-buffer-create "*fs-leave-side-noop*")))
      (unwind-protect
          (progn
            (switch-to-buffer other-buf)
            (let ((orig (selected-window)))
              (zettel-workspace--fullscreen-leave-side-window)
              (should (eq (selected-window) orig))))
        (when (buffer-live-p other-buf) (kill-buffer other-buf))))))

(ert-deftest zettel-workspace-test-panels-fullscreen-leave-side-window-from-side-window ()
  "`zettel-workspace--fullscreen-leave-side-window' selects the frame's main
window when invoked from a side window."
  (zettel-workspace-test--with-clean-state
    (let ((main-buf (get-buffer-create "*fs-leave-side-main*"))
          (side-buf (get-buffer-create "*fs-leave-side-buf*")))
      (unwind-protect
          (progn
            (switch-to-buffer main-buf)
            (let* ((main-win (selected-window))
                   (side-win (display-buffer-in-side-window
                              side-buf
                              '((side . left) (slot . 0)))))
              (select-window side-win)
              (should (zettel-workspace-window--side-window-p (selected-window)))
              (zettel-workspace--fullscreen-leave-side-window)
              (should-not (zettel-workspace-window--side-window-p (selected-window)))
              (should (eq (selected-window) main-win))))
        (dolist (buf (list side-buf main-buf))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

;;;; ---- Tests: fullscreen-and-focus side-window redirect ----

(ert-deftest zettel-workspace-test-panels-fullscreen-and-focus-from-side-window-preserves-main ()
  "When invoked from inside a side window with several main windows
visible, `zettel-workspace-fullscreen-and-focus' leaves the
originally-focused main window's siblings swept and the side window
alive — crucially, the originating main window survives instead of
being sacrificed because the side window was the `keep' anchor."
  (zettel-workspace-test--with-clean-state
    (let ((main-buf (get-buffer-create "*fs-from-side-main*"))
          (extra-buf (get-buffer-create "*fs-from-side-extra*"))
          (side-buf (get-buffer-create "*fs-from-side-window*"))
          (zettel-workspace--window-fullscreen-config nil))
      (unwind-protect
          (progn
            (switch-to-buffer main-buf)
            (let* ((main-win (selected-window))
                   (extra-win (split-window-below)))
              (set-window-buffer extra-win extra-buf)
              (let ((side-win (display-buffer-in-side-window
                               side-buf
                               '((side . left) (slot . 0)))))
                (select-window side-win)
                (zettel-workspace-fullscreen-and-focus)
                ;; The side window survives.
                (should (window-live-p side-win))
                ;; The originating main window survives — without the
                ;; side-window redirect it would be deleted because the
                ;; side window was `keep' and the predicate matches it.
                (should (window-live-p main-win))
                ;; The other main-area window is swept.
                (should-not (window-live-p extra-win)))))
        (setq zettel-workspace--window-fullscreen-config nil)
        (dolist (buf (list side-buf extra-buf main-buf))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

(ert-deftest zettel-workspace-test-panels-fullscreen-and-focus-from-side-window-routes-to-claude-branch ()
  "When a side window is selected but the main window contains an agent
panel buffer, the side-window redirect lands on the agent buffer and
the function takes the agent branch (focus input, no non-agent maximize)."
  (zettel-workspace-test--with-clean-state
    (let ((vterm-buf (get-buffer-create "*agent-frontend-fs-redir*"))
          (side-buf (get-buffer-create "*fs-redir-side*"))
          (zettel-workspace--window-fullscreen-config nil))
      (unwind-protect
          (progn
            (switch-to-buffer vterm-buf)
            (let* ((vterm-win (selected-window))
                   (side-win (display-buffer-in-side-window
                              side-buf
                              '((side . left) (slot . 0)))))
              (select-window side-win)
              (cl-letf (((symbol-function '+workspace-current-name)
                         (lambda () "test-ws")))
                (zettel-workspace-fullscreen-and-focus))
              ;; The redirect moved point onto the agent panel main window,
              ;; so the agent branch fired — the non-agent maximize branch
              ;; (which would save a window config) never ran.
              (should-not zettel-workspace--window-fullscreen-config)
              (should (window-live-p vterm-win))))
        (dolist (buf (list side-buf vterm-buf))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

;;;; ---- Tests: clear-main-area-for-panels (side-window preservation) ----

(ert-deftest zettel-workspace-test-panels-clear-main-area-preserves-side-windows ()
  "`--clear-main-area-for-panels' must NOT delete side windows.
Opening the agent routes through `--show-existing-panels' which clears
the main area; a side window must survive unconditionally, even when
its `no-delete-other-windows' parameter is absent (regression: opening
the agent used to destroy side windows)."
  (zettel-workspace-test--with-clean-state
    (let ((side-buf  (get-buffer-create "*clear-main-side*"))
          (work-buf  (get-buffer-create "*clear-main-work*"))
          (other-buf (get-buffer-create "*clear-main-other*")))
      (unwind-protect
          (progn
            (delete-other-windows)
            (set-window-buffer (selected-window) work-buf)
            (let ((other-win (split-window-right)))
              (set-window-buffer other-win other-buf))
            ;; The side window has NO `no-delete-other-windows' —
            ;; the side-window-aware sweep must still preserve it.
            (let ((side-win (display-buffer-in-side-window
                             side-buf '((side . left) (slot . 0)))))
              (select-window (get-buffer-window work-buf))
              (zettel-workspace--clear-main-area-for-panels)
              (should (window-live-p side-win))
              (should (get-buffer-window side-buf))
              ;; The "other" main-area window should have been deleted.
              (should-not (get-buffer-window other-buf))))
        (mapc (lambda (b) (when (buffer-live-p b) (kill-buffer b)))
              (list side-buf work-buf other-buf))))))

;;;; ---- Tests: stale-panel-windows ----

(ert-deftest zettel-workspace-test-panels-stale-panel-windows-returns-foreign-panels ()
  "stale-panel-windows returns windows showing panels from a different workspace."
  (zettel-workspace-test--with-clean-state
    (let ((foreign-buf (get-buffer-create "*agent-frontend-other-ws*")))
      (unwind-protect
          (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                    ((symbol-function 'window-list) (lambda (&rest _) (list (selected-window))))
                    ((symbol-function 'window-buffer) (lambda (_w) foreign-buf)))
            (let ((result (zettel-workspace--stale-panel-windows)))
              (should (= (length result) 1))
              (should (eq (car result) (selected-window)))))
        (kill-buffer foreign-buf)))))

(ert-deftest zettel-workspace-test-panels-stale-panel-windows-nil-for-own-panels ()
  "stale-panel-windows returns nil when panels belong to the current workspace."
  (zettel-workspace-test--with-clean-state
    (let ((own-buf (get-buffer-create "*agent-frontend-my-ws*")))
      (unwind-protect
          (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                    ((symbol-function 'window-list) (lambda (&rest _) (list (selected-window))))
                    ((symbol-function 'window-buffer) (lambda (_w) own-buf)))
            (should-not (zettel-workspace--stale-panel-windows)))
        (kill-buffer own-buf)))))

(ert-deftest zettel-workspace-test-panels-stale-panel-windows-nil-for-non-panel-buffers ()
  "stale-panel-windows returns nil when no agent panel buffers are visible."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
              ((symbol-function 'window-list) (lambda (&rest _) (list (selected-window))))
              ((symbol-function 'window-buffer) (lambda (_w) (get-buffer-create "*scratch*"))))
      (should-not (zettel-workspace--stale-panel-windows)))))

(ert-deftest zettel-workspace-test-panels-stale-panel-windows-nil-when-ws-nil ()
  "stale-panel-windows returns nil when current workspace is nil."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () nil)))
      (should-not (zettel-workspace--stale-panel-windows)))))

(ert-deftest zettel-workspace-test-panels-stale-panel-windows-includes-input-buffers ()
  "stale-panel-windows detects foreign input panel buffers too."
  (zettel-workspace-test--with-clean-state
    (let ((foreign-input (get-buffer-create "*agent-panel-input-other-ws*")))
      (unwind-protect
          (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                    ((symbol-function 'window-list) (lambda (&rest _) (list (selected-window))))
                    ((symbol-function 'window-buffer) (lambda (_w) foreign-input)))
            (should (= (length (zettel-workspace--stale-panel-windows)) 1)))
        (kill-buffer foreign-input)))))

;;;; ---- Tests: ensure-own-panels-on-persp-switch ----

(ert-deftest zettel-workspace-test-panels-ensure-own-closes-stale-windows ()
  "ensure-own-panels-on-persp-switch deletes a deletable stale panel window."
  (zettel-workspace-test--with-clean-state
    (let ((deleted nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                ((symbol-function 'zettel-workspace--stale-panel-windows)
                 (lambda () (list (selected-window))))
                ((symbol-function 'set-window-parameter) (lambda (_w _p _v) nil))
                ((symbol-function 'set-window-dedicated-p) (lambda (_w _v) nil))
                ;; Deletable window — safe-delete-window must call delete-window.
                ((symbol-function 'window-deletable-p) (lambda (_w) t))
                ((symbol-function 'delete-window)
                 (lambda (w) (push w deleted)))
                ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil)))
        (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
        (should (= (length deleted) 1))))))

(ert-deftest zettel-workspace-test-panels-ensure-own-neutralizes-sole-stale-window ()
  "ensure-own-panels-on-persp-switch swaps an undeletable sole stale window to
the fallback buffer instead of erroring, then still reclaims the frame."
  (zettel-workspace-test--with-clean-state
    (let ((deleted nil)
          (swapped nil)
          (reclaimed nil)
          (fallback (get-buffer-create "*agent-test-fallback*")))
      (unwind-protect
          (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                    ((symbol-function 'zettel-workspace--stale-panel-windows)
                     (lambda () (list (selected-window))))
                    ((symbol-function 'set-window-parameter) (lambda (_w _p _v) nil))
                    ((symbol-function 'set-window-dedicated-p) (lambda (_w _v) nil))
                    ;; Sole window — delete-window would signal; safe-delete must
                    ;; swap to fallback rather than delete.
                    ((symbol-function 'window-deletable-p) (lambda (_w) nil))
                    ((symbol-function 'doom-fallback-buffer) (lambda () fallback))
                    ((symbol-function 'delete-window)
                     (lambda (w) (push w deleted)))
                    ((symbol-function 'set-window-buffer)
                     (lambda (_w b) (push b swapped)))
                    ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                    ((symbol-function 'zettel-workspace--reclaim-frame-fullscreen)
                     (lambda (_ws) (setq reclaimed t))))
            (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
            ;; The sole window is neutralized to fallback, not deleted ...
            (should-not deleted)
            (should (equal swapped (list fallback)))
            ;; ... and the handler still reaches the reclaim step (the
            ;; regression guard: a sole-window delete error must not abort it).
            (should reclaimed))
        (kill-buffer fallback)))))

(ert-deftest zettel-workspace-test-panels-ensure-own-restores-when-panels-were-visible ()
  "ensure-own-panels-on-persp-switch re-shows panels when :panels-were-visible
is set, dispatching through WS's own frontend (the webview + input layout)."
  (zettel-workspace-test--with-clean-state
    (let ((shown-ws nil))
      (zettel-workspace--ws-put "my-ws" :panels-were-visible t)
      (let ((frontend-buf (get-buffer-create "*agent-frontend-my-ws*"))
            (input-buf (get-buffer-create "*agent-panel-input-my-ws*")))
        (unwind-protect
            (progn
              (zettel-workspace--ws-put "my-ws" :frontend-buffer frontend-buf)
              (zettel-workspace--ws-put "my-ws" :input-buffer input-buf)
              (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                        ((symbol-function 'zettel-workspace--stale-panel-windows) (lambda () nil))
                        ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                        ((symbol-function 'zettel-workspace--frontend-dispatch-show)
                         (lambda (ws) (setq shown-ws ws))))
                (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
                (should (equal shown-ws "my-ws"))))
          (kill-buffer frontend-buf)
          (kill-buffer input-buf))))))

(ert-deftest zettel-workspace-test-panels-ensure-own-records-restore-decision-re-show ()
  "The panel-restore decision is recorded at INFO: decision=re-show
reason=default-open-now-missing."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((infos nil)
          (frontend-buf (get-buffer-create "*agent-frontend-my-ws*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "my-ws" :frontend-buffer frontend-buf)
            (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                      ((symbol-function 'zettel-workspace--stale-panel-windows) (lambda () nil))
                      ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                      ((symbol-function 'zettel-workspace--frontend-dispatch-show) #'ignore)
                      ((symbol-function 'zettel-workspace--emit-info)
                       (zettel-workspace-test--record-into infos)))
              ;; Act
              (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
              ;; Assert
              (should (member "elisp.panels.restore-decision: ws=my-ws decision=re-show reason=default-open-now-missing" infos))))
        (kill-buffer frontend-buf)))))

(defmacro zettel-workspace-test-panels--with-no-live-view (hidden &rest body)
  "Run BODY on a no-live-view restore of \"my-ws\", HIDDEN by the bar or not.
`mounted' collects the workspaces the restore mounts an awaited view for,
and `infos' every INFO line.  \"my-ws\" is registered, so it is a live
workspace rather than a persp placeholder."
  (declare (indent 1))
  `(zettel-workspace-test--with-clean-state
     (zettel-workspace--ws-put "my-ws" :project-dir "/tmp/test-panels-my-ws/")
     (let ((mounted nil) (infos nil))
       (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                 ((symbol-function 'zettel-workspace--stale-panel-windows) (lambda () nil))
                 ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                 ((symbol-function 'zettel-workspace--frontend-dispatch-show) #'ignore)
                 ((symbol-function 'zettel-workspace-open-tabs-backlogged-p) (lambda (_ws) ,hidden))
                 ((symbol-function 'zettel-workspace--panels-mount-awaited-view)
                  (lambda (ws) (push ws mounted)))
                 ((symbol-function 'zettel-workspace--emit-info)
                  (zettel-workspace-test--record-into infos)))
         ,@body))))

(ert-deftest zettel-workspace-test-panels-a-switch-to-a-withheld-workspace-mounts-its-page ()
  "A hidden or collapsed workspace the user switched to has its page made.
2026-10-22: a switch to `definitions', alone in a collapsed repository
section, landed on a perspective with no page, and nothing made one."
  (zettel-workspace-test-panels--with-no-live-view t
    ;; Act
    (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
    ;; Assert
    (should (equal mounted '("my-ws")))))

(ert-deftest zettel-workspace-test-panels-a-switch-to-a-withheld-workspace-records-the-mount ()
  "The mount a withheld workspace's switch makes is recorded at INFO."
  (zettel-workspace-test-panels--with-no-live-view t
    ;; Act
    (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
    ;; Assert
    (should (member "elisp.panels.mount-on-switch ws=my-ws withheld=t" infos))))

(ert-deftest zettel-workspace-test-panels-a-switch-to-a-drawn-workspace-with-no-page-mounts-its-page ()
  "A drawn workspace the user switched to with no view has it made by the switch.
AMENDED (owner ruling, 2026-10-24): the panels are open by the time the user
switches to a workspace, so a missing view is the switch\='s to make now,
never left for the staggered pre-creation pass to make later."
  (zettel-workspace-test-panels--with-no-live-view nil
    ;; Act
    (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
    ;; Assert
    (should (equal mounted '("my-ws")))))

(ert-deftest zettel-workspace-test-panels-a-switch-to-a-drawn-workspace-with-no-page-records-the-mount ()
  "The mount a drawn workspace's switch makes is recorded at INFO, not withheld."
  (zettel-workspace-test-panels--with-no-live-view nil
    ;; Act
    (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
    ;; Assert
    (should (member "elisp.panels.mount-on-switch ws=my-ws withheld=nil" infos))))

(ert-deftest zettel-workspace-test-panels-ensure-own-records-restore-decision-already-visible ()
  "The panel-restore decision is recorded at INFO: decision=no-show
reason=already-visible."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((infos nil)
          (frontend-buf (get-buffer-create "*agent-frontend-my-ws*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "my-ws" :frontend-buffer frontend-buf)
            (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                      ((symbol-function 'zettel-workspace--stale-panel-windows) (lambda () nil))
                      ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () t))
                      ((symbol-function 'zettel-workspace--frontend-dispatch-show) #'ignore)
                      ((symbol-function 'zettel-workspace--emit-info)
                       (zettel-workspace-test--record-into infos)))
              ;; Act
              (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
              ;; Assert
              (should (member "elisp.panels.restore-decision: ws=my-ws decision=no-show reason=already-visible" infos))))
        (kill-buffer frontend-buf)))))

(ert-deftest zettel-workspace-test-panels-ensure-own-records-restore-decision-closed-by-user ()
  "The panel-restore decision is recorded at INFO: decision=no-show
reason=closed-by-user."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((infos nil)
          (frontend-buf (get-buffer-create "*agent-frontend-my-ws*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "my-ws" :frontend-buffer frontend-buf)
            (zettel-workspace--ws-put "my-ws" :panels-closed-by-user t)
            (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                      ((symbol-function 'zettel-workspace--stale-panel-windows) (lambda () nil))
                      ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                      ((symbol-function 'zettel-workspace--frontend-dispatch-show) #'ignore)
                      ((symbol-function 'zettel-workspace--emit-info)
                       (zettel-workspace-test--record-into infos)))
              ;; Act
              (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
              ;; Assert
              (should (member "elisp.panels.restore-decision: ws=my-ws decision=no-show reason=closed-by-user" infos))))
        (kill-buffer frontend-buf)))))

(ert-deftest zettel-workspace-test-panels-ensure-own-records-restore-decision-no-live-view ()
  "The panel-restore decision is recorded at INFO: decision=no-show
reason=no-live-view."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((infos nil)
          (frontend-buf (get-buffer-create "*agent-frontend-my-ws*")))
      (unwind-protect
          (progn
            nil
            (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                      ((symbol-function 'zettel-workspace--stale-panel-windows) (lambda () nil))
                      ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                      ((symbol-function 'zettel-workspace--frontend-dispatch-show) #'ignore)
                      ((symbol-function 'zettel-workspace--emit-info)
                       (zettel-workspace-test--record-into infos)))
              ;; Act
              (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
              ;; Assert
              (should (member "elisp.panels.restore-decision: ws=my-ws decision=no-show reason=no-live-view" infos))))
        (kill-buffer frontend-buf)))))

(ert-deftest zettel-workspace-test-panels-ensure-own-noop-when-panels-already-visible ()
  "ensure-own-panels-on-persp-switch does not re-show if panels are already
visible."
  (zettel-workspace-test--with-clean-state
    (let ((shown-ws nil))
      (zettel-workspace--ws-put "my-ws" :panels-were-visible t)
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                ((symbol-function 'zettel-workspace--stale-panel-windows) (lambda () nil))
                ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () t))
                ((symbol-function 'zettel-workspace--frontend-dispatch-show)
                 (lambda (ws) (setq shown-ws ws))))
        (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
        (should-not shown-ws)))))

(ert-deftest zettel-workspace-test-panels-ensure-own-noop-when-no-stale-no-flag ()
  "ensure-own-panels-on-persp-switch is a no-op with no stale panels and no flag."
  (zettel-workspace-test--with-clean-state
    (let ((shown-ws nil)
          (delete-called nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                ((symbol-function 'zettel-workspace--stale-panel-windows) (lambda () nil))
                ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--frontend-dispatch-show)
                 (lambda (ws) (setq shown-ws ws)))
                ((symbol-function 'delete-window)
                 (lambda (_w) (setq delete-called t))))
        (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
        (should-not shown-ws)
        (should-not delete-called)))))

(ert-deftest zettel-workspace-test-panels-ensure-own-skips-restore-when-buffers-dead ()
  "ensure-own-panels-on-persp-switch does not re-show if panel buffers are dead."
  (zettel-workspace-test--with-clean-state
    (let ((shown-ws nil))
      (zettel-workspace--ws-put "my-ws" :panels-were-visible t)
      ;; Buffers are nil (dead) — should not try to show.
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                ((symbol-function 'zettel-workspace--stale-panel-windows) (lambda () nil))
                ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--frontend-dispatch-show)
                 (lambda (ws) (setq shown-ws ws))))
        (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
        (should-not shown-ws)))))

(ert-deftest zettel-workspace-test-panels-ensure-own-restores-when-input-dead ()
  "ensure-own-panels-on-persp-switch re-shows when the view buffer is
live even though the input buffer is dead — the mount recreates the
input buffer (`zettel-workspace--ensure-input-buffer'), so only view
liveness gates the restore."
  (zettel-workspace-test--with-clean-state
    (let ((shown-ws nil))
      (zettel-workspace--ws-put "my-ws" :panels-were-visible t)
      (let ((frontend-buf (get-buffer-create "*agent-frontend-my-ws*"))
            (input-buf (get-buffer-create "*agent-panel-input-my-ws*")))
        (unwind-protect
            (progn
              (zettel-workspace--ws-put "my-ws" :frontend-buffer frontend-buf)
              (zettel-workspace--ws-put "my-ws" :input-buffer input-buf)
              (kill-buffer input-buf)
              (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                        ((symbol-function 'zettel-workspace--stale-panel-windows) (lambda () nil))
                        ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                        ((symbol-function 'zettel-workspace--frontend-dispatch-show)
                         (lambda (ws) (setq shown-ws ws))))
                (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
                (should (equal shown-ws "my-ws"))))
          (kill-buffer frontend-buf)
          (when (buffer-live-p input-buf) (kill-buffer input-buf)))))))

;;;; ---- Tests: stale-window-buffers ----

(ert-deftest zettel-workspace-test-panels-stale-window-buffers-unique-live ()
  "stale-window-buffers returns each live window's buffer once."
  (zettel-workspace-test--with-clean-state
    (let ((buf (get-buffer-create "*agent-panel-other-ws*")))
      (unwind-protect
          (cl-letf (((symbol-function 'window-live-p) (lambda (_w) t))
                    ((symbol-function 'window-buffer) (lambda (_w) buf)))
            (should (equal (zettel-workspace--stale-window-buffers '(w1 w2))
                           (list buf))))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-panels-stale-window-buffers-drops-dead ()
  "stale-window-buffers drops dead windows."
  (zettel-workspace-test--with-clean-state
    (let ((buf (get-buffer-create "*agent-panel-other-ws*")))
      (unwind-protect
          (cl-letf (((symbol-function 'window-live-p) (lambda (w) (eq w 'live)))
                    ((symbol-function 'window-buffer) (lambda (_w) buf)))
            (should (equal (zettel-workspace--stale-window-buffers '(live dead))
                           (list buf))))
        (kill-buffer buf)))))

;;;; ---- Tests: detach-foreign-panel-buffers ----

(ert-deftest zettel-workspace-test-panels-detach-foreign-removes-each ()
  "detach-foreign-panel-buffers removes each live buffer from the persp."
  (zettel-workspace-test--with-clean-state
    (let ((buf (get-buffer-create "*agent-panel-other-ws*"))
          (removed nil))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--ws-remove-buffer)
                     (lambda (b) (push b removed))))
            (zettel-workspace--detach-foreign-panel-buffers "my-ws" (list buf))
            (should (equal removed (list buf))))
        (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-panels-detach-foreign-skips-dead ()
  "detach-foreign-panel-buffers does not remove a dead buffer."
  (zettel-workspace-test--with-clean-state
    (let ((dead (get-buffer-create "*agent-panel-dead-ws*"))
          (removed nil))
      (kill-buffer dead)
      (cl-letf (((symbol-function 'zettel-workspace--ws-remove-buffer)
                 (lambda (b) (push b removed))))
        (zettel-workspace--detach-foreign-panel-buffers "my-ws" (list dead))
        (should-not removed)))))

;;;; ---- Tests: safe-delete-window ----

(ert-deftest zettel-workspace-test-panels-safe-delete-window-deletes-deletable ()
  "safe-delete-window calls delete-window for a deletable ordinary window."
  (zettel-workspace-test--with-clean-state
    (let ((deleted nil)
          (swapped nil))
      (cl-letf (((symbol-function 'window-live-p) (lambda (_w) t))
                ((symbol-function 'window-minibuffer-p) (lambda (_w) nil))
                ((symbol-function 'zettel-workspace-window--unharden) #'ignore)
                ((symbol-function 'window-deletable-p) (lambda (_w) t))
                ((symbol-function 'window-buffer) (lambda (_w) nil))
                ((symbol-function 'delete-window) (lambda (w) (push w deleted)))
                ((symbol-function 'set-window-buffer) (lambda (_w b) (push b swapped))))
        (zettel-workspace--safe-delete-window 'win)
        (should (equal deleted (list 'win)))
        (should-not swapped)))))

(ert-deftest zettel-workspace-test-panels-safe-delete-window-swaps-sole-to-fallback ()
  "safe-delete-window swaps an undeletable sole window to the fallback buffer."
  (zettel-workspace-test--with-clean-state
    (let ((deleted nil)
          (swapped nil)
          (fallback (get-buffer-create "*agent-test-fallback*")))
      (unwind-protect
          (cl-letf (((symbol-function 'window-live-p) (lambda (_w) t))
                    ((symbol-function 'window-minibuffer-p) (lambda (_w) nil))
                    ((symbol-function 'zettel-workspace-window--unharden) #'ignore)
                    ((symbol-function 'window-deletable-p) (lambda (_w) nil))
                    ((symbol-function 'window-buffer) (lambda (_w) nil))
                    ((symbol-function 'doom-fallback-buffer) (lambda () fallback))
                    ((symbol-function 'delete-window) (lambda (w) (push w deleted)))
                    ((symbol-function 'set-window-buffer) (lambda (_w b) (push b swapped))))
            (zettel-workspace--safe-delete-window 'win)
            (should-not deleted)
            (should (equal swapped (list fallback))))
        (kill-buffer fallback)))))

(ert-deftest zettel-workspace-test-panels-safe-delete-window-honors-explicit-fallback ()
  "safe-delete-window swaps to the explicitly passed FALLBACK over the default."
  (zettel-workspace-test--with-clean-state
    (let ((swapped nil)
          (explicit (get-buffer-create "*agent-test-explicit*"))
          (default (get-buffer-create "*agent-test-default*")))
      (unwind-protect
          (cl-letf (((symbol-function 'window-live-p) (lambda (_w) t))
                    ((symbol-function 'window-minibuffer-p) (lambda (_w) nil))
                    ((symbol-function 'zettel-workspace-window--unharden) #'ignore)
                    ((symbol-function 'window-deletable-p) (lambda (_w) nil))
                    ((symbol-function 'window-buffer) (lambda (_w) nil))
                    ((symbol-function 'doom-fallback-buffer) (lambda () default))
                    ((symbol-function 'set-window-buffer) (lambda (_w b) (push b swapped))))
            (zettel-workspace--safe-delete-window 'win explicit)
            (should (equal swapped (list explicit))))
        (kill-buffer explicit)
        (kill-buffer default)))))

(ert-deftest zettel-workspace-test-panels-safe-delete-window-errors-without-fallback ()
  "safe-delete-window signals when a window is undeletable and no fallback exists."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'window-live-p) (lambda (_w) t))
              ((symbol-function 'zettel-workspace-window--unharden) #'ignore)
              ((symbol-function 'window-deletable-p) (lambda (_w) nil))
              ((symbol-function 'window-buffer) (lambda (_w) nil))
              ;; No fallback buffer available — must fail loudly, not no-op.
              ((symbol-function 'doom-fallback-buffer) (lambda () nil))
              ((symbol-function 'set-window-buffer) (lambda (_w _b) nil)))
      (should-error (zettel-workspace--safe-delete-window 'win)))))

(ert-deftest zettel-workspace-test-panels-safe-delete-window-noop-dead-window ()
  "safe-delete-window is a no-op on a dead window."
  (zettel-workspace-test--with-clean-state
    (let ((touched nil))
      (cl-letf (((symbol-function 'window-live-p) (lambda (_w) nil))
                ((symbol-function 'set-window-dedicated-p)
                 (lambda (_w _v) (setq touched t)))
                ((symbol-function 'delete-window) (lambda (_w) (setq touched t)))
                ((symbol-function 'set-window-buffer) (lambda (_w _b) (setq touched t))))
        (zettel-workspace--safe-delete-window 'dead)
        (should-not touched)))))

;;;; ---- Tests: reclaim-frame-fullscreen ----

(ert-deftest zettel-workspace-test-panels-reclaim-fullscreen-noop-no-buffers ()
  "reclaim-frame-fullscreen is a no-op when ws has no live panel buffers."
  (zettel-workspace-test--with-clean-state
    (let ((shown nil))
      (cl-letf (((symbol-function 'zettel-workspace--frontend-dispatch-show)
                 (lambda (_ws) (setq shown t))))
        (zettel-workspace--reclaim-frame-fullscreen "my-ws")
        (should-not shown)))))

(ert-deftest zettel-workspace-test-panels-reclaim-fullscreen-gui-shows-webview ()
  "reclaim-frame-fullscreen reclaims a gui workspace through its frontend
when the webview buffer is live."
  (zettel-workspace-test--with-clean-state
    (let ((dispatched nil)
          (webview (get-buffer-create "*agent-frontend-my-ws*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "my-ws" :frontend 'gui)
            (zettel-workspace--ws-put "my-ws" :frontend-buffer webview)
            (cl-letf (((symbol-function 'zettel-workspace--frontend-dispatch-show)
                       (lambda (ws) (setq dispatched ws))))
              (zettel-workspace--reclaim-frame-fullscreen "my-ws")
              (should (equal dispatched "my-ws"))))
        (kill-buffer webview)))))

(ert-deftest zettel-workspace-test-panels-reclaim-fullscreen-gui-dead-webview-skips ()
  "reclaim-frame-fullscreen skips a gui workspace whose webview is dead.
No view exists to reclaim the frame with, so the layout is left as-is
rather than booting a session as a side effect."
  (zettel-workspace-test--with-clean-state
    (let ((dispatched nil))
      (zettel-workspace--ws-put "my-ws" :frontend 'gui)
      (cl-letf (((symbol-function 'zettel-workspace--frontend-dispatch-show)
                 (lambda (_ws) (setq dispatched t))))
        (zettel-workspace--reclaim-frame-fullscreen "my-ws")
        (should-not dispatched)))))

;;;; ---- Tests: ensure-own reclaim/detach on foreign panels ----

(ert-deftest zettel-workspace-test-panels-ensure-own-detaches-foreign-buffers ()
  "ensure-own-panels-on-persp-switch detaches foreign panel buffers when stale
present."
  (zettel-workspace-test--with-clean-state
    (let ((detached nil)
          (foreign (get-buffer-create "*agent-panel-other-ws*")))
      (unwind-protect
          (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                    ((symbol-function 'zettel-workspace--stale-panel-windows)
                     (lambda () (list (selected-window))))
                    ((symbol-function 'zettel-workspace--stale-window-buffers)
                     (lambda (_w) (list foreign)))
                    ((symbol-function 'set-window-dedicated-p) (lambda (_w _v) nil))
                    ((symbol-function 'delete-window) (lambda (_w) nil))
                    ((symbol-function 'zettel-workspace--detach-foreign-panel-buffers)
                     (lambda (_ws bufs) (setq detached bufs)))
                    ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                    ((symbol-function 'zettel-workspace--reclaim-frame-fullscreen) #'ignore))
            (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
            (should (equal detached (list foreign))))
        (kill-buffer foreign)))))

(ert-deftest zettel-workspace-test-panels-ensure-own-reclaims-fullscreen-when-stale ()
  "ensure-own-panels-on-persp-switch reclaims the frame in fullscreen when stale
present."
  (zettel-workspace-test--with-clean-state
    (let ((reclaimed nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                ((symbol-function 'zettel-workspace--stale-panel-windows)
                 (lambda () (list (selected-window))))
                ((symbol-function 'zettel-workspace--stale-window-buffers) (lambda (_w) nil))
                ((symbol-function 'set-window-dedicated-p) (lambda (_w _v) nil))
                ((symbol-function 'delete-window) (lambda (_w) nil))
                ((symbol-function 'zettel-workspace--detach-foreign-panel-buffers) #'ignore)
                ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--reclaim-frame-fullscreen)
                 (lambda (ws) (setq reclaimed ws))))
        (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
        (should (equal reclaimed "my-ws"))))))

(ert-deftest zettel-workspace-test-panels-ensure-own-no-reclaim-when-no-stale ()
  "ensure-own-panels-on-persp-switch does not reclaim or detach when no stale
panels are present."
  (zettel-workspace-test--with-clean-state
    (let ((reclaimed nil)
          (detached nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                ((symbol-function 'zettel-workspace--stale-panel-windows) (lambda () nil))
                ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--detach-foreign-panel-buffers)
                 (lambda (_ws _bufs) (setq detached t)))
                ((symbol-function 'zettel-workspace--reclaim-frame-fullscreen)
                 (lambda (_ws) (setq reclaimed t))))
        (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
        (should-not reclaimed)
        (should-not detached)))))

;;;; ---- Tests: before-persp-deactivate records panels-were-visible ----

(ert-deftest zettel-workspace-test-panels-before-persp-deactivate-records-visible ()
  "before-persp-deactivate saves :panels-were-visible t when panels are visible."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
              ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () t))
              ((symbol-function 'zettel-workspace--redirect-from-agent-before-save) #'ignore))
      (zettel-workspace--before-persp-deactivate)
      (should (eq (zettel-workspace--ws-get "ws1" :panels-were-visible) t)))))

(ert-deftest zettel-workspace-test-panels-before-persp-deactivate-records-hidden ()
  "before-persp-deactivate saves :panels-were-visible nil when panels are hidden."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
              ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
              ((symbol-function 'zettel-workspace--redirect-from-agent-before-save) #'ignore))
      (zettel-workspace--before-persp-deactivate)
      (should-not (zettel-workspace--ws-get "ws1" :panels-were-visible)))))

(ert-deftest zettel-workspace-test-panels-before-persp-deactivate-binds-central-scope-without-workspace ()
  "A workspace-free perspective callback gives nested records central scope."
  (zettel-workspace-test--with-clean-state
    ;; Arrange.
    (let ((captured 'unset))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () nil))
                ((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil))
                ((symbol-function 'zettel-workspace--with-log-context)
                 (lambda (workspace _request-id function)
                   (setq captured workspace)
                   (funcall function)))
                ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--redirect-from-agent-before-save) #'ignore))
        ;; Act.
        (zettel-workspace--before-persp-deactivate))
      ;; Assert.
      (should (eq captured zettel-workspace--global-log-scope)))))

;;;; ---- Tests: the webview's window survives persp-mode's restore ----

(defmacro zettel-workspace-test-panels--with-panel-frame (bindings &rest body)
  "Run BODY on a fresh panel layout, restoring the frame afterwards.
BINDINGS names (VIEW-WIN INPUT-WIN VIEW-BUF INPUT-BUF): the frame is the
webview window above the composer, as
`zettel-workspace--frontend-display-webview'
lays it out, the composer selected, and VIEW-BUF in
`zettel-workspace-frontend-webview-mode'."
  (declare (indent 1))
  (let ((view-win (nth 0 bindings)) (input-win (nth 1 bindings))
        (view-buf (nth 2 bindings)) (input-buf (nth 3 bindings)))
    `(let ((wconf (current-window-configuration))
           (,view-buf (generate-new-buffer "*agent-frontend-keep-a*"))
           (,input-buf (generate-new-buffer "*agent-panel-input-keep-a*")))
       (unwind-protect
           (progn
             (with-current-buffer ,view-buf
               (setq-local zettel-workspace-frontend-webview-mode t))
             (delete-other-windows)
             (let* ((,view-win (selected-window))
                    (,input-win (split-window ,view-win nil 'below)))
               (set-window-buffer ,view-win ,view-buf)
               (set-window-buffer ,input-win ,input-buf)
               (select-window ,input-win)
               ,@body))
         (set-window-configuration wconf)
         (kill-buffer ,view-buf)
         (kill-buffer ,input-buf)))))

(defun zettel-workspace-test-panels--persp-restore (state)
  "Restore STATE the way `persp-restore-window-conf' does, collapse first.
The two steps of persp-mode's standard restore: `persp-delete-other-windows'
keeps the selected window, then `window-state-put' fills the frame root."
  (let ((ignore-window-parameters t))
    (delete-other-windows (selected-window)))
  (window-state-put state (frame-root-window) t))

(ert-deftest zettel-workspace-test-panels-keep-webview-window-selects-it-over-the-composer ()
  "Before the collapse, the webview's window is selected over the composer."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-panels--with-panel-frame (view-win _input-win _view-buf _input-buf)
      ;; Act.
      (zettel-workspace--keep-webview-window-through-restore)
      ;; Assert.
      (should (eq (selected-window) view-win)))))

(ert-deftest zettel-workspace-test-panels-keep-webview-window-without-a-webview-changes-nothing ()
  "A frame showing no webview keeps its selection."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-panels--with-panel-frame (_view-win input-win view-buf _input-buf)
      ;; Arrange.
      (with-current-buffer view-buf
        (setq-local zettel-workspace-frontend-webview-mode nil))
      ;; Act.
      (zettel-workspace--keep-webview-window-through-restore)
      ;; Assert.
      (should (eq (selected-window) input-win)))))

(ert-deftest zettel-workspace-test-panels-keep-webview-window-ignores-a-side-window ()
  "A webview shown only in a side window is not what the collapse keeps."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-panels--with-panel-frame (view-win input-win _view-buf _input-buf)
      (unwind-protect
          (progn
            ;; Arrange.
            (set-window-parameter view-win 'window-side 'top)
            ;; Act.
            (zettel-workspace--keep-webview-window-through-restore)
            ;; Assert.
            (should (eq (selected-window) input-win)))
        (set-window-parameter view-win 'window-side nil)))))

(ert-deftest zettel-workspace-test-panels-switch-puts-the-next-webview-in-the-same-window ()
  "A switch between panel layouts shows the next webview in the SAME window.
The invariant that keeps an xwidget's view alive across switches: the
window object that showed workspace A's webview shows workspace B's after
persp-mode's restore, so B's page is re-shown rather than re-attached."
  (zettel-workspace-test--with-clean-state
    (let ((b-view (generate-new-buffer "*agent-frontend-keep-b*"))
          (b-input (generate-new-buffer "*agent-panel-input-keep-b*")))
      (unwind-protect
          (zettel-workspace-test-panels--with-panel-frame (view-win _input-win view-buf input-buf)
            ;; Arrange: B's saved configuration is the same panel layout.
            (set-window-buffer view-win b-view)
            (set-window-buffer (next-window view-win) b-input)
            (let ((b-state (window-state-get (frame-root-window) t)))
              (set-window-buffer view-win view-buf)
              (set-window-buffer (next-window view-win) input-buf)
              ;; Act.
              (zettel-workspace--keep-webview-window-through-restore)
              (zettel-workspace-test-panels--persp-restore b-state)
              ;; Assert.
              (should (eq (get-buffer-window b-view) view-win))))
        (kill-buffer b-view)
        (kill-buffer b-input)))))

(ert-deftest zettel-workspace-test-panels-switch-to-a-gated-workspace-keeps-the-webview-window ()
  "A switch to a workspace whose gate hides its composer keeps the window too.
A standing gate leaves the webview alone on the frame, so the restored
configuration is a single window, which the kept window becomes."
  (zettel-workspace-test--with-clean-state
    (let ((b-view (generate-new-buffer "*agent-frontend-keep-b*")))
      (unwind-protect
          (zettel-workspace-test-panels--with-panel-frame (view-win input-win view-buf _input-buf)
            ;; Arrange: B's saved configuration is its webview alone.
            (let ((b-state (save-window-excursion
                             (delete-window input-win)
                             (set-window-buffer view-win b-view)
                             (window-state-get (frame-root-window) t))))
              (set-window-buffer view-win view-buf)
              ;; Act.
              (zettel-workspace--keep-webview-window-through-restore)
              (zettel-workspace-test-panels--persp-restore b-state)
              ;; Assert.
              (should (eq (get-buffer-window b-view) view-win))))
        (kill-buffer b-view)))))

(ert-deftest zettel-workspace-test-panels-switch-from-the-composer-moves-the-webview ()
  "Without the hook, the restore puts the next webview in the composer's window.
Pins the mechanism the hook exists for: persp-mode keeps the SELECTED
window, so a switch made from the composer gave every webview a window
that had never shown it."
  (zettel-workspace-test--with-clean-state
    (let ((b-view (generate-new-buffer "*agent-frontend-keep-b*"))
          (b-input (generate-new-buffer "*agent-panel-input-keep-b*")))
      (unwind-protect
          (zettel-workspace-test-panels--with-panel-frame (view-win input-win view-buf input-buf)
            ;; Arrange.
            (set-window-buffer view-win b-view)
            (set-window-buffer input-win b-input)
            (let ((b-state (window-state-get (frame-root-window) t)))
              (set-window-buffer view-win view-buf)
              (set-window-buffer input-win input-buf)
              ;; Act.
              (zettel-workspace-test-panels--persp-restore b-state)
              ;; Assert.
              (should (eq (get-buffer-window b-view) input-win))))
        (kill-buffer b-view)
        (kill-buffer b-input)))))

;;;; ---- Tests: one departing-frame snapshot per switch ----

(ert-deftest zettel-workspace-test-panels-before-persp-deactivate-takes-no-snapshot ()
  "The deactivate hook leaves the frame snapshot to persp-mode alone."
  (zettel-workspace-test--with-clean-state
    ;; Arrange.
    (let ((snapshots 0))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
                ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--redirect-from-agent-before-save) #'ignore)
                ((symbol-function 'persp-frame-save-state)
                 (lambda (&rest _) (setq snapshots (1+ snapshots)))))
        ;; Act.
        (zettel-workspace--before-persp-deactivate))
      ;; Assert.
      (should (= snapshots 0)))))

(ert-deftest zettel-workspace-test-panels-switch-snapshots-departing-frame-once ()
  "A switch snapshots the departing frame exactly once.
Drives persp-mode's frame deactivation protocol (`persp--deactivate'):
the before-deactivate hooks, this module's included, then persp-mode's
own `persp-frame-save-state'."
  (zettel-workspace-test--with-clean-state
    ;; Arrange.
    (let ((snapshots 0)
          (persp-before-deactivate-functions
           (list #'zettel-workspace--before-persp-deactivate)))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
                ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--redirect-from-agent-before-save) #'ignore)
                ((symbol-function 'persp-frame-save-state)
                 (lambda (&rest _) (setq snapshots (1+ snapshots)))))
        ;; Act.
        (run-hook-with-args 'persp-before-deactivate-functions 'frame)
        (persp-frame-save-state (selected-frame) nil))
      ;; Assert.
      (should (= snapshots 1)))))

(ert-deftest zettel-workspace-test-panels-before-persp-deactivate-redirects-before-the-snapshot ()
  "The redirect lands before persp-mode snapshots the frame.
The snapshot follows the hooks, so the redirect is what it records."
  (zettel-workspace-test--with-clean-state
    ;; Arrange.
    (let ((order nil)
          (persp-before-deactivate-functions
           (list #'zettel-workspace--before-persp-deactivate)))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
                ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--redirect-from-agent-before-save)
                 (lambda () (push :redirect order)))
                ((symbol-function 'persp-frame-save-state)
                 (lambda (&rest _) (push :snapshot order))))
        ;; Act.
        (run-hook-with-args 'persp-before-deactivate-functions 'frame)
        (persp-frame-save-state (selected-frame) nil))
      ;; Assert.
      (should (equal (nreverse order) '(:redirect :snapshot))))))

;;;; ---- Tests: before-persp-deactivate log routing ----

(ert-deftest zettel-workspace-test-panels-before-persp-deactivate-placeholder-logs-globally ()
  "Deactivating a persp PLACEHOLDER logs against the global sink.
The hook fires for persp-mode's own perspectives too (`persp-nil-name'
\"none\", Doom's initial \"main\").  Those are not Zettel workspaces and
own no durable sink, so the record is global by design."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((logged 'no-record))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "none"))
                ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--redirect-from-agent-before-save) #'ignore)
                ((symbol-function 'zettel-workspace--emit-log)
                 (lambda (ws &rest _)
                   (when (eq logged 'no-record) (setq logged ws)))))
        ;; Act
        (zettel-workspace--before-persp-deactivate))
      ;; Assert
      (should (null logged)))))

(ert-deftest zettel-workspace-test-panels-before-persp-deactivate-routable-ws-keeps-attribution ()
  "A REAL workspace's deactivation record still routes to that workspace.
Screening the log name must not demote records that legitimately own a sink."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((project (make-temp-file "zettel-workspace-deactivate-route-" t))
          (logged 'no-record))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws1" :project-dir project)
            (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
                      ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                      ((symbol-function 'zettel-workspace--redirect-from-agent-before-save) #'ignore)
                      ((symbol-function 'zettel-workspace--emit-log)
                       (lambda (ws &rest _)
                         (when (eq logged 'no-record) (setq logged ws)))))
              ;; Act
              (zettel-workspace--before-persp-deactivate)))
        (delete-directory project t))
      ;; Assert
      (should (equal logged "ws1")))))

;;;; ---- Tests: on-workspace-switch log routing ----

(ert-deftest zettel-workspace-test-panels-on-workspace-switch-placeholder-logs-globally ()
  "Activating a persp PLACEHOLDER emits no workspace-attributed record.
`--after-persp-activated' hands this path whatever perspective persp-mode
activated, including its own \"none\" and Doom's initial \"main\".  Neither
owns a `:project-dir', so a record attributed to one is unroutable and
`--note-unroutable-log-workspace' warned about it once per boot."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((unroutable nil))
      (cl-letf* ((collect (lambda (ws &rest _)
                            (unless (or (null ws)
                                        (eq ws zettel-workspace--global-log-scope)
                                        (zettel-workspace--central-log-scope-reason ws)
                                        (zettel-workspace--context-log-scope-reason ws)
                                        (zettel-workspace--ws-log-routable-p ws))
                              (push ws unroutable))))
                 ((symbol-function '+workspace-current-name) (lambda () "main"))
                 ((symbol-function 'zettel-workspace--force-tab-bar-redraw) #'ignore)
                 ((symbol-function 'zettel-workspace--emit-log) collect)
                 ((symbol-function 'zettel-workspace--emit-log-verbose) collect)
                 ((symbol-function 'zettel-workspace--emit-info) collect)
                 ((symbol-function 'zettel-workspace--emit-warn) collect))
        ;; Act
        (zettel-workspace--on-workspace-switch "main"))
      ;; Assert
      (should-not unroutable))))

(ert-deftest zettel-workspace-test-panels-on-workspace-switch-placeholder-binds-central-scope ()
  "A pseudo-perspective switch gives every nested record a central scope."
  (zettel-workspace-test--with-clean-state
    ;; Arrange.
    (let ((captured 'unset))
      (cl-letf (((symbol-function 'zettel-workspace--with-log-context)
                 (lambda (workspace _request-id function)
                   (setq captured workspace)
                   (funcall function)))
                ((symbol-function 'zettel-workspace--force-tab-bar-redraw) #'ignore))
        ;; Act.
        (zettel-workspace--on-workspace-switch "main"))
      ;; Assert.
      (should (eq captured zettel-workspace--global-log-scope)))))

(ert-deftest zettel-workspace-test-panels-on-workspace-switch-routable-ws-keeps-attribution ()
  "Activating a REAL workspace still attributes its records to that workspace.
Screening the log name must not demote records that legitimately own a sink."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((project (make-temp-file "zettel-workspace-switch-route-" t))
          (logged 'no-record))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "ws1" :project-dir project)
            (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws1"))
                      ((symbol-function 'zettel-workspace--force-tab-bar-redraw) #'ignore)
                      ((symbol-function 'zettel-workspace--emit-log)
                       (lambda (ws &rest _)
                         (when (eq logged 'no-record) (setq logged ws)))))
              ;; Act
              (zettel-workspace--on-workspace-switch "ws1")))
        (delete-directory project t))
      ;; Assert
      (should (equal logged "ws1")))))

;;; test-panels.el ends here

;;;; ---- Tests: the panels entry ensures the host subscription ----

(ert-deftest zettel-workspace-test-panels-entry-subscribes-the-host-stream ()
  "Opening the panels is Emacs saying it is looking at this workspace, and
the host stream is what it looks at it through."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((subscribed nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-ref)
                 (lambda (_ws) '(:id "ws-1" :dir "/w/1")))
                ((symbol-function 'zettel-workspace-host-stream) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) 'conn))
                ((symbol-function 'zettel-workspace-host-subscribe)
                 (lambda (_conn ws _ref) (setq subscribed ws))))
        ;; Act
        (zettel-workspace--panels-ensure-host-subscription "test-ws")
        ;; Assert
        (should (equal subscribed "test-ws"))))))

(ert-deftest zettel-workspace-test-panels-entry-does-not-resubscribe ()
  "host.el keeps ONE subscription per open workspace; re-entering re-uses it."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((subscribed nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-ref)
                 (lambda (_ws) '(:id "ws-1" :dir "/w/1")))
                ((symbol-function 'zettel-workspace-host-stream) (lambda (_ws) 'stream))
                ((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) 'conn))
                ((symbol-function 'zettel-workspace-host-subscribe)
                 (lambda (_conn ws _ref) (setq subscribed ws))))
        ;; Act
        (zettel-workspace--panels-ensure-host-subscription "test-ws")
        ;; Assert
        (should (null subscribed))))))

(ert-deftest zettel-workspace-test-panels-entry-without-a-ref-subscribes-nothing ()
  "No ref means no identity to subscribe with — the roster brings one."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((subscribed nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace-host-subscribe)
                 (lambda (_conn ws _ref) (setq subscribed ws))))
        ;; Act
        (should (null (zettel-workspace--panels-ensure-host-subscription "test-ws")))
        ;; Assert
        (should (null subscribed))))))

(ert-deftest zettel-workspace-test-panels-entry-without-a-link-subscribes-nothing ()
  "No connection means no stream to open; the link-up edge will bring one."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((subscribed nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-ref)
                 (lambda (_ws) '(:id "ws-1" :dir "/w/1")))
                ((symbol-function 'zettel-workspace-host-stream) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace-link-primary) (lambda () nil))
                ((symbol-function 'zettel-workspace-host-subscribe)
                 (lambda (_conn ws _ref) (setq subscribed ws))))
        ;; Act
        (should (null (zettel-workspace--panels-ensure-host-subscription "test-ws")))
        ;; Assert
        (should (null subscribed))))))

(ert-deftest zettel-workspace-test-panels-open-without-a-ref-shows-the-input-only ()
  "A workspace with no ref yet gets its composer, not a refusal: the user
asked for the panels, and the half that does not need an identity is
available now."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((opened nil) (input nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "test-ws"))
                ((symbol-function 'use-region-p) (lambda () nil))
                ((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace--open-progress-show)
                 (lambda (_ws buf) buf))
                ((symbol-function 'zettel-workspace--ensure-input-buffer)
                 (lambda (ws) (setq input ws)))
                ((symbol-function 'zettel-workspace--ws-frontend)
                 (lambda (_ws)
                   (zettel-workspace-frontend-create
                    :name 'probe
                    :open-fn (lambda (ws) (setq opened ws) :pending)
                    :kill-fn #'ignore
                    :running-p-fn (lambda (_ws) nil)
                    :supported-backends '(claude)))))
        ;; Act
        (zettel-workspace-simple)
        ;; Assert
        (should (and (equal input "test-ws") (null opened)))))))

;;;; ---- Tests: panels-any-visible-p ----

(ert-deftest zettel-workspace-test-panels-any-visible-input-only ()
  "panels-any-visible-p is non-nil when only the input panel is visible."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--input-visible-p) (lambda () t))
              ((symbol-function 'zettel-workspace--view-visible-p) (lambda () nil)))
      (should (zettel-workspace--panels-any-visible-p)))))

(ert-deftest zettel-workspace-test-panels-any-visible-view-only ()
  "panels-any-visible-p is non-nil when only the agent view is visible."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--input-visible-p) (lambda () nil))
              ((symbol-function 'zettel-workspace--view-visible-p) (lambda () t)))
      (should (zettel-workspace--panels-any-visible-p)))))

(ert-deftest zettel-workspace-test-panels-any-visible-neither ()
  "panels-any-visible-p is nil when no panel is visible."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--input-visible-p) (lambda () nil))
              ((symbol-function 'zettel-workspace--view-visible-p) (lambda () nil)))
      (should-not (zettel-workspace--panels-any-visible-p)))))

;;;; ---- Tests: single-press close (zettel-workspace--toggle) ----

(ert-deftest zettel-workspace-test-panels-toggle-closes-in-one-press-input-only ()
  "One `SPC o c' closes when only the input composer is visible.
Point-in-input / webview-window-absent is the case the old
webview-only check let fall through to a re-show, forcing a second
press."
  (zettel-workspace-test--with-clean-state
    (let ((close-calls 0)
          (show-checked nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "tw"))
                ((symbol-function 'zettel-workspace--ws-frontend) (lambda (_ws) nil))
                ((symbol-function 'use-region-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--input-visible-p) (lambda () t))
                ((symbol-function 'zettel-workspace--view-visible-p) (lambda () nil))
                ((symbol-function 'zettel-workspace-frontend-running-p-fn)
                 (lambda (_fe) (lambda (_ws) (setq show-checked t) t))))
        (zettel-workspace--toggle (lambda () (cl-incf close-calls)))
        (should (= close-calls 1))
        (should-not show-checked)))))

(ert-deftest zettel-workspace-test-panels-toggle-closes-in-one-press-webview-visible ()
  "One `SPC o c' closes when the webview window is present."
  (zettel-workspace-test--with-clean-state
    (let ((close-calls 0))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "tw"))
                ((symbol-function 'zettel-workspace--ws-frontend) (lambda (_ws) nil))
                ((symbol-function 'use-region-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--input-visible-p) (lambda () t))
                ((symbol-function 'zettel-workspace--view-visible-p) (lambda () t)))
        (zettel-workspace--toggle (lambda () (cl-incf close-calls)))
        (should (= close-calls 1))))))

(ert-deftest zettel-workspace-test-panels-toggle-does-not-close-when-hidden ()
  "With no panel visible the toggle opens rather than taking the close branch."
  (zettel-workspace-test--with-clean-state
    (let* ((close-calls 0)
           (opened nil)
           (fe (zettel-workspace-frontend-create
                :name 'gui
                :running-p-fn (lambda (_ws) nil)
                :open-fn (lambda (_ws) (setq opened t) :done))))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "tw"))
                ((symbol-function 'zettel-workspace--ws-frontend) (lambda (_ws) fe))
                ((symbol-function 'use-region-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--input-visible-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--view-visible-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--open-progress-active-p)
                 (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace--open-progress-start) #'ignore)
                ((symbol-function 'zettel-workspace--panels-ensure-host-subscription)
                 (lambda (_ws) t))
                ((symbol-function 'zettel-workspace--settle-placeholder)
                 (lambda (_ws outcome) outcome)))
        (zettel-workspace--toggle (lambda () (cl-incf close-calls)))
        (should (= close-calls 0))
        (should opened)))))

;;;; ---- Tests: the autoselect landing is DURABLE in the log ----

;; `maybe-autoselect-input' recorded on the debug rung, below the default
;; durable threshold (`info'), so the record that says "the SWITCH is what put
;; the cursor in the composer" never reached disk.  The cursor state alone
;; cannot say that: a composer that was already selected looks identical.

(defmacro zettel-workspace-test-panels--capturing-rungs (&rest body)
  "Run BODY capturing the `info' and `debug' logging rungs separately."
  (declare (indent 0))
  `(let ((zettel-workspace-test-panels--info nil)
         (zettel-workspace-test-panels--debug nil))
     (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                (zettel-workspace-test--record-into zettel-workspace-test-panels--info))
               ((symbol-function 'zettel-workspace--emit-log)
                (zettel-workspace-test--record-into zettel-workspace-test-panels--debug)))
       ,@body)))

(defvar zettel-workspace-test-panels--info nil
  "Messages the stubbed `info' rung received during a capture.")

(defvar zettel-workspace-test-panels--debug nil
  "Messages the stubbed debug rung received during a capture.")

(ert-deftest zettel-workspace-test-panels-autoselect-records-the-select-branch ()
  "Selecting the input window records `maybe-autoselect-input: ws=...
branch=select'."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((input-buf (get-buffer-create "*autoselect-log-input*"))
          (new-win nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
            (setq new-win (split-window))
            (set-window-buffer new-win input-buf)
            (select-window (car (window-list)))
            ;; Act
            (zettel-workspace-test-panels--capturing-rungs
              (let ((zettel-workspace-autoselect-input-on-workspace-switch t))
                (zettel-workspace--maybe-autoselect-input "test-ws"))
              ;; Assert
              (should (cl-find-if
                       (lambda (m)
                         (string-prefix-p
                          "maybe-autoselect-input: ws=test-ws branch=select" m))
                       zettel-workspace-test-panels--info))))
        (when (and new-win (window-live-p new-win))
          (ignore-errors (delete-window new-win)))
        (when (buffer-live-p input-buf) (kill-buffer input-buf))))))

(ert-deftest zettel-workspace-test-panels-autoselect-select-branch-is-not-debug ()
  "The landing record must not sit below the default durable threshold."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((input-buf (get-buffer-create "*autoselect-log-rung*"))
          (new-win nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
            (setq new-win (split-window))
            (set-window-buffer new-win input-buf)
            (select-window (car (window-list)))
            ;; Act
            (zettel-workspace-test-panels--capturing-rungs
              (let ((zettel-workspace-autoselect-input-on-workspace-switch t))
                (zettel-workspace--maybe-autoselect-input "test-ws"))
              ;; Assert
              (should-not (cl-find-if
                           (lambda (m)
                             (string-prefix-p "maybe-autoselect-input: " m))
                           zettel-workspace-test-panels--debug))))
        (when (and new-win (window-live-p new-win))
          (ignore-errors (delete-window new-win)))
        (when (buffer-live-p input-buf) (kill-buffer input-buf))))))

(ert-deftest zettel-workspace-test-panels-autoselect-records-closed-panels ()
  "A switch to a workspace whose panels are CLOSED records `no-input-window'.
Closed panels are an ordinary outcome, not a failure: the switch happens,
the cursor stays where it is, and the record says why."
  (zettel-workspace-test--with-clean-state
    ;; Arrange
    (let ((input-buf (get-buffer-create "*autoselect-log-closed*")))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
            (switch-to-buffer (get-buffer-create "*autoselect-log-other*"))
            ;; Act
            (zettel-workspace-test-panels--capturing-rungs
              (let ((zettel-workspace-autoselect-input-on-workspace-switch t))
                (zettel-workspace--maybe-autoselect-input "test-ws"))
              ;; Assert
              (should (member "maybe-autoselect-input: ws=test-ws branch=no-input-window"
                              zettel-workspace-test-panels--info))))
        (when (buffer-live-p input-buf) (kill-buffer input-buf))
        (when (get-buffer "*autoselect-log-other*")
          (kill-buffer "*autoselect-log-other*"))))))

(ert-deftest zettel-workspace-test-panels-autoselect-records-the-disabled-branch ()
  "With the defcustom off the record still says so, durably."
  (zettel-workspace-test--with-clean-state
    ;; Arrange / Act
    (zettel-workspace-test-panels--capturing-rungs
      (let ((zettel-workspace-autoselect-input-on-workspace-switch nil))
        (zettel-workspace--maybe-autoselect-input "test-ws"))
      ;; Assert
      (should (member "maybe-autoselect-input: ws=test-ws branch=disabled"
                      zettel-workspace-test-panels--info)))))

;;;; ---- Tests: input command-state on switch ----

(ert-deftest zettel-workspace-test-panels-autoselect-enters-command-state ()
  "maybe-autoselect-input puts evil in normal state after selecting input."
  (zettel-workspace-test--with-clean-state
    (let ((input-buf (get-buffer-create "*autoselect-cmd-input*"))
          (new-win nil)
          (normal-called nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
            (setq new-win (split-window))
            (set-window-buffer new-win input-buf)
            (select-window (car (window-list)))
            (cl-letf (((symbol-function 'evil-normal-state)
                       (lambda (&rest _)
                         (setq normal-called
                               (eq (window-buffer (selected-window)) input-buf)))))
              (let ((zettel-workspace-autoselect-input-on-workspace-switch t))
                (zettel-workspace--maybe-autoselect-input "test-ws")
                (should (eq (window-buffer (selected-window)) input-buf))
                (should normal-called))))
        (when (and new-win (window-live-p new-win))
          (ignore-errors (delete-window new-win)))
        (when (buffer-live-p input-buf) (kill-buffer input-buf))))))

(ert-deftest zettel-workspace-test-panels-autoselect-no-command-state-without-input-window ()
  "maybe-autoselect-input does not enter command state when input is not visible."
  (zettel-workspace-test--with-clean-state
    (let ((input-buf (get-buffer-create "*autoselect-cmd-hidden*"))
          (normal-called nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put "test-ws" :input-buffer input-buf)
            (switch-to-buffer (get-buffer-create "*other-cmd*"))
            (cl-letf (((symbol-function 'evil-normal-state)
                       (lambda (&rest _) (setq normal-called t))))
              (let ((zettel-workspace-autoselect-input-on-workspace-switch t))
                (zettel-workspace--maybe-autoselect-input "test-ws")
                (should-not normal-called))))
        (when (buffer-live-p input-buf) (kill-buffer input-buf))
        (when (get-buffer "*other-cmd*") (kill-buffer "*other-cmd*"))))))

(ert-deftest zettel-workspace-test-panels-input-enter-command-state-noop-without-evil ()
  "input-enter-command-state is a no-op (no error) when evil is unavailable.
The batch -Q harness does not load evil, so `evil-normal-state' is not
`fboundp' and the helper must simply return without signalling."
  (skip-unless (not (fboundp 'evil-normal-state)))
  (zettel-workspace-test--with-clean-state
    ;; Should not error, and returns nil since the guard short-circuits.
    (should-not (zettel-workspace--input-enter-command-state))))

;;;; ---- Tests: panels-open default and explicit-close preference ----

(ert-deftest zettel-workspace-test-panels-open-preferred-when-no-preference ()
  "A workspace with no recorded preference defaults to panels-open."
  (zettel-workspace-test--with-clean-state
    (should (zettel-workspace--ws-panels-open-preferred-p "fresh-ws"))))

(ert-deftest zettel-workspace-test-panels-open-not-preferred-after-explicit-close ()
  "An explicit close is honored: panels-open is no longer preferred."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :panels-closed-by-user t)
    (should-not (zettel-workspace--ws-panels-open-preferred-p "ws"))))

(ert-deftest zettel-workspace-test-panels-note-closed-by-user-sets-flag ()
  "note-panels-closed-by-user records the explicit-close preference."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--note-panels-closed-by-user "ws")
    (should (zettel-workspace--ws-get "ws" :panels-closed-by-user))))

(ert-deftest zettel-workspace-test-panels-note-closed-by-user-nil-ws-noop ()
  "note-panels-closed-by-user is a no-op for a nil workspace."
  (zettel-workspace-test--with-clean-state
    (should-not (zettel-workspace--note-panels-closed-by-user nil))))

(ert-deftest zettel-workspace-test-panels-note-shown-clears-flag ()
  "note-panels-shown clears a recorded explicit-close preference."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws" :panels-closed-by-user t)
    (zettel-workspace--note-panels-shown "ws")
    (should-not (zettel-workspace--ws-get "ws" :panels-closed-by-user))))

(ert-deftest zettel-workspace-test-panels-ensure-own-shows-by-default-no-preference ()
  "ensure-own-panels-on-persp-switch shows panels by DEFAULT when no
preference is recorded (panels default to open), given a live view buffer."
  (zettel-workspace-test--with-clean-state
    (let ((shown-ws nil))
      (let ((frontend-buf (get-buffer-create "*agent-frontend-def-ws*"))
            (input-buf (get-buffer-create "*agent-panel-input-def-ws*")))
        (unwind-protect
            (progn
              (zettel-workspace--ws-put "def-ws" :frontend-buffer frontend-buf)
              (zettel-workspace--ws-put "def-ws" :input-buffer input-buf)
              ;; NB: :panels-were-visible is deliberately NOT set — a
              ;; never-stood-in workspace must still default open.
              (cl-letf (((symbol-function '+workspace-current-name) (lambda () "def-ws"))
                        ((symbol-function 'zettel-workspace--stale-panel-windows) (lambda () nil))
                        ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                        ((symbol-function 'zettel-workspace--frontend-dispatch-show)
                         (lambda (ws) (setq shown-ws ws))))
                (zettel-workspace--ensure-own-panels-on-persp-switch "def-ws")
                (should (equal shown-ws "def-ws"))))
          (kill-buffer frontend-buf)
          (kill-buffer input-buf))))))

(ert-deftest zettel-workspace-test-panels-ensure-own-honors-explicit-close ()
  "ensure-own-panels-on-persp-switch does NOT re-show when the user
explicitly closed the panels, even with a live view buffer."
  (zettel-workspace-test--with-clean-state
    (let ((shown-ws nil))
      (let ((frontend-buf (get-buffer-create "*agent-frontend-closed-ws*"))
            (input-buf (get-buffer-create "*agent-panel-input-closed-ws*")))
        (unwind-protect
            (progn
              (zettel-workspace--ws-put "closed-ws" :frontend-buffer frontend-buf)
              (zettel-workspace--ws-put "closed-ws" :input-buffer input-buf)
              (zettel-workspace--ws-put "closed-ws" :panels-closed-by-user t)
              (cl-letf (((symbol-function '+workspace-current-name) (lambda () "closed-ws"))
                        ((symbol-function 'zettel-workspace--stale-panel-windows) (lambda () nil))
                        ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () nil))
                        ((symbol-function 'zettel-workspace--frontend-dispatch-show)
                         (lambda (ws) (setq shown-ws ws))))
                (zettel-workspace--ensure-own-panels-on-persp-switch "closed-ws")
                (should-not shown-ws)))
          (kill-buffer frontend-buf)
          (kill-buffer input-buf))))))

(ert-deftest zettel-workspace-test-panels-on-simple-close-records-explicit-close ()
  "zettel-workspace--on-simple-close records the explicit-close preference."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function '+workspace-current-name) (lambda () "ws"))
              ((symbol-function 'zettel-workspace--close-view) #'ignore))
      (zettel-workspace--on-simple-close)
      (should (zettel-workspace--ws-get "ws" :panels-closed-by-user)))))

;;;; ---- Tests: opening a workspace opens its panels (arrival) ----
;;
;; Owner ruling, 2026-09-13, item 6: opening a workspace by any means other
;; than switching to an already-open one opens its Zettel panels
;; immediately, before it is switched to.

(defmacro zettel-workspace-test--with-arrival (&rest body)
  "Run BODY with the arrival opener's dispatches recorded.
`opened' and `shown' hold the workspace each frontend capability was
called with, `anchored' the workspace the background anchor ran in, and
`records' every INFO line the arrival wrote.  The workspace `arrived-ws'
is registered and live, and the arrival gate is ARMED — the startup
exemption has its own test."
  (declare (indent 0))
  `(zettel-workspace-test--with-clean-state
     (let ((opened nil) (shown nil) (anchored nil) (records nil)
           (zettel-workspace--panels-arrivals-armed t))
       (zettel-workspace--ws-put "arrived-ws" :project-dir "/w/arrived")
       (cl-letf (((symbol-function '+workspace-current-name) (lambda () "arrived-ws"))
                 ((symbol-function 'zettel-workspace--call-in-background-workspace)
                  (lambda (ws fn) (setq anchored ws) (funcall fn)))
                 ((symbol-function 'zettel-workspace--panels-any-visible-p) (lambda () nil))
                 ((symbol-function 'zettel-workspace-host-ref)
                  (lambda (_ws) '(:id "ws-1" :dir "/w/arrived")))
                 ((symbol-function 'zettel-workspace-host-stream) (lambda (_ws) t))
                 ((symbol-function 'zettel-workspace--open-progress-show)
                  (lambda (_ws buf) buf))
                 ((symbol-function 'zettel-workspace--emit-info)
                  (zettel-workspace-test--record-into records))
                 ((symbol-function 'zettel-workspace--ws-frontend)
                  (lambda (_ws)
                    (zettel-workspace-frontend-create
                     :name 'probe
                     :open-fn (lambda (ws) (setq opened ws) :pending)
                     :kill-fn #'ignore
                     :running-p-fn (lambda (_ws) nil)
                     :show-fn (lambda (ws) (setq shown ws) :pending)
                     :supported-backends '(claude)))))
         ,@body))))

(ert-deftest zettel-workspace-test-panels-arrival-opens-the-panels ()
  "A workspace that arrives open dispatches its frontend's OPEN capability."
  ;; Arrange / Act
  (zettel-workspace-test--with-arrival
    (zettel-workspace--panels-open-on-arrival "arrived-ws" "ws-1")
    ;; Assert
    (should (equal opened "arrived-ws"))))

(ert-deftest zettel-workspace-test-panels-arrival-opens-inside-the-workspace ()
  "The open is anchored IN the arriving workspace, which is not current yet."
  ;; Arrange / Act
  (zettel-workspace-test--with-arrival
    (zettel-workspace--panels-open-on-arrival "arrived-ws" "ws-1")
    ;; Assert
    (should (equal anchored "arrived-ws"))))

(ert-deftest zettel-workspace-test-panels-arrival-records-the-verb-s-reason ()
  "The arrival record carries the reason the verb that asked for it recorded."
  ;; Arrange
  (zettel-workspace-test--with-arrival
    (zettel-workspace--panels-note-arrival-reason "ws-1" "forked")
    ;; Act
    (zettel-workspace--panels-open-on-arrival "arrived-ws" "ws-1")
    ;; Assert
    (should (member "elisp.panels.opened-on-arrival ws=arrived-ws reason=forked"
                    records))))

(ert-deftest zettel-workspace-test-panels-arrival-with-no-verb-reads-arrived ()
  "A daemon-side arrival nobody claimed is recorded as `arrived'."
  ;; Arrange / Act
  (zettel-workspace-test--with-arrival
    (zettel-workspace--panels-open-on-arrival "arrived-ws" "ws-1")
    ;; Assert
    (should (member "elisp.panels.opened-on-arrival ws=arrived-ws reason=arrived"
                    records))))

(ert-deftest zettel-workspace-test-panels-arrival-is-idempotent-when-already-open ()
  "An arrival whose panels are already on screen dispatches nothing."
  ;; Arrange
  (zettel-workspace-test--with-arrival
    (cl-letf (((symbol-function 'zettel-workspace--panels-any-visible-p) (lambda () t)))
      ;; Act
      (zettel-workspace--panels-open-on-arrival "arrived-ws" "ws-1")
      ;; Assert
      (should (and (null opened) (null shown))))))

(ert-deftest zettel-workspace-test-panels-startup-arrival-opens-nothing ()
  "A workspace already open when Emacs started is left to the startup path."
  ;; Arrange
  (zettel-workspace-test--with-arrival
    (let ((zettel-workspace--panels-arrivals-armed nil))
      ;; Act
      (zettel-workspace--panels-open-on-arrival "arrived-ws" "ws-1")
      ;; Assert
      (should-not opened))))

(ert-deftest zettel-workspace-test-panels-startup-arrival-a-verb-claimed-still-opens ()
  "A verb that claimed an arrival opens it even before the startup roster lands."
  ;; Arrange
  (zettel-workspace-test--with-arrival
    (let ((zettel-workspace--panels-arrivals-armed nil))
      (zettel-workspace--panels-note-arrival-reason "ws-1" "created")
      ;; Act
      (zettel-workspace--panels-open-on-arrival "arrived-ws" "ws-1")
      ;; Assert
      (should (equal opened "arrived-ws")))))

(ert-deftest zettel-workspace-test-panels-arrival-reason-is-consumed-once ()
  "A reason is spent by the arrival that reads it, never by a second one."
  ;; Arrange
  (zettel-workspace-test--with-arrival
    (zettel-workspace--panels-note-arrival-reason "ws-1" "registered")
    (zettel-workspace--panels-take-arrival-reason "ws-1")
    ;; Act / Assert
    (should (equal (zettel-workspace--panels-take-arrival-reason "ws-1") "arrived"))))

(ert-deftest zettel-workspace-test-panels-arrival-skips-a-dead-workspace ()
  "A workspace that is not live opens no panels."
  ;; Arrange
  (zettel-workspace-test--with-arrival
    ;; Act
    (zettel-workspace--panels-open-on-arrival "never-registered-ws" "ws-2")
    ;; Assert
    (should-not opened)))

;;;; ---- The one pre-panel layout save ----

(ert-deftest zettel-workspace-test-panels-own-buffers-include-the-open-placeholder ()
  "An open's placeholder is one of the workspace's own panel buffers.
It takes the main-area window the view mounts into, so a frame showing
it is covered by the mount, not by the user's work."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((placeholder (get-buffer-create " *agent-opening-own1*")))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--open-progress-placeholder)
                     (lambda (_ws) placeholder)))
            ;; Act / Assert
            (should (memq placeholder (zettel-workspace--panels-own-buffers "test-ws"))))
        (kill-buffer placeholder)))))

(ert-deftest zettel-workspace-test-panels-open-placeholder-answers-open-progress-s-buffer ()
  "The placeholder lookup answers what open-progress.el answers for WS."
  ;; Arrange
  (cl-letf (((symbol-function 'zettel-workspace--open-progress-placeholder)
             (lambda (ws) (and (equal ws "test-ws") 'the-placeholder))))
    ;; Act / Assert
    (should (eq (zettel-workspace--panels-open-placeholder "test-ws") 'the-placeholder))))

(ert-deftest zettel-workspace-test-panels-open-placeholder-is-nil-without-open-progress ()
  "With open-progress.el not loaded, the placeholder lookup answers nil."
  ;; Arrange
  (cl-letf (((symbol-function 'zettel-workspace--open-progress-placeholder) nil))
    ;; Act / Assert
    (should-not (zettel-workspace--panels-open-placeholder "test-ws"))))

(ert-deftest zettel-workspace-test-panels-a-frame-showing-the-placeholder-is-covered ()
  "A frame holding only the placeholder is covered by the mount."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((placeholder (get-buffer-create " *agent-opening-cover1*")))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--open-progress-placeholder)
                     (lambda (_ws) placeholder)))
            (delete-other-windows)
            (set-window-buffer (selected-window) placeholder)
            ;; Act / Assert
            (should (zettel-workspace--panels-cover-frame-p "test-ws")))
        (kill-buffer placeholder)
        (delete-other-windows)))))

(ert-deftest zettel-workspace-test-panels-save-pre-panel-layout-saves-the-users-frame ()
  "The layout under a mount that has not yet taken the frame is saved."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((work (get-buffer-create "*pre-panel-work1*")))
      (unwind-protect
          (progn
            (delete-other-windows)
            (set-window-buffer (selected-window) work)
            ;; Act
            (zettel-workspace--save-pre-panel-layout "test-ws" "test")
            ;; Assert
            (should (window-configuration-p
                     (zettel-workspace--ws-get "test-ws" :fullscreen-config))))
        (kill-buffer work)
        (delete-other-windows)))))

(ert-deftest zettel-workspace-test-panels-save-pre-panel-layout-keeps-it-under-the-mount ()
  "A save while the mount covers the frame keeps the layout already saved."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((placeholder (get-buffer-create " *agent-opening-keep1*")))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--open-progress-placeholder)
                     (lambda (_ws) placeholder)))
            (delete-other-windows)
            (set-window-buffer (selected-window) placeholder)
            (zettel-workspace--ws-put "test-ws" :fullscreen-config 'users-frame)
            ;; Act
            (zettel-workspace--save-pre-panel-layout "test-ws" "test")
            ;; Assert
            (should (eq (zettel-workspace--ws-get "test-ws" :fullscreen-config) 'users-frame)))
        (kill-buffer placeholder)
        (delete-other-windows)))))

;;;; ---- A restore that awaited its view ----

(ert-deftest zettel-workspace-test-panels-a-restore-with-no-view-awaits-one ()
  "A restore that declined for want of a view is recorded as awaiting it."
  (let ((zettel-workspace--panels-restore-awaiting-view nil))
    (zettel-workspace--panels-note-restore-outcome "ws-a" 'no-live-view)
    (should (equal zettel-workspace--panels-restore-awaiting-view '("ws-a")))))

(ert-deftest zettel-workspace-test-panels-any-other-restore-outcome-awaits-nothing ()
  "A restore that decided anything else no longer awaits a view."
  (let ((zettel-workspace--panels-restore-awaiting-view (list "ws-a")))
    (zettel-workspace--panels-note-restore-outcome "ws-a" 'already-visible)
    (should-not zettel-workspace--panels-restore-awaiting-view)))

(ert-deftest zettel-workspace-test-panels-a-created-view-restores-the-current-workspace ()
  "The view the current workspace awaited runs its restore and input select.
MEASURED 2026-09-29: the first workspace at startup showed no panels until
the user switched away and back."
  (let ((zettel-workspace--panels-restore-awaiting-view (list "ws-a"))
        calls)
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws-a"))
              ((symbol-function 'zettel-workspace--ensure-own-panels-on-persp-switch)
               (lambda (ws) (push (list 'restore ws) calls)))
              ((symbol-function 'zettel-workspace--maybe-autoselect-input)
               (lambda (ws) (push (list 'select ws) calls))))
      (zettel-workspace--panels-on-view-created "ws-a")
      (should (equal (nreverse calls) '((restore "ws-a") (select "ws-a"))))
      (should-not zettel-workspace--panels-restore-awaiting-view))))

(ert-deftest zettel-workspace-test-panels-a-created-view-leaves-another-workspace-to-its-switch ()
  "A workspace the user has left restores on its next switch, not now."
  (let ((zettel-workspace--panels-restore-awaiting-view (list "ws-a"))
        restored)
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws-b"))
              ((symbol-function 'zettel-workspace--ensure-own-panels-on-persp-switch)
               (lambda (_ws) (setq restored t))))
      (zettel-workspace--panels-on-view-created "ws-a")
      (should-not restored)
      (should-not zettel-workspace--panels-restore-awaiting-view))))

(ert-deftest zettel-workspace-test-panels-a-created-view-nobody-awaited-restores-nothing ()
  "A view no restore awaited changes nothing about the panels."
  (let ((zettel-workspace--panels-restore-awaiting-view nil)
        restored)
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws-a"))
              ((symbol-function 'zettel-workspace--ensure-own-panels-on-persp-switch)
               (lambda (_ws) (setq restored t))))
      (zettel-workspace--panels-on-view-created "ws-a")
      (should-not restored))))

(ert-deftest zettel-workspace-test-panels-mount-awaited-view-mounts-before-it-restores ()
  "The owed view is made first, and the restore that awaited it runs on it."
  ;; Arrange
  (let (calls)
    (cl-letf (((symbol-function 'zettel-workspace--frontend-precreate-webview)
               (lambda (ws) (push (list 'mount ws) calls) :created))
              ((symbol-function 'zettel-workspace--panels-on-view-created)
               (lambda (ws) (push (list 'restore ws) calls))))
      ;; Act
      (zettel-workspace--panels-mount-awaited-view "ws-a")
      ;; Assert
      (should (equal (nreverse calls) '((mount "ws-a") (restore "ws-a")))))))

;;;; ---- Switch trigger capture -------------------------------------------

(ert-deftest zettel-workspace-test-panels-capture-switch-trigger-records-the-command ()
  ;; Arrange
  (let ((this-command 'zettel-workspace-switch-right)
        (zettel-workspace--switch-trigger nil))
    ;; Act
    (zettel-workspace--capture-switch-trigger)
    ;; Assert
    (should (eq (plist-get zettel-workspace--switch-trigger :command) 'zettel-workspace-switch-right))))

(ert-deftest zettel-workspace-test-panels-capture-switch-trigger-records-the-webview-window ()
  ;; Arrange
  (let ((buf (get-buffer-create "*agent-frontend-capture-test*"))
        (zettel-workspace--switch-trigger nil))
    (unwind-protect
        (progn
          (set-window-buffer (selected-window) buf)
          ;; Act
          (zettel-workspace--capture-switch-trigger)
          ;; Assert
          (should (eq (plist-get zettel-workspace--switch-trigger :webview-window) (selected-window))))
      (kill-buffer buf))))

(ert-deftest zettel-workspace-test-panels-capture-switch-trigger-no-webview-window-is-nil ()
  ;; Arrange
  (let ((zettel-workspace--switch-trigger nil))
    (with-temp-buffer
      (set-window-buffer (selected-window) (current-buffer))
      ;; Act
      (zettel-workspace--capture-switch-trigger)
      ;; Assert
      (should-not (plist-get zettel-workspace--switch-trigger :webview-window)))))

;;;; ---- Tests: the switch's webview record only for real workspaces ----

(ert-deftest zettel-workspace-test-panels-ensure-own-schedules-no-webview-record-for-a-placeholder ()
  "A placeholder perspective (no webview, no log sink) schedules no record."
  (zettel-workspace-test--with-clean-state
    (let ((scheduled nil))
      (cl-letf (((symbol-function '+workspace-current-name) (lambda () "main"))
                ((symbol-function 'zettel-workspace--stale-panel-windows) (lambda () nil))
                ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () t))
                ((symbol-function 'zettel-workspace--ws-log-name) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace-window--panel-buffer) (lambda (&rest _) nil))
                ((symbol-function 'run-with-idle-timer)
                 (lambda (&rest _) (setq scheduled t))))
        ;; Act
        (zettel-workspace--ensure-own-panels-on-persp-switch "main")
        ;; Assert
        (should-not scheduled)))))

(ert-deftest zettel-workspace-test-panels-ensure-own-schedules-the-webview-record-for-a-workspace ()
  "A workspace with a live webview and a log sink schedules its record."
  (zettel-workspace-test--with-clean-state
    (let ((scheduled nil)
          (view (get-buffer-create "*agent-frontend-my-ws*")))
      (unwind-protect
          (cl-letf (((symbol-function '+workspace-current-name) (lambda () "my-ws"))
                    ((symbol-function 'zettel-workspace--stale-panel-windows) (lambda () nil))
                    ((symbol-function 'zettel-workspace--panels-visible-p) (lambda () t))
                    ((symbol-function 'zettel-workspace--ws-log-name) (lambda (ws) ws))
                    ((symbol-function 'zettel-workspace-window--panel-buffer)
                     (lambda (&rest _) view))
                    ((symbol-function 'run-with-idle-timer)
                     (lambda (&rest _) (setq scheduled t))))
            ;; Act
            (zettel-workspace--ensure-own-panels-on-persp-switch "my-ws")
            ;; Assert
            (should scheduled))
        (kill-buffer view)))))

;;;; ---- A gated workspace is laid out before the switch's first redisplay ----

(defmacro zettel-workspace-test-panels--activating (gated input-live &rest body)
  "Run BODY with workspace alpha current, GATED or not, its input window
live when INPUT-LIVE, and every layout and scheduling call recorded in
`calls'."
  (declare (indent 2))
  `(let ((calls nil))
     (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "alpha"))
               ((symbol-function 'zettel-workspace--foreign-perspective-p) (lambda (_ws) nil))
               ((symbol-function 'zettel-workspace--capture-switch-trigger) #'ignore)
               ((symbol-function 'zettel-workspace--ws-names-cache) (lambda () nil))
               ((symbol-function 'zettel-workspace-input-hidden-p) (lambda (_ws) ,gated))
               ((symbol-function 'zettel-workspace-window--panel-window)
                (lambda (_kind &optional _ws _frame) (and ,input-live (selected-window))))
               ((symbol-function 'zettel-workspace-window--ensure-layout) (lambda () (push :layout calls) t))
               ((symbol-function 'zettel-workspace--schedule-switch-activation)
                (lambda (ws) (push (list :scheduled ws) calls) 1)))
       (let ((zettel-workspace--eager-open-in-progress nil))
         ,@body))))

(ert-deftest zettel-workspace-test-panels-a-gated-workspace-is-laid-out-before-its-pass-is-scheduled ()
  "A restored layout still holding the input window under a standing gate
is laid out at activation, before the redisplay the deferred pass waits
behind, so the composer never flashes under the docked banner."
  ;; Arrange
  (zettel-workspace-test-panels--activating t t
    ;; Act
    (zettel-workspace--after-persp-activated)
    ;; Assert
    (should (equal (reverse calls) '(:layout (:scheduled "alpha"))))))

(ert-deftest zettel-workspace-test-panels-an-ungated-workspace-is-left-to-its-pass ()
  "With no gate standing, activation lays nothing out; the pass does."
  ;; Arrange
  (zettel-workspace-test-panels--activating nil t
    ;; Act
    (zettel-workspace--after-persp-activated)
    ;; Assert
    (should (equal calls '((:scheduled "alpha"))))))

(ert-deftest zettel-workspace-test-panels-a-gated-workspace-without-its-input-window-is-already-laid-out ()
  "A gate's layout with no input window on screen needs nothing."
  ;; Arrange
  (zettel-workspace-test-panels--activating t nil
    ;; Act
    (zettel-workspace--after-persp-activated)
    ;; Assert
    (should (equal calls '((:scheduled "alpha"))))))

(ert-deftest zettel-workspace-test-panels-a-refused-mount-does-not-restore-again ()
  "A mount the switch owes but the mount refuses leaves the workspace awaiting.
Running the restore again on no view would decline and mount again without end."
  (zettel-workspace-test--with-clean-state
    (let ((restored nil))
      (cl-letf (((symbol-function 'zettel-workspace--frontend-precreate-webview) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace--panels-on-view-created)
                 (lambda (ws) (push ws restored))))
        ;; Act
        (zettel-workspace--panels-mount-awaited-view "my-ws")
        ;; Assert
        (should-not restored)))))

(ert-deftest zettel-workspace-test-panels-a-made-view-runs-the-awaiting-restore ()
  "A mount that made the view runs the restore that awaited it."
  (zettel-workspace-test--with-clean-state
    (let ((restored nil))
      (cl-letf (((symbol-function 'zettel-workspace--frontend-precreate-webview) (lambda (_ws) :created))
                ((symbol-function 'zettel-workspace--panels-on-view-created)
                 (lambda (ws) (push ws restored))))
        ;; Act
        (zettel-workspace--panels-mount-awaited-view "my-ws")
        ;; Assert
        (should (equal restored '("my-ws")))))))

;;;; ---- Tests: the panel lifecycle through the gui frontend on real windows ----

;; These drive the module's own commands (`zettel-workspace-simple', `zettel',
;; `zettel-workspace-focus-input') through the REAL gui frontend registration and the
;; frame's REAL windows.  The one boundary faked is the webview itself: batch
;; Emacs has no xwidget support, so `zettel-workspace--frontend-ensure-webview-buffer'
;; hands back an ordinary buffer, and the sidebar's web view is its own
;; boundary.  The daemon is not involved: what the panels do on a frame is
;; Emacs alone.

(defmacro zettel-workspace-test-panels--with-gui-workspace (ws &rest body)
  "Run BODY with WS the current gui workspace on a one-window frame.
The gui frontend, the toggle, the open ladder and the window layout are
all real; the webview is a plain buffer named like the real one, bound
as WS's `:frontend-buffer' by the mount, and the host subscription is
answered as held.  The frame's windows are restored afterwards."
  (declare (indent 1))
  `(zettel-workspace-test--with-clean-state
     (let ((zettel-workspace--open-progress (make-hash-table :test 'equal))
           (wconf (current-window-configuration)))
       (zettel-workspace--ws-put ,ws :frontend 'gui)
       (zettel-workspace--ws-put ,ws :project-dir "/tmp/zettel-workspace-panels-gui")
       (unwind-protect
           (cl-letf (((symbol-function '+workspace-current-name) (lambda () ,ws))
                     ((symbol-function 'use-region-p) (lambda () nil))
                     ((symbol-function 'zettel-workspace--frontend-require-xwidget) #'ignore)
                     ((symbol-function 'zettel-workspace--frontend-validate-for-ws) #'ignore)
                     ((symbol-function 'zettel-workspace--panels-ensure-host-subscription)
                      (lambda (_ws) t))
                     ((symbol-function 'zettel-workspace-sidebar-view-show) #'ignore)
                     ((symbol-function 'zettel-workspace-sidebar-view-hide) #'ignore)
                     ((symbol-function 'zettel-workspace--call-in-background-workspace)
                      (lambda (_ws fn) (funcall fn)))
                     ((symbol-function 'zettel-workspace--frontend-ensure-webview-buffer)
                      (lambda (ws)
                        (let ((buf (zettel-workspace--ws-get ws :frontend-buffer)))
                          (unless (buffer-live-p buf)
                            (setq buf (generate-new-buffer
                                       (format "*agent-frontend-%s*" ws)))
                            (zettel-workspace--ws-put ws :frontend-buffer buf))
                          buf))))
             (delete-other-windows)
             ,@body)
         (set-window-configuration wconf)
         (dolist (key '(:frontend-buffer :input-buffer))
           (let ((buf (zettel-workspace--ws-get ,ws key)))
             (when (buffer-live-p buf) (kill-buffer buf))))
         (when-let ((entry (zettel-workspace--open-progress-entry ,ws)))
           (when (buffer-live-p (plist-get entry :buffer))
             (kill-buffer (plist-get entry :buffer))))))))

(defun zettel-workspace-test-panels--panel-window-count ()
  "Return how many windows on the frame show an agent panel buffer."
  (cl-count-if (lambda (win)
                 (string-match-p "\\`\\*agent-\\(frontend\\|panel-input\\)-"
                                 (buffer-name (window-buffer win))))
               (window-list)))

(ert-deftest zettel-workspace-test-panels-a-plain-close-keeps-the-webview-alive ()
  "`SPC o c' over open panels hides them and leaves the webview buffer live."
  ;; Arrange
  (zettel-workspace-test-panels--with-gui-workspace "gui-ws"
    (zettel-workspace-simple)
    (should (= (zettel-workspace-test-panels--panel-window-count) 2))
    ;; Act
    (zettel-workspace-simple)
    ;; Assert
    (should (= (zettel-workspace-test-panels--panel-window-count) 0))
    (should (buffer-live-p (zettel-workspace--ws-get "gui-ws" :frontend-buffer)))))

(ert-deftest zettel-workspace-test-panels-a-hidden-webview-reads-as-running ()
  "After a plain close the registry still answers running, so the toggle SHOWS."
  ;; Arrange
  (zettel-workspace-test-panels--with-gui-workspace "gui-ws"
    (zettel-workspace-simple)
    ;; Act
    (zettel-workspace-simple)
    ;; Assert
    (should (funcall (zettel-workspace-frontend-running-p-fn
                      (zettel-workspace--ws-frontend "gui-ws"))
                     "gui-ws"))))

(ert-deftest zettel-workspace-test-panels-a-second-plain-toggle-shows-the-same-webview ()
  "The press after a plain close puts the SAME webview buffer back on the frame."
  ;; Arrange
  (zettel-workspace-test-panels--with-gui-workspace "gui-ws"
    (zettel-workspace-simple)
    (let ((webview (zettel-workspace--ws-get "gui-ws" :frontend-buffer)))
      (zettel-workspace-simple)
      ;; Act
      (zettel-workspace-simple)
      ;; Assert
      (should (= (zettel-workspace-test-panels--panel-window-count) 2))
      (should (eq (zettel-workspace--ws-get "gui-ws" :frontend-buffer) webview))
      (should (get-buffer-window webview)))))

(ert-deftest zettel-workspace-test-panels-a-kill-close-puts-the-panel-windows-away ()
  "`SPC o C' over open panels leaves no panel window on the frame."
  ;; Arrange
  (zettel-workspace-test-panels--with-gui-workspace "gui-ws"
    (zettel-workspace-simple)
    (should (= (zettel-workspace-test-panels--panel-window-count) 2))
    (cl-letf (((symbol-function 'zettel-workspace--frontend-release-workspace-webview) #'ignore))
      ;; Act
      (zettel-workspace))
    ;; Assert
    (should (= (zettel-workspace-test-panels--panel-window-count) 0))))

(ert-deftest zettel-workspace-test-panels-a-kill-close-leaves-the-tab-order-alone ()
  "`SPC o C' neither moves the workspace to the back nor reorders any tab."
  ;; Arrange
  (zettel-workspace-test-panels--with-gui-workspace "gui-ws"
    (let ((zettel-workspace-roster--tab-order '("other-a" "gui-ws" "other-b")))
      (zettel-workspace-simple)
      (cl-letf (((symbol-function 'zettel-workspace--frontend-release-workspace-webview) #'ignore))
        ;; Act
        (zettel-workspace))
      ;; Assert
      (should (equal zettel-workspace-roster--tab-order '("other-a" "gui-ws" "other-b"))))))

(ert-deftest zettel-workspace-test-panels-focus-input-from-the-webview-selects-the-composer ()
  "`SPC o v' pressed in the webview window selects the composer window."
  ;; Arrange
  (zettel-workspace-test-panels--with-gui-workspace "gui-ws"
    (zettel-workspace-simple)
    (select-window (get-buffer-window (zettel-workspace--ws-get "gui-ws" :frontend-buffer)))
    ;; Act
    (zettel-workspace-focus-input)
    ;; Assert
    (should (eq (window-buffer (selected-window))
                (zettel-workspace--ws-get "gui-ws" :input-buffer)))))

(defun zettel-workspace-test-panels--window-buffer-names ()
  "Return the frame's window list as buffer names, in window order."
  (mapcar (lambda (win) (buffer-name (window-buffer win))) (window-list)))

(ert-deftest zettel-workspace-test-panels-the-plain-close-restores-the-work-layout-it-covered ()
  "Panels opened over a two-window work layout close back to that layout."
  ;; Arrange
  (zettel-workspace-test-panels--with-gui-workspace "gui-ws"
    (let ((a (get-buffer-create "*fs-work-a*")) (b (get-buffer-create "*fs-work-b*")))
      (unwind-protect
          (progn
            (switch-to-buffer a)
            (select-window (split-window))
            (switch-to-buffer b)
            (let ((before (zettel-workspace-test-panels--window-buffer-names)))
              (zettel-workspace-simple)
              ;; Act
              (zettel-workspace-simple)
              ;; Assert
              (should (equal (zettel-workspace-test-panels--window-buffer-names) before))))
        (kill-buffer a) (kill-buffer b)))))

(ert-deftest zettel-workspace-test-panels-fullscreen-maximizes-the-selected-work-window-alone ()
  "`SPC w f' from a work window leaves exactly that window and saves a layout."
  ;; Arrange
  (zettel-workspace-test-panels--with-gui-workspace "gui-ws"
    (let ((zettel-workspace--window-fullscreen-config nil)
          (a (get-buffer-create "*fs-max-a*")) (b (get-buffer-create "*fs-max-b*")))
      (unwind-protect
          (progn
            (switch-to-buffer a)
            (select-window (split-window))
            (switch-to-buffer b)
            ;; Act
            (zettel-workspace-fullscreen-and-focus)
            ;; Assert
            (should zettel-workspace--window-fullscreen-config)
            (should (equal (zettel-workspace-test-panels--window-buffer-names) '("*fs-max-b*"))))
        (kill-buffer a) (kill-buffer b)))))

(ert-deftest zettel-workspace-test-panels-fullscreen-second-press-restores-the-same-windows-in-order ()
  "The second `SPC w f' brings back the same buffers in the same order and drops
the saved layout."
  ;; Arrange
  (zettel-workspace-test-panels--with-gui-workspace "gui-ws"
    (let ((zettel-workspace--window-fullscreen-config nil)
          (a (get-buffer-create "*fs-res-a*")) (b (get-buffer-create "*fs-res-b*")))
      (unwind-protect
          (progn
            (switch-to-buffer a)
            (select-window (split-window))
            (switch-to-buffer b)
            (let ((before (zettel-workspace-test-panels--window-buffer-names)))
              (zettel-workspace-fullscreen-and-focus)
              ;; Act
              (zettel-workspace-fullscreen-and-focus)
              ;; Assert
              (should-not zettel-workspace--window-fullscreen-config)
              (should (equal (zettel-workspace-test-panels--window-buffer-names) before))))
        (kill-buffer a) (kill-buffer b)))))

(ert-deftest zettel-workspace-test-panels-delete-other-windows-over-panels-keeps-the-users-window-through-the-close ()
  "A sweep from the composer, repaired by the reconciler, closes onto the user's
own window.
The landing the panels were first opened over must not come back over it."
  ;; Arrange
  (zettel-workspace-test-panels--with-gui-workspace "gui-ws"
    (let ((landing (get-buffer-create "*dow-landing*"))
          (work (get-buffer-create "*dow-work*")))
      (unwind-protect
          (progn
            (switch-to-buffer landing)
            (zettel-workspace-simple)
            (select-window (get-buffer-window (zettel-workspace--ws-get "gui-ws" :input-buffer)))
            (delete-other-windows)
            (switch-to-buffer work)
            ;; The reconciler's repair, which a timer runs in a live Emacs.
            (zettel-workspace-window--ensure-layout)
            (should (= (zettel-workspace-test-panels--panel-window-count) 2))
            ;; Act
            (zettel-workspace-simple)
            ;; Assert
            (should (= (zettel-workspace-test-panels--panel-window-count) 0))
            (should (get-buffer-window work))
            (should-not (get-buffer-window landing)))
        (kill-buffer landing) (kill-buffer work)))))

(defun zettel-workspace-test-panels--ladder-trail (ws body)
  "Run BODY and return WS's open-progress phases as published, in order.
\"gone\" stands for the registry holding no entry."
  (let* ((trail nil)
         (hook (lambda ()
                (push (let ((entry (gethash ws zettel-workspace--open-progress)))
                        (if entry (format "%s" (plist-get entry :phase)) "gone"))
                      trail))))
    (let ((zettel-workspace-open-progress-change-functions (list hook)))
      (funcall body))
    (nreverse trail)))

(ert-deftest zettel-workspace-test-panels-the-open-ladder-opens-on-requested ()
  "`SPC o c' raises a ladder whose first published phase is :requested."
  ;; Arrange
  (zettel-workspace-test-panels--with-gui-workspace "gui-ws"
    ;; Act
    (let ((trail (zettel-workspace-test-panels--ladder-trail "gui-ws" #'zettel-workspace-simple)))
      ;; Assert
      (should (equal (car trail) ":requested")))))

(ert-deftest zettel-workspace-test-panels-the-open-ladder-rests-only-on-stages ()
  "Every phase the ladder passes before its end is a declared stage."
  ;; Arrange
  (zettel-workspace-test-panels--with-gui-workspace "gui-ws"
    ;; Act
    (let* ((trail (zettel-workspace-test-panels--ladder-trail "gui-ws" #'zettel-workspace-simple))
           (stages (mapcar (lambda (entry) (format "%s" (car entry)))
                           zettel-workspace--open-progress-stages)))
      ;; Assert
      (dolist (phase (butlast trail))
        (should (member phase stages))))))

(ert-deftest zettel-workspace-test-panels-the-open-ladder-ends-with-the-panel-up-and-no-terminal-phase ()
  "The ladder ends with the placeholder finished and the real panels on the frame."
  ;; Arrange
  (zettel-workspace-test-panels--with-gui-workspace "gui-ws"
    ;; Act
    (let ((trail (zettel-workspace-test-panels--ladder-trail "gui-ws" #'zettel-workspace-simple)))
      ;; Assert
      (should (equal (car (last trail)) "gone"))
      (dolist (phase trail)
        (should-not (member phase (mapcar (lambda (p) (format "%s" p))
                                          zettel-workspace--open-progress-terminal-phases))))
      (should (= (zettel-workspace-test-panels--panel-window-count) 2)))))

;;;; ---- A frontend buffer about to be shown in a second window ----
;; Instrumentation for "You can't share an xwidget (webkit2) among windows"
;; (2026-10-26): the record names who put the buffer in a second window.

(defmacro zettel-workspace-test-panels--with-second-window (name &rest body)
  "Run BODY with buffer NAME shown in the selected window and a split beside it.
Binds `buf', `first', `second' and `records', the INFO records made, newest
first."
  (declare (indent 1))
  `(save-window-excursion
     (delete-other-windows)
     (let* ((buf (get-buffer-create ,name))
            (first (selected-window))
            (second (split-window first))
            (records nil))
       (unwind-protect
           (progn
             (set-window-buffer first buf)
             (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                        (zettel-workspace-test--record-into records)))
               ,@body))
         (kill-buffer buf)))))

(ert-deftest zettel-workspace-test-panels-frontend-in-a-second-window-is-recorded ()
  "Showing a frontend buffer in a second window names the buffer, both windows and
the command."
  (zettel-workspace-test-panels--with-second-window "*agent-frontend-second-ws*"
    ;; Arrange: the windows as printed when the record is made, BEFORE the
    ;; second one shows the buffer (a window prints with its buffer).
    (let ((want (format "elisp.panels.frontend-second-window: buffer=*agent-frontend-second-ws* showing=%S target=%S command=zettel-workspace-test-switch"
                        (list first) second)))
      ;; Act
      (let ((this-command 'zettel-workspace-test-switch))
        (set-window-buffer second buf))
      ;; Assert
      (should (equal records (list want))))))

(ert-deftest zettel-workspace-test-panels-frontend-in-a-second-window-is-still-shown ()
  "The record changes nothing: the second window still shows the buffer."
  (zettel-workspace-test-panels--with-second-window "*agent-frontend-shown-ws*"
    ;; Act
    (set-window-buffer second buf)
    ;; Assert
    (should (eq (window-buffer second) buf))))

(ert-deftest zettel-workspace-test-panels-frontend-reshown-in-its-own-window-is-not-recorded ()
  "Showing a frontend buffer again in the one window already showing it records
nothing."
  (zettel-workspace-test-panels--with-second-window "*agent-frontend-same-ws*"
    ;; Act
    (set-window-buffer first buf)
    ;; Assert
    (should (null records))))

(ert-deftest zettel-workspace-test-panels-other-buffer-in-a-second-window-is-not-recorded ()
  "A buffer that holds no xwidget may be shown in any number of windows unrecorded."
  (zettel-workspace-test-panels--with-second-window " *test-not-a-frontend*"
    ;; Act
    (set-window-buffer second buf)
    ;; Assert
    (should (null records))))
