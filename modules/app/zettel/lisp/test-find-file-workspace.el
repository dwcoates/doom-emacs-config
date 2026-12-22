;;; test-find-file-workspace.el --- ERT tests for find-file-workspace.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for routing a visited file into the workspace owning its git root.
;;
;; Git is NEVER run here: root detection is injected through
;; `zettel-workspace-find-file-workspace-root-function', and the workspace open and
;; create verbs are injected the same way, so no test reaches the daemon, a
;; temp repository, or a real `git' process.  Window placement is asserted on
;; REAL Emacs windows in the batch frame.
;;
;; Run with:
;;   emacs -batch -Q -l ert -l test-find-file-workspace.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;; Declared special so this file byte-compiles standalone: every one of these
;; is defined by a production module `test-helpers.el' loads at RUN time, which
;; is after the compiler has already read the `let' bindings below.
(defvar persp-names-cache)
(defvar zettel-workspace-find-file-workspace-enabled)
(defvar zettel-workspace-find-file-workspace-root-function)
(defvar zettel-workspace-find-file-workspace-open-function)
(defvar zettel-workspace-find-file-workspace-create-function)
(defvar zettel-workspace--ffw-pending)
(defvar zettel-workspace--ffw-refused)
(defvar zettel-workspace-roster-update-functions)

(defun zettel-workspace-test--ffw-home-path (relative)
  "Return the canonical form of RELATIVE under the user's home directory."
  (zettel-workspace--path-canonical (expand-file-name relative "~")))

(defmacro zettel-workspace-test--ffw-with-file-buffer (var name &rest body)
  "Bind VAR to a live buffer visiting NAME under home, run BODY, then kill it."
  (declare (indent 2))
  `(let ((,var (generate-new-buffer " *zettel-workspace-ffw-file*")))
     (unwind-protect
         (progn
           (with-current-buffer ,var
             (setq buffer-file-name (expand-file-name ,name "~")))
           ,@body)
       (with-current-buffer ,var (set-buffer-modified-p nil))
       (kill-buffer ,var))))

(defmacro zettel-workspace-test--ffw-with-one-window (&rest body)
  "Run BODY with a single-window frame layout, restoring the layout after."
  (declare (indent 0))
  `(let ((conf (current-window-configuration)))
     (unwind-protect
         (progn (delete-other-windows) ,@body)
       (set-window-configuration conf))))

;;;; ---- Root detection ----

(ert-deftest zettel-workspace-test-ffw-root-for-file-returns-the-injected-root ()
  "A git root under home is the root the file routes to."
  (zettel-workspace-test--with-clean-state
    (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
           (zettel-workspace-find-file-workspace-root-function (lambda (_dir) root)))
      (should (equal (zettel-workspace--ffw-root-for-file
                      (expand-file-name "ffw-repo/a.el" "~"))
                     root)))))

(ert-deftest zettel-workspace-test-ffw-root-for-file-nil-when-no-root ()
  "A file with no git root is not routed."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-find-file-workspace-root-function (lambda (_dir) nil)))
      (should-not (zettel-workspace--ffw-root-for-file
                   (expand-file-name "ffw-repo/a.el" "~"))))))

(ert-deftest zettel-workspace-test-ffw-root-for-file-nil-when-root-outside-home ()
  "A git root outside the user's home is not routed."
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-find-file-workspace-root-function
           (lambda (_dir) "/opt/ffw-elsewhere")))
      (should-not (zettel-workspace--ffw-root-for-file "/opt/ffw-elsewhere/a.el")))))

(ert-deftest zettel-workspace-test-ffw-under-home-p-accepts-home-itself ()
  "Home is at-or-below home, so home itself routes."
  (should (zettel-workspace--ffw-under-home-p (zettel-workspace--path-canonical "~"))))

(ert-deftest zettel-workspace-test-ffw-under-home-p-rejects-a-sibling-prefix ()
  "A path that merely shares home's string prefix is outside home."
  (should-not (zettel-workspace--ffw-under-home-p
               (concat (zettel-workspace--path-canonical "~") "-not-mine"))))

;;;; ---- Window selection ----

(ert-deftest zettel-workspace-test-ffw-candidate-windows-excludes-panel-windows ()
  "A window showing an zettel panel is never a placement candidate."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-one-window
      (let ((panel (window-buffer (selected-window))))
        (cl-letf (((symbol-function 'zettel-workspace--agent-panel-buffer-p)
                   (lambda (&optional buf) (eq buf panel))))
          (should-not (zettel-workspace--ffw-candidate-windows)))))))

(ert-deftest zettel-workspace-test-ffw-candidate-windows-keeps-an-ordinary-window ()
  "A window showing an ordinary buffer is a placement candidate."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-one-window
      (cl-letf (((symbol-function 'zettel-workspace--agent-panel-buffer-p)
                 (lambda (&optional _buf) nil)))
        (should (equal (zettel-workspace--ffw-candidate-windows)
                       (list (selected-window))))))))

(ert-deftest zettel-workspace-test-ffw-largest-window-picks-the-biggest ()
  "The larger of two real windows wins."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-one-window
      (let* ((big (selected-window))
             (small (split-window big -5 'below))
             (chosen (zettel-workspace--ffw-largest-window (list small big))))
        (should (eq chosen big))))))

(ert-deftest zettel-workspace-test-ffw-largest-window-nil-for-no-windows ()
  "No candidates, no window."
  (should-not (zettel-workspace--ffw-largest-window nil)))

;;;; ---- Placement ----

(ert-deftest zettel-workspace-test-ffw-place-uses-the-largest-non-panel-window ()
  "The file lands in the largest window that is not an zettel panel."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-one-window
      (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
        (let* ((big (selected-window))
               (small (split-window big -5 'below))
               (panel (generate-new-buffer " *zettel-workspace-ffw-panel*")))
          (unwind-protect
              (progn
                (set-window-buffer small panel)
                (cl-letf (((symbol-function 'zettel-workspace--agent-panel-buffer-p)
                           (lambda (&optional b) (eq b panel))))
                  (should (eq (zettel-workspace--ffw-place buf) big))
                  (should (eq (window-buffer big) buf))))
            (kill-buffer panel)))))))

(ert-deftest zettel-workspace-test-ffw-place-splits-left-when-only-panels ()
  "With nothing but panels, the file takes the LEFT half and panels the right."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-one-window
      (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
        (let* ((panel-win (selected-window))
               (panel (window-buffer panel-win)))
          (cl-letf (((symbol-function 'zettel-workspace--agent-panel-buffer-p)
                     (lambda (&optional b) (eq b panel))))
            (let ((win (zettel-workspace--ffw-place buf)))
              (should (eq (window-buffer win) buf))
              (should (< (window-left-column win)
                         (window-left-column panel-win))))))))))

;;;; ---- Routing ----

(ert-deftest zettel-workspace-test-ffw-route-switches-to-an-open-workspace ()
  "An OPEN workspace owning the root is switched to and the file placed."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-one-window
      (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
        (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
               (zettel-workspace-find-file-workspace-root-function (lambda (_dir) root))
               (persp-names-cache '("ffw-ws"))
               (switched nil))
          (zettel-workspace--ws-put "ffw-ws" :project-dir root)
          (cl-letf (((symbol-function 'zettel-workspace--ws-switch)
                     (lambda (ws &rest _) (setq switched ws)))
                    ((symbol-function 'zettel-workspace--ws-current-name)
                     (lambda () "other"))
                    ((symbol-function 'zettel-workspace--agent-panel-buffer-p)
                     (lambda (&optional _b) nil)))
            (should (zettel-workspace--ffw-route buf))
            (should (equal switched "ffw-ws"))))))))

(ert-deftest zettel-workspace-test-ffw-route-opens-a-closed-workspace ()
  "A workspace that exists but is not open is asked to open first."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
      (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
             (zettel-workspace-find-file-workspace-root-function (lambda (_dir) root))
             (persp-names-cache nil)
             (zettel-workspace--ffw-pending (make-hash-table :test 'equal))
             (opened nil)
             (zettel-workspace-find-file-workspace-open-function
              (lambda (ws) (setq opened ws))))
        (zettel-workspace--ws-put "ffw-ws" :project-dir root)
        (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "other")))
          (zettel-workspace--ffw-route buf)
          (should (equal opened "ffw-ws")))))))

(ert-deftest zettel-workspace-test-ffw-route-creates-a-missing-workspace ()
  "No workspace owns the root, so one is created for it."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
      (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
             (zettel-workspace-find-file-workspace-root-function (lambda (_dir) root))
             (persp-names-cache nil)
             (zettel-workspace--ffw-pending (make-hash-table :test 'equal))
             (created nil)
             (zettel-workspace-find-file-workspace-create-function
              (lambda (dir) (setq created dir))))
        (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "other")))
          (zettel-workspace--ffw-route buf)
          (should (equal created root)))))))

(ert-deftest zettel-workspace-test-ffw-route-does-nothing-when-already-here ()
  "The file already current in its own workspace is left exactly alone."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
      (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
             (zettel-workspace-find-file-workspace-root-function (lambda (_dir) root))
             (persp-names-cache '("ffw-ws"))
             (switched nil))
        (zettel-workspace--ws-put "ffw-ws" :project-dir root)
        (with-current-buffer buf
          (cl-letf (((symbol-function 'zettel-workspace--ws-current-name)
                     (lambda () "ffw-ws"))
                    ((symbol-function 'zettel-workspace--ws-switch)
                     (lambda (ws &rest _) (setq switched ws))))
            (should-not (zettel-workspace--ffw-route buf))
            (should-not switched)))))))

(ert-deftest zettel-workspace-test-ffw-route-nil-for-a-file-with-no-root ()
  "A file with no git root is not routed at all."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
      (let ((zettel-workspace-find-file-workspace-root-function (lambda (_dir) nil)))
        (should-not (zettel-workspace--ffw-route buf))))))

(ert-deftest zettel-workspace-test-ffw-switch-and-place-nil-for-a-closed-workspace ()
  "A workspace whose tab never opened yields no placement."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
      (let ((persp-names-cache nil))
        (zettel-workspace--ws-put "ffw-ws" :project-dir "/tmp/ffw")
        (should-not (zettel-workspace--ffw-switch-and-place "ffw-ws" buf))))))

;;;; ---- The display advice ----

(ert-deftest zettel-workspace-test-ffw-advice-routes-a-file-buffer ()
  "A routed display answers with the buffer and never calls the primitive."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
      (let ((orig-calls 0))
        (cl-letf (((symbol-function 'zettel-workspace--ffw-route) (lambda (_b) 'placed)))
          (should (eq (zettel-workspace--ffw-display-advice
                       (lambda (&rest _) (cl-incf orig-calls)) buf)
                      buf))
          (should (= orig-calls 0)))))))

(ert-deftest zettel-workspace-test-ffw-advice-falls-through-when-routing-declines ()
  "An unrouted display falls through to the original primitive."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
      (let ((orig-calls 0))
        (cl-letf (((symbol-function 'zettel-workspace--ffw-route) (lambda (_b) nil)))
          (zettel-workspace--ffw-display-advice
           (lambda (&rest _) (cl-incf orig-calls)) buf)
          (should (= orig-calls 1)))))))

(ert-deftest zettel-workspace-test-ffw-advice-falls-through-when-disabled ()
  "The defcustom off means the primitive behaves exactly as it does unadvised."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
      (let ((orig-calls 0)
            (zettel-workspace-find-file-workspace-enabled nil))
        (cl-letf (((symbol-function 'zettel-workspace--ffw-route)
                   (lambda (_b) (error "routing must not run when disabled"))))
          (zettel-workspace--ffw-display-advice
           (lambda (&rest _) (cl-incf orig-calls)) buf)
          (should (= orig-calls 1)))))))

(ert-deftest zettel-workspace-test-ffw-advice-is-non-recursive ()
  "The display the routing itself performs must not re-enter the routing."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
      (let ((route-calls 0)
            (orig-calls 0))
        (cl-letf (((symbol-function 'zettel-workspace--ffw-route)
                   (lambda (b)
                     (cl-incf route-calls)
                     ;; The placement re-enters the advised primitive.
                     (zettel-workspace--ffw-display-advice
                      (lambda (&rest _) (cl-incf orig-calls)) b)
                     'placed)))
          (zettel-workspace--ffw-display-advice (lambda (&rest _) nil) buf)
          (should (= route-calls 1))
          (should (= orig-calls 1)))))))

(ert-deftest zettel-workspace-test-ffw-advice-ignores-a-non-file-buffer ()
  "A buffer visiting no file is never routed."
  (zettel-workspace-test--with-clean-state
    (let ((plain (generate-new-buffer " *zettel-workspace-ffw-plain*"))
          (orig-calls 0))
      (unwind-protect
          (cl-letf (((symbol-function 'zettel-workspace--ffw-route)
                     (lambda (_b) (error "a non-file buffer must not route"))))
            (zettel-workspace--ffw-display-advice
             (lambda (&rest _) (cl-incf orig-calls)) plain)
            (should (= orig-calls 1)))
        (kill-buffer plain)))))

(ert-deftest zettel-workspace-test-ffw-target-buffer-resolves-a-buffer-name ()
  "A string naming a live file buffer resolves to that buffer."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
      (should (eq (zettel-workspace--ffw-target-buffer (buffer-name buf)) buf)))))

(ert-deftest zettel-workspace-test-ffw-target-buffer-nil-for-a-filename-string ()
  "A filename handed to a display primitive names no buffer and is not routed."
  (zettel-workspace-test--with-clean-state
    (should-not (zettel-workspace--ffw-target-buffer "~/no-such-zettel-buffer.el"))))

;;;; ---- Pending placements ----

(defmacro zettel-workspace-test--ffw-with-pending (&rest body)
  "Run BODY with an EMPTY pending-placement table of its own."
  (declare (indent 0))
  `(let ((zettel-workspace--ffw-pending (make-hash-table :test 'equal))
         (zettel-workspace--ffw-refused (make-hash-table :test 'equal)))
     ,@body))

(ert-deftest zettel-workspace-test-ffw-pending-fires-when-the-tab-arrives ()
  "A held file is placed by the roster push that opens its workspace's tab."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-pending
      (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
        (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
               (placed nil))
          (zettel-workspace--ffw-pending-register root buf)
          ;; The tab arrives: the workspace is registered at the root and open.
          (zettel-workspace--ws-put "ffw-ws" :project-dir root)
          (let ((persp-names-cache '("ffw-ws")))
            (cl-letf (((symbol-function 'zettel-workspace--ws-switch) (lambda (_ws &rest _) nil))
                      ((symbol-function 'zettel-workspace--ffw-place)
                       (lambda (b) (setq placed b))))
              (zettel-workspace--ffw-pending-fire)))
          (should (eq placed buf))
          (should (zerop (hash-table-count zettel-workspace--ffw-pending))))))))

(ert-deftest zettel-workspace-test-ffw-pending-fire-switches-as-an-automatic-switch ()
  "The tab's arrival moves the frame on Emacs's account, never the user's.
Counted as the user's switch, it withdrew the landing the same visit's
register asked for."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-pending
      (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
        (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
               (automatic nil))
          ;; Arrange
          (zettel-workspace--ffw-pending-register root buf)
          (zettel-workspace--ws-put "ffw-ws" :project-dir root)
          (let ((persp-names-cache '("ffw-ws")))
            (cl-letf (((symbol-function 'zettel-workspace--ws-switch)
                       (lambda (_ws &rest _) (setq automatic zettel-workspace-host-automatic-switch)))
                      ((symbol-function 'zettel-workspace--ffw-place) #'ignore))
              ;; Act
              (zettel-workspace--ffw-pending-fire)))
          ;; Assert
          (should automatic))))))

(ert-deftest zettel-workspace-test-ffw-pending-latest-wins-for-one-root ()
  "A second visit into a still-waiting root replaces the first file."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-pending
      (zettel-workspace-test--ffw-with-file-buffer first "ffw-repo/a.el"
        (zettel-workspace-test--ffw-with-file-buffer second "ffw-repo/b.el"
          (let ((root (zettel-workspace-test--ffw-home-path "ffw-repo")))
            (zettel-workspace--ffw-pending-register root first)
            (zettel-workspace--ffw-pending-register root second)
            (should (= (hash-table-count zettel-workspace--ffw-pending) 1))
            (should (eq (gethash root zettel-workspace--ffw-pending) second))))))))

(ert-deftest zettel-workspace-test-ffw-pending-dropped-when-the-verb-refuses ()
  "A refused open verb drops the pending entry and falls back to ordinary display."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-pending
      (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
        (let ((root (zettel-workspace-test--ffw-home-path "ffw-repo")))
          (should-not (zettel-workspace--ffw-acquire
                       root buf (lambda () (error "daemon refused"))))
          (should (zerop (hash-table-count zettel-workspace--ffw-pending))))))))

(ert-deftest zettel-workspace-test-ffw-pending-holds-the-display-until-arrival ()
  "A verb that returns before the tab exists HOLDS the display rather than losing
it."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-pending
      (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
        (let ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
              (persp-names-cache nil))
          (should (eq (zettel-workspace--ffw-acquire root buf #'ignore) 'pending))
          (should (eq (gethash root zettel-workspace--ffw-pending) buf)))))))

(ert-deftest zettel-workspace-test-ffw-pending-ignores-another-roots-arrival ()
  "A tab arriving for a DIFFERENT root leaves this root's placement pending."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-pending
      (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
        (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
               (other (zettel-workspace-test--ffw-home-path "ffw-other"))
               (placed nil))
          (zettel-workspace--ffw-pending-register root buf)
          (zettel-workspace--ws-put "other-ws" :project-dir other)
          (let ((persp-names-cache '("other-ws")))
            (cl-letf (((symbol-function 'zettel-workspace--ffw-place)
                       (lambda (b) (setq placed b))))
              (zettel-workspace--ffw-pending-fire)))
          (should-not placed)
          (should (eq (gethash root zettel-workspace--ffw-pending) buf)))))))

(ert-deftest zettel-workspace-test-ffw-pending-not-registered-when-disabled ()
  "Routing off means no pending placement is ever taken."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-pending
      (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
        (let ((zettel-workspace-find-file-workspace-enabled nil)
              (zettel-workspace-find-file-workspace-root-function
               (lambda (_dir) (zettel-workspace-test--ffw-home-path "ffw-repo")))
              (orig-calls 0))
          (zettel-workspace--ffw-display-advice
           (lambda (&rest _) (cl-incf orig-calls)) buf)
          (should (= orig-calls 1))
          (should (zerop (hash-table-count zettel-workspace--ffw-pending))))))))

(ert-deftest zettel-workspace-test-ffw-pending-drops-a-dead-buffer ()
  "A held buffer the user killed is dropped rather than placed."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-pending
      (let ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
            (dead (generate-new-buffer " *zettel-workspace-ffw-dead*")))
        (zettel-workspace--ffw-pending-register root dead)
        (kill-buffer dead)
        (zettel-workspace--ffw-pending-fire)
        (should (zerop (hash-table-count zettel-workspace--ffw-pending)))))))

(ert-deftest zettel-workspace-test-ffw-pending-fire-is-on-the-roster-hook ()
  "The arrival point is the roster's post-reconcile hook, not a timer."
  (should (memq 'zettel-workspace--ffw-pending-fire zettel-workspace-roster-update-functions)))

;;;; ---- The refused-root guard ----

(ert-deftest zettel-workspace-test-ffw-acquire-records-the-refused-root ()
  "A verb that signals records its root, so the failure is remembered."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-pending
      (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
        (let ((root (zettel-workspace-test--ffw-home-path "ffw-repo")))
          (zettel-workspace--ffw-acquire root buf (lambda () (error "daemon refused")))
          (should (zettel-workspace--ffw-refused-p root)))))))

(ert-deftest zettel-workspace-test-ffw-route-does-not-retry-a-refused-root ()
  "The acquisition verb is NOT re-sent for a root that already refused.
This is the guard against the unbounded retry loop: acquiring re-enters
the display step, so a failing acquisition would otherwise re-attempt
itself forever and wedge Emacs."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-pending
      (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
        (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
               (zettel-workspace-find-file-workspace-root-function (lambda (_dir) root))
               (persp-names-cache nil)
               (calls 0)
               (zettel-workspace-find-file-workspace-create-function
                (lambda (_dir) (cl-incf calls) (error "daemon refused"))))
          (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "other")))
            (should-not (zettel-workspace--ffw-route buf))
            (should-not (zettel-workspace--ffw-route buf)))
          (should (= calls 1)))))))

(ert-deftest zettel-workspace-test-ffw-refused-root-falls-through-to-ordinary-display ()
  "A refused root answers nil, so the caller displays the file itself."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-pending
      (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
        (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
               (zettel-workspace-find-file-workspace-root-function (lambda (_dir) root))
               (persp-names-cache nil))
          (zettel-workspace--ffw-refused-record root)
          (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "other")))
            (should-not (zettel-workspace--ffw-route buf))))))))

(ert-deftest zettel-workspace-test-ffw-refusal-cleared-when-the-workspace-opens ()
  "A refused root routes again once its workspace's tab actually arrives."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-pending
      (let ((root (zettel-workspace-test--ffw-home-path "ffw-repo")))
        (zettel-workspace--ffw-refused-record root)
        (zettel-workspace--ws-put "ffw-ws" :project-dir root)
        (let ((persp-names-cache '("ffw-ws")))
          (zettel-workspace--ffw-pending-fire))
        (should-not (zettel-workspace--ffw-refused-p root))))))

(ert-deftest zettel-workspace-test-ffw-refusal-survives-a-push-that-does-not-open-it ()
  "A roster push that does NOT open the root's workspace keeps the refusal."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-pending
      (let ((root (zettel-workspace-test--ffw-home-path "ffw-repo")))
        (zettel-workspace--ffw-refused-record root)
        (let ((persp-names-cache nil))
          (zettel-workspace--ffw-pending-fire))
        (should (zettel-workspace--ffw-refused-p root))))))

(ert-deftest zettel-workspace-test-ffw-reset-clears-pending-and-refusals ()
  "The manual reset forgets both tables."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--ffw-with-pending
      (zettel-workspace-test--ffw-with-file-buffer buf "ffw-repo/a.el"
        (let ((root (zettel-workspace-test--ffw-home-path "ffw-repo")))
          (zettel-workspace--ffw-pending-register root buf)
          (zettel-workspace--ffw-refused-record root)
          (zettel-workspace-find-file-workspace-reset)
          (should (zerop (hash-table-count zettel-workspace--ffw-pending)))
          (should (zerop (hash-table-count zettel-workspace--ffw-refused))))))))

;;;; ---- A visit through the real display advice ----

(defmacro zettel-workspace-test--ffw-with-visit (var name &rest body)
  "Run BODY with VAR a file buffer for NAME under home on a one-window frame.
Every table the routing keeps is fresh, and the frame's windows return after."
  (declare (indent 2))
  `(zettel-workspace-test--with-clean-state
     (zettel-workspace-test--ffw-with-pending
       (zettel-workspace-test--ffw-with-file-buffer ,var ,name
         (zettel-workspace-test--ffw-with-one-window
           ,@body)))))

(ert-deftest zettel-workspace-test-ffw-a-visit-whose-create-is-refused-records-one-refusal ()
  "A root no workspace owns, whose create verb refuses, is recorded as refused."
  ;; Arrange
  (zettel-workspace-test--ffw-with-visit buf "ffw-repo/orphan.txt"
    (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
           (zettel-workspace-find-file-workspace-root-function (lambda (_dir) root))
           (zettel-workspace-find-file-workspace-create-function
            (lambda (_root) (error "the workspace could not be created")))
           (persp-names-cache nil))
      ;; Act
      (switch-to-buffer buf)
      ;; Assert
      (should (equal (hash-table-keys zettel-workspace--ffw-refused) (list root))))))

(ert-deftest zettel-workspace-test-ffw-a-refused-visit-still-displays-the-file ()
  "The file is never lost: a refused routing falls through to ordinary display."
  ;; Arrange
  (zettel-workspace-test--ffw-with-visit buf "ffw-repo/orphan.txt"
    (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
           (zettel-workspace-find-file-workspace-root-function (lambda (_dir) root))
           (zettel-workspace-find-file-workspace-create-function
            (lambda (_root) (error "the workspace could not be created")))
           (persp-names-cache nil))
      ;; Act
      (switch-to-buffer buf)
      ;; Assert
      (should (get-buffer-window buf t)))))

(ert-deftest zettel-workspace-test-ffw-a-refused-visit-lands-in-an-ordinary-window ()
  "The fallen-through file's window is not a side window."
  ;; Arrange
  (zettel-workspace-test--ffw-with-visit buf "ffw-repo/orphan.txt"
    (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
           (zettel-workspace-find-file-workspace-root-function (lambda (_dir) root))
           (zettel-workspace-find-file-workspace-create-function
            (lambda (_root) (error "the workspace could not be created")))
           (persp-names-cache nil))
      ;; Act
      (switch-to-buffer buf)
      ;; Assert
      (should-not (window-parameter (get-buffer-window buf t) 'window-side)))))

(ert-deftest zettel-workspace-test-ffw-a-refused-visit-warns-with-the-root-and-the-cause ()
  "The refusal is logged at the warning rung, naming the root and the verb's error."
  ;; Arrange
  (zettel-workspace-test--ffw-with-visit buf "ffw-repo/orphan.txt"
    (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
           (zettel-workspace-find-file-workspace-root-function (lambda (_dir) root))
           (zettel-workspace-find-file-workspace-create-function
            (lambda (_root) (error "the workspace could not be created")))
           (persp-names-cache nil)
           (warnings nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warnings)))
        ;; Act
        (switch-to-buffer buf)
        ;; Assert
        (should (cl-some (lambda (line)
                           (and (string-match-p "verb refused" line)
                                (string-match-p (regexp-quote root) line)
                                (string-match-p "could not be created" line)))
                         warnings))))))

(ert-deftest zettel-workspace-test-ffw-a-visit-whose-tab-is-missing-holds-one-placement ()
  "A create verb that answers but opens no tab leaves the placement held, not
refused."
  ;; Arrange
  (zettel-workspace-test--ffw-with-visit buf "ffw-repo/later.txt"
    (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
           (zettel-workspace-find-file-workspace-root-function (lambda (_dir) root))
           (zettel-workspace-find-file-workspace-create-function (lambda (_root) nil))
           (persp-names-cache nil))
      ;; Act
      (switch-to-buffer buf)
      ;; Assert
      (should (equal (hash-table-keys zettel-workspace--ffw-pending) (list root)))
      (should (zerop (hash-table-count zettel-workspace--ffw-refused))))))

(ert-deftest zettel-workspace-test-ffw-a-held-placement-shows-the-file-nowhere-meanwhile ()
  "The held file is deliberately displayed in no window until its tab arrives."
  ;; Arrange
  (zettel-workspace-test--ffw-with-visit buf "ffw-repo/later.txt"
    (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
           (zettel-workspace-find-file-workspace-root-function (lambda (_dir) root))
           (zettel-workspace-find-file-workspace-create-function (lambda (_root) nil))
           (persp-names-cache nil))
      ;; Act
      (switch-to-buffer buf)
      ;; Assert
      (should-not (get-buffer-window buf t)))))

(ert-deftest zettel-workspace-test-ffw-the-roster-push-that-opens-the-tab-drains-the-placement ()
  "A roster reconcile that brings the tab drains the held placement and shows the
file."
  ;; Arrange
  (zettel-workspace-test--ffw-with-visit buf "ffw-repo/later.txt"
    (let* ((root (zettel-workspace-test--ffw-home-path "ffw-repo"))
           (zettel-workspace-find-file-workspace-root-function (lambda (_dir) root))
           (zettel-workspace-find-file-workspace-create-function (lambda (_root) nil))
           (persp-names-cache nil))
      (switch-to-buffer buf)
      (zettel-workspace--ws-put "ffw-ws" :project-dir root)
      (setq persp-names-cache '("ffw-ws"))
      ;; Act
      (cl-letf (((symbol-function 'zettel-workspace--ws-switch) (lambda (_ws &rest _) nil)))
        (run-hook-with-args 'zettel-workspace-roster-update-functions nil))
      ;; Assert
      (should (zerop (hash-table-count zettel-workspace--ffw-pending)))
      (should (get-buffer-window buf t)))))

(provide 'test-find-file-workspace)

;;; test-find-file-workspace.el ends here
