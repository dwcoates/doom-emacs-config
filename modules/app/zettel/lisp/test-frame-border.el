;;; test-frame-border.el --- Tests for the one owner of a frame's border -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for frame-border.el -- a frame's internal border wears the ground
;; while the frame shows panels, an orange title bar's pinned color
;; otherwise, and no color of its own when neither holds.  The cases run
;; against the batch session's own frame, which holds frame parameters and
;; per-frame faces like any other.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(defmacro zettel-workspace-test-frame-border--with-frame (&rest body)
  "Run BODY against the batch frame, bound as `frame', holding neither state.
`logs' collects every line the canonical log helper receives.  Both
states and the border's color are cleared afterwards, so no case leaks
into another."
  (declare (indent 0))
  `(let ((frame (selected-frame))
         (logs nil)
         (zettel-workspace-input-background "#121212"))
     (cl-letf (((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logs)))
       (unwind-protect
           (progn ,@body)
         (set-frame-parameter frame zettel-workspace--frame-border-panels nil)
         (set-frame-parameter frame zettel-workspace--frame-border-pinned nil)
         (set-face-attribute 'internal-border frame :background 'unspecified)))))

(defun zettel-workspace-test-frame-border--color (frame)
  "Return FRAME's internal border color."
  (face-attribute 'internal-border :background frame))

;;;; ---- The color the two states decide ----

(ert-deftest zettel-workspace-test-frame-border-panels-wear-the-ground ()
  "A frame showing panels wears the ground round its edge."
  (zettel-workspace-test-frame-border--with-frame
    ;; Act
    (zettel-workspace-frame-border-set-panels frame t)
    ;; Assert
    (should (equal (zettel-workspace-test-frame-border--color frame) "#121212"))))

(ert-deftest zettel-workspace-test-frame-border-pinned-color-without-panels ()
  "A frame showing no panels, its title bar orange, keeps the color pinned before."
  (zettel-workspace-test-frame-border--with-frame
    ;; Act
    (zettel-workspace-frame-border-set-pinned frame "#1d1f21")
    ;; Assert
    (should (equal (zettel-workspace-test-frame-border--color frame) "#1d1f21"))))

(ert-deftest zettel-workspace-test-frame-border-panels-win-over-a-pinned-color ()
  "A frame showing panels wears the ground even while its title bar is orange."
  (zettel-workspace-test-frame-border--with-frame
    ;; Arrange
    (zettel-workspace-frame-border-set-pinned frame "#1d1f21")
    ;; Act
    (zettel-workspace-frame-border-set-panels frame t)
    ;; Assert
    (should (equal (zettel-workspace-test-frame-border--color frame) "#121212"))))

(ert-deftest zettel-workspace-test-frame-border-neither-state-has-no-color ()
  "A frame holding neither state has no border color of its own."
  (zettel-workspace-test-frame-border--with-frame
    ;; Arrange
    (zettel-workspace-frame-border-set-panels frame t)
    ;; Act
    (zettel-workspace-frame-border-set-panels frame nil)
    ;; Assert
    (should (eq (zettel-workspace-test-frame-border--color frame) 'unspecified))))

;;;; ---- No order of writes leaves it wrong ----

(ert-deftest zettel-workspace-test-frame-border-focus-gain-keeps-the-ground ()
  "A focus gain clearing the pinned color leaves a frame showing panels on the
ground."
  (zettel-workspace-test-frame-border--with-frame
    ;; Arrange
    (zettel-workspace-frame-border-set-pinned frame "#1d1f21")
    (zettel-workspace-frame-border-set-panels frame t)
    ;; Act
    (zettel-workspace-frame-border-set-pinned frame nil)
    ;; Assert
    (should (equal (zettel-workspace-test-frame-border--color frame) "#121212"))))

(ert-deftest zettel-workspace-test-frame-border-panels-gone-return-the-pinned-color ()
  "Panels leaving a frame whose title bar is still orange return the pinned color."
  (zettel-workspace-test-frame-border--with-frame
    ;; Arrange
    (zettel-workspace-frame-border-set-panels frame t)
    (zettel-workspace-frame-border-set-pinned frame "#1d1f21")
    ;; Act
    (zettel-workspace-frame-border-set-panels frame nil)
    ;; Assert
    (should (equal (zettel-workspace-test-frame-border--color frame) "#1d1f21"))))

;;;; ---- Recording a state ----

(ert-deftest zettel-workspace-test-frame-border-set-panels-records-the-state ()
  "Whether the frame shows panels is recorded as t or nil."
  (zettel-workspace-test-frame-border--with-frame
    ;; Act
    (zettel-workspace-frame-border-set-panels frame 'some-window)
    ;; Assert
    (should (eq (frame-parameter frame zettel-workspace--frame-border-panels) t))))

(ert-deftest zettel-workspace-test-frame-border-unchanged-state-syncs-nothing ()
  "Recording the state a frame already holds sets no face and logs nothing."
  (zettel-workspace-test-frame-border--with-frame
    ;; Arrange
    (zettel-workspace-frame-border-set-panels frame t)
    (setq logs nil)
    ;; Act
    (zettel-workspace-frame-border-set-panels frame t)
    (zettel-workspace-frame-border-set-pinned frame nil)
    ;; Assert
    (should-not logs)))

(ert-deftest zettel-workspace-test-frame-border-sync-is-logged ()
  "A sync is recorded with the frame, the color and both states."
  (zettel-workspace-test-frame-border--with-frame
    ;; Act
    (zettel-workspace-frame-border-set-pinned frame "#1d1f21")
    ;; Assert
    (should (equal logs (list (format "elisp.frame-border.sync frame=%S color=\"#1d1f21\" panels=nil pinned=\"#1d1f21\""
                                      frame))))))

;;;; ---- A new ground, a theme, a reload ----

(ert-deftest zettel-workspace-test-frame-border-sync-all-follows-a-new-ground ()
  "Syncing every frame repaints a frame showing panels the current ground."
  (zettel-workspace-test-frame-border--with-frame
    ;; Arrange
    (zettel-workspace-frame-border-set-panels frame t)
    ;; Act
    (let ((zettel-workspace-input-background "#0a0a0a"))
      (zettel-workspace-frame-border-sync-all))
    ;; Assert
    (should (equal (zettel-workspace-test-frame-border--color frame) "#0a0a0a"))))

(ert-deftest zettel-workspace-test-frame-border-theme-load-restores-the-ground ()
  "A theme load that recalculated the border gives a frame showing panels the
ground back."
  (zettel-workspace-test-frame-border--with-frame
    ;; Arrange
    (zettel-workspace-frame-border-set-panels frame t)
    (set-face-attribute 'internal-border frame :background "#abcdef")
    ;; Act
    (zettel-workspace--frame-border-on-theme 'some-theme)
    ;; Assert
    (should (equal (zettel-workspace-test-frame-border--color frame) "#121212"))))

(ert-deftest zettel-workspace-test-frame-border-hooks-are-installed ()
  "Every frame is synced on a new ground and on a theme load."
  ;; Act + Assert
  (should (memq #'zettel-workspace-frame-border-sync-all zettel-workspace-input-background-painters))
  (should (memq #'zettel-workspace--frame-border-on-theme enable-theme-functions)))

(provide 'test-frame-border)
;;; test-frame-border.el ends here
