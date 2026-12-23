;;; test-titlebar.el --- Tests for Zettel's unfocused title bar -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for titlebar.el -- the title bar of every Emacs window turns orange
;; while Emacs is unfocused, and back to the theme's color on a focus gain.
;; The paint runs against the batch session's own frame, which holds frame
;; parameters and per-frame faces like any other; only which frames count
;; and whether Emacs is focused are stubbed.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(defmacro zettel-workspace-test-titlebar--with-frame (focused &rest body)
  "Run BODY against the batch frame, bound as `frame', with Emacs FOCUSED.
`logs' collects every line the canonical log helper receives.  The
frame\='s paint is undone afterwards, so no case leaks into another."
  (declare (indent 1))
  `(let ((frame (selected-frame))
         (logs nil))
     (cl-letf (((symbol-function 'zettel-workspace--titlebar-frames) (lambda () (list frame)))
               ((symbol-function 'zettel-workspace--emacs-focused-p) (lambda (&optional _ws) ,focused))
               ((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logs)))
       (unwind-protect
           (progn ,@body)
         (zettel-workspace--titlebar-unpaint frame)))))

;;;; ---- An unfocused Emacs ----

(ert-deftest zettel-workspace-test-titlebar-unfocused-turns-the-frame-orange ()
  "An unfocused Emacs sets the frame='s background, which the title bar shows,
orange."
  (zettel-workspace-test-titlebar--with-frame nil
    ;; Act
    (zettel-workspace-titlebar-sync)
    ;; Assert
    (should (equal (frame-parameter frame 'background-color) zettel-workspace-titlebar-unfocused-color))))

(ert-deftest zettel-workspace-test-titlebar-unfocused-keeps-the-border-its-color ()
  "The internal border is pinned to the frame\='s color from before the paint."
  (zettel-workspace-test-titlebar--with-frame nil
    ;; Arrange
    (let ((before (face-background 'default frame)))
      ;; Act
      (zettel-workspace-titlebar-sync)
      ;; Assert
      (should (equal (face-attribute 'internal-border :background frame) before)))))

(ert-deftest zettel-workspace-test-titlebar-unfocused-keeps-the-frames-background-mode ()
  "The orange, a light color, leaves the frame in the mode it was in."
  (zettel-workspace-test-titlebar--with-frame nil
    ;; Arrange
    (let ((before (frame-parameter frame 'background-mode)))
      ;; Act
      (zettel-workspace-titlebar-sync)
      ;; Assert
      (should (eq before 'dark))
      (should (eq (frame-parameter frame 'background-mode) before)))))

(ert-deftest zettel-workspace-test-titlebar-unfocused-keeps-a-moded-face-its-color ()
  "A face with light and dark specs keeps its dark color while painted."
  (zettel-workspace-test-titlebar--with-frame nil
    ;; Arrange
    (face-spec-set 'zettel-workspace-test-titlebar--moded
                   '((((background dark)) :foreground "#00ff00")
                     (((background light)) :foreground "#ff0000")))
    ;; Act
    (zettel-workspace-titlebar-sync)
    ;; Assert
    (should (equal (face-foreground 'zettel-workspace-test-titlebar--moded frame) "#00ff00"))))

(ert-deftest zettel-workspace-test-titlebar-unfocused-marks-the-frame-painted ()
  "A painted frame says so in its frame parameter."
  (zettel-workspace-test-titlebar--with-frame nil
    ;; Act
    (zettel-workspace-titlebar-sync)
    ;; Assert
    (should (frame-parameter frame zettel-workspace--titlebar-painted))))

(ert-deftest zettel-workspace-test-titlebar-a-second-unfocused-sync-keeps-the-first-border ()
  "Painting a painted frame again leaves its border on the color from before the
first paint."
  (zettel-workspace-test-titlebar--with-frame nil
    ;; Arrange
    (let ((before (face-background 'default frame)))
      (zettel-workspace-titlebar-sync)
      ;; Act
      (zettel-workspace-titlebar-sync)
      ;; Assert
      (should (equal (face-attribute 'internal-border :background frame) before)))))

(ert-deftest zettel-workspace-test-titlebar-paint-is-logged ()
  "A paint records the frame, its color from before and the orange."
  (zettel-workspace-test-titlebar--with-frame nil
    ;; Arrange
    (let ((before (face-background 'default frame)))
      ;; Act
      (zettel-workspace-titlebar-sync)
      ;; Assert
      (should (member (format "elisp.titlebar.paint frame=%S background=%s color=%s"
                              frame before zettel-workspace-titlebar-unfocused-color)
                      logs)))))

(ert-deftest zettel-workspace-test-titlebar-sync-is-logged ()
  "Every sync records the focus it read and how many frames it painted for."
  (zettel-workspace-test-titlebar--with-frame nil
    ;; Act
    (zettel-workspace-titlebar-sync)
    ;; Assert
    (should (member "elisp.titlebar.sync focused=nil frames=1" logs))))

;;;; ---- A focused Emacs ----

(ert-deftest zettel-workspace-test-titlebar-focus-gain-returns-the-theme-color ()
  "A focus gain recalculates the frame\='s background from the theme."
  (zettel-workspace-test-titlebar--with-frame nil
    ;; Arrange
    (let ((before (frame-parameter frame 'background-color)))
      (zettel-workspace-titlebar-sync)
      ;; Act
      (cl-letf (((symbol-function 'zettel-workspace--emacs-focused-p) (lambda (&optional _ws) t)))
        (zettel-workspace-titlebar-sync))
      ;; Assert
      (should (equal (frame-parameter frame 'background-color) before)))))

(ert-deftest zettel-workspace-test-titlebar-focus-gain-unpins-the-border ()
  "A focus gain leaves the internal border unspecified again."
  (zettel-workspace-test-titlebar--with-frame nil
    ;; Arrange
    (zettel-workspace-titlebar-sync)
    ;; Act
    (cl-letf (((symbol-function 'zettel-workspace--emacs-focused-p) (lambda (&optional _ws) t)))
      (zettel-workspace-titlebar-sync))
    ;; Assert
    (should (eq (face-attribute 'internal-border :background frame) 'unspecified))))

(ert-deftest zettel-workspace-test-titlebar-focus-gain-clears-the-mark ()
  "An unpainted frame no longer says it is painted."
  (zettel-workspace-test-titlebar--with-frame nil
    ;; Arrange
    (zettel-workspace-titlebar-sync)
    ;; Act
    (cl-letf (((symbol-function 'zettel-workspace--emacs-focused-p) (lambda (&optional _ws) t)))
      (zettel-workspace-titlebar-sync))
    ;; Assert
    (should-not (frame-parameter frame zettel-workspace--titlebar-painted))))

(ert-deftest zettel-workspace-test-titlebar-focus-gain-is-logged ()
  "An unpaint records the frame."
  (zettel-workspace-test-titlebar--with-frame nil
    ;; Arrange
    (zettel-workspace-titlebar-sync)
    ;; Act
    (cl-letf (((symbol-function 'zettel-workspace--emacs-focused-p) (lambda (&optional _ws) t)))
      (zettel-workspace-titlebar-sync))
    ;; Assert
    (should (member (format "elisp.titlebar.unpaint frame=%S" frame) logs))))

(ert-deftest zettel-workspace-test-titlebar-focused-leaves-an-unpainted-frame-alone ()
  "A focused sync of a frame never painted recalculates nothing."
  (zettel-workspace-test-titlebar--with-frame t
    ;; Arrange
    (let ((recalculated nil))
      (cl-letf (((symbol-function 'face-spec-recalc) (lambda (&rest args) (push args recalculated))))
        ;; Act
        (zettel-workspace-titlebar-sync))
      ;; Assert
      (should (null recalculated)))))

(ert-deftest zettel-workspace-test-titlebar-unknown-focus-counts-as-focused ()
  "A focus `zettel-workspace--emacs-focused-p' reports as `unknown' paints nothing."
  (zettel-workspace-test-titlebar--with-frame 'unknown
    ;; Act
    (zettel-workspace-titlebar-sync)
    ;; Assert
    (should-not (frame-parameter frame zettel-workspace--titlebar-painted))))

;;;; ---- A theme load ----

(ert-deftest zettel-workspace-test-titlebar-theme-load-repins-the-border-to-the-new-theme ()
  "A theme loaded while unfocused leaves the border on the new theme\='s color."
  (zettel-workspace-test-titlebar--with-frame nil
    ;; Arrange
    (zettel-workspace-titlebar-sync)
    (let ((recalc (symbol-function 'face-spec-recalc)))
      (cl-letf (((symbol-function 'face-spec-recalc)
                 (lambda (face frame)
                   (funcall recalc face frame)
                   ;; The new theme's default background.
                   (set-frame-parameter frame 'background-color "#222222"))))
        ;; Act
        (zettel-workspace--titlebar-on-theme 'new-theme)))
    ;; Assert
    (should (equal (face-attribute 'internal-border :background frame) "#222222"))))

(ert-deftest zettel-workspace-test-titlebar-theme-load-keeps-the-frame-orange ()
  "A theme loaded while unfocused leaves the title bar orange."
  (zettel-workspace-test-titlebar--with-frame nil
    ;; Arrange
    (zettel-workspace-titlebar-sync)
    ;; Act
    (zettel-workspace--titlebar-on-theme 'new-theme)
    ;; Assert
    (should (equal (frame-parameter frame 'background-color) zettel-workspace-titlebar-unfocused-color))))

;;;; ---- Which frames ----

(ert-deftest zettel-workspace-test-titlebar-frames-are-top-level-macos-frames ()
  "Only a top-level macOS frame has a title bar Emacs can color."
  ;; Arrange
  (let ((kinds '((top . ns) (child . ns) (tty . t) (x . x)))
        (parents '((child . top))))
    (cl-letf (((symbol-function 'frame-list) (lambda () (mapcar #'car kinds)))
              ((symbol-function 'framep) (lambda (frame) (alist-get frame kinds)))
              ((symbol-function 'frame-parameter)
               (lambda (frame parameter)
                 (and (eq parameter 'parent-frame) (alist-get frame parents)))))
      ;; Act / Assert
      (should (equal (zettel-workspace--titlebar-frames) '(top))))))

;;;; ---- Wiring ----

(ert-deftest zettel-workspace-test-titlebar-orange-is-the-render-colors-orange ()
  "The title bar\='s orange is the one the tab dot and the webapp draw."
  (should (equal zettel-workspace-titlebar-unfocused-color zettel-workspace--color-compaction-orange)))

(defmacro zettel-workspace-test-titlebar--installing (system &rest body)
  "Install the title bar on SYSTEM into empty hooks, then run BODY.
`infos\=' collects every line the info rung receives, and the paint the
install makes on macOS is stubbed out."
  (declare (indent 1))
  `(let ((zettel-workspace-focus-settled-hook nil)
         (after-make-frame-functions nil)
         (enable-theme-functions nil)
         (infos nil))
     (cl-letf (((symbol-function 'zettel-workspace-titlebar-sync) #'ignore)
               ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into infos)))
       (zettel-workspace--titlebar-install ,system)
       ,@body)))

(ert-deftest zettel-workspace-test-titlebar-rides-the-focus-settled-hook ()
  "On macOS the title bar follows every settled focus change."
  (zettel-workspace-test-titlebar--installing 'darwin
    (should (memq #'zettel-workspace-titlebar-sync zettel-workspace-focus-settled-hook))))

(ert-deftest zettel-workspace-test-titlebar-paints-every-new-frame ()
  "On macOS a frame made while Emacs is unfocused is painted at once."
  (zettel-workspace-test-titlebar--installing 'darwin
    (should (memq #'zettel-workspace-titlebar-sync after-make-frame-functions))))

(ert-deftest zettel-workspace-test-titlebar-repaints-on-every-theme-load ()
  "On macOS a theme load repaints the title bars."
  (zettel-workspace-test-titlebar--installing 'darwin
    (should (memq #'zettel-workspace--titlebar-on-theme enable-theme-functions))))

(ert-deftest zettel-workspace-test-titlebar-installs-nothing-on-linux ()
  "On Linux the title bar rides no hook at all."
  (zettel-workspace-test-titlebar--installing 'gnu/linux
    (should-not zettel-workspace-focus-settled-hook)
    (should-not after-make-frame-functions)
    (should-not enable-theme-functions)))

(ert-deftest zettel-workspace-test-titlebar-says-it-is-unavailable-on-linux ()
  "On Linux the log says the title bar is unavailable, and why."
  (zettel-workspace-test-titlebar--installing 'gnu/linux
    (should (equal (length infos) 1))
    (should (string-match-p "elisp.titlebar.unavailable system-type=gnu/linux: .*macOS's alone" (car infos)))))

(ert-deftest zettel-workspace-test-titlebar-says-nothing-on-macos ()
  "On macOS no unavailability is logged."
  (zettel-workspace-test-titlebar--installing 'darwin
    (should-not infos)))

;;; test-titlebar.el ends here
