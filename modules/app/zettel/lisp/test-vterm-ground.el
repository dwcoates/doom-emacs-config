;;; test-vterm-ground.el --- Tests for the terminal's ground -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for vterm-ground.el -- every vterm wears the webapp feed's color.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(defmacro zettel-workspace-test-vterm-ground--with-buffer (&rest body)
  "Run BODY in a fresh buffer, `logs' collecting every canonical log line."
  (declare (indent 0))
  `(let ((logs nil))
     (cl-letf (((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logs)))
       (with-temp-buffer ,@body))))

(defun zettel-workspace-test-vterm-ground--cell (index &rest args)
  "Ask the advice for the cell color of INDEX and ARGS over a stub original."
  (apply #'zettel-workspace--vterm-ground-cell-color
         (lambda (&rest asked) (cons 'original asked))
         index args))

;;;; ---- The color ----

(ert-deftest zettel-workspace-test-vterm-ground-is-the-webapp-feed-color ()
  "The terminal's ground is the webapp's dark `--bg', #14110e.
The ert suite may not read webapp/src/styles.css, so the shared value is
pinned on both sides: here, and in webapp/rules/styles.rules.test.ts."
  (should (equal zettel-workspace-feed-background "#14110e")))

;;;; ---- Painting ----

(ert-deftest zettel-workspace-test-vterm-ground-paints-every-ground-face ()
  "A painted buffer remaps default, fringe and both solaire faces."
  (zettel-workspace-test-vterm-ground--with-buffer
    ;; Act
    (zettel-workspace-vterm-ground-paint)
    ;; Assert
    (should (equal (mapcar #'zettel-workspace-test--remapped-backgrounds
                           '(default fringe solaire-default-face solaire-fringe-face))
                   '(("#14110e") ("#14110e") ("#14110e") ("#14110e"))))))

(ert-deftest zettel-workspace-test-vterm-ground-repaint-adds-no-second-remap ()
  "A second paint of a painted buffer stacks nothing and logs nothing."
  (zettel-workspace-test-vterm-ground--with-buffer
    ;; Arrange
    (zettel-workspace-vterm-ground-paint)
    ;; Act
    (zettel-workspace-vterm-ground-paint)
    ;; Assert
    (should (equal (zettel-workspace-test--remapped-backgrounds 'solaire-default-face) '("#14110e")))
    (should (= (length logs) 1))))

(ert-deftest zettel-workspace-test-vterm-ground-paint-all-paints-only-vterms ()
  "Painting every terminal leaves a buffer of another mode alone."
  (zettel-workspace-test-vterm-ground--with-buffer
    (let ((other (current-buffer)))
      (with-temp-buffer
        ;; Arrange
        (setq major-mode 'vterm-mode)
        ;; Act
        (zettel-workspace-vterm-ground-paint-all)
        ;; Assert
        (should (equal (zettel-workspace-test--remapped-backgrounds 'default) '("#14110e"))))
      (should-not (buffer-local-value 'face-remapping-alist other)))))

(ert-deftest zettel-workspace-test-vterm-ground-paints-each-new-vterm ()
  "The painter is on `vterm-mode-hook'."
  (should (memq #'zettel-workspace-vterm-ground-paint (default-value 'vterm-mode-hook))))

;;;; ---- Cell colors ----

(ert-deftest zettel-workspace-test-vterm-ground-advises-the-cell-color ()
  "The cell color advice is on `vterm--get-color'."
  (should (advice-member-p #'zettel-workspace--vterm-ground-cell-color 'vterm--get-color)))

(ert-deftest zettel-workspace-test-vterm-ground-default-background-cell-has-none ()
  "A default-background cell of a painted buffer carries no background."
  (zettel-workspace-test-vterm-ground--with-buffer
    (zettel-workspace-vterm-ground-paint)
    (should-not (zettel-workspace-test-vterm-ground--cell -1 :underline))))

(ert-deftest zettel-workspace-test-vterm-ground-inverse-video-cell-gets-the-ground ()
  "An inverse-video default cell's background is the painted color."
  (zettel-workspace-test-vterm-ground--with-buffer
    (zettel-workspace-vterm-ground-paint)
    (should (equal (zettel-workspace-test-vterm-ground--cell -1 :inverse-video) "#14110e"))))

(ert-deftest zettel-workspace-test-vterm-ground-foreground-is-vterms-own ()
  "A default foreground is answered by vterm."
  (zettel-workspace-test-vterm-ground--with-buffer
    (zettel-workspace-vterm-ground-paint)
    (should (equal (zettel-workspace-test-vterm-ground--cell -1 :foreground)
                   '(original -1 :foreground)))))

(ert-deftest zettel-workspace-test-vterm-ground-indexed-color-is-vterms-own ()
  "A palette background is answered by vterm."
  (zettel-workspace-test-vterm-ground--with-buffer
    (zettel-workspace-vterm-ground-paint)
    (should (equal (zettel-workspace-test-vterm-ground--cell 0) '(original 0)))))

(ert-deftest zettel-workspace-test-vterm-ground-unpainted-buffer-is-vterms-own ()
  "A buffer never painted keeps vterm's default background."
  (zettel-workspace-test-vterm-ground--with-buffer
    (should (equal (zettel-workspace-test-vterm-ground--cell -1) '(original -1)))))

;;; test-vterm-ground.el ends here
