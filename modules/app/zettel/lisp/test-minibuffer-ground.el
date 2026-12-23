;;; test-minibuffer-ground.el --- Tests for the minibuffer's ground -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for minibuffer-ground.el -- the minibuffer and the echo area wear
;; the composer's color, `zettel-workspace-input-background'.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(defmacro zettel-workspace-test-minibuffer-ground--with-buffer (&rest body)
  "Run BODY in a fresh buffer, `logs' collecting every canonical log line."
  (declare (indent 0))
  `(let ((logs nil)
         (zettel-workspace-input-background "#123456"))
     (cl-letf (((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logs)))
       (with-temp-buffer ,@body))))

;;;; ---- Painting one buffer ----

(ert-deftest zettel-workspace-test-minibuffer-ground-paints-default-and-fringe ()
  "A painted buffer remaps its default and fringe to the composer's color."
  (zettel-workspace-test-minibuffer-ground--with-buffer
    ;; Act
    (zettel-workspace-minibuffer-ground-paint)
    ;; Assert
    (should (equal (list (zettel-workspace-test--remapped-backgrounds 'default)
                         (zettel-workspace-test--remapped-backgrounds 'fringe))
                   '(("#123456") ("#123456"))))))

(ert-deftest zettel-workspace-test-minibuffer-ground-same-color-paints-once ()
  "A repaint in the color already worn adds no second remap and logs nothing."
  (zettel-workspace-test-minibuffer-ground--with-buffer
    ;; Arrange
    (zettel-workspace-minibuffer-ground-paint)
    ;; Act
    (zettel-workspace-minibuffer-ground-paint)
    ;; Assert
    (should (equal (zettel-workspace-test--remapped-backgrounds 'default) '("#123456")))
    (should (= (length logs) 1))))

(ert-deftest zettel-workspace-test-minibuffer-ground-new-color-takes-the-old-back ()
  "A repaint in a new color leaves only the new color's remap."
  (zettel-workspace-test-minibuffer-ground--with-buffer
    ;; Arrange
    (zettel-workspace-minibuffer-ground-paint)
    ;; Act
    (let ((zettel-workspace-input-background "#abcdef"))
      (zettel-workspace-minibuffer-ground-paint))
    ;; Assert
    (should (equal (list (zettel-workspace-test--remapped-backgrounds 'default)
                         (zettel-workspace-test--remapped-backgrounds 'fringe))
                   '(("#abcdef") ("#abcdef"))))))

(ert-deftest zettel-workspace-test-minibuffer-ground-paint-logs-buffer-and-colors ()
  "A paint records the buffer, the new color and the color it replaced."
  (zettel-workspace-test-minibuffer-ground--with-buffer
    ;; Arrange
    (rename-buffer " *test-minibuffer-ground*" t)
    (zettel-workspace-minibuffer-ground-paint)
    ;; Act
    (let ((zettel-workspace-input-background "#abcdef"))
      (zettel-workspace-minibuffer-ground-paint))
    ;; Assert
    (should (string-match-p
             "elisp\\.minibuffer-ground\\.paint buffer= \\*test-minibuffer-ground\\*.* color=#abcdef from=\"#123456\""
             (car logs)))))

;;;; ---- The minibuffer list ----

(ert-deftest zettel-workspace-test-minibuffer-ground-minibuffers-lists-only-minibuffers ()
  "The list holds \" *Minibuf-0*\" and no buffer that is not a minibuffer."
  ;; Act
  (let ((listed (zettel-workspace--minibuffer-ground-minibuffers)))
    ;; Assert
    (should (memq (get-buffer " *Minibuf-0*") listed))
    (should (seq-every-p #'minibufferp listed))))

(ert-deftest zettel-workspace-test-minibuffer-ground-every-walk-shares-the-minibuffer-list ()
  "The paint-all and hold-all walks both take the one minibuffer list, never their
own."
  ;; Arrange
  (let ((calls 0))
    (cl-letf (((symbol-function 'zettel-workspace--minibuffer-ground-minibuffers)
               (lambda () (setq calls (1+ calls)) nil))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore))
      ;; Act
      (zettel-workspace-minibuffer-ground-paint-all)
      (zettel-workspace-minibuffer-ground-hold-space-all))
    ;; Assert
    (should (= calls 2))))

;;;; ---- Painting every minibuffer and echo area ----

(ert-deftest zettel-workspace-test-minibuffer-ground-paint-all-paints-each-echo-area ()
  "Both echo area buffers wear the composer's color after a paint-all."
  (let ((original zettel-workspace-input-background))
    (unwind-protect
        (let ((zettel-workspace-input-background "#123456"))
          (cl-letf (((symbol-function 'zettel-workspace--emit-log) #'ignore))
            ;; Act
            (zettel-workspace-minibuffer-ground-paint-all))
          ;; Assert
          (should (equal (mapcar (lambda (name)
                                   (with-current-buffer name
                                     (car (zettel-workspace-test--remapped-backgrounds 'default))))
                                 zettel-workspace--minibuffer-ground-echo-buffers)
                         '("#123456" "#123456"))))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log) #'ignore))
        (let ((zettel-workspace-input-background original))
          (zettel-workspace-minibuffer-ground-paint-all))))))

(ert-deftest zettel-workspace-test-minibuffer-ground-paint-all-paints-each-minibuffer ()
  "Every minibuffer wears the composer's color after a paint-all."
  (let ((original zettel-workspace-input-background))
    (unwind-protect
        (let ((zettel-workspace-input-background "#123456"))
          (cl-letf (((symbol-function 'zettel-workspace--emit-log) #'ignore))
            ;; Act
            (zettel-workspace-minibuffer-ground-paint-all))
          ;; Assert
          (let ((minibuffers (seq-filter #'minibufferp (buffer-list))))
            (should minibuffers)
            (dolist (buf minibuffers)
              (with-current-buffer buf
                (should (equal (car (zettel-workspace-test--remapped-backgrounds 'default))
                               "#123456"))))))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log) #'ignore))
        (let ((zettel-workspace-input-background original))
          (zettel-workspace-minibuffer-ground-paint-all))))))

;;;; ---- Following the minibuffer ----

(ert-deftest zettel-workspace-test-minibuffer-ground-entering-the-minibuffer-paints ()
  "Each minibuffer entry repaints, since entering kills its local remap."
  (should (memq #'zettel-workspace-minibuffer-ground-paint minibuffer-setup-hook)))

(ert-deftest zettel-workspace-test-minibuffer-ground-leaving-the-minibuffer-paints ()
  "Each minibuffer exit repaints, since `minibuffer-inactive-mode' kills it too."
  (should (memq #'zettel-workspace-minibuffer-ground-paint minibuffer-inactive-mode-hook)))

(ert-deftest zettel-workspace-test-minibuffer-ground-inactive-mode-repaints ()
  "A minibuffer left in `minibuffer-inactive-mode' wears the color again."
  (zettel-workspace-test-minibuffer-ground--with-buffer
    ;; Act
    (minibuffer-inactive-mode)
    ;; Assert
    (should (equal (zettel-workspace-test--remapped-backgrounds 'default) '("#123456")))))

;;;; ---- An idle minibuffer is never empty (regression fix 2026-12-01) ----

(ert-deftest zettel-workspace-test-minibuffer-ground-hold-space-fills-an-empty-buffer ()
  "An empty buffer is given one space, the text the flash needs never to lose."
  (zettel-workspace-test-minibuffer-ground--with-buffer
    ;; Act
    (zettel-workspace-minibuffer-ground-hold-space)
    ;; Assert
    (should (equal (buffer-string) " "))))

(ert-deftest zettel-workspace-test-minibuffer-ground-hold-space-makes-the-space-read-only ()
  "The held space is read-only, so a plain deletion cannot empty the buffer."
  (zettel-workspace-test-minibuffer-ground--with-buffer
    ;; Arrange
    (zettel-workspace-minibuffer-ground-hold-space)
    ;; Act + Assert
    (should-error (delete-region (point-min) (point-max)) :type 'text-read-only)
    (should (equal (buffer-string) " "))))

(ert-deftest zettel-workspace-test-minibuffer-ground-hold-space-refuses-erase-buffer ()
  "A Lisp `erase-buffer' without `inhibit-read-only' leaves the space too."
  (zettel-workspace-test-minibuffer-ground--with-buffer
    ;; Arrange
    (zettel-workspace-minibuffer-ground-hold-space)
    ;; Act + Assert
    (should-error (erase-buffer) :type 'text-read-only)
    (should (= (buffer-size) 1))))

(ert-deftest zettel-workspace-test-minibuffer-ground-hold-space-yields-to-emacs-erasure ()
  "Emacs's own erasure, which binds `inhibit-read-only', still empties it."
  (zettel-workspace-test-minibuffer-ground--with-buffer
    ;; Arrange
    (zettel-workspace-minibuffer-ground-hold-space)
    ;; Act
    (let ((inhibit-read-only t))
      (erase-buffer))
    ;; Assert
    (should (= (buffer-size) 0))))

(ert-deftest zettel-workspace-test-minibuffer-ground-hold-space-keeps-existing-text ()
  "A buffer already holding text (solaire's space) gains no second space."
  (zettel-workspace-test-minibuffer-ground--with-buffer
    ;; Arrange
    (insert " ")
    ;; Act
    (zettel-workspace-minibuffer-ground-hold-space)
    ;; Assert
    (should (equal (buffer-string) " "))
    (should (get-text-property (point-min) 'read-only))))

(ert-deftest zettel-workspace-test-minibuffer-ground-hold-space-logs-a-fill ()
  "A fill records the buffer it filled through the canonical log."
  (zettel-workspace-test-minibuffer-ground--with-buffer
    ;; Arrange
    (rename-buffer " *test-minibuffer-ground*" t)
    ;; Act
    (zettel-workspace-minibuffer-ground-hold-space)
    ;; Assert
    (should (equal (length logs) 1))
    (should (string-match-p
             "elisp\\.minibuffer-ground\\.hold-space buffer= \\*test-minibuffer-ground\\*.* outcome=filled"
             (car logs)))))

(ert-deftest zettel-workspace-test-minibuffer-ground-hold-space-logs-nothing-without-a-fill ()
  "Holding a space a buffer already has logs nothing."
  (zettel-workspace-test-minibuffer-ground--with-buffer
    ;; Arrange
    (insert " ")
    ;; Act
    (zettel-workspace-minibuffer-ground-hold-space)
    ;; Assert
    (should (null logs))))

(ert-deftest zettel-workspace-test-minibuffer-ground-going-idle-holds-the-space ()
  "Each minibuffer going idle holds its space (`minibuffer-inactive-mode-hook')."
  (should (memq #'zettel-workspace-minibuffer-ground-hold-space minibuffer-inactive-mode-hook)))

(ert-deftest zettel-workspace-test-minibuffer-ground-inactive-mode-holds-the-space ()
  "A buffer put in `minibuffer-inactive-mode' after an erasure holds a space again."
  (zettel-workspace-test-minibuffer-ground--with-buffer
    ;; Act
    (minibuffer-inactive-mode)
    ;; Assert
    (should (equal (buffer-string) " "))
    (should (get-text-property (point-min) 'read-only))))

(ert-deftest zettel-workspace-test-minibuffer-ground-hold-space-all-holds-the-idle-minibuffer ()
  "The load's hold-all leaves \" *Minibuf-0*\" holding a read-only space."
  (let ((buf (get-buffer " *Minibuf-0*")))
    (should buf)
    (with-current-buffer buf
      (let ((saved (buffer-string)))
        (unwind-protect
            (progn
              ;; Arrange
              (let ((inhibit-read-only t))
                (erase-buffer))
              ;; Act
              (cl-letf (((symbol-function 'zettel-workspace--emit-log) #'ignore))
                (zettel-workspace-minibuffer-ground-hold-space-all))
              ;; Assert
              (should (equal (buffer-string) " "))
              (should (get-text-property (point-min) 'read-only)))
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert saved)))))))

;;;; ---- One color ----

(ert-deftest zettel-workspace-test-minibuffer-ground-repaints-on-a-ground-change ()
  "A change of the ground repaints every minibuffer and echo area
(`zettel-workspace-input-background-painters')."
  ;; Act + Assert
  (should (memq #'zettel-workspace-minibuffer-ground-paint-all zettel-workspace-input-background-painters)))

(ert-deftest zettel-workspace-test-minibuffer-ground-ground-change-never-stacks ()
  "Two changes of the ground through its owner leave the echo area one remap of the
latest."
  (let ((original zettel-workspace-input-background))
    (unwind-protect
        (let ((zettel-workspace-input-background original)
              (zettel-workspace-input-background-painters (list #'zettel-workspace-minibuffer-ground-paint-all)))
          (cl-letf (((symbol-function 'zettel-workspace--emit-log) #'ignore)
                    ((symbol-function 'zettel-workspace--emit-info) #'ignore))
            ;; Act
            (zettel-workspace--input-background-set 'zettel-workspace-input-background "#123456")
            (zettel-workspace--input-background-set 'zettel-workspace-input-background "#abcdef"))
          ;; Assert
          (with-current-buffer (car zettel-workspace--minibuffer-ground-echo-buffers)
            (should (equal (list (zettel-workspace-test--remapped-backgrounds 'default)
                                 (zettel-workspace-test--remapped-backgrounds 'fringe))
                           '(("#abcdef") ("#abcdef"))))))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log) #'ignore))
        (let ((zettel-workspace-input-background original))
          (zettel-workspace-minibuffer-ground-paint-all))))))

(provide 'test-minibuffer-ground)
;;; test-minibuffer-ground.el ends here
