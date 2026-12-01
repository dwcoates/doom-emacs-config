;;; test-minibuffer-ground.el --- Tests for the minibuffer's ground -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for minibuffer-ground.el -- the minibuffer and the echo area wear
;; the composer's color, `agent-repl-input-background'.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(defmacro agent-repl-test-minibuffer-ground--with-buffer (&rest body)
  "Run BODY in a fresh buffer, `logs' collecting every canonical log line."
  (declare (indent 0))
  `(let ((logs nil)
         (agent-repl-input-background "#123456"))
     (cl-letf (((symbol-function 'agent-repl--emit-log) (agent-repl-test--record-into logs)))
       (with-temp-buffer ,@body))))

;;;; ---- Painting one buffer ----

(ert-deftest agent-repl-test-minibuffer-ground-paints-default-and-fringe ()
  "A painted buffer remaps its default and fringe to the composer's color."
  (agent-repl-test-minibuffer-ground--with-buffer
    ;; Act
    (agent-repl-minibuffer-ground-paint)
    ;; Assert
    (should (equal (list (agent-repl-test--remapped-backgrounds 'default)
                         (agent-repl-test--remapped-backgrounds 'fringe))
                   '(("#123456") ("#123456"))))))

(ert-deftest agent-repl-test-minibuffer-ground-same-color-paints-once ()
  "A repaint in the color already worn adds no second remap and logs nothing."
  (agent-repl-test-minibuffer-ground--with-buffer
    ;; Arrange
    (agent-repl-minibuffer-ground-paint)
    ;; Act
    (agent-repl-minibuffer-ground-paint)
    ;; Assert
    (should (equal (agent-repl-test--remapped-backgrounds 'default) '("#123456")))
    (should (= (length logs) 1))))

(ert-deftest agent-repl-test-minibuffer-ground-new-color-takes-the-old-back ()
  "A repaint in a new color leaves only the new color's remap."
  (agent-repl-test-minibuffer-ground--with-buffer
    ;; Arrange
    (agent-repl-minibuffer-ground-paint)
    ;; Act
    (let ((agent-repl-input-background "#abcdef"))
      (agent-repl-minibuffer-ground-paint))
    ;; Assert
    (should (equal (list (agent-repl-test--remapped-backgrounds 'default)
                         (agent-repl-test--remapped-backgrounds 'fringe))
                   '(("#abcdef") ("#abcdef"))))))

(ert-deftest agent-repl-test-minibuffer-ground-paint-logs-buffer-and-colors ()
  "A paint records the buffer, the new color and the color it replaced."
  (agent-repl-test-minibuffer-ground--with-buffer
    ;; Arrange
    (rename-buffer " *test-minibuffer-ground*" t)
    (agent-repl-minibuffer-ground-paint)
    ;; Act
    (let ((agent-repl-input-background "#abcdef"))
      (agent-repl-minibuffer-ground-paint))
    ;; Assert
    (should (string-match-p
             "elisp\\.minibuffer-ground\\.paint buffer= \\*test-minibuffer-ground\\*.* color=#abcdef from=\"#123456\""
             (car logs)))))

;;;; ---- The minibuffer list ----

(ert-deftest agent-repl-test-minibuffer-ground-minibuffers-lists-only-minibuffers ()
  "The list holds \" *Minibuf-0*\" and no buffer that is not a minibuffer."
  ;; Act
  (let ((listed (agent-repl--minibuffer-ground-minibuffers)))
    ;; Assert
    (should (memq (get-buffer " *Minibuf-0*") listed))
    (should (seq-every-p #'minibufferp listed))))

(ert-deftest agent-repl-test-minibuffer-ground-every-walk-shares-the-minibuffer-list ()
  "The paint-all and hold-all walks both take the one minibuffer list, never their own."
  ;; Arrange
  (let ((calls 0))
    (cl-letf (((symbol-function 'agent-repl--minibuffer-ground-minibuffers)
               (lambda () (setq calls (1+ calls)) nil))
              ((symbol-function 'agent-repl--emit-log) #'ignore))
      ;; Act
      (agent-repl-minibuffer-ground-paint-all)
      (agent-repl-minibuffer-ground-hold-space-all))
    ;; Assert
    (should (= calls 2))))

;;;; ---- Painting every minibuffer and echo area ----

(ert-deftest agent-repl-test-minibuffer-ground-paint-all-paints-each-echo-area ()
  "Both echo area buffers wear the composer's color after a paint-all."
  (let ((original agent-repl-input-background))
    (unwind-protect
        (let ((agent-repl-input-background "#123456"))
          (cl-letf (((symbol-function 'agent-repl--emit-log) #'ignore))
            ;; Act
            (agent-repl-minibuffer-ground-paint-all))
          ;; Assert
          (should (equal (mapcar (lambda (name)
                                   (with-current-buffer name
                                     (car (agent-repl-test--remapped-backgrounds 'default))))
                                 agent-repl--minibuffer-ground-echo-buffers)
                         '("#123456" "#123456"))))
      (cl-letf (((symbol-function 'agent-repl--emit-log) #'ignore))
        (let ((agent-repl-input-background original))
          (agent-repl-minibuffer-ground-paint-all))))))

(ert-deftest agent-repl-test-minibuffer-ground-paint-all-paints-each-minibuffer ()
  "Every minibuffer wears the composer's color after a paint-all."
  (let ((original agent-repl-input-background))
    (unwind-protect
        (let ((agent-repl-input-background "#123456"))
          (cl-letf (((symbol-function 'agent-repl--emit-log) #'ignore))
            ;; Act
            (agent-repl-minibuffer-ground-paint-all))
          ;; Assert
          (let ((minibuffers (seq-filter #'minibufferp (buffer-list))))
            (should minibuffers)
            (dolist (buf minibuffers)
              (with-current-buffer buf
                (should (equal (car (agent-repl-test--remapped-backgrounds 'default))
                               "#123456"))))))
      (cl-letf (((symbol-function 'agent-repl--emit-log) #'ignore))
        (let ((agent-repl-input-background original))
          (agent-repl-minibuffer-ground-paint-all))))))

;;;; ---- Following the minibuffer ----

(ert-deftest agent-repl-test-minibuffer-ground-entering-the-minibuffer-paints ()
  "Each minibuffer entry repaints, since entering kills its local remap."
  (should (memq #'agent-repl-minibuffer-ground-paint minibuffer-setup-hook)))

(ert-deftest agent-repl-test-minibuffer-ground-leaving-the-minibuffer-paints ()
  "Each minibuffer exit repaints, since `minibuffer-inactive-mode' kills it too."
  (should (memq #'agent-repl-minibuffer-ground-paint minibuffer-inactive-mode-hook)))

(ert-deftest agent-repl-test-minibuffer-ground-inactive-mode-repaints ()
  "A minibuffer left in `minibuffer-inactive-mode' wears the color again."
  (agent-repl-test-minibuffer-ground--with-buffer
    ;; Act
    (minibuffer-inactive-mode)
    ;; Assert
    (should (equal (agent-repl-test--remapped-backgrounds 'default) '("#123456")))))

;;;; ---- An idle minibuffer is never empty (regression fix 2026-12-01) ----

(ert-deftest agent-repl-test-minibuffer-ground-hold-space-fills-an-empty-buffer ()
  "An empty buffer is given one space, the text the flash needs never to lose."
  (agent-repl-test-minibuffer-ground--with-buffer
    ;; Act
    (agent-repl-minibuffer-ground-hold-space)
    ;; Assert
    (should (equal (buffer-string) " "))))

(ert-deftest agent-repl-test-minibuffer-ground-hold-space-makes-the-space-read-only ()
  "The held space is read-only, so a plain deletion cannot empty the buffer."
  (agent-repl-test-minibuffer-ground--with-buffer
    ;; Arrange
    (agent-repl-minibuffer-ground-hold-space)
    ;; Act + Assert
    (should-error (delete-region (point-min) (point-max)) :type 'text-read-only)
    (should (equal (buffer-string) " "))))

(ert-deftest agent-repl-test-minibuffer-ground-hold-space-refuses-erase-buffer ()
  "A Lisp `erase-buffer' without `inhibit-read-only' leaves the space too."
  (agent-repl-test-minibuffer-ground--with-buffer
    ;; Arrange
    (agent-repl-minibuffer-ground-hold-space)
    ;; Act + Assert
    (should-error (erase-buffer) :type 'text-read-only)
    (should (= (buffer-size) 1))))

(ert-deftest agent-repl-test-minibuffer-ground-hold-space-yields-to-emacs-erasure ()
  "Emacs's own erasure, which binds `inhibit-read-only', still empties it."
  (agent-repl-test-minibuffer-ground--with-buffer
    ;; Arrange
    (agent-repl-minibuffer-ground-hold-space)
    ;; Act
    (let ((inhibit-read-only t))
      (erase-buffer))
    ;; Assert
    (should (= (buffer-size) 0))))

(ert-deftest agent-repl-test-minibuffer-ground-hold-space-keeps-existing-text ()
  "A buffer already holding text (solaire's space) gains no second space."
  (agent-repl-test-minibuffer-ground--with-buffer
    ;; Arrange
    (insert " ")
    ;; Act
    (agent-repl-minibuffer-ground-hold-space)
    ;; Assert
    (should (equal (buffer-string) " "))
    (should (get-text-property (point-min) 'read-only))))

(ert-deftest agent-repl-test-minibuffer-ground-hold-space-logs-a-fill ()
  "A fill records the buffer it filled through the canonical log."
  (agent-repl-test-minibuffer-ground--with-buffer
    ;; Arrange
    (rename-buffer " *test-minibuffer-ground*" t)
    ;; Act
    (agent-repl-minibuffer-ground-hold-space)
    ;; Assert
    (should (equal (length logs) 1))
    (should (string-match-p
             "elisp\\.minibuffer-ground\\.hold-space buffer= \\*test-minibuffer-ground\\*.* outcome=filled"
             (car logs)))))

(ert-deftest agent-repl-test-minibuffer-ground-hold-space-logs-nothing-without-a-fill ()
  "Holding a space a buffer already has logs nothing."
  (agent-repl-test-minibuffer-ground--with-buffer
    ;; Arrange
    (insert " ")
    ;; Act
    (agent-repl-minibuffer-ground-hold-space)
    ;; Assert
    (should (null logs))))

(ert-deftest agent-repl-test-minibuffer-ground-going-idle-holds-the-space ()
  "Each minibuffer going idle holds its space (`minibuffer-inactive-mode-hook')."
  (should (memq #'agent-repl-minibuffer-ground-hold-space minibuffer-inactive-mode-hook)))

(ert-deftest agent-repl-test-minibuffer-ground-inactive-mode-holds-the-space ()
  "A buffer put in `minibuffer-inactive-mode' after an erasure holds a space again."
  (agent-repl-test-minibuffer-ground--with-buffer
    ;; Act
    (minibuffer-inactive-mode)
    ;; Assert
    (should (equal (buffer-string) " "))
    (should (get-text-property (point-min) 'read-only))))

(ert-deftest agent-repl-test-minibuffer-ground-hold-space-all-holds-the-idle-minibuffer ()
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
              (cl-letf (((symbol-function 'agent-repl--emit-log) #'ignore))
                (agent-repl-minibuffer-ground-hold-space-all))
              ;; Assert
              (should (equal (buffer-string) " "))
              (should (get-text-property (point-min) 'read-only)))
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert saved)))))))

;;;; ---- One color ----

(ert-deftest agent-repl-test-minibuffer-ground-repaints-on-a-ground-change ()
  "A change of the ground repaints every minibuffer and echo area (`agent-repl-input-background-painters')."
  ;; Act + Assert
  (should (memq #'agent-repl-minibuffer-ground-paint-all agent-repl-input-background-painters)))

(ert-deftest agent-repl-test-minibuffer-ground-ground-change-never-stacks ()
  "Two changes of the ground through its owner leave the echo area one remap of the latest."
  (let ((original agent-repl-input-background))
    (unwind-protect
        (let ((agent-repl-input-background original)
              (agent-repl-input-background-painters (list #'agent-repl-minibuffer-ground-paint-all)))
          (cl-letf (((symbol-function 'agent-repl--emit-log) #'ignore)
                    ((symbol-function 'agent-repl--emit-info) #'ignore))
            ;; Act
            (agent-repl--input-background-set 'agent-repl-input-background "#123456")
            (agent-repl--input-background-set 'agent-repl-input-background "#abcdef"))
          ;; Assert
          (with-current-buffer (car agent-repl--minibuffer-ground-echo-buffers)
            (should (equal (list (agent-repl-test--remapped-backgrounds 'default)
                                 (agent-repl-test--remapped-backgrounds 'fringe))
                           '(("#abcdef") ("#abcdef"))))))
      (cl-letf (((symbol-function 'agent-repl--emit-log) #'ignore))
        (let ((agent-repl-input-background original))
          (agent-repl-minibuffer-ground-paint-all))))))

(provide 'test-minibuffer-ground)
;;; test-minibuffer-ground.el ends here
