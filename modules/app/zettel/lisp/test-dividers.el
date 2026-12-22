;;; test-dividers.el --- Tests for Zettel's hidden window dividers -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for dividers.el -- while a frame shows Zettel, the lines
;; between its windows are the panels' color, and its own colors come back
;; once it does not.  The sync runs against the batch session's own frame,
;; which holds frame parameters and per-frame faces like any other; only
;; whether a window shows a panel is stubbed.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(defmacro zettel-workspace-test-dividers--with-frame (shows &rest body)
  "Run BODY against the batch frame, bound as `frame', showing panels if SHOWS.
`shows' stays bound, so BODY can change what the frame shows.  `logs'
collects every line the canonical log helper receives.  Each divider
face starts at a known color, and the frame is restored afterwards, so
no case leaks into another."
  (declare (indent 1))
  `(let ((frame (selected-frame))
         (shows ,shows)
         (logs nil)
         (zettel-workspace-input-background "#121212"))
     (cl-letf (((symbol-function 'zettel-workspace--dividers-shows-panels-p) (lambda (_frame) shows))
               ((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logs)))
       (dolist (face zettel-workspace--dividers-faces)
         (set-face-attribute face frame :foreground "#686868"))
       (unwind-protect
           (progn ,@body)
         (zettel-workspace--dividers-restore frame)
         (zettel-workspace-frame-border-set-panels frame nil)))))

(put 'zettel-workspace-test-dividers--theme 'theme-settings
     '((theme-face window-divider zettel-workspace-test-dividers--theme ((t :foreground "#abcdef")))
       (theme-value some-variable zettel-workspace-test-dividers--theme t)))

(defun zettel-workspace-test-dividers--colors (frame)
  "Return the foreground of every divider face on FRAME."
  (mapcar (lambda (face) (face-attribute face :foreground frame)) zettel-workspace--dividers-faces))

;;;; ---- A frame showing Zettel ----

(ert-deftest zettel-workspace-test-dividers-panels-paint-every-divider-face ()
  "A frame showing panels draws every divider face in the panels\=' color."
  (zettel-workspace-test-dividers--with-frame t
    ;; Act
    (zettel-workspace-dividers-sync frame)
    ;; Assert
    (should (equal (zettel-workspace-test-dividers--colors frame)
                   (make-list (length zettel-workspace--dividers-faces) "#121212")))))

(ert-deftest zettel-workspace-test-dividers-panels-keep-the-frames-own-colors ()
  "The mark holds each face\='s color from before the paint."
  (zettel-workspace-test-dividers--with-frame t
    ;; Act
    (zettel-workspace-dividers-sync frame)
    ;; Assert
    (should (equal (frame-parameter frame zettel-workspace--dividers-hidden)
                   (mapcar (lambda (face) (cons face "#686868")) zettel-workspace--dividers-faces)))))

(ert-deftest zettel-workspace-test-dividers-panels-log-the-hide ()
  "The hide is recorded through the canonical log helper with its color."
  (zettel-workspace-test-dividers--with-frame t
    ;; Act
    (zettel-workspace-dividers-sync frame)
    ;; Assert
    (should (seq-some (lambda (line) (string-match-p "\\`elisp.dividers.hide .*color=#121212" line))
                      logs))))

(ert-deftest zettel-workspace-test-dividers-panels-hidden-twice-keep-the-first-colors ()
  "A second sync of a hidden frame keeps the colors from before the first."
  (zettel-workspace-test-dividers--with-frame t
    ;; Arrange
    (zettel-workspace-dividers-sync frame)
    (setq logs nil)
    ;; Act
    (zettel-workspace-dividers-sync frame)
    ;; Assert
    (should (equal (cdr (assq 'vertical-border (frame-parameter frame zettel-workspace--dividers-hidden)))
                   "#686868"))
    (should-not logs)))

;;;; ---- The frame's border ----

(ert-deftest zettel-workspace-test-dividers-panels-are-recorded-with-the-border ()
  "A frame showing panels is recorded with the border's owner, which paints it the
ground."
  (zettel-workspace-test-dividers--with-frame t
    ;; Arrange
    (let ((recorded nil))
      (cl-letf (((symbol-function 'zettel-workspace-frame-border-set-panels)
                 (lambda (fr shows) (push (list fr shows) recorded))))
        ;; Act
        (zettel-workspace-dividers-sync frame))
      ;; Assert
      (should (equal recorded (list (list frame t)))))))

(ert-deftest zettel-workspace-test-dividers-no-panels-are-recorded-with-the-border ()
  "A frame that stops showing panels is recorded with the border's owner as showing
none."
  (zettel-workspace-test-dividers--with-frame t
    ;; Arrange
    (zettel-workspace-dividers-sync frame)
    (setq shows nil)
    (let ((recorded nil))
      (cl-letf (((symbol-function 'zettel-workspace-frame-border-set-panels)
                 (lambda (fr shows) (push (list fr shows) recorded))))
        ;; Act
        (zettel-workspace-dividers-sync frame))
      ;; Assert
      (should (equal recorded (list (list frame nil)))))))

(ert-deftest zettel-workspace-test-dividers-panels-paint-the-frames-border-the-ground ()
  "Through the border's owner, a frame showing panels wears the ground round its
edge."
  (zettel-workspace-test-dividers--with-frame t
    ;; Act
    (zettel-workspace-dividers-sync frame)
    ;; Assert
    (should (equal (face-attribute 'internal-border :background frame) "#121212"))))

;;;; ---- A new ground ----

(ert-deftest zettel-workspace-test-dividers-hidden-frames-are-the-marked-ones ()
  "The hidden frames are exactly those carrying the mark."
  (zettel-workspace-test-dividers--with-frame t
    ;; Arrange
    (let ((before (zettel-workspace--dividers-hidden-frames)))
      (zettel-workspace-dividers-sync frame)
      ;; Act + Assert
      (should (equal (list (memq frame before) (memq frame (zettel-workspace--dividers-hidden-frames)))
                     (list nil (list frame)))))))

(ert-deftest zettel-workspace-test-dividers-hidden-frames-walk-is-shared ()
  "The repaint and the theme reach the hidden frames through the one walk."
  ;; Arrange
  (let ((walks 0))
    (cl-letf (((symbol-function 'zettel-workspace--dividers-hidden-frames)
               (lambda () (cl-incf walks) nil)))
      ;; Act
      (zettel-workspace--dividers-repaint-all)
      (zettel-workspace--dividers-on-theme 'zettel-workspace-test-dividers--theme))
    ;; Assert
    (should (= walks 2))))


(ert-deftest zettel-workspace-test-dividers-repaint-paints-a-hidden-frame-the-new-ground ()
  "A ground change repaints every seam of a hidden frame in the new color."
  (zettel-workspace-test-dividers--with-frame t
    ;; Arrange
    (zettel-workspace-dividers-sync frame)
    ;; Act
    (let ((zettel-workspace-input-background "#0a0a0a"))
      (zettel-workspace--dividers-repaint-all))
    ;; Assert
    (should (equal (zettel-workspace-test-dividers--colors frame)
                   (make-list (length zettel-workspace--dividers-faces) "#0a0a0a")))))

(ert-deftest zettel-workspace-test-dividers-repaint-keeps-the-frames-own-colors ()
  "A repaint leaves the colors kept for the restore as they were."
  (zettel-workspace-test-dividers--with-frame t
    ;; Arrange
    (zettel-workspace-dividers-sync frame)
    ;; Act
    (let ((zettel-workspace-input-background "#0a0a0a"))
      (zettel-workspace--dividers-repaint-all))
    ;; Assert
    (should (equal (frame-parameter frame zettel-workspace--dividers-hidden)
                   (mapcar (lambda (face) (cons face "#686868")) zettel-workspace--dividers-faces)))))

(ert-deftest zettel-workspace-test-dividers-repaint-leaves-an-unhidden-frame ()
  "A frame showing no panels keeps its own colors through a ground change."
  (zettel-workspace-test-dividers--with-frame nil
    ;; Act
    (let ((zettel-workspace-input-background "#0a0a0a"))
      (zettel-workspace--dividers-repaint-all))
    ;; Assert
    (should (equal (zettel-workspace-test-dividers--colors frame)
                   (make-list (length zettel-workspace--dividers-faces) "#686868")))
    (should-not logs)))

(ert-deftest zettel-workspace-test-dividers-repaint-logs-the-frame-and-color ()
  "A repaint is recorded through the canonical log helper with its new color."
  (zettel-workspace-test-dividers--with-frame t
    ;; Arrange
    (zettel-workspace-dividers-sync frame)
    (setq logs nil)
    ;; Act
    (let ((zettel-workspace-input-background "#0a0a0a"))
      (zettel-workspace--dividers-repaint-all))
    ;; Assert
    (should (seq-some (lambda (line) (string-match-p "\\`elisp.dividers.repaint .*color=#0a0a0a" line))
                      logs))))

;;;; ---- A frame no longer showing Zettel ----

(ert-deftest zettel-workspace-test-dividers-no-panels-restore-the-frames-own-colors ()
  "A hidden frame that stops showing panels gets its own colors back."
  (zettel-workspace-test-dividers--with-frame t
    ;; Arrange
    (zettel-workspace-dividers-sync frame)
    (setq shows nil)
    ;; Act
    (zettel-workspace-dividers-sync frame)
    ;; Assert
    (should (equal (zettel-workspace-test-dividers--colors frame)
                   (make-list (length zettel-workspace--dividers-faces) "#686868")))
    (should-not (frame-parameter frame zettel-workspace--dividers-hidden))))

(ert-deftest zettel-workspace-test-dividers-no-panels-restore-an-unspecified-color ()
  "A face with no color of its own on the frame is left with none."
  (zettel-workspace-test-dividers--with-frame t
    ;; Arrange
    (set-face-attribute 'window-divider frame :foreground 'unspecified)
    (zettel-workspace-dividers-sync frame)
    (setq shows nil)
    ;; Act
    (zettel-workspace-dividers-sync frame)
    ;; Assert
    (should (eq (face-attribute 'window-divider :foreground frame) 'unspecified))))

(ert-deftest zettel-workspace-test-dividers-no-panels-log-the-restore ()
  "The restore is recorded through the canonical log helper."
  (zettel-workspace-test-dividers--with-frame t
    ;; Arrange
    (zettel-workspace-dividers-sync frame)
    (setq shows nil logs nil)
    ;; Act
    (zettel-workspace-dividers-sync frame)
    ;; Assert
    (should (seq-some (lambda (line) (string-prefix-p "elisp.dividers.restore " line)) logs))))

;;;; ---- A frame never showing Zettel ----

(ert-deftest zettel-workspace-test-dividers-other-frame-keeps-its-colors ()
  "A frame showing no panel is never painted, marked or logged."
  (zettel-workspace-test-dividers--with-frame nil
    ;; Act
    (zettel-workspace-dividers-sync frame)
    ;; Assert
    (should (equal (zettel-workspace-test-dividers--colors frame)
                   (make-list (length zettel-workspace--dividers-faces) "#686868")))
    (should-not (frame-parameter frame zettel-workspace--dividers-hidden))
    (should-not logs)))

(ert-deftest zettel-workspace-test-dividers-dead-frame-is-left-alone ()
  "A dead frame, which a late hook call can name, is not touched."
  (zettel-workspace-test-dividers--with-frame t
    ;; Arrange
    (cl-letf (((symbol-function 'frame-live-p) (lambda (_frame) nil)))
      ;; Act
      (zettel-workspace-dividers-sync frame))
    ;; Assert
    (should-not (frame-parameter frame zettel-workspace--dividers-hidden))
    (should-not logs)))

;;;; ---- A theme load ----

(ert-deftest zettel-workspace-test-dividers-theme-keeps-a-hidden-frame-hidden ()
  "A face a theme rewrote on a hidden frame is painted again."
  (zettel-workspace-test-dividers--with-frame t
    ;; Arrange
    (zettel-workspace-dividers-sync frame)
    (set-face-attribute 'window-divider frame :foreground "#abcdef")
    ;; Act
    (zettel-workspace--dividers-on-theme 'zettel-workspace-test-dividers--theme)
    ;; Assert
    (should (equal (face-attribute 'window-divider :foreground frame) "#121212"))))

(ert-deftest zettel-workspace-test-dividers-theme-keeps-the-themes-color ()
  "A face a theme rewrote keeps the theme\='s color for the restore."
  (zettel-workspace-test-dividers--with-frame t
    ;; Arrange
    (zettel-workspace-dividers-sync frame)
    (set-face-attribute 'window-divider frame :foreground "#abcdef")
    (zettel-workspace--dividers-on-theme 'zettel-workspace-test-dividers--theme)
    (setq shows nil)
    ;; Act
    (zettel-workspace-dividers-sync frame)
    ;; Assert
    (should (equal (face-attribute 'window-divider :foreground frame) "#abcdef"))
    (should (equal (face-attribute 'vertical-border :foreground frame) "#686868"))))

(ert-deftest zettel-workspace-test-dividers-theme-leaves-an-unhidden-frame ()
  "A theme load does not touch a frame whose dividers are not hidden."
  (zettel-workspace-test-dividers--with-frame nil
    ;; Act
    (zettel-workspace--dividers-on-theme 'zettel-workspace-test-dividers--theme)
    ;; Assert
    (should (equal (zettel-workspace-test-dividers--colors frame)
                   (make-list (length zettel-workspace--dividers-faces) "#686868")))
    (should-not logs)))

;;;; ---- Which faces a theme defines ----

(ert-deftest zettel-workspace-test-dividers-theme-faces-are-its-face-settings ()
  "A theme\='s faces are its `theme-face' settings, never its variables."
  ;; Act + Assert
  (should (equal (zettel-workspace--dividers-theme-faces 'zettel-workspace-test-dividers--theme)
                 '(window-divider))))

;;;; ---- Which frames show Zettel ----

(ert-deftest zettel-workspace-test-dividers-shows-panels-for-a-panel-buffer ()
  "A frame with a window on an zettel panel buffer shows panels."
  (cl-letf (((symbol-function 'zettel-workspace--agent-panel-buffer-p) (lambda (&optional _buf) t))
            ((symbol-function 'zettel-workspace-sidebar-view-window-p) (lambda (_win) nil)))
    ;; Act + Assert
    (should (zettel-workspace--dividers-shows-panels-p (selected-frame)))))

(ert-deftest zettel-workspace-test-dividers-shows-panels-for-the-sidebar ()
  "A frame with a window on the sidebar shows panels."
  (cl-letf (((symbol-function 'zettel-workspace--agent-panel-buffer-p) (lambda (&optional _buf) nil))
            ((symbol-function 'zettel-workspace-sidebar-view-window-p) (lambda (_win) t)))
    ;; Act + Assert
    (should (zettel-workspace--dividers-shows-panels-p (selected-frame)))))

(ert-deftest zettel-workspace-test-dividers-shows-panels-not-for-other-buffers ()
  "A frame showing neither a panel nor the sidebar shows no panels."
  (cl-letf (((symbol-function 'zettel-workspace--agent-panel-buffer-p) (lambda (&optional _buf) nil))
            ((symbol-function 'zettel-workspace-sidebar-view-window-p) (lambda (_win) nil)))
    ;; Act + Assert
    (should-not (zettel-workspace--dividers-shows-panels-p (selected-frame)))))

(ert-deftest zettel-workspace-test-dividers-shows-panels-for-a-chat-thread-composer ()
  "A learn chat thread\='s composer, named from `chat/ID', is a panel buffer."
  (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-window-p) (lambda (_win) nil)))
    ;; Arrange
    (let ((buf (get-buffer-create (format "*agent-panel-input-%s*"
                                          (zettel-workspace--sanitize-ws-name "chat/abc123")))))
      (unwind-protect
          (save-window-excursion
            (switch-to-buffer buf)
            ;; Act + Assert
            (should (zettel-workspace--dividers-shows-panels-p (selected-frame))))
        (kill-buffer buf)))))

;;;; ---- A web view's fringes ----

(defmacro zettel-workspace-test-dividers--with-webview (&rest body)
  "Run BODY with a web view buffer, bound as `buf', in the selected window `win'.
`set-window-fringes' is recorded into `fringed' as (WINDOW LEFT RIGHT),
since a batch frame draws no fringes; `logs' collects every log line."
  (declare (indent 0))
  `(let ((buf (generate-new-buffer "*zettel-workspace-test-dividers-webview*"))
         (fringed nil)
         (logs nil))
     (unwind-protect
         (save-window-excursion
           (switch-to-buffer buf)
           (let ((win (selected-window)))
             (cl-letf (((symbol-function 'set-window-fringes)
                        (lambda (window left right &rest _) (push (list window left right) fringed)))
                       ((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logs)))
               ,@body)))
       (kill-buffer buf))))

(ert-deftest zettel-workspace-test-dividers-webview-on-zeroes-the-buffers-fringes ()
  "A web view buffer given no fringes has zero fringe widths of its own."
  (zettel-workspace-test-dividers--with-webview
    ;; Act
    (zettel-workspace-dividers-fix-fringes buf 0)
    ;; Assert
    (should (equal (buffer-local-value 'left-fringe-width buf) 0))
    (should (equal (buffer-local-value 'right-fringe-width buf) 0))))

(ert-deftest zettel-workspace-test-dividers-webview-on-zeroes-a-showing-windows-fringes ()
  "A window already showing the web view is given zero fringes at once."
  (zettel-workspace-test-dividers--with-webview
    ;; Act
    (zettel-workspace-dividers-fix-fringes buf 0)
    ;; Assert
    (should (equal fringed (list (list win 0 0))))))

(ert-deftest zettel-workspace-test-dividers-webview-off-returns-the-frames-fringes ()
  "A web view given its fringes back drops its widths, and its windows take the
frame='s."
  (zettel-workspace-test-dividers--with-webview
    ;; Arrange
    (zettel-workspace-dividers-fix-fringes buf 0)
    (setq fringed nil)
    ;; Act
    (zettel-workspace-dividers-fix-fringes buf nil)
    ;; Assert
    (should-not (local-variable-p 'left-fringe-width buf))
    (should-not (local-variable-p 'right-fringe-width buf))
    (should (equal fringed (list (list win nil nil))))))

(ert-deftest zettel-workspace-test-dividers-webview-logs-the-widths ()
  "The fringe change is recorded through the canonical log helper."
  (zettel-workspace-test-dividers--with-webview
    ;; Act
    (zettel-workspace-dividers-fix-fringes buf 0)
    ;; Assert
    (should (seq-some (lambda (line)
                        (string-match-p "\\`elisp.dividers.fix-fringes .*width=0 windows=1" line))
                      logs))))

(ert-deftest zettel-workspace-test-dividers-webview-mode-on-gives-no-fringes ()
  "A slot whose web view mode turns on loses its fringes."
  (zettel-workspace-test-dividers--with-webview
    ;; Arrange
    (with-current-buffer buf (setq-local zettel-workspace-frontend-webview-mode t))
    ;; Act
    (with-current-buffer buf (zettel-workspace--dividers-on-webview-mode))
    ;; Assert
    (should (equal (buffer-local-value 'left-fringe-width buf) 0))))

(ert-deftest zettel-workspace-test-dividers-webview-mode-off-returns-the-fringes ()
  "A slot whose web view mode turns off gets the frame\='s fringes back."
  (zettel-workspace-test-dividers--with-webview
    ;; Arrange
    (zettel-workspace-dividers-fix-fringes buf 0)
    (with-current-buffer buf (setq-local zettel-workspace-frontend-webview-mode nil))
    ;; Act
    (with-current-buffer buf (zettel-workspace--dividers-on-webview-mode))
    ;; Assert
    (should-not (local-variable-p 'left-fringe-width buf))))

(ert-deftest zettel-workspace-test-dividers-webview-on-marks-the-buffer ()
  "A web view given no fringes is marked, so later window changes keep it so."
  (zettel-workspace-test-dividers--with-webview
    ;; Act
    (zettel-workspace-dividers-fix-fringes buf 0)
    ;; Assert
    (should (equal (buffer-local-value 'zettel-workspace--dividers-fixed-fringe buf) 0))))

;;;; ---- A window restored with its saved fringes ----

(defmacro zettel-workspace-test-dividers--with-fringed-window (width fringes &rest body)
  "Run BODY with the selected window showing a buffer held to fringe WIDTH.
WIDTH nil leaves the buffer the frame\='s fringes.  The window reports
FRINGES, as a batch frame draws none of its own."
  (declare (indent 2))
  `(zettel-workspace-test-dividers--with-webview
     (with-current-buffer buf (setq zettel-workspace--dividers-fixed-fringe ,width))
     (cl-letf (((symbol-function 'window-fringes) (lambda (&optional _win) ,fringes)))
       ,@body)))

(ert-deftest zettel-workspace-test-dividers-fit-gives-a-restored-window-zero-fringes ()
  "A window showing a fringeless web view with fringes again is given zero."
  (zettel-workspace-test-dividers--with-fringed-window 0 '(8 8 t nil)
    ;; Act
    (zettel-workspace--dividers-fit-fringes (selected-frame))
    ;; Assert
    (should (equal fringed (list (list win 0 0))))))

(ert-deftest zettel-workspace-test-dividers-fit-logs-the-restored-window ()
  "The fit is recorded through the canonical log helper with the widths it
replaced."
  (zettel-workspace-test-dividers--with-fringed-window 0 '(8 8 t nil)
    ;; Act
    (zettel-workspace--dividers-fit-fringes (selected-frame))
    ;; Assert
    (should (seq-some (lambda (line) (string-match-p "\\`elisp.dividers.fit-fringes .*from=(8 8 t nil)" line))
                      logs))))

(ert-deftest zettel-workspace-test-dividers-fit-leaves-a-zero-fringed-window ()
  "A window already at zero fringes is not touched."
  (zettel-workspace-test-dividers--with-fringed-window 0 '(0 0 nil nil)
    ;; Act
    (zettel-workspace--dividers-fit-fringes (selected-frame))
    ;; Assert
    (should-not fringed)
    (should-not logs)))

(ert-deftest zettel-workspace-test-dividers-fit-gives-a-restored-window-its-buffers-width ()
  "A window showing a buffer held to one-pixel fringes is given one pixel each."
  (zettel-workspace-test-dividers--with-fringed-window 1 '(8 8 t nil)
    ;; Act
    (zettel-workspace--dividers-fit-fringes (selected-frame))
    ;; Assert
    (should (equal fringed (list (list win 1 1))))))

(ert-deftest zettel-workspace-test-dividers-fit-leaves-a-window-at-its-buffers-width ()
  "A window already at its buffer\='s one-pixel fringes is not touched."
  (zettel-workspace-test-dividers--with-fringed-window 1 '(1 1 nil nil)
    ;; Act
    (zettel-workspace--dividers-fit-fringes (selected-frame))
    ;; Assert
    (should-not fringed)))

(ert-deftest zettel-workspace-test-dividers-fix-holds-the-buffer-to-a-width ()
  "A buffer held to one-pixel fringes has those widths, and its windows take them."
  (zettel-workspace-test-dividers--with-webview
    ;; Act
    (zettel-workspace-dividers-fix-fringes buf 1)
    ;; Assert
    (should (equal (list (buffer-local-value 'left-fringe-width buf)
                         (buffer-local-value 'right-fringe-width buf)
                         (buffer-local-value 'zettel-workspace--dividers-fixed-fringe buf)
                         fringed)
                   (list 1 1 1 (list (list win 1 1)))))))

(ert-deftest zettel-workspace-test-dividers-fit-leaves-other-buffers-windows ()
  "A window showing a buffer with no fixed fringes keeps its fringes."
  (zettel-workspace-test-dividers--with-fringed-window nil '(8 8 t nil)
    ;; Act
    (zettel-workspace--dividers-fit-fringes (selected-frame))
    ;; Assert
    (should-not fringed)))

(ert-deftest zettel-workspace-test-dividers-sync-fits-the-fringes ()
  "The frame sync on every window change fits the web views\=' fringes."
  (zettel-workspace-test-dividers--with-fringed-window 0 '(8 8 t nil)
    (cl-letf (((symbol-function 'zettel-workspace--dividers-shows-panels-p) (lambda (_frame) nil)))
      ;; Act
      (zettel-workspace-dividers-sync (selected-frame))
      ;; Assert
      (should (equal fringed (list (list win 0 0)))))))

;;;; ---- Hooks ----

(ert-deftest zettel-workspace-test-dividers-hooks-are-installed ()
  "The sync follows every window change, theme load and web view mode change."
  ;; Act + Assert
  (should (memq #'zettel-workspace-dividers-sync (default-value 'window-state-change-functions)))
  (should (memq #'zettel-workspace--dividers-on-theme enable-theme-functions))
  (should (memq #'zettel-workspace--dividers-on-webview-mode zettel-workspace-frontend-webview-mode-hook)))

(ert-deftest zettel-workspace-test-dividers-repaint-follows-the-ground ()
  "A ground change repaints the hidden frames
(`zettel-workspace-input-background-painters')."
  ;; Act + Assert
  (should (memq #'zettel-workspace--dividers-repaint-all zettel-workspace-input-background-painters)))

(provide 'test-dividers)
;;; test-dividers.el ends here
