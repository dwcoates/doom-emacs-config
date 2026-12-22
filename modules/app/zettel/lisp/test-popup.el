;;; test-popup.el --- ERT tests for Zettel popup.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-popup.el -f ert-run-tests-batch-and-exit
;;
;; popup.el is the ONE shared popup subroutine; these tests pin what every
;; call site inherits from it — the popup takes the view's window and no
;; other, `q' closes it, kills the buffer and puts the view back — and
;; opening a path as a file, file+line or directory, and that every popup
;; call site goes through it.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Local harness ----

(defvar zettel-workspace-test-popup--errors nil
  "Messages handed to `zettel-workspace--error' during a test, newest first.")

(defmacro zettel-workspace-test-popup--in-frame (&rest body)
  "Run BODY on a one-window frame with no workspace view, then restore the frame.
The window the popup takes is then the selected one, as on a frame that
shows no agent panels."
  (declare (indent 0))
  `(let ((wconf (current-window-configuration)))
     (unwind-protect
         (progn
           (delete-other-windows)
           (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () nil)))
             ,@body))
       (set-window-configuration wconf))))

(defmacro zettel-workspace-test-popup--with-panels (bindings &rest body)
  "Run BODY over a view window above a composer window beside a left sidebar.
BINDINGS names five variables, bound in order to the view window, the
composer window, the sidebar window, the view buffer and the composer
buffer.  The view window is dedicated, as the mounted view's is, and it
is what the current workspace's view lookup answers."
  (declare (indent 1))
  (pcase-let ((`(,view-win ,input-win ,side-win ,view-buf ,input-buf) bindings))
    `(let ((wconf (current-window-configuration))
           (,view-buf (generate-new-buffer " *popup-test-view*"))
           (,input-buf (generate-new-buffer " *popup-test-input*"))
           (side-buf (generate-new-buffer " *popup-test-sidebar*")))
       (unwind-protect
           (progn
             (delete-other-windows)
             (let* ((,side-win (display-buffer-in-side-window
                                side-buf '((side . left) (window-width . 20))))
                    (,view-win (window-main-window))
                    (,input-win (split-window ,view-win nil 'below)))
               (ignore ,side-win)
               (set-window-buffer ,view-win ,view-buf)
               (set-window-buffer ,input-win ,input-buf)
               (set-window-dedicated-p ,view-win t)
               (select-window ,input-win)
               (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws"))
                         ((symbol-function 'zettel-workspace-window--panel-window)
                          (lambda (kind &rest _)
                            (and (eq kind :view) (get-buffer-window ,view-buf)))))
                 ,@body)))
         (set-window-configuration wconf)
         (dolist (buf (list ,view-buf ,input-buf side-buf))
           (when (buffer-live-p buf) (kill-buffer buf)))))))

(defun zettel-workspace-test-popup--window-shapes ()
  "Return each live window of the frame with its total width and height."
  (mapcar (lambda (win) (list win (window-total-width win) (window-total-height win)))
          (window-list nil 'nomini (frame-first-window))))

(defmacro zettel-workspace-test-popup--capturing-errors (&rest body)
  "Run BODY with every `zettel-workspace--error' record captured, not logged."
  (declare (indent 0))
  `(let ((zettel-workspace-test-popup--errors nil))
     (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                (zettel-workspace-test--record-into zettel-workspace-test-popup--errors)))
       ,@body)))

(defmacro zettel-workspace-test-popup--with-tree (var &rest body)
  "Bind VAR to a fresh temp directory for BODY and delete it afterwards."
  (declare (indent 1))
  `(zettel-workspace-test--with-temp-dir ,var "zettel-workspace-popup-" ,@body))

(defun zettel-workspace-test-popup--seed (dir name content)
  "Write CONTENT into NAME under DIR and return the path."
  (let ((path (expand-file-name name dir)))
    (with-temp-file path (insert content))
    path))

;;;; ---- Files ----

(ert-deftest zettel-workspace-test-popup-open-visits-a-file ()
  "Opening a file yields that file's buffer."
  ;; Arrange
  (zettel-workspace-test-popup--with-tree dir
    (let ((path (zettel-workspace-test-popup--seed dir "notes.txt" "alpha\nbeta\n")))
      ;; Act
      (let ((buffer (zettel-workspace-test-popup--in-frame
                      (zettel-workspace-popup-open path))))
        ;; Assert
        (unwind-protect
            (should (equal (file-truename (buffer-file-name buffer))
                           (file-truename path)))
          (kill-buffer buffer))))))

(ert-deftest zettel-workspace-test-popup-open-shows-the-file-through-the-shared-popup ()
  "The file's buffer is shown through `zettel-workspace-popup-show'."
  ;; Arrange
  (zettel-workspace-test-popup--with-tree dir
    (let ((path (zettel-workspace-test-popup--seed dir "notes.txt" "alpha\n")))
      (zettel-workspace-test--recording-popups
        ;; Act
        (let ((buffer (zettel-workspace-popup-open path)))
          ;; Assert
          (unwind-protect
              (should (equal zettel-workspace-test--popups-shown (list (get-file-buffer path))))
            (kill-buffer buffer)))))))

(ert-deftest zettel-workspace-test-popup-open-goes-to-the-given-line ()
  "LINE is 1-indexed, exactly as `HostOpenInEditor.line' is."
  ;; Arrange
  (zettel-workspace-test-popup--with-tree dir
    (let ((path (zettel-workspace-test-popup--seed dir "notes.txt" "one\ntwo\nthree\n")))
      ;; Act
      (let ((buffer (zettel-workspace-test-popup--in-frame
                      (zettel-workspace-popup-open path 3))))
        ;; Assert
        (unwind-protect
            (should (equal (with-current-buffer buffer
                             (buffer-substring-no-properties
                              (line-beginning-position) (line-end-position)))
                           "three"))
          (kill-buffer buffer))))))

(ert-deftest zettel-workspace-test-popup-open-without-a-line-stays-at-the-top ()
  "No line means the file's top."
  ;; Arrange
  (zettel-workspace-test-popup--with-tree dir
    (let ((path (zettel-workspace-test-popup--seed dir "notes.txt" "one\ntwo\n")))
      ;; Act
      (let ((buffer (zettel-workspace-test-popup--in-frame
                      (zettel-workspace-popup-open path))))
        ;; Assert
        (unwind-protect
            (should (equal (with-current-buffer buffer (point)) (point-min)))
          (kill-buffer buffer))))))

(ert-deftest zettel-workspace-test-popup-open-clamps-a-line-past-the-end ()
  "A stale line hint still opens the file, at its last line."
  ;; Arrange
  (zettel-workspace-test-popup--with-tree dir
    (let ((path (zettel-workspace-test-popup--seed dir "notes.txt" "one\ntwo")))
      ;; Act
      (let ((buffer (zettel-workspace-test-popup--in-frame
                      (zettel-workspace-popup-open path 99))))
        ;; Assert
        (unwind-protect
            (should (equal (with-current-buffer buffer
                             (buffer-substring-no-properties
                              (line-beginning-position) (line-end-position)))
                           "two"))
          (kill-buffer buffer))))))

;;;; ---- Directories ----

(ert-deftest zettel-workspace-test-popup-open-uses-dired-for-a-directory ()
  "A directory opens in dired."
  ;; Arrange
  (zettel-workspace-test-popup--with-tree dir
    ;; Act
    (let ((buffer (zettel-workspace-test-popup--in-frame
                    (zettel-workspace-popup-open dir))))
      ;; Assert
      (unwind-protect
          (should (eq (buffer-local-value 'major-mode buffer) 'dired-mode))
        (kill-buffer buffer)))))

(ert-deftest zettel-workspace-test-popup-open-shows-a-directory-in-the-popup ()
  "The dired buffer for a directory is shown in the popup's window, like a file."
  ;; Arrange
  (zettel-workspace-test-popup--with-tree dir
    ;; Act
    (zettel-workspace-test-popup--in-frame
      (let ((buffer (zettel-workspace-popup-open dir)))
        ;; Assert
        (unwind-protect
            (progn
              (should (zettel-workspace-popup-buffer-p buffer))
              (should (eq (window-buffer (selected-window)) buffer)))
          (kill-buffer buffer))))))

;;;; ---- Refusals ----

(ert-deftest zettel-workspace-test-popup-open-refuses-a-missing-path ()
  "A path that is not there is a refusal, never a new empty buffer."
  ;; Arrange
  (zettel-workspace-test-popup--with-tree dir
    (let ((path (expand-file-name "absent.txt" dir)))
      ;; Act / Assert
      (should-error (zettel-workspace-test-popup--in-frame
                      (zettel-workspace-popup-open path))
                    :type 'user-error))))

(ert-deftest zettel-workspace-test-popup-open-refuses-an-empty-path ()
  "An empty path names nothing to open."
  ;; Act / Assert
  (should-error (zettel-workspace-test-popup--in-frame
                  (zettel-workspace-popup-open ""))
                :type 'user-error))

(ert-deftest zettel-workspace-test-popup-open-logs-a-missing-path ()
  "A missing path's refusal is recorded with the path it named."
  ;; Arrange
  (zettel-workspace-test-popup--with-tree dir
    (let ((path (expand-file-name "absent.txt" dir)))
      ;; Act
      (zettel-workspace-test-popup--capturing-errors
        (ignore-errors (zettel-workspace-popup-open path))
        ;; Assert
        (should (equal zettel-workspace-test-popup--errors
                       (list (format "elisp.popup.open: rejected reason=missing-path path=%s" path))))))))

;;;; ---- Showing a buffer: the window it takes ----

(ert-deftest zettel-workspace-test-popup-show-takes-the-view-window ()
  "The popup is shown in the window the workspace's view held."
  (zettel-workspace-test-popup--with-panels (view-win _input-win _side-win _view-buf _input-buf)
    (with-temp-buffer
      ;; Act
      (let ((win (zettel-workspace-popup-show (current-buffer))))
        ;; Assert
        (should (eq win view-win))
        (should (eq (window-buffer view-win) (current-buffer)))))))

(ert-deftest zettel-workspace-test-popup-show-selects-the-popup ()
  "The popup is focused on open, so `q' reaches it without a window jump."
  (zettel-workspace-test-popup--with-panels (view-win _input-win _side-win _view-buf _input-buf)
    (with-temp-buffer
      ;; Act
      (zettel-workspace-popup-show (current-buffer))
      ;; Assert
      (should (eq (selected-window) view-win)))))

(ert-deftest zettel-workspace-test-popup-show-leaves-the-composer-alone ()
  "The composer's window keeps its buffer."
  (zettel-workspace-test-popup--with-panels (_view-win input-win _side-win _view-buf input-buf)
    (with-temp-buffer
      ;; Act
      (zettel-workspace-popup-show (current-buffer))
      ;; Assert
      (should (eq (window-buffer input-win) input-buf)))))

(ert-deftest zettel-workspace-test-popup-show-moves-and-resizes-no-window ()
  "Every window, the sidebar's included, keeps its size, and none is added."
  (zettel-workspace-test-popup--with-panels (_view-win _input-win _side-win _view-buf _input-buf)
    ;; Arrange
    (let ((before (zettel-workspace-test-popup--window-shapes)))
      (with-temp-buffer
        ;; Act
        (zettel-workspace-popup-show (current-buffer))
        ;; Assert
        (should (equal (zettel-workspace-test-popup--window-shapes) before))))))

(ert-deftest zettel-workspace-test-popup-show-takes-the-selected-window-without-a-view ()
  "With no view shown, the popup takes the selected main-area window."
  (zettel-workspace-test-popup--in-frame
    (with-temp-buffer
      ;; Arrange
      (let ((selected (selected-window)))
        ;; Act / Assert
        (should (eq (zettel-workspace-popup-show (current-buffer)) selected))))))

(ert-deftest zettel-workspace-test-popup-show-leaves-a-selected-side-window-for-the-main-area ()
  "With no view and a side window selected, the popup takes the largest main-area
window."
  (zettel-workspace-test-popup--in-frame
    ;; Arrange
    (let* ((side-buf (generate-new-buffer " *popup-test-side*"))
           (main (selected-window))
           (side (display-buffer-in-side-window side-buf '((side . left)))))
      (unwind-protect
          (with-temp-buffer
            (select-window side)
            (cl-letf (((symbol-function 'zettel-workspace--frontend-largest-main-area-window)
                       (lambda () main)))
              ;; Act / Assert
              (should (eq (zettel-workspace-popup-show (current-buffer)) main))))
        (kill-buffer side-buf)))))

(ert-deftest zettel-workspace-test-popup-show-signals-without-a-main-area-window ()
  "A frame with no main-area window is a broken frame: signal and log."
  (zettel-workspace-test-popup--in-frame
    ;; Arrange
    (with-temp-buffer
      (let ((shown (current-buffer)))
        (cl-letf (((symbol-function 'zettel-workspace-window--side-window-p) (lambda (&rest _) t))
                  ((symbol-function 'zettel-workspace--frontend-largest-main-area-window) (lambda () nil)))
          (zettel-workspace-test-popup--capturing-errors
            ;; Act
            (should-error (zettel-workspace-popup-show shown))
            ;; Assert
            (should (equal zettel-workspace-test-popup--errors
                           (list (format "elisp.popup.host-window: rejected reason=no-main-area-window frame=%S"
                                         (selected-frame)))))
            (should-not (zettel-workspace-popup-buffer-p shown))))))))

(ert-deftest zettel-workspace-test-popup-show-marks-the-buffer ()
  "A shown buffer is an zettel popup."
  (zettel-workspace-test-popup--in-frame
    (with-temp-buffer
      ;; Act
      (zettel-workspace-popup-show (current-buffer))
      ;; Assert
      (should (zettel-workspace-popup-buffer-p (buffer-name))))))

(ert-deftest zettel-workspace-test-popup-show-enables-the-popup-mode ()
  "A shown buffer carries `zettel-workspace-popup-mode', whose map holds `q'."
  (zettel-workspace-test-popup--in-frame
    (with-temp-buffer
      ;; Act
      (zettel-workspace-popup-show (current-buffer))
      ;; Assert
      (should zettel-workspace-popup-mode))))

(ert-deftest zettel-workspace-test-popup-buffer-p-rejects-an-unshown-buffer ()
  "A buffer never shown through the popup is not one."
  (with-temp-buffer
    (should-not (zettel-workspace-popup-buffer-p (buffer-name)))))

(ert-deftest zettel-workspace-test-popup-buffer-p-rejects-a-dead-buffer ()
  "A name that resolves to no live buffer is not a popup."
  (should-not (zettel-workspace-popup-buffer-p "zettel-workspace-test-popup-no-such-buffer")))

(ert-deftest zettel-workspace-test-popup-show-refuses-a-dead-buffer ()
  "A dead buffer is never displayed: the call signals and is logged."
  ;; Arrange
  (let ((buffer (generate-new-buffer "zettel-workspace-test-popup-dead")))
    (kill-buffer buffer)
    (zettel-workspace-test-popup--in-frame
      (let ((before (window-buffer (selected-window))))
        ;; Act
        (zettel-workspace-test-popup--capturing-errors
          (should-error (zettel-workspace-popup-show buffer))
          ;; Assert
          (should (eq (window-buffer (selected-window)) before))
          (should (equal zettel-workspace-test-popup--errors
                         (list (format "elisp.popup.show: rejected reason=dead-buffer buffer=%S" buffer)))))))))

;;;; ---- A popup over a popup ----

(ert-deftest zettel-workspace-test-popup-show-replaces-a-standing-popup-in-its-window ()
  "A second popup takes the first popup's window."
  (zettel-workspace-test-popup--with-panels (view-win _input-win _side-win _view-buf _input-buf)
    ;; Arrange
    (let ((first (generate-new-buffer " *popup-test-first*"))
          (second (generate-new-buffer " *popup-test-second*")))
      (unwind-protect
          (progn
            (zettel-workspace-popup-show first)
            ;; Act / Assert
            (should (eq (zettel-workspace-popup-show second) view-win)))
        (dolist (b (list first second)) (when (buffer-live-p b) (kill-buffer b)))))))

(ert-deftest zettel-workspace-test-popup-show-kills-the-replaced-popup ()
  "The popup a second one replaced is closed, its buffer killed."
  (zettel-workspace-test-popup--with-panels (_view-win _input-win _side-win _view-buf _input-buf)
    ;; Arrange
    (let ((first (generate-new-buffer " *popup-test-first*"))
          (second (generate-new-buffer " *popup-test-second*")))
      (unwind-protect
          (progn
            (zettel-workspace-popup-show first)
            ;; Act
            (zettel-workspace-popup-show second)
            ;; Assert
            (should-not (buffer-live-p first)))
        (dolist (b (list first second)) (when (buffer-live-p b) (kill-buffer b)))))))

(ert-deftest zettel-workspace-test-popup-quit-after-a-replacement-puts-the-view-back ()
  "Closing the replacing popup puts back the view, never the replaced popup."
  (zettel-workspace-test-popup--with-panels (view-win _input-win _side-win view-buf _input-buf)
    ;; Arrange
    (let ((first (generate-new-buffer " *popup-test-first*"))
          (second (generate-new-buffer " *popup-test-second*")))
      (unwind-protect
          (progn
            (zettel-workspace-popup-show first)
            (zettel-workspace-popup-show second)
            ;; Act
            (with-current-buffer second (zettel-workspace-popup-quit))
            ;; Assert
            (should (eq (window-buffer view-win) view-buf)))
        (dolist (b (list first second)) (when (buffer-live-p b) (kill-buffer b)))))))

(ert-deftest zettel-workspace-test-popup-show-again-keeps-what-the-popup-stands-in-for ()
  "Showing the standing popup again leaves it standing in for the view."
  (zettel-workspace-test-popup--with-panels (view-win _input-win _side-win view-buf _input-buf)
    ;; Arrange
    (let ((popup (generate-new-buffer " *popup-test-popup*")))
      (zettel-workspace-popup-show popup)
      ;; Act
      (zettel-workspace-popup-show popup)
      (with-current-buffer popup (zettel-workspace-popup-quit))
      ;; Assert
      (should (eq (window-buffer view-win) view-buf)))))

;;;; ---- Standing in for the view ----

(ert-deftest zettel-workspace-test-popup-standing-in-for-names-the-view-window ()
  "While a popup stands in for the view, the view's old window is answered."
  (zettel-workspace-test-popup--with-panels (view-win _input-win _side-win view-buf _input-buf)
    (with-temp-buffer
      ;; Act
      (zettel-workspace-popup-show (current-buffer))
      ;; Assert
      (should (eq (zettel-workspace-popup-standing-in-for view-buf) view-win)))))

(ert-deftest zettel-workspace-test-popup-standing-in-for-rejects-another-buffer ()
  "A popup stands in only for the buffer its window showed."
  (zettel-workspace-test-popup--with-panels (_view-win _input-win _side-win _view-buf input-buf)
    (with-temp-buffer
      ;; Act
      (zettel-workspace-popup-show (current-buffer))
      ;; Assert
      (should-not (zettel-workspace-popup-standing-in-for input-buf)))))

(ert-deftest zettel-workspace-test-popup-standing-in-for-ends-with-the-popup ()
  "Once the popup closes, nothing stands in for the view."
  (zettel-workspace-test-popup--with-panels (_view-win _input-win _side-win view-buf _input-buf)
    ;; Arrange
    (let ((popup (generate-new-buffer " *popup-test-popup*")))
      (zettel-workspace-popup-show popup)
      ;; Act
      (with-current-buffer popup (zettel-workspace-popup-quit))
      ;; Assert
      (should-not (zettel-workspace-popup-standing-in-for view-buf)))))

;;;; ---- Closing ----

(ert-deftest zettel-workspace-test-popup-quit-puts-the-view-back ()
  "`q' shows the view in its window again."
  (zettel-workspace-test-popup--with-panels (view-win _input-win _side-win view-buf _input-buf)
    ;; Arrange
    (let ((popup (generate-new-buffer " *popup-test-popup*")))
      (zettel-workspace-popup-show popup)
      ;; Act
      (with-current-buffer popup (zettel-workspace-popup-quit))
      ;; Assert
      (should (eq (window-buffer view-win) view-buf)))))

(ert-deftest zettel-workspace-test-popup-quit-restores-the-view-window-dedication ()
  "The view's window is dedicated again, as it was before the popup."
  (zettel-workspace-test-popup--with-panels (view-win _input-win _side-win _view-buf _input-buf)
    ;; Arrange
    (let ((popup (generate-new-buffer " *popup-test-popup*")))
      (zettel-workspace-popup-show popup)
      ;; Act
      (with-current-buffer popup (zettel-workspace-popup-quit))
      ;; Assert
      (should (eq (window-dedicated-p view-win) t)))))

(ert-deftest zettel-workspace-test-popup-quit-kills-the-buffer ()
  "`q' kills the popup's buffer."
  (zettel-workspace-test-popup--with-panels (_view-win _input-win _side-win _view-buf _input-buf)
    ;; Arrange
    (let ((popup (generate-new-buffer " *popup-test-popup*")))
      (zettel-workspace-popup-show popup)
      ;; Act
      (with-current-buffer popup (zettel-workspace-popup-quit))
      ;; Assert
      (should-not (buffer-live-p popup)))))

(ert-deftest zettel-workspace-test-popup-quit-moves-and-resizes-no-window ()
  "After `q' every window has the size it had before the popup."
  (zettel-workspace-test-popup--with-panels (_view-win _input-win _side-win _view-buf _input-buf)
    ;; Arrange
    (let ((before (zettel-workspace-test-popup--window-shapes))
          (popup (generate-new-buffer " *popup-test-popup*")))
      (zettel-workspace-popup-show popup)
      ;; Act
      (with-current-buffer popup (zettel-workspace-popup-quit))
      ;; Assert
      (should (equal (zettel-workspace-test-popup--window-shapes) before)))))

(ert-deftest zettel-workspace-test-popup-killing-the-buffer-puts-the-view-back ()
  "A popup killed by any path, not only `q', puts the view back."
  (zettel-workspace-test-popup--with-panels (view-win _input-win _side-win view-buf _input-buf)
    ;; Arrange
    (let ((popup (generate-new-buffer " *popup-test-popup*")))
      (zettel-workspace-popup-show popup)
      ;; Act
      (kill-buffer popup)
      ;; Assert
      (should (eq (window-buffer view-win) view-buf)))))

(ert-deftest zettel-workspace-test-popup-quit-with-a-dead-view-logs-and-kills ()
  "A view that died under the popup is not put back: the close logs it and still
kills."
  (zettel-workspace-test-popup--with-panels (_view-win _input-win _side-win view-buf _input-buf)
    ;; Arrange
    (let ((popup (generate-new-buffer " *popup-test-popup*"))
          (infos nil))
      (zettel-workspace-popup-show popup)
      (kill-buffer view-buf)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into infos)))
        ;; Act
        (with-current-buffer popup (zettel-workspace-popup-quit)))
      ;; Assert
      (should-not (buffer-live-p popup))
      (should (cl-some (lambda (msg) (string-prefix-p "elisp.popup.put-back: skipped reason=prior-buffer-dead" msg))
                       infos)))))

(ert-deftest zettel-workspace-test-popup-quit-saves-an-edited-file ()
  "Closing a file popup saves its unsaved edits first."
  (zettel-workspace-test-popup--with-tree dir
    (let ((path (zettel-workspace-test-popup--seed dir "notes.txt" "alpha\n")))
      (zettel-workspace-test-popup--in-frame
        ;; Arrange
        (let ((buffer (zettel-workspace-popup-open path)))
          (with-current-buffer buffer
            (goto-char (point-max))
            (insert "beta\n")
            ;; Act
            (zettel-workspace-popup-quit))
          ;; Assert
          (should (equal (with-temp-buffer (insert-file-contents path) (buffer-string))
                         "alpha\nbeta\n")))))))

(ert-deftest zettel-workspace-test-popup-binds-q-in-normal-state ()
  "`q' is bound to the popup quit in Evil normal state on the popup map."
  ;; Arrange
  (let ((bound nil))
    (cl-letf (((symbol-function 'evil-define-key*)
               (lambda (state keymap key def &rest _) (setq bound (list state keymap key def)))))
      ;; Act
      (zettel-workspace-popup--bind-keys)
      ;; Assert
      (should (equal bound (list 'normal zettel-workspace-popup-mode-map "q" #'zettel-workspace-popup-quit))))))

;;; test-popup.el ends here
