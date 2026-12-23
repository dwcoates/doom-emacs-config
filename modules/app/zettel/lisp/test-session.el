;;; test-session.el --- Tests for session.el -*- lexical-binding: t; -*-

;;; Commentary:

;; What is left of sessions in Emacs: the two finish-edge reactions whose
;; knowledge only this process has (desktop focus, magit buffers) and the
;; model preferences a creation carries onto the wire.  The command
;; assembly, config-dir and permission-flag computation, display-state
;; save/load and session-id bookkeeping are the daemon's now, and their
;; tests went with them.
;;
;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-session.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Reaction (2): the magit refresh ----

(defmacro zettel-workspace-test-session--with-magit (var &rest body)
  "Run BODY with `magit-refresh' counted onto VAR."
  (declare (indent 1))
  `(let ((,var 0))
     (cl-letf (((symbol-function 'magit-refresh) (lambda () (cl-incf ,var))))
       ,@body)))

(ert-deftest zettel-workspace-test-session-magit-refresh-hits-a-matching-buffer ()
  "A magit-status buffer on the workspace's directory is refreshed."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((dir (make-temp-file "zettel-workspace-session-" t)))
      (unwind-protect
          (zettel-workspace-test-session--with-magit refreshed
            (with-temp-buffer
              (setq-local default-directory (file-name-as-directory dir))
              (setq-local major-mode 'magit-status-mode)
              ;; Act
              (zettel-workspace--refresh-magit-status-for-dir dir nil)
              ;; Assert
              (should (equal refreshed 1))))
        (delete-directory dir t)))))

(ert-deftest zettel-workspace-test-session-magit-refresh-skips-a-foreign-buffer ()
  "A status buffer on another repository is left alone."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((dir (make-temp-file "zettel-workspace-session-" t))
          (other (make-temp-file "zettel-workspace-other-" t)))
      (unwind-protect
          (zettel-workspace-test-session--with-magit refreshed
            (with-temp-buffer
              (setq-local default-directory (file-name-as-directory other))
              (setq-local major-mode 'magit-status-mode)
              ;; Act
              (zettel-workspace--refresh-magit-status-for-dir dir nil)
              ;; Assert
              (should (equal refreshed 0))))
        (delete-directory dir t)
        (delete-directory other t)))))

(ert-deftest zettel-workspace-test-session-magit-refresh-skips-a-non-magit-buffer ()
  "An ordinary buffer in the worktree is not a status buffer."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((dir (make-temp-file "zettel-workspace-session-" t)))
      (unwind-protect
          (zettel-workspace-test-session--with-magit refreshed
            (with-temp-buffer
              (setq-local default-directory (file-name-as-directory dir))
              ;; Act
              (zettel-workspace--refresh-magit-status-for-dir dir nil)
              ;; Assert
              (should (equal refreshed 0))))
        (delete-directory dir t)))))

(ert-deftest zettel-workspace-test-session-magit-refresh-without-a-directory-is-a-noop ()
  "No directory means nothing to refresh — not an error."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-session--with-magit refreshed
      ;; Act
      (zettel-workspace--refresh-magit-status-for-dir nil nil)
      ;; Assert
      (should (equal refreshed 0)))))

