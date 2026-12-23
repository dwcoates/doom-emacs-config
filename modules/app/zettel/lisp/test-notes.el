;;; test-notes.el --- ERT tests for notes.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the per-workspace org notes file that survived tasks.el.
;;
;; Run with:
;;   emacs -batch -Q -l ert -l test-notes.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

(defmacro zettel-workspace-test-notes--with-dir (&rest body)
  "Run BODY with `zettel-workspace--notes-dir' pointing at a fresh temp directory.
The directory is removed afterwards, so no test observes another's files."
  (declare (indent 0))
  `(let ((dir (file-name-as-directory
               (make-temp-file "zettel-workspace-notes-test" t))))
     (unwind-protect
         (cl-letf (((symbol-function 'zettel-workspace--notes-dir) (lambda () dir)))
           ,@body)
       (delete-directory dir t))))

;;;; ---- Tests: zettel-workspace--notes-dir ------------------------------------

(ert-deftest zettel-workspace-test-notes-dir-under-state-root ()
  "The notes directory resolves through the global state-file resolver."
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--global-state-file)
               (lambda (relative) (concat "/tmp/state-root/" relative))))
      (should (equal (zettel-workspace--notes-dir) "/tmp/state-root/notes/")))))

;;;; ---- Tests: zettel-workspace--notes-file -----------------------------------

(ert-deftest zettel-workspace-test-notes-file-is-workspace-named ()
  "A workspace's notes file is `<notes dir>/<workspace name>.org'."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-notes--with-dir
      (should (equal (zettel-workspace--notes-file "alpha")
                     (expand-file-name "alpha.org" (zettel-workspace--notes-dir)))))))

(ert-deftest zettel-workspace-test-notes-file-rejects-nil-workspace ()
  "A nil workspace is refused rather than silently defaulted."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-notes--with-dir
      (should-error (zettel-workspace--notes-file nil) :type 'error))))

(ert-deftest zettel-workspace-test-notes-file-rejects-empty-workspace ()
  "An empty-string workspace is refused rather than silently defaulted."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-notes--with-dir
      (should-error (zettel-workspace--notes-file "") :type 'error))))

;;;; ---- Tests: zettel-workspace--notes-ensure ---------------------------------

(ert-deftest zettel-workspace-test-notes-ensure-creates-file ()
  "The notes file is created on first ensure."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-notes--with-dir
      (let ((file (zettel-workspace--notes-ensure "alpha")))
        (should (file-exists-p file))))))

(ert-deftest zettel-workspace-test-notes-ensure-seeds-title-header ()
  "A freshly created notes file carries an org TITLE naming the workspace."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-notes--with-dir
      (let ((file (zettel-workspace--notes-ensure "alpha")))
        (should (string-match-p "^#\\+TITLE: alpha$"
                                (with-temp-buffer
                                  (insert-file-contents file)
                                  (buffer-string))))))))

(ert-deftest zettel-workspace-test-notes-ensure-preserves-existing-content ()
  "Ensure is idempotent: an existing notes file is left untouched."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-notes--with-dir
      (let ((file (zettel-workspace--notes-file "alpha")))
        (make-directory (file-name-directory file) t)
        (with-temp-file file (insert "hand written\n"))
        (zettel-workspace--notes-ensure "alpha")
        (should (equal (with-temp-buffer (insert-file-contents file)
                                         (buffer-string))
                       "hand written\n"))))))

(ert-deftest zettel-workspace-test-notes-ensure-creates-missing-directory ()
  "Ensure creates the notes directory when it does not exist yet."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-notes--with-dir
      (let* ((sub (expand-file-name "deeper/" (zettel-workspace--notes-dir))))
        (cl-letf (((symbol-function 'zettel-workspace--notes-dir) (lambda () sub)))
          (zettel-workspace--notes-ensure "alpha")
          (should (file-directory-p sub)))))))

;;;; ---- Tests: zettel-workspace--notes-install-save-on-kill -------------------

(ert-deftest zettel-workspace-test-notes-save-on-kill-saves-modified-buffer ()
  "Killing a modified notes buffer saves it through the autosave helper."
  (zettel-workspace-test--with-clean-state
    (let ((saved nil))
      (cl-letf (((symbol-function 'zettel-workspace--save-buffer-if-modified)
                 (lambda (buf &rest _) (setq saved (buffer-name buf)) t)))
        (let ((buf (generate-new-buffer "notes-under-test")))
          (zettel-workspace--notes-install-save-on-kill buf "alpha")
          (kill-buffer buf))
        (should (equal saved "notes-under-test"))))))

(ert-deftest zettel-workspace-test-notes-save-on-kill-carries-workspace-to-autosave ()
  "The installed hook preserves its workspace attribution until buffer death."
  ;; Arrange.
  (zettel-workspace-test--with-clean-state
    (let ((saved-workspace nil))
      (cl-letf (((symbol-function 'zettel-workspace--save-buffer-if-modified)
                 (lambda (_buf &optional ws _aggregate-p)
                   (setq saved-workspace ws)
                   t)))
        (let ((buf (generate-new-buffer "notes-workspace-under-test")))
          (zettel-workspace--notes-install-save-on-kill buf "alpha")
          ;; Act.
          (kill-buffer buf))
        ;; Assert.
        (should (equal saved-workspace "alpha"))))))

;;;; ---- Tests: zettel-workspace-notes-open ------------------------------------

(ert-deftest zettel-workspace-test-notes-open-visits-current-workspace-file ()
  "Open visits the notes file of the CURRENT workspace."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-notes--with-dir
      (let ((visited nil))
        (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "alpha"))
                  ;; The ONE shared editor-popup subroutine is what notes
                  ;; opens through; a local `find-file' here would be the
                  ;; divergence the shared-subroutine rule forbids.
                  ((symbol-function 'zettel-workspace-popup-open)
                   (lambda (file &optional _line)
                     (setq visited file)
                     (find-file-noselect file))))
          (zettel-workspace-notes-open)
          (should (equal visited
                         (expand-file-name "alpha.org" (zettel-workspace--notes-dir)))))))))

(ert-deftest zettel-workspace-test-notes-open-seeds-the-file ()
  "Open seeds the notes file before visiting it."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-notes--with-dir
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "alpha"))
                ((symbol-function 'find-file) (lambda (&rest _) nil)))
        (zettel-workspace-notes-open)
        (should (file-exists-p (zettel-workspace--notes-file "alpha")))))))

(ert-deftest zettel-workspace-test-notes-open-rejects-absent-workspace ()
  "Open refuses when there is no current workspace to key the notes by."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-notes--with-dir
      (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () nil))
                ((symbol-function 'find-file) (lambda (&rest _) nil)))
        (should-error (zettel-workspace-notes-open) :type 'user-error)))))

(ert-deftest zettel-workspace-test-notes-open-is-interactive ()
  "`zettel-workspace-notes-open' is a user-facing command."
  (should (commandp 'zettel-workspace-notes-open)))

(provide 'test-notes)
;;; test-notes.el ends here
