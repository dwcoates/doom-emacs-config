;;; test-home.el --- ERT tests for home.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Every assertion is made against proto/vocab/home.json, the contract the
;; other runtimes' resolvers are asserted against too.

;;; Code:

(require 'ert)
(load (expand-file-name "test-helpers.el" (file-name-directory (or load-file-name buffer-file-name))) nil t)

(defun zettel-test-home--platform (name)
  "Return the `system-type' of the contract's platform NAME."
  (pcase name ("darwin" 'darwin) ("linux" 'gnu/linux) (_ (intern name))))

(defun zettel-test-home--cases ()
  "Return the contract's cases, each a hash table."
  (append (zettel-workspace-vocab-read "home.json" "cases") nil))

(defmacro zettel-test-home--with-case (case &rest body)
  "Run BODY as the user, platform and environment CASE names."
  (declare (indent 1))
  `(let ((system-type (zettel-test-home--platform (gethash "platform" ,case)))
         (process-environment (append (list (concat "ZETTEL_HOME=" (gethash "env" ,case))
                                            (concat "HOME=" (gethash "user_home" ,case)))
                                      process-environment)))
     ,@body))

(ert-deftest zettel-test-home-variables-are-the-contracts ()
  "The environment variables and the state directory are the contract's."
  (should (equal zettel-home-env (zettel-workspace-vocab-read "home.json" "home_env")))
  (should (equal zettel-home-state-env (zettel-workspace-vocab-read "home.json" "state_env"))))

(ert-deftest zettel-test-home-resolves-every-case ()
  "Each case names its home and label suffix."
  (dolist (case (zettel-test-home--cases))
    (unless (gethash "refused" case)
      (ert-info ((gethash "name" case))
        (zettel-test-home--with-case case
          (should (equal (zettel-home) (gethash "home" case)))
          (should (equal (zettel-home-label-suffix) (gethash "label_suffix" case))))))))

(ert-deftest zettel-test-home-refuses-every-refused-case ()
  "Each refused case signals."
  (dolist (case (zettel-test-home--cases))
    (when (gethash "refused" case)
      (ert-info ((gethash "name" case))
        (zettel-test-home--with-case case (should-error (zettel-home)))))))

(ert-deftest zettel-test-home-names-a-path-beneath-it ()
  "A path is joined beneath the home."
  (let ((process-environment (cons "ZETTEL_HOME=/h/" process-environment)))
    (should (equal (zettel-home "bin/") "/h/bin/"))))

(ert-deftest zettel-test-home-state-dir-is-in-the-home ()
  "The state directory is the contract's, in the home."
  (let ((process-environment (append '("ZETTEL_HOME=/h" "ZETTEL_STATE_DIR") process-environment)))
    (should (equal (zettel-home-state-dir)
                   (concat "/h/" (zettel-workspace-vocab-read "home.json" "state_dir"))))))

(ert-deftest zettel-test-home-state-dir-follows-its-own-variable ()
  "ZETTEL_STATE_DIR names the state directory itself."
  (let ((process-environment (cons "ZETTEL_STATE_DIR=/s" process-environment)))
    (should (equal (zettel-home-state-dir) "/s"))))

(ert-deftest zettel-test-home-state-dir-refuses-a-relative-one ()
  "A relative ZETTEL_STATE_DIR is refused."
  (let ((process-environment (cons "ZETTEL_STATE_DIR=s" process-environment)))
    (should-error (zettel-home-state-dir))))

;; Emacs's own server name, declared so the tests bind it dynamically.
(defvar server-name)

(ert-deftest zettel-test-home-default-keeps-the-servers-name ()
  "The platform's own home leaves Emacs's server under its usual name."
  (let ((process-environment (append '("ZETTEL_HOME") process-environment))
        (server-name "server"))
    (zettel-home-name-server)
    (should (equal server-name "server"))))

(ert-deftest zettel-test-home-another-homes-server-has-its-own-name ()
  "Another home's Emacs serves under a name of its own."
  (let ((process-environment (cons "ZETTEL_HOME=/srv/z2" process-environment))
        (server-name "server"))
    (zettel-home-name-server)
    (should (equal server-name (concat "server" (zettel-home-label-suffix))))))

(provide 'test-home)

;;; test-home.el ends here
