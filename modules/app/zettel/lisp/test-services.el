;;; test-services.el --- ERT tests for Zettel services.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-services.el -f ert-run-tests-batch-and-exit
;;
;; NO build, NO service, NO daemon.  Every external boundary this file
;; reaches — the artifact probe and the build script — is registered in
;; `zettel-workspace--external-boundary-functions' and stubbed below; the
;; harness's guard fails any test that misses one.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Harness ----

(defvar zettel-workspace-test-services--build-failure nil
  "What the stubbed build answers: nil for success, a detail string else.")

(defvar zettel-workspace-test-services--artifacts-present t
  "What the stubbed artifact probe answers for every binary.")

(defvar zettel-workspace-test-services--builds nil
  "Build invocations, newest first: the TARGETS argument.")

(defvar zettel-workspace-test-services--daemon-stops 0
  "How many daemon stops were requested.")

(defvar zettel-workspace-test-services--daemon-stop-outcome '(:arm :accepted)
  "What the stubbed daemon stop reports to its continuation.")

(defvar zettel-workspace-test-services--daemon-departed t
  "What the stubbed daemon departure wait reports.")

(defvar zettel-workspace-test-services--daemon-current-identity nil
  "Identity observed before the stop.")

(defvar zettel-workspace-test-services--daemon-current-conn 'current-connection
  "The connection returned by the stubbed primary-link lookup.")

(defvar zettel-workspace-test-services--daemon-replacement-identity nil
  "Identity observed from the ensured replacement.")

(defvar zettel-workspace-test-services--daemon-ensures 0
  "How many daemon ensures were requested.")

(defvar zettel-workspace-test-services--daemon-conn 'the-connection
  "What the stubbed daemon ensure hands its continuation.")

(defvar zettel-workspace-test-services--teardowns 0
  "How many link teardowns ran.")

(defvar zettel-workspace-test-services--logs nil
  "Captured `(LEVEL . TEXT)' log entries, newest first.")

(defun zettel-workspace-test-services--logged-p (level substring)
  "Return non-nil when a LEVEL entry containing SUBSTRING was recorded."
  (seq-some (lambda (entry)
              (and (eq (car entry) level)
                   (string-search substring (cdr entry))))
            zettel-workspace-test-services--logs))

(defmacro zettel-workspace-test-services--with-harness (&rest body)
  "Run BODY with services.el's whole world faked and its state reset."
  (declare (indent 0))
  `(let ((zettel-workspace-test-services--build-failure nil)
         (zettel-workspace-test-services--artifacts-present t)
         (zettel-workspace-test-services--builds nil)
         (zettel-workspace-test-services--daemon-stops 0)
         (zettel-workspace-test-services--daemon-stop-outcome '(:arm :accepted))
         (zettel-workspace-test-services--daemon-departed t)
         (zettel-workspace-test-services--daemon-current-identity
          '(:instance-id "daemon-old" :pid 4101 :build-sha "old-build"))
         (zettel-workspace-test-services--daemon-current-conn 'current-connection)
         (zettel-workspace-test-services--daemon-replacement-identity
          '(:instance-id "daemon-new" :pid 4102 :build-sha "new-build"))
         (zettel-workspace-test-services--daemon-ensures 0)
         (zettel-workspace-test-services--daemon-conn 'the-connection)
         (zettel-workspace-test-services--teardowns 0)
         (zettel-workspace-test-services--logs nil))
     (cl-letf (((symbol-function 'zettel-workspace--frontend-artifact-exists-p)
                (lambda (_p) zettel-workspace-test-services--artifacts-present))
               ((symbol-function 'zettel-workspace-daemon--build)
                (lambda (targets continuation)
                  (push targets zettel-workspace-test-services--builds)
                  (funcall continuation zettel-workspace-test-services--build-failure)))
               ((symbol-function 'zettel-workspace-frontend-daemon-stop)
                (lambda (&optional on-done)
                  (setq zettel-workspace-test-services--daemon-stops
                        (1+ zettel-workspace-test-services--daemon-stops))
                  (when on-done
                    (funcall on-done zettel-workspace-test-services--daemon-stop-outcome))))
               ((symbol-function 'zettel-workspace-daemon--await-departure)
                (lambda (on-gone)
                  (funcall on-gone zettel-workspace-test-services--daemon-departed)))
               ((symbol-function 'zettel-workspace-daemon-ensure)
                (lambda (&optional on-ready)
                  (setq zettel-workspace-test-services--daemon-ensures
                        (1+ zettel-workspace-test-services--daemon-ensures))
                  (when on-ready (funcall on-ready zettel-workspace-test-services--daemon-conn))))
               ((symbol-function 'zettel-workspace-daemon-observe-identity)
                (lambda (conn on-answer on-failure)
                  (if (null conn)
                      (funcall on-failure "no daemon link is available")
                    (funcall on-answer
                             (if (eq conn 'current-connection)
                                 zettel-workspace-test-services--daemon-current-identity
                               zettel-workspace-test-services--daemon-replacement-identity)))))
               ((symbol-function 'zettel-workspace-link-primary)
                (lambda () zettel-workspace-test-services--daemon-current-conn))
               ((symbol-function 'zettel-workspace-link-teardown)
                (lambda ()
                  (setq zettel-workspace-test-services--teardowns
                        (1+ zettel-workspace-test-services--teardowns))))
               ((symbol-function 'zettel-workspace--assert-main-thread) (lambda (_what) nil))
               ((symbol-function 'zettel-workspace--emit-backend-phase) (lambda (&rest _) nil))
               ((symbol-function 'message) (lambda (&rest _) nil))
               ((symbol-function 'zettel-workspace--emit-log)
                (lambda (_ws fmt &rest args)
                  (push (cons :log (zettel-workspace-log-site-render fmt args))
                        zettel-workspace-test-services--logs)))
               ((symbol-function 'zettel-workspace--emit-info)
                (lambda (_ws fmt &rest args)
                  (push (cons :info (zettel-workspace-log-site-render fmt args))
                        zettel-workspace-test-services--logs)))
               ((symbol-function 'zettel-workspace--emit-warn)
                (lambda (_ws fmt &rest args)
                  (push (cons :warn (zettel-workspace-log-site-render fmt args))
                        zettel-workspace-test-services--logs)))
               ((symbol-function 'zettel-workspace--emit-error)
                (lambda (_ws fmt &rest args)
                  (push (cons :error (zettel-workspace-log-site-render fmt args))
                        zettel-workspace-test-services--logs))))
       ,@body)))

;;;; ---- The services' build ----

(ert-deftest zettel-workspace-test-services-build-builds-only-the-service-targets ()
  "The services' build names the store, the sidecar and learn, and nothing else."
  (zettel-workspace-test-services--with-harness
    ;; Arrange / Act
    (zettel-workspace--shim-services-build #'ignore #'ignore)
    ;; Assert
    (should (equal zettel-workspace-test-services--builds '(("store" "sidecar" "learn"))))))

(ert-deftest zettel-workspace-test-services-build-succeeds-once-both-binaries-are-installed ()
  "A landed build with the store's and the sidecar's binaries is success."
  (zettel-workspace-test-services--with-harness
    ;; Arrange
    (let ((done nil) (failure :unset))
      ;; Act
      (zettel-workspace--shim-services-build (lambda () (setq done t))
                                       (lambda (detail) (setq failure detail)))
      ;; Assert
      (should done)
      (should (eq failure :unset)))))

(ert-deftest zettel-workspace-test-services-build-failure-reaches-the-continuation ()
  "The build's diagnostic is what the coordinator reports, logged at ERROR."
  (zettel-workspace-test-services--with-harness
    ;; Arrange
    (let ((done nil) (failure :unset))
      (setq zettel-workspace-test-services--build-failure "build failed (exit 2)")
      ;; Act
      (zettel-workspace--shim-services-build (lambda () (setq done t))
                                       (lambda (detail) (setq failure detail)))
      ;; Assert
      (should-not done)
      (should (equal failure "build failed (exit 2)"))
      (should (zettel-workspace-test-services--logged-p
               :error "elisp.services.build-failed detail=build failed (exit 2)")))))

(ert-deftest zettel-workspace-test-services-build-without-its-binaries-is-a-failure ()
  "A build that reports success and installed no binary is a broken build."
  (zettel-workspace-test-services--with-harness
    ;; Arrange
    (let ((done nil) (failure :unset))
      (setq zettel-workspace-test-services--artifacts-present nil)
      ;; Act
      (zettel-workspace--shim-services-build (lambda () (setq done t))
                                       (lambda (detail) (setq failure detail)))
      ;; Assert
      (should-not done)
      (should (string-match-p "completed without both binaries" failure))
      (should (zettel-workspace-test-services--logged-p
               :error "elisp.services.build-artifacts-missing")))))

(ert-deftest zettel-workspace-test-services-build-needs-callable-continuations ()
  "A continuation that is not a function is a caller's bug, refused at once."
  (zettel-workspace-test-services--with-harness
    ;; Arrange / Act / Assert
    (should-error (zettel-workspace--shim-services-build nil #'ignore))
    (should (null zettel-workspace-test-services--builds))))

(ert-deftest zettel-workspace-test-services-emacs-drives-no-service-manager ()
  "The daemon restarts the services; this file keeps no launchctl of its own."
  ;; Arrange / Act / Assert
  (dolist (retired '(zettel-workspace--launchctl-call
                     zettel-workspace--shim-services-launchctl
                     zettel-workspace--shim-services-assert-launchd-loaded
                     zettel-workspace--shim-services-build-and-bounce
                     zettel-workspace--shim-service-needs-bounce-p
                     zettel-workspace--shim-store-after-ready))
    (should-not (fboundp retired))))

;;;; ---- The coordinated runtime restart ----

(ert-deftest zettel-workspace-test-services-runtime-restart-builds-the-whole-stack ()
  "The daemon's own build comes before the services', and covers everything."
  (zettel-workspace-test-services--with-harness
    ;; Arrange / Act
    (zettel-workspace--runtime-prepare #'ignore #'ignore)
    ;; Assert
    (should (member nil zettel-workspace-test-services--builds))))

(ert-deftest zettel-workspace-test-services-runtime-restart-builds-the-services-after-the-stack ()
  "The services' binaries are installed before the daemon is replaced."
  (zettel-workspace-test-services--with-harness
    ;; Arrange / Act
    (zettel-workspace--runtime-prepare #'ignore #'ignore)
    ;; Assert: newest first, so the services' build came second.
    (should (equal zettel-workspace-test-services--builds
                   '(("store" "sidecar" "learn") nil)))))

(ert-deftest zettel-workspace-test-services-runtime-restart-without-the-binaries-stops-nothing ()
  "A services build that installed nothing must not take the daemon down."
  (zettel-workspace-test-services--with-harness
    ;; Arrange
    (let ((failure :unset))
      (setq zettel-workspace-test-services--artifacts-present nil)
      ;; Act
      (zettel-workspace--runtime-prepare #'ignore (lambda (detail) (setq failure detail)))
      ;; Assert
      (should (string-match-p "completed without both binaries" failure))
      (should (= zettel-workspace-test-services--daemon-stops 0)))))

(ert-deftest zettel-workspace-test-services-runtime-restart-asks-the-daemon-to-stop ()
  "EMACS NEVER KILLS A DAEMON, not even during its own restart."
  (zettel-workspace-test-services--with-harness
    ;; Arrange / Act
    (zettel-workspace--runtime-prepare #'ignore #'ignore)
    ;; Assert
    (should (= zettel-workspace-test-services--daemon-stops 1))))

(ert-deftest zettel-workspace-test-services-runtime-restart-tears-the-link-down ()
  "The stopped daemon's link must not survive as a corpse to send over."
  (zettel-workspace-test-services--with-harness
    ;; Arrange / Act
    (zettel-workspace--runtime-prepare #'ignore #'ignore)
    ;; Assert
    (should (= zettel-workspace-test-services--teardowns 1))))

(ert-deftest zettel-workspace-test-services-runtime-restart-ensures-a-replacement ()
  "The ensure is what brings the fresh daemon up."
  (zettel-workspace-test-services--with-harness
    ;; Arrange / Act
    (zettel-workspace--runtime-prepare #'ignore #'ignore)
    ;; Assert
    (should (= zettel-workspace-test-services--daemon-ensures 1))))

(ert-deftest zettel-workspace-test-services-runtime-restart-completes ()
  "A newly identified daemon process is terminal restart completion."
  (zettel-workspace-test-services--with-harness
    ;; Arrange
    (let ((done nil))
      ;; Act
      (zettel-workspace--runtime-prepare (lambda () (setq done t)) #'ignore)
      ;; Assert
      (should done))))

(ert-deftest zettel-workspace-test-services-runtime-restart-rejects-the-same-instance-after-a-link-cycle ()
  "A down/up link cycle to one daemon process is not a completed restart."
  (zettel-workspace-test-services--with-harness
    ;; Arrange.
    (let ((done nil)
          (failure nil))
      (setq zettel-workspace-test-services--daemon-replacement-identity
            zettel-workspace-test-services--daemon-current-identity)
      ;; Act.
      (zettel-workspace--runtime-prepare (lambda () (setq done t))
                                   (lambda (detail) (setq failure detail)))
      ;; Assert.
      (should-not done)
      (should (string-match-p "not restarted: daemon instance daemon-old still serves"
                              failure)))))

(ert-deftest zettel-workspace-test-services-runtime-restart-surfaces-a-deferred-daemon-reason ()
  "A daemon-side deferral is a reasoned non-restart, never completion."
  (zettel-workspace-test-services--with-harness
    ;; Arrange.
    (let ((failure nil))
      (setq zettel-workspace-test-services--daemon-stop-outcome
            '(:arm :not-restarted
              :reason "shutdown deferred until workspace alpha is free"))
      ;; Act.
      (zettel-workspace--runtime-prepare #'ignore
                                   (lambda (detail) (setq failure detail)))
      ;; Assert.
      (should (equal failure
                     "not restarted: shutdown deferred until workspace alpha is free"))
      (should (= zettel-workspace-test-services--teardowns 0))
      (should (= zettel-workspace-test-services--daemon-ensures 0)))))

(ert-deftest zettel-workspace-test-services-runtime-restart-without-a-link-mutates-nothing ()
  "A missing daemon link fails before any build or service mutation begins."
  (zettel-workspace-test-services--with-harness
    ;; Arrange.
    (let ((failure nil))
      (setq zettel-workspace-test-services--daemon-current-conn nil)
      ;; Act.
      (zettel-workspace--runtime-prepare #'ignore
                                   (lambda (detail) (setq failure detail)))
      ;; Assert.
      (should (equal failure
                     "not restarted: current daemon identity was not observed: no daemon link is available"))
      (should (null zettel-workspace-test-services--builds))
      (should (= zettel-workspace-test-services--daemon-stops 0)))))

(ert-deftest zettel-workspace-test-services-runtime-restart-fails-without-a-replacement ()
  "A replacement that never comes up is a failed restart, not a quiet one."
  (zettel-workspace-test-services--with-harness
    ;; Arrange
    (let ((failure :unset))
      (setq zettel-workspace-test-services--daemon-conn nil)
      ;; Act
      (zettel-workspace--runtime-prepare #'ignore (lambda (detail) (setq failure detail)))
      ;; Assert
      (should (stringp failure)))))

(ert-deftest zettel-workspace-test-services-runtime-restart-build-failure-stops-nothing ()
  "A build that failed must not take the running daemon down with it."
  (zettel-workspace-test-services--with-harness
    ;; Arrange
    (setq zettel-workspace-test-services--build-failure "build failed (exit 2)")
    ;; Act
    (zettel-workspace--runtime-prepare #'ignore #'ignore)
    ;; Assert
    (should (= zettel-workspace-test-services--daemon-stops 0))))

(ert-deftest zettel-workspace-test-services-runtime-restart-command-reports-a-failure ()
  "The interactive restart records why it failed rather than dying silently."
  (zettel-workspace-test-services--with-harness
    ;; Arrange
    (setq zettel-workspace-test-services--build-failure "build failed (exit 2)")
    ;; Act
    (zettel-workspace-runtime-restart)
    ;; Assert
    (should (zettel-workspace-test-services--logged-p
             :warn "elisp.services.runtime-restart-failed"))))

(provide 'test-services)

;;; test-services.el ends here
