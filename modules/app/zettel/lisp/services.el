;;; services.el --- the coordinated runtime restart -*- lexical-binding: t; -*-

;;; Commentary:

;; Owns the coordinated runtime restart: rebuild the stack and the services'
;; binaries, ask the daemon to stop, and bring a fresh one up through
;; daemon.el.
;;
;; THIS FILE DRIVES NO SERVICE MANAGER.  The store, the sidecar and learn
;; are kept running by the platform's service manager (launchd on macOS,
;; systemd --user on Linux), and the DAEMON is the one program that
;; restarts them: at every boot it restarts whichever service is not
;; running the installed build, the store before any shim starts
;; (daemon/internal/deploy/services.go, `Restarter.EnsureCurrent').  So a
;; restart here only has to install the new binaries and replace the
;; daemon; the replacement's boot does the rest, in the one recorded safe
;; order, on either platform.  Emacs once ran launchctl itself and kept
;; its own deployed-fingerprint stamps to decide what to bounce: a second
;; copy of the daemon's logic, and one that could not run on Linux.
;;
;; A SERVICE THE DAEMON COULD NOT RESTART is the daemon's to report: its
;; boot records it at ERROR and each shim raises its own store fault on
;; every surface.  Completion here is the daemon's NEW process identity
;; and nothing else.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'subr-x)

(declare-function zettel-workspace--assert-main-thread "core" (what))
(declare-function zettel-workspace--logfile-path "core" ())

(declare-function zettel-workspace--frontend-artifact-exists-p "daemon" (path))
(declare-function zettel-workspace-daemon--build "daemon" (targets continuation))
(declare-function zettel-workspace-daemon--await-departure "daemon" (on-gone))
(declare-function zettel-workspace-daemon-ensure "daemon" (&optional on-ready))
(declare-function zettel-workspace-daemon-observe-identity "daemon" (conn on-answer on-failure))
(declare-function zettel-workspace-frontend-daemon-stop "daemon" (&optional on-done))
(declare-function zettel-workspace-link-primary "daemon-link" ())
(declare-function zettel-workspace-link-teardown "daemon-link" ())

(defconst zettel-workspace--shim-service-cache-bin
  (expand-file-name ".cache/zettel/bin/" "~")
  "Directory containing the binaries the service manager executes.")

(defconst zettel-workspace--shim-store-binary
  (expand-file-name "shim-store" zettel-workspace--shim-service-cache-bin)
  "Installed shim-store binary.")

(defconst zettel-workspace--shim-sidecar-binary
  (expand-file-name "shim-claude-sidecar"
                    zettel-workspace--shim-service-cache-bin)
  "Installed Claude sidecar binary.")

(defconst zettel-workspace--shim-service-build-targets '("store" "sidecar" "learn")
  "Build-script targets covering the services the service manager runs.
They are outside the build script's default set, so the restart names
them.  The daemon's own boot restarts each one whose running build is
not the installed one (daemon/internal/deploy/services.go).")

;;;; ---- The services' build ----

(cl-defun zettel-workspace--shim-services-build (on-success on-failure)
  "Build the store, sidecar and learn binaries, restarting none of them.
ON-SUCCESS runs once the build landed and both the store's and the
sidecar's binaries are installed; ON-FAILURE receives the build's
diagnostic.  A build that reports success without both binaries is a
broken build, reported as a failure and never as a restart to go on with.

The running services are left as they are: the daemon that boots next
restarts whichever one is not running what was just installed."
  (unless (and (functionp on-success) (functionp on-failure))
    (zettel-workspace--fatal '(:zettel-workspace-central "host service management spans workspaces") "elisp.services.build needs callable continuations"))
  (zettel-workspace--info '(:zettel-workspace-central "host service management spans workspaces")
                    "elisp.services.build-begin targets={targets} store={store} sidecar={sidecar}"
                    :targets (prin1-to-string zettel-workspace--shim-service-build-targets)
                    :store zettel-workspace--shim-store-binary
                    :sidecar zettel-workspace--shim-sidecar-binary)
  ;; The build is ASYNCHRONOUS: the continuation runs from its sentinel.
  (zettel-workspace-daemon--build
   zettel-workspace--shim-service-build-targets
   (lambda (build-failure)
     (if build-failure
         (progn
           (zettel-workspace--error '(:zettel-workspace-central "host service management spans workspaces") "elisp.services.build-failed detail={detail}" :detail build-failure)
           (funcall on-failure build-failure))
       (let ((store-present (zettel-workspace--frontend-artifact-exists-p
                             zettel-workspace--shim-store-binary))
             (sidecar-present (zettel-workspace--frontend-artifact-exists-p
                               zettel-workspace--shim-sidecar-binary)))
         (zettel-workspace--log '(:zettel-workspace-central "host service management spans workspaces")
                          "elisp.services.artifacts store-present={store_present} sidecar-present={sidecar_present}"
                          :store_present (if store-present "t" "nil") :sidecar_present (if sidecar-present "t" "nil"))
         (if (and store-present sidecar-present)
             (funcall on-success)
           (let ((detail (format "shim service build completed without both binaries: store=%s present=%s sidecar=%s present=%s"
                                 zettel-workspace--shim-store-binary (if store-present "t" "nil")
                                 zettel-workspace--shim-sidecar-binary (if sidecar-present "t" "nil"))))
             (zettel-workspace--error '(:zettel-workspace-central "host service management spans workspaces")
                                "elisp.services.build-artifacts-missing detail={detail}" :detail detail)
             (funcall on-failure detail)))))))
  :pending)

;;;; ---- The coordinated runtime restart ----

(cl-defun zettel-workspace--runtime-prepare (on-success on-failure)
  "Rebuild the stack and the services, then replace the daemon.
The order is the dependency order and nothing else: the whole-stack
build, the services' build, then the daemon is ASKED to exit and a fresh
one is ensured, whose boot restarts every service not running what was
just installed.  ON-SUCCESS runs only after every stage completes;
ON-FAILURE receives the first diagnostic and no later stage starts.

Daemon completion requires a health answer carrying a NEW immutable
process identity.  A link cycle, address-file cycle, connection object,
or accepted shutdown request is not completion."
  (zettel-workspace--assert-main-thread "runtime-restart")
  (unless (and (functionp on-success) (functionp on-failure))
    (zettel-workspace--fatal '(:zettel-workspace-central "host service management spans workspaces") "elisp.services.runtime-prepare needs callable continuations"))
  (zettel-workspace--backend-phase
   '(:zettel-workspace-central "host service management spans workspaces")
   "backend restart beginning…")
  (let ((started (float-time))
        (settled nil))
    (cl-labels
        ((fail (detail)
           (unless settled
             (setq settled t)
             (zettel-workspace--error '(:zettel-workspace-central "host service management spans workspaces") "elisp.services.runtime-failed elapsed={elapsed} detail={detail}"
                                :elapsed (format "%.3f" (- (float-time) started)) :detail detail)
             (zettel-workspace--backend-phase
              '(:zettel-workspace-central "host service management spans workspaces")
              "backend restart FAILED: {failed} — full output in {log_file}"
              :failed detail :log_file (zettel-workspace--logfile-path))
             (funcall on-failure detail)))
         (complete (before after)
           (unless settled
             (setq settled t)
             (zettel-workspace--info '(:zettel-workspace-central "host service management spans workspaces")
                               "elisp.services.runtime-complete elapsed={elapsed} old-instance={old_instance} old-pid={old_pid} new-instance={new_instance} new-pid={new_pid} new-build-sha={new_build_sha}"
                               :elapsed (format "%.3f" (- (float-time) started))
                               :old_instance (prin1-to-string (plist-get before :instance-id))
                               :old_pid (prin1-to-string (plist-get before :pid))
                               :new_instance (prin1-to-string (plist-get after :instance-id))
                               :new_pid (prin1-to-string (plist-get after :pid))
                               :new_build_sha (prin1-to-string (plist-get after :build-sha)))
             (zettel-workspace--backend-phase
              '(:zettel-workspace-central "host service management spans workspaces")
              "backend restart complete ({seconds}s)"
                                       :seconds (format "%.1f" (- (float-time) started)))
             (funcall on-success)))
         (replacement-observed (before after)
           (cond
            ((null after)
             (fail "not restarted: the replacement daemon omitted its process identity"))
            ((and before
                  (equal (plist-get before :instance-id)
                         (plist-get after :instance-id)))
             (fail (format "not restarted: daemon instance %s still serves after the link cycle (pid %s, build %s)"
                           (plist-get after :instance-id)
                           (plist-get after :pid)
                           (plist-get after :build-sha))))
            (t
             (complete before after))))
         (replace-daemon (before)
           ;; The stop is a REQUEST — Emacs never kills a daemon.  Every
           ;; terminal outcome is inspected before the link is torn down.
           (zettel-workspace-frontend-daemon-stop
            (lambda (outcome)
              (zettel-workspace--info '(:zettel-workspace-central "host service management spans workspaces")
                                "elisp.services.daemon-stop-outcome arm={arm} reason={reason} before={before}"
                                :arm (prin1-to-string (plist-get outcome :arm))
                                :reason (prin1-to-string (plist-get outcome :reason)) :before (prin1-to-string before))
              (pcase (plist-get outcome :arm)
                (:accepted
                 (zettel-workspace-link-teardown)
                 (zettel-workspace-daemon--await-departure
                  (lambda (gone)
                    (if (not gone)
                        (fail "not restarted: the daemon accepted shutdown but did not depart")
                      (zettel-workspace-daemon-ensure
                       (lambda (conn)
                         (if (null conn)
                             (fail "not restarted: the replacement daemon never came up")
                           (zettel-workspace-daemon-observe-identity
                            conn
                            (lambda (after)
                              (replacement-observed before after))
                            (lambda (detail)
                              (fail (format "not restarted: replacement identity was not observed: %s"
                                            detail)))))))))))
                (:not-restarted
                 (fail (format "not restarted: %s" (plist-get outcome :reason))))
                (arm
                 (fail (format "not restarted: unknown daemon stop outcome %S"
                               arm)))))))
         (build-then-replace (before)
           (condition-case err
               (zettel-workspace-daemon--build
                nil
                (lambda (build-failure)
                  (if build-failure
                      (fail build-failure)
                    ;; A signal raised inside a sentinel-driven continuation
                    ;; has no caller left to catch it: the outer
                    ;; `condition-case' has already returned.
                    (condition-case err
                        (zettel-workspace--shim-services-build
                         (lambda () (replace-daemon before)) #'fail)
                      (error (fail (error-message-string err)))))))
             (error (fail (error-message-string err)))))
         (before-observed (before)
           (zettel-workspace--info '(:zettel-workspace-central "host service management spans workspaces")
                             "elisp.services.runtime-current-identity instance={instance} pid={pid} build-sha={build_sha} legacy={legacy}"
                             :instance (prin1-to-string (plist-get before :instance-id))
                             :pid (prin1-to-string (plist-get before :pid))
                             :build_sha (prin1-to-string (plist-get before :build-sha))
                             :legacy (if before "nil" "t"))
           (build-then-replace before)))
      ;; Resolve the daemon link and its identity before mutating any runtime
      ;; state. A missing link is the exact production defect that used to be
      ;; ignored and turned into a false completion.
      (zettel-workspace-daemon-observe-identity
       (zettel-workspace-link-primary)
       #'before-observed
       (lambda (detail)
         (fail (format "not restarted: current daemon identity was not observed: %s"
                       detail))))
      :pending)))

(defun zettel-workspace-runtime-restart ()
  "Rebuild and restart the whole Zettel runtime.
Build script, then the services' binaries, then the daemon: stop it (a
request, never a kill) and ensure a fresh one, whose boot restarts the
services onto what was built."
  (interactive)
  (zettel-workspace--info '(:zettel-workspace-central "host service management spans workspaces") "elisp.services.runtime-restart-command interactive={interactive}"
                    :interactive (if (called-interactively-p 'interactive) "t" "nil"))
  (zettel-workspace--runtime-prepare
   ;; `zettel-workspace--runtime-prepare' already echoes the completion phase line
   ;; with its elapsed time; a second message would only overwrite it.
   #'ignore
   (lambda (detail)
     (zettel-workspace--warn '(:zettel-workspace-central "host service management spans workspaces") "elisp.services.runtime-restart-failed detail={detail}" :detail detail))))

(provide 'services)

;;; services.el ends here
