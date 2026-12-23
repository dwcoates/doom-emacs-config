;;; test-webview-recovery.el --- ERT tests for webview-recovery.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Every workspace's slot and page, made ahead of the look in one immediate
;; pass: eligibility, the pass itself, its quit deferral, the focus park that
;; holds only the HOST's creation, and the link-up and roster edges that run
;; it.
;;
;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-webview-recovery.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Harness ----

(defvar zettel-workspace-test-wr--mounted nil
  "Workspaces the pass asked frontend.el to pre-create, newest first.")

(defmacro zettel-workspace-test-wr--with-pass (&rest body)
  "Run BODY with the mount recorded."
  (declare (indent 0))
  `(zettel-workspace-test--with-clean-state
     (let ((zettel-workspace-test-wr--mounted nil))
       (cl-letf (((symbol-function 'zettel-workspace--frontend-precreate-webview)
                  (lambda (ws) (push ws zettel-workspace-test-wr--mounted) :created))
                 ((symbol-function 'zettel-workspace--panels-on-view-created) #'ignore))
         ,@body))))

(defmacro zettel-workspace-test-wr--eligible (names &rest body)
  "Run BODY with exactly NAMES answering the pre-creation eligibility test."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace--frontend-precreate-refusal)
              (lambda (ws) (if (member ws ,names) nil :not-live)))
             ((symbol-function 'zettel-workspace--live-ws-names)
              (lambda () ,names)))
     ,@body))

(defmacro zettel-workspace-test-wr--logging (logged &rest body)
  "Run BODY collecting every INFO record's text into LOGGED, newest first."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace--emit-info)
              (zettel-workspace-test--record-into ,logged)))
     ,@body))

(defun zettel-workspace-test-wr--said-p (logged &rest parts)
  "Non-nil when a text of LOGGED holds every one of PARTS."
  (seq-some (lambda (text) (seq-every-p (lambda (part) (string-search part text)) parts))
            logged))

;;;; ---- Eligibility ----

(ert-deftest zettel-workspace-test-wr-needed-p-follows-the-mounts-own-refusal ()
  "The pass asks the SAME question the mount does, so they cannot disagree."
  ;; Arrange
  (zettel-workspace-test-wr--with-pass
    (zettel-workspace-test-wr--eligible '("alpha")
      ;; Act / Assert
      (should (zettel-workspace--webview-precreate-needed-p "alpha")))))

(ert-deftest zettel-workspace-test-wr-a-refused-workspace-is-not-needed ()
  "A workspace the mount would refuse is never made."
  ;; Arrange
  (zettel-workspace-test-wr--with-pass
    (zettel-workspace-test-wr--eligible '("alpha")
      ;; Act / Assert
      (should-not (zettel-workspace--webview-precreate-needed-p "beta")))))

(ert-deftest zettel-workspace-test-wr-missing-lists-only-eligible-workspaces ()
  "The owed set is the live workspaces the mount would accept."
  ;; Arrange
  (zettel-workspace-test-wr--with-pass
    (cl-letf (((symbol-function 'zettel-workspace--live-ws-names)
               (lambda () '("alpha" "beta")))
              ((symbol-function 'zettel-workspace--frontend-precreate-refusal)
               (lambda (ws) (if (equal ws "alpha") nil :already-mounted))))
      ;; Act / Assert
      (should (equal (zettel-workspace--webview-precreate-missing) '("alpha"))))))

;;;; ---- The pass ----

(ert-deftest zettel-workspace-test-wr-the-pass-makes-every-owed-workspace ()
  "Every owed workspace gets its slot and page in the one pass."
  ;; Arrange
  (zettel-workspace-test-wr--with-pass
    (zettel-workspace-test-wr--eligible '("alpha" "beta")
      ;; Act
      (zettel-workspace-webview-precreate-all)
      ;; Assert
      (should (equal (reverse zettel-workspace-test-wr--mounted) '("alpha" "beta"))))))

(ert-deftest zettel-workspace-test-wr-the-pass-answers-how-many-it-made ()
  "The pass reports the pages it made."
  ;; Arrange
  (zettel-workspace-test-wr--with-pass
    (zettel-workspace-test-wr--eligible '("alpha" "beta")
      ;; Act / Assert
      (should (= 2 (zettel-workspace-webview-precreate-all))))))

(ert-deftest zettel-workspace-test-wr-the-pass-makes-nothing-when-nothing-is-owed ()
  "Every page already made means the pass owes no work."
  ;; Arrange
  (zettel-workspace-test-wr--with-pass
    (zettel-workspace-test-wr--eligible '()
      ;; Act
      (zettel-workspace-webview-precreate-all)
      ;; Assert
      (should (null zettel-workspace-test-wr--mounted)))))

(ert-deftest zettel-workspace-test-wr-a-failing-mount-does-not-cost-the-rest ()
  "One workspace's failure must not cost the others their pages."
  ;; Arrange
  (zettel-workspace-test-wr--with-pass
    (zettel-workspace-test-wr--eligible '("alpha" "beta")
      (cl-letf (((symbol-function 'zettel-workspace--frontend-precreate-webview)
                 (lambda (ws)
                   (when (equal ws "alpha") (error "mount blew up"))
                   (push ws zettel-workspace-test-wr--mounted))))
        ;; Act
        (zettel-workspace-webview-precreate-all))
      ;; Assert
      (should (equal zettel-workspace-test-wr--mounted '("beta"))))))

(ert-deftest zettel-workspace-test-wr-a-failing-mount-is-warned-about ()
  "A mount that signals is recorded at WARN, never swallowed."
  ;; Arrange
  (zettel-workspace-test-wr--with-pass
    (zettel-workspace-test-wr--eligible '("alpha")
      (let (warned)
        (cl-letf (((symbol-function 'zettel-workspace--frontend-precreate-webview)
                   (lambda (_ws) (error "mount blew up")))
                  ((symbol-function 'zettel-workspace--emit-warn)
                   (zettel-workspace-test--record-into warned)))
          ;; Act
          (zettel-workspace-webview-precreate-all))
        ;; Assert
        (should (zettel-workspace-test-wr--said-p warned "outcome=failed"))))))

(ert-deftest zettel-workspace-test-wr-a-created-view-is-announced-to-the-panels ()
  "Each created view is handed to the panels, whose restore may await it."
  ;; Arrange
  (zettel-workspace-test-wr--with-pass
    (zettel-workspace-test-wr--eligible '("alpha")
      (let (announced)
        (cl-letf (((symbol-function 'zettel-workspace--panels-on-view-created)
                   (lambda (ws) (push ws announced))))
          ;; Act
          (zettel-workspace-webview-precreate-all))
        ;; Assert
        (should (equal announced '("alpha")))))))

(ert-deftest zettel-workspace-test-wr-a-made-page-is-recorded ()
  "Each made page is recorded by its workspace."
  ;; Arrange
  (zettel-workspace-test-wr--with-pass
    (zettel-workspace-test-wr--eligible '("alpha")
      (let (logged)
        (zettel-workspace-test-wr--logging logged
          ;; Act
          (zettel-workspace-webview-precreate-all))
        ;; Assert
        (should (zettel-workspace-test-wr--said-p logged "precreate-created ws=alpha"))))))

;;;; ---- The pass's quit deferral ----
;;
;; A pass can run at the same instant a keypress arrives, so it is a place a
;; real `C-g' can land while Emacs is busy rather than waiting in a read.

(ert-deftest zettel-workspace-test-wr-the-pass-defers-a-quit-that-lands-in-it ()
  "A C-g arriving inside a pass is held for the command loop, not taken here."
  ;; Arrange
  (zettel-workspace-test-wr--with-pass
    (cl-letf (((symbol-function 'zettel-workspace--webview-precreate-pass)
               (lambda () (setq quit-flag t) 0)))
      ;; Act / Assert
      (should (zettel-workspace-test--quit-deferred-p
                (zettel-workspace-webview-precreate-all))))))

(ert-deftest zettel-workspace-test-wr-the-pass-mounts-despite-a-pending-quit ()
  "A quit already requested does not stop the pass it landed on."
  ;; Arrange
  (zettel-workspace-test-wr--with-pass
    (zettel-workspace-test-wr--eligible '("alpha")
      ;; Act
      (zettel-workspace-test--with-pending-quit
        (zettel-workspace-webview-precreate-all))
      ;; Assert
      (should (equal zettel-workspace-test-wr--mounted '("alpha"))))))

;;;; ---- The host regardless of focus ----

(ert-deftest zettel-workspace-test-wr-an-unfocused-emacs-with-no-host-makes-pages ()
  "THE HOST IS MADE REGARDLESS OF FOCUS (owner ruling, 2026-10-12): a visible
but unfocused Emacs with no host yet still makes every owed page."
  ;; Arrange
  (zettel-workspace-test-wr--with-pass
    (zettel-workspace-test-wr--eligible '("alpha")
      (let ((noninteractive nil))
        (cl-letf (((symbol-function 'visible-frame-list) (lambda () '(frame)))
                  ((symbol-function 'zettel-workspace--emacs-focused-p) (lambda (&rest _) nil)))
          ;; Act
          (zettel-workspace-webview-precreate-all)))
      ;; Assert
      (should (equal zettel-workspace-test-wr--mounted '("alpha"))))))

;;;; ---- The link-up and roster edges ----

(ert-deftest zettel-workspace-test-wr-link-up-makes-every-owed-workspace ()
  "The link coming up is the first moment a page can be built at all."
  ;; Arrange
  (zettel-workspace-test-wr--with-pass
    (zettel-workspace-test-wr--eligible '("alpha" "beta")
      ;; Act
      (zettel-workspace--webview-precreate-on-link-up 'conn)
      ;; Assert
      (should (equal (reverse zettel-workspace-test-wr--mounted) '("alpha" "beta"))))))

(ert-deftest zettel-workspace-test-wr-link-up-is-registered-on-the-link-hook ()
  "The pre-creation rides the daemon link's own up edge."
  ;; Act / Assert
  (should (memq #'zettel-workspace--webview-precreate-on-link-up
                zettel-workspace-link-up-functions)))

(ert-deftest zettel-workspace-test-wr-roster-update-makes-newly-registered ()
  "A cold start's workspaces arrive on the roster push, not at link-up."
  ;; Arrange
  (zettel-workspace-test-wr--with-pass
    (zettel-workspace-test-wr--eligible '("alpha" "beta")
      ;; Act
      (zettel-workspace--webview-precreate-on-roster-update 'roster)
      ;; Assert
      (should (equal (reverse zettel-workspace-test-wr--mounted) '("alpha" "beta"))))))

(ert-deftest zettel-workspace-test-wr-roster-update-skips-an-already-mounted-workspace ()
  "A workspace whose page is made is refused, so the push never makes it again."
  ;; Arrange
  (zettel-workspace-test-wr--with-pass
    ;; alpha is eligible; beta is not (its page is already made).
    (zettel-workspace-test-wr--eligible '("alpha")
      (cl-letf (((symbol-function 'zettel-workspace--live-ws-names)
                 (lambda () '("alpha" "beta"))))
        ;; Act
        (zettel-workspace--webview-precreate-on-roster-update 'roster)
        ;; Assert
        (should (equal zettel-workspace-test-wr--mounted '("alpha")))))))

(ert-deftest zettel-workspace-test-wr-roster-update-is-registered-on-the-roster-hook ()
  "The pre-creation also rides every accepted roster push."
  ;; Act / Assert
  (should (memq #'zettel-workspace--webview-precreate-on-roster-update
                zettel-workspace-roster-update-functions)))

;;; test-webview-recovery.el ends here
