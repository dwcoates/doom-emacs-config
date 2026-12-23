;;; test-page-report.el --- ERT tests for page-report.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Every load and unload is told to the daemon with its reason, and every
;; host subscribe restates what the web view holds.  The harness records the
;; reports `zettel-workspace-host--send-subject-verb' would send.
;;
;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-page-report.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Harness ----

(defvar zettel-workspace-test-pr--sent nil
  "Every report sent, newest first, each (WS REPORT).")

(defvar zettel-workspace-test-pr--pages nil
  "Every page the harness's host holds, each (WS . WHY), WHY nil for none.")

(defvar zettel-workspace-test-pr--deferred nil
  "Every workspace whose held page a host reload deferred.")

(defvar zettel-workspace-test-pr--errors nil
  "Every ERROR record's text, newest first.")

(defvar zettel-workspace-test-pr--answers nil
  "Every call's answers not yet given, oldest first, each (ON-SUCCESS .
ON-NOT-SENT).")

(defun zettel-workspace-test-pr--answer (how)
  "Answer the oldest call not yet answered: HOW `:success' or `:not-sent'."
  (let ((answer (pop zettel-workspace-test-pr--answers)))
    (funcall (if (eq how :success) (car answer) (cdr answer)))))

(defmacro zettel-workspace-test-pr--with (&rest body)
  "Run BODY with the sender and the host stubbed."
  (declare (indent 0))
  `(zettel-workspace-test--with-clean-state
     (let ((zettel-workspace-test-pr--sent nil)
           (zettel-workspace-test-pr--pages nil)
           (zettel-workspace-test-pr--errors nil)
           (zettel-workspace-test-pr--deferred nil)
           (zettel-workspace-test-pr--answers nil))
       (cl-letf (((symbol-function 'zettel-workspace-host-ref)
                  (lambda (ws) (and (not (equal ws "unreffed")) (list :id (concat "id-" ws)))))
                 ((symbol-function 'zettel-workspace-editor-instance) (lambda () "emacs-1"))
                 ((symbol-function 'zettel-workspace-host--send-subject-verb)
                  (lambda (ws op rpc on-success on-not-sent &optional extra)
                    (should (equal op "page-state"))
                    (should (eq rpc #'zettel-workspace-rpc-report-page-state))
                    (should (equal (plist-get extra :editor) "emacs-1"))
                    (push (list ws (plist-get extra :report)) zettel-workspace-test-pr--sent)
                    (setq zettel-workspace-test-pr--answers
                          (append zettel-workspace-test-pr--answers (list (cons on-success on-not-sent))))))
                 ((symbol-function 'zettel-workspace-webhost-has-page-p)
                  (lambda (ws) (and (assoc ws zettel-workspace-test-pr--pages) t)))
                 ((symbol-function 'zettel-workspace-webhost-page-reason)
                  (lambda (ws) (cdr (assoc ws zettel-workspace-test-pr--pages))))
                 ((symbol-function 'zettel-workspace-webhost-page-deferred-p)
                  (lambda (ws) (and (member ws zettel-workspace-test-pr--deferred) t)))
                 ((symbol-function 'zettel-workspace--emit-error)
                  (zettel-workspace-test--record-into zettel-workspace-test-pr--errors)))
         ,@body))))

;;;; ---- Changes ----

(ert-deftest zettel-workspace-test-pr-a-load-is-reported-with-its-reason ()
  "A load sends the loaded arm with its reason."
  (zettel-workspace-test-pr--with
    ;; Act
    (zettel-workspace-page-report-loaded "alpha" 'allocated)
    ;; Assert
    (should (equal zettel-workspace-test-pr--sent '(("alpha" (:arm :loaded :value :allocated)))))))

(ert-deftest zettel-workspace-test-pr-an-unload-is-reported-with-its-reason ()
  "An unload sends the unloaded arm with its reason."
  (zettel-workspace-test-pr--with
    ;; Act
    (zettel-workspace-page-report-unloaded "alpha" 'deallocated)
    ;; Assert
    (should (equal zettel-workspace-test-pr--sent '(("alpha" (:arm :unloaded :value :deallocated)))))))

(ert-deftest zettel-workspace-test-pr-a-known-load-reason-passes-the-check ()
  "A reason a load path names passes the check, recording nothing."
  (zettel-workspace-test-pr--with
    ;; Act
    (zettel-workspace-page-report-check-load-reason "alpha" 'slot)
    ;; Assert
    (should-not zettel-workspace-test-pr--errors)
    (should-not zettel-workspace-test-pr--sent)))

(ert-deftest zettel-workspace-test-pr-an-unknown-load-reason-fails-the-check ()
  "The check records a reason no load path names at ERROR and signals."
  (zettel-workspace-test-pr--with
    ;; Act
    (should-error (zettel-workspace-page-report-check-load-reason "alpha" 'whim))
    ;; Assert
    (should (seq-some (lambda (text) (string-search "unknown-reason ws=alpha why=whim" text))
                      zettel-workspace-test-pr--errors))))

(ert-deftest zettel-workspace-test-pr-an-unknown-load-reason-errors-and-sends-nothing ()
  "A reason no load path names is a defect: recorded at ERROR and signalled."
  (zettel-workspace-test-pr--with
    ;; Act
    (should-error (zettel-workspace-page-report-loaded "alpha" 'whim))
    ;; Assert
    (should-not zettel-workspace-test-pr--sent)
    (should (seq-some (lambda (text) (string-search "unknown-reason ws=alpha why=whim" text))
                      zettel-workspace-test-pr--errors))))

(ert-deftest zettel-workspace-test-pr-an-unknown-unload-reason-errors-and-sends-nothing ()
  "A reason no unload path names is a defect: recorded at ERROR and signalled."
  (zettel-workspace-test-pr--with
    ;; Act
    (should-error (zettel-workspace-page-report-unloaded "alpha" 'whim))
    ;; Assert
    (should-not zettel-workspace-test-pr--sent)
    (should zettel-workspace-test-pr--errors)))

;;;; ---- One report in flight per workspace ----

(ert-deftest zettel-workspace-test-pr-a-report-waits-for-the-one-in-flight ()
  "A second report of a workspace is not sent while the first is unanswered.
2026-11-25 12:33: a load and the release's unload were in flight at once and
the load landed last, so the daemon counted a page no web view held."
  (zettel-workspace-test-pr--with
    ;; Arrange
    (zettel-workspace-page-report-loaded "alpha" 'allocated)
    ;; Act
    (zettel-workspace-page-report-unloaded "alpha" 'released)
    ;; Assert
    (should (equal zettel-workspace-test-pr--sent '(("alpha" (:arm :loaded :value :allocated)))))))

(ert-deftest zettel-workspace-test-pr-an-answered-report-sends-the-next-in-order ()
  "Once the report in flight is answered, the waiting reports go one at a time,
oldest first."
  (zettel-workspace-test-pr--with
    ;; Arrange
    (zettel-workspace-page-report-loaded "alpha" 'allocated)
    (zettel-workspace-page-report-unloaded "alpha" 'released)
    (zettel-workspace-page-report-restate "alpha")
    ;; Act
    (zettel-workspace-test-pr--answer :success)
    ;; Assert
    (should (equal (reverse zettel-workspace-test-pr--sent)
                   '(("alpha" (:arm :loaded :value :allocated))
                     ("alpha" (:arm :unloaded :value :released)))))))

(ert-deftest zettel-workspace-test-pr-a-failed-report-still-sends-the-next ()
  "A report the daemon never took (a refusal, a transport failure) frees its
workspace's line."
  (zettel-workspace-test-pr--with
    ;; Arrange
    (zettel-workspace-page-report-loaded "alpha" 'allocated)
    (zettel-workspace-page-report-unloaded "alpha" 'released)
    ;; Act
    (zettel-workspace-test-pr--answer :not-sent)
    ;; Assert
    (should (equal (car zettel-workspace-test-pr--sent) '("alpha" (:arm :unloaded :value :released))))))

(ert-deftest zettel-workspace-test-pr-the-last-answer-leaves-no-line ()
  "Once every report of a workspace is answered, no report stands in flight for it."
  (zettel-workspace-test-pr--with
    ;; Arrange
    (zettel-workspace-page-report-loaded "alpha" 'allocated)
    ;; Act
    (zettel-workspace-test-pr--answer :success)
    (zettel-workspace-page-report-unloaded "alpha" 'released)
    ;; Assert
    (should (equal (car zettel-workspace-test-pr--sent) '("alpha" (:arm :unloaded :value :released))))
    (zettel-workspace-test-pr--answer :success)
    (should (zerop (hash-table-count zettel-workspace-page-report--lines)))))

(ert-deftest zettel-workspace-test-pr-workspaces-do-not-wait-on-each-other ()
  "A report in flight holds back only its own workspace's reports."
  (zettel-workspace-test-pr--with
    ;; Arrange
    (zettel-workspace-page-report-loaded "alpha" 'allocated)
    ;; Act
    (zettel-workspace-page-report-loaded "beta" 'shown)
    ;; Assert
    (should (equal (car zettel-workspace-test-pr--sent) '("beta" (:arm :loaded :value :shown))))))

(ert-deftest zettel-workspace-test-pr-a-workspace-with-no-ref-is-sent-at-once-on-no-line ()
  "A workspace with no daemon ref goes straight to the sender, which skips it, and
opens no line."
  (zettel-workspace-test-pr--with
    ;; Act
    (zettel-workspace-page-report-loaded "unreffed" 'allocated)
    (zettel-workspace-page-report-unloaded "unreffed" 'released)
    ;; Assert
    (should (equal (length zettel-workspace-test-pr--sent) 2))
    (should (zerop (hash-table-count zettel-workspace-page-report--lines)))))

;;;; ---- Restatements ----

(ert-deftest zettel-workspace-test-pr-a-held-page-is-restated-held-with-its-reason ()
  "A subscribe restates a held page with the reason the page holds."
  (zettel-workspace-test-pr--with
    ;; Arrange
    (push '("alpha" . slot) zettel-workspace-test-pr--pages)
    ;; Act
    (zettel-workspace-page-report-restate "alpha")
    ;; Assert
    (should (equal (car zettel-workspace-test-pr--sent) '("alpha" (:arm :held :value :slot))))))

(ert-deftest zettel-workspace-test-pr-a-page-held-before-reasons-is-restated-under-that-reason ()
  "A page converted with no load rule to explain it restates held, never an ERROR."
  (zettel-workspace-test-pr--with
    ;; Arrange
    (push '("alpha" . held-before-reasons) zettel-workspace-test-pr--pages)
    ;; Act
    (zettel-workspace-page-report-restate "alpha")
    ;; Assert
    (should (equal zettel-workspace-test-pr--sent '(("alpha" (:arm :held :value :held-before-reasons)))))
    (should-not zettel-workspace-test-pr--errors)))

(ert-deftest zettel-workspace-test-pr-a-workspace-with-no-page-is-restated-not-held ()
  "A subscribe of a workspace whose slot holds no page restates not-held."
  (zettel-workspace-test-pr--with
    ;; Act
    (zettel-workspace-page-report-restate "alpha")
    ;; Assert
    (should (equal zettel-workspace-test-pr--sent '(("alpha" (:arm :not-held :value nil)))))))

(ert-deftest zettel-workspace-test-pr-a-deferred-page-is-restated-not-held ()
  "A page a host reload deferred is held here, not by the host: it restates
not-held.
2026-11-27: every handover restated a dozen deferred pages held against a
census of a few frames (daemon.pageheld.views cause=emacs_only)."
  (zettel-workspace-test-pr--with
    ;; Arrange
    (push '("alpha" . slot) zettel-workspace-test-pr--pages)
    (push "alpha" zettel-workspace-test-pr--deferred)
    ;; Act
    (zettel-workspace-page-report-restate "alpha")
    ;; Assert
    (should (equal zettel-workspace-test-pr--sent '(("alpha" (:arm :not-held :value nil)))))
    (should-not zettel-workspace-test-pr--errors)))

(ert-deftest zettel-workspace-test-pr-a-held-page-with-no-reason-is-an-error-and-restates-nothing ()
  "A page held that no load path loaded breaks the invariant: ERROR, nothing sent."
  (zettel-workspace-test-pr--with
    ;; Arrange
    (push '("alpha" . nil) zettel-workspace-test-pr--pages)
    ;; Act
    (zettel-workspace-page-report-restate "alpha")
    ;; Assert
    (should-not zettel-workspace-test-pr--sent)
    (should (seq-some (lambda (text) (string-search "held-without-reason ws=alpha" text))
                      zettel-workspace-test-pr--errors))))

;;;; ---- A stored reason the running build no longer names ----

(ert-deftest zettel-workspace-test-pr-a-page-held-under-a-retired-reason-is-restated-held-before-reasons ()
  "A page whose stored reason the running build no longer names restates
`held-before-reasons'.
2026-11-25 12:33: a page held as `awake' before the rename to `allocated' was
restated under `awake', and the encoder signalled a contract breach inside the
host stream's open handler.  The web host's own table answers here, unstubbed."
  (zettel-workspace-test--with-clean-state
    (let ((sent nil)
          (errors nil))
      ;; Arrange
      (puthash "id-alpha" (list :url "http://ws-alpha.localhost:1/" :why 'retired-reason) zettel-workspace--webhost-pages)
      (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (ws) (list :id (concat "id-" ws))))
                ((symbol-function 'zettel-workspace-host--send-subject-verb)
                 (lambda (ws _op _rpc _on-success _on-not-sent &optional extra)
                   (push (list ws (plist-get extra :report)) sent)))
                ((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into errors)))
        ;; Act
        (zettel-workspace-page-report-restate "alpha"))
      ;; Assert
      (should (equal sent '(("alpha" (:arm :held :value :held-before-reasons)))))
      (should-not errors))))

;;;; ---- The page view's process ----

(ert-deftest zettel-workspace-test-pr-a-load-names-its-view-s-process-once-known ()
  "A load whose view already has a process names its pid."
  (zettel-workspace-test-pr--with
    (cl-letf (((symbol-function 'zettel-workspace-webhost-page-pid) (lambda (_ws) 4242)))
      ;; Act
      (zettel-workspace-page-report-loaded "alpha" 'shown))
    ;; Assert
    (should (equal zettel-workspace-test-pr--sent '(("alpha" (:arm :loaded :value :shown :pid 4242)))))))

(ert-deftest zettel-workspace-test-pr-a-held-page-is-restated-with-its-view-s-process ()
  "A held page's restatement names its view's pid."
  (zettel-workspace-test-pr--with
    (push '("alpha" . slot) zettel-workspace-test-pr--pages)
    (cl-letf (((symbol-function 'zettel-workspace-webhost-page-pid) (lambda (_ws) 4242)))
      ;; Act
      (zettel-workspace-page-report-restate "alpha"))
    ;; Assert
    (should (equal (car zettel-workspace-test-pr--sent) '("alpha" (:arm :held :value :slot :pid 4242))))))

(ert-deftest zettel-workspace-test-pr-a-page-not-held-names-no-process ()
  "A page restated not held carries no pid, whatever was last read."
  (zettel-workspace-test-pr--with
    (cl-letf (((symbol-function 'zettel-workspace-webhost-page-pid) (lambda (_ws) 4242)))
      ;; Act
      (zettel-workspace-page-report-restate "alpha"))
    ;; Assert
    (should (equal (car zettel-workspace-test-pr--sent) '("alpha" (:arm :not-held :value nil))))))

;;;; ---- A load restates every streamed workspace ----

(ert-deftest zettel-workspace-test-pr-a-load-restates-every-streamed-workspace ()
  "A load restates each streamed workspace's page: a page no longer held as
not held, so the daemon stops counting a page an aborted removal never
reported unloaded (daemon.pageheld.views cause=emacs_only)."
  (zettel-workspace-test-pr--with
    ;; Arrange
    (push '("alpha" . slot) zettel-workspace-test-pr--pages)
    (cl-letf (((symbol-function 'zettel-workspace-host-streamed-workspaces) (lambda () '("alpha" "beta")))
              ((symbol-function 'zettel-workspace-webhost-page-pid) #'ignore))
      ;; Act
      (should (= (zettel-workspace-page-report-restate-streamed) 2)))
    ;; Assert
    (should (member '("alpha" (:arm :held :value :slot)) zettel-workspace-test-pr--sent))
    (should (member '("beta" (:arm :not-held :value nil)) zettel-workspace-test-pr--sent))))

(ert-deftest zettel-workspace-test-pr-a-load-with-no-stream-restates-nothing ()
  "A fresh Emacs's load, with no host stream, restates nothing."
  (zettel-workspace-test-pr--with
    (cl-letf (((symbol-function 'zettel-workspace-host-streamed-workspaces) #'ignore))
      ;; Act
      (should (= (zettel-workspace-page-report-restate-streamed) 0)))
    ;; Assert
    (should-not zettel-workspace-test-pr--sent)))

(ert-deftest zettel-workspace-test-pr-a-load-records-how-many-it-restated ()
  "The load's restatement is recorded at INFO with its count."
  (zettel-workspace-test-pr--with
    (let ((logged nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-streamed-workspaces) (lambda () '("beta")))
                ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace-page-report-restate-streamed))
      ;; Assert
      (should (seq-find (lambda (text) (string-search "restated-on-load workspaces=1" text)) logged)))))

;;; test-page-report.el ends here
