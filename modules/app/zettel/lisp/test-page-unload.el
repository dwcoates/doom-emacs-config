;;; test-page-unload.el --- ERT tests for page-unload.el -*- lexical-binding: t; -*-

;;; Commentary:

;; A page is loaded while the daemon's page verdict holds it or the user
;; shows it, and unloaded when the verdict lets it go while it is not shown;
;; a cold-gated page is held back until the user asks for it; and every drop
;; of a page whose workspace stays open is announced first.  The harness's
;; host holds `zettel-workspace-test-pu--pages', its roster
;; `zettel-workspace-test-pu--status', and the verdict lets go of
;; `zettel-workspace-test-pu--let-go'.
;;
;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-page-unload.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Harness ----

(defvar zettel-workspace-test-pu--dropped nil
  "Workspaces whose page was dropped, newest first.")

(defvar zettel-workspace-test-pu--pages nil
  "Workspaces whose page the harness's host holds.")

(defvar zettel-workspace-test-pu--held-back nil
  "Workspaces whose page the harness's host holds back.")

(defvar zettel-workspace-test-pu--status nil
  "Each workspace's roster status arm, (WS . ARM); a workspace absent is `:ready'.
\(WS . nil) is a workspace with no roster row yet.")

(defvar zettel-workspace-test-pu--let-go nil
  "Workspaces whose daemon page verdict is `unloaded'.")

(defvar zettel-workspace-test-pu--logged nil
  "Every INFO record's text, newest first.")

(defvar zettel-workspace-test-pu--report 'reported
  "How the harness's daemon answers an unload report.
`reported' answers success at once, `refused' answers failure at once, and
`pending' holds the answer in `zettel-workspace-test-pu--pending'.")

(defvar zettel-workspace-test-pu--pending nil
  "The held reports, newest first, each (WS ON-REPORTED ON-NOT-REPORTED).")

(defvar zettel-workspace-test-pu--events nil
  "Every report, dropped page, page put back and page held back, newest first.")

(defmacro zettel-workspace-test-pu--with (names &rest body)
  "Run BODY with live workspaces NAMES, each holding a slot and a page."
  (declare (indent 1))
  `(zettel-workspace-test--with-clean-state
     (let ((zettel-workspace-test-pu--dropped nil)
           (zettel-workspace-test-pu--status nil)
           (zettel-workspace-test-pu--let-go nil)
           (zettel-workspace-test-pu--logged nil)
           (zettel-workspace-test-pu--report 'reported)
           (zettel-workspace-test-pu--pending nil)
           (zettel-workspace-test-pu--events nil)
           (zettel-workspace-test-pu--pages (copy-sequence ,names))
           (zettel-workspace-test-pu--held-back nil)
           (zettel-workspace-page-unload--shown nil)
           (buffers nil))
       (unwind-protect
           (progn
             (dolist (ws ,names)
               (let ((buf (generate-new-buffer (format " *test-pu-%s*" ws))))
                 (push buf buffers)
                 (zettel-workspace--ws-put ws :frontend-buffer buf)))
             (cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () ,names))
                       ((symbol-function 'zettel-workspace-roster-status-for-ws)
                        (lambda (ws) (alist-get ws zettel-workspace-test-pu--status :ready nil #'equal)))
                       ;; A workspace with no row yet has no verdict, so none
                       ;; holds its page.
                       ((symbol-function 'zettel-workspace-roster-page-loaded-p)
                        (lambda (ws)
                          (let ((cell (assoc ws zettel-workspace-test-pu--status)))
                            ;; The daemon's verdict holds no page at a gate.
                            (and (not (and cell (null (cdr cell))))
                                 (not (eq (cdr cell) :cold-gate))
                                 (not (member ws zettel-workspace-test-pu--let-go))))))
                       ((symbol-function 'zettel-workspace-host-report-page-unloading)
                        (zettel-workspace-test--page-unloading-reporter
                         (lambda () zettel-workspace-test-pu--report)
                         (lambda (ws) (push (list 'report ws) zettel-workspace-test-pu--events))
                         (lambda (held) (push held zettel-workspace-test-pu--pending))))
                       ((symbol-function 'zettel-workspace-webhost-has-page-p)
                        (lambda (ws) (and (member ws zettel-workspace-test-pu--pages) t)))
                       ((symbol-function 'zettel-workspace-webhost-remove)
                        (lambda (ws &optional _unloading)
                          (push (list 'drop ws) zettel-workspace-test-pu--events)
                          (push ws zettel-workspace-test-pu--dropped)
                          (setq zettel-workspace-test-pu--pages (delete ws zettel-workspace-test-pu--pages))))
                       ((symbol-function 'zettel-workspace-webhost-ensure-page)
                        (lambda (ws _why)
                          (push (list 'ensure ws) zettel-workspace-test-pu--events)
                          (setq zettel-workspace-test-pu--held-back (delete ws zettel-workspace-test-pu--held-back))
                          (cl-pushnew ws zettel-workspace-test-pu--pages :test #'equal)))
                       ((symbol-function 'zettel-workspace-webhost-hold-back)
                        (lambda (ws)
                          (push (list 'hold-back ws) zettel-workspace-test-pu--events)
                          (cl-pushnew ws zettel-workspace-test-pu--held-back :test #'equal)))
                       ((symbol-function 'zettel-workspace-webhost-held-back-p)
                        (lambda (ws) (and (member ws zettel-workspace-test-pu--held-back) t)))
                       ((symbol-function 'zettel-workspace--emit-info)
                        (zettel-workspace-test--record-into zettel-workspace-test-pu--logged)))
               ,@body))
         (mapc #'kill-buffer (seq-filter #'buffer-live-p buffers))))))

(defun zettel-workspace-test-pu--said-p (&rest parts)
  "Non-nil when one INFO record holds every one of PARTS."
  (seq-some (lambda (text) (seq-every-p (lambda (part) (string-search part text)) parts))
            zettel-workspace-test-pu--logged))

;;;; ---- Page reports ----

(ert-deftest zettel-workspace-test-pu-a-load-reports-its-reason ()
  "The one load path tells the daemon why the page was loaded."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (let ((loads nil))
      (cl-letf (((symbol-function 'zettel-workspace-page-report-loaded)
                 (lambda (ws why) (push (list ws why) loads))))
        ;; Act
        (zettel-workspace-page-unload-load "alpha" 'allocated)
        ;; Assert
        (should (equal loads '(("alpha" allocated))))))))

(ert-deftest zettel-workspace-test-pu-a-load-holds-the-page-with-its-reason ()
  "The one load path hands the host the reason, kept with the page itself."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (let ((held nil))
      (cl-letf (((symbol-function 'zettel-workspace-webhost-ensure-page)
                 (lambda (ws why) (push (list ws why) held)))
                ((symbol-function 'zettel-workspace-page-report-loaded) #'ignore))
        ;; Act
        (zettel-workspace-page-unload-load "alpha" 'slot)
        ;; Assert
        (should (equal held '(("alpha" slot))))))))

(ert-deftest zettel-workspace-test-pu-a-load-for-an-unknown-reason-holds-nothing ()
  "A load for a reason no load path names signals before any page is held."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (let ((held nil)
          (errors nil))
      (cl-letf (((symbol-function 'zettel-workspace-webhost-ensure-page)
                 (lambda (ws why) (push (list ws why) held)))
                ((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Act
        (should-error (zettel-workspace-page-unload-load "alpha" 'whim))
        ;; Assert
        (should-not held)
        (should (seq-some (lambda (text) (string-search "unknown-reason ws=alpha why=whim" text)) errors))))))

(ert-deftest zettel-workspace-test-pu-a-deallocated-release-reports-its-unload ()
  "A page the verdict lets go off screen is reported unloaded as deallocated."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha" "beta")
    (let ((unloads nil))
      (cl-letf (((symbol-function 'zettel-workspace-page-report-unloaded)
                 (lambda (ws why) (push (list ws why) unloads))))
        (zettel-workspace-page-unload-note-shown "beta")
        (setq zettel-workspace-test-pu--let-go '("alpha"))
        ;; Act
        (zettel-workspace-page-unload-on-roster-update)
        ;; Assert
        (should (equal unloads '(("alpha" deallocated))))))))

;;;; ---- The one announced drop ----

(defun zettel-workspace-test-pu--announce (still)
  "Drop alpha's page through the announced drop while STILL answers non-nil.
Answers the outcomes, newest first: (dropped) or (kept WHY)."
  (let ((outcomes nil))
    (zettel-workspace-page-drop-announced
     "alpha"
     (lambda () (funcall still))
     (lambda ()
       (push (list 'dropped (zettel-workspace--ws-get "alpha" :page-unloading)) outcomes)
       (zettel-workspace-webhost-remove "alpha"))
     (lambda (why) (push (list 'kept why) outcomes)))
    (lambda () outcomes)))

(ert-deftest zettel-workspace-test-pu-an-announced-drop-reports-before-it-drops ()
  "The daemon is told first, and the drop runs once it answers."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    ;; Act
    (let ((outcomes (zettel-workspace-test-pu--announce (lambda () t))))
      ;; Assert
      (should (equal (list (reverse zettel-workspace-test-pu--events) (funcall outcomes))
                     '(((report "alpha") (drop "alpha")) ((dropped nil))))))))

(ert-deftest zettel-workspace-test-pu-an-announced-drop-marks-its-report-in-flight ()
  "While the report is unanswered the workspace reads `:page-unloading'."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (setq zettel-workspace-test-pu--report 'pending)
    ;; Act
    (zettel-workspace-test-pu--announce (lambda () t))
    ;; Assert
    (should (equal (list (zettel-workspace--ws-get "alpha" :page-unloading) zettel-workspace-test-pu--dropped)
                   '(t nil)))))

(ert-deftest zettel-workspace-test-pu-an-announced-drop-whose-report-did-not-land-keeps-the-page ()
  "A report the daemon did not take keeps the page, and says why."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (setq zettel-workspace-test-pu--report 'refused)
    ;; Act
    (let ((outcomes (zettel-workspace-test-pu--announce (lambda () t))))
      ;; Assert
      (should (equal (list (funcall outcomes) zettel-workspace-test-pu--dropped
                           (zettel-workspace--ws-get "alpha" :page-unloading))
                     '(((kept not-reported)) nil nil))))))

(ert-deftest zettel-workspace-test-pu-an-announced-drop-no-longer-wanted-keeps-the-page ()
  "A drop whose cause changed while the report was in flight keeps the page."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (let ((wanted t))
      (setq zettel-workspace-test-pu--report 'pending)
      (let ((outcomes (zettel-workspace-test-pu--announce (lambda () wanted))))
        (setq wanted nil)
        ;; Act
        (funcall (nth 1 (car zettel-workspace-test-pu--pending)))
        ;; Assert
        (should (equal (list (funcall outcomes) zettel-workspace-test-pu--dropped
                             (zettel-workspace--ws-get "alpha" :page-unloading))
                       '(((kept changed)) nil nil)))))))

;;;; ---- Loading the module ----

(ert-deftest zettel-workspace-test-pu-a-hot-reload-touches-no-page ()
  "Loading page-unload.el again loads, drops and reports no page."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha" "beta")
    (setq zettel-workspace-test-pu--pages nil)
    ;; Act
    (load (symbol-file (quote zettel-workspace-page-unload-note-shown) (quote defun)) nil t)
    ;; Assert
    (should (null zettel-workspace-test-pu--events))))

(ert-deftest zettel-workspace-test-pu-no-pass-runs-on-a-clock ()
  "Nothing weighs a page on a timer: the daemon's verdict alone decides, so
the module defines no pass, no hold and no grace."
  (dolist (retired '(zettel-workspace-page-unload-visit-grace zettel-workspace-page-unload--visits
                     zettel-workspace-page-unload--timers zettel-workspace-page-unload--dormant-seen
                     zettel-workspace-page-unload-pass zettel-workspace-page-unload-start
                     zettel-workspace-page-unload-after zettel-workspace-page-unload-leave-grace
                     zettel-workspace-page-unload-working-cap zettel-workspace-page-unload-residency))
    (should-not (or (fboundp retired) (boundp retired)))))

;;;; ---- Which pages are wanted ----

(ert-deftest zettel-workspace-test-pu-a-page-the-verdict-holds-is-wanted-whatever-its-status ()
  "A page the daemon's verdict holds is wanted, idle or working."
  ;; Arrange
  (zettel-workspace-test-pu--with '("idle" "working" "faulted" "merged")
    (setq zettel-workspace-test-pu--status '(("working" . :thinking) ("faulted" . :vendor-fault)
                                       ("merged" . :merged)))
    ;; Act / Assert
    (should (seq-every-p #'zettel-workspace-page-unload-wanted-p '("idle" "working" "faulted" "merged")))))

(ert-deftest zettel-workspace-test-pu-a-page-the-verdict-lets-go-is-not-wanted ()
  "A page the daemon's verdict lets go is made with no page; its show loads it."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (setq zettel-workspace-test-pu--let-go '("alpha"))
    ;; Act / Assert
    (should-not (zettel-workspace-page-unload-wanted-p "alpha"))))

(ert-deftest zettel-workspace-test-pu-a-page-with-no-row-yet-is-not-wanted ()
  "A workspace with no roster row yet has no verdict, so its page waits for its
show."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (setq zettel-workspace-test-pu--status '(("alpha" . nil)))
    ;; Act / Assert
    (should-not (zettel-workspace-page-unload-wanted-p "alpha"))))

(ert-deftest zettel-workspace-test-pu-a-cold-gated-page-is-not-wanted ()
  "A cold-gated workspace's page is held back until the user asks for it."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (setq zettel-workspace-test-pu--status '(("alpha" . :cold-gate)))
    ;; Act / Assert
    (should-not (zettel-workspace-page-unload-wanted-p "alpha"))))

;;;; ---- Showing a page ----

(ert-deftest zettel-workspace-test-pu-showing-an-unloaded-page-puts-it-back ()
  "Showing an unloaded page's slot puts the page back."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (setq zettel-workspace-test-pu--pages nil)
    ;; Act
    (zettel-workspace-page-unload-note-shown "alpha")
    ;; Assert
    (should (equal (list zettel-workspace-test-pu--events (zettel-workspace-page-unloaded-p "alpha"))
                   '(((ensure "alpha")) nil)))
    (should (zettel-workspace-test-pu--said-p "elisp.page-unload.loaded" "ws=alpha" "reason=shown"))))

(ert-deftest zettel-workspace-test-pu-showing-an-unloaded-cold-gated-page-holds-it-back ()
  "Showing a cold-gated workspace's unloaded page holds it back instead of loading
it."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (setq zettel-workspace-test-pu--pages nil
          zettel-workspace-test-pu--status '(("alpha" . :cold-gate)))
    ;; Act
    (zettel-workspace-page-unload-note-shown "alpha")
    ;; Assert
    (should (equal (list zettel-workspace-test-pu--events (zettel-workspace-page-unloaded-p "alpha"))
                   '(((hold-back "alpha")) t)))
    (should (zettel-workspace-test-pu--said-p "elisp.page-unload.held-back" "ws=alpha"))))

(ert-deftest zettel-workspace-test-pu-showing-a-loaded-cold-gated-page-holds-nothing-back ()
  "A cold-gated workspace whose page is still loaded shows that page."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (setq zettel-workspace-test-pu--status '(("alpha" . :cold-gate)))
    ;; Act
    (zettel-workspace-page-unload-note-shown "alpha")
    ;; Assert
    (should-not zettel-workspace-test-pu--events)))

(ert-deftest zettel-workspace-test-pu-showing-a-held-page-puts-nothing-back ()
  "Showing a page the host still holds sends it nothing."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    ;; Act
    (zettel-workspace-page-unload-note-shown "alpha")
    ;; Assert
    (should-not zettel-workspace-test-pu--events)))

(ert-deftest zettel-workspace-test-pu-switching-away-drops-no-page ()
  "Switching to another page leaves the page left loaded: it is still visible."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha" "beta")
    (zettel-workspace-page-unload-note-shown "alpha")
    ;; Act
    (zettel-workspace-page-unload-note-shown "beta")
    ;; Assert
    (should (equal (list zettel-workspace-test-pu--events zettel-workspace-page-unload--shown)
                   '(nil "beta")))))

;;;; ---- The load button ----

(ert-deftest zettel-workspace-test-pu-a-load-request-loads-the-held-back-page ()
  "The load button's click puts the held-back page back."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (setq zettel-workspace-test-pu--pages nil
          zettel-workspace-test-pu--status '(("alpha" . :cold-gate)))
    (zettel-workspace-page-unload-note-shown "alpha")
    (setq zettel-workspace-test-pu--events nil)
    ;; Act
    (zettel-workspace-page-unload-load-requested "alpha")
    ;; Assert
    (should (equal (list zettel-workspace-test-pu--events
                         (zettel-workspace-page-unloaded-p "alpha")
                         zettel-workspace-test-pu--held-back)
                   '(((ensure "alpha")) nil nil)))
    (should (zettel-workspace-test-pu--said-p "elisp.page-unload.load-requested" "ws=alpha" "outcome=loaded"))))

(ert-deftest zettel-workspace-test-pu-a-load-request-for-a-loaded-page-loads-nothing ()
  "A click that crossed a load already made has nothing left to load."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (setq zettel-workspace-test-pu--status '(("alpha" . :cold-gate)))
    ;; Act
    (zettel-workspace-page-unload-load-requested "alpha")
    ;; Assert
    (should-not zettel-workspace-test-pu--events)
    (should (zettel-workspace-test-pu--said-p "elisp.page-unload.load-requested" "ws=alpha"
                                        "outcome=already-loaded"))))

;;;; ---- A gate answered on screen ----

(ert-deftest zettel-workspace-test-pu-a-roster-push-loads-a-shown-held-back-page-once-its-gate-is-gone ()
  "A gate answered while its page is held back on screen loads the page."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (setq zettel-workspace-test-pu--pages nil
          zettel-workspace-test-pu--status '(("alpha" . :cold-gate)))
    (zettel-workspace-page-unload-note-shown "alpha")
    (setq zettel-workspace-test-pu--events nil
          zettel-workspace-test-pu--status '(("alpha" . :ready)))
    ;; Act
    (let ((loaded (zettel-workspace-page-unload-on-roster-update)))
      ;; Assert
      (should (equal (list loaded zettel-workspace-test-pu--events) '(1 ((ensure "alpha"))))))
    (should (zettel-workspace-test-pu--said-p "elisp.page-unload.loaded" "ws=alpha" "reason=ungated"))))

(ert-deftest zettel-workspace-test-pu-a-roster-push-loads-no-page-of-a-workspace-being-finished ()
  "A finish ends the gate before the tab goes; the held-back page is not loaded."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (setq zettel-workspace-test-pu--pages nil
          zettel-workspace-test-pu--status '(("alpha" . :cold-gate)))
    (zettel-workspace-page-unload-note-shown "alpha")
    (setq zettel-workspace-test-pu--events nil
          zettel-workspace-test-pu--status '(("alpha" . :ready)))
    (let ((zettel-workspace--departed-log-workspaces (make-hash-table :test 'equal)))
      (zettel-workspace--log-note-workspace-departing "alpha")
      ;; Act
      (let ((loaded (zettel-workspace-page-unload--load-ungated "alpha")))
        ;; Assert
        (should-not loaded)
        (should-not zettel-workspace-test-pu--events)))))

(ert-deftest zettel-workspace-test-pu-a-roster-push-keeps-a-shown-page-held-back-while-gated ()
  "A roster push loads nothing for a page held back while its gate still stands."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha")
    (setq zettel-workspace-test-pu--pages nil
          zettel-workspace-test-pu--status '(("alpha" . :cold-gate)))
    (zettel-workspace-page-unload-note-shown "alpha")
    (setq zettel-workspace-test-pu--events nil)
    ;; Act
    (zettel-workspace-page-unload-on-roster-update)
    ;; Assert
    (should-not zettel-workspace-test-pu--events)))

(ert-deftest zettel-workspace-test-pu-a-roster-push-loads-no-page-held-back-off-screen ()
  "A page held back and left, which the verdict lets go, is loaded only at its next
show."
  ;; Arrange
  (zettel-workspace-test-pu--with '("alpha" "beta")
    (setq zettel-workspace-test-pu--pages '("beta")
          zettel-workspace-test-pu--status '(("alpha" . :cold-gate)))
    (zettel-workspace-page-unload-note-shown "alpha")
    (zettel-workspace-page-unload-note-shown "beta")
    (setq zettel-workspace-test-pu--events nil
          zettel-workspace-test-pu--status nil
          zettel-workspace-test-pu--let-go '("alpha"))
    ;; Act
    (zettel-workspace-page-unload-on-roster-update)
    ;; Assert
    (should-not (assoc 'ensure zettel-workspace-test-pu--events))))

(ert-deftest zettel-workspace-test-pu-a-roster-push-is-followed ()
  "Every roster push reaches the gate check."
  (should (memq #'zettel-workspace-page-unload-on-roster-update zettel-workspace-roster-update-functions)))

(provide 'test-page-unload)
;;; test-page-unload.el ends here

;;;; ---- The daemon's page verdict ----

(ert-deftest zettel-workspace-test-pu-a-push-letting-go-an-off-screen-page-unloads-it ()
  "A push whose verdict lets go of a page the host does not show unloads it,
announced."
  (zettel-workspace-test-pu--with '("alpha" "beta")
    (zettel-workspace-page-unload-note-shown "beta")
    (zettel-workspace-page-unload-on-roster-update)
    (setq zettel-workspace-test-pu--let-go '("alpha"))
    (zettel-workspace-page-unload-on-roster-update)
    (should (equal (reverse zettel-workspace-test-pu--events)
                   '((report "alpha") (drop "alpha"))))
    (should (zettel-workspace-test-pu--said-p "elisp.page-unload.released" "alpha"))))

(ert-deftest zettel-workspace-test-pu-a-push-letting-go-the-shown-page-keeps-it ()
  "The workspace the host shows keeps its page whatever the verdict says."
  (zettel-workspace-test-pu--with '("alpha")
    (zettel-workspace-page-unload-note-shown "alpha")
    (setq zettel-workspace-test-pu--let-go '("alpha"))
    (zettel-workspace-page-unload-on-roster-update)
    (should-not zettel-workspace-test-pu--events)))

(ert-deftest zettel-workspace-test-pu-a-push-holding-an-unloaded-page-loads-it ()
  "A push whose verdict holds a page the slot holds none of loads it, as allocated."
  (zettel-workspace-test-pu--with '("alpha" "beta")
    (let ((loads nil))
      (cl-letf (((symbol-function 'zettel-workspace-page-report-loaded)
                 (lambda (ws why) (push (list ws why) loads))))
        (zettel-workspace-page-unload-note-shown "beta")
        (setq zettel-workspace-test-pu--pages '("beta"))
        (zettel-workspace-page-unload-on-roster-update)
        (should (equal loads '(("alpha" allocated))))))))

(ert-deftest zettel-workspace-test-pu-a-gated-page-the-verdict-holds-off-screen-loads-nothing ()
  "A cold-gated page stays held back off screen, whatever the verdict says."
  (zettel-workspace-test-pu--with '("alpha" "beta")
    (zettel-workspace-page-unload-note-shown "beta")
    (setq zettel-workspace-test-pu--pages '("beta")
          zettel-workspace-test-pu--status '(("alpha" . :cold-gate)))
    (zettel-workspace-page-unload-on-roster-update)
    (should-not zettel-workspace-test-pu--events)))

;; A status arm that flickers while the verdict stands moves no page.
(ert-deftest zettel-workspace-test-pu-an-arm-flicker-off-the-gate-loads-no-page ()
  "A gated slot's arm turning :inactive and back loads nothing: the verdict still
holds none."
  (zettel-workspace-test-pu--with '("alpha" "beta")
    (zettel-workspace-page-unload-note-shown "beta")
    (setq zettel-workspace-test-pu--pages '("beta")
          zettel-workspace-test-pu--let-go '("alpha"))
    (dolist (arm '(:cold-gate :inactive :cold-gate))
      (setq zettel-workspace-test-pu--status (list (cons "alpha" arm)))
      (zettel-workspace-page-unload-on-roster-update))
    (should-not (assoc 'ensure zettel-workspace-test-pu--events))
    (should-not (zettel-workspace-webhost-has-page-p "alpha"))))

(ert-deftest zettel-workspace-test-pu-an-arm-flicker-on-a-shown-held-back-page-loads-nothing ()
  "A page held back on screen stays held back through an arm flicker while the
verdict holds none."
  (zettel-workspace-test-pu--with '("alpha")
    (setq zettel-workspace-test-pu--pages nil
          zettel-workspace-test-pu--status '(("alpha" . :cold-gate)))
    (zettel-workspace-page-unload-note-shown "alpha")
    (setq zettel-workspace-test-pu--events nil
          zettel-workspace-test-pu--let-go '("alpha")
          zettel-workspace-test-pu--status '(("alpha" . :inactive)))
    (should (= 0 (zettel-workspace-page-unload-on-roster-update)))
    (should-not zettel-workspace-test-pu--events)))

(ert-deftest zettel-workspace-test-pu-a-gate-raised-on-a-loaded-off-screen-page-unloads-it ()
  "A gate that stands on a loaded page the host does not show lets it go like any
verdict."
  (zettel-workspace-test-pu--with '("alpha" "beta")
    (zettel-workspace-page-unload-note-shown "beta")
    (setq zettel-workspace-test-pu--status '(("alpha" . :cold-gate)))
    (zettel-workspace-page-unload-on-roster-update)
    (should (equal zettel-workspace-test-pu--dropped '("alpha")))))

(ert-deftest zettel-workspace-test-pu-switching-away-leaves-the-page-to-the-verdict ()
  "Switching away unloads nothing by itself: the next push's verdict decides."
  (zettel-workspace-test-pu--with '("alpha" "beta")
    (zettel-workspace-page-unload-note-shown "alpha")
    (zettel-workspace-page-unload-note-shown "beta")
    (should-not zettel-workspace-test-pu--events)
    (setq zettel-workspace-test-pu--let-go '("alpha"))
    (zettel-workspace-page-unload-on-roster-update)
    (should (equal (reverse zettel-workspace-test-pu--events) '((report "alpha") (drop "alpha"))))))

(ert-deftest zettel-workspace-test-page-unload-a-release-held-again-during-its-report-keeps-the-page ()
  "A page the verdict holds again while its unload was reported keeps its page."
  (zettel-workspace-test-pu--with '("alpha" "beta")
    (zettel-workspace-page-unload-note-shown "beta")
    (zettel-workspace-page-unload-on-roster-update)
    (setq zettel-workspace-test-pu--let-go '("alpha")
          zettel-workspace-test-pu--report 'pending)
    (zettel-workspace-page-unload-on-roster-update)
    (setq zettel-workspace-test-pu--let-go nil)
    (funcall (nth 1 (car zettel-workspace-test-pu--pending)))
    (should (member "alpha" zettel-workspace-test-pu--pages))
    (should (zettel-workspace-test-pu--said-p "elisp.page-unload.release-kept" "alpha" "changed"))))

(ert-deftest zettel-workspace-test-page-unload-a-release-in-flight-is-not-asked-again ()
  "A second push while the unload is reported asks for no second report."
  (zettel-workspace-test-pu--with '("alpha" "beta")
    (zettel-workspace-page-unload-note-shown "beta")
    (zettel-workspace-page-unload-on-roster-update)
    (setq zettel-workspace-test-pu--let-go '("alpha")
          zettel-workspace-test-pu--report 'pending)
    (zettel-workspace-page-unload-on-roster-update)
    (zettel-workspace-page-unload-on-roster-update)
    (should (equal zettel-workspace-test-pu--events '((report "alpha"))))))

(ert-deftest zettel-workspace-test-page-unload-a-release-the-daemon-was-not-told-of-keeps-the-page ()
  "An unload whose report fails keeps the page, and says why."
  (zettel-workspace-test-pu--with '("alpha" "beta")
    (zettel-workspace-page-unload-note-shown "beta")
    (zettel-workspace-page-unload-on-roster-update)
    (setq zettel-workspace-test-pu--let-go '("alpha")
          zettel-workspace-test-pu--report 'refused)
    (zettel-workspace-page-unload-on-roster-update)
    (should (member "alpha" zettel-workspace-test-pu--pages))
    (should (zettel-workspace-test-pu--said-p "elisp.page-unload.release-kept" "alpha" "not-reported"))))
