;;; test-notifications.el --- Tests for Zettel notifications -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for notifications.el -- Emacs's three parts in the daemon's desktop
;; notifications: reporting whether Emacs is focused, selecting the workspace
;; a focus gain's claim names, and selecting the workspace a clicked banner
;; names.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- The recorder ----

(defmacro zettel-workspace-test-notifications--recording (&rest body)
  "Run BODY with the switch request and every log level recorded.
`switches' collects (REF . TRIGGER), `records' each (LEVEL . LINE), LEVEL
one of `debug', `info', `warn' and `error'."
  `(let ((switches nil)
         (records nil))
     (cl-letf (((symbol-function 'zettel-workspace-host-request-switch)
                (lambda (ref trigger &rest _) (push (cons ref trigger) switches) t))
               ((symbol-function 'zettel-workspace--emit-log)
                (zettel-workspace-test--record-leveled-into records 'debug))
               ((symbol-function 'zettel-workspace--emit-info)
                (zettel-workspace-test--record-leveled-into records 'info))
               ((symbol-function 'zettel-workspace--emit-warn)
                (zettel-workspace-test--record-leveled-into records 'warn))
               ((symbol-function 'zettel-workspace--emit-error)
                (zettel-workspace-test--record-leveled-into records 'error)))
       ,@body)))

(defun zettel-workspace-test-notifications--recorded-p (records level pattern)
  "Non-nil when RECORDS holds a LEVEL line matching PATTERN."
  (seq-some (lambda (record) (and (eq (car record) level) (string-match-p pattern (cdr record))))
            records))

(ert-deftest zettel-workspace-test-notifications-recorder-records-each-level ()
  "The recorder files each log level's formatted line under its level."
  (zettel-workspace-test-notifications--recording
   (zettel-workspace--log 'scope "d {value}" :value 1)
   (zettel-workspace--info 'scope "i {value}" :value 2)
   (zettel-workspace--warn 'scope "w {value}" :value 3)
   (zettel-workspace--error 'scope "e {value}" :value 4)
   (should (equal records '((error . "e 4") (warn . "w 3") (info . "i 2") (debug . "d 1"))))))

(ert-deftest zettel-workspace-test-notifications-recorder-records-switches ()
  "The recorder records each switch request instead of making it."
  (zettel-workspace-test-notifications--recording
   (should (zettel-workspace-host-request-switch '(:id "ws") 'trigger))
   (should (equal switches '(((:id "ws") . trigger))))))

(ert-deftest zettel-workspace-test-notifications-recorded-p-matches-level-and-pattern ()
  "A line matches only under its own level."
  (let ((records '((info . "claim none"))))
    (should (zettel-workspace-test-notifications--recorded-p records 'info "none"))
    (should-not (zettel-workspace-test-notifications--recorded-p records 'error "none"))))

;;;; ---- Tests: reporting the focus ----

(defmacro zettel-workspace-test-notifications--with-reporter (focused conn &rest body)
  "Run BODY with the focus reporter's state fresh, Emacs FOCUSED, and CONN newest.
Every `ReportEditorFocus' call is recorded into `calls' as (CONN . REQUEST)
with its callbacks in `answers', so a test answers each one itself."
  (declare (indent 2))
  `(let ((zettel-workspace--focus-serial (zettel-workspace-serial-create))
         (zettel-workspace--focus-report-timer nil)
         (focused-now ,focused)
         (calls nil)
         (answers nil))
     (cl-letf (((symbol-function 'zettel-workspace-link-newest) (lambda () ,conn))
               ((symbol-function 'zettel-workspace--emacs-focused-p) (lambda (&optional _ws) focused-now))
               ((symbol-function 'zettel-workspace-rpc-report-editor-focus)
                (lambda (c request &rest keys)
                  (push (cons c request) calls)
                  (push keys answers))))
       ,@body)))

(defun zettel-workspace-test-notifications--success (claim)
  "Answer a focus report's success carrying the CLAIM oneof."
  (list :arm :success :value (list :claim claim)))

(defconst zettel-workspace-test-notifications--no-gain
  (zettel-workspace-test-notifications--success '(:arm :no-gain :value nil))
  "The success a report that was no focus gain is answered with.")

(defun zettel-workspace-test-notifications--banner (id)
  "Answer the success of a focus gain that claimed workspace ID's banner."
  (zettel-workspace-test-notifications--success
   (list :arm :banner :value (list :workspace (list :id id :dir "/work/x")))))

(defun zettel-workspace-test-notifications--answer (keys response)
  "Answer the recorded call whose callbacks are KEYS with RESPONSE."
  (funcall (plist-get keys :on-response) response))

(ert-deftest zettel-workspace-test-focus-report-sends-the-current-focus ()
  "A report tells the live daemon whether Emacs is focused now."
  (zettel-workspace-test-notifications--with-reporter t 'conn
    (zettel-workspace--focus-report)
    (should (equal calls '((conn . (:focus (:arm :focused))))))))

(ert-deftest zettel-workspace-test-focus-report-sends-unfocused ()
  "An unfocused Emacs reports the unfocused arm."
  (zettel-workspace-test-notifications--with-reporter nil 'conn
    (zettel-workspace--focus-report)
    (should (equal calls '((conn . (:focus (:arm :unfocused))))))))

(ert-deftest zettel-workspace-test-focus-report-with-no-link-sends-nothing ()
  "With no link standing there is nothing to tell: the next stream states it."
  (zettel-workspace-test-notifications--with-reporter t nil
    (zettel-workspace--focus-report)
    (should-not calls)
    (should-not (zettel-workspace-serial-in-flight zettel-workspace--focus-serial))))

(ert-deftest zettel-workspace-test-focus-report-in-flight-owes-the-next ()
  "A change while a report is in flight sends nothing yet and is owed."
  (zettel-workspace-test-notifications--with-reporter t 'conn
    (zettel-workspace--focus-report)
    (zettel-workspace--focus-report)
    (should (= (length calls) 1))
    (should (zettel-workspace-serial-owed zettel-workspace--focus-serial))))

(ert-deftest zettel-workspace-test-focus-report-sends-the-owed-current-focus-when-answered ()
  "Once the in-flight report is answered, the owed one sends the focus held NOW."
  (zettel-workspace-test-notifications--with-reporter t 'conn
    (zettel-workspace--focus-report)
    (setq focused-now nil)
    (zettel-workspace--focus-report)
    (zettel-workspace-test-notifications--answer (car answers) zettel-workspace-test-notifications--no-gain)
    (should (equal (car calls) '(conn . (:focus (:arm :unfocused)))))
    (should (= (length calls) 2))))

(ert-deftest zettel-workspace-test-focus-report-answered-with-nothing-owed-ends ()
  "An answered report with nothing owed leaves no report in flight."
  (zettel-workspace-test-notifications--with-reporter t 'conn
    (zettel-workspace--focus-report)
    (zettel-workspace-test-notifications--answer (car answers) zettel-workspace-test-notifications--no-gain)
    (should-not (zettel-workspace-serial-in-flight zettel-workspace--focus-serial))
    (should (= (length calls) 1))))

(ert-deftest zettel-workspace-test-focus-report-refusal-is-recorded-at-info ()
  "A no_emacs_stream refusal is the ordinary reconnect gap, recorded at INFO."
  (zettel-workspace-test-notifications--with-reporter t 'conn
    (zettel-workspace-test-notifications--recording
     (zettel-workspace--focus-report)
     (zettel-workspace-test-notifications--answer
      (car answers) '(:arm :error :value (:cause (:arm :no-emacs-stream :value nil))))
     (should (zettel-workspace-test-notifications--recorded-p records 'info "focus-report refused focused=t"))
     (should-not (zettel-workspace-serial-in-flight zettel-workspace--focus-serial)))))

(ert-deftest zettel-workspace-test-focus-report-transport-failure-is-an-error ()
  "A transport failure is recorded at ERROR with its detail, and the report ends."
  (zettel-workspace-test-notifications--with-reporter t 'conn
    (zettel-workspace-test-notifications--recording
     (zettel-workspace--focus-report)
     (funcall (plist-get (car answers) :on-failure) '(:kind :connect :message "refused"))
     (should (zettel-workspace-test-notifications--recorded-p records 'error "focus-report failed focused=t detail=.*refused"))
     (should-not (zettel-workspace-serial-in-flight zettel-workspace--focus-serial)))))

(ert-deftest zettel-workspace-test-focus-report-unknown-arm-is-an-error ()
  "An answer arm the reporter does not know is recorded at ERROR."
  (zettel-workspace-test-notifications--with-reporter t 'conn
    (zettel-workspace-test-notifications--recording
     (zettel-workspace--focus-report)
     (zettel-workspace-test-notifications--answer (car answers) '(:arm :mystery :value nil))
     (should (zettel-workspace-test-notifications--recorded-p records 'error "focus-report unknown-arm")))))

(ert-deftest zettel-workspace-test-focus-changed-coalesces-into-one-timer ()
  "Two focus changes in one command loop schedule ONE report."
  (zettel-workspace-test-notifications--with-reporter t 'conn
    (let ((scheduled 0))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (&rest _) (cl-incf scheduled) (timer-create))))
        (zettel-workspace--focus-changed)
        (zettel-workspace--focus-changed))
      (should (= scheduled 1)))))

(ert-deftest zettel-workspace-test-focus-changed-runs-the-settled-hook-once-settled ()
  "The coalesced timer runs `zettel-workspace-focus-settled-hook' and clears
itself."
  (zettel-workspace-test-notifications--with-reporter t 'conn
    (let ((zettel-workspace-focus-settled-hook nil)
          (ran 0)
          (fire nil))
      (add-hook 'zettel-workspace-focus-settled-hook (lambda () (cl-incf ran)))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (_time _repeat fn) (setq fire fn) (timer-create))))
        (zettel-workspace--focus-changed))
      ;; Act
      (funcall fire)
      ;; Assert
      (should (= ran 1))
      (should (null zettel-workspace--focus-report-timer)))))

(ert-deftest zettel-workspace-test-focus-report-on-link-reports ()
  "A daemon that becomes the live one is told the focus Emacs holds now."
  (zettel-workspace-test-notifications--with-reporter t 'conn
    (zettel-workspace--focus-report-on-link 'old 'new)
    (should (equal calls '((conn . (:focus (:arm :focused))))))))

(ert-deftest zettel-workspace-test-focus-reporter-rides-the-link-hooks ()
  "The reporter is on the link-up, acceptance and promotion hooks, and on focus
changes."
  (should (memq #'zettel-workspace--focus-report-on-link zettel-workspace-link-up-functions))
  (should (memq #'zettel-workspace--focus-report-on-link zettel-workspace-link-handover-functions))
  (should (memq #'zettel-workspace--focus-report-on-link zettel-workspace-link-promote-functions))
  (should (advice-function-member-p #'zettel-workspace--focus-changed after-focus-change-function))
  (should (memq #'zettel-workspace--focus-report zettel-workspace-focus-settled-hook)))

;;;; ---- Tests: the claim a focus gain makes ----

(defun zettel-workspace-test-notifications--claim (id)
  "Return the decoded `:banner' claim naming the workspace ID."
  (plist-get (plist-get (zettel-workspace-test-notifications--banner id) :value) :claim))

(defmacro zettel-workspace-test-notifications--with-rows (rows &rest body)
  "Run BODY with the roster listing ROWS, each (ID . CLOSED)."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace-roster-row-of-id)
              (lambda (id) (let ((row (assoc id ,rows)))
                             (and row (list :finished (list :finished (if (cdr row) t :false)))))))
             ((symbol-function 'zettel-workspace-roster-row-finished-p)
              (lambda (row) (eq (plist-get (plist-get row :finished) :finished) t))))
     ,@body))

(ert-deftest zettel-workspace-test-focus-gain-claim-selects-the-banners-workspace ()
  "A report answered with a claimed banner requests the switch to its workspace."
  (zettel-workspace-test-notifications--with-reporter t 'conn
    (zettel-workspace-test-notifications--recording
     (zettel-workspace-test-notifications--with-rows '(("id-1" . nil))
       (zettel-workspace--focus-report)
       (zettel-workspace-test-notifications--answer (car answers) (zettel-workspace-test-notifications--banner "id-1")))
     (should (equal (mapcar (lambda (switch) (cons (plist-get (car switch) :id) (cdr switch))) switches)
                    '(("id-1" . notification-focus))))
     (should (zettel-workspace-test-notifications--recorded-p records 'info "claim banner id=id-1"))
     (should-not (zettel-workspace-serial-in-flight zettel-workspace--focus-serial)))))

(ert-deftest zettel-workspace-test-focus-gain-claim-is-one-call ()
  "The switch a claimed banner asks for needs no call beyond the report."
  (zettel-workspace-test-notifications--with-reporter t 'conn
    (zettel-workspace-test-notifications--recording
     (zettel-workspace-test-notifications--with-rows '(("id-1" . nil))
       (zettel-workspace--focus-report)
       (zettel-workspace-test-notifications--answer (car answers) (zettel-workspace-test-notifications--banner "id-1")))
     (should (= (length calls) 1))
     (should (= (length switches) 1)))))

(ert-deftest zettel-workspace-test-focus-gain-claim-of-an-unheld-workspace-lands-on-it ()
  "A claimed banner of an open workspace this editor does not hold still lands."
  (zettel-workspace-test-notifications--recording
   (zettel-workspace-test-notifications--with-rows '(("id-folded" . nil))
     (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) #'ignore))
       (zettel-workspace--focus-claim-answered t (zettel-workspace-test-notifications--claim "id-folded"))))
   (should (equal (plist-get (caar switches) :id) "id-folded"))
   (should (zettel-workspace-test-notifications--recorded-p records 'info "claim banner id=id-folded held=nil"))))

(ert-deftest zettel-workspace-test-focus-gain-claim-of-a-closed-workspace-moves-nothing ()
  "A claimed banner whose workspace has closed moves the user nowhere."
  (zettel-workspace-test-notifications--recording
   (zettel-workspace-test-notifications--with-rows '(("id-shut" . t))
     (zettel-workspace--focus-claim-answered t (zettel-workspace-test-notifications--claim "id-shut")))
   (should-not switches)
   (should (zettel-workspace-test-notifications--recorded-p records 'info "claim banner-without-tab id=id-shut"))))

(ert-deftest zettel-workspace-test-focus-gain-claim-of-a-workspace-gone-moves-nothing ()
  "A claimed banner whose workspace the roster no longer lists moves the user
nowhere."
  (zettel-workspace-test-notifications--recording
   (zettel-workspace-test-notifications--with-rows '()
     (zettel-workspace--focus-claim-answered t (zettel-workspace-test-notifications--claim "id-gone")))
   (should-not switches)
   (should (zettel-workspace-test-notifications--recorded-p records 'info "claim banner-without-tab id=id-gone"))))

(ert-deftest zettel-workspace-test-focus-gain-with-nothing-held-moves-nothing ()
  "A gain with no banner held leaves the user where they are."
  (zettel-workspace-test-notifications--recording
   (zettel-workspace--focus-claim-answered t '(:arm :nothing-held :value nil))
   (should-not switches)
   (should (zettel-workspace-test-notifications--recorded-p records 'debug "focus-report ok focused=t claim=nothing-held"))))

(ert-deftest zettel-workspace-test-focus-report-that-is-no-gain-moves-nothing ()
  "A report that was no gain moves nothing."
  (zettel-workspace-test-notifications--recording
   (zettel-workspace--focus-claim-answered nil '(:arm :no-gain :value nil))
   (should-not switches)
   (should (zettel-workspace-test-notifications--recorded-p records 'debug "focus-report ok focused=nil claim=no-gain"))))

(ert-deftest zettel-workspace-test-focus-claim-unknown-arm-is-an-error ()
  "A claim arm Emacs does not know is recorded at ERROR and moves nothing."
  (zettel-workspace-test-notifications--recording
   (zettel-workspace--focus-claim-answered t '(:arm :mystery :value nil))
   (should-not switches)
   (should (zettel-workspace-test-notifications--recorded-p records 'error "claim unknown-arm focused=t arm=:mystery"))))

(ert-deftest zettel-workspace-test-refused-focus-report-moves-nothing ()
  "A focus the daemon refused claimed nothing, so nothing moves."
  (zettel-workspace-test-notifications--with-reporter t 'conn
    (zettel-workspace-test-notifications--recording
     (zettel-workspace--focus-report)
     (zettel-workspace-test-notifications--answer
      (car answers) '(:arm :error :value (:cause (:arm :no-emacs-stream :value nil))))
     (should-not switches))))

;;;; ---- Tests: zettel-workspace--notification-activate ----

(defmacro zettel-workspace-test-notifications--activating (&rest body)
  "Run BODY recording, with the selected frame `frame' and its focusing
recorded into `focused'."
  `(zettel-workspace-test-notifications--recording
    (let ((focused nil))
      (cl-letf (((symbol-function 'selected-frame) (lambda () 'frame))
                ((symbol-function 'select-frame-set-input-focus)
                 (lambda (frame) (setq focused frame))))
        ,@body))))

(ert-deftest zettel-workspace-test-activate-requests-the-workspace ()
  "A banner click REQUESTS the workspace's selection of the daemon, by its ref.
Like every switch trigger, the frame follows the roster's `current'."
  (zettel-workspace-test-notifications--activating
   (zettel-workspace--notification-activate '(:id "id-a" :dir "/w/a"))
   (should (equal switches '(((:id "id-a" :dir "/w/a") . notification))))))

(ert-deftest zettel-workspace-test-activate-moves-no-frame-itself ()
  "A banner click never switches the frame locally."
  (zettel-workspace-test-notifications--activating
   (let (jumped)
     (cl-letf (((symbol-function 'zettel-workspace--ws-switch)
                (lambda (ws &rest _) (setq jumped ws))))
       (zettel-workspace--notification-activate '(:id "id-a" :dir "/w/a"))
       (should-not jumped)))))

(ert-deftest zettel-workspace-test-activate-focuses-selected-frame ()
  "Activate should focus the selected frame so Emacs comes forward."
  (zettel-workspace-test-notifications--activating
   (zettel-workspace--notification-activate '(:id "id-a" :dir "/w/a"))
   (should (eq focused 'frame))))

;;;; ---- Tests: zettel-workspace--emacs-focused-p ----

(ert-deftest zettel-workspace-test-emacs-focused-p-with-no-workspace-records-centrally ()
  "With no WS, the focus observation names the CENTRAL scope explicitly.
Desktop focus is a global fact.  Passing nil down the workspace-owned
rung with nothing else naming a workspace earns
`elisp.core.log-routing-error' at ERROR -- correctly, since missing
attribution at a call site is a defect no directory can supply -- so this
call site states the central scope instead of leaving one missing."
  ;; Arrange.
  (let ((scopes nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log-verbose)
               (lambda (ws &rest _) (push ws scopes))))
      ;; Act.
      (let ((noninteractive t))
        (zettel-workspace--emacs-focused-p))
      ;; Assert.
      (should (equal scopes (list zettel-workspace--global-log-scope))))))

(ert-deftest zettel-workspace-test-emacs-focused-p-with-a-workspace-records-on-it ()
  "With a WS, the focus observation is attributed to that workspace."
  ;; Arrange.
  (let ((scopes nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-log-verbose)
               (lambda (ws &rest _) (push ws scopes))))
      ;; Act.
      (let ((noninteractive t))
        (zettel-workspace--emacs-focused-p "ws1"))
      ;; Assert.
      (should (equal scopes (list "ws1"))))))

(ert-deftest zettel-workspace-test-emacs-focused-p-nil-in-batch ()
  "Under `noninteractive', emacs-focused-p returns nil without scanning frames."
  (cl-letf (((symbol-function 'frame-list)
             (lambda () (error "frame-list must not run under noninteractive"))))
    (let ((noninteractive t))
      (should-not (zettel-workspace--emacs-focused-p)))))

(ert-deftest zettel-workspace-test-emacs-focused-p-true-when-frame-focused ()
  "emacs-focused-p is non-nil when a frame holds OS focus."
  (cl-letf (((symbol-function 'frame-list) (lambda () (list 'f1)))
            ((symbol-function 'frame-focus-state) (lambda (_frame) t)))
    (let ((noninteractive nil))
      (should (zettel-workspace--emacs-focused-p)))))

(ert-deftest zettel-workspace-test-emacs-focused-p-false-when-no-frame-focused ()
  "emacs-focused-p is nil when every frame reports no focus."
  (cl-letf (((symbol-function 'frame-list) (lambda () (list 'f1 'f2)))
            ((symbol-function 'frame-focus-state) (lambda (_frame) nil)))
    (let ((noninteractive nil))
      (should-not (zettel-workspace--emacs-focused-p)))))

(ert-deftest zettel-workspace-test-emacs-focused-p-scans-all-frames ()
  "emacs-focused-p is non-nil when a non-selected background frame is focused."
  (cl-letf (((symbol-function 'frame-list) (lambda () (list 'f1 'f2)))
            ((symbol-function 'frame-focus-state)
             (lambda (frame) (when (eq frame 'f2) t))))
    (let ((noninteractive nil))
      (should (zettel-workspace--emacs-focused-p)))))

(ert-deftest zettel-workspace-test-emacs-focused-p-unknown-counts-as-focused ()
  "A frame whose focus is `unknown' counts as focused (conservative suppress)."
  (cl-letf (((symbol-function 'frame-list) (lambda () (list 'f1)))
            ((symbol-function 'frame-focus-state) (lambda (_frame) 'unknown)))
    (let ((noninteractive nil))
      (should (zettel-workspace--emacs-focused-p)))))

(provide 'test-notifications)

;;; test-notifications.el ends here
