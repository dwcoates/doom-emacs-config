;;; test-startup.el --- ERT tests for Zettel startup.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   bin/background.sh emacs -batch -Q -l ert -l lisp/test-startup.el \
;;     -f ert-run-tests-batch-and-exit
;;
;; Doom's one-time setup, run idle after the editor's first open.  The open
;; itself is test-open-tabs.el's.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- The editor's startup milestones ----

(defvar zettel-workspace-test-startup--queued nil "Every batch handed to the report, newest first.")
(defvar zettel-workspace-test-startup--records nil "Every info record, newest first, as (LEVEL TEXT).")
(defvar zettel-workspace-test-startup--spawned nil "Whether the stubbed daemon was spawned by this Emacs.")
(defvar zettel-workspace-test-startup--folds nil "Every connection the backlog was folded on, newest first.")

(defmacro zettel-workspace-test-startup--with-milestones (&rest body)
  "Run BODY with fresh milestone state, a stepping clock and a recording report.
The clock answers 1, 2, 3, ... seconds since the process start, one per read;
the init instant is 0.5 seconds.  This Emacs spawned its daemon unless BODY
rebinds `zettel-workspace-test-startup--spawned'."
  (declare (indent 0))
  `(let ((zettel-workspace-startup--milestones nil)
         (zettel-workspace-startup--daemon nil)
         (zettel-workspace-startup--ended nil)
         (zettel-workspace-test-startup--queued nil)
         (zettel-workspace-test-startup--records nil)
         (zettel-workspace-test-startup--spawned t)
         (zettel-workspace-test-startup--folds nil)
         (after-init-time nil)
         (clock 0))
     (cl-letf (((symbol-function 'zettel-workspace-startup--since-process-start)
                (lambda (&optional at) (if at 0.5 (setq clock (1+ clock)))))
               ((symbol-function 'zettel-workspace-daemon--spawned-here-p)
                (lambda () zettel-workspace-test-startup--spawned))
               ((symbol-function 'zettel-workspace--emit-info)
                (lambda (_ws fmt &rest args) (push (list 'info (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-startup--records)))
               ((symbol-function 'zettel-workspace-latency-report-startup)
                (lambda (milestones) (push milestones zettel-workspace-test-startup--queued)))
               ((symbol-function 'zettel-workspace-verbs-fold-backlog)
                (lambda (conn) (push conn zettel-workspace-test-startup--folds))))
       ,@body)))

(defun zettel-workspace-test-startup--queued-milestones (&optional n)
  "The milestones of the Nth newest batch handed over (0 the newest), as (MILESTONE
DAEMON SECONDS)."
  (mapcar (lambda (m) (list (plist-get m :milestone) (plist-get m :daemon) (plist-get m :seconds)))
          (nth (or n 0) zettel-workspace-test-startup--queued)))

(ert-deftest zettel-workspace-test-startup-a-milestone-is-reached-once ()
  "A milestone reached twice keeps its first instant."
  (zettel-workspace-test-startup--with-milestones
    ;; Act
    (zettel-workspace-startup-reach :first-tab)
    (zettel-workspace-startup-reach :first-tab)
    ;; Assert
    (should (equal zettel-workspace-startup--milestones '((:first-tab . 1))))))

(ert-deftest zettel-workspace-test-startup-init-is-read-off-after-init-time-first ()
  "The init instant is recorded before the first other milestone, at its own time."
  (zettel-workspace-test-startup--with-milestones
    ;; Arrange
    (setq after-init-time (current-time))
    ;; Act
    (zettel-workspace-startup-reach :daemon-linked)
    ;; Assert
    (should (equal zettel-workspace-startup--milestones '((:init . 0.5) (:daemon-linked . 1))))))

(ert-deftest zettel-workspace-test-startup-the-first-link-up-decides-the-daemon ()
  "The first link-up reaches daemon-linked and names how the daemon came; later
ones change nothing."
  (dolist (case '((t . :spawned) (nil . :running)))
    (zettel-workspace-test-startup--with-milestones
      ;; Arrange
      (setq zettel-workspace-test-startup--spawned (car case))
      ;; Act
      (zettel-workspace-startup-on-link-up 'conn)
      (setq zettel-workspace-test-startup--spawned (not (car case)))
      (zettel-workspace-startup-on-link-up 'conn)
      ;; Assert
      (should (eq zettel-workspace-startup--daemon (cdr case)))
      (should (equal zettel-workspace-startup--milestones '((:daemon-linked . 1)))))))

(ert-deftest zettel-workspace-test-startup-the-first-link-up-folds-the-backlog ()
  "The first link-up folds the sidebar's backlog on its connection."
  (zettel-workspace-test-startup--with-milestones
    ;; Act
    (zettel-workspace-startup-on-link-up 'conn)
    ;; Assert
    (should (equal zettel-workspace-test-startup--folds '(conn)))))

(ert-deftest zettel-workspace-test-startup-a-later-link-up-leaves-the-backlog-fold-alone ()
  "A link-up after the first (a daemon handover) folds nothing, so the user's fold
stands."
  (zettel-workspace-test-startup--with-milestones
    ;; Arrange
    (zettel-workspace-startup-on-link-up 'conn)
    ;; Act
    (zettel-workspace-startup-on-link-up 'later-conn)
    ;; Assert
    (should (equal zettel-workspace-test-startup--folds '(conn)))))

(ert-deftest zettel-workspace-test-startup-nothing-is-reported-before-the-startup-ends ()
  "Milestones wait for the startup's end, so they travel as one batch."
  (zettel-workspace-test-startup--with-milestones
    ;; Act
    (zettel-workspace-startup-on-link-up 'conn)
    (zettel-workspace-startup-reach :first-tab)
    ;; Assert
    (should-not zettel-workspace-test-startup--queued)))

(ert-deftest zettel-workspace-test-startup-the-end-hands-every-milestone-to-the-report ()
  "The startup's end hands every milestone, with the daemon arm, to the report in
one batch."
  (zettel-workspace-test-startup--with-milestones
    ;; Arrange
    (setq zettel-workspace-test-startup--spawned nil)
    (zettel-workspace-startup-on-link-up 'conn)
    (zettel-workspace-startup-reach :first-tab)
    ;; Act
    (zettel-workspace-startup-ended)
    ;; Assert
    (should (= (length zettel-workspace-test-startup--queued) 1))
    (should (equal (zettel-workspace-test-startup--queued-milestones)
                   '((:daemon-linked :running 1) (:first-tab :running 2) (:all-tabs :running 3))))
    (should (assoc '(info "elisp.startup.report queued milestones=3 daemon=:running")
                   (mapcar #'list zettel-workspace-test-startup--records)))))

(ert-deftest zettel-workspace-test-startup-a-milestone-after-the-end-is-handed-over-at-once ()
  "A milestone first reached after the end goes to the report on its own."
  (zettel-workspace-test-startup--with-milestones
    ;; Arrange
    (zettel-workspace-startup-on-link-up 'conn)
    (zettel-workspace-startup-ended)
    ;; Act
    (zettel-workspace-startup-reach :first-tab)
    ;; Assert
    (should (= (length zettel-workspace-test-startup--queued) 2))
    (should (equal (zettel-workspace-test-startup--queued-milestones) '((:first-tab :spawned 3))))))

(ert-deftest zettel-workspace-test-startup-a-link-up-hands-nothing-over ()
  "A link-up only reaches daemon-linked: sending what waits is the report's own
job."
  (zettel-workspace-test-startup--with-milestones
    ;; Arrange
    (zettel-workspace-startup-on-link-up 'conn)
    (zettel-workspace-startup-ended)
    ;; Act
    (zettel-workspace-startup-on-link-up 'conn)
    ;; Assert
    (should (= (length zettel-workspace-test-startup--queued) 1))))

(ert-deftest zettel-workspace-test-startup-an-end-before-any-link-up-is-fatal ()
  "A startup that ended naming no daemon is an invariant violation, raised loudly."
  (zettel-workspace-test-startup--with-milestones
    (let (fatals)
      (cl-letf (((symbol-function 'zettel-workspace--emit-fatal)
                 (zettel-workspace-test--fatal-into fatals)))
        ;; Act / Assert
        (should-error (zettel-workspace-startup-ended))
        (should-not zettel-workspace-test-startup--queued)))))

;;;; ---- Doom's one-time setup at idle ----

(defvar zettel-workspace-test-startup--file-hook nil "Stands in for `doom-first-file-hook'.")
(defvar zettel-workspace-test-startup--buffer-hook nil "Stands in for `doom-first-buffer-hook'.")
(defvar zettel-workspace-test-startup--hook-runs nil "Every hook the stubbed `doom-run-hooks' ran, in order.")
(defvar zettel-workspace-test-startup--armed nil "Every timer armed, as (KIND SECS FUNCTION).")

(defun zettel-workspace-test-startup--first-hooks-timer-p (fn)
  "Return non-nil when FN is one of the idle run's own timer functions."
  (memq fn '(zettel-workspace-startup--first-hooks-run
             zettel-workspace-startup--first-hooks-arm-or-run)))

(defmacro zettel-workspace-test-startup--with-first-hooks (idle &rest body)
  "Run BODY with stand-in first hooks, a stubbed Doom runner, and timers recorded.
IDLE is what `current-idle-time' answers, in seconds, or nil for not idle.
The stand-in hooks start empty; nothing is really scheduled, and only the
idle run's own timers are recorded (Emacs arms others, such as undo's)."
  (declare (indent 1))
  `(let ((zettel-workspace-startup--first-hooks '(zettel-workspace-test-startup--file-hook
                                            zettel-workspace-test-startup--buffer-hook))
         (zettel-workspace-startup--first-hooks-timer nil)
         (zettel-workspace-test-startup--file-hook nil)
         (zettel-workspace-test-startup--buffer-hook nil)
         (zettel-workspace-test-startup--hook-runs nil)
         (zettel-workspace-test-startup--armed nil))
     (cl-letf (((symbol-function 'doom-run-hooks)
                (lambda (&rest hooks)
                  (dolist (hook hooks)
                    (setq zettel-workspace-test-startup--hook-runs
                          (append zettel-workspace-test-startup--hook-runs (list hook)))
                    (run-hooks hook))))
               ((symbol-function 'current-idle-time)
                (lambda () (and ,idle (seconds-to-time ,idle))))
               ((symbol-function 'run-at-time)
                (lambda (secs _repeat fn &rest _)
                  (when (zettel-workspace-test-startup--first-hooks-timer-p fn)
                    (push (list 'clock secs fn) zettel-workspace-test-startup--armed)
                    'clock-timer)))
               ((symbol-function 'run-with-idle-timer)
                (lambda (secs _repeat fn &rest _)
                  (when (zettel-workspace-test-startup--first-hooks-timer-p fn)
                    (push (list 'idle secs fn) zettel-workspace-test-startup--armed)
                    'idle-timer))))
       ,@body)))

(ert-deftest zettel-workspace-test-startup-first-hooks-run-a-pending-hook-once ()
  "A pending hook is run through Doom's runner exactly once."
  (zettel-workspace-test-startup--with-first-hooks nil
    ;; Arrange
    (let ((calls 0))
      (setq zettel-workspace-test-startup--buffer-hook (list (lambda () (cl-incf calls))))
      ;; Act
      (zettel-workspace-startup--first-hooks-run)
      (zettel-workspace-startup--first-hooks-run)
      ;; Assert
      (should (= calls 1)))))

(ert-deftest zettel-workspace-test-startup-first-hooks-run-clears-the-hook ()
  "A hook the idle run ran is set to nil, as Doom clears it."
  (zettel-workspace-test-startup--with-first-hooks nil
    ;; Arrange
    (setq zettel-workspace-test-startup--buffer-hook (list #'ignore))
    ;; Act
    (zettel-workspace-startup--first-hooks-run)
    ;; Assert
    (should (null zettel-workspace-test-startup--buffer-hook))))

(ert-deftest zettel-workspace-test-startup-first-hooks-run-leaves-a-run-hook-alone ()
  "A hook already run (nil) is never handed to Doom's runner."
  (zettel-workspace-test-startup--with-first-hooks nil
    ;; Arrange
    (setq zettel-workspace-test-startup--buffer-hook (list #'ignore))
    ;; Act
    (zettel-workspace-startup--first-hooks-run)
    ;; Assert
    (should (equal zettel-workspace-test-startup--hook-runs
                   '(zettel-workspace-test-startup--buffer-hook)))))

(ert-deftest zettel-workspace-test-startup-first-hooks-run-file-before-buffer ()
  "Both pending hooks run file first, the order Doom runs them at init."
  (zettel-workspace-test-startup--with-first-hooks nil
    ;; Arrange
    (setq zettel-workspace-test-startup--file-hook (list #'ignore)
          zettel-workspace-test-startup--buffer-hook (list #'ignore))
    ;; Act
    (zettel-workspace-startup--first-hooks-run)
    ;; Assert
    (should (equal zettel-workspace-test-startup--hook-runs
                   '(zettel-workspace-test-startup--file-hook
                     zettel-workspace-test-startup--buffer-hook)))))

(ert-deftest zettel-workspace-test-startup-first-hooks-run-is-a-no-op-after-a-switch ()
  "A switch that ran the hook first (Doom cleared it) leaves the timer nothing to
do."
  (zettel-workspace-test-startup--with-first-hooks nil
    ;; Arrange: Doom's own switch path runs the hook and clears it.
    (setq zettel-workspace-test-startup--buffer-hook (list #'ignore))
    (zettel-workspace-startup-first-hooks-arm)
    (setq zettel-workspace-test-startup--buffer-hook nil)
    ;; Act: the armed timer fires.
    (funcall (nth 2 (car zettel-workspace-test-startup--armed)))
    ;; Assert
    (should (null zettel-workspace-test-startup--hook-runs))))

(ert-deftest zettel-workspace-test-startup-first-hooks-run-clears-a-hook-that-signals ()
  "A hook that signals is still cleared, so no half-run hook is left behind."
  (zettel-workspace-test-startup--with-first-hooks nil
    ;; Arrange
    (setq zettel-workspace-test-startup--buffer-hook (list (lambda () (error "Boom"))))
    (cl-letf (((symbol-function 'zettel-workspace--emit-error) #'ignore))
      ;; Act
      (ignore-errors (zettel-workspace-startup--first-hooks-run)))
    ;; Assert
    (should (null zettel-workspace-test-startup--buffer-hook))))

(ert-deftest zettel-workspace-test-startup-first-hooks-run-resignals-a-hook-failure ()
  "A hook's failure is re-signalled, never swallowed."
  (zettel-workspace-test-startup--with-first-hooks nil
    ;; Arrange
    (setq zettel-workspace-test-startup--buffer-hook (list (lambda () (error "Boom"))))
    (cl-letf (((symbol-function 'zettel-workspace--emit-error) #'ignore))
      ;; Act / Assert
      (should-error (zettel-workspace-startup--first-hooks-run)))))

(ert-deftest zettel-workspace-test-startup-first-hooks-run-records-a-hook-failure ()
  "A hook's failure is recorded at the error level, naming the hook."
  (zettel-workspace-test-startup--with-first-hooks nil
    ;; Arrange
    (setq zettel-workspace-test-startup--buffer-hook (list (lambda () (error "Boom"))))
    (let ((errors nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Act
        (ignore-errors (zettel-workspace-startup--first-hooks-run)))
      ;; Assert
      (should (string-match-p "hook=zettel-workspace-test-startup--buffer-hook failed"
                              (car errors))))))

(ert-deftest zettel-workspace-test-startup-first-hooks-run-logs-one-info-record ()
  "A run records one INFO line naming the hooks it ran and the milliseconds."
  (zettel-workspace-test-startup--with-first-hooks nil
    ;; Arrange
    (setq zettel-workspace-test-startup--buffer-hook (list #'ignore))
    (let ((infos nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into infos)))
        ;; Act
        (zettel-workspace-startup--first-hooks-run))
      ;; Assert
      (should (= (length infos) 1))
      (should (string-match-p
               "\\`elisp.startup.first-hooks-idle ran=zettel-workspace-test-startup--buffer-hook ms=[0-9]+\\'"
               (car infos))))))

(ert-deftest zettel-workspace-test-startup-first-hooks-arm-uses-an-idle-timer-when-busy ()
  "Armed while Emacs is not idle, the run waits on an idle timer for the delay."
  (zettel-workspace-test-startup--with-first-hooks nil
    ;; Arrange
    (setq zettel-workspace-test-startup--buffer-hook (list #'ignore))
    ;; Act
    (zettel-workspace-startup-first-hooks-arm)
    ;; Assert
    (should (equal zettel-workspace-test-startup--armed
                   (list (list 'idle zettel-workspace-startup--first-hooks-idle-delay
                               #'zettel-workspace-startup--first-hooks-run))))))

(ert-deftest zettel-workspace-test-startup-first-hooks-arm-uses-the-clock-deep-into-idle ()
  "Armed after Emacs sat idle past the delay, the run waits the delay on the clock.
An idle timer armed then would wait for the stretch after the next key."
  (zettel-workspace-test-startup--with-first-hooks 30
    ;; Arrange
    (setq zettel-workspace-test-startup--buffer-hook (list #'ignore))
    ;; Act
    (zettel-workspace-startup-first-hooks-arm)
    ;; Assert
    (should (equal zettel-workspace-test-startup--armed
                   (list (list 'clock zettel-workspace-startup--first-hooks-idle-delay
                               #'zettel-workspace-startup--first-hooks-arm-or-run))))))

(ert-deftest zettel-workspace-test-startup-first-hooks-arm-arms-nothing-with-nothing-pending ()
  "With every hook already run, nothing is armed."
  (zettel-workspace-test-startup--with-first-hooks nil
    ;; Act
    (zettel-workspace-startup-first-hooks-arm)
    ;; Assert
    (should (null zettel-workspace-test-startup--armed))))

(ert-deftest zettel-workspace-test-startup-first-hooks-arm-arms-once ()
  "A second arm while one timer is armed arms nothing more."
  (zettel-workspace-test-startup--with-first-hooks nil
    ;; Arrange
    (setq zettel-workspace-test-startup--buffer-hook (list #'ignore))
    (zettel-workspace-startup-first-hooks-arm)
    ;; Act
    (zettel-workspace-startup-first-hooks-arm)
    ;; Assert
    (should (= (length zettel-workspace-test-startup--armed) 1))))

(ert-deftest zettel-workspace-test-startup-first-hooks-arm-or-run-runs-when-idle-long-enough ()
  "The clock timer, firing while Emacs still sits idle past the delay, runs the
hooks."
  (zettel-workspace-test-startup--with-first-hooks 30
    ;; Arrange
    (setq zettel-workspace-test-startup--buffer-hook (list #'ignore))
    ;; Act
    (zettel-workspace-startup--first-hooks-arm-or-run)
    ;; Assert
    (should (equal zettel-workspace-test-startup--hook-runs
                   '(zettel-workspace-test-startup--buffer-hook)))))

(ert-deftest zettel-workspace-test-startup-first-hooks-arm-or-run-waits-after-input ()
  "The clock timer, firing after input broke the idle stretch, arms an idle timer."
  (zettel-workspace-test-startup--with-first-hooks 0.1
    ;; Arrange
    (setq zettel-workspace-test-startup--buffer-hook (list #'ignore))
    ;; Act
    (zettel-workspace-startup--first-hooks-arm-or-run)
    ;; Assert
    (should (null zettel-workspace-test-startup--hook-runs))
    (should (equal (car (car zettel-workspace-test-startup--armed)) 'idle))))

(provide 'test-startup)
;;; test-startup.el ends here
