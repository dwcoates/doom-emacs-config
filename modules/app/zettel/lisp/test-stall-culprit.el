;;; test-stall-culprit.el --- ERT tests for Zettel stall-culprit.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run through `zettel test run -ert lisp/test-stall-culprit.el'.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(defvar zettel-workspace-test-stall-culprit--bytes 0
  "What the stubbed allocation counter answers.")

(defvar zettel-workspace-test-stall-culprit--reported nil
  "Each memory window the minute's record reported, newest first.")

(defmacro zettel-workspace-test-stall-culprit--with (&rest body)
  "Run BODY with a settable clock and a fresh culprit window at 100.0.
Each memory window reported to the daemon is pushed onto
`zettel-workspace-test-stall-culprit--reported' instead of being queued."
  (declare (indent 0))
  `(let ((zettel-workspace-stall-culprit--current nil)
         (zettel-workspace-stall-culprit--since 100.0)
         (zettel-workspace-stall-culprit--window nil)
         (zettel-workspace-stall-culprit--gc-at gc-elapsed)
         (zettel-workspace-stall-culprit--suspended nil)
         (zettel-workspace-test-stall-culprit--bytes 0)
         (zettel-workspace-stall-culprit--allocated-at 0)
         (zettel-workspace-stall-culprit--allocations nil)
         (zettel-workspace-stall-culprit--report-from nil)
         (zettel-workspace-test-stall-culprit--reported nil))
     (zettel-workspace-test--with-clock 100.0
       (cl-letf (((symbol-function 'zettel-workspace-stall-culprit--allocated)
                  (lambda () zettel-workspace-test-stall-culprit--bytes))
                 ((symbol-function 'zettel-workspace-latency-report-memory)
                  (lambda (&rest window)
                    (push window zettel-workspace-test-stall-culprit--reported))))
         ,@body))))

(defun zettel-workspace-test-stall-culprit--allocate (bytes)
  "Step the stubbed allocation counter by BYTES."
  (setq zettel-workspace-test-stall-culprit--bytes (+ zettel-workspace-test-stall-culprit--bytes bytes)))

(defun zettel-workspace-test-stall-culprit--advance (seconds)
  "Step the test clock by SECONDS."
  (setq zettel-workspace-test--clock (+ zettel-workspace-test--clock seconds)))

(defun zettel-workspace-test-stall-culprit--unit (key seconds &optional inner)
  "Run unit KEY for SECONDS, then INNER (a thunk) inside it."
  (zettel-workspace-stall-culprit-run
   key (lambda ()
         (zettel-workspace-test-stall-culprit--advance seconds)
         (when inner (funcall inner)))))

(ert-deftest zettel-workspace-test-stall-culprit-a-unit-is-charged-its-time ()
  "A unit's time lands in the window under its key."
  (zettel-workspace-test-stall-culprit--with
    ;; Act
    (zettel-workspace-test-stall-culprit--unit '(timer . zettel-workspace-a) 0.25)
    ;; Assert
    (should (equal zettel-workspace-stall-culprit--window '(((timer . zettel-workspace-a) . 0.25))))))

(ert-deftest zettel-workspace-test-stall-culprit-a-unit-answers-its-function-value ()
  "Timing a unit never changes what its function answers."
  (zettel-workspace-test-stall-culprit--with
    ;; Act / Assert
    (should (equal (zettel-workspace-stall-culprit-run '(timer . zettel-workspace-a) #'list 1 2) '(1 2)))))

(ert-deftest zettel-workspace-test-stall-culprit-repeated-runs-of-a-unit-add-up ()
  "Two runs of one unit in a window are one entry with their sum."
  (zettel-workspace-test-stall-culprit--with
    ;; Act
    (zettel-workspace-test-stall-culprit--unit '(timer . zettel-workspace-a) 0.25)
    (zettel-workspace-test-stall-culprit--unit '(timer . zettel-workspace-a) 0.5)
    ;; Assert
    (should (equal zettel-workspace-stall-culprit--window '(((timer . zettel-workspace-a) . 0.75))))))

(ert-deftest zettel-workspace-test-stall-culprit-a-nested-unit-pauses-its-parent ()
  "A unit run inside another is charged its own time; the parent only the rest."
  (zettel-workspace-test-stall-culprit--with
    ;; Act
    (zettel-workspace-test-stall-culprit--unit
     '(timer . zettel-workspace-outer) 0.25
     (lambda () (zettel-workspace-test-stall-culprit--unit '(process-filter . "WatchHostWorkspace") 0.5)))
    ;; Assert
    (should (equal (sort (copy-sequence zettel-workspace-stall-culprit--window)
                         (lambda (a b) (< (cdr a) (cdr b))))
                   '(((timer . zettel-workspace-outer) . 0.25)
                     ((process-filter . "WatchHostWorkspace") . 0.5))))))

(ert-deftest zettel-workspace-test-stall-culprit-a-unit-that-signals-restores-its-parent ()
  "A unit that exits non-locally is still charged, and its parent resumes."
  (zettel-workspace-test-stall-culprit--with
    ;; Act
    (zettel-workspace-stall-culprit-run
     '(command . zettel-workspace-outer)
     (lambda ()
       (ignore-errors
         (zettel-workspace-stall-culprit-run
          '(timer . zettel-workspace-fails)
          (lambda () (zettel-workspace-test-stall-culprit--advance 0.5) (error "Boom"))))
       ;; Assert
       (should (equal zettel-workspace-stall-culprit--current '(command . zettel-workspace-outer)))))
    ;; Assert
    (should (equal (cdr (assoc '(timer . zettel-workspace-fails) zettel-workspace-stall-culprit--window)) 0.5))
    (should-not zettel-workspace-stall-culprit--current)))

(ert-deftest zettel-workspace-test-stall-culprit-the-longest-unit-is-the-culprit ()
  "Of the timed units, the one that ran longest is named, with its time."
  (zettel-workspace-test-stall-culprit--with
    ;; Arrange
    (zettel-workspace-test-stall-culprit--unit '(timer . zettel-workspace-short) 0.125)
    (zettel-workspace-test-stall-culprit--unit '(command . zettel-workspace-long) 0.375)
    ;; Act
    (let ((taken (zettel-workspace-stall-culprit-take zettel-workspace-test--clock 0.5)))
      ;; Assert
      (should (equal (plist-get taken :culprit) '(:source command :function zettel-workspace-long)))
      (should (= (plist-get taken :ran) 0.375))
      (should (= (plist-get taken :timed) 0.5)))))

(ert-deftest zettel-workspace-test-stall-culprit-a-process-culprit-is-named-by-its-method ()
  "A filter or a sentinel culprit carries its rpc method, not a function."
  (zettel-workspace-test-stall-culprit--with
    ;; Arrange
    (zettel-workspace-test-stall-culprit--unit '(process-sentinel . "WatchHostWorkspace") 0.5)
    ;; Act / Assert
    (should (equal (plist-get (zettel-workspace-stall-culprit-take zettel-workspace-test--clock 0.5) :culprit)
                   '(:source process-sentinel :method "WatchHostWorkspace")))))

(ert-deftest zettel-workspace-test-stall-culprit-an-untimed-stall-is-unattributed ()
  "A stall that outlasts every timed unit by more than any of them ran is
unattributed."
  (zettel-workspace-test-stall-culprit--with
    ;; Arrange
    (zettel-workspace-test-stall-culprit--unit '(timer . zettel-workspace-a) 0.125)
    ;; Act
    (let ((taken (zettel-workspace-stall-culprit-take zettel-workspace-test--clock 1.0)))
      ;; Assert
      (should (equal (plist-get taken :culprit) '(:source unattributed)))
      (should (= (plist-get taken :ran) 0.875)))))

(ert-deftest zettel-workspace-test-stall-culprit-a-window-with-nothing-timed-is-unattributed ()
  "With no unit timed, the whole stall is unattributed."
  (zettel-workspace-test-stall-culprit--with
    ;; Act / Assert
    (should (equal (plist-get (zettel-workspace-stall-culprit-take zettel-workspace-test--clock 0.25) :culprit)
                   '(:source unattributed)))))

(ert-deftest zettel-workspace-test-stall-culprit-garbage-collection-longer-than-any-unit-is-the-culprit ()
  "The collector's growth in the window beats a unit that ran less."
  (zettel-workspace-test-stall-culprit--with
    ;; Arrange
    (setq zettel-workspace-stall-culprit--gc-at (- gc-elapsed 0.4))
    (zettel-workspace-test-stall-culprit--unit '(timer . zettel-workspace-a) 0.25)
    ;; Act
    (let ((taken (zettel-workspace-stall-culprit-take zettel-workspace-test--clock 0.4)))
      ;; Assert
      (should (equal (plist-get taken :culprit) '(:source garbage-collection))))))

(ert-deftest zettel-workspace-test-stall-culprit-take-opens-a-new-window ()
  "Taking a culprit forgets the window, so the next stall starts empty."
  (zettel-workspace-test-stall-culprit--with
    ;; Arrange
    (zettel-workspace-test-stall-culprit--unit '(timer . zettel-workspace-a) 0.25)
    ;; Act
    (zettel-workspace-stall-culprit-take zettel-workspace-test--clock 0.25)
    ;; Assert
    (should-not zettel-workspace-stall-culprit--window)
    (should (= zettel-workspace-stall-culprit--since zettel-workspace-test--clock))))

(ert-deftest zettel-workspace-test-stall-culprit-a-running-unit-is-charged-up-to-the-take ()
  "The unit running when the culprit is taken is charged up to that instant and no
more."
  (zettel-workspace-test-stall-culprit--with
    ;; Act
    (zettel-workspace-stall-culprit-run
     '(timer . zettel-workspace-outer)
     (lambda ()
       (zettel-workspace-test-stall-culprit--advance 0.5)
       ;; Assert
       (should (equal (plist-get (zettel-workspace-stall-culprit-take zettel-workspace-test--clock 0.5) :culprit)
                      '(:source timer :function zettel-workspace-outer)))
       (zettel-workspace-test-stall-culprit--advance 0.125)))
    ;; Assert
    (should (equal zettel-workspace-stall-culprit--window '(((timer . zettel-workspace-outer) . 0.125))))))

(ert-deftest zettel-workspace-test-stall-culprit-reset-forgets-the-window ()
  "A reset drops every charge and restarts the collector baseline."
  (zettel-workspace-test-stall-culprit--with
    ;; Arrange
    (zettel-workspace-test-stall-culprit--unit '(timer . zettel-workspace-a) 0.25)
    (setq zettel-workspace-stall-culprit--gc-at 0.0)
    ;; Act
    (zettel-workspace-stall-culprit-reset zettel-workspace-test--clock)
    ;; Assert
    (should-not zettel-workspace-stall-culprit--window)
    (should (= zettel-workspace-stall-culprit--gc-at gc-elapsed))))

(ert-deftest zettel-workspace-test-stall-culprit-a-minibuffer-wait-is-charged-to-no-unit ()
  "A command waiting in the minibuffer is not charged for the person's time."
  (zettel-workspace-test-stall-culprit--with
    ;; Act
    (zettel-workspace-stall-culprit-run
     '(command . execute-extended-command)
     (lambda ()
       (zettel-workspace-test-stall-culprit--advance 0.125)
       (zettel-workspace-stall-culprit--minibuffer-entered)
       (zettel-workspace-test-stall-culprit--advance 30.0)
       (zettel-workspace-stall-culprit--minibuffer-exited)
       (zettel-workspace-test-stall-culprit--advance 0.125)))
    ;; Assert
    (should (equal zettel-workspace-stall-culprit--window '(((command . execute-extended-command) . 0.25))))))

(ert-deftest zettel-workspace-test-stall-culprit-a-minibuffer-exit-resumes-the-suspended-unit ()
  "Leaving the minibuffer makes the unit it suspended current again."
  (zettel-workspace-test-stall-culprit--with
    ;; Arrange
    (setq zettel-workspace-stall-culprit--current '(command . zettel-workspace-a))
    (zettel-workspace-stall-culprit--minibuffer-entered)
    ;; Act
    (zettel-workspace-stall-culprit--minibuffer-exited)
    ;; Assert
    (should (equal zettel-workspace-stall-culprit--current '(command . zettel-workspace-a)))
    (should-not zettel-workspace-stall-culprit--suspended)))

(ert-deftest zettel-workspace-test-stall-culprit-a-timer-is-named-by-its-function ()
  "The timer advice times a timer under its function's symbol."
  (zettel-workspace-test-stall-culprit--with
    ;; Arrange
    (let ((timer (timer-create)))
      (timer-set-function timer #'zettel-workspace-test-stall-culprit--advance '(0.25))
      ;; Act
      (zettel-workspace-stall-culprit--around-timer (lambda (tm) (apply (timer--function tm) (timer--args tm))) timer))
    ;; Assert
    (should (equal zettel-workspace-stall-culprit--window
                   '(((timer . zettel-workspace-test-stall-culprit--advance) . 0.25))))))

(ert-deftest zettel-workspace-test-stall-culprit-a-closure-timer-is-anonymous ()
  "A timer whose function is a closure is timed as `:anonymous'."
  (zettel-workspace-test-stall-culprit--with
    ;; Arrange
    (let ((timer (timer-create)))
      (timer-set-function timer (lambda () (zettel-workspace-test-stall-culprit--advance 0.25)))
      ;; Act
      (zettel-workspace-stall-culprit--around-timer (lambda (tm) (funcall (timer--function tm))) timer))
    ;; Assert
    (should (equal zettel-workspace-stall-culprit--window '(((timer . :anonymous) . 0.25))))))

(ert-deftest zettel-workspace-test-stall-culprit-a-command-is-named-by-itself ()
  "The command advice times a command under its symbol."
  (zettel-workspace-test-stall-culprit--with
    ;; Act
    (zettel-workspace-stall-culprit--around-command
     (lambda (_cmd &rest _) (zettel-workspace-test-stall-culprit--advance 0.25)) 'zettel-workspace-switch)
    ;; Assert
    (should (equal zettel-workspace-stall-culprit--window '(((command . zettel-workspace-switch) . 0.25))))))

(ert-deftest zettel-workspace-test-stall-culprit-a-wrapped-handler-is-timed-under-its-method ()
  "A wrapped connection handler is timed under (SOURCE . METHOD) and passes its
arguments on."
  (zettel-workspace-test-stall-culprit--with
    ;; Arrange
    (let ((handler (zettel-workspace-stall-culprit-wrap
                    'process-filter "WatchHostWorkspace"
                    (lambda (proc chunk) (zettel-workspace-test-stall-culprit--advance 0.25) (list proc chunk)))))
      ;; Act / Assert
      (should (equal (funcall handler 'p "bytes") '(p "bytes"))))
    ;; Assert
    (should (equal zettel-workspace-stall-culprit--window
                   '(((process-filter . "WatchHostWorkspace") . 0.25))))))

(ert-deftest zettel-workspace-test-stall-culprit-a-unit-is-charged-what-it-allocated ()
  "The bytes allocated while a unit runs are charged to it, a nested unit's to the
nested one."
  (zettel-workspace-test-stall-culprit--with
    ;; Act
    (zettel-workspace-stall-culprit-run
     '(process-filter . "WatchWorkspaceRoster")
     (lambda ()
       (zettel-workspace-test-stall-culprit--allocate 1000)
       (zettel-workspace-stall-culprit-run '(timer . zettel-workspace-a)
                                     (lambda () (zettel-workspace-test-stall-culprit--allocate 300)))
       (zettel-workspace-test-stall-culprit--allocate 24)))
    ;; Assert
    (should (equal (cdr (assoc '(process-filter . "WatchWorkspaceRoster") zettel-workspace-stall-culprit--allocations)) 1024))
    (should (equal (cdr (assoc '(timer . zettel-workspace-a) zettel-workspace-stall-culprit--allocations)) 300))))

;;;; ---- The cost of one call

(ert-deftest zettel-workspace-test-stall-culprit-cost-answers-the-functions-value ()
  "The cost's car is what the function answered on its arguments."
  (zettel-workspace-test-stall-culprit--with
    ;; Act / Assert
    (should (equal (car (zettel-workspace-stall-culprit-cost #'+ 2 3)) 5))))

(ert-deftest zettel-workspace-test-stall-culprit-cost-counts-the-calls-milliseconds-and-kilobytes ()
  "The cost names the call's wall-clock milliseconds and the kilobytes it
allocated."
  (zettel-workspace-test-stall-culprit--with
    ;; Arrange
    (zettel-workspace-test-stall-culprit--allocate 50000)
    ;; Act
    (let ((cost (cdr (zettel-workspace-stall-culprit-cost
                      (lambda ()
                        (zettel-workspace-test-stall-culprit--advance 0.0125)
                        (zettel-workspace-test-stall-culprit--allocate 3072))))))
      ;; Assert
      (should (equal cost '(:elapsed-ms 12.5 :allocated-kb 3))))))

(ert-deftest zettel-workspace-test-stall-culprit-cost-lets-a-signal-through ()
  "A function that signals signals through the cost, which answers nothing."
  (zettel-workspace-test-stall-culprit--with
    ;; Act / Assert
    (should (equal (should-error (zettel-workspace-stall-culprit-cost (lambda () (error "boom"))))
                   '(error "boom")))))

(ert-deftest zettel-workspace-test-stall-culprit-allocation-outside-any-unit-is-untimed ()
  "Bytes allocated while no unit runs are charged to `untimed'."
  (zettel-workspace-test-stall-culprit--with
    ;; Arrange
    (zettel-workspace-test-stall-culprit--allocate 4096)
    ;; Act
    (zettel-workspace-test-stall-culprit--unit '(timer . zettel-workspace-a) 0.25)
    ;; Assert
    (should (equal (cdr (assoc '(untimed) zettel-workspace-stall-culprit--allocations)) 4096))))

(ert-deftest zettel-workspace-test-stall-culprit-the-minute-record-names-the-top-allocators ()
  "The minute's record names the allocators largest first, the untimed remainder
and the collections."
  (zettel-workspace-test-stall-culprit--with
    (let (records)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into records)))
        ;; Arrange
        (zettel-workspace-test-stall-culprit--allocate (* 1 1048576))
        (zettel-workspace-stall-culprit-run '(process-filter . "WatchWorkspaceRoster")
                                      (lambda () (zettel-workspace-test-stall-culprit--allocate (* 3 1048576))))
        (zettel-workspace-stall-culprit-run '(timer . zettel-workspace-a)
                                      (lambda () (zettel-workspace-test-stall-culprit--allocate (* 2 1048576))))
        (setq zettel-workspace-stall-culprit--report-from (cons (- gcs-done 7) (- gc-elapsed 0.5)))
        ;; Act
        (zettel-workspace-stall-culprit-report-allocations)
        ;; Assert
        (should (string-match-p
                 "elisp.alloc.minute allocated-mb=6.0 untimed-mb=1.0 gcs=7 gc-seconds=0.500 threshold=[0-9]+ top=process-filter:WatchWorkspaceRoster=3.0,timer:zettel-workspace-a=2.0,untimed=1.0"
                 (car records)))))))

(ert-deftest zettel-workspace-test-stall-culprit-the-minute-is-reported-as-a-memory-window ()
  "The minute's collections, their seconds and its whole allocation go to the
daemon as one window."
  (zettel-workspace-test-stall-culprit--with
    (cl-letf (((symbol-function 'zettel-workspace--emit-info) #'ignore))
      ;; Arrange
      (zettel-workspace-test-stall-culprit--allocate 1000)
      (zettel-workspace-stall-culprit-run '(timer . zettel-workspace-a)
                                    (lambda () (zettel-workspace-test-stall-culprit--allocate 24)))
      (setq zettel-workspace-stall-culprit--report-from (cons (- gcs-done 7) (- gc-elapsed 0.5)))
      ;; Act
      (zettel-workspace-stall-culprit-report-allocations)
      ;; Assert
      (should (equal (length zettel-workspace-test-stall-culprit--reported) 1))
      (pcase-let ((`(,collections ,seconds ,bytes) (car zettel-workspace-test-stall-culprit--reported)))
        (should (equal collections 7))
        (should (< (abs (- seconds 0.5)) 1e-9))
        (should (equal bytes 1024))))))

(ert-deftest zettel-workspace-test-stall-culprit-the-minute-record-starts-the-next-minute-afresh ()
  "After its record, a minute's allocations are forgotten and the collection
baseline moves."
  (zettel-workspace-test-stall-culprit--with
    (cl-letf (((symbol-function 'zettel-workspace--emit-info) #'ignore))
      ;; Arrange
      (zettel-workspace-test-stall-culprit--unit '(timer . zettel-workspace-a) 0.25)
      (zettel-workspace-test-stall-culprit--allocate 100)
      ;; Act
      (zettel-workspace-stall-culprit-report-allocations)
      ;; Assert
      (should-not zettel-workspace-stall-culprit--allocations)
      (should (equal zettel-workspace-stall-culprit--report-from (cons gcs-done gc-elapsed))))))

(ert-deftest zettel-workspace-test-stall-culprit-the-allocation-record-is-a-registered-timer ()
  "The minute's record is armed through the timer registry, so a reload replaces
it."
  (should (timerp (cdr (assq :allocation-report zettel-workspace--keyed-timers)))))

(ert-deftest zettel-workspace-test-stall-culprit-the-loop-entry-points-are-advised ()
  "Timers, commands and minibuffer waits all pass through the timing."
  ;; Assert
  (should (advice-member-p #'zettel-workspace-stall-culprit--around-timer 'timer-event-handler))
  (should (advice-member-p #'zettel-workspace-stall-culprit--around-command 'command-execute))
  (should (memq #'zettel-workspace-stall-culprit--minibuffer-entered minibuffer-setup-hook))
  (should (memq #'zettel-workspace-stall-culprit--minibuffer-exited minibuffer-exit-hook)))

(provide 'test-stall-culprit)

;;; test-stall-culprit.el ends here
