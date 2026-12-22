;;; test-interaction-record.el --- ERT tests for interaction-record.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the user-interaction recorder and its replayer.
;;
;; Run with:
;;   emacs -batch -Q -l ert -l test-interaction-record.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(defmacro zettel-workspace-test--with-interaction-recorder (&rest body)
  "Run BODY with recorder and replayer globals scratch-bound.
Every one of these is a process global that the recorder or replayer
mutates, so leaking any of them would let one test decide whether a
later test records, replays, or refuses."
  (declare (indent 0))
  `(let ((zettel-workspace--interaction-record-events nil)
         (zettel-workspace--interaction-record-count 0)
         (zettel-workspace--interaction-record-started-at nil)
         (zettel-workspace-interaction-record-capacity
          zettel-workspace-interaction-record-capacity)
         (zettel-workspace-interaction-record-mode nil)
         (zettel-workspace--interaction-replay-id nil)
         (zettel-workspace--interaction-replay-timers nil)
         (zettel-workspace--interaction-replay-failures 0)
         (zettel-workspace-interaction-recording nil))
     (unwind-protect
         (progn ,@body)
       (remove-hook 'pre-command-hook #'zettel-workspace--interaction-record-capture))))

(defun zettel-workspace-test--interaction-write-recording (events)
  "Write EVENTS as a saved recording file and return its path.
EVENTS is a list of recorder-shaped plists (`:time', `:keys',
`:command'), oldest first."
  (let ((path (make-temp-file "zettel-workspace-test-recording-" nil ".el")))
    (with-temp-file path
      (insert (zettel-workspace--interaction-record-serialize events)))
    path))

;;;; ---- Tests: recording ----

(ert-deftest zettel-workspace-test-interaction-record-captures-command ()
  "Capture records the command symbol of the command about to run."
  (zettel-workspace-test--with-interaction-recorder
    (let ((this-command 'zettel-workspace-test-fake-command))
      (zettel-workspace--interaction-record-capture)
      (should (equal (plist-get (car (zettel-workspace--interaction-record-events-in-order))
                                :command)
                     'zettel-workspace-test-fake-command)))))

(ert-deftest zettel-workspace-test-interaction-record-captures-keys ()
  "Capture records the key sequence, which is the replay currency."
  (zettel-workspace-test--with-interaction-recorder
    (cl-letf (((symbol-function 'this-command-keys-vector) (lambda () [3 97])))
      (zettel-workspace--interaction-record-capture)
      (should (equal (plist-get (car (zettel-workspace--interaction-record-events-in-order))
                                :keys)
                     [3 97])))))

(ert-deftest zettel-workspace-test-interaction-record-captures-time ()
  "Capture records a subsecond wall-clock time for the event."
  (zettel-workspace-test--with-interaction-recorder
    (cl-letf (((symbol-function 'float-time) (lambda (&optional _t) 1234.5)))
      (zettel-workspace--interaction-record-capture)
      (should (equal (plist-get (car (zettel-workspace--interaction-record-events-in-order))
                                :time)
                     1234.5)))))

(ert-deftest zettel-workspace-test-interaction-record-capture-error-is-contained ()
  "A capture failure never signals into the user's command loop."
  (zettel-workspace-test--with-interaction-recorder
    (cl-letf (((symbol-function 'this-command-keys-vector)
               (lambda () (error "recorder boom"))))
      (should-not (zettel-workspace--interaction-record-capture)))))

(ert-deftest zettel-workspace-test-interaction-record-capture-error-is-logged ()
  "A capture failure is logged loudly rather than swallowed."
  (zettel-workspace-test--with-interaction-recorder
    (let ((warnings nil))
      (cl-letf (((symbol-function 'this-command-keys-vector)
                 (lambda () (error "recorder boom")))
                ((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warnings)))
        (zettel-workspace--interaction-record-capture)
        (should (string-match-p "capture failed" (car warnings)))))))

(ert-deftest zettel-workspace-test-interaction-record-trim-drops-oldest ()
  "Exceeding capacity drops the OLDEST events and keeps the newest."
  (zettel-workspace-test--with-interaction-recorder
    (let ((zettel-workspace-interaction-record-capacity 10))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn) #'ignore))
        (dotimes (i 11)
          (let ((this-command (intern (format "cmd-%d" i))))
            (zettel-workspace--interaction-record-capture)))
        (should (equal (plist-get (car (zettel-workspace--interaction-record-events-in-order))
                                  :command)
                       'cmd-2))))))

(ert-deftest zettel-workspace-test-interaction-record-mode-installs-hook ()
  "Enabling the mode installs the capture function on `pre-command-hook'."
  (zettel-workspace-test--with-interaction-recorder
    (unwind-protect
        (progn
          (zettel-workspace-interaction-record-mode 1)
          (should (memq #'zettel-workspace--interaction-record-capture pre-command-hook)))
      (zettel-workspace-interaction-record-mode -1))))

(ert-deftest zettel-workspace-test-interaction-record-mode-off-keeps-events ()
  "Disabling the mode stops capture but retains what was recorded."
  (zettel-workspace-test--with-interaction-recorder
    (zettel-workspace-interaction-record-mode 1)
    (let ((this-command 'zettel-workspace-test-fake-command))
      (zettel-workspace--interaction-record-capture))
    (zettel-workspace-interaction-record-mode -1)
    (should (= (length (zettel-workspace--interaction-record-events-in-order)) 1))))

(ert-deftest zettel-workspace-test-interaction-record-env-enables ()
  "A non-empty env var enables recording at module load."
  (zettel-workspace-test--with-interaction-recorder
    (let ((prior (getenv zettel-workspace-interaction-record-env)))
      (unwind-protect
          (progn
            (setenv zettel-workspace-interaction-record-env "1")
            (should (zettel-workspace--interaction-record-enable-from-env)))
        (zettel-workspace-interaction-record-mode -1)
        (setenv zettel-workspace-interaction-record-env prior)))))

(ert-deftest zettel-workspace-test-interaction-record-env-unset-does-not-enable ()
  "An unset env var leaves recording off."
  (zettel-workspace-test--with-interaction-recorder
    (let ((prior (getenv zettel-workspace-interaction-record-env)))
      (unwind-protect
          (progn
            (setenv zettel-workspace-interaction-record-env nil)
            (should-not (zettel-workspace--interaction-record-enable-from-env)))
        (setenv zettel-workspace-interaction-record-env prior)))))

;;;; ---- Tests: saving ----

(ert-deftest zettel-workspace-test-interaction-record-save-returns-path ()
  "Save returns the absolute path of the file it wrote."
  (zettel-workspace-test--with-interaction-recorder
    (setq zettel-workspace--interaction-record-events
          (list (list :time 100.0 :keys [97] :command 'self-insert-command)))
    (let ((path (zettel-workspace-interaction-record-save
                 (make-temp-file "zettel-workspace-test-save-" nil ".el"))))
      (unwind-protect
          (should (file-readable-p path))
        (delete-file path)))))

(ert-deftest zettel-workspace-test-interaction-record-save-round-trips ()
  "A saved recording loads back with its commands in order."
  (zettel-workspace-test--with-interaction-recorder
    (let ((path (zettel-workspace-test--interaction-write-recording
                 (list (list :time 100.0 :keys [97] :command 'cmd-a)
                       (list :time 100.5 :keys [98] :command 'cmd-b)))))
      (unwind-protect
          (should (equal (mapcar (lambda (e) (plist-get e :command))
                                 (plist-get (zettel-workspace--interaction-replay-load path)
                                            :events))
                         '(cmd-a cmd-b)))
        (delete-file path)))))

(ert-deftest zettel-workspace-test-interaction-record-save-records-offsets ()
  "A saved event carries its offset from the first event."
  (zettel-workspace-test--with-interaction-recorder
    (let ((path (zettel-workspace-test--interaction-write-recording
                 (list (list :time 100.0 :keys [97] :command 'cmd-a)
                       (list :time 100.5 :keys [98] :command 'cmd-b)))))
      (unwind-protect
          (should (equal (mapcar (lambda (e) (plist-get e :offset))
                                 (plist-get (zettel-workspace--interaction-replay-load path)
                                            :events))
                         '(0.0 0.5)))
        (delete-file path)))))

(ert-deftest zettel-workspace-test-interaction-record-save-empty-errors ()
  "Saving an empty recording signals instead of writing a file."
  (zettel-workspace-test--with-interaction-recorder
    (should-error (zettel-workspace-interaction-record-save
                   (expand-file-name "never-written.el" temporary-file-directory)))))

;;;; ---- Tests: replay ----

(ert-deftest zettel-workspace-test-interaction-replay-schedules-recorded-spacing ()
  "Replay schedules each event at its recorded offset."
  (zettel-workspace-test--with-interaction-recorder
    (let ((path (zettel-workspace-test--interaction-write-recording
                 (list (list :time 100.0 :keys [97] :command 'cmd-a)
                       (list :time 100.25 :keys [98] :command 'cmd-b)
                       (list :time 100.75 :keys [99] :command 'cmd-c))))
          (delays nil))
      (unwind-protect
          (let ((zettel-workspace-interaction-replay-schedule-function
                 (lambda (delay _repeat _fn) (push delay delays) nil)))
            (zettel-workspace-interaction-replay path)
            ;; The trailing entry is the replay-end marker, scheduled at
            ;; the last event's offset.
            (should (equal (butlast (reverse delays)) '(0.0 0.25 0.75))))
        (delete-file path)))))

(ert-deftest zettel-workspace-test-interaction-replay-speed-scales-delays ()
  "SPEED divides the recorded delays rather than dropping them."
  (zettel-workspace-test--with-interaction-recorder
    (let ((path (zettel-workspace-test--interaction-write-recording
                 (list (list :time 100.0 :keys [97] :command 'cmd-a)
                       (list :time 100.5 :keys [98] :command 'cmd-b))))
          (delays nil))
      (unwind-protect
          (let ((zettel-workspace-interaction-replay-schedule-function
                 (lambda (delay _repeat _fn) (push delay delays) nil)))
            (zettel-workspace-interaction-replay path 2.0)
            (should (equal (butlast (reverse delays)) '(0.0 0.25))))
        (delete-file path)))))

(ert-deftest zettel-workspace-test-interaction-replay-executes-recorded-keys ()
  "A scheduled event feeds its recorded key vector to the executor."
  (zettel-workspace-test--with-interaction-recorder
    (let ((path (zettel-workspace-test--interaction-write-recording
                 (list (list :time 100.0 :keys [97] :command 'cmd-a))))
          (executed nil)
          (callbacks nil))
      (unwind-protect
          (let ((zettel-workspace-interaction-replay-schedule-function
                 (lambda (_delay _repeat fn) (push fn callbacks) nil))
                (zettel-workspace-interaction-replay-execute-function
                 (lambda (keys) (push keys executed))))
            (zettel-workspace-interaction-replay path)
            (funcall (car (last callbacks)))
            (should (equal executed '([97]))))
        (delete-file path)))))

(ert-deftest zettel-workspace-test-interaction-replay-event-failure-is-counted ()
  "A failing event is recorded as a failure rather than aborting replay."
  (zettel-workspace-test--with-interaction-recorder
    (let ((zettel-workspace-interaction-replay-execute-function
           (lambda (_keys) (error "replay boom"))))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn) #'ignore))
        (zettel-workspace--interaction-replay-run-event
         "replay-test" (list :index 0 :keys [97] :command 'cmd-a))
        (should (= zettel-workspace--interaction-replay-failures 1))))))

(ert-deftest zettel-workspace-test-interaction-replay-refuses-while-recording ()
  "Replay refuses to start while recording is active."
  (zettel-workspace-test--with-interaction-recorder
    (let ((path (zettel-workspace-test--interaction-write-recording
                 (list (list :time 100.0 :keys [97] :command 'cmd-a)))))
      (unwind-protect
          (let ((zettel-workspace-interaction-record-mode t))
            (should-error (zettel-workspace-interaction-replay path)))
        (delete-file path)))))

(ert-deftest zettel-workspace-test-interaction-replay-refuses-concurrent-replay ()
  "Replay refuses while another replay is already in flight."
  (zettel-workspace-test--with-interaction-recorder
    (let ((path (zettel-workspace-test--interaction-write-recording
                 (list (list :time 100.0 :keys [97] :command 'cmd-a)))))
      (unwind-protect
          (let ((zettel-workspace--interaction-replay-id "replay-in-flight"))
            (should-error (zettel-workspace-interaction-replay path)))
        (delete-file path)))))

(ert-deftest zettel-workspace-test-interaction-replay-rejects-nonpositive-speed ()
  "A zero or negative SPEED is rejected rather than dividing by zero."
  (zettel-workspace-test--with-interaction-recorder
    (let ((path (zettel-workspace-test--interaction-write-recording
                 (list (list :time 100.0 :keys [97] :command 'cmd-a)))))
      (unwind-protect
          (should-error (zettel-workspace-interaction-replay path 0))
        (delete-file path)))))

(ert-deftest zettel-workspace-test-interaction-replay-rejects-unknown-version ()
  "A recording carrying an unknown schema version is refused."
  (zettel-workspace-test--with-interaction-recorder
    (let ((path (make-temp-file "zettel-workspace-test-recording-" nil ".el")))
      (unwind-protect
          (progn
            (with-temp-file path
              (insert "(setq zettel-workspace-interaction-recording '(:version 999 :events nil))"))
            (should-error (zettel-workspace--interaction-replay-load path)))
        (delete-file path)))))

(ert-deftest zettel-workspace-test-interaction-replay-abort-cancels-timers ()
  "Aborting cancels every timer the in-flight replay scheduled."
  (zettel-workspace-test--with-interaction-recorder
    (let* ((cancelled 0)
           (zettel-workspace--interaction-replay-id "replay-test")
           (zettel-workspace--interaction-replay-timers (list 'timer-a 'timer-b)))
      (cl-letf (((symbol-function 'timerp) (lambda (_t) t))
                ((symbol-function 'cancel-timer) (lambda (_t) (cl-incf cancelled))))
        (zettel-workspace-interaction-replay-abort)
        (should (= cancelled 2))))))

;;;; ---- Test: end-to-end timing fidelity ----

;; This test drives the PRODUCTION recorder through the real command
;; loop: `execute-kbd-macro' runs `pre-command-hook' in batch exactly as
;; an interactive session does, so the events below come from
;; `zettel-workspace--interaction-record-capture' reading the genuine
;; `this-command' and `this-command-keys-vector', not from a simulation.
;;
;; THE CLOCK IS THE TEST'S. The recorder stamps each command with
;; `float-time' as `pre-command-hook' runs, and an offset is the difference
;; between two stamps, so the fidelity under test is that the recorded
;; intervals ARE the clock's intervals between the commands.  The test
;; advances a stubbed clock by binary-exact gaps between the driven
;; commands and asserts the offsets equal them exactly, which is stricter
;; than the user's 5% fidelity bar it replaces.  It used to sleep for real
;; and allow max(5%, 30ms): that measured the host's scheduler, and a
;; loaded full run overshot a 300ms sleep by 40ms (2026-10-15).

(defvar zettel-workspace-test--interaction-e2e-log nil
  "Commands executed by the end-to-end timing test, for identity assertions.")

(defun zettel-workspace-test--interaction-e2e-alpha ()
  "Test command A driven by the end-to-end timing test."
  (interactive)
  (push 'alpha zettel-workspace-test--interaction-e2e-log))

(defun zettel-workspace-test--interaction-e2e-beta ()
  "Test command B driven by the end-to-end timing test."
  (interactive)
  (push 'beta zettel-workspace-test--interaction-e2e-log))

(defun zettel-workspace-test--interaction-e2e-gamma ()
  "Test command C driven by the end-to-end timing test."
  (interactive)
  (push 'gamma zettel-workspace-test--interaction-e2e-log))

(ert-deftest zettel-workspace-test-interaction-record-e2e-timing-fidelity ()
  "Recorded intervals are the clock's intervals between commands, exactly.
The commands run through the real command loop, recording and the saved
file; only the clock is the test's.  It advances by binary-exact gaps
between the commands, so the offsets read back equal them exactly: real
sleeps measured the host's scheduler under load (a 40ms overshoot of a
30ms tolerance in a loaded full run), not the recorder."
  (zettel-workspace-test--with-interaction-recorder
    (let ((map (make-sparse-keymap))
          (zettel-workspace-test--interaction-e2e-log nil)
          (now 1000.0)
          (gap-a-b 0.25)
          (gap-b-c 0.5)
          (path nil))
      (define-key map (kbd "C-c C-v a") #'zettel-workspace-test--interaction-e2e-alpha)
      (define-key map (kbd "C-c C-v b") #'zettel-workspace-test--interaction-e2e-beta)
      (define-key map (kbd "C-c C-v g") #'zettel-workspace-test--interaction-e2e-gamma)
      (unwind-protect
          (cl-letf (((symbol-function 'float-time) (lambda (&optional _time) now)))
            (let ((overriding-terminal-local-map map))
              ;; Arrange: real recording, driven through the real command loop.
              (zettel-workspace-interaction-record-mode 1)
              ;; Act.
              (execute-kbd-macro (kbd "C-c C-v a"))
              (setq now (+ now gap-a-b))
              (execute-kbd-macro (kbd "C-c C-v b"))
              (setq now (+ now gap-b-c))
              (execute-kbd-macro (kbd "C-c C-v g"))
              (zettel-workspace-interaction-record-mode -1)
              (setq path (zettel-workspace-interaction-record-save
                          (make-temp-file "zettel-workspace-test-e2e-" nil ".el")))
              ;; Assert: identities and order first, then the intervals.
              (let* ((events (plist-get (zettel-workspace--interaction-replay-load path) :events))
                     (commands (mapcar (lambda (e) (plist-get e :command)) events))
                     (offsets (mapcar (lambda (e) (plist-get e :offset)) events)))
                (should (equal commands
                               '(zettel-workspace-test--interaction-e2e-alpha
                                 zettel-workspace-test--interaction-e2e-beta
                                 zettel-workspace-test--interaction-e2e-gamma)))
                (should (equal (reverse zettel-workspace-test--interaction-e2e-log)
                               '(alpha beta gamma)))
                (should (= (nth 1 offsets) gap-a-b))
                (should (= (- (nth 2 offsets) (nth 1 offsets)) gap-b-c)))))
        (zettel-workspace-interaction-record-mode -1)
        (when (and path (file-exists-p path)) (delete-file path))))))

(provide 'test-interaction-record)

;;; test-interaction-record.el ends here
