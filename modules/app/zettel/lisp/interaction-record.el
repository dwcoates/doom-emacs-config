;;; interaction-record.el --- Record and replay user interaction sequences -*- lexical-binding: t; -*-

;;; Commentary:

;; A reproduction currency for Zettel debugging: capture exactly what
;; the user did, then replay it hands-free into a freshly bounced stack
;; until the sequence runs clean.
;;
;; The problem this solves is that the expensive part of a Zettel
;; investigation is not the fix, it is the REPRODUCTION.  A user hits a
;; stall or a wrong color after some particular sequence of commands, and
;; every fix-verify iteration then needs a human to perform that sequence
;; again by hand.  Recording the sequence once turns the loop autonomous:
;; the agent bounces the stack, replays the file, mines the logs, fixes,
;; and repeats without the user in the seat.
;;
;; Three parts:
;;
;;   1. RECORDING.  `zettel-workspace-interaction-record-mode' is a global minor
;;      mode that appends one event per command from `pre-command-hook'.
;;      Each event carries the wall-clock time (subsecond), the key
;;      sequence (`this-command-keys-vector'), and `this-command'.
;;
;;      The KEY SEQUENCE is the replay currency, not the command symbol.
;;      A command read through `interactive' — a file name, a completion
;;      pick, a `y-or-n-p' — cannot be re-run by `funcall'ing its symbol,
;;      because the arguments live in the keys the user went on to type.
;;      Feeding the recorded keys back through `execute-kbd-macro'
;;      reproduces the whole exchange.  The command symbol is recorded
;;      alongside so the saved file reads as a human-legible transcript,
;;      and so a replay failure can name the command that failed.
;;
;;      Recording must never cost the user anything, so the hook does no
;;      I/O — it pushes onto an in-memory list bounded by
;;      `zettel-workspace-interaction-record-capacity' — and it must never break
;;      a command, so the whole body is `condition-case'd.  That is error
;;      SURFACING, not swallowing: a capture failure is logged loudly
;;      through the canonical ladder, it just is not signalled into the
;;      user's command loop, where it would abort the very command the
;;      user was trying to reproduce a bug with.
;;
;;   2. SAVING.  `zettel-workspace-interaction-record-save' writes the sequence
;;      under `<state directory>/interaction-recordings/<timestamp>.el' and
;;      RETURNS the absolute path, so an agent can read the path straight
;;      off an `emacsclient -e' invocation.  The file is DATA, not code: a
;;      single `setq' of `zettel-workspace-interaction-recording' holding a
;;      plist the replayer reads.  Saving an empty recording is an error
;;      rather than an empty file, because an empty file replays clean and
;;      would report a false all-clear.
;;
;;   3. REPLAY.  `zettel-workspace-interaction-replay' loads a saved file and
;;      schedules each event at its recorded offset from the first event,
;;      divided by SPEED.  The recorded gaps are kept because they carry
;;      the timing the bug may depend on; SPEED exists to compress user
;;      think-time when the timing does not matter.
;;
;;      Replay refuses to start while recording is active.  A replay that
;;      recorded itself would append its own synthetic events to the live
;;      recording and, on the next save, produce a file that replays the
;;      replay — a loop with no fixed point.
;;
;; Replay start, end, and per-event failures are logged through the
;; canonical ladder with a REPLAY ID, so the structured-logs runbook can
;; bound the replay window in the log and attribute errors and slowdowns
;; to it.  Grep for `interaction-replay: begin' and `interaction-replay:
;; end' carrying the same `replay_id='.
;;
;; What is NOT captured, and must be stated in any report built on this:
;; interactions INSIDE the webview (the GUI runs in a webkit widget and
;; its clicks never reach `pre-command-hook'), events originating outside
;; Emacs entirely (daemon activity, launchd, the vendor), and any
;; dependence on starting workspace state.  A recording is faithful only
;; against a stack whose starting state resembles the one it was taken
;; against.
;;
;; Run the tests with:
;;   emacs -batch -Q -l ert -l test-interaction-record.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

;; Cross-file forward declarations.  These sources load in the dependency
;; order config.el establishes and resolve each other's calls at call time,
;; so the declarations below exist for the byte-compiler alone.
(declare-function zettel-workspace--global-state-file "core")
(declare-function zettel-workspace--log-rfc3339-timestamp "core")

(require 'cl-lib)
(require 'subr-x)

;;;; ---- Recording ----

(defconst zettel-workspace-interaction-record-env "ZETTEL_RECORD_INTERACTIONS"
  "Environment variable that enables interaction recording at module load.
Set to any non-empty value to start Emacs with recording already live,
which is how an agent hands a recording session to the user without
asking them to run a command first.")

(defconst zettel-workspace-interaction-record-format-version 1
  "Schema version stamped into every saved recording file.
The replayer refuses a file whose version it does not know rather than
guessing at an unfamiliar event shape.")

(defcustom zettel-workspace-interaction-record-capacity 20000
  "Maximum number of events retained by the in-memory recorder.
When the recording exceeds this, the OLDEST events are dropped in one
chunk (see `zettel-workspace--interaction-record-trim-fraction') so the trim
cost is amortized rather than paid on every command at the cap.  A drop
is logged as a warning, because a truncated recording no longer replays
the beginning of what the user did."
  :type 'integer
  :group 'zettel-workspace)

(defconst zettel-workspace--interaction-record-trim-fraction 0.1
  "Fraction of `zettel-workspace-interaction-record-capacity' dropped per trim.
Trimming in chunks keeps the amortized per-command cost constant; a
trim-to-exactly-capacity policy would walk the whole list on every
command once the cap is reached.")

(defcustom zettel-workspace-interaction-recordings-dir-name "interaction-recordings"
  "Directory under the Zettel state dir holding saved recordings."
  :type 'string
  :group 'zettel-workspace)

(defvar zettel-workspace--interaction-record-events nil
  "Reversed list of recorded events; newest first.
Each event is a plist with `:time' (float seconds), `:keys' (the key
vector), and `:command' (the command symbol).  Reversed because the hot
path pushes; `zettel-workspace--interaction-record-events-in-order' is the
chronological view.")

(defvar zettel-workspace--interaction-record-count 0
  "Number of events currently held in
`zettel-workspace--interaction-record-events'.
Tracked separately so the hot path never calls `length'.")

(defvar zettel-workspace--interaction-record-started-at nil
  "Float time at which the current recording session was enabled, or nil.")

(defun zettel-workspace--interaction-record-events-in-order ()
  "Return the recorded events oldest-first, as a fresh list."
  (reverse zettel-workspace--interaction-record-events))

(defun zettel-workspace--interaction-record-reset ()
  "Discard every recorded event and reset the recording counters."
  (let ((dropped zettel-workspace--interaction-record-count))
    (setq zettel-workspace--interaction-record-events nil
          zettel-workspace--interaction-record-count 0
          zettel-workspace--interaction-record-started-at nil)
    (zettel-workspace--log '(:zettel-workspace-central "interaction capture and replay span workspaces") "interaction-record: reset dropped={dropped}" :dropped dropped)
    dropped))

(defun zettel-workspace--interaction-record-trim ()
  "Drop the oldest events when the recording exceeds its capacity.
Returns the number of events dropped (0 when under capacity)."
  (if (<= zettel-workspace--interaction-record-count
          zettel-workspace-interaction-record-capacity)
      0
    (let* ((chunk (max 1 (truncate (* zettel-workspace-interaction-record-capacity
                                      zettel-workspace--interaction-record-trim-fraction))))
           (target (max 1 (- zettel-workspace-interaction-record-capacity chunk)))
           (drop (- zettel-workspace--interaction-record-count target)))
      (setq zettel-workspace--interaction-record-events
            (nbutlast zettel-workspace--interaction-record-events drop))
      (setq zettel-workspace--interaction-record-count target)
      (zettel-workspace--warn '(:zettel-workspace-central "interaction capture and replay span workspaces")
                        "interaction-record: dropped oldest events dropped={dropped} retained={retained} capacity={capacity}"
                        :dropped drop :retained target :capacity zettel-workspace-interaction-record-capacity)
      drop)))

(defun zettel-workspace--interaction-record-capture ()
  "Append the command about to run to the in-memory recording.
Installed on `pre-command-hook' by
`zettel-workspace-interaction-record-mode'.

Never signals.  A capture failure is logged loudly and the user's
command proceeds: aborting the command loop to report a recorder bug
would destroy the very interaction the recording exists to preserve."
  (condition-case err
      (progn
        (push (list :time (float-time)
                    :keys (this-command-keys-vector)
                    :command this-command)
              zettel-workspace--interaction-record-events)
        (setq zettel-workspace--interaction-record-count
              (1+ zettel-workspace--interaction-record-count))
        (zettel-workspace--interaction-record-trim))
    (error
     (zettel-workspace--warn '(:zettel-workspace-central "interaction capture and replay span workspaces")
                       "interaction-record: capture failed command={command} err={err}"
                       :command (prin1-to-string this-command) :err (prin1-to-string err))
     nil)))

;;;###autoload
(define-minor-mode zettel-workspace-interaction-record-mode
  "Record every command the user runs, for later replay.
Enabling starts a FRESH recording; the previously recorded events are
discarded, because a recording concatenated across two disjoint sessions
replays as a sequence the user never performed.  Disabling stops
capture but KEEPS the events, so
`zettel-workspace-interaction-record-save' still has something to write."
  :global t
  :group 'zettel-workspace
  :lighter " AR-Rec"
  (if zettel-workspace-interaction-record-mode
      (progn
        (zettel-workspace--interaction-record-reset)
        (setq zettel-workspace--interaction-record-started-at (float-time))
        (add-hook 'pre-command-hook #'zettel-workspace--interaction-record-capture)
        (zettel-workspace--info '(:zettel-workspace-central "interaction capture and replay span workspaces")
                          "interaction-record: recording ENABLED started-at={started_at} capacity={capacity}"
                          :started_at (zettel-workspace--log-rfc3339-timestamp)
                          :capacity zettel-workspace-interaction-record-capacity))
    (remove-hook 'pre-command-hook #'zettel-workspace--interaction-record-capture)
    (zettel-workspace--info '(:zettel-workspace-central "interaction capture and replay span workspaces") "interaction-record: recording DISABLED events={events}"
                      :events zettel-workspace--interaction-record-count)))

(defun zettel-workspace--interaction-record-enable-from-env ()
  "Enable recording when `zettel-workspace-interaction-record-env' is set
non-empty.
Returns non-nil when recording was enabled.  This is the startup path an
agent uses to hand a live recording session to the user:

  ZETTEL_RECORD_INTERACTIONS=1 emacs"
  (let ((value (getenv zettel-workspace-interaction-record-env)))
    (if (and value (not (string-empty-p value)))
        (progn
          (zettel-workspace--info '(:zettel-workspace-central "interaction capture and replay span workspaces") "interaction-record: enabling from env {interaction_record_env}={value}"
                            :interaction_record_env zettel-workspace-interaction-record-env :value (prin1-to-string value))
          (zettel-workspace-interaction-record-mode 1)
          t)
      (zettel-workspace--log '(:zettel-workspace-central "interaction capture and replay span workspaces") "interaction-record: env {interaction_record_env} unset or empty value={value}"
                       :interaction_record_env zettel-workspace-interaction-record-env :value (prin1-to-string value))
      nil)))

;;;; ---- Saving ----

(defun zettel-workspace--interaction-recordings-dir ()
  "Return the directory holding saved recordings, with a trailing slash.
Creates nothing."
  (file-name-as-directory
   (zettel-workspace--global-state-file zettel-workspace-interaction-recordings-dir-name)))

(defun zettel-workspace--interaction-record-default-file ()
  "Return a fresh timestamped absolute path for a recording file."
  (expand-file-name (format-time-string "%Y%m%dT%H%M%S.el")
                    (zettel-workspace--interaction-recordings-dir)))

(defun zettel-workspace--interaction-record-serialize (events)
  "Return the loadable elisp text for EVENTS, oldest-first.
The result is DATA: one `setq' of `zettel-workspace-interaction-recording'
holding a plist.  Each event gains an `:offset' (seconds since the first
event) so the replayer never has to re-derive the schedule, and a
`:key-description' so the file reads as a transcript."
  (let* ((base (plist-get (car events) :time))
         (index -1)
         (records
          (mapcar
           (lambda (event)
             (setq index (1+ index))
             (list :index index
                   :offset (- (plist-get event :time) base)
                   :time (plist-get event :time)
                   :keys (plist-get event :keys)
                   :key-description (key-description (plist-get event :keys))
                   :command (plist-get event :command)))
           events))
         (print-level nil)
         (print-length nil)
         (print-quoted t))
    (concat
     ";;; Zettel interaction recording -*- lexical-binding: t; -*-\n"
     ";;\n"
     ";; DATA, not code.  Replay with:\n"
     ";;   (zettel-workspace-interaction-replay \"<this-file>\")\n"
     ";;\n"
     ";; :keys is the replay currency; :command and :key-description are\n"
     ";; for humans reading this file.\n\n"
     (format "(setq zettel-workspace-interaction-recording\n      '%s)\n"
             (prin1-to-string
              (list :version zettel-workspace-interaction-record-format-version
                    :recorded-at (zettel-workspace--log-rfc3339-timestamp)
                    :emacs-version emacs-version
                    :event-count (length records)
                    :events records))))))

;;;###autoload
(defun zettel-workspace-interaction-record-save (&optional file)
  "Write the current recording to FILE and return its absolute path.
FILE defaults to a fresh timestamped path under
`zettel-workspace--interaction-recordings-dir'.  Returns the absolute path so
the agent-facing invocation prints it:

  emacsclient -e \\='(zettel-workspace-interaction-record-save)\\='

Signals when the recording is empty.  An empty file would load and
replay without error, which reads as a clean run of a sequence that was
never performed."
  (interactive)
  (let ((events (zettel-workspace--interaction-record-events-in-order)))
    (unless events
      (zettel-workspace--fatal
       '(:zettel-workspace-central "interaction capture and replay span workspaces")
       "interaction-record: refusing to save an EMPTY recording (mode={mode}) — enable `zettel-workspace-interaction-record-mode' and perform the interaction first"
       :mode (if zettel-workspace-interaction-record-mode "on" "off")))
    (let* ((path (expand-file-name
                  (or file (zettel-workspace--interaction-record-default-file))))
           (text (zettel-workspace--interaction-record-serialize events)))
      (make-directory (file-name-directory path) t)
      (with-temp-file path
        (insert text))
      (zettel-workspace--info '(:zettel-workspace-central "interaction capture and replay span workspaces")
                        "interaction-record: saved file={file} events={events} span={span}s"
                        :file (prin1-to-string path) :events (length events)
                        :span (format "%.3f" (- (plist-get (car (last events)) :time)
                           (plist-get (car events) :time))))
      path)))

;;;; ---- Replay ----

(defvar zettel-workspace-interaction-recording nil
  "Recording plist most recently loaded from a saved recording file.
Saved files `setq' this variable; the replayer reads it back.")

(defvar zettel-workspace--interaction-replay-id nil
  "Replay id of the replay currently in flight, or nil when idle.")

(defvar zettel-workspace--interaction-replay-timers nil
  "Timers scheduled by the replay in flight.
NOT registered through `zettel-workspace--register-timer': that registry keys
LONG-LIVED singleton jobs so re-loading an owner file is idempotent.
Replay timers are transient and there are one per recorded event, so
they are tracked here and cancelled together by
`zettel-workspace-interaction-replay-abort'.")

(defvar zettel-workspace--interaction-replay-failures 0
  "Number of events that failed during the replay in flight.")

(defvar zettel-workspace-interaction-replay-schedule-function #'run-at-time
  "Function used to schedule one replay event.
Called as (FN DELAY nil CALLBACK).  Injectable so tests can assert the
schedule the replayer builds without waiting on real time.")

(defvar zettel-workspace-interaction-replay-execute-function #'execute-kbd-macro
  "Function used to feed one recorded key vector back into Emacs.
Called as (FN KEYS).  Injectable so tests can drive replay without
executing real commands.")

(defun zettel-workspace--interaction-replay-load (file)
  "Load recording FILE and return its plist.
Signals when FILE is missing, holds no recording, or carries an
unknown schema version."
  (let ((path (expand-file-name file)))
    (unless (file-readable-p path)
      (zettel-workspace--fatal '(:zettel-workspace-central "interaction capture and replay span workspaces") "interaction-replay: unreadable recording file={file}" :file (prin1-to-string path)))
    (let ((zettel-workspace-interaction-recording nil))
      (load path nil t t)
      (let ((recording zettel-workspace-interaction-recording))
        (unless (plist-member recording :events)
          (zettel-workspace--fatal
           '(:zettel-workspace-central "interaction capture and replay span workspaces")
           "interaction-replay: file carries no recording file={file}" :file (prin1-to-string path)))
        (let ((version (plist-get recording :version)))
          (unless (equal version zettel-workspace-interaction-record-format-version)
            (zettel-workspace--fatal
             '(:zettel-workspace-central "interaction capture and replay span workspaces")
             "interaction-replay: unsupported recording version={version} supported={supported} file={file}"
             :version (prin1-to-string version) :supported (prin1-to-string zettel-workspace-interaction-record-format-version) :file (prin1-to-string path))))
        recording))))

(defun zettel-workspace--interaction-replay-new-id ()
  "Return a fresh replay id, unique enough to bound a log window."
  (format "replay-%s-%04x" (format-time-string "%Y%m%dT%H%M%S") (random 65536)))

(defun zettel-workspace--interaction-replay-run-event (replay-id event)
  "Execute one recorded EVENT for REPLAY-ID.
A failing event is logged and the replay CONTINUES: the later events are
often what the investigation is after, and stopping at the first failure
would hide every subsequent one."
  (condition-case err
      (progn
        (zettel-workspace--log '(:zettel-workspace-central "interaction capture and replay span workspaces")
                         "interaction-replay: event replay_id={replay_id} index={index} keys={keys} command={command}"
                         :replay_id replay-id :index (plist-get event :index)
                         :keys (prin1-to-string (plist-get event :key-description))
                         :command (prin1-to-string (plist-get event :command)))
        (funcall zettel-workspace-interaction-replay-execute-function
                 (plist-get event :keys)))
    (error
     (setq zettel-workspace--interaction-replay-failures
           (1+ zettel-workspace--interaction-replay-failures))
     (zettel-workspace--warn '(:zettel-workspace-central "interaction capture and replay span workspaces")
                       "interaction-replay: event FAILED replay_id={replay_id} index={index} command={command} keys={keys} err={err}"
                       :replay_id replay-id :index (plist-get event :index)
                       :command (prin1-to-string (plist-get event :command))
                       :keys (prin1-to-string (plist-get event :key-description)) :err (prin1-to-string err)))))

(defun zettel-workspace--interaction-replay-finish (replay-id event-count)
  "Close out REPLAY-ID after EVENT-COUNT events and log the window's end."
  (let ((failures zettel-workspace--interaction-replay-failures))
    (setq zettel-workspace--interaction-replay-id nil
          zettel-workspace--interaction-replay-timers nil)
    (zettel-workspace--info '(:zettel-workspace-central "interaction capture and replay span workspaces")
                      "interaction-replay: end replay_id={replay_id} events={events} failures={failures}"
                      :replay_id replay-id :events event-count :failures failures)
    failures))

;;;###autoload
(defun zettel-workspace-interaction-replay (file &optional speed)
  "Replay the recording in FILE into this Emacs and return its replay id.
SPEED scales the recorded inter-command delays (default 1.0, meaning the
recorded pacing is reproduced exactly); 2.0 replays twice as fast.  The
recorded gaps are honored rather than collapsed because a bug that
depends on timing is invisible in a sequence fired back to back.

Agent-facing invocation:

  emacsclient -e \\='(zettel-workspace-interaction-replay \"/path/to/rec.el\")\\='

Refuses while `zettel-workspace-interaction-record-mode' is on — a replay that
records itself has no fixed point — and while another replay is in
flight.  Logs `interaction-replay: begin' and `interaction-replay: end'
lines carrying the returned replay id, which is how a log-mining runbook
bounds the replay window."
  (interactive "fRecording file: ")
  (when zettel-workspace-interaction-record-mode
    (zettel-workspace--fatal
     '(:zettel-workspace-central "interaction capture and replay span workspaces")
     "interaction-replay: refusing to replay while recording is ACTIVE — disable `zettel-workspace-interaction-record-mode' first"))
  (when zettel-workspace--interaction-replay-id
    (zettel-workspace--fatal
     '(:zettel-workspace-central "interaction capture and replay span workspaces")
     "interaction-replay: refusing, replay already in flight replay_id={replay_id}"
     :replay_id zettel-workspace--interaction-replay-id))
  (let* ((scale (or speed 1.0)))
    (unless (and (numberp scale) (> scale 0))
      (zettel-workspace--fatal '(:zettel-workspace-central "interaction capture and replay span workspaces") "interaction-replay: SPEED must be a positive number, got {speed}"
                         :speed (prin1-to-string speed)))
    (let* ((recording (zettel-workspace--interaction-replay-load file))
           (events (plist-get recording :events))
           (count (length events))
           (replay-id (zettel-workspace--interaction-replay-new-id))
           (last-delay 0.0))
      (unless events
        (zettel-workspace--fatal '(:zettel-workspace-central "interaction capture and replay span workspaces") "interaction-replay: recording has no events file={file}" :file (prin1-to-string file)))
      (setq zettel-workspace--interaction-replay-id replay-id
            zettel-workspace--interaction-replay-timers nil
            zettel-workspace--interaction-replay-failures 0)
      (zettel-workspace--info
       '(:zettel-workspace-central "interaction capture and replay span workspaces")
       "interaction-replay: begin replay_id={replay_id} file={file} events={events} speed={speed} recorded-at={recorded_at}"
       :replay_id replay-id :file (prin1-to-string (expand-file-name file)) :events count :speed scale
       :recorded_at (prin1-to-string (plist-get recording :recorded-at)))
      (dolist (event events)
        (let ((delay (/ (or (plist-get event :offset) 0.0) scale)))
          (setq last-delay (max last-delay delay))
          (push (funcall zettel-workspace-interaction-replay-schedule-function
                         delay nil
                         (lambda ()
                           (zettel-workspace--interaction-replay-run-event replay-id event)))
                zettel-workspace--interaction-replay-timers)))
      (push (funcall zettel-workspace-interaction-replay-schedule-function
                     last-delay nil
                     (lambda ()
                       (zettel-workspace--interaction-replay-finish replay-id count)))
            zettel-workspace--interaction-replay-timers)
      replay-id)))

;;;###autoload
(defun zettel-workspace-interaction-replay-abort ()
  "Cancel every timer of the replay in flight and return its replay id.
Returns nil when no replay is in flight."
  (interactive)
  (let ((replay-id zettel-workspace--interaction-replay-id)
        (pending (length zettel-workspace--interaction-replay-timers)))
    (dolist (timer zettel-workspace--interaction-replay-timers)
      (when (timerp timer)
        (cancel-timer timer)))
    (setq zettel-workspace--interaction-replay-timers nil
          zettel-workspace--interaction-replay-id nil)
    (zettel-workspace--info '(:zettel-workspace-central "interaction capture and replay span workspaces") "interaction-replay: aborted replay_id={replay_id} cancelled={cancelled}"
                      :replay_id (prin1-to-string replay-id) :cancelled pending)
    replay-id))

;; Startup enablement.  Gated on interactive use: the batch ERT suite
;; loads config.el, and a stray env var must not install a
;; `pre-command-hook' under the test harness.  Tests call
;; `zettel-workspace--interaction-record-enable-from-env' directly instead.
(unless noninteractive
  (zettel-workspace--interaction-record-enable-from-env))

(provide 'interaction-record)

;;; interaction-record.el ends here
