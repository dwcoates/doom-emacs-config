;;; startup.el --- the editor's startup: its milestones, and Doom's one-time setup -*- lexical-binding: t; -*-

;;; Commentary:

;; The editor's startup, timed and reported: each milestone from the Emacs
;; process's start to every tab open is recorded once per process and
;; reported to the daemon's metrics (`ReportLatencies', the `editor_start'
;; restart).
;;
;; The editor's first open (open-tabs.el) ends by arming Doom's one-time
;; first-file and first-buffer setup for the next idle stretch, so no tab
;; switch pays for it.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)

(declare-function doom-run-hooks "doom-lib" (&rest hooks))
(declare-function zettel-workspace-daemon--spawned-here-p "daemon" ())
(declare-function zettel-workspace-latency-report-startup "latency-report" (milestones))
(declare-function zettel-workspace-verbs-fold-backlog "verbs" (conn))

(defconst zettel-workspace-startup--central
  '(:zettel-workspace-central "the editor's startup spans every workspace")
  "The log scope of Doom's one-time setup records.")

;;;; ---- The editor's startup milestones -----------------------------------

;; EACH MILESTONE IS REACHED ONCE PER EMACS PROCESS and timed from the
;; process's start (`before-init-time'), so it is the time since launch the
;; user waited, not the length of a step:
;;
;;   :init           Emacs's init files loaded (`after-init-time')
;;   :daemon-linked  the first WatchDaemon stream accepted
;;   :first-tab      the startup's first workspace tab opened
;;   :all-tabs       the startup's open finished: the editor is ready
;;
;; THE REPORT WAITS FOR THE STARTUP TO END, because every milestone carries
;; how this Emacs came to a daemon (spawned it, or found it running), and
;; the startup's milestones are one batch.  At the end they are handed to
;; latency-report.el, which keeps each until a report of it is acknowledged,
;; so a daemon handover during the startup loses nothing.  A milestone
;; reached after the end is handed over at once.  A hot reload of this file
;; keeps all of it: the variables are `defvar's, and a reload is no new
;; startup.

(defvar zettel-workspace-startup--milestones nil
  "The startup milestones this process reached, oldest first.
Each is (KEYWORD . SECONDS-SINCE-PROCESS-START).")

(defvar zettel-workspace-startup--daemon nil
  "How this Emacs came to a daemon: `:spawned' or `:running', or nil before.
Decided at the first link-up.")

(defvar zettel-workspace-startup--ended nil
  "Non-nil once the startup's open finished; the milestones are reported from then.")

(defun zettel-workspace-startup--since-process-start (&optional at)
  "Seconds from this Emacs process's start to AT, or to now when AT is nil."
  (float-time (time-subtract (or at (current-time)) before-init-time)))

(defun zettel-workspace-startup--record (milestone seconds)
  "Record MILESTONE as reached SECONDS after the process start.
After the startup's end it is handed to the report at once."
  (let ((cell (cons milestone seconds)))
    (setq zettel-workspace-startup--milestones (append zettel-workspace-startup--milestones (list cell)))
    (zettel-workspace--info zettel-workspace-startup--central
                      "elisp.startup.milestone milestone={milestone} seconds={seconds}" :milestone milestone :seconds (format "%.3f" seconds))
    (when zettel-workspace-startup--ended
      (zettel-workspace-startup--report (list cell)))))

(defun zettel-workspace-startup-reach (milestone)
  "Record that the editor's startup reached MILESTONE now, once per process.
The `:init' milestone is read off `after-init-time' the first time any
other is reached, so it is recorded at its own instant and in its order."
  (when (and after-init-time (not (assq :init zettel-workspace-startup--milestones)))
    (zettel-workspace-startup--record :init (zettel-workspace-startup--since-process-start after-init-time)))
  (unless (assq milestone zettel-workspace-startup--milestones)
    (zettel-workspace-startup--record milestone (zettel-workspace-startup--since-process-start))))

(defun zettel-workspace-startup-on-link-up (conn &rest _)
  "Reach `:daemon-linked' at the first link-up, on CONN.
The first link-up also decides how this Emacs came to a daemon: a daemon
this process spawned and still runs is `:spawned', any other `:running'.
It also folds the sidebar's backlog, which every startup opens
folded (owner request, 2026-10-27): once per process, so a later link-up
\(a daemon handover) leaves the fold as the user left it."
  (unless zettel-workspace-startup--daemon
    (setq zettel-workspace-startup--daemon
          (if (zettel-workspace-daemon--spawned-here-p) :spawned :running))
    (zettel-workspace-startup-reach :daemon-linked)
    (zettel-workspace-verbs-fold-backlog conn)))

(defun zettel-workspace-startup-ended ()
  "The startup's open finished: reach `:all-tabs' and report the startup."
  (zettel-workspace-startup-reach :all-tabs)
  (setq zettel-workspace-startup--ended t)
  (zettel-workspace-startup--report zettel-workspace-startup--milestones))

(defun zettel-workspace-startup--report (milestones)
  "Hand MILESTONES, a list of (KEYWORD . SECONDS), to the report.
Each carries how this Emacs came to a daemon.  A startup that ended
before any link-up named no daemon, which the open's order makes
impossible: it is an invariant violation."
  (unless zettel-workspace-startup--daemon
    (zettel-workspace--fatal zettel-workspace-startup--central
                       "elisp.startup.report no-daemon milestones={milestones}" :milestones (prin1-to-string milestones)))
  (zettel-workspace--info zettel-workspace-startup--central
                    "elisp.startup.report queued milestones={milestones} daemon={daemon}"
                    :milestones (length milestones) :daemon zettel-workspace-startup--daemon)
  (zettel-workspace-latency-report-startup
   (mapcar (lambda (cell)
             (list :milestone (car cell) :daemon zettel-workspace-startup--daemon :seconds (cdr cell)))
           milestones)))

(add-hook 'zettel-workspace-link-up-functions #'zettel-workspace-startup-on-link-up)

;;;; ---- Doom's one-time first-file and first-buffer setup ------------------

;; DOOM'S ONE-TIME SETUP RUNS WHILE EMACS SITS IDLE AFTER THE STARTUP, so no
;; tab switch pays for it (owner ruling 2026-10-06).  Doom chains
;; `doom-first-buffer-hook' to the first buffer switch it counts and
;; `doom-first-file-hook' to the first file visit, runs each once and sets it
;; to nil (doom.el `doom-run-hook-on').  The editor's first open (open-tabs.el) never makes a
;; switch Doom counts, so the user's first tab switch ran ~450 ms of global
;; modes (flycheck, its popup tip, ...) inside its redisplay.  Both hooks run
;; here, file first, in the order Doom's own
;; `doom-run-first-hooks-if-files-open-h' runs them when Emacs starts with
;; files open.  A switch or visit that comes first runs its hook through
;; Doom's own path, and finds nil here.

(defvar zettel-workspace-startup--first-hooks '(doom-first-file-hook doom-first-buffer-hook)
  "Doom's one-time hooks the idle run takes, in the order it runs them.")

(defconst zettel-workspace-startup--first-hooks-idle-delay 0.5
  "Seconds Emacs must sit idle after the startup ends before Doom's setup runs.
Long enough that the burst of roster pushes and redraws that follows the
last tab's opening is over; shorter than a person takes to read \"all N
workspaces ready.\" and reach for another tab.")

(defvar zettel-workspace-startup--first-hooks-timer nil
  "The timer that will run Doom's pending one-time hooks, while one is armed.")

(defun zettel-workspace-startup--first-hooks-pending ()
  "Return Doom's one-time hooks that have not run yet, in run order.
Nil outside Doom (a -Q batch Emacs defines none of them)."
  (and (fboundp 'doom-run-hooks)
       (cl-remove-if-not (lambda (hook) (and (boundp hook) (symbol-value hook)))
                         zettel-workspace-startup--first-hooks)))

(defun zettel-workspace-startup-first-hooks-arm ()
  "Arm the run of Doom's pending one-time hooks for the next idle stretch.
The run comes once Emacs has sat idle
`zettel-workspace-startup--first-hooks-idle-delay' seconds.  An idle timer
counts
from the start of the CURRENT idle stretch, and one armed for fewer seconds
than Emacs has already sat idle waits for the NEXT stretch -- after the
user's next key, which may be the very switch this run exists to spare.
The startup ends from a stream event, often deep into an idle stretch, so
that case waits the delay on the clock instead and then re-checks
(`zettel-workspace-startup--first-hooks-arm-or-run')."
  (when (and (null zettel-workspace-startup--first-hooks-timer)
             (zettel-workspace-startup--first-hooks-pending))
    (let ((idle (current-idle-time))
          (delay zettel-workspace-startup--first-hooks-idle-delay))
      (setq zettel-workspace-startup--first-hooks-timer
            (if (and idle (>= (float-time idle) delay))
                (run-at-time delay nil #'zettel-workspace-startup--first-hooks-arm-or-run)
              (run-with-idle-timer delay nil #'zettel-workspace-startup--first-hooks-run))))))

(defun zettel-workspace-startup--first-hooks-arm-or-run ()
  "Run Doom's pending one-time hooks if Emacs has sat idle long enough, else arm.
Input since arming started a fresh idle stretch: the run waits for that
stretch to reach the delay."
  (setq zettel-workspace-startup--first-hooks-timer nil)
  (let ((idle (current-idle-time)))
    (if (and idle (>= (float-time idle) zettel-workspace-startup--first-hooks-idle-delay))
        (zettel-workspace-startup--first-hooks-run)
      (zettel-workspace-startup-first-hooks-arm))))

(defun zettel-workspace-startup--first-hooks-run ()
  "Run every one of Doom's one-time hooks still pending, exactly as Doom would.
Each runs through `doom-run-hooks' and is set to nil after, as
`doom-run-hook-on' does, so neither Doom's path nor this one runs it twice.
The run is NOT interruptible by input: Doom's own triggers run these hooks
whole, and a hook cut off mid-function leaves a mode half enabled with no
point to resume from.  Keys typed meanwhile wait for it, once.  A hook that
signals is still cleared -- a half-run hook is never left for Doom's path
to run again -- and the failure is recorded and re-signalled."
  (setq zettel-workspace-startup--first-hooks-timer nil)
  (let ((hooks (zettel-workspace-startup--first-hooks-pending)))
    (if (null hooks)
        (zettel-workspace--log zettel-workspace-startup--central
                         "elisp.startup.first-hooks-idle ran=none (Doom's own path ran them first)")
      (let ((start (float-time))
            ;; As Doom's switch path binds it around the same hooks.
            (gc-cons-threshold most-positive-fixnum))
        (dolist (hook hooks)
          (unwind-protect
              (condition-case err
                  (doom-run-hooks hook)
                (error
                 (zettel-workspace--error zettel-workspace-startup--central
                                    "elisp.startup.first-hooks-idle hook={hook} failed: {failed}"
                                    :hook hook :failed (prin1-to-string err))
                 (signal (car err) (cdr err))))
            (set hook nil)))
        (zettel-workspace--info zettel-workspace-startup--central
                          "elisp.startup.first-hooks-idle ran={ran} ms={ms}"
                          :ran (mapconcat #'symbol-name hooks ",")
                          :ms (round (* 1000 (- (float-time) start))))))))

(provide 'zettel-workspace-startup)
;;; startup.el ends here
