;;; profiling.el --- Runtime CPU and memory profiling for the editor -*- lexical-binding: t; -*-

;;; Commentary:

;; Emacs's corner of the runtime profiling session every Zettel runtime
;; answers identically (proto/vocab/profile-session.json).
;; bin/profile-zettel.sh opens a session by writing its id into
;; `<root>/active' and calls `zettel-workspace-profiling-reconcile' through
;; emacsclient (Emacs is called, where the Go runtimes and the shim are
;; signaled); closing the session and calling again stops the profile and
;; writes into `<root>/<id>/':
;;
;;   emacs-<pid>.mem.elprof
;;       loadable with `profiler-find-profile';
;;   emacs-<pid>.mem.txt
;;       the reversed call tree, hottest leaf functions first.
;;
;; NO CPU PROFILE IS TAKEN IN HERE.  Emacs's CPU profiler is driven by
;; SIGPROF, and a signal the kernel delivers to one of WebKit's threads is
;; forwarded by Emacs to its main thread with `pthread_kill'; when that
;; thread held a libpas lock, the forwarding took it again and aborted the
;; process (2026-10-25: the editor crashed, "Trying to recursively lock an
;; os_unfair_lock" on JavaScriptCore's scavenger thread).  Every Zettel
;; Emacs hosts WebKit, so the collector samples Emacs's CPU from outside
;; with macOS `sample' instead (bin/profile-zettel.sh,
;; emacs-<pid>.cpu.sample).
;;
;;   webapp-<workspace>.lag.json
;;       every live page's main-thread stalls over the session: a
;;       timer-drift sampler the reconcile injects through the webview read
;;       channel (frontend.el), so the page needs no profiling code of its
;;       own and no wire change.  WebKit runs no JS CPU profiler without its
;;       inspector, and a HIDDEN webview's timers are suspended by the
;;       embedder, so the sampler measures the pages that were on screen;
;;       the WebKit processes' CPU and memory come from the collector's
;;       sampler.
;;
;; A profile stops by itself `zettel-workspace-profiling-max-seconds' after it
;; started.  OFF COSTS NOTHING: no timer, no hook, nothing sampled.  A
;; profiler the user started by hand is never clobbered; the reconcile fails
;; loudly instead.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'subr-x)
(require 'profiler)

(declare-function zettel-workspace--ws-get "workspace" (ws key))
(declare-function zettel-workspace--set-log-level-window "core" (level))
(declare-function zettel-workspace-webhost-set-log-level "webhost" (level until-ms))
(declare-function zettel-workspace--frontend-webview-read-script "frontend" (buf script callback))
(declare-function zettel-workspace-webhost-buffer "webhost" ())
(declare-function zettel-workspace-webhost-page-buffers "webhost" ())
(declare-function zettel-workspace-sidebar-view-buffer "sidebar-view" ())
(defvar zettel-workspace--global-log-scope)

(defconst zettel-workspace-profiling-root-env "ZETTEL_PROFILE_ROOT"
  "Environment variable overriding the profiles root.")

(defconst zettel-workspace-profiling-default-root ".cache/zettel/profiles"
  "The profiles root under the user's home.")

(defconst zettel-workspace-profiling-active-file "active"
  "The file under the root that names the open session.")

(defconst zettel-workspace-profiling-armed-dir "armed"
  "The directory under the root holding the signaled runtimes' markers.
Emacs is called rather than signaled, so it writes no marker of its own.")

(defconst zettel-workspace-profiling-max-seconds 1800
  "How long a profile runs before Emacs stops it by itself.")

(defvar zettel-workspace-profiling--session nil
  "The session being profiled into, nil when none is.")

(defvar zettel-workspace-profiling--timer nil
  "The max-duration stop of the running profile.")

(defconst zettel-workspace-profiling-log-level-file "log-level"
  "The file in a session's directory naming a log level every runtime raises
itself to while it profiles into the session (proto/vocab/profile-session.json).")

(defvar zettel-workspace-profiling--level-open nil
  "Non-nil while this profile's session holds Emacs and the webhost at a raised
log level, which the profile's stop closes.")

(defvar zettel-workspace-profiling--generation 0
  "Counts the profiles started, so an old max-duration stop ends no later one.")

(defun zettel-workspace-profiling-valid-session-p (id)
  "Non-nil when ID names a session Emacs may write into."
  (and (stringp id)
       (let ((case-fold-search nil))
         (string-match-p "\\`[A-Za-z0-9][A-Za-z0-9._-]\\{0,62\\}\\'" id))))

(defun zettel-workspace-profiling-root ()
  "The profiles root: the override when set, else under the home directory."
  (let ((override (getenv zettel-workspace-profiling-root-env)))
    (if (and override (not (string-empty-p override)))
        override
      (expand-file-name zettel-workspace-profiling-default-root "~"))))

(defun zettel-workspace-profiling--active-session ()
  "The session the active file names, nil when there is no active file.
Signals an error when the file names no valid session."
  (let ((file (expand-file-name zettel-workspace-profiling-active-file (zettel-workspace-profiling-root))))
    (when (file-exists-p file)
      (let ((id (string-trim (with-temp-buffer
                               (insert-file-contents file)
                               (buffer-string)))))
        (unless (zettel-workspace-profiling-valid-session-p id)
          (error "The active file names no valid session: %S" id))
        id))))

(defun zettel-workspace-profiling--start (session)
  "Start memory profiling into SESSION; never the SIGPROF CPU profiler."
  (when (profiler-running-p)
    (error "The profiler is already running outside this session; stop it first"))
  (make-directory (expand-file-name session (zettel-workspace-profiling-root)) t)
  (profiler-reset)
  (profiler-memory-start)
  (setq zettel-workspace-profiling--session session
        zettel-workspace-profiling--generation (1+ zettel-workspace-profiling--generation))
  (let ((armed zettel-workspace-profiling--generation))
    (setq zettel-workspace-profiling--timer
          (run-at-time zettel-workspace-profiling-max-seconds nil
                       #'zettel-workspace-profiling--expire armed)))
  (let ((pages (zettel-workspace-profiling--pages 'start session))
        (level (zettel-workspace-profiling--open-level session)))
    (zettel-workspace--info zettel-workspace--global-log-scope "profiling: started into session {session} ({pages} pages sampled)" :session session :pages pages)
    (format "started %s pages=%d%s" session pages (if level (format " level=%s" level) ""))))

(defun zettel-workspace-profiling--open-level (session)
  "Raise Emacs, the webhost and every page to the level SESSION names.
Answers the level, or nil when the session names none.  An unreadable or
unknown level is recorded at error and leaves every level as it was; the
profile still runs."
  (let ((file (expand-file-name zettel-workspace-profiling-log-level-file
                                (expand-file-name session (zettel-workspace-profiling-root)))))
    (when (file-exists-p file)
      (let* ((name (string-trim (with-temp-buffer (insert-file-contents file) (buffer-string))))
             (level (intern name)))
        (if (not (memq level '(debug warn error)))
            (progn
              (zettel-workspace--error zettel-workspace--global-log-scope
                                 "profiling: the session {session} names log level {name}, not one of debug warn error; levels left as they are"
                                 :session session :name (prin1-to-string name))
              nil)
          (let ((until (zettel-workspace--set-log-level-window level)))
            (setq zettel-workspace-profiling--level-open t)
            (zettel-workspace-webhost-set-log-level level (round (* 1000 until)))
            (zettel-workspace--info zettel-workspace--global-log-scope
                              "profiling: raised Emacs, the webhost and every page to {level} for session {session} until {until}"
                              :level level :session session :until (format-time-string "%FT%T%z" (seconds-to-time until)))
            level))))))

(defun zettel-workspace-profiling--close-level (session)
  "Return Emacs, the webhost and every page to info after SESSION's window."
  (when zettel-workspace-profiling--level-open
    (setq zettel-workspace-profiling--level-open nil)
    (zettel-workspace--set-log-level-window 'info)
    (zettel-workspace-webhost-set-log-level 'info nil)
    (zettel-workspace--info zettel-workspace--global-log-scope
                      "profiling: closed session {session}'s log level window; Emacs, the webhost and every page are back at info"
                      :session session)))

(defun zettel-workspace-profiling--expire (armed)
  "Stop the profile of generation ARMED at its max duration."
  (when (and zettel-workspace-profiling--session
             (= armed zettel-workspace-profiling--generation))
    (zettel-workspace-profiling--stop "max_duration")))

(defun zettel-workspace-profiling--write-report (profile file)
  "Write PROFILE's reversed call tree as text to FILE."
  (let ((buf (profiler-report-setup-buffer-1 profile)))
    (unwind-protect
        (let ((text (with-current-buffer buf
                      (profiler-report-render-reversed-calltree)
                      (buffer-string))))
          (with-temp-file file (insert text)))
      (kill-buffer buf))))

(defun zettel-workspace-profiling--stop (reason)
  "Stop the running profile for REASON and write its files.
Answers the files written."
  (let* ((session zettel-workspace-profiling--session)
         (dir (expand-file-name session (zettel-workspace-profiling-root)))
         (base (format "emacs-%d" (emacs-pid)))
         (files nil))
    (when (timerp zettel-workspace-profiling--timer)
      (cancel-timer zettel-workspace-profiling--timer))
    (setq zettel-workspace-profiling--session nil
          zettel-workspace-profiling--timer nil)
    (when (profiler-memory-running-p)
      (setq profiler-memory-log (profiler-memory-log)))
    (profiler-memory-stop)
    (dolist (spec (list (list "mem" profiler-memory-log #'profiler-memory-profile)))
      (when (nth 1 spec)
        (let ((profile (funcall (nth 2 spec)))
              (data (expand-file-name (format "%s.%s.elprof" base (car spec)) dir))
              (text (expand-file-name (format "%s.%s.txt" base (car spec)) dir)))
          (with-temp-file data
            (let (print-level print-length)
              (print (profiler-fixup-profile profile) (current-buffer))))
          (zettel-workspace-profiling--write-report profile text)
          (push data files)
          (push text files))))
    (setq files (nreverse files))
    (zettel-workspace-profiling--close-level session)
    (let ((pages (zettel-workspace-profiling--pages 'stop session)))
      (zettel-workspace--info zettel-workspace--global-log-scope "profiling: stopped session {session} ({reason}), wrote {files}; {pages} pages answering"
                        :session session :reason reason :files (string-join files ", ") :pages pages)
      (format "stopped %s pages=%d %s" session pages (string-join files " ")))))

(defconst zettel-workspace-profiling--page-start-script
  (concat "(function(){var p=window.__zettelLag;if(p&&p.timer){return JSON.stringify({ok:false,why:'already sampling'});}"
          "p=window.__zettelLag={stalls:[],ticks:0,began:performance.now(),last:performance.now()};"
          "p.timer=setInterval(function(){var now=performance.now(),late=now-p.last-50;p.ticks++;"
          "if(late>=16){p.stalls.push([Math.round(p.last-p.began),Math.round(late)]);}p.last=now;},50);"
          "return JSON.stringify({ok:true});})()")
  "Starts the page's main-thread stall sampler: a 50ms timer whose lateness
past one frame (16ms) is a stall, recorded as [ms since start, ms late].")

(defun zettel-workspace-profiling--page-stop-script (session ws)
  "The script stopping the page sampler, answering its stalls.
The answer names SESSION and WS, so the callback needs no closure."
  (format (concat "(function(){var p=window.__zettelLag;if(!p||!p.timer){"
                  "return JSON.stringify({session:%S,ws:%S,ok:false,why:'no sampler'});}"
                  "clearInterval(p.timer);p.timer=null;var total=0,longest=0;"
                  "p.stalls.forEach(function(s){total+=s[1];if(s[1]>longest)longest=s[1];});"
                  "return JSON.stringify({session:%S,ws:%S,ok:true,interval_ms:50,ticks:p.ticks,"
                  "wall_ms:Math.round(performance.now()-p.began),stalled_ms:total,longest_ms:longest,"
                  "stalls:p.stalls});})()")
          session ws session ws))

(defun zettel-workspace-profiling--page-buffers ()
  "Answers (NAME . BUFFER) for each web view whose main thread is sampled.
Every loaded workspace page is a web view of its own, with a main thread of
its own (webhost.el), sampled under its workspace's name (or its id when
no workspace is known by it); the webhost's chrome view is sampled under
the name \"chrome\", and the sidebar (sidebar-view.el) under \"sidebar\".
Each is left out while it does not exist."
  (let ((chrome (zettel-workspace-webhost-buffer))
        (sidebar (zettel-workspace-sidebar-view-buffer)))
    (append (zettel-workspace-webhost-page-buffers)
            (and chrome (list (cons "chrome" chrome)))
            (and sidebar (list (cons "sidebar" sidebar))))))

(defun zettel-workspace-profiling--page-started (raw)
  "Records a page sampler's start answer RAW; a refusal is an error."
  (let ((answer (ignore-errors (json-parse-string raw :object-type 'alist))))
    (unless (eq (alist-get 'ok answer) t)
      (zettel-workspace--error zettel-workspace--global-log-scope "profiling: a page sampler did not start: {start}" :start raw))))

(defun zettel-workspace-profiling--page-file-name (ws)
  "The lag file name for workspace WS, safe as one path component."
  (format "webapp-%s.lag.json" (replace-regexp-in-string "[^A-Za-z0-9._-]" "_" ws)))

(defun zettel-workspace-profiling--page-stopped (raw)
  "Writes a page sampler's stop answer RAW into its session directory."
  (let* ((answer (ignore-errors (json-parse-string raw :object-type 'alist)))
         (session (alist-get 'session answer))
         (ws (alist-get 'ws answer)))
    (if (not (and (stringp session) (zettel-workspace-profiling-valid-session-p session) (stringp ws)))
        (zettel-workspace--error zettel-workspace--global-log-scope "profiling: a page sampler answered no session: {session}" :session raw)
      (let ((file (expand-file-name (zettel-workspace-profiling--page-file-name ws)
                                    (expand-file-name session (zettel-workspace-profiling-root)))))
        (with-temp-file file (insert raw))
        (unless (eq (alist-get 'ok answer) t)
          (zettel-workspace--error zettel-workspace--global-log-scope "profiling: the page sampler of {ws} answered {raw}" :ws ws :raw raw))))))

(defun zettel-workspace-profiling--pages (action session)
  "Starts (ACTION `start') or stops (`stop') every live page's sampler for SESSION.
Answers how many pages were reached."
  (let ((reached 0))
    (dolist (entry (zettel-workspace-profiling--page-buffers))
      (when (zettel-workspace--frontend-webview-read-script
             (cdr entry)
             (if (eq action 'start)
                 zettel-workspace-profiling--page-start-script
               (zettel-workspace-profiling--page-stop-script session (car entry)))
             (if (eq action 'start)
                 'zettel-workspace-profiling--page-started
               'zettel-workspace-profiling--page-stopped))
        (setq reached (1+ reached))))
    reached))

(defun zettel-workspace-profiling-reconcile ()
  "Make Emacs's profiling match the profiles root's active file.
A valid session named there is profiled into; no active file stops any
profile.  Answers what it did as a string for the collector:
\"started ID\", \"stopped ID FILES...\", \"unchanged\", or \"failed: WHY\"
(also recorded at error)."
  (interactive)
  (condition-case err
      (let ((want (zettel-workspace-profiling--active-session)))
        (cond
         ((equal want zettel-workspace-profiling--session) "unchanged")
         (t
          (let ((stopped (when zettel-workspace-profiling--session
                           (zettel-workspace-profiling--stop
                            (if want "session_changed" "session_closed")))))
            (if want
                (let ((started (zettel-workspace-profiling--start want)))
                  (if stopped (concat stopped "; " started) started))
              stopped)))))
    (error
     (let ((why (error-message-string err)))
       (zettel-workspace--error zettel-workspace--global-log-scope "profiling: the reconcile failed: {failed}" :failed why)
       (concat "failed: " why)))))

;;;; ---- the switch tour ---------------------------------------------------

;; A MEASURED RUN OF REAL SWITCHES.  The tour queues the `s-}' key COUNT times
;; and then `s-{' COUNT times, one key per step, so it ends on the workspace it
;; started from.  Each key goes into `unread-command-events', so the command
;; loop reads it exactly as it reads a keystroke: the switch command, its
;; post-command hooks and its redisplay all run as they do for the user.  A
;; command called from the timer instead would skip that loop, which is part
;; of what a switch costs.  The steps are spaced as a person pauses between
;; switches; the measurement is the log's own edges (bin/profile-zettel.sh
;; report), never this timer.

(defconst zettel-workspace-profiling-switch-tour-interval 1.5
  "Seconds between two keys of a switch tour that names no pace of its own.")

(defvar zettel-workspace-profiling--tour nil
  "The running switch tour, or nil: a plist of the keys still to queue
\(:keys), how many it was asked for each way (:count), the seconds between
keys (:interval), its label (:label), and its pending step (:timer).")

(defun zettel-workspace-profiling--tour-refuse (fmt &rest args)
  "Record a refused switch tour at error, and signal it.  FMT and ARGS word it."
  (let ((why (apply #'format fmt args)))
    (zettel-workspace--error zettel-workspace--global-log-scope "profiling.switch-tour-refused: {why}" :why why)
    (error "Switch tour refused: %s" why)))

(defun zettel-workspace-profiling-switch-tour (count &optional interval label)
  "Switch right COUNT times with `s-}', then back COUNT times with `s-{'.
Each key is queued as a keystroke INTERVAL seconds after the one before
(`zettel-workspace-profiling-switch-tour-interval' when nil), and the tour ends
on
the workspace it began on.  LABEL (default \"tour\") names the tour in every
record it writes, so a report can tell two tours of one session apart.
Answers at once, while the tour runs on its own timer."
  (interactive "nSwitches each way: ")
  (setq interval (or interval zettel-workspace-profiling-switch-tour-interval)
        label (or label "tour"))
  (unless (and (integerp count) (> count 0))
    (zettel-workspace-profiling--tour-refuse "the count %S is not a positive integer" count))
  (unless (and (numberp interval) (> interval 0))
    (zettel-workspace-profiling--tour-refuse "the interval %S is not a positive number of seconds" interval))
  (unless (and (stringp label) (string-match-p "\\`[A-Za-z0-9._-]+\\'" label))
    (zettel-workspace-profiling--tour-refuse "the label %S is not one word of letters, digits, dots, dashes or underscores" label))
  (when zettel-workspace-profiling--tour
    (zettel-workspace-profiling--tour-refuse "a tour is already running, %d keys left"
                                       (length (plist-get zettel-workspace-profiling--tour :keys))))
  (setq zettel-workspace-profiling--tour
        (list :keys (append (make-list count "s-}") (make-list count "s-{"))
              :count count
              :interval interval
              :label label
              :timer nil))
  (zettel-workspace--info zettel-workspace--global-log-scope
                    "profiling.switch-tour-started label={label} count={count} interval={interval}"
                    :label label :count count :interval interval)
  (zettel-workspace-profiling--tour-step)
  (format "touring %d switches" (* 2 count)))

(defun zettel-workspace-profiling--tour-step ()
  "Queue the running tour's next key and schedule the step after it.
With no key left, the tour ends."
  (let ((keys (plist-get zettel-workspace-profiling--tour :keys)))
    (if (null keys)
        (let ((count (plist-get zettel-workspace-profiling--tour :count))
              (label (plist-get zettel-workspace-profiling--tour :label)))
          (setq zettel-workspace-profiling--tour nil)
          (zettel-workspace--info zettel-workspace--global-log-scope
                            "profiling.switch-tour-done label={label} switches={switches}" :label label :switches (* 2 count)))
      (setq unread-command-events
            (append unread-command-events (listify-key-sequence (kbd (car keys)))))
      (zettel-workspace--info zettel-workspace--global-log-scope
                        "profiling.switch-tour-key label={label} key={key} remaining={remaining}"
                        :label (plist-get zettel-workspace-profiling--tour :label) :key (car keys) :remaining (length (cdr keys)))
      (setq zettel-workspace-profiling--tour
            (plist-put (plist-put zettel-workspace-profiling--tour :keys (cdr keys))
                       :timer (run-at-time (plist-get zettel-workspace-profiling--tour :interval) nil
                                           #'zettel-workspace-profiling--tour-step))))))

(defun zettel-workspace-profiling-switch-tour-state ()
  "Answers the running tour as \"running LABEL KEYS-LEFT\", or \"idle\".
What a driver outside Emacs waits on (bin/profile-zettel.sh switch-bench)."
  (if zettel-workspace-profiling--tour
      (format "running %s %d" (plist-get zettel-workspace-profiling--tour :label)
              (length (plist-get zettel-workspace-profiling--tour :keys)))
    "idle"))

(defun zettel-workspace-profiling-switch-tour-cancel ()
  "Stop the running switch tour before its next key; answers what it did."
  (interactive)
  (if (null zettel-workspace-profiling--tour)
      "no tour running"
    (let ((left (length (plist-get zettel-workspace-profiling--tour :keys)))
          (timer (plist-get zettel-workspace-profiling--tour :timer)))
      (when (timerp timer) (cancel-timer timer))
      (setq zettel-workspace-profiling--tour nil)
      (zettel-workspace--info zettel-workspace--global-log-scope
                        "profiling.switch-tour-cancelled keys-left={keys_left}" :keys_left left)
      (format "cancelled with %d keys left" left))))

(provide 'zettel-workspace-profiling)
;;; profiling.el ends here
