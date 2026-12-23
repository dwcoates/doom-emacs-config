;;; open-progress.el --- Visible feedback while a workspace opens -*- lexical-binding: t; -*-

;;; Commentary:

;; The window between `SPC o c' and a mounted webview is REAL WORK, not a
;; hiccup: the daemon has to be ensured (built and launched when stale or
;; absent), its readiness asserted, `openWorkspace' round-tripped, a session
;; controller brought up or reattached, the transcript backfilled, and only
;; then does an xwidget appear.  Live incidents put that window between 6.8s
;; on a quiet machine and 16.9s on a congested one.
;;
;; For all of it, Emacs used to say NOTHING.  The frame kept whatever was on
;; it, the keypress produced no mark of any kind, and the two bounds that
;; could end the wait — the 10s ack deadline and the 30s open timeout — both
;; resolved into a log line and a `zettel-workspace--warn' the user never looks at.
;; So a SUCCEEDING open was indistinguishable from a dropped keypress, and a
;; FAILING one was indistinguishable from a slow success.  The observed
;; consequence is people pressing `SPC o c' again, which dispatches a second
;; establishment for a workspace already establishing.
;;
;; This file is the missing surface, and it holds three contracts:
;;
;;   INSTANT.  The placeholder is displayed inside the command that read the
;;   keypress, before any asynchronous stage is even dispatched, so the very
;;   first redisplay after the key already carries the workspace's name and
;;   the word "opening".
;;
  ;;   PHASED.  Every later line comes from something that ARRIVED — the
;;   verb's own ack, the first host push for the workspace, the xwidget's
;;   load-finished event.  Nothing here polls the daemon and nothing asks
;;   the page a question; the escalation timer is the file's only timer and
;;   it measures OUR OWN patience, not the daemon's state.
;;
;;   RESOLVED ON EVERY PATH.  A placeholder is torn down by success, and
;;   REPLACED IN PLACE by a named cause on nack, timeout, or a severed
;;   bring-up.  It never simply vanishes: vanishing is what made the old
;;   behavior unreadable, because it looks exactly like the success it is not.
;;
;; Color follows the module vocabulary (AGENTS.md): the whole ladder is blue,
;; because everything on it is the LOCAL environment — Emacs, the daemon, the
;; shim, the store — and a bring-up in flight is what `:init' blue already
;; means everywhere else.  The escalation is red, the same red a broken route
;; takes on the tab bar.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'subr-x)
(require 'cl-lib)

(declare-function zettel-workspace-refill-keymap "zettel-workspace-core" (map fill))
(declare-function zettel-workspace--save-pre-panel-layout "zettel-workspace-panels" (ws site))
(declare-function zettel-workspace--sanitize-ws-name "zettel-workspace-core" (name))
(declare-function zettel-workspace--frontend-main-area-window "zettel-workspace-frontend" ())

(defvar zettel-workspace-host-update-functions)
(defvar zettel-workspace--color-init-blue)
(defvar zettel-workspace--color-thinking-red)

;;;; ---- Configuration ----------------------------------------------------

(defcustom zettel-workspace-open-progress-buffer-name-format " *agent-opening-%s*"
  "Buffer name format for a workspace's open placeholder.
Takes the sanitized workspace name.  Leading space keeps the placeholder
out of the buffer list: it is furniture for one operation, not something
a user navigates to."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-open-progress-escalate-seconds 12
  "Seconds a pending open may sit before the placeholder escalates.

Deliberately BELOW both establishment bounds it stands in front of — the
10s health ack and the 30s `zettel-workspace-frontend-open-workspace-timeout'.
Those bounds resolve the OPERATION; this one resolves the user's
uncertainty, and it has to fire while there is still something worth
saying.  Set above them and the escalation would only ever restate a
failure the resolution path had already written."
  :type 'number
  :group 'zettel-workspace)

;;;; ---- Faces ------------------------------------------------------------

(defface zettel-workspace-open-progress-heading
  '((t :inherit bold))
  "Face for the placeholder's \"Opening <workspace>\" heading."
  :group 'zettel-workspace)

(defface zettel-workspace-open-progress-active
  `((t :foreground ,(if (boundp 'zettel-workspace--color-init-blue)
                        zettel-workspace--color-init-blue
                      "#3366cc")
       :weight bold))
  "Face for the stage the open is CURRENTLY on (blue: a local bring-up).
Blue is the module's local-environment color and `:init' blue is
specifically \"a bring-up is in flight\", which is exactly this."
  :group 'zettel-workspace)

(defface zettel-workspace-open-progress-done
  '((t :inherit shadow))
  "Face for stages the open has already cleared."
  :group 'zettel-workspace)

(defface zettel-workspace-open-progress-pending
  '((t :inherit shadow))
  "Face for stages the open has not reached yet."
  :group 'zettel-workspace)

(defface zettel-workspace-open-progress-alert
  `((t :foreground ,(if (boundp 'zettel-workspace--color-thinking-red)
                        zettel-workspace--color-thinking-red
                      "#cc3333")
       :weight bold))
  "Face for an escalated or failed open (red: the route is broken)."
  :group 'zettel-workspace)

;;;; ---- The stage ladder -------------------------------------------------

(defconst zettel-workspace--open-progress-stages
  '((:requested  . "Asking the daemon to open this workspace")
    (:acked      . "The daemon answered")
    (:host-state . "The workspace's host state arrived")
    (:loaded     . "The webview finished loading"))
  "The ordered stages an open passes through, newest last.

FOUR STAGES, and every one of them is EMACS-OBSERVABLE — the ladder
reports what this process saw, never what it guessed the daemon was
doing.  `:requested\=' is the verb leaving; `:acked\=' is its answer;
`:host-state\=' is the FIRST host push for the workspace (arriving on
`zettel-workspace-host-update-functions\=', which is the moment the daemon has
a state to report); `:loaded\=' is the xwidget saying its load finished.

There is no probing anywhere on it.  The old ladder asked the page
whether it had rendered, through a JavaScript hook that no longer
exists — and could not have been trusted anyway, since a page that
cannot answer is exactly the page whose stall the ladder is for.

Each entry is (PHASE . LABEL).  The order is the ladder: a phase may
only ever ADVANCE (`zettel-workspace--open-progress-note\=' drops a
regression), because a stage report arriving late must not make a
nearly-mounted view claim it is still waiting for the daemon.")

(defconst zettel-workspace--open-progress-terminal-phases '(:failed :timed-out)
  "Phases that END a placeholder's progress and leave it standing.
Reaching one stops the ladder and replaces it with a named cause; the
buffer is deliberately NOT torn down, because the whole defect this file
exists for is a placeholder that disappears without saying why.")

(defun zettel-workspace--open-progress-stage-index (phase)
  "Return PHASE's position on the ladder, or nil when it is not a stage."
  (cl-position phase zettel-workspace--open-progress-stages :key #'car))

;;;; ---- The registry -----------------------------------------------------

(defvar zettel-workspace--open-progress (make-hash-table :test 'equal)
  "Hash of WORKSPACE NAME -> the plist describing its pending open.

Keys: `:buffer' (the placeholder), `:phase', `:detail' (a cause string on
a terminal phase), `:started' (float-time) and `:timer' (the escalation
timer).

AT MOST ONE ENTRY PER WORKSPACE, and that is the double-invoke contract:
a second `SPC o c' while an open is pending finds this entry, re-shows
the placeholder it already owns, and dispatches nothing.")

(defun zettel-workspace--open-progress-entry (ws)
  "Return WS's pending-open plist, or nil when no open is pending."
  (and ws (gethash ws zettel-workspace--open-progress)))

(defun zettel-workspace--open-progress-active-p (ws)
  "Return non-nil when WS has an open placeholder standing.
The guard `zettel-workspace--toggle' consults before dispatching an open, and
the reason a second keypress cannot stack a second placeholder."
  (and (zettel-workspace--open-progress-entry ws) t))

(defvar zettel-workspace-open-progress-change-functions nil
  "Abnormal hook run with no arguments after the pending-open set changes.

THE ONE PUBLICATION OF THIS FILE'S STATE.  Surfaces outside this file
(the daemon's mode-line segment reports the cold start's workspace
bring-up) need to know when an open advances or resolves, and the answer
must come from THIS registry rather than from a second count kept
somewhere else -- two answers to \"is this workspace painted yet\" is
exactly the drift that makes a progress display lie.  Readers call
`zettel-workspace-open-progress-opening-workspaces'; this hook is only the
notification that the answer moved.")

(defun zettel-workspace--open-progress-changed ()
  "Run `zettel-workspace-open-progress-change-functions', containing each handler.
A display handler that signals must not take down the open it is
reporting on."
  (dolist (fn zettel-workspace-open-progress-change-functions)
    (condition-case err
        (funcall fn)
      (error
       (zettel-workspace--warn
        '(:zettel-workspace-central "the pending-open set spans every workspace")
        "open-progress: change handler failed fn={fn} error={error}"
        :fn fn :error (error-message-string err))))))

(defun zettel-workspace-open-progress-opening-workspaces ()
  "Return the workspace names whose open is in flight and NOT yet painted.

A workspace is still opening while it holds a registry entry that has
neither reached `:loaded' -- the xwidget's own load-finished event, the
only honest report that the page is up -- nor resolved to a terminal
phase, which is a standing failure rather than work in progress.  A
workspace whose open FINISHED holds no entry at all, so it is absent
here, which is what makes this the painted/unpainted answer."
  (let (opening)
    (maphash (lambda (ws entry)
               (let ((phase (plist-get entry :phase)))
                 (unless (or (eq phase :loaded)
                             (memq phase zettel-workspace--open-progress-terminal-phases))
                   (push ws opening))))
             zettel-workspace--open-progress)
    (nreverse opening)))

(defun zettel-workspace--open-progress-buffer-name (ws)
  "Return the placeholder buffer name for workspace WS."
  (format zettel-workspace-open-progress-buffer-name-format
          (or (zettel-workspace--sanitize-ws-name ws) "workspace")))

;;;; ---- Rendering --------------------------------------------------------

(defun zettel-workspace--open-progress-fill-map (map)
  "Bind `q' to `quit-window' in MAP."
  (define-key map (kbd "q") #'quit-window))

(defvar zettel-workspace-open-progress-mode-map (make-sparse-keymap)
  "Keymap for `zettel-workspace-open-progress-mode'.")

(zettel-workspace-refill-keymap zettel-workspace-open-progress-mode-map
                          #'zettel-workspace--open-progress-fill-map)

(define-derived-mode zettel-workspace-open-progress-mode special-mode "Agent-Opening"
  "Major mode for the Zettel workspace-open placeholder."
  (setq-local cursor-type nil))

(defun zettel-workspace--open-progress-stage-line (phase entry-phase)
  "Return the rendered ladder line for PHASE given the entry's ENTRY-PHASE."
  (let* ((label (alist-get phase zettel-workspace--open-progress-stages))
         (here (zettel-workspace--open-progress-stage-index phase))
         (now (zettel-workspace--open-progress-stage-index entry-phase))
         ;; A terminal phase has no ladder index; every stage before it
         ;; stays as it was, so an unresolved ladder reads as unresolved
         ;; rather than silently completing itself.
         (now (or now (zettel-workspace--open-progress-stage-index :requested))))
    (cond
     ((< here now) (concat (propertize "  ✓ " 'face 'zettel-workspace-open-progress-done)
                           (propertize label 'face 'zettel-workspace-open-progress-done)))
     ((= here now) (concat (propertize "  ▸ " 'face 'zettel-workspace-open-progress-active)
                           (propertize label 'face 'zettel-workspace-open-progress-active)))
     (t (concat "    " (propertize label 'face 'zettel-workspace-open-progress-pending))))))

(defun zettel-workspace--open-progress-alert-text (ws phase detail)
  "Return the alert block for WS's terminal PHASE with cause DETAIL."
  (let ((headline (if (eq phase :timed-out)
                      (format "Still opening %s after %ss." ws
                              (round zettel-workspace-open-progress-escalate-seconds))
                    (format "Opening %s FAILED." ws))))
    (concat
     (propertize headline 'face 'zettel-workspace-open-progress-alert)
     "\n\n"
     (if detail (concat "  " detail "\n\n") "")
     "  Try:\n"
     "    - wait: establishment legitimately takes up to 30s on a busy machine\n"
     "    - press SPC o c again once this placeholder is gone\n"
     "    - last resort, for a daemon that never answers:\n"
     "      M-x zettel-workspace-frontend-daemon-restart  (ends every running turn and background task)\n")))

(defun zettel-workspace--open-progress-render (ws)
  "Redraw WS's placeholder buffer from its registry entry.
Returns the buffer, or nil when WS has no pending open or its buffer has
been killed out from under us."
  (when-let* ((entry (zettel-workspace--open-progress-entry ws))
              (buf (plist-get entry :buffer))
              (_ (buffer-live-p buf)))
    (let ((phase (plist-get entry :phase))
          (detail (plist-get entry :detail))
          (elapsed (- (float-time) (plist-get entry :started))))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert "\n")
          (insert (propertize (format "  Opening %s…\n\n" ws)
                              'face 'zettel-workspace-open-progress-heading))
          (if (memq phase zettel-workspace--open-progress-terminal-phases)
              (insert (zettel-workspace--open-progress-alert-text ws phase detail))
            (dolist (stage zettel-workspace--open-progress-stages)
              (insert (zettel-workspace--open-progress-stage-line (car stage) phase) "\n")))
          (insert (format "\n  %.1fs elapsed\n" elapsed))
          (goto-char (point-min))))
      buf)))

(defun zettel-workspace--open-progress-placeholder (ws)
  "Return WS's open placeholder buffer while an open is in flight, else nil."
  (let ((buf (plist-get (zettel-workspace--open-progress-entry ws) :buffer)))
    (and (buffer-live-p buf) buf)))

(defun zettel-workspace--open-progress-show (ws buf)
  "Display BUF as WS's placeholder in the window the webview will take.
Uses the webview's own host resolution so the placeholder occupies the
main area the mount is about to claim — the mount then REPLACES it in
place rather than shuffling the frame a second time."
  (let ((win (zettel-workspace--frontend-main-area-window)))
    (when (window-live-p win)
      ;; THE PLACEHOLDER IS THE FIRST PART OF THE MOUNT TO TAKE THE FRAME,
      ;; so the layout it covers is saved here, before it does -- the view
      ;; mounting into its window later keeps that one.
      (zettel-workspace--save-pre-panel-layout ws "open-progress")
      (set-window-buffer win buf)
      (zettel-workspace--log ws "open-progress: shown window={window} buffer={buffer}" :window win :buffer (buffer-name buf)))
    win))

;;;; ---- Lifecycle --------------------------------------------------------

(defun zettel-workspace--open-progress-cancel-timer (entry)
  "Cancel ENTRY's escalation timer, if it still holds one."
  (when-let ((timer (plist-get entry :timer)))
    (when (timerp timer) (cancel-timer timer))))

(defun zettel-workspace--open-progress-start (ws)
  "Show WS's open placeholder NOW and return it, or nil when one stands.

Returning nil is the double-invoke answer: a caller that gets nil must
NOT dispatch an establishment, because the one already in flight owns
the placeholder this call just re-showed.

The buffer is displayed and redisplayed inside this call, so the
placeholder is on the frame before the caller's own command returns —
the whole point being that the keypress leaves a mark before anything
asynchronous is even attempted."
  (let ((standing (zettel-workspace--open-progress-entry ws)))
    (if standing
        (progn
          (zettel-workspace--log ws "open-progress: REFUSED second placeholder phase={phase}"
                           :phase (plist-get standing :phase))
          (when-let ((buf (plist-get standing :buffer)))
            (when (buffer-live-p buf) (zettel-workspace--open-progress-show ws buf)))
          nil)
      (let ((buf (get-buffer-create (zettel-workspace--open-progress-buffer-name ws))))
        (with-current-buffer buf
          (unless (derived-mode-p 'zettel-workspace-open-progress-mode)
            (zettel-workspace-open-progress-mode)))
        (puthash ws (list :buffer buf
                          :phase :requested
                          :detail nil
                          :started (float-time)
                          :timer (run-at-time zettel-workspace-open-progress-escalate-seconds
                                              nil
                                              #'zettel-workspace--open-progress-escalate ws))
                 zettel-workspace--open-progress)
        (zettel-workspace--open-progress-render ws)
        (zettel-workspace--open-progress-show ws buf)
        (zettel-workspace--log ws "open-progress: STARTED buffer={buffer}" :buffer (buffer-name buf))
        (zettel-workspace--open-progress-changed)
        ;; Forced, because the caller has synchronous work left (xwidget
        ;; validation, the daemon ensure's first leg) before its command
        ;; returns and the command loop would redisplay on its own.
        (unless noninteractive (redisplay))
        buf))))

(defun zettel-workspace--open-progress-note (ws phase &optional detail)
  "Advance WS's placeholder to PHASE, carrying optional DETAIL.
A no-op when WS has no pending open (background opens raise no
placeholder and must stay silent), when the placeholder has already
resolved to a terminal phase, and when PHASE would move the ladder
BACKWARDS.  Returns the new phase, or nil when nothing moved."
  (when-let ((entry (zettel-workspace--open-progress-entry ws)))
    (let* ((current (plist-get entry :phase))
           (from (zettel-workspace--open-progress-stage-index current))
           (to (zettel-workspace--open-progress-stage-index phase)))
      (cond
       ((memq current zettel-workspace--open-progress-terminal-phases)
        (zettel-workspace--log-verbose ws "open-progress: note dropped phase={phase} reason=already-terminal" :phase phase)
        nil)
       ((null to)
        (zettel-workspace--log ws "open-progress: note REFUSED unknown phase={phase}" :phase phase)
        nil)
       ((and from (<= to from))
        (zettel-workspace--log-verbose ws "open-progress: note dropped phase={phase} reason=not-an-advance current={current}"
                                 :phase phase :current current)
        nil)
       (t
        (puthash ws (plist-put (plist-put entry :phase phase) :detail detail)
                 zettel-workspace--open-progress)
        (zettel-workspace--open-progress-render ws)
        (zettel-workspace--log ws "open-progress: phase {current} -> {phase}" :current current :phase phase)
        (zettel-workspace--open-progress-changed)
        phase)))))

(defun zettel-workspace--open-progress-fail (ws detail)
  "Resolve WS's placeholder to a standing FAILURE naming DETAIL.
The placeholder stays on the frame: a failed open that erased its own
report would be indistinguishable from the success it is not.  Returns
the buffer, or nil when WS had no pending open."
  (when-let ((entry (zettel-workspace--open-progress-entry ws)))
    (zettel-workspace--open-progress-cancel-timer entry)
    (puthash ws (plist-put (plist-put (plist-put entry :phase :failed)
                                      :detail detail)
                           :timer nil)
             zettel-workspace--open-progress)
    (zettel-workspace--warn ws "open-progress: FAILED detail={detail}" :detail detail)
    (prog1 (zettel-workspace--open-progress-render ws)
      (zettel-workspace--open-progress-changed))))

(defun zettel-workspace--open-progress-stall-diagnosis (phase)
  "Return the stall diagnosis for an open stuck at PHASE.

NAMES THE FIRST MISSING STAGE, because that is the whole diagnostic
value of a ladder: what has not happened is what is wrong, and the last
stage reached only says how far the open got before it stopped.  A
PHASE that is not on the ladder (a terminal one) has no successor to
name, so the diagnosis says the ladder itself never advanced."
  (let* ((index (zettel-workspace--open-progress-stage-index phase))
         (next (and index (nth (1+ index) zettel-workspace--open-progress-stages))))
    (if next
        (format "stalled waiting for: %s (reached: %s)"
                (cdr next) (alist-get phase zettel-workspace--open-progress-stages))
      (format "stalled at %s with no further stage expected" phase))))

(defun zettel-workspace--open-progress-escalate (ws)
  "Escalate WS's still-pending placeholder to a visible warning.
Armed by `zettel-workspace--open-progress-start' and cancelled by every
resolution, so it can only fire on an open that is genuinely still
waiting.  A placeholder already resolved is left exactly as it is."
  (when-let ((entry (zettel-workspace--open-progress-entry ws)))
    (let ((phase (plist-get entry :phase)))
      (if (memq phase zettel-workspace--open-progress-terminal-phases)
          (zettel-workspace--log-verbose ws "open-progress: escalation skipped phase={phase}" :phase phase)
        (puthash ws (plist-put
                     (plist-put
                      (plist-put entry :phase :timed-out)
                      :detail (zettel-workspace--open-progress-stall-diagnosis phase))
                     :timer nil)
                 zettel-workspace--open-progress)
        (zettel-workspace--warn ws "open-progress: ESCALATED after {open_progress_escalate_seconds}s stage={stage}"
                          :open_progress_escalate_seconds zettel-workspace-open-progress-escalate-seconds :stage phase)
        (zettel-workspace--open-progress-render ws)
        (zettel-workspace--open-progress-changed)))))

(defun zettel-workspace--open-progress-finish (ws)
  "Tear down WS's placeholder because the view is really up.
Cancels the escalation timer, drops the registry entry, and kills the
buffer — the real panel is what the user should be looking at.  Returns
non-nil when a placeholder was actually torn down."
  (when-let ((entry (zettel-workspace--open-progress-entry ws)))
    (zettel-workspace--open-progress-cancel-timer entry)
    (remhash ws zettel-workspace--open-progress)
    (let ((buf (plist-get entry :buffer)))
      (when (buffer-live-p buf) (kill-buffer buf)))
    (zettel-workspace--log ws "open-progress: FINISHED elapsed={elapsed}s"
                     :elapsed (format "%.3f" (- (float-time) (plist-get entry :started))))
    (zettel-workspace--open-progress-changed)
    t))

(defun zettel-workspace--open-progress-abandon (ws)
  "Tear down WS's placeholder because WS itself is going away.

Subscriber for `zettel-workspace-ws-del-hook', which runs at the top of
`zettel-workspace--ws-del' — while WS is still registered, so this line still
routes to WS's own sink.

Without it, a workspace closed with an open still in flight left its
escalation timer armed.  The timer outlives the workspace, and when it
fires it calls `zettel-workspace--warn' against a name the registry no longer
resolves, which is how a closed workspace kept producing records that
`zettel-workspace--note-unroutable-log-workspace' then warned about.  The
emitter is what has to stop: the placeholder is a report on an open, and
a closed workspace has no open left to report on.

This is a teardown, not a resolution: unlike
`zettel-workspace--open-progress-fail' it leaves no standing buffer, because
there is no longer a workspace for the user to read a verdict about.
Returns non-nil when a placeholder was actually torn down."
  (when-let ((entry (zettel-workspace--open-progress-entry ws)))
    (zettel-workspace--open-progress-cancel-timer entry)
    (remhash ws zettel-workspace--open-progress)
    (let ((buf (plist-get entry :buffer)))
      (when (buffer-live-p buf) (kill-buffer buf)))
    (zettel-workspace--log ws "open-progress: ABANDONED phase={phase} reason=workspace-deleted"
                     :phase (plist-get entry :phase))
    (zettel-workspace--open-progress-changed)
    t))

;; Registered here though the hook lives in workspace.el, for the same
;; load-order reason the state-transition subscription below is.
(add-hook 'zettel-workspace-ws-del-hook #'zettel-workspace--open-progress-abandon)

;;;; ---- The host stream and the webview -------------------------------

(defun zettel-workspace--open-progress-note-host-state (ws &optional _host)
  "Advance WS's placeholder on the FIRST host push for the workspace.
Registered on `zettel-workspace-host-update-functions', which runs after every
`WatchHostWorkspace' push.  The ladder only ever advances, so later
pushes move nothing — the stage is \"a host state ARRIVED\", not \"the
newest one\"."
  (when (zettel-workspace--open-progress-active-p ws)
    (zettel-workspace--open-progress-note ws :host-state)))

(defun zettel-workspace-open-progress-note-loaded (ws)
  "Advance WS's placeholder to `:loaded' — the xwidget finished loading.
Called by frontend.el from the mounted widget's own load-finished event,
which is the only honest report that the page is up: nothing asks the
page a question, so a page too broken to answer one cannot fake this."
  (when (zettel-workspace--open-progress-active-p ws)
    (zettel-workspace--open-progress-note ws :loaded)))

(add-hook 'zettel-workspace-host-update-functions #'zettel-workspace--open-progress-note-host-state)

(provide 'zettel-workspace-open-progress)
;;; open-progress.el ends here
