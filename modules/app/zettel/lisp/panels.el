;;; panels.el --- panel/window management and entry point -*- lexical-binding: t; -*-

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)

;; Cross-file forward declarations.  These sources load in the dependency
;; order config.el establishes and resolve each other's calls at call time,
;; so the declarations below exist for the byte-compiler alone.
(declare-function zettel-workspace-open-tabs-backlogged-p "open-tabs" (ws))
(declare-function zettel-workspace--frontend-precreate-webview "frontend" (ws))
(declare-function zettel-workspace-input-hidden-p "window" (ws))
(declare-function zettel-workspace--open-progress-placeholder "open-progress" (ws))
(declare-function zettel-workspace-held-ingress-refresh "held-ingress" (ws))
(declare-function zettel-workspace--kill-buffer-unasked "core" (buf))
(declare-function zettel-workspace--agent-panel-buffer-p "core")
(declare-function zettel-workspace--align-buffer-to-ws-dir "status")
(declare-function zettel-workspace-status-flash-switched-tab "status" (ws))
(declare-function zettel-workspace--buffer-name "core")
(declare-function zettel-workspace--call-in-background-workspace "workspace")
(declare-function zettel-workspace--buffer-owner "core")
(declare-function zettel-workspace--create-buffer "core")
(declare-function zettel-workspace--foreign-owned-buffer-p "core")
(declare-function zettel-workspace--frontend-dispatch-hide "frontends")
(declare-function zettel-workspace-frontend--view-presence "frontend" (ws view-buffer))
(declare-function zettel-workspace--frontend-dispatch-show "frontends")
(declare-function zettel-workspace--frontend-webview-buffer-name "frontend")
(declare-function zettel-workspace--history-restore "history")
(declare-function zettel-workspace--history-record-initial-prompt "history" (ws said))
(declare-function zettel-workspace-host-state "host" (ws))
(declare-function zettel-workspace--input-restore-unsent "input" (ws))
(declare-function zettel-workspace--call-recording-error "core" (ws operation fn))
(declare-function zettel-workspace--kill-cause-str "core")
(declare-function zettel-workspace--magit-status-same-window "magit")
(declare-function zettel-workspace--open-initial-buffers "worktree")
(declare-function zettel-workspace--pseudo-workspace-name-p "core")
(declare-function zettel-workspace--remove-doom-dashboard "worktree")
(declare-function zettel-workspace--safe-buffer-name "window")
(declare-function zettel-workspace--sanitize-ws-name "core")
(declare-function zettel-workspace--send-to-agent "commands")
(declare-function zettel-workspace--state-save "history")
(declare-function zettel-workspace--with-log-context "core" (workspace request-id function))
(declare-function zettel-workspace--ws-buffers "workspace")
(declare-function zettel-workspace--ws-current-log-name "workspace")
(declare-function zettel-workspace--ws-current-name "workspace")
(declare-function zettel-workspace--ws-dir "status")
(declare-function zettel-workspace--ws-frame-ordered-names "workspace")
(declare-function zettel-workspace--ws-frontend "frontends")
(declare-function zettel-workspace--ws-frontend-name "frontends")
(declare-function zettel-workspace--ws-get "workspace")
(declare-function zettel-workspace--ws-gui-frontend-p "frontends")
(declare-function zettel-workspace--ws-known-p "workspace")
(declare-function zettel-workspace--ws-live-p "workspace")
(declare-function zettel-workspace--ws-log-name "workspace")
(declare-function zettel-workspace--ws-log-scope "workspace" (ws))
(declare-function zettel-workspace--ws-names-cache "workspace")
(declare-function zettel-workspace--ws-put "workspace")
(declare-function zettel-workspace--ws-remove-buffer "workspace")
(declare-function zettel-workspace--ws-resolve-persp "workspace")
(declare-function zettel-workspace--ws-shared-unowned-buffer-p "workspace" (buf ws))
(declare-function zettel-workspace--ws-switch "workspace")
(declare-function zettel-workspace--ws-system-available-p "workspace")
(declare-function zettel-workspace--ws-update-names-cache "workspace")
(declare-function zettel-workspace-frontend-kill-fn "frontends")
(declare-function zettel-workspace-frontend-open-fn "frontends")
(declare-function zettel-workspace-frontend-restart-fn "frontends")
(declare-function zettel-workspace-frontend-running-p-fn "frontends")
(declare-function zettel-workspace-frontend-show-fn "frontends")
(declare-function zettel-workspace-input-mode "input")
(declare-function zettel-workspace-spell-enable "spell" (ws))
(declare-function zettel-workspace-prompt-entries-enable "prompt-entries" (ws))
(declare-function zettel-workspace-window--delete-buffer-windows "window")
(declare-function zettel-workspace-window--delete-or-neutralize "window")
(declare-function zettel-workspace-window--delete-where "window")
(declare-function zettel-workspace-window-focus-input-when-panels-alone "window" (&optional frame))
(declare-function zettel-workspace-window--ensure-layout "window")
(declare-function zettel-workspace-window--panel-buffer "window")
(defvar zettel-workspace--global-log-scope)
(defvar zettel-workspace-frontend-webview-mode)
(declare-function zettel-workspace--ws-add-before-collapse-hook "workspace" (fn))
(declare-function zettel-workspace-window--panel-window "window")
(declare-function zettel-workspace-window--panels-restorable-p "window")
(declare-function zettel-workspace-window--restore-configuration "window" (config &optional ws))
(declare-function zettel-workspace-window--save-configuration "window" ())
(declare-function zettel-workspace-window--side-window-p "window")

;; Special variables owned by other sources in this module, declared here
;; so the byte-compiler binds and reads them dynamically rather than
;; lexically.
(defvar zettel-workspace--eager-open-in-progress)
(defvar zettel-workspace--frontend-buffer-re)
(defvar zettel-workspace--input-buffer-re)
(defvar zettel-workspace--kill-cause)

;; open-progress.el loads AFTER this file (it needs frontend.el's main-area
;; host resolution, which this file's layout helpers sit beside), so the
;; entry point's placeholder calls are declared rather than resolved at
;; compile time.
(declare-function zettel-workspace--open-progress-active-p "zettel-workspace-open-progress" (ws))
(declare-function zettel-workspace--open-progress-start "zettel-workspace-open-progress" (ws))
(declare-function zettel-workspace--open-progress-finish "zettel-workspace-open-progress" (ws))
(declare-function zettel-workspace--open-progress-fail "zettel-workspace-open-progress" (ws detail))
(declare-function zettel-workspace--preregistration-log-workspace-p "core" (ws))

(declare-function zettel-workspace-host-ref "host" (ws))
(declare-function zettel-workspace-host-conn "host" (ws))
(declare-function zettel-workspace-host-stream "host" (ws))
(declare-function zettel-workspace-host-subscribe "host" (conn ws ref))
(declare-function zettel-workspace-host--apply-naming "host" (ws))
(declare-function zettel-workspace-link-primary "daemon-link" ())
(declare-function zettel-workspace--force-tab-bar-redraw "status" ())
(declare-function zettel-workspace-roster-tab-order "roster" ())
(declare-function zettel-workspace-roster-drawn-tab-order "roster" ())

(defun zettel-workspace--foreign-perspective-p (ws)
  "Return non-nil when WS is a persp-mode perspective Zettel never touched.

persp-mode activates every perspective it restores at startup — including
ones left over from a prior session that Zettel already tore down (a
kill/merge whose bookkeeping never reached persp-mode's own saved
perspective list) — and fires `persp-activated-functions' for each one
exactly as it would for a live switch.

Such a WS is neither a pseudo perspective
(`zettel-workspace--pseudo-workspace-name-p',
persp-mode's own \"none\"/\"main\") nor a workspace Zettel has ever
registered (`zettel-workspace--ws-known-p' — live, tombstoned, or mid-creation
via `zettel-workspace--preregistration-log-workspace-p'): it is simply not ours.
Scheduling the switch machinery for it would feed its name into the
logging ladder with no sink to route to, ever — not a transient gap that
registration closes, but a name that will never own one — which is what
made `zettel-workspace--note-unroutable-log-workspace' warn once per stale
restored perspective at every boot.

A workspace genuinely missing its registration (the anomaly that warning
exists to shout about) is unaffected: this predicate is FALSE for it
whenever it is known or mid-creation, so its records still reach the
ladder unscreened from their own call sites."
  (and (stringp ws)
       (not (zettel-workspace--pseudo-workspace-name-p ws))
       (not (zettel-workspace--ws-known-p ws))
       (not (zettel-workspace--preregistration-log-workspace-p ws))))

(defcustom zettel-workspace-input-height-fraction 0.105882
  "Fraction of the frame's main area allocated to the input panel.

Read ONCE PER FRAME GEOMETRY by `zettel-workspace-window--input-height', which
turns it into a fixed line count every mount of every workspace on that
frame then reuses.  It is not re-applied to whatever window the mount
happens to split, which is what used to make one workspace's composer
taller than another's and one workspace's composer change height across
a remount."
  :type 'number
  :group 'zettel-workspace)

(defcustom zettel-workspace-input-height-line-offset 0
  "Lines added to the composer height `zettel-workspace-input-height-fraction'
yields.
Applied by `zettel-workspace-window--input-height' after the fraction is
rounded to lines.  The default is 0: the default fraction is the size
the owner had resized the composer to (owner ruling 2026-12-19), which
already includes every earlier line the offset used to take off.  The minimum
(`zettel-workspace-window--input-height-minimum') still holds."
  :type 'integer
  :group 'zettel-workspace)

(defcustom zettel-workspace-loading-placeholder-name " *agent-loading*"
  "Buffer name for the loading placeholder shown while the agent starts."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-sigkill-delay 0.5
  "Seconds to wait before sending SIGKILL to a lingering agent process."
  :type 'number
  :group 'zettel-workspace)

(defcustom zettel-workspace-autoselect-input-on-workspace-switch t
  "When non-nil, auto-select the agent input window on workspace switch.
If the input panel is visible after switching to a workspace, the input
window is selected so the user can start typing immediately."
  :type 'boolean
  :group 'zettel-workspace)

;;;; Panel visibility predicates

(defun zettel-workspace--ws-buffer-visible-p (key)
  "Return non-nil if the buffer stored at KEY in current workspace is visible."
  (let* ((buf (zettel-workspace--ws-get (zettel-workspace--ws-current-name) key))
         (result (and buf (buffer-live-p buf) (get-buffer-window buf))))
    (zettel-workspace--log-verbose
     '(:zettel-workspace-context "panel visibility can be checked outside a workspace")
     "ws-buffer-visible-p: key={key} result={result}" :key key :result (if result "visible" "hidden"))
    result))

(defun zettel-workspace--input-visible-p ()
  "Return t if input buffer for the current workspace is visible in a window."
  (zettel-workspace--ws-buffer-visible-p :input-buffer))

(defun zettel-workspace--view-visible-p ()
  "Return t when the current workspace's agent VIEW (the webview) is visible."
  (zettel-workspace--ws-buffer-visible-p :frontend-buffer))

(defun zettel-workspace--panels-visible-p ()
  "Return t if both the input panel and the agent view are visible.
While a gate hides the current workspace's input window
\(`zettel-workspace-input-hidden-p'), the view alone is the whole panel layout."
  (let ((result (and (or (zettel-workspace--input-visible-p)
                         (zettel-workspace-input-hidden-p (zettel-workspace--ws-current-name)))
                     (zettel-workspace--view-visible-p))))
    (zettel-workspace--log-verbose
     '(:zettel-workspace-context "panel visibility can be checked outside a workspace")
     "panels-visible-p: result={result}" :result (if result "visible" "hidden"))
    result))

(defun zettel-workspace--panels-any-visible-p ()
  "Return non-nil when EITHER the input panel or the agent view is visible.
`zettel-workspace--panels-visible-p' requires BOTH windows; the toggle's close
branch uses THIS so a single `SPC o c' closes whenever any panel is on
screen.  A both-visible close check let the input-only case (webview
window gone, or a no-ref open that showed only the composer) fall
through to a re-show branch, so the first press re-opened and only the
second closed — the two-press-to-close bug."
  (let ((result (or (zettel-workspace--input-visible-p)
                    (zettel-workspace--view-visible-p))))
    (zettel-workspace--log-verbose
     '(:zettel-workspace-context "panel visibility can be checked outside a workspace")
     "panels-any-visible-p: result={result}" :result (if result "visible" "hidden"))
    result))

;;;; Panel-open default and the explicit-close preference

(defun zettel-workspace--ws-panels-open-preferred-p (ws)
  "Return non-nil unless the user has EXPLICITLY closed WS's panels.
Panels default to OPEN: a workspace with no recorded panel-visibility
preference shows its panels when it becomes current / is switched to, so
the user never has to open them.  An explicit `SPC o c'/`SPC o C' close
records `:panels-closed-by-user'
\(`zettel-workspace--note-panels-closed-by-user'), and that preference is
honored until the panels are shown again
\(`zettel-workspace--note-panels-shown' clears it) so an explicit close is not
fought on the next switch.

This is the switch-restore gate in
`zettel-workspace--ensure-own-panels-on-persp-switch'.  It replaced the old
`:panels-were-visible' gate, whose nil value could not tell a
never-recorded workspace (which should default open) from one recorded
hidden."
  (not (zettel-workspace--ws-get ws :panels-closed-by-user)))

(defun zettel-workspace--note-panels-closed-by-user (ws)
  "Record that the user EXPLICITLY closed WS's panels.
Sets `:panels-closed-by-user' so `zettel-workspace--ws-panels-open-preferred-p'
stops treating WS as panels-open until the panels are shown again.  No-op
for a nil WS."
  (when ws
    (zettel-workspace--ws-put ws :panels-closed-by-user t)
    (zettel-workspace--log ws "note-panels-closed-by-user: ws={ws}" :ws ws)))

(defun zettel-workspace--note-panels-shown (ws)
  "Clear WS's explicit-close preference because its panels are being shown.
Restores the panels-open default so a later switch re-shows them
\(`zettel-workspace--ws-panels-open-preferred-p').  No-op when WS is nil or was
not marked closed, so it is cheap to call from every show path."
  (when (and ws (zettel-workspace--ws-get ws :panels-closed-by-user))
    (zettel-workspace--ws-put ws :panels-closed-by-user nil)
    (zettel-workspace--log ws "note-panels-shown: ws={ws} cleared explicit-close" :ws ws)))

;;;; Panel display and hide

;; `zettel-workspace--safe-buffer-name' now lives in window.el, the layer below
;; this one: the window helpers label buffers in their own records and
;; loading order makes window.el the only home both layers can share.

(defun zettel-workspace--close-buffer-window (buf)
  "Close windows displaying BUF in the selected frame.
Delegates to `zettel-workspace-window--delete-buffer-windows' with
`:all-frames nil' to preserve the historical selected-frame-only
scope.  If a panel buffer is torn out to another frame, this
function leaves that frame's window alone — by design, since the
caller is doing a per-frame teardown."
  (zettel-workspace-window--delete-buffer-windows buf :all-frames nil))

(defun zettel-workspace--close-buffer-windows (&rest bufs)
  "Close windows displaying any of BUFS."
  (zettel-workspace--log
   '(:zettel-workspace-context "panel cleanup can run outside a workspace")
   "close-buffer-windows {buffers}" :buffers (mapcar #'zettel-workspace--safe-buffer-name bufs))
  (dolist (buf bufs)
    (when (and buf (buffer-live-p buf))
      (zettel-workspace--close-buffer-window buf))))

(defun zettel-workspace--ensure-input-buffer (ws)
  "Return a live input buffer for WS, adopting or (re)creating one if needed.

The panel-show path builds the input window by `split-window'-ing the
window showing the agent view, so the new window transiently inherits
that view buffer until the input buffer is set into it.  If WS's
`:input-buffer' is dead or nil at that moment, `set-window-buffer'
errors and leaves the view buffer stranded in the adjacent window —
the duplicated-output corruption seen when switching to a freshly
generated workspace with a side window open.  Guaranteeing a live input
buffer here keeps that reassignment from ever failing.

Resolution order, loud rather than silent about a missing buffer:
- the recorded `:input-buffer' when it is still live;
- else the canonically-named `*agent-panel-input-WS*' buffer when a
  live one already exists (re-adopting it without re-running
  `zettel-workspace-input-mode', which would trip its already-initialized
guard);
- else a fresh buffer via `zettel-workspace--initialize-input-buffer'.

Whichever buffer is resolved, its `default-directory' is realigned to
WS's project root via `zettel-workspace--align-buffer-to-ws-dir' before it is
returned.  The input buffer inherits `default-directory' from whatever
buffer was current when it was created, so without this realignment
`SPC .' from the input window can open in a foreign repository.  Running
the alignment on every resolve — not only at creation — self-heals a
buffer that was created (or session-restored) against the wrong dir."
  (let ((buf (or (let ((buf (zettel-workspace--ws-get ws :input-buffer)))
                   (when (buffer-live-p buf)
                     (zettel-workspace--log ws "ensure-input-buffer: ws={ws} branch=recorded-live buffer={buffer}"
                                       :ws ws :buffer (buffer-name buf))
                     buf))
                 (let ((named (get-buffer (zettel-workspace--buffer-name "-input" ws))))
                   (when (buffer-live-p named)
                     (zettel-workspace--log ws "ensure-input-buffer: ws={ws} adopting live named buffer {named}"
                                       :ws ws :named (buffer-name named))
                     (zettel-workspace--ws-put ws :input-buffer named)
                     named))
                 (progn
                   (zettel-workspace--log ws "ensure-input-buffer: ws={ws} branch=recreate recorded={recorded} named={named}"
                                     :ws ws
                                     :recorded (zettel-workspace--safe-buffer-name (zettel-workspace--ws-get ws :input-buffer))
                                     :named (zettel-workspace--buffer-name "-input" ws))
                   (zettel-workspace--initialize-input-buffer ws)
                   (zettel-workspace--ws-get ws :input-buffer)))))
    (zettel-workspace--align-buffer-to-ws-dir buf ws)
    (zettel-workspace--log ws "ensure-input-buffer: ws={ws} complete buffer={buffer} project-dir={project_dir}"
                      :ws ws :buffer (zettel-workspace--safe-buffer-name buf)
                      :project_dir (zettel-workspace--ws-get ws :project-dir))
    buf))

(defun zettel-workspace--drain-pending-show-panels (ws)
  "Show WS's session if something armed the :pending-show-panels flag.
Clears the flag and shows the session through WS's frontend (the
webview).  The gui pre-creates a workspace's page WITHOUT displaying it
\(`zettel-workspace--gui-boot'), so this drain is where a gui workspace first
becomes visible.

WHO ARMS IT: `zettel-workspace-switch-to-project' for the workspace a
projectile switch is about to stand on -- which is how a workspace you
just created comes up showing itself -- through
`zettel-workspace--arm-landing-panels', which arms BEFORE the switch, so the
flag is set by the time the persp activation hook drains it.  A teardown
landing arms nothing (`zettel-workspace--land-before-teardown'): arrival
re-shows panels by default, and an explicit close in the landing
workspace is not overridden by some other workspace's teardown.  (The
old headless birth path armed it too; it went with
`zettel-workspace--frontend-boot-session', which no longer exists.)"
  (if (not (zettel-workspace--ws-get ws :pending-show-panels))
      ;; The no-op branch is the one a persp placeholder reaches (it owns no
      ;; pending flags), so its record is screened for routability.
      (zettel-workspace--log-verbose (zettel-workspace--ws-log-scope ws)
                                "drain-pending-show-panels: ws={ws} branch=no-pending no-op" :ws ws)
    (zettel-workspace--log ws "drain-pending-show-panels: ws={ws} branch=had-pending draining frontend={frontend}"
                      :ws ws :frontend (zettel-workspace--ws-frontend-name ws))
    (zettel-workspace--ws-put ws :pending-show-panels nil)
    (zettel-workspace--frontend-dispatch-show ws)))

(defun zettel-workspace--drain-pending-magit (ws)
  "Open `magit-status' for WS if it was created with `:pending-magit' set.
Reads the worktree path from `:project-dir', clears the flag, and removes
the Doom dashboard so magit is the sole main buffer in the new workspace.

When WS is also about to show its agent panels (`:pending-show-panels'
still set — this drain runs before that one in
`zettel-workspace--on-workspace-switch'), the magit buffer is created WITHOUT
a window (`save-window-excursion'): the panels open filling the frame
as the sole main-area display, so a magit window would only linger
beside the panels — the extra-windows-on-first-switch bug.  A
workspace with no pending panel show (the no-agent `SPC TAB n' path)
still displays magit as before."
  (if (zettel-workspace--ws-get ws :pending-magit)
      (let ((path (zettel-workspace--ws-get ws :project-dir))
            (windowless (and (zettel-workspace--ws-get ws :pending-show-panels) t)))
        (zettel-workspace--log ws "drain-pending-magit: ws={ws} branch=had-pending path={path} windowless={windowless} draining"
                          :ws ws :path path :windowless windowless)
        (zettel-workspace--ws-put ws :pending-magit nil)
        (if path
            (progn
              (if windowless
                  (save-window-excursion (zettel-workspace--magit-status-same-window path))
                (zettel-workspace--magit-status-same-window path))
              (zettel-workspace--remove-doom-dashboard))
          (zettel-workspace--log ws "drain-pending-magit: ws={ws} branch=missing-project-dir request-cleared=t"
                            :ws ws)))
    ;; See `--drain-pending-show-panels': the no-pending branch is the persp
    ;; placeholder's branch, so it is screened for routability.
    (zettel-workspace--log-verbose (zettel-workspace--ws-log-scope ws)
                              "drain-pending-magit: ws={ws} branch=no-pending no-op" :ws ws)))

(defun zettel-workspace--drain-pending-initial-buffers (ws)
  "Open configured initial buffers for WS if `:pending-initial-buffers' is set.
Reads the worktree path from `:project-dir' and clears the flag.  Deferred
from `finalize-worktree-workspace' so `find-file-noselect' runs while WS is
the current perspective, preventing the opened buffers from leaking into
the caller's workspace."
  (if (zettel-workspace--ws-get ws :pending-initial-buffers)
      (let ((path (zettel-workspace--ws-get ws :project-dir)))
        (zettel-workspace--log ws "drain-pending-initial-buffers: ws={ws} branch=had-pending path={path} draining" :ws ws :path path)
        (zettel-workspace--ws-put ws :pending-initial-buffers nil)
        (if path
            (zettel-workspace--open-initial-buffers ws path)
          (zettel-workspace--log ws "drain-pending-initial-buffers: ws={ws} branch=missing-project-dir request-cleared=t"
                            :ws ws)))
    ;; See `--drain-pending-show-panels': the no-pending branch is the persp
    ;; placeholder's branch, so it is screened for routability.
    (zettel-workspace--log-verbose (zettel-workspace--ws-log-scope ws)
                              "drain-pending-initial-buffers: ws={ws} branch=no-pending no-op" :ws ws)))

(defun zettel-workspace--input-enter-command-state ()
  "Put evil into normal (command) state in the just-selected input window.
Landing on a switch leaves the cursor in the composer ready for command
keys, not mid-insert: a switch is navigation, so the user arrives in
command state rather than typing.  No-op when evil is absent (batch
tests, or a non-evil session).  Only ever called after the input window
has been selected on a switch (`zettel-workspace--maybe-autoselect-input'), so
it never forces normal state in an unrelated buffer."
  (when (fboundp 'evil-normal-state)
    (evil-normal-state)))

(defun zettel-workspace--maybe-autoselect-input (ws)
  "Select the agent input window for WS if visible and autoselect is enabled.
Respects `zettel-workspace-autoselect-input-on-workspace-switch'.
Window lookup delegates to `zettel-workspace-window--panel-window'.
Selects nothing when a gate has hidden WS\='s input window
\(`zettel-workspace-input-hidden-p'): the webview's docked banner is the landing.

After selecting the input window, puts evil in NORMAL (command) state
via `zettel-workspace--input-enter-command-state' so a switch lands the cursor
in the composer ready for command keys rather than mid-insert.

WS reaches here straight off the persp activation path and off the
roster\='s follow, outside any log context, so it may be a persp-mode
placeholder or a workspace whose directory is gone, neither owning a log
sink; the records go through `zettel-workspace--ws-log-scope', which never
answers nil, and carry the name in their text too.

EVERY BRANCH RECORDS AT `info'.  This record is the only thing that says the
SWITCH is what moved the cursor into the composer -- the cursor's position
alone cannot, because a composer that was already selected looks identical.
On the debug rung it fell below the default durable threshold and never
reached a sink, so the landing was invisible afterwards."
  (let ((log-ws (zettel-workspace--ws-log-scope ws)))
    (cond
     ((not zettel-workspace-autoselect-input-on-workspace-switch)
      (zettel-workspace--info log-ws "maybe-autoselect-input: ws={ws} branch=disabled" :ws ws))
     ;; A GATE HIDES THE INPUT WINDOW, and then the docked banner in the
     ;; webview is where the user lands; the predicate is the gate's owner's.
     ((and (fboundp 'zettel-workspace-input-hidden-p) (zettel-workspace-input-hidden-p ws))
      (zettel-workspace--info log-ws "maybe-autoselect-input: ws={ws} branch=input-hidden" :ws ws))
     (t
      (if-let ((win (zettel-workspace-window--panel-window :input ws)))
          (progn
            (zettel-workspace--info log-ws "maybe-autoselect-input: ws={ws} branch=select input-win={input_win}" :ws ws :input_win win)
            (select-window win)
            (zettel-workspace--input-enter-command-state))
        (zettel-workspace--info log-ws "maybe-autoselect-input: ws={ws} branch=no-input-window" :ws ws))))))

(defun zettel-workspace--stale-panel-windows ()
  "Return a list of windows showing agent panel buffers from a different workspace.
Each element is a window whose buffer is a agent panel (webview or input) whose
workspace identifier (extracted from the buffer name) does not match the
currently active workspace.  Returns nil when all visible panels belong to the
current workspace or no panels are visible."
  (let* ((ws (zettel-workspace--ws-current-name))
         (sanitized (and ws (zettel-workspace--sanitize-ws-name ws))))
    (when sanitized
      (cl-loop for win in (window-list)
               for buf = (window-buffer win)
               for name = (buffer-name buf)
               for id = (zettel-workspace--extract-panel-id name)
               when (and id (not (string= id sanitized)))
               collect win))))

(defun zettel-workspace--stale-window-buffers (windows)
  "Return the unique live buffers displayed in WINDOWS.
Used to capture the foreign agent panel buffers occupying the stale
windows returned by `zettel-workspace--stale-panel-windows' BEFORE those
windows are deleted, so the buffers can be detached from the current
workspace's persp buffer list afterward.  Dead windows and nil buffers
are dropped."
  (delete-dups
   (delq nil
         (mapcar (lambda (w) (and (window-live-p w) (window-buffer w)))
                 windows))))

(defun zettel-workspace--detach-foreign-panel-buffers (ws buffers)
  "Detach foreign agent panel BUFFERS from WS's persp buffer list.
Each live buffer in BUFFERS is removed from the current workspace's
perspective via `zettel-workspace--ws-remove-buffer', so listing WS's buffers
no longer surfaces another workspace's agent panel.  The buffers are
NOT killed and remain attached to their home workspace.  No-op for nil
or dead buffers."
  (dolist (buf buffers)
    (when (buffer-live-p buf)
      (zettel-workspace--log ws "detach-foreign-panel-buffers: removing {buf} from ws={ws} buffer list"
                        :buf (buffer-name buf) :ws ws)
      (zettel-workspace--ws-remove-buffer buf))))

(defun zettel-workspace--safe-delete-window (win &optional fallback)
  "Delete WIN, or swap its buffer to FALLBACK when WIN cannot be deleted.
`delete-window' signals \"Attempt to delete sole window\" on a frame's
only deletable ordinary window (and would close the frame itself when
`window-deletable-p' reports `frame').  Unhandled inside the
`--on-workspace-switch' timer, that error aborts the rest of the switch
handler before `--reclaim-frame-fullscreen' runs, stranding the
previously selected workspace's lone agent output window on screen with
no input panel — the exact new-workspace bug this guards.  When
`window-deletable-p' does not report WIN as a deletable ordinary window
\(value `t'), this swaps WIN's buffer to FALLBACK (default
`doom-fallback-buffer') instead, so a stale foreign buffer is never left
displayed and the caller proceeds to reclaim the frame.  Un-dedicates
WIN and strips `no-delete-other-windows' first so a dedicated panel
window can be torn down.  No-op on a dead WIN.  Signals when WIN is
undeletable and no live fallback buffer exists, rather than silently
leaving the stale window in place.

The recipe itself lives in `zettel-workspace-window--delete-or-neutralize',
which is the one place Zettel answers \"what if this is the last
window\" — the close path's buffer-window sweep answers it identically
through the same helper.  This wrapper survives as the persp-switch
caller's name for it."
  (zettel-workspace-window--delete-or-neutralize
   win fallback (zettel-workspace--ws-current-log-name)))

(defun zettel-workspace--reclaim-frame-fullscreen (ws)
  "Take over the frame with WS's own agent panels (fullscreen).

Called after a workspace switch found the frame in a state that should be
replaced by WS's own panels, namely a *different* workspace's agent panel
windows were purged.

Reclaims through WS's own frontend: a live webview is re-displayed via
`zettel-workspace--frontend-dispatch-show' (the webview + input layout,
which clears the main area itself).

No-op when WS has no live webview to reclaim the frame with
\(`zettel-workspace-window--panels-restorable-p'), so the existing layout is
left as-is."
  (if (zettel-workspace-window--panels-restorable-p ws)
      (progn
        (zettel-workspace--log ws "reclaim-frame-fullscreen: showing gui view for ws={ws}" :ws ws)
        (zettel-workspace--frontend-dispatch-show ws))
    (zettel-workspace--log ws "reclaim-frame-fullscreen: no live view for ws={ws}, skipping" :ws ws)))

(defvar zettel-workspace--panels-restore-awaiting-view nil
  "Workspaces whose panel restore found no live view buffer to remount.
At startup the first workspace is activated before the pre-creation
drain has made its webview, so its restore can only decline
\(`no-live-view') -- and nothing used to run it again, leaving the
workspace the user first sees with no panels until they switched away and
back (owner report, 2026-09-29).  A workspace recorded here has its
restore run again by `zettel-workspace--panels-on-view-created' the moment its
view exists, if it is still the one the user stands on.")

(defun zettel-workspace--panels-note-restore-outcome (ws reason)
  "Record whether WS\='s panel restore, which decided REASON, awaits a view."
  (if (eq reason 'no-live-view)
      (cl-pushnew ws zettel-workspace--panels-restore-awaiting-view :test #'equal)
    (setq zettel-workspace--panels-restore-awaiting-view
          (delete ws zettel-workspace--panels-restore-awaiting-view))))

(defun zettel-workspace--panels-on-view-created (ws)
  "Run WS\='s restore that declined for want of a view, now that one exists.
Called when the pre-creation drain has made WS\='s view buffer.  The
restore runs only for a workspace that awaited one and is still the one
the user stands on; any other workspace restores on its next switch, which
now finds a live view."
  (when (member ws zettel-workspace--panels-restore-awaiting-view)
    (setq zettel-workspace--panels-restore-awaiting-view
          (delete ws zettel-workspace--panels-restore-awaiting-view))
    (if (equal ws (zettel-workspace--ws-current-name))
        (progn
          (zettel-workspace--info ws "elisp.panels.restore-on-view-created ws={ws}" :ws ws)
          (zettel-workspace--ensure-own-panels-on-persp-switch ws)
          (zettel-workspace--maybe-autoselect-input ws))
      (zettel-workspace--log ws "elisp.panels.restore-on-view-created: skipped ws={ws} reason=not-current" :ws ws))))

(defun zettel-workspace--panels-mount-awaited-view (ws)
  "Make WS\='s view for the switch to WS, and run the restore that awaited it.
The switch\='s panel restore declined for want of a view (`no-live-view');
the mount makes one when WS is entitled to it
\(`zettel-workspace--frontend-precreate-webview'), and the restore runs again on
it (`zettel-workspace--panels-on-view-created').  Every mount a switch owes goes
through here, so none can make the view without restoring its panels.

THE RESTORE RUNS AGAIN ONLY ON A VIEW MADE.  A refused mount (a workspace
owed no view, or not yet able to have one) leaves WS awaiting its view, for
the pre-creation drain to restore once it makes one: running the restore
again on no view would only decline and mount again, without end."
  (when (zettel-workspace--frontend-precreate-webview ws)
    (zettel-workspace--panels-on-view-created ws)))

(defvar zettel-workspace--switch-trigger nil
  "What triggered the newest perspective activation, captured AT the activation.
A plist: :command (`this-command' then, which a deferred pass can no longer
read) and :webview-window (the window showing a webview just before the
switch).  Read by the switch's webview presence record.")

(defun zettel-workspace--ensure-own-panels-on-persp-switch (ws)
  "Reconcile panel visibility with workspace ownership after a persp switch.

Closes any panel windows that belong to a *different* workspace —
persp-mode's `window-state-put' can leave stale panel windows when
the target workspace has no saved window config (first visit) or
when the saved config itself carried drifted panels from a prior
save.

When such foreign panels are found, also detaches their buffers from
THIS workspace's persp buffer list (via
`zettel-workspace--detach-foreign-panel-buffers') so listing this
workspace's buffers no longer surfaces another workspace's Claude
panel, and then takes over the frame with this workspace's own panels
in fullscreen (via `zettel-workspace--reclaim-frame-fullscreen').  The
foreign buffers are NOT killed and stay attached to their home
workspace.

After purging stale panels, shows this workspace's own panels unless the
user EXPLICITLY closed them: panels default to open, so a workspace with
no recorded panel-visibility preference shows itself on arrival
\(`zettel-workspace--ws-panels-open-preferred-p'), and only an explicit
`SPC o c'/`SPC o C' close keeps them hidden.

The preference is per-workspace rather than global because each
workspace has its own panel buffers.

WS arrives from the persp activation path, so it can be persp-mode's own
\"main\" or \"none\" — a perspective whose stale panels must still be purged
but which owns no log sink.  The reconciliation therefore uses the
unscreened WS while every record uses `zettel-workspace--ws-log-scope'."
  (let* ((stale (zettel-workspace--stale-panel-windows))
         (foreign-bufs (zettel-workspace--stale-window-buffers stale))
         (log-ws (zettel-workspace--ws-log-scope ws)))
    (zettel-workspace--log log-ws "ensure-own-panels: ws={ws} stale={stale} panels-visible={panels_visible} windows={windows}"
                      :ws ws :stale (length stale)
                      :panels_visible (zettel-workspace--panels-visible-p) :windows (length (window-list)))
    (when stale
      (zettel-workspace--log log-ws "ensure-own-panels: ws={ws} closing {stale_count} stale panel windows: {windows}"
                        :ws ws :stale_count (length stale)
                        :windows (prin1-to-string (mapcar (lambda (w) (buffer-name (window-buffer w))) stale)))
      (dolist (win stale)
        ;; Sole-window-safe deletion: a stale window that is the frame's
        ;; only window cannot be `delete-window'-ed (it signals "Attempt to
        ;; delete sole window").  Left unguarded that error aborts this
        ;; timer-driven handler before the `--reclaim-frame-fullscreen' below
        ;; runs, leaving the previously selected workspace's lone output
        ;; window stranded with no input panel — the new-workspace bug.
        (zettel-workspace--safe-delete-window win))
      ;; Detach the foreign panel buffers from THIS workspace's persp
      ;; buffer list AFTER their windows are gone, so listing this
      ;; workspace's buffers no longer surfaces another workspace's
      ;; agent panel.  The buffers stay alive in their home workspace.
      (zettel-workspace--detach-foreign-panel-buffers ws foreign-bufs))
    ;; Panels default to OPEN: unless the user EXPLICITLY closed this
    ;; workspace's panels, show them when they are not visible now (persp
    ;; dropped them, we just purged stale ones, or the workspace has never
    ;; been stood in and has no saved configuration).  A workspace with no
    ;; recorded preference is treated as panels-open, so it shows itself on
    ;; switch/startup without the user having to open it
    ;; (`zettel-workspace--ws-panels-open-preferred-p'); an explicit close is
    ;; honored and not fought.  The re-show dispatches through WS's own
    ;; frontend, which lays out the webview and input panel together from
    ;; scratch, so there is no separate half-shown repair to make.
    ;;
    ;; The decision is recorded at INFO, whichever way it goes: which
    ;; panels an arrival puts on the frame is the user-visible outcome of
    ;; every switch and every teardown landing, and an invisible decision
    ;; is a logging defect.
    (let ((reason
           (cond ((not (zettel-workspace--ws-panels-open-preferred-p ws)) 'closed-by-user)
                 ((zettel-workspace--panels-visible-p) 'already-visible)
                 ;; Eligibility is a live VIEW buffer only: the mount
                 ;; recreates a dead/nil input buffer itself
                 ;; (`zettel-workspace--ensure-input-buffer').
                 ((not (zettel-workspace-window--panels-restorable-p ws)) 'no-live-view)
                 (t 'default-open-now-missing))))
      (zettel-workspace--info log-ws "elisp.panels.restore-decision: ws={ws} decision={decision} reason={reason}"
                        :ws ws :decision (if (eq reason 'default-open-now-missing) "re-show" "no-show")
                        :reason reason)
      ;; THE WEBVIEW'S PRESENCE ON THIS SWITCH, at INFO: whether the view
      ;; buffer is shown, at what size, and whether its xwidget view is the
      ;; SAME one as at the last switch or a fresh one (a fresh WKWebView
      ;; attachment paints from blank).  THIS-COMMAND tells a keyboard
      ;; switch from one the sidebar drove.
      ;; The view itself is only created by the redisplay that follows, so
      ;; its identity is read on the next idle turn, after that redisplay.
      ;; ONLY A WORKSPACE WITH A LIVE WEBVIEW is recorded: persp-mode's
      ;; placeholders ("main", "none") own none.  The record runs outside the
      ;; activation's log context, so it carries its own scope (LOG-WS, never
      ;; nil: `zettel-workspace--ws-log-scope').
      (let ((view-buffer (zettel-workspace-window--panel-buffer :view ws))
            (trigger zettel-workspace--switch-trigger))
        (when (buffer-live-p view-buffer)
          (run-with-idle-timer
           0 nil
           (lambda ()
             (let ((presence (zettel-workspace-frontend--view-presence ws view-buffer)))
               (zettel-workspace--info log-ws
                                 "elisp.panels.webview-on-switch: ws={ws} command={command} from-window={from_window} window={window} windows={windows} size={size}x{height} xwidgets={xwidgets} view={view} selected={selected}"
                                 :ws ws :command (prin1-to-string (plist-get trigger :command))
                                 :from_window (prin1-to-string (plist-get trigger :webview-window))
                                 :window (prin1-to-string (plist-get presence :window))
                                 :windows (plist-get presence :windows)
                                 :size (plist-get presence :width) :height (plist-get presence :height)
                                 :xwidgets (plist-get presence :xwidgets)
                                 :view (plist-get presence :view)
                                 :selected (plist-get presence :selected)))))))
      (zettel-workspace--panels-note-restore-outcome ws reason)
      (when (eq reason 'default-open-now-missing)
        (zettel-workspace--frontend-dispatch-show ws))
      ;; A WORKSPACE THE USER SWITCHED TO WITH NO VIEW HAS ITS VIEW MADE NOW,
      ;; whatever left it without one: the user is looking at it, and its
      ;; panels are owed by this switch, not by a later pass.  One not yet
      ;; reached by the staggered pre-creation pass has none.  An
      ;; unloaded page never reaches here: it keeps its slot (page-unload.el),
      ;; and showing the slot puts its page back.  The mount's one
      ;; eligibility answer still refuses what is owed no view.  A persp
      ;; PLACEHOLDER ("main", "none") is no registered workspace and owns no
      ;; view, so only a live workspace is mounted.
      (when (and (eq reason 'no-live-view) (zettel-workspace--ws-live-p ws))
        (zettel-workspace--info log-ws "elisp.panels.mount-on-switch ws={ws} withheld={withheld}"
                          :ws ws :withheld (and (fboundp 'zettel-workspace-open-tabs-backlogged-p)
                                  (zettel-workspace-open-tabs-backlogged-p ws)
                                  t))
        (zettel-workspace--panels-mount-awaited-view ws)))
    ;; Take over the frame with THIS workspace's own panels in fullscreen —
    ;; replacing every visible window with the input+view panels — when a
    ;; foreign workspace's panels were just purged.
    (when stale
      (zettel-workspace--log log-ws "ensure-own-panels: ws={ws} reclaiming frame stale={stale}" :ws ws :stale (and stale t))
      (zettel-workspace--reclaim-frame-fullscreen ws))))

(defun zettel-workspace--on-workspace-switch (&optional ws)
  "Handle workspace switch: update all workspace states and reconcile panels.
WS is the workspace name to operate on; when nil, falls back to
`(zettel-workspace--ws-current-name)' at call time.  Callers from
`--after-persp-activated' pass the ws captured at hook-fire time, and
only the pass of the NEWEST activation reaches here
(`zettel-workspace--run-switch-activation'), so WS is always the workspace the
user is standing in.

Also opens panels for workspaces that were created with a preemptive
prompt, and auto-selects the input window if visible.

The webview is left ALONE: it is bound to its buffer for life and draws
whatever the daemon's own pushes say, so there is nothing for the switch
to tell it.

never causes a silent decay.

WS is whatever perspective persp-mode activated, which includes its own
\"none\" and Doom's initial \"main\".  Those are not Zettel workspaces and
own no durable log sink, so every record this path emits is scoped through
`zettel-workspace--ws-log-scope' and carries the name in its message text.  A
real
workspace keeps its attribution — the screen only demotes names that could
not be routed at all.
"
  (let* ((ws (or ws (zettel-workspace--ws-current-name)))
         (routable (zettel-workspace--ws-log-name ws))
         (scope (zettel-workspace--ws-log-scope ws)))
    (zettel-workspace--with-log-context
     scope nil
     (lambda ()
       (zettel-workspace--log-verbose scope "workspace-switch ws={ws}" :ws ws)
       ;; Purge stale panel windows from other workspaces and restore own
       ;; panels if they were visible before this workspace was deactivated.
       ;; Must run BEFORE autoselect so it sees the correct panel windows.
       (zettel-workspace--ensure-own-panels-on-persp-switch ws)
       ;; Repaint: the switch changed which tab is SELECTED, and selection is
       ;; the one part of a tab's appearance the roster does not carry.  There
       ;; is nothing to refresh beyond that — every workspace's state arrived on
       ;; the roster stream.
       (zettel-workspace--force-tab-bar-redraw)
       (zettel-workspace--drain-pending-magit ws)
       (zettel-workspace--drain-pending-initial-buffers ws)
       (zettel-workspace--drain-pending-show-panels ws)
       (zettel-workspace--maybe-autoselect-input ws)
       ;; The workspace is SELECTED: SelectWorkspace is Emacs's own second
       ;; and last contribution to the roster, and host.el sends it from the
       ;; perspective-activated hook.  Nothing else about the switch reaches
       ;; the daemon, and nothing about it is asked of the page.
       ;; THE FULLY-LOADED LATCH IS GONE with the session events that armed
       ;; its other half: readiness is the daemon's, and a workspace's state
       ;; arrives on the roster rather than being latched together here out of
       ;; two local observations.
       ;; The workspace switched TO flashes its tab-bar entry.  A placeholder
       ;; perspective has no tab-bar entry to flash.
       (when routable
         (zettel-workspace-status-flash-switched-tab ws))
       (when ws
         ;; Scoped through `--ws-log-scope' like every other record on this
         ;; path: persp-mode hands it its own placeholders too, and those own
         ;; no durable sink to route a workspace-attributed record to.
         (zettel-workspace--info scope "elisp.panels.switch: complete ws={ws}" :ws ws))))))

;; Save window state for current workspace before switching away,
;; so the panel-visibility paint can inspect the saved config.

(defun zettel-workspace--save-target-window-p (w)
  "Return non-nil when W is a safe selected-window for persp save.

\"Safe\" means a later `switch-to-buffer' (e.g. Doom's `+workspace/kill'
fallback path) can repurpose the window in-place rather than splitting
a new one.  Excludes agent panel buffers, side windows, dedicated
windows, and the minibuffer."
  (and (window-live-p w)
       (not (window-minibuffer-p w))
       (not (window-parameter w 'window-side))
       (not (window-dedicated-p w))
       (not (zettel-workspace--agent-panel-buffer-p (window-buffer w)))))

(defun zettel-workspace--redirect-from-agent-before-save ()
  "Select a redirect-safe window before persp saves window state.

Redirects when the selected window is unsuitable as a future
`switch-to-buffer' target: a agent panel buffer, a side window, or a
dedicated window.  Persp saves the selected
window into the workspace's restored layout; if that window is a
side/dedicated/panel window, Doom's `+workspace/kill' fallback
`(switch-to-buffer (doom-fallback-buffer))' cannot repurpose it and
instead splits a new window showing the doom splash buffer.

Picks the first window that satisfies `zettel-workspace--save-target-window-p'.
No-op when no safe target exists (fullscreen-agent or a
side-window-only frame)."
  (let ((sel (selected-window)))
    (when (or (zettel-workspace--agent-panel-buffer-p (window-buffer sel))
              (window-parameter sel 'window-side)
              (window-dedicated-p sel))
      (when-let ((target (cl-find-if
                          #'zettel-workspace--save-target-window-p
                          (window-list))))
        (select-window target)))))

;; `zettel-workspace--clear-done-ack-on-switch-away' is gone: there is no dwell
;; countdown left to restart, because there is no decay left to pace.

(defun zettel-workspace--before-persp-deactivate (&rest _)
  "Prepare the departing frame for persp-mode's own snapshot.
Redirects away from agent buffers, so the window persp-mode saves as
selected is one a later `switch-to-buffer' can reuse.  Also records
`:panels-were-visible' so `--ensure-own-panels-on-persp-switch' can
restore the correct workspace's panels after activation.

IT TAKES NO SNAPSHOT ITSELF.  persp-mode's own deactivation
\(`persp--deactivate') runs `persp-before-deactivate-functions' and then
calls `persp-frame-save-state' on the departing frame, so the redirect
made here is already in the snapshot it takes.  This hook used to call
`persp-frame-save-state' as well, which snapshotted the departing frame
TWICE per switch -- the first copy overwritten by the second a moment
later, at the cost of a full window-state serialization on every
`s-{' and `s-}'.
Logs `persp-names-cache' so cache mutations across persp lifecycle
events (kill, switch, add) are traceable.

This hook fires for EVERY perspective, including persp-mode's own
placeholders (`persp-nil-name' \"none\", Doom's initial \"main\"), so the
bookkeeping uses the unscreened name while the log lines use
`zettel-workspace--ws-current-log-name': a placeholder owns no durable sink, and
its deactivation is a genuinely global-scope event."
  (let* ((ws (zettel-workspace--ws-current-name))
         (log-ws (zettel-workspace--ws-current-log-name))
         (scope (zettel-workspace--ws-log-scope ws)))
    (zettel-workspace--with-log-context
     scope nil
     (lambda ()
       (zettel-workspace--log log-ws "before-persp-deactivate: entry ws={ws} cache={cache}"
                         :ws ws :cache (prin1-to-string (or (zettel-workspace--ws-names-cache) "(unbound)")))
       ;; Record whether panels are visible BEFORE redirecting/saving so
       ;; the activated hook can restore them if persp-mode drops them.
       (zettel-workspace--ws-put ws :panels-were-visible (zettel-workspace--panels-visible-p))
       (zettel-workspace--redirect-from-agent-before-save)))))

;; THE WEBVIEW'S WINDOW SURVIVES A SWITCH.  An xwidget view belongs to one
;; (xwidget, window) pair, and on macOS a model has exactly one view
;; (Emacs 30 src/xwidget.c `x_draw_xwidget_glyph_string'): drawing a webview
;; in a window with no view for it deletes the model's hidden view and makes
;; a new one, whose `nsxwidget_init_view' adds the WKWebView's NSView to the
;; frame again (src/nsxwidget.m) -- and WebKit answers that re-attach with a
;; SYNCHRONOUS wait on the page's web-content process, 15-100 ms of a frozen
;; frame per switch (lead's `sample' of the main thread, 2026-10-08).  A view
;; in a window that survives is only moved off-screen when its buffer leaves
;; the window and back when it returns (`nsxwidget_hide_view' /
;; `nsxwidget_show_view', no re-attach).
;;
;; persp-mode's restore (`persp-restore-window-conf') collapses the frame to
;; the SELECTED window (`persp-delete-other-windows') and puts the target's
;; first window -- the webview, in the panel layout -- into it, splitting the
;; rest off as new windows.  The selected window at a switch is the composer,
;; so every switch put the webview into the window that had been the
;; composer, a window with no view for it: a fresh view every switch.
;; Selecting the webview's window before the collapse keeps ONE window
;; hosting every workspace's webview, so each page keeps its view.

(defun zettel-workspace--frame-webview-window ()
  "Return the selected frame's main-area window showing a Zettel webview.
Nil when no live, non-side window shows a buffer in
`zettel-workspace-frontend-webview-mode'.  The side check reads the window
parameter directly: this runs inside persp-mode's restore, where the
current perspective may be a placeholder that owns no log sink."
  (seq-find (lambda (win)
              (and (not (window-parameter win 'window-side))
                   (buffer-local-value 'zettel-workspace-frontend-webview-mode
                                       (window-buffer win))))
            (window-list nil 'no-minibuf)))

(defun zettel-workspace--keep-webview-window-through-restore (&rest _)
  "Select the frame's webview window so persp-mode's restore keeps it.
Runs just before `persp-delete-other-windows'
\(`zettel-workspace--ws-add-before-collapse-hook'), which keeps the selected
window and deletes the rest; the restored configuration's first window is
then put into the kept one, and the restore selects the window its
configuration saved as selected, so this selection never outlives the
restore.  No-op when the frame shows no webview or its window is already
selected.  THIS IS AN OPTIMIZATION: it spares each switch the WebKit
re-attach described above."
  (let ((win (zettel-workspace--frame-webview-window))
        (scope (zettel-workspace--ws-log-scope (zettel-workspace--ws-current-name))))
    (cond
     ((null win)
      (zettel-workspace--log scope "elisp.panels.restore-keeps-webview-window: none on the frame"))
     ((eq win (selected-window))
      (zettel-workspace--log scope "elisp.panels.restore-keeps-webview-window: window={window} already selected" :window (prin1-to-string win)))
     (t
      (zettel-workspace--log scope "elisp.panels.restore-keeps-webview-window: window={window} selected over={over}"
                       :window (prin1-to-string win) :over (prin1-to-string (selected-window)))
      (select-window win 'norecord)))))

(when (modulep! :ui workspaces)
  (zettel-workspace--ws-add-before-collapse-hook #'zettel-workspace--keep-webview-window-through-restore))

(defvar zettel-workspace--switch-activation-generation 0
  "The generation of the newest perspective activation.
Every real activation (`zettel-workspace--after-persp-activated', outside an
eager-open) takes the next generation, and the deferred switch pass it
schedules carries the generation it was scheduled under.  Only the pass
carrying the CURRENT generation may run
\(`zettel-workspace--run-switch-activation'); every older one is superseded and
does nothing.

THIS IS WHAT MAKES A STALE ACTIVATION UNREPRESENTABLE.  The pass is
deferred to a zero-delay timer, and under CPU load several switches
\(`s-{' `s-}' held down, a roster-driven switch landing beside a chord)
can activate before any of their timers fire.  Each pass used to run for
the workspace captured when ITS activation fired, so the older ones
repainted and focused a workspace the user had already left -- the
frame flashed back to it, or stayed there.  A generation the newest
activation has moved past names a switch nobody is standing in.")

(defvar zettel-workspace--switch-activation-timer nil
  "The pending deferred switch pass, or nil.
Cancelled when a newer activation supersedes it, so the timer list holds
at most one pass; the generation check is what guarantees a superseded
pass does nothing even if it was already dequeued to run.")

(defvar zettel-workspace--switch-activation-scheduled-at nil
  "When the newest switch pass was scheduled (`float-time'), or nil.
The pass runs on a zero-delay timer, so everything between scheduling and
running is the command loop's own work after the switch: its post-command
hooks and its redisplay.  The pass records that wait (`waited-ms'), which
is otherwise a silent gap in every switch's records.")

(defun zettel-workspace--schedule-switch-activation (ws)
  "Supersede every pending switch pass and schedule WS\='s under a new generation.
Returns the generation WS\='s pass carries."
  (let ((generation (setq zettel-workspace--switch-activation-generation
                          (1+ zettel-workspace--switch-activation-generation))))
    (when (timerp zettel-workspace--switch-activation-timer)
      (cancel-timer zettel-workspace--switch-activation-timer))
    (setq zettel-workspace--switch-activation-scheduled-at (float-time))
    (setq zettel-workspace--switch-activation-timer
          (run-at-time 0 nil #'zettel-workspace--run-switch-activation ws generation))
    (zettel-workspace--log-verbose (zettel-workspace--ws-log-scope ws)
                             "elisp.panels.switch-activation-scheduled ws={ws} generation={generation}"
                             :ws ws :generation generation)
    generation))

(defun zettel-workspace--supersede-switch-activation (ws)
  "Supersede every pending switch pass without scheduling one, for WS.
An activation that schedules no pass of its own (a foreign perspective)
still moves the user off whichever workspace the pending pass is for, so
that pass must not run either."
  (setq zettel-workspace--switch-activation-generation
        (1+ zettel-workspace--switch-activation-generation))
  (when (timerp zettel-workspace--switch-activation-timer)
    (cancel-timer zettel-workspace--switch-activation-timer)
    (setq zettel-workspace--switch-activation-timer nil))
  (zettel-workspace--log-verbose '(:zettel-workspace-central "a foreign perspective has no agent workspace")
                           "elisp.panels.switch-activation-superseded-by-foreign ws={ws} generation={generation}"
                           :ws ws :generation zettel-workspace--switch-activation-generation))

(defun zettel-workspace--run-switch-activation (ws generation)
  "Run WS\='s deferred switch pass if GENERATION is still the newest.
A pass whose GENERATION a later activation has moved past is
superseded: it records that at INFO and does nothing else, because the
user is no longer standing in WS.  The pass that runs records the
generation that won at INFO, so a switch read back from the log says
which activation it was."
  (let ((log-ws (zettel-workspace--ws-log-scope ws))
        (newest zettel-workspace--switch-activation-generation))
    (if (/= generation newest)
        (zettel-workspace--info log-ws
                          "elisp.panels.switch-activation-superseded ws={ws} generation={generation} newest={newest}"
                          :ws ws :generation generation :newest newest)
      (setq zettel-workspace--switch-activation-timer nil)
      (zettel-workspace--info log-ws "elisp.panels.switch-activation-won ws={ws} generation={generation} waited-ms={waited_ms}"
                        :ws ws :generation generation
                        :waited_ms (if zettel-workspace--switch-activation-scheduled-at
                            (round (* 1000 (- (float-time) zettel-workspace--switch-activation-scheduled-at)))
                          "unknown"))
      (zettel-workspace--call-recording-error
       log-ws "elisp.panels.switch-activation"
       (lambda () (zettel-workspace--on-workspace-switch ws))))))

(defun zettel-workspace--capture-switch-trigger ()
  "Record `zettel-workspace--switch-trigger' for the activation happening now."
  (setq zettel-workspace--switch-trigger
        (list :command this-command
              :webview-window
              (cl-find-if (lambda (w)
                            (string-prefix-p "*agent-frontend-"
                                             (buffer-name (window-buffer w))))
                          (window-list nil 'no-minibuf)))))

(defun zettel-workspace--after-persp-activated (&rest _)
  "Handle perspective activation by scheduling a workspace switch.
Captures `(zettel-workspace--ws-current-name)' at hook-fire time and passes it
to the deferred `--on-workspace-switch' so the call operates on the
workspace that just activated, under a new generation
\(`zettel-workspace--switch-activation-generation') so that only the NEWEST
activation's pass ever runs: a pass scheduled by an activation the user
has since switched away from is superseded and does nothing.

Logs `persp-names-cache' so cache mutations across persp lifecycle
events (kill, switch, add) are traceable."
  (zettel-workspace--capture-switch-trigger)
  (zettel-workspace--log '(:zettel-workspace-context "perspective activation can name no agent workspace")
                   "after-persp-activated: entry cache={cache}"
                    :cache (prin1-to-string (or (zettel-workspace--ws-names-cache) "(unbound)")))
  ;; Suppressed during `zettel-workspace--eager-open-panels': its transient
  ;; switch-in/build/switch-back would otherwise schedule a deferred
  ;; `--on-workspace-switch' for the background workspace that fires after
  ;; focus has returned to the caller and reclaims the caller's frame with
  ;; the background workspace's panels (the eviction bug `--gui-boot' documents).
  (cond
   (zettel-workspace--eager-open-in-progress
    (zettel-workspace--log '(:zettel-workspace-context "perspective activation can name no agent workspace")
                      "after-persp-activated: suppressed (eager-open in progress)"))
   ((zettel-workspace--foreign-perspective-p (zettel-workspace--ws-current-name))
    ;; A perspective persp-mode activated that Zettel never registered —
    ;; typically a stale leftover from a prior session's saved perspective
    ;; list.  Scheduling `--on-workspace-switch' for it would feed its name
    ;; into the logging ladder with no sink it will ever own; see
    ;; `zettel-workspace--foreign-perspective-p'.
    (zettel-workspace--log-verbose '(:zettel-workspace-central "a foreign perspective has no agent workspace") "after-persp-activated: skipped foreign perspective ws={ws}"
                              :ws (zettel-workspace--ws-current-name))
    (zettel-workspace--supersede-switch-activation (zettel-workspace--ws-current-name)))
   (t
    (zettel-workspace--gate-layout-before-redisplay (zettel-workspace--ws-current-name))
    (zettel-workspace--schedule-switch-activation (zettel-workspace--ws-current-name)))))

(defun zettel-workspace--gate-layout-before-redisplay (ws)
  "Lay WS out for its standing gate now, before the switch's first redisplay.
persp-mode restores WS\='s saved window layout as it activates it, and a
layout saved before the gate stood up still holds the input window, which
the gate hides (`zettel-workspace-input-hidden-p').  Left to the deferred switch
pass, that input window was on screen for the redisplay between the two:
a flash of the composer under the gate's docked banner, visible once a
switch took a frame (owner, 2026-10-16).  The repair is the layout
reconciler's own (`zettel-workspace-window--ensure-layout'), run here so the
first redisplay already shows the gate's layout; the deferred pass then
finds it complete.  Answers non-nil when it laid WS out."
  (when (and ws (zettel-workspace-input-hidden-p ws)
             (window-live-p (zettel-workspace-window--panel-window :input ws)))
    (zettel-workspace--info ws "elisp.panels.gate-layout-before-redisplay ws={ws}" :ws ws)
    (zettel-workspace-window--ensure-layout)))

(when (modulep! :ui workspaces)
  (zettel-workspace--ws-add-before-deactivate-hook #'zettel-workspace--before-persp-deactivate)
  (zettel-workspace--ws-add-activated-hook #'zettel-workspace--after-persp-activated))

(defun zettel-workspace--hide-panels ()
  "Hide both agent panels without killing buffers."
  (let* ((ws (zettel-workspace--ws-current-name))
         (input-buf (zettel-workspace--ws-get ws :input-buffer))
         (frontend-buf (zettel-workspace--ws-get ws :frontend-buffer)))
    (zettel-workspace--log ws "hide-panels: ws={ws} input={input} frontend={frontend}"
                      :ws ws :input (zettel-workspace--safe-buffer-name input-buf)
                      :frontend (zettel-workspace--safe-buffer-name frontend-buf))
    (zettel-workspace--close-buffer-windows input-buf frontend-buf)))

(defun zettel-workspace--close-view (ws direct-teardown)
  "Put WS's view away as part of a close, dispatching through its frontend.

A workspace with a resolvable gui frontend closes its WEBVIEW through the
registry's hide capability.  A nil WS — which has no frontend to resolve
at all — runs DIRECT-TEARDOWN, a thunk, instead.

The thunk parameter is what gives a resolvable-frontend workspace the
close BOOKKEEPING every frontend shares (see the caller,
`zettel-workspace--on-simple-close'), while still
leaving a ws-less close somewhere safe to land rather than erroring on
a frontend that cannot be resolved."
  (if (and ws (zettel-workspace--ws-gui-frontend-p ws))
      (progn
        (zettel-workspace--log ws "close-view: ws={ws} branch=frontend-dispatch" :ws ws)
        (zettel-workspace--frontend-dispatch-hide ws))
    (zettel-workspace--log ws "close-view: ws={ws} branch=direct-teardown" :ws ws)
    (funcall direct-teardown)))

(defun zettel-workspace--on-simple-close (&optional ws)
  "Bookkeep + hide the view; the tab order is the daemon's and is untouched.
Writes no state on WS (its lifecycle is the roster's, and an
in-flight :thinking / :permission survives the close), then puts the view
away through WS's own frontend.  THE ONE CLOSE OF THE PANELS: `SPC o c',
`SPC o C' (which then kills the session) and `zettel-workspace-send-and-hide'
all put the view away through here.  No close reorders the tabs: only the
daemon orders them (`SPC TAB p', `SPC TAB P', the sidebar's drag).

The teardown is frontend-dispatched rather than hard-wired to a single
mechanism, so a gui workspace closes its actual view AND records that it
did."
  (let ((ws (or ws (zettel-workspace--ws-current-name))))
    (zettel-workspace--log ws "on-simple-close: CALLED this-command={this_command} last-command={last_command}"
                      :this_command this-command :last_command last-command)
    (when ws
      ;; NO LIFECYCLE STATE IS WRITTEN.  Panel visibility is a LOCAL
      ;; presentation fact, and it reaches the tab through the bracket-only
      ;; paint that reads the live window layout; the workspace's lifecycle
      ;; is the roster's and closing a panel says nothing about it.
      ;;
      ;; The ONE local preference this records: an EXPLICIT close, so the
      ;; panels-open default (`zettel-workspace--ws-panels-open-preferred-p') does
      ;; not fight the user by re-showing panels they just dismissed on the
      ;; next switch.
      (zettel-workspace--note-panels-closed-by-user ws)
      (zettel-workspace--log ws "elisp.panels.simple-close: ws={ws} panels=hidden" :ws ws))
    (zettel-workspace--close-view ws (lambda ()
                                  (zettel-workspace--restore-fullscreen-config ws)
                                  (zettel-workspace--hide-panels)))))

;;;; Window synchronization

;; Reap orphaned panels drifted in from OTHER workspaces; the current
;; workspace's own half-missing pair is instead healed by the
;; window-change reconciler (`zettel-workspace-window--ensure-layout').
(defun zettel-workspace--extract-panel-id (name)
  "Extract the workspace identifier from a agent panel buffer NAME.
Returns the identifier string, or nil if NAME is not a agent panel buffer.
Matches either the input buffer (*agent-panel-input-WS*) or the
frontend webview buffer (*agent-frontend-WS*) — the two buffers a
workspace has."
  (cond
   ((string-match-p zettel-workspace--input-buffer-re name)
    ;; The identity segment ends at the space that introduces the optional
    ;; display title, or at the closing star when there is no title.
    (let* ((body (substring name (length "*agent-panel-input-")
                            (- (length name) (length "*"))))
           (space (string-search " " body)))
      (if space (substring body 0 space) body)))
   ((string-match-p zettel-workspace--frontend-buffer-re name)
    (substring name (length "*agent-frontend-") (- (length name) (length "*"))))))

(defun zettel-workspace--input-buffer-name-for-id (id)
  "Return the name of the live input buffer whose identity segment is ID.
The input buffer's name carries an optional display title, so it cannot
be reconstructed from ID alone; the live buffers are the only place the
current title is written down.  Answers nil when no such buffer lives."
  (seq-some (lambda (buf)
              (let ((name (buffer-name buf)))
                (and name
                     (string-match-p zettel-workspace--input-buffer-re name)
                     (equal (zettel-workspace--extract-panel-id name) id)
                     name)))
            (buffer-list)))

(defun zettel-workspace--partner-buffer-name (name id)
  "Return the partner buffer name for agent panel NAME with identifier ID.
For the input buffer, the partner is the frontend webview buffer, and
vice versa."
  (if (string-match-p zettel-workspace--input-buffer-re name)
      (format "*agent-frontend-%s*" id)
    ;; The partner input buffer may carry a display title, so its name is
    ;; READ off the live buffer rather than rebuilt; the canonical name is
    ;; the answer only while no such buffer lives, which is exactly the
    ;; case the orphan check is about.
    (or (zettel-workspace--input-buffer-name-for-id id)
        (format "*agent-panel-input-%s*" id))))

(defun zettel-workspace--orphaned-panel-p (name)
  "Return non-nil if NAME is a agent panel buffer whose partner is not visible.
Ignores single-window frames.  Input buffers are not orphaned while the
loading placeholder exists, nor while the workspace's frontend WEBVIEW is
visible — the input panel's live partner is the webview."
  (when-let ((id (zettel-workspace--extract-panel-id name)))
    (let* ((is-input (string-match-p zettel-workspace--input-buffer-re name))
           (partner (zettel-workspace--partner-buffer-name name id))
           (one-window (one-window-p))
           (partner-window (get-buffer-window partner))
           (loading (and is-input (get-buffer zettel-workspace-loading-placeholder-name)))
           (webview-window (and is-input
                                (get-buffer-window
                                 (zettel-workspace--frontend-webview-buffer-name id))))
           (result (and (not one-window)
                        (not partner-window)
                        ;; Input panels are not orphaned while loading placeholder is live
                        (or (not is-input)
                            (and (not loading)
                                 (not webview-window))))))
      (zettel-workspace--log-verbose '(:zettel-workspace-context "panel restoration can run outside a workspace")
                                "orphaned-panel-p: name={name} id={id} input={input} partner={partner} one-window={one_window} partner-visible={partner_visible} loading={loading} webview-visible={webview_visible} result={result}"
                                :name name :id id :input is-input :partner partner :one_window one-window
                                :partner_visible (and partner-window t) :loading (and loading t)
                                :webview_visible (and webview-window t)
                                :result (and result t))
      result)))

(defun zettel-workspace--own-panel-p (name)
  "Return non-nil when panel NAME belongs to the CURRENT workspace.
Compares the workspace id extracted from NAME (see
`zettel-workspace--extract-panel-id') against the sanitized current
workspace name.  Panel buffer names embed the SANITIZED workspace
name (see `zettel-workspace--buffer-name'), so the current name is
sanitized before the comparison — mirroring how
`zettel-workspace--stale-panel-windows' sanitizes before deciding
foreign-ness.  Returns nil when NAME is not a panel buffer, or when
there is no current workspace to compare against."
  (when-let ((id (zettel-workspace--extract-panel-id name))
             (current (zettel-workspace--sanitize-ws-name (zettel-workspace--ws-current-name))))
    (string= id current)))

(defun zettel-workspace--sweepable-panel-p (name)
  "Return non-nil when panel NAME may be reaped by `zettel-workspace--sync-panels'.
A panel is sweepable only when it is orphaned
\(`zettel-workspace--orphaned-panel-p') AND does NOT belong to the current
workspace (`zettel-workspace--own-panel-p').

The current workspace's own panels are laid out and torn down by the
explicit show/hide paths, never by the window-change sweep: during a
webview mount the input window is split below the webview and the
webview window is briefly not observable via `get-buffer-window', a
transient mid-split state in which `zettel-workspace--orphaned-panel-p'
would (correctly, in isolation) report the current workspace's input
panel as orphaned and the sweep would delete it out from under the
mount.  Skipping any panel whose id matches the current workspace
closes that race, leaving the sweep to reap only panels drifted in
from OTHER, switched-away workspaces.

The guard lives here (and via `zettel-workspace--own-panel-p'), rather than
inside `zettel-workspace--orphaned-panel-p', so the orphan predicate stays a
pure partner-visibility test and the sweep policy is localized with
the sweeper."
  (let* ((orphaned (zettel-workspace--orphaned-panel-p name))
         (own (and orphaned (zettel-workspace--own-panel-p name)))
         (result (and orphaned (not own))))
    (zettel-workspace--log-verbose '(:zettel-workspace-context "panel restoration can run outside a workspace")
                              "sweepable-panel-p: name={name} orphaned={orphaned} own={own} result={result}"
                              :name name :orphaned (and orphaned t) :own (and own t) :result (and result t))
    result))

(defun zettel-workspace--sync-panels ()
  "Close any OTHER workspace's agent panel whose partner is no longer visible.
The current workspace's own panels are never swept (see
`zettel-workspace--sweepable-panel-p') — only panels belonging to other,
switched-away workspaces are reaped.

Side windows can never be agent panels by
predicate construction, so the default `--delete-where' side-skip
costs nothing and remains defense-in-depth.

Logs each orphan's buffer name BEFORE the sweep (capturing names
while windows are still live) so the per-orphan log survives the
deletion that follows."
  (let* ((ws (zettel-workspace--ws-current-name))
         (orphan-names
          (cl-loop for win in (window-list)
                   for name = (buffer-name (window-buffer win))
                   when (zettel-workspace--sweepable-panel-p name)
                   collect name)))
    (zettel-workspace--log-verbose ws "sync-panels: entry windows={windows}"
                              :windows (length (window-list)))
    (dolist (name orphan-names)
      (zettel-workspace--log ws "sync-panels closing orphaned {name}" :name name))
    (let ((deleted
           (zettel-workspace-window--delete-where
            (lambda (win)
              (zettel-workspace--sweepable-panel-p
               (buffer-name (window-buffer win))))
            :caller "sync-panels"
            :predicate-name "another workspace's orphaned panel")))
      (zettel-workspace--log-verbose ws "sync-panels: closed {deleted_count} orphans"
                                :deleted_count (length deleted)))))

(defvar zettel-workspace--sync-timer nil
  "Timer for debounced window-change handler.")

(defun zettel-workspace--on-window-change ()
  "Deferred handler for window configuration changes.
Sweeps orphaned panels drifted in from other workspaces
\(`zettel-workspace--sync-panels'), then reconciles the current workspace's
own two-panel layout (`zettel-workspace-window--ensure-layout') so a window
change that knocked exactly one of the view/input pair off the frame
heals back to the canonical shape, and finally hands focus to the
input window when that change left the panels standing alone
\(`zettel-workspace-window-focus-input-when-panels-alone').  It also used to
refresh the hide-overlay that blanked the vterm's bottom rows (the TUI
drew its own input box there, which Emacs's input panel replaced); the
webview hides its composer declaratively instead, so there is nothing
left to refresh."
  (let* ((log-ws (zettel-workspace--ws-current-log-name))
         (scope (zettel-workspace--ws-log-scope (zettel-workspace--ws-current-name))))
    (zettel-workspace--with-log-context
     scope nil
     (lambda ()
       (zettel-workspace--call-recording-error
        scope "elisp.panels.on-window-change"
        (lambda ()
          (if (active-minibuffer-window)
              ;; Skip reconciliation while a minibuffer is active (e.g. the
              ;; `SPC p p' picker).  The window configuration is transient — the
              ;; picker's own window churn is what fired this debounced idle
              ;; timer — so reconciling now would rearrange windows under the open
              ;; picker (and sweep the undeletable minibuffer window).  Closing the
              ;; minibuffer changes the window configuration again, re-firing this
              ;; hook to reconcile the settled layout.
              (zettel-workspace--log-verbose log-ws
                                       "on-window-change: minibuffer active — deferring reconcile")
            (zettel-workspace--log-verbose log-ws "on-window-change")
            (zettel-workspace--sync-panels)
            (zettel-workspace-window--ensure-layout)
            (zettel-workspace-window-focus-input-when-panels-alone))))))))

(defmacro zettel-workspace--deferred (timer-var fn)
  "Return a lambda that debounces calls to FN via TIMER-VAR.
Cancels any pending timer and schedules FN to run at next idle."
  `(lambda (&rest _)
     (when ,timer-var
       (cancel-timer ,timer-var))
     (setq ,timer-var (run-at-time 0 nil ,fn))))

(defalias 'zettel-workspace--debounced-on-window-change
  (zettel-workspace--deferred zettel-workspace--sync-timer #'zettel-workspace--on-window-change)
  "Debounced handler for `window-configuration-change-hook'.
Cancels any pending timer and schedules `zettel-workspace--on-window-change'.")

(add-hook 'window-configuration-change-hook
          #'zettel-workspace--debounced-on-window-change)

;;;; A frontend buffer about to be shown in a second window

;; INSTRUMENTATION ONLY: nothing here changes what is displayed.  A frontend
;; buffer holds the host xwidget, which one window at a time can show, and
;; Emacs answers a second window with "You can't share an xwidget (webkit2)
;; among windows" in *Messages* alone.  On 2026-10-26 that message came
;; twice right after a picker switch while `webview-on-switch' reported
;; `windows=2', and no record said which path put the buffer in the second
;; window.  Every display path (switch-to-buffer, display-buffer, a
;; window-state restore, frontend.el's mount) ends in `set-window-buffer',
;; so the record is made there, before the window changes.

(defun zettel-workspace--panels-note-frontend-second-window (window buffer-or-name &rest _)
  "Record that a frontend BUFFER-OR-NAME is about to be shown in WINDOW too.
A `:before' advice on `set-window-buffer': it records, and changes
nothing.  The record is made only when the buffer is a live frontend
buffer (`zettel-workspace--frontend-buffer-re') already shown in a window other
than WINDOW (nil: the selected window), and names the buffer, the windows
already showing it, WINDOW and the calling command."
  (let ((buf (get-buffer buffer-or-name)))
    (when (and buf (buffer-live-p buf)
               (string-match-p zettel-workspace--frontend-buffer-re (buffer-name buf)))
      (let* ((target (or window (selected-window)))
             (showing (delq target (get-buffer-window-list buf nil t))))
        (when showing
          (zettel-workspace--info
           (or (zettel-workspace--buffer-owner buf)
               '(:zettel-workspace-context "a frontend buffer can be shown outside its workspace"))
           "elisp.panels.frontend-second-window: buffer={buffer} showing={showing} target={target} command={command}"
           :buffer (buffer-name buf) :showing (prin1-to-string showing) :target (prin1-to-string target) :command (prin1-to-string this-command)))))))

(advice-add 'set-window-buffer :before #'zettel-workspace--panels-note-frontend-second-window)

;;;; Buffer creation

(defun zettel-workspace--initialize-input-buffer (ws)
  "Create the agent input buffer for workspace WS and enable
zettel-workspace-input-mode.
Errors if the buffer is already initialized (already in
`zettel-workspace-input-mode')."
  ;; Resolve the history root before creating or recording the buffer.  Input
  ;; initialization is atomic: a workspace without its mandatory project
  ;; directory must not retain a half-initialized composer after history
  ;; hydration correctly rejects that workspace.
  (let ((project-dir (zettel-workspace--ws-dir ws)))
    (zettel-workspace--log ws "initialize-input-buffer: ws={ws} project-dir={project_dir} precondition=validated"
                      :ws ws :project_dir project-dir)
    (let ((input-buf (zettel-workspace--create-buffer ws "-input")))
      (zettel-workspace--ws-put ws :input-buffer input-buf)
      ;; TITLES NAME THE BUFFERS (fanout §7), and the daemon may already
      ;; have pushed `naming' before the composer existed -- host.el's
      ;; rename runs on a PUSH, so a buffer born after the last one would
      ;; otherwise wear the bare canonical name forever.  Creation goes
      ;; through the very function the push uses, so the two cannot
      ;; disagree about what this buffer is called.  Inert when no title
      ;; has arrived.
      (zettel-workspace-host--apply-naming ws)
      (with-current-buffer input-buf
        (when (eq major-mode 'zettel-workspace-input-mode)
          (zettel-workspace--log ws "initialize-input-buffer: ws={ws} buffer={buffer} branch=already-initialized"
                            :ws ws :buffer (buffer-name input-buf))
          (error "zettel-workspace--initialize-input-buffer: already initialized ws=%s" ws))
        (zettel-workspace-input-mode)
        ;; Spellchecking starts BEFORE the composer is filled, so the
        ;; history's unsent head and a restored draft are checked as they
        ;; arrive (spell.el).
        (zettel-workspace-spell-enable ws)
        ;; A PROMPT'S ENTRIES ARE MARKED as they are typed, by the grammar
        ;; the daemon reads them with (prompt-entries.el).
        (zettel-workspace-prompt-entries-enable ws)
        (zettel-workspace--log ws "initialize-input-buffer: ws={ws} buffer={buffer} mode=enabled history=restore"
                          :ws ws :buffer (buffer-name input-buf))
        (zettel-workspace--history-restore ws))
      ;; THE PROMPT THE WORKSPACE WAS CREATED WITH is in its history: the
      ;; host view may have stated it before the composer existed, and the
      ;; push hook only records it into a composer that does.
      (zettel-workspace--history-record-initial-prompt
       ws (plist-get (zettel-workspace-host-state ws) :initial-prompt))
      ;; WHAT THE COMPOSER HELD WHEN EMACS LAST QUIT comes back: the
      ;; shutdown save left it as the history's unsent head.
      (zettel-workspace--input-restore-unsent ws)
      ;; THE WAITING LINE IS READ FROM DISK when the composer is born, so a
      ;; prompt held durably before an Emacs restart is shown again at once.
      (zettel-workspace-held-ingress-refresh ws))))

;;;; Panel show/hide strategies

(defun zettel-workspace--clear-main-area-for-panels ()
  "Delete every non-side window other than the selected one.
Side-window-aware replacement for `delete-other-windows' on the
panel-show path: side windows must survive panel reopen.
`delete-other-windows' relies on each side window carrying
`no-delete-other-windows', which is fragile — window-parameter loss
anywhere upstream (e.g. a buffer redisplayed without the original
action alist) leaves a side window vulnerable.
Routing through `zettel-workspace-window--delete-where' makes the
side-window skip explicit and parameter-independent."
  (let* ((ws (zettel-workspace--ws-current-name))
         (selected (selected-window))
         (deleted (zettel-workspace-window--delete-where
                   (lambda (win) (not (eq win selected)))
                   :caller "clear-main-area-for-panels"
                   :predicate-name "every window but the selected one")))
    (zettel-workspace--log ws "clear-main-area-for-panels: ws={ws} selected={selected} deleted-count={deleted_count}"
                      :ws ws :selected selected :deleted_count (length deleted))
    deleted))

(defun zettel-workspace--hide-and-preserve-status ()
  "Close-and-KILL (the `SPC o C' path).
Puts the view away (`zettel-workspace--on-simple-close') and then KILLS the
session through the workspace's frontend registry — `SPC o C' means
\"done with this session\", unlike the plain-close `SPC o c' which only
puts the view away.  No state is written, and the tab keeps its place:
the workspace's lifecycle and its order are the daemon's.

The kill is deliberately not part of the close itself: its other caller,
`zettel-workspace-send-and-hide', hides a session that must keep running."
  (let ((ws (zettel-workspace--ws-current-name)))
    (unless ws (error "zettel-workspace--hide-and-preserve-status: no active workspace"))
    (zettel-workspace--on-simple-close ws)
    (funcall (zettel-workspace-frontend-kill-fn (zettel-workspace--ws-frontend ws)) ws)))

(defun zettel-workspace--simple-hide-and-preserve-status ()
  "Hide agent panels with NO tab-bar update (the `SPC o c' path).
Thin wrapper around `zettel-workspace--on-simple-close' that enforces the
invariant that a workspace is active.  See
`zettel-workspace--hide-and-preserve-status' for the variant bound to `SPC o C',
which kills the session too."
  (let ((ws (zettel-workspace--ws-current-name)))
    (unless ws (error "zettel-workspace--simple-hide-and-preserve-status: no active workspace"))
    (zettel-workspace--on-simple-close ws)))

;;;; Entry point

(defun zettel-workspace--panels-ensure-host-subscription (ws)
  "Ensure WS's `WatchHostWorkspace' subscription exists, returning non-nil.

THE PANELS ENTRY IS WHERE A WORKSPACE BECOMES OBSERVED: opening the
panels is Emacs saying it is looking at this workspace, and the host
stream is what it looks at it through.  Idempotent — host.el keeps one
subscription per open workspace, so re-entering the panels re-uses it.

Answers nil when WS has no `WorkspaceRef' yet.  That is not a failure:
the roster is what brings a ref, and until it does there is no identity
to subscribe with and no URL to mount a webview at.  The caller shows
the panels anyway, without a webview, rather than refusing the whole
gesture over a fact that is seconds away."
  (let ((ref (and (fboundp 'zettel-workspace-host-ref) (zettel-workspace-host-ref ws))))
    (cond
     ((null ref)
      (zettel-workspace--info ws "elisp.panels.host-subscribe: skipped ws={ws} reason=no-ref-yet" :ws ws)
      nil)
     ;; THE STREAM, NOT ITS FIRST PUSH, SAYS WHETHER WS IS SUBSCRIBED: the
     ;; roster's tab-open subscribes a moment before the panels arrive, and
     ;; asking for the snapshot instead opened a second stream in that gap.
     ((and (fboundp 'zettel-workspace-host-stream) (zettel-workspace-host-stream ws))
      (zettel-workspace--log ws "elisp.panels.host-subscribe: ws={ws} already-subscribed" :ws ws)
      t)
     (t
      (let ((conn (or (and (fboundp 'zettel-workspace-host-conn) (zettel-workspace-host-conn ws))
                      (and (fboundp 'zettel-workspace-link-primary) (zettel-workspace-link-primary)))))
        (if (null conn)
            (progn
              (zettel-workspace--info ws "elisp.panels.host-subscribe: skipped ws={ws} reason=no-link" :ws ws)
              nil)
          (zettel-workspace-host-subscribe conn ws ref)
          (zettel-workspace--info ws "elisp.panels.host-subscribe: subscribed ws={ws}" :ws ws)
          t))))))

(cl-defun zettel-workspace--toggle (close-fn &key always-close)
  "Generic toggle for a workspace's gui view.  CLOSE-FN handles the
visible-view case.  Used by both `zettel' (close and kill) and
`zettel-workspace-simple' (plain close).

When ALWAYS-CLOSE is non-nil, every non-selection branch routes to
CLOSE-FN regardless of running / visibility state — the workspace is
hidden even if its view isn't visible (or isn't running at all).  This
is the `SPC o C' contract: pressing it again on a workspace that is
already closed / never-started still kills it, never re-shows or
launches the agent."
  (let* ((ws (zettel-workspace--ws-current-name))
         (selection (when (use-region-p)
                     (buffer-substring-no-properties (region-beginning) (region-end)))))
    (zettel-workspace--log ws "Zettel selection={selection} always-close={always_close}"
                      :selection (if selection "yes" "no") :always_close (if always-close "yes" "no"))
    (cond
     (selection
      (zettel-workspace--log ws "toggle: branch=send-selection")
      (deactivate-mark)
      ;; The region IS the user's own words, sent by the user, so it
      ;; travels under the origin every other user send uses.  There is no
      ;; `PromptOrigin' for a panel selection, and naming one Emacs never
      ;; spells is refused before a request is built
      ;; (`zettel-workspace--input-origins').  Being explicit TEXT, the send
      ;; leaves any unrelated composer draft alone (audit-3 #51).
      (zettel-workspace--send-to-agent selection :user-sent))
     ;; `SPC o C' means "done with this workspace" whether or not its
     ;; view happens to be on screen.
     (always-close
      (zettel-workspace--log ws "toggle: branch=always-close")
      (funcall close-fn))
     ;; A single press closes whenever EITHER panel is on screen.  The
     ;; old check keyed on the WEBVIEW window alone, so an input-only
     ;; layout (composer up, webview window gone, or a no-ref open that
     ;; showed only the composer) skipped this branch and fell through to
     ;; the show branch below — re-opening on the first press and closing
     ;; only on the second.
     ((zettel-workspace--panels-any-visible-p)
      (zettel-workspace--log ws "toggle: branch=close")
      (funcall close-fn))
     (t
      (zettel-workspace--panels-show-or-open ws)))))

(defun zettel-workspace--panels-show-or-open (ws)
  "Bring WS's panels up: the toggle's OPEN direction, and the only one.
Split out of `zettel-workspace--toggle' so the arrival path
\(`zettel-workspace--panels-open-on-arrival') opens a workspace exactly as
`SPC o c' does rather than growing a second opener beside it.  WS must
be the current workspace — every branch here reasons about the frame the
panels land on.

The three branches, in order:
- an open ALREADY in flight re-shows its placeholder and dispatches
  nothing;
- a frontend that is RUNNING is shown;
- anything else is OPENED, falling back to the composer alone when no
  `WorkspaceRef' has arrived to mount a webview with."
  (let ((fe (zettel-workspace--ws-frontend ws)))
    (cond
     ;; An open is ALREADY in flight for this workspace.  Re-show the
     ;; placeholder it owns and dispatch nothing: establishment takes
     ;; seconds to tens of seconds, so a second keypress in that window is
     ;; the NORMAL impatient reaction, and answering it with a second
     ;; establishment stacks a duplicate `openWorkspace' behind a
     ;; placeholder the user is already looking at.
     ((zettel-workspace--open-progress-active-p ws)
      (zettel-workspace--log ws "toggle: branch=already-opening")
      (zettel-workspace--note-panels-shown ws)
      (zettel-workspace--open-progress-start ws))
     ((funcall (zettel-workspace-frontend-running-p-fn fe) ws)
      (zettel-workspace--log ws "toggle: branch=show")
      (zettel-workspace--note-panels-shown ws)
      (zettel-workspace--open-progress-start ws)
      (zettel-workspace--panels-dispatch
       ws (lambda () (funcall (zettel-workspace-frontend-show-fn fe) ws))))
     (t
      (zettel-workspace--log ws "toggle: branch=open")
      ;; The user is opening the panels: clear any explicit-close
      ;; preference so the panels-open default applies again on later
      ;; switches (`zettel-workspace--ws-panels-open-preferred-p').
      (zettel-workspace--note-panels-shown ws)
      ;; Raised BEFORE the dispatch, inside the command that read the key:
      ;; the first redisplay after `SPC o c' must already carry the
      ;; workspace's name, not the frame the user pressed it on.
      (zettel-workspace--open-progress-start ws)
      (zettel-workspace--panels-dispatch
       ws (lambda ()
            (if (zettel-workspace--panels-ensure-host-subscription ws)
                (funcall (zettel-workspace-frontend-open-fn fe) ws)
              ;; NO REF YET, so no webview: show the input buffer and let the
              ;; roster bring the identity the mount needs.  Refusing the whole
              ;; gesture would be worse — the user asked for the workspace's
              ;; panels, and the composer half of them is available now.
              (zettel-workspace--ensure-input-buffer ws)
              :no-webview)))))))

(defun zettel-workspace--panels-dispatch (ws dispatch)
  "Run DISPATCH, WS's open or show, and settle the placeholder it raised.
DISPATCH is called with no arguments and answers the frontend's outcome,
which `zettel-workspace--settle-placeholder' reads.

A DISPATCH THAT SIGNALS FAILS THE PLACEHOLDER AT ONCE, and the signal is
re-raised.  Left alone, the placeholder outlived the open that raised it:
nothing would ever resolve it, so its escalation fired seconds later and
reported a stall at whatever stage the open had reached, over an open
that had already failed (an Emacs without xwidget-webkit, whose gui open
refuses, escalated at `:host-state')."
  (zettel-workspace--settle-placeholder
   ws (condition-case err
          (funcall dispatch)
        (error
         (zettel-workspace--open-progress-fail ws (error-message-string err))
         (signal (car err) (cdr err))))))


;;;; Opening a workspace opens its panels

(defvar zettel-workspace--panels-arrivals-armed nil
  "Non-nil once the FIRST roster reconcile of this Emacs session has run.

The workspaces that were already open when Emacs started arrive on that
first push, and their panels are the STARTUP path\='s business, not this
one\='s (owner ruling, 2026-09-13, item 6).  Every arrival after it is a
workspace that BECAME open with this editor watching, so it opens its
panels immediately.  Armed by `zettel-workspace--panels-arm-arrivals\='.")

(defvar zettel-workspace--panels-arrival-reasons (make-hash-table :test 'equal)
  "Ref id -> the reason string the verb that asked for it recorded.

A verb knows WHY a workspace is about to arrive; the roster, which is
where it actually lands, does not.  The verb writes the reason here
against the minted ref id and the arrival CONSUMES it, so a second
arrival for the same id cannot re-use a stale one.  An arrival with no
entry is a daemon-side one (`arrived\=').")

(defun zettel-workspace--panels-arm-arrivals ()
  "Mark the startup roster as delivered, so later arrivals open their panels.
Called at the end of every reconcile; the first call is the one that
matters and the rest are inert."
  (unless zettel-workspace--panels-arrivals-armed
    (setq zettel-workspace--panels-arrivals-armed t)
    (zettel-workspace--log '(:zettel-workspace-central
                      "the startup roster spans every workspace")
                     "elisp.panels.arrivals-armed")))

(defun zettel-workspace--panels-note-arrival-reason (id reason)
  "Record REASON as why the workspace with ref ID is about to arrive open.
REASON is one of `created\=', `reopened\=', `registered\=' or `forked\=';
an arrival nobody claimed reads `arrived\='.  No-op for a nil ID."
  (when id
    (puthash id reason zettel-workspace--panels-arrival-reasons)
    (zettel-workspace--log '(:zettel-workspace-central
                      "a workspace that has not arrived owns no sink")
                     "elisp.panels.arrival-reason-noted id={id} reason={reason}" :id id :reason reason)))

(defun zettel-workspace--panels-take-arrival-reason (id)
  "Return and forget the reason recorded for ref ID, or \"arrived\"."
  (let ((reason (and id (gethash id zettel-workspace--panels-arrival-reasons))))
    (when reason (remhash id zettel-workspace--panels-arrival-reasons))
    (or reason "arrived")))

(defun zettel-workspace--panels-open-on-arrival (ws id)
  "Open WS\='s panels because WS just became open in this editor session.

OPENING A WORKSPACE OPENS ITS PANELS, BEFORE IT IS SWITCHED TO (owner
ruling, 2026-09-13, item 6).  Creation, fork, one-shot, re-open,
register and every daemon-side arrival land in exactly one place --
`zettel-workspace-roster--open-tab\=' -- and this is what that landing does about
them.  A plain SWITCH to a workspace that is already open never reaches
here, so switching still changes nothing about panel state.

ID is the arriving row\='s ref id, which is how the reason the verb
recorded is found (`zettel-workspace--panels-take-arrival-reason\=').

Two refusals, both silent about the panels:
- before the startup roster has been delivered
  \(`zettel-workspace--panels-arrivals-armed\'), unless a verb claimed this
  arrival by name -- a workspace that was already open when Emacs
  started is the startup path\='s to restore;
- a workspace that is not live.

The open itself runs through `zettel-workspace--panels-show-or-open\=', the
toggle\='s own open direction, so it is idempotent and the webview
pre-creation park behaves exactly as it does for `SPC o c\='.  It is
anchored in WS through `zettel-workspace--call-in-background-workspace\='
because WS is NOT current yet: the panels must be built into WS\='s own
perspective, and the caller\='s focus restored afterwards."
  (let ((reason (zettel-workspace--panels-take-arrival-reason id)))
    (cond
     ((and (not zettel-workspace--panels-arrivals-armed)
           (equal reason "arrived"))
      (zettel-workspace--log ws "elisp.panels.open-on-arrival: skipped ws={ws} reason=startup-restore" :ws ws))
     ((not (zettel-workspace--ws-live-p ws))
      (zettel-workspace--log ws "elisp.panels.open-on-arrival: skipped ws={ws} reason=not-live" :ws ws))
     (t
      (zettel-workspace--call-in-background-workspace
       ws
       (lambda ()
         (if (zettel-workspace--panels-any-visible-p)
             (zettel-workspace--log ws "elisp.panels.open-on-arrival: ws={ws} branch=already-open" :ws ws)
           (zettel-workspace--panels-show-or-open ws))
         (zettel-workspace--info ws "elisp.panels.opened-on-arrival ws={ws} reason={reason}" :ws ws :reason reason)))))))

(defun zettel-workspace--settle-placeholder (ws outcome)
  "Tear WS's placeholder down unless OUTCOME says the open is still in flight.

A frontend's open/show capability returns `:pending' precisely when it
has taken responsibility for reporting its own outcome later — which is
also when it owns the placeholder's resolution.  ANY OTHER return value
means the capability already finished inside this call, so the
placeholder has nothing left to describe and is removed here.

Without this, a frontend that opens SYNCHRONOUSLY would leave a
placeholder nobody resolves, and the escalation timer would eventually
paint a warning over a workspace that opened perfectly."
  (if (eq outcome :pending)
      outcome
    (zettel-workspace--log ws "toggle: settling placeholder outcome={outcome}" :outcome (prin1-to-string outcome))
    (zettel-workspace--open-progress-finish ws)
    outcome))

(defun zettel-workspace ()
  "Hide Zettel panels and deprio the workspace.
If text is selected: send it directly to the agent (orthogonal to hide).
Otherwise: hide both panels
\(no-op if already hidden), and push the workspace tab to the back.
Always hides, regardless of whether the agent is running or panels are
currently visible.  The workspace stays listed on the tab-bar.
Bound to `SPC o C'.  See `zettel-workspace-simple' for the no-tab-bar variant."
  (interactive)
  (zettel-workspace--toggle #'zettel-workspace--hide-and-preserve-status :always-close t))

(defun zettel-workspace-simple ()
  "Toggle Zettel panels with a plain close (no tab-bar update).
Same dispatch as `zettel' except the close branch only hides the
panels — no save-tab-index, no
push-to-back.  Bound to `SPC o c'."
  (interactive)
  (zettel-workspace--toggle #'zettel-workspace--simple-hide-and-preserve-status))

;;;; Session cleanup

(defun zettel-workspace--sigkill-if-alive (proc)
  "Send SIGKILL to PROC if it is still alive."
  (if (process-live-p proc)
      (progn
        (zettel-workspace--log '(:zettel-workspace-context "process cleanup can run after workspace teardown")
                         "sigkill-if-alive: branch=signal proc={proc}" :proc proc)
        (signal-process proc 'SIGKILL))
    (zettel-workspace--log-verbose '(:zettel-workspace-context "process cleanup can run after workspace teardown")
                              "sigkill-if-alive: branch=already-dead proc={proc}" :proc proc)))

(defun zettel-workspace--schedule-sigkill (proc)
  "Schedule a SIGKILL for PROC after 0.5s if it's still alive."
  (zettel-workspace--log '(:zettel-workspace-context "process cleanup can run after workspace teardown")
                   "schedule-sigkill: scheduling for proc={proc}" :proc proc)
  (run-at-time zettel-workspace-sigkill-delay nil #'zettel-workspace--sigkill-if-alive proc))

(defun zettel-workspace--kill-workspace-buffers (ws)
  "Kill every buffer (and attached process) belonging to persp WS.
Idempotent: no-op when persp-mode is inactive, the persp does not
exist, or the persp slot holds a symbol sentinel rather than a real
perspective.  Each buffer is killed inside its own `condition-case' so
one bad buffer cannot block the rest.  File-visiting buffers are
marked unmodified before killing so `kill-buffer' does not prompt —
the user has already confirmed the destructive kill.

Agent buffers owned by a different workspace (see
`zettel-workspace--foreign-owned-buffer-p') are skipped, not killed: persp-mode
can drift another workspace's live panel into this persp, and nuking it
would wipe that workspace's running session.  A buffer owned by no
workspace that another live perspective also holds -- the workspace a
teardown lands on among them -- is skipped too
\(`zettel-workspace--ws-shared-unowned-buffer-p'): it is that workspace's
buffer as well, and a teardown must change nothing about another
workspace."
  (when (zettel-workspace--ws-system-available-p)
    (when-let ((persp (zettel-workspace--ws-resolve-persp ws)))
      (let ((bufs (zettel-workspace--ws-buffers persp)))
        (zettel-workspace--log ws "kill-workspace-buffers: count={count}" :count (length bufs))
        (dolist (buf bufs)
          (condition-case err
              (cond
               ((zettel-workspace--foreign-owned-buffer-p buf ws)
                (zettel-workspace--log ws "kill-workspace-buffers: SKIP foreign buf={buf} owner={owner}"
                                  :buf (zettel-workspace--safe-buffer-name buf)
                                  :owner (zettel-workspace--buffer-owner buf)))
               ((zettel-workspace--ws-shared-unowned-buffer-p buf ws)
                (zettel-workspace--log ws "kill-workspace-buffers: SKIP shared buf={buf}"
                                  :buf (zettel-workspace--safe-buffer-name buf)))
               (t
                (let* ((buf-name (zettel-workspace--safe-buffer-name buf))
                       (live (buffer-live-p buf))
                       (proc (and live (get-buffer-process buf)))
                       (t-buf (float-time)))
                  (zettel-workspace--log ws "kill-workspace-buffers: buf={buf} live={live} proc={proc}"
                                    :buf buf-name :live (if live "t" "nil")
                                    :proc (if proc (process-name proc) "nil"))
                  (when live
                    (when proc
                      (set-process-query-on-exit-flag proc nil)
                      (ignore-errors (delete-process proc))
                      (zettel-workspace--schedule-sigkill proc))
                    (with-current-buffer buf
                      (set-buffer-modified-p nil))
                    (zettel-workspace--kill-buffer-unasked buf))
                  (zettel-workspace--log ws "kill-workspace-buffers: buf={buf} done elapsed={elapsed}s"
                                    :buf buf-name :elapsed (format "%.3f" (- (float-time) t-buf))))))
            (error
             (zettel-workspace--warn ws "kill-workspace-buffers: error on {buffer}: {err}"
                               :buffer (zettel-workspace--safe-buffer-name buf) :err (prin1-to-string err)))))
        (zettel-workspace--log ws "kill-workspace-buffers: dolist done count={count}" :count (length bufs))))))

;;;; User commands

(defun zettel-workspace-kill ()
  "Kill the agent session and its view for the current workspace.
Frontend-blind: dispatches the workspace's registered frontend's
`:kill-fn' (daemon session + webview)."
  (interactive)
  (let ((ws (zettel-workspace--ws-current-name))
        (zettel-workspace--kill-cause (or zettel-workspace--kill-cause
                                    "interactive zettel-workspace-kill command")))
    (zettel-workspace--log ws "kill: ws={ws} kill-cause={kill_cause}" :ws ws :kill_cause (zettel-workspace--kill-cause-str))
    (unless ws (error "zettel-workspace-kill: no active workspace"))
    (funcall (zettel-workspace-frontend-kill-fn (zettel-workspace--ws-frontend ws)) ws)))

(defun zettel-workspace-restart ()
  "Hard restart the agent for the current workspace.
Frontend-blind: dispatches the workspace's registered frontend's
`:restart-fn'.  For the gui a fresh daemon session is created."
  (interactive)
  (let ((ws (zettel-workspace--ws-current-name)))
    (zettel-workspace--log ws "restart")
    (funcall (zettel-workspace-frontend-restart-fn (zettel-workspace--ws-frontend ws)) ws)))

(defun zettel-workspace--webview-window (ws)
  "Return the window showing WS's webview on the selected frame, or nil.
Nil too when WS has no live webview buffer.  This is the one lookup every
caller that hands the keyboard to the feed selects."
  (let ((webview (zettel-workspace--ws-get ws :frontend-buffer)))
    (and (buffer-live-p webview) (get-buffer-window webview))))

(defun zettel-workspace-focus-input ()
  "Focus the agent input buffer, or return to the webview if already there.
If the agent isn't running, start it (same as `zettel')."
  (interactive)
  (let ((ws (zettel-workspace--ws-current-name)))
    (cond
     ;; Already in the input buffer — jump back
     ((eq (current-buffer) (zettel-workspace--ws-get ws :input-buffer))
      ;; JUMP BACK IS TO THE WEBVIEW, NOT LEFTWARD.  The panels are
      ;; STACKED — the composer is split BELOW the webview
      ;; (`zettel-workspace--frontend-display-webview') — so there is no window
      ;; to the left of the composer and `evil-window-left' SIGNALLED
      ;; ("No window left from selected window"): pressing `SPC o v' a
      ;; second time raised an error instead of leaving the composer.
      ;; The window to come back to is the workspace's own webview.
      ;;
      ;; With no webview window the press is a recorded no-op: there is
      ;; nowhere to jump back to, and an error is not an answer to that.
      (let ((win (zettel-workspace--webview-window ws)))
        (if win
            (progn
              (zettel-workspace--log ws "focus-input branch=jump-back win={win}" :win win)
              (select-window win))
          (zettel-workspace--log ws "focus-input branch=jump-back-nowhere webview={webview}"
                           :webview (zettel-workspace--safe-buffer-name
                            (zettel-workspace--ws-get ws :frontend-buffer))))))
     ;; No composer buffer yet — bring the workspace's panels up.  The
     ;; question here is editor-local ("are this workspace's panels
     ;; mounted?"), not "is a session running": session liveness is the
     ;; daemon's and reaches Emacs as host state, never as a local probe.
     ((not (zettel-workspace--ws-get ws :input-buffer))
      (zettel-workspace--log ws "focus-input branch=mount-panels")
      (zettel-workspace))
     ;; Running but panels hidden — show them
     (t
      (zettel-workspace--log ws "focus-input branch=show-or-focus")
      (unless (zettel-workspace--panels-visible-p)
        (zettel-workspace--frontend-dispatch-show ws))
      (when-let ((win (get-buffer-window (zettel-workspace--ws-get ws :input-buffer))))
        (select-window win))))))

(defun zettel-workspace--panels-own-buffers (ws)
  "Return the buffers WS's panel mount puts on the frame.
Its agent view, its input panel, and -- while an open is in flight --
its open placeholder (`zettel-workspace--open-progress-placeholder'), which
takes the main-area window the view is about to mount into.  The
placeholder is part of the mount: the frame under it is the frame the
panels are covering."
  (delq nil (list (zettel-workspace-window--panel-buffer :view ws)
                  (zettel-workspace-window--panel-buffer :input ws)
                  (zettel-workspace--panels-open-placeholder ws))))

(defun zettel-workspace--panels-open-placeholder (ws)
  "Return WS's open placeholder buffer while an open is in flight, else nil.
THE ONE PLACE panels.el asks open-progress.el for it; the lookup is
guarded because a batch suite may load panels.el without open-progress.el."
  (and (fboundp 'zettel-workspace--open-progress-placeholder)
       (zettel-workspace--open-progress-placeholder ws)))

(defun zettel-workspace--save-pre-panel-layout (ws site)
  "Record the layout WS's panels are about to cover as its `:fullscreen-config'.
THE ONE PLACE the pre-panel layout is saved.  SITE names the caller in
the record.

It is saved the moment ANY part of the mount first takes the frame --
the open placeholder when an open shows one, the view otherwise -- and
kept, not re-saved, while the frame holds nothing but WS's own panels
\(`zettel-workspace--panels-cover-frame-p'): the layout underneath is then
the one already saved, and saving again would record the mount itself
as the frame to restore.  That is what used to happen: the placeholder
took the main area before the view saved, so the saved layout WAS the
placeholder, the close restored it after the placeholder was killed,
and Emacs filled the window with the webview -- which the layout
reconciler then remounted the composer beside, so a close undid itself."
  (cond
   ((zettel-workspace--panels-cover-frame-p ws)
    (zettel-workspace--log ws "{site}: kept-fullscreen-layout reason=panels-cover-frame" :site site))
   ;; The placeholder takes ONE window, so the user's other windows still
   ;; stand beside it and the frame is not "covered" -- but the layout the
   ;; placeholder saved is exactly the frame under it.  Saving again here
   ;; recorded the placeholder's own window as the layout to restore.
   ((let ((placeholder (zettel-workspace--panels-open-placeholder ws)))
      (and placeholder (get-buffer-window placeholder)
           (window-configuration-p (zettel-workspace--ws-get ws :fullscreen-config))))
    (zettel-workspace--log ws "{site}: kept-fullscreen-layout reason=placeholder-saved-it" :site site))
   (t
    (zettel-workspace--ws-put ws :fullscreen-config (zettel-workspace-window--save-configuration))
    (zettel-workspace--log ws "{site}: saved-fullscreen-layout" :site site))))

(defun zettel-workspace--panels-cover-frame-p (ws)
  "Return non-nil when WS's own panels are all this frame's main area holds.

That is the state a `:fullscreen-config' is recorded FOR: the mount
covers the frame whole (fullscreen is the sole display format), so the
saved layout is the one underneath it and restoring the layout is how
the panels come down.  Side windows are exempt because the mount
preserves them and the saved layout carries them too
\(`zettel-workspace--clear-main-area-for-panels').

Any OTHER window on the frame says the frame has moved on from what the
configuration describes."
  (let ((own (zettel-workspace--panels-own-buffers ws)))
    (cl-every (lambda (win)
                (or (zettel-workspace-window--side-window-p win ws)
                    (memq (window-buffer win) own)))
              (window-list))))

(defun zettel-workspace--fullscreen-config-stale-p (ws)
  "Return non-nil when WS's `:fullscreen-config' no longer describes this frame.

`:fullscreen-config' is the frame WITHOUT WS's panels, recorded the
moment those panels take it whole.  It stays true for exactly as long
as they still hold it (`zettel-workspace--panels-cover-frame-p'), because
restoring it is HOW they come down.

A bare `delete-other-windows' from the composer breaks that: it takes
the webview window while the composer, being delete-protected
(`no-delete-other-windows'), survives alone. 
`zettel-workspace--panels-visible-p'
then answers nil, so no close path runs and the landing-era
configuration stands while the user builds a frame of their own on top
of it.  Restoring it later would put the LANDING's windows back over
that work — the windows the user had would simply have none.  So a
configuration whose frame carries windows that are not this
workspace's panels is stale: it is DROPPED rather than restored here,
and REPLACED rather than kept by the next mount
(`zettel-workspace--frontend-display-webview').

A frame holding only the remains of the mount is NOT stale — the
window-change reconciler repairs exactly that state
(`zettel-workspace-window--ensure-layout'), and the layout underneath is
still the one the configuration was recorded from.

The judgement needs a webview to judge: a workspace whose view buffer
was never created or has been KILLED (a vterm workspace, a webview lost
to a crash) is left alone here, since its configuration is the only
teardown its close has."
  (let ((webview (and ws (zettel-workspace--ws-get ws :frontend-buffer))))
    (and (buffer-live-p webview)
         (not (zettel-workspace--panels-cover-frame-p ws))
         t)))

(defun zettel-workspace--restore-fullscreen-config (ws)
  "Restore WS's saved pre-panel layout, clearing `:fullscreen-config'.
Returns non-nil when a restore happened, nil when WS had no saved
config, and nil when the saved config is stale
\(`zettel-workspace--fullscreen-config-stale-p') — which DROPS it, so the
caller falls back to closing the panel windows one by one instead of
restoring the landing over the user's own work.

`:fullscreen-config' is the window layout captured the moment the
frame-filling panels were opened (fullscreen is the sole display
format).  The close (`zettel-workspace--on-simple-close', behind both `SPC o c'
and `SPC o C') restores it before hiding so the
work windows the panels covered come back rather than the close
stranding a panel onscreen.  Only the saved-config case is handled: a
frame with no `:fullscreen-config' has no layout to restore to."
  (when-let ((saved (and ws (zettel-workspace--ws-get ws :fullscreen-config))))
    (if (zettel-workspace--fullscreen-config-stale-p ws)
        (progn
          (zettel-workspace--ws-put ws :fullscreen-config nil)
          (zettel-workspace--log ws "restore-fullscreen-config: dropped stale config ws={ws}" :ws ws)
          nil)
      (zettel-workspace-window--restore-configuration saved ws)
      (zettel-workspace--ws-put ws :fullscreen-config nil)
      t)))

(defvar zettel-workspace--window-fullscreen-config nil
  "Saved window configuration for non-agent fullscreen toggle.
Set when `zettel-workspace-fullscreen-and-focus' maximizes a non-agent window,
cleared on restore.")

(defun zettel-workspace--fullscreen-leave-side-window ()
  "Move out of a side window before fullscreening.

When `zettel-workspace-fullscreen-and-focus' is invoked from inside a side
window, `selected-window' is the side
window itself.  The non-agent branch would then treat the side window
as the window to KEEP and sweep every main-area window — leaving the
user's actual work window (or agent panels) destroyed and only the
side window alongside an arbitrary survivor from `delete-window's
benign sole-main-window error.

Pre-selecting a real main-area leaf window sidesteps the path: the
subsequent branch dispatch reads the buffer of a real main-area
window and the delete sweep keeps that window instead of the side
window.

`window-main-window' returns an internal container window when the
main area has been split, so we descend the tree to a live leaf
before `select-window'.

No-op when `selected-window' is not a side window."
  (when (zettel-workspace-window--side-window-p (selected-window))
    (when-let* ((main (and (fboundp 'window-main-window) (window-main-window)))
                (leaf (zettel-workspace--first-live-leaf main)))
      (select-window leaf))))

(defun zettel-workspace--first-live-leaf (win)
  "Return the first live leaf window beneath WIN.
A live leaf is one that displays a buffer (`window-live-p').  If WIN
is itself live, returns WIN.  Otherwise descends `window-child' until
a leaf is reached.  Returns nil if no leaf is found."
  (cond
   ((null win) nil)
   ((window-live-p win) win)
   (t (zettel-workspace--first-live-leaf (window-child win)))))

(defun zettel-workspace-fullscreen-and-focus ()
  "Focus the agent input window, or maximize a non-agent work window.
When in a agent panel buffer, moves point to the input buffer — the
agent panels already fill the frame (fullscreen is the sole display
format), so there is nothing to maximize.
When not in a agent panel buffer, maximizes the current window within
the non-side area (preserving side windows) and saves the
layout; calling again restores it.
When invoked from a side window, first
moves point to the frame's main window so the maximize target is a
real main-area window — see
`zettel-workspace--fullscreen-leave-side-window'."
  (interactive)
  (zettel-workspace--fullscreen-leave-side-window)
  (if (zettel-workspace--agent-panel-buffer-p)
      (let* ((ws (zettel-workspace--ws-current-name))
             (input-buf (zettel-workspace--ws-get ws :input-buffer))
             (input-win (and input-buf (get-buffer-window input-buf))))
        (when input-win
          (select-window input-win)))
    (if zettel-workspace--window-fullscreen-config
        (progn
          (zettel-workspace-window--restore-configuration zettel-workspace--window-fullscreen-config)
          (setq zettel-workspace--window-fullscreen-config nil))
      (setq zettel-workspace--window-fullscreen-config (zettel-workspace-window--save-configuration))
      (let ((keep (selected-window)))
        (zettel-workspace-window--delete-where
         (lambda (win) (not (eq win keep)))
         :caller "fullscreen-and-focus"
         :predicate-name "every window but the selected one")))))
