;;; find-file-workspace.el --- Route a visited file into its workspace -*- lexical-binding: t; -*-

;;; Commentary:

;; Visiting a file should land it in the Zettel workspace that OWNS it:
;; the workspace whose project dir is the file's git root.  `SPC .', `SPC f f',
;; `SPC p f' and every other entry that ends in `find-file-noselect' followed by
;; a same-window display all funnel through the same two display primitives, so
;; this module hooks THE DISPLAY STEP rather than replacing `find-file':
;;
;;   - `pop-to-buffer-same-window' — the primitive `find-file' itself uses.
;;   - `switch-to-buffer'          — the other same-window display funnel.
;;
;; The advice is :around because routing REPLACES the display: once the file has
;; been shown in the owning workspace's window, letting the primitive display it
;; again in the previous window would undo the routing.  When routing does not
;; apply — routing disabled, a non-file buffer, no git root, a root outside the
;; user's home, or a workspace the daemon has not opened yet — the advice falls
;; through to the original function unchanged, so a file is NEVER lost.
;;
;; Root detection uses EXISTING git facilities, in preference order, and never a
;; hand-rolled ancestor walk: `magit-toplevel' when Magit is loaded, then
;; `vc-git-root', then `git rev-parse --show-toplevel' run in the file's own
;; directory.  All three treat a linked worktree (a `.git' FILE) exactly as they
;; treat a `.git' directory, which is why none of them is replaced here.  The
;; whole detection is INJECTED through
;; `zettel-workspace-find-file-workspace-root-function' so tests never run git.
;;
;; The four cases the routing answers:
;;
;;   1. The workspace exists and its tab is open — switch to it and place.
;;   2. The workspace exists but is closed  — open it, then place.
;;   3. No workspace owns the root          — create it, open it, then place.
;;   4. The file is already current IN its own workspace — do nothing at all.
;;
;; Placement puts the file in the LARGEST non-zettel window of the target
;; tab.  When the tab has nothing but Zettel panels, the frame's main window
;; is split so the panels keep the RIGHT half and the file takes the LEFT half.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)

;; Cross-module functions this one calls.  Each is defined by the module named
;; in its declaration, all of which `config.el' loads before this file.
(declare-function zettel-workspace--git-string-quiet "core" (&rest args))
(declare-function zettel-workspace--path-canonical "core" (path))
(declare-function zettel-workspace--agent-panel-buffer-p "core" (&optional buf))
(declare-function zettel-workspace-window--side-window-p "window" (win &optional ws))
(declare-function zettel-workspace--ws-current-name "workspace" ())
(declare-function zettel-workspace--ws-known-p "workspace" (ws))
(declare-function zettel-workspace--ws-open-p "workspace" (ws))
(declare-function zettel-workspace--ws-switch "workspace" (ws &rest args))
(defvar zettel-workspace-host-automatic-switch)
(declare-function zettel-workspace--ws-name-for-dir "worktree" (dir))
(declare-function zettel-workspace-verb-open "verbs" (ref))
(declare-function zettel-workspace-verbs--ref "verbs" (ws))
(declare-function zettel-workspace-add-project-workspace "commands" (&optional dir))

(defcustom zettel-workspace-find-file-workspace-enabled t
  "When non-nil, route a visited file into the workspace owning its git root.
Set to nil to disable the routing entirely; every advised display
primitive then behaves exactly as it does without this module."
  :type 'boolean
  :group 'zettel-workspace)

(defcustom zettel-workspace-find-file-workspace-display-fns
  '(switch-to-buffer
    pop-to-buffer-same-window)
  "Display primitives advised with `zettel-workspace--ffw-display-advice'.
These are the DISPLAY step of every ordinary file visit: `find-file'
reaches `pop-to-buffer-same-window' with the buffer `find-file-noselect'
returned, and the buffer pickers reach `switch-to-buffer'.  Advising them
covers every entry that ends in a same-window display without replacing
`find-file' itself."
  :type '(repeat symbol)
  :group 'zettel-workspace)

(defvar zettel-workspace--ffw-routing nil
  "Non-nil while routing is placing a buffer.
The placement itself displays a buffer and so re-enters the advised
display primitives; this guard makes the routing non-recursive.")

;;;; ---- Root detection ----------------------------------------------------

(defun zettel-workspace--ffw-git-root (dir)
  "Return the git root of DIR using EXISTING git facilities, or nil.
Prefers `magit-toplevel' when Magit is loaded, then `vc-git-root', then
`git rev-parse --show-toplevel' run in DIR.  Every one of the three
resolves a linked worktree (whose `.git' is a FILE) as readily as an
ordinary checkout, which is why no ancestor walk is written here."
  (when (and dir (file-directory-p dir))
    (let ((root
           (cond
            ((fboundp 'magit-toplevel) (funcall 'magit-toplevel dir))
            (t nil))))
      (unless root
        (setq root (and (fboundp 'vc-git-root) (funcall 'vc-git-root dir))))
      (unless root
        (let ((out (zettel-workspace--git-string-quiet
                    "-C" dir "rev-parse" "--show-toplevel")))
          (when (and (stringp out)
                     (not (string-empty-p out))
                     (not (string-prefix-p "fatal" out)))
            (setq root out))))
      (when (and root (stringp root) (not (string-empty-p root)))
        root))))

(defvar zettel-workspace-find-file-workspace-root-function
  #'zettel-workspace--ffw-git-root
  "Function returning the git root of a directory, or nil.
THE INJECTION POINT for root detection: tests bind this to a fixture so
no test ever runs real git.  Production leaves it at
`zettel-workspace--ffw-git-root'.")

(defun zettel-workspace--ffw-under-home-p (root)
  "Return non-nil when canonical ROOT is at or below the user's home directory."
  (and root
       (let ((home (zettel-workspace--path-canonical "~"))
             (canon (zettel-workspace--path-canonical root)))
         (or (string= home canon)
             (string-prefix-p (file-name-as-directory home)
                              (file-name-as-directory canon))))))

(defun zettel-workspace--ffw-root-for-file (file)
  "Return the canonical git root owning FILE, or nil when it must not route.
Nil means \"open normally\": FILE has no git root, or its root lies
outside the user's home directory."
  (when-let* ((file file)
              (dir (file-name-directory (expand-file-name file)))
              (raw (funcall zettel-workspace-find-file-workspace-root-function dir))
              (root (zettel-workspace--path-canonical raw)))
    (if (zettel-workspace--ffw-under-home-p root)
        (progn
          (zettel-workspace--info '(:zettel-workspace-central "file routing precedes workspace selection") "find-file-workspace: root resolved file={file} root={root}"
                            :file file :root root)
          root)
      (zettel-workspace--log '(:zettel-workspace-central "file routing precedes workspace selection") "find-file-workspace: root outside home file={file} root={root}"
                       :file file :root root)
      nil)))

;;;; ---- Window placement --------------------------------------------------

(defun zettel-workspace--ffw-candidate-windows ()
  "Return the windows of the selected frame a file may be displayed in.
Excludes zettel panel windows (the file must not evict the agent) and
side windows (a popup is not where a file belongs)."
  (cl-remove-if
   (lambda (win)
     (or (zettel-workspace-window--side-window-p win)
         (zettel-workspace--agent-panel-buffer-p (window-buffer win))))
   (window-list nil 'no-minibuffer)))

(defun zettel-workspace--ffw-largest-window (windows)
  "Return the largest window in WINDOWS by total area, or nil when empty.
Ties keep the first window in WINDOWS, so the answer is deterministic."
  (car (sort (copy-sequence windows)
             (lambda (a b)
               (> (* (window-total-width a) (window-total-height a))
                  (* (window-total-width b) (window-total-height b)))))))

(defun zettel-workspace--ffw-split-left ()
  "Split the frame's main window so a new window takes its LEFT half.
The zettel panels stay in the surviving right half.  Splits the MAIN
window rather than the frame root so frame-level side windows are left
alone; `window-main-window' is the accessor for that, with the root
window as the fallback where it does not exist."
  (let ((base (if (fboundp 'window-main-window)
                  (funcall 'window-main-window)
                (frame-root-window))))
    (split-window base nil 'left)))

(defun zettel-workspace--ffw-place (buffer)
  "Display BUFFER in the current tab's largest non-zettel window.
Splits the main window left-of-the-panels when the tab has no such
window.  Returns the window BUFFER was placed in, or nil when no window
could be obtained."
  (let* ((candidates (zettel-workspace--ffw-candidate-windows))
         (win (if candidates
                  (zettel-workspace--ffw-largest-window candidates)
                (zettel-workspace--ffw-split-left))))
    (when (window-live-p win)
      (set-window-buffer win buffer)
      (select-window win)
      win)))

;;;; ---- Workspace acquisition ---------------------------------------------

(defun zettel-workspace--ffw-open-workspace (ws)
  "Open the closed workspace WS and its zettel panel.
The daemon owns the reopen, so this asks for it and nothing more; the
caller places the file only if the tab is actually open afterwards."
  (zettel-workspace-verb-open (zettel-workspace-verbs--ref ws))
  (zettel-workspace--ffw-open-panel))

(defun zettel-workspace--ffw-create-workspace (root)
  "Create a workspace for git root ROOT through the existing register verb.
Routes through `zettel-workspace-add-project-workspace' — Emacs's own
create/register path — rather than minting a second onboarding verb."
  (zettel-workspace-add-project-workspace (file-name-as-directory root))
  (zettel-workspace--ffw-open-panel))

(defun zettel-workspace--ffw-open-panel ()
  "Open the zettel panel in the current workspace when that is possible."
  (when (fboundp 'zettel-workspace-frontend-open-panel)
    (funcall 'zettel-workspace-frontend-open-panel)))

(defvar zettel-workspace-find-file-workspace-open-function
  #'zettel-workspace--ffw-open-workspace
  "Function opening the existing but closed workspace named by its argument.
Injected so tests can observe the request without reaching the daemon.")

(defvar zettel-workspace-find-file-workspace-create-function
  #'zettel-workspace--ffw-create-workspace
  "Function creating a workspace for the git root passed as its argument.
Injected so tests can observe the request without reaching the daemon.")

(defun zettel-workspace--ffw-already-here-p (ws buffer)
  "Return non-nil when BUFFER is already the current buffer inside WS.
This is the never-fight-the-user case: there is nothing to route."
  (and (equal ws (zettel-workspace--ws-current-name))
       (eq buffer (current-buffer))))

(defun zettel-workspace--ffw-switch-and-place (ws buffer)
  "Switch to WS and place BUFFER in it, when WS's tab is open.
Returns the window BUFFER was placed in, or nil when WS is not open —
which is the signal the caller falls back to ordinary display."
  (if (and (zettel-workspace--ws-known-p ws) (zettel-workspace--ws-open-p ws))
      (progn
        (zettel-workspace--ws-switch ws)
        (let ((win (zettel-workspace--ffw-place buffer)))
          (zettel-workspace--info ws "find-file-workspace: placed ws={ws} buffer={buffer} window={window}"
                            :ws ws :buffer (buffer-name buffer) :window (prin1-to-string win))
          win))
    (zettel-workspace--log ws "find-file-workspace: ws not open, no placement ws={ws}" :ws ws)
    nil))

(defvar zettel-workspace--ffw-refused (make-hash-table :test 'equal)
  "Roots whose acquisition verb SIGNALLED, keyed by canonical git root.

WHY THIS EXISTS.  Acquiring a workspace re-enters the display step:
creating one switches to its project, which visits that project's most
recent file, which reaches the advised display primitive again.  When
the acquisition SUCCEEDS that re-entry is harmless — the workspace is
then known and open, so the routing takes the switch-and-place branch
and stops.  When it FAILS, the re-entry re-attempts the very acquisition
that just failed, and the failure re-enters again: an unbounded retry
loop that wedges Emacs, which is exactly the shape of the
`void-function zettel-workspace--call-in-background-workspace' incident.

A root recorded here therefore does NOT route at all: it falls straight
through to ordinary display, so the user still gets the file.  The
record is cleared the moment that root's workspace does become open (see
`zettel-workspace--ffw-pending-fire'), so a fixed or later-arriving workspace
routes normally again without any timer, retry budget, or sleep.
`zettel-workspace-find-file-workspace-reset' clears it by hand.")

(defun zettel-workspace--ffw-refused-p (root)
  "Return non-nil when ROOT's acquisition verb has already been refused."
  (and (gethash root zettel-workspace--ffw-refused) t))

(defun zettel-workspace--ffw-refused-record (root)
  "Record ROOT as an acquisition that signalled, so it is not retried."
  (puthash root t zettel-workspace--ffw-refused))

(defun zettel-workspace--ffw-refused-clear (root)
  "Forget ROOT's recorded refusal, so it may route again."
  (when (gethash root zettel-workspace--ffw-refused)
    (zettel-workspace--info '(:zettel-workspace-central "file routing precedes workspace selection") "find-file-workspace: refusal cleared root={root}" :root root)
    (remhash root zettel-workspace--ffw-refused)))

(defvar zettel-workspace--ffw-pending (make-hash-table :test 'equal)
  "Pending one-shot placements, keyed by canonical git root.
Each value is the buffer to place the moment that root's tab appears.
PER ROOT AND LATEST WINS: a second visit into a root still waiting for
its tab replaces the first, because the user asked for the newer file.
An entry is cleared when it fires and when its verb is refused, so
nothing here outlives the arrival it is waiting for.")

(defun zettel-workspace--ffw-pending-register (root buffer)
  "Record BUFFER as the one-shot placement waiting on ROOT's tab."
  (zettel-workspace--info '(:zettel-workspace-central "file routing precedes workspace selection") "find-file-workspace: pending registered root={root} buffer={buffer}"
                    :root root :buffer (buffer-name buffer))
  (puthash root buffer zettel-workspace--ffw-pending))

(defun zettel-workspace--ffw-pending-drop (root reason)
  "Forget ROOT's pending placement, recording REASON."
  (when (gethash root zettel-workspace--ffw-pending)
    (zettel-workspace--info '(:zettel-workspace-central "file routing precedes workspace selection") "find-file-workspace: pending dropped root={root} reason={reason}"
                      :root root :reason reason)
    (remhash root zettel-workspace--ffw-pending)))

(defun zettel-workspace--ffw-pending-fire (&rest _)
  "Place every pending buffer whose workspace tab has now appeared.
Installed on `zettel-workspace-roster-update-functions', the hook the roster
runs after it has reconciled a push into tabs — so the ARRIVAL of the tab
is what fires a placement.  Nothing here polls, waits or schedules: a tab
that never arrives simply leaves its entry pending.

An entry whose buffer died is dropped rather than placed, and an entry
fires exactly ONCE because it is removed before the placement runs."
  (maphash
   (lambda (root _t)
     (let ((ws (zettel-workspace--ws-name-for-dir root)))
       (when (and ws (zettel-workspace--ws-known-p ws) (zettel-workspace--ws-open-p ws))
         (zettel-workspace--ffw-refused-clear root))))
   (copy-hash-table zettel-workspace--ffw-refused))
  (maphash
   (lambda (root buffer)
     (let ((ws (zettel-workspace--ws-name-for-dir root)))
       (cond
        ((not (buffer-live-p buffer))
         (zettel-workspace--ffw-pending-drop root "buffer-died"))
        ((and ws (zettel-workspace--ws-known-p ws) (zettel-workspace--ws-open-p ws))
         (remhash root zettel-workspace--ffw-pending)
         (zettel-workspace--info ws "find-file-workspace: tab arrived root={root} ws={ws} buffer={buffer}"
                           :root root :ws ws :buffer (buffer-name buffer))
         ;; The tab's ARRIVAL moves the frame, not a new gesture of the user's:
         ;; counting it would withdraw the landing the same visit asked for
         ;; (`zettel-workspace-host-automatic-switch').
         (let ((zettel-workspace-host-automatic-switch t))
           (zettel-workspace--ws-switch ws))
         (let ((win (zettel-workspace--ffw-place buffer)))
           (zettel-workspace--info ws "find-file-workspace: placed root={root} ws={ws} buffer={buffer} window={window}"
                             :root root :ws ws :buffer (buffer-name buffer) :window (prin1-to-string win)))))))
   (copy-hash-table zettel-workspace--ffw-pending)))

(add-hook 'zettel-workspace-roster-update-functions #'zettel-workspace--ffw-pending-fire)

;;;###autoload
(defun zettel-workspace-find-file-workspace-reset ()
  "Forget every pending placement and every recorded acquisition refusal.
The manual escape hatch for a root whose workspace never came up: after
this, visiting a file under it routes again from scratch."
  (interactive)
  (clrhash zettel-workspace--ffw-pending)
  (clrhash zettel-workspace--ffw-refused)
  (zettel-workspace--info '(:zettel-workspace-central "file routing precedes workspace selection") "find-file-workspace: reset pending and refusals")
  (message "zettel: find-file routing reset"))

(defun zettel-workspace--ffw-acquire (root buffer thunk)
  "Register BUFFER as ROOT's pending placement, then run THUNK to acquire it.
THUNK is the injected open or create verb.  Returns non-nil when the
display has been HANDLED — either placed immediately, because the tab was
already there when the verb returned, or held as the pending placement
that ROOT's tab arrival will fire.  A REFUSAL — the verb signalling —
drops the pending entry, is logged and messaged, and answers nil so the
caller falls back to ordinary display."
  (zettel-workspace--ffw-pending-register root buffer)
  (zettel-workspace--info '(:zettel-workspace-central "file routing precedes workspace selection") "find-file-workspace: verb sent root={root}" :root root)
  (condition-case err
      (progn
        (funcall thunk)
        (zettel-workspace--info '(:zettel-workspace-central "file routing precedes workspace selection") "find-file-workspace: verb answered root={root}" :root root)
        (or (when-let* ((ws (zettel-workspace--ws-name-for-dir root)))
              (when (zettel-workspace--ffw-switch-and-place ws buffer)
                (zettel-workspace--ffw-pending-drop root "placed-immediately")
                t))
            'pending))
    (error
     (zettel-workspace--ffw-pending-drop root "verb-refused")
     (zettel-workspace--ffw-refused-record root)
     (zettel-workspace--warn '(:zettel-workspace-central "file routing precedes workspace selection") "find-file-workspace: verb refused root={root} error={error}"
                       :root root :error (prin1-to-string err))
     (message "zettel: could not open the workspace for %s; opening the file here"
              root)
     nil)))

(defun zettel-workspace--ffw-route (buffer)
  "Route BUFFER into the workspace owning its file's git root.
Returns non-nil when the routing HANDLED the display — the file was
placed, or it is held as the pending placement its workspace's tab
arrival will fire — and nil when the caller must display BUFFER itself.
A held file is deliberately not shown anywhere in the meantime: the user
asked for it in its workspace, and a transient placement elsewhere is
the thing this routing exists to stop."
  (when-let* ((file (buffer-file-name buffer))
              (root (zettel-workspace--ffw-root-for-file file)))
    (let ((ws (zettel-workspace--ws-name-for-dir root)))
      (cond
       ((and ws (zettel-workspace--ffw-already-here-p ws buffer))
        (zettel-workspace--info ws "find-file-workspace: verb chosen root={root} ws={ws} verb=none reason=already-current file={file}"
                          :root root :ws ws :file file)
        nil)
       ((and ws (zettel-workspace--ws-known-p ws) (zettel-workspace--ws-open-p ws))
        (zettel-workspace--info ws "find-file-workspace: verb chosen root={root} ws={ws} verb=switch buffer={buffer}"
                          :root root :ws ws :buffer (buffer-name buffer))
        (zettel-workspace--ffw-switch-and-place ws buffer))
       ((zettel-workspace--ffw-refused-p root)
        (zettel-workspace--info '(:zettel-workspace-central "file routing precedes workspace selection") "find-file-workspace: verb chosen root={root} ws={ws} verb=none reason=refused-earlier buffer={buffer}"
                          :root root :ws ws :buffer (buffer-name buffer))
        nil)
       (ws
        (zettel-workspace--info ws "find-file-workspace: verb chosen root={root} ws={ws} verb=open buffer={buffer}"
                          :root root :ws ws :buffer (buffer-name buffer))
        (zettel-workspace--ffw-acquire
         root buffer
         (lambda () (funcall zettel-workspace-find-file-workspace-open-function ws))))
       (t
        (zettel-workspace--info '(:zettel-workspace-central "file routing precedes workspace selection") "find-file-workspace: verb chosen root={root} ws=nil verb=create buffer={buffer}"
                          :root root :buffer (buffer-name buffer))
        (zettel-workspace--ffw-acquire
         root buffer
         (lambda () (funcall zettel-workspace-find-file-workspace-create-function root))))))))

;;;; ---- The display-step advice -------------------------------------------

(defun zettel-workspace--ffw-target-buffer (arg)
  "Return the file-visiting buffer ARG names, or nil.
ARG is the first argument of an advised display primitive: a buffer
object, or the name of an existing buffer.  Anything that does not
resolve to a live buffer visiting a file is not routable."
  (let ((buf (cond ((bufferp arg) arg)
                   ((stringp arg) (get-buffer arg)))))
    (and buf (buffer-live-p buf) (buffer-file-name buf) buf)))

(defun zettel-workspace--ffw-display-advice (orig &rest args)
  "Route a file display into its owning workspace, else call ORIG on ARGS.
Installed as :around advice on
`zettel-workspace-find-file-workspace-display-fns'.
Returns the routed buffer when the routing displayed it — matching the
advised primitives, which answer with the buffer they displayed."
  (let ((buf (and zettel-workspace-find-file-workspace-enabled
                  (not zettel-workspace--ffw-routing)
                  (zettel-workspace--ffw-target-buffer (car args)))))
    (if (and buf
             (let ((zettel-workspace--ffw-routing t))
               (zettel-workspace--ffw-route buf)))
        buf
      (apply orig args))))

(dolist (fn zettel-workspace-find-file-workspace-display-fns)
  (advice-add fn :around #'zettel-workspace--ffw-display-advice))

(provide 'find-file-workspace)

;;; find-file-workspace.el ends here
