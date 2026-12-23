;;; window.el --- Centralized window-management helpers for Zettel -*- lexical-binding: t; -*-

;;; Commentary:

;; Single home for window-management primitives shared across the
;; Zettel package.  Before this module existed, identical
;; recipes for window hardening, subset-deletion, and side-window
;; awareness were inlined into panels.el, magit.el, session.el, and
;; keybindings.el — drift across the copies turned simple operations
;; (e.g. `SPC g g' opening magit) into surprising side-effects on
;; sibling windows.
;;
;; Conceptual scope:
;;
;;   • Panel registry (data describing each known panel kind).
;;   • Window finders (resolve a panel kind to a live window).
;;   • Hardening (dedicate, size-fix, delete-protect, preserve-size).
;;   • Subset deletion (`--delete-where' with side-window skipping by
;;     default — the SPC g g class of bug is fixed at this layer).
;;   • Focus + buffer-current dispatch.
;;   • Layout transactions (`--ensure-layout' for declarative target
;;     layouts that diff against current and apply minimum changes).
;;   • Per-workspace window-configuration save/restore.
;;   • Centralized hook install/uninstall.
;;
;; Out of scope (each lives in its own module and CALLS helpers here):
;;
;;   • Persp save/restore policy (panels.el / persp integration).
;;   • Hide-overlay (a buffer overlay, not a window).
;;   • Tab-bar shuffle.
;;   • Magit advice glue.
;;
;; Today the module ships the panel finders, per-window hardening, the
;; side-window-aware subset-deletion primitive (the helper that retired
;; the dedicated SPC-g-g bug), and the `--ensure-layout' reconciler;
;; the remaining bullets stay reserved for follow-up migrations.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

;; Cross-file forward declarations.  These sources load in the dependency
;; order config.el establishes and resolve each other's calls at call time,
;; so the declarations below exist for the byte-compiler alone.
(declare-function zettel-workspace--frontend-dispatch-show "frontends")
(declare-function zettel-workspace-popup-standing-in-for "popup" (buffer &optional frame))
(declare-function zettel-workspace--ws-current-name "workspace")
(declare-function zettel-workspace--ws-get "workspace")
(declare-function zettel-workspace--ws-log-scope "workspace" (ws))
(declare-function zettel-workspace-host-state "host")
(declare-function zettel-workspace-webhost-set-gate-admitted "webhost" (ws admitted))
(declare-function zettel-workspace-webhost-set-gate-height "webhost" (pixels))
(declare-function zettel-workspace-sidebar-view-show "sidebar-view" ())
(declare-function zettel-workspace-sidebar-view-window "sidebar-view" (&optional frame))
(declare-function zettel-workspace-sidebar-view-window-p "sidebar-view" (win))
(declare-function zettel-workspace-host-conn "host" (ws))
(declare-function zettel-workspace--input-buffer "input" (ws))
(declare-function json-encode-string "json" (string))

;; Special variables owned by other sources in this module, declared here
;; so the byte-compiler binds and reads them dynamically rather than
;; lexically.
(defvar zettel-workspace--eager-open-in-progress)
(defvar zettel-workspace-input-height-fraction)
(defvar zettel-workspace-input-height-line-offset)
(declare-function zettel-workspace-window-sizes-get "window-sizes")
(declare-function zettel-workspace-window-sizes-note "window-sizes")
(defvar zettel-workspace-input-border-width)
(defvar zettel-workspace-host-update-functions)

(require 'cl-lib)

;;;; --- Panel registry -----------------------------------------------------
;;
;; Reserved: populated in a follow-up step when callers are migrated.
;; The intended shape is:
;;
;;   '((:view   :fill main :buffer-key :frontend-buffer
;;              :harden (dedicate size-fix-width  delete-protect))
;;     (:input  :side below :buffer-key :input-buffer
;;              :height-frac zettel-workspace-input-height-fraction
;;              :harden (dedicate size-fix-height delete-protect preserve-size)))

;;;; --- Panel finders -----------------------------------------------------

(defun zettel-workspace-window--panel-buffer (kind &optional ws)
  "Return the buffer for panel KIND in workspace WS.

KIND ∈ (:view :input).  WS defaults to the current workspace.

Returns the buffer object regardless of liveness — callers needing
liveness must check `buffer-live-p' (matches the historical lookup
pattern this helper replaces).  Returns nil when the panel has not
been initialized.  Signals an error for an unknown KIND so typos
surface at call time.

WS is caller-supplied and may name any perspective, or none at all.  The
persp activation path asks this helper about persp-mode's own \"main\" and
\"none\", which own no durable log sink, and so does a caller that runs
outside every log context with no agent workspace current (the sidebar's
offset on `window-size-change-functions', right after startup activates
\"main\").  Lookups use the resolved name.  Records are scoped by
`zettel-workspace--ws-log-scope': a workspace's own sink when it has one, and an
explicit central request otherwise, with the name kept in their text.  A
bare nil scope would leave the record to the ambient context, and outside
one it has nowhere to go."
  (let* ((resolved-ws (or ws (zettel-workspace--ws-current-name)))
         (log-ws (zettel-workspace--ws-log-scope resolved-ws)))
    (pcase kind
      (:view
       (let ((buf (zettel-workspace--ws-get resolved-ws :frontend-buffer)))
         (zettel-workspace--log-verbose
          log-ws
          "window--panel-buffer: ws={ws} kind={kind} key=:frontend-buffer buffer={buffer} live={live}"
          :ws resolved-ws :kind (prin1-to-string kind) :buffer (prin1-to-string buf) :live (and buf (buffer-live-p buf)))
         buf))
      (:input
       (let ((buf (zettel-workspace--ws-get resolved-ws :input-buffer)))
         (zettel-workspace--log-verbose
          log-ws
          "window--panel-buffer: ws={ws} kind={kind} key=:input-buffer buffer={buffer} live={live}"
          :ws resolved-ws :kind (prin1-to-string kind) :buffer (prin1-to-string buf) :live (and buf (buffer-live-p buf)))
         buf))
      (_
       (zettel-workspace--log log-ws
                         "window--panel-buffer: ws={ws} unknown kind={kind}" :ws resolved-ws :kind (prin1-to-string kind))
       (error "zettel-workspace-window--panel-buffer: unknown KIND %S" kind)))))

(defun zettel-workspace-window--panel-window (kind &optional ws frame)
  "Return the live window displaying panel KIND, or nil.

KIND ∈ (:view :input).  WS defaults to the current workspace.
FRAME is passed through to `get-buffer-window' (nil = selected
frame, t = all frames, a frame value = that frame).

Guards on `buffer-live-p' so a stale buffer reference returns nil
rather than tripping `get-buffer-window' with a dead buffer."
  (let* ((resolved-ws (or ws (zettel-workspace--ws-current-name)))
         (buf (zettel-workspace-window--panel-buffer kind resolved-ws))
         (live (and buf (buffer-live-p buf)))
         (win (and live (get-buffer-window buf frame))))
    (zettel-workspace--log-verbose
     (zettel-workspace--ws-log-scope resolved-ws)
     "window--panel-window: ws={ws} kind={kind} buffer={buffer} live={live} frame={frame} found={found}"
     :ws resolved-ws :kind (prin1-to-string kind) :buffer (prin1-to-string buf) :live live :frame (prin1-to-string frame) :found (prin1-to-string win))
    win))

;;;; --- Side-window awareness ---------------------------------------------

(defun zettel-workspace-window--side-window-p (win &optional ws)
  "Return non-nil if WIN is a side window.
A side window is one created via `display-buffer-in-side-window' (or
equivalent), distinguished by a non-nil `window-side' window
parameter.  Treat these as exempt from generic layout-clearing
operations so commands that reset the main window tree (e.g.
`delete-other-windows', `zettel-workspace-magit-status-workspace') don't trample
frame-level side-window UI elements."
  (let* ((resolved-ws (or ws (zettel-workspace--ws-current-name)))
         (live (window-live-p win))
         (side (and live (window-parameter win 'window-side))))
    (zettel-workspace--log-verbose resolved-ws
                             "window--side-window-p: window={window} live={live} side={side}"
                             :window (prin1-to-string win) :live live :side (prin1-to-string side))
    side))

;;;; --- Saving and restoring a layout -------------------------------------

(defconst zettel-workspace-window--layout-parameters
  '(window-side window-slot no-other-window no-delete-other-windows
    mode-line-format window-size-fixed window-preserved-size)
  "Window parameters a saved layout records and its restore puts back.
The parameters a window gains when it becomes a side window (the
sidebar's `display-buffer-in-side-window' and its window parameters) or
a hardened panel (`zettel-workspace-window--harden'). 
`set-window-configuration'
REUSES the window objects a configuration names, and by default it saves
and restores no parameter but `window-persistent-parameters''s own.  So a
frame saved as one plain window, whose window then became the sidebar's
left side window, came back as that one window still carrying
`window-side' = left, and the frame then refused every split and every
`delete-other-windows' (2026-11-02).  Listed as persistent around both
the save and the restore, each comes back as it was saved, nil included.")

(defun zettel-workspace-window--with-layout-parameters (fn)
  "Call FN with `zettel-workspace-window--layout-parameters' persistent."
  (let ((window-persistent-parameters
         (append (mapcar (lambda (param) (cons param t))
                         zettel-workspace-window--layout-parameters)
                 window-persistent-parameters)))
    (funcall fn)))

(defun zettel-workspace-window--save-configuration ()
  "Return the selected frame's window configuration, for a later restore.
Saved with `zettel-workspace-window--layout-parameters' persistent; restore it
with `zettel-workspace-window--restore-configuration'."
  (zettel-workspace-window--with-layout-parameters #'current-window-configuration))

(defun zettel-workspace-window--restore-configuration (config &optional ws)
  "Restore CONFIG, saved by `zettel-workspace-window--save-configuration'.
Every window CONFIG names gets back the layout parameters it was saved
with (`zettel-workspace-window--layout-parameters').  WS names the workspace
for the record only.

THE MINI-WINDOW IS NEVER RESTORED.  CONFIG records the buffer the
mini-window showed, and a layout saved while a minibuffer was active
recorded that minibuffer (\" *Minibuf-1*\").  Restored after it exited,
the empty inactive minibuffer stood in the mini-window at depth 0, and
every cleared message then left the row in the frame\='s own background
rather than the minibuffer\='s painted ground (minibuffer-ground.el), until
something redrew it (2026-11-24).  Which minibuffer the mini-window shows
is Emacs\='s alone, so the restore leaves it as it stands."
  (zettel-workspace-window--with-layout-parameters
   (lambda () (set-window-configuration config nil t)))
  ;; The record reads the frame the restore left selected, never CONFIG:
  ;; CONFIG is opaque to everything but `set-window-configuration'.
  (let ((frame (selected-frame)))
    (zettel-workspace--log (zettel-workspace--ws-log-scope (or ws (zettel-workspace--ws-current-name)))
                     "window--restore-configuration: frame={frame} windows={windows} selected={selected}"
                     :frame (prin1-to-string frame) :windows (length (window-list frame 'nomini)) :selected (prin1-to-string (selected-window))))
  t)

;;;; --- Per-window hardening ----------------------------------------------

(cl-defun zettel-workspace-window--harden
    (win &key
         dedicate
         size-fix
         delete-protect
         preserve-size
         no-other-window
         fringes
         ws)
  "Apply a hardening recipe to WIN.

Centralizes the dedicate/size-fix/delete-protect/preserve-size
combinations that panel-style windows (view, input) all need.
Before this helper existed, the same four-line recipe was inlined
into 3+ call sites with subtle drift.

Each keyword is independent and may be omitted:

  :DEDICATE        non-nil → `set-window-dedicated-p WIN t'.

  :SIZE-FIX        Symbol passed to `set-window-parameter WIN
                   \\='window-size-fixed'.  Accepted values match
                   Emacs's `window-size-fixed' contract: `width',
                   `height', or `t' (both).  Window parameter (not
                   buffer-local) so the lock is per-window even
                   when the same buffer appears elsewhere.

  :DELETE-PROTECT  non-nil → sets `no-delete-other-windows' window
                   parameter so `delete-other-windows' refuses to
                   remove WIN.  Note: this is NOT enough on its
                   own — direct `delete-window' calls bypass this
                   parameter; the side-window-aware `--delete-where'
                   covers the rest.

  :PRESERVE-SIZE   Symbol controlling `window-preserve-size'.
                   Accepted values: `width', `height', `t' (both).
                   This is the only way to defend a window's size
                   against `window--resize-mini-window' (which
                   ignores `window-size-fixed' alone — see
                   `panels.el' input-panel comment for the gory
                   detail).

  :NO-OTHER-WINDOW non-nil → sets the `no-other-window' parameter
                   so `other-window' (keyboard nav) skips WIN.

  :FRINGES         nil (leave alone) | integer N (both fringes to
                   N px) | cons cell (LEFT . RIGHT).  Common
                   shorthand: pass 0 to hide both fringes (and so
                   the wrap-continuation glyph).

  :WS              Workspace used only for diagnostics.  When omitted,
                   diagnostics use the current workspace."
  (let* ((resolved-ws (or ws (zettel-workspace--ws-current-name)))
         (live (window-live-p win)))
    (zettel-workspace--log resolved-ws
                     "window--harden: window={window} live={live} dedicate={dedicate} size-fix={size_fix} delete-protect={delete_protect} preserve-size={preserve_size} no-other-window={no_other_window} fringes={fringes}"
                     :window (prin1-to-string win) :live live :dedicate (prin1-to-string dedicate) :size_fix (prin1-to-string size-fix) :delete_protect (prin1-to-string delete-protect) :preserve_size (prin1-to-string preserve-size)
                     :no_other_window (prin1-to-string no-other-window) :fringes (prin1-to-string fringes))
    (when (and live dedicate)
      (set-window-dedicated-p win t))
    (when (and live size-fix)
      (set-window-parameter win 'window-size-fixed size-fix))
    (when (and live delete-protect)
      (set-window-parameter win 'no-delete-other-windows t))
    (when (and live no-other-window)
      (set-window-parameter win 'no-other-window t))
    (when (and live preserve-size)
      (cond
       ((eq preserve-size 'width)
        (zettel-workspace--log-verbose resolved-ws
                                 "window--harden: preserve-size=width window={window}" :window (prin1-to-string win))
        (window-preserve-size win t t))
       ((eq preserve-size 'height)
        (zettel-workspace--log-verbose resolved-ws
                                 "window--harden: preserve-size=height window={window}" :window (prin1-to-string win))
        (window-preserve-size win nil t))
       ((eq preserve-size t)
        (zettel-workspace--log-verbose resolved-ws
                                 "window--harden: preserve-size=both window={window}" :window (prin1-to-string win))
        (window-preserve-size win t t)
        (window-preserve-size win nil t))
       (t
        (zettel-workspace--log-verbose resolved-ws
                                 "window--harden: preserve-size=unrecognized value={value} window={window}"
                                 :value (prin1-to-string preserve-size) :window (prin1-to-string win)))))
    (when (and live fringes)
      (cond
       ((integerp fringes)
        (zettel-workspace--log-verbose resolved-ws
                                 "window--harden: fringes=uniform value={value} window={window}"
                                 :value (prin1-to-string fringes) :window (prin1-to-string win))
        (set-window-fringes win fringes fringes nil))
       ((and (consp fringes)
             (integerp (car fringes))
             (integerp (cdr fringes)))
        (zettel-workspace--log-verbose resolved-ws
                                 "window--harden: fringes=asymmetric left={left} right={right} window={window}"
                                 :left (prin1-to-string (car fringes)) :right (prin1-to-string (cdr fringes)) :window (prin1-to-string win))
        (set-window-fringes win (car fringes) (cdr fringes) nil))
       (t
        (zettel-workspace--log-verbose resolved-ws
                                 "window--harden: fringes=unrecognized value={value} window={window}"
                                 :value (prin1-to-string fringes) :window (prin1-to-string win)))))))

;;;; --- The composer's frame-wide height ----------------------------------------
;;
;; The composer (`*agent-panel-input-WS*') must be the SAME height in
;; every workspace and keep that height for the life of the frame, unless
;; the owner resizes it by hand (window-sizes.el stores it).  It
;; used not to be: the mount split its host window by
;; `zettel-workspace-input-height-fraction' of THAT WINDOW's height at THAT
;; INSTANT, so the number of lines depended on what the frame happened
;; to look like when the workspace was mounted — a second tab-bar row,
;; a bottom window that had not been cleared yet, a frame still at its
;; pre-fullscreen size during a hidden startup — and every remount
;; (`zettel-workspace-window--ensure-layout' repairs the pair through the
;; same display path) re-sampled that moving base.  Both of the
;; owner-reported symptoms, workspaces disagreeing with each other and
;; one workspace changing over time, are that one sampling bug.
;;
;; The height is therefore computed ONCE per frame geometry and cached
;; in a frame parameter, so every mount on that frame — first mount,
;; remount, repair, or a restored workspace — asks for the same number
;; of lines.  The number itself is unchanged from what the healthy case
;; always produced: the declared fraction of the frame's main area
;; (`frame-root-window'), which is exactly what the host window measured
;; when the mount found the frame in the state it expects.
;;
;; The height is a number of WHOLE TEXT LINES of the composer's body, and
;; it is applied in pixels: the body is that many lines of
;; `zettel-workspace-window--input-line-pixels' each, with the border's header and
;; mode lines and the divider added on top
;; (`zettel-workspace-window--input-chrome-pixels').  Sizing a window by
;; total lines left a body of a line count with a fraction in it, and
;; Emacs scrolls the first line half out of view to show the cursor on the
;; partial last one.
;;
;; The cache key is the frame's TEXT height, so a genuine frame resize
;; re-derives while a tab-bar row appearing or disappearing (which
;; shrinks the main area without changing the frame's text height) does
;; not.

(defconst zettel-workspace-window--input-height-minimum 2
  "Fewest body text lines the composer may be given.
A frame small enough to drive the declared fraction below this would
produce a composer with no usable body; the floor keeps two typing lines
rather than letting the arithmetic decide.")

(defconst zettel-workspace-window--input-height-parameter 'zettel-workspace-input-height
  "Frame parameter caching the composer height for a frame.
Value is a cons (FRAME-TEXT-HEIGHT . LINES): the geometry the height was
derived from, and the height itself.  The geometry is (FRAME-HEIGHT . STORED),
STORED the user's stored fraction (window-sizes.el) or nil.  A mismatch on the
car re-derives.")

(defun zettel-workspace-window--input-height (&optional frame ws)
  "Return the composer's height in whole body text lines for FRAME.

FRAME defaults to the selected frame; WS names the workspace for
diagnostics only.  The value is derived once per frame geometry from
`zettel-workspace-input-height-fraction' of the frame's main area, adjusted by
`zettel-workspace-input-height-line-offset', and cached
in `zettel-workspace-window--input-height-parameter', so every mount on the
frame — including a remount, a layout repair, and a restored workspace
— receives the same number.  A hand resize of a composer is stored by
window-sizes.el and replaces the derived number.  Never smaller than
`zettel-workspace-window--input-height-minimum'."
  (let* ((frame (or frame (selected-frame)))
         (log-ws (zettel-workspace--ws-log-scope (or ws (zettel-workspace--ws-current-name))))
         (stored (zettel-workspace-window-sizes-get 'input))
         (key (cons (frame-height frame) stored))
         (cached (frame-parameter frame zettel-workspace-window--input-height-parameter)))
    (if (and (consp cached) (equal (car cached) key) (integerp (cdr cached)))
        (progn
          (zettel-workspace--log log-ws
                           "window--input-height: source=frame-cache frame={frame} frame-height={frame_height} lines={lines}"
                           :frame (prin1-to-string frame) :frame_height (car key) :lines (cdr cached))
          (cdr cached))
      (let* ((base (window-total-height (frame-root-window frame)))
             (lines (max zettel-workspace-window--input-height-minimum
                         (if stored
                             (round (* stored base))
                           (+ (round (* zettel-workspace-input-height-fraction base))
                              zettel-workspace-input-height-line-offset)))))
        (set-frame-parameter frame zettel-workspace-window--input-height-parameter
                             (cons key lines))
        (zettel-workspace--log log-ws
                         "window--input-height: source=computed frame={frame} frame-height={frame_height} main-area-height={main_area_height} fraction={fraction} offset={offset} floor={floor} lines={lines}"
                         :frame (prin1-to-string frame) :frame_height (car key) :main_area_height base :fraction (prin1-to-string zettel-workspace-input-height-fraction)
                         :offset zettel-workspace-input-height-line-offset
                         :floor zettel-workspace-window--input-height-minimum :lines lines)
        lines))))

(defconst zettel-workspace-window--input-border-rows 2
  "Rows of the composer's border that take height: its header and mode lines.
Every composer buffer shows both (`zettel-workspace--input-draw-border').")

(defun zettel-workspace-window--input-line-pixels (&optional frame)
  "Return the pixel height of one composer text line on FRAME.
Read in a plain buffer rather than a workspace's composer, so every
workspace's composer, and the gate standing in for one, share one number."
  (with-selected-frame (or frame (selected-frame))
    (with-temp-buffer (default-line-height))))

(defun zettel-workspace-window--input-box-pixels (lines &optional frame)
  "Return the pixel height of a bordered composer of LINES text lines on FRAME.
THE ONE SIZE the composer and the cold gate standing in for it both take:
the text lines and the border's top and bottom rows, and nothing outside
the border.  The composer's window adds its divider below it
\(`zettel-workspace-window--apply-height'), and the gate's card is told it as it
is (`zettel-workspace-window-sync-gate-height')."
  (+ (* lines (zettel-workspace-window--input-line-pixels frame))
     (* zettel-workspace-window--input-border-rows zettel-workspace-input-border-width)))

(defun zettel-workspace-window--input-chrome-pixels (win)
  "Return the pixels of WIN that are not its body text: the composer's chrome.
The border's rows, each `zettel-workspace-input-border-width' tall, and the
bottom divider.  Counted from what the program draws, not measured off
WIN, because a window's header and mode line heights read as an estimate
until its first redisplay, and a mount sizes the composer before that."
  (+ (zettel-workspace-window--input-box-pixels 0 (window-frame win))
     (window-bottom-divider-width win)))

(defun zettel-workspace-window--input-body-lines (win)
  "Return the whole text lines WIN's body holds, rounded to the nearest."
  (round (- (window-pixel-height win) (zettel-workspace-window--input-chrome-pixels win))
         (zettel-workspace-window--input-line-pixels (window-frame win))))

(defun zettel-workspace-window--apply-height (win lines &optional ws)
  "Make WIN's body exactly LINES whole text lines, returning the lines it ends at.

The body's pixel height is LINES times
`zettel-workspace-window--input-line-pixels', so the text area never ends in a
partial line, which Emacs scrolls the first line out of view to show the
cursor on.  The chrome around it
\(`zettel-workspace-window--input-chrome-pixels') is added on top.

The split that creates the composer already asks for about LINES, so this
is the check that the frame actually granted them: `split-window' clamps
against `window-min-height' and the host's own size, and a clamped
composer is the visible defect.  A refused resize is RECORDED with the
error it refused with (at debug — a composer a line short is cosmetic
and must not abort the mount that carries the user's session) and the
height WIN really has is returned, so the caller's record is the truth
and never the request."
  (let ((log-ws (zettel-workspace--ws-log-scope (or ws (zettel-workspace--ws-current-name)))))
    (unless (window-live-p win)
      (error "zettel-workspace-window--apply-height: window %S is not live" win))
    (let ((actual (window-pixel-height win))
          (target (+ (zettel-workspace-window--input-box-pixels lines (window-frame win))
                     (window-bottom-divider-width win))))
      (if (= actual target)
          (zettel-workspace--log log-ws
                           "window--apply-height: outcome=already-exact window={window} lines={lines}"
                           :window (prin1-to-string win) :lines lines)
        (condition-case err
            (progn
              (window-resize win (- target actual) nil nil t)
              ;; A preserved height is the size Emacs defends for WIN, so a
              ;; height preserved before this resize is re-taken at the new
              ;; one, or the next rebalance would put the old one back.
              (when (window-preserved-size win)
                (window-preserve-size win nil t))
              (zettel-workspace-window-sizes-note 'input win)
              (zettel-workspace--log log-ws
                               "window--apply-height: outcome=resized window={window} from={from} to={to} actual={actual}"
                               :window (prin1-to-string win) :from actual :to target :actual (window-pixel-height win)))
          (error
           (zettel-workspace--log log-ws
                            "window--apply-height: outcome=refused window={window} from={from} requested={requested} actual={actual} err={err}"
                            :window (prin1-to-string win) :from actual :requested target :actual (window-pixel-height win) :err (prin1-to-string err)))))
      (zettel-workspace-window--input-body-lines win))))

;;;; --- Re-asserting the composer's height ---------------------------------
;;
;; The owner may resize the composer by hand, such as by dragging its
;; divider.  The window is not size-locked, so the drag takes, and
;; window-sizes.el stores it as the user's size, which
;; `zettel-workspace-window--input-height' then derives every composer's height
;; from, so a reconcile or a remount keeps it.  The same observer then puts
;; the composer itself, and the gate's height, on that number at once
;; (`zettel-workspace-window-settle-input-height').

(defun zettel-workspace-window--ensure-input-height (ws input-win)
  "Re-assert WS's composer height on INPUT-WIN, non-nil when it changed.
The mount sizes the composer once (`zettel-workspace-window--apply-height'), but
the frame's composer height can move afterwards: a hand resize in another
workspace changed it, or the frame did.  Every composer therefore answers
to `zettel-workspace-window--input-height', the one source, at the mount and at
every layout reconcile.  A resize the frame refuses leaves the height as
it was and answers nil, so the reconcile does not re-trigger itself on a
height it cannot change."
  (let* ((target (zettel-workspace-window--input-height (window-frame input-win) ws))
         (before (window-pixel-height input-win)))
    (zettel-workspace-window--apply-height input-win target ws)
    (/= before (window-pixel-height input-win))))

(defun zettel-workspace-window--unharden (win)
  "Undo every lock `zettel-workspace-window--harden' can put on WIN, but its
fringes.
Lifts the dedication, the `window-size-fixed', `no-delete-other-windows'
and `no-other-window' parameters, and the preserved width and height, so
WIN takes another buffer, splits, resizes and deletes as a plain window.
The one way a hardened panel window is given back to ordinary use."
  (when (window-live-p win)
    (set-window-dedicated-p win nil)
    (set-window-parameter win 'window-size-fixed nil)
    (set-window-parameter win 'no-delete-other-windows nil)
    (set-window-parameter win 'no-other-window nil)
    (window-preserve-size win t nil)
    (window-preserve-size win nil nil)))

;;;; --- Deletion, or its structural substitute -----------------------------
;;
;; A frame's SOLE ordinary window and the minibuffer window cannot be
;; deleted; `delete-window' signals "Attempt to delete minibuffer or sole
;; ordinary window" and its siblings.  Every Zettel teardown path that
;; targets a window has to answer the same question — what happens when the
;; window is the last one — and answering it with a `condition-case' answers
;; it WRONGLY: the error is caught, the window survives, and the buffer the
;; teardown was retiring stays on screen in a workspace that no longer owns
;; it.  That is the observed close-path failure (the
;; `window--delete-buffer-windows' error logged closing
;; slack-core-chess-ai-cxo) and the observed post-merge one (a dead
;; workspace's panel left displayed).
;;
;; `zettel-workspace-window--delete-or-neutralize' answers it once, for every
;; caller: delete when the window is deletable, and otherwise SWITCH it to a
;; fallback buffer.  The undeletable window is never asked to be deleted, so
;; the error is not caught — it is not raised.  Un-dedicating first is part
;; of the same guarantee: `set-window-buffer' signals on a STRONGLY dedicated
;; window, which is exactly what Zettel's own hardened panels are, and
;; that signal is the `strongly-dedicated-window' error seen right after a
;; merge.

;; THE ONE DELETABILITY QUESTION.  `one-window-p' does not answer it: the
;; sidebar is a side window on every frame (sidebar-view.el), so a frame
;; whose main area holds ONE window is never `one-window-p', yet that window
;; is the frame's main window and `delete-window' refuses it ("Attempt to
;; delete main window").  Asked that way, a switch's stale-composer reclaim
;; aborted its whole activation and left the composer alone on the frame
;; with no webview (2026-11-20).

(defun zettel-workspace-window--deletable-p (win)
  "Non-nil when `delete-window' can delete WIN as an ordinary window.
That is `window-deletable-p' answering t.  A frame's sole ordinary window,
and its MAIN window while side windows stand beside it (the sidebar is
one), answer otherwise, and `delete-window' signals on them."
  (eq (window-deletable-p win) t))

(defun zettel-workspace-window--delete-or-neutralize (win &optional fallback ws)
  "Delete WIN, or switch it to FALLBACK when WIN cannot be deleted.
Returns `deleted' when WIN was deleted, `neutralized' when its buffer was
switched instead, and nil when WIN was not live to begin with.

FALLBACK defaults to `doom-fallback-buffer'.  WS is used only for
workspace-scoped diagnostics.

Unhardens WIN first (`zettel-workspace-window--unharden'): a hardened
Zettel panel is STRONGLY dedicated, which blocks both the deletion
and the buffer switch that stands in for it.

The minibuffer window is never a valid target and is neutralized-by-doing
nothing rather than touched — it holds no buffer a teardown owns.

Signals when WIN is undeletable and no live fallback buffer exists,
rather than silently leaving a retired buffer on screen."
  (cond
   ((not (window-live-p win)) nil)
   ((window-minibuffer-p win)
    (zettel-workspace--log-verbose ws "window--delete-or-neutralize: skip-minibuffer window={window}" :window (prin1-to-string win))
    nil)
   (t
    (zettel-workspace-window--unharden win)
    (if (zettel-workspace-window--deletable-p win)
        (progn
          (zettel-workspace--log ws "window--delete-or-neutralize: deleting window={window} buffer={buffer}"
                           :window (prin1-to-string win) :buffer (zettel-workspace--safe-buffer-name (window-buffer win)))
          (delete-window win)
          'deleted)
      (let ((fb (or fallback
                    (and (fboundp 'doom-fallback-buffer) (doom-fallback-buffer)))))
        (zettel-workspace--log ws
                         "window--delete-or-neutralize: window={window} undeletable (deletable-p={deletable_p}) — switching buffer={buffer} to fallback={fallback}"
                         :window (prin1-to-string win) :deletable_p (prin1-to-string (window-deletable-p win))
                         :buffer (zettel-workspace--safe-buffer-name (window-buffer win))
                         :fallback (zettel-workspace--safe-buffer-name fb))
        (unless (and fb (buffer-live-p fb))
          ;; No buffer to neutralize the window with: fail loudly rather than
          ;; leave a retired workspace's panel displayed.
          (error "zettel-workspace-window--delete-or-neutralize: no fallback buffer for undeletable window %s"
                 win))
        (set-window-buffer win fb)
        'neutralized)))))

(defun zettel-workspace--safe-buffer-name (b)
  "Return the name of buffer B if non-nil, otherwise nil.
Lives here rather than in panels.el because window.el is the lower of the
two layers that label buffers in their records, and both call this."
  (and b (buffer-name b)))

;;;; --- Subset deletion ---------------------------------------------------

(cl-defun zettel-workspace-window--delete-where
    (predicate &key (skip-side-windows t) frame ws caller predicate-name)
  "Delete each live window for which PREDICATE returns non-nil.

PREDICATE is called with the window as its single argument.  Returns
the list of windows that were deleted (useful for callers wanting to
verify the sweep took effect).

CALLER names the sweep that asked (\"sync-panels\"), and PREDICATE-NAME
says in words which windows PREDICATE matches; both are required and
every record of the sweep carries them.  2026-10-26: a delete of an
`*agent-frontend-...*' window failed with \"Deletion failed\", and its
record named neither, so nothing said which sweep had asked for it.

The minibuffer window is ALWAYS preserved and never passed to
PREDICATE: it is undeletable and only appears in `window-list'
transiently while a minibuffer is active.

When SKIP-SIDE-WINDOWS is non-nil (the default), windows with a
non-nil `window-side' parameter are unconditionally preserved
regardless of PREDICATE.  This is the side-window-aware default that
prevents layout-clearing commands from destroying frame-level
side-window UI elements.  Pass nil ONLY when the caller genuinely
wants to clear side windows too (e.g. a full-frame fullscreen toggle
that should reduce to a single panel).

FRAME limits the scan; defaults to the selected frame.  WS is used only for
workspace-scoped diagnostics; when omitted the current workspace is used.
Deletion is
wrapped in `condition-case' so one undeletable window doesn't abort
the sweep — the error is logged via `zettel-workspace--warn' and iteration
continues.

When the caller knows the target buffer ahead of time, prefer
`zettel-workspace-window--delete-buffer-windows' — it's both simpler at
the call site and intentionally bypasses the side-window skip
(because targeting a specific buffer means the caller has already
opted into specificity)."
  (let* ((resolved-ws (or ws (zettel-workspace--ws-current-name)))
         (windows (window-list frame))
         (deleted '()))
    (unless (and (stringp caller) (not (string-empty-p caller))
                 (stringp predicate-name) (not (string-empty-p predicate-name)))
      (zettel-workspace--fatal resolved-ws
                         "window--delete-where: unnamed sweep caller={caller} predicate={predicate}"
                         :caller (prin1-to-string caller) :predicate (prin1-to-string predicate-name)))
    (zettel-workspace--log resolved-ws
                     "window--delete-where: begin caller={caller} predicate={predicate} frame={frame} skip-side-windows={skip_side_windows} windows={windows}"
                     :caller caller :predicate predicate-name :frame (prin1-to-string frame)
                     :skip_side_windows (prin1-to-string skip-side-windows) :windows (length windows))
    (dolist (win windows)
      (cond
       ((not (window-live-p win))
        (zettel-workspace--log-verbose resolved-ws
                                 "window--delete-where: skip-dead window={window}" :window (prin1-to-string win)))
       ;; Never sweep the minibuffer window.  `window-list' includes it
       ;; whenever a minibuffer is active, and this sweep can run
       ;; mid-minibuffer — the debounced `on-window-change' idle timer fires
       ;; while the `SPC p p' picker is open.  `delete-window' always refuses
       ;; the minibuffer ("Attempt to delete minibuffer or sole ordinary
       ;; window"), so it is never a valid layout-sweep target; excluding it
       ;; here protects every caller and predicate rather than relying on
       ;; each one to filter it.
       ((window-minibuffer-p win)
        (zettel-workspace--log-verbose resolved-ws
                                 "window--delete-where: skip-minibuffer window={window}" :window (prin1-to-string win)))
       ((and skip-side-windows
             (zettel-workspace-window--side-window-p win resolved-ws))
        (zettel-workspace--log-verbose resolved-ws
                                 "window--delete-where: skip-side window={window}" :window (prin1-to-string win)))
       ((not (funcall predicate win))
        (zettel-workspace--log-verbose resolved-ws
                                 "window--delete-where: predicate=false window={window}" :window (prin1-to-string win)))
       (t
        (zettel-workspace--log-verbose resolved-ws
                                 "window--delete-where: predicate=true deleting window={window}" :window (prin1-to-string win))
        (condition-case err
            (progn
              (delete-window win)
              (push win deleted)
              (zettel-workspace--log resolved-ws
                               "window--delete-where: deleted caller={caller} window={window}" :caller caller :window (prin1-to-string win)))
          (error
           ;; Three structural delete-window errors are benign here —
           ;; they fire when prior iterations have already collapsed the
           ;; tree such that this window is the sole remaining
           ;; main/side/frame window.  The sweep's job is best-effort
           ;; trimming, not strict deletion, so swallow these quietly
           ;; instead of dumping a scary [zettel] error into
           ;; *Messages* on every `SPC w f' that lands in this shape
           ;; (the original `SPC w f' regression).  Any other failure
           ;; is still surfaced.
           (if (zettel-workspace-window--benign-undeletable-error-p err resolved-ws)
               (zettel-workspace--log resolved-ws
                                "window--delete-where: skip-undeletable caller={caller} predicate={predicate} window={window} error={error}"
                                :caller caller :predicate predicate-name :window win :error (prin1-to-string err))
             (zettel-workspace--warn resolved-ws
                               "window--delete-where: could not delete caller={caller} predicate={predicate} window={window} buffer={buffer} error={error}"
                               :caller caller :predicate predicate-name :window win
                               :buffer (zettel-workspace--safe-buffer-name (window-buffer win))
                               :error (prin1-to-string err))))))))
    (setq deleted (nreverse deleted))
    (zettel-workspace--log resolved-ws
                     "window--delete-where: complete caller={caller} deleted-count={deleted_count} deleted={deleted}"
                     :caller caller :deleted_count (length deleted) :deleted (prin1-to-string deleted))
    deleted))

(defun zettel-workspace-window--benign-undeletable-error-p (err &optional ws)
  "Return non-nil when ERR is one of `delete-window's structural refusals.
Matches the three error strings Emacs raises when a window is the sole
remaining main/side/ordinary window of its frame — these are expected
mid-sweep outcomes and should not be reported as failures.  WS is used only
for diagnostics."
  (let ((benign
         (and (consp err)
              (eq (car err) 'error)
              (stringp (cadr err))
              (or (string-prefix-p "Attempt to delete main window of frame" (cadr err))
                  (string-prefix-p "Attempt to delete sole side window of frame" (cadr err))
                  (string-prefix-p "Attempt to delete sole ordinary window of frame" (cadr err))))))
    (zettel-workspace--log-verbose ws
                             "window--benign-undeletable-error-p: err={err} benign={benign}"
                             :err (prin1-to-string err) :benign benign)
    benign))

(cl-defun zettel-workspace-window--delete-buffer-windows
    (buf &key (all-frames t) ws)
  "Delete every live window currently displaying BUF.

ALL-FRAMES has the same semantics as `get-buffer-window-list's
ALL-FRAMES argument — default `t' scans every frame; `nil' scans
only the selected frame; a frame value scans that frame's windows.
WS is used only for workspace-scoped diagnostics; when omitted the current
workspace is used.

This helper deliberately bypasses the side-window skip that
`--delete-where' applies, because the caller is targeting a specific
buffer — if BUF lives in a side window, that side window is the
precise target.

A nil BUF or a killed BUF is a no-op (returns nil).

A window that CANNOT be deleted — the frame's sole ordinary window, or
the minibuffer — is never asked to be.  Each target goes through
`zettel-workspace-window--delete-or-neutralize', which switches such a window
to the fallback buffer instead, so BUF stops being displayed either way.
That is the whole difference from the old shape, which called
`delete-window' unconditionally and logged the resulting \"Attempt to
delete minibuffer or sole ordinary window\" as a failure while leaving
the retired buffer on screen.

Remaining errors are still caught per window and logged via
`zettel-workspace--warn', so one problem window does not abort the sweep.
Returns the list of windows that were actually deleted; a neutralized
window is not in that list, because it is still a live window."
  (let* ((resolved-ws (or ws (zettel-workspace--ws-current-name)))
         (live (and buf (buffer-live-p buf)))
         (windows (and live (get-buffer-window-list buf nil all-frames)))
         (deleted '()))
    (zettel-workspace--log resolved-ws
                     "window--delete-buffer-windows: begin buffer={buffer} live={live} all-frames={all_frames} candidates={candidates}"
                     :buffer (prin1-to-string buf) :live live :all_frames (prin1-to-string all-frames) :candidates (length windows))
    (when live
      (dolist (win windows)
        (if (not (window-live-p win))
            (zettel-workspace--log-verbose resolved-ws
                                     "window--delete-buffer-windows: skip-dead window={window}" :window (prin1-to-string win))
          (zettel-workspace--log-verbose resolved-ws
                                   "window--delete-buffer-windows: retiring window={window}" :window (prin1-to-string win))
          (condition-case err
              (when (eq (zettel-workspace-window--delete-or-neutralize win nil resolved-ws)
                        'deleted)
                (push win deleted)
                (zettel-workspace--log resolved-ws
                                 "window--delete-buffer-windows: deleted window={window}" :window (prin1-to-string win)))
            (error
             (zettel-workspace--warn resolved-ws
                               "window--delete-buffer-windows: could not retire {win}: {err}"
                               :win win :err (prin1-to-string err)))))))
    (setq deleted (nreverse deleted))
    (zettel-workspace--log resolved-ws
                     "window--delete-buffer-windows: complete deleted-count={deleted_count} deleted={deleted}"
                     :deleted_count (length deleted) :deleted (prin1-to-string deleted))
    deleted))

;;;; --- Layout reconciliation -----------------------------------------------

(defun zettel-workspace-window--panels-restorable-p (ws)
  "Return non-nil when WS's panel pair can be remounted through its frontend.
The one hard requirement is a live VIEW buffer: the mount recipe
\(`zettel-workspace--frontend-display-webview') recreates a dead or nil input
buffer on the way in (`zettel-workspace--ensure-input-buffer'), but a dead
view buffer would send the show dispatch down the open path — booting a
webview (and possibly a daemon session), which no implicit restore path
may do.  Shared by every implicit restore path — the window-change
reconciler (`zettel-workspace-window--ensure-layout'), the persp-switch
restore (`zettel-workspace--ensure-own-panels-on-persp-switch'), and the
frame reclaim (`zettel-workspace--reclaim-frame-fullscreen') — so their
eligibility checks cannot drift."
  (let* ((view-buf (zettel-workspace-window--panel-buffer :view ws))
         (restorable (buffer-live-p view-buf)))
    ;; Scoped through `--ws-log-scope': the panels-open default now
    ;; consults this for the workspace a persp switch just activated, which
    ;; includes persp-mode's own "main"/"none" placeholders that own no
    ;; durable sink — an unscreened record for one is unroutable.
    (zettel-workspace--log-verbose (zettel-workspace--ws-log-scope ws)
                             "window--panels-restorable-p: ws={ws} view-buffer={view_buffer} live={live}"
                             :ws ws :view_buffer (prin1-to-string view-buf) :live restorable)
    restorable))

;;;; --- The gate hides the input window ---------------------------------------

(defun zettel-workspace-input-hidden-p (ws)
  "Return non-nil when a gate standing on WS hides its input window.
The daemon's host view states the gate (`HostWorkspace.gate'); while it
stands the gate's answer replaces the composer, so the input window is
not laid out and the webview, grown into its space, docks the gate's
banner at the bottom, once Emacs admits it there
\(`zettel-workspace-window-sync-gate-admission').  An unnamed gate
\(set, no arm this build knows) hides the input too."
  (and ws (plist-get (zettel-workspace-host-state ws) :gate) t))

(defun zettel-workspace-window-sync-gate-height (&optional frame ws)
  "Tell the host the one height every cold gate takes; answer it in pixels.
THE GATE IS THE COMPOSER'S SIZE, BORDER INCLUDED: the height is the box of
a composer on FRAME (`zettel-workspace-window--input-box-pixels' of
`zettel-workspace-window--input-height'), derived and never measured off a
window, and it belongs to no workspace.  WS is for diagnostics only.  The
host sends it on only when it changed."
  (let* ((frame (or frame (selected-frame)))
         (pixels (zettel-workspace-window--input-box-pixels
                  (zettel-workspace-window--input-height frame ws) frame)))
    (zettel-workspace-webhost-set-gate-height pixels)
    pixels))

(defun zettel-workspace-window-settle-input-height (frame)
  "Put FRAME's composer, and the gates' height, on the one composer height.
Run by the resize observer (`zettel-workspace-window-sizes-observe') after it
stored what the user chose, so a composer dragged between two whole lines
snaps to the nearest, and every gate follows the resize at once, standing
or not.  A frame showing no panel is left alone, and so is every frame
while a minibuffer is open: it takes its room from the panels, and its
close changes their sizes again."
  (let* ((ws (zettel-workspace--ws-current-name))
         (input-win (and ws (zettel-workspace-window--panel-window :input ws frame)))
         (view-win (and ws (zettel-workspace-window--panel-window :view ws frame))))
    (when (and (or input-win view-win) (not (active-minibuffer-window)))
      (when input-win (zettel-workspace-window--ensure-input-height ws input-win))
      (zettel-workspace-window-sync-gate-height frame ws))))

(defun zettel-workspace-window-sync-gate-admission (ws)
  "Admit WS's gate while its composer is off screen for it; withdraw it else.
A GATE AND A COMPOSER ARE NEVER ON SCREEN TOGETHER (owner, 2026-12-22).
Emacs lays the composer out, so this is the one judgment of whether a gate
may be drawn, and it reads the window itself: WS's gate is admitted only
while a gate stands on it (`zettel-workspace-input-hidden-p') AND no window
shows its composer.  Whatever draws a gate (WS's page, or the chrome view
for a workspace with no page) draws none it is not admitted for, so a gate
left on a page by any fault stays undrawn.

An admitted gate fills the composer's slot, so its height is told first
(`zettel-workspace-window-sync-gate-height').  Non-nil when the admission
changed."
  (when ws
    (let ((admitted (and (zettel-workspace-input-hidden-p ws)
                         (not (zettel-workspace-window--panel-window :input ws t)))))
      (when admitted (zettel-workspace-window-sync-gate-height nil ws))
      (zettel-workspace-webhost-set-gate-admitted ws admitted))))

(defun zettel-workspace-window-sync-shown-gate (&optional _frame)
  "Settle the admission of the gate of the workspace on screen.
Registered on `window-buffer-change-functions' (frontend.el), which runs inside
redisplay before the frame is drawn: whatever put a composer on screen, or
took it off, the gate is told before that frame is."
  (zettel-workspace-window-sync-gate-admission (zettel-workspace--ws-current-name)))

(defvar zettel-workspace-window--gates-applied (make-hash-table :test 'equal)
  "Workspace name -> the gate whose layout was last applied, absent for none.
Only the EDGE is read from it: `zettel-workspace-input-hidden-p' answers from
the
host view itself.")

(defun zettel-workspace-window-on-host-update (ws host)
  "Apply a gate edge in HOST to WS's layout.
Registered on `zettel-workspace-host-update-functions'.  A gate that stood up or
went away is recorded at INFO; when WS is the workspace on screen its
layout is reconciled at once (`zettel-workspace-window--ensure-layout'), and any
other workspace takes the right layout when it is next shown."
  (let ((gate (plist-get host :gate))
        (applied (gethash ws zettel-workspace-window--gates-applied)))
    (unless (equal gate applied)
      (if gate
          (puthash ws gate zettel-workspace-window--gates-applied)
        (remhash ws zettel-workspace-window--gates-applied))
      (zettel-workspace--info ws "elisp.gate.{state} ws={ws} kind={kind}"
                        :state (if gate "standing" "cleared") :ws ws
                        :kind (prin1-to-string (plist-get (or gate applied) :arm)))
      ;; A CLEARED GATE IS WITHDRAWN BEFORE THE COMPOSER IS BACK, and a
      ;; standing one admitted only after the composer left.
      (unless gate (zettel-workspace-window-sync-gate-admission ws))
      (when (equal ws (zettel-workspace--ws-current-name))
        (zettel-workspace-window--ensure-layout))
      (when gate (zettel-workspace-window-sync-gate-admission ws)))))

(defvar zettel-workspace-fullscreen-mode)

(defun zettel-workspace-window--ensure-sidebar (ws view-win)
  "Show the sidebar beside WS's panels when VIEW-WIN stands without it.
THE SIDEBAR STANDS WITH THE PANELS (sidebar-view.el), in a full-height side
window of its own: a layout change that took it off the frame while the
panels stayed (a `delete-window' on it, a restored configuration saved
without it) gets it back.  Non-nil when it was shown; nil when there is no
view on screen or the sidebar already stands."
  (when (and view-win (not zettel-workspace-fullscreen-mode)
             (not (zettel-workspace-sidebar-view-window)))
    (zettel-workspace--log ws "window--ensure-layout: ws={ws} the sidebar's window is missing beside the panels; showing it" :ws ws)
    (zettel-workspace-sidebar-view-show)
    t))

(defvar zettel-workspace-window--ensure-layout-in-progress nil
  "Non-nil while `zettel-workspace-window--ensure-layout' dispatches a repair.
The repair remounts the two-panel layout, which re-fires
`window-configuration-change-hook'.  Pure window work cannot re-enter
the debounced handler mid-repair (timers never preempt running lisp),
but a frontend show path that yields to the timer queue (`sleep-for' /
`accept-process-output' while waiting on a daemon) would let a pending
window-change timer start a second repair under the first — this flag
makes that nested pass a no-op.")

(defun zettel-workspace-window--ensure-layout ()
  "Restore the current workspace's two-panel layout when half of it is missing.

The declarative target: a workspace presenting its agent panels shows
BOTH of them — the view filling the frame's main area with the input
panel split below it, the canonical recipe built by
`zettel-workspace--frontend-display-webview'.  Any window-configuration
change can knock one window of the pair off the frame (e.g. quitting a
fullscreen magit-status restores a saved configuration captured without
the input window).  Runs from the debounced
`window-configuration-change-hook' handler
\(`zettel-workspace--on-window-change'), diffs the frame against the target,
and repairs by re-dispatching the workspace's frontend show — the same
recipe every explicit panel-show uses, so the repaired layout cannot
drift from the canonical one.

The trigger is strictly \"exactly one of the two panel windows is
present\".  Everything else is an expected state and a no-op:

- BOTH present: the layout already conforms, except that the composer's
  height is re-asserted (`zettel-workspace-window--ensure-input-height').
- NEITHER present: the workspace's panels are hidden or closed
  \(`zettel-workspace--hide-panels', the `SPC o c' / `SPC o C' paths); a
  repair here would resurrect a deliberately hidden layout.
- No current workspace: nothing to reconcile against.
- `zettel-workspace--eager-open-in-progress' set: a background workspace
  build is laying panels out itself; a concurrent repair would fight
  that mount.
- `zettel-workspace-window--ensure-layout-in-progress' set: a repair is
  already dispatching (see that variable).
- A popup stands in for the view (`zettel-workspace-popup-standing-in-for'):
  the popup took the view's window, and its close puts the view back.
- Input window present but the VIEW buffer dead: the surviving input
  window of a died/rebound webview.  Remounting the view would mean
  creating a webview (and possibly a daemon session) from a
  window-change hook; that state is instead healed by the next explicit
  show, whose mount deletes or reclaims the stale input window.

Only the CURRENT workspace is reconciled: other workspaces' drifted
panels are `zettel-workspace--sync-panels''s territory, and side windows
are neither counted as panels nor touched.

Returns non-nil when a repair was dispatched, nil on every no-op."
  (let ((ws (zettel-workspace--ws-current-name)))
    (cond
     ((not ws)
      (zettel-workspace--log-verbose '(:zettel-workspace-central "the record reports that no workspace exists")
                               "window--ensure-layout: noop reason=no-current-workspace")
      nil)
     (zettel-workspace--eager-open-in-progress
      (zettel-workspace--log-verbose ws
                               "window--ensure-layout: noop reason=eager-open-in-progress")
      nil)
     (zettel-workspace-window--ensure-layout-in-progress
      (zettel-workspace--log-verbose ws
                               "window--ensure-layout: noop reason=repair-in-progress")
      nil)
     (t
      (let* ((view-win (zettel-workspace-window--panel-window :view ws))
             (input-win (zettel-workspace-window--panel-window :input ws))
             (hidden (zettel-workspace-input-hidden-p ws)))
        (cond
         ((and (not hidden) (not (xor view-win input-win)))
          (or (and input-win (zettel-workspace-window--ensure-input-height ws input-win))
              (zettel-workspace-window--ensure-sidebar ws view-win)
              (progn
                (zettel-workspace--log-verbose
                 ws
                 "window--ensure-layout: noop reason=panel-pair-complete view-window={view_window} input-window={input_window}"
                 :view_window (prin1-to-string view-win) :input_window (prin1-to-string input-win))
                nil)))
         ;; A STANDING GATE's target is the view alone: the input window is
         ;; hidden while the webview docks the banner.  Neither window is a
         ;; hidden layout, left alone as ever.
         ((and hidden (not input-win))
          (or (zettel-workspace-window--ensure-sidebar ws view-win)
              (progn
                (zettel-workspace--log-verbose
                 ws
                 "window--ensure-layout: noop reason=gate-layout-complete view-window={view_window}"
                 :view_window (prin1-to-string view-win))
                nil)))
         ;; A POPUP STANDS IN FOR THE VIEW (popup.el): the lone composer is
         ;; the popup's layout, and closing the popup puts the view back.
         ((and (not view-win)
               (zettel-workspace-popup-standing-in-for (zettel-workspace-window--panel-buffer :view ws)))
          (zettel-workspace--log-verbose
           ws
           "window--ensure-layout: noop reason=popup-stands-in-for-view input-window={input_window}"
           :input_window (prin1-to-string input-win))
          nil)
         ((not (zettel-workspace-window--panels-restorable-p ws))
          (zettel-workspace--log ws
                           "window--ensure-layout: ws={ws} input window present but view buffer dead — leaving for the next explicit show"
                           :ws ws)
          nil)
         (t
          (zettel-workspace--log ws
                           "window--ensure-layout: ws={ws} missing={missing} gate-hides-input={gate_hides_input} — remounting panels through the frontend"
                           :ws ws :missing (cond ((not view-win) "view")
                                    (hidden "nothing (the input stands over a gate)")
                                    (t "input"))
                           :gate_hides_input hidden)
          (let ((zettel-workspace-window--ensure-layout-in-progress t))
            (zettel-workspace--frontend-dispatch-show ws))
          (zettel-workspace--log ws
                           "window--ensure-layout: repair-dispatched view-window={view_window} input-window={input_window}"
                           :view_window (prin1-to-string view-win) :input_window (prin1-to-string input-win))
          t)))))))

;;;; --- Focus when the panels stand alone ---------------------------------

(defun zettel-workspace-window--foreign-windows (ws &optional frame)
  "Return FRAME's live windows that are not one of WS's two panel windows.
The minibuffer window is never counted, nor is the sidebar's
\(sidebar-view.el), which stands with the panels.  Other side windows (Doom
popups, a treemacs sidebar) are counted: a file popup opened from a feed
link is exactly the kind of window whose close hands focus back to the
input."
  (let ((view-win (zettel-workspace-window--panel-window :view ws frame))
        (input-win (zettel-workspace-window--panel-window :input ws frame)))
    (cl-remove-if (lambda (win) (or (memq win (list view-win input-win))
                                    (zettel-workspace-sidebar-view-window-p win)))
                  (window-list frame 'nomini))))

(defun zettel-workspace-window-focus-input-when-panels-alone (&optional frame)
  "Select the input window once the current workspace's panels stand alone.

The edge is \"FRAME showed some window besides the current workspace's
view and input panels, and now shows only those panels\": closing a file
popup opened from a feed link, quitting magit, deleting any other window.
On that edge the input window is selected, so typing lands in the
composer without a click.  The edge is remembered in FRAME's
`zettel-workspace-window--foreign-windows-seen' parameter, so a layout that was
panels-only all along never steals focus (clicking into the view keeps
the view selected).

Runs from the debounced `window-configuration-change-hook' handler
\(`zettel-workspace--on-window-change'), after the layout is reconciled.
FRAME defaults to the selected frame.  Returns the selected input window
when it moved focus, nil otherwise."
  (let* ((frame (or frame (selected-frame)))
         (ws (zettel-workspace--ws-current-name)))
    (if (not ws)
        (progn
          (zettel-workspace--log-verbose
           '(:zettel-workspace-central "the record reports that no workspace exists")
           "window--focus-input: noop reason=no-current-workspace")
          nil)
      (let* ((foreign (zettel-workspace-window--foreign-windows ws frame))
             (seen (frame-parameter frame 'zettel-workspace-window--foreign-windows-seen))
             (input-win (zettel-workspace-window--panel-window :input ws frame)))
        (set-frame-parameter frame 'zettel-workspace-window--foreign-windows-seen
                             (and foreign t))
        (cond
         (foreign
          (zettel-workspace--log-verbose
           ws "window--focus-input: noop reason=foreign-windows count={count}"
           :count (length foreign))
          nil)
         ((not seen)
          (zettel-workspace--log-verbose
           ws "window--focus-input: noop reason=panels-alone-already")
          nil)
         ((not input-win)
          (zettel-workspace--log
           ws "window--focus-input: ws={ws} panels alone but no input window (gate or view only)"
           :ws ws)
          nil)
         ((eq (frame-selected-window frame) input-win)
          (zettel-workspace--log-verbose
           ws "window--focus-input: noop reason=input-already-selected window={window}"
           :window (prin1-to-string input-win))
          nil)
         (t
          (zettel-workspace--log
           ws "window--focus-input: ws={ws} panels alone after a window closed — selecting input window={window} from={from}"
           :ws ws :window (prin1-to-string input-win) :from (prin1-to-string (frame-selected-window frame)))
          (if (eq frame (selected-frame))
              (select-window input-win)
            (set-frame-selected-window frame input-win))
          input-win))))))

(add-hook 'zettel-workspace-host-update-functions #'zettel-workspace-window-on-host-update)

(provide 'zettel-workspace-window)
;;; window.el ends here
