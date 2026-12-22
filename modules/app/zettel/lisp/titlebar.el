;;; titlebar.el --- Emacs's title bar turns orange while Emacs is unfocused -*- lexical-binding: t; -*-

;;; Commentary:

;; WHILE EMACS IS NOT THE FOCUSED APPLICATION, THE TITLE BAR OF EVERY EMACS
;; WINDOW IS ORANGE, so Emacs's window is the one spotted at a glance among
;; the desktop's windows (macOS Mission Control shows them all at once).  A
;; focus gain takes it away.  Only the bar changes: the web view and the
;; rest of the frame keep their colors.
;;
;; macOS draws a transparent title bar (`ns-transparent-titlebar', which
;; Doom's ns-auto-titlebar turns on) in the window's background color, and
;; Emacs offers no other handle on that color than the frame's
;; `background-color'.  So an unfocused frame's background is set orange,
;; and the one other surface that would show it, the internal border, is
;; pinned to the frame's color from before: recorded with the border's one
;; owner (frame-border.el), which also knows when the frame shows panels.  Every buffer the frame shows
;; draws its own background, so none turns orange.
;;
;; THE FOCUSED COLOR IS NEVER STORED.  A focus gain unpins the border and
;; recalculates the default face from its spec (`face-spec-recalc', exactly
;; what a theme load does to every frame), so the bar returns to whatever
;; the theme says now.  A theme loaded while unfocused recalculates the
;; frames itself and leaves the border pinned to the old color, so the
;; theme hook unpaints every painted frame before painting afresh.
;;
;; The paint follows Emacs's focus on every event that can change what a
;; frame should show: a settled focus change, a new frame, and a theme
;; load.  Child frames (posframes) have no title bar Emacs could color, and
;; are never touched.
;;
;; IT IS macOS's ALONE.  No other platform draws its title bar in the
;; frame's background: on Linux the window manager draws it.  There the
;; module installs nothing and says so in the log at load, so a missing
;; orange bar is a recorded fact rather than a mystery.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'seq)

(declare-function zettel-workspace--emacs-focused-p "notifications" (&optional ws))
(declare-function zettel-workspace-status--color-value "status" (color))
(declare-function zettel-workspace-frame-border-set-pinned "frame-border" (frame color))
(defvar zettel-workspace--focus-log-scope)
(defvar zettel-workspace-focus-settled-hook)

(defconst zettel-workspace-titlebar-unfocused-color (zettel-workspace-status--color-value "orange")
  "The title bar's color while Emacs is unfocused.
Render-colors.json\='s dark `orange\=', the webapp\='s `--compact-rule\=', so
the editor\='s one orange is one color everywhere.")

(defconst zettel-workspace--titlebar-painted 'zettel-workspace-titlebar-painted
  "The frame parameter a frame whose title bar is orange holds non-nil.")

(defun zettel-workspace--titlebar-frames ()
  "Return every live frame whose title bar Emacs can color.
A top-level macOS frame: a child frame has no title bar, and no other
platform draws its title bar in the frame\='s background."
  (seq-filter (lambda (frame)
                (and (eq (framep frame) 'ns)
                     (not (frame-parameter frame 'parent-frame))))
              (frame-list)))

(defun zettel-workspace--titlebar-paint (frame)
  "Turn FRAME\='s title bar orange, keeping its internal border its color.
A frame already painted is left as it is."
  (unless (frame-parameter frame zettel-workspace--titlebar-painted)
    (let ((background (face-background 'default frame)))
      (zettel-workspace--log zettel-workspace--focus-log-scope
                       "elisp.titlebar.paint frame={frame} background={background} color={color}"
                       :frame (prin1-to-string frame) :background background :color zettel-workspace-titlebar-unfocused-color)
      (zettel-workspace-frame-border-set-pinned frame background)
      ;; THE FRAME KEEPS ITS LIGHT OR DARK MODE.  Setting `background-color'
      ;; has Emacs derive the frame's `background-mode' from the new color
      ;; (`frame-set-background-mode'), and the orange reads as light, so
      ;; every face with a light and a dark spec switched to its light one:
      ;; the whole theme changed while Emacs was unfocused.  The variable,
      ;; non-nil, is what that derivation takes instead of the color.
      (let ((frame-background-mode (frame-parameter frame 'background-mode)))
        (set-frame-parameter frame 'background-color zettel-workspace-titlebar-unfocused-color))
      (set-frame-parameter frame zettel-workspace--titlebar-painted t))))

(defun zettel-workspace--titlebar-unpaint (frame)
  "Return FRAME\='s title bar to the theme\='s color.
A frame not painted is left as it is."
  (when (frame-parameter frame zettel-workspace--titlebar-painted)
    (zettel-workspace--log zettel-workspace--focus-log-scope "elisp.titlebar.unpaint frame={frame}" :frame (prin1-to-string frame))
    (zettel-workspace-frame-border-set-pinned frame nil)
    (face-spec-recalc 'default frame)
    (set-frame-parameter frame zettel-workspace--titlebar-painted nil)))

(defun zettel-workspace-titlebar-sync (&rest _)
  "Paint every title bar for Emacs\='s focus now.
Orange while Emacs is unfocused, the theme\='s color while it is focused.
The focus is read at the call, never kept.  Takes and ignores the
argument `after-make-frame-functions\=' hands it."
  (let ((focused (zettel-workspace--emacs-focused-p))
        (frames (zettel-workspace--titlebar-frames)))
    (zettel-workspace--log zettel-workspace--focus-log-scope
                     "elisp.titlebar.sync focused={focused} frames={frames}" :focused (and focused t) :frames (length frames))
    (dolist (frame frames)
      (if focused
          (zettel-workspace--titlebar-unpaint frame)
        (zettel-workspace--titlebar-paint frame)))))

(defun zettel-workspace--titlebar-on-theme (_theme)
  "Repaint every title bar after a theme load.
The load recalculated every frame\='s background but left a painted
frame\='s border pinned to the old theme\='s color, so each painted frame is
unpainted before the paint is taken afresh."
  (dolist (frame (zettel-workspace--titlebar-frames))
    (zettel-workspace--titlebar-unpaint frame))
  (zettel-workspace-titlebar-sync))

(defun zettel-workspace--titlebar-install (system)
  "Install the title bar\='s paint on SYSTEM, a `system-type\='.
On macOS the paint follows every settled focus change, new frame and
theme load, and the frames are painted now: an Emacs started behind
another application (`open -gj\=') sees no focus change until it is
brought forward.  Anywhere else nothing is installed, and the log says
the title bar is unavailable and why."
  (if (eq system 'darwin)
      (progn
        (add-hook 'zettel-workspace-focus-settled-hook #'zettel-workspace-titlebar-sync)
        (add-hook 'after-make-frame-functions #'zettel-workspace-titlebar-sync)
        (add-hook 'enable-theme-functions #'zettel-workspace--titlebar-on-theme)
        (zettel-workspace-titlebar-sync))
    (zettel-workspace--info '(:zettel-workspace-central "the title bar belongs to Emacs's frames, not a workspace") "elisp.titlebar.unavailable system-type={system_type}: the unfocused orange title bar is macOS's alone; this window manager draws the title bar, so it keeps the window manager's color"
                      :system_type system)))

(zettel-workspace--titlebar-install system-type)

(provide 'titlebar)
;;; titlebar.el ends here
