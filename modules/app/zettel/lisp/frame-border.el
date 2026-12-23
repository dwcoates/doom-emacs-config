;;; frame-border.el --- One owner of a frame's internal border -*- lexical-binding: t; -*-

;;; Commentary:

;; THE FRAME'S INTERNAL BORDER HAS ONE OWNER, this file.  The border is the
;; strip round a frame's edge (two pixels on the main frame), beneath the
;; echo area's last row among others, drawn in the frame's `internal-border'
;; face.  Two states decide its color, each recorded by the module that
;; owns it, and this file alone sets the face:
;;
;;   - a frame showing Zettel's panels (dividers.el) wears the ground,
;;     `zettel-workspace-input-background', round its edge, so the strip under
;;     the echo area is the sidebar's color (it wore the theme's #1d1f21,
;;     measured 2026-11-02);
;;   - otherwise a frame whose title bar is orange while Emacs is unfocused
;;     (titlebar.el) keeps the color it had before the orange;
;;   - otherwise the border has no color of its own, and is the frame's.
;;
;; Each module once set the face itself, so whichever wrote last won: a
;; focus gain unpinned the border a frame showing panels had painted the
;; ground.  Now each records its state through a setter here, and every
;; setter recomputes the one color from both, so no order of writes can
;; leave the border wrong.  A change of the ground and a theme load each
;; sync every frame (`zettel-workspace-input-background-painters', input.el).

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(defvar zettel-workspace-input-background)

(defconst zettel-workspace--frame-border-log-scope
  '(:zettel-workspace-central "a frame's border belongs to no one workspace")
  "The central log scope every frame border record is written under.")

(defconst zettel-workspace--frame-border-panels 'zettel-workspace-frame-border-panels
  "The frame parameter of a frame showing Zettel's panels, non-nil.")

(defconst zettel-workspace--frame-border-pinned 'zettel-workspace-frame-border-pinned
  "The frame parameter holding the color an orange title bar pinned, or nil.")

(defun zettel-workspace--frame-border-color (frame)
  "Return the color FRAME's internal border wears, or `unspecified'."
  (cond ((frame-parameter frame zettel-workspace--frame-border-panels) zettel-workspace-input-background)
        ((frame-parameter frame zettel-workspace--frame-border-pinned))
        (t 'unspecified)))

(defun zettel-workspace-frame-border-sync (frame)
  "Set FRAME's internal border to the color its two states decide."
  (let ((color (zettel-workspace--frame-border-color frame)))
    (zettel-workspace--log zettel-workspace--frame-border-log-scope
                     "elisp.frame-border.sync frame={frame} color={color} panels={panels} pinned={pinned}"
                     :frame (prin1-to-string frame) :color (prin1-to-string color)
                     :panels (prin1-to-string (frame-parameter frame zettel-workspace--frame-border-panels))
                     :pinned (prin1-to-string (frame-parameter frame zettel-workspace--frame-border-pinned)))
    (set-face-attribute 'internal-border frame :background color)))

(defun zettel-workspace--frame-border-record (frame parameter value)
  "Record FRAME's PARAMETER as VALUE and sync its border when it changed."
  (unless (equal (frame-parameter frame parameter) value)
    (set-frame-parameter frame parameter value)
    (zettel-workspace-frame-border-sync frame)))

(defun zettel-workspace-frame-border-set-panels (frame shows)
  "Record whether FRAME SHOWS Zettel's panels, and sync its border.
dividers.el's sync calls it on every window change, so an unchanged
state does nothing."
  (zettel-workspace--frame-border-record frame zettel-workspace--frame-border-panels (and shows t)))

(defun zettel-workspace-frame-border-set-pinned (frame color)
  "Record COLOR as the one FRAME's orange title bar pinned, nil for none.
titlebar.el calls it as it paints and unpaints, and FRAME's border is
synced."
  (zettel-workspace--frame-border-record frame zettel-workspace--frame-border-pinned color))

(defun zettel-workspace-frame-border-sync-all ()
  "Sync every frame's internal border."
  (mapc #'zettel-workspace-frame-border-sync (frame-list)))

(defun zettel-workspace--frame-border-on-theme (_theme)
  "Sync every frame's border after a theme load recalculated its faces."
  (zettel-workspace-frame-border-sync-all))

;; A new ground repaints every frame's border (input.el).
(add-hook 'zettel-workspace-input-background-painters #'zettel-workspace-frame-border-sync-all)
(add-hook 'enable-theme-functions #'zettel-workspace--frame-border-on-theme)
;; A reload finds the frames already holding their states.
(zettel-workspace-frame-border-sync-all)

(provide 'frame-border)
;;; frame-border.el ends here
