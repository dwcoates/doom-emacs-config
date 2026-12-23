;;; vterm-ground.el --- Every vterm wears the feed's color -*- lexical-binding: t; -*-

;;; Commentary:

;; EVERY VTERM WEARS THE FEED'S COLOR (owner request, 2026-12-21): the
;; terminal popup `SPC o t' opens, and every other vterm, shares the
;; ground of the webapp's conversation feed.
;;
;; A vterm's color comes from two places, and both are set here.
;;
;; The buffer's own background is remapped, as the composer's and the
;; minibuffer's are (`zettel-workspace--set-buffer-background', core.el).
;; Doom turns solaire-mode on in popups, which remaps `default' to
;; `solaire-default-face' and would win over an earlier remap, so the
;; two solaire faces are remapped too.  That holds in either order.
;;
;; The terminal's cells are the second place.  For a cell with the
;; default background, `vterm--get-color' answers the FRAME's `default'
;; background, which no buffer-local remap reaches, so every run of text
;; would sit in a band of the theme's color.  In a painted buffer a
;; default-background cell is given no background at all, and an
;; inverse-video cell, whose background is its text's color, the feed's.

;;; Code:

(require 'log-site)

(declare-function zettel-workspace--set-buffer-background "core" (color))
(declare-function zettel-workspace--ground-swap "core" (scope event painted color paint))

(defconst zettel-workspace-feed-background "#14110e"
  "The webapp feed's background, a #rrggbb hex string.
The dark theme's `--bg' (webapp/src/styles.css); Emacs's theme here is
dark only.")

(defconst zettel-workspace--vterm-ground-log-scope
  '(:zettel-workspace-central "a terminal's ground is one color for every workspace")
  "The central log scope every vterm ground record is written under.")

(defvar-local zettel-workspace--vterm-ground-painted nil
  "The (COLOR . COOKIES) this vterm buffer was painted with, or nil.")

(defun zettel-workspace--vterm-ground-remap (color)
  "Remap every face that draws the current buffer's ground to COLOR.
Return the remapping cookies, for `face-remap-remove-relative'."
  (append (zettel-workspace--set-buffer-background color)
          (list (face-remap-add-relative 'solaire-default-face :background color)
                (face-remap-add-relative 'solaire-fringe-face :background color))))

(defun zettel-workspace-vterm-ground-paint ()
  "Paint the current vterm buffer `zettel-workspace-feed-background'."
  (setq zettel-workspace--vterm-ground-painted
        (zettel-workspace--ground-swap zettel-workspace--vterm-ground-log-scope
                                 "elisp.vterm-ground.paint"
                                 zettel-workspace--vterm-ground-painted
                                 zettel-workspace-feed-background
                                 #'zettel-workspace--vterm-ground-remap)))

(defun zettel-workspace-vterm-ground-paint-all ()
  "Paint every live vterm buffer."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (derived-mode-p 'vterm-mode)
        (zettel-workspace-vterm-ground-paint)))))

(defun zettel-workspace--vterm-ground-cell-color (original index &rest args)
  "Answer a cell's color, keeping default backgrounds on the painted ground.
Around advice on `vterm--get-color', whose INDEX -1 is the default
color and whose ARGS name the cell's attributes; ORIGINAL answers
everything else.  In a painted buffer a default background is nil, so
the cell carries none, or the painted color for an inverse-video cell."
  (if (and zettel-workspace--vterm-ground-painted
           (= index -1)
           (not (memq :foreground args)))
      (and (memq :inverse-video args)
           (car zettel-workspace--vterm-ground-painted))
    (apply original index args)))

(advice-add 'vterm--get-color :around #'zettel-workspace--vterm-ground-cell-color)
(add-hook 'vterm-mode-hook #'zettel-workspace-vterm-ground-paint)
;; A load (and a reload) finds the terminals already open.
(zettel-workspace-vterm-ground-paint-all)

(provide 'vterm-ground)
;;; vterm-ground.el ends here
