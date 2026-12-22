;;; minibuffer-ground.el --- The minibuffer wears the composer's color -*- lexical-binding: t; -*-

;;; Commentary:

;; THE MINIBUFFER AND THE ECHO AREA WEAR THE COMPOSER'S COLOR (owner
;; request, 2026-11-02): the dark sidebar's ground, which the composer
;; and the sidebar share.  The color is `zettel-workspace-input-background'
;; itself (input.el), never a second literal, so the three never drift.
;;
;; The minibuffer window shows one of two kinds of buffer: a minibuffer
;; (" *Minibuf-N*", active while something is read, inactive between)
;; and, while a message stands, an echo area buffer (" *Echo Area 0*" or
;; " *Echo Area 1*").  Each is painted with the same buffer-local remap
;; the composer uses (`zettel-workspace--set-buffer-background', core.el).
;;
;; A minibuffer loses its local variables, and with them the remap, each
;; time it is entered (`minibuffer-mode') and left
;; (`minibuffer-inactive-mode'), so it is painted again from both hooks.
;; The echo area buffers keep theirs, so they are painted at load.  Each
;; buffer records the color it was painted and its remap cookies, so a
;; repaint in the same color does nothing and one in a new color takes
;; the old remap back first.  A change of the ground itself repaints
;; them all (`zettel-workspace-input-background-painters', input.el).
;;
;; AN IDLE MINIBUFFER IS NEVER EMPTY.  Emacs paints the remapped ground
;; only over text: when a message clears over an EMPTY minibuffer, the
;; row is filled with the frame's own lighter background instead of
;; the ground, and stays that lighter color until something
;; redraws it -- the minibuffer "flash".  solaire-mode puts one space in
;; " *Minibuf-0*" at startup for exactly this, but nothing kept it there.
;;
;; REGRESSION FIX (2026-12-01).  The flash was first fixed on 2026-11-24
;; (26b5463536, window.el): a layout restore put the empty
;; " *Minibuf-1*" back in the row.  That fix still holds, but the flash
;; came back with the row on " *Minibuf-0*" and that buffer EMPTY: its
;; undo list showed solaire's space inserted and then deleted, by a
;; plain deletion rather than Emacs's own minibuffer erasures.  So every
;; minibuffer, each time it goes idle (`minibuffer-inactive-mode'), now
;; holds a READ-ONLY space (`zettel-workspace-minibuffer-ground-hold-space').
;; Emacs's own erasures bind `inhibit-read-only' and still work, while
;; any other deletion signals `text-read-only' and names its culprit,
;; instead of silently emptying the row.  An empty idle minibuffer, the
;; one shape the flash needs, cannot be made by ordinary editing.

;;; Code:

(require 'seq)
(require 'log-site)

(declare-function zettel-workspace--set-buffer-background "core" (color))
(declare-function zettel-workspace--ground-swap "core" (scope event painted color paint))
(defvar zettel-workspace-input-background)

(defconst zettel-workspace--minibuffer-ground-log-scope
  '(:zettel-workspace-central "the minibuffer belongs to no one workspace")
  "The central log scope every minibuffer ground record is written under.")

(defconst zettel-workspace--minibuffer-ground-echo-buffers
  '(" *Echo Area 0*" " *Echo Area 1*")
  "The names of Emacs's two echo area buffers.")

(defvar-local zettel-workspace--minibuffer-ground-painted nil
  "The (COLOR . COOKIES) this buffer was painted with, or nil.")

(defun zettel-workspace-minibuffer-ground-paint ()
  "Paint the current buffer's background `zettel-workspace-input-background'.
A buffer already in that color is left as it is; one painted another
color has that remap taken back first (`zettel-workspace--ground-swap')."
  (setq zettel-workspace--minibuffer-ground-painted
        (zettel-workspace--ground-swap zettel-workspace--minibuffer-ground-log-scope
                                 "elisp.minibuffer-ground.paint"
                                 zettel-workspace--minibuffer-ground-painted
                                 zettel-workspace-input-background
                                 #'zettel-workspace--set-buffer-background)))

(defun zettel-workspace--minibuffer-ground-minibuffers ()
  "Return every live minibuffer, active or idle."
  (seq-filter #'minibufferp (buffer-list)))

(defun zettel-workspace-minibuffer-ground-paint-all ()
  "Paint every minibuffer and both echo area buffers.
An echo area buffer Emacs has not made yet is made under its name, the
way Emacs itself makes it, so the first message finds it painted."
  (dolist (buf (append (zettel-workspace--minibuffer-ground-minibuffers)
                       (mapcar #'get-buffer-create zettel-workspace--minibuffer-ground-echo-buffers)))
    (with-current-buffer buf
      (zettel-workspace-minibuffer-ground-paint))))

(defun zettel-workspace-minibuffer-ground-hold-space ()
  "Keep the current idle minibuffer from ever being empty.
An empty minibuffer is given one space, as solaire-mode gives
\" *Minibuf-0*\" at startup, and whatever the buffer holds is made
read-only, so no deletion short of Emacs's own (which binds
`inhibit-read-only') can empty it again.  See the Commentary's
regression fix for why the row must never show an empty minibuffer."
  (let ((inhibit-read-only t)
        (filled (= (buffer-size) 0)))
    (when filled
      (insert " "))
    (put-text-property (point-min) (point-max) 'read-only t)
    (when filled
      (zettel-workspace--log zettel-workspace--minibuffer-ground-log-scope
                       "elisp.minibuffer-ground.hold-space buffer={buffer} outcome=filled"
                       :buffer (buffer-name)))))

(defun zettel-workspace-minibuffer-ground-hold-space-all ()
  "Hold a space in every minibuffer that is idle now."
  (dolist (buf (zettel-workspace--minibuffer-ground-minibuffers))
    (with-current-buffer buf
      (when (eq major-mode 'minibuffer-inactive-mode)
        (zettel-workspace-minibuffer-ground-hold-space)))))

(add-hook 'minibuffer-setup-hook #'zettel-workspace-minibuffer-ground-paint)
(add-hook 'minibuffer-inactive-mode-hook #'zettel-workspace-minibuffer-ground-paint)
;; Each minibuffer going idle holds its space (the regression fix above).
(add-hook 'minibuffer-inactive-mode-hook #'zettel-workspace-minibuffer-ground-hold-space)
;; A new ground repaints every minibuffer and echo area (input.el).
(add-hook 'zettel-workspace-input-background-painters #'zettel-workspace-minibuffer-ground-paint-all)
;; A load (and a reload) finds the minibuffers and echo areas already made.
(zettel-workspace-minibuffer-ground-paint-all)
(zettel-workspace-minibuffer-ground-hold-space-all)

(provide 'minibuffer-ground)
;;; minibuffer-ground.el ends here
