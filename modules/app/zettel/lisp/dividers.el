;;; dividers.el --- No seam between Zettel's windows -*- lexical-binding: t; -*-

;;; Commentary:

;; WHILE A FRAME SHOWS ZETTEL, THE LINES BETWEEN ITS WINDOWS ARE THE
;; PANELS' OWN COLOR (owner request, 2026-11-01): the sidebar, the feed and
;; the composer read as one dark surface, with no light seam between them.
;; A learn chat thread is a workspace with the same panels, so it is the
;; same case.  Every other frame keeps its dividers as they were.
;;
;; Emacs draws the line between two windows in the frame's
;; `window-divider' faces (Doom turns `window-divider-mode' on, one pixel
;; right and below) and, where a frame has no divider, in
;; `vertical-border'.  Both are frame-level faces no buffer can remap, so
;; the frame's own copy of each is set to `zettel-workspace-input-background',
;; the composer's color and the dark sidebar's `--sidebar-ground'.  The
;; dividers keep their width, so a window edge is still grabbed and
;; dragged where it was.
;;
;; THE FRAME'S OWN COLORS ARE KEPT IN THE MARK.  A face set with no frame
;; (config.el's `vertical-border') has no spec to recalculate back to, so
;; the frame parameter marking a frame hidden holds each face's foreground
;; from before, and the restore puts exactly those back.  A theme loaded
;; while a frame is hidden rewrites the faces it defines on that frame:
;; each such face's kept color becomes the theme's, and the frame is hidden
;; afresh.
;;
;; The frame follows what it shows on every window change
;; (`window-state-change-functions', which calls with the frame) and on a
;; theme load.
;;
;; A WEB VIEW MEETS THE DIVIDER.  Every window draws a fringe on each side
;; of its body, and a web view's buffer (the sidebar, a workspace's slot)
;; draws it in its fringe face, a dark that is not the page's, so a strip
;; stood between each divider and the page beside it (#161719 beside the
;; page's #121212, measured 2026-11-01).  A web view's buffer has no
;; fringes: its fringe widths are buffer-local zeros, which a window it is
;; displayed in takes up.  A window can also come back with the fringes it
;; was saved with (a workspace switch restores its window configuration), so
;; every window change gives each window showing such a buffer zero fringes
;; again.  The same fit holds any buffer to a fixed fringe width of its
;; own (`zettel-workspace-dividers-fix-fringes'), zero for a web view.  Emacs's
;; own web views (the host, the sidebar) lose their fringes as webhost.el
;; makes them, a slot as its mode turns on.  The page is fitted to its
;; window's body (frontend.el), so it fills the window to the divider.
;; The composer holds its fringes at one pixel, painted as its border
;; (input.el).

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'seq)

(declare-function zettel-workspace--agent-panel-buffer-p "core" (&optional buf))
(declare-function zettel-workspace-sidebar-view-window-p "sidebar-view" (win))
(declare-function zettel-workspace-sidebar-view-buffer "sidebar-view" ())
(declare-function zettel-workspace-webhost-buffer "webhost" ())
(declare-function zettel-workspace-frame-border-set-panels "frame-border" (frame shows))
(defvar zettel-workspace-input-background)
(defvar zettel-workspace-frontend-webview-mode)

(defconst zettel-workspace--dividers-log-scope
  '(:zettel-workspace-central "a frame's dividers belong to no one workspace")
  "The central log scope every divider record is written under.")

(defconst zettel-workspace--dividers-faces
  '(window-divider window-divider-first-pixel window-divider-last-pixel vertical-border)
  "Every face Emacs draws the line between two windows in.")

(defconst zettel-workspace--dividers-hidden 'zettel-workspace-dividers-hidden
  "The frame parameter of a frame whose dividers are hidden.
Its value is an alist of each of `zettel-workspace--dividers-faces' to the
frame\='s foreground for it from before; nil when not hidden.")

(defun zettel-workspace--dividers-shows-panels-p (frame)
  "Return non-nil when a window of FRAME shows an zettel panel.
The sidebar, a workspace\='s page or its composer, a chat thread\='s
included."
  (seq-some (lambda (win)
              (or (zettel-workspace--agent-panel-buffer-p (window-buffer win))
                  (zettel-workspace-sidebar-view-window-p win)))
            (window-list frame 'no-minibuf)))

(defun zettel-workspace--dividers-paint (frame)
  "Set every divider face on FRAME to the panels\=' color."
  (dolist (face zettel-workspace--dividers-faces)
    (set-face-attribute face frame :foreground zettel-workspace-input-background)))

(defun zettel-workspace--dividers-hidden-frames ()
  "Return every frame whose dividers are hidden."
  (seq-filter (lambda (frame) (frame-parameter frame zettel-workspace--dividers-hidden))
              (frame-list)))

(defun zettel-workspace--dividers-repaint-all ()
  "Paint every hidden frame\='s dividers the current ground.
A frame showing no panels keeps its own colors, and paints the ground
only when it is hidden."
  (dolist (frame (zettel-workspace--dividers-hidden-frames))
    (zettel-workspace--log zettel-workspace--dividers-log-scope
                     "elisp.dividers.repaint frame={frame} color={color}"
                     :frame (prin1-to-string frame) :color zettel-workspace-input-background)
    (zettel-workspace--dividers-paint frame)))

(defun zettel-workspace--dividers-hide (frame)
  "Draw FRAME\='s dividers in the panels\=' color, keeping its own colors.
A frame already hidden is left as it is."
  (unless (frame-parameter frame zettel-workspace--dividers-hidden)
    (let ((kept (mapcar (lambda (face) (cons face (face-attribute face :foreground frame)))
                        zettel-workspace--dividers-faces)))
      (zettel-workspace--log zettel-workspace--dividers-log-scope
                       "elisp.dividers.hide frame={frame} color={color} kept={kept}"
                       :frame (prin1-to-string frame) :color zettel-workspace-input-background :kept (prin1-to-string kept))
      (zettel-workspace--dividers-paint frame)
      (set-frame-parameter frame zettel-workspace--dividers-hidden kept))))

(defun zettel-workspace--dividers-restore (frame)
  "Put FRAME\='s own divider colors back.
A frame not hidden is left as it is."
  (when-let ((kept (frame-parameter frame zettel-workspace--dividers-hidden)))
    (zettel-workspace--log zettel-workspace--dividers-log-scope
                     "elisp.dividers.restore frame={frame} kept={kept}" :frame (prin1-to-string frame) :kept (prin1-to-string kept))
    (dolist (entry kept)
      (set-face-attribute (car entry) frame :foreground (cdr entry)))
    (set-frame-parameter frame zettel-workspace--dividers-hidden nil)))

(defvar-local zettel-workspace--dividers-fixed-fringe nil
  "The width in pixels of each fringe every window showing this buffer wears.
Nil when the buffer wears the frame\='s fringes; zero in a web view.")

(defun zettel-workspace--dividers-fit-fringes (frame)
  "Give every window of FRAME showing a buffer with fixed fringes those fringes.
A window restored with the fringes it was saved with is the one changed;
one already at its buffer\='s width is left alone."
  (dolist (win (window-list frame 'no-minibuf))
    (let ((width (buffer-local-value 'zettel-workspace--dividers-fixed-fringe (window-buffer win))))
      (when (and width (not (equal (seq-take (window-fringes win) 2) (list width width))))
        (zettel-workspace--log zettel-workspace--dividers-log-scope
                         "elisp.dividers.fit-fringes window={window} buffer={buffer} width={width} from={from}"
                         :window (prin1-to-string win) :buffer (buffer-name (window-buffer win)) :width (prin1-to-string width) :from (prin1-to-string (window-fringes win)))
        (set-window-fringes win width width)))))

(defun zettel-workspace-dividers-sync (&optional frame)
  "Hide FRAME\='s dividers while it shows zettel, restore them otherwise.
Whether it shows zettel is recorded with the frame\='s border owner
\=(`zettel-workspace-frame-border-set-panels'), which paints the border round
its edge the ground while it does.  Every window of FRAME showing a
buffer with fixed fringes gets them.  FRAME defaults to the selected
frame; a dead one is left alone.  Registered on
`window-state-change-functions\=', which calls it with FRAME."
  (let ((frame (or frame (selected-frame))))
    (when (frame-live-p frame)
      (let ((shows (zettel-workspace--dividers-shows-panels-p frame)))
        (if shows
            (zettel-workspace--dividers-hide frame)
          (zettel-workspace--dividers-restore frame))
        (zettel-workspace-frame-border-set-panels frame shows))
      (zettel-workspace--dividers-fit-fringes frame))))

(defun zettel-workspace--dividers-theme-faces (theme)
  "Return the faces THEME defines, which enabling it recalculates."
  (seq-keep (lambda (setting)
              (and (eq (car setting) 'theme-face) (nth 1 setting)))
            (get theme 'theme-settings)))

(defun zettel-workspace--dividers-on-theme (theme)
  "Keep every hidden frame hidden across THEME\='s load.
The load recalculated, on each frame, the faces THEME defines: each such
divider face now holds THEME\='s color, which becomes its kept color, and
the frame is painted afresh.  Every other face kept its color from before."
  (let ((rewritten (zettel-workspace--dividers-theme-faces theme)))
    (dolist (frame (zettel-workspace--dividers-hidden-frames))
      (let ((rekept (mapcar (lambda (entry)
                              (if (memq (car entry) rewritten)
                                  (cons (car entry) (face-attribute (car entry) :foreground frame))
                                entry))
                            (frame-parameter frame zettel-workspace--dividers-hidden))))
        (zettel-workspace--log zettel-workspace--dividers-log-scope
                         "elisp.dividers.theme frame={frame} theme={theme} kept={kept}" :frame (prin1-to-string frame) :theme (prin1-to-string theme) :kept (prin1-to-string rekept))
        (zettel-workspace--dividers-paint frame)
        (set-frame-parameter frame zettel-workspace--dividers-hidden rekept)))))

(defun zettel-workspace-dividers-fix-fringes (buf width)
  "Hold BUF\='s fringes at WIDTH pixels each, or give it the frame\='s back.
WIDTH an integer, BUF\='s fringe widths are buffer-local WIDTHs, which
every later window change holds it to; nil, they are the frame\='s again.
Every window showing BUF takes the widths at once.  Called with zero for
each of Emacs\='s own web views as it is made (webhost.el) and for a
workspace\='s slot as `zettel-workspace-frontend-webview-mode\=' turns on or off."
  (let ((windows (get-buffer-window-list buf nil t)))
    (zettel-workspace--log zettel-workspace--dividers-log-scope
                     "elisp.dividers.fix-fringes buffer={buffer} width={width} windows={windows}"
                     :buffer (buffer-name buf) :width (prin1-to-string width) :windows (length windows))
    (with-current-buffer buf
      (setq zettel-workspace--dividers-fixed-fringe width)
      (if width
          (setq-local left-fringe-width width
                      right-fringe-width width)
        (kill-local-variable 'left-fringe-width)
        (kill-local-variable 'right-fringe-width)))
    (dolist (win windows)
      (set-window-fringes win width width))))

(defun zettel-workspace--dividers-on-webview-mode ()
  "Follow `zettel-workspace-frontend-webview-mode=' turning on or off in its
buffer."
  (zettel-workspace-dividers-fix-fringes (current-buffer) (and zettel-workspace-frontend-webview-mode 0)))

(add-hook 'zettel-workspace-frontend-webview-mode-hook #'zettel-workspace--dividers-on-webview-mode)
(add-hook 'window-state-change-functions #'zettel-workspace-dividers-sync)
(add-hook 'enable-theme-functions #'zettel-workspace--dividers-on-theme)
;; A new ground repaints every hidden frame (input.el).
(add-hook 'zettel-workspace-input-background-painters #'zettel-workspace--dividers-repaint-all)
;; A reload finds the frames already showing what they show, and the web
;; views already in their mode.
(mapc #'zettel-workspace-dividers-sync (frame-list))
(dolist (buf (buffer-list))
  (when (or (buffer-local-value 'zettel-workspace-frontend-webview-mode buf)
            (eq buf (zettel-workspace-sidebar-view-buffer))
            (eq buf (zettel-workspace-webhost-buffer)))
    (zettel-workspace-dividers-fix-fringes buf 0)))

(provide 'dividers)
;;; dividers.el ends here
