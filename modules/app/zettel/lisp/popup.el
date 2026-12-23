;;; popup.el --- the one shared Zettel popup subroutine -*- lexical-binding: t; -*-

;;; Commentary:

;; ONE SUBROUTINE BACKS EVERY POPUP ZETTEL SHOWS.  Every such popup
;; takes the place of the current workspace's VIEW (the webapp's window): it
;; is shown in that window, focused, and closed by `q' in command mode, which
;; kills its buffer and puts the view back.  The composer below the view and
;; the sidebar beside it are never touched, so neither moves nor narrows.
;; Only the buffer's own major and minor modes differ between popups.
;;
;; Two entry points share that one display:
;;
;;   - `zettel-workspace-popup-show' shows a BUFFER: the daemon build log, the
;;     health report, a selected response's markdown, and the branch log a
;;     landed merge's commit opens (magit.el's `zettel-workspace-magit-log-commit',
;;     which hands it to magit as `magit-display-buffer-function').
;;   - `zettel-workspace-popup-open' shows a PATH[:line]: dired for a directory,
;;     the file otherwise.  Its callers are the plan bubble's edit button,
;;     every findings-row location jump, the worktree separation-divider
;;     paths, commands.el's link-code, notes.el's notes file, and the
;;     `open_in_editor' push arm of `zettel.v1' WatchHostWorkspace
;;     (`HostOpenInEditor {path, optional line}').
;;
;; DIVERGENCE BETWEEN CALL SITES IS A DEFECT: the consistency requirement is
;; code-level, the same ruling as the blink cadence.  A call site never
;; chooses a window for one of these buffers itself, and adding a per-caller
;; variant here is the defect this file exists to prevent.
;;
;; THE WINDOW A POPUP TAKES (`zettel-workspace-popup--host-window'), in order:
;; the window another popup already stands in (the new popup replaces it,
;; and inherits what it stood in for); the current workspace's view window;
;; the selected window when it is in the main area; the main area's largest
;; window.  The popup buffer records what it stands in for
;; (`zettel-workspace-popup--stand-in'), and its `kill-buffer-hook' puts that back,
;; so the view returns however the popup's buffer dies.  While a popup
;; stands in for the view, the layout reconciler leaves the lone composer
;; alone (`zettel-workspace-popup-standing-in-for').
;;
;; LINE is 1-INDEXED, exactly as `HostOpenInEditor.line' is; nil means the
;; file's top (and it is always nil for a directory, which has no lines).

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)
(require 'seq)

(declare-function evil-define-key* "evil-core" (state keymap key def &rest bindings))
(declare-function zettel-workspace--ws-current-name "workspace" ())
(declare-function zettel-workspace-window--panel-window "window" (kind &optional ws frame))
(declare-function zettel-workspace-window--side-window-p "window" (win &optional ws))
(declare-function zettel-workspace--frontend-largest-main-area-window "frontend" ())

(defconst zettel-workspace-popup--log-scope
  '(:zettel-workspace-central "the popup utility is buffer-scoped, not workspace-scoped")
  "The log scope every popup record is filed under.")

(defvar-local zettel-workspace-popup--owned nil
  "Non-nil in a buffer `zettel-workspace-popup-show' displayed; it dies with the
buffer.")

(defvar-local zettel-workspace-popup--stand-in nil
  "What this popup buffer's window showed before the popup took it.
A plist: `:window' the window, `:buffer' the buffer it showed and
`:dedicated' its dedication then.  Put back when this buffer dies
\=(`zettel-workspace-popup--put-back'); nil once put back or handed to a popup
that replaced this one.")

(defvar zettel-workspace-popup-mode-map (make-sparse-keymap)
  "Keymap of `zettel-workspace-popup-mode'; `q' is bound in Evil normal state.")

(define-minor-mode zettel-workspace-popup-mode
  "Buffer-local behavior every Zettel popup shares: `q' closes it.
Enabled by `zettel-workspace-popup-show', never by hand."
  :keymap zettel-workspace-popup-mode-map)

(defun zettel-workspace-popup--bind-keys ()
  "Bind `q' in Evil normal state to `zettel-workspace-popup-quit' in the popup map.
Normal state only: in insert state `q' is a letter."
  (evil-define-key* 'normal zettel-workspace-popup-mode-map "q" #'zettel-workspace-popup-quit))

(with-eval-after-load 'evil
  (zettel-workspace-popup--bind-keys))

(defun zettel-workspace-popup-buffer-p (buffer-or-name)
  "Return non-nil when BUFFER-OR-NAME was displayed by
`zettel-workspace-popup-show'."
  (let ((buffer (get-buffer buffer-or-name)))
    (and (buffer-live-p buffer)
         (buffer-local-value 'zettel-workspace-popup--owned buffer)
         t)))

(defun zettel-workspace-popup--standing-window (&optional frame)
  "Return FRAME's window a popup stands in, or nil.
A popup stands in a window while that window shows it and its
`zettel-workspace-popup--stand-in' names that window.  FRAME defaults to the
selected frame."
  (seq-find (lambda (win)
              (let ((buffer (window-buffer win)))
                (and (zettel-workspace-popup-buffer-p buffer)
                     (eq (plist-get (buffer-local-value 'zettel-workspace-popup--stand-in buffer)
                                    :window)
                         win))))
            (window-list frame 'nomini)))

(defun zettel-workspace-popup-standing-in-for (buffer &optional frame)
  "Return FRAME's window where a popup stands in for BUFFER, or nil.
The layout reconciler asks this of a workspace's view buffer: a view a
popup replaced is not a view that went missing."
  (let ((win (zettel-workspace-popup--standing-window frame)))
    (and win
         buffer
         (eq (plist-get (buffer-local-value 'zettel-workspace-popup--stand-in (window-buffer win))
                        :buffer)
             buffer)
         win)))

(defun zettel-workspace-popup--host-window ()
  "Return the window the next popup takes, and why, as (WINDOW . REASON).
See the Commentary for the order.  A frame with no main-area window at
all breaks the frame's own invariant, and signals."
  (let ((standing (zettel-workspace-popup--standing-window))
        (view (let ((ws (zettel-workspace--ws-current-name)))
                (and ws (zettel-workspace-window--panel-window :view ws))))
        (selected (selected-window)))
    (cond
     (standing (cons standing "replaces-popup"))
     (view (cons view "view"))
     ((not (zettel-workspace-window--side-window-p selected)) (cons selected "selected"))
     (t
      (let ((largest (zettel-workspace--frontend-largest-main-area-window)))
        (unless (window-live-p largest)
          (zettel-workspace--error zettel-workspace-popup--log-scope "elisp.popup.host-window: rejected reason=no-main-area-window frame={frame}"
                             :frame (prin1-to-string (selected-frame)))
          (error "zettel: the frame has no main-area window to show a popup in"))
        (cons largest "largest-main-area"))))))

(defun zettel-workspace-popup--put-back ()
  "Put back what the current popup buffer's window showed before it.
The popup buffer's `kill-buffer-hook'.  Does nothing once the popup has
handed its window to a popup that replaced it, or when its window no
longer shows it.  A put-back buffer that died meanwhile leaves the
window to Emacs, which shows another buffer there as it does for every
killed buffer."
  (let* ((stand-in zettel-workspace-popup--stand-in)
         (win (plist-get stand-in :window))
         (prior (plist-get stand-in :buffer)))
    (setq zettel-workspace-popup--stand-in nil)
    (cond
     ((null stand-in) nil)
     ((not (and (window-live-p win) (eq (window-buffer win) (current-buffer))))
      (zettel-workspace--log zettel-workspace-popup--log-scope "elisp.popup.put-back: skipped reason=window-moved-on buffer={buffer} window={window}"
                       :buffer (buffer-name) :window (prin1-to-string win)))
     ((not (buffer-live-p prior))
      (zettel-workspace--info zettel-workspace-popup--log-scope "elisp.popup.put-back: skipped reason=prior-buffer-dead buffer={buffer} window={window}"
                        :buffer (buffer-name) :window (prin1-to-string win)))
     (t
      (set-window-buffer win prior)
      (set-window-dedicated-p win (plist-get stand-in :dedicated))
      (zettel-workspace--log zettel-workspace-popup--log-scope "elisp.popup.put-back: buffer={buffer} window={window} restored={restored}"
                       :buffer (buffer-name) :window (prin1-to-string win) :restored (buffer-name prior))))))

(defun zettel-workspace-popup--save-if-visiting ()
  "Save the current buffer when it visits a file and has unsaved edits.
A popup's close never loses an edit to a notes or source file."
  (when (and buffer-file-name (buffer-modified-p))
    (zettel-workspace--info zettel-workspace-popup--log-scope "elisp.popup.autosave: buffer={buffer} file={file}"
                      :buffer (buffer-name) :file buffer-file-name)
    (save-buffer)))

(defun zettel-workspace-popup--close (buffer)
  "Close the popup BUFFER: save its file edits, then kill it.
Its `kill-buffer-hook' puts back what it stood in for."
  (with-current-buffer buffer
    (zettel-workspace-popup--save-if-visiting))
  (kill-buffer buffer))

;;;###autoload
(defun zettel-workspace-popup-show (buffer)
  "Show BUFFER in the shared Zettel popup and return its window.
Takes the window `zettel-workspace-popup--host-window' names (the current
workspace's view, normally), selects it, and enables
`zettel-workspace-popup-mode' in BUFFER, so `q' closes it, kills it and puts
back what the window showed.  No other window moves or resizes."
  (unless (buffer-live-p buffer)
    (zettel-workspace--error zettel-workspace-popup--log-scope "elisp.popup.show: rejected reason=dead-buffer buffer={buffer}"
                       :buffer (prin1-to-string buffer))
    (error "zettel: cannot show a dead buffer in a popup: %S" buffer))
  (let* ((host (zettel-workspace-popup--host-window))
         (win (car host))
         (shown (window-buffer win))
         (replaced (and (equal (cdr host) "replaces-popup") (not (eq shown buffer)) shown)))
    (cond
     ((eq shown buffer) nil)
     (replaced
      ;; The replaced popup hands over what it stood in for, so the view
      ;; comes back when the NEW popup closes, never the old popup.
      (let ((stand-in (buffer-local-value 'zettel-workspace-popup--stand-in replaced)))
        (with-current-buffer replaced (setq zettel-workspace-popup--stand-in nil))
        (with-current-buffer buffer (setq zettel-workspace-popup--stand-in stand-in))))
     (t
      (with-current-buffer buffer
        (setq zettel-workspace-popup--stand-in
              (list :window win :buffer shown :dedicated (window-dedicated-p win))))))
    (with-current-buffer buffer
      (setq zettel-workspace-popup--owned t)
      (add-hook 'kill-buffer-hook #'zettel-workspace-popup--put-back nil t)
      (zettel-workspace-popup-mode 1))
    (set-window-dedicated-p win nil)
    (set-window-buffer win buffer)
    (select-window win)
    (when replaced
      (zettel-workspace-popup--close replaced))
    (zettel-workspace--log zettel-workspace-popup--log-scope "elisp.popup.show: buffer={buffer} window={window} host={host} replaced={replaced}"
                     :buffer (buffer-name buffer) :window (prin1-to-string win) :host (cdr host)
                     :replaced (if replaced (buffer-name replaced) "none"))
    win))

(defun zettel-workspace-popup-quit ()
  "Close the current Zettel popup and put back what it stood in for.
Bound to `q' in Evil normal state inside every Zettel popup."
  (interactive)
  (zettel-workspace--log zettel-workspace-popup--log-scope "elisp.popup.quit: buffer={buffer}" :buffer (buffer-name))
  (zettel-workspace-popup--close (current-buffer)))

(defun zettel-workspace-popup--path-buffer (path)
  "Return the buffer showing PATH: dired for a directory, the file otherwise.
PATH must already exist — the caller checks, because a missing path is a
refusal and not a buffer this function could invent."
  (if (file-directory-p path)
      (progn
        (zettel-workspace--log zettel-workspace-popup--log-scope "elisp.popup.buffer: kind=directory path={path}" :path path)
        (dired-noselect path))
    (zettel-workspace--log zettel-workspace-popup--log-scope "elisp.popup.buffer: kind=file path={path}" :path path)
    (find-file-noselect path)))

(defun zettel-workspace-popup--goto-line (buffer line)
  "Move point in BUFFER to LINE, 1-indexed, and return the position.
A LINE past the end of the buffer lands on the last line rather than
failing: the daemon's line is a hint at a location, and a stale hint must
still open the file."
  (with-current-buffer buffer
    (goto-char (point-min))
    (forward-line (1- line))
    (zettel-workspace--log zettel-workspace-popup--log-scope "elisp.popup.goto-line: buffer={buffer} line={line} point={point}"
                     :buffer (buffer-name buffer) :line line :point (point))
    (point)))

;;;###autoload
(defun zettel-workspace-popup-open (path &optional line)
  "Open PATH in the shared Zettel popup.
A directory opens in dired; a file opens at LINE when given (1-indexed)
and at its top otherwise.  Returns the buffer.

A PATH that does not exist is a refusal, not a new file: the callers all
relay a location someone else observed, so inventing an empty buffer for
a stale one would hide the staleness."
  (interactive "fOpen in popup: ")
  (unless (and (stringp path) (not (string-empty-p path)))
    (zettel-workspace--error zettel-workspace-popup--log-scope "elisp.popup.open: rejected reason=empty-path path={path}" :path (prin1-to-string path))
    (user-error "zettel: no path to open"))
  (let ((expanded (expand-file-name path)))
    (unless (file-exists-p expanded)
      (zettel-workspace--error zettel-workspace-popup--log-scope "elisp.popup.open: rejected reason=missing-path path={path}"
                         :path expanded)
      (user-error "zettel: no such path: %s" expanded))
    (let ((buffer (zettel-workspace-popup--path-buffer expanded)))
      (when (and line (not (file-directory-p expanded)))
        (zettel-workspace-popup--goto-line buffer line))
      (when (and line (file-directory-p expanded))
        (zettel-workspace--log zettel-workspace-popup--log-scope "elisp.popup.open: line ignored reason=directory path={path} line={line}"
                         :path expanded :line line))
      (zettel-workspace-popup-show buffer)
      (zettel-workspace--info zettel-workspace-popup--log-scope "elisp.popup.open: opened path={path} line={line} buffer={buffer}"
                        :path expanded :line (or line "none") :buffer (buffer-name buffer))
      buffer)))

(provide 'zettel-workspace-popup)
;;; popup.el ends here
