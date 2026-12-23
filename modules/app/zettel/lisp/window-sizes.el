;;; window-sizes.el --- the sizes the user gave Zettel's windows -*- lexical-binding: t; -*-

;;; Commentary:

;; THE USER'S RESIZES OF THE SIDEBAR AND THE COMPOSER OUTLIVE EMACS.  The
;; sidebar opens at a fraction of the frame's width
;; (`zettel-workspace--sidebar-view-width') and the composer at a floor derived from
;; the frame's height (`zettel-workspace-window--input-height').  However the user
;; resizes either window, by dragging its divider or by an Emacs command
;; (`enlarge-window', `window-resize', `shrink-window-horizontally'), the
;; window's new size is stored here and replaces that default the next time
;; the window opens, in this Emacs and after a restart.
;;
;; ONE OBSERVER, NO PER-COMMAND HOOKS.  Every way of resizing ends in a
;; window-size change on the frame, so the observer
;; (`zettel-workspace-window-sizes-observe') runs from `window-size-change-functions'
;; and compares each window's size with the one it last saw.  A change counts
;; as the user's only while the frame's own extent (its width for the sidebar,
;; the root window's pixel height for the composer) is unchanged since that
;; sighting: a frame resize, or a tab bar line appearing, moves the windows too
;; and is not a choice.  The program's own sizing of the composer
;; (`zettel-workspace-window--apply-height') tells the observer its new height
;; (`zettel-workspace-window-sizes-note') so it is never taken for one.
;;
;; WHAT IS STORED.  A fraction of the frame extent, per kind, so a restart on
;; a frame of another size keeps the proportions.  The record lives in
;; `window-sizes.eld' under the global state dir, read once and written
;; after the resize settles (and when Emacs exits).

;;; Code:

(require 'cl-lib)

(declare-function zettel-workspace--error "core")
(declare-function zettel-workspace--info "core")
(declare-function zettel-workspace--global-state-file "core")
(declare-function zettel-workspace--ws-current-name "core")
(declare-function zettel-workspace-sidebar-view-window "sidebar-view")
(declare-function zettel-workspace-window--input-body-lines "window" (win))
(declare-function zettel-workspace-window--panel-window "window")
(declare-function zettel-workspace-window-settle-input-height "window" (frame))

(defconst zettel-workspace-window-sizes--central
  '(:zettel-workspace-central "window sizes span every workspace")
  "The log scope of a window-sizes record.")

(defconst zettel-workspace-window-sizes--seen-parameter 'zettel-workspace-window-sizes-seen
  "Window parameter holding (EXTENT . SIZE) as the observer last saw the window.")

(defconst zettel-workspace-window-sizes--write-delay 1.0
  "Seconds a recorded size waits for further resizes before it is written.
A drag records on every redisplay; one write follows its last.")

(defvar zettel-workspace-window-sizes--table nil
  "The stored fractions as an alist of (KIND . FRACTION), or `unread'.")

(defvar zettel-workspace-window-sizes--write-timer nil
  "The pending write of the table, or nil.")

(defun zettel-workspace-window-sizes--file ()
  "The file the stored sizes live in."
  (zettel-workspace--global-state-file "window-sizes.eld"))

(defun zettel-workspace-window-sizes--load ()
  "The stored fractions, read from the file on first use.
An unreadable file is logged at error and treated as empty, so the next
resize writes a good one."
  (when (or (null zettel-workspace-window-sizes--table)
            (eq zettel-workspace-window-sizes--table 'unread))
    (setq zettel-workspace-window-sizes--table
          (let ((file (zettel-workspace-window-sizes--file)))
            (if (not (file-exists-p file))
                (list :none)
              (condition-case err
                  (with-temp-buffer
                    (insert-file-contents file)
                    (let ((data (read (current-buffer))))
                      (unless (and (listp data) (cl-every #'consp data))
                        (error "not an alist: %S" data))
                      (cons :none data)))
                (error
                 (zettel-workspace--error zettel-workspace-window-sizes--central
                                    "elisp.window-sizes.read-failed file={file} error={error}"
                                    :file file :error (error-message-string err))
                 (list :none)))))))
  (cdr zettel-workspace-window-sizes--table))

(defun zettel-workspace-window-sizes-get (kind)
  "The stored fraction for KIND (`sidebar' or `input'), or nil."
  (alist-get kind (zettel-workspace-window-sizes--load)))

(defun zettel-workspace-window-sizes--write ()
  "Write the table to its file now, replacing it atomically."
  (when (timerp zettel-workspace-window-sizes--write-timer)
    (cancel-timer zettel-workspace-window-sizes--write-timer))
  (setq zettel-workspace-window-sizes--write-timer nil)
  (when (consp zettel-workspace-window-sizes--table)
    (let* ((file (zettel-workspace-window-sizes--file))
           (tmp (concat file ".tmp")))
      (condition-case err
          (progn
            (make-directory (file-name-directory file) t)
            (with-temp-file tmp
              (let ((print-length nil) (print-level nil))
                (prin1 (cdr zettel-workspace-window-sizes--table) (current-buffer))))
            (rename-file tmp file t))
        (error
         (zettel-workspace--error zettel-workspace-window-sizes--central
                            "elisp.window-sizes.write-failed file={file} error={error}"
                            :file file :error (error-message-string err)))))))

(defun zettel-workspace-window-sizes-record (kind fraction)
  "Store FRACTION as KIND's size, and schedule the write.  Non-nil when it changed."
  (let ((fraction (/ (round (* fraction 1e6)) 1e6)))
    (unless (equal fraction (zettel-workspace-window-sizes-get kind))
      (setcdr zettel-workspace-window-sizes--table
              (cons (cons kind fraction)
                    (assq-delete-all kind (cdr zettel-workspace-window-sizes--table))))
      (zettel-workspace--info zettel-workspace-window-sizes--central
                        "elisp.window-sizes.recorded kind={kind} fraction={fraction}"
                        :kind (symbol-name kind) :fraction fraction)
      (when (timerp zettel-workspace-window-sizes--write-timer)
        (cancel-timer zettel-workspace-window-sizes--write-timer))
      (setq zettel-workspace-window-sizes--write-timer
            (run-with-timer zettel-workspace-window-sizes--write-delay nil
                            #'zettel-workspace-window-sizes--write))
      t)))

(defun zettel-workspace-window-sizes--measure (kind win)
  "KIND's (EXTENT . SIZE) for WIN: the frame's extent and the window's size.
The composer's are PIXELS: Emacs gives the bottom window's line count the
frame's rounding remainder, so a drag of less than a line left the count
as it was and went unseen."
  (let ((frame (window-frame win)))
    (pcase kind
      ('sidebar (cons (frame-width frame) (window-total-width win)))
      ('input (cons (window-pixel-height (frame-root-window frame))
                    (window-pixel-height win))))))

(defun zettel-workspace-window-sizes--fraction (kind win)
  "The fraction of the frame that KIND's window WIN takes, as it is stored.
The composer's is its whole text lines over the main area's lines, the
unit `zettel-workspace-window--input-height' reads it back in."
  (let ((frame (window-frame win)))
    (pcase kind
      ('sidebar (/ (float (window-total-width win)) (frame-width frame)))
      ('input (/ (float (zettel-workspace-window--input-body-lines win))
                 (window-total-height (frame-root-window frame)))))))

(defun zettel-workspace-window-sizes-note (kind win)
  "Remember WIN's current size as one the user did not choose.
Called after a resize Zettel made itself, so the observer does not take
it for the user's."
  (set-window-parameter win zettel-workspace-window-sizes--seen-parameter
                        (zettel-workspace-window-sizes--measure kind win)))

(defun zettel-workspace-window-sizes--observe-window (kind win)
  "Record WIN's size as KIND's when the user has changed it since last seen."
  (let ((seen (window-parameter win zettel-workspace-window-sizes--seen-parameter))
        (now (zettel-workspace-window-sizes--measure kind win)))
    (set-window-parameter win zettel-workspace-window-sizes--seen-parameter now)
    (when (and seen
               (eql (car seen) (car now))
               (/= (cdr seen) (cdr now)))
      (zettel-workspace-window-sizes-record kind (zettel-workspace-window-sizes--fraction kind win)))))

(defun zettel-workspace-window-sizes-observe (&optional frame)
  "Record a user's resize of FRAME's sidebar or composer window.
The composer is then put on the height just stored, and the cold gates told
it (`zettel-workspace-window-settle-input-height').
Registered on `window-size-change-functions'."
  (let* ((frame (if (framep frame) frame (selected-frame)))
         (sidebar (zettel-workspace-sidebar-view-window frame))
         (ws (zettel-workspace--ws-current-name))
         (input (and ws (zettel-workspace-window--panel-window :input ws frame))))
    (when (window-live-p sidebar)
      (zettel-workspace-window-sizes--observe-window 'sidebar sidebar))
    (when (window-live-p input)
      (zettel-workspace-window-sizes--observe-window 'input input))
    (zettel-workspace-window-settle-input-height frame)))

(add-hook 'window-size-change-functions #'zettel-workspace-window-sizes-observe)
(add-hook 'kill-emacs-hook
          (lambda ()
            (when zettel-workspace-window-sizes--write-timer
              (zettel-workspace-window-sizes--write))))

(provide 'window-sizes)

;;; window-sizes.el ends here
