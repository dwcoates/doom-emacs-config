;;; window-sizes.el --- the sizes the user gave Zettel's windows -*- lexical-binding: t; -*-

;;; Commentary:

;; THE USER'S RESIZES OF THE SIDEBAR AND THE COMPOSER OUTLIVE EMACS.  The
;; sidebar opens at a fraction of the frame's width
;; (`zettel-workspace--sidebar-view-width') and the composer at a floor derived from
;; the frame's height (`zettel-workspace-window--input-height').  However the user
;; resizes either window, by dragging its divider or by an Emacs command
;; (`enlarge-window', `shrink-window-horizontally', evil's `C-w >'), the
;; window's new size is stored here and replaces that default the next time
;; the window opens, in this Emacs and after a restart.
;;
;; ONE SIZE FOR EVERY WORKSPACE (owner ruling, 2026-12-23).  The panels'
;; arrangement belongs to the frame, never to a workspace.  A switch restores
;; the window configuration the arriving workspace was left with, at the sizes
;; of that time, so whatever changes a window's size or buffer, the observer
;; (`zettel-workspace-window-sizes-observe') puts both windows back on the
;; stored sizes before the frame is drawn.
;;
;; ONLY A RESIZE THE USER MAKES IS STORED, and it is recorded by the resize
;; itself: the functions every resizing key and divider drag ends in
;; (`zettel-workspace-window-sizes--user-resizers') are advised.  A size
;; that changed any other way is never a choice.  It used to be inferred
;; from the window's size having changed since last seen, which took a broken
;; layout's 211 column sidebar for a drag and gave it to every workspace
;; (2026-12-23).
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
(declare-function zettel-workspace-sidebar-view-window "sidebar-view" (&optional frame))
(declare-function zettel-workspace--sidebar-view-apply-width "sidebar-view" (win))
(declare-function zettel-workspace-window--input-body-lines "window" (win))
(declare-function zettel-workspace-window--panel-window "window" (kind &optional ws frame))
(declare-function zettel-workspace-window-settle-input-height "window" (frame))

(defconst zettel-workspace-window-sizes--central
  '(:zettel-workspace-central "window sizes span every workspace")
  "The log scope of a window-sizes record.")

(defconst zettel-workspace-window-sizes--user-resizers
  '(adjust-window-trailing-edge enlarge-window shrink-window)
  "The functions a user's resize ends in: a divider drag, and every resize key.
Programs resize with `window-resize', which is not one of them.")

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

(defun zettel-workspace-window-sizes--windows (frame)
  "FRAME's sized windows, as an alist of (KIND . WINDOW).
The sidebar counts only in its side window: a broken layout can show its
buffer in an ordinary one, whose width is not the sidebar's."
  (let* ((sidebar (zettel-workspace-sidebar-view-window frame))
         (ws (zettel-workspace--ws-current-name))
         (input (and ws (zettel-workspace-window--panel-window :input ws frame))))
    (append (when (and (window-live-p sidebar) (window-parameter sidebar 'window-side))
              (list (cons 'sidebar sidebar)))
            (when (window-live-p input)
              (list (cons 'input input))))))

(defun zettel-workspace-window-sizes--around-user-resize (resize &rest args)
  "Call RESIZE with ARGS, then store each panel size it changed.
RESIZE is one of `zettel-workspace-window-sizes--user-resizers'.  A change of
the frame's own extent (the minibuffer dragged taller) moves the windows
too and is not a choice of their size."
  (let ((before (mapcar (lambda (entry)
                          (cons entry (zettel-workspace-window-sizes--measure (car entry) (cdr entry))))
                        (zettel-workspace-window-sizes--windows (selected-frame)))))
    (prog1 (apply resize args)
      (pcase-dolist (`((,kind . ,win) . ,was) before)
        (when (window-live-p win)
          (let ((now (zettel-workspace-window-sizes--measure kind win)))
            (when (and (eql (car was) (car now)) (/= (cdr was) (cdr now)))
              (zettel-workspace-window-sizes-record
               kind (zettel-workspace-window-sizes--fraction kind win)))))))))

(dolist (resizer zettel-workspace-window-sizes--user-resizers)
  (advice-add resizer :around #'zettel-workspace-window-sizes--around-user-resize))

(defun zettel-workspace-window-sizes-observe (&optional frame)
  "Put FRAME's sidebar and composer on the one size every workspace shares.
The cold gates are told the composer's height too
\(`zettel-workspace-window-settle-input-height').
Registered on `window-size-change-functions' and
`window-buffer-change-functions', which run before the frame is drawn, so a
workspace switched to is never drawn at the sizes it was left with."
  (let* ((frame (if (framep frame) frame (selected-frame)))
         (sidebar (alist-get 'sidebar (zettel-workspace-window-sizes--windows frame))))
    (when sidebar
      (zettel-workspace--sidebar-view-apply-width sidebar))
    (zettel-workspace-window-settle-input-height frame)))

(add-hook 'window-size-change-functions #'zettel-workspace-window-sizes-observe)
(add-hook 'window-buffer-change-functions #'zettel-workspace-window-sizes-observe)
(add-hook 'kill-emacs-hook
          (lambda ()
            (when zettel-workspace-window-sizes--write-timer
              (zettel-workspace-window-sizes--write))))

(provide 'window-sizes)

;;; window-sizes.el ends here
