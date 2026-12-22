;;; kill-ring-picker.el --- pick a kill to paste into the composer -*- lexical-binding: t; -*-

;;; Commentary:

;; `zettel-workspace-kill-ring-paste' PICKS A KILL TO PASTE.  It has no key:
;; `M-p' and `M-P' are unassigned in the composer.
;; `p' pastes the top of the kill ring; the command offers the last
;; `zettel-workspace-kill-ring-limit' kills in a picker drawn like `SPC p p''s
;; (a completion table with an affixation function, so every completion UI
;; draws it the same way) and pastes the one chosen at point.
;;
;; A LINE IS A KILL'S TEXT ON ONE LINE, newest first.  Whitespace runs
;; collapse to one space and a long kill is cut short with an ellipsis, so
;; the line says what was copied and the picker keeps its shape.  Beside
;; the text, an annotation column says how big the kill is.
;;
;; AN IMAGE IS DRAWN AS ITSELF.  An image in the composer is one marker
;; character (clipboard-image.el), so a kill that holds one carries the
;; marker property.  Its line opens with the image as a thumbnail the
;; height of a line of text, and the text names it `[image]'.  The kill
;; pasted back is the same string, so the image comes back as an image.
;; An image whose file is gone is drawn as a cross and still pastes: the
;; composer already says `[Image no longer available]' for it.
;;
;; THE PICKER CHANGES NOTHING UNTIL A KILL IS CHOSEN: quitting leaves the
;; buffer and the kill ring as they were.  A choice is inserted with
;; `insert-for-yank', so it is pasted as `C-y' would paste it.

;;; Code:

(require 'log-site)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(declare-function zettel-workspace--buffer-owner "zettel-workspace-core" (buf))
(declare-function zettel-workspace--ws-current-name "zettel-workspace-workspace" ())
(declare-function zettel-workspace--input-image-present-p "zettel-workspace-input" (path))
(declare-function zettel-workspace-annotation-column "zettel-workspace-core" (names gap))
(declare-function evil-normal-state-p "evil-states")
(defvar zettel-workspace-input-mode-map)
(defvar zettel-workspace--input-image-marker-property)
(defvar zettel-workspace--image-marker-text)

(defcustom zettel-workspace-kill-ring-limit 50
  "How many of the newest kills `zettel-workspace-kill-ring-paste' offers."
  :type 'integer
  :group 'zettel-workspace)

(defconst zettel-workspace--kill-ring-text-width 80
  "Columns a kill's one-line text is cut to in the picker.")

(defconst zettel-workspace--kill-ring-image-label "[image]"
  "What an image in a kill is named in the picker's line.")

(defconst zettel-workspace--kill-ring-missing-mark "✕"
  "What opens the line of a kill whose image file is gone.")

;;;; ---- Reading the kill ring ------------------------------------------------

(defun zettel-workspace--kill-ring-images (text)
  "Return the image plists TEXT carries, in order.
Each is the value of `zettel-workspace--input-image-marker-property' on one
character of TEXT."
  (let ((pos 0) (images nil) (end (length text)))
    (while (< pos end)
      (let ((image (get-text-property pos zettel-workspace--input-image-marker-property text))
            (next (next-single-property-change
                   pos zettel-workspace--input-image-marker-property text end)))
        (when image
          (dotimes (_ (- next pos)) (push image images)))
        (setq pos next)))
    (nreverse images)))

(defun zettel-workspace--kill-ring-line (text)
  "Return TEXT as the one line the picker names it by.
Each image becomes `zettel-workspace--kill-ring-image-label', whitespace runs
become one space, and a line past `zettel-workspace--kill-ring-text-width' is
cut
with an ellipsis.  A kill of nothing but whitespace is `[blank]'."
  (let* ((plain (substring-no-properties text))
         (named (replace-regexp-in-string
                 (regexp-quote zettel-workspace--image-marker-text)
                 zettel-workspace--kill-ring-image-label plain t t))
         (line (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " named))))
    (cond ((string-empty-p line) "[blank]")
          ((> (string-width line) zettel-workspace--kill-ring-text-width)
           (concat (truncate-string-to-width line (1- zettel-workspace--kill-ring-text-width)) "…"))
          (t line))))

(defun zettel-workspace--kill-ring-entries ()
  "Return the picker's entries: the newest `zettel-workspace-kill-ring-limit'
kills.
Newest first.  Each entry is a plist of :candidate (the unique string the
picker completes over), :text (the kill, properties kept so an image stays
one) and :images (`zettel-workspace--kill-ring-images').  Two kills that read
the
same line are told apart by a number after the line, so a candidate names
exactly one kill."
  (let ((seen (make-hash-table :test 'equal))
        (entries nil))
    (dolist (text (seq-take (seq-filter #'stringp kill-ring) zettel-workspace-kill-ring-limit))
      (let* ((line (zettel-workspace--kill-ring-line text))
             (count (puthash line (1+ (gethash line seen 0)) seen)))
        (push (list :candidate (if (= count 1) line (format "%s (%d)" line count))
                    :text text
                    :images (zettel-workspace--kill-ring-images text))
              entries)))
    (nreverse entries)))

;;;; ---- Drawing a line -------------------------------------------------------

(defun zettel-workspace--kill-ring-thumbnail (path)
  "Return PATH's image as a thumbnail one line of text high, or nil.
Nil when this frame cannot draw images.  The height is the frame's line of
text, so the thumbnail never makes its line taller than the others."
  (and (display-images-p)
       (create-image path nil nil
                     :height (frame-char-height)
                     :max-width (* 4 (frame-char-height))
                     :ascent 'center)))

(defun zettel-workspace--kill-ring-prefix (entry)
  "Return what opens ENTRY's line: its first image as a thumbnail, else blanks.
An image whose file is gone is drawn as
`zettel-workspace--kill-ring-missing-mark'.
A frame that cannot draw images opens an image's line with the label's
bracket mark instead, which `zettel-workspace--kill-ring-line' already writes."
  (let* ((image (car (plist-get entry :images)))
         (path (plist-get image :path))
         (present (and image (zettel-workspace--input-image-present-p path)))
         (thumbnail (and present (zettel-workspace--kill-ring-thumbnail path))))
    (cond
     ((and image (not present))
      (concat (propertize zettel-workspace--kill-ring-missing-mark 'face 'error) " "))
     (thumbnail (concat (propertize " " 'display thumbnail) " "))
     (t "  "))))

(defun zettel-workspace--kill-ring-size (entry)
  "Return the size column for ENTRY: its lines and characters."
  (let* ((text (plist-get entry :text))
         (lines (1+ (cl-count ?\n text))))
    (format "%d %s, %d %s"
            lines (if (= lines 1) "line" "lines")
            (length text) (if (= (length text) 1) "char" "chars"))))

(defun zettel-workspace--kill-ring-affixation (entries)
  "Return the `affixation-function' for the picker over ENTRIES.
Each line is the thumbnail (or blanks), the candidate, and the size column
aligned past the widest candidate in `completions-annotations'."
  (let ((column (zettel-workspace-annotation-column
                 (mapcar (lambda (entry) (plist-get entry :candidate)) entries) 4)))
    (lambda (candidates)
      (mapcar
       (lambda (candidate)
         (let* ((entry (seq-find (lambda (e) (equal (plist-get e :candidate) candidate)) entries))
                (size (zettel-workspace--kill-ring-size entry)))
           (add-face-text-property 0 (length size) 'completions-annotations t size)
           (list candidate
                 (zettel-workspace--kill-ring-prefix entry)
                 (concat (propertize " " 'display `(space :align-to ,column)) size))))
       candidates))))

(defun zettel-workspace--kill-ring-table (entries)
  "Return the completion table offering ENTRIES' candidates, newest first.
A function table, because that is how a table states its affixation
function (`zettel-workspace--kill-ring-affixation').  It states its own sort
functions too, so a completion UI never undoes the newest-first order."
  (let ((candidates (mapcar (lambda (entry) (plist-get entry :candidate)) entries))
        (affixation (zettel-workspace--kill-ring-affixation entries)))
    (lambda (string predicate action)
      (if (eq action 'metadata)
          `(metadata (affixation-function . ,affixation)
                     (display-sort-function . identity)
                     (cycle-sort-function . identity))
        (complete-with-action action candidates string predicate)))))

;;;; ---- Pasting --------------------------------------------------------------

(defun zettel-workspace--kill-ring-read (entries)
  "Read one of ENTRIES from the user and return it."
  (let ((choice (completing-read "Paste kill: " (zettel-workspace--kill-ring-table entries) nil t)))
    (seq-find (lambda (entry) (equal (plist-get entry :candidate) choice)) entries)))

;;;###autoload
(defun zettel-workspace-kill-ring-paste ()
  "Pick one of the last `zettel-workspace-kill-ring-limit' kills and paste it at
point.
In evil's normal state it pastes after the cursor, as `p' does.  Signals a
`user-error' when the kill ring is empty."
  (interactive "*")
  (let* ((ws (zettel-workspace--buffer-owner (current-buffer)))
         (entries (zettel-workspace--kill-ring-entries)))
    (unless entries
      (zettel-workspace--error ws "kill-ring-picker: kill ring is empty ws={ws}" :ws ws)
      (user-error "zettel: the kill ring is empty"))
    (let ((chosen (zettel-workspace--kill-ring-read entries)))
      (zettel-workspace--info ws "kill-ring-picker: pasting candidate={candidate} images={images} offered={offered}"
                        :candidate (plist-get chosen :candidate)
                        :images (length (plist-get chosen :images))
                        :offered (length entries))
      (when (and (fboundp 'evil-normal-state-p) (evil-normal-state-p) (not (eolp)))
        (forward-char))
      (setq this-command 'yank)
      (insert-for-yank (plist-get chosen :text)))))

(provide 'kill-ring-picker)

;;; kill-ring-picker.el ends here
