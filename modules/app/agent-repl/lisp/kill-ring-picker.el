;;; kill-ring-picker.el --- pick a kill to paste into the composer -*- lexical-binding: t; -*-

;;; Commentary:

;; `M-p' IN THE COMPOSER, IN EVERY EVIL STATE, PICKS A KILL TO PASTE.
;; `p' pastes the top of the kill ring; `M-p' offers the last
;; `agent-repl-kill-ring-limit' kills in a picker drawn like `SPC p p''s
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

(declare-function agent-repl--buffer-owner "agent-repl-core" (buf))
(declare-function agent-repl--ws-current-name "agent-repl-workspace" ())
(declare-function agent-repl--input-image-present-p "agent-repl-input" (path))
(declare-function agent-repl-annotation-column "agent-repl-core" (names gap))
(declare-function evil-normal-state-p "evil-states")
(defvar agent-repl-input-mode-map)
(defvar agent-repl--input-image-marker-property)
(defvar agent-repl--image-marker-text)

(defcustom agent-repl-kill-ring-limit 50
  "How many of the newest kills `M-p' in the composer offers."
  :type 'integer
  :group 'agent-repl)

(defconst agent-repl--kill-ring-text-width 80
  "Columns a kill's one-line text is cut to in the picker.")

(defconst agent-repl--kill-ring-image-label "[image]"
  "What an image in a kill is named in the picker's line.")

(defconst agent-repl--kill-ring-missing-mark "✕"
  "What opens the line of a kill whose image file is gone.")

;;;; ---- Reading the kill ring ------------------------------------------------

(defun agent-repl--kill-ring-images (text)
  "Return the image plists TEXT carries, in order.
Each is the value of `agent-repl--input-image-marker-property' on one
character of TEXT."
  (let ((pos 0) (images nil) (end (length text)))
    (while (< pos end)
      (let ((image (get-text-property pos agent-repl--input-image-marker-property text))
            (next (next-single-property-change
                   pos agent-repl--input-image-marker-property text end)))
        (when image
          (dotimes (_ (- next pos)) (push image images)))
        (setq pos next)))
    (nreverse images)))

(defun agent-repl--kill-ring-line (text)
  "Return TEXT as the one line the picker names it by.
Each image becomes `agent-repl--kill-ring-image-label', whitespace runs
become one space, and a line past `agent-repl--kill-ring-text-width' is cut
with an ellipsis.  A kill of nothing but whitespace is `[blank]'."
  (let* ((plain (substring-no-properties text))
         (named (replace-regexp-in-string
                 (regexp-quote agent-repl--image-marker-text)
                 agent-repl--kill-ring-image-label plain t t))
         (line (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " named))))
    (cond ((string-empty-p line) "[blank]")
          ((> (string-width line) agent-repl--kill-ring-text-width)
           (concat (truncate-string-to-width line (1- agent-repl--kill-ring-text-width)) "…"))
          (t line))))

(defun agent-repl--kill-ring-entries ()
  "Return the picker's entries: the newest `agent-repl-kill-ring-limit' kills.
Newest first.  Each entry is a plist of :candidate (the unique string the
picker completes over), :text (the kill, properties kept so an image stays
one) and :images (`agent-repl--kill-ring-images').  Two kills that read the
same line are told apart by a number after the line, so a candidate names
exactly one kill."
  (let ((seen (make-hash-table :test 'equal))
        (entries nil))
    (dolist (text (seq-take (seq-filter #'stringp kill-ring) agent-repl-kill-ring-limit))
      (let* ((line (agent-repl--kill-ring-line text))
             (count (puthash line (1+ (gethash line seen 0)) seen)))
        (push (list :candidate (if (= count 1) line (format "%s (%d)" line count))
                    :text text
                    :images (agent-repl--kill-ring-images text))
              entries)))
    (nreverse entries)))

;;;; ---- Drawing a line -------------------------------------------------------

(defun agent-repl--kill-ring-thumbnail (path)
  "Return PATH's image as a thumbnail one line of text high, or nil.
Nil when this frame cannot draw images.  The height is the frame's line of
text, so the thumbnail never makes its line taller than the others."
  (and (display-images-p)
       (create-image path nil nil
                     :height (frame-char-height)
                     :max-width (* 4 (frame-char-height))
                     :ascent 'center)))

(defun agent-repl--kill-ring-prefix (entry)
  "Return what opens ENTRY's line: its first image as a thumbnail, else blanks.
An image whose file is gone is drawn as `agent-repl--kill-ring-missing-mark'.
A frame that cannot draw images opens an image's line with the label's
bracket mark instead, which `agent-repl--kill-ring-line' already writes."
  (let* ((image (car (plist-get entry :images)))
         (path (plist-get image :path))
         (present (and image (agent-repl--input-image-present-p path)))
         (thumbnail (and present (agent-repl--kill-ring-thumbnail path))))
    (cond
     ((and image (not present))
      (concat (propertize agent-repl--kill-ring-missing-mark 'face 'error) " "))
     (thumbnail (concat (propertize " " 'display thumbnail) " "))
     (t "  "))))

(defun agent-repl--kill-ring-size (entry)
  "Return the size column for ENTRY: its lines and characters."
  (let* ((text (plist-get entry :text))
         (lines (1+ (cl-count ?\n text))))
    (format "%d %s, %d %s"
            lines (if (= lines 1) "line" "lines")
            (length text) (if (= (length text) 1) "char" "chars"))))

(defun agent-repl--kill-ring-affixation (entries)
  "Return the `affixation-function' for the picker over ENTRIES.
Each line is the thumbnail (or blanks), the candidate, and the size column
aligned past the widest candidate in `completions-annotations'."
  (let ((column (agent-repl-annotation-column
                 (mapcar (lambda (entry) (plist-get entry :candidate)) entries) 4)))
    (lambda (candidates)
      (mapcar
       (lambda (candidate)
         (let* ((entry (seq-find (lambda (e) (equal (plist-get e :candidate) candidate)) entries))
                (size (agent-repl--kill-ring-size entry)))
           (add-face-text-property 0 (length size) 'completions-annotations t size)
           (list candidate
                 (agent-repl--kill-ring-prefix entry)
                 (concat (propertize " " 'display `(space :align-to ,column)) size))))
       candidates))))

(defun agent-repl--kill-ring-table (entries)
  "Return the completion table offering ENTRIES' candidates, newest first.
A function table, because that is how a table states its affixation
function (`agent-repl--kill-ring-affixation').  It states its own sort
functions too, so a completion UI never undoes the newest-first order."
  (let ((candidates (mapcar (lambda (entry) (plist-get entry :candidate)) entries))
        (affixation (agent-repl--kill-ring-affixation entries)))
    (lambda (string predicate action)
      (if (eq action 'metadata)
          `(metadata (affixation-function . ,affixation)
                     (display-sort-function . identity)
                     (cycle-sort-function . identity))
        (complete-with-action action candidates string predicate)))))

;;;; ---- Pasting --------------------------------------------------------------

(defun agent-repl--kill-ring-read (entries)
  "Read one of ENTRIES from the user and return it."
  (let ((choice (completing-read "Paste kill: " (agent-repl--kill-ring-table entries) nil t)))
    (seq-find (lambda (entry) (equal (plist-get entry :candidate) choice)) entries)))

;;;###autoload
(defun agent-repl-kill-ring-paste ()
  "Pick one of the last `agent-repl-kill-ring-limit' kills and paste it at point.
In evil's normal state it pastes after the cursor, as `p' does.  Signals a
`user-error' when the kill ring is empty."
  (interactive "*")
  (let* ((ws (agent-repl--buffer-owner (current-buffer)))
         (entries (agent-repl--kill-ring-entries)))
    (unless entries
      (agent-repl--error ws "kill-ring-picker: kill ring is empty ws={ws}" :ws ws)
      (user-error "agent-repl: the kill ring is empty"))
    (let ((chosen (agent-repl--kill-ring-read entries)))
      (agent-repl--info ws "kill-ring-picker: pasting candidate={candidate} images={images} offered={offered}"
                        :candidate (plist-get chosen :candidate)
                        :images (length (plist-get chosen :images))
                        :offered (length entries))
      (when (and (fboundp 'evil-normal-state-p) (evil-normal-state-p) (not (eolp)))
        (forward-char))
      (setq this-command 'yank)
      (insert-for-yank (plist-get chosen :text)))))

;;;; ---- Keybinding -----------------------------------------------------------

;; `map!' is a no-op stub in the batch harness, so this binding is not
;; test-covered; the command is.  Every evil state: normal, insert,
;; visual, motion, emacs and replace.
(map! :map agent-repl-input-mode-map
      :nivmer "M-p" #'agent-repl-kill-ring-paste)

(provide 'kill-ring-picker)

;;; kill-ring-picker.el ends here
