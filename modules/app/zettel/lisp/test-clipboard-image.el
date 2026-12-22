;;; test-clipboard-image.el --- ERT tests for clipboard-image.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-clipboard-image.el -f ert-run-tests-batch-and-exit
;;
;; Both external boundaries are stubbed per test, so no case reads the real
;; clipboard or runs a program: `zettel-workspace--image-clipboard-selection' is a
;; clipboard the test scripts (its TARGETS and each type's bytes), and
;; `zettel-workspace--image-call-process' records `sips' and the image opener.
;;
;; The behavior under test: a paste with an image (and no text) on the
;; clipboard puts ONE marker character at point, and that character is the
;; whole record of the image -- input.el reads it back in its place among
;; the words.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;; Evil is not loaded in the batch harness; its register variable is
;; special in production, so it is special here too.
(defvar evil-this-register)

;;;; ---- Fixtures ----

(defvar zettel-workspace-test-image--clipboard nil
  "The scripted clipboard: an alist of (TYPE . VALUE), TARGETS included.")

(defvar zettel-workspace-test-image--calls nil
  "Program invocations, oldest first, as (PROGRAM . ARGS).")

(defvar zettel-workspace-test-image--exit 0
  "The exit code the stubbed program boundary answers.")

(defvar zettel-workspace-test-image--errors nil
  "Error records, oldest first, as formatted lines.")

(defvar zettel-workspace-test-image--gone nil
  "Image paths whose files the current test says are gone.")

(defvar zettel-workspace-test-image--dir nil
  "The temporary workspace directory for the test.")

(defun zettel-workspace-test-image--run (program &rest args)
  "Record PROGRAM ARGS; a `sips' run writes its `--out' file when it succeeds."
  (setq zettel-workspace-test-image--calls
        (append zettel-workspace-test-image--calls (list (cons program args))))
  (when (and (equal program "sips") (eq 0 zettel-workspace-test-image--exit))
    (with-temp-file (car (last args)) (insert "converted-png")))
  zettel-workspace-test-image--exit)

(defun zettel-workspace-test-image--clip (&rest pairs)
  "Script the clipboard to hold PAIRS, alternating TYPE and VALUE.
TARGETS is derived from the types, as a vector, the way Emacs answers it."
  (let ((alist nil))
    (while pairs
      (push (cons (car pairs) (cadr pairs)) alist)
      (setq pairs (cddr pairs)))
    (setq alist (nreverse alist))
    (setq zettel-workspace-test-image--clipboard
          (cons (cons 'TARGETS (vconcat (cons 'TARGETS (mapcar #'car alist)))) alist))))

(defmacro zettel-workspace-test-image--with (&rest body)
  "Run BODY in a live composer buffer with both boundaries stubbed."
  (declare (indent 0))
  `(let* ((zettel-workspace-test-image--clipboard nil)
          (zettel-workspace-test-image--calls nil)
          (zettel-workspace-test-image--exit 0)
          (zettel-workspace-test-image--errors nil)
          (zettel-workspace-test-image--gone nil)
          (system-type 'darwin)
          (zettel-workspace-test-image--dir (make-temp-file "zettel-workspace-image-test" t))
          (buf (generate-new-buffer " *zettel-workspace-test-composer*")))
     (unwind-protect
         (progn
           (with-current-buffer buf
             (setq-local zettel-workspace--owning-workspace "ws-one")
             (zettel-workspace-input-mode))
           (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws-one"))
                     ((symbol-function 'zettel-workspace--ws-dir)
                      (lambda (_ws) zettel-workspace-test-image--dir))
                     ((symbol-function 'zettel-workspace--ws-get)
                      (lambda (_ws key) (when (eq key :input-buffer) buf)))
                     ((symbol-function 'zettel-workspace--image-clipboard-selection)
                      (lambda (type) (cdr (assq type zettel-workspace-test-image--clipboard))))
                     ((symbol-function 'zettel-workspace--image-call-process)
                      #'zettel-workspace-test-image--run)
                     ((symbol-function 'zettel-workspace--emit-error)
                      (lambda (_ws fmt &rest args)
                        (setq zettel-workspace-test-image--errors
                              (append zettel-workspace-test-image--errors
                                      (list (zettel-workspace-log-site-render fmt args))))))
                     ((symbol-function 'display-images-p) (lambda (&rest _) nil))
                     ;; Images name files no test writes: each is present
                     ;; unless a test says its file is gone.
                     ((symbol-function 'zettel-workspace--input-image-present-p)
                      (lambda (path) (not (member path zettel-workspace-test-image--gone))))
                     ((symbol-function 'message) (lambda (&rest _) nil)))
             (with-current-buffer buf ,@body)))
       (kill-buffer buf)
       (delete-directory zettel-workspace-test-image--dir t))))

(defun zettel-workspace-test-image--images ()
  "Return the images the current composer holds, in order."
  (zettel-workspace-input-attachments))

(defun zettel-workspace-test-image--kept (name)
  "Return the absolute path of NAME in the test's image directory."
  (expand-file-name (concat ".claude/emacs/images/" name) zettel-workspace-test-image--dir))

(defun zettel-workspace-test-image--kept-name (data extension)
  "Return the file name DATA is kept under, with EXTENSION."
  (format "clip-%s.%s" (substring (secure-hash 'sha256 data) 0 16) extension))

;;;; ---- What the clipboard holds ----

(ert-deftest zettel-workspace-image-paste-type-is-the-image-when-no-text-rides-with-it ()
  "An image with no text on the clipboard is pasted as the image."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/png "PNG")
    (should (equal (car (zettel-workspace--image-clipboard-paste-type "ws-one")) 'image/png))))

(ert-deftest zettel-workspace-image-paste-type-is-nil-when-text-rides-with-the-image ()
  "Text on the clipboard makes the paste the ordinary one, image or not."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'STRING "report.png" 'image/tiff "TIFF")
    (should (null (zettel-workspace--image-clipboard-paste-type "ws-one")))))

(ert-deftest zettel-workspace-image-paste-type-is-nil-with-no-image ()
  "A clipboard holding only text pastes text."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'STRING "words")
    (should (null (zettel-workspace--image-clipboard-paste-type "ws-one")))))

(ert-deftest zettel-workspace-image-paste-type-is-nil-on-an-empty-clipboard ()
  "A clipboard answering no TARGETS at all pastes as usual."
  (zettel-workspace-test-image--with
    (should (null (zettel-workspace--image-clipboard-paste-type "ws-one")))))

(ert-deftest zettel-workspace-image-paste-type-prefers-png-over-tiff ()
  "PNG wins over the TIFF a macOS app offers beside it."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/tiff "TIFF" 'image/png "PNG")
    (should (equal (car (zettel-workspace--image-clipboard-paste-type "ws-one")) 'image/png))))

(ert-deftest zettel-workspace-image-targets-read-a-list-answer ()
  "A TARGETS answer given as a list is read like the vector."
  (zettel-workspace-test-image--with
    (setq zettel-workspace-test-image--clipboard '((TARGETS . (TARGETS image/gif))))
    (should (equal (zettel-workspace--image-clipboard-targets "ws-one") '(TARGETS image/gif)))))

;;;; ---- Capture ----

(ert-deftest zettel-workspace-image-capture-keeps-the-bytes-under-their-digest ()
  "The clipboard's bytes are written to a file named by their digest."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/png "PNG-BYTES")
    (let ((kept (zettel-workspace--image-capture "ws-one" (assq 'image/png zettel-workspace--image-clipboard-types))))
      (should (equal kept (cons (zettel-workspace-test-image--kept
                                 (zettel-workspace-test-image--kept-name "PNG-BYTES" "png"))
                                "image/png")))
      (should (equal (with-temp-buffer
                       (set-buffer-multibyte nil)
                       (insert-file-contents-literally (car kept))
                       (buffer-string))
                     "PNG-BYTES")))))

(ert-deftest zettel-workspace-image-capture-of-the-same-image-twice-is-one-file ()
  "Pasting the same bytes twice keeps one file."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/png "PNG-BYTES")
    (let ((entry (assq 'image/png zettel-workspace--image-clipboard-types)))
      (should (equal (zettel-workspace--image-capture "ws-one" entry)
                     (zettel-workspace--image-capture "ws-one" entry)))
      (should (equal (length (directory-files (zettel-workspace-test-image--kept "") nil "\\`clip-")) 1)))))

(ert-deftest zettel-workspace-image-capture-keeps-a-jpeg-as-a-jpeg ()
  "A JPEG is kept and attached as `image/jpeg'."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/jpeg "JPEG")
    (should (equal (cdr (zettel-workspace--image-capture
                         "ws-one" (assq 'image/jpeg zettel-workspace--image-clipboard-types)))
                   "image/jpeg"))))

(ert-deftest zettel-workspace-image-capture-converts-a-tiff-with-sips ()
  "A TIFF is converted to PNG and attached as PNG."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/tiff "TIFF")
    (let* ((tiff (zettel-workspace-test-image--kept (zettel-workspace-test-image--kept-name "TIFF" "tiff")))
           (png (concat (file-name-sans-extension tiff) ".png")))
      (should (equal (zettel-workspace--image-capture
                      "ws-one" (assq 'image/tiff zettel-workspace--image-clipboard-types))
                     (cons png "image/png")))
      (should (equal zettel-workspace-test-image--calls
                     (list (list "sips" "-s" "format" "png" tiff "--out" png)))))))

(ert-deftest zettel-workspace-image-capture-refuses-a-failed-tiff-conversion ()
  "A `sips' that fails is a refusal, recorded at error."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/tiff "TIFF")
    (setq zettel-workspace-test-image--exit 1)
    (should-error (zettel-workspace--image-capture
                   "ws-one" (assq 'image/tiff zettel-workspace--image-clipboard-types))
                  :type 'user-error)
    (should (string-match-p "tiff conversion failed .* exit=1"
                            (car zettel-workspace-test-image--errors)))))

(ert-deftest zettel-workspace-image-capture-refuses-a-tiff-off-macos ()
  "Off macOS a TIFF cannot be converted: refused, recorded, nothing run."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/tiff "TIFF")
    (let ((system-type 'gnu/linux))
      (should-error (zettel-workspace--image-capture
                     "ws-one" (assq 'image/tiff zettel-workspace--image-clipboard-types))
                    :type 'user-error))
    (should (string-match-p "tiff conversion unsupported system-type=gnu/linux"
                            (car zettel-workspace-test-image--errors)))
    (should (null zettel-workspace-test-image--calls))))

(ert-deftest zettel-workspace-image-capture-refuses-a-clipboard-with-no-bytes ()
  "A type that answers no bytes is refused and recorded, and nothing is kept."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/png "")
    (should-error (zettel-workspace--image-capture
                   "ws-one" (assq 'image/png zettel-workspace--image-clipboard-types))
                  :type 'user-error)
    (should (string-match-p "no image bytes target=image/png"
                            (car zettel-workspace-test-image--errors)))
    (should (null (file-exists-p (zettel-workspace-test-image--kept ""))))))

(ert-deftest zettel-workspace-image-write-failure-is-recorded-and-resignalled ()
  "A write that fails is recorded at error with its path, then re-signalled."
  (zettel-workspace-test-image--with
    (cl-letf (((symbol-function 'zettel-workspace--write-file-atomically)
               (lambda (&rest _) (signal 'file-error '("Opening output file" "denied")))))
      (should-error (zettel-workspace--image-write "/nowhere/clip.png" "PNG" "ws-one")
                    :type 'file-error))
    (should (string-match-p "image write failed path=/nowhere/clip.png bytes=3"
                            (car zettel-workspace-test-image--errors)))))

(ert-deftest zettel-workspace-image-write-goes-through-the-shared-atomic-writer-as-binary ()
  "The bytes are written by the one atomic writer, unencoded."
  (zettel-workspace-test-image--with
    (let (written)
      (cl-letf (((symbol-function 'zettel-workspace--write-file-atomically)
                 (lambda (&rest args) (setq written args))))
        (zettel-workspace--image-write "/nowhere/clip.png" "PNG" "ws-one"))
      (should (equal written '("/nowhere/clip.png" "PNG" t))))))

;;;; ---- The image in the composer ----

(ert-deftest zettel-workspace-image-attach-inserts-one-character-at-point ()
  "An attached image is one character, inserted where point is."
  (zettel-workspace-test-image--with
    (insert "look  here")
    (goto-char 6)
    (zettel-workspace-input-attach-image "/tmp/a.png" "image/png")
    (should (equal (buffer-substring-no-properties (point-min) (point-max))
                   (concat "look " zettel-workspace--image-marker-text " here")))))

(ert-deftest zettel-workspace-image-attach-records-the-path-and-media-type ()
  "The character carries the image's path and MIME type."
  (zettel-workspace-test-image--with
    (zettel-workspace-input-attach-image "/tmp/a.png" "image/png")
    (should (equal (get-text-property (point-min) zettel-workspace--input-image-marker-property)
                   '(:path "/tmp/a.png" :media-type "image/png")))))

(ert-deftest zettel-workspace-image-attach-returns-the-character-position ()
  "The entry point answers where the image went."
  (zettel-workspace-test-image--with
    (insert "ab")
    (should (equal (zettel-workspace-input-attach-image "/tmp/a.png" "image/png") 3))))

(ert-deftest zettel-workspace-image-attach-outside-a-composer-is-fatal ()
  "Attaching anywhere but a composer is an invariant break."
  (zettel-workspace-test-image--with
    (with-temp-buffer
      (should-error (zettel-workspace-input-attach-image "/tmp/a.png" "image/png")))))

(ert-deftest zettel-workspace-image-words-typed-after-it-are-not-the-image ()
  "Text typed right after the image is the user's own, not more image."
  (zettel-workspace-test-image--with
    (zettel-workspace-input-attach-image "/tmp/a.png" "image/png")
    (insert-and-inherit "x")
    (should (null (get-text-property (1- (point-max)) zettel-workspace--input-image-marker-property)))))

(defun zettel-workspace-test-image--drawn ()
  "Draw the whole composer as redisplay would, and return its first character's
look."
  (zettel-workspace--image-decorate (point-min) (point-max))
  (list :display (get-text-property (point-min) 'display)
        :keymap (get-text-property (point-min) 'keymap)
        :help-echo (get-text-property (point-min) 'help-echo)))

(ert-deftest zettel-workspace-image-carries-only-its-record-until-drawn ()
  "The inserted character holds the record; how it looks is derived when drawn."
  (zettel-workspace-test-image--with
    (zettel-workspace-input-attach-image "/tmp/a.png" "image/png")
    (should (null (get-text-property (point-min) 'display)))))

(ert-deftest zettel-workspace-image-is-drawn-as-copied-image-without-graphics ()
  "A frame that cannot draw images shows the fallback text."
  (zettel-workspace-test-image--with
    (zettel-workspace-input-attach-image "/tmp/a.png" "image/png")
    (should (equal (plist-get (zettel-workspace-test-image--drawn) :display) "[Copied Image]"))))

(ert-deftest zettel-workspace-image-is-drawn-as-a-fixed-height-thumbnail-with-graphics ()
  "A frame that draws images shows the image scaled to the thumbnail height, width
capped."
  (zettel-workspace-test-image--with
    (zettel-workspace-input-attach-image "/tmp/a.png" "image/png")
    (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) t))
              ((symbol-function 'create-image)
               (lambda (file &rest props) (append (list 'image :file file) (cddr props)))))
      (should (equal (plist-get (zettel-workspace-test-image--drawn) :display)
                     (list 'image :file "/tmp/a.png"
                           :height zettel-workspace-image-thumbnail-height
                           :max-width zettel-workspace-image-thumbnail-max-width
                           :ascent 'center))))))

(ert-deftest zettel-workspace-image-a-present-image-opens-on-a-click ()
  "An image whose file exists carries the click that opens it."
  (zettel-workspace-test-image--with
    (zettel-workspace-input-attach-image "/tmp/a.png" "image/png")
    (should (eq (plist-get (zettel-workspace-test-image--drawn) :keymap) zettel-workspace--image-marker-map))))

(ert-deftest zettel-workspace-image-a-missing-image-is-drawn-as-no-longer-available ()
  "An image whose file is gone says so, and a click opens nothing."
  (zettel-workspace-test-image--with
    (zettel-workspace-input-attach-image "/tmp/gone.png" "image/png")
    (setq zettel-workspace-test-image--gone '("/tmp/gone.png"))
    (should (equal (zettel-workspace-test-image--drawn)
                   '(:display "[Image no longer available]" :keymap nil
                     :help-echo "/tmp/gone.png no longer exists")))))

(ert-deftest zettel-workspace-image-an-image-whose-file-goes-is-redrawn-as-missing ()
  "Drawing again after the file went replaces the image and its click."
  (zettel-workspace-test-image--with
    (zettel-workspace-input-attach-image "/tmp/a.png" "image/png")
    (zettel-workspace-test-image--drawn)
    (setq zettel-workspace-test-image--gone '("/tmp/a.png"))
    (should (equal (plist-get (zettel-workspace-test-image--drawn) :keymap) nil))))

(ert-deftest zettel-workspace-image-every-image-in-the-span-is-drawn ()
  "Two images side by side are each drawn from their own record."
  (zettel-workspace-test-image--with
    (zettel-workspace-input-attach-image "/tmp/a.png" "image/png")
    (zettel-workspace-input-attach-image "/tmp/gone.png" "image/png")
    (setq zettel-workspace-test-image--gone '("/tmp/gone.png"))
    (zettel-workspace--image-decorate (point-min) (point-max))
    (should (equal (list (get-text-property 1 'display) (get-text-property 2 'display))
                   '("[Copied Image]" "[Image no longer available]")))))

(ert-deftest zettel-workspace-image-drawing-leaves-the-composer-unmodified ()
  "Drawing is not editing: the buffer's modified flag is untouched."
  (zettel-workspace-test-image--with
    (zettel-workspace-input-attach-image "/tmp/a.png" "image/png")
    (set-buffer-modified-p nil)
    (zettel-workspace-test-image--drawn)
    (should-not (buffer-modified-p))))

(ert-deftest zettel-workspace-image-a-composer-draws-its-images-through-jit-lock ()
  "Every composer registers the drawing, so redisplay derives each image's look."
  (zettel-workspace-test-image--with
    (should (memq #'zettel-workspace--image-decorate jit-lock-functions))))

(defconst zettel-workspace-test-image--vocab
  (let* ((dir (file-name-directory (or load-file-name buffer-file-name)))
         (path (expand-file-name "../proto/vocab/image-thumbnail.json" dir)))
    (with-temp-buffer
      (insert-file-contents path)
      (let ((json-object-type 'alist)
            (json-key-type 'string))
        (json-read))))
  "The checked-in cross-language look of an image, decoded.")

(ert-deftest zettel-workspace-image-thumbnail-height-is-a-third-of-the-feeds ()
  "The composer draws images a third as tall as the feed (image-thumbnail.json)."
  (should (equal (* 3 (default-value 'zettel-workspace-image-thumbnail-height))
                 (cdr (assoc "height_px" zettel-workspace-test-image--vocab)))))

(ert-deftest zettel-workspace-image-thumbnail-max-width-is-a-third-of-the-former-cap ()
  "The composer's width cap is 160 pixels, a third of the former 480."
  (should (equal (default-value 'zettel-workspace-image-thumbnail-max-width) 160)))

(ert-deftest zettel-workspace-image-missing-display-says-the-shared-words ()
  "A lost image says what the feed says (image-thumbnail.json), bracketed."
  (should (equal zettel-workspace--image-missing-display
                 (format "[%s]" (cdr (assoc "missing_text" zettel-workspace-test-image--vocab))))))

(ert-deftest zettel-workspace-image-is-drawn-again-after-kill-and-yank ()
  "A killed and yanked image keeps its record, and drawing gives it back its click."
  (zettel-workspace-test-image--with
    (zettel-workspace-input-attach-image "/tmp/a.png" "image/png")
    (kill-region (point-min) (point-max))
    (insert-for-yank (current-kill 0))
    (should (eq (plist-get (zettel-workspace-test-image--drawn) :keymap) zettel-workspace--image-marker-map))
    (should (equal (zettel-workspace-test-image--images)
                   '((:path "/tmp/a.png" :media-type "image/png"))))))

;;;; ---- Opening ----

(defconst zettel-workspace-test-image--png '(:path "/tmp/a.png" :media-type "image/png")
  "A composer image the tests open.")

(ert-deftest zettel-workspace-image-open-asks-the-daemon-to-show-it-over-the-feed ()
  "Opening a present image hands it, whole, to the composer's OpenFeedImage send."
  (zettel-workspace-test-image--with
    (let (sent)
      (cl-letf (((symbol-function 'zettel-workspace--input-open-feed-image)
                 (lambda (ws image) (setq sent (list ws image)))))
        (zettel-workspace--image-open zettel-workspace-test-image--png "ws-one"))
      (should (equal sent (list "ws-one" zettel-workspace-test-image--png))))))

(ert-deftest zettel-workspace-image-open-runs-no-program ()
  "The image opens in the webapp: no viewer process is run."
  (zettel-workspace-test-image--with
    (cl-letf (((symbol-function 'zettel-workspace--input-open-feed-image) #'ignore))
      (zettel-workspace--image-open zettel-workspace-test-image--png "ws-one"))
    (should (null zettel-workspace-test-image--calls))))

(ert-deftest zettel-workspace-image-open-refuses-a-missing-file ()
  "A file that is gone is refused, recorded below error, and the daemon is not
asked."
  (zettel-workspace-test-image--with
    (setq zettel-workspace-test-image--gone '("/tmp/a.png"))
    (let (sent)
      (cl-letf (((symbol-function 'zettel-workspace--input-open-feed-image)
                 (lambda (&rest args) (setq sent args))))
        (should-error (zettel-workspace--image-open zettel-workspace-test-image--png "ws-one") :type 'user-error))
      (should (equal (list sent zettel-workspace-test-image--errors) '(nil nil))))))

(ert-deftest zettel-workspace-image-click-opens-the-clicked-image ()
  "A click on the image opens that image, path and MIME type."
  (zettel-workspace-test-image--with
    (let ((opened nil)
          (window-buffer (current-buffer)))
      (zettel-workspace-input-attach-image "/tmp/a.png" "image/png")
      (cl-letf (((symbol-function 'posn-window) (lambda (_) 'window))
                ((symbol-function 'window-buffer) (lambda (_) window-buffer))
                ((symbol-function 'posn-point) (lambda (_) 1))
                ((symbol-function 'zettel-workspace--image-open)
                 (lambda (image _ws) (setq opened image))))
        (zettel-workspace-input-open-image-at-mouse '(mouse-1 (window 1))))
      (should (equal opened zettel-workspace-test-image--png)))))

;;;; ---- Pasting ----

(ert-deftest zettel-workspace-image-yank-pastes-the-clipboard-image-at-point ()
  "`yank' with an image on the clipboard puts the image where point is."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/png "PNG")
    (insert "see ")
    (zettel-workspace-input-yank)
    (should (equal (zettel-workspace-test-image--images)
                   (list (list :path (zettel-workspace-test-image--kept
                                      (zettel-workspace-test-image--kept-name "PNG" "png"))
                               :media-type "image/png"))))
    (should (equal (get-text-property 5 zettel-workspace--input-image-marker-property)
                   (car (zettel-workspace-test-image--images))))))

(ert-deftest zettel-workspace-image-yank-with-text-on-the-clipboard-yanks ()
  "`yank' with text on the clipboard is the ordinary yank."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'STRING "words")
    (let ((yanked nil))
      (cl-letf (((symbol-function 'yank) (lambda (&optional _) (interactive) (setq yanked t))))
        (zettel-workspace-input-yank))
      (should yanked)
      (should (null (zettel-workspace-test-image--images))))))

(ert-deftest zettel-workspace-image-yank-with-a-prefix-yanks-an-older-kill ()
  "A prefix argument asks for an older kill, so the clipboard image is not pasted."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/png "PNG")
    (let ((yanked nil)
          (current-prefix-arg 2))
      (cl-letf (((symbol-function 'yank) (lambda (&optional _) (interactive) (setq yanked t))))
        (zettel-workspace-input-yank))
      (should yanked)
      (should (null (zettel-workspace-test-image--images))))))

(ert-deftest zettel-workspace-image-evil-paste-after-goes-after-the-cursor ()
  "Evil's `p' puts the image after the character under the cursor."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/png "PNG")
    (insert "ab")
    (goto-char 1)
    (let ((evil-this-register nil))
      (zettel-workspace-input-evil-paste-after))
    (should (get-text-property 2 zettel-workspace--input-image-marker-property))))

(ert-deftest zettel-workspace-image-evil-paste-before-goes-at-the-cursor ()
  "Evil's `P' puts the image before the character under the cursor."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/png "PNG")
    (insert "ab")
    (goto-char 1)
    (let ((evil-this-register nil))
      (zettel-workspace-input-evil-paste-before))
    (should (get-text-property 1 zettel-workspace--input-image-marker-property))))

(ert-deftest zettel-workspace-image-evil-paste-from-a-named-register-pastes-the-register ()
  "A named register holds what the user put in it, so evil pastes it."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/png "PNG")
    (let ((evil-this-register ?a)
          (pasted nil))
      (cl-letf (((symbol-function 'evil-paste-after)
                 (lambda (&rest _) (interactive) (setq pasted t))))
        (zettel-workspace-input-evil-paste-after))
      (should pasted)
      (should (null (zettel-workspace-test-image--images))))))

(ert-deftest zettel-workspace-image-attach-command-takes-the-image-beside-text ()
  "`C-c C-i' attaches the image even when text rides beside it."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'STRING "icon.png" 'image/png "PNG")
    (zettel-workspace-attach-clipboard-image)
    (should (equal (length (zettel-workspace-test-image--images)) 1))))

(ert-deftest zettel-workspace-image-attach-command-refuses-a-clipboard-with-no-image ()
  "`C-c C-i' with no image on the clipboard is refused, and nothing is attached."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'STRING "words")
    (should-error (zettel-workspace-attach-clipboard-image) :type 'user-error)
    (should (null (zettel-workspace-test-image--images)))))

;;;; ---- The shared paste decisions ----

(ert-deftest zettel-workspace-image-ensure-dir-creates-the-directory ()
  "The directory is made, parents included, and answered."
  (zettel-workspace-test-image--with
    (let ((dir (expand-file-name "a/b/" zettel-workspace-test-image--dir)))
      (should (equal (zettel-workspace--image-ensure-dir "ws-one" dir) dir))
      (should (file-directory-p dir)))))

(ert-deftest zettel-workspace-image-capture-into-keeps-the-image-where-dir-fn-says ()
  "The image is kept in the directory DIR-FN answers, under its digest."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/png "PNG")
    (let ((dir (file-name-as-directory (expand-file-name "elsewhere" zettel-workspace-test-image--dir))))
      (make-directory dir)
      (should (equal (zettel-workspace--image-capture-into
                      "scope" (lambda () dir) (assq 'image/png zettel-workspace--image-clipboard-types))
                     (cons (expand-file-name (zettel-workspace-test-image--kept-name "PNG" "png") dir)
                           "image/png"))))))

(ert-deftest zettel-workspace-image-capture-into-refuses-no-bytes-without-making-a-directory ()
  "A clipboard with no bytes is refused at error, and DIR-FN is never called."
  (zettel-workspace-test-image--with
    (let ((asked nil))
      (should-error (zettel-workspace--image-capture-into
                     "scope" (lambda () (setq asked t)) (assq 'image/png zettel-workspace--image-clipboard-types))
                    :type 'user-error)
      (should-not asked)
      (should (equal zettel-workspace-test-image--errors
                     '("clipboard-image: clipboard answered no image bytes target=image/png"))))))

(ert-deftest zettel-workspace-image-yank-runs-attach-on-an-image-only-clipboard ()
  "The shared yank hands the clipboard's image entry to ATTACH."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/png "PNG")
    (let ((attached nil))
      (zettel-workspace--image-yank "scope" (lambda (entry) (setq attached entry)))
      (should (equal (car attached) 'image/png)))))

(ert-deftest zettel-workspace-image-yank-yanks-text-without-attaching ()
  "With text on the clipboard the shared yank yanks, and ATTACH is not run."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'STRING "words")
    (let ((attached nil) (yanked nil))
      (cl-letf (((symbol-function 'yank) (lambda (&optional _) (interactive) (setq yanked t))))
        (zettel-workspace--image-yank "scope" (lambda (entry) (setq attached entry))))
      (should yanked)
      (should-not attached))))

(ert-deftest zettel-workspace-image-attach-forced-runs-attach-beside-text ()
  "The forced attach takes the image even with text beside it."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'STRING "icon.png" 'image/png "PNG")
    (let ((attached nil))
      (zettel-workspace--image-attach-forced "scope" (lambda (entry) (setq attached entry)))
      (should (equal (car attached) 'image/png)))))

(ert-deftest zettel-workspace-image-attach-forced-refuses-no-image ()
  "The forced attach with no image is refused, and ATTACH is not run."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'STRING "words")
    (let ((attached nil))
      (should-error (zettel-workspace--image-attach-forced "scope" (lambda (entry) (setq attached entry)))
                    :type 'user-error)
      (should-not attached))))

(ert-deftest zettel-workspace-image-evil-paste-runs-attach-after-the-cursor ()
  "The shared evil paste steps past the cursor's character, then runs ATTACH."
  (zettel-workspace-test-image--with
    (zettel-workspace-test-image--clip 'image/png "PNG")
    (insert "ab")
    (goto-char 1)
    (let ((evil-this-register nil) (at nil))
      (zettel-workspace--image-evil-paste #'ignore t "scope" (lambda (_entry) (setq at (point))))
      (should (equal at 2)))))

(ert-deftest zettel-workspace-image-composer-paste-commands-share-the-decisions ()
  "Every composer paste command runs its shared decision with the composer's
ATTACH."
  (zettel-workspace-test-image--with
    (let ((calls nil))
      (cl-letf (((symbol-function 'zettel-workspace--image-composer-attach) (lambda () 'composer))
                ((symbol-function 'zettel-workspace--image-yank)
                 (lambda (scope attach) (push (list 'yank scope attach) calls)))
                ((symbol-function 'zettel-workspace--image-attach-forced)
                 (lambda (scope attach) (push (list 'forced scope attach) calls)))
                ((symbol-function 'zettel-workspace--image-evil-paste)
                 (lambda (command after scope attach) (push (list command after scope attach) calls))))
        (zettel-workspace-input-yank)
        (zettel-workspace-attach-clipboard-image)
        (zettel-workspace-input-evil-paste-after)
        (zettel-workspace-input-evil-paste-before))
      (should (equal (nreverse calls)
                     '((yank "ws-one" composer)
                       (forced "ws-one" composer)
                       (evil-paste-after t "ws-one" composer)
                       (evil-paste-before nil "ws-one" composer)))))))

(ert-deftest zettel-workspace-image-paste-commands-are-remapped-in-the-composer ()
  "Every paste command the composer has runs the image-aware paste."
  (should (equal (list (lookup-key zettel-workspace-input-mode-map [remap yank])
                       (lookup-key zettel-workspace-input-mode-map [remap clipboard-yank])
                       (lookup-key zettel-workspace-input-mode-map [remap evil-paste-after])
                       (lookup-key zettel-workspace-input-mode-map [remap evil-paste-before]))
                 '(zettel-workspace-input-yank
                   zettel-workspace-input-yank
                   zettel-workspace-input-evil-paste-after
                   zettel-workspace-input-evil-paste-before))))

(ert-deftest zettel-workspace-image-boundaries-are-registered ()
  "Both external boundaries are registered, so the harness guards them."
  (should (memq 'zettel-workspace--image-call-process zettel-workspace--external-boundary-functions))
  (should (memq 'zettel-workspace--image-clipboard-selection zettel-workspace--external-boundary-functions)))

(provide 'test-clipboard-image)

;;; test-clipboard-image.el ends here

;;;; ---- Pasting into a creation prompt ----

(defmacro zettel-workspace-test-image--with-prompt (&rest body)
  "Run BODY in a stand-in creation-prompt minibuffer, state dir under the test's."
  (declare (indent 0))
  `(zettel-workspace-test-image--with
     (cl-letf (((symbol-function 'zettel-workspace--global-state-file)
                (lambda (relative) (expand-file-name relative zettel-workspace-test-image--dir))))
       (with-temp-buffer ,@body))))

(defun zettel-workspace-test-image--prompt-kept (data extension)
  "Return where a creation prompt keeps image DATA with EXTENSION."
  (expand-file-name (concat "prompt-images/" (zettel-workspace-test-image--kept-name data extension))
                    zettel-workspace-test-image--dir))

(ert-deftest zettel-workspace-image-prompt-marker-is-the-composer-marker-drawn-as-text ()
  "The prompt marker carries the image record and is drawn as `[pasted image]'."
  (let ((marker (zettel-workspace--image-prompt-marker "/a.png" "image/png")))
    (should (equal (get-text-property 0 zettel-workspace--input-image-marker-property marker)
                   '(:path "/a.png" :media-type "image/png")))
    (should (equal (get-text-property 0 'display marker) "[pasted image]"))
    (should (equal (substring-no-properties marker) zettel-workspace--image-marker-text))))

(ert-deftest zettel-workspace-image-prompt-text-reads-back-as-its-parts ()
  "Prompt text built from parts reads back as those parts."
  (let ((parts '("look " (:path "/a.png" :media-type "image/png") " and")))
    (should (equal (zettel-workspace--input-string-parts (zettel-workspace--image-prompt-text parts)) parts))))

(ert-deftest zettel-workspace-image-prompt-yank-pastes-the-image-as-a-marker ()
  "`yank' in a creation prompt inserts the image\\='s marker, kept in the prompt
directory."
  (zettel-workspace-test-image--with-prompt
    (zettel-workspace-test-image--clip 'image/png "PNG")
    (insert "see ")
    (zettel-workspace-prompt-yank)
    (should (equal (zettel-workspace--input-string-parts (buffer-string))
                   (list "see " (list :path (zettel-workspace-test-image--prompt-kept "PNG" "png")
                                      :media-type "image/png"))))
    (should (equal (get-text-property 5 'display) "[pasted image]"))
    (should (file-exists-p (zettel-workspace-test-image--prompt-kept "PNG" "png")))))

(ert-deftest zettel-workspace-image-prompt-yank-with-text-yanks ()
  "`yank' in a creation prompt with text on the clipboard is the ordinary yank."
  (zettel-workspace-test-image--with-prompt
    (zettel-workspace-test-image--clip 'STRING "words")
    (let ((yanked nil))
      (cl-letf (((symbol-function 'yank) (lambda (&optional _) (interactive) (setq yanked t))))
        (zettel-workspace-prompt-yank))
      (should yanked)
      (should (equal (buffer-string) "")))))

(ert-deftest zettel-workspace-image-prompt-paste-with-no-bytes-is-refused-and-logged ()
  "A clipboard naming an image but answering no bytes is refused, recorded at
error."
  (zettel-workspace-test-image--with-prompt
    (setq zettel-workspace-test-image--clipboard '((TARGETS . [TARGETS image/png])))
    (should-error (zettel-workspace-prompt-yank) :type 'user-error)
    (should (equal (buffer-string) ""))
    (should (equal zettel-workspace-test-image--errors
                   '("clipboard-image: clipboard answered no image bytes target=image/png")))))

(ert-deftest zettel-workspace-image-prompt-paste-commands-share-the-decisions ()
  "Every creation-prompt paste command runs its shared decision with the prompt\\='s
ATTACH."
  (let ((calls nil)
        (scope zettel-workspace--image-prompt-log-scope)
        (attach #'zettel-workspace--image-prompt-attach))
    (cl-letf (((symbol-function 'zettel-workspace--image-yank)
               (lambda (scope attach) (push (list 'yank scope attach) calls)))
              ((symbol-function 'zettel-workspace--image-attach-forced)
               (lambda (scope attach) (push (list 'forced scope attach) calls)))
              ((symbol-function 'zettel-workspace--image-evil-paste)
               (lambda (command after scope attach) (push (list command after scope attach) calls))))
      (with-temp-buffer
        (zettel-workspace-prompt-yank)
        (zettel-workspace-prompt-attach-clipboard-image)
        (zettel-workspace-prompt-evil-paste-after)
        (zettel-workspace-prompt-evil-paste-before)))
    (should (equal (nreverse calls)
                   (list (list 'yank scope attach)
                         (list 'forced scope attach)
                         (list #'evil-paste-after t scope attach)
                         (list #'evil-paste-before nil scope attach))))))

(ert-deftest zettel-workspace-image-prompt-map-remaps-every-paste-command ()
  "The creation prompt\\='s map remaps each paste command the composer\\='s does."
  (should (equal (list (lookup-key zettel-workspace-image-prompt-map [remap yank])
                       (lookup-key zettel-workspace-image-prompt-map [remap clipboard-yank])
                       (lookup-key zettel-workspace-image-prompt-map [remap evil-paste-after])
                       (lookup-key zettel-workspace-image-prompt-map [remap evil-paste-before])
                       (lookup-key zettel-workspace-image-prompt-map (kbd "C-c C-i")))
                 '(zettel-workspace-prompt-yank
                   zettel-workspace-prompt-yank
                   zettel-workspace-prompt-evil-paste-after
                   zettel-workspace-prompt-evil-paste-before
                   zettel-workspace-prompt-attach-clipboard-image))))
